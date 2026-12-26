;;; consult-vundo.el --- Search undo history with consult -*- lexical-binding: t; -*-

;; Like snacks.nvim's picker.undo(): one candidate per undo state, matched on
;; the text that state added or removed, with a diff preview.  RET jumps there.
;; History is replayed in scratch buffers, so the real buffer is only changed
;; when a candidate is confirmed.  Relies on vundo's internal functions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'consult)
(require 'vundo)
(require 'diff-mode)

(defvar consult-vundo-history nil)

(defvar consult-vundo-context 4
  "Number of context lines in the diff preview.")

(defvar consult-vundo-max-width 2000
  "Maximum number of characters of changed text searchable per state.")

(cl-defstruct consult-vundo--change
  node line before after added removed)

(defun consult-vundo--mod-list (buffer)
  "Return the vundo modification list of BUFFER, with its tree built."
  (let* ((mods (vundo--mod-list-from
                (buffer-local-value 'buffer-undo-list buffer)))
         (hash (vundo--update-mapping mods)))
    (vundo--build-tree mods hash)
    mods))

(defun consult-vundo--lines (beg tail)
  "Return whole lines from BEG to TAIL chars before the end, plus context."
  (save-excursion
    (buffer-substring-no-properties
     (progn (goto-char beg)
            (line-beginning-position (- 1 consult-vundo-context)))
     (progn (goto-char (- (point-max) tail))
            (line-beginning-position (+ 2 consult-vundo-context))))))

(defun consult-vundo--only-in (a b)
  "Return the non-blank lines of string A that are not in string B."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (l (split-string b "\n")) (puthash l t seen))
    (cl-remove-if (lambda (l) (or (string-blank-p l) (gethash l seen)))
                  (split-string a "\n"))))

(defun consult-vundo--changes (buffer mods)
  "Return the changes in MODS, the undo states of BUFFER, newest first."
  (let ((new (generate-new-buffer " *consult-vundo-new*" t))
        (old (generate-new-buffer " *consult-vundo-old*" t))
        changes)
    (unwind-protect
        (progn
          (dolist (b (list new old))
            (with-current-buffer b
              (buffer-disable-undo)
              (insert (with-current-buffer buffer
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties
                           (point-min) (point-max)))))))
          ;; Undoing modification I turns state I into state I-1, so a single
          ;; backwards pass visits every state on every branch.
          (cl-loop
           for i from (1- (length mods)) downto 1
           for mod = (aref mods i)
           do (let (beg tail)
                (with-current-buffer old
                  (let ((inhibit-read-only t)
                        (undo-in-progress t)
                        (after-change-functions
                         (list (lambda (b e _len)
                                 (setq beg (min b (or beg b))
                                       tail (min (- (point-max) e)
                                                 (or tail (point-max))))))))
                    (primitive-undo 1 (vundo-m-undo-list mod))))
                ;; Undos merely revisit an earlier state: list each state once.
                (unless (vundo-m-prev-eqv mod)
                  (let* ((before (if beg (with-current-buffer old
                                           (consult-vundo--lines beg tail))
                                   ""))
                         (after (if beg (with-current-buffer new
                                          (consult-vundo--lines beg tail))
                                  ""))
                         (line (if beg
                                   (with-current-buffer new
                                     (line-number-at-pos beg))
                                 1)))
                    (push (make-consult-vundo--change
                           :node mod :line line :before before :after after
                           :added (consult-vundo--only-in after before)
                           :removed (consult-vundo--only-in before after))
                          changes)))
                ;; Bring NEW to state I-1 by copying only the changed span.
                (when beg
                  (let ((text (with-current-buffer old
                                (buffer-substring-no-properties
                                 beg (- (point-max) tail)))))
                    (with-current-buffer new
                      (delete-region beg (- (point-max) tail))
                      (goto-char beg)
                      (insert text))))))
          (nreverse changes))
      (kill-buffer new)
      (kill-buffer old))))

(defun consult-vundo--candidate (change current saved)
  "Format CHANGE; CURRENT is the current node, SAVED maps nodes to times."
  (let* ((node (consult-vundo--change-node change))
         (added (consult-vundo--change-added change))
         (removed (consult-vundo--change-removed change))
         (time (cdr (assq node saved)))
         (flat (lambda (lines face)
                 (propertize
                  (truncate-string-to-width
                   (mapconcat #'string-trim lines " ⏎ ")
                   consult-vundo-max-width)
                  'face face)))
         (text (string-join
                (delq nil
                      (list (and added (funcall flat added 'diff-added))
                            (and removed (funcall flat removed 'diff-removed))))
                "  ")))
    (propertize
     (concat (if (eq node current) "● " "  ")
             (propertize (format "%5d " (vundo-m-idx node))
                         'face 'consult-line-number)
             (propertize (format "%-9s" (format "+%d -%d" (length added)
                                                (length removed)))
                         'face 'completions-annotations)
             (propertize (format "%-12s " (if (consp time)
                                              (format-time-string "%d %b %H:%M" time)
                                            ""))
                         'face 'vundo-saved)
             (if (string-empty-p text) "(whitespace or properties only)" text))
     'consult--candidate change)))

(defun consult-vundo--diff (change name)
  "Insert the diff of CHANGE, made in buffer NAME, into the current buffer."
  (let ((a (make-temp-file "consult-vundo"))
        (b (make-temp-file "consult-vundo"))
        (offset (max 0 (- (consult-vundo--change-line change)
                          consult-vundo-context 1)))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix)
        (inhibit-read-only t))
    (unwind-protect
        (progn
          (write-region (consult-vundo--change-before change) nil a nil 'silent)
          (write-region (consult-vundo--change-after change) nil b nil 'silent)
          (erase-buffer)
          (call-process diff-command nil t nil
                        (format "-U%d" consult-vundo-context)
                        "--label" name "--label" name a b)
          ;; The files hold only the changed part: restore real line numbers.
          (goto-char (point-min))
          (while (re-search-forward
                  "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)" nil t)
            (dolist (group '(2 1))
              (replace-match (number-to-string
                              (+ offset (string-to-number (match-string group))))
                             t t nil group)))
          (goto-char (point-min)))
      (delete-file a)
      (delete-file b))))

(defun consult-vundo--state (name)
  "Return a consult state function previewing changes to buffer NAME."
  (let (buffer window)
    (lambda (action change)
      (pcase action
        ('preview
         (when change
           (unless (buffer-live-p buffer)
             (setq buffer (generate-new-buffer "*consult-vundo-diff*"))
             (with-current-buffer buffer
               (diff-mode)
               (setq buffer-read-only t)))
           (with-current-buffer buffer (consult-vundo--diff change name))
           (setq window (display-buffer
                         buffer '((display-buffer-reuse-window
                                   display-buffer-pop-up-window
                                   display-buffer-use-some-window)
                                  (inhibit-same-window . t))))
           (when window (set-window-start window (point-min)))))
        ('exit
         (when (window-live-p window) (quit-restore-window window 'kill))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

;;;###autoload
(defun consult-vundo ()
  "Search the undo history of the current buffer and jump to a state.
This matches the text each state added or removed, on all branches."
  (interactive)
  (unless (consp buffer-undo-list) (user-error "There is no undo history"))
  (barf-if-buffer-read-only)
  (undo-boundary)
  (let* ((buffer (current-buffer))
         (undo-list (vundo--sans-nil buffer-undo-list))
         (mods (consult-vundo--mod-list buffer))
         (current (vundo--current-node mods))
         (saved (vundo--record-timestamps mods))
         (choice (consult--read
                  (or (mapcar (lambda (c)
                                (consult-vundo--candidate c current saved))
                              (consult-vundo--changes buffer mods))
                      (user-error "There is no undo history"))
                  :prompt "Undo history: "
                  :category 'consult-vundo
                  :history '(:input consult-vundo-history)
                  :require-match t
                  :sort nil
                  :lookup #'consult--lookup-candidate
                  :state (consult-vundo--state (buffer-name))))
         (dest (and choice (consult-vundo--change-node choice))))
    (when dest
      (with-current-buffer buffer
        (unless (eq undo-list (vundo--sans-nil buffer-undo-list))
          (user-error "Buffer changed while selecting; try again"))
        (unless (eq dest current)
          (unwind-protect
              (vundo--move-to-node current dest buffer mods)
            (setq buffer-read-only nil))
          (vundo--trim-undo-list buffer dest mods))))))

(provide 'consult-vundo)
;;; consult-vundo.el ends here
