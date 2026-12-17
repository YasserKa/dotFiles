;;; my-refile.el --- Fast org-refile targets -*- lexical-binding: t; -*-

(require 'org-refile)
(require 'org-element)
(require 'seq)

(defvar my/refile-scan-cache (make-hash-table :test #'equal))

(defun my/refile--scan (file prefix max-level)
  "Return refile targets for the Org text in the current buffer."
  (let ((case-fold-search nil)
        (re (format "^\\*\\{1,%d\\}[ \t]" max-level))
        stack targets)
    (when prefix (push (list prefix file nil nil) targets))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward re nil t)
          (forward-line 0)
          (when (looking-at org-complex-heading-regexp)
            (let* ((pos (point))
                   (level (- (match-end 1) (match-beginning 1)))
                   (heading (match-string-no-properties 4))
                   (title (org-trim
                           (org-link-display-format
                            (replace-regexp-in-string
                             "\\[[0-9]+%\\]\\|\\[[0-9]+/[0-9]+\\]" ""
                             (or heading ""))))))
              (while (and stack (>= (caar stack) level)) (pop stack))
              (push (cons level (replace-regexp-in-string "/" "\\/" title nil t))
                    stack)
              (when heading
                (push (list (if org-refile-use-outline-path
                                (mapconcat #'identity
                                           (append (and prefix (list prefix))
                                                   (reverse (mapcar #'cdr stack)))
                                           "/")
                              (org-link-display-format heading))
                            file
                            (format org-complex-heading-regexp-format
                                    (regexp-quote heading))
                            (if file pos (copy-marker pos)))
                      targets))))
          (end-of-line))))
    (nreverse targets)))

(defun my/refile--default-regexps ()
  "Heading regexps for files without their own TODO keywords."
  (with-temp-buffer
    (let ((org-inhibit-startup t) (org-element-use-cache nil))
      (delay-mode-hooks (org-mode)))
    (cons org-complex-heading-regexp org-complex-heading-regexp-format)))

(defun my/refile--scan-file (file prefix max-level regexps)
  "Scan FILE from disk without visiting it."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (if (let ((case-fold-search t))
          (re-search-forward
           "^[ \t]*#\\+\\(?:\\(?:seq_\\|typ_\\)?todo\\|setupfile\\):" nil t))
        ;; This file defines its own keywords: real org-mode, but no hooks.
        (let ((org-inhibit-startup t) (org-element-use-cache nil))
          (delay-mode-hooks (org-mode)))
      (setq-local org-complex-heading-regexp (car regexps))
      (setq-local org-complex-heading-regexp-format (cdr regexps)))
    (my/refile--scan file prefix max-level)))

(defun my/refile--targets-in (source max-level regexps)
  "Return targets in SOURCE (file or buffer), rescanning only if changed."
  (let* ((buf (if (bufferp source) source (find-buffer-visiting source)))
         (buf (and buf (or (buffer-base-buffer buf) buf)))
         (file (if buf (buffer-file-name buf) (expand-file-name source)))
         (prefix (pcase org-refile-use-outline-path
                   ('file (and file (file-name-nondirectory file)))
                   ('full-file-path file)))
         (key (list (or file buf) max-level org-refile-use-outline-path regexps))
         (stamp (if buf
                    (list buf (buffer-chars-modified-tick buf))
                  (let ((a (file-attributes file)))
                    (list (file-attribute-modification-time a)
                          (file-attribute-size a)))))
         (hit (gethash key my/refile-scan-cache)))
    (if (equal (car hit) stamp)
        (cdr hit)
      (let ((targets
             (cond
              (buf (with-current-buffer buf
                     (when (derived-mode-p 'org-mode)
                       (my/refile--scan file prefix max-level))))
              ((file-readable-p file)
               (my/refile--scan-file file prefix max-level regexps)))))
        (puthash key (cons stamp targets) my/refile-scan-cache)
        targets))))

(defun my/refile-get-targets-fast (orig &optional default-buffer)
  "Collect refile targets without visiting files.
Use ORIG for settings this does not handle."
  (if (not (and org-refile-targets
                (null org-refile-target-verify-function)
                (not org-odd-levels-only)
                (memq org-refile-use-outline-path '(nil t file full-file-path))
                (seq-every-p (lambda (e) (eq (car-safe (cdr e)) :maxlevel))
                             org-refile-targets)))
      (funcall orig default-buffer)
    (let ((gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024)))
          (regexps (my/refile--default-regexps))
          (seen (make-hash-table :test #'equal))
          result)
      (with-current-buffer (or default-buffer (current-buffer))
        (dolist (entry org-refile-targets)
          (let* ((spec (cddr entry))
                 (level (if (consp spec) (car spec) spec))
                 (src (car entry))
                 (files (cond ((null src) (list (current-buffer)))
                              ((eq src 'org-agenda-files)
                               (org-agenda-files 'unrestricted))
                              ((and (symbolp src) (fboundp src)) (funcall src))
                              ((symbolp src) (symbol-value src))
                              (t src))))
            (dolist (f (if (stringp files) (list files) files))
              (let* ((b (and (bufferp f) (or (buffer-base-buffer f) f)))
                     (id (cons (if b (or (buffer-file-name b) b)
                                 (expand-file-name f))
                               level)))
                (unless (gethash id seen)
                  (puthash id t seen)
                  (push (my/refile--targets-in f level regexps) result)))))))
      (apply #'append (nreverse result)))))

(advice-add 'org-refile-get-targets :around #'my/refile-get-targets-fast)

(provide 'my-refile)
;;; my-refile.el ends here
