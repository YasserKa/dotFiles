;;; bufferline.el --- A bar per frame with a tab per file opened there -*- lexical-binding: t -*-

;; Load this from init.el, after the Elpaca bootstrap:
;;
;;   (load (expand-file-name "bufferline.el" user-emacs-directory))
;;
;; Each frame (each emacsclient window) has its own tabs: the files that
;; have been shown in that frame, in that frame's own order.
;;
;; Keys (Evil normal state):
;;   L / H       next / previous tab
;;   M-l / M-h   move the current tab right / left
;;
;; Colours: customise the faces `tab-bar-tab' and `tab-bar-tab-inactive'.

;;; Code:

(require 'tab-bar)
(require 'seq)
(require 'frameset)


;;;; Which files have tabs in each frame, and in what order

(defun my/bufferline-buffers (&optional frame)
  "Return the open files that belong to FRAME, in tab order."
  (seq-filter (lambda (buf)
                (and (buffer-live-p buf) (buffer-file-name buf)))
              (frame-parameter frame 'my/bufferline)))

;; Closing a file makes Emacs pick another buffer to show.  This stops it
;; from picking a file that belongs to a different frame.
(defun my/bufferline-allowed-p (frame buf)
  "Return non-nil if Emacs may show BUF by itself in FRAME."
  (or (not (buffer-file-name buf))
      (memq buf (my/bufferline-buffers frame))))

(defun my/bufferline-track (&optional frame)
  "Give each file shown in FRAME a tab there.
Do nothing while FRAME's minibuffer is in use, so that files previewed
by Consult and similar pickers get a tab only once you choose them."
  (let* ((frame (if (framep frame) frame (selected-frame)))
         (old (my/bufferline-buffers frame))
         (new old)
         (mini (active-minibuffer-window)))
    (unless (or (frame-parameter frame 'parent-frame) ; skip popups
                (and mini (eq (window-frame mini) frame)))
      (dolist (win (window-list frame 'no-mini))
        (let ((buf (window-buffer win)))
          (when (and (buffer-file-name buf) (not (memq buf new)))
            (setq new (append new (list buf))))))
      (unless (frame-parameter frame 'buffer-predicate)
        (set-frame-parameter frame 'buffer-predicate
                             (lambda (buf) (my/bufferline-allowed-p frame buf))))
      (unless (equal old new)
        (set-frame-parameter frame 'my/bufferline new)
        (force-mode-line-update t)))))

;; Buffers can't be saved to disk, so keep them out of saved sessions.
(add-to-list 'frameset-filter-alist '(my/bufferline . :never))

;;;; Drawing the bar

(defun my/bufferline-icon (buf face)
  "Return the icon for BUF on FACE's background, or an empty string."
  (if (fboundp 'nerd-icons-icon-for-buffer)
      (let ((icon (with-current-buffer buf (nerd-icons-icon-for-buffer))))
        (if (stringp icon)
            (let ((icon (copy-sequence icon)))
              (add-face-text-property 0 (length icon) face t icon)
              (concat icon (propertize " " 'face face)))
          ""))
    ""))

(defun my/bufferline-current ()
  "Return the buffer focused in the selected frame, ignoring the minibuffer."
  (let ((win (frame-selected-window)))
    (when (window-minibuffer-p win)
      (let ((origin (minibuffer-selected-window)))
        (setq win (if (and origin (eq (window-frame origin) (selected-frame)))
                      origin
                    (frame-first-window)))))
    (window-buffer win)))

(defun my/bufferline-format ()
  "Return a tab for each file in the selected frame."
  (my/bufferline-track)
  (let ((current (my/bufferline-current)))
    (or
     (seq-map-indexed
      (lambda (buf i)
        (let* ((focused (eq buf current))
               (face (if focused 'tab-bar-tab 'tab-bar-tab-inactive)))
          ;; The focused tab needs a different key, or the highlight
          ;; goes stale.
          (list (intern (format (if focused "current-%d" "buffer-%d") i))
                'menu-item
                (concat (propertize " " 'face face)
                        (my/bufferline-icon buf face)
                        (propertize (concat (buffer-name buf)
                                            (if (buffer-modified-p buf) " ●" "")
                                            " ")
                                    'face face))
                (lambda () (interactive) (switch-to-buffer buf))
                :help (buffer-file-name buf))))
      (my/bufferline-buffers))
     ;; Emacs can drop the bar for good if it is ever empty.
     '((empty menu-item " " ignore)))))

;;;; Switching tabs

(defun my/bufferline-cycle (step)
  "Show the file STEP places along in the focused window."
  (let* ((bufs (my/bufferline-buffers))
         (pos (seq-position bufs (current-buffer))))
    (when bufs
      (switch-to-buffer
       (nth (if pos (mod (+ pos step) (length bufs)) 0) bufs)))))

(defun my/bufferline-next ()
  "Switch to the next tab."
  (interactive)
  (my/bufferline-cycle 1))

(defun my/bufferline-previous ()
  "Switch to the previous tab."
  (interactive)
  (my/bufferline-cycle -1))

;;;; Moving tabs

(defun my/bufferline-move (step)
  "Move the current file's tab STEP places, stopping at the ends."
  (let* ((bufs (copy-sequence (my/bufferline-buffers)))
         (pos (seq-position bufs (current-buffer)))
         (target (and pos (+ pos step))))
    (when (and target (< -1 target (length bufs)))
      (setf (nth pos bufs) (nth target bufs)
            (nth target bufs) (current-buffer))
      (set-frame-parameter nil 'my/bufferline bufs)
      (force-mode-line-update t))))

(defun my/bufferline-move-right ()
  "Move the current tab right."
  (interactive)
  (my/bufferline-move 1))

(defun my/bufferline-move-left ()
  "Move the current tab left."
  (interactive)
  (my/bufferline-move -1))

;;;; Several files on one emacsclient command line

(defvar my/bufferline--visited nil
  "Files opened by the current emacsclient command.
Emacs visits them last to first, so this ends up in command-line order.")

(defun my/bufferline-server-visit ()
  "Remember a file opened by emacsclient."
  (when (buffer-file-name)
    (push (current-buffer) my/bufferline--visited)))

(defun my/bufferline-server-switch ()
  "Give every file from the emacsclient command a tab in its frame."
  (let ((old (my/bufferline-buffers))
        (visited (seq-uniq my/bufferline--visited #'eq)))
    (setq my/bufferline--visited nil)
    (set-frame-parameter nil 'my/bufferline
                         (append old (seq-difference visited old #'eq)))
    ;; Add the files to the window's history, so that closing one of
    ;; them shows another instead of *scratch*.
    (set-window-prev-buffers
     nil
     (append (mapcar (lambda (buf)
                       (with-current-buffer buf
                         (list buf (copy-marker (point-min))
                               (copy-marker (point)))))
                     (remq (window-buffer) visited))
             (window-prev-buffers)))
    (force-mode-line-update t)))

(add-hook 'server-visit-hook #'my/bufferline-server-visit)
(add-hook 'server-switch-hook #'my/bufferline-server-switch)

;;;; Consult

(defun my/bufferline-buffer-list ()
  "Return the buffers Consult should list in the selected frame.
That is every buffer except files that belong to other frames."
  (seq-filter (lambda (buf) (my/bufferline-allowed-p (selected-frame) buf))
              (buffer-list)))

;; Remove this to make `consult-buffer' list files from every frame.
(with-eval-after-load 'consult
  (setq consult-buffer-list-function #'my/bufferline-buffer-list))

;;;; Setup

(add-hook 'window-buffer-change-functions #'my/bufferline-track)
(add-hook 'after-save-hook #'my/bufferline-track)
(mapc #'my/bufferline-track (frame-list))

(setq tab-bar-format '(my/bufferline-format)
      tab-bar-auto-width nil
      tab-bar-show t)
(tab-bar-mode 1)

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global
    (kbd "L") #'my/bufferline-next
    (kbd "H") #'my/bufferline-previous
    (kbd "M-l") #'my/bufferline-move-right
    (kbd "M-h") #'my/bufferline-move-left))

(provide 'bufferline)
;;; bufferline.el ends here
