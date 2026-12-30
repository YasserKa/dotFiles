;;; bufferline.el --- One frame-wide bar with a tab per open file -*- lexical-binding: t -*-

;; Load this from init.el, after the Elpaca bootstrap:
;;
;;   (load (expand-file-name "bufferline.el" user-emacs-directory))
;;
;; Keys (Evil normal state):
;;   L / H       next / previous tab
;;   M-l / M-h   move the current tab right / left
;;
;; Colours: customise the faces `tab-bar-tab' and `tab-bar-tab-inactive'.

;;; Code:

(require 'tab-bar)
(require 'seq)
(require 'cl-lib)

;;;; Which files have tabs, and in what order

(defvar my/bufferline--counter 0
  "Position given to the most recently opened file.")

(defvar-local my/bufferline-index 0
  "Position of this buffer in the bar.")
(put 'my/bufferline-index 'permanent-local t)

(defun my/bufferline-register ()
  "Give the current buffer a position in the bar."
  (when (zerop my/bufferline-index)
    (setq my/bufferline-index (cl-incf my/bufferline--counter))))

(defun my/bufferline-buffers ()
  "Return file buffers that have been shown in a window, in tab order."
  (sort (seq-filter (lambda (buf)
                      (and (buffer-file-name buf)
                           (buffer-local-value 'buffer-display-time buf)))
                    (buffer-list))
        (lambda (a b)
          (< (buffer-local-value 'my/bufferline-index a)
             (buffer-local-value 'my/bufferline-index b)))))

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

(defun my/bufferline-format ()
  "Return a tab and a close button for each open file."
  (let ((current (window-buffer (or (minibuffer-selected-window)
                                    (selected-window)))))
    (mapcan
     (lambda (buf)
       (let* ((focused (eq buf current))
              (face (if focused 'tab-bar-tab 'tab-bar-tab-inactive))
              ;; The focused tab needs a different key, or the highlight
              ;; goes stale.
              (id (format (if focused "current-%d" "buffer-%d")
                          (buffer-local-value 'my/bufferline-index buf))))
         (list
          (list (intern id) 'menu-item
                (concat (propertize " " 'face face)
                        (my/bufferline-icon buf face)
                        (propertize (concat (buffer-name buf)
                                            (if (buffer-modified-p buf) " ●" ""))
                                    'face face))
                (lambda () (interactive) (switch-to-buffer buf))
                :help (buffer-file-name buf))
          (list (intern (concat "close-" id)) 'menu-item
                (propertize " × " 'face face)
                (lambda () (interactive) (kill-buffer buf))
                :help "Close file"))))
     (my/bufferline-buffers))))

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
  (let* ((bufs (my/bufferline-buffers))
         (pos (seq-position bufs (current-buffer)))
         (target (and pos (+ pos step))))
    (when (and target (< -1 target (length bufs)))
      (let ((other (nth target bufs))
            (index my/bufferline-index))
        (setq my/bufferline-index
              (buffer-local-value 'my/bufferline-index other))
        (with-current-buffer other
          (setq my/bufferline-index index)))
      (force-mode-line-update t))))

(defun my/bufferline-move-right ()
  "Move the current tab right."
  (interactive)
  (my/bufferline-move 1))

(defun my/bufferline-move-left ()
  "Move the current tab left."
  (interactive)
  (my/bufferline-move -1))

;;;; Setup

(add-hook 'find-file-hook #'my/bufferline-register)
(add-hook 'after-save-hook #'my/bufferline-register)
(dolist (buf (buffer-list))
  (with-current-buffer buf
    (when buffer-file-name (my/bufferline-register))))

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
