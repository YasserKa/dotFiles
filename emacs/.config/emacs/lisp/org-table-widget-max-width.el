;;; org-table-widget-max-width.el --- Cap column widths in org-table-widget  -*- lexical-binding: t; -*-

;; Written against org-table-widget 0.3.1 (commit f18d937).  It advises
;; internal functions, so a later release may break it.

(require 'cl-lib)

;; From org-table-widget, which loads this file.
(declare-function org-table-widget--line-cells "org-table-widget" ())
(declare-function org-table-widget--cookie-row-p "org-table-widget" (cells))
(declare-function org-table-widget--char-pixel-width "org-table-widget" (window))
(declare-function org-table-widget--wrap-pixels "org-table-widget" (text pixels window))

(defvar my/org-table-widget-max-column-width 40
  "Default maximum column width in characters, or nil for no limit.
A width cookie such as <20> or <r20> overrides it for its column.")

(defvar my/org-table-widget--limits nil)

(defun my/org-table-widget--read-cookies (fn beg end)
  "Add the width cookies between BEG and END to the table FN returns."
  (when-let* ((table (funcall fn beg end)))
    (save-excursion
      (goto-char beg)
      (let (limits)
        (while (< (point) end)
          (let ((cells (org-table-widget--line-cells)))
            (when (org-table-widget--cookie-row-p cells)
              (setq limits
                    (mapcar (lambda (cell)
                              (and (string-match "\\`<[lrc]?\\([0-9]+\\)>\\'" cell)
                                   (string-to-number (match-string 1 cell))))
                            cells))))
          (forward-line 1))
        (plist-put table :limits limits)))))

(defun my/org-table-widget--bind-limits (fn table &rest args)
  (let ((my/org-table-widget--limits (plist-get table :limits)))
    (apply fn table args)))

(defun my/org-table-widget--cap-widths (fn rows columns budget boundary window)
  "Let FN size the columns from cells already wrapped at their limit."
  (let ((space (org-table-widget--char-pixel-width window))
        capped)
    (dolist (row rows)
      (if (eq row 'hline)
          (push row capped)
        (let ((wrapped
               (cl-loop for cell in row
                        for i from 0
                        for limit = (or (nth i my/org-table-widget--limits)
                                        my/org-table-widget-max-column-width)
                        collect (if limit
                                    (org-table-widget--wrap-pixels
                                     cell (* (max 1 limit) space) window)
                                  (list cell)))))
          (dotimes (n (apply #'max 1 (mapcar #'length wrapped)))
            (push (mapcar (lambda (lines) (or (nth n lines) "")) wrapped)
                  capped)))))
    (funcall fn (nreverse capped) columns budget boundary window)))

(with-eval-after-load 'org-table-widget
  (advice-add 'org-table-widget--parse :around #'my/org-table-widget--read-cookies)
  (advice-add 'org-table-widget--render :around #'my/org-table-widget--bind-limits)
  (advice-add 'org-table-widget--widths :around #'my/org-table-widget--cap-widths))

(provide 'org-table-widget-max-width)
