;;; markdown-ts-html-images.el --- Show <img> tags in markdown-ts-mode -*- lexical-binding: t -*-

;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; `markdown-ts-mode' displays ![text](image.png) in the buffer, but not
;; HTML images.  This adds them, at the size given in the tag:
;;
;;   <img src="image.png" width="300" alt="text">
;;   [<img src="image.png" width="50%">](https://example.com)
;;
;; Setup:
;;
;;   (add-hook 'markdown-ts-mode-hook #'markdown-ts-html-images-mode)
;;
;; It follows the settings of `markdown-ts-mode': `markdown-ts-inline-images'
;; and its toggle command, `markdown-ts-image-max-width' (as an upper limit),
;; and `markdown-ts-display-remote-inline-images'.

;;; Code:

(require 'treesit)
(require 'subr-x)
(require 'url-util)

(defvar markdown-ts-inline-images)
(defvar markdown-ts-image-max-width)
(defvar markdown-ts-display-remote-inline-images)

(defconst markdown-ts-html-images--regexp
  "<img[ \t\n]\\(?:[^>\"']\\|\"[^\"]*\"\\|'[^']*'\\)*>")

(defvar markdown-ts-html-images--downloads (make-hash-table :test 'equal)
  "Map of URL to image data, or to `failed'.")

(defun markdown-ts-html-images--attribute (name tag)
  "Return the value of attribute NAME in the string TAG, or nil."
  (let ((case-fold-search t))
    (when (string-match
           (concat "[ \t\n\"']" name
                   "[ \t\n]*=[ \t\n]*\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\|\\([^ \t\n\"'>]+\\)\\)")
           tag)
      (string-trim (or (match-string 1 tag) (match-string 2 tag) (match-string 3 tag))))))

(defun markdown-ts-html-images--size (name tag window-size)
  "Return the size NAME (\"width\" or \"height\") of TAG in pixels, or nil.
Percentages are relative to WINDOW-SIZE, and ignored if that is nil."
  (let* ((style (markdown-ts-html-images--attribute "style" tag))
         (value (or (and style
                         (string-match (concat "\\(?:\\`\\|[; \t\n]\\)" name
                                               "[ \t]*:[ \t]*\\([0-9.]+\\(?:px\\|%\\)\\)")
                                       style)
                         (match-string 1 style))
                    (markdown-ts-html-images--attribute name tag))))
    (when (and value (string-match "\\`\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\(px\\|%\\)?\\'" value))
      (let ((number (string-to-number (match-string 1 value))))
        (cond ((<= number 0) nil)
              ((not (equal (match-string 2 value) "%")) (round number))
              (window-size (round (* window-size number 0.01))))))))

(defun markdown-ts-html-images--source (src)
  "Return (DATA-OR-FILE . DATA-P) for the image SRC, or nil."
  (let ((src (string-replace "&amp;" "&" src)))
    (cond
     ((string-match-p "\\`https?://" src)
      (when (eq markdown-ts-display-remote-inline-images 'download)
        (let ((data (or (gethash src markdown-ts-html-images--downloads)
                        (puthash src
                                 (or (ignore-errors
                                       (require 'url-handlers)
                                       (with-temp-buffer
                                         (set-buffer-multibyte nil)
                                         (url-insert-file-contents-literally src)
                                         (buffer-string)))
                                     'failed)
                                 markdown-ts-html-images--downloads))))
          (and (stringp data) (cons data t)))))
     ((string-match-p "\\`\\(?:data\\|//\\)" src) nil)
     (t
      (let* ((path (string-remove-prefix "file://" src))
             (file (seq-find (lambda (f)
                               (and (not (file-remote-p f)) (file-regular-p f)))
                             (list (expand-file-name path)
                                   (expand-file-name
                                    (decode-coding-string (url-unhex-string path) 'utf-8))))))
        (and file (image-supported-file-p file) (cons file nil)))))))

(defun markdown-ts-html-images--create (tag)
  "Return an image for the string TAG, or nil."
  (when-let* ((src (markdown-ts-html-images--attribute "src" tag))
              (source (markdown-ts-html-images--source src)))
    (let* ((window-width (window-body-width (get-buffer-window nil t) t))
           (width (markdown-ts-html-images--size "width" tag window-width))
           (height (markdown-ts-html-images--size "height" tag nil))
           (limit (if (integerp markdown-ts-image-max-width)
                      ;; A size in the tag is deliberate, so let it win.
                      (if (or width height) window-width markdown-ts-image-max-width)
                    window-width)))
      ;; Emacs would squeeze only the width if both were given.
      (when (and width height (> width limit))
        (setq height (max 1 (round (* height (/ (float limit) width))))
              width limit))
      (ignore-errors
        (apply #'create-image (car source) nil (cdr source)
               :scale 1 :max-width limit
               (append (and width (list :width (min width limit)))
                       (and height (list :height height))))))))

(defun markdown-ts-html-images--html-p (pos)
  "Return non-nil if POS is in HTML, not in code or in a comment."
  (let ((node (seq-some
               (lambda (parser)
                 (let ((node (treesit-node-descendant-for-range
                              (treesit-parser-root-node parser) pos (1+ pos))))
                   (while (and node (not (member (treesit-node-type node)
                                                 '("html_tag" "html_block"))))
                     (setq node (treesit-node-parent node)))
                   node))
               (seq-filter (lambda (parser)
                             (memq (treesit-parser-language parser)
                                   '(markdown markdown-inline)))
                           (append (treesit-local-parsers-at pos)
                                   (treesit-parser-list))))))
    (and node
         (<= (treesit-node-start node) pos)
         (< pos (treesit-node-end node))
         (save-excursion
           (goto-char pos)
           (not (and (re-search-backward "<!--\\|-->" (treesit-node-start node) t)
                     (looking-at-p "<!--")))))))

(defun markdown-ts-html-images--clear (beg end)
  "Remove the images shown by this mode between BEG and END."
  (dolist (ov (overlays-in beg end))
    (when (overlay-get ov 'markdown-ts-html-image) (delete-overlay ov))))

(defun markdown-ts-html-images--show (beg end)
  "Show the image of the tag between BEG and END."
  (when-let* ((image (markdown-ts-html-images--create
                      (buffer-substring-no-properties beg end))))
    (let* ((bol (save-excursion (goto-char beg) (line-beginning-position)))
           (eol (save-excursion (goto-char end) (line-end-position)))
           ;; Alone on its line, apart from quote and list markers and a link.
           (alone (and (string-match-p
                        "\\`[> \t]*\\(?:\\(?:[-*+]\\|[0-9]+[.)]\\)[ \t]+\\)?\\[?\\'"
                        (buffer-substring-no-properties bol beg))
                       (string-match-p "\\`\\(?:\\][([][^])\n]*[])]\\)?[ \t]*\\'"
                                       (buffer-substring-no-properties end eol))))
           (ov (make-overlay beg (if alone eol end) nil t nil)))
      ;; With this property, the mode's own toggle and folding work here too.
      (overlay-put ov 'markdown-ts-image t)
      (overlay-put ov 'markdown-ts-html-image t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'after-string
                   (concat (if alone "\n" "") (propertize " " 'display image))))))

(defun markdown-ts-html-images--fontify (beg end)
  "Show the HTML images between BEG and END."
  (save-excursion
    (save-match-data
      (let ((case-fold-search t))
        (goto-char beg)
        (setq beg (line-beginning-position))
        ;; Start earlier if this is the middle of a tag split over lines.
        (when (and (re-search-backward "<img[ \t\n]" (max (point-min) (- beg 2000)) t)
                   (looking-at markdown-ts-html-images--regexp)
                   (> (match-end 0) beg))
          (setq beg (line-beginning-position)))
        (goto-char end)
        (setq end (line-end-position))
        (markdown-ts-html-images--clear beg end)
        (when (and markdown-ts-inline-images (display-images-p))
          (treesit-update-ranges beg end)
          (goto-char beg)
          (while (re-search-forward markdown-ts-html-images--regexp
                                    (min (point-max) (+ end 2000)) t)
            (let ((from (match-beginning 0)) (to (match-end 0)))
              (if (> from end)
                  (goto-char (point-max))
                (when (and (not (eq (get-char-property from 'invisible) 'outline))
                           (markdown-ts-html-images--html-p from))
                  (markdown-ts-html-images--clear from to)
                  (markdown-ts-html-images--show from to))
                (goto-char to)))))))))

;;;###autoload
(define-minor-mode markdown-ts-html-images-mode
  "Show HTML <img> tags as images in `markdown-ts-mode'."
  :lighter nil
  (if markdown-ts-html-images-mode
      (progn
        (jit-lock-register #'markdown-ts-html-images--fontify t)
        ;; Run after font-lock, which brings the parsers up to date.
        (remove-hook 'jit-lock-functions #'markdown-ts-html-images--fontify t)
        (add-hook 'jit-lock-functions #'markdown-ts-html-images--fontify 90 t))
    (jit-lock-unregister #'markdown-ts-html-images--fontify)
    (without-restriction
      (markdown-ts-html-images--clear (point-min) (point-max)))))

(provide 'markdown-ts-html-images)

;;; markdown-ts-html-images.el ends here
