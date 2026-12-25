;;; markdown-ts-kitty-images.el --- Images in markdown-ts-mode in a terminal -*- lexical-binding: t -*-

;; Version: 0.5
;; Package-Requires: ((emacs "31.1") (kitty-graphics "1.1.0"))

;;; Commentary:

;; `kitty-graphics-mode' draws images in terminal Emacs, but its Markdown
;; support is for `markdown-mode' only, and `markdown-ts-mode' draws images
;; only in graphical frames.  This connects the two, for ![text](image.png)
;; and for <img src="image.png" width="300">, also inside links.
;;
;; As in a graphical frame, the text stays visible and the image is shown
;; below its line.
;;
;; Setup:
;;
;;   (add-hook 'markdown-ts-mode-hook #'markdown-ts-kitty-images-mode)
;;
;; Graphical frames keep the images of `markdown-ts-mode' itself.  With a shared
;; server, a buffer visible in both kinds of frame shows them only in the
;; graphical one.  This follows `markdown-ts-inline-images'
;; and its toggle command, and `markdown-ts-image-max-width' when that is a
;; number of pixels.  Needs markdown-ts-html-images.el.

;;; Code:

(require 'treesit)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'markdown-ts-html-images)

(defvar markdown-ts-inline-images)
(defvar markdown-ts-image-max-width)
(defvar kitty-graphics-mode)
(defvar kitty-graphics--active-backend)
(defvar kitty-graphics--dim-scale)
(defvar kitty-graphics--force-redisplay)
(defvar kitty-graphics--cell-pixel-width)
(defvar kitty-graphics--cell-pixel-height)
(defvar markdown-ts-kitty-images-mode)
(declare-function kitty-graphics--delete-image-placement "kitty-graphics")
(declare-function kitty-graphics--effective-placement-mode "kitty-graphics")
(declare-function kitty-graphics--ensure-transmitted "kitty-graphics")
(declare-function kitty-graphics--forget-image-placement "kitty-graphics")
(declare-function kitty-graphics--image-placement "kitty-graphics")
(declare-function kitty-graphics--overlay-screen-pos "kitty-graphics")
(declare-function kitty-graphics--place-image "kitty-graphics")
(declare-function kitty-graphics--record-image-placement "kitty-graphics")
(declare-function kitty-graphics--refresh "kitty-graphics")
(declare-function kitty-graphics--transmitted-p "kitty-graphics")
(declare-function kitty-graphics--window-line-number-width "kitty-graphics")
(declare-function kitty-graphics-display-image "kitty-graphics")
(declare-function kitty-graphics--schedule-refresh "kitty-graphics")
(declare-function kitty-graphics--remove-overlay "kitty-graphics")
(declare-function kitty-graphics--image-pixel-size "kitty-graphics")
(declare-function kitty-graphics--cell-pixel-size "kitty-graphics")

(defcustom markdown-ts-kitty-images-max-height 25
  "Greatest height of an image, in lines.
Images are also kept a little lower than the window."
  :type 'natnum
  :group 'text)

(defvar-local markdown-ts-kitty-images--timer nil)
(defvar-local markdown-ts-kitty-images--state nil
  "What the images shown now were based on.")

(defvar-local markdown-ts-kitty-images--graphical nil
  "Window of a graphical frame that showed this buffer at the last update.")

(defun markdown-ts-kitty-images--graphical-window ()
  "Return a visible window of a graphical frame showing this buffer, or nil."
  (seq-find (lambda (w) (display-graphic-p (window-frame w)))
            (get-buffer-window-list nil nil 'visible)))

(defun markdown-ts-kitty-images--draw-graphical (window)
  "Let `markdown-ts-mode' draw its images again, for graphical WINDOW.
It draws none if the buffer was fontified in a terminal."
  (with-selected-window window
    (without-restriction
      (font-lock-flush)
      (font-lock-ensure))))

(defun markdown-ts-kitty-images--window ()
  "Return a terminal window showing this buffer, if images can be drawn there."
  (and (bound-and-true-p kitty-graphics-mode)
       (bound-and-true-p kitty-graphics--active-backend)
       (let ((windows (get-buffer-window-list nil nil 'visible)))
         ;; The space kept for an image would be empty in a graphical frame.
         (and (not (seq-some (lambda (w) (display-graphic-p (window-frame w))) windows))
              (or (car (memq (selected-window) windows)) (car windows))))))

(defun markdown-ts-kitty-images--file (src)
  "Return the local image file that SRC refers to, or nil."
  (unless (string-match-p "\\`\\(?:[a-z][a-z0-9+.-]+:\\|//\\)"
                          (string-remove-prefix "file:" src))
    (let ((path (string-remove-prefix "file:" (string-remove-prefix "file://" src))))
      (seq-find (lambda (f)
                  (and (not (file-remote-p f)) (file-regular-p f)
                       (string-match-p
                        "\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|svg\\|bmp\\|tiff?\\|avif\\)\\'"
                        (downcase f))))
                (list (expand-file-name path)
                      (expand-file-name
                       (decode-coding-string (url-unhex-string path) 'utf-8)))))))

(defun markdown-ts-kitty-images--markdown-node (pos)
  "Return the ![text](file) node that starts at POS, or nil."
  (seq-some
   (lambda (parser)
     (when (eq (treesit-parser-language parser) 'markdown-inline)
       (let ((node (treesit-node-descendant-for-range
                    (treesit-parser-root-node parser) pos (1+ pos))))
         (while (and node (not (equal (treesit-node-type node) "image")))
           (setq node (treesit-node-parent node)))
         (and node (= (treesit-node-start node) pos) node))))
   (append (treesit-local-parsers-at pos) (treesit-parser-list))))

(defun markdown-ts-kitty-images--find ()
  "Return a list of (POS FILE TAG) for the images in the buffer.
POS is the end of the line on which the image ends.
TAG is the text of an HTML tag, or nil."
  (let ((case-fold-search t) found)
    (save-excursion
      (save-match-data
        (treesit-update-ranges (point-min) (point-max))
        (goto-char (point-min))
        (while (re-search-forward "!\\[\\|<img[ \t\n]" nil t)
          (let ((beg (match-beginning 0)) end src tag)
            (goto-char beg)
            (if (eq (char-after) ?!)
                (when-let* ((node (markdown-ts-kitty-images--markdown-node beg))
                            (dest (treesit-search-subtree node "\\`link_destination\\'")))
                  (setq end (treesit-node-end node)
                        src (string-trim (treesit-node-text dest t) "<" ">")))
              (when (and (looking-at markdown-ts-html-images--regexp)
                         (markdown-ts-html-images--html-p beg))
                (setq end (match-end 0)
                      tag (match-string-no-properties 0)
                      src (string-replace
                           "&amp;" "&"
                           (or (markdown-ts-html-images--attribute "src" tag) "")))))
            (goto-char (or end (+ beg 2)))
            (when-let* ((file (and end (not (string-empty-p src))
                                   (markdown-ts-kitty-images--file src))))
              (push (list (line-end-position) file tag) found))))))
    (nreverse found)))

(defun markdown-ts-kitty-images--height (window)
  "Return the height of WINDOW, as if the minibuffer had one line.
So opening the minibuffer does not change the size of the images."
  (+ (window-body-height window)
     (max 0 (1- (window-total-height
                 (minibuffer-window (window-frame window)))))))

(defun markdown-ts-kitty-images--box (file tag window)
  "Return (SCALE COLUMNS ROWS) for showing FILE in WINDOW.
TAG is the HTML tag that asks for it, or nil."
  (let* ((cell (kitty-graphics--cell-pixel-size))
         (pixels (or (kitty-graphics--image-pixel-size file) '(400 . 300)))
         (columns (max 1 (- (window-body-width window) 6)))
         (rows (max 1 (min markdown-ts-kitty-images-max-height
                           (- (markdown-ts-kitty-images--height window) 3))))
         (width (and tag (markdown-ts-html-images--size
                          "width" tag (* columns (car cell)))))
         (height (and tag (not width) (markdown-ts-html-images--size "height" tag nil)))
         (wanted (cond (width (/ (float width) (car pixels)))
                       (height (/ (float height) (cdr pixels)))
                       ((integerp markdown-ts-image-max-width)
                        (min 1.0 (/ (float markdown-ts-image-max-width) (car pixels))))
                       (t 1.0))))
    (list (min wanted
               (/ (float (* columns (car cell))) (car pixels))
               (/ (float (* rows (cdr cell))) (cdr pixels)))
          columns rows)))

(defun markdown-ts-kitty-images--clear (&optional keep)
  "Remove the images of this mode, except the overlays in KEEP."
  (let (removed)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'markdown-ts-kitty-image) (not (memq ov keep)))
        (setq removed t)
        (kitty-graphics--remove-overlay ov)))
    ;; The text below moved, so the other images have to follow.
    (when (and removed (bound-and-true-p kitty-graphics-mode))
      (kitty-graphics--schedule-refresh t))))

(defun markdown-ts-kitty-images--last-visible (pos)
  "Return the last visible character of the line that ends at POS."
  (let ((char (1- pos)))
    (while (and (> char (point-min))
                (/= (char-before char) ?\n)
                (invisible-p char))
      (setq char (1- char)))
    (max char (point-min))))

(defun markdown-ts-kitty-images--region (pos)
  "Return (BEG . END) of the overlay for the line that ends at POS.
That is its newline, or its last visible character if the buffer ends there."
  (if (= pos (point-max))
      (let ((char (markdown-ts-kitty-images--last-visible pos)))
        (cons char (1+ char)))
    (cons pos (1+ pos))))

(defun markdown-ts-kitty-images--show (pos file box)
  "Reserve space for FILE after the line that ends at POS.
BOX is as returned by `markdown-ts-kitty-images--box'."
  (pcase-let ((`(,scale ,columns ,rows) box))
    (condition-case err
        (let* ((kitty-graphics--dim-scale scale)
               (region (markdown-ts-kitty-images--region pos))
               (ov (kitty-graphics-display-image
                    file (car region) (cdr region) columns rows)))
          (when (overlayp ov)
            (overlay-put ov 'display nil)
            ov))
      (error (message "Cannot show %s: %s" file (error-message-string err))
             nil))))

(defun markdown-ts-kitty-images--layout (pos overlays)
  "Stack the images OVERLAYS below the line that ends at POS.
The first one reserves the space for all.  Return non-nil on a change."
  (let ((offset 1) changed)
    (dolist (ov overlays)
      (unless (eql (overlay-get ov 'markdown-ts-kitty-offset) offset)
        (setq changed t)
        (overlay-put ov 'markdown-ts-kitty-offset offset))
      (overlay-put ov 'markdown-ts-kitty-at-end (= pos (point-max)))
      (setq offset (+ offset (overlay-get ov 'kitty-graphics-rows))))
    (let* ((at-end (= pos (point-max)))
           ;; This stands in for the newline.  It holds real spaces, so that
           ;; Emacs clears these cells when they are used for text again.
           (width (apply #'max (mapcar (lambda (ov) (overlay-get ov 'kitty-graphics-cols))
                                       overlays)))
           (space (concat " \n"
                          (mapconcat (lambda (_) (make-string width ?\s))
                                     (number-sequence 1 (1- offset)) "\n")
                          (if at-end "" "\n"))))
      (put-text-property 0 (length space) 'face 'default space)
      ;; The first space is for the cursor when it is at the end of the line.
      (put-text-property 0 1 'cursor t space)
      (dolist (ov overlays)
        (pcase-dolist (`(,property . ,used) `((after-string . ,at-end)
                                              (display . ,(not at-end))))
          (let ((value (and used (eq ov (car overlays)) space)))
            (unless (equal (overlay-get ov property) value)
              (setq changed t)
              (overlay-put ov property value))))))
    changed))

(defun markdown-ts-kitty-images--text-row (pos window)
  "Return the row in WINDOW, from 0, where the text of the line ending at POS ends.
`posn-at-point' is off by one at POS itself if hidden markup precedes it,
so this looks at the last character that is visible."
  (let ((char (markdown-ts-kitty-images--last-visible pos)))
    (when-let* ((position (posn-at-point char window))
                (place (posn-col-row position)))
      ;; The space for the cursor wraps if the text fills the row.
      (if (and (not truncate-lines)
               (not (truncated-partial-width-window-p window))
               (>= (+ (car place) (char-width (char-after char)))
                   (1- (window-body-width window))))
          (1+ (cdr place))
        (cdr place)))))

(defun markdown-ts-kitty-images--position (function ov &optional window)
  "Return the screen position of OV in WINDOW, or nil if it is out of view.
Around advice for `kitty-graphics--overlay-screen-pos', given as FUNCTION,
which is used for images of other modes.  It would take hidden markup for
a folded section."
  (let ((offset (overlay-get ov 'markdown-ts-kitty-offset))
        (buffer (overlay-buffer ov)))
    (if (not (and offset buffer))
        (funcall function ov window)
      (with-current-buffer buffer
        (let ((window (or window (get-buffer-window)))
              (start (overlay-start ov)))
          (when-let* (((window-live-p window))
                      ((<= (window-start window) start (window-end window t)))
                      ((not (eq (get-char-property start 'invisible) 'outline)))
                      (row (markdown-ts-kitty-images--text-row
                            (if (overlay-get ov 'markdown-ts-kitty-at-end)
                                (point-max)
                              start)
                            window))
                      (edges (window-body-edges window)))
            (cons (+ (nth 1 edges) row 1 offset)
                  (+ 1 (car edges)
                     (kitty-graphics--window-line-number-width window)))))))))

;;;; Changes to how the package draws the images of this mode

(defvar markdown-ts-kitty-images--keep nil
  "Non-nil while images that are still on the screen must not be erased.")

(defun markdown-ts-kitty-images--refresh-overlay (function ov window bottom)
  "Draw OV in WINDOW, cut off at the edge if it does not fit.
Around advice for `kitty-graphics--refresh-overlay', given as FUNCTION.
BOTTOM is the bottom edge of WINDOW."
  (if (not (and (overlay-get ov 'markdown-ts-kitty-image)
                (eq kitty-graphics--active-backend 'kitty)
                (eq (kitty-graphics--effective-placement-mode) 'direct)))
      (funcall function ov window bottom)
    (let* ((position (kitty-graphics--overlay-screen-pos ov window))
           (file (overlay-get ov 'kitty-graphics-file))
           (id (overlay-get ov 'kitty-graphics-id))
           (cols (overlay-get ov 'kitty-graphics-cols))
           (rows (overlay-get ov 'kitty-graphics-rows))
           (visible (if position
                        (min rows (- (nth 3 (window-body-edges window))
                                     (car position) -1))
                      0))
           (placement (kitty-graphics--image-placement ov window))
           (old (cdr placement)))
      (cond
       ((< visible 1)
        (when placement
          (kitty-graphics--delete-image-placement ov placement)
          (kitty-graphics--forget-image-placement ov window)))
       ((and old (kitty-graphics--transmitted-p id)
             (equal (list (car position) (cdr position) cols visible)
                    (mapcar (lambda (key) (plist-get old key))
                            '(:row :col :cols :rows)))))
       ;; Else the package sends the image first, and refreshes again.
       ((kitty-graphics--ensure-transmitted file id)
        ;; Some terminals leave parts of a larger image behind.
        (when (and old (or (< visible (plist-get old :rows))
                           (< cols (plist-get old :cols))))
          (kitty-graphics--delete-image-placement ov placement))
        (let ((pid (kitty-graphics--record-image-placement
                    ov window (car position) (cdr position) cols visible nil))
              (pixels (and (< visible rows) (kitty-graphics--image-pixel-size file))))
          (if pixels
              (kitty-graphics--place-image
               id pid cols visible (car position) (cdr position)
               0 0 (car pixels)
               (max 1 (round (* (cdr pixels) (/ (float visible) rows)))))
            (kitty-graphics--place-image
             id pid cols visible (car position) (cdr position)))))))))

(defun markdown-ts-kitty-images--shown-p ()
  "Return non-nil if a visible window shows images of this mode."
  (seq-some (lambda (frame)
              (seq-some (lambda (window)
                          (buffer-local-value 'markdown-ts-kitty-images-mode
                                              (window-buffer window)))
                        (window-list frame 'nomini)))
            (visible-frame-list)))

(defun markdown-ts-kitty-images--inhibited-p (inhibited)
  "Keep drawing while the minibuffer is active.
Filter for the value INHIBITED of `kitty-graphics--refresh-inhibited-p'."
  (and inhibited (not (markdown-ts-kitty-images--shown-p))))

(defun markdown-ts-kitty-images--delete-placements (function ov)
  "Erase OV only where it is gone, when `markdown-ts-kitty-images--keep'.
Around advice for `kitty-graphics--delete-image-placements', FUNCTION."
  (if (not (and markdown-ts-kitty-images--keep
                (overlay-get ov 'markdown-ts-kitty-image)
                (eq kitty-graphics--active-backend 'kitty)))
      (funcall function ov)
    (dolist (placement (copy-sequence (overlay-get ov 'kitty-graphics-placements)))
      (let ((window (car placement)))
        (unless (and (window-live-p window)
                     (eq (window-buffer window) (overlay-buffer ov)))
          (kitty-graphics--delete-image-placement ov placement)
          (kitty-graphics--forget-image-placement ov window))))))

(defvar markdown-ts-kitty-images--cell-timer nil)

(defun markdown-ts-kitty-images--check-cell (terminal old)
  "Ask TERMINAL for its cell size, and update the images if it is not OLD."
  (when (and (terminal-live-p terminal) (eq terminal (frame-terminal)))
    (set-terminal-parameter terminal 'kitty-graphics-cell-w nil)
    (set-terminal-parameter terminal 'kitty-graphics-cell-h nil)
    (unless (equal old (kitty-graphics--cell-pixel-size))
      (dolist (window (window-list nil 'nomini))
        (with-current-buffer (window-buffer window)
          (when markdown-ts-kitty-images-mode
            (markdown-ts-kitty-images--update)))))))

(defun markdown-ts-kitty-images--window-change (function frame)
  "Do not make images blink when only windows of FRAME changed size.
Around advice for `kitty-graphics--on-window-change', given as FUNCTION."
  (let* ((resized (and (frame-live-p frame)
                       (not (equal (cons (frame-pixel-width frame)
                                         (frame-pixel-height frame))
                                   (frame-parameter frame 'kitty-graphics-pixel-size)))))
         ;; Emacs clears the terminal when that is resized.
         (markdown-ts-kitty-images--keep (not resized))
         (shown (markdown-ts-kitty-images--shown-p))
         (terminal (frame-terminal frame))
         (width (terminal-parameter terminal 'kitty-graphics-cell-w))
         (height (terminal-parameter terminal 'kitty-graphics-cell-h)))
    (funcall function frame)
    ;; Asking the terminal for its cell size takes long while it is being
    ;; resized, so use the old one, and check it when that is over.
    (when (and shown width height)
      (set-terminal-parameter terminal 'kitty-graphics-cell-w width)
      (set-terminal-parameter terminal 'kitty-graphics-cell-h height)
      (setq kitty-graphics--cell-pixel-width width
            kitty-graphics--cell-pixel-height height)
      (when resized
        (when (timerp markdown-ts-kitty-images--cell-timer)
          (cancel-timer markdown-ts-kitty-images--cell-timer))
        (setq markdown-ts-kitty-images--cell-timer
              (run-with-timer 1 nil #'markdown-ts-kitty-images--check-cell
                              terminal (cons width height)))))
    (when shown
      ;; Sooner than the package does it.
      (run-with-timer 0 nil (lambda ()
                              (setq kitty-graphics--force-redisplay t)
                              (kitty-graphics--refresh))))))

(defun markdown-ts-kitty-images--install ()
  "Adjust `kitty-graphics' for the images of this mode."
  (advice-add 'kitty-graphics--overlay-screen-pos :around
              #'markdown-ts-kitty-images--position)
  (advice-add 'kitty-graphics--refresh-overlay :around
              #'markdown-ts-kitty-images--refresh-overlay)
  (advice-add 'kitty-graphics--refresh-inhibited-p :filter-return
              #'markdown-ts-kitty-images--inhibited-p)
  (advice-add 'kitty-graphics--delete-image-placements :around
              #'markdown-ts-kitty-images--delete-placements)
  (advice-add 'kitty-graphics--on-window-change :around
              #'markdown-ts-kitty-images--window-change))

(defun markdown-ts-kitty-images--update ()
  "Show the images that should be visible now, and remove the others."
  (let ((window (markdown-ts-kitty-images--window))
        (graphical (markdown-ts-kitty-images--graphical-window)))
    (when (and graphical markdown-ts-inline-images
               (not (eq graphical markdown-ts-kitty-images--graphical)))
      (markdown-ts-kitty-images--draw-graphical graphical))
    (setq markdown-ts-kitty-images--graphical graphical)
    (when window
      ;; Left over from a graphical frame; a terminal shows them as a gap.
      (without-restriction
        (remove-overlays (point-min) (point-max) 'markdown-ts-image t)))
    (if (not (and window markdown-ts-inline-images))
        (when (fboundp 'kitty-graphics--remove-overlay)
          (markdown-ts-kitty-images--clear))
      (without-restriction
        (let ((pool (seq-filter (lambda (ov) (overlay-get ov 'markdown-ts-kitty-image))
                                (overlays-in (point-min) (point-max))))
              keep lines)
          (dolist (image (markdown-ts-kitty-images--find))
            (pcase-let* ((`(,pos ,file ,tag) image)
                         (box (markdown-ts-kitty-images--box file tag window))
                         (key (list file (car box) (kitty-graphics--cell-pixel-size)
                                    (file-attribute-modification-time
                                     (file-attributes file))))
                         (region (markdown-ts-kitty-images--region pos))
                         (same (seq-filter
                                (lambda (ov)
                                  (equal (overlay-get ov 'markdown-ts-kitty-image) key))
                                pool))
                         (ov (or (seq-find (lambda (ov)
                                             (and (= (overlay-start ov) (car region))
                                                  (= (overlay-end ov) (cdr region))))
                                           same)
                                 (car same))))
              (if ov
                  (progn
                    (setq pool (delq ov pool))
                    ;; Moving it avoids the flicker of drawing it again.
                    (unless (and (= (overlay-start ov) (car region))
                                 (= (overlay-end ov) (cdr region)))
                      (move-overlay ov (car region) (cdr region))))
                (when (setq ov (markdown-ts-kitty-images--show pos file box))
                  (overlay-put ov 'markdown-ts-kitty-image key)))
              (when ov
                (push ov keep)
                (push ov (alist-get pos lines)))))
          (markdown-ts-kitty-images--clear keep)
          (pcase-dolist (`(,pos . ,overlays) lines)
            (markdown-ts-kitty-images--layout pos (nreverse overlays)))
          ;; Refresh even if the images are the same, as text may have moved.
          (kitty-graphics--schedule-refresh t))))))

(defun markdown-ts-kitty-images--current-state ()
  "Return a value that changes when the images may need an update."
  (let ((window (markdown-ts-kitty-images--window)))
    (list (buffer-chars-modified-tick)
          markdown-ts-inline-images
          (markdown-ts-kitty-images--graphical-window)
          ;; Hiding markup can turn a wrapped line into a single one.
          (copy-sequence (if (listp buffer-invisibility-spec) buffer-invisibility-spec))
          (and window (list (window-body-width window)
                            (markdown-ts-kitty-images--height window))))))

(defun markdown-ts-kitty-images--schedule (&rest _)
  "Update the images soon, if something changed."
  (let ((state (markdown-ts-kitty-images--current-state)) (buffer (current-buffer)))
    (unless (equal state markdown-ts-kitty-images--state)
      (setq markdown-ts-kitty-images--state state)
      (when (timerp markdown-ts-kitty-images--timer)
        (cancel-timer markdown-ts-kitty-images--timer))
      (setq markdown-ts-kitty-images--timer
            (run-with-timer
             0.1 nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (bound-and-true-p markdown-ts-kitty-images-mode)
                     (markdown-ts-kitty-images--update))))))))))

;;;###autoload
(define-minor-mode markdown-ts-kitty-images-mode
  "Show images in `markdown-ts-mode' in a terminal, with `kitty-graphics-mode'."
  :lighter nil
  (if markdown-ts-kitty-images-mode
      (progn
        (with-eval-after-load 'kitty-graphics
          (markdown-ts-kitty-images--install))
        (setq markdown-ts-kitty-images--state nil)
        (add-hook 'post-command-hook #'markdown-ts-kitty-images--schedule nil t)
        (add-hook 'window-configuration-change-hook
                  #'markdown-ts-kitty-images--schedule nil t))
    (remove-hook 'post-command-hook #'markdown-ts-kitty-images--schedule t)
    (remove-hook 'window-configuration-change-hook
                 #'markdown-ts-kitty-images--schedule t)
    (when (timerp markdown-ts-kitty-images--timer)
      (cancel-timer markdown-ts-kitty-images--timer))
    (when (fboundp 'kitty-graphics--remove-overlay)
      (markdown-ts-kitty-images--clear))))

(provide 'markdown-ts-kitty-images)

;;; markdown-ts-kitty-images.el ends here
