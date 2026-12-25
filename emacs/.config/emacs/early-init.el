;;; early-init.el --- Pre-GUI, pre-package startup settings -*- lexical-binding: t; -*-

;;; Package manager {{{
;; Elpaca replaces package.el, so keep it from activating.
(setq package-enable-at-startup nil)

;; Uncomment when profiling, then run M-x use-package-report.
;; (setq use-package-compute-statistics t)
;; }}}

;;; Warnings {{{
;; Some older packages lack a lexical-binding cookie. Only their authors can fix it.
(setq warning-inhibit-types '((files missing-lexbind-cookie)))
;; }}}

;;; Startup speed {{{
;; Effectively no GC, and no file name handlers, while loading init.
(defvar my/file-name-handler-alist file-name-handler-alist
  "Original `file-name-handler-alist', restored after startup.")

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6
      file-name-handler-alist nil)

(defun my/restore-startup-settings ()
  "Undo the temporary startup settings."
  (setq gc-cons-percentage 0.1)
  ;; gcmh (in init.el) sets the threshold and collects while idle. This is
  ;; only a fallback, in case it isn't running (yet).
  (unless (bound-and-true-p gcmh-mode)
    (setq gc-cons-threshold (* 16 1024 1024)))
  ;; Merge rather than overwrite, to keep handlers added during init.
  (setq file-name-handler-alist
        (delete-dups (append file-name-handler-alist
                             my/file-name-handler-alist))))

(add-hook 'emacs-startup-hook #'my/restore-startup-settings)
;; }}}

;;; Runtime performance {{{
;; https://emacsredux.com/blog/2026/04/07/stealing-from-the-best-emacs-configs/
;; Assume left-to-right text. Remove these two if you edit Arabic, Hebrew, etc.
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; Skip fontification while input is pending.
(setq redisplay-skip-fontification-on-input t)

;; Don't render cursors in unfocused windows.
(setq-default cursor-in-non-selected-windows nil)

;; Read LSP output in bigger chunks. Emacs also enlarges the pipe to this
;; size, which fails above /proc/sys/fs/pipe-max-size (1 MB by default) and
;; leaves the 64 KB default, so don't go higher.
(setq read-process-output-max (* 1024 1024))
;; }}}

;;; Frames {{{
;; Turn the bars off before the first frame is drawn, instead of drawing it
;; and then redrawing it without them. Keeps the modes in sync, too.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)
;; Setting the variables above isn't enough in `emacs -nw': the terminal frame
;; already has a menu bar.  Removing it later in startup clears the whole
;; screen, which shows as a dark flicker.  So remove it here, before anything
;; is drawn.
(menu-bar-mode -1)
;; Don't resize the frame when fonts or bars change during startup.
(setq frame-inhibit-implied-resize t)
;; }}}

;;; Environment {{{
;; Must be set before lsp-mode is compiled *and* loaded, so it stays here.
(setenv "LSP_USE_PLISTS" "true")
;; }}}

;;; early-init.el ends here
