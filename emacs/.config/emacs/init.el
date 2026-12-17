;; -*- lexical-binding: t; -*-
;; {{{ Package/Lisp management

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (setq straight-check-for-modifications '(find-when-checking
                                           check-on-save)
        straight-vc-git-default-clone-depth 2)
  (load bootstrap-file nil 'nomessage))

(setq straight-use-package-by-default t)
(straight-use-package 'use-package)

;; PACKAGE.el
;; Initialize package sources
;; (setq package-archives '(("melpa" . "https://melpa.org/packages/")
;;                          ("nognu" . "https://elpa.nongnu.org/nongnu/")
;;                          ("elpa" . "https://elpa.gnu.org/packages/")))
;; Ensure that all packages are installed
;; (require 'use-package-ensure)
;; (setq use-package-always-ensure t)

;; Used to update the package from upgrade_system bash function
(use-package auto-package-update
  :config
  ;; Delete the old version on updates.
  (setq auto-package-update-delete-old-versions t))

(add-to-list 'load-path (concat user-emacs-directory "/lisp"))
(require 'functions)
;; }}}
;; Defining variables {{{
(defconst my/notes-dir (concat (getenv "NOTES_ORG_HOME") "/") "Notes directory")
(defconst my/papers-notes-dir (concat my/notes-dir "references") "Papers notes directory")
;; }}}
;; Better defaults {{{
;; Use y/n for yes/no prompts
(fset 'yes-or-no-p 'y-or-n-p)
(setopt use-short-answers t)
;; Exit emacs without getting a prompt to kill processes
(setq confirm-kill-processes nil)
;; Ediff mode
(setq ediff-split-window-function 'split-window-horizontally
      ediff-window-setup-function 'ediff-setup-windows-plain)
(add-hook 'ediff-mode-hook (lambda () (golden-ratio-mode 0)))
;; Load the newest version of a file
(setq  load-prefer-newer t)
;; Revert buffer when the file changes on disk
(auto-revert-mode 1)
;; Place point where it was lastly placed when visiting a file
;; https://www.emacswiki.org/emacs/SavePlace
(save-place-mode 1)
;; Use /path1/file /path2/file instead of file file<2> for buffer names of files for same name
(setq uniquify-buffer-name-style 'forward)
(setq inhibit-startup-message t      ;; No startup message
      server-client-instructions nil ;; Suppress "When done with this frame, type C-x 5 0" message when using emacsclient
      )
;; Better help
(use-package helpful)

;; Remove UI
(dolist (mode
         '(scroll-bar-mode        ; Disable visible scrollbar
           tool-bar-mode          ; Disable the toolbar
           tooltip-mode           ; Disable tooltips
           menu-bar-mode          ; Disable the menu bar
           set-fringe-mode))      ; Remove the extra finges at the left
  (funcall mode 0))

;; Persist history over Emacs restarts.
(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode)
  :config
  (setq history-length 1000)
  (setq history-delete-duplicates t)
  )

;; Backups
(setq backup-by-copying t    ; Don't delink hard links
      version-control t      ; Use version numbers on backups
      delete-old-versions t  ; Automatically delete excess backups
      kept-new-versions 20   ; how many of the newest versions to keep
      kept-old-versions 5    ; and how many of the old
      )

(use-package no-littering
  :custom
  (auto-save-file-name-transforms `((".*" ,(no-littering-expand-var-file-name "auto-save/") t)))
  (custom-file (no-littering-expand-etc-file-name "custom.el") "Place Emacs generated variables somewhere else, and don't load them")
  :config
  ;; Setup undo, backup, and auto-save files
  (no-littering-theme-backups)

  ;; Create a savehistory file for each daemon, so they don't complain about stealing it from each other
  (when (daemonp) (setq savehist-file (concat user-emacs-directory "var/savehist_" (daemonp) ".el")))
  )

;; Bindings
(global-set-key (kbd "C-x C-b") 'ibuffer)

(use-package openwith
  :config
  (setq openwith-associations
        (list
         (list (openwith-make-extension-regexp
                '("mpg" "mpeg" "mp3" "mp4"
                  "avi" "wmv" "wav" "mov" "flv"
                  "ogm" "ogg" "mkv")) "mpv" '(file))
         (list (openwith-make-extension-regexp
                '("pdf" "epub" "djvu")) "okular" '(file))
         (list (openwith-make-extension-regexp
                '("markdown")) (getenv "EDITOR_GUI") '(file))
         ))
  (openwith-mode t))
;; }}}
;; Appearance {{{

;; Emacs, recenter the screen after reaching the edge,
;; disable that by making it move with the screen with n lines
(setq scroll-margin 5)
(setq scroll-conservatively 5)

;; Prioritize vertical on horizontal split
(setq split-width-threshold 80)

;; Enable line numbers for some modes
(dolist (mode '(text-mode-hook
                prog-mode-hook
                conf-mode-hook))
  (add-hook mode (lambda ()
                   (display-line-numbers-mode)
                   (setq display-line-numbers 'relative))))

;; Show column number
(column-number-mode 1)
;; Treat each long line as multiple screen lines
(global-visual-line-mode 1)

;; Line wrapping
(setq-default fill-column 100)
;; Highlight current line
(global-hl-line-mode 1)

(use-package modus-themes
  :config
  (setq modus-themes-bold-constructs t
        modus-themes-italic-constructs t
        modus-themes-common-palette-overrides
        ;; Changing code & verbatim emphasis
        '((fg-prose-code magenta-warmer)
          (bg-prose-code bg-dim)
          (fg-prose-verbatim green-cooler)
          (bg-prose-verbatim bg-dim)))

  (load-theme 'modus-operandi-tinted :no-confirm)
  )



(setq my/default-font "Firacode Nerd Font")
(set-face-attribute 'default nil :family my/default-font :height 120)
;; fallback font for italics
(set-face-attribute 'italic nil :family "DejaVu Sans Mono" :height 120 :slant 'italic)

(use-package doom-modeline
  :custom
  (doom-modeline-buffer-file-name-style 'relative-from-project "Show full path")
  (doom-modeline-buffer-encoding 'nondefault "Only show file encoding if it's non-UTF-8")
  (doom-modeline-modal-icon t) ;; Use icon instead of word for evil state
  :hook (after-init . doom-modeline-mode))
;; Minor mode to show total matches during search in modeline
(use-package anzu :after isearch-mode)
(use-package evil-anzu :after evil :config (global-anzu-mode +1))

;; Balance balance window margins
(use-package olivetti
  :disabled)

;; Icons for doom-modeline
(use-package nerd-icons
  :disabled
  :config
  ;; Add a glyph for hypothesis links
  (add-to-list 'nerd-icons-url-alist '("^\\(https?://\\)?\\(www\\.\\)?hyp\\.is" nerd-icons-mdicon "nf-md-alpha_h_box"))
  (unless (package-installed-p 'nerd-icons)
    (nerd-icons-install-fonts))
  )

;; Insert text content using links
(use-package org-transclusion
  :after org
  :custom (org-transclusion-exclude-elements '(property-drawer planning))
  :config
  ;; This package breaks indentation on yanked text
  ;; Enable it only for files that has #+transclude:
  (defun my/maybe-enable-org-transclusion ()
    (when (save-excursion
            (goto-char (point-min))
            (re-search-forward "^#\\+transclude:" nil t))
      (org-transclusion-mode 1)))
  (add-to-list 'org-transclusion-extensions 'org-transclusion-indent-mode)
  (require 'org-transclusion-indent-mode)
  (org-transclusion-indent-mode) ;; Support org-indent-mode
  (add-hook 'org-mode-hook #'my/maybe-enable-org-transclusion)

  (defvar-local my/org-transclusion--return nil
    "Marker in the synthesis buffer to refresh after editing the source.")

  (defun my/org-transclusion--refresh ()
    (when-let* ((m my/org-transclusion--return)
                (buf (marker-buffer m)))
      (with-current-buffer buf
        (save-excursion
          (goto-char m)
          (when (get-char-property (point) 'org-transclusion-type)
            (org-transclusion-refresh))))))

  (defun my/org-transclusion-edit-source ()
    "Edit the whole source of the transclusion at point.
Opens the source region in a narrowed indirect buffer; the
transclusion is refreshed on save or when the buffer is closed."
    (interactive)
    (let* ((src-ov (or (get-text-property (point) 'org-transclusion-pair)
                       (user-error "Not in a transclusion")))
           (src-buf (overlay-buffer src-ov))
           (beg (overlay-start src-ov))
           (end (overlay-end src-ov))
           (ret (point-marker))
           (edit-buf (make-indirect-buffer
                      src-buf
                      (generate-new-buffer-name
                       (format "*edit %s*" (buffer-name src-buf)))
                      t)))
      (with-current-buffer edit-buf
        (narrow-to-region beg end)
        (goto-char beg)
        (setq my/org-transclusion--return ret)
        (add-hook 'after-save-hook #'my/org-transclusion--refresh nil t)
        (add-hook 'kill-buffer-hook #'my/org-transclusion--refresh nil t)
        (local-set-key (kbd "C-c C-c") #'my/org-transclusion-edit-finish)
        )
      (pop-to-buffer edit-buf)))

  (defun my/org-transclusion-edit-finish ()
    "Save the source and close the edit buffer."
    (interactive)
    (save-buffer)
    (kill-buffer-and-window))

  (with-eval-after-load 'org-transclusion
    (keymap-set org-transclusion-map "E" #'my/org-transclusion-edit-source))

  ;; Fix: yanked text isn't indented by org-indent-mode until you type.
  ;;
  ;; When org-transclusion-mode turns on, it adds `line-prefix' and
  ;; `wrap-prefix' to the buffer-local `yank-excluded-properties'.  Those
  ;; are the properties org-indent-mode uses to draw indentation.  So on
  ;; every yank:
  ;;   1. the text is inserted,
  ;;   2. org-indent's after-change hook adds line-prefix/wrap-prefix,
  ;;   3. `insert-for-yank' then strips them again as "excluded" properties,
  ;; and the indentation only reappears when the next edit triggers
  ;; org-indent's refresh.
  ;;
  ;; This hook removes those two properties from the excluded list, so
  ;; org-indent's prefixes survive the yank.  org-transclusion's own
  ;; properties (org-transclusion-*) stay excluded, so copying from a
  ;; transclusion still won't paste transclusion markers.  Any stale
  ;; prefixes carried in the copied text are harmless: org-indent
  ;; recomputes them on insertion.
  (add-hook 'org-transclusion-mode-hook
            (defun my/org-transclusion-keep-indent-props ()
              ;; The mode hook also runs when the mode is turned off, so
              ;; only act when turning on.  `yank-excluded-properties' can
              ;; also be t (exclude everything); leave that case alone.
              (when (and org-transclusion-mode (listp yank-excluded-properties))
                ;; Buffer-local, so other buffers are unaffected.  The mode
                ;; hook runs after org-transclusion has added its entries,
                ;; so they are present to be removed here.
                (setq-local yank-excluded-properties
                            (seq-difference yank-excluded-properties
                                            '(line-prefix wrap-prefix))))))
  )

(use-package context-notes
  :straight nil
  :after org
  :custom
  context-notes-rules
  '(("vd" ("data_format_tools.org"  "Multi-format" "View" "Bindings"))
    ("file:COMMIT_EDITMSG" ("git.org" "Guidelines"))
    ("dir:references" ("reading.org" "In papers"))
    ("jupyter-notebook" ("jupyter_notebook.org"))))

;; Unfolding an item with emojis is slow, this package fixes this problem
;; (use-package emojify
;;   :disabled
;;   :hook (after-init . global-emojify-mode)
;;   :config)

;; Highlight matching braces
(use-package paren
  :ensure nil
  :custom
  (show-paren-delay 0)
  :config (show-paren-mode 1)
  )

;; }}}
;; Editing {{{
;; Trims spaces from end of line
(use-package ws-butler
  :straight (:type git :host github :repo "emacsmirror/nongnu_elpa" :branch "elpa/ws-butler")
  :hook ((text-mode . ws-butler-mode)
         (prog-mode . ws-butler-mode)))

(use-package elec-pair
  :ensure nil
  :hook (emacs-lisp-mode . (lambda ()
                             (setq-local electric-pair-preserve-balance t)))
  :custom
  (electric-pair-preserve-balance nil)
  :config
  (electric-pair-mode t)

  ;; ---------- Case 1: don't pair when text follows the cursor ----------
  (defun my/ignore-elec-pairs (c)
    "Return non-nil to inhibit pairing of C.
Called after C has been inserted, so `following-char' is the char after it
and (char-before (1- (point))) is the char before it."
    (or
     ;; no $ pairing inside org src blocks
     (and (eq c ?$)
          (derived-mode-p 'org-mode)
          (org-in-src-block-p))
     ;; a quote typed right after a word char is a closing quote / apostrophe
     (and (or (eq (char-syntax c) ?\") (eq c ?'))
          (let ((prev (char-before (1- (point)))))
            (and prev (memq (char-syntax prev) '(?w ?_)))))
     ;; only pair if followed by eol, whitespace, a closer, punctuation or a quote
     (not (or (eolp)
              (memq (char-syntax (following-char)) '(?\s ?\) ?. ?\"))))))

  (setq electric-pair-inhibit-predicate #'my/ignore-elec-pairs)

  ;; ---------- org / LaTeX: cases 2, 3 and 4 ----------
  (defvar my/display-math-indent 4
    "Indentation of the body of a $$ ... $$ block, relative to the $$.")

  (defun my/org-dollar ()
    "Insert $; turn an empty $|$ into $$|$$."
    (interactive)
    (if (and (eq (char-before) ?$)
             (eq (char-after) ?$)
             (not (eq (char-before (1- (point))) ?$))
             (not (eq (char-after (1+ (point))) ?$))
             (not (org-in-src-block-p)))
        (progn (insert "$")
               (save-excursion (insert "$")))
      (call-interactively #'self-insert-command)))

  (defun my/org-quote ()
    "Insert ', pairing it according to `my/ignore-elec-pairs'."
    (interactive)
    (if (and (eq (char-after) ?')
             (not (bolp))
             (not (eq (char-syntax (char-before)) ?\s)))
        ;; closing an existing pair: step over it
        (forward-char)
      (call-interactively #'self-insert-command)
      (unless (or (org-in-src-block-p)
                  (my/ignore-elec-pairs ?'))
        (save-excursion (insert "'")))))

  (defun my/org-return ()
    "Open $$|$$ into a three-line display-math block, else `org-return'."
    (interactive)
    (if (and (looking-back "\\$\\$" (max (point-min) (- (point) 2)))
             (looking-at-p "\\$\\$"))
        (let ((col (save-excursion (backward-char 2) (current-column))))
          (insert "\n")
          (save-excursion
            (insert "\n")
            (indent-to col))  ; closing $$ lines up with the opening one
          (indent-to (+ col my/display-math-indent)))
      (call-interactively #'org-return)))

  (with-eval-after-load 'org
    (modify-syntax-entry ?$ "\"" org-mode-syntax-table)
    (define-key org-mode-map (kbd "$")   #'my/org-dollar)
    (define-key org-mode-map (kbd "'")   #'my/org-quote)
    (define-key org-mode-map (kbd "RET") #'my/org-return))
  )


(use-package flycheck)

;; Spell checking
(use-package flyspell
  :ensure nil
  :custom
  ;; Showing error messages slows down using flyspell-buffer
  (flyspell-issue-message-flag t)
  :hook (;; Enable spelling mode for files
         ;; Enable flyspell for comments and strings only in programming modes
         (text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode)
         (evil-collection-setup . (lambda (mode-keymaps &rest _rest)
                                    ;; Remove annoying bindings
                                    (evil-define-key nil flyspell-mode-map (kbd "C-,") nil)
                                    (evil-define-key nil flyspell-mode-map (kbd "C-M-i") nil)

                                    ;; Correct last misspelled word
                                    (evil-define-key 'insert flyspell-mode-map "\C-l"  'flyspell-auto-correct-previous-word)
                                    ;; Spell checking toggle with yos
                                    (evil-collection-define-operator-key 'yank 'global-map "os" #'flyspell-mode)
                                    )))
  )


(with-eval-after-load "ispell"
  ;; Use hunspell instead of ispell
  (setq ispell-program-name (executable-find "hunspell"))
  (setq ispell-personal-dictionary (getenv "DICPATH"))
  (setq ispell-alternate-dictionary ispell-personal-dictionary)
  ;; Allow for correct spell checking for couldn in couldn't
  (setq ispell-local-dictionary-alist
        '(("en_US"
           "[[:alpha:]]"      ; casechars
           "[^[:alpha:]]"     ; not-casechars
           "['’]"             ; otherchars: straight AND curly apostrophe
           nil                ; many-otherchars-p
           ("-d" "en_US")     ; args passed to hunspell
           nil
           utf-8)))

  (setq ispell-dictionary "en_US")
  )

(defun my/save-word-to-dictionary ()
  (interactive)
  (let ((current-location (point))
        (word (flyspell-get-word)))
    (when (consp word)
      (flyspell-do-correct 'save nil (car word) current-location (cadr word) (caddr word) current-location))
    (message "Word \"%s\" added to dictionary." (car word))
    )
  )

(defun my/remove-word-from-dictionary ()
  (interactive)
  (let ((word (thing-at-point 'word)))
    (with-temp-file (getenv "DICPATH")
      (insert-file-contents (getenv "DICPATH"))
      (goto-char (point-min))
      (while (re-search-forward (concat "^" word "$") nil t)
        (kill-whole-line)))
    (message "Word \"%s\" removed from dictionary." word)))

;; Add vim's binding
(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "zg")  #'my/save-word-to-dictionary)
  (evil-define-key 'normal 'global (kbd "zw")  #'my/remove-word-from-dictionary)
  )

;; Expands on conf-mode for i3 config files
(use-package i3wm-config-mode
  :custom
  indent-line-function (lambda () "noindent") "Disable auto-indentation"
  :config
  ;; Enable mode for sway config files as well
  (add-to-list 'auto-mode-alist '("/sway/.*config.*/" . i3wm-config-mode))
  (add-to-list 'auto-mode-alist '("/sway/config\\'" . i3wm-config-mode))
  )

(use-package crontab-mode
  :init
  (add-to-list 'auto-mode-alist '("\\.cron\\'" . crontab-mode)))

;; Snippet engine
(use-package yasnippet
  :custom
  (yas-snippet-dirs (list (concat user-emacs-directory "snippets")))
  :config
  (yas-global-mode t)
  (use-package yasnippet-snippets)

  ;; Functions Used by Git snippets (e.g., feat)
  (defun my/yas-scope-paren (paren)
    "Return PAREN, or \"\" once field 1 was left empty."
    (let* ((snippet (car (yas-active-snippets)))
           (field (and snippet (yas--snippet-active-field snippet))))
      (if (and (equal yas-text "")
               field
               (not (eql (yas--field-number field) 1)))
          ""
        paren)))

  (defun my/yas-refresh-mirrors ()
    "Update the mirrors of the current snippet; insert nothing."
    (let ((snippet (car (yas-active-snippets))))
      (when snippet (yas--update-mirrors snippet)))
    nil)
  )

(use-package abbrev
  :straight nil
  :ensure nil
  :custom
  (save-abbrevs 'silently)
  :config
  (setq-default abbrev-mode t)
  (setq abbrev-list '(("latex" "LaTeX" nil 1)))

  (define-abbrev-table 'latex-mode-abbrev-table
    abbrev-list)

  (define-abbrev-table 'org-mode-abbrev-table
    abbrev-list)
  )

;; Source https://tony-zorman.com/posts/join-lines-comments.html
(defun delete-indentation (&optional arg beg end)
  "Join this line to previous and fix up whitespace at join.
If there is a fill prefix, delete it from the beginning of this
line.
With prefix ARG, join the current line to the following line.
When BEG and END are non-nil, join all lines in the region they
define.  Interactively, BEG and END are, respectively, the start
and end of the region if it is active, else nil.  (The region is
ignored if prefix ARG is given.)

When joining lines, smartly delete comment beginnings, such that one
does not have to do this by oneself."
  (interactive
   (progn (barf-if-buffer-read-only)
          (cons current-prefix-arg
                (and (use-region-p)
                     (list (region-beginning) (region-end))))))
  ;; Consistently deactivate mark even when no text is changed.
  (setq deactivate-mark t)
  (if (and beg (not arg))
      ;; Region is active.  Go to END, but only if region spans
      ;; multiple lines.
      (and (goto-char beg)
           (> end (line-end-position))
           (goto-char end))
    ;; Region is inactive.  Set a loop sentinel
    ;; (subtracting 1 in order to compare less than BOB).
    (setq beg (1- (line-beginning-position (and arg 2))))
    (when arg (forward-line)))
  (let ((prefix (and (> (length comment-start) 0)
                     (regexp-quote comment-start))))
    (while (and (> (line-beginning-position) beg)
                (forward-line 0)
                (= (preceding-char) ?\n))
      (if (save-excursion (forward-line -1) (eolp))
          (delete-char -1)
        (delete-char -1)
        ;; If the appended line started with the fill prefix, delete it.
        (let ((prev-comment?            ; Don't delete the start of a comment.
               (save-excursion
                 (back-to-indentation)
                 (looking-at prefix))))
          (delete-horizontal-space)
          (while (and prev-comment? prefix (looking-at prefix))
            (replace-match "" t t))
          (fixup-whitespace))))))

;; Auto completion
(use-package corfu
  :custom
  (corfu-cycle t)                 ; Allows cycling through candidates
  (corfu-auto t)                  ; Enable auto completion
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.0)
  (corfu-popupinfo-delay '(0.5 . 0.2))
  (corfu-preview-current 'insert) ; Do not preview current candidate
  (corfu-preselect-first nil)
  (corfu-on-exact-match nil)      ; Don't auto expand tempel snippets

  ;; Optionally use TAB for cycling, default is `corfu-complete'.
  :bind (:map corfu-map
              ("C-n"        . corfu-next)
              ("C-p"      . corfu-previous)
              ("C-m" . corfu-insert))

  :init
  (global-corfu-mode)
  (corfu-history-mode)
  (corfu-popupinfo-mode) ; Popup completion info
  :config
  (add-hook 'eshell-mode-hook
            (lambda () (setq-local corfu-quit-at-boundary t
                                   corfu-quit-no-match t
                                   corfu-auto nil)
              (corfu-mode))))

(use-package kind-icon
  :after corfu
  :custom
  (kind-icon-default-face 'corfu-default) ; to compute blended backgrounds correctly
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter)
  (add-hook 'my-completion-ui-mode-hook
   	        (lambda ()
   	          (setq completion-in-region-function
   		              (kind-icon-enhance-completion
   		               completion-in-region-function))))
  )

;; Use company backends for Corfu
(use-package company)

(use-package cape
  :bind ("C-c f" . cape-file)
  :init
  ;; Add `completion-at-point-functions', used by `completion-at-point'.
  (defalias 'dabbrev-after-2 (cape-capf-prefix-length #'cape-dabbrev 2))

  (add-to-list 'completion-at-point-functions 'dabbrev-after-2 t)
  (cl-pushnew #'cape-file completion-at-point-functions)
  :config
  ;; Silence then pcomplete capf, no errors or messages!
  (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-silent)

  ;; Ensure that pcomplete does not write to the buffer
  ;; and behaves as a pure `completion-at-point-function'.
  (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-properties)

  (use-package yasnippet-capf
    :after cape
    :config
    (add-to-list 'completion-at-point-functions #'yasnippet-capf))

  ;; {{{ Allow id auto-completion with [[]]
  (defvar my/org-id--file-cache (make-hash-table :test #'equal)
    "FILE -> (MTIME . CANDIDATES).")

  (defvar my/org-id--todo-re
    (concat "\\`" (regexp-opt '("TODO" "NEXT" "WAIT" "DONE" "CANCELLED")) "[ \t]+")
    "Leading keywords to strip from headings. Adjust to your setup.")

  (defun my/org-id--clean-heading (h)
    (let ((case-fold-search nil))
      (setq h (replace-regexp-in-string my/org-id--todo-re "" h))
      (setq h (replace-regexp-in-string "\\`\\[#.\\][ \t]+" "" h))
      (setq h (replace-regexp-in-string "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" h))
      (string-trim h)))

  (defun my/org-id--scan-file (file)
    "Return (TITLE . ID) pairs in FILE without visiting it in org-mode."
    (let (cands file-id file-title heading)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (let ((case-fold-search t))
          (while (re-search-forward
                  (concat "^\\(?:\\(\\*+\\)[ \t]+\\(.*\\)"      ; heading
                          "\\|[ \t]*:ID:[ \t]+\\(\\S-+\\)"      ; ID property
                          "\\|#\\+title:[ \t]*\\(.*\\)\\)")     ; file title
                  nil t)
            (cond
             ((match-beginning 1) (setq heading (match-string 2)))
             ((match-beginning 3)
              (if heading
                  (push (cons (my/org-id--clean-heading heading) (match-string 3)) cands)
                (setq file-id (match-string 3))))
             ((and (match-beginning 4) (not heading))
              (setq file-title (string-trim (match-string 4))))))))
      (when file-id
        (push (cons (or file-title (file-name-base file)) file-id) cands))
      cands))

  (defun my/org-id--candidates ()
    (unless org-id-locations (org-id-locations-load))
    (let (all)
      (dolist (file (delete-dups
                     (if (hash-table-p org-id-locations)
                         (hash-table-values org-id-locations)
                       (mapcar #'car org-id-locations))))
        (when-let* ((attrs (file-attributes file)))
          (let ((mtime (file-attribute-modification-time attrs))
                (cached (gethash file my/org-id--file-cache)))
            (unless (equal (car cached) mtime)
              (setq cached (cons mtime (my/org-id--scan-file file)))
              (puthash file cached my/org-id--file-cache))
            (setq all (append (cdr cached) all)))))
      all))

  (defun my/org-id-capf ()
    "Complete Org ID links after `[['."
    (when (looking-back "\\[\\[\\([^]\n]*\\)" (line-beginning-position))
      (let ((beg (match-beginning 1))
            (cands (my/org-id--candidates)))
        (list beg (point) cands
              :exclusive 'no
              :annotation-function (lambda (_) " id")
              :exit-function
              (lambda (str _status)
                (when-let* ((id (cdr (assoc str cands))))
                  (delete-region (- (point) (length str) 2) (point))
                  (when (looking-at "\\]\\]") (delete-char 2)) ; electric-pair leftovers
                  (insert (org-link-make-string (concat "id:" id) str))))))))

  (add-hook 'org-mode-hook
            (lambda ()
              (require 'org-id)
              (add-hook 'completion-at-point-functions #'my/org-id-capf nil t)))

  ;; Headline auto-completion within buffer within []
  (defun my/org-headline-link-capf ()
    "Complete headlines inside single [...] and turn them into [[*Heading]]."
    (when (and (derived-mode-p 'org-mode)
               ;; A single [ (not preceded by another [) with no brackets
               ;; between it and point.
               (looking-back "\\(?:^\\|[^[]\\)\\(\\[\\)\\(\\*?\\)\\([^][\n]*\\)"
                             (line-beginning-position))
               ;; Must be closed by a single ] (as elec-pair inserts),
               ;; not by ]].
               (save-excursion
                 (skip-chars-forward "^][\n")
                 (and (eq (char-after) ?\])
                      (not (eq (char-after (1+ (point))) ?\]))))
               ;; Don't trigger in checkboxes [ ], [X] or footnotes [fn:...].
               (not (string-match-p "\\`\\(?: \\|X\\'\\|-\\'\\|fn:\\)"
                                    (match-string 3))))
      (let* ((open (match-beginning 1))
             (beg (match-beginning 3))
             (end (save-excursion (skip-chars-forward "^]\n") (point)))
             (headlines
              (delete-dups
               (org-with-wide-buffer
                (org-map-entries
                 (lambda () (org-get-heading t t t t)))))))
        (list beg end headlines
              :exclusive 'no
              :annotation-function (lambda (_) " heading")
              ;; Turn [Heading] into [[*Heading]].
              :exit-function
              (lambda (str status)
                (when (memq status '(finished exact sole))
                  (let ((close (save-excursion
                                 (skip-chars-forward "^]\n")
                                 (1+ (point)))))
                    (delete-region open close)
                    (goto-char open)
                    (insert (format "[[*%s]]" str)))))))))

  (defun my/org-setup-headline-link-capf ()
    ;; Depth -90 puts it ahead of Org's own pcomplete capf.
    (add-hook 'completion-at-point-functions
              #'my/org-headline-link-capf -90 t))

  (add-hook 'org-mode-hook #'my/org-setup-headline-link-capf)
  )

(use-package evil
  :init
  ;; Needs to be initialized before evil loads
  ;; Y is y$
  (setq evil-want-Y-yank-to-eol t)
  :demand t
  :custom
  ;; Needed by evil-collection
  (evil-want-keybinding nil)
  ;; Use evil search module
  (evil-search-module 'evil-search)
  ;; Use <C-u> to scroll up
  (evil-want-C-u-scroll t)
  (evil-want-C-u-delete t)
  ;; Adjust splitting position
  (evil-split-window-below t)
  (evil-vsplit-window-right t)
  ;; Needed for redo functionality
  (evil-undo-system 'undo-tree)
  ;; Don't show previous command at  prompt
  (evil-want-empty-ex-last-command nil)
  ;; Yank the replaced text after pasting
  (evil-kill-on-visual-paste t)

  ;; Tab width
  (tab-width 2)
  (evil-shift-width tab-width)
  (indent-tabs-mode nil)
  (tab-always-indent nil)
  :config
  (evil-mode 1)

  ;; Support Ibeam cursor for insert mode in the terminal
  (use-package evil-terminal-cursor-changer
    :after evil
    :config
    (unless (display-graphic-p)
      (require 'evil-terminal-cursor-changer)
      (evil-terminal-cursor-changer-activate) ; or (etcc-on)
      )
    )

  ;; {{{ Preserve visual mode after shifting (pressing < or >)
  (defun my/evil-shift-right-visual (&optional count)
    "Shift the visual selection right and keep it selected."
    (interactive "p")
    (evil-shift-right evil-visual-beginning evil-visual-end count)
    (evil-normal-state)
    (evil-visual-restore))

  (defun my/evil-shift-left-visual (&optional count)
    "Shift the visual selection left and keep it selected."
    (interactive "p")
    (evil-shift-left evil-visual-beginning evil-visual-end count)
    (evil-normal-state)
    (evil-visual-restore))

  (define-key evil-visual-state-map (kbd ">") #'my/evil-shift-right-visual)
  (define-key evil-visual-state-map (kbd "<") #'my/evil-shift-left-visual)
  ;; }}}

  ;; Don't enable Corfu in evil's ex prompt (keep it for other minibuffers)
  (setq global-corfu-minibuffer
        (lambda ()
          (not (or (bound-and-true-p vertico--input)
                   (eq (current-local-map) read-passwd-map)
                   (eq (current-local-map) evil-ex-completion-map)))))

  ;; Swap C-? & C-h
  (evil-define-key '(normal insert) 'global  (kbd "C-?") 'help-command)  ;; Bind C-? to help-command

  (evil-define-key 'insert 'key-translation-map [?\C-h] [?\C-?])
  ;; Change search module to make it work for invisible text in org mode
  ;; This approach is used instead of using (setq org-fold-core-style 'overlays)
  ;; since the default value "text-properties" is faster than "overlays"
  ;; https://github.com/emacs-evil/evil/issues/1630
  (evil-select-search-module 'evil-search-module 'isearch)
  (defun my/remove-char-in-isearch-mode ()
    "Delete last char of the search string."
    (interactive)
    (unless (equal isearch-string "") (isearch-pop-state))
    (isearch-update))

  (define-key isearch-mode-map (kbd "C-h") 'my/remove-char-in-isearch-mode)

  (define-key key-translation-map (kbd "C-<escape>") (kbd "ESC"))

  (defun my/isearch-delete-word-backward ()
    "Delete the last word from the isearch string."
    (interactive)
    (setq isearch-string
          (replace-regexp-in-string "\\W*\\w*\\'" "" isearch-string)
          isearch-message
          (mapconcat #'isearch-text-char-description isearch-string ""))
    (isearch-search-and-update))

  (define-key isearch-mode-map (kbd "C-w") #'my/isearch-delete-word-backward)

  (evil-define-key 'normal 'global
    (kbd "0") 'evil-beginning-of-line
    (kbd "j") 'evil-next-visual-line
    (kbd "k") 'evil-previous-visual-line
    (kbd "g0") 'evil-beginning-of-visual-line
    )

  (evil-define-key nil 'global
    (kbd "<escape>") 'keyboard-escape-quit
    (kbd "C-+") 'text-scale-increase
    (kbd "C--") 'text-scale-decrease
    (kbd "C-=") #'(lambda () (interactive) (let ((inhibit-message t)) (text-scale-adjust 0)))
    )

  ;; Paste using <C-S-v>; used for insert_link
  (evil-define-key 'insert 'global  (kbd "C-S-v") 'evil-paste-after)

  ;; Navigate through start of line, indentation, comment
  (use-package mwim)

  ;; Emacs' keybinding
  (evil-define-key 'insert 'global
    ;; Navigation
    ;; Line
    (kbd "C-a") 'mwim-beginning      ;; Navigate through start of line, non-blank, comment
    (kbd "M-a") 'back-to-indentation
    (kbd "C-e") 'mwim-end
    ;; Word
    (kbd "C-b") 'backward-char
    (kbd "C-f") 'forward-char
    (kbd "M-b") 'backward-word
    (kbd "M-f") 'forward-word
    (kbd "M-B") 'backward-sexp
    (kbd "M-F") 'forward-sexp
    ;; Editing
    ;; Line
    (kbd "C-k") 'evil-delete-line
    ;; Word
    (kbd "C-d") 'delete-char
    ;; Kill from current position to start of next word
    (kbd "M-d") #'(lambda () (interactive) (apply 'evil-delete (list (point) (nth 1 (evil-a-word)))))
    (kbd "M-w") 'backward-kill-sexp
    (kbd "M-D") 'kill-sexp
    )

  ;; Make underscore to be identified as a part of word, so <C-w> removes it
  (modify-syntax-entry ?_ "w")

  ;; Making text object using https://stackoverflow.com/a/22418983/4921402
  (defmacro define-and-bind-text-object (key start-regex end-regex)
    (let ((inner-name (make-symbol "inner-name"))
          (outer-name (make-symbol "outer-name")))
      `(progn
         (evil-define-text-object ,inner-name (count &optional beg end type)
           (evil-select-paren ,start-regex ,end-regex beg end type count nil))
         (evil-define-text-object ,outer-name (count &optional beg end type)
           (evil-select-paren ,start-regex ,end-regex beg end type count t))
         (define-key evil-inner-text-objects-map ,key (quote ,inner-name))
         (define-key evil-outer-text-objects-map ,key (quote ,outer-name)))))

  ;; between dollar signs
  (define-and-bind-text-object "$" "\\$" "\\$")
  (define-and-bind-text-object "~" "\\~" "\\~")

  (evil-define-operator my/evil-join-keep-point (beg end)
    "Like `evil-join' (J), but leave the cursor where it is."
    :motion evil-line
    :move-point nil
    (save-excursion (evil-join beg end)))

  (evil-define-key '(normal visual) 'global (kbd "J") #'my/evil-join-keep-point)

  (defun my/org-join-strip-bullets (orig beg end &rest args)
    "Strip list bullets/checkboxes from lines that `evil-join' pulls up."
    (if (not (derived-mode-p 'org-mode))
        (apply orig beg end args)
      (let ((end-m (copy-marker end)))
        (save-excursion
          (goto-char beg)
          (dotimes (_ (max 1 (1- (count-lines beg end))))
            (forward-line 1)
            (when (and (org-at-item-p)
                       (looking-at "[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\|[A-Za-z][.)]\\)[ \t]+\\(?:\\[[ X-]\\][ \t]*\\)?"))
              (replace-match ""))))
        (unwind-protect
            (apply orig beg (marker-position end-m) args)
          (set-marker end-m nil)))))

  (advice-remove 'evil-join #'my/org-strip-bullets-before-join)
  (advice-remove 'evil-join-whitespace #'my/org-strip-bullets-before-join)
  (advice-add 'evil-join :around #'my/org-join-strip-bullets)
  (advice-add 'evil-join-whitespace :around #'my/org-join-strip-bullets)


  )

(use-package windresize
  :after evil
  :config
  (setq windresize-increment 5)
  (evil-define-key 'normal 'global
    (kbd "C-S-h") 'windresize-left
    (kbd "C-S-j") 'windresize-down
    (kbd "C-S-k") 'windresize-up
    (kbd "C-S-l") 'windresize-right
    )
  )

;; Auto update to window size
(use-package golden-ratio
  :init
  (golden-ratio-mode 1)
  :after (evil evil-collection)
  :config
  (defun my/toggle-evil-window-keys-golden-ratio ()
    (if (bound-and-true-p golden-ratio-mode)
        ;; Enable
        (progn
          (advice-add 'evil-window-down :after 'golden-ratio)
          (advice-add 'evil-window-up :after 'golden-ratio)
          (advice-add 'evil-window-right :after 'golden-ratio)
          (advice-add 'evil-window-left :after 'golden-ratio)
          )
      ;; Disable
      (progn
        (balance-windows)
        (advice-remove 'evil-window-down  'golden-ratio)
        (advice-remove 'evil-window-up  'golden-ratio)
        (advice-remove 'evil-window-right  'golden-ratio)
        (advice-remove 'evil-window-left  'golden-ratio)
        )
      )
    )
  (my/toggle-evil-window-keys-golden-ratio)

  (add-hook 'golden-ratio-mode-hook 'my/toggle-evil-window-keys-golden-ratio)

  (evil-collection-define-key 'normal 'global-map (kbd "C-w m") #'golden-ratio-mode)
  )

(use-package evil-vimish-fold
  :init (add-hook 'prog-mode-hook 'evil-vimish-fold-mode)
  :config (use-package vimish-fold)
  )

;; Expand/contract selected region
(use-package expand-region
  :after evil
  :config
  (evil-define-key '(normal visual) 'global
    (kbd "+") 'er/expand-region
    (kbd "_") 'er/contract-region)
  )
;; Enable C-a
(use-package evil-numbers
  :after evil
  :config
  (evil-define-key '(normal visual) 'global
    (kbd "C-a") 'evil-numbers/inc-at-pt
    ;; (kbd "C-x") 'evil-numbers/dec-at-pt
    )
  )

;; Align operator
(use-package evil-lion
  :config
  (setq evil-lion-left-align-key (kbd "g a"))
  (setq evil-lion-right-align-key (kbd "g A"))
  (evil-lion-mode)
  )

(use-package evil-commentary
  :config (evil-commentary-mode))

(use-package evil-surround
  :after evil
  :config
  (global-evil-surround-mode 1))

;; Jumping between matched tags
(use-package evil-matchit
  :config (global-evil-matchit-mode 1))

;; Needed for evil-undo-system
;; Used instead of undo-fu because of tree visualizer
(use-package undo-tree
  ;; t : timestamp
  ;; d : diff
  ;; s : selection
  :after evil
  :init (global-undo-tree-mode)
  :custom
  (undo-tree-auto-save-history nil) ;; Don't make Emacs lag on save
  (undo-tree-visualizer-diff t)
  :config
  ;; Save undo steps between sessions
  (use-package undo-fu-session)
  (global-undo-fu-session-mode)

  (evil-set-initial-state 'undo-tree-visualizer-mode 'emacs)

  (evil-define-key 'emacs undo-tree-visualizer-mode-map
    (kbd "j") 'evil-next-line
    (kbd "k") 'evil-previous-line
    (kbd "h") 'undo-tree-visualize-switch-branch-left
    (kbd "l") 'undo-tree-visualize-switch-branch-right
    ;; Revert back
    (kbd "C-[") 'undo-tree-visualizer-abort
    (kbd "q") 'undo-tree-visualizer-abort
    ;; Accept changes
    (kbd "<return>") 'undo-tree-visualizer-quit)
  )

(use-package evil-collection
  :after evil
  :custom
  (evil-collection-setup-minibuffer t)
  :config
  (evil-collection-init)

  ;; Override evil-collection by removing last empty line (if exists)
  (defun evil-collection-unimpaired-paste-above ()
    "Paste above current line with preserving indentation."
    (interactive)
    (let ((indent (current-indentation))
          (column (current-column))
          (cleaned (replace-regexp-in-string "\n\\s-*$" "" (current-kill 0 t))))
      (evil-insert-newline-above)
      (indent-to indent)
      (insert cleaned)
      (move-to-column column)))

  (defun evil-collection-unimpaired-paste-below ()
    "Paste below current line with preserving indentation."
    (interactive)
    (let ((indent (current-indentation))
          (column (current-column))
          (cleaned (replace-regexp-in-string "\n\\s-*$" "" (current-kill 0 t))))
      (evil-insert-newline-below)
      (indent-to indent)
      (insert cleaned)
      (move-to-column column)))

  ;; Make [p and ]p insert items above and below in org mode
  (defun my/org--current-kill-trimmed ()
    "Return the latest kill without trailing newline."
    (string-trim-right (current-kill 0)))

  (defun my/unimpaired-paste-below ()
    "Paste below. If at an Org list item, paste as new item.
Otherwise call `evil-collection-unimpaired-paste-below`."
    (interactive)
    (if (and (derived-mode-p 'org-mode) (org-at-item-p))
        (progn
          (end-of-line)
          (org-insert-item)
          (insert (my/org--current-kill-trimmed)))
      (call-interactively #'evil-collection-unimpaired-paste-below)))

  (defun my/unimpaired-paste-above ()
    "Paste above. If at an Org list item, paste as new item.
Otherwise call `evil-collection-unimpaired-paste-above`."
    (interactive)
    (if (and (derived-mode-p 'org-mode) (org-at-item-p))
        (progn
          (org-beginning-of-item)
          (org-insert-item)
          (insert (my/org--current-kill-trimmed)))
      (call-interactively #'evil-collection-unimpaired-paste-above)))

  (evil-collection-define-key 'normal 'evil-collection-unimpaired-mode-map
    (kbd "]p") 'my/unimpaired-paste-below
    (kbd "[p") 'my/unimpaired-paste-above)

  ;; Swap ; & :
  ;; evil-collectin-swap-key doesn't make the rebinding in minibuffer work
  (evil-collection-translate-key nil 'evil-motion-state-map
    ";" ":"
    ":" ";")

  ;; Trigger the background theme
  (defun my/trigger-theme ()
    (interactive)
    (if (eq (car custom-enabled-themes) 'modus-operandi-tinted)
        (load-theme 'modus-vivendi-tinted :no-confirm)
      (load-theme 'modus-operandi-tinted :no-confirm))

    (my/update-org-level-face)
    )

  (evil-collection-define-operator-key 'yank 'global-map
    "ob" #'my/trigger-theme
    "ow" #'visual-line-mode
    )

  (dolist (map '( minibuffer-local-map
                  minibuffer-local-ns-map
                  minibuffer-local-completion-map
                  minibuffer-local-must-match-map
                  minibuffer-local-isearch-map
                  evil-ex-completion-map
                  ))

    (evil-collection-define-key 'insert map
      (kbd "<escape>") 'abort-recursive-edit
      (kbd "C-p") 'previous-line-or-history-element
      (kbd "C-n") 'next-line-or-history-element
      (kbd "C-.") 'embark-act
      )
    )
  )

;; }}}
;; Git {{{
;; If visited file is a symbolic link to a file under VC, visit the real file
(setq vc-follow-symlinks t)

;; Traverse file changes in git
(use-package git-timemachine
  :after (evil-collection magit) ;; Load after magit, because git-timemachine needs llama pkg which is needed by magit
  :config
  (evil-define-minor-mode-key 'normal 'git-timemachine-mode (kbd "C-n") 'git-timemachine-show-next-revision)
  (evil-define-minor-mode-key 'normal 'git-timemachine-mode (kbd "C-p") 'git-timemachine-show-previous-revision)
  )

(use-package browse-at-remote)
(use-package git-gutter
  :custom
  (git-gutter:update-interval 2)
  :config
  (dolist (mode '(prog-mode-hook
                  conf-mode-hook))
    (add-hook mode 'git-gutter-mode))

  (evil-collection-define-key 'normal 'global-map
    (kbd "[g") 'git-gutter:previous-hunk
    (kbd "]g") 'git-gutter:next-hunk)

  (custom-set-variables
   '(git-gutter:visual-line t)
   '(git-gutter:window-width 1))
  )
(use-package git-modes)

(use-package magit
  :after (evil-collection nerd-icons)
  :custom
  (evil-collection-magit-use-y-for-yank t)
  (magit-format-file-function #'magit-format-file-nerd-icons)
  ;; Disabled because of a bug
  (evil-collection-magit-want-horizontal-movement t)
  ;; Update return in repo list, should be done after evil-collection
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-repository-directories '(("$DOTFILES_DIR" . 0)))
  :config

  ;; Use External pinetry program to run pinentry
  (setenv "PINENTRY_USER_DATA" "gnome")

  (evil-define-key 'normal magit-status-mode-map
    (kbd "?") 'evil-search-backward
    (kbd "<return>") 'my/vil-diff-visit-file)

  ;; Open file using nvim
  (defun my/vil-diff-visit-file (file &optional other-window)
    (interactive (list (magit-file-at-point t t) current-prefix-arg))
    (start-process-shell-command "Start default application" nil (concat (getenv "EDITOR_GUI") " " file nil))
    )

  (defun my/magit-synced ()
    "Align the current repo's HEAD with origin, without touching files, then open Magit."
    (interactive)
    (let ((default-directory (or (locate-dominating-file default-directory ".git")
                                 (user-error "Not inside a git repo"))))
      (call-process "git" nil nil nil "fetch" "-q" "origin")
      (call-process "git" nil nil nil "reset" "-q" "origin/main")
      (magit-status-setup-buffer default-directory)))
  )

;; Doesn't work
(use-package magit-delta
  :disabled
  :hook (magit-mode . magit-delta-mode))
;; }}}
;; LateX {{{
;; \alpha -> α
(setq org-pretty-entities t)
(setq org-pretty-entities-include-sub-superscripts nil)

(use-package laas
  :hook ((LaTeX-mode . laas-mode)
         (org-mode . laas-mode))
  :config
  (defun my/aas-wordish-char-p (ch)
    (and ch (memq (char-syntax ch) '(?w ?_))))

  (defun my/nonmath-standalone-dm-p ()
    "Expand only when the key is exactly \"dm\" as a standalone token, outside math."
    (and (not (texmathp))
         ;; point is at *start* of the key when :cond runs
         (string= aas-transient-snippet-key "dm")
         (looking-at "dm")
         ;; require boundary before
         (not (my/aas-wordish-char-p (char-before)))
         ;; require boundary after
         (not (my/aas-wordish-char-p
               (save-excursion
                 (forward-char (length aas-transient-snippet-key))
                 (char-after))))))

  (aas-set-snippets 'laas-mode
    ;; set condition!
    ;; :cond #'my/tex-nonmathp
    :cond #'my/nonmath-standalone-dm-p
    "dm" '(yas "\\[
                                   `(save-excursion (previous-line)(make-string (current-indentation) ?\s))`$0
                                \\] ")
    :cond #'texmathp ; expand only while in math
    "t=" "\\triangleq"
    "Sum" '(yas "\\sum\\limits_{$1}^{$2} $0")
    "Prod" '(yas "\\prod\\limits_{$1}^{$2} $0")
    ;; add accent snippets
    :cond #'laas-object-on-left-condition
    "qq" (lambda () (interactive) (laas-wrap-previous-object "sqrt")))
  )

;; Used to insert latex environments and math templates
;; Previewing Latex fragments
(use-package cdlatex
  :hook (org-mode . org-cdlatex-mode)
  :config
  ;; Navigation & inserting latex env and templates using C-j
  (evil-define-key 'insert org-cdlatex-mode-map (kbd "C-j") 'cdlatex-tab)

  ;; Increase size of LaTeX fragments
  (plist-put org-latex-preview-appearance-options :zoom 1.25)

  ;; Make inline math size bigger
  (setq org-latex-preview-preamble
        (concat org-latex-preview-preamble
                "\n\\everymath{\\displaystyle}"))

  (setq
   cdlatex-math-symbol-alist
   '( ;; adding missing functions to 3rd level symbols
     (?2    ("^2"           "\\sqrt{?}"     ""     ))
     (?3    ("^3"           "\\sqrt[3]{?}"  ""     ))
     (?F    ("\\Phi"))
     (?.    ("\\cdot" "\\dots"))
     (?:    ("\\vdots" "\\ddots"))
     (?*    ("\\times" "\\star" "\\ast")))
   cdlatex-math-modify-alist
   '(
     (?b "\\bm" "\\textbf" t nil nil)
     (?B "\\mathbb" nil t nil)
     ))

  ;; Insert $$ when using cdlatex-math-symbol by overriding org--math-p behavior that makes it get ignored
  (defun my/update-command-name (orig-fun &rest args)
    ;; If it's before a dollar, it's in LaTeX fragment
    (if (eq (following-char) ?$) t
      (let ((this-command "random-command"))
        (apply orig-fun args)))
    )
  (advice-add 'org--math-p :around #'my/update-command-name)
  )

(use-package evil-tex
  ;; Needed otherwise package throws an error: AUCTeX-version variable is void
  :requires (auctex)
  :after (:any org latex)
  :hook ((org-mode . evil-tex-mode)
         (LaTeX-mode . evil-tex-mode)
         )
  :config
  (evil-tex-bind-to-cdlatex-accents-map '(("b" . "bm") ("t" . "text")))
  )

(use-package latex
  :straight nil
  :ensure nil
  :after tex
  :config
  (defun my/setup-latex-mode ()
    (setq server-name "latex-mode")
    (load "server")
    (unless (server-running-p) (server-start))
    )
  ;; TODO: Server problems
  (add-hook 'LaTeX-mode-hook 'TeX-source-correlate-mode)
  ;; Don't start it up, because it overrides org if a latex file is opened
  ;; (add-hook 'LaTeX-mode-hook #'my/setup-latex-mode)
  (add-hook 'LaTeX-mode-hook 'turn-on-cdlatex)
  (add-hook 'LaTeX-mode-hook 'prettify-symbols-mode)
  (setq TeX-PDF-mode t
        TeX-source-correlate-mode t
        ;; TeX-source-correlate-method 'synctex
        TeX-source-correlate-start-server t
        TeX-output-dir "./tex_output"
        TeX-auto-save t
        TeX-parse-self t
        TeX-electric-escape nil
        TeX-error-overview-open-after-TeX-run nil
        LaTeX-command "latex -synctex=1")

  (setq-default TeX-output-dir "./tex_output")
  (add-to-list 'TeX-expand-list
	             '("%sn" (lambda () server-name)))

  (add-to-list 'TeX-view-program-list
	             '("Zathura"
	               ("zathura %o"
		              (mode-io-correlate " --synctex-forward %n:0:\"%b\" -x \"emacsclient --socket-name=%sn +%{line} %{input}\""))
	               "zathura"))

  (add-to-list 'TeX-view-program-selection
               '(output-pdf "Zathura"))
  )

(use-package auctex
  :straight nil
  :config
  (fmakunbound 'ConTeXt-mode)
  )
;; }}}
;; Org {{{
(defun my/org-mode-setup ()
  "Setup after org-mode is loaded"
  ;; Indent headlines
  (org-indent-mode)
  ;; Automatically break lines
  (auto-fill-mode)
  ;; Remove number lines to the right
  (display-line-numbers-mode 0)
  )

(use-package org
  :defer t
  :hook ((org-mode . my/org-mode-setup))
  :custom
  (org-directory my/notes-dir)
  (org-ellipsis " ▾")
  (org-hide-emphasis-markers t "Hide symbols")
  (org-default-notes-file (concat my/notes-dir "/capture.org"))
  (org-startup-folded 'content)
  (org-startup-folded t)
  (org-cycle-include-plain-lists 'integrate "Keep items folded when cycling")
  (org-enforce-todo-dependencies t)
  (org-cycle-separator-lines -1  "No empty lines needed to fold subtrees")
  ;; Padding
  (line-spacing 0.05)
  ;; Hide title in the header
  (org-hidden-keywords '(title))
  :config
  (use-package helm)
  (use-package helm-org)
  (use-package avy)
  (use-package org-ql) ;; Needed by org-sidebar
  (use-package org-sidebar)
  (require 'ol-man)
  (require 'my-nodes) ;; Utility functions

  (use-package universal-sidecar
    :ensure t
    :after org
    :init
    (setq universal-sidecar-enable-timer nil)
    :config
    (universal-sidecar-insinuate)

    ;; Never build the sidecar for minibuffers or non-file buffers
    (add-hook 'universal-sidecar-ignore-buffer-functions
              (lambda (buf) (or (minibufferp buf) (not (buffer-file-name buf)))))

    ;; Immediate refresh on buffer/window change, debounced so a burst of
    ;; events (window setup, display-buffer, etc.) causes only one refresh.
    (defvar my/sidecar--refresh-timer nil)

    (defun my/sidecar-refresh ()
      (setq my/sidecar--refresh-timer nil)
      (unless (or (active-minibuffer-window)
                  (string-match-p "\\*sidecar\\*" (buffer-name)))
        (universal-sidecar-refresh)))

    (defun my/sidecar-refresh-soon (&rest _)
      (when (timerp my/sidecar--refresh-timer)
        (cancel-timer my/sidecar--refresh-timer))
      (setq my/sidecar--refresh-timer
            (run-with-timer 0.1 nil #'my/sidecar-refresh)))

    (add-hook 'window-buffer-change-functions #'my/sidecar-refresh-soon)
    (add-hook 'window-selection-change-functions #'my/sidecar-refresh-soon)
    )

  ;; Add link types
  ;; [[doc:NAME::PAGE][Title]]   -> open_document NAME PAGE
  ;; [[web:URL::POSITION][Title]] -> open_webpage URL POSITION
  ;;   POSITION is 7100 (pixels), 43% or text to search for; it is optional.
  (defun my/link-split (path)
    "Split PATH at the first \"::\" after any \"://\" into (TARGET POSITION)."
    (let ((start (if (string-match "://" path) (match-end 0) 0)))
      (if (string-match "::" path start)
          (list (substring path 0 (match-beginning 0))
                (substring path (match-end 0)))
        (list path nil))))

  (defun my/link-run (program path)
    (apply #'start-process program nil program
           (delq nil (delete "" (my/link-split path)))))

  (org-link-set-parameters
   "doc"
   :follow (lambda (path _) (my/link-run "open_document" path)))

  (org-link-set-parameters
   "web"
   :follow (lambda (path _) (my/link-run "open_webpage" path))
   ;; Export as an ordinary hyperlink, without the position.
   :export (lambda (path desc backend _)
             (let ((url (car (my/link-split path))))
               (pcase backend
                 ('html (format "<a href=\"%s\">%s</a>" url (or desc url)))
                 ('latex (format "\\href{%s}{%s}" url (or desc url)))
                 ('md (format "[%s](%s)" (or desc url) url))
                 (_ url)))))

  (use-package org-link-maint
    :straight nil
    :after (org consult)
    :custom
    (org-link-maint-command-link-types '(("doc" . "open_document")))
    (org-link-maint-orphan-exclude-directories (list my/papers-notes-dir))
    (org-link-maint-notify 'always) ;; Notify on all issues
    (org-link-maint-background-idle nil)
    :config (org-link-maint-mode 1) ;; Shows broken links
    )

  (use-package org-backlinks
    :straight nil                                             ; local file, don't fetch
    :after (org consult universal-sidecar)
    :config
    (add-to-list 'universal-sidecar-sections 'org-custom-id-backlinks-section))

  ;; C-v C-x M-v bindings in consult
  (use-package my-open-elsewhere
    :straight nil
    :config
    (dolist (cmd '(my/org-backlinks my/org-forward-links my/consult-org-agenda-by-priority my/consult-org-agenda-by-schedule))
      (add-to-list 'my/open-elsewhere-commands cmd))
    (my/open-elsewhere-global-mode 1)
    (with-eval-after-load 'embark
      (require 'my-open-elsewhere-embark))
    )

  (use-package org-forwardlinks
    :straight nil                                             ; local file, don't fetch
    :after (org consult universal-sidecar)
    :custom
    (my/org-fl-consult-jump 'source) ; Can show target too
    :config
    (add-to-list 'universal-sidecar-sections 'org-forward-links-section t))

  (use-package org-links-embark
    :straight nil
    :after (embark org-backlinks org-forwardlinks))

  (use-package org-citar-links
    :straight nil
    :after (citar org-backlinks)
    :config
    (add-to-list 'universal-sidecar-sections 'org-citar-section t))

  (defun my/org-open-in-terminal-editor (file &optional link)
    "Open FILE in $EDITOR inside a detached $TERMINAL, jumping to ::LINE if given."
    (let* ((path (expand-file-name file))
           (dir  (file-name-directory path))
           (term (or (getenv "TERMINAL") "kitty"))
           (editor (or (getenv "EDITOR") "nvim"))
           (line (and link
                      (string-match "::\\([0-9]+\\)\\'" link)
                      (match-string 1 link))))
      (apply #'call-process term nil 0 nil
             "--directory" dir "--detach" "-e"
             (append (split-string-shell-command editor)
                     (when line (list (concat "+" line)))
                     (list path)))))

  ;; Use mailcap software for power point files
  (setq org-file-apps
        '(("\\.org\\'" . emacs)
          ("\\.pptx\\'" . system)
          ("\\.pdf::\\([0-9]+\\)\\'" . "zathura --page=%1 %s")
          ("\\.pdf\\'" . "xdg-open %s")
          (directory   . emacs)          ; keep dired for directory links
          (t           . my/org-open-in-terminal-editor)))
  (setf (alist-get 'system org-file-apps-gnu) "xdg-open %s")

  (defun my/update-org-level-face ()
    (dolist (face '((org-level-1 . 1.25)
                    (org-level-2 . 1.15)
                    (org-level-3 . 1.05)
                    (org-level-4 . 1.1)
                    (org-level-5 . 1.1)
                    (org-level-6 . 1.1)
                    (org-level-7 . 1.1)
                    (org-level-8 . 1.1)))
      (set-face-attribute (car face) nil :font my/default-font :weight 'bold :height (cdr face))))
  (my/update-org-level-face)

  ;; Doesn't work in use-package
  (custom-set-faces
   '(org-document-info ((t (:foreground "dark orange"))))
   '(org-document-info-keyword ((t (:inherit (shadow fixed-pitch)))))
   '(org-indent ((t (:inherit (org-hide fixed-pitch)))))
   '(org-link ((t (:foreground "royal blue" :underline t))))
   '(org-meta-line ((t (:inherit (font-lock-comment-face fixed-pitch)))))
   '(org-property-value ((t (:inherit fixed-pitch))) t)
   '(org-special-keyword ((t (:inherit (font-lock-comment-face fixed-pitch)))))
   '(org-tag ((t (:inherit (shadow fixed-pitch) :weight bold :height 0.8))))
   '(org-verbatim ((t (:inherit (shadow fixed-pitch))))))

  ;; Disabled, because #+filetags: is used to tag files
  (setq org-use-tag-inheritance nil)

  ;; Keywords
  (setq org-todo-keywords
        (quote ((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d)")
                (sequence "BLOCKED(b@)" "|" "CANCELED(c@/!)")
                )))

  (defface org-todo-default '((t :weight bold :inverse-video t :height 0.8)) "default face for todo keywords")

  (setq
   TODO_color "red4"
   NEXT_color "DarkCyan"
   BLOCKED_color "darkorange3"
   DONE_color "forest green"
   CANCELED_color "forest green"
   )

  (setq org-todo-keyword-faces
        (list
         `("TODO" :foreground ,TODO_color :inherit org-todo-default :box (:line-width 3 :color ,TODO_color))
         `("NEXT" :foreground ,NEXT_color :inherit org-todo-default :box (:line-width 3 :color ,NEXT_color))
         `("BLOCKED" :foreground ,BLOCKED_color :inherit org-todo-default :box (:line-width 3 :color ,BLOCKED_color))
         `("DONE" :foreground ,DONE_color :inherit org-todo-default :box (:line-width 3 :color ,DONE_color))
         `("CANCELED" :foreground ,CANCELED_color :inherit org-todo-default :box (:line-width 3 :color ,CANCELED_color))
         ))

  ;; Refile {{{
(defun my/notes-files ()
  "Return all org files under `my/notes-dir', recursively."
  (directory-files-recursively my/notes-dir "\\`[^.#].*\\.org\\'"))

(setq org-refile-use-cache t)

(setq org-refile-targets
      '((nil :maxlevel . 99)
        (org-agenda-files :maxlevel . 99)
        (org-buffer-list :maxlevel . 99)
        (my/notes-files :maxlevel . 99)))

;; Improves the refiling speed
(with-eval-after-load 'org-refile
  (require 'my-refile))


  ;; Save buffers after refiling
  (advice-add 'org-refile :after
              (lambda (&rest _) (org-save-all-org-buffers)))

  (setq org-refile-use-outline-path 'file      ;; Allow files in refiling candidates
        org-outline-path-complete-in-steps nil ;; Don't remove headings
        org-refile-allow-creating-parent-nodes 'confirm ;; Add a new parent header to the refiled header
        )

  (defvar my/org-ql-preview-commands '(org-ql-refile org-ql-find org-ql-find-in-agenda)
    "Commands whose org-ql completion shows a live preview.")

  (defvar my/org-ql-preview--state nil
    "Last previewed (MARKER . INPUT), to avoid redundant redraws.")
  (defvar my/org-ql-preview--overlays nil)

  (defvar my/org-ql-preview-window-style 'same
    "Where the preview is shown.
`same':  in the window you started from (no extra windows at all).
`other': in one extra window, reused for every file.")

  (defvar my/org-ql-preview--window nil
    "The single window used for previews during the current prompt.")

  (defun my/org-ql-preview--get-window (buf)
    "Return the one preview window, showing BUF in it."
    (let ((origin (or (minibuffer-selected-window) (get-largest-window))))
      (unless (window-live-p my/org-ql-preview--window)
        (setq my/org-ql-preview--window
              (if (eq my/org-ql-preview-window-style 'same)
                  origin
                (or (get-window-with-predicate
                     (lambda (w) (not (eq w origin))) 'nomini)
                    (split-window-sensibly origin)
                    (split-window origin)))))
      (unless (eq (window-buffer my/org-ql-preview--window) buf)
        (set-window-buffer my/org-ql-preview--window buf))
      my/org-ql-preview--window))


  (defun my/org-ql-preview--candidate ()
    "Return the currently highlighted completion candidate, or nil."
    (cond
     ((and (bound-and-true-p vertico-mode) (fboundp 'vertico--candidate))
      (ignore-errors (vertico--candidate)))
     ((bound-and-true-p icomplete-mode)
      (car-safe completion-all-sorted-completions))))

  (defun my/org-ql-preview--terms (input)
    "Return plain search words from INPUT.
Skips predicate tokens like todo:..., negated !words, and 1-char tokens."
    (let ((tokens (or (ignore-errors (split-string-and-unquote input))
                      (split-string input nil t))))
      (cl-loop for tok in tokens
               unless (or (string-match-p (rx bos (1+ (not (any ":" space))) ":") tok)
                          (string-prefix-p "!" tok)
                          (< (length tok) 2))
               collect tok)))

  (defun my/org-ql-preview--clear ()
    (mapc #'delete-overlay my/org-ql-preview--overlays)
    (setq my/org-ql-preview--overlays nil))

  (defun my/org-ql-preview--highlight (beg end face)
    (let ((ov (make-overlay beg end)))
      (overlay-put ov 'face face)
      (overlay-put ov 'priority 1000)
      (push ov my/org-ql-preview--overlays)))

  (defun my/org-ql-preview--reveal ()
    "Unfold enough to make point visible (including drawers/blocks)."
    (if (fboundp 'org-fold-show-context)
        (org-fold-show-context 'org-goto)
      (org-show-context 'org-goto)))

  (defun my/org-ql-preview--update ()
    "Show the entry for the current candidate, scrolled to the matched text."
    (let* ((input (minibuffer-contents-no-properties))
           (cand (my/org-ql-preview--candidate))
           (marker (and (stringp cand) (get-text-property 0 'org-marker cand)))
           (state (cons marker input)))
      (when (and (markerp marker)
                 (buffer-live-p (marker-buffer marker))
                 (not (equal state my/org-ql-preview--state)))
        (setq my/org-ql-preview--state state)
        (my/org-ql-preview--clear)
        (let* ((buf (marker-buffer marker))
               (win (my/org-ql-preview--get-window buf)))
          (when (window-live-p win)
            (with-current-buffer buf
              ;; Keep the buffer's own point intact for `org-refile'.
              (save-excursion
                (with-selected-window win
                  (when (<= (point-min) marker (point-max))
                    (goto-char marker)
                    (my/org-ql-preview--reveal)
                    (if (fboundp 'org-fold-show-entry)
                        (org-fold-show-entry)
                      (org-show-entry))
                    (let* ((heading (line-beginning-position))
                           (heading-end (line-end-position))
                           (entry-end (save-excursion (outline-next-heading) (point)))
                           (terms (my/org-ql-preview--terms input))
                           (re (and terms (regexp-opt terms)))
                           first-body-match)
                      (my/org-ql-preview--highlight heading (1+ heading-end) 'highlight)
                      ;; Highlight every match in the entry; remember the
                      ;; first one below the heading line.
                      (when re
                        (save-excursion
                          (let ((case-fold-search t))
                            (while (re-search-forward re entry-end t)
                              (when (and (not first-body-match)
                                         (> (match-beginning 0) heading-end))
                                (setq first-body-match (match-beginning 0)))
                              (my/org-ql-preview--highlight
                               (match-beginning 0) (match-end 0) 'isearch)))))
                      (if (not first-body-match)
                          (recenter (min 5 (/ (window-body-height) 4)))
                        (goto-char first-body-match)
                        (my/org-ql-preview--reveal)
                        (if (< (count-lines heading first-body-match)
                               (- (window-body-height) 4))
                            ;; Heading and match both fit: heading near the top.
                            (save-excursion (goto-char heading) (recenter 1))
                          ;; Too far apart: centre on the match.
                          (recenter)))))))))))))

  (defun my/org-ql-preview--around (orig &rest args)
    (if (not (memq this-command my/org-ql-preview-commands))
        (apply orig args)
      (let ((orig-buffer (current-buffer)))

        (setq my/org-ql-preview--state nil
              my/org-ql-preview--window nil)
        (unwind-protect
            (save-window-excursion
              (minibuffer-with-setup-hook
                  (lambda ()
                    ;; Depth 90 so it runs after Vertico refreshes candidates.
                    (add-hook 'post-command-hook #'my/org-ql-preview--update 90 t))
                (apply orig args)))
          (my/org-ql-preview--clear)
          (set-buffer orig-buffer)))))

  (advice-add 'org-ql-completing-read :around #'my/org-ql-preview--around)

  (defun my/org-refile-read-target (&optional prompt)
    "Read a refile target with consult preview.
Return it as (NAME FILE REGEXP POS), like `org-refile-get-location'."
    (let* ((targets (seq-filter #'cadr (org-refile-get-targets)))
           (preview (consult--jump-preview))
           (choice
            (consult--read
             (mapcar #'car targets)
             :prompt (or prompt "Refile to: ")
             :require-match t
             :sort nil
             :category 'org-heading
             :history 'org-refile-history
             :state (lambda (action cand)
                      (funcall preview action
                               (when-let* ((tgt (assoc cand targets))
                                           (file (nth 1 tgt))
                                           (buf (find-file-noselect file)))
                                 (with-current-buffer buf
                                   (copy-marker (or (nth 3 tgt) (point-min))))))))))
      (assoc choice targets)))

  (defun my/org-refile-with-preview (&optional arg)
    "Like `org-refile', but preview targets while navigating."
    (interactive "P")
    (org-refile arg nil (my/org-refile-read-target)))

  (defun my/org-capture-refile-target ()
    (let ((frame (selected-frame))
          target)
      (condition-case nil
          (progn
            (with-current-buffer (find-file-noselect org-default-notes-file)
              (setq target (my/org-refile-read-target "Capture to: ")))
            (set-buffer (find-file-noselect (nth 1 target)))
            (goto-char (or (nth 3 target) (point-min)))
            (when (frame-parameter frame 'client)
              (run-at-time 0 nil #'my/close-client-frame frame)))
        (quit
         (when (frame-parameter frame 'client)
           (delete-frame frame))
         (signal 'quit nil)))))

  (defun my/org-refile-to-file (arg &optional file)
    "Refile current heading to a heading in FILE, with preview.
If FILE is nil, refile within the current buffer.
If prefix ARG, copy instead of move."
    (interactive "P")
    (let ((org-refile-targets `((,file :maxlevel . 10)))
          (org-refile-use-outline-path t)
          (org-refile-keep arg))
      (my/org-refile-with-preview)))

  (defun my/org-refile-to-running-clock (arg)
    "Refile current heading to the currently clocked in task.
If prefix ARG, copy instead of move."
    (interactive "P")
    (unless (bound-and-true-p org-clock-current-task)
      (user-error "No active clock to refile to"))
    (let ((org-refile-keep arg))
      (org-refile 2)))

  (defvar my/org-refile-last-target nil
    "Last refile target, as (NAME FILE REGEXP MARKER).")

  (defun my/org-refile-remember-target (&optional arg _default-buffer rfloc _msg)
    "Record RFLOC as the last refile target when refiling (not jumping)."
    (when (and rfloc (not arg))
      (pcase-let ((`(,name ,file ,regexp ,pos) rfloc))
        (when-let* ((old (nth 3 my/org-refile-last-target)))
          (set-marker old nil))
        (setq my/org-refile-last-target
              (list name file regexp
                    (when pos
                      (with-current-buffer (find-file-noselect file)
                        (copy-marker pos))))))))

  (advice-add 'org-refile :before #'my/org-refile-remember-target)

  (defun my/org-refile-to-last (&optional arg)
    "Refile current heading to the last refile target.
With prefix ARG, copy instead of move."
    (interactive "P")
    (unless my/org-refile-last-target
      (user-error "No refile target recorded yet"))
    (pcase-let ((`(,name ,file ,regexp ,m) my/org-refile-last-target))
      (when (and m (not (marker-buffer m)))
        (user-error "The buffer of the last target was killed"))
      (let ((org-refile-keep arg))
        (org-refile nil nil (list name file regexp (and m (marker-position m)))))))

  (keymap-set org-mode-map "C-c C-w" #'my/org-refile-with-preview)
  ;; }}}

  ;; Save files after 5 idle minutes
  (setq my/idle-timer-until-save-buffers (* 5 60))
  (run-with-idle-timer my/idle-timer-until-save-buffers my/idle-timer-until-save-buffers (lambda () (interactive) (save-some-buffers t)))

  ;; Insert mode after going to capture
  (add-hook 'org-capture-mode-hook 'evil-insert-state)
  ;; Insert mode after going to add a note to logs
  (add-hook 'org-log-buffer-setup-hook #'(lambda () (evil-insert 0)))

  ;; Save capture on :wq
  (evil-define-key nil org-capture-mode-map
    [remap evil-save-and-close] #'my-finalize-if-no-todo
    [remap evil-save-modified-and-close] #'my-finalize-if-no-todo
    [remap evil-quit] #'org-capture-kill)

  ;; Don't capture empty TODO tasks
  (defun my-finalize-if-no-todo ()
    (interactive)
    (setq matches (count-matches "* TODO \n" 0))
    (if (= matches 1)
        (setq org-note-abort t)
      nil))
  (defun my-finalize-reset-abort ()
    (interactive)
    (setq org-note-abort nil))

  (add-hook 'org-capture-prepare-finalize-hook #'my-finalize-if-no-todo)
  (add-hook 'org-capture-after-finalize-hook #'my-finalize-reset-abort)

  ;; Open buffer anywhere
  (use-package yequake
    :straight (yequake :fetcher github :repo "alphapapa/yequake")
    :init
    ;; Override the original function by waiting until refiling is done
    (defun my/yequake-org-capture-refile (&optional goto keys)
      "Call `org-capture' in a Yequake frame.
Adds a function to `org-capture-after-finalize-hook' that closes
the recently toggled Yequake frame and removes itself from the
hook."
      (let* ((remove-hook-fn (lambda ()
                               (remove-hook 'org-capture-after-finalize-hook #'yequake-retoggle)
                               (advice-remove 'org-capture-refile #'yequake-retoggle))))
        (add-hook 'org-capture-after-finalize-hook remove-hook-fn)
        (add-hook 'org-capture-after-finalize-hook #'yequake-retoggle)
        (advice-add 'org-capture-refile :after remove-hook-fn)
        (advice-add 'org-capture-refile :after #'yequake-retoggle)
        (advice-add 'yequake-retoggle :around #'toggle-if-not-refiling)
        ;; Show the template menu and capture buffer in the existing window
        ;; instead of splitting the frame.
        (cl-letf* (((symbol-function #'org-switch-to-buffer-other-window)
                    (symbol-function #'switch-to-buffer)))
          (condition-case nil
              (progn
                (org-capture goto keys)
                (delete-other-windows)
                ;; Return the "CAPTURE-" buffer, which is current at this point.
                (current-buffer))
            ((error quit)
             ;; Capture aborted: clean up and hide the capture frame.
             (remove-hook 'org-capture-after-finalize-hook #'yequake-retoggle)
             (advice-remove 'org-capture-refile #'yequake-retoggle)
             (advice-remove 'yequake-retoggle #'toggle-if-not-refiling)
             (yequake-retoggle))))))

    (defun toggle-if-not-refiling (orig-fun &rest args)
      (unless org-capture-is-refiling
        (apply orig-fun args)))
    :custom
    (yequake-frames
     '(("org-capture-yeq"
        (buffer-fns . ((lambda () (my/yequake-org-capture-refile nil "d"))))
        (width . 0.75) (height . 0.5) (alpha . 1.0))
       ))
    :config

    ;; Enable monitor focused to be used instead of where the Emacs client is
    (defun my/monitor-at-pointer ()
      "Return the monitor attributes alist for the monitor under the mouse."
      (let* ((pos (mouse-absolute-pixel-position))
             (x (car pos))
             (y (cdr pos)))
        (or (seq-find
             (lambda (m)
               (pcase-let ((`(,mx ,my ,mw ,mh) (alist-get 'geometry m)))
                 (and (>= x mx) (< x (+ mx mw))
                      (>= y my) (< y (+ my mh)))))
             (display-monitor-attributes-list))
            (car (display-monitor-attributes-list)))))

    (defun my/yequake-toggle-on-pointer-monitor (name)
      "Toggle Yequake frame NAME, sized for the monitor under the mouse."
      (interactive)
      (pcase-let* ((m (my/monitor-at-pointer))
                   (`(,wx ,wy ,ww ,wh) (alist-get 'workarea m))
                   (width  (floor (* 0.75 ww)))
                   (height (floor (* 0.5 wh)))
                   (yequake-frames
                    (mapcar
                     (lambda (entry)
                       (if (equal (car entry) name)
                           (cons (car entry)
                                 (append
                                  `((width . ,width)
                                    (height . ,height)
                                    (left . ,(+ wx (/ (- ww width) 2)))
                                    (top . ,wy))
                                  (seq-remove
                                   (lambda (c) (memq (car c) '(width height left top)))
                                   (cdr entry))))
                         entry))
                     yequake-frames)))
        (yequake-toggle name)))
    )

  ;; Make the first tab behave properly, taken from doomemacs
  (add-hook 'org-tab-first-hook #'my/org-indent-maybe-h)
  (defun my/org-indent-maybe-h ()
    "Indent the current item (header or item), if possible.
Made for `org-tab-first-hook' in evil-mode."
    (interactive)
    (cond ((not (and (bound-and-true-p evil-local-mode)
                     (evil-insert-state-p)))
           nil)
          ((and (bound-and-true-p org-cdlatex-mode)
                (or (org-inside-LaTeX-fragment-p)
                    (org-inside-latex-macro-p)))
           nil)
          ((org-at-item-p)
           (if (eq this-command 'org-shifttab)
               (org-outdent-item-tree)
             (org-indent-item-tree))
           t)
          ((org-at-heading-p)
           (ignore-errors
             (if (eq this-command 'org-shifttab)
                 (org-promote)
               (org-demote)))
           t)
          ((org-in-src-block-p t)
           (save-window-excursion
             (org-babel-do-in-edit-buffer
              (call-interactively #'indent-for-tab-command)))
           t)
          ((and (save-excursion
                  (skip-chars-backward " \t")
                  (bolp))
                (org-in-subtree-not-table-p))
           (call-interactively #'tab-to-tab-stop)
           t)))

  ;; Archive
  (defun my/update-archive-location (orig-fun &rest args)
    "Update org-archive-location to use the top- level heading"
    (let (org-archive-location)
      (save-excursion
        (let ((current-heading-title (org-get-heading t t)))
          (while (org-up-heading-safe))
          ;; If it's top-level heading, just archive it as is
          (setq org-archive-location
                (if (string= current-heading-title (org-get-heading t t)) "%s_archive::"
                  (concat "%s_archive::* " (org-get-heading t t))))))
      (apply orig-fun args)
      ))

  (advice-add 'org-archive-subtree :around #'my/update-archive-location)

  ;; Toggle subtree narrowing
  (keymap-set org-mode-map "C-x n t" #'org-toggle-narrow-to-subtree)

  (require 'cl-lib)
  (require 'org-element)

  (defvar my/org-sort-todo-order '("NEXT" "BLOCKED" "TODO" "DONE" "CANCELED")
    "TODO keywords in the order `my/org-sort' places them.
Keywords not listed here come right after these; entries without
any TODO keyword come last.")

  (defun my/org-sort--time (prop)
    "Return the time in PROP (\"SCHEDULED\" or \"DEADLINE\") as seconds.
Return +infinity if the entry has none, so it sorts last."
    (let ((ts (org-entry-get nil prop)))
      (if ts (org-time-string-to-seconds ts) 1.0e+INF)))

  (defun my/org-sort--key ()
    "Return the sort key for the entry at point.
A list: (DONE-P SCHEDULED DEADLINE STATE-RANK PRIORITY)."
    (let* ((state (org-get-todo-state))
           (n (length my/org-sort-todo-order))
           (state-rank (cond ((null state) (1+ n))   ; non-TODO entries last
                             ((cl-position state my/org-sort-todo-order
                                           :test #'string=))
                             (t n)))                 ; unknown keywords
           ;; Priority cookie as a char (?A, ?B, ...); none sorts after all.
           (priority (or (org-element-property :priority (org-element-at-point))
                         256)))
      (list (if (member state org-done-keywords) 1 0)
            (my/org-sort--time "SCHEDULED")
            (my/org-sort--time "DEADLINE")
            state-rank
            priority)))

  (defun my/org-sort--key< (a b)
    "Non-nil if key A sorts before key B, comparing field by field."
    (cl-loop for x in a
             for y in b
             unless (= x y) return (< x y)))

  (defun my/org-sort--refold (parent)
    "Fold the sorted entries back up.
PARENT is a marker at the heading whose children were sorted, or nil
for a top-level sort."
    (save-excursion
      (if (not parent)
          (org-overview)
        (goto-char parent)
        (org-fold-hide-subtree)
        (org-fold-show-entry)
        (org-fold-show-children))))

  (defun my/org-sort (&optional arg)
    "Sort entries by date, then TODO state, then priority.
Entries in a done state (DONE, CANCELED) always come last.
Otherwise the earliest SCHEDULED date comes first, with unscheduled
entries after all scheduled ones; ties go to the earliest DEADLINE,
again with entries without one last.  Then by state: NEXT, BLOCKED,
TODO, DONE, CANCELED, other keywords, then entries with no TODO
keyword.  Then by priority: A, B, C, D, then no priority.

By default, sort the heading at point together with its siblings.
With a prefix ARG (\\[universal-argument]), sort its children instead.
Afterwards, point is on the first of the sorted headings."
    (interactive "P")
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in an Org buffer"))
    (org-back-to-heading t)
    (when (and arg (not (save-excursion (org-goto-first-child))))
      (user-error "This heading has no children to sort"))
    (let* ((pos (if arg
                    (point)
                  (save-excursion (and (org-up-heading-safe) (point)))))
           ;; A marker, so the deferred refold below still finds it.
           (parent (and pos (copy-marker pos)))
           (buf (current-buffer)))
      (if parent
          (progn
            (goto-char parent)
            (org-sort-entries nil ?f #'my/org-sort--key #'my/org-sort--key<))
        (let ((transient-mark-mode t))
          (push-mark (point-min) t t)
          (goto-char (point-max))
          (org-sort-entries nil ?f #'my/org-sort--key #'my/org-sort--key<)
          (deactivate-mark)))
      ;; Refold now, and once more after the command has finished, in
      ;; case Org's folding code unfolds the re-inserted text afterwards.
      (my/org-sort--refold parent)
      (run-at-time 0 nil
                   (lambda ()
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (my/org-sort--refold parent)
                         (when parent (set-marker parent nil))))))
      ;; Move to the first of the sorted headings.
      (if parent
          (progn (goto-char parent)
                 (org-goto-first-child))
        (goto-char (point-min))
        (unless (org-at-heading-p)
          (outline-next-heading)))))

  ;; Agenda
  ;; Open agenda files to buffer at startup
  (setq
   ;; Remove completed deadline, scheduled, completed from agenda
   ;; The time when it get closed will be shown
   org-agenda-skip-deadline-if-done t
   org-agenda-skip-scheduled-if-done t
   ;; Hide the deadline prewarning prior to scheduled date.
   org-agenda-skip-deadline-prewarning-if-scheduled 'pre-scheduled
   ;; Calendar starts at Monday
   calendar-week-start-day 1
   org-deadline-warning-days 0
   org-agenda-compact-blocks t
   org-agenda-block-separator nil
   ;;Show today +7 days
   org-agenda-start-on-weekday nil)

  ;; Remove diary from agenda
  (setq org-agenda-include-diary nil)

  ;; Add Daylight saving time in agenda
  (with-eval-after-load 'holidays
    (require 'solar)
    (setq calendar-holidays
          '((holiday-sexp calendar-daylight-savings-starts
                          (format "Daylight Saving Time Begins %s"
                                  (solar-time-string
                                   (/ calendar-daylight-savings-starts-time (float 60))
                                   calendar-standard-time-zone-name)))
            (holiday-sexp calendar-daylight-savings-ends
                          (format "Daylight Saving Time Ends %s"
                                  (solar-time-string
                                   (/ calendar-daylight-savings-ends-time (float 60))
                                   calendar-daylight-time-zone-name))))))

  ;; Improve performance for interactive cmds (e.g. agenda, calendar blocks, etc.) in daemon mode
  (defun my/command-with-high-gc (orig-fn &rest args)
    (let ((gc-cons-threshold most-positive-fixnum)
          (gc-cons-percentage 0.6))
      (apply orig-fn args)))

  (when (daemonp)
    (advice-add 'command-execute :around #'my/command-with-high-gc))

  ;; {{{ Images
  (setq
   org-link-abbrev-alist '(("img" . "~/notes/images/%s")) ;; allow [[img:]] links
   org-startup-with-inline-images t
   org-image-actual-width nil ;; Use ATTR_ORG then original size
   org-attach-auto-tag nil) ;; Don't use attachment

  ;; Paste clipboard images in Org as [[img:NAME]] links (Emacs + Evil)
  ;; yank-media handler: save the image, insert an img: link
  (defun my/org-yank-image-as-img-link (mimetype data)
    "Save clipboard image DATA where an img: link points, and insert that link.
The location comes from the \"img\" entry in `org-link-abbrev-alist'."
    (let* ((ext  (pcase (cadr (split-string (symbol-name mimetype) "/"))
                   ("jpeg" "jpg")
                   (e e)))
           (base (format-time-string "%Y%m%d_%H%M%S"))
           (name (concat base "." ext))
           (path (lambda (n) (expand-file-name (org-link-expand-abbrev (concat "img:" n)))))
           (n 1))
      ;; Avoid clobbering if two pastes happen within the same second.
      (while (file-exists-p (funcall path name))
        (setq name (format "%s_%d.%s" base n ext)
              n (1+ n)))
      (make-directory (file-name-directory (funcall path name)) t)
      (with-temp-file (funcall path name)
        (set-buffer-multibyte nil)
        (setq buffer-file-coding-system 'binary)
        (insert data))
      (insert (format "[[img:%s]]" name))))

  (defun my/org-register-img-yank-handler ()
    ;; Same regexp as Org's own handler, so this one replaces it in the buffer.
    (yank-media-handler "image/.*" #'my/org-yank-image-as-img-link))

  (add-hook 'org-mode-hook #'my/org-register-img-yank-handler)

  ;; Clipboard check
  (defun my/org-clipboard-has-image-p ()
    "Non-nil if the system clipboard currently offers an image."
    (let ((targets (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))))
      (and targets
           (seq-some (lambda (tgt)
                       (string-prefix-p "image/" (symbol-name tgt)))
                     targets))))

  ;; Evil: p / P (and "+p, "*p)
  (with-eval-after-load 'evil
    (defun my/evil-org-paste-image (orig-fn after count &optional register &rest args)
      "In Org buffers, paste an image with `yank-media' if the clipboard has one.
AFTER non-nil means paste after the cursor (like `p')."
      (if (and (derived-mode-p 'org-mode)
               (memq register '(nil ?+ ?*))
               (my/org-clipboard-has-image-p))
          (progn
            (when (and after (not (eolp)))
              (forward-char))
            (yank-media))
        (apply orig-fn count register args)))

    (defun my/evil-paste-after-a (orig-fn &rest args)
      (apply #'my/evil-org-paste-image orig-fn t args))

    (defun my/evil-paste-before-a (orig-fn &rest args)
      (apply #'my/evil-org-paste-image orig-fn nil args))

    (advice-add 'evil-paste-after  :around #'my/evil-paste-after-a)
    (advice-add 'evil-paste-before :around #'my/evil-paste-before-a))

  ;; Add binding to add ATTR_ORG to images
  (defun my/org-image-width ()
    "Insert (or jump to) #+ATTR_ORG :width above the image link on this line,
and select the width value."
    (interactive)
    (unless (save-excursion
              (forward-line 0)
              (re-search-forward org-link-bracket-re (line-end-position) t))
      (user-error "No image link on this line"))
    (let ((indent (current-indentation)) beg end)
      (forward-line 0)
      (if (save-excursion
            (and (zerop (forward-line -1))
                 (looking-at "[ \t]*#\\+ATTR_ORG:.*:width[ \t]+\\([0-9]+\\)")))
          ;; Already has a width: select it.
          (setq beg (match-beginning 1) end (match-end 1))
        ;; Insert a new attribute line, matching the link's indentation.
        (insert (make-string indent ?\s) "#+ATTR_ORG: :width 400\n")
        (setq end (1- (point)) beg (- end 3)))
      (if (bound-and-true-p evil-local-mode)
          (progn (goto-char beg)
                 (evil-visual-char)
                 (goto-char (1- end)))   ; evil visual is inclusive
        (goto-char end)
        (push-mark beg t t))))
  (defun my/org-image-width-yas ()
    (interactive)
    (forward-line 0)
    (open-line 1)
    (yas-expand-snippet "#+ATTR_ORG: :width ${1:400}"))

  (defun my/org-img-dir ()
    "Directory that img: links point to, from `org-link-abbrev-alist'."
    (file-name-directory (expand-file-name (org-link-expand-abbrev "img:x"))))

  (defun my/org-referenced-images ()
    "Return a hash table of every name used in an img: link under `my/notes-dir'."
    (let ((refs (make-hash-table :test #'equal))
          (files (directory-files-recursively
                  (expand-file-name my/notes-dir)
                  "\\.org\\(_archive\\)?\\'" nil
                  ;; Skip hidden directories such as .git
                  (lambda (d) (not (string-prefix-p "." (file-name-nondirectory d)))))))
      (with-temp-buffer
        (dolist (f files)
          (erase-buffer)
          (insert-file-contents f)
          (goto-char (point-min))
          (while (re-search-forward "\\[\\[img:\\([^]]+\\)\\]" nil t)
            (puthash (match-string 1) t refs))))
      refs))

  (defun my/org-clean-unused-images ()
    "Delete images in the img: directory that no Org file links to.
Shows the list and asks before deleting. Files go to the system trash."
    (interactive)
    ;; Links that exist only in unsaved buffers would otherwise be missed.
    (save-some-buffers nil (lambda () (derived-mode-p 'org-mode)))
    (let* ((dir (my/org-img-dir))
           (refs (my/org-referenced-images))
           (unused (seq-remove
                    (lambda (f)
                      (or (gethash (file-relative-name f dir) refs)
                          (string-prefix-p "." (file-name-nondirectory f))))
                    (directory-files-recursively dir ""))))
      (if (null unused)
          (message "No unused images in %s" dir)
        (with-output-to-temp-buffer "*Unused images*"
          (dolist (f unused)
            (princ (concat (file-relative-name f dir) "\n"))))
        (if (yes-or-no-p (format "Move %d unused image(s) to trash? " (length unused)))
            (let ((delete-by-moving-to-trash t))
              (dolist (f unused) (delete-file f t))
              (message "Moved %d image(s) to trash" (length unused)))
          (message "Nothing deleted")))))

  (evil-define-key 'normal org-mode-map (kbd "z w") #'my/org-image-width)
  ;; }}}

  (custom-set-faces
   '(org-agenda-dimmed-todo-face ((t (:inverse-video nil :box nil :weight normal))))
   )
  ;; Icons for org-link-beautify
  (use-package all-the-icons
    :if (or (display-graphic-p) (server-mode)))

  (use-package org-link-beautify
    :after (org all-the-icons org-tempo) ;; org-tempo is needed, else org-link-beautify breaks
    :custom
    (org-link-preview-include-descriptive t)
    ;; Increase performance
    (org-element-use-cache t)
    :config
    (org-link-beautify-mode 1)

    ;; Beautify files
    (use-package boxquote
      :ensure t)

    ;; Preview images for files
    (defvar my/org-link-file-preview-orig nil
      "Original org-link-beautify :preview function for file: links.")

    ;; Show preview for these files
    (defvar my/org-link-rich-preview-regexp
      (rx "." (or "png" "jpg" "jpeg" "gif" "svg" "webp"
                  "pdf" "epub" "mp4" "mkv" "webm" "mp3" "flac")
          eos)
      "File links matching this get org-link-beautify's full preview.")


    (defun my/org-link-file-preview (ov path link)
      "Native Org preview for images, beautify for other media, icon + description otherwise.
Plain (unbracketed) links are left as raw text."
      (unless (eq (org-element-property :format link) 'plain)
        (cond
         ;; Images: Org's own handler (respects `org-image-actual-width')
         ((string-match-p (image-file-name-regexp) path)
          (org-link-preview-file ov path link))
         ;; PDFs, video, audio...: org-link-beautify's handler
         ((and my/org-link-file-preview-orig
               (string-match-p my/org-link-rich-preview-regexp (downcase path)))
          (funcall my/org-link-file-preview-orig ov path link))
         ;; Everything else: icon + description
         (t
          (let* ((file (expand-file-name path))
                 (icon (cond
                        ((file-directory-p file) (nerd-icons-icon-for-dir file))
                        ((and (file-executable-p file) (not (file-name-extension file)))
                         (nerd-icons-codicon "nf-cod-terminal"))
                        (t (nerd-icons-icon-for-file file))))
                 (cb (org-element-property :contents-begin link))
                 (ce (org-element-property :contents-end link))
                 (desc (if (and cb ce)
                           (buffer-substring-no-properties cb ce)
                         (let ((opt (org-element-property :search-option link)))
                           (concat (abbreviate-file-name path)
                                   (when opt (concat "::" opt)))))))
            (overlay-put ov 'display
                         (concat icon " " (propertize desc 'face 'org-link)))
            t)))))

    (defun my/org-link-install-file-preview ()
      (let ((current (org-link-get-parameter "file" :preview)))
        (unless (eq current #'my/org-link-file-preview)
          (setq my/org-link-file-preview-orig current)
          (org-link-set-parameters "file" :preview #'my/org-link-file-preview))))

    (add-hook 'org-mode-hook #'my/org-link-install-file-preview 90)

    (defun my/org-refresh-image-previews ()
      "Re-preview only image links; leave beautified links untouched."
      (when org-link-preview-overlays
        (dolist (ov (copy-sequence org-link-preview-overlays))
          (when (and (overlay-buffer ov)
                     (eq (car-safe (overlay-get ov 'display)) 'image))
            (let ((b (overlay-start ov))
                  (e (overlay-end ov)))
              (image-flush (overlay-get ov 'display)) ; reload from disk
              (delete-overlay ov)
              (org-link-preview-region t nil b e)))))
      nil) ; nil so C-c C-c still does its normal job

    (add-hook 'org-ctrl-c-ctrl-c-hook #'my/org-refresh-image-previews)

    (setq org-startup-with-link-previews nil)
    (setq org-link-descriptive nil)
    ;; Agenda buffers: show descriptive links
    (add-hook 'org-agenda-mode-hook
              (lambda ()
                (setq-local org-link-descriptive t)))

    ;; Disable PDF file preview
    (advice-add 'org-link-beautify-preview-file-pdf :override
                (lambda (ov path link)
                  (org-link-beautify-iconify ov path link)))

    ;; Beautify links as they get inserted
    (defun my/org-link-preview-guard (ov after &rest _)
      "Remove preview overlay OV before text is inserted at its start."
      (unless after (delete-overlay ov)))

    (defun my/org-internal-link-previews (beg end)
      "Icon + description overlays for [[*heading]] and [[#custom-id]] links."
      (save-excursion
        (goto-char beg)
        (while (re-search-forward org-link-bracket-re end t)
          (let* ((mb (match-beginning 0))
                 (me (match-end 0))
                 (path (match-string-no-properties 1))
                 (desc (match-string-no-properties 2))
                 (icon (pcase (and (> (length path) 0) (aref path 0))
                         (?* (nerd-icons-mdicon "nf-md-format_header_pound"))
                         (?# (nerd-icons-mdicon "nf-md-pound")))))
            (when (and icon
                       ;; skip half-edited links that swallowed the next line
                       (not (string-match-p "\n" (buffer-substring-no-properties mb me)))
                       (not (seq-some (lambda (o) (overlay-get o 'my/internal-link))
                                      (overlays-in mb me))))
              (let ((ov (make-overlay mb me)))
                (overlay-put ov 'my/internal-link t)
                (overlay-put ov 'evaporate t)
                (overlay-put ov 'display
                             (concat icon " "
                                     (propertize (or desc (substring path 1))
                                                 'face 'org-link)))
                (my/org-link-truncate-display ov)
                ;; remove the overlay when you type in front of it or edit inside it
                (overlay-put ov 'insert-in-front-hooks (list #'my/org-link-preview-guard))
                (overlay-put ov 'modification-hooks (list #'my/org-link-preview-guard))))))))

    (defvar my/org-link-preview-max-width 90
      "Truncate beautified link display strings longer than this.")

    (defun my/org-link-truncate-display (ov)
      "Shorten OV's display string so it stays on one screen line."
      (let ((d (overlay-get ov 'display)))
        (when (and (stringp d)
                   (> (string-width d) my/org-link-preview-max-width))
          (overlay-put ov 'help-echo d)
          (overlay-put ov 'display
                       (truncate-string-to-width
                        d my/org-link-preview-max-width nil nil "…")))))

    (defun my/org-transclude-link-previews (beg end)
      "Preview links inside #+transclude: keywords, which Org doesn't parse as links."
      (save-excursion
        (goto-char beg)
        (while (re-search-forward "^[ \t]*#\\+transclude:[ \t]*" end t)
          (when (looking-at org-link-bracket-re)
            (let* ((mb (match-beginning 0))
                   (me (match-end 0))
                   (link (save-excursion (goto-char mb) (org-element-link-parser)))
                   (preview (and link
                                 (org-link-get-parameter
                                  (org-element-property :type link) :preview))))
              (when (and preview
                         (not (string-match-p "\n" (buffer-substring-no-properties mb me)))
                         (not (seq-some (lambda (o) (overlay-get o 'my/internal-link))
                                        (overlays-in mb me))))
                (let ((ov (make-overlay mb me)))
                  (overlay-put ov 'my/internal-link t) ; reuse: toggle + dedupe logic
                  (overlay-put ov 'evaporate t)
                  (overlay-put ov 'insert-in-front-hooks (list #'my/org-link-preview-guard))
                  (overlay-put ov 'modification-hooks (list #'my/org-link-preview-guard))
                  (if (funcall preview ov (org-element-property :path link) link)
                      ;; (my/org-link-truncate-display ov)
                      (delete-overlay ov)))))))))

    (defun my/org-link--preview-span (mb me)
      "Ensure the link at MB..ME has exactly one preview covering it.
Delete leftover previews from half-edited links inside the span."
      (let (exact)
        (dolist (o (overlays-in mb me))
          (when (and (or (overlay-get o 'org-image-overlay)
                         (memq o org-link-preview-overlays))
                     (/= (overlay-start o) (overlay-end o)))
            (if (and (= (overlay-start o) mb) (= (overlay-end o) me))
                (setq exact t)
              (delete-overlay o))))
        (unless exact
          (org-link-preview-region t nil mb me))))

    (defun my/org-link-preview-jit (beg end)
      "Preview Org links on the lines covering BEG..END when jit-lock fontifies them."
      (when (derived-mode-p 'org-mode)
        (condition-case err
            (save-excursion
              (let ((lbeg (progn (goto-char beg) (line-beginning-position)))
                    (lend (progn (goto-char end) (line-end-position))))
                (when (< lbeg lend)
                  ;; Only preview links that don't have a preview yet
                  (goto-char lbeg)
                  (while (re-search-forward org-link-any-re lend t)
                    (let ((mb (match-beginning 0))
                          (me (match-end 0)))
                      (my/org-link--preview-span mb me)
                      (goto-char me)))
                  (when (bound-and-true-p org-link-beautify-mode)
                    (my/org-internal-link-previews lbeg lend)
                    (my/org-transclude-link-previews lbeg lend))
                  (dolist (ov (overlays-in lbeg lend))
                    (when (memq ov org-link-preview-overlays)
                      (if (save-excursion
                            (goto-char (overlay-start ov))
                            (search-forward "\n" (overlay-end ov) t))
                          (delete-overlay ov)
                        (my/org-link-truncate-display ov)
                        (unless (overlay-get ov 'insert-in-front-hooks)
                          (overlay-put ov 'insert-in-front-hooks
                                       (list #'my/org-link-preview-guard)))))))))
          (error (message "[preview-jit] error: %S" err)))))

    ;; Keep the truncation working post processesing (e.g., toggling image)
    (defun my/org-link-preview-postprocess (&rest _)
      "Truncate and guard link previews after Org creates them."
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (when (and (derived-mode-p 'org-mode) org-link-preview-overlays)
            (dolist (ov org-link-preview-overlays)
              (when (overlay-buffer ov)
                (my/org-link-truncate-display ov)
                (unless (overlay-get ov 'insert-in-front-hooks)
                  (overlay-put ov 'insert-in-front-hooks
                               (list #'my/org-link-preview-guard)))))))))

    (advice-add 'org-link-preview--process-queue :after #'my/org-link-preview-postprocess)

    (add-hook 'org-mode-hook
              (lambda ()
                (jit-lock-register #'my/org-link-preview-jit)))

    (defun my/org-link-beautify-toggle ()
      "Keep custom previews in sync with `org-link-beautify-mode'."
      (when org-link-beautify-mode
        (my/org-link-install-file-preview))
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (when (derived-mode-p 'org-mode)
            (save-restriction
              (widen)
              (if org-link-beautify-mode
                  (progn
                    (my/org-internal-link-previews (point-min) (point-max))
                    (my/org-transclude-link-previews (point-min) (point-max)))
                (remove-overlays (point-min) (point-max) 'my/internal-link t)))))))

    (add-hook 'org-link-beautify-mode-hook #'my/org-link-beautify-toggle)

    (defun add-icons (_ov _path link)
      "Return custom icons for some link types, nil for the rest."
      (let ((path (org-element-property :path link)))
        (pcase (org-element-property :type link)
          ("tb"           (nerd-icons-flicon "nf-linux-thunderbird"))
          ("gls"          (nerd-icons-mdicon "nf-md-book_search"))
          ;; Strip "::44" so the extension decides the icon (pdf, epub, djvu...)
          ("doc"          (nerd-icons-icon-for-file (car (split-string path "::"))))
          ;; Site icon for GitHub, YouTube, etc., a generic one otherwise
          ("web"          (nerd-icons-icon-for-url (car (split-string path "::")))))))


    (advice-add 'org-link-beautify--return-icon :before-until #'add-icons)
    (org-link-set-parameters
     "tb"  ; short prefix
     :follow (lambda (message-id)
               (start-process "thunderbird" nil "thunderbird" "-mail" (concat "mid:" message-id))
               (start-process "bash" nil "bash" "-ic" "thunderbird")
               )
     )
    )

  ;; Beautify table
  (use-package textui
    :straight (textui :type git :host github :repo "yibie/textui"))

  (use-package org-table-widget
    :straight (org-table-widget :type git :host github :repo "yibie/org-table-widget")
    :after org
    :hook (org-mode . org-table-widget-mode)
    :config
    (require 'org-table-widget-max-width)
    (setq my/org-table-widget-max-column-width 80)

    (setq org-table-widget-link-beautify-images t)
    (require 'org-table-widget-link-beautify)
    )

  (defun my/open-super-agenda ()
    (interactive)
    (unless (get-buffer "*elfeed-search*")
      (progn (org-agenda nil "a") (delete-other-windows))))

  (add-hook 'emacs-startup-hook
            (lambda ()
              (run-with-idle-timer 0.5 nil #'my/open-super-agenda)))

  (set-face-attribute 'org-agenda-clocking nil :background "light gray" :box '(:color "light gray"))
  '(org-document-info ((t (:foreground "dark orange"))))

  (defun my/top-heading-title ()
    "Category or top-level heading title for the entry at point (Org buffer)."
    (save-excursion
      (while (org-up-heading-safe))
      (let ((category (org-entry-get nil "CATEGORY"))
            (file-name (file-name-sans-extension (buffer-name)))
            (title (org-get-heading t t t t)))
        (truncate-string-with-ellipsis
         (if (member category (list nil "" file-name)) (or title "") category)
         24))))

  (defun get-top-heading-in-block ()
    "Top-level heading (or category) for use in `org-agenda-prefix-format'."
    (cond
     ;; Normal case: Org evaluates the prefix in the source buffer, at the heading.
     ((and (derived-mode-p 'org-mode) (org-at-heading-p))
      (my/top-heading-title))
     ;; In the agenda buffer (e.g. redraw after clock-in): follow the line's marker.
     ((and (derived-mode-p 'org-agenda-mode) (org-get-at-bol 'org-hd-marker))
      (org-with-point-at (org-get-at-bol 'org-hd-marker)
        (my/top-heading-title)))
     ;; Time-grid lines and anything else.
     (t "")))
  (defun my/org-agenda-s-or-d-prefix ()
    "Return plain prefix 'S: MM-DD Ddd' or 'D: MM-DD Ddd' or \"\"."
    (let ((s (org-entry-get nil "SCHEDULED"))
          (d (org-entry-get nil "DEADLINE")))
      (cond
       (s (format "S: %s"
                  (format-time-string "%m-%d %a"
                                      (org-time-string-to-time s))))
       (d (format "D: %s"
                  (format-time-string "%m-%d %a"
                                      (org-time-string-to-time d))))
       (t ""))))

  ;; faces
  (defface my-org-agenda-scheduled-face
    '((t :foreground "DarkBlue" :weight bold))
    "Face for scheduled prefix in agenda.")

  (defface my-org-agenda-deadline-face
    '((t :foreground "Firebrick" :weight bold))
    "Face for deadline prefix in agenda.")
  ;; finalize hook: colorize the prefixes in the built agenda buffer
  (defun my/org-agenda-colorize-s-d-prefix ()
    "Apply faces to `S:` / `D:` prefixes produced by `my/org-agenda-s-or-d-prefix`."
    (when (derived-mode-p 'org-agenda-mode)
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-min))
          ;; match "S: 09-22 Mon" or "D: 09-30 Tue"
          (while (re-search-forward "\\(S: \\|D: \\)[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+"
                                    nil t)
            (let ((type (match-string 1))
                  (beg (match-beginning 0))
                  (end (match-end 0)))
              (add-text-properties
               beg end `(face ,(if (string= type "S: ")
                                   'my-org-agenda-scheduled-face
                                 'my-org-agenda-deadline-face)))))))))

  (add-hook 'org-agenda-finalize-hook #'my/org-agenda-colorize-s-d-prefix)

  (setq org-agenda-current-time-string "---*> now <*---"
        org-agenda-time-grid '((weekly today require-timed)
                               (800 1000 1200 1400 1600 1800 2000)
                               "…  " "---------------")
        org-agenda-prefix-format '((agenda . " %-24:(get-top-heading-in-block)  %12t  %s %-4e")
                                   (todo . " %-24:(get-top-heading-in-block) %-4e ")
                                   (tags . " %-24:(get-top-heading-in-block) %-6e")
                                   (search . " %-24:(get-top-heading-in-block) %-6e")))

  ;; Save org buffers after quiting agenda mode
  (advice-add 'org-agenda-quit :before #'(lambda () (interactive) (let ((inhibit-message t)) (org-save-all-org-buffers))))

  ;; Don't show logs at startup
  (setq org-agenda-start-with-log-mode nil)
  ;; Don't show repeated tasks in the future
  (setq org-agenda-show-future-repeats nil)
  ;; Show closed items, not the clocked ones
  (setq org-agenda-log-mode-items '(closed clock))
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)
  (setq org-log-repeat nil) ;; Don't add done repeated task time done
  ;; Show today's clocked report
  (setq org-clock-clocktable-default-properties '(:maxlevel 2 :narrow 40! :link t :sort (5 . ?t) :fileskip0 t :stepskip0 t :scope agenda :block today :properties ("Effort")))
  ;; Persist clock history on Emacs close
  (org-clock-persistence-insinuate)
  (setq org-clock-persist t)
  (setq org-effort-durations '(("m" . 1) ("h" . 60) ("d" . 1440) ("w" . 10080) ("mon" . 43200) ("y" . 525960.0)))
  (setq org-global-properties
        '(("COLUMNS". "%50ITEM(Task) %2PRIORITY %5Effort(Effort){:} %5CLOCKSUM(Spent)")
          ("TYPE_ALL" . "activity hub standalone")))

  ;; Make the key itself show up in the key prompt, even in files that don't use it yet
  (add-to-list 'org-default-properties "TYPE")

  (defun my/org-clock-save-buffer ()
    "Save the buffer after a clock event, if it has a file and is modified."
    (when (and (buffer-file-name) (buffer-modified-p))
      (save-buffer)))
  (add-hook 'org-clock-in-hook #'my/org-clock-save-buffer)
  (add-hook 'org-clock-out-hook #'my/org-clock-save-buffer)
  (add-hook 'org-clock-cancel-hook #'my/org-clock-save-buffer)

  ;; Convert effort to HH:MM format
  (defun org-normalize-effort ()
    "Convert effort to HH:MM format in Org mode without causing recursion."
    (when (org-entry-get nil "Effort")
      (let ((inhibit-org-property-changed-functions t)
            (effort (org-duration-from-minutes
                     (org-duration-to-minutes (org-entry-get nil "Effort")))))
        (org-entry-put nil "Effort" effort))))

  ;; For repeated tasks having ADJUST_TO_WEEKEND property
  ;; adjust the repeated date to a weekend
  (defun my/org-adjust-to-weekend (date)
    "Adjust DATE to the next weekend if it falls on a weekday."
    (let* ((day (calendar-day-of-week (calendar-gregorian-from-absolute (org-time-string-to-absolute date)))))
      (cond
       ;; If Monday to Friday, shift to Saturday
       ((and (>= day 1) (<= day 5))
        (format-time-string "<%Y-%m-%d %a>" (time-add (org-time-string-to-time date) (days-to-time (- 6 day)))))
       ;; If Saturday or Sunday, leave as is
       (t date))))

  (defun my/org-first-weekend-of-next-month ()
    "Return timestamp string for the first weekend (Sat/Sun) of the next month."
    (let* ((now (current-time))
           (decoded (decode-time now))
           (month (nth 4 decoded))
           (year (nth 5 decoded))
           ;; Move to first day of next month
           (first-next-month (encode-time 0 0 0 1 (1+ month) year)))
      ;; Loop through first 7 days of next month to find Sat or Sun
      (cl-loop for i from 0 to 6
               for date = (time-add first-next-month (days-to-time i))
               for dow = (string-to-number (format-time-string "%u" date)) ; 6=Sat, 7=Sun
               when (or (= dow 6) (= dow 7))
               return (format-time-string (org-time-stamp-format) date))))

  (defun my/org-adjust-repeater-to-weekend ()
    "When a repeater updates, adjust it to the next weekend if it falls on a weekday."
    (when (org-entry-get nil "FIRST_WEEKEND_REPEAT")
      (let ((new-date (my/org-first-weekend-of-next-month)))
        (org-entry-put nil "SCHEDULED" new-date)))
    (when (org-entry-get nil "ADJUST_TO_WEEKEND")
      (let* ((scheduled (org-entry-get nil "SCHEDULED"))
             (deadline (org-entry-get nil "DEADLINE")))
        (when scheduled
          (org-entry-put nil "SCHEDULED" (my/org-adjust-to-weekend scheduled)))
        (when deadline
          (org-entry-put nil "DEADLINE" (my/org-adjust-to-weekend deadline))))))

  (add-hook 'org-todo-repeat-hook #'my/org-adjust-repeater-to-weekend)

  (defvar inhibit-org-property-changed-functions nil
    "Prevent org-property-changed-functions from being triggered.")

  (defun org-effort-normalization-hook (property _value)
    "Normalize effort format when the Effort property is modified."
    (when (and (string= property "Effort")
               (not inhibit-org-property-changed-functions))
      (org-normalize-effort)))

  (add-hook 'org-property-changed-functions 'org-effort-normalization-hook)

  ;; Remove space before header
  (setq org-super-agenda-header-prefix "")

  ;; Agenda setup
  ;; Date for one week from today; used for deadline
  (setq one-week-from-today (format-time-string "%Y-%m-%d" (org-read-date nil t "+1w")))
  ;; Move habit bar
  (setq org-habit-graph-column 60)
  (add-to-list 'org-default-properties "SKIP_IN_A_WEEK") ;; Property to ignore tasks in agenda
  (setq org-agenda-custom-commands
        '(("a" "Default agenda"
           (
            (agenda ""
                    ((org-agenda-span 'day)
                     (org-agenda-prefix-format '((agenda . " %?-24:(get-top-heading-in-block)%?-12t%?-s %4e ")))
                     (org-super-agenda-groups
                      '((:name none
                               :time-grid t
                               :scheduled today
                               :scheduled past)
                        (:discard (:anything))
                        ))))
            (alltodo ""
                     (
                      (org-agenda-overriding-header "")
                      (org-agenda-sorting-strategy '(timestamp-up))
                      (org-agenda-prefix-format '((todo . " %-22:(get-top-heading-in-block) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
                      (org-super-agenda-groups
                       '(
                         (:discard (:scheduled today))
                         (:name "Tasks" :todo "NEXT")
                         (:discard (:anything))
                         ))))
            (agenda nil
                    (
                     (org-agenda-span 'day)
                     (org-super-agenda-header-separator "")
                     (org-agenda-format-date "")
                     (org-deadline-warning-days 7)
                     (org-agenda-prefix-format '((agenda . " %-24(get-top-heading-in-block)%s %4e ")))
                     (org-agenda-deadline-leaders '("Deadline: " "(%1dd.)" "%2d d. ago: "))
                     (org-super-agenda-groups
                      `((:discard (:log closed))
                        (:discard (:scheduled t))
                        (:name "Deadline"
                               :and (:deadline (before ,one-week-from-today) :not (:todo "BLOCKED")))
                        (:discard (:anything))
                        ))))
            (alltodo ""
                     (
                      (org-agenda-sorting-strategy '(timestamp-up))
                      (org-agenda-prefix-format '((todo . " %-22:(get-top-heading-in-block) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
                      (org-agenda-overriding-header "")
                      (org-super-agenda-groups
                       '(
                         (:discard (:todo "NEXT" :scheduled today))
                         (:name "Blocked" :todo "BLOCKED")
                         (:name "High priority"
                                :priority "A")
                         (:name "Capture"
                                :file-path ".*capture.org")
                         (:name "Tasks" :and (:file-path ".*/tasks.org" :not (:property "SKIP_IN_A_WEEK")))
                         (:discard (:anything))
                         ))))
            (alltodo ""
                     (
                      (org-agenda-overriding-header "")
                      (org-agenda-sorting-strategy '(timestamp-up))
                      (org-agenda-prefix-format '((todo . " %-22:(get-top-heading-in-block) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
                      (org-super-agenda-groups
                       `((:discard (:scheduled today :priority "A"))
                         (:name "In a week" :and (:scheduled (before ,one-week-from-today) :not (:property "SKIP_IN_A_WEEK") :not (:todo "NEXT") :not (:file-path ".*/tasks.org") :not (:file-path ".*/other_tasks.org") :not (:file-path ".*/capture.org")))
                         (:discard (:anything))
                         ))))
            ))
          ("o" "Others"
           ((alltodo ""
                     (
                      (org-agenda-prefix-format '((todo . " %-5e")))
                      (org-agenda-overriding-header "")
                      (org-super-agenda-header-separator "")
                      (org-super-agenda-groups
                       '(
                         (:name "Capture"
                                :file-path ".*capture.org")
                         (:name "\nTasks"
                                :file-path ".*/tasks.org")
                         (:discard (:anything))
                         ))))
            (todo "DONE" ((org-agenda-overriding-header "\nCompleted")))
            (todo "CANCELED" ((org-agenda-overriding-header "\nCanceled")))
            ))
          ("c" "Calendar"
           (
            (agenda ""
                    ((org-agenda-prefix-format '((agenda . " %-24(get-top-heading-in-block)  %?-12t%s %4e "))))
                    )))
          ))

  (use-package org-super-agenda
    ;; Should be loaded at the start
    :init (org-super-agenda-mode)
    :config
    ;; Open parent element when switching from agenda
    (advice-add 'org-agenda-switch-to :after
                #'(lambda ()
                    (bookmark-set "agenda")
                    (org-up-element)
                    (org-up-element)
                    (evil-toggle-fold)
                    (evil-toggle-fold)
                    (bookmark-jump "agenda")
                    ))

    ;; Truncate lines in agenda buffer
    (add-hook 'org-agenda-finalize-hook (lambda () (interactive) (let ((inhibit-message t)) (setq truncate-lines t))))

    (defun my/org-agenda-goto-smart ()
      "Go to org heading, reusing window if file is already visible.
      If the target buffer is already visible in another window, close the agenda window."
      (interactive)
      (let* ((marker (or (org-get-at-bol 'org-marker)
                         (org-agenda-error)))
             (buffer (marker-buffer marker))
             (pos (marker-position marker))
             (window (get-buffer-window buffer))
             (agenda-window (selected-window)))
        (if window
            ;; Buffer already visible, switch to that window and close agenda
            (progn
              (select-window window)
              (delete-window agenda-window))
          ;; Buffer not visible, use current window
          (switch-to-buffer buffer))
        (goto-char pos)
        (org-show-context 'agenda)
        (recenter)))

    (with-eval-after-load 'org
      (with-eval-after-load 'evil
        (defun my/org-agenda-evil-bindings ()
          ;; 1) Normal agenda buffer bindings: buffer-local to this agenda buffer
          (evil-local-set-key 'motion (kbd "q") #'org-agenda-quit)
          (evil-local-set-key 'motion (kbd "C-h") #'evil-window-left)
          (evil-local-set-key 'motion (kbd "C-l") #'evil-window-right)
          (evil-local-set-key 'motion (kbd "C-j") #'my/org-agenda-goto-smart)
          (evil-local-set-key 'motion (kbd "C-m") #'my/org-agenda-goto-smart)
          (evil-local-set-key 'motion (kbd "<return>") #'my/org-agenda-goto-smart)
          (evil-local-set-key 'motion (kbd "gj") #'org-agenda-next-item)
          (evil-local-set-key 'motion (kbd "gk") #'org-agenda-previous-item)
          (evil-local-set-key 'motion (kbd "gx") #'org-open-at-point-global)

          ;; 2) Super-agenda *header* bindings: buffer-local copy of the header map
          (when (boundp 'org-super-agenda-header-map)
            (setq-local org-super-agenda-header-map
                        (copy-keymap org-super-agenda-header-map))
            (evil-define-key 'motion org-super-agenda-header-map
              (kbd "q") #'org-agenda-quit
              (kbd "C-h") #'evil-window-left
              (kbd "C-l") #'evil-window-right
              (kbd "C-j") #'my/org-agenda-goto-smart
              (kbd "C-m") #'my/org-agenda-goto-smart
              (kbd "<return>") #'my/org-agenda-goto-smart
              (kbd "gj") #'org-agenda-next-item
              (kbd "gk") #'org-agenda-previous-item
              (kbd "gx") #'org-open-at-point-global)))

        (add-hook 'org-agenda-mode-hook #'my/org-agenda-evil-bindings)))
    (setq org-super-agenda-header-map (make-sparse-keymap))
    )

  (setq org-capture-templates
        `(("d" "default" entry (file ,(concat my/notes-dir "/capture.org"))
           "* TODO %?\n")))

  ;; Clocking
  (setq ;; Resume when clocking into task with open clock
   org-clock-in-resume t
   ;; Remove log if task was clocked for 0:00 (accidental clocking)
   org-clock-out-remove-zero-time-clocks t
   ;; The default value (5) is too conservative.
   org-clock-history-length 20
   ;; Only today's clocked time is considered
   ;; org-clock-mode-line-total 'today
   )

  (defun my/org-clock-sum-today-current-entry ()
    (save-restriction
      (org-narrow-to-subtree)
      (let* ((today (format-time-string "%Y-%m-%d"))
             (tstart (concat today " 00:00"))
             (tend   (concat today " 23:59")))
        (org-clock-sum tstart tend))))

  ;; Clock in clock out hooks with the bar
  (defun my/add-clock-tmp-file ()
    (let* ((today-mins (save-restriction
                         (org-narrow-to-subtree)
                         (let* ((today  (format-time-string "%Y-%m-%d"))
                                (tstart (concat today " 00:00"))
                                (tend   (concat today " 23:59")))
                           (org-clock-sum tstart tend))))
           (lines (list (org-get-heading t t t t)
                        (or (org-entry-get nil "Effort") "")
                        (substring-no-properties (org-clock-get-clock-string))
                        (format "%s" today-mins)
                        (what-line)
                        (or (buffer-file-name) ""))))
      (with-temp-file "/tmp/org_current_task"
        (insert (mapconcat (lambda (s) (concat s " ")) lines "\n") "\n"))))

  (defun my/org-clock-out-done ()
    "Clock out and switch state of task to done"
    (interactive)
    (setq org-clock-out-switch-to-state "DONE")
    (org-clock-out)
    (setq org-clock-out-switch-to-state "TODO"))

  (defun my/get-org-scheduled-time-range (s)
    "Transform `SCHEDULED: <DATE DAY HH:MM-HH:MM>` in string S to
   `SCHEDULED: <DATE DAY HH:MM>`."
    (when (stringp s)
      (replace-regexp-in-string
       "<\\([^>]+\\) [0-9]\\{2\\}:[0-9]\\{2\\}-\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)>"
       "<\\1 \\2>"
       s)))

  (defun my/org-goto-next-scheduled ()
    "Go to the next entry with the closest future scheduled timestamp (including time) from all Org files in the agenda."
    (interactive)
    (let ((closest-entry nil)
          (closest-timestamp (time-add (current-time) (days-to-time 365)))) ; Initialize with a far future timestamp

      ;; Read the list of files from the file specified by org-agenda-files
      (with-temp-buffer
        (insert-file-contents org-agenda-files)
        (setq org-agenda-file-list (split-string (buffer-string) "\n" t)))

      ;; Iterate over each file in the Org agenda file list
      (dolist (file org-agenda-file-list)
        (with-current-buffer (find-file-noselect file)
          ;; Iterate over each entry in the buffer
          (org-map-entries
           (lambda ()
             (let* (
                    ;; (scheduled (org-entry-get nil "SCHEDULED"))
                    (scheduled (my/get-org-scheduled-time-range (org-entry-get nil "SCHEDULED")))
                    (timestamp (and scheduled (org-time-string-to-time scheduled))))
               ;; Compare the timestamp (with time) with the closest-timestamp and future timestamps
               (when (and timestamp
                          (time-less-p (current-time) timestamp)
                          (time-less-p timestamp closest-timestamp)
                          (string-match-p "[0-9]+:[0-9]+" scheduled))
                 (setq closest-entry (point-marker))
                 (setq closest-timestamp timestamp)))))))

      ;; Go to the closest entry if found
      (if closest-entry
          (progn
            (switch-to-buffer (marker-buffer closest-entry))
            (goto-char (marker-position closest-entry))
            (org-reveal) (org-fold-show-entry) (org-fold-show-children)
            )
        (message "No entry found with a future scheduled timestamp including time."))))

  (add-hook 'org-clock-in-hook #'my/add-clock-tmp-file)

  (dolist (advice '(org-clock-out
                    org-clock-cancel))
    (advice-add advice :before #'(lambda (&rest pos) (shell-command "/bin/rm /tmp/org_current_task 2> /dev/null")))
    )

  (defun my/org-toggle-last-clock (arg)
    "Toggles last
Clock out if an active clock is running (or cancel it if prefix ARG is non-nil).
If no clock is active, then clock into the last item. See `org-clock-in-last' to
see how ARG affects this command."
    (interactive "P")
    (require 'org-clock)
    (cond ((org-clocking-p)
           (if arg
               (org-clock-cancel)
             (org-clock-out)))
          ((and (null org-clock-history)
                (or (org-on-heading-p)
                    (org-at-item-p))
                (y-or-n-p "No active clock. Clock in on current item?"))
           (org-clock-in))
          ((org-clock-in-last arg))))


  ;; Source code indentation
  (setq org-src-preserve-indentation t
        org-fontify-quote-and-verse-blocks t
        org-src-fontify-natively t               ;; Syntax highlight in #+BEGIN_SRC blocks
        org-confirm-babel-evaluate nil
        org-src-tab-acts-natively t
        org-edit-src-content-indentation 0)

  (custom-set-faces
   '(org-block ((t (:inherit fixed-pitch :height 1.1))))
   ;; Background is nil because org-block-end-line background shows in header
   ;; Check https://github.com/doomemacs/themes/issues/453
   '(org-block-begin-line ((t (:background unspecified :weight bold))))
   '(org-block-end-line ((t (:background unspecified :weight bold))))
   )

  ;; Used by babel
  (use-package deflate) ;; Needed by plantuml-mode
  (use-package plantuml-mode
    :config
    (setq plantuml-executable-path "plantuml")
    (setq plantuml-default-exec-mode 'executable)
    (add-to-list 'org-src-lang-modes '("plantuml" . plantuml))
    )
  (use-package yaml-mode)
  (use-package dockerfile-mode)
  (use-package docker-compose-mode)
  (use-package lua-mode)

  (use-package ob-async)
  (require 'ob-makefile)

  ;; Run/highlight code using babel in org-mode
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((python . t)
     (sql . t)
     (lua . t)
     (plantuml . t)
     (makefile . t)
     (emacs-lisp . t)
     (shell . t)
     ))

  ;; Enables to add snippets for code blocks
  (use-package org-tempo
    :straight nil
    :init
    ;; Hack to make sure that preambles are added once only
    ;; Init and emacs startup hooks doesn't work while using daemons
    (unless (boundp 'preambles-flag)
      (setq org-format-latex-header (concat org-format-latex-header "\n\\def\\orgpreview{}\n\\input{$HOME/.config/latex/preamble.tex}\n"))
      )
    (setq preambles-flag t)
    :config
    (add-to-list 'org-structure-template-alist '("shell" . "src sh"))
    (add-to-list 'org-structure-template-alist '("bash" . "src bash"))
    (add-to-list 'org-structure-template-alist '("py" . "src python"))
    (add-to-list 'org-structure-template-alist '("scala" . "src scala"))
    (add-to-list 'org-structure-template-alist '("markdown" . "src markdown"))
    (add-to-list 'org-structure-template-alist '("sql" . "src sql"))
    (add-to-list 'org-structure-template-alist '("elisp" . "src emacs-lisp"))
    (add-to-list 'org-structure-template-alist '("lua" . "src lua"))
    )

  ;; Fixes cutout shaded background in code blocks
  (use-package org-block-wrap
    :straight (org-block-wrap :host gitlab :repo "vegasharmon/org-block-wrap")
    :hook (org-mode . org-block-wrap-mode))

  ;; Go in the block with insert mode after inserting it
  (advice-add 'org-insert-structure-template :after #'(lambda (orig-fun &rest args) (newline) (evil-previous-line)))

  ;; To export to markdown
  (require 'ox-md)

  (defun my/org-to-clipboard-as-markdown ()
    "Export to clipboard as markdown"
    (interactive)
    (let ((org-export-with-toc nil))
      (with-current-buffer (org-md-export-as-markdown)
        (clipboard-kill-region (point-min) (point-max))
        (delete-window)
        (evil-exit-visual-state))))

  ;; Exporting settings
  (setq org-export-with-broken-links t
        org-export-coding-system 'utf-8
        org-export-preserve-breaks t
        org-export-with-todo-keywords nil)

  ;; Move org exported files to another directory
  (defvar my/org-export-dir "/tmp/org_export/")

  (defun my/org-export-pdf-and-open ()
    "Export current Org buffer to PDF and open it."
    (interactive)
    (org-open-file (org-latex-export-to-pdf)))

  (defun my/org-export-explicit-file-name (subtreep)
    "Return EXPORT_FILE_NAME from the subtree property or buffer keyword, if set."
    (or (and subtreep (org-entry-get nil "EXPORT_FILE_NAME" 'selective))
        (cadr (assoc "EXPORT_FILE_NAME"
                     (org-collect-keywords '("EXPORT_FILE_NAME"))))))

  (defun my/org-export-to-dir (orig extension &optional subtreep pub-dir)
    (let ((explicit (my/org-export-explicit-file-name subtreep)))
      (if (and (null pub-dir)
               (member extension '(".tex" ".pdf"))
               ;; Only redirect if no explicit directory was given
               (not (and explicit (file-name-directory explicit))))
          (progn
            (make-directory my/org-export-dir t)
            (funcall orig extension subtreep my/org-export-dir))
        (funcall orig extension subtreep pub-dir))))

  (advice-add 'org-export-output-file-name :around #'my/org-export-to-dir)

  (use-package htmlize :ensure t)   ; optional: coloured code blocks

  (use-package org-html-clip
    :ensure nil
    :straight nil
    :after org
    :bind (:map org-mode-map ("C-c e h" . my/org-html-to-clipboard)))

  (use-package org-eer
    :ensure nil
    :straight nil
    :if (equal (daemonp) "org")      ; only in your org daemon
    :demand t                        ; must be loaded before Thunderbird opens an email
    :custom
    (my/eer-dir "~/.cache/eer/")
    (my/eer-greeting-fmt "Hello %s,"))

  ;; Functions used for org-protocol to refile using a floating frame
  (defun my/close-client-frame (frame)
    (when (frame-live-p frame)
      (delete-frame frame)))

  (use-package org-protocol
    :straight nil
    :ensure nil
    :config

    (defun my/floating-capture-frame ()
      "Return a visible frame named \"floating\" on the monitor under the mouse.
Reuses the hidden frame from an earlier capture if there is one."
      (pcase-let* ((`(,wx ,wy ,ww ,wh) (alist-get 'workarea (my/monitor-at-pointer)))
                   (width  (floor (* 0.75 ww)))
                   (height (floor (* 0.5 wh)))
                   (frame  (or (seq-find (lambda (f) (equal (frame-parameter f 'name) "floating"))
                                         (frame-list))
                               (make-frame '((name . "floating")
                                             (minibuffer . t)
                                             (visibility . nil))))))
        (set-frame-size frame width height t)
        (set-frame-position frame (+ wx (/ (- ww width) 2)) wy)
        (make-frame-visible frame)
        (select-frame-set-input-focus frame)
        frame))

    (defun my/org-protocol-capture-floating (url)
      "Run org-protocol URL in a floating frame on the monitor under the mouse."
      (let* ((frame (my/floating-capture-frame))
             (close (lambda ()
                      (when (frame-live-p frame)
                        (make-frame-invisible frame t)))))
        (condition-case nil
            (cl-letf (((symbol-function #'org-switch-to-buffer-other-window)
                       (symbol-function #'switch-to-buffer))
                      ;; The capture handler is :kill-client and calls
                      ;; `server-edit'; there is no client buffer here.
                      ((symbol-function #'server-edit) #'ignore))
              (org-protocol-check-filename-for-protocol url nil nil)
              (if (string-prefix-p "CAPTURE-" (buffer-name))
                  ;; Interactive template: hide the frame when the capture buffer dies.
                  (progn (delete-other-windows)
                         (add-hook 'kill-buffer-hook close nil t))
                ;; :immediate-finish template: already done.
                (funcall close)))
          ((error quit) (funcall close)))))

    (dolist (template
             `(("url" "org-capture-url" entry
                (file ,(concat my/notes-dir "/capture.org"))
                "* TODO %:annotation" :immediate-finish t)
               ("clock" "URL to clock" plain
                (clock)
                "- %:annotation" :immediate-finish t :prepend t)
               ("refile" "refile entry" plain (function my/org-capture-refile-target)
                "- %:annotation" :immediate-finish t :prepend t)
               ("p" "org-capture-note" entry
                (file+headline ,(concat my/notes-dir "/papers.org") "Inbox")
                "* TODO %:description" :immediate-finish t)
               ("n" "org-capture-note" entry
                (file ,(concat my/notes-dir "/capture.org"))
                "* TODO %:description" :immediate-finish t)
               ("w" "Web site" entry
                (file ,(concat my/notes-dir "/org_protocol_html.org"))
                "* %a :website:\n\n%U %?\n\n%:initial")
               ("word" "Word" entry
                (file ,(concat my/notes-dir "/words.org"))
                "* %:link\n%:description" :immediate-finish t)
               ))

      (add-to-list 'org-capture-templates template))

    (setq org-protocol-default-template-key "q")
    )

  (defun my/org-open-all-links-in-subtree ()
    "Open all the links in the current subtree.
Note: this uses Org's internal variable `org-link--search-failed'."
    (interactive)
    (save-excursion
      (save-restriction
        (org-narrow-to-subtree)
        (goto-char (point-min))
        (let ((inhibit-message t)
              (message-log-max nil))
          (setq org-link--search-failed nil)
          (while (progn (org-next-link)
                        (not org-link--search-failed))
            (org-open-at-point))))))

  ;; Reveal/hide  entries after going to a heading {{{
  (defun my/org-reveal(&optional hide-other-headings)
    "Show entry and children of the current org heading."
    (interactive)
    (when (derived-mode-p 'org-mode)
      ;; Note: 'org-cycle-*' and 'org-fold-*' below are not not
      ;; available in Emacs 28 or below.
      (when (fboundp 'org-cycle-overview)
        (when hide-other-headings (org-cycle-overview))
        (org-fold-show-entry)
        (org-fold-show-children))
      ;; Passing '(4) (C-u): on each level of the hierarchy all siblings
      ;; are shown.
      (org-fold-reveal '(4))
      (recenter)))

  (defun my/org-reveal-keep-other(&rest args)
    (my/org-reveal))

  (defun my/org-reveal-hide-other(&rest args)
    (my/org-reveal t))

  (advice-add 'org-agenda-goto :after #'my/org-reveal-hide-other)
  (advice-add 'my/org-agenda-goto-smart :after #'my/org-reveal-hide-other)
  (advice-add 'my/org-goto-next-scheduled :after #'my/org-reveal-hide-other)
  (advice-add 'my/consult-org-agenda-by-priority :after #'my/org-reveal-hide-other)

  (advice-add 'org-agenda-switch-to :after #'my/org-reveal-hide-other)

  (advice-add 'org-clock-goto :after #'my/org-reveal-hide-other)

  (advice-add 'org-refile :after #'my/org-reveal-keep-other)
  (advice-add 'consult-line :after #'my/org-reveal-keep-other)
  (advice-add 'consult-grep :after #'my/org-reveal-keep-other)
  (advice-add 'consult-ripgrep :after #'my/org-reveal-keep-other)
  (advice-add 'consult-org-heading :after #'my/org-reveal-keep-other)
  (advice-add 'consult-org-agenda :after #'my/org-reveal-keep-other)
  ;; }}}

  (defun my/org-collapse-clocks ()
    "Replace all CLOCK lines before today in the current entry with a
single one that has the same total duration.  Today's clocks are kept."
    (interactive)
    (save-excursion
      (org-back-to-heading t)
      (let ((end (copy-marker (save-excursion (outline-next-heading) (point))))
            (today (format-time-string "%Y-%m-%d"))
            (total 0)
            (start-str nil)
            (ins nil))
        (while (re-search-forward
                "^[ \t]*CLOCK: \\[\\([^]]+\\)\\]--\\[[^]]+\\] +=> +\\([0-9]+\\):\\([0-9]+\\)[ \t]*$"
                end t)
          (let ((this-start (match-string 1)))
            ;; Only touch clocks whose start date is before today
            (when (string< (substring this-start 0 10) today)
              (setq total (+ total (* 60 (string-to-number (match-string 2)))
                             (string-to-number (match-string 3))))
              ;; Keep the earliest start time
              (when (or (null start-str) (string< this-start start-str))
                (setq start-str this-start))
              (unless ins
                (setq ins (copy-marker (line-beginning-position))))
              (delete-region (line-beginning-position)
                             (min (point-max) (1+ (line-end-position)))))))
        (when ins
          (goto-char ins)
          (let* ((system-time-locale "C")
                 (start (org-time-string-to-time (concat "[" start-str "]")))
                 (stop  (time-add start (* 60 total))))
            (insert (format "CLOCK: [%s]--[%s] => %d:%02d\n"
                            start-str
                            (format-time-string "%Y-%m-%d %a %H:%M" stop)
                            (/ total 60) (% total 60))))))))

  ;; Able to add clock time to log retrospectively
  (use-package org-retroclock
    :straight (:type git :host github :repo "Jotham-LEC/org-retroclock"))

  ;; {{{ Yanking links and inserting them using embark
;;; Helpers
  (defun my/org--slugify (s)
    "Turn S into a CUSTOM_ID-friendly slug."
    (let ((slug (downcase s)))
      (setq slug (replace-regexp-in-string "[^[:alnum:]]+" "-" slug))
      (string-trim slug "-+" "-+")))

  (defun my/org--unique-custom-id (base)
    "Return BASE, or BASE-N, so it isn't already a CUSTOM_ID in this buffer."
    (let ((id base) (n 1))
      (while (org-find-property "CUSTOM_ID" id)
        (setq n (1+ n)
              id (format "%s-%d" base n)))
      id))

  (defun my/org--file ()
    (buffer-file-name (buffer-base-buffer)))

  (defun my/org--heading ()
    "Current heading text with links flattened to their descriptions."
    (org-link-display-format (org-get-heading t t t t)))

  (defun my/org--description ()
    "Return \"<title>: <heading>\"."
    (let ((title (or (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))
                     (file-name-base (my/org--file)))))
      (format "%s: %s" title (my/org--heading))))

  (defun my/org--file-id ()
    "Return the file-level :ID: of the current buffer, or nil."
    (org-with-wide-buffer
     (goto-char (point-min))
     (unless (org-at-heading-p)
       (org-entry-get (point-min) "ID"))))

  (defun my/org--file-target ()
    "Return \"id:<file-id>\" if the file has a file-level ID, else \"file:<path>\"."
    (if-let* ((fid (my/org--file-id)))
        (concat "id:" fid)
      (concat "file:" (abbreviate-file-name (my/org--file)))))

  (defun my/org--link-string (&optional create-custom-id from-buffer)
    "Return an Org link to the heading at point.
Prefers the heading's :ID:, then :CUSTOM_ID:.  If neither exists, creates a
CUSTOM_ID when CREATE-CUSTOM-ID is non-nil, otherwise uses a *Heading search.
The file part uses the file-level :ID: when present, else the file path.
If FROM-BUFFER is the heading's own buffer, a heading search is inserted
as a plain [[*Heading]]."
    (save-excursion
      (org-back-to-heading t)
      (let* ((id (org-entry-get nil "ID"))
             (custom-id
              (and (not id)
                   (or (org-entry-get nil "CUSTOM_ID")
                       (and create-custom-id
                            (let ((new (my/org--unique-custom-id
                                        (my/org--slugify (my/org--heading)))))
                              (org-entry-put nil "CUSTOM_ID" new)
                              new)))))
             (same-buffer
              (and from-buffer
                   (eq (or (buffer-base-buffer from-buffer) from-buffer)
                       (or (buffer-base-buffer) (current-buffer))))))
        (cond
         (id
          (org-link-make-string (concat "id:" id) (my/org--heading)))
         (custom-id
          (org-link-make-string (concat (my/org--file-target) "::#" custom-id)
                                (my/org--description)))
         (same-buffer
          (org-link-make-string (concat "*" (org-get-heading t t t t))))
         (t
          (org-link-make-string (concat (my/org--file-target)
                                        "::*" (org-get-heading t t t t))
                                (my/org--description)))))))
;;; Yank commands

  (defun my/org--kill-link (link)
    (kill-new link)
    (message "Copied: %s" link))

  (defun my/org-yank-heading-link ()
    "Copy a link to the current heading: ID, then CUSTOM_ID, then ::*Heading."
    (interactive)
    (my/org--kill-link (my/org--link-string)))

  (defun my/org-yank-heading-custom-id-link ()
    "Copy a link to the current heading: ID, then CUSTOM_ID (created if missing)."
    (interactive)
    (my/org--kill-link (my/org--link-string t)))

;;; Embark actions

  (defun my/embark-org--heading-marker (target)
    "Return a marker for the Org heading TARGET.
Handles `org-marker' candidates (consult-org-heading), grep candidates
\(consult-ripgrep, \"file:line:text\"), and a heading at point."
    (cond
     ((get-text-property 0 'org-marker target))
     ((string-match "\\`\\(.+?\\):\\([0-9]+\\):" target)
      (let* ((file (expand-file-name (match-string 1 target) my/notes-directory))
             (line (string-to-number (match-string 2 target))))
        (with-current-buffer (find-file-noselect file)
          (org-with-wide-buffer
           (goto-char (point-min))
           (forward-line (1- line))
           (point-marker)))))
     ((and (derived-mode-p 'org-mode) (org-at-heading-p))
      (point-marker))
     (t (user-error "Can't find the heading for: %s" target))))

  (defun my/embark-org-insert-link (target)
    "Insert a link to heading TARGET: ID, then CUSTOM_ID, then ::*Heading."
    (let ((buf (current-buffer)))
      (insert (org-with-point-at (my/embark-org--heading-marker target)
                (my/org--link-string nil buf)))))

  (defun my/embark-org-insert-custom-id-link (target)
    "Insert a link to heading TARGET: ID, then CUSTOM_ID (created if missing)."
    (let ((buf (current-buffer)))
      (insert (org-with-point-at (my/embark-org--heading-marker target)
                (my/org--link-string t buf)))))

  (defun my/embark-org--heading-marker (target)
    "Return a marker for the Org heading TARGET.
Handles `org-marker' candidates (consult-org-heading), grep candidates
\(consult-ripgrep, \"file:line:text\"), and the heading at point."
    (cond
     ((get-text-property 0 'org-marker target))
     ((string-match "\\`\\(.+?\\):\\([0-9]+\\):" target)
      (let* ((file (expand-file-name (match-string 1 target) my/notes-dir))
             (line (string-to-number (match-string 2 target))))
        (with-current-buffer (find-file-noselect file)
          (org-with-wide-buffer
           (goto-char (point-min))
           (forward-line (1- line))
           (point-marker)))))
     ((derived-mode-p 'org-mode) (point-marker))
     (t (user-error "No Org heading location for %s" target))))

  (with-eval-after-load 'embark-org
    (define-key embark-org-heading-map (kbd "j") #'my/embark-org-insert-link)
    (define-key embark-org-heading-map (kbd "J") #'my/embark-org-insert-custom-id-link)
    (keymap-set embark-org-heading-map "c" #'org-clock-in)
    )

  (defvar-keymap my/embark-grep-heading-map
    :doc "Org heading link actions for grep candidates."
    "j" #'my/embark-org-insert-link
    "J" #'my/embark-org-insert-custom-id-link
    "c" #'org-clock-in
    )

  (with-eval-after-load 'embark-consult
    (setf (alist-get 'consult-grep embark-keymap-alist)
          (cons 'my/embark-grep-heading-map
                (ensure-list (alist-get 'consult-grep embark-keymap-alist)))))

  ;; If pasting a link to same file, use [*heading] [#custom-id] instead
  (defun my/org--same-file-p (type path)
    "Non-nil if a TYPE:PATH link target refers to the current file."
    (pcase type
      ("id" (equal path (my/org--file-id)))
      ("file" (and (my/org--file)
                   (equal (file-truename (expand-file-name path))
                          (file-truename (my/org--file)))))))

  (defun my/org--custom-id-heading (custom-id)
    "Return the cleaned heading text for CUSTOM-ID in this buffer, or nil."
    (when-let* ((pos (org-find-property "CUSTOM_ID" custom-id)))
      (org-with-wide-buffer
       (goto-char pos)
       (my/org--heading))))

  (defun my/org-localize-heading-links (string)
    "Rewrite links to headings in this file as local links.
id:/file: links with ::*Heading become [[*Heading]];
with ::#custom-id they become [[#custom-id][Heading]]."
    (replace-regexp-in-string
     org-link-bracket-re
     (lambda (m)
       (save-match-data
         (string-match org-link-bracket-re m)
         (let ((target (org-link-unescape (match-string 1 m))))
           (if (string-match "\\`\\(id\\|file\\):\\(.+?\\)::\\([*#]\\)\\(.+\\)\\'" target)
               (let ((type (match-string 1 target))
                     (path (match-string 2 target))
                     (kind (match-string 3 target))
                     (search (match-string 4 target)))
                 (cond
                  ((not (my/org--same-file-p type path)) m)
                  ((equal kind "*")
                   (org-link-make-string (concat "*" search)))
                  (t
                   (org-link-make-string (concat "#" search)
                                         (my/org--custom-id-heading search)))))
             m))))
     string t t))

  (defun my/org-setup-yank-transform ()
    (add-hook 'yank-transform-functions #'my/org-localize-heading-links nil t))

  (add-hook 'org-mode-hook #'my/org-setup-yank-transform)
  ;; }}}
  )

(use-package calfw-org
  :straight (calfw-org :type git :host github :repo "kiwanami/emacs-calfw")
  :after (org)
  :commands (calfw-org-open-calendar)
  :custom
  ;; Make calendar goto-date use org-calendar
  (calfw-read-date-command 'calfw-org-read-date-command)
  :config
  (defun my/calfw-org-open-agenda-day-no-focus ()
    "Open Org agenda for the selected calfw date without selecting its window."
    (interactive)
    (let ((date (calfw-cursor-to-nearest-date)))
      (when date
        (save-selected-window
          (org-agenda-list
           nil
           (calendar-absolute-from-gregorian date)
           'day)))))

  (evil-define-key 'normal calfw-org-schedule-map
    (kbd "o") #'my/calfw-org-open-agenda-day-no-focus
    (kbd "gr") #'calfw-refresh-calendar-buffer

    (kbd "l") #'calfw-navi-next-day-command
    (kbd "h") #'calfw-navi-previous-day-command
    (kbd "k") #'calfw-navi-previous-week-command
    (kbd "j") #'calfw-navi-next-week-command
    (kbd "^") #'calfw-navi-goto-week-begin-command
    (kbd "$") #'calfw-navi-goto-week-end-command

    (kbd "gd") #'calfw-navi-goto-date-command

    (kbd "[[") #'calfw-navi-prev-view
    (kbd "]]") #'calfw-navi-next-view
    (kbd ".") #'calfw-navi-goto-today-command
    (kbd "TAB") #'calfw-navi-next-item-command
    (kbd "C-i") #'calfw-navi-next-item-command
    (kbd "<backtab>") #'calfw-navi-prev-item-command
    (kbd "S-TAB") #'calfw-navi-prev-item-command

    (kbd "D") #'calfw-change-view-day
    (kbd "W") #'calfw-change-view-week
    (kbd "T") #'calfw-change-view-two-weeks
    (kbd "M") #'calfw-change-view-month

    (kbd "q") #'bury-buffer)
  )

(defun truncate-string-with-ellipsis (string length)
  "Truncate STRING to a maximum of LENGTH characters, appending '…' if truncated."
  (if (> (length string) length)
      (concat (substring string 0 (max 0 (- length 3))) "…")
    string))

(use-package citar
  :no-require
  :after all-the-icons
  :custom
  (citar-notes-paths (list my/papers-notes-dir))
  (org-cite-insert-processor 'citar)
  (org-cite-follow-processor 'citar)
  (org-cite-activate-processor 'citar)
  (org-cite-export-processors '((t bibtex))) ;; Export citations as \cite{citation key}
  (citar-bibliography org-cite-global-bibliography)
  (citar-bibliography (list (concat (getenv "XDG_CONFIG_HOME") "/Zotero/better-bibtex/my_library.bib")))
  ;; Open files using external program
  (citar-file-open-functions (list (cons t 'citar-file-open-external)))
  :hook
  ((org-mode . (lambda ()
                 (cursor-sensor-mode 1)
                 (org-cite-csl-activate-render-all)
                 (citar-capf-setup)
                 ))
   ;; Breaks org mode
   ;; (LaTeX-mode . citar-capf-setup)
   )
  :config
  (require 'subr-x)
  (require 'my-open-elsewhere-citar)

  ;; Adjust note template
  (with-eval-after-load 'citar
    (setf (alist-get 'note citar-templates)
          "${title} (${author editor:%etal}, ${year issued date})"))

  (defun my/citar-sanitize-key (key)
    "Turn citekey KEY into a safe file basename."
    (replace-regexp-in-string "[/\\\\:]" "_" key))

  ;; 1. Where new notes go
  (defun my/citar-get-note-filename (key)
    (citar--check-configuration 'citar-notes-paths 'citar-file-note-extensions)
    (let* ((safe (my/citar-sanitize-key key))
           (files (citar-file--directory-files
                   citar-notes-paths (list safe) citar-file-note-extensions
                   citar-file-additional-files-separator)))
      (or (car (gethash safe files))
          (when-let* ((dir (car citar-notes-paths))
                      (ext (car citar-file-note-extensions)))
            (expand-file-name (concat safe "." ext) dir)))))

  ;; 2. Which entries already have notes
  (defun my/citar-get-notes (&optional keys)
    (citar--check-configuration 'citar-notes-paths 'citar-file-note-extensions)
    (let ((safe->key (make-hash-table :test #'equal))
          (result (make-hash-table :test #'equal)))
      (dolist (k (or keys (hash-table-keys (citar-get-entries))))
        (puthash (my/citar-sanitize-key k) k safe->key))
      (maphash (lambda (safe files)
                 (puthash (gethash safe safe->key safe) files result))
               (citar-file--directory-files
                citar-notes-paths
                (and keys (hash-table-keys safe->key))
                citar-file-note-extensions
                citar-file-additional-files-separator))
      result))

  ;; 3. Note template: fill the buffer citar already opened
  (defun my/citar-format-note (key entry)
    "Insert the note template for KEY and ENTRY into the current buffer."
    (ignore key)
    (let* ((template (citar--get-template 'note))
           (note-meta (when template (citar-format--entry template entry))))
      (insert "#+title: " (or note-meta "") "\n\n")
      (when (fboundp 'evil-insert) (evil-insert 1))))

  (with-eval-after-load 'citar-file
    (advice-add 'citar-file--get-note-filename :override #'my/citar-get-note-filename)
    (advice-add 'citar-file--get-notes :override #'my/citar-get-notes))

  (setq citar-note-format-function #'my/citar-format-note)

  ;; Activation processor for Org to show links as a CSL style
  (with-eval-after-load 'oc-csl-activate
    (defun my/org-cite-csl-activate--sensor-fun (_event prev motion)
      "Keep rendered citations visible on hover."
      (when (eq motion 'left)
        (let* ((pos prev)
               (citation (org-cite-csl-activate--get-citation pos)))
          (pcase-let ((`(,beg . ,end)
                       (org-cite-csl-activate--get-boundaries pos)))
            (when (and beg end citation)
              (org-cite-csl-activate--fontify-rendered citation beg end))))))

    (advice-add 'org-cite-csl-activate--sensor-fun :override
                #'my/org-cite-csl-activate--sensor-fun))
  (require 'oc-csl-activate)
  (setq org-cite-activate-processor 'csl-activate)
  (setq org-cite-csl-activate-use-citar-cache t)
  (setq org-cite-csl--fallback-style-file "~/.config/Zotero/styles/chicago-manual-of-style-17th-edition-edited-title.csl")

  ;; Citar icons
  (defvar citar-indicator-files-icons
    (citar-indicator-create
     :symbol (all-the-icons-faicon
              "file-pdf-o"
              :face 'all-the-icons-green
              :v-adjust -0.05)
     :function #'citar-has-files
     :padding " " ; need this because the default padding is too low for these icons
     :tag "has:files"))

  (defvar citar-indicator-links-icons
    (citar-indicator-create
     :symbol (all-the-icons-faicon
              "link"
              :face 'all-the-icons-orange
              :height 0.8
              :v-adjust 0)
     :function #'citar-has-links
     :padding " "
     :tag "has:links"))

  (defvar citar-indicator-notes-icons
    (citar-indicator-create
     :symbol (all-the-icons-faicon
              "sticky-note-o"
              :face 'all-the-icons-blue
              :height 0.95
              :v-adjust -0.01)
     :function #'citar-has-notes
     :padding " "
     :tag "has:notes"))

  (defvar citar-indicator-cited-icons
    (citar-indicator-create
     :symbol (all-the-icons-faicon
              "circle-o"
              :v-adjust -0.01
              :height 0.9
              :face 'all-the-icons-green)
     :function #'citar-is-cited
     :padding " "
     :tag "is:cited"))

  (setq citar-indicators
        (list citar-indicator-files-icons
              citar-indicator-links-icons
              citar-indicator-notes-icons
              citar-indicator-cited-icons))

  (defun my-citar--parse-time-seconds (s)
    "Return sortable seconds for timestamp string S, or 0 if missing/unparsable."
    (or (and (stringp s)
             (not (string-empty-p s))
             (ignore-errors (float-time (date-to-time s))))
        0))

  (defun my-citar--make-sorter (candidates)
    "Return a sort function ordering CANDIDATES (display -> citekey hash) newest first."
    (let ((cache (make-hash-table :test #'equal)))
      (lambda (strings)
        (cl-flet ((ts (s)
                    (with-memoization (gethash s cache)
                      (let ((key (gethash s candidates)))
                        (if key
                            (my-citar--parse-time-seconds
                             (citar-get-value "timestamp" key))
                          0)))))
          ;; Stable sort: entries with equal/missing timestamps keep citar's order.
          (sort strings (lambda (a b) (> (ts a) (ts b))))))))

  (defun my-citar--add-sort-metadata (args)
    "Inject sort functions into `citar--completion-table' metadata."
    (pcase-let* ((`(,cands ,filter . ,meta) args)
                 (sorter (my-citar--make-sorter cands)))
      `(,cands ,filter
               (display-sort-function . ,sorter)
               (cycle-sort-function . ,sorter)
               ,@meta)))

  (with-eval-after-load 'citar
    (advice-add 'citar--completion-table :filter-args #'my-citar--add-sort-metadata))
  (defvar my/citar-transclude-props
    ":level 2 :exclude-elements \"keyword property-drawer\""
    "Extra properties appended to every #+transclude: line.")

  (defun my/citar--note-link (note)
    "Turn a citar NOTE (file path or org-roam id) into an org link."
    (if (file-exists-p note)
        (format "[[file:%s]]" (abbreviate-file-name note))
      ;; citar-org-roam and similar note sources return node ids
      (format "[[id:%s]]" note)))

  (defun my/citar--transclude-block (key notes)
    (let ((title (or (citar-get-value "title" key) key)))
      (concat
       (format "* %s [cite:@%s]\n" title key)
       (mapconcat (lambda (n)
                    (format "#+transclude: %s %s\n"
                            (my/citar--note-link n) my/citar-transclude-props))
                  notes "")
       "\n")))

  (defun my/citar-transclude-notes (keys)
    "Insert #+transclude: blocks for the notes of all KEYS at point."
    (interactive (list (citar-select-refs :filter (citar-has-notes))))
    (let* ((keys (if (stringp keys) (list keys) keys))
           (table (citar-get-notes keys))
           ;; when called via embark from the minibuffer, insert in the
           ;; buffer we came from
           (buf (if (minibufferp)
                    (window-buffer (minibuffer-selected-window))
                  (current-buffer)))
           missing)
      (with-current-buffer buf
        (dolist (key keys)
          (if-let* ((notes (gethash key table)))
              (insert (my/citar--transclude-block key notes))
            (push key missing)))
        (when (derived-mode-p 'org-mode)
          (org-transclusion-add-all)))
      (when missing
        (message "No notes for: %s" (string-join (nreverse missing) ", ")))))

  ;; Embark: act on several selected references at once
  (with-eval-after-load 'embark
    (add-to-list 'embark-multitarget-actions #'my/citar-transclude-notes)
    (with-eval-after-load 'citar-embark
      (keymap-set citar-embark-map "T" #'my/citar-transclude-notes)))


  )

(use-package citar-embark
  :after (citar embark)
  :no-require
  :custom
  ;; Bind <enter> to opening file
  (citar-at-point-function 'citar-dwim)
  (citar-default-action 'citar-open-files) ;; Used by citar-dwim

  (citar-library-file-extensions (list "pdf")) ;; Only show PDF files
  (citar-file-additional-files-separator "-")
  :config
  (citar-embark-mode)

  (defun my/focus-zotero-entry (cite-key)
    (citar-open-entry-in-zotero cite-key)
    (start-process-shell-command "" nil (concat "i3-msg '[title=\"Zotero$\"] focus'"))
    )

  (defvar-keymap embark-citar-actions
    :doc "Keymap for actions for tab-bar tabs (when mentioned by name)."
    :parent citar-embark-map
    "z" #'my/focus-zotero-entry)

  (add-to-list 'embark-keymap-alist '(citar-citation . embark-citar-actions))
  )

;; Show emphasis markers when hovering over text
(use-package org-appear
  :after (org evil)
  :custom
  ;; toggle links
  (org-appear-autolinks t)
  ;; Show markers in insert mode
  (org-appear-trigger 'manual)
  :hook ((org-mode . org-appear-mode)
         (evil-org-mode . (lambda ()
                            ;; Show marks in insert mode
                            (add-hook 'evil-insert-state-entry-hook #'org-appear-manual-start nil t)
                            (add-hook 'evil-insert-state-exit-hook #'org-appear-manual-stop nil t))))
  )

(use-package evil-org
  :after org
  :custom
  ;; Ignore leading stars or tags on headings for appending end of line of going to start of line
  (org-special-ctrl-a/e t)
  ;; Don't insert a new item when pressing o/O in org-mode
  (evil-org-special-o/O '(table-row))
  ;; Enabled, because evil has a bug with repeat command and shifting
  (evil-org-retain-visual-state-on-shift t)
  (evil-org-use-additional-insert t)
  :init
  (setf (alist-get 'file org-link-frame-setup) #'find-file) ;; Make <return> open in current window
  (defun my/org-shift-return ()
    "Use embark-act for citar links, otherwise open the link in another window."
    (interactive)
    (let* ((ctx (org-element-context))
           (type (org-element-type ctx)))
      (if (memq type '(citation citation-reference))
          (embark-act)
        (let ((inhibit-message t)
              (org-link-frame-setup
               (cons '(file . find-file-other-window)
                     (assq-delete-all 'file (copy-alist org-link-frame-setup)))))
          ;; Open link without losing focus of window
          (update_i3_focus_window_config)
          (org-open-at-point-global)))))

  (defun my/org-new-item-below (&optional checkbox)
    "Insert a new list item after the whole current item (and its children).
With CHECKBOX non-nil, add an empty checkbox. Outside a list, insert a heading."
    (interactive "P")
    (let ((item (org-in-item-p)))       ; works on any line of the item
      (if item
          (let* ((struct (save-excursion (goto-char item) (org-list-struct)))
                 (end    (org-list-get-item-end item struct))
                 (ind    (org-list-get-ind item struct))
                 (bullet (org-list-get-bullet item struct)))
            (goto-char end)
            (skip-chars-backward " \t\n")   ; end of item's text, past sub-items
            (insert "\n" (make-string ind ?\s) bullet (if checkbox "[ ] " ""))
            (org-list-repair)               ; renumber ordered lists
            (end-of-line))
        (if checkbox
            (progn (end-of-line)
                   (let ((current-prefix-arg '(16)))
                     (call-interactively #'org-insert-todo-heading)))
          (org-insert-heading-after-current)))
      (evil-insert 0)))


  :hook ((org-mode . evil-org-mode)
         (evil-org-mode . (lambda ()
                            (evil-org-set-key-theme '(textobjects insert navigation todo calendar additional))
                            ;; Insert heading bindings
                            (evil-define-key '(normal insert) 'evil-org-mode
                              (kbd "M-L") 'org-shiftmetaright
                              (kbd "M-H") 'org-shiftmetaleft
                              (kbd "M-K") 'org-shiftmetaup
                              (kbd "M-J") 'org-shiftmetadown
                              (kbd "C-S-l") 'org-shiftright
                              (kbd "C-S-h") 'org-shiftleft
                              (kbd "C-S-k") 'org-shiftup
                              (kbd "C-S-j") 'org-shiftdown

                              ;; Move to beginning of line before insert heading, otherwise org-insert-heading will insert below
                              ;; Insert a bullet in case point is on a bullet point
                              (kbd "<C-return>") #'(lambda () (interactive)
                                                     (cond ((org-at-item-p)
                                                            (let ((evil-org-special-o/O '(table-row item))) (evil-org-open-above 1)) t)
                                                           ((progn (beginning-of-line) (org-insert-heading) (evil-insert 0)))))
                              (kbd "<C-S-return>") #'(lambda () (interactive) (beginning-of-line) (org-insert-todo-heading 0) (evil-insert 0))
                              (kbd "<M-return>")   #'my/org-new-item-below
                              (kbd "<M-S-return>") (lambda () (interactive) (my/org-new-item-below t))
                              )
                            ;; readline keybinding
                            (evil-define-key 'insert 'evil-org-mode
                              (kbd "C-d") 'delete-char
                              )
                            (evil-define-key 'normal 'evil-org-mode
                              (kbd "zi")  #'org-toggle-inline-images
                              ;; <bactab> is <S-TAB>
                              (kbd "<backtab>") 'org-fold-hide-subtree
                              (kbd "<C-tab>") 'org-shifttab
                              (kbd "zl")  #'org-latex-preview
                              ;; Open files at cursor
                              (kbd "gx") #'(lambda () (interactive) (let ((inhibit-message t)) (org-open-at-point)))
                              (kbd "<return>") #'(lambda () (interactive) (let ((inhibit-message t)) (org-open-at-point)))
                              (kbd "<S-return>") #'my/org-shift-return))))
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys)

  ;; Don't display a buffer when finishing async-shell-command
  (setq display-buffer-alist '(("\\*Async Shell Command\\*" . (display-buffer-no-window))))
  (defun update_i3_focus_window_config ()
    "Changes i3 focus_window_configuration"
    (setq path_to_script (concat (getenv "XDG_CONFIG_HOME") "/i3/set_i3_focus_on_window_activation_configuration"))
    (start-process-shell-command "Update i3 focus window config" nil (concat "setsid nohup "  path_to_script " none 2")))
  (setq org-agenda-files (concat my/notes-dir "/agenda_files"))
  )

(use-package org-superstar
  :after org
  :hook (org-mode . org-superstar-mode)
  :custom
  (org-superstar-prettify-item-bullets nil)   ; we handle items ourselves
  (org-plain-list-ordered-item-terminator ?.)
  (org-superstar-headline-bullets-list '("●" "○" "●" "○" "●" "○" "●"))
  :config
  (set-fontset-font t ?◦ "DejaVu Sans Mono")

  (defun my/org-toggle-list-type-at-bullet ()
    "On a list bullet, switch the list between `-' and `1.'.
Return non-nil if handled, so org-shift commands stop there."
    (when (org-at-item-bullet-p)
      (org-cycle-list-bullet
       (if (string-match-p "[0-9]" (org-list-get-bullet
                                    (org-in-item-p)
                                    (org-list-struct)))
           "-" "1."))
      t))
  (add-hook 'org-shiftright-hook #'my/org-toggle-list-type-at-bullet)
  (add-hook 'org-shiftleft-hook  #'my/org-toggle-list-type-at-bullet)
  )
(defvar my/org-item-glyphs [?• ?◦]
  "Glyphs for plain-list bullets, cycled by nesting depth.")

(defvar my/org--item-depth 0)

(defun my/org-item-depth ()
  "Nesting depth (0 = top level) of the list item on the current line."
  (let* ((struct  (org-list-struct))
         (parents (org-list-parents-alist struct))
         (item    (line-beginning-position))
         (depth   0))
    (while (setq item (org-list-get-parent item struct parents))
      (setq depth (1+ depth)))
    depth))

(defun my/org-item-bullet-matcher (limit)
  "Font-lock matcher for real `-'/`+' list bullets; records their depth."
  (catch 'found
    (while (re-search-forward "^[ \t]*\\([-+]\\)[ \t]" limit t)
      (let ((md (match-data)))
        (save-excursion
          (beginning-of-line)
          (when (org-at-item-p)
            (setq my/org--item-depth (my/org-item-depth))
            (set-match-data md)
            (throw 'found t)))))
    nil))

(defun my/org-depth-bullets-setup ()
  (setq-local font-lock-extra-managed-props
              (cons 'composition font-lock-extra-managed-props))
  (font-lock-add-keywords
   nil
   '((my/org-item-bullet-matcher
      (1 (progn
           (compose-region (match-beginning 1) (match-end 1)
                           (aref my/org-item-glyphs
                                 (mod my/org--item-depth
                                      (length my/org-item-glyphs))))
           nil))))
   'append)
  (font-lock-flush))

(add-hook 'org-mode-hook #'my/org-depth-bullets-setup)

;; Exists only for org-roam-ui
(use-package org-roam
  :ensure t
  :after org
  :custom
  (org-roam-directory my/notes-dir)
  :config
  (org-roam-db-autosync-mode))       ; keeps the index current on save

(use-package websocket
  :after org-roam)
(use-package simple-httpd
  :after org-roam)

;; Allows org-roam-ui to show titles
(use-package org-roam-bibtex
  :after org-roam
  :config
  (setq bibtex-completion-bibliography
        (list (concat (getenv "XDG_CONFIG_HOME") "/Zotero/better-bibtex/my_library.bib")))
  )


(use-package org-roam-ui
  :after org-roam
  :custom
  (org-roam-ui-sync-theme t)
  (org-roam-ui-follow t)
  (org-roam-ui-update-on-save t)
  (org-roam-ui-open-on-start t)
  (org-roam-ui-ref-title-template "%^{title} (%^{author-abbrev}, %^{year})")
  )

;; ORG NOTIFICATION
(use-package appt
  :straight nil
  :after org
  :ensure nil
  :config
  (appt-activate 1)

  (setq appt-time-msg-list nil                           ;; clear existing appt list
        appt-message-warning-time '10                    ;; send first warning before appointment
        appt-display-interval '5                         ;; warn every every X minutes from t - appt-message-warning-time
        appt-display-mode-line nil                       ;; don't show in the modeline
        appt-display-format 'window)                     ;; pass warnings to the designated window function
  (setq appt-disp-window-function (function toast-appt-display))

  ;; Set up the call to the notifier
  (defun toast-appt-send-notification (title msg)
    (start-process-shell-command "" nil (concat "[[ $(dunstify '" title "' '" msg "' --appname emacs_org --action='action,label') == 'action' ]] && source $HOME/.bashrc.d/functions.bash && goto_window '^emacs_org$'  && emacsclient -e '(my/org-goto-next-scheduled)'")))

  ;; Designate the window function for my/appt-send-notification
  (defun toast-appt-display (min-to-app new-time msg)
    (toast-appt-send-notification
     (format "%s minutes" min-to-app)    ;; passed to -t in toast call
     (format "%s" msg))                                 ;; passed to -m in toast call
    (message nil))

  (defun org-agenda-to-appt-clear-message ()
    (interactive) (let ((inhibit-message t)) (setq appt-time-msg-list nil) (org-agenda-to-appt)))

  ;; Generate the appt list from org agenda files on emacs launch and every 15 minutes
  (run-at-time nil 900 'org-agenda-to-appt-clear-message))
;; }}}
;; Navigation {{{
(use-package vertico
  :init (vertico-mode)
  :custom
  (vertico-resize nil)
  (vertico-count 14)
  (vertico-cycle t)
  (completion-in-region-function
   (lambda (&rest args)
     (apply (if vertico-mode
                #'consult-completion-in-region
              #'completion--in-region)
            args)))
  :bind (:map vertico-map
              ("M-C-j" . vertico-quick-jump))
  :config
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save))

(use-package counsel)
(use-package consult
  :config
  (global-set-key [remap repeat-complex-command] #'consult-complex-command)
  )
(use-package embark-consult)

(use-package embark
  :bind (("C-." . embark-act)
         ("C-SPC". embark-select))
  :config

  (evil-define-key 'normal 'global (kbd "C-.") 'embark-act)

  ;; Use helpful package
  (defvar-keymap embark-command-actions
    :doc "Actions for helpful command"
    :parent embark-general-map
    "h" #'helpful-command)
  (add-to-list 'embark-keymap-alist '(command . embark-command-actions))
  )

;; Improves Vertico's completion
(use-package orderless
  :custom
  (completion-styles '(orderless substring basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles . (partial-completion)))))
  )

;; Enable richer annotations using the Marginalia package
(use-package marginalia
  :after vertico
  :init (marginalia-mode)
  :config
  (add-to-list 'marginalia-annotators '(marginalia-annotators-heavy marginalia-annotators-light nil)))
;; }}}
;; consult-org order by priority {{{
(defun my/consult-org--priority (cand)
  "Return the priority character of CAND (e.g. ?A), or nil if unset."
  (cddr (get-text-property 0 'consult-org--heading cand)))

(defun my/consult-org--priority-title (prio)
  "Group title for priority char PRIO, or \"No priority\" if nil."
  (if prio (format "Priority %c" prio) "No priority"))

(defun my/consult-org-agenda-by-priority (&optional match)
  "Like `consult-org-agenda' but ordered and grouped by priority."
  (interactive)
  (require 'consult-org)
  (unless org-agenda-files
    (user-error "No agenda files"))
  (let* ((cands (consult--slow-operation "Collecting headings..."
                  (my/consult-org--headings match 'agenda)))
         (sorted (sort cands
                       (lambda (a b)
                         (let ((pa (or (my/consult-org--priority a) (1+ ?Z)))
                               (pb (or (my/consult-org--priority b) (1+ ?Z))))
                           (< pa pb))))))
    (consult--read
     sorted
     :prompt "Go to heading: "
     :category 'org-heading
     :sort nil
     :require-match t
     :history '(:input consult-org--history)
     :narrow (consult-org--narrow)
     :state (consult--jump-state)
     :group (lambda (cand transform)
              (let ((day (get-text-property 0 'my/day-title cand)))
                (if transform
                    (substring cand (1+ (length day)))
                  (my/consult-org--priority-title (my/consult-org--priority cand)))))
     :lookup #'consult--lookup-candidate)))
;; }}}
;; Vim leader / which-key {{{
;; Remap universal argument
(global-set-key (kbd "M-u") 'universal-argument)
(define-key universal-argument-map (kbd "M-u") 'universal-argument-more)

(use-package which-key
  :init
  :custom
  (which-key-idle-delay 1)
  (which-key-max-display-columns 3)
  :config (which-key-mode))

(use-package general
  :after (evil evil-collection hydra)
  :config
  (general-evil-setup t)

  (general-define-key
   :states 'normal
   "\C-u" 'evil-scroll-up
   "g:" 'goto-last-change
   )

  (general-override-mode)

  (general-def 'normal 'override
    "C-h" 'evil-window-left
    "C-j" 'evil-window-down
    "C-k" 'evil-window-up
    "C-l" 'evil-window-right
    )

  (setq my/leader-key "SPC")
  (setq my/leader-key-insert (concat "M-" my/leader-key))
  (setq my/local-leader-key ",")
  (setq my/local-leader-key-insert (concat "M-" my/local-leader-key))

  (general-define-key
   :states '(normal visual motion)
   :keymaps 'override
   my/leader-key 'main-hydra/body)

  (general-define-key
   :states 'insert
   :keymaps 'global
   my/leader-key-insert 'main-hydra/body)

  (add-hook 'org-mode-hook
            #'(lambda ()
                (general-define-key
                 :states '(normal visual motion)
                 :keymaps 'local
                 my/local-leader-key 'org-hydra/body)
                (general-define-key
                 :states 'insert
                 :keymaps 'local
                 my/local-leader-key-insert 'org-hydra/body))
            )

  (add-hook 'org-agenda-mode-hook
            #'(lambda ()
                (general-define-key
                 :states '(normal visual motion)
                 :keymaps 'local
                 my/local-leader-key 'agenda-hydra/body))
            )
  )


(defun my/active-minor-modes ()
  "Return a list of active minor-mode symbols."
  (cl-loop for mode in minor-mode-list
           if (and (boundp mode) (symbol-value mode))
           collect mode))

(defun my/describe-active-minor-mode (mode)
  "Get information on an active minor mode. Use `describe-minor-mode' for a
selection of all minor-modes, active or not."
  (interactive
   (list (completing-read "Describe active mode: " (my/active-minor-modes))))
  (let ((symbol
         (cond ((stringp mode) (intern mode))
               ((symbolp mode) mode)
               ((error "Expected a symbol/string, got a %s" (type-of mode))))))
    (if (fboundp symbol)
        (helpful-function symbol)
      (helpful-variable symbol))))

;; Keep links stored after insertion
(setq org-link-keep-stored-after-insertion t)

;; Get property value for a buffer
;; https://emacs.stackexchange.com/questions/21713/how-to-get-property-values-from-org-file-headers
(defun org-global-prop-value (key buffer)
  "Get global org property KEY of current buffer."
  (org-element-property :value (car (org-global-props key buffer))))

(defun org-global-props (&optional property buffer)
  "Get the plists of global org properties of current buffer."
  (unless property (setq property "PROPERTY"))
  (with-current-buffer (or buffer (current-buffer))
    (org-element-map (org-element-parse-buffer) 'keyword (lambda (el) (when (string-match property (org-element-property :key el)) el)))))

(defun get-file-paths-for-open-buffers ()
  "Return a list of file paths for all open file buffers."
  (interactive)
  (let ((file-paths '()))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (buffer-file-name) (file-readable-p (buffer-file-name)))
          (push (buffer-file-name) file-paths))))
    file-paths))

(defun my/org-columns-buffer ()
  (interactive)
  (let ((current-prefix-arg 4)) (call-interactively 'org-columns))
  )

;; my/consult-org-agenda-by-schedule
;; Group and sort consult agenda using day
(defun my/consult-org--headings (match scope)
  "Collect Org heading candidates for MATCH/SCOPE.
Each candidate is prefixed with its day title (for grouping/search)
and file name (padded to a common width for alignment)."
  (let (buffer entries)
    (org-map-entries
     (lambda ()
       (unless (eq buffer (buffer-name))
         (setq buffer (buffer-name)
               org-outline-path-cache nil))
       (pcase-let ((`(_ ,level ,todo ,prio ,_hl ,tags) (org-heading-components)))
         (let* ((heading (org-format-outline-path
                          (org-get-outline-path 'with-self 'use-cache)
                          (1- (frame-width)) nil (propertize "/" 'face 'org-warning)))
                (sched (org-get-scheduled-time (point)))
                (dead  (org-get-deadline-time (point)))
                (time (cond ((and sched dead) (if (time-less-p sched dead) sched dead))
                            (sched sched)
                            (dead dead))))
           (when tags
             (setq tags (concat " " tags))
             (put-text-property 1 (length tags) 'face 'org-tag tags))
           (push (list :buffer buffer
                       :heading (concat heading tags)
                       :time time
                       :level level
                       :todo todo
                       :prio prio
                       :marker (point-marker)
                       :pos (point))
                 entries))))
     match scope)
    (setq entries (nreverse entries))
    (let* ((width (apply #'max 0 (mapcar (lambda (e) (length (plist-get e :buffer))) entries)))
           (fmt (format "%%-%ds " width)))
      (mapcar
       (lambda (e)
         (let* ((day (my/consult-org--day-title (plist-get e :time)))
                (body (concat (format fmt (plist-get e :buffer)) (plist-get e :heading)))
                (cand (concat day " " body (consult--tofu-encode (plist-get e :pos)))))
           (add-text-properties
            0 1
            `(consult--candidate ,(plist-get e :marker)
                                 org-marker ,(plist-get e :marker)
                                 consult-org--heading (,(plist-get e :level) ,(plist-get e :todo) . ,(plist-get e :prio))
                                 my/entry-time ,(plist-get e :time)
                                 my/day-title ,day)
            cand)
           cand))
       entries))))

(defun my/consult-org--day-title (time)
  "Group title (day) for TIME, a time value or nil."
  (if (not time)
      "No date"
    (let* ((today (time-to-days (current-time)))
           (diff (- (time-to-days time) today)))
      (cond
       ((< diff 0) (format "Overdue (%s)" (format-time-string "%a %d %b" time)))
       ((= diff 0) "Today")
       ((= diff 1) "Tomorrow")
       (t (format-time-string "%A %d %b" time))))))

(defun my/consult-org-agenda-by-schedule (&optional match)
  "Like `consult-org-agenda' but ordered and grouped by SCHEDULED/DEADLINE date,
with the file name kept at the start of each candidate."
  (interactive)
  (require 'consult-org)
  (unless org-agenda-files
    (user-error "No agenda files"))
  (let* ((cands (consult--slow-operation "Collecting headings..."
                  (my/consult-org--headings match 'agenda)))
         (sorted (sort cands
                       (lambda (a b)
                         (let ((ta (get-text-property 0 'my/entry-time a))
                               (tb (get-text-property 0 'my/entry-time b)))
                           (cond ((and ta tb) (time-less-p ta tb))
                                 (ta t)
                                 (t nil)))))))
    (consult--read
     sorted
     :prompt "Go to heading: "
     :category 'consult-org-heading
     :sort nil
     :require-match t
     :history '(:input consult-org--history)
     :narrow (consult-org--narrow)
     :state (consult--jump-state)
     :group (lambda (cand transform)
              (let ((day (get-text-property 0 'my/day-title cand)))
                (if transform
                    (substring cand (1+ (length day)))
                  day)))
     :lookup #'consult--lookup-candidate)))

(defun my/org-toggle-checkbox-item ()
  "Add or remove a checkbox on the item at point (like C-u C-c C-c).
With an active region, apply to every item in the region."
  (interactive)
  (org-toggle-checkbox '(4)))

(defun my/org-toggle-checkbox-list ()
  "Add or remove radio checkboxes on the whole list (like C-u C-c C-x C-r)."
  (interactive)
  (org-toggle-radio-button '(4)))

(use-package hydra)
(defun org-capture-full-screen ()
  (interactive)
  (org-capture nil "d")
  (delete-other-windows)
  )

(defhydra main-hydra (:exit t :idle 1)
  (" '" vertico-repeat "resume last search" :column " general")
  (" H" help-hydra/body "help")
  (" x" my/scratch-buffer-other "scratch")
  (" h" evil-ex-nohighlight "highlight")
  (" o" indirect-open-hydra/body "indirect open")
  (" f" find-hydra/body "find")
  (" e" toggle-plugins/body "toggle plugins")
  (" g" git-hydra/body "git")
  ;; Exit Emacs (1 window) or window (>1 window)
  (" q" (lambda () (interactive) (let ((inhibit-message t)) (save-buffer)
                                      (if (eq (length (window-list)) 1) (save-buffers-kill-emacs) (delete-window))
                                      )) "Save and delete buffer")
  (" Q" evil-quit-all "Exit Emacs")
  (" w" (lambda () (interactive) (let ((inhibit-message t)) (save-buffer))) "Save buffer")
  ("ss" (lambda () (interactive) (load-file (concat user-emacs-directory "/init.el"))) "source rc")
  )

(defhydra toggle-plugins (:exit t :idle 1)
  (" u" undo-tree-visualize "undo tree")
  (" s" (lambda () (interactive) (split-window-below) (find-file (concat user-emacs-directory "/init.el"))) "edit rc")
  )

(defun clone-indirect-buffer-new-frame ()
  "Open an indirect clone of the current buffer in a new frame that displays only that buffer."
  (interactive)
  (let* ((orig (current-buffer))
         (newname (generate-new-buffer-name (format "%s<indirect>" (buffer-name orig))))
         ;; create the indirect buffer (returns the buffer object) without switching
         (ind (make-indirect-buffer orig newname t))
         (frame (make-frame)))
    ;; display the indirect buffer in the newly created frame and keep it as the sole window
    (with-selected-frame frame
      (switch-to-buffer ind)
      (delete-other-windows)
      (select-frame-set-input-focus frame))))

(defhydra indirect-open-hydra (:exit t :idle 1)
  (" b" (clone-indirect-buffer nil t) "open in new buffer")
  (" f" (clone-indirect-buffer-new-frame) "open in new frame")
  )

(defun org-tree-to-indirect-buffer-new-frame (&optional arg)
  "Open subtree in a new frame as an indirect buffer (always a new frame)."
  (interactive "P")
  (let ((org-indirect-buffer-display 'new-frame))
    (org-tree-to-indirect-buffer arg)))

(defhydra find-hydra (:exit t :idle 1)
  (" b" consult-buffer "Buffer")
  (" f" consult-find "File")
  (" t" consult-line "Text in buffer")
  (" T" consult-ripgrep "Text in directory")
  )

;; Git diff, git blame, reset buffer can be added using magit
(defhydra git-hydra (:exit t :hint nil :idle 1)
  (" r" git-gutter:revert-hunk "revert hunk" :column " hunk")
  (" s" git-gutter:stage-hunk "stage hunk")
  (" p" git-gutter:popup-hunk "preview hunk")
  (" k" git-gutter:previous-hunk "previous hunk")
  (" j" git-gutter:next-hunk  "next hunk")
  (" S" magit-stage-buffer-file "stage buffer" :column " buffer")
  (" R" vc-revert "revert file" :column " hunk")
  (" U" magit-unstage-buffer-file "unstage buffer")
  (" g" magit-status "status" :column " magit")
  (" c" magit-commit "commit")
  (" C" magit-show-commit "show commit")
  (" L" magit-log-buffer-file "log")
  (" o" browse-at-remote "browse at remote")

  ;; C-j C-k previous/forward historic version
  (" t" git-timemachine-toggle "toggle" :column " timemachine")
  )

(defhydra help-hydra (:exit t :idle 1)
  (" a" consult-info "info pages" :column " help")
  (" A" apropos "apropos")
  (" k" helpful-key "key")

  (" b" embark-bindings "binding")
  (" f" helpful-callable "function")
  (" c" helpful-command "command")
  (" ." helpful-at-point "at point")
  (" l" find-library "library file")
  (" L" apropos-library "library commands" :column "")
  (" m" describe-mode "all modes")
  (" M" my/describe-active-minor-mode "one mode")
  (" d" apropos-documentation "doc")
  (" v" helpful-variable "var")
  (" V" my/help-custom-variable "my/custom-var")
  (" o" apropos-user-option "option")
  (" e" apropos-value "value")
  )

;; Org
(defhydra org-hydra (:hint nil :exit t :idle 1 )
  (" *" org-ctrl-c-star "make header" :column " org")
  (" -" org-ctrl-c-minus "make item")
  (" [" my/org-toggle-checkbox-item "checkbox: item")
  (" (" my/org-toggle-checkbox-list "checkbox: whole list")
  (" B" citar-open       "BibTex")
  (" c" org-clock-hydra/body "clock")
  (" C" calfw-org-open-calendar "calendar block view")
  (" x" (lambda () (interactive) (org-capture nil "d")) "capture")
  (" u" org-utility-hydra/body "org utility")
  (" s" my/org-sort "org sort")
  (" t" org-transclusion-hydra/body "transclusion")
  (" f" org-find-hydra/body "find")
  (" m" org-maintenance-hydra/body       "maintenance")
  (" o" org-indirect-open-hydra/body "indirect open")
  (" R" org-refile-hydra/body "refile")
  (" l" org-links-hydra/body "links")
  (" a" org-agenda "agenda")
  (" A" (lambda() (interactive) (org-agenda nil "a")) "default agenda")
  (" p" org-set-property "set property")
  (" P" hydra-present/body "Presentation")
  (" g" org-goto-hydra/body "goto hydra")
  (" b" org-cite/body "citations")
  )

(defhydra org-clock-hydra (:exit t :hint nil :idle 1)
  (" i" org-clock-in "in" :column "clock")
  (" o" org-clock-out "out")
  (" d" my/org-clock-out-done "done")
  (" t" my/org-toggle-last-clock "toggle")
  (" c" org-clock-cancel "cancel")
  (" g" org-clock-goto "goto" :column "")
  (" e" org-set-effort "effort")
  (" m" org-clock-modify-effort-estimate "modify current effort")
  (" r" org-clock-report "report")
  (" d" org-clock-display "display subtree times")
  (" v" my/org-columns-buffer  "column view")
  )

(defun my/present--narrow ()
  "Narrow to the current heading's own text, excluding sub-headings."
  (org-back-to-heading t)
  (let ((beg (point))
        (end (save-excursion (outline-next-heading) (point))))
    (narrow-to-region beg end)
    (org-fold-show-entry)))

(defun my/present-next ()
  (interactive)
  (widen)
  (org-back-to-heading t)
  (let ((pos (point)))
    (outline-next-heading)
    (when (eobp) (goto-char pos)))   ; stay on last slide
  (my/present--narrow))

(defun my/present-prev ()
  (interactive)
  (widen)
  (org-back-to-heading t)
  (let ((pos (point)))
    (outline-previous-heading)
    (unless (org-at-heading-p) (goto-char pos)))   ; stay on first slide
  (my/present--narrow))

(defhydra hydra-present (:color amaranth
                                :body-pre (progn (setq hydra-is-helpful nil)
                                                 (org-narrow-to-subtree)
                                                 (org-show-subtree)
                                                 (text-scale-set 3))
                                :post (progn (setq hydra-is-helpful t)
                                             (widen)
                                             (text-scale-set 0)))
  ("j" my/present-next)
  ("k" my/present-prev)
  ("+" text-scale-increase)
  ("-" text-scale-decrease)
  ("q" nil :color blue))

(defun get-open-org-files ()
  "Return a list of files from open buffers that are in org-mode with an active element cache."
  (seq-filter
   (lambda (file)
     (with-current-buffer (find-buffer-visiting file)
       (and (derived-mode-p 'org-mode)
            org-element-use-cache)))
   (delq nil (mapcar #'buffer-file-name (buffer-list)))))

(defhydra org-goto-hydra (:exit t :idle 1)
  (" g" consult-org-heading "file" :column "headings in file")
  (" G" (lambda () (interactive) (consult-ripgrep my/notes-dir "#^\\*+ #")) "headings in every org file")
  (" B" (consult-org-heading t (get-open-org-files)) "headings in buffers")
  (" a" consult-org-agenda "headings in agenda")
  (" w" (my/consult-org-agenda-by-schedule "TODO<>\"DONE\"+TODO<>\"CANCELLED\"+DEADLINE<\"<+7d>\"|TODO<>\"DONE\"+TODO<>\"CANCELLED\"+SCHEDULED<\"<+7d>\"") "Tasks deadline/scheduled in one week")
  (" n" (my/consult-org-agenda-by-priority "TODO=\"NEXT\"") "NEXT tasks")
  (" r" org-refile-goto-last-stored "last refiled" :column "files")
  (" c" (find-file (concat my/notes-dir "/capture.org")) "capture.org")
  (" i" (find-file (concat my/notes-dir "/ideas.org")) "ideas.org")
  (" p" (find-file (concat my/notes-dir "/projects.org")) "projects.org")
  (" t" (find-file (concat my/notes-dir "/tasks.org")) "tasks.org")
  )

(defhydra org-transclusion-hydra (:exit t :idle 1)
  (" e" my/org-transclusion-edit-source "Edit" :column "")
  (" a" org-transclusion-add "Add")
  (" A" org-transclusion-add-all "Add all")
  (" r" org-transclusion-remove "Remove")
  (" R" org-transclusion-remove-all "Remove all")
  (" m" org-transclusion-transient-menu "Transient menu")
  (" n" my/citar-transclude-notes "Add paper notes transclusions")
  )

(defun org-tree-to-indirect-buffer-new-frame (&optional arg)
  "Open subtree in a new frame as an indirect buffer (always a new frame)."
  (interactive "P")
  (let ((org-indirect-buffer-display 'new-frame))
    (org-tree-to-indirect-buffer arg)))

(defhydra org-indirect-open-hydra (:exit t :idle 1)
  (" b" (lambda () (interactive) (org-tree-to-indirect-buffer) (other-window 1)) "open in new buffer")
  (" f" (org-tree-to-indirect-buffer-new-frame) "open in new frame")
  )

(defhydra org-find-hydra (:exit t :idle 1)
  (" f" #'my/node-find "find node")
  )

(defhydra org-utility-hydra (:exit t :idle 1)
  (" i" #'my/node-insert                                   "insert node" :column " node")
  (" b" #'my/org-backlinks                                 "node backlinks" :column " links")
  (" B" (lambda () (interactive) (my/org-backlinks t))     "file backlinks")
  (" f" my/org-forward-links                               "node forwardlinks")
  (" F" (lambda () (interactive) (my/org-forward-links t)) "file forwardlinks")
  (" s" #'my/org-backlinks-node                             "node sidecar" :column " sidecar")
  (" S" #'my/org-backlinks-file                             "file sidecar")
  (" g" org-roam-ui-mode                                    "graph" :column " ")
  (" h" org-id-get-create                                   "make a heading a node")
  (" a" #'my/node-add-alias                                 "add alias")
  (" A" #'my/node-remove-alias                              "remove alias")
  )

(defhydra org-maintenance-hydra (:exit t :idle 1)
  (" f" #'org-link-maint-consult                            "Find links with broken links or outdated description")
  (" u" #'org-link-maint-fix                                "Fix links interactively")
  (" U" #'(lambda () (interactive) (org-link-maint-fix t))  "Fix links")
  )

(defhydra org-refile-hydra (:exit t :idle 1)
  (" ." my/org-refile-to-file "to current file" :column " refile to file")
  (" c" my/org-refile-to-running-clock "to clocked")
  (" t" (org-refile nil nil (list nil (concat my/notes-dir "/tasks.org"))) "to tasks.org")
  (" i" (my/org-refile-to-file nil (concat my/notes-dir "/ideas.org")) "to ideas.org")
  (" p" (my/org-refile-to-file nil (concat my/notes-dir "/projects.org")) "to projects.org")
  (" a" my/org-refile-with-preview "to all files")
  (" T" org-ql-refile "Using text" :column "refile using")
  (" v" avy-org-refile-as-child "Using visible headline")
  (" l" my/org-refile-to-last "To last headline")
  (" g" org-refile-goto-last-stored "goto refile" :column "")
  )

(defhydra org-links-hydra (:exit t :idle 1)
  (" y" #'my/org-yank-heading-link              "Yank heading using ID, or CUSTOM_ID (if they exist) then heading" :column " links")
  (" Y" #'my/org-yank-heading-custom-id-link "Yank heading using ID or create CUSTOM_ID yank using it" :column " links")
  (" h" org-id-get-create                       "Create ID for a heading" :column "links")
  (" e" org-insert-link "edit" :column " links") ; Edit link if it exists at point
  (" t" (lambda () (interactive) (call-interactively #'org-link-beautify-mode) (call-interactively #'org-table-widget-mode) (let ((current-prefix-arg 12)) (call-interactively #'org-link-preview))) "toggle")
  )

;; Agenda
(defhydra agenda-hydra (:exit t :idle 1)
  (" c" agenda-clock-hydra/body "clock" :column " org")
  (" g" org-goto-hydra/body "goto hydra")
  (" r" org-utility-hydra/body "org-utility")
  (" R" org-refile-hydra/body "refile")
  (" c" agenda-clock-hydra/body "clock" :column " agenda")
  (" v" agenda-view-hydra/body "view")
  (" l" org-agenda-log-mode "log")
  (" f"	org-agenda-follow-mode "follow")
  )

(defhydra agenda-clock-hydra (:exit t :idle 1)
  (" c" org-agenda-clock-cancel "cancel")
  (" g" org-agenda-clock-goto "goto")
  (" i" org-agenda-clock-in "in")
  (" o" org-agenda-clock-out "out")
  (" v" org-agenda-columns "column view")
  (" r" org-agenda-clockreport-mode "report"))

(defhydra agenda-view-hydra (:exit t :idle 1)
  (" d"	org-agenda-day-view "day")
  (" w"	org-agenda-week-view "week")
  (" m"	org-agenda-month-view "month")
  (" y"	org-agenda-year-view "year"))

(defhydra org-cite (:exit t :hint nil :idle 1)
  (" i" org-cite-insert "insert cite")
  (" b" #'my/org-citar-cited-by-here                          "notes & papers citing paper")
  (" o" (lambda () (interactive) (citar-open-files (file-name-base (buffer-file-name)))) "Open file for the citar note in current buffer")
  (" W" #'my/org-citar-where-cited-here                       "where/locations citing paper")
  (" f" #'my/org-citar-cites-here                             "node forwardlinks")
  (" F" (lambda () (interactive) (my/org-citar-cites-here t)) "file forwardlinks")
  )

;;;; }}}
;;;; {{{ Programming
;; LSP-mode
(use-package lsp-mode
  :init
  ;; (setenv "LSP_USE_PLISTS" "true")
  (setq lsp-keymap-prefix "C-c l")
  :custom
  (lsp-use-plist t)
  (read-process-output-max (* 1024 1024))
  (lsp-auto-guess-root t)
  (lsp-log-io nil)
  ;; (lsp-restart 'auto-restart)
  ;; (lsp-enable-symbol-highlighting nil)
  (lsp-enable-on-type-formatting nil)
  (lsp-signature-auto-activate nil)
  (lsp-prefer-capf t)
  ;; (lsp-signature-render-documentation nil)
  ;; (lsp-eldoc-hook nil)
  ;; (lsp-modeline-code-actions-enable nil)
  ;; (lsp-modeline-diagnostics-enable nil)
  (lsp-headerline-breadcrumb-enable nil)
  ;; (lsp-semantic-tokens-enable nil)
  (lsp-enable-folding nil)
  ;; (lsp-enable-imenu nil)
  (lsp-enable-snippet t)
  ;; (read-process-output-max (* 1024 1024)) ;; 1MB
  ;; (lsp-idle-delay 0.5)
  ;; set prefix for lsp-command-keymap (few alternatives - "C-l", "C-c l")
  :hook ((python-mode . lsp)
         (lsp-mode . lsp-enable-which-key-integration))
  :commands lsp
  :config
  ;; (setq lsp-enable-file-watchers nil)

  (setq lsp-completion-provider :none)
  (defun corfu-lsp-setup ()
    (setq-local completion-styles '(orderless)
                completion-category-defaults nil))
  (add-hook 'lsp-mode-hook #'corfu-lsp-setup)
  )

(use-package lsp-ui :commands lsp-ui-mode)
;; if you are helm user
(use-package helm-lsp :commands helm-lsp-workspace-symbol)

;; Python
(setq major-mode-remap-alist
      '((python-mode . python-ts-mode)))
(use-package lsp-pyright
  :ensure t
  :hook (python-ts-mode . (lambda ()
                            (require 'lsp-pyright)
                            (lsp)))
  :config
  (setq lsp-pyright-diagnostic-mode "workspace")
  )

(setq treesit-language-source-alist
      '((bash "https://github.com/tree-sitter/tree-sitter-bash")
        (cmake "https://github.com/uyha/tree-sitter-cmake")
        (css "https://github.com/tree-sitter/tree-sitter-css")
        (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
        (elisp "https://github.com/Wilfred/tree-sitter-elisp")
        (go "https://github.com/tree-sitter/tree-sitter-go")
        (html "https://github.com/tree-sitter/tree-sitter-html")
        (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (make "https://github.com/alemuller/tree-sitter-make")
        (markdown "https://github.com/ikatyang/tree-sitter-markdown")
        (python "https://github.com/tree-sitter/tree-sitter-python")
        (toml "https://github.com/tree-sitter/tree-sitter-toml")
        (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (yaml "https://github.com/ikatyang/tree-sitter-yaml")))
;;;; }}}
;; elfeed {{{
(use-package elfeed
  :custom
  (elfeed-search-title-max-width 80)
  (elfeed-search-remain-on-entry t)
  :commands elfeed
  :config
  ;; Needed to make (setf (elfeed-meta ...)) work
  ;; https://github.com/skeeto/elfeed/issues/292
  (eval-when-compile (require 'elfeed-db))
  (defun my/elfeed-parse-metadata (entry)
    "Extract Points and Comments from Hacker News entry description."

    (let* ((feed (elfeed-entry-feed entry))
           (feed-url (elfeed-feed-url feed))
           (feed-title (elfeed-feed-title feed))
           (content-ref (elfeed-entry-content entry))
           (content (elfeed-deref content-ref))
           (points nil)
           (comments nil)
           (citations_num nil)
           (influential_citations_num nil)
           (references_num nil)
           )
      (cond ((string= feed-url  "https://hnrss.org/frontpage")
             (setq points (when (string-match "Points: \\([0-9]+\\)" content)
                            (string-to-number (match-string 1 content)))
                   comments (when (string-match "# Comments: \\([0-9]+\\)" content)
                              (string-to-number (match-string 1 content))))
             )
            ((string-match-p "lemmy" feed-url)
             (setq points (when (string-match "\\([0-9]+\\) points" content)
                            (string-to-number (match-string 1 content)))
                   comments (when (string-match "\\([0-9]+\\) comments" content)
                              (string-to-number (match-string 1 content)))))
            ((string-match-p "Semantic Scholar Query" feed-title)
             (setq citations_num (when (string-match "<b># Citations:</b> \\([0-9]+\\)" content)
                                   (string-to-number (match-string 1 content)))
                   influential_citations_num (when (string-match "<b># Influential Citations:</b> \\([0-9]+\\)" content)
                                               (string-to-number (match-string 1 content)))
                   references_num (when (string-match "<b># References:</b> \\([0-9]+\\)" content)
                                    (string-to-number (match-string 1 content)))
                   )
             ))
      (when points
        (setf (elfeed-meta entry :points) points))
      (when comments
        (setf (elfeed-meta entry :comments) comments))
      (when citations_num
        (setf (elfeed-meta entry :citations_num) citations_num))
      (when influential_citations_num
        (setf (elfeed-meta entry :influential_citations_num) influential_citations_num))
      (when references_num
        (setf (elfeed-meta entry :references_num) references_num)))
    )
  (add-hook 'elfeed-new-entry-hook #'my/elfeed-parse-metadata)

  (defun my/elfeed-entry-capture-show ()
    (interactive)
    (let ((entry (elfeed-search-selected :single)))
      (start-process-shell-command "" nil (concat "org_capture '" (elfeed-entry-link entry) "' '" (elfeed-entry-title entry)"'")) (elfeed-search-show-entry entry)))

  (defun my/elfeed-search-untag-unread-all-no-confirm ()
    "Untag `unread' from all entries in the list, like C-u, without confirmation."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (elfeed-search-untag-unread))))

  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "r") 'elfeed-search-clear-filter)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "C")  'my/elfeed-entry-capture-show)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "M-p")  'scroll-other-window-down)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "M-n")  'scroll-other-window)



  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "gj")  'elfeed-goodies/split-show-next)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "gk")  'elfeed-goodies/split-show-prev)

  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "o")  'elfeed-search-browse-url)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "A")  'my/elfeed-search-untag-unread-all-no-confirm)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map (kbd "q")  'save-buffers-kill-terminal)

  (defun elfeed-format-relative-time (timestamp)
    "Format TIMESTAMP as a relative time string."
    (let* ((now (float-time (current-time)))       ;; Current time in seconds
           (elapsed-seconds (- now timestamp))     ;; Elapsed time in seconds
           (days (/ elapsed-seconds 86400))       ;; Days in elapsed time
           (hours (/ elapsed-seconds 3600))       ;; Hours in elapsed time
           (minutes (/ elapsed-seconds 60)))      ;; Minutes in elapsed time
      (cond ((>= days 1) (format "%dd" days (if (= days 1) "")))
            ((>= hours 1) (format "%dh" hours (if (= hours 1) "")))
            ((>= minutes 1) (format "%dm" minutes (if (= minutes 1) "")))
            (t "<1m"))))

  (set-face-attribute 'elfeed-search-date-face nil :foreground "blue1")

  (defface elfeed-search-authors-face
    '((((class color) (background light)) (:foreground "gold4"))
      (((class color) (background dark))  (:foreground "gold4")))
    "Face used in search mode for authors entry titles."
    :group 'elfeed)
  (setq elfeed-search-face-alist '((unread elfeed-search-unread-title-face) (self_host elfeed-test)))
  (defun concatenate-authors (authors-list)
    "Given AUTHORS-LIST, list of plists; return string of all authors
concatenated."
    (mapconcat
     (lambda (author) (plist-get author :name))
     authors-list ", "))
  (defun my/elfeed-search-print (entry)
    "Print ENTRY to the buffer."
    (let* ((relative-time (elfeed-format-relative-time (elfeed-entry-date entry)))
           (entry-title (or (elfeed-meta entry :title) (elfeed-entry-title entry) ""))
           (feed (elfeed-entry-feed entry))
           (feed-title
            (when feed
              (or (elfeed-meta feed :title) (elfeed-feed-title feed))))
           (points (elfeed-meta entry :points))
           (comments (elfeed-meta entry :comments))
           (points (elfeed-meta entry :points))
           (citations_num (elfeed-meta entry :citations_num))
           (influential_citations_num (elfeed-meta entry :influential_citations_num))
           (references_num (elfeed-meta entry :references_num))
           (title-faces (elfeed-search--faces (elfeed-entry-tags entry)))
           (authors (concatenate-authors
                     (elfeed-meta entry :authors)))
           (metadata (cond
                      ((and points comments) (format "%4d  %4d 󰻞  " points comments))
                      (points (format "%4d   " points))
                      (comments (format "%4d 󰻞  " comments))
                      ((string= feed-title "Papers") (format "%3d (%d) 󰄠 %3d 󰄝  " citations_num influential_citations_num references_num))
                      (t "")))
           (tags (mapcar #'symbol-name (elfeed-entry-tags entry)))
           (tags-str (concat "("(mapconcat
                                 (lambda (s) (propertize s 'face 'elfeed-search-tag-face))
                                 tags ",") ")"))
           (display-monitor-attributes-list)

           (date-column (elfeed-format-column
                         relative-time (elfeed-clamp 2 3 3) :left))
           (title-max-width 150)
           (title-width (- (window-width) 10 elfeed-search-trailing-width))
           (entry-title-column (elfeed-format-column
                                (truncate-string-with-ellipsis entry-title title-max-width) (elfeed-clamp elfeed-search-title-min-width title-width title-max-width) :left))
           (tag-column (elfeed-format-column
                        tags-str (elfeed-clamp 18 (length tags-str) 30) :left))
           (metadata-column (elfeed-format-column
                             metadata (elfeed-clamp 18 18 18) :left))
           (authors-max-width 79)
           (authors-column (elfeed-format-column
                            (truncate-string-with-ellipsis authors authors-max-width) (elfeed-clamp 16 (length authors) authors-max-width) :left))
           (feed-title-column (elfeed-format-column
                               feed-title (elfeed-clamp 16 (length feed-title) 20) :left))
           )
      (insert (propertize date-column 'face 'elfeed-search-date-face) " ")
      (insert metadata-column)
      ;; Remove tag and feed title when showing papers
      (when (not (string= feed-title "Papers"))
        (insert (propertize feed-title-column 'face 'elfeed-search-feed-face) " ")
        (insert (propertize tag-column 'face 'elfeed-search-tag-face) " "))
      (insert (propertize entry-title-column 'face title-faces 'kbd-help entry-title) "  ")
      (insert (propertize authors-column 'face 'elfeed-search-authors-face 'kbd-help authors))
      ))

  (setq elfeed-search-print-entry-function #'my/elfeed-search-print)

  (defun my-elfeed-tag-sort (a b)
    "Sort on feed title then date"
    (let* ((a-title (elfeed-feed-title (elfeed-entry-feed a)))
           (b-title (elfeed-feed-title (elfeed-entry-feed b))))
      (if (string= a-title b-title)
          (< (elfeed-entry-date b) (elfeed-entry-date a)))
      (string< a-title b-title)))

  (setf elfeed-search-sort-function #'my-elfeed-tag-sort)
  )

(use-package elfeed-org
  :after elfeed
  :custom (rmh-elfeed-org-files (list (concat my/notes-dir "feeds.org")))
  :config (elfeed-org)
  )

(use-package elfeed-goodies
  :after elfeed
  :custom
  (elfeed-goodies/entry-pane-position 'bottom)
  (elfeed-goodies/switch-to-entry nil)
  (elfeed-goodies/feed-source-column-width 50)
  (elfeed-goodies/tag-column-width 50)
  (elfeed-show-entry-switch #'elfeed-goodies/switch-pane)
  (elfeed-show-entry-delete #'elfeed-goodies/delete-pane)
  :config
  (require 'elfeed-goodies)

  (setq elfeed-search-print-entry-function #'my/elfeed-search-print)
  )

(use-package link-hint
  :ensure t
  :bind
  ("C-c l o" . link-hint-open-link)
  ("C-c l c" . link-hint-copy-link))
;; }}}
