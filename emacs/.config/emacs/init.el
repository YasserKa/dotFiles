;;; init.el --- Personal configuration -*- lexical-binding: t; -*-

;;; Bootstrap {{{
;; Never load a stale .elc over a newer .el
(setq load-prefer-newer t)

;; List every use-package block in M-x imenu. Must be set before use-package loads.
(setq use-package-enable-imenu-support t)

;;;; Elpaca installer (copied verbatim from its README) {{{
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))
;; }}}

(elpaca elpaca-use-package
  (elpaca-use-package-mode))
(setq use-package-always-ensure t)      ; built-in and local packages need :ensure nil

;; Own libraries: my-nodes, my-refile, org-backlinks, ...
(add-to-list 'load-path (locate-user-emacs-file "lisp"))
;; }}}

;;; Core {{{
;;;; Paths {{{
(defconst my/notes-dir
  (file-name-as-directory (or (getenv "NOTES_ORG_HOME") (expand-file-name "~/notes")))
  "Notes directory, with a trailing slash.")
(defconst my/papers-notes-dir (expand-file-name "references" my/notes-dir)
  "Papers notes directory.")
;; A daemon started outside a login shell (systemd, say) may not have
;; XDG_CONFIG_HOME, so fall back to its default.
(defconst my/config-dir
  (file-name-as-directory (or (getenv "XDG_CONFIG_HOME") (expand-file-name "~/.config")))
  "XDG config directory, with a trailing slash.")
(defconst my/zotero-dir (expand-file-name "Zotero" my/config-dir)
  "Zotero's directory, with the Better BibTeX export and the CSL styles.")
(defconst my/bibliography (expand-file-name "better-bibtex/my_library.bib" my/zotero-dir)
  "The bibliography Better BibTeX keeps up to date.")
;; }}}

;;;; Files and backups {{{
;; :wait, because it decides where the packages below keep their files.
(use-package no-littering
  :ensure (:wait t)
  :demand t
  :config
  (no-littering-theme-backups)          ; undo, backup and auto-save files
  ;; Keep Customize's output out of this file. Deliberately never loaded.
  (setq custom-file (no-littering-expand-etc-file-name "custom.el"))
  ;; One history file per named daemon, so they don't fight over it.
  (when (stringp (daemonp))
    (setq savehist-file
          (no-littering-expand-var-file-name (format "savehist_%s.el" (daemonp))))))

(use-package emacs
  :ensure nil
  :custom
  (backup-by-copying t)                 ; don't break hard links
  (version-control t)                   ; numbered backups
  (delete-old-versions t)
  (kept-new-versions 20)
  (kept-old-versions 5))

;; Automatically reverts buffer when file changes
(use-package autorevert
  :ensure nil
  :config (global-auto-revert-mode 1))

;; Point goes to the last place where it was last
(use-package saveplace
  :ensure nil
  :preface
  (defun my/save-place-recenter (&rest _)
    "Center the restored position in the window, if the buffer is shown."
    (when buffer-file-name (ignore-errors (recenter))))
  :config
  (save-place-mode 1)
  (advice-add 'save-place-find-file-hook :after #'my/save-place-recenter))

;; Save minibuffer history, searches and the kill ring
(use-package savehist
  :ensure nil
  :custom
  (history-length 1000)
  (history-delete-duplicates t)
  (savehist-additional-variables '(search-ring regexp-search-ring kill-ring))
  :preface
  (defun my/savehist-clean-kill-ring ()
    "Keep only plain text in the kill ring, so savehist can write it."
    (setq kill-ring (mapcar #'substring-no-properties
                            (seq-filter #'stringp kill-ring))))
  :config
  ;; Not :hook, which would also delay loading savehist until the hook runs.
  (add-hook 'savehist-save-hook #'my/savehist-clean-kill-ring)
  (savehist-mode 1))

;; Fill new files from a skeleton in skeletons/, then start typing below it
(use-package autoinsert
  :ensure nil
  :custom
  (auto-insert-directory (locate-user-emacs-file "skeletons/"))
  (auto-insert-query nil)               ; don't ask for confirmation
  (auto-insert-alist nil)               ; drop the built-in templates
  :preface
  (defun my/skeleton-start ()
    "Go to the end of the skeleton, leave a blank line, and be ready to type."
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "\n")
    (when (bound-and-true-p evil-local-mode)
      (evil-insert-state)))
  :config
  (define-auto-insert "\\.sh\\'"     ["skeleton.sh" my/skeleton-start])
  (define-auto-insert "\\.bash\\'"   ["skeleton.bash" my/skeleton-start])
  (define-auto-insert "/tmp\\.py\\'" ["skeleton.py" my/skeleton-start])
  (auto-insert-mode 1))

;; Make files that start with #! executable when saving them
(use-package executable
  :ensure nil
  :hook (after-save . executable-make-buffer-file-executable-if-script-p))

;; Remember recently opened files (also listed by consult-buffer)
(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 50)
  :config
  ;; Leave out the files Emacs keeps for itself
  (add-to-list 'recentf-exclude (regexp-quote (expand-file-name no-littering-var-directory)))
  (add-to-list 'recentf-exclude (regexp-quote (expand-file-name no-littering-etc-directory)))
  (recentf-mode 1))

;; Edit files as root, through TRAMP's sudo method
(use-package sudo-edit
  :defer t
  :config
  ;; Mark buffers edited as root in their header line
  (sudo-edit-indicator-mode 1))
;; }}}

;;;; Behaviour {{{
(use-package emacs
  :ensure nil
  :custom
  (use-short-answers t)                 ; y/n instead of yes/no
  (kill-do-not-save-duplicates t)       ; no repeated entries in the kill ring
  (confirm-kill-processes nil)
  (inhibit-startup-screen t)
  (server-client-instructions nil)      ; no "type C-x 5 0" message in emacsclient
  :preface
  ;; https://protesilaos.com/codelog/2024-11-28-basic-emacs-configuration/
  (defun my/keyboard-quit-dwim ()
    "Do-What-I-Mean behaviour for a general `keyboard-quit'.
The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- In every other case use the regular `keyboard-quit'."
    (interactive)
    (cond
     ((region-active-p)
      (keyboard-quit))
     ((derived-mode-p 'completion-list-mode)
      (delete-completion-window))
     ((> (minibuffer-depth) 0)
      (abort-recursive-edit))
     (t
      (keyboard-quit))))
  :bind (("C-x C-b" . ibuffer)
         ("C-g" . my/keyboard-quit-dwim)))

;; Collect garbage when idle, not while typing or running a command.
;; Replaces the idle timer early-init.el used to start.
(use-package gcmh
  :custom
  (gcmh-idle-delay 'auto)                         ; scaled to how long a GC takes
  (gcmh-high-cons-threshold (* 64 1024 1024))
  :config
  (gcmh-mode 1))

;; Turn off expensive features in files with very long lines (minified
;; JSON, logs), which can otherwise freeze Emacs
(use-package so-long
  :ensure nil
  :config (global-so-long-mode 1))

;; Construct unique buffer names for files with same name
(use-package uniquify
  :ensure nil
  :custom (uniquify-buffer-name-style 'forward)) ; dir/file instead of file<2>

(use-package ediff
  :ensure nil
  :defer t
  :custom
  (ediff-split-window-function #'split-window-horizontally)
  (ediff-window-setup-function #'ediff-setup-windows-plain))

;; https://zck.org/deleting-files-in-emacs
(defun my/delete-visited-file (buffer-name)
  "Delete the file visited by the buffer named BUFFER-NAME."
  (interactive "bDelete file visited by buffer ")
  (let* ((buffer (get-buffer buffer-name))
         (filename (buffer-file-name buffer)))
    (when buffer
      (when (and filename (file-exists-p filename))
        (delete-file filename))
      (kill-buffer buffer))))

(defun my/scratch-buffer-other ()
  "Open the scratch buffer in another window."
  (interactive)
  (split-window-vertically)
  (other-window 1)
  (scratch-buffer))

;; Better help
(use-package helpful
  :defer t
  :init
  ;; Improve embark's help. In :init, so the keys work before helpful loads:
  ;; the helpful commands are autoloaded.
  (with-eval-after-load 'embark
    (keymap-set embark-symbol-map   "h" #'helpful-symbol)
    (keymap-set embark-variable-map "h" #'helpful-variable)
    (keymap-set embark-function-map "h" #'helpful-callable)
    (keymap-set embark-command-map  "h" #'helpful-command)))

;; Man pages. The "man" daemon is only for reading them.
(use-package man
  :ensure nil
  :defer t
  :custom
  (Man-width-max nil)                   ; as wide as the window
  (Man-width nil)
  (Man-notify-method 'bully)            ; the man page takes over the frame
  :preface
  (defun my/man-osc-links ()
    "Turn OSC 8 hyperlink escapes into buttons."
    (require 'ansi-osc)
    (let ((inhibit-read-only t))
      (ansi-osc-apply-on-region (point-min) (point-max))))

  (defun my/redraw-echo-area ()
    "Repaint stale cells in the echo area."
    (let ((message-log-max nil))
      (message "%s" (propertize (make-string (1- (frame-width)) ?\s)
                                'face 'bold))
      (redisplay t)
      (message nil)))

  (defun my/man-redraw ()
    "Repaint the echo area shortly after a man page is formatted."
    (run-at-time 0.05 nil #'my/redraw-echo-area))

  (defun my/man-quit ()
    "Close the terminal client frame, or just quit the window in the GUI."
    (interactive)
    (if (and (frame-parameter nil 'client)
             (not (display-graphic-p)))
        (save-buffers-kill-terminal)
      (quit-window)))

  (defun my/man-evil-keys (mode &rest _)
    "Bind q to `my/man-quit' once evil-collection has set up MODE."
    (when (eq mode 'man)
      (evil-define-key '(normal motion) Man-mode-map "q" #'my/man-quit)))
  :init
  ;; evil-collection binds q after this block's :config would run, so
  ;; override it from evil-collection's own hook instead.
  (add-hook 'evil-collection-setup-hook #'my/man-evil-keys)
  :config
  (add-hook 'Man-cooked-hook #'my/man-osc-links)
  (when (equal (daemonp) "man")
    (add-hook 'Man-cooked-hook #'my/man-redraw))
  (keymap-set Man-mode-map "q" #'my/man-quit))   ; in Emacs state

;; Read piped text in a terminal frame: ep() in the shell runs
;; `my/view-pipe'. q closes the frame.
(use-package emacs
  :ensure nil
  :preface
  (defun my/pipe-quit ()
    "Kill the pipe buffer and close the terminal frame."
    (interactive)
    (kill-buffer)
    (save-buffers-kill-terminal))

  (define-derived-mode my/pipe-mode special-mode "Pipe"
    "Mode for text piped in from the shell."
    ;; Per buffer: evil-define-key on this map would change the Evil keys of
    ;; every special-mode buffer, which evil-collection then overrides anyway.
    (evil-local-set-key 'normal "q" #'my/pipe-quit)
    (evil-local-set-key 'motion "q" #'my/pipe-quit))

  (defun my/view-pipe (file)
    "Show FILE, with its ANSI colours, in a new read-only buffer."
    (require 'ansi-color)               ; its functions aren't autoloaded
    (switch-to-buffer (generate-new-buffer "*pipe*"))
    (insert-file-contents file)
    (ansi-color-apply-on-region (point-min) (point-max))
    (goto-char (point-min))
    (my/pipe-mode)
    (run-at-time 0.05 nil #'my/redraw-echo-area)) ; in the man block
  :config
  (keymap-set my/pipe-mode-map "q" #'my/pipe-quit))   ; in Emacs state

;; Open some file types in external programs
(use-package openwith
  :config
  (setq openwith-associations
        `((,(openwith-make-extension-regexp
             '("mpg" "mpeg" "mp3" "mp4" "avi" "wmv" "wav" "mov" "flv" "ogm" "ogg" "mkv"))
           "mpv" (file))
          (,(openwith-make-extension-regexp '("pdf" "epub" "djvu"))
           "zathura" (file))
          ))
  (openwith-mode 1))
;; }}}
;; }}}

;;; Needed by everything else {{{
;; :wait installs and loads these before reading on, so the blocks below can
;; rely on them. Keep them first: a package that fails to download before a
;; :wait makes Emacs hang at startup (C-g continues).

;; Macros for the menus
(use-package hydra
  :ensure (:wait t)
  :demand t)

;; The development version of Org, before anything loads the built-in one
(use-package org
  :ensure (:wait t)
  :defer t
  :init
  ;; Opening an Org file in Org 10 loads org-mode.el but not org.el, so
  ;; `:after org' and `:config' of the blocks below would never run.
  (with-eval-after-load 'org-mode (require 'org)))

(use-package evil
  :ensure (:wait t)
  :demand t
  :init
  (setq evil-want-Y-yank-to-eol t)
  :custom
  (evil-want-keybinding nil)            ; needed by evil-collection
  (evil-want-C-u-scroll t)
  (evil-want-C-u-delete t)
  (evil-split-window-below t)
  (evil-vsplit-window-right t)
  (evil-undo-system 'undo-redo)
  (evil-want-empty-ex-last-command nil) ; don't show the previous command at the prompt
  (evil-kill-on-visual-paste t)         ; yank the replaced text after pasting
  (evil-shift-width 2)
  ;; The default, isearch, also finds hidden text in Org.
  ;; https://github.com/emacs-evil/evil/issues/1630
  (evil-search-module 'isearch)
  :preface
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

  (defun my/text-scale-reset ()
    "Reset the text size of this buffer."
    (interactive)
    (let ((inhibit-message t)) (text-scale-adjust 0)))

  (defun my/evil-delete-to-next-word ()
    "Delete from point to the start of the next word."
    (interactive)
    (evil-delete (point) (nth 1 (evil-a-word))))
  :config
  (evil-mode 1)

  ;; In graphical frames, make C-i a key of its own instead of TAB, and use
  ;; it to jump forward. Terminals can't tell C-i from TAB.
  (defun my/distinguish-C-i (&optional frame)
    "Make C-i send <C-i> instead of TAB on FRAME, if it is graphical."
    (with-selected-frame (or frame (selected-frame))
      (when (display-graphic-p)
        (define-key input-decode-map [?\C-i] [C-i]))))
  (my/distinguish-C-i)
  ;; Frames emacsclient opens from the daemon
  (add-hook 'after-make-frame-functions #'my/distinguish-C-i)
  (define-key evil-motion-state-map (kbd "<C-i>") #'evil-jump-forward)
  (define-key evil-insert-state-map (kbd "<C-i>") (kbd "<tab>"))

  ;; Treat _ as part of a word, so C-w removes it
  (modify-syntax-entry ?_ "w" (standard-syntax-table))

  ;; J, but leave the cursor where it is
  (evil-define-operator my/evil-join-keep-point (beg end)
    "Like `evil-join', but leave the cursor where it is."
    :motion evil-line
    :move-point nil
    (save-excursion (evil-join beg end)))

  ;; Text objects between $...$ and ~...~
  (evil-define-text-object my/evil-inner-dollar (count &optional beg end type)
    (evil-select-paren "\\$" "\\$" beg end type count nil))
  (evil-define-text-object my/evil-a-dollar (count &optional beg end type)
    (evil-select-paren "\\$" "\\$" beg end type count t))
  (evil-define-text-object my/evil-inner-tilde (count &optional beg end type)
    (evil-select-paren "~" "~" beg end type count nil))
  (evil-define-text-object my/evil-a-tilde (count &optional beg end type)
    (evil-select-paren "~" "~" beg end type count t))
  (define-key evil-inner-text-objects-map "$" #'my/evil-inner-dollar)
  (define-key evil-outer-text-objects-map "$" #'my/evil-a-dollar)
  (define-key evil-inner-text-objects-map "~" #'my/evil-inner-tilde)
  (define-key evil-outer-text-objects-map "~" #'my/evil-a-tilde)

  ;; C-h deletes backward, C-? is help
  (evil-define-key '(normal insert) 'global (kbd "C-?") 'help-command)
  (evil-define-key 'insert 'key-translation-map [?\C-h] [?\C-?])
  (define-key key-translation-map (kbd "C-<escape>") (kbd "ESC"))

  ;; gl selects the text last inserted, pasted or yanked, like `[v`] in Vim
  (defun my/evil-mark-last-insert ()
    "Set the [ and ] markers around the text just inserted."
    (when (and evil-current-insertion
               (< (car evil-current-insertion) (cdr evil-current-insertion)))
      (evil-set-marker ?\[ (car evil-current-insertion))
      (evil-set-marker ?\] (1- (cdr evil-current-insertion)))))

  (defun my/evil-select-last-insert ()
    "Visually select the last inserted, pasted or yanked text."
    (interactive)
    (let ((beg (evil-get-marker ?\[))
          (end (evil-get-marker ?\])))
      (if (and beg end)
          (evil-visual-select beg (1+ end) 'inclusive)
        (user-error "No last inserted text"))))

  (add-hook 'evil-insert-state-exit-hook #'my/evil-mark-last-insert)
  (define-key evil-normal-state-map (kbd "gl") #'my/evil-select-last-insert)

  (evil-define-key nil 'global
    (kbd "<escape>") #'keyboard-escape-quit
    (kbd "C-+") #'text-scale-increase
    (kbd "C--") #'text-scale-decrease
    (kbd "C-=") #'my/text-scale-reset)

  (evil-define-key 'normal 'global
    (kbd "0")  #'evil-beginning-of-line
    (kbd "j")  #'evil-next-visual-line
    (kbd "k")  #'evil-previous-visual-line
    (kbd "g0") #'evil-beginning-of-visual-line)

  (evil-define-key '(normal visual) 'global (kbd "J") #'my/evil-join-keep-point)
  (evil-define-key 'visual 'global
    (kbd ">") #'my/evil-shift-right-visual
    (kbd "<") #'my/evil-shift-left-visual)

  ;; Readline-style keys in insert state
  (evil-define-key 'insert 'global
    (kbd "C-a") #'mwim-beginning        ; cycles line start, first non-blank, comment
    (kbd "C-e") #'mwim-end
    (kbd "M-a") #'back-to-indentation
    (kbd "C-b") #'backward-char
    (kbd "C-f") #'forward-char
    (kbd "M-b") #'backward-word
    (kbd "M-f") #'forward-word
    (kbd "M-B") #'backward-sexp
    (kbd "M-F") #'forward-sexp
    (kbd "C-k") #'evil-delete-line
    (kbd "C-d") #'delete-char
    (kbd "M-d") #'my/evil-delete-to-next-word
    (kbd "M-w") #'backward-kill-sexp
    (kbd "M-D") #'kill-sexp
    (kbd "C-S-v") #'evil-paste-after))  ; used by insert_link

(use-package evil-collection
  :ensure (:wait t)
  :demand t
  :custom (evil-collection-setup-minibuffer t)
  :preface
  (defun my/unimpaired-paste (above)
    "Paste on a new line below, or ABOVE, keeping the indentation.
On an Org list item, paste as a new item."
    (if (and (derived-mode-p 'org-mode) (org-at-item-p))
        (progn
          (if above (org-beginning-of-item) (end-of-line))
          (org-insert-item)
          (insert (string-trim-right (current-kill 0))))
      (let ((indent (current-indentation))
            (column (current-column))
            ;; Drop a trailing empty line
            (text (replace-regexp-in-string "\n\\s-*\\'" "" (current-kill 0 t))))
        (if above (evil-insert-newline-above) (evil-insert-newline-below))
        (indent-to indent)
        (insert text)
        (move-to-column column))))

  (defun my/unimpaired-paste-below () (interactive) (my/unimpaired-paste nil))
  (defun my/unimpaired-paste-above () (interactive) (my/unimpaired-paste t))
  :config
  (evil-collection-init)

  (evil-collection-define-key 'normal 'evil-collection-unimpaired-mode-map
    (kbd "]p") #'my/unimpaired-paste-below
    (kbd "[p") #'my/unimpaired-paste-above)

  ;; Swap ; and :  (evil-collection-swap-key breaks the minibuffer)
  (evil-collection-translate-key nil 'evil-motion-state-map
    ";" ":"
    ":" ";")

  ;; Toggles: yob background, yow line wrapping, yos spell checking
  (evil-collection-define-operator-key 'yank 'global-map
    "ob" #'my/toggle-theme
    "ow" #'visual-line-mode
    "os" #'flyspell-mode)

  (dolist (map '(minibuffer-local-map
                 minibuffer-local-ns-map
                 minibuffer-local-completion-map
                 minibuffer-local-must-match-map
                 minibuffer-local-isearch-map
                 evil-ex-completion-map))
    (evil-collection-define-key 'insert map
      (kbd "<escape>") #'abort-recursive-edit
      (kbd "C-p") #'previous-line-or-history-element
      (kbd "C-n") #'next-line-or-history-element
      (kbd "C-.") #'embark-act)))
;; }}}

;;; Evil extras {{{
(use-package evil-sort-items
  :ensure nil)

;; Beam cursor in insert state in the terminal
(use-package evil-terminal-cursor-changer
  :if (not (display-graphic-p))
  :config (evil-terminal-cursor-changer-activate))

;; Move where I mean
(use-package mwim
  :defer t)

;; gc comments, gy copies and comments; ic/ac are comment text objects
(use-package evil-nerd-commenter
  :after evil
  :demand t
  :config
  (evil-define-key '(normal visual) 'global
    "gc" #'evilnc-comment-operator
    "gy" #'evilnc-copy-and-comment-operator)
  (define-key evil-inner-text-objects-map "c" #'evilnc-inner-commenter)
  (define-key evil-outer-text-objects-map "c" #'evilnc-outer-commenter)

  ;; In a terminal, the clipboard may still hold old text when `gy' pastes.
  (define-advice evilnc-comment-or-uncomment-region-then-action
      (:around (fn &rest args) ignore-clipboard)
    (let ((interprogram-paste-function nil))
      (apply fn args))))

(use-package evil-surround
  :config (global-evil-surround-mode 1))

;; % jumps between matching tags
(use-package evil-matchit
  :config
  (global-evil-matchit-mode 1)
  (evilmi-load-plugin-rules '(bash-ts-mode) '(simple sh))) ; % in bash-ts-mode too

;; Align, e.g. gaip=
(use-package evil-lion
  :custom
  (evil-lion-left-align-key (kbd "g a"))
  (evil-lion-right-align-key (kbd "g A"))
  :config (evil-lion-mode 1))

(use-package evil-numbers
  :config
  (define-key evil-normal-state-map (kbd "C-a") #'evil-numbers/inc-at-pt)
  (define-key evil-normal-state-map (kbd "C-S-a") #'evil-numbers/dec-at-pt)
  (define-key evil-normal-state-map (kbd "g +") #'evil-numbers/inc-at-pt)
  (define-key evil-normal-state-map (kbd "g -") #'evil-numbers/dec-at-pt)
  )

;; Fold between the triple-brace markers, with nesting
(use-package origami
  :ensure (:host github :repo "elp-revive/origami.el")
  :preface
  (defun my/origami-marker-mode ()
    "Fold only on triple-brace markers, with nesting."
    (setq-local origami-fold-style 'triple-braces)
    (origami-mode 1))

  (defun my/origami-pos ()
    "Position identifying the fold for the current line."
    (save-excursion
      (beginning-of-line)
      (search-forward (make-string 3 ?{) (line-end-position) t)
      (point)))
  :hook (prog-mode . my/origami-marker-mode)
  :config
  (evil-define-key '(normal motion) origami-mode-map
    "zj" #'origami-forward-fold
    "zk" #'origami-previous-fold)
  ;; Make Evil's fold commands (za, zo, zc, zR, zM...) use origami
  (push `((origami-mode)
          :open-all  ,(lambda () (origami-open-all-nodes (current-buffer)))
          :close-all ,(lambda () (origami-close-all-nodes (current-buffer)))
          :toggle    ,(lambda () (origami-toggle-node (current-buffer) (my/origami-pos)))
          :open      ,(lambda () (origami-open-node (current-buffer) (my/origami-pos)))
          :open-rec  ,(lambda () (origami-open-node-recursively (current-buffer) (my/origami-pos)))
          :close     ,(lambda () (origami-close-node (current-buffer) (my/origami-pos))))
        evil-fold-list))

(use-package expand-region
  :config
  (evil-define-key '(normal visual) 'global
    (kbd "+") #'er/expand-region
    (kbd "_") #'er/contract-region))

;; Undo tree. h/l and j/k move, m marks, d diffs, RET accepts, q goes back.
(use-package vundo
  :defer t
  :custom (vundo-compact-display t)
  :config
  ;; evil-collection binds the rest, but j and k are remapped above
  (evil-define-key 'normal vundo-mode-map
    (kbd "j") #'vundo-next
    (kbd "k") #'vundo-previous))

;; Search the undo history
(use-package consult-vundo
  :ensure nil
  :commands consult-vundo)

;; Keep undo history between sessions
(use-package undo-fu-session
  :config (undo-fu-session-global-mode 1))
;; }}}

;;; UI {{{
;;;; Frames and windows {{{
(use-package emacs
  :ensure nil
  :custom
  (scroll-margin 5)                     ; scroll before reaching the edge,
  (scroll-conservatively 5)             ; a few lines at a time
  (split-width-threshold 80)
  (split-window-preferred-direction 'horizontal) ; side by side (Emacs 31)
  (window-combination-resize t)         ; splitting shares space with all windows
  :config
  ;; The bars are turned off in early-init.el, before the first frame.
  (tooltip-mode 0)
  (when (fboundp 'set-fringe-mode) (set-fringe-mode 0)))

(use-package windresize
  :custom
  (windresize-default-increment 5)
  :config
  (setq windresize-increment windresize-default-increment))

(use-package golden-ratio
  :demand t
  :preface
  (defun my/golden-ratio-sync-evil ()
    "Make evil's window commands resize only while `golden-ratio-mode' is on."
    (dolist (cmd '(evil-window-down evil-window-up evil-window-right evil-window-left))
      (if golden-ratio-mode
          (advice-add cmd :after #'golden-ratio)
        (advice-remove cmd #'golden-ratio)))
    (unless golden-ratio-mode (balance-windows)))
  (defun my/golden-ratio-off () (golden-ratio-mode 0))
  :hook (ediff-mode . my/golden-ratio-off)
  :config
  (add-hook 'golden-ratio-mode-hook #'my/golden-ratio-sync-evil) ; before enabling it
  (golden-ratio-mode 1)
  (evil-collection-define-key 'normal 'global-map (kbd "C-w m") #'golden-ratio-mode))
;; }}}

;;;; Fonts and theme {{{
(defvar my/default-font "Firacode Nerd Font")

(use-package faces
  :ensure nil
  :config
  (set-face-attribute 'default nil :family my/default-font :height 120)
  ;; Fallback for italics
  (set-face-attribute 'italic nil :family "DejaVu Sans Mono" :height 120 :slant 'italic))

;; Built in, so the theme is there before any package is loaded
(use-package modus-themes
  :ensure nil
  :no-require t
  :custom
  (modus-vivendi-tinted-palette-overrides '((bg-hl-line "#1d2235"))) ;; Make hl-line fainter
  :preface
  (defun my/toggle-theme ()
    "Switch between the light and the dark theme."
    (interactive)
    (load-theme (if (eq (car custom-enabled-themes) 'modus-operandi-tinted)
                    'modus-vivendi-tinted
                  'modus-operandi-tinted)
                :no-confirm))
  :init
  (setq modus-themes-bold-constructs t
        modus-themes-italic-constructs t
        ;; The Modus in Emacs 31 makes the focused candidate bold by default.
        modus-themes-completions '((selection . (regular)))
        modus-themes-common-palette-overrides
        '((fg-prose-code magenta-warmer)
          (bg-prose-code bg-dim)
          (fg-prose-verbatim green-cooler)
          (bg-prose-verbatim bg-dim)))
  ;; Set dark theme for specific daemons
  (load-theme (if (member (daemonp) '("man" "default"))
                  'modus-vivendi-tinted
                'modus-operandi-tinted)
              :no-confirm))

;; If icons are missing, run M-x nerd-icons-install-fonts once
(use-package nerd-icons
  :config
  (add-to-list 'nerd-icons-url-alist    ; hypothes.is links
               '("^\\(https?://\\)?\\(www\\.\\)?hyp\\.is" nerd-icons-mdicon "nf-md-alpha_h_box")))

;; Icons in the completion lists
(use-package nerd-icons-completion
  :after marginalia
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :config (nerd-icons-completion-mode 1))
;; }}}

;;;; Mode line {{{
(use-package doom-modeline
  :custom
  (doom-modeline-buffer-file-name-style 'relative-from-project)
  (doom-modeline-buffer-encoding 'nondefault) ; only show it if it's not UTF-8
  (doom-modeline-modal-icon t)
  :config
  (column-number-mode 1)
  (doom-modeline-mode 1))

;; Show the number of search matches
(use-package evil-anzu
  :config (global-anzu-mode 1))
;; }}}

;;;; Buffer contents {{{
(use-package display-line-numbers
  :ensure nil
  :custom
  (display-line-numbers-type 'relative)
  (display-line-numbers-width-start t)  ; size the column from the file's total lines
  (display-line-numbers-grow-only t)    ; never shrink it afterwards
  :hook ((text-mode prog-mode conf-mode) . display-line-numbers-mode))

;; Highlight current line
(use-package hl-line
  :ensure nil
  :config (global-hl-line-mode 1))

;; Highlight paren pair
(use-package paren
  :ensure nil
  :custom (show-paren-delay 0)
  :config (show-paren-mode 1))

(use-package emacs
  :ensure nil
  :custom
  (fill-column 100)
  (line-spacing 0.05)
  :config (global-visual-line-mode 1))

;; Your own file
(use-package bufferline
  :ensure nil)
;; }}}

;;;; Terminal frames {{{
;; Images in kitty-compatible terminals
(use-package kitty-graphics
  :ensure (:host github :repo "cashmeredev/kitty-graphics.el")
  :config
  (define-advice kitty-graphics--query-text-sizing-support
      (:before (&rest _) skip)
    "Skip the test for large text, which erases the current line."
    (unless (terminal-parameter nil 'kitty-graphics-text-sizing)
      (set-terminal-parameter nil 'kitty-graphics-text-sizing 'none)))
  (kitty-graphics-setup))

;; Unambiguous keys (C-i vs TAB, M-x...) in terminals with the kitty keyboard protocol
(use-package kkp
  :hook (tty-setup . global-kkp-mode)
  :preface
  ;; HACK: work around kkp setup crashing on the first TTY frame from the daemon.
  ;;
  ;; Symptom: Alt-x inserts ";3u", and *Messages* shows:
  ;;   kkp--terminal-setup: Key sequence ESC C-<delete> starts with
  ;;   non-prefix key ESC
  ;;
  ;; Cause: kkp needs ESC to be a prefix in `input-decode-map', but something
  ;; (probably Evil's ESC handling, see `evil-esc-mode') makes it a plain key.
  ;; kkp then errors out after switching the terminal to KKP key codes but
  ;; before installing the code that decodes them.
  ;;
  ;; Fix: inhibit Evil's ESC translation and clear any non-prefix ESC binding
  ;; just before kkp sets up each terminal. Escape still works, since kkp
  ;; decodes it separately.
  ;;
  ;; Advises an internal function, so recheck if this breaks after a kkp update.
  ;; To see if it's still needed: remove it, restart the daemon, and try Alt-x
  ;; in the first `emacsclient -nw' frame.
  (defun my/kkp-free-esc-prefix (fn &rest args)
    "Make sure ESC is a usable prefix while kkp installs its key decoding."
    (let* ((evil-inhibit-esc t)
           (esc (lookup-key input-decode-map [?\e])))
      (when (and esc (not (keymapp esc)))
        (message "[KKP fix] ESC was bound to %S in input-decode-map" esc)
        (define-key input-decode-map [?\e] nil))
      (apply fn args)))
  :config
  (advice-add 'kkp--terminal-setup :around #'my/kkp-free-esc-prefix))

;; Copy and paste through the system clipboard in terminal frames
(use-package xclip
  :custom
  (xclip-method (cond ((getenv "WAYLAND_DISPLAY") 'wl-copy)
                      ((executable-find "xclip") 'xclip)
                      (t 'xsel)))
  :config
  (xclip-mode 1))
;; }}}
;; }}}

;;; Completion {{{
(use-package corfu
  :demand t
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  (corfu-preview-current nil) ;; Don't preview currently selected candidate
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.0)
  (corfu-popupinfo-delay '(0.5 . 0.2))
  (corfu-min-width 20) ;; Popup minimum width
  (corfu-on-exact-match nil)            ; don't auto-expand snippets
  ;; Not in evil's ex prompt, with Vertico or Helm, or when typing passwords
  (global-corfu-minibuffer
   (lambda ()
     (not (or (bound-and-true-p vertico--input)
              (bound-and-true-p helm-alive-p)
              (eq (current-local-map) read-passwd-map)
              (eq (current-local-map) evil-ex-completion-map)))))
  :preface
  (defun my/corfu-eshell-setup ()
    (setq-local corfu-quit-at-boundary t
                corfu-quit-no-match t
                corfu-auto nil)
    (corfu-mode 1))
  :hook (eshell-mode . my/corfu-eshell-setup)
  :bind (:map corfu-map
              ("C-n" . corfu-next)
              ("C-p" . corfu-previous)
              ("C-m" . corfu-insert))
  :config
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1)

  (with-eval-after-load 'savehist
    (corfu-history-mode 1)
    (add-to-list 'savehist-additional-variables 'corfu-history))
  )

(use-package nerd-icons-corfu
  :after corfu
  :config (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package cape
  :demand t
  :bind ("C-c f" . cape-file)
  :config
  (defalias 'my/cape-dabbrev-2 (cape-capf-prefix-length #'cape-dabbrev 2))
  (add-hook 'completion-at-point-functions #'my/cape-dabbrev-2 90) ; last resort
  (add-hook 'completion-at-point-functions #'cape-file)
  ;; No errors or messages from pcomplete
  (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-silent))

(use-package yasnippet
  :demand t
  :custom (yas-snippet-dirs (list (locate-user-emacs-file "snippets")))
  :config
  (yas-global-mode 1)

  ;; Used by the Git snippets (e.g. feat)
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
    (when-let* ((snippet (car (yas-active-snippets))))
      (yas--update-mirrors snippet))
    nil)

  (defun my/yas-choose (choices)
    "Pick a value from CHOICES, matching on value or description.
CHOICES is a list of (VALUE DESCRIPTION).  If a minibuffer is already
active, e.g. during a consult-yasnippet preview, return the first
value without prompting."
    (cond
     ((or yas-moving-away-p yas-modified-p) nil)
     ((active-minibuffer-window) (caar choices))
     (t
      (let ((table (mapcar (lambda (c)
                             (cons (concat (propertize (car c) 'face 'font-lock-keyword-face)
                                           "  " (cadr c))
                                   (car c)))
                           choices)))
        (cdr (assoc (completing-read "Choose: " table nil t) table))))))

  (defun my/yas-store-selection ()
    "Cut the visual selection, keep it for the next snippet, and start inserting."
    (interactive)
    (let ((beg (region-beginning))
          (end (region-end)))
      ;; With V, leave the final newline in the buffer.
      (when (and (eq (evil-visual-type) 'line)
                 (eq (char-before end) ?\n))
        (setq end (1- end)))
      (setq yas-selected-text (delete-and-extract-region beg end))
      (evil-insert-state)
      (goto-char beg)))

  (defun my/yas-clear-selection (&rest _)
    "Forget the stored selection, once a snippet has used it."
    (setq yas-selected-text nil))

  (advice-add 'yas-expand-snippet :after #'my/yas-clear-selection)
  ;; TAB on a selection: cut it, then expand a snippet around it
  (evil-define-key 'visual 'yas-minor-mode
    (kbd "TAB")   #'my/yas-store-selection
    (kbd "<tab>") #'my/yas-store-selection))

(use-package yasnippet-snippets
  :after yasnippet)

;; Pick a snippet with a preview
(use-package consult-yasnippet
  :defer t)

(use-package yasnippet-capf
  :after (cape yasnippet)
  :config
  ;; Non-Eglot buffers
  (add-hook 'completion-at-point-functions #'yasnippet-capf)

  ;; Eglot buffers: LSP candidates and snippets together
  (defalias 'my/eglot-yas-capf
    (cape-capf-super #'eglot-completion-at-point #'yasnippet-capf))

  (defun my/eglot-setup-capf ()
    (if (eglot-managed-p)
        (progn
          (remove-hook 'completion-at-point-functions
                       #'eglot-completion-at-point t)
          (add-hook 'completion-at-point-functions #'my/eglot-yas-capf nil t)
          ;; Added last, so tried first; only responds to paths
          (add-hook 'completion-at-point-functions #'cape-file nil t))
      (remove-hook 'completion-at-point-functions #'my/eglot-yas-capf t)
      (remove-hook 'completion-at-point-functions #'cape-file t)))

  (add-hook 'eglot-managed-mode-hook #'my/eglot-setup-capf)

  ;; Refresh Eglot's candidates as you type
  (with-eval-after-load 'eglot
    (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster)))

;; }}}

;;; Navigation {{{
(use-package vertico
  :demand t
  :custom
  (vertico-resize nil)
  (vertico-count 14)
  (vertico-cycle t)
  :bind (:map vertico-map ("M-C-j" . vertico-quick-jump))
  :config
  (vertico-mode 1)
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save))

;; Match space-separated words in any order
(use-package orderless
  :custom
  (completion-styles '(orderless substring basic))
  (completion-category-defaults nil)
  (completion-category-overrides nil))

;; Descriptions next to the candidates
(use-package marginalia
  :config (marginalia-mode 1))

(use-package consult
  :demand t
  :bind ([remap repeat-complex-command] . consult-complex-command)
  :config
  ;; Complete in the minibuffer where Corfu is off
  (setq completion-in-region-function #'consult-completion-in-region)

  ;; Show xref results (definitions, references) with consult
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref
        consult-narrow-key "<")

  (defvar my/consult-source-file-buffer
    (list :name     "File Buffer"
          :narrow   ?b
          :category 'buffer
          :face     'consult-buffer
          :history  'buffer-name-history
          :state    #'consult--buffer-state
          :default  t
          :items    (lambda ()
                      (consult--buffer-query :sort 'visibility
                                             :predicate #'buffer-file-name
                                             :as #'buffer-name))))

  ;; consult-buffer lists only buffers visiting files
  (setq consult-buffer-sources '(my/consult-source-file-buffer)))

;; Actions on the thing at point or the selected candidate
(use-package embark
  :demand t
  :bind (("C-." . embark-act)
         ("C-SPC" . embark-select))
  :config
  (evil-define-key 'normal 'global (kbd "C-.") #'embark-act)
  (defvar-keymap my/embark-command-map
    :doc "Actions for commands."
    :parent embark-general-map
    "h" #'helpful-command)
  (add-to-list 'embark-keymap-alist '(command . my/embark-command-map)))

(use-package embark-consult
  :after (embark consult)
  :demand t)

(use-package link-hint
  :bind (("C-c l o" . link-hint-open-link)
         ("C-c l O" . link-hint-open-multiple-links)
         ("C-c l c" . link-hint-copy-link))
  :preface
  (defun my/link-hint-find-visible-regions (rbeg rend)
    "Return a list of visible (BEG . END) regions between RBEG and REND.
Unlike the original, respect overlays and `buffer-invisibility-spec', so
links in folded Org headings aren't offered."
    (let ((pos (max rbeg (point-min)))
          (end (min rend (point-max)))
          regions)
      (while (< pos end)
        (let ((next (next-single-char-property-change pos 'invisible nil end)))
          (unless (invisible-p pos)
            ;; Join with the previous region when they touch, so a link
            ;; isn't split where the `invisible' value changes but stays visible
            (if (and regions (= (cdar regions) pos))
                (setcdr (car regions) next)
              (push (cons pos next) regions)))
          (setq pos next)))
      (nreverse regions)))

  ;; Org citations, like [cite:@key]. link-hint treats them as plain links
  ;; to "cite:@key", which open nothing, and misses them when point is on
  ;; the opening bracket (where it always is when the CSL activation shows
  ;; the formatted citation instead).
  (defun my/link-hint-org-citation ()
    "Return the Org citation at point as text, or nil."
    (when (derived-mode-p 'org-mode)
      (when-let* ((cite (org-element-lineage (org-element-context) 'citation t)))
        (string-trim (buffer-substring-no-properties
                      (org-element-begin cite) (org-element-end cite))))))

  (defun my/link-hint-org-link-at-point (orig)
    "Like ORIG, but also find an Org citation at point."
    (or (funcall orig) (my/link-hint-org-citation)))

  (defun my/link-hint-open-org-link (orig uri)
    "Open citations the Org way, with citar; other links with ORIG and URI."
    (if (my/link-hint-org-citation)
        (org-open-at-point)
      (funcall orig uri)))
  :config
  (advice-add 'link-hint--find-visible-regions :override #'my/link-hint-find-visible-regions)
  (advice-add 'link-hint--org-link-at-point-p :around #'my/link-hint-org-link-at-point)
  (advice-add 'link-hint--open-org-link :around #'my/link-hint-open-org-link))
;; }}}

;;; Editing {{{
;; M-x re-builder: write regexps as in a string, like in code
(use-package re-builder
  :ensure nil
  :custom (reb-re-syntax 'string))

(use-package emacs
  :ensure nil
  :custom
  (tab-width 2)
  (indent-tabs-mode nil)
  (tab-always-indent nil)
  :preface
  ;; https://tony-zorman.com/posts/join-lines-comments.html
  (defun my/delete-indentation (&optional arg beg end)
    "Like `delete-indentation', but also remove comment starters when joining.
ARG, BEG and END are as in `delete-indentation'."
    (interactive
     (progn (barf-if-buffer-read-only)
            (cons current-prefix-arg
                  (and (use-region-p)
                       (list (region-beginning) (region-end))))))
    (setq deactivate-mark t)
    (if (and beg (not arg))
        ;; Region is active. Go to END, but only if it spans multiple lines.
        (and (goto-char beg)
             (> end (line-end-position))
             (goto-char end))
      ;; Region is inactive. Set a loop sentinel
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
          ;; Only strip the comment starter if the previous line is a comment too.
          (let ((prev-comment-p
                 (and prefix            ; nil in modes without comments
                      (save-excursion
                        (back-to-indentation)
                        (looking-at prefix)))))
            (delete-horizontal-space)
            (while (and prev-comment-p (looking-at prefix))
              (replace-match "" t t))
            (fixup-whitespace))))))
  :config
  (advice-add 'delete-indentation :override #'my/delete-indentation))

;; C-h and C-w work in isearch as they do in insert state
(use-package isearch
  :ensure nil
  :no-require t
  :preface
  (defun my/isearch-delete-char ()
    "Delete the last character of the search string."
    (interactive)
    (unless (equal isearch-string "") (isearch-pop-state))
    (isearch-update))

  (defun my/isearch-delete-word-backward ()
    "Delete the last word of the search string."
    (interactive)
    (setq isearch-string
          (replace-regexp-in-string "\\W*\\w*\\'" "" isearch-string)
          isearch-message
          (mapconcat #'isearch-text-char-description isearch-string ""))
    (isearch-search-and-update))
  :init
  (define-key isearch-mode-map (kbd "C-h") #'my/isearch-delete-char)
  (define-key isearch-mode-map (kbd "C-w") #'my/isearch-delete-word-backward))

;; Trim trailing spaces, but only on lines that were edited
(use-package ws-butler
  :hook ((text-mode prog-mode) . ws-butler-mode))

(use-package elec-pair
  :ensure nil
  :preface
  (defun my/ignore-elec-pairs (c)
    "Return non-nil to inhibit pairing of C.
Called after C has been inserted, so `following-char' is the char after it
and (char-before (1- (point))) is the char before it."
    (or
     ;; No $ pairing inside Org src blocks
     (and (eq c ?$)
          (derived-mode-p 'org-mode)
          (org-in-src-block-p))
     ;; A quote typed right after a word char is a closing quote or apostrophe
     (and (or (eq (char-syntax c) ?\") (eq c ?'))
          (let ((prev (char-before (1- (point)))))
            (and prev (memq (char-syntax prev) '(?w ?_)))))
     ;; Only pair if followed by eol, whitespace, a closer, punctuation or a quote
     (not (or (eolp)
              (memq (char-syntax (following-char)) '(?\s ?\) ?. ?\"))))))

  (defun my/elec-pair-preserve-balance ()
    (setq-local electric-pair-preserve-balance t))
  :custom
  (electric-pair-preserve-balance nil)
  (electric-pair-inhibit-predicate #'my/ignore-elec-pairs)
  :hook (emacs-lisp-mode . my/elec-pair-preserve-balance)
  :init (electric-pair-mode 1))

(use-package abbrev
  :ensure nil
  :custom
  (save-abbrevs 'silently)
  :config
  (setq-default abbrev-mode t)
  (let ((abbrevs '(("latex" "LaTeX" nil 1))))
    (define-abbrev-table 'latex-mode-abbrev-table abbrevs)
    (define-abbrev-table 'org-mode-abbrev-table abbrevs)))

;;;; Spell checking {{{
(use-package ispell
  :ensure nil
  :defer t
  :preface
  (defun my/save-word-to-dictionary ()
    "Add the word at point to the personal dictionary."
    (interactive)
    (pcase (flyspell-get-word)
      (`(,word ,beg ,end . ,_)
       (flyspell-do-correct 'save nil word (point) beg end (point))
       (message "Word \"%s\" added to dictionary." word))
      (_ (user-error "No word at point"))))

  (defun my/remove-word-from-dictionary ()
    "Remove the word at point from the personal dictionary."
    (interactive)
    (let ((word (or (thing-at-point 'word t) (user-error "No word at point")))
          (file (getenv "DICPATH")))
      (with-temp-file file
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward (format "^%s$" (regexp-quote word)) nil t)
          (forward-line 0)
          (delete-line)))
      (message "Word \"%s\" removed from dictionary." word)))
  :init
  (evil-define-key 'normal 'global
    (kbd "zg") #'my/save-word-to-dictionary
    (kbd "zw") #'my/remove-word-from-dictionary)
  :config
  (setq ispell-program-name (executable-find "hunspell")
        ispell-personal-dictionary (getenv "DICPATH")
        ispell-alternate-dictionary ispell-personal-dictionary
        ispell-dictionary "en_US"
        ispell-local-dictionary-alist
        '(("en_US"
           "[[:alpha:]]"                ; casechars
           "[^[:alpha:]]"               ; not-casechars
           "['’]"                       ; straight and curly apostrophe, for couldn't
           nil                          ; many-otherchars-p
           ("-d" "en_US")
           nil
           utf-8))))

(use-package flyspell
  :ensure nil
  :hook ((text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode)) ; comments and strings only
  :config
  (evil-define-key nil flyspell-mode-map
    (kbd "C-,") nil
    (kbd "C-M-i") nil)
  (evil-define-key 'insert flyspell-mode-map
    (kbd "C-l") #'flyspell-auto-correct-previous-word))
;; }}}

;;;; Config file types {{{
(use-package i3wm-config-mode
  :preface
  (defun my/no-auto-indent ()
    "Disable automatic indentation in this buffer."
    (setq-local indent-line-function (lambda () 'noindent)))
  :mode ("/sway/.*config.*/" "/sway/config\\'")
  :hook (i3wm-config-mode . my/no-auto-indent))

(use-package crontab-mode
  :mode "\\.cron\\'")
;; }}}

;; }}}

;;; Programming {{{
;;;; Tree-sitter {{{
;; Tree-sitter modes wherever Emacs has one (python-ts-mode, bash-ts-mode...).
;; Installing a grammar needs git and a C compiler.
(use-package treesit
  :ensure nil
  :custom
  (treesit-auto-install-grammar 'always)  ; fetch missing grammars without asking
  (treesit-enabled-modes t)               ; use the tree-sitter mode wherever one exists
  (treesit-font-lock-level 4))            ; highlight as much as the mode can

;; Text objects and motions from the syntax tree
(use-package evil-textobj-tree-sitter
  :ensure (:host github
                 :repo "meain/evil-textobj-tree-sitter"
                 :files (:defaults "queries" "treesit-queries"))
  :after evil
  :preface
  (defun my/next-function-start ()
    "Go to the start of the next function."
    (interactive)
    (evil-textobj-tree-sitter-goto-textobj "function.outer"))
  (defun my/prev-function-start ()
    "Go to the start of the previous function."
    (interactive)
    (evil-textobj-tree-sitter-goto-textobj "function.outer" t))
  (defun my/next-function-end ()
    "Go to the end of the next function."
    (interactive)
    (evil-textobj-tree-sitter-goto-textobj "function.outer" nil t))
  (defun my/prev-function-end ()
    "Go to the end of the previous function."
    (interactive)
    (evil-textobj-tree-sitter-goto-textobj "function.outer" t t))
  :config
  ;; Upstream maps bash-ts-mode to "sh", but the grammar is named "bash".
  (setf (alist-get 'bash-ts-mode
                   evil-textobj-tree-sitter-major-mode-language-alist)
        "bash")

  ;; Text objects: vaf, dif, yac, cia...
  ;; NOTE: c here replaces evil-nerd-commenter's comment text object (ic/ac)
  (define-key evil-outer-text-objects-map "f"
              (evil-textobj-tree-sitter-get-textobj "function.outer"))
  (define-key evil-inner-text-objects-map "f"
              (evil-textobj-tree-sitter-get-textobj "function.inner"))
  (define-key evil-outer-text-objects-map "c"
              (evil-textobj-tree-sitter-get-textobj "class.outer"))
  (define-key evil-inner-text-objects-map "c"
              (evil-textobj-tree-sitter-get-textobj "class.inner"))
  (define-key evil-outer-text-objects-map "a"
              (evil-textobj-tree-sitter-get-textobj "parameter.outer"))
  (define-key evil-inner-text-objects-map "a"
              (evil-textobj-tree-sitter-get-textobj "parameter.inner"))

  ;; ]f [f ]F [F: next/previous function, start/end
  (define-key evil-normal-state-map (kbd "]f") #'my/next-function-start)
  (define-key evil-normal-state-map (kbd "[f") #'my/prev-function-start)
  (define-key evil-normal-state-map (kbd "]F") #'my/next-function-end)
  (define-key evil-normal-state-map (kbd "[F") #'my/prev-function-end))
;; }}}

;;;; Projects {{{
(use-package project
  :ensure nil
  :custom
  ;; Also treat a folder with pyproject.toml as a project root (not only git repos)
  (project-vc-extra-root-markers '("pyproject.toml")))
;; }}}

;;;; Eglot (LSP) {{{
;; Newer versions than Emacs ships, for the newest Eglot
(use-package jsonrpc)
(use-package xref)

(use-package eglot
  :preface
  (defun my/eglot-format-on-save ()
    "Format with Eglot before saving, unless apheleia formats this buffer."
    (when (and (fboundp 'eglot-managed-p) (eglot-managed-p) ; Eglot may not be loaded yet
               (eglot-server-capable :documentFormattingProvider)
               (not (and (bound-and-true-p apheleia-mode)
                         (fboundp 'apheleia--get-formatters)
                         (apheleia--get-formatters))))
      (eglot-format-buffer)))

  (defun my/eglot-broad-root-p (server)
    "Non-nil if SERVER's project root is $HOME or a parent of it."
    (file-in-directory-p "~/" (project-root (eglot--project server))))

  (defun my/eglot-prune-locals (symbols)
    "Remove children of functions, methods and constructors from SYMBOLS."
    (mapcar (lambda (s)
              (plist-put (copy-sequence s) :children
                         ;; LSP kinds: 6 method, 9 constructor, 12 function
                         (unless (memq (plist-get s :kind) '(6 9 12))
                           (my/eglot-prune-locals (plist-get s :children)))))
            symbols))

  (defun my/eglot-prune-locals-args (args)
    "Prune local symbols from the symbol list in ARGS, for imenu."
    (list (my/eglot-prune-locals (car args))))

  ;; Each language block adds a function returning its server's settings
  (defvar my/eglot-workspace-config-functions nil
    "Functions that return settings for `eglot-workspace-configuration'.
Each takes the server. Language blocks add theirs with `add-hook'.")

  (defun my/eglot-workspace-config (server)
    "Join the settings of all `my/eglot-workspace-config-functions'."
    (apply #'append (mapcar (lambda (fn) (funcall fn server))
                            my/eglot-workspace-config-functions)))

  :hook (before-save . my/eglot-format-on-save)
  :custom
  (eglot-sync-connect nil)              ; don't block while the server starts
  (eglot-max-file-watches nil)
  (eglot-watch-files-outside-project-root nil)
  ;; Don't log server messages; set :size to 2000000 to debug with M-x eglot-events-buffer
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-ignored-server-capabilities '(:documentOnTypeFormattingProvider))
  (eglot-autoshutdown t)                ; stop the server when its last buffer is killed
  (eglot-extend-to-xref t)              ; also in non-project files you jump to
  :init
  ;; eldoc-box shows the documentation instead (K, and while inserting)
  (remove-hook 'eldoc-display-functions 'eldoc-display-in-echo-area)
  (setq-default eglot-workspace-configuration #'my/eglot-workspace-config)
  :config
  (custom-set-faces
   '(eglot-highlight-symbol-face
     ((t (:inherit highlight :underline unspecified :weight unspecified)))))
  (add-to-list 'eglot-stay-out-of 'flymake) ; Flycheck reports instead

  ;; Don't let Eglot watch, or basedpyright index, the whole home directory
  (cl-defmethod eglot-register-capability :around
    (server (_method (eql workspace/didChangeWatchedFiles)) _id &rest _params)
    (if (my/eglot-broad-root-p server)
        (list t "OK")
      (cl-call-next-method)))
  (cl-defmethod eglot-workspace-folders :around (server)
    (if (my/eglot-broad-root-p server)
        []
      (cl-call-next-method)))

  (setq refactor-indicator "💡"
        refactor-indications '(eldoc-hint nearby)
        )

  ;; Only top-level symbols in imenu, not each function's locals
  (advice-add 'eglot--imenu-DocumentSymbol :filter-args #'my/eglot-prune-locals-args)

  (with-eval-after-load 'doom-modeline
    (setq doom-modeline-eglot-mode-line-format
          (remq 'eglot-mode-line-progress doom-modeline-eglot-mode-line-format))))

;; Documentation in a child frame: K in normal state, and while inserting
(use-package eldoc-box
  :preface
  (defun my/eldoc-box-insert-on ()
    "Show documentation while inserting."
    (eldoc-box-hover-at-point-mode 1))

  (defun my/eldoc-box-insert-off ()
    "Stop showing documentation after inserting."
    (eldoc-box-hover-at-point-mode -1))

  (defun my/eglot-evil-keys ()
    "Set up K and the insert-state documentation in Eglot buffers."
    (evil-local-set-key 'normal (kbd "K") #'eldoc-box-help-at-point)
    (add-hook 'evil-insert-state-entry-hook #'my/eldoc-box-insert-on nil t)
    (add-hook 'evil-insert-state-exit-hook #'my/eldoc-box-insert-off nil t))
  :hook (eglot-managed-mode . my/eglot-evil-keys)
  :custom
  (eldoc-box-max-pixel-width 800)
  (eldoc-box-max-pixel-height 600)
  (eldoc-box-hover-display-frame-above-point t)
  (eldoc-idle-delay 0.75))

;; eldoc-box uses it to highlight the documentation
(use-package markdown-mode
  :defer t)

;; Highlight the symbol at point, where Eglot can't
(use-package idle-highlight-mode
  :preface
  (defun my/idle-highlight-unless-eglot ()
    "Use `idle-highlight-mode' only when Eglot can't highlight."
    (idle-highlight-mode
     (if (and (eglot-managed-p)
              (eglot-server-capable :documentHighlightProvider))
         -1
       1)))
  :hook ((prog-mode . idle-highlight-mode)
         (eglot-managed-mode . my/idle-highlight-unless-eglot))
  :custom (idle-highlight-idle-time 0.75)
  :config
  (set-face-attribute 'idle-highlight nil
                      :inherit 'highlight
                      :foreground 'unspecified
                      :background 'unspecified
                      :underline 'unspecified
                      :weight 'unspecified))

;; Highlighting pairs such as if/else
(use-package keyword-match
  :ensure nil
  :config (global-keyword-match-mode 1))

;; Insert a docstring template for the function at point; your own file
(use-package docgen
  :ensure nil
  :after yasnippet
  :bind (("C-c d" . docgen)
         ("C-c D" . docgen-file)))
;; }}}

;;;; Python {{{
;; Python scripts run with "#!/usr/bin/env -S uv run --script" open in Python mode
(use-package python
  :ensure nil
  :preface
  ;; basedpyright checks open files only, or the whole project
  (defvar my/eglot-workspace-diagnostics nil
    "Non-nil means basedpyright checks the whole project.")

  (defun my/eglot-python-config (&optional _server)
    "Return the basedpyright settings."
    `(:basedpyright
      (:analysis
       (:typeCheckingMode "standard"
                          :diagnosticMode ,(if my/eglot-workspace-diagnostics "workspace" "openFilesOnly")
                          :diagnosticSeverityOverrides (:reportUnusedImport "none"
                                                                            :reportUnusedVariable "none")))))

  (defun my/eglot-toggle-workspace-diagnostics ()
    "Switch basedpyright between checking open files and the whole project."
    (interactive)
    (setq my/eglot-workspace-diagnostics (not my/eglot-workspace-diagnostics))
    (eglot-signal-didChangeConfiguration (eglot-current-server))
    (message "basedpyright checks %s"
             (if my/eglot-workspace-diagnostics "the whole project" "open files only")))

  (defun my/eglot-add-parens (capf)
    "Wrap CAPF's exit function to insert parens after Python callables."
    (if (not (and (consp capf) (derived-mode-p 'python-base-mode)))
        capf
      (let* ((plist (nthcdr 3 capf))
             (exit (plist-get plist :exit-function))
             (kind-fn (plist-get plist :company-kind)))
        (append
         (list (nth 0 capf) (nth 1 capf) (nth 2 capf)
               :exit-function
               (lambda (cand status)
                 (let ((kind (and kind-fn (funcall kind-fn cand))))
                   (when exit (funcall exit cand status))
                   (when (and (eq status 'finished)
                              (memq kind '(function method))
                              (not (eq (char-after) ?\())
                              (not (memq (char-before) '(?\( ?\))))
                              (not (save-excursion
                                     (beginning-of-line)
                                     (looking-at-p
                                      "\\s-*\\(from\\|import\\)\\_>"))))
                     (insert "()")
                     (backward-char)))))
         plist))))

  ;; basedpyright's semantic tokens override python-ts-mode's colours
  ;; (`import' looks the same as module names), so turn them off
  (defun my/python-no-semantic-tokens ()
    "Turn off Eglot's semantic token highlighting in Python buffers."
    (when (derived-mode-p 'python-base-mode)
      (eglot-semantic-tokens-mode -1)))
  :hook (((python-mode python-ts-mode) . eglot-ensure)
         (eglot-managed-mode . my/python-no-semantic-tokens))
  :init
  (add-to-list 'interpreter-mode-alist '("uv" . python-mode))
  (add-hook 'my/eglot-workspace-config-functions #'my/eglot-python-config)
  (add-to-list 'auto-mode-alist '("/uv\\.lock\\'" . toml-ts-mode))
  (with-eval-after-load 'eglot
    (advice-add 'eglot-completion-at-point :filter-return #'my/eglot-add-parens)

    ;; Python: basedpyright and ruff together, through rass
    ;; (for basedpyright alone: ("basedpyright-langserver" "--stdio"))
    (add-to-list 'eglot-server-programs
                 '((python-mode python-ts-mode)
                   . ("rass" "--" "basedpyright-langserver" "--stdio"
                      "--" "ruff" "server"
                      :initializationOptions
                      (:settings (:fixAll :json-false
                                          :organizeImports :json-false
                                          :lint (:ignore ["F821"])))))))
  ;; Sort imports, then format, both with Ruff (apheleia's default is Black)
  (with-eval-after-load 'apheleia
    (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff)
          (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff))))
;; }}}

;;;; Shell scripts {{{
(use-package sh-script
  :ensure nil
  :custom
  (sh-basic-offset 2)
  (sh-indentation 2)
  :preface
  (defun my/sh-setup ()
    "Indent with spaces, as wide as `sh-basic-offset'."
    ;; Eglot sends `tab-width' to the server, and shfmt indents by it
    (setq-local indent-tabs-mode nil
                tab-width sh-basic-offset))

  ;; Completion with Eglot: environment variables after $, and arguments
  ;; (subcommands, options...) from Bash's own completion
  (defun my/sh-env-capf ()
    "Complete environment variables after $ or ${."
    ;; Use the same bounds as Eglot, or Cape can't merge the two
    (let* ((bounds (or (bounds-of-thing-at-point 'symbol)
                       (cons (point) (point))))
           (beg (car bounds)))
      (when (save-excursion
              (goto-char beg)
              (skip-chars-backward "{#!")
              (eq (char-before) ?$))
        (list beg (cdr bounds)
              (delete-dups
               (delq nil
                     (mapcar (lambda (entry)
                               (when (string-match "\\`\\([[:alpha:]_][[:alnum:]_]*\\)=" entry)
                                 (propertize (match-string 1 entry) 'my/sh-env t)))
                             process-environment)))
              :exclusive 'no
              :annotation-function (lambda (_) " Env")
              :company-kind (lambda (_) 'constant)))))

  (defun my/sh-command-start ()
    "Return the position where the shell command at point starts."
    (save-excursion
      (let ((end (point)))
        (skip-chars-backward "^;&|({`\n")
        (skip-chars-forward " \t" end)
        ;; Skip keywords and VAR=value prefixes
        (while (and (looking-at
                     (rx (or "if" "then" "elif" "else" "while" "until" "do" "time" "!"
                             (seq (any alpha "_") (* (any alnum "_")) "="
                                  (* (not (any " \t\n")))))
                         (+ (any " \t"))))
                    (<= (match-end 0) end))
          (goto-char (match-end 0)))
        (point))))

  (defun my/sh-argument-capf ()
    "Complete subcommands, options and other arguments using Bash."
    (let ((start (my/sh-command-start))
          (beg (save-excursion (skip-chars-backward "^ \t\n") (point))))
      (when (and (> beg start)
                 (not (nth 8 (syntax-ppss)))   ; not in a string or comment
                 (not (string-search "$" (buffer-substring-no-properties
                                          beg (point))))
                 (require 'bash-completion nil t))
        (let* ((bash-completion-use-separate-processes t)
               (process (bash-completion--get-process))
               (comp (bash-completion--parse
                      start (point) (process-get process 'wordbreaks))))
          (bash-completion--customize process comp)
          (list (bash-completion--stub-start comp) (point)
                (bash-completion--completion-table-with-cache comp process)
                :exclusive 'no)))))

  (defun my/sh-eglot-env-capf ()
    "Arguments from Bash first, otherwise Eglot merged with env variables."
    (cape-wrap-choose
     #'my/sh-argument-capf
     (cape-capf-super #'eglot-completion-at-point #'my/sh-env-capf)))

  ;; Sorting: the script's variables first, then environment variables

  (defun my/sh-sort-env-last (cands)
    "Sort CANDS as usual, but put environment variables last.
Drop environment variables that the script also defines."
    (let* ((sort-fn (or (default-value 'corfu-sort-override-function)
                        corfu-sort-function
                        #'identity))
           (envp (lambda (c) (get-text-property 0 'my/sh-env c)))
           (sorted (funcall sort-fn cands))
           (vars (seq-remove envp sorted))
           (env (seq-filter envp sorted)))
      (append vars
              (seq-remove (lambda (c) (member c vars)) env))))

  (defun my/sh-setup-capf ()
    "Use the shell completion above in shell buffers managed by Eglot."
    (when (derived-mode-p 'sh-base-mode)
      (if (eglot-managed-p)
          (progn
            (add-hook 'completion-at-point-functions #'my/sh-eglot-env-capf -10 t)
            (setq-local corfu-sort-override-function #'my/sh-sort-env-last))
        (remove-hook 'completion-at-point-functions #'my/sh-eglot-env-capf t)
        (kill-local-variable 'corfu-sort-override-function))))

  (defun my/eglot-bash-config (_server)
    "Settings for bash-language-server."
    '(:bashIde
      (:shellcheckArguments
       ["--enable=check-unassigned-uppercase,deprecate-which,add-default-case,avoid-nullary-conditions"]
       :includeAllWorkspaceSymbols t
       :shfmt (:caseIndent t
                           :spaceRedirects t))))

  (defun my/bash-eglot-ensure ()
    "Start Eglot for sh/bash, but not zsh, fish, etc."
    (when (or (derived-mode-p 'bash-ts-mode)
              (memq sh-shell '(sh bash)))
      (eglot-ensure)))
  :hook ((sh-base-mode . my/sh-setup)
         (sh-base-mode . my/bash-eglot-ensure)
         (eglot-managed-mode . my/sh-setup-capf))
  :init
  (add-hook 'my/eglot-workspace-config-functions #'my/eglot-bash-config))

;; Used by `my/sh-argument-capf'
(use-package bash-completion
  :defer t)
;; }}}

;;;; Diagnostics and formatting {{{
(use-package flycheck
  :demand t                             ; :bind would otherwise delay it to M-n
  :preface
  ;; M-n and M-p scroll the documentation when it's shown, else go to errors
  (defun my/eldoc-box-open-p ()
    "Non-nil if eldoc-box is showing documentation."
    (and (fboundp 'eldoc-box--frame-visible-p)
         (eldoc-box--frame-visible-p)))

  (defun my/scroll-or-next-error ()
    "Scroll the documentation down, or go to the next error."
    (interactive)
    (cond ((my/eldoc-box-open-p) (call-interactively #'eldoc-box-scroll-up))
          ((bound-and-true-p flycheck-mode)
           (call-interactively #'flycheck-next-error))))

  (defun my/scroll-or-previous-error ()
    "Scroll the documentation up, or go to the previous error."
    (interactive)
    (cond ((my/eldoc-box-open-p) (call-interactively #'eldoc-box-scroll-down))
          ((bound-and-true-p flycheck-mode)
           (call-interactively #'flycheck-previous-error))))
  :bind (("M-n" . my/scroll-or-next-error)
         ("M-p" . my/scroll-or-previous-error))
  :custom
  (flycheck-mode-line-scope 'project)   ; project-wide counts in the mode line
  (flycheck-navigation-scope 'project)
  :config
  (global-flycheck-lsp-mode 1)          ; Flycheck's own LSP client, for lint servers
  (global-flycheck-eglot-mode 1))       ; Eglot's diagnostics, and only those

(use-package consult-flycheck
  :after (consult flycheck))

;; Format on save in every language apheleia has a formatter for
(use-package apheleia
  :config (apheleia-global-mode 1))
;; }}}

;;;; Navigation {{{
;; Go to a definition by searching, where no language server knows it
(use-package dumb-jump
  :custom (dumb-jump-prefer-searcher 'rg)
  :init
  ;; Global, so tried after the buffer's own backends (Eglot's)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

;; Your own file
(use-package symbol-tree
  :ensure nil
  :bind ("M-g s" . my/symbol-tree))

;; TODO, FIXME... highlighted; ]t and [t go to the next and previous one
(use-package hl-todo
  :custom
  (hl-todo-keyword-delimiters 'word)    ; needed by consult-todo-project and -dir
  (hl-todo-wrap-movement t)
  (hl-todo-keyword-faces
   '(("TODO"  . warning)
     ("FIXME" . error)
     ("BUG"   . error)
     ("HACK"  . font-lock-constant-face)
     ("NOTE"  . success)))
  :config
  (global-hl-todo-mode 1)
  (define-key evil-normal-state-map (kbd "]t") #'hl-todo-next)
  (define-key evil-normal-state-map (kbd "[t") #'hl-todo-previous))

(use-package consult-todo
  :bind (("C-c t t" . consult-todo)          ; current buffer
         ("C-c t a" . consult-todo-all)      ; all open buffers
         ("C-c t p" . consult-todo-project)  ; current project
         ("C-c t d" . consult-todo-dir)      ; current directory (C-u to choose)
         ("C-c t i" . hl-todo-insert))
  :custom
  (consult-todo-only-comment t)              ; buffer searches only
  (consult-todo-narrow
   '((?t . "TODO")
     (?f . "FIXME")
     (?b . "BUG")
     (?h . "HACK")
     (?n . "NOTE"))))
;; }}}

;;;; Running files {{{
;; Watch a file: M-x my/watch-file-mode runs it now and after every save,
;; with the output in another frame (a new terminal in terminal Emacs)
(use-package compile
  :ensure nil
  :preface
  (defun my/sway-no-focus-watch ()
    "Tell Sway not to focus new windows titled \"watch\".
Does nothing outside Sway, where swaymsg would fail or be missing."
    (when (and (getenv "SWAYSOCK") (executable-find "swaymsg"))
      (unless (eq 0 (call-process "swaymsg" nil nil nil
                                  "no_focus [title=\"^watch$\"]"))
        (message "swaymsg failed to set the no_focus rule"))))

  (defun my/watch-ensure-server ()
    "Make sure this Emacs is running a server."
    (require 'server)
    (unless server-process
      (when (server-running-p)          ; the name belongs to another Emacs
        (setq server-name (format "emacs-%d" (emacs-pid))))
      (server-start)))

  (defun my/display-watch-buffer (buffer alist)
    "Show BUFFER in a new frame, or a new terminal in terminal Emacs."
    (if (display-graphic-p)
        (display-buffer-pop-up-frame buffer alist)
      (my/watch-ensure-server)
      (call-process (or (getenv "TERMINAL") (user-error "$TERMINAL is not set"))
                    nil 0 nil
                    "--detach" "--title" "watch"
                    "emacsclient" "-nw" "-s" server-name
                    "--eval" (format "(switch-to-buffer %S)"
                                     (buffer-name buffer)))
      'fail))                           ; tells Emacs not to show it in this frame

  (defun my/watch-file--run ()
    "Run the current file in a compilation buffer in another frame."
    ;; Loaded first, so the `let' below binds the real `compilation-always-kill'
    (require 'compile)
    (let* ((file (buffer-file-name))
           (default-directory (file-name-directory file))
           (buf-name (format "*watch: %s*" (file-name-nondirectory file)))
           (compilation-always-kill t))   ; restart if still running
      ;; Only needed when a new window is about to open
      (unless (get-buffer-window buf-name t)
        (my/sway-no-focus-watch))
      (compilation-start (shell-quote-argument (file-local-name file))
                         nil
                         (lambda (_mode) buf-name))))

  (define-minor-mode my/watch-file-mode
    "Run the current file now and after every save."
    :lighter " Watch"
    (if my/watch-file-mode
        (let ((file (buffer-file-name)))
          (unless file
            (setq my/watch-file-mode nil)
            (user-error "Buffer is not visiting a file"))
          (set-file-modes file (file-modes-symbolic-to-number
                                "+x" (file-modes file)))
          (add-hook 'after-save-hook #'my/watch-file--run nil t)
          (my/watch-file--run))
      (remove-hook 'after-save-hook #'my/watch-file--run t)))
  :init
  ;; Replaces any earlier version of the rule, so reloading init is safe
  (setf (alist-get "\\`\\*watch: " display-buffer-alist nil nil #'equal)
        '((display-buffer-reuse-window my/display-watch-buffer)
          (reusable-frames . t)
          (inhibit-switch-frame . t)
          (pop-up-frame-parameters . ((name . "watch")
                                      (width . 90)
                                      (height . 30)))))
  :hook (compilation-filter . ansi-color-compilation-filter))

;; Terminal, and running code from a buffer in it with gz
(use-package ghostel
  :commands (ghostel ghostel-create ghostel-project)
  :custom
  (ghostel-module-directory (no-littering-expand-var-file-name "ghostel/"))
  :preface
  (defvar my/ghostel-display
    '(display-buffer-in-side-window (side . right) (window-width . 0.4))
    "Where the terminal for sent code is shown.")

  (defvar-local my/ghostel-target nil
    "Terminal buffer that code from this buffer is sent to.")

  (defun my/ghostel-target ()
    "Return this buffer's terminal, starting one if needed, and show it."
    (unless (and (buffer-live-p my/ghostel-target)
                 (process-live-p (get-buffer-process my/ghostel-target)))
      (setq my/ghostel-target
            (save-selected-window
              (ghostel-create (format "*ghostel: %s*" (buffer-name))
                              my/ghostel-display)))
      ;; Wait (at most 3 seconds) for the shell's first prompt
      (with-timeout (3)
        (while (with-current-buffer my/ghostel-target
                 (string-blank-p (buffer-string)))
          (accept-process-output nil 0.05))))
    (unless (get-buffer-window my/ghostel-target t)
      (display-buffer my/ghostel-target my/ghostel-display))
    my/ghostel-target)

  (defun my/ghostel-send (beg end)
    "Run the code between BEG and END in this buffer's terminal."
    (interactive "r")
    (let ((code (string-trim (buffer-substring-no-properties beg end)
                             "\n+" "[ \t\n]+")))
      (unless (string-empty-p code)
        (with-current-buffer (my/ghostel-target)
          (ghostel-paste-string code)
          (ghostel-send-key "return")))))
  :init
  (evil-define-operator my/evil-ghostel-send (beg end)
    "Run the text from BEG to END in this buffer's terminal."
    :move-point nil
    (my/ghostel-send beg end))
  (evil-define-key '(normal visual) 'global
    (kbd "gz") #'my/evil-ghostel-send))

(use-package evil-ghostel
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode))
;; }}}

;;;; Config files {{{
;; sxhkd and swhkd hotkey files
(use-package sxhkdrc-mode
  :mode "s[xw]hkdrc")

;; kitty.conf and the other files in kitty's folder
(use-package dotfile-modes
  :ensure nil)

;; }}}
;; }}}

;;; Git {{{
(use-package vc
  :ensure nil
  :defer t
  :custom (vc-follow-symlinks t))       ; visit the real file behind a symlink

(use-package magit
  :commands (magit-file-stage magit-file-unstage)
  :custom
  (magit-format-file-function #'magit-format-file-nerd-icons)
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-repository-directories
   (when-let* ((dir (getenv "DOTFILES_DIR"))) (list (cons dir 0))))
  (evil-collection-magit-use-y-for-yank t)
  (evil-collection-magit-want-horizontal-movement t)
  :preface
  (defun my/magit-open-in-editor (file)
    "Open FILE, by default the one at point, in $EDITOR_GUI."
    (interactive (list (magit-file-at-point t t)))
    (start-process-shell-command
     "editor" nil (concat (getenv "EDITOR_GUI") " " (shell-quote-argument file))))

  (defun my/magit-synced ()
    "Align the current repo's HEAD with origin, without touching files, then open Magit."
    (interactive)
    (require 'magit)
    (let ((default-directory (or (locate-dominating-file default-directory ".git")
                                 (user-error "Not inside a git repo"))))
      (call-process "git" nil nil nil "fetch" "-q" "origin")
      (call-process "git" nil nil nil "reset" "-q" "origin/main")
      (magit-status-setup-buffer default-directory)))
  :config
  (setenv "PINENTRY_USER_DATA" "gnome") ; use the graphical pinentry
  (evil-define-key 'normal magit-status-mode-map
    (kbd "?") #'evil-search-backward
    (kbd "<return>") #'my/magit-open-in-editor))

;; Changed lines in the margin
(use-package git-gutter
  :custom
  (git-gutter:update-interval 2)
  (git-gutter:visual-line t)
  (git-gutter:window-width 1)
  :hook ((prog-mode conf-mode) . git-gutter-mode)
  :commands (git-gutter:previous-hunk git-gutter:next-hunk git-gutter:popup-hunk
                                      git-gutter:stage-hunk git-gutter:revert-hunk)
  :init
  (evil-collection-define-key 'normal 'global-map
    (kbd "[g") #'git-gutter:previous-hunk
    (kbd "]g") #'git-gutter:next-hunk))

;; Step through the history of a file
(use-package git-timemachine
  :defer t
  :config
  (evil-define-minor-mode-key 'normal 'git-timemachine-mode
    (kbd "C-n") #'git-timemachine-show-next-revision
    (kbd "C-p") #'git-timemachine-show-previous-revision))

(use-package browse-at-remote
  :defer t)

;; .gitconfig, .gitignore and .gitattributes
(use-package git-modes)

;; Browse and stage the changed hunks of the repository, with a preview
(use-package helm-hunks
  :defer t
  ;; setq, not :custom: it's a plain variable, which :custom can't set before loading
  :init (setq helm-hunks-preview-diffs t))

;; Only for helm-hunks; everything else uses Vertico
(use-package helm
  :defer t
  :custom (helm-follow-mode-persistent t)
  :preface
  (defun my/helm-selection-keep-colors (&rest _)
    "Show the selected candidate in bold, keeping its colours."
    (when (facep 'helm-selection)
      (set-face-attribute 'helm-selection nil
                          :foreground 'unspecified :background 'unspecified
                          :distant-foreground 'unspecified :inherit 'unspecified
                          :inverse-video 'unspecified
                          :weight 'bold :underline nil :extend nil)))
  :config
  ;; In terminals, keys like the arrows start with M-[. An empty prefix map
  ;; makes Emacs wait for the rest of the sequence while Helm is open,
  ;; instead of running Helm's M-[ binding.
  (defvar my/helm-esc-bracket-map
    (let ((map (make-sparse-keymap)))
      (define-key map (kbd "M-[") (make-sparse-keymap))
      map)
    "Keymap that keeps M-[ a prefix while Helm is open.")
  (add-to-list 'emulation-mode-map-alists
               `((helm-alive-p . ,my/helm-esc-bracket-map)))

  (my/helm-selection-keep-colors)
  (add-hook 'enable-theme-functions #'my/helm-selection-keep-colors)) ; after a theme change
;; }}}

;;; LaTeX {{{
(use-package tex
  :ensure auctex
  :defer t
  :custom
  (TeX-PDF-mode t)
  (TeX-source-correlate-start-server t)
  (TeX-output-dir "./tex_output")
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-electric-escape nil)
  (TeX-error-overview-open-after-TeX-run nil)
  (LaTeX-command "latex -synctex=1")
  :hook ((LaTeX-mode . TeX-source-correlate-mode)
         (LaTeX-mode . prettify-symbols-mode))
  :config
  ;; Zathura, with inverse search back to this Emacs server
  (add-to-list 'TeX-expand-list '("%sn" (lambda () server-name)))
  (add-to-list 'TeX-view-program-list
               '("Zathura"
                 ("zathura %o"
                  (mode-io-correlate " --synctex-forward %n:0:\"%b\" -x \"emacsclient --socket-name=%sn +%{line} %{input}\""))
                 "zathura"))
  (add-to-list 'TeX-view-program-selection '(output-pdf "Zathura")))

;; Math templates and environments. C-j expands or moves to the next field.
(use-package cdlatex
  :hook ((LaTeX-mode . turn-on-cdlatex)
         (org-mode . org-cdlatex-mode))
  :custom
  (cdlatex-math-symbol-alist
   '((?2 ("^2" "\\sqrt{?}" ""))
     (?3 ("^3" "\\sqrt[3]{?}" ""))
     (?F ("\\Phi"))
     (?. ("\\cdot" "\\dots"))
     (?: ("\\vdots" "\\ddots"))
     (?* ("\\times" "\\star" "\\ast"))))
  (cdlatex-math-modify-alist
   '((?b "\\bm" "\\textbf" t nil nil)
     (?B "\\mathbb" nil t nil)))
  :preface
  (defun my/org-math-p-before-dollar (orig-fun &rest args)
    "Say point is in math if it is before a $, else call ORIG-FUN with ARGS.
Hide `this-command', for which Org would always claim to be in math, so
that `cdlatex-math-symbol' inserts the $$ itself."
    (or (eq (following-char) ?$)
        (let ((this-command 'ignore))
          (apply orig-fun args))))
  :init
  (with-eval-after-load 'org-cdlatex
    (evil-define-key 'insert org-cdlatex-mode-map (kbd "C-j") #'cdlatex-tab)
    (advice-add 'org--math-p :around #'my/org-math-p-before-dollar)))

;; Snippets that expand as you type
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
    "qq" (lambda () (interactive) (laas-wrap-previous-object "sqrt"))))

;; Text objects and toggles for math and environments
(use-package evil-tex
  :hook ((LaTeX-mode . evil-tex-mode)
         (org-mode . evil-tex-mode))
  :config (evil-tex-bind-to-cdlatex-accents-map '(("b" . "bm") ("t" . "text"))))
;; }}}

;;; Markdown {{{
;; Built into Emacs 31. Its menu is markdown-hydra, under Menus.
(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
  :preface
  (defconst my/markdown-ts-heading-re "^ \\{0,3\\}\\(#\\{1,6\\}\\)\\(?:[ \t]\\|$\\)"
    "An ATX heading; group 1 is its # signs.")

  (defun my/markdown-ts-heading-p ()
    "Return non-nil if the last match is a heading, not a comment in code."
    (save-match-data
      (string-prefix-p "atx_h" (treesit-node-type
                                (treesit-node-at (match-beginning 1) 'markdown)))))

  (defun my/markdown-ts-outline-search (&optional bound move backward looking-at)
    "Find headings at every level, for `outline-search-function'."
    (if looking-at
        (and (looking-at my/markdown-ts-heading-re) (my/markdown-ts-heading-p))
      (let ((start (point)) found)
        (while (and (not found)
                    (if backward
                        (re-search-backward my/markdown-ts-heading-re bound t)
                      (re-search-forward my/markdown-ts-heading-re bound t)))
          (setq found (my/markdown-ts-heading-p)))
        (unless found
          (goto-char (if move (or bound (if backward (point-min) (point-max))) start)))
        found)))

  (defun my/markdown-ts-outline-level ()
    "Return the number of # signs in the heading at point."
    (save-excursion
      (beginning-of-line)
      (if (looking-at my/markdown-ts-heading-re)
          (- (match-end 1) (match-beginning 1))
        1)))

  (defun my/markdown-ts-tab ()
    "Go to the next cell in a table, else fold or unfold the heading."
    (interactive)
    (call-interactively (if (bound-and-true-p markdown-ts-in-table-mode)
                            #'markdown-ts-table-next-cell
                          #'markdown-ts-outline-cycle)))

  (defun my/markdown-ts-setup ()
    "Set up heading search and Evil keys for Markdown."
    (setq-local outline-search-function #'my/markdown-ts-outline-search
                outline-level #'my/markdown-ts-outline-level)
    (dolist (state '(normal visual))
      (evil-local-set-key state (kbd "M-h") #'markdown-ts-promote)
      (evil-local-set-key state (kbd "M-l") #'markdown-ts-demote))
    (evil-local-set-key 'normal (kbd "<tab>") #'my/markdown-ts-tab)
    (dolist (state '(normal insert))
      (evil-local-set-key state (kbd "C-<tab>") #'outline-cycle-buffer)))

  (defun my/markdown-ts-show-images ()
    "Draw images when a file opens; Emacs 31.1 only does so on toggling."
    (when markdown-ts-inline-images
      (treesit-font-lock-recompute-features '(image-preview))))

  (defun my/markdown-ts-keep-heading-marks (function &rest args)
    "Show the # of headings even when other markup is hidden."
    (let ((markdown-ts-hide-markup nil))
      (apply function args)))
  :hook ((markdown-ts-mode . markdown-ts-toggle-hide-markup) ; hide markup at first
         (markdown-ts-mode . my/markdown-ts-show-images)
         (markdown-ts-mode . my/markdown-ts-setup)
         (markdown-ts-mode . markdown-ts-html-images-mode)
         (markdown-ts-mode . markdown-ts-kitty-images-mode))
  :custom
  (markdown-ts-inline-images t)
  (markdown-ts-image-max-width 400)     ; for images without a width
  :custom-face
  (markdown-ts-heading-1 ((t (:inherit outline-1 :weight bold :height 1.6))))
  (markdown-ts-heading-2 ((t (:inherit outline-2 :weight bold :height 1.4))))
  (markdown-ts-heading-3 ((t (:inherit outline-3 :weight bold :height 1.2))))
  (markdown-ts-heading-4 ((t (:inherit outline-4 :weight bold :height 1.1))))
  (markdown-ts-heading-5 ((t (:inherit outline-5 :weight bold))))
  (markdown-ts-heading-6 ((t (:inherit outline-6 :weight normal))))
  :init
  (autoload 'markdown-ts-html-images-mode "markdown-ts-html-images" nil t)
  (autoload 'markdown-ts-kitty-images-mode "markdown-ts-kitty-images" nil t)
  (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
  :config
  (require 'markdown-ts-mode-x)         ; table of contents, export
  (require 'md-live-preview)
  ;; markdown and markdown-inline, plus html, yaml and toml for embedded code
  (markdown-ts-mode-install-parsers t)
  (advice-add 'markdown-ts--fontify-atx-delimiter :around
              #'my/markdown-ts-keep-heading-marks))
;; Draws formulas; markdown-ts-appear uses it
(use-package mathjax
  :ensure (:host github :repo "astoff/mathjax.el")
  :defer t)

;; Formulas drawn with MathJax (needs node)
(use-package markdown-ts-appear
  :ensure (:host github :repo "Thysrael/markdown-ts-appear")
  :preface
  (defun my/mathjax-ready-p ()
    "Return non-nil if MathJax can run, building its bundle if needed."
    (when-let* (((executable-find "node"))
                (library (locate-library "mathjax.el")))
      (let ((source (expand-file-name
                     "math2svg.js" (file-name-directory (file-truename library))))
            (bundle (expand-file-name
                     "math2svg.js" (file-name-directory library))))
        (unless (file-exists-p source)
          (message "Building MathJax, only needed once...")
          (let ((default-directory (file-name-directory source)))
            (ignore-errors
              (call-process "make" nil "*mathjax-build*" nil "elpa"))))
        (when (and (file-exists-p source) (not (file-exists-p bundle)))
          (make-symbolic-link source bundle t))
        (file-exists-p bundle))))

  (defun my/markdown-math-edit-p (&rest _)
    "Return nil in the evil states for moving around."
    (not (memq (bound-and-true-p evil-state) '(normal visual motion))))

  (defun my/markdown-math ()
    "Render the formulas in this Markdown buffer."
    (when (my/mathjax-ready-p)
      (require 'markdown-ts-appear-mathjax)
      (markdown-ts-appear-mathjax-mode 1)))

  (defun my/markdown-math-toggle ()
    "Switch between drawn formulas and their source in this buffer."
    (interactive)
    (if (bound-and-true-p markdown-ts-appear-mathjax-mode)
        (markdown-ts-appear-mathjax-mode -1)
      (my/markdown-math)))

  (defun my/markdown-toggle-rendering ()
    "Toggle hidden markup, and show images and formulas only with it.
Keeps the three in step, even if one was toggled on its own before."
    (interactive)
    (markdown-ts-toggle-hide-markup)
    (let ((on markdown-ts-hide-markup))
      (unless (eq (and markdown-ts-inline-images t) on)
        (markdown-ts-toggle-inline-images))
      (cond (on (my/markdown-math))
            ((bound-and-true-p markdown-ts-appear-mathjax-mode)
             (markdown-ts-appear-mathjax-mode -1)))))
  :hook (markdown-ts-mode . my/markdown-math)
  :init
  ;; Show the source of a formula only while inserting, not on hover. In
  ;; :init, because loading the MathJax part doesn't run this block's :config.
  (with-eval-after-load 'markdown-ts-appear-mathjax
    (advice-add 'markdown-ts-appear-mathjax--editing-p
                :after-while #'my/markdown-math-edit-p)))
;; }}}

;;; Org {{{
;;;; General {{{
(use-package org
  :ensure nil
  :defer t
  :custom
  (org-directory my/notes-dir)
  (org-default-notes-file (expand-file-name "capture.org" my/notes-dir))
  (org-startup-folded t)
  (org-link-keep-stored-after-insertion t)
  (org-cycle-include-plain-lists 'integrate) ; keep items folded when cycling
  (org-cycle-separator-lines -1)        ; no empty lines needed to fold subtrees
  (org-enforce-todo-dependencies t)
  (org-use-tag-inheritance nil)         ; #+filetags: would tag every heading
  ;; Appearance
  (org-ellipsis " ▾")
  (org-hide-emphasis-markers t)
  (org-hidden-keywords '(title))
  (org-pretty-entities t)               ; \alpha -> α
  (org-pretty-entities-include-sub-superscripts nil)
  :preface
  (defun my/org-mode-setup ()
    (org-indent-mode 1)
    (auto-fill-mode 1)
    (display-line-numbers-mode 0))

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
  :hook (org-mode . my/org-mode-setup)
  :config
  (require 'ol-man)                     ; man: links
  (add-hook 'org-tab-first-hook #'my/org-indent-maybe-h)
  (keymap-set org-mode-map "C-x n t" #'org-toggle-narrow-to-subtree)
  ;; Save all files after 5 idle minutes
  (run-with-idle-timer (* 5 60) t #'save-some-buffers t))

;; `custom-set-faces', because the theme overrides :custom-face.
;; These also stay when the theme changes.
(use-package org-faces
  :ensure nil
  :defer t
  :init
  (custom-set-faces
   `(org-level-1 ((t (:family ,my/default-font :weight bold :height 1.25))))
   `(org-level-2 ((t (:family ,my/default-font :weight bold :height 1.15))))
   `(org-level-3 ((t (:family ,my/default-font :weight bold :height 1.05))))
   `(org-level-4 ((t (:family ,my/default-font :weight bold :height 1.1))))
   `(org-level-5 ((t (:family ,my/default-font :weight bold :height 1.1))))
   `(org-level-6 ((t (:family ,my/default-font :weight bold :height 1.1))))
   `(org-level-7 ((t (:family ,my/default-font :weight bold :height 1.1))))
   `(org-level-8 ((t (:family ,my/default-font :weight bold :height 1.1))))
   `(org-document-info ((t (:foreground "dark orange"))))
   `(org-document-info-keyword ((t (:inherit (shadow fixed-pitch)))))
   `(org-indent ((t (:inherit (org-hide fixed-pitch)))))
   `(org-link ((t (:foreground "royal blue" :underline t))))
   `(org-meta-line ((t (:inherit (font-lock-comment-face fixed-pitch)))))
   `(org-property-value ((t (:inherit fixed-pitch))))
   `(org-special-keyword ((t (:inherit (font-lock-comment-face fixed-pitch)))))
   `(org-tag ((t (:inherit (shadow fixed-pitch) :weight bold :height 0.8))))
   `(org-verbatim ((t (:inherit (shadow fixed-pitch)))))))

(use-package org-latex-preview
  :ensure nil
  :defer t
  :config
  (setq org-latex-preview-appearance-options
        (plist-put (copy-sequence org-latex-preview-appearance-options) :zoom 1.25))
  ;; Start from the default, so that reloading this file doesn't add it twice
  (setq org-latex-preview-preamble
        (concat (eval (car (get 'org-latex-preview-preamble 'standard-value)) t)
                "\n\\def\\orgpreview{}"
                "\n\\input{$HOME/.config/latex/preamble.tex}"
                "\n\\everymath{\\displaystyle}"))) ; bigger inline math

;; Jump to visible text; used for refiling
(use-package avy
  :commands avy-org-refile-as-child)
;; }}}

;;;; TODO keywords {{{
(use-package org
  :ensure nil
  :defer t
  :preface
  (defface my/org-todo-default '((t :weight bold :inverse-video t :height 0.8))
    "Base face for TODO keywords.")

  (defun my/org-todo-face (keyword color)
    "Return an `org-todo-keyword-faces' entry showing KEYWORD as a COLOR box."
    `(,keyword :foreground ,color :inherit my/org-todo-default :box (:line-width 3 :color ,color)))
  :custom
  ;; `my/org-id--todo-re' and `my/org-sort-todo-order' list these too
  (org-todo-keywords '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d)")
                       (sequence "BLOCKED(b@)" "|" "CANCELED(c@/!)")))
  (org-todo-keyword-faces
   (list (my/org-todo-face "TODO" "red4")
         (my/org-todo-face "NEXT" "DarkCyan")
         (my/org-todo-face "BLOCKED" "darkorange3")
         (my/org-todo-face "DONE" "forest green")
         (my/org-todo-face "CANCELED" "forest green")))
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-log-repeat nil))                 ; don't log every repeat as done
;; }}}

;;;; Editing helpers {{{
(use-package org
  :ensure nil
  :defer t
  :preface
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
        (forward-char)                  ; closing an existing pair: step over it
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
            (indent-to col))            ; closing $$ lines up with the opening one
          (indent-to (+ col my/display-math-indent)))
      (call-interactively #'org-return)))

  (defun my/org-join-strip-bullets (orig beg end &rest args)
    "Strip list bullets and checkboxes from lines that `evil-join' pulls up.
ORIG, BEG, END and ARGS are the advised function and its arguments."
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
  :config
  (modify-syntax-entry ?$ "\"" org-mode-syntax-table)
  (keymap-set org-mode-map "$" #'my/org-dollar)
  (keymap-set org-mode-map "'" #'my/org-quote)
  (keymap-set org-mode-map "RET" #'my/org-return)
  (advice-add 'evil-join :around #'my/org-join-strip-bullets)
  (advice-add 'evil-join-whitespace :around #'my/org-join-strip-bullets))
;; }}}

;;;; Link completion {{{
(use-package org
  :ensure nil
  :defer t
  :preface
  (defvar my/org-id--file-cache (make-hash-table :test #'equal)
    "FILE -> (MTIME . CANDIDATES).")

  (defvar my/org-id--todo-re
    (concat "\\`" (regexp-opt '("TODO" "NEXT" "BLOCKED" "DONE" "CANCELED")) "[ \t]+")
    "Leading keywords to strip from headings. Keep in sync with `org-todo-keywords'.")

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

  ;; Headings of this buffer, inside a single [...]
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

  (defun my/org-link-capf-setup ()
    "Complete IDs after [[ and headings of this buffer inside [...]."
    (require 'org-id)
    (add-hook 'completion-at-point-functions #'my/org-id-capf nil t)
    ;; Depth -90 puts it ahead of Org's own pcomplete capf.
    (add-hook 'completion-at-point-functions #'my/org-headline-link-capf -90 t))
  :hook (org-mode . my/org-link-capf-setup))
;; }}}

;;;; Images {{{
(use-package org
  :ensure nil
  :defer t
  :custom
  (org-link-abbrev-alist `(("img" . ,(concat my/notes-dir "images/%s")))) ; [[img:NAME]]
  (org-image-actual-width nil)          ; use ATTR_ORG, then the original size
  (org-attach-auto-tag nil)
  :preface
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
  :hook (org-mode . my/org-register-img-yank-handler)
  :config
  ;; p and P paste an image if the clipboard holds one
  (advice-add 'evil-paste-after :around #'my/evil-paste-after-a)
  (advice-add 'evil-paste-before :around #'my/evil-paste-before-a)
  (evil-define-key 'normal org-mode-map (kbd "zI") #'my/org-image-width))
;; }}}

;;;; Opening links and files {{{
;; [[doc:NAME::PAGE][Title]]    -> open_document NAME PAGE
;; [[web:URL::POSITION][Title]] -> open_webpage URL POSITION
;;   POSITION is 7100 (pixels), 43% or text to search for; it is optional.
(use-package ol
  :ensure nil
  :defer t
  :preface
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

  (defun my/link-web-export (path desc backend _)
    "Export a web: link as an ordinary hyperlink, without the position."
    (let ((url (car (my/link-split path))))
      (pcase backend
        ('html (format "<a href=\"%s\">%s</a>" url (or desc url)))
        ('latex (format "\\href{%s}{%s}" url (or desc url)))
        ('md (format "[%s](%s)" (or desc url) url))
        (_ url))))
  :config
  (org-link-set-parameters
   "doc"
   :follow (lambda (path _) (my/link-run "open_document" path)))
  (org-link-set-parameters
   "web"
   :follow (lambda (path _) (my/link-run "open_webpage" path))
   :export #'my/link-web-export))

(use-package org
  :ensure nil
  :defer t
  :preface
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
  :config
  (setq org-file-apps
        '(("\\.org\\'" . emacs)
          ("\\.pptx\\'" . system)
          ("\\.pdf::\\([0-9]+\\)\\'" . "zathura --page=%1 %s")
          ("\\.pdf\\'" . "xdg-open %s")
          (directory . emacs)
          (t . my/org-open-in-terminal-editor)))
  (setf (alist-get 'system org-file-apps-gnu) "xdg-open %s"))
;; }}}

;;;; Link previews {{{
;; org-link-beautify needs it
(use-package org-tempo
  :ensure nil
  :after org
  :config
  (dolist (template '(("shell" . "src sh")
                      ("bash" . "src bash")
                      ("py" . "src python")
                      ("scala" . "src scala")
                      ("markdown" . "src markdown")
                      ("sql" . "src sql")
                      ("elisp" . "src emacs-lisp")
                      ("lua" . "src lua")))
    (add-to-list 'org-structure-template-alist template)))

;; Show links as an icon and a description. Links are previewed one by one
;; as they are displayed, which is faster than doing the whole file at once.
(use-package org-link-beautify
  :after (org org-tempo)
  :demand t
  :custom
  (org-link-preview-include-descriptive t)
  (org-startup-with-link-previews nil)  ; `my/org-link-preview-jit' does it
  (org-link-descriptive nil)
  :preface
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

  (defun my/org-link-preview-guard (ov after &rest _)
    "Remove preview overlay OV before text is inserted at its start."
    (unless after (delete-overlay ov)))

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
                (unless (funcall preview ov (org-element-property :path link) link)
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

  (defun my/org-link-beautify-toggle ()
    "Keep custom previews in sync with `org-link-beautify-mode'."
    (when org-link-beautify-mode
      ;; Enabling the mode resets this
      (setq my/org-link-file-preview-orig (org-link-get-parameter "file" :preview))
      (org-link-set-parameters "file" :preview #'my/org-link-file-preview))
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

  (defun my/org-link-icon (_ov _path link)
    "Return custom icons for some link types, nil for the rest."
    (let ((path (org-element-property :path link)))
      (pcase (org-element-property :type link)
        ("tb"           (nerd-icons-flicon "nf-linux-thunderbird"))
        ("gls"          (nerd-icons-mdicon "nf-md-book_search"))
        ;; Strip "::44" so the extension decides the icon (pdf, epub, djvu...)
        ("doc"          (nerd-icons-icon-for-file (car (split-string path "::"))))
        ;; Site icon for GitHub, YouTube, etc., a generic one otherwise
        ("web"          (nerd-icons-icon-for-url (car (split-string path "::")))))))

  (defun my/org-link-open-thunderbird (message-id &rest _)
    "Open the email with MESSAGE-ID in Thunderbird."
    (start-process "thunderbird" nil "thunderbird" "-mail" (concat "mid:" message-id))
    (start-process "bash" nil "bash" "-ic" "thunderbird"))

  (defun my/org-link-preview-jit-setup ()
    (jit-lock-register #'my/org-link-preview-jit))

  (defun my/org-agenda-descriptive-links ()
    (setq-local org-link-descriptive t))
  :hook ((org-mode . my/org-link-preview-jit-setup)
         (org-agenda-mode . my/org-agenda-descriptive-links))
  :config
  ;; Before enabling the mode, which only handles the link types it finds
  (org-link-set-parameters "tb" :follow #'my/org-link-open-thunderbird)
  (add-hook 'org-link-beautify-mode-hook #'my/org-link-beautify-toggle)
  (advice-add 'org-link-beautify--return-icon :before-until #'my/org-link-icon)
  ;; No thumbnails for PDFs
  (advice-add 'org-link-beautify-preview-file-pdf :override #'org-link-beautify-iconify)
  (advice-add 'org-link-preview--process-queue :after #'my/org-link-preview-postprocess)
  (add-hook 'org-ctrl-c-ctrl-c-hook #'my/org-refresh-image-previews)
  (org-link-beautify-mode 1))
;; }}}

;;;; Tables {{{
(use-package textui
  :ensure (:host github :repo "yibie/textui")
  :defer t)

(use-package org-table-widget
  :ensure (:host github :repo "yibie/org-table-widget")
  :hook (org-mode . org-table-widget-mode)
  :config
  ;; Own libraries
  (setq my/org-table-widget-max-column-width 80
        org-table-widget-link-beautify-images t)
  (require 'org-table-widget-max-width)
  (require 'org-table-widget-link-beautify))
;; }}}

;;;; Sidecar and own link packages {{{
(use-package universal-sidecar
  :after org
  :custom (universal-sidecar-enable-timer nil)
  :preface
  (defvar my/sidecar--refresh-timer nil)

  (defun my/sidecar-possible-p (&rest _)
    "Return non-nil if the selected frame can have a sidecar."
    (frame-parameter nil 'window-id))

  (defun my/sidecar-ignore-buffer-p (buf)
    "Never build the sidecar for minibuffers or buffers without a file."
    (or (minibufferp buf) (not (buffer-file-name buf))))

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
  :config
  ;; Terminal frames have no window ID, which the sidecar is named after
  (advice-add 'universal-sidecar-refresh :before-while #'my/sidecar-possible-p)
  (universal-sidecar-insinuate)
  (add-hook 'universal-sidecar-ignore-buffer-functions #'my/sidecar-ignore-buffer-p)
  ;; Refresh when the buffer or window changes. The short delay turns a burst
  ;; of events into one refresh.
  (add-hook 'window-buffer-change-functions #'my/sidecar-refresh-soon)
  (add-hook 'window-selection-change-functions #'my/sidecar-refresh-soon))

(use-package my-nodes
  :ensure nil
  :after org)

;; Show broken links
(use-package org-link-maint
  :ensure nil
  :after (org consult)
  :custom
  (org-link-maint-command-link-types '(("doc" . "open_document")))
  (org-link-maint-orphan-exclude-directories (list my/papers-notes-dir))
  (org-link-maint-notify 'always)
  (org-link-maint-background-idle nil)
  :config (org-link-maint-mode 1))

(use-package org-backlinks
  :ensure nil
  :after (org consult universal-sidecar)
  :config (add-to-list 'universal-sidecar-sections 'org-custom-id-backlinks-section))

(use-package org-forwardlinks
  :ensure nil
  :after (org consult universal-sidecar)
  :custom (my/org-fl-consult-jump 'source) ; or target
  :config (add-to-list 'universal-sidecar-sections 'org-forward-links-section t))

(use-package org-links-embark
  :ensure nil
  :after (embark org-backlinks org-forwardlinks))

(use-package org-citar-links
  :ensure nil
  :after (citar org-backlinks)
  :config (add-to-list 'universal-sidecar-sections 'org-citar-section t))

;; C-v, C-x and M-v open a Consult candidate in a split or frame
(use-package my-open-elsewhere
  :ensure nil
  :after (consult)
  :config
  (dolist (cmd '(my/org-backlinks
                 my/org-forward-links
                 my/find-files
                 my/consult-org-agenda-by-priority
                 my/consult-org-agenda-by-schedule))
    (add-to-list 'my/open-elsewhere-commands cmd))
  (my/open-elsewhere-global-mode 1)
  (with-eval-after-load 'embark
    (require 'my-open-elsewhere-embark)))
;; }}}

;;;; Refile and archive {{{
(use-package org-refile
  :ensure nil
  :after org                            ; the functions below bind its variables
  :custom
  (org-refile-use-cache t)
  (org-refile-targets '((nil :maxlevel . 99)
                        (org-agenda-files :maxlevel . 99)
                        (org-buffer-list :maxlevel . 99)
                        (my/notes-files :maxlevel . 99)))
  (org-refile-use-outline-path 'file)   ; allow whole files as targets
  (org-outline-path-complete-in-steps nil)
  (org-refile-allow-creating-parent-nodes 'confirm)
  :preface
  (defun my/notes-files ()
    "Return all org files under `my/notes-dir', recursively."
    (directory-files-recursively my/notes-dir "\\`[^.#].*\\.org\\'"))

  (defun my/org-refile-save (&rest _)
    "Save all Org buffers after refiling."
    (org-save-all-org-buffers))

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
             :sort t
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
  :config
  (require 'my-refile)                  ; own library, speeds up refiling
  (advice-add 'org-refile :before #'my/org-refile-remember-target)
  (advice-add 'org-refile :after #'my/org-refile-save)
  (keymap-set org-mode-map "C-c C-w" #'my/org-refile-with-preview))

;; Refile by searching for text, with a live preview
(use-package org-ql
  :defer t
  :preface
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
    (org-fold-show-context 'org-goto))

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
                    (org-fold-show-entry)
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
  :config
  (advice-add 'org-ql-completing-read :around #'my/org-ql-preview--around))

(use-package org-archive
  :ensure nil
  :defer t
  :preface
  (defun my/org-archive-under-top-heading (orig-fun &rest args)
    "Archive under the entry's top-level heading, by calling ORIG-FUN with ARGS."
    (let ((org-archive-location
           (save-excursion
             (let ((heading (org-get-heading t t)))
               (while (org-up-heading-safe))
               ;; A top-level heading is archived as it is
               (if (string= heading (org-get-heading t t))
                   "%s_archive::"
                 (concat "%s_archive::* " (org-get-heading t t)))))))
      (apply orig-fun args)))
  :config
  (advice-add 'org-archive-subtree :around #'my/org-archive-under-top-heading))
;; }}}

;;;; Capture {{{
(use-package org-capture
  :ensure nil
  :defer t
  :custom
  (org-capture-templates
   '(("d" "default" entry (file "capture.org") "* TODO %?\n")
     ;; For org-protocol. Files are relative to `org-directory'.
     ("url" "org-capture-url" entry (file "capture.org")
      "* TODO %:annotation" :immediate-finish t)
     ("clock" "URL to clock" plain (clock)
      "- %:annotation" :immediate-finish t :prepend t)
     ("refile" "refile entry" plain (function my/org-capture-refile-target)
      "- %:annotation" :immediate-finish t :prepend t)
     ("p" "org-capture-note" entry (file+headline "papers.org" "Inbox")
      "* TODO %:description" :immediate-finish t)
     ("n" "org-capture-note" entry (file "capture.org")
      "* TODO %:description" :immediate-finish t)
     ("w" "Web site" entry (file "org_protocol_html.org")
      "* %a :website:\n\n%U %?\n\n%:initial")
     ("word" "Word" entry (file "words.org")
      "* %:link\n%:description" :immediate-finish t)))
  :preface
  (defun my/org-capture-abort-if-empty ()
    "Don't store a capture that is only an empty TODO."
    (when (= (count-matches "\\* TODO \n" (point-min) (point-max)) 1)
      (setq org-note-abort t)))

  (defun my/org-capture-reset-abort ()
    (setq org-note-abort nil))

  (defun my/close-client-frame (frame)
    (when (frame-live-p frame)
      (delete-frame frame)))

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
  :hook ((org-capture-mode . evil-insert-state)
         (org-log-buffer-setup . evil-insert-state)
         (org-capture-prepare-finalize . my/org-capture-abort-if-empty)
         (org-capture-after-finalize . my/org-capture-reset-abort))
  :config
  ;; :wq stores the capture, :q discards it
  (evil-define-key nil org-capture-mode-map
    [remap evil-save-and-close] #'org-capture-finalize
    [remap evil-save-modified-and-close] #'org-capture-finalize
    [remap evil-quit] #'org-capture-kill))

;; Capture from anywhere, in a drop-down frame
(use-package yequake
  :demand t
  :custom
  (yequake-frames
   '(("org-capture-yeq"
      (buffer-fns . ((lambda () (my/yequake-org-capture-refile nil "d"))))
      (width . 0.75) (height . 0.5) (alpha . 1.0))
     ("pick-yeq"
      (buffer-fns . (my/yequake-pick-buffer))
      (width . 0.75) (height . 0.75) (alpha . 1.0))))
  :preface
  (defun my/yequake-pick-buffer ()
    "Return the empty buffer shown behind the candidates."
    (with-current-buffer (get-buffer-create " *yequake-pick*")
      (setq-local mode-line-format nil
                  cursor-type nil)
      (current-buffer)))

  (defun my/yequake-pick (command)
    "Run COMMAND in a drop-down frame, and remove the frame when it is done.
If COMMAND leaves another buffer in the frame (it jumped somewhere),
show that place in a normal frame.  Calling this again while the
frame is open cancels it."
    (if-let* ((open (alist-get "pick-yeq" (make-frame-names-alist)
                               nil nil #'string=)))
        ;; Abort from a timer, so that emacsclient gets its answer first.
        (if (> (minibuffer-depth) 0)
            (progn (run-at-time 0 nil #'abort-recursive-edit) nil)
          (delete-frame open))
      (let ((origin (selected-frame))
            (enable-recursive-minibuffers t)
            frame target)
        (unwind-protect
            (progn
              (my/yequake-toggle-on-pointer-monitor "pick-yeq")
              (setq frame (selected-frame))
              (call-interactively command)
              (when (frame-live-p frame)
                (with-selected-window (frame-selected-window frame)
                  (unless (eq (current-buffer) (my/yequake-pick-buffer))
                    (setq target (point-marker))))))
          (when (and frame (frame-live-p frame) (not (eq frame origin)))
            (delete-frame frame)))
        (when target
          (select-frame-set-input-focus
           (or (seq-find (lambda (f) (and (frame-live-p f) (display-graphic-p f)))
                         (cons origin (frame-list)))
               (make-frame)))
          (pop-to-buffer-same-window (marker-buffer target))
          (goto-char target)
          (recenter))
        nil)))

  (defun my/yequake-clock-in ()
    "Pick a recent task in a drop-down frame and clock in to it."
    (interactive)
    (my/yequake-pick #'my/consult-clock-in))

  (defun my/yequake-retoggle-unless-refiling (orig-fun &rest args)
    "Call ORIG-FUN with ARGS, but keep the frame open while refiling."
    (unless org-capture-is-refiling
      (apply orig-fun args)))

  (defun my/yequake--capture-done (&rest _)
    "Stop closing the capture frame after captures, including this function.
A named function, so that it can remove itself: a lambda stayed behind,
one more for every capture."
    (remove-hook 'org-capture-after-finalize-hook #'yequake-retoggle)
    (remove-hook 'org-capture-after-finalize-hook #'my/yequake--capture-done)
    (advice-remove 'org-capture-refile #'yequake-retoggle)
    (advice-remove 'org-capture-refile #'my/yequake--capture-done))

  (defun my/yequake-org-capture-refile (&optional goto keys)
    "Like `yequake-org-capture', but wait for refiling before closing the frame.
GOTO and KEYS are passed to `org-capture'."
    (require 'org-capture)
    (add-hook 'org-capture-after-finalize-hook #'my/yequake--capture-done)
    (add-hook 'org-capture-after-finalize-hook #'yequake-retoggle)
    (advice-add 'org-capture-refile :after #'my/yequake--capture-done)
    (advice-add 'org-capture-refile :after #'yequake-retoggle)
    (advice-add 'yequake-retoggle :around #'my/yequake-retoggle-unless-refiling)
    ;; Show the template menu and capture buffer in the existing window
    ;; instead of splitting the frame.
    (let ((display-buffer-overriding-action '((display-buffer-same-window))))
      (condition-case nil
          (progn
            (org-capture goto keys)
            (delete-other-windows)
            ;; Return the "CAPTURE-" buffer, which is current at this point.
            (current-buffer))
        ((error quit)
         ;; Capture aborted: clean up and hide the capture frame.
         (my/yequake--capture-done)
         (advice-remove 'yequake-retoggle #'my/yequake-retoggle-unless-refiling)
         (yequake-retoggle)))))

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
    "Toggle Yequake frame NAME on the monitor under the mouse.
Its width and height in `yequake-frames' are used: a float is a
fraction of that monitor's work area, an integer is pixels."
    (interactive (list (completing-read "Frame: " yequake-frames nil t)))
    (pcase-let* ((entry (or (assoc name yequake-frames)
                            (user-error "No Yequake frame named: %s" name)))
                 (settings (cdr entry))
                 (`(,wx ,wy ,ww ,wh)
                  (alist-get 'workarea (my/monitor-at-pointer)))
                 (size (lambda (value total)
                         (if (floatp value) (floor (* value total)) value)))
                 (width  (funcall size (alist-get 'width settings 0.75) ww))
                 (height (funcall size (alist-get 'height settings 0.5) wh))
                 (yequake-frames
                  (cons `(,name
                          (width . ,width)
                          (height . ,height)
                          (left . ,(+ wx (/ (- ww width) 2)))
                          (top . ,wy)
                          ,@(seq-remove
                             (lambda (c) (memq (car-safe c) '(width height left top)))
                             settings))
                        (remove entry yequake-frames))))
      (yequake-toggle name))))

;; Capture from the browser and other programs
(use-package org-protocol
  :ensure nil
  :after org
  :preface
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
    (require 'org-protocol)
    (require 'org-capture)
    (let* ((frame (my/floating-capture-frame))
           (close (lambda ()
                    (when (frame-live-p frame)
                      (make-frame-invisible frame t))))
           ;; Don't split the frame
           (display-buffer-overriding-action '((display-buffer-same-window))))
      (condition-case nil
          ;; The capture handler is :kill-client and calls `server-edit';
          ;; there is no client buffer here.
          (cl-letf (((symbol-function #'server-edit) #'ignore))
            (org-protocol-check-filename-for-protocol url nil nil)
            (if (string-prefix-p "CAPTURE-" (buffer-name))
                ;; Interactive template: hide the frame when the capture buffer dies.
                (progn (delete-other-windows)
                       (add-hook 'kill-buffer-hook close nil t))
              ;; :immediate-finish template: already done.
              (funcall close)))
        ((error quit) (funcall close))))))
;; }}}

;;;; Agenda {{{
(use-package calendar
  :ensure nil
  :defer t
  :custom (calendar-week-start-day 1))  ; Monday

;; Only show daylight saving time changes
(use-package holidays
  :ensure nil
  :defer t
  :config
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

(use-package org-agenda
  :ensure nil
  :defer t
  :custom
  (org-agenda-files (expand-file-name "agenda_files" my/notes-dir)) ; lists the files
  (org-agenda-include-diary nil)
  ;; Hide finished tasks; the time they were closed is still shown
  (org-agenda-skip-deadline-if-done t)
  (org-agenda-skip-scheduled-if-done t)
  ;; No deadline warning before the scheduled date
  (org-agenda-skip-deadline-prewarning-if-scheduled 'pre-scheduled)
  (org-deadline-warning-days 0)
  (org-agenda-show-future-repeats nil)
  ;; Layout
  (org-agenda-start-on-weekday nil)     ; start today
  (org-agenda-compact-blocks t)
  (org-agenda-block-separator nil)
  (org-agenda-current-time-string "---*> now <*---")
  (org-agenda-time-grid '((weekly today require-timed)
                          (800 1000 1200 1400 1600 1800 2000)
                          "…  " "---------------"))
  (org-agenda-prefix-format
   '((agenda . " %-24:(my/org-agenda-top-heading)  %12t  %s %-4e")
     (todo . " %-24:(my/org-agenda-top-heading) %-4e ")
     (tags . " %-24:(my/org-agenda-top-heading) %-6e")
     (search . " %-24:(my/org-agenda-top-heading) %-6e")))
  (org-habit-graph-column 60)
  ;; Log mode
  (org-agenda-start-with-log-mode nil)
  (org-agenda-log-mode-items '(closed clock))
  :preface
  (defface my-org-agenda-scheduled-face
    '((t :foreground "DarkBlue" :weight bold))
    "Face for scheduled prefix in agenda.")

  (defface my-org-agenda-deadline-face
    '((t :foreground "Firebrick" :weight bold))
    "Face for deadline prefix in agenda.")

  (defun my/org-date-in-a-week ()
    "Return the date one week from today, as YYYY-MM-DD."
    (format-time-string "%Y-%m-%d" (time-add nil (days-to-time 7))))

  (defun my/top-heading-title ()
    "Category or top-level heading title for the entry at point (Org buffer)."
    (save-excursion
      (while (org-up-heading-safe))
      (let ((category (org-entry-get nil "CATEGORY"))
            (file-name (file-name-sans-extension (buffer-name)))
            (title (org-get-heading t t t t)))
        (truncate-string-to-width
         (if (member category (list nil "" file-name)) (or title "") category)
         24 nil nil "…"))))

  (defun my/org-agenda-top-heading ()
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

  (defun my/org-agenda-truncate-lines ()
    (setq truncate-lines t))

  (defun my/org-agenda-save (&rest _)
    "Save all Org buffers, quietly."
    (let ((inhibit-message t)) (org-save-all-org-buffers)))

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
      (org-fold-show-context 'agenda)
      (recenter)))

  (defun my/open-super-agenda ()
    "Show the default agenda in the whole frame."
    (interactive)
    (org-agenda nil "a")
    (delete-other-windows))
  :hook ((org-agenda-finalize . my/org-agenda-colorize-s-d-prefix)
         (org-agenda-finalize . my/org-agenda-truncate-lines))
  :init
  (custom-set-faces
   '(org-agenda-clocking ((t (:background "light gray" :box (:color "light gray")))))
   '(org-agenda-dimmed-todo-face ((t (:inverse-video nil :box nil :weight normal)))))
  :config
  (advice-add 'org-agenda-quit :before #'my/org-agenda-save)

  ;; The groups are in backquotes, so the dates are computed for every agenda
  (setq org-agenda-custom-commands
        '(("a" "Default agenda"
           (
            (agenda ""
                    ((org-agenda-span 'day)
                     (org-agenda-prefix-format '((agenda . " %?-24:(my/org-agenda-top-heading)%?-12t%?-s %4e ")))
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
                      (org-agenda-prefix-format '((todo . " %-22:(my/org-agenda-top-heading) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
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
                     (org-agenda-prefix-format '((agenda . " %-24(my/org-agenda-top-heading)%s %4e ")))
                     (org-agenda-deadline-leaders '("Deadline: " "(%1dd.)" "%2d d. ago: "))
                     (org-super-agenda-groups
                      `((:discard (:log closed))
                        (:discard (:scheduled t))
                        (:name "Deadline"
                               :and (:deadline (before ,(my/org-date-in-a-week)) :not (:todo "BLOCKED")))
                        (:discard (:anything))
                        ))))
            (alltodo ""
                     (
                      (org-agenda-sorting-strategy '(timestamp-up))
                      (org-agenda-prefix-format '((todo . " %-22:(my/org-agenda-top-heading) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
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
                      (org-agenda-prefix-format '((todo . " %-22:(my/org-agenda-top-heading) %13(my/org-agenda-s-or-d-prefix)  %-4e ")))
                      (org-super-agenda-groups
                       `((:discard (:scheduled today :priority "A"))
                         (:name "In a week" :and (:scheduled (before ,(my/org-date-in-a-week)) :not (:property "SKIP_IN_A_WEEK") :not (:todo "NEXT") :not (:file-path ".*/tasks.org") :not (:file-path ".*/other_tasks.org") :not (:file-path ".*/capture.org")))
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
                    ((org-agenda-prefix-format '((agenda . " %-24(my/org-agenda-top-heading)  %?-12t%s %4e "))))
                    )))
          )))

(use-package org-super-agenda
  :after org-agenda
  :demand t                             ; :hook would delay it
  :custom (org-super-agenda-header-prefix "")
  :preface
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
  :hook (org-agenda-mode . my/org-agenda-evil-bindings)
  :config
  (setq org-super-agenda-header-map (make-sparse-keymap))
  (org-super-agenda-mode 1))
;; }}}

;;;; Effort and properties {{{
(use-package org
  :ensure nil
  :defer t
  :custom
  (org-duration-units '(("m" . 1) ("h" . 60) ("d" . 1440) ("w" . 10080)
                        ("mon" . 43200) ("y" . 525960.0)))
  (org-global-properties
   '(("COLUMNS" . "%50ITEM(Task) %2PRIORITY %5Effort(Effort){:} %5CLOCKSUM(Spent)")
     ("TYPE_ALL" . "activity hub standalone")))
  :preface
  (defvar my/org-inhibit-effort-hook nil
    "Non-nil while `my/org-normalize-effort' changes the effort itself.")

  (defun my/org-normalize-effort (property _value)
    "Convert the effort to HH:MM when PROPERTY is Effort."
    (when-let* (((string= property "Effort"))
                ((not my/org-inhibit-effort-hook))
                (effort (org-entry-get nil "Effort")))
      (let ((my/org-inhibit-effort-hook t))
        (org-entry-put nil "Effort" (org-duration-from-minutes
                                     (org-duration-to-minutes effort))))))

  ;; Repeated tasks with an ADJUST_TO_WEEKEND or FIRST_WEEKEND_REPEAT property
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
  :config
  (add-hook 'org-property-changed-functions #'my/org-normalize-effort)
  (add-hook 'org-todo-repeat-hook #'my/org-adjust-repeater-to-weekend)
  ;; Offer these in the property prompt, also in files that don't use them yet
  (add-to-list 'org-default-properties "TYPE")
  (add-to-list 'org-default-properties "SKIP_IN_A_WEEK")) ; hides a task from the agenda
;; }}}

;;;; Clocking {{{
(use-package org-clock
  :ensure nil
  :after org
  :demand t
  :custom
  (org-clock-persist t)                 ; keep the history when Emacs closes
  (org-clock-in-resume t)               ; resume when clocking into a task with an open clock
  (org-clock-out-remove-zero-time-clocks t)
  (org-clock-history-length 35)         ; tasks offered by `my/consult-clock-in'
  (org-clock-clocktable-default-properties
   '(:maxlevel 2 :narrow 40! :link t :sort (5 . ?t) :fileskip0 t :stepskip0 t
               :scope agenda :block today :properties ("Effort")))
  :preface
  (defvar my/org-clock-status-file "/tmp/org_current_task"
    "Describes the running clock, for the status bar.")

  (defun my/org-clock-write-status ()
    "Write the current task to `my/org-clock-status-file'."
    (let* ((today (format-time-string "%Y-%m-%d"))
           (minutes (save-restriction
                      (org-narrow-to-subtree)
                      (org-clock-sum (concat today " 00:00") (concat today " 23:59"))))
           (lines (list (org-get-heading t t t t)
                        (or (org-entry-get nil "Effort") "")
                        (substring-no-properties (org-clock-get-clock-string))
                        (format "%s" minutes)
                        (what-line)
                        (or (buffer-file-name) ""))))
      (with-temp-file my/org-clock-status-file
        (insert (mapconcat (lambda (s) (concat s " ")) lines "\n") "\n"))))

  (defun my/org-clock-remove-status ()
    (when (file-exists-p my/org-clock-status-file)
      (delete-file my/org-clock-status-file)))

  (defun my/org-clock-save-buffer ()
    "Save the buffer after a clock event, if it has a file and is modified."
    (when (and (buffer-file-name) (buffer-modified-p))
      (save-buffer)))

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

  (defun my/org-clock-out-done ()
    "Clock out and mark the clocked task as done.
Not with `org-clock-out-switch-to-state': after a clock of 0 minutes that
changes the next heading instead."
    (interactive)
    (unless (org-clocking-p) (user-error "No active clock"))
    (let ((task (copy-marker org-clock-hd-marker)))
      (org-clock-out)
      (org-with-point-at task (org-todo "DONE"))
      (set-marker task nil)))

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
                (or (org-at-heading-p)
                    (org-at-item-p))
                (y-or-n-p "No active clock. Clock in on current item?"))
           (org-clock-in))
          ((org-clock-in-last arg))))

  (defun my/get-org-scheduled-time-range (s)
    "Transform `SCHEDULED: <DATE DAY HH:MM-HH:MM>` in string S to
   `SCHEDULED: <DATE DAY HH:MM>`."
    (when (stringp s)
      (replace-regexp-in-string
       "<\\([^>]+\\) [0-9]\\{2\\}:[0-9]\\{2\\}-\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)>"
       "<\\1 \\2>"
       s)))

  (defun my/org-goto-next-scheduled ()
    "Go to the agenda entry with the closest future scheduled time."
    (interactive)
    (require 'org)
    (let (closest closest-time)
      (org-map-entries
       (lambda ()
         (let* ((scheduled (my/get-org-scheduled-time-range (org-entry-get nil "SCHEDULED")))
                (time (and scheduled
                           (string-match-p "[0-9]+:[0-9]+" scheduled)
                           (org-time-string-to-time scheduled))))
           (when (and time
                      (time-less-p nil time)
                      (or (null closest-time) (time-less-p time closest-time)))
             (setq closest (point-marker)
                   closest-time time))))
       nil 'agenda)
      (if (not closest)
          (message "No entry found with a future scheduled timestamp including time.")
        (switch-to-buffer (marker-buffer closest))
        (goto-char closest)
        (org-fold-reveal)
        (org-fold-show-entry)
        (org-fold-show-children))))

  ;; Pick a recently clocked task with consult and clock in, or jump to it
  (defvar my/consult-clock--jump nil
    "Non-nil when `my/consult-clock-in' should visit the task instead.")
  (defvar my/consult-clock-history nil
    "Minibuffer history of `my/consult-clock-in'.")

  (defun my/consult-clock-jump-instead ()
    "Exit the minibuffer and visit the selected task instead of clocking in."
    (interactive)
    (setq my/consult-clock--jump t)
    (call-interactively (key-binding (kbd "RET"))))

  (defvar-keymap my/consult-clock-map
    "M-j" #'my/consult-clock-jump-instead)

  (defun my/consult-clock--candidates ()
    "Return recently clocked tasks, most recent first."
    (let ((idx -1))
      (delq nil
            (mapcar
             (lambda (m)
               (when (and (markerp m) (buffer-live-p (marker-buffer m)))
                 (org-with-point-at m
                   (when (ignore-errors (org-back-to-heading t))
                     (let ((s (concat (org-format-outline-path
                                       (org-get-outline-path t) 200)
                                      ;; invisible suffix keeps equal names distinct
                                      (consult--tofu-encode (setq idx (1+ idx))))))
                       (add-text-properties
                        0 1 (list 'org-marker (point-marker)
                                  'my/info (format "%s  %s"
                                                   (or (org-get-todo-state) "")
                                                   (buffer-name)))
                        s)
                       s)))))
             org-clock-history))))

  (defun my/consult-clock-in (&optional jump)
    "Pick a recently clocked task and clock in to it.
With prefix JUMP, or when exiting with M-j, visit the task instead."
    (interactive "P")
    (org-clock-load)                    ; the history, if no Org file is open yet
    (setq my/consult-clock--jump jump)
    (when-let* ((marker
                 (consult--read
                  (or (my/consult-clock--candidates)
                      (user-error "No recently clocked tasks"))
                  :prompt (if jump "Go to task: " "Clock in (M-j to jump): ")
                  :category 'org-heading
                  :sort nil
                  :require-match t
                  :history '(:input my/consult-clock-history)
                  :keymap my/consult-clock-map
                  :annotate (lambda (c)
                              (consult--annotate-align
                               c (get-text-property 0 'my/info c)))
                  :lookup (apply-partially #'consult--lookup-prop 'org-marker)
                  :state (consult--jump-preview))))
      (if my/consult-clock--jump
          (progn (consult--jump marker)
                 (org-fold-show-context 'link-search))
        (org-with-point-at marker (org-clock-in)))))
  :hook ((org-clock-in . my/org-clock-write-status)
         (org-clock-in . my/org-clock-save-buffer)
         ((org-clock-out org-clock-cancel) . my/org-clock-remove-status)
         ((org-clock-out org-clock-cancel) . my/org-clock-save-buffer))
  :config (org-clock-persistence-insinuate))

;; Add clock time afterwards
(use-package org-retroclock
  :ensure (:host github :repo "Jotham-LEC/org-retroclock")
  :after org)
;; }}}

;;;; Sorting {{{
(use-package org
  :ensure nil
  :defer t
  :preface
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
          (outline-next-heading))))))
;; }}}

;;;; Code blocks {{{
(use-package org-src
  :ensure nil
  :defer t
  :custom
  (org-src-preserve-indentation t)
  (org-src-content-indentation 0)
  (org-src-fontify-natively t)
  (org-src-tab-acts-natively t)
  (org-fontify-quote-and-verse-blocks t)
  (org-confirm-babel-evaluate nil)
  :init
  (custom-set-faces
   '(org-block ((t (:inherit fixed-pitch :height 1.1))))
   ;; No background, because that of the end line also shows in the next heading.
   ;; https://github.com/doomemacs/themes/issues/453
   '(org-block-begin-line ((t (:background unspecified :weight bold))))
   '(org-block-end-line ((t (:background unspecified :weight bold))))))

(use-package ob
  :ensure nil
  :after org
  :preface
  (defun my/org-insert-mode-in-block (&rest _)
    "Put point inside a block that was just inserted."
    (newline)
    (evil-previous-line))
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((python . t)
     (sql . t)
     (lua . t)
     (plantuml . t)
     (makefile . t)
     (emacs-lisp . t)
     (shell . t)))
  (advice-add 'org-insert-structure-template :after #'my/org-insert-mode-in-block))

;; #+begin_src ... :async
(use-package ob-async
  :after org)

(use-package plantuml-mode
  :defer t
  :custom
  (plantuml-executable-path "plantuml")
  (plantuml-default-exec-mode 'executable)
  :init
  (with-eval-after-load 'org-src
    (add-to-list 'org-src-lang-modes '("plantuml" . plantuml))))

;; Highlighting in code blocks, and for the files themselves. Tree-sitter
;; covers the rest (Dockerfile, Lua...); yaml-mode stays for docker-compose-mode.
(use-package yaml-mode
  :defer t)
(use-package docker-compose-mode        ; no longer on MELPA
  :ensure (:host github :repo "meqif/docker-compose-mode")
  :defer t)

;; Stops the block background from being cut off at wrapped lines
(use-package org-block-wrap
  :ensure (:host gitlab :repo "vegasharmon/org-block-wrap")
  :hook (org-mode . org-block-wrap-mode))
;; }}}

;;;; Export {{{
(use-package ox
  :ensure nil
  :defer t
  :custom
  (org-export-with-broken-links t)
  (org-export-coding-system 'utf-8)
  (org-export-preserve-breaks t)
  (org-export-with-todo-keywords nil)
  :preface
  (defvar my/org-export-dir "/tmp/org_export/"
    "Where LaTeX and PDF exports go, unless the file names another directory.")

  (defun my/org-to-clipboard-as-markdown ()
    "Export to clipboard as markdown"
    (interactive)
    (let ((org-export-with-toc nil))
      (with-current-buffer (org-md-export-as-markdown)
        (clipboard-kill-region (point-min) (point-max))
        (delete-window)
        (evil-exit-visual-state))))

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
  :config
  (require 'ox-md)
  (advice-add 'org-export-output-file-name :around #'my/org-export-to-dir))

;; Coloured code blocks in HTML
(use-package htmlize
  :defer t)

;; Own packages
(use-package org-html-clip
  :ensure nil
  :after org
  :bind (:map org-mode-map ("C-c e h" . my/org-html-to-clipboard)))

(use-package org-eer
  :ensure nil
  :if (equal (daemonp) "org")           ; only in the org daemon
  :demand t                             ; must be loaded before Thunderbird opens an email
  :custom
  (my/eer-dir "~/.cache/eer/")
  (my/eer-greeting-fmt "Hello %s,"))
;; }}}

;;;; Moving around {{{
(use-package org
  :ensure nil
  :defer t
  :preface
  (defun my/org-reveal (&optional hide-other-headings)
    "Show entry and children of the current org heading.
With HIDE-OTHER-HEADINGS, fold everything else."
    (interactive)
    (when (derived-mode-p 'org-mode)
      (when hide-other-headings (org-cycle-overview))
      (org-fold-show-entry)
      (org-fold-show-children)
      ;; (4): show all siblings on each level of the hierarchy
      (org-fold-reveal '(4))
      (recenter)))

  (defun my/org-reveal-keep-other (&rest _)
    (my/org-reveal))

  (defun my/org-reveal-hide-other (&rest _)
    (my/org-reveal t))

  :config
  (dolist (cmd '(org-agenda-goto
                 org-agenda-switch-to
                 org-clock-goto
                 my/org-agenda-goto-smart
                 my/org-goto-next-scheduled
                 my/consult-org-agenda-by-priority))
    (advice-add cmd :after #'my/org-reveal-hide-other))
  (dolist (cmd '(org-refile
                 consult-line
                 consult-grep
                 consult-ripgrep
                 consult-org-heading
                 consult-org-agenda))
    (advice-add cmd :after #'my/org-reveal-keep-other)))
;; }}}

;;;; Headings by priority or date {{{
(use-package consult-org
  :ensure nil                           ; part of consult
  :defer t
  :preface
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

  (defun my/consult-org--priority-title (cand)
    "Group title with the priority of CAND."
    (if-let* ((priority (cddr (get-text-property 0 'consult-org--heading cand))))
        (format "Priority %c" priority)
      "No priority"))

  (defun my/consult-org--agenda (match less-p group)
    "Jump to an agenda heading matching MATCH.
LESS-P sorts the candidates, and GROUP returns the group title of one."
    (require 'consult-org)
    (unless org-agenda-files
      (user-error "No agenda files"))
    (consult--read
     (sort (consult--slow-operation "Collecting headings..."
             (my/consult-org--headings match 'agenda))
           less-p)
     :prompt "Go to heading: "
     :category 'org-heading
     :sort nil
     :require-match t
     :history '(:input consult-org--history)
     :narrow (consult-org--narrow)
     :state (consult--jump-state)
     :group (lambda (cand transform)
              (if transform
                  ;; Without the day at the start
                  (substring cand (1+ (length (get-text-property 0 'my/day-title cand))))
                (funcall group cand)))
     :lookup #'consult--lookup-candidate))

  (defun my/consult-org-agenda-by-priority (&optional match)
    "Like `consult-org-agenda', but ordered and grouped by priority.
Only show the headings matching MATCH."
    (interactive)
    (cl-flet ((priority (cand)
                (or (cddr (get-text-property 0 'consult-org--heading cand)) (1+ ?Z))))
      (my/consult-org--agenda
       match
       (lambda (a b) (< (priority a) (priority b)))
       #'my/consult-org--priority-title)))

  (defun my/consult-org-agenda-by-schedule (&optional match)
    "Like `consult-org-agenda', but ordered and grouped by date.
The date is the earliest of SCHEDULED and DEADLINE. Only show the
headings matching MATCH."
    (interactive)
    (my/consult-org--agenda
     match
     (lambda (a b)
       (let ((ta (get-text-property 0 'my/entry-time a))
             (tb (get-text-property 0 'my/entry-time b)))
         (and ta (or (null tb) (time-less-p ta tb)))))
     (lambda (cand) (get-text-property 0 'my/day-title cand)))))
;; }}}

;;;; Links to headings {{{
;; Copy a link to a heading, insert one from Embark, and shorten pasted links
;; to headings of the same file to [[*Heading]] or [[#custom-id]].
(use-package org
  :ensure nil
  :defer t
  :preface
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

  (defvar-keymap my/embark-grep-heading-map
    :doc "Org heading link actions for grep candidates."
    "j" #'my/embark-org-insert-link
    "J" #'my/embark-org-insert-custom-id-link
    "c" #'org-clock-in)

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

  (defun my/yank-org-link ()
    "Copy an Org link to the current file and line to the kill ring.
Works in any file, so you can link to a line of code from your notes."
    (interactive)
    (let* ((file (or (buffer-file-name (buffer-base-buffer))
                     (user-error "Buffer is not visiting a file")))
           (link (format "[[file:%s::%d][%s]]"
                         file
                         (line-number-at-pos nil t)
                         (file-name-nondirectory file))))
      (kill-new link)
      (message "Copied: %s" link)))
  :hook (org-mode . my/org-setup-yank-transform)
  :init
  (with-eval-after-load 'embark-org
    (keymap-set embark-org-heading-map "j" #'my/embark-org-insert-link)
    (keymap-set embark-org-heading-map "J" #'my/embark-org-insert-custom-id-link)
    (keymap-set embark-org-heading-map "c" #'org-clock-in)
    (keymap-set embark-org-link-map "y" #'embark-org-copy-link-target))
  (with-eval-after-load 'embark-consult
    (setf (alist-get 'consult-grep embark-keymap-alist)
          (cons 'my/embark-grep-heading-map
                (ensure-list (alist-get 'consult-grep embark-keymap-alist))))))
;; }}}

;;;; Vim keys {{{
(use-package evil-org
  :hook ((org-mode . evil-org-mode)
         (evil-org-mode . my/evil-org-element-objects))
  :custom
  (org-special-ctrl-a/e t)              ; skip leading stars and tags
  (evil-org-special-o/O '(table-row))   ; o and O don't add a list item
  (evil-org-retain-visual-state-on-shift t) ; evil's own breaks repeating with .
  (evil-org-use-additional-insert t)
  :preface
  (defun my/i3-keep-focus-once ()
    "Tell i3 not to focus the window that opens next."
    (start-process-shell-command
     "Update i3 focus window config" nil
     (format "setsid nohup %si3/set_i3_focus_on_window_activation_configuration none 2"
             (shell-quote-argument my/config-dir))))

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
          (my/i3-keep-focus-once)
          (org-open-at-point-global)))))

  (defun my/org-open-at-point ()
    "Open the link at point, quietly."
    (interactive)
    (let ((inhibit-message t)) (org-open-at-point)))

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

  (defun my/evil-org-element-objects ()
    "Let ie and ae mean an Org element again, and not a LaTeX environment."
    (dolist (state '(operator visual))
      (evil-local-set-key state (kbd "ie") #'evil-org-inner-object)
      (evil-local-set-key state (kbd "ae") #'evil-org-an-object)))

  (defun my/org-new-checkbox-below ()
    "Insert a new checkbox item, or a TODO heading outside a list."
    (interactive)
    (my/org-new-item-below t))

  (defun my/org-new-above ()
    "Insert a list item or heading above the current one."
    (interactive)
    (if (org-at-item-p)
        (let ((evil-org-special-o/O '(table-row item)))
          (evil-org-open-above 1))
      (beginning-of-line)               ; otherwise the heading ends up below
      (org-insert-heading)
      (evil-insert 0)))

  (defun my/org-new-todo-above ()
    "Insert a TODO heading above the current one."
    (interactive)
    (beginning-of-line)
    (org-insert-todo-heading 0)
    (evil-insert 0))
  :init
  (with-eval-after-load 'org-agenda
    (require 'evil-org-agenda)
    (evil-org-agenda-set-keys))
  :config
  (evil-org-set-key-theme '(textobjects insert navigation todo calendar additional))
  (evil-define-key '(normal insert) 'evil-org-mode
    (kbd "M-L") #'org-shiftmetaright
    (kbd "M-H") #'org-shiftmetaleft
    (kbd "M-K") #'org-shiftmetaup
    (kbd "M-J") #'org-shiftmetadown
    (kbd "C-S-l") #'org-shiftright
    (kbd "C-S-h") #'org-shiftleft
    (kbd "C-S-k") #'org-shiftup
    (kbd "C-S-j") #'org-shiftdown
    (kbd "<C-return>") #'my/org-new-above
    (kbd "<C-S-return>") #'my/org-new-todo-above
    (kbd "<M-return>") #'my/org-new-item-below
    (kbd "<M-S-return>") #'my/org-new-checkbox-below)
  (evil-define-key 'insert 'evil-org-mode
    (kbd "C-d") #'delete-char)
  (evil-define-key 'normal 'evil-org-mode
    (kbd "<backtab>") #'org-fold-hide-subtree
    (kbd "<C-tab>") #'org-shifttab
    (kbd "zi") #'my/org-toggle-images   ; zI sets the width of an image
    (kbd "zl") #'org-latex-preview
    (kbd "gx") #'my/org-open-at-point
    (kbd "<return>") #'my/org-open-at-point
    (kbd "<S-return>") #'my/org-shift-return)
  ;; Open file links in the same window
  (setf (alist-get 'file org-link-frame-setup) #'find-file)
  ;; Don't show the output of programs started for a link
  (add-to-list 'display-buffer-alist
               '("\\*Async Shell Command\\*" display-buffer-no-window)))
;; }}}

;;;; Looks {{{
;; Show emphasis markers and links while in insert state
(use-package org-appear
  :custom
  (org-appear-autolinks t)
  (org-appear-trigger 'manual)
  :preface
  (defun my/org-appear-setup ()
    (org-appear-mode 1)
    (add-hook 'evil-insert-state-entry-hook #'org-appear-manual-start nil t)
    (add-hook 'evil-insert-state-exit-hook #'org-appear-manual-stop nil t))
  :hook (org-mode . my/org-appear-setup))

(use-package org-superstar
  :hook (org-mode . org-superstar-mode)
  :custom
  (org-superstar-prettify-item-bullets nil) ; done below
  (org-superstar-headline-bullets-list '("●" "○" "●" "○" "●" "○" "●")))

;; Show the bullets of plain lists as • and ◦, depending on their depth
(use-package org-list
  :ensure nil
  :defer t
  :custom (org-plain-list-ordered-item-terminator ?.)
  :preface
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
  :hook ((org-mode . my/org-depth-bullets-setup)
         ((org-shiftright org-shiftleft) . my/org-toggle-list-type-at-bullet))
  :config
  (when (fboundp 'set-fontset-font)      ; not in a terminal-only Emacs
    (set-fontset-font t ?◦ "DejaVu Sans Mono")))
;; }}}

;;;; Citations {{{
(use-package citar
  :after org
  :demand t
  :custom
  (citar-bibliography
   (list my/bibliography))
  (citar-notes-paths (list my/papers-notes-dir))
  (citar-library-file-extensions '("pdf")) ; only show PDF files
  (citar-file-additional-files-separator "-")
  (citar-file-open-functions '((t . citar-file-open-external)))
  (citar-at-point-function 'citar-dwim) ; RET opens the PDF
  (citar-default-action 'citar-open-files)
  (org-cite-insert-processor 'citar)
  (org-cite-follow-processor 'citar)
  (org-cite-activate-processor 'csl-activate)
  (org-cite-export-processors '((t bibtex))) ; \cite{key}
  :preface
  (defun my/citar-org-setup ()
    (cursor-sensor-mode 1)
    (org-cite-csl-activate-render-all)
    (citar-capf-setup))

  ;; Note files are named after the citation key, which can contain characters
  ;; that a file name can't.
  (defun my/citar-sanitize-key (key)
    "Turn citekey KEY into a safe file basename."
    (replace-regexp-in-string "[/\\\\:]" "_" key))

  (defun my/citar--note-files (&optional keys)
    "Return a hash table mapping each of KEYS to its note files.
KEYS defaults to every key in the bibliography. A note file is named after
its key, made safe by `my/citar-sanitize-key', optionally followed by
`citar-file-additional-files-separator' and more text."
    (let ((safe->key (make-hash-table :test #'equal))
          (result (make-hash-table :test #'equal))
          (sep citar-file-additional-files-separator))
      (dolist (key (or keys (hash-table-keys (citar-get-entries))))
        (puthash (my/citar-sanitize-key key) key safe->key))
      (dolist (dir citar-notes-paths)
        (when (file-directory-p dir)
          (dolist (file (directory-files dir t))
            (when (and (member (file-name-extension file) citar-file-note-extensions)
                       (file-regular-p file))
              ;; The key is the whole base name, or what comes before a
              ;; separator. Keys can contain the separator, so try each one.
              (let* ((base (file-name-base file))
                     (prefixes (list base))
                     (pos 0))
                (while (and sep (not (string-empty-p sep))
                            (string-match sep base pos))
                  (push (substring base 0 (match-beginning 0)) prefixes)
                  (setq pos (max (match-end 0) (1+ pos))))
                (when-let* ((key (seq-some (lambda (p) (gethash p safe->key)) prefixes)))
                  (push file (gethash key result))))))))
      result))

  (defun my/citar--has-note-files ()
    "Return a predicate telling whether a citation key has note files."
    (let ((notes (my/citar--note-files)))
      (unless (hash-table-empty-p notes)
        (lambda (key) (and (gethash key notes) t)))))

  (defun my/citar--create-note (key entry)
    "Open the note for KEY, creating it from ENTRY if it doesn't exist."
    (let ((file (or (car (gethash key (my/citar--note-files (list key))))
                    (expand-file-name
                     (concat (my/citar-sanitize-key key) "."
                             (car citar-file-note-extensions))
                     (car citar-notes-paths)))))
      (prog1 (find-file file)
        (unless (file-exists-p file)
          (funcall citar-note-format-function key entry)))))

  (defun my/citar-format-note (key entry)
    "Insert the note template for KEY and ENTRY into the current buffer."
    (ignore key)
    (let* ((template (citar--get-template 'note))
           (note-meta (when template (citar-format--entry template entry))))
      (insert "#+title: " (or note-meta "") "\n\n")
      (when (fboundp 'evil-insert) (evil-insert 1))))

  ;; List the newest references first
  (defun my/citar--parse-time-seconds (s)
    "Return sortable seconds for timestamp string S, or 0 if missing/unparsable."
    (or (and (stringp s)
             (not (string-empty-p s))
             (ignore-errors (float-time (date-to-time s))))
        0))

  (defun my/citar--make-sorter (candidates)
    "Return a sort function ordering CANDIDATES (display -> citekey hash) newest first."
    (let ((cache (make-hash-table :test #'equal)))
      (lambda (strings)
        (cl-flet ((ts (s)
                    (with-memoization (gethash s cache)
                      (let ((key (gethash s candidates)))
                        (if key
                            (my/citar--parse-time-seconds
                             (citar-get-value "timestamp" key))
                          0)))))
          ;; Stable sort: entries with equal/missing timestamps keep citar's order.
          (sort strings (lambda (a b) (> (ts a) (ts b))))))))

  (defun my/citar--add-sort-metadata (args)
    "Inject sort functions into `citar--completion-table' metadata."
    (pcase-let* ((`(,cands ,filter . ,meta) args)
                 (sorter (my/citar--make-sorter cands)))
      `(,cands ,filter
               (display-sort-function . ,sorter)
               (cycle-sort-function . ,sorter)
               ,@meta)))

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

  (defun my/citar-indicator (icon face function tag &rest props)
    "Return a citar indicator showing ICON in FACE when FUNCTION matches, as TAG.
PROPS, such as :height and :v-adjust, are passed to `nerd-icons-faicon'."
    (citar-indicator-create
     ;; The icon font has no bold version, so on the bold focused candidate
     ;; Emacs fakes one that is too wide for its slot and gets cut off.
     :symbol (let ((symbol (apply #'nerd-icons-faicon icon :face face props)))
               (add-face-text-property 0 (length symbol) '(:weight normal) nil symbol)
               symbol)
     :function function
     :padding " "
     :tag tag))

  ;; Citar lines up the icons with stretching spaces, which Vertico replaces
  ;; with plain ones, so rows with more icons were wider. Here an empty slot is
  ;; a space exactly as wide as its icon, and nothing needs to stretch.
  (defvar my/citar--icon-widths (make-hash-table :test #'equal)
    "Pixel width of each indicator icon, per frame font.")

  (defun my/citar--icon-width (icon)
    "Return the width of ICON in pixels in the selected frame."
    (let ((key (list icon (frame-char-width) (frame-char-height))))
      (or (gethash key my/citar--icon-widths)
          (puthash key (string-pixel-width icon) my/citar--icon-widths))))

  (defun my/citar-indicator-symbols (candidate)
    "Return the indicator icons for CANDIDATE, with empty slots of the same width."
    (mapconcat
     (lambda (indicator)
       (let ((icon (citar-indicator-symbol indicator)))
         (concat (if (string-match-p (citar-indicator-tag indicator) candidate)
                     icon
                   (propertize " " 'display
                               `(space :width (,(my/citar--icon-width icon)))))
                 (citar-indicator-padding indicator))))
     citar-indicators ""))
  :hook (org-mode . my/citar-org-setup)
  :config
  (require 'my-open-elsewhere-citar)    ; own library
  (setf (alist-get 'note citar-templates)
        "${title} (${author editor:%etal}, ${year issued date})")
  (setq citar-note-format-function #'my/citar-format-note
        citar-indicators
        (list (my/citar-indicator "nf-fa-file_pdf_o" 'nerd-icons-green #'citar-has-files "has:files"
                                  :v-adjust -0.05)
              (my/citar-indicator "nf-fa-link" 'nerd-icons-orange #'citar-has-links "has:links"
                                  :height 0.8)
              (my/citar-indicator "nf-fa-sticky_note_o" 'nerd-icons-blue #'citar-has-notes "has:notes"
                                  :height 0.95 :v-adjust -0.01)
              (my/citar-indicator "nf-fa-circle_o" 'nerd-icons-green #'citar-is-cited "is:cited"
                                  :height 0.9 :v-adjust -0.01)))
  (advice-add 'citar--make-indicator-symbols :override #'my/citar-indicator-symbols)
  ;; Citar's own note source, with keys made safe for file names.
  (citar-register-notes-source
   'my/citar-files
   (list :name "Notes"
         :category 'file
         :items #'my/citar--note-files
         :hasitems #'my/citar--has-note-files
         :open #'find-file
         :create #'my/citar--create-note
         :transform #'file-name-nondirectory))
  (setq citar-notes-source 'my/citar-files)
  (advice-add 'citar--completion-table :filter-args #'my/citar--add-sort-metadata))

;; Show citations as they will look when exported
(use-package oc-csl-activate
  :ensure (org-cite-csl-activate :host github :repo "andras-simonyi/org-cite-csl-activate"
                                 :main "oc-csl-activate.el")
  :after citar
  :demand t
  :custom (org-cite-csl-activate-use-citar-cache t)
  :preface
  (defun my/org-cite-csl-activate--sensor-fun (_event prev motion)
    "Keep rendered citations visible on hover."
    (when (eq motion 'left)
      (let* ((pos prev)
             (citation (org-cite-csl-activate--get-citation pos)))
        (pcase-let ((`(,beg . ,end)
                     (org-cite-csl-activate--get-boundaries pos)))
          (when (and beg end citation)
            (org-cite-csl-activate--fontify-rendered citation beg end))))))
  :config
  (setq org-cite-csl--fallback-style-file
        (expand-file-name "styles/chicago-manual-of-style-17th-edition-edited-title.csl" my/zotero-dir))
  (advice-add 'org-cite-csl-activate--sensor-fun :override
              #'my/org-cite-csl-activate--sensor-fun))

(use-package citar-embark
  :after (citar embark)
  :demand t
  :preface
  (defun my/focus-zotero-entry (cite-key)
    "Show CITE-KEY in Zotero and focus its window."
    (citar-open-entry-in-zotero cite-key)
    (start-process-shell-command "" nil "i3-msg '[title=\"Zotero$\"] focus'"))
  :config
  (citar-embark-mode 1)
  (defvar-keymap my/embark-citar-map
    :doc "Actions for citations."
    :parent citar-embark-map
    "z" #'my/focus-zotero-entry)
  (add-to-list 'embark-keymap-alist '(citar-citation . my/embark-citar-map))
  (keymap-set citar-embark-map "T" #'my/citar-transclude-notes)
  ;; Transclude the notes of several selected references at once
  (add-to-list 'embark-multitarget-actions #'my/citar-transclude-notes))
;; }}}

;;;; Graph {{{
;; org-roam is only here for org-roam-ui. It is loaded, and its index brought up
;; to date, when the graph is first opened with `org-roam-ui-mode'.
(use-package org-roam
  :defer t
  :custom (org-roam-directory my/notes-dir)
  :config (org-roam-db-autosync-mode 1))

(use-package org-roam-ui
  :defer t
  :custom
  (org-roam-ui-sync-theme t)
  (org-roam-ui-follow t)
  (org-roam-ui-update-on-save t)
  (org-roam-ui-open-on-start t)
  (org-roam-ui-ref-title-template "%^{title} (%^{author-abbrev}, %^{year})"))

;; Titles of papers in the graph
(use-package org-roam-bibtex
  :after org-roam
  :custom
  (bibtex-completion-bibliography
   (list my/bibliography)))
;; }}}

;;;; Calendar and notifications {{{
(use-package calfw-org
  :commands calfw-org-open-calendar
  :custom (calfw-read-date-command 'calfw-org-read-date-command)
  :preface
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
  :config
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

;; Desktop notifications for appointments in the agenda
(use-package appt
  :ensure nil
  :after org
  :demand t
  :custom
  (appt-message-warning-time 10)        ; first warning, in minutes before
  (appt-display-interval 5)             ; and then every 5 minutes
  (appt-display-mode-line nil)
  (appt-display-format 'window)         ; use the function below
  (appt-disp-window-function #'my/appt-display)
  :preface
  (defun my/appt-notify (title msg)
    "Show a notification that goes to the next scheduled task when clicked."
    (start-process-shell-command
     "appt" nil
     (format "[[ $(dunstify %s %s --appname emacs_org --action='action,label') == 'action' ]] && source $HOME/.bashrc.d/functions.bash && goto_window '^emacs_org$' && emacsclient -e '(my/org-goto-next-scheduled)'"
             (shell-quote-argument title) (shell-quote-argument msg))))

  (defun my/appt-display (minutes _time msg)
    "Notify of MSG, due in MINUTES. Both are lists if there are several."
    (cl-mapc (lambda (min text)
               (my/appt-notify (format "%s minutes" min) (substring-no-properties text)))
             (ensure-list minutes) (ensure-list msg))
    (message nil))

  (defun my/appt-update ()
    "Read the appointments from the agenda files again."
    (let ((inhibit-message t))
      (setq appt-time-msg-list nil)
      (org-agenda-to-appt)))
  :config
  (appt-activate 1)
  (run-at-time nil (* 15 60) #'my/appt-update))
;; }}}

;;;; Transclusion and context notes {{{
;; Insert text content using links
(use-package org-transclusion
  :after org
  :commands (org-transclusion-add org-transclusion-add-all org-transclusion-remove
                                  org-transclusion-remove-all)
  :custom (org-transclusion-exclude-elements '(property-drawer planning))
  :preface
  (defun my/maybe-enable-org-transclusion ()
    "Enable transclusion only in files that have #+transclude:."
    (when (save-excursion
            (goto-char (point-min))
            (re-search-forward "^#\\+transclude:" nil t))
      (org-transclusion-mode 1)))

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
        (local-set-key (kbd "C-c C-c") #'my/org-transclusion-edit-finish))
      (pop-to-buffer edit-buf)))

  (defun my/org-transclusion-edit-finish ()
    "Save the source and close the edit buffer."
    (interactive)
    (save-buffer)
    (kill-buffer-and-window))

  ;; `org-transclusion-mode' adds line-prefix and wrap-prefix, which
  ;; org-indent draws indentation with, to `yank-excluded-properties'. Yanked
  ;; text then loses its indentation until the next edit. Take them out again;
  ;; transclusion's own properties stay excluded.
  (defun my/org-transclusion-keep-indent-props ()
    "Keep the indentation of yanked text while `org-transclusion-mode' is on."
    (when (and org-transclusion-mode (listp yank-excluded-properties))
      (setq-local yank-excluded-properties
                  (seq-difference yank-excluded-properties
                                  '(line-prefix wrap-prefix)))))
  :hook ((org-mode . my/maybe-enable-org-transclusion)
         (org-transclusion-mode . my/org-transclusion-keep-indent-props))
  :config
  ;; Support org-indent-mode
  (add-to-list 'org-transclusion-extensions 'org-transclusion-indent-mode)
  (require 'org-transclusion-indent-mode)
  (org-transclusion-indent-mode 1)
  (keymap-set org-transclusion-map "E" #'my/org-transclusion-edit-source))

;; Local package
(use-package context-notes
  :ensure nil
  :commands (context-notes-request      ; called by the toggle script
             context-notes-cancel
             context-notes-here
             context-notes-tag-last)
  :custom
  (context-notes-rules
   '(("vd" ("data_format_tools.org" "Multi-format" "View" "Bindings"))
     ("file:COMMIT_EDITMSG" ("git.org" "Guidelines"))
     ("dir:references" ("reading.org" "In papers"))
     ("jupyter-notebook" ("jupyter_notebook.org")))))
;; }}}
;; }}}

;;; Elfeed {{{
(use-package elfeed
  :commands elfeed
  :custom
  (elfeed-search-title-max-width 80)
  (elfeed-search-remain-on-entry t)
  (elfeed-search-face-alist '((unread elfeed-search-unread-title-face)
                              (self_host elfeed-test)))
  (elfeed-search-sort-function #'my/elfeed-sort)
  :preface
  (defface my/elfeed-search-authors-face
    '((t :foreground "gold4"))
    "Face for the authors in the search buffer."
    :group 'elfeed)

  (defun my/elfeed--number-in (regexp text)
    "Return the number matched by group 1 of REGEXP in TEXT, or nil."
    (when (and text (string-match regexp text))
      (string-to-number (match-string 1 text))))

  (defun my/elfeed-parse-metadata (entry)
    "Store the points, comments and citations mentioned in ENTRY."
    (let* ((feed (elfeed-entry-feed entry))
           (url (or (elfeed-feed-url feed) ""))
           (title (or (elfeed-feed-title feed) ""))
           (content (elfeed-deref (elfeed-entry-content entry))))
      (pcase-dolist
          (`(,key . ,regexp)
           (cond
            ((string= url "https://hnrss.org/frontpage")
             '((:points . "Points: \\([0-9]+\\)")
               (:comments . "# Comments: \\([0-9]+\\)")))
            ((string-match-p "lemmy" url)
             '((:points . "\\([0-9]+\\) points")
               (:comments . "\\([0-9]+\\) comments")))
            ((string-match-p "Semantic Scholar Query" title)
             '((:citations_num . "<b># Citations:</b> \\([0-9]+\\)")
               (:influential_citations_num . "<b># Influential Citations:</b> \\([0-9]+\\)")
               (:references_num . "<b># References:</b> \\([0-9]+\\)")))))
        (when-let* ((number (my/elfeed--number-in regexp content)))
          (elfeed-meta--put entry key number)))))

  (defun my/elfeed-entry-capture-show ()
    "Capture the selected entry in Org, and show it."
    (interactive)
    (let ((entry (elfeed-search-selected :single)))
      (start-process-shell-command
       "org_capture" nil
       (format "org_capture %s %s"
               (shell-quote-argument (elfeed-entry-link entry))
               (shell-quote-argument (elfeed-entry-title entry))))
      (elfeed-search-show-entry entry)))

  (defun my/elfeed-search-untag-unread-all-no-confirm ()
    "Untag `unread' from all entries in the list, like C-u, without confirmation."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (elfeed-search-untag-unread))))

  (defun my/elfeed-relative-time (timestamp)
    "Format TIMESTAMP as the time since then, like 3d, 5h or 12m."
    (let ((minutes (/ (- (float-time) timestamp) 60)))
      (cond ((>= minutes 1440) (format "%dd" (/ minutes 1440)))
            ((>= minutes 60) (format "%dh" (/ minutes 60)))
            ((>= minutes 1) (format "%dm" minutes))
            (t "<1m"))))

  (defun my/elfeed-search-print (entry)
    "Print ENTRY to the buffer."
    (cl-flet ((column (text min max)
                (elfeed-format-column
                 (truncate-string-to-width text max nil nil "…")
                 (elfeed-clamp min (string-width text) max)
                 :left))
              (number (key) (or (elfeed-meta entry key) 0)))
      (let* ((title (or (elfeed-meta entry :title) (elfeed-entry-title entry) ""))
             (feed (elfeed-entry-feed entry))
             (feed-title (or (and feed (or (elfeed-meta feed :title) (elfeed-feed-title feed)))
                             ""))
             (papers (string= feed-title "Papers"))
             (points (elfeed-meta entry :points))
             (comments (elfeed-meta entry :comments))
             (authors (mapconcat (lambda (author) (or (plist-get author :name) ""))
                                 (elfeed-meta entry :authors) ", "))
             (metadata
              (cond
               ((and points comments) (format "%4d  %4d 󰻞  " points comments))
               (points (format "%4d   " points))
               (comments (format "%4d 󰻞  " comments))
               (papers (format "%3d (%d) 󰄠 %3d 󰄝  " (number :citations_num)
                               (number :influential_citations_num) (number :references_num)))
               (t "")))
             (tags (format "(%s)" (mapconcat #'symbol-name (elfeed-entry-tags entry) ","))))
        (insert (propertize (column (my/elfeed-relative-time
                                     (float-time (elfeed-entry-date entry)))
                                    3 3)
                            'face 'elfeed-search-date-face)
                " "
                (column metadata 18 18))
        (unless papers
          (insert (propertize (column feed-title 16 20) 'face 'elfeed-search-feed-face) " "
                  (propertize (column tags 18 30) 'face 'elfeed-search-tag-face) " "))
        (let ((width (elfeed-clamp elfeed-search-title-min-width
                                   (- (window-width) 10 elfeed-search-trailing-width)
                                   150)))
          (insert (propertize (elfeed-format-column
                               (truncate-string-to-width title 150 nil nil "…") width :left)
                              'face (elfeed-search--faces (elfeed-entry-tags entry))
                              'kbd-help title)
                  "  "
                  (propertize (column authors 16 79)
                              'face 'my/elfeed-search-authors-face 'kbd-help authors))))))

  (defun my/elfeed-sort (a b)
    "Sort entries A and B on feed title, and then newest first."
    (let ((title-a (or (elfeed-feed-title (elfeed-entry-feed a)) ""))
          (title-b (or (elfeed-feed-title (elfeed-entry-feed b)) "")))
      (if (string= title-a title-b)
          (> (elfeed-entry-date a) (elfeed-entry-date b))
        (string< title-a title-b))))
  :init
  (custom-set-faces
   '(elfeed-search-date-face ((t (:foreground "blue1")))))
  :config
  (setq elfeed-search-print-entry-function #'my/elfeed-search-print)
  (add-hook 'elfeed-new-entry-hook #'my/elfeed-parse-metadata)
  (evil-collection-define-key 'normal 'elfeed-search-mode-map
    (kbd "r") #'elfeed-search-clear-filter
    (kbd "C") #'my/elfeed-entry-capture-show
    (kbd "o") #'elfeed-search-browse-url
    (kbd "A") #'my/elfeed-search-untag-unread-all-no-confirm
    (kbd "q") #'save-buffers-kill-terminal
    (kbd "gj") #'elfeed-goodies/split-show-next
    (kbd "gk") #'elfeed-goodies/split-show-prev
    (kbd "M-n") #'scroll-other-window
    (kbd "M-p") #'scroll-other-window-down))

;; The feeds are listed in an Org file
(use-package elfeed-org
  :after elfeed
  :demand t
  :custom (rmh-elfeed-org-files (list (concat my/notes-dir "feeds.org")))
  :config (elfeed-org))

;; Show entries in a pane below the list
(use-package elfeed-goodies
  :after elfeed
  :demand t
  :custom
  (elfeed-goodies/entry-pane-position 'bottom)
  (elfeed-goodies/switch-to-entry nil)
  (elfeed-goodies/feed-source-column-width 50)
  (elfeed-goodies/tag-column-width 50)
  (elfeed-show-entry-switch #'elfeed-goodies/switch-pane)
  (elfeed-show-entry-delete #'elfeed-goodies/delete-pane))
;; }}}

;;; Menus {{{
(use-package which-key
  :ensure nil
  :custom
  (which-key-idle-delay 1)
  (which-key-max-display-columns 3)
  :config (which-key-mode 1))

;; M-u is the prefix argument, because C-u scrolls
(use-package emacs
  :ensure nil
  :bind (("M-u" . universal-argument)
         :map universal-argument-map
         ("M-u" . universal-argument-more)))

;;;; Keys that open them {{{
;; SPC is the main menu and , the one for Org. In insert state: M-SPC and M-,
(use-package general
  :preface
  (defun my/local-leader-org ()
    (general-define-key :states '(normal visual motion) :keymaps 'local
                        "," #'org-hydra/body)
    (general-define-key :states 'insert :keymaps 'local
                        "M-," #'org-hydra/body))

  (defun my/local-leader-markdown ()
    (general-define-key :states '(normal visual motion) :keymaps 'local
                        "," #'markdown-hydra/body)
    (general-define-key :states 'insert :keymaps 'local
                        "M-," #'markdown-hydra/body))

  (defun my/local-leader-agenda ()
    (general-define-key :states '(normal visual motion) :keymaps 'local
                        "," #'agenda-hydra/body))
  :hook ((org-mode . my/local-leader-org)
         (markdown-ts-mode . my/local-leader-markdown)
         (org-agenda-mode . my/local-leader-agenda))
  :demand t
  :config
  ;; Override the keys of all modes
  (general-override-mode 1)
  (general-define-key :states '(normal visual motion) :keymaps 'override
                      "SPC" #'main-hydra/body)
  (general-define-key :states 'insert :keymaps 'global
                      "M-SPC" #'main-hydra/body)
  (general-define-key :states 'normal :keymaps 'override
                      "C-h" #'evil-window-left
                      "C-j" #'evil-window-down
                      "C-k" #'evil-window-up
                      "C-l" #'evil-window-right)
  (general-define-key :states 'normal
                      "g:" #'goto-last-change))
;; }}}

;;;; Commands used in them {{{
(defun my/reload-init ()
  "Load this file again, and apply the configuration of all packages."
  (interactive)
  (load user-init-file)
  (elpaca-process-queues))

(defun my/save-quietly ()
  "Save this buffer without a message."
  (interactive)
  (let ((inhibit-message t)) (save-buffer)))

(defun my/save-and-close ()
  "Save this buffer and close the window, or Emacs if it is the last one."
  (interactive)
  (my/save-quietly)
  (if (one-window-p)
      (save-buffers-kill-emacs)
    (delete-window)))

(defun my/active-minor-modes ()
  "Return a list of active minor-mode symbols."
  (cl-loop for mode in minor-mode-list
           if (and (boundp mode) (symbol-value mode))
           collect mode))

(defun my/find-files ()
  "Fuzzy-find files in the project or current directory, with preview."
  (interactive)
  (require 'consult)
  (let* ((project (project-current))
         (default-directory (expand-file-name
                             (if project (project-root project)
                               default-directory)))
         (completion-category-overrides '((file (styles flex)))))
    (find-file
     (consult--read
      (process-lines "fd" "--type" "f" "--hidden"
                     "--exclude" ".git" "--color=never")
      :prompt "Files: "
      :category 'file
      :require-match t
      :state (consult--file-preview)
      :preview-key '(:debounce 0.2 any)))))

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

(defun my/clone-indirect-buffer-new-frame ()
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

(defun my/kill-other-file-buffers ()
  "Kill all file-visiting buffers except the current one."
  (interactive)
  (dolist (buf (delq (current-buffer) (buffer-list)))
    (when (buffer-file-name buf)
      (kill-buffer buf)))
  (delete-other-windows))

(defun my/org-tree-to-indirect-buffer-new-frame (&optional arg)
  "Open subtree in a new frame as an indirect buffer (always a new frame)."
  (interactive "P")
  (let ((org-indirect-buffer-display 'new-frame))
    (org-tree-to-indirect-buffer arg)))

(defun my/org-columns-buffer ()
  (interactive)
  (let ((current-prefix-arg 4)) (call-interactively 'org-columns)))

(defun my/org-toggle-checkbox-item ()
  "Add or remove a checkbox on the item at point (like C-u C-c C-c).
With an active region, apply to every item in the region."
  (interactive)
  (org-toggle-checkbox '(4)))

(defun my/org-toggle-checkbox-list ()
  "Add or remove radio checkboxes on the whole list (like C-u C-c C-x C-r)."
  (interactive)
  (org-toggle-radio-button '(4)))

(defun my/org-images-shown-p ()
  "Return non-nil if the buffer shows any link previews."
  (seq-some #'overlay-buffer org-link-preview-overlays))

(defun my/org-toggle-images ()
  "Toggle image previews in the whole buffer.
Replaces `org-toggle-inline-images', which Org is going to remove."
  (interactive nil org-mode)
  (if (my/org-images-shown-p)
      (org-link-preview-clear)
    (org-link-preview-region t)))

(defun my/org-toggle-previews ()
  "Toggle link previews and the rendering of tables."
  (interactive nil org-mode)
  (call-interactively #'org-link-beautify-mode)
  (call-interactively #'org-table-widget-mode)
  (if org-link-beautify-mode
      (org-link-preview-region t)
    (org-link-preview-clear)))

(defun my/open-org-files ()
  "Return a list of files from open buffers that are in org-mode with an active element cache."
  (seq-filter
   (lambda (file)
     (with-current-buffer (find-buffer-visiting file)
       (and (derived-mode-p 'org-mode)
            org-element-use-cache)))
   (delq nil (mapcar #'buffer-file-name (buffer-list)))))

(defun my/consult-yasnippet ()
  "Switch to insert state, then pick and expand a snippet."
  (interactive)
  (evil-insert-state)
  (call-interactively #'consult-yasnippet))
;; }}}

;;;; General {{{
(defhydra main-hydra (:exit t :idle 1)
  (" '" vertico-repeat "resume last search" :column " general")
  (" H" help-hydra/body "help")
  (" x" my/scratch-buffer-other "scratch")
  (" o" indirect-open-hydra/body "indirect open")
  (" c" kill-buffer-and-window "close buffer & window")
  (" f" find-hydra/body "find")
  (" a" docgen "annotation")
  (" b" buffers-hydra/body "Buffers")
  (" e" toggle-plugins/body "toggle plugins")
  (" l" lsp-hydra/body "LSP")
  (" u" toggle-hydra/body "Toggle")
  (" g" git-hydra/body "git")
  (" y" snippet-hydra/body  "snippets")
  ;; Exit Emacs (1 window) or window (>1 window)
  (" q" evil-quit-all "Exit Emacs")
  (" Q" my/save-and-close "Save and close window, or Emacs")
  (" w" my/save-quietly "Save buffer")
  ("ss" my/reload-init "source rc"))

(defhydra toggle-plugins (:exit t :idle 1)
  (" u" vundo "undo tree")
  (" s" (progn (split-window-below) (find-file user-init-file)) "edit rc"))

(defhydra snippet-hydra (:exit t)
  ("y" my/consult-yasnippet "insert")
  ("n" yas-new-snippet "new")
  ("e" yas-visit-snippet-file "edit")
  ("r" yas-reload-all "reload"))

(defhydra indirect-open-hydra (:exit t :idle 1)
  (" b" (clone-indirect-buffer nil t) "open in new buffer")
  (" f" (my/clone-indirect-buffer-new-frame) "open in new frame"))

(defhydra buffers-hydra (:exit t :idle 1)
  (" O" my/kill-other-file-buffers "Remove other buffers"))

(defhydra find-hydra (:exit t :idle 1)
  (" b" consult-buffer "Buffer")
  (" f" my/find-files "File")
  (" r" recentf-open "Recent file")
  (" u" consult-vundo "Undo history")
  (" s" sudo-edit "This file as root")
  (" S" sudo-edit-find-file "File as root")
  (" t" consult-line "Text in buffer")
  (" T" consult-ripgrep "Text in directory"))

(defhydra lsp-hydra (:exit t :hint nil :idle 1)
  (" w" my/eglot-toggle-workspace-diagnostics "Between workspace & OpenFilesOnly diagnostics" :column " Toggle")
  (" k" eldoc-doc-buffer "Eldoc buffer")
  (" v" global-flycheck-annotate-mode "Visual text")
  (" i" eglot-inlay-hints-mode "Inlay hints")
  (" h" eglot-show-call-hierarchy "Show call hierarchy")
  (" D" consult-flycheck "Diagnostics" :column "Search")
  (" s" my/symbol-tree "Symbols")
  (" t" consult-todo-all "TODOs buffers")
  (" T" consult-todo-project "TODOs project")
  (" r" eglot-rename "Rename symbol" :column " Actions")
  (" f" apheleia-format-buffer "Format buffer")
  (" a" eglot-code-actions "Code action")
  )

(defhydra toggle-hydra (:exit t :hint nil :idle 1)
  (" d" flycheck-mode "Diagnostics" :column " LSP")
  (" f" apheleia-global-mode "Autoformatting"))

(defhydra git-hydra (:exit t :hint nil :idle 1)
  (" r" git-gutter:revert-hunk "revert hunk" :column " hunk")
  (" s" git-gutter:stage-hunk "stage hunk")
  (" p" git-gutter:popup-hunk "preview hunk")
  (" k" git-gutter:previous-hunk "previous hunk")
  (" j" git-gutter:next-hunk "next hunk")
  (" S" magit-file-stage "stage buffer" :column " buffer")
  (" d" vc-diff "show file diff" :column " buffer")
  (" D" helm-hunks "Diff hunks" :column " navigation")
  (" R" vc-revert "revert file" :column " hunk")
  (" U" magit-file-unstage "unstage buffer")
  (" g" magit-status "status" :column " magit")
  (" c" magit-commit "commit")
  (" C" magit-show-commit "show commit")
  (" L" magit-log-buffer-file "log")
  (" o" browse-at-remote "browse at remote")
  ;; C-j C-k previous/forward historic version
  (" t" git-timemachine-toggle "toggle" :column " timemachine"))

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
  (" o" apropos-user-option "option")
  (" e" apropos-value "value"))
;; }}}

;;;; Markdown {{{
(defhydra markdown-hydra (:hint nil :exit t :idle 1)
  (" l t" my/markdown-toggle-rendering "Toggle markup" :column " preview")
  (" p" md-live-preview-mode "Live preview" :column " preview")
  (" t i" markdown-ts-toc-insert-template "Insert" :column " Table of content")
  (" t g" markdown-ts-toc-generate "Generate" :column " Table of content")
  (" t a" markdown-ts-toc-update-before-save-mode "Generate on save mode" :column " Table of content")
  (" g g" consult-outline "Headlines" :column " Navigate")
  (" e"   markdown-ts-convert "to file" :column " Export"))
;;;; }}}

;;;; Org {{{
(defhydra org-hydra (:hint nil :exit t :idle 1 )
  (" *" org-ctrl-c-star "make header" :column " org")
  (" -" org-ctrl-c-minus "make item")
  (" [" my/org-toggle-checkbox-item "checkbox: item")
  (" (" my/org-toggle-checkbox-list "checkbox: whole list")
  (" B" citar-open "BibTex")
  (" c" org-clock-hydra/body "clock")
  (" C" calfw-org-open-calendar "calendar block view")
  (" x" (org-capture nil "d") "capture")
  (" u" org-utility-hydra/body "org utility")
  (" s" my/org-sort "org sort")
  (" t" org-transclusion-hydra/body "transclusion")
  (" f" org-find-hydra/body "find")
  (" m" org-maintenance-hydra/body "maintenance")
  (" o" org-indirect-open-hydra/body "indirect open")
  (" R" org-refile-hydra/body "refile")
  (" l" org-links-hydra/body "links")
  (" a" org-agenda "agenda")
  (" A" (org-agenda nil "a") "default agenda")
  (" p" org-set-property "set property")
  (" P" hydra-present/body "Presentation")
  (" g" org-goto-hydra/body "goto hydra")
  (" b" org-cite/body "citations"))

(defhydra org-clock-hydra (:exit t :hint nil :idle 1)
  (" i" org-clock-in "in" :column "clock")
  (" o" org-clock-out "out")
  (" d" my/org-clock-out-done "done")
  (" t" my/org-toggle-last-clock "toggle")
  (" c" org-clock-cancel "cancel")
  (" g" org-clock-goto "goto" :column "")
  (" e" org-set-effort "effort")
  (" m" org-clock-modify-effort-estimate "modify current effort")
  (" r" my/consult-clock-in "recent tasks")
  (" R" org-clock-report "report")
  (" D" org-clock-display "display subtree times")
  (" v" my/org-columns-buffer "column view"))

(defhydra org-goto-hydra (:exit t :idle 1)
  (" g" consult-org-heading "file" :column "headings in file")
  (" G" (consult-ripgrep my/notes-dir "#^\\*+ #") "headings in every org file")
  (" B" (consult-org-heading t (my/open-org-files)) "headings in buffers")
  (" a" consult-org-agenda "headings in agenda")
  (" w" (my/consult-org-agenda-by-schedule "TODO<>\"DONE\"+TODO<>\"CANCELED\"+DEADLINE<\"<+7d>\"|TODO<>\"DONE\"+TODO<>\"CANCELED\"+SCHEDULED<\"<+7d>\"") "Tasks deadline/scheduled in one week")
  (" n" (my/consult-org-agenda-by-priority "TODO=\"NEXT\"") "NEXT tasks")
  (" r" org-refile-goto-last-stored "last refiled" :column "files")
  (" c" (find-file (concat my/notes-dir "capture.org")) "capture.org")
  (" i" (find-file (concat my/notes-dir "ideas.org")) "ideas.org")
  (" p" (find-file (concat my/notes-dir "projects.org")) "projects.org")
  (" t" (find-file (concat my/notes-dir "tasks.org")) "tasks.org"))

(defhydra org-transclusion-hydra (:exit t :idle 1)
  (" e" my/org-transclusion-edit-source "Edit" :column "")
  (" a" org-transclusion-add "Add")
  (" A" org-transclusion-add-all "Add all")
  (" r" org-transclusion-remove "Remove")
  (" R" org-transclusion-remove-all "Remove all")
  (" m" org-transclusion-transient-menu "Transient menu")
  (" n" my/citar-transclude-notes "Add paper notes transclusions"))

(defhydra org-indirect-open-hydra (:exit t :idle 1)
  (" b" (progn (org-tree-to-indirect-buffer) (other-window 1)) "open in new buffer")
  (" f" (my/org-tree-to-indirect-buffer-new-frame) "open in new frame"))

(defhydra org-find-hydra (:exit t :idle 1)
  (" f" my/node-find "find node"))

(defhydra org-utility-hydra (:exit t :idle 1)
  (" i" my/node-insert "insert node" :column " node")
  (" b" my/org-backlinks "node backlinks" :column " links")
  (" B" (my/org-backlinks t) "file backlinks")
  (" f" my/org-forward-links "node forwardlinks")
  (" F" (my/org-forward-links t) "file forwardlinks")
  (" s" my/org-backlinks-node "node sidecar" :column " sidecar")
  (" S" my/org-backlinks-file "file sidecar")
  (" g" org-roam-ui-mode "graph" :column " ")
  (" h" org-id-get-create "make a heading a node")
  (" a" my/node-add-alias "add alias")
  (" A" my/node-remove-alias "remove alias"))

(defhydra org-maintenance-hydra (:exit t :idle 1)
  (" f" org-link-maint-consult "Find links with broken links or outdated description")
  (" u" org-link-maint-fix "Fix links interactively")
  (" U" (org-link-maint-fix t) "Fix links"))

(defhydra org-refile-hydra (:exit t :idle 1)
  (" ." my/org-refile-to-file "to current file" :column " refile to file")
  (" c" my/org-refile-to-running-clock "to clocked")
  (" t" (org-refile nil nil (list nil (concat my/notes-dir "tasks.org"))) "to tasks.org")
  (" i" (my/org-refile-to-file nil (concat my/notes-dir "ideas.org")) "to ideas.org")
  (" p" (my/org-refile-to-file nil (concat my/notes-dir "projects.org")) "to projects.org")
  (" a" my/org-refile-with-preview "to all files")
  (" T" org-ql-refile "Using text" :column "refile using")
  (" v" avy-org-refile-as-child "Using visible headline")
  (" l" my/org-refile-to-last "To last headline")
  (" g" org-refile-goto-last-stored "goto refile" :column ""))

(defhydra org-links-hydra (:exit t :idle 1)
  (" y" my/org-yank-heading-link "Yank heading using ID, or CUSTOM_ID (if they exist) then heading" :column " links")
  (" Y" my/org-yank-heading-custom-id-link "Yank heading using ID or create CUSTOM_ID yank using it" :column " links")
  (" h" org-id-get-create "Create ID for a heading" :column "links")
  (" e" org-insert-link "edit" :column " links") ; Edit link if it exists at point
  (" t" my/org-toggle-previews "toggle previews and tables"))

(defhydra org-cite (:exit t :hint nil :idle 1)
  (" i" org-cite-insert "insert cite")
  (" b" my/org-citar-cited-by-here "notes & papers citing paper")
  (" o" (citar-open-files (file-name-base (buffer-file-name))) "Open file for the citar note in current buffer")
  (" W" my/org-citar-where-cited-here "where/locations citing paper")
  (" f" my/org-citar-cites-here "node forwardlinks")
  (" F" (my/org-citar-cites-here t) "file forwardlinks"))

(defhydra agenda-hydra (:exit t :idle 1)
  (" g" org-goto-hydra/body "goto hydra" :column " org")
  (" r" org-utility-hydra/body "org-utility")
  (" R" org-refile-hydra/body "refile")
  (" c" agenda-clock-hydra/body "clock" :column " agenda")
  (" v" agenda-view-hydra/body "view")
  (" l" org-agenda-log-mode "log")
  (" f" org-agenda-follow-mode "follow"))

(defhydra agenda-clock-hydra (:exit t :idle 1)
  (" a" org-retroclock "add")
  (" c" org-agenda-clock-cancel "cancel")
  (" g" org-agenda-clock-goto "goto")
  (" i" org-agenda-clock-in "in")
  (" o" org-agenda-clock-out "out")
  (" v" org-agenda-columns "column view")
  (" r" my/consult-clock-in "recent tasks")
  (" R" org-agenda-clockreport-mode "report"))

(defhydra agenda-view-hydra (:exit t :idle 1)
  (" d" org-agenda-day-view "day")
  (" w" org-agenda-week-view "week")
  (" m" org-agenda-month-view "month")
  (" y" org-agenda-year-view "year"))
;; }}}

;;;; Presenting {{{
;; Show one heading at a time: j and k move, q quits
(defun my/present--narrow ()
  "Narrow to the current heading's own text, excluding sub-headings."
  (org-back-to-heading t)
  (let ((beg (point))
        (end (save-excursion (outline-next-heading) (point))))
    (narrow-to-region beg end)
    (org-fold-show-entry)
    (when (bound-and-true-p org-table-widget-mode)
      (org-table-widget-refresh))))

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
(defvar my/present--blink nil)

(defhydra hydra-present (:color amaranth
                                :body-pre (progn (setq hydra-is-helpful nil)
                                                 (global-hl-line-mode -1)
                                                 (setq my/present--blink blink-cursor-mode)
                                                 (blink-cursor-mode -1)
                                                 (internal-show-cursor nil nil)
                                                 (my/present--narrow)
                                                 (text-scale-set 3))
                                :post (progn (setq hydra-is-helpful t)
                                             (global-hl-line-mode 1)
                                             (internal-show-cursor nil t)
                                             (when my/present--blink (blink-cursor-mode 1))
                                             (widen)
                                             (text-scale-set 0)))
  ("j" my/present-next)
  ("k" my/present-prev)
  ("+" text-scale-increase)
  ("-" text-scale-decrease)
  ("q" nil :color blue))
;; }}}
;; }}}

;;; init.el ends here
