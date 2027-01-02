;;; dotfile-modes.el --- Major modes for assorted dotfiles -*- lexical-binding: t; -*-

;; Keywords: languages, faces

;;; Commentary:

;; Syntax highlighting for config files that Emacs has no mode for:
;;
;;   kitty.conf           `kitty-conf-mode'
;;   mbsyncrc, isyncrc    `mbsync-mode'
;;   neomuttrc, muttrc    `neomuttrc-mode'
;;   mailcap              `mailcap-mode'
;;   zathurarc            `zathurarc-mode'
;;   dunstrc              `dunstrc-mode'
;;
;; The modes and their `auto-mode-alist' entries are autoloaded, so
;; installing the package is enough; there is nothing to require.

;;; Code:

;;;; kitty.conf

(defvar kitty-conf-mode-syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?_ "_" st)
    (modify-syntax-entry ?\" "." st)
    (modify-syntax-entry ?\n ">" st)
    st))

(defvar kitty-conf-font-lock-keywords
  '(("^[ \t]*\\(\\(?:glob\\|env\\|gen\\)?include\\)\\_>[ \t]+\\(.*\\)"
     (1 font-lock-preprocessor-face) (2 font-lock-string-face))
    ("^[ \t]*\\(map\\|mouse_map\\)[ \t]+\\(?:--[^ \t\n]+[ \t]+\\)*\\([^ \t\n]+\\)\\(?:[ \t]+\\([^ \t\n]+\\)\\)?"
     (1 font-lock-keyword-face) (2 font-lock-constant-face)
     (3 font-lock-function-name-face nil t))
    ("^[ \t]*\\([a-z][a-z0-9_]*\\)\\_>" 1 font-lock-variable-name-face)
    ("[ \t]\\(#[[:xdigit:]]\\{3,12\\}\\)\\_>" 1 font-lock-constant-face)
    ("[ \t]\\(yes\\|no\\|none\\|auto\\)\\_>" 1 font-lock-builtin-face)
    ("[ \t]\\(-?[0-9]+\\(?:\\.[0-9]+\\)?\\)\\_>" 1 font-lock-constant-face)))

;;;###autoload
(define-derived-mode kitty-conf-mode prog-mode "Kitty"
  "Major mode for kitty terminal configuration files."
  (setq-local comment-start "# ")
  (setq-local comment-start-skip "#+[ \t]*")
  ;; In kitty, # starts a comment only at the beginning of a line.
  (setq-local syntax-propertize-function
              (syntax-propertize-rules ("^[ \t]*\\(#\\)" (1 "<"))))
  (setq-local font-lock-defaults '(kitty-conf-font-lock-keywords)))

;;;###autoload
(add-to-list 'auto-mode-alist '("/kitty/.*\\.conf\\'" . kitty-conf-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/kitty\\.conf\\'" . kitty-conf-mode))

;;;; mbsyncrc / isyncrc

(defvar mbsync-font-lock-keywords
  `((,(concat "^[ \t]*\\("
              (regexp-opt '("IMAPAccount" "IMAPStore" "MaildirStore"
                            "Channel" "Group"))
              "\\)\\_>[ \t]*\\(.*\\)")
     (1 font-lock-keyword-face)
     (2 font-lock-function-name-face))
    ("^[ \t]*\\([[:alpha:]][[:alnum:]]*\\)" (1 font-lock-variable-name-face))
    (":[^:\" \t\n]+:" . font-lock-type-face)
    ("\\_<\\(?:yes\\|no\\|None\\|Both\\|Near\\|Far\\|All\\|Sync\\|Pull\\|Push\\|New\\|STARTTLS\\|IMAPS\\|Verbatim\\|Maildir\\+\\+\\|Legacy\\)\\(?:[ \t]\\|$\\)"
     . font-lock-constant-face)
    ("\\_<[0-9]+[kKmM]?[bB]?\\_>" . font-lock-constant-face)))

;;;###autoload
(define-derived-mode mbsync-mode prog-mode "mbsync"
  "Major mode for editing mbsync/isync configuration files."
  (modify-syntax-entry ?\" "\"")
  (modify-syntax-entry ?\\ "\\")
  (modify-syntax-entry ?\n ">")
  ;; Only a # at the start of a line begins a comment.
  (setq-local syntax-propertize-function
              (syntax-propertize-rules ("^[ \t]*\\(#\\)" (1 "<"))))
  (setq-local comment-start "# "
              comment-start-skip "#+[ \t]*"
              font-lock-defaults '(mbsync-font-lock-keywords nil t)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\(?:mbsyncrc\\|isyncrc\\)\\'" . mbsync-mode))

;;;; neomuttrc / muttrc

(defvar neomuttrc-mode-syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?# "<" st)
    (modify-syntax-entry ?\n ">" st)
    (modify-syntax-entry ?\" "\"" st)
    (modify-syntax-entry ?' "\"" st)
    (modify-syntax-entry ?\\ "\\" st)
    (modify-syntax-entry ?_ "_" st)
    (modify-syntax-entry ?- "_" st)
    (modify-syntax-entry ?= "." st)
    (modify-syntax-entry ?+ "." st)
    st))

(defun neomuttrc--face (face)
  "Return FACE, or the comment face if the match is inside a comment."
  (if (save-excursion
        (save-match-data (nth 4 (syntax-ppss (match-beginning 0)))))
      'font-lock-comment-face
    face))

(defvar neomuttrc-font-lock-keywords
  (let ((cmd "\\(?:^\\|;\\)[ \t]*"))
    `((,(concat cmd "\\(source\\|lua-source\\)\\_>[ \t]+\\([^\n;#]+\\)")
       (1 font-lock-preprocessor-face) (2 font-lock-string-face))
      (,(concat cmd "\\(ifn?def\\)\\_>[ \t]+\\([^ \t\n]+\\)")
       (1 font-lock-preprocessor-face) (2 font-lock-variable-name-face))
      ;; bind/macro MENU KEY [FUNCTION]
      (,(concat cmd "\\(un\\)?\\(bind\\|macro\\)\\_>[ \t]+\\([^ \t\n]+\\)"
                "\\(?:[ \t]+\\([^ \t\n]+\\)\\(?:[ \t]+\\([a-z][a-z0-9-]+\\)\\_>\\)?\\)?")
       (1 font-lock-keyword-face nil t) (2 font-lock-keyword-face)
       (3 font-lock-type-face) (4 font-lock-constant-face nil t)
       (5 font-lock-function-name-face nil t))
      ;; color/mono OBJECT
      (,(concat cmd "\\(\\(?:un\\)?\\(?:color\\|mono\\)\\)\\_>[ \t]+\\([a-z_*]+\\)")
       (1 font-lock-keyword-face) (2 font-lock-type-face))
      ;; Everything else, in both old (_) and new (-) spellings
      (,(concat
         cmd "\\(\\(?:un\\)?"
         (regexp-opt
          '("alias" "alternates" "alternative-order" "alternative_order"
            "attachments" "auto-view" "auto_view" "cd" "echo" "exec"
            "finish" "formats" "group" "hdr_order" "header-order" "hook"
            "hooks" "ignore" "lists" "lua" "mailboxes" "mailto-allow"
            "mailto_allow" "mime-lookup" "mime_lookup" "my-header" "my_hdr"
            "named-mailboxes" "nospam" "push" "score" "setenv"
            "sidebar-pin" "sidebar-unpin" "sidebar_pin" "sidebar_unpin"
            "spam" "subject-regex" "subjectrx" "subscribe" "subscribe-to"
            "subscribe-from" "tag-formats" "tag-transforms" "version"))
         "\\|[a-z]+\\(?:-[a-z]+\\)*-hook\\)\\_>")
       1 font-lock-keyword-face)
      ;; set/unset/reset/toggle, with any number of variables
      (,(concat cmd "\\(set\\|unset\\|reset\\|toggle\\)\\_>")
       1 font-lock-keyword-face)
      (,(concat cmd "\\(?:set\\|unset\\|reset\\|toggle\\)\\_>")
       ("\\_<\\(?:no\\|inv\\)?\\([a-z][a-z0-9_]*\\)\\_>[ \t]*\\(?:[-+]?=[ \t]*\\(?:\"\\(?:[^\"\\\n]\\|\\\\.\\)*\"\\|'[^'\n]*'\\|[^ \t\n;\"']+\\)?\\)?"
        nil nil (1 font-lock-variable-name-face)))
      ("\\_<\\(?:yes\\|no\\|ask-yes\\|ask-no\\)\\_>" . font-lock-builtin-face)
      ("\\_<\\(?:default\\|\\(?:bright\\|light\\|alert\\)?\\(?:black\\|red\\|green\\|yellow\\|blue\\|magenta\\|purple\\|cyan\\|white\\|gr[ae]y\\)\\|color[0-9]+\\|bold\\|italic\\|underline\\|reverse\\|standout\\|none\\)\\_>"
       . font-lock-constant-face)
      ("#[[:xdigit:]]\\{6\\}\\_>" . font-lock-constant-face)
      ("\\_<[0-9]+\\_>" . font-lock-constant-face)
      ;; Also inside strings: <functions> and $variables
      ("<[a-z][a-z0-9-]*>" 0
       (neomuttrc--face 'font-lock-function-name-face) t)
      ("\\$\\(?:[a-zA-Z_][a-zA-Z0-9_]*\\|{[^}\n]+}\\)" 0
       (neomuttrc--face 'font-lock-variable-name-face) t))))

;;;###autoload
(define-derived-mode neomuttrc-mode prog-mode "NeoMutt"
  "Major mode for NeoMutt/Mutt configuration files."
  (setq-local comment-start "# ")
  (setq-local comment-start-skip "#+[ \t]*")
  ;; #rrggbb is a colour, not a comment.
  (setq-local syntax-propertize-function
              (syntax-propertize-rules
               ("[ \t]\\(#\\)[[:xdigit:]]\\{6\\}\\_>" (1 "."))))
  (setq-local font-lock-defaults '(neomuttrc-font-lock-keywords)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\(?:neo\\)?muttrc\\'" . neomuttrc-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/\\(?:neo\\)?mutt/.*rc\\'" . neomuttrc-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/neomutt/\\(?:colors\\|macros\\|bindings\\)\\'" . neomuttrc-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/neomutt/accounts/.*/config\\'" . neomuttrc-mode))

;;;; mailcap

(defvar mailcap-font-lock-keywords
  '(;; type/subtype
    ("^[ \t]*\\([[:alnum:]*][-+.[:alnum:]]*\\)\\(?:/\\([-+.*[:alnum:]]+\\)\\)?[ \t]*;"
     (1 font-lock-type-face) (2 font-lock-type-face nil t))
    ;; name=value fields
    ("\\(?:^[ \t]+\\|;[ \t]*\\)\\(test\\|print\\|compose\\|composetyped\\|edit\\|nametemplate\\|description\\|x11-bitmap\\|textualnewlines\\|x-[-[:alnum:]]+\\)[ \t]*="
     1 font-lock-variable-name-face)
    ;; flags
    ("\\(?:^[ \t]+\\|;[ \t]*\\)\\(needsterminal\\|copiousoutput\\|x-[-[:alnum:]]+\\)\\_>"
     1 font-lock-keyword-face)
    ;; %s, %t, %{charset}, also inside strings but not comments
    ("%\\(?:[stnF]\\|{[^}\n]+}\\)" 0
     (if (eq (get-text-property (match-beginning 0) 'face)
             'font-lock-comment-face)
         'font-lock-comment-face
       'font-lock-constant-face)
     t)
    ;; line continuation
    ("\\\\$" . font-lock-builtin-face)))

;;;###autoload
(define-derived-mode mailcap-mode prog-mode "Mailcap"
  "Major mode for mailcap files."
  (modify-syntax-entry ?\" "\"")
  (modify-syntax-entry ?' "\"")
  (modify-syntax-entry ?\\ "\\")
  (modify-syntax-entry ?\n ">")
  (setq-local comment-start "# ")
  (setq-local comment-start-skip "#+[ \t]*")
  ;; Only a # at the start of a line begins a comment.
  (setq-local syntax-propertize-function
              (syntax-propertize-rules ("^[ \t]*\\(#\\)" (1 "<"))))
  (setq-local font-lock-defaults '(mailcap-font-lock-keywords)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\(?:/\\|\\.\\)mailcap\\'" . mailcap-mode))

;;;; zathurarc

(defvar zathurarc-font-lock-keywords
  '(("^[ \t]*\\(include\\)\\_>[ \t]+\\([^\n#]+\\)"
     (1 font-lock-preprocessor-face) (2 font-lock-string-face))
    ("^[ \t]*\\(set\\)\\_>[ \t]+\\([a-z][-a-z0-9]*\\)"
     (1 font-lock-keyword-face) (2 font-lock-variable-name-face))
    ;; map/unmap [MODE] KEY FUNCTION
    ("^[ \t]*\\(\\(?:un\\)?map\\)\\_>[ \t]+\\(?:\\(\\[[a-z]+\\]\\)[ \t]+\\)?\\([^ \t\n]+\\)\\(?:[ \t]+\\([a-z_]+\\)\\)?"
     (1 font-lock-keyword-face) (2 font-lock-type-face nil t)
     (3 font-lock-constant-face) (4 font-lock-function-name-face nil t))
    ("[ \t]\\(true\\|false\\)\\_>" 1 font-lock-builtin-face)
    ("[ \t]\\(-?[0-9]+\\(?:\\.[0-9]+\\)?\\)\\_>" 1 font-lock-constant-face)))

;;;###autoload
(define-derived-mode zathurarc-mode prog-mode "Zathura"
  "Major mode for zathura configuration files."
  (modify-syntax-entry ?# "<")
  (modify-syntax-entry ?\n ">")
  (modify-syntax-entry ?\" "\"")
  (modify-syntax-entry ?' "\"")
  (modify-syntax-entry ?\\ "\\")
  (modify-syntax-entry ?_ "_")
  (modify-syntax-entry ?- "_")
  (setq-local comment-start "# ")
  (setq-local comment-start-skip "#+[ \t]*")
  (setq-local font-lock-defaults '(zathurarc-font-lock-keywords)))

;;;###autoload
(add-to-list 'auto-mode-alist '("zathurarc\\'" . zathurarc-mode))

;;;; dunstrc

(defvar dunstrc-font-lock-keywords
  '(("[=, \t(]\\(true\\|false\\|yes\\|no\\)\\_>" 1 font-lock-builtin-face)
    ("[=, \t(]\\(-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:ms\\|[smhd]\\)?\\)\\_>"
     1 font-lock-constant-face)
    ;; mouse actions
    ("\\_<\\(none\\|do_action\\|open_url\\|close_\\(?:current\\|all\\)\\|context\\(?:_all\\)?\\|remove_\\(?:current\\|all\\)\\)\\_>"
     1 font-lock-function-name-face)
    ;; %s, %b, \n inside format strings
    ("%[asbiIpn%]\\|\\\\n" 0
     (if (eq (get-text-property (match-beginning 0) 'face)
             'font-lock-string-face)
         'font-lock-constant-face
       (get-text-property (match-beginning 0) 'face))
     t)))

;;;###autoload
(define-derived-mode dunstrc-mode conf-unix-mode "Dunst"
  "Major mode for dunst configuration files."
  ;; Both # and ; start comments; only double quotes delimit strings.
  (modify-syntax-entry ?\; "<")
  (modify-syntax-entry ?' ".")
  (modify-syntax-entry ?\\ ".")
  (setq-local comment-start-skip "[#;]+[ \t]*")
  (font-lock-add-keywords nil dunstrc-font-lock-keywords 'append))

;;;###autoload
(add-to-list 'auto-mode-alist '("dunstrc\\'" . dunstrc-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/dunstrc\\.d/.*\\.conf\\'" . dunstrc-mode))

(provide 'dotfile-modes)

;;; dotfile-modes.el ends here
