;;; keyword-match.el --- Highlight related keywords at point  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; With point on a keyword such as `if', highlight the other keywords of the
;; same statement (elif/else, then/fi, try/except/finally, do/done, ...).
;;
;; Keywords come from the tree-sitter grammar, not from a per-language list.
;; The major mode need not be a *-ts-mode: for the modes listed in
;; `keyword-match-languages', only the grammar has to be installed.
;;
;;   (require 'keyword-match)
;;   (global-keyword-match-mode 1)

;;; Code:

(require 'treesit)

(defgroup keyword-match nil
  "Highlight related keywords at point."
  :group 'matching)

(defface keyword-match '((t :inherit show-paren-match))
  "Face for related keywords.")

(defcustom keyword-match-languages
  '((python-mode . python)
    (sh-mode . bash)
    (js-mode . javascript)
    (c-mode . c)
    (c++-mode . cpp)
    (ruby-mode . ruby))
  "Tree-sitter language to use in modes that do not set up a parser."
  :type '(alist :key-type symbol :value-type symbol))

(defcustom keyword-match-clause-regexp
  (rx bos
      (or (seq (+ nonl) "_clause")
          "do_group" "switch_case" "switch_default"
          ;; Ruby
          "then" "do" "else" "elsif" "when" "rescue" "ensure")
      eos)
  "Node types that are part of the statement around them."
  :type 'regexp)

(defcustom keyword-match-body-regexp
  (rx bos (or "block" "switch_body" "compound_statement" "body_statement") eos)
  "Node types that may sit between a statement and its clauses."
  :type 'regexp)

(defvar-local keyword-match--overlays nil)
(defvar-local keyword-match--state nil)

(defun keyword-match--type-p (node regexp)
  (and node (string-match-p regexp (treesit-node-type node))))

(defun keyword-match--keyword-p (node)
  "Non-nil if NODE is a keyword token."
  (and (not (treesit-node-check node 'named))
       (string-match-p "\\`[[:alpha:]][[:alpha:]_ ]*\\'"
                       (treesit-node-type node))))

(defun keyword-match--part-p (node)
  "Non-nil if NODE belongs to the statement around it."
  (let ((parent (treesit-node-parent node)))
    (and parent
         (or (keyword-match--type-p node keyword-match-clause-regexp)
             ;; `else if' chains: the inner `if' continues the outer one.
             (and (keyword-match--type-p node "\\`if_")
                  (or (equal (treesit-node-type parent) "else_clause")
                      (equal (treesit-node-field-name node) "alternative")))
             ;; C: `case' labels inside a switch (bash also has case_statement).
             (and (equal (treesit-node-type node) "case_statement")
                  (keyword-match--type-p (treesit-node-parent parent)
                                         "\\`switch_"))))))

(defun keyword-match--statement (node)
  "Return the whole statement that the keyword NODE belongs to."
  (let ((stmt (treesit-node-parent node)))
    (while (and stmt (keyword-match--part-p stmt))
      (setq stmt (treesit-node-parent stmt))
      (when (keyword-match--type-p stmt keyword-match-body-regexp)
        (setq stmt (treesit-node-parent stmt))))
    stmt))

(defun keyword-match--collect (node)
  "Return the keywords of statement NODE, leaving out nested statements."
  (mapcan (lambda (child)
            (cond ((keyword-match--keyword-p child) (list child))
                  ((keyword-match--part-p child)
                   (keyword-match--collect child))
                  ((keyword-match--type-p child keyword-match-body-regexp)
                   (mapcan (lambda (c)
                             (and (keyword-match--part-p c)
                                  (keyword-match--collect c)))
                           (treesit-node-children child)))))
          (treesit-node-children node)))

(defun keyword-match--at (pos)
  "Return the keyword node touching POS, or nil."
  (seq-some (lambda (p)
              (when (>= p (point-min))
                (let ((node (treesit-node-at p)))
                  (and node
                       (<= (treesit-node-start node) p)
                       (< p (treesit-node-end node))
                       (keyword-match--keyword-p node)
                       node))))
            (list pos (1- pos))))

(defun keyword-match-ranges (pos)
  "Return (START . END) for each keyword related to the one at POS."
  (when-let* ((node (keyword-match--at pos))
              (stmt (keyword-match--statement node))
              (all (keyword-match--collect stmt)))
    (when (cdr all)
      (mapcar (lambda (n) (cons (treesit-node-start n) (treesit-node-end n)))
              all))))

(defun keyword-match--clear ()
  (mapc #'delete-overlay keyword-match--overlays)
  (setq keyword-match--overlays nil))

(defun keyword-match--update ()
  (let ((state (cons (point) (buffer-chars-modified-tick))))
    (unless (equal state keyword-match--state)
      (setq keyword-match--state state)
      (keyword-match--clear)
      (dolist (range (ignore-errors (keyword-match-ranges (point))))
        (let ((ov (make-overlay (car range) (cdr range))))
          (overlay-put ov 'face 'keyword-match)
          (push ov keyword-match--overlays))))))

(defun keyword-match--setup-parser ()
  "Make sure the buffer has a parser.  Return non-nil on success."
  (or (treesit-parser-list)
      (let ((lang (alist-get major-mode keyword-match-languages)))
        (and lang
             (treesit-language-available-p lang)
             (treesit-parser-create lang)))))

;;;###autoload
(define-minor-mode keyword-match-mode
  "Highlight the keywords related to the one at point."
  :lighter nil
  (remove-hook 'post-command-hook #'keyword-match--update t)
  (keyword-match--clear)
  (setq keyword-match--state nil)
  (when keyword-match-mode
    (if (keyword-match--setup-parser)
        (add-hook 'post-command-hook #'keyword-match--update nil t)
      (setq keyword-match-mode nil)
      (when (called-interactively-p 'any)
        (message "keyword-match: no tree-sitter grammar for %s" major-mode)))))

(defun keyword-match--turn-on ()
  (when (and (derived-mode-p 'prog-mode) (treesit-available-p))
    (keyword-match-mode 1)))

;;;###autoload
(define-globalized-minor-mode global-keyword-match-mode
  keyword-match-mode keyword-match--turn-on)

(provide 'keyword-match)
;;; keyword-match.el ends here
