;;; symbol-tree.el --- Namu-style symbol tree using Eglot and Consult -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (consult "1.0"))

;;; Commentary:

;; `my/symbol-tree' lists the symbols of the current buffer in source order,
;; indented by nesting, with icons, live preview and narrowing by kind.
;; Variables local to functions are left out.  Icons need the optional
;; nerd-icons package; without it a short text label is shown.

;;; Code:

(require 'eglot)
(require 'consult)
(require 'nerd-icons nil t)

(defvar my/symbol-tree-hide-locals t
  "When non-nil, leave out variables defined inside functions.")

(defvar my/symbol-tree-kinds
  ;; LSP kind: (narrow-key label codicon face)
  '((2  ?m "module" "nf-cod-symbol_namespace" font-lock-constant-face)
    (3  ?m "module" "nf-cod-symbol_namespace" font-lock-constant-face)
    (5  ?c "class"  "nf-cod-symbol_class"     font-lock-type-face)
    (6  ?f "method" "nf-cod-symbol_method"    font-lock-function-name-face)
    (7  ?v "prop"   "nf-cod-symbol_property"  font-lock-variable-name-face)
    (8  ?v "field"  "nf-cod-symbol_field"     font-lock-variable-name-face)
    (9  ?f "constr" "nf-cod-symbol_method"    font-lock-function-name-face)
    (10 ?c "enum"   "nf-cod-symbol_enum"      font-lock-type-face)
    (11 ?c "iface"  "nf-cod-symbol_interface" font-lock-type-face)
    (12 ?f "func"   "nf-cod-symbol_method"    font-lock-function-name-face)
    (13 ?v "var"    "nf-cod-symbol_variable"  font-lock-variable-name-face)
    (14 ?v "const"  "nf-cod-symbol_constant"  font-lock-constant-face)
    (22 ?v "member" "nf-cod-symbol_enum_member" font-lock-constant-face)
    (23 ?c "struct" "nf-cod-symbol_structure" font-lock-type-face))
  "How to show each LSP symbol kind.")

(defvar my/symbol-tree-narrow
  '((?f . "Functions") (?c . "Classes") (?v . "Variables")
    (?m . "Modules") (?o . "Other"))
  "Narrowing keys.")

(defun my/symbol-tree--kind (kind)
  "Return display information for LSP KIND."
  (or (alist-get kind my/symbol-tree-kinds)
      '(?o "other" "nf-cod-symbol_misc" shadow)))

(defun my/symbol-tree--icon (info)
  "Return the icon, or a text label, for INFO."
  (if (fboundp 'nerd-icons-codicon)
      (concat (nerd-icons-codicon (nth 2 info) :face (nth 3 info)) " ")
    (propertize (format "%-7s" (nth 1 info)) 'face (nth 3 info))))

(defun my/symbol-tree--point (range)
  "Return the buffer position where the LSP RANGE starts."
  (car (if (fboundp 'eglot-range-region)
           (eglot-range-region range)
         (eglot--range-region range))))

(defun my/symbol-tree--candidates (symbols)
  "Flatten the nested LSP SYMBOLS into a list of candidates."
  (let ((index 0) result)
    (cl-labels
        ((walk (symbols path in-function)
           (dolist (s (sort (append symbols nil)
                            (lambda (a b) (< (start a) (start b)))))
             (let* ((kind (plist-get s :kind))
                    (name (plist-get s :name))
                    (info (my/symbol-tree--kind kind))
                    (functionp (memq kind '(6 9 12))))
               (unless (and in-function my/symbol-tree-hide-locals
                            (not (memq kind '(5 6 9 12))))
                 (push (propertize
                        (concat (propertize name 'face (nth 3 info))
                                (when path
                                  (propertize
                                   (concat "  " (string-join (reverse path) "."))
                                   'face 'shadow))
                                ;; Keeps entries with the same name distinct.
                                (consult--tofu-encode index))
                        'consult--candidate (start s)
                        'consult--type (nth 0 info)
                        'my/prefix (concat (make-string (* 2 (length path)) ?\s)
                                           (my/symbol-tree--icon info)))
                       result)
                 (cl-incf index)
                 (walk (plist-get s :children) (cons name path)
                       (or in-function functionp))))))
         (start (s)
           (my/symbol-tree--point
            (or (plist-get s :selectionRange)
                (plist-get (plist-get s :location) :range)))))
      (walk symbols nil nil))
    (nreverse result)))

;;;###autoload
(defun my/symbol-tree ()
  "Jump to a symbol in this buffer, chosen from an indented tree."
  (interactive)
  (let* ((server (or (eglot-current-server)
                     (user-error "Eglot is not running in this buffer")))
         ;; Send unsaved edits first, so positions are up to date.
         (symbols (progn
                    (eglot--signal-textDocument/didChange)
                    (jsonrpc-request
                     server :textDocument/documentSymbol
                     (list :textDocument (eglot--TextDocumentIdentifier)))))
         (candidates (save-restriction
                       (widen)
                       (my/symbol-tree--candidates symbols))))
    (consult--read
     (or candidates (user-error "No symbols found"))
     :prompt "Symbol: "
     :category 'my-symbol
     :sort nil
     :require-match t
     :history '(:input my/symbol-tree--history)
     :narrow (consult--type-narrow my/symbol-tree-narrow)
     :annotate (lambda (cand)
                 (list cand (get-text-property 0 'my/prefix cand) ""))
     :lookup #'consult--lookup-candidate
     :state (consult--jump-state))))

(defvar my/symbol-tree--history nil)

(provide 'symbol-tree)
;;; symbol-tree.el ends here

