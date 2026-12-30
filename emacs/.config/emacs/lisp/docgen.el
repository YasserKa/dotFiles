;;; docgen.el --- Extensible documentation templates with fields -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (yasnippet "0.14.0"))

;;; Commentary:

;; `docgen' documents the innermost function or class around point, or the
;; file when there is none.  `docgen-function', `docgen-class' and
;; `docgen-file' ask for one of them.  Each language has a parser and one or
;; more templates per context, registered with `docgen-define'.
;;
;; A PARSER is called with point at the end of the current line.  It returns
;; a plist, or signals a `user-error' if there is nothing to document:
;;
;;   :position  where to insert (the beginning of a line)
;;   :indent    string put before every non-blank line
;;   :start     where the thing itself starts (default :position); the
;;              context that starts last is the innermost
;;   :error     message explaining why it cannot be documented, if so
;;   :separate  non-nil to leave a blank line after the documentation
;;   anything else: a section, i.e. a list of plists, one per item, such as
;;   :params ((:name "a" :type "int") (:name "b" :type nil))
;;
;; A TEMPLATE is a list whose elements are:
;;
;;   "text {key}"   A line.  {key} is the item's value for :key.  If there is
;;                  none, it becomes a field to fill in, labelled "key".
;;   (SECTION :header LINES :each LINES :else LINES)
;;                  :header once, then :each per item; :else if it is empty.
;;   (:any SECTIONS THEN ELSE)
;;                  Template THEN if any of SECTIONS has items, else ELSE.

;;; Code:

(require 'cl-lib)
(require 'yasnippet)

(declare-function evil-insert-state "evil-states")
(defvar python-indent-offset)

;;;; Core

(defvar docgen-languages nil
  "Alist of (NAME . PLIST), managed by `docgen-define'.")

(defvar docgen-styles nil
  "Alist of (LANGUAGE . STYLE), for example ((python . numpy)).
A language that is not listed uses its first style.")

(defun docgen-define (name &rest plist)
  "Define language NAME from PLIST.
:modes is a list of major modes; derived modes match too.  :parse is the
parser for functions and :styles an alist of (STYLE . TEMPLATE) for them.
:contexts adds others, as an alist of (CONTEXT :parse P :styles S) where
CONTEXT is class or file."
  (setf (alist-get name docgen-languages)
        (list :modes (plist-get plist :modes)
              :contexts
              (append (and (plist-get plist :parse)
                           (list (list 'function
                                       :parse (plist-get plist :parse)
                                       :styles (plist-get plist :styles))))
                      (copy-tree (plist-get plist :contexts))))))

(defun docgen-add-style (language style template &optional context)
  "Add TEMPLATE to LANGUAGE under the name STYLE, or replace it.
CONTEXT is function (the default), class or file."
  (setf (alist-get style
                   (plist-get (alist-get (or context 'function)
                                         (plist-get (alist-get language docgen-languages)
                                                    :contexts))
                              :styles))
        template))

(defun docgen--render (template data)
  "Return the snippet lines for TEMPLATE filled in from DATA."
  (let ((n 0))
    (cl-labels
        ((escape (s) (replace-regexp-in-string "[\\`$]" "\\\\\\&" s))
         (line (text item)
           (let ((pos 0) (out ""))
             (while (string-match "{\\([a-z]+\\)}" text pos)
               (let* ((key (match-string 1 text))
                      (literal (substring text pos (match-beginning 0)))
                      (value (plist-get item (intern (concat ":" key)))))
                 (setq pos (match-end 0)
                       out (concat out (escape literal)
                                   (if value (escape value)
                                     (format "${%d:%s}" (cl-incf n) key))))))
             (concat out (escape (substring text pos)))))
         (lines (texts item) (mapcar (lambda (text) (line text item)) texts))
         (items (section)
           (plist-get data (intern (format ":%s" section))))
         (render (parts)
           (cl-loop
            for part in parts append
            (pcase part
              ((pred stringp) (list (line part nil)))
              (`(:any ,sections ,then ,else)
               (render (if (cl-some #'items sections) then else)))
              (`(,section . ,spec)
               (if (items section)
                   (append (lines (plist-get spec :header) nil)
                           (cl-loop for item in (items section)
                                    append (lines (plist-get spec :each) item)))
                 (lines (plist-get spec :else) nil)))))))
      (render template))))

;;;; Commands

(defun docgen--language ()
  "Return the (NAME . PLIST) entry for the current buffer."
  (or (cl-find-if (lambda (l) (apply #'derived-mode-p (plist-get (cdr l) :modes)))
                  docgen-languages)
      (user-error "No docgen language for %s" major-mode)))

(defun docgen--parse (spec)
  "Run the parser of the context SPEC and return its data."
  (save-excursion
    (end-of-line)
    (funcall (plist-get (cdr spec) :parse))))

(defun docgen--innermost (contexts)
  "Return (SPEC . DATA) for the innermost of CONTEXTS around point."
  (let (best (best-start -1))
    (dolist (spec contexts)
      (unless (eq (car spec) 'file)
        (when-let* ((data (condition-case nil (docgen--parse spec) (user-error nil)))
                    (start (or (plist-get data :start) (plist-get data :position))))
          (when (> start best-start)
            (setq best (cons spec data) best-start start)))))
    (or best
        (when-let* ((file (assq 'file contexts)))
          (cons file (docgen--parse file)))
        (user-error "Nothing to document here"))))

(defun docgen--run (context choose-style)
  "Document CONTEXT, or the innermost one if nil.
If CHOOSE-STYLE is non-nil, ask for the style."
  (let* ((language (docgen--language))
         (contexts (plist-get (cdr language) :contexts))
         (found (if context
                    (let ((spec (or (assq context contexts)
                                    (user-error "No %s documentation for %s"
                                                context (car language)))))
                      (cons spec (docgen--parse spec)))
                  (docgen--innermost contexts)))
         (styles (plist-get (cdar found) :styles))
         (data (cdr found))
         (indent (plist-get data :indent)))
    (when (plist-get data :error)
      (user-error "%s" (plist-get data :error)))
    (let* ((template
            (cdr (or (if choose-style
                         (assq (intern (completing-read
                                        "Style: " (mapcar #'car styles) nil t))
                               styles)
                       (assq (alist-get (car language) docgen-styles) styles))
                     (car styles))))
           (snippet (mapconcat
                     (lambda (l) (concat (if (string-empty-p l) "" (concat indent l))
                                         "\n"))
                     (docgen--render template data) "")))
      (goto-char (plist-get data :position))
      (unless (bolp) (insert "\n"))
      (yas-minor-mode 1)
      (when (bound-and-true-p evil-local-mode) (evil-insert-state))
      (yas-expand-snippet (if (plist-get data :separate) (concat snippet "\n") snippet)
                          (point) (point)
                          '((yas-indent-line nil)
                            (yas-also-auto-indent-first-line nil))))))

;;;###autoload
(defun docgen (&optional choose-style)
  "Document the innermost function or class around point, or else the file.
With a prefix argument, CHOOSE-STYLE from those the language offers."
  (interactive "P")
  (docgen--run nil choose-style))

;;;###autoload
(defun docgen-function (&optional choose-style)
  "Document the function around point; CHOOSE-STYLE is as in `docgen'."
  (interactive "P")
  (docgen--run 'function choose-style))

;;;###autoload
(defun docgen-class (&optional choose-style)
  "Document the class around point; CHOOSE-STYLE is as in `docgen'."
  (interactive "P")
  (docgen--run 'class choose-style))

;;;###autoload
(defun docgen-file (&optional choose-style)
  "Document the file; CHOOSE-STYLE is as in `docgen'."
  (interactive "P")
  (docgen--run 'file choose-style))

;;;; Helpers for parsers

(defun docgen-goto (regexp)
  "Move to the last match of REGEXP starting at or before this line.
Set the match data, or signal an error if there is none."
  (end-of-line)
  (unless (or (save-excursion (beginning-of-line) (looking-at regexp))
              (re-search-backward regexp nil t))
    (user-error "No function at or before point"))
  (beginning-of-line)
  (looking-at regexp))

(defun docgen-enclosing (regexp end-function)
  "Move to the innermost line around point that matches REGEXP.
END-FUNCTION is called at a candidate, with the match data set, and returns
where that block ends, or nil.  Set the match data and return the end."
  (let ((origin (line-beginning-position)) end (more t))
    (beginning-of-line)
    (while (and more (not end))
      (when (and (looking-at regexp)
                 (not (nth 8 (save-match-data (syntax-ppss)))))
        (setq end (save-excursion (funcall end-function)))
        (when (and end (< end origin)) (setq end nil)))
      (unless end (setq more (zerop (forward-line -1)))
              (when (and more (bobp) (not (looking-at regexp))) (setq more nil))))
    (unless end (user-error "No enclosing definition"))
    (looking-at regexp)
    end))

(defun docgen-clean (string)
  "Trim STRING and collapse its whitespace."
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " string)))

(defun docgen-matches (regexp string)
  "Return the unique first groups of REGEXP in STRING, in order."
  (let ((case-fold-search nil) (pos 0) found)
    (while (string-match regexp string pos)
      (setq pos (match-end 0))
      (push (match-string 1 string) found))
    (delete-dups (nreverse found))))

(defun docgen-split (beg end chars)
  "Split the text from BEG to END at CHARS outside brackets and strings.
Comments are dropped.  Return a list of (SEPARATOR . TEXT); the first
SEPARATOR is nil."
  (save-excursion
    (goto-char beg)
    (let ((depth (car (syntax-ppss))) sep (text "") parts)
      (while (< (point) end)
        (let ((state (syntax-ppss)) (c (char-after)))
          (cond ((nth 4 state))
                ((and (not (nth 3 state)) (looking-at-p "\\s<\\|//\\|/\\*")))
                ((and (memq c chars) (= (car state) depth) (not (nth 3 state)))
                 (push (cons sep text) parts)
                 (setq sep c text ""))
                (t (setq text (concat text (string c))))))
        (forward-char 1))
      (nreverse (cons (cons sep text) parts)))))

(defun docgen-split-string (string chars)
  "Like `docgen-split' for STRING and CHARS, using this buffer's syntax."
  (let ((table (syntax-table)))
    (with-temp-buffer
      (set-syntax-table table)
      (insert string)
      (docgen-split (point-min) (point-max) chars))))

;;;; Python

(defconst docgen-python-def-regexp
  "^\\([ \t]*\\)\\(?:async[ \t]+\\)?def[ \t]+[[:word:]_]+[ \t]*\\(?:\\[[^]]*\\]\\)?[ \t]*(")

(defconst docgen-python-class-regexp
  "^\\([ \t]*\\)class[ \t]+[[:word:]_]+")

(defun docgen-python--item (text)
  "Return the item for TEXT, which looks like \"name: type = value\"."
  (let ((fields (docgen-split-string text '(?: ?=))))
    (list :name (docgen-clean (cdar fields))
          :type (and (eq (car (nth 1 fields)) ?:)
                     (docgen-clean (cdr (nth 1 fields))))
          :value (docgen-clean (or (cdr (assq ?= fields)) "")))))

(defun docgen-python--params (beg end)
  "Return the parameters between BEG and END as items."
  (let (texts)
    (dolist (part (docgen-split beg end '(?,)))
      ;; The commas in "lambda x, y: ..." do not separate parameters.
      (if (and texts (string-match-p "\\_<lambda\\_>[^:]*\\'" (car texts)))
          (setcar texts (concat (car texts) "," (cdr part)))
        (push (cdr part) texts)))
    (cl-remove-if (lambda (item)
                    (member (plist-get item :name) '("" "self" "cls" "*" "/")))
                  (mapcar #'docgen-python--item (nreverse texts)))))

(defun docgen-python--block ()
  "Describe the def or class on this line, or return nil if it is incomplete."
  (save-excursion
    (let ((outer (current-indentation)) colon position indent end)
      (while (and (not colon) (not (eobp)))
        (let ((state (syntax-ppss)))
          (if (and (eq (char-after) ?:) (zerop (car state)) (not (nth 8 state)))
              (setq colon (point))
            (forward-char 1))))
      (when colon
        (setq end (line-end-position))
        (forward-line 1)
        (setq position (point))
        (while (and (not (eobp))
                    (or (looking-at-p "[ \t]*$")
                        (> (current-indentation) outer)
                        (nth 3 (syntax-ppss))))
          (unless (looking-at-p "[ \t]*$")
            (unless indent
              (setq indent (buffer-substring-no-properties
                            (point) (+ (point) (skip-chars-forward " \t")))))
            (setq end (line-end-position)))
          (forward-line 1))
        (let ((body (buffer-substring-no-properties position (max position end)))
              (after (buffer-substring-no-properties
                      (1+ colon) (save-excursion (goto-char colon)
                                                 (line-end-position)))))
          (list :colon colon
                :position position
                ;; While the body is still empty, blank lines belong to it.
                :end (if indent end (point))
                :body body
                :indent (or indent (make-string (+ outer python-indent-offset) ?\s))
                :error (cond
                        ((string-match-p "\\`[ \t]*[^ \t#]" after)
                         "Put the body on its own line first")
                        ((string-match-p
                          "\\`[ \t\n]*[rRuU]?\\(?:\"\"\"\\|\'\'\'\\)" body)
                         "There is already a docstring here"))))))))

(defun docgen-python--enclosing (regexp)
  "Move to the innermost block around point matching REGEXP and describe it."
  ;; A decorator belongs to what follows it.
  (beginning-of-line)
  (while (and (looking-at-p "[ \t]*@") (zerop (forward-line 1))))
  (docgen-enclosing regexp (lambda () (plist-get (docgen-python--block) :end)))
  (docgen-python--block))

(defun docgen-python-parse ()
  "Parse the Python def around point."
  (let* ((block (docgen-python--enclosing docgen-python-def-regexp))
         (start (point))
         (open (1- (match-end 0)))
         (close (progn (goto-char open) (forward-sexp) (point)))
         (arrow (docgen-clean (buffer-substring-no-properties
                               close (plist-get block :colon))))
         (type (and (string-prefix-p "->" arrow) (string-trim (substring arrow 2))))
         (body (plist-get block :body)))
    (list :start start
          :position (plist-get block :position)
          :indent (plist-get block :indent)
          :error (plist-get block :error)
          :params (docgen-python--params (1+ open) (1- close))
          :returns (and (not (equal type "None"))
                        (or type (string-match-p "^[ \t]+return[ \t]+[^ \t\n]" body))
                        (list (list :type type)))
          :raises (mapcar (lambda (e) (list :type e))
                          (docgen-matches "^[ \t]+raise[ \t]+\\([[:word:]_.]+\\)" body)))))

(defun docgen-python--attributes (beg end indent)
  "Return the public attributes of the class body from BEG to END as items.
These are names assigned or annotated at INDENT, and \"self.name\"."
  (let ((params (save-excursion
                  (goto-char beg)
                  (when (re-search-forward
                         (concat "^" indent "def[ \t]+__init__[ \t]*(") end t)
                    (let ((open (1- (point))))
                      (goto-char open)
                      (forward-sexp)
                      (docgen-python--params (1+ open) (1- (point)))))))
        items)
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (when (and (or (looking-at (concat indent "\\([[:alpha:]][[:word:]_]*\\)[ \t]*"
                                           "\\(?::[ \t]*[^ \t\n#]\\|=[^=]\\)"))
                       (looking-at (concat "[ \t]*self\\.\\([[:alpha:]][[:word:]_]*\\)[ \t]*"
                                           "\\(?::[ \t]*[^= \t\n#]\\|=[^=]\\)")))
                   (let ((state (save-match-data (syntax-ppss))))
                     (and (zerop (car state)) (not (nth 8 state)))))
          (let ((item (docgen-python--item
                       (buffer-substring-no-properties
                        (match-beginning 1) (line-end-position)))))
            ;; "self.x = x" has the type of the parameter x.
            (unless (plist-get item :type)
              (setq item (plist-put
                          item :type
                          (plist-get (cl-find (plist-get item :value) params
                                              :key (lambda (p) (plist-get p :name))
                                              :test #'equal)
                                     :type))))
            (cl-pushnew item items
                        :test (lambda (a b) (equal (plist-get a :name)
                                                   (plist-get b :name))))))
        (forward-line 1)))
    (nreverse items)))

(defun docgen-python-parse-class ()
  "Parse the Python class around point."
  (let ((block (docgen-python--enclosing docgen-python-class-regexp)))
    (list :start (point)
          :position (plist-get block :position)
          :indent (plist-get block :indent)
          :error (plist-get block :error)
          :attributes (docgen-python--attributes (plist-get block :position)
                                                 (plist-get block :end)
                                                 (plist-get block :indent)))))

(defun docgen-python-parse-file ()
  "Parse the Python module, whose docstring goes below any leading comments."
  (goto-char (point-min))
  (while (and (looking-at-p "#") (zerop (forward-line 1))))
  (list :position (point)
        :indent ""
        :separate (looking-at-p "[ \t]*[^ \t\n]")
        :error (and (looking-at-p "[ \t\n]*[rRuU]?\\(?:\"\"\"\\|\'\'\'\\)")
                    "This module already has a docstring")))

(docgen-define 'python
  :modes '(python-base-mode python-mode)
  :parse #'docgen-python-parse
  :styles
  '((google
     (:any (params returns raises)
           ("\"\"\"{summary}"
            (params :header ("" "Args:") :each ("    {name} ({type}): {description}"))
            (returns :header ("" "Returns:") :each ("    {type}: {description}"))
            (raises :header ("" "Raises:") :each ("    {type}: {description}"))
            "\"\"\"")
           ("\"\"\"{summary}\"\"\"")))
    (numpy
     (:any (params returns raises)
           ("\"\"\"{summary}"
            (params :header ("" "Parameters" "----------")
                    :each ("{name} : {type}" "    {description}"))
            (returns :header ("" "Returns" "-------")
                     :each ("{type}" "    {description}"))
            (raises :header ("" "Raises" "------")
                    :each ("{type}" "    {description}"))
            "\"\"\"")
           ("\"\"\"{summary}\"\"\"")))
    (sphinx
     (:any (params returns raises)
           ("\"\"\"{summary}"
            ""
            (params :each (":param {name}: {description}" ":type {name}: {type}"))
            (returns :each (":return: {description}" ":rtype: {type}"))
            (raises :each (":raises {type}: {description}"))
            "\"\"\"")
           ("\"\"\"{summary}\"\"\""))))
  :contexts
  '((class
     :parse docgen-python-parse-class
     :styles
     ((google
       (:any (attributes)
             ("\"\"\"{summary}"
              (attributes :header ("" "Attributes:")
                          :each ("    {name} ({type}): {description}"))
              "\"\"\"")
             ("\"\"\"{summary}\"\"\"")))
      (numpy
       (:any (attributes)
             ("\"\"\"{summary}"
              (attributes :header ("" "Attributes" "----------")
                          :each ("{name} : {type}" "    {description}"))
              "\"\"\"")
             ("\"\"\"{summary}\"\"\"")))
      (sphinx
       (:any (attributes)
             ("\"\"\"{summary}"
              ""
              (attributes :each (":ivar {name}: {description}"
                                 ":vartype {name}: {type}"))
              "\"\"\"")
             ("\"\"\"{summary}\"\"\"")))))
    (file
     :parse docgen-python-parse-file
     :styles
     ((google
       "\"\"\"{summary}" "" "{description}" ""
       "Typical usage example:" "" "    {example}" "\"\"\"")
      (numpy "\"\"\"{summary}" "" "{description}" "\"\"\"")
      (sphinx "\"\"\"{summary}" "" "{description}" "\"\"\"")))))

;;;; Bash

(defun docgen-bash--params (body)
  "Return the positional parameters used in BODY as items."
  (append
   (mapcar (lambda (n)
             (let ((var (car (docgen-matches
                              (format "\\([[:alnum:]_]+\\)=\"?\\${?%s\\(?:[^0-9]\\|$\\)" n)
                              body))))
               (list :name (concat "$" n)
                     :label (concat "$" n (and var (concat " - " var))))))
           (sort (docgen-matches "\\${?\\([1-9]\\)" body) #'string<))
   (when (string-match-p "\\$[@*]\\|\\${[@*]" body)
     (list (list :name "$@" :label "$@")))))

(defconst docgen-bash-function-regexp
  "^\\([ \t]*\\)\\(?:function[ \t]+[[:alnum:]_:.-]+[ \t]*\\(?:()\\)?\\|[[:alnum:]_:.-]+[ \t]*()\\)[ \t\n]*{")

(defun docgen-bash-parse ()
  "Parse the shell function around point."
  (let* ((end (docgen-enclosing
               docgen-bash-function-regexp
               (lambda ()
                 (let ((indent (match-string-no-properties 1)))
                   (goto-char (match-end 0))
                   (cond ((looking-at-p ".*}[ \t]*$") (line-end-position))
                         ((re-search-forward (concat "^" indent "}") nil t) (point))
                         (t (point-max)))))))
         (start (point))
         (indent (match-string-no-properties 1))
         (body (buffer-substring-no-properties (match-end 0) end)))
    ;; Stay above "# shellcheck" directives, which must touch the function.
    (while (save-excursion (and (zerop (forward-line -1))
                                (looking-at-p "[ \t]*# shellcheck ")))
      (forward-line -1))
    (list :start start
          :position (point)
          :indent indent
          :error (and (save-excursion (and (zerop (forward-line -1))
                                           (looking-at-p "[ \t]*#\\(?:[^!]\\|$\\)")))
                      "This function already has a comment above it")
          :globals (mapcar (lambda (g) (list :name g))
                           (docgen-matches "\\${?\\([A-Z][A-Z0-9_]+\\)" body))
          :params (docgen-bash--params body)
          :returns (mapcar (lambda (c) (list :code c))
                           (docgen-matches "\\_<return[ \t]+\\([0-9]+\\)" body)))))

(defun docgen-bash-parse-file ()
  "Parse the shell script, whose header goes below the shebang."
  (goto-char (point-min))
  (let* ((shebang (looking-at-p "#!"))
         (position (progn (when shebang (forward-line 1)) (point)))
         (comment (looking-at-p "#\\(?:$\\|[^!]\\)")))
    (while (and (looking-at-p "[ \t]*#") (zerop (forward-line 1))))
    (list :position position
          :indent ""
          :separate (save-excursion (goto-char position)
                                    (looking-at-p "[ \t]*[^ \t\n]"))
          ;; A comment that touches a function documents that function.
          :error (and comment
                      (not (looking-at-p docgen-bash-function-regexp))
                      "This script already has a comment at the top")
          :shebang (and (not shebang) '(nil))
          :file (list (list :name (and buffer-file-name
                                       (file-name-nondirectory buffer-file-name)))))))

(docgen-define 'bash
  :modes '(sh-base-mode sh-mode)
  :parse #'docgen-bash-parse
  :styles
  '((google
     "#######################################"
     "# {summary}"
     (globals :header ("# Globals:") :each ("#   {name}"))
     (params :header ("# Arguments:") :each ("#   {label}: {description}")
             :else ("# Arguments:" "#   None"))
     (returns :header ("# Returns:") :each ("#   {code} if {condition}"))
     "#######################################")
    (shdoc
     "# @description {summary}"
     (params :each ("# @arg {name} {type} {description}") :else ("# @noargs"))
     (returns :each ("# @exitcode {code} If {condition}"))))
  :contexts
  '((file
     :parse docgen-bash-parse-file
     :styles
     ((google
       (shebang :each ("#!/bin/bash"))
       "#"
       "# {summary}")
      (shdoc
       (shebang :each ("#!/bin/bash"))
       (file :each ("# @file {name}"))
       "# @brief {summary}"
       "# @description"
       "#     {description}")))))

(provide 'docgen)
;;; docgen.el ends here
