;;; evil-sort-items.el --- Sort operator for Evil, after sort.nvim -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "26.1") (evil "1.14.0"))

;;; Commentary:

;; Adds a `gs' operator that sorts whatever the following motion covers:
;;
;;   gsi" gsi' gsi) gsi} gsi]   sort inside the delimiters
;;   gss                        sort the current line's items
;;   gsip gs3j                  sort lines
;;   gs (visual state)          sort the selection
;;
;; Text is split on the first delimiter in `evil-sort-items-delimiters' found
;; outside nested brackets and quotes.  Only the items move: whitespace,
;; newlines and trailing delimiters stay where they are.

;;; Code:

(require 'evil)
(require 'cl-lib)
(require 'subr-x)

(defgroup evil-sort-items nil
  "Sort operator for Evil."
  :group 'evil)

(defcustom evil-sort-items-delimiters '("," "|" ";" " " "\t" ":")
  "Delimiters to try when splitting items, in priority order."
  :type '(repeat string))

(defcustom evil-sort-items-natural t
  "Non-nil means compare digit runs as numbers, so a2 sorts before a10."
  :type 'boolean)

(defcustom evil-sort-items-ignore-case nil
  "Non-nil means ignore case when comparing."
  :type 'boolean)

;;;; Comparison

(defconst evil-sort-items--number-regexp
  "\\`[-+]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\(?:[eE][-+]?[0-9]+\\)?\\'")

(defun evil-sort-items--chunks (string)
  "Split STRING into runs of digits, runs of letters and single other characters."
  (let ((i 0) chunks)
    (while (string-match "[0-9]+\\|[[:alpha:]]+\\|[^z-a]" string i)
      (push (match-string 0 string) chunks)
      (setq i (match-end 0)))
    (nreverse chunks)))

(defun evil-sort-items--natural-lessp (a b)
  "Return non-nil if string A sorts before B in natural order.
Digit runs compare as numbers, and punctuation sorts before both
digits and letters."
  (let ((as (evil-sort-items--chunks a))
        (bs (evil-sort-items--chunks b))
        (rank (lambda (s) (if (string-match-p "\\`[[:alnum:]]" s) 1 0)))
        (digits-p (lambda (s) (string-match-p "\\`[0-9]" s))))
    (while (and as bs (string= (car as) (car bs)))
      (pop as)
      (pop bs))
    (cond
     ((null bs) nil)
     ((null as) t)
     (t
      (let* ((x (car as)) (y (car bs))
             (rx (funcall rank x)) (ry (funcall rank y)))
        (cond
         ((/= rx ry) (< rx ry))
         ((and (funcall digits-p x) (funcall digits-p y)
               (/= (string-to-number x) (string-to-number y)))
          (< (string-to-number x) (string-to-number y)))
         (t (string-lessp x y))))))))

(defun evil-sort-items--sort (items)
  "Return a sorted copy of ITEMS, a list of strings."
  (let ((key (if evil-sort-items-ignore-case #'downcase #'identity)))
    (cond
     ((not evil-sort-items-natural)
      (cl-stable-sort (copy-sequence items) #'string-lessp :key key))
     ((cl-every (lambda (s) (string-match-p evil-sort-items--number-regexp s)) items)
      (cl-stable-sort (copy-sequence items) #'< :key #'string-to-number))
     (t
      (cl-stable-sort (copy-sequence items) #'evil-sort-items--natural-lessp :key key)))))

;;;; Splitting

(defun evil-sort-items--quote-end (text start)
  "Return the index after the string opening at START in TEXT, or nil.
Apostrophes and Lisp quotes do not count as opening a string."
  (let ((quote (aref text start))
        (len (length text))
        (i (1+ start))
        end)
    (unless (and (> start 0)
                 (string-match-p "[[:alnum:]_]" (substring text (1- start) start)))
      (while (and (not end) (< i len) (/= (aref text i) ?\n))
        (cond
         ((= (aref text i) ?\\) (setq i (+ i 2)))
         ((and (= (aref text i) quote)
               (or (= (1+ i) len)
                   (not (string-match-p
                         (if (= quote ?\") "[[:alnum:]_]" "[[:alnum:]_(]")
                         (substring text (1+ i) (+ i 2))))))
          (setq end (1+ i)))
         (t (setq i (1+ i))))))
    end))

(defun evil-sort-items--groups (text)
  "Return a vector mapping each group opener in TEXT to the index after it.
Groups are balanced brackets and quoted strings; other entries are nil."
  (let* ((len (length text))
         (groups (make-vector len nil))
         (i 0)
         stack)
    (while (< i len)
      (let ((char (aref text i)) end)
        (cond
         ((= char ?\\) (setq i (1+ i)))
         ((memq char '(?\" ?\' ?\`))
          (when (setq end (evil-sort-items--quote-end text i))
            (aset groups i end)
            (setq i (1- end))))
         ((setq end (cdr (assq char '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\})))))
          (push (cons end i) stack))
         ((and (memq char '(?\) ?\] ?\})) (assq char stack))
          (while (/= (caar stack) char) (pop stack))
          (aset groups (cdr (pop stack)) (1+ i)))))
      (setq i (1+ i)))
    groups))

(defun evil-sort-items--split (text delimiter groups)
  "Split TEXT on DELIMITER outside GROUPS.
Return a list alternating segments and separators, starting and
ending with a segment."
  (let ((regexp (if (member delimiter '(" " "\t"))
                    (concat delimiter "+")
                  (regexp-quote delimiter)))
        (len (length text))
        (i 0) (start 0) parts)
    (while (< i len)
      (cond
       ((aref groups i) (setq i (aref groups i)))
       ((= (aref text i) ?\\) (setq i (+ i 2)))
       ((eq (string-match regexp text i) i)
        (push (substring text start i) parts)
        (push (match-string 0 text) parts)
        (setq i (match-end 0) start i))
       (t (setq i (1+ i)))))
    (nreverse (cons (substring text start) parts))))

(defun evil-sort-items--blank-p (string)
  "Return non-nil if STRING is empty or only whitespace."
  (not (string-match-p "[^ \t\n\r]" string)))

(defun evil-sort-items--parts (text groups delimiters)
  "Split TEXT on the first of DELIMITERS that yields two or more items.
GROUPS is as returned by `evil-sort-items--groups'.  Return nil if none does."
  (cl-some (lambda (delimiter)
             (let ((parts (evil-sort-items--split text delimiter groups)))
               (and (> (cl-loop for segment in parts by #'cddr
                                count (not (evil-sort-items--blank-p segment)))
                       1)
                    parts)))
           delimiters))

(defun evil-sort-items--rebuild (parts)
  "Sort the items in PARTS and return the joined text.
Each item takes over the slot, and so the whitespace, of another."
  (let* ((trim (lambda (s) (string-trim s "[ \t\n\r]+" "[ \t\n\r]+")))
         (sorted (evil-sort-items--sort
                  (cl-loop for segment in parts by #'cddr
                           unless (evil-sort-items--blank-p segment)
                           collect (funcall trim segment))))
         (segment-p nil))
    (mapconcat
     (lambda (part)
       (setq segment-p (not segment-p))
       (if (or (not segment-p) (evil-sort-items--blank-p part))
           part
         (let ((beg (string-match "[^ \t\n\r]" part))
               (end (string-match "[ \t\n\r]*\\'" part)))
           (concat (substring part 0 beg) (pop sorted) (substring part end)))))
     parts "")))

;;;; Sorting text

(defun evil-sort-items--sort-lines (text)
  "Sort the lines of TEXT, comparing them without indentation.
Blank lines stay where they are."
  (evil-sort-items--rebuild
   (evil-sort-items--split text "\n" (make-vector (length text) nil))))

(defun evil-sort-items--list-lines-p (text groups delimiter)
  "Return non-nil if TEXT is one list broken after DELIMITER.
That is, every line break outside GROUPS follows DELIMITER, apart
from those at either end of TEXT."
  (let ((lines (cl-remove-if #'evil-sort-items--blank-p
                             (cl-loop for line in (evil-sort-items--split text "\n" groups)
                                      by #'cddr collect line))))
    (cl-every (lambda (line) (string-suffix-p delimiter (string-trim-right line)))
              (butlast lines))))

(defun evil-sort-items--sort-text (text linewise)
  "Return TEXT sorted.
LINEWISE non-nil means prefer sorting whole lines when there are several."
  (let* ((groups (evil-sort-items--groups text))
         (beg (string-match "[^ \t\n\r]" text))
         (end (string-match "[ \t\n\r]*\\'" text))
         (multiline (and beg (string-match-p "\n" (substring text beg end))))
         parts)
    (cond
     ((null beg) text)
     ;; The whole text is one group, as with `gsa(': sort inside it.
     ((and (aref groups beg) (= (aref groups beg) end))
      (concat (substring text 0 (1+ beg))
              (evil-sort-items--sort-text (substring text (1+ beg) (1- end)) nil)
              (substring text (1- end))))
     ((not multiline)
      (if (setq parts (evil-sort-items--parts text groups evil-sort-items-delimiters))
          (evil-sort-items--rebuild parts)
        text))
     ;; Several lines: other delimiters are more likely part of an item.
     ((setq parts (evil-sort-items--parts
                   text groups
                   (cl-remove-if-not
                    (lambda (delimiter)
                      (and (member delimiter '("," ";"))
                           (or (not linewise)
                               (evil-sort-items--list-lines-p text groups delimiter))))
                    evil-sort-items-delimiters)))
      (evil-sort-items--rebuild parts))
     (t (evil-sort-items--sort-lines text)))))

;;;; Operator

;;;###autoload (autoload 'evil-sort-items "evil-sort-items" nil t)
(evil-define-operator evil-sort-items (beg end type)
  "Sort the items or lines from BEG to END."
  (interactive "<R>")
  (when (eq type 'block)
    (user-error "Sorting a block selection is not supported"))
  (let* ((text (buffer-substring-no-properties beg end))
         (sorted (evil-sort-items--sort-text text (eq type 'line))))
    (unless (string= text sorted)
      (goto-char beg)
      (delete-region beg end)
      (insert sorted))
    (goto-char beg)))

(evil-define-key* '(normal visual) 'global (kbd "gs") #'evil-sort-items)

(provide 'evil-sort-items)
;;; evil-sort-items.el ends here
