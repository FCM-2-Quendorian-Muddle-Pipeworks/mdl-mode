;;; mdl-mode.el --- Major mode for Muddle/MDL and ZIL -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Benjamin Slade

;; Author: Benjamin Slade
;; Maintainer: Benjamin Slade
;; Version: 0.1.0
;; Package-Requires: ((emacs "25.1"))
;; Keywords: languages, lisp
;; URL: https://github.com/emacsomancer/mdl-mode

;;; Commentary:

;; Major mode for editing MDL (Muddle) and ZIL source.
;;
;; Provides reader-aware syntax highlighting, font-lock for selected
;; special forms and definitions, Imenu indexing, and file associations
;; for `.mud' and `.zil' files.
;;
;; The reader scanner handles standard MDL syntax. It does not attempt
;; to interpret runtime `READ-TABLE!-' settings.

;;; Code:

(require 'lisp-mode)
(require 'imenu)
(require 'rainbow-delimiters nil t)

;;;; Customisation

(defgroup mdl nil
  "Editing Muddle/MDL or ZIL source."
  :group 'languages)

;;;; Syntax table

(defvar mdl-mode-syntax-table
  (let ((table (make-syntax-table lisp-mode-syntax-table)))
    ;; MDL compound delimiters.
    (modify-syntax-entry ?\( "()" table)
    (modify-syntax-entry ?\) ")(" table)
    (modify-syntax-entry ?\< "(>" table)
    (modify-syntax-entry ?\> ")<" table)
    (modify-syntax-entry ?\[ "(]" table)
    (modify-syntax-entry ?\] ")[" table)
    (modify-syntax-entry ?\{ "(}" table)
    (modify-syntax-entry ?\} "){" table)

    ;; MDL comments are reader objects, not line comments.
    ;; (single `;' comments out following MDL object, regardless of line breaks)
    (modify-syntax-entry ?\; "." table)
    (modify-syntax-entry ?\n " " table)

    table)
  "Syntax table for MDL mode.")

;;;; Standard MDL reader scanner

(defconst mdl--reader-whitespace
  '(?\s ?\t ?\r ?\n ?\f ?\v)
  "Whitespace characters recognised by the standard MDL reader.")

(defconst mdl--reader-openers
  '((?\( . ?\))
    (?\[ . ?\])
    (?\< . ?\>))
  "Ordinary MDL compound-object delimiters.

Braces are intentionally excluded: a brace representation requires
a preceding type marker.")

(defconst mdl--reader-closers
  '(?\) ?\] ?\> ?\})
  "MDL closing delimiters.")

(defun mdl--reader-skip-whitespace ()
  "Skip standard MDL whitespace at point."
  (while (memq (char-after) mdl--reader-whitespace)
    (forward-char 1)))

(defun mdl--reader-separator-p (char)
  "Return non-nil if CHAR terminates an ordinary MDL atom."
  (or (null char)
      (memq char
            '(?\s ?\t ?\r ?\n ?\f ?\v
              ?, ?# ?' ?\; ?%
              ?\( ?\) ?\[ ?\] ?\< ?\> ?\{ ?\}
              ?\"))))

(defun mdl--reader-scan-atom ()
  "Scan an MDL atom or numeric-looking token from point.
Return the position after the token, or nil if no token was read.

Backslash quotes the following character.  The scanner deliberately
does not attempt numeric conversion or OBLIST lookup."
  (let ((start (point)))
    (while (and (char-after)
                (not (mdl--reader-separator-p (char-after))))
      (if (eq (char-after) ?\\)
          (progn
            (forward-char 1)
            (when (char-after)
              (forward-char 1)))
        (forward-char 1)))
    (and (> (point) start)
         (point))))


(defun mdl--reader-scan-string ()
  "Scan an MDL STRING from point.
Return the position after its closing quote, or nil if incomplete."
  (unless (eq (char-after) ?\")
    (error "Not at an MDL string"))
  (forward-char 1)
  (catch 'mdl--string-end
    (while (char-after)
      (cond
       ((eq (char-after) ?\")
        (forward-char 1)
        (throw 'mdl--string-end (point)))

       ((eq (char-after) ?\\)
        (forward-char 1)
        ;; Only quote and backslash have special string escapes.
        (when (memq (char-after) '(?\" ?\\))
          (forward-char 1)))

       (t
        (forward-char 1))))
    nil))

(defun mdl--reader-scan-compound (close mark &optional bang-close)
  "Scan a compound object from its opening delimiter.
CLOSE is the expected closing delimiter.
MARK controls comment syntax properties.
When BANG-CLOSE is non-nil, accept an optional ! before CLOSE."
  (forward-char 1)
  (catch 'mdl--compound-end
    (while t
      (mdl--reader-skip-whitespace)
      (let ((char (char-after)))
        (cond
         ((null char)
          (throw 'mdl--compound-end nil))

         ((eq char close)
          (forward-char 1)
          (throw 'mdl--compound-end (point)))

         ((and bang-close
               (eq char ?!)
               (eq (char-after (1+ (point))) close))
          (forward-char 2)
          (throw 'mdl--compound-end (point)))

         ;; Do not accept mismatched closers.
         ((memq char mdl--reader-closers)
          (throw 'mdl--compound-end nil))

         ;; Comments are reader comments between compound elements.
         ((eq char ?\;)
          (unless (mdl--reader-scan-comment mark)
            (throw 'mdl--compound-end nil)))

         (t
          (let ((before (point)))
            (unless (mdl--reader-scan-object mark)
              (throw 'mdl--compound-end nil))
            (when (= before (point))
              (throw 'mdl--compound-end nil)))))))))

(defun mdl--reader-scan-comment (mark)
  "Scan one MDL semicolon comment object at point.
If MARK is non-nil, install syntax properties for the comment.
Return the position after the comment, or nil if incomplete."
  (let ((start (point))
        end)
    (unless (eq (char-after) ?\;)
      (error "Not at an MDL comment"))
    (forward-char 1)
    (setq end (mdl--reader-scan-object nil))
    (when end
      (when mark
        ;; A style-1 comment starts at the semicolon and ends at
        ;; the final character of the one object being commented.
        (put-text-property
         start (1+ start)
         'syntax-table (string-to-syntax "< 1"))
        (put-text-property
         (1- end) end
         'syntax-table (string-to-syntax "> 1")))
      end)))

(defun mdl--reader-scan-object (mark)
  "Scan one standard MDL object at point.
MARK controls syntax highlighting of comments encountered inside it.
Return the position after the object, or nil if incomplete."
  (mdl--reader-skip-whitespace)
  (let ((char (char-after)))
    (cond
     ;; End of buffer.
     ((null char)
      nil)

     ;; A comment is consumed as reader trivia.
     ((eq char ?\;)
      (mdl--reader-scan-comment mark))

     (t
      (mdl--reader-scan-object-1 mark)))))

(defun mdl--reader-scan-object-1 (mark)
  "Scan one MDL object at point, without skipping whitespace."
  (let ((char (char-after)))
    (cond
     ;; STRING.
     ((eq char ?\")
      (mdl--reader-scan-string))

     ;; LIST, VECTOR, FORM.
     ((assq char mdl--reader-openers)
      (mdl--reader-scan-compound
       (cdr (assq char mdl--reader-openers))
       mark))

     ;; LVAL, GVAL, QUOTE.
     ((memq char '(?. ?, ?\'))
      ;; A leading period followed by a digit can begin a FLOAT.
      (if (and (eq char ?.)
               (let ((next (char-after (1+ (point)))))
                 (and next (<= ?0 next) (<= next ?9))))
          (mdl--reader-scan-atom)
        (forward-char 1)
        (mdl--reader-scan-object mark)))

     ;; Typed object: #TYPE object.
     ;; Braces are accepted only in this context.
     ((eq char ?#)
      (forward-char 1)
      (let ((type-end (mdl--reader-scan-atom)))
        (when type-end
          (mdl--reader-skip-whitespace)
          (if (eq (char-after) ?\{)
              (mdl--reader-scan-typed-braces mark)
            (mdl--reader-scan-object mark)))))

     ;; UVECTOR: ![ ... ] or ![ ... !].
     ((and (eq char ?!)
           (eq (char-after (1+ (point))) ?\[))
      (forward-char 1)
      (mdl--reader-scan-compound ?\] mark t))

     ;; SEGMENT: !< ... > or !< ... !>.
     ((and (eq char ?!)
           (eq (char-after (1+ (point))) ?\<))
      (forward-char 1)
      (mdl--reader-scan-compound ?\> mark t))

     ;; CHARACTER: !\x or !"x.
     ((and (eq char ?!)
           (memq (char-after (1+ (point))) '(?\\ ?\")))
      (forward-char 2)
      (when (char-after)
        (forward-char 1)
        (point)))

     ;; Reader macro prefixes: %object and %%object.
     ((eq char ?%)
      (forward-char 1)
      (when (eq (char-after) ?%)
        (forward-char 1))
      (mdl--reader-scan-object mark))

     ;; An unrecognised ! form is conservatively treated as an atom.
     (t
      (mdl--reader-scan-atom)))))

(defun mdl--reader-scan-typed-braces (mark)
  "Scan a typed brace representation beginning at point."
  (when (eq (char-after) ?\{)
    (mdl--reader-scan-compound ?\} mark)))

;;;; Syntax propertisation

(defun mdl--syntax-propertise (_start _end)
  "Install syntax properties for standard MDL comments.
Scan from the beginning so that comments spanning lines and
nested inside compound objects are recognised consistently."
  (save-excursion
    (goto-char (point-min))
    (while (< (point) (point-max))
      (mdl--reader-skip-whitespace)
      (let ((before (point)))
        (when (< before (point-max))
          (mdl--reader-scan-object t)
          ;; Never rewind after a failed scan. If the scanner
          ;; made no progress, skip one character to guarantee
          ;; termination.
          (when (<= (point) before)
            (forward-char 1)))))))

(defun mdl--extend-syntax-region (_start _end)
  "Extend syntax propertisation to the entire buffer."
  (cons (point-min) (point-max)))

;;;; Font locking

(defun mdl--search-code (regexp limit)
  "Search for REGEXP up to LIMIT, ignoring strings and comments."
  (let (found)
    (while (and (not found)
                (re-search-forward regexp limit t))
      (let* ((begin (match-beginning 0))
             (end (match-end 0))
             (state (save-match-data
                      (syntax-ppss begin))))
        (goto-char end)
        (unless (or (nth 3 state)
                    (nth 4 state))
          (setq found t))))
    found))

(defun mdl--match-keyword (limit)
  "Match selected MDL and ZIL special forms up to LIMIT."
  (mdl--search-code
   (concat
    "<\\("
    (regexp-opt
     '("DEFINE" "DEFMAC" "SETG" "SET"
       "GDECL" "MANIFEST" "FLOAD"
       "PACKAGE" "ENDPACKAGE" "ENTRY" "USE"
       "COND" "PROG" "REPEAT" "RETURN"
       "AGAIN" "BIND" "UNBIND"
       ;; ZIL definition forms.
       "ROUTINE" "OBJECT" "ROOM" "GLOBAL"
       "CONSTANT" "PROPDEF" "SYNTAX")
     t)
    "\\)\\_>")
   limit))

(defun mdl--match-local-reference (limit)
  "Match MDL local-value references such as .FN."
  (mdl--search-code
   "\\.\\([[:alpha:]][[:alnum:]!?_-]*\\)"
   limit))

(defun mdl--match-global-reference (limit)
  "Match MDL global-value references such as ,WINNERS."
  (mdl--search-code
   ",\\([[:alpha:]][[:alnum:]!?_-]*\\)"
   limit))

(defconst mdl--function-definition-forms
  '("DEFINE" "DEFMAC" "ROUTINE")
  "Forms that introduce function definitions.")

(defconst mdl--variable-definition-forms
  '("GLOBAL" "OBJECT" "ROOM" "PROPDEF" "SYNTAX")
  "Forms that introduce variable-like definitions.")

(defconst mdl--constant-definition-forms
  '("CONSTANT")
  "Forms that introduce constant definitions.")

(defconst mdl--imenu-definition-forms
  '("DEFINE" "DEFMAC" "ENTRY"
    "ROUTINE" "OBJECT" "ROOM" "GLOBAL"
    "CONSTANT" "PROPDEF" "SYNTAX")
  "Forms whose definitions should appear in Imenu.")

(defun mdl--match-definition (limit forms)
  "Match the name introduced by one of FORMS, up to LIMIT.
Skip whitespace and MDL reader comments between the form and its name.
On success, match group 1 is the definition name."
  (let ((regexp
         (concat
          "<\\(" (regexp-opt forms t) "\\)\\_>"))
        found)
    (while (and (not found)
                (mdl--search-code regexp limit))
      (let ((form-start (match-beginning 0))
            (form-end (match-end 0))
            name-start name-end)
        (goto-char form-end)
        (mdl--reader-skip-whitespace)
        ;; A semicolon comment consumes one reader object.
        (while (eq (char-after) ?\;)
          (if (mdl--reader-scan-comment nil)
              (mdl--reader-skip-whitespace)
            (goto-char limit)))
        (setq name-start (point))
        (when (and (< name-start limit)
                   (mdl--reader-scan-atom))
          (setq name-end (point))
          (set-match-data
           (list form-start name-end name-start name-end))
          (setq found t))))
    found))

(defun mdl--match-function-definition (limit)
  "Match function definition names up to LIMIT."
  (mdl--match-definition limit mdl--function-definition-forms))

(defun mdl--match-variable-definition (limit)
  "Match variable-like definition names up to LIMIT."
  (mdl--match-definition limit mdl--variable-definition-forms))

(defun mdl--match-constant-definition (limit)
  "Match constant definition names up to LIMIT."
  (mdl--match-definition limit mdl--constant-definition-forms))

(defconst mdl-mode-font-lock-keywords
  '(
    ;; Special forms.
    (mdl--match-keyword
     (1 font-lock-keyword-face))

    ;; Names introduced by definition forms.
    (mdl--match-function-definition
     (1 font-lock-function-name-face))
    (mdl--match-variable-definition
     (1 font-lock-variable-name-face))
    (mdl--match-constant-definition
     (1 font-lock-constant-face))

    ;; MDL value references.
    (mdl--match-local-reference
     (1 font-lock-variable-name-face))
    (mdl--match-global-reference
     (1 font-lock-constant-face)))
  "Font-lock rules for MDL and ZIL mode.")

;;;; Comment insertion

(defun mdl-insert-comment ()
  "Insert an empty MDL string comment."
  (interactive)
  (insert "; ")
  (backward-char 1))

;;;; Imenu

(defun mdl-imenu-create-index ()
  "Create an Imenu index of MDL and ZIL definitions."
  (let (definitions)
    (save-excursion
      (goto-char (point-min))
      (while (mdl--match-definition
              (point-max) mdl--imenu-definition-forms)
        (push
         (cons (match-string-no-properties 1)
               (match-beginning 1))
         definitions)))
    (nreverse definitions)))

;;;; Keymap

(defvar mdl-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map lisp-mode-map)
    (define-key map (kbd "M-;") #'mdl-insert-comment)
    map)
  "Keymap for MDL mode.")

;;;; Indentation
(defcustom mdl-body-indent 2
  "Number of columns to indent MDL/ZIL form bodies."
  :type 'integer
  :group 'mdl)

(defcustom mdl-indent-specs
  '((define . 2)
    (routine . 2)
    (object . 1)
    (prog . 1))
  "Indentation specifications for MDL and ZIL forms.
Each entry is (FORM . NUMBER), where NUMBER is the number
of distinguished arguments before the body."
  :type '(alist :key-type symbol :value-type integer)
  :group 'mdl)

(defun mdl--lisp-indent-function (indent-point state)
  "Indent MDL/ZIL forms using Lisp indentation as the foundation.
Use `mdl-indent-specs' for forms with distinguished header
arguments; delegate all other forms to `lisp-indent-function'."
  (let* ((form
          (save-excursion
            (goto-char (1+ (nth 1 state)))
            (let ((start (point)))
              (skip-syntax-forward "w_")
              (and (> (point) start)
                   (intern-soft
                    (downcase
                     (buffer-substring-no-properties start (point)))))))
         (count (cdr (assq form mdl-indent-specs))))
    (if count
        (let ((lisp-body-indent mdl-body-indent))
          (lisp-indent-specform count state indent-point))
      (common-lisp-indent-function indent-point state)))))

;;;; Major mode

;;;###autoload
(define-derived-mode mdl-mode lisp-mode "MDL/ZIL"
  "Major mode for editing MDL/Muddle and ZIL source.

Uses a conservative scanner for their shared reader syntax.
It does not attempt to interpret runtime READ-TABLE!- settings."
  
  :syntax-table mdl-mode-syntax-table
  :keymap mdl-mode-map

  ;; Reader-aware comment syntax.
  (setq-local syntax-propertize-function
              #'mdl--syntax-propertise)
  (setq-local syntax-propertize-extend-region-functions
              '(mdl--extend-syntax-region))

  ;; MDL-specific font lock.
  (setq-local font-lock-defaults
              '(mdl-mode-font-lock-keywords nil t))

  ;; Definition navigation.
  (setq-local imenu-create-index-function
              #'mdl-imenu-create-index)

  ;; Reader comments are objects, not line comments.
  ;; MDL reader comments: `;' followed by one reader object.
  (setq-local comment-start ";")
  (setq-local comment-end "")
  (setq-local comment-start-skip ";+\\s-*")
  (setq-local comment-use-syntax t)
  
  ;; Delimiter visualisation.
  (when (fboundp 'rainbow-delimiters-mode)
    (rainbow-delimiters-mode 1))

  ;; Indentation
  (setq-local lisp-indent-function #'mdl--lisp-indent-function)
  (setq-local indent-line-function #'lisp-indent-line))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.mud\\'" . mdl-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.zil\\'" . mdl-mode))

(provide 'mdl-mode)

;;; mdl-mode.el ends here
