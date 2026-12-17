;;; spectec-mode.el --- Major mode for SpecTec specification language -*- lexical-binding: t; -*-
;;; Commentary:
;; Syntax reference: p4spectec/core/src/frontend/lexer.rs
;;; Code:

(defvar spectec-mode-syntax-table
  (let ((st (make-syntax-table)))
    ;; Line comments ;; ... newline (comment style a)
    (modify-syntax-entry ?\; ". 12" st)
    (modify-syntax-entry ?\n ">" st)
    ;; Strings
    (modify-syntax-entry ?\" "\"" st)
    ;; Identifier constituents
    (modify-syntax-entry ?_ "w" st)
    (modify-syntax-entry ?' "w" st)
    (modify-syntax-entry ?$ "w" st)
    st)
  "Syntax table for `spectec-mode'.
Nested block comments (; ... ;) are applied by `spectec-syntax-propertize'.")

;; Nested block comments (; ... ;) as comment style b (so newline, which ends
;; the style-a ;; line comment, does not terminate them).  The `n' flag makes
;; them nest; delimiter chars are tagged only when they form (; or ;), so the
;; ;; line comment above is left untouched.
(defconst spectec-syntax-propertize
  (syntax-propertize-rules
   ("\\((\\)\\(;\\)" (1 ". 1nb") (2 ". 2nb"))
   ("\\(;\\)\\()\\)" (1 ". 3nb") (2 ". 4nb")))
  "Assign nestable style-b comment syntax to (; and ;) delimiters.")

(defconst spectec-keywords
  '("syntax" "extern" "tbl" "relation" "rulegroup" "rule" "var"
    "builtin" "dec" "def" "if" "otherwise" "debug" "mod" "use")
  "SpecTec keywords.")

(defconst spectec-types
  '("bool" "nat" "int" "text")
  "SpecTec built-in types.")

(defconst spectec-constants
  '("eps" "true" "false")
  "SpecTec constants.")

(defconst spectec-font-lock-keywords
  (list
   ;; Comments (;; and nested (; ;)) are fontified from syntax, not here.

   ;; %latex directive
   '("%latex\\_>" . font-lock-preprocessor-face)

   ;; hint( ... )
   '("\\_<hint\\ze(" . font-lock-preprocessor-face)

   ;; Keywords / types / constants
   `(,(regexp-opt spectec-keywords 'symbols) . font-lock-keyword-face)
   `(,(regexp-opt spectec-types 'symbols) . font-lock-type-face)
   `(,(regexp-opt spectec-constants 'symbols) . font-lock-constant-face)

   ;; Function names after dec/def (may be $-prefixed)
   '("\\_<\\(?:dec\\|def\\)\\s-+\\(\\$?[a-zA-Z_][a-zA-Z0-9_']*\\)"
     (1 font-lock-function-name-face))

   ;; Relation / var names after their keyword
   '("\\_<\\(?:relation\\|var\\)\\s-+\\([a-zA-Z_$][a-zA-Z0-9_$']*\\)"
     (1 font-lock-function-name-face))

   ;; Module names after mod/use
   '("\\_<\\(?:mod\\|use\\)\\s-+\\([A-Z][a-zA-Z0-9_']*\\)"
     (1 font-lock-preprocessor-face))

   ;; Rule names (base part and /variant part)
   '("\\_<rule\\(?:group\\)?\\s-+\\([a-zA-Z_$][a-zA-Z0-9_$']*\\)\\(/[a-zA-Z0-9_$']*\\)?"
     (1 font-lock-function-name-face)
     (2 font-lock-variable-name-face nil t))

   ;; Module qualifier of a name: M#x, M#t<...>
   '("\\_<[A-Z][a-zA-Z0-9_']*#" . font-lock-preprocessor-face)

   ;; Silent tag: _UPID
   '("\\_<_[A-Z][a-zA-Z0-9_']*" . font-lock-constant-face)

   ;; Concrete operator literal '...'
   '("'[^'\n]*'" . font-lock-string-face)

   ;; Function calls with $ prefix: $f, $M#f
   '("\\$\\(?:[A-Z][a-zA-Z0-9_']*#\\)?[a-zA-Z_][a-zA-Z0-9_']*" . font-lock-function-name-face)

   ;; Dot-prefixed field id: .id
   '("\\.[a-zA-Z_][a-zA-Z0-9_']*" . font-lock-variable-name-face)

   ;; Type arguments in angle brackets: <foo>
   '("<\\([a-zA-Z_][a-zA-Z0-9_]*\\)>" (1 font-lock-type-face))

   ;; Backtick target brackets: `( `) `[ `] `{ `} `< `>
   '("`[]()[{}<>]" . font-lock-preprocessor-face)

   ;; String literals
   '("\"[^\"]*\"" . font-lock-string-face)

   ;; Numbers: hex, nat, signed
   '("\\_<0x[0-9A-F]+\\(?:_[0-9A-F]+\\)*\\_>" . font-lock-constant-face)
   '("\\_<[0-9]+\\(?:_[0-9]+\\)*\\_>" . font-lock-constant-face)

   ;; Holes: !% %% %N %
   '("!?%\\(?:%\\|[0-9]+\\)?" . font-lock-builtin-face)

   ;; Operators (multi-character first)
   '("==>\\|<=>\\|~>\\*\\|~>\\|=>_\\|->_\\|=>\\|->\\|=/=\\|<=\\|>=\\|:=\\|::\\|:/\\|<:\\|<-\\|>(\\|~~\\|/\\\\\\|\\\\/\\|\\+\\+\\|--\\|\\.\\.\\.\\|\\.\\.\\||-\\|-|"
     . font-lock-builtin-face)
   '("[:;,.|=<>~?^$@*/\\\\+-]" . font-lock-builtin-face))
  "Keyword highlighting for SpecTec mode.")

;;;###autoload
(define-derived-mode spectec-mode prog-mode "SpecTec"
  "Major mode for editing SpecTec specification files."
  :syntax-table spectec-mode-syntax-table
  (setq-local comment-start ";; ")
  (setq-local comment-end "")
  (setq-local comment-start-skip ";;+[ \t]*\\|(;[ \t]*")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function spectec-syntax-propertize)
  (setq-local font-lock-defaults '(spectec-font-lock-keywords))
  (setq-local indent-line-function 'indent-relative))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.spectec\\'" . spectec-mode))

(provide 'spectec-mode)

;;; spectec-mode.el ends here
