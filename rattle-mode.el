;;; rattle-mode.el --- Major modes for Rattle and AnTT  -*- lexical-binding: t; -*-

;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
;; Keywords: languages

(require 'seq)

(defgroup rattle nil
  "Editing Rattle source files."
  :group 'languages)

(defcustom rattle-indent-offset 4
  "Number of spaces per indentation level in Rattle."
  :type 'integer
  :safe #'natnump)

(defvar rattle-mode-syntax-table
  (let ((table (make-syntax-table)))
    (dolist (c (string-to-list "+-=%&|^!@~<>#'$?"))
      (modify-syntax-entry c "." table))
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    table))

(defconst rattle--clause
  (rx symbol-start
      (group (or "requires" "ensures" "always" "canceled"
                 "panics_only_if" "total_if" "spec"))
      symbol-end (? "*") (* blank) (? (+ (or word "_")) (+ blank)) "{"))

(defconst rattle--contract-start
  (concat rattle--clause "\\|" (rx symbol-start (or "ghost" "prove!"))))

(defun rattle--contract-opener-p (pos)
  "Return non-nil for a brace at POS introducing AnTT text."
  (goto-char pos)
  (when (eq (char-after) ?{)
    (beginning-of-line)
    (re-search-forward rattle--contract-start (1+ pos) t)))

(defun rattle--in-contract-p (pos)
  "Return non-nil when POS is inside a contract or ghost block."
  (save-excursion
    (save-match-data
      (let ((state (syntax-ppss pos)))
        (and (not (syntax-ppss-context state))
             (seq-some #'rattle--contract-opener-p (nth 9 state)))))))

(defun rattle--raw-quote-p ()
  "Return non-nil just after the opening or closing quote of a raw string."
  (save-excursion
    (backward-char)
    (let ((state (syntax-ppss)))
      (cond
       ;; A generic string fence must close with at least as many hashes.
       ((eq t (nth 3 state))
        (let ((hashes (save-excursion
                        (goto-char (nth 8 state))
                        (- (skip-chars-backward "#")))))
          (forward-char)
          (>= (skip-chars-forward "#") hashes)))
       ((not (syntax-ppss-context state))
        (skip-chars-backward "#")
        (looking-back (rx symbol-start (? (any "bc")) "r")
                      (max (point-min) (- (point) 2))))))))

(defconst rattle--syntax-propertize
  (syntax-propertize-rules
   ;; A lifetime or loop label has no closing apostrophe.
   ((rx (group "'") (or (not (any "'\\\n"))
                        (seq "\\" (or (seq "x" xdigit xdigit)
                                      (seq "u{" (+ (any xdigit "_")) "}")
                                      nonl)))
        (group "'"))
    (1 "\"") (2 "\""))
   ("\"" (0 (when (rattle--raw-quote-p) (string-to-syntax "|"))))
   ("\\\\"
    (0 (when (eq t (nth 3 (save-excursion (syntax-ppss (match-beginning 0)))))
         (string-to-syntax "."))))
   ;; AnTT line comments inside contracts.
   ((rx (or bol space) (group "--"))
    (1 (when (rattle--in-contract-p (match-beginning 1))
         (string-to-syntax "< b"))))))

(defconst rattle--font-lock-keywords
  (rx-let ((name (+ (or word "_"))))
    `((,(rx "#" (? "!") "[" (group name))
       (1 font-lock-preprocessor-face))
      (,(rx symbol-start (group name "!") (* blank) (any "({["))
       (1 font-lock-builtin-face))
      (,(rx "'" name) . font-lock-constant-face)
      (,(rx symbol-start "fn" (+ blank) (group name))
       (1 font-lock-function-name-face))
      (,(rx symbol-start "let" (+ blank) (? "mut" (+ blank))
            (group (or lower "_") (* (or word "_"))))
       (1 font-lock-variable-name-face))
      (,rattle--clause (1 font-lock-keyword-face))
      (,(rx symbol-start (group "from") (+ blank)) (1 font-lock-keyword-face))
      (,(regexp-opt
         '("as" "async" "await" "break" "const" "continue" "crate" "do"
           "dyn" "else" "enum" "extern" "final" "fn" "for" "ghost" "if"
           "impl" "in" "let" "loop" "match" "mod" "move" "mut" "pub" "ref"
           "return" "self" "static" "struct" "super" "trait" "type" "unsafe"
           "use" "where" "while" "requires" "ensures" "elim" "record" "λ") 'symbols)
       . font-lock-keyword-face)
      (,(regexp-opt '("bool" "char" "str" "f32" "f64" "isize" "usize"
                      "i8" "i16" "i32" "i64" "i128" "u8" "u16" "u32"
                      "u64" "u128" "ℕ" "ℤ") 'symbols)
       . font-lock-type-face)
      (,(regexp-opt '("true" "false" "None") 'symbols) . font-lock-constant-face)
      (,(rx symbol-start digit (* (or word "_"))) . font-lock-constant-face)
      (,(rx symbol-start upper (+ (any upper digit "_")) symbol-end)
       . font-lock-constant-face)
      (,(rx symbol-start upper (* (or word "_"))) . font-lock-type-face))))

(defun rattle--indentation ()
  "Compute indentation at the first nonblank character of a line."
  (let* ((state (syntax-ppss))
         (open (nth 1 state)))
    (unless (syntax-ppss-context state)
      (+ (if (looking-at-p rattle--clause) rattle-indent-offset 0)
         (if (and open (not (looking-at-p "\\s)"))) rattle-indent-offset 0)
         (if open (save-excursion (goto-char open) (current-indentation)) 0)))))

(defun rattle-indent-line ()
  "Indent the current line, preserving point within code."
  (interactive)
  (let ((column (save-excursion (back-to-indentation) (rattle--indentation))))
    (cond ((not column) 'noindent)
          ((<= (current-column) (current-indentation)) (indent-line-to column))
          (t (save-excursion (indent-line-to column))))))

;;;###autoload
(define-derived-mode rattle-mode prog-mode "Rattle"
  (setq-local font-lock-defaults '(rattle--font-lock-keywords))
  (setq-local syntax-propertize-function rattle--syntax-propertize)
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip
              (rx (or (seq "//" (* (any "/!"))) (seq "/" (+ "*")) "--")
                  (* blank)))
  (setq-local electric-indent-chars (cons ?} electric-indent-chars))
  (setq-local indent-tabs-mode nil)
  (setq-local indent-line-function #'rattle-indent-line))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.rt\\'" . rattle-mode))

(defvar rattle-antt-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?{ "(}1n" table)
    (modify-syntax-entry ?} "){4n" table)
    (modify-syntax-entry ?- "_ 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    (dolist (c '(?' ?? ?« ?»))
      (modify-syntax-entry c "_" table))
    table))

(defconst rattle-antt--syntax-propertize
  (syntax-propertize-rules
   ;; A line comment starts at a token boundary.  After { the first
   ;; dash already belongs to the opening block comment delimiter.
   ((rx (or bol blank (any "\"(),.;@}»⦃⦄")) (group "-") "-") (1 "< b"))
   ((rx symbol-start "b" (group "'")
        (or (not (any "'\\\n")) (seq "\\" (or (seq "x" xdigit xdigit) nonl)))
        (group "'"))
    (1 "\"") (2 "\""))))

(defconst rattle-antt--font-lock-keywords
  `((,(regexp-opt
       '("abbrev" "as" "axiom" "coe" "com" "data" "deriving" "do" "elim"
         "fcoe" "from" "hcom" "in" "infix" "infixl" "infixr" "instance"
         "let" "mod" "module" "mutual" "open" "package" "pattern" "pub"
         "record" "ruleset" "tcoe" "unfold" "unfoldable" "unfolding"
         "use" "where" "λ") 'symbols)
     . font-lock-keyword-face)
    (,(rx symbol-start "?" (* (or word (syntax symbol)))) . font-lock-warning-face)
    (,(rx (or "{!" "!}")) . font-lock-warning-face)
    (,(rx symbol-start (or upper (any "ℕℤℚℝ𝕀𝔽")) (* (or word (syntax symbol))))
     . font-lock-type-face)
    (,(rx bol (* blank)
          (* (or "pub" "abbrev" "axiom" "unfoldable" "instance" "pattern" "ruleset")
             (+ blank))
          (group (+ (or word (syntax symbol))))
          (* blank) (? "{" (* (not (any "}\n"))) "}" (* blank)) (any ":="))
     (1 font-lock-function-name-face))
    (,(regexp-opt '("grind" "grind_qf" "omega" "refl" "rw" "simp" "hlevel"
                    "search" "absurd" "only") 'symbols)
     . font-lock-builtin-face)
    (,(rx symbol-start (or "true" "false" (seq digit (* (or word "_")))) symbol-end)
     . font-lock-constant-face)
    (,(rx symbol-start (any "→↦×≡≢≤≥⊎⊤⊥") symbol-end) . font-lock-builtin-face)))

(defun rattle-antt--indent-line ()
  "Follow the previous line on blank lines, preserving AnTT layout elsewhere."
  (if (save-excursion (back-to-indentation) (eolp))
      (indent-relative t t)
    'noindent))

;;;###autoload
(define-derived-mode rattle-antt-mode prog-mode "AnTT"
  "Major mode for AnTT specifications and proofs."
  (setq-local font-lock-defaults '(rattle-antt--font-lock-keywords))
  (setq-local syntax-propertize-function rattle-antt--syntax-propertize)
  (setq-local comment-start "-- ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx (or "--" "{-") (* blank)))
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width 2)
  (setq-local electric-indent-inhibit t)
  (setq-local indent-line-function #'rattle-antt--indent-line))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.antt\\'" . rattle-antt-mode))

(provide 'rattle-mode)
;;; rattle-mode.el ends here
