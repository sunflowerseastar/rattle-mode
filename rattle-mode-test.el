;;; rattle-mode-test.el --- Tests for rattle-mode  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'rattle-mode)

(defmacro rattle-test--with-buffer (source &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,source)
     (rattle-mode)
     (font-lock-ensure)
     ,@body))

(defun rattle-test--face (text)
  "Find the face at the first occurrence of TEXT."
  (goto-char (point-min))
  (search-forward text)
  (get-text-property (match-beginning 0) 'face))

(ert-deftest rattle-test-file-association ()
  (with-temp-buffer
    (setq buffer-file-name "/tmp/example.rt")
    (set-auto-mode)
    (should (derived-mode-p 'prog-mode))
    (should (eq major-mode 'rattle-mode))))

(ert-deftest rattle-test-declarations ()
  (rattle-test--with-buffer
      "#[total]\npub fn pick(ids: &[u16]) -> Option<u16>\n    ensures { (k : ℕ) → true }\n{ let mut n = 0; prove! { n ≡ 0 }; None }"
    (dolist (entry '(("total" . font-lock-preprocessor-face)
                     ("pub" . font-lock-keyword-face)
                     ("pick" . font-lock-function-name-face)
                     ("u16" . font-lock-type-face)
                     ("Option" . font-lock-type-face)
                     ("ensures" . font-lock-keyword-face)
                     ("ℕ" . font-lock-type-face)
                     ("n =" . font-lock-variable-name-face)
                     ("prove!" . font-lock-builtin-face)))
      (should (eq (rattle-test--face (car entry)) (cdr entry))))
    (should-not (rattle-test--face "{ n ≡"))))

(ert-deftest rattle-test-quotes ()
  (rattle-test--with-buffer
      "fn f<'a>(s: &'a str) { 'scan: loop { break 'scan; } b'X'; '\\''; '\"'; '\\u{ab}'; true }"
    (should (eq (rattle-test--face "'a") 'font-lock-constant-face))
    (should (eq (rattle-test--face "'scan") 'font-lock-constant-face))
    (dolist (text '("X" "\\''" "\"" "\\u{ab}"))
      (should (eq (rattle-test--face text) 'font-lock-string-face)))
    (should (eq (rattle-test--face "true") 'font-lock-constant-face))))

(ert-deftest rattle-test-comments ()
  (rattle-test--with-buffer
      "/* outer /* inner */ still */\n/// hello\nghost { -- proof\n  from m use x };\nfn f() {}"
    (dolist (text '("still" "hello" "proof"))
      (should (eq (rattle-test--face text) 'font-lock-comment-face)))
    (should (eq (rattle-test--face "fn") 'font-lock-keyword-face))))

(ert-deftest rattle-test-raw-string ()
  (rattle-test--with-buffer "br##\"first\n\"# // inside\\\"##; let answer = 42;"
    (should (eq (rattle-test--face "inside") 'font-lock-string-face))
    (should (eq (rattle-test--face "let") 'font-lock-keyword-face))
    (goto-char (point-min))
    (search-forward "br##")
    (delete-char -1)
    (font-lock-ensure)
    (should (eq (rattle-test--face "inside") 'font-lock-comment-face))))

(ert-deftest rattle-test-indentation ()
  (rattle-test--with-buffer
      "fn f(\nx: u8,\n) -> u8\nrequires { x > 0 }\nensures {\nresult ≡ x\n}\n{\nif true {\nx\n}\n}\n"
    (let ((rattle-indent-offset 2))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string)
                     "fn f(\n  x: u8,\n) -> u8\n  requires { x > 0 }\n  ensures {\n    result ≡ x\n  }\n{\n  if true {\n    x\n  }\n}\n")))))

(ert-deftest rattle-test-indent-preserves-point ()
  (rattle-test--with-buffer "fn f() {\nif true {\na();\n} else {\nother();\n}\n}"
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   "fn f() {\n    if true {\n        a();\n    } else {\n        other();\n    }\n}"))
    (goto-char (point-min))
    (search-forward "oth")
    (delete-region (line-beginning-position) (- (point) 3))
    (rattle-indent-line)
    (should (looking-at-p "er()"))))

(ert-deftest rattle-test-uncomment ()
  (rattle-test--with-buffer "/* test */\n"
    (uncomment-region (point-min) (point-max))
    (should (equal (buffer-string) "test\n"))))

(ert-deftest rattle-test-context ()
  (rattle-test--with-buffer
      "let spec = r#\" -- /* 'a \"#; let always = -- number; String::from(spec);"
    (should (eq (char-syntax ?') ?.))
    (should (eq (rattle-test--face "-- /*") 'font-lock-string-face))
    (should (eq (rattle-test--face "spec") 'font-lock-variable-name-face))
    (should-not (rattle-test--face "number"))
    (should-not (rattle-test--face "from"))))

(ert-deftest rattle-test-antt-file ()
  (with-temp-buffer
    (setq buffer-file-name "Invariants.antt")
    (set-auto-mode)
    (should (eq major-mode 'rattle-antt-mode))
    (insert "loop-id = λ now. ?step\n")
    (comment-region (point-min) (point-max))
    (should (equal (buffer-string) "-- loop-id = λ now. ?step\n"))
    (uncomment-region (point-min) (point-max))
    (should (equal (buffer-string) "loop-id = λ now. ?step\n"))))

(ert-deftest rattle-test-antt-proofs ()
  (with-temp-buffer
    (rattle-antt-mode)
    (insert "from std.Path use refl\n"
            "abbrev pub count-bound {𝓁} : ℕ → Type 0\n"
            "count-bound = record { loop-id = λ now. ?goal }\n"
            "pub ruleset default_tactic = (omega, grind)\n")
    (font-lock-ensure)
    (dolist (entry '(("from" . font-lock-keyword-face)
                     ("pub" . font-lock-keyword-face)
                     ("count-bound" . font-lock-function-name-face)
                     ("ℕ" . font-lock-type-face)
                     ("Type" . font-lock-type-face)
                     ("λ" . font-lock-keyword-face)
                     ("?goal" . font-lock-warning-face)
                     ("default_tactic" . font-lock-function-name-face)
                     ("omega" . font-lock-builtin-face)))
      (should (eq (rattle-test--face (car entry)) (cdr entry))))))

(ert-deftest rattle-test-antt-syntax ()
  (with-temp-buffer
    (rattle-antt-mode)
    (insert "{-- outer {- inner -} still --}\n"
            "x = a--b «in» -- line\n"
            "y = \"-- string\"\n"
            "z = b'\"'\n"
            "pub data Tree : Type 0 where\n")
    (font-lock-ensure)
    (should (eq (rattle-test--face "still") 'font-lock-comment-face))
    (should (eq (rattle-test--face "line") 'font-lock-comment-face))
    (should (eq (rattle-test--face "string") 'font-lock-string-face))
    (should (eq (rattle-test--face "Tree") 'font-lock-type-face))
    (should-not (rattle-test--face "--b"))
    (should-not (rattle-test--face "in»"))
    (should (zerop (car (syntax-ppss (point-max)))))
    (should-not (syntax-ppss-context (syntax-ppss (point-max))))))

(ert-deftest rattle-test-antt-layout ()
  (with-temp-buffer
    (rattle-antt-mode)
    (insert "pub data Tree : Type 0 where\n  leaf : Tree\n\nroot : Tree\nroot = leaf\n")
    (let ((before (buffer-string)))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) before)))
    (goto-char (point-min))
    (forward-line 2)
    (indent-according-to-mode)
    (should (= (current-indentation) 2))))

;;; rattle-mode-test.el ends here
