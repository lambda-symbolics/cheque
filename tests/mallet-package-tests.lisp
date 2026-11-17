(in-package #:cheque)

(fiveam:in-suite cheque)

;;;; -- Mallet Package Token Compatibility --

(fiveam:test test-source-mallet-package-tokens
  "Extract package tokens intact at delimiters and EOF, including reader escapes."
  (dolist (case '(("#:cl)" 1 0 "#:cl")
                  ("#:cl " 1 0 "#:cl")
                  ("#:cl;comment" 1 0 "#:cl")
                  ("#:cl(" 1 0 "#:cl")
                  ("#:cl" 1 0 "#:cl")
                  ("\"cl\")" 1 0 "\"cl\"")
                  ("\"cl\"" 1 0 "\"cl\"")
                  ("|cl|)" 1 0 "|cl|")
                  ("|cl|" 1 0 "|cl|")
                  ("#:|a b|)" 1 0 "#:|a b|")
                  ("foo|bar|baz)" 1 0 "foo|bar|baz")
                  ("foo|bar|baz" 1 0 "foo|bar|baz")
                  ("foo|bar|baz|qu ux|end)" 1 0 "foo|bar|baz|qu ux|end")
                  ("#:foo|bar|baz)" 1 0 "#:foo|bar|baz")
                  ("#:foo|bar|baz|qu ux|end)" 1 0 "#:foo|bar|baz|qu ux|end")
                  ("#:a\\ b)" 1 0 "#:a\\ b")
                  ("|a\\|b|)" 1 0 "|a\\|b|")
                  ("\"a\\\"b\")" 1 0 "\"a\\\"b\"")
                  ("'cl)" 1 0 "'cl")
                  ("  #:cl)" 1 2 "#:cl")
                  ("#:cl" 0 0 nil)
                  ("#:cl" 2 0 nil)
                  ("#:cl" 1 4 nil)
                  (")" 1 0 nil)
                  ("" 1 0 nil)))
    (destructuring-bind (text line column expected) case
      (fiveam:is (equal expected (source-mallet--package-token text line column)))))
  (fiveam:is (equal "#:second"
                   (source-mallet--package-token (format nil "first~%  #:second)") 2 2))))

(-> source-mallet-tests--package-findings (string) list)
(defun source-mallet-tests--package-findings (text)
  "Run the configured integration and return its package-designator findings."
  (remove-if-not
   (lambda (finding)
     (equal "mallet/defpackage-interned-symbol" (source-finding-rule finding)))
   (source-rule-findings (make-instance 'source-mallet-rule)
                         (source-file-create "src/package.lisp" text))))

(fiveam:test test-source-mallet-package-clauses
  "Check every upstream package clause through the configured Cheque adapter."
  (dolist (case '((":use" "#:cl" ":cl" 1)
                  (":export" "#:name" ":name" 1)
                  (":shadow" "#:name" ":name" 1)
                  (":intern" "#:name" ":name" 1)
                  (":nicknames" "#:name" ":name" 1)
                  (":import-from" "#:other #:name" ":other :name" 2)
                  (":shadowing-import-from" "#:other #:name" ":other :name" 2)
                  (":local-nicknames" "(#:short #:other)" "(:short :other)" 2)
                  (":mix" "#:other" ":other" 1)
                  (":reexport" "#:name" ":name" 1)
                  (":use-reexport" "#:other" ":other" 1)
                  (":unintern" "#:name" ":name" 1)
                  (":recycle" "#:other" ":other" 1)))
    (destructuring-bind (clause valid invalid count) case
      (dolist (operator '("defpackage" "uiop:define-package"))
        (fiveam:is (null (source-mallet-tests--package-findings
                          (format nil "(~A #:sample (~A ~A))" operator clause valid))))
        (let ((findings (source-mallet-tests--package-findings
                         (format nil "(~A #:sample (~A ~A))" operator clause invalid))))
          (fiveam:is (= count (length findings)))
          (fiveam:is (every (lambda (finding) (= 1 (source-finding-line finding))) findings)))))))

(fiveam:test test-source-mallet-package-designators
  "Keep valid designators and diagnose interned ones without changing other rules."
  (dolist (token '("#:sample" "\"sample\"" "#:|sample name|" "#:sample\\ name"))
    (fiveam:is (null (source-mallet-tests--package-findings
                      (format nil "(in-package ~A)" token))))
    (fiveam:is (null (source-mallet-tests--package-findings
                      (format nil "(defpackage ~A)" token)))))
  (dolist (token '(":sample" "sample" "cl:sample" "|sample|" "sample\\ name"))
    (fiveam:is (= 1 (length (source-mallet-tests--package-findings
                             (format nil "(in-package ~A)" token)))))
    (fiveam:is (= 1 (length (source-mallet-tests--package-findings
                             (format nil "(defpackage ~A)" token))))))
  (dolist (text '("(defpackage)" "(in-package)"
                   "(defpackage #:sample (:local-nicknames (#:only)))"
                   "(defpackage #:sample (:documentation \"sample\") (:size 10))"
                   "(defpackage #:sample (:unknown :ignored))"))
    (fiveam:is (null (source-mallet-tests--package-findings text))))
  (fiveam:is (typep (source-mallet--make-rule ':defpackage-interned-symbol)
                   'source-mallet-package-rule))
  (fiveam:is (not (typep (source-mallet--make-rule ':no-ignore-errors)
                        'source-mallet-package-rule)))
  (let ((findings (source-mallet-tests--package-findings
                   (format nil "; heading~%(in-package :sample)"))))
    (fiveam:is (= 1 (length findings)))
    (fiveam:is (= 2 (source-finding-line (first findings))))
    (fiveam:is (= 12 (source-finding-column (first findings))))))
