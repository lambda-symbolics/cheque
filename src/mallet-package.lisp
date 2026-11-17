(in-package #:cheque)

;;;; -- Mallet Package Token Compatibility --

;; Mallet https://github.com/fukamachi/mallet at 553c9092239e8a215dfb88650cc8facd2569be2b
;; discards a destructive NREVERSE result in EXTRACT-SYMBOL-SOURCE-AT.
;; Remove this finite rule adapter when the selected upstream extractor passes
;; delimiter, EOF, string and pipe cases with NREVERSE declared NOTINLINE.

(defclass source-mallet-package-rule
    (mallet/rules/forms/package:interned-package-symbol-rule)
  ()
  (:documentation "The upstream package rule with non-destructive token extraction."))

(defmethod mallet/rules/base:check-form ((rule source-mallet-package-rule) form file)
  "Check the same package designators as Mallet with intact source tokens."
  (check-type form mallet/parser:form)
  (check-type file pathname)
  (let* ((expression (mallet/parser:form-expr form))
         (references (cond
                       ((mallet/rules/forms/package::defpackage-form-p expression)
                        (cons (cons (second expression) "defpackage")
                              (mapcan #'source-mallet--clause-references (rest (rest expression)))))
                       ((mallet/rules/forms/package::in-package-form-p expression)
                        (list (cons (second expression) "in-package")))
                       (t
                        nil))))
    (when references
      (let ((text (uiop:read-file-string file)))
        (loop for (symbol . context) in references
              append (source-mallet--package-symbol-findings
                      :symbol symbol :context context :text text
                      :form form :file file :rule rule))))))

(-> source-mallet--make-rule (t) mallet/rules/base:rule)
(defun source-mallet--make-rule (name)
  "Construct NAME, adapting only the upstream package-designator rule."
  (let ((rule (mallet/rules:make-rule name)))
    (if (typep rule 'mallet/rules/forms/package:interned-package-symbol-rule)
        (change-class rule 'source-mallet-package-rule)
        rule)))

(-> source-mallet--package-token (string integer integer) (or null string))
(defun source-mallet--package-token (text line column)
  "Extract the token at one-based LINE and zero-based COLUMN without reversing it."
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (when (and (plusp line) (<= line (length lines)))
      (let* ((text   (nth (1- line) lines))
             (length (length text)))
        (when (< column length)
          (let ((state   nil)
                (escaped nil))
            (let ((end (loop for index from column below length
                             for character = (char text index)
                             do (cond
                                  (escaped
                                   (setf escaped nil))
                                  ((char= character #\\)
                                   (setf escaped t))
                                  ((and (null state)
                                        (find character '(#\Space #\Tab #\) #\( #\;)))
                                   (return index))
                                  ((and (null state) (char= character #\"))
                                   (setf state ':string))
                                  ((and (eq state ':string) (char= character #\"))
                                   (return (1+ index)))
                                  ((and (null state) (char= character #\|))
                                   (setf state ':pipe))
                                  ((and (eq state ':pipe) (char= character #\|))
                                   (setf state nil)))
                             finally (return length))))
              (when (< column end)
                (subseq text column end)))))))))

(-> source-mallet--clause-references (t) list)
(defun source-mallet--clause-references (clause)
  "List symbol/context pairs for exactly the upstream package-clause selection."
  (when (and (consp clause) (stringp (first clause)))
    (let* ((name    (first clause))
           (symbols (cond
                      ((member name '(":use" ":export" ":shadow" ":intern" ":nicknames"
                                      ":import-from" ":shadowing-import-from"
                                      ":mix" ":reexport" ":use-reexport" ":unintern" ":recycle")
                               :test #'string-equal)
                       (rest clause))
                      ((string-equal name ":local-nicknames")
                       (loop for pair in (rest clause)
                             when (and (consp pair) (= (length pair) 2))
                               append (list (first pair) (second pair))))
                      (t
                       nil)))
           (context (format nil "~A clause" name)))
      (mapcar (lambda (symbol) (cons symbol context)) symbols))))

(-> source-mallet--package-symbol-findings
    (&key (:symbol t) (:context string) (:text string) (:form mallet/parser:form)
          (:file pathname) (:rule source-mallet-package-rule))
    list)
(defun source-mallet--package-symbol-findings (&key symbol context text form file rule)
  "Report one designator using upstream classification and violation metadata."
  (let* ((positions (mallet/parser:form-position-map form))
         (position  (and positions (gethash symbol positions)))
         (source    (when position
                      (source-mallet--package-token text (first position) (rest position))))
         (kind      (mallet/rules/forms/package::classify-symbol-type symbol source)))
    (when (member kind '(:keyword :qualified :bare))
      (multiple-value-bind (line column)
          (if positions
              (mallet/parser:find-position symbol positions
                                           (mallet/parser:form-line form)
                                           (mallet/parser:form-column form))
              (values (mallet/parser:form-line form) (mallet/parser:form-column form)))
        (list (make-instance 'mallet/violation:violation
                             :rule       (mallet/rules/base:rule-name rule)
                             :file file :line line :column column
                             :end-line   (mallet/parser:form-end-line form)
                             :end-column (mallet/parser:form-end-column form)
                             :message    (format nil "Use uninterned symbol #:~A instead of ~A (~A) in ~A"
                                                 (string-upcase (mallet/rules/base:symbol-name-from-string symbol))
                                                 (or source symbol)
                                                 (mallet/rules/forms/package::symbol-type-description kind)
                                                 context)
                             :severity   (mallet/rules/base:rule-severity rule)))))))
