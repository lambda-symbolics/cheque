(in-package #:cheque)

;;;; -- Source Rules --

;;; A rule inspects one source file and reports findings at lines and
;;; columns. A rule that can repair what it finds returns the repaired text;
;;; a layout rule may change only whitespace outside string literals, which
;;; the runner verifies before it writes anything.

(defclass source-file ()
  ((path
    :initarg       :path
    :reader        source-file-path
    :type          string
    :documentation "The path relative to the repository root.")
   (snapshot
    :reader        source-file--snapshot
    :type          source-snapshot
    :documentation "The source text and its cached layout."))
  (:documentation "A source snapshot and its repository-relative path."))

(defclass source-finding ()
  ((rule
    :initarg       :rule
    :reader        source-finding-rule
    :type          string
    :documentation "The name of the rule that reported the finding.")
   (path
    :initarg       :path
    :reader        source-finding-path
    :type          string
    :documentation "The repository-relative path of the file.")
   (line
    :initarg       :line
    :reader        source-finding-line
    :type          (integer 1)
    :documentation "The line the finding is about.")
   (column
    :initarg       :column
    :initform      0
    :reader        source-finding-column
    :type          (integer 0)
    :documentation "The column the finding is about.")
   (message
    :initarg       :message
    :reader        source-finding-message
    :type          string
    :documentation "What is wrong, in one sentence."))
  (:documentation "One rule violation at one place in one file."))

(defclass source-rule ()
  ((name
    :initarg       :name
    :reader        source-rule-name
    :type          string
    :documentation "The rule's short name, shown with each finding.")
   (description
    :initarg       :description
    :reader        source-rule-description
    :type          string
    :documentation "What the rule requires."))
  (:documentation "A repository source rule."))


;;;; -- Rule Protocol --

(defgeneric source-rule-applies-p (rule file)
  (:documentation "Return true when RULE inspects FILE. By default rules inspect Lisp source."))

(defgeneric source-rule-prepare (rule file)
  (:documentation "Let RULE note what FILE contributes before it judges any file, for rules spanning files."))

(defgeneric source-rule-findings (rule file)
  (:documentation "Return RULE's findings in FILE, in order."))

(defgeneric source-rule-fix (rule file)
  (:documentation "Return FILE's text with RULE's findings repaired, or NIL when RULE cannot repair them."))

(defgeneric source-rule-layout-only-p (rule)
  (:documentation "Return true when RULE's repairs change only whitespace outside string literals."))

(defmethod source-rule-applies-p ((rule source-rule) (file source-file))
  "Inspect Lisp source and system definitions."
  (declare (ignore rule))
  (source-file-lisp-p file))

(defmethod source-rule-prepare ((rule source-rule) (file source-file))
  "Judge each file on its own."
  (declare (ignore rule file))
  nil)

(defmethod source-rule-fix ((rule source-rule) (file source-file))
  "Repair nothing."
  (declare (ignore rule file))
  nil)

(defmethod source-rule-layout-only-p ((rule source-rule))
  "Assume a repair changes layout only."
  (declare (ignore rule))
  t)


;;;; -- Source Files --

(defmethod initialize-instance :after ((file source-file) &key (text nil text-p))
  "Record a snapshot of TEXT if it is supplied."
  (when text-p
    (setf (slot-value file 'snapshot) (source-snapshot-create text))))

(defgeneric source-file-text (file)
  (:documentation "Return the complete text of FILE."))

(defmethod source-file-text ((file source-file))
  "Return the text from FILE's source snapshot."
  (source-snapshot-text (source-file--snapshot file)))

(-> source-file-create (string string) source-file)
(defun source-file-create (path text)
  "Return a source file containing TEXT at the repository-relative PATH."
  (check-type path string)
  (make-instance 'source-file :path path :text text))

(-> source-file-lisp-p (source-file) boolean)
(defun source-file-lisp-p (file)
  "Return true when FILE is Lisp source or a system definition."
  (let ((type (pathname-type (source-file-path file))))
    (and (member type '("lisp" "asd") :test #'equal) t)))

(-> source-file-lines (source-file) simple-vector)
(defun source-file-lines (file)
  "Return the vector of lines in FILE."
  (source-snapshot-lines (source-file--snapshot file)))

(-> source-file-release (source-file) null)
(defun source-file-release (file)
  "Drop the cached layout of FILE and keep the text."
  (source-snapshot-release (source-file--snapshot file)))

(-> source-file-line (source-file (integer 1)) string)
(defun source-file-line (file line)
  "Return line number LINE of FILE, counting from one."
  (source-snapshot-line (source-file--snapshot file) line))

(-> source-file-nodes (source-file) list)
(defun source-file-nodes (file)
  "Return the top-level source nodes of FILE."
  (source-snapshot-nodes (source-file--snapshot file)))

(-> source-file-comments (source-file) list)
(defun source-file-comments (file)
  "Return the comments of FILE in source order."
  (source-snapshot-comments (source-file--snapshot file)))

(-> source-file-line-offset (source-file (integer 1)) (integer 0))
(defun source-file-line-offset (file line)
  "Return the character offset where LINE of FILE starts."
  (source-snapshot-line-offset (source-file--snapshot file) line))

(-> source-file-protected-lines (source-file) hash-table)
(defun source-file-protected-lines (file)
  "Return the lines of FILE that start inside a Lisp token or block comment."
  (if (source-file-lisp-p file)
      (source-snapshot-protected-lines (source-file--snapshot file))
      (make-hash-table)))

(-> source-finding-create
    (source-rule source-file &key (:line (integer 1)) (:message string) (:column (integer 0)))
    source-finding)
(defun source-finding-create (rule file &key line message (column 0))
  "Return RULE's finding about LINE of FILE described by MESSAGE."
  (make-instance 'source-finding :rule    (source-rule-name rule)
                                 :path    (source-file-path file)
                                 :line    line
                                 :column  column
                                 :message message))
