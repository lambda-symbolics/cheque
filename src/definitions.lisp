(in-package #:cheque)

;;;; -- Definition Rules --

;;; These rules hold what the lambda-symbolics style asks of definitions:
;;; documentation, -> declarations for functions and none for generic
;;; functions, keyword arguments past the positional limit, first and rest instead of car
;;; and cdr, % in format controls, variable clauses before repeat in LOOP, no constants,
;;; no TODOs, one package, and no unused imports.

(defparameter *source-list-accessor-replacements*
  '(("car" . "first") ("cdr" . "rest") ("cadr" . "second") ("caddr" . "third")
    ("cadddr" . "fourth"))
  "List accessors and the readable names that replace them.")

(defparameter *source-list-accessors*
  '("car" "cdr" "caar" "cadr" "cdar" "cddr" "caaar" "caadr" "cadar" "caddr" "cdaar"
    "cdadr" "cddar" "cdddr" "cadddr" "cddddr")
  "The cons accessors application code replaces with first, rest, and their relatives.")

(defparameter *source-loop-variable-keywords* '("for" "as" "with")
  "LOOP keywords that start a variable clause.")

(defparameter *source-loop-main-keywords*
  '("do" "doing" "return" "collect" "collecting" "append" "appending" "nconc" "nconcing"
    "count" "counting" "sum" "summing" "maximize" "maximizing" "minimize" "minimizing"
    "when" "if" "unless" "while" "until" "repeat" "always" "never" "thereis")
  "LOOP keywords that start a main clause.")

(defparameter *source-loop-operand-keywords*
  '("named" "and" "into" "=" "in" "on" "across" "from" "upfrom" "downfrom" "to" "upto"
    "downto" "below" "above" "by" "then" "being" "of" "using" "of-type")
  "LOOP words that take the next element as their operand, a form or a variable.")

(defparameter *source-format-operators* '("format" "error" "warn" "cerror" "formatter")
  "Operators whose literal control string follows the destination or comes first.")

(defvar *source-check-system-paths* nil
  "The repository-relative paths of the systems' source files, or NIL to judge by directory.

The runner binds it so rules about project source skip standalone scripts.")

(defclass source-documentation-rule (source-rule)
  ()
  (:default-initargs
   :name "documentation"
   :description "Give functions, macros, methods, generic functions, classes, slots, and conditions documentation.")
  (:documentation "Definitions must carry documentation."))

(defclass source-generic-declaration-rule (source-rule)
  ()
  (:default-initargs
   :name "generic-declaration"
   :description "Generic functions take no -> declaration; SBCL discards it with a warning.")
  (:documentation "No -> declaration names a generic function."))

(defclass source-function-declaration-rule (source-rule)
  ()
  (:default-initargs
   :name "function-declaration"
   :description "Declare each function's type with ->.")
  (:documentation "Every top-level function has a -> declaration in its file."))

(defclass source-declaration-uniqueness-rule (source-rule)
  ((declarations
    :initform      (make-hash-table :test #'equal)
    :reader        source-declaration-uniqueness-rule-declarations
    :type          hash-table
    :documentation "Each declared function name's (PATH LINE) places across the repository."))
  (:default-initargs
   :name "declaration-uniqueness"
   :description "Declare each function's type once, where it is defined; a second declaration makes SBCL warn about the mismatch.")
  (:documentation "No function has two -> declarations."))

(defclass source-positional-parameters-rule (source-rule)
  ((specialized
    :initform      (make-hash-table :test #'equal)
    :reader        source-positional-parameters-rule-specialized
    :type          hash-table
    :documentation "Each generic function name's number of leading positions some method specializes."))
  (:default-initargs
   :name "positional-parameters"
   :description "Functions and methods with four or more parameters use keyword arguments.")
  (:documentation "At most three required and optional parameters.

A method's parameters follow its generic function, so the rule judges the
generic function, not each method. A parameter some method specializes must
stay positional, so a generic function may take as many positional
parameters as its methods dispatch on."))

(defclass source-list-accessor-rule (source-rule)
  ()
  (:default-initargs
   :name "list-accessor"
   :description "Prefer first and rest over car and cdr in application code.")
  (:documentation "Cons accessors are written first, rest, second, and so on."))

(defclass source-format-percent-rule (source-rule)
  ()
  (:default-initargs
   :name "format-percent"
   :description "A literal percent sign in a format control string is %, not %%.")
  (:documentation "Format control strings do not double percent signs."))

(defclass source-loop-repeat-order-rule (source-rule)
  ()
  (:default-initargs
   :name "loop-repeat-order"
   :description "Put LOOP's for, as, and with clauses before its repeat clause.")
  (:documentation "No LOOP variable clause follows a repeat clause.

The standard puts every variable clause before every main clause. The rule
holds only repeat to that order. A while or until test before a for clause
guards the for clause's step, and SBCL runs the clauses in the order written."))

(defclass source-constant-rule (source-rule)
  ()
  (:default-initargs
   :name "constant"
   :description "Do not use defconstant or define-constant.")
  (:documentation "No constant definitions."))

(defclass source-todo-rule (source-rule)
  ()
  (:default-initargs
   :name "todo"
   :description "Do not leave TODOs or FIXMEs.")
  (:documentation "Comments do not leave work for later."))

(defclass source-package-rule (source-rule)
  ()
  (:default-initargs
   :name "package"
   :description "One project package, defined once, and every project file starts in it.")
  (:documentation "The single-package policy."))

(defclass source-unused-import-rule (source-rule)
  ((references
    :initform      (make-hash-table :test #'equal)
    :reader        source-unused-import-rule-references
    :type          hash-table
    :documentation "The set of symbol references in the checked files, each a list of a package name or NIL and a symbol name."))
  (:default-initargs
   :name "unused-import"
   :description "Remove imported symbols that are not used in any checked file.")
  (:documentation "Every symbol in an :import-from clause occurs in a checked file outside the clause.

A symbol that the same package definition exports counts as used."))


;;;; -- Documentation --

(defmethod source-rule-findings ((rule source-documentation-rule) (file source-file))
  "Report undocumented functions, macros, methods, generic functions, classes, slots, and conditions."
  (let ((findings nil))
    (flet ((report (node message)
             (push (source-finding-create rule file
                                          :line    (source-node-line node)
                                          :message message
                                          :column  (source-node-column node))
                   findings)))
      (dolist (node (source-definition-forms file))
        (let ((operator (source-node-operator node))
              (name     (source-definition-name node)))
          (cond
            ((member operator '("defun" "defmacro" "defmethod") :test #'equal)
             (unless (source-definition--documented-body-p node)
               (report node (format nil "~A ~A has no documentation string." operator name))))
            ((equal operator "defgeneric")
             (unless (source-definition--option node ":documentation")
               (report node (format nil "Generic function ~A has no :documentation." name))))
            ((member operator '("defclass" "define-condition") :test #'equal)
             (unless (source-definition--option node ":documentation")
               (report node (format nil "~A has no :documentation." name)))
             (let ((slots (fourth (source-node-children node))))
               (when (source-node-list-p slots)
                 (dolist (slot (source-node-children slots))
                   (unless (and (source-node-list-p slot)
                                (source-definition--plist-value slot ":documentation"))
                     (report slot (format nil "Slot ~A of ~A has no :documentation."
                                          (source-definition-name-of slot) name))))))))))
      (nreverse findings))))


;;;; -- Function Declarations --

(defmethod source-rule-applies-p ((rule source-generic-declaration-rule) (file source-file))
  "Inspect project files that use -> declarations."
  (declare (ignore rule))
  (source-file-typed-p file))

(defmethod source-rule-findings ((rule source-generic-declaration-rule) (file source-file))
  "Report -> declarations naming a generic function defined in the same file."
  (loop for (node removed) in (source-declaration--generic file)
        append (loop for name in removed
                     collect (source-finding-create
                              rule file
                              :line    (source-node-line node)
                              :message (format nil "Generic function ~A takes no -> declaration."
                                               (source-definition-name-of name))))))

(defmethod source-rule-fix ((rule source-generic-declaration-rule) (file source-file))
  "Remove only generic targets, deleting a standalone declaration if none survive."
  (declare (ignore rule))
  (source-edits-apply
   (source-file-text file)
   (loop for (node removed kept) in (source-declaration--generic file)
         for edit = (source-declaration--generic-edit file node :removed removed :kept kept)
         when edit
           collect edit)))

(defmethod source-rule-layout-only-p ((rule source-generic-declaration-rule))
  "Removing a declaration changes the forms."
  (declare (ignore rule))
  nil)

(defmethod source-rule-applies-p ((rule source-function-declaration-rule) (file source-file))
  "Inspect project files that use -> declarations."
  (declare (ignore rule))
  (source-file-typed-p file))

(defmethod source-rule-findings ((rule source-function-declaration-rule) (file source-file))
  "Report top-level functions without a -> declaration in their file."
  (let ((declared (source-declaration--names file)))
    (loop for node in (source-definition-forms file)
          for name = (source-definition-name node)
          when (and (equal (source-node-operator node) "defun")
                    name
                    (not (gethash name declared)))
            collect (source-finding-create rule file
                                           :line    (source-node-line node)
                                           :message (format nil "Function ~A has no -> declaration." name)
                                           :column  (source-node-column node)))))

(defmethod source-rule-applies-p ((rule source-declaration-uniqueness-rule) (file source-file))
  "Inspect project files that use -> declarations."
  (declare (ignore rule))
  (source-file-typed-p file))

(defmethod source-rule-prepare ((rule source-declaration-uniqueness-rule) (file source-file))
  "Record where each -> declaration of FILE names a function, keyed by FILE's package and the name."
  (loop with package = (source-declaration--package file)
        for (name node) in (source-declaration--named file)
        do (push (list (source-file-path file) (source-node-line node))
                 (gethash (list package name)
                          (source-declaration-uniqueness-rule-declarations rule)))))

(defmethod source-rule-findings ((rule source-declaration-uniqueness-rule) (file source-file))
  "Report this file's -> declarations of a function declared elsewhere in the same package too."
  (let ((declarations (source-declaration-uniqueness-rule-declarations rule)))
    (loop with package = (source-declaration--package file)
          for (name node) in (source-declaration--named file)
          for places = (gethash (list package name) declarations)
          when (rest places)
            collect (source-finding-create
                     rule file
                     :line    (source-node-line node)
                     :message (format nil "~A is declared ~D times: ~{~{~A:~D~}~^, ~}."
                               name (length places) (reverse places))
                     :column  (source-node-column node)))))

(defmethod source-rule-prepare ((rule source-positional-parameters-rule) (file source-file))
  "Record how many leading parameter positions FILE's methods specialize, per generic function."
  (let ((specialized (source-positional-parameters-rule-specialized rule)))
    (dolist (node (source-definition-forms file))
      (dolist (method (source-definition--method-lambda-lists node))
        (destructuring-bind (name lambda-list) method
          (setf (gethash name specialized)
                (max (gethash name specialized 0)
                     (source-definition--specialized-count lambda-list))))))))

(defmethod source-rule-findings ((rule source-positional-parameters-rule) (file source-file))
  "Report functions and generic functions taking more than the limit of positional parameters."
  (loop for node in (source-definition-forms file)
        for operator = (source-node-operator node)
        for parameters = (and (member operator '("defun" "defgeneric") :test #'equal)
                              (source-definition--lambda-list node))
        ;; A SETF function takes the new value before its reader's parameters.
        for count = (and parameters
                         (- (source-definition--positional-count parameters)
                            (if (source-definition--setf-name-p node) 1 0)))
        for allowed = (max (project-positional-limit (project-current))
                           (gethash (source-definition-name node)
                                    (source-positional-parameters-rule-specialized rule)
                                    0))
        when (and count (> count allowed))
          collect (source-finding-create
                   rule file
                   :line    (source-node-line node)
                   :message (format nil "~A takes ~D positional parameters; pass the rest as keywords."
                             (source-definition-name node) count)
                   :column  (source-node-column node))))


;;;; -- Expressions --

(defmethod source-rule-findings ((rule source-list-accessor-rule) (file source-file))
  "Report calls and function references of cons accessors."
  (mapcar (lambda (node)
            (source-finding-create
             rule file
             :line    (source-node-line node)
             :message (let ((replacement (source-expression--accessor-replacement node)))
                       (if replacement
                           (format nil "Write ~A instead of ~A." replacement (source-node-text node))
                           (format nil "Write ~A with first, rest, and nth." (source-node-text node))))
             :column  (source-node-column node)))
          (source-expression--accessors file)))

(defmethod source-rule-fix ((rule source-list-accessor-rule) (file source-file))
  "Rename car, cdr, cadr, caddr, and cadddr to first, rest, second, third, and fourth."
  (declare (ignore rule))
  (source-edits-apply
   (source-file-text file)
   (loop for node in (source-expression--accessors file)
         for replacement = (source-expression--accessor-replacement node)
         when replacement
           collect (list (source-node-start node) (source-node-end node) replacement))))

(defmethod source-rule-layout-only-p ((rule source-list-accessor-rule))
  "Renaming an accessor changes the forms."
  (declare (ignore rule))
  nil)

(defmethod source-rule-findings ((rule source-format-percent-rule) (file source-file))
  "Report literal format control strings holding %%."
  (mapcar (lambda (node)
            (source-finding-create rule file
                                   :line    (source-node-line node)
                                   :message "A literal percent sign is written %, not %%."
                                   :column  (source-node-column node)))
          (source-expression--doubled-percent file)))

(defmethod source-rule-fix ((rule source-format-percent-rule) (file source-file))
  "Write each doubled percent sign once."
  (declare (ignore rule))
  (source-edits-apply
   (source-file-text file)
   (loop for node in (source-expression--doubled-percent file)
         collect (list (source-node-start node) (source-node-end node)
                       (source-expression--single-percent (source-node-text node))))))

(defmethod source-rule-layout-only-p ((rule source-format-percent-rule))
  "Changing a control string changes the forms."
  (declare (ignore rule))
  nil)

(defmethod source-rule-findings ((rule source-loop-repeat-order-rule) (file source-file))
  "Report LOOP variable clauses that follow a repeat clause."
  (let ((findings nil))
    (dolist (top (source-file-nodes file))
      (source-node-walk
       top
       (lambda (node)
         (when (equal (source-node-operator node) "loop")
           (dolist (keyword (source-expression--late-loop-variables node))
             (push (source-finding-create
                    rule file
                    :line    (source-node-line keyword)
                    :message (format nil "Move this ~A clause before the repeat clause; LOOP takes variable clauses first."
                                     (source-expression--loop-word keyword))
                    :column  (source-node-column keyword))
                   findings))))))
    (nreverse findings)))

(defmethod source-rule-findings ((rule source-constant-rule) (file source-file))
  "Report defconstant and define-constant forms."
  (let ((findings nil))
    (dolist (top (source-file-nodes file))
      (source-node-walk top
                        (lambda (node)
                          (when (member (source-node-operator node)
                                        '("defconstant" "define-constant") :test #'equal)
                            (push (source-finding-create
                                   rule file
                                   :line    (source-node-line node)
                                   :message "Use defparameter for policy instead of a constant."
                                   :column  (source-node-column node))
                                  findings)))))
    (nreverse findings)))

(defmethod source-rule-findings ((rule source-todo-rule) (file source-file))
  "Report comments that leave a TODO or FIXME."
  (loop for comment in (source-file-comments file)
        when (source-expression--marker-p (source-comment-text comment))
          collect (source-finding-create rule file
                                         :line    (source-comment-line comment)
                                         :message "Finish the work instead of leaving a TODO or FIXME."
                                         :column  (source-comment-column comment))))

(defmethod source-rule-applies-p ((rule source-package-rule) (file source-file))
  "Inspect project files when the project names its one package."
  (declare (ignore rule))
  (and (project-package (project-current))
       (source-file-lisp-p file)
       (some (lambda (directory) (uiop:string-prefix-p directory (source-file-path file)))
             (project-package-directories (project-current)))
       (source-file-system-p file)
       t))

(defmethod source-rule-findings ((rule source-package-rule) (file source-file))
  "Report another package definition or a file that does not start in the project package."
  (let* ((project    (project-current))
         (definition (project-package-definition project))
         (name       (string-downcase (project-package project)))
         (findings   nil)
         (first-form (first (source-file-nodes file))))
    (dolist (top (source-file-nodes file))
      (source-node-walk top
                        (lambda (node)
                          ;; MAKE-PACKAGE inside a function, such as a test's
                          ;; scratch package, makes a run-time value.
                          (when (and (or (member (source-node-operator node)
                                                 '("defpackage" "define-package")
                                                 :test #'equal)
                                         (and (eq node top)
                                              (equal (source-node-operator node) "make-package")))
                                     (not (equal (source-file-path file) definition)))
                            (push (source-finding-create
                                   rule file
                                   :line    (source-node-line node)
                                   :message "Use the one project package instead of defining another."
                                   :column  (source-node-column node))
                                  findings)))))
    (unless (or (equal (source-file-path file) definition)
                (and first-form
                     (equal (source-node-operator first-form) "in-package")
                     (member (string-downcase
                              (source-node-text (second (source-node-children first-form))))
                             (list (concatenate 'string "#:" name) (concatenate 'string ":" name))
                             :test #'equal)))
      (push (source-finding-create rule file
                                   :line    1
                                   :message (format nil "Start the file with (in-package #:~A)." name))
            findings))
    (nreverse findings)))


;;;; -- Imports --

(defmethod source-rule-prepare ((rule source-unused-import-rule) (file source-file))
  "Add the symbol references in FILE to the references of RULE."
  (let ((references (source-unused-import-rule-references rule)))
    (source-import--map-references (lambda (package name)
                                     (setf (gethash (list package name) references) t))
                                   file)))

(defmethod source-rule-findings ((rule source-unused-import-rule) (file source-file))
  "Report the symbols that package definitions in FILE import and that the references of RULE do not contain."
  (let ((references (source-unused-import-rule-references rule)))
    (loop for (package source designator) in (source-import--imports file)
          for name = (source-import--designator-name designator)
          unless (or (gethash (list nil name) references)
                     (gethash (list package name) references))
            collect (source-finding-create
                     rule file
                     :line    (source-node-line designator)
                     :message (format nil "Remove the unused import of ~A from ~A." name source)
                     :column  (source-node-column designator)))))


;;;; -- Public Functions --

(-> source-file-typed-p (source-file) boolean)
(defun source-file-typed-p (file)
  "Return true when FILE is project Lisp source whose functions declare types with ->."
  (and (source-file-lisp-p file)
       (some (lambda (directory) (uiop:string-prefix-p directory (source-file-path file)))
             (project-typed-directories (project-current)))
       (source-file-system-p file)
       t))

(-> source-file-system-p (source-file) boolean)
(defun source-file-system-p (file)
  "Return true when FILE is a source file of the systems, or when no system paths are known."
  (or (null *source-check-system-paths*)
      (and (gethash (source-file-path file) *source-check-system-paths*) t)))

(-> source-definition-forms (source-file) list)
(defun source-definition-forms (file)
  "Return FILE's top-level definition forms, including those inside progn and eval-when."
  (let ((forms nil))
    (labels ((visit (node)
               (let ((operator (source-node-operator node)))
                 (cond
                   ((member operator '("progn" "eval-when") :test #'equal)
                    (dolist (child (if (equal operator "eval-when")
                                       (nthcdr 2 (source-node-children node))
                                       (rest (source-node-children node))))
                      (visit child)))
                   ((and operator (null (source-node-prefixes node)))
                    (push node forms))))))
      (dolist (node (source-file-nodes file))
        (visit node)))
    (nreverse forms)))

(-> source-definition-name (source-node) (option string))
(defun source-definition-name (node)
  "Return the lowercase name a definition NODE defines, or NIL."
  (source-definition-name-of (second (source-node-children node))))

(-> source-definition-name-of (t) (option string))
(defun source-definition-name-of (node)
  "Return the lowercase name of NODE, the name of a (setf name) list, or of a slot list's first element."
  (cond
    ((source-node-atom-p node)
     (string-downcase (source-node-text node)))
    ((source-node-list-p node)
     (let ((first-child (first (source-node-children node))))
       (if (equal (source-node-name first-child) "setf")
           (format nil "(setf ~A)" (string-downcase (source-node-text
                                                     (second (source-node-children node)))))
           (and (source-node-atom-p first-child)
                (string-downcase (source-node-text first-child))))))
    (t
     nil)))


;;;; -- Private Functions --

(-> source-definition--body (source-node) list)
(defun source-definition--body (node)
  "Return the body forms of a defun, defmacro, or defmethod NODE after its lambda list."
  (let ((remaining (nthcdr 2 (source-node-children node))))
    (loop while (and remaining (not (source-node-list-p (first remaining))))
          do (setf remaining (rest remaining)))
    (rest remaining)))

(-> source-definition--lambda-list (source-node) (option source-node))
(defun source-definition--lambda-list (node)
  "Return the lambda list of a defun, defmethod, or defgeneric NODE, after any method qualifiers."
  (find-if #'source-node-list-p (nthcdr 2 (source-node-children node))))

(-> source-declaration--package (source-file) string)
(defun source-declaration--package (file)
  "Return the lowercase package name FILE's first IN-PACKAGE form names, or an empty string."
  (let ((form (find "in-package" (source-file-nodes file)
                    :key #'source-node-operator :test #'equal)))
    (if form
        (string-left-trim "#:" (string-downcase
                                (source-node-text (second (source-node-children form)))))
        "")))

(-> source-definition--setf-name-p (source-node) boolean)
(defun source-definition--setf-name-p (node)
  "Return T when the definition NODE names a SETF function, as in (defun (setf f) ...)."
  (let ((name (second (source-node-children node))))
    (and name
         (source-node-list-p name)
         (equal (source-node-operator name) "setf")
         t)))

(-> source-definition--positional-count (source-node) (integer 0))
(defun source-definition--positional-count (lambda-list)
  "Return how many required and optional parameters LAMBDA-LIST names."
  (let ((count      0)
        (counting-p t))
    (dolist (parameter (source-node-children lambda-list) count)
      (let ((name (source-node-name parameter)))
        (cond
          ((equal name "&optional")
           (setf counting-p t))
          ((and name (char= (char name 0) #\&))
           (setf counting-p nil))
          (counting-p
           (incf count)))))))

(-> source-definition--specialized-count (source-node) (integer 0))
(defun source-definition--specialized-count (lambda-list)
  "Return how many leading positions of method LAMBDA-LIST reach its last specialized parameter."
  (let ((last 0))
    (loop for parameter in (source-node-children lambda-list)
          for position from 1
          until (let ((name (source-node-name parameter)))
                  (and name (char= (char name 0) #\&)))
          when (source-node-list-p parameter)
            do (setf last position))
    last))

(-> source-definition--method-lambda-lists (source-node) list)
(defun source-definition--method-lambda-lists (node)
  "Return (NAME LAMBDA-LIST) for each method a defmethod or defgeneric NODE defines."
  (let ((operator (source-node-operator node)))
    (cond
      ((equal operator "defmethod")
       (let ((lambda-list (source-definition--lambda-list node)))
         (and lambda-list
              (list (list (source-definition-name node) lambda-list)))))
      ((equal operator "defgeneric")
       (loop for option in (nthcdr 3 (source-node-children node))
             for lambda-list = (and (equal (source-node-operator option) ":method")
                                    (find-if #'source-node-list-p
                                             (rest (source-node-children option))))
             when lambda-list
               collect (list (source-definition-name node) lambda-list))))))

(-> source-definition--documented-body-p (source-node) boolean)
(defun source-definition--documented-body-p (node)
  "Return true when NODE's body starts, after declarations, with a documentation string and more."
  (let ((body (source-definition--body node)))
    (loop while (and body (equal (source-node-operator (first body)) "declare"))
          do (setf body (rest body)))
    (and (source-node-string-p (first body))
         (rest body)
         t)))

(-> source-definition--option (source-node string) (option source-node))
(defun source-definition--option (node keyword)
  "Return the (KEYWORD ...) option list of a defclass, define-condition, or defgeneric NODE."
  (find-if (lambda (child)
             (and (source-node-list-p child)
                  (source-node-keyword-p (first (source-node-children child)))
                  (equal (string-downcase (source-node-text (first (source-node-children child))))
                         keyword)))
           (nthcdr 2 (source-node-children node))))

(-> source-definition--plist-value (source-node string) (option source-node))
(defun source-definition--plist-value (node keyword)
  "Return the value after KEYWORD among list NODE's elements, or NIL."
  (loop for (key value) on (rest (source-node-children node))
        when (and (source-node-keyword-p key)
                  (equal (string-downcase (source-node-text key)) keyword))
          return value))

(-> source-declaration--names (source-file) hash-table)
(defun source-declaration--names (file)
  "Return the set of lowercase function names FILE's -> declarations name."
  (let ((names (make-hash-table :test #'equal)))
    (loop for (name) in (source-declaration--named file)
          do (setf (gethash name names) t))
    names))

(-> source-declaration--targets (source-node) list)
(defun source-declaration--targets (node)
  "Return the function names in a -> declaration, treating (setf name) as one name."
  (let ((target (second (source-node-children node))))
    (cond
      ((null target)
       nil)
      ((and (source-node-list-p target) (not (equal (source-node-operator target) "setf")))
       (source-node-children target))
      (t
       (list target)))))

(-> source-declaration--named (source-file) list)
(defun source-declaration--named (file)
  "Return (NAME NODE) for each function each of FILE's -> declarations names."
  (loop for node in (source-definition-forms file)
        when (equal (source-node-operator node) "->")
          append (loop for target in (source-declaration--targets node)
                       collect (list (source-definition-name-of target) node))))

(-> source-declaration--generic (source-file) list)
(defun source-declaration--generic (file)
  "Return (DECLARATION GENERIC-TARGETS OTHER-TARGETS) for each offending top-level declaration."
  (let ((generics (make-hash-table :test #'equal)))
    (dolist (node (source-definition-forms file))
      (when (equal (source-node-operator node) "defgeneric")
        (setf (gethash (source-definition-name node) generics) t)))
    (flet ((generic-p (target)
             (gethash (source-definition-name-of target) generics)))
      (loop for node in (source-file-nodes file)
            when (equal (source-node-operator node) "->")
              append (let* ((targets (source-declaration--targets node))
                            (removed (remove-if-not #'generic-p targets)))
                       (when removed
                         (list (list node removed (remove-if #'generic-p targets)))))))))

(-> source-declaration--generic-edit (source-file source-node &key (:removed list) (:kept list)) list)
(defun source-declaration--generic-edit (file node &key removed kept)
  "Return the safe target or line edit for NODE, declining ambiguous syntax and comments."
  (let* ((target   (second (source-node-children node)))
         (region   (if kept target node))
         (snapshot (source-file--snapshot file))
         (start    (source-file-line-offset file (source-node-prefix-line node)))
         (end      (+ (source-file-line-offset file (source-node-end-line node))
                      (length (source-file-line file (source-node-end-line node))))))
    (unless (or (source-node-prefixes target)
                (some #'source-node-prefixes removed)
                (some #'source-node-prefixes kept)
                (some (lambda (comment)
                        (<= (source-node-line region) (source-comment-line comment) (source-node-end-line region)))
                      (source-file-comments file)))
      (cond
        (kept
         (list (source-node-start target) (source-node-end target)
               (if (rest kept)
                   (format nil "(~{~A~^ ~})" (mapcar #'source-node-text kept))
                   (source-node-text (first kept)))))
        ((and (source-text-blank-between-p snapshot start (source-node-prefix-start node))
              (source-text-blank-between-p snapshot (source-node-end node) end))
         (list start (min (length (source-file-text file)) (1+ end)) ""))))))

(-> source-expression--function-p (string) boolean)
(defun source-expression--function-p (name)
  "Recognize standard functions whose arguments are evaluated, without interning source names."
  (let ((symbol (find-symbol (string-upcase name) :cl)))
    (and symbol (fboundp symbol) (not (macro-function symbol)) (not (special-operator-p symbol)))))

(-> source-expression--accessors (source-file) list)
(defun source-expression--accessors (file)
  "Find calls and function references only in known expression positions."
  (let ((found nil))
    (labels ((record-reference (node)
               (when (and (source-node-atom-p node)
                          (member (string-downcase (source-node-text node)) *source-list-accessors* :test #'equal))
                 (push node found)))

             (visit (node)
               (when node
                 (let ((prefixes (source-node-prefixes node)))
                   (cond
                     ((equal prefixes '("#'"))
                      (record-reference node))
                     ((and (null prefixes) (source-node-list-p node)
                           (char= (char (source-node-text node) 0) #\())
                      (visit-list node))))))

             (visit-list (node)
               (let* ((children (source-node-children node))
                      (head     (first children))
                      (args     (rest children))
                      (name     (and (source-node-name head) (string-downcase (source-node-text head)))))
                 ;; Unknown macros may take arbitrary data rather than forms.
                 (cond
                   ((null name)
                    nil)
                   ((equal name "function")
                    (record-reference (first args)))
                   ((member name '("let" "let*") :test #'equal)
                    (when (source-node-list-p (first args))
                      (dolist (binding (source-node-children (first args)))
                        (when (source-node-list-p binding)
                          (visit (second (source-node-children binding)))))
                      (mapc #'visit (rest args))))
                   ((member name '("case" "ecase" "ccase" "typecase" "etypecase" "ctypecase") :test #'equal)
                    (visit (first args))
                    (dolist (clause (rest args))
                      (when (source-node-list-p clause)
                        (mapc #'visit (rest (source-node-children clause))))))
                   ((equal name "cond")
                    (dolist (clause args)
                      (when (source-node-list-p clause)
                        (mapc #'visit (source-node-children clause)))))
                   ((member name '("defun" "defmacro" "defmethod") :test #'equal)
                    (mapc #'visit (source-definition--body node)))
                   ((member name '("lambda" "block" "eval-when" "multiple-value-bind") :test #'equal)
                    (mapc #'visit (rest args)))
                   ((member name '("defvar" "defparameter" "the") :test #'equal)
                    (visit (second args)))
                   ((or (member name '("if" "progn" "prog1" "when" "unless" "and" "or" "setq" "setf"
                                       "unwind-protect" "multiple-value-prog1") :test #'equal)
                        (source-expression--function-p name))
                    (record-reference head)
                    (mapc #'visit args))))))
      (mapc #'visit (source-file-nodes file)))
    (nreverse found)))

(-> source-expression--accessor-replacement (source-node) (option string))
(defun source-expression--accessor-replacement (node)
  "Return the readable name replacing accessor atom NODE, or NIL when there is none."
  (let ((entry (assoc (string-downcase (source-node-text node))
                      *source-list-accessor-replacements* :test #'equal)))
    (and entry
         (if (every (lambda (character) (or (not (alpha-char-p character)) (upper-case-p character)))
                    (source-node-text node))
             (string-upcase (rest entry))
             (rest entry)))))

(-> source-expression--late-loop-variables (source-node) list)
(defun source-expression--late-loop-variables (node)
  "Return the atoms starting variable clauses that follow a repeat clause in LOOP NODE.

An element following a keyword that takes an operand is that operand, so a
variable or form named like a keyword counts as neither."
  (let ((operand-p nil)
        (repeat-p  nil)
        (late      nil))
    (dolist (child (rest (source-node-children node)))
      (let ((word (source-expression--loop-word child)))
        (cond
          (operand-p
           (setf operand-p nil))
          ((null word)
           nil)
          ((member word *source-loop-variable-keywords* :test #'equal)
           (when repeat-p
             (push child late))
           (setf operand-p t))
          ((member word *source-loop-main-keywords* :test #'equal)
           (setf repeat-p  (or repeat-p (equal word "repeat"))
                 operand-p t))
          ((member word *source-loop-operand-keywords* :test #'equal)
           (setf operand-p t)))))
    (nreverse late)))

(-> source-expression--loop-word (source-node) (option string))
(defun source-expression--loop-word (node)
  "Return atom NODE's lowercase name without a package or keyword colon, or NIL for other nodes."
  (let ((name (source-node-name node)))
    (and name
         (string-left-trim ":" name))))

(-> source-expression--doubled-percent (source-file) list)
(defun source-expression--doubled-percent (file)
  "Return FILE's literal format control strings holding %%."
  (let ((found nil))
    (dolist (top (source-file-nodes file))
      (source-node-walk
       top
       (lambda (node)
         (let* ((operator (source-node-operator node))
                (control  (cond
                            ((equal operator "format")
                             (third (source-node-children node)))
                            ((member operator *source-format-operators* :test #'equal)
                             (second (source-node-children node))))))
           (when (and (source-node-string-p control)
                      (null (source-node-prefixes control))
                      (source-expression--doubled-percent-positions (source-node-text control)))
             (push control found))))))
    (nreverse found)))

(-> source-expression--single-percent (string) string)
(defun source-expression--single-percent (text)
  "Return string literal TEXT with each literal %% written as %."
  (let ((positions (source-expression--doubled-percent-positions text)))
    (with-output-to-string (stream)
      (loop for character across text
            for index from 0
            unless (member (1- index) positions)
              do (write-char character stream)))))

(-> source-expression--doubled-percent-positions (string) list)
(defun source-expression--doubled-percent-positions (text)
  "Return the positions where a literal %% starts in format control TEXT.

The percent sign ending a ~% directive is not literal, so ~%% is a newline
followed by one percent sign."
  (let ((positions nil)
        (index     0))
    (loop while (< index (length text))
          do (cond
               ((char= (char text index) #\~)
                (setf index (source-expression--directive-end text (1+ index))))
               ((and (char= (char text index) #\%)
                     (< (1+ index) (length text))
                     (char= (char text (1+ index)) #\%))
                (push index positions)
                (incf index 2))
               (t
                (incf index))))
    (nreverse positions)))

(-> source-expression--directive-end (string (integer 0)) (integer 0))
(defun source-expression--directive-end (text start)
  "Return the position after the format directive whose parameters begin at START in TEXT."
  (let ((index start))
    (loop while (< index (length text))
          do (let ((character (char text index)))
               (cond
                 ((char= character #\')
                  (incf index 2))
                 ((find character "0123456789+-,vV#:@")
                  (incf index))
                 (t
                  (return)))))
    (min (length text) (1+ index))))

(-> source-expression--marker-p (string) boolean)
(defun source-expression--marker-p (text)
  "Return true when comment TEXT holds TODO or FIXME as a word."
  (and (some (lambda (marker)
               (let ((position (search marker text)))
                 (and position
                      (or (zerop position)
                          (not (alphanumericp (char text (1- position)))))
                      (let ((end (+ position (length marker))))
                        (or (= end (length text))
                            (not (alphanumericp (char text end))))))))
             '("TODO" "FIXME"))
       t))

(-> source-import--definitions (source-file) list)
(defun source-import--definitions (file)
  "Return the defpackage and define-package forms among the top-level definitions of FILE."
  (remove-if-not (lambda (node)
                   (member (source-node-operator node) '("defpackage" "define-package") :test #'equal))
                 (source-definition-forms file)))

(-> source-import--clause-keyword (t) (option string))
(defun source-import--clause-keyword (node)
  "Return the lowercase keyword that starts list NODE, or NIL if NODE does not start with a keyword."
  (let ((head (and (source-node-list-p node) (first (source-node-children node)))))
    (and (source-node-keyword-p head)
         (string-downcase (source-node-text head)))))

(-> source-import--clauses (source-node string) list)
(defun source-import--clauses (definition keyword)
  "Return the clauses of the package DEFINITION that start with KEYWORD, such as \":export\"."
  (remove-if-not (lambda (clause)
                   (equal (source-import--clause-keyword clause) keyword))
                 (nthcdr 2 (source-node-children definition))))

(-> source-import--designator-name (t) (option string))
(defun source-import--designator-name (node)
  "Return the lowercase name that the string or symbol NODE designates, or NIL for other nodes.

The name of a keyword or an uninterned symbol does not contain the colon or the
#: of its spelling."
  (cond
    ((source-node-string-p node)
     (string-downcase (string-trim "\"" (source-node-text node))))
    ((source-node-atom-p node)
     (string-left-trim "#:" (string-downcase (source-node-text node))))
    (t
     nil)))

(-> source-import--imports (source-file) list)
(defun source-import--imports (file)
  "Return (PACKAGE SOURCE DESIGNATOR) for each symbol that a package definition in FILE imports.

PACKAGE is the name of the defined package. SOURCE is the name of the package
in the :import-from clause. DESIGNATOR is the node of the imported symbol."
  (loop for definition in (source-import--definitions file)
        for package = (source-import--designator-name (second (source-node-children definition)))
        append (loop for clause in (source-import--clauses definition ":import-from")
                     for source = (source-import--designator-name (second (source-node-children clause)))
                     append (loop for designator in (nthcdr 2 (source-node-children clause))
                                  when (source-import--designator-name designator)
                                    collect (list package source designator)))))

(-> source-import--reference (source-node) list)
(defun source-import--reference (node)
  "Return a list of the package name or NIL and the symbol name that the atom NODE spells.

Return NIL for keywords, uninterned symbols, characters and other atoms that
start with # or a colon."
  (let* ((text  (string-downcase (source-node-text node)))
         (colon (position #\: text)))
    (cond
      ((find (char text 0) "#:")
       nil)
      (colon
       (list (subseq text 0 colon) (subseq text (1+ (position #\: text :from-end t)))))
      (t
       (list nil text)))))

(-> source-import--map-references (function source-file) null)
(defun source-import--map-references (function file)
  "Call FUNCTION with the package name or NIL and the symbol name of each symbol reference in FILE.

Strings, comments and :import-from clauses contain no references. A symbol in
an :export clause of a package definition is a reference qualified by the
name of the defined package."
  (labels ((visit (node)
             (cond
               ((equal (source-import--clause-keyword node) ":import-from")
                nil)
               ((source-node-list-p node)
                (mapc #'visit (source-node-children node)))
               ((source-node-atom-p node)
                (let ((reference (source-import--reference node)))
                  (when reference
                    (apply function reference)))))))
    (mapc #'visit (source-file-nodes file)))
  (dolist (definition (source-import--definitions file))
    (let ((package (source-import--designator-name (second (source-node-children definition)))))
      (dolist (clause (source-import--clauses definition ":export"))
        (dolist (designator (rest (source-node-children clause)))
          (let ((name (source-import--designator-name designator)))
            (when name
              (funcall function package name)))))))
  nil)
