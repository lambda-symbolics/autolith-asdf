;;;; definitions.lisp --- lode definition records, the registry, and the
;;;; definition forms.
;;;
;;; The lode author writes defskill, defcommand, and defcontext forms in
;;; the lode's source. The library records each form against the lode
;;; that owns the loaded file, checks each definition's kind against the
;;; manifest's capabilities, and fails the load on an undeclared kind or
;;; a duplicate name. At the end of the load the library warns about
;;; declared kinds with no recorded definition and about related names
;;; with no matching definition in the lode.
;;; (spec: src/asdf/module.allium, contract LodeDefinitions.)

(in-package :autolith-asdf)

;;;---------------------------------------------------------------------
;;; Definition records
;;;---------------------------------------------------------------------

(defvar *definition-component-path* nil)

(defclass definition ()
  ((lode :initarg :lode :reader definition-lode)
   (component-path :initform *definition-component-path* :reader definition-component-path)
   (name :initarg :name :reader definition-name)
   (description :initarg :description :reader definition-description)
   (related :initarg :related :initform nil :reader definition-related))
  (:documentation
   "One recorded definition of one lode. Each definition records under
the lode that owns the file that defined it. Within one lode each
definition name is unique across the three kinds."))

(defclass skill-definition (definition)
  ((instructions :initarg :instructions :reader skill-instructions)
   (form :initarg :form :reader skill-definition-form)
   (source-pathname :initarg :source-pathname :reader skill-definition-source-pathname))
  (:documentation "One recorded skill: the native :autolith-skill form the model follows."))

(defclass tool-definition (definition)
  ((usage :initarg :usage :reader tool-usage)
   (parameters :initarg :parameters :initform nil :reader tool-definition-parameters)
   (handler :initarg :handler :reader tool-handler))
  (:documentation
   "One recorded application command. The handler is the function the
defcommand body defined. PARAMETERS lists the command arguments in
canonical (NAME TYPE DESCRIPTION REQUIRED) form."))

(defclass context-definition (definition)
  ()
  (:documentation
   "One recorded context contribution. The defcontext form is pending;
this kind records the common fields first (spec open question)."))

;;;---------------------------------------------------------------------
;;; Load failures
;;;---------------------------------------------------------------------

(define-condition definition-error (asdf:system-definition-error)
  ((lode :initarg :lode :reader definition-error-lode)
   (name :initarg :name :reader definition-error-name)
   (reason :initarg :reason :reader definition-error-reason))
  (:report (lambda (condition stream)
             (format stream "Lode definition error: ~A~%  lode: ~A, name: ~A"
                     (definition-error-reason condition)
                     (definition-error-lode condition)
                     (definition-error-name condition))))
  (:documentation "A recorded definition fails the load."))

(defun definition-error (lode name reason)
  "Signal one load-time definition failure for LODE."
  (error 'definition-error :lode lode :name name :reason reason))

;;;---------------------------------------------------------------------
;;; The registry
;;;---------------------------------------------------------------------

(defvar *definitions* (make-hash-table :test #'eq)
  "Recorded definitions, keyed by lode. Each value holds the lode's
definitions, newest first.")

(defvar *current-lode* nil
  "The lode that owns the file currently being loaded. The load-op
:around method below binds it while each source file of a lode loads.")

(defun lode-definitions (lode)
  "The definitions LODE recorded, in load order."
  (reverse (gethash lode *definitions*)))

(defun find-definition (lode name)
  "The definition LODE recorded under NAME, of any kind, or NIL."
  (find name (gethash lode *definitions*)
        :key #'definition-name :test #'string=))

(defun name-designator (lode name)
  "One definition name: a string stays, a symbol reads as lowercase."
  (typecase name
    (string name)
    (symbol (string-downcase name))
    (t (definition-error lode name
                         "a definition name must be a string or a symbol"))))

(defun related-designators (lode related)
  "Coerce every related name to its recorded form."
  (mapcar (lambda (name) (name-designator lode name)) related))

(defun proper-list-p (value)
  "Return true when VALUE is a finite proper list."
  (loop with slow = value
        with fast = value
        do (cond ((null fast) (return t))
                 ((not (consp fast)) (return nil))
                 ((null (cdr fast)) (return t))
                 ((not (consp (cdr fast))) (return nil))
                 (t (setf slow (cdr slow)
                          fast (cddr fast))
                    (when (eq slow fast) (return nil))))))

(defun non-empty-string-p (value)
  "Return true when VALUE is a string with at least one character."
  (and (stringp value) (plusp (length value))))

(defparameter *tool-parameter-types* '(:string :integer :boolean)
  "The parameter types a lode command can declare.")

(defun check-tool-parameters (lode name parameters)
  "Return PARAMETERS in canonical form, or signal a definition error.
Each entry is (PARAMETER-NAME TYPE DESCRIPTION . OPTIONS). OPTIONS is a
plist that holds only :required with a boolean value."
  (unless (proper-list-p parameters)
    (definition-error lode name "the tool parameters must be a proper list"))
  (let ((seen '()))
    (mapcar
     (lambda (entry)
       (unless (and (proper-list-p entry) (>= (length entry) 3))
         (definition-error lode name
                           (format nil "a tool parameter must be (NAME TYPE DESCRIPTION . OPTIONS), not ~S"
                                   entry)))
       (destructuring-bind (parameter-name type description &rest options) entry
         (let ((parameter-name (name-designator lode parameter-name)))
           (unless (non-empty-string-p parameter-name)
             (definition-error lode name
                               "a tool parameter name must be a nonempty string or symbol"))
           (when (member parameter-name seen :test #'string=)
             (definition-error lode name
                               (format nil "the tool parameter ~S appears more than once"
                                       parameter-name)))
           (push parameter-name seen)
           (unless (member type *tool-parameter-types* :test #'eq)
             (definition-error lode name
                               (format nil "the tool parameter ~S has the unknown type ~S"
                                       parameter-name type)))
           (unless (and (stringp description) (plusp (length description)))
             (definition-error lode name
                               (format nil "the tool parameter ~S needs a nonempty description"
                                       parameter-name)))
           (unless (and (proper-list-p options) (evenp (length options)))
             (definition-error lode name
                               (format nil "the tool parameter ~S options must be a proper plist"
                                       parameter-name)))
           (let ((required nil)
                 (seen-options '()))
             (loop for (key value) on options by #'cddr
                   do (unless (eq key :required)
                        (definition-error lode name
                                          (format nil "the tool parameter ~S has the unknown option ~S"
                                                  parameter-name key)))
                      (when (member key seen-options :test #'eq)
                        (definition-error lode name
                                          (format nil "the tool parameter ~S option ~S appears more than once"
                                                  parameter-name key)))
                      (push key seen-options)
                      (unless (or (null value) (eq value t))
                        (definition-error lode name
                                          (format nil "the tool parameter ~S :required value must be a boolean"
                                                  parameter-name)))
                      (setf required (and value t)))
             (list parameter-name type description required)))))
     parameters)))

(defparameter *skill-form-fields* '(:version :name :description :instructions)
  "The fields one native skill form declares.")

(defun check-skill-form (lode form)
  "Return the native skill FORM after validation."
  (unless (and (proper-list-p form) (eq (first form) :autolith-skill))
    (definition-error lode form
                      "a skill must be a native (:autolith-skill ...) form"))
  (let ((fields (rest form))
        (values (make-hash-table :test #'eq)))
    (loop while fields
          do (unless (rest fields)
               (definition-error lode form
                                 "the skill form contains a field without a value"))
             (let ((key   (first fields))
                   (value (second fields)))
               (unless (keywordp key)
                 (definition-error lode form
                                   "the skill form field names must be keywords"))
               (unless (member key *skill-form-fields* :test #'eq)
                 (definition-error lode form
                                   (format nil "the skill form field ~S is unknown" key)))
               (when (nth-value 1 (gethash key values))
                 (definition-error lode form
                                   (format nil "the skill form field ~S appears more than once"
                                           key)))
               (setf (gethash key values) value))
             (setf fields (rest (rest fields))))
    (dolist (key *skill-form-fields*)
      (unless (nth-value 1 (gethash key values))
        (definition-error lode form
                          (format nil "the skill form requires the field ~S" key))))
    (unless (eql (gethash :version values) 1)
      (definition-error lode form "the skill form :version must be 1"))
    (dolist (key '(:name :description :instructions))
      (let ((value (gethash key values)))
        (unless (and (stringp value)
                     (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                                 value))))
          (definition-error lode form
                            (format nil "the skill form field ~S must be a nonempty string"
                                    key)))))
    form))

(defun skill-source-pathname ()
  "Return the source file that declares the current skill form."
  (or *compile-file-truename*
      *load-pathname*
      (error "a skill definition form must come from a file")))
(defun check-kind-declared (lode kind name)
  "An undeclared kind fails the load (spec: KindsCheckedAtLoad)."
  (unless (member kind (capabilities lode) :test #'string-equal)
    (definition-error lode name
        (format nil "the manifest does not declare the ~A capability"
                    (string-downcase kind)))))

(defun check-name-free (lode name)
  "A duplicate name fails the load (spec: NamesUniquePerLode)."
  (when (find-definition lode name)
    (definition-error lode name
                      "the lode already records a definition under this name")))

(defun record-skill (lode form &key (related '()))
  "Record one native skill FORM the lode author defined (spec: rule
RecordSkill). FORM declares :version 1 plus :name, :description, and
:instructions."
  (let* ((form    (check-skill-form lode form))
         (fields  (rest form))
         (name    (getf fields :name))
         (related (related-designators lode related)))
    (check-kind-declared lode :skill name)
    (check-name-free lode name)
    (let ((skill (make-instance 'skill-definition
                                :lode            lode
                                :name            name
                                :description     (getf fields :description)
                                :instructions    (getf fields :instructions)
                                :form            form
                                :source-pathname (skill-source-pathname)
                                :related         related)))
      (push skill (gethash lode *definitions*))
      skill)))

(defun record-tool (lode name description usage handler
                    &key (related '()) (parameters '()))
  "Record one application command the lode author defined (spec: rule
RecordTool). HANDLER is the function the defcommand body defined. PARAMETERS
is the command's argument declaration."
  (let ((name (name-designator lode name))
        (related (related-designators lode related)))
    (check-kind-declared lode :tool name)
    (check-name-free lode name)
    (let ((tool (make-instance 'tool-definition :lode lode :name name
                               :description description :usage usage
                               :handler handler :related related
                               :parameters (check-tool-parameters lode name parameters))))
      (push tool (gethash lode *definitions*))
      tool)))

(defun record-context (lode name description &key (related '()))
  "Record one context contribution the lode author defined (spec: rule
RecordContext)."
  (let ((name (name-designator lode name))
        (related (related-designators lode related)))
    (check-kind-declared lode :context name)
    (check-name-free lode name)
    (let ((context (make-instance 'context-definition :lode lode :name name
                                  :description description :related related)))
      (push context (gethash lode *definitions*))
      context)))

;;;---------------------------------------------------------------------
;;; End-of-load checks
;;;---------------------------------------------------------------------

(defun kind-of (definition)
  "The capability name of one definition's kind."
  (typecase definition
      (skill-definition :skill)
      (tool-definition :tool)
      (context-definition :context)))

(defun finish-lode-load (lode)
  "Report at the end of one lode's load (spec: UnusedKindWarns,
RelatedLinksQueryable). A declared kind with no recorded definition
warns. A related name with no matching definition in the lode warns."
  (let ((definitions (lode-definitions lode)))
    (dolist (kind '(:skill :tool :context))
      (when (and (member kind (capabilities lode) :test #'string-equal)
                 (notany (lambda (d) (eq (kind-of d) kind)) definitions))
        (warn "The lode ~A declares the ~A capability but no ~A definition was recorded."
              (asdf:component-name lode)
              (string-downcase kind) (string-downcase kind))))
    (dolist (definition definitions)
      (dolist (related (definition-related definition))
        (unless (find-definition lode related)
          (warn "The ~A ~A of lode ~A relates to ~A, which is not defined in this lode."
                  (string-downcase (kind-of definition)) (definition-name definition)
                (asdf:component-name lode) related)))))
  (values))

;;;---------------------------------------------------------------------
;;; Definition forms
;;;---------------------------------------------------------------------

(defun current-lode ()
  "The lode that owns the file being loaded."
  (or *current-lode*
      (error "no lode owns this load: a definition form ran outside a lode load")))

(defun related-form (related)
  "The expansion of one definition form's related argument: a quoted
form stays, a literal list is built, and an unquoted symbol in that list
becomes a quoted name."
  (cond ((and (consp related) (eq (first related) 'quote))
         related)
        ((consp related)
         `(list ,@(mapcar (lambda (name)
                            (if (or (stringp name)
                                    (and (consp name) (eq (first name) 'quote)))
                                name
                                `',name))
                          related)))
        (t related)))

(defmacro defskill (&key (name nil name-p)
                      (description nil description-p)
                      (instructions nil instructions-p)
                      (related '()))
  "Record one skill against the lode that owns this file. NAME, DESCRIPTION
and INSTRUCTIONS become the fields of the native :autolith-skill form."
  (unless (and name-p description-p instructions-p)
    (shape-error (list :name name :description description
                       :instructions instructions :related related)
                 "defskill requires :name, :description and :instructions"))
  `(record-skill (current-lode)
                 (list :autolith-skill
                       :version 1
                       :name ,name
                       :description ,description
                       :instructions ,instructions)
                 :related ,(related-form related)))

(defun parse-defcommand-options (clauses)
  "Return OPTIONS, ARGUMENTS and BODY from the defcommand CLAUSES.
OPTIONS is a plist of the :related and :parameters values. ARGUMENTS is the
handler lambda list. BODY holds the handler forms."
  (let ((options nil)
        (seen '())
        (rest clauses))
    (loop while (and rest (keywordp (first rest)))
          do (let ((key (first rest)))
               (unless (member key '(:related :parameters) :test #'eq)
                 (shape-error clauses
                              (format nil "the defcommand option ~S is unknown" key)))
               (unless (cdr rest)
                 (shape-error clauses
                              (format nil "the defcommand option ~S has no value" key)))
               (when (member key seen :test #'eq)
                 (shape-error clauses
                              (format nil "the defcommand option ~S appears more than once" key)))
               (push key seen)
               (setf (getf options key) (second rest)
                     rest (cddr rest))))
    (unless rest
      (shape-error clauses "defcommand needs a handler lambda list"))
    (values options (first rest) (rest rest))))

(defmacro defcommand (name description usage &rest clauses)
  "Define the command's handler function and record the command against
  the lode that owns this file. NAME is a symbol. CLAUSES holds the keyword
  options :related and :parameters, then the handler lambda list, then the
  body forms."
  (multiple-value-bind (options arguments body)
      (parse-defcommand-options clauses)
    `(progn
       (defun ,name ,arguments ,@body)
       (record-tool (current-lode) ',name ,description ,usage
                    (fdefinition ',name)
                    :related ,(related-form (getf options :related))
                    :parameters ',(getf options :parameters)))))

(defmacro defcontext (name description &key (related '()))
  "Record one context contribution against the lode that owns this
file. Pending: the full defcontext form (spec open question); this
form records the common fields first."
  `(record-context (current-lode) ,name ,description :related ,(related-form related)))

;;;---------------------------------------------------------------------
;;; ASDF load integration
;;;---------------------------------------------------------------------

(defun component-lode (component)
  "The lode that owns COMPONENT, or NIL when its system is not a lode."
  (loop for parent = (asdf/component:component-parent component)
          then (asdf/component:component-parent parent)
        while parent
        when (typep parent 'system)
          return parent))

(defun prune-definitions (lode &optional replacing)
  "Discard definitions from removed or reloading components."
  (setf (gethash lode *definitions*)
        (remove-if (lambda (path)
                     (and path
                          (or (equal path replacing)
                              (not (typep (asdf:find-component lode path)
                                          'asdf:cl-source-file)))))
                   (gethash lode *definitions*) :key #'definition-component-path)))

(defun call-with-lode-file (lode file load-file)
  "Replace just the records of FILE in LODE."
  (let ((*current-lode* lode)
        (*definition-component-path* (rest (asdf:component-find-path file)))
        (previous (gethash lode *definitions*))
        (completed nil))
    (unwind-protect
         (progn
           (prune-definitions lode *definition-component-path*)
           (multiple-value-prog1 (funcall load-file)
             (setf completed t)))
      (unless completed
        (if previous
            (setf (gethash lode *definitions*) previous)
            (remhash lode *definitions*))))))

(defmethod asdf:perform :around ((op asdf:load-op)
                                 (file asdf:cl-source-file))
  "Bind *current-lode* to the lode that owns FILE while it loads, so
every definition form in the file attributes its record to that lode
(spec: DefinitionsAttributed)."
  (let ((lode (component-lode file)))
    (if lode
        (call-with-lode-file lode file #'call-next-method)
        (call-next-method))))

(defmethod asdf:perform :after ((op asdf:load-op) (s system))
  "Check definitions against the current system components."
  (prune-definitions s)
  (finish-lode-load s))