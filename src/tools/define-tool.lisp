;;;; src/tools/define-tool.lisp
;;;;
;;;; Macro for defining MCP tools with reduced boilerplate.
;;;; Generates descriptor, handler, and registration from a single definition.

(defpackage #:cl-mcp/src/tools/define-tool
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/input-error #:input-error)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht
                #:rpc-error
                #:tool-error
                #:arg-validation-error
                #:validation-message
                #:extract-arg
                #:extract-array-arg
                #:extract-boolean-arg)
  (:import-from #:cl-mcp/src/tools/registry #:register-tool #:tool-group-enabled-p)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-for-json
                #:sanitize-error-message)
  (:export #:define-tool))

(in-package #:cl-mcp/src/tools/define-tool)

;;;; Argument Specification Helpers
;;;;
;;;; Argument specs are plists or simple forms:
;;;;   Simple: name                     -> optional string arg
;;;;   Full:   (name &key json-name type required default description)
;;;;
;;;; Types: :string :integer :number :boolean :array :object

(defun %kebab-to-snake (string)
  "Convert kebab-case STRING to snake_case."
  (substitute #\_ #\- string))

(defun %symbol-to-json-name (sym)
  "Convert symbol SYM to a snake_case JSON key string."
  (%kebab-to-snake (string-downcase (symbol-name sym))))

(defun %parse-arg-spec (spec)
  "Parse an argument specification into a normalized plist."
  (etypecase spec
    (symbol
     (list :name spec
           :json-name (%symbol-to-json-name spec)
           :type :string
           :required nil
           :default nil
           :enum nil
           :item-type :string
           :description nil))
    (list
     (destructuring-bind (name &key json-name type required nullable default enum description
                                    item-type type-error-hint when-group positive)
         spec
       (when (and positive (not (member type '(:number :integer))))
         (error "Only numeric arguments can require a positive value: ~A." name))
       (when (and required when-group)
         (error "Conditionally advertised argument ~A must be optional." name))
       (list :name name
             :when-group when-group
             :positive positive
             :json-name (or json-name (%symbol-to-json-name name))
             :type (or type :string)
             :required required
             :nullable nullable
             :default default
             :enum enum
             :item-type (or item-type :string)
             :description description
             :type-error-hint type-error-hint)))))

(defun %type-to-json-type (type)
  "Convert Lisp type keyword to JSON Schema type string."
  (ecase type
    (:any nil)
    (:string "string")
    (:integer "integer")
    (:number "number")
    (:boolean "boolean")
    (:array "array")
    (:object "object")))

(defun %generate-extraction-form (parsed-spec args-var)
  "Generate the extraction form for a parsed argument spec."
  (let ((name (getf parsed-spec :name))
        (json-name (getf parsed-spec :json-name))
        (type (getf parsed-spec :type))
        (required (getf parsed-spec :required))
        (nullable (getf parsed-spec :nullable))
        (default (getf parsed-spec :default))
        (item-type (getf parsed-spec :item-type))
        (hint (getf parsed-spec :type-error-hint)))
    (case type
      (:boolean
       `(,name (extract-boolean-arg ,args-var ,json-name
                                    :default ,default :nullable ,nullable)))
      (:array
       `(,name (extract-array-arg ,args-var ,json-name ,item-type
                                  :required ,required :nullable ,nullable)))
      (otherwise
       `(,name (extract-arg ,args-var ,json-name :type ,type :required ,required
                            :nullable ,nullable ,@(when hint (list :type-error-hint hint))))))))

(defun %generate-schema-property (parsed-spec)
  "Generate the schema setter for an argument. :ANY accepts every JSON type."
  (let* ((type (getf parsed-spec :type))
         (json-type (%type-to-json-type type))
         (nullable (getf parsed-spec :nullable))
         (item-type (%type-to-json-type (getf parsed-spec :item-type)))
         (enum (getf parsed-spec :enum))
         (description (getf parsed-spec :description)))
    `(setf (gethash ,(getf parsed-spec :json-name) properties)
           (make-ht ,@(when json-type
                        (list "type" (if nullable `(vector ,json-type "null") json-type)))
                    ,@(when (eq type :array)
                        `("items" (make-ht ,@(when item-type (list "type" item-type)))))
                    ,@(when (getf parsed-spec :positive) '("exclusiveMinimum" 0))
                    ,@(when enum `("enum" (vector ,@enum)))
                    ,@(when description `("description" ,description))))))

(defun %collect-required-args (parsed-specs)
  "Return a list of JSON names for required arguments."
  (loop for spec in parsed-specs
        when (getf spec :required)
          collect (getf spec :json-name)))

;;;; Main Macro

(defmacro define-tool (name &key description args body group)
  "Define an MCP tool with descriptor, handler, and registration.

NAME is the tool name string (e.g., \"fs-list-directory\").

DESCRIPTION is the tool description string, or a form evaluated when listing tools.

ARGS is a list of argument specifications. Each spec can be:
  - A symbol: creates an optional string argument
  - A list: (name &key json-name type required nullable default enum item-type description
                       type-error-hint when-group positive)
    - name: Symbol used in BODY
    - json-name: JSON key (default: snake_case of name)
    - type: :string :integer :number :boolean :array :object :any
    - required: T if required
    - nullable: T to accept JSON null in addition to the declared type
    - positive: T to require a supplied :integer or :number to be greater than zero
    - default: Default value (for :boolean only)
    - when-group: Advertise this optional argument only while the group is enabled.
      The handler must validate an explicit argument even when it is hidden.
    - enum: List of allowed string values (e.g., '(\"a\" \"b\" \"c\"))
    - item-type: for an :array, the JSON type of its items (default :string)
    - description: Schema description
     - type-error-hint: Extra diagnostic text for a scalar type mismatch

GROUP, when given, is a keyword naming an optional tool group.  The tool is
registered either way but stays out of tools/list and refuses calls until the
group is switched on -- see CL-MCP/SRC/TOOLS/REGISTRY:*ENABLED-TOOL-GROUPS*.
Use it for a tool that only makes sense alongside another system, so that
everyone else is not charged a line in tools/list and a description in the
model's context for it.

BODY is the handler body. It has access to:
  - All argument names as local variables
  - ID: The request ID for result/error responses
  - STATE: The connection state
  - ARGS: The input object, including whether optional arguments were supplied

Example:
  (define-tool \"fs-list-directory\"
    :description \"List directory entries.\"
    :args ((path :type :string :required t :description \"Directory path\"))
    :body
    (let ((entries (fs-list-directory path)))
      (result id
              (make-ht \"entries\" entries
                       \"content\" (text-content \"OK\")))))"
  ;; Intern handler symbols in the caller's package for proper capture
  (let* ((parsed-specs (mapcar #'%parse-arg-spec args))
         (required-names (%collect-required-args parsed-specs))
         (schema
           `(let ((properties (make-hash-table :test #'equal)))
              ,@(loop for spec in parsed-specs
                      for setter = (%generate-schema-property spec)
                      collect (if (getf spec :when-group)
                                  `(when (tool-group-enabled-p ,(getf spec :when-group)) ,setter)
                                  setter))
              (make-ht "type" "object" "properties" properties
                       ,@(when required-names `("required" (vector ,@required-names))))))
         (handler-name (intern (format nil "~A-HANDLER" (string-upcase name)) *package*))
         (descriptor-name (intern (format nil "~A-DESCRIPTOR" (string-upcase name)) *package*))
         ;; Intern id/state/args in caller's package so body can reference them
         (id-sym (intern "ID" *package*))
         (state-sym (intern "STATE" *package*))
         (args-sym (intern "ARGS" *package*)))
    `(progn
       ;; Descriptor function
       (defun ,descriptor-name ()
         ,(format nil "Return the MCP tool descriptor for ~A." name)
         (make-ht "name" ,name
                  "description" ,(if (stringp description) description `(lambda () ,description))
                  "inputSchema" ,(if (some (lambda (spec) (getf spec :when-group)) parsed-specs)
                                     `(lambda () ,schema)
                                     schema)))

       ;; Handler function
       (defun ,handler-name (,state-sym ,id-sym ,args-sym)
         ,(format nil "Handle the ~A MCP tool call." name)
         (handler-case
             (let (,@(mapcar (lambda (spec)
                               (%generate-extraction-form spec args-sym))
                             parsed-specs))
               (declare (ignorable ,@(mapcar (lambda (spec) (getf spec :name)) parsed-specs)))
               ,@(loop for spec in parsed-specs
                       for var = (getf spec :name)
                       for key = (getf spec :json-name)
                       when (getf spec :positive)
                         collect `(when (and ,var (not (plusp ,var)))
                                    (error 'arg-validation-error :arg-name ,key
                                           :message ,(format nil "~A must be a positive ~A" key
                                                             (%type-to-json-type
                                                              (getf spec :type))))))
               ,body)
           (arg-validation-error (e)
             (tool-error ,id-sym (validation-message e)
                         :protocol-version (protocol-version ,state-sym)))
           (input-error (e)
             (tool-error ,id-sym (sanitize-for-json (sanitize-error-message e))
                         :protocol-version (protocol-version ,state-sym)))
           ;; Not an ERROR, so it passed every handler below: a form nested a
           ;; few thousand deep exhausted the reader's control stack, and the
           ;; condition reached the debugger of the server's own REPL,
           ;; leaving the request thread stopped and the client without an
           ;; answer.  Caught here, after the stack has unwound, it is an
           ;; answer about the input.
           (storage-condition (e)
             (tool-error ,id-sym
                         (format nil "~A stopped: ~A while processing this ~
input -- a form nested too deeply, for instance.  The call was abandoned; ~
split or flatten the input and try again."
                                 ,name
                                 (typecase e
                                   (sb-kernel::control-stack-exhausted
                                    "the server ran out of control stack")
                                   (sb-kernel::heap-exhausted-error
                                    "the server ran out of heap")
                                   (t (string-downcase (princ-to-string (type-of e))))))
                         :protocol-version (protocol-version ,state-sym)))
           (error (e)
             (rpc-error ,id-sym -32603
                        (sanitize-for-json
                         (format nil "Internal error during ~A: ~A"
                                 ,name (sanitize-error-message e)))))))

       ;; Registration
       (register-tool ,name (,descriptor-name) #',handler-name :group ,group)

       ;; Return the handler name for reference
       ',handler-name)))
