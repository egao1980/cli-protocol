(in-package #:cli-protocol)

(defvar *cli-backend* nil
  "Current CLI backend object.")

(defclass cli-backend () ()
  (:documentation "Base class for cli-protocol backends."))

(defclass cli-option ()
  ((name :initarg :name :reader cli-option-name)
   (short :initarg :short :initform nil :reader cli-option-short)
   (long :initarg :long :initform nil :reader cli-option-long)
   (kind :initarg :kind :initform :string :reader cli-option-kind)
   (default :initarg :default :initform nil :reader cli-option-default)
   (required :initarg :required :initform nil :reader cli-option-required)
   (env :initarg :env :initform nil :reader cli-option-env)
   (help :initarg :help :initform "" :reader cli-option-help)
   (key :initarg :key :initform nil :reader cli-option-key)
   (choices :initarg :choices :initform nil :reader cli-option-choices
            :documentation "Allowed values: strings, or (string . value) conses.")
   (complete :initarg :complete :initform nil :reader cli-option-complete
             :documentation "Value completion: :FILE, :DIRECTORY, a list of choice
strings, a function designator called at TAB time with the incomplete word
(returns strings or (value . help) conses), or NIL. Static scripts complete
only :FILE / :DIRECTORY.")
   (backend :initarg :backend :initform nil :accessor cli-option-backend))
  (:documentation "Protocol-level option metadata (+ backend payload)."))

(defclass cli-command ()
  ((name :initarg :name :reader cli-command-name)
   (description :initarg :description :initform "" :reader cli-command-description)
   (version :initarg :version :initform nil :reader cli-command-version)
   (options :initarg :options :initform nil :reader cli-command-options)
   (subcommands :initarg :subcommands :initform nil :reader cli-command-subcommands)
   (handler :initarg :handler :initform nil :reader cli-command-handler)
   (arguments :initarg :arguments :initform nil :reader cli-command-arguments
              :documentation "Free-argument completion: :FILE, :DIRECTORY, a list of
choice strings, a function designator called at TAB time with the incomplete
word (returns strings or (value . help) conses), or NIL.")
   (backend :initarg :backend :initform nil :accessor cli-command-backend))
  (:documentation "Protocol-level command tree node."))

(defmethod print-object ((command cli-command) stream)
  (print-unreadable-object (command stream :type t :identity t)
    (format stream "~a" (cli-command-name command))))

(defmethod print-object ((option cli-option) stream)
  (print-unreadable-object (option stream :type t :identity t)
    (format stream "~a ~s" (cli-option-name option) (cli-option-kind option))))

(defgeneric backend-native-option (backend option)
  (:documentation "The BACKEND's native option for OPTION, a finished CLI-OPTION (key,
long name and help already filled in). MAKE-OPTION stores it as the option's
CLI-OPTION-BACKEND."))

(defgeneric backend-native-command (backend command)
  (:documentation "The BACKEND's native command for COMMAND, a finished CLI-COMMAND whose
options and subcommands carry their native payloads. MAKE-COMMAND stores it as
the command's CLI-COMMAND-BACKEND."))

(defgeneric backend-parse (backend command argv)
  (:documentation "Parse POSIX ARGV → (values options-plist free-args subcommand-path).
   OPTIONS-PLIST uses option :key keywords. A backend with built-in --help /
   --version flags adds :HELP T / :VERSION T when they were given (on the
   command or a parent) and neither prints nor exits.
   SUBCOMMAND-PATH: names of the matched subcommands below COMMAND, strings,
   outermost first; NIL when COMMAND itself matched. A backend without
   subcommands may leave it out."))

(defgeneric backend-run (backend command argv)
  (:documentation "Parse + invoke handler. Return handler value. Built-in
   --help / --version: write the usage / version to *STANDARD-OUTPUT* and
   signal CLI-HELP-REQUESTED / CLI-VERSION-REQUESTED (CLI-EXIT, code 0)
   instead of calling the handler. Only the parse step runs inside
   WITH-PARSE-ERRORS: the handler's conditions reach the caller unchanged."))

(defgeneric backend-format-usage (backend command &key stream styles)
  (:documentation "Write the BACKEND's help for COMMAND to STREAM. FORMAT-USAGE adds the
option dialect line after it."))

(defun %choice-name (choice)
  (if (consp choice) (car choice) choice))

(defun check-choice (option string)
  "The value of STRING for OPTION, a :CHOICE or :ENUM CLI-OPTION: the matching
choice, or its cdr for a (string . value) choice. Not one of the choices:
signal CLI-INVALID-CHOICE; USE-VALUE returns its value instead. Backends call
it when they convert the option's argument."
  (let* ((choices (cli-option-choices option))
         (hit (find string choices :key #'%choice-name :test #'string=)))
    (cond ((consp hit) (cdr hit))
          (hit hit)
          (t (restart-case
                 (error 'cli-invalid-choice
                        :option option
                        :value string
                        :choices (mapcar #'%choice-name choices))
               (use-value (value)
                 :report "Use another value for the option."
                 :interactive (lambda () (list (eval (read *query-io*))))
                 value))))))

(defun %require-backend (backend)
  "BACKEND, or when it is NIL the backend a USE-VALUE restart supplies for the
CLI-NO-BACKEND it signals."
  (or backend
      (restart-case (error 'cli-no-backend)
        (use-value (value)
          :report "Use a CLI backend object."
          :interactive (lambda () (list (eval (read *query-io*))))
          (check-type value cli-backend)
          value))))

(defun make-option (&key (backend *cli-backend*) name short long (kind :string) default
                      required env help key choices complete)
  "Create a CLI-OPTION and its native option on BACKEND. KIND is an OPTION-KIND
(default :STRING); LONG defaults to NAME in lower case, KEY to NAME as a keyword."
  (check-type kind option-kind)
  (let ((backend (%require-backend backend))
        (option (make-instance 'cli-option
                               :name name
                               :short short
                               :long (or long (when name (string-downcase (string name))))
                               :kind kind
                               :default default
                               :required required
                               :env env
                               :help (or help "")
                               :key (or key (intern (string-upcase (string name)) :keyword))
                               :choices choices
                               :complete complete)))
    (setf (cli-option-backend option) (backend-native-option backend option))
    option))

(defun make-command (&key (backend *cli-backend*) name description version options
                       subcommands handler arguments)
  "Create a CLI-COMMAND and its native command on BACKEND. OPTIONS and
SUBCOMMANDS are CLI-OPTIONs and CLI-COMMANDs made for the same backend."
  (let ((backend (%require-backend backend))
        (command (make-instance 'cli-command
                                :name name
                                :description (or description "")
                                :version version
                                :options options
                                :subcommands subcommands
                                :handler handler
                                :arguments arguments)))
    (setf (cli-command-backend command) (backend-native-command backend command))
    command))

(defmacro with-parse-errors (&body body)
  "Run BODY, a backend's parse step: an ERROR that is not a CLI-ERROR is resignalled
as a CLI-PARSE-ERROR with the original as its CAUSE. Backends wrap parsing only,
never the user's handler."
  `(handler-bind ((error (lambda (e)
                           (unless (typep e 'cli-error)
                             (error 'cli-parse-error :message (princ-to-string e)
                                                     :cause e)))))
     ,@body))

(defun check-required-options (options plist)
  "Signal CLI-MISSING-OPTION for the first :REQUIRED option of OPTIONS (the
matched command's lineage) whose key in the parsed PLIST is NIL. No check when
PLIST reports :HELP or :VERSION. Backends call it after parsing, before the
handler."
  (unless (or (getf plist :help) (getf plist :version))
    (dolist (o options)
      (when (and (cli-option-required o) (null (getf plist (cli-option-key o))))
        (error 'cli-missing-option
               :option o
               :message (format nil "missing required option --~a"
                                (cli-option-long o)))))))

(defun option-help-text (help required)
  "Usage text of an option for a backend: HELP, marked \"(required)\" when REQUIRED."
  (format nil "~a~:[~; (required)~]" (or help "") required))

(defun %collect-options (command)
  "Flatten options from COMMAND and its subcommands (for dialect index)."
  (labels ((walk (cmd)
             (append (cli-command-options cmd)
                     (mapcan #'walk (cli-command-subcommands cmd)))))
    (walk command)))

(defun %posix-argv (command argv styles)
  "ARGV of any dialect in STYLES as POSIX tokens for COMMAND's options."
  (normalize-argv argv :styles styles :options (%collect-options command)))

(defun parse (command argv &key (styles *cli-option-styles*) (backend *cli-backend*))
  "Normalize then backend-parse → (values options free-args subcommand-path).
SUBCOMMAND-PATH is the matched subcommand, as (\"remote\" \"add\"), or NIL for
COMMAND itself. A word that is no subcommand is in FREE-ARGS."
  (let ((backend (%require-backend backend)))
    (with-parse-errors
      (backend-parse backend command (%posix-argv command argv styles)))))

(defun run (command &key (argv (uiop:command-line-arguments))
                      (styles *cli-option-styles*)
                      (backend *cli-backend*))
  "Normalize + run handler.
Shell callback first: when the environment variable _<PROG>_COMPLETE (PROG =
the command name upcased, - → _) is set and not empty, write the completion
items for COMP_WORDS / COMP_CWORD (see COMPLETE-WORDS), one
KIND<TAB>VALUE<TAB>HELP line each, to *STANDARD-OUTPUT* and signal
CLI-COMPLETION-REQUESTED (a CLI-EXIT, code 0) without calling the handler."
  (%answer-completion-request command)
  (backend-run (%require-backend backend) command (%posix-argv command argv styles)))

(defun main (command &key (argv (uiop:command-line-arguments))
                       (styles *cli-option-styles*)
                       (backend *cli-backend*))
  "Binary entry: map conditions to exit codes (0/1/2)."
  (handler-case
      (progn
        (run command :argv argv :styles styles :backend backend)
        (uiop:quit 0))
    (cli-exit (e)
      (uiop:quit (cli-exit-code e)))
    ((or cli-parse-error cli-usage-error) (e)
      (format *error-output* "~&~a~%" e)
      (uiop:quit 2))
    (error (e)
      (format *error-output* "~&~a~%" e)
      (uiop:quit 1))))

(defun format-usage (command &key (stream *standard-output*)
                               (styles *cli-option-styles*)
                               (backend *cli-backend*))
  "Write COMMAND's help to STREAM, then the option spellings STYLES accept."
  (backend-format-usage (%require-backend backend) command :stream stream :styles styles)
  (terpri stream)
  (let ((resolved (resolve-option-styles styles)))
    (format stream "~&Option dialects: --long / -s")
    (when (member :powershell resolved)
      (format stream "; -Long (PowerShell)"))
    (when (member :cmd resolved)
      (format stream "; /Long (CMD)"))
    (terpri stream)))

(defun get-option (options key &optional default)
  "KEY in OPTIONS, the plist PARSE returns; DEFAULT when absent."
  (getf options key default))
