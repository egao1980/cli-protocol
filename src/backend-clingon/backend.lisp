(in-package #:cli-backend-clingon)

(defclass clingon-backend (cli-backend) ())

(defun make-clingon-backend ()
  (make-instance 'clingon-backend))

(defun use-clingon-backend ()
  "Bind *CLI-BACKEND* to clingon. Returns the backend."
  (setf *cli-backend* (make-clingon-backend)))

(defun %clingon-items (kind choices)
  "CHOICES → clingon :items: strings for :choice, an alist for :enum."
  (ecase kind
    (:choice (mapcar (lambda (c) (if (consp c) (car c) c)) choices))
    (:enum (mapcar (lambda (c) (if (consp c) c (cons c c))) choices))))

(defclass %env-flag-option (clingon:option-boolean-true)
  ()
  (:documentation "clingon flag whose environment value follows ENV-BOOLEAN
(0 / false / no / off are false)."))

(defmethod clingon:make-option ((kind (eql '%env-flag)) &rest rest)
  (apply #'make-instance '%env-flag-option rest))

(defclass %checked-choice ()
  ((protocol-option :initarg :protocol-option :reader %protocol-option))
  (:documentation "clingon :choice / :enum option whose argument goes through
CHECK-CHOICE: an unknown value is a CLI-INVALID-CHOICE with USE-VALUE."))

(defclass %choice-option (%checked-choice clingon:option-choice) ())

(defclass %enum-option (%checked-choice clingon:option-enum) ())

(defmethod clingon:derive-option-value ((option %checked-choice) value &key)
  (check-choice (%protocol-option option) value))

(defmethod clingon:make-option ((kind (eql '%enum)) &rest rest)
  (apply #'make-instance '%enum-option rest))

(defmethod clingon:make-option ((kind (eql '%choice)) &rest rest)
  (apply #'make-instance '%choice-option rest))

(defmethod clingon:initialize-option ((option %env-flag-option) &key)
  (call-next-method)
  (let ((v (option-env-value (clingon:option-env-vars option))))
    (when v
      (setf (clingon:option-value option) (if (env-boolean v) :true :false)))))

(defmethod backend-native-option ((backend clingon-backend) (option cli-option))
  (let* ((kind (cli-option-kind option))
         (env (cli-option-env option))
         (default (cli-option-default option))
         (clingon-kind (case kind
                         ((:flag :boolean/true) (if env '%env-flag :flag))
                         (:choice '%choice)
                         (:enum '%enum)
                         (t kind))))
    (apply #'clingon:make-option
           clingon-kind
           :description (option-help-text (cli-option-help option)
                                          (cli-option-required option))
           :key (cli-option-key option)
           (append
            (when (cli-option-short option) (list :short-name (cli-option-short option)))
            (when (cli-option-long option) (list :long-name (cli-option-long option)))
            (when env (list :env-vars (if (listp env) env (list env))))
            (when (member kind '(:choice :enum))
              (list :items (%clingon-items kind (cli-option-choices option))
                    :protocol-option option))
            (when default
              ;; clingon keeps booleans as :TRUE / :FALSE until finalize.
              (list :initial-value
                    (if (member kind '(:flag :boolean :boolean/true :boolean/false))
                        :true
                        default)))))))

(defclass %protocol-command (clingon:command)
  ((builtin :initform nil :accessor %builtin-flags
            :documentation "Plist (:help T / :version T) of the built-in
flags given to this command in the last parse."))
  (:documentation "clingon command whose built-in --help / --version are
reported to cli-protocol instead of printing and exiting during the parse."))

(defun %builtin-set-p (command key)
  "T when the built-in flag KEY was given to COMMAND (read before
FINALIZE-COMMAND: clingon's PRINT-USAGE re-initializes the command)."
  (let ((opt (clingon:find-option :by-key command key)))
    (and opt (clingon:option-is-set-p opt) t)))

(defmethod clingon:finalize-command :around ((command %protocol-command))
  (let ((out (make-string-output-stream))
        (flags (append
                (and (%builtin-set-p command :clingon.help.flag)
                     (list :help t))
                (and (%builtin-set-p command :clingon.version.flag)
                     (list :version t)))))
    (setf (%builtin-flags command) nil)
    (handler-case
        (let ((*standard-output* out))
          (call-next-method))
      (clingon:exit-error (e)
        (progn
          (cond
            ((and flags (zerop (clingon:exit-error-code e)))
             (setf (%builtin-flags command) flags)
             command)
            (t
             (write-string (get-output-stream-string out))
             (error e))))))))

(defun %builtin-request (matched)
  "→ (values FLAGS COMMAND): the built-in flags plist given on MATCHED or a
parent command, and the native command they were given to."
  (dolist (cmd (clingon:command-lineage matched) (values nil nil))
    (when (and (typep cmd '%protocol-command) (%builtin-flags cmd))
      (return (values (%builtin-flags cmd) cmd)))))

(defun %matched-lineage (command matched)
  "The protocol commands from COMMAND (the root) down to the one whose native
command is MATCHED, or NIL."
  (if (eq (cli-command-backend command) matched)
      (list command)
      (let ((below (some (lambda (sub) (%matched-lineage sub matched))
                         (cli-command-subcommands command))))
        (when below (cons command below)))))

(defun %lineage-options (command matched)
  "Options of the protocol commands from COMMAND (the root) down to the one whose
native command is MATCHED."
  (loop for cmd in (%matched-lineage command matched)
        append (cli-command-options cmd)))

(defun %matched-command (command matched)
  "The protocol command in COMMAND's tree whose native command is MATCHED."
  (first (last (%matched-lineage command matched))))

(defun %options-plist (command matched)
  "Options plist a handler of MATCHED sees: the options of its lineage (root down
to MATCHED), sibling subcommands excluded."
  (loop for o in (%lineage-options command matched)
        nconc (list (cli-option-key o) (clingon:getopt matched (cli-option-key o)))))

(defun %native-options (options)
  (mapcar #'cli-option-backend options))

(defun %native-subcommands (subcommands)
  (mapcar #'cli-command-backend subcommands))

(defmethod backend-native-command ((backend clingon-backend) (command cli-command))
  (make-instance '%protocol-command
                 ;; No native handler: BACKEND-RUN calls the protocol command's handler.
                 :name (string (cli-command-name command))
                 :description (cli-command-description command)
                 :version (or (cli-command-version command) "0.0.0")
                 :options (%native-options (cli-command-options command))
                 :sub-commands (%native-subcommands (cli-command-subcommands command))))

(defmethod backend-parse ((backend clingon-backend) (command cli-command) argv)
  (let* ((native (cli-command-backend command))
         (matched (with-parse-errors (clingon:parse-command-line native argv)))
         ;; Built-in --help / --version: reported as :help / :version keys.
         (opts (append (%builtin-request matched) (%options-plist command matched))))
    (check-required-options (%lineage-options command matched) opts)
    (values opts
            (clingon:command-arguments matched)
            (loop for cmd in (rest (%matched-lineage command matched))
                  collect (string (cli-command-name cmd))))))

(defmethod backend-run ((backend clingon-backend) (command cli-command) argv)
  ;; Do not call clingon:run — it always EXIT/QUIT. Parse + invoke handler ourselves.
  (let* ((native (cli-command-backend command))
         (matched (with-parse-errors (clingon:parse-command-line native argv)))
         (handler (cli-command-handler (%matched-command command matched))))
    (multiple-value-bind (flags cmd) (%builtin-request matched)
      (cond
        ((getf flags :help)
         (clingon:print-usage cmd *standard-output*)
         (error 'cli-help-requested :command-name (clingon:command-full-name cmd)))
        ((getf flags :version)
         (let ((v (find-if #'clingon:command-version (clingon:command-lineage cmd))))
           (when v (clingon:print-version v *standard-output*)))
         (error 'cli-version-requested
                :command-name (clingon:command-full-name cmd)))))
    (unless handler
      (error 'cli-no-handler :command (clingon:command-name matched)))
    (let ((opts (%options-plist command matched)))
      (check-required-options (%lineage-options command matched) opts)
      (funcall handler opts (clingon:command-arguments matched)))))

(defmethod backend-format-usage ((backend clingon-backend) (command cli-command)
                                 &key (stream *standard-output*) styles)
  (declare (ignore styles))
  (clingon:print-usage (cli-command-backend command) stream))

(use-clingon-backend)
