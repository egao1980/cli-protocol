(in-package #:cli-backend-adopt)

(defclass adopt-backend (cli-backend) ())

(defun make-adopt-backend ()
  (make-instance 'adopt-backend))

(defun use-adopt-backend ()
  "Bind *CLI-BACKEND* to adopt. Returns the backend."
  (setf *cli-backend* (make-adopt-backend)))

(defun %adopt-reduce (kind)
  (case kind
    ((:flag :boolean/true) (lambda (old) (declare (ignore old)) t))
    (:boolean/false (lambda (old) (declare (ignore old)) nil))
    (:counter (lambda (old) (1+ (or old 0))))
    ((:list) #'adopt:collect)
    (otherwise #'adopt:last)))

(defun %parse-boolean (string)
  "--opt VALUE for :boolean, as clingon reads it: 1 and true (any case) are T."
  (and (member string '("1" "true") :test #'string-equal) t))

(defun %builtin-options (options)
  "adopt options for the built-in --help and --version (as clingon has), unless
OPTIONS already use those long names."
  (loop for (key long help) in '((:help "help" "display usage information and exit")
                                 (:version "version" "display version and exit"))
        unless (find long options :key #'cli-option-long :test #'equal)
          collect (adopt:make-option key :long long :help help :result-key key
                                         :reduce (constantly t))))

(defvar +unset+ (make-symbol "UNSET")
  "Initial value of an option with :ENV: not given on the command line.")

(defun %env-convert (kind key string)
  "STRING from the environment → the option's value, as clingon reads it."
  (case kind
    ((:flag :boolean/true :boolean) (env-boolean string))
    (:boolean/false nil)
    (:counter (parse-integer string))
    (:list (list (funcall key string)))
    (otherwise (funcall key string))))

(defun %env-wrap (reduce env kind key default)
  "(values reduce finally) for an option with ENV: given on argv wins, then the
first set variable of ENV, then DEFAULT."
  (values (lambda (old &rest args)
            (apply reduce (if (eq old +unset+) default old) args))
          (lambda (value)
            (if (eq value +unset+)
                (let ((s (option-env-value env)))
                  (if s (%env-convert kind key s) default))
                value))))

(defmethod backend-native-option ((backend adopt-backend) (option cli-option))
  (let* ((kind (cli-option-kind option))
         (k (cli-option-key option))
         (env (cli-option-env option))
         (default (cli-option-default option))
         (takes (option-takes-value-p kind))
         (key-fn (cond ((not takes) #'identity)
                       ((eq kind :integer) #'parse-integer)
                       ((eq kind :boolean) #'%parse-boolean)
                       ((and (cli-option-choices option) (member kind '(:choice :enum)))
                        (lambda (string) (check-choice option string)))
                       (t #'identity))))
    (multiple-value-bind (reduce finally)
        (if env
            (%env-wrap (%adopt-reduce kind) env kind key-fn default)
            (values (%adopt-reduce kind) #'identity))
      (apply #'adopt:make-option
             k
             :help (option-help-text (cli-option-help option) (cli-option-required option))
             :result-key k
             :reduce reduce
             :finally finally
             (append
              (when (cli-option-short option) (list :short (cli-option-short option)))
              (when (cli-option-long option) (list :long (cli-option-long option)))
              (when takes (list :parameter "VALUE" :key key-fn))
              (cond (env (list :initial-value +unset+))
                    (default (list :initial-value default))))))))

(defmethod backend-native-command ((backend adopt-backend) (command cli-command))
  (when (cli-command-subcommands command)
    (error 'cli-usage-error
           :message "cli-backend-adopt does not support subcommands — use clingon"))
  (let ((options (cli-command-options command)))
    (adopt:make-interface
     :name (string (cli-command-name command))
     :summary (cli-command-description command)
     :usage "[options]"
     :help (cli-command-description command)
     :contents (append (mapcar #'cli-option-backend options) (%builtin-options options)))))

(defmethod backend-parse ((backend adopt-backend) (command cli-command) argv)
  ;; adopt:parse-options → (values free-args results-hash) — opposite of our DX.
  ;; Built-in --help / --version are reported only when given, as clingon does.
  (multiple-value-bind (free results)
      (with-parse-errors (adopt:parse-options (cli-command-backend command) argv))
    (let ((opts (loop for k being the hash-keys of results using (hash-value v)
                      unless (and (member k '(:help :version)) (null v)
                                  (not (find k (cli-command-options command)
                                             :key #'cli-option-key)))
                        nconc (list k v))))
      (check-required-options (cli-command-options command) opts)
      (values opts free))))

(defmethod backend-run ((backend adopt-backend) (command cli-command) argv)
  (multiple-value-bind (opts free)
      (backend-parse backend command argv)
    (let ((handler (cli-command-handler command))
          (name (string (cli-command-name command))))
      (cond
        ((getf opts :help)
         (format-usage command :backend backend :stream *standard-output* :styles nil)
         (error 'cli-help-requested :command-name name))
        ((getf opts :version)
         (format *standard-output* "~a version ~a~&" name
                 (or (cli-command-version command) "0.0.0"))
         (error 'cli-version-requested :command-name name))
        ((null handler)
         (error 'cli-no-handler :command name))
        (t (funcall handler opts free))))))

(defmethod backend-format-usage ((backend adopt-backend) (command cli-command)
                                 &key (stream *standard-output*) styles)
  (declare (ignore styles))
  (adopt:print-help (cli-command-backend command) :stream stream))
