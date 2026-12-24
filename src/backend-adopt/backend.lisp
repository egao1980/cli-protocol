(in-package #:cli-backend-adopt)

(defclass adopt-backend (cli-backend) ())

(defun make-adopt-backend ()
  (make-instance 'adopt-backend))

(defun use-adopt-backend ()
  "Bind *CLI-BACKEND* to adopt. Returns the backend."
  (setf *cli-backend* (make-adopt-backend)))

(defun %option-key (name key)
  (or key (intern (string-upcase (string name)) :keyword)))

(defun %adopt-reduce (kind)
  (case kind
    ((:flag :boolean/true) (lambda (old) (declare (ignore old)) t))
    (:counter (lambda (old) (1+ (or old 0))))
    ((:list) #'adopt:collect)
    (otherwise #'adopt:last)))

(defun %choice-key (choices)
  "Adopt :key for :choice / :enum: the value (or the :enum alist value);
anything else is a CLI-PARSE-ERROR."
  (lambda (string)
    (let ((hit (find string choices
                     :key (lambda (c) (if (consp c) (car c) c))
                     :test #'string=)))
      (cond ((null hit)
             (error 'cli-parse-error
                    :message (format nil "~s is not one of ~{~a~^, ~}" string
                                     (mapcar (lambda (c) (if (consp c) (car c) c))
                                             choices))))
            ((consp hit) (cdr hit))
            (t hit)))))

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

(defmethod backend-make-option ((backend adopt-backend)
                                &key name short long kind default required env help key
                                  choices complete)
  (let* ((k (%option-key name key))
         (long-name (or long (when name (string-downcase (string name)))))
         (takes (option-takes-value-p kind))
         (key-fn (cond ((not takes) #'identity)
                       ((eq kind :integer) #'parse-integer)
                       ((and choices (member kind '(:choice :enum)))
                        (%choice-key choices))
                       (t #'identity)))
         (native
           (multiple-value-bind (reduce finally)
               (if env
                   (%env-wrap (%adopt-reduce kind) env kind key-fn default)
                   (values (%adopt-reduce kind) #'identity))
             (apply #'adopt:make-option
                    k
                    :help (option-help-text help required)
                    :result-key k
                    :reduce reduce
                    :finally finally
                    (append
                     (when short (list :short short))
                     (when long-name (list :long long-name))
                     (when takes (list :parameter "VALUE" :key key-fn))
                     (cond (env (list :initial-value +unset+))
                           (default (list :initial-value default))))))))
    (make-instance 'cli-option
                   :name name
                   :short short
                   :long long-name
                   :kind kind
                   :default default
                   :required required
                   :env env
                   :help (or help "")
                   :key k
                   :choices choices
                   :complete complete
                   :backend native)))

(defmethod backend-make-command ((backend adopt-backend)
                                 &key name description version options subcommands handler
                                   arguments)
  (when subcommands
    (error 'cli-usage-error
           :message "cli-backend-adopt does not support subcommands — use clingon"))
  (let* ((cmd (make-instance 'cli-command
                             :name name
                             :description (or description "")
                             :version version
                             :options options
                             :subcommands nil
                             :handler handler
                             :arguments arguments))
         (iface (adopt:make-interface
                 :name (string name)
                 :summary (or description "")
                 :usage "[options]"
                 :help (or description "")
                 :contents (mapcar #'cli-option-backend options))))
    (setf (cli-command-backend cmd) iface)
    cmd))

(defmethod backend-parse ((backend adopt-backend) (command cli-command) argv)
  ;; adopt:parse-options → (values free-args results-hash) — opposite of our DX.
  (multiple-value-bind (free results)
      (with-parse-errors (adopt:parse-options (cli-command-backend command) argv))
    (let ((opts (loop for k being the hash-keys of results using (hash-value v)
                      nconc (list k v))))
      (check-required-options (cli-command-options command) opts)
      (values opts free))))

(defmethod backend-run ((backend adopt-backend) (command cli-command) argv)
  (multiple-value-bind (opts free)
      (backend-parse backend command argv)
    (let ((handler (cli-command-handler command)))
      (if handler
          (funcall handler opts free)
          (values opts free)))))

(defmethod backend-format-usage ((backend adopt-backend) (command cli-command)
                                 &key (stream *standard-output*) styles)
  (adopt:print-help (cli-command-backend command) :stream stream)
  (terpri stream)
  (format stream "~&Option dialects: --long / -s")
  (when (member :powershell (resolve-option-styles styles))
    (format stream "; -Long (PowerShell)"))
  (when (member :cmd (resolve-option-styles styles))
    (format stream "; /Long (CMD)"))
  (terpri stream))
