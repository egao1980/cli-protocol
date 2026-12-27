(in-package #:cli-protocol/tests)

;;; One contract, every backend.

(defun %backend (name)
  (ecase name
    (:clingon (cli-backend-clingon:make-clingon-backend))
    (:adopt (cli-backend-adopt:make-adopt-backend))))

(defmacro with-env ((name value) &body body)
  "Run BODY with environment variable NAME set to VALUE (\"\" reads as unset).
Skips on ABCL."
  (let ((old (gensym "OLD")))
    `(if (uiop:featurep :abcl)
         (skip "a JVM cannot change its environment variables")
         (let ((,old (uiop:getenv ,name)))
           (setf (uiop:getenv ,name) ,value)
           (unwind-protect (progn ,@body)
             (setf (uiop:getenv ,name) (or ,old "")))))))

(defun %parse-with (backend options argv)
  "PARSE a one-level command with OPTIONS on BACKEND → options plist."
  (let ((cmd (make-command :name "x" :backend backend
                           :options (mapcar (lambda (o)
                                              (apply #'make-option :backend backend o))
                                            options))))
    (values (parse cmd argv :backend backend))))

(deftest env-boolean-rule
  (dolist (s '(nil "" "0" "false" "FALSE" "no" "Off" " 0 "))
    (ok (null (stack-cli:env-boolean s)) (format nil "~s is false" s)))
  (dolist (s '("1" "true" "yes" "on" "anything"))
    (ok (eq t (stack-cli:env-boolean s)) (format nil "~s is true" s))))

(deftest-parametrize env-flag-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let ((backend (%backend name))
        (spec '((:name "verbose" :long "verbose" :kind :flag :env "CLI_PROTOCOL_TEST_FLAG"))))
    (loop for (value expected) in '(("0" nil) ("false" nil) ("no" nil) ("off" nil)
                                    ("" nil) ("1" t) ("yes" t) ("true" t))
          do (with-env ("CLI_PROTOCOL_TEST_FLAG" value)
               (ok (eq expected (getf (%parse-with backend spec '()) :verbose))
                   (format nil "~a env ~s → ~a" name value expected))))
    (with-env ("CLI_PROTOCOL_TEST_FLAG" "0")
      (ok (eq t (getf (%parse-with backend spec '("--verbose")) :verbose))
          "argv wins over env"))))

(deftest-parametrize env-value-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let ((backend (%backend name))
        (spec '((:name "out" :long "out" :kind :string :env "CLI_PROTOCOL_TEST_OUT"
                 :default "d"))))
    (with-env ("CLI_PROTOCOL_TEST_OUT" "from-env")
      (ok (equal "from-env" (getf (%parse-with backend spec '()) :out)))
      (ok (equal "cli" (getf (%parse-with backend spec '("--out" "cli")) :out))))
    (with-env ("CLI_PROTOCOL_TEST_OUT" "")
      (ok (equal "d" (getf (%parse-with backend spec '()) :out))))))

(deftest-parametrize handler-errors-pass-through
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let* ((backend (%backend name))
         (cmd (make-command :name "x" :backend backend
                            :options (list (make-option :backend backend :name "v"
                                                        :long "v" :kind :flag))
                            :handler (lambda (o f)
                                       (declare (ignore o f))
                                       (error 'file-error :pathname "nope")))))
    (ok (eq :ok (handler-case (run cmd :argv '() :backend backend)
                  (stack-cli:cli-parse-error () :wrapped)
                  (file-error () :ok)))
        "handler's file-error reaches the caller")
    (let ((e (handler-case (run cmd :argv '("--nope") :backend backend)
               (stack-cli:cli-parse-error (e) e))))
      (ok (typep e 'stack-cli:cli-parse-error) "unknown option is a cli-parse-error")
      (ok (typep (stack-cli:cli-parse-error-cause e) 'error) "cause is the backend's condition"))
    (let ((e (handler-case (parse cmd '("--nope") :backend backend)
               (stack-cli:cli-parse-error (e) e))))
      (ok (typep (stack-cli:cli-parse-error-cause e) 'error) "parse keeps the cause too"))))

(deftest-parametrize required-option-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let* ((backend (%backend name))
         (spec '((:name "out" :long "out" :kind :string :required t
                  :env "CLI_PROTOCOL_TEST_REQ"))))
    (with-env ("CLI_PROTOCOL_TEST_REQ" "")
      (let ((e (handler-case (%parse-with backend spec '())
                 (stack-cli:cli-missing-option (e) e))))
        (ok (typep e 'stack-cli:cli-parse-error) "missing → cli-parse-error")
        (ok (equal "out" (stack-cli:cli-option-long (stack-cli:cli-missing-option-option e)))
            "condition names the option"))
      (ok (equal "f" (getf (%parse-with backend spec '("--out" "f")) :out)) "given")
      (let ((cmd (make-command :name "x" :backend backend
                               :options (list (apply #'make-option :backend backend (first spec)))
                               :handler (lambda (o f) (declare (ignore f)) (getf o :out)))))
        (ok (signals (run cmd :argv '() :backend backend) 'stack-cli:cli-missing-option)
            "run checks too")))
    (with-env ("CLI_PROTOCOL_TEST_REQ" "e")
      (ok (equal "e" (getf (%parse-with backend spec '()) :out)) "from env"))
    (ok (equal "d" (getf (%parse-with backend '((:name "out" :long "out" :kind :string
                                                 :required t :default "d"))
                                      '())
                         :out))
        "from default")))

(deftest required-help-skips-check
  (let ((backend (%backend :clingon)))
    (ok (getf (let ((*standard-output* (make-broadcast-stream)))
                (parse (make-command :name "x" :backend backend
                                     :options (list (make-option :backend backend
                                                                 :name "out" :long "out"
                                                                 :kind :string :required t)))
                       '("--help") :backend backend))
              :help)
        "--help skips the required check")
    (ok (search "(required)"
                (with-output-to-string (s)
                  (stack-cli:format-usage
                   (make-command :name "x" :backend backend
                                 :options (list (make-option :backend backend :name "out"
                                                             :long "out" :kind :string
                                                             :required t)))
                   :stream s :backend backend))))))

(defun %contract-app (backend &key (handler (lambda (o f) (declare (ignore f)) o)))
  (make-command :name "app" :version "1.2.3" :backend backend
                :options (mapcar (lambda (o) (apply #'make-option :backend backend o))
                                 '((:name "flag" :long "flag" :kind :flag)
                                   (:name "bool" :long "bool" :kind :boolean)
                                   (:name "yes" :long "yes" :kind :boolean/true)
                                   (:name "no" :long "no" :kind :boolean/false
                                    :default t)
                                   (:name "n" :long "n" :kind :integer)
                                   (:name "count" :long "count" :kind :counter)
                                   (:name "tag" :long "tag" :kind :list)
                                   (:name "color" :long "color" :kind :choice
                                    :choices ("red" "blue"))
                                   (:name "s" :long "s" :kind :string)))
                :handler handler))

(defun %run-quiet (cmd argv backend)
  "RUN → (values result-or-condition printed-text)."
  (let* ((out (make-string-output-stream))
         (r (handler-case (let ((*standard-output* out))
                            (run cmd :argv argv :backend backend :styles '(:posix)))
              ((or stack-cli:cli-error stack-cli:cli-exit) (e) e))))
    (values r (get-output-stream-string out))))

(deftest-parametrize backend-contract
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let* ((backend (%backend name))
         (app (%contract-app backend)))
    (testing "--help prints usage and signals cli-help-requested"
      (multiple-value-bind (c text) (%run-quiet app '("--help") backend)
        (ok (typep c 'cli-help-requested))
        (ok (eql 0 (cli-exit-code c)))
        (ok (search "--color" text))))
    (testing "--version prints the version"
      (multiple-value-bind (c text) (%run-quiet app '("--version") backend)
        (ok (typep c 'cli-version-requested))
        (ok (search "1.2.3" text))))
    (testing "parse reports :help only when given"
      (let ((o (parse app '() :backend backend)))
        (ok (not (loop for k in o by #'cddr thereis (member k '(:help :version)))))))
    (testing "no handler is a cli-usage-error"
      (ok (typep (%run-quiet (%contract-app backend :handler nil) '() backend)
                 'stack-cli:cli-usage-error)))
    (testing "kinds"
      (let ((o (run app :backend backend :styles '(:posix)
                        :argv '("--flag" "--bool" "false" "--yes" "--no" "--n" "7"
                                "--count" "--count" "--tag" "a" "--tag" "b"
                                "--color" "blue" "--s" "x"))))
        (ok (eq t (getf o :flag)))
        (ok (null (getf o :bool)) "--bool false is NIL")
        (ok (eq t (getf o :yes)))
        (ok (null (getf o :no)) ":boolean/false given sets NIL")
        (ok (eql 7 (getf o :n)))
        (ok (eql 2 (getf o :count)))
        (ok (equal '("a" "b") (getf o :tag)))
        (ok (equal "blue" (getf o :color)))
        (ok (equal "x" (getf o :s))))
      (let ((o (run app :backend backend :styles '(:posix) :argv '("--bool" "true"))))
        (ok (eq t (getf o :bool)))
        (ok (eq t (getf o :no)) ":boolean/false default T when absent"))
      (ok (typep (%run-quiet app '("--color" "green") backend) 'stack-cli:cli-parse-error)
          "bad choice is a cli-parse-error"))))

(deftest clingon-subcommand-sees-parent-options
  (let* ((backend (%backend :clingon))
         (mk (lambda (&rest o) (apply #'make-option :backend backend o)))
         (seen nil)
         (app (make-command
               :name "app" :backend backend
               :options (list (funcall mk :name "verbose" :long "verbose" :kind :flag))
               :subcommands
               (list (make-command :name "sub" :backend backend
                                   :options (list (funcall mk :name "x" :long "x"
                                                              :kind :string))
                                   :handler (lambda (o f) (declare (ignore f))
                                              (setf seen o)))
                     (make-command :name "other" :backend backend
                                   :options (list (funcall mk :name "y" :long "y"
                                                              :kind :string))
                                   :handler (lambda (o f) (declare (ignore o f)))))))
         (argv '("--verbose" "sub" "--x" "1")))
    (run app :argv argv :backend backend :styles '(:posix))
    (let ((parsed (parse app argv :backend backend :styles '(:posix))))
      (ok (eq t (getf seen :verbose)) "sub handler sees the parent's --verbose")
      (ok (eq t (getf parsed :verbose)) "parse agrees")
      (ok (equal "1" (getf seen :x)))
      (ok (equal seen parsed) "run and parse give the same plist")
      (ok (eq :absent (getf parsed :y :absent)) "sibling options are absent"))))

;;; Option kinds: one table in the protocol (#24).

(defparameter *all-kinds*
  '(:string :integer :boolean :choice :enum :list
    :flag :boolean/true :boolean/false :counter))

(deftest option-kind-table
  (ok (every (lambda (k) (typep k 'cli-protocol:option-kind)) *all-kinds*))
  (ng (typep :integr 'cli-protocol:option-kind))
  (ng (typep nil 'cli-protocol:option-kind))
  (ok (equal '(:list :counter)
             (remove-if-not #'cli-protocol:option-repeatable-p *all-kinds*)))
  (ok (equal '(:string :integer :boolean :choice :enum :list)
             (remove-if-not #'cli-protocol:option-takes-value-p *all-kinds*)))
  (let ((opt (make-option :name "n" :kind :list :backend (%backend :adopt))))
    (ok (cli-protocol:option-takes-value-p opt))
    (ok (cli-protocol:option-repeatable-p opt)))
  (ok (eq :string (cli-protocol:cli-option-kind
                   (make-option :name "n" :backend (%backend :clingon))))))

(deftest-parametrize unknown-kind-signals-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (ok (signals (make-option :name "n" :kind :integr :backend (%backend name))
               'type-error)))

(deftest-parametrize kind-takes-value-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let ((backend (%backend name)))
    (dolist (kind *all-kinds*)
      (testing (string kind)
        (let* ((opt (make-option :backend backend :name "o" :long "o" :kind kind
                                 :choices (case kind
                                            (:choice '("1" "2"))
                                            (:enum '(("1" . :one))))))
               (cmd (make-command :name "x" :backend backend :options (list opt)))
               (free (nth-value 1 (parse cmd '("--o" "1") :backend backend))))
          (ok (eq (null free) (cli-protocol:option-takes-value-p kind))))))))

(deftest-parametrize print-object-shows-name
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let* ((backend (%backend name))
         (opt (make-option :backend backend :name "out" :kind :integer))
         (cmd (make-command :backend backend :name "tool" :options (list opt))))
    (ok (search "out" (princ-to-string opt)))
    (ok (search "INTEGER" (princ-to-string opt)))
    (ok (search "tool" (princ-to-string cmd)))
    (ok (eql 7 (get-option (parse cmd '("--out" "7") :backend backend) :out)))
    (ok (eq :d (get-option '() :out :d)))))

;;; Conditions (#25).

(deftest cli-exit-is-not-an-error
  (ok (not (subtypep 'cli-exit 'error)))
  (ok (subtypep 'cli-exit 'serious-condition))
  (let ((app (%contract-app (%backend :clingon))))
    (ok (typep (handler-case
                   (handler-case (let ((*standard-output* (make-broadcast-stream)))
                                   (run app :argv '("--help") :backend (%backend :clingon)))
                     (error () :caught-as-error))
                 (cli-exit (e) e))
               'cli-help-requested))))

(deftest no-backend-use-value
  (let ((cli-protocol:*cli-backend* nil))
    (let ((c (handler-case (make-option :name "n") (error (e) e))))
      (ok (typep c 'cli-protocol:cli-no-backend))
      (ok (typep c 'cli-protocol:cli-usage-error))
      (ok (search "backend" (princ-to-string c))))
    (let ((opt (handler-bind ((cli-protocol:cli-no-backend
                                (lambda (c) (declare (ignore c))
                                  (use-value (%backend :adopt)))))
                 (make-option :name "n" :kind :integer))))
      (ok (typep opt 'cli-option))
      (ok (eq :integer (cli-protocol:cli-option-kind opt))))))

(deftest unknown-style-slots
  (let ((c (handler-case (normalize-argv '("-x") :styles :dos)
             (error (e) e))))
    (ok (typep c 'cli-protocol:cli-unknown-style))
    (ok (typep c 'cli-protocol:cli-usage-error))
    (ok (eq :dos (cli-protocol:cli-unknown-style-styles c)))))

(deftest-parametrize typed-conditions-per-backend
    ((name) :ids ("clingon" "adopt")
     (:clingon)
     (:adopt))
  (let* ((backend (%backend name))
         (app (%contract-app backend)))
    (testing "no handler carries the command"
      (let ((c (%run-quiet (%contract-app backend :handler nil) '() backend)))
        (ok (typep c 'cli-protocol:cli-no-handler))
        (ok (typep c 'cli-protocol:cli-usage-error))
        (ok (equal "app" (cli-protocol:cli-no-handler-command c)))))
    (testing "invalid choice carries value, choices and option"
      (let ((c (%run-quiet app '("--color" "green") backend)))
        (ok (typep c 'cli-protocol:cli-invalid-choice))
        (ok (typep c 'stack-cli:cli-parse-error))
        (ok (equal "green" (cli-protocol:cli-invalid-choice-value c)))
        (ok (equal '("red" "blue") (cli-protocol:cli-invalid-choice-choices c)))
        (ok (equal "color" (cli-protocol:cli-option-long
                            (cli-protocol:cli-invalid-choice-option c))))))
    (testing "use-value replaces an invalid choice"
      (let ((o (handler-bind ((cli-protocol:cli-invalid-choice
                                (lambda (c) (declare (ignore c)) (use-value "red"))))
                 (parse app '("--color" "green") :backend backend))))
        (ok (equal "red" (getf o :color)))))
    (testing "an unknown option keeps the backend condition as cause"
      (let ((c (%run-quiet app '("--nope") backend)))
        (ok (typep c 'stack-cli:cli-parse-error))
        (ok (typep (cli-protocol:cli-parse-error-cause c) 'condition))
        (ok (not (typep (cli-protocol:cli-parse-error-cause c) 'cli-protocol:cli-error)))))))

;;; A backend defines only the native payloads (#23).

(defclass toy-backend (cli-protocol:cli-backend) ())

(defmethod cli-protocol:backend-native-option ((b toy-backend) option)
  (list :toy-option (cli-protocol:cli-option-key option)))

(defmethod cli-protocol:backend-native-command ((b toy-backend) command)
  (list :toy-command (cli-protocol:cli-command-name command)
        (mapcar #'cli-protocol:cli-option-backend
                (cli-protocol:cli-command-options command))))

(defmethod cli-protocol:backend-format-usage ((b toy-backend) command &key stream styles)
  (declare (ignore styles))
  (format stream "toy usage for ~a~%" (cli-protocol:cli-command-name command)))

(deftest toy-backend-gets-full-objects
  (let* ((b (make-instance 'toy-backend))
         (opt (make-option :backend b :name "Out-Dir" :short #\o :kind :string))
         (cmd (make-command :backend b :name "tool" :options (list opt))))
    (ok (eq :out-dir (cli-protocol:cli-option-key opt)))
    (ok (equal "out-dir" (cli-protocol:cli-option-long opt)))
    (ok (equal "" (cli-protocol:cli-option-help opt)))
    (ok (eq :string (cli-protocol:cli-option-kind opt)))
    (ok (equal '(:toy-option :out-dir) (cli-protocol:cli-option-backend opt)))
    (ok (equal "" (cli-protocol:cli-command-description cmd)))
    (ok (equal '(:toy-command "tool" ((:toy-option :out-dir)))
               (cli-protocol:cli-command-backend cmd)))
    (let ((text (with-output-to-string (s)
                  (cli-protocol:format-usage cmd :stream s :backend b
                                                 :styles '(:posix :cmd)))))
      (ok (search "toy usage for tool" text))
      (ok (search "Option dialects: --long / -s; /Long (CMD)" text)))))
