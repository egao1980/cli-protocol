(in-package #:cli-protocol/tests)

;;; One contract, every backend.

(defun %backend (name)
  (ecase name
    (:clingon (cli-backend-clingon:make-clingon-backend))
    (:adopt (cli-backend-adopt:make-adopt-backend))))

(defmacro with-env ((name value) &body body)
  "Run BODY with environment variable NAME set to VALUE (\"\" reads as unset)."
  (let ((old (gensym "OLD")))
    `(let ((,old (uiop:getenv ,name)))
       (setf (uiop:getenv ,name) ,value)
       (unwind-protect (progn ,@body)
         (setf (uiop:getenv ,name) (or ,old ""))))))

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
