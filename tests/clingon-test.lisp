(in-package #:cli-protocol/tests)

(defun %greet-app ()
  (cli-backend-clingon:use-clingon-backend)
  (let* ((count (make-option :name "count" :short #\c :long "count"
                             :kind :integer :default 1 :help "times" :key :count))
         (greet (make-command
                 :name "greet"
                 :description "greet someone"
                 :options (list count)
                 :handler (lambda (opts free)
                            (list :count (get-option opts :count)
                                  :args free))))
         (top (make-command
               :name "demo"
               :description "demo app"
               :version "0.1.0"
               :subcommands (list greet)
               :handler (lambda (opts free)
                          (declare (ignore opts))
                          (list :top free)))))
    top))

(deftest clingon-posix-parse
  (let ((app (%greet-app)))
    (multiple-value-bind (opts free)
        (parse app '("greet" "--count" "2" "ada") :styles '(:posix))
      (ok (eql 2 (get-option opts :count)))
      (ok (equal '("ada") free)))))

;;; #42: the third value of PARSE.

(defun %remote-app ()
  "tool [-v] {serve [--port N] | remote {add | list}}, ADD named by a symbol."
  (flet ((command (name &rest args) (apply #'make-command :name name args)))
    (command "tool"
             :options (list (make-option :name "verbose" :short #\v :kind :flag)
                            (make-option :name "env" :kind :string))
             :subcommands (list (command "serve"
                                         :options (list (make-option :name "port" :kind :integer)))
                                (command "remote"
                                         :subcommands (list (command 'add) (command "list")))))))

(deftest-parametrize parse-reports-the-matched-subcommand
    ((argv path free)
     (() () ())
     ('("-v") () ())
     ('("serve") '("serve") ())
     ('("-v" "serve" "--port" "1") '("serve") ())
     ('("--env" "remote" "serve") '("serve") ())
     ('("serve" "remote") '("serve") '("remote"))
     ('("remote") '("remote") ())
     ('("remote" "list" "x") '("remote" "list") '("x"))
     ('("remote" "ADD" "x") '("remote" "ADD") '("x"))
     ('("remote" "list" "--help") '("remote" "list") ())
     ('("nosuch") () '("nosuch")))
  (multiple-value-bind (options got-free got-path) (parse (%remote-app) argv)
    (declare (ignore options))
    (ok (equal path got-path))
    (ok (equal free got-free))))

(deftest clingon-powershell-run
  (let ((app (%greet-app)))
    (ok (equal '(:count 2 :args ("ada"))
               (run app :argv '("greet" "-Count" "2" "ada")
                    :styles '(:posix :powershell))))))

(deftest clingon-cmd-run
  (let ((app (%greet-app)))
    (ok (equal '(:count 2 :args ("ada"))
               (run app :argv '("greet" "/Count:2" "ada")
                    :styles '(:posix :powershell :cmd))))))

(defun %quiet-parse (app argv)
  "PARSE APP with ARGV → (values opts free printed-text)."
  (let* ((out (make-string-output-stream))
         (vals (multiple-value-list
                (let ((*standard-output* out))
                  (parse app argv :styles '(:posix))))))
    (values (first vals) (second vals) (get-output-stream-string out))))

(deftest clingon-builtin-help-version-parse
  (let ((app (%greet-app)))
    (testing "--help on a subcommand → :help t, nothing printed, no exit"
      (multiple-value-bind (opts free printed) (%quiet-parse app '("greet" "--help"))
        (ok (eq t (get-option opts :help)))
        (ok (null (get-option opts :version)))
        (ok (null free))
        (ok (equal "" printed))))
    (testing "--help on the top command before a subcommand"
      (multiple-value-bind (opts) (%quiet-parse app '("--help" "greet" "ada"))
        (ok (eq t (get-option opts :help)))))
    (testing "--version → :version t"
      (multiple-value-bind (opts free printed) (%quiet-parse app '("--version"))
        (declare (ignore free))
        (ok (eq t (get-option opts :version)))
        (ok (equal "" printed))))
    (testing "neither given → no keys"
      (let ((opts (%quiet-parse app '("greet" "--count" "3"))))
        (ok (eql 3 (get-option opts :count)))
        (ok (eq :none (get-option opts :help :none)))
        (ok (eq :none (get-option opts :version :none)))))))

(deftest clingon-builtin-help-version-run
  (let ((app (%greet-app)))
    (testing "run --help prints usage and signals cli-help-requested (code 0)"
      (let* ((out (make-string-output-stream))
             (c (handler-case (let ((*standard-output* out))
                                (run app :argv '("greet" "--help") :styles '(:posix))
                                nil)
                  (cli-help-requested (e) e))))
        (ok c)
        (ok (typep c 'cli-exit))
        (ok (eql 0 (cli-exit-code c)))
        (ok (search "greet" (cli-exit-command-name c)))
        (ok (search "count" (get-output-stream-string out)))))
    (testing "run --version prints the version and signals cli-version-requested"
      (let* ((out (make-string-output-stream))
             (c (handler-case (let ((*standard-output* out))
                                (run app :argv '("--version") :styles '(:posix))
                                nil)
                  (cli-version-requested (e) e))))
        (ok c)
        (ok (search "0.1.0" (get-output-stream-string out)))))))


(deftest explicit-backend-argument
  (let* ((backend (cli-backend-clingon:make-clingon-backend))
         (opt (make-option :backend backend :name "x" :long "x" :kind :string :key :x))
         (cmd (make-command :backend backend :name "app" :options (list opt)
                            :handler (lambda (opts free) (declare (ignore free))
                                       (get-option opts :x)))))
    (ok (typep opt 'cli-option))
    (ok (equal "v" (get-option (parse cmd '("--x" "v") :styles '(:posix)
                                      :backend backend)
                               :x)))))
