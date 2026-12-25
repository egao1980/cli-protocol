(in-package #:cli-protocol/tests)

;;; The neutral completion model, exported so a writer outside this system can
;;; add a shell (#27). Sealed contract: see .team-solve/task.md.

(defun %model-app ()
  (let ((b (cli-backend-clingon:make-clingon-backend)))
    (flet ((opt (&rest keys) (apply #'make-option :backend b keys)))
      (make-command
       :name "tool" :version "1.0" :backend b
       :options (list (opt :name "verbose" :short #\v :kind :counter
                           :help (format nil "More output~%second line")))
       :subcommands
       (list (make-command :name "build" :backend b :arguments :file
                           :options (list (opt :name "format" :short #\f :kind :choice
                                               :choices '("json" ("yaml" . :yaml)))
                                          (opt :name "out" :complete :directory)
                                          (opt :name "tag" :kind :list)))
             (make-command :name "sync" :backend b :arguments '("origin" "backup")))))))

(defun %entry-plist (e)
  (list :names (cli-protocol:completion-entry-names e)
        :label (cli-protocol:completion-entry-label e)
        :help (cli-protocol:completion-entry-help e)
        :value (cli-protocol:completion-entry-value e)
        :choices (cli-protocol:completion-entry-choices e)
        :repeat (cli-protocol:completion-entry-repeat-p e)))

(defparameter *help-entry*
  '(:names ("--help") :label "help" :help "Show usage and exit"
    :value :flag :choices nil :repeat nil))

(deftest completion-nodes-paths-and-commands
  (let* ((app (%model-app))
         (nodes (cli-protocol:completion-nodes app "tl")))
    (ok (every (lambda (n) (typep n 'cli-protocol:completion-node)) nodes))
    (ok (equal '("tl" "tl build" "tl sync")
               (mapcar #'cli-protocol:completion-node-path nodes)))
    (ok (equal '("tool" "build" "sync")
               (mapcar (lambda (n) (cli-protocol:cli-command-name
                                    (cli-protocol:completion-node-command n)))
                       nodes)))
    (ok (eq app (cli-protocol:completion-node-command (first nodes))))
    (ok (equal '(:command :file :choice)
               (mapcar #'cli-protocol:completion-node-argument-kind nodes)))
    (ok (equal '(nil nil ("origin" "backup"))
               (mapcar #'cli-protocol:completion-node-argument-choices nodes)))
    (testing "PROG-NAME defaults to the command name"
      (ok (equal '("tool" "tool build" "tool sync")
                 (mapcar #'cli-protocol:completion-node-path
                         (cli-protocol:completion-nodes app)))))))

(deftest completion-entries-readers
  (let* ((nodes (cli-protocol:completion-nodes (%model-app) "tl"))
         (root (mapcar #'%entry-plist (cli-protocol:completion-node-entries (first nodes))))
         (build (mapcar #'%entry-plist (cli-protocol:completion-node-entries (second nodes))))
         (sync (mapcar #'%entry-plist (cli-protocol:completion-node-entries (third nodes)))))
    (ok (every (lambda (e) (typep e 'cli-protocol:completion-entry))
               (cli-protocol:completion-node-entries (first nodes))))
    (testing "declared options, then --help, then --version when versioned"
      (ok (equal (list '(:names ("--verbose" "-v") :label "verbose" :help "More output"
                         :value :flag :choices nil :repeat t)
                       *help-entry*
                       '(:names ("--version") :label "version"
                         :help "Show the version and exit"
                         :value :flag :choices nil :repeat nil))
                 root)))
    (testing "value kinds, choice strings, repeat"
      (ok (equal (list '(:names ("--format" "-f") :label "format" :help ""
                         :value :choice :choices ("json" "yaml") :repeat nil)
                       '(:names ("--out") :label "out" :help ""
                         :value :directory :choices nil :repeat nil)
                       '(:names ("--tag") :label "tag" :help ""
                         :value :any :choices nil :repeat t)
                       *help-entry*)
                 build)))
    (ok (equal (list *help-entry*) sync))))

;;; A shell defined from outside with the exports only.

(defmethod cli-protocol:write-completion ((shell (eql :lines)) command stream &key prog-name)
  (dolist (node (cli-protocol:completion-nodes command prog-name))
    (format stream "~a [~(~a~)]~{ ~a~}~%"
            (cli-protocol:completion-node-path node)
            (cli-protocol:completion-node-argument-kind node)
            (loop for e in (cli-protocol:completion-node-entries node)
                  append (cli-protocol:completion-entry-names e)))))

(defparameter *lines-script*
  (format nil "tool [command] --verbose -v --help --version~%~
               tool build [file] --format -f --out --tag --help~%~
               tool sync [choice] --help~%"))

(deftest completion-shell-registry
  (testing "built-in shells, in order"
    (ok (equal '(:bash :zsh :fish :powershell)
               (subseq (cli-protocol:completion-shells) 0 4))))
  (testing "built-in aliases resolve"
    (let ((app (%model-app)))
      (dolist (alias '(:pwsh "ps" "PS1"))
        (ok (equal (cli-protocol:emit-completion app :powershell)
                   (cli-protocol:emit-completion app alias))
            (string alias)))))
  (testing "register-completion-shell adds a name and its aliases"
    (ok (eq :lines (cli-protocol:register-completion-shell :lines :aliases '(:ln))))
    (ok (member :lines (cli-protocol:completion-shells)))
    (ok (= 1 (count :lines (cli-protocol:completion-shells))))
    (ok (not (member :ln (cli-protocol:completion-shells))) "aliases are not listed")
    (let ((app (%model-app)))
      (ok (equal *lines-script* (cli-protocol:emit-completion app :lines)))
      (ok (equal *lines-script* (cli-protocol:emit-completion app "ln")))
      (ok (equal *lines-script* (cli-protocol:emit-completion app "Lines")))))
  (testing "registering again keeps one entry and its place"
    (let ((before (position :lines (cli-protocol:completion-shells))))
      (cli-protocol:register-completion-shell :lines :aliases '(:lst))
      (ok (eql before (position :lines (cli-protocol:completion-shells))))
      (ok (= 1 (count :lines (cli-protocol:completion-shells))))
      (ok (equal *lines-script* (cli-protocol:emit-completion (%model-app) "lst")))))
  (testing "the unknown-shell error lists the registered shells"
    (let ((c (handler-case (cli-protocol:emit-completion (%model-app) :tcsh)
               (cli-protocol:cli-usage-error (e) e))))
      (ok (typep c 'cli-protocol:cli-usage-error))
      (ok (search "lines" (princ-to-string c))))))
