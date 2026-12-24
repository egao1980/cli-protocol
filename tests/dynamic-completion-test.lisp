;;; Dynamic completion (#17): contract tests, written before the code.
;;; complete-words is the neutral core; run answers the scripts' callback.

(in-package #:cli-protocol/tests)

(defun %items (command words)
  "COMPLETE-WORDS → sorted (type value) string pairs, Click's shape."
  (%items-sort (mapcar (lambda (item)
                         (list (string-downcase (symbol-name (first item))) (second item)))
                       (stack-cli:complete-words command words))))

(defun %click-items (case)
  (%items-sort (copy-list (getf case :items))))

(defun %items-sort (items)
  (sort items (lambda (a b)
                (or (string< (first a) (first b))
                    (and (string= (first a) (first b))
                         (string< (second a) (second b)))))))

(deftest complete-words-click-parity
  ;; Same tree as Click (tests/completion/click_reference.py), all 23 cases,
  ;; options already given hidden unless :list / :counter.
  (let ((app (%completion-app))
        (agree 0))
    (dolist (case *click-cases*)
      (let ((got (%items app (getf case :words))))
        (when (equal got (%click-items case)) (incf agree))
        (ok (equal (%click-items case) got)
            (format nil "~{~a~^ ~}| → ~s" (getf case :words) got))))
    (format t "~&  complete-words vs Click: ~d of ~d agree~%" agree (length *click-cases*))))

(deftest complete-words-item-shape
  ;; Each item is (kind value help): kind :plain / :file / :dir, help a string or NIL.
  (let* ((app (%completion-app))
         (items (stack-cli:complete-words app '("demo" "gr"))))
    (ok (equal '((:plain "greet" "Greet someone")) items)
        "subcommand help is its description's first line")
    (ok (equal '((:file "" nil)) (stack-cli:complete-words app '("demo" "--config" "")))
        "file values: one (:file \"\" nil) item, the shell lists paths")))

(defvar *seen-incomplete* nil)

(defun %dynamic-app ()
  (setf *seen-incomplete* nil)
  (let ((backend (cli-backend-clingon:make-clingon-backend)))
    (make-command
     :name "dyn" :backend backend :handler (lambda (o f) (list o f))
     :options (list (make-option :backend backend :name "branch" :long "branch"
                                 :help "Branch"
                                 :complete (lambda (incomplete)
                                             (push incomplete *seen-incomplete*)
                                             '("alpha" "beta" "alpine"))))
     :arguments (lambda (incomplete)
                  (declare (ignore incomplete))
                  '(("origin" . "fetch here") ("upstream" . "the source") "other")))))

(deftest complete-words-option-callback
  (let ((app (%dynamic-app)))
    (ok (equal '((:plain "alpha" nil) (:plain "alpine" nil))
               (stack-cli:complete-words app '("dyn" "--branch" "al")))
        "callback values, filtered by the incomplete word, in the callback's order")
    (ok (equal '("al") *seen-incomplete*) "callback gets the incomplete word")
    (ok (equal '((:plain "alpha" nil) (:plain "beta" nil) (:plain "alpine" nil))
               (stack-cli:complete-words app '("dyn" "--branch" ""))))))

(deftest complete-words-argument-callback
  (let ((app (%dynamic-app)))
    (ok (equal '((:plain "origin" "fetch here") (:plain "other" nil))
               (stack-cli:complete-words app '("dyn" "o")))
        "(value . help) conses carry help; bare strings have none")
    (ok (equal '((:plain "upstream" "the source"))
               (stack-cli:complete-words app '("dyn" "--branch" "x" "u"))))))

(deftest complete-words-callback-error
  ;; A failing callback must not kill the shell's TAB: no items, and the error
  ;; is a CLI-COMPLETION-ERROR (a CLI-ERROR) with the original as its cause
  ;; when signalled, with a CONTINUE restart that returns no items.
  (let* ((backend (cli-backend-clingon:make-clingon-backend))
         (app (make-command
               :name "bad" :backend backend :handler (lambda (o f) (list o f))
               :arguments (lambda (incomplete)
                            (declare (ignore incomplete))
                            (error "boom")))))
    (ok (null (handler-bind ((stack-cli:cli-completion-error #'continue))
                (stack-cli:complete-words app '("bad" "")))))
    (let ((c (handler-case (stack-cli:complete-words app '("bad" ""))
               (stack-cli:cli-completion-error (e) e))))
      (ok (typep c 'stack-cli:cli-error))
      (ok (typep (stack-cli:cli-completion-error-cause c) 'simple-error)))))

(deftest run-answers-completion-callback
  ;; _<PROG>_COMPLETE=<shell> (PROG upcased, - → _), COMP_WORDS = the command line,
  ;; COMP_CWORD = index of the word being completed: RUN prints one line per
  ;; item, KIND<TAB>VALUE<TAB>HELP (kind plain / file / dir, help may be empty),
  ;; does not call the handler, and signals CLI-COMPLETION-REQUESTED (a CLI-EXIT, code 0).
  (let* ((called nil)
         (backend (cli-backend-clingon:make-clingon-backend))
         (app (make-command
               :name "my-app" :backend backend
               :handler (lambda (o f) (declare (ignore o f)) (setf called t))
               :arguments (lambda (incomplete)
                            (declare (ignore incomplete))
                            '(("origin" . "fetch here") "other"))))
         (out (make-string-output-stream)))
    (with-env ("_MY_APP_COMPLETE" "bash")
      (with-env ("COMP_WORDS" "my-app o")
        (with-env ("COMP_CWORD" "1")
          (let ((c (handler-case (let ((*standard-output* out))
                                   (run app :argv '() :backend backend)
                                   nil)
                     (stack-cli:cli-completion-requested (e) e))))
            (ok (typep c 'cli-exit))
            (ok (eql 0 (cli-exit-code c)))
            (ok (not called) "handler not called")
            (ok (equal (format nil "plain~corigin~cfetch here~%plain~cother~c~%"
                               #\Tab #\Tab #\Tab #\Tab)
                       (get-output-stream-string out)))))))
    (with-env ("_MY_APP_COMPLETE" "")
      (run app :argv '() :backend backend)
      (ok called "no callback variable: RUN runs the handler"))))

(deftest-parametrize emit-dynamic-completion
    ((shell) :ids ("bash" "zsh" "fish" "powershell")
     (:bash) (:zsh) (:fish) (:powershell))
  ;; :DYNAMIC T: the script calls the program back with _DEMO_COMPLETE=<shell>,
  ;; COMP_WORDS and COMP_CWORD instead of carrying the tree.
  (let ((script (stack-cli:emit-completion (%completion-app) shell :dynamic t)))
    (ok (search (format nil "_DEMO_COMPLETE=~(~a~)" shell) script))
    (ok (search "COMP_WORDS" script))
    (ok (search "COMP_CWORD" script))
    (ok (not (search "remote" script)) "the tree is not in a dynamic script")))
