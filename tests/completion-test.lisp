(in-package #:cli-protocol/tests)

;;; Shell completion (#14). Tree = tests/completion/click_reference.py.
;;; Gold: CLI_PROTOCOL_UPDATE_GOLD=1 cl-repo test rewrites the scripts.

(defun %completion-app ()
  (cli-backend-clingon:use-clingon-backend)
  (flet ((cmd (name help &rest keys)
           (apply #'make-command :name name :description help
                                 :handler (lambda (o f) (list o f)) keys)))
    (cmd "demo" "Demo app"
         :version "0.1.0"
         :options (list (make-option :name "verbose" :short #\v :long "verbose"
                                     :kind :flag :help "Print more")
                        (make-option :name "config" :long "config" :complete :file
                                     :help "Config file"))
         :subcommands
         (list (cmd "greet" "Greet someone"
                    :options (list (make-option :name "count" :short #\c :long "count"
                                                :kind :integer :help "Times")
                                   (make-option :name "format" :short #\f :long "format"
                                                :kind :choice
                                                :choices '("json" "yaml" "text")
                                                :help "Output format")))
               (cmd "build" "Build files"
                    :arguments :file
                    :options (list (make-option :name "output" :short #\o :long "output"
                                                :complete :directory :help "Output dir")
                                   (make-option :name "tag" :long "tag" :kind :list
                                                :help "Tag")))
               (cmd "remote" "Manage remotes"
                    :subcommands
                    (list (cmd "add" "Add a remote")
                          (cmd "remove" "Remove a remote"
                               :arguments '("origin" "upstream"))))))))

(defun %completion-file (name)
  (asdf:system-relative-pathname "cli-protocol"
                                 (format nil "tests/completion/~a" name)))

(defun %read-file (path)
  (uiop:read-file-string path))

;;; Gold scripts

(deftest-parametrize completion-gold
    ((shell file) :ids ("bash" "zsh" "fish" "powershell")
     (:bash "demo.bash")
     (:zsh "demo.zsh")
     (:fish "demo.fish")
     (:powershell "demo.ps1"))
  (let ((script (stack-cli:emit-completion (%completion-app) shell))
        (path (%completion-file file)))
    (when (uiop:getenv "CLI_PROTOCOL_UPDATE_GOLD")
      (with-open-file (out path :direction :output :if-exists :supersede)
        (write-string script out)))
    (ok (string= (%read-file path) script) file)))

(deftest completion-unknown-shell
  (ok (signals (stack-cli:emit-completion (%completion-app) :tcsh)
               'cli-protocol:cli-usage-error))
  (testing "use-value restart picks another shell"
    (ok (search "complete -F"
                (handler-bind ((cli-protocol:cli-usage-error
                                 (lambda (c) (declare (ignore c))
                                   (invoke-restart 'use-value :bash))))
                  (stack-cli:emit-completion (%completion-app) "tcsh")))))
  (testing "string designators and the pwsh alias"
    (ok (string= (stack-cli:emit-completion (%completion-app) :powershell)
                 (stack-cli:emit-completion (%completion-app) "pwsh")))))

(deftest completion-choice-option-parses
  (let ((app (%completion-app)))
    (ok (equal "yaml" (get-option (parse app '("greet" "--format" "yaml")
                                         :styles '(:posix))
                                  :format)))
    (ok (signals (parse app '("greet" "--format" "xml") :styles '(:posix))
                 'cli-protocol:cli-error))))

;;; Live shells. A shell that is not installed is skipped.

(defun %program-path (name)
  "Absolute path of NAME (on PATH, or NAME when absolute), or NIL.
POSIX shells on Windows: NIL (bash.exe there may be the WSL launcher)."
  (cond ((uiop:absolute-pathname-p name)
         (and (not (uiop:os-windows-p)) (probe-file name) name))
        ((and (uiop:os-windows-p) (not (equal name "pwsh"))) nil)
        (t (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "")
                                               :separator (string (uiop:inter-directory-separator)))
                 for base = (and (plusp (length dir)) (uiop:ensure-directory-pathname dir))
                 thereis (and base
                              (loop for ext in (if (uiop:os-windows-p) '(".exe" "") '(""))
                                    for p = (probe-file (merge-pathnames (concatenate 'string name ext) base))
                                    thereis (and p (not (uiop:directory-pathname-p p))
                                                 (uiop:native-namestring p))))))))

(defun %sh-word (s)
  "S in POSIX single quotes."
  (with-output-to-string (o)
    (write-char #\' o)
    (loop for c across s
          do (if (char= c #\') (write-string "'\\''" o) (write-char c o)))
    (write-char #\' o)))

(defun %fixture-dir ()
  "Temp dir with a.txt and sub/ for file and directory completion."
  (let ((dir (uiop:ensure-directory-pathname
              (format nil "~acli-protocol-completion-~d/"
                      (uiop:native-namestring (uiop:temporary-directory))
                      (random 1000000)))))
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (with-open-file (o (merge-pathnames "a.txt" dir) :direction :output
                                                     :if-exists :supersede)
      (write-line "a" o))
    dir))

(defun %run-in (dir argv)
  (uiop:run-program argv :directory dir :output :string
                         :error-output :string :ignore-error-status t))

(defun %lines (string)
  (remove "" (uiop:split-string (string-right-trim '(#\Newline #\Return) string)
                                :separator '(#\Newline #\Return))
          :test #'string=))

(defparameter *click-cases*
  (uiop:with-safe-io-syntax ()
    (uiop:read-file-form (%completion-file "click-bash.sexp")))
  "Click 8 answers, frozen by tests/completion/click_reference.py.")

(defun %expected (case)
  "Sorted strings our scripts should give for a Click CASE in %FIXTURE-DIR."
  (let* ((items (getf case :items))
         (type (first (first items))))
    (sort (cond ((equal type "file") (list "a.txt" "sub"))
                ((equal type "dir") (list "sub"))
                (t (mapcar #'second items)))
          #'string<)))

(defun %agree-report (shell results)
  "RESULTS: list of (case got). Print N of M agree with Click."
  (let ((exact (count-if (lambda (r)
                           (equal (sort (copy-list (second r)) #'string<)
                                  (sort (mapcar #'second (getf (first r) :items))
                                        #'string<)))
                         results))
        (files (count-if (lambda (r)
                           (member (first (first (getf (first r) :items)))
                                   '("file" "dir") :test #'equal))
                         results)))
    (format t "~&  ~a vs Click: ~d of ~d agree (~d file/dir cases by listing)~%"
            shell (+ exact files) (length results) files)))

(defun %bash-driver (script case)
  (let ((words (getf case :words)))
    (format nil "source ~a~%COMP_WORDS=(~{~a~^ ~})~%COMP_CWORD=~d~%_demo_completion~%printf '%s\\n' \"${COMPREPLY[@]}\"~%"
            (%sh-word (uiop:native-namestring script))
            (mapcar #'%sh-word words) (1- (length words)))))

(deftest-parametrize completion-bash-live
    ((bash) :ids ("bash" "bin-bash-3.2")
     ("bash")
     ("/bin/bash"))
  (let ((bin (%program-path bash))
        (script (%completion-file "demo.bash")))
    (if (null bin)
        (skip (format nil "~a not installed" bash))
        (let ((dir (%fixture-dir)))
          (unwind-protect
               (progn
                 (testing "complete -p registers the function"
                   (ok (equal "complete -F _demo_completion demo"
                              (string-trim '(#\Newline)
                                           (%run-in dir (list bin "--norc" "--noprofile" "-c"
                                                              (format nil "source ~a; complete -p demo"
                                                                      (%sh-word (uiop:native-namestring script)))))))))
                 (let ((results
                         (loop for case in *click-cases*
                               for got = (%lines (%run-in dir (list bin "--norc" "--noprofile" "-c"
                                                                    (%bash-driver script case))))
                               do (ok (equal (%expected case) (sort (copy-list got) #'string<))
                                      (format nil "~{~a~^ ~}| → ~{~a~^ ~}" (getf case :words) got))
                               collect (list case got))))
                   (%agree-report bin results)))
            (uiop:delete-directory-tree dir :validate t))))))

;;; bash: --opt=value as one word, stacked short flags (#16). Expected values
;;; are ours: Click's bash script has neither case.

(defun %stack-app ()
  (let ((b (cli-backend-clingon:make-clingon-backend)))
    (make-command
     :name "st" :backend b :arguments '("x" "y")
     :options (list (make-option :backend b :name "verbose" :short #\v :kind :flag)
                    (make-option :backend b :name "quiet" :short #\q :kind :flag)
                    (make-option :backend b :name "format" :short #\f :kind :choice
                                 :choices '("a" "b"))
                    (make-option :backend b :name "num" :short #\n :kind :integer)))))

(defparameter *bash-word-cases*
  ;; (words no-equals-wordbreak expected), expected sorted.
  '((("st" "-vf" "") nil ("a" "b"))
    (("st" "-fv" "") nil ("x" "y"))
    (("st" "-vq" "-") nil ("--format" "--help" "--num" "-f" "-n"))
    (("st" "-vn" "3" "-") nil ("--format" "--help" "--quiet" "-f" "-q"))
    (("st" "--format=b") t ("--format=b"))
    (("st" "--format=") t ("--format=a" "--format=b"))
    (("st" "--format=a" "-") t ("--help" "--num" "--quiet" "--verbose" "-n" "-q" "-v"))
    (("st" "--format=a" "") t ("x" "y"))
    (("st" "--format" "=" "a" "-") nil ("--help" "--num" "--quiet" "--verbose" "-n" "-q" "-v"))))

(deftest-parametrize completion-bash-words
    ((bash) :ids ("bash" "bin-bash-3.2")
     ("bash")
     ("/bin/bash"))
  (let ((bin (%program-path bash)))
    (if (null bin)
        (skip (format nil "~a not installed" bash))
        (let* ((dir (%fixture-dir))
               (script (merge-pathnames "st.bash" dir)))
          (unwind-protect
               (progn
                 (with-open-file (o script :direction :output :if-exists :supersede)
                   (cli-protocol:emit-completion (%stack-app) :bash :stream o))
                 (loop for (words no-equals expected) in *bash-word-cases*
                       for got = (%lines
                                  (%run-in dir (list bin "--norc" "--noprofile" "-c"
                                                     (format nil "source ~a~%~:[~;COMP_WORDBREAKS=${COMP_WORDBREAKS//=}~%~]COMP_WORDS=(~{~a~^ ~})~%COMP_CWORD=~d~%_st_completion~%printf '%s\\n' \"${COMPREPLY[@]}\"~%"
                                                             (%sh-word (uiop:native-namestring script))
                                                             no-equals
                                                             (mapcar #'%sh-word words)
                                                             (1- (length words))))))
                       do (ok (equal expected (sort (copy-list got) #'string<))
                              (format nil "~{~a~^ ~}|~:[~; (no = break)~] → ~{~a~^ ~}"
                                      words no-equals got))))
            (uiop:delete-directory-tree dir :validate t))))))

(deftest completion-zsh-live
  (let ((bin (%program-path "zsh"))
        (script (uiop:native-namestring (%completion-file "demo.zsh"))))
    (if (null bin)
        (skip "zsh not installed")
        (progn
          (ok (equal "" (%run-in "/" (list bin "-n" script))) "zsh -n")
          (ok (equal "_demo"
                     (string-trim '(#\Newline)
                                  (%run-in "/" (list bin "-f" "-c"
                                                     (format nil "autoload -Uz compinit; compinit -u -D; source ~a; print -r -- $_comps[demo]"
                                                             (%sh-word script))))))
              "compdef registers _demo")))))

(deftest completion-fish-live
  (let ((bin (%program-path "fish"))
        (script (uiop:native-namestring (%completion-file "demo.fish"))))
    (if (null bin)
        (skip "fish not installed")
        (let ((dir (%fixture-dir)))
          (unwind-protect
               (loop for case in *click-cases*
                     for line = (format nil "~{~a~^ ~}" (getf case :words))
                     for got = (mapcar (lambda (l) (subseq l 0 (position #\Tab l)))
                                       (%lines (%run-in dir (list bin "--no-config" "-c"
                                                                  (format nil "source ~a; complete -C ~a"
                                                                          (%sh-word script) (%sh-word line))))))
                     do (ok (equal (%expected case)
                                   (sort (mapcar (lambda (s) (string-right-trim "/" s)) got)
                                         #'string<))
                               line))
            (uiop:delete-directory-tree dir :validate t))))))

(defun %pwsh-driver (script)
  "One pwsh run over all Click cases; each answer after a ### line."
  (with-output-to-string (o)
    (format o ". '~a'~%" (uiop:native-namestring script))
    (dolist (case *click-cases*)
      (let ((line (format nil "~{~a~^ ~}" (getf case :words))))
        (format o "'###'~%(TabExpansion2 -inputScript '~a' -cursorColumn ~d).CompletionMatches | ForEach-Object { $_.CompletionText }~%"
                line (length line))))))

(defun %pwsh-name (text)
  "CompletionText of a file match → bare name (./a.txt, .\\sub\\ → a.txt, sub)."
  (let ((s (string-right-trim "/\\" text)))
    (if (and (> (length s) 2) (char= #\. (char s 0)) (find (char s 1) "/\\"))
        (subseq s 2)
        s)))

(defun %pwsh-expected (case)
  "PowerShell falls back to path completion when a native completer
returns nothing; the script cannot turn that off."
  (or (%expected case) (list "a.txt" "sub")))

(defun %split-answers (out)
  "pwsh OUT → one list of lines per ### marker."
  (let ((acc '()))
    (dolist (l (%lines out) (mapcar #'reverse (reverse acc)))
      (if (string= l "###") (push '() acc) (when acc (push l (first acc)))))))

(deftest completion-powershell-live
  (let ((bin (%program-path "pwsh")))
    (if (null bin)
        (skip "pwsh not installed")
        (let ((dir (%fixture-dir)))
          (unwind-protect
               (let* ((out (%run-in dir (list bin "-NoProfile" "-NonInteractive" "-Command"
                                              (%pwsh-driver (%completion-file "demo.ps1")))))
                      (answers (%split-answers out))
                      (results '()))
                 (ok (= (length answers) (length *click-cases*)) "one answer per case")
                 (loop for case in *click-cases*
                       for got in answers
                       for names = (mapcar #'%pwsh-name got)
                       do (ok (equal (%pwsh-expected case) (sort (copy-list names) #'string<))
                              (format nil "~{~a~^ ~}| → ~{~a~^ ~}" (getf case :words) got))
                          (push (list case names) results))
                 (%agree-report "pwsh" (nreverse results)))
            (uiop:delete-directory-tree dir :validate t))))))
