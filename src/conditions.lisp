(in-package #:cli-protocol)

(define-condition cli-error (error)
  ((message :initarg :message :reader cli-error-message
            :initform nil))
  (:report (lambda (c s)
             (format s "~@[~a~]" (cli-error-message c)))))

(define-condition cli-parse-error (cli-error)
  ((cause :initarg :cause :reader cli-parse-error-cause :initform nil
          :documentation "The backend condition this error stands for, or NIL.")))

(define-condition cli-missing-option (cli-parse-error)
  ((option :initarg :option :reader cli-missing-option-option
           :documentation "The required CLI-OPTION that got no value."))
  (:documentation "A :REQUIRED option has no value from argv, :ENV or :DEFAULT."))

(define-condition cli-invalid-choice (cli-parse-error)
  ((value :initarg :value :reader cli-invalid-choice-value
          :documentation "The string given on the command line.")
   (choices :initarg :choices :reader cli-invalid-choice-choices
            :documentation "The allowed strings.")
   (option :initarg :option :reader cli-invalid-choice-option
           :documentation "The :CHOICE or :ENUM CLI-OPTION."))
  (:report (lambda (c s)
             (format s "~s is not one of ~{~a~^, ~}"
                     (cli-invalid-choice-value c)
                     (cli-invalid-choice-choices c))))
  (:documentation "A :CHOICE / :ENUM option got a value outside its choices.
USE-VALUE supplies the option's value instead."))
(define-condition cli-usage-error (cli-error) ())

(define-condition cli-no-backend (cli-usage-error)
  ()
  (:report (lambda (c s)
             (declare (ignore c))
             (format s "no CLI backend: *cli-backend* is NIL — load cli-backend-clingon")))
  (:documentation "No backend was given and *CLI-BACKEND* is NIL. USE-VALUE supplies one."))

(define-condition cli-unknown-style (cli-usage-error)
  ((styles :initarg :styles :reader cli-unknown-style-styles
           :documentation "The option styles value that was given."))
  (:report (lambda (c s)
             (format s "unknown option styles: ~s" (cli-unknown-style-styles c))))
  (:documentation "*CLI-OPTION-STYLES* or :STYLES is not :AUTO or a list of
:POSIX :POWERSHELL :CMD."))

(define-condition cli-no-handler (cli-usage-error)
  ((command :initarg :command :reader cli-no-handler-command
            :documentation "Name of the command that has no handler."))
  (:report (lambda (c s)
             (format s "no handler for command ~a" (cli-no-handler-command c))))
  (:documentation "RUN reached a command with no :HANDLER."))

(define-condition cli-exit (serious-condition)
  ((code :initarg :code :reader cli-exit-code :initform 0)
   (message :initarg :message :reader cli-error-message :initform nil))
  (:report (lambda (c s)
             (format s "cli exit ~a~@[ — ~a~]"
                     (cli-exit-code c)
                     (cli-error-message c))))
  (:documentation "A clean exit with CODE (--help, --version). Signalled with ERROR
but not an ERROR: an (error ...) clause in a caller does not catch it."))

(define-condition cli-help-requested (cli-exit)
  ((command-name :initarg :command-name :initform nil
                 :reader cli-exit-command-name))
  (:default-initargs :code 0 :message "help requested")
  (:documentation "RUN was given the built-in --help: the backend wrote the
usage to *STANDARD-OUTPUT* and did not call the handler. Exit code 0.
PARSE does not signal it; it reports :HELP T in the options plist."))

(define-condition cli-version-requested (cli-exit)
  ((command-name :initarg :command-name :initform nil
                 :reader cli-exit-command-name))
  (:default-initargs :code 0 :message "version requested")
  (:documentation "RUN was given the built-in --version: the backend wrote
the version line to *STANDARD-OUTPUT* and did not call the handler. Exit code
0. PARSE does not signal it; it reports :VERSION T in the options plist."))

(define-condition cli-completion-error (cli-error)
  ((cause :initarg :cause :initform nil :reader cli-completion-error-cause
          :documentation "The condition the completion callback signalled."))
  (:report (lambda (c s)
             (format s "completion callback failed~@[: ~a~]"
                     (cli-completion-error-cause c))))
  (:documentation "A completion callback (option :COMPLETE or command :ARGUMENTS
function) signalled an error. COMPLETE-WORDS offers a CONTINUE restart that
drops that source and returns the other items."))

(define-condition cli-completion-requested (cli-exit) ()
  (:default-initargs :code 0 :message "completion requested")
  (:documentation "RUN found the shell callback variable _<PROG>_COMPLETE: it wrote
the completion items to *STANDARD-OUTPUT* and did not call the handler. Exit code 0."))
