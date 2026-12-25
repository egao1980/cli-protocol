(in-package #:cli-protocol/tests)

;;; #39: a callback error that carries its own CONTINUE restart (SBCL's OPEN
;;; offers "Retry opening") must not shadow the drop-this-source CONTINUE.

(defun %retrying-app ()
  ;; RESTART-BIND, as SBCL's OPEN: the restart is tied to no condition, so
  ;; (continue c) sees it too.
  (make-command
   :name "retry" :backend (cli-backend-clingon:make-clingon-backend)
   :handler (lambda (o f) (list o f))
   :arguments (lambda (incomplete)
                (declare (ignore incomplete))
                (block retry
                  (restart-bind ((continue (lambda () (return-from retry (list "retried")))
                                           :report-function
                                           (lambda (s) (write-string "Retry the callback." s))))
                    (error "inner"))))))

(deftest completion-continue-drops-source
  (let ((app (%retrying-app)))
    (ok (null (handler-bind ((stack-cli:cli-completion-error #'continue))
                (stack-cli:complete-words app '("retry" "")))))
    (ok (equal "Drop this completion source."
               (block found
                 (handler-bind ((stack-cli:cli-completion-error
                                  (lambda (c)
                                    (return-from found
                                      (princ-to-string (find-restart 'continue c))))))
                   (stack-cli:complete-words app '("retry" ""))))))))
