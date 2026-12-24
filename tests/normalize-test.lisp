(in-package #:cli-protocol/tests)

(defun %opts ()
  (list
   (make-instance 'cli-option :name "count" :short #\c :long "count" :kind :integer :key :count)
   (make-instance 'cli-option :name "verbose" :short #\v :long "verbose" :kind :flag :key :verbose)
   (make-instance 'cli-option :name "name" :short #\n :long "name" :kind :string :key :name)))

(deftest normalize-posix-passthrough
  (let ((opts (%opts)))
    (ok (equal '("greet" "--count" "2" "ada")
               (normalize-argv '("greet" "--count" "2" "ada")
                               :styles '(:posix) :options opts)))
    (ok (equal '("greet" "-c" "2" "ada")
               (normalize-argv '("greet" "-c" "2" "ada")
                               :styles '(:posix) :options opts)))))

(deftest normalize-powershell-long
  (let ((opts (%opts)))
    (ok (equal '("greet" "--count" "2" "ada")
               (normalize-argv '("greet" "-Count" "2" "ada")
                               :styles '(:posix :powershell) :options opts)))
    (ok (equal '("greet" "--count" "2" "ada")
               (normalize-argv '("greet" "-Count:2" "ada")
                               :styles '(:posix :powershell) :options opts)))
    (ok (equal '("greet" "--verbose" "ada")
               (normalize-argv '("greet" "-Verbose" "ada")
                               :styles '(:posix :powershell) :options opts)))))

(deftest normalize-cmd-slash
  (let ((opts (%opts)))
    (ok (equal '("greet" "--count" "2" "ada")
               (normalize-argv '("greet" "/Count:2" "ada")
                               :styles '(:posix :powershell :cmd) :options opts)))
    (ok (equal '("greet" "--count" "2" "ada")
               (normalize-argv '("greet" "/Count" "2" "ada")
                               :styles '(:posix :cmd) :options opts)))
    (ok (equal '("greet" "-c" "2" "ada")
               (normalize-argv '("greet" "/c" "2" "ada")
                               :styles '(:posix :cmd) :options opts)))))

(deftest normalize-end-of-options
  (let ((opts (%opts)))
    (ok (equal '("--" "-Count" "/foo")
               (normalize-argv '("--" "-Count" "/foo")
                               :styles '(:posix :powershell :cmd) :options opts)))))

(deftest normalize-keeps-option-values-verbatim
  (let ((opts (%opts)))
    (ok (equal '("--name" "-xyz" "ada")
               (normalize-argv '("--name" "-xyz" "ada")
                               :styles '(:posix :powershell :cmd) :options opts))
        "a value starting with - is not rewritten")
    (ok (equal '("-n" "/etc/hosts")
               (normalize-argv '("-n" "/etc/hosts")
                               :styles '(:posix :powershell :cmd) :options opts))
        "a value starting with / is not rewritten")
    (ok (equal '("--name" "-Verbose")
               (normalize-argv '("-Name" "-Verbose")
                               :styles '(:posix :powershell) :options opts))
        "PowerShell -Name takes the next token as its value")
    (ok (equal '("--name" "/x")
               (normalize-argv '("/Name" "/x")
                               :styles '(:posix :cmd) :options opts)))
    (ok (equal '("--verbose" "-Count" )
               (butlast (normalize-argv '("--verbose" "-Count" "2")
                                        :styles '(:posix) :options opts)))
        "a flag does not consume the next token")))

(defmethod stack-cli:normalize-token ((dialect (eql :test-plus)) token rest index)
  ;; +name=value / +flag
  (when (and (> (length token) 1) (char= (char token 0) #\+))
    (let* ((eq (position #\= token))
           (opt (stack-cli:index-option index (subseq token 1 eq))))
      (values t
              (list* (format nil "--~a" (stack-cli:cli-option-long opt))
                     (and eq (list (subseq token (1+ eq)))))
              rest))))

(deftest normalize-user-dialect
  (ok (equal '("--count" "3" "--verbose" "bob")
             (normalize-argv '("+Count=3" "+verbose" "bob")
                             :styles '(:test-plus) :options (%opts))))
  (ok (equal '("+count=3")
             (normalize-argv '("+count=3") :styles '(:posix) :options (%opts)))
      "not listed in styles: token passes unchanged"))
