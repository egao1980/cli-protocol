(in-package #:cli-protocol)

(defvar *cli-option-styles* :auto
  ":auto | list of :posix :powershell :cmd")

(defun windows-p ()
  (uiop:os-windows-p))

(defun resolve-option-styles (&optional (styles *cli-option-styles*))
  "Expand STYLES to a list of dialect keywords."
  (cond
    ((eq styles :auto)
     (if (windows-p)
         '(:posix :powershell :cmd)
         '(:posix :powershell)))
    ((listp styles) styles)
    (t (error 'cli-usage-error
              :message (format nil "unknown option styles: ~s" styles)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *option-kinds*
    '((:string :value t) (:integer :value t) (:boolean :value t)
      (:choice :value t) (:enum :value t) (:list :value t :repeat t)
      (:flag) (:boolean/true) (:boolean/false) (:counter :repeat t))
    "Option kinds → properties: :VALUE T when it reads a value (--opt VALUE),
:REPEAT T when it may be given more than once."))

(deftype option-kind ()
  "The :KIND of a CLI-OPTION."
  `(member ,@(mapcar #'first *option-kinds*)))

(defun %kind-property (option-or-kind property)
  (let ((kind (if (symbolp option-or-kind)
                  option-or-kind
                  (cli-option-kind option-or-kind))))
    (check-type kind option-kind)
    (getf (rest (assoc kind *option-kinds*)) property)))

(defun option-takes-value-p (option-or-kind)
  "T when an option (a CLI-OPTION or its kind) reads a value (--opt VALUE);
NIL for :flag, :counter, :boolean/true and :boolean/false."
  (%kind-property option-or-kind :value))

(defun option-repeatable-p (option-or-kind)
  "T when an option (a CLI-OPTION or its kind) may be given more than once:
:list and :counter."
  (%kind-property option-or-kind :repeat))

(defun env-boolean (string)
  "Truth of an environment value for a flag: NIL for NIL, empty, 0, false, no and
off (any case, surrounding blanks ignored); T otherwise."
  (and string
       (let ((s (string-trim '(#\Space #\Tab) string)))
         (not (member s '("" "0" "false" "no" "off") :test #'string-equal)))))

(defun option-env-value (env)
  "First set (non-empty) variable of ENV (a name or a list of names) →
(values string name), or NIL."
  (dolist (name (if (listp env) env (list env)) nil)
    (let ((v (uiop:getenvp name)))
      (when v (return (values v name))))))

(defun %canonical-long (long)
  (string-downcase (string long)))

(defstruct (option-index (:constructor %make-option-index))
  "Options of a command tree by long name (any case) and short character."
  (by-long (make-hash-table :test #'equal) :type hash-table :read-only t)
  (by-short (make-hash-table :test #'eql) :type hash-table :read-only t))

(defun make-option-index (options)
  "Index the CLI-OPTIONs in OPTIONS for INDEX-OPTION."
  (let ((index (%make-option-index)))
    (dolist (opt options index)
      (let ((long (cli-option-long opt))
            (short (cli-option-short opt)))
        (when long
          (setf (gethash (%canonical-long long) (option-index-by-long index)) opt))
        (when short
          (setf (gethash short (option-index-by-short index)) opt))))))

(defun index-option (index name)
  "The CLI-OPTION in INDEX for NAME: a long name string (any case) or a short
option character. NIL when unknown."
  (etypecase name
    (character (gethash name (option-index-by-short index)))
    (string (gethash (%canonical-long name) (option-index-by-long index)))))

(defun %split-inline-value (token separator)
  "Split TOKEN at first SEPARATOR char → (values name value-or-nil)."
  (let ((pos (position separator token :test #'char=)))
    (if pos
        (values (subseq token 0 pos) (subseq token (1+ pos)))
        (values token nil))))

(defun %powershell-bool-token (value)
  "Map PowerShell :$true / :$false / bare → :flag presence or boolean string."
  (cond
    ((null value) nil)
    ((member (string-downcase value) '("$true" "true" "1") :test #'string=) "true")
    ((member (string-downcase value) '("$false" "false" "0") :test #'string=) "false")
    (t value)))

(defun %takes-value-p (option)
  "Unknown options are taken to read a value."
  (if option (option-takes-value-p option) t))

(defun %option-like-p (token prefixes)
  (and (plusp (length token)) (member (char token 0) prefixes)))

(defun %next-value (rest takes known prefixes)
  "The look-ahead every dialect shares: when the option TAKES a value, the next
token of REST is it, unless the option is unknown (KNOWN NIL) and the token
starts with one of PREFIXES. → (values value-or-nil rest)."
  (if (and takes rest (or known (not (%option-like-p (first rest) prefixes))))
      (values (first rest) (rest rest))
      (values nil rest)))

(defun %emit-long (name value takes)
  (list* (format nil "--~a" (%canonical-long name)) (and takes value (list value))))

(defun %emit-short (ch value takes)
  (list* (format nil "-~c" ch) (and takes value (list value))))

(defgeneric normalize-token (dialect token rest index)
  (:documentation "Rewrite TOKEN of DIALECT (a style keyword) as POSIX tokens.
REST is the argv after TOKEN, INDEX an OPTION-INDEX. → (values handled-p
posix-tokens rest); a method that does not recognise TOKEN returns NIL.
NORMALIZE-ARGV tries :POSIX first, then each style in order."))

(defmethod normalize-token (dialect token rest index)
  (declare (ignore dialect token rest index))
  nil)

(defmethod normalize-token ((dialect (eql :posix)) token rest index)
  ;; --long VALUE / -s VALUE: a known value-taking option keeps its next token
  ;; verbatim, even "-x" or "/x".
  (let ((opt (cond ((and (> (length token) 2) (string= "--" token :end2 2)
                         (not (find #\= token)))
                    (index-option index (subseq token 2)))
                   ((and (= (length token) 2) (char= (char token 0) #\-)
                         (char/= (char token 1) #\-))
                    (index-option index (char token 1)))
                   (t (return-from normalize-token nil)))))
    (multiple-value-bind (value rest)
        (%next-value rest (and opt (option-takes-value-p (cli-option-kind opt))) t nil)
      (values t (list* token (and value (list value))) rest))))

(defmethod normalize-token ((dialect (eql :cmd)) token rest index)
  ;; /v /Verbose /Count:3 /Count 3
  (unless (and (> (length token) 1) (char= (char token 0) #\/)
               (char/= (char token 1) #\/))
    (return-from normalize-token nil))
  (multiple-value-bind (name inline) (%split-inline-value (subseq token 1) #\:)
    (let* ((key (if (= (length name) 1) (char name 0) name))
           (opt (index-option index key))
           (takes (%takes-value-p opt)))
      (multiple-value-bind (value rest)
          (if inline
              (values inline rest)
              (%next-value rest takes opt '(#\- #\/)))
        (values t
                (if (characterp key)
                    (%emit-short key value takes)
                    (%emit-long key value takes))
                rest)))))

(defmethod normalize-token ((dialect (eql :powershell)) token rest index)
  ;; -Verbose -Count 3 -Count:3 -Flag:$true
  (unless (and (> (length token) 2) (char= (char token 0) #\-)
               (char/= (char token 1) #\-) (alpha-char-p (char token 1))
               (some #'alpha-char-p (subseq token 2)))
    (return-from normalize-token nil))
  (multiple-value-bind (name inline) (%split-inline-value (subseq token 1) #\:)
    (let* ((opt (index-option index name))
           (takes (%takes-value-p opt)))
      (multiple-value-bind (value rest)
          (if inline
              (values (%powershell-bool-token inline) rest)
              (%next-value rest takes opt '(#\-)))
        (values t
                (cond
                  ;; A flag is presence-only: -Flag:$true sets it, -Flag:$false is a no-op.
                  ((and opt (not takes) inline)
                   (unless (string= value "false") (%emit-long name nil nil)))
                  (t (%emit-long name value takes)))
                rest)))))

(defun normalize-argv (argv &key (styles *cli-option-styles*) options)
  "Dialect → POSIX tokens for backends.
   OPTIONS = list of CLI-OPTION (optional but needed for value attachment).
   Each token goes to NORMALIZE-TOKEN for :POSIX, then for each style; a token
   no dialect takes passes unchanged, and everything after -- too."
  (let ((dialects (cons :posix (remove :posix (resolve-option-styles styles))))
        (index (make-option-index options))
        (rest (coerce argv 'list))
        (out nil))
    (loop while rest
          do (let ((token (pop rest)))
               (if (string= token "--")
                   (progn (push token out)
                     (dolist (tok rest) (push tok out))
                     (setf rest nil))
                   (dolist (dialect dialects (push token out))
                     (multiple-value-bind (handled tokens more)
                         (normalize-token dialect token rest index)
                       (when handled
                         (dolist (tok tokens) (push tok out))
                         (setf rest more)
                         (return)))))))
    (nreverse out)))
