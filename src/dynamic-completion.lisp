(in-package #:cli-protocol)

;;; Dynamic completion (#17): values computed at TAB time, as Click's
;;; shell_complete. COMPLETE-WORDS walks the protocol tree; RUN answers the
;;; shell callback; EMIT-COMPLETION :DYNAMIC T writes the scripts that call it.

;;; Sources

(defun %prefixp (prefix string)
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun %nonempty (string)
  "STRING, or NIL when it is NIL or empty."
  (and string (string/= string "") string))

(defun %callback-source-p (source)
  "SOURCE is a function designator: a function, or a symbol other than NIL,
:FILE and :DIRECTORY."
  (or (functionp source)
      (and source (symbolp source) (not (member source '(:file :directory))))))

(defun %callback-item (x)
  "A callback result element (string or (value . help)) → (:plain value help)."
  (if (consp x)
      (list :plain (princ-to-string (car x))
            (and (cdr x) (%nonempty (%one-line (princ-to-string (cdr x))))))
      (list :plain (princ-to-string x) nil)))

(defun %call-completion-callback (fn incomplete)
  "Items of the callback FN for INCOMPLETE. An error in FN (or in its result)
is signalled as CLI-COMPLETION-ERROR with a CONTINUE restart that returns NIL.
The restart is set up around that signal, so it comes before any CONTINUE the
callback's own error offers (SBCL's OPEN: \"Retry opening\")."
  (block call
    (handler-bind ((error (lambda (e)
                            (unless (typep e 'cli-completion-error)
                              (restart-case
                                  (error 'cli-completion-error
                                         :message (format nil "completion callback failed: ~a" e)
                                         :cause e)
                                (continue ()
                                  :report "Drop this completion source."
                                  (return-from call nil)))))))
      (mapcar #'%callback-item (funcall fn incomplete)))))

(defun %source-items (source incomplete)
  "Items of SOURCE (NIL, :FILE, :DIRECTORY, a choice list or a function
designator) for INCOMPLETE: values that start with INCOMPLETE, source order."
  (flet ((keep (items)
           (remove-if-not (lambda (i) (%prefixp incomplete (second i))) items)))
    (cond ((null source) nil)
          ((eq source :file) (list (list :file "" nil)))
          ((eq source :directory) (list (list :dir "" nil)))
          ((%callback-source-p source)
           (keep (%call-completion-callback source incomplete)))
          ((listp source)
           (keep (mapcar (lambda (s) (list :plain s nil)) (%choice-strings source)))))))

(defun %option-source (opt)
  "Value source of OPT: its :CHOICES win over :COMPLETE (as %VALUE-KIND)."
  (or (cli-option-choices opt) (cli-option-complete opt)))

;;; Word walk

(defun %option-names (opt)
  (let ((e (%option-entry opt)))
    (and e (completion-entry-names e))))

(defun %find-option (command name)
  (find-if (lambda (o) (member name (%option-names o) :test #'string=))
           (cli-command-options command)))

(defun %option-name-pairs (command)
  "→ list of (ENTRY . OPTION) in %COMMAND-ENTRIES order; OPTION is NIL for
the built-in --help / --version."
  (let ((declared (remove nil (cli-command-options command) :key #'%option-names)))
    (loop for e in (%command-entries command)
          collect (cons e (pop declared)))))

(defun %option-name-items (command given incomplete)
  (loop for (e . opt) in (%option-name-pairs command)
        unless (and (not (completion-entry-repeat-p e))
                    (if opt
                        (member opt given)
                        (member (first (completion-entry-names e)) given :test #'equal)))
          append (loop for n in (completion-entry-names e)
                       when (%prefixp incomplete n)
                         collect (list :plain n (%nonempty (completion-entry-help e))))))

(defun %subcommand-items (command incomplete)
  (loop for sub in (cli-command-subcommands command)
        for n = (string (cli-command-name sub))
        when (%prefixp incomplete n)
          collect (list :plain n (%nonempty (%one-line (cli-command-description sub))))))

(defun complete-words (command words)
  "Completion items for the command line WORDS of COMMAND, Click's
COMP_WORDS: the program name first, the word being completed last (\"\"
after a space). → list of (KIND VALUE HELP): KIND :PLAIN, :FILE or :DIR
(VALUE \"\": the shell lists paths), HELP a string or NIL.
A callback that signals an error signals CLI-COMPLETION-ERROR, with a
CONTINUE restart that drops that source."
  (let ((incomplete (or (car (last (rest words))) ""))
        (node command) (given '()) (pending nil) (ddash nil))
    ;; Invariant after each word before INCOMPLETE: NODE = deepest command
    ;; entered by exact subcommand names; GIVEN = options of NODE (objects, or
    ;; name strings for built-in / unknown ones) since NODE was entered;
    ;; PENDING = the value-taking option whose value is next; DDASH = saw --.
    (flet ((note (name inline)
             (let ((opt (%find-option node name)))
               (cond (opt (pushnew opt given)
                          (when (and (not inline)
                                     (option-takes-value-p (cli-option-kind opt)))
                            (setf pending opt)))
                     (t (pushnew name given :test #'equal))))))
      (dolist (w (butlast (rest words)))
        (cond (pending (unless (string= w "=") (setf pending nil)))
              (ddash)
              ((string= w "--") (setf ddash t))
              ((and (> (length w) 1) (char= (char w 0) #\-))
               (let ((eq (and (%prefixp "--" w) (position #\= w))))
                 (note (subseq w 0 eq) eq)))
              (t (let ((sub (find w (cli-command-subcommands node)
                                  :key (lambda (c) (string (cli-command-name c)))
                                  :test #'string=)))
                   (when sub (setf node sub given '())))))))
    ;; bash splits --opt=val at the = sign: a lone = is the empty value.
    (when (and pending (string= incomplete "=")) (setf incomplete ""))
    (let ((eq (and (not pending) (not ddash) (%prefixp "--" incomplete)
                   (position #\= incomplete))))
      (cond (pending (%source-items (%option-source pending) incomplete))
            (eq
             ;; --opt=val as one word: values keep the --opt= prefix.
             (let ((prefix (subseq incomplete 0 (1+ eq)))
                   (opt (%find-option node (subseq incomplete 0 eq))))
               (when (and opt (option-takes-value-p (cli-option-kind opt)))
                 (mapcar (lambda (i)
                           (if (eq (first i) :plain)
                               (list :plain (concatenate 'string prefix (second i)) (third i))
                               i))
                         (%source-items (%option-source opt) (subseq incomplete (1+ eq)))))))
            ((and (not ddash) (%prefixp "-" incomplete))
             (%option-name-items node given incomplete))
            ((cli-command-subcommands node) (%subcommand-items node incomplete))
            (t (%source-items (cli-command-arguments node) incomplete))))))

;;; Shell callback (RUN)

(defun %completion-variable (command)
  "_<PROG>_COMPLETE: the command name upcased, - (any non-identifier char) → _."
  (format nil "_~a_COMPLETE" (string-upcase (%ident (string (cli-command-name command))))))

(defun %split-completion-line (line)
  "LINE split as POSIX words. TAB inside an open quote is normal: retry with the
quote closed; still broken → no words."
  (dolist (suffix '("" "\"" "'") nil)
    (handler-case
        (return (process-protocol:parse-command-line (concatenate 'string line suffix)
                                                     :syntax :posix))
      (process-protocol:command-line-syntax-error () nil))))

(defun %completion-request-words ()
  "WORDS for COMPLETE-WORDS from COMP_WORDS / COMP_CWORD: the words before the
cursor, then the word at COMP_CWORD (\"\" when missing)."
  (let* ((line (or (uiop:getenv "COMP_WORDS") ""))
         (words (%split-completion-line line))
         (n (length words))
         (given (uiop:getenv "COMP_CWORD"))
         (cword (or (and given (parse-integer given :junk-allowed t))
                    (if (or (zerop n)
                            (member (char line (1- (length line))) '(#\Space #\Tab #\Newline)))
                        n
                        (1- n))))
         (cword (max 0 (min cword n))))
    (append (subseq words 0 cword)
            (list (if (< cword n) (nth cword words) "")))))

(defun %write-completion-items (items stream)
  "One line per item: KIND<TAB>VALUE<TAB>HELP. A value with a tab or a line
break cannot be one field: the item is dropped. In help they become spaces."
  (flet ((breaks-p (c) (member c '(#\Tab #\Newline #\Return))))
    (dolist (item items)
      (destructuring-bind (kind value help) item
        (unless (find-if #'breaks-p value)
          (format stream "~(~a~)~c~a~c~a~%" kind #\Tab value #\Tab
                  (substitute-if #\Space #'breaks-p (or help ""))))))))

(defun %answer-completion-request (command)
  "When _<PROG>_COMPLETE is set and not empty: write the items for COMP_WORDS /
COMP_CWORD to *STANDARD-OUTPUT* and signal CLI-COMPLETION-REQUESTED. A failing
callback is dropped (CONTINUE): a TAB never fails."
  (when (uiop:getenvp (%completion-variable command))
    (let ((items (handler-bind ((cli-completion-error #'continue))
                   (complete-words command (%completion-request-words)))))
      (%write-completion-items items *standard-output*)
      (finish-output *standard-output*)
      (error 'cli-completion-requested))))

;;; Dynamic scripts

(defun %render-template (template stream &rest substitutions)
  "Write TEMPLATE to STREAM with each placeholder of the plist SUBSTITUTIONS
(\"@NAME@\" value ...) replaced."
  (let ((pairs (loop for (k v) on substitutions by #'cddr collect (cons k v))))
    (write-string (uiop:frob-substrings
                   template (mapcar #'car pairs)
                   (lambda (match emit)
                     (funcall emit (cdr (assoc match pairs :test #'string=)))))
                  stream)))

(defun %write-dynamic (template quote command prog-name stream)
  (let ((prog (%prog-name command prog-name)))
    (%render-template template stream
                      "@PROG@" prog
                      "@QPROG@" (funcall quote prog)
                      "@FN@" (%ident prog)
                      "@VAR@" (%completion-variable command))))

(defparameter *dynamic-bash*
  "# bash completion for @PROG@, generated by cli-protocol (dynamic)
# Calls the program back: @VAR@=bash COMP_WORDS=<line> COMP_CWORD=<index> @PROG@

_@FN@_dynamic_completion() {
    local cur=${COMP_WORDS[COMP_CWORD]} words line kind rest value
    [[ $cur == = ]] && cur=
    words=\"${COMP_WORDS[*]:0:COMP_CWORD+1}\"
    COMPREPLY=()
    while IFS= read -r line; do
        kind=${line%%$'\\t'*}; rest=${line#*$'\\t'}; value=${rest%%$'\\t'*}
        case $kind in
            plain) COMPREPLY+=(\"$value\") ;;
            file|dir)
                local IFS=$'\\n'
                if [[ $kind == dir ]]; then COMPREPLY+=($(compgen -d -- \"$cur\"))
                else COMPREPLY+=($(compgen -f -- \"$cur\")); fi
                unset IFS
                compopt -o filenames 2>/dev/null ;;
        esac
    done < <(@VAR@=bash COMP_WORDS=\"$words\" COMP_CWORD=$COMP_CWORD \"$1\" 2>/dev/null)
    return 0
}

complete -F _@FN@_dynamic_completion @QPROG@
")

(defparameter *dynamic-zsh*
  "#compdef @PROG@
# zsh completion for @PROG@, generated by cli-protocol (dynamic)
# Calls the program back: @VAR@=zsh COMP_WORDS=<line> COMP_CWORD=<index> @PROG@

_@FN@_dynamic() {
    local line kind rest value help
    local -a response plain described
    local -i files=0 dirs=0
    response=(\"${(@f)$(@VAR@=zsh COMP_WORDS=\"${words[1,CURRENT]}\" COMP_CWORD=$((CURRENT - 1)) ${words[1]} 2>/dev/null)}\")
    for line in $response; do
        kind=${line%%$'\\t'*}; rest=${line#*$'\\t'}; value=${rest%%$'\\t'*}; help=${rest#*$'\\t'}
        case $kind in
            plain) if [[ -n $help ]]; then described+=(\"${value//:/\\\\:}:$help\"); else plain+=(\"$value\"); fi ;;
            file) files=1 ;;
            dir) dirs=1 ;;
        esac
    done
    (( $#described )) && _describe -t values value described
    (( $#plain )) && compadd -a plain
    (( files )) && _files
    (( dirs )) && _files -/
    return 0
}

if [[ $zsh_eval_context[-1] == loadautofunc ]]; then
    _@FN@_dynamic \"$@\"
else
    compdef _@FN@_dynamic @QPROG@
fi
")

(defparameter *dynamic-fish*
  "# fish completion for @PROG@, generated by cli-protocol (dynamic)
# Calls the program back: @VAR@=fish COMP_WORDS=<line> COMP_CWORD=<index> @PROG@

function __@FN@_dynamic_complete
    set -l tokens (commandline -opc)
    set -l lines (env @VAR@=fish COMP_WORDS=(commandline -cp | string collect) COMP_CWORD=(count $tokens) $tokens[1] 2>/dev/null)
    for line in $lines
        set -l f (string split \\t -- $line)
        switch $f[1]
            case plain
                if test -n \"$f[3]\"
                    printf '%s\\t%s\\n' $f[2] $f[3]
                else
                    printf '%s\\n' $f[2]
                end
            case file
                __fish_complete_path (commandline -ct)
            case dir
                __fish_complete_directories (commandline -ct)
        end
    end
end

complete -c @QPROG@ -f -a '(__@FN@_dynamic_complete)'
")

(defparameter *dynamic-powershell*
  "# PowerShell completion for @PROG@, generated by cli-protocol (dynamic)
# Calls the program back: @VAR@=powershell COMP_WORDS=<line> COMP_CWORD=<index> @PROG@

Register-ArgumentCompleter -Native -CommandName @QPROG@ -ScriptBlock {
    param($wordToComplete, $commandAst, $cursorPosition)
    $before = @($commandAst.CommandElements |
        Where-Object { $_.Extent.StartOffset -lt $cursorPosition } |
        ForEach-Object {
            if ($_ -is [System.Management.Automation.Language.StringConstantExpressionAst]) { $_.Value }
            else { $_.Extent.Text } })
    $cword = if ($wordToComplete -eq '') { $before.Count } else { $before.Count - 1 }
    $line = ($before | ForEach-Object { \"'\" + ($_ -replace \"'\", \"'\\''\") + \"'\" }) -join ' '
    if ($wordToComplete -eq '') { $line += ' ' }
    $saved = @($env:@VAR@, $env:COMP_WORDS, $env:COMP_CWORD)
    try {
        $env:@VAR@ = 'powershell'; $env:COMP_WORDS = $line; $env:COMP_CWORD = $cword
        $lines = @(& $before[0] 2>$null)
    } finally {
        $env:@VAR@, $env:COMP_WORDS, $env:COMP_CWORD = $saved
    }
    foreach ($l in $lines) {
        $kind, $value, $help = $l -split \"`t\", 3
        switch ($kind) {
            'plain' {
                [System.Management.Automation.CompletionResult]::new($value, $value, 'ParameterValue', $(if ($help) { $help } else { $value })) }
            'file' { [System.Management.Automation.CompletionCompleters]::CompleteFilename($wordToComplete) }
            'dir' {
                [System.Management.Automation.CompletionCompleters]::CompleteFilename($wordToComplete) |
                    Where-Object { $_.ResultType -eq 'ProviderContainer' } }
        }
    }
}
")

(defmethod write-dynamic-completion ((shell (eql :bash)) command stream &key prog-name)
  (%write-dynamic *dynamic-bash* #'%sh-quote command prog-name stream))

(defmethod write-dynamic-completion ((shell (eql :zsh)) command stream &key prog-name)
  (%write-dynamic *dynamic-zsh* #'%sh-quote command prog-name stream))

(defmethod write-dynamic-completion ((shell (eql :fish)) command stream &key prog-name)
  (%write-dynamic *dynamic-fish* #'%fish-quote command prog-name stream))

(defmethod write-dynamic-completion ((shell (eql :powershell)) command stream &key prog-name)
  (%write-dynamic *dynamic-powershell* #'%ps-quote command prog-name stream))
