(in-package #:cli-protocol)

;;; Shell completion scripts from the protocol command tree (#14).
;;; Static scripts: no call back into the program at TAB time.
;;; Options complete in POSIX spelling (--long / -s); every dialect
;;; accepts them.

(defgeneric write-completion (shell command stream &key prog-name)
  (:documentation "Write the SHELL completion script for COMMAND to STREAM.
SHELL is a keyword (:bash :zsh :fish :powershell). PROG-NAME is the
program name the script registers (default: the root command name)."))

(defmethod write-completion (shell command stream &key prog-name)
  (declare (ignore command stream prog-name))
  (error 'cli-usage-error
         :message (format nil "no completion writer for shell ~s (known: ~{~(~a~)~^, ~})"
                          shell (completion-shells))))

(defgeneric write-dynamic-completion (shell command stream &key prog-name)
  (:documentation "Write the SHELL completion script for COMMAND that calls the
program back at TAB time. Internal: EMIT-COMPLETION :DYNAMIC T calls it."))

(defmethod write-dynamic-completion (shell command stream &key prog-name)
  (declare (ignore command stream prog-name))
  (error 'cli-usage-error
         :message (format nil "no dynamic completion writer for shell ~s (known: ~{~(~a~)~^, ~})"
                          shell (completion-shells))))

(defun completion-shells ()
  "Shells with a WRITE-COMPLETION method, as keywords."
  '(:bash :zsh :fish :powershell))

(defun %shell-keyword (shell)
  (let ((k (intern (string-upcase (string shell)) :keyword)))
    (case k
      ((:pwsh :ps :ps1) :powershell)
      (otherwise k))))

(defun emit-completion (command shell &key (stream nil) prog-name dynamic)
  "Completion script for SHELL (:bash :zsh :fish :powershell, or a string
designator) covering COMMAND's subcommands, options, choices and file
arguments. STREAM NIL → return a string; T → *STANDARD-OUTPUT*.
DYNAMIC true: a script that calls the program back at TAB time
(_<PROG>_COMPLETE=<shell>, COMP_WORDS, COMP_CWORD; see RUN) instead of
carrying the command tree.
An unknown SHELL signals CLI-USAGE-ERROR with a USE-VALUE restart."
  (let ((shell (%shell-keyword shell)))
    (flet ((emit (out)
             (restart-case
                 (if dynamic
                     (write-dynamic-completion shell command out :prog-name prog-name)
                     (write-completion shell command out :prog-name prog-name))
               (use-value (other)
                 :report "Use another shell."
                 :interactive (lambda ()
                                (format *query-io* "Shell: ")
                                (list (read-line *query-io*)))
                 (return-from emit-completion
                   (emit-completion command other :stream stream
                                                  :prog-name prog-name
                                                  :dynamic dynamic))))))
      (cond ((null stream) (with-output-to-string (out) (emit out)))
            ((eq stream t) (emit *standard-output*) nil)
            (t (emit stream) nil)))))

;;; Neutral model

(defun %one-line (text)
  "First line of TEXT, trimmed."
  (let ((s (or text "")))
    (string-trim '(#\Space #\Tab)
                 (subseq s 0 (or (position #\Newline s) (length s))))))

(defun %choice-strings (choices)
  (mapcar (lambda (c) (princ-to-string (if (consp c) (car c) c))) choices))

(defun %value-kind (opt)
  "→ :flag :any :choice :file :directory."
  (cond ((not (option-takes-value-p opt)) :flag)
        ((cli-option-choices opt) :choice)
        ((member (cli-option-complete opt) '(:file :directory))
         (cli-option-complete opt))
        (t :any)))

(defun %option-entry (opt)
  "Plist :names :help :value :choices :repeat :label for OPT."
  (let ((long (cli-option-long opt))
        (short (cli-option-short opt)))
    (list :names (append (when long (list (format nil "--~a" long)))
                         (when short (list (format nil "-~a" short))))
          :label (if long (string-downcase (string long)) "value")
          :help (%one-line (cli-option-help opt))
          :value (%value-kind opt)
          :choices (%choice-strings (cli-option-choices opt))
          :repeat (option-repeatable-p opt))))

(defun %option-entries (command)
  "Declared options of COMMAND, then the built-in --help / --version."
  (append (remove nil (mapcar #'%option-entry (cli-command-options command))
                  :key (lambda (e) (getf e :names)))
          (list (list :names '("--help") :label "help"
                      :help "Show usage and exit" :value :flag))
          (when (cli-command-version command)
            (list (list :names '("--version") :label "version"
                        :help "Show the version and exit" :value :flag)))))

(defun %argument-kind (command)
  "Free-argument completion of COMMAND → (values kind choices)."
  (let ((a (cli-command-arguments command)))
    (cond ((cli-command-subcommands command) (values :command nil))
          ((member a '(:file :directory)) (values a nil))
          ((and a (listp a)) (values :choice (%choice-strings a)))
          (t (values :none nil)))))

(defun %completion-nodes (command prog-name)
  "→ list of (PATH . COMMAND), depth first. PATH: names joined by spaces,
the root spelled PROG-NAME."
  (let ((acc '()))
    (labels ((walk (cmd path)
               (push (cons path cmd) acc)
               (dolist (sub (cli-command-subcommands cmd))
                 (walk sub (format nil "~a ~a" path (cli-command-name sub))))))
      (walk command prog-name))
    (nreverse acc)))

(defun %value-options (entries)
  (remove :flag entries :key (lambda (e) (getf e :value))))

(defun %walk-arms (nodes)
  "Word-walk table the bash and fish scripts share: a list of (KEYS . ACTION),
KEYS the \"path/word\" strings. ACTION (:node PATH) enters a subcommand;
(:option) means the word is an option that reads the next word."
  (loop for (path . cmd) in nodes
        append (loop for sub in (cli-command-subcommands cmd)
                     for name = (string (cli-command-name sub))
                     collect (list (list (format nil "~a/~a" path name))
                                   :node (format nil "~a ~a" path name)))
        append (let ((names (loop for e in (%value-options (%option-entries cmd))
                                  append (getf e :names))))
                 (when names
                   (list (list (mapcar (lambda (n) (format nil "~a/~a" path n)) names)
                               :option))))))

(defun %ident (string)
  "STRING as a shell identifier fragment."
  (map 'string (lambda (c) (if (or (alphanumericp c) (char= c #\_)) c #\_))
       string))

(defun %prog-name (command prog-name)
  (or prog-name (string (cli-command-name command))))

(defun %quote-with (s &key wrap (escape "") replace)
  "S with each char in ESCAPE preceded by a backslash, each char with an entry in
the alist REPLACE written as that string, the whole between WRAP chars."
  (with-output-to-string (out)
    (when wrap (write-char wrap out))
    (loop for c across s
          for r = (cdr (assoc c replace))
          do (cond (r (write-string r out))
                   ((find c escape) (write-char #\\ out) (write-char c out))
                   (t (write-char c out))))
    (when wrap (write-char wrap out))))

(defun %sh-quote (s)
  "S in POSIX single quotes (bash, zsh)."
  (%quote-with s :wrap #\' :replace '((#\' . "'\\''"))))

(defun %words (list)
  (format nil "~{~a~^ ~}" list))

;;; bash (3.2+)

(defun %bash-arm (stream patterns body)
  (format stream "        ~{~a~^|~}) ~a ;;~%" (mapcar #'%sh-quote patterns) body))

(defun %bash-words (words)
  (format nil "COMPREPLY=($(compgen -W ~a -- \"$cur\"))" (%sh-quote (%words words))))

(defun %bash-value (fn kind choices)
  (ecase kind
    (:choice (%bash-words choices))
    (:file (format nil "~a_files -f" fn))
    (:directory (format nil "~a_files -d" fn))
    ((:any :none :command) ":")))

(defmethod write-completion ((shell (eql :bash)) command stream &key prog-name)
  (let* ((prog (%prog-name command prog-name))
         (fn (format nil "_~a_completion" (%ident prog)))
         (nodes (%completion-nodes command prog))
         (value-keys (loop for (path . cmd) in nodes
                           append (loop for e in (%value-options (%option-entries cmd))
                                        append (mapcar (lambda (n) (format nil "~a/~a" path n))
                                                       (getf e :names))))))
    (format stream "# bash completion for ~a, generated by cli-protocol~%~%" prog)
    (format stream "~a_files() {~%    local IFS=$'\\n'~%    COMPREPLY=($(compgen \"$1\" -- \"$cur\"))~%    compopt -o filenames 2>/dev/null~%    return 0~%}~%~%~:*~a_add() {~%    # Offer option names $1 unless one was given already ($2 = r: repeatable).~%    local n~%    if [[ -z $2 ]]; then~%        for n in $1; do [[ \"$seen \" == *\" $n \"* ]] && return 0; done~%    fi~%    words=\"$words $1\"~%}~%~%" fn)
    ;; NODE/OPTION keys of the options that read a value (stacked shorts).
    (format stream "~a_value() {~%    case \"$1\" in~%" fn)
    (when value-keys
      (%bash-arm stream value-keys "return 0"))
    (format stream "    esac~%    return 1~%}~%~%")
    (format stream "~a() {~%" fn)
    (format stream "    local cur=${COMP_WORDS[COMP_CWORD]} node=~a opt= ddash= seen= words= pre= w i j~%" (%sh-quote prog))
    (format stream "    COMPREPLY=()~%    [[ $cur == = ]] && cur=~%")
    (format stream "    for ((i = 1; i < COMP_CWORD; i++)); do~%        w=${COMP_WORDS[i]}~%")
    (format stream "        if [[ -n $opt ]]; then [[ $w == = ]] || opt=; continue; fi~%")
    (format stream "        [[ -n $ddash ]] && continue~%        [[ $w == -- ]] && { ddash=1; continue; }~%")
    ;; -abc: each letter a short option; one that reads a value takes the rest
    ;; of the word, or the next word when it is the last letter.
    (format stream "        if [[ $w == -[!-]?* ]]; then~%            for ((j = 1; j < ${#w}; j++)); do~%                seen=\"$seen -${w:j:1}\"~%                if ~a_value \"$node/-${w:j:1}\"; then~%                    (( j == ${#w} - 1 )) && opt=-${w:j:1}~%                    break~%                fi~%            done~%            continue~%        fi~%" fn)
    (format stream "        [[ $w == -* ]] && seen=\"$seen ${w%%=*}\"~%")
    (format stream "        case \"$node/$w\" in~%")
    (loop for (keys action path) in (%walk-arms nodes)
          do (%bash-arm stream keys
                        (if (eq action :node)
                            (format nil "node=~a" (%sh-quote path))
                            "opt=$w")))
    (format stream "        esac~%    done~%")
    ;; --opt=value as one word (no = in COMP_WORDBREAKS).
    (format stream "    if [[ -z $opt && -z $ddash && $cur == --*=* ]]; then~%        opt=${cur%%=*} pre=${cur%%=*}= cur=${cur#*=}~%    fi~%")
    ;; Value of a pending option.
    (format stream "    if [[ -n $opt ]]; then~%        case \"$node/$opt\" in~%")
    (loop for (path . cmd) in nodes
          do (dolist (e (%value-options (%option-entries cmd)))
               (%bash-arm stream (mapcar (lambda (n) (format nil "~a/~a" path n))
                                         (getf e :names))
                          (%bash-value fn (getf e :value) (getf e :choices)))))
    (format stream "        esac~%        [[ -n $pre ]] && COMPREPLY=(\"${COMPREPLY[@]/#/$pre}\")~%        return 0~%    fi~%")
    ;; Option names.
    (format stream "    if [[ -z $ddash && $cur == -* ]]; then~%        case \"$node\" in~%")
    (loop for (path . cmd) in nodes
          do (%bash-arm stream (list path)
                        (format nil "words=;~{ ~a;~} COMPREPLY=($(compgen -W \"$words\" -- \"$cur\"))"
                                (loop for e in (%option-entries cmd)
                                      collect (format nil "~a_add ~a~:[~; r~]" fn (%sh-quote (%words (getf e :names)))
                                                      (getf e :repeat))))))
    (format stream "        esac~%        return 0~%    fi~%")
    ;; Subcommands / free arguments.
    (format stream "    case \"$node\" in~%")
    (loop for (path . cmd) in nodes
          do (multiple-value-bind (kind choices) (%argument-kind cmd)
               (unless (eq kind :none)
                 (%bash-arm stream (list path)
                            (if (eq kind :command)
                                (%bash-words (mapcar (lambda (s) (string (cli-command-name s)))
                                                     (cli-command-subcommands cmd)))
                                (%bash-value fn kind choices))))))
    (format stream "    esac~%    return 0~%}~%~%")
    (format stream "complete -F ~a ~a~%" fn (%sh-quote prog))))

;;; zsh

(defun %zsh-escape (text chars)
  (%quote-with text :escape chars))

(defun %zsh-action (kind choices label)
  (ecase kind
    (:any (format nil ":~a:" label))
    (:choice (format nil ":~a:(~{~a~^ ~})" label
                     (mapcar (lambda (c) (%zsh-escape c "\\ ()'\"")) choices)))
    (:file (format nil ":~a:_files" label))
    (:directory (format nil ":~a:_files -/" label))))

(defun %zsh-option-spec (e)
  "One _arguments word (already shell-quoted) for option entry E."
  (let* ((names (getf e :names))
         (value (getf e :value))
         (help (format nil "[~a]" (%zsh-escape (getf e :help) "\\[]")))
         (action (if (eq value :flag) ""
                     (%zsh-action value (getf e :choices) (getf e :label))))
         (suffixed (mapcar (lambda (n)
                             (cond ((eq value :flag) n)
                                   ((and (> (length n) 2) (string= "--" n :end2 2))
                                    (format nil "~a=" n))
                                   (t (format nil "~a+" n))))
                           names))
         (prefix (cond ((getf e :repeat) "*")
                       ((rest names) (format nil "(~{~a~^ ~})" names))
                       (t ""))))
    (if (rest names)
        (format nil "~a{~{~a~^,~}}~a"
                (if (string= prefix "") "" (%sh-quote prefix))
                (mapcar #'%sh-quote suffixed)
                (%sh-quote (concatenate 'string help action)))
        (%sh-quote (format nil "~a~a~a~a" prefix (first suffixed) help action)))))

(defun %zsh-fn (path)
  "zsh function for node PATH: _prog__sub__subsub."
  (format nil "_~{~a~^__~}" (mapcar #'%ident (uiop:split-string path :separator " "))))

(defun %zsh-node (stream path cmd)
  (let ((specs (mapcar #'%zsh-option-spec (%option-entries cmd))))
    (multiple-value-bind (kind choices) (%argument-kind cmd)
      (format stream "~a() {~%" (%zsh-fn path))
      (when (eq kind :command)
        (format stream "    local curcontext=$curcontext state state_descr line~%    typeset -A opt_args~%"))
      (format stream "    _arguments ~:[~;-C ~]-s \\~%" (eq kind :command))
      (dolist (s specs) (format stream "        ~a \\~%" s))
      (case kind
        (:command
         (format stream "        '1:command:->command' \\~%        '*::argument:->argument' && return 0~%")
         (format stream "    case $state in~%        command)~%            local -a commands~%            commands=(~%")
         (dolist (sub (cli-command-subcommands cmd))
           (format stream "                ~a~%"
                   (%sh-quote (format nil "~a:~a"
                                      (%zsh-escape (string (cli-command-name sub)) ":\\")
                                      (%one-line (cli-command-description sub))))))
         (format stream "            )~%            _describe -t commands command commands ;;~%")
         (format stream "        argument)~%            curcontext=${curcontext%:*:*}:~a-$words[1]:~%            case $words[1] in~%"
                 (%ident path))
         (dolist (sub (cli-command-subcommands cmd))
           (let ((name (string (cli-command-name sub))))
             (format stream "                (~a) ~a ;;~%" (%sh-quote name)
                     (%zsh-fn (format nil "~a ~a" path name)))))
         (format stream "            esac ;;~%    esac~%"))
        (:none (format stream "        && return 0~%"))
        (t (format stream "        ~a~%"
                   (%sh-quote (concatenate 'string "*" (%zsh-action kind choices "argument"))))))
      (format stream "}~%~%"))))

(defmethod write-completion ((shell (eql :zsh)) command stream &key prog-name)
  (let* ((prog (%prog-name command prog-name))
         (root (%zsh-fn prog)))
    (format stream "#compdef ~a~%# zsh completion for ~a, generated by cli-protocol~%~%" prog prog)
    (loop for (path . cmd) in (%completion-nodes command prog)
          do (%zsh-node stream path cmd))
    (format stream "if [[ $zsh_eval_context[-1] == loadautofunc ]]; then~%    ~a \"$@\"~%else~%    compdef ~a ~a~%fi~%"
            root root (%sh-quote prog))))

;;; fish

(defun %fish-quote (s)
  (%quote-with s :wrap #\' :escape "\\'"))

(defun %fish-value-flags (kind choices)
  (ecase kind
    (:any "-x")
    (:choice (format nil "-x -a ~a" (%fish-quote (%words choices))))
    (:file "-r -F")
    (:directory "-x -a '(__fish_complete_directories (commandline -ct))'")))

(defmethod write-completion ((shell (eql :fish)) command stream &key prog-name)
  (let* ((prog (%prog-name command prog-name))
         (fn (format nil "__~a_cli_node" (%ident prog)))
         (nodes (%completion-nodes command prog))
         (c (format nil "complete -c ~a" (%fish-quote prog))))
    (format stream "# fish completion for ~a, generated by cli-protocol~%~%" prog)
    (format stream "function ~a~%    set -l tokens (commandline -opc)~%    set -e tokens[1]~%    set -l node ~a~%    set -l opt~%" fn (%fish-quote prog))
    (format stream "    for w in $tokens~%        if test -n \"$opt\"~%            set opt~%            continue~%        end~%")
    (format stream "        set -l key \"$node/$w\"~%")
    (let ((first t))
      (flet ((arm (keys body)
               (format stream "        ~:[else if~;if~] contains -- $key ~{~a~^ ~}~%            ~a~%"
                       first (mapcar #'%fish-quote keys) body)
               (setf first nil)))
        (loop for (keys action path) in (%walk-arms nodes)
              do (arm keys (if (eq action :node)
                               (format nil "set node ~a" (%fish-quote path))
                               "set opt $w")))
        (unless first (format stream "        end~%"))))
    (format stream "    end~%    test \"$node\" = \"$argv[1]\"~%end~%~%")
    (format stream "~a -f~%" c)
    (loop for (path . cmd) in nodes
          for cond = (%fish-quote (format nil "~a ~a" fn (%fish-quote path)))
          do (dolist (sub (cli-command-subcommands cmd))
               (format stream "~a -n ~a -a ~a -d ~a~%" c cond
                       (%fish-quote (string (cli-command-name sub)))
                       (%fish-quote (%one-line (cli-command-description sub)))))
             (dolist (e (%option-entries cmd))
               (format stream "~a -n ~a~{ ~a~}~@[ ~a~] -d ~a~%" c cond
                       (loop for n in (getf e :names)
                             collect (if (string= "--" n :end2 (min 2 (length n)))
                                         (format nil "-l ~a" (%fish-quote (subseq n 2)))
                                         (format nil "-s ~a" (%fish-quote (subseq n 1)))))
                       (unless (eq (getf e :value) :flag)
                         (%fish-value-flags (getf e :value) (getf e :choices)))
                       (%fish-quote (getf e :help))))
             (multiple-value-bind (kind choices) (%argument-kind cmd)
               (case kind
                 (:file (format stream "~a -n ~a -F~%" c cond))
                 (:directory (format stream "~a -n ~a -a '(__fish_complete_directories (commandline -ct))'~%" c cond))
                 (:choice (format stream "~a -n ~a -a ~a~%" c cond (%fish-quote (%words choices)))))))))

;;; PowerShell (5.1+, pwsh)

(defun %ps-quote (s)
  (%quote-with s :wrap #\' :replace '((#\' . "''"))))

(defun %ps-array (strings)
  (format nil "@(~{~a~^, ~})" (mapcar #'%ps-quote strings)))

(defparameter *powershell-completer-body* "
    $node = ~a; $pending = $null; $ddash = $false; $seen = @()
    $words = @($commandAst.CommandElements | Select-Object -Skip 1 |
        Where-Object { $_.Extent.EndOffset -lt $cursorPosition } |
        ForEach-Object { $_.Extent.Text })
    foreach ($w in $words) {
        if ($pending) { $pending = $null; continue }
        if ($ddash) { continue }
        if ($w -ceq '--') { $ddash = $true; continue }
        $n = $tree[$node]
        if ($n.Commands | Where-Object { $_.Name -ceq $w }) { $node = \"$node $w\"; continue }
        $o = $n.Options | Where-Object { $_.Names -ccontains $w }
        if ($o) {
            if (-not $o.Repeat) { $seen += $o.Names }
            if ($o.Value -ne 'flag') { $pending = $o }
        }
    }
    $n = $tree[$node]
    $match = { param($s) $s.StartsWith($wordToComplete, [StringComparison]::Ordinal) }
    $values = {
        param($kind, $choices)
        switch ($kind) {
            'choice' {
                $choices | Where-Object { & $match $_ } | ForEach-Object {
                    [System.Management.Automation.CompletionResult]::new($_, $_, 'ParameterValue', $_) }
            }
            'file' { [System.Management.Automation.CompletionCompleters]::CompleteFilename($wordToComplete) }
            'directory' {
                [System.Management.Automation.CompletionCompleters]::CompleteFilename($wordToComplete) |
                    Where-Object { $_.ResultType -eq 'ProviderContainer' }
            }
        }
    }
    if ($pending) { return & $values $pending.Value $pending.Choices }
    if (-not $ddash -and $wordToComplete.StartsWith('-')) {
        return $n.Options |
            Where-Object { -not ($_.Names | Where-Object { $seen -ccontains $_ }) } |
            ForEach-Object {
                $help = $_.Help
                $_.Names | Where-Object { & $match $_ } | ForEach-Object {
                    [System.Management.Automation.CompletionResult]::new($_, $_, 'ParameterName', $(if ($help) { $help } else { $_ })) }
            }
    }
    $n.Commands | Where-Object { & $match $_.Name } | ForEach-Object {
        [System.Management.Automation.CompletionResult]::new($_.Name, $_.Name, 'ParameterValue', $(if ($_.Help) { $_.Help } else { $_.Name })) }
    & $values $n.Args $n.ArgChoices
}
")

(defmethod write-completion ((shell (eql :powershell)) command stream &key prog-name)
  (let ((prog (%prog-name command prog-name)))
    (format stream "# PowerShell completion for ~a, generated by cli-protocol~%~%" prog)
    (format stream "Register-ArgumentCompleter -Native -CommandName ~a -ScriptBlock {~%" (%ps-quote prog))
    (format stream "    param($wordToComplete, $commandAst, $cursorPosition)~%    $tree = @{~%")
    (loop for (path . cmd) in (%completion-nodes command prog)
          do (multiple-value-bind (kind choices) (%argument-kind cmd)
               (format stream "        ~a = @{~%            Commands = @(~%" (%ps-quote path))
               (dolist (sub (cli-command-subcommands cmd))
                 (format stream "                @{ Name = ~a; Help = ~a }~%"
                         (%ps-quote (string (cli-command-name sub)))
                         (%ps-quote (%one-line (cli-command-description sub)))))
               (format stream "            )~%            Options = @(~%")
               (dolist (e (%option-entries cmd))
                 (format stream "                @{ Names = ~a; Help = ~a; Value = ~a; Choices = ~a; Repeat = $~:[false~;true~] }~%"
                         (%ps-array (getf e :names))
                         (%ps-quote (getf e :help))
                         (%ps-quote (string-downcase (getf e :value)))
                         (%ps-array (getf e :choices))
                         (getf e :repeat)))
               (format stream "            )~%            Args = ~a; ArgChoices = ~a~%        }~%"
                       (%ps-quote (string-downcase kind)) (%ps-array choices))))
    (format stream "    }")
    (format stream *powershell-completer-body* (%ps-quote prog))))
