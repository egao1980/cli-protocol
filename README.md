# cli-protocol

CLOS CLI protocol for [cl-stack](https://github.com/egao1980/cl-stack): define commands/options, parse `argv` (POSIX ∪ PowerShell ∪ CMD), run handlers.

| System | Role |
|--------|------|
| `cli-protocol` (`stack-cli`) | Protocol + `normalize-argv` |
| `cli-backend-clingon` | Default (subcommands) |
| `cli-backend-adopt` | Alternate (flat) |

```lisp
(asdf:load-system "cli-backend-clingon")
(stack-cli:run *app* :argv '("greet" "-Count" "2" "ada")) ; PowerShell wire
```

Brief: `cl-stack/docs/capabilities/cli.md`

## Built-in `--help` / `--version`

Both backends add `--help` and `--version` to every command (with clingon a command cannot define its own). The protocol reports them instead of printing and exiting:

- `stack-cli:parse` → the options plist gets `:help t` / `:version t` when the flag was given on the matched command or a parent. Nothing is printed; required-option checks are skipped for that command.
- `stack-cli:run` → writes the usage (or the version line) to `*standard-output*` and signals `cli-help-requested` / `cli-version-requested` (both `cli-exit`, code 0, reader `cli-exit-command-name`) instead of calling the handler. `stack-cli:main` exits 0.

## Option values

A token after a known value-taking option is its value, verbatim: `--name -x`, `-n /etc/hosts`, `-Name -Verbose` and `/Name /x` are not rewritten as options. For unknown options the dialect heuristics still apply.

- `:env "VAR"` (or a list): argv wins, then the first set variable, then `:default`. For a flag, `0`, `false`, `no`, `off` and empty are false (`stack-cli:env-boolean`).
- `:required t`: no value from argv, env or default → `cli-missing-option` (a `cli-parse-error`, exit 2; reader `cli-missing-option-option`). Skipped with `--help` / `--version`. Usage marks it `(required)`.
- `run` wraps only parsing: a backend error becomes `cli-parse-error` with the original in `cli-parse-error-cause`; the handler's own conditions reach the caller unchanged (`main` exits 1).
- A subcommand's handler sees the options of its parents too, as `parse` reports them.
- `parse` → `(values options free-args subcommand-path)` (0.9.0, cli-backend-clingon 0.6.0). The path names the matched subcommand: `("remote" "add")`, or `NIL` for the command itself. A word that is no subcommand is in `free-args`.
- New dialect: a `stack-cli:normalize-token` method on its style keyword, listed in `:styles`.
- `:kind` is an `option-kind`: `:string` (default) `:integer` `:boolean` `:choice` `:enum` `:list` `:flag` `:boolean/true` `:boolean/false` `:counter`. Anything else is a `type-error` at `make-option`. `option-takes-value-p` / `option-repeatable-p` take an option or a kind.
- A bad `:choice` / `:enum` value → `cli-invalid-choice` (a `cli-parse-error`; readers `-value`, `-choices`, `-option`), with a `use-value` restart.

## Conditions

- `cli-exit` (`cli-help-requested`, `cli-version-requested`) is a `serious-condition`, not an `error`: an `(error …)` clause does not catch a clean exit.
- `cli-error` → `cli-parse-error` (`cli-missing-option`, `cli-invalid-choice`), `cli-usage-error` (`cli-no-backend`, `cli-unknown-style`, `cli-no-handler`).
- `cli-no-backend`: no `:backend` and `*cli-backend*` is NIL; `use-value` supplies one.

## Suggestions

`(stack-cli:closest-name "lips" '("lisp" "system"))` → `"lisp"`: the name a user most likely meant, for an "unknown option" message. The start of a name counts (`cov` → `coverage`). NIL when nothing is near.

## Writing a backend

Subclass `cli-backend` and define `backend-native-option` (backend, finished `cli-option`) and `backend-native-command` (backend, finished `cli-command`), each returning the native object, plus `backend-parse` (its third value is the subcommand path), `backend-run` and `backend-format-usage`. `make-option` / `make-command` fill in the key, long name and help; `format-usage` adds the dialect line. Choice values go through `check-choice`.

## Shell completion

`emit-completion` writes a static completion script from the command tree: subcommands, options, choices, file and directory values.

```lisp
(stack-cli:make-option :name "format" :long "format" :kind :choice
                       :choices '("json" "yaml"))        ; value choices
(stack-cli:make-option :name "config" :long "config" :complete :file) ; or :directory
(stack-cli:make-command :name "build" :arguments :file ...) ; free args: :file, :directory, or a list
(stack-cli:emit-completion *app* :bash)  ; → string; :stream t prints; :prog-name overrides
```

| Shell | Install |
|-------|---------|
| `:bash` (3.2+) | `source <(app completion bash)` or `/etc/bash_completion.d/app` |
| `:zsh` | file `_app` on `$fpath`, or `source` after `compinit` |
| `:fish` | `~/.config/fish/completions/app.fish` |
| `:powershell` | `app completion powershell \| Out-String \| Invoke-Expression` |

- Options complete in POSIX spelling; every dialect accepts them.
- bash: `--opt=value` completes as one word too (when `=` is not in `COMP_WORDBREAKS`), and stacked short flags (`-vq`, `-vf VALUE`) are read like separate ones.
- `--help` is offered everywhere, `--version` where the command has a version.
- An unknown shell signals `cli-usage-error` with a `use-value` restart. The message lists `(completion-shells)`.
- Shell names and aliases are keywords or strings, any case: `:pwsh`, `"ps"`, `"PS1"` all mean `:powershell`.
- Tests: gold scripts in `tests/completion/`; bash (also macOS `/bin/bash` 3.2), zsh and pwsh run them when installed. `CLI_PROTOCOL_UPDATE_GOLD=1 cl-repo test` rewrites the gold.

Differences from Click 8.5 (`tests/completion/click_reference.py`, same tree, 23 cases):
- Click's scripts call the program back at TAB time; these are static (see Dynamic completion below for call-back scripts).
- Options already given are not offered again (`:list` / `:counter` are), as in Click: bash and PowerShell scripts; zsh's `_arguments` does it itself; fish still offers them.
- bash: 23 of 23 agree. pwsh: 19 of 23 — PowerShell falls back to path completion when a native completer returns nothing.

### Another shell (0.7.0)

The model the built-in writers read is exported. A new shell is a `write-completion` method plus one registration:

```lisp
(defmethod stack-cli:write-completion ((shell (eql :lines)) command stream &key prog-name)
  (dolist (node (stack-cli:completion-nodes command prog-name)) ; depth first
    (format stream "~a [~(~a~)]~{ ~a~}~%"
            (stack-cli:completion-node-path node)          ; "prog sub"
            (stack-cli:completion-node-argument-kind node) ; :command :file :directory :choice :none
            (loop for e in (stack-cli:completion-node-entries node)
                  append (stack-cli:completion-entry-names e)))))

(stack-cli:register-completion-shell :lines :aliases '(:ln)) ; → :LINES
(stack-cli:emit-completion *app* "ln")
```

- Node readers: `completion-node-path`, `-command`, `-entries`, `-argument-kind`, `-argument-choices`.
- Entry readers: `completion-entry-names`, `-label`, `-help` (first line), `-value` (`:flag :any :choice :file :directory`), `-choices`, `-repeat-p`.
- `completion-shells` lists names in registration order, built-ins first. Registering a name again replaces its aliases and keeps its place. A name wins over an alias.

## Dynamic completion

Values computed at TAB time, as Click's `shell_complete`.

```lisp
(stack-cli:make-option :name "branch" :long "branch"
                       :complete (lambda (incomplete) (list "main" '("dev" . "work branch"))))
(stack-cli:make-command :name "app" :arguments (lambda (incomplete) ...) ...)
(stack-cli:complete-words *app* '("app" "--branch" "ma"))  ; → ((:plain "main" nil))
(stack-cli:emit-completion *app* :bash :dynamic t)        ; script calls the program back
```

- `complete-words (command words)`: WORDS as Click's COMP_WORDS (program name first, the word being completed last, `""` after a space). Items `(kind value help)`: kind `:plain`, `:file` or `:dir` (`:file` / `:dir` come as one `("" nil)` item: the shell lists paths).
- Same answers as Click 8.5 on the 23 cases, including options already given not offered again (except `:list` / `:counter`).
- Callbacks: option `:complete` and command `:arguments` take a function designator (one argument, the incomplete word) returning strings or `(value . help)` conses. Values are kept when they start with the incomplete word, in the callback's order.
- A callback error signals `cli-completion-error` (a `cli-error`, reader `cli-completion-error-cause`) with a `continue` restart that drops that source.
- `run` (so `main`) checks `_<PROG>_COMPLETE` first (command name upcased, `-` → `_`). Set to a shell name: it reads `COMP_WORDS` (the line, split as POSIX words by `process-protocol:parse-command-line`) and `COMP_CWORD` (index of the word being completed), writes `KIND<TAB>VALUE<TAB>HELP` lines, and signals `cli-completion-requested` (a `cli-exit`, code 0) without calling the handler. A failing callback is dropped there.
- `emit-completion ... :dynamic t`: bash, zsh, fish and PowerShell scripts that call the program back. The tree is not in the script. Default NIL keeps the static scripts.
- Not yet: words before the cursor are read in POSIX spelling only (no `-Count` / `/Count`), short clusters (`-vc`) are not split, callbacks get no parsed-so-far context.
