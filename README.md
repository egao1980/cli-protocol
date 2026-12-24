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
- New dialect: a `stack-cli:normalize-token` method on its style keyword, listed in `:styles`.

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
- `--help` is offered everywhere, `--version` where the command has a version.
- An unknown shell signals `cli-usage-error` with a `use-value` restart.
- Tests: gold scripts in `tests/completion/`; bash (also macOS `/bin/bash` 3.2), zsh and pwsh run them when installed. `CLI_PROTOCOL_UPDATE_GOLD=1 cl-repo test` rewrites the gold.

Differences from Click 8.5 (`tests/completion/click_reference.py`, same tree, 23 cases):
- Click's scripts call the program back at TAB time; these are static.
- Options already given are not offered again (`:list` / `:counter` are), as in Click: bash and PowerShell scripts; zsh's `_arguments` does it itself; fish still offers them.
- bash: 23 of 23 agree. pwsh: 19 of 23 — PowerShell falls back to path completion when a native completer returns nothing.
