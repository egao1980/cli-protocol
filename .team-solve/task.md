---
system: cli-protocol
test-system: cli-protocol/tests
brief: ../cl-stack/docs/capabilities/cli.md
---

# Completion model, exported (cli-protocol#27)

`write-completion` is exported so another system can add a shell, but the model every writer needs is internal (`%completion-nodes`, `%option-entries`, `%argument-kind`, plists read with `getf`), and `completion-shells` is a literal list. Export the model and a shell registry; the four built-in writers use the readers.

Sealed tests: `tests/completion-model-test.lisp` (3 deftests, all failing now; the 53 existing ones pass and must stay green, the gold scripts unchanged). The exports are already in `src/package.lisp`; nothing is implemented.

## Brief section (to add to `cl-stack/docs/capabilities/cli.md` in a docs PR when this lands)

### Completion model (0.6.0)

```lisp
(stack-cli:completion-nodes command &optional prog-name) ; → list of completion-node, depth first
(stack-cli:completion-node-path node)             ; "prog sub subsub"
(stack-cli:completion-node-command node)          ; the cli-command
(stack-cli:completion-node-entries node)          ; list of completion-entry
(stack-cli:completion-node-argument-kind node)    ; :command :file :directory :choice :none
(stack-cli:completion-node-argument-choices node) ; strings, or NIL
(stack-cli:completion-entry-names e)    ; ("--long" "-s")
(stack-cli:completion-entry-label e)    ; long name, or "value"
(stack-cli:completion-entry-help e)     ; first line of the help, trimmed
(stack-cli:completion-entry-value e)    ; :flag :any :choice :file :directory
(stack-cli:completion-entry-choices e)  ; strings
(stack-cli:completion-entry-repeat-p e) ; T for :list / :counter
(stack-cli:register-completion-shell :tcsh :aliases '(:csh)) ; → :TCSH
(defmethod stack-cli:write-completion ((shell (eql :tcsh)) command stream &key prog-name) ...)
```

## Locked decisions

1. `completion-node` and `completion-entry` are classes (`defclass`) with the readers above. Constructors are not exported. Same values the internals give today (the tests freeze them):
   - Nodes depth first; PATH is the names joined by one space, the root spelled PROG-NAME, which defaults to the command's name.
   - Entries: the declared options in order (options with neither long nor short name left out), then `--help` (label `help`, help `Show usage and exit`, value `:flag`), then `--version` (label `version`, help `Show the version and exit`) when the command has a version. Built-ins have no choices and repeat-p NIL.
   - Value: `:flag` when the kind takes no value (`option-takes-value-p`), else `:choice` with choices, else the option's `:complete` (`:file` / `:directory`), else `:any`. Choices are the strings (car of a `(string . value)` choice).
   - Argument kind: `:command` when the command has subcommands, else `:file` / `:directory`, `:choice` with the strings for a list, else `:none`.
2. `register-completion-shell (name &key aliases)` is a function, not a macro. NAME and ALIASES are keywords. Returns NAME. Registering a name again replaces its aliases and keeps its place.
3. `completion-shells` lists registered names in registration order, the built-ins first: `(:bash :zsh :fish :powershell)`. Aliases are not listed. `:powershell` has aliases `:pwsh :ps :ps1`.
4. `emit-completion` resolves SHELL (keyword or string, any case) through names and aliases, then calls `write-completion` with the name. The unknown-shell `cli-usage-error` (with its `use-value` restart) lists `completion-shells`.
5. The bash, zsh, fish and PowerShell writers use the readers (no `getf` on entry plists). Gold scripts in `tests/completion/` stay byte-identical.

## Not in this slice

- Dynamic completion (#17, contract on `agent/dynamic-completion-contract-9b42`) adds fields on top of this model; it lands after this one.
- A typed `cli-unknown-shell` condition.

## Done when

`check-feature.sh --verify` exits 0: all of `cli-protocol/tests` green on a fresh image, sealed files unchanged. Then version 0.6.0 (cli-protocol only; the backends do not change), README note under "Shell completion", brief PR on cl-stack, demo in `cl-stack-demos/harness/cli-completion/` (a small shell defined outside cli-protocol with the exports, listed by `completion-shells`, plus the unknown-shell error path with its `use-value` restart).
