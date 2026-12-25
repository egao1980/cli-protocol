---
system: cli-protocol
test-system: cli-protocol/tests
brief: ../cl-stack/docs/capabilities/cli.md
---

# Dynamic completion (cli-protocol#17)

Values computed at TAB time, as Click's `shell_complete`. Sealed tests: `tests/dynamic-completion-test.lisp` (10 deftests, all failing now; the 38 existing ones pass and must stay green). The exports are already in `src/package.lisp`; nothing is implemented.

## Brief section (to add to `cl-stack/docs/capabilities/cli.md` in a docs PR when this lands)

### Dynamic completion (0.5.0)

```lisp
(stack-cli:complete-words command words)   ; → list of (kind value help)
(stack-cli:make-option ... :complete (lambda (incomplete) '("a" ("b" . "help b"))))
(stack-cli:make-command ... :arguments (lambda (incomplete) ...))
(stack-cli:emit-completion app :bash :dynamic t) ; script calls the program back
```

## Locked decisions

1. `complete-words (command words)`: WORDS is Click's COMP_WORDS: program name first, last element the word being completed (`""` after a space). Returns a list of `(kind value help)`: kind `:plain`, `:file` or `:dir`; help a string or NIL.
   - `:file` / `:dir` values give one item `(:file "" nil)` / `(:dir "" nil)`; the shell lists paths.
   - Same answers as Click 8.5 on the tree in `tests/completion/click_reference.py`: all 23 frozen cases in `click-bash.sexp`, including Click's rule that options already given are not offered again (except `:list` and `:counter` kinds).
   - Option names only when the incomplete word starts with `-`. `--help` everywhere, `--version` where the command has a version (as the static scripts).
   - Subcommand help: first line of its description. Option-name help: the option's help.
2. Callbacks: option `:complete` and command `:arguments` take a function designator besides `:file`, `:directory` and a list. Called with one argument, the incomplete word. Returns strings or `(value . help)` conses. `complete-words` keeps only values that start with the incomplete word, in the callback's order.
3. A callback that signals an error: `complete-words` signals `cli-completion-error` (a `cli-error`; reader `cli-completion-error-cause` = the original condition) with a `continue` restart that drops that source and returns the other items.
4. Callback entry point in `run` (so `main` too), checked before parsing: environment `_<PROG>_COMPLETE` (PROG = command name upcased, `-` → `_`) set to a shell name (`bash`, `zsh`, `fish`, `powershell`); `COMP_WORDS` = the command line as one string; `COMP_CWORD` = index of the word being completed. Split `COMP_WORDS` with `process-protocol:parse-command-line` `:syntax :posix` (first-party dependency, allowed); a missing word at `COMP_CWORD` is `""`.
   - Output on `*standard-output*`: one line per item, `KIND<TAB>VALUE<TAB>HELP` (kind `plain` / `file` / `dir`, help empty when NIL), same format for every shell.
   - The handler is not called; `run` signals `cli-completion-requested` (a `cli-exit`, code 0). `main` exits 0.
   - Variable unset or empty: `run` behaves as before.
5. `emit-completion ... :dynamic t` (default NIL keeps today's static scripts and gold files unchanged): bash, zsh, fish and PowerShell scripts that call the program with `_<PROG>_COMPLETE=<shell>`, `COMP_WORDS`, `COMP_CWORD` and render the lines. The tree is not written into a dynamic script.

## Not in this slice

- Callback context (options parsed so far): later, as a second optional argument.
- Live shell runs of the dynamic scripts need a built executable; optional. If added, skip when the shell is missing (as `completion-*-live`).
- Static scripts hiding given options (#16) stays separate.

## Done when

`check-feature.sh --verify` exits 0: all of `cli-protocol/tests` green on a fresh image, sealed files unchanged. Then version 0.5.0 (cli-protocol; backends only if they change), README section, brief PR on cl-stack, demo in `cl-stack-demos/harness/` (a CLI with a callback completing from runtime state, plus the error path with its `continue` restart).
