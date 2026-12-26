(defpackage #:cli-protocol
  (:use #:cl)
  (:nicknames #:stack-cli)
  (:export #:cli-error
           #:cli-parse-error
           #:cli-usage-error
           #:cli-exit
           #:cli-help-requested
           #:cli-version-requested
           #:cli-exit-command-name
           #:cli-error-message
           #:cli-exit-code

           #:*cli-backend*
           #:*cli-option-styles*
           #:cli-backend

           #:cli-option
           #:cli-option-name
           #:cli-option-short
           #:cli-option-long
           #:cli-option-kind
           #:cli-option-default
           #:cli-option-required
           #:cli-option-env
           #:cli-option-help
           #:cli-option-key
           #:cli-option-backend

           #:cli-command
           #:cli-command-name
           #:cli-command-description
           #:cli-command-version
           #:cli-command-options
           #:cli-command-subcommands
           #:cli-command-handler
           #:cli-command-backend

           #:backend-native-command
           #:backend-native-option
           #:backend-parse
           #:backend-run
           #:backend-format-usage

           #:normalize-argv
           #:resolve-option-styles
           #:make-option
           #:make-command
           #:parse
           #:run
           #:main
           #:format-usage
           #:get-option
           #:cli-option-choices
           #:cli-option-complete
           #:cli-command-arguments
           #:emit-completion
           #:write-completion
           #:completion-shells
           #:option-takes-value-p
           #:env-boolean
           #:option-env-value
           #:cli-parse-error-cause
           #:with-parse-errors
           #:cli-missing-option
           #:cli-missing-option-option
           #:check-required-options
           #:option-help-text
           #:normalize-token
           #:make-option-index
           #:index-option
           #:option-index
           #:option-kind
           #:option-repeatable-p
           #:cli-no-backend
           #:cli-unknown-style
           #:cli-unknown-style-styles
           #:cli-no-handler
           #:cli-no-handler-command
           #:cli-invalid-choice
           #:cli-invalid-choice-value
           #:cli-invalid-choice-choices
           #:cli-invalid-choice-option
           #:check-choice
           #:completion-nodes
           #:completion-node
           #:completion-node-path
           #:completion-node-command
           #:completion-node-entries
           #:completion-node-argument-kind
           #:completion-node-argument-choices
           #:completion-entry
           #:completion-entry-names
           #:completion-entry-label
           #:completion-entry-help
           #:completion-entry-value
           #:completion-entry-choices
           #:completion-entry-repeat-p
           #:register-completion-shell
           #:complete-words
           #:cli-completion-requested
           #:cli-completion-error
           #:cli-completion-error-cause
           #:closest-name))

(in-package #:cli-protocol)
