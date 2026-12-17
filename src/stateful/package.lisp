;;;; package.lisp --- the package of the stateful layer

(defpackage #:test.check.stateful
  (:use #:common-lisp)
  (:local-nicknames (#:tc #:test.check)
                    (#:gen #:test.check.generators))
  ;; A step is one line of a test case (PLAN 5.2); CL:STEP stays reachable
  ;; under its package prefix.
  (:shadow #:step)
  (:export
   ;; Protocol (5.1)
   #:model
   #:command
   #:initial-state
   #:weight
   #:arguments
   #:precondition
   #:execute
   #:next-state
   #:postcondition
   #:invariant
   #:expected-condition-p
   #:state-equal
   #:callouts
   #:setup
   #:cleanup
   #:call-with-context
   #:call-in-worker
   #:*context*
   #:context
   #:with-context
   #:update
   ;; Prototypes and registration
   #:model-prototype
   #:command-prototype
   #:register-command
   #:unregister-command
   #:remove-command
   #:remove-model
   #:move-command
   #:registered-commands
   #:registered-weight
   ;; Command instances
   #:command-name
   #:command-argument-names
   #:command-arguments
   #:command-argument
   #:command-answers
   #:command-with-answers
   #:answer
   #:copy-command
   #:make-command
   #:invalid-command
   #:invalid-command-name
   #:invalid-command-arguments
   #:invalid-command-reason
   ;; Specification errors
   #:specification-error
   #:specification-error-kind
   #:specification-error-message
   #:specification-error-phase
   #:specification-error-operation
   #:specification-error-command
   #:specification-error-state
   #:specification-error-datum
   #:specification-error-cause
   #:specification-error-hint
   #:call-with-specification-errors
   #:with-specification-errors
   ;; Symbolic values (5.2)
   #:var
   #:make-var
   #:var-p
   #:var-id
   #:symbolic-call
   #:symbolic-call-p
   #:symbolic-call-function
   #:symbolic-call-arguments
   #:call
   #:symbolic-p
   #:step
   #:make-step
   #:copy-step
   #:step-p
   #:step-var
   #:step-command
   #:step-callouts
   #:step-buffer
   #:environment
   #:make-environment
   #:environment-p
   #:environment-parent
   #:environment-bind
   #:environment-lookup
   #:environment-bound-p
   #:environment-bindings
   #:environment-absorb
   #:resolve
   #:variables-of
   #:unbound-variables
   #:uses-unbound-variable-p
   #:signalled
   #:make-signalled
   #:signalled-p
   #:signalled-condition
   #:signalled-type
   ;; Data forms (5.4) and hashing (5.6)
   #:data-form
   #:load-data-form
   #:command-data-form
   #:load-command-data-form
   #:step-data-form
   #:load-step-data-form
   #:unwritable-value
   #:unwritable-value-datum
   #:malformed-data-form
   #:malformed-data-form-form
   #:symbolic-hash
   ;; Interleavings (5.7)
   #:check-interleavings
   #:repair-interleavings
   #:interleaving-failure
   #:interleaving-failure-p
   #:interleaving-failure-kind
   #:interleaving-failure-step
   #:interleaving-failure-variable
   #:interleaving-failure-order
   #:interleaving-failure-state
   #:outcome
   #:make-outcome
   #:outcome-p
   #:outcome-step
   #:outcome-command
   #:outcome-result
   #:find-interleaving
   #:*speculate-function*
   #:linearization
   #:linearization-p
   #:linearization-found-p
   #:linearization-order
   #:linearization-final-state
   #:linearization-rejections
   #:rejection
   #:rejection-p
   #:rejection-order
   #:rejection-outcome
   #:rejection-reason
   #:rejection-records
   #:rejection-state
   ;; Command sequences (5.4)
   #:commands
   #:one-of-known
   #:command-sequence
   #:sequence-model
   #:sequence-steps
   #:sequence-initial-state
   #:sequence-initial-state-given-p
   #:sequence-stuck-p
   #:sequence-fault
   #:sequence-fault-step
   #:sequence-length
   ;; Sequential execution (5.5)
   #:run-commands
   #:execute-sequence
   #:catching
   #:command-timeout
   #:*step-hook*
   #:execution
   #:execution-p
   #:execution-sequence
   #:execution-trace
   #:execution-environment
   #:execution-state
   #:execution-symbolic-state
   #:execution-context
   #:execution-trace-p
   #:execution-trace-sequence
   #:execution-trace-entries
   #:execution-trace-failure
   #:execution-trace-environment
   #:execution-trace-state
   #:execution-trace-passed-p
   #:trace-entry
   #:trace-entry-p
   #:trace-entry-step
   #:trace-entry-command
   #:trace-entry-result
   #:trace-entry-executed
   #:trace-entry-seconds
   #:trace-entry-verdict
   #:trace-entry-records
   #:trace-entry-message
   #:trace-entry-condition
   #:trace-entry-state-before
   ;; Shrinking (5.6)
   #:*resynchronise*
   ;; Reports (5.10)
   #:write-sequence-form
   #:stuck-ratio
   #:command-frequencies
   ;; Sugar (5.3)
   #:defmodel
   #:defcommand
   #:state
   #:command-function-name
   #:command-definition-error
   #:command-definition-error-message
   ;; Defined by later files: parallel runs, mocking, stepper.
   #:parallel-commands
   #:run-parallel-commands
   ;; Parallel runs (5.7)
   #:parallel-case
   #:parallel-case-prefix
   #:parallel-case-branches
   #:discard-ratio
   #:concurrent-ratio
   #:abandoned-threads
   #:parallel-execution
   #:parallel-execution-p
   #:parallel-execution-case
   #:parallel-execution-kind
   #:parallel-execution-passed-p
   #:parallel-execution-repetition
   #:parallel-execution-repetitions
   #:parallel-execution-sequential-trace
   #:parallel-execution-prefix-trace
   #:parallel-execution-branches
   #:parallel-execution-order
   #:parallel-execution-rejections
   #:parallel-execution-rejection-count
   #:parallel-execution-message
   #:signals
   #:with-answers
   #:_
   #:step-through
   ;; Mocking (5.8)
   #:expected-calls
   #:mocked-functions
   #:mock
   #:defmock
   #:mock-call
   #:mock-failure
   #:mock-failure-kind
   #:mock-failure-message
   ;; Stepper (5.9)
   #:stepper-stop
   #:stepper-stop-phase
   #:stepper-stop-index
   #:stepper-stop-step
   #:stepper-stop-command
   #:stepper-stop-state
   #:stepper-stop-entry
   #:next
   #:run-to-failure
   #:step-into
   #:restart-from-start
   #:skip
   #:use-arguments
   #:inspect-model
   #:stop-stepping
   #:make-trace-hook)
  (:documentation
   "Stateful, model-based testing in the style of Quviq's eqc_statem.

A model is a CLOS class whose instances are pure state values; a command is
a CLOS class whose slots are the arguments of one call to the system under
test.  The generic functions of this package describe how commands are
generated, executed and judged.  Users reach it through the package-local
nickname ST."))
