;;;; package.lisp --- packages of the core system

(defpackage #:test.check.generators
  (:documentation
   "The generator library of test-check.

Meant to be reached through a package-local nickname such as GEN.  The
package uses nothing, because many of its names (LIST, INTEGER, LET, ...)
are also names of COMMON-LISP.")
  (:use)
  (:export
   ;; Protocol
   #:generator #:generator-p #:make-generator #:draw #:generate #:sample
   ;; Primitive
   #:return #:boolean #:integer #:natural #:ratio #:float #:double
   #:character #:element
   ;; Text
   #:string #:ascii-string #:symbol #:keyword #:octets
   ;; Collections
   #:list #:vector #:tuple #:plist #:alist #:hash-table #:set #:shuffle
   #:subsequence
   ;; Combinators
   #:fmap #:bind #:such-that #:one-of #:frequency #:weighted #:sized
   #:resize #:scale #:recursive #:no-shrink
   ;; Syntax
   #:let
   ;; Types
   #:of-type #:type-generator))

(defpackage #:test.check.impl
  (:documentation
   "Operations that depend on the Lisp implementation and that the other
systems of test-check need.  For internal use: this is not an interface
for users of the library.  Everything here is defined in src/impl.lisp,
the one file that may hold implementation-specific code (D8), and has a
portable fallback.")
  (:use)
  (:export #:monotonic-nanoseconds
           #:function-declaimed-inline-p
           #:package-locked-p
           #:stepper-support
           #:debugger-disabled-p
           #:backtrace-string
           #:set-function-documentation))

(defpackage #:test.check
  (:documentation
   "Property-based testing with choice-sequence shrinking.

Meant to be reached through a package-local nickname such as TC.")
  (:use #:common-lisp)
  (:local-nicknames (#:gen #:test.check.generators)
                    (#:impl #:test.check.impl))
  (:export
   ;; Random numbers
   #:case-seed-at
   ;; Sources and choices
   #:source #:draw-choice #:draw-boolean #:with-span #:reject
   #:catch-rejection #:*max-choices*
   #:make-replay-source #:make-child-source #:source-choices
   #:source-snapshot-spans #:source-replaying-p #:replay-generator
   #:choices #:choices< #:hash-choices #:hash-string #:combine-hashes
   ;; Pinned values
   #:pin
   #:validate-pinned-value #:shrink-pinned-value #:pinned-value-less-p
   #:pinned-value-hash #:pinned-value-equal #:print-pinned-value
   #:pinned-value-data-form #:plain-data-p
   #:load-pinned-value #:stale-entry #:stale-entry-reason
   #:shrink-choices
   ;; Properties
   #:defproperty #:for-all #:property #:find-property #:property-name
   #:check #:result #:result-passed-p #:result-failure #:result-failures
   #:result-property #:result-seed #:result-cases #:result-rejected
   #:result-statistics #:result-warnings #:result-entry-statuses
   #:result-datum
   #:*default-cases* #:*default-max-size* #:*default-shrink-attempts*
   #:*default-shrink-seconds* #:*signalled-condition-type*
   #:*break-on-failure* #:*reporter*
   ;; Assertions
   #:is #:is= #:is< #:assume
   #:with-assertion-scope #:define-assertion-operator
   #:assertion-operator-p #:record-assertion
   #:assertion-record #:assertion-record-form #:assertion-record-operator
   #:assertion-record-arguments #:assertion-record-message
   #:assertion-record-detail #:assertion-record-failure-class
   ;; The running case
   #:observe #:run-datum #:mark-nondeterministic #:shrinking-p #:shrinking-signature #:current-case-seed
   #:current-size
   ;; Statistics
   #:classify #:collect #:cover
   ;; Failures
   #:failure #:falsified #:signalled #:timeout #:gave-up #:flaky #:overrun
   #:insufficient-coverage
   #:failure-class #:failure-property #:failure-seed #:failure-case-number
   #:failure-case-seed #:failure-size #:failure-signature
   #:failure-original-case #:failure-minimal-case
   #:failure-original-observation #:failure-minimal-observation
   #:failure-secondary-failures #:failure-shrink-attempts
   #:failure-shrink-accepted #:failure-shrink-seconds
   #:failure-shrink-stopped-by #:failure-deterministic-p #:failure-notes
   #:test-case #:test-case-choices #:test-case-pins #:test-case<
   #:pin-entry #:pin-entry-label #:pin-entry-value
   #:observation #:observation-failures #:observation-assertion-count
   #:observation-condition #:observation-backtrace #:observation-result
   #:observation-values #:observation-notes #:observation-note
   #:observation-seconds #:observation-signature
   #:secondary-failure #:secondary-failure-signature
   #:secondary-failure-case #:secondary-failure-observation
   #:property-failed #:property-failed-failure #:property-failed-result
   #:debug-minimal #:show-original #:shrink-more
   #:*last-failure*
   ;; Reports
   #:report #:reporter #:reporter-stream #:terminal-reporter
   #:report-heading #:report-case #:report-binding #:report-note
   #:report-label
   #:report-statistics #:report-run-datum #:qualified-name
   ;; Failure database
   #:recheck #:forget #:*database-directory* #:*database-mode*
   #:*database-max-entries*))
