;;;; package-tests.lisp --- tests of the packages themselves (plan phase 0)

(in-package #:test.check.tests)

(define-test packages)

(defun documented-p (symbol)
  "True when SYMBOL names something that carries a documentation
string."
  (or (documentation symbol 'function)
      (documentation symbol 'variable)
      (documentation symbol 'type)
      (documentation symbol 'structure)
      (and (find-class symbol nil)
           (documentation (find-class symbol) t))))

(define-test every-exported-symbol-is-documented
  :parent packages
  (dolist (package '(#:test.check #:test.check.generators))
    (do-external-symbols (symbol package)
      (true (documented-p symbol) "~S has no documentation." symbol))))

(define-test the-generator-package-uses-nothing
  :parent packages
  ;; Its names shadow those of COMMON-LISP, so it must not inherit them.
  (p:is equal '() (package-use-list '#:test.check.generators))
  (true (not (eq 'gen:list 'cl:list)))
  (true (not (eq 'gen:let 'cl:let))))

(defun implementation-specific-lines (pathname)
  "The lines of the source file PATHNAME that hold a reader conditional
or name a package of one implementation, as (line-number . text)."
  (with-open-file (in pathname :external-format :utf-8)
    (loop for line = (read-line in nil)
          for number from 1
          while line
          when (or (search "#+" line)
                   (search "#-" line)
                   (loop for prefix in '("sb-" "ccl:" "ext:" "excl:" "si:")
                           thereis (loop for start = (search prefix line)
                                           then (search prefix line
                                                        :start2 (1+ start))
                                         while start
                                           thereis
                                           (or (zerop start)
                                               (find (char line (1- start))
                                                     " ('#,`")))))
            collect (cons number line))))

(define-test implementation-specific-code-lives-in-one-file
  :parent packages
  ;; D8: no reader conditional and no implementation package anywhere
  ;; under src/ but in impl.lisp.
  (let* ((directory (asdf:system-relative-pathname "test-check" "src/"))
         (files (remove "impl" (uiop:directory-files
                                directory
                                (make-pathname :directory '(:relative
                                                            :wild-inferiors)
                                               :name :wild :type "lisp"))
                        :key #'pathname-name :test #'string=)))
    (true (> (length files) 20))
    (dolist (file files)
      (p:is equal '() (implementation-specific-lines file)
            "~A" (enough-namestring file directory)))
    ;; The check itself sees what it should.
    (true (implementation-specific-lines
           (merge-pathnames "impl.lisp" directory)))))

(define-test the-implementation-layer-has-fallback-values
  :parent packages
  (true (typep (test.check.impl:monotonic-nanoseconds) '(integer 0)))
  (true (<= (test.check.impl:monotonic-nanoseconds)
            (test.check.impl:monotonic-nanoseconds)))
  (p:is equal '(nil #+sbcl t #-sbcl nil)
        (multiple-value-list
         (test.check.impl:function-declaimed-inline-p 'car)))
  (true (test.check.impl:package-locked-p "COMMON-LISP"))
  (false (test.check.impl:package-locked-p '#:test.check.tests))
  ;; A hook that a user installed is not a disabled debugger.
  (with-debugger-hook (#'identity)
    (false (test.check.impl:debugger-disabled-p)))
  #+sbcl
  (let ((sb-ext:*invoke-debugger-hook* 'sb-debug::debugger-disabled-hook))
    (true (test.check.impl:debugger-disabled-p)))
  (multiple-value-bind (kind note) (test.check.impl:stepper-support)
    (true (member kind '(:compiled :evaluated :unknown)))
    (true (stringp note)))
  (do-external-symbols (symbol '#:test.check.impl)
    (true (documentation symbol 'function) "~S" symbol)))
