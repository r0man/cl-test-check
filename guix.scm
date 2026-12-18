;;; guix.scm --- Guix package and development environment for test-check
;;;
;;; Development shell:   guix shell -D -f guix.scm
;;; Run the test suite:  guix shell -D -f guix.scm -- make test
;;; Build the manual:    guix shell -D -f guix.scm -- make doc
;;; Build the package:   guix build -f guix.scm
;;;
;;; The file evaluates to the package for SBCL.  It also defines the package
;;; for ECL, ecl-test-check, which the file guix-ecl.scm evaluates to:
;;;
;;; Development shell:   guix shell -D -f guix-ecl.scm
;;; Run the test suite:  guix shell -D -f guix-ecl.scm -- make test LISP=ecl
;;; Build the package:   guix build -f guix-ecl.scm

(use-modules (guix build-system asdf)
             (guix gexp)
             (guix git-download)
             ((guix licenses) #:prefix license:)
             (guix packages)
             (gnu packages lisp-check) ;sbcl-parachute
             (gnu packages lisp-xyz)
             (gnu packages python-build) ;python-pygments
             (gnu packages tex)       ;texlive-scheme-basic, texlive-texinfo
             (gnu packages texinfo))

(define %source-dir (dirname (current-filename)))

(define-public sbcl-test-check
  (package
    (name "sbcl-test-check")
    (version "0.1.0")
    (source (local-file %source-dir "cl-test-check-checkout"
                        #:recursive? #t
                        #:select? (or (git-predicate %source-dir)
                                      (const #t))))
    (build-system asdf-build-system/sbcl)
    (arguments
     (list #:asd-systems ''("test-check"
                            "test-check/stateful"
                            "test-check/parachute")
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'build 'install-manual
                 (lambda _
                   (invoke "make" "install-info"
                           (string-append "prefix=" #$output)))))))
    ;; For the manual: makeinfo for Info and HTML, Pygments to highlight
    ;; its Lisp code in HTML, and TeX for the PDF.
    (native-inputs (list python-pygments
                         texinfo-7
                         texlive-scheme-basic
                         texlive-texinfo))
    (inputs (list sbcl-alexandria
                  sbcl-bordeaux-threads
                  sbcl-closer-mop
                  sbcl-parachute))
    (home-page "https://github.com/r0man/cl-test-check")
    (synopsis "Property-based and stateful testing for Common Lisp")
    (description
     "@code{test-check} is a property-based testing library for Common Lisp
with first-class support for stateful, model-based testing in the style of
Quviq QuickCheck's @code{eqc_statem}, including parallel tests that find race
conditions.  Shrinking works on recorded choice sequences, and failures are
reported as runnable Lisp.")
    (license license:expat)))

(define-public ecl-test-check
  (sbcl-package->ecl-package sbcl-test-check))

sbcl-test-check
