;;; guix-ecl.scm --- the Guix package of test-check for ECL
;;;
;;; Development shell:   guix shell -D -f guix-ecl.scm
;;; Run the test suite:  guix shell -D -f guix-ecl.scm -- make test LISP=ecl
;;; Build the package:   guix build -f guix-ecl.scm
;;;
;;; The package is defined in guix.scm, next to the one for SBCL.

(load (string-append (dirname (current-filename)) "/guix.scm"))

ecl-test-check
