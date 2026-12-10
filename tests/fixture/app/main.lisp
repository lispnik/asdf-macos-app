(defpackage #:macos-app-test-fixture
  (:use #:cl)
  (:export #:main #:helper-main))
(in-package #:macos-app-test-fixture)

(defun main ()
  (format t "FIXTURE-OK ~a ~a~%"
          (macos-app-test-lib:token)
          (or (macos-app:bundle-root) "no-bundle"))
  ;; A contrib nothing in the image needs, so REQUIRE has to find its fasl.
  (format t "~a~%"
          (cond ((member "SB-ROTATE-BYTE" *modules* :test #'string-equal)
                 "CONTRIB-PRELOADED")
                ((ignore-errors (require :sb-rotate-byte) t) "CONTRIB-OK")
                (t "CONTRIB-MISSING")))
  (finish-output))

(defun helper-main ()
  "Started as a helper: what it was given, on standard output, which a helper
does not send to the log unless asked."
  (format t "HELPER-OK ~a ~{~a~^ ~} ~a~%"
          (macos-app-test-lib:token)
          uiop:*command-line-arguments*
          (or (read-line *standard-input* nil) "no-input"))
  (finish-output))

;;; For an extension running Lisp: C calls it through the library core.
(sb-alien:define-alien-callable fixture-add sb-alien:int
    ((a sb-alien:int) (b sb-alien:int))
  (+ a b (length (macos-app-test-lib:token))))
