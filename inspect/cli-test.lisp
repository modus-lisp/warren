;;;; inspect/cli-test.lisp — the warren command's argument handling, in the image.
;;;;
;;;; Calls WARREN.CLI:MAIN the way bin/warren does, minus the process: no server is
;;;; started, because every case here returns before serving.

(defpackage #:warren.cli-test (:use #:cl) (:export #:run))
(in-package #:warren.cli-test)

(defun call (&rest args)
  "MAIN on ARGS => (values exit-code stdout stderr)."
  (let* ((err (make-string-output-stream))
         (code nil)
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* err)) (setf code (warren.cli:main args))))))
    (values code out (get-output-stream-string err))))

(defun run ()
  (let ((fails 0))
    (flet ((check (name ok) (format t "  ~:[FAIL~;ok  ~]  ~a~%" ok name) (unless ok (incf fails))))
      (format t "~&=== warren command ===~%")
      (dolist (flag '("--help" "-h"))
        (multiple-value-bind (code out) (call flag)
          (check (format nil "~a: usage on stdout, exit 0" flag)
                 (and (eql code 0) (search "usage: warren" out)))))
      (multiple-value-bind (code out err) (call "--bogus")
        (check "an unknown argument: usage on stderr, exit 2"
               (and (eql code 2) (string= out "") (search "usage: warren" err))))
      (multiple-value-bind (code) (call "--port" "seven")
        (check "a non-numeric port: exit 2" (eql code 2)))
      (multiple-value-bind (code) (call "--port")
        (check "a missing value: exit 2" (eql code 2)))
      (multiple-value-bind (code) (call "--root" "/no/such/warren/dir/")
        (check "a missing root directory: exit 1" (eql code 1))))
    (when (plusp fails) (error "warren command: ~d failures" fails))
    t))
