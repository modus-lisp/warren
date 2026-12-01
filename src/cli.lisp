;;;; src/cli.lisp — the `warren' command: serve the column browser over VNC.
;;;;
;;;; MAIN takes the argument list and RETURNS an exit code; it never quits.  bin/warren
;;;; quits with what it returns, and the tests call it in the image -- which is also how a
;;;; Lisp machine with no shell runs it: (warren.cli:main '("--help")).

(defpackage #:warren.cli
  (:use #:cl)
  (:export #:main #:usage))

(in-package #:warren.cli)

(defun usage (stream)
  (format stream "usage: warren [--port N] [--root DIR] [--width W] [--height H]

Serve a Finder-style column file browser over VNC until interrupted.  Point any
VNC client at localhost:PORT.

options:
  --port N      the VNC port (default: 5900)
  --root DIR    the directory the first column lists (default: your home directory)
  --width W     framebuffer width in pixels (default: 1000)
  --height H    framebuffer height in pixels (default: 640)
  -h, --help    this text

environment:
  LISP          the Lisp bin/warren runs on (default: sbcl)
"))

(defun bad (fmt &rest args)
  (format *error-output* "warren: ~?~%~%" fmt args)
  (usage *error-output*)
  2)

(defun parse-count (s)
  (let ((n (ignore-errors (parse-integer s))))
    (and n (plusp n) n)))

(defun main (args)
  (when (intersection args '("-h" "--help") :test #'string=)
    (usage *standard-output*)
    (return-from main 0))
  (let ((port 5900) (root nil) (width 1000) (height 640))
    (loop while args do
      (let ((opt (pop args)))
        (cond ((member opt '("--port" "--root" "--width" "--height") :test #'string=)
               (unless args (return-from main (bad "~a needs a value" opt)))
               (let ((val (pop args)))
                 (if (string= opt "--root")
                     (setf root (uiop:ensure-directory-pathname val))
                     (let ((n (parse-count val)))
                       (unless n (return-from main (bad "~a wants a positive integer, got ~s" opt val)))
                       (cond ((string= opt "--port") (setf port n))
                             ((string= opt "--width") (setf width n))
                             (t (setf height n)))))))
              (t (return-from main (bad "unknown argument ~s" opt))))))
    (when (and root (not (uiop:directory-exists-p root)))
      (format *error-output* "warren: no such directory: ~a~%" root)
      (return-from main 1))
    (handler-case
        (progn
          (format t "~&warren: serving on VNC port ~d (Ctrl-C to quit)~%" port)
          (finish-output)
          (warren:run :port port :root root :width width :height height)
          0)
      (error (e)
        (format *error-output* "warren: ~a~%" e)
        1))))
