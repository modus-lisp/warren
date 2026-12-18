;;;; open-gate.lisp — opening a file: *OPEN-FN* gets a file's path on Enter or a double-click.
;;;;
;;;;     bin/test        (or, in an image: (warren.open-gate:run))
;;;;
;;;; A host (a desk's media player, an editor) sets WARREN:*OPEN-FN*.  Enter on a selected file,
;;;; or two presses on its row within +DOUBLE-CLICK-MS+, call it with the file's pathname -- after
;;;; the browser's lock is let go, so the host may call back into the browser.  A folder is
;;;; never handed over (Enter and a click descend into it), one press opens nothing, and without
;;;; an *OPEN-FN* nothing happens.
;;;;
;;;; RUN signals an error if any check failed: test-op ignores what PERFORM returns.

(defpackage #:warren.open-gate
  (:use #:cl)
  (:import-from #:warren #:*open-fn* #:make-browser #:app-columns #:app-lock #:on-key #:on-pointer
                #:select-in-column #:column-entries #:entry-name #:entry-dir-p)
  (:export #:run))

(in-package #:warren.open-gate)

(defvar *pass* 0) (defvar *fail* 0)
(defun ok (name got &optional detail)
  (if got (progn (incf *pass*) (format t "  ok   ~a~@[ — ~a~]~%" name detail))
      (progn (incf *fail*) (format t "  FAIL ~a~@[ — ~a~]~%" name detail)))
  (finish-output))

(defun touch (path)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string "x" s)))

(defun row-y (row) (+ 12 (* row 24)))          ; the middle of ROW in a column (rows 24 px)

(defun run ()
  (setf *pass* 0 *fail* 0)
  (let* ((root (merge-pathnames (format nil "warren-open-~d/" (sb-posix:getpid)) #p"/tmp/"))
         (opened '())
         (locked-during nil))
    (format t "~&=== warren: opening a file ===~%")
    (unwind-protect
         (progn
           (touch (merge-pathnames "sub/inner.txt" root))
           (touch (merge-pathnames "song.mp3" root))
           (let* ((app (make-browser :root root :width 900 :height 400))
                  (names (mapcar #'entry-name (column-entries (first (app-columns app)))))
                  (sub (position "sub" names :test #'string=))
                  (song (position "song.mp3" names :test #'string=))
                  (*open-fn* (lambda (p)
                               (push p opened)
                               ;; the lock is free: this would deadlock (or error) if it were held
                               (setf locked-during
                                     (not (sb-thread:with-mutex ((app-lock app) :wait-p nil) t))))))
             (ok "the tree lists the folder first, then the file" (and sub song (< sub song)) (format nil "~s" names))
             ;; Enter on the file
             (select-in-column app 0 song)
             (on-key app t #xff0d)
             (ok "Enter on a file hands its path to *OPEN-FN*"
                 (and (= 1 (length opened)) (string= (file-namestring (first opened)) "song.mp3")))
             (ok "with the browser's lock let go" (not locked-during))
             ;; Enter on a folder descends, opens nothing
             (setf opened '())
             (select-in-column app 0 sub)
             (on-key app t #xff0d)
             (ok "Enter on a folder opens nothing" (null opened))
             ;; one press, then a double press, on the file
             (setf opened '())
             (let ((y (row-y song)))
               (on-pointer app 1 20 y) (on-pointer app 0 20 y)
               (ok "one press on a file opens nothing" (null opened))
               (on-pointer app 1 20 y) (on-pointer app 0 20 y)
               (ok "a second press within the double-click time opens it"
                   (and (= 1 (length opened)) (string= (file-namestring (first opened)) "song.mp3")))
               ;; a third press starts over: one press again
               (on-pointer app 1 20 y) (on-pointer app 0 20 y)
               (ok "a third press is a first press again" (= 1 (length opened))))
             ;; a double press on the folder
             (setf opened '())
             (let ((y (row-y sub)))
               (on-pointer app 1 20 y) (on-pointer app 0 20 y)
               (on-pointer app 1 20 y) (on-pointer app 0 20 y)
               (ok "a double-click on a folder opens nothing" (null opened)))
             ;; no *OPEN-FN*
             (let ((*open-fn* nil))
               (select-in-column app 0 song)
               (ok "without an *OPEN-FN* Enter on a file does nothing"
                   (null (ignore-errors (on-key app t #xff0d) nil))))
             ;; an *OPEN-FN* that fails is reported, and the browser goes on
             (let ((*open-fn* (lambda (p) (declare (ignore p)) (error "no player")))
                   (*error-output* (make-broadcast-stream)))
               (select-in-column app 0 song)
               (ok "an *OPEN-FN* that signals does not take the browser down"
                   (eq :went-on (progn (on-key app t #xff0d) :went-on))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&open: ~d passed, ~d failed~%" *pass* *fail*)
    (when (plusp *fail*) (error "warren open-gate: ~d failed" *fail*))
    t))
