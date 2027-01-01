;;;; places-gate.lisp — the root's places: Local and Network, and connecting to one.
;;;;
;;;;     bin/test        (or, in an image: (warren.places-gate:run))
;;;;
;;;; The places column is a Finder's sidebar as a first column: a caption per section, the
;;;; places under it.  A caption is not a row to select, by pointer or by arrow key.  A local
;;;; place lists at once.  A network place connects first, on a thread of its own: the column
;;;; says "Connecting…" meanwhile (the window is not held), then lists the folder the
;;;; connection made -- or says why it could not.  A connection that ends after the place was
;;;; left alone fills in nothing.
;;;;
;;;; RUN signals an error if any check failed: test-op ignores what PERFORM returns.

(defpackage #:warren.places-gate
  (:use #:cl)
  (:import-from #:warren #:add-place #:*places* #:make-browser #:app-columns #:app-lock
                #:select-in-column #:move-selection #:column-entries #:column-note #:column-sel
                #:column-readable #:entry-name #:entry-kind #:render-to-png)
  (:export #:run))

(in-package #:warren.places-gate)

(defvar *pass* 0) (defvar *fail* 0)
(defun ok (name got &optional detail)
  (if got (progn (incf *pass*) (format t "  ok   ~a~@[ — ~a~]~%" name detail))
      (progn (incf *fail*) (format t "  FAIL ~a~@[ — ~a~]~%" name detail)))
  (finish-output))

(defun names (col) (mapcar #'entry-name (column-entries col)))

(defun wait-for (app pred &optional (seconds 60))
  "Poll PRED (of the app, under its lock) until true or SECONDS pass: many, as a loaded machine has
   taken more than five to run the worker."
  (loop repeat (* seconds 50)
        when (sb-thread:with-mutex ((app-lock app)) (funcall pred app)) do (return t)
        do (sleep 0.02)))

(defun touch (path)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string "x" s)))

(defun run ()
  (setf *pass* 0 *fail* 0)
  (let* ((root (merge-pathnames (format nil "warren-places-~d/" (sb-posix:getpid)) #p"/tmp/"))
         (local (merge-pathnames "disk/" root))
         (share (merge-pathnames "share/" root))
         (gate (sb-thread:make-semaphore))
         (*places* nil))
    (format t "~&=== warren: places ===~%")
    (unwind-protect
         (progn
           (touch (merge-pathnames "notes.txt" local))
           (add-place :local "Disk" local)
           ;; made by connecting, like a share mounted at its folder; held until the test says go
           (add-place :network "Share" share
                      :connect (lambda () (sb-thread:wait-on-semaphore gate)
                                 (touch (merge-pathnames "music/song.mp3" share))))
           (add-place :network "Nowhere" (merge-pathnames "nowhere/" root)
                      :connect (lambda () (error "no route to host")))
           (let* ((app (make-browser :root :places :width 900 :height 400))
                  (col (first (app-columns app))))
             (format t "~&== the places column ==~%")
             (ok "a caption per section, the places under it"
                 (equal (names col) '("Local" "Disk" "Network" "Share" "Nowhere")) (names col))
             (ok "captions are captions" (equal (mapcar #'entry-kind (column-entries col))
                                                '(:header :local :header :network :network)))
             (ok "a caption is not selected by a click" (null (select-in-column app 0 0)))
             (ok "nothing selected" (null (column-sel col)))
             (move-selection app 0 0)
             (ok "the arrow keys step over a caption" (eql (column-sel col) 1))
             (ok "a local place lists at once" (equal (names (second (app-columns app))) '("notes.txt")))
             (move-selection app 0 2)
             (ok "down from the last local place, past Network's caption" (eql (column-sel col) 3))
             (let ((c (second (app-columns app))))
               (ok "a network place says it is connecting" (equal (column-note c) "Connecting…"))
               (ok "and the window is not held meanwhile"
                   (sb-thread:with-mutex ((app-lock app)) t))
               (render-to-png app (merge-pathnames "connecting.png" root))
               (sb-thread:signal-semaphore gate)
               (ok "connected, it lists the folder the connection made"
                   (wait-for app (lambda (a) (declare (ignore a)) (equal (names c) '("music")))) (names c))
               (ok "and the note is gone" (null (column-note c))))
             (select-in-column app 1 0)
             (ok "and it is browsed like any folder" (equal (names (third (app-columns app))) '("song.mp3")))
             (select-in-column app 0 4)
             (let ((c (second (app-columns app))))
               (ok "a place that cannot be reached says why"
                   (wait-for app (lambda (a) (declare (ignore a))
                                   (let ((n (column-note c))) (and n (search "no route to host" n)))))
                   (column-note c))
               (ok "and lists nothing" (and (null (column-entries c)) (null (column-readable c)))))
             (render-to-png app (merge-pathnames "places.png" root))
             (ok "it draws" (probe-file (merge-pathnames "places.png" root))))
           (format t "~&== a place left before it connected ==~%")
           (let* ((gate2 (sb-thread:make-semaphore)) (done (sb-thread:make-semaphore))
                  (*places* nil))
             (add-place :network "Slow" share :connect (lambda () (sb-thread:wait-on-semaphore gate2)
                                                         (sb-thread:signal-semaphore done)))
             (add-place :local "Disk" local)
             (let ((app (make-browser :root :places)))
               (select-in-column app 0 3)               ; Slow (Local: 0 caption, 1 Disk; 2 caption, 3 Slow)
               (let ((stale (second (app-columns app))))
                 (select-in-column app 0 1)             ; Disk, before Slow answers
                 (sb-thread:signal-semaphore gate2)
                 (sb-thread:wait-on-semaphore done)
                 (sleep 0.2)
                 (ok "its answer fills in nothing shown" (equal (names (second (app-columns app))) '("notes.txt")))
                 (ok "not even the column it left" (equal (column-note stale) "Connecting…"))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&places: ~d passed, ~d failed~%" *pass* *fail*)
    (unless (zerop *fail*) (error "warren places: ~d check~:p failed" *fail*))
    t))
