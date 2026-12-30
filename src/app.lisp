;;;; app.lisp — the glass app: framebuffer, gesso canvas, input, pump loop, run.
;;;;
;;;; Mirrors loom's glass-shell: a gesso context is repainted whenever a DIRTY flag
;;;; is set by input, packed into a glass framebuffer, and served over VNC.  A
;;;; single mutex guards the column model against the paint loop.  Single-click
;;;; navigation lives in SELECT-IN-COLUMN: set the row, drop columns to the right,
;;;; and append the child directory (or a file-info panel).
(in-package #:warren)

(defstruct app
  fb ctx
  (columns '())            ; left-to-right list of COLUMN
  (root nil)               ; root directory pathname
  (hscroll 0)              ; horizontal scroll offset in px, >= 0
  (vw 0) (vh 0)
  (px -1) (py -1)          ; last pointer position
  (buttons 0)              ; last RFB button mask (low 3 bits)
  (lock (sb-thread:make-mutex :name "warren"))
  (dirty t)
  (running t)
  ;; async image-preview state (see START-PREVIEW): decode runs on a worker thread,
  ;; results land here under the lock.  Both keyed by the file's namestring.
  (preview-cache (make-hash-table :test 'equal))     ; path -> a PV (:ok) or :fail/:too-big
  (preview-inflight (make-hash-table :test 'equal)) ; path -> T while a worker is decoding it
  ;; the last press on a row, for a double-click: (column row . internal-real-time)
  (last-press nil))

(defvar *open-fn* nil
  "A function of one argument, a file's pathname, that opens it -- a host's media player, an
   editor -- or NIL.  Enter or a double-click on a file (not a folder) calls it, after the
   browser's lock is let go.")

(defparameter +double-click-ms+ 400 "Two presses on one row within this many ms open it.")

(defun open-entry (entry)
  "ENTRY handed to *OPEN-FN* when it is a file and there is one.  Errors are the host's to
   report; the browser goes on."
  (when (and entry *open-fn* (not (entry-dir-p entry)))
    (handler-case (funcall *open-fn* (entry-path entry))
      (error (e) (format *error-output* "~&warren: opening ~A: ~A~%" (entry-path entry) e)))))

;;; ---------------------------------------------------------------------------
;;; Horizontal auto-scroll
;;; ---------------------------------------------------------------------------
(defun total-columns-width (app) (* (length (app-columns app)) +col-w+))

(defun clamp-hscroll (app)
  (setf (app-hscroll app)
        (max 0 (min (app-hscroll app)
                    (max 0 (- (total-columns-width app) (app-vw app)))))))

(defun ensure-column-visible (app idx)
  "Scroll horizontally so column IDX is fully in view (Finder keeps the active
   columns visible, letting earlier ones scroll off the left)."
  (let* ((left (* idx +col-w+))
         (right (+ left +col-w+))
         (h (app-hscroll app)))
    (cond ((< left h) (setf (app-hscroll app) left))
          ((> right (+ h (app-vw app))) (setf (app-hscroll app) (- right (app-vw app)))))
    (clamp-hscroll app)))

;;; ---------------------------------------------------------------------------
;;; The core interaction: single-click select / truncate / append
;;; ---------------------------------------------------------------------------
;;; ---------------------------------------------------------------------------
;;; Async image-preview decoding (mirrors loom glass-shell's MAYBE-WARM-LAZY:
;;; decode OFF the lock on a worker, store under the lock, mark dirty)
;;; ---------------------------------------------------------------------------
(defvar *preview-fn* nil
  "NIL, or (lambda (path box-w box-h)) -> (values rgba w h) -- a thumbnail of PATH fitting the box, RGBA
   octets row by row -- made by the HOST, on the thread that asks.  A phone sets it: there iOS makes
   thumbnails natively in milliseconds, and a decode on a thread of warren's own is both refused (a
   modus thread may not store into the app's tables) and larger than such a thread's heap.")

(defun %host-preview (path)
  "The preview through *PREVIEW-FN*: a PV, or :FAIL."
  (multiple-value-bind (rgba w h)
      (ignore-errors (funcall *preview-fn* path +preview-box-w+ +preview-box-h+))
    (if (and rgba w h)
        (multiple-value-bind (ow oh)
            (ignore-errors
             (with-open-file (s path :element-type '(unsigned-byte 8))
               (let ((b (make-array (min 262144 (file-length s)) :element-type '(unsigned-byte 8))))
                 (read-sequence b s)
                 (probe-image-size b))))
          (make-pv :img (pigment:make-img :w w :h h :rgba rgba) :ow (or ow w) :oh (or oh h)))
        :fail)))

(defun start-preview (app col)
  "Kick off (or reuse) the preview decode for the :info COL's image file.  MUST run
   under the app lock (the input path already holds it).  A cache hit resolves the
   column instantly; otherwise the column shows :loading and a worker thread decodes
   OFF the lock.  Coalesced: a path already decoding (or cached) spawns no new worker.
   Stale-safe: the worker fills a PATH-keyed cache and only touches whichever :info
   column is CURRENT when it finishes, so a newer selection is never clobbered."
  (let* ((path (namestring (column-path col)))
         (hit (gethash path (app-preview-cache app))))
    (when (and (not hit) *preview-fn*)                        ; the host makes it, here and now
      (setf hit (setf (gethash path (app-preview-cache app)) (%host-preview path))))
    (cond
      (hit                                                     ; cached -> instant
       (if (pv-p hit)
           (setf (column-preview col) hit (column-preview-status col) :ok)
           (setf (column-preview-status col) hit)))            ; :fail / :too-big
      (t
       (setf (column-preview-status col) :loading)
       (unless (gethash path (app-preview-inflight app))       ; coalesce duplicate decodes
         (setf (gethash path (app-preview-inflight app)) t)
         (sb-thread:make-thread
          (lambda ()
            ;; the ENTIRE worker body is guarded: a decode failure OR any later error
            ;; resolves to :fail and can never crash the thread (or, via a shared lock,
            ;; the host).  UNWIND-PROTECT guarantees the inflight flag is always cleared.
            (let ((result (or (ignore-errors
                                (decode-preview-thumb path +preview-box-w+ +preview-box-h+)) ; OFF the lock
                              :fail)))
              (ignore-errors
               (sb-thread:with-mutex ((app-lock app))
                 (unwind-protect
                      (progn
                        (setf (gethash path (app-preview-cache app)) result)
                        ;; apply only to the CURRENTLY-shown :info column for this path
                        (let ((cur (car (last (app-columns app)))))
                          (when (and cur (eq (column-kind cur) :info)
                                     (string= (namestring (column-path cur)) path))
                            (if (pv-p result)
                                (setf (column-preview cur) result (column-preview-status cur) :ok)
                                (setf (column-preview-status cur) result))))
                        (setf (app-dirty app) t))
                   (remhash path (app-preview-inflight app)))))))
          :name "warren-preview"))))))

(defun %connect-place (entry)
  "Run ENTRY's CONNECT and list its folder: (values NIL ENTRIES READABLE), or (values WHY)."
  (let ((err (handler-case (progn (funcall (entry-connect entry)) nil)
               (error (e) (or (ignore-errors (princ-to-string e)) "error")))))
    (if err
        (values err)
        (multiple-value-bind (entries readable) (list-dir (entry-path entry))
          (values nil entries readable)))))

(defun %fill-connected (col err entries readable)
  (setf (column-pending col) nil)
  (if err
      (setf (column-readable col) nil
            (column-note col) (format nil "Could not connect: ~a" err))
      (setf (column-entries col) entries
            (column-readable col) readable
            (column-note col) nil)))

(defun start-connect (app entry)
  "The column for a place that has to be connected to first: it says \"Connecting…\" while
   a worker runs the place's CONNECT, OFF the lock (a server that does not answer must not
   hold the window, nor the host polling it), then lists the folder -- or says why not.  The
   worker fills in only this column, and only while it is still shown.  Where no thread can
   be made, it connects here and now: the window waits, and it works."
  (let ((col (make-column :kind :dir :path (entry-path entry) :note "Connecting…" :pending entry)))
    (handler-case
        (sb-thread:make-thread
         (lambda ()
           (multiple-value-bind (err entries readable) (%connect-place entry)
             (ignore-errors
              (sb-thread:with-mutex ((app-lock app))
                (when (and (member col (app-columns app)) (eq (column-pending col) entry))
                  (%fill-connected col err entries readable)
                  (setf (app-dirty app) t))))))
         :name "warren-connect")
      (error ()
        (multiple-value-bind (err entries readable) (%connect-place entry)
          (%fill-connected col err entries readable))))
    col))

(defun select-in-column (app col-index row-index)
  "Select ROW-INDEX in column COL-INDEX: set the selection, discard every column to
   the right, then append the child column — the directory's contents if the row is
   a folder, or a file-info panel if it is a file.  Finally auto-scroll so the new
   rightmost column is visible.  A click on an empty/out-of-range row is ignored."
  (let* ((columns (app-columns app))
         (col (and (< -1 col-index (length columns)) (nth col-index columns))))
    (when (and col (eq (column-kind col) :dir))
      (let ((entries (column-entries col)))
        (when (and (>= row-index 0) (< row-index (length entries)))
          (let ((entry (nth row-index entries)))
            (unless (entry-selectable-p entry) (return-from select-in-column nil))
            (setf (column-sel col) row-index)
            ;; drop everything to the right of this column
            (let* ((kept (subseq columns 0 (1+ col-index)))
                   (child (cond ((entry-connect entry) (start-connect app entry))
                                ((entry-dir-p entry) (make-dir-column (entry-path entry)))
                                (t (make-info-column entry)))))
              (setf (app-columns app) (nconc kept (list child)))
              ;; an image file kicks an ASYNC decode (never blocks this input path)
              (when (and (eq (column-kind child) :info) (image-file-p entry))
                (start-preview app child)))
            (ensure-column-visible app (1- (length (app-columns app))))
            (setf (app-dirty app) t)
            t))))))

(defun move-selection (app col-index new-row)
  "Clamp NEW-ROW into COL-INDEX's entries and select it (keyboard navigation)."
  (let* ((columns (app-columns app))
         (col (and (< -1 col-index (length columns)) (nth col-index columns))))
    (when (and col (eq (column-kind col) :dir) (column-entries col))
      (let* ((entries (column-entries col))
             (n (length entries))
             (from (or (column-sel col) -1))
             (step (if (< new-row from) -1 1))
             (row (max 0 (min (1- n) new-row))))
        ;; a section's caption is not a row to stand on: go on past it, or stay put
        (loop while (and (< -1 row n) (not (entry-selectable-p (nth row entries))))
              do (incf row step))
        (when (< -1 row n)
          (select-in-column app col-index row))))))

(defun active-index (app)
  (or (active-column-index (app-columns app)) 0))

;;; ---------------------------------------------------------------------------
;;; Painting: gesso canvas -> glass framebuffer
;;; ---------------------------------------------------------------------------
(defun repaint-canvas (app)
  "Draw the current model into the gesso context (no framebuffer touch)."
  (let ((scribe:*hinting* (glass:text-hinting))      ; as the desk draws its own text
        (gesso:*other-font* (lambda (code) (let ((f (glass:other-font))) (and (scribe:font-covers-p f code) f)))))
    (draw-view (app-ctx app) (app-columns app) (app-hscroll app)
               (app-vw app) (app-vh app))))

(defun blit (app)
  "Pack the gesso RGB8 canvas into the glass 0x00RRGGBB framebuffer."
  (let* ((cv (gesso:context-canvas (app-ctx app)))
         (px (scribe:canvas-pixels cv))
         (w (scribe:canvas-width cv))
         (h (scribe:canvas-height cv))
         (fb (app-fb app)))
    ;; a Y'CbCr (:I420) desk: glass converts the canvas as it lands
    (unless (eq (glass:fb-format fb) :xrgb)
      (glass:with-fb-locked (fb) (glass:fb-put-rgb8 fb px w h))
      (return-from blit fb))
    (let* ((fbpx (glass:fb-pixels fb))
           (fbw (glass:fb-width fb))
           (cols (min w fbw)))
      (glass:with-fb-locked (fb)
        (dotimes (y (min h (glass:fb-height fb)))
          (let ((srow (* y w 3)) (drow (* y fbw)))
            (dotimes (x cols)
              (let ((o (+ srow (* x 3))))
                (setf (aref fbpx (+ drow x))
                      (logior (ash (aref px o) 16)
                              (ash (aref px (+ o 1)) 8)
                              (aref px (+ o 2))))))))))))

(defun paint (app)
  "Repaint the gesso canvas and blit it to the framebuffer.  Caller holds the lock."
  (repaint-canvas app)
  (blit app))

;;; ---------------------------------------------------------------------------
;;; Input
;;; ---------------------------------------------------------------------------
(defun scroll-under-pointer (app x y delta)
  "Vertically scroll (by DELTA rows) the :dir column under device point (X,Y)."
  (let ((i (floor (+ x (app-hscroll app)) +col-w+))
        (columns (app-columns app)))
    (when (and (>= i 0) (< i (length columns)) (< y (content-height (app-vh app))))
      (let ((col (nth i columns)))
        (when (eq (column-kind col) :dir)
          (setf (column-scroll col)
                (max 0 (min (column-max-scroll col (app-vh app))
                            (+ (column-scroll col) (* delta +row-h+ 3)))))
          (setf (app-dirty app) t))))))

(defparameter +hscroll-step+ 60 "Px the columns pan per horizontal-wheel notch.")

(defun scroll-horizontal (app dir)
  "Horizontally pan the columns by DIR (-1 = left, +1 = right) one wheel notch,
   clamped to the scrollable range (mirrors scroll-under-pointer for the vertical axis)."
  (incf (app-hscroll app) (* dir +hscroll-step+))
  (clamp-hscroll app)
  (setf (app-dirty app) t))

(defun on-pointer (app mask x y)
  (let ((to-open nil))
    (on-pointer-1 app mask x y (lambda (e) (setf to-open e)))
    (open-entry to-open)))

(defun on-pointer-1 (app mask x y open)
  (sb-thread:with-mutex ((app-lock app))
    (when (logtest mask 8)  (scroll-under-pointer app x y -1))  ; wheel up
    (when (logtest mask 16) (scroll-under-pointer app x y  1))  ; wheel down
    (when (logtest mask 32) (scroll-horizontal app -1))         ; wheel left
    (when (logtest mask 64) (scroll-horizontal app  1))         ; wheel right
    (let ((press-edge (and (logtest mask 1) (not (logtest (app-buttons app) 1)))))
      (setf (app-buttons app) (logand mask 7)
            (app-px app) x (app-py app) y)
      (when press-edge
        (multiple-value-bind (ci ri)
            (hit-test (app-columns app) (app-hscroll app) (app-vw app) (app-vh app) x y)
          (when ci
            (let* ((now (get-internal-real-time))
                   (lp (app-last-press app))
                   (again (and lp (eql (first lp) ci) (eql (second lp) ri)
                               (< (* 1000 (- now (cddr lp))) (* +double-click-ms+ internal-time-units-per-second)))))
              (setf (app-last-press app) (if again nil (list* ci ri now)))
              (select-in-column app ci ri)
              ;; a DOUBLE-CLICK on a file: open it (*OPEN-FN*)
              (when again
                (let ((col (nth ci (app-columns app))))
                  (when col (funcall open (column-selected-entry col))))))))))))

(defun on-key (app down keysym)
  (let ((to-open nil))
    (on-key-1 app down keysym (lambda (e) (setf to-open e)))
    (open-entry to-open)))

(defun on-key-1 (app down keysym open)
  (when down
    (sb-thread:with-mutex ((app-lock app))
      (let* ((ai (active-index app))
             (columns (app-columns app))
             (acol (and (< ai (length columns)) (nth ai columns))))
        (case keysym
          (#xff54                       ; Down
           (move-selection app ai (1+ (or (and acol (column-sel acol)) -1))))
          (#xff52                       ; Up
           (move-selection app ai (1- (or (and acol (column-sel acol)) 1))))
          (#xff51                       ; Left — focus the parent column
           (when (and (> ai 0) acol)
             (setf (column-sel acol) nil)
             (ensure-column-visible app (1- ai))
             (setf (app-dirty app) t)))
          ((#xff53 #xff0d)              ; Right / Enter — descend into a selected dir
           (let ((e (and acol (column-selected-entry acol))))
             (cond ((and e (entry-dir-p e) (< (1+ ai) (length columns)))
                    (move-selection app (1+ ai) 0))
                   ;; Enter on a file: open it (*OPEN-FN*)
                   ((and e (= keysym #xff0d) (not (entry-dir-p e)))
                    (funcall open e))))))))))

;;; ---------------------------------------------------------------------------
;;; Pump loop
;;; ---------------------------------------------------------------------------
(defun stop (app) (setf (app-running app) nil))

(defun pump-loop (app &key max-iterations)
  (loop with i = 0
        while (and (app-running app) (or (null max-iterations) (< i max-iterations)))
        do (sb-thread:with-mutex ((app-lock app))
             (when (app-dirty app)
               (paint app)
               (setf (app-dirty app) nil)))
           (incf i)
           (unless max-iterations (sleep 1/60))))

;;; ---------------------------------------------------------------------------
;;; Construction + public entry points
;;; ---------------------------------------------------------------------------
(defun make-browser (&key root (width 1000) (height 640) background)
  "Build an app with a gesso canvas + a seeded root column, but no server.  ROOT :PLACES
   starts from the places (see ADD-PLACE) instead of one folder."
  (let* ((root (or root (user-homedir-pathname)))
         (bg (or background +window-bg+))
         (ctx (gesso:make-context width height :background bg))
         (app (make-app :ctx ctx :root root :vw width :vh height)))
    (setf (app-columns app) (list (if (eq root :places) (make-places-column) (make-dir-column root))))
    app))

(defun render-to-png (app path)
  "Repaint the current state and dump the gesso canvas to PATH (a PNG).  For
   headless visual testing — no framebuffer or server needed."
  (sb-thread:with-mutex ((app-lock app))
    (repaint-canvas app)
    (gesso:write-png (app-ctx app) path))
  path)

;;; ---------------------------------------------------------------------------
;;; Embeddable surface — render into a framebuffer the HOST owns (a WM window)
;;; ---------------------------------------------------------------------------
;;; DESKTOP-SURFACE mirrors loom's glass-shell ATTACH: the host (e.g. the glass
;;; McCLIM window manager) supplies a framebuffer sized to the window, and warren
;;; builds its app-state over THAT fb instead of owning a server + pump thread.
;;; We hand back the three closures the host's surface contract needs — on-key,
;;; on-pointer, dirty-p — all bound to that fb.  No glass:serve, no pump thread,
;;; no McCLIM/CLIM dependency: warren only touches glass + gesso + its own code.
;;; The host forwards RFB input to on-key/on-pointer and calls dirty-p each frame;
;;; dirty-p repaints into the fb (like the terminal's take-dirty) and reports T
;;; when the pixels changed, so the compositor recomposites only on real change.

(defun surface-take-dirty (app)
  "The host compositor's per-frame poll: if input has dirtied the view, repaint the
   gesso canvas into the host's framebuffer and return T (clearing the flag); else
   NIL.  Replaces warren's own pump loop when embedded — no background thread."
  (sb-thread:with-mutex ((app-lock app))
    (when (app-dirty app)
      (paint app)
      (setf (app-dirty app) nil)
      t)))

(defun desktop-surface (fb &key root)
  "Build a warren file browser rendering into the PROVIDED framebuffer FB (its size
   is the window's content size) rooted at ROOT (default: the home directory; :PLACES for
   the places, local and network -- see ADD-PLACE), and
   return (values ON-KEY ON-POINTER DIRTY-P NIL NIL RESIZE-FN) — the glass WM app contract:

     ON-KEY     (down keysym) -> ()    forward an RFB key event
     ON-POINTER (mask x y)    -> ()    forward an RFB pointer event (window-local x,y)
     DIRTY-P    ()            -> bool   repaint into FB if dirtied; T iff pixels changed
     RESIZE-FN  (w h)         -> ()    the window was resized: FB and the view take W x H

   The host decorates + composites FB, forwards input to the first two, and polls the
   third each frame.  Nothing here owns a server or a thread, so ANY glass compositor
   can host warren as a window (this is what clim-glass's (:surface …) spec calls)."
  (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb))
         (app (make-browser :root root :width w :height h)))
    (setf (app-fb app) fb)
    (sb-thread:with-mutex ((app-lock app)) (paint app))   ; seed the fb so the window isn't blank
    (values
     (lambda (down keysym) (on-key app down keysym))
     (lambda (mask x y)    (on-pointer app mask x y))
     (lambda ()            (surface-take-dirty app))
     nil                                       ; COPY-P: no scroll hint
     nil                                       ; CLOSE-FN: nothing to stop
     (lambda (w h)         (surface-resize app w h)))))

(defun surface-resize (app w h)
  "The host made the window W x H: its framebuffer and the canvas take the new size, the
   columns stay where they were (scrolled back if they now fit), and the next DIRTY-P repaints."
  (sb-thread:with-mutex ((app-lock app))
    (let ((w (max 1 w)) (h (max 1 h)))
      (glass:fb-resize (app-fb app) w h (apply #'glass:rgb +window-bg+))
      (setf (app-ctx app) (gesso:make-context w h :background +window-bg+)
            (app-vw app) w
            (app-vh app) h
            (app-dirty app) t)
      (clamp-hscroll app))))

(defun run (&key (port 5900) root (width 1000) (height 640) max-iterations background)
  "Open a Finder-style column file browser rooted at ROOT (default: the home
   directory) and serve it over VNC on PORT.  Runs the pump loop on the calling
   thread; with BACKGROUND it runs in a new thread and RUN returns the app.
   MAX-ITERATIONS bounds the pump loop (headless smoke tests)."
  (let* ((app (make-browser :root root :width width :height height))
         (fb (glass:make-framebuffer width height (apply #'glass:rgb +window-bg+))))
    (setf (app-fb app) fb)
    (sb-thread:with-mutex ((app-lock app)) (paint app))
    (sb-thread:make-thread
     (lambda ()
       (glass:serve fb port
                    :on-key     (lambda (d k)   (on-key app d k))
                    :on-pointer (lambda (m x y) (on-pointer app m x y))
                    :name "warren"))
     :name "warren-rfb")
    (if background
        (progn (sb-thread:make-thread (lambda () (pump-loop app)) :name "warren-pump") app)
        (progn (pump-loop app :max-iterations max-iterations) app))))
