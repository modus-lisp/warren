;;;; view.lisp — Miller-column layout, drawing (gesso), and hit-testing.
;;;;
;;;; Pure geometry over a list of COLUMNs: DRAW-VIEW repaints the whole UI into a
;;;; gesso context; HIT-TEST maps a device point back to (column, row).  No app
;;;; state or glass here — app.lisp wires these to the framebuffer and input.
(in-package #:warren)

;;; ---- metrics ---------------------------------------------------------------
(defparameter +col-w+ 230 "Column width in px.")
(defparameter +row-h+ 24 "Row height in px.")
(defparameter +pathbar-h+ 26 "Bottom path-bar height in px.")
(defparameter +text-size+ 13d0)
(defparameter +row-pad+ 10 "Left padding inside a column, in px.")
(defparameter *font-family* '("Go" "Liberation Sans" "DejaVu Sans" "Helvetica" "Arial")
  "The desk's own face first.")

;;; ---- colors ----------------------------------------------------------------
;;; the desk's (%LOOK): the columns are panes sunk into the window
(define-symbol-macro +window-bg+    (%look :paper))
(define-symbol-macro +column-bg+    (%look :well))
(define-symbol-macro +hairline+     (%look :grid))
(define-symbol-macro +text-color+   (%look :ink))
(define-symbol-macro +muted-color+  (%look :dim))
(define-symbol-macro +sel-active+   (%look :sel))      ; the selection, in the column the keys move in
(define-symbol-macro +sel-inactive+ (%look :head))     ; and the way there, in the columns before it
(define-symbol-macro +sel-text+     (%look :ink))
(define-symbol-macro +pathbar-bg+   (%look :paper))

;;; ---- helpers ---------------------------------------------------------------
(defun content-height (view-h) (max 0 (- view-h +pathbar-h+)))

(defun active-column-index (columns)
  "Index of the rightmost column that carries a selection (the active/focus
   column), or NIL when nothing is selected anywhere."
  (let ((idx nil))
    (loop for i from 0 for col in columns
          when (column-sel col) do (setf idx i))
    idx))

(defun column-row-count (col)
  (if (eq (column-kind col) :dir) (length (column-entries col)) 0))

(defun column-max-scroll (col view-h)
  (max 0 (- (* (column-row-count col) +row-h+) (content-height view-h))))

(defun column-x (i hscroll) (- (* i +col-w+) hscroll))

(defun fit-text (ctx str maxw)
  "STR trimmed with a trailing ellipsis so it fits in MAXW device px."
  (gesso:set-font ctx +text-size+ :family *font-family*)
  (if (<= (gesso:measure-text ctx str) maxw)
      str
      (let ((ell "…"))
        (loop for n from (1- (length str)) downto 1
              for cand = (concatenate 'string (subseq str 0 n) ell)
              when (<= (gesso:measure-text ctx cand) maxw) do (return cand)
              finally (return ell)))))

(defun %baseline (row-top)
  "Baseline y that vertically centers +text-size+ text in a row starting ROW-TOP."
  (+ row-top (/ +row-h+ 2d0) (* +text-size+ 0.35d0)))

;;; ---- drawing ---------------------------------------------------------------
(defun draw-section-caption (ctx col-x row-top entry)
  "A section's caption in the places column: small, gray, bold, no icon -- not a row to select."
  (gesso:set-fill ctx +muted-color+)
  (gesso:set-font ctx 11d0 :family *font-family* :weight 700)
  (gesso:fill-text ctx (entry-name entry) (+ col-x +row-pad+) (+ row-top +row-h+ -7)))

(defun draw-row (ctx col-x row-top entry active-p selected-p view-h)
  "One directory row: optional selection fill, icon, name, chevron for dirs."
  (declare (ignore view-h))
  (when (eq (entry-kind entry) :header)
    (return-from draw-row (draw-section-caption ctx col-x row-top entry)))
  (let* ((fill (cond ((and selected-p active-p) +sel-active+)
                     (selected-p +sel-inactive+)
                     (t nil)))
         (chosen (and selected-p active-p))
         (fg (if chosen +sel-text+ +text-color+))
         (icon-glyph-color (if chosen +sel-text+ nil)))
    (when fill
      (gesso:set-fill ctx fill)
      (gesso:fill-rect ctx (+ col-x 4) (+ row-top 1) (- +col-w+ 8) (- +row-h+ 2)))
    ;; icon
    (let ((ix (+ col-x +row-pad+)) (iy (+ row-top 4)))
      (if (entry-dir-p entry)
          (case (entry-kind entry)
            (:local (if icon-glyph-color (draw-drive ctx ix iy +sel-text+) (draw-drive ctx ix iy)))
            (:network (if icon-glyph-color (draw-server ctx ix iy +sel-text+) (draw-server ctx ix iy)))
            (t (if icon-glyph-color
                   (draw-folder ctx ix iy +sel-text+ +sel-text+)
                   (draw-folder ctx ix iy))))
          (if icon-glyph-color
              (draw-file ctx ix iy +sel-text+ +sel-text+)
              (draw-file ctx ix iy))))
    ;; name
    (let* ((tx (+ col-x +row-pad+ 22))
           (right-limit (+ col-x +col-w+ (- +row-pad+) -12))
           (name (fit-text ctx (entry-name entry) (- right-limit tx))))
      (gesso:set-fill ctx fg)
      (gesso:set-font ctx +text-size+ :family *font-family*)
      (gesso:fill-text ctx name tx (%baseline row-top)))
    ;; chevron for directories
    (when (entry-dir-p entry)
      (draw-chevron ctx (+ col-x +col-w+ -14) (+ row-top 8)
                    (if chosen +sel-text+ +muted-color+)))))

(defun draw-dir-column (ctx col col-x active-p view-h)
  "Draw a :dir column's background, rows (clipped + scrolled), and its selection."
  (let* ((ch (content-height view-h)))
    ;; background
    (gesso:set-fill ctx +column-bg+)
    (gesso:fill-rect ctx col-x 0 +col-w+ ch)
    ;; clip to the column's content box so scrolled rows never bleed
    (gesso:save ctx)
    (gesso:begin-path ctx)
    (gesso:rect ctx col-x 0 +col-w+ ch)
    (gesso:clip ctx)
    (if (and (column-readable col) (not (column-note col)))
        (loop with scroll = (column-scroll col)
              for i from 0 for entry in (column-entries col)
              for row-top = (- (* i +row-h+) scroll)
              when (and (> (+ row-top +row-h+) 0) (< row-top ch))
                do (draw-row ctx col-x row-top entry active-p
                             (eql (column-sel col) i) view-h))
        ;; unreadable directory, or a place being connected to / that could not be
        (progn
          (gesso:set-fill ctx +muted-color+)
          (gesso:set-font ctx +text-size+ :family *font-family*)
          (let ((note (or (column-note col) "— unreadable —")))
            (gesso:fill-text ctx (fit-text ctx note (- +col-w+ (* 2 +row-pad+)))
                             (+ col-x +row-pad+) (%baseline 0)))))
    (gesso:restore ctx)))

(defun draw-image-preview (ctx col-x img)
  "Draw the pre-scaled thumbnail IMG (a pigment:img, straight-alpha RGBA) in the info
   pane: fit inside a centered box, aspect preserved (never stretched), with a 1px
   hairline border.  gesso:draw-image-rgba maps the source into the unit square
   [0,1]^2 of the CURRENT user space with v=1 at image row 0; warren's canvas is
   top-down, so we translate to the box BOTTOM and use a negative Y scale to flip it
   upright (mirrors the y-up convention draw-image-rgba documents)."
  (let* ((iw (pigment:img-w img)) (ih (pigment:img-h img))
         (bx (+ col-x 16)) (by 16) (bw +preview-box-w+) (bh +preview-box-h+)
         (s (min (/ bw iw) (/ bh ih) 4d0))          ; fit; cap upscale at 4x
         (dw (* iw s)) (dh (* ih s))
         (dx (+ bx (/ (- bw dw) 2d0)))
         (dy (+ by (/ (- bh dh) 2d0))))
    (gesso:save ctx)
    (gesso:translate ctx dx (+ dy dh))
    (gesso:scale ctx dw (- dh))
    (gesso:draw-image-rgba ctx (pigment:img-rgba img) iw ih)
    (gesso:restore ctx)
    ;; 1px hairline border around the drawn rect
    (gesso:set-fill ctx +hairline+)
    (gesso:fill-rect ctx (- dx 1) (- dy 1) (+ dw 2) 1)          ; top
    (gesso:fill-rect ctx (- dx 1) (+ dy dh) (+ dw 2) 1)         ; bottom
    (gesso:fill-rect ctx (- dx 1) (- dy 1) 1 (+ dh 2))          ; left
    (gesso:fill-rect ctx (+ dx dw) (- dy 1) 1 (+ dh 2))))       ; right

(defun draw-preview-loading (ctx col-x)
  "A light placeholder shown while an image preview decodes on the worker thread —
   so selecting a big image never blocks the pump; the real thumbnail pops in later."
  (let* ((bx (+ col-x 16)) (by 16) (bw +preview-box-w+) (bh +preview-box-h+))
    (gesso:set-fill ctx (%look :head))
    (gesso:fill-rect ctx bx by bw bh)
    (gesso:set-fill ctx +hairline+)
    (gesso:fill-rect ctx bx by bw 1) (gesso:fill-rect ctx bx (+ by bh -1) bw 1)
    (gesso:fill-rect ctx bx by 1 bh) (gesso:fill-rect ctx (+ bx bw -1) by 1 bh)
    (gesso:set-fill ctx +muted-color+)
    (gesso:set-font ctx 11d0 :family *font-family*)
    (let ((tw (gesso:measure-text ctx "Loading preview…")))
      (gesso:fill-text ctx "Loading preview…"
                       (+ bx (/ (- bw tw) 2d0)) (+ by (/ bh 2d0) 4)))))

(defun draw-info-column (ctx col col-x view-h)
  "Draw a trailing :info panel for a selected file.  Reads the (async) preview status
   only — NEVER decodes: :ok -> the real thumbnail (name / kind / size / dimensions),
   :loading -> a placeholder, else the generic document glyph (name / kind / size)."
  (let* ((ch (content-height view-h))
         (entry (column-entry col))
         (x (+ col-x +row-pad+ 4))
         (status (column-preview-status col))
         (pv (column-preview col))
         (previewed (and (eq status :ok) (pv-p pv))))
    (gesso:set-fill ctx +column-bg+)
    (gesso:fill-rect ctx col-x 0 +col-w+ ch)
    (cond
      (previewed (draw-image-preview ctx col-x (pv-img pv)))
      ((eq status :loading) (draw-preview-loading ctx col-x))
      (t
       (let ((gx (+ col-x (/ (- +col-w+ 48) 2d0))))
         (gesso:save ctx)
         (gesso:translate ctx gx 34)
         (gesso:scale ctx 3d0 3d0)
         (draw-file ctx 0 0)
         (gesso:restore ctx))
       (when (member status '(:fail :too-big))
         (gesso:set-fill ctx +muted-color+)
         (gesso:set-font ctx 10d0 :family *font-family*)
         (gesso:fill-text ctx (if (eq status :too-big) "preview too large"
                                  "preview unavailable")
                          (+ col-x +row-pad+) 100))))
    (let ((y (if (or previewed (eq status :loading)) 190 118)))
      (gesso:set-fill ctx +text-color+)
      (gesso:set-font ctx 14d0 :family *font-family* :weight 600)
      (gesso:fill-text ctx (fit-text ctx (entry-name entry) (- +col-w+ 24))
                       x y)
      (incf y 26)
      (flet ((line (label value)
               (gesso:set-fill ctx +muted-color+)
               (gesso:set-font ctx 11d0 :family *font-family*)
               (gesso:fill-text ctx label x y)
               (gesso:set-fill ctx +text-color+)
               (gesso:set-font ctx +text-size+ :family *font-family*)
               (gesso:fill-text ctx value x (+ y 16))
               (incf y 40)))
        (line "Kind" (file-kind entry))
        (line "Size" (human-size (entry-size entry)))
        (when previewed
          (line "Dimensions" (format nil "~D × ~D" (pv-ow pv) (pv-oh pv))))))))

(defun current-path-string (columns)
  "The full path of the active selection (for the path bar), or the root path."
  (let ((idx (active-column-index columns)))
    (if idx
        (let* ((col (nth idx columns))
               (e (column-selected-entry col)))
          (cond ((and e (entry-path e)) (namestring (entry-path e)))
                ((column-path col) (namestring (column-path col)))
                (t "")))
        (if (and columns (column-path (first columns))) (namestring (column-path (first columns))) ""))))

(defun draw-view (ctx columns hscroll view-w view-h)
  "Repaint the whole browser into CTX: window backdrop, every visible column with
   its hairline separator, and the bottom path bar."
  (let ((active (active-column-index columns)))
    ;; backdrop (shows through past the last column)
    (gesso:set-fill ctx +window-bg+)
    (gesso:fill-rect ctx 0 0 view-w view-h)
    ;; columns
    (loop for i from 0 for col in columns
          for cx = (column-x i hscroll)
          when (and (> (+ cx +col-w+) 0) (< cx view-w)) do
            (if (eq (column-kind col) :info)
                (draw-info-column ctx col cx view-h)
                (draw-dir-column ctx col cx (eql active i) view-h))
            ;; right-edge hairline
            (gesso:set-fill ctx +hairline+)
            (gesso:fill-rect ctx (+ cx +col-w+ -1) 0 1 (content-height view-h)))
    ;; path bar
    (let ((y (content-height view-h)))
      (gesso:set-fill ctx +pathbar-bg+)
      (gesso:fill-rect ctx 0 y view-w +pathbar-h+)
      (gesso:set-fill ctx +hairline+)
      (gesso:fill-rect ctx 0 y view-w 1)
      (gesso:set-fill ctx (%look :soft))
      (gesso:set-font ctx 11d0 :family *font-family*)
      (gesso:fill-text ctx (fit-text ctx (current-path-string columns) (- view-w 20))
                       10 (+ y (/ +pathbar-h+ 2d0) 3.5d0)))))

;;; ---- hit-testing -----------------------------------------------------------
(defun hit-test (columns hscroll view-w view-h x y)
  "Map device point (X,Y) to (values column-index row-index), or NIL when the
   point is outside any column's content area or in the path bar.  ROW-INDEX may
   exceed the entry count (caller ignores empty rows)."
  (declare (ignore view-w))
  (when (< y (content-height view-h))
    (let ((i (floor (+ x hscroll) +col-w+)))
      (when (and (>= i 0) (< i (length columns)))
        (let* ((col (nth i columns)))
          (when (eq (column-kind col) :dir)
            (let ((row (floor (+ y (column-scroll col)) +row-h+)))
              (values i row))))))))
