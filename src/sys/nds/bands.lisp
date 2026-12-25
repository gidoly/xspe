;;;; bands.lisp - --check-bands: each frame's 2D made a second time from bands of lines, as a GPU would make it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The processor makes a line of both engines at its HBlank, from the
;;;; memories as they are then (gpu.lisp). A GPU would make many lines at
;;;; once, from a copy of the memories. This file is such a copy and such
;;;; draws, done by the processor, so that a run says whether the marks of
;;;; the writers (vram.lisp's *PICTURE-CHANGED*) are complete, and how many
;;;; draws the frames of a program need.
;;;;
;;;;   a row       at each HBlank, what a line takes from the engines and not
;;;;               from a memory: the registers, the affine points, on or off
;;;;   a band      lines whose memories are the same. A mark on a page that
;;;;               an engine can read as the line begins ends the band: it is
;;;;               drawn from the copy, and then the marked pages are copied.
;;;;               A mark on any other page waits, and is copied with the
;;;;               next band's or at the next frame's first line
;;;;   a draw      lines of a band whose registers choose the same code
;;;;               (ROW-KEY), and of which none reads what an earlier one
;;;;               of them captured: what one pipeline could draw at once
;;;;
;;;; The second drawing is the engines' own code (E2D-LINE) on engines of its
;;;; own: for its time the spaces' pages point into the copy, and the
;;;; palettes and OAM hold the copy's bytes. The display capture writes into
;;;; the copy then, as a GPU's would stay on the card; the 3D picture and the
;;;; main memory display are taken as they are.
;;;;
;;;; A state saved with the check on holds the copy's pages, which are guest
;;;; memory that nothing of the machine reads; its variables are the same.

(in-package :sys.nds)

(declaim (type u64 *opt-bands*))
(defparameter *opt-bands* 0)

(defconstant +bands-pal+ (+ +bands-store+ +vram-size+))
(defconstant +bands-oam+ (+ +bands-pal+ +pal-size+))
(defconstant +row-regs+ 112)

(declaim (type (simple-array u8 (43008)) *row-regs*) (type (simple-array (signed-byte 32) (3072)) *row-points*)
         (type (simple-array u8 (384)) *row-on* *row-capturing*) (type (simple-array u32 (153)) *bands-page* *bands-page-kept*)
         (type (simple-array u32 (98304)) *bands-frame*) (type (simple-array u8 (192)) *row-top*)
         (type isa.nds2d:e2d *bands-ea* *bands-eb*) (type u32 *bands-start* *bands-in-frame* *draws-in-frame*)
         (type u8 *bands-ready*) (type (simple-array u64 (6)) *bands-hist* *draws-hist*)
         (type u64 *bands-frames* *bands-bad-frames* *bands-bad-pixels* *bands-total* *draws-total*
               *bands-pages* *bands-by-capture* *lines-captured* *bands-by-pal* *bands-by-oam* *bands-by-vram* *bands-by-map*))
(defparameter *row-regs* (make-array 43008 :element-type 'u8 :initial-element 0))      ; line, engine, register
(defparameter *row-points* (make-array 3072 :element-type '(signed-byte 32) :initial-element 0))    ; line, engine, 8 points
(defparameter *row-on* (make-array 384 :element-type 'u8 :initial-element 0))
(defparameter *row-capturing* (make-array 384 :element-type 'u8 :initial-element 0))
(defparameter *row-top* (make-array 192 :element-type 'u8 :initial-element 0))         ; 1: engine A above
(defparameter *bands-page* (make-array 153 :element-type 'u32 :initial-element 0))     ; the copy's pages, in the copy
(defparameter *bands-page-kept* (make-array 153 :element-type 'u32 :initial-element 0))
(defparameter *bands-frame* (make-array 98304 :element-type 'u32 :initial-element 0))
(defparameter *bands-ea* (isa.nds2d:make-e2d))
(defparameter *bands-eb* (isa.nds2d:make-e2d :id 1))
(defparameter *bands-start* 0)           ; the band's first line
(defparameter *bands-ready* 0)           ; 1 from a frame's line 0 to its vertical blank
(defparameter *bands-in-frame* 0)
(defparameter *draws-in-frame* 0)
;; frames by their count: 1, 2, 3-4, 5-16, 17-64, more
(defparameter *bands-hist* (make-array 6 :element-type 'u64 :initial-element 0))
(defparameter *draws-hist* (make-array 6 :element-type 'u64 :initial-element 0))
(defparameter *bands-frames* 0)
(defparameter *bands-bad-frames* 0)
(defparameter *bands-bad-pixels* 0)
(defparameter *bands-total* 0)
(defparameter *draws-total* 0)
(defparameter *bands-pages* 0)           ; the pages of VRAM copied, 16 KiB each
(defparameter *bands-by-pal* 0)          ; the bands that a mark of each kind ended (one may have several)
(defparameter *bands-by-oam* 0)
(defparameter *bands-by-vram* 0)
(defparameter *bands-by-map* 0)
(defparameter *bands-by-capture* 0)      ; the draws that begin where a line reads what the draw before it captured
(defparameter *lines-captured* 0)
(declaim (type (simple-array u32 (2048)) *captured-by*) (type u32 *draw-number*))
(defparameter *captured-by* (make-array 2048 :element-type 'u32 :initial-element 0))   ; by 256 bytes of banks A-D
(defparameter *draw-number* 0)

;; the check's, not the machine's
(define-run-variables *opt-bands* *row-regs* *row-points* *row-on* *row-capturing* *row-top* *bands-page*
                      *bands-page-kept* *bands-frame* *bands-ea* *bands-eb* *bands-start* *bands-ready*
                      *bands-in-frame* *draws-in-frame* *bands-hist* *draws-hist* *bands-frames*
                      *bands-bad-frames* *bands-bad-pixels* *bands-total* *draws-total* *bands-pages* *bands-by-pal*
                      *bands-by-oam* *bands-by-vram* *bands-by-map* *bands-by-capture* *lines-captured* *captured-by*
                      *draw-number* *picture-changed*)

;;; ---- the copy ----

(defun bands-move (to from n)
  "N bytes, a multiple of 8"
  (declare (type u32 to from n))
  (loop for i from 0 below n by 8 do (mem-write 64 (+ to i) (mem-read 64 (+ from i) :le) :le))
  nil)

(defun bands-swap (a b n)
  (declare (type u32 a b n))
  (loop for i from 0 below n by 8
        do (let ((x (mem-read 64 (+ a i) :le)))
             (declare (type u64 x))
             (mem-write 64 (+ a i) (mem-read 64 (+ b i) :le) :le)
             (mem-write 64 (+ b i) x :le)))
  nil)

(defun bands-copy ()
  "every marked page into the copy, and the marks gone"
  (let ((marks *picture-changed*))
    (declare (type u64 marks))
    (dotimes (p 41)
      (when (logbitp p marks)
        (bands-move (+ +bands-store+ (ash p 14)) (+ +vram-store+ (ash p 14)) #x4000)
        (setq *bands-pages* (+ *bands-pages* 1))))
    (when (logbitp +changed-pal+ marks) (bands-move +bands-pal+ +pal-base+ +pal-size+))
    (when (logbitp +changed-oam+ marks) (bands-move +bands-oam+ +oam-base+ +pal-size+))
    (when (logbitp +changed-map+ marks)
      (dotimes (i +vram-pages+)
        (let ((e (aref *vram-page* i)))
          (declare (type u32 e))
          (setf (aref *bands-page* i) (if (= e 0) 0 (+ (- e +vram-store+) +bands-store+))))))
    (setq *compose-copied* (logior *compose-copied* marks) *picture-changed* 0))
  nil)

(defun bands-marks-seen ()
  "the marks that an engine can see at this line: not those on VRAM pages that lie in no space it reads"
  (let* ((marks *picture-changed*) (seen 0) (cnt (isa.nds2d:e2d-dispcnt *nds-ea*))
         ;; of the LCDC space only the bank DISPCNT names is read, by display mode 2 and by the capture
         (bank (+ 64 (* 8 (ldb (byte 2 18) cnt))))
         (lcdc (or (= (ldb (byte 2 16) cnt) 2) (= (isa.nds2d::e2d-capturing *nds-ea*) 1))))
    (declare (type u64 marks seen) (type u32 cnt bank))
    (when (= (logand marks (- (ash 1 41) 1)) 0) (return-from bands-marks-seen marks))
    (dotimes (i 115)
      (let ((e (aref *vram-page* i)))
        (declare (type u32 e))
        (when (and (/= e 0)
                   (or (< i 64) (>= i 105) (and lcdc (>= i bank) (< i (+ bank 8)))))
          (setq seen (logior seen (wrap 64 (ash 1 (ash (- e +vram-store+) -14))))))))
    (logand marks (logior seen (ash 7 41)))))

;;; ---- rows ----

(defun row-put (line b e)
  (declare (type u32 line b) (type isa.nds2d:e2d e))
  (let* ((k (+ (* 2 line) b)) (at (* k +row-regs+)) (p (* 8 k)))
    (declare (type u32 k at p))
    (dotimes (i +row-regs+) (setf (aref *row-regs* (+ at i)) (aref (isa.nds2d:e2d-regs e) i)))
    (dotimes (i 2)
      (setf (aref *row-points* (+ p i)) (aref (isa.nds2d::e2d-ref-x e) i)
            (aref *row-points* (+ p 2 i)) (aref (isa.nds2d::e2d-ref-y e) i)
            (aref *row-points* (+ p 4 i)) (aref (isa.nds2d::e2d-mref-x e) i)
            (aref *row-points* (+ p 6 i)) (aref (isa.nds2d::e2d-mref-y e) i)))
    (setf (aref *row-on* k) (isa.nds2d:e2d-on e) (aref *row-capturing* k) (isa.nds2d::e2d-capturing e)))
  nil)

(defun row-take (line b e)
  "engine E as it was when LINE began"
  (declare (type u32 line b) (type isa.nds2d:e2d e))
  (let* ((k (+ (* 2 line) b)) (at (* k +row-regs+)) (p (* 8 k)))
    (declare (type u32 k at p))
    (dotimes (i +row-regs+) (setf (aref (isa.nds2d:e2d-regs e) i) (aref *row-regs* (+ at i))))
    (dotimes (i 2)
      (setf (aref (isa.nds2d::e2d-ref-x e) i) (aref *row-points* (+ p i))
            (aref (isa.nds2d::e2d-ref-y e) i) (aref *row-points* (+ p 2 i))
            (aref (isa.nds2d::e2d-mref-x e) i) (aref *row-points* (+ p 4 i))
            (aref (isa.nds2d::e2d-mref-y e) i) (aref *row-points* (+ p 6 i))))
    (setf (isa.nds2d:e2d-on e) (aref *row-on* k) (isa.nds2d::e2d-capturing e) (aref *row-capturing* k)))
  nil)

(defun row-key-same-p (line)
  "do LINE's registers choose the code that the line above has? DISPCNT, BGxCNT, WININ and WINOUT, BLDCNT, the
   capture's control, the master brightness's mode, the engines on, the screens; the rest are values"
  (declare (type u32 line))
  (let ((same (= (aref *row-top* line) (aref *row-top* (- line 1)))))
    (dotimes (b 2)
      (let* ((k (+ (* 2 line) b)) (at (* k +row-regs+)) (above (- at (* 2 +row-regs+))))
        (declare (type u32 k at above))
        (when (or (/= (aref *row-on* k) (aref *row-on* (- k 2)))
                  (/= (aref *row-capturing* k) (aref *row-capturing* (- k 2))))
          (setq same nil))
        (dotimes (i +row-regs+)
          (when (and (or (< i 4) (and (>= i 8) (< i 16)) (and (>= i #x48) (< i #x4C)) (= i #x50) (= i #x51)
                         (and (>= i #x64) (< i #x68)) (= i #x6D))
                     (/= (aref *row-regs* (+ at i)) (aref *row-regs* (+ above i))))
            (setq same nil)))))
    same))

;;; ---- draws ----

;;; A capture writes while the screen is drawn, and a pipeline that draws many lines reads what was there before
;;; them. Two things read the bank that a capture may write (it is in the LCDC space, so no background and no object
;;; is there): display mode 2, and the capture's source B. What a line reads and writes is counted in blocks of 256
;;; bytes, which every offset and width is a multiple of. A line's own capture is no matter: it reads first (cap.lisp).

(defmacro capture-lines (cap) `(case (bit-field ,cap 20 2) (1 64) (3 192) (t 128)))
(defmacro capture-blocks (cap) "a line's" `(if (= (bit-field ,cap 20 2) 0) 1 2))
(defun captured-by-draw-p (bank at n)
  "did the draw *DRAW-NUMBER* capture one of the N blocks from AT on, in the bank whose first block is BANK?"
  (declare (type u32 bank at n))
  (dotimes (i n nil)
    (when (= (aref *captured-by* (+ bank (logand (+ at i) 511))) *draw-number*) (return t))))
(defun capture-reads-own-p (line)
  "does LINE read what an earlier line of the draw *DRAW-NUMBER* captured?"
  (declare (type u32 line))
  (let* ((e *bands-ea*) (cnt (isa.nds2d:e2d-dispcnt e)) (cap (isa.nds2d:e2d-capcnt e))
         (bank (* 512 (bit-field cnt 18 2)))
         (shown (= (bit-field cnt 16 2) 2)))
    (declare (type u32 cnt cap bank))
    (or (and shown (captured-by-draw-p bank (* 2 line) 2))
        ;; source B, from VRAM, unless source A alone is captured
        (and (= (isa.nds2d::e2d-capturing e) 1) (< line (capture-lines cap)) (= (bit-at cap 25) 0)
             (/= (bit-field cap 29 2) 0)
             (captured-by-draw-p bank (+ (if shown 0 (* 128 (bit-field cap 26 2))) (* 2 line)) (capture-blocks cap))))))

(defun capture-note (line)
  "what LINE captures is the draw's"
  (declare (type u32 line))
  (let* ((e *bands-ea*) (cap (isa.nds2d:e2d-capcnt e)) (n (capture-blocks cap)) (bank (* 512 (bit-field cap 16 2)))
         (at (+ (* 128 (bit-field cap 18 2)) (* n line))))
    (declare (type u32 cap n bank at))
    (when (and (= (isa.nds2d:e2d-on e) 1) (= (isa.nds2d::e2d-capturing e) 1) (< line (capture-lines cap)))
      (setq *lines-captured* (+ *lines-captured* 1))
      (dotimes (i n) (setf (aref *captured-by* (+ bank (logand (+ at i) 511))) *draw-number*))))
  nil)

(defun bands-draw (first end)
  "the lines from FIRST to before END from the copy and the rows, into *BANDS-FRAME*"
  (declare (type u32 first end))
  (dotimes (i +vram-pages+)
    (setf (aref *bands-page-kept* i) (aref *vram-page* i) (aref *vram-page* i) (aref *bands-page* i)))
  (bands-swap +bands-pal+ +pal-base+ +pal-size+)
  (bands-swap +bands-oam+ +oam-base+ +pal-size+)
  (setq *compose-bands* 1)
  (loop for line from first below end
        do (row-take line 0 *bands-ea*)
           (row-take line 1 *bands-eb*)
           ;; the main memory display's line, which the FIFO has filled by its HBlank
           (dotimes (x 256)
             (let ((i (+ (* line 256) x)))
               (setf (aref (isa.nds2d::e2d-mmem *bands-ea*) i) (aref (isa.nds2d::e2d-mmem *nds-ea*) i))))
           (let ((own (and (/= line first) (capture-reads-own-p line))))
             (when own (setq *bands-by-capture* (+ *bands-by-capture* 1)))
             (when (or (= line first) own (not (row-key-same-p line)))
               (setq *draws-in-frame* (+ *draws-in-frame* 1) *draw-number* (wrap 32 (+ *draw-number* 1)))))
           (capture-note line)
           (isa.nds2d:e2d-line *bands-ea* line)
           (isa.nds2d:e2d-line *bands-eb* line)
           (let* ((top (aref *row-top* line)) (ra (if (= top 1) line (+ line 192)))
                  (rb (if (= top 1) (+ line 192) line)))
             (declare (type u32 top ra rb))
             (dotimes (x 256)
               (setf (aref *bands-frame* (+ (* ra 256) x)) (aref (isa.nds2d:e2d-out *bands-ea*) x)
                     (aref *bands-frame* (+ (* rb 256) x)) (aref (isa.nds2d:e2d-out *bands-eb*) x)))))
  (setq *compose-bands* 0)
  (bands-swap +bands-pal+ +pal-base+ +pal-size+)
  (bands-swap +bands-oam+ +oam-base+ +pal-size+)
  (dotimes (i +vram-pages+) (setf (aref *vram-page* i) (aref *bands-page-kept* i)))
  (setq *bands-in-frame* (+ *bands-in-frame* 1))
  nil)

(defun bands-line (line)
  "LINE's HBlank, before the processor makes it: the band ended where a memory changed, and the line's row"
  (declare (type u32 line))
  (when (= *opt-bands* 1)
    (when (= line 0)
      (bands-copy)
      (setq *bands-start* 0 *bands-in-frame* 0 *draws-in-frame* 0 *bands-ready* 1))
    (when (= *bands-ready* 1)
      (let ((seen (if (= *picture-changed* 0) 0 (bands-marks-seen))))
        (declare (type u64 seen))
        (when (/= seen 0)
          (when (logbitp +changed-pal+ seen) (setq *bands-by-pal* (+ *bands-by-pal* 1)))
          (when (logbitp +changed-oam+ seen) (setq *bands-by-oam* (+ *bands-by-oam* 1)))
          (when (logbitp +changed-map+ seen) (setq *bands-by-map* (+ *bands-by-map* 1)))
          (when (/= (logand seen (- (ash 1 41) 1)) 0) (setq *bands-by-vram* (+ *bands-by-vram* 1)))
          (bands-draw *bands-start* line)
          (bands-copy)
          (setq *bands-start* line)))
      (row-put line 0 *nds-ea*)
      (row-put line 1 *nds-eb*)
      (setf (aref *row-top* line) (bit-at *powcnt1* 15))))
  nil)

(defun board-loaded ()
  "a state was loaded: its memories are not the copy's, and a frame that had begun is not compared"
  (setq *picture-changed* +changed-all+ *compose-changed* +changed-all+ *compose-copied* +changed-all+ *bands-ready* 0)
  (saves-loaded)
  (nds-gx-thread-start)
  (nds-spu-thread-start)
  nil)

(defun bands-bucket (n)
  (declare (type u32 n))
  (cond ((<= n 1) 0) ((= n 2) 1) ((<= n 4) 2) ((<= n 16) 3) ((<= n 64) 4) (t 5)))

(defun bands-frame ()
  "line 192: the last band drawn, and the frame compared with the processor's"
  (when (and (= *opt-bands* 1) (= *bands-ready* 1))
    (bands-draw *bands-start* 192)
    (let ((bad 0) (at 0))
      (declare (type u32 bad at))
      (dotimes (i 98304)
        (when (/= (aref *bands-frame* i) (aref *nds-frame* i))
          (when (= bad 0) (setq at i))
          (setq bad (+ bad 1))))
      (when (> bad 0)
        (when (< *bands-bad-frames* 8)
          (say 0 "nds: bands: frame " (udec *gpu-frames*) ": " (udec bad) " pixels differ, the first at x "
               (udec (logand at 255)) " line " (udec (ash at -8)) ": " (hex (aref *bands-frame* at) 6) " for "
               (hex (aref *nds-frame* at) 6)))
        (setq *bands-bad-frames* (+ *bands-bad-frames* 1) *bands-bad-pixels* (+ *bands-bad-pixels* bad))))
    (setf (aref *bands-hist* (bands-bucket *bands-in-frame*)) (+ (aref *bands-hist* (bands-bucket *bands-in-frame*)) 1)
          (aref *draws-hist* (bands-bucket *draws-in-frame*)) (+ (aref *draws-hist* (bands-bucket *draws-in-frame*)) 1))
    (setq *bands-frames* (+ *bands-frames* 1) *bands-total* (+ *bands-total* *bands-in-frame*)
          *draws-total* (+ *draws-total* *draws-in-frame*) *bands-ready* 0))
  nil)

(defmacro bands-hist-say (what h)
  `(say 0 "nds: bands: frames by their " ,what ": one " (udec (aref ,h 0)) ", two " (udec (aref ,h 1)) ", 3-4 "
       (udec (aref ,h 2)) ", 5-16 " (udec (aref ,h 3)) ", 17-64 " (udec (aref ,h 4)) ", more " (udec (aref ,h 5))))

(defun bands-say ()
  (when (= *opt-bands* 1)
    (say 0 "nds: bands: " (udec *bands-frames*) " frames made twice, " (udec *bands-bad-frames*) " differ in "
         (udec *bands-bad-pixels*) " pixels; " (udec *bands-total*) " bands, " (udec *draws-total*) " draws, "
         (udec *bands-pages*) " pages of VRAM copied")
    (bands-hist-say "bands" *bands-hist*)
    (bands-hist-say "draws" *draws-hist*)
    (say 0 "nds: bands: ended by the palettes " (udec *bands-by-pal*) ", OAM " (udec *bands-by-oam*) ", VRAM "
         (udec *bands-by-vram*) ", the banks' places " (udec *bands-by-map*)
         "; draws ended by a line that reads what they captured " (udec *bands-by-capture*) ", of "
         (udec *lines-captured*) " lines captured"))
  nil)
