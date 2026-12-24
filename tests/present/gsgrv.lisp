;;;; gsgrv.lisp - the PS2 GS shaders (src/isel/guest-gs.lisp) built as grv graphs through sxgrv.lisp and run on grvrun against the CPU GS reference (no GPU hardware needed).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds the GS shaders (transfer, CLUT load, picture, copy, and the two of the rules that draw) from
;;;; src/isel/guest-gs.lisp through src/present/sxgrv.lisp, runs the first four on src/isel/grvrun.lisp (8 lanes, 64-bit
;;;; i64/f64, compute bindings 0..3 and atomics; what draws is present_gsrules' matter), and checks
;;;; bit-exact agreement (0 words apart) with the CPU GS reference (src/isa/gs).

(defpackage :present-gsgrv-test
  (:use :cl :core :isa.gs :present :gsvk))

(in-package :present-gsgrv-test)

;;; ---- 4 compute bindings for grvrun (0 local memory + CLUT + snap, 1 params, 2 picture, 3 upload) --------

(defconstant +mem-words+ 4194304)  ; 1024 x 4096 words: rows 0..1023 GS mem, 1024..2047 CLUT, 2048..3071 snap
(defconstant +param-words+ 256)
(defconstant +out-words+ 4096)
(defconstant +up-words+ 65536)

(declaim (type (simple-array u32 (4194304)) *g-mem*)
         (type (simple-array u32 (256)) *g-params*)
         (type (simple-array u32 (4096)) *g-out*)
         (type (simple-array u32 (65536)) *g-up*)
         (type (simple-array u32 (8192)) *g-frame*)
         (type (simple-array u32 (4096)) *g-banks*)
         (type gsm *ref*)
         (type u32 *seed*))
(defvar *g-mem* (make-array 4194304 :element-type 'u32 :initial-element 0))
(defvar *g-params* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *g-out* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *g-up* (make-array 65536 :element-type 'u32 :initial-element 0))
(defvar *g-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *g-banks* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *ref* (make-gsm))
(defparameter *seed* #x13579BDF)

(defun rnd (n)
  (declare (type u32 n))
  (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223)))
  (if (= n 0) 0 (mod (ash *seed* -8) n)))

(defun rnd32 () (logior (ash (rnd 65536) 16) (rnd 65536)))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (case binding
      (0 (if (< w +mem-words+) (aref *g-mem* w) 0))
      (1 (if (< w +param-words+) (aref *g-params* w) 0))
      (2 (if (< w +out-words+) (aref *g-out* w) 0))
      (3 (if (< w +up-words+) (aref *g-up* w) 0))
      (t 0))))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (case binding
      (0 (when (< w +mem-words+) (setf (aref *g-mem* w) val)))
      (1 (when (< w +param-words+) (setf (aref *g-params* w) val)))
      (2 (when (< w +out-words+) (setf (aref *g-out* w) val)))
      (3 (when (< w +up-words+) (setf (aref *g-up* w) val)))))
  nil)

(defun isel::grvrun-atomic (op binding addr val)
  (declare (type u32 op binding addr val))
  (let* ((w (ash addr -2))
         (old (if (and (= binding 0) (< w +mem-words+)) (aref *g-mem* w) 0))
         (nv (cond ((= op 0) (wrap 32 (+ old val)))
                   ((= op 1) (logand old val))
                   (t (logior old val)))))
    (declare (type u32 w old nv))
    (when (and (= binding 0) (< w +mem-words+)) (setf (aref *g-mem* w) nv))
    old))

(defun gp! (idx val)
  (declare (type u32 idx val))
  (setf (aref *g-params* idx) val)
  nil)

(defmacro p! (name val) `(gp! (sx-param-index ,name) (wrap 32 ,val)))

(defun clear-params ()
  (dotimes (i +param-words+) (setf (aref *g-params* i) 0))
  nil)

(defun dispatch-grv (w h)
  "dispatch the built grv graph over W x H invocations in 8-lane waves (*GRV-GROUP-LOG2* = 3)"
  (declare (type u32 w h))
  (p! :w w)
  (p! :h h)
  ;; param(0) = byte offset 0 into binding 1; param(1..7) mirror words 0..6 (sxgrv.lisp)
  (setf (aref *g-frame* isel::+gf-ctl+) 255
        (aref *g-frame* isel::+gf-param+) 0)
  (dotimes (k 7) (setf (aref *g-frame* (+ isel::+gf-param+ 1 k)) (aref *g-params* k)))
  (isel::grvrun-prepare)
  (let ((gx-n (floor (+ w 7) 8)) (why 0))
    (declare (type u32 gx-n why))
    (dotimes (gy h)
      (dotimes (gx gx-n)
        (let ((r (isel::grvrun-wave *g-frame* *g-banks* gx gy 0 0)))
          (declare (type u32 r))
          (when (/= r 0) (setq why r)))))
    why))

(defun sync-ref-to-dev (pages)
  "copy the first PAGES pages of *REF*'s memory into *G-MEM*"
  (declare (type u32 pages))
  (let ((m (gsm-mem *ref*)))
    (dotimes (i (* pages 2048)) (setf (aref *g-mem* i) (aref m i))))
  nil)

(defun diff-pages (first n)
  "words differing between *G-MEM* and *REF*'s memory across pages FIRST .. FIRST + N - 1"
  (declare (type u32 first n))
  (let ((m (gsm-mem *ref*)) (bad 0) (w0 (* first 2048)))
    (declare (type u32 bad w0))
    (dotimes (i (* n 2048))
      (unless (= (aref *g-mem* (+ w0 i)) (aref m (+ w0 i)))
        (setq bad (+ bad 1))))
    bad))

(defun say-stat (name live full)
  (declare (type string name) (type u32 live full))
  (host-write-string "shader ") (host-write-string name)
  (host-write-string ": full ") (host-write-udec full)
  (host-write-string ", live ") (host-write-udec live)
  (host-newline))

(defun say-check (name why apart)
  (declare (type string name) (type u32 why apart))
  (host-write-string "check ") (host-write-string name)
  (host-write-string ": why ") (host-write-udec why)
  (host-write-string ", words apart ") (host-write-udec apart)
  (host-newline))

;;; ---- 1. Build check: all GS shaders build cleanly through sxgrv (no overflow) -------------------------

(defun test-build-all ()
  (setq isel::*grv-group-log2* 3)
  (flet ((one (name fn)
           (funcall fn)
           (say-stat name (isel::grv-dead) isel::*grv-full*)))
    (one "xfer" #'gsvk-xfer-shader)
    (one "clut" #'gsvk-clut-shader)
    (one "picture" #'gsvk-picture-shader)
    (one "copy" #'gsvk-copy-shader)
    (one "batch" #'gs-batch-shader)
    (one "batch-walk" #'gs-batch-walk-shader))
  nil)

;;; ---- 2. Transfer shader across 9 GS formats (including 24-bit cross-word & sub-word atomics) ------------

(defun run-xfer-case (psm page bw dx dy w h)
  (declare (type u32 psm page bw dx dy w h))
  (let* ((bp (* 32 page))
         (bits (gs-psm-bits psm))
         (npix (* w h))
         (nwords64 (floor (+ (* npix bits) 63) 64))
         (nwords32 (* 2 nwords64))
         (rows (floor (+ npix (- +gx-row+ 1)) +gx-row+)))
    (declare (type u32 bp bits npix nwords64 nwords32 rows))
    ;; CPU reference
    (gs-write *ref* #x50 (logior (ash bp 32) (ash bw 48) (ash psm 56)))
    (gs-write *ref* #x51 (logior (ash dx 32) (ash dy 48)))
    (gs-write *ref* #x52 (logior w (ash h 32)))
    (gs-write *ref* #x53 0)
    ;; upload words in *G-UP* starting at 0, then 2 pad words, then 16-word rec, then row table
    (dotimes (i nwords64)
      (let ((lo (rnd32)) (hi (rnd32)))
        (declare (type u32 lo hi))
        (setf (aref *g-up* (* 2 i)) lo (aref *g-up* (+ (* 2 i) 1)) hi)
        (gs-hwreg *ref* (logior (ash hi 32) lo))))
    (setf (aref *g-up* nwords32) 0 (aref *g-up* (+ nwords32 1)) 0)
    (let* ((recs (+ nwords32 2)) (rowtab (+ recs +gx-rec-words+)))
      (declare (type u32 recs rowtab))
      (setf (aref *g-up* recs) (gs-psm-kind psm)
            (aref *g-up* (+ recs 1)) (gs-psm-z psm)
            (aref *g-up* (+ recs 2)) (gs-psm-s psm)
            (aref *g-up* (+ recs 3)) (gs-psm-shift psm)
            (aref *g-up* (+ recs 4)) (gs-psm-mask psm)
            (aref *g-up* (+ recs 5)) bits
            (aref *g-up* (+ recs 6)) bp
            (aref *g-up* (+ recs 7)) bw
            (aref *g-up* (+ recs 8)) dx
            (aref *g-up* (+ recs 9)) dy
            (aref *g-up* (+ recs 10)) w
            (aref *g-up* (+ recs 11)) 0
            (aref *g-up* (+ recs 12)) 0
            (aref *g-up* (+ recs 13)) 0
            (aref *g-up* (+ recs +gx-n+)) npix
            (aref *g-up* (+ recs +gx-row0+)) 0)
      (dotimes (r rows) (setf (aref *g-up* (+ rowtab r)) 0))
      (clear-params)
      (p! :gx-words 0) (p! :gx-recs recs) (p! :gx-rows rowtab)
      (dispatch-grv +gx-row+ rows))))

(defun test-xfer ()
  (gs-reset *ref*)
  ;; seed pages 0..15 with deterministic random data so sub-word AND/OR atomics preserve untouched bits
  (let ((m (gsm-mem *ref*)))
    (dotimes (i (* 16 2048)) (setf (aref m i) (rnd32))))
  (sync-ref-to-dev 16)
  (gsvk-xfer-shader)
  (let ((why 0))
    (declare (type u32 why))
    ;; PSMCT32, PSMCT24, PSMCT16, PSMCT16S, PSMT8, PSMT4, PSMT8H, PSMT4HL, PSMT4HH
    (setq why (logior why (run-xfer-case #x00 0 1 3 5 11 7)))
    (setq why (logior why (run-xfer-case #x01 1 1 2 3 9 6)))
    (setq why (logior why (run-xfer-case #x02 2 1 5 4 13 9)))
    (setq why (logior why (run-xfer-case #x0A 3 1 1 7 15 8)))
    (setq why (logior why (run-xfer-case #x13 4 2 7 3 17 9)))
    (setq why (logior why (run-xfer-case #x14 5 2 3 5 23 11)))
    (setq why (logior why (run-xfer-case #x1B 6 1 4 2 10 6)))
    (setq why (logior why (run-xfer-case #x24 7 1 2 6 12 7)))
    (setq why (logior why (run-xfer-case #x2C 8 1 6 1 10 8)))
    (say-check "xfer (9 formats)" why (diff-pages 0 16)))
  nil)

;;; ---- 3. CLUT load shader (CSM1 256-entry, CSM1 16-entry with CSA, CSM2) ----------------------------------

(defun test-clut ()
  ;; Use *REF* memory already seeded; load CLUT from page 0 (PSMCT32) and page 2 (PSMCT16)
  (gsvk-clut-shader)
  (let ((why 0) (apart 0))
    (declare (type u32 why apart))
    ;; Case A: CSM1 256-entry PSMCT32 from page 0 (bp=0, bw=1) into row 1024
    (gs-write *ref* #x06 (logior 0 (ash 1 14) (ash #x13 20) (ash 6 26) (ash 6 30) (ash 0 37) (ash 0 51) (ash 1 61)))
    (clear-params)
    (p! :gc-csm 0) (p! :gc-kind (gs-psm-kind #x00)) (p! :gc-s 0) (p! :gc-mask (gs-psm-mask #x00))
    (p! :gc-bp 0) (p! :gc-bw 1) (p! :gc-x 0) (p! :gc-y 0) (p! :gc-four 0) (p! :gc-base 0)
    (p! :gc-row 1024) (p! :gc-prev 1024)
    (setq why (logior why (dispatch-grv 256 1)))
    (dotimes (i 256)
      (unless (= (aref *g-mem* (+ (* 1024 1024) i)) (aref (gsm-clut *ref*) i))
        (setq apart (+ apart 1))))
    ;; Case B: CSM1 16-entry PSMCT16 from page 2 (bp=64, bw=1), CSA=3 (base 48), into row 1025 preserving row 1024
    (gs-write *ref* #x06 (logior 0 (ash 1 14) (ash #x14 20) (ash 6 26) (ash 6 30) (ash 64 37) (ash 2 51) (ash 3 56) (ash 1 61)))
    (clear-params)
    (p! :gc-csm 0) (p! :gc-kind (gs-psm-kind #x02)) (p! :gc-s 0) (p! :gc-mask (gs-psm-mask #x02))
    (p! :gc-bp 64) (p! :gc-bw 1) (p! :gc-x 0) (p! :gc-y 0) (p! :gc-four 1) (p! :gc-base 48)
    (p! :gc-row 1025) (p! :gc-prev 1024)
    (setq why (logior why (dispatch-grv 256 1)))
    (dotimes (i 256)
      (unless (= (aref *g-mem* (+ (* 1025 1024) i)) (aref (gsm-clut *ref*) i))
        (setq apart (+ apart 1))))
    (say-check "clut (CSM1 256 + 16)" why apart))
  nil)

;;; ---- 4. Picture shader (circuit 1, circuit 2, merged PMODE) ---------------------------------------------

(defun set-circuit-params (dispfb n)
  (declare (type u64 dispfb) (type u8 n))
  (let* ((psm (gsf dispfb 15 5))
         (kind (gs-psm-kind psm)) (z (gs-psm-z psm)) (s (gs-psm-s psm))
         (shift (gs-psm-shift psm)) (mask (gs-psm-mask psm))
         (c (case psm ((#x02 #x0A #x32 #x3A) 1) ((#x01 #x31) 2) (t 0))))
    (if (= n 1)
        (progn (p! :gp-bp1 (* 32 (gsf dispfb 0 9))) (p! :gp-bw1 (gsf dispfb 9 6))
               (p! :gp-kind1 kind) (p! :gp-z1 z) (p! :gp-s1 s) (p! :gp-shift1 shift)
               (p! :gp-mask1 mask) (p! :gp-c1 c)
               (p! :gp-x1 (gsf dispfb 32 11)) (p! :gp-y1 (gsf dispfb 43 11)))
        (progn (p! :gp-bp2 (* 32 (gsf dispfb 0 9))) (p! :gp-bw2 (gsf dispfb 9 6))
               (p! :gp-kind2 kind) (p! :gp-z2 z) (p! :gp-s2 s) (p! :gp-shift2 shift)
               (p! :gp-mask2 mask) (p! :gp-c2 c)
               (p! :gp-x2 (gsf dispfb 32 11)) (p! :gp-y2 (gsf dispfb 43 11)))))
  nil)

(defun test-picture ()
  (gsvk-picture-shader)
  ;; PMODE: EN1=1, EN2=1, MMOD=0 (circuit 1 alpha), ALP=#x60
  (let ((pmode (logior 1 2 (ash #x60 8)))
        (fb1 (logior 0 (ash 1 9) (ash #x00 15) (ash 2 32) (ash 1 43)))
        (fb2 (logior 2 (ash 1 9) (ash #x02 15) (ash 1 32) (ash 2 43)))
        (w 16) (h 8) (apart 0))
    (declare (type u64 pmode fb1 fb2) (type u32 w h apart))
    (setf (aref (gsm-priv *ref*) 0) pmode
          (aref (gsm-priv *ref*) 7) fb1
          (aref (gsm-priv *ref*) 9) fb2)
    (clear-params)
    (p! :gp-en1 1) (p! :gp-en2 1) (p! :gp-mmod 0) (p! :gp-alpha #x60)
    (set-circuit-params fb1 1)
    (set-circuit-params fb2 2)
    (let ((why (dispatch-grv w h)))
      (declare (type u32 why))
      (dotimes (y h)
        (dotimes (x w)
          (let ((refpx (logior (logand (gs-display-pixel *ref* x y) #xFFFFFF) #xFF000000))
                (devpx (aref *g-out* (+ (* y w) x))))
            (declare (type u32 refpx devpx))
            (unless (= refpx devpx) (setq apart (+ apart 1))))))
      (say-check "picture (merged C1+C2)" why apart)))
  nil)

;;; ---- 5. Copy shader -------------------------------------------------------------------------------------

(defun test-copy ()
  (gsvk-copy-shader)
  (clear-params)
  (p! :gk-row 0) (p! :gk-to +snap-row+)
  (let ((why (dispatch-grv 64 2)) (apart 0))
    (declare (type u32 why apart))
    (dotimes (r 2)
      (dotimes (x 64)
        (unless (= (aref *g-mem* (+ (* (+ r +snap-row+) 1024) x))
                   (aref *g-mem* (+ (* r 1024) x)))
          (setq apart (+ apart 1)))))
    (say-check "copy (snap rows)" why apart))
  nil)

(test-build-all)
(test-xfer)
(test-clut)
(test-picture)
(test-copy)
