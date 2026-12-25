;;;; mdec.lisp - the MDEC: the macroblock decoder at 1F801820h (run-length codes, IDCT, YUV to RGB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PSXSPX] "Macroblock Decoder (MDEC)": a command word and its parameters
;;;; at 1F801820h (or by DMA0), the decoded pixels read back there (or by
;;;; DMA1), status and control at 1F801824h. MDEC(1) decodes macroblocks:
;;;; colour ones (Cr, Cb, Y1-Y4, 16x16 pixels out at 24 or 15 bits) or
;;;; monochrome ones (one Y block, 8x8 at 8 or 4 bits); MDEC(2) sets the
;;;; quantisation tables, MDEC(3) the IDCT's scale table. "MDEC
;;;; Decompression": rl_decode_block (run lengths, zigzag order, the
;;;; quantiser, saturation to 11 bits), real_idct_core (the scale table's
;;;; products, "(sum+0fffh)/2000h"), yuv_to_rgb (the constants 1.402,
;;;; -0.3437, -0.7143, 1.772, here in 16.16 fixed point), y_to_mono.
;;;;
;;;; A command decodes once its last parameter word has arrived; its output
;;;; waits in the out FIFO, colour macroblocks already in the order DMA1
;;;; stores them (16 rows of 16 pixels). DMA1 started while the FIFO is
;;;; short of its transfer waits for it (dma.lisp: MDEC-DMA-READY, DMA-RETRY).
;;;; Every helper behind the DEFCOMMANDS instructions is DEFUN-IN-PLACE
;;;; (src/core/isa.lisp), so canon, symexec and the solver read the full body.

(in-package :sys.ps1)

(declaim (type (simple-array (unsigned-byte 32) (65536)) *mdec-in*)
         (type (simple-array (unsigned-byte 32) (131072)) *mdec-out*)
         (type (simple-array (unsigned-byte 8) (128)) *mdec-iq*)
         (type (simple-array (signed-byte 16) (64)) *mdec-scale* *mdec-scale8*)
         (type (simple-array (signed-byte 32) (64)) *mdec-blk* *mdec-tmp* *mdec-cr* *mdec-cb*)
         (type (simple-array (unsigned-byte 8) (64)) *zagzig*)
         (type (simple-array (unsigned-byte 8) (768)) *mdec-pix*)
         (type u32 *mdec-cmd* *mdec-need* *mdec-have* *mdec-out-n* *mdec-out-pos* *mdec-ctrl* *mdec-src*
               *mdec-dropped* *mdec-scale-sym* *mdec-scale-dc-uniform*))
(defparameter *mdec-in* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mdec-out* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mdec-iq* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mdec-scale* (make-array 64 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *mdec-scale8* (make-array 64 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *mdec-scale-sym* 1)        ; 1 when *mdec-scale8* rows are even/odd symmetric
(defparameter *mdec-scale-dc-uniform* 1) ; 1 when *mdec-scale8*[0..7] are all equal
(defparameter *mdec-blk* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *mdec-tmp* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *mdec-cr* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *mdec-cb* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *mdec-pix* (make-array 768 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mdec-cmd* 0)
(defparameter *mdec-need* 0)            ; parameter words the command takes
(defparameter *mdec-have* 0)            ; received
(defparameter *mdec-out-n* 0)           ; words in the out FIFO
(defparameter *mdec-out-pos* 0)         ; the next one read
(defparameter *mdec-ctrl* 0)            ; control bits 29-30 (the DMA requests)
(defparameter *mdec-src* 0)             ; the halfword being decoded
(defparameter *mdec-dropped* 0)         ; words of this decode past the out FIFO's end
;; The decoder takes about 512 cycles for 8 x 8 values, on the average of many blocks ([BEETLEPSX] mdec.c,
;; WriteImageData): 3072 for a colour macroblock's six. Here it decodes at once, and DMA1 takes the time for each word
(declaim (type u32 *mdec-word-cycles*))
(defparameter *mdec-word-cycles* 24)

;; "zagzig[0..63] (reversed zigzag table)" of [PSXSPX]'s zigzag table
(defparameter *zagzig*
  (let ((zz '(0 1 5 6 14 15 27 28 2 4 7 13 16 26 29 42 3 8 12 17 25 30 41 43 9 11 18 24 31 40 44 53
              10 19 23 32 39 45 52 54 20 22 33 38 46 51 55 60 21 34 37 47 50 56 59 61 35 36 48 49 57 58 62 63))
        (a (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for z in zz for i from 0 do (setf (aref a z) i))
    a))

(defun mdec-reset ()
  (setq *mdec-cmd* 0 *mdec-need* 0 *mdec-have* 0 *mdec-out-n* 0 *mdec-out-pos* 0 *mdec-ctrl* 0)
  nil)

(defun-in-place mdec-half (i)
  "parameter halfword I"
  (declare (type u32 i))
  (let ((w (aref *mdec-in* (ash i -1))))
    (if (logbitp 0 i) (ash w -16) (logand w #xFFFF))))

(defun-in-place mdec-idct-pass-sym (src dst y-mask z-mask)
  "One 1D IDCT pass exploiting even/odd row symmetry of *MDEC-SCALE8* and column/row sparsity masks."
  (declare (type (simple-array (signed-byte 32) (64)) src dst) (type u32 y-mask z-mask))
  (dotimes (y 8)
    (when (logbitp y y-mask)
      (let ((e0 0) (e1 0) (e2 0) (e3 0) (o0 0) (o1 0) (o2 0) (o3 0))
        (declare (type s32 e0 e1 e2 e3 o0 o1 o2 o3))
        (dotimes (zi 4)
          (let ((z (ash zi 1)))
            (declare (type u32 z))
            (when (logbitp z z-mask)
              (let ((v (aref src (+ y (ash z 3)))))
                (declare (type s32 v))
                (when (/= v 0)
                  (let ((sb (ash z 3)))
                    (declare (type u32 sb))
                    (setq e0 (+ e0 (* v (aref *mdec-scale8* sb)))
                          e1 (+ e1 (* v (aref *mdec-scale8* (+ sb 1))))
                          e2 (+ e2 (* v (aref *mdec-scale8* (+ sb 2))))
                          e3 (+ e3 (* v (aref *mdec-scale8* (+ sb 3)))))))))))
        (dotimes (zi 4)
          (let ((z (logior (ash zi 1) 1)))
            (declare (type u32 z))
            (when (logbitp z z-mask)
              (let ((v (aref src (+ y (ash z 3)))))
                (declare (type s32 v))
                (when (/= v 0)
                  (let ((sb (ash z 3)))
                    (declare (type u32 sb))
                    (setq o0 (+ o0 (* v (aref *mdec-scale8* sb)))
                          o1 (+ o1 (* v (aref *mdec-scale8* (+ sb 1))))
                          o2 (+ o2 (* v (aref *mdec-scale8* (+ sb 2))))
                          o3 (+ o3 (* v (aref *mdec-scale8* (+ sb 3)))))))))))
        (let ((base (ash y 3)))
          (declare (type u32 base))
          (setf (aref dst base)       (truncate (+ (+ e0 o0) #xFFF) #x2000)
                (aref dst (+ base 1)) (truncate (+ (+ e1 o1) #xFFF) #x2000)
                (aref dst (+ base 2)) (truncate (+ (+ e2 o2) #xFFF) #x2000)
                (aref dst (+ base 3)) (truncate (+ (+ e3 o3) #xFFF) #x2000)
                (aref dst (+ base 4)) (truncate (+ (- e3 o3) #xFFF) #x2000)
                (aref dst (+ base 5)) (truncate (+ (- e2 o2) #xFFF) #x2000)
                (aref dst (+ base 6)) (truncate (+ (- e1 o1) #xFFF) #x2000)
                (aref dst (+ base 7)) (truncate (+ (- e0 o0) #xFFF) #x2000))))))
  nil)

(defun-in-place mdec-idct-pass-gen (src dst y-mask z-mask)
  "General 1D IDCT pass for arbitrary custom scale tables, with sparsity masks and s32 accumulators."
  (declare (type (simple-array (signed-byte 32) (64)) src dst) (type u32 y-mask z-mask))
  (dotimes (y 8)
    (when (logbitp y y-mask)
      (let ((s0 0) (s1 0) (s2 0) (s3 0) (s4 0) (s5 0) (s6 0) (s7 0))
        (declare (type s32 s0 s1 s2 s3 s4 s5 s6 s7))
        (dotimes (z 8)
          (when (logbitp z z-mask)
            (let ((v (aref src (+ y (ash z 3)))))
              (declare (type s32 v))
              (when (/= v 0)
                (let ((sb (ash z 3)))
                  (declare (type u32 sb))
                  (setq s0 (+ s0 (* v (aref *mdec-scale8* sb)))
                        s1 (+ s1 (* v (aref *mdec-scale8* (+ sb 1))))
                        s2 (+ s2 (* v (aref *mdec-scale8* (+ sb 2))))
                        s3 (+ s3 (* v (aref *mdec-scale8* (+ sb 3))))
                        s4 (+ s4 (* v (aref *mdec-scale8* (+ sb 4))))
                        s5 (+ s5 (* v (aref *mdec-scale8* (+ sb 5))))
                        s6 (+ s6 (* v (aref *mdec-scale8* (+ sb 6))))
                        s7 (+ s7 (* v (aref *mdec-scale8* (+ sb 7))))))))))
        (let ((base (ash y 3)))
          (declare (type u32 base))
          (setf (aref dst base)       (truncate (+ s0 #xFFF) #x2000)
                (aref dst (+ base 1)) (truncate (+ s1 #xFFF) #x2000)
                (aref dst (+ base 2)) (truncate (+ s2 #xFFF) #x2000)
                (aref dst (+ base 3)) (truncate (+ s3 #xFFF) #x2000)
                (aref dst (+ base 4)) (truncate (+ s4 #xFFF) #x2000)
                (aref dst (+ base 5)) (truncate (+ s5 #xFFF) #x2000)
                (aref dst (+ base 6)) (truncate (+ s6 #xFFF) #x2000)
                (aref dst (+ base 7)) (truncate (+ s7 #xFFF) #x2000))))))
  nil)

(defun-in-place mdec-idct (blk col-mask row-mask has-ac)
  "real_idct_core: BLK times *MDEC-SCALE8*, twice (bit-exact s32, DC-only & sparse symmetric fast paths)."
  (declare (type (simple-array (signed-byte 32) (64)) blk) (type u32 col-mask row-mask has-ac))
  (cond
    ((= col-mask 0) nil)
    ((= has-ac 0)
     (if (= *mdec-scale-dc-uniform* 1)
         (let* ((s0 (aref *mdec-scale8* 0))
                (t0 (truncate (+ (* (aref blk 0) s0) #xFFF) #x2000))
                (v (truncate (+ (* t0 s0) #xFFF) #x2000)))
           (declare (type s32 s0 t0 v))
           (dotimes (i 64) (setf (aref blk i) v)))
         (let ((dc (aref blk 0)))
           (declare (type s32 dc))
           (dotimes (x 8)
             (setf (aref *mdec-tmp* x) (truncate (+ (* dc (aref *mdec-scale8* x)) #xFFF) #x2000)))
           (dotimes (y 8)
             (let ((ty (aref *mdec-tmp* y)) (base (ash y 3)))
               (declare (type s32 ty) (type u32 base))
               (dotimes (x 8)
                 (setf (aref blk (+ base x)) (truncate (+ (* ty (aref *mdec-scale8* x)) #xFFF) #x2000))))))))
    ((= *mdec-scale-sym* 1)
     (mdec-idct-pass-sym blk *mdec-tmp* col-mask row-mask)
     (mdec-idct-pass-sym *mdec-tmp* blk #xFF col-mask))
    (t
     (mdec-idct-pass-gen blk *mdec-tmp* col-mask row-mask)
     (mdec-idct-pass-gen *mdec-tmp* blk #xFF col-mask)))
  nil)

(defun-in-place mdec-rl-block (blk qt)
  "rl_decode_block from *MDEC-SRC* into BLK with quant table QT (0 Y, 64 colour) -> 0, or 1 when the data ran out"
  (declare (type (simple-array (signed-byte 32) (64)) blk) (type u32 qt))
  (let ((end (ash *mdec-need* 1)) (src *mdec-src*) (k 0) (n 0) (eof 0)
        (col-mask 0) (row-mask 0) (has-ac 0))
    (declare (type u32 end src k n eof col-mask row-mask has-ac))
    (dotimes (i 64) (setf (aref blk i) 0))
    (loop
      (when (>= src end) (setq eof 1) (return))
      (setq n (mdec-half src) src (+ src 1))
      (unless (= n #xFE00) (return)))
    (when (= eof 0)
      (let* ((q (logand (ash n -10) #x3F))
             (dc-raw (sext 10 (logand n #x3FF)))
             (dc (saturate -1024 1023 (if (= q 0) (ash dc-raw 1) (* dc-raw (aref *mdec-iq* qt))))))
        (declare (type u32 q) (type s32 dc-raw dc))
        (when (/= dc 0)
          (setf (aref blk 0) dc)
          (setq col-mask 1 row-mask 1))
        (if (> q 0)
            (loop
              (when (>= src end) (return))
              (setq n (mdec-half src) src (+ src 1))
              (setq k (+ k (logand (ash n -10) #x3F) 1))
              (when (> k 63) (return))
              (let ((raw (sext 10 (logand n #x3FF))))
                (declare (type s32 raw))
                (when (/= raw 0)
                  (let ((val (saturate -1024 1023 (truncate (+ (* raw (aref *mdec-iq* (+ qt k)) q) 4) 8))))
                    (declare (type s32 val))
                    (when (/= val 0)
                      (let ((idx (aref *zagzig* k)))
                        (declare (type u32 idx))
                        (setf (aref blk idx) val)
                        (setq col-mask (logior col-mask (ash 1 (logand idx 7)))
                              row-mask (logior row-mask (ash 1 (ash idx -3)))
                              has-ac 1)))))))
            (loop
              (when (>= src end) (return))
              (setq n (mdec-half src) src (+ src 1))
              (setq k (+ k (logand (ash n -10) #x3F) 1))
              (when (> k 63) (return))
              (let ((val (saturate -1024 1023 (ash (sext 10 (logand n #x3FF)) 1))))
                (declare (type s32 val))
                (when (/= val 0)
                  (setf (aref blk k) val)
                  (setq col-mask (logior col-mask (ash 1 (logand k 7)))
                        row-mask (logior row-mask (ash 1 (ash k -3)))
                        has-ac 1))))))
      (mdec-idct blk col-mask row-mask has-ac))
    (setq *mdec-src* src)
    eof))

(defun-in-place mdec-flush-pixels (bytes)
  "BYTES of *MDEC-PIX* to the out FIFO as words"
  (declare (type u32 bytes))
  (let* ((words (ash bytes -2))
         (out-n *mdec-out-n*)
         (avail (- 131072 out-n))
         (take (if (< words avail) words avail)))
    (declare (type u32 words out-n avail take))
    (dotimes (w take)
      (let ((p (ash w 2)))
        (declare (type u32 p))
        (setf (aref *mdec-out* (+ out-n w))
              (logior (aref *mdec-pix* p)
                      (ash (aref *mdec-pix* (+ p 1)) 8)
                      (ash (aref *mdec-pix* (+ p 2)) 16)
                      (ash (aref *mdec-pix* (+ p 3)) 24)))))
    (setq *mdec-out-n* (+ out-n take))
    (when (< take words)
      (setq *mdec-dropped* (+ *mdec-dropped* (- words take)))))
  nil)

(defun-in-place mdec-yuv (xx yy depth signed bit15)
  "yuv_to_rgb of the Y block in *MDEC-BLK* at (XX, YY) of the macroblock, into *MDEC-PIX* (2x2 chroma tiled)."
  (declare (type u32 xx yy depth signed bit15))
  (let ((cx0 (ash xx -1)) (cy0 (ash yy -1))
        (bias (if (= signed 0) 128 0))
        (lo (if (= signed 0) 0 -128))
        (hi (if (= signed 0) 255 127))
        (b15 (ash bit15 15)))
    (declare (type u32 cx0 cy0 b15) (type s32 bias lo hi))
    (if (= depth 3)
        (dotimes (cy 4)
          (let ((crow (ash (+ cy0 cy) 3)) (y0 (ash cy 1)))
            (declare (type u32 crow y0))
            (dotimes (cx 4)
              (let* ((ci (+ crow cx0 cx))
                     (cr (aref *mdec-cr* ci)) (cb (aref *mdec-cb* ci))
                     (r (+ (ash (* 91881 cr) -16) bias))
                     (g (+ (ash (- (* -22525 cb) (* 46812 cr)) -16) bias))
                     (b (+ (ash (* 116130 cb) -16) bias))
                     (x0 (ash cx 1)))
                (declare (type u32 ci x0) (type s32 cr cb r g b))
                (dotimes (dy 2)
                  (let ((yb (+ x0 (ash (+ y0 dy) 3)))
                        (pb (ash (+ x0 xx (ash (+ y0 dy yy) 4)) 1)))
                    (declare (type u32 yb pb))
                    (dotimes (dx 2)
                      (let* ((l (aref *mdec-blk* (+ yb dx)))
                             (rr (logand (saturate lo hi (+ l r)) #xFF))
                             (gg (logand (saturate lo hi (+ l g)) #xFF))
                             (bb (logand (saturate lo hi (+ l b)) #xFF))
                             (v (logior (ash rr -3) (ash (logand gg #xF8) 2) (ash (logand bb #xF8) 7) b15))
                             (o (+ pb (ash dx 1))))
                        (declare (type s32 l) (type u32 rr gg bb v o))
                        (setf (aref *mdec-pix* o) (logand v #xFF)
                              (aref *mdec-pix* (+ o 1)) (ash v -8))))))))))
        (dotimes (cy 4)
          (let ((crow (ash (+ cy0 cy) 3)) (y0 (ash cy 1)))
            (declare (type u32 crow y0))
            (dotimes (cx 4)
              (let* ((ci (+ crow cx0 cx))
                     (cr (aref *mdec-cr* ci)) (cb (aref *mdec-cb* ci))
                     (r (+ (ash (* 91881 cr) -16) bias))
                     (g (+ (ash (- (* -22525 cb) (* 46812 cr)) -16) bias))
                     (b (+ (ash (* 116130 cb) -16) bias))
                     (x0 (ash cx 1)))
                (declare (type u32 ci x0) (type s32 cr cb r g b))
                (dotimes (dy 2)
                  (let ((yb (+ x0 (ash (+ y0 dy) 3)))
                        (pb (* 3 (+ x0 xx (ash (+ y0 dy yy) 4)))))
                    (declare (type u32 yb pb))
                    (dotimes (dx 2)
                      (let ((l (aref *mdec-blk* (+ yb dx)))
                            (o (+ pb (* 3 dx))))
                        (declare (type s32 l) (type u32 o))
                        (setf (aref *mdec-pix* o) (logand (saturate lo hi (+ l r)) #xFF)
                              (aref *mdec-pix* (+ o 1)) (logand (saturate lo hi (+ l g)) #xFF)
                              (aref *mdec-pix* (+ o 2)) (logand (saturate lo hi (+ l b)) #xFF))))))))))))
  nil)

(defun-in-place mdec-decode (depth signed bit15)
  "every macroblock of the parameters to the out FIFO"
  (declare (type u32 depth signed bit15))
  (setq *mdec-src* 0
        *mdec-word-cycles* (case depth (0 (floor 512 8)) (1 (floor 512 16)) (2 (floor 3072 192)) (t (floor 3072 128))))
  (let ((eof 0) (xmask (if (= signed 0) #x80 0)))
    (declare (type u32 eof xmask))
    (loop
      (if (>= depth 2)
          (progn
            (when (= (mdec-rl-block *mdec-cr* 64) 1) (return))
            (when (= (mdec-rl-block *mdec-cb* 64) 1) (return))
            (dotimes (b 4)
              (when (= eof 0)
                (if (= (mdec-rl-block *mdec-blk* 0) 1)
                    (setq eof 1)
                    (mdec-yuv (ash (logand b 1) 3) (ash (ash b -1) 3) depth signed bit15))))
            (when (= eof 1) (return))
            (mdec-flush-pixels (if (= depth 3) 512 768)))
          (progn
            (when (= (mdec-rl-block *mdec-blk* 0) 1) (return))
            ;; y_to_mono: 9 bits, saturated to 8, unsigned by 80h; at 4 bits
            ;; the upper halves, the first pixel in the low nibble
            (if (= depth 1)
                (progn
                  (dotimes (i 64)
                    (let ((v (logand (saturate -128 127 (sext 9 (logand (aref *mdec-blk* i) #x1FF))) #xFF)))
                      (declare (type u32 v))
                      (setf (aref *mdec-pix* i) (logxor v xmask))))
                  (mdec-flush-pixels 64))
                (progn
                  (dotimes (i 32)
                    (let* ((j (ash i 1))
                           (v0 (logxor (logand (saturate -128 127 (sext 9 (logand (aref *mdec-blk* j) #x1FF))) #xFF) xmask))
                           (v1 (logxor (logand (saturate -128 127 (sext 9 (logand (aref *mdec-blk* (+ j 1)) #x1FF))) #xFF) xmask)))
                      (declare (type u32 j v0 v1))
                      (setf (aref *mdec-pix* i) (logior (ash v0 -4) (logand v1 #xF0)))))
                  (mdec-flush-pixels 32)))))))
  nil)

(defcommands mdec :width 32 :doc "[PSXSPX] \"MDEC Commands\": a word, and its parameters, that are kept in *MDEC-IN*")
(definsn mdec decode "001 depth:2 signed:1 bit15:1 --------- words:16" (:doc "macroblocks") (:takes words)
  (let ((before *mdec-out-n*))
    (setq *mdec-dropped* 0)
    (mdec-decode depth signed bit15)
    (when (> *mdec-dropped* 0)
      (say 0 "mdec: the out FIFO is full (131072 words): decode " (hex *mdec-cmd* 8) " made "
           (udec (+ (- *mdec-out-n* before) *mdec-dropped*)) " words, " (udec (- *mdec-out-n* before))
           " taken, " (udec *mdec-dropped*) " dropped")))
  (dma-retry 1))
(definsn mdec quant "010 ---------------------------- colour:1" (:doc "the quantisation tables, the second one if COLOUR")
  (:takes (if (= colour 1) 32 16))
  (dotimes (i (if (= colour 1) 128 64))
    (setf (aref *mdec-iq* i) (logand (ash (aref *mdec-in* (ash i -2)) (* -8 (logand i 3))) #xFF))))
(definsn mdec scale "011 -----------------------------" (:doc "the IDCT's table") (:takes 32)
  (let ((sym 1) (dc-uni 1))
    (declare (type u32 sym dc-uni))
    (dotimes (i 64)
      (let ((s (sext 16 (mdec-half i))))
        (declare (type s32 s))
        (setf (aref *mdec-scale* i) s
              (aref *mdec-scale8* i) (truncate s 8))))
    (let ((s0 (aref *mdec-scale8* 0)))
      (declare (type s32 s0))
      (dotimes (x 8)
        (when (/= (aref *mdec-scale8* x) s0) (setq dc-uni 0))))
    (dotimes (z 8)
      (let ((sb (ash z 3)))
        (declare (type u32 sb))
        (if (logbitp 0 z)
            (dotimes (x 4)
              (when (/= (aref *mdec-scale8* (+ sb (- 7 x))) (- (aref *mdec-scale8* (+ sb x))))
                (setq sym 0)))
            (dotimes (x 4)
              (when (/= (aref *mdec-scale8* (+ sb (- 7 x))) (aref *mdec-scale8* (+ sb x)))
                (setq sym 0))))))
    (setq *mdec-scale-sym* sym *mdec-scale-dc-uniform* dc-uni)))
(define-commands mdec :takes mdec-takes :run mdec-run)

(defun mdec-command-done ()
  (with-time-bucket-void (:media)
    (mdec-run *mdec-cmd*))
  (setq *mdec-need* 0 *mdec-have* 0)
  nil)

(defun mdec-dma-write (w)
  "a parameter (or command) word"
  (declare (type u32 w))
  (mdec-write #x820 w))

(defun mdec-dreq0 ()
  "DREQ0 ([PSXSPX] status bit 28, enabled by control bit 30): a command takes parameters. With none under way
   DMA0 waits for the CPU to write one"
  (and (< *mdec-have* *mdec-need*) (logbitp 30 *mdec-ctrl*)))

(defun mdec-dma-ready (words)
  "the out FIFO holds WORDS words: DMA1 may run"
  (declare (type u32 words))
  (>= (- *mdec-out-n* *mdec-out-pos*) words))

(defun mdec-dma-read ()
  (if (< *mdec-out-pos* *mdec-out-n*)
      (let ((v (aref *mdec-out* *mdec-out-pos*)))
        (setq *mdec-out-pos* (+ *mdec-out-pos* 1))
        (when (= *mdec-out-pos* *mdec-out-n*) (setq *mdec-out-pos* 0 *mdec-out-n* 0))
        v)
      0))

;;; The two ports ([PSXSPX] "MDEC I/O Ports"): command, parameters and data at 0; status and control at 4
(defun mdec-param-write (v)
  "a word at the command port: the next parameter, or a command"
  (declare (type u32 v))
  (if (< *mdec-have* *mdec-need*)
      (progn
        (setf (aref *mdec-in* (logand *mdec-have* #xFFFF)) v)
        (setq *mdec-have* (+ *mdec-have* 1))
        (when (= *mdec-have* *mdec-need*) (mdec-command-done)))
      ;; a command word: a transfer into the MDEC that stopped for want of one goes on
      (progn
        (setq *mdec-cmd* v *mdec-have* 0
              *mdec-need* (mdec-takes v))
        (when (= *mdec-need* 0) (mdec-command-done))
        (when (and (logbitp 24 (aref *dma-chcr* 0)) (= (aref *dma-done-at* 0) ev-never)) (dma-retry 0))))
  nil)

(defun mdec-busy-p () (< *mdec-have* *mdec-need*))

(defdevice mdec :size #x8 :width 32)
(defdevreg mdec data #x0 :access :ro :read-acts t :read (mdec-dma-read) :write ((mdec-param-write v)))
;; bit 29, "Busy receiving or processing parameters" ([PSXSPX] "MDEC Status Register"): the console's MDEC
;; processes a decode until its last macroblock leaves the small out FIFO, so it stays busy while the output
;; decoded here at once is not read out (a movie player ends its frame when it drops)
(defdevreg mdec status #x4 :access :ro
  :fields ((words-left 0 16 :is (- (if (mdec-busy-p) (- *mdec-need* *mdec-have*) 0) 1))
           (command-bits 23 4 :is (bit-field *mdec-cmd* 25 4))     ; bit 15, signed, depth, as the command has them
           (data-out-request 27 1 :is (if (and (/= *mdec-out-n* 0) (logbitp 29 *mdec-ctrl*)) 1 0))
           (data-in-request 28 1 :is (if (mdec-dreq0) 1 0))
           (busy 29 1 :is (if (or (mdec-busy-p) (/= *mdec-out-n* 0)) 1 0))
           (data-out-empty 31 1 :is (if (= *mdec-out-n* 0) 1 0))))
(defdevreg mdec control #x4 :access :wo :place *mdec-ctrl* :keep #x60000000
  :write ((when (logbitp 31 v)
            (mdec-reset)
            (setq *mdec-ctrl* (logand v #x60000000)))))  ; the reset cleared what was just stored
(define-device-access mdec :read mdec-reg-read :write mdec-reg-write)

(defun mdec-read (o)
  (declare (type u32 o))
  (mdec-reg-read (if (= o #x820) 0 4)))

(defun mdec-write (o v)
  (declare (type u32 o v))
  (mdec-reg-write (if (= o #x820) 0 4) v)
  nil)
