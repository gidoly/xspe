;;;; zstd.lisp - Zstandard (RFC 8878) decompression, guest to guest: a frame's blocks, Huffman literals, FSE sequences.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (zstd-frame src n dst max), (zbic-frame src n dst max), and their
;;;; -wide counterparts: the frame at guest SRC (N bytes at most) unpacked
;;;; into at most MAX bytes at guest DST (flat or wide) -> the bytes
;;;; written, or a negative ZSTD-E- code; *ZSTD-USED* is how many bytes of
;;;; SRC the frame took. A skippable frame (Zstandard only) writes nothing
;;;; and is passed by. The frame's content checksum, when it has one, is
;;;; held to the XXH64 of what it wrote (its low 32 bits, [XXHASH]). A
;;;; dictionary is refused by name. The output is its own window: a match
;;;; reads the bytes already written to DST, so DST holds the whole frame.
;;;;
;;;; The format is RFC 8878's [RFC8878]:
;;;;   * a frame: the magic FD2FB528h, its header (a descriptor byte, the
;;;;     window descriptor, the dictionary ID, the content size), its blocks
;;;;     (3 bytes of header each: last, type, size), the checksum;
;;;;   * a block raw, RLE (one byte, size times) or compressed: its literals
;;;;     (raw, RLE, or Huffman-coded in one or four streams, the tree's
;;;;     weights given directly or FSE-coded) then its sequences (literals
;;;;     length, offset, match length, each coded with a predefined, an RLE,
;;;;     an FSE-described or the last block's table), whose bit stream is read
;;;;     backward from its end, above a marker bit;
;;;;   * FSE tables built from their normalized counts (3.1.1.3.2.1 and
;;;;     4.1.1); Huffman tables from their weights (4.2.1); the codes'
;;;;     baselines and extra bits and the predefined distributions of
;;;;     3.1.1.3.2.1.1 to 3.1.1.3.2.2.3; the repeated offsets of 3.1.1.5;
;;;;   * ZBIC (a Switch 2 NSO segment): the same framing and blocks with the
;;;;     magic "ZBIC" and FSE headers coded by binary interpolative coding.

(in-package :lib)

(defconstant zstd-e-format -2)          ; not a frame, or one whose bytes break the format (fmt-e-format)
(defconstant zstd-e-space -6)           ; the output is past MAX (fmt-e-space)
(defconstant zstd-e-dict -7)            ; a frame that needs a dictionary (fmt-e-unsupported)
(defconstant zstd-e-check -4)           ; the content checksum is not the content's (fmt-e-decrypt's place: bad data)
(defconstant zstd-block-max #x20000)

(declaim (type u32 *zs-in* *zs-end* *zs-lit* *zs-nlit* *zs-error* *zstd-used* *zs-rep1* *zs-rep2* *zs-rep3*)
         (type u64 *zs-out* *zs-out-start* *zs-out-end*)
         (type u8 *zs-wide* *zs-zbic*))
(defparameter *zs-in* 0)                ; the next byte of the frame
(defparameter *zs-end* 0)
(defparameter *zs-out* 0)               ; the next output byte
(defparameter *zs-out-start* 0)
(defparameter *zs-out-end* 0)
(defparameter *zs-lit* 0)               ; the block's literals (staged, zstd-block-max bytes), their count
(defparameter *zs-nlit* 0)
(defparameter *zs-error* 0)             ; 1 once the bytes broke the format
(defparameter *zstd-used* 0)            ; the bytes the last frame took
(defparameter *zs-rep1* 1)              ; the repeated offsets
(defparameter *zs-rep2* 4)
(defparameter *zs-rep3* 8)
(defparameter *zs-wide* 0)              ; 1 when DST is in the wide space (wmem-read / wmem-write)
(defparameter *zs-zbic* 0)              ; 1 when reading a ZBIC frame

(defmacro zs-out-r8 (a)
  `(if (= *zs-wide* 1) (wmem-read 8 (ldb (byte 64 0) ,a)) (mem-read 8 (wrap 32 ,a))))

(defmacro zs-out-w8 (a v)
  `(if (= *zs-wide* 1) (wmem-write 8 (ldb (byte 64 0) ,a) ,v) (mem-write 8 (wrap 32 ,a) ,v)))

(defun zs-out-copy (src n)
  "copy N flat bytes at SRC to *ZS-OUT* (flat or wide)"
  (declare (type u32 src n))
  (if (= *zs-wide* 1)
      (dotimes (i n) (wmem-write 8 (ldb (byte 64 0) (+ *zs-out* i)) (mem-read 8 (+ src i))))
      (guest-move (wrap 32 *zs-out*) src n))
  nil)

;;; ---- the backward bit stream ----------------------------------------------------------------

(declaim (type u32 *zb-start*) (type (signed-byte 64) *zb-pos*))
(defparameter *zb-start* 0)             ; the stream's first byte
(defparameter *zb-pos* 0)               ; the bits not read yet are [0, *ZB-POS*) of the stream

(defun zb-init (start n)
  "the backward stream of N bytes at START, read from its last byte's highest 1 down -> 1, else 0 (no marker)"
  (declare (type u32 start n))
  (let ((top (if (= n 0) 0 (mem-read 8 (+ start n -1)))))
    (declare (type u32 top))
    (setq *zb-start* start *zb-pos* (+ (* 8 (- n 1)) (- (integer-length top) 1)))
    (if (= top 0) 0 1)))

(defun zb-read (n)
  "the next N bits (N <= 32), read toward the stream's start; past it, zeros (the stream overread: *ZB-POS* < 0)"
  (declare (type (unsigned-byte 6) n))
  (if (= n 0)
      0
      (progn
        (setq *zb-pos* (- *zb-pos* n))
        (let ((v 0) (p *zb-pos*))
          (declare (type u64 v) (type (signed-byte 64) p))
          ;; the 5 bytes from P's byte hold bits P to P + N - 1, low first
          (dotimes (k 5)
            (let ((at (+ (floor p 8) k)))
              (declare (type (signed-byte 64) at))
              (when (>= at 0)
                (setq v (logior v (ash (mem-read 8 (+ *zb-start* (wrap 32 at))) (* 8 k)))))))
          (wrap 32 (ldb (byte n 0) (ash v (- (mod p 8)))))))))

;;; ---- FSE tables ----------------------------------------------------------------------------------

;; the four tables (literals lengths, offsets, match lengths, Huffman weights): per state, the symbol, its bits and
;; its next state's base; the accuracy log
(declaim (type (simple-array u8 (512)) *ll-sym* *ll-nb* *of-sym* *of-nb* *ml-sym* *ml-nb*)
         (type (simple-array u16 (512)) *ll-base* *of-base* *ml-base*)
         (type (simple-array u8 (64)) *hw-sym* *hw-nb*)
         (type (simple-array u16 (64)) *hw-base*)
         (type u32 *ll-al* *of-al* *ml-al* *hw-al*)
         (type (simple-array (signed-byte 16) (64)) *zs-norm*)
         (type (simple-array u16 (64)) *zs-next*))
(defparameter *ll-sym* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ll-nb* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ll-base* (make-array 512 :element-type 'u16 :initial-element 0))
(defparameter *of-sym* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *of-nb* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *of-base* (make-array 512 :element-type 'u16 :initial-element 0))
(defparameter *ml-sym* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ml-nb* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *ml-base* (make-array 512 :element-type 'u16 :initial-element 0))
(defparameter *hw-sym* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *hw-nb* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *hw-base* (make-array 64 :element-type 'u16 :initial-element 0))
(defparameter *ll-al* 0)
(defparameter *of-al* 0)
(defparameter *ml-al* 0)
(defparameter *hw-al* 0)
(defparameter *zs-norm* (make-array 64 :element-type '(signed-byte 16) :initial-element 0)) ; a table's counts
(defparameter *zs-next* (make-array 64 :element-type 'u16 :initial-element 0))              ; each symbol's next

;; the predefined distributions, accuracy 6, 5 and 6 [RFC8878] 3.1.1.3.2.2
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *zs-ll-default* '(4 3 2 2 2 2 2 2 2 2 2 2 2 1 1 1 2 2 2 2 2 2 2 2 2 3 2 1 1 1 1 1 -1 -1 -1 -1))
  (defparameter *zs-of-default* '(1 1 1 1 1 1 2 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 -1 -1 -1 -1 -1))
  (defparameter *zs-ml-default* '(1 4 3 2 2 2 2 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
                                  1 1 1 1 1 -1 -1 -1 -1 -1 -1 -1)))

(defmacro fse-build (sym nb base count al)
  "the decoding table SYM, NB, BASE from *ZS-NORM*'s COUNT symbols at accuracy AL ([RFC8878] 4.1.1): the 'less than
   1' symbols one cell each from the table's end, the others spread by the step (size/2 + size/8 + 3), each cell's
   bits and next state's base from its symbol's next state -> 1, else 0 (the counts do not fill the table)"
  `(let* ((size (ash 1 ,al)) (high size) (step (+ (ash size -1) (ash size -3) 3)) (mask (- size 1)) (pos 0) (ok 1))
     (declare (type u32 size high step mask pos ok))
     (dotimes (s ,count)
       (when (= (aref *zs-norm* s) -1)
         (setq high (- high 1))
         (setf (aref ,sym high) s (aref *zs-next* s) 1)))
     (dotimes (s ,count)
       (let ((c (aref *zs-norm* s)))
         (declare (type (signed-byte 16) c))
         (when (> c 0)
           (setf (aref *zs-next* s) c)
           (dotimes (i c)
             (setf (aref ,sym pos) s)
             (setq pos (logand (+ pos step) mask))
             (loop while (>= pos high) do (setq pos (logand (+ pos step) mask)))))))
     (when (/= pos 0) (setq ok 0))
     (dotimes (i size)
       (let* ((s (aref ,sym i)) (next (aref *zs-next* s)) (bits (- ,al (- (integer-length next) 1))))
         (declare (type u32 s next bits))
         (setf (aref *zs-next* s) (+ next 1)
               (aref ,nb i) bits
               (aref ,base i) (wrap 16 (- (ash next bits) size)))))
     ok))

;; the forward bit reader of a table's description: bits not taken yet, the next one lowest
(declaim (type u64 *zf-bits*) (type u32 *zf-nbits*))
(defparameter *zf-bits* 0)
(defparameter *zf-nbits* 0)

(defun zf-need (n)
  "at least N bits loaded from *ZS-IN*; past the end, zeros and the error set"
  (declare (type u32 n))
  (loop while (< *zf-nbits* n) do
    (if (< *zs-in* *zs-end*)
        (setq *zf-bits* (logior *zf-bits* (ash (mem-read 8 *zs-in*) *zf-nbits*)) *zs-in* (+ *zs-in* 1))
        (setq *zs-error* 1))
    (setq *zf-nbits* (+ *zf-nbits* 8)))
  nil)

(defun zf-take (n)
  (declare (type u32 n))
  (setq *zf-bits* (ash *zf-bits* (- n)) *zf-nbits* (- *zf-nbits* n))
  nil)

(defun zs-counts (max-al max-sym)
  "a table's description at *ZS-IN* ([RFC8878] 4.1.1): its accuracy log (at most MAX-AL) and its symbols' counts in
   *ZS-NORM* (at most MAX-SYM + 1 of them), its bytes taken -> the accuracy log, the count of symbols at bit 8; 0
   when the description breaks the format"
  (declare (type u32 max-al max-sym))
  (let ((al 0) (remaining 0) (s 0))
    (declare (type u32 al s) (type (signed-byte 32) remaining))
    (setq *zf-bits* 0 *zf-nbits* 0)
    (zf-need 4)
    (setq al (+ 5 (wrap 32 (logand *zf-bits* 15))))
    (zf-take 4)
    (setq remaining (ash 1 al))
    (loop while (and (> remaining 0) (<= s max-sym) (= *zs-error* 0)) do
      (let* ((n (integer-length (+ remaining 1))) (lower (- (ash 1 (- n 1)) 1))
             (threshold (- (ash 1 n) 1 (+ remaining 1))) (v 0))
        (declare (type u32 n lower v) (type (signed-byte 32) threshold))
        (zf-need n)
        (setq v (wrap 32 (ldb (byte n 0) *zf-bits*)))
        (if (< (logand v lower) threshold)
            (progn (setq v (logand v lower)) (zf-take (- n 1)))
            (progn (when (> v lower) (setq v (wrap 32 (- v threshold)))) (zf-take n)))
        (let ((p (- v 1)))
          (declare (type (signed-byte 32) p))
          (setq remaining (- remaining (if (< p 0) (- p) p)))
          (setf (aref *zs-norm* s) p)
          (setq s (+ s 1))
          (when (= p 0)
            (let ((repeat 3))
              (declare (type u32 repeat))
              (loop while (and (= repeat 3) (= *zs-error* 0)) do
                (zf-need 2)
                (setq repeat (wrap 32 (logand *zf-bits* 3)))
                (zf-take 2)
                (dotimes (k repeat)
                  (when (<= s max-sym) (setf (aref *zs-norm* s) 0) (setq s (+ s 1))))))))))
    ;; the description ends on a byte: the bytes loaded and not reached go back
    (setq *zs-in* (- *zs-in* (floor *zf-nbits* 8)))
    (if (or (= *zs-error* 1) (/= remaining 0) (> al max-al) (> s (+ max-sym 1))) 0 (logior al (ash s 8)))))

;; ZBIC's FSE header reader: binary interpolative coding over intervals of [0, power] (power <= 128)
(defconstant zbic-max-power 128)
(declaim (type (simple-array u32 (129)) *zbic-cum*)
         (type (simple-array u8 (128)) *zbic-mid* *zbic-a* *zbic-b*)
         (type (simple-array u8 (16)) *zbic-stk-a* *zbic-stk-b*)
         (type u64 *zb-num-val*)
         (type u32 *zb-num-left* *zb-num-src*))
(defparameter *zbic-cum* (make-array 129 :element-type 'u32 :initial-element 0))
(defparameter *zbic-mid* (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *zbic-a* (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *zbic-b* (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *zbic-stk-a* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *zbic-stk-b* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *zb-num-val* 0)
(defparameter *zb-num-left* 0)
(defparameter *zb-num-src* 0)

(defun zbic-fill ()
  (loop while (and (> *zb-num-left* 0) (< *zb-num-val* #x10000000000)) do
    (setq *zb-num-val* (logior (wrap 64 (ash *zb-num-val* 8)) (mem-read 8 (+ *zb-num-src* *zb-num-left*)))
          *zb-num-left* (- *zb-num-left* 1)))
  nil)

(defun zbic-take (radix)
  (declare (type u64 radix))
  (let ((d (mod *zb-num-val* radix)))
    (declare (type u64 d))
    (setq *zb-num-val* (floor *zb-num-val* radix))
    (zbic-fill)
    d))

(defun zbic-order (power)
  "intervals of [0, POWER] whose middles are decoded, preorder (right half then left), plus [0, 0, 1] -> count"
  (declare (type u32 power))
  (let ((sp 1) (n 0))
    (declare (type u32 sp n))
    (setf (aref *zbic-stk-a* 0) 0 (aref *zbic-stk-b* 0) power)
    (loop while (> sp 0) do
      (setq sp (- sp 1))
      (let ((a (aref *zbic-stk-a* sp)) (b (aref *zbic-stk-b* sp)))
        (declare (type u32 a b))
        (when (>= (- b a) 2)
          (let ((mid (ash (+ a b) -1)))
            (declare (type u32 mid))
            (setf (aref *zbic-mid* n) mid (aref *zbic-a* n) a (aref *zbic-b* n) b)
            (setq n (+ n 1))
            (setf (aref *zbic-stk-a* sp) a (aref *zbic-stk-b* sp) mid
                  (aref *zbic-stk-a* (+ sp 1)) mid (aref *zbic-stk-b* (+ sp 1)) b)
            (setq sp (+ sp 2))))))
    (setf (aref *zbic-mid* n) 0 (aref *zbic-a* n) 0 (aref *zbic-b* n) 1)
    (+ n 1)))

(defun zbic-counts (max-al max-sym)
  "a ZBIC FSE header at *ZS-IN*: its accuracy log (at most MAX-AL) and counts in *ZS-NORM* -> al | (count << 8),
   else 0 when corrupt"
  (declare (type u32 max-al max-sym))
  (if (>= *zs-in* *zs-end*)
      0
      (let* ((h0 (mem-read 8 *zs-in*))
             (low-prob (ash h0 -7))
             (nbytes (logand h0 #x7F)))
        (declare (type u32 h0 low-prob nbytes))
        (if (> (+ *zs-in* nbytes 1) *zs-end*)
            0
            (progn
              (setq *zb-num-src* *zs-in* *zb-num-left* nbytes *zb-num-val* 0)
              (zbic-fill)
              (let ((max-s (+ (wrap 32 (zbic-take 52)) 1))
                    (al (+ (wrap 32 (zbic-take 8)) 5)))
                (declare (type u32 max-s al))
                (if (or (> max-s max-sym) (> al max-al))
                    0
                    (let ((total (+ (wrap 32 (zbic-take (ash 1 al))) (if (= low-prob 1) (+ max-s 2) 1)))
                          (power 2))
                      (declare (type u32 total power))
                      (loop while (<= power max-s) do (setq power (ash power 1)))
                      (if (> power zbic-max-power)
                          0
                          (progn
                            (dotimes (i (+ power 1)) (setf (aref *zbic-cum* i) 0))
                            (setf (aref *zbic-cum* power) total)
                            (let ((nsteps (zbic-order power)) (ok 1))
                              (declare (type u32 nsteps ok))
                              (dotimes (i nsteps)
                                (when (= ok 1)
                                  (let* ((mid (aref *zbic-mid* i)) (a (aref *zbic-a* i)) (b (aref *zbic-b* i))
                                         (ca (aref *zbic-cum* a)) (cb (aref *zbic-cum* b)))
                                    (declare (type u32 mid a b ca cb))
                                    (cond ((= ca cb)
                                           (loop for k from (+ a 1) below b do (setf (aref *zbic-cum* k) ca)))
                                          ((< cb ca) (setq ok 0))
                                          (t (setf (aref *zbic-cum* mid)
                                                   (+ ca (wrap 32 (zbic-take (+ (- cb ca) 1))))))))))
                              (when (= ok 1)
                                (let ((remaining (ash 1 al)) (prev 0))
                                  (declare (type u32 prev) (type (signed-byte 32) remaining))
                                  (dotimes (i (+ max-s 1))
                                    (when (= ok 1)
                                      (let* ((next (aref *zbic-cum* (+ i 1)))
                                             (c (- (the (signed-byte 32) next)
                                                   (the (signed-byte 32) prev)
                                                   (the (signed-byte 32) low-prob)))
                                             (mag (if (< c 0) (- c) c)))
                                        (declare (type u32 next) (type (signed-byte 32) c mag))
                                        (setq prev next)
                                        (if (or (< c -1) (> mag remaining))
                                            (setq ok 0)
                                            (progn (setf (aref *zs-norm* i) c)
                                                   (setq remaining (- remaining mag)))))))
                                  (when (or (/= remaining 0) (/= *zb-num-left* 0)) (setq ok 0))))
                              (if (= ok 0)
                                  0
                                  (progn (setq *zs-in* (+ *zs-in* nbytes 1))
                                         (logior al (ash (+ max-s 1) 8)))))))))))))))

(defun zs-read-counts (max-al max-sym)
  (declare (type u32 max-al max-sym))
  (if (= *zs-zbic* 1) (zbic-counts max-al max-sym) (zs-counts max-al max-sym)))

(defmacro fse-default (sym nb base dist al)
  "the decoding table of a predefined distribution DIST (a variable holding a list) at accuracy AL"
  `(progn
     ,@(loop for c in (symbol-value dist) for i from 0 collect `(setf (aref *zs-norm* ,i) ,c))
     (fse-build ,sym ,nb ,base ,(length (symbol-value dist)) ,al)))

(defmacro fse-rle (sym nb base)
  "the table of one symbol, read from *ZS-IN*: every state that symbol, no bits"
  `(if (>= *zs-in* *zs-end*)
       0
       (progn (setf (aref ,sym 0) (mem-read 8 *zs-in*) (aref ,nb 0) 0 (aref ,base 0) 0)
              (setq *zs-in* (+ *zs-in* 1))
              1)))

;;; ---- Huffman literals -------------------------------------------------------------------------

(declaim (type (simple-array u8 (2048)) *hf-sym* *hf-nb*)
         (type (simple-array u8 (256)) *hf-w*)
         (type (simple-array u32 (13)) *hf-rank*)
         (type u32 *hf-max* *hf-have*))
(defparameter *hf-sym* (make-array 2048 :element-type 'u8 :initial-element 0))   ; per state: the symbol, its bits
(defparameter *hf-nb* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *hf-w* (make-array 256 :element-type 'u8 :initial-element 0))     ; the symbols' weights
(defparameter *hf-rank* (make-array 13 :element-type 'u32 :initial-element 0))
(defparameter *hf-max* 0)               ; the longest code's bits
(defparameter *hf-have* 0)              ; 1 once a block gave a tree (the treeless literals take it)

(defun hf-weights ()
  "the tree's description at *ZS-IN* ([RFC8878] 4.2.1): its weights in *HF-W*, its bytes taken -> the count of
   weights given (the last symbol's is worked out), 0 when it breaks the format"
  (let ((h (mem-read 8 *zs-in*)) (n 0))
    (declare (type u32 h n))
    (setq *zs-in* (+ *zs-in* 1))
    (if (>= h 128)
        ;; given directly, 4 bits each, the first in the high half
        (progn (setq n (- h 127))
               (if (> (+ *zs-in* (ash (+ n 1) -1)) *zs-end*)
                   (setq *zs-error* 1)
                   (progn (dotimes (i n)
                            (let ((b (mem-read 8 (+ *zs-in* (ash i -1)))))
                              (setf (aref *hf-w* i) (if (= (logand i 1) 0) (ash b -4) (logand b 15)))))
                          (setq *zs-in* (+ *zs-in* (ash (+ n 1) -1))))))
        ;; FSE-coded in H bytes: the table (accuracy 6 at most), then two states read in turn from the stream
        (if (or (= h 0) (> (+ *zs-in* h) *zs-end*))
            (setq *zs-error* 1)
            (let ((end (+ *zs-in* h)) (saved *zs-end*) (d 0))
              (declare (type u32 end saved d))
              (setq *zs-end* end d (zs-read-counts 6 15) *zs-end* saved)
          (if (or (= d 0) (= (fse-build *hw-sym* *hw-nb* *hw-base* (ash d -8) (logand d 255)) 0)
                  (= (zb-init *zs-in* (- end *zs-in*)) 0))
              (setq *zs-error* 1)
              (let* ((al (logand d 255)) (s1 (zb-read al)) (s2 (zb-read al)) (more 1))
                (declare (type u32 al s1 s2 more))
                (loop while (and (= more 1) (< n 254)) do
                  (setf (aref *hf-w* n) (aref *hw-sym* s1))
                  (setq n (+ n 1) s1 (logand (+ (aref *hw-base* s1) (zb-read (aref *hw-nb* s1))) 63))
                  (if (< *zb-pos* 0)
                      (progn (setf (aref *hf-w* n) (aref *hw-sym* s2)) (setq n (+ n 1) more 0))
                      (progn
                        (setf (aref *hf-w* n) (aref *hw-sym* s2))
                        (setq n (+ n 1) s2 (logand (+ (aref *hw-base* s2) (zb-read (aref *hw-nb* s2))) 63))
                        (when (< *zb-pos* 0)
                          (setf (aref *hf-w* n) (aref *hw-sym* s1)) (setq n (+ n 1) more 0)))))))
              (setq *zs-in* end))))
    (if (= *zs-error* 1) 0 n)))

(defun hf-build (n)
  "the decoding table from the N weights given and the last one worked out from them -> 1, else 0"
  (declare (type u32 n))
  (let ((sum 0) (ok 1))
    (declare (type u32 sum ok))
    (dotimes (i n) (unless (= (aref *hf-w* i) 0) (setq sum (+ sum (ash 1 (- (aref *hf-w* i) 1))))))
    (if (or (= sum 0) (> n 255))
        0
        (let* ((maxb (integer-length sum)) (left (- (ash 1 maxb) sum)))
          (declare (type u32 maxb left))
          ;; what is left to the next power of two is the last weight's, a power of two itself
          (if (or (> maxb 11) (= left 0) (/= (logand left (- left 1)) 0))
              0
              (let ((lastw (integer-length left)) (pos 0))
                (declare (type u32 lastw pos))
                (setf (aref *hf-w* n) lastw)
                (setq *hf-max* maxb)
                (dotimes (b 13) (setf (aref *hf-rank* b) 0))
                ;; a weight W is a code of MAXB + 1 - W bits; the longest codes first in the table
                (dotimes (i (+ n 1))
                  (let ((w (aref *hf-w* i)))
                    (unless (= w 0) (setf (aref *hf-rank* w) (+ (aref *hf-rank* w) (ash 1 (- w 1)))))))
                (loop for w from 1 to 12 do
                  (let ((len (aref *hf-rank* w)))
                    (declare (type u32 len))
                    (setf (aref *hf-rank* w) pos)
                    (setq pos (+ pos len))))
                (dotimes (i (+ n 1))
                  (let ((w (aref *hf-w* i)))
                    (unless (= w 0)
                      (let ((at (aref *hf-rank* w)) (len (ash 1 (- w 1))))
                        (declare (type u32 at len))
                        (dotimes (k len)
                          (setf (aref *hf-sym* (+ at k)) i (aref *hf-nb* (+ at k)) (- (+ maxb 1) w)))
                        (setf (aref *hf-rank* w) (+ at len))))))
                (when (/= pos (ash 1 maxb)) (setq ok 0))
                ok))))))

(defun hf-stream (src n dst count)
  "COUNT symbols of the Huffman stream of N bytes at SRC to DST -> 1, else 0 (it does not end where it should)"
  (declare (type u32 src n dst count))
  (if (= (zb-init src n) 0)
      0
      (let ((state (zb-read *hf-max*)) (mask (- (ash 1 *hf-max*) 1)))
        (declare (type u32 state mask))
        (dotimes (i count)
          (let ((nb (aref *hf-nb* state)))
            (mem-write 8 (+ dst i) (aref *hf-sym* state))
            (setq state (logand (logior (ash state nb) (zb-read nb)) mask))))
        ;; the stream's bits all read, past the first state's: exactly *HF-MAX* bits too many
        (if (= *zb-pos* (- 0 *hf-max*)) 1 0))))

(defun zs-literals (block-end)
  "the block's literals section at *ZS-IN* into *ZS-LIT* (*ZS-NLIT* of them) -> 1, else 0"
  (declare (type u32 block-end))
  (when (>= *zs-in* block-end) (return-from zs-literals 0))
  (let* ((h (mem-read 8 *zs-in*)) (type (logand h 3)) (form (logand (ash h -2) 3)) (regen 0) (comp 0) (streams 1))
    (declare (type u32 h type form regen comp streams))
    (if (< type 2)
        ;; raw or RLE: the size in 5, 12 or 20 bits
        (let ((hdr (case form ((0 2) 1) (1 2) (t 3))))
          (declare (type u32 hdr))
          (when (> (+ *zs-in* hdr) block-end) (return-from zs-literals 0))
          (case form
            ((0 2) (setq regen (ash h -3)))
            (1 (setq regen (ash (mem-read 16 *zs-in* :le) -4)))
            (t (setq regen (ash (logior (mem-read 16 *zs-in* :le) (ash (mem-read 8 (+ *zs-in* 2)) 16)) -4))))
          (setq *zs-in* (+ *zs-in* hdr))
          (cond ((> regen zstd-block-max) 0)
                ((= type 0)
                 (if (> (+ *zs-in* regen) block-end)
                     0
                     (progn (guest-move *zs-lit* *zs-in* regen) (setq *zs-in* (+ *zs-in* regen) *zs-nlit* regen) 1)))
                ((>= *zs-in* block-end) 0)
                (t (let ((b (mem-read 8 *zs-in*)))
                     (dotimes (i regen) (mem-write 8 (+ *zs-lit* i) b))
                     (setq *zs-in* (+ *zs-in* 1) *zs-nlit* regen)
                     1))))
        ;; compressed (2) or with the last block's tree (3): sizes of 10, 14 or 18 bits, one or four streams
        (let ((hdr (case form ((0 1) 3) (2 4) (t 5))))
          (declare (type u32 hdr))
          (when (> (+ *zs-in* hdr) block-end) (return-from zs-literals 0))
          (let ((w (mem-read 32 *zs-in* :le)))
            (declare (type u32 w))
            (case form
              (0 (setq streams 1 regen (logand (ash w -4) #x3FF) comp (logand (ash w -14) #x3FF)))
              (1 (setq streams 4 regen (logand (ash w -4) #x3FF) comp (logand (ash w -14) #x3FF)))
              (2 (setq streams 4 regen (logand (ash w -4) #x3FFF) comp (logand (ash w -18) #x3FFF)))
              (t (setq streams 4 regen (logand (ash w -4) #x3FFFF)
                       comp (logior (ash w -22) (ash (mem-read 8 (+ *zs-in* 4)) 10)))))
            (setq *zs-in* (+ *zs-in* hdr)))
          (let ((end (+ *zs-in* comp)) (ok 1))
            (declare (type u32 end ok))
            (when (or (> end block-end) (> regen zstd-block-max)) (setq ok 0))
            (when (= ok 1)
              (if (= type 2)
                  (let ((n (hf-weights)))
                    (if (or (= n 0) (= (hf-build n) 0)) (setq ok 0) (setq *hf-have* 1)))
                  (when (= *hf-have* 0) (setq ok 0))))
            (when (and (= ok 1) (>= *zs-in* end)) (setq ok 0))
            (when (= ok 1)
              (if (= streams 1)
                  (setq ok (hf-stream *zs-in* (- end *zs-in*) *zs-lit* regen))
                  ;; four streams: their sizes (three, the fourth the rest) before them; each a quarter, rounded up,
                  ;; the last the rest
                  (let* ((s1 (mem-read 16 *zs-in* :le)) (s2 (mem-read 16 (+ *zs-in* 2) :le))
                         (s3 (mem-read 16 (+ *zs-in* 4) :le)) (at (+ *zs-in* 6)) (q (floor (+ regen 3) 4)))
                    (declare (type u32 s1 s2 s3 at q))
                    (if (or (> (+ at s1 s2 s3) end) (> (* 3 q) regen))
                        (setq ok 0)
                        (setq ok (* (hf-stream at s1 *zs-lit* q)
                                    (hf-stream (+ at s1) s2 (+ *zs-lit* q) q)
                                    (hf-stream (+ at s1 s2) s3 (+ *zs-lit* (* 2 q)) q)
                                    (hf-stream (+ at s1 s2 s3) (- end at s1 s2 s3) (+ *zs-lit* (* 3 q))
                                               (- regen (* 3 q))))))))
              (setq *zs-in* end *zs-nlit* regen))
            ok)))))
;;; ---- sequences ---------------------------------------------------------------------------------

;; the literals lengths' and match lengths' codes: each one's baseline and extra bits [RFC8878] 3.1.1.3.2.1.1
(declaim (type (simple-array u32 (36)) *ll-baseline*) (type (simple-array u8 (36)) *ll-extra*)
         (type (simple-array u32 (53)) *ml-baseline*) (type (simple-array u8 (53)) *ml-extra*))
(defparameter *ll-baseline*
  (make-array 36 :element-type 'u32
                 :initial-contents '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 18 20 22 24 28 32 40 48 64 128 256 512
                                     1024 2048 4096 8192 16384 32768 65536)))
(defparameter *ll-extra*
  (make-array 36 :element-type 'u8
                 :initial-contents '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 1 2 2 3 3 4 6 7 8 9 10 11 12 13 14 15 16)))
(defparameter *ml-baseline*
  (make-array 53 :element-type 'u32
                 :initial-contents '(3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31
                                     32 33 34 35 37 39 41 43 47 51 59 67 83 99 131 259 515 1027 2051 4099 8195 16387
                                     32771 65539)))
(defparameter *ml-extra*
  (make-array 53 :element-type 'u8
                 :initial-contents '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 1 2 2 3 3 4
                                     4 5 7 8 9 10 11 12 13 14 15 16)))

(defmacro seq-table (mode sym nb base al default max-al max-sym)
  "a sequence table by its MODE: 0 the predefined DEFAULT, 1 one symbol, 2 described (at most MAX-AL, MAX-SYM + 1
   symbols), 3 the last block's -> 1, else 0"
  `(case ,mode
     (0 (setq ,al ,(if (eq default '*zs-of-default*) 5 6)) (fse-default ,sym ,nb ,base ,default ,al))
     (1 (setq ,al 0) (fse-rle ,sym ,nb ,base))
     (2 (let ((d (zs-read-counts ,max-al ,max-sym)))
          (declare (type u32 d))
          (if (= d 0) 0 (progn (setq ,al (logand d 255)) (fse-build ,sym ,nb ,base (ash d -8) ,al)))))
     (t 1)))

(declaim (type u32 *zs-lit-at*))
(defparameter *zs-lit-at* 0)            ; the block's next literal

(defun zs-copy-literals (n)
  "N literals from the block's next one to the output -> 1, else 0 (past the literals or the output)"
  (declare (type u32 n))
  (if (or (> n (- *zs-nlit* *zs-lit-at*)) (> n (- *zs-out-end* *zs-out*)))
      0
      (progn (zs-out-copy (+ *zs-lit* *zs-lit-at*) n)
             (setq *zs-out* (+ *zs-out* n) *zs-lit-at* (+ *zs-lit-at* n))
             1)))

(defun zs-sequences (block-end)
  "the block's sequences section at *ZS-IN* run: each sequence's literals copied, then its match from the output
   -> 1, else 0"
  (declare (type u32 block-end))
  (when (>= *zs-in* block-end) (return-from zs-sequences 0))
  (let* ((b0 (mem-read 8 *zs-in*)) (count 0) (ok 1))
    (declare (type u32 b0 count ok))
    (setq *zs-lit-at* 0)
    (cond ((= b0 0) (setq *zs-in* (+ *zs-in* 1)))
          ((< b0 128) (setq count b0 *zs-in* (+ *zs-in* 1)))
          ((< b0 255)
           (if (> (+ *zs-in* 2) block-end)
               (setq ok 0 *zs-in* block-end)
               (setq count (+ (ash (- b0 128) 8) (mem-read 8 (+ *zs-in* 1))) *zs-in* (+ *zs-in* 2))))
          (t
           (if (> (+ *zs-in* 3) block-end)
               (setq ok 0 *zs-in* block-end)
               (setq count (+ (mem-read 16 (+ *zs-in* 1) :le) #x7F00) *zs-in* (+ *zs-in* 3)))))
    (when (and (= ok 1) (> count 0))
      (if (>= *zs-in* block-end)
          (setq ok 0)
          (let ((modes (mem-read 8 *zs-in*)))
            (declare (type u32 modes))
            (setq *zs-in* (+ *zs-in* 1))
            (when (/= (logand modes 3) 0) (setq ok 0))
            (when (= ok 1) (setq ok (seq-table (ash modes -6) *ll-sym* *ll-nb* *ll-base* *ll-al* *zs-ll-default* 9 35)))
            (when (= ok 1) (setq ok (seq-table (logand (ash modes -4) 3) *of-sym* *of-nb* *of-base* *of-al* *zs-of-default* 8 31)))
            (when (= ok 1) (setq ok (seq-table (logand (ash modes -2) 3) *ml-sym* *ml-nb* *ml-base* *ml-al* *zs-ml-default* 9 52)))
            (when (or (> *zs-in* block-end) (= *zs-error* 1) (= (zb-init *zs-in* (- block-end *zs-in*)) 0)) (setq ok 0))
            (when (= ok 1)
              (let ((ll-state (zb-read *ll-al*)) (of-state (zb-read *of-al*)) (ml-state (zb-read *ml-al*)))
                (declare (type u32 ll-state of-state ml-state))
                (dotimes (k count)
                  (when (= ok 1)
                    (let* ((of-code (aref *of-sym* of-state)) (ml-code (aref *ml-sym* ml-state))
                           (ll-code (aref *ll-sym* ll-state)) (ofv 0) (ml 0) (ll 0) (offset 0))
                      (declare (type u32 of-code ml-code ll-code ofv ml ll offset))
                      (if (or (> of-code 31) (> ml-code 52) (> ll-code 35))
                          (setq ok 0)
                          (progn
                            ;; the extra bits: the offset's, the match's, the literals'
                            (setq ofv (wrap 32 (+ (ash 1 of-code) (zb-read of-code)))
                                  ml (+ (aref *ml-baseline* ml-code) (zb-read (aref *ml-extra* ml-code)))
                                  ll (+ (aref *ll-baseline* ll-code) (zb-read (aref *ll-extra* ll-code))))
                            ;; the repeated offsets [RFC8878] 3.1.1.5
                            (if (> ofv 3)
                                (setq offset (- ofv 3) *zs-rep3* *zs-rep2* *zs-rep2* *zs-rep1* *zs-rep1* offset)
                                (let ((i (if (= ll 0) (+ ofv 1) ofv)))
                                  (declare (type u32 i))
                                  (case i
                                    (1 (setq offset *zs-rep1*))
                                    (2 (setq offset *zs-rep2* *zs-rep2* *zs-rep1* *zs-rep1* offset))
                                    (3 (setq offset *zs-rep3* *zs-rep3* *zs-rep2* *zs-rep2* *zs-rep1* *zs-rep1* offset))
                                    (t (setq offset (wrap 32 (- *zs-rep1* 1)) *zs-rep3* *zs-rep2* *zs-rep2* *zs-rep1*
                                             *zs-rep1* offset)))))
                            (if (or (= offset 0) (= (zs-copy-literals ll) 0) (> offset (- *zs-out* *zs-out-start*))
                                    (> ml (- *zs-out-end* *zs-out*)))
                                (setq ok 0)
                                (progn
                                  ;; byte by byte: a match may read what it writes
                                  (dotimes (i ml) (zs-out-w8 (+ *zs-out* i) (zs-out-r8 (- (+ *zs-out* i) offset))))
                                  (setq *zs-out* (+ *zs-out* ml))))
                            ;; the next states: the literals length's, the match length's, the offset's; none after the last
                            (when (< (+ k 1) count)
                              (setq ll-state (+ (aref *ll-base* ll-state) (zb-read (aref *ll-nb* ll-state)))
                                    ml-state (+ (aref *ml-base* ml-state) (zb-read (aref *ml-nb* ml-state)))
                                    of-state (+ (aref *of-base* of-state) (zb-read (aref *of-nb* of-state))))))))))
                ;; the stream read exactly
                (when (/= *zb-pos* 0) (setq ok 0)))))))
    (setq *zs-in* block-end)
    ;; the literals after the last sequence
    (when (= ok 1) (setq ok (zs-copy-literals (- *zs-nlit* *zs-lit-at*))))
    ok))

;;; ---- XXH64 ------------------------------------------------------------------------------------

(defconstant xxh-p1 #x9E3779B185EBCA87)
(defconstant xxh-p2 #xC2B2AE3D27D4EB4F)
(defconstant xxh-p3 #x165667B19E3779F9)
(defconstant xxh-p4 #x85EBCA77C2B2AE63)
(defconstant xxh-p5 #x27D4EB2F165667C5)

(defmacro rotl64 (x k) `(wrap 64 (logior (ash ,x ,k) (ash ,x (- ,k 64)))))

(defun xxh-round (acc v)
  (declare (type u64 acc v))
  (wrap 64 (* (rotl64 (wrap 64 (+ acc (wrap 64 (* v xxh-p2)))) 31) xxh-p1)))

(defun xxh-merge (acc v)
  (declare (type u64 acc v))
  (wrap 64 (+ (wrap 64 (* (logxor acc (xxh-round 0 v)) xxh-p1)) xxh-p4)))

(defmacro xxh-r8 (ea wide)
  `(if (= ,wide 1) (wmem-read 8 (ldb (byte 64 0) ,ea)) (mem-read 8 (wrap 32 ,ea))))

(defmacro xxh-r32 (ea wide)
  `(if (= ,wide 1) (wmem-read 32 (ldb (byte 64 0) ,ea) :le) (mem-read 32 (wrap 32 ,ea) :le)))

(defmacro xxh-r64 (ea wide)
  `(if (= ,wide 1) (wmem-read 64 (ldb (byte 64 0) ,ea) :le) (mem-read 64 (wrap 32 ,ea) :le)))

(defun xxh64-at (ea n wide)
  "the XXH64 of the N bytes at EA (flat or wide), seed 0 [XXHASH]"
  (declare (type u64 ea) (type u32 n) (type u8 wide))
  (let ((h 0) (p ea) (end (+ ea n)))
    (declare (type u64 h p end))
    (if (>= n 32)
        (let ((v1 (wrap 64 (+ xxh-p1 xxh-p2))) (v2 xxh-p2) (v3 0) (v4 (wrap 64 (- 0 xxh-p1))))
          (declare (type u64 v1 v2 v3 v4))
          (loop while (<= (+ p 32) end) do
            (setq v1 (xxh-round v1 (xxh-r64 p wide)) v2 (xxh-round v2 (xxh-r64 (+ p 8) wide))
                  v3 (xxh-round v3 (xxh-r64 (+ p 16) wide)) v4 (xxh-round v4 (xxh-r64 (+ p 24) wide))
                  p (+ p 32)))
          (setq h (wrap 64 (+ (rotl64 v1 1) (rotl64 v2 7) (rotl64 v3 12) (rotl64 v4 18))))
          (setq h (xxh-merge h v1) h (xxh-merge h v2) h (xxh-merge h v3) h (xxh-merge h v4)))
        (setq h xxh-p5))
    (setq h (wrap 64 (+ h n)))
    (loop while (<= (+ p 8) end) do
      (setq h (wrap 64 (+ (wrap 64 (* (rotl64 (logxor h (xxh-round 0 (xxh-r64 p wide))) 27) xxh-p1)) xxh-p4))
            p (+ p 8)))
    (when (<= (+ p 4) end)
      (setq h (wrap 64 (+ (wrap 64 (* (rotl64 (logxor h (wrap 64 (* (xxh-r32 p wide) xxh-p1))) 23) xxh-p2))
                          xxh-p3))
            p (+ p 4)))
    (loop while (< p end) do
      (setq h (wrap 64 (* (rotl64 (logxor h (wrap 64 (* (xxh-r8 p wide) xxh-p5))) 11) xxh-p1)) p (+ p 1)))
    (setq h (wrap 64 (* (logxor h (ash h -33)) xxh-p2)))
    (setq h (wrap 64 (* (logxor h (ash h -29)) xxh-p3)))
    (logxor h (ash h -32))))

(defun xxh64 (ea n)
  "the XXH64 of the N bytes at EA, seed 0 [XXHASH]"
  (declare (type u32 ea n))
  (xxh64-at ea n 0))

;;; ---- a frame -----------------------------------------------------------------------------------

(defun zs-decode (src n dst max wide zbic)
  "the frame at flat SRC (N bytes at most) unpacked to DST (flat or wide, MAX bytes at most) -> bytes written or
   negative ZSTD-E- code; *ZSTD-USED* the bytes it took"
  (declare (type u32 src n) (type u64 dst max) (type u8 wide zbic))
  (setq *zs-in* src *zs-end* (+ src n) *zs-out* dst *zs-out-start* dst *zs-out-end* (+ dst max) *zs-error* 0
        *zstd-used* 0 *zs-rep1* 1 *zs-rep2* 4 *zs-rep3* 8 *hf-have* 0 *zs-wide* wide *zs-zbic* zbic)
  ;; the literals' room, staged for this frame alone
  (let ((top *stage-top*))
    (declare (type u32 top))
    (setq *zs-lit* (stage-alloc zstd-block-max))
    (let ((r (if (= *zs-lit* 0) zstd-e-space (zstd-frame-at src n))))
      (declare (type (signed-byte 64) r))
      (setq *stage-top* top *zs-lit* 0)
      r)))

(defun zstd-frame (src n dst max)
  "the frame at SRC (N bytes at most) unpacked to DST (MAX bytes at most) -> the bytes written, or a negative
   ZSTD-E- code; *ZSTD-USED* the bytes it took. A skippable frame writes 0 bytes"
  (declare (type u32 src n dst max))
  (the (signed-byte 32) (zs-decode src n dst max 0 0)))

(defun zbic-frame (src n dst max)
  "the ZBIC frame at SRC (N bytes at most) unpacked to flat DST (MAX bytes at most) -> bytes written, or negative"
  (declare (type u32 src n dst max))
  (the (signed-byte 32) (zs-decode src n dst max 0 1)))

(defun zstd-frame-wide (src n dst max)
  "the Zstandard frame at flat SRC (N bytes at most) unpacked to wide DST (MAX bytes at most) -> bytes written, or negative"
  (declare (type u32 src n) (type u64 dst max))
  (zs-decode src n dst max 1 0))

(defun zbic-frame-wide (src n dst max)
  "the ZBIC frame at flat SRC (N bytes at most) unpacked to wide DST (MAX bytes at most) -> bytes written, or negative"
  (declare (type u32 src n) (type u64 dst max))
  (zs-decode src n dst max 1 1))

(defun zstd-frame-at (src n)
  (declare (type u32 src n))
  (let ((magic (if (>= n 4) (mem-read 32 src :le) 0)) (r 0))
    (declare (type u32 magic) (type (signed-byte 64) r))
    (cond ((and (= *zs-zbic* 0) (= (logand magic #xFFFFFFF0) #x184D2A50))
           ;; a skippable frame: its size, then that many bytes
           (if (< n 8)
               zstd-e-format
               (let ((size (mem-read 32 (+ src 4) :le)))
                 (if (> size (- n 8)) zstd-e-format (progn (setq *zstd-used* (+ size 8)) 0)))))
          ((/= magic (if (= *zs-zbic* 1) #x4349425A #xFD2FB528)) zstd-e-format)
          ((< n 6) zstd-e-format)
          (t
           (let* ((d (mem-read 8 (+ src 4))) (fcs-flag (ash d -6)) (single (logand (ash d -5) 1))
                  (dict-flag (logand d 3)) (check (logand (ash d -2) 1))
                  (at (+ src 5 (if (= single 1) 0 1)))
                  (dict-size (case dict-flag (0 0) (1 1) (2 2) (t 4)))
                  (fcs-size (case fcs-flag (0 (if (= single 1) 1 0)) (1 2) (2 4) (t 8)))
                  (dict 0) (final 0))
             (declare (type u32 d fcs-flag single dict-flag check at dict-size fcs-size dict final))
             (dotimes (i dict-size) (setq dict (logior dict (ash (mem-read 8 (+ at i)) (* 8 i)))))
             (setq *zs-in* (+ at dict-size fcs-size))
             (cond ((/= (logand d 8) 0) (setq r zstd-e-format))   ; the reserved bit
                   ((/= dict 0) (setq r zstd-e-dict))
                   ((> *zs-in* *zs-end*) (setq r zstd-e-format)))
             ;; the blocks
             (loop while (and (= r 0) (= final 0)) do
               (if (> (+ *zs-in* 3) *zs-end*)
                   (setq r zstd-e-format)
                   (let* ((h (logior (mem-read 16 *zs-in* :le) (ash (mem-read 8 (+ *zs-in* 2)) 16)))
                          (type (logand (ash h -1) 3)) (size (ash h -3)) (body (+ *zs-in* 3)))
                     (declare (type u32 h type size body))
                     (setq final (logand h 1) *zs-in* body)
                     (cond ((= type 0)
                            (cond ((> (+ body size) *zs-end*) (setq r zstd-e-format))
                                  ((> size (- *zs-out-end* *zs-out*)) (setq r zstd-e-space))
                                  (t (zs-out-copy body size)
                                     (setq *zs-out* (+ *zs-out* size) *zs-in* (+ body size)))))
                           ((= type 1)
                            (cond ((> (+ body 1) *zs-end*) (setq r zstd-e-format))
                                  ((> size (- *zs-out-end* *zs-out*)) (setq r zstd-e-space))
                                  (t (let ((b (mem-read 8 body)))
                                       (dotimes (i size) (zs-out-w8 (+ *zs-out* i) b)))
                                     (setq *zs-out* (+ *zs-out* size) *zs-in* (+ body 1)))))
                           ((= type 2)
                            (if (or (> (+ body size) *zs-end*) (> size zstd-block-max)
                                    (= (zs-literals (+ body size)) 0)
                                    (= (zs-sequences (+ body size)) 0))
                                (setq r (if (and (= *zs-error* 0) (>= *zs-out* *zs-out-end*)) zstd-e-space zstd-e-format))
                                (setq *zs-in* (+ body size))))
                           (t (setq r zstd-e-format))))))
             (when (and (= r 0) (= check 1))
               (if (or (> (+ *zs-in* 4) *zs-end*)
                       (/= (mem-read 32 *zs-in* :le)
                           (wrap 32 (xxh64-at *zs-out-start* (wrap 32 (- *zs-out* *zs-out-start*)) *zs-wide*))))
                   (setq r (if (> (+ *zs-in* 4) *zs-end*) zstd-e-format zstd-e-check))
                   (setq *zs-in* (+ *zs-in* 4))))
             (if (= r 0)
                 (progn (setq *zstd-used* (- *zs-in* src)) (the (signed-byte 64) (- *zs-out* *zs-out-start*)))
                 r))))))
