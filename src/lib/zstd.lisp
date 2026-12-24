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
(declaim (type u64 *zs-out-at*))
(defparameter *zs-out-at* 0)            ; the host's address of the room's first byte (core/span.lisp), 0 where it is not one piece

(defmacro zs-w-r8 (a) `(wmem-read 8 (ldb (byte 64 0) ,a)))
(defmacro zs-w-r16 (a) `(wmem-read 16 (ldb (byte 64 0) ,a)))
(defmacro zs-w-r32 (a) `(wmem-read 32 (ldb (byte 64 0) ,a)))
(defmacro zs-w-r64 (a) `(wmem-read 64 (ldb (byte 64 0) ,a)))
(defmacro zs-w-w8 (a v) `(wmem-write 8 (ldb (byte 64 0) ,a) ,v))
(defmacro zs-w-w16 (a v) `(wmem-write 16 (ldb (byte 64 0) ,a) ,v))
(defmacro zs-w-w32 (a v) `(wmem-write 32 (ldb (byte 64 0) ,a) ,v))
(defmacro zs-w-w64 (a v) `(wmem-write 64 (ldb (byte 64 0) ,a) ,v))

(defmacro zs-copy-from-flat (dst-ea src-ea n addr-type wr8 wr16 wr32 wr64)
  "Copy N bytes from flat SRC-EA to DST-EA (flat or wide, exact length, zero overrun)."
  (let* ((d (gensym "D")) (s (gensym "S")) (len (gensym "LEN")) (i (gensym "I"))
         (abits (if (eq addr-type 'u64) 64 32))
         (flat-p (eq addr-type 'u32)))
    (flet ((sr16 (x) (if flat-p `(mem-read 16 ,x) `(mem-read 16 ,x :le)))
           (sr32 (x) (if flat-p `(mem-read 32 ,x) `(mem-read 32 ,x :le)))
           (sr64 (x) (if flat-p `(mem-read 64 ,x) `(mem-read 64 ,x :le))))
      `(let ((,d ,dst-ea) (,s ,src-ea) (,len ,n))
         (declare (type ,addr-type ,d) (type u32 ,s ,len))
         (cond
           ,@(when flat-p
               `(((>= ,len 32)
                  (host-mem-move ,d ,s ,len))))
           ((<= ,len 15)
            (cond
              ((>= ,len 8)
               (let ((tail (wrap 32 (- ,len 8))))
                 (declare (type u32 tail))
                 (,wr64 ,d ,(sr64 s))
                 (,wr64 (wrap ,abits (+ ,d tail)) ,(sr64 `(wrap 32 (+ ,s tail))))))
              ((>= ,len 4)
               (let ((tail (wrap 32 (- ,len 4))))
                 (declare (type u32 tail))
                 (,wr32 ,d ,(sr32 s))
                 (,wr32 (wrap ,abits (+ ,d tail)) ,(sr32 `(wrap 32 (+ ,s tail))))))
              ((>= ,len 2)
               (,wr16 ,d ,(sr16 s))
               (let ((tail (wrap 32 (- ,len 1))))
                 (declare (type u32 tail))
                 (,wr8 (wrap ,abits (+ ,d tail)) (mem-read 8 (wrap 32 (+ ,s tail))))))
              ((> ,len 0)
               (,wr8 ,d (mem-read 8 ,s)))))
           ((<= ,len 31)
            (let ((t16 (wrap 32 (- ,len 16))) (t8 (wrap 32 (- ,len 8))))
              (declare (type u32 t16 t8))
              (,wr64 ,d ,(sr64 s))
              (,wr64 (wrap ,abits (+ ,d 8)) ,(sr64 `(wrap 32 (+ ,s 8))))
              (,wr64 (wrap ,abits (+ ,d t16)) ,(sr64 `(wrap 32 (+ ,s t16))))
              (,wr64 (wrap ,abits (+ ,d t8)) ,(sr64 `(wrap 32 (+ ,s t8))))))
           (t
            (let ((,i 0))
              (declare (type u32 ,i))
              (loop while (<= (wrap 32 (+ ,i 32)) ,len) do
                (,wr64 (wrap ,abits (+ ,d ,i)) ,(sr64 `(wrap 32 (+ ,s ,i))))
                (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 8)))) ,(sr64 `(wrap 32 (+ ,s (wrap 32 (+ ,i 8))))))
                (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 16)))) ,(sr64 `(wrap 32 (+ ,s (wrap 32 (+ ,i 16))))))
                (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 24)))) ,(sr64 `(wrap 32 (+ ,s (wrap 32 (+ ,i 24))))))
                (setq ,i (wrap 32 (+ ,i 32))))
              (loop while (<= (wrap 32 (+ ,i 8)) ,len) do
                (,wr64 (wrap ,abits (+ ,d ,i)) ,(sr64 `(wrap 32 (+ ,s ,i))))
                (setq ,i (wrap 32 (+ ,i 8))))
              (when (< ,i ,len)
                (let ((tail (wrap 32 (- ,len 8))))
                  (declare (type u32 tail))
                  (,wr64 (wrap ,abits (+ ,d tail)) ,(sr64 `(wrap 32 (+ ,s tail)))))))))))))

(defun zs-out-copy (src n)
  "copy N flat bytes at SRC to *ZS-OUT* (flat or wide)"
  (declare (type u32 src n))
  (if (= *zs-wide* 1)
      (zs-copy-from-flat *zs-out* src n u64 zs-w-w8 zs-w-w16 zs-w-w32 zs-w-w64)
      (zs-copy-from-flat (wrap 32 *zs-out*) src n u32 lib-flat-w8 lib-flat-raw-w16 lib-flat-raw-w32 lib-flat-raw-w64))
  nil)

;;; ---- the backward bit stream (64-bit MSB-aligned buffer) ------------------------------------

(declaim (type u32 *zb-start* *zb-ptr* *zb-len*)
         (type u64 *zb-bits*)
         (type (signed-byte 32) *zb-nbits*)
         (type (signed-byte 64) *zb-pos*))
(defparameter *zb-start* 0)             ; the stream's first byte
(defparameter *zb-ptr* 0)               ; bytes [0, *ZB-PTR*) not yet loaded into *ZB-BITS*
(defparameter *zb-len* 0)               ; byte length of the backward stream
(defparameter *zb-bits* 0)              ; MSB-aligned bits (top *ZB-NBITS* valid, lower bits zero)
(defparameter *zb-nbits* 0)             ; bits in *ZB-BITS* (negative after overread past byte 0)
(defparameter *zb-pos* 0)               ; total bits remaining: 8 * *ZB-PTR* + *ZB-NBITS*

(defmacro zb-refill-u32 (start ptr bits nbits)
  "Refill 64-bit MSB-aligned backward bit buffer to >32 bits using unsigned wrap-safe NBITS (0..64; >64 on overread)."
  `(when (and (<= ,nbits 32) (> ,ptr 0))
     (if (>= ,ptr 4)
         (progn
           (setq ,ptr (wrap 32 (- ,ptr 4)))
           (let ((sh (wrap 32 (- 32 ,nbits))))
             (declare (type u32 sh))
             (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 32 (wrap 32 (+ ,start ,ptr)) :le)) sh)))
                   ,nbits (wrap 32 (+ ,nbits 32))))
           (when (and (= ,nbits 32) (>= ,ptr 4))
             (setq ,ptr (wrap 32 (- ,ptr 4))
                   ,bits (logior ,bits (the u64 (mem-read 32 (wrap 32 (+ ,start ,ptr)) :le)))
                   ,nbits 64)))
         (loop while (and (<= ,nbits 56) (> ,ptr 0)) do
           (setq ,ptr (wrap 32 (- ,ptr 1)))
           (let ((sh (wrap 32 (- 56 ,nbits))))
             (declare (type u32 sh))
             (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 8 (wrap 32 (+ ,start ,ptr)))) sh)))
                   ,nbits (wrap 32 (+ ,nbits 8))))))))

(defmacro zb-take-u32 (bits nbits n)
  "Read N bits (0 <= N <= 32) from MSB-aligned BITS/NBITS (unsigned wrap-safe NBITS, zero overflow traps)."
  (let ((nv (gensym "NV")) (r (gensym "R")) (sh (gensym "SH")))
    `(let ((,nv ,n))
       (declare (type u32 ,nv))
       (if (= ,nv 0)
           0
           (let* ((,sh (wrap 32 (- 64 ,nv)))
                  (,r (ldb (byte 32 ,sh) ,bits)))
             (declare (type u32 ,sh ,r))
             (setq ,bits (wrap 64 (ash ,bits ,nv))
                   ,nbits (wrap 32 (- ,nbits ,nv)))
             ,r)))))

(defmacro zb-refill-vars (start ptr bits nbits)
  "Refill 64-bit MSB-aligned backward bit buffer to >32 bits when unread bytes remain."
  `(loop while (and (>= ,nbits 0) (<= ,nbits 32) (> ,ptr 0)) do
     (if (>= ,ptr 4)
         (progn
           (setq ,ptr (- ,ptr 4))
           (let ((sh (- 32 ,nbits)))
             (declare (type u32 sh))
             (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 32 (+ ,start ,ptr) :le)) sh)))
                   ,nbits (+ ,nbits 32))))
         (progn
           (setq ,ptr (- ,ptr 1))
           (let ((sh (- 56 ,nbits)))
             (declare (type u32 sh))
             (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 8 (+ ,start ,ptr))) sh)))
                   ,nbits (+ ,nbits 8)))))))

(defmacro zb-take-vars (bits nbits n)
  "Read N bits (0 <= N <= 32) from MSB-aligned BITS/NBITS; past stream start, reads zero."
  (let ((nv (gensym "NV")) (r (gensym "R")) (sh (gensym "SH")))
    `(let ((,nv ,n))
       (declare (type u32 ,nv))
       (if (= ,nv 0)
           0
           (let* ((,sh (- 64 ,nv))
                  (,r (wrap 32 (ash ,bits (- ,sh)))))
             (declare (type u32 ,sh ,r))
             (setq ,bits (wrap 64 (ash ,bits ,nv))
                   ,nbits (- ,nbits ,nv))
             ,r)))))

(defun zb-init (start n)
  "the backward stream of N bytes at START, read from its last byte's highest 1 down -> 1, else 0 (no marker)"
  (declare (type u32 start n))
  (let ((top (if (= n 0) 0 (mem-read 8 (+ start n -1)))))
    (declare (type u32 top))
    (if (= top 0)
        (progn (setq *zb-start* start *zb-ptr* 0 *zb-len* 0 *zb-bits* 0 *zb-nbits* 0 *zb-pos* -1) 0)
        (let* ((tb (- (integer-length top) 1))
               (val (logand top (- (ash 1 tb) 1)))
               (ptr (- n 1))
               (bits (if (= tb 0) 0 (wrap 64 (ash (the u64 val) (- 64 tb)))))
               (nbits tb))
          (declare (type u32 tb val ptr) (type u64 bits) (type (signed-byte 32) nbits))
          (zb-refill-vars start ptr bits nbits)
          (setq *zb-start* start *zb-ptr* ptr *zb-len* n *zb-bits* bits *zb-nbits* nbits
                *zb-pos* (+ (* 8 (the (signed-byte 64) ptr)) nbits))
          1))))

(defun zb-read (n)
  "the next N bits (N <= 32), read toward the stream's start; past it, zeros (the stream overread: *ZB-POS* < 0)"
  (declare (type (unsigned-byte 6) n))
  (if (= n 0)
      0
      (let ((start *zb-start*) (ptr *zb-ptr*) (bits *zb-bits*) (nbits *zb-nbits*))
        (declare (type u32 start ptr) (type u64 bits) (type (signed-byte 32) nbits))
        (zb-refill-vars start ptr bits nbits)
        (let ((v (zb-take-vars bits nbits n)))
          (declare (type u32 v))
          (setq *zb-ptr* ptr *zb-bits* bits *zb-nbits* nbits
                *zb-pos* (+ (* 8 (the (signed-byte 64) ptr)) nbits))
          v))))

;;; ---- FSE tables ----------------------------------------------------------------------------------

;; the sequences' three tables (literals lengths, offsets, match lengths): an entry a state, the lowest bit first
;;    8 bits  how many extra bits the value has
;;    8 bits  how many bits the next state has
;;   16 bits  what the next state begins at
;;   32 bits  what the value begins at
;; and the Huffman weights' table: per state the symbol, its bits and what its next state begins at; the accuracy log
(declaim (type (simple-array u64 (512)) *ll-tab* *of-tab* *ml-tab*)
         (type (simple-array u8 (512)) *zs-syms*)
         (type (simple-array u8 (64)) *hw-sym* *hw-nb*)
         (type (simple-array u16 (64)) *hw-base*)
         (type u32 *ll-al* *of-al* *ml-al* *hw-al*)
         (type (simple-array (signed-byte 16) (64)) *zs-norm*)
         (type (simple-array u32 (64)) *zs-next*)
         (type (simple-array u32 (36)) *ll-baseline*) (type (simple-array u8 (36)) *ll-extra*)
         (type (simple-array u32 (53)) *ml-baseline*) (type (simple-array u8 (53)) *ml-extra*))
(defparameter *ll-tab* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *of-tab* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *ml-tab* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *zs-syms* (make-array 512 :element-type 'u8 :initial-element 0)) ; a table's symbols, while it is built
(defparameter *hw-sym* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *hw-nb* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *hw-base* (make-array 64 :element-type 'u16 :initial-element 0))
(defparameter *ll-al* 0)
(defparameter *of-al* 0)
(defparameter *ml-al* 0)
(defparameter *hw-al* 0)
(defparameter *zs-norm* (make-array 64 :element-type '(signed-byte 16) :initial-element 0)) ; a table's counts
(defparameter *zs-next* (make-array 64 :element-type 'u32 :initial-element 0))              ; each symbol's next

;; the literals lengths' and match lengths' codes: each one's baseline and extra bits [RFC8878] 3.1.1.3.2.1.1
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

;; the predefined distributions, accuracy 6, 5 and 6 [RFC8878] 3.1.1.3.2.2
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *zs-ll-default* '(4 3 2 2 2 2 2 2 2 2 2 2 2 1 1 1 2 2 2 2 2 2 2 2 2 3 2 1 1 1 1 1 -1 -1 -1 -1))
  (defparameter *zs-of-default* '(1 1 1 1 1 1 2 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 -1 -1 -1 -1 -1))
  (defparameter *zs-ml-default* '(1 4 3 2 2 2 2 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
                                  1 1 1 1 1 -1 -1 -1 -1 -1 -1 -1))
  (defun zs-prebuild-default-fse (dist al)
    (let* ((size (ash 1 al)) (high size) (step (+ (ash size -1) (ash size -3) 3)) (mask (- size 1)) (pos 0)
           (sym (make-array size :initial-element 0))
           (nb (make-array size :initial-element 0))
           (base (make-array size :initial-element 0))
           (nxt (make-array (length dist) :initial-element 0)))
      (loop for c in dist for s from 0 do
        (when (= c -1) (decf high) (setf (aref sym high) s (aref nxt s) 1)))
      (loop for c in dist for s from 0 do
        (when (> c 0)
          (setf (aref nxt s) c)
          (dotimes (i c)
            (setf (aref sym pos) s)
            (setq pos (logand (+ pos step) mask))
            (loop while (>= pos high) do (setq pos (logand (+ pos step) mask))))))
      (dotimes (i size)
        (let* ((s (aref sym i)) (next (aref nxt s)) (bits (- al (- (integer-length next) 1))))
          (setf (aref nxt s) (+ next 1)
                (aref nb i) bits
                (aref base i) (- (ash next bits) size))))
      (values (coerce sym 'list) (coerce nb 'list) (coerce base 'list)))))

(defmacro define-zs-default-fse (prefix dist al)
  (multiple-value-bind (sym nb base) (zs-prebuild-default-fse (symbol-value dist) al)
    (let ((s-sym (intern (format nil "*ZS-~A-DEF-SYM*" prefix) :lib))
          (s-nb  (intern (format nil "*ZS-~A-DEF-NB*" prefix) :lib))
          (s-bas (intern (format nil "*ZS-~A-DEF-BASE*" prefix) :lib))
          (sz (ash 1 al)))
      `(progn
         (declaim (type (simple-array u8 (,sz)) ,s-sym ,s-nb)
                  (type (simple-array u16 (,sz)) ,s-bas))
         (defparameter ,s-sym (make-array ,sz :element-type 'u8 :initial-contents ',sym))
         (defparameter ,s-nb  (make-array ,sz :element-type 'u8 :initial-contents ',nb))
         (defparameter ,s-bas (make-array ,sz :element-type 'u16 :initial-contents ',base))))))

(define-zs-default-fse "LL" *zs-ll-default* 6)
(define-zs-default-fse "OF" *zs-of-default* 5)
(define-zs-default-fse "ML" *zs-ml-default* 6)

(defmacro hw-put (at sym bits base)
  "state AT of the Huffman weights' table"
  (declare (ignore sym))
  `(setf (aref *hw-nb* ,at) (logand ,bits #xFF) (aref *hw-base* ,at) ,base))
(defmacro seq-put (tab kind at sym bits base)
  "state AT of TAB, whose symbols are KIND's: :LL, :OF or :ML"
  `(setf (aref ,tab ,at)
         (logior ,(ecase kind (:of sym) (:ll `(aref *ll-extra* ,sym)) (:ml `(aref *ml-extra* ,sym)))
                 (ash ,bits 8) (ash ,base 16)
                 (ash (the u64 ,(ecase kind
                                  (:of `(wrap 32 (ash 1 (logand ,sym 31))))
                                  (:ll `(aref *ll-baseline* ,sym))
                                  (:ml `(aref *ml-baseline* ,sym))))
                      32))))
(defmacro fse-build (sym put count al &optional (sym-mask 63))
  "the decoding table from *ZS-NORM*'s COUNT symbols at accuracy AL ([RFC8878] 4.1.1): the symbols into SYM, whose length
   less one is SYM-MASK, and each state by PUT, a form that takes the state, its symbol, its bits and its next state's base"
    `(let* ((al-v ,al) (cnt-v ,count) (size (wrap 32 (ash 1 al-v))) (high size)
            (step (wrap 32 (+ (ash size -1) (ash size -3) 3))) (mask (wrap 32 (- size 1)))
            (pos 0) (ok 1))
       (declare (type u32 al-v cnt-v size high step mask pos ok))
       (dotimes (s cnt-v)
         (let ((sm (logand s 63)))
           (declare (type u32 sm))
           (when (= (aref *zs-norm* sm) -1)
             (setq high (wrap 32 (- high 1)))
             (setf (aref ,sym (logand high ,sym-mask)) (logand s #xFF)
                   (aref *zs-next* sm) 1))))
       (if (= high size)
           (dotimes (s cnt-v)
             (let* ((sm (logand s 63)) (c (aref *zs-norm* sm)))
               (declare (type u32 sm) (type (signed-byte 16) c))
               (when (> c 0)
                 (setf (aref *zs-next* sm) (wrap 32 c))
                 (let ((cu (wrap 32 c)))
                   (declare (type u32 cu))
                   (dotimes (i cu)
                     (setf (aref ,sym (logand pos ,sym-mask)) (logand s #xFF))
                     (setq pos (logand (wrap 32 (+ pos step)) mask)))))))
           (dotimes (s cnt-v)
             (let* ((sm (logand s 63)) (c (aref *zs-norm* sm)))
               (declare (type u32 sm) (type (signed-byte 16) c))
               (when (> c 0)
                 (setf (aref *zs-next* sm) (wrap 32 c))
                 (let ((cu (wrap 32 c)))
                   (declare (type u32 cu))
                   (dotimes (i cu)
                     (setf (aref ,sym (logand pos ,sym-mask)) (logand s #xFF))
                     (setq pos (logand (wrap 32 (+ pos step)) mask))
                     (loop while (>= pos high) do (setq pos (logand (wrap 32 (+ pos step)) mask)))))))))
       (when (/= pos 0) (setq ok 0))
       (dotimes (i size)
         (let* ((im (logand i ,sym-mask))
                (s (aref ,sym im))
                (sm (logand s 63))
                (next (aref *zs-next* sm))
                (bits (wrap 32 (- al-v (wrap 32 (- (integer-length next) 1)))))
                (bval (wrap 16 (wrap 32 (- (wrap 32 (ash next bits)) size)))))
           (declare (type u32 im s sm next bits bval))
           (setf (aref *zs-next* sm) (wrap 32 (+ next 1)))
           (,@put im s bits bval)))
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

(defmacro zf-need-loc (bits nbits in end err n)
  `(loop while (< ,nbits ,n) do
     (if (< ,in ,end)
         (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 8 ,in)) ,nbits)))
               ,in (wrap 32 (+ ,in 1)))
         (setq ,err 1))
     (setq ,nbits (wrap 32 (+ ,nbits 8)))))

(defun zs-counts (max-al max-sym)
  "a table's description at *ZS-IN* ([RFC8878] 4.1.1): its accuracy log (at most MAX-AL) and its symbols' counts in
   *ZS-NORM* (at most MAX-SYM + 1 of them), its bytes taken -> the accuracy log, the count of symbols at bit 8; 0
   when the description breaks the format"
  (declare (type u32 max-al max-sym))
  (let ((al 0) (remaining 0) (s 0) (bits 0) (nbits 0) (in *zs-in*) (end *zs-end*) (err *zs-error*))
    (declare (type u32 al s nbits in end err) (type u64 bits) (type (signed-byte 32) remaining))
    (zf-need-loc bits nbits in end err 4)
    (setq al (wrap 32 (+ 5 (wrap 32 (logand bits 15))))
          bits (ash bits -4) nbits (wrap 32 (- nbits 4))
          ;; A log past the table's own is refused before a count is read: a count of 2^15 and more passes 16 bits.
          ;; MAX-AL is 9, 8 and 9 for literal lengths, offsets and match lengths [RFC8878] 3.1.1.3.2.1, and 6 for
          ;; Huffman weights, 4.2.1.2
          remaining (if (> al max-al) 0 (ash 1 al)))
    (loop while (and (> remaining 0) (<= s max-sym) (= err 0)) do
      (let* ((n (integer-length (+ remaining 1))) (lower (wrap 32 (- (ash 1 (wrap 32 (- n 1))) 1)))
             (threshold (- (the (signed-byte 32) (ash 1 n)) 1 (+ remaining 1))) (v 0))
        (declare (type u32 n lower v) (type (signed-byte 32) threshold))
        (zf-need-loc bits nbits in end err n)
        (setq v (wrap 32 (ldb (byte n 0) bits)))
        (if (< (the (signed-byte 32) (logand v lower)) threshold)
            (let ((nm1 (wrap 32 (- n 1))))
              (declare (type u32 nm1))
              (setq v (logand v lower) bits (ash bits (- nm1)) nbits (wrap 32 (- nbits nm1))))
            (progn
              (when (> v lower) (setq v (wrap 32 (- v (wrap 32 threshold)))))
              (setq bits (ash bits (- n)) nbits (wrap 32 (- nbits n)))))
        (let ((p (- (the (signed-byte 32) v) 1)))
          (declare (type (signed-byte 32) p))
          (setq remaining (- remaining (if (< p 0) (- p) p)))
          (setf (aref *zs-norm* (logand s 63)) p)
          (setq s (wrap 32 (+ s 1)))
          (when (= p 0)
            (let ((repeat 3))
              (declare (type u32 repeat))
              (loop while (and (= repeat 3) (= err 0)) do
                (zf-need-loc bits nbits in end err 2)
                (setq repeat (wrap 32 (logand bits 3))
                      bits (ash bits -2) nbits (wrap 32 (- nbits 2)))
                (dotimes (k repeat)
                  (when (<= s max-sym)
                    (setf (aref *zs-norm* (logand s 63)) 0)
                    (setq s (wrap 32 (+ s 1)))))))))))
    ;; the description ends on a byte: the bytes loaded and not reached go back
    (setq *zs-in* (wrap 32 (- in (ash nbits -3))) *zs-error* err)
    (if (or (= err 1) (/= remaining 0) (> al max-al) (> s (+ max-sym 1))) 0 (logior al (ash s 8)))))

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

(defmacro fse-default (tab al kind)
  "the predefined table of KIND (:LL, :OF or :ML) into TAB"
  (let* ((sz (ash 1 al))
         (pref (symbol-name kind))
         (s-sym (intern (format nil "*ZS-~A-DEF-SYM*" pref) :lib))
         (s-nb  (intern (format nil "*ZS-~A-DEF-NB*" pref) :lib))
         (s-bas (intern (format nil "*ZS-~A-DEF-BASE*" pref) :lib)))
    `(progn
       (dotimes (i ,sz)
         (let ((s (aref ,s-sym i)) (bits (aref ,s-nb i)) (next (aref ,s-bas i)))
           (declare (type u32 s bits next))
           (seq-put ,tab ,kind i s bits next)))
       1)))

(defmacro fse-rle (tab max-sym kind)
  "the table of one symbol, read from *ZS-IN*: every state that symbol, no bits"
  `(if (>= *zs-in* *zs-end*)
       0
       (let ((s (mem-read 8 *zs-in*)))
         (declare (type u32 s))
         (setq *zs-in* (+ *zs-in* 1))
         (if (> s ,max-sym)
             0
             (progn
               (seq-put ,tab ,kind 0 s 0 0)
               1)))))

;;; ---- Huffman literals -------------------------------------------------------------------------

;; The table is read with the next 11 bits, however long the longest code is: 8 bits how many the code has (1 to 11), 8 its
;; symbol
(declaim (type (simple-array u16 (2048)) *hf-tab*)
         (type (simple-array u8 (256)) *hf-w*)
         (type (simple-array u32 (13)) *hf-rank*)
         (type u32 *hf-have*)
         (type (simple-array u64 (4)) *hf-at* *hf-stop*) (type (simple-array u32 (4)) *hf-cons*))
(defparameter *hf-tab* (make-array 2048 :element-type 'u16 :initial-element 0))
(defparameter *hf-w* (make-array 256 :element-type 'u8 :initial-element 0))     ; the symbols' weights
(defparameter *hf-rank* (make-array 13 :element-type 'u32 :initial-element 0))
(defparameter *hf-at* (make-array 4 :element-type 'u64 :initial-element 0))     ; HF-SPANS: where each stream goes on,
(defparameter *hf-cons* (make-array 4 :element-type 'u32 :initial-element 0))   ; how many bits of the byte before are read,
(defparameter *hf-stop* (make-array 4 :element-type 'u64 :initial-element 0))   ; and the 8th byte of the stream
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
              (if (or (= d 0) (= (fse-build *hw-sym* (hw-put) (ash d -8) (logand d 255)) 0)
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
              (let ((lastw (integer-length left)) (pos 0) (wide 0))
                (declare (type u32 lastw pos wide))
                (setf (aref *hf-w* n) lastw)
                (dotimes (b 13) (setf (aref *hf-rank* b) 0))
                (setq wide (wrap 32 (- 11 maxb)))
                ;; a weight W is a code of MAXB + 1 - W bits; the longest codes first in the table
                (dotimes (i (+ n 1))
                  (let ((w (aref *hf-w* i)))
                    (unless (= w 0) (setf (aref *hf-rank* w) (+ (aref *hf-rank* w) (ash 1 (+ (- w 1) wide)))))))
                (loop for w from 1 to 12 do
                  (let ((len (aref *hf-rank* w)))
                    (declare (type u32 len))
                    (setf (aref *hf-rank* w) pos)
                    (setq pos (+ pos len))))
                (dotimes (i (+ n 1))
                  (let ((w (aref *hf-w* i)))
                    (unless (= w 0)
                      (let* ((at (aref *hf-rank* w))
                             (len (ash 1 (+ (- w 1) wide)))
                             (nb (- (+ maxb 1) w))
                             (entry (logior nb (ash i 8))))
                        (declare (type u32 at len nb entry))
                        (dotimes (k len)
                          (let ((idx (+ at k)))
                            (declare (type u32 idx))
                            (setf (aref *hf-tab* idx) entry)))
                        (setf (aref *hf-rank* w) (+ at len))))))
                (when (/= pos 2048) (setq ok 0))
                ok))))))

(define-kernel hf-spans (dst q limit)
  "the four Huffman streams of *HF-AT*, *HF-CONS* and *HF-STOP* side by side, to the host's addresses DST and Q, 2 Q and 3 Q
   after it, as long as each has 8 bytes and LIMIT is 5 symbols away -> the symbols of each"
  (declare (type u64 dst q limit))
  (let ((done 0) (p0 (aref *hf-at* 0)) (p1 (aref *hf-at* 1)) (p2 (aref *hf-at* 2)) (p3 (aref *hf-at* 3))
        (c0 (aref *hf-cons* 0)) (c1 (aref *hf-cons* 1)) (c2 (aref *hf-cons* 2)) (c3 (aref *hf-cons* 3)))
    (declare (type u64 done p0 p1 p2 p3) (type u32 c0 c1 c2 c3))
    (macrolet ((rounds (p k) `(if (> ,p (aref *hf-stop* ,k)) (ash (wrap 64 (+ (- ,p (aref *hf-stop* ,k)) 7)) -3) 0))
               (window (p c) `(wrap 64 (ash (span-read 64 (wrap 64 (- ,p 8))) (logand ,c 7))))
               ;; C has the bits that are read in its lowest byte: an entry is added whole
               (one (w c to) `(let ((e (aref *hf-tab* (ldb (byte 11 53) ,w))))
                                (declare (type u32 e))
                                (span-write 8 (wrap 64 ,to) (wrap 8 (ash e -8)))
                                (setq ,w (wrap 64 (ash ,w (logand e 63))) ,c (wrap 32 (+ ,c e)))))
               (four (j) `(progn (one w0 c0 (+ dst ,j)) (one w1 c1 (+ dst q ,j)) (one w2 c2 (+ dst q q ,j))
                                 (one w3 c3 (+ dst q q q ,j))))
               (back (p c) `(setq ,p (wrap 64 (- ,p (ash (logand ,c 255) -3))) ,c (logand ,c 7))))
      (loop
        ;; a round is 55 bits at most, 7 bytes: so many can run before anything has to be asked again
        (let ((n (floor (wrap 64 (- limit done)) 5)))
          (declare (type u64 n))
          (setq n (min n (rounds p0 0) (rounds p1 1) (rounds p2 2) (rounds p3 3)))
          (when (= n 0) (return))
          (setq done (wrap 64 (+ done (* 5 n))))
          (loop while (> n 0) do
            (let ((w0 (window p0 c0)) (w1 (window p1 c1)) (w2 (window p2 c2)) (w3 (window p3 c3)))
              (declare (type u64 w0 w1 w2 w3))
              (four 0) (four 1) (four 2) (four 3) (four 4))
            (back p0 c0) (back p1 c1) (back p2 c2) (back p3 c3)
            (setq dst (wrap 64 (+ dst 5)) n (wrap 64 (- n 1)))))))
    (setf (aref *hf-at* 0) p0 (aref *hf-at* 1) p1 (aref *hf-at* 2) p2 (aref *hf-at* 3) p3
          (aref *hf-cons* 0) c0 (aref *hf-cons* 1) c1 (aref *hf-cons* 2) c2 (aref *hf-cons* 3) c3)
    (wrap 32 done)))

(defun hf-stream-from (start bptr cons dst done count)
  "the symbols DONE to COUNT of the Huffman stream at START, of whose first BPTR bytes the last has CONS bits read already,
   to DST -> 1, else 0 (it does not end where it should)"
  (declare (type u32 start bptr cons dst done count))
  (let ((i done) (ptr 0) (bits 0) (nbits 0))
    (declare (type u32 i ptr nbits) (type u64 bits))
    ;; four symbols of a window of 57 bits or more
    (loop while (and (<= (wrap 32 (+ i 4)) count) (>= bptr 16)) do
      (let ((w (wrap 64 (ash (mem-read 64 (wrap 32 (+ start (wrap 32 (- bptr 8)))) :le) cons))) (four 0))
        (declare (type u64 w) (type u32 four))
        (macrolet ((one (at) `(let ((e (aref *hf-tab* (ldb (byte 11 53) w))))
                                (declare (type u32 e))
                                (setq four (logior four (ash (logand (ash e -8) 255) ,at))
                                      w (wrap 64 (ash w (logand e 63))) cons (wrap 32 (+ cons (logand e 63)))))))
          (one 0) (one 8) (one 16) (one 24))
        (mem-write 32 (wrap 32 (+ dst i)) four :le)
        (setq bptr (wrap 32 (- bptr (ash cons -3))) cons (logand cons 7) i (wrap 32 (+ i 4)))))
    (if (= cons 0)
        (setq ptr bptr)
        (setq ptr (wrap 32 (- bptr 1))
              bits (wrap 64 (ash (the u64 (mem-read 8 (wrap 32 (+ start ptr)))) (wrap 32 (+ 56 cons))))
              nbits (wrap 32 (- 8 cons))))
    (loop while (< i count) do
      (zb-refill-u32 start ptr bits nbits)
      (let ((e (aref *hf-tab* (ldb (byte 11 53) bits))))
        (declare (type u32 e))
        (mem-write 8 (wrap 32 (+ dst i)) (logand (ash e -8) 255))
        (setq bits (wrap 64 (ash bits (logand e 63))) nbits (wrap 32 (- nbits (logand e 63))) i (wrap 32 (+ i 1)))))
    (if (and (= ptr 0) (= nbits 0)) 1 0)))

(defmacro zb-left () "how many bits the stream that ZB-INIT began has left" `(wrap 32 (+ (* 8 *zb-ptr*) (wrap 32 *zb-nbits*))))

(defun hf-stream (src n dst count)
  "COUNT symbols of the Huffman stream of N bytes at SRC to DST -> 1, else 0 (it does not end where it should)"
  (declare (type u32 src n dst count))
  (if (= (zb-init src n) 0)
      0
      (let ((left (zb-left)))
        (declare (type u32 left))
        (hf-stream-from src (ash (wrap 32 (+ left 7)) -3) (logand (wrap 32 (- 0 left)) 7) dst 0 count))))

(defun hf-streams (at s1 s2 s3 s4 dst q last)
  "four Huffman streams, S1 to S4 bytes from AT on, to DST: Q symbols each, the fourth LAST -> 1, else 0"
  (declare (type u32 at s1 s2 s3 s4 dst q last))
  (let ((in (host-mem-span at (wrap 32 (+ s1 s2 s3 s4)))) (out (host-mem-span dst (wrap 32 (+ (* 3 q) last)))) (done 0) (ok 1)
        (a2 (wrap 32 (+ at s1))) (a3 (wrap 32 (+ at s1 s2))) (a4 (wrap 32 (+ at s1 s2 s3))))
    (declare (type u64 in out) (type u32 done ok a2 a3 a4))
    (macrolet ((each (do) `(progn ,@(loop for k below 4 for a in '(at a2 a3 a4) for n in '(s1 s2 s3 s4) for count in '(q q q last)
                                          collect `(,do ,k ,a ,n ,count))))
               (alone (k a n count) `(setq ok (logand ok (hf-stream ,a ,n (wrap 32 (+ dst (* ,k q))) ,count))))
               (host-of (a) `(wrap 64 (+ in (wrap 32 (- ,a at)))))
               (begin (k a n count)
                 (declare (ignore count))
                 `(if (= (zb-init ,a ,n) 0)
                      (setq ok 0)
                      (let ((left (zb-left)) (first (host-of ,a)))
                        (declare (type u32 left) (type u64 first))
                        (setf (aref *hf-at* ,k) (wrap 64 (+ first (ash (wrap 32 (+ left 7)) -3)))
                              (aref *hf-cons* ,k) (logand (wrap 32 (- 0 left)) 7)
                              (aref *hf-stop* ,k) (wrap 64 (+ first 7))))))
               (finish (k a n count)
                 (declare (ignore n))
                 `(setq ok (logand ok (hf-stream-from ,a (wrap 32 (- (aref *hf-at* ,k) (host-of ,a))) (aref *hf-cons* ,k)
                                                      (wrap 32 (+ dst (* ,k q))) done ,count)))))
      (if (or (= in 0) (= out 0))
          (each alone)
          (progn
            (each begin)
            (when (= ok 1)
              (setq done (hf-spans out q (min q last)))
              (each finish)))))
    ok))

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
                     (progn (zs-copy-from-flat *zs-lit* *zs-in* regen u32
                                               lib-flat-w8 lib-flat-raw-w16 lib-flat-raw-w32 lib-flat-raw-w64)
                            (setq *zs-in* (+ *zs-in* regen) *zs-nlit* regen)
                            1)))
                ((>= *zs-in* block-end) 0)
                (t (let ((b (mem-read 8 *zs-in*)))
                     (decomp-fill-byte *zs-lit* b regen u32 lib-flat-w8 lib-flat-w16 lib-flat-w32 lib-flat-w64)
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
                        (let ((s4 (- end at s1 s2 s3)))
                          (declare (type u32 s4))
                          (setq ok (hf-streams at s1 s2 s3 s4 *zs-lit* q (- regen (* 3 q))))))))
              (setq *zs-in* end *zs-nlit* regen))
            ok)))))

;;; ---- sequences ---------------------------------------------------------------------------------

(defmacro seq-table (mode tab al def-al max-al max-sym kind)
  "the sequence table TAB by its MODE: 0 the predefined one, of accuracy DEF-AL, 1 one symbol, 2 described (at most MAX-AL, MAX-SYM + 1
   symbols), 3 the last block's -> 1, else 0"
  `(case ,mode
     (0 (setq ,al ,def-al) (fse-default ,tab ,def-al ,kind))
     (1 (setq ,al 0) (fse-rle ,tab ,max-sym ,kind))
     (2 (let ((d (zs-read-counts ,max-al ,max-sym)))
          (declare (type u32 d))
          (if (= d 0) 0 (progn (setq ,al (logand d 255)) (fse-build *zs-syms* (seq-put ,tab ,kind) (ash d -8) ,al 511)))))
     (t 1)))

(declaim (type u32 *zs-lit-at*))
(defparameter *zs-lit-at* 0)            ; the block's next literal
(declaim (type u64 *zs-ll-e* *zs-of-e* *zs-ml-e*))
(defparameter *zs-ll-e* 0)              ; the next sequence's entries of the three tables
(defparameter *zs-of-e* 0)
(defparameter *zs-ml-e* 0)

(defun zs-copy-literals (n)
  "N literals from the block's next one to the output -> 1, else 0 (past the literals or the output)"
  (declare (type u32 n))
  (if (or (> n (- *zs-nlit* *zs-lit-at*)) (> n (- *zs-out-end* *zs-out*)))
      0
      (progn (zs-out-copy (+ *zs-lit* *zs-lit-at*) n)
             (setq *zs-out* (+ *zs-out* n) *zs-lit-at* (+ *zs-lit-at* n))
             1)))

(defmacro seq-offset (ofv ll offset ri rep1 rep2 rep3)
  "OFFSET and RI, how it changes the repeated offsets (SEQ-REPEAT), from the offset's value OFV [RFC8878] 3.1.1.5"
  `(if (> ,ofv 3)
       (setq ,offset (wrap 32 (- ,ofv 3)))
       (progn (setq ,ri (if (= ,ll 0) (wrap 32 (+ ,ofv 1)) ,ofv))
              (setq ,offset (case ,ri (1 ,rep1) (2 ,rep2) (3 ,rep3) (t (wrap 32 (- ,rep1 1))))))))
(defmacro seq-repeat (offset ri rep1 rep2 rep3)
  `(setq ,rep3 (if (> ,ri 2) ,rep2 ,rep3) ,rep2 (if (> ,ri 1) ,rep1 ,rep2) ,rep1 ,offset))

(define-kernel zs-spans (start out out-start out-end lit lit-end count)
  "COUNT sequences, or those before an end that is near or a sequence that is damaged: the bits from the host's address START
   on, the output at OUT, the literals at LIT -> how many. The stream, the entries, the repeated offsets, *ZS-OUT* and
   *ZS-LIT-AT* go on by them"
  (declare (type u64 start out out-start out-end lit lit-end) (type u32 count))
  (let* ((left (zb-left)) (p (wrap 64 (+ start (ash left -3)))) (nbits (logand left 7))
         (bits (if (= nbits 0) 0 (wrap 64 (ash (the u64 (span-read 8 p)) (- 64 nbits)))))
         (p-safe (wrap 64 (+ start 16))) (out-safe (wrap 64 (- out-end 64))) (out-from out) (lit-from lit)
         (ll-e *zs-ll-e*) (of-e *zs-of-e*) (ml-e *zs-ml-e*) (rep1 *zs-rep1*) (rep2 *zs-rep2*) (rep3 *zs-rep3*) (k 0) (undo 0))
    (declare (type u32 left nbits rep1 rep2 rep3 k undo) (type u64 p bits p-safe out-safe out-from lit-from ll-e of-e ml-e))
    (macrolet ((fill-bits ()            ; to 56 bits or more: what is in BITS below NBITS already are the same bits
                 `(setq bits (logior bits (ldb (byte 64 (logand nbits 63)) (span-read 64 (wrap 64 (- p 8)))))
                        p (wrap 64 (- p (ash (logxor (logand nbits 63) 63) -3)))
                        nbits (logior nbits 56)))
               ;; the next bits, as many as E's low 6 bits say, 0 too; NBITS counts in its low 6 bits
               (take (e) `(let ((v (ldb (byte 64 (logand (logxor ,e 63) 63)) (ash bits -1))))
                            (declare (type u64 v))
                            (setq bits (wrap 64 (ash bits (logand ,e 63))) nbits (wrap 32 (- nbits (wrap 32 ,e))))
                            v))
               (value (e) `(wrap 32 (+ (ash ,e -32) (take ,e))))
               (state (e) `(logand (wrap 32 (+ (logand (ash ,e -16) #xFFFF) (take (ash ,e -8)))) 511))
               (bits-of (e) `(+ (logand ,e 255) (logand (ash ,e -8) 255))))
      (when (>= p p-safe) (fill-bits))
      (loop while (and (< k count) (>= p p-safe)) do
        (let ((ofv (value of-e)) (ml (value ml-e)) (ll 0) (offset 0) (ri 4))
          (declare (type u32 ofv ml ll offset ri))
          ;; the three states take 26 bits at most
          (when (> (+ (logand of-e 255) (logand ml-e 255) (logand ll-e 255)) 30) (fill-bits))
          (setq ll (value ll-e))
          (let ((ll-state (state ll-e)) (ml-state (state ml-e)) (of-state (state of-e)))
            (declare (type u32 ll-state ml-state of-state))
            (seq-offset ofv ll offset ri rep1 rep2 rep3)
            (let ((to (wrap 64 (+ out ll))))
              (declare (type u64 to))
              ;; not this one: the loop that asks before each step has it from its first bit
              (when (or (> ll (wrap 64 (- lit-end lit))) (> (wrap 64 (+ to ml)) out-safe)
                        (>= (wrap 64 (- (the u64 offset) 1)) (wrap 64 (- to out-start))))
                (setq undo (wrap 32 (+ (bits-of ll-e) (bits-of ml-e) (bits-of of-e))))
                (return))
              (setq ll-e (aref *ll-tab* ll-state) ml-e (aref *ml-tab* ml-state) of-e (aref *of-tab* of-state))
              (fill-bits)
              (seq-repeat offset ri rep1 rep2 rep3)
              (span-write 128 out (span-read 128 lit))
              (when (> ll 16) (copy-strides out lit 16 ll))
              (copy-match-wide to offset ml bytes-pick)
              (setq out (wrap 64 (+ to ml)) lit (wrap 64 (+ lit ll)) k (wrap 32 (+ k 1))))))))
    (setq left (wrap 32 (+ (* 8 (wrap 32 (- p start))) (logand nbits 63) undo))
          *zb-ptr* (ash left -3)
          *zb-nbits* (logand left 7)
          *zb-bits* (if (= (logand left 7) 0)
                        0
                        (wrap 64 (ash (the u64 (span-read 8 (wrap 64 (+ start (ash left -3))))) (- 64 (logand left 7)))))
          *zs-ll-e* ll-e *zs-of-e* of-e *zs-ml-e* ml-e *zs-rep1* rep1 *zs-rep2* rep2 *zs-rep3* rep3
          *zs-out* (wrap 64 (+ *zs-out* (- out out-from))) *zs-lit-at* (wrap 32 (+ *zs-lit-at* (- lit lit-from))))
    k))

;; the sequences one at a time, each thing asked before it is done (flat or wide space, the cursors in locals)
(defmacro define-zs-seq-runner (name addr-type out-init rd8 rd16 rd32 rd64 wr8 wr16 wr32 wr64)
  (let ((abits (if (eq addr-type 'u64) 64 32)))
    `(defun ,name (count)
       (declare (type u32 count))
       (let ((start *zb-start*) (ptr *zb-ptr*) (bits *zb-bits*) (nbits (wrap 32 *zb-nbits*))
             (out (,out-init *zs-out*)) (out-start (,out-init *zs-out-start*)) (out-end (,out-init *zs-out-end*))
             (lit-base *zs-lit*) (lit-at *zs-lit-at*) (nlit *zs-nlit*)
             (rep1 *zs-rep1*) (rep2 *zs-rep2*) (rep3 *zs-rep3*)
             (ll-e *zs-ll-e*) (of-e *zs-of-e*) (ml-e *zs-ml-e*) (k 0) (ok 1))
         (declare (type u32 start ptr nbits lit-base lit-at nlit rep1 rep2 rep3 k ok)
                  (type u64 bits ll-e of-e ml-e)
                  (type ,addr-type out out-start out-end))
         (macrolet ((value (e) `(wrap 32 (+ (ash ,e -32) (zb-take-u32 bits nbits (logand ,e 255)))))
                    (next (tab e) `(aref ,tab (logand (wrap 32 (+ (logand (ash ,e -16) #xFFFF)
                                                                  (zb-take-u32 bits nbits (logand (ash ,e -8) 255))))
                                                      511))))
           (loop while (< k count) do
             (let ((ofv 0) (ml 0) (ll 0) (offset 0) (ri 4))
               (declare (type u32 ofv ml ll offset ri))
               ;; extra bits: offset (up to 31), then match length (<=16) + literals length (<=16)
               (zb-refill-u32 start ptr bits nbits)
               (setq ofv (value of-e))
               (zb-refill-u32 start ptr bits nbits)
               (setq ml (value ml-e) ll (value ll-e))
               (seq-offset ofv ll offset ri rep1 rep2 rep3)
               (seq-repeat offset ri rep1 rep2 rep3)
               (when (or (= offset 0) (> ll (wrap 32 (- nlit lit-at))) (> ll (wrap ,abits (- out-end out))))
                 (setq ok 0)
                 (return))
               (when (> ll 0)
                 (zs-copy-from-flat out (wrap 32 (+ lit-base lit-at)) ll ,addr-type ,wr8 ,wr16 ,wr32 ,wr64)
                 (setq out (wrap ,abits (+ out ll)) lit-at (wrap 32 (+ lit-at ll))))
               (when (or (> offset (wrap ,abits (- out out-start))) (> ml (wrap ,abits (- out-end out))))
                 (setq ok 0)
                 (return))
               (decomp-copy-match out offset ml ,addr-type ,rd8 ,rd16 ,rd32 ,rd64 ,wr8 ,wr16 ,wr32 ,wr64)
               (setq out (wrap ,abits (+ out ml)) k (wrap 32 (+ k 1)))
               ;; the next states: ll (<=9) + ml (<=9) + of (<=8) = <= 26 bits; none after the last sequence
               (when (< k count)
                 (zb-refill-u32 start ptr bits nbits)
                 (setq ll-e (next *ll-tab* ll-e) ml-e (next *ml-tab* ml-e) of-e (next *of-tab* of-e))))))
         (when (or (/= ptr 0) (/= nbits 0)) (setq ok 0))
         (setq *zs-out* out *zs-lit-at* lit-at *zs-rep1* rep1 *zs-rep2* rep2 *zs-rep3* rep3)
         ok))))

(defmacro zs-u32 (x) `(wrap 32 ,x))
(defmacro zs-u64 (x) x)

(define-zs-seq-runner zs-run-seq-flat u32 zs-u32
  lib-flat-r8 lib-flat-raw-r16 lib-flat-raw-r32 lib-flat-raw-r64
  lib-flat-w8 lib-flat-raw-w16 lib-flat-raw-w32 lib-flat-raw-w64)

(define-zs-seq-runner zs-run-seq-wide u64 zs-u64
  zs-w-r8 zs-w-r16 zs-w-r32 zs-w-r64
  zs-w-w8 zs-w-w16 zs-w-w32 zs-w-w64)

(defun zs-run-sequences (count)
  "the block's COUNT sequences, 1 or more, from the stream that ZB-INIT began -> 1, else 0"
  (declare (type u32 count))
  (let ((ptr *zb-ptr*) (bits *zb-bits*) (nbits (wrap 32 *zb-nbits*)) (start *zb-start*))
    (declare (type u32 ptr nbits start) (type u64 bits))
    (zb-refill-u32 start ptr bits nbits)
    (setq *zs-ll-e* (aref *ll-tab* (logand (zb-take-u32 bits nbits *ll-al*) 511))
          *zs-of-e* (aref *of-tab* (logand (zb-take-u32 bits nbits *of-al*) 511))
          *zs-ml-e* (aref *ml-tab* (logand (zb-take-u32 bits nbits *ml-al*) 511))
          *zb-ptr* ptr *zb-bits* bits *zb-nbits* (if (> nbits 64) (- nbits #x100000000) nbits)) ; negative past the stream's start
    (if (and (/= *zs-out-at* 0) (> count 1) (>= ptr 16) (>= (wrap 64 (- *zs-out-end* *zs-out*)) 64))
        (let ((from (host-mem-span start *zb-len*)) (lit (host-mem-span *zs-lit* (+ zstd-block-max 64))))
          (declare (type u64 from lit))
          (when (and (/= from 0) (/= lit 0))
            (setq count (wrap 32 (- count (zs-spans from
                                                    (wrap 64 (+ *zs-out-at* (- *zs-out* *zs-out-start*)))
                                                    *zs-out-at*
                                                    (wrap 64 (+ *zs-out-at* (- *zs-out-end* *zs-out-start*)))
                                                    (wrap 64 (+ lit *zs-lit-at*)) (wrap 64 (+ lit *zs-nlit*))
                                                    (wrap 32 (- count 1)))))))))
    (if (= *zs-wide* 1) (zs-run-seq-wide count) (zs-run-seq-flat count))))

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
            (when (= ok 1) (setq ok (seq-table (ash modes -6) *ll-tab* *ll-al* 6 9 35 :ll)))
            (when (= ok 1) (setq ok (seq-table (logand (ash modes -4) 3) *of-tab* *of-al* 5 8 31 :of)))
            (when (= ok 1) (setq ok (seq-table (logand (ash modes -2) 3) *ml-tab* *ml-al* 6 9 52 :ml)))
            (when (or (> *zs-in* block-end) (= *zs-error* 1) (= (zb-init *zs-in* (- block-end *zs-in*)) 0)) (setq ok 0))
            (when (= ok 1)
              (setq ok (zs-run-sequences count))))))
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

(defmacro define-xxh64 (name r8 r32 r64)
  `(defun ,name (ea n)
     (declare (type u64 ea) (type u32 n))
     (let ((h 0) (p ea) (end (+ ea n)))
       (declare (type u64 h p end))
       (if (>= n 32)
           (let ((v1 (wrap 64 (+ xxh-p1 xxh-p2))) (v2 xxh-p2) (v3 0) (v4 (wrap 64 (- 0 xxh-p1))))
             (declare (type u64 v1 v2 v3 v4))
             (loop while (<= (wrap 64 (+ p 32)) end) do
               (setq v1 (xxh-round v1 (,r64 p)) v2 (xxh-round v2 (,r64 (wrap 64 (+ p 8))))
                     v3 (xxh-round v3 (,r64 (wrap 64 (+ p 16)))) v4 (xxh-round v4 (,r64 (wrap 64 (+ p 24))))
                     p (wrap 64 (+ p 32))))
             (setq h (wrap 64 (+ (rotl64 v1 1) (rotl64 v2 7) (rotl64 v3 12) (rotl64 v4 18))))
             (setq h (xxh-merge h v1) h (xxh-merge h v2) h (xxh-merge h v3) h (xxh-merge h v4)))
           (setq h xxh-p5))
       (setq h (wrap 64 (+ h n)))
       (loop while (<= (wrap 64 (+ p 8)) end) do
         (setq h (wrap 64 (+ (wrap 64 (* (rotl64 (logxor h (xxh-round 0 (,r64 p))) 27) xxh-p1)) xxh-p4))
               p (wrap 64 (+ p 8))))
       (when (<= (wrap 64 (+ p 4)) end)
         (setq h (wrap 64 (+ (wrap 64 (* (rotl64 (logxor h (wrap 64 (* (,r32 p) xxh-p1))) 23) xxh-p2))
                             xxh-p3))
               p (wrap 64 (+ p 4))))
       (loop while (< p end) do
         (setq h (wrap 64 (* (rotl64 (logxor h (wrap 64 (* (,r8 p) xxh-p5))) 11) xxh-p1)) p (wrap 64 (+ p 1))))
       (setq h (wrap 64 (* (logxor h (ash h -33)) xxh-p2)))
       (setq h (wrap 64 (* (logxor h (ash h -29)) xxh-p3)))
       (logxor h (ash h -32)))))

(define-xxh64 xxh64-flat lib-flat-r8 lib-flat-r32 lib-flat-r64)
(define-xxh64 xxh64-wide zs-w-r8 zs-w-r32 zs-w-r64)
(defmacro span-r8 (p) `(span-read 8 ,p))
(defmacro span-r32 (p) `(span-read 32 ,p))
(defmacro span-r64 (p) `(span-read 64 ,p))
(define-xxh64 xxh64-span span-r8 span-r32 span-r64) ; by the host's own address (core/span.lisp)

(defun xxh64-at (ea n wide)
  "the XXH64 of the N bytes at EA (flat or wide), seed 0 [XXHASH]"
  (declare (type u64 ea) (type u32 n) (type u8 wide))
  (let ((at (if (= wide 1) (host-wmem-span ea n) (host-mem-span ea n))))
    (declare (type u64 at))
    (cond ((/= at 0) (xxh64-span at n)) ((= wide 1) (xxh64-wide ea n)) (t (xxh64-flat ea n)))))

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
    (setq *zs-lit* (stage-alloc (+ zstd-block-max 64)) ; what ZS-SPANS reads and copies past them
          *zs-out-at* (if (= wide 1) (host-wmem-span dst max) (host-mem-span dst max)))
    (let ((r (if (= *zs-lit* 0) zstd-e-space (zstd-frame-at src n))))
      (declare (type (signed-byte 64) r))
      (setq *stage-top* top *zs-lit* 0 *zs-out-at* 0)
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
                                       (if (= *zs-wide* 1)
                                           (decomp-fill-byte *zs-out* b size u64 zs-w-w8 zs-w-w16 zs-w-w32 zs-w-w64)
                                           (decomp-fill-byte (wrap 32 *zs-out*) b size u32
                                                             lib-flat-w8 lib-flat-w16 lib-flat-w32 lib-flat-w64)))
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
