;;;; emit.lisp - static-Lisp SM 5.0/5.1 SHDR/SHEX decoder & DXBC container emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/emit.lisp and src/isa/dxil/emit.lisp:
;;;;  1. Decodes SM 4.0/5.0/5.1 SHDR/SHEX token streams and DXBC containers
;;;;     into a fixed-size DXBC-DECODED struct.
;;;;  2. Emits complete valid Direct3D SM 5.0/5.1 DXBC containers containing
;;;;     RDEF, ISGN, OSGN, SHEX, and STAT chunks with valid DXBC digest.
;;;; All run-time code uses the static subset (fixed-size structs and typed
;;;; arrays, fixed-width integers, no consing, no runtime strings).

(in-package :isa.dxbc)

(defconstant +dxbc-buf-cap+   65536)
(defconstant +dxbc-max-words+ 8192)
(defconstant +dxbc-max-insns+ 512)
(defconstant +dxbc-max-ops+   4096)

;;; ---- MD5-variant DXBC container checksum ([DXBCSPEC]) ----

(declaim (type (simple-array (unsigned-byte 32) (64)) *dxbc-md5-k*))
(defparameter *dxbc-md5-k*
  (make-array 64 :element-type '(unsigned-byte 32) :initial-contents
    '(#xD76AA478 #xE8C7B756 #x242070DB #xC1BDCEEE
      #xF57C0FAF #x4787C62A #xA8304613 #xFD469501
      #x698098D8 #x8B44F7AF #xFFFF5BB1 #x895CD7BE
      #x6B901122 #xFD987193 #xA679438E #x49B40821
      #xF61E2562 #xC040B340 #x265E5A51 #xE9B6C7AA
      #xD62F105D #x02441453 #xD8A1E681 #xE7D3FBC8
      #x21E1CDE6 #xC33707D6 #xF4D50D87 #x455A14ED
      #xA9E3E905 #xFCEFA3F8 #x676F02D9 #x8D2A4C8A
      #xFFFA3942 #x8771F681 #x6D9D6122 #xFDE5380C
      #xA4BEEA44 #x4BDECFA9 #xF6BB4B60 #xBEBFBC70
      #x289B7EC6 #xEAA127FA #xD4EF3085 #x04881D05
      #xD9D4D039 #xE6DB99E5 #x1FA27CF8 #xC4AC5665
      #xF4292244 #x432AFF97 #xAB9423A7 #xFC93A039
      #x655B59C3 #x8F0CCC92 #xFFEFF47D #x85845DD1
      #x6FA87E4F #xFE2CE6E0 #xA3014314 #x4E0811A1
      #xF7537E82 #xBD3AF235 #x2AD7D2BB #xEB86D391)))

(declaim (type (simple-array (unsigned-byte 8) (64)) *dxbc-md5-s*))
(defparameter *dxbc-md5-s*
  (make-array 64 :element-type '(unsigned-byte 8) :initial-contents
    '(7 12 17 22  7 12 17 22  7 12 17 22  7 12 17 22
      5  9 14 20  5  9 14 20  5  9 14 20  5  9 14 20
      4 11 16 23  4 11 16 23  4 11 16 23  4 11 16 23
      6 10 15 21  6 10 15 21  6 10 15 21  6 10 15 21)))

(defstruct (dxbc-md5-ctx (:conc-name md5-))
  (a #x67452301 :type (unsigned-byte 32))
  (b #xEFCDAB89 :type (unsigned-byte 32))
  (c #x98BADCFE :type (unsigned-byte 32))
  (d #x10325476 :type (unsigned-byte 32))
  (w (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (blk (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64))))

(declaim (type dxbc-md5-ctx *dxbc-md5-ctx*))
(defvar *dxbc-md5-ctx* (make-dxbc-md5-ctx))

(defun dxbc-md5-compress (ctx)
  (declare (type dxbc-md5-ctx ctx))
  (dotimes (j 16)
    (let ((b (* j 4)))
      (declare (type (unsigned-byte 8) b))
      (setf (aref (md5-w ctx) j)
            (logior (aref (md5-blk ctx) b)
                    (ash (aref (md5-blk ctx) (+ b 1)) 8)
                    (ash (aref (md5-blk ctx) (+ b 2)) 16)
                    (ash (aref (md5-blk ctx) (+ b 3)) 24)))))
  (let ((a (md5-a ctx))
        (b (md5-b ctx))
        (c (md5-c ctx))
        (d (md5-d ctx)))
    (declare (type (unsigned-byte 32) a b c d))
    (dotimes (i 64)
      (let ((f 0) (g 0))
        (declare (type (unsigned-byte 32) f) (type (unsigned-byte 8) g))
        (cond
          ((< i 16)
           (setq f (logior (logand b c) (logand (wrap 32 (lognot b)) d))
                 g (ldb (byte 8 0) i)))
          ((< i 32)
           (setq f (logior (logand d b) (logand (wrap 32 (lognot d)) c))
                 g (ldb (byte 8 0) (mod (+ (* 5 i) 1) 16))))
          ((< i 48)
           (setq f (logxor b c d)
                 g (ldb (byte 8 0) (mod (+ (* 3 i) 5) 16))))
          (t
           (setq f (logxor c (logior b (wrap 32 (lognot d))))
                 g (ldb (byte 8 0) (mod (* 7 i) 16)))))
        (let* ((sum (wrap 32 (+ f a (aref *dxbc-md5-k* i) (aref (md5-w ctx) g))))
               (rot (rotl 32 sum (aref *dxbc-md5-s* i)))
               (nb (wrap 32 (+ b rot))))
          (declare (type (unsigned-byte 32) sum rot nb))
          (setq a d d c c b b nb))))
    (setf (md5-a ctx) (wrap 32 (+ (md5-a ctx) a))
          (md5-b ctx) (wrap 32 (+ (md5-b ctx) b))
          (md5-c ctx) (wrap 32 (+ (md5-c ctx) c))
          (md5-d ctx) (wrap 32 (+ (md5-d ctx) d))))
  0)

(defun dxbc-write-u32-at (buf off v)
  (declare (type (simple-array (unsigned-byte 8) (65536)) buf)
           (type (unsigned-byte 32) off v))
  (setf (aref buf off)       (ldb (byte 8 0) v)
        (aref buf (+ off 1)) (ldb (byte 8 8) v)
        (aref buf (+ off 2)) (ldb (byte 8 16) v)
        (aref buf (+ off 3)) (ldb (byte 8 24) v))
  0)

(defun dxbc-read-u32-at (buf off)
  (declare (type (simple-array (unsigned-byte 8) (65536)) buf)
           (type (unsigned-byte 32) off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16)
          (ash (aref buf (+ off 3)) 24)))

(defun dxbc-compute-checksum (buf total-len)
  "Compute the 16-byte DXBC MD5-variant digest over BUF[20..total-len) and
   write it into BUF[4..19]. Requires (rem = (total-len - 20) mod 64) >= 56."
  (declare (type (simple-array (unsigned-byte 8) (65536)) buf)
           (type (unsigned-byte 32) total-len))
  (let* ((ctx *dxbc-md5-ctx*)
         (n (wrap 32 (- total-len 20)))
         (rem (mod n 64))
         (full (wrap 32 (- n rem)))
         (off 20))
    (declare (type dxbc-md5-ctx ctx) (type (unsigned-byte 32) n rem full off))
    (setf (md5-a ctx) #x67452301
          (md5-b ctx) #xEFCDAB89
          (md5-c ctx) #x98BADCFE
          (md5-d ctx) #x10325476)
    (loop while (< off (+ 20 full)) do
      (dotimes (i 64)
        (setf (aref (md5-blk ctx) i) (aref buf (+ off i))))
      (dxbc-md5-compress ctx)
      (setq off (wrap 32 (+ off 64))))
    (dotimes (i 64) (setf (aref (md5-blk ctx) i) 0))
    (dotimes (i rem)
      (setf (aref (md5-blk ctx) i) (aref buf (+ 20 full i))))
    (setf (aref (md5-blk ctx) rem) #x80)
    (if (>= rem 56)
        (progn
          (dxbc-md5-compress ctx)
          (dotimes (i 64) (setf (aref (md5-blk ctx) i) 0))
          (let ((b0 (wrap 32 (ash n 3)))
                (b15 (logior (wrap 32 (ash n 1)) 1)))
            (declare (type (unsigned-byte 32) b0 b15))
            (setf (aref (md5-blk ctx) 0)  (ldb (byte 8 0) b0)
                  (aref (md5-blk ctx) 1)  (ldb (byte 8 8) b0)
                  (aref (md5-blk ctx) 2)  (ldb (byte 8 16) b0)
                  (aref (md5-blk ctx) 3)  (ldb (byte 8 24) b0)
                  (aref (md5-blk ctx) 60) (ldb (byte 8 0) b15)
                  (aref (md5-blk ctx) 61) (ldb (byte 8 8) b15)
                  (aref (md5-blk ctx) 62) (ldb (byte 8 16) b15)
                  (aref (md5-blk ctx) 63) (ldb (byte 8 24) b15)))
          (dxbc-md5-compress ctx))
        (let ((b14 (wrap 32 (ash n 3)))
              (b15 (logior (wrap 32 (ash n 1)) 1)))
          (declare (type (unsigned-byte 32) b14 b15))
          (setf (aref (md5-blk ctx) 56) (ldb (byte 8 0) b14)
                (aref (md5-blk ctx) 57) (ldb (byte 8 8) b14)
                (aref (md5-blk ctx) 58) (ldb (byte 8 16) b14)
                (aref (md5-blk ctx) 59) (ldb (byte 8 24) b14)
                (aref (md5-blk ctx) 60) (ldb (byte 8 0) b15)
                (aref (md5-blk ctx) 61) (ldb (byte 8 8) b15)
                (aref (md5-blk ctx) 62) (ldb (byte 8 16) b15)
                (aref (md5-blk ctx) 63) (ldb (byte 8 24) b15))
          (dxbc-md5-compress ctx)))
    (dxbc-write-u32-at buf 4  (md5-a ctx))
    (dxbc-write-u32-at buf 8  (md5-b ctx))
    (dxbc-write-u32-at buf 12 (md5-c ctx))
    (dxbc-write-u32-at buf 16 (md5-d ctx)))
  0)

;;; ---- Static-Lisp SM 5.0/5.1 SHDR/SHEX Token-Stream Decoder ----

(defstruct (dxbc-decoded (:conc-name dxbcd-))
  (version 0 :type (unsigned-byte 32))
  (word-count 0 :type (unsigned-byte 32))
  (insn-count 0 :type (unsigned-byte 32))
  (temp-count 0 :type (unsigned-byte 32))
  (uav-count 0 :type (unsigned-byte 32))
  (alu-count 0 :type (unsigned-byte 32))
  (mem-count 0 :type (unsigned-byte 32))
  (words (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (err 0 :type (unsigned-byte 8))
  (insn-op (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (512)))
  (insn-len (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (insn-flags (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (insn-op-start (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (512)))
  (insn-op-count (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  ;; Decoded operand metadata (up to 4096 operands)
  (op-n 0 :type (unsigned-byte 32))
  (op-reg-type (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (op-reg-idx (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4096)))
  (op-sel-mode (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (op-sel-bits (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (op-mod (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (op-imm0 (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4096)))
  ;; Architectural temp register bank (32-bit scalar slots for core:definsn execution)
  (r (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64))))

(defun dxbc-is-dcl-op (op)
  (declare (type (unsigned-byte 16) op))
  (or (= op +dxbc-op-dcl-cbuffer+)
      (= op +dxbc-op-dcl-input+)
      (= op +dxbc-op-dcl-output+)
      (= op +dxbc-op-dcl-temps+)
      (= op +dxbc-op-dcl-globalflags+)
      (and (>= op #x9B) (<= op #xA2))))

(defun dxbc-decode-operand (words pos limit dec)
  "Decode one SM 5.0/5.1 operand starting at POS in WORDS (< LIMIT).
   Returns the next word index."
  (declare (type (simple-array (unsigned-byte 32) (8192)) words)
           (type (unsigned-byte 32) pos limit)
           (type dxbc-decoded dec))
  (if (>= pos limit)
      limit
      (let* ((tok (aref words pos))
             (num-comp (ldb (byte 2 0) tok))
             (sel-mode (ldb (byte 2 2) tok))
             (sel-bits (ldb (byte 8 4) tok))
             (reg-type (ldb (byte 8 12) tok))
             (dim (ldb (byte 2 20) tok))
             (rep0 (ldb (byte 3 22) tok))
             (rep1 (ldb (byte 3 25) tok))
             (ext (/= (logand tok #x80000000) 0))
             (cur (wrap 32 (+ pos 1)))
             (opmod 0)
             (reg-idx 0)
             (imm0 0))
        (declare (type (unsigned-byte 32) tok cur reg-idx imm0)
                 (type (unsigned-byte 8) num-comp sel-mode sel-bits reg-type dim rep0 rep1 opmod))
        (when ext
          (loop while (and ext (< cur limit)) do
            (let ((etok (aref words cur)))
              (declare (type (unsigned-byte 32) etok))
              (when (= (ldb (byte 6 0) etok) 1)
                (setq opmod (ldb (byte 8 6) etok)))
              (setq ext (/= (logand etok #x80000000) 0))
              (setq cur (wrap 32 (+ cur 1))))))
        ;; Immediate values for IMM32 / IMM64
        (cond
          ((= reg-type +dxbc-reg-imm32+)
           (let ((cnt (if (= num-comp +dxbc-comp-4+) 4 1)))
             (declare (type (unsigned-byte 8) cnt))
             (when (< cur limit) (setq imm0 (aref words cur)))
             (setq cur (wrap 32 (+ cur cnt)))))
          ((= reg-type +dxbc-reg-imm64+)
           (let ((cnt (if (= num-comp +dxbc-comp-4+) 8 2)))
             (declare (type (unsigned-byte 8) cnt))
             (when (< cur limit) (setq imm0 (aref words cur)))
             (setq cur (wrap 32 (+ cur cnt))))))
        ;; Register index dimensions
        (when (>= dim 1)
          (cond
            ((= rep0 +dxbc-idx-imm32+)
             (when (< cur limit)
               (setq reg-idx (aref words cur))
               (setq cur (wrap 32 (+ cur 1)))))
            ((= rep0 +dxbc-idx-imm64+)
             (when (< cur limit) (setq reg-idx (aref words cur)))
             (setq cur (wrap 32 (+ cur 2))))
            ((= rep0 +dxbc-idx-rel+)
             (setq cur (dxbc-decode-operand words cur limit dec)))
            ((= rep0 +dxbc-idx-imm32-rel+)
             (when (< cur limit)
               (setq reg-idx (aref words cur))
               (setq cur (wrap 32 (+ cur 1))))
             (setq cur (dxbc-decode-operand words cur limit dec)))))
        (when (>= dim 2)
          (cond
            ((= rep1 +dxbc-idx-imm32+)
             (setq cur (wrap 32 (+ cur 1))))
            ((= rep1 +dxbc-idx-imm64+)
             (setq cur (wrap 32 (+ cur 2))))
            ((= rep1 +dxbc-idx-rel+)
             (setq cur (dxbc-decode-operand words cur limit dec)))
            ((= rep1 +dxbc-idx-imm32-rel+)
             (setq cur (wrap 32 (+ cur 1)))
             (setq cur (dxbc-decode-operand words cur limit dec)))))
        (when (>= dim 3)
          (let ((rep2 (ldb (byte 3 28) tok)))
            (declare (type (unsigned-byte 8) rep2))
            (when (or (= rep2 +dxbc-idx-imm32+) (= rep2 +dxbc-idx-imm32-rel+))
              (setq cur (wrap 32 (+ cur 1))))))
        (let ((oidx (dxbcd-op-n dec)))
          (declare (type (unsigned-byte 32) oidx))
          (when (< oidx +dxbc-max-ops+)
            (setf (aref (dxbcd-op-reg-type dec) oidx) reg-type
                  (aref (dxbcd-op-reg-idx dec) oidx) reg-idx
                  (aref (dxbcd-op-sel-mode dec) oidx) sel-mode
                  (aref (dxbcd-op-sel-bits dec) oidx) sel-bits
                  (aref (dxbcd-op-mod dec) oidx) opmod
                  (aref (dxbcd-op-imm0 dec) oidx) imm0
                  (dxbcd-op-n dec) (wrap 32 (+ oidx 1)))))
        (if (> cur limit) limit cur))))

(defun dxbc-decode-stream (words nwords dec)
  "Decode an SM 4.0/5.0/5.1 SHDR/SHEX word array WORDS[0..NWORDS) into DEC.
   Returns decoded instruction count (or 0 with err /= 0 on invalid header)."
  (declare (type (simple-array (unsigned-byte 32) (8192)) words)
           (type (unsigned-byte 32) nwords)
           (type dxbc-decoded dec))
  (setf (dxbcd-insn-count dec) 0
        (dxbcd-op-n dec) 0
        (dxbcd-temp-count dec) 0
        (dxbcd-uav-count dec) 0
        (dxbcd-alu-count dec) 0
        (dxbcd-mem-count dec) 0
        (dxbcd-err dec) 0)
  (when (< nwords 2)
    (setf (dxbcd-err dec) 1)
    (return-from dxbc-decode-stream 0))
  (let* ((ver (aref words 0))
         (declared (aref words 1))
         (limit (if (< declared nwords) declared nwords))
         (pos 2))
    (declare (type (unsigned-byte 32) ver declared limit pos))
    (setf (dxbcd-version dec) ver
          (dxbcd-word-count dec) limit)
    (loop while (< pos limit) do
      (let* ((tok (aref words pos))
             (op (dxbc-opcode-of tok))
             (len (dxbc-insn-length-of tok))
             (ext (dxbc-insn-ext-p tok))
             (idx (dxbcd-insn-count dec)))
        (declare (type (unsigned-byte 32) tok idx)
                 (type (unsigned-byte 16) op)
                 (type (unsigned-byte 8) len))
        (when (= len 0)
          (setf (dxbcd-err dec) 2)
          (return))
        (let ((end (wrap 32 (+ pos len))))
          (declare (type (unsigned-byte 32) end))
          (when (> end limit)
            (setf (dxbcd-err dec) 3)
            (return))
          (when (< idx +dxbc-max-insns+)
            (setf (aref (dxbcd-insn-op dec) idx) op
                  (aref (dxbcd-insn-len dec) idx) len
                  (aref (dxbcd-insn-flags dec) idx) (logand tok #x00FFF800)
                  (aref (dxbcd-insn-op-start dec) idx) (ldb (byte 16 0) (dxbcd-op-n dec))))
          (let ((cur (wrap 32 (+ pos 1))))
            (declare (type (unsigned-byte 32) cur))
            (when ext
              (let ((more t))
                (loop while (and more (< cur end)) do
                  (let ((et (aref words cur)))
                    (declare (type (unsigned-byte 32) et))
                    (setq more (/= (logand et #x80000000) 0))
                    (setq cur (wrap 32 (+ cur 1)))))))
            (cond
              ((= op +dxbc-op-dcl-temps+)
               (when (< cur end)
                 (setf (dxbcd-temp-count dec) (aref words cur))))
              ((or (= op +dxbc-op-dcl-uav-structured+) (= op +dxbc-op-dcl-uav-raw+))
               (setf (dxbcd-uav-count dec) (wrap 32 (+ (dxbcd-uav-count dec) 1))))
              ((or (= op +dxbc-op-dcl-globalflags+) (= op +dxbc-op-dcl-thread-group+))
               nil)
              ((= op +dxbc-op-sync+)
               nil)
              (t
               (if (or (= op +dxbc-op-ld-structured+) (= op +dxbc-op-store-structured+)
                       (= op +dxbc-op-ld-raw+) (= op +dxbc-op-store-raw+)
                       (and (>= op #xA9) (<= op #xBD)))
                   (setf (dxbcd-mem-count dec) (wrap 32 (+ (dxbcd-mem-count dec) 1)))
                   (unless (dxbc-is-dcl-op op)
                     (setf (dxbcd-alu-count dec) (wrap 32 (+ (dxbcd-alu-count dec) 1)))))
               (let ((before (dxbcd-op-n dec)))
                 (declare (type (unsigned-byte 32) before))
                 (loop while (< cur end) do
                   (setq cur (dxbc-decode-operand words cur end dec)))
                 (when (< idx +dxbc-max-insns+)
                   (setf (aref (dxbcd-insn-op-count dec) idx)
                         (ldb (byte 8 0) (- (dxbcd-op-n dec) before))))))))
          (when (< idx +dxbc-max-insns+)
            (setf (dxbcd-insn-count dec) (wrap 32 (+ idx 1))))
          (setq pos end))))
    (dxbcd-insn-count dec)))

(defun dxbc-decode-container (buf len dec)
  "Locate the SHDR or SHEX chunk inside DXBC container BUF[0..LEN) and decode
   its token stream into DEC. Returns decoded instruction count (0 on error)."
  (declare (type (simple-array (unsigned-byte 8) (65536)) buf)
           (type (unsigned-byte 32) len)
           (type dxbc-decoded dec))
  (when (< len 32)
    (setf (dxbcd-err dec) 4)
    (return-from dxbc-decode-container 0))
  (when (/= (dxbc-read-u32-at buf 0) +dxbc-magic+)
    (setf (dxbcd-err dec) 5)
    (return-from dxbc-decode-container 0))
  (let ((nchunks (dxbc-read-u32-at buf 28))
        (words (dxbcd-words dec)))
    (declare (type (unsigned-byte 32) nchunks)
             (type (simple-array (unsigned-byte 32) (8192)) words))
    (dotimes (i nchunks)
      (let ((tab-off (wrap 32 (+ 32 (* i 4)))))
        (declare (type (unsigned-byte 32) tab-off))
        (when (<= (+ tab-off 4) len)
          (let ((coff (dxbc-read-u32-at buf tab-off)))
            (declare (type (unsigned-byte 32) coff))
            (when (<= (+ coff 8) len)
              (let ((cc (dxbc-read-u32-at buf coff))
                    (csz (dxbc-read-u32-at buf (+ coff 4))))
                (declare (type (unsigned-byte 32) cc csz))
                (when (and (or (= cc +dxbc-fourcc-shex+) (= cc +dxbc-fourcc-shdr+))
                           (<= (+ coff 8 csz) len))
                  (let ((nw (floor csz 4)))
                    (declare (type (unsigned-byte 32) nw))
                    (when (> nw +dxbc-max-words+)
                      (setq nw +dxbc-max-words+))
                    (dotimes (k nw)
                      (setf (aref words k) (dxbc-read-u32-at buf (+ coff 8 (* k 4)))))
                    (return-from dxbc-decode-container
                      (dxbc-decode-stream words nw dec))))))))))
    (setf (dxbcd-err dec) 6)
    0))

;;; ---- Static-Lisp SM 5.0/5.1 Token-Stream & DXBC Container Emitter ----

;; Value reference encoding for buffered shader values:
;;   bit 31 = 0, bits 30:0 -> temp register index (rN.x)
;;   bit 31 = 1, bits 30:0 -> immediate32 pool index (l(val))
(defconstant +dxbc-vref-imm-bit+ #x80000000)

(defstruct (dxbc-module (:conc-name dxbcm-))
  ;; SM minor version: 0 = cs_5_0, 1 = cs_5_1
  (sm-minor 0 :type (unsigned-byte 8))
  ;; Immediate32 pool
  (imm-n 0 :type (unsigned-byte 32))
  (imm-vals (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  ;; Temp register allocator (r0.x .. rN.x)
  (next-temp 0 :type (unsigned-byte 32))
  ;; Body token stream buffer (excluding declarations)
  (body (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (body-n 0 :type (unsigned-byte 32))
  ;; Full SHEX token stream buffer
  (shex (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (shex-n 0 :type (unsigned-byte 32))
  ;; Final DXBC container buffer
  (out (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (out-len 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 1))
  ;; Statistics & declarations
  (uav-count 0 :type (unsigned-byte 32))
  (insn-count 0 :type (unsigned-byte 32))
  (int-count 0 :type (unsigned-byte 32))
  (flt-count 0 :type (unsigned-byte 32))
  (has-ret 0 :type (unsigned-byte 1))
  (num-threads-x 1 :type (unsigned-byte 32))
  (num-threads-y 1 :type (unsigned-byte 32))
  (num-threads-z 1 :type (unsigned-byte 32)))

(defun dxbc-body-word (m w)
  (declare (type dxbc-module m) (type (unsigned-byte 32) w))
  (let ((i (dxbcm-body-n m)))
    (declare (type (unsigned-byte 32) i))
    (if (< i +dxbc-max-words+)
        (progn
          (setf (aref (dxbcm-body m) i) w)
          (setf (dxbcm-body-n m) (wrap 32 (+ i 1))))
        (setf (dxbcm-overflow m) 1)))
  0)

(defun dxbc-shex-word (m w)
  (declare (type dxbc-module m) (type (unsigned-byte 32) w))
  (let ((i (dxbcm-shex-n m)))
    (declare (type (unsigned-byte 32) i))
    (if (< i +dxbc-max-words+)
        (progn
          (setf (aref (dxbcm-shex m) i) w)
          (setf (dxbcm-shex-n m) (wrap 32 (+ i 1))))
        (setf (dxbcm-overflow m) 1)))
  0)

(defun dxbc-out-byte (m b)
  (declare (type dxbc-module m) (type (unsigned-byte 8) b))
  (let ((i (dxbcm-out-len m)))
    (declare (type (unsigned-byte 32) i))
    (if (< i +dxbc-buf-cap+)
        (progn
          (setf (aref (dxbcm-out m) i) b)
          (setf (dxbcm-out-len m) (wrap 32 (+ i 1))))
        (setf (dxbcm-overflow m) 1)))
  0)

(defun dxbc-out-u32 (m v)
  (declare (type dxbc-module m) (type (unsigned-byte 32) v))
  (dxbc-out-byte m (ldb (byte 8 0) v))
  (dxbc-out-byte m (ldb (byte 8 8) v))
  (dxbc-out-byte m (ldb (byte 8 16) v))
  (dxbc-out-byte m (ldb (byte 8 24) v))
  0)

(defun dxbc-alloc-temp (m)
  (declare (type dxbc-module m))
  (let ((treg (dxbcm-next-temp m)))
    (declare (type (unsigned-byte 32) treg))
    (setf (dxbcm-next-temp m) (wrap 32 (+ treg 1)))
    treg))

(defun dxbc-const-u32 (m val)
  (declare (type dxbc-module m) (type (unsigned-byte 32) val))
  (let ((n (dxbcm-imm-n m)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (when (= (aref (dxbcm-imm-vals m) i) val)
        (return-from dxbc-const-u32 (logior +dxbc-vref-imm-bit+ i))))
    (if (< n 512)
        (progn
          (setf (aref (dxbcm-imm-vals m) n) val
                (dxbcm-imm-n m) (wrap 32 (+ n 1)))
          (logior +dxbc-vref-imm-bit+ n))
        (progn (setf (dxbcm-overflow m) 1) +dxbc-vref-imm-bit+))))

(defun dxbc-const-f32 (m bits)
  (declare (type dxbc-module m) (type (unsigned-byte 32) bits))
  (dxbc-const-u32 m bits))

(defun dxbc-emit-dst-x (m treg)
  "Emit destination operand r<treg>.x (2 dwords)."
  (declare (type dxbc-module m) (type (unsigned-byte 32) treg))
  (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-mask+ +dxbc-mask-x+
                                        +dxbc-reg-temp+ +dxbc-dim-1+ +dxbc-idx-imm32+))
  (dxbc-body-word m treg)
  0)

(defun dxbc-emit-null (m)
  "Emit null destination operand (1 dword)."
  (declare (type dxbc-module m))
  (dxbc-body-word m (dxbc-operand-token +dxbc-comp-0+ +dxbc-sel-mask+ 0 +dxbc-reg-null+ 0 0))
  0)

(defun dxbc-emit-src-vref (m vref &optional (mod 0))
  "Emit source operand for VREF (temp rN.x or imm32 l(val)), with optional opmod.
   Returns dword count emitted (2 or 3)."
  (declare (type dxbc-module m) (type (unsigned-byte 32) vref) (type (unsigned-byte 8) mod))
  (let ((ext (if (/= mod 0) 1 0)))
    (declare (type (unsigned-byte 8) ext))
    (if (/= (logand vref +dxbc-vref-imm-bit+) 0)
        (let ((val (aref (dxbcm-imm-vals m) (logand vref #x7FFFFFFF))))
          (declare (type (unsigned-byte 32) val))
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0
                                                +dxbc-reg-imm32+ 0 0 0 ext))
          (when (/= ext 0) (dxbc-body-word m (dxbc-opmod-token mod)))
          (dxbc-body-word m val)
          (if (/= ext 0) 3 2))
        (progn
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-scalar+ 0
                                                +dxbc-reg-temp+ +dxbc-dim-1+ +dxbc-idx-imm32+ 0 ext))
          (when (/= ext 0) (dxbc-body-word m (dxbc-opmod-token mod)))
          (dxbc-body-word m vref)
          (if (/= ext 0) 3 2)))))

(defun dxbc-vref-len (vref &optional (mod 0))
  (declare (type (unsigned-byte 32) vref) (type (unsigned-byte 8) mod) (ignorable vref))
  (if (/= mod 0) 3 2))

(defun dxbc-emit-op1 (m op a0 &optional (is-flt 0) (mod0 0))
  "Emit 1-dst, 1-src instruction (e.g. not, ineg, bfrev, sqrt). Returns dst vref."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 32) a0) (type (unsigned-byte 8) is-flt mod0))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 3 (dxbc-vref-len a0 mod0))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (dxbc-emit-dst-x m dst)
    (dxbc-emit-src-vref m a0 mod0)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-op2 (m op a0 a1 &optional (is-flt 0) (mod0 0) (mod1 0))
  "Emit 1-dst, 2-src instruction (e.g. iadd, and, add, eq, ieq). Returns dst vref."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 32) a0 a1) (type (unsigned-byte 8) is-flt mod0 mod1))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 3 (dxbc-vref-len a0 mod0) (dxbc-vref-len a1 mod1))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (dxbc-emit-dst-x m dst)
    (dxbc-emit-src-vref m a0 mod0)
    (dxbc-emit-src-vref m a1 mod1)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-op3 (m op a0 a1 a2 &optional (is-flt 0))
  "Emit 1-dst, 3-src instruction (e.g. movc, imad, umad, mad, ubfe, ibfe). Returns dst vref."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 32) a0 a1 a2) (type (unsigned-byte 8) is-flt))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 3 (dxbc-vref-len a0) (dxbc-vref-len a1) (dxbc-vref-len a2))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (dxbc-emit-dst-x m dst)
    (dxbc-emit-src-vref m a0)
    (dxbc-emit-src-vref m a1)
    (dxbc-emit-src-vref m a2)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-op4 (m op a0 a1 a2 a3 &optional (is-flt 0))
  "Emit 1-dst, 4-src instruction (e.g. bfi). Returns dst vref."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 32) a0 a1 a2 a3) (type (unsigned-byte 8) is-flt))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 3 (dxbc-vref-len a0) (dxbc-vref-len a1) (dxbc-vref-len a2) (dxbc-vref-len a3))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (dxbc-emit-dst-x m dst)
    (dxbc-emit-src-vref m a0)
    (dxbc-emit-src-vref m a1)
    (dxbc-emit-src-vref m a2)
    (dxbc-emit-src-vref m a3)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-dual2 (m op slot a0 a1 &optional (is-flt 0))
  "Emit 2-dst, 2-src instruction (imul, umul, udiv), keeping destination SLOT (0 or 1)."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 8) slot is-flt) (type (unsigned-byte 32) a0 a1))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 4 (dxbc-vref-len a0) (dxbc-vref-len a1))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (if (= slot 0)
        (progn (dxbc-emit-dst-x m dst) (dxbc-emit-null m))
        (progn (dxbc-emit-null m) (dxbc-emit-dst-x m dst)))
    (dxbc-emit-src-vref m a0)
    (dxbc-emit-src-vref m a1)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-dual1 (m op slot a0 &optional (is-flt 1))
  "Emit 2-dst, 1-src instruction (sincos), keeping destination SLOT (0=sin, 1=cos)."
  (declare (type dxbc-module m) (type (unsigned-byte 16) op)
           (type (unsigned-byte 8) slot is-flt) (type (unsigned-byte 32) a0))
  (let* ((dst (dxbc-alloc-temp m))
         (len (+ 4 (dxbc-vref-len a0))))
    (declare (type (unsigned-byte 32) dst) (type (unsigned-byte 8) len))
    (dxbc-body-word m (dxbc-opcode-token op len))
    (if (= slot 0)
        (progn (dxbc-emit-dst-x m dst) (dxbc-emit-null m))
        (progn (dxbc-emit-null m) (dxbc-emit-dst-x m dst)))
    (dxbc-emit-src-vref m a0)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    (if (/= is-flt 0)
        (setf (dxbcm-flt-count m) (wrap 32 (+ (dxbcm-flt-count m) 1)))
        (setf (dxbcm-int-count m) (wrap 32 (+ (dxbcm-int-count m) 1))))
    dst))

(defun dxbc-emit-uav-load (m idx)
  "Emit ld_structured rN.x, l(idx), l(0), u0.xxxx (SM 5.0/5.1). Returns dst vref."
  (declare (type dxbc-module m) (type (unsigned-byte 32) idx))
  (setf (dxbcm-uav-count m) 1)
  (let ((dst (dxbc-alloc-temp m))
        (sm51 (/= (dxbcm-sm-minor m) 0)))
    (declare (type (unsigned-byte 32) dst))
    (if sm51
        (progn
          (dxbc-body-word m (dxbc-opcode-token +dxbc-op-ld-structured+ 10))
          (dxbc-emit-dst-x m dst)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
          (dxbc-body-word m idx)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
          (dxbc-body-word m 0)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-swizzle+ +dxbc-swizzle-xxxx+
                                                +dxbc-reg-uav+ +dxbc-dim-2+ +dxbc-idx-imm32+ +dxbc-idx-imm32+))
          (dxbc-body-word m 0)
          (dxbc-body-word m 0))
        (progn
          ;; SM 5.0 ld_structured_indexable(structured_buffer, stride=4)(mixed,mixed,mixed,mixed)
          (dxbc-body-word m (dxbc-opcode-token +dxbc-op-ld-structured+ 11 0 1))
          (dxbc-body-word m #x80002302) ; extop: RESOURCE_DIM (2) structured_buffer(12), stride=4 -> #x80002302
          (dxbc-body-word m #x00199983) ; extop: RESOURCE_RETURN_TYPE (3) mixed,mixed,mixed,mixed
          (dxbc-emit-dst-x m dst)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
          (dxbc-body-word m idx)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
          (dxbc-body-word m 0)
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-swizzle+ +dxbc-swizzle-xxxx+
                                                +dxbc-reg-uav+ +dxbc-dim-1+ +dxbc-idx-imm32+))
          (dxbc-body-word m 0)))
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1)))
    dst))

(defun dxbc-emit-uav-store (m idx val)
  "Emit store_structured u0.x, l(idx), l(0), val."
  (declare (type dxbc-module m) (type (unsigned-byte 32) idx val))
  (setf (dxbcm-uav-count m) 1)
  (let* ((sm51 (/= (dxbcm-sm-minor m) 0))
         (vlen (dxbc-vref-len val))
         (len (+ (if sm51 8 7) vlen)))
    (declare (type (unsigned-byte 8) vlen len))
    (dxbc-body-word m (dxbc-opcode-token +dxbc-op-store-structured+ len))
    (if sm51
        (progn
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-mask+ +dxbc-mask-x+
                                                +dxbc-reg-uav+ +dxbc-dim-2+ +dxbc-idx-imm32+ +dxbc-idx-imm32+))
          (dxbc-body-word m 0)
          (dxbc-body-word m 0))
        (progn
          (dxbc-body-word m (dxbc-operand-token +dxbc-comp-4+ +dxbc-sel-mask+ +dxbc-mask-x+
                                                +dxbc-reg-uav+ +dxbc-dim-1+ +dxbc-idx-imm32+))
          (dxbc-body-word m 0)))
    (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
    (dxbc-body-word m idx)
    (dxbc-body-word m (dxbc-operand-token +dxbc-comp-1+ +dxbc-sel-mask+ 0 +dxbc-reg-imm32+ 0 0))
    (dxbc-body-word m 0)
    (dxbc-emit-src-vref m val)
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1))))
  0)

(defun dxbc-emit-ret (m)
  (declare (type dxbc-module m))
  (when (= (dxbcm-has-ret m) 0)
    (setf (dxbcm-has-ret m) 1)
    (dxbc-body-word m (dxbc-opcode-token +dxbc-op-ret+ 1))
    (setf (dxbcm-insn-count m) (wrap 32 (+ (dxbcm-insn-count m) 1))))
  0)

(defun dxbc-emit-shex (m)
  "Assemble complete SHEX token stream (declarations + body) in M's SHEX buffer."
  (declare (type dxbc-module m))
  (dxbc-emit-ret m)
  (setf (dxbcm-shex-n m) 0)
  (let ((sm51 (/= (dxbcm-sm-minor m) 0))
        (dcls 0))
    (declare (type (unsigned-byte 32) dcls))
    (dxbc-shex-word m (dxbc-version-token +dxbc-prog-cs+ 5 (dxbcm-sm-minor m)))
    (dxbc-shex-word m 0) ; word count placeholder
    ;; dcl_globalFlags refactoringAllowed
    (dxbc-shex-word m (dxbc-opcode-token +dxbc-op-dcl-globalflags+ 1 +dxbc-gf-refactoring+))
    (setq dcls (wrap 32 (+ dcls 1)))
    ;; dcl_uav_structured u0, 4 (if UAV used)
    (when (> (dxbcm-uav-count m) 0)
      (if sm51
          (progn
            (dxbc-shex-word m (dxbc-opcode-token +dxbc-op-dcl-uav-structured+ 7))
            (dxbc-shex-word m #x0031EE46) ; u0[0:0], dim=3 (reg, lo, hi)
            (dxbc-shex-word m 0) (dxbc-shex-word m 0) (dxbc-shex-word m 0)
            (dxbc-shex-word m 4) (dxbc-shex-word m 0))
          (progn
            (dxbc-shex-word m (dxbc-opcode-token +dxbc-op-dcl-uav-structured+ 4))
            (dxbc-shex-word m (dxbc-operand-token 0 0 0 +dxbc-reg-uav+ +dxbc-dim-1+ +dxbc-idx-imm32+))
            (dxbc-shex-word m 0) (dxbc-shex-word m 4)))
      (setq dcls (wrap 32 (+ dcls 1))))
    ;; dcl_temps N
    (when (> (dxbcm-next-temp m) 0)
      (dxbc-shex-word m (dxbc-opcode-token +dxbc-op-dcl-temps+ 2))
      (dxbc-shex-word m (dxbcm-next-temp m))
      (setq dcls (wrap 32 (+ dcls 1))))
    ;; dcl_thread_group x, y, z
    (dxbc-shex-word m (dxbc-opcode-token +dxbc-op-dcl-thread-group+ 4))
    (dxbc-shex-word m (dxbcm-num-threads-x m))
    (dxbc-shex-word m (dxbcm-num-threads-y m))
    (dxbc-shex-word m (dxbcm-num-threads-z m))
    (setq dcls (wrap 32 (+ dcls 1)))
    ;; Copy body words
    (dotimes (i (dxbcm-body-n m))
      (dxbc-shex-word m (aref (dxbcm-body m) i)))
    (setf (aref (dxbcm-shex m) 1) (dxbcm-shex-n m))
    dcls))

(defun dxbc-emit-rdef (m creator-pad)
  "Emit RDEF chunk payload into M's OUT buffer. CREATOR-PAD is extra 4-byte
   padding words in the creator string so container length meets rem=56."
  (declare (type dxbc-module m) (type (unsigned-byte 32) creator-pad))
  (let* ((sm51 (/= (dxbcm-sm-minor m) 0))
         (uav-n (if (> (dxbcm-uav-count m) 0) 1 0))
         (rb-sz (if sm51 40 32))
         (hdr-sz 60) ; 28-byte RDEF header + 32-byte RD11 block
         (rb-off hdr-sz)
         (cb-off (if (> uav-n 0) (+ hdr-sz rb-sz 4) hdr-sz))
         (creator-off (if (> uav-n 0) (+ cb-off 24 40 16 36) hdr-sz))
         ;; Creator string: "xspe" (4 bytes + NUL + padding aligned to 4) = 8 + 4*creator-pad
         (creator-sz (+ 8 (* 4 creator-pad)))
         (rdef-sz (+ creator-off creator-sz)))
    (declare (type (unsigned-byte 32) uav-n rb-sz hdr-sz rb-off cb-off creator-off creator-sz rdef-sz))
    (dxbc-out-u32 m +dxbc-fourcc-rdef+)
    (dxbc-out-u32 m rdef-sz)
    ;; RDEF header (28 bytes)
    (dxbc-out-u32 m uav-n)                            ; ConstBufferCount
    (dxbc-out-u32 m (if (> uav-n 0) cb-off 0))        ; ConstBufferOffset
    (dxbc-out-u32 m uav-n)                            ; ResourceBindingCount
    (dxbc-out-u32 m (if (> uav-n 0) rb-off 0))        ; ResourceBindingOffset
    (dxbc-out-u32 m (if sm51 #x43530501 #x43530500))  ; Target cs_5_0 / cs_5_1
    (dxbc-out-u32 m (if sm51 #x500 #x100))            ; Flags
    (dxbc-out-u32 m creator-off)                      ; CreatorOffset
    ;; RD11 header (32 bytes)
    (dxbc-out-u32 m (if sm51 #x25441313 #x31314452))
    (dxbc-out-u32 m #x3C) (dxbc-out-u32 m #x18)
    (dxbc-out-u32 m (if sm51 #x28 #x20)) (dxbc-out-u32 m #x28)
    (dxbc-out-u32 m #x24) (dxbc-out-u32 m #x0C) (dxbc-out-u32 m 0)
    (when (> uav-n 0)
      (let ((name-off (+ hdr-sz rb-sz)))
        (declare (type (unsigned-byte 32) name-off))
        ;; Resource binding (32 or 40 bytes)
        (dxbc-out-u32 m name-off) ; NameOffset ("u0")
        (dxbc-out-u32 m 6)        ; D3D_SIT_UAV_RWSTRUCTURED
        (dxbc-out-u32 m 6)        ; D3D_RETURN_TYPE_MIXED
        (dxbc-out-u32 m 1)        ; D3D_SRV_DIMENSION_BUFFER
        (dxbc-out-u32 m 4)        ; NumSamples (stride=4)
        (dxbc-out-u32 m 0)        ; BindPoint
        (dxbc-out-u32 m 1)        ; BindCount
        (dxbc-out-u32 m (if sm51 0 1)) ; Flags
        (when sm51
          (dxbc-out-u32 m 0)      ; Space
          (dxbc-out-u32 m 0))     ; RegID
        ;; "u0\0\xAB"
        (dxbc-out-byte m 117) (dxbc-out-byte m 48) (dxbc-out-byte m 0) (dxbc-out-byte m #xAB)
        ;; Constant buffer struct (24 bytes)
        (let ((var-off (+ cb-off 24))
              (var-name-off (+ cb-off 24 40))
              (type-name-off (+ cb-off 24 40 9))
              (type-off (+ cb-off 24 40 16)))
          (declare (type (unsigned-byte 32) var-off var-name-off type-name-off type-off))
          (dxbc-out-u32 m name-off)
          (dxbc-out-u32 m 1)
          (dxbc-out-u32 m var-off)
          (dxbc-out-u32 m 4)
          (dxbc-out-u32 m 0)
          (dxbc-out-u32 m 3) ; D3D_CT_RESOURCE_BIND_INFO
          ;; Variable struct (40 bytes)
          (dxbc-out-u32 m var-name-off)
          (dxbc-out-u32 m 0)
          (dxbc-out-u32 m 4)
          (dxbc-out-u32 m 2) ; D3D_SVF_USED
          (dxbc-out-u32 m type-off)
          (dxbc-out-u32 m 0)
          (dxbc-out-u32 m #xFFFFFFFF) (dxbc-out-u32 m 0)
          (dxbc-out-u32 m #xFFFFFFFF) (dxbc-out-u32 m 0)
          ;; "$Element\0dword\0\xAB\x00" (16 bytes)
          (dxbc-out-byte m 36) (dxbc-out-byte m 69) (dxbc-out-byte m 108) (dxbc-out-byte m 101)
          (dxbc-out-byte m 109) (dxbc-out-byte m 101) (dxbc-out-byte m 110) (dxbc-out-byte m 116)
          (dxbc-out-byte m 0)
          (dxbc-out-byte m 100) (dxbc-out-byte m 119) (dxbc-out-byte m 111) (dxbc-out-byte m 114)
          (dxbc-out-byte m 100) (dxbc-out-byte m 0) (dxbc-out-byte m #xAB)
          ;; Type struct (36 bytes)
          (dxbc-out-u32 m #x00130000) ; SCALAR | UINT
          (dxbc-out-u32 m #x00010001) ; 1x1
          (dotimes (i 6) (dxbc-out-u32 m 0))
          (dxbc-out-u32 m type-name-off))))
    ;; Creator string: "xspe" + spaces + NUL
    (dxbc-out-byte m 120) (dxbc-out-byte m 115) (dxbc-out-byte m 112) (dxbc-out-byte m 101)
    (let ((sp (+ 3 (* 4 creator-pad))))
      (declare (type (unsigned-byte 32) sp))
      (dotimes (i sp) (dxbc-out-byte m 32)))
    (dxbc-out-byte m 0)
    rdef-sz))

(defun dxbc-finish (m)
  "Finalize SM 5.0/5.1 SHEX token stream and emit complete DXBC container
   (RDEF, ISGN, OSGN, SHEX, STAT) with valid digest into M's OUT buffer.
   Returns container byte length, or 0 on overflow."
  (declare (type dxbc-module m))
  (dxbc-emit-shex m)
  (let* ((sm51 (/= (dxbcm-sm-minor m) 0))
         (uav-n (if (> (dxbcm-uav-count m) 0) 1 0))
         (rdef-base (if (> uav-n 0) (+ (if sm51 104 96) 24 40 16 36 8) (+ 60 8)))
         (shex-sz (wrap 32 (* (dxbcm-shex-n m) 4)))
         (stat-sz 148)
         ;; Base total = 52 (hdr+5offs) + (8+rdef-base) + 16(ISGN) + 16(OSGN) + (8+shex-sz) + (8+stat-sz)
         (base-total (+ 52 8 rdef-base 16 16 8 shex-sz 8 stat-sz))
         (rem-base (mod (- base-total 20) 64))
         (pad-bytes (mod (- 56 rem-base) 64))
         (pad-words (floor pad-bytes 4))
         (rdef-sz (+ rdef-base (* 4 pad-words)))
         (off-rdef 52)
         (off-isgn (+ off-rdef 8 rdef-sz))
         (off-osgn (+ off-isgn 16))
         (off-shex (+ off-osgn 16))
         (off-stat (+ off-shex 8 shex-sz))
         (total (+ off-stat 8 stat-sz)))
    (declare (type (unsigned-byte 32) uav-n rdef-base shex-sz stat-sz base-total
                   rem-base pad-bytes pad-words rdef-sz off-rdef off-isgn off-osgn off-shex off-stat total))
    (setf (dxbcm-out-len m) 0)
    ;; DXBC header
    (dxbc-out-u32 m +dxbc-magic+)
    (dotimes (i 4) (dxbc-out-u32 m 0)) ; digest filled after serialization
    (dxbc-out-u32 m 1)
    (dxbc-out-u32 m total)
    (dxbc-out-u32 m 5)
    (dxbc-out-u32 m off-rdef)
    (dxbc-out-u32 m off-isgn)
    (dxbc-out-u32 m off-osgn)
    (dxbc-out-u32 m off-shex)
    (dxbc-out-u32 m off-stat)
    ;; 1. RDEF
    (dxbc-emit-rdef m pad-words)
    ;; 2. ISGN
    (dxbc-out-u32 m +dxbc-fourcc-isgn+)
    (dxbc-out-u32 m 8) (dxbc-out-u32 m 0) (dxbc-out-u32 m 8)
    ;; 3. OSGN
    (dxbc-out-u32 m +dxbc-fourcc-osgn+)
    (dxbc-out-u32 m 8) (dxbc-out-u32 m 0) (dxbc-out-u32 m 8)
    ;; 4. SHEX
    (dxbc-out-u32 m +dxbc-fourcc-shex+)
    (dxbc-out-u32 m shex-sz)
    (dotimes (i (dxbcm-shex-n m))
      (dxbc-out-u32 m (aref (dxbcm-shex m) i)))
    ;; 5. STAT (37 dwords = 148 bytes)
    (dxbc-out-u32 m +dxbc-fourcc-stat+)
    (dxbc-out-u32 m stat-sz)
    (dxbc-out-u32 m (dxbcm-insn-count m))
    (dxbc-out-u32 m (dxbcm-next-temp m))
    (dotimes (i 3) (dxbc-out-u32 m 0))
    (dxbc-out-u32 m 1) ; def / dcl count
    (dxbc-out-u32 m (dxbcm-flt-count m))
    (dxbc-out-u32 m (dxbcm-int-count m))
    (dotimes (i 7) (dxbc-out-u32 m 0))
    (dxbc-out-u32 m 2) ; movc / flow instructions hint
    (dotimes (i 20) (dxbc-out-u32 m 0))
    (dxbc-out-u32 m 1)
    (when (= (dxbcm-overflow m) 0)
      (dxbc-compute-checksum (dxbcm-out m) (dxbcm-out-len m)))
    (if (= (dxbcm-overflow m) 1) 0 (dxbcm-out-len m))))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun dxbc-emit-inst (m op rtype &rest args)
    "Compile-time/eval helper: emit one SM 5.0/5.1 instruction for OP on RTYPE into M.
     ARGS are value references (from DXBC-CONST-* or previous DXBC-EMIT-*).
     Returns the resulting vref."
    (let* ((inst (dxbc-find-inst op))
           (opcode (dxbci-opcode inst))
           (dslot (dxbci-dst-slot inst))
           (dcnt (dxbci-dst-count inst))
           (ty (dxbc-type rtype))
           (is-flt (if (eq (car ty) :float) 1 0))
           (nargs (length args)))
      (cond
        ((= dcnt 2)
         (if (= nargs 1)
             (dxbc-emit-dual1 m opcode dslot (first args) is-flt)
             (dxbc-emit-dual2 m opcode dslot (first args) (second args) is-flt)))
        ((= nargs 1)
         (dxbc-emit-op1 m opcode (first args) is-flt))
        ((= nargs 2)
         (dxbc-emit-op2 m opcode (first args) (second args) is-flt))
        ((= nargs 3)
         (dxbc-emit-op3 m opcode (first args) (second args) (third args) is-flt))
        ((= nargs 4)
         (dxbc-emit-op4 m opcode (first args) (second args) (third args) (fourth args) is-flt))
        (t (error "DXBC-EMIT-INST: unsupported arg count ~D for ~A" nargs (dxbci-name inst))))))

  (defun dxbc-bytes (m)
    "Return the emitted DXBC container as a byte vector (for tests)."
    (let* ((n (dxbc-finish m))
           (v (make-array n :element-type '(unsigned-byte 8))))
      (dotimes (i n v)
        (setf (aref v i) (aref (dxbcm-out m) i))))))
