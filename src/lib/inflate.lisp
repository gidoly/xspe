;;;; inflate.lisp - zlib (RFC 1950) and DEFLATE (RFC 1951) decompression, guest to guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SELF segments are often zlib streams. (zlib-inflate src n dst max)
;;;; unpacks the stream of N bytes at guest SRC into at most MAX bytes at
;;;; guest DST and checks its Adler-32; (inflate ...) does a raw DEFLATE
;;;; stream, as a zip's member is. Both return the bytes written, or
;;;; LDR-E-INFLATE / LDR-E-SPACE. (crc32 ea n) is the check a zip keeps of
;;;; each member.
;;;; The output is its own window: back references read the bytes already
;;;; written to DST.
;;;;
;;;; Huffman codes are canonical (RFC 1951 3.2.2). A table read with the next 11 (distances: 10) bits gives a code's whole
;;;; meaning: its literal, or its base and how many bits the code and its extra bits have together. Longer codes go on bit by
;;;; bit from there.
;;;;
;;;; One text for every host (core/step.lisp), in two loops. INF-SPANS runs where the input and the room are each one piece of
;;;; the host's memory (core/span.lisp) and neither end is near: it fills the bit buffer to 56 bits at once, which three
;;;; literals and a length fit into, and copies a match 16 bytes at a time, more than it has (match.lisp). INF-STEP does one
;;;; symbol and asks before each thing.

(in-package :lib)

;;; ---- shared bulk match copy and RLE fill (reused by gdeflate.lisp and zstd.lisp) --------

(defmacro lib-flat-r8 (a) `(mem-read 8 (wrap 32 ,a)))
(defmacro lib-flat-r16 (a) `(mem-read 16 (wrap 32 ,a) :le))
(defmacro lib-flat-r32 (a) `(mem-read 32 (wrap 32 ,a) :le))
(defmacro lib-flat-r64 (a) `(mem-read 64 (wrap 32 ,a) :le))
(defmacro lib-flat-w8 (a v) `(mem-write 8 (wrap 32 ,a) ,v))
(defmacro lib-flat-w16 (a v) `(mem-write 16 (wrap 32 ,a) ,v :le))
(defmacro lib-flat-w32 (a v) `(mem-write 32 (wrap 32 ,a) ,v :le))
(defmacro lib-flat-w64 (a v) `(mem-write 64 (wrap 32 ,a) ,v :le))

;; Native guest-order flat accesses for raw byte-copy loops (avoids redundant double byte-swap).
(defmacro lib-flat-raw-r16 (a) `(mem-read 16 (wrap 32 ,a)))
(defmacro lib-flat-raw-r32 (a) `(mem-read 32 (wrap 32 ,a)))
(defmacro lib-flat-raw-r64 (a) `(mem-read 64 (wrap 32 ,a)))
(defmacro lib-flat-raw-w16 (a v) `(mem-write 16 (wrap 32 ,a) ,v))
(defmacro lib-flat-raw-w32 (a v) `(mem-write 32 (wrap 32 ,a) ,v))
(defmacro lib-flat-raw-w64 (a v) `(mem-write 64 (wrap 32 ,a) ,v))

(defmacro decomp-fill-byte (dst-ea byte len addr-type wr8 wr16 wr32 wr64)
  "Write LEN copies of BYTE at DST-EA using 64-bit broadcast writes (exact length, zero overrun)."
  (let ((d (gensym "D")) (b (gensym "B")) (n (gensym "N")) (w (gensym "W")) (i (gensym "I"))
        (abits (if (eq addr-type 'u64) 64 32)))
    `(let* ((,d ,dst-ea) (,b ,byte) (,n ,len)
            (,w (wrap 64 (* (the u64 ,b) #x0101010101010101))))
       (declare (type ,addr-type ,d) (type u8 ,b) (type u32 ,n) (type u64 ,w))
       (cond
         ((>= ,n 8)
          (let ((,i 0))
            (declare (type u32 ,i))
            (loop while (<= (wrap 32 (+ ,i 32)) ,n) do
              (,wr64 (wrap ,abits (+ ,d ,i)) ,w)
              (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 8)))) ,w)
              (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 16)))) ,w)
              (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 24)))) ,w)
              (setq ,i (wrap 32 (+ ,i 32))))
            (loop while (<= (wrap 32 (+ ,i 8)) ,n) do
              (,wr64 (wrap ,abits (+ ,d ,i)) ,w)
              (setq ,i (wrap 32 (+ ,i 8))))
            (when (< ,i ,n)
              (,wr64 (wrap ,abits (+ ,d (wrap 32 (- ,n 8)))) ,w))))
         ((>= ,n 4)
          (let ((w32 (ldb (byte 32 0) ,w)))
            (declare (type u32 w32))
            (,wr32 ,d w32)
            (,wr32 (wrap ,abits (+ ,d (wrap 32 (- ,n 4)))) w32)))
         ((>= ,n 2)
          (,wr16 ,d (ldb (byte 16 0) ,w))
          (,wr8 (wrap ,abits (+ ,d (wrap 32 (- ,n 1)))) ,b))
         ((> ,n 0)
          (,wr8 ,d ,b))))))

(defmacro decomp-copy-match (dst-ea off len addr-type rd8 rd16 rd32 rd64 wr8 wr16 wr32 wr64)
  "Copy LEN bytes from DST-EA - OFF to DST-EA with exact overlap semantics (zero overrun past LEN)."
  (let ((d (gensym "D")) (o (gensym "O")) (n (gensym "N")) (i (gensym "I"))
        (s (gensym "S")) (step (gensym "STEP")) (chunk (gensym "CHUNK")) (k (gensym "K"))
        (abits (if (eq addr-type 'u64) 64 32))
        (flat-p (eq addr-type 'u32)))
    `(let ((,d ,dst-ea) (,o ,off) (,n ,len))
       (declare (type ,addr-type ,d) (type u32 ,o ,n))
       (cond
         ,@(when flat-p
             `(((and (>= ,o ,n) (>= ,n 32))
                (host-mem-move ,d (wrap 32 (- ,d ,o)) ,n))))
         ((>= ,o 8)
          (let ((,s (wrap ,abits (- ,d ,o))))
            (declare (type ,addr-type ,s))
            (cond
              ((<= ,n 15)
               (cond
                 ((>= ,n 8)
                  (let ((tail (wrap 32 (- ,n 8))))
                    (declare (type u32 tail))
                    (,wr64 ,d (,rd64 ,s))
                    (,wr64 (wrap ,abits (+ ,d tail)) (,rd64 (wrap ,abits (+ ,s tail))))))
                 ((>= ,n 4)
                  (let ((tail (wrap 32 (- ,n 4))))
                    (declare (type u32 tail))
                    (,wr32 ,d (,rd32 ,s))
                    (,wr32 (wrap ,abits (+ ,d tail)) (,rd32 (wrap ,abits (+ ,s tail))))))
                 ((>= ,n 2)
                  (,wr16 ,d (,rd16 ,s))
                  (let ((tail (wrap 32 (- ,n 1))))
                    (declare (type u32 tail))
                    (,wr8 (wrap ,abits (+ ,d tail)) (,rd8 (wrap ,abits (+ ,s tail))))))
                 ((> ,n 0)
                  (,wr8 ,d (,rd8 ,s)))))
              ((and (>= ,o ,n) (<= ,n 31))
               (let ((t16 (wrap 32 (- ,n 16))) (t8 (wrap 32 (- ,n 8))))
                 (declare (type u32 t16 t8))
                 (,wr64 ,d (,rd64 ,s))
                 (,wr64 (wrap ,abits (+ ,d 8)) (,rd64 (wrap ,abits (+ ,s 8))))
                 (,wr64 (wrap ,abits (+ ,d t16)) (,rd64 (wrap ,abits (+ ,s t16))))
                 (,wr64 (wrap ,abits (+ ,d t8)) (,rd64 (wrap ,abits (+ ,s t8))))))
              (t
               (let ((,i 0))
                 (declare (type u32 ,i))
                 (when (>= ,o 32)
                   (loop while (<= (wrap 32 (+ ,i 32)) ,n) do
                     (,wr64 (wrap ,abits (+ ,d ,i)) (,rd64 (wrap ,abits (+ ,s ,i))))
                     (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 8)))) (,rd64 (wrap ,abits (+ ,s (wrap 32 (+ ,i 8))))))
                     (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 16)))) (,rd64 (wrap ,abits (+ ,s (wrap 32 (+ ,i 16))))))
                     (,wr64 (wrap ,abits (+ ,d (wrap 32 (+ ,i 24)))) (,rd64 (wrap ,abits (+ ,s (wrap 32 (+ ,i 24))))))
                     (setq ,i (wrap 32 (+ ,i 32)))))
                 (loop while (<= (wrap 32 (+ ,i 8)) ,n) do
                   (,wr64 (wrap ,abits (+ ,d ,i)) (,rd64 (wrap ,abits (+ ,s ,i))))
                   (setq ,i (wrap 32 (+ ,i 8))))
                 ;; Safe overlapping-end 8-byte tail: n >= 16 and i > n - 8 >= n - o, so s + n - 8 < d + i.
                 (when (< ,i ,n)
                   (let ((tail (wrap 32 (- ,n 8))))
                     (declare (type u32 tail))
                     (,wr64 (wrap ,abits (+ ,d tail)) (,rd64 (wrap ,abits (+ ,s tail)))))))))))
         ((= ,o 1)
          (decomp-fill-byte ,d (,rd8 (wrap ,abits (- ,d 1))) ,n ,addr-type ,wr8 ,wr16 ,wr32 ,wr64))
         ((= ,o 2)
          (let* ((h (,rd16 (wrap ,abits (- ,d 2))))
                 (w (wrap 64 (* (the u64 h) #x0001000100010001)))
                 (,i 0))
            (declare (type u16 h) (type u64 w) (type u32 ,i))
            (loop while (<= (wrap 32 (+ ,i 8)) ,n) do
              (,wr64 (wrap ,abits (+ ,d ,i)) w)
              (setq ,i (wrap 32 (+ ,i 8))))
            (when (<= (wrap 32 (+ ,i 4)) ,n)
              (,wr32 (wrap ,abits (+ ,d ,i)) (ldb (byte 32 0) w))
              (setq ,i (wrap 32 (+ ,i 4))))
            (when (<= (wrap 32 (+ ,i 2)) ,n)
              (,wr16 (wrap ,abits (+ ,d ,i)) h)
              (setq ,i (wrap 32 (+ ,i 2))))
            (when (< ,i ,n)
              (,wr8 (wrap ,abits (+ ,d ,i)) (,rd8 (wrap ,abits (- ,d 2)))))))
         ((= ,o 4)
          (let* ((v (,rd32 (wrap ,abits (- ,d 4))))
                 (w (wrap 64 (* (the u64 v) #x0000000100000001)))
                 (,i 0))
            (declare (type u32 v ,i) (type u64 w))
            (loop while (<= (wrap 32 (+ ,i 8)) ,n) do
              (,wr64 (wrap ,abits (+ ,d ,i)) w)
              (setq ,i (wrap 32 (+ ,i 8))))
            (when (<= (wrap 32 (+ ,i 4)) ,n)
              (,wr32 (wrap ,abits (+ ,d ,i)) v)
              (setq ,i (wrap 32 (+ ,i 4))))
            (when (<= (wrap 32 (+ ,i 2)) ,n)
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr16 p (,rd16 (wrap ,abits (- p 4)))))
              (setq ,i (wrap 32 (+ ,i 2))))
            (when (< ,i ,n)
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr8 p (,rd8 (wrap ,abits (- p 4))))))))
         (t
          (let ((,step ,o) (,i 0))
            (declare (type u32 ,step ,i))
            (loop while (and (< ,i ,n) (< ,step 8)) do
              (let ((,chunk (min ,step (wrap 32 (- ,n ,i)))) (,k 0))
                (declare (type u32 ,chunk ,k))
                (loop while (< ,k ,chunk) do
                  (let ((p (wrap ,abits (+ ,d (wrap 32 (+ ,i ,k))))))
                    (declare (type ,addr-type p))
                    (,wr8 p (,rd8 (wrap ,abits (- p ,step)))))
                  (setq ,k (wrap 32 (+ ,k 1))))
                (setq ,i (wrap 32 (+ ,i ,chunk)) ,step (wrap 32 (ash ,step 1)))))
            (loop while (<= (wrap 32 (+ ,i 8)) ,n) do
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr64 p (,rd64 (wrap ,abits (- p ,step)))))
              (setq ,i (wrap 32 (+ ,i 8))))
            (when (<= (wrap 32 (+ ,i 4)) ,n)
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr32 p (,rd32 (wrap ,abits (- p ,step)))))
              (setq ,i (wrap 32 (+ ,i 4))))
            (when (<= (wrap 32 (+ ,i 2)) ,n)
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr16 p (,rd16 (wrap ,abits (- p ,step)))))
              (setq ,i (wrap 32 (+ ,i 2))))
            (when (< ,i ,n)
              (let ((p (wrap ,abits (+ ,d ,i))))
                (declare (type ,addr-type p))
                (,wr8 p (,rd8 (wrap ,abits (- p ,step))))))))))))

(defmacro decomp-copy-match-flat (dst-ea off len)
  `(decomp-copy-match ,dst-ea ,off ,len u32
                      lib-flat-r8 lib-flat-raw-r16 lib-flat-raw-r32 lib-flat-raw-r64
                      lib-flat-w8 lib-flat-raw-w16 lib-flat-raw-w32 lib-flat-raw-w64))

;;; ---- the bit reader ---------------------------------------------------------------------

(declaim (type u32 *inf-in* *inf-in-start* *inf-in-end* *inf-out* *inf-out-start* *inf-out-end* *inf-stored-rem*)
         (type u64 *inf-bits*) (type (unsigned-byte 7) *inf-nbits*)
         (type (unsigned-byte 1) *inf-error*)
         (type u8 *inf-state* *inf-final*))
(defparameter *inf-in* 0)          ; next input byte
(defparameter *inf-in-start* 0)    ; input span base (for native span kernel)
(defparameter *inf-in-end* 0)
(defparameter *inf-out* 0)         ; next output byte
(defparameter *inf-out-start* 0)
(defparameter *inf-out-end* 0)
(defparameter *inf-bits* 0)        ; bits not consumed yet, the next one lowest (upper bits always 0)
(defparameter *inf-nbits* 0)       ; exact count of real bits in *INF-BITS* (0..64)
(defparameter *inf-error* 0)       ; set by a read past the end
(defparameter *inf-state* 0)       ; streaming inflate state: 0 head, 1 stored-hdr, 2 dyn-hdr, 3 codes, 4 stored-body, 5 done
(defparameter *inf-final* 0)       ; 1 when the current streaming block is the last
(defparameter *inf-stored-rem* 0)  ; bytes left in the current streaming stored block
;; streaming inflate pump results (negative values are FMT-E-* errors)
(defconstant inf-done 0)
(defconstant inf-more 1)
(defconstant inf-flush 2)
;; the host's addresses of the input's and the room's first byte (core/span.lisp), 0 where either is not one piece
(declaim (type u64 *inf-in-at* *inf-out-at*))
(defparameter *inf-in-at* 0)
(defparameter *inf-out-at* 0)

(defmacro inf-refill-vars (bits nbits in in-end)
  "Refill 64-bit LSB-first bit buffer to >32 bits when input remains (32-bit batch load on fast path)."
  `(when (<= ,nbits 32)
     (if (<= 4 (wrap 32 (- ,in-end ,in)))
         (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 32 ,in :le)) ,nbits)))
               ,in (wrap 32 (+ ,in 4))
               ,nbits (wrap 7 (+ ,nbits 32)))
         (loop while (and (<= ,nbits 56) (< ,in ,in-end)) do
           (setq ,bits (logior ,bits (wrap 64 (ash (the u64 (mem-read 8 ,in)) ,nbits)))
                 ,in (wrap 32 (+ ,in 1))
                 ,nbits (wrap 7 (+ ,nbits 8)))))))

(defun inf-align-byte ()
  "Rewind whole unread bytes buffered in *INF-BITS* and discard partial-byte padding."
  (setq *inf-in* (- *inf-in* (ash *inf-nbits* -3))
        *inf-bits* 0
        *inf-nbits* 0)
  nil)

(defun inf-bits (n)
  "the next N bits of the stream (N <= 16), the first one lowest"
  (declare (type (unsigned-byte 5) n))
  (when (< *inf-nbits* n)
    (inf-refill-vars *inf-bits* *inf-nbits* *inf-in* *inf-in-end*))
  (if (< *inf-nbits* n)
      (progn (setq *inf-error* 1) 0)
      (let ((v (wrap 32 (ldb (byte n 0) *inf-bits*))))
        (declare (type u32 v))
        (setq *inf-bits* (ash *inf-bits* (- n))
              *inf-nbits* (- *inf-nbits* n))
        v)))

;;; ---- Huffman tables -------------------------------------------------------------------------

(defconstant inf-max-bits 15)
(defconstant inf-lfast-bits 11)
(defconstant inf-dfast-bits 10)

(defmacro make-inf-rev10 ()
  `(make-array 1024 :element-type '(unsigned-byte 16)
               :initial-contents
               ',(loop for x below 1024 collect
                   (let ((r 0))
                     (dotimes (b 10 r)
                       (when (logbitp b x) (setq r (logior r (ash 1 (- 9 b))))))))))

(defmacro make-inf-rev11 ()
  `(make-array 2048 :element-type '(unsigned-byte 16)
               :initial-contents
               ',(loop for x below 2048 collect
                   (let ((r 0))
                     (dotimes (b 11 r)
                       (when (logbitp b x) (setq r (logior r (ash 1 (- 10 b))))))))))

;; counts of codes per length (index 0..15), symbols in code order, and the tables read with the next bits, whose
;; entries are, the lowest bit first:
;;   8 bits  how many the code and its extra bits have together
;;   8 bits  how many the code has
;;   the literal, or what the length or the distance begins at
;;   bit 30  the end of the block (no distance has it: the farthest begins at 24577)
;;   bit 31  a literal
;; 0: no code, or a longer one
(declaim (type (simple-array (unsigned-byte 16) (16)) *inf-lcount* *inf-dcount*)
         (type (simple-array (unsigned-byte 16) (288)) *inf-lsym*)
         (type (simple-array (unsigned-byte 16) (32)) *inf-dsym*)
         (type (simple-array (unsigned-byte 16) (16)) *inf-offs*)
         (type (simple-array (unsigned-byte 8) (335)) *inf-lengths*)
         (type (simple-array (unsigned-byte 16) (1024)) *inf-rev10*)
         (type (simple-array (unsigned-byte 16) (2048)) *inf-rev11*)
         (type (simple-array (unsigned-byte 32) (1024)) *inf-dfast*)
         (type (simple-array (unsigned-byte 32) (2048)) *inf-lfast*)
         (type u32 *inf-lnext* *inf-dnext*))
(defparameter *inf-lcount* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *inf-dcount* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *inf-lsym* (make-array 288 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *inf-dsym* (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *inf-offs* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0))
;; a dynamic block reads its code lengths after the code length code's 19: up to 286
;; literal/length and 30 distance lengths, 19 + 286 + 30 in all
(defparameter *inf-lengths* (make-array 335 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *inf-rev10* (make-inf-rev10))
(defparameter *inf-rev11* (make-inf-rev11))
(defparameter *inf-lfast* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *inf-dfast* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
;; where the codes longer than the table's begin: the first one * 2^16 + how many symbols come before it
(defparameter *inf-lnext* 0)
(defparameter *inf-dnext* 0)

;;; ---- the tables of RFC 1951 3.2.5 -------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 16) (29)) *inf-len-base* *inf-len-extra*)
         (type (simple-array (unsigned-byte 16) (30)) *inf-dist-base* *inf-dist-extra*)
         (type (simple-array (unsigned-byte 32) (288)) *inf-lmeans*)
         (type (simple-array (unsigned-byte 32) (32)) *inf-dmeans*)
         (type (simple-array (unsigned-byte 8) (19)) *inf-clen-order*))
(defmacro define-inf-symbols (base extra means before bases extras)
  "BASE and EXTRA: what each length or distance symbol begins at, and how many extra bits follow it (RFC 1951 3.2.5). MEANS:
what each symbol means, as a table's entry with no bits of the code counted yet: BEFORE, those of the lists, and two that no
stream may have, 0"
  (flet ((table (bits contents)
           `(make-array ,(length contents) :element-type '(unsigned-byte ,bits) :initial-contents ',contents)))
    `(progn (defparameter ,base ,(table 16 bases))
            (defparameter ,extra ,(table 16 extras))
            (defparameter ,means
              ,(table 32 (append (eval before) (loop for b in bases for x in extras collect (logior (ash b 16) x)) '(0 0)))))))
(define-inf-symbols *inf-len-base* *inf-len-extra* *inf-lmeans*
  (append (loop for lit below 256 collect (logior (ash 1 31) (ash lit 16))) (list (ash 1 30)))
  (3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
  (0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(define-inf-symbols *inf-dist-base* *inf-dist-extra* *inf-dmeans*
  '()
  (1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577)
  (0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))
;; the order in which code length code lengths are sent
(defparameter *inf-clen-order*
  (make-array 19 :element-type '(unsigned-byte 8)
                 :initial-contents '(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15)))

;; (inf-build count sym fast fbits next means from n): build the canonical code of the N code lengths at *inf-lengths* + FROM
;; into COUNT, SYM, FAST (the codes of up to FBITS bits) and NEXT (where the longer ones begin) -> T, or NIL
(defmacro inf-build (count sym fast fbits next means from n)
  `(let ((left 1))
     (declare (type (signed-byte 32) left))
     (dotimes (len 16) (setf (aref ,count len) 0))
     (dotimes (s ,n)
       (let ((l (logand (aref *inf-lengths* (wrap 32 (+ ,from s))) 15)))
         (declare (type u32 l))
         (setf (aref ,count l) (wrap 16 (+ (aref ,count l) 1)))))
     (setf (aref *inf-offs* 1) 0)
     (loop for len from 1 below inf-max-bits do
       (setf (aref *inf-offs* (wrap 32 (+ len 1)))
             (wrap 16 (+ (aref *inf-offs* len) (aref ,count len)))))
     (dotimes (s ,n)
       (let ((l (logand (aref *inf-lengths* (wrap 32 (+ ,from s))) 15)))
         (declare (type u32 l))
         (when (/= l 0)
           (let ((off (aref *inf-offs* l)))
             (declare (type u32 off))
             (setf (aref ,sym off) (wrap 16 s)
                   (aref *inf-offs* l) (wrap 16 (+ off 1)))))))
     (loop for len from 1 to inf-max-bits do
       (setq left (- (* 2 left) (aref ,count len))))
     (if (< left 0)
         nil
         ;; the table for codes of up to LEN bits is the one for LEN - 1 twice, and the codes of LEN bits
         (let ((size 1) (code 0) (idx 0))
           (declare (type u32 size code idx))
           (setf (aref ,fast 0) 0)
           (loop for len from 1 to ,fbits do
             (dotimes (j size) (setf (aref ,fast (wrap 32 (+ size j))) (aref ,fast j)))
             (setq size (wrap 32 (* size 2)))
             (dotimes (k (aref ,count len))
               (let ((means (aref ,means (aref ,sym idx))))
                 (declare (type u32 means))
                 (setf (aref ,fast (ash (aref *inf-rev11* code) (- (wrap 32 (- 11 len)))))
                       (if (= means 0) 0 (wrap 32 (+ means (* len 257))))))
               (setq code (wrap 32 (+ code 1)) idx (wrap 32 (+ idx 1))))
             (setq code (wrap 32 (ash code 1))))
           (setq ,next (wrap 32 (logior (ash code 16) idx)))
           t))))

;; Fast 7-bit (128-entry) code-length tree builder for inf-dynamic (RFC 1951 §3.2.7: max clen len = 7)
(defun inf-build-clen (n)
  (declare (type (unsigned-byte 16) n))
  (let ((left 1))
    (declare (type (signed-byte 32) left))
    (dotimes (len 8) (setf (aref *inf-lcount* len) 0))
    (dotimes (s n)
      (let ((l (logand (aref *inf-lengths* s) 7)))
        (declare (type u32 l))
        (setf (aref *inf-lcount* l) (wrap 16 (+ (aref *inf-lcount* l) 1)))))
    (setf (aref *inf-offs* 1) 0)
    (loop for len from 1 below 7 do
      (setf (aref *inf-offs* (wrap 32 (+ len 1)))
            (wrap 16 (+ (aref *inf-offs* len) (aref *inf-lcount* len)))))
    (dotimes (s n)
      (let ((l (logand (aref *inf-lengths* s) 7)))
        (declare (type u32 l))
        (when (/= l 0)
          (let ((off (aref *inf-offs* l)))
            (declare (type u32 off))
            (setf (aref *inf-lsym* off) (wrap 16 s)
                  (aref *inf-offs* l) (wrap 16 (+ off 1)))))))
    (loop for len from 1 to 7 do
      (setq left (- (* 2 left) (aref *inf-lcount* len))))
    (if (< left 0)
        nil
        (let ((code 0) (idx 0))
          (declare (type u32 code idx))
          (when (> left 0)
            (dotimes (j 128) (setf (aref *inf-lfast* j) 0)))
          (loop for len from 1 to 7 do
            (let ((cnt (aref *inf-lcount* len)) (step (ash 1 len)) (rshift (wrap 32 (- 11 len))))
              (declare (type u32 cnt step rshift))
              (dotimes (k cnt)
                (let* ((s (aref *inf-lsym* idx))
                       (entry (logior (ash s 4) len))
                       (j (ash (aref *inf-rev11* (logand code 2047)) (- rshift))))
                  (declare (type u32 s entry j))
                  (loop while (< j 128) do
                    (setf (aref *inf-lfast* j) (wrap 16 entry))
                    (setq j (wrap 32 (+ j step)))))
                (setq code (wrap 32 (+ code 1)) idx (wrap 32 (+ idx 1))))
              (setq code (ash code 1))))
          t))))

(defun inf-decode-clen ()
  (inf-refill-vars *inf-bits* *inf-nbits* *inf-in* *inf-in-end*)
  (let ((e (aref *inf-lfast* (logand (wrap 32 *inf-bits*) 127))))
    (declare (type u32 e))
    (if (= e 0)
        -1
        (let ((clen (logand e 15)))
          (declare (type u32 clen))
          (if (< *inf-nbits* clen)
              (progn (setq *inf-error* 1) -1)
              (progn
                (setq *inf-bits* (ash *inf-bits* (- clen))
                      *inf-nbits* (- *inf-nbits* clen))
                (the (signed-byte 32) (ash e -4))))))))

(defun inf-build-lit (n)
  (declare (type (unsigned-byte 16) n))
  (inf-build *inf-lcount* *inf-lsym* *inf-lfast* inf-lfast-bits *inf-lnext* *inf-lmeans* 0 n))

(defun inf-build-dist (from n)
  (declare (type (unsigned-byte 16) from n))
  (inf-build *inf-dcount* *inf-dsym* *inf-dfast* inf-dfast-bits *inf-dnext* *inf-dmeans* from n))

(defmacro inf-longer (bits count sym next means fbits)
  "the entry of a code of more than FBITS bits that BITS begin with, or 0 for none: the canonical code, a bit at a time"
  `(let* ((rest ,bits) (code (ash (aref *inf-rev11* (logand rest 2047)) (- (- 11 ,fbits)))) (index (logand ,next #xFFFF))
          (first (ash ,next -16)) (e 0))
     (declare (type u64 rest) (type u32 code index first e))
     (loop for len from (+ ,fbits 1) to inf-max-bits do
       (let ((cn (aref ,count len)))
         (declare (type u32 cn))
         (setq code (wrap 32 (logior (ash code 1) (logand (ash rest (- (wrap 6 (- len 1)))) 1))))
         (when (< (wrap 32 (- code first)) cn)
           (let ((means (aref ,means (aref ,sym (wrap 32 (+ index (- code first)))))))
             (declare (type u32 means))
             (setq e (if (= means 0) 0 (wrap 32 (+ means (* len 257))))))
           (return))
         (setq index (wrap 32 (+ index cn)) first (wrap 32 (ash (+ first cn) 1)))))
     e))

(defun inf-longer-lit (bits) (declare (type u64 bits)) (inf-longer bits *inf-lcount* *inf-lsym* *inf-lnext* *inf-lmeans* inf-lfast-bits))
(defun inf-longer-dist (bits) (declare (type u64 bits)) (inf-longer bits *inf-dcount* *inf-dsym* *inf-dnext* *inf-dmeans* inf-dfast-bits))

(defmacro inf-lit-entry (bits) `(aref *inf-lfast* (logand (wrap 32 ,bits) 2047)))
(defmacro inf-dist-entry (bits) `(aref *inf-dfast* (logand (wrap 32 ,bits) 1023)))
;; an entry's: a literal, what a length or a distance is with its extra bits, and BITS and NBITS without all of it
(defmacro inf-lit-p (e) `(>= ,e (ash 1 31)))
(defmacro inf-value (e bits)
  `(wrap 32 (+ (logand (ash ,e -16) #x7FFF) (ldb (byte 32 (logand (ash ,e -8) 15)) (ldb (byte (logand ,e 31) 0) ,bits)))))
(defmacro inf-drop (e bits nbits) `(setq ,bits (ash ,bits (- (logand ,e 31))) ,nbits (wrap 32 (- ,nbits (logand ,e 31)))))

;;; ---- blocks ------------------------------------------------------------------------------------

(defun inf-put (b)
  (declare (type u8 b))
  (if (< *inf-out* *inf-out-end*)
      (progn (mem-write 8 *inf-out* b) (setq *inf-out* (+ *inf-out* 1)) t)
      nil))

(defun inf-stored ()
  "a stored block -> 0, or an error"
  (inf-align-byte)
  (if (> 4 (- *inf-in-end* *inf-in*))
      fmt-e-inflate
      (let ((len (le16 *inf-in*)) (nlen (le16 (+ *inf-in* 2))))
        (declare (type u32 len nlen))
        (setq *inf-in* (+ *inf-in* 4))
        (cond ((/= (logxor len nlen) #xFFFF) fmt-e-inflate)
              ((> len (- *inf-in-end* *inf-in*)) fmt-e-inflate)
              ((> len (- *inf-out-end* *inf-out*)) fmt-e-space)
              (t (guest-move *inf-out* *inf-in* len)
                 (setq *inf-out* (+ *inf-out* len) *inf-in* (+ *inf-in* len))
                 0)))))

(define-kernel inf-spans (in in-end out out-start out-end)
  "the symbols of a Huffman block, from the host's address IN to OUT, as long as neither end is near; *INF-IN* and *INF-OUT*
   go on by what was read and written -> 1 at the block's end, 2 for a stream that is damaged, else 0"
  (declare (type u64 in in-end out out-start out-end))
  ;; the count that BITS holds is the low 6 bits of NBITS here: an entry is subtracted whole
  (let ((from in) (to out) (in-safe (wrap 64 (- in-end 32))) (out-safe (wrap 64 (- out-end 320)))
        (bits *inf-bits*) (nbits *inf-nbits*) (e 0) (status 0))
    (declare (type u64 from to in-safe out-safe bits) (type u32 nbits e status))
    (macrolet ((fill-bits ()            ; to 56 bits or more: what is in BITS above NBITS already are the same bits
                 `(setq bits (logior bits (wrap 64 (ash (span-read 64 in) (logand nbits 63))))
                        in (wrap 64 (+ in (ash (logxor (logand nbits 63) 63) -3)))
                        nbits (logior nbits 56)))
               (drop-bits () `(setq bits (ldb (byte 64 (logand e 63)) bits) nbits (wrap 32 (- nbits e))))
               (put-lit (at) `(progn (span-write 8 (wrap 64 (+ out ,at)) (wrap 8 (ash e -16))) (drop-bits))))
      (when (<= in in-safe) (fill-bits) (setq e (inf-lit-entry bits)))
      (loop while (and (<= in in-safe) (<= out out-safe)) do
        ;; E is the next code's entry: BITS has 11 bits at the end of each round, so that this read need not wait for the
        ;; ones that come in here
        (fill-bits)
        (when (inf-lit-p e)
          (put-lit 0)
          (setq e (inf-lit-entry bits))
          (if (not (inf-lit-p e))
              (setq out (wrap 64 (+ out 1)))
              (progn
                (put-lit 1)
                (setq e (inf-lit-entry bits))
                (if (not (inf-lit-p e))
                    (setq out (wrap 64 (+ out 2)))
                    (progn
                      (put-lit 2)
                      (setq out (wrap 64 (+ out 3)) e (inf-lit-entry bits)))))))
        (when (= e 0) (setq e (inf-longer-lit bits)))
        (cond
          ;; three of 11 bits and one of 15 leave 8
          ((inf-lit-p e) (put-lit 0) (setq out (wrap 64 (+ out 1))) (fill-bits) (setq e (inf-lit-entry bits)))
          ((< e (ash 1 16)) (setq status 2) (return))
          ((>= e (ash 1 30)) (drop-bits) (setq status 1) (return))
          (t
           (let ((len (inf-value e bits)) (dist 0))
             (declare (type u64 len dist))
             (drop-bits)
             (fill-bits)
             (setq e (inf-dist-entry bits))
             (when (= e 0)
               (setq e (inf-longer-dist bits))
               (when (= e 0) (setq status 2) (return)))
             (setq dist (inf-value e bits))
             (drop-bits)
             (when (> dist (wrap 64 (- out out-start))) (setq status 2) (return))
             (setq e (inf-lit-entry bits))
             (copy-match-wide out dist len bytes-pick)
             (setq out (wrap 64 (+ out len))))))))
    ;; whole bytes that no code has read yet go back, and nothing stays above NBITS
    (setq nbits (logand nbits 63)
          *inf-in* (wrap 32 (- (+ *inf-in* (wrap 32 (- in from))) (ash nbits -3)))
          *inf-out* (wrap 32 (+ *inf-out* (- out to)))
          *inf-nbits* (logand nbits 7)
          *inf-bits* (ldb (byte (logand nbits 7) 0) bits))
    status))

(defmacro inf-take (e entry longer)
  "E, the next code's entry, with all of its bits there; or an error"
  `(progn
     (inf-refill-vars bits nbits in in-end)
     (setq ,e (,entry bits))
     (when (= ,e 0) (setq ,e (,longer bits)))
     (when (or (= ,e 0) (< nbits (logand ,e 31))) (return fmt-e-inflate))))

(defun inf-step ()
  "one symbol of a Huffman block -> 0, 1 at the block's end, or an error"
  (let ((in *inf-in*) (in-end *inf-in-end*) (out *inf-out*) (bits *inf-bits*) (nbits *inf-nbits*) (e 0))
    (declare (type u32 in in-end out nbits e) (type u64 bits))
    (block nil
      (inf-take e inf-lit-entry inf-longer-lit)
      (let ((value (inf-value e bits)) (room (wrap 32 (- *inf-out-end* out))) (r 0))
        (declare (type u32 value room) (type (signed-byte 32) r))
        (inf-drop e bits nbits)
        (cond
          ((inf-lit-p e)
           (when (= room 0) (return fmt-e-space))
           (mem-write 8 out (wrap 8 (ash e -16)))
           (setq out (wrap 32 (+ out 1))))
          ((>= e (ash 1 30)) (setq r 1))
          (t
           (inf-take e inf-dist-entry inf-longer-dist)
           (let ((dist (inf-value e bits)))
             (declare (type u32 dist))
             (inf-drop e bits nbits)
             (when (> dist (wrap 32 (- out *inf-out-start*))) (return fmt-e-inflate))
             (when (> value room) (return fmt-e-space))
             (decomp-copy-match-flat out dist value)
             (setq out (wrap 32 (+ out value))))))
        (setq *inf-in* in *inf-out* out *inf-bits* bits *inf-nbits* nbits)
        r))))

(defun inf-codes ()
  "the symbols of a Huffman block, with the codes built -> 0, or an error"
  (let ((r 0))
    (declare (type (signed-byte 32) r))
    (loop while (= r 0) do
      (when (and (/= *inf-out-at* 0) (<= 64 (wrap 32 (- *inf-in-end* *inf-in*))) (<= 384 (wrap 32 (- *inf-out-end* *inf-out*))))
        ;; the bytes that wait in the bit buffer are read again
        (setq *inf-in* (wrap 32 (- *inf-in* (ash *inf-nbits* -3)))
              *inf-nbits* (logand *inf-nbits* 7)
              *inf-bits* (ldb (byte *inf-nbits* 0) *inf-bits*))
        (let ((status (inf-spans (wrap 64 (+ *inf-in-at* (wrap 32 (- *inf-in* *inf-in-start*))))
                                 (wrap 64 (+ *inf-in-at* (wrap 32 (- *inf-in-end* *inf-in-start*))))
                                 (wrap 64 (+ *inf-out-at* (wrap 32 (- *inf-out* *inf-out-start*))))
                                 *inf-out-at*
                                 (wrap 64 (+ *inf-out-at* (wrap 32 (- *inf-out-end* *inf-out-start*)))))))
          (declare (type u32 status))
          (setq r (cond ((= status 0) 0) ((= status 1) 1) (t fmt-e-inflate)))))
      (when (= r 0) (setq r (inf-step))))
    (if (= r 1) 0 r)))

(defun inf-fixed-tables ()
  "build the fixed Huffman tables (RFC 1951 3.2.6)"
  (dotimes (s 288)
    (setf (aref *inf-lengths* s) (cond ((< s 144) 8) ((< s 256) 9) ((< s 280) 7) (t 8))))
  (inf-build-lit 288)
  (dotimes (s 30) (setf (aref *inf-lengths* (+ 288 s)) 5))
  (inf-build-dist 288 30)
  nil)

(defun inf-fixed ()
  "a block with the fixed codes"
  (inf-fixed-tables)
  (inf-codes))

(defun inf-dynamic-header ()
  "parse a dynamic block's header and build its Huffman tables -> 0, or FMT-E-INFLATE"
  (let ((bits *inf-bits*) (nbits *inf-nbits*) (in *inf-in*) (in-end *inf-in-end*))
    (declare (type u64 bits) (type (unsigned-byte 7) nbits) (type u32 in in-end))
    (inf-refill-vars bits nbits in in-end)
    (when (< nbits 14)
      (setq *inf-bits* bits *inf-nbits* nbits *inf-in* in *inf-error* 1)
      (return-from inf-dynamic-header fmt-e-inflate))
    (let ((nlen (wrap 32 (+ (ldb (byte 5 0) bits) 257)))
          (ndist (wrap 32 (+ (ldb (byte 5 5) bits) 1)))
          (ncode (wrap 32 (+ (ldb (byte 4 10) bits) 4))))
      (declare (type u32 nlen ndist ncode))
      (setq bits (ash bits -14) nbits (wrap 7 (- nbits 14)))
      (when (or (> nlen 286) (> ndist 30))
        (setq *inf-bits* bits *inf-nbits* nbits *inf-in* in)
        (return-from inf-dynamic-header fmt-e-inflate))
      ;; the code length code, built into *inf-lfast*[0..127]
      (dotimes (i 19) (setf (aref *inf-lengths* i) 0))
      (dotimes (i ncode)
        (when (< nbits 3)
          (inf-refill-vars bits nbits in in-end)
          (when (< nbits 3)
            (setq *inf-bits* bits *inf-nbits* nbits *inf-in* in *inf-error* 1)
            (return-from inf-dynamic-header fmt-e-inflate)))
        (setf (aref *inf-lengths* (aref *inf-clen-order* i)) (wrap 8 (ldb (byte 3 0) bits)))
        (setq bits (ash bits -3) nbits (wrap 7 (- nbits 3))))
      (unless (inf-build-clen 19)
        (setq *inf-bits* bits *inf-nbits* nbits *inf-in* in)
        (return-from inf-dynamic-header fmt-e-inflate))
      ;; Read code lengths directly into *inf-lengths*[0..total-1] using register BITS/NBITS
      (let ((i 0) (total (wrap 32 (+ nlen ndist))) (bad 0))
        (declare (type u32 i total) (type u8 bad))
        (loop while (< i total) do
          (when (< nbits 14)
            (inf-refill-vars bits nbits in in-end))
          (let ((e (aref *inf-lfast* (logand (wrap 32 bits) 127))))
            (declare (type u32 e))
            (when (= e 0) (setq bad 1) (return))
            (let ((clen (logand e 15)) (sym (ash e -4)) (rep 0) (val 0))
              (declare (type u32 clen sym) (type u8 rep val))
              (when (< nbits clen) (setq *inf-error* 1 bad 1) (return))
              (setq bits (ash bits (- clen)) nbits (wrap 7 (- nbits clen)))
              (if (< sym 16)
                  (progn
                    (setf (aref *inf-lengths* i) (wrap 8 sym))
                    (setq i (wrap 32 (+ i 1))))
                  (progn
                    (cond
                      ((= sym 16)
                       (when (or (= i 0) (< nbits 2)) (when (< nbits 2) (setq *inf-error* 1)) (setq bad 1) (return))
                       (setq val (aref *inf-lengths* (wrap 32 (- i 1)))
                             rep (wrap 8 (+ 3 (ldb (byte 2 0) bits)))
                             bits (ash bits -2) nbits (wrap 7 (- nbits 2))))
                      ((= sym 17)
                       (when (< nbits 3) (setq *inf-error* 1 bad 1) (return))
                       (setq rep (wrap 8 (+ 3 (ldb (byte 3 0) bits)))
                             bits (ash bits -3) nbits (wrap 7 (- nbits 3))))
                      (t
                       (when (< nbits 7) (setq *inf-error* 1 bad 1) (return))
                       (setq rep (wrap 8 (+ 11 (ldb (byte 7 0) bits)))
                             bits (ash bits -7) nbits (wrap 7 (- nbits 7)))))
                    (when (> (wrap 32 (+ i rep)) total) (setq bad 1) (return))
                    (dotimes (k rep) (setf (aref *inf-lengths* (wrap 32 (+ i k))) val))
                    (setq i (wrap 32 (+ i rep))))))))
        (setq *inf-bits* bits *inf-nbits* nbits *inf-in* in)
        (when (or (= bad 1) (= (aref *inf-lengths* 256) 0))
          (return-from inf-dynamic-header fmt-e-inflate))
        (unless (and (inf-build-lit (wrap 16 nlen)) (inf-build-dist (wrap 16 nlen) (wrap 16 ndist)))
          (return-from inf-dynamic-header fmt-e-inflate))
        0))))

(defun inf-dynamic ()
  "a block with codes sent in its header"
  (let ((r (inf-dynamic-header)))
    (declare (type (signed-byte 32) r))
    (if (= r 0) (inf-codes) r)))

(defun inflate-stream-init ()
  "begin a streaming raw DEFLATE decode; feed input with INFLATE-STREAM-IN (buffer capacity >= 600 bytes)
   and output room with INFLATE-STREAM-OUT (buffer capacity >= 33026 bytes: 32 KiB window + >= 258 bytes room)"
  (setq *inf-in* 0 *inf-in-start* 0 *inf-in-end* 0
        *inf-out* 0 *inf-out-start* 0 *inf-out-end* 0
        *inf-bits* 0 *inf-nbits* 0 *inf-error* 0
        *inf-in-at* 0 *inf-out-at* 0
        *inf-state* 0 *inf-final* 0 *inf-stored-rem* 0)
  nil)

(defun inflate-stream-in (src n)
  "supply N input bytes at guest SRC to the streaming DEFLATE decoder; callers must use an input buffer
   of at least 600 bytes (dynamic Huffman block header lookahead threshold) so INF-MORE can always make progress"
  (declare (type u32 src n))
  (setq *inf-in* src *inf-in-start* src *inf-in-end* (wrap 32 (+ src n))
        *inf-in-at* (if (= n 0) 0 (host-mem-span src n)))
  nil)

(defun inflate-stream-out (base pos cap)
  "set the streaming DEFLATE output buffer of CAP bytes at guest BASE, with POS bytes of prior window already at BASE;
   requires CAP - POS >= 258 (so CAP >= 33026 with a full 32 KiB sliding window, or >= 33152 for INF-SPANS)"
  (declare (type u32 base pos cap))
  (setq *inf-out-start* base *inf-out* (wrap 32 (+ base pos)) *inf-out-end* (wrap 32 (+ base cap))
        *inf-out-at* (if (= cap 0) 0 (host-mem-span base cap)))
  nil)

(defun inflate-stream-in-at ()
  "current unread input address in the streaming DEFLATE input buffer"
  *inf-in*)

(defun inflate-stream-in-rem ()
  "unread whole bytes left in the streaming DEFLATE input buffer"
  (wrap 32 (- *inf-in-end* *inf-in*)))

(defun inflate-stream-out-at ()
  "current output write address in the streaming DEFLATE output buffer"
  *inf-out*)

(defun inf-rewind-bytes ()
  "put whole unread bytes buffered in *INF-BITS* back into [*INF-IN*, *INF-IN-END*), leaving < 8 bits"
  (setq *inf-in* (wrap 32 (- *inf-in* (ash *inf-nbits* -3)))
        *inf-nbits* (logand *inf-nbits* 7)
        *inf-bits* (ldb (byte *inf-nbits* 0) *inf-bits*))
  nil)

(defun inflate-stream-pump (eof)
  "advance the streaming raw DEFLATE decoder (EOF 1 when no more input bytes exist) -> INF-DONE (0), INF-MORE (1),
   INF-FLUSH (2), or a negative FMT-E-* error; requires input buffer >= 600 bytes and output room >= 258 bytes"
  (declare (type u8 eof))
  (loop
    (case *inf-state*
      (0                                ; block header (3 bits)
       (when (and (< *inf-nbits* 3) (= *inf-in* *inf-in-end*))
         (when (= eof 0) (inf-rewind-bytes) (return-from inflate-stream-pump inf-more))
         (return-from inflate-stream-pump fmt-e-inflate))
       (let* ((final (inf-bits 1)) (btype (inf-bits 2)))
         (declare (type u32 final btype))
         (when (= *inf-error* 1) (return-from inflate-stream-pump fmt-e-inflate))
         (setq *inf-final* (wrap 8 final))
         (case btype
           (0 (inf-align-byte) (setq *inf-state* 1))
           (1 (inf-fixed-tables) (setq *inf-state* 3))
           (2 (setq *inf-state* 2))
           (t (return-from inflate-stream-pump fmt-e-inflate)))))
      (1                                ; stored block header (4 bytes, byte-aligned)
       (when (< (wrap 32 (- *inf-in-end* *inf-in*)) 4)
         (return-from inflate-stream-pump (if (= eof 0) inf-more fmt-e-inflate)))
       (let ((len (le16 *inf-in*)) (nlen (le16 (wrap 32 (+ *inf-in* 2)))))
         (declare (type u32 len nlen))
         (setq *inf-in* (wrap 32 (+ *inf-in* 4)))
         (when (/= (logxor len nlen) #xFFFF) (return-from inflate-stream-pump fmt-e-inflate))
         (setq *inf-stored-rem* len *inf-state* 4)))
      (2                                ; dynamic block header (at most 562 bytes)
       (when (and (< (wrap 32 (- *inf-in-end* *inf-in*)) 600) (= eof 0))
         (inf-rewind-bytes)
         (return-from inflate-stream-pump inf-more))
       (let ((r (inf-dynamic-header)))
         (declare (type (signed-byte 32) r))
         (when (/= r 0) (return-from inflate-stream-pump r))
         (setq *inf-state* 3)))
      (3                                ; Huffman block symbols
       (loop
         (let ((avail (wrap 32 (- *inf-in-end* *inf-in*)))
               (room (wrap 32 (- *inf-out-end* *inf-out*))))
           (declare (type u32 avail room))
           (when (and (/= *inf-in-at* 0) (/= *inf-out-at* 0) (<= 64 avail) (<= 384 room))
             (inf-rewind-bytes)
             (let ((status (inf-spans (wrap 64 (+ *inf-in-at* (wrap 32 (- *inf-in* *inf-in-start*))))
                                      (wrap 64 (+ *inf-in-at* (wrap 32 (- *inf-in-end* *inf-in-start*))))
                                      (wrap 64 (+ *inf-out-at* (wrap 32 (- *inf-out* *inf-out-start*))))
                                      *inf-out-at*
                                      (wrap 64 (+ *inf-out-at* (wrap 32 (- *inf-out-end* *inf-out-start*)))))))
               (declare (type u32 status))
               (when (= status 1)
                 (if (= *inf-final* 1)
                     (progn (inf-align-byte) (setq *inf-state* 5) (return-from inflate-stream-pump inf-done))
                     (progn (setq *inf-state* 0) (return))))
               (when (= status 2) (return-from inflate-stream-pump fmt-e-inflate)))
             (setq avail (wrap 32 (- *inf-in-end* *inf-in*))
                   room (wrap 32 (- *inf-out-end* *inf-out*))))
           (when (< room 258)
             (return-from inflate-stream-pump inf-flush))
           (when (and (< avail 16) (= eof 0))
             (inf-rewind-bytes)
             (return-from inflate-stream-pump inf-more))
           (let ((r (inf-step)))
             (declare (type (signed-byte 32) r))
             (cond ((= r 1)
                    (if (= *inf-final* 1)
                        (progn (inf-align-byte) (setq *inf-state* 5) (return-from inflate-stream-pump inf-done))
                        (progn (setq *inf-state* 0) (return))))
                   ((/= r 0) (return-from inflate-stream-pump r)))))))
      (4                                ; stored block payload
       (if (= *inf-stored-rem* 0)
           (if (= *inf-final* 1)
               (progn (setq *inf-state* 5) (return-from inflate-stream-pump inf-done))
               (setq *inf-state* 0))
           (let ((avail (wrap 32 (- *inf-in-end* *inf-in*)))
                 (room (wrap 32 (- *inf-out-end* *inf-out*))))
             (declare (type u32 avail room))
             (when (= room 0) (return-from inflate-stream-pump inf-flush))
             (when (= avail 0)
               (return-from inflate-stream-pump (if (= eof 0) inf-more fmt-e-inflate)))
             (let ((k (min *inf-stored-rem* (min avail room))))
               (declare (type u32 k))
               (guest-move *inf-out* *inf-in* k)
               (setq *inf-in* (wrap 32 (+ *inf-in* k))
                     *inf-out* (wrap 32 (+ *inf-out* k))
                     *inf-stored-rem* (wrap 32 (- *inf-stored-rem* k)))))))
      (t (return-from inflate-stream-pump inf-done)))))

(defun inflate (src n dst max)
  "the raw DEFLATE stream of N bytes at SRC into at most MAX bytes at DST
   -> the bytes written, or a negative error"
  (declare (type u32 src n dst max))
  (setq *inf-in* src *inf-in-start* src *inf-in-end* (+ src n)
        *inf-out* dst *inf-out-start* dst *inf-out-end* (+ dst max)
        *inf-bits* 0 *inf-nbits* 0 *inf-error* 0
        *inf-in-at* (host-mem-span src n) *inf-out-at* (host-mem-span dst max))
  (when (= *inf-in-at* 0) (setq *inf-out-at* 0))
  (loop
    (let* ((final (inf-bits 1)) (btype (inf-bits 2)))
      (when (= *inf-error* 1) (return fmt-e-inflate))
      (let ((r (case btype
                 (0 (inf-stored))
                 (1 (inf-fixed))
                 (2 (inf-dynamic))
                 (t fmt-e-inflate))))
        (cond ((= *inf-error* 1) (return fmt-e-inflate))
              ((/= r 0) (return r))
              ((= final 1)
               (inf-align-byte)
               (return (- *inf-out* dst))))))))

;; ADLER32 is defined in src/lib/adlerhw.lisp (native DEFINSN SIMD with 8-byte parallel SW fallback).
;; CRC32 is defined in src/core/crypto/crc-modes.lisp (hardware CLMUL/CRC32 with slicing-by-8 fallback).

(defun zlib-inflate (src n dst max)
  "the zlib stream of N bytes at SRC into at most MAX bytes at DST -> the
   bytes written, or a negative error (also for a wrong Adler-32)"
  (declare (type u32 src n dst max))
  (let ((cmf (mem-read 8 src)) (flg (mem-read 8 (+ src 1))))
    (if (or (< n 6) (/= (logand cmf 15) 8) (> (ash cmf -4) 7)
            (/= (mod (+ (* 256 cmf) flg) 31) 0) (logbitp 5 flg))
        fmt-e-inflate
        (let ((r (inflate (+ src 2) (- n 2) dst max)))
          (cond ((< r 0) r)
                ;; the checksum follows the last block, from the next byte boundary
                ((> 4 (- *inf-in-end* *inf-in*)) fmt-e-inflate)
                ((/= (mem-read 32 *inf-in*) (adler32 dst r)) fmt-e-inflate)
                (t r))))))
