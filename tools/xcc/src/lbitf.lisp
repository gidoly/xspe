;;;; lbitf.lisp - xcc's lowering: bit-fields
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A bit-field is W bits from bit BF-BIT (0 to 7) of the byte at its containing address (the bit stream of
;;;; pdecl.lisp's struct-layout). A little-endian target counts the stream from each byte's least significant
;;;; bit, a big-endian one from its most significant bit, so that the bytes that hold a field are one integer of
;;;; the target's byte order and the field is its bits from BF-SHIFT up. A read or a write takes only those
;;;; bytes, so no
;;;; other member is read or written ([C23] 3.14: adjacent bit-fields are one memory location, other members
;;;; are not). Its promoted type (node-member, parse.lisp) is the type of its value in a register.

(in-package :xcc)

(defun bf-of (n)
  "the field of the member N when it is a bit-field, else 0"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (if (or (= k +ca-member+) (= k +ca-arrow+))
        (let ((f (ldb (byte 32 0) (ca iv n))))
          (declare (type (unsigned-byte 32) f))
          (if (= (ct fbits f) 0) 0 f))
        0)))

(defun bf-bit (f)
  "the field F's first bit in the bit stream of the byte at its containing address"
  (declare (type (unsigned-byte 32) f))
  (logand (ct fbit f) 7))

(defun bf-bytes (f)
  "the bytes that hold the bits of the field F, 1 to 8"
  (declare (type (unsigned-byte 32) f))
  (let ((nb (ash (+ (bf-bit f) (ct fbits f) 7) -3)))
    (declare (type (unsigned-byte 32) nb))
    (when (> nb 8) (lrefuse "a bit-field that spans nine bytes"))
    nb))

(defun bf-shift (f)
  "the field F's low bit in the integer that its BF-BYTES bytes are in the target's order"
  (declare (type (unsigned-byte 32) f))
  (if (= (tg-big-endian (lw tg)) 1)
      (wrap 32 (- (* 8 (bf-bytes f)) (bf-bit f) (ct fbits f)))
      (bf-bit f)))

(defun bf-addr (n d)
  "the address of the bytes of the bit-field member N: a register R(d) and an offset"
  (declare (type (unsigned-byte 32) n d))
  (let ((f (bf-of n)) (off 0))
    (declare (type (unsigned-byte 32) f) (type (signed-byte 64) off))
    (if (= (ca kind n) +ca-arrow+)
        (gen (ca a n) d)
        (setq off (addr-off (ca a n) d)))
    (unless (lw-ok) (return-from bf-addr 0))
    (setq off (+ off (ct foff f) (ash (ct fbit f) -3)))
    (when (> off 32000)
      (ir-lea (rr d) (rr d) off)
      (setq off 0))
    (ir-disp off d)))

(defun bf-load (dst base off nb tmp)
  "the NB bytes at BASE + OFF to DST, zero-extended; TMP is free"
  (declare (type (unsigned-byte 32) dst base nb tmp) (type (signed-byte 64) off))
  (let ((at 0) (w (cond ((>= nb 8) 3) ((>= nb 4) 2) ((>= nb 2) 1) (t 0))))
    (declare (type (unsigned-byte 32) at) (type (signed-byte 32) w))
    (ir-load w dst base off)
    (setq at (ash 1 w))
    (loop while (< at nb)
          do (loop while (> (ash 1 w) (- nb at)) do (setq w (- w 1)))
             (ir-load w tmp base (+ off at))
             (if (= (tg-big-endian (lw tg)) 1)
                 (progn (ir-const32 (+ tmp 1) (* 8 (ash 1 w)))      ; the bytes read so far move up
                        (ir-shl 3 dst dst (+ tmp 1)))
                 (progn (ir-const32 (+ tmp 1) (* 8 at))
                        (ir-shl 3 tmp tmp (+ tmp 1))))
             (ir-or 3 dst dst tmp)
             (setq at (+ at (ash 1 w)))))
  0)

(defun bf-store (src base off nb tmp)
  "the low NB bytes of SRC to BASE + OFF; TMP is free"
  (declare (type (unsigned-byte 32) src base nb tmp) (type (signed-byte 64) off))
  (let ((at 0) (w 0) (down 0))
    (declare (type (unsigned-byte 32) at down) (type (signed-byte 32) w))
    (loop while (< at nb)
          do (setq w (cond ((>= (- nb at) 8) 3) ((>= (- nb at) 4) 2) ((>= (- nb at) 2) 1) (t 0)))
             (setq down (if (= (tg-big-endian (lw tg)) 1) (wrap 32 (* 8 (- nb at (ash 1 w)))) (* 8 at)))
             (if (= down 0)
                 (ir-store w src base (+ off at))
                 (progn (ir-const32 (+ tmp 1) down)
                        (ir-shr nil 3 tmp src (+ tmp 1))
                        (ir-store w tmp base (+ off at))))
             (setq at (+ at (ash 1 w)))))
  0)

(defun bf-cut (f t0 r shift s)
  "R's bits from SHIFT up, as many as the field F's, as a value of the type T0 (the field's promoted type),
   zero-extended from its width; S is free"
  (declare (type (unsigned-byte 32) f t0 r shift s))
  (let* ((w (ct fbits f)) (sg (ct-is-signed (ct-unqual (ct fty f)))) (nw (need t0 "a bit-field's value")))
    (declare (type (unsigned-byte 32) w) (type (signed-byte 32) nw))
    (when (< (+ shift w) 64)
      (ir-const32 s (- 64 shift w))
      (ir-shl 3 r r s))
    (when (< w 64)
      (ir-const32 s (- 64 w))
      (ir-shr sg 3 r r s))
    (when (< nw 3) (ir-zext nw r r)))
  0)

(defun bf-get (f t0 base off d)
  "the value of the field F, of the promoted type T0, at BASE + OFF, to R(d); R(d + 1) and R(d + 2) are free,
   and BASE can be R(d)"
  (declare (type (unsigned-byte 32) f t0 base d) (type (signed-byte 64) off))
  (let ((nb (bf-bytes f)))
    (declare (type (unsigned-byte 32) nb))
    (unless (lw-ok) (return-from bf-get 0))
    (deep (+ d 4))
    (bf-load (rr (+ d 1)) base off nb (rr (+ d 2)))
    (when (/= (logand (ct qual (ct fty f)) +cq-volatile+) 0) (ir-volatile))
    (ir-move (rr d) (rr (+ d 1)))
    (bf-cut f t0 (rr d) (bf-shift f) (rr (+ d 1))))
  0)

(defun bf-put (f val base off d)
  "the low bits of VAL into the field F at BASE + OFF; R(d) to R(d + 4) are free, VAL and BASE are read only"
  (declare (type (unsigned-byte 32) f val base d) (type (signed-byte 64) off))
  (let* ((w (ct fbits f)) (shift (bf-shift f)) (nb (bf-bytes f))
         (mask (if (>= w 64) #xFFFFFFFFFFFFFFFF (ldb (byte 64 0) (- (ash 1 w) 1))))
         (unit (rr d)) (x (rr (+ d 1))) (s (rr (+ d 2))))
    (declare (type (unsigned-byte 32) w shift nb unit x s) (type (unsigned-byte 64) mask))
    (unless (lw-ok) (return-from bf-put 0))
    (deep (+ d 6))
    (unless (lw-ok) (return-from bf-put 0))
    (bf-load unit base off nb (rr (+ d 3)))
    (ir-const s (ldb (byte 64 0) (lognot (ash mask shift))))
    (ir-and 3 unit unit s)
    (ir-const s mask)
    (ir-and 3 x val s)
    (ir-const32 s shift)
    (ir-shl 3 x x s)
    (ir-or 3 unit unit x)
    (bf-store unit base off nb (rr (+ d 3))))
  0)

(defun bf-assign (n d)
  "= and the compound assignments to a bit-field member, the result to R(d)"
  (declare (type (unsigned-byte 32) n d))
  (let ((a (ca a n)) (b (ca b n)) (op (ca iv n)) (f 0) (off 0) (tr 0) (ta 0))
    (declare (type (unsigned-byte 32) a b f tr ta) (type (signed-byte 64) op off))
    (setq f (bf-of a) ta (ca ty a))
    (deep (+ d 9))
    (setq off (bf-addr a d))
    (unless (lw-ok) (return-from bf-assign 0))
    (case op
      ((61 0)
        (gen b (+ d 1))
        (unless (lw-ok) (return-from bf-assign 0))
        (conv (rr (+ d 1)) (ca ty b) ta (rr (+ d 2))))
      (t
        (gen b (+ d 2))
        (unless (lw-ok) (return-from bf-assign 0))
        (bf-get f ta (rr d) off (+ d 3))
        (ir-move (rr (+ d 1)) (rr (+ d 3)))
        (setq tr (lbinary op ta (ca ty b) (+ d 1) (rr (+ d 1)) (rr (+ d 2))))
        (unless (lw-ok) (return-from bf-assign 0))
        (conv (rr (+ d 1)) tr ta (rr (+ d 2)))))
    (bf-put f (rr (+ d 1)) (rr d) off (+ d 2))
    (unless (lw-ok) (return-from bf-assign 0))
    (when (/= (logand (ct qual (ct fty f)) +cq-volatile+) 0) (ir-volatile))
    (ir-move (rr d) (rr (+ d 1)))
    (bf-cut f ta (rr d) 0 (rr (+ d 1))))
  0)

(defun bf-incdec (n d)
  "++ and -- of a bit-field member, before and after"
  (declare (type (unsigned-byte 32) n d))
  (let* ((a (ca a n)) (k (ca kind n)) (ta (ca ty a)) (f (bf-of a)) (w (need ta "an increment of a bit-field"))
         (inc (or (= k +ca-preinc+) (= k +ca-postinc+))) (pre (or (= k +ca-preinc+) (= k +ca-predec+)))
         (off 0))
    (declare (type (unsigned-byte 32) a k ta f) (type (signed-byte 32) w) (type (signed-byte 64) off))
    (when (isbool ta)
      (lrefuse "an increment of a bool")
      (return-from bf-incdec 0))
    (deep (+ d 9))
    (setq off (bf-addr a d))
    (unless (lw-ok) (return-from bf-incdec 0))
    (bf-get f ta (rr d) off (+ d 1))
    (ir-const32 (rr (+ d 2)) 1)
    (if inc
        (ir-add w (rr (+ d 2)) (rr (+ d 1)) (rr (+ d 2)))
        (ir-sub w (rr (+ d 2)) (rr (+ d 1)) (rr (+ d 2))))
    (bf-put f (rr (+ d 2)) (rr d) off (+ d 3))
    (when (/= (logand (ct qual (ct fty f)) +cq-volatile+) 0) (ir-volatile))
    (if pre
        (progn (ir-move (rr d) (rr (+ d 2)))
               (bf-cut f ta (rr d) 0 (rr (+ d 1))))
        (ir-move (rr d) (rr (+ d 1)))))
  0)

(defun bf-init-data (f n off)
  "a static object's bit-field F, its containing byte at OFF, from the constant expression N"
  (declare (type (unsigned-byte 32) f n off))
  (let ((t0 (ct-unqual (ct fty f))) (v 0))
    (declare (type (unsigned-byte 32) t0) (type (unsigned-byte 64) v))
    (cond ((isflt (ca ty n))
           (if (= (const-flt n) 0)
               (lrefuse "an initialiser of a static object that is not an arithmetic constant")
               (setq v (if (isbool t0)
                           (if (/= *fv* 0d0) 1 0)
                           (ldb (byte 64 0) (values (truncate *fv*)))))))
          ((= (const-int n) 1)
           (setq v (if (isbool t0) (if (/= *cv* 0) 1 0) (u64 *cv*))))
          (t (lrefuse "a bit-field of a static object from what is no integer constant")))
    (when (lw-ok)
      (ir-data-bits v (ct fbits f) off (bf-bit f) (lw in-tls))))
  0)

(defun bf-init-local (f n off d)
  "a local object's bit-field F, its containing byte at the frame offset OFF, from the expression N"
  (declare (type (unsigned-byte 32) f n d) (type (signed-byte 64) off))
  (let ((pt (bf-type (ct fty f) (ct fbits f))))
    (declare (type (unsigned-byte 32) pt))
    (deep (+ d 8))
    (gen n d)
    (unless (lw-ok) (return-from bf-init-local 0))
    (conv (rr d) (ca ty n) pt (rr (+ d 1)))
    (ir-lea (rr (+ d 1)) +r-sp+ off)
    (bf-put f (rr d) (rr (+ d 1)) 0 (+ d 2)))
  0)
