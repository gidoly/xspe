;;;; x86idiom.lisp - declarative emitidiom.lisp x86-64 tier and byte-exactness regression test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that unified src/rec/emitidiom.lisp derives SSE2 (0), AVX2 (1), and AVX-512 (2)
;;;; tiers, alias widths, guard rejections, and bit-exact x86-64 machine code across copy/fill,
;;;; loop instruction counts (1, 2, 4, 6, 8), and pre-increment modes.

(in-package :rec)

(defun x86id-fnv64 (n)
  (let ((h #xCBF29CE484222325))
    (dotimes (i n h)
      (setq h (ldb (byte 64 0) (* (logxor h (aref *rec-code* i)) #x100000001B3))))))

(defun x86id-has-seq (n seq)
  (let ((m (length seq)))
    (loop for i from 0 to (- n m)
          thereis (loop for j from 0 below m
                        for b in seq
                        always (= (aref *rec-code* (+ i j)) b)))))

(defun x86id-emit (feat op insns pre-d pre-s)
  (setq *rec-host-features* feat *rec-pos* 0 *rec-exit* 64
        *rec-chain* 1 *rec-aot* 0 *rec-gpr-bytes* 8 *rec-gpr-stride* 8
        *rec-gpr-base* 0 *rec-pc-at* 512 *rec-npc-at* 520 *rec-pc-bytes* 8
        *rec-idiom-ram-limit* #x10000000
        *jid-op* op *jid-dst* 0 *jid-src* 1 *jid-val* 1 *jid-cnt* 2 *jid-tmp* 3
        *jid-has-tmp* (if (= op +jid-copy+) 1 0) *jid-has-val* (if (= op +jid-fill+) 1 0)
        *jid-pre-dst* pre-d *jid-pre-src* pre-s *jid-flags-written* 0
        *jid-insns* insns *jid-loop-pc* #x1000 *jid-exit-pc* #x1030)
  (dotimes (g *rec-gprs-held*) (setf (aref *rec-alias* g) +no-reg+))
  (rec-jit-emit-idiom-fastpath))

(let* ((f-sse 0)
       (f-avx2 (logior (ash 1 (rec-x86-feature-bit :avx))
                       (ash 1 (rec-x86-feature-bit :avx2))))
       (f-avx512 (logior f-avx2
                         (ash 1 (rec-x86-feature-bit :avx512f))
                         (ash 1 (rec-x86-feature-bit :avx512bw))))
       (sysv-regs (and (= (rec-reg :membase) 9) (= (rec-reg :context) 10)))
       (cases
         `((,f-sse    0 32  ,+jid-copy+ 1 0 0 387 #x33814C55AE3CCF6E)
           (,f-sse    0 32  ,+jid-copy+ 2 0 0 391 #x564D4242668EB889)
           (,f-sse    0 32  ,+jid-copy+ 4 0 0 391 #x682A2944C29BAD96)
           (,f-sse    0 32  ,+jid-copy+ 6 0 0 403 #x34547080D3085020)
           (,f-sse    0 32  ,+jid-copy+ 8 0 0 391 #x6AE134D39CC006ED)
           (,f-sse    0 32  ,+jid-copy+ 6 1 1 411 #xA48334000EB9A8AA)
           (,f-sse    0 32  ,+jid-fill+ 1 0 0 329 #xAB1BEBE6992CD959)
           (,f-sse    0 32  ,+jid-fill+ 4 0 0 333 #xBC0837837F97DCD5)
           (,f-sse    0 32  ,+jid-fill+ 5 1 0 349 #xB1FE3780F5290563)
           (,f-avx2   1 64  ,+jid-copy+ 1 0 0 421 #xAF85474819FF9A7F)
           (,f-avx2   1 64  ,+jid-copy+ 2 0 0 425 #xB1C58ADBF244A570)
           (,f-avx2   1 64  ,+jid-copy+ 4 0 0 425 #x716BE88DB5520CB7)
           (,f-avx2   1 64  ,+jid-copy+ 6 0 0 437 #xC96B1116E389A331)
           (,f-avx2   1 64  ,+jid-copy+ 8 0 0 425 #xD000E651A63632D4)
           (,f-avx2   1 64  ,+jid-copy+ 6 1 1 445 #xCA3A1CC4FBF0A527)
           (,f-avx2   1 64  ,+jid-fill+ 1 0 0 347 #x3BADB9F112CC2F9D)
           (,f-avx2   1 64  ,+jid-fill+ 4 0 0 351 #x0D9C437CE5F29C0D)
           (,f-avx2   1 64  ,+jid-fill+ 5 1 0 367 #xAC8CFA0D032FBE1F)
           (,f-avx512 2 128 ,+jid-copy+ 1 0 0 485 #x4AE029C01AA13F62)
           (,f-avx512 2 128 ,+jid-copy+ 2 0 0 489 #x8C043084B1D669E5)
           (,f-avx512 2 128 ,+jid-copy+ 4 0 0 489 #xAA79F925EDFB56BE)
           (,f-avx512 2 128 ,+jid-copy+ 6 0 0 501 #x9E3FD12F61AFD1D0)
           (,f-avx512 2 128 ,+jid-copy+ 8 0 0 489 #x678245D3E917B4CD)
           (,f-avx512 2 128 ,+jid-copy+ 6 1 1 509 #x2979E0F1759CE3EA)
           (,f-avx512 2 128 ,+jid-fill+ 1 0 0 385 #x5968B32EE3F056F1)
           (,f-avx512 2 128 ,+jid-fill+ 4 0 0 389 #xC68F84BFA7FE656D)
           (,f-avx512 2 128 ,+jid-fill+ 5 1 0 405 #x9FC22AF42FBA1FFF))))
  (dolist (c cases)
    (destructuring-bind (feat want-tier want-alias op insns pre-d pre-s want-len want-fnv) c
      (unless (x86id-emit feat op insns pre-d pre-s)
        (error "x86idiom: expected T for tier ~D op ~D insns ~D" want-tier op insns))
      (let ((got-tier (jid-host-tier))
            (got-alias (jid-alias-width (jid-host-tier))))
        (unless (and (= got-tier want-tier) (= got-alias want-alias))
          (error "x86idiom: tier/alias mismatch got=(~D ~D) want=(~D ~D)"
                 got-tier got-alias want-tier want-alias)))
      (let ((has-vzu (x86id-has-seq *rec-pos* '(#xC5 #xF8 #x77)))
            (has-evex (x86id-has-seq *rec-pos* '(#x62 #xD1 #xFE #x48))))
        (unless (eq has-vzu (>= want-tier 1))
          (error "x86idiom: vzeroupper mismatch tier=~D has=~A" want-tier has-vzu))
        (unless (eq has-evex (= want-tier 2))
          (error "x86idiom: EVEX ZMM store mismatch tier=~D has=~A" want-tier has-evex)))
      (when sysv-regs
        (let ((got-fnv (x86id-fnv64 *rec-pos*)))
          (unless (and (= *rec-pos* want-len) (= got-fnv want-fnv))
            (error "x86idiom: byte mismatch tier=~D op=~D insns=~D pre=(~D ~D) len=~D/~D fnv=#x~16,'0X/#x~16,'0X"
                   want-tier op insns pre-d pre-s *rec-pos* want-len got-fnv want-fnv))))))
  ;; Guard rejections must return NIL and emit 0 bytes
  (dolist (guard '((:chain 0) (:aot 1) (:op 0) (:ram 0)))
    (setq *rec-host-features* f-avx2 *rec-pos* 0 *rec-exit* 64
          *rec-chain* (if (eq (first guard) :chain) 0 1)
          *rec-aot* (if (eq (first guard) :aot) 1 0)
          *rec-idiom-ram-limit* (if (eq (first guard) :ram) 0 #x10000000)
          *jid-op* (if (eq (first guard) :op) +jid-none+ +jid-copy+)
          *jid-flags-written* 0)
    (when (or (rec-jit-emit-idiom-fastpath) (/= *rec-pos* 0))
      (error "x86idiom: guard ~S should reject with 0 bytes, got pos=~D" guard *rec-pos*)))
  ;; Peel-1 path allows *jid-flags-written* = 1 (scalar tail sets final flags)
  (setq *rec-host-features* f-avx2 *rec-pos* 0 *rec-exit* 64
        *rec-chain* 1 *rec-aot* 0 *rec-idiom-ram-limit* #x10000000
        *jid-op* +jid-copy+ *jid-flags-written* 1)
  (unless (and (rec-jit-emit-idiom-fastpath) (> *rec-pos* 0))
    (error "x86idiom: flags-written=1 peel-1 should emit >0 bytes, got pos=~D" *rec-pos*))
  (format t "rec_x86_idiom: ~D tier/mode cases + 4 guard + 1 flags-peel checks PASS~%" (length cases)))
