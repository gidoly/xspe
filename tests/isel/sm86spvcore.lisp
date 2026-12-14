;;;; sm86spvcore.lisp - SM86 -> SPIR-V translator core tests (isel_sm86spv_core_val).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tests SRC/ISEL/SM86SPV.LISP end-to-end: combined modifiers, single-precision
;;;; float/int/control flow, vertex/fragment SPH v4 setup, dual vertex programs,
;;;; bindless texture handle tracking (mov-cr, uldc+mov-ur, ldc+lop3), and
;;;; runtime refusals (+spvxl-why-*+), emitting SPIR-V modules for spirv-val.
(in-package :isel)

(defun spvc-asm (items)
  (coerce (isa.sm86::sm86-program
           (mapcar (lambda (it)
                     (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.sm86) (cdr it))))
                   items)
           :code 0)
          'list))

(defun spvc-sph4 (&rest pairs)
  (let ((w (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for (i v) on pairs by #'cddr do (setf (aref w i) v))
    w))

(defun spvc-check= (label got want)
  (unless (equal got want)
    (error "~A: expected ~S, got ~S" label want got)))

(defun spvc-write-spv (name x m)
  (when (= m 0)
    (error "~A: translation failed with why=~D pc=~D op=~D"
           name (sm86spv-why x) (sm86spv-fail-pc x) (sm86spv-fail-op x)))
  (when (boundp '*usseval-dir*)
    (let ((dir (symbol-value '*usseval-dir*)))
      (with-open-file (f (format nil "~A/~A.spv" dir name)
                         :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (dotimes (i m)
          (let ((w (aref (sm86spv-words x) i)))
            (dotimes (b 4) (write-byte (ldb (byte 8 (* 8 b)) w) f))))))))

(let ((x (make-sm86spv-xl)))
  ;; 1. Compute harness: combined modifiers, int/float/transcendental/f2i, lepc, flow
  (let ((words (spvc-asm
                '((iadd3-rr :rd 10 :ra 1 :rb 2 :rc 3 :a-neg 1)
                  (imad-rr :rd 12 :ra 1 :rb 2 :rc 3)
                  (fadd-rr :rd 14 :ra 1 :rb 2 :b-neg 1 :sat 1)
                  (ffma-rr :rd 15 :ra 1 :rb 2 :rc 3 :ftz 1 :b-neg 1)
                  (f2i-rr :rd 16 :rb 14 :b72 1 :f84w2 2 :f75w2 2 :f78w2 0)
                  (mufu-rr :rd 17 :rb 14 :f74w6 4)
                  (lepc :rd 18)
                  (exit)))))
    (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (let ((m (sm86spv-translate x (length words) 0 1)))
      (spvc-write-spv "sm86-mod-flow" x m)
      (spvc-check= "mod-flow floats" (sm86spv-floats x) 1)))

  ;; 1a. Compute harness: wide/high IMAD, FLO, SGXT, PRMT, I2FP
  (let ((words (spvc-asm
                '((imad-wide-rr :rd 4 :ra 1 :rb 2 :rc 3 :p 0)
                  (uimad-wide-rr :rd 2 :ra 0 :rb 1 :rc 4 :p 1)
                  (imad-hi-rr :rd 6 :ra 1 :rb 2 :rc 3 :p 2 :signed 1 :c-neg 1)
                  (flo-rr :rd 7 :rb 1 :signed 1 :sh 1)
                  (uflo-rr :rd 4 :rb 0)
                  (sgxt-rr :rd 8 :ra 1 :rb 2 :signed 1)
                  (sgxt-ir :rd 9 :ra 1 :imm 16 :signed 0)
                  (prmt-rr :rd 10 :ra 1 :rb 2 :rc 3 :mode 0)
                  (prmt-ur :rd 11 :ra 1 :ub 0 :rc 3 :mode 0)
                  (uprmt-rr :rd 6 :ra 0 :rb 1 :rc 2 :mode 0)
                  (i2fp-rr :rd 12 :rb 1 :f75w2 2 :f84w2 2 :b74 1 :f78w2 0)
                  (exit)))))
    (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (spvc-write-spv "sm86-int-w2" x (sm86spv-translate x (length words) 0 1)))

  ;; 1b. Compute harness: binary64 (FP64) arithmetic and F2F64 with Float64 capability
  (let ((words (spvc-asm
                '((f2f64-rr :rd 4 :rb 1 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                  (f2f64-rr :rd 6 :rb 2 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                  (dadd-rr :rd 8 :ra 4 :rc 6 :a-neg 1)
                  (dmul-rr :rd 10 :ra 8 :rb 6 :b-abs 1)
                  (dfma-rr :rd 12 :ra 8 :rb 10 :rc 4 :b-neg 1)
                  (f2f64-rr :rd 14 :rb 12 :f75w2 2 :f84w2 3 :f78w2 0 :b80 0)
                  (exit)))))
    (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (let ((m (sm86spv-translate x (length words) 0 1))
          (has-f64 nil))
      (spvc-write-spv "sm86-fp64-flow" x m)
      (loop with at = 5 while (< at m)
            for w = (aref (sm86spv-words x) at)
            for len = (ash w -16) for op = (logand w #xFFFF)
            do (when (and (= op 17) (= (aref (sm86spv-words x) (+ at 1)) 10))
                 (setq has-f64 t))
               (incf at len))
      (spvc-check= "fp64-flow floats" (sm86spv-floats x) 1)
      (spvc-check= "fp64-flow cap-f64" has-f64 t)))

  ;; 2. Control flow: isetp, divergent bra, bssy/bsync, warpsync
  (let ((words (spvc-asm
                '((isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 1 :pred-dn 2)
                  (bssy)
                  (bra :target (:to :else) :pred 1 :pred-not 1)
                  (mov-ir :rd 10 :imm 11 :lanes 15)
                  (bra :target (:to :sync) :pred 7 :pred-not 0)
                  :else
                  (mov-ir :rd 10 :imm 22 :lanes 15)
                  :sync
                  (bsync)
                  (warpsync-rr)
                  (exit)))))
    (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (spvc-write-spv "sm86-ctrl-flow" x (sm86spv-translate x (length words) 0 1)))

  ;; 3. Vertex stage via SPH4 (attribute, vertex-id, position, varying, clip-distance)
  (let ((vs-sph (spvc-sph4 0 #x020C0481 6 #xF 10 #x80000000 13 #x000FF000 18 1))
        (vs-words (spvc-asm
                   '((ald :rd 4 :ra 255 :vtx 255 :addr #x80 :size 3)
                     (ald :rd 8 :ra 255 :vtx 255 :addr #x2FC :size 0)
                     (ast :ra 255 :data 4 :vtx 255 :addr #x70 :size 3)
                     (ast :ra 255 :data 4 :vtx 255 :addr #x80 :size 3)
                     (ast :ra 255 :data 8 :vtx 255 :addr #x2C0 :size 0)
                     (exit)))))
    (spvc-check= "vs setup" (sm86spv-setup-sph4 x vs-sph (gfx-code shade-stage vertex)) 1)
    (loop for w in vs-words for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (spvc-write-spv "sm86-vs-sph4" x (sm86spv-translate x (length vs-words) 0 0)))

  ;; 4. Dual vertex shader (VertexA + VertexB)
  (let ((va-sph (spvc-sph4 0 #x000C0481 6 #xF 13 #x0000F000))
        (vb-sph (spvc-sph4 0 #x020C0481 13 #x000F0000))
        (va-words (spvc-asm '((ald :rd 4 :ra 255 :vtx 255 :addr #x80 :size 3)
                              (ast :ra 255 :data 4 :vtx 255 :addr #x70 :size 3)
                              (exit))))
        (vb-words (spvc-asm '((ast :ra 255 :data 4 :vtx 255 :addr #x80 :size 3)
                              (exit)))))
    (spvc-check= "dual-vs setup" (sm86spv-setup-dual-vs x va-sph 0 (length va-words)
                                                        vb-sph (length va-words) (+ (length va-words) (length vb-words))) 1)
    (loop for w in (append va-words vb-words) for i from 0 do (setf (aref (sm86spv-code x) i) w))
    (spvc-write-spv "sm86-dual-vs-sph4" x (sm86spv-translate-parts x 0)))

  ;; 5. Fragment stage with smooth interpolation + bindless handle tracking
  (let ((fs-sph (spvc-sph4 0 #x000C5482 5 #x80000000 6 #xAA 18 #xF)))
    (flet ((run-fs (name items)
             (spvc-check= "fs setup" (sm86spv-setup-sph4 x fs-sph (gfx-code shade-stage fragment)) 1)
             (let ((words (spvc-asm items)))
               (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
               (let ((m (sm86spv-translate x (length words) 0 0)))
                 (spvc-write-spv name x m)
                 (aref (sm86spv-tex-bindless x) 0)))))
      ;; mov-cr -> txq-b
      (let ((tag (run-fs "sm86-btag-mov-cr"
                   '((mov-cr :rd 2 :cbuf-bank 3 :cbuf-offset #x40 :lanes 15)
                     (txq-b :rd 0 :ra 2 :rd2 255 :query 0 :mask 15)
                     (exit)))))
        (spvc-check= "mov-cr mode" (isa.sm86:sm86-btag-mode tag) 1)
        (spvc-check= "mov-cr bank" (isa.sm86:sm86-btag-bank1 tag) 3)
        (spvc-check= "mov-cr off" (isa.sm86:sm86-btag-off1 tag) #x10))
      ;; uldc -> mov-ur -> mov-rr -> tex-b
      (let ((tag (run-fs "sm86-btag-uldc-mov-ur"
                   '((uldc :urd 5 :bank 2 :offset #x20 :type 4)
                     (mov-ur :rd 6 :ub 5 :lanes 15)
                     (mov-rr :rd 7 :rb 6 :lanes 15)
                     (ipa :rd 4 :ra 0 :roff 255 :attr #x20)
                     (ipa :rd 5 :ra 0 :roff 255 :attr #x21)
                     (tex-b :rd 0 :ra 4 :rb 7 :rd2 2 :mask 15 :dim 1 :lod 0 :f16 0 :dc 0 :aoffi 0 :scr 0)
                     (exit)))))
        (spvc-check= "uldc+mov-ur+mov-rr mode" (isa.sm86:sm86-btag-mode tag) 1)
        (spvc-check= "uldc+mov-ur+mov-rr bank" (isa.sm86:sm86-btag-bank1 tag) 2)
        (spvc-check= "uldc+mov-ur+mov-rr off" (isa.sm86:sm86-btag-off1 tag) 8))
      ;; mov-ir -> ldc -> lop3-ri -> tld4-b
      (let ((tag (run-fs "sm86-btag-ldc-lop3"
                   '((mov-ir :rd 8 :imm #x10 :lanes 15)
                     (ldc :rd 9 :ra 8 :f54w5 1 :f38w16 #x10 :f73w3 4 :f78w2 0)
                     (lop3-ri :rd 6 :ra 9 :rb 255 :imm #x00100000 :lut #xFA)
                     (ipa :rd 4 :ra 0 :roff 255 :attr #x20)
                     (ipa :rd 5 :ra 0 :roff 255 :attr #x21)
                     (tld4-b :rd 0 :ra 4 :rb 6 :rd2 2 :mask 15 :dim 1 :comp 0 :f16 0 :dc 0 :aoffi 0 :scr 0)
                     (exit)))))
        (spvc-check= "ldc+lop3 mode" (isa.sm86:sm86-btag-mode tag) 4)
        (spvc-check= "ldc+lop3 bank" (isa.sm86:sm86-btag-bank1 tag) 1)
        (spvc-check= "ldc+lop3 off" (isa.sm86:sm86-btag-off1 tag) 8)
        (spvc-check= "ldc+lop3 imm" (isa.sm86:sm86-btag-imm tag) #x00100000))))

  ;; 6. Refusal checks
  (let ((bad-vs (spvc-sph4 0 #x020C0481 13 1)))
    (spvc-check= "bad vs sph4" (sm86spv-setup-sph4 x bad-vs (gfx-code shade-stage vertex)) 0)
    (spvc-check= "bad vs why" (sm86spv-why x) +spvxl-why-interface+))
  (let ((fs-sph (spvc-sph4 0 #x000C5482 5 #x80000000 6 #xAA 18 #xF)))
    (spvc-check= "fs setup for refusals" (sm86spv-setup-sph4 x fs-sph (gfx-code shade-stage fragment)) 1))
  (flet ((check-refusal (label items want-why)
           (let ((words (spvc-asm items)))
             (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
             (let ((m (sm86spv-translate x (length words) 0 0)))
               (unless (and (= m 0) (= (sm86spv-why x) want-why))
                 (error "~A: expected why=~D, got m=~D why=~D" label want-why m (sm86spv-why x)))))))
    (check-refusal "txq-b-unresolved" '((txq-b :rd 0 :ra 1 :rd2 255 :query 0 :mask 15) (exit)) +spvxl-why-texture+)
    (check-refusal "txq-u-unresolved" '((txq-u :rd 0 :ra 255 :rd2 255 :query 0 :mask 15 :ua 0) (exit)) +spvxl-why-texture+)
    (check-refusal "ldg-memory" '((ldg :rd 0 :ra 1 :kind 4 :e 0 :ue 0 :ur 63 :offset 0) (exit)) +spvxl-why-memory+)
    (check-refusal "stg-plan" '((stg :ra 1 :data 2 :kind 4 :e 0 :ue 0 :ur 63 :offset 0) (exit)) +spvxl-why-plan+)
    (check-refusal "hmma-unlisted" '((hmma) (exit)) +spvxl-why-unlisted+)
    (check-refusal "cbuf-cx-plan" '((mov-cr :rd 2 :cbuf-bank 0 :cbuf-offset 0 :cbuf-cx 1 :lanes 15) (exit)) +spvxl-why-plan+)
    (check-refusal "ipa-u-dyn-ua" '((ipa-u :rd 4 :ua 0 :attr #x20 :uidx 1 :roff 255 :pred-d 7) (exit)) +spvxl-why-plan+))
  ;; 7. FS IPA.U with URZ (ua=63)
  (let ((fs-sph (spvc-sph4 0 #x000C5482 5 #x80000000 6 #xAA 18 #xF)))
    (spvc-check= "fs setup for ipa-u" (sm86spv-setup-sph4 x fs-sph (gfx-code shade-stage fragment)) 1)
    (let ((words (spvc-asm
                  '((ipa-u :rd 0 :ua 63 :attr #x20 :uidx 1 :roff 255 :pred-d 7)
                    (ipa-u :rd 1 :ua 63 :attr #x21 :uidx 1 :roff 255 :pred-d 7)
                    (mov-ir :rd 2 :imm 0)
                    (mov-ir :rd 3 :imm #x3F800000)
                    (exit)))))
      (loop for w in words for i from 0 do (setf (aref (sm86spv-code x) i) w))
      (spvc-write-spv "sm86-fs-ipau" x (sm86spv-translate x (length words) 0 0)))))

(format t "PASS: sm86spvcore~%")
