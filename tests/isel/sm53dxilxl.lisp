;;;; sm53dxilxl.lisp - SM53 run-time DXIL translator tests (isel_sm53dxil_xl, isel_sm53dxil_val).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instantiates DEFINE-DXIL-TRANSLATOR for SM53 (compute harness, :any-nan
;;;; MUFU/FFMA, and VS/PS stage I/O), translates representative kernels
;;;; (ALU, CBV, floats, loops, BRX, CAL/RET, dynamic SSY/SYNC, KIL, VS/PS),
;;;; verifies DXBC headers and expected refusals, and optionally writes .dxo
;;;; files for dxc -dumpbin and dxil.dll validation.

(in-package :isel)

(defvar *sm53dxil-out-dir* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx-prog (items)
    (isa.sm53::sm53-program
     (mapcar (lambda (it)
               (if (symbolp it)
                   it
                   (cons (intern (symbol-name (car it)) :isa.sm53) (cdr it))))
             items))))

(define-dxil-translator sm53dxl :isa isa.sm53::sm53
  :hosts (:dxil-float-flush :dxil-float)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384))
  :names (isa.sm53::exit
          isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
          isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i isa.sm53::iadd3-r
          isa.sm53::lop3-c isa.sm53::lop32i
          isa.sm53::sel-r isa.sm53::iset-r isa.sm53::iset-i isa.sm53::imnmx-r
          isa.sm53::shl-i isa.sm53::shr-i isa.sm53::shf-li isa.sm53::shf-ri
          isa.sm53::iscadd-r isa.sm53::popc-r isa.sm53::imul-r isa.sm53::imad-r
          isa.sm53::icmp-r isa.sm53::i2i-r isa.sm53::pset isa.sm53::r2p-i
          isa.sm53::bra isa.sm53::brx isa.sm53::ssy isa.sm53::sync isa.sm53::pbk isa.sm53::brk
          isa.sm53::cal isa.sm53::ret isa.sm53::kil
          isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fmul-r
          isa.sm53::fset-r isa.sm53::fcmp-r isa.sm53::rro-r
          isa.sm53::f2f-r isa.sm53::f2i-r
          isa.sm53::nop isa.sm53::depbar))

(define-dxil-translator sm53dxla :isa isa.sm53::sm53
  :hosts (:dxil-float-any)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384))
  :names (isa.sm53::exit isa.sm53::mov32i isa.sm53::fadd-r isa.sm53::mufu isa.sm53::ffma-r))

(define-dxil-translator sm53dio :isa isa.sm53::sm53
  :hosts (:dxil-float-flush :dxil-float)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :io (:in isa.sm53::ain :out isa.sm53::aout :handles isa.sm53::th)
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384))
  :names (isa.sm53::exit isa.sm53::mov32i isa.sm53::mov-c isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fmul-r
          isa.sm53::lop32i isa.sm53::ald isa.sm53::ast isa.sm53::ipa isa.sm53::kil
          isa.sm53::texs isa.sm53::tlds isa.sm53::txq isa.sm53::tld4s))

(defun dx-u32-le (buf off)
  (logior (aref buf off) (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16) (ash (aref buf (+ off 3)) 24)))

(defun dx-check-container (name bytes len)
  (when (< len 64)
    (error "~A: too short (~D bytes)" name len))
  (unless (= (dx-u32-le bytes 0) isa.dxil::+dxil-dxbc-magic+)
    (error "~A: bad DXBC magic ~X" name (dx-u32-le bytes 0)))
  (unless (= (dx-u32-le bytes 24) len)
    (error "~A: length mismatch ~D vs ~D" name (dx-u32-le bytes 24) len))
  (unless (= (dx-u32-le bytes 28) 5)
    (error "~A: expected 5 DXBC parts, got ~D" name (dx-u32-le bytes 28)))
  (when *sm53dxil-out-dir*
    (with-open-file (f (format nil "~A/~A.dxo" *sm53dxil-out-dir* name)
                       :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (dotimes (i len) (write-byte (aref bytes i) f))))
  t)

(defun dx-run-case (name xl items &key (harness 1))
  (let* ((words (dx-prog items))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxl-code xl) i) (aref words i)))
    (let ((len (sm53dxl-translate xl n 0 harness)))
      (when (= len 0)
        (error "~A: failed why=~D pc=~D op=~D" name (sm53dxl-why xl) (sm53dxl-fail-pc xl) (sm53dxl-fail-op xl)))
      (dx-check-container name (sm53dxl-words xl) len)
      (format t "~A: ok (~D bytes, env ~D, dyn ~D)~%" name len (sm53dxl-env xl) (sm53dxl-any-dynamic xl)))))

(let ((xl (make-sm53dxl-xl))
      (xla (make-sm53dxla-xl))
      (xio (make-sm53dio-xl)))
  ;; 1. Compute harness cases (ALU, CBV, floats, loops, BRX, CAL/RET, dynamic SSY/SYNC)
  (dx-run-case "cs-alu" xl
               '((mov32i :rd 1 :imm32 10)
                 (iadd-i :rd 2 :ra 1 :imm 5)
                 (iset-i :rd 4 :ra 2 :imm 10 :cmp 4 :bf 0 :pred-s 7)
                 (r2p-i :ra 4 :imm 1 :flags 0 :byte-sel 0)
                 (iadd-i :rd 3 :ra 2 :imm 7 :pred 0)
                 (exit)))
  (dx-run-case "cs-cbuf" xl
               '((mov-c :rd 0 :cbuf-bank 0 :cbuf-offset 8 :mask 15)
                 (iadd-c :rd 1 :ra 0 :cbuf-bank 1 :cbuf-offset 4)
                 (fadd-c :rd 2 :ra 1 :cbuf-bank 0 :cbuf-offset 12)
                 (exit)))
  (dx-run-case "cs-floats" xl
               '((fadd-r :rd 2 :ra 0 :rb 1 :ftz 1)
                 (fmul-r :rd 3 :ra 2 :rb 0 :fmz 1)
                 (rro-r :rd 4 :rb 3)
                 (fset-r :rd 5 :ra 3 :rb 0 :cmp 2 :bf 0 :pred-s 7 :ftz 1)
                 (f2f-r :rd 6 :rb 3 :src-fmt 2 :dst-fmt 2 :ftz 1)
                 (f2i-r :rd 7 :rb 3 :ftz 1)
                 (exit)))
  (dx-run-case "cs-floats-pres" xl
               '((fadd-r :rd 2 :ra 0 :rb 1)
                 (fmul-r :rd 3 :ra 2 :rb 0)
                 (fset-r :rd 4 :ra 3 :rb 0 :cmp 2 :bf 1 :pred-s 7)
                 (fcmp-r :rd 5 :ra 3 :rb 0 :rc 2 :cmp 2)
                 (f2i-r :rd 6 :rb 3)
                 (exit)))
  (dx-run-case "cs-loop" xl
               '((mov32i :rd 1 :imm32 0)
                 :loop
                 (iadd-i :rd 1 :ra 1 :imm 1)
                 (iset-i :rd 4 :ra 1 :imm 4 :cmp 1 :bf 0 :pred-s 7)
                 (r2p-i :ra 4 :imm 1 :flags 0 :byte-sel 0)
                 (bra :target (:to :loop) :pred 0)
                 (exit)))
  (dx-run-case "cs-cal-ret" xl
               '((cal :target (:to :sub))
                 (exit)
                 :sub
                 (iadd-i :rd 0 :ra 0 :imm 1)
                 (ret)))
  (dx-run-case "cs-dyn-ssy" xl
               '((ssy :target (:to :join) :pred 0)
                 (iadd-i :rd 0 :ra 0 :imm 1)
                 (sync)
                 :join
                 (iadd-i :rd 1 :ra 0 :imm 2)
                 (exit)))
  (dx-run-case "cs-brx" xl
               '(:start
                 (mov32i :rd 2 :imm32 (:to :case0))
                 (mov32i :rd 2 :imm32 (:to :case1) :pred 0)
                 (brx :ra 2 :target (:to :start))
                 :case0
                 (mov32i :rd 0 :imm32 100)
                 (exit)
                 :case1
                 (mov32i :rd 0 :imm32 200)
                 (exit)))

  ;; 2. :dxil-float-any (MUFU + FFMA)
  (let* ((words (dx-prog '((mov32i :rd 0 :imm32 #x3F800000)
                           (mufu :rd 1 :ra 0 :fn 3)
                           (ffma-r :rd 2 :ra 1 :rb 0 :rc 0)
                           (exit))))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxla-code xla) i) (aref words i)))
    (let ((len (sm53dxla-translate xla n 0 1)))
      (when (= len 0) (error "cs-any: failed why=~D" (sm53dxla-why xla)))
      (dx-check-container "cs-any" (sm53dxla-words xla) len)
      (format t "cs-any: ok (~D bytes, relaxed ~D)~%" len (sm53dxla-relaxed xla))))

  ;; 3. Stage I/O: Vertex Shader and Pixel Shader (with KIL discard)
  (let ((f (sm53dio-iface xio)))
    ;; VS: attribute 0 (0x80..0x8C) -> position (0x70..0x7C) & varying 0 (0x80..0x84)
    (shade-iface-reset f (gfx-code shade-stage vertex))
    (setf (sm53dio-stage xio) (sif-stage f) (sm53dio-parts xio) 1)
    (shade-iface-input f 0 (gfx-code shade-slot attribute) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0)
    (dotimes (i 256) (setf (aref (sm53dio-in-map xio) i) 0 (aref (sm53dio-in-scale xio) i) 0))
    (dotimes (i 128) (setf (aref (sm53dio-out-word xio) i) 0 (aref (sm53dio-out-reg xio) i) 0))
    (dotimes (c 4)
      (setf (aref (sm53dio-in-map xio) (+ 32 c)) (+ 1 c)
            (aref (sm53dio-out-word xio) c) (+ 1 28 c)
            (aref (sm53dio-out-word xio) (+ 4 c)) (+ 1 32 c)))
    (let* ((words (dx-prog '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                             (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                             (fadd-c :rd 4 :ra 0 :cbuf-bank 0 :cbuf-offset 8)
                             (ast :rd 4 :ra 255 :offset #x80 :size 0 :rc 255)
                             (exit))))
           (n (length words)))
      (dotimes (i n) (setf (aref (sm53dio-code xio) i) (aref words i)))
      (let ((len (sm53dio-translate xio n 0 0)))
        (when (= len 0) (error "vs-stage: failed why=~D" (sm53dio-why xio)))
        (dx-check-container "vs-stage" (sm53dio-words xio) len)
        (format t "vs-stage: ok (~D bytes)~%" len)))

    ;; PS: varying 0 (0x80..0x84) -> SV_Target0 from R0-R3, with conditional KIL
    (shade-iface-reset f (gfx-code shade-stage fragment))
    (setf (sm53dio-stage xio) (sif-stage f) (sm53dio-parts xio) 1)
    (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot varying) 0 (gfx-code shade-interp smooth))
    (shade-iface-output f 0 (gfx-code shade-slot color) 0)
    (dotimes (i 256) (setf (aref (sm53dio-in-map xio) i) 0 (aref (sm53dio-in-scale xio) i) 0))
    (dotimes (i 128) (setf (aref (sm53dio-out-word xio) i) 0 (aref (sm53dio-out-reg xio) i) 0))
    (dotimes (c 4)
      (setf (aref (sm53dio-in-map xio) (+ 28 c)) (+ 1 c)
            (aref (sm53dio-in-map xio) (+ 32 c)) (+ 1 4 c)
            (aref (sm53dio-out-reg xio) c) (+ 1 c)))
    (let* ((words (dx-prog '((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                             (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                             (mov32i :rd 2 :imm32 0)
                             (mov32i :rd 3 :imm32 #x3F800000)
                             (kil :pred 0)
                             (exit))))
           (n (length words)))
      (dotimes (i n) (setf (aref (sm53dio-code xio) i) (aref words i)))
      (let ((len (sm53dio-translate xio n 0 0)))
        (when (= len 0) (error "ps-stage: failed why=~D" (sm53dio-why xio)))
        (dx-check-container "ps-stage" (sm53dio-words xio) len)
        (format t "ps-stage: ok (~D bytes)~%" len)))

    ;; PS texture emission: texs (2D sample, 2D depth compare), tlds (textureLoad), txq (getDimensions), tld4s (gather)
    (setf (sm53dio-unit-base xio) 0 (sm53dio-unit-count xio) 16)
    (dolist (tc '(("ps-texs-2d"
                   ((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                    (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                    (texs :rd 0 :ra 0 :rb 1 :rd2 2 :offset 0 :swz 4 :ttype 1 :fp32 1)
                    (exit)))
                  ("ps-texs-dc"
                   ((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                    (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                    (ipa :rd 4 :ra 255 :attr #x88 :mode 0 :pred-d 7)
                    (texs :rd 0 :ra 0 :rb 4 :rd2 2 :offset 0 :swz 4 :ttype 4 :fp32 1)
                    (exit)))
                  ("ps-tlds"
                   ((mov32i :rd 4 :imm32 1)
                    (mov32i :rd 5 :imm32 2)
                    (tlds :rd 0 :ra 4 :rb 5 :rd2 2 :offset 0 :swz 4 :ttype 2 :fp32 1)
                    (exit)))
                  ("ps-txq"
                   ((mov32i :rd 4 :imm32 0)
                    (txq :rd 0 :ra 4 :offset 0 :query 1 :mask #xF)
                    (exit)))
                  ("ps-tld4s"
                   ((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                    (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                    (tld4s :rd 0 :ra 0 :rb 1 :rd2 2 :offset 0 :swz 4 :comp 0 :dc 0 :f16 0)
                    (exit)))))
      (let* ((tname (first tc))
             (words (dx-prog (second tc)))
             (n (length words)))
        (dotimes (i n) (setf (aref (sm53dio-code xio) i) (aref words i)))
        (let ((len (sm53dio-translate xio n 0 0)))
          (when (= len 0) (error "~A: failed why=~D" tname (sm53dio-why xio)))
          (dx-check-container tname (sm53dio-words xio) len)
          (format t "~A: ok (~D bytes, tex-used ~X)~%" tname len (sm53dio-tex-used xio))))))

  ;; 4. Expected refusal checks (word 0 is SM53 scheduling word; word 1 = 0 is invalid encoding)
  (setf (aref (sm53dxl-code xl) 0) 0 (aref (sm53dxl-code xl) 1) 0)
  (unless (and (= (sm53dxl-translate xl 2 0 1) 0) (= (sm53dxl-why xl) +dxilxl-why-encoding+))
    (error "expected encoding refusal"))
  (let ((words (dx-prog '((ldg :rd 0 :ra 2 :rc 255 :offset 0) (exit)))))
    (dotimes (i (length words)) (setf (aref (sm53dxl-code xl) i) (aref words i)))
    (unless (and (= (sm53dxl-translate xl (length words) 0 1) 0) (= (sm53dxl-why xl) +dxilxl-why-unlisted+))
      (error "expected unlisted refusal")))
  (let ((words (dx-prog '((mov32i :rd 0 :imm32 1)))))
    (dotimes (i (length words)) (setf (aref (sm53dxl-code xl) i) (aref words i)))
    (unless (and (= (sm53dxl-translate xl (length words) 0 1) 0) (= (sm53dxl-why xl) +dxilxl-why-open+))
      (error "expected open refusal")))
  (format t "sm53dxilxl refusals: ok~%"))
