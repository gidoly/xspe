;;;; enc.lisp - the x86-64 emitter's bytes, and the decoder against it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The expected bytes are the host assembler's (llvm-mc -x86-asm-syntax=intel
;;;; -show-encoding) for the instruction in each comment. Then every form is
;;;; emitted, decoded and emitted again from what the decoder read: the same
;;;; encoding data must take the bytes both ways.

(in-package :isa.x86)

(defvar *buf* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *checks* 0)
(defvar *failed* 0)

(defun bytes-of (end)
  (let ((l nil))
    (dotimes (i end) (push (aref *buf* i) l))
    (nreverse l)))

(defun check (what got want)
  (setq *checks* (+ *checks* 1))
  (unless (equal got want)
    (setq *failed* (+ *failed* 1))
    (format t "FAIL ~A: got ~{~2,'0X~^ ~}, want ~{~2,'0X~^ ~}~%" what got want)))

;; (emits "asm" form reg rm vvvv imm bytes...)
(defmacro emits (what form reg rm vvvv imm &rest bytes)
  `(check ,what (bytes-of (x86-emit *buf* 0 (x86-form-index ,form) ,reg ,rm ,vvvv ,imm)) ',bytes))

;; (emits-mem "asm" form reg base index scale disp vvvv imm bytes...)
(defmacro emits-mem (what form reg base index scale disp vvvv imm &rest bytes)
  `(check ,what (bytes-of (x86-emit-mem *buf* 0 (x86-form-index ,form) ,reg ,base ,index ,scale ,disp ,vvvv ,imm))
          ',bytes))

(emits "add rax, rcx" add.r/m64.r64 1 0 0 0 #x48 #x01 #xC8)
(emits "add edx, r9d" add.r/m32.r32 9 2 0 0 #x44 #x01 #xCA)
(emits "add al, sil" add.r/m8.r8 6 0 0 0 #x40 #x00 #xF0)
(emits "add rbx, 0x7f" add.r/m64.imm8 0 3 0 #x7F #x48 #x83 #xC3 #x7F)
(emits "add rbx, 0x12345678" add.r/m64.imm32 0 3 0 #x12345678 #x48 #x81 #xC3 #x78 #x56 #x34 #x12)
(emits "sub ax, cx" sub.r/m16.r16 1 0 0 0 #x66 #x29 #xC8)
(emits "imul rax, rcx, 5" imul.r64.r/m64.imm8 0 1 0 5 #x48 #x6B #xC1 #x05)
(emits "shl rax, cl" shl.r/m64.cl 0 0 0 0 #x48 #xD3 #xE0)
(emits "shl rax, 1" shl.r/m64.1 0 0 0 0 #x48 #xD1 #xE0)
(emits "bswap r12" bswap.r64 0 12 0 0 #x49 #x0F #xCC)
(emits "mov r8, 0x1122334455667788" mov.r64.imm64 0 8 0 #x1122334455667788
       #x49 #xB8 #x88 #x77 #x66 #x55 #x44 #x33 #x22 #x11)
(emits "lzcnt rax, rcx" lzcnt.r64.r/m64 0 1 0 0 #xF3 #x48 #x0F #xBD #xC1)
(emits "popcnt eax, ecx" popcnt.r32.r/m32 0 1 0 0 #xF3 #x0F #xB8 #xC1)
(emits "andn rax, rcx, rdx" andn.r64a.r64b.r/m64 0 2 1 0 #xC4 #xE2 #xF0 #xF2 #xC2)
(emits "pdep r8, r9, r10" pdep.r64a.r64b.r/m64 8 10 9 0 #xC4 #x42 #xB3 #xF5 #xC2)
(emits "rorx eax, ecx, 3" rorx.r32.r/m32.imm8 0 1 0 3 #xC4 #xE3 #x7B #xF0 #xC1 #x03)
(emits "shlx r11, r12, r13" shlx.r64a.r/m64.r64b 11 12 13 0 #xC4 #x42 #x91 #xF7 #xDC)
(emits "paddb xmm1, xmm2" paddb.xmm.xmm/m128 1 2 0 0 #x66 #x0F #xFC #xCA)
(emits "paddb xmm9, xmm10" paddb.xmm.xmm/m128 9 10 0 0 #x66 #x45 #x0F #xFC #xCA)
(emits "vpaddd ymm0, ymm1, ymm2" vpaddd.ymm.ymm.ymm/m256 0 2 1 0 #xC5 #xF5 #xFE #xC2)
(emits "vpaddd xmm8, xmm9, xmm10" vpaddd.xmm.xmm.xmm/m128 8 10 9 0 #xC4 #x41 #x31 #xFE #xC2)
(emits "addps xmm0, xmm1" addps.xmm.xmm/m128 0 1 0 0 #x0F #x58 #xC1)
(emits "pshufhw xmm0, xmm1, 0x1b" pshufhw.xmm.xmm/m128.imm8 0 1 0 #x1B #xF3 #x0F #x70 #xC1 #x1B)
(emits "vpblendvb xmm0, xmm1, xmm2, xmm3" vpblendvb.xmm.xmm.xmm/m128.xmm 0 2 1 #x30
       #xC4 #xE3 #x71 #x4C #xC2 #x30)
(emits "sete al" sete.r/m8 0 0 0 0 #x0F #x94 #xC0)
(emits "cmova rax, rcx" cmova.r64.r/m64 0 1 0 0 #x48 #x0F #x47 #xC1)
(emits "bt rax, 5" bt.r/m64.imm8 0 0 0 5 #x48 #x0F #xBA #xE0 #x05)
(emits "movzx eax, dil" movzx.r32.r/m8 0 7 0 0 #x40 #x0F #xB6 #xC7)
(emits "cdq" cdq 0 0 0 0 #x99)
(emits "cqo" cqo 0 0 0 0 #x48 #x99)
(emits "cbw" cbw 0 0 0 0 #x66 #x98)
(emits "vzeroupper" vzeroupper 0 0 0 0 #xC5 #xF8 #x77)
;; EVEX with embedded rounding (the forms of gen/avx512.lisp: registers only)
(emits "vaddsd xmm1, xmm2, xmm3, {rn-sae}" vaddsd.xmm.xmm.xmm.rn-sae 1 3 2 0 #x62 #xF1 #xEF #x18 #x58 #xCB)
(emits "vaddsd xmm9, xmm10, xmm3, {rz-sae}" vaddsd.xmm.xmm.xmm.rz-sae 9 3 10 0 #x62 #x71 #xAF #x78 #x58 #xCB)
(emits "vfmadd231sd xmm1, xmm2, xmm11, {rd-sae}" vfmadd231sd.xmm.xmm.xmm.rd-sae 1 11 2 0
       #x62 #xD2 #xED #x38 #xB9 #xCB)
(emits "vsqrtss xmm0, xmm1, xmm2, {ru-sae}" vsqrtss.xmm.xmm.xmm.ru-sae 0 2 1 0 #x62 #xF1 #x76 #x58 #x51 #xC2)
(emits "vcvtsd2si rax, xmm1, {rz-sae}" vcvtsd2si.r64.xmm.rz-sae 0 1 0 0 #x62 #xF1 #xFF #x78 #x2D #xC1)
(emits "vcvtsd2ss xmm1, xmm2, xmm3, {rd-sae}" vcvtsd2ss.xmm.xmm.xmm.rd-sae 1 3 2 0 #x62 #xF1 #xEF #x38 #x5A #xCB)
(emits "vcvtss2usi r10d, xmm9, {ru-sae}" vcvtss2usi.r32.xmm.ru-sae 10 9 0 0 #x62 #x51 #x7E #x58 #x79 #xD1)
(emits "vcvtsi2sd xmm1, xmm2, {rn-sae}, r9" vcvtsi2sd.xmm.xmm.r64.rn-sae 1 9 2 0 #x62 #xD1 #xEF #x18 #x2A #xC9)
(emits "vcvtsi2ss xmm1, xmm2, {rz-sae}, eax" vcvtsi2ss.xmm.xmm.r32.rz-sae 1 0 2 0 #x62 #xF1 #x6E #x78 #x2A #xC8)
(emits "vcvtusi2sd xmm1, xmm2, {ru-sae}, r9" vcvtusi2sd.xmm.xmm.r64.ru-sae 1 9 2 0 #x62 #xD1 #xEF #x58 #x7B #xC9)
;; an EVEX vector form with an immediate (avx512vl.lisp)
(emits "vpternlogd xmm1, xmm2, xmm3, 0xca" vpternlogd.xmm.xmm.xmm/m128.imm8 1 3 2 #xCA #x62 #xF3 #x6D #x08 #x25 #xCB #xCA)
(emits "vpternlogd xmm9, xmm10, xmm3, 0x96" vpternlogd.xmm.xmm.xmm/m128.imm8 9 3 10 #x96 #x62 #x73 #x2D #x08 #x25 #xCB #x96)
(emits "vpermi2b xmm0, xmm1, xmm2" vpermi2b.xmm.xmm.xmm/m128 0 2 1 0 #x62 #xF2 #x75 #x08 #x75 #xC2)
(emits "vpermi2b xmm7, xmm8, xmm15" vpermi2b.xmm.xmm.xmm/m128 7 15 8 0 #x62 #xD2 #x3D #x08 #x75 #xFF)
(emits-mem "add [rax], rcx" add.r/m64.r64 1 0 16 1 0 0 0 #x48 #x01 #x08)
(emits-mem "add [rsp + 8], rcx" add.r/m64.r64 1 4 16 1 8 0 0 #x48 #x01 #x4C #x24 #x08)
(emits-mem "add [rbp], rcx" add.r/m64.r64 1 5 16 1 0 0 0 #x48 #x01 #x4D #x00)
(emits-mem "add [r12 + 4*r13 + 0x1000], rcx" add.r/m64.r64 1 12 13 4 #x1000 0 0
           #x4B #x01 #x8C #xAC #x00 #x10 #x00 #x00)
(emits-mem "add [rip + 0x10], rcx" add.r/m64.r64 1 16 16 1 #x10 0 0 #x48 #x01 #x0D #x10 #x00 #x00 #x00)
(emits-mem "vpaddd ymm0, ymm1, [rax + 8*rbx - 8]" vpaddd.ymm.ymm.ymm/m256 0 0 3 8 -8 1 0
           #xC5 #xF5 #xFE #x44 #xD8 #xF8)
;; EVEX xmm16..xmm31 registers (R', V', X bits)
(emits "vpaddd xmm25, xmm18, xmm19" vpaddd.xmm.xmm.xmm/m128~2 25 19 18 0
       #x62 #x21 #x6D #x00 #xFE #xCB)
(emits-mem "vmovdqu32 xmm24, [r10 + 0x40]" vmovdqu32.xmm.xmm/m128 24 10 16 1 #x40 0 0
           #x62 #x41 #x7E #x08 #x6F #x82 #x40 #x00 #x00 #x00)
(emits-mem "movbe eax, [rcx]" movbe.r32.m32 0 1 16 1 0 0 0 #x0F #x38 #xF0 #x01)
(emits-mem "vpermi2b xmm9, xmm2, [r12 + 32]" vpermi2b.xmm.xmm.xmm/m128 9 12 16 1 32 2 0
           #x62 #x52 #x6D #x08 #x75 #x8C #x24 #x20 #x00 #x00 #x00)
(emits-mem "vpermi2b xmm15, xmm7, [rip + 0x1234]" vpermi2b.xmm.xmm.xmm/m128 15 16 16 1 #x1234 7 0
           #x62 #x72 #x45 #x08 #x75 #x3D #x34 #x12 #x00 #x00)

;;; the decoder accepts EVEX registers 16-31 (R', V', X), and takes no
;;; EVEX instruction a form does not model: an opmask, zeroing, a reserved
;;; bit set otherwise, no embedded rounding (EVEX.b clear): no form, where
;;; the bytes but that one bit are vaddsd xmm1, xmm2, xmm3, {rn-sae}'s
(let ((insn (make-x86-insn)))
  (dolist (c '(("R' (xmm17)" 17 3 2 #x62 #xE1 #xEF #x18 #x58 #xCB)
               ("V' (xmm18 the source)" 1 3 18 #x62 #xF1 #xEF #x10 #x58 #xCB)
               ("X (xmm19 the r/m)" 1 19 2 #x62 #xB1 #xEF #x18 #x58 #xCB)))
    (loop for b in (cddddr c) for k from 0 do (setf (aref *buf* k) b))
    (let ((form (x86-decode *buf* 0 insn)))
      (check (format nil "decode ~A" (first c))
             (list (if (< form 0) 'none (x86f-name (nth form (x86-form-list))))
                   (x86i-reg insn) (x86i-rm insn) (x86i-vvvv insn))
             (list 'vaddsd.xmm.xmm.xmm.rn-sae (second c) (third c) (fourth c)))))
  (dolist (c '(("an opmask k1" #x62 #xF1 #xEF #x19 #x58 #xCB) ("zeroing" #x62 #xF1 #xEF #x98 #x58 #xCB)
               ("P0[3] set" #x62 #xF9 #xEF #x18 #x58 #xCB) ("P1[2] clear" #x62 #xF1 #xEB #x18 #x58 #xCB)
               ("EVEX.b clear" #x62 #xF1 #xEF #x08 #x58 #xCB)))
    (loop for b in (cdr c) for k from 0 do (setf (aref *buf* k) b))
    (let ((form (x86-decode *buf* 0 insn)))
      (check (format nil "no form for ~A" (car c)) (list (if (< form 0) 'none (x86f-name (nth form (x86-form-list)))))
             '(none)))))

;;; every form: emitted (registers 9, 10, 3 and an immediate; memory for a
;;; memory-only r/m), decoded, emitted again from the decoder's fields. For an
;;; EVEX form with a memory operand, x86-emit-mem emits uncompressed disp32
;;; (mod=2) rather than compressed disp8*N ([SDM] Vol. 2A, 2.7.5). Verify
;;; that memory round-trip as well.
(let ((insn (make-x86-insn)) (round 0) (bad 0))
  (dolist (f (x86-form-list))
    (let* ((i (x86f-index f))
           (e (aref *x86-enc* i))
           (mem (= (x86e rmmem e) 1))
           (end (if mem
                    (x86-emit-mem *buf* 0 i 9 10 16 1 #x40 3 #x7F)
                    (x86-emit *buf* 0 i 9 10 3 #x7F)))
           (want (bytes-of end))
           (form (x86-decode *buf* 0 insn)))
      (setq round (+ round 1))
      (if (< form 0)
          (progn (setq bad (+ bad 1)) (format t "FAIL decode ~A: ~{~2,'0X~^ ~}~%" (x86f-name f) want))
          (let ((end2 (if (= (x86i-mem insn) 1)
                          (x86-emit-mem *buf* 0 form (x86i-reg insn) (x86i-base insn) (x86i-index insn)
                                        (x86i-scale insn) (x86i-disp insn) (x86i-vvvv insn) (x86i-imm insn))
                          (x86-emit *buf* 0 form (x86i-reg insn) (x86i-rm insn) (x86i-vvvv insn) (x86i-imm insn)))))
            (unless (and (= end2 end) (= (x86i-len insn) end) (equal (bytes-of end2) want))
              (setq bad (+ bad 1))
              (format t "FAIL round trip ~A as ~A: ~{~2,'0X~^ ~} -> ~{~2,'0X~^ ~}~%"
                      (x86f-name f) (x86f-name (nth form (x86-form-list))) want (bytes-of end2))))))
    (when (= (x86e evex (aref *x86-enc* (x86f-index f))) 1)
      ;; EVEX xmm16..xmm31 register round-trip for every EVEX form
      (let* ((i (x86f-index f))
             (e (aref *x86-enc* i))
             (ops (x86f-operands f))
             (reg-op (find-if (lambda (o) (eq (second o) :reg)) ops))
             (rm-op (find-if (lambda (o) (eq (second o) :rm)) ops))
             (vv-op (find-if (lambda (o) (eq (second o) :vvvv)) ops))
             (hreg (if (and reg-op (eq (third reg-op) 'vec)) 25 9))
             (hrm (if (and rm-op (eq (third rm-op) 'vec)) 19 10))
             (hvv (if (and vv-op (eq (third vv-op) 'vec)) 18 3))
             (mem (= (x86e rmmem e) 1))
             (end (if mem
                      (x86-emit-mem *buf* 0 i hreg 10 16 1 #x40 hvv #x7F)
                      (x86-emit *buf* 0 i hreg hrm hvv #x7F)))
             (want (bytes-of end))
             (form (x86-decode *buf* 0 insn)))
        (setq round (+ round 1))
        (if (< form 0)
            (progn (setq bad (+ bad 1)) (format t "FAIL evex high decode ~A: ~{~2,'0X~^ ~}~%" (x86f-name f) want))
            (let ((end2 (if (= (x86i-mem insn) 1)
                            (x86-emit-mem *buf* 0 form (x86i-reg insn) (x86i-base insn) (x86i-index insn)
                                          (x86i-scale insn) (x86i-disp insn) (x86i-vvvv insn) (x86i-imm insn))
                            (x86-emit *buf* 0 form (x86i-reg insn) (x86i-rm insn) (x86i-vvvv insn) (x86i-imm insn)))))
              (unless (and (= end2 end) (= (x86i-len insn) end) (equal (bytes-of end2) want))
                (setq bad (+ bad 1))
                (format t "FAIL evex high round trip ~A as ~A: ~{~2,'0X~^ ~} -> ~{~2,'0X~^ ~}~%"
                        (x86f-name f) (x86f-name (nth form (x86-form-list))) want (bytes-of end2)))))))
    (when (and (= (x86e evex (aref *x86-enc* (x86f-index f))) 1) (x86-mem-operand (x86f-operands f)))
      (let* ((i (x86f-index f))
             (end (x86-emit-mem *buf* 0 i 9 10 16 1 #x40 3 #x7F))
             (want (bytes-of end))
             (form (x86-decode *buf* 0 insn)))
        (setq round (+ round 1))
        (cond ((< form 0)
               (setq bad (+ bad 1))
               (format t "FAIL evex mem decode ~A: ~{~2,'0X~^ ~}~%" (x86f-name f) want))
              ((not (and (= (x86i-mem insn) 1) (= (x86i-disp insn) #x40)))
               (setq bad (+ bad 1))
               (format t "FAIL evex mem fields ~A: mem=~D disp=~D~%"
                       (x86f-name f) (x86i-mem insn) (x86i-disp insn)))
              (t (let ((end2 (x86-emit-mem *buf* 0 form (x86i-reg insn) (x86i-base insn) (x86i-index insn)
                                           (x86i-scale insn) (x86i-disp insn) (x86i-vvvv insn) (x86i-imm insn))))
                   (unless (and (= end2 end) (= (x86i-len insn) end) (equal (bytes-of end2) want))
                     (setq bad (+ bad 1))
                     (format t "FAIL evex mem round trip ~A as ~A: ~{~2,'0X~^ ~} -> ~{~2,'0X~^ ~}~%"
                             (x86f-name f) (x86f-name (nth form (x86-form-list))) want (bytes-of end2)))))))))
  (setq *checks* (+ *checks* round) *failed* (+ *failed* bad)))

(format t "~D checks, ~D failed~%" *checks* *failed*)
(unless (= *failed* 0) (error "~D x86 encoding checks failed" *failed*))
