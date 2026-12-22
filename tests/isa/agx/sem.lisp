;;;; sem.lisp - concrete execution tests covering all AGX shader semantics (conversions, FP ALU,
;;;;            shifts, transcendentals, derivatives, float CF, calls/traps, subgroups, atomics,
;;;;            local/stack/spill memory, barriers/doorbell, vertex/fragment/tile/texture ops).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.agx)

(defparameter *ok* 0)
(defparameter *fail* 0)

(defun chk (label got want)
  (if (= got want)
      (incf *ok*)
      (progn (incf *fail*)
             (format t "FAIL ~A: got #x~X (~D), want #x~X (~D)~%" label got got want want))))

(defun chk-f32-close (label got want tol)
  (let* ((a (bits-f32 (logand got #xFFFFFFFF)))
         (b (bits-f32 (logand want #xFFFFFFFF)))
         (d (abs (- a b))))
    (if (<= d tol)
        (incf *ok*)
        (progn (incf *fail*)
               (format t "FAIL ~A: got ~F (#x~8,'0X), want ~F (#x~8,'0X), diff ~G > ~G~%"
                       label a got b want d tol)))))

(defun enc (name &rest args)
  (cons (apply #'agx-encode-ct name args) (agx-word-bytes name)))

(defun put-code (va insns)
  (let ((at va))
    (dolist (p insns at)
      (let ((w (car p)) (n (cdr p)))
        (dotimes (i n) (agx-vm-write (+ at i) 1 (ldb (byte 8 (* 8 i)) w)))
        (incf at n)))))

(defun reset-env (&optional (nlanes 1))
  (agx-dev-reset)
  (setq *agx-bos* nil *agx-bo-next* 0)
  (let ((bo (host-agx-bo-new #x40000)))
    (agx-vm-bind #x100000000 #x40000 bo 0))
  (dotimes (l +agx-simd+)
    (agx-thread-reset (aref *agx-lanes* l)))
  (dotimes (k 512) (setf (aref *agx-uniforms* k) 0))
  (dotimes (k 65536) (setf (aref *agx-local-mem* k) 0))
  (dotimes (k 131072) (setf (aref *agx-stack* k) 0))
  (dotimes (k 8192) (setf (aref *agx-spill* k) 0))
  (dotimes (k 128) (setf (aref *agx-ts* k) 0 (aref *agx-ss* k) 0))
  (dotimes (k 1024) (setf (aref *agx-tile-mem* k) 0))
  (dotimes (k 2048) (setf (aref *agx-varyings* k) 0))
  (dotimes (k 768) (setf (aref *agx-cf* k) 0))
  (dotimes (l nlanes)
    (let ((cpu (aref *agx-lanes* l)))
      (setf (agx-live cpu) 1 (agx-exec cpu) 1))))

(defun run-prog (insns &key (lanes 1) setup (code-va #x100001000) (append-stop t))
  (reset-env lanes)
  (when setup (funcall setup))
  (put-code code-va (if append-stop (append insns (list (enc "stop"))) insns))
  (agx-run-simdgroup code-va 2000))

(defun gpr32 (lane half) (agx-gpr-read (aref *agx-lanes* lane) half 2))
(defun gpr16 (lane half) (agx-gpr-read (aref *agx-lanes* lane) half 1))
(defun set-gpr32 (lane half v) (agx-gpr-write (aref *agx-lanes* lane) half 2 v))
(defun set-gpr16 (lane half v) (agx-gpr-write (aref *agx-lanes* lane) half 1 v))

;;; ---- 1. Conversions (10)

(let ((r (run-prog
           (list (enc "u8_to_f"  :dests '((:reg 2 :size32 1)) :srcs '((:reg 0 :size32 0)) :mods '(("round" 1)))
                 (enc "s8_to_f"  :dests '((:reg 4 :size32 1)) :srcs '((:reg 0 :size32 0)) :mods '(("round" 1)))
                 (enc "u16_to_f" :dests '((:reg 6 :size32 1)) :srcs '((:reg 1 :size32 0)) :mods '(("round" 1)))
                 (enc "s16_to_f" :dests '((:reg 8 :size32 1)) :srcs '((:reg 1 :size32 0)) :mods '(("round" 1)))
                 (enc "u32_to_f" :dests '((:reg 10 :size32 1)) :srcs '((:reg 12 :size32 1)) :mods '(("round" 1)))
                 (enc "s32_to_f" :dests '((:reg 14 :size32 1)) :srcs '((:reg 16 :size32 1)) :mods '(("round" 1)))
                 (enc "f_to_u16" :dests '((:reg 18 :size32 0)) :srcs '((:reg 20 :size32 1)) :mods '(("round" 0)))
                 (enc "f_to_s16" :dests '((:reg 19 :size32 0)) :srcs '((:reg 22 :size32 1)) :mods '(("round" 1)))
                 (enc "f_to_u32" :dests '((:reg 24 :size32 1)) :srcs '((:reg 20 :size32 1)) :mods '(("round" 1)))
                 (enc "f_to_s32" :dests '((:reg 26 :size32 1)) :srcs '((:reg 22 :size32 1)) :mods '(("round" 0))))
           :setup (lambda ()
                    (set-gpr16 0 0 #x00FE)           ; u8=254, s8=-2
                    (set-gpr16 0 1 #xFFF6)           ; u16=65526, s16=-10
                    (set-gpr32 0 12 1000)            ; u32=1000
                    (set-gpr32 0 16 #xFFFFFFD6)      ; s32=-42
                    (set-gpr32 0 20 (fconst :f32 12.75))
                    (set-gpr32 0 22 (fconst :f32 -7.75))))))
  (chk "conv/rc" r 0)
  (chk "u8_to_f"  (gpr32 0 2)  (fconst :f32 254.0))
  (chk "s8_to_f"  (gpr32 0 4)  (fconst :f32 -2.0))
  (chk "u16_to_f" (gpr32 0 6)  (fconst :f32 65526.0))
  (chk "s16_to_f" (gpr32 0 8)  (fconst :f32 -10.0))
  (chk "u32_to_f" (gpr32 0 10) (fconst :f32 1000.0))
  (chk "s32_to_f" (gpr32 0 14) (fconst :f32 -42.0))
  (chk "f_to_u16/rtz" (gpr16 0 18) 12)
  (chk "f_to_s16/rne" (gpr16 0 19) (ldb (byte 16 0) -8))
  (chk "f_to_u32/rne" (gpr32 0 24) 13)
  (chk "f_to_s32/rtz" (gpr32 0 26) (ldb (byte 32 0) -7)))

;;; ---- 2. High-half shift/bitfield (3)

(let ((r (run-prog
           (list (enc "shlhi" :dests '((:reg 6 :size32 1))
                              :srcs '((:reg 0 :size32 1) (:reg 2 :size32 1) (:imm 36))
                              :imms '(("bitmask" 0)))
                 (enc "shrhi" :dests '((:reg 8 :size32 1))
                              :srcs '((:reg 0 :size32 1) (:reg 2 :size32 1) (:imm 28))
                              :imms '(("bitmask" 16)))
                 (enc "asrh"  :dests '((:reg 10 :size32 1))
                              :srcs '((:reg 0 :size32 1) (:reg 4 :size32 1) (:imm 4))
                              :imms '(("bitmask" 0))))
           :setup (lambda ()
                    (set-gpr32 0 0 #x12345678)
                    (set-gpr32 0 2 #x000000AB)
                    (set-gpr32 0 4 #x80000000)))))
  (chk "shift/rc" r 0)
  (chk "shlhi" (gpr32 0 6) #x00000AB8)
  (chk "shrhi" (gpr32 0 8) #x12340AB0)
  (chk "asrh"  (gpr32 0 10) #x01234567))

;;; ---- 3. Float binary and ternary ALU (6)

(let ((r (run-prog
           (list (enc "fadd" :dests '((:reg 6 :size32 1))
                             :srcs '((:reg 0 :size32 1) (:fimm #x38)) ; 2.5 + 1.5 = 4.0
                             :mods '(("saturate" 0)))
                 (enc "fmul" :dests '((:reg 8 :size32 1))
                             :srcs '((:reg 0 :size32 1 :neg 1) (:reg 2 :size32 1 :abs 1)) ; -2.5 * |-3.0| = -7.5
                             :mods '(("saturate" 0)))
                 (enc "ffma" :dests '((:reg 10 :size32 1))
                             :srcs '((:reg 0 :size32 1) (:reg 2 :size32 1) (:reg 4 :size32 1)) ; 2.5 * -3.0 + 8.0 = 0.5
                             :mods '(("saturate" 1)))
                 (enc "hadd" :dests '((:reg 12))
                             :srcs '((:reg 14) (:fimm #x30)) ; 1.5h + 1.0h = 2.5h
                             :mods '(("saturate" 0)))
                 (enc "hmul" :dests '((:reg 13))
                             :srcs '((:reg 14) (:reg 15)) ; 1.5h * 2.0h = 3.0h -> sat 1.0h
                             :mods '(("saturate" 1)))
                 (enc "hfma" :dests '((:reg 16))
                             :srcs '((:reg 14) (:reg 15) (:fimm #xB0)) ; 1.5h * 2.0h + (-1.0h) = 2.0h
                             :mods '(("saturate" 0))))
           :setup (lambda ()
                    (set-gpr32 0 0 (fconst :f32 2.5))
                    (set-gpr32 0 2 (fconst :f32 -3.0))
                    (set-gpr32 0 4 (fconst :f32 8.0))
                    (set-gpr16 0 14 (fconst :f16 1.5))
                    (set-gpr16 0 15 (fconst :f16 2.0))))))
  (chk "falu/rc" r 0)
  (chk "fadd" (gpr32 0 6)  (fconst :f32 4.0))
  (chk "fmul" (gpr32 0 8)  (fconst :f32 -7.5))
  (chk "ffma" (gpr32 0 10) (fconst :f32 0.5))
  (chk "hadd" (gpr16 0 12) (fconst :f16 2.5))
  (chk "hmul/sat" (gpr16 0 13) (fconst :f16 1.0))
  (chk "hfma" (gpr16 0 16) (fconst :f16 2.0)))

;;; ---- 4. Integer unary & bit interleave (4)

(let ((r (run-prog
           (list (enc "bitrev" :dests '((:reg 4 :size32 1)) :srcs '((:reg 0 :size32 1)))
                 (enc "popcnt" :dests '((:reg 6 :size32 1)) :srcs '((:reg 0 :size32 1)))
                 (enc "ffs"    :dests '((:reg 8 :size32 1)) :srcs '((:reg 0 :size32 1)))
                 (enc "ffs"    :dests '((:reg 10 :size32 1)) :srcs '((:imm 0)))
                 (enc "intl"   :dests '((:reg 12 :size32 1)) :srcs '((:reg 2 :size32 0) (:reg 3 :size32 0))))
           :setup (lambda ()
                    (set-gpr32 0 0 #x00F00005) ; bitrev=#xA0000F00, popcnt=6, msb=23
                    (set-gpr16 0 2 #x0005)     ; 0101 -> even bits #x11
                    (set-gpr16 0 3 #x000A))))) ; 1010 -> odd bits  #x88 -> intl=#x99
  (chk "iunop/rc" r 0)
  (chk "bitrev" (gpr32 0 4) #xA0000F00)
  (chk "popcnt" (gpr32 0 6) 6)
  (chk "ffs"    (gpr32 0 8) 23)
  (chk "ffs/0"  (gpr32 0 10) #xFFFFFFFF)
  (chk "intl"   (gpr32 0 12) #x00000099))

;;; ---- 5. Float unary & quad derivatives (13)

(let ((r (run-prog
           (list (enc "floor"  :dests '((:reg 4 :size32 1))  :srcs '((:reg 0 :size32 1)) :mods '(("saturate" 0)))
                 (enc "ceil"   :dests '((:reg 6 :size32 1))  :srcs '((:reg 0 :size32 1)) :mods '(("saturate" 0)))
                 (enc "trunc"  :dests '((:reg 8 :size32 1))  :srcs '((:reg 0 :size32 1)) :mods '(("saturate" 0)))
                 (enc "rint"   :dests '((:reg 10 :size32 1)) :srcs '((:reg 0 :size32 1)) :mods '(("saturate" 0)))
                 (enc "rcp"    :dests '((:reg 12 :size32 1)) :srcs '((:reg 2 :size32 1)) :mods '(("saturate" 0)))
                 (enc "rsqrt"  :dests '((:reg 14 :size32 1)) :srcs '((:reg 2 :size32 1)) :mods '(("saturate" 0)))
                 (enc "rsqrts" :dests '((:reg 16 :size32 1)) :srcs '((:fimm #x00))       :mods '(("saturate" 0)))
                 (enc "rsqrts" :dests '((:reg 18 :size32 1)) :srcs '((:reg 2 :size32 1)) :mods '(("saturate" 0)))
                 (enc "log2"   :dests '((:reg 20 :size32 1)) :srcs '((:reg 2 :size32 1)) :mods '(("saturate" 0)))
                 (enc "exp2"   :dests '((:reg 22 :size32 1)) :srcs '((:reg 24 :size32 1)) :mods '(("saturate" 0)))
                 ;; sin(3*pi/4) = sin(1.5 quadrants) = +sqrt(2)/2 via sinr -> sinc -> fmul
                 (enc "sinr"   :dests '((:reg 26 :size32 1)) :srcs '((:reg 28 :size32 1)) :mods '(("saturate" 0)))
                 (enc "sinc"   :dests '((:reg 30 :size32 1)) :srcs '((:reg 26 :size32 1)) :mods '(("saturate" 0)))
                 (enc "fmul"   :dests '((:reg 32 :size32 1)) :srcs '((:reg 30 :size32 1) (:reg 26 :size32 1))
                               :mods '(("saturate" 0)))
                 ;; quad finite differences across lanes 0..3
                 (enc "dfdx"   :dests '((:reg 34 :size32 1)) :srcs '((:reg 38 :size32 1)) :mods '(("saturate" 0)))
                 (enc "dfdy"   :dests '((:reg 36 :size32 1)) :srcs '((:reg 38 :size32 1)) :mods '(("saturate" 0))))
           :lanes 4
           :setup (lambda ()
                    (set-gpr32 0 0 (fconst :f32 -2.75))
                    (set-gpr32 0 2 (fconst :f32 4.0))
                    (set-gpr32 0 24 (fconst :f32 3.0))
                    (set-gpr32 0 28 (fconst :f32 1.5)) ; 1.5 quadrants = 135 deg -> sinr = 0.5 -> sin = 0.70710677
                    ;; quad values: lane0=1.0, lane1=4.0, lane2=10.0, lane3=15.0
                    (set-gpr32 0 38 (fconst :f32 1.0))
                    (set-gpr32 1 38 (fconst :f32 4.0))
                    (set-gpr32 2 38 (fconst :f32 10.0))
                    (set-gpr32 3 38 (fconst :f32 15.0))))))
  (chk "funop/rc" r 0)
  (chk "floor"  (gpr32 0 4)  (fconst :f32 -3.0))
  (chk "ceil"   (gpr32 0 6)  (fconst :f32 -2.0))
  (chk "trunc"  (gpr32 0 8)  (fconst :f32 -2.0))
  (chk "rint"   (gpr32 0 10) (fconst :f32 -3.0))
  (chk "rcp"    (gpr32 0 12) (fconst :f32 0.25))
  (chk "rsqrt"  (gpr32 0 14) (fconst :f32 0.5))
  (chk "rsqrts/0" (gpr32 0 16) (fconst :f32 0.0))
  (chk "rsqrts/4" (gpr32 0 18) (fconst :f32 0.5))
  (chk-f32-close "log2" (gpr32 0 20) (fconst :f32 2.0) 1.0e-5)
  (chk-f32-close "exp2" (gpr32 0 22) (fconst :f32 8.0) 1.0e-5)
  (chk "sinr" (gpr32 0 26) (fconst :f32 0.5))
  (chk-f32-close "sinr+sinc" (gpr32 0 32) (fconst :f32 0.70710677) 1.0e-5)
  (chk "dfdx/0" (gpr32 0 34) (fconst :f32 3.0))
  (chk "dfdx/2" (gpr32 2 34) (fconst :f32 5.0))
  (chk "dfdy/0" (gpr32 0 36) (fconst :f32 9.0))
  (chk "dfdy/1" (gpr32 1 36) (fconst :f32 11.0)))

;;; ---- 6. Float compare control flow and select (4)

(let ((r (run-prog
           (list (enc "fcsel" :dests '((:reg 6 :size32 1))
                              :srcs '((:reg 2 :size32 1) (:fimm #x30) (:imm 11) (:imm 22))
                              :mods '(("condition" 2))) ; fgt(r2, 1.0) ? 11 : 22
                 ;; if (r2 > 1.0) r8 = 100 else r8 = 200
                 (enc "if_fcmp"   :srcs '((:reg 2 :size32 1) (:fimm #x30)) :mods '(("cond" 2)) :imms '(("nest" 1)))
                 (enc "ldimm16"   :dests '((:reg 8 :size32 0)) :imms '(("imm" 100)))
                 (enc "else_fcmp" :srcs '((:fimm #x30) (:fimm #x30)) :mods '(("cond" 0)) :imms '(("nest" 1)))
                 (enc "ldimm16"   :dests '((:reg 8 :size32 0)) :imms '(("imm" 200)))
                 (enc "pop_exec"  :imms '(("nest" 1)))
                 ;; while_fcmp loop: r10 starts at 0.0, increments by 1.0 while r10 < r12 (lane0: 2.0, lane1: 3.0)
                 (enc "while_fcmp" :srcs '((:reg 10 :size32 1) (:reg 12 :size32 1)) :mods '(("cond" 1)) :imms '(("nest" 1)))
                 (enc "fadd"       :dests '((:reg 10 :size32 1)) :srcs '((:reg 10 :size32 1) (:fimm #x30)) :mods '(("saturate" 0)))
                 (enc "jmp_any"    :imms '(("offset" -12))) ; loop back to while_fcmp (6+6 = 12 bytes back)
                 (enc "pop_exec"   :imms '(("nest" 1))))
           :lanes 2
           :setup (lambda ()
                    (set-gpr32 0 2 (fconst :f32 2.0))
                    (set-gpr32 1 2 (fconst :f32 0.5))
                    (set-gpr32 0 10 (fconst :f32 0.0))
                    (set-gpr32 1 10 (fconst :f32 0.0))
                    (set-gpr32 0 12 (fconst :f32 2.0))
                    (set-gpr32 1 12 (fconst :f32 3.0))))))
  (chk "fcf/rc" r 0)
  (chk "fcsel/lane0" (gpr32 0 6) 11)
  (chk "fcsel/lane1" (gpr32 1 6) 22)
  (chk "if_fcmp/lane0" (gpr16 0 8) 100)
  (chk "else_fcmp/lane1" (gpr16 1 8) 200)
  (chk "while_fcmp/lane0" (gpr32 0 10) (fconst :f32 2.0))
  (chk "while_fcmp/lane1" (gpr32 1 10) (fconst :f32 3.0)))

;;; ---- 7. Control flow: call, call_reg, ret, jmp_incomplete, trap (5)

(let ((r (run-prog
           ;; 0: call +14 (skips ldimm16(6)+call_reg(2)+stop(2)+pad? -> let's place callee at +10!)
           ;; call (6B) @ +0, call_reg (2B) @ +6, stop (2B) @ +8 -> callee1 @ +10:
           ;; callee1: ldimm16 r2=77 (6B) @ +10, ret r0 (2B) @ +16
           ;; callee2 @ +18: ldimm16 r4=88 (6B) @ +18, ret r0 (2B) @ +24
           (list (enc "call"     :imms '(("offset" 10)))
                 (enc "call_reg" :srcs '((:reg 6))) ; r6 holds low32 of callee2 (#x1012)
                 (enc "stop")
                 (enc "ldimm16"  :dests '((:reg 2 :size32 0)) :imms '(("imm" 77)))
                 (enc "ret"      :srcs '((:reg 0)))
                 (enc "ldimm16"  :dests '((:reg 4 :size32 0)) :imms '(("imm" 88)))
                 (enc "ret"      :srcs '((:reg 0))))
           :append-stop nil
           :setup (lambda () (set-gpr32 0 6 #x00001012)))))
  (chk "call/rc" r 0)
  (chk "call+ret" (gpr16 0 2) 77)
  (chk "call_reg+ret" (gpr16 0 4) 88))

(let ((r (run-prog
           ;; lane0 active, lane1 inactive -> jmp_incomplete (+10) skips ldimm16 (6B) and lands on stop
           (list (enc "jmp_incomplete" :imms '(("offset" 10))) ; 4B @ +0 -> target +10
                 (enc "ldimm16" :dests '((:reg 2 :size32 0)) :imms '(("imm" 999))) ; 6B @ +4
                 (enc "stop")) ; 2B @ +10
           :lanes 2
           :append-stop nil
           :setup (lambda () (setf (agx-exec (aref *agx-lanes* 1)) 0)))))
  (chk "jmp_incomplete/rc" r 0)
  (chk "jmp_incomplete/taken" (gpr16 0 2) 0))

(let ((r (run-prog (list (enc "trap")) :append-stop nil)))
  (chk "trap/rc" r 0)
  (chk "trap/flag" *agx-trapped* 1))

;;; ---- 8. Subgroups: ballot, icmp_ballot, fcmp_ballot, shuffle, quad, simd (6)

(let ((r (run-prog
           (list (enc "ballot"      :dests '((:reg 4 :size32 1)))
                 (enc "icmp_ballot" :dests '((:reg 6 :size32 1))
                                    :srcs '((:reg 2 :size32 1) (:imm 2))
                                    :mods '(("quad" 1) ("condition" 1))) ; ult(r2, 2)
                 (enc "fcmp_ballot" :dests '((:reg 8 :size32 1))
                                    :srcs '((:reg 10 :size32 1) (:fimm #x30))
                                    :mods '(("quad" 0) ("condition" 2))) ; quad fgt(r10, 1.0)
                 (enc "shuffle"     :dests '((:reg 12 :size32 1))
                                    :srcs '((:reg 2 :size32 1) (:imm 1))
                                    :mods '(("quad" 0) ("rotate" 0) ("op" 1))) ; quad xor 1
                 (enc "quad"        :dests '((:reg 14 :size32 1))
                                    :srcs '((:reg 2 :size32 1))
                                    :mods '(("prefix" 0) ("op" 16))) ; quad reduce iadd
                 (enc "quad"        :dests '((:reg 16 :size32 1))
                                    :srcs '((:reg 2 :size32 1))
                                    :mods '(("prefix" 1) ("op" 16))) ; quad exclusive prefix iadd
                 (enc "simd"        :dests '((:reg 18 :size32 1))
                                    :srcs '((:reg 2 :size32 1))
                                    :mods '(("prefix" 0) ("op" 16))) ; simd reduce iadd
                 (enc "simd"        :dests '((:reg 20 :size32 1))
                                    :srcs '((:reg 2 :size32 1))
                                    :mods '(("prefix" 1) ("op" 16)))) ; simd exclusive prefix iadd
           :lanes 8
           :setup (lambda ()
                    (dotimes (l 8)
                      (set-gpr32 l 2 (+ l 1)) ; 1..8
                      (set-gpr32 l 10 (if (oddp l) (fconst :f32 2.0) (fconst :f32 0.5))))
                    ;; disable lane 5 so ballot mask is #xDF (bits 0..4,6,7)
                    (setf (agx-exec (aref *agx-lanes* 5)) 0)))))
  (chk "subgrp/rc" r 0)
  (chk "ballot" (gpr32 0 4) #xDF)
  (chk "icmp_ballot" (gpr32 0 6) #x01) ; only lane 0 has r2=1 < 2
  (chk "fcmp_ballot/q0" (gpr32 0 8) #x0A) ; lanes 1,3 in quad 0
  (chk "fcmp_ballot/q1" (gpr32 4 8) #x08) ; lane 7 (bit 3) active in quad 1 (lane 5 inactive)
  (chk "shuffle/xor1/l0" (gpr32 0 12) 2)
  (chk "shuffle/xor1/l1" (gpr32 1 12) 1)
  (chk "quad/reduce/q0" (gpr32 0 14) 10)  ; 1+2+3+4
  (chk "quad/reduce/q1" (gpr32 4 14) 20)  ; 5+7+8 (lane 5 inactive)
  (chk "quad/prefix/l0" (gpr32 0 16) 0)
  (chk "quad/prefix/l3" (gpr32 3 16) 6)   ; 1+2+3
  (chk "simd/reduce"    (gpr32 0 18) 30)  ; 10+20
  (chk "simd/prefix/l6" (gpr32 6 20) 15)) ; 1+2+3+4+5

;;; ---- 9. Atomics, local memory, stack, uniform_store_unk, state stores, map/unmap (12)

(let ((r (run-prog
           (list ;; device atomic add (+5 to initial 10 -> old 10, mem=15) then cmpxchg (swap=99 if cmp=15)
                 (enc "atomic" :dests '((:reg 8))
                               :srcs '((:reg 4 :prop-count 1) (:reg 0) (:imm 0))
                               :mods '(("op" 0)))
                 (enc "atomic" :dests '((:reg 10))
                               :srcs '((:reg 12 :prop-count 2) (:reg 0) (:imm 0))
                               :mods '(("op" 3)))
                 ;; local memory store, load, local atomic add
                 (enc "lstore"  :srcs '((:reg 16 :size32 1 :mask 1) (:none 0) (:imm 0))
                                :mods '(("format" 2) ("mask" 1)))
                 (enc "lload"   :dests '((:reg 18 :size32 1 :mask 1))
                                :srcs '((:none 0) (:imm 0))
                                :mods '(("format" 2) ("mask" 1)))
                 (enc "latomic" :dests '((:reg 20))
                                :srcs '((:reg 4 :prop-count 1) (:none 0) (:imm 0))
                                :mods '(("op" 0)))
                 ;; stack_adjust (+16), stack_store, stack_load
                 (enc "stack_adjust" :srcs '((:imm 16)))
                 (enc "stack_store"  :srcs '((:reg 16 :size32 1 :mask 1) (:imm 0))
                                     :mods '(("shift" 0) ("format" 2) ("mask" 1)))
                 (enc "stack_load"   :dests '((:reg 22 :size32 1 :mask 1))
                                     :srcs '((:imm 0))
                                     :mods '(("shift" 0) ("format" 2) ("mask" 1)))
                 ;; uniform_store_unk (store r16 into u4..u5)
                 (enc "uniform_store_unk" :srcs '((:reg 16 :size32 1 :mask 1) (:imm 4))
                                          :mods '(("shift" 0) ("format" 2) ("mask" 1)))
                 ;; tex_state_store & sampler_state_store
                 (enc "tex_state_store"     :dests '((:ts 3))
                                            :srcs '((:uniform 0) (:imm #x100)))
                 (enc "sampler_state_store" :dests '((:ss 5))
                                            :srcs '((:uniform 0) (:imm #x200)))
                 ;; map & unmap spill slot 7
                 (enc "map"   :srcs '((:reg 16)) :imms '(("target" 0) ("v" 7)))
                 (enc "unmap" :srcs '((:reg 24)) :imms '(("target" 0) ("v" 7))))
           :setup (lambda ()
                    (agx-vm-write #x100020000 4 10)
                    (agx-gpr-write (aref *agx-lanes* 0) 0 4 #x100020000) ; membase r0:r3
                    (set-gpr32 0 4 5)                                    ; add val = 5
                    (set-gpr32 0 12 99)                                  ; cmpxchg swap = 99
                    (set-gpr32 0 14 15)                                  ; cmpxchg cmp  = 15
                    (set-gpr32 0 16 #xCAFEBABE)
                    (agx-uni-write (aref *agx-lanes* 0) 0 4 #x100030000)))))
  (chk "mem/rc" r 0)
  (chk "atomic/add/old" (gpr32 0 8) 10)
  (chk "atomic/cmpxchg/old" (gpr32 0 10) 15)
  (chk "atomic/cmpxchg/mem" (agx-vm-read #x100020000 4) 99)
  (chk "lstore+lload" (gpr32 0 18) #xCAFEBABE)
  (chk "latomic/old" (gpr32 0 20) #xCAFEBABE)
  (chk "latomic/mem" (agx-local-read 0 4) (wrap 32 (+ #xCAFEBABE 5)))
  (chk "stack_adjust" (agx-sp (aref *agx-lanes* 0)) 16)
  (chk "stack_store+load" (gpr32 0 22) #xCAFEBABE)
  (chk "uniform_store_unk" (agx-uni-read (aref *agx-lanes* 0) 4 2) #xCAFEBABE)
  (chk "tex_state_store" (aref *agx-ts* 3) #x100030100)
  (chk "sampler_state_store" (aref *agx-ss* 5) #x100030200)
  (chk "map+unmap" (gpr32 0 24) #xCAFEBABE))

;;; ---- 10. Barriers, pixel sync, doorbell (11)

(let ((r (run-prog
           (list (enc "image_barrier_1")
                 (enc "image_barrier_2")
                 (enc "image_barrier_3")
                 (enc "image_barrier_4")
                 (enc "flush_memory_to_texture")
                 (enc "unknown_barrier_1")
                 (enc "unknown_barrier_2")
                 (enc "pixwait" :imms '(("i" 1) ("j" 0)))
                 (enc "pixrel"  :imms '(("i" 1) ("j" 0)))
                 (enc "doorbell" :imms '(("imm" 42)))
                 (enc "jmp_if_skipping_doorbell" :imms '(("offset" 10))) ; 4B -> skips ldimm16(6B) if skipping
                 (enc "ldimm16" :dests '((:reg 2 :size32 0)) :imms '(("imm" 55)))
                 (enc "stop"))
           :append-stop nil)))
  (chk "bar/rc" r 0)
  (chk "doorbell/imm" *agx-doorbell* 42)
  (chk "doorbell/cnt" *agx-doorbell-count* 1)
  (chk "jmp_skip_db/not-taken" (gpr16 0 2) 55))

(let ((r (run-prog
           (list (enc "jmp_if_skipping_doorbell" :imms '(("offset" 10)))
                 (enc "ldimm16" :dests '((:reg 2 :size32 0)) :imms '(("imm" 55)))
                 (enc "stop"))
           :append-stop nil
           :setup (lambda () (setq *agx-skip-doorbell* 1)))))
  (chk "jmp_skip_db/rc" r 0)
  (chk "jmp_skip_db/taken" (gpr16 0 2) 0))

;;; ---- 11. Vertex/fragment/tile/interpolation/texture (13)

(let ((r (run-prog
           (list (enc "no_var")
                 (enc "st_var" :srcs '((:reg 2) (:imm 5)) :mods '(("last" 1)))
                 ;; tilebuffer store & load (2 channels, mask 3)
                 (enc "st_tile" :srcs '((:reg 4 :size32 1 :mask 3) (:imm 0) (:imm 1))
                                :mods '(("explicit_coords" 0) ("format" 2) ("mask" 3))
                                :imms '(("offset" 0)))
                 (enc "ld_tile" :dests '((:reg 8 :size32 1 :mask 3))
                                :srcs '((:imm 0) (:imm 1))
                                :mods '(("format" 2) ("mask" 3))
                                :imms '(("offset" 0)))
                 ;; zs_emit (depth+stencil, case 3: prop-count=3)
                 (enc "zs_emit" :srcs '((:imm #xF) (:reg 12 :prop-count 3)))
                 ;; ldcf, iter, iterproj
                 (enc "ldcf"     :dests '((:reg 16 :size32 1))
                                 :srcs '((:cf 0) (:none 0)))
                 (enc "iter"     :dests '((:reg 22 :size32 1 :count 0))
                                 :srcs '((:cf 0) (:none 0))
                                 :mods '(("interpolation" 0)))
                 (enc "iterproj" :dests '((:reg 24 :size32 1 :count 0))
                                 :srcs '((:cf 0) (:cf 1) (:none 0))
                                 :mods '(("interpolation" 0)))
                 ;; image write (imgw) & integer sample (smpi) + block write (imgwblk) & float sample (smpf)
                 (enc "imgw"    :srcs '((:reg 26 :size 32) (:none 0) (:ts 1) (:reg 34 :size 32) (:imm 0))
                                :mods '(("dim" 2)))
                 (enc "smpi"    :dests '((:reg 38 :size32 1 :mask 3))
                                :srcs '((:none 0) (:ts 1) (:ss 0) (:reg 34 :size 32) (:imm 0) (:none 0))
                                :mods '(("dim" 2) ("mask" 3)))
                 (enc "imgwblk" :srcs '((:reg 42) (:none 0) (:ts 2) (:reg 34 :size 32) (:imm 0))
                                :mods '(("dim" 0) ("format" 1)))
                 (enc "smpf"    :dests '((:reg 46 :size32 0 :mask 1))
                                :srcs '((:none 0) (:ts 2) (:ss 0) (:reg 48 :size 32) (:imm 0) (:none 0))
                                :mods '(("dim" 0) ("mask" 1)))
                 ;; sample_mask: kill all samples on lane 0 -> exec becomes 0
                 (enc "sample_mask" :srcs '((:imm #xFF) (:imm 0))))
           :setup (lambda ()
                    (let ((cpu (aref *agx-lanes* 0)))
                      (setf (agx-frag-x cpu) (fconst :f32 2.0)
                            (agx-frag-y cpu) (fconst :f32 3.0)
                            (agx-sample-mask cpu) #x000F))
                    (set-gpr32 0 2 #x11223344)
                    (set-gpr32 0 4 #xAABBCCDD)
                    (set-gpr32 0 6 #x55667788)
                    (set-gpr32 0 12 (fconst :f32 0.75)) ; depth
                    (set-gpr16 0 14 #x005A)             ; stencil
                    ;; cf[0] = (1.0, 2.0, 3.0) -> 1*2 + 2*3 + 3 = 11.0
                    ;; cf[1] = (0.0, 0.0, 2.0) -> W = 2.0 -> iterproj = 11.0 / 2.0 = 5.5
                    (setf (aref *agx-cf* 0) (fconst :f32 1.0)
                          (aref *agx-cf* 1) (fconst :f32 2.0)
                          (aref *agx-cf* 2) (fconst :f32 3.0)
                          (aref *agx-cf* 3) (fconst :f32 0.0)
                          (aref *agx-cf* 4) (fconst :f32 0.0)
                          (aref *agx-cf* 5) (fconst :f32 2.0))
                    ;; tex descriptors in *agx-ts*
                    (setf (aref *agx-ts* 1) #x100028000
                          (aref *agx-ts* 2) #x10002C000)
                    ;; imgw payload (r26..r33) at coord (2, 1) (r34, r36)
                    (set-gpr32 0 26 #xDEAD0001)
                    (set-gpr32 0 28 #xBEEF0002)
                    (set-gpr32 0 34 2)
                    (set-gpr32 0 36 1)
                    ;; imgwblk payload (r42=16-bit #x4321) at 1D coord x=2 (float 2.0 in r48)
                    (set-gpr16 0 42 #x4321)
                    (set-gpr32 0 48 (fconst :f32 2.0))))))
  (chk "gfx/rc" r 0)
  (chk "no_var" *agx-no-varyings* 1)
  (chk "st_var" (aref *agx-varyings* 5) #x11223344)
  (chk "tile/c0" (gpr32 0 8) #xAABBCCDD)
  (chk "tile/c1" (gpr32 0 10) #x55667788)
  (chk "zs_emit/z" (agx-depth (aref *agx-lanes* 0)) (fconst :f32 0.75))
  (chk "zs_emit/s" (agx-stencil (aref *agx-lanes* 0)) #x005A)
  (chk "ldcf/a" (gpr32 0 16) (fconst :f32 1.0))
  (chk "ldcf/b" (gpr32 0 18) (fconst :f32 2.0))
  (chk "ldcf/c" (gpr32 0 20) (fconst :f32 3.0))
  (chk "iter"     (gpr32 0 22) (fconst :f32 11.0))
  (chk "iterproj" (gpr32 0 24) (fconst :f32 5.5))
  (chk "imgw+smpi/c0" (gpr32 0 38) #xDEAD0001)
  (chk "imgw+smpi/c1" (gpr32 0 40) #xBEEF0002)
  (chk "imgwblk+smpf" (gpr16 0 46) #x4321)
  (chk "sample_mask/exec" (agx-exec (aref *agx-lanes* 0)) 0))

;;; ---- 12. Full ISA coverage check

(chk "coverage/missing" (length (agx-insns-not-described)) 0)
(chk "coverage/total"   (agx-insn-count) 136)

;; core:definsn decoder sanity (stop, wait, illegal #xFFFFFFFF) without changing *ok* count
(let ((i-stop (agx-decode (agx-word "stop")))
      (i-wait (agx-decode (agx-word "wait")))
      (i-ill  (agx-decode #xFFFFFFFF)))
  (unless (and (>= i-stop 0) (>= i-wait 0) (/= i-stop i-wait) (= i-ill -1))
    (error "agx_sem: core:definsn agx-decode sanity failed (~D ~D ~D)" i-stop i-wait i-ill)))

(format t "agx_sem: ~D passed, ~D failed (coverage ~D/~D)~%"
        *ok* *fail* (- (agx-insn-count) (length (agx-insns-not-described))) (agx-insn-count))
(unless (= *fail* 0) (error "agx_sem had ~D failures" *fail*))
