;; The register maps derived from a host's description (src/rec/regmap.lisp, REGMAP-DERIVE): for each CPU host
;; whose ABI declares :host, the registers a role may take, the call sequence's, and the map the rule gives a
;; guest with GPR aliases, checked as a pair's map is (CHECK-REGMAP). RV64 has no hand map and no recompiler layer:
;; its map comes from its ABI alone. Then every x86-64 pair's map as its pair derives it, against the table the
;; pair wrote by hand before (copied here): "same", or each role that differs (a pair pins it, with its reason).
(in-package :rec)

(defun show-regs (regs) (format nil "~(~{~A~^ ~}~)" (mapcar #'string regs)))

(defun show-map (table)
  (dolist (e table) (format t "  ~(~S~{ ~A~}~)~%" (car e) (cdr e))))

(defun same-map-p (hand derived)
  "print each role or key on which HAND and DERIVED differ (an absent role is one with no register) -> t when none"
  (let ((keys (remove-duplicates (append (mapcar #'car hand) (mapcar #'car derived)) :from-end t)) (same t))
    (dolist (k keys)
      (let ((h (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x)) (cdr (assoc k hand))))
            (d (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x)) (cdr (assoc k derived)))))
        (unless (equal h d)
          (setq same nil)
          (format t "    ~(~S~): hand ~(~{~A~^ ~}~), derived ~(~{~A~^ ~}~)~%" k h d))))
    same))

(defun compare (what hand derived)
  (format t "~A:~%" what)
  (when (same-map-p hand derived) (format t "    same~%")))

(dolist (host '(:x86-64 :i386 :a64 :rv64))
  (let ((table (regmap-derive host)))
    (format t "~(~A~) (~(~A~)): may take ~A~%" host (abi-of-host host) (show-regs (regmap-allocatable host)))
    (format t "  call ~A; own ~A~%" (show-regs (host-call-regs host)) (show-regs (host-layer-own host)))
    (show-map table)
    (let ((*rec-regmap* table)) (check-regmap))
    (format t "  checked~%")))

;; the x86-64 pairs: the hand tables of ppcx86m, spux86m, mipsx86m, n64x86m, ps2x86m, cbcx86m, a64x86m, a32x86m and
;; m68kx86m before their maps were derived
(defparameter *x86-vecs* '(xmm0 xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13 xmm14 xmm15))
(defparameter *x86-wide* '(xmm16 xmm17 xmm18 xmm19 xmm20 xmm21 xmm22 xmm23
                           xmm24 xmm25 xmm26 xmm27 xmm28 xmm29 xmm30 xmm31))
(defun hand-x86 (&key (aliases '(r11 r12 r13 r14 r15)) stack-host (vec-alias nil) keys)
  (append '((:membase r9) (:context r10))
          (and stack-host '((:stack-host rbp)))
          (and aliases (list (cons :gpr-alias aliases)))
          (list (cons :vec-scratch *x86-vecs*) (cons :vec-alias vec-alias)
                (cons :scratch (if stack-host '(rax rcx rdx rsi rdi r8 rbx) '(rax rcx rdx rsi rdi r8 rbx rbp))))
          keys))

(compare "ppu (ppcx86m)" (hand-x86) (regmap-derive :x86-64))
(compare "spu (spux86m), SSE/AVX2" (hand-x86 :aliases nil) (regmap-derive :x86-64 :gpr-alias nil :vec-alias t))
(compare "spu (spux86m), AVX-512VL" (hand-x86 :aliases nil :vec-alias *x86-wide*)
         (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:npc-step 4))))
  (compare "mips (mipsx86m), the R3000A" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys))
  (compare "mips (mipsx86m), the R3000A, a direct stack" (hand-x86 :stack-host t :keys keys)
           (regmap-derive :x86-64 :stack-host "RBP" :keys keys))
  (compare "rsp (n64x86m)" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys)))
(let ((keys '((:pc-bits 32))))
  (compare "vu1 (ps2x86m), derived alone" (hand-x86 :aliases nil :keys keys) (regmap-derive :x86-64 :keys keys))
  (compare "vu1 (ps2x86m), its pin" (hand-x86 :aliases nil :keys keys)
           (regmap-derive :x86-64 :keys keys
                          :pins '((:gpr-alias () "the VU1 glue holds no VI register in a host register"))))
  ;; where the machine's stack is direct, the VU1's map keeps the host's frame pointer out of its scratch (the
  ;; R5900's map holds the guest's stack pointer there) but gives it no role
  (compare "vu1 (ps2x86m), its pin, a direct stack"
           (remove :stack-host (hand-x86 :aliases nil :stack-host t :keys keys) :key #'car)
           (remove :stack-host
                   (regmap-derive :x86-64 :keys keys :stack-host "RBP"
                                  :pins '((:gpr-alias () "the VU1 glue holds no VI register in a host register")))
                   :key #'car)))
(compare "cbc (cbcx86m)" (hand-x86) (regmap-derive :x86-64))
(compare "a64 (a64x86m)" (hand-x86) (regmap-derive :x86-64))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:slot-shift 1))))
  (compare "a32 (a32x86m), derived alone"
           (append (remove-if (lambda (e) (member (car e) '(:vec-scratch :vec-alias))) (hand-x86 :keys keys))
                   (list (list :vec-scratch 'xmm0) (cons :vec-alias (cdr *x86-vecs*))))
           (regmap-derive :x86-64 :keys keys))
  (compare "a32 (a32x86m), its pins"
           (append (remove-if (lambda (e) (member (car e) '(:vec-scratch :vec-alias))) (hand-x86 :keys keys))
                   (list (list :vec-scratch 'xmm0) (cons :vec-alias (cdr *x86-vecs*))))
           (regmap-derive :x86-64 :keys keys
                          :pins '((:vec-scratch (xmm0) "the AArch32 bring-up's one vector temporary")
                                  (:vec-alias (xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13
                                               xmm14 xmm15)
                                   "the AArch32 bring-up's vector aliases")))))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:slot-shift 1) (:gprs 8))))
  (compare "m68k (m68kx86m)" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys)))

;; the other hosts' hand maps, not derived yet: what the rule gives instead
(compare "ppu on a64 (ppca64m), not derived"
         '((:membase x20) (:context x19) (:gpr-alias x21 x22 x23 x24 x25 x26 x27 x28)
           (:scratch x9 x10 x11 x12 x13 x14 x15 x1 x2 x3 x4 x5 x6 x7 x8) (:host :a64))
         (regmap-derive :a64))

;; derived A64 regmaps with the bring-up's :membase/:context pins (ppca64m, spua64m): shared roles match,
;; PPU keeps GPR aliases X21-X28 while SPU (128-bit GPRs) omits them, and reserved/own/SP stay excluded
(let* ((pins '((:membase (x20) "the A64 emitter bring-up keeps guest memory's base in X20")
               (:context (x19) "the A64 emitter bring-up keeps the state context in X19")))
       (ppu (regmap-derive :a64 :pins pins))
       (spu (regmap-derive :a64 :gpr-alias nil :vec-alias t :pins pins))
       (bad (append (host-layer-own :a64) (abi-fixed-regs (abi-of-host :a64)))))
  (dolist (m (list ppu spu))
    (let ((*rec-regmap* m)) (check-regmap))
    (dolist (role '(:membase :context :gpr-alias :scratch))
      (dolist (r (cdr (assoc role m)))
        (when (member (symbol-name r) bad :test #'string=)
          (error "derived A64 regmap assigned reserved/own register ~S to ~S" r role)))))
  (dolist (role *rec-shared-roles*)
    (unless (equal (cdr (assoc role ppu)) (cdr (assoc role spu)))
      (error "derived A64 shared role ~S differs between PPU ~S and SPU ~S"
             role (cdr (assoc role ppu)) (cdr (assoc role spu)))))
  (unless (and (equal (cdr (assoc :membase ppu)) '(x20))
               (equal (cdr (assoc :context ppu)) '(x19))
               (equal (cdr (assoc :gpr-alias ppu)) '(x21 x22 x23 x24 x25 x26 x27 x28))
               (null (assoc :gpr-alias spu))
               (equal (cdr (assoc :scratch ppu)) '(x8 x9 x10 x11 x12 x13 x14 x15 x1 x2 x3 x4 x5 x6 x7))
               (equal (cdr (assoc :host ppu)) '(:a64)))
    (error "unexpected derived A64 regmap shape: PPU=~S SPU=~S" ppu spu)))

;; a pin needs its reason: refused, the build stops
(regmap-derive :x86-64 :pins '((:context (r11))))
(format t "not reached~%")
