;;;; misc.lisp - IA-32 instructions not read by sdmgen: MMX/SSE conversions, XSAVE/XRSTOR, XCR,
;;;;             RDTSCP/RDPID, RDRAND/RDSEED, TSX, CET, PTWRITE, LOCK, ARPL, LSL, VERR/VERW,
;;;;             RDPMC, SYSENTER/SYSEXIT, and privileged/system forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after mmx.lisp (so x87stack.lisp's x87-wait, x87-set-top, x87-set-tag, x87-load80,
;;;; x87-store80, x87-get, x87-phys, x87-status and mmx.lisp's mmx-enter are in scope) and
;;;; before sysforms.lisp / tables.lisp, replacing the remaining (:unread ...) rows of gen/gp.lisp.
;;;; When XSPE_I386_SYSTEM is ON, sysforms.lisp overrides the system-level forms (ARPL, LSL,
;;;; VERR/VERW, RDPMC, SYSENTER/SYSEXIT, MONITOR/MWAIT, WBNOINVD, WRMSRNS, INVPCID) with full
;;;; segmented, privilege-checked and descriptor-table semantics.

(in-package :isa.i386)

;;; ---- MMX / SSE-MMX conversions (gen/gp.lisp's rm, rm~2..rm~5) -----------------------------

;; CVTPI2PD xmm, mm/m64 ([SDM] Vol. 2A, CVTPI2PD): two signed 32-bit ints -> two f64s.
;; Transitions to MMX state only when the source operand is an MMX register (not memory).
(defx86 rm "66 0F 2A /r"
  ((dest :reg vec 128 :w) (src :rm mm 64 :r :mem 64))
  (:asm "CVTPI2PD xmm, mm/m64") (:page "CVTPI2PD") (:vlen 128)
  (when (= rm-reg-p 1) (mmx-enter))
  (setq dest (dpb (x86-fp-from-int :f64 ((sext 32 (wrap 32 src)))) (byte 64 0) 0))
  (setq dest (dpb (x86-fp-from-int :f64 ((sext 32 (bit-field src 32 32)))) (byte 64 64) dest)))

;; CVTPI2PS xmm, mm/m64 ([SDM] Vol. 2A, CVTPI2PS): two signed 32-bit ints -> low two f32s;
;; upper 64 bits of DEST are preserved.
(defx86 rm~2 "NP 0F 2A /r"
  ((dest :reg vec 128 :rw) (src :rm mm 64 :r :mem 64))
  (:asm "CVTPI2PS xmm, mm/m64") (:page "CVTPI2PS") (:vlen 128)
  (when (= rm-reg-p 1) (mmx-enter))
  (setq dest (dpb (x86-fp-from-int :f32 ((sext 32 (wrap 32 src)))) (byte 32 0) dest))
  (setq dest (dpb (x86-fp-from-int :f32 ((sext 32 (bit-field src 32 32)))) (byte 32 32) dest)))

;; CVTPS2PI mm, xmm/m64 ([SDM] Vol. 2A, CVTPS2PI): two f32s -> two signed 32-bit ints in mm.
(defx86 rm~3 "NP 0F 2D /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 64))
  (:asm "CVTPS2PI mm, xmm/m64") (:page "CVTPS2PI") (:vlen 128)
  (mmx-enter)
  (let ((lo (x86-fp-to-int :f32 32 :signed ((wrap 32 src))))
        (hi (x86-fp-to-int :f32 32 :signed ((bit-field src 32 32)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;; CVTTPD2PI mm, xmm/m128 ([SDM] Vol. 2A, CVTTPD2PI): two f64s -> two truncated signed 32-bit ints in mm.
(defx86 rm~4 "66 0F 2C /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 128))
  (:asm "CVTTPD2PI mm, xmm/m128") (:page "CVTTPD2PI") (:vlen 128)
  (mmx-enter)
  (let ((lo (x86-fp-to-int :f64 32 :signed :truncate ((wrap 64 src))))
        (hi (x86-fp-to-int :f64 32 :signed :truncate ((bit-field src 64 64)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;; CVTTPS2PI mm, xmm/m64 ([SDM] Vol. 2A, CVTTPS2PI): two f32s -> two truncated signed 32-bit ints in mm.
(defx86 rm~5 "NP 0F 2C /r"
  ((dest :reg mm 64 :w) (src :rm vec 128 :r :mem 64))
  (:asm "CVTTPS2PI mm, xmm/m64") (:page "CVTTPS2PI") (:vlen 128)
  (mmx-enter)
  (let ((lo (x86-fp-to-int :f32 32 :signed :truncate ((wrap 32 src))))
        (hi (x86-fp-to-int :f32 32 :signed :truncate ((bit-field src 32 32)))))
    (setq dest (dpb hi (byte 32 32) (wrap 32 lo)))))

;;; ---- XSAVE / XSAVEOPT / XSAVEC / XRSTOR / XSAVES / XRSTORS ([SDM] Vol. 1 Ch. 13) ---------

(defun i386-xsave-area (cpu ea rfbm compacted)
  "save extended processor state components selected by RFBM to 32-bit EA (COMPACTED 0 standard, 1 compacted)"
  (declare (type i386 cpu) (type u32 ea) (type u64 rfbm) (type u8 compacted))
  (with-isa (i386)
    ;; bit 0: x87 legacy state (FCW, FSW, abridged FTW, ST0..ST7)
    (when (logbitp 0 rfbm)
      (set-mem 16 ea (reg fcw))
      (set-mem 16 (wrap 32 (+ ea 2)) (reg fsw))
      (let ((t8 0))
        (declare (type u8 t8))
        (dotimes (n 8) (unless (= (bit-field (reg ftw) (* 2 n) 2) 3) (setq t8 (logior t8 (ash 1 n)))))
        (set-mem 8 (wrap 32 (+ ea 4)) t8))
      (dotimes (k 8)
        (set-mem 128 (wrap 32 (+ ea 32 (* 16 k))) 0)
        (x87-store80 (wrap 32 (+ ea 32 (* 16 k))) (x87-get cpu k))))
    ;; bit 1: SSE state (MXCSR, MXCSR_MASK, XMM0..XMM7)
    (when (logbitp 1 rfbm)
      (set-mem 32 (wrap 32 (+ ea 24)) (reg mxcsr))
      (set-mem 32 (wrap 32 (+ ea 28)) #xFFFF)
      (dotimes (k 8) (set-mem 128 (wrap 32 (+ ea 160 (* 16 k))) (reg xmm k))))
    ;; XSAVE header (bytes 512..575)
    (if (= compacted 0)
        (let ((old-bv (mem 64 (wrap 32 (+ ea 512)))))
          (declare (type u64 old-bv))
          (set-mem 64 (wrap 32 (+ ea 512)) (logior (logand old-bv (wrap 64 (lognot rfbm))) rfbm)))
        (progn
          (set-mem 64 (wrap 32 (+ ea 512)) rfbm)
          (set-mem 64 (wrap 32 (+ ea 520)) (logior #x8000000000000000 rfbm))
          (dotimes (k 6) (set-mem 64 (wrap 32 (+ ea 528 (* 8 k))) 0)))))
  nil)

(defun i386-xrstor-area (cpu ea rfbm xcr0)
  "restore extended processor state components selected by RFBM from 32-bit EA (standard or compacted)"
  (declare (type i386 cpu) (type u32 ea) (type u64 rfbm xcr0))
  (block isa.x86::x86-sem
    (with-isa (i386)
      (let* ((xstate-bv (mem 64 (wrap 32 (+ ea 512))))
             (xcomp-bv (mem 64 (wrap 32 (+ ea 520))))
             (compacted (if (logbitp 63 xcomp-bv) 1 0)))
        (declare (type u64 xstate-bv xcomp-bv) (type u8 compacted))
        ;; header validation ([SDM] Vol. 2C, XRSTOR): reserved bytes 528..575 must be 0
        (dotimes (k 6)
          (when (/= (mem 64 (wrap 32 (+ ea 528 (* 8 k)))) 0) (raise :protection)))
        (if (= compacted 0)
            (when (or (/= xcomp-bv 0)
                      (/= (logand xstate-bv (wrap 64 (lognot xcr0))) 0))
              (raise :protection))
            (when (or (/= (logand xcomp-bv (wrap 64 (lognot (logior #x8000000000000000 xcr0)))) 0)
                      (/= (logand xstate-bv (wrap 64 (lognot xcomp-bv))) 0))
              (raise :protection)))
        ;; bit 0: x87 legacy state
        (when (logbitp 0 rfbm)
          (if (logbitp 0 xstate-bv)
              (progn
                (set-reg fcw (mem 16 ea))
                (set-reg fsw (mem 16 (wrap 32 (+ ea 2))))
                (dotimes (k 8) (set-reg st (x87-phys cpu k) (x87-load80 (wrap 32 (+ ea 32 (* 16 k))))))
                (let ((t8 (mem 8 (wrap 32 (+ ea 4)))) (w 0))
                  (declare (type u8 t8) (type u16 w))
                  (dotimes (n 8)
                    (setq w (dpb (if (logbitp n t8) (x87-tag (wrap 80 (reg st n))) 3) (byte 2 (* 2 n)) w)))
                  (set-reg ftw w))
                (x87-status cpu 0 0))
              (progn
                (set-reg fcw #x37F)
                (set-reg fsw 0)
                (set-reg ftw #xFFFF)
                (dotimes (k 8) (set-reg st k 0)))))
        ;; bit 1: SSE state
        (when (logbitp 1 rfbm)
          (if (logbitp 1 xstate-bv)
              (progn
                (set-reg mxcsr (logand (mem 32 (wrap 32 (+ ea 24))) #xFFFF))
                (dotimes (k 8) (set-reg xmm k (mem 128 (wrap 32 (+ ea 160 (* 16 k)))))))
              (progn
                (set-reg mxcsr #x1F80)
                (dotimes (k 8) (set-reg xmm k 0))))))))
  nil)

(defx86 xsave.mem "NP 0F AE /4"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVE mem") (:page "XSAVE") (:opsize 32) (:cpuid :xsave)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsaveopt.mem "NP 0F AE /6"
  ((dest :rm mem 64 :rw :mem 8))
  (:asm "XSAVEOPT mem") (:page "XSAVEOPT") (:opsize 32) (:cpuid :xsaveopt)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xsave-area cpu dest-ea rfbm 0)))

(defx86 xsavec.mem "NP 0F C7 /4"
  ((dest :rm mem 64 :w :mem 8))
  (:asm "XSAVEC mem") (:page "XSAVEC") (:opsize 32) (:cpuid :xsavec)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xsave-area cpu dest-ea rfbm 1)))

(defx86 xrstor.mem "NP 0F AE /5"
  ((src :rm mem 64 :r :mem 8))
  (:asm "XRSTOR mem") (:page "XRSTOR") (:opsize 32) (:cpuid :xsave)
  (let* ((xcr0 (x86-xcr cpu 0))
         (rfbm (logand xcr0 (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xrstor-area cpu src-ea rfbm xcr0)))

(defx86 xsaves.mem "NP 0F C7 /5"
  ((dest :rm mem 64 :w :mem 8))
  (:asm "XSAVES mem") (:page "XSAVES") (:opsize 32) (:cpuid :xss)
  (let ((rfbm (logand (x86-xcr cpu 0) (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xsave-area cpu dest-ea rfbm 1)))

(defx86 xrstors.mem "NP 0F C7 /3"
  ((src :rm mem 64 :r :mem 8))
  (:asm "XRSTORS mem") (:page "XRSTORS") (:opsize 32) (:cpuid :xss)
  (let* ((xcr0 (x86-xcr cpu 0))
         (rfbm (logand xcr0 (logior (wrap 32 eax) (ash (wrap 32 edx) 32)))))
    (i386-xrstor-area cpu src-ea rfbm xcr0)))

;;; ---- XGETBV / XSETBV ([SDM] Vol. 2C) ------------------------------------------------------

(defx86 xgetbv "NP 0F 01 D0" ()
  (:asm "XGETBV") (:page "XGETBV") (:opsize 32)
  (let ((v (x86-xcr cpu ecx)))
    (psetq eax (wrap 32 v)
           edx (wrap 32 (ash v -32)))))

(defx86 xsetbv "NP 0F 01 D1" ()
  (:asm "XSETBV") (:page "XSETBV") (:opsize 32)
  (x86-set-xcr cpu ecx (logior (wrap 32 eax) (ash (wrap 32 edx) 32))))

;;; ---- RDTSCP, RDPID, RDRAND, RDSEED -------------------------------------------------------

(defx86 rdtscp "0F 01 F9" ()
  (:asm "RDTSCP") (:page "RDTSCP") (:opsize 32)
  (let ((ts (x86-tsc cpu)))
    (psetq eax (wrap 32 ts)
           edx (wrap 32 (ash ts -32))
           ecx (wrap 32 (x86-tsc-aux cpu)))))

(defx86 rdpid.r32 "F3 0F C7 /7"
  ((dest :rm gpr 32 :w))
  (:asm "RDPID r32") (:page "RDPID") (:opsize 32) (:cpuid :rdpid)
  (setq dest (wrap 32 (x86-tsc-aux cpu))))

(defx86 rdrand.r16 "NFx 0F C7 /6"
  ((dest :rm gpr 16 :w))
  (:asm "RDRAND r16") (:page "RDRAND") (:opsize 16) (:cpuid :rdrand)
  (setq dest (wrap 16 (x86-rdrand cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdrand.r32 "NFx 0F C7 /6"
  ((dest :rm gpr 32 :w))
  (:asm "RDRAND r32") (:page "RDRAND") (:opsize 32) (:cpuid :rdrand)
  (setq dest (wrap 32 (x86-rdrand cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdseed.r16 "NFx 0F C7 /7"
  ((dest :rm gpr 16 :w))
  (:asm "RDSEED r16") (:page "RDSEED") (:opsize 16) (:cpuid :rdseed)
  (setq dest (wrap 16 (x86-rdseed cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

(defx86 rdseed.r32 "NFx 0F C7 /7"
  ((dest :rm gpr 32 :w))
  (:asm "RDSEED r32") (:page "RDSEED") (:opsize 32) (:cpuid :rdseed)
  (setq dest (wrap 32 (x86-rdseed cpu)) cf 1 of 0 sf 0 zf 0 af 0 pf 0))

;;; ---- TSX / RTM / TSXLDTRK (XTEST, XABORT, XEND, XSUSLDTRK, XRESLDTRK) --------------------

(defx86 xtest "NP 0F 01 D6" ()
  (:asm "XTEST") (:page "XTEST") (:opsize 32) (:cpuid :hle :rtm)
  (setq zf (if (= (x86-rtm-active cpu) 0) 1 0) cf 0 of 0 sf 0 af 0 pf 0))

(defx86 xabort.imm8 "C6 F8 ib"
  ((src :imm imm 8 :r :sext 32))
  (:asm "XABORT imm8") (:page "XABORT") (:opsize 32) (:cpuid :rtm)
  ;; outside an RTM transaction, XABORT is treated as a NOP ([SDM] Vol. 2C, XABORT)
  nil)

(defx86 xend "NP 0F 01 D5" ()
  (:asm "XEND") (:page "XEND") (:opsize 32) (:cpuid :rtm)
  ;; outside an RTM transaction, XEND raises #GP(0) ([SDM] Vol. 2C, XEND)
  (when (= (x86-rtm-active cpu) 0) (raise :protection)))

(defx86 xsusldtrk "F2 0F 01 E8" ()
  (:asm "XSUSLDTRK") (:page "XSUSLDTRK") (:opsize 32) (:cpuid :tsxldtrk)
  ;; outside an RTM transaction, XSUSLDTRK is treated as a NOP ([SDM] Vol. 2C, XSUSLDTRK)
  nil)

(defx86 xresldtrk "F2 0F 01 E9" ()
  (:asm "XRESLDTRK") (:page "XRESLDTRK") (:opsize 32) (:cpuid :tsxldtrk)
  ;; outside an RTM transaction, XRESLDTRK is treated as a NOP ([SDM] Vol. 2C, XRESLDTRK)
  nil)

;;; ---- CET shadow stack, Intel PT, LOCK -----------------------------------------------------

(defx86 incsspd.r32 "F3 0F AE /5"
  ((src :rm gpr 32 :r))
  (:asm "INCSSPD r32") (:page "INCSSPD/INCSSPQ") (:opsize 32) (:cpuid :cet-ss)
  ;; treated as NOP when CR4.CET = 0 or shadow stack is disabled ([SDM] Vol. 2A, INCSSPD/INCSSPQ)
  nil)

(defx86 saveprevssp "F3 0F 01 EA" ()
  (:asm "SAVEPREVSSP") (:page "SAVEPREVSSP") (:opsize 32) (:cpuid :cet-ss)
  ;; #UD when CR4.CET = 0 or shadow stack is disabled ([SDM] Vol. 2B, SAVEPREVSSP)
  (raise :illegal))

(defx86 clrssbsy.m64 "F3 0F AE /6"
  ((dest :rm mem 64 :rw :mem 64))
  (:asm "CLRSSBSY m64") (:page "CLRSSBSY") (:opsize 32) (:cpuid :cet-ss)
  ;; #UD when CR4.CET = 0 or supervisor shadow stack is disabled ([SDM] Vol. 2A, CLRSSBSY)
  (raise :illegal))

(defx86 setssbsy "F3 0F 01 E8" ()
  (:asm "SETSSBSY") (:page "SETSSBSY") (:opsize 32) (:cpuid :cet-ss)
  ;; #UD when CR4.CET = 0 or supervisor shadow stack is disabled ([SDM] Vol. 2B, SETSSBSY)
  (raise :illegal))

(defx86 ptwrite.r32/m32 "F3 0F AE /4"
  ((src :rm gpr 32 :r :mem 32))
  (:asm "PTWRITE r32/m32") (:page "PTWRITE") (:opsize 32) (:cpuid :ptwrite)
  ;; no architectural state change when Intel PT tracing is disabled ([SDM] Vol. 2B, PTWRITE)
  nil)

(defx86 lock "F0" ()
  (:asm "LOCK") (:page "LOCK") (:opsize 32)
  ;; bus-lock prefix (consumed by guest.lisp's prefix loop; no architectural register/flag effect)
  nil)

;; CMPXCHG r/m{8,16,32}, r{8,16,32} ([SDM] Vol. 2A, CMPXCHG): user-mode i486+ atomic compare-and-exchange.
(defmacro define-cmpxchg (name enc size)
  (let ((mask (1- (ash 1 size))))
    `(defx86 ,name ,enc
       ((dest :rm gpr ,size :rw :mem ,size) (src :reg gpr ,size :r))
       (:asm ,(format nil "CMPXCHG r/m~D, r~D" size size)) (:page "CMPXCHG") (:opsize ,size)
       (let ((temp dest) (accumulator (logand eax ,mask)) (comparison 0))
         (psetq comparison (- accumulator temp)
                cf (borrow-out ,size accumulator temp)
                af (borrow-out 4 accumulator temp)
                of (sub-overflow ,size accumulator temp))
         (if (= accumulator temp)
             (setq dest src)
             (progn
               (setq eax (wrap 32 (logior (logand eax ,(logxor #xFFFFFFFF mask)) temp)))
               (setq dest temp)))
         (setq pf (even-parity 8 (wrap ,size comparison)) zf (b2i (= (wrap ,size comparison) 0))
               sf (bit-at (wrap ,size comparison) ,(1- size)))))))
(define-cmpxchg cmpxchg.r/m8.r8 "0F B0 /r" 8)
(define-cmpxchg cmpxchg.r/m16.r16 "0F B1 /r" 16)
(define-cmpxchg cmpxchg.r/m32.r32 "0F B1 /r" 32)

;;; ---- ARPL, LSL, VERR, VERW (flat 32-bit protected mode; sysforms.lisp overrides in system mode) ----

;; ARPL r/m16, r16 ([SDM] Vol. 2A, ARPL): compare RPL bits [1:0] of DEST vs SRC;
;; if DEST.RPL < SRC.RPL then ZF := 1 and DEST.RPL := SRC.RPL, else ZF := 0.
(defx86 arpl.r/m16.r16 "63 /r"
  ((dest :rm gpr 16 :rw :mem 16) (src :reg gpr 16 :r))
  (:asm "ARPL r/m16, r16") (:page "ARPL") (:opsize 16)
  (if (< (bit-field dest 0 2) (bit-field src 0 2))
      (setq zf 1 dest (dpb (bit-field src 0 2) (byte 2 0) dest))
      (setq zf 0)))

;; LSL r32, r32/m16 ([SDM] Vol. 2A, LSL): load segment limit into DEST and set ZF = 1 for a valid
;; selector; clear ZF = 0 and leave DEST unchanged for a null/invalid selector. In flat 32-bit
;; protected mode every non-null selector covers the full 4 GiB flat segment (#xFFFFFFFF).
(defx86 lsl.r32.r32/m16 "0F 03 /r"
  ((dest :reg gpr 32 :rw) (src :rm gpr 32 :r :mem 16))
  (:asm "LSL r32, r32/m16") (:page "LSL") (:opsize 32)
  (if (/= (logand src #xFFFC) 0)
      (setq dest #xFFFFFFFF zf 1)
      (setq zf 0)))

;; VERR / VERW r/m16 ([SDM] Vol. 2B, VERR/VERW): verify segment readability/writability, setting ZF.
;; In flat 32-bit protected mode every non-null selector is readable and writable.
(defx86 m~4 "0F 00 /4"
  ((src :rm gpr 16 :r :mem 16))
  (:asm "VERR r/m16") (:page "VERR/VERW") (:opsize 32)
  (setq zf (if (/= (logand src #xFFFC) 0) 1 0)))

(defx86 m~5 "0F 00 /5"
  ((src :rm gpr 16 :r :mem 16))
  (:asm "VERW r/m16") (:page "VERR/VERW") (:opsize 32)
  (setq zf (if (/= (logand src #xFFFC) 0) 1 0)))

;;; ---- RDPMC, SYSENTER, SYSEXIT, and privileged/system forms --------------------------------

(defx86 rdpmc "0F 33" ()
  (:asm "RDPMC") (:page "RDPMC") (:opsize 32)
  (let ((v (x86-pmc cpu ecx)))
    (psetq eax (wrap 32 v)
           edx (wrap 32 (ash v -32)))))

;; SYSENTER / SYSEXIT ([SDM] Vol. 2B, SYSENTER, SYSEXIT): fast system call entry and return
;; using IA32_SYSENTER_CS, IA32_SYSENTER_ESP and IA32_SYSENTER_EIP MSRs.
(defx86 sysenter "0F 34" ()
  (:asm "SYSENTER") (:page "SYSENTER") (:opsize 32)
  (if (= (logand (i386-sysenter-cs cpu) #xFFFC) 0)
      (raise :protection)
      (psetq esp (i386-sysenter-esp cpu)
             eip (i386-sysenter-eip cpu))))

(defx86 sysexit "0F 35" ()
  (:asm "SYSEXIT") (:page "SYSEXIT") (:opsize 32)
  (if (= (logand (i386-sysenter-cs cpu) #xFFFC) 0)
      (raise :protection)
      (psetq esp ecx
             eip edx)))

(defx86 invpcid.r32.m128 "66 0F 38 82 /r"
  ((dest :reg gpr 32 :r) (src :rm mem 128 :r :mem 128))
  (:asm "INVPCID r32, m128") (:page "INVPCID") (:opsize 32) (:cpuid :invpcid)
  ;; privileged instruction (CPL = 0 required; #GP(0) in unprivileged/flat mode, [SDM] Vol. 2A, INVPCID)
  (raise :protection))

(defx86 monitor "0F 01 C8" ()
  (:asm "MONITOR") (:page "MONITOR") (:opsize 32)
  ;; privileged instruction (CPL = 0 required; #GP(0) in unprivileged/flat mode, [SDM] Vol. 2B, MONITOR)
  (raise :protection))

(defx86 mwait "0F 01 C9" ()
  (:asm "MWAIT") (:page "MWAIT") (:opsize 32)
  ;; privileged instruction (CPL = 0 required; #GP(0) in unprivileged/flat mode, [SDM] Vol. 2B, MWAIT)
  (raise :protection))

(defx86 pconfig "NP 0F 01 C5" ()
  (:asm "PCONFIG") (:page "PCONFIG") (:opsize 32) (:cpuid :pconfig)
  ;; privileged / unsupported platform configuration target ([SDM] Vol. 2B, PCONFIG)
  (raise :protection))

(defx86 wbnoinvd "F3 0F 09" ()
  (:asm "WBNOINVD") (:page "WBNOINVD") (:opsize 32) (:cpuid :wbnoinvd)
  ;; privileged cache writeback without invalidation (#GP(0) in unprivileged/flat mode)
  (raise :protection))

(defx86 wrmsrns "NP 0F 01 C6" ()
  (:asm "WRMSRNS") (:page "WRMSRNS") (:opsize 32) (:cpuid :wrmsrns)
  ;; privileged non-serialising MSR write (#GP(0) in unprivileged/flat mode)
  (raise :protection))

(defx86 eretu "F3 0F 01 CA" ()
  (:asm "ERETU") (:page "ERETU") (:opsize 32)
  ;; FRED event return: #UD when CR4.FRED = 0 ([SDM] Vol. 2A, ERETS/ERETU)
  (raise :illegal))
