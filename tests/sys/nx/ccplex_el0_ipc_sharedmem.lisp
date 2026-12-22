;;;; ccplex_el0_ipc_sharedmem.lisp - T210 CCPLEX A57 two-process EL0 IPC & shared memory test:
;;;; Client (ASID 1) and Server (ASID 2) with distinct TTBR0_EL1 L1/L2/L3 4 KiB page tables,
;;;; nG-tagged private pages, a shared physical page mapped into both address spaces, and EL1
;;;; Horizon-style SVC #0x21 (SendSyncRequest) / SVC #0x43 (ReplyAndReceive) executing
;;;; TLBI ASIDE1 + DSB ISH + ISB on each TTBR0_EL1 switch with clean ERET round-trip.
;;;; Note: the A64 TLB model flushes on every TTBR0_EL1 write, so this test verifies isolated
;;;; per-process VA mappings, shared-memory visibility, TLS copy, and TLBI ASIDE1 execution
;;;; rather than stale-TLB retention across ASID switches.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

(defconstant +vbar-pa+      #x7C010800)
(defconstant +vbar-va+      #xFFFFFF807C010800)
(defconstant +el1-mmu-pa+   #x7C010040)
(defconstant +el1-high-pa+  #x7C0100C0)
(defconstant +el1-high-va+  #xFFFFFF807C0100C0)
(defconstant +client-pa+    #x7C010200)
(defconstant +server-pa+    #x7C010300)

;; Page tables (4 KiB granule, T0SZ=25, T1SZ=25, TCR_EL1=0x80190019, A1=0 -> ASID from TTBR0_EL1[55:48]).
(defconstant +mmu-pt-client-l1+ #x80000000)
(defconstant +mmu-pt-kern-l1+   #x80001000)
(defconstant +mmu-pt-server-l1+ #x80002000)
(defconstant +mmu-pt-client-l2+ #x80003000)
(defconstant +mmu-pt-client-l3+ #x80004000)
(defconstant +mmu-pt-server-l2+ #x80005000)
(defconstant +mmu-pt-server-l3+ #x80006000)

;; Process backing pages (physical).
(defconstant +client-priv-pa+ #x80010000)
(defconstant +client-tls-pa+  #x80011000)
(defconstant +client-stk-pa+  #x80012000)
(defconstant +server-priv-pa+ #x80020000)
(defconstant +server-tls-pa+  #x80021000)
(defconstant +server-stk-pa+  #x80022000)
(defconstant +shared-pa+      #x80030000)
(defconstant +kscratch-pa+    #x80040000)
(defconstant +kscratch-va+    #xFFFFFF8080040000)
(defconstant +kexit-pa+       #x80040010)
(defconstant +sp-el1+         #xFFFFFF8080048000)

;; Shared user virtual addresses (distinct PAs for priv/tls/stk; identical PA for shared).
(defconstant +uva-priv+   #x80000000)
(defconstant +uva-tls+    #x80001000)
(defconstant +uva-shared+ #x80002000)
(defconstant +uva-sp+     #x80003F00)

;; Kernel high-VA aliases for cross-process TLS copy.
(defconstant +kva-client-tls+ #xFFFFFF8080011000)
(defconstant +kva-server-tls+ #xFFFFFF8080021000)

;; L3 4 KiB page flags: Valid(1) | Page(2) | AttrIndx=1(4) | AP=01 RW EL1+EL0(#x40) | AF(#x400) | nG(#x800)
(defconstant +mmu-l3-user-ng+ #xC47)

;; TTBR0_EL1 values with embedded 8-bit ASIDs.
(defconstant +ttbr0-client+ (logior (ash 1 48) +mmu-pt-client-l1+))
(defconstant +ttbr0-server+ (logior (ash 2 48) +mmu-pt-server-l1+))

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64 (pa)
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

;; Minimal AArch64 instruction emitter with local label resolution.
(defvar *em-base* 0)
(defvar *em-code* nil)
(defvar *em-labels* nil)
(defvar *em-fixups* nil)

(defun em-begin (pa)
  (setq *em-base* pa *em-code* nil *em-labels* nil *em-fixups* nil))

(defun em-pc ()
  (+ *em-base* (* 4 (length *em-code*))))

(defun em (insn)
  (push (logand insn +all+) *em-code*))

(defun em-label (name)
  (push (cons name (em-pc)) *em-labels*))

(defun em-b (name)
  (push (list (length *em-code*) :b name (em-pc)) *em-fixups*)
  (em #x14000000))

(defun em-beq (name)
  (push (list (length *em-code*) :beq name (em-pc)) *em-fixups*)
  (em #x54000000))

(defun em-flush ()
  (let ((vec (coerce (nreverse *em-code*) 'vector)))
    (dolist (fx *em-fixups*)
      (let* ((idx (first fx))
             (kind (second fx))
             (name (third fx))
             (pc (fourth fx))
             (pair (assoc name *em-labels*)))
        (unless pair (error "unknown label ~S" name))
        (let ((off (ash (- (cdr pair) pc) -2)))
          (setf (aref vec idx)
                (if (eq kind :b)
                    (logior #x14000000 (logand off #x3FFFFFF))
                    (logior #x54000000 (ash (logand off #x7FFFF) 5)))))))
    (dotimes (i (length vec))
      (w32 (+ *em-base* (* i 4)) (aref vec i)))))

(defun em-movz (rd imm16 &optional (hw 0))
  (em (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd)))
(defun em-movk (rd imm16 &optional (hw 0))
  (em (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd)))
(defun em-movn (rd imm16 &optional (hw 0))
  (em (logior #x92800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd)))

(defun em-imm32 (rd val)
  (em-movz rd (logand val #xFFFF) 0)
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0) (em-movk rd hi 1))))

(defun em-kva (rd pa)
  ;; High kernel VA: 0xFFFFFF80_00000000 | pa (32-bit PA in low half)
  (em-movn rd #x007F 2)
  (em-movk rd (logand pa #xFFFF) 0)
  (em-movk rd (logand (ash pa -16) #xFFFF) 1))

(defun em-strw (rt rn &optional (off 0))
  (em (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt)))
(defun em-ldrw (rt rn &optional (off 0))
  (em (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt)))
(defun em-strx (rt rn &optional (off 0))
  (em (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt)))
(defun em-ldrx (rt rn &optional (off 0))
  (em (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt)))
(defun em-addw (rd rn imm12)
  (em (logior #x11000000 (ash imm12 10) (ash rn 5) rd)))
(defun em-addx (rd rn imm12)
  (em (logior #x91000000 (ash imm12 10) (ash rn 5) rd)))
(defun em-subx (rd rn imm12)
  (em (logior #xD1000000 (ash imm12 10) (ash rn 5) rd)))
(defun em-orr (rd rn rm)
  (em (logior #xAA000000 (ash rm 16) (ash rn 5) rd)))
(defun em-cmp (rn imm12)
  (em (logior #xF100001F (ash imm12 10) (ash rn 5))))
(defun em-ubfx (rd rn lsb width)
  (em (logior #xD3400000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash rn 5) rd)))
(defun em-svc (imm16)
  (em (logior #xD4000001 (ash imm16 5))))

(defun setup-page-tables ()
  ;; User Client L1 (ASID 1):
  ;;   Entry 1 (0x40000000..0x7FFFFFFF) -> 1 GiB block RX EL1+EL0 (#x400004C5)
  ;;   Entry 2 (0x80000000..0xBFFFFFFF) -> L2 table
  (w64 (+ +mmu-pt-client-l1+ (* 1 8)) #x400004C5)
  (w64 (+ +mmu-pt-client-l1+ (* 2 8)) (logior +mmu-pt-client-l2+ 3))
  (w64 +mmu-pt-client-l2+ (logior +mmu-pt-client-l3+ 3))
  (w64 (+ +mmu-pt-client-l3+ (* 0 8)) (logior +client-priv-pa+ +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-client-l3+ (* 1 8)) (logior +client-tls-pa+  +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-client-l3+ (* 2 8)) (logior +shared-pa+      +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-client-l3+ (* 3 8)) (logior +client-stk-pa+  +mmu-l3-user-ng+))
  ;; User Server L1 (ASID 2): same VAs, distinct priv/tls/stk PAs, identical shared PA
  (w64 (+ +mmu-pt-server-l1+ (* 1 8)) #x400004C5)
  (w64 (+ +mmu-pt-server-l1+ (* 2 8)) (logior +mmu-pt-server-l2+ 3))
  (w64 +mmu-pt-server-l2+ (logior +mmu-pt-server-l3+ 3))
  (w64 (+ +mmu-pt-server-l3+ (* 0 8)) (logior +server-priv-pa+ +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-server-l3+ (* 1 8)) (logior +server-tls-pa+  +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-server-l3+ (* 2 8)) (logior +shared-pa+      +mmu-l3-user-ng+))
  (w64 (+ +mmu-pt-server-l3+ (* 3 8)) (logior +server-stk-pa+  +mmu-l3-user-ng+))
  ;; Kernel L1 (TTBR1_EL1): 1 GiB EL1-only RW blocks
  (w64 (+ +mmu-pt-kern-l1+ (* 1 8)) #x40000405)
  (w64 (+ +mmu-pt-kern-l1+ (* 2 8)) #x80000405))

(defun step-until (c limit pred label)
  (loop for i below limit
        when (funcall pred) do (return-from step-until i)
        do (ccplex-step)
           (when (/= (a64-exc c) 0)
             (error "UNEXPECTED exc ~D at ~A (PC=#x~X EL=~D ESR=#x~X)"
                    (a64-exc c) label (a64-pc c) (a64-el c) (aref (a64-sr c) +sr-esr-el1+))))
  (error "TIMEOUT at ~A (PC=#x~X EL=~D)" label (a64-pc c) (a64-el c)))

(defun test-el0-ipc-sharedmem ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (setup-page-tables)
  ;; Pre-seed Server private page, zero TLS/shared/kernel scratch
  (w32 +client-priv-pa+ 0)
  (w32 +server-priv-pa+ #x5E5E0002)
  (w32 +client-tls-pa+ 0)
  (w32 (+ +client-tls-pa+ 4) 0)
  (w32 +server-tls-pa+ 0)
  (w32 (+ +server-tls-pa+ 4) 0)
  (w32 +shared-pa+ 0)
  (w32 +kexit-pa+ 0)
  ;; EL3 entry (0x7C010000): drop to EL1h at 0x7C010040
  (em-begin +tzram+)
  (em-movz 0 #x0400)                  ; SCR_EL3: RW=1, NS=0
  (em (logior #xD51E1100 0))          ; msr scr_el3, x0
  (em-movz 0 #x03C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (em (logior #xD51E4000 0))          ; msr spsr_el3, x0
  (em-imm32 0 +el1-mmu-pa+)
  (em (logior #xD51E4020 0))          ; msr elr_el3, x0
  (em #xD5033FDF)                     ; isb
  (em #xD69F03E0)                     ; eret
  (em-flush)
  ;; EL1h MMU init (0x7C010040): enable split TTBR0 (ASID 1) / TTBR1 and jump high
  (em-begin +el1-mmu-pa+)
  (em-movz 1 #xFF00)
  (em (logior #xD518A200 1))          ; msr mair_el1, x1
  (em-movz 2 #x0019 0)
  (em-movk 2 #x8019 1)                ; TCR_EL1: T0SZ=25, T1SZ=25, TG0/TG1=4KB, A1=0, AS=0
  (em (logior #xD5182040 2))          ; msr tcr_el1, x2
  (em-imm32 3 +mmu-pt-client-l1+)
  (em-movk 3 1 3)                     ; ASID 1 in TTBR0_EL1[55:48]
  (em (logior #xD5182000 3))          ; msr ttbr0_el1, x3
  (em-imm32 3 +mmu-pt-kern-l1+)
  (em (logior #xD5182020 3))          ; msr ttbr1_el1, x3
  (em-kva 5 +el1-high-pa+)
  (em (logior #xD5381000 4))          ; mrs x4, sctlr_el1
  (em-movz 6 1)
  (em-orr 4 4 6)
  (em (logior #xD5181000 4))          ; msr sctlr_el1, x4
  (em #xD5033FDF)                     ; isb
  (em (logior #xD61F0000 (ash 5 5)))  ; br x5
  (em-flush)
  ;; EL1h high VA setup (0x7C0100C0): set VBAR_EL1/SP_EL1/SP_EL0 and ERET to EL0t Client
  (em-begin +el1-high-pa+)
  (em-kva 0 +vbar-pa+)
  (em (logior #xD518C000 0))          ; msr vbar_el1, x0
  (em-kva 0 #x80048000)
  (em-addx 31 0 0)                    ; mov sp, x0 (SP_EL1)
  (em-imm32 0 +uva-sp+)
  (em (logior #xD5184100 0))          ; msr sp_el0, x0 (Client SP_EL0)
  (em-movz 0 #x03C0)                  ; SPSR_EL1: EL0t, DAIF masked
  (em (logior #xD5184000 0))          ; msr spsr_el1, x0
  (em-imm32 0 +client-pa+)
  (em (logior #xD5184020 0))          ; msr elr_el1, x0
  (em #xD5033FDF)                     ; isb
  (em #xD69F03E0)                     ; eret
  (em-flush)
  ;; EL0t Client (ASID 1, 0x7C010200)
  (em-begin +client-pa+)
  (em-imm32 8 +uva-priv+)
  (em-imm32 9 #xC11E0001)
  (em-strw 9 8 0)                     ; Client private word
  (em-imm32 8 +uva-tls+)
  (em-imm32 9 #x49504301)             ; 'IPC\x01'
  (em-strw 9 8 0)
  (em-imm32 9 #x12340001)
  (em-strw 9 8 4)                     ; cmd arg
  (em-imm32 8 +uva-shared+)
  (em-imm32 9 #x54414701)             ; 'TAG\x01'
  (em-strw 9 8 0)                     ; write shared page
  (em-svc #x21)                       ; SendSyncRequest -> switches to Server ASID 2
  ;; After ReplyAndReceive switches back to Client ASID 1:
  (em-imm32 8 +uva-priv+)
  (em-ldrw 1 8 0)                     ; w1 = Client private (must still be #xC11E0001)
  (em-imm32 8 +uva-tls+)
  (em-ldrw 2 8 0)                     ; w2 = reply hdr (#x52455002)
  (em-ldrw 3 8 4)                     ; w3 = reply payload (#x12340002)
  (em-imm32 8 +uva-shared+)
  (em-ldrw 4 8 0)                     ; w4 = shared word updated by Server (#x54414702)
  (em-movz 0 0)
  (em-svc #x07)                       ; ExitProcess
  (em #xD503201F)                     ; nop
  (em-flush)
  ;; EL0t Server (ASID 2, 0x7C010300)
  (em-begin +server-pa+)
  (em-imm32 8 +uva-priv+)
  (em-ldrw 12 8 0)                    ; w12 = Server private (#x5E5E0002, no leak from ASID 1!)
  (em-imm32 9 #x5E5E9999)
  (em-strw 9 8 0)                     ; overwrite Server private
  (em-imm32 8 +uva-tls+)
  (em-ldrw 13 8 0)                    ; w13 = copied req hdr (#x49504301)
  (em-ldrw 14 8 4)                    ; w14 = copied req arg (#x12340001)
  (em-imm32 8 +uva-shared+)
  (em-ldrw 15 8 0)                    ; w15 = Client shared word (#x54414701)
  (em-imm32 9 #x54414702)
  (em-strw 9 8 0)                     ; update shared page for Client
  (em-imm32 8 +uva-tls+)
  (em-imm32 9 #x52455002)             ; 'REP\x02'
  (em-strw 9 8 0)
  (em-addw 14 14 1)                   ; arg + 1
  (em-strw 14 8 4)
  (em-svc #x43)                       ; ReplyAndReceive -> switches back to Client ASID 1
  (em #xD503201F)                     ; nop
  (em-flush)
  ;; Lower-EL AArch64 sync vector (VBAR_PA + 0x400 = 0x7C010C00)
  (em-begin (+ +vbar-pa+ #x400))
  (em (logior #xD5385200 10))         ; mrs x10, esr_el1
  (em-ubfx 10 10 0 16)                ; ISS
  (em-cmp 10 #x21)
  (em-beq :send-sync)
  (em-cmp 10 #x43)
  (em-beq :reply-recv)
  (em-cmp 10 #x07)
  (em-beq :exit-proc)
  (em-b :done)
  ;; SVC #0x21: SendSyncRequest (Client ASID 1 -> Server ASID 2)
  (em-label :send-sync)
  (em-kva 10 +client-tls-pa+)
  (em-kva 11 +server-tls-pa+)
  (em-ldrx 9 10 0)
  (em-strx 9 11 0)                    ; copy 8-byte TLS IPC command buffer
  (em-kva 10 +kscratch-pa+)
  (em (logior #xD5384020 9))          ; mrs x9, elr_el1
  (em-strx 9 10 0)                    ; save Client ELR_EL1
  (em (logior #xD5384100 9))          ; mrs x9, sp_el0
  (em-strx 9 10 8)                    ; save Client SP_EL0
  (em-imm32 9 +mmu-pt-server-l1+)
  (em-movk 9 2 3)                     ; ASID 2
  (em (logior #xD5182000 9))          ; msr ttbr0_el1, x9
  (em-movz 0 0)
  (em-movk 0 1 3)                     ; ASID 1 in x0[63:48]
  (em (logior #xD5088740 0))          ; tlbi aside1, x0
  (em #xD5033B9F)                     ; dsb ish
  (em #xD5033FDF)                     ; isb
  (em-imm32 9 +uva-sp+)
  (em (logior #xD5184100 9))          ; msr sp_el0, x9
  (em-imm32 9 +server-pa+)
  (em (logior #xD5184020 9))          ; msr elr_el1, x9
  (em-movz 9 #x03C0)
  (em (logior #xD5184000 9))          ; msr spsr_el1, x9
  (em-b :done)
  ;; SVC #0x43: ReplyAndReceive (Server ASID 2 -> Client ASID 1)
  (em-label :reply-recv)
  (em-kva 10 +server-tls-pa+)
  (em-kva 11 +client-tls-pa+)
  (em-ldrx 9 10 0)
  (em-strx 9 11 0)                    ; copy 8-byte TLS IPC reply buffer
  (em-imm32 9 +mmu-pt-client-l1+)
  (em-movk 9 1 3)                     ; ASID 1
  (em (logior #xD5182000 9))          ; msr ttbr0_el1, x9
  (em-movz 0 0)
  (em-movk 0 2 3)                     ; ASID 2 in x0[63:48]
  (em (logior #xD5088740 0))          ; tlbi aside1, x0
  (em #xD5033B9F)                     ; dsb ish
  (em #xD5033FDF)                     ; isb
  (em-kva 10 +kscratch-pa+)
  (em-ldrx 9 10 0)
  (em (logior #xD5184020 9))          ; msr elr_el1, x9
  (em-ldrx 9 10 8)
  (em (logior #xD5184100 9))          ; msr sp_el0, x9
  (em-movz 9 #x03C0)
  (em (logior #xD5184000 9))          ; msr spsr_el1, x9
  (em-movz 0 0)
  (em-b :done)
  ;; SVC #0x07: ExitProcess
  (em-label :exit-proc)
  (em-kva 10 +kexit-pa+)
  (em-imm32 9 #xCAFEBABE)
  (em-strw 9 10 0)
  (em-label :done)
  (em #xD69F03E0)                     ; eret
  (em-flush)
  ;; Release CCPLEX core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    (step-until c 200 (lambda () (and (= (a64-el c) 0) (= (a64-pc c) +client-pa+))) "boot-to-client")
    (check "booted into EL0t Client with ASID 1 TTBR0_EL1"
           (list (a64-el c) (aref (a64-sr c) +sr-ttbr0-el1+))
           (list 0 +ttbr0-client+))
    (step-until c 200 (lambda () (and (= (a64-el c) 1) (= (a64-pc c) (+ +vbar-va+ #x400)))) "svc-21-trap")
    (check "Client trapped SVC #0x21 (SendSyncRequest)"
           (list (ash (aref (a64-sr c) +sr-esr-el1+) -26)
                 (logand (aref (a64-sr c) +sr-esr-el1+) #xFFFF))
           '(#x15 #x21))
    (step-until c 200 (lambda () (and (= (a64-el c) 0) (= (a64-pc c) +server-pa+))) "switch-to-server")
    (check "EL1 switched to EL0t Server with ASID 2 TTBR0_EL1"
           (list (a64-el c) (aref (a64-sr c) +sr-ttbr0-el1+))
           (list 0 +ttbr0-server+))
    (step-until c 200 (lambda () (and (= (a64-el c) 1) (= (a64-pc c) (+ +vbar-va+ #x400)))) "svc-43-trap")
    (check "Server saw isolated private page, copied TLS cmd, and shared page"
           (list (aref (a64-x c) 12) (aref (a64-x c) 13) (aref (a64-x c) 14) (aref (a64-x c) 15)
                 (logand (aref (a64-sr c) +sr-esr-el1+) #xFFFF))
           '(#x5E5E0002 #x49504301 #x12340002 #x54414701 #x43))
    (step-until c 200 (lambda () (and (= (a64-el c) 0) (= (aref (a64-sr c) +sr-ttbr0-el1+) +ttbr0-client+))) "return-to-client")
    (step-until c 200 (lambda () (and (= (a64-el c) 1) (= (a64-pc c) (+ +vbar-va+ #x400)))) "svc-07-trap")
    (check "Client kept private page, received TLS reply and shared update"
           (list (aref (a64-x c) 1) (aref (a64-x c) 2) (aref (a64-x c) 3) (aref (a64-x c) 4)
                 (r32 +server-priv-pa+) (logand (aref (a64-sr c) +sr-esr-el1+) #xFFFF))
           '(#xC11E0001 #x52455002 #x12340002 #x54414702 #x5E5E9999 #x07))
    (step-until c 200 (lambda () (and (= (a64-el c) 0) (= (r32 +kexit-pa+) #xCAFEBABE))) "exit-eret")
    (check "ExitProcess recorded exit code and returned cleanly to EL0t"
           (list (a64-el c) (r32 +kexit-pa+) (aref *ccplex-svcs* #x21)
                 (aref *ccplex-svcs* #x43) (aref *ccplex-svcs* #x07))
           '(0 #xCAFEBABE 1 1 1)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_el0_ipc_sharedmem: all passed~%"))

(test-el0-ipc-sharedmem)
