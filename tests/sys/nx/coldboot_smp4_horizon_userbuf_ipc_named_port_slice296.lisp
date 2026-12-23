;;;; coldboot_smp4_horizon_userbuf_ipc_named_port_slice296.lisp - Slice 296:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Dynamic Named Port & User-Buffer IPC
;;;;   (SVC #0x71 ManageNamedPort + SVC #0x1F ConnectToNamedPort + SVC #0x41 AcceptSession
;;;;    + SVC #0x22 SendSyncRequestWithUserBuffer + SVC #0x44 ReplyAndReceiveWithUserBuffer)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2960004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #3) -> NS EL2h (distinct
;;;;      per-core CNTVOFF_EL2 = (core_id + 1) * #x1000) -> EL1h with Stage-1 4 KiB MMU
;;;;      enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00) and CNTKCTL_EL1 = 3.
;;;;   3) Core 0 drops to EL0t and dynamically registers named port "ubuf" (#x66756275)
;;;;      via SVC #0x71 ManageNamedPort(name_ptr, max_sessions=3) -> #x00070001
;;;;      (plus negative duplicate name "ubuf" -> #xE401).
;;;;   4) Cores 1..3 connect to "ubuf" via SVC #0x1F ConnectToNamedPort -> client session
;;;;      handles #x00010001..#x00010003. Core 0 accepts all 3 via SVC #0x41 AcceptSession
;;;;      -> server session handles #x00020001..#x00020003.
;;;;   5) Each client allocates a 4 KiB-aligned user buffer outside TLS (+ubuf-base+ +
;;;;      core*#x1000), tests unaligned buf_va+1 -> #xE001, writes a 16-word (64-byte)
;;;;      "UBFI" message, and calls SVC #0x22 SendSyncRequestWithUserBuffer.
;;;;   6) Core 0 loops calling SVC #0x44 ReplyAndReceiveWithUserBuffer: EL1 copies the
;;;;      64-byte request from client's user buffer into Core 0's user buffer and wakes
;;;;      Core 0 via SGI #3; Core 0 computes a 32-bit rolling XOR+add checksum over all
;;;;      16 words, writes "UBFO" + checksum, and loops SVC #0x44 to copy the reply back
;;;;      into the client's user buffer.
;;;;   7) Each client verifies "UBFO" + exact checksum, verifies TPIDRRO_EL0 TLS is
;;;;      untouched (0), closes its session (SVC #0x16), verifies monotonic CNTVCT_EL0,
;;;;      and exits (SVC #0x07). Core 0 sends final reply (count=0), closes server port
;;;;      #x00070001 (SVC #0x16), and exits (SVC #0x07).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-userbuf-ipc-named-port-slice296
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-userbuf-ipc-named-port-slice296)

(defvar *s296-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s296-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+         #x80030000) ; L3[#x30] AP=00 (EL1-only RW)

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core
(defconstant +ubuf-base+     #x80220000) ; 4 cores x #x1000 (4 KiB-aligned, outside TLS!)
(defconstant +srv-hdls+      #x80224000) ; Core 0 server session handle array
(defconstant +port-name-buf+ #x80224100) ; Core 0 EL0 "ubuf" name buffer

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +sgi-ipc+       3)
(defconstant +isenabler0+    #x00000008) ; SGI #3
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +sgir-core0-3+  #x00018003) ; Filter=00 (target list), CPU0 (bit 0), NSATT=1, INTID=3

(defconstant +boot-seed+     #xB2960004)
(defconstant +done-mark+     #xD2960000)
(defconstant +done-magic+    #x55424600) ; "UBF\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-unaligned+ #xE001)
(defconstant +res-not-found+ #xE401)
(defconstant +res-inv-hdl+   #xE401)

;; Named port & user-buffer IPC constants
(defconstant +port-ubuf+     #x66756275) ; "ubuf"
(defconstant +port-hdl-base+ #x00070000) ; atomic inc yields #x00070001
(defconstant +cli-hdl-base+  #x00010000) ; atomic inc yields #x00010001..#x00010003
(defconstant +srv-hdl-base+  #x00020000) ; atomic inc yields #x00020001..#x00020003
(defconstant +ubfi-magic+    #x49464255) ; "UBFI"
(defconstant +ubfo-magic+    #x4F464255) ; "UBFO"
(defconstant +ubuf-words+    16)         ; 16 words = 64-byte message
(defconstant +ubuf-size+     #x1000)     ; 4 KiB user buffer size

;; Horizon SVCs
(defconstant +svc-exit+               #x07)
(defconstant +svc-close-handle+       #x16)
(defconstant +svc-connect-port+       #x1F)
(defconstant +svc-send-sync-ubuf+     #x22)
(defconstant +svc-accept-session+     #x41)
(defconstant +svc-reply-and-rcv-ubuf+ #x44)
(defconstant +svc-manage-named-port+  #x71)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-port-name+     #x000) ; u32: "ubuf" (#x66756275)
(defconstant +k-port-valid+    #x004) ; u32: 1 when registered
(defconstant +k-port-open+     #x008) ; u32: 1 while server port open
(defconstant +k-port-max+      #x00C) ; u32: max_sessions (3)
(defconstant +k-port-hdl+      #x010) ; u32: #x00070001
(defconstant +k-sess-count+    #x014) ; u32: accepted/allocated count
(defconstant +k-next-port-hdl+ #x018) ; u32: starts at #x00070000
(defconstant +k-next-cli-hdl+  #x01C) ; u32: starts at #x00010000
(defconstant +k-next-srv-hdl+  #x020) ; u32: starts at #x00020000
(defconstant +k-sess-table+    #x040) ; 4 slots x 32 bytes: [cli_hdl, srv_hdl, owner, open, buf_va, req_cnt, 0, 0]

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+           #x000) ; 4 words
(defconstant +mb-el2-cur+           #x010) ; 4 words
(defconstant +mb-el1-cur+           #x020) ; 4 words
(defconstant +mb-el1-tls+           #x030) ; 4 words
(defconstant +mb-cntvoff-exp+       #x040) ; 4 words
(defconstant +mb-ring-lock+         #x050) ; scalar spinlock
(defconstant +mb-ring-head+         #x054) ; scalar
(defconstant +mb-ring-tail+         #x058) ; scalar
(defconstant +mb-ipc-processed+     #x05C) ; scalar (expect 3)
(defconstant +mb-sgi3-cnt+          #x060) ; scalar (Core 0 SGI #3 IRQ count)
(defconstant +mb-sgi3-last-iar+     #x064) ; scalar (Core 0 last GICC_IAR)
(defconstant +mb-svc-manage-cnt+    #x068) ; scalar (expect 2: 1 valid + 1 dup)
(defconstant +mb-svc-accept-cnt+    #x06C) ; scalar (expect 3)
(defconstant +mb-svc-ubuf-send-cnt+ #x070) ; scalar (expect 6: 3 unaligned + 3 valid)
(defconstant +mb-svc-ubuf-rr-cnt+   #x074) ; scalar (expect 4: 3 wait/rcv + 1 final no_wait)
(defconstant +mb-svc-conn-cnt+      #x078) ; scalar (expect 3)
(defconstant +mb-svc-close-cnt+     #x07C) ; scalar (expect 4: 3 clients + 1 server port)
(defconstant +mb-svc-done-cnt+      #x080) ; scalar (expect 4)
(defconstant +mb-done-flag+         #x084) ; scalar
(defconstant +mb-unexp-cnt+         #x088) ; scalar
(defconstant +mb-unexp-esr+         #x08C) ; scalar
(defconstant +mb-unexp-el+          #x090) ; scalar
(defconstant +mb-kinit-done+        #x094) ; scalar
(defconstant +mb-port-ready+        #x098) ; scalar
(defconstant +mb-accept-head+       #x09C) ; scalar
(defconstant +mb-accept-tail+       #x0A0) ; scalar
(defconstant +mb-accept-buf+        #x0B0) ; 4 words (pending srv_hdl)
(defconstant +mb-reply-ready+       #x0C0) ; 4 words
(defconstant +mb-ring-buf+          #x0D0) ; 4 words (client core_id)
(defconstant +mb-ring-hdl+          #x0E0) ; 4 words (srv_hdl)
(defconstant +mb-ring-ubuf+         #x0F0) ; 4 words (client buf_va)

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+        #x00)
(defconstant +rec-manage-res+     #x04) ; Core 0: ManageNamedPort valid res (0)
(defconstant +rec-port-hdl+       #x08) ; Core 0: server port handle (#x00070001)
(defconstant +rec-dup-manage-res+ #x0C) ; Core 0: duplicate ManageNamedPort res (#xE401)
(defconstant +rec-conn-res+       #x10) ; Client: ConnectToNamedPort res (0)
(defconstant +rec-handle+         #x14) ; Client: cli_hdl / Core 0: last srv_hdl
(defconstant +rec-unalign-res+    #x18) ; Client: unaligned ubuf res (#xE001)
(defconstant +rec-send-res+       #x1C) ; Client: SendSyncRequestWithUserBuffer res (0)
(defconstant +rec-ubfo-magic+     #x20) ; Client: reply word[0] ("UBFO")
(defconstant +rec-ubfo-cksum+     #x24) ; Client: reply word[1] (32-bit rolling XOR+add)
(defconstant +rec-ubfo-word2+     #x28) ; Client: reply word[2] (0)
(defconstant +rec-tls-dirty+      #x2C) ; Client: OR of TPIDRRO_EL0 words 0..2 (expect 0)
(defconstant +rec-close-res+      #x30) ; All: CloseHandle res (0)
(defconstant +rec-cntvct-mono+    #x34) ; All: monotonic CNTVCT_EL0 flag (1)
(defconstant +rec-cntvct-t0+      #x38)
(defconstant +rec-cntvct-t1+      #x3C)
(defconstant +rec-srv-served+     #x40) ; Core 0: served client count (expect 3)
(defconstant +rec-srv-bad-ubfi+   #x44) ; Core 0: bad UBFI magic count (expect 0)
(defconstant +rec-srv-final-res+  #x48) ; Core 0: final count=0 ReplyAndReceive res (0)
(defconstant +rec-srv-accepted+   #x4C) ; Core 0: accepted count (expect 3)
(defconstant +rec-magic+          #x50)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

(defun ubuf-checksum (core)
  (let ((ck 0)
        (base (logior #x10000000 (ash core 16))))
    (dotimes (i +ubuf-words+ ck)
      (let ((w (if (zerop i) +ubfi-magic+ (logand (+ base i) #xFFFFFFFF))))
        (setq ck (logand (+ (logxor ck w) (1+ i)) #xFFFFFFFF))))))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-lo (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hi (off-words)       (logior #x54000008 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ls (off-words)       (logior #x54000009 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w (rd rn rm)       (logior #x0B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)       (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) 63) (- 63 sh)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Emitter
(defvar *s296-emit-pc* 0)
(defun emit-at (addr) (setq *s296-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s296-emit-pc* insn)
  (incf *s296-emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *s296-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s296-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop *s296-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop *s296-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s296-emit-pc*) -2)))))
(defun emit-delay (iters)
  (emit-imm32 12 iters)
  (let ((loop *s296-emit-pc*))
    (emit (a64-sub-w-imm 12 12 1))
    (emit (a64-cbnz-w 12 (ash (- loop *s296-emit-pc*) -2)))))
(defun emit-copy-16words (src-reg dst-reg tmp-reg idx-reg)
  ;; Copies 16 u32 words (64 bytes) from [src-reg] to [dst-reg].
  ;; Clobbers tmp-reg, idx-reg, and W15 (actually uses caller-supplied idx-reg only if dst/src preserved).
  (emit-imm32 idx-reg 0)
  (let ((loop *s296-emit-pc*))
    (emit (a64-ldrw tmp-reg src-reg 0))
    (emit (a64-strw tmp-reg dst-reg 0))
    (emit (a64-add-x-imm src-reg src-reg 4))
    (emit (a64-add-x-imm dst-reg dst-reg 4))
    (emit (a64-add-w-imm idx-reg idx-reg 1))
    (emit (a64-cmp-w-imm idx-reg +ubuf-words+))
    (emit (a64-b-lo (ash (- loop *s296-emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
(defun put-bpmp-lits (vals)
  (let ((addr +iram-lit+))
    (dolist (v vals)
      (w32 addr v)
      (incf addr 4))))
(defun emit-vec-branch (base off target)
  (let ((va (+ base off)))
    (w32 va (a64-b (ash (- target va) -2)))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 24 +shared+)
  (emit-imm32 26 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 26 27 28)
  (emit (a64-mrs 3 el-tag 5 2 0 25))
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit-imm32 25 el-tag)
  (emit (a64-strw 25 24 +mb-unexp-el+))
  (emit (a64-b 0)))

;; Shared Stage-1 4 KiB identity page tables
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; DRAM d0/d1
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+))
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+)))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #3 + release Cores 1..3 -> NS EL2h)
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = #x505
  (emit (a64-isb))

  ;; Core 0 enables GICD, SYSCTR, and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s296-emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))                            ; SYSCTR enable
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *s296-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #3 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #3
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))

  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (programs distinct per-core CNTVOFF_EL2)
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  ;; Distinct per-core CNTVOFF_EL2 = (core_id + 1) * #x1000
  (emit (a64-add-x-imm 9 19 1))
  (emit (a64-lsl-x-imm 9 9 12))
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2
  (emit (a64-strw 9 21 +mb-cntvoff-exp+))
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 3: 4-Core EL0t (no MPIDR_EL1 read in EL0t!)
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=TPIDRRO_EL0,
;;            X23=handle, X29=buf_va (+ubuf-base+ + core_id * #x1000)
;; Does NOT use X24..X28 (reserved for IRQ handler)!
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-mrs 3 3 13 0 3 22))                        ; X22 = TPIDRRO_EL0
  (emit-imm32 29 +ubuf-base+)
  (emit (a64-add-x-lsl 29 29 19 12))                    ; X29 = dedicated 4 KiB user buffer

  ;; All 4 cores verify monotonic CNTVCT_EL0 tick progression (CNTKCTL_EL1.EL0VCTEN=1)
  (emit (a64-mrs 3 3 14 0 2 10))                        ; X10 = CNTVCT_EL0 (t0)
  (emit (a64-strw 10 21 +rec-cntvct-t0+))
  (emit-delay 60)
  (emit (a64-mrs 3 3 14 0 2 11))                        ; X11 = CNTVCT_EL0 (t1)
  (emit (a64-strw 11 21 +rec-cntvct-t1+))
  (emit (a64-cmp-x 11 10))
  (let ((b-not-mono *s296-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-cntvct-mono+))
    (patch32 b-not-mono (a64-b-ls (ash (- *s296-emit-pc* b-not-mono) -2))))

  ;; Branch: Core 0 = server, Cores 1..3 = clients
  (emit (a64-cbz-w 19 0))
  (let ((b-core0 (- *s296-emit-pc* 4)))
    ;; --- Cores 1..3 (EL0t User-Buffer IPC Clients) ---
    ;; Wait for Core 0 to dynamically register "ubuf" via SVC #0x71 ManageNamedPort
    (let ((wait-port *s296-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-port-ready+))
      (emit (a64-cbz-w 9 (ash (- wait-port *s296-emit-pc*) -2))))

    ;; 1) ConnectToNamedPort("ubuf") -> X0=0, X1=cli_hdl (#x00010001..#x00010003)
    (emit-imm32 0 +port-ubuf+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-conn-res+))
    (emit (a64-strw 1 21 +rec-handle+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = cli_hdl

    ;; 2) Negative test: unaligned user buffer (buf_va + 1) -> expect #xE001
    (emit (a64-add-x-imm 0 29 1))
    (emit-imm32 1 +ubuf-size+)
    (emit (a64-add-x-imm 2 23 0))
    (emit (a64-svc +svc-send-sync-ubuf+))
    (emit (a64-strw 0 21 +rec-unalign-res+))

    ;; 3) Fill 16-word (64-byte) "UBFI" request in dedicated user buffer (NOT TLS!)
    (emit-imm32 9 +ubfi-magic+)
    (emit (a64-strw 9 29 0))                            ; word[0] = "UBFI"
    (emit-imm32 10 #x10000000)
    (emit (a64-lsl-x-imm 11 19 16))
    (emit (a64-orr-x 10 10 11))                         ; base = #x10000000 | (core_id << 16)
    (emit-imm32 11 1)                                   ; i = 1
    (emit (a64-add-x-imm 12 29 4))
    (let ((fill-loop *s296-emit-pc*))
      (emit (a64-add-w 13 10 11))                       ; base + i
      (emit (a64-strw 13 12 0))
      (emit (a64-add-x-imm 12 12 4))
      (emit (a64-add-w-imm 11 11 1))
      (emit (a64-cmp-w-imm 11 +ubuf-words+))
      (emit (a64-b-lo (ash (- fill-loop *s296-emit-pc*) -2))))
    (emit (a64-dsb-ish))

    ;; 4) SendSyncRequestWithUserBuffer(buf_va, size=#x1000, cli_hdl)
    (emit (a64-add-x-imm 0 29 0))
    (emit-imm32 1 +ubuf-size+)
    (emit (a64-add-x-imm 2 23 0))
    (emit (a64-svc +svc-send-sync-ubuf+))
    (emit (a64-strw 0 21 +rec-send-res+))

    ;; 5) Read Core 0's "UBFO" + checksum reply from user buffer
    (emit (a64-ldrw 9 29 0))
    (emit (a64-strw 9 21 +rec-ubfo-magic+))
    (emit (a64-ldrw 9 29 4))
    (emit (a64-strw 9 21 +rec-ubfo-cksum+))
    (emit (a64-ldrw 9 29 8))
    (emit (a64-strw 9 21 +rec-ubfo-word2+))

    ;; 6) Verify TPIDRRO_EL0 TLS words 0..2 are completely untouched (0)
    (emit (a64-ldrw 9 22 0))
    (emit (a64-ldrw 10 22 4))
    (emit (a64-orr-x 9 9 10))
    (emit (a64-ldrw 10 22 8))
    (emit (a64-orr-x 9 9 10))
    (emit (a64-strw 9 21 +rec-tls-dirty+))

    ;; 7) CloseHandle(cli_hdl)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-handle+))
    (emit (a64-strw 0 21 +rec-close-res+))

    (let ((b-exit-client *s296-emit-pc*)) (emit 0)

      ;; --- Core 0 (EL0t Dynamic Named Port & User-Buffer Server Loop) ---
      (patch32 b-core0 (a64-cbz-w 19 (ash (- *s296-emit-pc* b-core0) -2)))

      ;; 1) Write "ubuf" at +port-name-buf+ and call SVC #0x71 ManageNamedPort(ptr, max=3)
      (emit-imm32 10 +port-name-buf+)
      (emit-imm32 9 +port-ubuf+)
      (emit (a64-strw 9 10 0))
      (emit (a64-strw 31 10 4))                         ; null terminator (WZR = 31)
      (emit (a64-dsb-ish))

      (emit (a64-add-x-imm 0 10 0))                     ; X0 = name_ptr
      (emit-imm32 1 3)                                  ; X1 = max_sessions = 3
      (emit (a64-svc +svc-manage-named-port+))
      (emit (a64-strw 0 21 +rec-manage-res+))
      (emit (a64-strw 1 21 +rec-port-hdl+))
      (emit (a64-add-x-imm 23 1 0))                     ; X23 = server port handle (#x00070001)

      ;; 2) Negative duplicate ManageNamedPort("ubuf") -> expect #xE401
      (emit-imm32 0 +port-name-buf+)
      (emit-imm32 1 3)
      (emit (a64-svc +svc-manage-named-port+))
      (emit (a64-strw 0 21 +rec-dup-manage-res+))

      ;; 3) Signal Cores 1..3 that "ubuf" is live
      (emit-imm32 9 1)
      (emit (a64-strw 9 20 +mb-port-ready+))
      (emit (a64-dsb-ish))

      ;; 4) Accept all 3 client sessions via SVC #0x41 AcceptSession(port_hdl)
      (emit (a64-strw 31 21 +rec-srv-accepted+))        ; i = 0
      (let ((acc-loop *s296-emit-pc*))
        (emit (a64-add-x-imm 0 23 0))                   ; X0 = port_hdl (#x00070001)
        (emit (a64-svc +svc-accept-session+))
        (emit (a64-ldrw 14 21 +rec-srv-accepted+))      ; reload i (X14 clobbered by SVC)
        (emit-imm32 10 +srv-hdls+)
        (emit (a64-add-x-lsl 10 10 14 2))
        (emit (a64-strw 1 10 0))                        ; srv_hdls[i] = srv_hdl
        (emit (a64-add-w-imm 14 14 1))
        (emit (a64-strw 14 21 +rec-srv-accepted+))
        (emit (a64-cmp-w-imm 14 3))
        (emit (a64-b-lo (ash (- acc-loop *s296-emit-pc*) -2))))

      ;; 5) User-buffer server loop via SVC #0x44 ReplyAndReceiveWithUserBuffer
      ;;    X14 holds current reply_target (0 initially) — preserve across loop?
      ;;    No, keep reply_target in X14 is NOT safe across SVC? Actually our SVC preserves X9..X18?
      ;;    No! SVC clobbers X9..X18! So store reply_target in [X21, +rec-handle+]!
      (emit (a64-strw 31 21 +rec-handle+))              ; reply_target = 0 initially
      (let ((srv-loop *s296-emit-pc*))
        (emit (a64-add-x-imm 0 29 0))                   ; X0 = srv_buf_va
        (emit-imm32 1 +ubuf-size+)                      ; X1 = size (#x1000)
        (emit-imm32 2 +srv-hdls+)                       ; X2 = handles array
        (emit-imm32 3 3)                                ; X3 = count (3)
        (emit (a64-ldrw 4 21 +rec-handle+))             ; X4 = reply_target
        (emit (a64-svc +svc-reply-and-rcv-ubuf+))
        (emit (a64-strw 1 21 +rec-handle+))             ; save received srv_hdl

        ;; Check word[0] == "UBFI"
        (emit (a64-ldrw 9 29 0))
        (emit-imm32 10 +ubfi-magic+)
        (emit (a64-cmp-w 9 10))
        (let ((b-ok *s296-emit-pc*)) (emit 0)
          (emit (a64-ldrw 12 21 +rec-srv-bad-ubfi+))
          (emit (a64-add-w-imm 12 12 1))
          (emit (a64-strw 12 21 +rec-srv-bad-ubfi+))
          (patch32 b-ok (a64-b-eq (ash (- *s296-emit-pc* b-ok) -2))))

        ;; Compute 32-bit rolling XOR+add checksum over all 16 words in srv_buf_va
        (emit-imm32 10 0)                               ; ck = 0
        (emit-imm32 11 0)                               ; i = 0
        (emit (a64-add-x-imm 12 29 0))                  ; ptr = srv_buf_va
        (let ((ck-loop *s296-emit-pc*))
          (emit (a64-ldrw 13 12 0))
          (emit (a64-eor-w 10 10 13))                   ; ck ^= word[i]
          (emit (a64-add-w-imm 11 11 1))                ; i + 1
          (emit (a64-add-w 10 10 11))                   ; ck += (i + 1)
          (emit (a64-add-x-imm 12 12 4))
          (emit (a64-cmp-w-imm 11 +ubuf-words+))
          (emit (a64-b-lo (ash (- ck-loop *s296-emit-pc*) -2))))

        ;; Write "UBFO" + checksum + zeros into srv_buf_va
        (emit-imm32 9 +ubfo-magic+)
        (emit (a64-strw 9 29 0))                        ; word[0] = "UBFO"
        (emit (a64-strw 10 29 4))                       ; word[1] = checksum
        (emit-imm32 11 2)
        (emit (a64-add-x-imm 12 29 8))
        (let ((z-loop *s296-emit-pc*))
          (emit (a64-strw 31 12 0))
          (emit (a64-add-x-imm 12 12 4))
          (emit (a64-add-w-imm 11 11 1))
          (emit (a64-cmp-w-imm 11 +ubuf-words+))
          (emit (a64-b-lo (ash (- z-loop *s296-emit-pc*) -2))))
        (emit (a64-dsb-ish))

        ;; Increment served_cnt
        (emit (a64-ldrw 12 21 +rec-srv-served+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-srv-served+))
        (emit (a64-cmp-w-imm 12 3))
        (emit (a64-b-lo (ash (- srv-loop *s296-emit-pc*) -2))))

      ;; 6) Final SVC #0x44 with count=0 (no_wait) to deliver 3rd reply
      (emit (a64-add-x-imm 0 29 0))
      (emit-imm32 1 +ubuf-size+)
      (emit-imm32 2 +srv-hdls+)
      (emit-imm32 3 0)                                  ; count = 0 -> reply only
      (emit (a64-ldrw 4 21 +rec-handle+))
      (emit (a64-svc +svc-reply-and-rcv-ubuf+))
      (emit (a64-strw 0 21 +rec-srv-final-res+))

      ;; 7) Close server port handle (#x00070001)
      (emit (a64-add-x-imm 0 23 0))
      (emit (a64-svc +svc-close-handle+))
      (emit (a64-strw 0 21 +rec-close-res+))

      (patch32 b-exit-client (a64-b (ash (- *s296-emit-pc* b-exit-client) -2)))))

  ;; Write record magic & core_id, exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + Dynamic Named Ports + AcceptSession +
;;           User-Buffer IPC SVC #0x22 / #0x44 + SGI #3 IRQ)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = EL0VCTEN | EL0PCTEN

  ;; Enable Stage-1 MMU
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; NS GICv2 per-core interface + SGI #3 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r0+)
  (emit (a64-strw 9 8 #x400))                           ; GICD_IPRIORITYR0: SGI #3 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Core 0 initializes handle allocators in +kdata+, signals Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-client *s296-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-hdl-base+)
    (emit (a64-strw 10 9 +k-next-port-hdl+))
    (emit-imm32 10 +cli-hdl-base+)
    (emit (a64-strw 10 9 +k-next-cli-hdl+))
    (emit-imm32 10 +srv-hdl-base+)
    (emit (a64-strw 10 9 +k-next-srv-hdl+))
    (emit (a64-dsb-ish))
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-kinit-done+))
    (emit (a64-dsb-ish))
    (let ((b-to-el0 *s296-emit-pc*)) (emit 0)
      (patch32 b-client (a64-b-ne (ash (- *s296-emit-pc* b-client) -2)))
      (let ((wait-kinit *s296-emit-pc*))
        (emit (a64-ldrw 9 20 +mb-kinit-done+))
        (emit (a64-cbz-w 9 (ash (- wait-kinit *s296-emit-pc*) -2))))
      (patch32 b-to-el0 (a64-b (ash (- *s296-emit-pc* b-to-el0) -2)))))

  ;; Drop EL1h -> EL0t with X0 = core_id
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors (both #x280 and #x480 route to +el1-irq-spx+)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Current-EL SPx / Lower-EL IRQ Handler (uses X24..X28 only!)
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not-sgi *s296-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-ldrw 28 25 +mb-sgi3-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi3-cnt+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not-sgi (a64-b-ne (ash (- *s296-emit-pc* b-not-sgi) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s296-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X23 and X29!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s296-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x71: ManageNamedPort(name_ptr=X0, max_sessions=W1) -> X0=res, X1=port_hdl
    (emit (a64-cmp-w-imm 15 +svc-manage-named-port+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-manage-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-dup (- *s296-emit-pc* 4)))
        (emit (a64-ldrw 12 0 0))                        ; W12 = *(u32*)name_ptr
        (emit (a64-strw 12 10 +k-port-name+))
        (emit (a64-strw 1 10 +k-port-max+))
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 +k-port-valid+))
        (emit (a64-strw 12 10 +k-port-open+))
        (emit-imm32 11 (+ +kdata+ +k-next-port-hdl+))
        (emit-atomic-inc 11 12 13)                      ; W12 = #x00070001
        (emit (a64-strw 12 10 +k-port-hdl+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-add-x-imm 1 12 0))
        (emit (a64-eret))
        (patch32 b-dup (a64-cbnz-w 12 (ash (- *s296-emit-pc* b-dup) -2)))
        (emit-imm32 0 +res-not-found+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32=W0) -> X0=res, X1=cli_hdl
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 11 (+ +shared+ +mb-ring-lock+))
      (emit-lock-acquire 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-bad1 (- *s296-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-bad2 (- *s296-emit-pc* 4)))
          (emit (a64-ldrw 12 10 +k-port-name+))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad3 *s296-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 +k-sess-count+))
            (emit (a64-ldrw 13 10 +k-port-max+))
            (emit (a64-cmp-w 12 13))
            (let ((b-bad4 *s296-emit-pc*)) (emit 0)
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 +k-sess-count+))
              ;; Allocate paired cli_hdl (#x00010001..) and srv_hdl (#x00020001..)
              (emit (a64-ldrw 12 10 +k-next-cli-hdl+))
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 +k-next-cli-hdl+))
              (emit (a64-ldrw 13 10 +k-next-srv-hdl+))
              (emit (a64-add-w-imm 13 13 1))
              (emit (a64-strw 13 10 +k-next-srv-hdl+))
              ;; Populate +k-sess-table+[cli_hdl & 3] (stride 32 bytes)
              (emit (a64-and-w-3 14 12))
              (emit-imm32 10 (+ +kdata+ +k-sess-table+))
              (emit (a64-add-x-lsl 10 10 14 5))
              (emit (a64-strw 12 10 #x00))              ; cli_hdl
              (emit (a64-strw 13 10 #x04))              ; srv_hdl
              (emit (a64-mrs 3 0 0 0 5 14))
              (emit (a64-and-w-3 14 14))
              (emit (a64-strw 14 10 #x08))              ; owner_core
              (emit-imm32 14 1)
              (emit (a64-strw 14 10 #x0C))              ; open = 1
              (emit (a64-strw 31 10 #x10))              ; buf_va = 0
              (emit (a64-strw 31 10 #x14))              ; req_cnt = 0
              ;; Enqueue srv_hdl in accept ring
              (emit-imm32 10 +shared+)
              (emit (a64-ldrw 14 10 +mb-accept-head+))
              (emit (a64-add-x-imm 15 10 +mb-accept-buf+))
              (emit (a64-add-x-lsl 15 15 14 2))
              (emit (a64-strw 13 15 0))                 ; accept_buf[head] = srv_hdl
              (emit (a64-add-w-imm 14 14 1))
              (emit (a64-strw 14 10 +mb-accept-head+))
              (emit (a64-dsb-ish))
              (emit (a64-strw 31 11 0))                 ; release lock
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-add-x-imm 1 12 0))             ; X1 = cli_hdl
              (emit (a64-eret))
              (patch32 b-bad1 (a64-cbz-w 12 (ash (- *s296-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-cbz-w 12 (ash (- *s296-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s296-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-b-hs (ash (- *s296-emit-pc* b-bad4) -2)))
              (emit (a64-strw 31 11 0))                 ; release lock
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-not-found+)
              (emit-imm32 1 0)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x41: AcceptSession(port_hdl=W0) -> X0=res, X1=srv_hdl
    (emit (a64-cmp-w-imm 15 +svc-accept-session+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-accept-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-hdl+))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s296-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-port-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-bad2 (- *s296-emit-pc* 4)))
          (emit-imm32 10 +shared+)
          (let ((wait-acc *s296-emit-pc*))
            (emit (a64-ldrw 12 10 +mb-accept-head+))
            (emit (a64-ldrw 13 10 +mb-accept-tail+))
            (emit (a64-cmp-w 13 12))
            (emit (a64-b-hs (ash (- wait-acc *s296-emit-pc*) -2))))
          (emit (a64-add-x-imm 14 10 +mb-accept-buf+))
          (emit (a64-add-x-lsl 14 14 13 2))
          (emit (a64-ldrw 1 14 0))                      ; W1 = srv_hdl
          (emit (a64-add-w-imm 13 13 1))
          (emit (a64-strw 13 10 +mb-accept-tail+))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad1 (a64-b-ne (ash (- *s296-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-cbz-w 12 (ash (- *s296-emit-pc* b-bad2) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x22: SendSyncRequestWithUserBuffer(buf_va=X0, size=W1, cli_hdl=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync-ubuf+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-ubuf-send-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Check 4 KiB alignment: (buf_va & #xFFF) == 0 and size >= #x40
      (emit-imm32 12 #xFFF)
      (emit (a64-and-x 12 0 12))
      (emit (a64-cbnz-w 12 0))
      (let ((b-unalign (- *s296-emit-pc* 4)))
        (emit (a64-cmp-w-imm 1 #x40))
        (let ((b-small *s296-emit-pc*)) (emit 0)
          ;; Validate cli_hdl in (#x00010001..#x00010003) and open == 1
          (emit-imm32 12 (+ +cli-hdl-base+ 1))
          (emit (a64-cmp-w 2 12))
          (let ((b-bad1 *s296-emit-pc*)) (emit 0)
            (emit-imm32 12 (+ +cli-hdl-base+ 3))
            (emit (a64-cmp-w 2 12))
            (let ((b-bad2 *s296-emit-pc*)) (emit 0)
              (emit (a64-and-w-3 13 2))
              (emit-imm32 10 (+ +kdata+ +k-sess-table+))
              (emit (a64-add-x-lsl 10 10 13 5))
              (emit (a64-ldrw 12 10 #x00))              ; sess.cli_hdl
              (emit (a64-cmp-w 12 2))
              (let ((b-bad3 *s296-emit-pc*)) (emit 0)
                (emit (a64-ldrw 12 10 #x0C))            ; sess.open
                (emit (a64-cbz-w 12 0))
                (let ((b-bad4 (- *s296-emit-pc* 4)))
                  (emit (a64-strw 0 10 #x10))           ; sess.buf_va = buf_va
                  (emit (a64-ldrw 12 10 #x14))
                  (emit (a64-add-w-imm 12 12 1))
                  (emit (a64-strw 12 10 #x14))          ; sess.req_cnt++
                  (emit (a64-ldrw 16 10 #x04))          ; W16 = sess.srv_hdl
                  ;; Enqueue (core_id, srv_hdl, buf_va) under lock
                  (emit (a64-mrs 3 0 0 0 5 14))
                  (emit (a64-and-w-3 14 14))            ; W14 = core_id
                  (emit-imm32 11 (+ +shared+ +mb-ring-lock+))
                  (emit-lock-acquire 11 12 13)
                  (emit-imm32 10 +shared+)
                  (emit (a64-ldrw 12 10 +mb-ring-head+))
                  (emit (a64-add-x-imm 13 10 +mb-ring-buf+))
                  (emit (a64-add-x-lsl 13 13 12 2))
                  (emit (a64-strw 14 13 0))             ; ring_buf[head] = core_id
                  (emit (a64-add-x-imm 13 10 +mb-ring-hdl+))
                  (emit (a64-add-x-lsl 13 13 12 2))
                  (emit (a64-strw 16 13 0))             ; ring_hdl[head] = srv_hdl
                  (emit (a64-add-x-imm 13 10 +mb-ring-ubuf+))
                  (emit (a64-add-x-lsl 13 13 12 2))
                  (emit (a64-strw 0 13 0))              ; ring_ubuf[head] = buf_va
                  (emit (a64-add-w-imm 12 12 1))
                  (emit (a64-strw 12 10 +mb-ring-head+))
                  (emit (a64-dsb-ish))
                  (emit (a64-strw 31 11 0))             ; release lock
                  (emit (a64-dsb-ish))
                  ;; Fire GICv2 SGI #3 to Core 0
                  (emit-imm32 11 +gicd+)
                  (emit-imm32 12 +sgir-core0-3+)
                  (emit (a64-strw 12 11 #xF00))
                  (emit (a64-dsb-ish))
                  ;; Wait for reply_ready[core_id] == 1
                  (emit (a64-add-x-lsl 13 10 14 2))
                  (let ((wait-rep *s296-emit-pc*))
                    (emit (a64-ldrw 12 13 +mb-reply-ready+))
                    (emit (a64-cbz-w 12 (ash (- wait-rep *s296-emit-pc*) -2))))
                  (emit (a64-dsb-ish))
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-unalign (a64-cbnz-w 12 (ash (- *s296-emit-pc* b-unalign) -2)))
                  (patch32 b-small (a64-b-lo (ash (- *s296-emit-pc* b-small) -2)))
                  (emit-imm32 0 +res-unaligned+)
                  (emit (a64-eret))
                  (patch32 b-bad1 (a64-b-lo (ash (- *s296-emit-pc* b-bad1) -2)))
                  (patch32 b-bad2 (a64-b-hi (ash (- *s296-emit-pc* b-bad2) -2)))
                  (patch32 b-bad3 (a64-b-ne (ash (- *s296-emit-pc* b-bad3) -2)))
                  (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s296-emit-pc* b-bad4) -2)))
                  (emit-imm32 0 +res-inv-hdl+)
                  (emit (a64-eret))))))))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x44: ReplyAndReceiveWithUserBuffer(srv_buf_va=X0, size=W1, handles=X2, count=W3, reply_target=W4)
    ;; Returns X0=res, X1=srv_hdl (or 0 when count == 0)
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv-ubuf+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-ubuf-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Save srv_buf_va in X16; check 4 KiB alignment
      (emit (a64-add-x-imm 16 0 0))
      (emit-imm32 12 #xFFF)
      (emit (a64-and-x 12 16 12))
      (emit (a64-cbnz-w 12 0))
      (let ((b-unalign (- *s296-emit-pc* 4)))
        ;; 1) Reply stage: if W4 (reply_target) != 0, copy 64 bytes srv_buf -> client buf
        (emit (a64-cbz-w 4 0))
        (let ((b-no-reply (- *s296-emit-pc* 4)))
          (emit-imm32 12 (+ +srv-hdl-base+ 1))
          (emit (a64-cmp-w 4 12))
          (let ((b-bad1 *s296-emit-pc*)) (emit 0)
            (emit-imm32 12 (+ +srv-hdl-base+ 3))
            (emit (a64-cmp-w 4 12))
            (let ((b-bad2 *s296-emit-pc*)) (emit 0)
              (emit (a64-and-w-3 13 4))                 ; slot = srv_hdl & 3
              (emit-imm32 10 (+ +kdata+ +k-sess-table+))
              (emit (a64-add-x-lsl 10 10 13 5))
              (emit (a64-ldrw 12 10 #x04))              ; sess.srv_hdl
              (emit (a64-cmp-w 12 4))
              (let ((b-bad3 *s296-emit-pc*)) (emit 0)
                (emit (a64-ldrw 14 10 #x08))            ; W14 = owner_core
                (emit (a64-ldrw 12 10 #x10))            ; X12 = client buf_va
                (emit (a64-add-x-imm 11 16 0))          ; X11 = srv_buf_va (preserve X16)
                (emit-copy-16words 11 12 13 15)
                (emit-imm32 10 +shared+)
                (emit (a64-add-x-lsl 15 10 14 2))
                (emit (a64-dsb-ish))
                (emit-imm32 13 1)
                (emit (a64-strw 13 15 +mb-reply-ready+))
                (emit (a64-ldrw 13 10 +mb-ipc-processed+))
                (emit (a64-add-w-imm 13 13 1))
                (emit (a64-strw 13 10 +mb-ipc-processed+))
                (emit (a64-dsb-ish))
                (let ((b-after-reply *s296-emit-pc*)) (emit 0)
                  (patch32 b-unalign (a64-cbnz-w 12 (ash (- *s296-emit-pc* b-unalign) -2)))
                  (emit-imm32 0 +res-unaligned+)
                  (emit-imm32 1 0)
                  (emit (a64-eret))
                  (patch32 b-bad1 (a64-b-lo (ash (- *s296-emit-pc* b-bad1) -2)))
                  (patch32 b-bad2 (a64-b-hi (ash (- *s296-emit-pc* b-bad2) -2)))
                  (patch32 b-bad3 (a64-b-ne (ash (- *s296-emit-pc* b-bad3) -2)))
                  (emit-imm32 0 +res-inv-hdl+)
                  (emit-imm32 1 0)
                  (emit (a64-eret))
                  (patch32 b-after-reply (a64-b (ash (- *s296-emit-pc* b-after-reply) -2)))))))
          (patch32 b-no-reply (a64-cbz-w 4 (ash (- *s296-emit-pc* b-no-reply) -2)))))

      ;; 2) If W3 (count) == 0, return X0=0, X1=0 immediately (no_wait reply-only)
      (emit (a64-cbnz-w 3 0))
      (let ((b-do-rcv (- *s296-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbnz-w 3 (ash (- *s296-emit-pc* b-do-rcv) -2))))

      ;; 3) Receive stage: save ELR_EL1/SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))                     ; save ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 18))                     ; save SPSR_EL1
      (emit (a64-daifclr-irq))
      (let ((wait-req *s296-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s296-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s296-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-lo (ash (- *s296-emit-pc* b-have-req) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))                     ; restore ELR_EL1
      (emit (a64-msr 3 0 4 0 0 18))                     ; restore SPSR_EL1

      ;; Pop (req_core, req_srv_hdl, req_buf_va) and copy 64 bytes client buf -> srv_buf
      (emit (a64-ldrw 13 10 +mb-ring-tail+))
      (emit (a64-add-x-imm 14 10 +mb-ring-hdl+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 1 14 0))                          ; W1 = req_srv_hdl
      (emit (a64-add-x-imm 14 10 +mb-ring-ubuf+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 11 14 0))                         ; X11 = client req_buf_va
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 10 +mb-ring-tail+))
      (emit (a64-add-x-imm 12 16 0))                    ; X12 = srv_buf_va
      (emit-copy-16words 11 12 13 15)
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(handle=W0) -> handles both port #x00070001 and client #x00010001..3
    (emit (a64-cmp-w-imm 15 +svc-close-handle+))
    (let ((b-next *s296-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-close-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-hdl+))
      (emit (a64-cmp-w 0 12))
      (let ((b-not-port *s296-emit-pc*)) (emit 0)
        (emit (a64-strw 31 10 +k-port-open+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-port (a64-b-ne (ash (- *s296-emit-pc* b-not-port) -2))))
      (emit-imm32 12 (+ +cli-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s296-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +cli-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s296-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 5))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s296-emit-pc*)) (emit 0)
            (emit (a64-strw 31 10 #x0C))                ; sess.open = 0
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-lo (ash (- *s296-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-hi (ash (- *s296-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s296-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-hdl+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s296-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s296-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s296-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2960000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s296-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 64)   (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 4096) (w32 (+ +ubuf-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +srv-hdls+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 420000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               #x1000 #x2000 #x3000 #x4000
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (let ((ok t)
        (handles nil))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-core-id+)) c)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-cntvct-mono+)) 1)
                  (/= (r32 (+ rb +rec-close-res+)) +res-ok+))
          (setq ok nil))
        (if (zerop c)
            (when (or (/= (r32 (+ rb +rec-manage-res+)) +res-ok+)
                      (/= (r32 (+ rb +rec-port-hdl+)) (+ +port-hdl-base+ 1))
                      (/= (r32 (+ rb +rec-dup-manage-res+)) +res-not-found+)
                      (/= (r32 (+ rb +rec-srv-accepted+)) 3)
                      (/= (r32 (+ rb +rec-srv-served+)) 3)
                      (/= (r32 (+ rb +rec-srv-bad-ubfi+)) 0)
                      (/= (r32 (+ rb +rec-srv-final-res+)) +res-ok+))
              (setq ok nil))
            (let ((h (r32 (+ rb +rec-handle+)))
                  (want-ck (ubuf-checksum c)))
              (when (or (/= (r32 (+ rb +rec-conn-res+)) +res-ok+)
                        (< h (+ +cli-hdl-base+ 1))
                        (> h (+ +cli-hdl-base+ 3))
                        (member h handles)
                        (/= (r32 (+ rb +rec-unalign-res+)) +res-unaligned+)
                        (/= (r32 (+ rb +rec-send-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-ubfo-magic+)) +ubfo-magic+)
                        (/= (r32 (+ rb +rec-ubfo-cksum+)) want-ck)
                        (/= (r32 (+ rb +rec-ubfo-word2+)) 0)
                        (/= (r32 (+ rb +rec-tls-dirty+)) 0))
                (setq ok nil))
              (push h handles)))))
    (check "EL0t ubuf: ManageNamedPort/AcceptSession (#x71/#x1F/#x41) + 64B UserBuffer IPC (#x22/#x44), untouched TLS, SGI #3"
           (list ok
                 (r32 (+ +shared+ +mb-svc-manage-cnt+))
                 (r32 (+ +shared+ +mb-svc-conn-cnt+))
                 (r32 (+ +shared+ +mb-svc-accept-cnt+))
                 (r32 (+ +shared+ +mb-svc-ubuf-send-cnt+))
                 (r32 (+ +shared+ +mb-svc-ubuf-rr-cnt+))
                 (r32 (+ +shared+ +mb-ipc-processed+))
                 (r32 (+ +shared+ +mb-svc-close-cnt+))
                 (r32 (+ +shared+ +mb-ring-head+))
                 (r32 (+ +shared+ +mb-ring-tail+))
                 (r32 (+ +shared+ +mb-ring-lock+))
                 (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                 (logand (r32 (+ +shared+ +mb-sgi3-last-iar+)) #x3FF))
           (list t 2 3 3 6 4 3 4 3 3 0 t +sgi-ipc+)))

  (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
         (list (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 4 1 4 +done-mark+
               0 0 0))

  (when (zerop *s296-fails*)
    (format t "nx_coldboot_smp4_horizon_userbuf_ipc_named_port_slice296: all passed~%")))

(run-test)
