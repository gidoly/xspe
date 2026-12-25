;;;; a32proc.lisp - self-contained synthetic 32-bit (AArch32, NPDM is64 = 0) Horizon process test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies 32-bit address space layout, A32 + Thumb interworking, CP15 TPIDRURO TLS,
;;;; 32-bit Horizon SVC register ABI (including split 64-bit arguments/returns),
;;;; multi-thread CreateThread/StartThread/WaitSynchronization/ExitThread,
;;;; ELF32 MOD0 / R_ARM_RELATIVE / R_ARM_ABS32 relocation, and WaitForAddress's 64-bit value.

(in-package :os.horizon.kernel)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun chk (name got want)
  (declare (type u64 got want))
  (unless (= got want)
    (setq *fail* (+ *fail* 1))
    (host-write-string "FAIL ")
    (host-write-string name)
    (host-write-string ": got ")
    (host-write-hex got 16)
    (host-write-string " want ")
    (host-write-hex want 16)
    (host-newline))
  nil)

;;; ---- tiny declarative A32 / T16 emitters ----------------------------------------------------

(defun a32-movw (rd imm16)
  (declare (type u32 rd imm16))
  (logior #xE3000000 (ash (ldb (byte 4 12) imm16) 16) (ash rd 12) (ldb (byte 12 0) imm16)))

(defun a32-movt (rd imm16)
  (declare (type u32 rd imm16))
  (logior #xE3400000 (ash (ldb (byte 4 12) imm16) 16) (ash rd 12) (ldb (byte 12 0) imm16)))

(defun a32-str (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xE5800000 (ash rn 16) (ash rt 12) (logand off #xFFF)))

(defun a32-ldr (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xE5900000 (ash rn 16) (ash rt 12) (logand off #xFFF)))

(defun a32-svc (imm)
  (declare (type u32 imm))
  (logior #xEF000000 (logand imm #xFFFFFF)))

(defun a32-blx-reg (rm)
  (declare (type u32 rm))
  (logior #xE12FFF30 (logand rm 15)))

(declaim (type u64 *emit-pc*))
(defparameter *emit-pc* 0)

(defun emit32 (w)
  (declare (type u32 w))
  (ww32 *emit-pc* w)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit16 (hw)
  (declare (type u32 hw))
  (ww16 *emit-pc* (logand hw #xFFFF))
  (setq *emit-pc* (+ *emit-pc* 2))
  nil)

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit32 (a32-movw rd (ldb (byte 16 0) val)))
  (when (/= (ldb (byte 16 16) val) 0)
    (emit32 (a32-movt rd (ldb (byte 16 16) val))))
  nil)

;;; ---- Part 1: 32-bit Horizon process execution & SVCs ----------------------------------------

(defun test-a32-process ()
  (host-wmem-reserve +aspace-bits+)
  (module-reset)
  (npdm-default)
  ;; 32-bit AddressSpace32Bit (is64 = 0, aspace = 0)
  (setq *npdm-is64* 0 *npdm-aspace* 0 *npdm-prio* 44 *npdm-core* 0)
  (chk "aspace0-alias-base" (aspace-alias-base) #x40000000)
  (chk "aspace0-alias-size" (aspace-alias-size) #x40000000)
  (chk "aspace0-heap-size" (aspace-heap-size) #x40000000)
  ;; 32-bit AddressSpace32BitNoReserved (is64 = 0, aspace = 2)
  (setq *npdm-is64* 0 *npdm-aspace* 2 *npdm-prio* 44 *npdm-core* 0)
  (chk "aspace-end" (aspace-end) #x100000000)
  (chk "aspace-alias-base" (aspace-alias-base) 0)
  (chk "aspace-alias-size" (aspace-alias-size) 0)
  (chk "aspace-heap-base" (aspace-heap-base) #x80000000)
  (chk "aspace-heap-size" (aspace-heap-size) #x80000000)
  (chk "aspace-stack-size" (aspace-stack-size) 0)
  (chk "aspace2-shm-mid" (if (shm-can-contain #x4DA04000 #x40000) 1 0) 1)

  ;; Synthetic 1-page code + 1-page RW data module at +code-base+
  (let* ((base +code-base+)
         (data (+ base #x1000))
         (thumb-fn (+ base #x400))
         (worker-fn (+ base #x420))
         (worker-stack (+ data #xE00)))
    (declare (type u64 base data thumb-fn worker-fn worker-stack))
    (setf *mod-count* 1
          (aref *mod-base* 0) base
          (aref *mod-size* 0) #x2000
          (aref *mod-kind* 0) +mod-nso+
          (aref *mod-text* 0) 0
          (aref *mod-text-size* 0) #x1000
          (aref *mod-ro* 0) #x1000
          (aref *mod-ro-size* 0) 0
          (aref *mod-data* 0) #x1000
          (aref *mod-data-size* 0) #x1000)
    (host-wmem-zero base #x2000)

    ;; Main entry at base (A32):
    ;; r10 = data page base
    (setq *emit-pc* base)
    (emit-imm32 10 (wrap 32 data))
    ;; Save main thread handle (passed in r1) at [data + 0x00]
    (emit32 (a32-str 1 10 #x00))
    ;; Read TPIDRURO (MRC p15, 0, r4, c13, c0, 3 = #xEE1D4F70) -> [data + 0x04]
    (emit32 #xEE1D4F70)
    (emit32 (a32-str 4 10 #x04))
    ;; svcGetInfo(HeapRegionAddress = 4, handle = 0xFFFF8001, subtype = 0):
    ;;   32-bit ABI: r0=sub_lo(0), r1=info_type(4), r2=handle, r3=sub_hi(0)
    ;;   returns: r0=rc, r1=out_lo, r2=out_hi
    (emit-imm32 0 0)
    (emit-imm32 1 4)
    (emit-imm32 2 #xFFFF8001)
    (emit-imm32 3 0)
    (emit32 (a32-svc #x29))
    (emit32 (a32-str 0 10 #x08))
    (emit32 (a32-str 1 10 #x0C))
    (emit32 (a32-str 2 10 #x10))
    ;; svcGetInfo(HeapRegionSize = 5)
    (emit-imm32 0 0)
    (emit-imm32 1 5)
    (emit-imm32 2 #xFFFF8001)
    (emit-imm32 3 0)
    (emit32 (a32-svc #x29))
    (emit32 (a32-str 0 10 #x14))
    (emit32 (a32-str 1 10 #x18))
    ;; svcSetHeapSize(size = 0x200000): r1=size -> r0=rc, r1=out_addr
    (emit-imm32 1 #x00200000)
    (emit32 (a32-svc #x01))
    (emit32 (a32-str 0 10 #x1C))
    (emit32 (a32-str 1 10 #x20))
    ;; Store #xCAFEBABE into heap[0] and read back into [data + 0x24]
    (emit-imm32 2 #xCAFEBABE)
    (emit32 (a32-str 2 1 0))
    (emit32 (a32-ldr 3 1 0))
    (emit32 (a32-str 3 10 #x24))
    ;; svcMapMemory(dst = 0x10000000 in 32-bit ASLR/code region, src = 0x80000000, size = 0x1000)
    (emit-imm32 0 #x10000000)
    (emit-imm32 1 #x80000000)
    (emit-imm32 2 #x1000)
    (emit32 (a32-svc #x04))
    (emit32 (a32-str 0 10 #x60))
    ;; Read mapped word from 0x10000000 into [data + 0x64], then svcUnmapMemory
    (emit-imm32 0 #x10000000)
    (emit32 (a32-ldr 3 0 0))
    (emit32 (a32-str 3 10 #x64))
    (emit-imm32 1 #x80000000)
    (emit-imm32 2 #x1000)
    (emit32 (a32-svc #x05))
    (emit32 (a32-str 0 10 #x68))
    ;; svcQueryMemory(out = data+0x100, addr = 0x80000000): r0=out, r2=addr -> r0=rc, r1=page_info
    (emit-imm32 0 (wrap 32 (+ data #x100)))
    (emit-imm32 2 #x80000000)
    (emit32 (a32-svc #x06))
    (emit32 (a32-str 0 10 #x28))
    ;; svcGetSystemTick(): returns 64-bit in (r0, r1)
    (emit32 (a32-svc #x1E))
    (emit32 (a32-str 0 10 #x2C))
    (emit32 (a32-str 1 10 #x30))
    ;; svcSleepThread(ns = 2000000 = 2ms): 32-bit ABI r0=lo, r1=hi
    (emit-imm32 0 2000000)
    (emit-imm32 1 0)
    (emit32 (a32-svc #x0B))
    ;; svcGetSystemTick() after sleep -> [data + 0x34, 0x38]
    (emit32 (a32-svc #x1E))
    (emit32 (a32-str 0 10 #x34))
    (emit32 (a32-str 1 10 #x38))
    ;; Call Thumb-16 function (thumb-fn | 1) with r0 = 35 -> returns r0 = 42, stores core id in [data + 0x3C]
    (emit-imm32 0 35)
    (emit-imm32 1 (wrap 32 data))
    (emit-imm32 12 (logior (wrap 32 thumb-fn) 1))
    (emit32 (a32-blx-reg 12))
    (emit32 (a32-str 0 10 #x40))
    ;; svcCreateThread(func = worker-fn|1, arg = data+0x50, stack = worker-stack, prio = 44, core = -2):
    ;;   32-bit ABI: r0=prio(44), r1=func, r2=arg, r3=stack, r4=core(-2)
    ;;   returns: r0=rc, r1=out_handle
    (emit-imm32 0 44)
    (emit-imm32 1 (logior (wrap 32 worker-fn) 1))
    (emit-imm32 2 (wrap 32 (+ data #x50)))
    (emit-imm32 3 (wrap 32 worker-stack))
    (emit-imm32 4 #xFFFFFFFE)
    (emit32 (a32-svc #x08))
    (emit32 (a32-str 0 10 #x44))
    (emit32 (a32-str 1 10 #x48))
    ;; Save worker handle in r6 and [data + 0x4C] for WaitSynchronization
    (emit32 (a32-str 1 10 #x4C))
    ;; svcStartThread(handle = r1 -> r0)
    (emit32 (a32-ldr 0 10 #x48))
    (emit32 (a32-svc #x09))
    (emit32 (a32-str 0 10 #x54))
    ;; svcWaitSynchronization(handles = data+0x4C, num = 1, timeout = -1):
    ;;   32-bit ABI: r0=timeout_lo(-1), r1=handles, r2=num(1), r3=timeout_hi(-1)
    ;;   returns: r0=rc, r1=out_index
    (emit-imm32 0 #xFFFFFFFF)
    (emit-imm32 1 (wrap 32 (+ data #x4C)))
    (emit-imm32 2 1)
    (emit-imm32 3 #xFFFFFFFF)
    (emit32 (a32-svc #x18))
    (emit32 (a32-str 0 10 #x58))
    (emit32 (a32-str 1 10 #x5C))
    ;; svcExitProcess()
    (emit32 (a32-svc #x07))

    ;; Thumb-16 helper at thumb-fn:
    ;; r0 = input (35), r1 = data base
    ;; adds r4, r0, #0 ; adds r4, #7 ; svc #0x10 (GetCurrentProcessorNumber) ; str r0, [r1, #0x3C] ; movs r0, r4 ; bx lr
    (setq *emit-pc* thumb-fn)
    (emit16 #x1C04) ; ADDS r4, r0, #0
    (emit16 #x3407) ; ADDS r4, #7
    (emit16 #xDF10) ; SVC #0x10 (GetCurrentProcessorNumber -> r0)
    (emit16 #x63C8) ; STR r0, [r1, #0x3C] (imm5 = 15 -> 15*4 = 0x3C)
    (emit16 #x1C20) ; ADDS r0, r4, #0
    (emit16 #x4770) ; BX lr

    ;; Thumb-16 worker thread at worker-fn:
    ;; r0 = arg (data + 0x50); writes #x5A into [r0] (as u32) and calls svcExitThread (#x0A)
    (setq *emit-pc* worker-fn)
    (emit16 #x215A) ; MOVS r1, #0x5A
    (emit16 #x6001) ; STR r1, [r0, #0]
    (emit16 #xDF0A) ; SVC #0x0A (ExitThread)

    ;; Boot and run on deterministic scheduler
    (setq *fmt-verbose* 0)
    (horizon-threads 1)
    (kernel-reset)
    (vm-boot +code-base+)
    (chk "kernel-boot" (if (/= (kernel-boot base 0 +code-base+ 44 0) 0) 1 0) 1)
    (kernel-run 1000000)
    (chk "sched-stop-exit" *sched-stop* sched-stop-exit)

    ;; Verify all results written by the 32-bit guest!
    (chk "main-handle-nonzero" (if (/= (wr32 (+ data #x00)) 0) 1 0) 1)
    (chk "tpidruro-tls" (wr32 (+ data #x04)) +tls-base+)
    (chk "getinfo-heap-base-rc" (wr32 (+ data #x08)) rc-ok)
    (chk "getinfo-heap-base-lo" (wr32 (+ data #x0C)) #x80000000)
    (chk "getinfo-heap-base-hi" (wr32 (+ data #x10)) 0)
    (chk "getinfo-heap-size-rc" (wr32 (+ data #x14)) rc-ok)
    (chk "getinfo-heap-size-lo" (wr32 (+ data #x18)) #x80000000)
    (chk "set-heap-size-rc" (wr32 (+ data #x1C)) rc-ok)
    (chk "set-heap-size-addr" (wr32 (+ data #x20)) #x80000000)
    (chk "heap-rw-roundtrip" (wr32 (+ data #x24)) #xCAFEBABE)
    (chk "map-mem-rc" (wr32 (+ data #x60)) rc-ok)
    (chk "map-mem-val" (wr32 (+ data #x64)) #xCAFEBABE)
    (chk "unmap-mem-rc" (wr32 (+ data #x68)) rc-ok)
    (chk "query-mem-rc" (wr32 (+ data #x28)) rc-ok)
    (chk "query-mem-base" (wr64 (+ data #x100)) #x80000000)
    (chk "query-mem-size" (wr64 (+ data #x108)) #x00200000)
    (chk "query-mem-state" (wr32 (+ data #x110)) 5)
    (chk "query-mem-perm" (wr32 (+ data #x118)) perm-rw)
    (let ((t0 (logior (wr32 (+ data #x2C)) (ash (wr32 (+ data #x30)) 32)))
          (t1 (logior (wr32 (+ data #x34)) (ash (wr32 (+ data #x38)) 32))))
      (declare (type u64 t0 t1))
      (chk "tick-advanced-after-sleep" (if (> t1 t0) 1 0) 1))
    (chk "thumb-interwork-ret" (wr32 (+ data #x40)) 42)
    (chk "thumb-svc-core-id" (if (< (wr32 (+ data #x3C)) +cores+) 1 0) 1)
    (chk "create-thread-rc" (wr32 (+ data #x44)) rc-ok)
    (chk "start-thread-rc" (wr32 (+ data #x54)) rc-ok)
    (chk "wait-sync-rc" (wr32 (+ data #x58)) rc-ok)
    (chk "wait-sync-idx" (wr32 (+ data #x5C)) 0)
    (chk "worker-wrote-result" (wr32 (+ data #x50)) #x5A))
  nil)

;;; ---- Part 2: ELF32 MOD0 & R_ARM_RELATIVE / R_ARM_ABS32 relocation ---------------------------

(defun test-elf32-mod0-reloc ()
  (module-reset)
  (npdm-default)
  (setq *npdm-is64* 0 *npdm-aspace* 2)
  (let* ((base +code-base+)
         (mod0 #x40)
         (dyn #x80)
         (symtab #x100)
         (strtab #x140)
         (rel #x180)
         (target-rel #x200)
         (target-abs #x204))
    (declare (type u64 base mod0 dyn symtab strtab rel target-rel target-abs))
    (setf *mod-count* 1
          (aref *mod-base* 0) base
          (aref *mod-size* 0) #x1000
          (aref *mod-kind* 0) +mod-nso+
          (aref *mod-text* 0) 0
          (aref *mod-text-size* 0) #x1000
          (aref *mod-data* 0) 0
          (aref *mod-data-size* 0) #x1000)
    (host-wmem-zero base #x1000)
    ;; MOD0 pointer at +4
    (ww32 (+ base 4) (wrap 32 mod0))
    ;; MOD0 header at +0x40: "MOD0", dyn-mod0, bss_s, bss_e, eh_s, eh_e
    (ww32 (+ base mod0) #x30444F4D)
    (ww32 (+ base mod0 4) (wrap 32 (- dyn mod0)))
    (ww32 (+ base mod0 8) 0)
    (ww32 (+ base mod0 12) 0)
    (ww32 (+ base mod0 16) 0)
    (ww32 (+ base mod0 20) 0)
    ;; Elf32_Dyn (8-byte entries): DT_SYMTAB(6), DT_STRTAB(5), DT_STRSZ(10), DT_REL(17), DT_RELSZ(18), DT_NULL(0)
    (ww32 (+ base dyn #x00) 6)  (ww32 (+ base dyn #x04) (wrap 32 symtab))
    (ww32 (+ base dyn #x08) 5)  (ww32 (+ base dyn #x0C) (wrap 32 strtab))
    (ww32 (+ base dyn #x10) 10) (ww32 (+ base dyn #x14) #x20)
    (ww32 (+ base dyn #x18) 17) (ww32 (+ base dyn #x1C) (wrap 32 rel))
    (ww32 (+ base dyn #x20) 18) (ww32 (+ base dyn #x24) 16) ; 2 Elf32_Rel entries
    (ww32 (+ base dyn #x28) 0)  (ww32 (+ base dyn #x2C) 0)
    ;; String table: "\0foo\0"
    (ww8 (+ base strtab 0) 0)
    (ww8 (+ base strtab 1) 102) ; f
    (ww8 (+ base strtab 2) 111) ; o
    (ww8 (+ base strtab 3) 111) ; o
    (ww8 (+ base strtab 4) 0)
    ;; Elf32_Sym[1] at symtab + 16: name=1 ("foo"), value=0x300, size=4, info=(STB_GLOBAL<<4)|STT_FUNC=0x12, other=0, shndx=1
    (ww32 (+ base symtab 16) 1)
    (ww32 (+ base symtab 20) #x300)
    (ww32 (+ base symtab 24) 4)
    (ww8 (+ base symtab 28) #x12)
    (ww8 (+ base symtab 29) 0)
    (ww16 (+ base symtab 30) 1)
    ;; Initial addends at target slots
    (ww32 (+ base target-rel) #x1234)
    (ww32 (+ base target-abs) #x10)
    ;; Elf32_Rel[0]: R_ARM_RELATIVE (23) at target-rel
    (ww32 (+ base rel 0) (wrap 32 target-rel))
    (ww32 (+ base rel 4) 23)
    ;; Elf32_Rel[1]: R_ARM_ABS32 (2) sym=1 at target-abs
    (ww32 (+ base rel 8) (wrap 32 target-abs))
    (ww32 (+ base rel 12) (logior (ash 1 8) 2))

    (chk "mod0-read-32" (wrap 64 (mod0-read 0)) fmt-ok)
    (chk "mod0-nsyms-32" (aref *mod-nsyms* 0) 4)
    (relocate-all)
    (chk "rel-relative-32" (wr32 (+ base target-rel)) (+ base #x1234))
    (chk "rel-abs32" (wr32 (+ base target-abs)) (+ base #x310))
    (chk "rel-counts-rel" *rel-relative* 1)
    (chk "rel-counts-abs" *rel-abs* 1))
  nil)

;;; ---- Part 3: WaitForAddress's value in R2 and, for type 3, R5 ---------------------------------
;;; [AMS] libmesosphere, kern_svc_address_arbiter_asm.s, CallWaitForAddress64From32: the value's upper half is R5,
;;; the timeout R3 (low) and R4 (high). With a timeout of 0 the answer is TimedOut (EA01) where the thread would
;;; wait, else InvalidState (FA01).

(defun chk-wait-address (name type mem r2 r5 want after)
  "WaitForAddress of TYPE on a doubleword that holds MEM: its answer against WANT, the doubleword against AFTER"
  (declare (type u64 mem want after) (type u32 type r2 r5))
  (let ((at #x10000010) (r (isa.a32::arm-r (aref *k-arm* 0))))
    (declare (type u64 at))
    (ww64 at mem)
    (setf (aref r 0) (wrap 32 at) (aref r 1) type (aref r 2) r2 (aref r 3) 0 (aref r 4) 0 (aref r 5) r5)
    (svc-wait-for-address (aref *k-cpu* 0))
    (chk name (wrap 64 (aref r 0)) want)
    (chk name (wr64 at) after))
  nil)

(defun test-a32-wait-for-address ()
  (npdm-default)
  (kernel-reset)
  (setq *npdm-is64* 0 *thr-current* 0)
  (vm-reset)
  (vm-change #x10000000 #x1000 7 ms-normal perm-rw ma-all 0)
  (chk-wait-address "wait-less, R5 not read" 0 4 5 1 #xEA01 4)
  (chk-wait-address "wait-less, 0 < -1" 0 0 #xFFFFFFFF 0 #xFA01 0)
  (chk-wait-address "wait-decrement, R5 not read" 1 4 5 1 #xEA01 3)
  (chk-wait-address "wait-equal, -1" 2 #xFFFFFFFF #xFFFFFFFF 0 #xEA01 #xFFFFFFFF)
  (chk-wait-address "wait-equal-64" 3 #x100000005 5 1 #xEA01 #x100000005)
  (chk-wait-address "wait-equal-64, R5 alone differs" 3 #x100000005 5 2 #xFA01 #x100000005)
  (chk-wait-address "wait-equal-64, -1" 3 #xFFFFFFFFFFFFFFFF #xFFFFFFFF #xFFFFFFFF #xEA01 #xFFFFFFFFFFFFFFFF)
  nil)

;;; ---- Part 4: what an SVC leaves of the registers ----------------------------------------------
;;; [AMS] kern_svc_handlers_asm.s, SvcHandler32: r8 to r14 come back; d0 to d7 and d16 to d31 are 0 when the thread was
;;; switched during the call. Its SVCs' wrapper keeps those of r4 to r7 that the SVC does not take, as these two do.

(defun chk-a32-registers (name n switched want-zero-mask want-kept-r4)
  "SVC N with 5A in each register: WANT-ZERO-MASK of r0..r7 are 0, WANT-KEPT-R4 of r4..r12 stay 5A, d0..d7 & d16..d31 zero iff SWITCHED"
  (declare (type u32 n switched want-zero-mask want-kept-r4))
  (let* ((arm (aref *k-arm* 0)) (r (isa.a32::arm-r arm)) (d (isa.a32::arm-d arm)) (left 0) (gone 0) (zmask 0))
    (declare (type u64 left gone zmask))
    (dotimes (i 15) (setf (aref r i) #x5A))
    (dotimes (i 32) (setf (aref d i) #x5A))
    (setf (aref r 0) 0 (aref r 1) 0 (isa.a32::arm-pc arm) #x10000000 (isa.a32::arm-cpsr arm) #x10
          (aref *thr-state* 0) thread-ready *sched-switch* 0)
    (when (= n #x34) (setf (aref r 0) #x10000010 (aref r 1) 2 (aref r 3) 0 (aref r 4) 0))
    (ww32 #x10000000 (a32-svc n))
    (os-call 0)
    (dotimes (i 8) (when (= (aref r i) 0) (setq zmask (logior zmask (ash 1 i)))))
    (loop for i from 4 below 13 do (when (= (aref r i) #x5A) (setq left (+ left 1))))
    (dotimes (i 32) (when (= (aref d i) 0) (setq gone (logior gone (ash 1 i)))))
    (chk name (logand zmask want-zero-mask) want-zero-mask)
    (chk name left want-kept-r4)
    (chk name gone (if (= switched 1) #xFFFF00FF 0)))
  nil)

(defun test-a32-registers ()
  ;; GetSystemTick (#x1E): returns r0..r1 -> r2..r3 cleared (#x0C), r4..r12 kept (9)
  (chk-a32-registers "registers after GetSystemTick" #x1E 0 #x0C 9)
  ;; SleepThread (#x0B): void -> r0..r3 cleared (#x0F), r4..r12 kept (9), vectors cleared
  (chk-a32-registers "registers after a yield" #x0B 1 #x0F 9)
  ;; WaitForAddress (#x34, timeout 0): takes r0..r4, returns r0 -> r1..r4 cleared (#x1E), r5..r12 kept (8), no switch
  (chk-a32-registers "registers after WaitForAddress" #x34 0 #x1E 8)
  ;; Refused SendSyncRequest (#x21, handle 0): returns r0 -> r1..r3 cleared (#x0E), r4..r12 kept (9), no switch
  (chk-a32-registers "registers after refused SendSyncRequest" #x21 0 #x0E 9)
  nil)

(test-a32-process)
(test-elf32-mod0-reloc)
(test-a32-wait-for-address)
(test-a32-registers)
(if (= *fail* 0)
    (say 0 "PASS nx_a32proc")
    (say 0 "FAIL nx_a32proc (" (udec *fail*) " failures)"))
