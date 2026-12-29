;;;; dev.lisp - unit tests for Wii U Espresso cores, memory map, Latte/Hollywood MMIO and Cafe OS HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (wiiu-reset)
  ;; 1. Tri-core Espresso PIR/UPIR and default Core 1 selection
  (chk "core1-id" *core-id* 1)
  (chk "core0-pir" (aref (ppu-spr *core0*) +spr-pir+) 0)
  (chk "core1-pir" (aref (ppu-spr *core1*) +spr-pir+) 1)
  (chk "core2-pir" (aref (ppu-spr *core2*) +spr-pir+) 2)
  (chk "core2-upir" (aref (ppu-spr *core2*) +spr-upir+) 2)
  (chk "core1-hid2" (ppu-hid2 *core1*) #xE0000000)

  ;; 2. MEM1 virtual (F4000000h) and physical mirror (00000000h)
  (wiiu-write32 #xF4001000 #xDEADBEEF)
  (chk "mem1-phys-mirror" (wiiu-read32 #x00001000) #xDEADBEEF)
  (wiiu-write16 #x00001002 #xCAFE)
  (chk "mem1-virt-half" (wiiu-read32 #xF4001000) #xDEADCAFE)

  ;; 3. MEM0 mirror (08000000h <-> F8000000h) and Locked Cache (E0000000h <-> FFC00000h)
  (wiiu-write32 #x08000100 #x11223344)
  (chk "mem0-mirror" (wiiu-read32 #xF8000100) #x11223344)
  (wiiu-write32 #xE0000020 #x55667788)
  (chk "lc-mirror" (wiiu-read32 #xFFC00020) #x55667788)

  ;; 4. Hollywood / Latte MMIO: chip rev, version and IPC mailbox ping/reply
  (chk "hw-version" (wiiu-read32 #x0D800214) #x00000021)
  (chk "lt-chiprev" (wiiu-read32 #x0D8005A0) #xCAFE0021)
  (wiiu-write32 #x0D800410 #x00001234)  ; LT_IPC_PPCMSG1
  (wiiu-write32 #x0D800414 #x00000001)  ; LT_IPC_PPCCTRL1 X1 send
  (chk "ipc-reply-msg" (wiiu-read32 #x0D800418) #xCAFE1234)
  (chk "ipc-reply-ctrl" (logand (wiiu-read32 #x0D800414) #x06) #x06)
  (chk "ipc-intsr" (logand (wiiu-read32 #x0D800038) #x40000000) #x40000000)

  ;; 5. Latte display controller + TV pixel scan-out (RGBA8888 and RGB565)
  (wiiu-write32 #x0C206110 #xF4100000)  ; D1GRPH_PRIMARY_SURFACE_ADDRESS
  (wiiu-write32 #x0C206134 16)          ; D1GRPH_X_END
  (wiiu-write32 #x0C206138 8)           ; D1GRPH_Y_END
  (wiiu-write32 #x0C206120 16)          ; D1GRPH_PITCH
  (wiiu-write32 #x0C206104 +tv-fmt-rgba8888+)
  (wiiu-write32 #x0C206100 1)           ; D1GRPH_ENABLE
  (wiiu-write32 #xF4100000 #x123456FF)
  (chk "tv-rgba-px" (tv-pixel 0 0) #x123456)
  (wiiu-write32 #x0C206104 +tv-fmt-rgb565+)
  (wiiu-write16 #xF4100000 #xF800)      ; pure red
  (chk "tv-rgb565-px" (tv-pixel 0 0) #xFF0000)

  ;; 6. Cafe OS symbol lookup, HLE thunk installation & .dimport_* data import slots
  (let ((saddr stage-base))
    (let ((bytes '(79 83 71 101 116 67 111 114 101 73 100 0))) ; "OSGetCoreId\0"
      (let ((i 0))
        (dolist (b bytes)
          (mem-write 8 (+ saddr i) b)
          (setq i (+ i 1)))))
    (chk "lookup-coreid" (cafe-lookup-import saddr) +cafe-os-get-core-id+)
    (chk "thunk-base" +hle-thunk-base+ #x0F000000)
    (chk "thunk-sc" (wiiu-read32 (cafe-thunk-addr +cafe-os-get-core-id+)) #x44000002)
    (chk "thunk-blr" (wiiu-read32 (+ (cafe-thunk-addr +cafe-os-get-core-id+) 4)) #x4E800020)
    ;; Data import for known function-pointer export MEMAllocFromDefaultHeap
    (let ((dbytes '(77 69 77 65 108 108 111 99 70 114 111 109 68 101 102 97 117 108 116 72 101 97 112 0)))
      (let ((i 0))
        (dolist (b dbytes)
          (mem-write 8 (+ saddr 64 i) b)
          (setq i (+ i 1)))))
    (let* ((d1 (cafe-register-data-import (+ saddr 64)))
           (d2 (cafe-register-data-import (+ saddr 64))))
      (chk "dimport-dedup" d1 d2)
      (chk "dimport-fnptr" (wiiu-read32 d1) (cafe-thunk-addr +cafe-mem-alloc-default+)))
    ;; Data import for unknown data symbol resolves to zeroed RAM slot
    (let ((ubytes '(95 95 117 110 107 95 100 97 116 97 0))) ; "__unk_data\0"
      (let ((i 0))
        (dolist (b ubytes)
          (mem-write 8 (+ saddr 128 i) b)
          (setq i (+ i 1)))))
    (let ((du (cafe-register-data-import (+ saddr 128))))
      (chk "dimport-unk-zero" (wiiu-read32 du) 0))
    ;; Per-symbol unknown function import deduplication & thunk installation
    (let* ((u1 (cafe-register-import (+ saddr 128)))
           (u2 (cafe-register-import (+ saddr 128))))
      (chk "fimport-unk-dedup" u1 u2)
      (chk "fimport-unk-sc" (wiiu-read32 u1) #x44000002)))

  ;; 7. Cafe OS allocator, coreinit structs (OSSystemInfo, OSThread, ExpHeap, Allocator, MsgQ) & VPAD
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x1000
        (aref (ppu-gpr (cur-cpu)) 4) #x100)
  (cafe-dispatch (cur-cpu) +cafe-os-alloc+)
  (chk "cafe-alloc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x12000000)
  ;; OSGetSystemInfo -> busClockSpeed 248625000, coreClockSpeed 1243125000
  (cafe-dispatch (cur-cpu) +cafe-os-get-system-info+)
  (let ((si (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "sysinfo-bus" (wiiu-read32 si) 248625000)
    (chk "sysinfo-core" (wiiu-read32 (+ si 4)) 1243125000))
  ;; OSGetMemBound(OS_MEM1=1) -> F4000000h, 02000000h
  (setf (aref (ppu-gpr (cur-cpu)) 3) 1
        (aref (ppu-gpr (cur-cpu)) 4) #x10300100
        (aref (ppu-gpr (cur-cpu)) 5) #x10300104)
  (cafe-dispatch (cur-cpu) +cafe-os-get-mem-bound+)
  (chk "membound-rc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (chk "membound-m1-addr" (wiiu-read32 #x10300100) #xF4000000)
  (chk "membound-m1-size" (wiiu-read32 #x10300104) #x02000000)
  ;; OSGetCurrentThread + OSSetThreadSpecific / OSGetThreadSpecific
  (cafe-dispatch (cur-cpu) +cafe-os-get-current-thread+)
  (let ((th (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "thread-tag" (wiiu-read32 (+ th #x320)) #x74487244))
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3 (aref (ppu-gpr (cur-cpu)) 4) #xCAFEBABE)
  (cafe-dispatch (cur-cpu) +cafe-os-set-thread-spec+)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3)
  (cafe-dispatch (cur-cpu) +cafe-os-get-thread-spec+)
  (chk "thread-spec" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xCAFEBABE)
  ;; MEMCreateExpHeapEx + positive/negative align + MEMInitAllocatorForExpHeap + MEMAllocFromAllocator
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10400000
        (aref (ppu-gpr (cur-cpu)) 4) #x00010000
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-mem-create-exp-heap+)
  (let ((eh (wrap 32 (aref (ppu-gpr (cur-cpu)) 3))))
    (chk "exp-handle" eh #x10400000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300200
          (aref (ppu-gpr (cur-cpu)) 4) eh
          (aref (ppu-gpr (cur-cpu)) 5) 64)
    (cafe-dispatch (cur-cpu) +cafe-mem-init-alloc-exp+)
    (let ((fns (wiiu-read32 #x10300200)))
      (chk "alloc-vtable" (wiiu-read32 fns) (cafe-thunk-addr +cafe-mem-alloc-from-allocator+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300200
          (aref (ppu-gpr (cur-cpu)) 4) #x200)
    (cafe-dispatch (cur-cpu) +cafe-mem-alloc-from-allocator+)
    (chk "alloc-exp-head" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x10400040)
    ;; Negative alignment allocates from tail downward
    (setf (aref (ppu-gpr (cur-cpu)) 3) eh
          (aref (ppu-gpr (cur-cpu)) 4) #x100
          (aref (ppu-gpr (cur-cpu)) 5) #xFFFFFFC0) ; -64
    (cafe-dispatch (cur-cpu) +cafe-mem-alloc-exp-heap+)
    (chk "alloc-exp-tail" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x1040FF00))
  ;; OSBlockSet + OSBlockMove + OSInitMessageQueue / OSSendMessage / OSReceiveMessage
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300300
        (aref (ppu-gpr (cur-cpu)) 4) #x5A
        (aref (ppu-gpr (cur-cpu)) 5) 16)
  (cafe-dispatch (cur-cpu) +cafe-os-block-set+)
  (chk "block-set" (wiiu-read32 #x10300300) #x5A5A5A5A)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300500
        (aref (ppu-gpr (cur-cpu)) 5) 4)
  (cafe-dispatch (cur-cpu) +cafe-os-init-msgq+)
  (wiiu-write32 #x10300340 #x12345678)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300340
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-os-send-msg+)
  (chk "msgq-send" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300400
        (aref (ppu-gpr (cur-cpu)) 4) #x10300380
        (aref (ppu-gpr (cur-cpu)) 5) 0)
  (cafe-dispatch (cur-cpu) +cafe-os-recv-msg+)
  (chk "msgq-recv" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "msgq-val" (wiiu-read32 #x10300380) #x12345678)
  ;; Overlay arena, GX2CalcTVSize/DRCSize, GX2SetEventCallback & FS/SAVE lifecycle
  (cafe-dispatch (cur-cpu) +cafe-os-overlay-enabled-p+)
  (chk "ovl-off" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0
        (aref (ppu-gpr (cur-cpu)) 4) #x10300600
        (aref (ppu-gpr (cur-cpu)) 5) #x10300604)
  (cafe-dispatch (cur-cpu) +cafe-os-enable-overlay+)
  (cafe-dispatch (cur-cpu) +cafe-os-overlay-enabled-p+)
  (chk "ovl-on" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "ovl-base" (wiiu-read32 #x10300600) +overlay-base+)
  (chk "ovl-size" (wiiu-read32 #x10300604) +overlay-size+)
  (wiiu-write32 +overlay-base+ #xCAFEBABE)
  (chk "ovl-rw" (wiiu-read32 +overlay-base+) #xCAFEBABE)
  (setf (aref (ppu-gpr (cur-cpu)) 3) +overlay-base+)
  (cafe-dispatch (cur-cpu) +cafe-os-is-addr-valid+)
  (chk "ovl-valid" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 9
        (aref (ppu-gpr (cur-cpu)) 4) #x10300600
        (aref (ppu-gpr (cur-cpu)) 5) #x10300604)
  (cafe-dispatch (cur-cpu) +cafe-os-get-mem-bound+)
  (chk "mem-bound-reject-ovl" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFF)
  ;; GX2CalcTVSize(720p=3, RGBA8=0x1A, DOUBLE=2) = 1280*720*4*2 = 7372800 (0x00708000)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 3
        (aref (ppu-gpr (cur-cpu)) 4) #x1A
        (aref (ppu-gpr (cur-cpu)) 5) 2
        (aref (ppu-gpr (cur-cpu)) 6) #x10300608
        (aref (ppu-gpr (cur-cpu)) 7) #x1030060C)
  (cafe-dispatch (cur-cpu) +cafe-gx2-calc-tv-size+)
  (chk "gx2-tv-sz" (wiiu-read32 #x10300608) #x00708000)
  ;; GX2SetEventCallback / GX2GetEventCallback round-trip
  (setf (aref (ppu-gpr (cur-cpu)) 3) 2
        (aref (ppu-gpr (cur-cpu)) 4) #x02001234
        (aref (ppu-gpr (cur-cpu)) 5) #x10555555)
  (cafe-dispatch (cur-cpu) +cafe-gx2-set-event-cb+)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 2
        (aref (ppu-gpr (cur-cpu)) 4) #x10300610
        (aref (ppu-gpr (cur-cpu)) 5) #x10300614)
  (cafe-dispatch (cur-cpu) +cafe-gx2-get-event-cb+)
  (chk "gx2-ev-cb" (wiiu-read32 #x10300610) #x02001234)
  (chk "gx2-ev-ud" (wiiu-read32 #x10300614) #x10555555)
  ;; FSGetVolumeState -> FS_VOLUME_STATE_READY (1) & SAVEInit -> 0
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10300700)
  (cafe-dispatch (cur-cpu) +cafe-fs-get-vol-state+)
  (chk "fs-vol-ready" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (cafe-dispatch (cur-cpu) +cafe-save-init+)
  (chk "save-init" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  ;; OSCreateThread / OSResumeThread / OSJoinThread worker round-trip on src/core/sched
  ;; Worker code at 02001000h: stw r3, 0(r4); addi r3, r3, 1; blr (returns to OSExitThread thunk!)
  (wiiu-write32 #x02001000 #x90640000) ; stw r3, 0(r4)
  (wiiu-write32 #x02001004 #x38630001) ; addi r3, r3, 1
  (wiiu-write32 #x02001008 #x4E800020) ; blr
  (wiiu-write32 #x10300720 0)
  (wiiu-write32 #x10300724 0)
  ;; OSCreateThread(thread=10420000h, entry=02001000h, argc=41, argv=10300720h, stack=10430000h, sz=0x4000, prio=10, attr=2)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000
        (aref (ppu-gpr (cur-cpu)) 4) #x02001000
        (aref (ppu-gpr (cur-cpu)) 5) 41
        (aref (ppu-gpr (cur-cpu)) 6) #x10300720
        (aref (ppu-gpr (cur-cpu)) 7) #x10430000
        (aref (ppu-gpr (cur-cpu)) 8) #x4000
        (aref (ppu-gpr (cur-cpu)) 9) 10
        (aref (ppu-gpr (cur-cpu)) 10) 2)
  (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
  (chk "thr-create" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000)
  (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
  (chk "thr-resume" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  ;; Switch to higher-priority worker, run its 4 instructions (stw, addi, blr, sc->OSExitThread), switch back
  (chk "thr-switch-in" (cafe-sched-switch (cur-cpu)) 1)
  (dotimes (i 4)
    (wiiu-step-one (cur-cpu) 1))
  (chk "thr-worker-wrote" (wiiu-read32 #x10300720) 41)
  (setf (aref (ppu-gpr (cur-cpu)) 3) #x10420000
        (aref (ppu-gpr (cur-cpu)) 4) #x10300724)
  (cafe-dispatch (cur-cpu) +cafe-os-join-thread+)
  (chk "thr-join" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "thr-exit-val" (wiiu-read32 #x10300724) 42)
  ;; VPAD
  ;; Recursive OSMutex contention + blocking across threads on src/core/sched [WUT]
  ;; Worker at 02003200h: r3 = mtx. First OSTryLockMutex (must fail=0 while main holds it),
  ;; then OSLockMutex (blocks until main unlocks), increments *10300400h, OSUnlockMutex, returns 1.
  (let ((mtx #x10300380)
        (flag #x10300400)
        (wthr #x10300500)
        (wstk #x10302000)
        (wres #x10300404)
        (trylk (cafe-thunk-addr +cafe-os-trylock-mutex+))
        (lockf (cafe-thunk-addr +cafe-os-lock-mutex+))
        (unlkf (cafe-thunk-addr +cafe-os-unlock-mutex+))
        (joinf (cafe-thunk-addr +cafe-os-join-thread+)))
    (wiiu-write32 flag 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-init-mutex+)
    (chk "mtx-tag" (wiiu-read32 mtx) #x6D557458)
    ;; Main locks mutex twice (recursive count = 2)
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-lock-mutex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-trylock-mutex+)
    (chk "mtx-rec-try" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (chk "mtx-rec-cnt" (wiiu-read32 (+ mtx #x20)) 2)
    ;; Worker program at 02003200h: r3=mtx, saves mtx in r31, lr in r30
    (wiiu-write32 #x02003200 #x7C0802A6) ; mflr r0
    (wiiu-write32 #x02003204 #x7C1E0378) ; mr r30, r0
    (wiiu-write32 #x02003208 #x7C7F1B78) ; mr r31, r3
    ;; Call OSTryLockMutex(r31) -> save result in r29
    (wiiu-write32 #x0200320C (logior #x3D800000 (ldb (byte 16 16) trylk)))
    (wiiu-write32 #x02003210 (logior #x618C0000 (ldb (byte 16 0) trylk)))
    (wiiu-write32 #x02003214 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02003218 #x4E800421) ; bctrl
    (wiiu-write32 #x0200321C #x7C7D1B78) ; mr r29, r3 (expect 0)
    ;; Call OSLockMutex(r31) (blocks until main unlocks twice)
    (wiiu-write32 #x02003220 #x7FE3FB78) ; mr r3, r31
    (wiiu-write32 #x02003224 (logior #x3D800000 (ldb (byte 16 16) lockf)))
    (wiiu-write32 #x02003228 (logior #x618C0000 (ldb (byte 16 0) lockf)))
    (wiiu-write32 #x0200322C #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02003230 #x4E800421) ; bctrl
    ;; Store (r29 + 7) into flag to prove try failed (0) and lock succeeded
    (wiiu-write32 #x02003234 #x38A00007) ; li r5, 7
    (wiiu-write32 #x02003238 #x7CA5EA14) ; add r5, r5, r29
    (wiiu-write32 #x0200323C #x3CC01030) ; lis r6, 0x1030
    (wiiu-write32 #x02003240 #x90A60400) ; stw r5, 0x0400(r6)
    ;; Call OSUnlockMutex(r31)
    (wiiu-write32 #x02003244 #x7FE3FB78) ; mr r3, r31
    (wiiu-write32 #x02003248 (logior #x3D800000 (ldb (byte 16 16) unlkf)))
    (wiiu-write32 #x0200324C (logior #x618C0000 (ldb (byte 16 0) unlkf)))
    (wiiu-write32 #x02003250 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02003254 #x4E800421) ; bctrl
    (wiiu-write32 #x02003258 #x38600001) ; li r3, 1
    (wiiu-write32 #x0200325C #x7FC803A6) ; mtlr r30
    (wiiu-write32 #x02003260 #x4E800020) ; blr
    ;; Main at 02003300h: OSUnlockMutex x2, OSJoinThread(wthr, wres), OSExitThread(0)
    (wiiu-write32 #x02003300 #x3C601030) ; lis r3, 0x1030
    (wiiu-write32 #x02003304 #x60630380) ; ori r3, r3, 0x0380
    (wiiu-write32 #x02003308 (logior #x3D800000 (ldb (byte 16 16) unlkf)))
    (wiiu-write32 #x0200330C (logior #x618C0000 (ldb (byte 16 0) unlkf)))
    (wiiu-write32 #x02003310 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02003314 #x4E800421) ; bctrl (unlock #1: count 2->1)
    (wiiu-write32 #x02003318 #x3C601030)
    (wiiu-write32 #x0200331C #x60630380)
    (wiiu-write32 #x02003320 #x4E800421) ; bctrl (unlock #2: count 1->0, wakes worker)
    (wiiu-write32 #x02003324 #x3C601030)
    (wiiu-write32 #x02003328 #x60630500) ; r3 = wthr
    (wiiu-write32 #x0200332C #x3C801030)
    (wiiu-write32 #x02003330 #x60840404) ; r4 = wres
    (wiiu-write32 #x02003334 (logior #x3D800000 (ldb (byte 16 16) joinf)))
    (wiiu-write32 #x02003338 (logior #x618C0000 (ldb (byte 16 0) joinf)))
    (wiiu-write32 #x0200333C #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02003340 #x4E800421) ; bctrl
    (wiiu-write32 #x02003344 #x38600000) ; li r3, 0
    (wiiu-write32 #x02003348 (logior #x3D800000 (ldb (byte 16 16) (cafe-thunk-addr +cafe-os-exit-thread+))))
    (wiiu-write32 #x0200334C (logior #x618C0000 (ldb (byte 16 0) (cafe-thunk-addr +cafe-os-exit-thread+))))
    (wiiu-write32 #x02003350 #x7D8903A6)
    (wiiu-write32 #x02003354 #x4E800420) ; bctr
    ;; Create higher-priority worker (prio 10 < main 16) so it runs first and contends on mtx!
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02003200
          (aref (ppu-gpr (cur-cpu)) 5) mtx
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 10
          (aref (ppu-gpr (cur-cpu)) 10) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02003300 (ppu-npc (cur-cpu)) #x02003300)
    (setq *wiiu-stop* 0 *insn-limit* 2000 *frame-limit* 0)
    (wiiu-run)
    (chk "mtx-contend-flag" (wiiu-read32 flag) 7)
    (chk "mtx-contend-exit" (wiiu-read32 wres) 1)
    (chk "mtx-owner-clear" (wiiu-read32 (+ mtx #x1C)) 0)
    (chk "mtx-cnt-clear" (wiiu-read32 (+ mtx #x20)) 0))

  ;; Tri-core Espresso scheduling + OSCondition round-trip [WUT]
  ;; Worker on Core 0 (attr=1, lower prio 20 > main 16) runs concurrently with main on Core 1,
  ;; records OSGetCoreId() (expect 0), signals OSCondition while holding mtx, and exits 9.
  (let ((mtx #x10300420)
        (cnd #x10300460)
        (core-out #x103004A0)
        (wthr #x10300C00)
        (wstk #x10303000)
        (wres #x103004A4)
        (getcore (cafe-thunk-addr +cafe-os-get-core-id+))
        (lockf (cafe-thunk-addr +cafe-os-lock-mutex+))
        (unlkf (cafe-thunk-addr +cafe-os-unlock-mutex+))
        (waitcf (cafe-thunk-addr +cafe-os-wait-cond+))
        (sigcf (cafe-thunk-addr +cafe-os-signal-cond+))
        (joinf (cafe-thunk-addr +cafe-os-join-thread+)))
    (wiiu-write32 core-out #xFF)
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-init-mutex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) cnd)
    (cafe-dispatch (cur-cpu) +cafe-os-init-cond+)
    (chk "cond-tag" (wiiu-read32 cnd) #x634E6456)
    ;; Worker at 02003400h: r3=mtx, r4=cnd; save lr->r30, mtx->r31, cnd->r29
    (wiiu-write32 #x02003400 #x7C0802A6) ; mflr r0
    (wiiu-write32 #x02003404 #x7C1E0378) ; mr r30, r0
    (wiiu-write32 #x02003408 #x7C7F1B78) ; mr r31, r3
    (wiiu-write32 #x0200340C #x7C9D2378) ; mr r29, r4
    ;; Call OSGetCoreId() -> store to core-out (expect 0 on Core 0)
    (wiiu-write32 #x02003410 (logior #x3D800000 (ldb (byte 16 16) getcore)))
    (wiiu-write32 #x02003414 (logior #x618C0000 (ldb (byte 16 0) getcore)))
    (wiiu-write32 #x02003418 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x0200341C #x4E800421) ; bctrl
    (wiiu-write32 #x02003420 #x3CC01030) ; lis r6, 0x1030
    (wiiu-write32 #x02003424 #x906604A0) ; stw r3, 0x04A0(r6)
    ;; OSLockMutex(mtx); OSSignalCond(cnd); OSUnlockMutex(mtx); return 9
    (wiiu-write32 #x02003428 #x7FE3FB78) ; mr r3, r31
    (wiiu-write32 #x0200342C (logior #x3D800000 (ldb (byte 16 16) lockf)))
    (wiiu-write32 #x02003430 (logior #x618C0000 (ldb (byte 16 0) lockf)))
    (wiiu-write32 #x02003434 #x7D8903A6)
    (wiiu-write32 #x02003438 #x4E800421)
    (wiiu-write32 #x0200343C #x7FA3EB78) ; mr r3, r29
    (wiiu-write32 #x02003440 (logior #x3D800000 (ldb (byte 16 16) sigcf)))
    (wiiu-write32 #x02003444 (logior #x618C0000 (ldb (byte 16 0) sigcf)))
    (wiiu-write32 #x02003448 #x7D8903A6)
    (wiiu-write32 #x0200344C #x4E800421)
    (wiiu-write32 #x02003450 #x7FE3FB78) ; mr r3, r31
    (wiiu-write32 #x02003454 (logior #x3D800000 (ldb (byte 16 16) unlkf)))
    (wiiu-write32 #x02003458 (logior #x618C0000 (ldb (byte 16 0) unlkf)))
    (wiiu-write32 #x0200345C #x7D8903A6)
    (wiiu-write32 #x02003460 #x4E800421)
    (wiiu-write32 #x02003464 #x38600009) ; li r3, 9
    (wiiu-write32 #x02003468 #x7FC803A6) ; mtlr r30
    (wiiu-write32 #x0200346C #x4E800020) ; blr
    ;; Main at 02003500h: OSLockMutex(mtx), OSWaitCond(cnd, mtx), OSUnlockMutex(mtx), OSJoinThread, OSExitThread(0)
    (wiiu-write32 #x02003500 #x3C601030)
    (wiiu-write32 #x02003504 #x60630420)
    (wiiu-write32 #x02003508 (logior #x3D800000 (ldb (byte 16 16) lockf)))
    (wiiu-write32 #x0200350C (logior #x618C0000 (ldb (byte 16 0) lockf)))
    (wiiu-write32 #x02003510 #x7D8903A6)
    (wiiu-write32 #x02003514 #x4E800421)
    (wiiu-write32 #x02003518 #x3C601030)
    (wiiu-write32 #x0200351C #x60630460) ; r3 = cnd
    (wiiu-write32 #x02003520 #x3C801030)
    (wiiu-write32 #x02003524 #x60840420) ; r4 = mtx
    (wiiu-write32 #x02003528 (logior #x3D800000 (ldb (byte 16 16) waitcf)))
    (wiiu-write32 #x0200352C (logior #x618C0000 (ldb (byte 16 0) waitcf)))
    (wiiu-write32 #x02003530 #x7D8903A6)
    (wiiu-write32 #x02003534 #x4E800421)
    (wiiu-write32 #x02003538 #x3C601030)
    (wiiu-write32 #x0200353C #x60630420)
    (wiiu-write32 #x02003540 (logior #x3D800000 (ldb (byte 16 16) unlkf)))
    (wiiu-write32 #x02003544 (logior #x618C0000 (ldb (byte 16 0) unlkf)))
    (wiiu-write32 #x02003548 #x7D8903A6)
    (wiiu-write32 #x0200354C #x4E800421)
    (wiiu-write32 #x02003550 #x3C601030)
    (wiiu-write32 #x02003554 #x60630C00) ; r3 = wthr
    (wiiu-write32 #x02003558 #x3C801030)
    (wiiu-write32 #x0200355C #x608404A4) ; r4 = wres
    (wiiu-write32 #x02003560 (logior #x3D800000 (ldb (byte 16 16) joinf)))
    (wiiu-write32 #x02003564 (logior #x618C0000 (ldb (byte 16 0) joinf)))
    (wiiu-write32 #x02003568 #x7D8903A6)
    (wiiu-write32 #x0200356C #x4E800421)
    (wiiu-write32 #x02003570 #x38600000)
    (wiiu-write32 #x02003574 (logior #x3D800000 (ldb (byte 16 16) (cafe-thunk-addr +cafe-os-exit-thread+))))
    (wiiu-write32 #x02003578 (logior #x618C0000 (ldb (byte 16 0) (cafe-thunk-addr +cafe-os-exit-thread+))))
    (wiiu-write32 #x0200357C #x7D8903A6)
    (wiiu-write32 #x02003580 #x4E800420)
    ;; Create worker on Core 0 (attr = 1) with lower prio 20 (> main 16)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02003400
          (aref (ppu-gpr (cur-cpu)) 5) mtx
          (aref (ppu-gpr (cur-cpu)) 6) cnd
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 20
          (aref (ppu-gpr (cur-cpu)) 10) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02003500 (ppu-npc (cur-cpu)) #x02003500)
    (setq *wiiu-stop* 0 *insn-limit* 2000 *frame-limit* 0)
    (wiiu-run)
    (chk "tricore-worker-core" (wiiu-read32 core-out) 0)
    (chk "cond-worker-exit" (wiiu-read32 wres) 9)
    (chk "cond-mtx-clear" (wiiu-read32 (+ mtx #x1C)) 0))

  ;; Dual-screen (TV 0,0,1280,720 + GamePad DRC 213,720,854,480) native picture composition
  (setq *tv-fb-addr* #x10400000 *tv-fb-w* 1280 *tv-fb-h* 720 *tv-fb-stride* 1280
        *tv-fb-fmt* 0 *tv-enabled* 1
        *drc-fb-addr* #x10800000 *drc-fb-w* 854 *drc-fb-h* 480 *drc-enabled* 1)
  (wiiu-write32 #x10400000 #x112233FF) ; TV (0, 0) -> #x112233
  (wiiu-write32 #x10800000 #x445566FF) ; DRC (0, 0) -> #x445566
  (chk "dual-size" (wiiu-dual-size) (+ 1280 (ash 1200 16)))
  (chk "dual-tv-px" (wiiu-dual-pixel 0 0) #x112233)
  (chk "dual-drc-px" (wiiu-dual-pixel 213 720) #x445566)
  (chk "dual-pillar-left" (wiiu-dual-pixel 0 720) 0)
  (chk "dual-pillar-right" (wiiu-dual-pixel 1067 720) 0)

  ;; MCP_GetSysProdSettings, UCReadSysConfig, GX2 timing, KPAD and FS path confinement [WUT]
  (let ((sysp #x10300600)
        (uc #x10300680)
        (ucval #x10300700)
        (cyc #x10300710)
        (kerr #x10300720)
        (badp #x10300730)
        (fh #x10300760))
    (setf (aref (ppu-gpr (cur-cpu)) 3) 1
          (aref (ppu-gpr (cur-cpu)) 4) sysp)
    (cafe-dispatch (cur-cpu) +cafe-mcp-get-sysprod+)
    (chk "mcp-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    (chk "mcp-region" (wiiu-read32 (+ sysp 8)) 2)
    (chk "mcp-ntsc" (wiiu-read8 (+ sysp #x10)) 78)
    ;; UCReadSysConfig for "cafe.language" (u32 -> 1 English)
    (let ((s "cafe.language"))
      (dotimes (i (length s)) (wiiu-write8 (+ uc i) (char-code (char s i))))
      (wiiu-write8 (+ uc (length s)) 0))
    (wiiu-write32 (+ uc #x44) 3) ; UC_DATATYPE_UNSIGNED_INT
    (wiiu-write32 (+ uc #x4C) 4)
    (wiiu-write32 (+ uc #x50) ucval)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 1
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) uc)
    (cafe-dispatch (cur-cpu) +cafe-uc-read-sysconfig+)
    (chk "uc-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    (chk "uc-lang" (wiiu-read32 ucval) 1)
    ;; GX2SampleTopGPUCycle + GX2GPUTimeToCPUTime + KPADReadEx
    (wiiu-write32 cyc #xDEADBEEF)
    (setf (aref (ppu-gpr (cur-cpu)) 3) cyc)
    (cafe-dispatch (cur-cpu) +cafe-gx2-sample-gpu-cycle+)
    (chk "gx2-cyc-hi" (wiiu-read32 cyc) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 1
          (aref (ppu-gpr (cur-cpu)) 6) kerr)
    (cafe-dispatch (cur-cpu) +cafe-kpad-read-ex+)
    (chk "kpad-samples" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    (chk "kpad-err" (wiiu-read32 kerr) #xFFFFFFFE)
    ;; FSOpenFile rejects traversal ("/vol/content/../secret") with FS_STATUS_NOT_FOUND (-6)
    (let ((p "/vol/content/../secret"))
      (dotimes (i (length p)) (wiiu-write8 (+ badp i) (char-code (char p i))))
      (wiiu-write8 (+ badp (length p)) 0))
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) badp
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) fh
          (aref (ppu-gpr (cur-cpu)) 8) 0)
    (cafe-dispatch (cur-cpu) +cafe-fs-open-file+)
    (chk "fs-dotdot-reject" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFA)
    ;; FSOpenFile rejects Windows backslash separator ("/vol/content/..\\secret")
    (let ((p "/vol/content/..\\secret"))
      (dotimes (i (length p)) (wiiu-write8 (+ badp i) (char-code (char p i))))
      (wiiu-write8 (+ badp (length p)) 0))
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) badp
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) fh
          (aref (ppu-gpr (cur-cpu)) 8) 0)
    (cafe-dispatch (cur-cpu) +cafe-fs-open-file+)
    (chk "fs-backslash-reject" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFA)
    ;; FSChangeDir rejects traversal ("/vol/content/../../etc") and keeps cwd at "/vol/content"
    (let ((p "/vol/content/../../etc"))
      (dotimes (i (length p)) (wiiu-write8 (+ badp i) (char-code (char p i))))
      (wiiu-write8 (+ badp (length p)) 0))
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) badp
          (aref (ppu-gpr (cur-cpu)) 6) 0)
    (cafe-dispatch (cur-cpu) +cafe-fs-change-dir+)
    (chk "fs-chdir-dotdot-reject" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFA))

  ;; Per-thread __tls_get_addr (distinct TLS blocks + .thrdata template copy) and OSSetThreadAffinity
  (let ((ti #x10300800)
        (tmpl #x10300810)
        (wthr #x10300900)
        (wres #x10300820)
        (tls0 0)
        (tls1 0))
    (wiiu-write32 tmpl #x13579BDF)
    (cafe-set-tls-template tmpl 4)
    (wiiu-write32 ti 1)
    (wiiu-write32 (+ ti 4) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) ti)
    (cafe-dispatch (cur-cpu) +cafe-tls-get-addr+)
    (setq tls0 (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
    (chk "tls-tmpl-copy" (wiiu-read32 tls0) #x13579BDF)
    (wiiu-write32 tls0 #xAAAA5555)
    ;; Worker at 02003400h calls __tls_get_addr(r3=ti) and returns the address in r3
    (let ((tlsf (cafe-thunk-addr +cafe-tls-get-addr+)))
      (wiiu-write32 #x02003400 (logior #x3D800000 (ldb (byte 16 16) tlsf)))
      (wiiu-write32 #x02003404 (logior #x618C0000 (ldb (byte 16 0) tlsf)))
      (wiiu-write32 #x02003408 #x7D8903A6) ; mtctr r12
      (wiiu-write32 #x0200340C #x4E800420)) ; bctr (tail call, returns to OSExitThread!)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02003400
          (aref (ppu-gpr (cur-cpu)) 5) ti
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) #x10304000
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 24 ; lower prio than main (16)
          (aref (ppu-gpr (cur-cpu)) 10) 2) ; start on Core 1
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    ;; Move worker to Core 2 via OSSetThreadAffinity -> tri-core scheduler runs it despite prio 24 > 16
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) 4) ; OS_THREAD_ATTRIB_AFFINITY_CPU2
    (cafe-dispatch (cur-cpu) +cafe-os-set-thread-aff+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    ;; Switch to Core 2 worker via cafe-sched-switch, run its 4 instructions + OSExitThread
    (cafe-sched-switch (cur-cpu))
    (chk "aff-core2-pir" (wrap 32 (aref (ppu-spr (cur-cpu)) +spr-pir+)) 2)
    (dotimes (i 8) (wiiu-step-one (cur-cpu) 1))
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) wres)
    (cafe-dispatch (cur-cpu) +cafe-os-join-thread+)
    (setq tls1 (wiiu-read32 wres))
    (chk "tls-per-thread-diff" (if (and (/= tls1 0) (/= tls1 tls0)) 1 0) 1)
    (chk "tls-worker-tmpl" (wiiu-read32 tls1) #x13579BDF)
    (chk "tls-main-intact" (wiiu-read32 tls0) #xAAAA5555))

  ;; R_PPC_DTPMOD32 / R_PPC_DTPREL32: TLS offset must stay section-relative (never + sec-addr)
  (let ((ro #x10300A00)
        (rbuf (stage-alloc 24))
        (sbuf (stage-alloc 32))
        (strb (stage-alloc 16)))
    (setf (aref *sec-addr* 1) ro
          (aref *sec-type* 1) 1
          (aref *sec-addr* 2) #x10560600 ; .thrbss virtual base
          (aref *sec-type* 2) 8)
    ;; sym[1]: st_value=4, st_shndx=2 (.thrbss)
    (mem-write 32 (+ sbuf 16) 0)
    (mem-write 32 (+ sbuf 20) 4)
    (mem-write 32 (+ sbuf 24) 0)
    (mem-write 16 (+ sbuf 28) 0)
    (mem-write 16 (+ sbuf 30) 2)
    ;; rela[0]: DTPMOD32 at ro+0; rela[1]: DTPREL32 at ro+4 (addend 0)
    (mem-write 32 rbuf ro)
    (mem-write 32 (+ rbuf 4) (logior (ash 1 8) 68))
    (mem-write 32 (+ rbuf 8) 0)
    (mem-write 32 (+ rbuf 12) (+ ro 4))
    (mem-write 32 (+ rbuf 16) (logior (ash 1 8) 78))
    (mem-write 32 (+ rbuf 20) 0)
    (rpx-apply-rela 3 rbuf 24 1 sbuf 32 strb)
    (chk "rela-dtpmod32" (wiiu-read32 ro) 1)
    (chk "rela-dtprel32" (wiiu-read32 (+ ro 4)) 4))

  ;; GX2 surfaces, samplers, textures, fetch shaders, context state and display lists [WUT]
  (let ((surf #x10301000)
        (surf2 #x10301100)
        (img1 #x10310000)
        (img2 #x10320000)
        (tex #x10301200)
        (smp #x10301300)
        (fs #x10301340)
        (fsbuf #x10301400)
        (attr #x10301500)
        (ctx #x10330000)
        (dl #x10301600)
        (outa #x10301700)
        (outb #x10301704)
        (poly #x10301708))
    ;; GX2CalcSurfaceSizeAndAlignment: 2D 128x64 RGBA8 (0x1A), 3 mips, tileMode=0 -> 4
    (dotimes (i 29) (wiiu-write32 (+ surf (* i 4)) 0))
    (wiiu-write32 surf 1)             ; dim = 2D
    (wiiu-write32 (+ surf #x04) 128)  ; width
    (wiiu-write32 (+ surf #x08) 64)   ; height
    (wiiu-write32 (+ surf #x0C) 1)    ; depth
    (wiiu-write32 (+ surf #x10) 3)    ; mipLevels
    (wiiu-write32 (+ surf #x14) #x1A) ; RGBA8 UNORM
    (setf (aref (ppu-gpr (cur-cpu)) 3) surf)
    (cafe-dispatch (cur-cpu) +cafe-gx2-calc-surface+)
    (chk "gx2-surf-tm" (wiiu-read32 (+ surf #x30)) 4)
    (chk "gx2-surf-align" (wiiu-read32 (+ surf #x38)) #x800)
    (chk "gx2-surf-pitch" (wiiu-read32 (+ surf #x3C)) 128)
    (chk "gx2-surf-sz" (wiiu-read32 (+ surf #x20)) #x8000)
    (chk "gx2-surf-mip-sz" (if (> (wiiu-read32 (+ surf #x28)) 0) 1 0) 1)
    (chk "gx2-surf-mip2" (if (> (wiiu-read32 (+ surf #x48)) 0) 1 0) 1)
    ;; GX2CopySurface level 0
    (wiiu-write32 (+ surf #x24) img1)
    (wiiu-write32 img1 #x11223344)
    (dotimes (i 29) (wiiu-write32 (+ surf2 (* i 4)) (wiiu-read32 (+ surf (* i 4)))))
    (wiiu-write32 (+ surf2 #x24) img2)
    (wiiu-write32 img2 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) surf
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) surf2
          (aref (ppu-gpr (cur-cpu)) 7) 0
          (aref (ppu-gpr (cur-cpu)) 8) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-copy-surface+)
    (chk "gx2-copy-surf" (wiiu-read32 img2) #x11223344)
    ;; GX2InitSampler + Clamping + XYFilter + ZMFilter + LOD + DepthCompare + BorderType
    (setf (aref (ppu-gpr (cur-cpu)) 3) smp
          (aref (ppu-gpr (cur-cpu)) 4) 2
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-sampler+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) smp
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) 2
          (aref (ppu-gpr (cur-cpu)) 6) 3)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-sampler-clamp+)
    (chk "gx2-smp-clamp" (logand (wiiu-read32 smp) #x1FF) (logior 1 (ash 2 3) (ash 3 6)))
    (setf (aref (ppu-fpr (cur-cpu)) 1) #x0000000000000000 ; 0.0
          (aref (ppu-fpr (cur-cpu)) 2) #x4010000000000000 ; 4.0 -> 256 (4.6 fixed)
          (aref (ppu-fpr (cur-cpu)) 3) #x0000000000000000 ; 0.0
          (aref (ppu-gpr (cur-cpu)) 3) smp)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-sampler-lod+)
    (chk "gx2-smp-lod" (wiiu-read32 (+ smp 4)) (ash 256 10))
    ;; GX2InitTextureRegs
    (dotimes (i 29) (wiiu-write32 (+ tex (* i 4)) (wiiu-read32 (+ surf (* i 4)))))
    (wiiu-write32 (+ tex #x78) 3)
    (wiiu-write32 (+ tex #x84) #x00010203)
    (setf (aref (ppu-gpr (cur-cpu)) 3) tex)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-tex-regs+)
    (chk "gx2-tex-r4" (wiiu-read32 (+ tex #x98)) #xC0000000)
    ;; GX2CalcGeometryShaderInputRingBufferSize & GX2CalcFetchShaderSizeEx / GX2InitFetchShaderEx
    (setf (aref (ppu-gpr (cur-cpu)) 3) 4)
    (cafe-dispatch (cur-cpu) +cafe-gx2-calc-gs-in-ring+)
    (chk "gx2-gs-ring" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x4000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 3
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-calc-fetch-size+)
    (chk "gx2-fs-sz" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 64)
    (dotimes (i 8) (wiiu-write32 (+ attr (* i 4)) 0))
    (wiiu-write32 (+ attr #x10) 1) ; per-instance
    (wiiu-write32 (+ attr #x14) 2) ; divisor = 2
    (setf (aref (ppu-gpr (cur-cpu)) 3) fs
          (aref (ppu-gpr (cur-cpu)) 4) fsbuf
          (aref (ppu-gpr (cur-cpu)) 5) 1
          (aref (ppu-gpr (cur-cpu)) 6) attr
          (aref (ppu-gpr (cur-cpu)) 7) 0
          (aref (ppu-gpr (cur-cpu)) 8) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-fetch-shader+)
    (chk "gx2-fs-prog" (wiiu-read32 (+ fs #x0C)) fsbuf)
    (chk "gx2-fs-ndiv" (wiiu-read32 (+ fs #x14)) 1)
    (chk "gx2-fs-div0" (wiiu-read32 (+ fs #x18)) 2)
    ;; GX2SetupContextStateEx + GX2GetContextStateDisplayList
    (setf (aref (ppu-gpr (cur-cpu)) 3) ctx
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-gx2-setup-ctx+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) ctx
          (aref (ppu-gpr (cur-cpu)) 4) outa
          (aref (ppu-gpr (cur-cpu)) 5) outb)
    (cafe-dispatch (cur-cpu) +cafe-gx2-get-ctx-dl+)
    (chk "gx2-ctx-dl-ptr" (wiiu-read32 outa) (+ ctx #x9E00))
    (chk "gx2-ctx-dl-sz" (wiiu-read32 outb) 32)
    ;; GX2BeginDisplayListEx + GX2GetCurrentDisplayList + GX2SetPolygonControlReg + GX2EndDisplayList
    (setf (aref (ppu-gpr (cur-cpu)) 3) dl
          (aref (ppu-gpr (cur-cpu)) 4) 128
          (aref (ppu-gpr (cur-cpu)) 5) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-begin-dl+)
    (cafe-dispatch (cur-cpu) +cafe-gx2-dl-status+)
    (chk "gx2-dl-on" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) outa
          (aref (ppu-gpr (cur-cpu)) 4) outb)
    (cafe-dispatch (cur-cpu) +cafe-gx2-get-cur-dl+)
    (chk "gx2-dl-cur-ok" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (chk "gx2-dl-cur-buf" (wiiu-read32 outa) dl)
    (wiiu-write32 poly #x00001234)
    (setf (aref (ppu-gpr (cur-cpu)) 3) poly)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-poly-ctl-reg+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) dl)
    (cafe-dispatch (cur-cpu) +cafe-gx2-end-dl+)
    (chk "gx2-dl-end-sz" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 32)
    (chk "gx2-dl-pkt" (wiiu-read32 dl) #xC0016900)
    (chk "gx2-dl-val" (wiiu-read32 (+ dl 8)) #x00001234)
    (cafe-dispatch (cur-cpu) +cafe-gx2-dl-status+)
    (chk "gx2-dl-off" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0))

  ;; GX2 shader GPR/stack queries, draws, OSRendezvous, OSAlarm and sndcore2 (AX) [WUT]
  (let ((sh #x10301800)
        (rnd #x10301840)
        (alm #x10301880)
        (axcb #x10301900)
        (axud #x10301904)
        (axm #x10301908))
    (wiiu-write32 sh #x0000051A) ; NUM_GPRS=0x1A (26), STACK_SIZE=5
    (setf (aref (ppu-gpr (cur-cpu)) 3) sh)
    (cafe-dispatch (cur-cpu) +cafe-gx2-get-shader-gprs+)
    (chk "gx2-sh-gprs" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x1A)
    (setf (aref (ppu-gpr (cur-cpu)) 3) sh)
    (cafe-dispatch (cur-cpu) +cafe-gx2-get-shader-stack+)
    (chk "gx2-sh-stack" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 5)
    (cafe-dispatch (cur-cpu) +cafe-gx2-draw-indexed-ex+)
    ;; OSRendezvous + OSAlarm
    (setf (aref (ppu-gpr (cur-cpu)) 3) rnd)
    (cafe-dispatch (cur-cpu) +cafe-os-init-rendezvous+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) rnd
          (aref (ppu-gpr (cur-cpu)) 4) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-wait-rendezvous+)
    (chk "rendez-ok" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) alm
          (aref (ppu-gpr (cur-cpu)) 4) 0)
    (cafe-dispatch (cur-cpu) +cafe-os-create-alarm+)
    (chk "alarm-tag" (wiiu-read32 alm) #x614C724D)
    (setf (aref (ppu-gpr (cur-cpu)) 3) alm
          (aref (ppu-gpr (cur-cpu)) 4) #x10551234)
    (cafe-dispatch (cur-cpu) +cafe-os-set-alarm-ud+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) alm)
    (cafe-dispatch (cur-cpu) +cafe-os-get-alarm-ud+)
    (chk "alarm-ud" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #x10551234)
    ;; sndcore2 (AX) init, aux callback and device mode
    (cafe-dispatch (cur-cpu) +cafe-ax-init+)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-init+)
    (chk "ax-inited" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) #x02004568
          (aref (ppu-gpr (cur-cpu)) 6) #x10660000)
    (cafe-dispatch (cur-cpu) +cafe-ax-reg-aux-cb+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) axcb
          (aref (ppu-gpr (cur-cpu)) 6) axud)
    (cafe-dispatch (cur-cpu) +cafe-ax-get-aux-cb+)
    (chk "ax-aux-cb" (wiiu-read32 axcb) #x02004568)
    (chk "ax-aux-ud" (wiiu-read32 axud) #x10660000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) axm)
    (cafe-dispatch (cur-cpu) +cafe-ax-get-dev-mode+)
    (chk "ax-dev-mode" (wiiu-read32 axm) 1))

  ;; Calendar time, GPU version, nn_act/nfp, SAVE, Locked Cache (LC*), GX2 render state/uniforms [WUT]
  (let ((cal #x10301A00)
        (src #x10301A40)
        (ur #x10301A80)
        (lca 0))
    ;; OSTicksToCalendarTime(0) -> 2000-01-01 Sat 00:00:00
    (setf (aref (ppu-gpr (cur-cpu)) 3) 0
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) cal)
    (cafe-dispatch (cur-cpu) +cafe-os-ticks-to-cal+)
    (chk "cal-year" (wiiu-read32 (+ cal #x14)) 2000)
    (chk "cal-mday" (wiiu-read32 (+ cal #x0C)) 1)
    (chk "cal-wday" (wiiu-read32 (+ cal #x18)) 6)
    ;; GX2TempGetGPUVersion (2), nn::act::GetSlotNo (1), nn::nfp::GetNfpState (1), SAVEOpenFile (-6)
    (cafe-dispatch (cur-cpu) +cafe-gx2-temp-gpu-ver+)
    (chk "gpu-ver" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 2)
    (cafe-dispatch (cur-cpu) +cafe-nn-act-slot-no+)
    (chk "act-slot" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (cafe-dispatch (cur-cpu) +cafe-nn-nfp-state+)
    (chk "nfp-state" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (cafe-dispatch (cur-cpu) +cafe-save-open-file+)
    (chk "save-open-nf" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFA)
    ;; Locked L1 Cache (0xE0000000..0xE0003FFF): enable, alloc, DMA copy, unallocated, dealloc
    (cafe-dispatch (cur-cpu) +cafe-lc-enable-dma+)
    (cafe-dispatch (cur-cpu) +cafe-lc-is-dma-enabled+)
    (chk "lc-en" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 64)
    (cafe-dispatch (cur-cpu) +cafe-lc-alloc+)
    (setq lca (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
    (chk "lc-alloc" lca #xE0000000)
    (cafe-dispatch (cur-cpu) +cafe-lc-get-unallocated+)
    (chk "lc-unalloc" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) (- #x4000 64))
    (wiiu-write32 src #x55AA1234)
    (setf (aref (ppu-gpr (cur-cpu)) 3) lca
          (aref (ppu-gpr (cur-cpu)) 4) src
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-lc-dma-blocks+)
    (chk "lc-dma-val" (wiiu-read32 lca) #x55AA1234)
    (setf (aref (ppu-gpr (cur-cpu)) 3) lca)
    (cafe-dispatch (cur-cpu) +cafe-lc-dealloc+)
    ;; GX2SetViewport (f1..f6), GX2SetScissor, GX2SetVertexUniformReg
    (setf (aref (ppu-fpr (cur-cpu)) 3) #x4094000000000000 ; 1280.0
          (aref (ppu-fpr (cur-cpu)) 4) #x4086800000000000) ; 720.0
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-viewport+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 10
          (aref (ppu-gpr (cur-cpu)) 4) 20
          (aref (ppu-gpr (cur-cpu)) 5) 640
          (aref (ppu-gpr (cur-cpu)) 6) 360)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-scissor+)
    (wiiu-write32 ur #x3F800000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 4
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) ur)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs-ureg+)
    (chk "gx2-vs-ureg" (aref os.cafe::*gx2-vs-ureg* 4) #x3F800000)
    (chk "gx2-sc-w" os.cafe::*gx2-sc-w* 640))

  ;; GX2 R700 fetch shader microcode, PM4 display list recording/replay and state registers [WUT][R700ISA]
  (let ((fs #x10301B00)
        (fsbuf #x10301B40)
        (attr #x10301BC0)
        (dl #x10301C00)
        (ureg #x10301D80)
        (regb #x10301DC0)
        (d0 *gx2-draws*)
        (dl-sz 0))
    ;; Fetch shader emits CF_INST_VTX (addr=2, count=0), CF_INST_RETURN (eop=1) and VTX_INST_SEMANTIC
    (dotimes (i 8) (wiiu-write32 (+ attr (* i 4)) 0))
    (wiiu-write32 (+ attr #x00) 2)         ; location = 2
    (wiiu-write32 (+ attr #x04) 1)         ; buffer = 1
    (wiiu-write32 (+ attr #x08) #x0C)      ; offset = 12
    (wiiu-write32 (+ attr #x0C) #x811)     ; GX2_ATTRIB_FORMAT_FLOAT_32_32_32
    (wiiu-write32 (+ attr #x18) #x00010205) ; sel X,Y,Z,1
    (wiiu-write32 (+ attr #x1C) 3)         ; GX2_ENDIAN_SWAP_DEFAULT -> 8_IN_32 (2)
    (setf (aref (ppu-gpr (cur-cpu)) 3) fs
          (aref (ppu-gpr (cur-cpu)) 4) fsbuf
          (aref (ppu-gpr (cur-cpu)) 5) 1
          (aref (ppu-gpr (cur-cpu)) 6) attr
          (aref (ppu-gpr (cur-cpu)) 7) 0
          (aref (ppu-gpr (cur-cpu)) 8) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-fetch-shader+)
    ;; R700 fetch shader microcode is stored in native Latte little-endian word order [R700ISA][DECAF]
    (flet ((rd-le (va)
             (let ((w (wiiu-read32 va)))
               (logior (ash (logand w #xFF) 24) (ash (logand w #xFF00) 8)
                       (ash (logand w #xFF0000) -8) (ash w -24)))))
      (chk "fs-cf-vtx-w0" (rd-le fsbuf) 2)
      (chk "fs-cf-vtx-w1" (rd-le (+ fsbuf 4)) #x81000000)
      (chk "fs-cf-ret-w1" (rd-le (+ fsbuf 12)) #x8A200000)
      (chk "fs-vtx-w0" (rd-le (+ fsbuf 16)) #x00000101)
      (chk "fs-vtx-w1" (logand (rd-le (+ fsbuf 20)) #xFF) 2)
      (chk "fs-vtx-w2" (rd-le (+ fsbuf 24)) #x0002000C))
    ;; Separate VS vs PS texture bindings
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10400000 (aref (ppu-gpr (cur-cpu)) 4) 2)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs-tex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10410000 (aref (ppu-gpr (cur-cpu)) 4) 2)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-ps-tex+)
    (chk "vs-tex-2" (aref *gx2-vs-tex* 2) #x10400000)
    (chk "ps-tex-2" (aref *gx2-ps-tex* 2) #x10410000)
    ;; GX2InitColorControlReg + GX2SetColorControlReg (SPECIAL_OP=0 normal, 1 disable)
    (setf (aref (ppu-gpr (cur-cpu)) 3) regb
          (aref (ppu-gpr (cur-cpu)) 4) #xCC
          (aref (ppu-gpr (cur-cpu)) 5) #x03
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) 1)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-color-ctl-reg+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) regb)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-color-ctl-reg+)
    (chk "color-ctl-normal" *gx2-color-ctl* #x00CC0300)
    (setf (aref (ppu-gpr (cur-cpu)) 3) regb
          (aref (ppu-gpr (cur-cpu)) 4) #xCC
          (aref (ppu-gpr (cur-cpu)) 5) #x03
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-init-color-ctl-reg+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) regb)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-color-ctl-reg+)
    (chk "color-ctl-disable" *gx2-color-ctl* #x00CC0310)
    ;; GX2SetDepthOnlyControl must not read garbage r6 into stencil enable
    (setf (aref (ppu-gpr (cur-cpu)) 3) 1
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) 3
          (aref (ppu-gpr (cur-cpu)) 6) #xFFFFFFFF)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-depth-only+)
    (chk "depth-only-ctl" *gx2-depth-ctl* #x00000036)
    ;; GX2SetVertexShader / GX2SetPixelShader apply GX2UniformInitialValue entries
    (let ((vs-hdr #x10550000) (ps-hdr #x10551000) (iv #x10552000))
      (wiiu-write32 iv #x3F800000)
      (wiiu-write32 (+ iv 4) #x40000000)
      (wiiu-write32 (+ iv 8) #x40400000)
      (wiiu-write32 (+ iv 12) #x40800000)
      (wiiu-write32 (+ iv 16) 16)
      (wiiu-write32 (+ vs-hdr #xEC) 1)
      (wiiu-write32 (+ vs-hdr #xF0) iv)
      (wiiu-write32 (+ ps-hdr #xC0) 1)
      (wiiu-write32 (+ ps-hdr #xC4) iv)
      (setf (aref (ppu-gpr (cur-cpu)) 3) vs-hdr)
      (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs+)
      (chk "vs-initval-0" (aref *gx2-vs-ureg* 16) #x3F800000)
      (chk "vs-initval-3" (aref *gx2-vs-ureg* 19) #x40800000)
      (setf (aref (ppu-gpr (cur-cpu)) 3) ps-hdr)
      (cafe-dispatch (cur-cpu) +cafe-gx2-set-ps+)
      (chk "ps-initval-0" (aref *gx2-ps-ureg* 16) #x3F800000)
      (chk "ps-initval-3" (aref *gx2-ps-ureg* 19) #x40800000)
      ;; u32 wrap-around offset (#xFFFFFFFC) must be rejected without writing ureg[0..3]
      (setf (aref *gx2-vs-ureg* 0) #x12345678)
      (wiiu-write32 (+ iv 16) #xFFFFFFFC)
      (setf (aref (ppu-gpr (cur-cpu)) 3) vs-hdr)
      (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs+)
      (chk "vs-initval-oob-wrap" (aref *gx2-vs-ureg* 0) #x12345678))
    ;; Record GX2 display list (state must NOT mutate until GX2CallDisplayList replays it)
    (setq *gx2-vs* 0 *gx2-ps* 0)
    (wiiu-write32 ureg #x40400000) ; 3.0f
    (setf (aref (ppu-gpr (cur-cpu)) 3) dl
          (aref (ppu-gpr (cur-cpu)) 4) 256
          (aref (ppu-gpr (cur-cpu)) 5) 0)
    (cafe-dispatch (cur-cpu) +cafe-gx2-begin-dl+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10500000)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) #x10510000)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-ps+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 3
          (aref (ppu-gpr (cur-cpu)) 4) 256
          (aref (ppu-gpr (cur-cpu)) 5) 32
          (aref (ppu-gpr (cur-cpu)) 6) #x10520000)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-attrib-buf+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 8
          (aref (ppu-gpr (cur-cpu)) 4) 1
          (aref (ppu-gpr (cur-cpu)) 5) ureg)
    (cafe-dispatch (cur-cpu) +cafe-gx2-set-vs-ureg+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) 4
          (aref (ppu-gpr (cur-cpu)) 4) 6
          (aref (ppu-gpr (cur-cpu)) 5) 4
          (aref (ppu-gpr (cur-cpu)) 6) #x10530000
          (aref (ppu-gpr (cur-cpu)) 7) 0
          (aref (ppu-gpr (cur-cpu)) 8) 1)
    (cafe-dispatch (cur-cpu) +cafe-gx2-draw-indexed-ex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) dl)
    (cafe-dispatch (cur-cpu) +cafe-gx2-end-dl+)
    (setq dl-sz (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
    (chk "dl-deferred-vs" *gx2-vs* 0)
    (chk "dl-deferred-draws" *gx2-draws* d0)
    ;; Clobber guest ureg buffer to confirm inline DL copy preserved it, then replay
    (wiiu-write32 ureg 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) dl
          (aref (ppu-gpr (cur-cpu)) 4) dl-sz)
    (cafe-dispatch (cur-cpu) +cafe-gx2-call-dl+)
    (chk "dl-replay-vs" *gx2-vs* #x10500000)
    (chk "dl-replay-ps" *gx2-ps* #x10510000)
    (chk "dl-replay-vbuf" (aref *gx2-vbuf-addr* 3) #x10520000)
    (chk "dl-replay-vstride" (aref *gx2-vbuf-stride* 3) 32)
    (chk "dl-replay-ureg" (aref *gx2-vs-ureg* 8) #x40400000)
    (chk "dl-replay-draws" *gx2-draws* (+ d0 1)))

  ;; sndcore2 (AX) 96-voice pool, PCM16 stereo mix + Ve, loop/one-shot, DSP-ADPCM + loop, 2x src-ratio
  (let* ((ax-base #x10310000)
         (offs-ea ax-base)
         (ve-ea (+ ax-base #x40))
         (mix-ea (+ ax-base #x80))
         (adpcm-ea (+ ax-base #x100))
         (adloop-ea (+ ax-base #x140))
         (pcm-ea (+ ax-base #x200))
         (adbuf-ea (+ ax-base #x300))
         (v 0)
         (samples nil))
    (cafe-dispatch (cur-cpu) +cafe-ax-init+)
    (cafe-dispatch (cur-cpu) +cafe-ax-get-max-voices+)
    (chk "ax-max-voices" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 96)
    ;; Acquire, state toggle, free, re-acquire
    (setf (aref (ppu-gpr (cur-cpu)) 3) 10
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0)
    (cafe-dispatch (cur-cpu) +cafe-ax-acquire-voice+)
    (setq v (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
    (chk "ax-acq-nonzero" (if (/= v 0) 1 0) 1)
    (chk "ax-acq-idx" (wiiu-read32 v) 0)
    (chk "ax-acq-state0" (wiiu-read32 (+ v 4)) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-run0" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (chk "ax-state1-mem" (wiiu-read32 (+ v 4)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-run1" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-free-voice+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-freed-run0" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    ;; Re-acquire voice for PCM16 stereo pan + Ve test
    (setf (aref (ppu-gpr (cur-cpu)) 3) 10
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0)
    (cafe-dispatch (cur-cpu) +cafe-ax-acquire-voice+)
    (setq v (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
    ;; Write 4 big-endian PCM16 samples: #x4000 (+16384), #x4000, #x4000, #x4000
    (wiiu-write32 pcm-ea #x40004000)
    (wiiu-write32 (+ pcm-ea 4) #x40004000)
    ;; AXVoiceOffsets: fmt=10 (PCM16), loop=0, loopOff=0, endOff=3, curOff=0, data=pcm-ea
    (wiiu-write32 offs-ea #x000A0000)
    (wiiu-write32 (+ offs-ea 4) 0)
    (wiiu-write32 (+ offs-ea 8) 3)
    (wiiu-write32 (+ offs-ea 12) 0)
    (wiiu-write32 (+ offs-ea 16) pcm-ea)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
    ;; Ve: vol=#x4000 (0.5), delta=0; DeviceMix TV bus 0: L=#x8000 (1.0), R=#x4000 (0.5)
    (wiiu-write32 ve-ea #x40000000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) ve-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-ve+)
    (wiiu-write32 mix-ea #x80000000)
    (wiiu-write32 (+ mix-ea #x10) #x40000000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) mix-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-dev-mix+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    ;; Mix 256 frames (one full lib:audout period) and inspect stereo output + one-shot stop
    (setq lib:*ref-aout-frames* 0 lib:*ref-aout-keep* t lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    (chk "ax-pcm16-frames" lib:*ref-aout-frames* 256)
    (chk "ax-pcm16-pan-l" (if (<= (abs (- (nth 0 samples) 8192)) 2) 1 0) 1)
    (chk "ax-pcm16-pan-r" (if (<= (abs (- (nth 1 samples) 4096)) 2) 1 0) 1)
    (chk "ax-pcm16-oneshot-tail" (nth 8 samples) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-pcm16-oneshot-stopped" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    ;; PCM16 looping test: loop=1 keeps voice running and wraps sample 4 == sample 0
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 0)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-cur-off+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-loop+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (setq lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    (chk "ax-pcm16-loop-wrap" (if (<= (abs (- (nth 8 samples) 8192)) 2) 1 0) 1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-pcm16-loop-running" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
    ;; DSP-ADPCM decode with custom coefs (c0=2048, c1=0), history yn1=1000, loop yn1=500
    (wiiu-write32 ve-ea #x80000000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) ve-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-ve+)
    (wiiu-write32 (+ mix-ea #x10) #x80000000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) mix-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-dev-mix+)
    ;; ADPCM frame: byte 0 = 0x00 (pred 0, scale 0), byte 1 = 0x12 (nib2=+1, nib3=+2)
    (wiiu-write32 adbuf-ea #x00120000)
    (wiiu-write32 (+ adbuf-ea 4) 0)
    ;; AXVoiceAdpcm: coef[0]=2048 (0x0800), coef[1..15]=0, ps=0, yn1=1000 (0x03E8), yn2=0
    (dotimes (k 10) (wiiu-write32 (+ adpcm-ea (* k 4)) 0))
    (wiiu-write32 adpcm-ea #x08000000)
    (wiiu-write32 (+ adpcm-ea #x24) #x03E80000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) adpcm-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-adpcm+)
    ;; AXVoiceAdpcmLoop: loop_ps=0, loop_yn1=500 (0x01F4), loop_yn2=0
    (wiiu-write32 adloop-ea #x000001F4)
    (wiiu-write32 (+ adloop-ea 4) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) adloop-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-adpcm-loop+)
    ;; Offsets: fmt=0 (ADPCM), loop=1, loopOff=2, endOff=3, curOff=2, data=adbuf-ea
    (wiiu-write32 offs-ea #x00000001)
    (wiiu-write32 (+ offs-ea 4) 2)
    (wiiu-write32 (+ offs-ea 8) 3)
    (wiiu-write32 (+ offs-ea 12) 2)
    (wiiu-write32 (+ offs-ea 16) adbuf-ea)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (setq lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    ;; Expected: s0=1001, s1=1003, loop restore yn1=500 -> s2=501, s3=503
    (chk "ax-adpcm-s0" (if (<= (abs (- (nth 0 samples) 1001)) 2) 1 0) 1)
    (chk "ax-adpcm-s1" (if (<= (abs (- (nth 2 samples) 1003)) 2) 1 0) 1)
    (chk "ax-adpcm-loop-s2" (if (<= (abs (- (nth 4 samples) 501)) 2) 1 0) 1)
    (chk "ax-adpcm-loop-s3" (if (<= (abs (- (nth 6 samples) 503)) 2) 1 0) 1)
    ;; 2x src-ratio pitch advance via AXSetVoiceSrcRatio (2.0 in FPR 1)
    ;; PCM16: [1000, 2000, 3000, 4000, 5000, 6000], endOff=5, loop=0 -> outputs 1000, 3000, 5000, 0
    (wiiu-write32 pcm-ea #x03E807D0)
    (wiiu-write32 (+ pcm-ea 4) #x0BB80FA0)
    (wiiu-write32 (+ pcm-ea 8) #x13881770)
    (wiiu-write32 offs-ea #x000A0000)
    (wiiu-write32 (+ offs-ea 4) 0)
    (wiiu-write32 (+ offs-ea 8) 5)
    (wiiu-write32 (+ offs-ea 12) 0)
    (wiiu-write32 (+ offs-ea 16) pcm-ea)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-fpr (cur-cpu)) 1) #x4000000000000000) ; 2.0 (IEEE-754 f64)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-src-ratio+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (setq lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    (chk "ax-src2x-s0" (if (<= (abs (- (nth 0 samples) 1000)) 2) 1 0) 1)
    (chk "ax-src2x-s1" (if (<= (abs (- (nth 2 samples) 3000)) 2) 1 0) 1)
    (chk "ax-src2x-s2" (if (<= (abs (- (nth 4 samples) 5000)) 2) 1 0) 1)
    (chk "ax-src2x-s3-stop" (nth 6 samples) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-src2x-stopped" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    ;; Regression 1: AXVoice stride is 0x80 (>= sizeof(AXVoice) == 0x58) so adjacent voices never overlap
    (let ((v2 0))
      (setf (aref (ppu-gpr (cur-cpu)) 3) 10
            (aref (ppu-gpr (cur-cpu)) 4) 0
            (aref (ppu-gpr (cur-cpu)) 5) 0)
      (cafe-dispatch (cur-cpu) +cafe-ax-acquire-voice+)
      (setq v2 (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)))
      (chk "ax-voice-stride" (wrap 32 (- v2 v)) #x80)
      (setf (aref (ppu-gpr (cur-cpu)) 3) v2)
      (cafe-dispatch (cur-cpu) +cafe-ax-free-voice+))
    ;; Regression 2: AXSetVoiceOffsetsEx replaces non-zero offsets->data with samples (no double-add)
    (wiiu-write32 offs-ea #x000A0000)
    (wiiu-write32 (+ offs-ea 4) 0)
    (wiiu-write32 (+ offs-ea 8) 1)
    (wiiu-write32 (+ offs-ea 12) 0)
    (wiiu-write32 (+ offs-ea 16) #x10309999) ; non-zero stale data pointer
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea
          (aref (ppu-gpr (cur-cpu)) 5) pcm-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets-ex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-get-voice-offsets+)
    (chk "ax-offsex-override" (wiiu-read32 (+ offs-ea 16)) pcm-ea)
    ;; Regression 3: data == 0 with loop == 1 stops voice and outputs silence without reading guest addr 0
    (let ((unmap0 *wiiu-unmapped*))
      (wiiu-write32 offs-ea #x000A0001) ; PCM16, loop=1
      (wiiu-write32 (+ offs-ea 4) 0)
      (wiiu-write32 (+ offs-ea 8) 3)
      (wiiu-write32 (+ offs-ea 12) 0)
      (wiiu-write32 (+ offs-ea 16) 0)  ; data == 0
      (setf (aref (ppu-gpr (cur-cpu)) 3) v
            (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
      (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
      (setf (aref (ppu-gpr (cur-cpu)) 3) v
            (aref (ppu-gpr (cur-cpu)) 4) 1)
      (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
      (setq lib:*ref-aout-kept* nil)
      (cafe-ax-mix-samples 256)
      (setq samples (nreverse lib:*ref-aout-kept*))
      (chk "ax-null-loop-silent" (nth 0 samples) 0)
      (chk "ax-null-loop-no-unmap" *wiiu-unmapped* unmap0)
      (setf (aref (ppu-gpr (cur-cpu)) 3) v)
      (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
      (chk "ax-null-loop-stopped" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0))
    ;; Regression 4: ADPCM max-magnitude coefficients (c0=c1=yn1=yn2=-32768) clamp to +32767 without s32 overflow
    ;; and ADPCM header-skip when cur=0, end=1 stops cleanly without decoding past end
    (wiiu-write32 adbuf-ea #x00000000) ; ps=0 (pred 0, scale 0), nib2=0
    (wiiu-write32 (+ adbuf-ea 4) 0)
    (dotimes (k 10) (wiiu-write32 (+ adpcm-ea (* k 4)) 0))
    (wiiu-write32 adpcm-ea #x80008000)        ; c0=-32768, c1=-32768
    (wiiu-write32 (+ adpcm-ea #x24) #x80008000) ; yn1=-32768, yn2=-32768
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) adpcm-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-adpcm+)
    (wiiu-write32 offs-ea #x00000000) ; ADPCM, loop=0
    (wiiu-write32 (+ offs-ea 4) 2)
    (wiiu-write32 (+ offs-ea 8) 2)
    (wiiu-write32 (+ offs-ea 12) 2)
    (wiiu-write32 (+ offs-ea 16) adbuf-ea)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-fpr (cur-cpu)) 1) #x3FF0000000000000) ; 1.0
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-src-ratio+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (setq lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    (chk "ax-adpcm-maxmag-clamp" (if (>= (nth 0 samples) 32765) 1 0) 1)
    ;; ADPCM header-skip past end (cur=0, end=1 -> stops cleanly)
    (wiiu-write32 (+ offs-ea 8) 1)
    (wiiu-write32 (+ offs-ea 12) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) offs-ea)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-offsets+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) 1)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-state+)
    (setq lib:*ref-aout-kept* nil)
    (cafe-ax-mix-samples 256)
    (setq samples (nreverse lib:*ref-aout-kept*))
    (chk "ax-adpcm-hdr-end-silent" (nth 0 samples) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-is-voice-running+)
    (chk "ax-adpcm-hdr-end-stopped" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    ;; Regression 5: AXSetVoiceSrcRatio negative returns -1 (#xFFFFFFFF), 0.0 stores 0, AXSetVoiceSrc clamps #x400000
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-fpr (cur-cpu)) 1) #xBFF0000000000000) ; -1.0 (IEEE-754 f64)
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-src-ratio+)
    (chk "ax-src-neg-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) #xFFFFFFFF)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-fpr (cur-cpu)) 1) 0) ; +0.0
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-src-ratio+)
    (chk "ax-src-zero-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
    (chk "ax-src-zero-val" (aref os.cafe::*ax-v-src-ratio* 0) 0)
    (wiiu-write32 (+ ax-base #x180) #xFFFFFFFF) ; corrupt huge ratio
    (wiiu-write32 (+ ax-base #x184) 0)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v
          (aref (ppu-gpr (cur-cpu)) 4) (+ ax-base #x180))
    (cafe-dispatch (cur-cpu) +cafe-ax-set-voice-src+)
    (chk "ax-src-clamped" (aref os.cafe::*ax-v-src-ratio* 0) #x400000)
    (setf (aref (ppu-gpr (cur-cpu)) 3) v)
    (cafe-dispatch (cur-cpu) +cafe-ax-free-voice+)
    (setq lib:*ref-aout-keep* nil lib:*ref-aout-kept* nil))

  (setq *vpad-hold* #x00008000)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0
        (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1
        (aref (ppu-gpr (cur-cpu)) 6) #x10300100)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 1)
  (chk "vpad-hold" (wiiu-read32 #x10300000) #x00008000)
  (chk "vpad-trig-press" (wiiu-read32 #x10300004) #x00008000)
  (chk "vpad-rel-press" (wiiu-read32 #x10300008) 0)
  (chk "vpad-err" (wiiu-read32 #x10300100) 0)
  ;; Neutral GamePad orientation sensors and full battery
  (chk "vpad-acc-y" (wiiu-read32 #x10300020) #xBF800000)
  (chk "vpad-acc-mag" (wiiu-read32 #x10300028) #x3F800000)
  (chk "vpad-dir-xx" (wiiu-read32 #x1030006C) #x3F800000)
  (chk "vpad-dir-yy" (wiiu-read32 #x1030007C) #x3F800000)
  (chk "vpad-dir-zz" (wiiu-read32 #x1030008C) #x3F800000)
  (chk "vpad-battery" (wiiu-read8 #x103000A1) 6)
  ;; Second poll while held: trigger clears to 0
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0 (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1 (aref (ppu-gpr (cur-cpu)) 6) #x10300100)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-trig-held" (wiiu-read32 #x10300004) 0)
  ;; Third poll after release + dual analog sticks: release edge on A, trigger edges on stick emu
  (setq *vpad-hold* 0 *vpad-lx* -32768 *vpad-ly* 32767 *vpad-rx* 32767 *vpad-ry* -32767)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0 (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1 (aref (ppu-gpr (cur-cpu)) 6) #x10300100)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-hold-emu" (wiiu-read32 #x10300000) #x52800000) ; L_LEFT | L_UP | R_RIGHT | R_DOWN
  (chk "vpad-trig-emu" (wiiu-read32 #x10300004) #x52800000)
  (chk "vpad-rel-edge" (wiiu-read32 #x10300008) #x00008000)
  (chk "vpad-lx-neg1" (wiiu-read32 #x1030000C) #xBF800000) ; -32768 clamped to -1.0f
  (chk "vpad-ly-pos1" (wiiu-read32 #x10300010) #x3F800000) ; +32767 -> +1.0f
  (chk "vpad-rx-pos1" (wiiu-read32 #x10300014) #x3F800000) ; +32767 -> +1.0f
  (chk "vpad-ry-neg1" (wiiu-read32 #x10300018) #xBF800000) ; -32767 -> -1.0f
  ;; Release sticks
  (setq *vpad-lx* 0 *vpad-ly* 0 *vpad-rx* 0 *vpad-ry* 0)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 0 (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1 (aref (ppu-gpr (cur-cpu)) 6) #x10300100)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-hold-rel" (wiiu-read32 #x10300000) 0)
  (chk "vpad-rel-emu" (wiiu-read32 #x10300008) #x52800000)
  (chk "vpad-lx-zero" (wiiu-read32 #x1030000C) 0)
  ;; Invalid channel (chan = 1) returns 0 and VPAD_READ_INVALID_CONTROLLER (-2)
  (setf (aref (ppu-gpr (cur-cpu)) 3) 1 (aref (ppu-gpr (cur-cpu)) 4) #x10300000
        (aref (ppu-gpr (cur-cpu)) 5) 1 (aref (ppu-gpr (cur-cpu)) 6) #x10300100)
  (cafe-dispatch (cur-cpu) +cafe-vpad-read+)
  (chk "vpad-bad-chan-ret" (wrap 32 (aref (ppu-gpr (cur-cpu)) 3)) 0)
  (chk "vpad-bad-chan-err" (wiiu-read32 #x10300100) #xFFFFFFFE)
  (chk "unmapped-zero" (wrap 32 *wiiu-unmapped*) 0)

  ;; GX2WaitForVsync blocks caller until vsync-event when a peer thread is ready, and
  ;; non-blocking syscalls (OSMemoryBarrier) inside a spinlock must not phase-lock preemption.
  (wiiu-reset)
  (let ((wthr #x10320100)
        (lock-addr #x10320000)
        (done-addr #x10320004)
        (res-addr #x10320008)
        (mb-addr (cafe-thunk-addr +cafe-dc-noop+))
        (exit-addr (cafe-thunk-addr +cafe-exit+)))
    ;; Worker at 02004000h: loop acquiring lock, calling OSMemoryBarrier, releasing lock until done /= 0
    (wiiu-write32 #x02004000 #x3CE01032) ; lis r7, 0x1032
    ;; 02004004: acquire lock at 0(r7)
    (wiiu-write32 #x02004004 #x7CC03828) ; lwarx r6, 0, r7
    (wiiu-write32 #x02004008 #x2C060000) ; cmpwi r6, 0
    (wiiu-write32 #x0200400C #x4082FFF8) ; bne -8 (02004004)
    (wiiu-write32 #x02004010 #x38C00001) ; li r6, 1
    (wiiu-write32 #x02004014 #x7CC0392D) ; stwcx. r6, 0, r7
    (wiiu-write32 #x02004018 #x4082FFEC) ; bne -20 (02004004)
    ;; Call OSMemoryBarrier while holding lock
    (wiiu-write32 #x0200401C (logior #x3D800000 (ldb (byte 16 16) mb-addr)))
    (wiiu-write32 #x02004020 (logior #x618C0000 (ldb (byte 16 0) mb-addr)))
    (wiiu-write32 #x02004024 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02004028 #x4E800421) ; bctrl
    ;; Release lock and check done flag at 4(r7)
    (wiiu-write32 #x0200402C #x38C00000) ; li r6, 0
    (wiiu-write32 #x02004030 #x90C70000) ; stw r6, 0(r7)
    (wiiu-write32 #x02004034 #x80C70004) ; lwz r6, 4(r7)
    (wiiu-write32 #x02004038 #x2C060000) ; cmpwi r6, 0
    (wiiu-write32 #x0200403C #x4182FFC8) ; beq -56 (02004004)
    (wiiu-write32 #x02004040 #x38600000) ; li r3, 0
    (wiiu-write32 #x02004044 #x4E800020) ; blr (returns to OSExitThread)
    ;; Main at 02004100h: acquire lock, set done=1, write sentinel, release lock, exit(0)
    (wiiu-write32 #x02004100 #x3CE01032) ; lis r7, 0x1032
    (wiiu-write32 #x02004104 #x7CC03828) ; lwarx r6, 0, r7
    (wiiu-write32 #x02004108 #x2C060000) ; cmpwi r6, 0
    (wiiu-write32 #x0200410C #x4082FFF8) ; bne -8 (02004104)
    (wiiu-write32 #x02004110 #x38C00001) ; li r6, 1
    (wiiu-write32 #x02004114 #x7CC0392D) ; stwcx. r6, 0, r7
    (wiiu-write32 #x02004118 #x4082FFEC) ; bne -20 (02004104)
    (wiiu-write32 #x0200411C #x90C70004) ; stw r6, 4(r7)
    (wiiu-write32 #x02004120 #x3D00CAFE) ; lis r8, 0xCAFE
    (wiiu-write32 #x02004124 #x61081234) ; ori r8, r8, 0x1234
    (wiiu-write32 #x02004128 #x91070008) ; stw r8, 8(r7)
    (wiiu-write32 #x0200412C #x38C00000) ; li r6, 0
    (wiiu-write32 #x02004130 #x90C70000) ; stw r6, 0(r7)
    (wiiu-write32 #x02004134 #x38600000) ; li r3, 0
    (wiiu-write32 #x02004138 (logior #x3D800000 (ldb (byte 16 16) exit-addr)))
    (wiiu-write32 #x0200413C (logior #x618C0000 (ldb (byte 16 0) exit-addr)))
    (wiiu-write32 #x02004140 #x7D8903A6) ; mtctr r12
    (wiiu-write32 #x02004144 #x4E800420) ; bctr
    (wiiu-write32 lock-addr 0)
    (wiiu-write32 done-addr 0)
    (wiiu-write32 res-addr 0)
    ;; Create and resume worker on Core 0 (prio 16, attr=1)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02004000
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) #x10324000
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 16
          (aref (ppu-gpr (cur-cpu)) 10) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    ;; First test GX2WaitForVsync blocking while worker is ready, then waking on vsync-event
    (cafe-dispatch (cur-cpu) +cafe-gx2-wait-vsync+)
    (chk "vsync-wait-blocked" (aref sched:*thr-state* 0) sched:thread-waiting)
    (chk "vsync-wait-ready1" (cafe-sched-ready-count) 1)
    (vsync-event)
    (chk "vsync-wait-woken" (aref sched:*thr-state* 0) sched:thread-ready)
    (chk "vsync-wait-ready2" (cafe-sched-ready-count) 2)
    ;; Now run both threads with worker starting first on the spinlock loop
    (setf (ppu-pc (cur-cpu)) #x02004100 (ppu-npc (cur-cpu)) #x02004100)
    (cafe-sched-switch (cur-cpu))
    (setq *wiiu-stop* 0 *frame-done* 0 *frame-limit* 0 *insn-limit* 200000)
    (wiiu-run)
    (chk "spinlock-exit" *wiiu-stop* 2)
    (chk "spinlock-done" (wiiu-read32 done-addr) 1)
    (chk "spinlock-res" (wiiu-read32 res-addr) #xCAFE1234))

  ;; #5852 regression: Cafe OS waits always block even when peers are asleep (time advances to earliest deadline),
  ;; and OSWaitEventWithTimeout / OSWaitRendezvousWithTimeout honour their timeouts [WUT].
  (wiiu-reset)
  (let* ((mtx #x10308000) (ev #x10308040) (rnd #x10308080)
         (flag #x103080C0) (flag2 #x103080C4) (out-seen #x103080C8)
         (out-to #x103080CC) (out-ev #x103080D0) (out-to0 #x103080D4) (out-rnd #x103080D8)
         (wres #x103080DC) (wthr #x10308200) (wstk #x1030A000)
         (lockf (cafe-thunk-addr +cafe-os-lock-mutex+))
         (unlkf (cafe-thunk-addr +cafe-os-unlock-mutex+))
         (sleepf (cafe-thunk-addr +cafe-os-sleep-ticks+))
         (sigevf (cafe-thunk-addr +cafe-os-signal-event+))
         (waitev (cafe-thunk-addr +cafe-os-wait-event+))
         (waittf (cafe-thunk-addr +cafe-os-wait-event-timeout+))
         (waitrf (cafe-thunk-addr +cafe-os-wait-rendezvous-timeout+))
         (joinf (cafe-thunk-addr +cafe-os-join-thread+))
         (exitf (cafe-thunk-addr +cafe-os-exit-thread+))
         (tb0 0))
    (wiiu-reset)
    (wiiu-write32 flag 0) (wiiu-write32 flag2 0)
    (wiiu-write32 out-seen 0) (wiiu-write32 out-to 9)
    (wiiu-write32 out-ev 9) (wiiu-write32 out-to0 9) (wiiu-write32 out-rnd 9)
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-init-mutex+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) ev (aref (ppu-gpr (cur-cpu)) 4) 0 (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-init-event+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) rnd)
    (cafe-dispatch (cur-cpu) +cafe-os-init-rendezvous+)
    (setq tb0 (ppu-timebase))
    ;; Worker at 02006000h (prio 10, runs first):
    ;;   OSLockMutex(mtx); *flag = 1; OSSleepTicks(500); *flag = 2; OSUnlockMutex(mtx);
    ;;   OSSleepTicks(300); *flag2 = 99; OSSignalEvent(ev); return 42.
    (let ((p #x02006000))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em #x7C0802A6) (em #x7C1E0378) ; mflr r0; mr r30, r0
        (em-li32 3 mtx) (em-call lockf)
        (em-li32 5 1) (em-li32 6 flag) (em #x90A60000) ; *flag = 1
        (em #x38600000) (em #x388001F4) (em-call sleepf) ; OSSleepTicks(500): r3:r4 = 0:500
        (em-li32 5 2) (em-li32 6 flag) (em #x90A60000) ; *flag = 2
        (em-li32 3 mtx) (em-call unlkf)
        (em #x38600000) (em #x3880012C) (em-call sleepf) ; OSSleepTicks(300): r3:r4 = 0:300
        (em-li32 5 99) (em-li32 6 flag2) (em #x90A60000) ; *flag2 = 99
        (em-li32 3 ev) (em-call sigevf)
        (em #x3860002A) (em #x7FC803A6) (em #x4E800020))) ; li r3, 42; mtlr r30; blr
    ;; Main at 02006200h (prio 16):
    ;;   OSLockMutex(mtx) [must block while worker sleeps!]; *out_seen = *flag; OSUnlockMutex(mtx);
    ;;   *out_to = OSWaitEventWithTimeout(ev, 100) [times out -> 0 while worker sleeps 300!];
    ;;   *out_ev = OSWaitEvent(ev) [blocks until worker signals -> 1, *flag2==99!];
    ;;   *out_to0 = OSWaitEventWithTimeout(ev, 0) [immediate -> 0!];
    ;;   *out_rnd = OSWaitRendezvousWithTimeout(rnd, 7, 200) [times out -> 0!];
    ;;   OSJoinThread(wthr, wres); OSExitThread(0).
    (let ((p #x02006200))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 mtx) (em-call lockf)
        (em-li32 6 flag) (em #x80A60000) ; lwz r5, 0(r6)
        (em-li32 6 out-seen) (em #x90A60000)
        (em-li32 3 mtx) (em-call unlkf)
        ;; OSWaitEventWithTimeout(ev, 1600 ns = ~99 ticks < 300-tick worker sleep): r3=ev, r5:r6 = 0:1600
        (em-li32 3 ev) (em #x38A00000) (em-li32 6 1600) (em-call waittf)
        (em-li32 6 out-to) (em #x90660000)
        ;; OSWaitEvent(ev): must wait for sleeping worker to signal!
        (em-li32 3 ev) (em-call waitev)
        (em-li32 6 out-ev) (em #x90660000)
        ;; OSWaitEventWithTimeout(ev, 0): immediate timeout -> 0
        (em-li32 3 ev) (em #x38A00000) (em #x38C00000) (em-call waittf)
        (em-li32 6 out-to0) (em #x90660000)
        ;; OSWaitRendezvousWithTimeout(rnd, 7, 1000000 ns = 62156 ticks): r3=rnd, r4=7, r5:r6=0:1000000 -> 0
        (em-li32 3 rnd) (em #x38800007) (em #x38A00000) (em-li32 6 1000000) (em-call waitrf)
        (em-li32 6 out-rnd) (em #x90660000)
        ;; OSJoinThread(wthr, wres)
        (em-li32 3 wthr) (em-li32 4 wres) (em-call joinf)
        ;; OSExitThread(0)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02006000
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 10
          (aref (ppu-gpr (cur-cpu)) 10) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02006200 (ppu-npc (cur-cpu)) #x02006200)
    (setq *wiiu-stop* 0 *frame-done* 0 *insn-limit* 50000 *frame-limit* 0)
    (cafe-sched-switch (cur-cpu))
    (wiiu-run)
    (chk "sleep-mtx-no-steal" (wiiu-read32 out-seen) 2)
    (chk "sleep-ev-timeout" (wiiu-read32 out-to) 0)
    (chk "sleep-ev-signalled" (wiiu-read32 out-ev) 1)
    (chk "sleep-ev-flag2" (wiiu-read32 flag2) 99)
    (chk "sleep-ev-to0" (wiiu-read32 out-to0) 0)
    (chk "sleep-rnd-timeout" (wiiu-read32 out-rnd) 0)
    (chk "sleep-join-res" (wiiu-read32 wres) 42)
    (let ((dt (- (ppu-timebase) tb0)))
      ;; 500 + 300 + 99 (event 1600 ns) + 62156 (rendez 1 ms) = ~63055 ticks
      (chk "sleep-ns-ticks-lo" (if (>= dt 62000) 1 0) 1)
      (chk "sleep-ns-ticks-hi" (if (< dt 100000) 1 0) 1)))

  ;; 1. Exact ns->ticks check on lone thread: OSWaitEventWithTimeout(ev, 1000000) = 62156 ticks,
  ;;    and OSWaitRendezvousWithTimeout(rnd, 7, 1000000) = 62156 ticks [WUT][DECAF].
  (wiiu-reset)
  (wiiu-boot)
  (let ((ev #x10308000)
        (rnd #x10308040)
        (out-ev #x10308080)
        (out-rnd #x10308084)
        (waittf (cafe-thunk-addr +cafe-os-wait-event-timeout+))
        (waitrf (cafe-thunk-addr +cafe-os-wait-rendezvous-timeout+))
        (exitf (cafe-thunk-addr +cafe-os-exit-thread+))
        (tb0 (ppu-timebase)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) ev
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-init-event+)
    (wiiu-write32 rnd 0) (wiiu-write32 (+ rnd 4) 0) (wiiu-write32 (+ rnd 8) 0)
    (let ((p #x02006600))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 ev) (em #x38A00000) (em-li32 6 1000000) (em-call waittf)
        (em-li32 6 out-ev) (em #x90660000)
        (em-li32 3 rnd) (em #x38800007) (em #x38A00000) (em-li32 6 1000000) (em-call waitrf)
        (em-li32 6 out-rnd) (em #x90660000)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    (setf (ppu-pc (cur-cpu)) #x02006600 (ppu-npc (cur-cpu)) #x02006600)
    (setq *wiiu-stop* 0 *frame-done* 0 *insn-limit* 50000 *frame-limit* 0)
    (wiiu-run)
    (let ((dt (- (ppu-timebase) tb0)))
      (chk "ns-to-ticks-ev-ret" (wiiu-read32 out-ev) 0)
      (chk "ns-to-ticks-rnd-ret" (wiiu-read32 out-rnd) 0)
      ;; 2 * 62156 = 124312 ticks (+ small program overhead < 5000 ticks)
      (chk "ns-to-ticks-2ms-lo" (if (>= dt 124312) 1 0) 1)
      (chk "ns-to-ticks-2ms-hi" (if (< dt 130000) 1 0) 1)))

  ;; 2. Exiting thread holding a mutex unlocks it so a contending waiter wakes and acquires it [DECAF].
  (wiiu-reset)
  (wiiu-boot)
  (let ((mtx #x10308100)
        (wthr #x10308200)
        (wstk #x10309800)
        (wres #x10308140)
        (got #x10308144)
        (lockf (cafe-thunk-addr +cafe-os-lock-mutex+))
        (unlkf (cafe-thunk-addr +cafe-os-unlock-mutex+))
        (joinf (cafe-thunk-addr +cafe-os-join-thread+))
        (exitf (cafe-thunk-addr +cafe-os-exit-thread+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) mtx)
    (cafe-dispatch (cur-cpu) +cafe-os-init-mutex+)
    (wiiu-write32 got 0)
    ;; Worker: lock mtx, exit with code 55 WITHOUT unlocking
    (let ((p #x02006800))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 mtx) (em-call lockf)
        (em #x38600037) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    ;; Main: lock mtx (wakes when worker exits), write *got = 1, unlock mtx, join worker, exit 0
    (let ((p #x02006900))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 mtx) (em-call lockf)
        (em #x38A00001) (em-li32 6 got) (em #x90A60000)
        (em-li32 3 mtx) (em-call unlkf)
        (em-li32 3 wthr) (em-li32 4 wres) (em-call joinf)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02006800
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 10
          (aref (ppu-gpr (cur-cpu)) 10) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02006900 (ppu-npc (cur-cpu)) #x02006900)
    (setq *wiiu-stop* 0 *frame-done* 0 *insn-limit* 50000 *frame-limit* 0)
    (cafe-sched-switch (cur-cpu))
    (wiiu-run)
    (chk "exit-unlocks-mtx-got" (wiiu-read32 got) 1)
    (chk "exit-unlocks-mtx-join" (wiiu-read32 wres) 55)
    (chk "exit-unlocks-mtx-owner" (wiiu-read32 (+ mtx #x1C)) 0))

  ;; 3. OSCancelThread on a waiting thread terminates it (-1) so OSJoinThread returns [WUT][DECAF].
  (wiiu-reset)
  (wiiu-boot)
  (let ((ev #x10308A00)
        (wthr #x10308B00)
        (wstk #x1030A400)
        (wres #x10308A40)
        (jret #x10308A44)
        (waitev (cafe-thunk-addr +cafe-os-wait-event+))
        (cancelf (cafe-thunk-addr +cafe-os-cancel-thread+))
        (joinf (cafe-thunk-addr +cafe-os-join-thread+))
        (exitf (cafe-thunk-addr +cafe-os-exit-thread+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) ev
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-init-event+)
    (wiiu-write32 wres 0) (wiiu-write32 jret 0)
    ;; Worker (prio 10): blocks immediately on unsignalled ev
    (let ((p #x02006A00))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 ev) (em-call waitev)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    ;; Main (prio 16): cancels waiting worker, joins it, exits 0
    (let ((p #x02006B00))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 wthr) (em-call cancelf)
        (em-li32 3 wthr) (em-li32 4 wres) (em-call joinf)
        (em-li32 6 jret) (em #x90660000)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02006A00
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 10
          (aref (ppu-gpr (cur-cpu)) 10) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02006B00 (ppu-npc (cur-cpu)) #x02006B00)
    (setq *wiiu-stop* 0 *frame-done* 0 *insn-limit* 50000 *frame-limit* 0)
    (cafe-sched-switch (cur-cpu))
    (wiiu-run)
    (chk "cancel-waiting-join-ret" (wiiu-read32 jret) 1)
    (chk "cancel-waiting-exit-code" (wiiu-read32 wres) #xFFFFFFFF))

  ;; 4. Deadlock (all threads waiting with no deadline): stops cleanly (*wiiu-stop* = 3) and logs once.
  (wiiu-reset)
  (wiiu-boot)
  (let ((ev #x10308C00)
        (waitev (cafe-thunk-addr +cafe-os-wait-event+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) ev
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-init-event+)
    (let ((p #x02006C00))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 ev) (em-call waitev)))
    (setf (ppu-pc (cur-cpu)) #x02006C00 (ppu-npc (cur-cpu)) #x02006C00)
    (setq *wiiu-stop* 0 *frame-done* 0 *insn-limit* 50000 *frame-limit* 0)
    (wiiu-run)
    (chk "deadlock-stops" *wiiu-stop* 3)
    (chk "deadlock-logged" os.cafe::*cafe-deadlock-said* 1))

  ;; 5. Render waits on GX2WaitForVsync while worker waits on an event: must advance to VSync, not deadlock.
  (wiiu-reset)
  (wiiu-boot)
  (let ((ev #x10308D00)
        (wthr #x10308E00)
        (wstk #x1030A800)
        (rdone #x10308D40)
        (wdone #x10308D44)
        (wres #x10308D48)
        (vsyncf (cafe-thunk-addr +cafe-gx2-wait-vsync+))
        (waitev (cafe-thunk-addr +cafe-os-wait-event+))
        (sigevf (cafe-thunk-addr +cafe-os-signal-event+))
        (joinf (cafe-thunk-addr +cafe-os-join-thread+))
        (exitf (cafe-thunk-addr +cafe-os-exit-thread+)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) ev
          (aref (ppu-gpr (cur-cpu)) 4) 0
          (aref (ppu-gpr (cur-cpu)) 5) 1)
    (cafe-dispatch (cur-cpu) +cafe-os-init-event+)
    (wiiu-write32 rdone 0) (wiiu-write32 wdone 0) (wiiu-write32 wres 0)
    ;; Worker (prio 20, lower priority than main=16): waits on ev, sets wdone=1, exits 77
    (let ((p #x02006D00))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-li32 3 ev) (em-call waitev)
        (em #x38600001) (em-li32 6 wdone) (em #x90660000)
        (em #x3860004D) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    ;; Main (prio 16): waits on VSync, then signals ev, sets rdone=1, joins worker, exits 0
    (let ((p #x02006E00))
      (labels ((em (w) (wiiu-write32 p w) (setq p (+ p 4)))
               (em-li32 (r v)
                 (em (logior #x3C000000 (ash r 21) (ldb (byte 16 16) v)))
                 (em (logior #x60000000 (ash r 21) (ash r 16) (ldb (byte 16 0) v))))
               (em-call (fn)
                 (em-li32 12 fn) (em #x7D8903A6) (em #x4E800421)))
        (em-call vsyncf)
        (em-li32 3 ev) (em-call sigevf)
        (em #x38600001) (em-li32 6 rdone) (em #x90660000)
        (em-li32 3 wthr) (em-li32 4 wres) (em-call joinf)
        (em #x38600000) (em-li32 12 exitf) (em #x7D8903A6) (em #x4E800420)))
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr
          (aref (ppu-gpr (cur-cpu)) 4) #x02006D00
          (aref (ppu-gpr (cur-cpu)) 5) 0
          (aref (ppu-gpr (cur-cpu)) 6) 0
          (aref (ppu-gpr (cur-cpu)) 7) wstk
          (aref (ppu-gpr (cur-cpu)) 8) #x1000
          (aref (ppu-gpr (cur-cpu)) 9) 20
          (aref (ppu-gpr (cur-cpu)) 10) 2)
    (cafe-dispatch (cur-cpu) +cafe-os-create-thread+)
    (setf (aref (ppu-gpr (cur-cpu)) 3) wthr)
    (cafe-dispatch (cur-cpu) +cafe-os-resume-thread+)
    (setf (ppu-pc (cur-cpu)) #x02006E00 (ppu-npc (cur-cpu)) #x02006E00)
    (setq *wiiu-stop* 0 *insn-limit* 50000 *frame-limit* 0)
    ;; Run up to 3 frames so VSync fires across frame boundary and both threads finish
    (dotimes (f 3)
      (when (= *wiiu-stop* 0)
        (setq *frame-done* 0)
        (wiiu-run)))
    (chk "vsync-ev-no-deadlock" *wiiu-stop* 2)
    (chk "vsync-ev-render-done" (wiiu-read32 rdone) 1)
    (chk "vsync-ev-worker-done" (wiiu-read32 wdone) 1)
    (chk "vsync-ev-worker-res" (wiiu-read32 wres) 77)
    (chk "vsync-ev-deadlock-zero" os.cafe::*cafe-deadlock-said* 0))

  (format t "wiiu_dev: ~D failures~%" *fail*))

(run-dev-tests)
