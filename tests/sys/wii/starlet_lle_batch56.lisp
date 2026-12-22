;;;; starlet_lle_batch56.lisp - Wii LLE Batch 56: Starlet ARM926EJ-S execution via
;;;; starlet-step with MMU L1 section translation + SWI vectoring, full bidirectional
;;;; PPC<->Starlet IPC LLE doorbell round-trip, /dev/stm/eventhook wrapping-pointer
;;;; guard on deferred reply delivery, and /dev/es content lifecycle + bounds checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet ARM926EJ-S real execution via starlet-step with MMU L1 sections + SWI vectoring.
;; UNVERIFIED against live Starlet ARM926EJ-S pipeline/exception timing.
(gc-reset)
(starlet-reset)
;; Disable boot0 ROM and select low SRAM bank (SRNPROT bit 5 = 1) for FFFF0000h mirror.
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
;; Program vectors and code in SRAM bank 0 via FFFF0000h mirror (LE mode).
(starlet-phys-write32 #xFFFF0000 #xEA000006) ; B 0xFFFF0020
(starlet-phys-write32 #xFFFF0008 #xEAFFFFFE) ; SWI vector: B .
(starlet-phys-write32 #xFFFF0020 #xE3A00202) ; MOV R0, #0x20000000
(starlet-phys-write32 #xFFFF0024 #xE5901000) ; LDR R1, [R0]
(starlet-phys-write32 #xFFFF0028 #xE2811011) ; ADD R1, R1, #0x11
(starlet-phys-write32 #xFFFF002C #xE5801004) ; STR R1, [R0, #4]
(starlet-phys-write32 #xFFFF0030 #xEF000000) ; SWI #0
;; Seed MEM2 word in little-endian order for Starlet LE read.
(starlet-phys-write32 #x10000000 #xCAFE0000)
;; Build little-endian L1 translation table at TTBR0 = 0D410000h (SRAM high bank).
;; Section 0x200 (VA 20000000h) -> PA 10000000h, AP=11 (RW), dom=0, type=2.
;; Section 0xFFF (VA FFF00000h) -> PA FFF00000h, AP=11 (RW), dom=0, type=2.
(arm-bus-write32 #x0D410800 #x10000C02)
(arm-bus-write32 #x0D413FFC #xFFF00C02)
(setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #x0D410000
      (aref (arm-cp15 *starlet*) +cp15-dacr+) 1
      (aref (arm-cp15 *starlet*) +cp15-control+) #x2001
      (arm-cpsr *starlet*) #x1F
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004)
(starlet-tlb-flush)
(starlet-step 6)
(format t "exec-mmu: pc ~X r0 ~X r1 ~X mem ~X cpsr ~X faults ~D insns ~D~%"
        (arm-pc *starlet*)
        (aref (arm-r *starlet*) 0)
        (aref (arm-r *starlet*) 1)
        (starlet-phys-read32 #x10000004)
        (arm-cpsr *starlet*)
        *starlet-mmu-faults*
        *starlet-insns*)

;; 2. Full bidirectional Broadway <-> Starlet IPC LLE doorbell round-trip.
;; UNVERIFIED against live Hollywood IPC IRQ edge/level timing.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80000C #x30)
(sys.gc::hw-write32 #x004 #x30)
;; Broadway submits request via X1.
(sys.gc::hw-write32 #x000 #x10026000)
(sys.gc::hw-write32 #x004 #x31)
(starlet-update-irqs)
(let ((a-flag1 (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0))
      (a-line1 (arm-irq-line *starlet*))
      (hle-reqs sys.gc::*ipc-requests*)
      (msg1 (starlet-mmio-read32 #x0D800000)))
  ;; Starlet acknowledges (W1C X1, W1S Y1|Y2) and clears ARM IPC flag.
  (starlet-mmio-write32 #x0D800008 #x10026000)
  (starlet-mmio-write32 #x0D80000C #x37)
  (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
  (let ((ac1 (logand (starlet-mmio-read32 #x0D80000C) #x0F))
        (p-flag1 (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-ipc+) 0) 1 0))
        (a-clr1 (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0))
        (msg2 (sys.gc::hw-read32 #x008)))
    ;; Broadway clears Y1|Y2, sets X2, and clears PPC IPC flag.
    (sys.gc::hw-write32 #x004 #x3E)
    (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+)
    (let ((pc2 (logand (sys.gc::hw-read32 #x004) #x0F))
          (a-flag2 (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0))
          (p-clr2 (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-ipc+) 0) 1 0)))
      ;; Starlet clears X2 and ARM IPC flag -> idle.
      (starlet-mmio-write32 #x0D80000C #x38)
      (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
      (format t "ipc-lle: a1 ~D/~D hle ~D msg ~X/~X ac ~X p1 ~D/~D pc2 ~X a2 ~D/~D idle ~X/~D/~D~%"
              a-flag1 a-line1 hle-reqs msg1 msg2 ac1 p-flag1 a-clr1 pc2 a-flag2 p-clr2
              (logand (starlet-mmio-read32 #x0D80000C) #x0F)
              (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-ipc+) 0) 1 0)
              (arm-irq-line *starlet*)))))

;; 3. /dev/stm/eventhook deferred reply wrapping-pointer guard (ipc-range-ok).
;; UNVERIFIED against live IOS error codes for wrapping eventhook output pointers.
(gc-reset)
(starlet-reset)
(let ((fd-eh  (sys.gc::ios-alloc-fd 9 0 0))
      (fd-stm (sys.gc::ios-alloc-fd 2 0 0))
      (eh-req #x10027000)
      (rl-req #x10027040))
  (sys.gc::gc-write32 eh-req 6)
  (sys.gc::gc-write32 (+ eh-req 8) fd-eh)
  (sys.gc::gc-write32 (+ eh-req 12) #x1000)
  (sys.gc::gc-write32 (+ eh-req 24) #x10027080)
  (sys.gc::gc-write32 (+ eh-req 28) 4)
  (sys.gc::gc-write32 rl-req 6)
  (sys.gc::gc-write32 (+ rl-req 8) fd-stm)
  (sys.gc::gc-write32 (+ rl-req 12) #x3002)
  (sys.gc::hw-write32 #x000 eh-req)
  (sys.gc::hw-write32 #x004 1)
  (let ((pend1 sys.gc::*stm-eh-pending*))
    ;; Mutate pending IPC packet out-pa to a u32-wrapping address before RELEASE_EH
    (sys.gc::gc-write32 (+ eh-req 24) #xFFFFFFFE)
    (sys.gc::hw-write32 #x000 rl-req)
    (sys.gc::hw-write32 #x004 1)
    (let ((pend2 sys.gc::*stm-eh-pending*)
          (qcnt1 sys.gc::*ipc-reply-count*)
          (msg1  (sys.gc::hw-read32 #x008)))
      (sys.gc::hw-write32 #x004 4)
      (let ((msg2  (sys.gc::hw-read32 #x008))
            (ehres (sys.gc::gc-read32 (+ eh-req 4)))
            (qcnt2 sys.gc::*ipc-reply-count*))
        (format t "stm-eh: p ~D/~D q ~D/~D msg ~X/~X res ~D~%"
                pend1 pend2 qcnt1 qcnt2 msg1 msg2 ehres)))))

;; 4. /dev/es content lifecycle, seek bounds, metadata, and wrap guards.
;; UNVERIFIED against live IOS /dev/es error codes for wrapping pointers.
(gc-reset)
(starlet-reset)
(let ((vec  #x10028000)
      (in0  #x10028100)
      (out0 #x10028200))
  ;; ES_GETDEVICEID
  (sys.gc::gc-write32 vec out0)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (let ((r-dev (sys.gc::ios-es-ioctlv #x07 0 1 vec))
        (devid (sys.gc::gc-read32 out0)))
    ;; ES_GETDEVICEID wrap guard
    (sys.gc::gc-write32 vec #xFFFFFFFE)
    (sys.gc::gc-write32 (+ vec 4) 4)
    (let ((r-wrp (sys.gc::ios-es-ioctlv #x07 0 1 vec)))
      ;; ES_LAUNCHTITLE (00010001-41424344) + ES_GETSTOREDTMDSIZE
      (sys.gc::gc-write32 in0 #x00010001)
      (sys.gc::gc-write32 (+ in0 4) #x41424344)
      (sys.gc::gc-write32 vec in0)
      (sys.gc::gc-write32 (+ vec 4) 8)
      (let ((r-lt (sys.gc::ios-es-ioctlv #x08 1 0 vec)))
        (sys.gc::gc-write32 vec out0)
        (sys.gc::gc-write32 (+ vec 4) 4)
        (let ((r-tsz (sys.gc::ios-es-ioctlv #x2C 0 1 vec))
              (tsz   (sys.gc::gc-read32 out0)))
          ;; ES_GETTITLEDIR
          (sys.gc::gc-write32 vec out0)
          (sys.gc::gc-write32 (+ vec 4) 30)
          (let ((r-dir (sys.gc::ios-es-ioctlv #x1D 0 1 vec))
                (d0    (sys.gc::gc-read8 out0))
                (d7    (sys.gc::gc-read8 (+ out0 7))))
            ;; ES_OPENTITLECONTENT
            (sys.gc::gc-write32 in0 0)
            (sys.gc::gc-write32 vec in0)
            (sys.gc::gc-write32 (+ vec 4) 4)
            (let ((cfd (sys.gc::ios-es-ioctlv #x09 1 0 vec)))
              ;; ES_READCONTENT (4 bytes)
              (sys.gc::gc-write32 in0 cfd)
              (sys.gc::gc-write32 vec in0)
              (sys.gc::gc-write32 (+ vec 4) 4)
              (sys.gc::gc-write32 (+ vec 8) out0)
              (sys.gc::gc-write32 (+ vec 12) 4)
              (let ((rn (sys.gc::ios-es-ioctlv #x0A 1 1 vec))
                    (b0 (sys.gc::gc-read8 out0))
                    ;; ES_SEEKCONTENT SET=10, CUR=+5, END=-1, past-EOF=257
                    (s0 (sys.gc::es-seek-content cfd 10 0))
                    (s1 (sys.gc::es-seek-content cfd 5 1))
                    (s2 (sys.gc::es-seek-content cfd #xFFFFFFFF 2))
                    (s3 (sys.gc::es-seek-content cfd 257 0)))
                ;; ES_CLOSECONTENT + double-close
                (sys.gc::gc-write32 in0 cfd)
                (sys.gc::gc-write32 vec in0)
                (sys.gc::gc-write32 (+ vec 4) 4)
                (let ((c1 (sys.gc::ios-es-ioctlv #x0B 1 0 vec))
                      (c2 (sys.gc::ios-es-ioctlv #x0B 1 0 vec)))
                  (format t "ios-es: dev ~D/~X wrp ~X lt ~D tsz ~D/~D dir ~D/~X/~X cfd ~D rd ~D/~X sk ~D/~D/~D/~X cl ~D/~X~%"
                          r-dev devid r-wrp r-lt r-tsz tsz r-dir d0 d7
                          cfd rn b0 s0 s1 s2 s3 c1 c2))))))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
