;;;; starlet_lle_batch59.lisp - Wii LLE Batch 59: Starlet ARM926EJ-S SWPB / halfword /
;;;; signed-load / MSR+MRS round-trip, Starlet SDHC1 CMD8+SDMA via MMIO,
;;;; /dev/di DVDLowOpenPartition IOCTLV wrap guards, and /dev/net/{ip/top,ssl,kd/time}
;;;; offline lifecycles + u32-wrap guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet ARM926EJ-S SWPB, STRH, LDRH, LDRSB, LDRSH, MSR CPSR_f, and MRS CPSR.
;; UNVERIFIED against live Starlet ARM926EJ-S cycle timing.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
(starlet-phys-write32 #x0D400600 #x80F51234)
(starlet-phys-write32 #xFFFF0000 #xE1402091) ; SWPB  R2, R1, [R0]
(starlet-phys-write32 #xFFFF0004 #xE1C030B4) ; STRH  R3, [R0, #4]
(starlet-phys-write32 #xFFFF0008 #xE1D040B4) ; LDRH  R4, [R0, #4]
(starlet-phys-write32 #xFFFF000C #xE1D050D2) ; LDRSB R5, [R0, #2]
(starlet-phys-write32 #xFFFF0010 #xE1D060F2) ; LDRSH R6, [R0, #2]
(starlet-phys-write32 #xFFFF0014 #xE328F20A) ; MSR   CPSR_f, #0xA0000000
(starlet-phys-write32 #xFFFF0018 #xE10F7000) ; MRS   R7, CPSR
(starlet-phys-write32 #xFFFF001C #xEAFFFFFE) ; B .
(setf (arm-cpsr *starlet*) #xDF
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 0) #x0D400600
      (aref (arm-r *starlet*) 1) #x000000A5
      (aref (arm-r *starlet*) 3) #x0000BEEF)
(starlet-step 7)
(format t "swpb-half: r2 ~X m0 ~X r4 ~X r5 ~X r6 ~X r7 ~X~%"
        (aref (arm-r *starlet*) 2)
        (starlet-phys-read8 #x0D400600)
        (aref (arm-r *starlet*) 4)
        (aref (arm-r *starlet*) 5)
        (aref (arm-r *starlet*) 6)
        (aref (arm-r *starlet*) 7))

;; 2. Starlet ARM926EJ-S executing Hollywood SDHC1 (0D080000h) CMD8/R7 echo +
;;    SDMA block write (sector 0) and read-back into Starlet SRAM, then W1C clear.
;; UNVERIFIED against live Starlet SDHC1 hardware timing.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
;; Seed source pattern in SRAM 0D400800h (512 bytes) and clear dest 0D400A00h.
(dotimes (i 512)
  (starlet-phys-write8 (+ #x0D400800 i) (logand (+ #x31 i) #xFF))
  (starlet-phys-write8 (+ #x0D400A00 i) 0))
;; Program SDHC1 via Starlet ARM instructions:
;;   R0 = 0D080000h (SDHC1_BASE)
;;   INT_STATUS_EN (0x34) = 0x03 (CMD_COMPLETE | TRANSFER_COMPLETE)
;;   BLKSIZE_CNT   (0x04) = 0x00010200 (1 block, 512 bytes)
;;   ARG           (0x08) = 0x000001AA (CMD8 check pattern)
;;   CMD           (0x0C) = 0x08000000 (CMD8, no data) -> RESP0 (0x10) echoes 0x1AA
;;   ARG           (0x08) = 0x00000000 (sector 0)
;;   SYSADDR       (0x00) = 0x0D400800
;;   CMD           (0x0C) = 0x18200001 (CMD24 write, DATA_PRESENT | DMA_EN)
;;   SYSADDR       (0x00) = 0x0D400A00
;;   CMD           (0x0C) = 0x11200011 (CMD17 read, DATA_PRESENT | DIR_READ | DMA_EN)
(starlet-phys-write32 #xFFFF0000 #xE5801034) ; STR R1, [R0, #0x34]
(starlet-phys-write32 #xFFFF0004 #xE5802004) ; STR R2, [R0, #0x04]
(starlet-phys-write32 #xFFFF0008 #xE5803008) ; STR R3, [R0, #0x08]
(starlet-phys-write32 #xFFFF000C #xE580400C) ; STR R4, [R0, #0x0C] (CMD8)
(starlet-phys-write32 #xFFFF0010 #xE590A010) ; LDR R10, [R0, #0x10] (RESP0)
(starlet-phys-write32 #xFFFF0014 #xE5805008) ; STR R5, [R0, #0x08] (arg=0)
(starlet-phys-write32 #xFFFF0018 #xE5806000) ; STR R6, [R0, #0x00] (src)
(starlet-phys-write32 #xFFFF001C #xE580700C) ; STR R7, [R0, #0x0C] (CMD24)
(starlet-phys-write32 #xFFFF0020 #xE5808000) ; STR R8, [R0, #0x00] (dst)
(starlet-phys-write32 #xFFFF0024 #xE580900C) ; STR R9, [R0, #0x0C] (CMD17)
(starlet-phys-write32 #xFFFF0028 #xE590B030) ; LDR R11, [R0, #0x30] (INT_STATUS)
(starlet-phys-write32 #xFFFF002C #xE5801030) ; STR R1, [R0, #0x30] (W1C)
(starlet-phys-write32 #xFFFF0030 #xE590C030) ; LDR R12, [R0, #0x30] (INT_STATUS after W1C)
(starlet-phys-write32 #xFFFF0034 #xEAFFFFFE) ; B .
(setf (arm-cpsr *starlet*) #xDF
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 0) #x0D080000
      (aref (arm-r *starlet*) 1) #x00000003
      (aref (arm-r *starlet*) 2) #x00010200
      (aref (arm-r *starlet*) 3) #x000001AA
      (aref (arm-r *starlet*) 4) #x08000000
      (aref (arm-r *starlet*) 5) #x00000000
      (aref (arm-r *starlet*) 6) #x0D400800
      (aref (arm-r *starlet*) 7) #x18200001
      (aref (arm-r *starlet*) 8) #x0D400A00
      (aref (arm-r *starlet*) 9) #x11200011)
(starlet-step 13)
(let ((bad 0))
  (dotimes (i 512)
    (when (/= (starlet-phys-read8 (+ #x0D400A00 i)) (logand (+ #x31 i) #xFF))
      (setq bad (+ bad 1))))
  (format t "sdhc1-dma: r7 ~X st ~X clr ~X bad ~D~%"
          (aref (arm-r *starlet*) 10)
          (aref (arm-r *starlet*) 11)
          (aref (arm-r *starlet*) 12)
          bad))

;; 3. /dev/di DVDLowOpenPartition (#x8B) IOCTLV u32-wrap guards (Batch 59 fix).
;; UNVERIFIED exact hardware error code for u32-wrapping /dev/di IOCTLV outputs.
(gc-reset)
(let ((vec #x10040000)
      (in0 #x10040100)
      (out0 #x10040200))
  (sys.gc::gc-write32 in0 0)
  (sys.gc::gc-write32 (+ in0 4) #x10000)
  (sys.gc::gc-write32 vec in0)
  (sys.gc::gc-write32 (+ vec 4) 8)
  ;; out0 wraps past 32-bit boundary when *wii-part-tmd-size* > 0.
  (sys.gc::gc-write32 (+ vec 8) #xFFFFFFFC)
  (sys.gc::gc-write32 (+ vec 12) 16)
  (setq sys.gc::*wii-part-tmd-size* 16)
  (let ((r-wrap0 (sys.gc::ios-handle-di-ioctlv #x8B 1 1 vec)))
    ;; Valid out0 + wrapping out1 (FFFFFFFDh, len 4).
    (sys.gc::gc-write32 (+ vec 8) out0)
    (sys.gc::gc-write32 (+ vec 12) 16)
    (sys.gc::gc-write32 (+ vec 16) #xFFFFFFFD)
    (sys.gc::gc-write32 (+ vec 20) 4)
    (let ((r-wrap1 (sys.gc::ios-handle-di-ioctlv #x8B 1 2 vec)))
      (format t "di-open-wrap: out0 ~X out1 ~X~%" r-wrap0 r-wrap1))))

;; 4. /dev/net/ip/top offline socket lifecycle + u32-wrap guard.
(gc-reset)
(let ((in0 #x10040300)
      (out0 #x10040340))
  (let ((r-st (sys.gc::ios-so-ioctl #x0F 0 0 0 0)))
    (sys.gc::gc-write32 in0 2) ; AF_INET
    (sys.gc::gc-write32 (+ in0 4) 1) ; SOCK_STREAM
    (sys.gc::gc-write32 (+ in0 8) 0)
    (let ((fd (sys.gc::ios-so-ioctl #x0E in0 12 0 0)))
      ;; SO_BIND port 0x1F90 (8080)
      (sys.gc::gc-write32 in0 fd)
      (sys.gc::gc-write32 (+ in0 4) 0)
      (sys.gc::gc-write8 (+ in0 10) #x1F)
      (sys.gc::gc-write8 (+ in0 11) #x90)
      (let ((r-bind (sys.gc::ios-so-ioctl #x02 in0 12 0 0)))
        ;; SO_FCNTL F_SETFL / F_GETFL
        (sys.gc::gc-write32 (+ in0 4) 4)
        (sys.gc::gc-write32 (+ in0 8) #x00000004)
        (sys.gc::ios-so-ioctl #x05 in0 12 0 0)
        (sys.gc::gc-write32 (+ in0 4) 3)
        (let ((fl (sys.gc::ios-so-ioctl #x05 in0 12 0 0))
              (r-sn (sys.gc::ios-so-ioctl #x07 in0 4 out0 8))
              (port (logior (ash (sys.gc::gc-read8 (+ out0 2)) 8)
                            (sys.gc::gc-read8 (+ out0 3)))))
          ;; SO_SETRESOLVER / SO_GETRESOLVER + wrap guard
          (sys.gc::gc-write32 in0 #x01020304)
          (sys.gc::gc-write32 (+ in0 4) #x08080808)
          (sys.gc::ios-so-ioctl #x12 in0 8 0 0)
          (let ((r-dns (sys.gc::ios-so-ioctl #x11 0 0 out0 8))
                (dns1 (sys.gc::gc-read32 out0))
                (r-dns-wrap (sys.gc::ios-so-ioctl #x11 0 0 #xFFFFFFFC 8)))
            (sys.gc::gc-write32 in0 fd)
            (let ((r-cl (sys.gc::ios-so-ioctl #x03 in0 4 0 0))
                  (r-cl2 (sys.gc::ios-so-ioctl #x03 in0 4 0 0)))
              (format t "net-so: st ~D fd ~D bind ~D fl ~X sn ~D/~X dns ~D/~X/~X cl ~D/~X~%"
                      r-st fd r-bind fl r-sn port r-dns dns1 r-dns-wrap r-cl r-cl2))))))))

;; 5. /dev/net/ssl offline context lifecycle + u32-wrap guard.
(gc-reset)
(let ((vec #x10040400)
      (res #x10040440)
      (arg #x10040450))
  (sys.gc::gc-write32 vec res)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (sys.gc::gc-write32 (+ vec 8) arg)
  (sys.gc::gc-write32 (+ vec 12) 4)
  (sys.gc::gc-write32 arg 0)
  (sys.gc::ios-ssl-ioctlv #x01 1 1 vec) ; SSL_NEW
  (let ((ctx (sys.gc::gc-read32 res)))
    (sys.gc::gc-write32 arg ctx)
    (sys.gc::ios-ssl-ioctlv #x03 1 1 vec) ; SSL_DOHANDSHAKE -> SSL_ERR_FAILED
    (let ((hs (sys.gc::gc-read32 res)))
      (sys.gc::ios-ssl-ioctlv #x0A 1 1 vec) ; SSL_SETROOTCA -> 0
      (let ((ca (sys.gc::gc-read32 res)))
        (sys.gc::ios-ssl-ioctlv #x06 1 1 vec) ; SSL_SHUTDOWN -> 0
        (let ((sd1 (sys.gc::gc-read32 res)))
          (sys.gc::ios-ssl-ioctlv #x06 1 1 vec) ; SSL_SHUTDOWN again -> SSL_ERR_ID
          (let ((sd2 (sys.gc::gc-read32 res)))
            ;; Wrap guard on res-pa.
            (sys.gc::gc-write32 vec #xFFFFFFFE)
            (let ((wrp (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)))
              (format t "net-ssl: ctx ~D hs ~X ca ~D sd ~D/~X wrp ~X~%"
                      ctx hs ca sd1 sd2 wrp))))))))

;; 6. /dev/net/kd/time round-trip + u32-wrap guard.
(gc-reset)
(let ((in0 #x10040500)
      (out0 #x10040540))
  (sys.gc::gc-write32 in0 #x33445566)
  (let ((r-sr (sys.gc::ios-kd-time-ioctl #x17 in0 4 out0 4))
        (r-gt (sys.gc::ios-kd-time-ioctl #x15 0 0 out0 12))
        (rtc (sys.gc::gc-read32 (+ out0 8))))
    (sys.gc::gc-write32 in0 #x00000001)
    (sys.gc::gc-write32 (+ in0 4) #xFFFF8000)
    (let ((r-so (sys.gc::ios-kd-time-ioctl #x18 in0 8 out0 4))
          (r-go (sys.gc::ios-kd-time-ioctl #x14 0 0 out0 12))
          (off-hi (sys.gc::gc-read32 (+ out0 4)))
          (off-lo (sys.gc::gc-read32 (+ out0 8)))
          (r-en (sys.gc::ios-kd-time-ioctl #x19 0 0 out0 8))
          (en (sys.gc::gc-read32 (+ out0 4)))
          (r-wrp (sys.gc::ios-kd-time-ioctl #x14 0 0 #xFFFFFFF8 12)))
      (format t "net-kd-time: sr ~D gt ~D/~X so ~D go ~D/~X/~X en ~D/~D wrp ~X~%"
              r-sr r-gt rtc r-so r-go off-hi off-lo r-en en r-wrp))))

(format t "err: unmapped ~D unknown ~D~%" *starlet-unmapped* sys.gc::*io-unknown-count*)
