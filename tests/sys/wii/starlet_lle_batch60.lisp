;;;; starlet_lle_batch60.lisp - Wii LLE Batch 60: Starlet boot0->SRAM lock & SRNPROT
;;;; bank switch, Starlet ARM926EJ-S EHCI/OHCI0 MMIO control loops, Hollywood
;;;; AES-128-CBC multi-block IV chaining via SRAM, and /dev/usb/ven, /dev/usb/hid,
;;;; /dev/net/ncd/manage, /dev/net/wd/command, /dev/sdio/slot0, /dev/usb/kbd
;;;; lifecycles + u32-wrap guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet boot0 ROM -> SRAM mirror lock transition (HW_BOOT0 bit 12 sticky-1)
;;    and HW_SRNPROT bit 5 low/high SRAM bank selection.
;; UNVERIFIED against live Hollywood boot0/SRAM banking hardware.
(gc-reset)
(starlet-reset)
(setf (aref *starlet-boot0* 0) #x42
      (aref *starlet-boot0* 1) #x30
      (aref *starlet-boot0* 2) #x4F
      (aref *starlet-boot0* 3) #x54)
(starlet-phys-write32 #x0D400000 #x1111AAAA)
(starlet-phys-write32 #x0D410000 #x2222BBBB)
(let ((rom-before (starlet-phys-read32 #xFFFF0000)))
  (starlet-phys-write32 #xFFFF0000 #x99999999)
  (let ((rom-after-wr (starlet-phys-read32 #xFFFF0000)))
    (starlet-mmio-write32 #x0D80018C #x1000)
    (starlet-mmio-write32 #x0D800060 0)
    (let ((hi-sram (starlet-phys-read32 #xFFFF0000)))
      ;; Attempt to clear sticky HW_BOOT0 bit 12.
      (starlet-mmio-write32 #x0D80018C 0)
      (let ((sticky (logand (starlet-mmio-read32 #x0D80018C) #x1000)))
        (starlet-mmio-write32 #x0D800060 #x20)
        (let ((lo-sram (starlet-phys-read32 #xFFFF0000)))
          (format t "boot0-lock: rom ~X ro ~X hi ~X sticky ~X lo ~X~%"
                  rom-before rom-after-wr hi-sram sticky lo-sram))))))

;; 2. Starlet ARM926EJ-S executing Hollywood USB EHCI (0D040000h) MMIO loop.
;; UNVERIFIED against live Hollywood EHCI timing.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
(setf (aref sys.gc::*hw-ehci-portsc* 0) #x0000102A)
(starlet-phys-write32 #xFFFF0000 #xE5904000) ; LDR R4, [R0, #0x00] (CAPLENGTH/HCIVERSION)
(starlet-phys-write32 #xFFFF0004 #xE5905004) ; LDR R5, [R0, #0x04] (HCSPARAMS)
(starlet-phys-write32 #xFFFF0008 #xE5906014) ; LDR R6, [R0, #0x14] (USBSTS halted)
(starlet-phys-write32 #xFFFF000C #xE5801010) ; STR R1, [R0, #0x10] (USBCMD RS=1)
(starlet-phys-write32 #xFFFF0010 #xE5907014) ; LDR R7, [R0, #0x14] (USBSTS running)
(starlet-phys-write32 #xFFFF0014 #xE5802054) ; STR R2, [R0, #0x54] (PORTSC0 W1C CSC|OCC)
(starlet-phys-write32 #xFFFF0018 #xE5908054) ; LDR R8, [R0, #0x54] (PORTSC0 keep PEC)
(starlet-phys-write32 #xFFFF001C #xE5803010) ; STR R3, [R0, #0x10] (HCRESET)
(starlet-phys-write32 #xFFFF0020 #xE5909010) ; LDR R9, [R0, #0x10] (USBCMD after reset)
(starlet-phys-write32 #xFFFF0024 #xE590A054) ; LDR R10, [R0, #0x54] (PORTSC0 after reset)
(starlet-phys-write32 #xFFFF0028 #xEAFFFFFE) ; B .
(setf (arm-cpsr *starlet*) #xDF
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 0) #x0D040000
      (aref (arm-r *starlet*) 1) #x00000001
      (aref (arm-r *starlet*) 2) #x00001022
      (aref (arm-r *starlet*) 3) #x00000002)
(starlet-step 10)
(format t "ehci-mmio: cap ~X hcs ~X hlt ~X run ~X ps ~X rst ~X/~X~%"
        (aref (arm-r *starlet*) 4)
        (aref (arm-r *starlet*) 5)
        (aref (arm-r *starlet*) 6)
        (aref (arm-r *starlet*) 7)
        (aref (arm-r *starlet*) 8)
        (aref (arm-r *starlet*) 9)
        (aref (arm-r *starlet*) 10))

;; 3. Starlet ARM926EJ-S executing Hollywood USB OHCI0 (0D050000h) MMIO loop.
;; UNVERIFIED against live Hollywood OHCI0 timing.
(gc-reset)
(starlet-reset)
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
(setf (aref sys.gc::*hw-ohci-rhport* 0) #x001F0101)
(starlet-phys-write32 #xFFFF0000 #xE5904000) ; LDR R4, [R0, #0x00] (HcRevision)
(starlet-phys-write32 #xFFFF0004 #xE5905048) ; LDR R5, [R0, #0x48] (HcRhDescriptorA)
(starlet-phys-write32 #xFFFF0008 #xE5801050) ; STR R1, [R0, #0x50] (DRWE W1S)
(starlet-phys-write32 #xFFFF000C #xE5906050) ; LDR R6, [R0, #0x50]
(starlet-phys-write32 #xFFFF0010 #xE5802050) ; STR R2, [R0, #0x50] (CRWE clears DRWE)
(starlet-phys-write32 #xFFFF0014 #xE5907050) ; LDR R7, [R0, #0x50]
(starlet-phys-write32 #xFFFF0018 #xE5803054) ; STR R3, [R0, #0x54] (W1C bits 20:17)
(starlet-phys-write32 #xFFFF001C #xE5908054) ; LDR R8, [R0, #0x54] (keep bit 16 CSC)
(starlet-phys-write32 #xFFFF0020 #xE5809008) ; STR R9, [R0, #0x08] (HCR)
(starlet-phys-write32 #xFFFF0024 #xE590A054) ; LDR R10, [R0, #0x54] (after HCR)
(starlet-phys-write32 #xFFFF0028 #xEAFFFFFE) ; B .
(setf (arm-cpsr *starlet*) #xDF
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 0) #x0D050000
      (aref (arm-r *starlet*) 1) #x00008000
      (aref (arm-r *starlet*) 2) #x80000000
      (aref (arm-r *starlet*) 3) #x001E0101
      (aref (arm-r *starlet*) 9) #x00000001)
(starlet-step 10)
(format t "ohci0-mmio: rev ~X rha ~X drwe ~X/~X ps ~X rst ~X~%"
        (aref (arm-r *starlet*) 4)
        (aref (arm-r *starlet*) 5)
        (aref (arm-r *starlet*) 6)
        (aref (arm-r *starlet*) 7)
        (aref (arm-r *starlet*) 8)
        (aref (arm-r *starlet*) 10))

;; 4. Hollywood AES-128-CBC multi-block IV chaining via Starlet SRAM (bit 26 = 0 then 1).
;; UNVERIFIED against live Hollywood AES hardware timing.
(gc-reset)
(starlet-reset)
(let ((src #x0D401000)
      (dst-one #x0D401100)
      (dst-chn #x0D401200)
      (dst-dec #x0D401300))
  (dotimes (i 32)
    (starlet-phys-write8 (+ src i) (logand (+ #x11 (* i 7)) #xFF)))
  ;; Load 128-bit key and IV into HW AES FIFOs.
  (starlet-mmio-write32 #x0D02000C #x00112233)
  (starlet-mmio-write32 #x0D02000C #x44556677)
  (starlet-mmio-write32 #x0D02000C #x8899AABB)
  (starlet-mmio-write32 #x0D02000C #xCCDDEEFF)
  (starlet-mmio-write32 #x0D020010 #x01020304)
  (starlet-mmio-write32 #x0D020010 #x05060708)
  (starlet-mmio-write32 #x0D020010 #x090A0B0C)
  (starlet-mmio-write32 #x0D020010 #x0D0E0F10)
  ;; Single-shot 2-block encrypt (blocks-1 = 1, bit31=EXEC, bit28=AES).
  (starlet-mmio-write32 #x0D020004 src)
  (starlet-mmio-write32 #x0D020008 dst-one)
  (starlet-mmio-write32 #x0D020000 #x90000001)
  ;; Chained 1-block + 1-block encrypt (bit26=0 then bit26=1, bit30=IRQ).
  (starlet-mmio-write32 #x0D020004 src)
  (starlet-mmio-write32 #x0D020008 dst-chn)
  (starlet-mmio-write32 #x0D020000 #x90000000)
  (starlet-mmio-write32 #x0D020000 #xD4000000)
  (let ((irq (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-aes+) 0) 1 0)))
    ;; Decrypt 2-block chained ciphertext (bit27=DECRYPT).
    (starlet-mmio-write32 #x0D020004 dst-chn)
    (starlet-mmio-write32 #x0D020008 dst-dec)
    (starlet-mmio-write32 #x0D020000 #x98000001)
    (let ((diff 0) (dec-bad 0))
      (dotimes (i 32)
        (when (/= (starlet-phys-read8 (+ dst-one i)) (starlet-phys-read8 (+ dst-chn i)))
          (setq diff (+ diff 1)))
        (when (/= (starlet-phys-read8 (+ src i)) (starlet-phys-read8 (+ dst-dec i)))
          (setq dec-bad (+ dec-bad 1))))
      (format t "aes-chain: diff ~D dec ~D irq ~D~%" diff dec-bad irq))))

;; 5. /dev/usb/ven & /dev/usb/hid USBv5 lifecycle + u32-wrap guards.
(gc-reset)
(let ((out0 #x10040100)
      (vec #x10040140))
  (sys.gc::ios-usbv5-on-open 0)
  (sys.gc::ios-usbv5-on-open 1)
  (sys.gc::ios-usbv5-ioctl 0 #x00 out0 4)
  (let ((ver (sys.gc::gc-read32 out0))
        (dc0 (sys.gc::ios-usbv5-ioctl 0 #x01 out0 16))
        (dc1 (sys.gc::ios-usbv5-ioctl 0 #x01 out0 16))
        (dc-hid (sys.gc::ios-usbv5-ioctl 1 #x01 out0 16)))
    (sys.gc::ios-usbv5-on-open 0)
    (let ((dc-re (sys.gc::ios-usbv5-ioctl 0 #x01 out0 16))
          (wrp (sys.gc::ios-usbv5-ioctl 0 #x03 #xFFFFFFFC 16)))
      (sys.gc::gc-write32 out0 0)
      (sys.gc::gc-write32 vec out0)
      (sys.gc::gc-write32 (+ vec 4) 4)
      (let ((iv (sys.gc::ios-usbv5-ioctlv #x00 0 1 vec))
            (iv-ver (sys.gc::gc-read32 out0))
            (ctrl (sys.gc::ios-usbv5-ioctlv #x12 0 0 0)))
        (format t "usbv5: ver ~X dc ~D/~X/~D/~D wrp ~X iv ~D/~X ctrl ~X~%"
                ver dc0 dc1 dc-hid dc-re wrp iv iv-ver ctrl)))))

;; 6. /dev/net/ncd/manage & /dev/net/wd/command round-trip + u32-wrap guards.
(gc-reset)
(let ((vec #x10040200)
      (in0 #x10040240)
      (out0 #x10040280))
  (sys.gc::gc-write32 vec out0)
  (sys.gc::gc-write32 (+ vec 4) 4)
  (let ((lk (sys.gc::ios-ncd-ioctlv #x01 0 1 vec))
        (lkv (sys.gc::gc-read32 out0)))
    (sys.gc::gc-write32 in0 #x12345678)
    (sys.gc::gc-write32 vec in0)
    (sys.gc::gc-write32 (+ vec 4) 4)
    (sys.gc::ios-ncd-ioctlv #x04 1 0 vec)
    (sys.gc::gc-write32 out0 0)
    (sys.gc::gc-write32 vec out0)
    (sys.gc::gc-write32 (+ vec 4) 4)
    (sys.gc::ios-ncd-ioctlv #x03 0 1 vec)
    (let ((cfg (sys.gc::gc-read32 out0)))
      (sys.gc::gc-write32 (+ vec 4) 6)
      (sys.gc::ios-ncd-ioctlv #x06 0 1 vec)
      (let ((mac (logior (ash (sys.gc::gc-read8 (+ out0 1)) 8)
                         (sys.gc::gc-read8 (+ out0 2)))))
        (sys.gc::gc-write32 (+ vec 4) 4)
        (sys.gc::ios-ncd-ioctlv #x02 0 1 vec)
        (let ((ulv (sys.gc::gc-read32 out0)))
          (sys.gc::gc-write32 vec #xFFFFFFFD)
          (let ((ncd-wrp (sys.gc::ios-ncd-ioctlv #x01 0 1 vec)))
            (sys.gc::gc-write32 in0 #x00010006)
            (let ((w-sc (sys.gc::ios-wd-ioctl #x1005 in0 4 0 0)))
              (sys.gc::ios-wd-ioctl #x1001 0 0 out0 4)
              (let ((w-mode (sys.gc::gc-read32 out0)))
                (sys.gc::ios-wd-ioctl #x100F 0 0 out0 4)
                (let ((w-ch (sys.gc::gc-read32 out0)))
                  (sys.gc::ios-wd-ioctl #x100E 0 0 out0 #x90)
                  (let ((w-cc (logior (ash (sys.gc::gc-read8 (+ out0 6)) 8)
                                      (sys.gc::gc-read8 (+ out0 7))))
                        (w-msk (logior (ash (sys.gc::gc-read8 (+ out0 8)) 8)
                                       (sys.gc::gc-read8 (+ out0 9))))
                        (w-wrp (sys.gc::ios-wd-ioctl #x100E 0 0 #xFFFFFFF8 #x90)))
                    (format t "net-ncd-wd: ncd ~D/~D/~X/~X/~D/~X wd ~D/~X/~D/~X/~X/~X~%"
                            lk lkv cfg mac ulv ncd-wrp
                            w-sc w-mode w-ch w-cc w-msk w-wrp)))))))))))

;; 7. /dev/sdio/slot0 & /dev/usb/kbd round-trip + u32-wrap guards.
(gc-reset)
(let ((in0 #x10040300)
      (out0 #x10040340))
  (sys.gc::gc-write32 in0 #x26)
  (sys.gc::gc-write32 (+ in0 12) 1)
  (sys.gc::gc-write32 (+ in0 16) #xFF)
  (sys.gc::ios-sdio-ioctl #x01 in0 20 0 0)
  (sys.gc::gc-write32 in0 #x24)
  (sys.gc::gc-write32 (+ in0 12) 4)
  (sys.gc::ios-sdio-ioctl #x02 in0 16 out0 4)
  (let ((ps (sys.gc::gc-read32 out0)))
    (sys.gc::gc-write32 in0 #x2C)
    (sys.gc::gc-write32 (+ in0 12) 2)
    (sys.gc::ios-sdio-ioctl #x02 in0 16 out0 4)
    (let ((clk (sys.gc::gc-read32 out0)))
      (sys.gc::ios-sdio-ioctl #x0B 0 0 out0 4)
      (let ((st (sys.gc::gc-read32 out0))
            (sc (sys.gc::ios-sdio-ioctl #x07 0 0 0 0))
            (s-wrp (sys.gc::ios-sdio-ioctl #x01 #xFFFFFFF0 20 0 0))
            (k-push (sys.gc::ios-kbd-push-event 2 1 #x04 #x05))
            (k-rd (sys.gc::ios-kbd-read out0 16))
            (k-ty (sys.gc::gc-read32 out0))
            (k-mod (sys.gc::gc-read8 (+ out0 8)))
            (k-k0 (sys.gc::gc-read8 (+ out0 10)))
            (k-k1 (sys.gc::gc-read8 (+ out0 11)))
            (k-emp (sys.gc::ios-kbd-read out0 16))
            (k-wrp (sys.gc::ios-kbd-read #xFFFFFFF8 16)))
        (sys.gc::gc-write8 in0 5)
        (sys.gc::ios-kbd-ioctl 0 in0 1 0 0)
        (sys.gc::ios-kbd-ioctl 1 0 0 out0 1)
        (format t "sdio-kbd: ps ~X clk ~X st ~D sc ~X wrp ~X kbd ~D/~D/~D/~D/~D/~D/~D/~X/~D~%"
                ps clk st sc s-wrp k-push k-rd k-ty k-mod k-k0 k-k1 k-emp k-wrp
                (sys.gc::gc-read8 out0))))))

(format t "err: unmapped ~D unknown ~D~%" *starlet-unmapped* sys.gc::*io-unknown-count*)
