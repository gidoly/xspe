;;;; dev.lisp - Dreamcast unit tests: Holly, PVR2 TA/3D, AICA PCM/ARM7DI, Maple DMA, GD-ROM SPI/DMA, TMU/SCIF.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(defparameter *fails* 0)
(defun check (label got want)
  (unless (= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~X, want ~X~%" label got want)))

(dreamcast-reset)

;; 1. 16 MiB Main RAM (0C000000h) & 8 MiB VRAM mirrors
(dc-write32 #x8C001000 #xCAFEBABE)
(check "ram P1 read" (dc-read32 #x8C001000) #xCAFEBABE)
(check "ram P2 read" (dc-read32 #xAC001000) #xCAFEBABE)
(check "ram mirror 0D001000" (dc-read32 #x0D001000) #xCAFEBABE)
(dc-write32 #xA5000000 #x12345678)
(check "vram 05->04 mirror" (dc-read32 #xA4000000) #x12345678)

;; 2. Holly SB_SBREV, PVR_ID, and interrupt routing (IML6 -> IRL 6, INTEVT 320h)
(check "holly sbrev" (dc-read32 #xA05F689C) #x0000000B)
(check "pvr id" (dc-read32 #xA05F8000) #x17FD11DB)
(dc-write32 #xA05F6930 +ist-vblank-in+)
(holly-raise-nrm +ist-vblank-in+)
(check "holly irq level 6" (sh-irq *cpu*) 6)
(check "holly intevt 320" (sh-ivec *cpu*) #x320)
(dc-write32 #xA05F6900 +ist-vblank-in+)
(check "holly irq cleared" (sh-irq *cpu*) 0)

;; 3. Synchronous PVR DMA (SB_PDSTAP=7C00h VRAM, SB_PDSTAR=7C04h RAM)
(dotimes (i 8) (dc-write32 (+ #x8C020000 (* i 4)) (+ #xAA000000 i)))
(dc-write32 #xA05F7C00 #x00001000)
(dc-write32 #xA05F7C04 #x0C020000)
(dc-write32 #xA05F7C08 32)
(dc-write32 #xA05F7C0C 0)
(dc-write32 #xA05F7C14 1)
(dc-write32 #xA05F7C18 1)
(check "pvr dma word 0" (dc-read32 #xA5001000) #xAA000000)
(check "pvr dma word 7" (dc-read32 #xA500101C) #xAA000007)
(check "pvr dma ist set" (logand *sb-istnrm* +ist-pvr-dma+) +ist-pvr-dma+)

;; 4. Store Queue burst -> TA FIFO + PVR2 3D triangle rasterizer
(dreamcast-boot)
(setf (sh-qacr0 *cpu*) (ash 4 2))
(dotimes (k 8) (setf (aref (sh-sq *cpu*) k) (+ #x100 k)))
(setf (aref (sh-r *cpu*) 0) #xE0000000)
(isa.sh::sh4-execute *cpu* #x0083)
(check "store queue 8 words to TA" *ta-writes* 8)

(defun send-ta-pkt (w0 w1 w2 w3 w4 w5 w6 w7)
  (dc-write32 #x10000000 w0)
  (dc-write32 #x10000004 w1)
  (dc-write32 #x10000008 w2)
  (dc-write32 #x1000000C w3)
  (dc-write32 #x10000010 w4)
  (dc-write32 #x10000014 w5)
  (dc-write32 #x10000018 w6)
  (dc-write32 #x1000001C w7))

(dc-write32 #xA05F8144 1)                ; TA_LIST_INIT
;; Global polygon parameter (ParaType=4, ListType=0 Opaque)
(send-ta-pkt #x80000000 0 0 0 0 0 0 0)
;; Triangle vertices (10,10), (50,10), (10,40) in red #xFFFF0000
(send-ta-pkt #xE0000000 #x41200000 #x41200000 #x3F800000 0 0 #xFFFF0000 0)
(send-ta-pkt #xE0000000 #x42480000 #x41200000 #x3F800000 0 0 #xFFFF0000 0)
(send-ta-pkt #xF0000000 #x41200000 #x42200000 #x3F800000 0 0 #xFFFF0000 0)
;; End of List
(send-ta-pkt #x00000000 0 0 0 0 0 0 0)
(check "ta triangle queued" *ta-poly-count* 1)
(check "ta opaque eol irq" (logand *sb-istnrm* +ist-opaque+) +ist-opaque+)

;; Configure 640x480 RGB565 write buffer at VRAM + 0 and trigger STARTRENDER
(dc-write32 #xA05F8040 #x00000000)      ; VO_BORDER_COL black
(dc-write32 #xA05F8048 #x00000001)      ; FB_W_CTRL RGB565
(dc-write32 #xA05F804C 160)             ; FB_W_LINESTRIDE = 160 * 8 = 1280 bytes
(dc-write32 #xA05F8060 #x00000000)      ; FB_W_SOF1 = 0
(dc-write32 #xA05F8014 1)               ; STARTRENDER
(check "pvr render done irq" (logand *sb-istnrm* +ist-render-done+) +ist-render-done+)
(check "ta tri rasterized red RGB565" (dc-read16 (+ #xA5000000 (* 2 (+ (* 15 640) 15)))) #xF800)

;; 5. AICA 16-bit PCM mixer, RTC, and ARM7DI sound CPU
(check "aica rtc hi" (dc-read32 #xA0710000) #x5000)
(dotimes (i 16) (mem-write 16 (+ +aica-ram+ (* i 2)) #x4000 :le))
(dc-write32 #xA0702800 15)               ; MVOL = 15
(dc-write32 #xA070000C 16)               ; LEA = 16
(dc-write32 #xA0700024 (logior (ash 15 8) 15)) ; DISDL = 15
(dc-write32 #xA0700000 #xC000)           ; KYONEX | KYONB
(aica-sample-event)
(check "aica sample count >= 1" (if (>= *aica-samples* 1) 1 0) 1)
(check "aica positive pcm sample" (if (> *aica-last-l* 0) 1 0) 1)

;; ARM7DI execution in AICA RAM: MOV R0, #0x42; B .
(mem-write 32 (+ +aica-ram+ 0) #xE3A00042 :le)
(mem-write 32 (+ +aica-ram+ 4) #xEAFFFFFE :le)
(dc-write32 #xA0702C00 0)                ; release ARM7DI reset
(aica-sample-event)
(check "aica arm7di armed" *aica-armed* 1)
(check "aica arm7di executed r0=0x42" (aref (isa.a32::arm-r *aica-cpu*) 0) #x42)

;; 6. Maple Bus controller DMA (Port 0 DeviceRequest & GetCondition)
(dc-write32 #x8C030000 #x80000000)      ; last=1, port=0, len=1 word
(dc-write32 #x8C030004 #x0C031000)      ; recv = 0C031000h
(dc-write32 #x8C030008 #x00002009)      ; MDCF_GetCondition (cmd=9, dst=0x20)
(dc-write32 #x8C031000 0)
(dc-write32 #xA05F6C04 #x0C030000)      ; SB_MDSTAR
(dc-write32 #xA05F6C14 1)               ; SB_MDEN
(dc-write32 #xA05F6C18 1)               ; SB_MDST
(check "maple dma count" *maple-dma-count* 1)
(check "maple dma irq" (logand *sb-istnrm* +ist-maple-dma+) +ist-maple-dma+)
(check "maple reply code DataTransfer" (logand (dc-read32 #x8C031000) #xFF) #x08)
(check "maple reply MFID_0_Input" (dc-read32 #x8C031004) #x01000000)

;; 7. GD-ROM SPI CD_READ + G1 DMA
(mem-write 32 +gd-buf+ #xCAFE1234 :le)
(setq *disc-size* 2048)
(dc-write32 #xA05F7084 1)                ; FEATURES = DMA
(dc-write32 #xA05F709C #xA0)             ; ATA PACKET
(dc-write32 #xA05F7080 #x0030)           ; SPI CD_READ
(dc-write32 #xA05F7080 #x0000)
(dc-write32 #xA05F7080 #x0096)           ; FAD = 150
(dc-write32 #xA05F7080 #x0000)
(dc-write32 #xA05F7080 #x0000)
(dc-write32 #xA05F7080 #x0001)           ; 1 sector
(dc-write32 #xA05F7404 #x0C040000)      ; SB_GDSTAR
(dc-write32 #xA05F7408 2048)            ; SB_GDLEN
(dc-write32 #xA05F7414 1)               ; SB_GDEN
(dc-write32 #xA05F7418 1)               ; SB_GDST
(check "gdrom dma sector word 0" (dc-read32 #x8C040000) #xCAFE1234)
(check "gdrom dma irq" (logand *sb-istnrm* +ist-gdrom-dma+) +ist-gdrom-dma+)

;; 8. P4 TMU countdown, SCIF TX, and PVR2 RGB565 & XRGB8888 scanout
(dc-write32 #xFFD8000C 1000)
(dc-write16 #xFFD80010 0)
(dc-write8 #xFFD80004 1)
(setq *now* (+ *now* 160))
(check "tmu0 counted down 10" (dc-read32 #xFFD8000C) 990)
(dc-write8 #xFFE8000C #x41)
(check "scif tx byte" *scif-bytes* 1)

(dc-write32 #xA05F8044 #x05)
(dc-write32 #xA05F8050 #x00002000)
(dc-write32 #xA05F805C (logior (ash 3 10) 1))
(dc-write16 #xA5002000 #xF800)
(dc-write16 #xA5002002 #x07E0)
(dc-write16 #xA5002004 #x001F)
(dc-write16 #xA5002006 #xFFFF)
(pvr-scanout)
(check "rgb565 red" (screen-pixel 0 0) #xFF0000)
(check "rgb565 green" (screen-pixel 1 0) #x00FF00)
(check "rgb565 blue" (screen-pixel 2 0) #x0000FF)
(check "rgb565 white" (screen-pixel 3 0) #xFFFFFF)

(dc-write32 #xA05F8044 #x0D)
(dc-write32 #xA05F805C (logior (ash 3 10) 3))
(dc-write32 #xA5002000 #x00123456)
(pvr-scanout)
(check "xrgb8888 pixel" (screen-pixel 0 0) #x123456)

(format t "dreamcast_dev: ~D failures~%" *fails*)
