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
;; Area 1 VRAM: 0x05000000/0x07000000 = 64-bit linear, 0x04000000/0x06000000 = 32-bit split-bank
(dc-write32 #xA5001000 #xB1000000)
(dc-write32 #xA5001004 #xB1000001)
(dc-write32 #xA5001008 #xB1000002)
(dc-write32 #xA500100C #xB1000003)
(check "vram64->vram32 bank0 w0" (dc-read32 #xA4000800) #xB1000000)
(check "vram64->vram32 bank0 w1" (dc-read32 #xA4000804) #xB1000002)
(check "vram64->vram32 bank1 w0" (dc-read32 #xA4400800) #xB1000001)
(check "vram64->vram32 bank1 w1" (dc-read32 #xA4400804) #xB1000003)
(check "vram32 mirror 06 bank1" (dc-read32 #xA6400800) #xB1000001)
(check "vram64 mirror 07 w1" (dc-read32 #xA7001004) #xB1000001)
(dc-write32 #xA4000900 #xC0000000)
(dc-write32 #xA4400900 #xC1000001)
(check "vram32 bank0->vram64" (dc-read32 #xA5001200) #xC0000000)
(check "vram32 bank1->vram64" (dc-read32 #xA5001204) #xC1000001)

;; 2. Holly SB_SBREV, PVR_ID, and interrupt routing (IML6 -> IRL 6, INTEVT 320h)
(check "holly sbrev" (dc-read32 #xA05F689C) #x0000000B)
(check "pvr id" (dc-read32 #xA05F8000) #x17FD11DB)
;; the sync generator's registers [KOS-PVR] [MAME-PVR2]: 0CCh VBlank interrupt lines, 0D8h lines and clocks
(check "spg vblank int at 0CCh" (dc-read32 #xA05F80CC) (logior (ash 21 16) 480))
(check "spg load at 0D8h" (dc-read32 #xA05F80D8) (logior (ash 524 16) 857))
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
(check "pvr dma word 0" (dc-read32 #xA4001000) #xAA000000)
(check "pvr dma word 7" (dc-read32 #xA400101C) #xAA000007)
(check "pvr dma ist set" (logand *sb-istnrm* +ist-pvr-dma+) +ist-pvr-dma+)
;; PVR DMA targeting 64-bit linear Area 1 window (0x05001800)
(dc-write32 #xA05F7C00 #x05001800)
(dc-write32 #xA05F7C04 #x0C020000)
(dc-write32 #xA05F7C08 32)
(dc-write32 #xA05F7C0C 0)
(dc-write32 #xA05F7C14 1)
(dc-write32 #xA05F7C18 1)
(check "pvr dma 64-bit word 0" (dc-read32 #xA5001800) #xAA000000)
(check "pvr dma 64-bit word 1 via 32-bit bank1" (dc-read32 #xA4400C00) #xAA000001)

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
(check "ta tri rasterized red RGB565" (dc-read16 (+ #xA4000000 (* 2 (+ (* 15 640) 15)))) #xF800)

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
(dc-write16 #xA4002000 #xF800)
(dc-write16 #xA4002002 #x07E0)
(dc-write16 #xA4002004 #x001F)
(dc-write16 #xA4002006 #xFFFF)
(pvr-scanout)
(check "rgb565 red" (screen-pixel 0 0) #xFF0000)
(check "rgb565 green" (screen-pixel 1 0) #x00FF00)
(check "rgb565 blue" (screen-pixel 2 0) #x0000FF)
(check "rgb565 white" (screen-pixel 3 0) #xFFFFFF)

(dc-write32 #xA05F8044 #x0D)
(dc-write32 #xA05F805C (logior (ash 3 10) 3))
(dc-write32 #xA4002000 #x00123456)
(pvr-scanout)
(check "xrgb8888 pixel" (screen-pixel 0 0) #x123456)

;; 9. Maple pattern-7 NOP padding + 128 KiB VMU GetMemoryInfo / BlockWrite / BlockRead
(dc-write32 #x8C032000 #x00000700)      ; 1-word pattern-7 NOP
(dc-write32 #x8C032004 #x80000001)      ; last=1, port=0, len=2 words
(dc-write32 #x8C032008 #x0C033000)      ; recv = 0C033000h
(dc-write32 #x8C03200C #x0100010A)      ; GetMemoryInfo (cmd=0x0A, dst=0x01, len=1)
(dc-write32 #x8C032010 #x02000000)      ; func = Storage
(dc-write32 #xA05F6C04 #x0C032000)
(dc-write32 #xA05F6C18 1)
(check "vmu getmeminfo code" (logand (dc-read32 #x8C033000) #xFF) #x08)
(check "vmu user blocks 200" (dc-read32 #x8C033018) #x001F00C8)

;; Write word 0 of VMU block 5 phase 0, then read block 5 back
(dc-write32 #x8C032100 #x80000003)      ; last=1, port=0, len=4 words (hdr+func+w2+1 data word)
(dc-write32 #x8C032104 #x0C033100)
(dc-write32 #x8C032108 #x0300010C)      ; BlockWrite (cmd=0x0C, dst=0x01)
(dc-write32 #x8C03210C #x02000000)
(dc-write32 #x8C032110 #x05000000)      ; blk=5, phase=0
(dc-write32 #x8C032114 #xDEADBEEF)
(dc-write32 #xA05F6C04 #x0C032100)
(dc-write32 #xA05F6C18 1)
(check "vmu blockwrite ack" (logand (dc-read32 #x8C033100) #xFF) #x07)

(dc-write32 #x8C032200 #x80000002)      ; last=1, port=0, len=3 words
(dc-write32 #x8C032204 #x0C033200)
(dc-write32 #x8C032208 #x0200010B)      ; BlockRead (cmd=0x0B, dst=0x01)
(dc-write32 #x8C03220C #x02000000)
(dc-write32 #x8C032210 #x05000000)      ; blk=5
(dc-write32 #xA05F6C04 #x0C032200)
(dc-write32 #xA05F6C18 1)
(check "vmu blockread word 0" (dc-read32 #x8C03320C) #xDEADBEEF)

;; 10. PowerVR2 User Tile Clip (ptype=1) + clipped polygon
(dc-write32 #xA05F8144 1)                ; TA_LIST_INIT
(send-ta-pkt #x20000000 0 0 0 1 2 5 6)  ; User Tile Clip: tiles (1..5, 2..6) -> (32..192, 64..224)
(send-ta-pkt #x80020000 0 0 0 0 0 0 0)  ; Polygon with User Clip inside (PCW[17:16]=2)
(send-ta-pkt #xE0000000 #x42200000 #x42A00000 #x3F800000 0 0 #xFFFFFFFF 0)
(send-ta-pkt #xE0000000 #x42C80000 #x42A00000 #x3F800000 0 0 #xFFFFFFFF 0)
(send-ta-pkt #xF0000000 #x42200000 #x43160000 #x3F800000 0 0 #xFFFFFFFF 0)
(send-ta-pkt #x00000000 0 0 0 0 0 0 0)
(check "ta clip0 packed" (aref *ta-tri-clip0* 0) (logior 32 (ash 64 16)))
(check "ta clip1 packed" (aref *ta-tri-clip1* 0) (logior 192 (ash 224 16)))

;; 11. FlashROM read/write BIOS syscall return values
(bios-install-hle)
(dc-write32 #x8C034000 #x11223344)
(setf (aref (sh-r *cpu*) 4) #x1C000
      (aref (sh-r *cpu*) 5) #x8C034000
      (aref (sh-r *cpu*) 6) 4
      (aref (sh-r *cpu*) 7) 2)
(bios-flashrom-syscall *cpu*)
(check "flashrom write returns 4" (aref (sh-r *cpu*) 0) 4)
(setf (aref (sh-r *cpu*) 4) #x1C000
      (aref (sh-r *cpu*) 5) #x8C034010
      (aref (sh-r *cpu*) 6) 4
      (aref (sh-r *cpu*) 7) 1)
(bios-flashrom-syscall *cpu*)
(check "flashrom read returns 4" (aref (sh-r *cpu*) 0) 4)
(check "flashrom read data" (dc-read32 #x8C034010) #x11223344)

;; 12. AICA 32-register channel bank (LPF regs +0x40/+0x44 must not alias KYONB/SA at +0x00/+0x04)
(dc-write32 #xA0700080 #x00000012)      ; ch1 reg0 (SA hi = 0x12)
(dc-write32 #xA0700084 #x00003456)      ; ch1 reg1 (SA lo = 0x3456)
(dc-write32 #xA07000C0 #x00001F1F)      ; ch1 reg16 (FAR/FD1R at +0x40)
(dc-write32 #xA07000C4 #x00000A0B)      ; ch1 reg17 (FD2R/FRR at +0x44)
(check "aica ch1 reg0 preserved" (dc-read32 #xA0700080) #x00000012)
(check "aica ch1 reg1 preserved" (dc-read32 #xA0700084) #x00003456)
(check "aica ch1 reg16 stored" (dc-read32 #xA07000C0) #x00001F1F)

;; 13. PowerVR2 linear stride texture (TEXT_CONTROL 0E4h stride=2 -> 64 texels/row, TCW[26:25]=3)
(dc-write32 #xA05F80E4 2)                ; TEXT_CONTROL stride = 2 * 32 = 64 texels
;; Place green RGB565 pixel at (x=1, y=1) with row stride 64 -> offset (64 + 1) * 2 = 130
(dc-write16 (+ #xA5004000 130) #x07E0)
(let* ((tsp 0)                          ; 8x8 texture
       (tcw (logior (ash 1 27) (ash 1 26) (ash 1 25) (ash #x4000 -3))) ; RGB565, linear, stride
       (px (pvr-texel-xy tsp tcw 8 8 1 1)))
  (check "pvr stride texel green" px #xFF00FF00))

;; 14. Maple Port B controller, VMU LCD/Clock, Jump Pack, and LLE GD-ROM GET_SES / GET_SCD
;; Port B (port=1, dst=0x60) DeviceRequest
(dc-write32 #x8C035000 #x80010000)      ; last=1, port=1, len=1 word
(dc-write32 #x8C035004 #x0C035100)
(dc-write32 #x8C035008 #x00406001)      ; DeviceRequest (cmd=1, dst=0x60, src=0x40)
(dc-write32 #xA05F6C04 #x0C035000)
(dc-write32 #xA05F6C18 1)
(check "maple port B controller" (dc-read32 #x8C035104) #x01000000)

;; Jump Pack (Port A sub-device 2, dst=0x02) DeviceRequest + SetCondition + GetCondition
(dc-write32 #x8C035000 #x80000000)
(dc-write32 #x8C035004 #x0C035200)
(dc-write32 #x8C035008 #x00000201)
(dc-write32 #xA05F6C04 #x0C035000)
(dc-write32 #xA05F6C18 1)
(check "maple jump pack func" (dc-read32 #x8C035204) #x00010000)

(dc-write32 #x8C035000 #x80000002)      ; len=3 words
(dc-write32 #x8C035004 #x0C035280)
(dc-write32 #x8C035008 #x0200020E)      ; SetCondition (cmd=0x0E)
(dc-write32 #x8C03500C #x00010000)
(dc-write32 #x8C035010 #x003B1011)
(dc-write32 #xA05F6C04 #x0C035000)
(dc-write32 #xA05F6C18 1)
(check "maple jump pack ack" (logand (dc-read32 #x8C035280) #xFF) #x07)
(check "maple jump pack cfg" *rumble-cfg* #x003B1011)

;; VMU LCD BlockWrite + BlockRead round-trip (func=0x04000000)
(dc-write32 #x8C035000 #x80000003)
(dc-write32 #x8C035004 #x0C035300)
(dc-write32 #x8C035008 #x0300010C)
(dc-write32 #x8C03500C #x04000000)
(dc-write32 #x8C035010 0)
(dc-write32 #x8C035014 #xA5A55A5A)
(dc-write32 #xA05F6C04 #x0C035000)
(dc-write32 #xA05F6C18 1)
(check "vmu lcd word 0" (aref *vmu-lcd* 0) #xA5A55A5A)

;; LLE GD-ROM SPI GET_SES (0x15)
(dc-write32 #xA05F7084 0)
(dc-write32 #xA05F709C #xA0)
(dc-write32 #xA05F7080 #x0015)          ; GET_SES
(dc-write32 #xA05F7080 #x0000)          ; session 0 (count)
(dc-write32 #xA05F7080 0)
(dc-write32 #xA05F7080 0)
(dc-write32 #xA05F7080 0)
(dc-write32 #xA05F7080 0)
(check "gdrom get_ses len 6" *gd-pio-len* 6)
(check "gdrom get_ses sessions 2" (aref *gd-pio-buf* 2) 2)

;; 15. PowerVR2 modifier-volume 64-byte triangle capture (list=1) + SHADOW_SCALE
(dc-write32 #xA05F8074 #x00000180)      ; SHADOW_SCALE: cheap shadow enable + intensity 128
(dc-write32 #xA05F8144 1)                ; TA_LIST_INIT
(send-ta-pkt #x81000000 #x20000000 0 0 0 0 0 0) ; List 1 (Opaque Modifier Volume), ModInst=1
(send-ta-pkt #xE0000000 #x41200000 #x41A00000 #x3F800000 #x42200000 #x41A00000 #x3F800000 #x41200000)
(send-ta-pkt #x42480000 #x3F800000 0 0 0 0 0 0) ; 2nd half of 64B modifier triangle (C.y=50, C.z=1)
(send-ta-pkt #x00000000 0 0 0 0 0 0 0)  ; EOL
(check "modvol shadow_scale" (dc-read32 #xA05F8074) #x00000180)
(check "modvol tri count" *ta-tri-count* 1)
(check "modvol tri list" (aref *ta-tri-list* 0) 1)
(check "modvol tri cy" (f32-bits (aref *ta-tri-y* 2)) #x42480000)

;; 16. AICA per-channel resonant LPF + 128-step VLIW DSP (MIXS * COEF -> EFREG -> EFSDL/EFPAN)
(aica-reset)
;; Program ch2 with low cutoff FLV0=0x0400, LPOFF=0, Q=4 -> heavily attenuates Nyquist impulse
(dc-write32 #xA0700128 #x00000004)      ; ch2 reg10: TL=0, LPOFF=0, Q=4
(dc-write32 #xA070012C #x00000400)      ; ch2 reg11: FLV0=0x0400 (low cutoff)
(dc-write32 #xA0700100 #x0000C000)      ; ch2 key-on (KYONEX+KYONB)
(let ((y1 (aica-lpf-apply 2 16000)))
  (check "aica lpf attenuates step" (if (< (abs y1) 4000) 1 0) 1))
(dc-write32 #xA0700128 #x00000020)      ; ch2 LPOFF=1 (bypass)
(check "aica lpf bypass exact" (aica-lpf-apply 2 16000) 16000)

;; Program 128-step DSP step 0: XSEL=1 (IRA=32 -> MIXS[0]), YSEL=1 (COEF[0]=0.5=0x0800<<3), ZERO=1, EWT=1, EWA=0
(dc-write32 #xA0703000 #x00004000)      ; COEF[0] = 0x4000 -> 0x0800 (+0.5 in Q12)
(dc-write32 #xA0702000 #x00000F00)      ; EFREG[0]: EFSDL=15 (0 dB), EFPAN=0 (center)
(dc-write32 #xA0703400 #x00000000)      ; MPRO[0] w0
(dc-write32 #xA0703404 (logior (ash 1 15) (ash 1 13) (ash 32 7))) ; w1: XSEL=1, YSEL=1, IRA=32 (MIXS[0])
(dc-write32 #xA0703408 (logior (ash 1 12) (ash 1 1)))            ; w2: EWT=1, EWA=0, ZERO=1, SHIFT=0
(dc-write32 #xA070340C #x00000000)      ; w3: COEF=0
(setf (aref *aica-dsp-mixs* 0) #x00010000) ; MIXS[0] = 65536 (input = 65536<<4 = 0x100000; *0.5 = 0x80000; >>8 = 2048)
(aica-dsp-step)
(check "aica dsp active" (if (> *aica-dsp-active* 0) 1 0) 1)
(check "aica dsp efreg0 half" (aref *aica-dsp-efreg* 0) 2048)
;; 24- and 13-bit values with the top bit set are negative
(check "aica dsp s24 of bit 23" (aica-dsp-s24 #x800000) -8388608)
(check "aica dsp s24 below bit 23" (aica-dsp-s24 #x7FFFFF) 8388607)
(check "aica dsp unpack negative" (aica-dsp-unpack16 #x8000) -1048576)
(dotimes (i 512) (setf (aref *aica-dsp-mpro* i) 0))
(setf (aref *aica-dsp-mems* 0) -8388608 (aref *aica-dsp-efreg* 0) 0
      (aref *aica-dsp-mpro* 2) #x0008   ; step 0: YREG = MEMS[0]
      (aref *aica-dsp-mpro* 5) #xC000   ; step 1: X = MEMS[0], Y = YREG's top 13 bits, -4096
      (aref *aica-dsp-mpro* 6) #x1002)  ; EFREG[0] = the product, B zero
(aica-dsp-step)
(check "aica dsp negative y" (aref *aica-dsp-efreg* 0) 32767)
(dotimes (i 512) (setf (aref *aica-dsp-mpro* i) 0))
(setf (aref *aica-dsp-mems* 0) 0 (aref *aica-dsp-efreg* 0) 2048)

;; 17. PowerVR2 YUV420 -> YUV422 hardware macroblock converter (0x10800000 -> VRAM)
(dc-write32 #xA05F6900 #xFFFFFFFF)      ; clear SB_ISTNRM
(dc-write32 #xA05F8148 #x00100000)      ; TA_YUV_TEX_BASE = 0x100000
(dc-write32 #xA05F814C #x00000000)      ; TA_YUV_TEX_CTRL = 1x1 MB (16x16), YUV420
;; Send 96 words (384 bytes): 16 words U=0x80, 16 words V=0x80, 64 words Y=0xC8 (200)
(dotimes (i 16) (dc-write32 #xB0800000 #x80808080))
(dotimes (i 16) (dc-write32 #xB0800000 #x80808080))
(dotimes (i 64) (dc-write32 #xB0800000 #xC8C8C8C8))
(check "yuv tex cnt 1" (dc-read32 #xA05F8150) 1)
(check "yuv done irq" (logand (dc-read32 #xA05F6900) #x40) #x40)
(let* ((tsp (logior (ash 1 3) 1))       ; 16x16 texture
       (tcw (logior (ash 3 27) (ash 1 26) (ash #x100000 -3))) ; YUV422, linear
       (px (pvr-texel-xy tsp tcw 16 16 4 5)))
  (check "yuv420 decoded grey" px #xFFC8C8C8))

;; 18. PowerVR2 multi-level mipmap decoder (1x1, 2x2, 4x4, 8x8 RGB565 twiddled)
(let ((base #x00200000)
      (tcw (logior (ash 1 31) (ash 1 27) (ash #x00200000 -3)))) ; mip=1, RGB565
  ;; 1x1 mip at offset +0x06 = red (#xF800), 2x2 mip at +0x08 = green (#x07E0), 4x4 at +0x10 = blue (#x001F)
  (mem-write 16 (+ +vram+ base #x06) #xF800 :le)
  (mem-write 16 (+ +vram+ base #x08) #x07E0 :le)
  (mem-write 16 (+ +vram+ base #x10) #x001F :le)
  (check "pvr mip 1x1 red"   (pvr-texel-mip-xy tcw 1 0 0) #xFFFF0000)
  (check "pvr mip 2x2 green" (pvr-texel-mip-xy tcw 2 0 0) #xFF00FF00)
  (check "pvr mip 4x4 blue"  (pvr-texel-mip-xy tcw 4 0 0) #xFF0000FF)
  ;; the same bytes by the other formats: the three levels begin at texel 3, 4 and 8 whatever a texel takes ([KOS-PVRTEX])
  (dotimes (i 32) (mem-write 8 (+ +vram+ base i) (wrap 8 (+ #x10 (* i #x21)))))    ; byte 1 is 31h, 2 is 52h, 3 is 73h, 4 is 94h
  (dotimes (i 1024) (setf (aref *pvr-pal* i) (+ #xFF000000 i)))
  (setf (pvr-reg #x108) 3)                                ; an entry has 32 bits
  (let ((pal4 (logior (ash 1 31) (ash 5 27) (ash 2 21) (ash base -3))) (pal8 (logior (ash 1 31) (ash 6 27) (ash 1 25) (ash base -3)))
        (yuv (logior (ash 1 31) (ash 3 27) (ash base -3))) (vq (logior (ash 1 31) (ash 1 30) (ash 1 27) (ash base -3))))
    (check "pvr mip 1x1, 4 bits" (pvr-texel-mip-xy pal4 1 0 0) (+ #xFF000000 32 3))        ; the upper half of byte 1
    (check "pvr mip 2x2, 4 bits" (pvr-texel-mip-xy pal4 2 0 0) (+ #xFF000000 32 2))        ; the lower half of byte 2
    (check "pvr mip 4x4, 4 bits" (pvr-texel-mip-xy pal4 4 0 0) (+ #xFF000000 32 4))        ; of byte 4
    (check "pvr mip 1x1, 8 bits" (pvr-texel-mip-xy pal8 1 0 0) (+ #xFF000000 256 #x73))
    (check "pvr mip 2x2, 8 bits" (pvr-texel-mip-xy pal8 2 0 0) (+ #xFF000000 256 #x94))
    (check "pvr mip 1x1, YUV" (pvr-texel-mip-xy yuv 1 0 0) (logior #xFF000000 (rgb565-to-rgb888 (mem-read 16 (+ +vram+ base 6) :le))))
    (mem-write 8 (+ +vram+ base 2048) 1)                  ; VQ: the code book's entry 1, bytes 8 to 15; its last texel
    (check "pvr mip 1x1, VQ" (pvr-texel-mip-xy vq 1 0 0) (logior #xFF000000 (rgb565-to-rgb888 (mem-read 16 (+ +vram+ base 14) :le))))))

;; 19. Maple Keyboard (Port C) and Mouse (Port D)
(maple-set-port-kind 2 1)               ; Port C = Keyboard
(maple-set-port-kind 3 2)               ; Port D = Mouse
(setq *maple-kbd-mod* #x02)             ; Left Shift
(setf (aref *maple-kbd-keys* 0) #x04)   ; HID 'A'
(dc-write32 #x8C036000 #x80020001)      ; last=1, port=2, len=2 words
(dc-write32 #x8C036004 #x0C036100)
(dc-write32 #x8C036008 #x0180A009)      ; GetCondition (cmd=9, dst=0xA0, src=0x80)
(dc-write32 #x8C03600C #x40000000)      ; Keyboard func
(dc-write32 #xA05F6C04 #x0C036000)
(dc-write32 #xA05F6C18 1)
(check "maple kbd func" (dc-read32 #x8C036104) #x40000000)
(check "maple kbd mod+key0" (dc-read32 #x8C036108) #x00040002)

(setq *maple-mouse-btn* #xFB *maple-mouse-dx* 12 *maple-mouse-dy* -8)
(dc-write32 #x8C036000 #x80030001)      ; last=1, port=3, len=2 words
(dc-write32 #x8C036004 #x0C036200)
(dc-write32 #x8C036008 #x01C0E009)      ; GetCondition (cmd=9, dst=0xE0, src=0xC0)
(dc-write32 #x8C03600C #x00020000)      ; Mouse func
(dc-write32 #xA05F6C04 #x0C036000)
(dc-write32 #xA05F6C18 1)
(check "maple mouse func" (dc-read32 #x8C036204) #x00020000)
(check "maple mouse btn" (logand (dc-read32 #x8C036208) #xFF) #xFB)
(check "maple mouse dx/dy" (dc-read32 #x8C03620C) (logior (+ 512 12) (ash (- 512 8) 16)))
(check "maple mouse dx zeroed" *maple-mouse-dx* 0)

;; 20. ROMFONT 12x24 bitmap glyphs + lock/unlock + LLE Boot ROM cold reset at 0xA0000000
(bios-install-hle)
(let ((old-v *fmt-verbose*))
  (setq *fmt-verbose* 0)
  (setf (aref (sh-r *cpu*) 7) 0)
  (dc-bios-syscall *cpu* +bios-stub-romfont+)
  (check "romfont base addr" (aref (sh-r *cpu*) 0) #xA0100020)
  (setf (aref (sh-r *cpu*) 7) 1)
  (dc-bios-syscall *cpu* +bios-stub-romfont+)
  (check "romfont lock ok" (aref (sh-r *cpu*) 0) 0)
  (dc-bios-syscall *cpu* +bios-stub-romfont+)
  (check "romfont double lock fails" (aref (sh-r *cpu*) 0) #xFFFFFFFF)
  (setf (aref (sh-r *cpu*) 7) 2)
  (dc-bios-syscall *cpu* +bios-stub-romfont+)
  (check "romfont unlock ok" (aref (sh-r *cpu*) 0) 0)
  (setq *fmt-verbose* old-v))
;; Glyph 'A' (0x41 - 0x20 = 33) at +bios+ + 0x100020 + 33*36 must have non-zero scanlines
(check "romfont glyph A nonzero" (if (/= (mem-read 8 (+ +bios+ #x100020 (* 33 36) 9)) 0) 1 0) 1)

;; Synthetic LLE Boot ROM at 0xA0000000: MOV #42, R0 (0xE02A); NOP (0x0009)
(mem-write 16 +bios+ #xE02A :le)
(mem-write 16 (+ +bios+ 2) #x0009 :le)
(setq *bios-size* 4)
(dreamcast-boot)
(check "lle bios cold reset pc" (sh-pc *cpu*) #xA0000000)
(dreamcast-step *cpu* 1)
(check "lle bios executes r0=42" (aref (sh-r *cpu*) 0) 42)
(setq *bios-size* 0)

;; 21. Side-effect-free dc-peek16 / dc-peek32 on registers with read side effects (GD-ROM status, AICA loop)
(holly-raise-ext +ist-ext-gdrom+)
(check "gdrom status peek16 returns 0" (dc-peek16 #xA05F709C) 0)
(check "gdrom status peek16 keeps irq" (logand *sb-istext* +ist-ext-gdrom+) +ist-ext-gdrom+)
(check "gdrom status peek32 returns 0" (dc-peek32 #xA05F709C) 0)
(check "gdrom status peek32 keeps irq" (logand *sb-istext* +ist-ext-gdrom+) +ist-ext-gdrom+)
(holly-clear-ext +ist-ext-gdrom+)

;; 22. SH-4 RFCR 6-bit password (0xA400) & physical Area 7 mirror (0x1F000000..0x1FFFFFFF)
(dc-write16 #xFF800028 #xA405)          ; valid 6-bit password -> sets RFCR = 5
(check "sh4 rfcr 0xA400 accepted" (dc-read16 #xFF800028) 6) ; read increments 5->6
(dc-write16 #xFF800028 #xA800)          ; wrong 6-bit password -> ignored
(check "sh4 rfcr 0xA800 ignored" (dc-read16 #xFF800028) 7)
(dc-write16 #x1F800028 #xA410)          ; physical Area 7 write reaches BSC RFCR
(check "sh4 area7 rfcr read" (dc-read16 #x9F800028) #x11)

;; 23. Holly 16-bit Sort-DMA advances by 2 bytes & terminates on sentinel
(dc-write32 #xA05F6900 #xFFFFFFFF)      ; clear SB_ISTNRM
(let ((before-ta *ta-writes*))
  ;; Link table at 0x0C050000: entry 0 = offset 0x0040 (block at 0x0C050040), entry 1 = 1 (stop)
  (dc-write16 #x8C050000 #x0040)
  (dc-write16 #x8C050002 #x0001)
  (dotimes (w 8) (dc-write32 (+ #x8C050040 (* w 4)) (if (= w 7) 1 0)))
  (dc-write32 #xA05F6810 #x0C050000)    ; SB_SDSTAW
  (dc-write32 #xA05F6814 #x0C050000)    ; SB_SDBAAW
  (dc-write32 #xA05F6818 0)             ; SB_SDWLT = 0 (16-bit links)
  (dc-write32 #xA05F681C 0)             ; SB_SDLAS = 0
  (dc-write32 #xA05F6820 1)             ; SB_SDST = 1
  (check "sort-dma 16-bit wrote 8 words" (- *ta-writes* before-ta) 8)
  (check "sort-dma ist set" (logand *sb-istnrm* +ist-sort-dma+) +ist-sort-dma+))

;; 24. Holly PVR-DMA & G2-DMA disabled-channel guard and non-recursive PDTSEL/PDTNRM
(dc-write32 #xA05F6900 #xFFFFFFFF)
(dc-write32 #xA05F7C00 #x00004000)      ; SB_PDSTAP
(dc-write32 #xA05F7C04 #x0C020000)      ; SB_PDSTAR
(dc-write32 #xA05F7C08 64)             ; SB_PDLEN
(dc-write32 #xA05F7C14 0)              ; SB_PDEN = 0 (disabled)
(dc-write32 #xA05F7C18 1)              ; SB_PDST = 1 -> must NOT advance or raise IRQ
(check "pvr-dma en=0 keeps pdstar" (dc-read32 #xA05F7C04) #x0C020000)
(check "pvr-dma en=0 no irq" (logand *sb-istnrm* +ist-pvr-dma+) 0)
;; Interrupt-triggered PVR-DMA with bit 11 in SB_PDTNRM must clear SB_PDEN and not recurse
(dc-write32 #xA05F6940 +ist-pvr-dma+)   ; SB_PDTNRM includes +ist-pvr-dma+
(dc-write32 #xA05F7C10 1)              ; SB_PDTSEL = 1
(dc-write32 #xA05F7C14 1)              ; SB_PDEN = 1
(holly-raise-nrm +ist-pvr-dma+)
(check "pvr-dma pdtsel cleared pden" (dc-read32 #xA05F7C14) 0)
(check "pvr-dma pdtsel ran once" (dc-read32 #xA05F7C04) #x0C020040)
(dc-write32 #xA05F7C10 0)
(dc-write32 #xA05F6940 0)

;; G2 DMA Ch0 disabled (SB_ADEN = 0) must not advance registers or raise IRQ
(dc-write32 #xA05F6900 #xFFFFFFFF)
(dc-write32 #xA05F7800 #x00800100)      ; SB_ADSTAG
(dc-write32 #xA05F7804 #x0C020000)      ; SB_ADSTAR
(dc-write32 #xA05F7808 32)             ; SB_ADLEN
(dc-write32 #xA05F7814 0)              ; SB_ADEN = 0
(dc-write32 #xA05F7818 1)              ; SB_ADST = 1
(check "g2-dma en=0 keeps adstar" (dc-read32 #xA05F7804) #x0C020000)
(check "g2-dma en=0 no irq" (logand *sb-istnrm* +ist-spu-dma+) 0)

;; 25. PVR2 SPG_HBLANK_INT line_comp_val in bits [9:0] and TA_ALLOC_CTRL OPB_MODE polarity (bit 20 = 0 grows up)
(dc-write32 #xA05F6900 #xFFFFFFFF)
(dc-write32 #xA05F80C8 5)              ; mode 0 (line match), line_comp_val = 5
(setq *pvr-line* 4)
(pvr-spg-event)
(check "spg hbi no fire on line 4" (logand *sb-istnrm* +ist-hblank-in+) 0)
(pvr-spg-event)                        ; line 5 matches
(check "spg hbi fires on line 5" (logand *sb-istnrm* +ist-hblank-in+) +ist-hblank-in+)

(dc-write32 #xA05F6908 #xFFFFFFFF)      ; clear SB_ISTERR
(dc-write32 #xA05F8124 #x00100000)      ; TA_OL_BASE
(dc-write32 #xA05F812C #x00180000)      ; TA_OL_LIMIT (> base: upward default)
(dc-write32 #xA05F8164 #x00100000)      ; TA_NEXT_OPB_INIT
(dc-write32 #xA05F8140 #x00000001)      ; TA_ALLOC_CTRL: OPB_MODE=0 (grow up), Opaque 32B
(dc-write32 #xA05F8144 1)              ; TA_LIST_INIT
(ta-close-list-opb 0)
(check "ta opb_mode=0 grew up" *ta-next-opb* #x00100020)
(check "ta opb_mode=0 no limit err" (logand *sb-isterr* +ist-err-opb-limit+) 0)

;; 26. PVR2 FB_W_CTRL pack modes (0=0555, 2=4444, 3=1555, 4=RGB888 3-byte preserving 4th byte) end-to-end via pvr-render-scene
(let ((off #x00300000))
  (setq *screen-w* 4 *screen-h* 4)
  (setf (pvr-reg #x60) off (pvr-reg #x64) 0 (pvr-reg #x4C) 0 (pvr-reg #x8C) 0 (pvr-reg #x40) #x123456)
  (setq *ta-tri-count* 1)
  (setf (aref *ta-tri-list* 0) 0 (aref *ta-tri-tex* 0) 0 (aref *ta-tri-off* 0) 0
        (aref *ta-tri-isp* 0) #xE0000000 (aref *ta-tri-tsp* 0) #x20000000 (aref *ta-tri-tcw* 0) 0
        (aref *ta-tri-x* 0) 0.0 (aref *ta-tri-y* 0) 0.0 (aref *ta-tri-z* 0) 1.0 (aref *ta-tri-c* 0) #xFF123456
        (aref *ta-tri-x* 1) 1.0 (aref *ta-tri-y* 1) 0.0 (aref *ta-tri-z* 1) 1.0 (aref *ta-tri-c* 1) #xFF123456
        (aref *ta-tri-x* 2) 0.0 (aref *ta-tri-y* 2) 1.0 (aref *ta-tri-z* 2) 1.0 (aref *ta-tri-c* 2) #xFF123456)
  ;; Mode 4 (RGB888, 3 bpp): 1x1 clear at (0,0) preserves byte 3 (#x5A)
  (setq *screen-w* 1 *screen-h* 1)
  (mem-write 8 (+ +vram+ (vram-off-32 (+ off 3))) #x5A)
  (setf (pvr-reg #x48) 4)
  (pvr-render-scene)
  (check "pvr fb24 b0" (mem-read 8 (+ +vram+ (vram-off-32 off))) #x56)
  (check "pvr fb24 b1" (mem-read 8 (+ +vram+ (vram-off-32 (+ off 1)))) #x34)
  (check "pvr fb24 b2" (mem-read 8 (+ +vram+ (vram-off-32 (+ off 2)))) #x12)
  (check "pvr fb24 preserves byte 3" (mem-read 8 (+ +vram+ (vram-off-32 (+ off 3)))) #x5A)
  ;; Mode 0 (0555): #xF80000 -> #x7C00
  (setf (pvr-reg #x40) #xF80000 (pvr-reg #x48) 0
        (aref *ta-tri-c* 0) #xFFF80000 (aref *ta-tri-c* 1) #xFFF80000 (aref *ta-tri-c* 2) #xFFF80000)
  (setq *ta-tri-count* 1)
  (pvr-render-scene)
  (check "pvr fb 0555" (mem-read 16 (+ +vram+ (vram-off-32 off)) :le) #x7C00)
  ;; Mode 2 (4444): #x00FF00 -> #xF0F0
  (setf (pvr-reg #x40) #x00FF00 (pvr-reg #x48) 2
        (aref *ta-tri-c* 0) #xFF00FF00 (aref *ta-tri-c* 1) #xFF00FF00 (aref *ta-tri-c* 2) #xFF00FF00)
  (setq *ta-tri-count* 1)
  (pvr-render-scene)
  (check "pvr fb 4444" (mem-read 16 (+ +vram+ (vram-off-32 off)) :le) #xF0F0)
  ;; Mode 3 (1555): #x0000F8 -> #x801F
  (setf (pvr-reg #x40) #x0000F8 (pvr-reg #x48) 3
        (aref *ta-tri-c* 0) #xFF0000F8 (aref *ta-tri-c* 1) #xFF0000F8 (aref *ta-tri-c* 2) #xFF0000F8)
  (setq *ta-tri-count* 1)
  (pvr-render-scene)
  (check "pvr fb 1555" (mem-read 16 (+ +vram+ (vram-off-32 off)) :le) #x801F))

;; 26b. Interlaced FB_R_SOF2 scanout on odd field
(let ((sof1 #x00310000) (sof2 #x00320000))
  (mem-write 32 (+ +vram+ (vram-off-32 sof1)) #x00FF0000 :le)
  (mem-write 32 (+ +vram+ (vram-off-32 sof2)) #x0000FF00 :le)
  (setf (pvr-reg #x44) #x0000000D        ; FB_R_CTRL: enable + 32-bit XRGB8888
        (pvr-reg #x50) sof1
        (pvr-reg #x54) sof2
        (pvr-reg #x5C) #x00100000        ; 1x1 picture, modulus 1
        (pvr-reg #xD0) #x00000010)       ; SPG_CONTROL: interlaced bit 4
  (setq *pvr-field* 0)
  (pvr-scanout)
  (check "scanout field 0 uses SOF1" (screen-pixel 0 0) #xFF0000)
  (setq *pvr-field* 1)
  (pvr-scanout)
  (check "scanout field 1 uses SOF2" (screen-pixel 0 0) #x00FF00)
  (setq *pvr-field* 0))

;; 27. GD-ROM IDENTIFY PACKET (0xA1) word 0 little-endian = 0x8580
(dc-write32 #xA05F709C #xA1)
(check "gdrom identify word 0" (dc-read16 #xA05F7080) #x8580)

;; 28. AICA arm-rst 8-bit write preserves *aica-vreg* bits [9:8]
(dc-write32 #xA0702C00 #x00000301)      ; VREG=3 (Composite), ARMRST=1
(dc-write8  #xA0702C00 #x00)            ; 8-bit write releases ARM reset without clobbering VREG
(check "aica vreg preserved on 8-bit arm-rst" (logand (dc-read32 #xA0702C00) #x301) #x300)

;; 29. Flash ROM JEDEC autoselect (MX29LV002T: mfr 0xC2, dev 0xB0) & vram-32 sub-word peek
(flash-reset)
(dc-write8 #xA0205555 #xAA)
(dc-write8 #xA0202AAA #x55)
(dc-write8 #xA0205555 #x90)
(check "flash mfr C2" (dc-read8 #xA0200000) #xC2)
(check "flash dev B0" (dc-read8 #xA0200001) #xB0)
(dc-write8 #xA0200000 #xF0)
(dc-write32 #xA4003000 #xDDCCBBAA)
(check "vram-32 peek8" (dc-peek8 #xA4003001) #xBB)
(check "vram-32 peek16" (dc-peek16 #xA4003002) #xDDCC)

(format t "dreamcast_dev: ~D failures~%" *fails*)
