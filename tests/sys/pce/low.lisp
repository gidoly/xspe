;;;; low.lisp - PC Engine evaluated and lowered to C: real HuC6280 HuCard ROM uploads tiles &
;;;; sprites via ST0-ST2 and TIA, runs SATB DMA, renders 256x240 BG + Sprite and handles VDC & Timer IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(declaim (type (simple-array u8 (166)) *pce-prog*)
         (type (simple-array u8 (9)) *pce-irq1*)
         (type (simple-array u8 (11)) *pce-timer*))

;; HuC6280 HuCard main routine at E000h (MPR7=00h, MPR0=FFh, MPR1=F8h):
;; - CSH (high speed 7.16 MHz), SEI, CLD, LDX #$FF, TXS
;; - VCE palette: pal[0]=007h (blue), pal[1]=038h (red), pal[257]=1C0h (green sprite)
;; - VDC: MWR=0000h (32x32), BXR=0, BYR=0
;; - Tile 1 (VRAM word 0010h..001Fh): solid colour 1 (plane 0 = FFh, planes 1..3 = 00h) via ST0/TIA from E100h
;; - BAT (VRAM word 0000h..0001h): tiles (0,0) and (1,0) = tile 1 (red 16x8 bar at top-left)
;; - Sprite cell 1 (VRAM word 0040h..007Fh): solid 16x16 colour 1 (plane 0 = FFFFh) via TIA from E120h
;; - SATB source at VRAM word 0400h: sprite 0 at (x=64+32=96, y=48+64=112), pat=2 (cell 1), attr=0080h (16x16, pal 0)
;; - Trigger SATB DMA (R13 = 0400h), enable BG + Sprites + VBlank IRQ (R05 = 00C8h)
;; - Start Timer (reload=30, enable=1), unmask IRQ1 & Timer ($1402 = 0), store sentinel 42h at $2000, CLI, spin
(defparameter *pce-prog*
  (make-array 166 :element-type 'u8 :initial-contents
    '(;; Setup
      #xD4                              ; CSH
      #x78 #xD8 #xA2 #xFF #x9A          ; SEI; CLD; LDX #$FF; TXS
      ;; VCE: pal[0]=007h (blue), pal[1]=038h (red)
      #x9C #x02 #x04 #x9C #x03 #x04     ; STZ $0402; STZ $0403 (CTA = 0)
      #xA9 #x07 #x8D #x04 #x04 #x9C #x05 #x04 ; pal[0] = 007h
      #xA9 #x38 #x8D #x04 #x04 #x9C #x05 #x04 ; pal[1] = 038h
      ;; VCE: pal[257] = 1C0h (sprite pal 0, colour 1 = green)
      #xA9 #x01 #x8D #x02 #x04 #x8D #x03 #x04 ; CTA = 101h (257)
      #xA9 #xC0 #x8D #x04 #x04 #xA9 #x01 #x8D #x05 #x04
      ;; VDC MWR(R09)=0, BXR(R07)=0, BYR(R08)=0
      #x03 #x09 #x13 #x00 #x23 #x00
      #x03 #x07 #x13 #x00 #x23 #x00
      #x03 #x08 #x13 #x00 #x23 #x00
      ;; VDC BAT: word 0 and word 1 = tile 1
      #x03 #x00 #x13 #x00 #x23 #x00     ; MAWR = 0000h
      #x03 #x02 #x13 #x01 #x23 #x00     ; BAT[0] = 0001h
      #x13 #x01 #x23 #x00               ; BAT[1] = 0001h
      ;; Upload 32-byte BG tile 1 to VRAM word 0010h via TIA from E100h -> $0002/$0003
      #x03 #x00 #x13 #x10 #x23 #x00     ; MAWR = 0010h
      #x03 #x02
      #xE3 #x00 #xE1 #x02 #x00 #x20 #x00 ; TIA $E100, $0002, $0020
      ;; Upload 128-byte Sprite cell 1 to VRAM word 0040h via TIA from E120h -> $0002/$0003
      #x03 #x00 #x13 #x40 #x23 #x00     ; MAWR = 0040h
      #x03 #x02
      #xE3 #x20 #xE1 #x02 #x00 #x80 #x00 ; TIA $E120, $0002, $0080
      ;; Write SATB entry 0 at VRAM word 0400h: y=48+64=112(70h), x=64+32=96(60h), pat=2(cell 1), attr=0080h
      #x03 #x00 #x13 #x00 #x23 #x04     ; MAWR = 0400h
      #x03 #x02
      #x13 #x70 #x23 #x00               ; y = 112
      #x13 #x60 #x23 #x00               ; x = 96
      #x13 #x02 #x23 #x00               ; pat = 2 (cell 1)
      #x13 #x80 #x23 #x00               ; attr = 0080h (fg, 16x16, pal 0)
      ;; Trigger SATB DMA (R13 = 0400h)
      #x03 #x13 #x13 #x00 #x23 #x04
      ;; Enable BG + Sprites + VBlank IRQ (R05 = 00C8h)
      #x03 #x05 #x13 #xC8 #x23 #x00
      ;; Start HuC6280 Timer (reload = 30, enable = 1)
      #xA9 #x1E #x8D #x00 #x0C
      #xA9 #x01 #x8D #x01 #x0C
      ;; Unmask IRQ1 & Timer ($1402 = 0), write sentinel 42h at $2000, CLI, spin
      #x9C #x02 #x14
      #xA9 #x42 #x85 #x00               ; STA $00 (zero page = $2000 -> phys 1F0000h)
      #x58                              ; CLI
      #x80 #xFE)))                      ; BRA -2

;; IRQ1 (VDC VBlank) handler at E0B0h: read $0000 (ack VDC), INC $01 (VBlank count at $2001), RTI
(defparameter *pce-irq1*
  (make-array 9 :element-type 'u8 :initial-contents
    '(#x48 #xAD #x00 #x00 #xE6 #x01 #x68 #x40 #xEA)))

;; Timer IRQ handler at E0C0h: write $1403 (ack Timer), INC $02 (Timer count at $2002), RTI
(defparameter *pce-timer*
  (make-array 11 :element-type 'u8 :initial-contents
    '(#x48 #x9C #x03 #x14 #xE6 #x02 #x68 #x40 #xEA #xEA #xEA)))

(define-entry main "main" ()
  (setq *rom-size* #x2000)
  (dotimes (i #x2000) (mem-write 8 (+ +rom-base+ i) 0))
  ;; Load main routine (E000h), IRQ1 (E0B0h), Timer ISR (E0C0h)
  (dotimes (i (length *pce-prog*))  (mem-write 8 (+ +rom-base+ i) (aref *pce-prog* i)))
  (dotimes (i (length *pce-irq1*))  (mem-write 8 (+ +rom-base+ #xB0 i) (aref *pce-irq1* i)))
  (dotimes (i (length *pce-timer*)) (mem-write 8 (+ +rom-base+ #xC0 i) (aref *pce-timer* i)))
  ;; BG tile 1 pattern at E100h (32 bytes: 8 words plane0=FFh plane1=00h, 8 words plane2/3=00h)
  (dotimes (row 8)
    (mem-write 8 (+ +rom-base+ #x100 (* row 2)) #xFF)
    (mem-write 8 (+ +rom-base+ #x100 (* row 2) 1) #x00))
  ;; Sprite cell 1 pattern at E120h (128 bytes: 16 words plane0=FFFFh, planes 1..3=0000h)
  (dotimes (i 32)
    (mem-write 8 (+ +rom-base+ #x120 i) #xFF))
  ;; Vectors: IRQ1(FFF8h)=E0B0h, TIMER(FFFAh)=E0C0h, RESET(FFFEh)=E000h
  (mem-write 8 (+ +rom-base+ #x1FF8) #xB0) (mem-write 8 (+ +rom-base+ #x1FF9) #xE0)
  (mem-write 8 (+ +rom-base+ #x1FFA) #xC0) (mem-write 8 (+ +rom-base+ #x1FFB) #xE0)
  (mem-write 8 (+ +rom-base+ #x1FFE) #x00) (mem-write 8 (+ +rom-base+ #x1FFF) #xE0)
  (pce-power-on)
  (setq *frame-limit* 3 *insn-limit* 0)
  (loop while (= *pce-stop* 0) do (pce-run))
  (let ((sz (pce-size))
        (h (pce-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "pce: stop " (udec *pce-stop*) " frames " (udec *frames*)
         " dmas " (udec *vdc-dmas*) " spd " (udec (m6502-spd *cpu*)))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "sentinel " (hex (pce-peek8 #x1F0000) 2)
         " vbl " (udec (pce-peek8 #x1F0001))
         " timer " (udec (pce-peek8 #x1F0002)))
    (say 0 "pixels " (hex (screen-pixel 4 4) 6) " " (hex (screen-pixel 70 54) 6) " "
         (hex (screen-pixel 200 200) 6))
    (say 0 "unmapped " (udec *pce-unmapped*)))
  0)
