;;;; dev.lisp - the NES's hardware on hand-made cases, the bus's cycles made straight from here.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU runs: each case makes the 2A03's read and write cycles (READ-CYCLE,
;;;; WRITE-CYCLE, mem.lisp), which move the PPU's dots and the APU as the
;;;; console's do, and reads the machine's globals. The values are [NESDEV]'s
;;;; and AccuracyCoin's [ACCURACYCOIN] (each case names its page or test);
;;;; each line says "ok" or what it got and expected.

(in-package :sys.nes)

(defparameter *fails* 0)

(defun check (what got expected)
  (if (eql got expected)
      (format t "~A: ok~%" what)
      (progn (setq *fails* (+ *fails* 1))
             (format t "~A: BAD, got ~X expected ~X~%" what got expected))))

(defun rd (a) (read-cycle a))
(defun wr (a v) (write-cycle a v))
(defun idle (n) (dotimes (i n) (rd #x0000)))

(defun fresh ()
  "power on with an NROM board of 32 KiB of PRG ROM (zeros) and 8 KiB of CHR RAM"
  (setq *prg-size* 32768 *chr-size* 8192 *chr-ram* 1 *prg-ram-size* 0 *mapper* 0 *mirror* 1 *battery* 0 *audio-on* 0)
  (dotimes (k 32768) (mem-write 8 (+ +prg-rom+ k) 0))
  (dotimes (k 8192) (mem-write 8 (+ +chr+ k) 0))
  (nes-power-on))

(defun to-dot (line dot)
  "read cycles until the PPU's next dot is LINE's DOT or past it"
  (loop until (and (= *ppu-line* line) (>= *ppu-dot* dot)) do (rd #x0000)))

;;; ---- the map, the data bus ------------------------------------------------------------------------------

(fresh)
(wr #x0001 #x5A)
(check "RAM: $0801 is $0001" (rd #x0801) #x5A)
(check "RAM: $1801 is $0001" (rd #x1801) #x5A)
(wr #x3FFB #x40)                        ; $2003 eight KiB up
(check "PPU registers mirrored every 8: OAMADDR from $3FFB" *oam-addr* #x40)
(rd #x0001)
(check "open bus: $4018 gives the last byte on the bus" (rd #x4018) #x5A)
(wr #x0002 #xC3)
(check "open bus: $5000 (nothing on NROM) gives the bus" (rd #x5000) #xC3)
(rd #x4015)
(check "$4015 is read inside the 2A03: the bus keeps its byte [ACCURACYCOIN Open Bus, 7]" (rd #x4018) #xC3)

;;; ---- the controllers ------------------------------------------------------------------------------------

(fresh)
(setf (aref *pad-buttons* 0) #x09)       ; A and Start
(if (get-cycle-p) (rd 0) nil)           ; the write on a get cycle: the next is a put cycle
(wr #x4016 1)
(rd 0)
(wr #x4016 0)
(rd 0)
(let ((bits 0))
  (dotimes (i 8) (setq bits (logior bits (ash (logand (rd #x4016) 1) i))))
  (check "controller: A first ... Right last, A and Start pressed" bits #x09))
(check "controller: past eight reads, 1" (logand (rd #x4016) 1) 1)
(wr #x0000 #xE0)
(check "controller: bits 5-7 are the bus's ($E0 last on it)" (logand (rd #x4016) #xE0) #xE0)
;; nes-run samples the pad at the frame's start (after the frame wait), not at frame end
(fresh)
(mem-write 8 (+ +prg-rom+ #x0000) #x4C)  ; JMP $8000 at $8000
(mem-write 8 (+ +prg-rom+ #x0001) #x00)
(mem-write 8 (+ +prg-rom+ #x0002) #x80)
(mem-write 8 (+ +prg-rom+ #x7FFC) #x00)  ; reset vector -> $8000
(mem-write 8 (+ +prg-rom+ #x7FFD) #x80)
(nes-power-on)
(setf (aref lib::*ref-hid-connected* 0) 1 (aref lib::*ref-hid-buttons* 0) #x2008) ; A (east/circle) + Start
(let ((s0 lib::*ref-hid-samples*))
  (setq *insn-limit* 1 *frame-limit* 0 *nes-stop* 0)
  (nes-run)
  (check "controller: nes-run samples at frame start (buttons ready on frame 0)" (aref *pad-buttons* 0) #x09)
  (check "controller: nes-run sampled both ports once at frame start" (- lib::*ref-hid-samples* s0) 2))
(setf (aref lib::*ref-hid-buttons* 0) 0)
(let ((s1 lib::*ref-hid-samples*))
  (setq *ppu-line* 240 *ppu-dot* 338 *insn-limit* 0 *frame-limit* 1 *nes-stop* 0)
  (nes-run)
  (check "controller: full frame samples once at start, not again at frame end" (- lib::*ref-hid-samples* s1) 2)
  (check "controller: released buttons seen on next frame" (aref *pad-buttons* 0) 0))
(setf (aref lib::*ref-hid-connected* 0) 0)

;;; ---- the frame counter ----------------------------------------------------------------------------------

(fresh)
(loop until (not (get-cycle-p)) do (rd 0))   ; the next cycle is a get cycle
(wr #x4017 0)                           ; on a get cycle: the reset 4 cycles later
(idle 4)
(check "frame counter: reset, its count 0" *fc-cycle* 0)
(idle 29827)
(check "frame counter: no flag at 29827 [ACCURACYCOIN Frame Counter IRQ, I]" *fc-flag* 0)
(idle 1)
(check "frame counter: the flag at 29828 [J]" *fc-flag* 1)
(check "frame counter: the IRQ line" (m6502-irq *cpu*) 1)
(idle 3)                                ; past 29829 and 29830, which set it again
(loop until (not (get-cycle-p)) do (rd 0))
(rd #x4015)                             ; read on a get cycle: still set over the put cycle after it
(idle 1)
(check "frame counter: a $4015 read clears it at the next get cycle, not before [6, 7]" *fc-flag* 1)
(idle 1)
(check "frame counter: cleared at that get cycle" *fc-flag* 0)
(wr #x4017 #x40)
(check "frame counter: inhibited, the IRQ line released" (m6502-irq *cpu*) 0)

;;; ---- VBlank, the NMI, the $2002 race ----------------------------------------------------------------------

(fresh)
(to-dot 261 2)                          ; the first pre-render line: the writes taken from here
(wr #x2000 #x80)                        ; the NMI on
(to-dot 241 0)
(check "VBlank: clear before line 241" *vbl* 0)
(to-dot 241 2)
(check "VBlank: set at line 241, dot 1" *vbl* 1)
(rd 0)
(check "the NMI: its edge taken at the cycle's end" (m6502-nmi *cpu*) 1)
(to-dot 261 2)
(check "VBlank: cleared at line 261, dot 1" *vbl* 0)
(setf (m6502-nmi *cpu*) 0)
;; a read whose access comes with the set's dot next: the PPU placed there, its dot 6 master clocks on
(to-dot 241 0)
(setq *ppu-line* 241 *ppu-dot* 1 *ppu-next* (+ *master* 6))
(check "$2002 read the dot before the set: clear" (logand (rd #x2002) #x80) 0)
(to-dot 241 20)
(check "... and the flag stays clear that frame [NESDEV NMI]" *vbl* 0)
(check "... with no NMI" (m6502-nmi *cpu*) 0)

;; the NMI enabled on the cycle VBlank ends: seen when the flag clears on the cycle's last master clock, not when
;; it clears a dot earlier, between the write and the sample [ACCURACYCOIN NMI at VBlank end]
(dolist (c '((12 "on the cycle's last master clock" 1) (8 "a dot before the cycle's end" 0)))
  (fresh)
  (to-dot 261 2)
  (to-dot 241 2)
  (setf (m6502-nmi *cpu*) 0)
  (setq *ppu-line* 261 *ppu-dot* 1 *ppu-next* (+ *master* (first c)))
  (wr #x2000 #x80)
  (check (format nil "the NMI enabled, VBlank ending ~A: NMI ~D" (second c) (third c))
         (m6502-nmi *cpu*) (third c)))

;; PPUSTATUS: VBlank latched at the read's start, the sprite flags at its end [ACCURACYCOIN $2002 flag timing]
(fresh)
(to-dot 261 0)
(setq *ppu-line* 261 *ppu-dot* 1 *ppu-next* (+ *master* 12) *vbl* 1 *s0hit* 1)   ; dot 1 in the read's second half
(let ((v (rd #x2002)))
  (check "$2002 read across line 261's dot 1: VBlank read set, sprite 0 hit read clear" (logand v #xC0) #x80))

;; the internal data bus: a DMA's byte reaches only the external one, so $4015's bit 5 is still the CPU's last
;; byte [ACCURACYCOIN Internal Data Bus, 2]
(fresh)
(wr #x0000 #x20)
(rd #x0000)
(dma-read-cycle #x8000 #x0000)
(check "internal data bus: a DMA reads $00, $4015's bit 5 the CPU's $20" (logand (rd #x4015) #x20) #x20)
(check "... and the external bus keeps the DMA's $00" *bus* 0)
;; the DMA's register decode: the CPU's bits 15-5 with the DMA's 4-0 [ACCURACYCOIN DMC DMA Bus Conflicts]
;; the sprite DMA from page $40: with the CPU halted at $4001 the APU's registers answer ($4015's frame flag, bit 6,
;; in OAM byte $15), with the CPU elsewhere the page is open bus [ACCURACYCOIN APU Register Activation]
(dolist (c '((#x4001 #x40) (#x8000 0)))
  (fresh)
  (setq *fc-flag* 1 *bus* 0 *dma-page* #x40)
  (oam-dma (first c))
  (check (format nil "sprite DMA of page $40, the CPU halted at $~4,'0X: OAM $15 bit 6 is $~2,'0X" (first c) (second c))
         (logand (mem-read 8 (+ +oam+ #x15)) #x40) (second c)))

(fresh)
(mem-write 8 (+ +prg-rom+ #x16) #xFF)
(mem-write 8 (+ +prg-rom+ #x15) #xA0)
(setf (aref *pad-count* 0) 8)           ; the eight buttons read: bit 0 now 1
(check "DMA at $8016, the CPU halted at $4000: port 1's bit 0 over the byte's 5-7" (dma-read-cycle #x8016 #x4000) #xE1)
(check "DMA at $8016, the CPU halted at $8000: the byte" (dma-read-cycle #x8016 #x8000) #xFF)
(setq *fc-flag* 1 *fc-clear* 0)
(check "DMA at $8015, the CPU halted at $4000: the byte stays on the bus" (dma-read-cycle #x8015 #x4000) #xA0)
(check "... and $4015 was read inside the 2A03: the frame flag's clear pending" *fc-clear* 1)

;;; ---- the sprite DMA -------------------------------------------------------------------------------------

(fresh)
(dotimes (k 256) (wr (+ #x0200 k) k))
(let ((c0 0))
  (wr #x4014 2)
  (setq c0 *cycles*)
  (m6502-bus-read8 #x8000)              ; the CPU's next read: the DMA first
  (check "sprite DMA: 513 or 514 cycles, then the read" (if (member (- *cycles* c0) '(514 515)) 1 0) 1))
(check "sprite DMA: OAM byte $7F" (mem-read 8 (+ +oam+ #x7F)) #x7F)

;;; ---- the palette ----------------------------------------------------------------------------------------

(fresh)
(to-dot 261 2)
(wr #x2006 #x3F) (wr #x2006 #x10) (wr #x2007 #x21)
(wr #x2006 #x3F) (wr #x2006 #x00)
(check "palette: $3F10 is $3F00" (logand (rd #x2007) #x3F) #x21)
(wr #x2001 #x01)                        ; greyscale
(wr #x2006 #x3F) (wr #x2006 #x00)
(check "palette: read in greyscale, its low 4 bits 0 [ACCURACYCOIN Palette RAM Quirks, 6]"
       (logand (rd #x2007) #x3F) #x20)

;;; ---- a tile and a sprite ----------------------------------------------------------------------------------

(fresh)
(to-dot 261 2)
;; tile 1: all colour 3; the backdrop $0F, background palette 0 colour 3 $30, sprite palette 0
;; colour 3 $16
(wr #x2006 #x00) (wr #x2006 #x10)
(dotimes (k 16) (wr #x2007 #xFF))       ; every row colour 3
(wr #x2006 #x20) (wr #x2006 #x00) (wr #x2007 #x01)        ; nametable (0,0): tile 1
(wr #x2006 #x3F) (wr #x2006 #x00) (wr #x2007 #x0F) (wr #x2007 #x00) (wr #x2007 #x00) (wr #x2007 #x30)
(wr #x2006 #x3F) (wr #x2006 #x13) (wr #x2007 #x16)
;; sprite 0 at X 254, its first row on line 1 (Y 0), tile 1; the background at x 248-255 is tile 1 too
(wr #x2006 #x20) (wr #x2006 #x1F) (wr #x2007 #x01)
(wr #x2003 0) (wr #x2004 0) (wr #x2004 1) (wr #x2004 0) (wr #x2004 254)
(wr #x2006 0) (wr #x2006 0)
(wr #x2001 #x1E)                        ; background and sprites, no left clip
(to-dot 0 1)
(to-dot 0 20)
;; the flags a dot makes show from the next dot [ACCURACYCOIN $2002 flag timing, 2]
(to-dot 1 240)
;; line 0 is over, so its pixels are there
(check "a tile: pixel (0,0) is background colour 3, $30" (screen-pixel 0 0) (aref *rgb* #x30))
(check "pixel (8,0) is the backdrop, $0F" (screen-pixel 8 0) (aref *rgb* #x0F))
(loop until (= *ppu-dot* 256) do (ppu-dot))
(check "pixel (254,1) made at dot 255: its sprite 0 hit not in PPUSTATUS yet" *s0hit* 0)
(ppu-dot)
(check "sprite 0 hit from dot 256 on, the dot after its pixel's" *s0hit* 1)
(to-dot 1 260)
(check "sprite 0 at X 254 on line 1: pixel (254,1) is the sprite's, $16"
       (screen-pixel 254 1) (aref *rgb* #x16))
(check "sprite 0 hit at X 254 [ACCURACYCOIN Sprite 0 Hit behavior, 6]" *s0hit* 1)

;; nine sprites on line 0: the ninth's range check is dot 130's (each copied sprite takes 8 dots from 65), and the
;; overflow shows from dot 131 on [ACCURACYCOIN $2002 flag timing, 2]
(fresh)
(to-dot 261 2)
(wr #x2003 0)
(dotimes (k 9) (wr #x2004 0) (wr #x2004 1) (wr #x2004 0) (wr #x2004 (* 8 k)))
(wr #x2001 #x18)
(to-dot 0 60)
(loop until (= *ovf* 1) do (ppu-dot))
(check "nine sprites in range: the overflow from line 0's dot 131" (if (= *ppu-line* 0) (- *ppu-dot* 1) 999) 131)

;;; ---- the APU's length counters and the DMC ------------------------------------------------------------

(fresh)
(check "length: pulse 1 off before its $4003 write [ACCURACYCOIN APU Length Counter, 1]" (logand (rd #x4015) 1) 0)
(wr #x4015 #x01)
(wr #x4003 #x08)                        ; index 1: 254
(check "length: on after $4003 [2]" (logand (rd #x4015) 1) 1)
(check "length: the table's 254 for index 1 [APU Length Table, 3]" (aref *len* 0) 254)
(wr #x4015 #x00)
(check "length: cleared when the channel is disabled [6]" (aref *len* 0) 0)
(wr #x4003 #x08)
(check "length: not loaded while the channel is disabled [7]" (aref *len* 0) 0)
(wr #x4010 #x8F) (wr #x4012 #x00) (wr #x4013 #x00)          ; IRQ on, the fastest rate, one byte at $C000
(wr #x4015 #x10)
(idle 6)
(check "DMC: playing, $4015 bit 4 [Delta Modulation Channel, 1]" (logand (rd #x4015) #x10) #x10)
(rd #x8000)                             ; a read cycle for the DMA to halt
(m6502-bus-read8 #x8000)
(check "DMC: the one byte read, the sample's end" *dmc-left* 0)
(check "DMC: its IRQ flag at the end, IRQ on [8]" (logand (rd #x4015) #x80) #x80)
(wr #x4015 #x00)
(check "DMC: a $4015 write clears its IRQ flag [A]" *dmc-irq* 0)

;; the DMC DMA's halt: a reload DMA's on a put (odd) cycle, a load DMA's on a get (even) one [NESDEV DMA]
(fresh)
(setq *dmc-left* 5 *dmc-buf-full* 0 *dmc-dma* 0)
(dmc-want 0)
(check "DMC: a reload DMA's halt on a put cycle" (logand *dmc-dma-at* 1) 1)
(setq *dmc-dma* 0)
(dmc-want 1)
(check "DMC: a load DMA's halt on a get cycle" (logand *dmc-dma-at* 1) 0)
(setq *dmc-dma* 0 *dmc-left* 0)
;; the shift register's last bit with the sample stopped before it, J cycles after a put cycle: the timer at 2
;; reloads on the third get cycle, R; a stop in the APU cycle before R (R-2, R-1) still starts the DMA, cut after
;; its halt; one earlier drops it; one at R, after the reload scheduled it, lets it go on [NESDEV DMA, "explicit
;; abort"; ACCURACYCOIN Explicit DMA Abort]
(defun dmc-last-bit (timer)
  "the DMC on its shift register's last bit, a byte in the buffer, the timer at TIMER, the next cycle a get"
  (fresh)
  (setq *dmc-ctrl* #x0F *dmc-left* 5 *dmc-buf-full* 1 *dmc-bits* 1 *dmc-timer* timer *dmc-dma* 0 *dmc-abort* 0)
  (when (= (logand *cycles* 1) 0) (rd #x0000))
  (setq *dmc-timer* timer))
(dolist (c '((0 "R-4" 0 0) (1 "R-3" 0 0) (2 "R-2" 1 1) (3 "R-1" 1 1) (4 "R" 1 0)))
  (dmc-last-bit 2)
  (idle (first c))
  (wr #x4015 0)
  (idle (- 4 (first c)))
  (check (format nil "DMC: stopped at ~A: a DMA ~D, cut ~D" (second c) (third c) (fourth c))
         (+ (* 2 *dmc-dma*) *dmc-abort*) (+ (* 2 (third c)) (fourth c))))
;; the sample's last byte read in the APU cycle before R: the same cut DMA [ACCURACYCOIN Implicit DMA Abort]
(dmc-last-bit 1)
(setq *dmc-left* 1 *dmc-buf-full* 0)
(idle 2)
(dmc-byte #x55)
(idle 1)
(check "DMC: a 1-byte sample read at R-1: a DMA, cut" (+ (* 2 *dmc-dma*) *dmc-abort*) 3)
;; $4010 written in the cycle the timer reloads: the new rate's period [ACCURACYCOIN DMC Reload Timing]
(dolist (c '((0 "in the reload's cycle" 213) (1 "a cycle after the reload" 26)))
  (dmc-last-bit 0)
  (setq *dmc-left* 0)
  (idle (first c))
  (wr #x4010 #x00)
  (check (format nil "DMC: $4010 written ~A: the timer at ~D" (second c) (third c)) *dmc-timer* (third c)))
(setq *dmc-dma* 0 *dmc-abort* 0 *dmc-left* 0)

;; one of the chip's actions (src/isa/ppu2c02/actions.lisp) by itself
(defun act (name &optional (field 0))
  (isa.ppu2c02::run-action isa.ppu2c02::*chip* (isa.ppu2c02::action-word name field)))

;; the background shifters' serial inputs: 0 into the low plane, 1 into the high one, the attribute latch into the
;; attribute's [ACCURACYCOIN BG Serial In]
(fresh)
(setq *bg-lo* 0 *bg-hi* 0 *at-lo* 0 *at-hi* 0 *at-latch* 2)
(act 'shift)
(check "BG shifters: one shift brings in low 0, high 1, attribute 0 and 1 (the latch's %10)"
       (logior (ash (logand *bg-lo* 1) 3) (ash (logand *bg-hi* 1) 2) (ash (logand *at-lo* 1) 1) (logand *at-hi* 1)) 5)

;; the pre-render line's sprite fetch takes it as line 5: a sprite still in secondary OAM at Y 0 gives its row 5 for
;; line 0, one out of range of line 5 gives nothing [ACCURACYCOIN Sprites On Scanline 0]
(fresh)
(mem-write 8 (+ +chr+ 16 5) #x80)       ; tile 1, row 5: its left pixel
(setq *nunits* 2 *spr-y* 0 *spr-tile* 1 *spr-attr* 0 *spr-x* 40)
(setq *at-line* 261)
(act 'sprite-low)
(act 'sprite-high)
(act 'load-unit 0)
(setq *spr-y* 200)
(act 'sprite-low)
(act 'sprite-high)
(act 'load-unit 1)
(check "pre-render fetch: Y 0 is in range of line 5, its row 5" (aref *unit-lo* 0) #x80)
(check "pre-render fetch: Y 200 is out of range, transparent" (aref *unit-lo* 1) 0)

;; secondary OAM's address: its wrap past 31 raises the flag that holds it at 0 [ACCURACYCOIN Frozen OAM2 Increment]
(fresh)
(setq *oam2-addr* 30 *oam2-full* 0)
(act 'oam2-next)
(act 'oam2-next)
(check "OAM2 address: 30, 31, then the wrap to 0 raises the flag" (+ *oam2-addr* (* 64 *oam2-full*)) 64)
(act 'oam2-next)
(check "... and with the flag up it stays at 0" (+ *oam2-addr* (* 64 *oam2-full*)) 64)

;; a PPUMASK write takes effect 3 dots later [ACCURACYCOIN Frozen OAM2 Increment, Misaligned OAM2 Address]
(fresh)
(setq *ppu-ready* 1 *ppu-line* 100 *ppu-dot* 10)
(ppu-write 1 #x1E)
(ppu-dot)
(ppu-dot)
(check "PPUMASK: 2 dots after the write, still the old value" *ppu-mask* 0)
(ppu-dot)
(check "PPUMASK: the 3rd dot takes the written $1E" *ppu-mask* #x1E)

;; a sprite unit's counter runs in forced blanking, its shifter does not [ACCURACYCOIN Stale Sprite Shift Regs]
(fresh)
(dotimes (i 8) (setf (aref *unit-x* i) 200 (aref *unit-on* i) 0))
(setf (aref *unit-x* 0) 2 (aref *unit-lo* 0) #x80)
(act 'units-step 0)
(act 'units-step 0)
(check "sprite unit: rendering off, its counter 2 counted to 0" (aref *unit-x* 0) 0)
(act 'units-step 0)
(check "... then it draws, its shifter held while rendering is off" (+ (* 256 (aref *unit-on* 0)) (aref *unit-lo* 0)) #x180)
(act 'units-step 1)
(check "... and shifts once rendering is on" (aref *unit-lo* 0) 0)

;; with secondary OAM's writes off (OAMADDR past the end), the even dots read OAM2[OAM2 address] into the buffer
;; [ACCURACYCOIN $2004 Stress Test: "03 FF 03 FB ..."]
(fresh)
(setq *eval-state* 3 *oam2-addr* 2 *oam-addr* 0 *oam-buf* 0)
(oam2-write 2 #x03)
(setq *at-line* 10)
(act 'eval-write 0)
(check "evaluation done: an even dot's buffer is secondary OAM's byte at its address" *oam-buf* #x03)

;;; ---- sprite evaluation from a misaligned OAMADDR ----------------------------------------------------------

(fresh)
(to-dot 261 2)
(wr #x2003 0)
(dotimes (k 256) (wr #x2004 #xF0))      ; every sprite off the screen
(wr #x2003 1)                           ; byte 1 (sprite 0's tile) read as the first Y
(wr #x2004 #x00)                        ; ... in range of line 0
(wr #x2001 #x18)
(to-dot 0 10)                           ; after the pre-render line's fetches set OAMADDR to 0
(wr #x2003 1)
(to-dot 0 300)
(check "evaluation from OAMADDR 1: the first byte read is taken as Y, four bytes copied"
       (+ (* 256 (mem-read 8 +oam2+)) (mem-read 8 (+ +oam2+ 3))) #x00F0)
(check "... and it is the line's sprite 0 [ACCURACYCOIN Misaligned OAM behavior, 1]" *eval-sprite0* 1)

;; its X byte ($F0, byte 4) out of range of line 0: OAMADDR goes from 5 back to 4, whose $F0 is no Y in range, so the
;; $00 at byte 5 is never taken as a Y [ACCURACYCOIN Misaligned OAM behavior, 4]
(fresh)
(to-dot 261 2)
(wr #x2003 0)
(dotimes (k 256) (wr #x2004 #xF0))
(wr #x2003 1)
(wr #x2004 #x00)
(wr #x2003 5)
(wr #x2004 #x00)
(wr #x2001 #x18)
(to-dot 0 10)
(wr #x2003 1)
(to-dot 0 300)
(check "evaluation from OAMADDR 1, X out of range: one sprite found, byte 5's $00 not taken" *eval-found* 1)

;;; ---- the mappers ------------------------------------------------------------------------------------------

(defun cart-banks (mapper prg chr)
  "a board of MAPPER with PRG bytes of PRG ROM and CHR bytes of CHR ROM, each 8 KiB PRG bank's first byte its
   number, each 1 KiB CHR bank's first byte its number; powered on"
  (fresh)
  (setq *mapper* mapper *prg-size* prg *chr-size* chr *chr-ram* 0 *prg-ram-size* 8192)
  (dotimes (k (floor prg 8192)) (mem-write 8 (+ +prg-rom+ (* k 8192)) k))
  (dotimes (k (floor chr 1024)) (mem-write 8 (+ +chr+ (* k 1024)) k))
  (nes-power-on))

(defun bytes4 (a b c d) "four bytes as one number, for CHECK's EQL" (+ (* 16777216 a) (* 65536 b) (* 256 c) d))

(defun mmc1-write (a v)
  "MMC1's register at A takes V's low 5 bits, a bit a write, each write a cycle apart from the last"
  (dotimes (k 5) (wr a (logand (ash v (- k)) 1)) (rd 0)))

;; MMC1 [NESDEV MMC1]: power on fixes the last bank at $C000; five writes fill a register
(cart-banks 1 131072 32768)
(check "MMC1: power on, $C000 the last 16 KiB (8 KiB bank 14)" (rd #xC000) 14)
(mmc1-write #xE000 3)
(check "MMC1: PRG bank 3 at $8000 (8 KiB bank 6), mode 3" (rd #x8000) 6)
(mmc1-write #x8000 #x08)                ; PRG mode 2: the first bank fixed at $8000, CHR 8 KiB, one screen
(check "MMC1: mode 2 fixes bank 0 at $8000 and switches $C000 to bank 3" (+ (* 256 (rd #x8000)) (rd #xC000)) 6)
(mmc1-write #x8000 #x10)                ; CHR mode 1: 4 KiB banks
(mmc1-write #xA000 5)
(mmc1-write #xC000 2)
(check "MMC1: CHR 4 KiB banks 5 and 2 at $0000 and $1000 (1 KiB 20 and 8)"
       (+ (* 256 (chr-read #x0000)) (chr-read #x1000)) (+ (* 256 20) 8))
;; a read-modify-write's two writes on consecutive cycles: the second is not taken
(wr #x8000 #x80)                        ; reset the shift register (PRG mode 3)
(rd 0)
(wr #xE000 1)
(wr #xE000 0)                           ; the next cycle: not taken
(dotimes (k 4) (rd 0) (wr #xE000 (if (= k 0) 0 1)))
(check "MMC1: of two writes on consecutive cycles only the first counts: %11101, bank 13 (8 KiB 26, wrapped 10)"
       (rd #x8000) 10)

;; UxROM and CNROM [NESDEV UxROM, CNROM]
(cart-banks 2 131072 8192)
(wr #x8000 5)
(check "UxROM: bank 5 at $8000 (8 KiB 10), the last at $C000 (14)" (+ (* 256 (rd #x8000)) (rd #xC000)) (+ (* 256 10) 14))
(cart-banks 3 32768 32768)
(wr #x8000 2)
(check "CNROM: CHR bank 2 (1 KiB 16 at $0000)" (chr-read #x0000) 16)

;; MMC3 [NESDEV MMC3]: R6 and R7, the PRG mode's swap, R0's 2 KiB and R2's 1 KiB banks
(cart-banks 4 131072 65536)
(wr #x8000 6) (wr #x8001 3)
(wr #x8000 7) (wr #x8001 5)
(check "MMC3: R6 3 at $8000, R7 5 at $A000, 14 at $C000, 15 at $E000"
       (bytes4 (rd #x8000) (rd #xA000) (rd #xC000) (rd #xE000)) (bytes4 3 5 14 15))
(wr #x8000 #x46)
(check "MMC3: PRG mode 1 puts R6 at $C000 and 14 at $8000" (bytes4 0 0 (rd #x8000) (rd #xC000)) (bytes4 0 0 14 3))
(wr #x8000 0) (wr #x8001 9)
(wr #x8000 2) (wr #x8001 33)
(check "MMC3: R0 9 -> 1 KiB 8 and 9 at $0000, R2 33 at $1000"
       (bytes4 0 (chr-read 0) (chr-read #x400) (chr-read #x1000)) (bytes4 0 8 9 33))
;; the IRQ counter: a rise of A12 after 3 cycles low clocks it; the latch at 0, the IRQ when it counts to 0
(wr #xC000 2) (wr #xC001 0) (wr #xE001 0)
(defun a12-pulse (low)
  "A12 low for LOW master clocks, then high"
  (ppu-bus 0) (setq *master* (+ *master* low) *ppu-next* (+ *master* 4)) (ppu-bus #x1000))
(a12-pulse 100)
(check "MMC3: the first clock takes the latch, 2" *irq-count* 2)
(a12-pulse 16)
(check "MMC3: A12 low for 16 master clocks is no clock" *irq-count* 2)
(a12-pulse 100)
(a12-pulse 100)
(check "MMC3: two clocks more: 0, and the IRQ" (bytes4 0 0 *irq-count* (logand *irq-sources* +irq-mapper+))
       (bytes4 0 0 0 +irq-mapper+))
(wr #xE000 0)
(check "MMC3: $E000 turns the IRQ off and drops it" (logand *irq-sources* +irq-mapper+) 0)

;; PRG RAM from the header [NESDEV INES, NES 2.0]
(let ((h (stage-alloc 16)))
  (dotimes (k 16) (mem-write 8 (+ h k) 0))
  (check "iNES: byte 8 = 0 means 8 KiB of PRG RAM" (prg-ram-bytes h) 8192)
  (mem-write 8 (+ h 7) #x08)
  (check "NES 2.0: byte 10 = 0, no PRG RAM" (prg-ram-bytes h) 0)
  (mem-write 8 (+ h 10) #x70)
  (check "NES 2.0: byte 10 = $70, 8 KiB of battery RAM" (prg-ram-bytes h) 8192))

;;; ---- the 2A03 on the bus: its operand bytes are the ones its fetch cycles read -------------------------------

(defun cpu-at (pc sp)
  "the CPU about to run the instruction at PC, its stack pointer SP, no interrupt pending"
  (setf (m6502-pc *cpu*) pc (m6502-npc *cpu*) pc (m6502-rst *cpu*) 0 (m6502-ipoll *cpu*) 0 (m6502-nmi *cpu*) 0
        (m6502-halt *cpu*) +halt-run+ (m6502-s *cpu*) sp))

;; JSR $1234 at $01F0 with S at $F3: its second push ($F2, the return address's low byte) lands on its own operand's
;; high byte at $01F2, which its last cycle reads: the jump goes to $F234 [ACCURACYCOIN JSR Edge Cases]
(fresh)
(wr #x01F0 #x20) (wr #x01F1 #x34) (wr #x01F2 #x12)
(cpu-at #x01F0 #xF3)
(isa.m6502::rp2a03-step *cpu*)
(check "JSR: its operand's high byte read after the push that overwrote it: $F234" (m6502-pc *cpu*) #xF234)

;; BRK and an NMI: the vector is picked by the NMI seen by its 4th cycle (PCL pushed), and the sequence polls no
;; interrupt at its end, so an NMI seen later waits for the handler's first instruction [ACCURACYCOIN NMI Overlap BRK]
(defun brk-with-vbl-at (at)
  "BRK at $0200 with VBlank's NMI rising AT master clocks into it; NMI's handler at $0300, IRQ's at $0400 (NOPs)"
  (fresh)
  (mem-write 8 (+ +prg-rom+ #x7FFA) #x00) (mem-write 8 (+ +prg-rom+ #x7FFB) #x03)
  (mem-write 8 (+ +prg-rom+ #x7FFE) #x00) (mem-write 8 (+ +prg-rom+ #x7FFF) #x04)
  (wr #x0200 #x00) (wr #x0201 #x00) (wr #x0300 #xEA) (wr #x0400 #xEA)
  (cpu-at #x0200 #xFD)
  (setq *ppu-ready* 1 *ppu-ctrl* #x80 *vbl* 0 *vbl-suppress* 0 *nmi-line* 0 *nmi-seen* 0
        *ppu-line* 241 *ppu-dot* 1 *ppu-next* (+ *master* at))
  (isa.m6502::rp2a03-step *cpu*))
(brk-with-vbl-at 40)
(check "BRK, the NMI seen in its 4th cycle: the NMI's vector ($0300)" (m6502-pc *cpu*) #x0300)
(brk-with-vbl-at 52)
(check "BRK, the NMI seen in its 5th cycle: the IRQ's vector ($0400)" (m6502-pc *cpu*) #x0400)
(isa.m6502::rp2a03-step *cpu*)
(check "... the handler's first instruction runs before the NMI" (m6502-pc *cpu*) #x0401)
(isa.m6502::rp2a03-step *cpu*)
(check "... then the NMI" (m6502-pc *cpu*) #x0300)

;; SHY $0500,X with Y $A5: the value is Y AND the address's high byte + 1 ($06), $04; a DMC DMA whose halt is the
;; address's fix read, the cycle before the write, leaves the high byte out: $A5 [ACCURACYCOIN SH*, error 7]
(defun shy-with-dma (dma)
  "SHY $0500,X at $0200, X 0, Y $A5; with DMA 1 a DMC DMA due at the instruction's fourth cycle -> the byte at $0500"
  (fresh)
  (wr #x0200 #x9C) (wr #x0201 #x00) (wr #x0202 #x05) (wr #x0500 #xFF)
  (cpu-at #x0200 #xFD)
  (setf (aref (m6502-r *cpu*) +rx+) 0 (aref (m6502-r *cpu*) +ry+) #xA5)
  (when (= dma 1)
    (setq *dmc-left* 5 *dmc-buf-full* 0 *dmc-dma* 1 *dmc-abort* 0 *dmc-dma-at* (+ *cycles* 4)))
  (isa.m6502::rp2a03-step *cpu*)
  (rd #x0500))
(check "SHY: Y AND the high byte + 1" (shy-with-dma 0) #x04)
(check "SHY: a DMA halting on its fix read leaves the high byte out" (shy-with-dma 1) #xA5)

;;; ---- PAL: the 2A07 and the 2C07 [NESDEV "Clock rate", "PPU frame timing", "APU"] ----------------------------

(tv-set 2)
(fresh)
(check "PAL: 16 master clocks a CPU cycle, 5 a dot, the pre-render line 311"
       (bytes4 0 *cpu-div* *dot-div* (- *pre-line* 256)) (bytes4 0 16 5 55))
(check "PAL: the noise's longest period 3778" (aref *nz-periods* 15) 3778)
(check "PAL: the DMC's slowest period 398" (aref *dmc-rates* 0) 398)
(to-dot 241 2)
(let ((m *master*))
  (to-dot 242 0)
  (to-dot 241 2)
  (check "PAL: a frame of 312 lines of 341 dots, 531960 master clocks, within a CPU cycle"
         (if (< (abs (- (- *master* m) 531960)) 16) 1 0) 1))
(to-dot 310 2)
(check "PAL: line 310 still in VBlank" *vbl* 1)
(to-dot 311 2)
(check "PAL: VBlank cleared at line 311, dot 1" *vbl* 0)
;; rendering on, two frames from line 0: the 2C07 skips no dot on its odd frames
(wr #x2001 #x08)
(to-dot 0 10)
(let ((m *master*))
  (to-dot 1 0)
  (to-dot 0 10)
  (to-dot 1 0)
  (to-dot 0 10)
  (check "PAL: rendering on, two frames are 2 x 531960 master clocks, no dot skipped"
         (if (< (abs (- (- *master* m) (* 2 531960))) 16) 1 0) 1))
(fresh)
(loop until (not (get-cycle-p)) do (rd 0))
(wr #x4017 0)
(idle 4)
(idle 33251)
(check "PAL: frame counter, no flag at 33251" *fc-flag* 0)
(idle 1)
(check "PAL: frame counter, the flag at 33252" *fc-flag* 1)
(setq *ppu-mask* #x20)
(check "PAL: PPUMASK's bit 5 is the 2C07's green, kept as the screen's bit 1" (emphasis) 2)
(tv-set 1)

(format t "~D wrong~%" *fails*)
