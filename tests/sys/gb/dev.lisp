;;;; dev.lisp - the Game Boy's hardware on hand-made cases: the boot ROM's end state, the timer, the controllers,
;;;; the PPU's modes and pixels, the OAM DMA, the buttons, the serial port, the APU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU runs here: each case writes and reads the bus as the GBSM83's accesses
;;;; would (GB-READ8, GB-WRITE8) and moves the devices an M-cycle at a time
;;;; (GB-MCYCLE). The values are Pan Docs' own [PANDOCS]: the "Power-Up Sequence"
;;;; table's DMG column, the timer overflow's worked example ("Timer obscure
;;;; behaviour"), the controllers' banking rules, the mode lengths and the OBJ
;;;; penalty algorithm ("Rendering overview"), the serial clock's 8192 Hz.
;;;; Each line says "ok" or what it got and expected.

(in-package :sys.gb)

(defparameter *fails* 0)

(defun check (what got expected)
  (if (eql got expected)
      (format t "~A: ok~%" what)
      (progn (setq *fails* (+ *fails* 1))
             (format t "~A: BAD, got ~X expected ~X~%" what got expected))))

(defun cycles (n) (dotimes (i n) (gb-mcycle)))

(defun fresh ()
  "power on without a boot ROM, the LCD off and the timer stopped, no cartridge"
  (setq *boot-on* 0 *cart-rom-size* 0 *cart-mbc* +mbc-none+ *cart-ram-size* 0 *cart-rtc* 0 *cart-battery* 0
        *audio-on* 0)
  (gb-power-on)
  (gb-write8 #xFF40 0)
  (setq *if* 0))

;;; ---- the boot ROM's end state ----------------------------------------------------------------------

(setq *boot-on* 0 *cart-rom-size* 0 *cart-ram-size* 0 *audio-on* 0)
(gb-power-on)
(loop for (a v) in '((#xFF00 #xCF) (#xFF01 #x00) (#xFF02 #x7E) (#xFF04 #xAB) (#xFF05 #x00) (#xFF06 #x00)
                     (#xFF07 #xF8) (#xFF0F #xE1) (#xFF10 #x80) (#xFF11 #xBF) (#xFF12 #xF3) (#xFF13 #xFF)
                     (#xFF14 #xBF) (#xFF16 #x3F) (#xFF17 #x00) (#xFF18 #xFF) (#xFF19 #xBF) (#xFF1A #x7F)
                     (#xFF1B #xFF) (#xFF1C #x9F) (#xFF1D #xFF) (#xFF1E #xBF) (#xFF20 #xFF) (#xFF21 #x00)
                     (#xFF22 #x00) (#xFF23 #xBF) (#xFF24 #x77) (#xFF25 #xF3) (#xFF26 #xF1) (#xFF40 #x91)
                     (#xFF41 #x85) (#xFF42 #x00) (#xFF43 #x00) (#xFF44 #x00) (#xFF45 #x00) (#xFF46 #xFF)
                     (#xFF47 #xFC) (#xFF4A #x00) (#xFF4B #x00) (#xFFFF #x00))
      do (check (format nil "boot state: $~4,'0X" a) (gb-read8 a) v))
(check "boot state: an I/O address with no register, $FF03" (gb-read8 #xFF03) #xFF)

;;; ---- the timer ---------------------------------------------------------------------------------------

;; Pan Docs' worked example: SYS (the M-cycle count's low byte) $2B, TAC $FD, TIMA $FE, TMA $23
(fresh)
(setq *sys* (* 4 #x2B))
(gb-write8 #xFF07 #xFD) (gb-write8 #xFF06 #x23) (gb-write8 #xFF05 #xFE)
(loop for (tima iff) in '((#xFF #xE0) (#xFF #xE0) (#xFF #xE0) (#xFF #xE0) (#x00 #xE0) (#x23 #xE4) (#x23 #xE4))
      for sys from #x2C
      do (gb-mcycle)
         (check (format nil "timer example: SYS $~2,'0X TIMA" sys) (gb-read8 #xFF05) tima)
         (check (format nil "timer example: SYS $~2,'0X IF" sys) (gb-read8 #xFF0F) iff))
;; a write to TIMA in cycle A: no reload, no interrupt
(fresh)
(setq *sys* (* 4 #x2F))
(gb-write8 #xFF07 #x05) (gb-write8 #xFF06 #x23) (gb-write8 #xFF05 #xFF)
(gb-mcycle)
(check "TIMA written in cycle A: it overflowed to 0" (gb-read8 #xFF05) 0)
(gb-write8 #xFF05 #x80)
(gb-mcycle)
(check "TIMA written in cycle A: the value written stays" (gb-read8 #xFF05) #x80)
(check "TIMA written in cycle A: no timer interrupt" (logand (gb-read8 #xFF0F) 4) 0)
;; a write to TIMA in cycle B is lost; one to TMA in cycle B is copied
(fresh)
(setq *sys* (* 4 #x2F))
(gb-write8 #xFF07 #x05) (gb-write8 #xFF06 #x23) (gb-write8 #xFF05 #xFF)
(gb-mcycle) (gb-mcycle)
(gb-write8 #xFF05 #x80)
(check "TIMA written in cycle B: TMA's copy wins" (gb-read8 #xFF05) #x23)
(fresh)
(setq *sys* (* 4 #x2F))
(gb-write8 #xFF07 #x05) (gb-write8 #xFF06 #x23) (gb-write8 #xFF05 #xFF)
(gb-mcycle) (gb-mcycle)
(gb-write8 #xFF06 #x42)
(check "TMA written in cycle B: TIMA takes it too" (gb-read8 #xFF05) #x42)
;; DIV: a write clears it, and the selected bit at 1 ticks TIMA
(fresh)
(setq *sys* #x0008)                     ; T bit 3 set: TAC 01's bit
(gb-write8 #xFF07 #x05) (gb-write8 #xFF05 #x10)
(gb-write8 #xFF04 #x99)
(check "a DIV write with the selected bit at 1: TIMA ticks" (gb-read8 #xFF05) #x11)
(check "a DIV write: DIV reads 0" (gb-read8 #xFF04) 0)
(cycles 64)
(check "DIV after 64 M-cycles (16384 Hz)" (gb-read8 #xFF04) 1)
;; TAC: turning the timer off with the selected bit at 1 ticks TIMA (the monochrome consoles')
(fresh)
(setq *sys* #x0008)
(gb-write8 #xFF07 #x05) (gb-write8 #xFF05 #x10)
(gb-write8 #xFF07 #x01)
(check "TAC off with the selected bit at 1: TIMA ticks" (gb-read8 #xFF05) #x11)
;; the rates: TAC 00 every 256 M-cycles
(fresh)
(setq *sys* 0)
(gb-write8 #xFF07 #x04) (gb-write8 #xFF05 0)
(cycles 255)
(check "TAC 00: 255 M-cycles, no count yet" (gb-read8 #xFF05) 0)
(cycles 1)
(check "TAC 00: 256 M-cycles, one count" (gb-read8 #xFF05) 1)

;;; ---- the controllers ---------------------------------------------------------------------------------

(defun rom-image (banks)
  "a ROM of BANKS banks in the slot, each bank's bytes its number (low and high byte at its first two)"
  (setq *cart-rom-size* (* banks #x4000))
  (dotimes (b banks)
    (mem-write 8 (+ +cart-rom+ (* b #x4000)) (logand b #xFF))
    (mem-write 8 (+ +cart-rom+ (* b #x4000) 1) (ash b -8))))

(defun bankx () (logior (gb-read8 #x4000) (ash (gb-read8 #x4001) 8)))
(defun bank0 () (logior (gb-read8 #x0000) (ash (gb-read8 #x0001) 8)))

(fresh)
(rom-image 128)                         ; 2 MiB: the 2-bit register is ROM bits 5-6
(setq *cart-mbc* +mbc1+) (cart-power-on)
(check "MBC1 at power on: $4000 shows bank 1" (bankx) 1)
(gb-write8 #x2000 #x00)
(check "MBC1 bank 0 written: bank 1" (bankx) 1)
(gb-write8 #x2000 #xE5)
(check "MBC1 $E5 written: its low 5 bits, bank 5" (bankx) 5)
(gb-write8 #x4000 2)
(check "MBC1 the 2-bit register 2: bank $45" (bankx) #x45)
(check "MBC1 mode 0: $0000 shows bank 0" (bank0) 0)
(gb-write8 #x6000 1)
(check "MBC1 mode 1: $0000 shows bank $40" (bank0) #x40)
(gb-write8 #x2000 #x20)
(check "MBC1 $20 written (low 5 bits 0, read as 1): bank $41" (bankx) #x41)
(fresh)
(rom-image 16)                          ; 256 KiB: the bank masked to 4 bits
(setq *cart-mbc* +mbc1+) (cart-power-on)
(gb-write8 #x2000 #x13)
(check "MBC1 256 KiB, $13 written: masked to bank 3" (bankx) 3)
(gb-write8 #x2000 #x10)
(check "MBC1 256 KiB, $10 written (not 0, so not 1): masked to bank 0" (bankx) 0)
(fresh)
(rom-image 512)                         ; 8 MiB
(setq *cart-mbc* +mbc5+) (cart-power-on)
(check "MBC5 at power on: bank 1 at $4000 [MOONEYE emulator-only/mbc5]" (bankx) 1)
(gb-write8 #x2000 0)
(check "MBC5 bank 0 written: bank 0" (bankx) 0)
(gb-write8 #x3000 1)
(check "MBC5 the 9th bit: bank $100" (bankx) #x100)
(gb-write8 #x2000 #x2A)
(check "MBC5 $12A" (bankx) #x12A)
(fresh)
(rom-image 16)
(setq *cart-mbc* +mbc2+ *cart-ram-size* 512) (cart-power-on)
(gb-write8 #x2100 #x07)
(check "MBC2 address bit 8 set: the ROM bank, 7" (bankx) 7)
(gb-write8 #x0000 #x0A)
(gb-write8 #xA005 #x3C)
(check "MBC2 RAM: the low nibble kept, the high one 1" (gb-read8 #xA005) #xFC)
(check "MBC2 RAM: repeated every 512 bytes" (gb-read8 #xA205) #xFC)
(gb-write8 #x0000 #x00)
(check "MBC2 RAM disabled reads $FF" (gb-read8 #xA005) #xFF)
(fresh)
(rom-image 4)
(setq *cart-mbc* +mbc3+ *cart-rtc* 1 *cart-ram-size* #x8000) (cart-power-on)
(gb-write8 #x0000 #x0A)
(gb-write8 #x4000 #x08)
(gb-write8 #xA000 59)                   ; seconds
(gb-write8 #x4000 #x09)
(gb-write8 #xA000 59)                   ; minutes
(setq *rtc-dots* (- 4194304 8))         ; a second all but two M-cycles
(cycles 2)
(gb-write8 #x6000 0) (gb-write8 #x6000 1)
(gb-write8 #x4000 #x08)
(check "MBC3 clock: a second after 59:59, the seconds 0" (gb-read8 #xA000) 0)
(gb-write8 #x4000 #x09)
(check "MBC3 clock: and the minutes 0" (gb-read8 #xA000) 0)
(gb-write8 #x4000 #x0A)
(check "MBC3 clock: the hours 1" (gb-read8 #xA000) 1)
(gb-write8 #x4000 #x00)
(gb-write8 #xA123 #x11)
(gb-write8 #x4000 #x01)
(gb-write8 #xA123 #x77)
(gb-write8 #x4000 #x00)
(check "MBC3 RAM bank 1 written, bank 0 reads its own" (gb-read8 #xA123) #x11)
(gb-write8 #x4000 #x01)
(check "MBC3 RAM bank 1 again" (gb-read8 #xA123) #x77)

;;; ---- the PPU ---------------------------------------------------------------------------------------------

(defun lcd-start () (fresh) (gb-write8 #xFF40 #x91) (setq *if* 0))

(lcd-start)
(check "PPU: the LCD turned on, line 0 at dot 0, mode 0 until its first dot" (logand (gb-read8 #xFF41) 3) 0)
(cycles 1)
(check "PPU: line 0's first M-cycle, mode 2" (logand (gb-read8 #xFF41) 3) 2)
(cycles 19)
(check "PPU: dots 0-79, still mode 2" (logand (gb-read8 #xFF41) 3) 2)
(cycles 1)
(check "PPU: dot 80, mode 3" (logand (gb-read8 #xFF41) 3) 3)
(cycles 42)
(check "PPU: dot 251, still mode 3" (logand (gb-read8 #xFF41) 3) 3)
(cycles 1)
(check "PPU: dot 252 (172 dots of mode 3: SCX 0, no object), mode 0" (logand (gb-read8 #xFF41) 3) 0)
(cycles (- 114 64))
(check "PPU: 456 dots, line 1" (gb-read8 #xFF44) 1)
(cycles (* 114 143))
(check "PPU: line 144" (gb-read8 #xFF44) 144)
(check "PPU: VBlank, mode 1" (logand (gb-read8 #xFF41) 3) 1)
(check "PPU: the VBlank interrupt requested" (logand (gb-read8 #xFF0F) 1) 1)
(cycles (* 114 9))
(check "PPU: line 153 at its dot 0, LY 153" (gb-read8 #xFF44) 153)
(cycles 1)
(check "PPU: line 153 four dots in, LY reads 0" (gb-read8 #xFF44) 0)
(cycles 114)
(check "PPU: the next frame's line 0, mode 2" (logand (gb-read8 #xFF41) 3) 2)
;; the mode 2 select alone at line 144: the STAT interrupt with VBlank [MOONEYE ppu/vblank_stat_intr-GS]
(lcd-start)
(gb-write8 #xFF41 #x20)
(cycles (* 114 143))
(setq *if* 0)
(cycles 114)
(check "PPU: line 144 with STAT's mode 2 select: VBlank and STAT requested" (logand (gb-read8 #xFF0F) 3) 3)
(setq *if* 0)
(cycles (+ (* 114 10) 1))               ; mode 2 at line 0's first dot
(check "PPU: the next frame's line 0: STAT again (mode 2), no VBlank" (logand (gb-read8 #xFF0F) 3) 2)
(lcd-start)
(gb-write8 #xFF41 #x60)                 ; mode 2 and LYC selects, LYC 145
(gb-write8 #xFF45 145)
(cycles (* 114 144))
(setq *if* 0)
(cycles 114)
(check "PPU: the line 144 request ends: LYC = 145 rises again" (logand (gb-read8 #xFF0F) 2) 2)
;; mode 3's length: SCX mod 8, an object at X 0, one at X 8 over the tile's left edge
(lcd-start)
(gb-write8 #xFF43 3)
(setq *ppu-dot* 0 *ly* 0) (cycles 21)
(check "mode 3 with SCX 3: 175 dots" *mode3-len* 175)
(lcd-start)
(gb-write8 #xFF40 #x93)                 ; objects on
(setq *ppu-mode* 0)
(mem-write 8 (+ +oam+ 0) 16) (mem-write 8 (+ +oam+ 1) 0)    ; Y 16 (line 0), X 0
(setq *ppu-dot* 0 *ly* 0) (cycles 21)
(check "mode 3 with an object at X 0: 172 + 11" *mode3-len* 183)
(lcd-start)
(gb-write8 #xFF40 #x93)
(mem-write 8 (+ +oam+ 0) 16) (mem-write 8 (+ +oam+ 1) 8)    ; X 8: its leftmost pixel at 0, 7 pixels right of it
(setq *ppu-dot* 0 *ly* 0) (cycles 21)
(check "mode 3 with an object at X 8: 172 + (7 - 2) + 6" *mode3-len* 183)
;; VRAM blocked in mode 3, OAM in modes 2 and 3
(lcd-start)
(cycles 1)
(check "OAM in mode 2: reads $FF" (gb-read8 #xFE00) #xFF)
(check "VRAM in mode 2: readable" (gb-read8 #x8000) 0)
(cycles 20)
(check "VRAM in mode 3: reads $FF" (gb-read8 #x8000) #xFF)
;; the STAT interrupt: mode 0 selected, at mode 0's start; LYC = LY
(lcd-start)
(gb-write8 #xFF41 #x08) (setq *if* 0)
(cycles 63)
(check "STAT mode 0 selected: none before mode 0" (logand (gb-read8 #xFF0F) 2) 0)
(cycles 1)
(check "STAT mode 0 selected: the interrupt at mode 0" (logand (gb-read8 #xFF0F) 2) 2)
(lcd-start)
(gb-write8 #xFF45 3) (gb-write8 #xFF41 #x40) (setq *if* 0)
(cycles (* 114 3))
(check "STAT LYC = 3: the flag" (logand (gb-read8 #xFF41) 4) 4)
(check "STAT LYC = 3: the interrupt" (logand (gb-read8 #xFF0F) 2) 2)
;; the pixels: tile 1 all colour 3 at the map's first entry, BGP $E4; an object of colour 1 over it, OBP0 $E4
(lcd-start)
(gb-write8 #xFF40 0)
(dotimes (i 16) (gb-write8 (+ #x8010 i) #xFF))
(gb-write8 #x9800 1)
(gb-write8 #xFF47 #xE4)
(dotimes (i 8) (gb-write8 (+ #x8020 (* 2 i)) #xFF) (gb-write8 (+ #x8021 (* 2 i)) #x00))   ; tile 2: colour 1
(gb-write8 #xFE00 16) (gb-write8 #xFE01 12) (gb-write8 #xFE02 2) (gb-write8 #xFE03 0)       ; at x 4..11, line 0
(gb-write8 #xFF48 #xE4)
(gb-write8 #xFF40 #x93)
(cycles 21)
(check "pixel (0,0): the background's colour 3, shade 3" (screen-pixel 0 0) (shade-rgb 3))
(check "pixel (5,0): the object's colour 1, shade 1" (screen-pixel 5 0) (shade-rgb 1))
(check "pixel (9,0): still the object, over the next tile's colour 0" (screen-pixel 9 0) (shade-rgb 1))
(check "pixel (12,0): past the object, tile 0's colour 0" (screen-pixel 12 0) (shade-rgb 0))

;;; ---- the OAM DMA ---------------------------------------------------------------------------------------

(fresh)
(dotimes (i 160) (gb-write8 (+ #xC000 i) (logand (+ i 7) #xFF)))
(gb-write8 #xFF80 #x5A) (gb-write8 #xFE00 #x99) (gb-write8 #x8000 #x3C)
(gb-write8 #xFF46 #xC0)                 ; M = 0 [MOONEYE oam_dma_start]
(cycles 1)
(check "DMA M = 1: OAM still reads" (gb-read8 #xFE00) #x99)
(cycles 1)
(check "DMA M = 2: OAM reads $FF" (gb-read8 #xFE00) #xFF)
(check "DMA M = 2: the source's bus reads the transfer's byte" (gb-read8 #x0150) 7)
(check "DMA M = 2: the other bus (VRAM) reads" (gb-read8 #x8000) #x3C)
(check "DMA M = 2: HRAM reads" (gb-read8 #xFF80) #x5A)
(gb-write8 #xC000 #x11)
(cycles 159)
(check "DMA M = 161: OAM still $FF [MOONEYE oam_dma_timing]" (gb-read8 #xFE00) #xFF)
(check "DMA: a write to the source's bus was lost" (progn (setq *dma-active* 0) (prog1 (gb-read8 #xC000) (setq *dma-active* 1))) 7)
(cycles 1)
(check "DMA M = 162: OAM's first byte" (gb-read8 #xFE00) 7)
(check "DMA done: OAM's last byte" (gb-read8 #xFE9F) (logand (+ 159 7) #xFF))
(gb-write8 #xFF46 #xC0)
(cycles 100)
(gb-write8 #xFF46 #x80)                 ; a restart at M = 100 [MOONEYE oam_dma_restart]
(cycles 1)
(check "DMA restarted, M = 1: the old one still holds OAM" (gb-read8 #xFE00) #xFF)
(cycles 160)
(check "DMA restarted, M = 161: OAM $FF" (gb-read8 #xFE00) #xFF)
(cycles 1)
(check "DMA restarted, M = 162: the new one's first byte (VRAM's)" (gb-read8 #xFE00) #x3C)

;;; ---- the buttons, the serial port --------------------------------------------------------------------

(fresh)
(gb-write8 #xFF00 #x10)                 ; the action buttons selected
(setq *if* 0)
(pad-set (ash 1 13))                    ; circle: A
(check "JOYP with A pressed: bit 0 low" (gb-read8 #xFF00) #xDE)
(check "a press requests the joypad interrupt" (logand (gb-read8 #xFF0F) #x10) #x10)
(gb-write8 #xFF00 #x30)
(check "JOYP with nothing selected: $F" (gb-read8 #xFF00) #xFF)
(fresh)
(gb-write8 #xFF01 #x55) (gb-write8 #xFF02 #x81)
(setq *if* 0)
(cycles 1024)                           ; 8 bits at 8192 Hz: 4096 dots
(check "serial: 8 bits shifted, no partner: SB $FF" (gb-read8 #xFF01) #xFF)
(check "serial: SC's bit 7 cleared" (gb-read8 #xFF02) #x7F)
(check "serial: the interrupt" (logand (gb-read8 #xFF0F) 8) 8)

;;; ---- the APU ----------------------------------------------------------------------------------------------

(fresh)
(gb-write8 #xFF11 #x00)
(check "NR11 reads its duty, the length bits 1" (gb-read8 #xFF11) #x3F)
(gb-write8 #xFF26 #x00)
(check "NR52 off: NR12 cleared" (gb-read8 #xFF12) #x00)
(gb-write8 #xFF12 #xF0)
(check "NR52 off: NR12 takes no write" (gb-read8 #xFF12) #x00)
(gb-write8 #xFF26 #x80)
(gb-write8 #xFF17 #xF0) (gb-write8 #xFF16 #x3F) (gb-write8 #xFF19 #xC0)   ; CH2: DAC on, length 63, enabled, trigger
(check "CH2 triggered: NR52 bit 1" (logand (gb-read8 #xFF26) 2) 2)
(setq *sys* 0)
(cycles 2048)                           ; one DIV-APU event, the sequencer's step 0: a length clock
(check "CH2 length 63 after one length clock: off" (logand (gb-read8 #xFF26) 2) 0)

(format t "~D wrong~%" *fails*)
