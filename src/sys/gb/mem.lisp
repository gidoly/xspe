;;;; mem.lisp - the Game Boy's memory map: the cartridge, VRAM, work RAM, OAM, the I/O registers, HRAM, IE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PANDOCS "Memory Map", "Hardware Registers"]:
;;;;
;;;;   $0000-$7FFF  the cartridge's ROM (cart.lisp); the boot ROM over $0000-$00FF
;;;;                while it is mapped ($FF50, --boot-rom)
;;;;   $8000-$9FFF  VRAM; $FF during mode 3, writes lost (ppu.lisp)
;;;;   $A000-$BFFF  the cartridge's RAM or clock
;;;;   $C000-$DFFF  work RAM; $E000-$FDFF its echo ($C000-$DDFF)
;;;;   $FE00-$FE9F  OAM; $FF during modes 2 and 3, writes lost
;;;;   $FEA0-$FEFF  not usable: reads $00, or $FF while OAM is blocked; writes lost
;;;;                (a choice: Pan Docs gives the behaviour by revision)
;;;;   $FF00-$FF7F  the I/O registers; one with no register reads $FF
;;;;   $FF80-$FFFE  HRAM; $FFFF IE
;;;;
;;;; One M-cycle (GB-MCYCLE) moves every device: the timer and the serial port
;;;; with the system counter, the OAM DMA, the PPU and the APU by their dots, the
;;;; cartridge's clock. The CPU's bus access comes first in its M-cycle, and the
;;;; devices then move (GB-BUS-READ8, GB-BUS-WRITE8, which the GBSM83's bus
;;;; functions call, bus.lisp): an access sees the devices as the M-cycles
;;;; before it left them. A choice no source states; the other order puts
;;;; mooneye's rapid_toggle, boot_div and three of its PPU interrupt timings one
;;;; M-cycle off [MOONEYE]. GB-PEEK8 reads with no M-cycle and no effect.

(in-package :sys.gb)


(declaim (type u8 *boot-on* *svbk*) (type u32 *boot-size*))
(defparameter *boot-on* 0)              ; 1: the boot ROM is mapped
(defparameter *boot-size* 0)
(defparameter *svbk* 1)                 ; the Color's work RAM bank at $D000 (src/sys/gbc); 1 here

(defun gb-mcycle ()
  "one M-cycle of every device"
  (let ((dots (if (= *double* 1) 2 4)) (old *sys*))
    (declare (type u8 dots) (type u16 old))
    (setq *dots* (+ *dots* dots))
    (timer-tick)
    (serial-tick old *sys*)
    (dma-tick)
    (ppu-tick dots)
    (apu-tick dots)
    (when (= *cart-rtc* 1) (rtc-tick dots)))
  nil)

;; the Color's registers ($FF4C-$FF7F) answer here in its machine (src/sys/gbc); none on the Game Boy
(declaim (notinline io-read-more io-write-more))
(defun io-read-more (a) (declare (type u16 a) (ignore a)) #xFF)
(defun io-write-more (a v) (declare (type u16 a) (type u8 v) (ignore a v)) nil)

;;; ---- the map ----------------------------------------------------------------------------------

(defun dma-reads-vram-p ()
  "the running OAM DMA's source is VRAM: it holds the video bus, else the external one"
  (and (>= *dma-src* #x8000) (< *dma-src* #xA000)))

(defun gb-boot-off (v)
  (declare (type u8 v))
  (when (/= v 0) (setq *boot-on* 0))
  nil)

;; an access sees the devices as the M-cycles before it left them; then they move (:for)
(defbusmap gb (:bits 16 :sizes (8) :open #xFF :for ((gb-bus :after (gb-mcycle))))
  ;; the OAM DMA holds OAM and the bus it reads
  (dma-oam     #xFE00 #x0100 :read #xFF :write :ignored :when (= *dma-active* 1) :share 1)
  (dma-video   #x8000 #x2000 :value *dma-byte* :write :ignored :when (and (= *dma-active* 1) (dma-reads-vram-p))
               :share 1)
  (dma-low     #x0000 #x8000 :value *dma-byte* :write :ignored
               :when (and (= *dma-active* 1) (not (dma-reads-vram-p))) :share 1)
  (dma-high    #xA000 #x5E00 :value *dma-byte* :write :ignored
               :when (and (= *dma-active* 1) (not (dma-reads-vram-p))) :share 1)
  ;; the boot ROM lies over the cartridge for reads: $0000-$00FF, and a longer one from $0200
  (boot        #x0000 #x0100 :rom +bootrom+ :when (= *boot-on* 1) :share 1)
  (boot-more   #x0200 #x7E00 :rom +bootrom+ :from #x200 :limit *boot-size* :when (= *boot-on* 1) :share 1)
  (cart        #x0000 #x8000 :map cart :share 700000)
  (vram-shut   #x8000 #x2000 :read #xFF :write :ignored :when (vram-blocked-p) :share 1)
  (vram        #x8000 #x2000 :ram +vram+ :from (* *vbk* #x2000) :share 30000
               :after-write (mark-picture-page *gb-vram-marks* 512 (+ (* *vbk* #x2000) (- a #x8000))))
  (cart-ram    #xA000 #x2000 :map cart :share 30000)
  (wram        #xC000 #x1000 :ram +wram+ :share 100000)
  (wram-bank   #xD000 #x1000 :ram +wram+ :from (* *svbk* #x1000) :share 50000)
  (echo        #xE000 #x1000 :ram +wram+ :share 1)
  (echo-bank   #xF000 #x0E00 :ram +wram+ :from (* *svbk* #x1000) :share 1)
  (oam-shut    #xFE00 #x00A0 :read #xFF :write :ignored :when (oam-blocked-p) :share 1)
  (oam         #xFE00 #x00A0 :ram +oam+ :share 1000)
  ;; not usable: a write is lost, a read gives $00, or $FF while OAM is blocked
  (gap-write   #xFEA0 #x0060 :write :ignored :access :wo :share 1)
  (gap-shut    #xFEA0 #x0060 :read #xFF :when (oam-blocked-p) :share 1)
  (gap         #xFEA0 #x0060 :read 0 :share 1)
  ;; the I/O registers
  (joyp        #xFF00 1 :read (joyp-read) :write (joyp-write v))
  (sb          #xFF01 1 :value *sb*)
  (sc          #xFF02 1 :read (sc-read) :write (sc-write v))
  (div         #xFF04 1 :read (ash *sys* -8) :write (div-write))
  (tima        #xFF05 1 :value *tima* :write (tima-write v))
  (tma         #xFF06 1 :value *tma* :write (tma-write v))
  (tac         #xFF07 1 :read (logior *tac* #xF8) :write (tac-write v))
  (int-flags   #xFF0F 1 :value *if* :read (logior *if* #xE0) :store-mask #x1F)
  (apu         #xFF10 #x30 :read (apu-read a) :write (apu-write a v))
  (lcdc        #xFF40 1 :value *lcdc* :write (lcdc-write v))
  (stat        #xFF41 1 :read (stat-read) :write (stat-write v) :share 5000)
  (scy         #xFF42 1 :value *scy*)
  (scx         #xFF43 1 :value *scx*)
  (ly          #xFF44 1 :read (ly-read) :when (lcd-on-p) :share 5000)
  (ly-off      #xFF44 1 :read 0 :share 1)
  (lyc         #xFF45 1 :value *lyc* :write (lyc-write v))
  (dma         #xFF46 1 :value *dma-reg* :write (dma-write v))
  (bgp         #xFF47 1 :value *bgp*)
  (obp0        #xFF48 1 :value *obp0*)
  (obp1        #xFF49 1 :value *obp1*)
  (wy          #xFF4A 1 :value *wy*)
  (wx          #xFF4B 1 :value *wx*)
  (boot-off    #xFF50 1 :write (gb-boot-off v))
  (io-more     #xFF00 #x80 :read (io-read-more a) :write (io-write-more a v))
  (hram        #xFF80 #x7F :ram +hram+ :share 100000)
  (ie          #xFFFF 1 :value *ie*))

;; the memory itself, no blocking: GB-RAW-READ8 is what the OAM DMA reads, GB-PEEK8 what the debugger and the
;; instruction read-ahead see, with no M-cycle and no effect
(defbusmap gb-raw (:bits 16 :sizes (8) :access :ro :open #xFF :peek ((8 gb-peek8)))
  (boot        #x0000 #x0100 :rom +bootrom+ :when (= *boot-on* 1) :share 1)
  (boot-more   #x0200 #x7E00 :rom +bootrom+ :from #x200 :limit *boot-size* :when (= *boot-on* 1) :share 1)
  (cart        #x0000 #x8000 :map cart :share 700000)
  (vram        #x8000 #x2000 :rom +vram+ :from (* *vbk* #x2000))
  (cart-ram    #xA000 #x2000 :map cart)
  (wram        #xC000 #x1000 :rom +wram+)
  (wram-bank   #xD000 #x1000 :rom +wram+ :from (* *svbk* #x1000))
  (echo        #xE000 #x1000 :read #xFF :peek (mem-read 8 (+ +wram+ off)))
  (echo-bank   #xF000 #x0E00 :read #xFF :peek (mem-read 8 (+ +wram+ (* *svbk* #x1000) off)))
  (oam         #xFE00 #x00A0 :read #xFF :peek (mem-read 8 (+ +oam+ off)))
  (gap         #xFEA0 #x0060 :read #xFF :peek 0)
  (hram        #xFF80 #x7F :read #xFF :peek (mem-read 8 (+ +hram+ off)))
  (ie          #xFFFF 1 :read #xFF :peek (values *ie*)))

(defun gb-bus-idle ()
  "an M-cycle with no access (the CPU's internal ones)"
  (gb-mcycle)
  nil)
