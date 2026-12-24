;;;; state.lisp - the registers of the 2C02's picture: the scroll, the background's latches and shifters, the sprite
;;;; evaluation, the sprites' fetches and units.  The machine's package uses this one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ppu2c02)

(defstruct (chip (:conc-name chip-)) (none 0 :type u32))

;; a register file of each global: (NAME GLOBAL WIDTH VALUE DOC), or of an array of COUNT of them; the file's slot
;; is the global, so that a step reads and writes it where it lies
(defmacro define-chip-registers (&rest specs)
  `(progn
     ,@(loop for (name var width value count) in specs
             for slot = (intern (concatenate 'string "CHIP-" (symbol-name name)))
             collect `(declaim (type ,(if count `(simple-array ,(if (<= width 8) 'u8 'u16) (,count))
                                          (if (<= width 8) 'u8 'u16))
                                     ,var))
             collect (if count
                         `(defparameter ,var (make-array ,count :element-type 'u8 :initial-element ,value))
                         `(defparameter ,var ,value))
             collect `(defmacro ,slot (state) (declare (ignore state)) ',var))
     (defregs chip
       ,@(loop for (name var width value count) in specs
               collect `(,name ,@(if count `(:count ,count)) :width ,width
                         :slot ,(intern (concatenate 'string "CHIP-" (symbol-name name))))))))

(define-chip-registers
  (ctrl *ppu-ctrl* 8 0)                 ; PPUCTRL
  (v *v* 16 0)                          ; the current VRAM address (15 bits)
  (tv-addr *t* 16 0)                    ; the temporary one
  (fine-x *fine-x* 8 0)
  (oam-addr *oam-addr* 8 0)
  ;; sprite 0 hit (bit 6) and the overflow (bit 5) a dot raised
  (flags-next *flags-next* 8 0)
  (at-line *at-line* 16 0)              ; the line and the dot the step is made at
  (at-dot *at-dot* 16 0)
  (nt-byte *nt-byte* 8 0)
  (at-byte *at-byte* 8 0)               ; the tile's 2-bit palette, from the attribute byte
  (pt-lo *pt-lo* 8 0)
  (pt-hi *pt-hi* 8 0)
  (at-latch *at-latch* 8 0)
  (bg-lo *bg-lo* 16 0)
  (bg-hi *bg-hi* 16 0)
  (at-lo *at-lo* 16 0)                  ; the attribute shifters, 8 bits used each, as wide as the pattern's
  (at-hi *at-hi* 16 0)
  (oam-buf *oam-buf* 8 #xFF)            ; the value the evaluation moves; $2004 reads it during rendering
  (oam2-addr *oam2-addr* 8 0)           ; secondary OAM's address: 0 at dots 65 and 257, then on (OAM2-STEP)
  (oam2-full *oam2-full* 8 0)           ; 1: it wrapped: it moves no more until dot 63, 255 or 339 clears it
  (spr-y *spr-y* 8 0)                   ; the slot being fetched: its bytes as read from secondary OAM
  (spr-tile *spr-tile* 8 0)
  (spr-attr *spr-attr* 8 0)
  (spr-x *spr-x* 8 0)
  (spr-lo *spr-lo* 8 0)                 ; its pattern's planes
  (spr-hi *spr-hi* 8 0)
  (eval-m *eval-m* 8 0)                 ; the byte of the sprite being copied
  (eval-found *eval-found* 8 0)         ; sprites copied this line
  (eval-state *eval-state* 8 0)         ; 0 Y, 1 copying the rest, 2 overflow search, 3 done (reads, no writes)
  (eval-sprite0 *eval-sprite0* 8 0)     ; 1: sprite 0 went into slot 0 this line
  (line-sprite0 *line-sprite0* 8 0)     ; the same, for the line the units draw
  (nunits *nunits* 8 0)
  (unit-lo *unit-lo* 8 0 8)
  (unit-hi *unit-hi* 8 0 8)
  (unit-attr *unit-attr* 8 0 8)
  (unit-x *unit-x* 8 0 8)
  (unit-on *unit-on* 8 0 8))            ; 1: drawing (its counter halted)

(defvar *chip* (make-chip))

;;; ---- the hooks: what the machine gives the chip -----------------------------------------------------------

;; (chip-read a): the byte at the PPU's address A, which goes on its bus; (chip-bus a): A on the bus, nothing read;
;; (oam-read a), (oam2-read i), (oam2-write i v): the sprites' memory and the line's; (show-dot x line bg bgpal sp
;; sppal front s0 back): what the dot shows (pixel.lisp)
(declaim (ftype (function (u16) u8) chip-read)
         (ftype (function (u16) t) chip-bus)
         (ftype (function (u8) u8) oam-read oam2-read)
         (ftype (function (u8 u8) t) oam2-write)
         (ftype (function (u16 u16 u8 u8 u8 u8 u8 u8 u8) t) show-dot))
