;;;; hw_gpio.lisp - Wii LLE Slice 18 tests: Hollywood HW_GPIOB/HW_GPIO and +hw-irq-gpio+.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. HW_GPIOB DIR/OUT/IN: pin 0 output, pin 2 external input
(w32 #x0D0000C4 #x00000001)             ; DIR: bit 0 output, bit 2 input
(w32 #x0D0000C0 #x00000001)             ; OUT: bit 0 = 1
(let ((in1 (r32 #x0D0000C8)))
  (w32 #x0D0000C0 #x00000000)           ; OUT: bit 0 = 0
  (let ((in0 (r32 #x0D0000C8)))
    (hw-gpiob-drive #x04 #x04)          ; drive pin 2 high
    (let ((in2 (r32 #x0D0000C8)))
      (hw-gpiob-drive #x04 #x00)        ; drive pin 2 low
      (format t "gpiob-io: hi ~X lo ~X ext ~X back ~X~%"
              in1 in0 in2 (r32 #x0D0000C8)))))

;; 2. HW_GPIOB_IN is read-only; HW_GPIO_IN (0E8h) masks OUT by DIR
(w32 #x0D0000C8 #xFFFFFFFF)
(w32 #x0D0000E4 #x00000003)             ; Starlet DIR: bits 0..1 output
(w32 #x0D0000E0 #x00000005)             ; Starlet OUT: bits 0,2
(w32 #x0D0000E8 #x00000008)             ; Starlet IN ext: bit 3
(format t "gpio-ro: gpiob ~X arm ~X~%" (r32 #x0D0000C8) (r32 #x0D0000E8))

;; 3. HW_GPIOB interrupt: INTLVL bit 2 = 1 (active high), INTMASK bit 2 = 1,
;;    HW_PPCIRQMASK = +hw-irq-gpio+ (0x400) -> PI +int-acr+ (0x4000)
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D0000CC #x00000004)             ; INTLVL: pin 2 active high
(w32 #x0D0000D0 #xFFFFFFFF)             ; clear latched INTFLAG from section 1
(w32 #x0D0000D4 #x00000004)             ; INTMASK: enable pin 2
(w32 #x0D000034 +hw-irq-gpio+)         ; HW_PPCIRQMASK: bit 10
(let ((f0 (r32 #x0D0000D0))
      (h0 (r32 #x0D000030))
      (p0 (r32 #x0C003000)))
  (hw-gpiob-drive #x04 #x04)            ; drive pin 2 high -> raises IRQ
  (let ((f1 (r32 #x0D0000D0))
        (h1 (r32 #x0D000030))
        (p1 (r32 #x0C003000)))
    (hw-gpiob-drive #x04 #x00)          ; lower pin 2 (INTFLAG stays latched)
    (w32 #x0D0000D0 #x00000004)         ; W1C clear HW_GPIOB_INTFLAG
    (w32 #x0D000030 +hw-irq-gpio+)     ; W1C clear HW_PPCIRQFLAG
    (format t "gpiob-irq: pre ~X/~X/~X fire ~X/~X/~X post ~X/~X/~X~%"
            f0 h0 p0 f1 h1 p1
            (r32 #x0D0000D0) (r32 #x0D000030) (r32 #x0C003000))))

(format t "hw-gpio-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
