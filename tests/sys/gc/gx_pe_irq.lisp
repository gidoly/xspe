;;;; gx_pe_irq.lisp - GameCube GX write-gather pipe, CP idle/clear, PE Token/Finish IRQs, and EFB peek/poke.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(gc-reset)

;; CP_SR (0C000000h): ReadIdle (bit 2) and CommandIdle (bit 3) always read 1; CP_CLEAR (0C000004h) clears bits 0..1
(let ((cp-init (gc-read16 #x0C000000)))
  (gc-write16 #x0C000000 #x0003)
  (let ((cp-set (gc-read16 #x0C000000)))
    (gc-write16 #x0C000004 #x0001)
    (let ((cp-clr0 (gc-read16 #x0C000000)))
      (gc-write16 #x0C000004 #x0002)
      (format t "cp: init=~4,'0X set=~4,'0X clr0=~4,'0X clr1=~4,'0X~%"
              cp-init cp-set cp-clr0 (gc-read16 #x0C000000)))))

;; Enable PE_TOKEN (bit 0) and PE_FINISH (bit 1) in PE_INT (0C00100Ah), clear PI_INTSR (0C003000h)
(gc-write16 #x0C00100A #x0003)
(gc-write32 #x0C003000 #xFFFFFFFF)
(format t "pe-en: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0)
        (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

;; GX BP 48h (TokenInt, token=#x1234) through write-gather pipe 0C008000h
(gc-write8 #x0C008000 #x61)
(gc-write32 #x0C008000 #x48001234)
(format t "tok-set: reg=~4,'0X pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100E)
        (gc-read16 #x0C00100A)
        (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0)
        (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

;; W1C clear TOKEN_STATUS (bit 2), keeping enables (bits 0..1)
(gc-write16 #x0C00100A #x0007)
(format t "tok-clr: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0)
        (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

;; GX BP 45h (DrawDone, #x45000002) through write-gather pipe 0C008000h
(gc-write8 #x0C008000 #x61)
(gc-write32 #x0C008000 #x45000002)
(format t "fin-set: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0)
        (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

;; W1C clear FINISH_STATUS (bit 3), keeping enables (bits 0..1)
(gc-write16 #x0C00100A #x000B)
(format t "fin-clr: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0)
        (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

;; EFB CPU poke & peek at pixel (x=4, y=3) with PE_ALPHA_READ (0C001008h) modes 0, 1, 2
(let ((pa (+ #x08000000 (* 3 4096) (* 4 4))))
  (gc-write32 pa #x11223344)
  (gc-write16 #x0C001008 0)
  (let ((a0 (gc-read32 pa)))
    (gc-write16 #x0C001008 1)
    (let ((a1 (gc-read32 pa)))
      (gc-write16 #x0C001008 2)
      (format t "efb: a0=~8,'0X a1=~8,'0X a2=~8,'0X~%"
              a0 a1 (gc-read32 pa)))))

;; Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
