;;;; gx_wg.lisp - Shared GC/Wii GX write-gather pipe (0C008000h), PE token/finish gating, and PI_FIFO_RESET.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun pe-tok-bit ()
  (if (/= (logand *pi-cause* +int-pe-token+) 0) 1 0))

(defun pe-fin-bit ()
  (if (/= (logand *pi-cause* +int-pe-finish+) 0) 1 0))

(gc-reset)
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. NOP (00h) + BP 47h (PE_TOKEN without IRQ) split across gc-write8/gc-write16 inside pipe window
(gc-write16 #x0C00100A #x0003)
(gc-write8 #x0C008000 #x00)
(gc-write8 #x0C008000 #x61)
(gc-write16 #x0C008004 #x4700)
(gc-write16 #x0C008000 #xABCD)
(format t "wg-tok47: reg=~4,'0X pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100E)
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))

;; 2. BP 48h (PE_TOKEN with IRQ) with token-int-enable masked, then enabled, then W1C cleared
(gc-write16 #x0C00100A #x0000)
(gc-write8 #x0C008000 #x61)
(gc-write32 #x0C008000 #x48005678)
(format t "wg-tok48-mask: reg=~4,'0X pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100E)
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))
(gc-write16 #x0C00100A #x0001)
(format t "wg-tok48-en: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))
(gc-write16 #x0C00100A #x0005)
(format t "wg-tok48-clr: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))

;; 3. BP 45h (PE_FINISH) split across gc-write8/gc-write16 with finish-int-enable masked, then enabled, then W1C cleared
(gc-write8 #x0C008000 #x61)
(gc-write16 #x0C008000 #x4500)
(gc-write16 #x0C008000 #x0002)
(format t "wg-fin-mask: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))
(gc-write16 #x0C00100A #x0003)
(format t "wg-fin-en: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))
(gc-write16 #x0C00100A #x000B)
(format t "wg-fin-clr: pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))

;; 4. PI_FIFO_RESET (0C003018h bit 0) discards a partial command so the next command executes cleanly
(gc-write8 #x0C008000 #x61)
(gc-write16 #x0C008000 #x4700)
(let ((tok-before (gc-read16 #x0C00100E)))
  (gc-write32 #x0C003018 0)
  (gc-write32 #x0C003018 1)
  (gc-write8 #x0C008000 #x61)
  (gc-write32 #x0C008000 #x4700BEEF)
  (format t "wg-rst: before=~4,'0X after=~4,'0X pe=~4,'0X tok=~D~%"
          tok-before
          (gc-read16 #x0C00100E)
          (gc-read16 #x0C00100A)
          (pe-tok-bit)))

;; 5. Subsequent BP 48h after reset still raises PE_TOKEN IRQ
(gc-write8 #x0C008000 #x61)
(gc-write32 #x0C008000 #x4800CAFE)
(format t "wg-post: reg=~4,'0X pe=~4,'0X tok=~D fin=~D~%"
        (gc-read16 #x0C00100E)
        (gc-read16 #x0C00100A)
        (pe-tok-bit)
        (pe-fin-bit))

;; 6. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
