;;;; prog.lisp - End-to-end Microchip PIC16 program (evaluated and lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pic-src*
    '((movlw #x05)
      (movwf #x20)             ; loop count = 5
      (clrw)
      (movwf #x21)             ; sum = 0
      sum_loop
      (movf #x20 w)
      (addwf #x21 f)           ; ram[21h] += ram[20h] -> 15 (0Fh)
      (decfsz #x20 f)
      (bra sum_loop)
      ;; Lookup table via CALL + BRW + RETLW
      (movlw 2)
      (call lut)               ; returns W = 33h
      (movwf #x70)             ; common RAM 70h = 33h
      ;; INDF/FSR + Enhanced ALU (LSLF, ASRF, ADDWFC, SUBWFB, MOVLB)
      (movlw #x22)
      (movwf fsr)
      (movlw #x55)
      (movwf indf)             ; ram[22h] = 55h
      (incf fsr f)
      (movf #x22 w)
      (movwf indf)             ; ram[23h] = 55h
      (lslf #x23 f)            ; ram[23h] = AAh, C=0
      (asrf #x23 f)            ; ram[23h] = D5h, C=0
      (movlw #x10)
      (addwfc #x21 w)          ; W = 0Fh + 10h + 0 = 1Fh
      (movwf #x24)             ; ram[24h] = 1Fh
      (bsf status c)
      (movlw #x03)
      (subwfb #x24 f)          ; ram[24h] = 1Ch, C=1
      (movlb #x0A)             ; BSR = 0Ah
      (sleep)
      lut
      (brw)
      (retlw #x11)
      (retlw #x22)
      (retlw #x33)
      (retlw #x44)))

  (defmacro define-pic-prog ()
    (let ((words (pic-assemble *pic-src* 0)))
      `(progn
         (defparameter *pic-prog* (coerce ',words 'vector))
         (declaim (type (simple-array (unsigned-byte 16) (,(length words))) *pic-prog*)))))
  (define-pic-prog))

(defvar *pic-cpu* (make-pic))
(declaim (type pic *pic-cpu*))

(define-entry main "main" ()
  (let ((cpu *pic-cpu*))
    (pic-start cpu 0)
    (dotimes (i (length *pic-prog*))
      (with-isa (pic)
        (set-mem 16 (ash i 1) (aref *pic-prog* i))))
    (let ((steps (pic-run cpu 200)))
      (host-write-string "pic: steps=")
      (host-write-dec steps)
      (host-write-string " stop=")
      (host-write-dec (pic-stop cpu))
      (host-write-string " exc=")
      (host-write-dec (pic-exc cpu))
      (host-newline)
      (host-write-string " w=")
      (host-write-hex (pic-w cpu) 2)
      (host-write-string " st=")
      (host-write-hex (pic-status cpu) 2)
      (host-write-string " bsr=")
      (host-write-hex (pic-bsr cpu) 2)
      (host-write-string " fsr=")
      (host-write-hex (pic-fsr cpu) 2)
      (host-write-string " pc=")
      (host-write-hex (pic-pc cpu) 4)
      (host-newline)
      (host-write-string " m21=")
      (host-write-hex (pic-read-file cpu #x21) 2)
      (host-write-string " m22=")
      (host-write-hex (pic-read-file cpu #x22) 2)
      (host-write-string " m23=")
      (host-write-hex (pic-read-file cpu #x23) 2)
      (host-write-string " m24=")
      (host-write-hex (pic-read-file cpu #x24) 2)
      (host-write-string " m70=")
      (host-write-hex (pic-read-file cpu #x70) 2)
      (host-newline))))

#-ctil (main)
