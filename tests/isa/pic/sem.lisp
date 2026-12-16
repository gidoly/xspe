;;;; sem.lisp - Per-instruction semantic tests for all 46 Microchip PIC instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(let ((cpu (make-pic)))
  ;; Banking, common RAM 0x70..0x7F, INDF/FSR, and PCL/PCLATH
  (pic-start cpu 0)
  (pic-exec-one cpu '(movlw #xAB))
  (pic-want "movlw" (pic-w cpu) #xAB)
  (pic-exec-one cpu '(movwf #x20))
  (pic-want "movwf bank0" (pic-read-file cpu #x20) #xAB)
  (pic-exec-one cpu '(movwf #x72))
  (pic-exec-one cpu '(bsf status 5)) ; RP0 = 1 -> bank 1
  (pic-want "common 72h mirrored in bank1" (pic-read-file cpu #x72) #xAB)
  (pic-exec-one cpu '(movlw #xCD))
  (pic-exec-one cpu '(movwf #x20))
  (pic-want "bank1 20h" (pic-read-file cpu #x20) #xCD)
  (pic-exec-one cpu '(bcf status 5)) ; back to bank 0
  (pic-want "bank0 20h preserved" (pic-read-file cpu #x20) #xAB)
  (pic-exec-one cpu '(movlw #xA0)) ; bank 1 20h = 80h + 20h = A0h
  (pic-exec-one cpu '(movwf fsr))
  (pic-want "indf read bank1:20h" (pic-read-file cpu #x00) #xCD)
  (pic-exec-one cpu '(movlw #x55))
  (pic-exec-one cpu '(movwf indf))
  (pic-exec-one cpu '(bsf status 5))
  (pic-want "indf write bank1:20h" (pic-read-file cpu #x20) #x55)
  (pic-exec-one cpu '(bcf status 5))
  (setf (pic-fsr cpu) 0)
  (pic-exec-one cpu '(movwf indf))
  (pic-want "indf recursion guard reads 0" (pic-read-file cpu 0) 0)

  ;; Byte-oriented ALU + inverted borrow SUBWF + flags
  (pic-start cpu 0)
  (pic-exec-one cpu '(movlw #x20))
  (pic-exec-one cpu '(movwf #x25))
  (pic-exec-one cpu '(movlw #x15))
  (pic-exec-one cpu '(subwf #x25 w)) ; 20h - 15h = 0Bh, C=1 (no borrow), DC=0 (0 < 5)
  (pic-want "subwf no-borrow W" (pic-w cpu) #x0B)
  (pic-want "subwf no-borrow C=1,DC=0,Z=0" (logand (pic-status cpu) 7) #x01)
  (pic-exec-one cpu '(movlw #x30))
  (pic-exec-one cpu '(subwf #x25 f)) ; 20h - 30h = F0h, C=0 (borrow), DC=1 (0 >= 0)
  (pic-want "subwf borrow f" (pic-read-file cpu #x25) #xF0)
  (pic-want "subwf borrow C=0,DC=1,Z=0" (logand (pic-status cpu) 7) #x02)

  (pic-exec-one cpu '(movlw #x1F))
  (pic-exec-one cpu '(movwf #x26))
  (pic-exec-one cpu '(movlw #x01))
  (pic-exec-one cpu '(addwf #x26 w)) ; 1Fh + 01h = 20h, C=0, DC=1, Z=0
  (pic-want "addwf 1F+1" (pic-w cpu) #x20)
  (pic-want "addwf DC=1" (logand (pic-status cpu) 7) #x02)

  (pic-exec-one cpu '(movlw #x0F)) (pic-exec-one cpu '(iorlw #xF0)) (pic-want "iorlw" (pic-w cpu) #xFF)
  (pic-exec-one cpu '(andlw #x3C)) (pic-want "andlw" (pic-w cpu) #x3C)
  (pic-exec-one cpu '(xorlw #x3C)) (pic-want "xorlw Z" (logand (pic-status cpu) 7) #x06) ; Z=1 preserved DC=1
  (pic-exec-one cpu '(sublw #x10)) (pic-want "sublw 10h-0" (pic-w cpu) #x10)
  (pic-want "sublw C=1,DC=1" (logand (pic-status cpu) 7) #x03)
  (pic-exec-one cpu '(addlw #xFF)) (pic-want "addlw 10+FF=0F, C=1" (pic-w cpu) #x0F)
  (pic-want "addlw C=1,DC=0" (logand (pic-status cpu) 7) #x01)

  (pic-exec-one cpu '(clrw)) (pic-want "clrw" (pic-w cpu) 0)
  (pic-exec-one cpu '(movlw #xA5)) (pic-exec-one cpu '(movwf #x27))
  (pic-exec-one cpu '(iorwf #x27 w)) (pic-want "iorwf" (pic-w cpu) #xA5)
  (pic-exec-one cpu '(movlw #x0F)) (pic-exec-one cpu '(andwf #x27 w)) (pic-want "andwf" (pic-w cpu) #x05)
  (pic-exec-one cpu '(xorwf #x27 w)) (pic-want "xorwf" (pic-w cpu) #xA0)
  (pic-exec-one cpu '(comf #x27 w)) (pic-want "comf" (pic-w cpu) #x5A)
  (pic-exec-one cpu '(swapf #x27 w)) (pic-want "swapf" (pic-w cpu) #x5A)
  (pic-exec-one cpu '(incf #x27 f)) (pic-want "incf" (pic-read-file cpu #x27) #xA6)
  (pic-exec-one cpu '(decf #x27 f)) (pic-want "decf" (pic-read-file cpu #x27) #xA5)
  (pic-exec-one cpu '(movf #x27 w)) (pic-want "movf" (pic-w cpu) #xA5)
  (pic-exec-one cpu '(clrf #x27)) (pic-want "clrf" (pic-read-file cpu #x27) 0)

  ;; RLF / RRF (C only) & Enhanced shifts + ADDWFC / SUBWFB
  (pic-exec-one cpu '(movlw #x81)) (pic-exec-one cpu '(movwf #x28))
  (pic-exec-one cpu '(bsf status 0)) ; C=1
  (pic-exec-one cpu '(bcf status 2)) ; Z=0
  (pic-exec-one cpu '(rlf #x28 f))   ; (81h<<1)|1 = 03h, cout=1, Z untouched (still 0)
  (pic-want "rlf" (pic-read-file cpu #x28) #x03)
  (pic-want "rlf C=1,Z=0" (logand (pic-status cpu) 5) #x01)
  (pic-exec-one cpu '(rrf #x28 f))   ; (03h>>1)|(1<<7) = 81h, cout=1
  (pic-want "rrf" (pic-read-file cpu #x28) #x81)
  (pic-exec-one cpu '(lslf #x28 w))  ; 81h<<1 = 02h, C=1
  (pic-want "lslf" (pic-w cpu) #x02)
  (pic-exec-one cpu '(lsrf #x28 w))  ; 81h>>1 = 40h, C=1
  (pic-want "lsrf" (pic-w cpu) #x40)
  (pic-exec-one cpu '(asrf #x28 w))  ; sext 81h>>1 = C0h, C=1
  (pic-want "asrf" (pic-w cpu) #xC0)

  (pic-exec-one cpu '(movlw #x10)) (pic-exec-one cpu '(movwf #x29))
  (pic-exec-one cpu '(movlw #x05))
  (pic-exec-one cpu '(bsf status 0)) ; C=1
  (pic-exec-one cpu '(addwfc #x29 w)) ; 10h + 05h + 1 = 16h
  (pic-want "addwfc" (pic-w cpu) #x16)
  (pic-exec-one cpu '(bcf status 0)) ; C=0 (borrow=1)
  (pic-exec-one cpu '(subwfb #x29 w)) ; 10h - 16h - 1 = F9h, C=0
  (pic-want "subwfb" (pic-w cpu) #xF9)

  ;; Skips (BTFSC, BTFSS, DECFSZ, INCFSZ), Branches & Stack (CALL, CALLW, RETURN, RETLW, RETFIE, BRA, BRW, GOTO)
  (pic-exec-one cpu '(movlw #x01)) (pic-exec-one cpu '(movwf #x2A))
  (pic-exec-one cpu '(btfsc #x2A 1)) (pic-want "btfsc bit1=0 skips" (pic-skip cpu) 1)
  (pic-exec-one cpu '(btfss #x2A 0)) (pic-want "btfss bit0=1 skips" (pic-skip cpu) 1)
  (pic-exec-one cpu '(decfsz #x2A f)) (pic-want "decfsz -> 0 skips" (pic-skip cpu) 1)
  (pic-exec-one cpu '(movlw #xFF)) (pic-exec-one cpu '(movwf #x2A))
  (pic-exec-one cpu '(incfsz #x2A f)) (pic-want "incfsz FF->0 skips" (pic-skip cpu) 1)

  (pic-exec-one cpu '(nop))
  (pic-exec-one cpu '(movlb #x15)) (pic-want "movlb" (pic-bsr cpu) #x15)
  (pic-exec-one cpu '(movlp #x02)) (pic-want "movlp" (pic-pclath cpu) #x02)
  (pic-exec-one cpu '(call #x123) 5)
  (pic-want "call target with PCLATH[4:3]=0" (pic-npc cpu) #x123)
  (pic-exec-one cpu '(retlw #x77))
  (pic-want "retlw W" (pic-w cpu) #x77)
  (pic-want "retlw PC" (pic-npc cpu) 6)

  (pic-exec-one cpu '(movlw #x40)) (pic-exec-one cpu '(callw) #x10)
  (pic-want "callw" (pic-npc cpu) #x0240)
  (pic-exec-one cpu '(return))
  (pic-want "return" (pic-npc cpu) #x11)

  (pic-exec-one cpu '(call #x50) #x20)
  (pic-exec-one cpu '(retfie))
  (pic-want "retfie GIE" (logand (pic-intcon cpu) #x80) #x80)
  (pic-want "retfie PC" (pic-npc cpu) #x21)

  (pic-exec-one cpu '(goto #x200)) (pic-want "goto" (pic-npc cpu) #x200)
  (pic-exec-one cpu '(bra -3) #x10) (pic-want "bra -3" (pic-npc cpu) #x0E)
  (pic-exec-one cpu '(movlw 4))
  (pic-exec-one cpu '(brw) #x10) (pic-want "brw" (pic-npc cpu) #x15)

  ;; System ops: SLEEP, CLRWDT, RESET
  (pic-exec-one cpu '(sleep))
  (pic-want "sleep stop=1" (pic-stop cpu) 1)
  (pic-want "sleep TO=1,PD=0" (logand (pic-status cpu) #x18) #x10)
  (pic-exec-one cpu '(clrwdt))
  (pic-want "clrwdt TO=1,PD=1" (logand (pic-status cpu) #x18) #x18)
  (pic-exec-one cpu '(reset) #x55)
  (pic-want "reset npc=0" (pic-npc cpu) 0))

(pic-finish "pic_sem")
