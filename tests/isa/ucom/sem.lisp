;;;; sem.lisp - uCOM-4 ISA semantic tests
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.ucom)

;;; 1. Consecutive LI & skip resetting prev-op

(let ((cpu (setup '((li 5) (li 9)))))
  (steps cpu 2)
  (want "acc=5" (ucom-acc cpu) 5))

(let ((cpu (setup '((li 5) (stc) (tc) (li 9) (li 2)))))
  (steps cpu 5)
  (want "tc skips li 9, acc=2" (ucom-acc cpu) 2))

(let ((cpu (setup '((ldi #x24) (li 11) (s) (li 7) (xmi 1)))))
  (steps cpu 5)
  (want "ram[24]=7" (ram-at cpu #x24) 7)
  (want "dpl=5" (ucom-dpl cpu) 5)
  (want "dph=3" (ucom-dph cpu) 3)
  (want "acc=11" (ucom-acc cpu) 11))

;;; 2. ALU + skip over 2-byte ldi

(let ((cpu (setup '((ldz 0) (li 9) (s) (li 8) (ad) (ldi #x77) (li 4)))))
  (steps cpu 5)
  (want "ad skips ldi, acc=1" (ucom-acc cpu) 1)
  (steps cpu 2)
  (want "li 4 runs, acc=4" (ucom-acc cpu) 4))

(let ((cpu (setup '((li 15) (inc) (li 7)))))
  (steps cpu 2)
  (want "inc skips li 7, acc=0" (ucom-acc cpu) 0))

(let ((cpu (setup '((li 0) (dec) (li 7)))))
  (steps cpu 2)
  (want "dec skips li 7, acc=#xF" (ucom-acc cpu) #xF))

(let ((cpu (setup '((li 9) (daa)))))
  (steps cpu 2)
  (want "daa acc=#xF" (ucom-acc cpu) #xF))

(let ((cpu (setup '((li 3) (cia)))))
  (steps cpu 2)
  (want "cia acc=#xD" (ucom-acc cpu) #xD))

(let ((cpu (setup '((ldz 0) (li 5) (s) (stc) (li #xA) (ads) (li 4)))))
  (steps cpu 6)
  (want "ads acc=0" (ucom-acc cpu) 0)
  (want "ads carry=1" (ucom-carry cpu) 1))

;;; 3. Flow + 256-byte page wrap + illegal

(let* ((forms '((cal sub) (li 2) (jcp done) sub (li 3) (rt) done))
       (cpu (setup forms)))
  (steps cpu 3)
  (want "cal/rt acc=3" (ucom-acc cpu) 3)
  (steps cpu 2)
  (want "cal/rt pc=done" (ucom-pc cpu) (cdr (assoc 'done (ucom-labels forms 0)))))

(let ((cpu (setup '((cal sub2) (li 1) (li 9) sub2 (rts)))))
  (steps cpu 4)
  (want "rts skips li 1, acc=9" (ucom-acc cpu) 9))

(let ((cpu (setup '((czp 4)))))
  (steps cpu 1)
  (want "czp 4 pc=#x10" (ucom-pc cpu) #x10))

(let ((cpu (setup '((nop)) :pc #xFF)))
  (poke-bytes #x00 (ucom-assemble '((li 6)) 0))
  (steps cpu 1)
  (want "wrap pc=0" (ucom-pc cpu) 0)
  (steps cpu 1)
  (want "wrap acc=6" (ucom-acc cpu) 6))

(let ((cpu (setup '((.byte #x1C)))))
  (steps cpu 1)
  (want "illegal exc=1" (ucom-exc cpu) 1)
  (want "illegal stop=2" (ucom-stop cpu) 2))

;;; 4. I/O

(let ((cpu (setup '((ia) (tpa 2) (li 1) (ocd #xC3) (li 5) (oe) (seb 1) (reb 0)))))
  (setf (aref (ucom-port-in cpu) 0) 5)
  (steps cpu 8)
  (want "io acc=5" (ucom-acc cpu) 5)
  (want "tpa skips li 1" (ucom-acc cpu) 5)
  (want "port-out[3]=#xC" (aref (ucom-port-out cpu) 3) #xC)
  (want "port-out[2]=3" (aref (ucom-port-out cpu) 2) 3)
  (want "port-out[4]=6" (aref (ucom-port-out cpu) 4) 6))

;;; 5. Host enc.lisp + cost.lisp

(want "enc/li 9=#x9900" (ucom-enc/li 9) #x9900)
(want "enc/li 20 refused" (ucom-enc/li 20) +enc-refused+)
(want "enc/ldi #x25=#x1525" (ucom-enc/ldi #x25) #x1525)
(let ((buf (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
  (let ((p1 (ucom-emit buf 0 (ucom-enc/li 9) 1)))
    (want "emit li p1=1" p1 1)
    (let ((p2 (ucom-emit buf p1 (ucom-enc/ldi #x25) 2)))
      (want "emit ldi p2=3" p2 3)
      (want "buf[0]=#x99" (aref buf 0) #x99)
      (want "buf[1]=#x15" (aref buf 1) #x15)
      (want "buf[2]=#x25" (aref buf 2) #x25)))
  (want "cost nop=1" (ucom-insn-cost-units 'nop) 1)
  (want "cost jmp=2" (ucom-insn-cost-units 'jmp) 2))

;;; 6. uCOM-43 extended instructions

(when (uc-model-has :ucom43)
  (let ((cpu (setup '((stc) (xc) (rar)))))
    (steps cpu 3)
    (want "stc/xc/rar acc=0" (ucom-acc cpu) 0))
  (let ((cpu (setup '((ldz 0) (li #xF) (s) (inm) (li 2)))))
    (steps cpu 5)
    (want "inm skips li 2, acc=#xF" (ucom-acc cpu) #xF)
    (want "inm ram[0]=0" (ram-at cpu 0) 0))
  (let ((cpu (setup '((li 6) (taz) (li 0) (xaz)))))
    (steps cpu 4)
    (want "taz/xaz acc=6" (ucom-acc cpu) 6))
  (let ((cpu (setup '((sfb 1) (fbt 1) (li 9)))))
    (steps cpu 3)
    (want "fbt skips li 9" (ucom-acc cpu) 0)))

(summary)
