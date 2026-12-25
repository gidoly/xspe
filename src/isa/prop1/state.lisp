;;;; state.lisp - the Propeller 1 state: a cog (its RAM, PC, flags, the pipeline) and the hub it shares.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A cog ([P1MAN] p.23, table 1-3):
;;;;
;;;;   ram     512 longs. $000-$1EF hold code and data. $1F0-$1FF are the
;;;;           special registers: PAR, CNT, INA, INB (read only: "only
;;;;           accessible as a source register"), OUTA, OUTB, DIRA, DIRB,
;;;;           CTRA, CTRB, FRQA, FRQB, PHSA, PHSB, VCFG, VSCL. A special
;;;;           register read as D, or written, is its "shadow register": the
;;;;           RAM long at its address ([P1MAN] p.282, p.297, p.331). Read as
;;;;           S, PAR, CNT, INA, INB, PHSA and PHSB give their own values
;;;;   pc      9 bits, the address of the instruction in IR
;;;;   ir      the instruction that runs: the pipeline fetches the next one
;;;;           before this one writes its result ([P1DS] 4.x: "the
;;;;           unmodified version of instruction N+1 will be loaded a clock
;;;;           cycle before the modified version ... is written")
;;;;   zf, cf  the flags Z and C
;;;;   cnt     the system counter: the clocks that this cog has run
;;;;   cogid   the cog's number (0 to 7), par its PAR
;;;;   ina     the pins as INA reads them, which a machine sets
;;;;   phsa, phsb  the counters' accumulators. The counter modules do not
;;;;           count here: they are a part of a machine (README)
;;;;
;;;; The hub ([P1MAN] p.21 to p.30): 64 KB of main memory (32 KB of RAM, then
;;;; 32 KB of ROM), the 8 locks, the cogs that run, the clock mode, and the
;;;; boot requests of COGINIT (PAR and the code's address) for a machine.
;;;; The ROM's contents (fonts, tables, the boot loader and the Spin
;;;; interpreter) are Parallax's: a machine loads them; here they read as 0.
;;;; The hub gives a cog its access "once every 16 System Clock cycles", cog 0
;;;; to cog 7 in turn ([P1MAN] p.24): cog N's window is at the clocks where
;;;; CNT mod 16 = 2N (*our choice* of the phase).

(in-package :isa.prop1)

(defstruct (prop1-hub (:conc-name prop1-hub-))
  (mem (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (locks 0 :type (unsigned-byte 8))
  (lockused 0 :type (unsigned-byte 8))
  (running 0 :type (unsigned-byte 8))
  (clkmode 0 :type (unsigned-byte 8))
  (boot-par (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (boot-code (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8))))

(defstruct (prop1 (:conc-name prop1-))
  (ram (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (ir 0 :type (unsigned-byte 32))
  (zf 0 :type (unsigned-byte 8))
  (cf 0 :type (unsigned-byte 8))
  (cnt 0 :type (unsigned-byte 32))
  (cogid 0 :type (unsigned-byte 8))
  (par 0 :type (unsigned-byte 32))
  (ina 0 :type (unsigned-byte 32))
  (phsa 0 :type (unsigned-byte 32))
  (phsb 0 :type (unsigned-byte 32))
  ;; the pending write of the instruction in IR (the pipeline)
  (wben 0 :type (unsigned-byte 8))
  (wbaddr 0 :type (unsigned-byte 16))
  (wbval 0 :type (unsigned-byte 32))
  ;; the clocks of the instruction that ran, and 1 when it jumped
  (clocks 0 :type (unsigned-byte 32))
  (taken 0 :type (unsigned-byte 8))
  ;; WAITVID's hand-off to the video generator: the colours and the pixels
  (vcolors 0 :type (unsigned-byte 32))
  (vpixels 0 :type (unsigned-byte 32))
  (hub (make-prop1-hub) :type prop1-hub)
  (exc 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 64)))

(defisa prop1 :insn-bytes 4 :width 32 :endian :little :state prop1
  :doc "Parallax Propeller 1 (P8X32A): INSTR ZCRI CON DEST SRC")

(defconstant +exc-none+ 0)
(defconstant +exc-wait+ 1)      ; WAITPEQ or WAITPNE whose pins do not match yet: the step does not end
(defconstant +exc-stopped+ 2)   ; the cog stopped itself (COGSTOP of its own number)
(defconstant +exc-refused+ 3)   ; a part that is not described (README)

(defexceptions prop1 :place (prop1-exc cpu)
  :kinds ((:wait +exc-wait+) (:stopped +exc-stopped+) (:refused +exc-refused+)))

(defregs prop1
  (ram :count 512 :width 32 :role :gpr :slot prop1-ram)
  (clocks :width 32 :codes t :slot prop1-clocks)
  (wben :width 8 :codes t :slot prop1-wben)
  (wbaddr :width 16 :codes t :slot prop1-wbaddr)
  (wbval :width 32 :slot prop1-wbval)
  (zf :width 8 :codes t :slot prop1-zf)
  (cf :width 8 :codes t :slot prop1-cf))

(defcontrol prop1 :pc (prop1-pc cpu) :npc (prop1-npc cpu) :addr-width 9 :insn-bytes 1)

;;; the special registers ([P1MAN] table 1-3)
(defconstant +par+ #x1F0)
(defconstant +cnt+ #x1F1)
(defconstant +ina+ #x1F2)
(defconstant +inb+ #x1F3)
(defconstant +phsa+ #x1FC)
(defconstant +phsb+ #x1FD)

(defun prop1-special (cpu n)
  "the value of the special register N ($1F0-$1FF) read as a source"
  (declare (type prop1 cpu) (type (unsigned-byte 16) n))
  (the (unsigned-byte 32)
       (cond ((= n +par+) (prop1-par cpu))
             ((= n +cnt+) (prop1-cnt cpu))
             ((= n +ina+) (prop1-ina cpu))
             ((= n +inb+) 0)                 ; the P8X32A has no port B ([P1MAN] table 1-3)
             ((= n +phsa+) (prop1-phsa cpu))
             ((= n +phsb+) (prop1-phsb cpu))
             (t (aref (prop1-ram cpu) n)))))
