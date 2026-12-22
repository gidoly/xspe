;;;; low.lisp - Dual ARM11/ARM9 FIRM + CEVA XpertTeak DSP LLE test (evaluated & lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type (simple-array u32 (11)) *arm9-prog*)
         (type (simple-array u32 (6))  *arm11-prog*)
         (type (simple-array u8 (18))  *dsp-prog*))

(defparameter *arm9-prog*
  (make-array 11 :element-type 'u32
    :initial-contents '(#xE59F0018 #xE59F1018 #xE5801000
                        #xE59F2014 #xE3A03902 #xE5823004
                        #xE5821008 #xEAFFFFFE
                        #x1FF80100 #x39534433 #x10008000)))

(defparameter *arm11-prog*
  (make-array 6 :element-type 'u32
    :initial-contents '(#xE59F0008 #xE59F1008 #xE5801000 #xEAFFFFFE
                        #x1FF80104 #x33454C4C)))

(defparameter *dsp-prog*
  (make-array 18 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_10 #x42 a0l)
                          (mov_2 a0l #xF001)
                          (mov_10 #x5A5A a0l)
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

(defun build-test-firm (ea)
  (declare (type u32 ea))
  (dotimes (i #x400) (mem-write 8 (+ ea i) 0))
  (mem-write 32 ea #x4D524946 :le) ; "FIRM"
  (mem-write 32 (+ ea #x08) #x1FF80000 :le)
  (mem-write 32 (+ ea #x0C) #x08000000 :le)
  ;; Section 0: ARM9 -> 0x08000000
  (mem-write 32 (+ ea #x40) #x200 :le)
  (mem-write 32 (+ ea #x44) #x08000000 :le)
  (mem-write 32 (+ ea #x48) 44 :le)
  (mem-write 32 (+ ea #x4C) 1 :le)
  ;; Section 1: ARM11 -> 0x1FF80000
  (mem-write 32 (+ ea #x70) #x300 :le)
  (mem-write 32 (+ ea #x74) #x1FF80000 :le)
  (mem-write 32 (+ ea #x78) 24 :le)
  (mem-write 32 (+ ea #x7C) 0 :le)
  (dotimes (i 11) (mem-write 32 (+ ea #x200 (* i 4)) (aref *arm9-prog* i) :le))
  (dotimes (i 6)  (mem-write 32 (+ ea #x300 (* i 4)) (aref *arm11-prog* i) :le))
  nil)

(define-entry main "main" ()
  (lle-reset)
  (let ((stage #x27000000))
    (declare (type u32 stage))
    (build-test-firm stage)
    (lle-load-firm-mem stage #x400)
    ;; Load tiny CEVA DSP program (18 LE bytes) into DSP code memory and release reset
    (dotimes (i 18)
      (mem-write 8 (+ +dsp-code+ i) (aref *dsp-prog* i)))
    (lle-write16 0 #x10203008 0)
    ;; Enable ARM11 PXI receive FIFO (PXI_CNT11 bit 15) so #x1016300C pops ARM9's word
    (lle-write32 0 #x10163004 #x8000)
    (lle-run 6400)
    (say 0 "arm11=" (hex (lle-read32 0 #x1FF80104) 8)
         " arm9=" (hex (lle-read32 0 #x1FF80100) 8)
         " pxi11=" (hex (lle-read32 0 #x1016300C) 8)
         " dsp=" (hex (lle-read16 0 #x10203024) 4)
         " unmapped=" (udec *lle-unmapped*)))
  0)
