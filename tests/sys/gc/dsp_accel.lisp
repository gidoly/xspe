;;;; dsp_accel.lisp - Shared GC/Wii DSP LLE ARAM accelerator IFX and ROM loader tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun w16 (pa v) (gc-write16 pa v))

(gc-reset)
(w16 #x0C00500A #x0000)

;; 1. dsp-load-irom + dsp-load-coef: load from flat guest memory, verify zero-fill,
;;    execute from IROM #x8000, and read COEF #x1000/#x1001 into DRAM.
(setf (aref (gcdsp-irom *dsp*) 50) #xBEEF)
(setf (aref (gcdsp-coef *dsp*) 50) #xBEEF)
(let ((prog (isa.gcdsp::gcdsp-assemble
             '((isa.gcdsp::lr :d 30 :m #x1000)
               (isa.gcdsp::sr :s 30 :m #x0020)
               (isa.gcdsp::lr :d 31 :m #x1001)
               (isa.gcdsp::sr :s 31 :m #x0021)
               (isa.gcdsp::halt))
             #x8000)))
  (loop for w in prog
        for i from 0
        do (let ((a (+ #x2000 (* i 2))))
             (mem-write 8 a (logand (ash w -8) #xFF))
             (mem-write 8 (+ a 1) (logand w #xFF))))
  (dsp-load-irom #x2000 (* (length prog) 2)))

(mem-write 8 #x2100 #x12)
(mem-write 8 #x2101 #x34)
(mem-write 8 #x2102 #x56)
(mem-write 8 #x2103 #x78)
(dsp-load-coef #x2100 4)

(setq *dsp-lle-active* 1)
(setf (gcdsp-pc *dsp*) #x8000 (gcdsp-halt *dsp*) 0 (gcdsp-exc *dsp*) 0 (gcdsp-refused *dsp*) 0)
(let ((s (dsp-lle-step 16)))
  (format t "rom: steps=~D pc=~4,'0X halt=~D ref=~D dram=~4,'0X,~4,'0X z=~4,'0X,~4,'0X~%"
          s (gcdsp-pc *dsp*) (gcdsp-halt *dsp*) (gcdsp-refused *dsp*)
          (aref (gcdsp-dram *dsp*) #x20) (aref (gcdsp-dram *dsp*) #x21)
          (aref (gcdsp-irom *dsp*) 50) (aref (gcdsp-coef *dsp*) 50)))

;; 2. ACDAT2 R/W round-trip, PCM8 (#x0005), and PCM16 (#x0006)
(gcdsp-ifx-write *dsp* #xFFD4 #x0000)
(gcdsp-ifx-write *dsp* #xFFD5 #x0000)
(gcdsp-ifx-write *dsp* #xFFD6 #x0000)
(gcdsp-ifx-write *dsp* #xFFD7 #x00FF)
(gcdsp-ifx-write *dsp* #xFFD8 #x0000)
(gcdsp-ifx-write *dsp* #xFFD9 #x0020)
(gcdsp-ifx-write *dsp* #xFFCA #x7F80)
(gcdsp-ifx-write *dsp* #xFFCA #x1234)
(let ((a-w (gcdsp-ifx-read *dsp* #xFFD9)))
  (gcdsp-ifx-write *dsp* #xFFD9 #x0020)
  (let* ((d0 (gcdsp-ifx-read *dsp* #xFFCA))
         (d1 (gcdsp-ifx-read *dsp* #xFFCA))
         (a-r (gcdsp-ifx-read *dsp* #xFFD9)))
    (gcdsp-ifx-write *dsp* #xFFD1 #x0005)
    (gcdsp-ifx-write *dsp* #xFFD9 #x0020)
    (let* ((p8a (gcdsp-ifx-read *dsp* #xFFDD))
           (p8b (gcdsp-ifx-read *dsp* #xFFDD))
           (a-p8 (gcdsp-ifx-read *dsp* #xFFD9)))
      (gcdsp-ifx-write *dsp* #xFFD1 #x0006)
      (gcdsp-ifx-write *dsp* #xFFD9 #x0020)
      (let* ((p16a (gcdsp-ifx-read *dsp* #xFFDD))
             (p16b (gcdsp-ifx-read *dsp* #xFFDD))
             (a-p16 (gcdsp-ifx-read *dsp* #xFFD9)))
        (format t "pcm: aw=~2,'0X d2=~4,'0X,~4,'0X@~2,'0X p8=~4,'0X,~4,'0X@~2,'0X p16=~4,'0X,~4,'0X@~2,'0X~%"
                a-w d0 d1 a-r p8a p8b a-p8 p16a p16b a-p16)))))

;; 3. 4-bit GC ADPCM across a frame boundary (#x0F -> #x10 header skip), non-zero coefs, clamp
(gcdsp-ifx-write *dsp* #xFFA0 #x0800) ; pred 0 c0 = 2048
(gcdsp-ifx-write *dsp* #xFFA1 #xFC00) ; pred 0 c1 = -1024
(gcdsp-ifx-write *dsp* #xFFA2 #x1000) ; pred 1 c0 = 4096
(gcdsp-ifx-write *dsp* #xFFA3 #x0000) ; pred 1 c1 = 0
(dsp-aram-write8 #x00 #x0B) ; frame 0 header: pred=0, scale=11
(dsp-aram-write8 #x07 #x77) ; nibbles #x0E=7, #x0F=7
(dsp-aram-write8 #x08 #x1C) ; frame 1 header (#x10): pred=1, scale=12
(dsp-aram-write8 #x09 #x78) ; nibbles #x12=7, #x13=-8
(dsp-aram-write8 #x0A #x80) ; nibble #x14=-8 for negative clamp test
(gcdsp-ifx-write *dsp* #xFFD1 #x0000)
(gcdsp-ifx-write *dsp* #xFFD8 #x0000)
(gcdsp-ifx-write *dsp* #xFFD9 #x000E)
(gcdsp-ifx-write *dsp* #xFFDA #x000B)
(gcdsp-ifx-write *dsp* #xFFDB #x0000)
(gcdsp-ifx-write *dsp* #xFFDC #x0000)
(let* ((s1 (gcdsp-ifx-read *dsp* #xFFDD))
       (s2 (gcdsp-ifx-read *dsp* #xFFDD))
       (s3 (gcdsp-ifx-read *dsp* #xFFDD))
       (pds (gcdsp-ifx-read *dsp* #xFFDA))
       (s4 (gcdsp-ifx-read *dsp* #xFFDD)))
  (gcdsp-ifx-write *dsp* #xFFDA #x000B)
  (gcdsp-ifx-write *dsp* #xFFDB #x8000)
  (gcdsp-ifx-write *dsp* #xFFDC #x0000)
  (let* ((s5 (gcdsp-ifx-read *dsp* #xFFDD))
         (yn1 (gcdsp-ifx-read *dsp* #xFFDB))
         (yn2 (gcdsp-ifx-read *dsp* #xFFDC)))
    (format t "adpcm: ~4,'0X ~4,'0X ~4,'0X ~4,'0X pds=~2,'0X neg=~4,'0X yn=~4,'0X,~4,'0X acca=~2,'0X~%"
            s1 s2 s3 s4 pds s5 yn1 yn2 (gcdsp-ifx-read *dsp* #xFFD9))))

;; 4. ACCA > ACEA wrap to ACSA + exception level 4 vectoring to #x0008
(gcdsp-ifx-write *dsp* #xFFD1 #x0006)
(gcdsp-ifx-write *dsp* #xFFD4 #x0000)
(gcdsp-ifx-write *dsp* #xFFD5 #x0040)
(gcdsp-ifx-write *dsp* #xFFD6 #x0000)
(gcdsp-ifx-write *dsp* #xFFD7 #x0043)
(gcdsp-ifx-write *dsp* #xFFD8 #x0000)
(gcdsp-ifx-write *dsp* #xFFD9 #x0040)
(setf (gcdsp-ints *dsp*) 0)
(setf (aref (gcdsp-iram *dsp*) #x0008) (first (isa.gcdsp::gcdsp-assemble '((isa.gcdsp::halt)) #x0008)))
(setf (aref (gcdsp-iram *dsp*) #x0030) (first (isa.gcdsp::gcdsp-assemble '((isa.gcdsp::nop)) #x0030)))
(setf (gcdsp-pc *dsp*) #x0030 (gcdsp-sr *dsp*) #x0200 (gcdsp-halt *dsp*) 0)
(gcdsp-ifx-read *dsp* #xFFDD)
(let ((ints-pre (gcdsp-ints *dsp*))
      (acca-wrap (gcdsp-ifx-read *dsp* #xFFD9))
      (s1 (dsp-lle-step 1)))
  (format t "wrap: acca=~2,'0X pre=~2,'0X s1=~D pc=~4,'0X halt=~D ints=~2,'0X ref=~D~%"
          acca-wrap ints-pre s1 (gcdsp-pc *dsp*) (gcdsp-halt *dsp*)
          (gcdsp-ints *dsp*) (gcdsp-refused *dsp*)))

;; 5. DSPCR.RES clears accelerator registers
(w16 #x0C00500A #x0001)
(format t "res: c0=~4,'0X fmt=~4,'0X sa=~4,'0X ea=~4,'0X ca=~4,'0X pds=~4,'0X yn=~4,'0X,~4,'0X~%"
        (gcdsp-ifx-read *dsp* #xFFA0) (gcdsp-ifx-read *dsp* #xFFD1)
        (gcdsp-ifx-read *dsp* #xFFD5) (gcdsp-ifx-read *dsp* #xFFD7)
        (gcdsp-ifx-read *dsp* #xFFD9) (gcdsp-ifx-read *dsp* #xFFDA)
        (gcdsp-ifx-read *dsp* #xFFDB) (gcdsp-ifx-read *dsp* #xFFDC))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
