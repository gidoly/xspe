;; GA10F (ounce) GPU synchronization & boot-blocker checks:
;; 1) NVC76F host semaphores (0x17..0x1B): 32-bit/64-bit/timestamp RELEASE, REDUCTION (IADD), and ACQUIRE/ACQ_CIRC_GEQ
;; 2) I2M LAUNCH_DMA (0x6C) completion semaphore release (0x77..0x79) on both data-bearing and zero-byte launches
;; 3) MME2 16K-word IRAM upload at instruction index 0xB00 (past old 0x2000/3 wrap) + MME_DMA_READ_FIFOED barrier
;;    draining into remaining call parameters with 0 illegal/past-param/unmapped counts
;; 4) QMD v3.0 SEND_PCAS_A = 0 null-pointer guard on SCHEDULE and dependence counter actions

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +sem+ #x8000)
(defconstant +i2m-dst+ #x9000)
(defconstant +data+ #xA000)
(defconstant +ch1+ 21)
(defconstant +ch2+ 22)

(maxwell-reset)
(gmmu-map 0 +guest+ #x20000 0)
(setq *maxwell-ticks* #x1122334455667788)

(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
(defvar *opb* +opb+)
(defun h (mode sub m n) (pb-header mode sub m n))

(defun submit (ch ws)
  (let ((va *opb*) (n (length ws)))
    (loop for x in ws for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)))
    (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))))

(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

;;; 1) NVC76F_SEM_EXECUTE (0x17..0x1B): 32-bit, 64-bit, timestamp RELEASE, REDUCTION (IADD), and ACQUIRE/ACQ_CIRC_GEQ
(dotimes (i 24) (gput (+ +sem+ (* 4 i)) #xEEEEEEEE))
(gput (+ +sem+ #x30) 10)
(gput (+ +sem+ #x40) 0)
(gput (+ +sem+ #x44) 0)

(submit +ch1+
        (list
         ;; 32-bit RELEASE (op=1, p64=0, ts=0)
         (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x00) 0 #x1234 #x9999 1
         ;; 64-bit RELEASE (op=1, p64=1, ts=0)
         (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x10) 0 #xCAFEBABE #x12345678 (logior 1 (ash 1 24))
         ;; timestamp RELEASE (op=1, p64=1, ts=1)
         (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x20) 0 #xAA #xBB (logior 1 (ash 1 24) (ash 1 25))
         ;; REDUCTION IADD (op=6, rop=5 in bits 30:27): 10 + 32 = 42
         (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x30) 0 32 0 (logior 6 (ash 5 27))))
(maxwell-run 0)

(check "nvc76f-release-reduce"
       (list (gget (+ +sem+ #x00)) (gget (+ +sem+ #x04))
             (gget (+ +sem+ #x10)) (gget (+ +sem+ #x14)) (gget (+ +sem+ #x18))
             (gget (+ +sem+ #x20)) (gget (+ +sem+ #x24)) (gget (+ +sem+ #x28)) (gget (+ +sem+ #x2C))
             (gget (+ +sem+ #x30)))
       '(#x1234 #xEEEEEEEE #xCAFEBABE #x12345678 #xEEEEEEEE #xAA #xBB #x55667788 #x11223344 42))

;; Channel 22 waits on ACQ_CIRC_GEQ (op=3) then ACQUIRE (op=0) for value 1 at +sem+0x40, then releases 0x777 to +sem+0x44
(submit +ch2+
        (list (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x40) 0 1 0 3
              (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x40) 0 1 0 0
              (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x44) 0 #x777 0 1))
(maxwell-run 0)
(let ((parked-before (mx-parked +ch2+))
      (val-before (gget (+ +sem+ #x44))))
  (submit +ch1+ (list (h 1 0 +p-sem-addr-lo+ 5) (+ +sem+ #x40) 0 1 0 1))
  (maxwell-run 1)
  (check "nvc76f-acquire-unblock"
         (list parked-before val-before (mx-parked +ch2+) (gget (+ +sem+ #x40)) (gget (+ +sem+ #x44))
               *mx-timeouts* *mx-skipped*)
         '(1 0 0 1 #x777 0 0)))

;;; 2) I2M LAUNCH_DMA (0x6C) completion semaphore release (0x77..0x79)
(gput +i2m-dst+ 0)
(gput (+ +sem+ #x50) 0)
(gput (+ +sem+ #x54) #xEEEEEEEE)
(submit +ch1+
        (list (h 1 2 0 1) +class-i2m+
              (h 1 2 #x60 5) 4 1 0 +i2m-dst+ 4
              (h 1 2 #x77 3) 0 (+ +sem+ #x50) 1
              (h 1 2 #x6C 2) (logior 1 (ash 2 4) (ash 1 12)) #x13572468
              ;; zero-byte LAUNCH_DMA with 4-word semaphore release (semaphore-struct-size = 0)
              (h 1 2 #x60 2) 0 0
              (h 1 2 #x77 3) 0 (+ +sem+ #x60) 99
              (h 1 2 #x6C 1) (logior 1 (ash 2 4))))
(maxwell-run 2)
(check "i2m-launch-sem"
       (list (gget +i2m-dst+) (gget (+ +sem+ #x50)) (gget (+ +sem+ #x54))
             (gget (+ +sem+ #x60)) (gget (+ +sem+ #x64)) (gget (+ +sem+ #x68)) (gget (+ +sem+ #x6C)))
       '(#x13572468 1 #xEEEEEEEE 99 0 #x55667788 #x11223344))

;;; 3) MME2 upload at instruction index 0xB00 (> 0x2000/3) + MME_DMA_READ_FIFOED barrier + remaining call param read
(gput +data+ 2000)
(gput (+ +data+ 4) 2001)
(let ((ws (isa.nvmme::assemble
           (list (isa.nvmme::mov 'r0 'load0 0)
                 (isa.nvmme::mov 'r1 'imm 2)
                 (isa.nvmme::snd #x158 'r1)
                 (isa.nvmme::mov2 'r2 'imm #x1000 'r3 'imm 1)
                 (isa.nvmme::ins :op0 'extended :a0 'r2 :b0 'r3)
                 (isa.nvmme::mov2 'r4 'load0 0 'r5 'load1 0)
                 (isa.nvmme::mov 'r6 'load0 0)
                 (isa.nvmme::snd2 #xD00 'r0 #xD01 'r4)
                 (isa.nvmme::snd2 #xD02 'r5 #xD03 'r6 1)
                 (isa.nvmme::nop)))))
  (submit +ch1+
          (append (list (h 1 0 0 1) +class-3d+
                        (h 1 0 #x154 2) 0 +data+
                        (h 1 0 #x45 1) #xB00
                        (h 3 0 #x46 (length ws)))
                  ws
                  (list (h 1 0 #x47 1) 0
                        (h 1 0 #x48 1) #xB00
                        (h 5 0 #xE00 2) #x111 #x222))))
(maxwell-run 3)
(check "mme2-iram-and-barrier-fifo"
       (list (mx-r3d +ch1+ #xD00) (mx-r3d +ch1+ #xD01) (mx-r3d +ch1+ #xD02) (mx-r3d +ch1+ #xD03)
             (reg-3d +ch1+ mme-dma-read-fifoed)
             isa.nvmme:*mme2-illegal* isa.nvmme:*mme2-past-params* *mx-unmapped*)
       '(#x111 2000 2001 #x222 0 0 0 0))

;;; 4) QMD v3.0 SEND_PCAS_A = 0 null-pointer guard
(submit +ch1+
        (list (h 1 1 0 1) +class-compute+
              (h 1 1 #xAD 1) 0
              (h 1 1 #xB0 1) 2
              (h 1 1 #xB0 1) 7
              (h 1 1 #xB0 1) #xC
              (h 1 1 #xAF 1) 2))
(maxwell-run 4)
(check "qmd3-null-pcas-guard"
       (list *mx-launches* *mx-dep-refused* *mx-unmapped*)
       '(0 0 0))
