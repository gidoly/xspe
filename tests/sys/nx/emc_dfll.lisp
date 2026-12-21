;;;; emc_dfll.lisp - tests of T210 EMC broadcast/channels/MRR/status and DFLL (CL-DVFS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +emc-bc+ #x7001B000)
(defconstant +emc0+ #x7001E000)
(defconstant +emc1+ #x7001F000)
(defconstant +dfll+ #x70110000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-emc-broadcast-and-channels ()
  (soc-reset)
  (w32 (+ +emc-bc+ #x100) #x12345678)
  (check "EMC broadcast write propagates to EMC0 and EMC1"
         (list (r32 (+ +emc-bc+ #x100))
               (r32 (+ +emc0+ #x100))
               (r32 (+ +emc1+ #x100)))
         '(#x12345678 #x12345678 #x12345678))
  (w32 (+ +emc0+ #x104) #xAAAAAAAA)
  (w32 (+ +emc1+ #x104) #xBBBBBBBB)
  (check "EMC0 and EMC1 writes stay independent; broadcast reads EMC0"
         (list (r32 (+ +emc-bc+ #x104))
               (r32 (+ +emc0+ #x104))
               (r32 (+ +emc1+ #x104)))
         '(#xAAAAAAAA #xAAAAAAAA #xBBBBBBBB))
  (w32 (+ +emc1+ #x100) #xDEADBEEF)
  (check "EMC1 write does not clobber EMC0"
         (list (r32 (+ +emc0+ #x100))
               (r32 (+ +emc1+ #x100)))
         '(#x12345678 #xDEADBEEF)))

(defun test-emc-status-timing-and-mrr ()
  (soc-reset)
  (check "EMC_INTSTATUS (00h) has CLKCHANGE_COMPLETE (bit 4)"
         (list (r32 (+ +emc0+ #x00))
               (r32 (+ +emc1+ #x00)))
         '(#x10 #x10))
  (w32 (+ +emc0+ #x28) #xFFFFFFFF)
  (check "EMC_TIMING_CONTROL (28h) reads 0"
         (r32 (+ +emc0+ #x28))
         0)
  (w32 (+ +emc0+ #x2B4) #xFFFFFFFF)
  (check "EMC_STATUS (2B4h) is RO and reports FIFO empty (bit 0)"
         (r32 (+ +emc0+ #x2B4))
         1)
  (check "DIG_DLL_STATUS (2C4h) reports locked (bits 15 and 17)"
         (r32 (+ +emc0+ #x2C4))
         #x28000)
  ;; EMC_MRR (ECh): write sets MR data + EMC_STATUS bit 20; read returns data and clears bit 20
  (w32 (+ +emc0+ #xEC) (ash 6 16))
  (let ((sts-before (r32 (+ +emc0+ #x2B4)))
        (mr6 (r32 (+ +emc0+ #xEC)))
        (sts-after (r32 (+ +emc0+ #x2B4))))
    (check "EMC0 MRR MR6 sets and clears STATUS bit 20"
           (list sts-before mr6 sts-after)
           '(#x100001 #x00060005 1)))
  (w32 (+ +emc1+ #xEC) (ash 5 16))
  (check "EMC1 MRR MR5 does not clobber EMC0 MRR"
         (list (r32 (+ +emc1+ #xEC))
               (r32 (+ +emc0+ #xEC)))
         '(#x00050001 #x00060005))
  (w32 (+ +emc0+ #xEC) (ash 8 16))
  (w32 (+ +emc1+ #xEC) (ash 9 16))
  (check "EMC MRR MR8 returns 10h and unknown MR9 returns 0"
         (list (r32 (+ +emc0+ #xEC))
               (r32 (+ +emc1+ #xEC)))
         '(#x00080010 #x00090000))
  (w32 (+ +emc0+ #x04) #x03)
  (w32 (+ +emc0+ #x00) #x03)
  (check "EMC INTMASK stores and INTSTATUS W1C keeps IRQ deasserted"
         (list (r32 (+ +emc0+ #x04))
               (dev-irq *emc0*))
         '(#x03 0)))

(defun test-dfll-defaults-and-ro ()
  (soc-reset)
  (check "DFLL reset defaults"
         (list (r32 (+ +dfll+ #x00))
               (r32 (+ +dfll+ #x04))
               (r32 (+ +dfll+ #x08))
               (r32 (+ +dfll+ #x14))
               (r32 (+ +dfll+ #x1C))
               (r32 (+ +dfll+ #x20))
               (r32 (+ +dfll+ #x40))
               (r32 (+ +dfll+ #x64))
               (r32 (+ +dfll+ #x68))
               (r32 (+ +dfll+ #x6C))
               (r32 (+ +dfll+ #x70))
               (r32 (+ +dfll+ #x74))
               (r32 (+ +dfll+ #x16C)))
         '(0 #x00000006 #x000000F0 #x0000FF40 #x00000810 #x50200000 #x0010F000
             #x00000006 #xFF402000 #xFF402000 #xFF402000 #x00000101 #x00190001))
  (w32 (+ +dfll+ #x2C) #xFFFFFFFF)
  (w32 (+ +dfll+ #x48) #xFFFFFFFF)
  (check "DFLL MONITOR_DATA (2Ch) and I2C_STS (48h) ignore writes (RO)"
         (list (r32 (+ +dfll+ #x2C))
               (r32 (+ +dfll+ #x48)))
         '(0 0)))

(defun test-dfll-loop-monitor-and-output ()
  (soc-reset)
  (setq *soc-us* 0)
  (w32 (+ +dfll+ #x28) 6)
  (w32 (+ +dfll+ #x20) #x50201200)
  (w32 (+ +dfll+ #x00) 1)
  (check "DFLL open loop I2C_STS returns shifted MIN when I2C_ENABLE set"
         (r32 (+ +dfll+ #x48))
         #x24)
  (w32 (+ +dfll+ #x24) #x5F)
  (check "DFLL OUTPUT_FORCE overrides MIN in I2C_STS"
         (r32 (+ +dfll+ #x48))
         #x3E)
  ;; CONFIG=6 => sample k = floor(us * 51 / 192); us=12 => k=3
  (w32 (+ +dfll+ #x14) #xA8)
  (setq *soc-us* 12)
  (check "DFLL open loop monitor reports NEW=1 VAL=0 and clears NEW on reread"
         (list (r32 (+ +dfll+ #x2C))
               (r32 (+ +dfll+ #x2C)))
         '(#x10000 0))
  ;; Switch to closed loop at k=3: locks at k >= 5 (us=20)
  (w32 (+ +dfll+ #x00) 2)
  (setq *soc-us* 16)
  (let ((before-lock (r32 (+ +dfll+ #x2C))))
    (setq *soc-us* 20)
    (let ((at-lock (r32 (+ +dfll+ #x2C))))
      (check "DFLL closed loop locks to 2*MULT (80) after one sample"
             (list before-lock at-lock)
             '(#x10000 #x10050))))
  ;; Change FREQ_REQ MULT=50 at k=5 (us=20): keeps old=80 at k=6 (us=24), locks to 100 at k=7 (us=28)
  (w32 (+ +dfll+ #x14) #xB2)
  (setq *soc-us* 24)
  (let ((during (r32 (+ +dfll+ #x2C))))
    (setq *soc-us* 28)
    (let ((after (r32 (+ +dfll+ #x2C))))
      (check "DFLL FREQ_REQ change keeps old rate until locked"
             (list during after)
             '(#x10050 #x10064))))
  (w32 (+ +dfll+ #x28) 0)
  (check "DFLL monitor reads 0 when MONITOR_CTRL != 6"
         (r32 (+ +dfll+ #x2C))
         0))

(defun test-soc-reset-and-unmapped ()
  (soc-reset)
  (check "soc-reset restores EMC0, EMC1, and DFLL state"
         (list (r32 (+ +emc0+ #x100))
               (r32 (+ +emc1+ #x100))
               (r32 (+ +emc0+ #xEC))
               (r32 (+ +emc1+ #xEC))
               (r32 (+ +emc0+ #x2B4))
               (r32 (+ +dfll+ #x00))
               (r32 (+ +dfll+ #x04))
               (r32 (+ +dfll+ #x14))
               (r32 (+ +dfll+ #x20))
               (r32 (+ +dfll+ #x24))
               (r32 (+ +dfll+ #x28))
               (r32 (+ +dfll+ #x48)))
         '(0 0 0 0 1 0 #x00000006 #x0000FF40 #x50200000 0 0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-emc-broadcast-and-channels)
(test-emc-status-timing-and-mrr)
(test-dfll-defaults-and-ro)
(test-dfll-loop-monitor-and-output)
(test-soc-reset-and-unmapped)
(format t "nx_emc_dfll: all passed~%")
