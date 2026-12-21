;;;; sysctr1_qspi_adma.lisp - tests for T210 SYSCTR1 (7010_0000h), QSPI (7041_0000h),
;;;; and ADMA (702E_2000h) (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sysctr0+ #x700F0000)
(defconstant +sysctr1+ #x70100000)
(defconstant +qspi+ #x70410000)
(defconstant +adma+ #x702E2000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-sysctr1 ()
  (soc-reset)
  (check "SYSCTR1 reset defaults are 0"
         (list (r32 (+ +sysctr1+ #x00))
               (r32 (+ +sysctr1+ #x04))
               (r32 (+ +sysctr1+ #x08)))
         '(0 0 0))
  ;; Program SYSCTR0 counter value and verify SYSCTR1 mirrors it
  (w32 (+ +sysctr0+ #x08) #xCAFEBABE)
  (w32 (+ +sysctr0+ #x0C) #x00001234)
  (check "SYSCTR1 mirrors SYSCTR0 counter"
         (list (r32 (+ +sysctr1+ #x00))
               (r32 (+ +sysctr1+ #x04)))
         '(#xCAFEBABE #x00001234))
  ;; Enable SYSCTR0 at 19.2 MHz and advance time
  (w32 (+ +sysctr0+ #x20) 19200000)
  (w32 (+ +sysctr0+ #x00) 1)
  (soc-advance 100)
  (let ((lo (r32 (+ +sysctr1+ #x00)))
        (hi (r32 (+ +sysctr1+ #x04))))
    (check "SYSCTR1 tracks advancing SYSCTR0 when enabled"
           (list (= lo (r32 (+ +sysctr0+ #x08)))
                 (= hi (r32 (+ +sysctr0+ #x0C)))
                 (> lo #xCAFEBABE))
           '(t t t))
    ;; Writes to SYSCTR1 are ignored (RO) and other offsets read 0
    (w32 (+ +sysctr1+ #x00) #x11111111)
    (w32 (+ +sysctr1+ #x04) #x22222222)
    (w32 (+ +sysctr1+ #x08) #x33333333)
    (w32 (+ +sysctr1+ #x100) #x44444444)
    (check "SYSCTR1 writes are ignored (RO) and other offsets read 0"
           (list (r32 (+ +sysctr1+ #x00))
                 (r32 (+ +sysctr1+ #x04))
                 (r32 (+ +sysctr1+ #x08))
                 (r32 (+ +sysctr1+ #x100)))
           (list lo hi 0 0)))
  (check "SYSCTR1 zero unmapped accesses" *soc-unmapped* 0))

(defun test-qspi ()
  (soc-reset)
  (check "QSPI reset defaults: COMMAND1, TRANS_STATUS, FIFO_STATUS"
         (list (r32 (+ +qspi+ #x000))
               (r32 (+ +qspi+ #x010))
               (r32 (+ +qspi+ #x014)))
         '(#x43C00000 #x00FF0000 #x00400005))
  ;; COMMAND1 PIO GO (bit 31) self-clears and sets TRANS_STATUS RDY (bit 30)
  (w32 (+ +qspi+ #x000) #x80123456)
  (check "QSPI COMMAND1 PIO GO self-clears and sets TRANS_STATUS RDY"
         (list (r32 (+ +qspi+ #x000))
               (r32 (+ +qspi+ #x010)))
         '(#x00123456 #x40FF0000))
  ;; TRANS_STATUS bit 30 is W1C; bits 31 & 29:0 are RO
  (w32 (+ +qspi+ #x010) #x8000FFFF)
  (let ((before (r32 (+ +qspi+ #x010))))
    (w32 (+ +qspi+ #x010) #xFFFFFFFF)
    (check "QSPI TRANS_STATUS bit 30 is W1C and bits 31 & 29:0 are RO"
           (list before (r32 (+ +qspi+ #x010)))
           '(#x40FF0000 #x00FF0000)))
  ;; DMA_CTL GO (bit 31) self-clears and sets TRANS_STATUS RDY (bit 30)
  (w32 (+ +qspi+ #x020) #x80ABCDEF)
  (let ((ctl (r32 (+ +qspi+ #x020)))
        (sts (r32 (+ +qspi+ #x010))))
    (w32 (+ +qspi+ #x010) #x40000000)
    (check "QSPI DMA_CTL GO self-clears and sets TRANS_STATUS RDY"
           (list ctl sts (r32 (+ +qspi+ #x010)))
           '(#x00ABCDEF #x40FF0000 #x00FF0000)))
  ;; FIFO_STATUS flush bits self-clear, #xC00001F0 W1C, #x00400005 RO preserved
  (w32 (+ +qspi+ #x014) #x0000C000)
  (let ((after-flush (r32 (+ +qspi+ #x014))))
    (dev-set-bits *qspi* #x014 #xC00001F0)
    (let ((with-err (r32 (+ +qspi+ #x014))))
      (w32 (+ +qspi+ #x014) #x80000050)
      (let ((partial (r32 (+ +qspi+ #x014))))
        (w32 (+ +qspi+ #x014) #x400001A0)
        (check "QSPI FIFO_STATUS flush self-clears, #xC00001F0 W1C, #x00400005 preserved"
               (list after-flush with-err partial (r32 (+ +qspi+ #x014)))
               '(#x00400005 #xC04001F5 #x404001A5 #x00400005)))))
  ;; TX_FIFO WO sink, RX_FIFO RO 0, other regs R/W
  (w32 (+ +qspi+ #x108) #xDEADBEEF)
  (w32 (+ +qspi+ #x188) #xCAFEBABE)
  (w32 (+ +qspi+ #x004) #x12345678)
  (w32 (+ +qspi+ #x028) #x9ABCDEF0)
  (check "QSPI TX/RX_FIFO read 0 and other regs are R/W"
         (list (r32 (+ +qspi+ #x108))
               (r32 (+ +qspi+ #x188))
               (r32 (+ +qspi+ #x004))
               (r32 (+ +qspi+ #x028)))
         '(0 0 #x12345678 #x9ABCDEF0))
  (soc-reset)
  (check "soc-reset restores QSPI defaults"
         (list (r32 (+ +qspi+ #x000))
               (r32 (+ +qspi+ #x010))
               (r32 (+ +qspi+ #x014))
               (r32 (+ +qspi+ #x004))
               (r32 (+ +qspi+ #x020)))
         '(#x43C00000 #x00FF0000 #x00400005 0 0))
  (check "QSPI zero unmapped accesses" *soc-unmapped* 0))

(defun test-adma ()
  (soc-reset)
  (check "ADMA reset defaults are 0"
         (list (r32 (+ +adma+ #x000))
               (r32 (+ +adma+ #x00C))
               (r32 (+ +adma+ #x010))
               (r32 (+ +adma+ #xA80))
               (r32 (+ +adma+ #xC00))
               (r32 (+ +adma+ #xC10))
               (r32 (+ +adma+ #xC20)))
         '(0 0 0 0 0 0 0))
  ;; Per-channel CH_CMD R/W and CH_STATUS RO mirroring CH_CMD bit 0
  (w32 (+ +adma+ #x000) #x00000003)
  (w32 (+ +adma+ #xA80) #x00000001)
  (w32 (+ +adma+ #x00C) #xFFFFFFFF)
  (let ((cmd0 (r32 (+ +adma+ #x000)))
        (sts0 (r32 (+ +adma+ #x00C)))
        (sts21 (r32 (+ +adma+ #xA8C))))
    (w32 (+ +adma+ #x000) #x00000002)
    (check "ADMA CH_CMD R/W and CH_STATUS mirrors bit 0 (RO)"
           (list cmd0 sts0 sts21 (r32 (+ +adma+ #x00C)))
           '(#x00000003 1 1 0)))
  ;; Per-channel CH_INT_SET/CLEAR synced with GLOBAL_INT_STATUS
  (w32 (+ +adma+ #x014) 1)
  (w32 (+ +adma+ #xA94) 1)
  ;; Direct writes to RO CH_INT_STATUS and GLOBAL_INT_STATUS are ignored
  (w32 (+ +adma+ #x010) 0)
  (w32 (+ +adma+ #xC20) 0)
  (let ((set0-r (r32 (+ +adma+ #x014)))
        (int0 (r32 (+ +adma+ #x010)))
        (int21 (r32 (+ +adma+ #xA90)))
        (gint (r32 (+ +adma+ #xC20))))
    (w32 (+ +adma+ #x018) 1)
    (check "ADMA per-channel CH_INT_SET/CLEAR sync with GLOBAL_INT_STATUS"
           (list set0-r int0 int21 gint
                 (r32 (+ +adma+ #x018))
                 (r32 (+ +adma+ #x010))
                 (r32 (+ +adma+ #xC20)))
           '(0 1 1 #x00200001 0 0 #x00200000)))
  ;; Per-channel CH_SOFT_RESET self-clears and clears CH_CMD bit 0 & CH_INT_STATUS & GLOBAL_INT_STATUS bit ch
  (w32 (+ +adma+ #xA84) 1)
  (check "ADMA CH_SOFT_RESET clears CH_CMD bit 0 and interrupt status"
         (list (r32 (+ +adma+ #xA84))
               (r32 (+ +adma+ #xA80))
               (r32 (+ +adma+ #xA8C))
               (r32 (+ +adma+ #xA90))
               (r32 (+ +adma+ #xC20)))
         '(0 0 0 0 0))
  ;; CH_TC_STATUS (+48h) RO and other per-channel regs R/W (channel 3 base = #x180)
  (w32 (+ +adma+ #x1C8) #x55AA55AA)
  (w32 (+ +adma+ #x1A0) #x12345678)
  (w32 (+ +adma+ #x1BC) #x87654321)
  (check "ADMA CH_TC_STATUS is RO and other per-channel regs are R/W"
         (list (r32 (+ +adma+ #x1C8))
               (r32 (+ +adma+ #x1A0))
               (r32 (+ +adma+ #x1BC)))
         '(0 #x12345678 #x87654321))
  ;; GLOBAL_INT_SET/CLEAR 22-bit mask synced with per-channel CH_INT_STATUS
  (w32 (+ +adma+ #xC28) #xFFFFFFFF)
  (let ((gset-r (r32 (+ +adma+ #xC28)))
        (gint-all (r32 (+ +adma+ #xC20)))
        (c0 (r32 (+ +adma+ #x010)))
        (c10 (r32 (+ +adma+ #x510)))
        (c21 (r32 (+ +adma+ #xA90))))
    (w32 (+ +adma+ #xC2C) #x00200401)
    (check "ADMA GLOBAL_INT_SET/CLEAR sync 22-bit mask with per-channel status"
           (list gset-r gint-all c0 c10 c21
                 (r32 (+ +adma+ #xC2C))
                 (r32 (+ +adma+ #xC20))
                 (r32 (+ +adma+ #x010))
                 (r32 (+ +adma+ #x510))
                 (r32 (+ +adma+ #xA90))
                 (r32 (+ +adma+ #x090)))
           '(0 #x003FFFFF 1 1 1 0 #x001FFBFE 0 0 0 1)))
  ;; Global R/W regs, GLOBAL_STATUS RO=0, GLOBAL_SOFT_RESET resets *adma*
  (w32 (+ +adma+ #xC00) #x11111111)
  (w32 (+ +adma+ #xC08) #x22222222)
  (w32 (+ +adma+ #xC10) #xFFFFFFFF)
  (w32 (+ +adma+ #xC24) #x33333333)
  (w32 (+ +adma+ #xC30) #x44444444)
  (let ((gregs (list (r32 (+ +adma+ #xC00))
                     (r32 (+ +adma+ #xC08))
                     (r32 (+ +adma+ #xC10))
                     (r32 (+ +adma+ #xC24))
                     (r32 (+ +adma+ #xC30)))))
    (w32 (+ +adma+ #xC04) 1)
    (check "ADMA global R/W regs, GLOBAL_STATUS RO=0, and GLOBAL_SOFT_RESET"
           (list gregs
                 (r32 (+ +adma+ #xC04))
                 (r32 (+ +adma+ #xC00))
                 (r32 (+ +adma+ #xC20))
                 (r32 (+ +adma+ #x090))
                 (r32 (+ +adma+ #x1A0)))
           '((#x11111111 #x22222222 0 #x33333333 #x44444444) 0 0 0 0 0)))
  ;; soc-reset clears ADMA state
  (w32 (+ +adma+ #xC00) #xABCDEF01)
  (soc-reset)
  (check "soc-reset clears ADMA state" (r32 (+ +adma+ #xC00)) 0)
  (check "ADMA zero unmapped accesses" *soc-unmapped* 0))

(test-sysctr1)
(test-qspi)
(test-adma)
(format t "nx_sysctr1_qspi_adma: all passed~%")
