;;;; ape_mbox.lisp - tests of T210 APE AMISC mailboxes, shared/arbitrated semaphores, TSC latch, ARAM aperture, and reset cleanup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-ape-reset ()
  (soc-reset)
  (check "AMISC reset values (04/08/0C/10/14/50/54)"
         (list (soc-read32 #x702EC004)
               (soc-read32 #x702EC008)
               (soc-read32 #x702EC00C)
               (soc-read32 #x702EC010)
               (soc-read32 #x702EC014)
               (soc-read32 #x702EC050)
               (soc-read32 #x702EC054))
         '(#xE0800000 #x00C00000 #x02000000 #x00C02000 #x80000000 #x80000000 #x7F800000))
  (w32 #x702EC014 0)
  (check "ADSP_STATUS is RO" (soc-read32 #x702EC014) #x80000000)
  (check "AMC reset value at 08h is Fh" (soc-read32 #x702EF008) #xF)
  (check "AGIC empty mailbox SPIs 36..39 raised at reset"
         (logand (gic-dist-read *agic* 0 0 #x208) #xFF) #xF0)
  (check "reset unmapped count is 0" *soc-unmapped* 0))

(defun test-ape-mailboxes ()
  (soc-reset)
  ;; Enable AGIC distributor and CPU0 interface, route mailbox-full SPIs 32..35 (IDs 64..67) to CPU0
  (w32 #x702F9000 3)
  (w32 #x702F9108 #x0F)
  (w32 #x702F9840 #x01010101)
  (w32 #x702FA000 3)
  (w32 #x702FA004 #xF8)
  ;; Write MBOX0 with TAG=1
  (w32 #x702EC058 #x8000CAFE)
  (check "MBOX0 read preserves TAG and payload"
         (soc-read32 #x702EC058) #x8000CAFE)
  (check "MBOX0 TAG=1 sets full SPI 32 and CCPLEX SPI 102"
         (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
               (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
         '(#xE1 t))
  ;; Fill MBOX1..3
  (w32 #x702EC05C #x80001111)
  (w32 #x702EC060 #x80002222)
  (w32 #x702EC064 #x80003333)
  (check "MBOX0..3 all full sets SPIs 32..35 and clears empty SPIs 36..39"
         (logand (gic-dist-read *agic* 0 0 #x208) #xFF) #x0F)
  ;; Clear MBOX0 TAG while MBOX1..3 stay full
  (w32 #x702EC058 #x00001234)
  (check "clearing MBOX0 keeps CCPLEX SPI 102 asserted while MBOX1..3 full"
         (list (soc-read32 #x702EC058)
               (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
               (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
         '(#x00001234 #x1E t))
  ;; Clear MBOX1..3
  (w32 #x702EC05C 0)
  (w32 #x702EC060 0)
  (w32 #x702EC064 0)
  (check "clearing all mailboxes restores empty SPIs and clears CCPLEX SPI 102"
         (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
               (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
         '(#xF0 nil))
  ;; ADSP-master write to MBOX2 sets full SPI 34 and raises CCPLEX SPI 102
  (setq *ape-master* 1)
  (w32 #x702EC060 #x80005678)
  (setq *ape-master* 0)
  (check "ADSP write to MBOX2 sets full SPI 34 and raises CCPLEX SPI 102"
         (list (soc-read32 #x702EC060)
               (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
               (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
         '(#x80005678 #xB4 t))
  (w32 #x702EC060 0)
  (check "mailboxes unmapped count is 0" *soc-unmapped* 0))

(defun test-ape-semaphores ()
  (soc-reset)
  ;; Shared semaphores: SHRD_SMP_STA (1Ch), SET (20h), CLR (24h)
  (check "SHRD_SMP_STA reset is 0" (soc-read32 #x702EC01C) 0)
  (w32 #x702EC020 #xA5)
  (check "SHRD_SMP_SET sets bits and reads 0"
         (list (soc-read32 #x702EC01C) (soc-read32 #x702EC020))
         '(#xA5 0))
  (w32 #x702EC020 #x10F)
  (check "SHRD_SMP_SET masks to 8 bits" (soc-read32 #x702EC01C) #xAF)
  (w32 #x702EC024 #x0C)
  (check "SHRD_SMP_CLR clears bits and reads 0"
         (list (soc-read32 #x702EC01C) (soc-read32 #x702EC024))
         '(#xA3 0))
  ;; Arbitrated semaphores: CPU (28h/2Ch/30h), ADSP (34h/38h/3Ch), REQ (40h/44h)
  (w32 #x702EC02C #x05)
  (w32 #x702EC038 #x03)
  (check "arbitrated sema: partial grant and contention queueing"
         (list (soc-read32 #x702EC028) (soc-read32 #x702EC034)
               (soc-read32 #x702EC040) (soc-read32 #x702EC044))
         '(#x05 #x02 #x01 #x00))
  (w32 #x702EC02C #x02)
  (check "arbitrated sema: CPU request queued on ADSP-held bit 1"
         (list (soc-read32 #x702EC044)
               (soc-read32 #x702EC02C) (soc-read32 #x702EC030)
               (soc-read32 #x702EC038) (soc-read32 #x702EC03C))
         '(#x02 0 0 0 0))
  (w32 #x702EC028 #xFF)
  (w32 #x702EC034 #xFF)
  (w32 #x702EC040 #xFF)
  (w32 #x702EC044 #xFF)
  (check "arbitrated sema: status and request regs are RO"
         (list (soc-read32 #x702EC028) (soc-read32 #x702EC034)
               (soc-read32 #x702EC040) (soc-read32 #x702EC044))
         '(#x05 #x02 #x01 #x02))
  (w32 #x702EC030 #x05)
  (check "arbitrated sema: CPU PUT hands bit 0 to waiting ADSP and frees bit 2"
         (list (soc-read32 #x702EC028) (soc-read32 #x702EC034)
               (soc-read32 #x702EC040) (soc-read32 #x702EC044))
         '(#x00 #x03 #x00 #x02))
  (w32 #x702EC03C #x03)
  (check "arbitrated sema: ADSP PUT hands bit 1 to waiting CPU and frees bit 0"
         (list (soc-read32 #x702EC028) (soc-read32 #x702EC034)
               (soc-read32 #x702EC040) (soc-read32 #x702EC044))
         '(#x02 #x00 #x00 #x00))
  (check "semaphores unmapped count is 0" *soc-unmapped* 0))

(defun test-ape-tsc ()
  (soc-reset)
  (w32 #x700F0000 1)
  (soc-advance 1000)
  (let* ((hi (soc-read32 #x702EC048))
         (latched (logbitp 31 (soc-read32 #x702EC04C))))
    ;; Advance while latched: low read must still return the snapshotted count
    (soc-advance 500)
    (let* ((lo (soc-read32 #x702EC048))
           (cleared (logbitp 31 (soc-read32 #x702EC04C)))
           (hi2 (soc-read32 #x702EC048))
           (lo2 (soc-read32 #x702EC048)))
      (check "TSC latch holds snapshot across counter advance"
             (list hi latched lo cleared hi2 lo2)
             '(0 t 19200 nil 0 28800))))
  (w32 #x702EC048 #xDEADBEEF)
  (w32 #x702EC04C #x80000000)
  (check "TSC and TSC_DEBUG are RO"
         (logbitp 31 (soc-read32 #x702EC04C)) nil)
  (check "TSC unmapped count is 0" *soc-unmapped* 0))

(defun test-ape-aram-and-reset ()
  (soc-reset)
  (w32 #x702EF028 #x00401000)
  (w32 #x702EF800 #x11223344)
  (soc-write32 #x702EF800 #xAABBCCDD #x0000FF00)
  (check "ARAM aperture byte-lane write matches direct ARAM read"
         (list (soc-read32 #x702EF800) (aram-read32 #x1000))
         '(#x1122CC44 #x1122CC44))
  (w32 #x702EF028 #x00402000)
  (w32 #x702EFFF0 #xDEADBEEF)
  (check "ARAM aperture window switch isolates banks"
         (list (aram-read32 #x27F0) (soc-read32 #x702EF800))
         '(#xDEADBEEF 0))
  (w32 #x702EF028 #x00401000)
  (check "ARAM aperture switch back preserves first window"
         (soc-read32 #x702EF800) #x1122CC44)
  ;; Dirty mailboxes, semaphores, and TSC latch, then verify soc-reset cleans everything
  (w32 #x702EC058 #x80000001)
  (w32 #x702EC020 #x55)
  (w32 #x702EC02C #x01)
  (w32 #x702EC038 #x01)
  (soc-read32 #x702EC048)
  (soc-reset)
  (check "soc-reset clears mailboxes, semaphores, TSC latch, and ARAM"
         (list (soc-read32 #x702EC058)
               (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
               (soc-read32 #x702EC01C)
               (soc-read32 #x702EC028)
               (soc-read32 #x702EC034)
               (soc-read32 #x702EC040)
               (logbitp 31 (soc-read32 #x702EC04C))
               (aram-read32 #x1000)
               (aram-read32 #x27F0))
         '(0 #xF0 0 0 0 0 nil 0 0))
  (check "ARAM/reset unmapped count is 0" *soc-unmapped* 0))

(test-ape-reset)
(test-ape-mailboxes)
(test-ape-semaphores)
(test-ape-tsc)
(test-ape-aram-and-reset)
(format t "nx_ape_mbox: all passed~%")
