;;;; sor_therm.lisp - tests of T210 CAR Slice 10 upgrades, SOR1, DPAUX1, and SOCTHERM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +sor1+ #x54580000)
(defconstant +dpaux1+ #x545C0000)
(defconstant +soctherm+ #x700E2000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check-pll-lock (label base-off)
  (w32 (+ +car+ base-off) 0)
  (let ((off-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
    (w32 (+ +car+ base-off) (ash 1 30))
    (let ((on-en (ldb (byte 1 30) (r32 (+ +car+ base-off))))
          (on-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
      (w32 (+ +car+ base-off) 0)
      (let ((reoff-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
        (check label (list off-lock on-en on-lock reoff-lock) '(0 1 1 0))))))

(defun test-car-slice10 ()
  (soc-reset)
  ;; OSC_FREQ_DET (#x058) and OSC_FREQ_DET_STATUS (#x05C)
  (w32 (+ +car+ #x058) #x80000000)
  (check "CAR OSC_FREQ_DET win=0 self-clears TRIG and computes status #x0493"
         (list (r32 (+ +car+ #x058)) (r32 (+ +car+ #x05C)))
         (list #x00000000 #x0493))
  (w32 (+ +car+ #x058) #x80000001)
  (check "CAR OSC_FREQ_DET win=1 self-clears TRIG and computes status #x0927"
         (list (r32 (+ +car+ #x058)) (r32 (+ +car+ #x05C)))
         (list #x00000001 #x0927))
  (w32 (+ +car+ #x058) #x00000005)
  (w32 (+ +car+ #x05C) #xDEADBEEF)
  (check "CAR OSC_FREQ_DET non-trig write and STATUS RO"
         (list (r32 (+ +car+ #x058)) (r32 (+ +car+ #x05C)))
         (list #x00000005 #x0927))
  ;; 5 additional PLL LOCK bits
  (check-pll-lock "CAR PLLD2_BASE LOCK follows ENABLE" #x4B8)
  (check-pll-lock "CAR PLLC2_BASE LOCK follows ENABLE" #x4E8)
  (check-pll-lock "CAR PLLC3_BASE LOCK follows ENABLE" #x4FC)
  (check-pll-lock "CAR PLLDP_BASE LOCK follows ENABLE" #x590)
  (check-pll-lock "CAR PLLA1_BASE LOCK follows ENABLE" #x67C)
  ;; Legacy RST_CPU_CMPLX_SET (#x340) / CLR (#x344) aliased to *cpug-rst* (#x450/#x454)
  (w32 (+ +car+ #x344) #x0000000F)
  (let ((after-clr (list (r32 (+ +car+ #x340)) (r32 (+ +car+ #x344))
                         (r32 (+ +car+ #x450)) (r32 (+ +car+ #x454)))))
    (w32 (+ +car+ #x340) #x00000005)
    (check "CAR RST_CPU_CMPLX_SET/CLR legacy alias matches RST_CPUG_CMPLX"
           (list after-clr (r32 (+ +car+ #x450)) (r32 (+ +car+ #x340)))
           (list (list #xFFFFFFF0 #xFFFFFFF0 #xFFFFFFF0 #xFFFFFFF0)
                 #xFFFFFFF5 #xFFFFFFF5)))
  ;; CLK_CPUG_CMPLX_SET (#x470) / CLR (#x474) targeting CLK_CPU_CMPLX (#x04C)
  (w32 (+ +car+ #x04C) #x00000010)
  (w32 (+ +car+ #x470) #x00000003)
  (let ((after-set (r32 (+ +car+ #x04C))))
    (w32 (+ +car+ #x474) #x00000001)
    (check "CAR CLK_CPUG_CMPLX_SET/CLR mirror targets CLK_CPU_CMPLX"
           (list after-set (r32 (+ +car+ #x04C)) (r32 (+ +car+ #x470)) (r32 (+ +car+ #x474)))
           (list #x00000013 #x00000012 #x00000012 #x00000012))))

(defun test-sor1 ()
  (soc-reset)
  (w32 (+ +sor1+ #x550) #x80000001)
  (w32 (+ +sor1+ #x554) #x8010000F)
  (check "SOR1 SOR_PWR and SOR_LANE_SEQ_CTL self-clear SETTING_NEW"
         (list (r32 (+ +sor1+ #x550)) (r32 (+ +sor1+ #x554)))
         (list #x00000001 #x0010000F))
  (w32 (+ +sor1+ #x590) #x11223344)
  (w32 (+ +sor1+ #x7A0) #x55667788)
  (w32 (+ +sor1+ #x7A4) #x00000099)
  (w32 (+ +sor1+ #x870) #xAABBCCDD)
  (w32 (+ +sor1+ #x874) #x000000EE)
  (check "SOR1 DP_SPARE0 and HDCP BKSV registers R/W"
         (list (r32 (+ +sor1+ #x590)) (r32 (+ +sor1+ #x7A0)) (r32 (+ +sor1+ #x7A4))
               (r32 (+ +sor1+ #x870)) (r32 (+ +sor1+ #x874)))
         (list #x11223344 #x55667788 #x00000099 #xAABBCCDD #x000000EE)))

(defun test-dpaux1 ()
  (soc-reset)
  (w32 (+ +dpaux1+ #x038) #x0000110F)
  (check "DPAUX1 DP_AUXCTL self-clears TRANSACTREQ bit 8"
         (r32 (+ +dpaux1+ #x038))
         #x0000100F)
  (w32 (+ +dpaux1+ #x03C) #xFFFFFFFF)
  (check "DPAUX1 DP_AUXSTAT reports idle 0"
         (r32 (+ +dpaux1+ #x03C))
         0)
  (setf (dev-reg *dpaux1* #x058) #x0000000F)
  (w32 (+ +dpaux1+ #x058) #x00000005)
  (check "DPAUX1 INTR_AUX is W1C"
         (r32 (+ +dpaux1+ #x058))
         #x0000000A))

(defun test-soctherm ()
  (soc-reset)
  (let ((init-t1 (r32 (+ +soctherm+ #x088)))
        (init-t2 (r32 (+ +soctherm+ #x08C))))
    (w32 (+ +soctherm+ #x088) #x12345678)
    (w32 (+ +soctherm+ #x08C) #x87654321)
    (check "SOCTHERM SENSOR_TEMP1/2 reset to #x04600460 and ignore writes"
           (list init-t1 init-t2 (r32 (+ +soctherm+ #x088)) (r32 (+ +soctherm+ #x08C)))
           (list #x04600460 #x04600460 #x04600460 #x04600460)))
  ;; TSENSOR_STATUS0/1 VALID bit 31 follows CONFIG0.STOP (bit 0) = 0 and is RO
  (w32 (+ +soctherm+ #x00C) #x12345678)
  (w32 (+ +soctherm+ #x010) #x12345678)
  (check "SOCTHERM TSENSOR_STATUS0/1 VALID=1 at reset and RO"
         (list (r32 (+ +soctherm+ #x00C)) (r32 (+ +soctherm+ #x010))
               (r32 (+ +soctherm+ #x02C)) (r32 (+ +soctherm+ #x030))
               (r32 (+ +soctherm+ #x04C)) (r32 (+ +soctherm+ #x050))
               (r32 (+ +soctherm+ #x06C)) (r32 (+ +soctherm+ #x070)))
         (list #x80000000 #x80000000 #x80000000 #x80000000
               #x80000000 #x80000000 #x80000000 #x80000000))
  (w32 (+ +soctherm+ #x000) 1)
  (w32 (+ +soctherm+ #x040) 1)
  (let ((stopped (list (r32 (+ +soctherm+ #x00C)) (r32 (+ +soctherm+ #x010))
                       (r32 (+ +soctherm+ #x02C)) (r32 (+ +soctherm+ #x04C))
                       (r32 (+ +soctherm+ #x050)) (r32 (+ +soctherm+ #x06C)))))
    (w32 (+ +soctherm+ #x000) 0)
    (w32 (+ +soctherm+ #x040) 0)
    (check "SOCTHERM TSENSOR_STATUS0/1 VALID clears on CONFIG0.STOP=1 and restores on 0"
           (list stopped (r32 (+ +soctherm+ #x00C)) (r32 (+ +soctherm+ #x04C)))
           (list (list 0 0 #x80000000 0 0 #x80000000)
                 #x80000000 #x80000000)))
  ;; THERMCTL_INTR_STATUS (#x0E0) W1C and THERMCTL_INTR_ENABLE (#x0E4) R/W
  (setf (dev-reg *soctherm* #x0E0) #x000000FF)
  (w32 (+ +soctherm+ #x0E0) #x0000000F)
  (w32 (+ +soctherm+ #x0E4) #x000000AA)
  (check "SOCTHERM THERMCTL_INTR_STATUS W1C and THERMCTL_INTR_ENABLE R/W"
         (list (r32 (+ +soctherm+ #x0E0)) (r32 (+ +soctherm+ #x0E4)))
         (list #x000000F0 #x000000AA))
  (check "Slice 10 unmapped count is 0" *soc-unmapped* 0))

(test-car-slice10)
(test-sor1)
(test-dpaux1)
(test-soctherm)
(format t "nx_sor_therm: all passed~%")
