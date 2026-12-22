;;;; starlet_lle_batch47.lisp - Wii LLE Batch 47: Hollywood SDHC0 CLOCK_CTRL
;;;; INTERNAL_CLK_STABLE mirror / SW_RESET_CMD+DAT non-destructive self-clear /
;;;; RO register guards, Starlet 0D00xxxxh vs 0D80xxxxh MMIO mirror symmetry and
;;;; HW_ARMIRQMASK/HW_ARMFIQMASK gating, and /dev/es content fd pool exhaustion,
;;;; seek bounds, partial/EOF read, and short-buffer metadata guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun b47-set-vec (vec-pa idx ptr len)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8)) ptr)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8) 4) len))

(defun b47-read-cstr (pa max-len)
  (let ((chars nil))
    (dotimes (i max-len)
      (let ((b (sys.gc::gc-read8 (+ pa i))))
        (when (= b 0) (return))
        (push (code-char b) chars)))
    (coerce (nreverse chars) 'string)))

;; 1. Hollywood SDHC0 CLOCK_CTRL (0D07002Ch): INTERNAL_CLK_EN (bit 0) mirrors
;;    to INTERNAL_CLK_STABLE (bit 1), SW_RESET_CMD/DAT (bits 25..26) self-clear
;;    without wiping operational regs, RO regs reject writes, and SDHC1 stays isolated.
;; UNVERIFIED against live Hollywood SDHC hardware.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D070000 #x10020000) ; SYSADDR
(arm-bus-write32 #x0D07002C #x00000001) ; INTERNAL_CLK_EN = 1
(let ((clk1 (arm-bus-read32 #x0D07002C)))
  (arm-bus-write32 #x0D07002C #x00000000) ; INTERNAL_CLK_EN = 0
  (let ((clk0 (arm-bus-read32 #x0D07002C)))
    (arm-bus-write32 #x0D07002C #x06000001) ; SW_RESET_CMD | SW_RESET_DAT | INTERNAL_CLK_EN
    (let ((rst-clk (arm-bus-read32 #x0D07002C))
          (rst-sa (arm-bus-read32 #x0D070000)))
      ;; RO register guards: RESP0, RESP3, PRESENT_STATE, CAPABILITIES, HOST_VER.
      (arm-bus-write32 #x0D070010 #xDEADBEEF)
      (arm-bus-write32 #x0D07001C #x11223344)
      (arm-bus-write32 #x0D070024 #x55667788)
      (arm-bus-write32 #x0D070040 #xFFFFFFFF)
      (arm-bus-write32 #x0D0700FC #x99999999)
      (format t "sdhc-clk: c1 ~X c0 ~X rst ~X/~X ro ~X/~X/~X/~X/~X s1 ~X/~X~%"
              clk1 clk0 rst-clk rst-sa
              (arm-bus-read32 #x0D070010)
              (arm-bus-read32 #x0D07001C)
              (arm-bus-read32 #x0D070024)
              (arm-bus-read32 #x0D070040)
              (arm-bus-read32 #x0D0700FC)
              (arm-bus-read32 #x0D08002C)
              (arm-bus-read32 #x0D080040)))))

;; 2. Starlet 0D00xxxxh vs 0D80xxxxh Hollywood MMIO mirror symmetry and
;;    independent HW_ARMIRQMASK / HW_ARMFIQMASK gating via starlet-mmio-write32.
;; UNVERIFIED against live Hollywood MMIO mirror hardware.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D800180 #x11112222) ; HW_SPARE0
(arm-bus-write32 #x0D800188 #x33334444) ; HW_SPARE1
(arm-bus-write32 #x0D800070 #x000000AA) ; HW_AIPPROT
(arm-bus-write32 #x0D800088 #x00000055) ; HW_USBFRCRST
(arm-bus-write32 #x0D800044 #x000000CC) ; HW_IOPINTSTS
(arm-bus-write32 #x0D800190 #x00000123) ; HW_CLOCKS
(arm-bus-write32 #x0D800198 #x00000456) ; HW_COMPAT
(arm-bus-write32 #x0D8001CC #x00000789) ; HW_PLLAIEXT
(arm-bus-write32 #x0D8001D0 #x00000ABC) ; HW_PLLAI
(arm-bus-write32 #x0D000214 #xCAFEBABE) ; HW_VERSION (RO) via mirror
(setq sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-nand+)
(arm-bus-write32 #x0D000040 sys.gc::+hw-irq-nand+) ; HW_ARMFIQMASK only
(let ((i0 (arm-irq-line *starlet*))
      (f0 (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D00003C sys.gc::+hw-irq-nand+) ; HW_ARMIRQMASK too
  (let ((i1 (arm-irq-line *starlet*))
        (f1 (arm-fiq-line *starlet*)))
    (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-nand+) ; HW_ARMIRQFLAG W1C
    (format t "mmio-mir: s ~X/~X p ~X/~X/~X c ~X/~X/~X/~X ver ~X fiq ~D/~D/~D/~D/~D/~D~%"
            (arm-bus-read32 #x0D000180)
            (arm-bus-read32 #x0D000188)
            (arm-bus-read32 #x0D000070)
            (arm-bus-read32 #x0D000088)
            (arm-bus-read32 #x0D000044)
            (arm-bus-read32 #x0D000190)
            (arm-bus-read32 #x0D000198)
            (arm-bus-read32 #x0D0001CC)
            (arm-bus-read32 #x0D0001D0)
            (arm-bus-read32 #x0D800214)
            i0 f0 i1 f1
            (arm-irq-line *starlet*)
            (arm-fiq-line *starlet*))))

;; 3. /dev/es content fd pool exhaustion (16 slots), close/double-close/reuse,
;;    ES_SEEKCONTENT SET/CUR/END & underflow/overflow bounds, and partial/EOF read.
;; UNVERIFIED against live IOS ES module.
(gc-reset)
(starlet-reset)
(sys.gc::ios-es-reset)
(let ((vec #x10010000)
      (in0 #x10010100)
      (in1 #x10010110)
      (in2 #x10010120)
      (out #x10010200)
      (ok 0))
  (dotimes (i 16)
    (sys.gc::gc-write32 in0 i)
    (b47-set-vec vec 0 in0 4)
    (when (= (sys.gc::ios-es-ioctlv #x16 1 0 vec) i)
      (setq ok (+ ok 1))))
  ;; 17th open must fail with +ipc-einval+.
  (sys.gc::gc-write32 in0 16)
  (b47-set-vec vec 0 in0 4)
  (let ((full (sys.gc::ios-es-ioctlv #x16 1 0 vec)))
    ;; Close slot 5, double-close slot 5, reopen via ES_OPENTITLECONTENT.
    (sys.gc::gc-write32 in0 5)
    (let ((cl1 (sys.gc::ios-es-ioctlv #x0B 1 0 vec))
          (cl2 (sys.gc::ios-es-ioctlv #x0B 1 0 vec)))
    (sys.gc::gc-write32 in2 99)
    (b47-set-vec vec 0 in0 8)
    (b47-set-vec vec 1 in1 4)
    (b47-set-vec vec 2 in2 4)
    (let ((reopen (sys.gc::ios-es-ioctlv #x09 3 0 vec)))
      ;; ES_SEEKCONTENT (#x23) checks on reopened slot 5 (size 256).
      (sys.gc::gc-write32 in0 5)
      (b47-set-vec vec 0 in0 4)
      (b47-set-vec vec 1 in1 4)
      (b47-set-vec vec 2 in2 4)
      (sys.gc::gc-write32 in1 250)
      (sys.gc::gc-write32 in2 0)
      (let ((s-set (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
        (sys.gc::gc-write32 in1 10)
        (sys.gc::gc-write32 in2 1)
        (let ((s-ovr (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
          (sys.gc::gc-write32 in1 #xFFFFFFFC)
          (sys.gc::gc-write32 in2 1)
          (let ((s-neg (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
            (sys.gc::gc-write32 in1 0)
            (sys.gc::gc-write32 in2 2)
            (let ((s-end (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
              (sys.gc::gc-write32 in1 0)
              (sys.gc::gc-write32 in2 3)
              (let ((s-bad (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
                (sys.gc::gc-write32 in1 #xFFFFFFFF)
                (sys.gc::gc-write32 in2 0)
                (let ((s-und (sys.gc::ios-es-ioctlv #x23 3 0 vec)))
                  (sys.gc::gc-write32 in1 252)
                  (sys.gc::gc-write32 in2 0)
                  (sys.gc::ios-es-ioctlv #x23 3 0 vec)
                  ;; Partial read of 4 bytes at EOF, then 0-byte EOF read.
                  (b47-set-vec vec 0 in0 4)
                  (b47-set-vec vec 1 out 16)
                  (let* ((rd1 (sys.gc::ios-es-ioctlv #x0A 1 1 vec))
                         (w1 (sys.gc::gc-read32 out))
                         (rd2 (sys.gc::ios-es-ioctlv #x0A 1 1 vec)))
                    (format t "es-cfd: ok ~D full ~X cl ~D/~X re ~D sk ~D/~X/~D/~D/~X/~X rd ~D/~X/~D~%"
                            ok full cl1 cl2 reopen
                            s-set s-ovr s-neg s-end s-bad s-und
                            rd1 w1 rd2))))))))))))

;; 4. /dev/es ES_GETTITLEDIR with explicit title ID and short-buffer guards
;;    on ES_GETTMDVIEWS (#x1A) and ES_GETDEVICE_CERT (#x1E).
;; UNVERIFIED against live IOS ES module.
(let ((vec #x10010000)
      (in0 #x10010100)
      (out #x10010300))
  (sys.gc::gc-write32 in0 #x00010001)
  (sys.gc::gc-write32 (+ in0 4) #x41424344)
  (b47-set-vec vec 0 in0 8)
  (b47-set-vec vec 1 out 30)
  (let* ((rc-dir (sys.gc::ios-es-ioctlv #x1D 1 1 vec))
         (dir (b47-read-cstr out 30)))
    (dotimes (i 20) (sys.gc::gc-write8 (+ out i) #xAA))
    (b47-set-vec vec 0 out 16)
    (let* ((rc-tv (sys.gc::ios-es-ioctlv #x1A 0 1 vec))
           (tv0 (sys.gc::gc-read32 out))
           (tv-guard (sys.gc::gc-read8 (+ out 16))))
      (dotimes (i 20) (sys.gc::gc-write8 (+ out i) #xBB))
      (b47-set-vec vec 0 out 16)
      (let* ((rc-cs (sys.gc::ios-es-ioctlv #x1E 0 1 vec))
             (cs0 (sys.gc::gc-read32 out))
             (cs-guard (sys.gc::gc-read8 (+ out 16))))
        (b47-set-vec vec 0 out 384)
        (let* ((rc-cf (sys.gc::ios-es-ioctlv #x1E 0 1 vec))
               (cf0 (sys.gc::gc-read32 out))
               (cf-r (sys.gc::gc-read8 (+ out #x104))))
          (format t "es-meta: dir ~D/~A tv ~D/~X/~X cert-s ~D/~X/~X cert-f ~D/~X/~X~%"
                  rc-dir dir rc-tv tv0 tv-guard rc-cs cs0 cs-guard rc-cf cf0 cf-r))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
