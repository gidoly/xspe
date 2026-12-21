;;;; car_pll.lisp - tests of T210 CAR (6000_6000h) PLL lock bits and RST/CLK SET/CLR mirrors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check-bank (label base-off set-off clr-off init set-bits clr-bits)
  (let ((after-set (logior init set-bits))
        (after-clr (logand (logior init set-bits) (logand (lognot clr-bits) +all+))))
    (w32 (+ +car+ base-off) init)
    (w32 (+ +car+ set-off) set-bits)
    (w32 (+ +car+ clr-off) clr-bits)
    (check label
           (list (r32 (+ +car+ base-off))
                 (r32 (+ +car+ set-off))
                 (r32 (+ +car+ clr-off)))
           (list after-clr after-clr after-clr))
    ;; Verify SET did not clobber init before CLR
    (w32 (+ +car+ base-off) init)
    (w32 (+ +car+ set-off) set-bits)
    (unless (= (r32 (+ +car+ base-off)) after-set)
      (error "FAIL ~A SET: got #x~X, want #x~X" label (r32 (+ +car+ base-off)) after-set))))

(defun check-pll-lock (label base-off)
  (w32 (+ +car+ base-off) 0)
  (let ((off-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
    (w32 (+ +car+ base-off) (ash 1 30))
    (let ((on-en (ldb (byte 1 30) (r32 (+ +car+ base-off))))
          (on-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
      (w32 (+ +car+ base-off) 0)
      (let ((reoff-lock (ldb (byte 1 27) (r32 (+ +car+ base-off)))))
        (check label (list off-lock on-en on-lock reoff-lock) '(0 1 1 0))))))

(defun test-rst-devices ()
  (soc-reset)
  (check-bank "CAR RST_DEVICES_L SET/CLR mirror" #x004 #x300 #x304 #x00000001 #x00000006 #x00000002)
  (check-bank "CAR RST_DEVICES_H SET/CLR mirror" #x008 #x308 #x30C #x00000010 #x00000060 #x00000020)
  (check-bank "CAR RST_DEVICES_U SET/CLR mirror" #x00C #x310 #x314 #x00000100 #x00000600 #x00000200)
  (check-bank "CAR RST_DEVICES_V SET/CLR mirror" #x358 #x430 #x434 #x00001000 #x00006000 #x00002000)
  (check-bank "CAR RST_DEVICES_W SET/CLR mirror" #x35C #x438 #x43C #x00010000 #x00060000 #x00020000)
  (check-bank "CAR RST_DEVICES_X SET/CLR mirror" #x28C #x290 #x294 #x00100000 #x00600000 #x00200000)
  (check-bank "CAR RST_DEVICES_Y SET/CLR mirror" #x2A4 #x2A8 #x2AC #x01000000 #x06000000 #x02000000)
  (check "CAR RST_DEVICES unmapped count is 0" *soc-unmapped* 0))

(defun test-clk-out-enb ()
  (soc-reset)
  (check-bank "CAR CLK_OUT_ENB_L SET/CLR mirror" #x010 #x320 #x324 #x00000005 #x00000010 #x00000004)
  (check-bank "CAR CLK_OUT_ENB_H SET/CLR mirror" #x014 #x328 #x32C #x00000050 #x00000100 #x00000040)
  (check-bank "CAR CLK_OUT_ENB_U SET/CLR mirror" #x018 #x330 #x334 #x00000500 #x00001000 #x00000400)
  (check-bank "CAR CLK_OUT_ENB_V SET/CLR mirror" #x360 #x440 #x444 #x00005000 #x00010000 #x00004000)
  (check-bank "CAR CLK_OUT_ENB_W SET/CLR mirror" #x364 #x448 #x44C #x00050000 #x00100000 #x00040000)
  (check-bank "CAR CLK_OUT_ENB_X SET/CLR mirror" #x280 #x284 #x288 #x00500000 #x01000000 #x00400000)
  (check-bank "CAR CLK_OUT_ENB_Y SET/CLR mirror" #x298 #x29C #x2A0 #x05000000 #x10000000 #x04000000)
  (check "CAR CLK_OUT_ENB unmapped count is 0" *soc-unmapped* 0))

(defun test-pll-locks ()
  (soc-reset)
  ;; Boot ROM leaves PLLU_BASE (#xC0) enabled so LOCK bit 27 is already asserted at reset
  (check "CAR PLLU_BASE reset state has ENABLE and LOCK"
         (list (ldb (byte 1 30) (r32 (+ +car+ #xC0)))
               (ldb (byte 1 27) (r32 (+ +car+ #xC0))))
         '(1 1))
  (check-pll-lock "CAR PLLC_BASE LOCK follows ENABLE" #x80)
  (check-pll-lock "CAR PLLM_BASE LOCK follows ENABLE" #x90)
  (check-pll-lock "CAR PLLP_BASE LOCK follows ENABLE" #xA0)
  (check-pll-lock "CAR PLLD_BASE LOCK follows ENABLE" #xD0)
  (check-pll-lock "CAR PLLU_BASE LOCK follows ENABLE" #xC0)
  (check-pll-lock "CAR PLLX_BASE LOCK follows ENABLE" #xE0)
  ;; PLLE_BASE (#xE8) drives PLLE_MISC (#xEC) bit 11 (PLLE_LOCK)
  (w32 (+ +car+ #xE8) 0)
  (let ((off (ldb (byte 1 11) (r32 (+ +car+ #xEC)))))
    (w32 (+ +car+ #xE8) (ash 1 30))
    (let ((on (ldb (byte 1 11) (r32 (+ +car+ #xEC)))))
      (w32 (+ +car+ #xE8) 0)
      (check "CAR PLLE_MISC LOCK follows PLLE_BASE ENABLE"
             (list off on (ldb (byte 1 11) (r32 (+ +car+ #xEC))))
             '(0 1 0))))
  (check "CAR PLL lock unmapped count is 0" *soc-unmapped* 0))

(test-rst-devices)
(test-clk-out-enb)
(test-pll-locks)
(format t "nx_car_pll: all passed~%")
