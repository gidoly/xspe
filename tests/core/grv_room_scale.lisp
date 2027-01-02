;;;; grv_room_scale.lisp - verify 128k GRV node pool, 32k region scaling, and 3-region window ops (non-LV2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun grv-room-check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun main ()
  (grv-room-check "+grv-nodes+" +grv-nodes+ 131072)
  (grv-room-check "+grv-args+" +grv-args+ 393216)
  (grv-room-check "+grv-table+" +grv-table+ 262144)
  (grv-room-check "+grv-regions+" +grv-regions+ 32768)
  (grv-room-check "+grv-roots+" +grv-roots+ 8192)

  ;; 1. Build a graph exceeding the previous 65,536-node cap (>70,000 distinct live nodes).
  (grv-reset)
  (let ((acc (grv "param" :imm 0)))
    (declare (type u32 acc))
    (dotimes (i 36000)
      (setq acc (grv "add" acc (grv "const" :imm (+ i 1)))))
    (grv-root acc)
    (grv-room-check "70k nodes not full" *grv-full* 0)
    (grv-room-check "node count > 65536" (> *grv-n* 65536) t)
    (grv-dead)
    (grv-room-check "grv-p-outs ok at >65k nodes" (grv-p-outs 1 1 1) 0))

  ;; 2. Open/close >8,192 regions (exceeding the previous 8,192-region cap).
  (grv-reset)
  (let ((p (grv "ne" (grv "param" :imm 0) (grv "const" :imm 0)))
        (v (grv "param" :imm 1)))
    (declare (type u32 p v))
    (dotimes (i 4500)
      (let ((rt (grv-region-open)))
        (grv-stage 0 (grv "add" v (grv "const" :imm (+ i 1))))
        (grv-region-close rt 1)
        (let ((re (grv-region-open)))
          (grv-stage 0 v)
          (grv-region-close re 1)
          (let ((g (grv-gamma p rt re)))
            (setq v (grv-out g 0 +grv-u32+))))))
    (grv-root v)
    (grv-room-check "9000 regions not full" *grv-full* 0)
    (grv-room-check "region count > 8192" (> *grv-nregions* 8192) t)
    (grv-dead)
    (grv-room-check "grv-p-outs ok at >8192 regions" (grv-p-outs 1 1 1) 0))

  ;; 3. 2,000 unrolled 32-bit global window stores (500 x 128-bit): 3 regions/store, fits cleanly without *grv-full*.
  (grv-reset)
  (let ((st (grv "state0" :imm 1))
        (lo (grv "param" :imm 0))
        (hi (grv "param" :imm 1))
        (val (grv "param" :imm 2)))
    (declare (type u32 st lo hi val))
    (dotimes (i 2000)
      (setq st (grvxl-window-store64 st 0 lo hi (grv "const" :imm (* i 4)) val 32)))
    (grv-root st)
    (grv-room-check "2000 window stores not full" *grv-full* 0)
    (grv-room-check "3 regions per window store" (<= *grv-nregions* 6005) t)
    (grv-dead)
    (grv-room-check "grv-p-outs ok at 2000 window stores" (grv-p-outs 1 1 1) 0))

  (format t "grv_room_scale ok~%"))

(main)
