;;;; Pure presenter limits, checked against synthetic device budgets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun check-dx (tier gib upload images frames stage wb ssbo cb pool entries pso srv cbv)
  (let ((small (= gib 2)))
    (unless (and (= upload (ash (if small 64 512) 20))
                 (= images (if small 1024 2048)) (= frames 2)
                 (= stage (ash (if small 16 128) 20)) (= (mod stage (* frames 512)) 0)
                 (= wb (ash (if small 16 32) 20)) (= ssbo stage)
                 (>= ssbo 20) (= (mod ssbo 8) 0)
                 (= cb (ash (if small 512 4096) 10)) (= (mod cb 256) 0)
                 (= pool (ash (if small 128 1024) 20)) (= entries (if small 64 512))
                 (= pso (ash (if small 8 64) 20))
                 (= srv (* (if small 8192 65536) (if (= tier 1) 1 2)))
                 (= cbv (* (if small 8192 65536) (if (= tier 3) 2 1))))
      (error "DX12 limits for tier ~D and ~D GiB" tier gib))))

(defun check-samplers (count frames)
  (unless (and (<= count 2048) (> count (- 2048 (* frames 20))) (= (mod (- count 256) (* frames 20)) 0))
    (error "incomplete sampler table in ~D descriptors" count)))

(defun check-mtl (gib max-mib upload images frames)
  (unless (and (<= upload (ash max-mib 20))
               (= upload (ash (cond ((= max-mib 9) 8) ((= gib 4) 16) (t 128)) 20))
               (= images (if (= gib 4) 1024 2048))
               (= frames (cond ((= max-mib 9) 1) ((= gib 4) 2) (t 3))))
    (error "Metal limits for ~D GiB and ~D MiB buffers" gib max-mib)))
