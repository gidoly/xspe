;;;; dc_win.lisp - Tegra DC multi-window A-D scanout and direct window alias tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defparameter *dcw-fails* 0)

(defun dcw-check (label got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~] ~A~:[ (got ~S, want ~S)~;~2*~]~%" ok label ok got want)
    (unless ok (incf *dcw-fails*))))

(defconstant +all+ #xFFFFFFFF)

(defun dcw-fnv1a (bytes)
  (let ((h #x811C9DC5))
    (dolist (b bytes h) (setq h (logand #xFFFFFFFF (* (logxor h b) #x01000193))))))

(defun test-dc-windows ()
  (host-wmem-reserve 39)
  (let ((d (make-tegra-dc)) (m (make-tegra-mc)) (pix-b nil))
    (tmc-reset m)
    (tdc-reset d)
    ;; 2x2 B8G8R8A8 surface for Window B at 8004_0000h
    (dotimes (y 2)
      (dotimes (x 2)
        (let ((r (+ 10 (* 20 x))) (g (+ 30 (* 40 y))) (b (+ 50 x y)))
          (dev-dma-write32 (+ #x80040000 (* 8 y) (* 4 x)) (logior (ash #xFF 24) (ash r 16) (ash g 8) b))
          (setq pix-b (append pix-b (list r g b #xFF))))))
    ;; 1. Configure Window B only (Window A disabled)
    (tdc-write d (* 4 #x42) #x20 +all+)                     ; HEADER -> Window B
    (tdc-write d (* 4 #x703) #x0C +all+)                    ; B8G8R8A8
    (tdc-write d (* 4 #x705) (logior (ash 2 16) 2) +all+)   ; 2x2
    (tdc-write d (* 4 #x70A) 8 +all+)
    (tdc-write d (* 4 #x800) #x80040000 +all+)
    (tdc-write d (* 4 #x700) (ash 1 30) +all+)              ; WIN_ENABLE
    (tdc-write d (* 4 #x41) (ash 1 2) +all+)                ; WIN_B_ACT_REQ
    (tdc-write d (* 4 #x32) (ash 1 5) +all+)                ; C_DISPLAY
    (dcw-check "dc window B scans out when A is disabled"
               (list (fb-shown-p d) (fb-addr d) (fb-width d) (fb-height d) (fb-format d) (tdc-hash d m))
               (list t #x80040000 2 2 +fb-argb8888+ (dcw-fnv1a pix-b)))
    ;; 2. Enable Window A (different address/size) -> A takes priority over B
    (tdc-write d (* 4 #x42) #x10 +all+)
    (tdc-write d (* 4 #x703) #x0D +all+)                    ; R8G8B8A8
    (tdc-write d (* 4 #x705) (logior (ash 4 16) 4) +all+)
    (tdc-write d (* 4 #x70A) 16 +all+)
    (tdc-write d (* 4 #x800) #x80042000 +all+)
    (tdc-write d (* 4 #x700) (ash 1 30) +all+)
    (tdc-write d (* 4 #x41) (ash 1 1) +all+)                ; WIN_A_ACT_REQ
    (dcw-check "dc window A takes priority over enabled B"
               (list (fb-shown-p d) (fb-addr d) (fb-width d) (fb-height d) (fb-format d))
               (list t #x80042000 4 4 +fb-abgr8888+))
    ;; 3. Disable A and B, configure Window C via direct window alias (#xE00..#xFFF)
    (tdc-write d (* 4 #x700) 0 +all+)
    (tdc-write d (* 4 #x42) #x20 +all+)
    (tdc-write d (* 4 #x700) 0 +all+)
    (tdc-write d (* 4 #xF83) #x06 +all+)                    ; C depth = B5G6R5
    (tdc-write d (* 4 #xF85) (logior (ash 3 16) 5) +all+)   ; C size = 5x3
    (tdc-write d (* 4 #xF8A) 10 +all+)                      ; C stride
    (tdc-write d (* 4 #xFC0) #x80044000 +all+)               ; C base addr
    (tdc-write d (* 4 #xF80) (ash 1 30) +all+)              ; C WIN_ENABLE
    (tdc-write d (* 4 #x41) #x0E +all+)                     ; ACT A+B+C
    (dcw-check "dc window C via direct alias scans out when A and B are off"
               (list (fb-shown-p d) (fb-addr d) (fb-width d) (fb-height d) (fb-format d))
               (list t #x80044000 5 3 +fb-rgb565+))
    ;; 4. Disable Window C -> scanout turns off
    (tdc-write d (* 4 #xF80) 0 +all+)
    (tdc-write d (* 4 #x41) (ash 1 3) +all+)                ; WIN_C_ACT_REQ
    (dcw-check "dc scanout disables when all windows disabled"
               (fb-shown-p d) nil)
    ;; 5. GENERAL_INCR_SYNCPT VPULSE3 (6) queues alongside FRAME_DONE (5) / FRAME_START (7)
    (let ((r6 (tdc-general-syncpt d (logior (ash 6 8) 12)))
          (r5 (tdc-general-syncpt d (logior (ash 5 8) 13)))
          (r7 (tdc-general-syncpt d (logior (ash 7 8) 14)))
          (q0 (tdc-frame-syncpt d 0))
          (q1 (tdc-frame-syncpt d 1))
          (q2 (tdc-frame-syncpt d 2))
          (n-before (tdc-spt-n d)))
      (tdc-frame-syncpt-done d)
      (dcw-check "dc GENERAL_INCR_SYNCPT VPULSE3/FRAME_DONE/FRAME_START enqueue and drain"
                 (list r6 r5 r7 n-before q0 q1 q2 (tdc-spt-n d))
                 (list +dc-no-syncpt+ +dc-no-syncpt+ +dc-no-syncpt+ 3 12 13 14 0)))
    ;; 6. Unknown condition 8 still refused
    (let ((r8 (tdc-general-syncpt d (logior (ash 8 8) 3))))
      (dcw-check "dc GENERAL_INCR_SYNCPT unknown condition 8 refused"
                 (list r8 (/= (dev-refused d) 0))
                 (list +dc-no-syncpt+ t)))))

(test-dc-windows)
(format t "~:[FAIL~;PASS~]~%" (= *dcw-fails* 0))
