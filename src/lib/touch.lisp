;;;; touch.lisp - ultra-thin raw-presented mobile touch controller overlay (zero SDL, zero blending).
;;;; Single source of truth shared by every console kit presenter and the Lisp cross-bar frontend.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :lib)

;; 1-based control ids (0 = none):
;;  1 UP, 2 DOWN, 3 LEFT, 4 RIGHT, 5 A (Cross), 6 B (Circle), 7 X (Square),
;;  8 Y (Triangle), 9 L (L1), 10 R (R1), 11 SELECT, 12 MENU (Home), 13 START.
(defconstant touch-control-count 13)
(defconstant touch-menu-bit #x10000)

(declaim (type (simple-array u32 (14)) *touch-x* *touch-y* *touch-w* *touch-h*
               *touch-bit* *touch-key*)
         (type (simple-array u8 (91)) *touch-font*))

(defparameter *touch-x*
  (make-array 14 :element-type 'u32
              :initial-contents '(0  85  85  15 155 830 900 760 830  15 875 330 452 575)))
(defparameter *touch-y*
  (make-array 14 :element-type 'u32
              :initial-contents '(0 570 760 665 665 760 665 665 570 455 455 825 825 825)))
(defparameter *touch-w*
  (make-array 14 :element-type 'u32
              :initial-contents '(0  70  70  70  70  70  70  70  70 110 110  95  96  95)))
(defparameter *touch-h*
  (make-array 14 :element-type 'u32
              :initial-contents '(0  95  95  95  95  95  95  95  95  65  65  60  60  60)))
;; Abstract HID / host-pad-state button bits (matching src/lib/hosts.lisp and ainput.c).
(defparameter *touch-bit*
  (make-array 14 :element-type 'u32
              :initial-contents '(0 #x00010 #x00040 #x00080 #x00020
                                    #x04000 #x02000 #x08000 #x01000
                                    #x00400 #x00800 #x00001 #x10000 #x00008)))
;; USB HID keyboard usages for menu navigation (0 = gameplay-only / menu handled specially).
(defparameter *touch-key*
  (make-array 14 :element-type 'u32
              :initial-contents '(0 82 81 80 79 40 41 0 0 80 79 0 0 40)))
;; Self-contained 5x7 bitmap glyphs (bit 4 = leftmost pixel) for controls 1..13:
;; ^  v  <  >  A  B  X  Y  L  R  -  M  +
(defparameter *touch-font*
  (make-array 91 :element-type 'u8
              :initial-contents
              '(#x00 #x04 #x0A #x11 #x00 #x00 #x00    ; 1: ^
                #x00 #x00 #x11 #x0A #x04 #x00 #x00    ; 2: v
                #x00 #x02 #x04 #x08 #x04 #x02 #x00    ; 3: <
                #x00 #x08 #x04 #x02 #x04 #x08 #x00    ; 4: >
                #x04 #x0A #x11 #x1F #x11 #x11 #x11    ; 5: A
                #x1E #x11 #x11 #x1E #x11 #x11 #x1E    ; 6: B
                #x11 #x11 #x0A #x04 #x0A #x11 #x11    ; 7: X
                #x11 #x11 #x0A #x04 #x04 #x04 #x04    ; 8: Y
                #x10 #x10 #x10 #x10 #x10 #x10 #x1F    ; 9: L
                #x1E #x11 #x11 #x1E #x14 #x12 #x11    ; 10: R
                #x00 #x00 #x00 #x1F #x00 #x00 #x00    ; 11: -
                #x11 #x1B #x15 #x15 #x11 #x11 #x11    ; 12: M
                #x00 #x04 #x04 #x1F #x04 #x04 #x00))) ; 13: +

;; State layout in a 6-element u32 vector:
;;   0: mode (0 off, 1 auto on first touch, 2 always visible)
;;   1: visible (0 hidden, 1 drawn)
;;   2: buttons (current bitmask, bits 0..16)
;;   3: prev (previous frame's bitmask)
;;   4: pressed (rising edge bits = buttons & ~prev)
;;   5: active (current 1-based control id, or 0)
(defmacro make-touch-pad ()
  `(make-array 6 :element-type 'u32 :initial-element 0))

(defun tp-mode (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 0))

(defun tp-visible (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 1))

(defun tp-buttons (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 2))

(defun tp-prev (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 3))

(defun tp-pressed (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 4))

(defun tp-active (pad)
  (declare (type (simple-array u32 (6)) pad))
  (aref pad 5))

(defun touch-rect-x (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-x* id) 0))

(defun touch-rect-y (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-y* id) 0))

(defun touch-rect-w (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-w* id) 0))

(defun touch-rect-h (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-h* id) 0))

(defun touch-glyph-row (id row)
  (declare (type u32 id row))
  (if (and (>= id 1) (<= id touch-control-count) (< row 7))
      (aref *touch-font* (+ (* (- id 1) 7) row))
      0))

(defun touch-set-mode (pad mode)
  "Set overlay MODE (0 off, 1 auto, 2 forced on) and sync visibility."
  (declare (type (simple-array u32 (6)) pad) (type u32 mode))
  (setf (aref pad 0) mode
        (aref pad 1) (if (= mode 2) 1 0))
  (when (= mode 0)
    (setf (aref pad 2) 0 (aref pad 3) 0 (aref pad 4) 0 (aref pad 5) 0))
  mode)

(defun touch-button-bit (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-bit* id) 0))

(defun touch-button-key (id)
  (declare (type u32 id))
  (if (and (>= id 1) (<= id touch-control-count)) (aref *touch-key* id) 0))

(defun touch-hit (x y)
  "Hit-test logical viewport coordinates (0..1000, 0..1000) -> 1..13 or 0."
  (declare (type u32 x y))
  (dotimes (i touch-control-count 0)
    (let* ((id (+ i 1))
           (bx (aref *touch-x* id)) (by (aref *touch-y* id))
           (bw (aref *touch-w* id)) (bh (aref *touch-h* id)))
      (declare (type u32 id bx by bw bh))
      (when (and (>= x bx) (< x (+ bx bw)) (>= y by) (< y (+ by bh)))
        (return id)))))

(defun touch-update-kind (pad down kind x y)
  "Advance touch overlay state from pointer (DOWN 0/1, KIND 0=mouse 1=finger, logical X/Y in 0..1000) -> buttons bitmask.
   In auto mode (1), only a finger (KIND=1) brings the overlay up."
  (declare (type (simple-array u32 (6)) pad) (type u32 down kind x y))
  (let ((mode (aref pad 0)) (prev (aref pad 2)))
    (declare (type u32 mode prev))
    (when (= mode 0)
      (setf (aref pad 2) 0 (aref pad 3) prev (aref pad 4) 0 (aref pad 5) 0)
      (return-from touch-update-kind 0))
    (when (and (= mode 1) (= down 1) (= kind 1) (= 0 (aref pad 1)))
      (setf (aref pad 1) 1))
    (let* ((vis (aref pad 1))
           (id (if (and (= vis 1) (= down 1)) (touch-hit x y) 0))
           (bits (touch-button-bit id))
           (edge (logand bits (lognot prev))))
      (declare (type u32 vis id bits edge))
      (setf (aref pad 2) bits (aref pad 3) prev (aref pad 4) edge (aref pad 5) id)
      bits)))

(defun touch-update (pad down x y)
  "Advance touch overlay state from touch input (DOWN 0/1, logical X/Y in 0..1000) -> buttons bitmask."
  (declare (type (simple-array u32 (6)) pad) (type u32 down x y))
  (touch-update-kind pad down 1 x y))

(defun touch-pad-bits (pad)
  "Return host-pad-state compatible u64 (bit 32 connected + bits 0..15 buttons), or 0 when hidden."
  (declare (type (simple-array u32 (6)) pad))
  (if (= 0 (aref pad 1))
      0
      (logior (ash 1 32) (logand #xFFFF (aref pad 2)))))

;;; ---- Shared kit touch controller overlay (every console kit + presenter) --------------

(declaim (type (simple-array u32 (6)) *kit-touch*)
         (type u32 *kit-touch-mask*)
         (type s32 *kit-touch-lx* *kit-touch-ly*))
(defparameter *kit-touch* (make-touch-pad))
(defparameter *kit-touch-mask* 0 "Bitmask of all currently held 1-based control ids (multi-touch).")
(defparameter *kit-touch-lx* 0 "Virtual left analog stick X (-32768..32767) from left touch pad zone.")
(defparameter *kit-touch-ly* 0 "Virtual left analog stick Y (-32768..32767) from left touch pad zone.")

(defun kit-touch-set-mode (mode)
  "Set the shared kit touch overlay mode (0 off, 1 auto on first touch, 2 forced on)."
  (declare (type u32 mode))
  (when (= mode 0)
    (setq *kit-touch-mask* 0 *kit-touch-lx* 0 *kit-touch-ly* 0))
  (touch-set-mode *kit-touch* mode))

(defun kit-touch-mode ()
  (tp-mode *kit-touch*))

(defun kit-touch-visible-p ()
  (tp-visible *kit-touch*))

(defun kit-touch-active ()
  (tp-active *kit-touch*))

(defun kit-touch-active-mask ()
  "Bitmask of currently held 1-based control ids (bit id set when control id is active)."
  *kit-touch-mask*)

(defun kit-touch-axis (axis)
  "Virtual left analog stick axis (0 = LX, 1 = LY, -32768..32767), or 0 when hidden/idle."
  (declare (type u32 axis))
  (if (= 0 (aref *kit-touch* 1))
      0
      (cond ((= axis 0) *kit-touch-lx*)
            ((= axis 1) *kit-touch-ly*)
            (t 0))))

(defun touch-dpad-zone-p (tx ty)
  "1 when logical (TX, TY) lies inside the left D-pad / virtual analog stick zone (x 15..225, y 570..855)."
  (declare (type u32 tx ty))
  (if (and (>= tx 15) (< tx 225) (>= ty 570) (< ty 855)) 1 0))

(defun touch-axis-clamp (v)
  (declare (type s32 v))
  (cond ((< v -32768) -32768)
        ((> v 32767) 32767)
        (t v)))

(defun touch-update-stick (tx ty)
  "Set virtual left analog stick (*KIT-TOUCH-LX*, *KIT-TOUCH-LY*) from logical (TX, TY) in D-pad zone."
  (declare (type u32 tx ty))
  (let* ((dx (- (the s32 tx) 120))
         (dy (- (the s32 ty) 712)))
    (declare (type s32 dx dy))
    (setq *kit-touch-lx* (touch-axis-clamp (truncate (* dx 32767) 70))
          *kit-touch-ly* (touch-axis-clamp (truncate (* dy 32767) 95))))
  nil)

(defun kit-touch-step (down x y)
  "Advance the shared kit touch overlay from logical pointer coordinates -> buttons bitmask."
  (declare (type u32 down x y))
  (let ((bits (touch-update *kit-touch* down x y)))
    (declare (type u32 bits))
    (let ((id (aref *kit-touch* 5)))
      (declare (type u32 id))
      (setq *kit-touch-mask* (if (> id 0) (ash 1 id) 0)
            *kit-touch-lx* 0 *kit-touch-ly* 0)
      (when (and (= 1 (aref *kit-touch* 1)) (= down 1) (= (touch-dpad-zone-p x y) 1))
        (touch-update-stick x y)))
    bits))

(defun kit-touch-poll ()
  "Sample HOST-POINTER 0 and multi-touch slots 2..4 into *KIT-TOUCH* when enabled (instant no-op when mode is 0)."
  (let ((mode (aref *kit-touch* 0)) (prev (aref *kit-touch* 2)))
    (declare (type u32 mode prev))
    (when (= mode 0)
      (setq *kit-touch-mask* 0 *kit-touch-lx* 0 *kit-touch-ly* 0)
      (return-from kit-touch-poll 0))
    (let ((bits 0) (mask 0) (last-id 0) (any-down 0) (stick-set 0))
      (declare (type u32 bits mask last-id any-down stick-set))
      (setq *kit-touch-lx* 0 *kit-touch-ly* 0)
      (dotimes (slot 4)
        (let* ((panel (if (= slot 0) 0 (+ slot 1)))
               (ptr (host-pointer panel))
               (down (ldb (byte 1 32) ptr))
               (kind (ldb (byte 1 33) ptr)))
          (declare (type u32 panel down kind) (type u64 ptr))
          (when (= down 1)
            (setq any-down 1)
            (when (and (= mode 1) (= kind 1) (= 0 (aref *kit-touch* 1)))
              (setf (aref *kit-touch* 1) 1))
            (when (= 1 (aref *kit-touch* 1))
              (let* ((tx (ash (* 1000 (ldb (byte 16 16) ptr)) -16))
                     (ty (ash (* 1000 (ldb (byte 16 0) ptr)) -16))
                     (id (touch-hit tx ty)))
                (declare (type u32 tx ty id))
                (when (> id 0)
                  (setq bits (logior bits (touch-button-bit id))
                        mask (logior mask (ash 1 id))
                        last-id id))
                (when (and (= stick-set 0) (= (touch-dpad-zone-p tx ty) 1))
                  (touch-update-stick tx ty)
                  (setq stick-set 1)
                  ;; Diagonal touch in D-pad zone also sets digital directions and highlights them
                  (when (= id 0)
                    (when (< *kit-touch-ly* -12000)
                      (setq bits (logior bits (touch-button-bit 1)) mask (logior mask (ash 1 1)) last-id 1))
                    (when (> *kit-touch-ly* 12000)
                      (setq bits (logior bits (touch-button-bit 2)) mask (logior mask (ash 1 2)) last-id 2))
                    (when (< *kit-touch-lx* -12000)
                      (setq bits (logior bits (touch-button-bit 3)) mask (logior mask (ash 1 3)) last-id 3))
                    (when (> *kit-touch-lx* 12000)
                      (setq bits (logior bits (touch-button-bit 4)) mask (logior mask (ash 1 4)) last-id 4)))))))))
      (when (= any-down 0)
        (setq bits 0 mask 0 last-id 0))
      (let ((edge (logand bits (lognot prev))))
        (declare (type u32 edge))
        (setf (aref *kit-touch* 2) bits (aref *kit-touch* 3) prev (aref *kit-touch* 4) edge (aref *kit-touch* 5) last-id)
        (setq *kit-touch-mask* mask)
        bits))))

(defun kit-touch-pad-bits ()
  "Virtual touch pad bits for slot 0 (0 when overlay is hidden)."
  (if (= 0 (aref *kit-touch* 1))
      0
      (logior (ash 1 32) (logand #xFFFF (aref *kit-touch* 2)))))

(defun kit-pad-state (port)
  "Pad PORT state with the shared kit touch overlay OR'd into port 0 when active."
  (declare (type u32 port))
  (let ((hw (host-pad-state port)))
    (declare (type u64 hw))
    (if (and (= port 0) (= 1 (aref *kit-touch* 1)))
        (logior hw (kit-touch-pad-bits))
        hw)))

;;; ---- Raw RGBA overlay compositors (hollow 1-2 px outlines, zero blending) -------------

(defun touch-stripe-640 (frame x y width height color)
  (declare (type u32 frame x y width height color))
  (let ((pair (logior color (ash color 32))))
    (declare (type u64 pair))
    (dotimes (j height)
      (let ((p (+ frame (* 2560 (+ y j)) (* 8 x))))
        (dotimes (i width) (mem-write 64 (+ p (* i 8)) pair :le))))))

(defun touch-draw-rgba (pad frame)
  "Composite thin hollow geometric controller outlines onto 640x360 RGBA FRAME when visible."
  (declare (type (simple-array u32 (6)) pad) (type u32 frame))
  (when (= 0 (aref pad 1)) (return-from touch-draw-rgba 0))
  (let ((active (aref pad 5)))
    (declare (type u32 active))
    (dotimes (i touch-control-count)
      (let* ((id (+ i 1))
             (dx (floor (* 320 (aref *touch-x* id)) 1000))
             (dy (floor (* 360 (aref *touch-y* id)) 1000))
             (dw (max 7 (floor (* 320 (aref *touch-w* id)) 1000)))
             (dh (max 18 (floor (* 360 (aref *touch-h* id)) 1000)))
             (hot (= id active))
             (col (if hot #xffded954 #xffaa8855)))
        (declare (type u32 id dx dy dw dh col))
        (touch-stripe-640 frame dx dy dw 2 col)
        (touch-stripe-640 frame dx (+ dy (- dh 2)) dw 2 col)
        (touch-stripe-640 frame dx dy 1 dh col)
        (touch-stripe-640 frame (+ dx (- dw 1)) dy 1 dh col)
        (when hot
          (touch-stripe-640 frame (+ dx 1) (+ dy 2) (- dw 2) 1 col)
          (touch-stripe-640 frame (+ dx 1) (+ dy (- dh 3)) (- dw 2) 1 col))
        (let ((gx (+ dx (ash (- dw 5) -1)))
              (gy (+ dy (ash (- dh 14) -1)))
              (gcol (if hot #xfff8faf4 #xffeedfc9)))
          (declare (type u32 gx gy gcol))
          (dotimes (j 7)
            (let ((bits (touch-glyph-row id j)))
              (dotimes (k 5)
                (when (logbitp (- 4 k) bits)
                  (touch-stripe-640 frame (+ gx k) (+ gy (* j 2)) 1 2 gcol)))))))))
  1)

(defun touch-rgba-hline (frame stride x y len color)
  (declare (type u32 frame stride x y len color))
  (let ((row (+ frame (* stride y) (* x 4))))
    (declare (type u32 row))
    (dotimes (i len) (mem-write 32 (+ row (* i 4)) color :le))))

(defun touch-rgba-vline (frame stride x y len color)
  (declare (type u32 frame stride x y len color))
  (let ((col-off (* x 4)))
    (declare (type u32 col-off))
    (dotimes (j len)
      (mem-write 32 (+ frame (* stride (+ y j)) col-off) color :le))))

(defun touch-draw-rgba-sized (pad frame width height)
  "Composite thin hollow controller outlines onto an arbitrary WIDTH x HEIGHT RGBA FRAME."
  (declare (type (simple-array u32 (6)) pad) (type u32 frame width height))
  (when (or (= 0 (aref pad 1)) (< width 64) (< height 64))
    (return-from touch-draw-rgba-sized 0))
  (let ((stride (* width 4)) (active (aref pad 5)))
    (declare (type u32 stride active))
    (dotimes (i touch-control-count)
      (let* ((id (+ i 1))
             (rx (floor (* width (aref *touch-x* id)) 1000))
             (ry (floor (* height (aref *touch-y* id)) 1000))
             (rw (max 8 (floor (* width (aref *touch-w* id)) 1000)))
             (rh (max 10 (floor (* height (aref *touch-h* id)) 1000)))
             (hot (= id active))
             (col (if hot #xffded954 #xffaa8855)))
        (declare (type u32 id rx ry rw rh col))
        (when (and (< (+ rx rw) width) (< (+ ry rh) height))
          (touch-rgba-hline frame stride rx ry rw col)
          (touch-rgba-hline frame stride rx (+ ry 1) rw col)
          (touch-rgba-hline frame stride rx (+ ry (- rh 2)) rw col)
          (touch-rgba-hline frame stride rx (+ ry (- rh 1)) rw col)
          (touch-rgba-vline frame stride rx ry rh col)
          (touch-rgba-vline frame stride (+ rx 1) ry rh col)
          (touch-rgba-vline frame stride (+ rx (- rw 2)) ry rh col)
          (touch-rgba-vline frame stride (+ rx (- rw 1)) ry rh col)
          (let ((gx (+ rx (ash (- rw 5) -1)))
                (gy (+ ry (ash (- rh 7) -1)))
                (gcol (if hot #xfff8faf4 #xffeedfc9)))
            (declare (type u32 gx gy gcol))
            (dotimes (j 7)
              (let ((bits (touch-glyph-row id j)))
                (dotimes (k 5)
                  (when (logbitp (- 4 k) bits)
                    (mem-write 32 (+ frame (* stride (+ gy j)) (* (+ gx k) 4)) gcol :le))))))))))
  1)

(defmacro touch-overlay-put (width height (idx col) &body put-pixel)
  "Composite *KIT-TOUCH* hollow outlines onto a presenter picture of WIDTH x HEIGHT pixels
   by calling PUT-PIXEL with flat pixel index IDX and #xAABBGGRR color COL (no-op when hidden)."
  (let ((w (gensym "W")) (h (gensym "H")) (act (gensym "ACT")) (amask (gensym "AMASK")) (i (gensym "I"))
        (id (gensym "ID")) (rx (gensym "RX")) (ry (gensym "RY")) (rw (gensym "RW"))
        (rh (gensym "RH")) (hot (gensym "HOT")) (c (gensym "C")) (gc (gensym "GC"))
        (gx (gensym "GX")) (gy (gensym "GY")) (px (gensym "PX")) (py (gensym "PY"))
        (bits (gensym "BITS")) (k (gensym "K")) (j (gensym "J")))
    `(when (= 1 (kit-touch-visible-p))
       (let ((,w ,width) (,h ,height) (,act (kit-touch-active)) (,amask (kit-touch-active-mask)))
         (declare (type u32 ,w ,h ,act ,amask))
         (when (and (>= ,w 64) (>= ,h 64))
           (dotimes (,i touch-control-count)
             (let* ((,id (+ ,i 1))
                    (,rx (floor (* ,w (touch-rect-x ,id)) 1000))
                    (,ry (floor (* ,h (touch-rect-y ,id)) 1000))
                    (,rw (max 8 (floor (* ,w (touch-rect-w ,id)) 1000)))
                    (,rh (max 10 (floor (* ,h (touch-rect-h ,id)) 1000)))
                    (,hot (if (/= ,amask 0) (logbitp ,id ,amask) (= ,id ,act)))
                    (,c (if ,hot #xffded954 #xffaa8855)))
               (declare (type u32 ,id ,rx ,ry ,rw ,rh ,c))
               (when (and (< (+ ,rx ,rw) ,w) (< (+ ,ry ,rh) ,h))
                 ;; Top and bottom 1px edges (2px when active)
                 (dotimes (,px ,rw)
                   (let ((,col ,c))
                     (declare (type u32 ,col))
                     (let ((,idx (+ (* ,ry ,w) (+ ,rx ,px))))
                       (declare (type u32 ,idx)) ,@put-pixel)
                     (let ((,idx (+ (* (+ ,ry (- ,rh 1)) ,w) (+ ,rx ,px))))
                       (declare (type u32 ,idx)) ,@put-pixel)
                     (when ,hot
                       (let ((,idx (+ (* (+ ,ry 1) ,w) (+ ,rx ,px))))
                         (declare (type u32 ,idx)) ,@put-pixel)
                       (let ((,idx (+ (* (+ ,ry (- ,rh 2)) ,w) (+ ,rx ,px))))
                         (declare (type u32 ,idx)) ,@put-pixel))))
                 ;; Left and right 1px edges (2px when active)
                 (dotimes (,py ,rh)
                   (let ((,col ,c))
                     (declare (type u32 ,col))
                     (let ((,idx (+ (* (+ ,ry ,py) ,w) ,rx)))
                       (declare (type u32 ,idx)) ,@put-pixel)
                     (let ((,idx (+ (* (+ ,ry ,py) ,w) (+ ,rx (- ,rw 1)))))
                       (declare (type u32 ,idx)) ,@put-pixel)
                     (when ,hot
                       (let ((,idx (+ (* (+ ,ry ,py) ,w) (+ ,rx 1))))
                         (declare (type u32 ,idx)) ,@put-pixel)
                       (let ((,idx (+ (* (+ ,ry ,py) ,w) (+ ,rx (- ,rw 2)))))
                         (declare (type u32 ,idx)) ,@put-pixel))))
                 ;; Centered 5x7 glyph
                 (let ((,gx (+ ,rx (ash (- ,rw 5) -1)))
                       (,gy (+ ,ry (ash (- ,rh 7) -1)))
                       (,gc (if ,hot #xfff8faf4 #xffeedfc9)))
                   (declare (type u32 ,gx ,gy ,gc))
                   (dotimes (,j 7)
                     (let ((,bits (touch-glyph-row ,id ,j)))
                       (dotimes (,k 5)
                         (when (logbitp (- 4 ,k) ,bits)
                           (let ((,idx (+ (* (+ ,gy ,j) ,w) (+ ,gx ,k)))
                                 (,col ,gc))
                             (declare (type u32 ,idx ,col))
                             ,@put-pixel))))))))))))))
