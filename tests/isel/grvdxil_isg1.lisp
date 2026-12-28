;;;; grvdxil_isg1.lisp - regression test for DXIL VS ISG1 live-mask filtering and :dxil-float-*any relax-ffma.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun gd-isg1-assert (cond msg)
  (unless cond (error "grvdxil_isg1: ~A" msg)))

(defun gd-isg1-setup (stage)
  (isa.dxil:dxil-setup-gfx-sigs-iface *gd-m* *gd-iface* stage *gd-in-attr-types* *gd-out-rt-types*
                                      *gd-in-mask* *gd-in-sig* *gd-in-sig-i32* *gd-out-sig* *gd-out-sig-i32*))

;; (a) dxil-setup-gfx-sigs-iface omits unused VS inputs (*gd-in-mask* == 0) and preserves live read masks.
(let ((m *gd-m*)
      (f *gd-iface*))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-vs+)
  (dotimes (i 32)
    (setf (aref *gd-in-mask* i) 0
          (aref *gd-out-mask* i) 0))
  (shade-iface-reset f (gfx-code shade-stage vertex))
  (shade-iface-input f 0 (gfx-code shade-slot attribute) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot attribute) 1 0)
  (shade-iface-input f 2 (gfx-code shade-slot attribute) 2 0)
  (shade-iface-output f 0 (gfx-code shade-slot position) 0)
  (setf (aref *gd-in-mask* 0) #x03
        (aref *gd-in-mask* 1) 0
        (aref *gd-in-mask* 2) #x01
        (aref *gd-out-mask* 0) #x0F)
  (gd-isg1-setup isa.dxil:+dxil-stage-vs+)
  (gd-isg1-assert (= (isa.dxil::dxm-sig-in-n m) 2)
                  (format nil "expected 2 ISG1 elements, got ~D" (isa.dxil::dxm-sig-in-n m)))
  (gd-isg1-assert (and (= (aref *gd-in-sig* 0) 0)
                       (= (aref *gd-in-sig* 1) +gd-unset+)
                       (= (aref *gd-in-sig* 2) 1))
                  "unexpected *gd-in-sig* slot mapping")
  (gd-isg1-assert (and (= (aref (isa.dxil::dxm-sig-in-idx m) 0) 0)
                       (= (aref (isa.dxil::dxm-sig-in-mask m) 0) #x0F)
                       (= (aref (isa.dxil::dxm-sig-in-rw m) 0) #x03))
                  "ISG1 elem 0 mismatch")
  (gd-isg1-assert (and (= (aref (isa.dxil::dxm-sig-in-idx m) 1) 2)
                       (= (aref (isa.dxil::dxm-sig-in-mask m) 1) #x0F)
                       (= (aref (isa.dxil::dxm-sig-in-rw m) 1) #x01))
                  "ISG1 elem 1 mismatch")
  (format t "vs isg1: n=~D elem0=(~D #x~2,'0X #x~2,'0X) elem1=(~D #x~2,'0X #x~2,'0X)~%"
          (isa.dxil::dxm-sig-in-n m)
          (aref (isa.dxil::dxm-sig-in-idx m) 0)
          (aref (isa.dxil::dxm-sig-in-mask m) 0)
          (aref (isa.dxil::dxm-sig-in-rw m) 0)
          (aref (isa.dxil::dxm-sig-in-idx m) 1)
          (aref (isa.dxil::dxm-sig-in-mask m) 1)
          (aref (isa.dxil::dxm-sig-in-rw m) 1)))

;; (b) :dxil-float-any / :dxil-float-flush-any match :spv-float-*any with relax-ffma enabled.
(dolist (pair '((:dxil-float-any . :spv-float-any)
                (:dxil-float-flush-any . :spv-float-flush-any)))
  (let* ((dh (grvxl-resolve-host (car pair)))
         (sh (grvxl-resolve-host (cdr pair)))
         (host (isel-host dh))
         (fenv (getf host :fenv))
         (alts (funcall (getf host :alternatives)
                        '(ffma :f32 :rne (:reg a) (:reg b) (:reg c)) :f32))
         (unfused '(fadd :f32 :rne (fmul :f32 :rne (:reg a) (:reg b)) (:reg c))))
    (gd-isg1-assert (eq dh sh)
                    (format nil "~S resolved to ~S, expected ~S" (car pair) dh sh))
    (gd-isg1-assert (eq (getf fenv :fma :unset) nil)
                    (format nil "~S fenv missing :fma nil: ~S" (car pair) fenv))
    (gd-isg1-assert (member unfused alts :test #'equal)
                    (format nil "~S alternatives did not relax ffma" (car pair)))
    (format t "host ~(~A~): ~(~A~), relax-ffma 1~%" (car pair) dh)))

;; (c) PS using SV_IsFrontFace does not pad ISG1 with unused TEXCOORD 0..15 entries.
(let ((m *gd-m*)
      (f *gd-iface*))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-ps+)
  (dotimes (i 32)
    (setf (aref *gd-in-mask* i) 0
          (aref *gd-out-mask* i) 0))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot varying) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot front-facing) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot color) 0)
  (setf (aref *gd-in-mask* 0) #x0F
        (aref *gd-in-mask* 1) #x01
        (aref *gd-out-mask* 0) #x0F)
  (gd-isg1-setup isa.dxil:+dxil-stage-ps+)
  (gd-isg1-assert (= (isa.dxil::dxm-sig-in-n m) 3)
                  (format nil "expected 3 PS ISG1 elements with SV_IsFrontFace, got ~D"
                          (isa.dxil::dxm-sig-in-n m)))
  (gd-isg1-assert (and (= (aref (isa.dxil::dxm-sig-in-sem m) 0) isa.dxil:+dxil-sem-sv-position+)
                       (= (aref (isa.dxil::dxm-sig-in-sem m) 1) isa.dxil:+dxil-sem-texcoord+)
                       (= (aref (isa.dxil::dxm-sig-in-idx m) 1) 0)
                       (= (aref (isa.dxil::dxm-sig-in-sem m) 2) isa.dxil:+dxil-sem-sv-isfrontface+))
                  "unexpected PS ISG1 layout with SV_IsFrontFace")
  (format t "ps isg1 frontface: n=~D regs=(~D ~D ~D)~%"
          (isa.dxil::dxm-sig-in-n m)
          (aref (isa.dxil::dxm-sig-in-reg m) 0)
          (aref (isa.dxil::dxm-sig-in-reg m) 1)
          (aref (isa.dxil::dxm-sig-in-reg m) 2)))

;; (d) PS with frag-coord + front-facing + non-varying TEXCOORD (point-coord) puts TEXCOORD0 at reg=1 before SV_IsFrontFace.
(let ((m *gd-m*)
      (f *gd-iface*))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-ps+)
  (dotimes (i 32)
    (setf (aref *gd-in-mask* i) 0
          (aref *gd-out-mask* i) 0))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot point-coord) 0 0)
  (shade-iface-input f 2 (gfx-code shade-slot front-facing) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot color) 0)
  (setf (aref *gd-in-mask* 0) #x0F
        (aref *gd-in-mask* 1) #x0F
        (aref *gd-in-mask* 2) #x01
        (aref *gd-out-mask* 0) #x0F)
  (gd-isg1-setup isa.dxil:+dxil-stage-ps+)
  (gd-isg1-assert (= (isa.dxil::dxm-sig-in-n m) 3)
                  (format nil "expected 3 PS ISG1 elements with point-coord + front-facing, got ~D"
                          (isa.dxil::dxm-sig-in-n m)))
  (gd-isg1-assert (and (= (aref (isa.dxil::dxm-sig-in-sem m) 0) isa.dxil:+dxil-sem-sv-position+)
                       (= (aref (isa.dxil::dxm-sig-in-reg m) 0) 0)
                       (= (aref (isa.dxil::dxm-sig-in-sem m) 1) isa.dxil:+dxil-sem-texcoord+)
                       (= (aref (isa.dxil::dxm-sig-in-idx m) 1) 0)
                       (= (aref (isa.dxil::dxm-sig-in-reg m) 1) 1)
                       (= (aref (isa.dxil::dxm-sig-in-sem m) 2) isa.dxil:+dxil-sem-sv-isfrontface+)
                       (= (aref (isa.dxil::dxm-sig-in-reg m) 2) 2))
                  "unexpected PS ISG1 register order with point-coord + SV_IsFrontFace")
  (format t "ps isg1 point-coord+frontface: n=~D regs=(~D ~D ~D)~%"
          (isa.dxil::dxm-sig-in-n m)
          (aref (isa.dxil::dxm-sig-in-reg m) 0)
          (aref (isa.dxil::dxm-sig-in-reg m) 1)
          (aref (isa.dxil::dxm-sig-in-reg m) 2)))

;; (e) Empty-output VS still emits SV_Position at reg=0 in OSG1 so D3D12 PSO linkage succeeds.
(let ((m *gd-m*)
      (f *gd-iface*))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-vs+)
  (dotimes (i 32)
    (setf (aref *gd-in-mask* i) 0
          (aref *gd-out-mask* i) 0))
  (shade-iface-reset f (gfx-code shade-stage vertex))
  (gd-isg1-setup isa.dxil:+dxil-stage-vs+)
  (gd-isg1-assert (>= (isa.dxil::dxm-sig-out-n m) 1)
                  (format nil "expected >=1 VS OSG1 element for empty-output VS, got ~D"
                          (isa.dxil::dxm-sig-out-n m)))
  (gd-isg1-assert (and (= (aref (isa.dxil::dxm-sig-out-sem m) 0) isa.dxil:+dxil-sem-sv-position+)
                       (= (aref (isa.dxil::dxm-sig-out-reg m) 0) 0))
                  "expected SV_Position at reg=0 for empty-output VS")
  (format t "vs empty osg1: n=~D sem0=~D reg0=~D~%"
          (isa.dxil::dxm-sig-out-n m)
          (aref (isa.dxil::dxm-sig-out-sem m) 0)
          (aref (isa.dxil::dxm-sig-out-reg m) 0)))
