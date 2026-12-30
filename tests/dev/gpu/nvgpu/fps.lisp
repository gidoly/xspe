;;;; fps.lisp - verify mx-fixed-point-size-p across VS-only, GS, and tessellation output topologies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest-gs-tri+  #x10000000)
(defconstant +guest-gs-line+ #x10001000)
(defconstant +guest-gs-pt+   #x10002000)

(defun check-eq (label got want)
  (declare (type (unsigned-byte 32) got want))
  (unless (= got want)
    (error "FAIL ~A: got ~D, want ~D" label got want)))

(defun map-gs-sph (gva cpu out-topo)
  (declare (type (unsigned-byte 64) gva cpu) (type (unsigned-byte 32) out-topo))
  (gmmu-map gva cpu #x1000 0)
  (wmem-write 32 (+ cpu 12) (ash (logand out-topo #xF) 24)))

(let ((gfx (make-gfx)))
  (maxwell-reset)
  (map-gs-sph +guest-gs-tri+  #x100000 7) ; TRIANGLE_STRIP
  (map-gs-sph +guest-gs-line+ #x101000 6) ; LINE_STRIP
  (map-gs-sph +guest-gs-pt+   #x102000 1) ; POINT_LIST
  (setf (reg-3d 0 set-attribute-point-size) 0
        (gs raster polygon-mode-front) (gfx-code polygon-mode fill)
        (gs raster polygon-mode-back) (gfx-code polygon-mode fill)
        (gs program (gfx-code shade-stage geometry) identity) 0
        (gs program (gfx-code shade-stage tess-eval) identity) 0)

  ;; VS-only: POINT_LIST -> 2 (off) / 1 (on)
  (setf (gs primitive topology) (gfx-code topology point-list))
  (check-eq "vs-pt-off" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (reg-3d 0 set-attribute-point-size) 1)
  (check-eq "vs-pt-on" (mx-fixed-point-size-p 0 gfx) 1)
  (setf (reg-3d 0 set-attribute-point-size) 0)

  ;; VS-only: TRIANGLE_LIST fill -> 0, point polygon-mode -> 2; LINE_LIST + poly-point -> 0
  (setf (gs primitive topology) (gfx-code topology triangle-list))
  (check-eq "vs-tri-fill" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode point))
  (check-eq "vs-tri-polypt" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (gs primitive topology) (gfx-code topology line-list))
  (check-eq "vs-line-polypt" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode fill))

  ;; GS active with POINT_LIST input: depends on GS output topology + polygon-mode
  (setf (gs primitive topology) (gfx-code topology point-list))
  (setf (gs program (gfx-code shade-stage geometry) identity) +guest-gs-tri+)
  (check-eq "gs-tri-fill" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode point))
  (check-eq "gs-tri-polypt" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (gs program (gfx-code shade-stage geometry) identity) +guest-gs-line+)
  (check-eq "gs-line-polypt" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode fill))
  (check-eq "gs-line-fill" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs program (gfx-code shade-stage geometry) identity) +guest-gs-pt+)
  (check-eq "gs-pt-fill" (mx-fixed-point-size-p 0 gfx) 2)

  ;; Tessellation active (no GS): depends on tess domain + output mode + polygon-mode
  (setf (gs program (gfx-code shade-stage geometry) identity) 0
        (gs program (gfx-code shade-stage tess-eval) identity) #x20000000
        (gs primitive topology) (gfx-code topology patch-list)
        (gs primitive patch-points) 3)
  (setf (reg-3d 0 set-tessellation-parameters) (ash 0 8)) ; points
  (check-eq "tess-pt" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (reg-3d 0 set-tessellation-parameters) (logior 0 (ash 1 8)) ; isolines + out=1
        (gs raster polygon-mode-front) (gfx-code polygon-mode point))
  (check-eq "tess-isoline-out1-polypt" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (reg-3d 0 set-tessellation-parameters) (logior 0 (ash 2 8))) ; isolines + out=2
  (check-eq "tess-isoline-out2-polypt" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (reg-3d 0 set-tessellation-parameters) (logior 1 (ash 1 8))) ; triangles + out=1 + poly-pt
  (check-eq "tess-tri-out1-polypt" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (reg-3d 0 set-tessellation-parameters) (logior 1 (ash 2 8)) ; triangles CW
        (gs raster polygon-mode-front) (gfx-code polygon-mode fill))
  (check-eq "tess-tri-fill" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode point))
  (check-eq "tess-tri-polypt" (mx-fixed-point-size-p 0 gfx) 2)
  (setf (gs raster polygon-mode-front) (gfx-code polygon-mode fill))

  ;; TES + GS precedence: GS output topology governs
  (setf (reg-3d 0 set-tessellation-parameters) (ash 0 8) ; TES points
        (gs program (gfx-code shade-stage geometry) identity) +guest-gs-tri+)
  (check-eq "tes-pt-gs-tri" (mx-fixed-point-size-p 0 gfx) 0)
  (setf (reg-3d 0 set-tessellation-parameters) (logior 1 (ash 2 8)) ; TES triangles
        (gs program (gfx-code shade-stage geometry) identity) +guest-gs-pt+)
  (check-eq "tes-tri-gs-pt" (mx-fixed-point-size-p 0 gfx) 2)

  (format t "PASS maxwell_fps~%"))
