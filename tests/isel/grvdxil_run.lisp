;;;; grvdxil_run.lisp - execute all grvspvk graphs against grvdxil-compile after loading grvspvk.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun gdt-case (name k floats)
  (gdt-fill floats)
  (multiple-value-bind (why apart) (gdt-check-expansions k floats)
    (when (/= why 0) (format t "~A: grvrun refused it, why ~D~%" name why) (return-from gdt-case nil))
    (when (/= apart 0) (format t "~A: its expansions and grvrun's meanings are ~D words apart~%" name apart)))
  (gst-graph k)
  (let ((n (grvdxil-compile)))
    (if (= n 0)
        (format t "~A: refused, why ~D (kind ~A)~%" name *grvdxil-why*
                (if (< 0 *grvdxil-why-kind* (+ (length (grv-kind-list)) 1))
                    (first (nth (- *grvdxil-why-kind* 1) (grv-kind-list)))
                    *grvdxil-why-kind*))
        (progn
          (format t "~A: ~D bytes, dxbc ~D, hash ~8,'0X, float ~D, approximate nodes ~D, result words ~D~%"
                  name n (if (gdt-magic-ok-p n) 1 0) (gdt-hash n) *gd-float* *gd-approx*
                  (* 4 (logcount *gst-mask*)))
          (when *grvdxil-out-dir*
            (with-open-file (s (format nil "~A/~A.dxo" *grvdxil-out-dir* name)
                               :direction :output :element-type '(unsigned-byte 8)
                               :if-exists :supersede)
              (let ((buf (isa.dxil:dxm-out *gd-m*)))
                (dotimes (i n) (write-byte (aref buf i) s)))))))))

(gdt-case "int" 0 0)
(gdt-case "gamma" 1 0)
(gdt-case "theta" 2 0)
(gdt-case "mem" 3 0)
(gdt-case "atomic" 4 0)
(gdt-case "float" 5 1)
