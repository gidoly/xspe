;;;; sm86dxilxl.lisp - SM86's run-time DXIL translator from its shared declaration (isel_sm86dxil_xl).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch 2's Direct3D 12 build defines mxdx12.lisp's MXDXIL from SM86's one declaration
;;;; (sm86spv.lisp, DEFINE-SM86-TRANSLATOR :ir :dxil), the one its SPIR-V translator comes from. Here that
;;;; declaration is instantiated as DXIL and translates SM86 compute programs (sm86spvcore.lisp's), each
;;;; checked as a DXBC container (magic, length, its five parts), or refused with the translator's reason
;;;; (gpuxl.lisp: 2 no plan on DXIL's tiles yet, IMAD.WIDE's here; 18 not listed); and its stage interface
;;;; set from SPH v4 headers (SM86DXT-SETUP-SPH4, -SETUP-DUAL-VS, generated with it), a bad one refused.
;;;; Each line: the program or header, then its size, the reason or the setup's result.

(in-package :isel)

(define-sm86-translator sm86dxt :ir :dxil)

(defun s86dx-asm (items)
  (coerce (isa.nvsass::sm86-program
           (mapcar (lambda (it) (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                   items)
           :code 0)
          'list))

(defun s86dx-u32 (buf off)
  (logior (aref buf off) (ash (aref buf (+ off 1)) 8) (ash (aref buf (+ off 2)) 16) (ash (aref buf (+ off 3)) 24)))

(defun s86dx-run (x name items)
  (let ((words (s86dx-asm items)))
    (loop for w in words for i from 0 do (setf (aref (sm86dxt-code x) i) w))
    (let ((len (sm86dxt-translate x (length words) 0 1)) (b (sm86dxt-words x)))
      (cond ((= len 0)
             (format t "~A: refused, why ~D at pc ~D~%" name (sm86dxt-why x) (sm86dxt-fail-pc x)))
            ((not (and (>= len 64) (= (s86dx-u32 b 0) isa.dxil::+dxil-dxbc-magic+) (= (s86dx-u32 b 24) len)
                       (= (s86dx-u32 b 28) 5)))
             (error "~A: not a DXBC container of 5 parts (~D bytes)" name len))
            (t (format t "~A: ~D bytes, 5 parts~%" name len))))))

(let ((x (make-sm86dxt-xl)))
  (s86dx-run x "int and float, combined modifiers"
             '((iadd3-rr :rd 10 :ra 1 :rb 2 :rc 3 :a-neg 1)
               (imad-rr :rd 12 :ra 1 :rb 2 :rc 3)
               (fadd-rr :rd 14 :ra 1 :rb 2 :b-neg 1 :sat 1)
               (ffma-rr :rd 15 :ra 1 :rb 2 :rc 3 :ftz 1 :b-neg 1)
               (exit)))
  (s86dx-run x "wide and high imad, flo, sgxt, prmt"
             '((imad-wide-rr :rd 4 :ra 1 :rb 2 :rc 3 :p 0)
               (imad-hi-rr :rd 6 :ra 1 :rb 2 :rc 3 :p 2 :signed 1 :c-neg 1)
               (flo-rr :rd 7 :rb 1 :signed 1 :sh 1)
               (sgxt-rr :rd 8 :ra 1 :rb 2 :signed 1)
               (prmt-rr :rd 10 :ra 1 :rb 2 :rc 3 :mode 0)
               (exit)))
  ;; FSWZADD is not in *SM86SPV-NAMES*: refused as unlisted, as on SPIR-V (sm86spvcore.lisp)
  (s86dx-run x "an unlisted instruction" '((fswzadd :rd 4 :ra 1 :f64w8 2 :f32w8 #x00) (exit)))
  ;; SM86 compute SSBOs (LDG.NOU / STG.NOU .E=1: u8/s8/u16/s16/u32/u64/u128)
  (let ((f (sm86dxt-iface x)) (im (sm86dxt-in-map x)) (is (sm86dxt-in-scale x))
        (ow (sm86dxt-out-word x)) (or-arr (sm86dxt-out-reg x)))
    (shade-iface-reset f (gfx-code shade-stage compute))
    (dotimes (i 256) (setf (aref im i) 0 (aref is i) 0))
    (dotimes (i 128) (setf (aref ow i) 0 (aref or-arr i) 0))
    (shade-iface-input f 0 (gfx-code shade-slot local-id) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot group-id) 0 0)
    (setf (aref im #x21) 1 (aref im #x22) 2 (aref im #x23) 3 (aref im #x20) 4
          (aref im #x25) 5 (aref im #x26) 6 (aref im #x27) 7
          (sm86dxt-stage x) (gfx-code shade-stage compute)
          (sm86dxt-cs-x x) 32 (sm86dxt-cs-y x) 1 (sm86dxt-cs-z x) 1
          (sm86dxt-cs-lds x) 0)
    (let ((words (s86dx-asm
                  '((s2r :rd 2 :sr #x21)
                    (mov-cr :rd 14 :cbuf-bank 0 :cbuf-offset #x10)
                    (mov-cr :rd 15 :cbuf-bank 0 :cbuf-offset #x14)
                    (ldg-nou :rd 4 :ra 14 :offset 0 :kind 4 :e 1)
                    (ldg-nou :rd 6 :ra 14 :offset 8 :kind 5 :e 1)
                    (ldg-nou :rd 8 :ra 14 :offset 16 :kind 6 :e 1)
                    (ldg-nou :rd 12 :ra 14 :offset 1 :kind 0 :e 1)
                    (ldg-nou :rd 13 :ra 14 :offset 3 :kind 1 :e 1)
                    (ldg-nou :rd 16 :ra 14 :offset 2 :kind 2 :e 1)
                    (ldg-nou :rd 17 :ra 14 :offset 6 :kind 3 :e 1)
                    (ldg-nou :rd 18 :ra 14 :offset #xFFFFF0 :kind 4 :e 1)
                    (iadd3-rr :rd 4 :ra 4 :rb 12 :rc 13)
                    (iadd3-rr :rd 4 :ra 4 :rb 16 :rc 17)
                    (iadd3-rr :rd 4 :ra 4 :rb 18 :rc 2)
                    (stg-nou :ra 14 :data 4 :offset 32 :kind 4 :e 1)
                    (stg-nou :ra 14 :data 6 :offset 40 :kind 5 :e 1)
                    (stg-nou :ra 14 :data 8 :offset 48 :kind 6 :e 1)
                    (stg-nou :ra 14 :data 12 :offset 65 :kind 0 :e 1)
                    (stg-nou :ra 14 :data 13 :offset 67 :kind 1 :e 1)
                    (stg-nou :ra 14 :data 16 :offset 66 :kind 2 :e 1)
                    (stg-nou :ra 14 :data 17 :offset #xFFFFFC :kind 3 :e 1)
                    (exit)))))
      (loop for w in words for i from 0 do (setf (aref (sm86dxt-code x) i) w))
      (let ((len (sm86dxt-translate x (length words) 0 0)) (b (sm86dxt-words x)))
        (cond ((= len 0)
               (error "compute ssbo ldg-nou+stg-nou: refused why ~D at pc ~D" (sm86dxt-why x) (sm86dxt-fail-pc x)))
              ((not (and (>= len 64) (= (s86dx-u32 b 0) isa.dxil::+dxil-dxbc-magic+) (= (s86dx-u32 b 24) len)
                         (= (s86dx-u32 b 28) 5) (= (sm86dxt-win-used x) 1) (= (sm86dxt-win-written x) 1)))
               (error "compute ssbo ldg-nou+stg-nou: bad container or win flags (~D bytes, u=~D w=~D)"
                      len (sm86dxt-win-used x) (sm86dxt-win-written x)))
              (t (format t "compute ssbo ldg-nou+stg-nou: ~D bytes, 5 parts~%" len))))))
  ;; sm86spvcore.lisp's headers: a vertex and a pixel shader, the vertex one twice as VertexA + VertexB, a bad one
  (flet ((sph4 (&rest pairs)
           (let ((w (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)))
             (loop for (i v) on pairs by #'cddr do (setf (aref w i) v))
             w)))
    (let ((vs (sph4 0 #x020C0481 6 #xF 10 #x80000000 13 #x000FF000 18 1))
          (fs (sph4 0 #x000C5482 5 #x80000000 6 #xAA 18 #xF))
          (bad (sph4 0 #x020C0481 13 1)))
      (format t "vertex sph4 setup: ~D~%" (sm86dxt-setup-sph4 x vs (gfx-code shade-stage vertex)))
      (format t "pixel sph4 setup: ~D~%" (sm86dxt-setup-sph4 x fs (gfx-code shade-stage fragment)))
      (format t "dual vertex sph4 setup: ~D, parts ~D~%" (sm86dxt-setup-dual-vs x vs 0 4 vs 4 8) (sm86dxt-parts x))
      (format t "bad vertex sph4 setup: ~D, why ~D~%" (sm86dxt-setup-sph4 x bad (gfx-code shade-stage vertex))
              (sm86dxt-why x)))))
