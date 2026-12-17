;; The T239 (GA10F) block linear detile shader (src/present/detile.lisp from src/dev/gpu/nvgpu/gob.lisp's MX-BL-OFFSET):
;; builds the SPIR-V compute shader module via DETILE-BEGIN / MX-BL-DETILE-BODY / SX-END, verifies the SPIR-V header,
;; entry point, execution mode and the exact (OpShiftLeftLogical (OpBitwiseAnd _ mask) shift) pairs emitted for the
;; T239 GOB swizzle vs GM20B, and checks every (x, y) in a GOB against the exact T239 swizzle and bit-5/bit-6 swap
;; relative to GM20B.
(in-package :dev.gpu.nvgpu)

(present::define-detile mx-bl-detile mx-bl-offset 4)

(defun gm20b-gob (x y)
  "GM20B GOB offset of byte (X, Y) in a 64 x 8 GOB"
  (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)
          (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))

(defun t239-gob (x y)
  "T239 (GA10F) GOB offset of byte (X, Y) in a 64 x 8 GOB (bits 5 and 6 swapped from GM20B)"
  (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15)
          (ash (logand y 4) 5) (ash (logand y 3) 4)))

(defun swap-bits-5-6 (o)
  (let ((b5 (logand (ash o -5) 1)) (b6 (logand (ash o -6) 1)))
    (logior (logand o (lognot #x60)) (ash b5 6) (ash b6 5))))

(defun check-detile-spirv ()
  (present::detile-begin)
  (mx-bl-detile-body)
  (present::sx-end)
  (let* ((m present::*present-spv*)
         (words present::*present-spv-words*)
         (n (isa.spirv:spv-finish m words #x00010000))
         (overflow (isa.spirv::spvm-overflow m))
         (said present::*sx-said*)
         (bound (isa.spirv::spvm-bound m))
         (const-val (make-array bound :initial-element -1))
         (and-mask (make-array bound :initial-element -1))
         (entry-ok nil)
         (local-ok nil)
         (pairs nil))
    (loop with i = 5
          while (< i n)
          do (let* ((w (aref words i))
                    (wc (ash w -16))
                    (op (logand w #xFFFF)))
               (when (and (= op 15) (>= wc 4) (= (aref words (+ i 1)) 5)) ; OpEntryPoint GLCompute
                 (setq entry-ok t))
               (when (and (= op 16) (>= wc 6) (= (aref words (+ i 2)) 17) ; OpExecutionMode LocalSize 64 1 1
                          (= (aref words (+ i 3)) 64) (= (aref words (+ i 4)) 1) (= (aref words (+ i 5)) 1))
                 (setq local-ok t))
               (when (and (= op 43) (= wc 4) ; OpConstant 32-bit int
                          (or (= (aref words (+ i 1)) present::*sx-i32*)
                              (= (aref words (+ i 1)) present::*sx-u32*)))
                 (setf (aref const-val (aref words (+ i 2))) (aref words (+ i 3))))
               (when (and (= op 199) (= wc 5)) ; OpBitwiseAnd
                 (let ((c (aref const-val (aref words (+ i 4)))))
                   (when (>= c 0) (setf (aref and-mask (aref words (+ i 2))) c))))
               (when (and (= op 196) (= wc 5)) ; OpShiftLeftLogical
                 (let ((mask (aref and-mask (aref words (+ i 3))))
                       (sh (aref const-val (aref words (+ i 4)))))
                   (when (and (>= mask 0) (>= sh 0))
                     (pushnew (cons mask sh) pairs :test #'equal))))
               (setq i (+ i (max 1 wc)))))
    (let* ((t239-ok (and (member '(32 . 3) pairs :test #'equal)
                         (member '(16 . 2) pairs :test #'equal)
                         (member '(4 . 5) pairs :test #'equal)
                         (member '(3 . 4) pairs :test #'equal)))
           (no-gm20b (and (not (member '(16 . 1) pairs :test #'equal))
                          (not (member '(1 . 4) pairs :test #'equal))))
           (ok (and (> n 5)
                    (= (aref words 0) #x07230203)
                    (= (aref words 1) #x00010000)
                    (= overflow 0)
                    (= said 0)
                    entry-ok
                    local-ok
                    t239-ok
                    no-gm20b)))
      (format t "~:[FAIL~;ok~] T239 detile SPIR-V (~D words, magic #x~8,'0X, entry ~A, local64 ~A, t239-ops ~A, no-gm20b-ops ~A)~%"
              ok n (aref words 0) entry-ok local-ok t239-ok no-gm20b))))

(defun check-t239-gob-vs-gm20b ()
  (let ((seen (make-array 512 :initial-element 0))
        (t239-differ 0)
        (swap-differ 0)
        (vs-gm20b 0)
        (unique 0))
    (dotimes (y 8)
      (dotimes (x 64)
        (let ((got (mx-bl-offset x y 0 64 8 0 0))
              (want (t239-gob x y))
              (gm (gm20b-gob x y)))
          (unless (= got want) (incf t239-differ))
          (unless (= got (swap-bits-5-6 gm)) (incf swap-differ))
          (unless (= got gm) (incf vs-gm20b))
          (when (and (< got 512) (= (aref seen got) 0))
            (setf (aref seen got) 1)
            (incf unique)))))
    (let ((ok (and (= t239-differ 0) (= swap-differ 0) (= vs-gm20b 256) (= unique 512))))
      (format t "~:[FAIL~;ok~] T239 GOB vs GM20B (t239-differ ~D, swap-5-6-differ ~D, vs-gm20b ~D, unique ~D)~%"
              ok t239-differ swap-differ vs-gm20b unique))))

(check-detile-spirv)
(check-t239-gob-vs-gm20b)
