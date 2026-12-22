;;;; vs_svpos.lisp - regression test for VS SV_Position output completeness under dxil.dll.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dxil)

(defvar *dxil-svpos-out-dir* nil)

(defun write-vs-dxo (m name)
  (let ((n (dxil-finish m)))
    (when (= n 0)
      (error "vs_svpos: ~A dxil-finish failed (overflow=~D)" name (dxm-overflow m)))
    (unless (= (dxm-svpos-written m) #x0F)
      (error "vs_svpos: ~A expected svpos-written #x0F, got #x~X" name (dxm-svpos-written m)))
    (unless (= (aref (dxm-sig-out-rw m) 0) #x0F)
      (error "vs_svpos: ~A expected sig-out-rw[0] #x0F, got #x~X" name (aref (dxm-sig-out-rw m) 0)))
    (when *dxil-svpos-out-dir*
      (with-open-file (f (format nil "~A/~A.dxo" *dxil-svpos-out-dir* name)
                         :direction :output :element-type '(unsigned-byte 8)
                         :if-exists :supersede)
        (let ((buf (dxm-out m)))
          (dotimes (i n) (write-byte (aref buf i) f)))))
    n))

;; Case 1: VS declares SV_Position (mask=#x0F, rw=0) and only writes TEXCOORD0.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-vs+)
  (dxil-add-sig-out m +dxil-sem-sv-position+ 0 1 4 0 #x0F 0)
  (dxil-add-sig-out m +dxil-sem-texcoord+ 0 0 2 1 #x0F #x0F)
  (let ((c0 (dxil-const-f32 m 0)))
    (dotimes (col 4) (dxil-emit-store-output m 1 0 col c0)))
  (dxil-emit-ret-void m)
  (write-vs-dxo m "vs_svpos_rw0"))

;; Case 2: VS declares SV_Position with partial rw=#x03 and only writes .xy in BB0.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-vs+)
  (dxil-add-sig-out m +dxil-sem-sv-position+ 0 1 4 0 #x0F #x03)
  (let ((c0 (dxil-const-f32 m 0)))
    (dxil-emit-store-output m 0 0 0 c0)
    (dxil-emit-store-output m 0 0 1 c0))
  (dxil-emit-ret-void m)
  (write-vs-dxo m "vs_svpos_partial"))

;; Case 3: VS declares SV_Position (mask=#x0F, rw=0) and writes it only after a branch.
(let ((m (make-dxil-module)))
  (dxil-init-stage m +dxil-stage-vs+)
  (dxil-add-sig-out m +dxil-sem-sv-position+ 0 1 4 0 #x0F 0)
  (let* ((cond (dxil-const-i1 m 1))
         (c0 (dxil-const-f32 m 0))
         (br (logand (dxil-emit-br-cond m cond 0 0) #x7FFFFFFF)))
    (dxil-patch-arg m br 0 1)
    (dxil-patch-arg m br 1 2)
    (dotimes (col 4) (dxil-emit-store-output m 0 0 col c0))
    (let ((b1 (logand (dxil-emit-br m 0) #x7FFFFFFF)))
      (dxil-patch-arg m b1 0 2))
    (dxil-emit-ret-void m)
    (write-vs-dxo m "vs_svpos_branch")))

(format t "vs_svpos: 3 VS containers emitted and verified~%")
