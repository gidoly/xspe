;;;; sem.lisp - tests for src/isa/cuda: grammar, semantics, compound combinations, ROPs, cost, emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cuda)

(defun check (name cond)
  (unless cond
    (error "cuda_sem FAILED: ~A" name)))

;; 1. Grammar and type normalization
(check "inst-add" (string= (cudi-name (cuda-find-inst 'add)) "add"))
(check "inst-selp" (string= (cudi-name (cuda-find-inst "selp")) "selp"))
(check "type-i32" (equal (cuda-type 'i32) '(:int 32)))
(check "type-v4f32" (equal (cuda-type 'v4f32) '(:vec 4 (:float 32))))
(check "type-pred" (equal (cuda-type 'pred) '(:bool)))
(check "ptx-type-u32" (string= (cuda-ptx-type 'i32) ".u32"))
(check "ptx-type-s32" (string= (cuda-ptx-type 'i32 :signed t) ".s32"))
(check "ptx-type-b32" (string= (cuda-ptx-type 'i32 :bit t) ".b32"))
(check "ptx-type-f32" (string= (cuda-ptx-type 'f32) ".f32"))
(check "ptx-type-pred" (string= (cuda-ptx-type 'pred) ".pred"))

;; 2. Integer semantics (scalar and vector)
(check "add-wrap" (= (cuda-eval (add i32) #xFFFFFFFF 2) 1))
(check "sub-wrap" (= (cuda-eval (sub i32) 0 1) #xFFFFFFFF))
(check "mul-lo" (= (cuda-eval (mul.lo i32) #x10001 #x10001) #x00020001))
(check "mad-lo" (= (cuda-eval (mad.lo i32) 3 4 5) 17))
(check "neg" (= (cuda-eval (neg i32) 5) #xFFFFFFFB))
(check "abs" (= (cuda-eval (abs i32) #xFFFFFFFB) 5))
(check "shl-normal" (= (cuda-eval (shl i32) 1 4) 16))
(check "shl-clamp" (= (cuda-eval (shl i32) #xFFFFFFFF 32) 0))
(check "shr-u-clamp" (= (cuda-eval (shr.u i32) #xFFFFFFFF 32) 0))
(check "shr-s-pos-clamp" (= (cuda-eval (shr.s i32) #x7FFFFFFF 32) 0))
(check "shr-s-neg-clamp" (= (cuda-eval (shr.s i32) #x80000000 32) #xFFFFFFFF))
(check "popc" (= (cuda-eval (popc i32) #xF0F00F0F) 16))
(check "clz" (= (cuda-eval (clz i32) #x00100000) 11))
(check "bfind-u" (= (cuda-eval (bfind.u i32) #x00100000) 20))
(check "bfind-u-zero" (= (cuda-eval (bfind.u i32) 0) #xFFFFFFFF))
(check "setp-lt-u" (= (cuda-eval (setp.lt.u bool :ops (i32 i32)) 3 5) 1))
(check "setp-lt-s" (= (cuda-eval (setp.lt.s bool :ops (i32 i32)) #xFFFFFFFF 0) 1))
(check "selp-true" (= (cuda-eval (selp i32 :ops (i32 i32 bool)) 10 20 1) 10))
(check "selp-false" (= (cuda-eval (selp i32 :ops (i32 i32 bool)) 10 20 0) 20))
(check "vec-add"
       (= (cuda-eval (add v4i32)
                     #x00000001000000020000000300000004
                     #x0000000A0000000B0000000C0000000D)
          #x0000000B0000000D0000000F00000011))

;; 3. Float semantics
(let ((one #x3F800000) (two #x40000000) (three #x40400000) (four #x40800000))
  (check "add.f" (= (cuda-eval (add.f f32) one two) three))
  (check "mul.f" (= (cuda-eval (mul.f f32) two two) four))
  (check "sub.f" (= (cuda-eval (sub.f f32) four one) three))
  (check "neg.f" (= (cuda-eval (neg.f f32) one) #xBF800000))
  (check "abs.f" (= (cuda-eval (abs.f f32) #xBF800000) one))
  (check "sqrt.rn.f" (= (cuda-eval (sqrt.rn.f f32) four) two))
  (check "setp.lt.f" (= (cuda-eval (setp.lt.f bool :ops (f32 f32)) one two) 1))
  (check "setp.gt.f" (= (cuda-eval (setp.gt.f bool :ops (f32 f32)) one two) 0)))

;; 4. Compound ISA combinations and Emulated ROPs
(check "combo-vk-spirv-cuda" (cuda-combination-valid-p '(vk spirv cuda)))
(check "combo-cuda-standalone" (cuda-combination-valid-p '(cuda)))
(check "combo-vk-cuda-rop" (cuda-combination-valid-p '(vk cuda)))
(check "combo-invalid-empty" (not (cuda-combination-valid-p '())))
(check "combo-invalid-vk-only" (not (cuda-combination-valid-p '(vk))))
(check "rop-plan-vk-spirv-cuda" (eq (cuda-rop-plan '(vk spirv cuda)) :hardware-vk))
(check "rop-plan-cuda" (eq (cuda-rop-plan '(cuda)) :emulated-cuda))
(check "rop-plan-vk-cuda" (eq (cuda-rop-plan '(vk cuda)) :emulated-cuda))

(check "rop-depth-less-pass" (= (cuda-rop-depth-test 1 100 200) 1))
(check "rop-depth-less-fail" (= (cuda-rop-depth-test 1 200 100) 0))
(check "rop-stencil-inc-clamp" (= (cuda-rop-stencil-op 3 255 0) 255))
(check "rop-stencil-inc-wrap" (= (cuda-rop-stencil-op 6 255 0) 0))
(check "rop-logic-xor" (= (cuda-rop-logic-op 6 #xAA00FF00 #x0F0F0F0F) #xA50FF00F))
(check "rop-color-mask" (= (cuda-rop-color-mask #b0101 #x11223344 #xAABBCCDD) #xAA22CC44))

;; 5. PTX module emitter
(let ((m (make-cuda-module)))
  (cuda-emit-header m 8 0 80)
  (cuda-emit-entry-begin m "test_kern")
  (cuda-emit-reg m ".b32" "r" 4)
  (cuda-emit-inst m 'add 'i32 "%r2" "%r0" "%r1")
  (cuda-emit-entry-end m)
  (let ((txt (cuda-module-text m)))
    (check "emit-version" (search ".version 8.0" txt))
    (check "emit-target" (search ".target sm_80" txt))
    (check "emit-entry" (search ".visible .entry test_kern" txt))
    (check "emit-add" (search "add.u32 %r2, %r0, %r1;" txt))))

;; 6. core:definsn decoder & executor sanity
(let* ((op-add (cuda-opcode 'add))
       (op-sub (cuda-opcode 'sub))
       (w-add (cuda-encode-word op-add 3 1 2 0))
       (w-sub (cuda-encode-word op-sub 4 3 2 0))
       (w-ill (cuda-encode-word #xFF 0 0 0 0))
       (st (make-cuda-state)))
  (check "definsn-dec-add" (= (cuda-decode w-add) op-add))
  (check "definsn-dec-sub" (= (cuda-decode w-sub) op-sub))
  (check "definsn-dec-diff" (/= (cuda-decode w-add) (cuda-decode w-sub)))
  (check "definsn-dec-ill" (= (cuda-decode w-ill) -1))
  (setf (aref (cuda-r st) 1) 40
        (aref (cuda-r st) 2) 2)
  (cuda-execute st w-add)
  (check "definsn-exec-add" (= (aref (cuda-r st) 3) 42))
  (cuda-execute st w-sub)
  (check "definsn-exec-sub" (= (aref (cuda-r st) 4) 40))
  (cuda-execute st w-ill)
  (check "definsn-exec-ill" (= (cuda-exc st) 1)))

(format t "cuda_sem: all checks passed (~D instructions)~%" (length (cuda-inst-list)))
