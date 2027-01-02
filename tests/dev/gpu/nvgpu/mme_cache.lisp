;;;; mme_cache.lisp - verify GM20B MME macro decode caching and upload/reset invalidation in nvgpu.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *fails* 0)
(defun check (name got want)
  (if (equal got want)
      (format t "ok ~A~%" name)
      (progn (setq *fails* (+ *fails* 1))
             (format t "FAIL ~A: got ~S want ~S~%" name got want))))

(defun f18 (imm) (logand imm #x3FFFF))
(defun addi (rop d a imm x)
  (logior 1 (ash rop 4) (ash x 7) (ash d 8) (ash a 11) (ash (f18 imm) 14)))
(defun alu (rop d a b op x)
  (logior (ash rop 4) (ash x 7) (ash d 8) (ash a 11) (ash b 14) (ash op 17)))
(defun br (a nz annul imm x)
  (logior 7 (ash nz 4) (ash annul 5) (ash x 7) (ash a 11) (ash (f18 imm) 14)))

(defun upload-macro (ch slot base &rest words)
  (mx-3d-method ch (mxr :3d load-mme-instruction-ram-pointer) base 0)
  (dolist (w words)
    (mx-3d-method ch (mxr :3d load-mme-instruction-ram) w 0))
  (mx-3d-method ch (mxr :3d load-mme-start-address-ram-pointer) slot 0)
  (mx-3d-method ch (mxr :3d load-mme-start-address-ram) base 0))

(defun call-macro (ch slot &rest params)
  (let ((n (length params)))
    (loop for p in params for i from 0 do
      (setf (mx-mme-param ch i) p))
    (mx-macro-run ch slot n)))

(maxwell-reset)
(defconstant +ch+ 0)

;; 1. Upload macro 0 at PC 0: sets method=0xD00 incr=1, sends (param0 + 10) to 0xD00, sends (param1 + 20) to 0xD01
(upload-macro +ch+ 0 0
              (addi 2 0 0 #x1D00 0)     ; 0: maddr = 0xD00, incr = 1
              (addi 4 2 1 10 0)        ; 1: r2 = r1 + 10, send to 0xD00
              (alu 0 3 0 0 0 0)        ; 2: r3 = next param
              (addi 4 4 3 20 1)        ; 3: r4 = r3 + 20, send to 0xD01, exit
              (addi 1 0 0 0 0))        ; 4: delay slot nop

(call-macro +ch+ 0 5 7)
(check "first call emits methods and decodes 5 words"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(15 27 5))

;; 2. Second and third calls with different parameters reuse cached decodes (0 new misses)
(call-macro +ch+ 0 100 200)
(check "second call reuses decoded entries with new params"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(110 220 5))

(call-macro +ch+ 0 1 2)
(check "third call still zero new misses"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(11 22 5))

;; 3. Overwrite word 1 via LOAD_MME_INSTRUCTION_RAM with a new immediate (+100 instead of +10)
(mx-3d-method +ch+ (mxr :3d load-mme-instruction-ram-pointer) 1 0)
(mx-3d-method +ch+ (mxr :3d load-mme-instruction-ram) (addi 4 2 1 100 0) 0)

(call-macro +ch+ 0 5 7)
(check "overwritten word runs new semantics and re-decodes 1 slot"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(105 27 6))

;; 4. Re-upload the SAME word at PC 1: explicit invalidation drops the slot
(mx-3d-method +ch+ (mxr :3d load-mme-instruction-ram-pointer) 1 0)
(mx-3d-method +ch+ (mxr :3d load-mme-instruction-ram) (addi 4 2 1 100 0) 0)

(call-macro +ch+ 0 5 7)
(check "re-upload of identical word drops cached slot"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(105 27 7))

;; 5. Taken branch + delay slot macro at slot 1, PC 16: same methods in same order on repeat
(upload-macro +ch+ 1 16
              (addi 2 0 0 #x1D04 0)     ; 16: maddr = 0xD04, incr = 1
              (br 0 0 0 3 0)           ; 17: taken branch to 20
              (addi 4 0 0 31 0)        ; 18: delay slot -> 0xD04 = 31
              (addi 4 0 0 99 1)        ; 19: skipped
              (addi 4 0 0 42 1)        ; 20: target -> 0xD05 = 42, exit
              (addi 1 0 0 0 0))        ; 21: exit delay slot

(call-macro +ch+ 1 0)
(check "branch macro first call decodes 5 executed words"
       (list (mx-r3d +ch+ #xD04) (mx-r3d +ch+ #xD05) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(31 42 12))

(setf (mx-r3d +ch+ #xD04) 0 (mx-r3d +ch+ #xD05) 0)
(call-macro +ch+ 1 0)
(check "branch macro second call hits cache with identical methods"
       (list (mx-r3d +ch+ #xD04) (mx-r3d +ch+ #xD05) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(31 42 12))

;; 6. Channel reset invalidates the decode cache
(mx-macro-channel-reset +ch+)
(call-macro +ch+ 0 2 3)
(check "channel reset drops decode cache and re-decodes 5 words"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (isa.nvmme:mme-dc-misses *mx-mme*))
       '(102 23 17))

(when (> *fails* 0)
  (error "mme_cache: ~D check(s) failed" *fails*))
(format t "ALL PASS~%")
