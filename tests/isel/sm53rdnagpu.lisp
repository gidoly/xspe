;;;; sm53rdnagpu.lisp - SM53 programs both ways: SPIR-V on Vulkan and RDNA through ROCm (isel_sm53rdna_gpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SM53 programs the RDNA translator must take (RX-MUST of
;;;; tests/isel/sm53rx.lisp: integer code, guards, branches, loops, BRX),
;;;; translated by the SPIR-V
;;;; path (SM53XL, tests/isel/sm53xl.lisp, src/isel/spvxl.lisp) into
;;;; NAME.spv and by the ROCm host's generated translator (SM53RX,
;;;; src/isel/rdnaxl.lisp: the plans of :rdna-scalar as dwords of ISA.RDNA's
;;;; encoder) into NAME.co, and run on the interpreter (src/isa/sm53) for 64
;;;; invocations, as tests/isel/sm53gpu.lisp does: R0-R124, PR, CC and
;;;; KILLED in words 0-127 (random; PR with PT set; KILLED 0), what the interpreter leaves in them
;;;; in words 128-255 (NAME.want), banks 0 and 1 random (NAME.u0, NAME.u1).
;;;; tests/isel/rocmgpu.cmake runs the kernels through ROCm (hsarun.c) and
;;;; the modules on Vulkan (gpurun.c), each against the interpreter, and the
;;;; two result buffers against each other. NAME.co is the kernel's dwords
;;;; in a code object of our own (src/isa/rdna/elf.lisp, for the processor
;;;; the agent names): no assembler or linker is in the path.
;;;;
;;;; A program the RDNA translator refuses is printed with its reason and
;;;; not run; the test requires the ones of RX-MUST.

(in-package :isel)

(defvar *rg-dir* (symbol-value (find-symbol "*ROCMGPU-DIR*" :cl-user)))
(defvar *rg-seed* 20261207)
(defun rg-rnd (bits)
  "BITS random bits from the high 15 of each step of the generator"
  (let ((r 0))
    (loop repeat (ceiling bits 15)
          do (setq *rg-seed* (mod (+ (* *rg-seed* 1103515245) 12345) 2147483648)
                   r (logior (ash r 15) (ash *rg-seed* -16))))
    (ldb (byte bits 0) r)))

(defconstant +rg-n+ 64)
(defconstant +rg-bank-words+ 4096)

(defvar *rg-rdna* (make-sm53rx-xl))
;; the constant bus (two scalar values): a v_cndmask_b32 of two 32-bit SGPRs and a mask keeps the mask in
;; its SGPR (src2) and moves one of the others to a VGPR
(let ((x *rg-rdna*))
  (setf (sm53rx-count x) 0 (sm53rx-why x) 0 (sm53rx-vnext x) +rdnaxl-vtemp0+ (sm53rx-snext x) +rdnaxl-stemp0+)
  (destructuring-bind (lo hi) (rdnaxl-vop3-base "v_cndmask_b32" 3)
    (sm53rx-valu x lo hi 0 3 4 31 32 33))
  (let* ((n (sm53rx-count x)) (hi (aref (sm53rx-out x) (max 0 (- n 1))))
         (srcs (list (ldb (byte 9 0) hi) (ldb (byte 9 9) hi) (ldb (byte 9 18) hi))))
    (unless (and (= n 3) (= (third srcs) 32) (= (count-if (lambda (c) (>= c 256)) srcs) 1))
      (error "the constant bus: v_cndmask_b32's sources are ~S in ~D dwords" srcs n))
    (format t "constant bus: v_cndmask_b32 of s30, s31 and the mask s32 reads ~{~D~^, ~} after a v_mov_b32~%" srcs)))

(defvar *rg-spv* (make-sm53xl-xl))
(defvar *rg-warp* (isa.nvsass::make-sm53-warp))
(defvar *rg-cases* nil)

(defun rg-write (name ext words)
  (with-open-file (f (format nil "~A/~A.~A" *rg-dir* name ext) :direction :output
                                                               :element-type '(unsigned-byte 8) :if-exists :supersede)
    (map nil (lambda (w) (dotimes (b 4) (write-byte (ldb (byte 8 (* 8 b)) w) f))) words)))

(defun rg-inputs ()
  "64 invocations' input words: R0-R124 random (a few small), PR with PT, CC, KILLED 0"
  (loop for g below +rg-n+
        collect (append (loop for r below 125 collect (if (< (rg-rnd 3) 2) (rg-rnd 6) (rg-rnd 32)))
                        (list (logior #x80 (rg-rnd 7)) (rg-rnd 4) 0))))

(defun rg-run (words inputs)
  "WORDS on the interpreter for each of INPUTS -> the 128 words each leaves (sm53gpu.lisp's XG-RUN)"
  (let ((code #x10000) (out nil) (w *rg-warp*))
    (loop for word in words for i from 0
          do (with-isa (isa.nvsass::sm53) (set-mem 64 (+ code (* 8 i)) word)))
    (loop for base from 0 below +rg-n+ by 32
          do (dotimes (lane 32)
               (let ((cpu (aref (isa.nvsass::sm53-warp-lanes w) lane)) (in (nth (+ base lane) inputs)))
                 (dotimes (r 256) (setf (aref (isa.nvsass::sm53-r cpu) r) (if (< r 125) (nth r in) 0)))
                 (setf (isa.nvsass::sm53-pr cpu) (nth 125 in) (isa.nvsass::sm53-cc cpu) (nth 126 in))))
             (isa.nvsass::sm53-warp-start w #xFFFFFFFF code 0)
             (isa.nvsass::sm53-warp-run w 10000)
             (dotimes (lane 32)
               (let ((cpu (aref (isa.nvsass::sm53-warp-lanes w) lane)))
                 (unless (and (= (isa.nvsass::sm53-warp-exc w) 0) (= (isa.nvsass::sm53-done cpu) 1))
                   (error "the interpreter stopped: exc ~D, lane ~D done ~D" (isa.nvsass::sm53-warp-exc w) lane
                          (isa.nvsass::sm53-done cpu)))
                 (push (append (loop for r below 125 collect (aref (isa.nvsass::sm53-r cpu) r))
                               (list (isa.nvsass::sm53-pr cpu) (isa.nvsass::sm53-cc cpu) (isa.nvsass::sm53-killed cpu)))
                       out))))
    (reverse out)))

(defun rg-case (name items)
  "translate ITEMS' program both ways, run it on the interpreter, write the case; nil when RDNA refuses it"
  (let* ((words (rx-program items)) (x *rg-rdna*)
         (n (progn (loop for word in words for i from 0 do (setf (aref (sm53rx-code x) i) word))
                   (sm53rx-translate x (length words))))
         (dwords (loop for i below n collect (aref (sm53rx-out x) i))))
    (when (= n 0)
      (format t "~A: the RDNA translator refuses it: why ~D at word ~D (~(~A~))~%" name (sm53rx-why x)
              (sm53rx-fail-pc x)
              (if (< (sm53rx-fail-op x) 0) "no instruction"
                  (insn-name (nth (sm53rx-fail-op x) (isa-insn-list 'isa.nvsass::sm53)))))
      (return-from rg-case nil))
    (with-open-file (f (format nil "~A/~A.co" *rg-dir* name) :direction :output :element-type '(unsigned-byte 8)
                                                           :if-exists :supersede)
      (dolist (b (isa.rdna::rdna-code-object dwords :processor (symbol-value (find-symbol "*ROCMGPU-ISA*" :cl-user))
                                             :vgprs (sm53rx-vgprs x) :sgprs (sm53rx-sgprs x)))
        (write-byte b f)))
    (loop for word in words for i from 0 do (setf (aref (sm53xl-code *rg-spv*) i) word))
    (let ((m (sm53xl-translate *rg-spv* (length words) 0 1)))
      (when (= m 0) (error "~A: the SPIR-V translator refuses it: why ~D" name (sm53xl-why *rg-spv*)))
      (rg-write name "spv" (loop for i below m collect (aref (sm53xl-words *rg-spv*) i))))
    (dotimes (bank 2)
      (dotimes (i +rg-bank-words+) (setf (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)) (rg-rnd 32)))
      (rg-write name (if (= bank 0) "u0" "u1")
                (loop for i below +rg-bank-words+ collect (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)))))
    (let* ((inputs (rg-inputs)) (outputs (rg-run words inputs)))
      (rg-write name "in" (loop for in in inputs append in append (make-list 128 :initial-element 0)))
      (rg-write name "want" (loop for in in inputs for o in outputs append in append o)))
    (push (format nil "~A ~D ~8,'0X -1 0" name +rg-n+ #xFFFFFFFF) *rg-cases*)
    (format t "~A: ~D SM53 words, ~D RDNA dwords (~D VGPRs, ~D SGPRs)~%" name (length words) (length dwords)
            (sm53rx-vgprs x) (sm53rx-sgprs x))
    t))

(let ((taken nil) (programs (remove-if-not (lambda (p) (member (car p) (rx-must) :test #'string=)) (rx-programs))))
  (dolist (p programs)
    (when (rg-case (car p) (cdr p)) (push (car p) taken)))
  (dolist (m (rx-must))
    (unless (member m taken :test #'string=) (error "the RDNA translator refused ~A, which it must take" m)))
  (with-open-file (f (format nil "~A/cases" *rg-dir*) :direction :output :if-exists :supersede)
    (dolist (c (reverse *rg-cases*)) (format f "~A~%" c)))
  (format t "~D of ~D programs both ways~%" (length taken) (length programs)))
