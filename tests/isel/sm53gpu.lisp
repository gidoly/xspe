;;;; sm53gpu.lisp - differential GPU tests: SM53 programs through the interpreter and through SPIR-V (isel_sm53spv_gpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The programs of sm53xl.lisp, each translated by the generated
;;;; translator (src/isel/spvxl.lisp) in the harness mode (a compute shader
;;;; on a storage buffer) and run on the interpreter (src/isa/sm53, two warps
;;;; of 32 lanes) for 64 invocations. Each invocation has 256 words: R0-R124,
;;;; PR, CC and KILLED in words 0-127 (random; PR with PT set, as the
;;;; hardware keeps it; KILLED 0, as a lane starts), what the interpreter
;;;; leaves in them in words 128-255.
;;;; tests/isel/gpurun.c (rsxgpu.cmake's runner) runs the modules on the
;;;; device and compares the words bit for bit (ABS -1). The constant banks 0
;;;; and 1 are random, their first 16 KiB in NAME.u0 and NAME.u1 (set 1,
;;;; bindings 0 and 1). The same file writes the modules for spirv-val
;;;; (isel_sm53spv_val, usseval.cmake with Vulkan 1.2), whichever of the two
;;;; directory variables is bound; for spirv-val also each program's module
;;;; with no harness, and with MaximallyReconvergesKHR. SM53XLA's programs
;;;; (hle's float policy) run the same way: MUFU at its special values, where
;;;; the device's GLSL.std.450 functions are exact [GLSL450R17] (LG2(0) =
;;;; -inf), and FFMA as the rounded product, then the rounded sum, on
;;;; products that are exact. KIL's programs (XLK-PROGRAMS) end some lanes
;;;; with KILLED set, which the harness writes out; for spirv-val their
;;;; stage is a fragment stage, whose end discards (OpKill). SM53XLF's programs (the fused hosts) are FFMA
;;;; as OpFmaKHR on the random inputs, bit for bit; gpurun runs them where
;;;; the device has shaderFmaFloat32 [SPVFMA]. The control flow programs diverge: each lane takes its branches
;;;; from its own random inputs, as the lanes of a warp do in the interpreter.
;;;; For spirv-val also SM53IO's stage programs (step 9f) with their
;;;; interfaces, the ones it translates (io-unmapped is refused).

(in-package :isel)

(defvar *xg-seed* 20261206)
(defun xg-rnd (bits)
  (let ((r 0))
    (loop for i below (ceiling bits 31)
          do (setq *xg-seed* (mod (+ (* *xg-seed* 1103515245) 12345) 2147483648)
                   r (logior (ash r 31) *xg-seed*)))
    (ldb (byte bits 0) r)))

(defconstant +xg-n+ 64)
(defconstant +xg-bank-words+ 4096)
(defvar *xg-x* (make-sm53xl-xl))
(defvar *xg-xa* (make-sm53xla-xl))
(defvar *xg-xf* (make-sm53xlf-xl))
(defvar *xg-warp* (isa.nvsass::make-sm53-warp))
(defvar *xg-cases* nil)

(defun xg-write (name ext words)
  (file-out-words (format nil "~A.~A" name ext) words))

(defun xg-inputs ()
  "64 invocations' input words: R0-R124 random (a few small, for the shifts and compares), PR with PT, CC,
   KILLED 0"
  (loop for g below +xg-n+
        collect (append (loop for r below 125 collect (if (< (xg-rnd 3) 2) (xg-rnd 6) (xg-rnd 32)))
                        (list (logior #x80 (xg-rnd 7)) (xg-rnd 4) 0))))

(defun xg-run (words inputs)
  "WORDS on the interpreter for each of INPUTS -> the 128 words each leaves"
  (let ((code #x10000) (out nil) (w *xg-warp*))
    (loop for word in words for i from 0
          do (with-isa (isa.nvsass::sm53) (set-mem 64 (+ code (* 8 i)) word)))
    (loop for base from 0 below +xg-n+ by 32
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

(defun xg-translate (any n harness)
  "the program in the code of *XG-X* (ANY nil), *XG-XA* (ANY t) or *XG-XF* (ANY :fma), N words, translated ->
   its words, or (values nil why pc op)"
  (case any
    ((nil)
      (let ((m (sm53xl-translate *xg-x* n 0 harness)))
        (if (= m 0)
            (values nil (sm53xl-why *xg-x*) (sm53xl-fail-pc *xg-x*) (sm53xl-fail-op *xg-x*))
            (loop for i below m collect (aref (sm53xl-words *xg-x*) i)))))
    (:fma
      (let ((m (sm53xlf-translate *xg-xf* n 0 harness)))
        (if (= m 0)
            (values nil (sm53xlf-why *xg-xf*) (sm53xlf-fail-pc *xg-xf*) (sm53xlf-fail-op *xg-xf*))
            (loop for i below m collect (aref (sm53xlf-words *xg-xf*) i)))))
    (t
      (let ((m (sm53xla-translate *xg-xa* n 0 harness)))
        (if (= m 0)
            (values nil (sm53xla-why *xg-xa*) (sm53xla-fail-pc *xg-xa*) (sm53xla-fail-op *xg-xa*))
            (loop for i below m collect (aref (sm53xla-words *xg-xa*) i)))))))

(defun xg-reconverge (any on)
  "set the reconvergence switch (ON 0 or 1) of the translator that ANY names (XG-TRANSLATE)"
  (case any
    ((nil) (setf (sm53xl-reconverge *xg-x*) on))
    (:fma (setf (sm53xlf-reconverge *xg-xf*) on))
    (t (setf (sm53xla-reconverge *xg-xa*) on))))

(defun xg-case (name items &optional kind)
  "translate ITEMS' program from word 0 in the harness (by SM53XLA when KIND is t, by SM53XLF when it is :fma,
   by SM53XL else; :kil a KIL program, whose stage for spirv-val is a fragment stage), run it on the
   interpreter, write the case"
  (let ((words (xl-program items)) (any (if (eq kind :kil) nil kind)))
    (loop for word in words for i from 0
          do (setf (aref (case any ((nil) (sm53xl-code *xg-x*)) (:fma (sm53xlf-code *xg-xf*)) (t (sm53xla-code *xg-xa*)))
                         i)
                   word))
    (multiple-value-bind (out why pc op) (xg-translate any (length words) 1)
      (unless out (error "~A: not translated: why ~D at word ~D (op ~D)" name why pc op))
      (xg-write name "spv" out)
      (format t "~A: ~D words~%" name (length out)))
    ;; for spirv-val, the module of the stage with no harness too
    (when (boundp '*usseval-dir*)
      (when (eq kind :kil) (setf (sm53xl-stage *xg-x*) (gfx-code shade-stage fragment)))
      (multiple-value-bind (out why) (xg-translate any (length words) 0)
        (unless out (error "~A: not translated as a stage: why ~D" name why))
        (xg-write (concatenate 'string name "-stage") "spv" out))
      (xg-reconverge any 1)
      (multiple-value-bind (out why) (xg-translate any (length words) 0)
        (xg-reconverge any 0)
        (unless out (error "~A: not translated with reconvergence: why ~D" name why))
        (xg-write (concatenate 'string name "-reconverge") "spv" out))
      (setf (sm53xl-stage *xg-x*) (gfx-code shade-stage vertex)))
    ;; banks 0 and 1: random words, the same in the interpreter's banks and the uniform buffers
    (dotimes (bank 2)
      (dotimes (i +xg-bank-words+) (setf (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)) (xg-rnd 32)))
      (xg-write name (if (= bank 0) "u0" "u1")
                (loop for i below +xg-bank-words+ collect (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)))))
    (let* ((inputs (xg-inputs)) (outputs (xg-run words inputs)))
      (xg-write name "in" (loop for in in inputs append in append (make-list 128 :initial-element 0)))
      (xg-write name "want" (loop for in in inputs for o in outputs append in append o)))
    (push (format nil "~A ~D ~8,'0X -1 0" name +xg-n+ #xFFFFFFFF) *xg-cases*)))

(dolist (p (xl-programs)) (xg-case (car p) (cdr p)))
(dolist (p (xlk-programs)) (xg-case (car p) (cdr p) :kil))
(dolist (p (xla-programs)) (xg-case (car p) (cdr p) t))
(dolist (p (xlf-programs)) (xg-case (car p) (cdr p) :fma))

;; LDC at an index read at run time (the array's tile, gpuxl.lisp): SM53IO's program in the harness, its constant
;; banks through a storage table of 18 banks (NAME.st, set 1 binding 2; gpurun binds it), as a draw's. Bank b's
;; size is random (bank 7's 0, a bank not bound), and its words; the interpreter's banks hold the same words, 0
;; past each size and in banks 18 to 31, which the module reads as 0. The indices come from the random registers:
;; a word past its bank's size, a word wrapped to 14 bits (an offset of -4 at R1 = 0), a bank past 17 (DYN),
;; and a pair. (A byte or a halfword from a register has no plan yet.)
(defvar *xg-ldc* (make-sm53io-xl))

(defun xl-ldc-programs ()
  (list
   (cons "ldc-reg"
         '((lop32i :rd 1 :ra 0 :imm32 #x7FFC :op 0)
           (ldc :rd 20 :ra 1 :bank 3 :offset 16 :size 4)
           (ldc :rd 21 :ra 1 :bank 17 :offset #xFFFC :size 4)
           (lop32i :rd 2 :ra 2 :imm32 #x001F1FFF :op 0)
           (ldc :rd 22 :ra 2 :bank 2 :offset 0 :size 4 :dyn 1)
           (ldc :rd 25 :ra 1 :bank 7 :offset 0 :size 4)
           (ldc :rd 26 :ra 1 :bank 0 :offset 0 :size 5)
           (exit)))))

(defun xg-ldc-case (name items)
  "ITEMS' program translated by SM53IO in the harness, with its storage table; run on the interpreter; the case"
  (let ((words (xl-program items)) (x *xg-ldc*) (cb isa.nvsass:*sm53-cb*))
    (loop for word in words for i from 0 do (setf (aref (sm53io-code x) i) word))
    (setf (sm53io-array-base x) 0)
    (let ((m (sm53io-translate x (length words) 0 1)))
      (when (= m 0)
        (error "~A: not translated: why ~D at word ~D (op ~D)" name (sm53io-why x) (sm53io-fail-pc x) (sm53io-fail-op x)))
      (unless (= (sm53io-bank-mask x) #x3FFFF)
        (error "~A: the module reads the banks ~X, not the 18" name (sm53io-bank-mask x)))
      (xg-write name "spv" (loop for i below m collect (aref (sm53io-words x) i)))
      (format t "~A: ~D words~%" name m))
    (dotimes (i (length cb)) (setf (aref cb i) 0))
    (let ((table nil) (data nil) (next 36))
      (dotimes (b 18)
        (let ((size (if (= b 7) 0 (+ 1 (xg-rnd 12)))))
          (push next table)
          (push size table)
          (dotimes (w size)
            (let ((v (xg-rnd 32)))
              (push v data)
              (setf (aref cb (+ (* b 16384) w)) v)))
          (incf next size)))
      (xg-write name "st" (append (reverse table) (reverse data))))
    ;; the uniform banks: the module declares none
    (xg-write name "u0" (make-list 4 :initial-element 0))
    (xg-write name "u1" (make-list 4 :initial-element 0))
    (let* ((inputs (xg-inputs)) (outputs (xg-run words inputs)))
      (xg-write name "in" (loop for in in inputs append in append (make-list 128 :initial-element 0)))
      (xg-write name "want" (loop for in in inputs for o in outputs append in append o)))
    (push (format nil "~A ~D ~8,'0X -1 0" name +xg-n+ #xFFFFFFFF) *xg-cases*)))

(dolist (p (xl-ldc-programs)) (xg-ldc-case (car p) (cdr p)))

(defvar *xg-io* (make-sm53io-xl))
;; Each invocation reads its opposite lane after the group barrier.
(let* ((x (make-sm53io-xl))
       (words (isa.nvsass::sm53-program
               '((isa.nvsass::s2r :rd 0 :sr #x21)
                 (isa.nvsass::shl-i :rd 1 :ra 0 :imm 2)
                 (isa.nvsass::sts :rd 0 :ra 1 :offset 0 :size 4)
                 (isa.nvsass::bar :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                 (isa.nvsass::lop32i :rd 3 :ra 1 :imm32 252 :op 2)
                 (isa.nvsass::lds :rd 2 :ra 3 :offset 0 :size 4)
                 (isa.nvsass::stg :rd 2 :ra 1 :offset 4096 :size 4 :e 0)
                 (isa.nvsass::exit)))))
  (shade-iface-reset (sm53io-iface x) (gfx-code shade-stage compute))
  (shade-iface-input (sm53io-iface x) 0 (gfx-code shade-slot local-id) 0 0)
  (setf (aref (sm53io-in-map x) #x21) 1 (sm53io-stage x) (gfx-code shade-stage compute)
        (sm53io-cs-x x) 64 (sm53io-cs-lds x) 64)
  (dotimes (i (length words)) (setf (aref (sm53io-code x) i) (aref words i)))
  (let ((m (sm53io-translate x (length words) 0 0)))
    (unless (and (> m 0) (= (sm53io-win-written x) 1))
      (error "compute window store missing, reason ~D" (sm53io-why x)))
    (xg-write "cs_shared" "spv" (loop for i below m collect (aref (sm53io-words x) i))))
  ;; Fragment stage (stage 1) must refuse BAR with +gpuxl-why-flow+ (reason 3).
  (let ((fx (make-sm53io-xl))
        (fwords (isa.nvsass::sm53-program
                 '((isa.nvsass::bar :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                   (isa.nvsass::exit)))))
    (shade-iface-reset (sm53io-iface fx) (gfx-code shade-stage fragment))
    (setf (sm53io-stage fx) (gfx-code shade-stage fragment))
    (dotimes (i (length fwords)) (setf (aref (sm53io-code fx) i) (aref fwords i)))
    (let ((fm (sm53io-translate fx (length fwords) 0 0)))
      (unless (= fm 0)
        (error "sm53 bar in fragment stage must be refused, got ~D words" fm))
      (unless (= (sm53io-why fx) +gpuxl-why-flow+)
        (error "sm53 bar in fragment stage refused with reason ~D, want ~D" (sm53io-why fx) +gpuxl-why-flow+))))
  ;; The storage table has one 256-byte window at guest address 4096.
  (let ((header (append (make-list 310 :initial-element 0) '(1 0 4096 0 256 316))))
    (xg-write "cs_shared" "st" (append header (make-list 64 :initial-element #xFFFFFFFF)))
    (xg-write "cs_shared" "st.want" (append header (loop for i below 64 collect (- 63 i)))))
  (dolist (ext '("u0" "u1" "in" "want")) (xg-write "cs_shared" ext '(0 0 0 0)))
  (push "cs_shared 64 00000000 -1 0" *xg-cases*))

(when (boundp '*usseval-dir*)
  (dolist (p (xl-io-programs))
    (let* ((a (xl-program (third p))) (b (and (fourth p) (xl-program (fourth p)))) (x *xg-io*))
      (xl-io-setup x (second p))
      (loop for word in (append a b) for i from 0 do (setf (aref (sm53io-code x) i) word))
      (setf (sm53io-parts x) (if b 2 1)
            (aref (sm53io-part-entry x) 0) 0 (aref (sm53io-part-end x) 0) (length a)
            (aref (sm53io-part-entry x) 1) (length a) (aref (sm53io-part-end x) 1) (+ (length a) (length b)))
      (let ((m (sm53io-translate-parts x 0)))
        (unless (= m 0)
          (xg-write (first p) "spv" (loop for i below m collect (aref (sm53io-words x) i))))))))

(file-out-text "cases" (with-output-to-string (f) (dolist (c (reverse *xg-cases*)) (format f "~A~%" c))))
(format t "~D cases written~%" (length *xg-cases*))
