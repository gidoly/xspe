;;;; place.lisp - the price of each guest instruction on the CPU host and on the GPU, for choosing where a program runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest that two hosts cover (the SPU: x86-64 through src/isel's :x86
;;;; table, SPIR-V through spuspv.lisp) runs each of its programs where it
;;;; costs less, the program priced whole (docs/rec.md, "Where a program
;;;; runs"). The prices of its instructions are build-time facts, so
;;;; DEFINE-PLACE-PRICES makes them tables indexed by the decoder's
;;;; instruction index; the run time only adds them up.
;;;;
;;;;   - on the CPU host, an instruction the recompiler covers costs its
;;;;     plan (:x86, its first variant's: the base assumptions'); one it does not is an
;;;;     interpreter call: the call sequence emit.lisp writes for one (its
;;;;     forms decoded and priced under the build's CPU model) and the
;;;;     operation the interpreter performs for it (cost-sem-entry of its
;;;;     semantics, under the generic CPU model: the dearest operation);
;;;;   - on the GPU, an instruction a SPIR-V covering covers costs that
;;;;     covering (:spv, the coverings' cost-units by name, under the build's
;;;;     GPU model); one none covers has no GPU price, and a program with
;;;;     one is not run on the GPU.
;;;;
;;;; The units are the cost models' (docs/cost.md): 1000 per cycle of
;;;; throughput on the CPU, 1000 per fadd issued by a warp on the GPU.

(in-package :rec)

(defconstant +place-none+ #xFFFFFFFF "no GPU price: no SPIR-V covering")

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun place-conditional-jump-p (name)
    "a Jcc with a relative target (not JMP, not JRCXZ-style loops)"
    (let ((n (symbol-name name)))
      (and (char= (char n 0) #\J) (not (string= (subseq n 0 3) "JMP"))
           (or (search ".REL8" n) (search ".REL32" n)))))

  (defun place-call-units (isa)
    "the price, under the build's CPU model, of the sequence emit.lisp writes
     to call the interpreter for one of ISA's instructions (rec-emit-fallback,
     its pc stored at ISA's width and place: DEFCONTROL), its bytes decoded
     form by form along the path where the instruction does not leave the
     block: a conditional jump in it is taken (it jumps over the way out)"
    (let* ((names (make-array isa.x86::+x86-forms+ :initial-element nil))
           (x (make-x86-insn)) (p 0) (units 0)
           (c (find-control isa)) (aw (getf c :addr-width))
           (*rec-pc-bytes* (cond ((<= aw 8) 1) ((<= aw 16) 2) ((<= aw 32) 4) (t 8)))
           (*rec-pc-at* (eval `(slot-offset ,isa ,(state-slot isa (car (getf c :pc)))))))
      (dolist (f (x86-form-list)) (setf (aref names (x86f-index f)) (x86f-name f)))
      (setq *rec-pos* 0 *rec-dirty* 0 *rec-exit* 0)
      (rec-emit-fallback 0 0 0 0)
      (loop while (< p *rec-pos*)
            do (let ((f (x86-decode *rec-code* p x)))
                 (when (< f 0) (error "place-call-units: emit.lisp's call sequence does not decode at ~D" p))
                 (incf units (or (isa.x86::x86-form-cost-units (aref names f))
                                 (error "place-call-units: the build's CPU cannot run ~A" (aref names f))))
                 (setq p (+ p (x86i-len x)
                            (if (place-conditional-jump-p (aref names f))
                                (let ((d (x86i-imm x)) (w (if (search ".REL8" (symbol-name (aref names f))) 8 32)))
                                  (if (logbitp (1- w) d) (- (ldb (byte w 0) d) (ash 1 w)) (ldb (byte w 0) d)))
                                0)))))
      (setq *rec-pos* 0)
      units))

  (defun place-interp-units (insn call)
    "INSN interpreted: CALL, and the dearest operation of its semantics"
    (+ call (cost-units (cost-sem-entry (insn-body insn) 'generic-cpu (insn-isa insn) insn)))))

(defmacro define-place-prices (isa &key x86 spv)
  "the tables *PLACE-X86* and *PLACE-SPV* of ISA's instructions by index,
   from forms evaluated at build time: X86 the :x86 table's plans
   ((name (cost guards writes assume) ...) ...: the first variant's cost,
   the base assumptions'), SPV the SPIR-V coverings ((name cost ...) ...,
   cost nil: none)"
  (let* ((insns (isa-insn-list isa))
         (n (1+ (reduce #'max (mapcar #'insn-index insns))))
         (call (place-call-units isa))
         (x86s (eval x86)) (spvs (eval spv))
         (xt (make-array n :initial-element 0))
         (st (make-array n :initial-element +place-none+)))
    (dolist (i insns)
      (let ((plan (first (second (assoc (insn-name i) x86s))))
            (cover (second (assoc (insn-name i) spvs))))
        (setf (aref xt (insn-index i)) (or plan (place-interp-units i call)))
        (when cover (setf (aref st (insn-index i)) cover))))
    `(progn
       (defconstant +place-call-units+ ,call "an interpreter call's sequence, on the build's CPU")
       (declaim (type (simple-array u32 (,n)) *place-x86* *place-spv*))
       (defparameter *place-x86* (make-array ,n :element-type '(unsigned-byte 32)
                                                :initial-contents ',(coerce xt 'list))
         "each instruction's price on the CPU host: its plan, or an interpreter call")
       (defparameter *place-spv* (make-array ,n :element-type '(unsigned-byte 32)
                                                :initial-contents ',(coerce st 'list))
         "each instruction's price on the GPU: its SPIR-V covering, or +place-none+"))))

;;; ---- a program priced whole, at run time -----------------------------------------------
;;;
;;; DEFINE-PLACEMENT (after DEFINE-LOCAL-CODE and DEFINE-PLACE-PRICES) makes
;;; the run time's half for a guest whose code is in its own memory. A
;;; *program* is what an instance runs from where its code was loaded
;;; (place-open: the entry) to where it ends (place-close: a stop, or a
;;; return out of it); its blocks are added as they are entered
;;; (place-block), each once. At its end the program is priced whole, the
;;; maintainer's rules (#devel, 02/12):
;;;
;;;   - per instance, at the parallelism N of the jobs that run the same
;;;     code (the job chain's count), with a fixed dispatch cost D: on the
;;;     CPU host the sum of its x86 prices; on the GPU (D + K x the sum of
;;;     its SPIR-V prices x ceil(N / W)) / N, W the GPU model's warp and K
;;;     the CPU units a GPU unit costs on this build's machines, plus the
;;;     window: the part of its local store it touched (its code's pages
;;;     and the pages written while it ran) taken to the GPU and back (K, D
;;;     and the window's cost measured once per GPU, tools/placecal);
;;;   - an instruction with no GPU price makes the program not run on the
;;;     GPU, and is named; the one that ended the program (its last stop or
;;;     return) is the shader's end, at no cost;
;;;   - the choice and both prices are said once per program; the CPU
;;;     host's code runs either way (no GPU runner exists yet), and when the
;;;     GPU was cheaper that is said.

;; K, D and the window are measured once per GPU (the maintainer's choice,
;; #74) by tools/placecal, on the machine named here.
;; K, CPU units per GPU unit, in millionths. A GPU unit is 1/1000 of an fadd
;; issued by one warp with the GPU full; a CPU unit 1/1000 of a cycle of one
;; core: f_cpu / F_gpu, 5.168 GHz / 2.01e11 warp-fadds/s = 0.02568.
(defconstant +place-k-ppm+ 25683)
;; D, a dispatch, in CPU units: its round trip, submit to fence, 64.0 us
(defconstant +place-dispatch-units+ 330637929)
;; the window, in CPU units: a 256 KiB local store host -> device -> host,
;; 1266 us, what a program pays per instance for the part of it the program
;; touches (its code's pages and every page written while it ran)
(defconstant +place-window-units+ 6544755200)
(defconstant +place-window-bytes+ 262144)

(defmacro define-placement (isa &key decode)
  "the run-time pricing of a program of ISA (its decoder DECODE: word ->
   instruction index), over the tables DEFINE-LOCAL-CODE and
   DEFINE-PLACE-PRICES made"
  (let* ((warp (getf (core::costm-props (core::find-cost-model *cost-gpu*)) :warp))
         (ninst (symbol-value '+lcode-instances+)) (nslots (symbol-value '+lcode-slots+))
         (insns (isa-insn-list isa)))
    (unless (integerp warp) (error "define-placement: the GPU model ~S gives no :warp" *cost-gpu*))
    `(progn
       (defconstant +place-warp+ ,warp)
       (declaim (type (simple-array u64 (,ninst)) *place-x86-sum* *place-spv-sum*)
                (type (simple-array u32 (,ninst)) *place-insns* *place-blocks* *place-entry*
                      *place-id* *place-off1* *place-off2* *place-op1* *place-op2*)
                (type (simple-array u64 (,ninst)) *place-pages*)
                (type (simple-array u32 (,nslots)) *place-seen*)
                (type (simple-array u64 (4096)) *place-said*)
                (type u32 *place-next*))
       (defparameter *place-x86-sum* (make-array +lcode-instances+ :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *place-spv-sum* (make-array +lcode-instances+ :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *place-insns* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *place-blocks* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *place-entry* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *place-id* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0)
         "the instance's open program (0: none)")
       ;; the first two instructions with no GPU price: one may be the program's end
       (defparameter *place-off1* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *place-off2* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *place-op1* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element +place-none+))
       (defparameter *place-op2* (make-array +lcode-instances+ :element-type '(unsigned-byte 32) :initial-element +place-none+))
       (defparameter *place-pages* (make-array +lcode-instances+ :element-type '(unsigned-byte 64) :initial-element 0)
         "the pages of the blocks the instance's program ran")
       (defparameter *place-seen* (make-array +lcode-slots+ :element-type '(unsigned-byte 32) :initial-element 0)
         "the program that counted each block")
       (defparameter *place-said* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
         "the programs already said (a key of their entry, size, prices, parallelism, end and window; 0: none)")
       (defparameter *place-next* 1 "the next program's number")

       (defun place-name (op)
         "say instruction OP's name"
         (declare (type u32 op))
         (case op
           ,@(loop for i in insns
                   collect `(,(insn-index i) (host-write-string ,(string-downcase (symbol-name (insn-name i))))))
           (t (host-write-string "an invalid word")))
         nil)

       (defun place-open (inst pc)
         "instance INST starts a program at PC"
         (declare (type u32 inst pc))
         (setf (aref *place-id* inst) *place-next*
               (aref *place-pages* inst) 0 (aref *lcode-touched* inst) 0
               (aref *place-entry* inst) pc
               (aref *place-x86-sum* inst) 0 (aref *place-spv-sum* inst) 0
               (aref *place-insns* inst) 0 (aref *place-blocks* inst) 0
               (aref *place-op1* inst) +place-none+ (aref *place-op2* inst) +place-none+)
         (setq *place-next* (if (= *place-next* #xFFFFFFFF) 1 (+ *place-next* 1)))
         nil)

       (defun place-block (inst slot pc)
         "block SLOT, at PC, entered by INST's open program: its prices added, once"
         (declare (type u32 inst slot pc))
         (let ((id (aref *place-id* inst)))
           (unless (or (= id 0) (= (aref *place-seen* slot) id))
             (setf (aref *place-seen* slot) id)
             (let ((at (aref *lcode-at* slot)))
               (declare (type u32 at))
               (dotimes (i (aref *lcode-len* slot))
                 (let ((op (,decode (aref *lcode-pool* (+ at i)))))
                   (declare (type (signed-byte 32) op))
                   (if (< op 0)
                       (place-no-gpu inst +place-none+ (logand (+ pc (* +lcode-insn-bytes+ i)) +lcode-addr-mask+))
                       (let ((s (aref *place-spv* op)))
                         (setf (aref *place-x86-sum* inst) (wrap 64 (+ (aref *place-x86-sum* inst) (aref *place-x86* op))))
                         (if (= s +place-none+)
                             (place-no-gpu inst op (logand (+ pc (* +lcode-insn-bytes+ i)) +lcode-addr-mask+))
                             (setf (aref *place-spv-sum* inst) (wrap 64 (+ (aref *place-spv-sum* inst) s)))))))))
             (setf (aref *place-insns* inst) (+ (aref *place-insns* inst) (aref *lcode-len* slot))
                   (aref *place-blocks* inst) (+ (aref *place-blocks* inst) 1)
                   (aref *place-pages* inst) (logior (aref *place-pages* inst)
                                                     (lcode-range-pages pc (* +lcode-insn-bytes+ (aref *lcode-len* slot)))))))
         nil)

       (defun place-no-gpu (inst op at)
         "instruction OP at AT of INST's program has no GPU price"
         (declare (type u32 inst op at))
         (cond ((= (aref *place-op1* inst) +place-none+)
                (setf (aref *place-op1* inst) op (aref *place-off1* inst) at))
               ((= (aref *place-op2* inst) +place-none+)
                (setf (aref *place-op2* inst) op (aref *place-off2* inst) at)))
         nil)

       (defun place-said-p (key)
         "was the program of KEY said? (it is now)"
         (declare (type u64 key))
         (let ((s (logand key 4095)) (k (if (= key 0) 1 key)))
           (declare (type u32 s) (type u64 k))
           (loop
             (let ((x (aref *place-said* s)))
               (when (= x k) (return t))
               (when (= x 0) (setf (aref *place-said* s) k) (return nil)))
             (setq s (logand (+ s 1) 4095)))))

       (defun place-window (inst)
         "the bytes of INST's local store its program touched: its code's
          pages and the pages written while it ran"
         (declare (type u32 inst))
         (* (logcount (logior (aref *place-pages* inst) (aref *lcode-touched* inst)))
            (ash 1 +lcode-page-shift+)))

       (defun place-gpu-units (inst n window)
         "INST's program on the GPU, per instance at parallelism N, its
          window WINDOW bytes, in CPU units"
         (declare (type u32 inst n window))
         (+ (floor (+ +place-dispatch-units+
                      (* (floor (* (aref *place-spv-sum* inst) +place-k-ppm+) 1000000)
                         (floor (+ n (- +place-warp+ 1)) +place-warp+)))
                   n)
            (floor (* +place-window-units+ window) +place-window-bytes+)))

       (defun place-close (inst n end)
         "INST's program ended at the instruction at END, N instances of its
          code in its job chain: priced whole and said, once per program ->
          1 when the GPU would be cheaper, else 0 (the CPU host's code runs
          either way)"
         (declare (type u32 inst n end))
         (if (= (aref *place-id* inst) 0)
             0
             (let* ((n (max n 1))
                    (op (if (and (/= (aref *place-op1* inst) +place-none+) (= (aref *place-off1* inst) end))
                            (aref *place-op2* inst) (aref *place-op1* inst)))
                    (off (if (and (/= (aref *place-op1* inst) +place-none+) (= (aref *place-off1* inst) end))
                             (aref *place-off2* inst) (aref *place-off1* inst)))
                    (x86 (aref *place-x86-sum* inst))
                    (on-gpu (= op +place-none+))
                    (window (place-window inst))
                    (gpu (if on-gpu (place-gpu-units inst n window) 0))
                    (cheaper (if (and on-gpu (< gpu x86)) 1 0))
                    (key (wrap 64 (* (logxor (ash (aref *place-entry* inst) 32) (aref *place-insns* inst)
                                             (wrap 64 (* x86 #x9E3779B97F4A7C15))
                                             (wrap 64 (* (logior (ash n 20) end) #xC2B2AE3D27D4EB4F))
                                             (wrap 64 (* window #xD6E8FEB86659FD93)))
                                     #x100000001B3))))
               (declare (type u32 op off n window) (type u64 x86 gpu key) (type (unsigned-byte 1) cheaper))
               (setf (aref *place-id* inst) 0)
               (unless (place-said-p key)
                 (host-write-string "place: program at ") (host-write-hex (aref *place-entry* inst) 5)
                 (host-write-string ", ") (host-write-udec (aref *place-insns* inst))
                 (host-write-string " instructions in ") (host-write-udec (aref *place-blocks* inst))
                 (host-write-string " blocks: x86 ") (host-write-udec x86)
                 (if on-gpu
                     (progn (host-write-string ", gpu ") (host-write-udec gpu)
                            (host-write-string " per instance at ") (host-write-udec n)
                            (host-write-string " (K ") (host-write-udec +place-k-ppm+)
                            (host-write-string " ppm, dispatch ") (host-write-udec +place-dispatch-units+)
                            (host-write-string ", a window of ") (host-write-udec window)
                            (host-write-string " bytes ") (host-write-udec (floor (* +place-window-units+ window) +place-window-bytes+))
                            (host-write-string "; measured on an RX 6700 XT)"))
                     (progn (host-write-string ", not on the gpu: ") (place-name op)
                            (host-write-string " at ") (host-write-hex off 5)))
                 (if (= cheaper 1)
                     (host-write-string ": the gpu is cheaper; no gpu runner yet, x86 runs")
                     (host-write-string ": x86"))
                 (host-newline))
               cheaper))))))
