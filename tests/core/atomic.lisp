;;;; atomic.lisp - DEFINSN :atomic facts and derived atomic-strategy across x86-64, A64, RV64G and PPC64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors

(in-package :core)

(defun fmt-strat (st)
  (cond
    ((null st) "none")
    ((member (getf st :kind) '(:direct :direct-clr))
     (let ((pref (getf (getf st :spec) :prefix)))
       (format nil "~(~A ~A~@[ ~S~]~@[ prefix=~A~]~@[ fence=~A~]~)"
               (getf st :kind) (insn-name (getf st :insn)) (getf st :fields) pref (getf st :fence))))
    ((eq (getf st :kind) :cas-loop)
     (let ((pref (getf (getf st :spec) :prefix)))
       (format nil "~(~A ~D ~A~@[ ~S~]~@[ prefix=~A~]~@[ fence=~A~]~)"
               (getf st :kind) (getf st :width) (insn-name (getf st :insn))
               (getf st :fields) pref (getf st :fence))))
    (t
     (format nil "~(~A ~D ~A~@[ ~S~]/~A~@[ ~S~]~@[ fence=~A~]~)"
             (getf st :kind) (getf st :width)
             (insn-name (getf st :ll)) (getf st :ll-fields)
             (insn-name (getf st :sc)) (getf st :sc-fields)
             (getf st :fence)))))

(defun show-matrix (label isa features ops widths &optional (order :seq-cst))
  (format t "~A (~(~A~)):~%" label order)
  (dolist (op ops)
    (format t "  ~(~A~):~{ ~D=~A~}~%" op
            (loop for w in widths
                  collect w
                  collect (fmt-strat (atomic-strategy isa :op op :width w :order order :features features))))))

;; 1. A64 ARMv8.0 (no :lse, no :lse2): LL/SC for RMW/CAS and 128-bit load/store; LDAR/STLR for acquire/release
(show-matrix "a64-v8.0" 'isa.a64::a64 '() '(:load :store :cas :add :and :or :xor :swap) '(8 16 32 64 128))
(show-matrix "a64-v8.0" 'isa.a64::a64 '() '(:load :store) '(8 16 32 64) :acquire)
(show-matrix "a64-v8.0" 'isa.a64::a64 '() '(:load :store) '(8 16 32 64) :release)

;; 2. A64 ARMv8.1 (:lse, active a78c model): single-instruction CASAL/LDADDAL/LDCLRAL/LDSETAL/LDEORAL/SWPAL/CASPAL
(show-matrix "a64-lse" 'isa.a64::a64 :model '(:load :store :cas :add :and :or :xor :swap :smax :umin) '(8 16 32 64 128))

;; 3. A64 ARMv8.4 (:lse :lse2): 128-bit aligned load/store becomes direct LDP/STP; unaligned 128-bit refused
(show-matrix "a64-lse2" 'isa.a64::a64 '(:lse :lse2) '(:load :store :cas) '(64 128))
(format t "a64-lse2 unaligned-128 load: ~A~%"
        (fmt-strat (atomic-strategy 'isa.a64::a64 :op :load :width 128 :align 8 :order :relaxed :features '(:lse :lse2))))

;; 4. RV64G (:a): direct RCsc AMOs at 32/64, LR/SC for 32/64 CAS, subword 32-bit LR/SC for 8/16
(show-matrix "rv64g" 'isa.rv64::rv64 :model '(:load :store :cas :add :and :or :xor :swap :smax :umin) '(8 16 32 64))
(show-matrix "rv64i" 'isa.rv64::rv64 '(:i) '(:load :store :add) '(32 64) :relaxed)

;; 5. PPC64: cell (PowerISA 2.02) vs ppc64le (POWER8+ :isa207 with 128-bit lq/stq and lqarx/stqcx.)
(show-matrix "ppc64-cell" 'isa.ppc::ppu :model '(:load :store :cas :add :swap) '(8 16 32 64 128))
(let ((p8 (isa.ppc::ppu-isa 'isa.ppc::ppc64le)))
  (show-matrix "ppc64-isa207" p8 :model '(:load :store :cas :add :swap) '(64 128))
  (format t "ppc64-isa207 unaligned-128 load: ~A~%"
          (fmt-strat (atomic-strategy p8 :op :load :width 128 :align 8 :order :relaxed :features :model)))
  ;; Verify lq/stq and lqarx/stqcx. execute atomically across both 64-bit halves (modifying lo breaks reservation)
  (let* ((cpu (isa.ppc::make-ppu))
         (gprs (isa.ppc::ppu-gpr cpu))
         (addr #x20000)
         (f-stq (insn-fn (find-insn p8 'isa.ppc::stq)))
         (f-lq (insn-fn (find-insn p8 'isa.ppc::lq)))
         (f-lqarx (insn-fn (find-insn p8 'isa.ppc::lqarx)))
         (f-stqcx (insn-fn (find-insn p8 'isa.ppc::stqcx.)))
         (f-std (insn-fn (find-insn p8 'isa.ppc::std)))
         (w-stq (isa-encode p8 'isa.ppc::stq :rs 4 :ra 9 :ds 0))
         (w-lq (isa-encode p8 'isa.ppc::lq :rt 6 :ra 9 :dq 0))
         (w-lqarx (isa-encode p8 'isa.ppc::lqarx :rt 6 :ra 0 :rb 9))
         (w-stqcx (isa-encode p8 'isa.ppc::stqcx. :rs 4 :ra 0 :rb 9))
         (w-std-lo (isa-encode p8 'isa.ppc::std :rs 10 :ra 9 :ds 0)))
    (setf (aref gprs 9) addr (aref gprs 4) #x1122334455667788 (aref gprs 5) #x99AABBCCDDEEFF00)
    (funcall f-stq cpu w-stq)
    (funcall f-lq cpu w-lq)
    (unless (and (= (aref gprs 6) #x1122334455667788) (= (aref gprs 7) #x99AABBCCDDEEFF00))
      (error "lq/stq round-trip failed: got ~X ~X" (aref gprs 6) (aref gprs 7)))
    ;; Uncontested lqarx/stqcx. succeeds and updates both halves
    (funcall f-lqarx cpu w-lqarx)
    (setf (aref gprs 4) #xAAAAAAAAAAAAAAAA (aref gprs 5) #xBBBBBBBBBBBBBBBB)
    (funcall f-stqcx cpu w-stqcx)
    (let ((ok1 (/= (logand (ldb (byte 4 28) (isa.ppc::ppu-cr cpu)) 2) 0)))
      (funcall f-lq cpu w-lq)
      (unless (and ok1 (= (aref gprs 6) #xAAAAAAAAAAAAAAAA) (= (aref gprs 7) #xBBBBBBBBBBBBBBBB))
        (error "uncontested lqarx/stqcx. failed: ok=~S got ~X ~X" ok1 (aref gprs 6) (aref gprs 7)))
      ;; Modifying only the low doubleword between lqarx and stqcx. must break the reservation
      (funcall f-lqarx cpu w-lqarx)
      (setf (aref gprs 10) #xDEAD0000BEEF0001)
      (funcall f-std cpu w-std-lo)
      (setf (aref gprs 4) #x1111111111111111 (aref gprs 5) #x2222222222222222)
      (funcall f-stqcx cpu w-stqcx)
      (let ((ok2 (/= (logand (ldb (byte 4 28) (isa.ppc::ppu-cr cpu)) 2) 0)))
        (funcall f-lq cpu w-lq)
        (let ((kept (and (= (aref gprs 6) #xAAAAAAAAAAAAAAAA) (= (aref gprs 7) #xDEAD0000BEEF0001))))
          (unless (and (not ok2) kept)
            (error "lo-modified lqarx/stqcx. did not abort cleanly: ok2=~S got ~X ~X" ok2 (aref gprs 6) (aref gprs 7)))
          (format t "ppc64-isa207 lqarx/stqcx.: uncontested=~A lo-modified=~A preserved=~A~%" ok1 ok2 kept))))))

;; 6. x86-64: TSO loads/stores, locked RMWs, CAS-loop fallback, AVX 128-bit move before lock cmpxchg16b,
;;    and EVEX :no-mask write-mask condition
(show-matrix "x86-v1" 'isa.x86::x86 '(:sse :sse2) '(:load :store :cas :add :swap :and) '(8 16 32 64 128))
(show-matrix "x86-v1" 'isa.x86::x86 '(:sse :sse2) '(:load :store) '(8 16 32 64) :acquire)
(show-matrix "x86-v1" 'isa.x86::x86 '(:sse :sse2) '(:load :store) '(8 16 32 64) :release)
(show-matrix "x86-v2" 'isa.x86::x86 '(:sse :sse2 :cx16) '(:load :store :cas :add) '(64 128))
(show-matrix "x86-v3" 'isa.x86::x86 '(:sse :sse2 :cx16 :avx) '(:load :store :cas) '(64 128))
(show-matrix "x86-v3" 'isa.x86::x86 '(:sse :sse2 :cx16 :avx) '(:load :store) '(128) :acquire)
(show-matrix "x86-v3" 'isa.x86::x86 '(:sse :sse2 :cx16 :avx) '(:load :store) '(128) :release)
(format t "x86-v3 unaligned-128 load: ~A~%"
        (fmt-strat (atomic-strategy 'isa.x86::x86 :op :load :width 128 :align 8 :order :relaxed
                                    :features '(:sse :sse2 :cx16 :avx))))

;; EVEX :no-mask guard: masked=nil includes EVEX 128-bit moves; masked=t rejects all :no-mask forms
(let* ((feats '(:sse :sse2 :cx16 :avx :avx512f :avx512vl))
       (unmasked (isa-atomic-insns 'isa.x86::x86 :op :load :width 128 :features feats :masked nil))
       (masked (isa-atomic-insns 'isa.x86::x86 :op :load :width 128 :features feats :masked t))
       (has-evex (lambda (rows) (some (lambda (r) (getf (fourth r) :no-mask)) rows))))
  (unless (and (funcall has-evex unmasked) (not (funcall has-evex masked)))
    (error ":no-mask filter failed: unmasked=~D masked=~D" (length unmasked) (length masked)))
  (format t "x86-v4 128-bit load forms: unmasked=~D masked=~D (evex-no-mask filtered=~D)~%"
          (length unmasked) (length masked) (- (length unmasked) (length masked))))

;; 7. Real x86 cost model pricing: plain aligned 128-bit move is strictly cheaper than cmpxchg16b
(let* ((x86-cost (lambda (insn spec)
                   (declare (ignore spec))
                   (or (isa.x86::x86-form-cost-units (insn-name insn)) 9999)))
       (mov-c (funcall x86-cost (find-insn 'isa.x86::x86 'isa.x86::vmovdqa.xmm.xmm/m128) nil))
       (cas-c (funcall x86-cost (find-insn 'isa.x86::x86 'isa.x86::cmpxchg16b.m128) nil))
       (best (atomic-strategy 'isa.x86::x86 :op :load :width 128 :order :acquire
                              :features '(:sse :sse2 :cx16 :avx) :cost-fn x86-cost)))
  (unless (and (< mov-c cas-c) (eq (getf best :kind) :direct))
    (error "x86 host cost ranking failed: mov=~D cas=~D best=~S" mov-c cas-c best))
  (format t "x86 host cost 128-bit load: ~(~A~) (mov<cas: ~A)~%"
          (getf best :kind) (< mov-c cas-c)))

;; 8. Custom cost-fn overrides default ordering (e.g. preferring CASP-32 over CAS-64 when scored cheaper)
(let* ((pref (choose-atomic-insn 'isa.a64::a64 :op :cas :width 64 :order :seq-cst :features '(:lse)
                                 :cost-fn (lambda (insn spec)
                                            (declare (ignore spec))
                                            (if (eq (insn-name insn) 'isa.a64::casp-32) 1 10)))))
  (unless (and pref (eq (insn-name pref) 'isa.a64::casp-32))
    (error "cost-fn override failed: got ~S" (and pref (insn-name pref))))
  (format t "cost-fn override 64-bit cas: ~(~A~)~%" (insn-name pref)))

;; 9. Verify every declared :atomic fact across x86-64, A64, RV64 and PPC64 carries a :ref citation
(let ((missing 0) (total 0)
      (p8 (isa.ppc::ppu-isa 'isa.ppc::ppc64le)))
  (dolist (isa (list 'isa.x86::x86 'isa.a64::a64 'isa.rv64::rv64 'isa.ppc::ppu p8))
    (dolist (insn (isa-insn-list isa))
      (let ((spec (insn-atomic insn)))
        (when spec
          (incf total)
          (unless (stringp (getf spec :ref))
            (incf missing)
            (format t "missing :ref on ~S/~S~%" isa (insn-name insn)))))))
  (unless (= missing 0) (error "~D :atomic facts lack :ref" missing))
  (format t "cited :atomic facts across x86/A64/RV64/PPC64: ~D (~D missing :ref)~%" total missing))

;; 10. Host endianness & :space-read guards on atomic-mem-lowering-spec
(let* ((hm '(:address-width 64 :space-read t))
       (hm-no-sr '(:address-width 64))
       (le-ok (atomic-mem-lowering-spec 'isa.a64::a64 :x86 'isa.x86::x86 64 hm nil '(rmw-mem 64 addr :add val :cmp 0)))
       (no-sr (atomic-mem-lowering-spec 'isa.a64::a64 :x86 'isa.x86::x86 64 hm-no-sr nil '(rmw-mem 64 addr :add val :cmp 0)))
       (be-32 (atomic-mem-lowering-spec 'isa.a64::a64 :ppc 'isa.ppc::ppu 64 hm nil '(rmw-mem 32 addr :add val :cmp 0)))
       (be-64 (atomic-mem-lowering-spec 'isa.a64::a64 :ppc 'isa.ppc::ppu 64 hm nil '(rmw-mem 64 addr :add val :cmp 0)))
       (be-8  (atomic-mem-lowering-spec 'isa.a64::a64 :ppc 'isa.ppc::ppu 64 hm nil '(rmw-mem 8  addr :add val :cmp 0))))
  (unless (and le-ok (null no-sr) (null be-32) (null be-64) be-8)
    (error "atomic-mem-lowering-spec guards failed: le-ok=~S no-sr=~S be-32=~S be-64=~S be-8=~S"
           le-ok no-sr be-32 be-64 be-8)))
