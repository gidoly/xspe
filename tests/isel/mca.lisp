;; Block/DAG MCA cost model (src/isel/mca.lisp, src/isel/x86.lisp):
;; 1. x86 plan lowering, MCA ranking invariants (parallel vs serial, port balance, flag pairs).
;; 2. Non-silent fallback to scalar cost when a model or form lacks MCA data.
;; 3. PPU plan comparison: MCA-guided plans vs scalar-sum plans (cost, cycles, fallback count).
(in-package :isel)
(setq *print-pretty* nil)

;; 1. x86 plan MCA ranking invariants (x86v4)
(let* ((ra '(:leaf (:reg isa.ppc::ra)))
       (rb '(:leaf (:reg isa.ppc::rb)))
       (rc '(:leaf (:reg isa.ppc::rc)))
       ;; parallel 3-op ALU tree vs serial 3-op ALU chain
       (par-alu `(:op isa.x86::add.r/m64.r64 :i64 (:i64 :i64)
                      (:op isa.x86::xor.r/m64.r64 :i64 (:i64 :i64) ,ra ,rb)
                      (:op isa.x86::or.r/m64.r64 :i64 (:i64 :i64) ,ra ,rc)))
       (ser-alu `(:op isa.x86::add.r/m64.r64 :i64 (:i64 :i64)
                      (:op isa.x86::xor.r/m64.r64 :i64 (:i64 :i64)
                           (:op isa.x86::or.r/m64.r64 :i64 (:i64 :i64) ,ra ,rb)
                           ,rc)
                      ,ra))
       ;; port balance: SHL (ALU1/2) + ADD (ALU0..3) vs SHL + SHL (both ALU1/2)
       (shl-add `(:op isa.x86::add.r/m64.r64 :i64 (:i64 :i64)
                      (:op isa.x86::shl.r/m64.imm8 :i64 (:i64 (:imm 8 :zext)) ,ra (:leaf 3))
                      ,rb))
       (shl-shl `(:op isa.x86::shl.r/m64.imm8 :i64 (:i64 (:imm 8 :zext))
                      (:op isa.x86::shl.r/m64.imm8 :i64 (:i64 (:imm 8 :zext)) ,ra (:leaf 3))
                      (:leaf 2)))
       ;; ANDN vs NOT+AND
       (andn-p `(:op isa.x86::andn.r64a.r64b.r/m64 :i64 (:i64 :i64) ,ra ,rb))
       (not-and `(:op isa.x86::and.r/m64.r64 :i64 (:i64 :i64)
                      (:op isa.x86::not.r/m64 :i64 (:i64) ,ra) ,rb))
       ;; CMP + SETcc (+ MOVZX): port sharing across ALU0/3 and ALU1/2
       (cc-p `(:op (:cc isa.x86::cmp.r/m64.r64 isa.x86::setl.r/m8) :i64 (:i64 :i64) ,ra ,rb))
       ;; MOVBE store vs BSWAP + MOV store: same AGU store bottleneck and latency, fewer uops
       (movbe-st `(:op (:mem isa.x86::movbe.m32.r32) :effect (:i64 :i64) ,rc
                       (:op isa.x86::add.r/m32.imm32 :i64 (:i64 (:imm 32 :zext)) ,ra (:leaf 4))))
       (bswap-st `(:op (:mem isa.x86::mov.r/m32.r32) :effect (:i64 :i64)
                       (:op isa.x86::bswap.r32 :i64 (:i64) ,rc)
                       (:op isa.x86::add.r/m32.imm32 :i64 (:i64 (:imm 32 :zext)) ,ra (:leaf 4)))))
  (let ((c-par (x86-plan-cost par-alu)) (c-ser (x86-plan-cost ser-alu))
        (c-sa (x86-plan-cost shl-add)) (c-ss (x86-plan-cost shl-shl))
        (c-an (x86-plan-cost andn-p)) (c-na (x86-plan-cost not-and))
        (c-cc (x86-plan-cost cc-p)) (s-cc (x86-plan-scalar-cost cc-p))
        (c-mb (x86-plan-cost movbe-st :effect)) (c-bs (x86-plan-cost bswap-st :effect)))
    (format t "parallel vs serial alu: ~D < ~D (~A)~%" c-par c-ser (< c-par c-ser))
    (format t "shl+add vs shl+shl: ~D < ~D (~A)~%" c-sa c-ss (< c-sa c-ss))
    (format t "andn vs not+and: ~D < ~D (~A)~%" c-an c-na (< c-an c-na))
    (format t "cmp+setl+movzx mca vs scalar: ~D < ~D (~A)~%" c-cc s-cc (< c-cc s-cc))
    (format t "movbe store vs bswap+mov: ~D < ~D (~A)~%" c-mb c-bs (< c-mb c-bs))))

;; 2. Unpriced-form fallback & non-silent reporting
(let ((add-p '(:op isa.x86::add.r/m64.r64 :i64 (:i64 :i64) (:leaf (:reg isa.ppc::ra)) (:leaf (:reg isa.ppc::rb))))
      (cpuid-p '(:op isa.x86::cpuid :i64 () ))
      (mix-p '(:op isa.x86::add.r/m64.r64 :i64 (:i64 :i64)
                   (:op isa.x86::cpuid :i64 ())
                   (:leaf (:reg isa.ppc::ra)))))
  ;; 3a. Model without MCA params (generic-cpu)
  (x86-mca-reset-fallback)
  (let* ((c-mca (x86-plan-cost add-p :i64 'generic-cpu))
         (c-old (let ((*cost-cpu* 'generic-cpu)) (x86-plan-scalar-cost add-p :i64)))
         (fb (x86-mca-fallback-list)))
    (format t "generic-cpu fallback: cost ~D == scalar ~D (~A), recorded ~D forms~%"
            c-mca c-old (= c-mca c-old) (length fb)))
  ;; 3b. Unclassed form (cpuid -> :libm fallback in x86-form-cost)
  (x86-mca-reset-fallback)
  (let* ((c-mca (x86-plan-cost cpuid-p :i64 'x86v4))
         (c-old (x86-cost-1 'isa.x86::cpuid))
         (fb (x86-mca-fallback-list)))
    (format t "unclassed cpuid fallback: cost ~D == scalar ~D (~A), recorded ~S~%"
            c-mca c-old (= c-mca c-old) fb))
  ;; 3c. Mixed plan (priced add + unpriced cpuid)
  (x86-mca-reset-fallback)
  (let* ((c-mca (x86-plan-cost mix-p :i64 'x86v4))
         (expect (+ (x86-plan-cost add-p :i64 'x86v4) (x86-cost-1 'isa.x86::cpuid)))
         (fb (x86-mca-fallback-list)))
    (format t "mixed add+cpuid fallback: cost ~D == ~D (~A), recorded ~S~%"
            c-mca expect (= c-mca expect) fb))
  ;; 3d. Synthetic model with empty port string "" (like znver1 vector rows)
  (core::register-cost-model 'mca-test-empty :x86 :cpu :cycle
                             "test model with empty ports on :alu"
                             '(:dispatch 4 :rob 192 :sched 96 :ports ("ALU0" "ALU1"))
                             '((:alu (:x 1 0.25 1 "" :e))))
  (x86-mca-reset-fallback)
  (let* ((c-mca (x86-plan-cost add-p :i64 'mca-test-empty))
         (c-old (let ((*cost-cpu* 'mca-test-empty)) (x86-plan-scalar-cost add-p :i64)))
         (fb (x86-mca-fallback-list)))
    (format t "empty-ports fallback: cost ~D == scalar ~D (~A), recorded ~S~%"
            c-mca c-old (= c-mca c-old) fb))
  ;; restore *cost-cpu* to x86v4
  (setq *cost-cpu* 'x86v4))

;; 3. PPU plans: MCA-priced vs scalar-priced on representative instructions
(let ((names '(isa.ppc::add isa.ppc::addic isa.ppc::andc isa.ppc::cmp isa.ppc::rlwinm
               isa.ppc::slw isa.ppc::lha isa.ppc::lwz isa.ppc::bc)))
  (x86-mca-reset-fallback)
  (let* ((mca-ts (auto-pair-search 'isa.ppc::ppu :x86 :names names))
         (fb-n (length (x86-mca-fallback-list)))
         (old-ts (let ((*x86-mca-enabled* nil)) (auto-pair-search 'isa.ppc::ppu :x86 :names names)))
         (variants 0) (mca-cyc 0.0d0) (old-cyc 0.0d0) (mca-dag 0.0d0) (old-dag 0.0d0))
    (loop for mx in mca-ts for ox in old-ts do
      (loop for mv in (cdr mx) for ov in (cdr ox) do
        (incf variants)
        (multiple-value-bind (mr md) (x86-writes-mca (third mv))
          (multiple-value-bind (or-res od) (x86-writes-mca (third ov))
            (when mr (incf mca-cyc (first mr)))
            (when md (incf mca-dag (first md)))
            (when or-res (incf old-cyc (first or-res)))
            (when od (incf old-dag (first od)))))))
    (format t "ppu sample: variants > 0 (~A), x86v4 fallbacks ~D, mca-dag <= old-dag (~A), mca-cyc <= old-cyc (~A)~%"
            (> variants 0) fb-n (<= mca-dag (+ old-dag 1.0d-9)) (<= mca-cyc (+ old-cyc 1.0d-9)))
    ;; regression: x86-plan-cost :i64 fast-path & reused x86-plan-reads match fresh evaluation
    (let* ((p (cdr (first (third (second (first mca-ts))))))
           (c1 (x86-plan-cost p :i64)) (c2 (x86-plan-cost p :i64)))
      (unless (eql c1 c2) (error "x86-plan-cost :i64 fast-path mismatch")))))
