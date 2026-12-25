;;;; carrysh.lisp - multi-ISA SAT-proved tests for universal carry-chain and double-width shift
;;;;                tile derivation and wide-limb fusion (src/isel/carrysh.lisp, src/isel/flagfuse.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies across IA-32 (i486), x86-64, A64, PowerPC/Cell PPU, RV64, and CDC 6600:
;;;;   1. DEFINSN / DEFX86 carry-chain derivation (ADD+ADC / SUB+SBB on IA-32 & x86-64,
;;;;      ADDS+ADCS / SUBS+SBCS on A64, addc+adde / subfc+subfe on PPU), every chain SAT-proved;
;;;;   2. DEFINSN / DEFX86 double-width shift derivation (SHLD/SHRD on IA-32 & x86-64 unrolled from
;;;;      Intel SDM bit loops, EXTR-32/EXTR-64 right & left on A64 from GUEST-WRITES), SAT-proved;
;;;;   3. Live tree-cover selection on IA-32 and A64 :search-tiles for split wide add/sub/shifts,
;;;;      every covered plan SAT-proved;
;;;;   4. Universal flagfuse (:i386 model + derived-chain wiring) and fuse-wide-limb-chain across
;;;;      64-bit (PPU/MIPS/A64) and 128-bit (SPU/VU) guests on IA-32, x86-64, A64, PPU, RV64, CDC 6600.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *print-pretty* nil)

  (let ((sat-checks 0)
        (sat-passed 0))
    (labels ((assert-csh (cond msg &rest args)
               (unless cond
                 (error "isel_carrysh FAILED: ~?" msg args)))
             (note-sat (ok)
               (incf sat-checks)
               (when ok (incf sat-passed))))

      ;;; ====================================================================
      ;;; 1. Derived Carry Chains Across IA-32, x86-64, A64, and PPU (SAT)
      ;;; ====================================================================
      (format t "=== 1. Derived SAT-Proved Carry Chains (IA-32, x86-64, A64, PPU) ===~%")
      (dolist (hk '(:i386 :x86 :a64 :ppc))
        (let ((chains (host-carry-chains hk)))
          (assert-csh (> (length chains) 0) "~S produced no carry chains" hk)
          (format t "  ~(~A~): ~D carry chains~%" hk (length chains))
          (dolist (ch chains)
            (note-sat (getf ch :proved))
            (assert-csh (getf ch :proved) "~S chain ~S not proved" hk ch)
            (format t "    ~(~A~) w=~D cin=~(~A~) cout=~(~A~): ~(~A~) -> ~(~A~)~%"
                    (getf ch :kind) (getf ch :width)
                    (getf ch :chained-in) (getf ch :chained-out)
                    (getf ch :lo-op) (getf ch :hi-op)))))

      ;; Verify all carry/dshift derivation runs through carrysh.lisp (no per-host :carry-chains/:dshift-proof overrides)
      (dolist (hk '(:i386 :x86))
        (assert-csh (and (host-fact hk :carry-forms)
                         (null (host-fact hk :carry-chains))
                         (null (host-fact hk :carry-tiles))
                         (null (host-fact hk :dshift-tiles))
                         (null (host-fact hk :dshift-proof)))
                    "~S should derive carry/dshift via unified :carry-forms in carrysh.lisp" hk))

      ;; a host no pass names, its table saying its ISA and no more
      (define-isel-host-entry :unlisted :isa 'isa.a64::a64)
      (assert-csh (equal (mapcar (lambda (c) (getf c :lo-op)) (host-carry-chains :unlisted))
                         (mapcar (lambda (c) (getf c :lo-op)) (host-carry-chains :a64)))
                  "a host named nowhere got no carry chains from its description")
      (assert-csh (= (host-limb-width :unlisted) 64) "a host named nowhere got no limb width")

      ;; Verify IA-32 single-result (:cf ...) carry tiles exist (completing i386 host checklist)
      (let* ((i386-cf (host-carry-tiles :i386))
             (cf-cnt (count-if (lambda (tl) (eq (car (getf tl :op)) :cf)) i386-cf))
             (cfout1-cnt (count-if (lambda (tl) (eq (car (getf tl :op)) :cfout1)) i386-cf)))
        (format t "  i386 single-result carry tiles: ~D total (~D :cf, ~D :cfout1)~%"
                (length i386-cf) cf-cnt cfout1-cnt)
        (assert-csh (and (> cf-cnt 0) (> cfout1-cnt 0))
                    "i386 expected :cf and :cfout1 tiles"))

      ;;; ====================================================================
      ;;; 2. Derived Double-Width Shift Tiles (IA-32, x86-64, A64) + Full SAT
      ;;; ====================================================================
      (format t "=== 2. Derived Double-Width Shift Tiles (SAT-Proved) ===~%")
      (dolist (spec '((:i386 nil t) (:x86 nil nil) (:a64 isa.a64::a64 nil)))
        (destructuring-bind (hk hisa full-p) spec
          (let ((ts (host-dshift-tiles hk)))
            (assert-csh (> (length ts) 0) "~S produced no double-shift tiles" hk)
            (format t "  ~(~A~): ~D double-shift tiles~%" hk (length ts))
            (dolist (tl ts)
              (let ((pr (prove-dshift-tile tl :host-isa hisa :full-counts full-p)))
                (note-sat (eq (car pr) :proved))
                (assert-csh (eq (car pr) :proved) "~S dshift tile ~S failed SAT: ~S"
                            hk (getf tl :op) pr)
                (format t "    ~(~S~) dir=~(~A~) w=~D okinds=~(~S~) sat=~D~%"
                        (getf tl :op) (getf tl :dshift) (getf tl :dshift-width)
                        (getf tl :okinds) (second pr)))))))

      ;;; ====================================================================
      ;;; 3. Live Tree-Cover Selection on IA-32 & A64 :search-tiles (SAT)
      ;;; ====================================================================
      (format t "=== 3. Live Tree-Cover Selection & SAT Proofs (:search-tiles) ===~%")
      ;; IA-32 (i486): cover split 64-bit add/sub high limbs and SHLD/SHRD shifts
      (let* ((h (isel-host :i386))
             (*uwidth-leaf* (lambda (x)
                              (cond ((and (consp x) (eq (car x) :reg)) 32)
                                    ((eq x 'sa) 5)
                                    (t nil))))
             (*field-widths* '((sa . 5))))
        (with-isel-host (h)
          (let ((*tile-source* (host-entry h :search-tiles)))
            (dolist (tc `((add64-hi (wrap 32 (+ (:reg a1) (:reg b1) (b2i (< (:reg s0) (:reg a0)))))
                                    nil :cf)
                          (sub64-hi (wrap 32 (- (:reg a1) (:reg b1) (b2i (< (:reg a0) (:reg b0)))))
                                    nil :cf)
                          (shld-const (wrap 32 (logior (ash (:reg a1) 13) (ash (:reg a0) -19)))
                                      nil isa.i386::shld.r/m32.r32.imm8)
                          (shrd-const (wrap 32 (logior (ash (:reg a0) -13) (ash (:reg a1) 19)))
                                      nil isa.i386::shrd.r/m32.r32.imm8)
                          (shld-sym (wrap 32 (logior (ash (:reg a1) sa) (ash (:reg a0) (- sa 32))))
                                    ((sa . 5)) isa.i386::shld.r/m32.r32.imm8)
                          (shrd-sym (wrap 32 (logior (ash (:reg a0) (- sa)) (ash (:reg a1) (- 32 sa))))
                                    ((sa . 5)) isa.i386::shrd.r/m32.r32.imm8)))
              (destructuring-bind (label expr flds want-op) tc
                (multiple-value-bind (cost plan) (cover expr :i64 flds (make-hash-table :test 'equal))
                  (assert-csh plan "i386 ~A: no cover found" label)
                  (let* ((op (second plan))
                         (pe (host-plan-expr plan h))
                         (pr (prove-same expr `(wrap 32 ,pe) :fields flds :reg-width 32)))
                    (note-sat (eq (car pr) :proved))
                    (assert-csh (eq (car pr) :proved) "i386 ~A plan not proved: ~S" label pr)
                    (assert-csh (if (eq want-op :cf)
                                    (and (consp op) (eq (car op) :cf))
                                    (eq op want-op))
                                "i386 ~A expected ~S, got ~S" label want-op op)
                    (format t "  i386 ~(~A~): cost=~D op=~(~S~) sat=~(~A~)~%"
                            label cost op (car pr)))))))))

      ;; A64: cover 128-bit split right & left double-width shifts with EXTR-64
      (let* ((h (isel-host :a64))
             (*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 64))))
        (with-isel-host (h)
          (let ((*tile-source* (host-entry h :search-tiles)))
            (dolist (tc '((extr64-right (wrap 64 (logior (ash (:reg a0) -13) (ash (:reg a1) 51)))
                                        (:dshift :right isa.a64::extr-64 64))
                          (extr64-left  (wrap 64 (logior (ash (:reg a1) 13) (ash (:reg a0) -51)))
                                        (:dshift :left isa.a64::extr-64 64))))
              (destructuring-bind (label expr want-op) tc
                (multiple-value-bind (cost plan) (cover expr :i64 nil (make-hash-table :test 'equal))
                  (assert-csh plan "a64 ~A: no cover found" label)
                  (let* ((op (second plan))
                         (pe (host-plan-expr plan h))
                         (pr (prove-same expr `(wrap 64 ,pe) :reg-width 64 :isa 'isa.a64::a64)))
                    (note-sat (eq (car pr) :proved))
                    (assert-csh (eq (car pr) :proved) "a64 ~A plan not proved: ~S" label pr)
                    (assert-csh (equal op want-op) "a64 ~A expected ~S, got ~S" label want-op op)
                    (format t "  a64  ~(~A~): cost=~D op=~(~S~) sat=~(~A~)~%"
                            label cost op (car pr)))))))))

      ;;; ====================================================================
      ;;; 4. Universal flagfuse & Wide-Limb Fusion Across All Hosts (SAT)
      ;;; ====================================================================
      (format t "=== 4. flagfuse & Wide-Limb Carry/Double-Shift Fusion (SAT) ===~%")
      ;; flagfuse :i386, :a64, and :ppu host models + derived-chain wiring
      (let ((i386-fm (host-flag-model :i386))
            (a64-fm  (host-flag-model :a64))
            (ppu-fm  (host-flag-model :ppc)))
        (assert-csh (and (= (getf i386-fm :gpr-width) 32)
                         (getf i386-fm :has-flags-p)
                         (equal (getf i386-fm :hw-carry-widths) '(8 16 32)))
                    "flagfuse :i386 model mismatch")
        (dolist (spec (list (list "x86 ADD32; ADC32 -> i386" 'isa.x86::add.r/m32.r32 'isa.x86::adc.r/m32.r32 i386-fm)
                            (list "x86 SUB32; SBB32 -> i386" 'isa.x86::sub.r/m32.r32 'isa.x86::sbb.r/m32.r32 i386-fm)
                            (list "x86 ADD64; ADC64 -> a64"  'isa.x86::add.r/m64.r64 'isa.x86::adc.r/m64.r64 a64-fm)
                            (list "x86 SUB64; SBB64 -> a64"  'isa.x86::sub.r/m64.r64 'isa.x86::sbb.r/m64.r64 a64-fm)
                            (list "x86 ADD64; ADC64 -> ppu"  'isa.x86::add.r/m64.r64 'isa.x86::adc.r/m64.r64 ppu-fm)
                            (list "x86 SUB64; SBB64 -> ppu"  'isa.x86::sub.r/m64.r64 'isa.x86::sbb.r/m64.r64 ppu-fm)))
          (destructuring-bind (title f1 f2 hfm) spec
            (let* ((r (optimize-block-flags
                       'isa.x86::x86
                       `((:form ,f1 :regs (("DEST" . 0) ("SRC" . 1)))
                         (:form ,f2 :regs (("DEST" . 2) ("SRC" . 3))))
                       hfm :exit-live nil :verify t))
                   (fp (first (getf r :fused-pairs))))
              (note-sat (= (getf r :sat-proved) (getf r :sat-proofs)))
              (assert-csh (and (= (getf r :optimized-insns) 2)
                               (eq (getf fp :fusion-kind) :fused-hw-carry-chain)
                               (getf fp :derived-chain))
                          "~A expected derived HW carry chain" title)
              (format t "  ~A: ~D->~D insns, derived=~(~S~)~%"
                      title (getf r :baseline-insns) (getf r :optimized-insns)
                      (getf fp :derived-chain))))))

      ;; Wide-guest multi-limb fusion: 64-bit (PPU/MIPS/A64) & 128-bit (SPU/VU) across 6 hosts!
      (dolist (case
               '(("64b add -> i386 (2x32)"    (+ (:reg a) (:reg b))          64 :i386    nil :wide-hw-carry-chain 2)
                 ("64b sub -> i386 (2x32)"    (- (:reg a) (:reg b))          64 :i386    nil :wide-hw-carry-chain 2)
                 ("64b shl13 -> i386 (2x32)"  (ash (:reg a) 13)              64 :i386    nil :wide-dshift         2)
                 ("64b shr13 -> i386 (2x32)"  (ash (wrap 64 (:reg a)) -13)   64 :i386    nil :wide-dshift         2)
                 ("64b sar13 -> i386 (2x32)"  (ash (sext 64 (:reg a)) -13)   64 :i386    nil :wide-dshift         2)
                 ("64b add -> a64 (2x32)"     (+ (:reg a) (:reg b))          64 :a64     32  :wide-hw-carry-chain 2)
                 ("64b sub -> a64 (2x32)"     (- (:reg a) (:reg b))          64 :a64     32  :wide-hw-carry-chain 2)
                 ("64b shr13 -> a64 (2x32)"   (ash (wrap 64 (:reg a)) -13)   64 :a64     32  :wide-dshift         2)
                 ("64b add -> cdc6600 (SW)"   (+ (:reg a) (:reg b))          64 :cdc6600 nil :wide-sw-carry-chain 4)
                 ("128b add -> i386 (4x32)"   (+ (:reg a) (:reg b))         128 :i386    nil :wide-hw-carry-chain 4)
                 ("128b sub -> i386 (4x32)"   (- (:reg a) (:reg b))         128 :i386    nil :wide-hw-carry-chain 4)
                 ("128b shl13 -> i386 (4x32)" (ash (:reg a) 13)             128 :i386    nil :wide-dshift         4)
                 ("128b add -> x86-64 (2x64)" (+ (:reg a) (:reg b))         128 :x86     nil :wide-hw-carry-chain 2)
                 ("128b sub -> x86-64 (2x64)" (- (:reg a) (:reg b))         128 :x86     nil :wide-hw-carry-chain 2)
                 ("128b shl13 -> x86-64"      (ash (:reg a) 13)             128 :x86     nil :wide-dshift         2)
                 ("128b shr13 -> x86-64"      (ash (wrap 128 (:reg a)) -13) 128 :x86     nil :wide-dshift         2)
                 ("128b add -> a64 (2x64)"    (+ (:reg a) (:reg b))         128 :a64     nil :wide-hw-carry-chain 2)
                 ("128b sub -> a64 (2x64)"    (- (:reg a) (:reg b))         128 :a64     nil :wide-hw-carry-chain 2)
                 ("128b shl13 -> a64 (2x64)"  (ash (:reg a) 13)             128 :a64     nil :wide-dshift         2)
                 ("128b shr13 -> a64 (2x64)"  (ash (wrap 128 (:reg a)) -13) 128 :a64     nil :wide-dshift         2)
                 ("128b add -> ppc (2x64)"    (+ (:reg a) (:reg b))         128 :ppc     nil :wide-hw-carry-chain 2)
                 ("128b sub -> ppc (2x64)"    (- (:reg a) (:reg b))         128 :ppc     nil :wide-hw-carry-chain 2)
                 ("128b add -> rv64 (SW)"     (+ (:reg a) (:reg b))         128 :rv64    nil :wide-sw-carry-chain 4)))
        (destructuring-bind (title expr gw hk lw want-kind want-insns) case
          (let ((r (fuse-wide-limb-chain expr gw hk :limb-width lw :verify t)))
            (assert-csh r "~A returned nil" title)
            (note-sat (getf r :proved))
            (assert-csh (and (getf r :proved)
                             (eq (getf r :fusion-kind) want-kind)
                             (= (getf r :fused-insns) want-insns))
                        "~A got kind=~S insns=~S (want ~S ~D)"
                        title (getf r :fusion-kind) (getf r :fused-insns) want-kind want-insns)
            (format t "  ~A: ~(~A~) ~D->~D insns ops=~(~S~)~%"
                    title (getf r :fusion-kind) (getf r :naive-insns) (getf r :fused-insns)
                    (getf r :host-ops)))))

      (format t "=== Summary: ~D/~D SAT proofs passed ===~%" sat-passed sat-checks)
      (assert-csh (= sat-passed sat-checks) "SAT failures"))))
