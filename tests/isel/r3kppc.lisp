;;;; r3kppc.lisp - R3000A (PS1 MIPS) on PPC64/PPU (PS3) through the generic pair, zero hand-authored tiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers and SAT-proves:
;;;;  - PPC64 host facts: ppc64-elf host ABI (stack, link, TOC/TLS, int/float/VMX args, callee-saved),
;;;;    Book II I-cache flush (dcbst/sync/icbi/isync) round-tripped through src/isa/ppc's encoder/decoder,
;;;;    and SAT self-check of every normalised/derived PPU tile against src/isa/ppc's raw DEFPPU bodies;
;;;;  - all 24/24 R3000A ALU instructions plus aligned stores (sb/sh/sw) through the generic pair
;;;;    (INSN-PAIR-TILINGS, PROVE-INSN-PAIR, VERIFY-INSN-PAIR);
;;;;  - R3000A byte/half/word loads and stores (lb/lbu/lh/lhu/lw/sb/sh/sw) onto big-endian PPC64 memory
;;;;    with a guest RAM base register (:base membase :offset-width 32), lowering onto lbzx/lhbrx/lwbrx/
;;;;    stbx/sthbrx/stwbrx, all SAT-proved;
;;;;  - all 8 R3000A conditional branch predicates (beq/bne/blez/bgtz/bltz/bgez/bltzal/bgezal), SAT-proved;
;;;;  - round-trip encode/decode verification through src/isa/ppc for every distinct PPC tile op emitted.

(in-package :isel)

(let ((*print-pretty* nil)
      (all-plans nil))
  ;; 1. PPC64 host facts (ABI, I-cache flush, derived tile SAT self-check)
  (let ((abi (core:abi-of-host :ppc)))
    (format t "ppc64 host abi: ~(~A~), sp ~A, link ~A, align ~D, red-zone ~D, args ~D/~D/~D, callee-saved ~D, reserved ~{~(~A~)=~A~^ ~}~%"
            abi (core:abi abi :sp) (core:abi abi :link) (core:abi abi :align) (core:abi abi :red-zone)
            (length (core:abi-args abi :int)) (length (core:abi-args abi :float)) (length (core:abi-args abi :vec))
            (length (core:abi abi :callee-saved))
            (loop for (role reg) in (core:abi abi :reserved) append (list role reg))))
  (multiple-value-bind (checked proved) (ppc-check-tiles 'isa.ppc::ppu)
    (format t "ppc64 derived tiles: ~D total, ~D of ~D SAT-checked against DEFPPU~%"
            (length (ppc-tiles 'isa.ppc::ppu)) proved checked))

  ;; 2. Generic r3000a -> ppu (all 24/24 ALU + aligned stores)
  (let* ((*guest-value-widths* t)
         (h (isel-host :ppc))
         (rows (insn-pair-tilings 'isa.mips::r3000a h :uwidth t :static-fields t))
         (cov (remove-if-not #'third rows)))
    (format t "r3000a -> ppu: ~D one-result instructions, ~D covered~%" (length rows) (length cov))
    (dolist (r rows)
      (if (third r)
          (progn
            (push (third r) all-plans)
            (format t "  ~(~A~) cost ~D ~S~%" (first r) (second r) (third r)))
          (format t "  ~(~A~) not covered~%" (first r))))
    (let ((proofs (prove-insn-pair 'isa.mips::r3000a h rows)))
      (dolist (p proofs)
        (format t "  ~(~A~) ~(~A~)~%" (first p) (car (second p))))
      (format t "r3000a -> ppu: ~D of ~D plans proved~%"
              (count :proved proofs :key (lambda (p) (car (second p)))) (length proofs))
      (print-no-trap-report "r3000a -> ppu" proofs))
    (let ((ok 0) (tot 0))
      (dolist (r rows)
        (when (third r)
          (incf tot)
          (let ((n (verify-insn-pair 'isa.mips::r3000a h (first r) (third r) (fourth r) (sixth r) 20)))
            (if (= n 20) (incf ok) (format t "  verify fail ~(~A~): ~D/20~%" (first r) n)))))
      (format t "r3000a -> ppu: ~D of ~D plans verified (20 samples each)~%" ok tot)))

  ;; 3. R3000A loads & stores on big-endian PPC64 memory with a guest RAM base register
  (let* ((*guest-value-widths* t)
         (h (ppc-host :base 'membase :offset-width 32))
         (cov 0) (proved 0)
         (ops '(isa.mips::lb isa.mips::lbu isa.mips::lh isa.mips::lhu isa.mips::lw
                isa.mips::sb isa.mips::sh isa.mips::sw)))
    (format t "r3000a -> ppu memory (:base membase :offset-width 32):~%")
    (with-isel-host (h)
      (dolist (name ops)
        (let ((insn (find-insn 'isa.mips::r3000a name)))
          (multiple-value-bind (dest e traps ok) (mips-guest-raw insn)
            (declare (ignore traps ok))
            (let* ((fields (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn)))
                   (uleaf (lambda (x) (if (equal x '(:reg membase)) 64 (funcall (guest-uwidth-leaf insn) x))))
                   (norm (width-normal e insn (if dest (list :reg dest) '(:effect mem-write))))
                   (he (let ((*uwidth-leaf* uleaf))
                         (simp (width-tidy (simp (host-memory-model norm h 'isa.mips::r3000a))))))
                   (kind (if dest :i64 :effect))
                   (*uwidth-leaf* uleaf)
                   (*field-widths* fields))
              (multiple-value-bind (c p) (cover he kind fields (make-hash-table :test 'equal))
                (if p
                    (let* ((pe (host-plan-expr p h))
                           (r (if dest
                                  (prove-same `(wrap 32 ,he) `(wrap 32 ,(funcall (host-entry h :operand) :i64 pe))
                                              :fields fields :reg-width 32 :isa 'isa.mips::r3000a)
                                  (prove-store-same he pe :fields fields :reg-width 32 :isa 'isa.mips::r3000a))))
                      (incf cov)
                      (push p all-plans)
                      (when (eq (car r) :proved) (incf proved))
                      (format t "  ~(~A~) cost ~D ~(~A~) ~S~%" name c (car r) p))
                    (format t "  ~(~A~) not covered~%" name))))))))
    (format t "r3000a -> ppu memory: ~D of ~D covered, ~D proved~%" cov (length ops) proved))

  ;; 4. R3000A conditional branches
  (let* ((*guest-value-widths* t)
         (h (isel-host :ppc))
         (tot 0) (cov 0) (proved 0))
    (format t "r3000a -> ppu branches:~%")
    (with-isel-host (h)
      (dolist (insn (isa-insn-list 'isa.mips::r3000a))
        (let ((bi (mips-branch-info insn)))
          (when (and bi (not (eq (getf bi :cond) t)))
            (incf tot)
            (let* ((cnd (getf bi :cond))
                   (fields (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn)))
                   (expr (width-normal `(b2i ,cnd) insn))
                   (*uwidth-leaf* (guest-uwidth-leaf insn))
                   (*field-widths* fields))
              (multiple-value-bind (c p) (cover expr :i64 fields (make-hash-table :test 'equal))
                (if p
                    (let* ((pe (host-plan-expr p h))
                           (r (prove-same `(b2i ,cnd) (funcall (host-entry h :operand) :i64 pe)
                                          :fields fields :reg-width 32 :isa 'isa.mips::r3000a)))
                      (incf cov)
                      (push p all-plans)
                      (when (eq (car r) :proved) (incf proved))
                      (format t "  ~(~A~) cost ~D ~(~A~) ~S~%" (insn-name insn) c (car r) p))
                    (format t "  ~(~A~) not covered~%" (insn-name insn)))))))))
    (format t "r3000a -> ppu branches: ~D of ~D covered, ~D proved~%" cov tot proved))

  ;; 5. Round-trip encoder verification via src/isa/ppc for every distinct PPC tile op emitted
  (multiple-value-bind (ops words) (ppc-verify-plan-encoders all-plans 'isa.ppc::ppu)
    (format t "ppc64 encoder check: ~D distinct tile ops, ~D instruction words encoded and decoded~%" ops words))

  ;; 6. Derived scalar FP exact-FP host table and FP/select encoder round-trip
  (with-isel-host ((isel-host :ppc))
    (let* ((tab (host-exact-fp-table))
           (keys (sort (loop for k being the hash-keys of tab collect k)
                       #'string< :key #'prin1-to-string)))
      (format t "ppc64 exact-fp table: ~D entries~%" (length keys))
      (dolist (k keys)
        (let ((e (gethash k tab)))
          (format t "  ~S (~S)~%" k (or (getf e :nan-order) :fcvt))))))
  (let ((fp-ops '(isa.ppc::fadd isa.ppc::fadds (:f32 isa.ppc::fctiwz) isa.ppc::fcfid
                  (:fcc :f32 :le) (:xmm isa.ppc::fadds) (:cc isa.ppc::cmp 32 :lt :sel))))
    (format t "ppc64 fp/sel encoder check: ~D ops, ~D words~%"
            (length fp-ops) (loop for op in fp-ops sum (length (ppc-encode-tile-sample op 'isa.ppc::ppu)))))

  ;; 7. Derived FPSCR :fpflags tiles: encoder round-trip and SAT proofs on :ppc host
  (with-isel-host ((isel-host :ppc))
    (let* ((fts (host-flag-tiles))
           (words (loop for tl in fts sum (length (ppc-encode-tile-sample (getf tl :op) 'isa.ppc::ppu))))
           (cases (list '(fflags fadd :f64 :rne (:reg a) (:reg b) :tiny :after)
                        '(fflags fcvt :f32 :f64 :rne (:reg a) :tiny :before)
                        '(fflags fcvt :f32 :f64 :rne (:reg a) :tiny :after)
                        '(fflags fcvt-to-int :f64 :rtz (:reg a) -2147483648 2147483647)
                        '(fflags fcvt-to-int :f64 :rtz (:reg a) -9223372036854775808 9223372036854775807)
                        '(fflags int-to-f :f64 :rne (sext 64 (:reg a)))))
           (proved (count-if (lambda (g)
                               (let ((alt (first (fp-flag-word-alternatives g))))
                                 (and alt (eq (first (prove-same g alt :reg-width 64)) :proved))))
                             cases)))
      (format t "ppc64 fpscr :fpflags: ~D tiles, ~D words, ~D of ~D SAT-proved~%"
              (length fts) words proved (length cases)))))
