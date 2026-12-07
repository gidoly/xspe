;; The SPU emitters' bytes (spuglue.lisp), unit by unit, as rec_enc reads the
;; PowerPC's: each instruction is emitted for a sample word, its bytes
;; decoded with x86-decode, and the decoded forms compared with its plans':
;; the plans' forms in order, and between them only moves (a register read
;; from the state, a constant from the pool, a result stored). Then the
;; check itself on a mutant, the pool's bytes, and the store's hook call.
(in-package :rec)

(defvar *names* (let ((v (make-array isa.x86::+x86-forms+ :initial-element nil)))
                  (dolist (f (x86-form-list) v) (setf (aref v (x86f-index f)) (x86f-name f)))))
(defvar *moves* '(isa.x86::mov.r64.r/m64 isa.x86::mov.r/m64.r64 isa.x86::mov.r64.imm64
                  isa.x86::mov.r32.r/m32 isa.x86::mov.r/m32.r32 isa.x86::mov.r/m32.imm32 isa.x86::mov.r32.imm32
                  isa.x86::movdqu.xmm.xmm/m128 isa.x86::movdqu.xmm/m128.xmm isa.x86::movdqa.xmm.xmm/m128
                  isa.x86::vmovdqu.xmm.xmm/m128 isa.x86::vmovdqu.xmm/m128.xmm isa.x86::vmovdqa.xmm.xmm/m128
                  isa.x86::vmovdqu32.xmm.xmm/m128 isa.x86::vmovdqu32.xmm/m128.xmm isa.x86::vmovdqa32.xmm.xmm/m128))
;; after a store into the space: the write filter's test (defmem spu: no call when its register is
;; 0), the write hook's call and the block left on a true result
(defvar *hook-call* '(isa.x86::cmp.r/m64.imm8 isa.x86::je.rel32
                      isa.x86::push.r64 isa.x86::pop.r64 isa.x86::call.r/m64 isa.x86::test.r/m8.r8 isa.x86::je.rel8
                      isa.x86::jmp.rel32))
(defvar *fails* 0)

(defun decoded (start end)
  "the forms of the bytes of *rec-code* from START to END: ((name reg rm mem) ...)"
  (let ((x (make-x86-insn)) (p start) (out nil))
    (loop while (< p end)
          do (let ((f (x86-decode *rec-code* p x)))
               (when (< f 0) (push (list :bad (aref *rec-code* p)) out) (return))
               (push (list (aref *names* f) (x86i-reg x) (x86i-rm x) (x86i-mem x)) out)
               (setq p (+ p (x86i-len x)))))
    (nreverse out)))

(defun show (what forms)
  (format t "~A:~{ ~(~A~)~}~%" what
          (mapcar (lambda (d) (if (eq (car d) :bad) "BAD"
                                  (format nil "~A~:[(~D,~D)~;[mem]~]" (first d) (= (fourth d) 1) (second d) (third d))))
                  forms)))

(defun plan-forms (name)
  "the forms NAME's first variant's plans emit, in order (stores last)"
  (let ((writes (third (second (assoc name *tilings*)))))
    (mapcan (lambda (op)
              (cond ((and (consp op) (eq (car op) :cc))
                     (if (string= (subseq (isa.x86::x86-mnemonic (find-x86-form (third op))) 0 3) "set")
                         (list (second op) (third op) 'isa.x86::movzx.r32.r/m8)
                         (list (second op) (third op))))
                    ((and (consp op) (member (car op) '(:mem :smem))) (list (second op)))
                    ((consp op) (error "plan-forms: a node kind this test does not know: ~S" op))
                    (t (list op))))
            (let ((isel::*prove-isa* 'isa.spu::spu)) (variant-ops writes)))))

(defun check-plan (name forms)
  "are FORMS NAME's plans' forms in order, with only moves between (some of
   them, with a static choice)?"
  (let ((want (plan-forms name)) (got (mapcar #'first forms))
        (static (some (lambda (w) (isel::mentions-p (cdr w) '(:static))) (third (second (assoc name *tilings*))))))
    (loop for g in got
          do (cond ((and want (eq g (car want))) (pop want))
                   ((member g *moves*))
                   ((and (null want) (member g *hook-call*)))
                   ((and static (member g want)) (setq want (cdr (member g want))))
                   (t (return-from check-plan nil))))
    (or static (null want))))

(defun sample (name)
  (isa-encode 'spu name :rt 3 :ra 4 :rb 5 :rc 6 :i7 5 :i8 9 :i10 7 :i16 #x1234 :i18 #x2345 :ca 1 :sa 2))

(defun emit-one (insn)
  "INSN's code alone, then the pool -> where the code ends"
  (setq *rec-pos* 0 *rec-insn-pc* #x100 *rec-insn-index* 0)
  (rec-begin)
  (rec-begin-insn)
  (unless (rec-native insn t) (error "~X is not native" insn))
  (let ((end *rec-pos*))
    (rec-pool-flush)
    end))

(defvar *largest* 0 "the most bytes an emitter wrote (its code; the pool is counted apart)")

(dolist (x (remove 'isa.spu::stqd *tilings* :key #'car))
  (let* ((name (car x)) (end (emit-one (sample name))) (forms (decoded 0 end))
         (good (check-plan name forms)))
    (setq *largest* (max *largest* end))
    (unless good (incf *fails*))
    (show (format nil "~(~A~)~:[ MISMATCH~;~]~@[ pool ~D~]" name good (and (> *rec-pos* end) (- *rec-pos* end))) forms)))

;; a translator ends a block before an instruction that might not fit, sized by this bound
(format t "the largest instruction's code: ~D bytes, ~:[OVER~;under~] the bound of ~D~%"
        *largest* (<= *largest* +rec-insn-max-bytes+) +rec-insn-max-bytes+)

;; the check on a mutant: one instruction's code is not another's plan
(dolist (m '((isa.spu::a . isa.spu::sf) (isa.spu::and . isa.spu::or) (isa.spu::ai . isa.spu::andi)))
  (let ((forms (decoded 0 (emit-one (sample (car m))))))
    (format t "~(~A~)'s code against ~(~A~)'s plan: ~:[rejected~;ACCEPTED~]~%" (car m) (cdr m)
            (check-plan (cdr m) forms))))

;; the pool: il r3, 0x1234 loads the splatted word rip-relative; its 16
;; bytes follow the code at a 16-byte boundary, where the displacement points
(let* ((end (emit-one (isa-encode 'spu 'isa.spu::il :rt 3 :i16 #x1234)))
       (base (* 16 (ceiling end 16)))
       (x (make-x86-insn))
       (f (x86-decode *rec-code* 0 x))
       (after (and (>= f 0) (x86i-len x)))
       (disp (and after (isa.x86::x86-read *rec-code* (- after 4) 4))))
  (show "il r3,0x1234" (decoded 0 end))
  (format t "pool at ~D (code ends at ~D), the load's displacement ~D from ~D, bytes~{ ~2,'0X~}~%"
          base end disp after (loop for i below 16 collect (aref *rec-code* (+ base i)))))

;; cbd reads a mask where it lies: PANDN/VPANDN/VPANDND's r/m is the pool,
;; 16-aligned after the code, and the displacement before the next form points at it
(let* ((end (emit-one (isa-encode 'spu 'isa.spu::cbd :rt 3 :ra 4 :i7 5)))
       (base (* 16 (ceiling end 16)))
       (x (make-x86-insn))
       (at (loop with pos = 0
                 while (< pos end)
                 do (let ((f (x86-decode *rec-code* pos x)))
                      (when (< f 0) (return nil))
                      (setq pos (+ pos (x86i-len x)))
                      (when (and (member (aref *names* f)
                                         '(isa.x86::pandn.xmm.xmm/m128
                                           isa.x86::vpandn.xmm.xmm.xmm/m128
                                           isa.x86::vpandnd.xmm.xmm.xmm/m128))
                                 (= (x86i-mem x) 1))
                        (return pos))))))
  (format t "cbd: pandn's operand ~:[NOT IN THE POOL~;in the pool, at a 16-byte boundary~]~%"
          (and at (let ((target (+ at (isa.x86::x86-read *rec-code* (- at 4) 4))))
                    (and (>= target base) (< target *rec-pos*) (= (mod (- target base) 16) 0))))))

;; the store written for the test: the address computed, the filter's pages marked, the store through
;; the space, then the write hook's call, skipped when the filter wants none, and the block left on a
;; true result
(let ((end (emit-one (isa-encode 'spu 'isa.spu::stqd :rt 5 :ra 6 :i10 0))))
  (show "store rt 5 at ra 6" (decoded 0 end)))

;; a block with >20 hot vector GPRs exercises xmm16..xmm31 via EVEX when
;; AVX-512VL is present, non-EVEX bounce via rec-vlow (ceq), and falls
;; back to <=16 aliases without AVX-512VL
(let ((blk (nconc (loop for g from 1 to 22
                        collect (isa-encode 'spu 'isa.spu::a :rt g :ra g :rb g))
                  (loop for g from 1 to 22
                        collect (isa-encode 'spu 'isa.spu::or :rt g :ra g :rb g))
                  (list (isa-encode 'spu 'isa.spu::and :rt 22 :ra 1 :rb 2)
                        (isa-encode 'spu 'isa.spu::ceq :rt 21 :ra 18 :rb 19)
                        (isa-encode 'spu 'isa.spu::a :rt 22 :ra 21 :rb 20)))))
  (setq *rec-pos* 0 *rec-npool* 0 *rec-nfix* 0 *rec-insn-pc* #x200 *rec-insn-index* 0)
  (rec-begin)
  (rec-vbegin-block)
  (dolist (w blk) (rec-native w nil))
  (rec-choose-vhot)
  (rec-vload-hot)
  (dolist (w blk)
    (rec-begin-insn)
    (unless (rec-native w t) (error "~X is not native" w)))
  (rec-vflush-dirty)
  (let* ((end *rec-pos*)
         (x (make-x86-insn))
         (p 0)
         (bad 0)
         (high-evex 0)
         (illegal-nonevex 0))
    (loop while (< p end)
          do (let ((f (x86-decode *rec-code* p x)))
               (if (< f 0)
                   (progn (incf bad) (return))
                   (let* ((e (aref isa.x86::*x86-enc* f))
                          (evex (= (isa.x86::x86e isa.x86::evex e) 1))
                          (hi (or (>= (x86i-reg x) 16)
                                  (and (= (x86i-mem x) 0) (>= (x86i-rm x) 16))
                                  (>= (x86i-vvvv x) 16))))
                     (when hi
                       (if evex (incf high-evex) (incf illegal-nonevex)))
                     (setq p (+ p (x86i-len x)))))))
    (unless (and (= bad 0) (= illegal-nonevex 0))
      (error "32-reg block failed: bad=~D illegal-nonevex=~D" bad illegal-nonevex))
    (if (> +rec-nvalias-extra+ 0)
        (unless (and (>= *rec-valias-n* 20) (> high-evex 0))
          (error "expected >=20 EVEX aliases and high-reg encodings, got aliases=~D high-evex=~D"
                 *rec-valias-n* high-evex))
        (unless (and (<= *rec-valias-n* 16) (= high-evex 0))
          (error "expected <=16 aliases without EVEX, got aliases=~D high-evex=~D"
                 *rec-valias-n* high-evex)))
    (format t "hot 22-reg block: aliases ~D, high-evex ~D, illegal-nonevex ~D, bad ~D~%"
            *rec-valias-n* high-evex illegal-nonevex bad)))

(format t "~D emitters, ~D mismatches~%" (1- (length *tilings*)) *fails*)
