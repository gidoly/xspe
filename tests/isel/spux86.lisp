;; The SPU on the x86-64 table through the generic front (src/isel/front.lisp,
;; spux86.lisp): its 128-bit registers as XMM operands, its local store as a
;; declared space (DEFMEM :space 18 :slot), every covering checked on samples
;; and proved by SAT.
(in-package :isel)

(defun show (what r)
  (let ((*print-pretty* nil))
    (format t "~A: ~(~A~)~%" what (car r))))

;; 1. The local store as a declared space. The guest's access wraps at the
;;    space's end byte by byte; the host's, [base + addr], does not: a host
;;    access is the guest's only where it provably stays inside the space,
;;    as the SPU's quadwords do (addresses masked to 16 bytes).
(show "an aligned quadword load is the host's, byte-swapped"
      (prove-same '(bswap 128 (smem-read 128 (logand (:reg a) #x3FFF0) 18))
                  '(bswap 128 (x86-smem 128 (wrap 18 (logand (:reg a) #x3FFF0)) 18))))
(show "a halfword load at any address (false: it wraps at the end)"
      (prove-same '(smem-read 16 (wrap 18 (:reg a)) 18) '(x86-smem 16 (wrap 18 (:reg a)) 18)))
(show "a halfword load below the last byte"
      (prove-same '(smem-read 16 (wrap 18 (:reg a)) 18) '(x86-smem 16 (wrap 18 (:reg a)) 18)
                  :assume '(< (wrap 18 (:reg a)) #x3FFFF)))
(show "a quadword load at any address (false)"
      (prove-same '(smem-read 128 (wrap 18 (:reg a)) 18) '(x86-smem 128 (wrap 18 (:reg a)) 18)))
(show "the local store is not the flat memory (false)"
      (prove-same '(smem-read 8 (wrap 18 (:reg a)) 18) '(le-mem 8 (wrap 18 (:reg a)))))
(show "one space is not another (false)"
      (prove-same '(x86-smem 8 (wrap 18 (:reg a)) 18) '(x86-smem 8 (wrap 18 (:reg a)) :wide)))
(show "an aligned quadword store"
      (prove-store-same '(smem-write 128 (logand (:reg a) #x3FFF0) (:reg b) 18)
                        '(x86-sstore 128 (wrap 18 (logand (:reg a) #x3FFF0)) (:reg b) 18)
                        :reg-width 128))
(show "a halfword store at any address (false)"
      (prove-store-same '(smem-write 16 (wrap 18 (:reg a)) (:reg b) 18)
                        '(x86-sstore 16 (wrap 18 (:reg a)) (:reg b) 18)))
(show "a store into another space (false)"
      (prove-store-same '(smem-write 8 (wrap 18 (:reg a)) (:reg b) 18)
                        '(x86-sstore 8 (wrap 18 (:reg a)) (:reg b) :wide)))

;; 2. Every SPU instruction the tiles cover: its plan (128-bit values in XMM
;;    forms the cost model prices), 8 samples of the whole state, then the
;;    proof of each write. The plans are the auto pair's (spux86.lisp,
;;    AUTO-PAIR-PLANS), from the build's search cache when it has them for
;;    these inputs: a warm run skips the search.
(setq *spu-x86-tilings* (spu-x86-tilings))
(print-spu-x86 8)
(print-spu-x86-proofs)
;; the count in this build, which has no build model: its float instructions also write the FPSCR's
;; flags, as an lle build's do (src/isa/spu/float.lisp, FPSCR-OR); isel_spux86f counts an hle build's
(format t "spu -> x86-64 with no build model (the FPSCR's flags kept, as in an lle build): ~D of ~D instructions covered~%"
        (count-if (lambda (x) (first (cdr x))) *spu-x86-tilings*) (length (isa-insn-list 'isa.spu::spu)))

;; 3. Mutants: one instruction's plan against another's meaning must be refuted.
(dolist (m '((isa.spu::a . isa.spu::sf) (isa.spu::ah . isa.spu::a) (isa.spu::and . isa.spu::or)
             (isa.spu::xor . isa.spu::andc) (isa.spu::ai . isa.spu::sfi) (isa.spu::andi . isa.spu::andhi)
             (isa.spu::brz . isa.spu::brnz) (isa.spu::il . isa.spu::ilh) (isa.spu::rotqmbyi . isa.spu::rotqbyi)
             (isa.spu::fsmbi . isa.spu::ilh) (isa.spu::fsmb . isa.spu::fsmh) (isa.spu::gbh . isa.spu::gbb)
             (isa.spu::sumb . isa.spu::absdb)))
  (let ((v (second (assoc (car m) *spu-x86-tilings*))))
    (format t "~(~A~)'s plan as ~(~A~): ~(~A~)~%" (car m) (cdr m) (car (prove-spu-variant (cdr m) v)))))
;; 4. A plan that depends on a field, run by the x86 model (x86model.lisp) at values of that
;;    field against the interpreter: rotqmbyi's byte gather by -i7 mod 32 (16 and up shift
;;    every byte out) at every i7 on three registers; fsmbi's mask, a constant of the field, on
;;    every bit of i16 set alone and cleared alone, both halves and a stride over the rest.
(defun field-check (name field values ras)
  "NAME's plan (rt ra FIELD, or rt FIELD when RAS is nil) run by the x86 model at
   each of VALUES on each of RAS"
  (let* ((*print-pretty* nil)
         (plan (cdr (first (third (second (assoc name *spu-x86-tilings*))))))
         (cpu (isa.x86::make-x86)) (runs 0) (same 0))
    (dolist (ra (or ras (list 0)))
      (dolist (f values)
        (let ((spu (if ras
                       (spu-run-insn (list name 3 1 f) (list (cons 1 ra)))
                       (spu-run-insn (list name 3 f) nil)))
              (host (let ((*model-fields* (list (cons field f))))
                      (x86-model-run plan (list (cons '(:reg isa.spu::ra) ra)) cpu))))
          (incf runs)
          (if (= spu host)
              (incf same)
              (format t "  ~(~A~) ~(~A~) ~D, ra ~32,'0X: interpreter ~32,'0X, plan ~32,'0X~%"
                      name field f ra spu host)))))
    (format t "~(~A~) at ~D values of ~(~A~), the plan run by the x86 model: ~D of ~D runs as the interpreter~%"
            name (length values) field same runs)))
(field-check 'isa.spu::rotqmbyi 'isa.spu::i7 (loop for i below 128 collect i)
             (list #x000102030405060708090A0B0C0D0E0F #xFFEEDDCCBBAA99887766554433221100 (1- (ash 1 128))))
(field-check 'isa.spu::fsmbi 'isa.spu::i16
             (append (list 0 #xFFFF #x5555 #xAAAA #x00FF #xFF00)
                     (loop for b below 16 collect (ash 1 b))
                     (loop for b below 16 collect (logxor #xFFFF (ash 1 b)))
                     (loop for k from 1 below 16 collect (* k 4099)))
             nil)
