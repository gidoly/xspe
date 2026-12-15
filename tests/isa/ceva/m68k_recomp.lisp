;;;; m68k_recomp.lisp - Automatic m68k -> CEVA instruction selection, SAT proof, and execution parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates CEVA XpertTeak in its host role (src/isel/ceva.lisp):
;;;;   1. Auto-extracts CEVA host tiles directly from DEFCEVA semantics (no hand-written rules).
;;;;   2. Extracts Motorola 68000 (isa.m68k::m68000) word/byte semantics via GUEST-WRITES,
;;;;      projects results onto CEVA A0 (low 16-bit word A0L), tiles automatically via
;;;;      COVER / EG-TILE, and SAT-proves each plan equivalent via PROVE-SAME.
;;;;   3. Assembles each plan into 16-bit LE CEVA machine words, runs via CEVA-STEP,
;;;;      and verifies 100% execution parity against M68000-EXECUTE (including a
;;;;      composed multi-instruction m68k 16-bit kernel checked over sample & wrap inputs).

(in-package :isel)

(defun m68k-word-expr (name &optional substs)
  "Extract the 16-bit word result expression of m68000 instruction NAME on D0 (mapped to CEVA A0)."
  (let* ((insn (find-insn 'isa.m68k::m68000 name))
         (assume (sublis substs (guest-assumptions insn)))
         (ws (guest-writes insn assume))
         (dest (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :reg))) ws))
         (raw (sublis substs (cdr dest)))
         (word-val (if (and (consp raw) (eq (car raw) 'dpb))
                       (second raw)
                       raw))
         (proj (subst '(:rf isa.ceva::a0) '(wrap 16 (:reg isa.m68k::er))
                      (subst '(:rf isa.ceva::a0) '(:reg isa.m68k::er)
                             (subst '(:rf isa.ceva::a0) '(:reg isa.m68k::dx)
                                    word-val :test #'equal)
                             :test #'equal)
                      :test #'equal)))
    (simp `(wrap 16 ,proj))))

(defun ceva-tile-expr (code &optional (width 16))
  "Compose the symbolic A0 expression produced by executing CEVA tile list CODE."
  (let ((e '(:rf isa.ceva::a0)))
    (dolist (inst code (simp `(wrap ,width ,e)))
      (let* ((insn (find-insn 'isa.ceva::ceva (car inst)))
             (imms (remove-if-not #'symbolp (insn-asm insn)))
             (bindings (mapcar #'cons imms (cdr inst)))
             (tile-val (nth-value 1 (ceva-insn-result insn))))
        (setq e (subst e '(:rf isa.ceva::a0) (sublis bindings tile-val) :test #'equal))))))

(defun ceva-compile-expr (expr &optional leaves (width 16))
  "Automatically cover 16-bit EXPR using CEVA host tiles (cheapest of COVER and EG-TILE)."
  (with-isel-host ((ceva-host 'isa.ceva::ceva width))
    (multiple-value-bind (tc tp) (cover expr :a0 leaves (make-hash-table :test 'equal))
      (multiple-value-bind (ec ep) (let ((*field-widths* leaves)) (eg-tile (static-split expr) :a0))
        (if (and ec (or (null tc) (< ec tc)))
            (values ec ep)
            (values tc tp))))))

(defun run-m68k-word (word d0-val)
  "Run one 16-bit m68000 instruction WORD on D0=D0-VAL -> low 16 bits of D0."
  (let ((cpu (isa.m68k::make-m68k)))
    (setf (aref (isa.m68k::m68k-d cpu) 0) d0-val)
    (isa.m68k::m68000-execute cpu (ash word 16))
    (logand (aref (isa.m68k::m68k-d cpu) 0) #xFFFF)))

(defun run-ceva-code (code a0-init)
  "Assemble and execute CEVA instruction list CODE from A0=A0-INIT -> low 16 bits of A0."
  (let ((cpu (isa.ceva:make-ceva))
        (bytes (isa.ceva:ceva-assemble code 0)))
    (isa.ceva:ceva-start cpu 0)
    (loop for b in bytes for a from 0 do (core:mem-write 8 a b :little))
    (setf (isa.ceva:ceva-a0 cpu) (logand a0-init #xFFFF))
    (isa.ceva:ceva-run cpu (length code))
    (logand (isa.ceva:ceva-a0 cpu) #xFFFF)))

(let ((*print-pretty* nil)
      (samples '(0 1 #x000F #x0042 #x007F #x0080 #x1234 #x7FFF #x8000 #xA55A #xFFFE #xFFFF)))
  ;; 1. Auto-extracted CEVA host tiles
  (let ((tiles (ceva-tiles 'isa.ceva::ceva 16)))
    (format t "ceva host tiles (~D):~{ ~(~A~)~}~%"
            (length tiles) (mapcar (lambda (tl) (getf tl :op)) tiles)))

  ;; 2. Auto-recompile concrete m68k word instructions -> CEVA + SAT proof + execution parity
  (let ((cases
          (list
           (list "clrw d0"      'isa.m68k::clrw.ea    nil                        #x4240)
           (list "notw d0"      'isa.m68k::notw.ea    nil                        #x4640)
           (list "negw d0"      'isa.m68k::negw.ea    nil                        #x4440)
           (list "addqw #5,d0"  'isa.m68k::addqw.i.ea '((isa.m68k::q . 5))       #x5A40)
           (list "addqw #8,d0"  'isa.m68k::addqw.i.ea '((isa.m68k::q . 0))       #x5040)
           (list "subqw #3,d0"  'isa.m68k::subqw.i.ea '((isa.m68k::q . 3))       #x5740)
           (list "moveq #x5A,d0" 'isa.m68k::moveq.i.d '((isa.m68k::my . #x5A))   #x705A)))
        (proved 0) (ok 0) (tot 0))
    (dolist (c cases)
      (destructuring-bind (label name substs m68k-word) c
        (let ((expr (m68k-word-expr name substs)))
          (multiple-value-bind (cost plan) (ceva-compile-expr expr)
            (unless plan
              (error "failed to cover m68k ~A: expr=~S" label expr))
            (let* ((code (ceva-plan-code plan))
                   (host-expr (ceva-tile-expr code))
                   (pr (car (prove-same expr host-expr :reg-width 16 :isa 'isa.ceva::ceva))))
              (unless (eq pr :proved)
                (error "SAT proof failed for ~A: ~S vs ~S -> ~S" label expr host-expr pr))
              (incf proved)
              (let ((c-ok 0))
                (dolist (x samples)
                  (incf tot)
                  (when (= (run-m68k-word m68k-word x) (run-ceva-code code x))
                    (incf ok)
                    (incf c-ok)))
                (format t "  ~14A -> ~{~S~^ ~} cost=~D sat=~(~A~) parity=~D/~D~%"
                        label code cost pr c-ok (length samples))))))))
    (format t "single ops: ~D/~D SAT-proved, ~D/~D parity~%"
            proved (length cases) ok tot))

  ;; 3. Composed multi-instruction m68k 16-bit kernel -> CEVA
  (let* ((k-spec '((isa.m68k::addqw.i.ea ((isa.m68k::q . 5)) #x5A40)
                   (isa.m68k::notw.ea    nil                 #x4640)
                   (isa.m68k::subqw.i.ea ((isa.m68k::q . 3)) #x5740)
                   (isa.m68k::negw.ea    nil                 #x4440)))
         (guest-expr '(:rf isa.ceva::a0)))
    (dolist (step k-spec)
      (let ((e (m68k-word-expr (first step) (second step))))
        (setq guest-expr (simp (subst guest-expr '(:rf isa.ceva::a0) e :test #'equal)))))
    (multiple-value-bind (cost plan) (ceva-compile-expr guest-expr)
      (unless plan
        (error "failed to cover composed m68k kernel: ~S" guest-expr))
      (let* ((code (ceva-plan-code plan))
             (host-expr (ceva-tile-expr code))
             (pr (car (prove-same guest-expr host-expr :reg-width 16 :isa 'isa.ceva::ceva)))
             (bytes (isa.ceva:ceva-assemble code 0))
             (agree 0) (checked 0))
        (unless (eq pr :proved)
          (error "composed SAT proof failed: ~S" pr))
        (dolist (x (append samples (loop for v below 256 collect v)))
          (incf checked)
          (let ((g x))
            (dolist (step k-spec)
              (setq g (run-m68k-word (third step) g)))
            (when (= g (run-ceva-code code x))
              (incf agree))))
        (format t "kernel m68k->ceva: ~D insns -> ~{~S~^ ~} (~D bytes:~{ ~2,'0X~}) cost=~D sat=~(~A~) ~D/~D agree~%"
                (length k-spec) code (length bytes) bytes cost pr agree checked)))))
