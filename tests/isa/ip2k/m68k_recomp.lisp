;;;; m68k_recomp.lisp - Automatic m68k -> IP2K instruction selection, SAT proof, and execution parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates Ubicom IP2K in its host role (src/isel/ip2k.lisp):
;;;;   1. Auto-extracts IP2K host tiles directly from DEFIP2K semantics (no hand-written rules).
;;;;   2. Extracts Motorola 68000 (isa.m68k::m68000) semantics via GUEST-WRITES,
;;;;      projects byte results onto IP2K W, tiles automatically via COVER / EG-TILE,
;;;;      and SAT-proves each plan equivalent via PROVE-SAME.
;;;;   3. Assembles each plan into 16-bit IP2K machine words, runs via IP2K-STEP,
;;;;      and verifies 100% execution parity against M68000-EXECUTE (including a
;;;;      composed multi-instruction m68k byte kernel checked over all 256 inputs).

(in-package :isel)

(defun m68k-byte-expr (name &optional substs)
  "Extract the 8-bit byte result expression of m68000 instruction NAME on D0 (mapped to IP2K W)."
  (let* ((insn (find-insn 'isa.m68k::m68000 name))
         (assume (sublis substs (guest-assumptions insn)))
         (ws (guest-writes insn assume))
         (dest (find-if (lambda (w)
                          (and (consp (car w)) (eq (caar w) :reg)))
                        ws))
         (raw (sublis substs (cdr dest)))
         ;; Byte operations emit (DPB byte-expr (BYTE 8 0) reg); MOVEQ emits full 32-bit expr.
         (byte-val (if (and (consp raw) (eq (car raw) 'dpb))
                       (second raw)
                       raw))
         (proj (subst '(:rf isa.ip2k::w) '(wrap 8 (:reg isa.m68k::er))
                      (subst '(:rf isa.ip2k::w) '(:reg isa.m68k::er)
                             (subst '(:rf isa.ip2k::w) '(:reg isa.m68k::dx)
                                    byte-val :test #'equal)
                             :test #'equal)
                      :test #'equal)))
    (simp `(wrap 8 ,proj))))

(defun ip2k-tile-expr (code)
  "Compose the symbolic W expression produced by executing IP2K tile list CODE."
  (let ((e '(:rf isa.ip2k::w)))
    (dolist (inst code (simp e))
      (let* ((insn (find-insn 'isa.ip2k::ip2k (car inst)))
             (imms (remove-if-not #'symbolp (insn-asm insn)))
             (bindings (mapcar #'cons imms (cdr inst)))
             (tile-val (nth-value 1 (ip2k-insn-result insn))))
        (setq e (subst e '(:rf isa.ip2k::w) (sublis bindings tile-val) :test #'equal))))))

(defun ip2k-compile-expr (expr &optional leaves)
  "Automatically cover 8-bit EXPR using IP2K host tiles (cheapest of COVER and EG-TILE)."
  (with-isel-host ((ip2k-host 'isa.ip2k::ip2k))
    (multiple-value-bind (tc tp) (cover expr :w leaves (make-hash-table :test 'equal))
      (multiple-value-bind (ec ep) (let ((*field-widths* leaves)) (eg-tile (static-split expr) :w))
        (if (and ec (or (null tc) (< ec tc)))
            (values ec ep)
            (values tc tp))))))

(defun run-m68k-byte (word d0-val)
  "Run one 16-bit m68000 instruction WORD on D0=D0-VAL -> low 8 bits of D0."
  (let ((cpu (isa.m68k::make-m68k)))
    (setf (aref (isa.m68k::m68k-d cpu) 0) d0-val)
    (isa.m68k::m68000-execute cpu (ash word 16))
    (logand (aref (isa.m68k::m68k-d cpu) 0) #xFF)))

(defun run-ip2k-code (code w0)
  "Assemble and execute IP2K instruction list CODE from W=W0 -> final W."
  (let ((cpu (isa.ip2k:make-ip2k))
        (bytes (isa.ip2k:ip2k-assemble code 0)))
    (isa.ip2k:ip2k-start cpu 0)
    (loop for b in bytes for a from 0 do (core:mem-write 8 a b :big))
    (setf (isa.ip2k:ip2k-w cpu) (logand w0 #xFF))
    (isa.ip2k:ip2k-run cpu (length code))
    (isa.ip2k:ip2k-w cpu)))

(let ((*print-pretty* nil)
      (samples '(0 1 #x0F #x42 #x7F #x80 #xA5 #xFE #xFF)))
  ;; 1. Auto-extracted IP2K host tiles
  (let ((tiles (ip2k-tiles 'isa.ip2k::ip2k)))
    (format t "ip2k host tiles (~D):~{ ~(~A~)~}~%"
            (length tiles) (mapcar (lambda (tl) (getf tl :op)) tiles)))

  ;; 2. Auto-recompile concrete m68k byte instructions -> IP2K + SAT proof + execution parity
  (let ((cases
          (list
           (list "clrb d0"      'isa.m68k::clrb.ea   nil                            #x4280)
           (list "notb d0"      'isa.m68k::notb.ea   nil                            #x4600)
           (list "negb d0"      'isa.m68k::negb.ea   nil                            #x4400)
           (list "addqb #5,d0"  'isa.m68k::addqb.i.ea '((isa.m68k::q . 5))          #x5A00)
           (list "addqb #8,d0"  'isa.m68k::addqb.i.ea '((isa.m68k::q . 0))          #x5000)
           (list "subqb #3,d0"  'isa.m68k::subqb.i.ea '((isa.m68k::q . 3))          #x5700)
           (list "moveq #x5A,d0" 'isa.m68k::moveq.i.d '((isa.m68k::my . #x5A))      #x705A)))
        (proved 0) (ok 0) (tot 0))
    (dolist (c cases)
      (destructuring-bind (label name substs m68k-word) c
        (let ((expr (m68k-byte-expr name substs)))
          (multiple-value-bind (cost plan) (ip2k-compile-expr expr)
            (unless plan
              (error "failed to cover m68k ~A: expr=~S" label expr))
            (let* ((code (ip2k-plan-code plan))
                   (host-expr (ip2k-tile-expr code))
                   (pr (car (prove-same expr host-expr :reg-width 8 :isa 'isa.ip2k::ip2k))))
              (unless (eq pr :proved)
                (error "SAT proof failed for ~A: ~S vs ~S -> ~S" label expr host-expr pr))
              (incf proved)
              (dolist (x samples)
                (incf tot)
                (let ((gm (run-m68k-byte m68k-word x))
                      (hm (run-ip2k-code code x)))
                  (if (= gm hm)
                      (incf ok)
                      (error "mismatch on ~A (in=#x~2,'0X): m68k=#x~2,'0X ip2k=#x~2,'0X"
                             label x gm hm))))
              (format t "  ~14A [cost=~D] ->~{ ~(~A~)~} | sat=~(~A~) | parity=~D/~D~%"
                      label cost code pr (length samples) (length samples)))))))
    (format t "m68k -> ip2k single-insn: ~D/~D SAT-proved, ~D/~D runs match~%"
            proved (length cases) ok tot))

  ;; 3. Composed m68k byte kernel: addqb #5,d0 -> notb d0 -> subqb #3,d0 -> negb d0
  (let* ((steps-spec (list (list 'isa.m68k::addqb.i.ea '((isa.m68k::q . 5)) #x5A00)
                           (list 'isa.m68k::notb.ea    nil                  #x4600)
                           (list 'isa.m68k::subqb.i.ea '((isa.m68k::q . 3)) #x5700)
                           (list 'isa.m68k::negb.ea    nil                  #x4400)))
         (composed '(:rf isa.ip2k::w)))
    (dolist (st steps-spec)
      (let ((step-e (m68k-byte-expr (first st) (second st))))
        (setq composed (simp (subst composed '(:rf isa.ip2k::w) step-e :test #'equal)))))
    (multiple-value-bind (cost plan) (ip2k-compile-expr composed)
      (unless plan (error "failed to cover composed kernel: ~S" composed))
      (let* ((code (ip2k-plan-code plan))
             (host-expr (ip2k-tile-expr code))
             (pr (car (prove-same composed host-expr :reg-width 8 :isa 'isa.ip2k::ip2k)))
             (bytes (isa.ip2k:ip2k-assemble code 0))
             (agree 0))
        (unless (eq pr :proved) (error "SAT proof failed for composed kernel: ~S" pr))
        (dotimes (x 256)
          (let ((v x))
            (dolist (st steps-spec)
              (setq v (run-m68k-byte (third st) v)))
            (when (= v (run-ip2k-code code x))
              (incf agree))))
        (format t "m68k kernel -> ip2k [cost=~D]:~{ ~(~A~)~}, bytes~{ ~2,'0X~}, sat=~(~A~), ~D/256 agree~%"
                cost code bytes pr agree)
        (unless (= agree 256)
          (error "kernel parity mismatch: ~D/256" agree))))))
