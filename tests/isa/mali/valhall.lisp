;;;; valhall.lisp - the Valhall decoder and encoder (src/isa/mali/valhall.lisp): every instruction round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every instruction of the model's architecture is encoded 16 times with random fields (a field of an
;;;; enumeration a value of it, the others random bits; the fixed fields as the instruction has them, the
;;;; ignored reserved bits random). The run-time decoder (VA-DECODE, the decision tree) must name it, the
;;;; fields must read back as written and the word must write itself back (its ignored bits clear). Then
;;;; 20000 random words: each one decoded has that instruction's fixed bits and no other's; -1 is counted,
;;;; and checked against a plain search. Last, the encoder macro and VA-SAY-OP as a compiler writes them: the
;;;; words of Mesa's assembler-cases.txt for FADD.f32 r0, r1, r2 and MOV.i32 r1, r2 ([MESAPAN]
;;;; bifrost/valhall/test/assembler-cases.txt).

(in-package :isa.mali)

(defvar *seed* #x9E3779B97F4A7C15)
(defun rnd64 ()
  (let ((x *seed*))
    (setq x (logxor x (ash x -12)))
    (setq x (ldb (byte 64 0) (logxor x (ash x 25))))
    (setq x (logxor x (ash x -27)))
    (setq *seed* x)
    (ldb (byte 64 0) (* x #x2545F4914F6CDD1D))))
(defun rnd (n) (mod (rnd64) n))

(defun ignored-bits (ins)
  (let ((m 0))
    (dolist (r (getf (cddr ins) :reserved) m)
      (when (eq (third r) :ignore) (setq m (logior m (ash (1- (ash 1 (second r))) (first r))))))))

(defun random-fields (ins)
  (loop for f in (va-ins-fields ins)
        unless (getf (nthcdr 4 f) :exact)
          collect (destructuring-bind (name pos width type &rest plist) f
                    (declare (ignore pos plist))
                    (let ((e (and type (find-if (lambda (e) (and (string= (first e) type)
                                                                 (<= (getf (second e) :since) (va-arch)
                                                                     (getf (second e) :until))))
                                                *va-enums*))))
                      (list name (if e
                                     (let ((vs (remove-if (lambda (v) (getf (cddr v) :alias)) (cddr e))))
                                       (second (nth (rnd (length vs)) vs)))
                                     (ldb (byte width 0) (rnd64))))))))

(defvar *fixed* (mapcar (lambda (i) (list i (va-ins-fixed i) (va-ins-match i))) (va-instructions)))
(defun plain-matches (word)
  "the instructions whose fixed bits WORD has (a plain search)"
  (mapcar #'first (remove-if-not (lambda (e) (= (logand word (second e)) (third e))) *fixed*)))

(format t "model ~(~A~), Valhall v~D: ~D instructions~%" (mali-model) (va-arch) (length (va-instructions)))

(let ((words 0) (bad 0))
  (loop for ins in (va-instructions) for k from 0
        do (dotimes (n 16)
             (let* ((vals (random-fields ins))
                    (w (logior (va-encode-ct ins vals) (logand (rnd64) (ignored-bits ins))))
                    (got (va-decode w)))
               (incf words)
               (cond ((/= got k) (incf bad)
                      (format t "BAD ~A: ~16,'0X decodes to ~D~%" (va-ins-name ins) w got))
                     ((not (every (lambda (v) (= (second v) (ldb (byte (third (va-field-of ins (first v)))
                                                                        (second (va-field-of ins (first v)))) w)))
                                  vals))
                      (incf bad) (format t "BAD ~A: ~16,'0X's fields do not read back~%" (va-ins-name ins) w))
                     ((/= (va-encode-ct ins
                                        (mapcar (lambda (f) (list (first f) (ldb (byte (third f) (second f)) w)))
                                                (remove-if (lambda (f) (getf (nthcdr 4 f) :exact)) (va-ins-fields ins))))
                          (logandc2 w (ignored-bits ins)))
                      (incf bad) (format t "BAD ~A: ~16,'0X does not write itself back~%" (va-ins-name ins) w))))))
  (format t "every instruction: ~D words, ~D wrong~%" words bad))

(let ((none 0) (one 0) (bad 0))
  (dotimes (k 20000)
    (let* ((w (rnd64)) (got (va-decode w)) (m (plain-matches w)))
      (cond ((= got -1) (if m (progn (incf bad) (format t "BAD ~16,'0X: -1, but ~A matches~%" w (va-ins-name (first m))))
                            (incf none)))
            ((equal m (list (nth got (va-instructions)))) (incf one))
            (t (incf bad) (format t "BAD ~16,'0X: ~D~%" w got)))))
  (format t "20000 random words: ~D one instruction, ~D none, ~D wrong~%" one none bad))

;; the encoder macro, as a compiler writes it: FADD.f32 r0, r1, r2 (01 02 00 00 00 c0 a4 00) and MOV.i32 r1,
;; r2 (02 00 00 00 00 c1 91 00), the destination's write mask "none" narrowing as Mesa's words have it (3)
(let ((r 2))
  (format t "FADD.f32 r0, r1, r2: ~16,'0X~%MOV.i32 r1, r2: ~16,'0X~%"
          (va-encode "FADD.f32" :src0 1 :src1 r :dest_register_index 0 :dest_width_narrow 3)
          (va-encode "MOV.i32" :src0 r :dest_register_index 1 :dest_width 3)))
(va-say-op (va-decode #x00A4C00000000201))
(host-write-string (string #\Newline))

;; core:definsn registration sanity (golden-preserving)
(unless (= (length (core:isa-insn-list 'mali-valhall)) (length (va-instructions)))
  (error "mali-valhall definsn count mismatch"))
(unless (>= (va-decode #x00A4C00000000201) 0)
  (error "va-decode failed on FADD.f32"))
