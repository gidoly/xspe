;;;; exec.lisp - VLIW molecule fetch, core:definsn executor/decoder, parallel issue, commit/rollback for Crusoe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(declaim (type (simple-array (unsigned-byte 32) (64)) *crusoe-snap* *crusoe-wval*)
         (type (simple-array (unsigned-byte 8) (64)) *crusoe-wreg*))
(defparameter *crusoe-snap* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *crusoe-wval* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *crusoe-wreg* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

(defun crusoe-slot-word (slot word)
  "Combine 2-bit functional unit SLOT (+slot-alu0+/1/lsu/bru) and 32-bit atom WORD into a 34-bit DEFINSN word."
  (declare (type (unsigned-byte 8) slot) (type (unsigned-byte 32) word))
  (logior (ash (the (unsigned-byte 64) (logand slot 3)) 32)
          (logand word #xFFFFFFFF)))

(defun crusoe-illegal (cpu insn)
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 34) insn))
  (let ((slot (logand (ash insn -32) 3))
        (word (logand insn #xFFFFFFFF)))
    (declare (type (unsigned-byte 8) slot) (type (unsigned-byte 32) word))
    (setf (crusoe-exc cpu) (if (= slot +slot-bru+) +exc-illegal+ +exc-unimplemented+)
          (crusoe-exc-arg cpu) word))
  nil)

(define-executor crusoe-execute crusoe :illegal crusoe-illegal)
(define-decoder crusoe-decode crusoe)

(defun crusoe-stage-snap (cpu r-snap)
  (declare (type crusoe-cpu cpu)
           (type (simple-array (unsigned-byte 32) (64)) r-snap))
  (dotimes (i 64)
    (setf (aref (crusoe-atom-snap cpu) i) (aref r-snap i)))
  nil)

(defun crusoe-exec-alu (cpu slot-alu1 word imm32 qbit qcarry r-snap w-idx w-reg w-val)
  "Execute one ALU atom via core:definsn. Returns (values nwrites fkind fa fb pubv pubb)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 8) slot-alu1 qbit qcarry w-idx)
           (type (unsigned-byte 32) word imm32)
           (type (simple-array (unsigned-byte 32) (64)) r-snap w-val)
           (type (simple-array (unsigned-byte 8) (64)) w-reg))
  (crusoe-stage-snap cpu r-snap)
  (setf (crusoe-atom-imm32 cpu) imm32
        (crusoe-atom-qbit cpu) qbit
        (crusoe-atom-qcarry cpu) qcarry
        (crusoe-atom-wrote cpu) 0
        (crusoe-atom-fkind cpu) 0
        (crusoe-atom-fa cpu) 0
        (crusoe-atom-fb cpu) 0
        (crusoe-atom-pubv cpu) 0
        (crusoe-atom-pubb cpu) 0)
  (let ((slot (if (/= slot-alu1 0) +slot-alu1+ +slot-alu0+)))
    (declare (type (unsigned-byte 8) slot))
    (crusoe-execute cpu (crusoe-slot-word slot word)))
  (let ((nw 0))
    (declare (type (unsigned-byte 8) nw))
    (when (/= (crusoe-atom-wrote cpu) 0)
      (setf (aref w-reg w-idx) (crusoe-atom-wreg cpu)
            (aref w-val w-idx) (crusoe-atom-wval cpu)
            nw 1))
    (values nw
            (crusoe-atom-fkind cpu)
            (crusoe-atom-fa cpu)
            (crusoe-atom-fb cpu)
            (crusoe-atom-pubv cpu)
            (crusoe-atom-pubb cpu))))

(defun crusoe-exec-lsu (cpu word r-snap w-idx w-reg w-val)
  "Execute one LSU atom via core:definsn; append any register write into W-REG/W-VAL[W-IDX] -> 0 or 1."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) word)
           (type (simple-array (unsigned-byte 32) (64)) r-snap w-val)
           (type (simple-array (unsigned-byte 8) (64)) w-reg)
           (type (unsigned-byte 8) w-idx))
  (crusoe-stage-snap cpu r-snap)
  (setf (crusoe-atom-wrote cpu) 0)
  (crusoe-execute cpu (crusoe-slot-word +slot-lsu+ word))
  (if (/= (crusoe-atom-wrote cpu) 0)
      (progn
        (setf (aref w-reg w-idx) (crusoe-atom-wreg cpu)
              (aref w-val w-idx) (crusoe-atom-wval cpu))
        1)
      0))

(defun crusoe-exec-bru (cpu word pc bsize r-snap)
  "Execute one BRU atom via core:definsn. Returns (values taken target-addr)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) word pc)
           (type (unsigned-byte 8) bsize)
           (type (simple-array (unsigned-byte 32) (64)) r-snap))
  (crusoe-stage-snap cpu r-snap)
  (setf (crusoe-atom-pc cpu) pc
        (crusoe-atom-bsize cpu) bsize
        (crusoe-atom-taken cpu) 0
        (crusoe-atom-target cpu) 0)
  (crusoe-execute cpu (crusoe-slot-word +slot-bru+ word))
  (values (crusoe-atom-taken cpu) (crusoe-atom-target cpu)))

(defun crusoe-imm32-alu-p (word)
  "True when ALU0 WORD carries the long-immediate opcode mask (op & #x183 == #x183)."
  (declare (type (unsigned-byte 32) word))
  (= (logand (ash word -20) #x183) #x183))

(defun crusoe-step (cpu)
  "Execute one 64-bit or 128-bit Crusoe VLIW molecule at PC -> 1 ok, 0 stop/exc."
  (declare (type crusoe-cpu cpu))
  (when (or (/= (crusoe-stop cpu) 0) (/= (crusoe-exc cpu) 0))
    (return-from crusoe-step 0))
  (let* ((pc (crusoe-pc cpu))
         (w0 (crusoe-mem-r32 cpu pc))
         (w1 (crusoe-mem-r32 cpu (wrap 32 (+ pc 4))))
         (btype (logand (ash w1 -29) 3))
         (commit (logand (ash w1 -31) 1))
         (bsize (if (= btype 0) 16 8))
         (w2 (if (= btype 0) (crusoe-mem-r32 cpu (wrap 32 (+ pc 8))) 0))
         (w3 (if (= btype 0) (crusoe-mem-r32 cpu (wrap 32 (+ pc 12))) 0))
         (has-alu0 0) (w-alu0 0)
         (has-alu1 0) (w-alu1 0)
         (has-lsu  0) (w-lsu  0)
         (has-bru  0) (w-bru  0)
         (imm32 0)
         (qbit (crusoe-qcarry cpu))
         (nwrites 0)
         (nfkind 0) (nfa 0) (nfb 0)
         (npubv 0) (npubb 0)
         (taken 0)
         (dest (wrap 32 (+ pc bsize))))
    (declare (type (unsigned-byte 32) pc w0 w1 w2 w3 w-alu0 w-alu1 w-lsu w-bru imm32 nfa nfb dest)
             (type (unsigned-byte 8) btype commit bsize has-alu0 has-alu1 has-lsu has-bru qbit
                   nwrites nfkind npubv npubb taken))
    (cond
      ((= btype 0)
       (setq has-alu0 1 w-alu0 w1 has-alu1 1 w-alu1 w2 has-lsu 1 w-lsu w3)
       (if (= commit 0)
           (setq imm32 w0)
           (setq has-bru 1 w-bru w0)))
      ((= btype 1)
       (setq has-alu1 1 w-alu1 w0 has-lsu 1 w-lsu w1))
      ((= btype 2)
       (setq has-alu0 1 w-alu0 w1)
       (if (crusoe-imm32-alu-p w1)
           (setq imm32 w0)
           (setq has-alu1 1 w-alu1 w0)))
      (t
       (setq has-alu0 1 w-alu0 w1 has-bru 1 w-bru w0)))
    (dotimes (i 64)
      (setf (aref *crusoe-snap* i) (aref (crusoe-r cpu) i)))
    ;; Pre-compute same-bundle ALU1 divstep quotient bit for shl1s
    (when (and (/= has-alu1 0)
               (= (logand (ash w-alu1 -20) #x1FF) #x068)
               (= (logand (ash w-alu1 -29) 7) 0)
               (/= (logand (ash w-alu1 -14) #x3F) 0))
      (let* ((ra (logand (ash w-alu1 -8) #x3F))
             (rb (logand (ash w-alu1 -2) #x3F))
             (va (if (>= ra 63) 0 (aref *crusoe-snap* ra)))
             (vb (if (>= rb 63) 0 (aref *crusoe-snap* rb))))
        (declare (type (unsigned-byte 8) ra rb)
                 (type (unsigned-byte 32) va vb))
        (multiple-value-bind (r qb) (crusoe-divstep va vb (crusoe-qcarry cpu))
          (declare (type (unsigned-byte 32) r)
                   (type (unsigned-byte 8) qb))
          (setq qbit qb))))
    (when (/= has-lsu 0)
      (setq nwrites (+ nwrites (crusoe-exec-lsu cpu w-lsu *crusoe-snap* nwrites *crusoe-wreg* *crusoe-wval*))))
    (when (/= has-alu0 0)
      (multiple-value-bind (nw fk fa fb pv pb)
          (crusoe-exec-alu cpu 0 w-alu0 imm32 qbit (crusoe-qcarry cpu) *crusoe-snap* nwrites *crusoe-wreg* *crusoe-wval*)
        (declare (type (unsigned-byte 8) nw fk pv pb)
                 (type (unsigned-byte 32) fa fb))
        (setq nwrites (+ nwrites nw))
        (when (/= fk 0) (setq nfkind fk nfa fa nfb fb))
        (when (/= pv 0) (setq npubv pv npubb pb))))
    (when (/= has-alu1 0)
      (multiple-value-bind (nw fk fa fb pv pb)
          (crusoe-exec-alu cpu 1 w-alu1 imm32 qbit (crusoe-qcarry cpu) *crusoe-snap* nwrites *crusoe-wreg* *crusoe-wval*)
        (declare (type (unsigned-byte 8) nw fk pv pb)
                 (type (unsigned-byte 32) fa fb))
        (setq nwrites (+ nwrites nw))
        (when (/= fk 0) (setq nfkind fk nfa fa nfb fb))
        (when (/= pv 0) (setq npubv pv npubb pb))))
    (when (/= has-bru 0)
      (multiple-value-bind (tk tgt) (crusoe-exec-bru cpu w-bru pc bsize *crusoe-snap*)
        (declare (type (unsigned-byte 8) tk)
                 (type (unsigned-byte 32) tgt))
        (when (/= tk 0)
          (setq taken 1 dest tgt))))
    (if (/= (crusoe-exc cpu) 0)
        (progn
          (crusoe-rollback cpu)
          0)
        (progn
          (dotimes (i nwrites)
            (crusoe-set-r cpu (aref *crusoe-wreg* i) (aref *crusoe-wval* i)))
          (when (/= nfkind 0)
            (setf (crusoe-flag-kind cpu) nfkind
                  (crusoe-flag-a cpu) nfa
                  (crusoe-flag-b cpu) nfb))
          (if (/= npubv 0)
              (setf (crusoe-qcarry cpu) npubb
                    (crusoe-qpublished cpu) 1)
              (setf (crusoe-qpublished cpu) 0))
          (when (/= commit 0)
            (crusoe-commit cpu))
          (setf (crusoe-branch-taken cpu) taken
                (crusoe-npc cpu) dest
                (crusoe-pc cpu) dest)
          (when (= dest 0)
            (setf (crusoe-stop cpu) 1)
            (return-from crusoe-step 0))
          1))))

(defun crusoe-run (cpu max-bundles)
  "Run Crusoe VLIW bundles until halt, return-to-0, exception, or MAX-BUNDLES -> count executed."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) max-bundles))
  (let ((count 0))
    (declare (type (unsigned-byte 32) count))
    (loop while (and (< count max-bundles)
                     (= (crusoe-stop cpu) 0)
                     (= (crusoe-exc cpu) 0)) do
      (setq count (+ count 1))
      (when (= (crusoe-step cpu) 0)
        (return)))
    count))
