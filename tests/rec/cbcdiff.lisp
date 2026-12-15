;; The C bitcode recompiled (src/rec/cbcx86.lisp) against its interpreter: random programs of straight
;; code run by cbc-run and by rec-run from the same state must end in the same state, with the same
;; instructions counted. Lowered to C (tests/rec/tests.cmake) the blocks are real x86-64 code, reading
;; and writing the flat memory at its base.
;;
;; The programs: the instructions of *DRAWN-NAMES* (a fixed list, not the plans a build has), forward branches
;; and calls of 1 to 4
;; words (BR, BNZ, BZ, CALL), and those the blocks call the interpreter for (division, the floating
;; instructions, the conversions); the loads and stores at r250, which holds the data's address and
;; which no instruction writes. Register fields are random over all 256 registers: the first 64 are
;; those host registers may hold (the map's :held, src/rec/regmap.lisp), the rest are read and written
;; in the state, so both ways meet in one block. Each program ends with a HALT, which stops both runs
;; with the pc on it. Each runs whole, again through the cells its first run filled (linked blocks),
;; with a budget that cuts blocks, and with the recompiler off (--interp, *REC-ENABLED* 0).
(in-package :rec)

(defconstant +org+ #x10000 "the code's address")
(defconstant +data+ #x80000 "the data's address (r250)")
(defconstant +nrandom+ 40)
(defconstant +rlen+ 48)
(defconstant +none+ #xFFFFFFFFFFFFFFFF "no stop address")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +base+ 250 "the register that holds the data's address")
  (defvar *seed* 20261207)
  (defun lcg (n)
    "a deterministic pseudo-random integer below N (the same in every Lisp)"
    (setq *seed* (ldb (byte 64 0) (+ (* *seed* 6364136223846793005) 1442695040888963407)))
    (mod (ash *seed* -24) n))
  (defun lcg64 () (logior (ash (lcg (ash 1 32)) 32) (lcg (ash 1 32))))

  ;; interpreted in the blocks (no plan): division, the floating instructions, the conversions
  (defparameter *other-names*
    (loop for n in '("DIVU" "DIVS" "REMU" "REMS" "FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FEQ" "FNE" "FLT" "FLE"
                     "FCVT" "FTOI" "FTOU")
          append (loop for w in (if (char= (char n 0) #\F) '(32 64) '(8 16 32 64))
                       collect (format nil "~A~D" n w))))

  (defparameter *drawn-names*
    '("ADD16" "ADD32" "ADD64" "ADD8" "ADDI" "AMOADD16" "AMOADD32" "AMOADD64" "AMOADD8" "AMOAND16" "AMOAND32"
      "AMOAND64" "AMOAND8" "AMOOR16" "AMOOR32" "AMOOR64" "AMOOR8" "AMOXCHG16" "AMOXCHG32" "AMOXCHG64" "AMOXCHG8"
      "AMOXOR16" "AMOXOR32" "AMOXOR64" "AMOXOR8" "AND16" "AND32" "AND64" "AND8" "BNZ" "BR" "BZ" "CALL" "CALLR"
      "DIVS16" "DIVS32" "DIVS64" "DIVS8" "DIVU16" "DIVU32" "DIVU64" "DIVU8" "EQ16" "EQ32" "EQ64" "EQ8" "FADD32"
      "FADD64" "FCVT32" "FCVT64" "FDIV32" "FDIV64" "FENCE" "FEQ32" "FEQ64" "FLE32" "FLE64" "FLT32" "FLT64"
      "FMUL32" "FMUL64" "FNE32" "FNE64" "FSQRT32" "FSQRT64" "FSUB32" "FSUB64" "FTOI32" "FTOI64" "FTOU32"
      "FTOU64" "ITOF32" "ITOF64" "JR" "LD16" "LD32" "LD64" "LD8" "LDA16" "LDA32" "LDA64" "LDA8" "LES16" "LES32"
      "LES64" "LES8" "LEU16" "LEU32" "LEU64" "LEU8" "LI" "LIH" "LTS16" "LTS32" "LTS64" "LTS8" "LTU16" "LTU32"
      "LTU64" "LTU8" "MUL16" "MUL32" "MUL64" "MUL8" "NE16" "NE32" "NE64" "NE8" "OR16" "OR32" "OR64" "OR8"
      "REMS16" "REMS32" "REMS64" "REMS8" "REMU16" "REMU32" "REMU64" "REMU8" "SEXT16" "SEXT32" "SEXT64" "SEXT8"
      "SHL16" "SHL32" "SHL64" "SHL8" "SHRS16" "SHRS32" "SHRS64" "SHRS8" "SHRU16" "SHRU32" "SHRU64" "SHRU8"
      "ST16" "ST32" "ST64" "ST8" "STL16" "STL32" "STL64" "STL8" "SUB16" "SUB32" "SUB64" "SUB8" "UTOF32" "UTOF64"
      "XOR16" "XOR32" "XOR64" "XOR8" "ZEXT16" "ZEXT32" "ZEXT64" "ZEXT8")
    "the instructions the random programs draw from: a fixed list of the description's names (those
     with plans on the all-features host, src/isa/x86/hostall.lisp, when it was written), so that the
     programs, and the golden file, are the same whatever plans a build's CPU and cost model give
     (REC-COVERED-NAMES differs between them); what has no plan in a build is interpreted in its blocks")

  (defun cbc-names ()
    "the instructions of straight code: those that branch or leave (REC-AUTO-ENDS-BLOCK-P) only as the
     program's branches (RANDOM-BRANCH) and its end"
    (remove-if (lambda (n) (rec-auto-ends-block-p (find-insn 'isa.cbc::cbc (intern n :isa.cbc)) 'isa.cbc::cbc))
               (remove-duplicates (append *drawn-names* *other-names*)
                                  :test #'string=)))

  (defun random-reg (dest)
    "a register: any but the data's base as a destination; mostly the first 64 (held), else any"
    (let ((r (if (= (lcg 3) 0) (lcg 256) (lcg 64))))
      (if (and dest (= r +base+)) (- +base+ 1) r)))

  (defun field-value (insn n w)
    "a random value of field N (W bits) of INSN"
    (let* ((name (symbol-name (insn-name insn)))
           ;; the loads, stores, compare-and-swaps and read-modify-writes: at the data's base
           (mem (some (lambda (p) (eql (search p name) 0)) '("LD" "ST" "CAS" "AMO"))))
      (cond ((and mem (string= n "RA")) +base+)
            ((and mem (string= n "IMM")) (lcg 4096))
            ((string= n "RD") (random-reg t))
            ((member n '("RA" "RB") :test #'string=) (random-reg nil))
            ;; li and lih: any 32 bits as a signed value; addi: any 16
            ((string= n "IMM") (- (lcg (ash 1 w)) (ash 1 (- w 1))))
            (t (lcg (ash 1 w))))))

  (defun random-insn ()
    (let* ((names (cbc-names))
           (insn (find-insn 'isa.cbc::cbc (intern (nth (lcg (length names)) names) :isa.cbc))))
      (cbc-word insn (loop for (f nil w) in (insn-fields insn)
                           append (list (intern (symbol-name f) :keyword) (field-value insn (symbol-name f) w))))))

  (defun cbc-word (insn fields)
    "the word of INSN with FIELDS (a plist), a signed immediate given as its two's complement"
    (let ((fs (loop for (k v) on fields by #'cddr
                    for w = (third (find (symbol-name k) (insn-fields insn) :key (lambda (f) (symbol-name (first f)))
                                         :test #'string=))
                    append (list k (ldb (byte w 0) v)))))
      (apply #'isa-encode 'isa.cbc::cbc (insn-name insn) fs)))

  (defparameter *branch-names* '("BR" "BNZ" "BZ" "CALL"))

  (defun random-branch ()
    "a forward branch or call 1 to 4 words past the next one"
    (let ((insn (find-insn 'isa.cbc::cbc (intern (nth (lcg (length *branch-names*)) *branch-names*) :isa.cbc)))
          (words (+ 2 (lcg 4))))
      (cbc-word insn (loop for (f nil w) in (insn-fields insn)
                           for n = (symbol-name f)
                           append (list (intern n :keyword) (if (string= n "IMM") (* 8 words) (random-reg nil)))))))

  (defun all-programs ()
    "straight code with a branch at times, every target in the program or its HALT"
    (loop repeat +nrandom+
          collect (append (loop for i below +rlen+
                                collect (if (and (<= i (- +rlen+ 5)) (= (lcg 5) 0))
                                            (random-branch)
                                            (random-insn)))
                          (list (isa-encode 'isa.cbc::cbc 'isa.cbc::halt))))))

(defmacro define-programs ()
  (let* ((progs (all-programs)) (words (apply #'append progs)))
    `(progn
       (defconstant +nprogs+ ,(length progs))
       (defconstant +plen+ ,(+ +rlen+ 1))
       (declaim (type (simple-array u64 (,(length words))) *words*)
                (type (simple-array u64 (,(* 256 (length progs)))) *init*))
       (defparameter *words* (make-array ,(length words) :element-type '(unsigned-byte 64)
                                                         :initial-contents ',words))
       ;; per program: r0-r255, of 64, 32 or 8 bits, or a double's bits
       (defparameter *init*
         (make-array ,(* 256 (length progs)) :element-type '(unsigned-byte 64)
                     :initial-contents ',(loop repeat (* 256 (length progs))
                                               collect (let ((v (lcg64)))
                                                         (case (lcg 5)
                                                           (0 (logand v #xFFFFFFFF))
                                                           (1 (logand v #xFF))
                                                           ;; a double between 1 and 2, or its negative
                                                           (2 (logior #x3FF0000000000000 (logand v #x800FFFFFFFFFFFFF)))
                                                           (t v)))))))))

(define-programs)

(declaim (type isa.cbc::cbc *a* *b*) (type (simple-array u64 (1536)) *a-data*))
(defvar *a* (isa.cbc::make-cbc))
(defvar *b* (isa.cbc::make-cbc))
(defparameter *a-data* (make-array 1536 :element-type '(unsigned-byte 64) :initial-element 0)
  "the data as the interpreted run left it")

(defun load-program (k)
  (declare (type u32 k))
  (dotimes (i +plen+)
    (isa.cbc::cbc-store 64 (+ +org+ (* 8 i)) (aref *words* (+ (* k +plen+) i)))))

(defun init (cpu k)
  "the state program K starts from, and its data"
  (declare (type isa.cbc::cbc cpu) (type u32 k))
  (dotimes (i 256) (setf (aref (isa.cbc::cbc-r cpu) i) (aref *init* (+ (* 256 k) i))))
  (setf (aref (isa.cbc::cbc-r cpu) +base+) +data+
        (isa.cbc::cbc-pc cpu) +org+ (isa.cbc::cbc-npc cpu) +org+ (isa.cbc::cbc-exc cpu) 0)
  (dotimes (i 1024) (isa.cbc::cbc-store 64 (+ +data+ (* 8 i)) (wrap 64 (* (+ i 1) #x9E3779B97F4A7C15)))))

(defun mix (h x)
  (declare (type u64 h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

(defun state-hash (cpu)
  "the registers, the pc, the exception and the data (its 8 KiB and the 4 KiB past them a store may reach)"
  (declare (type isa.cbc::cbc cpu))
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i 256) (setq h (mix h (aref (isa.cbc::cbc-r cpu) i))))
    (setq h (mix h (isa.cbc::cbc-pc cpu)))
    (setq h (mix h (isa.cbc::cbc-exc cpu)))
    (dotimes (i 1536) (setq h (mix h (isa.cbc::cbc-load 64 (+ +data+ (* 8 i))))))
    h))

(defun same-p (a b)
  "A and B alike, the data the memory holds after B against what A left (*a-data*): each register that
   differs said, and the first four data words"
  (declare (type isa.cbc::cbc a b))
  (let ((ok t) (said 0))
    (declare (type u32 said))
    (dotimes (i 1536)
      (let ((v (isa.cbc::cbc-load 64 (+ +data+ (* 8 i)))))
        (unless (= v (aref *a-data* i))
          (setq ok nil)
          (when (< said 4)
            (setq said (+ said 1))
            (host-write-string " data+") (host-write-hex (* 8 i) 4) (host-write-string " ")
            (host-write-hex (aref *a-data* i) 16) (host-write-string "/") (host-write-hex v 16)))))
    (dotimes (i 256)
      (unless (= (aref (isa.cbc::cbc-r a) i) (aref (isa.cbc::cbc-r b) i))
        (setq ok nil)
        (host-write-string " r") (host-write-dec i) (host-write-string " ")
        (host-write-hex (aref (isa.cbc::cbc-r a) i) 16) (host-write-string "/")
        (host-write-hex (aref (isa.cbc::cbc-r b) i) 16)))
    (unless (= (isa.cbc::cbc-pc a) (isa.cbc::cbc-pc b))
      (setq ok nil)
      (host-write-string " pc ") (host-write-hex (isa.cbc::cbc-pc a) 8) (host-write-string "/")
      (host-write-hex (isa.cbc::cbc-pc b) 8))
    (and ok (= (isa.cbc::cbc-exc a) (isa.cbc::cbc-exc b)))))

(defun run-one (k budget on)
  "program K interpreted, then by rec-run (the recompiler ON 1, or off) in runs of at most BUDGET
   instructions"
  (declare (type u32 k budget) (type u8 on))
  (let ((na 0) (nb 0) (ha 0) (hb 0) (ran (rec-ran)))
    (declare (type u32 na nb) (type u64 ha hb ran))
    (init *a* k)
    (setq na (isa.cbc::cbc-run *a* 10000))
    (setq ha (state-hash *a*))
    (dotimes (i 1536) (setf (aref *a-data* i) (isa.cbc::cbc-load 64 (+ +data+ (* 8 i)))))
    (init *b* k)
    (setq *rec-enabled* on)
    (loop
      (when (or (/= (isa.cbc::cbc-exc *b*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *b* +none+ budget))))
    (setq *rec-enabled* 1)
    (setq hb (state-hash *b*) ran (- (rec-ran) ran))
    (host-write-string "prog ") (host-write-dec k) (host-write-string " budget ") (host-write-dec budget)
    (when (= on 0) (host-write-string " interpreted"))
    (host-write-string ": ") (host-write-dec na) (host-write-string " steps to word ")
    (host-write-dec (floor (- (isa.cbc::cbc-pc *a*) +org+) 8)) (host-write-string " exception ")
    (host-write-dec (isa.cbc::cbc-exc *a*)) (host-write-string ", state ") (host-write-hex ha 16)
    ;; a whole recompiled run's blocks hold every instruction it ran: none is stepped, as every block fits
    (if (and (same-p *a* *b*) (= na nb) (= ha hb) (or (< budget 10000) (= on 0) (= ran nb)))
        (host-write-string " same")
        (progn (host-write-string " DIFFER: rec ") (host-write-dec nb) (host-write-string " steps (")
               (host-write-dec ran) (host-write-string " counted in blocks), state ") (host-write-hex hb 16)))
    (host-newline)))

(define-entry main "main" ()
  (dotimes (k +nprogs+)
    (rec-reset)
    (load-program k)
    (run-one k 10000 1)
    (run-one k 10000 1)
    (run-one k (+ 1 (mod k 7)) 1))
  (run-one 0 10000 0)
  (host-write-string "blocks ") (host-write-udec *rec-blocks*)
  (host-write-string ", run ") (host-write-udec (rec-entered))
  (host-write-string ", went on through a link ") (host-write-udec (rec-linked))
  (host-write-string "; translated native ") (host-write-udec *rec-native*)
  (host-write-string ", interpreted ") (host-write-udec *rec-fallback*)
  (host-write-string "; run in blocks ") (host-write-udec (rec-ran))
  (host-write-string ", native ") (host-write-udec (rec-ran-native))
  (host-newline)
  (when (or (< *rec-native* 3220) (> *rec-fallback* 212) (< (rec-ran-native) 3359))
    (host-write-string "FAIL: cost regression vs legacy baseline")
    (host-newline)
    (return-from main 1))
  0)

#-ctil (main)
