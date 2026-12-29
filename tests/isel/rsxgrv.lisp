;;;; rsxgrv.lisp - RSX fragment programs as grv graphs (src/isel/rsxgrv.lisp) against FP-RUN, bit for bit, on eight lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each program is assembled (fp-assemble), written to guest memory, run by FP-RUN on a SHADE per lane
;;;; and as a graph by GRVRUN on eight lanes with the same inputs; the outputs are read as
;;;; PRESENT-SW-FRAGMENT reads them (R0 R2 R3 R4 or H0 H4 H6 H8, R1.z) and compared bit for bit, and the
;;;; kill masks. Inputs: random bits and floats, and IEEE's special values (zeros, infinities, NaNs,
;;;; denormals, the edges of the halves). Programs: random ALU sequences over every covered operation
;;;; (sources' swizzles, negation, absolute value, precision; H and R aliasing; conditions, setcc, masks,
;;;; saturation, scale, precision), then nested IFEs, LOOP and REP with BRK and aL inputs, KIL, RET,
;;;; constants. Derivatives and samples: core's hooks give 0 (SHADE-DERIVATIVE, SHADE-SAMPLE) as
;;;; GRVRUN-SAMPLE does; a derivative is compared where the quads are uniform, and else against the quad's
;;;; differences computed here. The identities the cover reads (*RSXGRV-REWRITES*) are proved by SAT.

(in-package :isel)

(defvar *rgt-seed* 12345)
(defun rgt-rand (n)
  "a pseudo-random integer below N (a 64-bit LCG, Knuth's MMIX constants)"
  (setq *rgt-seed* (ldb (byte 64 0) (+ (* *rgt-seed* 6364136223846793005) 1442695040888963407)))
  (mod (ash *rgt-seed* -33) n))

(defparameter *rgt-specials*
  '(#x00000000 #x80000000 #x7F800000 #xFF800000 #x7FC00000 #x7F800001 #xFFC00001 #x00000001 #x807FFFFF
    #x477FE000 #x477FF000 #x47800000 #xC77FE000 #x3F800000 #xBF800000 #x3F000000 #x38800000 #x33800000
    #x40000000 #xC0400000 #x3E800000 #x3FC00000))

(defun rgt-value ()
  (case (rgt-rand 4)
    (0 (nth (rgt-rand (length *rgt-specials*)) *rgt-specials*))
    (1 (rgt-rand #x100000000))
    (t (logior (ash (rgt-rand 2) 31) (ash (+ 112 (rgt-rand 32)) 23) (rgt-rand #x800000)))))

(defvar *rgt-in* (make-array (* 8 64) :initial-element 0) "lane l's input word k at 64l + k")

(defun rgt-inputs (&optional quads finite)
  "random inputs for the eight lanes; QUADS: the four lanes of a quad equal; FINITE: no infinities or NaNs"
  (dotimes (l 8)
    (dotimes (k 60)
      (setf (aref *rgt-in* (+ (* 64 l) k))
            (if (and quads (/= (mod l 4) 0))
                (aref *rgt-in* (+ (* 64 (* 4 (floor l 4))) k))
                (let ((v (rgt-value)))
                  (loop while (and finite (= (ldb (byte 8 23) v) 255)) do (setq v (rgt-value)))
                  v))))
    ;; SSA: 1 or -1
    (dotimes (c 4) (setf (aref *rgt-in* (+ (* 64 l) 56 c)) (if (= (mod l 3) 0) #xBF800000 #x3F800000)))))

(defvar *rgt-frame* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *rgt-banks* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *rgt-address* #x20000)

(defun rgt-store (slots)
  (setq *rgt-address* (+ *rgt-address* #x4000))
  (loop for w in (isa.rsx::fp-memory-words slots) for a from *rgt-address* by 4 do (mem-write 32 a w))
  *rgt-address*)

(defun rgt-expect (sh control k)
  "output K as PRESENT-SW-FRAGMENT reads it from SH (16 the depth); 20..43 R0..R5's words, 44..51 the
   condition registers'"
  (cond ((>= k 44) (aref (sh-cc sh) (- k 44)))
        ((>= k 20) (aref (sh-temp sh) (- k 20)))
        ((= k 16)
      (aref (sh-temp sh) 6))
        (t
      (let* ((tg (floor k 4)) (c (mod k 4)) (r (if (= tg 0) 0 (+ tg 1))))
        (if (logtest control #x40)
            (aref (sh-temp sh) (+ (* 4 r) c))
            (fcvt :f32 :f16 :rne (ldb (byte 16 (* 16 (logand c 1))) (aref (sh-temp sh) (+ (* 4 r) (ash c -1))))))))))

(defvar *rgt-mismatch-lines* 0)

(defun rgt-list (address)
  "the program at ADDRESS listed"
  (let ((s 0) (n (isa.rsx:fp-length address 4096)))
    (loop while (< s n)
          do (let ((insn (isa.rsx:fp-fetch address s)))
               (format t "    ~D: ~A~%" s (isa.rsx::fp-disassemble insn))
               (setq s (+ s 1 (isa.rsx:fp-has-constant insn)))))))

(defun rgt-run (name address control &key (runs 4) quads finite deriv)
  "PROGRAM at ADDRESS through FP-RUN and the graph on RUNS sets of eight lanes -> (matches mismatches);
   DERIV: the expected outputs from the quads' differences of what FP-RUN gives without them"
  (when (= (rsxgrv-fp-graph address control) 0)
    (format t "~A: refused: " name) (rsxgrv-why-say *rsxgrv-why*) (terpri)
    (return-from rgt-run nil))
  ;; R0..R5's words and the condition registers as outputs 20..51 too (the translator's last state): a
  ;; value the presenter does not read is compared as well
  (let ((s (grv "state0" :imm 1)))
    (dotimes (k 24) (setq s (grv "output" s (aref *rg-st* k) :imm (+ 20 k))))
    (dotimes (k 8) (setq s (grv "output" s (aref *rg-st* (+ +rg-cc+ k)) :imm (+ 44 k))))
    (grv-root s))
  (grv-dead)
  (dotimes (i 4096) (setf (aref *rgt-banks* i) 0))
  (rsxgrv-fp-constants address *rgt-banks*)
  (let ((match 0) (miss 0) (outs (append '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15) (if (logtest control #x0E) '(16) nil)
                     (loop for k from 20 below 52 collect k))))
    (dotimes (run runs)
      (rgt-inputs quads finite)
      (dotimes (i 8192) (setf (aref *rgt-frame* i) 0))
      (dotimes (l 8)
        (dotimes (k 60)
          (let ((v (aref *rgt-in* (+ (* 64 l) k))))
            (setf (aref *rgt-frame* (+ +gf-in+ (* 8 k) l))
                  (if (>= k 56) (if (= v #x3F800000) #xFFFFFFFF 0) v)))))
      (setf (aref *rgt-frame* +gf-ctl+) 255 (aref *rgt-frame* (+ +gf-ctl+ 1)) 255)
      (let ((why (grvrun *rgt-frame* *rgt-banks*)) (exp (make-array (* 8 52) :initial-element 0)) (killed 0))
        (unless (= why 0) (format t "~A: grvrun refused ~D~%" name why))
        (dotimes (l 8)
          (let ((sh (make-shade)))
            (shade-reset sh)
            (dotimes (k 60) (setf (aref (sh-in sh) k) (aref *rgt-in* (+ (* 64 l) k))))
            (isa.rsx:fp-run sh address 65536)
            (when (= (sh-killed sh) 1) (setq killed (logior killed (ash 1 l))))
            (dolist (k outs) (setf (aref exp (+ (* 52 l) k)) (rgt-expect sh control k)))))
        (when deriv (funcall deriv exp))
        (if (= killed (aref *rgt-frame* (+ +gf-ctl+ 2)))
            (incf match)
            (progn (incf miss)
                   (when (< *rgt-mismatch-lines* 40)
                     (incf *rgt-mismatch-lines*)
                     (format t "  ~A run ~D: killed ~2,'0X, the graph ~2,'0X~%" name run killed
                             (aref *rgt-frame* (+ +gf-ctl+ 2))))))
        (dotimes (l 8)
          (unless (logbitp l killed)
            (dolist (k outs)
              (let ((got (aref *rgt-frame* (+ +gf-out+ (* 8 k) l))))
                (if (= got (aref exp (+ (* 52 l) k)))
                    (incf match)
                    (progn (incf miss)
                           (when (< *rgt-mismatch-lines* 40)
                             (incf *rgt-mismatch-lines*)
                             (format t "  ~A run ~D lane ~D output ~D: FP-RUN ~8,'0X, the graph ~8,'0X~%"
                                     name run l k (aref exp (+ (* 52 l) k)) got))))))))))
    (format t "~A: ~D nodes live, ~D match, ~D differ~%" name (grv-dead) match miss)
    (when (> miss 0) (rgt-list address))
    (list match miss)))

;;; ---- the identities the cover reads

(dolist (r *rsxgrv-rewrites*)
  (destructuring-bind (name vars pattern replacement) r
    ;; the same conversion of two operands: the operands proved equal (the bit-blaster has no FCVT)
    (let ((res (if (and (eq (car pattern) 'fcvt) (equal (butlast pattern) (butlast replacement)))
                   (prove-same (car (last pattern)) (car (last replacement)) :fields (mapcar (lambda (v) (cons v 32)) vars))
                   (prove-same pattern replacement :fields (mapcar (lambda (v) (cons v 32)) vars)))))
      (format t "rewrite ~(~A~): ~(~A~)~%" name (car res)))))
(dolist (r *rsxgrv-spellings*)
  (destructuring-bind (name vars form spelling) r
    (format t "spelling ~(~A~): ~(~A~)~%" name
            (car (prove-same form spelling :fields (mapcar (lambda (v) (cons v 32)) vars))))))

;;; ---- the three hand-written DEFLANEs against their DEFINSN / core specs (#5257)

;; 1. vp-arl-lane vs VARL's DEFINSN (executed via VP-RUN) over corner cases:
;;    +/-0, denormals, fractions, ends of s32 range, large exponents, +/-Inf, NaNs
(let ((prog (make-array 2176 :element-type '(unsigned-byte 32) :initial-element 0))
      (sh (make-shade))
      (insn (isa.rsx::vp-assemble :vec 'isa.rsx::varl :dtmp 0 :src0 (isa.rsx::vp-src-bits :input 0) :isrc 0 :end t))
      (cases '(#x00000000 #x80000000 #x00000001 #x80000001 #x007FFFFF #x807FFFFF
               #xBF000000 #x3F000000 #xBF7FFFFF #x3F7FFFFF #xBF800000 #x3F800000
               #xBF800001 #x3F800001 #xBFC00000 #x3FC00000
               #x4EFFFFFF #xCEFFFFFF #x4F000000 #xCF000000 #x4F000001 #xCF000001
               #x4F800000 #xCF800000 #x5A800001 #xDA800001 #x5B000000 #xDB000000
               #x5E800000 #xDE800000 #x5F000000 #xDF000000 #x7F7FFFFF #xFF7FFFFF
               #x7F800000 #xFF800000 #x7FC00000 #x7F800001 #xFFC00000 #xFFFFFFFF))
      (match 0) (miss 0))
  (dotimes (w 4) (setf (aref prog w) (ldb (byte 32 (* 32 (- 3 w))) insn)))
  (dolist (x cases)
    (shade-reset sh)
    (setf (aref (sh-in sh) 0) x)
    (isa.rsx:vp-run sh prog 0 16)
    (let ((want (aref (sh-addr sh) 0))
          (got (isa.rsx::vp-arl-lane x)))
      (if (= got want) (incf match)
          (progn (incf miss) (format t "  vp-arl-lane ~8,'0X: got ~8,'0X, VARL ~8,'0X~%" x got want)))))
  (format t "deflane vp-arl-lane: ~D match, ~D differ~%" match miss)
  (when (> miss 0) (error "isel_rsxgrv: vp-arl-lane differed on ~D cases" miss)))

;; 2. fp-signed-tex-lane vs texture.lisp +rsx-tex-snorm-*+ and UP4 (shade-unpack-snorm8) on all 256 unorm8 bytes
(let ((match 0) (miss 0))
  (dotimes (b 256)
    (let* ((x (vec4-ref (shade-unpack-unorm8 b) 0))
           (got (isa.rsx::fp-signed-tex-lane x))
           (want-up4 (vec4-ref (shade-unpack-snorm8 b) 0))
           (s (* (bits-f32 x) isa.rsx::+rsx-tex-snorm-scale+))
           (v (if (>= s isa.rsx::+rsx-tex-snorm-half+) (- s isa.rsx::+rsx-tex-snorm-bias+) s))
           (want-tex (f32-bits (max (/ v isa.rsx::+rsx-tex-snorm-max+) isa.rsx::+rsx-tex-snorm-floor+))))
      (if (and (= got want-up4) (= got want-tex))
          (incf match)
          (progn (incf miss)
                 (format t "  fp-signed-tex-lane byte ~D (~8,'0X): got ~8,'0X, up4 ~8,'0X, tex ~8,'0X~%"
                         b x got want-up4 want-tex)))))
  (format t "deflane fp-signed-tex-lane: ~D match, ~D differ~%" match miss)
  (when (> miss 0) (error "isel_rsxgrv: fp-signed-tex-lane differed on ~D cases" miss)))

;; 3. fp-z24-bits vs core:f32-round-half-up of clamp(x, 0, 1) * 16777215 over corner cases
(let ((cases (list #x00000000 #x80000000 #xBF800000 #x00000001 #x80000001
                   (f32-bits 0.25) (f32-bits 0.5) (f32-bits (/ 8388607.0 16777215.0))
                   (f32-bits (/ 8388608.0 16777215.0)) (f32-bits (/ 8388609.0 16777216.0))
                   (f32-bits 0.75) (f32-bits 0.99999994) (f32-bits 1.0) (f32-bits 2.0)
                   #x7F800000 #xFF800000 #x7FC00000))
      (match 0) (miss 0))
  (dolist (x cases)
    (let ((got (isa.rsx::fp-z24-bits x))
          (want (f32-round-half-up (* (bits-f32 (fsat x)) 16777215.0))))
      (if (= got want) (incf match)
          (progn (incf miss) (format t "  fp-z24-bits ~8,'0X: got ~8,'0X, f32-round-half-up ~8,'0X~%" x got want)))))
  (format t "deflane fp-z24-bits: ~D match, ~D differ~%" match miss)
  (when (> miss 0) (error "isel_rsxgrv: fp-z24-bits differed on ~D cases" miss)))

(format t "covered: ~D FP operations:~{ ~(~A~)~}~%" (length *rsxgrv-fp-planned*) *rsxgrv-fp-planned*)

;;; ---- random ALU programs

(defun rgt-src (kind)
  (let ((swz (coerce (loop repeat 4 collect (char "xyzw" (rgt-rand 4))) 'string)) (neg (= (rgt-rand 4) 0)))
    (ecase kind
      (:temp (if (= (rgt-rand 3) 0)
                 (isa.rsx::fp-src-bits :temp (rgt-rand 12) :swz swz :neg neg :half t)
                 (isa.rsx::fp-src-bits :temp (rgt-rand 6) :swz swz :neg neg)))
      (:input (isa.rsx::fp-src-bits :input 0 :swz swz :neg neg))
      (:const (isa.rsx::fp-src-bits :const 0 :swz swz :neg neg)))))

(defun rgt-alu (op)
  "a random instruction OP and its constant slot (when a source reads one)"
  (let* ((kinds (loop repeat 3 collect (case (rgt-rand 6) ((0 1) :input) (2 :const) (t :temp))))
         (insn (isa.rsx::fp-assemble op :dst (if (= (rgt-rand 3) 0) (rgt-rand 12) (rgt-rand 6))
                            :half (= (rgt-rand 4) 0)
                            :mask (nth (rgt-rand 6) '("xyzw" "xyzw" "x" "yz" "xw" "zw"))
                            :src0 (rgt-src (first kinds)) :src1 (rgt-src (second kinds)) :src2 (rgt-src (third kinds))
                            :attr (rgt-rand 15) :persp (= (rgt-rand 3) 0)
                            :sat (= (rgt-rand 5) 0) :prec (if (= (rgt-rand 2) 0) 0 (rgt-rand 4))
                            :setcc (= (rgt-rand 3) 0) :ccm (rgt-rand 2) :ccr (rgt-rand 2)
                            :cond (nth (rgt-rand 8) '("lt eq gt" "lt eq gt" "lt eq gt" "lt" "eq" "gt" "lt gt" "eq gt"))
                            :csw (coerce (loop repeat 4 collect (char "xyzw" (rgt-rand 4))) 'string)
                            :nodst (= (rgt-rand 10) 0)
                            :abs0 (= (rgt-rand 4) 0) :abs1 (= (rgt-rand 4) 0) :abs2 (= (rgt-rand 4) 0)
                            :scale (if (= (rgt-rand 2) 0) 0 (nth (rgt-rand 6) '(1 2 3 5 6 7)))
                            :p0 (if (= (rgt-rand 2) 0) 0 (rgt-rand 5)) :p1 (if (= (rgt-rand 2) 0) 0 (rgt-rand 5))
                            :p2 (if (= (rgt-rand 2) 0) 0 (rgt-rand 5)))))
    (if (member :const kinds)
        (list insn (logior (ash (rgt-value) 96) (ash (rgt-value) 64) (ash (rgt-value) 32) (rgt-value)))
        (list insn))))

(defun rgt-end (entries)
  "ENTRIES ((insn constant...) ...) as slots, the end bit on the last instruction"
  (let ((last (car (last entries))))
    (append (loop for e in (butlast entries) append e)
            (cons (logior (first last) (ash 1 96)) (rest last)))))

(defparameter *rgt-ops* (append *rsxgrv-fp-planned* '(isa.rsx::kil isa.rsx::ret)))

(defun rgt-random-program (n)
  (let ((slots nil))
    ;; R0..R5 from the inputs first
    (dotimes (r 6) (push (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst r :src0 (isa.rsx::fp-src-bits :input 0) :attr (+ 4 r))) slots))
    (dotimes (i n)
      (let ((op (nth (rgt-rand (length *rgt-ops*)) *rgt-ops*)))
        (if (member op '(isa.rsx::kil isa.rsx::ret))
            (when (= (rgt-rand 3) 0)
              (push (list (isa.rsx::fp-assemble op :ccr (rgt-rand 2) :cond (nth (rgt-rand 3) '("lt" "gt" "eq"))
                                          :csw (coerce (loop repeat 4 collect (char "xyzw" (rgt-rand 4))) 'string)))
                    slots))
            (push (rgt-alu op) slots))))
    (rgt-end (reverse (cons (list (isa.rsx::fp-assemble 'isa.rsx::nop)) slots)))))

(defvar *rgt-total* (list 0 0))
(defun rgt-add (r) (when r (setq *rgt-total* (mapcar #'+ *rgt-total* r))))

;; every operation in a program of its own, then mixed programs
(dolist (op *rsxgrv-fp-planned*)
  (let ((slots (list (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 1 :src0 (isa.rsx::fp-src-bits :input 0) :attr 4))
                     (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 2 :src0 (isa.rsx::fp-src-bits :input 0) :attr 5))
                     (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 3 :src0 (isa.rsx::fp-src-bits :input 0) :attr 6)))))
    (rgt-add (rgt-run (format nil "~(~A~)" op)
                      (rgt-store (rgt-end (append slots (list (list (isa.rsx::fp-assemble op :dst 0 :src0 (isa.rsx::fp-src-bits :temp 1)
                                                                                 :src1 (isa.rsx::fp-src-bits :temp 2)
                                                                                 :src2 (isa.rsx::fp-src-bits :temp 3)))))))
                      #x40 :runs 6))))

(dotimes (p 60)
  (rgt-add (rgt-run (format nil "random ~D" p) (rgt-store (rgt-random-program (+ 4 (rgt-rand 10))))
                    (nth (rgt-rand 4) '(#x40 #x00 #x4E #x0E)) :runs 2)))

;;; ---- structures

(defmacro rgt-a (op &rest args) `(isa.rsx::fp-assemble ',(intern (symbol-name op) :isa.rsx) ,@args))
(defun rgt-in (i &rest keys) (apply #'isa.rsx::fp-src-bits :input 0 keys))
(defun rgt-r (i &rest keys) (apply #'isa.rsx::fp-src-bits :temp i keys))
(defun rgt-c () (isa.rsx::fp-src-bits :const 0))
(defun rgt-k (a b c d) (isa.rsx::fp-constant a b c d))

;; nested IFEs on a lane's condition
(rgt-add (rgt-run "ife nested"
                  (rgt-store (list (rgt-a mov :dst 1 :src0 (rgt-in 4) :attr 4 :setcc t :ccm 0)     ; 0
                                   (rgt-a mov :dst 0 :src0 (rgt-in 5) :attr 5)                     ; 1
                                   (rgt-a ife :cond "lt" :csw "xyzw" :else 7 :endo 10)            ; 2
                                   (rgt-a add :dst 0 :src0 (rgt-r 0) :src1 (rgt-c))               ; 3
                                   (rgt-k 1.0 2.0 3.0 4.0)                                         ; 4
                                   (rgt-a ife :cond "gt" :csw "yyyy" :else 6 :endo 6)             ; 5
                                   (rgt-a mul :dst 2 :src0 (rgt-r 0) :src1 (rgt-r 1))             ; 6? the then of 5 is empty
                                   (rgt-a mov :dst 3 :src0 (rgt-in 6) :attr 6)                     ; 7 else of 2
                                   (rgt-a ife :cond "eq gt" :csw "zzzz" :else 9 :endo 10)          ; 8
                                   (rgt-a mov :dst 4 :half t :src0 (rgt-in 7) :attr 7 :mask "xz") ; 9
                                   (rgt-a add :dst 2 :src0 (rgt-r 2) :src1 (rgt-r 3) :end t)))     ; 10
                  0 :runs 8))

(rgt-add (rgt-run "ife half"
                  (rgt-store (list (rgt-a mov :dst 1 :src0 (rgt-in 4) :attr 4 :setcc t :ccm 1)          ; 0
                                   (rgt-a mov :dst 0 :half t :src0 (rgt-in 5) :attr 5)                  ; 1
                                   (rgt-a ife :ccr 1 :cond "gt" :csw "wwww" :else 5 :endo 6)            ; 2
                                   (rgt-a add :dst 0 :half t :src0 (rgt-r 0 :half t) :src1 (rgt-in 6) :attr 6 :mask "xy") ; 3
                                   (rgt-a mul :dst 1 :half t :src0 (rgt-r 0 :half t) :src1 (rgt-r 1 :half t)) ; 4
                                   (rgt-a mov :dst 0 :half t :mask "w" :src0 (rgt-r 1 :swz "zzzz"))     ; 5 else
                                   (rgt-a add :dst 4 :src0 (rgt-r 0) :src1 (rgt-r 1 :half t :neg t) :end t))) ; 6
                  0 :runs 8))

;; LOOP: a sum of TEX(aL) inputs, a BRK when it passes a bound; REP with a KIL and an IFE with a RET
(rgt-add (rgt-run "loop al brk"
                  (rgt-store (list (rgt-a mov :dst 0 :src0 (rgt-c))                                       ; 0
                                   (rgt-k 0.0 0.0 0.0 0.0)                                                ; 1
                                   (rgt-a loop :count 10 :start 0 :step 1 :endo 6)                        ; 2
                                   (rgt-a add :dst 0 :src0 (rgt-r 0) :src1 (rgt-in 0 :swz "xxxx") :idx t :areg 0) ; 3
                                   (rgt-a add :nodst t :setcc t :src0 (rgt-r 0) :src1 (rgt-in 15 :neg t) :attr 15) ; 4 RC0 = R0 - ?
                                   (rgt-a brk :cond "gt" :csw "xxxx")                                     ; 5
                                   (rgt-a mov :dst 2 :src0 (rgt-r 0 :swz "xxxx") :end t)))                ; 6
                  #x40 :runs 6))

(rgt-add (rgt-run "loop al nested"
                  (rgt-store (list (rgt-a mov :dst 1 :src0 (rgt-in 4) :attr 4 :setcc t)                 ; 0
                                   (rgt-a loop :count 3 :start 1 :step 2 :endo 8)                      ; 1
                                   (rgt-a rep :count 2 :endo 6)                                        ; 2
                                   (rgt-a mad :dst 0 :src0 (rgt-r 0) :src1 (rgt-in 0) :idx t :areg 2 :src2 (rgt-c)) ; 3
                                   (rgt-k 0.5 -0.25 1.0 2.0)                                           ; 4
                                   (rgt-a brk :cond "lt" :csw "wwww")                                  ; 5
                                   (rgt-a add :dst 3 :src0 (rgt-r 3) :src1 (rgt-r 0) :setcc t)         ; 6
                                   (rgt-a brk :cond "gt" :csw "yyyy")                                  ; 7
                                   (rgt-a mov :dst 2 :src0 (rgt-r 3) :end t)))                         ; 8
                  #x40 :runs 6))

;; a BRK in an IFE's then arm, the inner loop run again by the outer one: R2's sign flips each outer turn,
;; so a lane that broke out in one turn takes the else arm in the next (fp.lisp's BRK leaves no IFE of
;; the body on the stack: before, that entry sent the next turn from the else slot to the end)
(rgt-add (rgt-run "brk in ife, inner loop again"
                  (rgt-store (list (rgt-a mov :dst 2 :src0 (rgt-in 4) :attr 4)                        ; 0
                                   (rgt-a mov :dst 0 :src0 (rgt-c))                                   ; 1
                                   (rgt-k 0.0 0.0 0.0 0.0)                                            ; 2
                                   (rgt-a loop :count 3 :start 0 :step 1 :endo 12)                    ; 3
                                   (rgt-a mul :dst 2 :src0 (rgt-r 2) :src1 (rgt-c) :setcc t)          ; 4 RC0 = R2 := -R2
                                   (rgt-k -1.0 -1.0 -1.0 -1.0)                                        ; 5
                                   (rgt-a rep :count 2 :endo 11)                                      ; 6
                                   (rgt-a ife :cond "gt" :csw "xxxx" :else 9 :endo 11)                ; 7
                                   (rgt-a brk :cond "gt" :csw "xxxx")                                 ; 8
                                   (rgt-a add :dst 0 :src0 (rgt-r 0) :src1 (rgt-c))                   ; 9 else
                                   (rgt-k 1.0 2.0 3.0 4.0)                                            ; 10
                                   (rgt-a add :dst 3 :src0 (rgt-r 3) :src1 (rgt-r 0))                 ; 11
                                   (rgt-a mov :dst 4 :src0 (rgt-r 3) :end t)))                        ; 12
                  #x40 :runs 6))

(rgt-add (rgt-run "rep kil ret"
                  (rgt-store (list (rgt-a mov :dst 1 :src0 (rgt-in 4) :attr 4 :setcc t)                  ; 0
                                   (rgt-a rep :count 4 :endo 8)                                         ; 1
                                   (rgt-a add :dst 1 :src0 (rgt-r 1) :src1 (rgt-in 5) :attr 5 :setcc t) ; 2
                                   (rgt-a kil :cond "eq" :csw "xxxx")                                   ; 3
                                   (rgt-a ife :cond "lt" :csw "yyyy" :else 6 :endo 8)                   ; 4
                                   (rgt-a ret :cond "gt" :csw "zzzz")                                   ; 5
                                   (rgt-a mul :dst 0 :src0 (rgt-r 0) :src1 (rgt-r 1))                   ; 6
                                   (rgt-a add :dst 0 :src0 (rgt-r 0) :src1 (rgt-r 1))                   ; 7
                                   (rgt-a mov :dst 2 :src0 (rgt-r 1) :end t)))                          ; 8
                  #x40 :runs 8))

(rgt-add (rgt-run "kil depth"
                  (rgt-store (list (rgt-a mov :dst 1 :src0 (rgt-in 4) :attr 4 :setcc t)                  ; 0
                                   (rgt-a kil :cond "lt" :csw "xyzw")                                   ; 1
                                   (rgt-a mov :dst 0 :src0 (rgt-in 1) :attr 1)                          ; 2 COL0 clamped
                                   (rgt-a mul :dst 2 :src0 (rgt-in 2) :attr 2 :src1 (rgt-r 1))          ; 3
                                   (rgt-a mov :dst 1 :mask "z" :src0 (rgt-in 3) :attr 3 :end t)))       ; 4
                  #x4E :runs 8))

;; derivatives: the quads uniform (FP-RUN's 0 is the difference), then not (the differences computed here)
(defparameter *rgt-ddx* (rgt-store (list (rgt-a ddx :dst 0 :src0 (rgt-in 4) :attr 4)
                                         (rgt-a ddy :dst 2 :src0 (rgt-in 5) :attr 5 :end t))))
(rgt-add (rgt-run "ddx ddy uniform quads" *rgt-ddx* #x40 :runs 4 :quads t :finite t))
(rgt-add (rgt-run "ddx ddy differences" *rgt-ddx* #x40 :runs 4
                  :deriv (lambda (exp)
                           (dotimes (q 2)
                             (dotimes (c 4)
                               (flet ((in (l k) (aref *rgt-in* (+ (* 64 (+ (* 4 q) l)) k))))
                                 (dotimes (l 4)
                                   (setf (aref exp (+ (* 52 (+ (* 4 q) l)) c))
                                         (if (< l 2) (fsub :f32 :rne (in 1 (+ 16 c)) (in 0 (+ 16 c)))
                                             (fsub :f32 :rne (in 3 (+ 16 c)) (in 2 (+ 16 c)))))
                                   (setf (aref exp (+ (* 52 (+ (* 4 q) l)) 4 c))
                                         (if (evenp l) (fsub :f32 :rne (in 2 (+ 20 c)) (in 0 (+ 20 c)))
                                             (fsub :f32 :rne (in 3 (+ 20 c)) (in 1 (+ 20 c)))))
                                   ;; R0 and R2 are outputs 0..3 and 4..7
                                   (setf (aref exp (+ (* 52 (+ (* 4 q) l)) 20 c)) (aref exp (+ (* 52 (+ (* 4 q) l)) c))
                                         (aref exp (+ (* 52 (+ (* 4 q) l)) 28 c)) (aref exp (+ (* 52 (+ (* 4 q) l)) 4 c))))))))))

;; samples: every kind, bx2, the default hooks (0 0 0 0)
(rgt-add (rgt-run "samples"
                  (rgt-store (list (rgt-a tex :dst 0 :src0 (rgt-in 4) :attr 4 :tex 1)
                                   (rgt-a txp :dst 2 :src0 (rgt-in 5) :attr 5 :tex 2 :bx2 t)
                                   (rgt-a txb :dst 3 :src0 (rgt-in 6) :attr 6 :src1 (rgt-r 0) :tex 3)
                                   (rgt-a txl :dst 4 :src0 (rgt-in 6) :attr 6 :src1 (rgt-r 2) :tex 4 :bx2 t :mask "xy")
                                   (rgt-a txd :dst 4 :src0 (rgt-in 7) :attr 7 :src1 (rgt-r 0) :src2 (rgt-r 2) :tex 5
                                          :mask "zw" :end t)))
                  #x40 :runs 2))

;; refused
(dolist (p (list (list "cal" (rgt-a cal :end t)) (list "texbem" (rgt-a texbem :dst 0 :src0 (rgt-in 4) :attr 4 :end t))))
  (rgt-run (first p) (rgt-store (list (second p))) #x40))

;;; ---- vertex programs (RSXGRV-VP-GRAPH) against VP-RUN
;;;
;;; Each program is assembled (vp-assemble) into the 544 slots, run by VP-RUN on a SHADE per lane and as a
;;; graph by GRVRUN on eight lanes, with the same inputs (random and special values; input 15 small numbers
;;; for the address registers: halves in -600 .. 600 and the edges of the conversion), constants (random,
;;; c[468..511] 0) and transform branch bits; the outputs o[0..15] compared bit for bit.

(defvar *vpt-program* (make-array 2176 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *vpt-consts* (make-array 1872 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *vpt-arl-edges*
  '(#x4F000000 #xCF000000 #x4EFFFFFF #xCEFFFFFF #x4F000001 #xCF000001 #x4F800000 #x5A800001 #xDA800001
    #x5B000000 #x5E800000 #xDE800000 #x7F800000 #xFF800000 #x7FC00000 #xBF000000 #x3F7FFFFF #x43E9FFFF
    #xC3E9FFFF #x43FFC000 #x80000000 #x00000001 #x5F000000 #x5F7FFFFF))

(defun vpt-load (insns at)
  "INSNS (128-bit words) into the slots from AT"
  (dotimes (k 2176) (setf (aref *vpt-program* k) 0))
  (loop for i in insns for s from at
        do (dotimes (k 4) (setf (aref *vpt-program* (+ (* 4 s) k)) (ldb (byte 32 (* 32 (- 3 k))) i)))))

(defun vpt-small ()
  (if (= (rgt-rand 4) 0)
      (nth (rgt-rand (length *vpt-arl-edges*)) *vpt-arl-edges*)
      (f32-bits (/ (float (- (rgt-rand 2401) 1200) 1.0) 2.0))))

(defun vpt-run (name insns &key (at 0) (start at) (runs 3) (limit 4096) (bits nil) (fix nil))
  "INSNS at slot AT, run from START through VP-RUN and the graph on RUNS sets of eight lanes -> (matches
   mismatches), or nil refused; FIX ((c x y z w) ...) constants set"
  (vpt-load insns at)
  (when (= (rsxgrv-vp-graph *vpt-program* start limit) 0)
    (format t "vp ~A: refused: " name) (rsxgrv-why-say *rsxgrv-why*) (terpri)
    (return-from vpt-run nil))
  (grv-dead)
  (let ((match 0) (miss 0) (lines 0))
    (dotimes (run runs)
      (let ((branch (if bits bits (rgt-rand #x100000000))))
        (dotimes (k 1872) (setf (aref *vpt-consts* k) (rgt-value)))
        (loop for (c . xs) in fix do (loop for x in xs for k from 0 do (setf (aref *vpt-consts* (+ (* 4 c) k)) (f32-bits (float x 1.0)))))
        (dotimes (i 4096) (setf (aref *rgt-banks* i) 0))
        (rsxgrv-vp-constants *vpt-consts* *rgt-banks*)
        (rgt-inputs)
        (dotimes (l 8) (dotimes (c 4) (setf (aref *rgt-in* (+ (* 64 l) 60 c)) (vpt-small))))
        (dotimes (i 8192) (setf (aref *rgt-frame* i) 0))
        (dotimes (l 8)
          (dotimes (k 64) (setf (aref *rgt-frame* (+ +gf-in+ (* 8 k) l)) (aref *rgt-in* (+ (* 64 l) k)))))
        (setf (aref *rgt-frame* +gf-ctl+) 255 (aref *rgt-frame* (+ +gf-ctl+ 1)) 255
              (aref *rgt-frame* +gf-param+) branch)
        (let ((why (grvrun *rgt-frame* *rgt-banks*)))
          (unless (= why 0) (format t "vp ~A: grvrun refused ~D~%" name why)))
        (dotimes (l 8)
          (let ((sh (make-shade)))
            (shade-reset sh)
            (dotimes (k 64) (setf (aref (sh-in sh) k) (aref *rgt-in* (+ (* 64 l) k))))
            (dotimes (k 1872) (setf (aref (sh-const sh) k) (aref *vpt-consts* k)))
            (setf (sh-branch-bits sh) branch)
            (isa.rsx:vp-run sh *vpt-program* start limit)
            (dotimes (k 64)
              (let ((got (aref *rgt-frame* (+ +gf-out+ (* 8 k) l))) (exp (aref (sh-out sh) k)))
                (if (= got exp)
                    (incf match)
                    (progn (incf miss)
                           (when (and (< lines 6) (< *rgt-mismatch-lines* 60))
                             (incf lines) (incf *rgt-mismatch-lines*)
                             (format t "  vp ~A run ~D lane ~D o[~D].~C: VP-RUN ~8,'0X, the graph ~8,'0X~%"
                                     name run l (floor k 4) (char "xyzw" (mod k 4)) exp got))))))))))
    (format t "vp ~A: ~D nodes live, ~D match, ~D differ~%" name (grv-dead) match miss)
    (when (> miss 0)
      (loop for i in insns for s from at do (format t "    ~D: ~A~%" s (isa.rsx::vp-disassemble i))))
    (list match miss)))

(format t "covered: ~D VP vector operations:~{ ~(~A~)~}~%" (length *rsxgrv-vpv-planned*) *rsxgrv-vpv-planned*)
(format t "covered: ~D VP scalar operations:~{ ~(~A~)~}~%" (length *rsxgrv-vps-planned*) *rsxgrv-vps-planned*)

(defmacro vpa (&rest keys)
  "a VP instruction: vp-assemble's keys, an operation's name read in isa.rsx"
  `(isa.rsx::vp-assemble ,@(loop for (k v) on keys by #'cddr
                                 append (list k (if (and (member k '(:vec :sca)) (symbolp v))
                                                    `',(intern (symbol-name v) :isa.rsx)
                                                    v)))))
(defun vpt-t (i &rest keys) (apply #'isa.rsx::vp-src-bits :temp i keys))
(defun vpt-v (&rest keys) (apply #'isa.rsx::vp-src-bits :input 0 keys))
(defun vpt-c (&rest keys) (apply #'isa.rsx::vp-src-bits :const 0 keys))
(defun vpt-swz () (coerce (loop repeat 4 collect (char "xyzw" (rgt-rand 4))) 'string))

;; o[1..4] := R0..R3, o[5..8] := R4..R7: the temporaries compared too
(defparameter *vpt-tail*
  (loop for r below 8 collect (vpa :vec vmov :vres t :dst (+ r 1) :src0 (vpt-t r) :end (= r 7))))
(defparameter *vpt-head*
  ;; R0..R3 from inputs 0..3, R4 from input 15 (small), A0 and A1 from input 15
  (append (loop for r below 4 collect (vpa :vec vmov :dtmp r :src0 (vpt-v) :isrc r))
          (list (vpa :vec vmov :dtmp 4 :src0 (vpt-v) :isrc 15)
                (vpa :vec varl :dtmp 0 :src0 (vpt-v) :isrc 15)
                (vpa :vec varl :dtmp 1 :src0 (vpt-v :swz "wzyx") :isrc 15))))

;; each operation alone: sources temporaries, an input, a constant (direct and through A0)
(dolist (op *rsxgrv-vpv-planned*)
  (rgt-add (vpt-run (format nil "~(~A~)" op)
                    (append *vpt-head*
                            (list (isa.rsx::vp-assemble :vec op :dtmp 0 :src0 (vpt-t 1) :src1 (vpt-t 2 :swz "yzwx")
                                                        :src2 (vpt-t 3 :neg t))
                                  (isa.rsx::vp-assemble :vec op :dtmp 1 :src0 (vpt-v :neg t) :isrc 5 :abs0 t
                                                        :src1 (vpt-c :swz "wwxy") :csrc 7 :src2 (vpt-t 0))
                                  (isa.rsx::vp-assemble :vec op :vres t :dst 0 :src0 (vpt-c) :csrc 3 :icst t :ars 0 :aswz 1
                                                        :src1 (vpt-t 0) :src2 (vpt-v) :isrc 6 :sat t))
                            *vpt-tail*))))
(dolist (op *rsxgrv-vps-planned*)
  (rgt-add (vpt-run (format nil "~(~A~)" op)
                    (append *vpt-head*
                            (list (isa.rsx::vp-assemble :sca op :stmp 0 :smask "xyzw" :src2 (vpt-t 1 :swz "zxyw"))
                                  (isa.rsx::vp-assemble :sca op :stmp 1 :smask "xzw" :src2 (vpt-v :neg t) :isrc 5 :abs2 t)
                                  (isa.rsx::vp-assemble :sca op :dst 0 :smask "xyzw" :src2 (vpt-c :swz "wzyx") :csrc 9
                                                        :icst t :ars 1 :aswz 3 :sat t))
                            *vpt-tail*))))
(rgt-add (vpt-run "arl edges"
                  (append *vpt-head*
                          (list (vpa :vec varl :dtmp 0 :src0 (vpt-v :swz "yxwz") :isrc 15 :vmask "xz")
                                (vpa :vec vmov :vres t :dst 9 :src0 (vpt-c) :csrc 467 :icst t :ars 0 :aswz 0)
                                (vpa :vec vmov :vres t :dst 10 :src0 (vpt-c) :csrc 0 :icst t :ars 0 :aswz 1)
                                (vpa :vec vmov :vres t :dst 11 :src0 (vpt-c) :csrc 100 :icst t :ars 1 :aswz 2)
                                (vpa :vec vmov :vres t :dst 12 :src0 (vpt-c) :csrc 470)
                                (vpa :vec varl :dtmp 1 :src0 (vpt-t 4 :swz "wwzz"))
                                (vpa :vec vmov :vres t :dst 13 :src0 (vpt-c) :csrc 300 :icst t :ars 1 :aswz 3))
                          *vpt-tail*)
                  :runs 8))
(rgt-add (vpt-run "vtxl" (append *vpt-head* (list (vpa :vec vtxl :dtmp 2 :src0 (vpt-t 1) :src1 (vpt-t 2) :vmask "xyw"))
                                 *vpt-tail*)))

;; random dual-issue programs: conditional writes, condition registers, masks, saturation, address
;; registers, every covered operation in both slots
(defparameter *vpt-vops* (append *rsxgrv-vpv-planned* '(isa.rsx::varl isa.rsx::vnop)))
(defparameter *vpt-sops* (append *rsxgrv-vps-planned* '(isa.rsx::snop)))
(defun vpt-src ()
  (case (rgt-rand 4) (0 (vpt-v :swz (vpt-swz) :neg (= (rgt-rand 4) 0))) (1 (vpt-c :swz (vpt-swz) :neg (= (rgt-rand 4) 0)))
        (t (vpt-t (rgt-rand 8) :swz (vpt-swz) :neg (= (rgt-rand 4) 0)))))
(defun vpt-mask () (nth (rgt-rand 6) '("xyzw" "xyzw" "x" "yz" "xw" "yzw")))
(defun vpt-random-insn ()
  (let* ((vres (= (rgt-rand 4) 0)) (dtmp (if (= (rgt-rand 5) 0) 63 (rgt-rand 8)))
         (stmp (if (= (rgt-rand 4) 0) 63 (rgt-rand 8))) (cct (= (rgt-rand 3) 0)))
    (isa.rsx::vp-assemble :vec (nth (rgt-rand (length *vpt-vops*)) *vpt-vops*)
                          :sca (nth (rgt-rand (length *vpt-sops*)) *vpt-sops*)
                          :dtmp dtmp :stmp stmp :vres vres :dst (rgt-rand 17) :vmask (vpt-mask) :smask (vpt-mask)
                          :src0 (vpt-src) :src1 (vpt-src) :src2 (vpt-src) :isrc (rgt-rand 16) :csrc (rgt-rand 480)
                          :icst (= (rgt-rand 4) 0) :ars (rgt-rand 2) :aswz (rgt-rand 4) :sat (= (rgt-rand 5) 0)
                          :abs0 (= (rgt-rand 5) 0) :abs1 (= (rgt-rand 5) 0) :abs2 (= (rgt-rand 5) 0)
                          :cct cct :cond (if cct (1+ (rgt-rand 7)) 7) :ccs (rgt-rand 2) :csw (vpt-swz))))
(dotimes (p 40)
  (rgt-add (vpt-run (format nil "random ~D" p)
                    (append *vpt-head* (loop repeat (+ 4 (rgt-rand 12)) collect (vpt-random-insn)) *vpt-tail*)
                    :runs 2)))

;;; flow: loops, forward branches, calls and returns, the stack, the branch bits, the limit

;; a counted loop: R5 = c (3 2 1 0) count down by 1 while CC0.x > 0, R6 summing inputs through A0
(defparameter *vpt-loop*
  (list (vpa :vec vmov :dtmp 5 :src0 (vpt-v :swz "xxxx") :isrc 15)                                     ; 0
        (vpa :vec vflr :dtmp 5 :src0 (vpt-t 5 :swz "xxxx") :abs0 t)                                     ; 1 R5 = floor |v14.x|
        (vpa :vec vmov :dtmp 6 :src0 (vpt-v) :isrc 0)                                                   ; 2
        (vpa :vec varl :dtmp 0 :src0 (vpt-t 5))                                                         ; 3 loop: A0 = R5
        (vpa :vec vadd :dtmp 6 :src0 (vpt-t 6) :src2 (vpt-c) :csrc 20 :icst t :ars 0 :aswz 0)           ; 4 R6 += c[20 + A0.x]
        (vpa :vec vadd :dtmp 5 :src0 (vpt-t 5) :src2 (vpt-c :neg t) :csrc 1)                            ; 5 R5 -= c[1]
        (vpa :vec vmov :src0 (vpt-t 5) :sca sbri :target 3 :cond 4 :csw "xxxx")                         ; 6 CC0 = R5; BRI 3 if > 0
        (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 6) :sca sbrb :target 9 :src2 (vpt-t 3))              ; 7 BRB 9 on bit 3 = 0
        (vpa :vec vmul :vres t :dst 2 :src0 (vpt-t 6) :src1 (vpt-t 5))                                  ; 8
        (vpa :vec vmov :vres t :dst 1 :src0 (vpt-t 5) :end t)))                                         ; 9
(rgt-add (vpt-run "loop bri brb" *vpt-loop* :runs 4 :bits 8 :fix '((1 1 1 1 1))))
(rgt-add (vpt-run "loop bri brb, bit clear" *vpt-loop* :runs 4 :bits 0 :fix '((1 1 1 1 1))))
(rgt-add (vpt-run "loop to the limit" *vpt-loop* :runs 4 :limit 37 :bits 8 :fix '((1 1 1 1 1))))

;; calls: a subroutine with a conditional return and a nested call, CLB, a call with the end bit
(defparameter *vpt-calls*
  (list (vpa :vec vmov :dtmp 0 :src0 (vpt-v) :isrc 1 :sca scal :target 8)                              ; 0 call 8
        (vpa :vec vadd :dtmp 1 :src0 (vpt-t 0) :sca sclb :target 12 :src2 (vpt-t 33))  ; 1 CLB 12 on bit 1 = 1
        (vpa :vec vmov :src0 (vpt-v) :isrc 2)                                                          ; 2 CC0 = v2
        (vpa :vec vmov :dtmp 7 :src0 (vpt-t 1) :sca scal :target 8 :cond 1 :csw "yyyy")               ; 3 call 8 if CC0.y < 0
        (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 0) :sca scal :target 14 :cond 2 :csw "zzzz" :end t) ; 4 call with end
        (vpa :end t) (vpa :end t) (vpa :end t)                                                          ; 5..7
        (vpa :vec vmul :dtmp 0 :src0 (vpt-t 0) :src1 (vpt-c) :csrc 2)                                   ; 8 sub: R0 *= c2
        (vpa :vec vmov :src0 (vpt-t 0) :sca sret :cond 4 :csw "wwww")                                   ; 9 CC0 = R0; RET if w > 0
        (vpa :vec vadd :dtmp 2 :src0 (vpt-t 2) :src2 (vpt-v) :isrc 3 :sca scal :target 12)             ; 10 call 12
        (vpa :sca sret)                                                                                 ; 11
        (vpa :vec vmad :dtmp 3 :src0 (vpt-t 3) :src1 (vpt-t 0) :src2 (vpt-c) :csrc 5 :sca sret)        ; 12 sub2
        (vpa :end t)                                                                                    ; 13
        (vpa :vec vmov :vres t :dst 3 :src0 (vpt-v) :isrc 4 :end t)))                                   ; 14 never reached
(rgt-add (vpt-run "calls" *vpt-calls* :runs 4 :bits 2))
(rgt-add (vpt-run "calls, bit clear" *vpt-calls* :runs 4 :bits 0))
;; the same program where slot 4 has no end bit: o[1..] from the tail after the call returns
(rgt-add (vpt-run "calls, tail"
                  (append (subseq *vpt-calls* 0 4)
                          (list (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 0) :sca sbri :target 15))
                          (subseq *vpt-calls* 5) *vpt-tail*)
                  :runs 4 :bits 2))

;; recursion: each level calls itself while CC0.x > 0 (R0 counting down from |v0.x| floored): the stack of 16
;; ends the deeper lanes; a RET in the program's frame ends it
(rgt-add (vpt-run "recursion past the stack"
                  (list (vpa :vec vflr :dtmp 0 :src0 (vpt-v :swz "xxxx") :isrc 15 :abs0 t)                ; 0
                        (vpa :vec vmov :dtmp 1 :src0 (vpt-c) :csrc 0)                                    ; 1
                        (vpa :sca scal :target 5)                                                        ; 2
                        (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 1) :sca sret)                         ; 3 RET at the top: end
                        (vpa :vec vmov :vres t :dst 1 :src0 (vpt-t 0) :end t)                            ; 4 never
                        (vpa :vec vadd :dtmp 0 :src0 (vpt-t 0) :src2 (vpt-c :neg t) :csrc 1)            ; 5 sub: R0 -= 1
                        (vpa :vec vadd :dtmp 1 :src0 (vpt-t 1) :src2 (vpt-t 0))                          ; 6 R1 += R0
                        (vpa :vec vmov :src0 (vpt-t 0) :sca scal :target 5 :cond 4 :csw "xxxx")         ; 7 CC0 = R0; CAL 5 if > 0
                        (vpa :vec vmov :vres t :dst 2 :src0 (vpt-t 1) :sca sret))                        ; 8
                  :runs 6 :fix '((0 0 0 0 0) (1 1 1 1 1))))

;; entry inside a loop, a start past slot 0, a branch to no slot, nested loops with an outer back edge
(rgt-add (vpt-run "start inside a loop"
                  (list (vpa :vec vadd :dtmp 0 :src0 (vpt-t 0) :src2 (vpt-c) :csrc 1)                      ; 20
                        (vpa :vec vmov :src0 (vpt-v) :isrc 15)                                            ; 21 start
                        (vpa :vec vadd :dtmp 1 :src0 (vpt-t 1) :src2 (vpt-t 0) :sca sbri :target 20 :cond 4 :csw "xxxx") ; 22
                        (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 1) :sca sbri :target 600 :cond 1 :csw "yyyy") ; 23
                        (vpa :vec vmov :vres t :dst 1 :src0 (vpt-t 0) :end t))                            ; 24
                  :at 20 :start 21 :limit 300 :runs 4))
(rgt-add (vpt-run "nested loops"
                  (list (vpa :vec vmov :dtmp 0 :src0 (vpt-c) :csrc 3)                                      ; 0 R0 = c3
                        (vpa :vec vmov :dtmp 1 :src0 (vpt-c) :csrc 4)                                      ; 1 outer: R1 = c4
                        (vpa :vec vmad :dtmp 2 :src0 (vpt-t 2) :src1 (vpt-v) :isrc 7 :src2 (vpt-t 1))     ; 2 inner
                        (vpa :vec vadd :dtmp 1 :src0 (vpt-t 1) :src2 (vpt-c :neg t) :csrc 1)              ; 3
                        (vpa :vec vmov :src0 (vpt-t 1) :sca sbri :target 2 :cond 4 :csw "xxxx")           ; 4 inner back
                        (vpa :vec vadd :dtmp 0 :src0 (vpt-t 0) :src2 (vpt-c :neg t) :csrc 1)              ; 5
                        (vpa :vec vmov :src0 (vpt-t 0) :ccs 1 :sca sbri :target 1 :cond 4 :csw "xxxx") ; 6 outer back (CC1)
                        (vpa :vec vmov :vres t :dst 0 :src0 (vpt-t 2) :end t))                            ; 7
                  :runs 4 :limit 4096 :fix '((1 1 1 1 1) (3 3 3 3 3) (4 2 2 2 2))))

;; random flow: random instructions, forward and backward branches, calls and returns under the condition
;; registers, a small limit
(defun vpt-random-flow (n)
  (let ((insns (loop for s below n
                     collect (if (= (rgt-rand 4) 0)
                                 (let ((kind (nth (rgt-rand 5) '(sbri sbri scal sret sbrb))))
                                   (isa.rsx::vp-assemble :vec (if (= (rgt-rand 2) 0) 'isa.rsx::vmov 'isa.rsx::vadd)
                                                         :src0 (vpt-src) :src2 (vpt-src)
                                                         :sca (intern (symbol-name kind) :isa.rsx)
                                                         :target (rgt-rand (+ n 2)) :cond (1+ (rgt-rand 7))
                                                         :ccs (rgt-rand 2) :csw (vpt-swz)))
                                 (vpt-random-insn)))))
    (append insns *vpt-tail*)))
(let ((refused 0))
  (dotimes (p 40)
    (let ((r (vpt-run (format nil "random flow ~D" p) (vpt-random-flow (+ 6 (rgt-rand 10))) :limit (+ 40 (rgt-rand 200))
                      :runs 2)))
      (if r (rgt-add r) (incf refused))))
  (format t "random flow: ~D refused~%" refused))

;; refused
(vpt-run "bra" (list (vpa :sca sbra :cond 7) (vpa :end t)))
(vpt-run "overlapping loops"
         (list (vpa :vec vmov :src0 (vpt-v)) (vpa :vec vmov :src0 (vpt-v))
               (vpa :sca sbri :target 0 :cond 4) (vpa :sca sbri :target 1 :cond 4 :ccs 1) (vpa :end t)))

(format t "total: ~D match, ~D differ~%" (first *rgt-total*) (second *rgt-total*))
