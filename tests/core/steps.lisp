;;;; steps.lisp - which instructions of x86 and A64 a kernel's steps are (core/stepplan.lisp), and that they are right.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Both ISAs are asked for all that they have, not for what this machine's CPU has: the answer is the same everywhere.
;;;; An instruction runs here as its DEFINSN's semantics; that a CPU does the same is lower_lib_steps' to show.
;;;; For each step with a plan: its instructions; the plan against the step's text, by samples and not by proof, on these
;;;; inputs (STEP-INPUTS; the count stands in each line): every word 0; every word all 1; each single bit of each word, the
;;;; rest 0; each word alone all 1 and alone 0 among all 1, where sums carry all the way; and 40 times random words. And
;;;; how many of the plan's planted faults that comparison sees, an exchange of two lanes that the
;;;; instruction does not read being none. A plan's wider instructions (:wide) run K different inputs side by side, against
;;;; the text K times. (An exchange that changes no answer is no fault either: SHA256H's B and C in a
;;;; single round, whose majority is the same, and the two halves that SADALP adds.) Then the kernels, each with both ISAs'
;;;; plans against its text and the published vectors.

(in-package :core)

;; one of sixteen bytes for each of sixteen indices: no lane of an instruction hangs on one word alone
(defmacro define-pick (name)
  (flet ((names (c) (loop for k below 16 collect (intern (format nil "~A~D" c k) :core))))
    `(define-step ,name (8 ,(names "X") (4 ,@(names "I"))) (values ,@(mapcar (lambda (i) `(nth ,i (list ,@(names "X")))) (names "I"))))))
(define-pick step-pick)

;; two steps that are almost an instruction's: the search has to refuse them
(define-step step-wrong-s0 (32 w0 w1 w2 w3 w4)                ; SHA-256's sigma 0 with a shift by 4, not 3
  (macrolet ((s (x) `(logxor (rotr 32 ,x 7) (rotr 32 ,x 18) (ash ,x -4))))
    (values (sha-sum w0 (s w1)) (sha-sum w1 (s w2)) (sha-sum w2 (s w3)) (sha-sum w3 (s w4)))))
(define-step step-wrong-rounds (32 a b c d e k0 k1 k2 k3)     ; SHA-1's parity rounds with A turned by 6, not 5
  (dolist (k (list k0 k1 k2 k3))
    (let ((n (sha-sum (rotl 32 a 6) (logxor b c d) e k)))
      (setq e d d c c (rotl 32 b 30) b a a n)))
  (values a b c d))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the plans of all that the ISA has, and of what every CPU of it has (a build that asks its CPU: STEP-ASKS-P)
  (defvar *x86-finds* (step-finds 'isa.x86:x86))
  (defvar *a64-finds* (step-finds 'isa.a64:a64))
  (defvar *x86-steps* (step-plans 'isa.x86:x86 *x86-finds*))
  (defvar *a64-steps* (step-plans 'isa.a64:a64 *a64-finds*))
  (defvar *x86-floor* (step-plans 'isa.x86:x86 *x86-finds* (step-floor 'isa.x86:x86)))
  (defvar *a64-floor* (step-plans 'isa.a64:a64 *a64-finds* (step-floor 'isa.a64:a64)))
  (defvar *x86-found* (list *x86-steps* *x86-floor*))
  (defvar *a64-found* (list *a64-steps* *a64-floor*))
  (defvar *x86-plans* (step-plans-hosts *x86-steps*))
  (defvar *a64-plans* (step-plans-hosts *a64-steps*))
  (defvar *x86-floor-plans* (step-plans-hosts *x86-floor*))
  (defvar *a64-floor-plans* (step-plans-hosts *a64-floor*)))

(defmacro reference-hosts (isa plans)
  `(progn ,@(mapcar (lambda (i) (step-insn-host isa i)) (step-plans-insns (apply #'append (symbol-value plans))))))
(reference-hosts isa.x86:x86 *x86-found*)
(reference-hosts isa.a64:a64 *a64-found*)

(defun step-inputs (step)
  (let* ((widths (step-widths step)) (zero (mapcar (constantly 0) widths)) (ones (mapcar (lambda (w) (- (ash 1 w) 1)) widths)))
    (append (list zero ones)
            (loop for w in widths for p from 0 append (loop for b below w collect (step-subst zero p (ash 1 b))))
            (loop for one in ones for p from 0 collect (step-subst zero p one) collect (step-subst ones p 0))
            (loop repeat 40 collect (mapcar #'step-random widths)))))

(defun plan-fn (step plan)
  (let ((ps (step-params step)))
    (eval `(lambda ,ps (declare (ignorable ,@ps)) (multiple-value-list ,(step-plan-form step plan ps))))))

(defun plan-faults (plan bad)
  "PLAN with one fault each: two neighbour lanes of an operand exchanged where they differ and one of them is read (BAD
   counts the wrong answers of a plan), two general registers of a call exchanged, a result from the next lane"
  (append
   (loop for call in (getf plan :calls) for c from 0
         append (loop for lanes in (rest call) for o from 1
                      when (consp lanes)
                        append (loop for (x y) on lanes for l from 0
                                     for with = (lambda (x y)
                                                  (list :calls (step-subst (getf plan :calls) c
                                                                           (step-subst call o (step-subst (step-subst lanes l x) (+ l 1) y)))
                                                        :outs (getf plan :outs)))
                                     when (and (< 0 l (- (length lanes) 1)) (not (eql x y)) (/= 0 (funcall bad (funcall with nil nil))))
                                       collect (funcall with y x)))
         append (loop for (x y) on (rest call) for o from 1
                      when (and (integerp x) (integerp y) (/= x y))
                        collect (list :calls (step-subst (getf plan :calls) c (step-subst (step-subst call o y) (+ o 1) x))
                                      :outs (getf plan :outs))))
   (loop for out in (getf plan :outs) for q from 0
         when (and (consp out) (integerp (cdr out)))
           collect (list :calls (getf plan :calls)
                         :outs (step-subst (getf plan :outs) q (cons (car out) (logxor 1 (cdr out))))))))

(defun plan-moves (step plan)
  "how many lanes of PLAN's operands do not have the word after their neighbour's in one of STEP's lists"
  (loop for call in (getf plan :calls) sum (loop for o in (rest call) when (consp o) sum (step-moves step o))))

(defun wide-differs (step k plan inputs)
  "of how many of INPUTS, each with the K - 1 after it beside it, K steps side by side by PLAN differ from STEP's text"
  (let* ((n (length (step-params step))) (ps (loop repeat (* k n) collect (gensym "P")))
         (fn (eval `(lambda ,ps (declare (ignorable ,@ps))
                      (multiple-value-list ,(step-groups-form step plan (loop for i below k collect (subseq ps (* i n) (* (+ i 1) n)))))))))
    (loop for i below (length inputs)
          count (let ((groups (loop for g below k collect (nth (mod (+ i g) (length inputs)) inputs))))
                  (not (equal (apply fn (apply #'append groups)) (mapcan (lambda (ws) (copy-list (step-run step ws))) groups)))))))

(defun check-steps (isa steps plans)
  (format t "~A~%" isa)
  (dolist (s (reverse *steps*))
    (let ((plan (cdr (assoc (step-name s) plans))))
      (if (null plan)
          (format t "  ~(~A~): its text~%" (step-name s))
          (let* ((*step-seed* 99) (inputs (step-inputs s)) (want (mapcar (lambda (ws) (step-run s ws)) inputs))
                 (bad (lambda (p) (let ((fn (plan-fn s p))) (loop for ws in inputs for r in want count (not (equal (apply fn ws) r))))))
                 (faults (plan-faults plan bad)))
            (format t "  ~(~A~): ~{~(~A~)~^, ~}; ~D of ~D inputs differ; ~D of ~D planted faults seen~[~:;~:*; ~D words not beside the one before them~]~%"
                    (step-name s)
                    (mapcar #'first (getf (cdr (assoc (step-name s) steps)) :calls))
                    (funcall bad plan) (length inputs)
                    (count-if (lambda (p) (/= 0 (funcall bad p))) faults) (length faults) (plan-moves s plan))
            (loop for (k . wide) in (getf plan :wide) for (nil . found) in (getf (cdr (assoc (step-name s) steps)) :wide)
                  do (format t "    ~D side by side: ~{~(~A~)~^, ~}; ~D of ~D differ~%" k (mapcar #'first (getf found :calls))
                             (wide-differs s k wide inputs) (length inputs))))))))
(check-steps "x86" *x86-steps* *x86-plans*)
(check-steps "a64" *a64-steps* *a64-plans*)
(loop for (name floor) in `(("x86-64" ,*x86-floor*) ("A64" ,*a64-floor*))
      do (format t "what every ~A CPU has:~{ ~(~A~) (~{~(~A~)~^, ~})~^,~}~%" name
                 (loop for (step . plan) in floor collect step collect (mapcar #'first (getf plan :calls)))))

;; ---- the kernels ----

(define-kernel-as sha256-x86 lib:sha256-blocks *x86-plans*)
(define-kernel-as sha256-a64 lib:sha256-blocks *a64-plans*)
(define-kernel-as sha1-x86 lib:sha1-blocks *x86-plans*)
(define-kernel-as sha1-a64 lib:sha1-blocks *a64-plans*)

(defun kernel-differs (kernels text words cases)
  "how many of CASES (random state and blocks at a random alignment) each of KERNELS ends in another state than TEXT"
  (let ((bad (make-list (length kernels) :initial-element 0)) (*step-seed* 5))
    (dotimes (n cases bad)
      (let* ((blocks (mod n 4)) (ea (+ #x10000 (mod (* 5 n) 16))) (state (loop repeat words collect (step-random 32)))
             (run (lambda (f) (let ((h (make-array words :element-type '(unsigned-byte 32) :initial-contents state)))
                                (funcall f h ea blocks) (coerce h 'list)))))
        (dotimes (i (* 64 blocks)) (mem-write 8 (+ ea i) (step-random 8)))
        (let ((want (funcall run text)))
          (loop for k in kernels for i from 0 unless (equal (funcall run k) want) do (incf (nth i bad))))))))
(format t "kernels against their text, 16 cases of 0 to 3 blocks: sha256 x86, a64 ~A; sha1 x86, a64 ~A~%"
        (kernel-differs '(sha256-x86/host sha256-a64/host) 'lib:sha256-blocks 8 16)
        (kernel-differs '(sha1-x86/host sha1-a64/host) 'lib:sha1-blocks 5 16))

(define-kernel-as crc32-x86 lib:crc32-bytes *x86-plans*)
(define-kernel-as crc32-a64 lib:crc32-bytes *a64-plans*)
(define-kernel-as crc32c-x86 lib:crc32c-bytes *x86-plans*)
(define-kernel-as crc32c-a64 lib:crc32c-bytes *a64-plans*)
(define-kernel-as ghash-x86 lib:ghash-blocks *x86-plans*)
(define-kernel-as ghash-a64 lib:ghash-blocks *a64-plans*)

(defun crc-differs (kernels text)
  "how many of 24 cases (a random value, 0 to 851 random bytes at changing addresses) each of KERNELS answers otherwise than TEXT"
  (let ((*step-seed* 6))
    (dotimes (i 880) (mem-write 8 (+ #x10000 i) (step-random 8)))
    (mapcar (lambda (k) (loop for n below 24 count (let ((c (step-random 32)) (ea (+ #x10000 (mod (* 5 n) 16))))
                                                     (/= (funcall k c ea (* 37 n)) (funcall text c ea (* 37 n))))))
            kernels)))
(defun ghash-differs (kernels text)
  "how many of 19 cases (0 to 18 random blocks after a random state) each of KERNELS ends in another state than TEXT"
  (let ((*step-seed* 7))
    (dotimes (i 330) (mem-write 8 (+ #x10000 i) (step-random 8)))
    (lib:ghash-set-key #x10000)
    (mapcar (lambda (k) (loop for n below 19
                              count (let ((from (loop repeat 16 collect (step-random 8))))
                                      (flet ((run (f) (loop for b in from for i from 0 do (setf (aref lib:*ghash-state* i) b))
                                               (funcall f (+ #x10010 n) n) (coerce lib:*ghash-state* 'list)))
                                        (not (equal (run k) (run text)))))))
            kernels)))
(format t "24 cases of 0 to 851 bytes: crc32 x86, a64 ~A; crc32c x86, a64 ~A; 19 of 0 to 18 blocks: ghash x86, a64 ~A~%"
        (crc-differs '(crc32-x86/host crc32-a64/host) 'lib:crc32-bytes)
        (crc-differs '(crc32c-x86/host crc32c-a64/host) 'lib:crc32c-bytes)
        (ghash-differs '(ghash-x86/host ghash-a64/host) 'lib:ghash-blocks))

;; [FIPS180] and NIST's examples for it: the empty message, 24 bits, 448 bits, 896 bits
(defun digest (f text bytes)
  (let ((ea #x20003) (out #x30001))
    (loop for c across text for i from 0 do (mem-write 8 (+ ea i) (char-code c)))
    (funcall f ea (length text) out)
    (format nil "~(~{~2,'0x~}~)" (loop for i below bytes collect (mem-read 8 (+ out i))))))
(defparameter *448* "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
(defparameter *896* (concatenate 'string "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmn"
                                 "hijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"))
(loop for (name f bytes . digests) in
      `((sha256 lib:sha256-message 32
         "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
         "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
         "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
         "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1")
        (sha1 lib:sha1-message 20
         "da39a3ee5e6b4b0d3255bfef95601890afd80709"
         "a9993e364706816aba3e25717850c26c9cd0d89d"
         "84983e441c3bd26ebaae4aa1f95129e5e54670f1"
         "a49b2446a02c645bf419f995b67091253a04a259"))
      do (loop for text in (list "" "abc" *448* *896*) for want in digests
               do (format t "~(~A~) ~D bytes: ~A~%" name (length text) (if (string= (digest f text bytes) want) "ok" "WRONG"))))
(loop for c across "123456789" for i from 0 do (mem-write 8 (+ #x20003 i) (char-code c)))
(format t "the check values of 9 bytes: crc32 ~A, crc32c ~A~%" (if (= (lib:crc32 #x20003 9) #xCBF43926) "ok" "WRONG")
        (if (= (lib:crc32c #x20003 9) #xE3069283) "ok" "WRONG"))
;; ---- what a kit runs, by what its build knows of the CPU -------------------------------------------------------------
;;
;; It hangs on features alone (cmake/hostcpu.cmake), never on a cost model: znver2 and skx (Skylake's server core) have models
;; without prices for these instructions. A kit for a level of the x86-64 psABI [X86PSABI] has the level's instructions, and
;; asks its CPU for more
(let* ((v2 '(:sse :sse2 :sse3 :ssse3 :sse4-1 :sse4-2 :popcnt)) (v3 (append v2 '(:avx :avx2 :bmi1 :bmi2 :f16c :fma :lzcnt :movbe :xsave)))
       (v4 (append v3 '(:avx512f :avx512bw :avx512cd :avx512dq :avx512vl))))
  (flet ((kit (name isa finds cpu host)
           (register-model 'host-facts (list :role :facts :cpu cpu))
           (register-model (if (eq isa 'isa.x86:x86) 'isa.x86::host 'isa.a64::host) (list* :role :host host))
           (let ((*step-plans* (step-plans-hosts (step-plans isa finds (step-allowed isa)) (and (step-asks-p isa) isa)))
                 (floor (and (step-asks-p isa) (step-plans-hosts (step-plans isa finds (step-floor isa))))))
             (format t "a kit for ~A~%" name)
             (loop for (kernel nil . body) in (reverse *kernels*)
                   do (let* ((plans (step-plans-of body))
                             (probes (remove-duplicates (loop for (nil . plan) in plans append (getf plan :probes)) :test #'equal))
                             (names (lambda (p) (if p (mapcar #'first p) '("its text")))))
                        (format t "  ~(~A~):~{ ~(~A~)~^,~}~@[; it asks~{ ~(~A~)~^,~}, else:~{ ~(~A~)~^,~}~]~%" kernel (funcall names plans)
                                (loop for p in probes collect (car (rassoc p (getf (step-host isa) :probes) :test #'equal)))
                                (funcall names (let ((*step-plans* floor)) (step-plans-of body)))))))))
    (let ((x86 (list 'isa.x86:x86 *x86-finds*)) (a64 (list 'isa.a64:a64 *a64-finds*)))
      (loop for (name (isa finds) cpu . host)
              in `(("x86-64-v2" ,x86 :x86-64-v2 :cpu-family 0 :features ,v2) ("x86-64-v3" ,x86 :x86-64-v3 :cpu-family 0 :features ,v3)
                   ("znver2, made on it" ,x86 :native :cpu-family 23 :features (:aes :pclmulqdq :sha ,@v3))
                   ("skx, made on it" ,x86 :native :cpu-family 6 :features (:aes :pclmulqdq ,@v4))
                   ("any A64 CPU" ,a64 :dynamic)
                   ("a Cortex-A73, made on it" ,a64 :native :source "native" :features (:aes :pmull :sha1 :sha2 :crc32))
                   ("an A64 device of these features" ,a64 :dynamic :source "sha2;crc32" :features (:sha2 :crc32)))
            do (kit name isa finds cpu host)))))

(format t "not varied: the state's own place, a message over the end of a guest page, a CPU (lower_lib_steps)~%")
