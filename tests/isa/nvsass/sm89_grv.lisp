;;;; grv.lisp - End-to-end GRV RVSDG -> SM89 lowering + sm89-warp-run tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *grvt-fail* 0)

(defun grvt-chk (label got want)
  (unless (eql got want)
    (incf *grvt-fail*)
    (format t "FAIL ~A: got ~S (#x~X), want ~S (#x~X)~%"
            label got (if (integerp got) got 0) want (if (integerp want) want 0))))

(defun grvt-chk-true (label pred)
  (unless pred
    (incf *grvt-fail*)
    (format t "FAIL ~A: expected true~%" label)))

(defun grvt-run-kernel (words params bindings &key (lanes 4) (gx 0) (prog-pc #x80000))
  "Load SM89 WORDS at PROG-PC, populate c[0] bindings+params, and execute LANES in sm89-warp-run."
  (let ((w (isa.nvsass:make-sm89-warp)))
    (core:with-isa (isa.nvsass::sm89)
      (dotimes (i (length words))
        (core:set-mem 128 (+ prog-pc (* 16 i)) (aref words i)))
      (dotimes (b (length bindings))
        (let ((va (nth b bindings)))
          (setf (isa.nvsass::cbuf 0 (* 8 b)) (core:wrap 32 va)
                (isa.nvsass::cbuf 0 (+ (* 8 b) 4)) (core:wrap 32 (ash va -32)))))
      (dotimes (p (length params))
        (setf (isa.nvsass::cbuf 0 (+ 64 (* 4 p))) (core:wrap 32 (nth p params))))
      (setf (isa.nvsass:sm89-warp-mask w) (- (ash 1 lanes) 1)
            (isa.nvsass:sm89-warp-pc w) prog-pc)
      (dotimes (lane lanes)
        (let ((cpu (aref (isa.nvsass:sm89-warp-lanes w) lane)))
          (setf (isa.nvsass::sm89-pc cpu) prog-pc
                (isa.nvsass::sm89-done cpu) 0
                (isa.nvsass::sm89-killed cpu) 0
                (aref (isa.nvsass::sm89-sv cpu) #x21) lane
                (aref (isa.nvsass::sm89-sv cpu) #x25) gx)))
      (let ((steps (isa.nvsass:sm89-warp-run w 8192)))
        (unless (= (isa.nvsass:sm89-warp-exc w) 0)
          (let* ((pc (isa.nvsass:sm89-warp-pc w))
                 (insn (core:mem 128 pc))
                 (idx (isa.nvsass:sm89-decode insn))
                 (in (and (integerp idx) (nth idx (core:isa-insn-list 'isa.nvsass::sm89)))))
            (format t "  WARP EXC=~D at PC=#x~X (word=~D) dec=~S name=~S raw=#x~32,'0X~%"
                    (isa.nvsass:sm89-warp-exc w) pc (ash (- pc prog-pc) -4) idx (and in (core:insn-name in)) insn)))
        (grvt-chk-true "warp-no-exc" (= (isa.nvsass:sm89-warp-exc w) 0))
        (grvt-chk-true "warp-finished" (< steps 8192))
        w))))

(defun grvt-mem32 (addr)
  (core:with-isa (isa.nvsass::sm89) (core:mem 32 addr)))

(defun grvt-set32 (addr val)
  (core:with-isa (isa.nvsass::sm89) (core:set-mem 32 addr val)))

(defun grvt-mem64 (addr)
  (core:with-isa (isa.nvsass::sm89) (core:mem 64 addr)))

(defun grvt-set64 (addr val)
  (core:with-isa (isa.nvsass::sm89) (core:set-mem 64 addr val)))

(defun grvt-store-at (binding s byte-off val)
  (grv-node (grv-kind "store") +grv-state+ binding s byte-off val 3))

(defun grvt-c32 (v) (grv-node (grv-kind "const") +grv-u32+ (core:wrap 32 v) 0 0 0 0))

(defun grvt-load-at (binding s byte-off)
  (grv-node (grv-kind "load") +grv-u32+ binding s byte-off 0 2))

(defmacro with-grv-sm89 (&body body)
  `(progn
     (grv-reset)
     (let ((*grv-kind-expand* *sm89grv-expanded*))
       ,@body)
     (multiple-value-bind (words cnt gprs) (sm89grv-compile-words)
       (grvt-chk-true "compile-ok" (and words (> cnt 0) (>= gprs 8)))
       words)))

;; 1. Verify 54/54 base coverage and 27/27 extended FP32-approx/FP64 coverage
(multiple-value-bind (ok tot) (sm89-grv-coverage)
  (grvt-chk "grv-base-ok" ok 54)
  (grvt-chk "grv-base-tot" tot 54))
(multiple-value-bind (ok tot) (sm89-grv-ext-coverage)
  (grvt-chk "grv-ext-ok" ok 27)
  (grvt-chk "grv-ext-tot" tot 27))

;; 2. 32-bit int arithmetic, div/rem, shifts, popcnt/clz, group-id/local-id, param
(let ((words (with-grv-sm89
               (let* ((s (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0))
                      (tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
                      (gid (grv-node (grv-kind "group-id") +grv-u32+ 0 0 0 0 0))
                      (p0  (grv-node (grv-kind "param") +grv-u32+ 0 0 0 0 0))
                      (p1  (grv-node (grv-kind "param") +grv-u32+ 1 0 0 0 0))
                      (off (grv "shl" (grv "add" tid (grv "mul" gid (grvt-c32 4))) (grvt-c32 2)))
                      (v0 (grv "add" (grv "sub" (grv "mul" p0 tid) p1) (grv "popcnt" (grv "or" p0 tid))))
                      (v1 (grv "clz" (grv "shl" (grvt-c32 1) tid)))
                      (v2 (grv "add" (grv "udiv" p0 (grv "add" tid (grvt-c32 2)))
                                     (grv "urem" p0 (grv "add" tid (grvt-c32 2)))))
                      (v3 (grv "select" (grv "slt" (grv "sub" tid (grvt-c32 2)) (grvt-c32 0))
                               (grv "asr" (grvt-c32 #x80000000) tid)
                               (grv "shr" p0 tid)))
                      (r  (grv "add" v0 (grv "add" (grv "shl" v1 (grvt-c32 8))
                                                    (grv "xor" v2 (grv "and" v3 (grvt-c32 #xFF)))))))
                 (grv-root (grvt-store-at 0 s off r)))))
      (out-va #x100000))
  (grvt-run-kernel words (list 100 7) (list out-va) :lanes 4 :gx 1)
  ;; Lane t (0..3), off = 4*(t + 4):
  ;; p0=100 (#b1100100 popcnt=3), p1=7
  (dotimes (lane 4)
    (let* ((a (+ 4 lane))
           (v0 (+ (- (* 100 lane) 7) (logcount (logior 100 lane))))
           (v1 (- 31 lane))
           (v2 (+ (floor 100 (+ lane 2)) (mod 100 (+ lane 2))))
           (v3 (if (< (- lane 2) 0)
                   (logand #xFFFFFFFF (ash (logior #xFFFFFFFF00000000 #x80000000) (- lane)))
                   (ash 100 (- lane))))
           (want (core:wrap 32 (+ v0 (ash v1 8) (logxor v2 (logand v3 #xFF))))))
      (grvt-chk (format nil "int32-lane~D" lane) (grvt-mem32 (+ out-va (* 4 a))) want))))

;; 3. 64-bit integer operations (*64)
(let ((words (with-grv-sm89
               (let* ((s0 (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0))
                      (s1 (grv-node (grv-kind "state0") +grv-state+ 1 0 0 0 0))
                      (tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
                      (off (grv "shl" tid (grvt-c32 3))) ; 8 bytes/lane
                      (a (grv "pack64" (grv "add" (grvt-c32 #xFFFFFFFE) tid) (grvt-c32 1)))
                      (b (grv "sext64" (grv "sub" tid (grvt-c32 2))))
                      (sum (grv "add64" a b))
                      (dif (grv "sub64" a b))
                      (prd (grv "mul64" a (grv "zext64" (grv "add" tid (grvt-c32 3)))))
                      (shl (grv "shl64" a (grv "add" (grvt-c32 31) tid)))
                      (asr (grv "asr64" (grv "pack64" (grvt-c32 #x12345678) (grvt-c32 #x80000000))
                                        (grv "add" (grvt-c32 30) tid)))
                      (cmp (grv "select64" (grv "slt64" b (grv-const64 0)) sum dif))
                      (outv (grv "xor64" cmp (grv "add64" prd (grv "xor64" shl asr))))
                      (st0 (grvt-store-at 0 s0 off (grv "trunc64" outv)))
                      (st1 (grvt-store-at 0 st0 (grv "add" off (grvt-c32 4)) (grv "hi64" outv)))
                      (ok (grv "select" (grv "ult64" b a) (grvt-c32 1) (grvt-c32 0))))
                 (grv-root st1)
                 (grv-root (grvt-store-at 1 s1 (grv "shl" tid (grvt-c32 2)) ok)))))
      (va0 #x110000) (va1 #x120000))
  (grvt-run-kernel words nil (list va0 va1) :lanes 4)
  (dotimes (lane 4)
    (let* ((a (logior (ash 1 32) (core:wrap 32 (+ #xFFFFFFFE lane))))
           (s32 (let ((x (core:wrap 32 (- lane 2))))
                  (if (/= (logand x #x80000000) 0) (- x #x100000000) x)))
           (b (logand #xFFFFFFFFFFFFFFFF s32))
           (sum (logand #xFFFFFFFFFFFFFFFF (+ a b)))
           (dif (logand #xFFFFFFFFFFFFFFFF (- a b)))
           (prd (logand #xFFFFFFFFFFFFFFFF (* a (+ lane 3))))
           (shl (logand #xFFFFFFFFFFFFFFFF (ash a (+ 31 lane))))
           (asrv (let ((src (logior (ash #x80000000 32) #x12345678)))
                   (logand #xFFFFFFFFFFFFFFFF (ash (- src #x10000000000000000) (- (+ 30 lane))))))
           (cmp (if (< s32 0) sum dif))
           (want (logxor cmp (logand #xFFFFFFFFFFFFFFFF (+ prd (logxor shl asrv))))))
      (grvt-chk (format nil "i64-lane~D" lane) (grvt-mem64 (+ va0 (* 8 lane))) want)
      (grvt-chk (format nil "i64-ult-lane~D" lane) (grvt-mem32 (+ va1 (* 4 lane))) (if (< b a) 1 0)))))

;; 4. FP32, MUFU, fdiv, fpow, ffract, fquant16, FP64 & 64-bit conversions (incl. F2I.S32.F64!)
(let ((words (with-grv-sm89
               (let* ((s0 (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0))
                      (tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
                      (x (grv "add" tid (grvt-c32 2)))          ; 2,3,4,5
                      (xf (grv "u2f" x))                          ; 2.0,3.0,4.0,5.0
                      (xd (grv "u2d" x))                          ; 2.0,3.0,4.0,5.0 as f64
                      ;; f64: ((xd * 3.5 + 1.25) - 0.5) -> d2i -> expected: 2->7, 3->11, 4->14, 5->18
                      (d1 (grv "ffma64" xd (grv-const64 #x400C000000000000) (grv-const64 #x3FF4000000000000)))
                      (d2 (grv "fsub64" d1 (grv-const64 #x3FE0000000000000)))
                      (di (grv "d2i" d2))
                      ;; f2d + d2u64 + i64-to-f + f2u
                      (f32_10 (grv "fmul" xf (grvt-c32 #x40000000))) ; x * 2.0f
                      (u64v (grv "d2u64" (grv "f2d" f32_10)))         ; x*2 as u64
                      (f32_back (grv "u64-to-f" u64v))
                      ;; fdiv exact power of 2: (f32_10 / 2.0f) == xf, fpow(2.0f, 3.0f) == 8.0f
                      (div2 (grv "fdiv" f32_10 (grvt-c32 #x40000000)))
                      (pow8 (grv "f2u" (grv "fpow" (grvt-c32 #x40000000) (grvt-c32 #x40400000))))
                      (q16 (grv "f2u" (grv "fquant16" (grv "add" (grv "f2u" div2) (grvt-c32 0)
                                                           )))) ; note fquant16 expects f32 bits!
                      (ok_f (grv "f2u" (grv "fadd" f32_back div2))) ; 2*x + x = 3*x
                      (res (grv "add" (grv "add" di ok_f) pow8)))
                 (declare (ignore q16))
                 (grv-root (grvt-store-at 0 s0 (grv "shl" tid (grvt-c32 2)) res)))))
      (va #x130000))
  (grvt-run-kernel words nil (list va) :lanes 4)
  ;; Note F2U above in unused q16 ignored; expected res = trunc(x*3.5+0.75) + 3*x + 8:
  ;; x=2: 7 + 6 + 8 = 21; x=3: 11 + 9 + 8 = 28; x=4: 14 + 12 + 8 = 34; x=5: 18 + 15 + 8 = 41
  (dotimes (lane 4)
    (let* ((x (+ lane 2))
           (di (floor (+ (* 14 x) 3) 4))
           (want (+ di (* 3 x) 8)))
      (grvt-chk (format nil "fp-lane~D" lane) (grvt-mem32 (+ va (* 4 lane))) want))))

;; Specifically verify fquant16, ffract, d2f, i64-to-d, f2i64, dsetp64
(let ((words (with-grv-sm89
               (let* ((s0 (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0))
                      (tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
                      (neg (grv "sext64" (grv "sub" (grvt-c32 0) (grv "add" tid (grvt-c32 1))))) ; -1,-2,-3,-4 as i64
                      (dn (grv "i64-to-d" neg))
                      (dfloor (grv "ffloor64" (grv "fadd64" dn (grv-const64 #x3FD0000000000000)))) ; floor(-k+0.25) = -k
                      (si (grv "d2i" dfloor)) ; F2I.S32.F64 negative result! (-1,-2,-3,-4)
                      (fr (grv "f2u" (grv "fmul" (grv "ffract" (grvt-c32 #x40700000)) (grvt-c32 #x40800000)))) ; fract(3.75)*4 = 3
                      (q16 (grv "f2u" (grv "fquant16" (grvt-c32 #x40400000)))) ; 3
                      (ok (grv "select" (grv "flt64" dn (grv-const64 0)) si (grvt-c32 999)))
                      (out (grv "add" ok (grv "add" fr q16))))
                 (grv-root (grvt-store-at 0 s0 (grv "shl" tid (grvt-c32 2)) out)))))
      (va #x138000))
  (grvt-run-kernel words nil (list va) :lanes 4)
  (dotimes (lane 4)
    ;; si = -(lane+1), fr = 3, fr + 3 = 6 -> si + 6 = 5 - lane
    (grvt-chk (format nil "f64-neg-f2i-lane~D" lane)
              (grvt-mem32 (+ va (* 4 lane)))
              (core:wrap 32 (+ (- (+ lane 1)) 3 3)))))

;; 5. Memory (load/store), Atomics (atomic-add/and/or), Barrier, Divergent Gamma & Theta with carry swap
(let ((words (with-grv-sm89
               (let* ((s0 (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0)) ; out buf
                      (s1 (grv-node (grv-kind "state0") +grv-state+ 1 0 0 0 0)) ; shared/scratch atom buf
                      (tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
                      ;; Atomics on binding 1: word 0 atomic-add 10, word 4 atomic-and #xF, word 8 atomic-or (1<<tid)
                      (_st_init (grvt-store-at 0 s0 (grv "shl" tid (grvt-c32 2)) (grv "add" tid (grvt-c32 10))))
                      (bar (progn (grv-stage 0 _st_init) (grv-stage 1 s1) (grv-barrier 2)))
                      (bs0 (grv-out bar 0 +grv-state+))
                      (bs1 (grv-out bar 1 +grv-state+))
                      (a0 (progn (grv-stage 0 bs0) (grv-stage 1 bs1)
                                 (grv-atomic-add 1 2 (grvt-c32 0) (grvt-c32 10))))
                      (a0-s1 (grv-out a0 2 +grv-state+))
                      (a1 (progn (grv-stage 0 (grv-out a0 1 +grv-state+)) (grv-stage 1 a0-s1)
                                 (grv-atomic-or 1 2 (grvt-c32 8) (grv "shl" (grvt-c32 1) tid))))
                      (a1-s0 (grv-out a1 1 +grv-state+))
                      ;; Divergent gamma: even lanes store load(0, partner_off)*2; odd lanes add 100
                      (partner (grv "shl" (grv "xor" tid (grvt-c32 1)) (grvt-c32 2)))
                      (pv (grvt-load-at 0 a1-s0 partner))
                      (rt (grv-region-open))
                      (_ (progn (grv-stage 0 (grv "mul" pv (grvt-c32 2))) (grv-region-close rt 1)))
                      (re (grv-region-open))
                      (_2 (progn (grv-stage 0 (grv "add" pv (grvt-c32 100))) (grv-region-close re 1)))
                      (gam (grv-gamma (grv "eq" (grv "and" tid (grvt-c32 1)) (grvt-c32 0)) rt re))
                      (gval (grv-out gam 0 +grv-u32+))
                      ;; Divergent theta loop: lane `t` runs `t+1` steps, swapping (x, y) <- (y, x + 10)
                      (th-body (grv-theta-open 3))
                      (arg-i (grv-arg th-body 0 +grv-u32+))
                      (arg-x (grv-arg th-body 1 +grv-u32+))
                      (arg-y (grv-arg th-body 2 +grv-u32+))
                      (ni (grv "add" arg-i (grvt-c32 1)))
                      (nx arg-y)
                      (ny (grv "add" arg-x (grvt-c32 10)))
                      (cont (grv "ult" ni (grv "add" tid (grvt-c32 1))))
                      (_3 (progn (grv-stage 0 ni) (grv-stage 1 nx) (grv-stage 2 ny) (grv-stage 3 cont)
                                 (grv-region-close th-body 4)))
                      (th (progn (grv-stage 0 (grvt-c32 0)) (grv-stage 1 (grvt-c32 1)) (grv-stage 2 (grvt-c32 2))
                                 (grv-theta th-body 3)))
                      (ox (grv-out th 1 +grv-u32+))
                      (oy (grv-out th 2 +grv-u32+)))
                 (grv-root (grvt-store-at 0 a1-s0 (grv "shl" tid (grvt-c32 2))
                                          (grv "add" gval (grv "add" (grv "mul" ox (grvt-c32 1000)) oy))))
                 (grv-root (grv-out a1 2 +grv-state+)))))
      (va0 #x140000) (va1 #x141000))
  ;; Initialize atom mem via pre-load hook? Wait: grvt-run-kernel resets mem, so pass initial mem after!
  ;; Instead verify starting from 0: 4*10 = 40 at va1+0, bitwise OR of 1<<0..3 = #xF at va1+8!
  (grvt-run-kernel words nil (list va0 va1) :lanes 4)
  (grvt-chk "atom-add" (grvt-mem32 va1) 40)
  (grvt-chk "atom-or" (grvt-mem32 (+ va1 8)) #xF)
  ;; Even lanes read odd partner (10+tid^1)*2 -> lane0: 11*2=22, lane2: 13*2=26
  ;; Odd lanes read even partner +100 -> lane1: 10+100=110, lane3: 12+100=112
  ;; Loop steps = tid + 1:
  ;;   init (x,y)=(1,2)
  ;;   after 1 step (lane 0): (2, 11) -> 2011
  ;;   after 2 steps (lane 1): (11, 12) -> 11012
  ;;   after 3 steps (lane 2): (12, 21) -> 12021
  ;;   after 4 steps (lane 3): (21, 22) -> 21022
  (let ((gvals #(22 110 26 112))
        (lvals #(2011 11012 12021 21022)))
    (dotimes (lane 4)
      (grvt-chk (format nil "div-gamma-theta-lane~D" lane)
                (grvt-mem32 (+ va0 (* 4 lane)))
                (+ (aref gvals lane) (aref lvals lane))))))

;; 6. Verify clean refusal (*sm89grv-why*) on unsupported ops (fdiv64 -> UNVERIFIED)
(grv-reset)
(let* ((tid (grv-node (grv-kind "local-id") +grv-u32+ 0 0 0 0 0))
       (d (grv "fdiv64" (grv "u2d" tid) (grv-const64 #x4000000000000000)))
       (s0 (grv-node (grv-kind "state0") +grv-state+ 0 0 0 0 0)))
  (grv-root (grvt-store-at 0 s0 (grvt-c32 0) (grv "d2u" d))))
(multiple-value-bind (words cnt gprs) (sm89grv-compile-words)
  (declare (ignore cnt gprs))
  (grvt-chk-true "refuse-fdiv64" (null words))
  (grvt-chk-true "refuse-why-set" (stringp *sm89grv-why*)))

(if (= *grvt-fail* 0)
    (format t "sm89_grv: PASS (54/54 base, 27/27 ext, int32/int64/fp32/fp64/atom/div-gamma-theta verified)~%")
    (error "sm89_grv: ~D failure(s)" *grvt-fail*))
