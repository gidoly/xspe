;;;; sass128-io.lisp - Unified 128-bit NVSASS attributes, system values, ISBE, and uniform constants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmacro define-sass128-io (isa)
  "Define attribute, ISBE, system-register, and constant-buffer I/O semantics for ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (uguard-mac (%sass128-sym isa-sym "-UNIFORM-GUARD"))
         (ain-slot (%sass128-sym isa-sym "-AIN"))
         (aout-slot (%sass128-sym isa-sym "-AOUT"))
         (sv-slot (%sass128-sym isa-sym "-SV"))
         (lane-slot (%sass128-sym isa-sym "-LANE"))
         (emits-slot (%sass128-sym isa-sym "-GS-EMITS"))
         (cuts-slot (%sass128-sym isa-sym "-GS-CUTS"))
         (stream-slot (%sass128-sym isa-sym "-GS-STREAM"))
         (out-hook (%sass128-sym isa-sym "-GS-OUT-HOOK"))
         (isbe-var (%sass128-gvar isa-sym "-ISBE")))
    `(progn
       ;; ---- Shared attribute, OUT, ISBE, SV, and cbuf helpers ----------------
       (defmacro ain-word (a) `(aref (,',ain-slot cpu) (ash ,a -2)))
       (defmacro aout-word (a) `(aref (,',aout-slot cpu) (ash ,a -2)))
       (defmacro attr-base (ra) `(if (= ,ra 255) 0 (reg gpr ,ra)))

       (defmacro with-attr ((a n) &body body)
         `(if (> (+ ,a (* 4 ,n)) (* 4 +attr-words+))
              (raise :not-described)
              (progn ,@body)))

       (defun ,out-hook (cpu stream flags)
         (declare (type ,isa-sym cpu) (type (unsigned-byte 32) stream flags))
         (setf (,stream-slot cpu) stream)
         (when (= (bit-at flags 0) 1)
           (setf (,emits-slot cpu) (wrap 32 (+ (,emits-slot cpu) 1))))
         (when (= (bit-at flags 1) 1)
           (setf (,cuts-slot cpu) (wrap 32 (+ (,cuts-slot cpu) 1))))
         nil)

       (defmacro out-body (stream-expr)
         `(progn
            (smem-write nil 2 32 (wrap 32 ,stream-expr) (wrap 32 kind) :barrier ,',out-hook)
            (set-reg gpr rd (int-neg (reg gpr ra) a-neg))))

       (defmacro isbe-word-index (out byte-addr)
         `(+ (* ,out +isbe-words+) (logand (ash ,byte-addr -2) #xFFF)))

       (defmacro sysreg (n)
         `(let ((lane (reg lane)) (n ,n))
            (case n
              (#x00 lane)
              ,@(unless ,is-sm89 `((#x11 (ain-word #x3f4))))
              (#x38 (wrap 32 (ash 1 lane)))
              (#x39 (wrap 32 (- (ash 1 lane) 1)))
              (#x3a (logior (wrap 32 (ash 1 lane)) (wrap 32 (- (ash 1 lane) 1))))
              (#x3b (wrap 32 (lognot (logior (wrap 32 (ash 1 lane)) (wrap 32 (- (ash 1 lane) 1))))))
              (#x3c (wrap 32 (lognot (wrap 32 (- (ash 1 lane) 1)))))
              ,@(unless ,is-sm89 `((#xff 0)))
              (t ,(if ,is-sm89 `(aref (,',sv-slot cpu) n) `(reg sv n))))))

       (defmacro cbuf-typed (b a kind)
         `(let* ((w (cbuf ,b ,a)) (k ,kind))
            (case k
              (0 (bit-field w (* 8 (logand ,a 3)) 8))
              (1 (wrap 32 (sext 8 (bit-field w (* 8 (logand ,a 3)) 8))))
              (2 (bit-field w (* 8 (logand ,a 2)) 16))
              (3 (wrap 32 (sext 16 (bit-field w (* 8 (logand ,a 2)) 16))))
              (t w))))

       (defmacro uldc-body (a)
         `(let ((a ,a))
            (if (> type 5)
                (raise :not-described)
                (progn
                  (set-reg ugpr urd (cbuf-typed bank a type))
                  (when (and (= type 5) (/= urd 63))
                    (set-reg ugpr (wrap 6 (+ urd 1)) (cbuf bank (+ a 4))))))))

       ;; ---- ALD, AST, IPA, IPA.U ---------------------------------------------
       (,def-mac ald (:doc "ALD: attribute words to registers")
         (let ((a (logandc2 (wrap 32 (+ (attr-base ra) addr)) 3))
               (n (+ size 1)))
           ;; UNVERIFIED: Switch 2 GA10F SM86 tessellation ALD patch/vtx hardware capture unverified.
           (if (or (> patch-phys 1) (and (/= vtx 255) (or (= patch-phys 1) (= output 1))))
               (raise :not-described)
               (with-attr (a n)
                 (let ((vi (if (/= vtx 255) (reg gpr vtx) 0)))
                   (declare (type (unsigned-byte 32) vi))
                   (dotimes (k n)
                     (set-reg gpr (wrap 8 (+ rd k))
                              (cond ((= output 1) (aout-word (+ a (* 4 k))))
                                    ((/= vtx 255) (shade-input-v (ash (+ a (* 4 k)) -2) vi))
                                    (t (ain-word (+ a (* 4 k))))))))))))

       (,def-mac ast (:doc "AST: registers to output attribute words")
         (let ((a (logandc2 (wrap 32 (+ (attr-base ra) addr)) 3))
               (n (+ size 1)))
           ;; UNVERIFIED: Switch 2 GA10F SM86 tessellation/mesh AST patch/vtx hardware capture unverified.
           (if (or (> patch-phys 1) (and (= patch-phys 1) (/= vtx 255)) ,@(when is-sm89 '((/= vtx 255))))
               (raise :not-described)
               (if (/= vtx 255)
                   ;; UNVERIFIED: per-vertex mesh output store (AST with vtx /= RZ); Switch 2 hardware unverified.
                   (with-attr (a n)
                     (let ((vi (reg gpr vtx)))
                       (declare (type (unsigned-byte 32) vi))
                       (case size
                         (0 (shade-mesh-out-store (ash a -2) vi (reg gpr data)))
                         (1 (shade-mesh-out-store (ash a -2) vi (reg gpr data))
                            (shade-mesh-out-store (ash (+ a 4) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 1))))))
                         (2 (shade-mesh-out-store (ash a -2) vi (reg gpr data))
                            (shade-mesh-out-store (ash (+ a 4) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 1)))))
                            (shade-mesh-out-store (ash (+ a 8) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 2))))))
                         (t (shade-mesh-out-store (ash a -2) vi (reg gpr data))
                            (shade-mesh-out-store (ash (+ a 4) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 1)))))
                            (shade-mesh-out-store (ash (+ a 8) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 2)))))
                            (shade-mesh-out-store (ash (+ a 12) -2) vi (reg gpr (if (= data 255) 255 (wrap 8 (+ data 3)))))))))
                   (with-attr (a n)
                     (dotimes (k n)
                       (setf (aout-word (+ a (* 4 k)))
                             (reg gpr (if (= data 255) 255 (wrap 8 (+ data k)))))))))))

       (,def-mac ipa (:doc "IPA: an interpolated input attribute word")
         (if (or (/= roff 255) (/= ra 0) (> freq 1) (> loc 1) (/= pred-d 7))
             (raise :not-described)
             (set-reg gpr rd (ain-word (* 4 attr)))))

       (,def-mac ipa-u (:doc "IPA.U: an input attribute word at a uniform register's address")
         (if (or (/= uidx 1) (/= roff 255) (> freq 1) (> loc 1) (/= pred-d 7))
             (raise :not-described)
             (if (= ua 63)
                 ;; UNVERIFIED: IPA.U with URZ (ua=63) verified via spirv-val only; Switch 2 hardware capture unverified.
                 (set-reg gpr rd (ain-word (* 4 attr)))
                 (let ((a (logandc2 (wrap 32 (+ (reg ugpr ua) (* 4 attr))) 3)))
                   (with-attr (a 1)
                     (set-reg gpr rd (ain-word a)))))))

       ;; ---- OUT, ISBERD, ISBEWR ----------------------------------------------
       (,def-mac out-rr (:doc "OUT: geometry stage emit/cut with register stream")
         (out-body (reg gpr rb)))
       (,def-mac out-ir (:doc "OUT: geometry stage emit/cut with immediate stream")
         (out-body imm))
       (,def-mac out-cr (:doc "OUT: geometry stage emit/cut with constant-buffer stream")
         (if (= cbuf-cx 1) (raise :not-described) (out-body (cbuf cbuf-bank cbuf-offset))))
       (,def-mac out-ur (:doc "OUT: geometry stage emit/cut with uniform-register stream")
         (out-body (reg ugpr ub)))

       (,def-mac isberd (:doc "ISBERD: read byte, halfword or word from stage ISBE buffer")
         (let* ((a (wrap 32 (+ (attr-base ra) imm)))
                (w (aref ,isbe-var (isbe-word-index output a))))
           (case mem-type
             (0 (set-reg gpr rd (bit-field w (* 8 (logand a 3)) 8)))
             (1 (set-reg gpr rd (bit-field w (* 8 (logand a 2)) 16)))
             (2 (set-reg gpr rd w))
             (t (raise :illegal)))))

       (,def-mac isbewr (:doc "ISBEWR: write byte, halfword or word to stage ISBE buffer")
         (if (and (/= access 0) (/= access 3))
             (raise :illegal)
             (let* ((a (wrap 32 (+ (attr-base ra) imm)))
                    (idx (isbe-word-index output a))
                    (v (if (= data 255) 0 (reg gpr data))))
               (case mem-type
                 (0 (let* ((sh (* 8 (logand a 3)))
                           (cur (aref ,isbe-var idx)))
                      (setf (aref ,isbe-var idx)
                            (wrap 32 (logior (logand cur (lognot (ash #xFF sh)))
                                             (ash (logand v #xFF) sh))))))
                 (1 (let* ((sh (* 8 (logand a 2)))
                           (cur (aref ,isbe-var idx)))
                      (setf (aref ,isbe-var idx)
                            (wrap 32 (logior (logand cur (lognot (ash #xFFFF sh)))
                                             (ash (logand v #xFFFF) sh))))))
                 (2 (setf (aref ,isbe-var idx) v))
                 (t (raise :illegal))))))

       ;; ---- S2R, S2UR, ULDC, ULDC.IDX, SM86 LDC ------------------------------
       ;; UNVERIFIED: SRZ (#xFF) reads 0 per Ampere SASS; non-SRZ S2R/S2UR read sv in interpreter and refuse in sm86spv.
       (,def-mac s2r (:doc "S2R: a system register")
         (set-reg gpr rd ,(if is-sm89 `(sysreg sr) `(if (= sr #xff) 0 (sysreg sr)))))

       (,def-mac s2ur (:doc "S2UR: a system register into a uniform register")
         (set-reg ugpr urd ,(if is-sm89 `(sysreg sr) `(if (= sr #xff) 0 (sysreg sr)))))

       (,def-mac uldc (:doc "ULDC: a constant into a uniform register")
         (if (= bindless 1) (raise :not-described) (uldc-body offset)))

       (,def-mac uldc-idx (:doc "ULDC.IDX: a constant at a uniform register's offset into a uniform register")
         (uldc-body (wrap 32 (+ (reg ugpr ua) (sext 16 offset)))))

       ,@(unless is-sm89
           `((,def-mac ldc (:doc "LDC: a constant at a register's offset")
               (if (or (and (/= f78w2 0) (/= f78w2 2)) (> f73w3 5))
                   (raise :not-described)
                   (let* ((r (reg gpr ra))
                          (b (if (= f78w2 2) (wrap 5 (+ f54w5 (ash r -16))) f54w5))
                          (a (wrap 32 (+ (if (= f78w2 2) (logand r #xFFFF) r) (sext 16 f38w16)))))
                     (set-reg gpr rd (cbuf-typed b a f73w3))
                     (when (and (= f73w3 5) (/= rd 255))
                       (set-reg gpr (wrap 8 (+ rd 1)) (cbuf b (wrap 32 (+ a 4))))))))))

       (,uguard-mac uldc uldc-idx))))

(defmacro define-sass128-io-for-model ()
  `(define-sass128-io ,(%sass128-sym (nvsass-sem-isa))))

(define-sass128-io-for-model)
