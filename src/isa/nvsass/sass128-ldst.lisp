;;;; sass128-ldst.lisp - Unified 128-bit NVSASS constant, global, shared, local memory, and atomics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces duplicate sm86-ldst.lisp and sm89-ldst.lisp (MEMBAR and BAR
;;;; consolidated into sass128-flow.lisp). Preserves SM86's [SCARLETNX]
;;;; non-raising clamped register pairs and [DOCUMENTSASS] SM89 alignment checks,
;;;; cop/memdesc guards, and 64-bit integer ATOMG/RED.
;;;;
;;;; HYPOTHESIS: global/shared/local atomics run sequentially per lane; multi-lane
;;;; ATOMS.POPC.INC reduces active lanes by running each lane in turn.

(in-package :isa.nvsass)

;;; ---- Shared SM86/SM89 atomic helpers ----------------------------------------

(defmacro sass128-atomic-int-ok-p (kind how)
  `(and (or (= ,kind 0) (= ,kind 1))
        (case ,how ((0 1 2 5 6 7 8) t) (t nil))))

(defmacro sass128-atomic-int-step (how kind old v)
  `(case ,how
     (0 (rmw-op :add 32 ,old ,v))
     (1 (if (= ,kind 1) (rmw-op :smin 32 ,old ,v) (rmw-op :umin 32 ,old ,v)))
     (2 (if (= ,kind 1) (rmw-op :smax 32 ,old ,v) (rmw-op :umax 32 ,old ,v)))
     (5 (rmw-op :and 32 ,old ,v))
     (6 (rmw-op :or 32 ,old ,v))
     (7 (rmw-op :xor 32 ,old ,v))
     (t ,v)))

(defmacro sass128-atomic-u64-step (how old v)
  `(case ,how
     (0 (rmw-op :add 64 ,old ,v))
     (1 (rmw-op :umin 64 ,old ,v))
     (2 (rmw-op :umax 64 ,old ,v))
     (5 (rmw-op :and 64 ,old ,v))
     (6 (rmw-op :or 64 ,old ,v))
     (7 (rmw-op :xor 64 ,old ,v))
     (t ,v)))

(defmacro sass128-atom-global-addr (e-form ur-form ue-form)
  "Effective 64-bit global byte address for ATOMG/RED: Ra(.E) + optional UR(.E) + sext24(offset)."
  `(wrap 64 (+ (logior (reg gpr ra)
                       (if (and (= ,e-form 1) (< ra 255)) (ash (reg gpr (+ ra 1)) 32) 0))
               ,(if ur-form
                    `(let ((u (wrap 6 ,ur-form)))
                       (if (< u 63)
                           (logior (reg ugpr u)
                                   (if (and (= ,ue-form 1) (< u 62)) (ash (reg ugpr (+ u 1)) 32) 0))
                           0))
                    0)
               (sext 24 offset))))

(defmacro sass128-atom-stack-addr (has-ur ur-expr)
  "Effective 32-bit shared byte address for ATOMS: (Ra << stride_shift) + sext24(offset) + optional UR."
  `(let ((shift (case stride (0 0) (1 2) (2 3) (t 4))))
     (wrap 32 (+ (wrap 32 (ash (reg gpr ra) shift))
                 (sext 24 offset)
                 ,(if has-ur
                      `(let ((u (wrap 6 ,ur-expr)))
                         (if (and (= ,has-ur 1) (< u 63)) (reg ugpr u) 0))
                      0)))))

(defmacro sass128-global-atomic (ea-form write-old-p is-sm89)
  `(let ((fadd-p (and (= kind 3) (= how 0)))
         ,@(when is-sm89
             `((u64-p (and (= kind 2) (case how ((0 1 2 5 6 7 8) t) (t nil)))))))
     (cond
       ,@(when is-sm89
           `((u64-p
              (let* ((a (logand ,ea-form (lognot 7)))
                     (v-lo (reg gpr data))
                     (v-hi (if (= data 255) 0 (reg gpr (wrap 8 (+ data 1)))))
                     (v64 (logior v-lo (ash v-hi 32)))
                     (old64 (mem 64 a))
                     (new64 (sass128-atomic-u64-step how old64 v64)))
                (set-mem 64 a new64)
                ,@(when write-old-p
                    `((set-reg gpr rd (wrap 32 old64))
                      (unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) (bit-field old64 32 32)))))))))
       ((or fadd-p (sass128-atomic-int-ok-p kind how))
        (let* ((a (logand ,ea-form (lognot 3)))
               (v (reg gpr data))
               (old (mem 32 a))
               (new (if fadd-p
                        ,(if is-sm89
                             `(fftz :f32 (fadd :f32 :rne (fdaz :f32 old) (fdaz :f32 v)))
                             `(canon :f32 (ftz32 (fadd :f32 :rne (daz32 old 1) (daz32 v 1)) 1)))
                        (sass128-atomic-int-step how kind old v))))
          (set-mem 32 a new)
          ,@(when write-old-p `((set-reg gpr rd old)))))
       (t (raise :not-described)))))

;; UNVERIFIED: SM86 global/shared integer atomics lowered via core:shade-atomic-global/shared; untested on retail Switch 2 hardware.
(defmacro sm86-atomic-op ()
  `(case how (0 0) (1 (if (= kind 1) 4 6)) (2 (if (= kind 1) 5 7)) (5 1) (6 2) (7 3) (t 8)))

(defmacro sass128-shared-atomic (a-form &optional is-sm89)
  `(if (not (sass128-atomic-int-ok-p kind how))
       (raise :not-described)
       ,(if is-sm89
            `(let* ((idx (ash ,a-form -2))
                    (v (reg gpr data))
                    (old (shared-word idx))
                    (new (sass128-atomic-int-step how kind old v)))
               (setf (shared-word idx) new)
               (set-reg gpr rd old))
            `(if (= rd 255)
                 (shade-atomic-shared-void (sm86-atomic-op) ,a-form (reg gpr data))
                 (set-reg gpr rd (shade-atomic-shared (sm86-atomic-op) ,a-form (reg gpr data)))))))

;;; ---- SM86 load/store helpers ------------------------------------------------

(defmacro sm86-mem-kind-words (kind) `(case ,kind (5 2) (6 4) (t 1)))
(defmacro sm86-gpr-at (r k) `(if (>= (+ ,r ,k) 255) 255 (+ ,r ,k)))
;; A store's register K, the same number with each K's own test: the tiling front finds the values of a field that need
;; a guard where the field itself is compared with a number, and (+ R K) is not the field. Without them four words
;; from R254 on were planned as R256 and R257
(defmacro sm86-store-reg (r k)
  `(case ,k ,@(loop for i below 4 collect `(,(if (= i 3) t i) (if (>= ,r ,(- 255 i)) 255 (+ ,r ,i))))))
;; A load's register K: the first is R itself, not (+ R 0). Its narrow kinds write RD and its wide ones begin
;; there, and the tiling front takes each spelling of a register as a target of its own, each keeping the old
;; value outside its kinds: the second store of the two then undid the first
(defmacro sm86-load-reg (r k) `(if (= ,k 0) ,r (sm86-gpr-at ,r ,k)))

(defmacro sm86-subword-read (word a kind)
  `(let* ((w ,word)
          (a32 (wrap 32 ,a))
          (b16 (bit-at ,kind 1))
          (sgn (bit-at ,kind 0))
          (sh (ash (logand a32 (- 3 b16)) 3))
          (mask (+ #xFF (* #xFF00 b16)))
          (uval (logand (ash w (- sh)) mask))
          (sb (* sgn (ash #x80 (ash b16 3)))))
     (declare (type (unsigned-byte 32) w a32 b16 sgn sh mask uval sb))
     (wrap 32 (- (logxor uval sb) sb))))

(defmacro sm86-subword-write (word a kind v)
  `(let* ((w ,word)
          (b16 (bit-at ,kind 1))
          (sh (ash (logand (wrap 32 ,a) (- 3 b16)) 3))
          (mask (ash (+ #xFF (* #xFF00 b16)) sh)))
     (declare (type (unsigned-byte 32) w b16 sh mask))
     (logior (logand w (lognot mask)) (logand (ash ,v sh) mask))))

(defmacro sm86-global-address (e-form ur-form ue-form)
  (if ur-form
      `(wrap 64 (+ (logior (reg gpr ra)
                           (if (= ,e-form 1) (ash (reg gpr (sm86-load-reg ra 1)) 32) 0))
                   (let ((u ,ur-form))
                     (if (< u 63)
                         (logior (reg ugpr u)
                                 (if (and (= ,ue-form 1) (< u 62)) (ash (reg ugpr (+ u 1)) 32) 0))
                         0))
                   (sext 24 offset)))
      `(+ (logior (reg gpr ra)
                  (if (= ,e-form 1) (ash (reg gpr (min 255 (+ ra 1))) 32) 0))
          (sext 24 offset))))

(defmacro sm86-stack-address (has-ur ur-expr)
  `(let ((shift (case stride (0 0) (1 2) (2 3) (t 4))))
     (wrap 32 (+ (wrap 32 (ash (reg gpr ra) shift))
                 (sext 24 offset)
                 ,(if has-ur `(if (and (= ,has-ur 1) (< ,ur-expr 63)) (reg ugpr ,ur-expr) 0) 0)))))

;; UNVERIFIED: DocumentSASS SM86 (sidl-sm86.lisp) LDL/STL have no stride field and STL.NOU has no uniform register; untested on retail Switch 2 hardware.
(defmacro sm86-local-address (has-ur ur-expr)
  `(wrap 32 (+ (reg gpr ra) (sext 24 offset)
               ,(if has-ur `(if (and (= ,has-ur 1) (< ,ur-expr 63)) (reg ugpr ,ur-expr) 0) 0))))

;; UNVERIFIED: SM86 global loads/stores lowered via aligned 32-bit window64 loads and byte/half/word stores; untested on retail Switch 2 hardware.
(defmacro sm86-global-load (e-form ur-form ue-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((ea (sm86-global-address ,e-form ,ur-form ,ue-form)))
         (if (< kind 4)
             (set-reg gpr rd
                      (sm86-subword-read
                       (mem 32 (logand ea (lognot 3)))
                       (+ (reg gpr ra)
                          ,@(when ur-form `((if (< ,ur-form 63) (reg ugpr ,ur-form) 0)))
                          (sext 24 offset))
                       kind))
             (let ((base (logand ea (lognot 3))))
               (dotimes (k (sm86-mem-kind-words kind))
                 (set-reg gpr (sm86-load-reg rd k) (mem 32 (+ base (* k 4))))))))))

(defmacro sm86-global-store (e-form ur-form ue-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((ea (sm86-global-address ,e-form ,ur-form ,ue-form)))
         (case kind
           ((0 1) (set-mem 8 ea (wrap 8 (reg gpr data))))
           ((2 3) (set-mem 16 (logand ea (lognot 1)) (wrap 16 (reg gpr data))))
           (t (let ((base (logand ea (lognot 3))))
                (dotimes (k (sm86-mem-kind-words kind))
                  (set-mem 32 (+ base (* k 4)) (reg gpr (sm86-store-reg data k))))))))))

(defmacro sm86-lds-load (arr a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((a ,a-form))
         (if (< kind 4)
             (set-reg gpr rd (sm86-subword-read (smem-read ,arr 16 32 (logand a (lognot 3)) :word) a kind))
             (let ((base (logand a (lognot 3))))
               (dotimes (k (sm86-mem-kind-words kind))
                 (set-reg gpr (sm86-load-reg rd k) (smem-read ,arr 16 32 (wrap 32 (+ base (* 4 k))) :word))))))))

(defmacro sm86-lds-store (arr a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((a ,a-form))
         (cond ((< kind 4)
                ;; A full word store could overwrite a neighbouring lane's byte.
                (let ((i (ash a -2)))
                  (setf (shared-word i) (sm86-subword-write (shared-word i) a kind (reg gpr data)))))
               ((= kind 4) (smem-write ,arr 16 32 (logand a (lognot 3)) (reg gpr data) :word))
               ((= kind 5)
                (let ((base (logand a (lognot 3))))
                  (smem-write ,arr 16 32 base (reg gpr data) :word)
                  (smem-write ,arr 16 32 (wrap 32 (+ base 4)) (reg gpr (sm86-store-reg data 1)) :word)))
               (t
                (let ((base (logand a (lognot 3))))
                  (smem-write ,arr 16 32 base (reg gpr data) :word)
                  (smem-write ,arr 16 32 (wrap 32 (+ base 4)) (reg gpr (sm86-store-reg data 1)) :word)
                  (smem-write ,arr 16 32 (wrap 32 (+ base 8)) (reg gpr (sm86-store-reg data 2)) :word)
                  (smem-write ,arr 16 32 (wrap 32 (+ base 12)) (reg gpr (sm86-store-reg data 3)) :word)))))))

;; UNVERIFIED: SM86 local loads/stores lowered via 14-bit smem-read/smem-write (:window :local-load/:local-store); untested on retail Switch 2 hardware.
(defmacro sm86-stack-load (arr-expr a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((a ,a-form))
         (if (< kind 4)
             (set-reg gpr rd (sm86-subword-read (smem-read ,arr-expr 14 32 (logand a (lognot 3)) :word) a kind))
             (let ((base (logand a (lognot 3))))
               (dotimes (k (sm86-mem-kind-words kind))
                 (set-reg gpr (sm86-load-reg rd k) (smem-read ,arr-expr 14 32 (wrap 32 (+ base (* 4 k))) :word))))))))

(defmacro sm86-stack-store (arr-expr a-form)
  `(if (> kind 6)
       (raise :not-described)
       (let ((a ,a-form))
         (cond ((< kind 4)
                (let ((base (logand a (lognot 3))))
                  (smem-write ,arr-expr 14 32 base
                              (sm86-subword-write (smem-read ,arr-expr 14 32 base :word) a kind (reg gpr data))
                              :word)))
               ((= kind 4) (smem-write ,arr-expr 14 32 (logand a (lognot 3)) (reg gpr data) :word))
               ((= kind 5)
                (let ((base (logand a (lognot 3))))
                  (smem-write ,arr-expr 14 32 base (reg gpr data) :word)
                  (smem-write ,arr-expr 14 32 (wrap 32 (+ base 4)) (reg gpr (sm86-store-reg data 1)) :word)))
               (t
                (let ((base (logand a (lognot 3))))
                  (smem-write ,arr-expr 14 32 base (reg gpr data) :word)
                  (smem-write ,arr-expr 14 32 (wrap 32 (+ base 4)) (reg gpr (sm86-store-reg data 1)) :word)
                  (smem-write ,arr-expr 14 32 (wrap 32 (+ base 8)) (reg gpr (sm86-store-reg data 2)) :word)
                  (smem-write ,arr-expr 14 32 (wrap 32 (+ base 12)) (reg gpr (sm86-store-reg data 3)) :word)))))))

;;; ---- SM89 load/store helpers ([DOCUMENTSASS] sm_89_instructions.txt) -----

(defmacro sm89-mem-check-reg64 (r)
  `(when (and (/= ,r 255) (or (= ,r 254) (= (bit-at ,r 0) 1)))
     (raise :illegal)))

(defmacro sm89-mem-check-reg128 (r)
  `(when (and (/= ,r 255) (or (> ,r 252) (/= (bit-field ,r 0 2) 0)))
     (raise :illegal)))

(defmacro sm89-subword-get (word a sz)
  `(case ,sz
     (0 (bit-field ,word (* 8 (bit-field ,a 0 2)) 8))
     (1 (wrap 32 (sext 8 (bit-field ,word (* 8 (bit-field ,a 0 2)) 8))))
     (2 (bit-field ,word (* 16 (bit-at ,a 1)) 16))
     (t (wrap 32 (sext 16 (bit-field ,word (* 16 (bit-at ,a 1)) 16))))))

(defmacro sm89-subword-put (word a sz v)
  `(if (< ,sz 2)
       (dpb (wrap 8 ,v) (byte 8 (* 8 (bit-field ,a 0 2))) ,word)
       (dpb (wrap 16 ,v) (byte 16 (* 16 (bit-at ,a 1))) ,word)))

(defmacro sm89-global-addr (e-expr has-u ureg-expr reg64-expr ra-expr off-expr)
  `(let* ((base-r (if (and (= ,e-expr 1) ,reg64-expr)
                      (logior (reg gpr ,ra-expr) (ash (reg gpr (wrap 8 (+ ,ra-expr 1))) 32))
                      (reg gpr ,ra-expr)))
          (base-u ,(if has-u
                       `(if (= ,e-expr 1)
                            (let ((u0 (wrap 6 ,ureg-expr)))
                              (logior (reg ugpr u0)
                                      (if (= u0 63) 0 (ash (reg ugpr (wrap 6 (+ u0 1))) 32))))
                            (reg ugpr (wrap 6 ,ureg-expr)))
                       0))
          (off ,(if has-u
                    `(sext 24 ,off-expr)
                    `(if (= ,ra-expr 255) ,off-expr (sext 24 ,off-expr)))))
     (wrap 64 (+ base-r base-u off))))

(defmacro sm89-global-load (ea sz rd)
  `(case ,sz
     (0 (set-reg gpr ,rd (mem 8 ,ea)))
     (1 (set-reg gpr ,rd (wrap 32 (sext 8 (mem 8 ,ea)))))
     (2 (set-reg gpr ,rd (mem 16 ,ea)))
     (3 (set-reg gpr ,rd (wrap 32 (sext 16 (mem 16 ,ea)))))
     (4 (set-reg gpr ,rd (mem 32 ,ea)))
     (5 (sm89-mem-check-reg64 ,rd)
        (set-reg gpr ,rd (mem 32 ,ea))
        (unless (= ,rd 255)
          (set-reg gpr (wrap 8 (+ ,rd 1)) (mem 32 (wrap 64 (+ ,ea 4))))))
     (t (sm89-mem-check-reg128 ,rd)
        (set-reg gpr ,rd (mem 32 ,ea))
        (unless (= ,rd 255)
          (set-reg gpr (wrap 8 (+ ,rd 1)) (mem 32 (wrap 64 (+ ,ea 4))))
          (set-reg gpr (wrap 8 (+ ,rd 2)) (mem 32 (wrap 64 (+ ,ea 8))))
          (set-reg gpr (wrap 8 (+ ,rd 3)) (mem 32 (wrap 64 (+ ,ea 12))))))))

(defmacro sm89-global-store (ea sz rb)
  `(case ,sz
     ((0 1) (set-mem 8 ,ea (wrap 8 (reg gpr ,rb))))
     ((2 3) (set-mem 16 ,ea (wrap 16 (reg gpr ,rb))))
     (4 (set-mem 32 ,ea (reg gpr ,rb)))
     (5 (sm89-mem-check-reg64 ,rb)
        (set-mem 32 ,ea (reg gpr ,rb))
        (set-mem 32 (wrap 64 (+ ,ea 4)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 1))))))
     (t (sm89-mem-check-reg128 ,rb)
        (set-mem 32 ,ea (reg gpr ,rb))
        (set-mem 32 (wrap 64 (+ ,ea 4))  (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 1)))))
        (set-mem 32 (wrap 64 (+ ,ea 8))  (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 2)))))
        (set-mem 32 (wrap 64 (+ ,ea 12)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 3))))))))

(defmacro sm89-array-addr (ra off has-u ureg stride)
  `(let* ((scale (ash 1 ,stride))
          (base (wrap 32 (* (reg gpr ,ra) scale)))
          (uoff ,(if has-u `(reg ugpr (wrap 6 ,ureg)) 0)))
     (wrap 32 (+ base uoff (sext 24 ,off)))))

(defmacro sm89-word-load (word-fn a sz rd)
  `(let ((wi (ash ,a -2)))
     (case ,sz
       ((0 1 2 3) (set-reg gpr ,rd (sm89-subword-get (,word-fn wi) ,a ,sz)))
       (4 (set-reg gpr ,rd (,word-fn wi)))
       (5 (sm89-mem-check-reg64 ,rd)
          (set-reg gpr ,rd (,word-fn wi))
          (unless (= ,rd 255) (set-reg gpr (wrap 8 (+ ,rd 1)) (,word-fn (+ wi 1)))))
       (t (sm89-mem-check-reg128 ,rd)
          (set-reg gpr ,rd (,word-fn wi))
          (unless (= ,rd 255)
            (set-reg gpr (wrap 8 (+ ,rd 1)) (,word-fn (+ wi 1)))
            (set-reg gpr (wrap 8 (+ ,rd 2)) (,word-fn (+ wi 2)))
            (set-reg gpr (wrap 8 (+ ,rd 3)) (,word-fn (+ wi 3))))))))

(defmacro sm89-word-store (word-fn a sz rb)
  `(let ((wi (ash ,a -2)))
     (case ,sz
       ((0 1 2 3) (setf (,word-fn wi) (sm89-subword-put (,word-fn wi) ,a ,sz (reg gpr ,rb))))
       (4 (setf (,word-fn wi) (reg gpr ,rb)))
       (5 (sm89-mem-check-reg64 ,rb)
          (setf (,word-fn wi) (reg gpr ,rb)
                (,word-fn (+ wi 1)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 1))))))
       (t (sm89-mem-check-reg128 ,rb)
          (setf (,word-fn wi) (reg gpr ,rb)
                (,word-fn (+ wi 1)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 1))))
                (,word-fn (+ wi 2)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 2))))
                (,word-fn (+ wi 3)) (if (= ,rb 255) 0 (reg gpr (wrap 8 (+ ,rb 3)))))))))

;;; ---- Unified LD/ST & Atomic Definitions ------------------------------------

(defmacro define-sass128-ldst (isa)
  "Define global, shared, local memory, and atomic semantics for 128-bit NVSASS model ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89))
         (shared (if (eq isa-sym 'sm89) (%sass128-gvar isa-sym "-SHARED") 'core:*shade-shared*))
         (local-slot (%sass128-sym isa-sym "-LOCAL"))
         (def-mac (%sass128-sym "DEF" isa-sym)))
    `(progn
       ,@(if is-sm89
             `((,def-mac ldc (:doc "LDC: constant buffer load")
                 (cond
                   ((>= sz 6) (raise :illegal))
                   ((/= ad 0) (raise :not-described))
                   (t (let* ((a (wrap 32 (+ (reg gpr ra) (sext 16 cbuf-offset))))
                             (w (cbuf cbuf-bank a)))
                        (case sz
                          ((0 1 2 3) (set-reg gpr rd (sm89-subword-get w a sz)))
                          (4 (set-reg gpr rd w))
                          (t (sm89-mem-check-reg64 rd)
                             (set-reg gpr rd w)
                             (unless (= rd 255)
                               (set-reg gpr (wrap 8 (+ rd 1)) (cbuf cbuf-bank (wrap 32 (+ a 4)))))))))))

               (,def-mac ldg (:doc "LDG (uniform offset)")
                 (cond
                   ((or (= sz 7) (>= cop 6)) (raise :illegal))
                   ((or (= memdesc 1) (/= pu 7) (/= pnz 0)) (raise :not-described))
                   (t (when (and (= e 1) (= b90 1)) (sm89-mem-check-reg64 ra))
                      (sm89-global-load (sm89-global-addr e t urb (= b90 1) ra offset) sz rd))))
               (,def-mac ldg-nou (:doc "LDG (non-uniform)")
                 (cond
                   ((or (= sz 7) (>= cop 6)) (raise :illegal))
                   ((or (= memdesc 1) (/= pu 7) (/= pnz 0)) (raise :not-described))
                   (t (when (= e 1) (sm89-mem-check-reg64 ra))
                      (sm89-global-load (sm89-global-addr e nil 0 t ra offset) sz rd))))
               (,def-mac stg (:doc "STG (uniform offset)")
                 (cond
                   ((or (= sz 7) (>= cop 6)) (raise :illegal))
                   ((= memdesc 1) (raise :not-described))
                   (t (when (and (= e 1) (= b90 1)) (sm89-mem-check-reg64 ra))
                      (sm89-global-store (sm89-global-addr e t urc (= b90 1) ra offset) sz rb))))
               (,def-mac stg-nou (:doc "STG (non-uniform)")
                 (cond
                   ((or (= sz 7) (>= cop 6)) (raise :illegal))
                   ((= memdesc 1) (raise :not-described))
                   (t (when (= e 1) (sm89-mem-check-reg64 ra))
                      (sm89-global-store (sm89-global-addr e nil 0 t ra offset) sz rb))))

               (,def-mac lds (:doc "LDS: shared memory load")
                 (if (= sz 7)
                     (raise :illegal)
                     (let ((a (if (= b91 1)
                                  (sm89-array-addr ra offset t urb stride)
                                  (if (= ra 255) (wrap 32 offset) (sm89-array-addr ra offset nil 0 stride)))))
                       (sm89-word-load shared-word a sz rd))))
               (,def-mac sts (:doc "STS (uniform offset)")
                 (if (= sz 7)
                     (raise :illegal)
                     (sm89-word-store shared-word (sm89-array-addr ra offset t urc stride) sz rb)))
               (,def-mac sts-nou (:doc "STS (non-uniform)")
                 (if (= sz 7)
                     (raise :illegal)
                     (let ((a (if (= ra 255) (wrap 32 offset) (sm89-array-addr ra offset nil 0 stride))))
                       (sm89-word-store shared-word a sz rb))))

               (,def-mac ldl (:doc "LDL: lane local memory load")
                 (if (or (= sz 7) (>= cop 6))
                     (raise :illegal)
                     (if (= memdesc 1)
                         (raise :not-described)
                         (let ((a (if (= b91 1)
                                      (sm89-array-addr ra offset t urb 0)
                                      (if (= ra 255) (wrap 32 offset) (sm89-array-addr ra offset nil 0 0)))))
                           (sm89-word-load local-word a sz rd)))))
               (,def-mac stl (:doc "STL (uniform offset)")
                 (if (or (= sz 7) (>= cop 6))
                     (raise :illegal)
                     (if (= memdesc 1)
                         (raise :not-described)
                         (sm89-word-store local-word (sm89-array-addr ra offset t urc 0) sz rb))))
               (,def-mac stl-nou (:doc "STL (non-uniform)")
                 (if (or (= sz 7) (>= cop 6))
                     (raise :illegal)
                     (if (= memdesc 1)
                         (raise :not-described)
                         (let ((a (if (= ra 255) (wrap 32 offset) (sm89-array-addr ra offset nil 0 0))))
                           (sm89-word-store local-word a sz rb))))))

             `((,def-mac ldg (:doc "LDG: load global memory") (sm86-global-load e ur ue))
               (,def-mac ldg-nou (:doc "LDG.NOU: load global memory without uniform register") (sm86-global-load e nil 0))
               (,def-mac stg (:doc "STG: store global memory") (sm86-global-store e ur ue))
               (,def-mac stg-nou (:doc "STG.NOU: store global memory without uniform register") (sm86-global-store e nil 0))
               (,def-mac lds (:doc "LDS: load shared memory") (sm86-lds-load ,shared (sm86-stack-address b91 ur)))
               (,def-mac sts (:doc "STS: store shared memory") (sm86-lds-store ,shared (sm86-stack-address b91 ur)))
               (,def-mac sts-nou (:doc "STS.NOU: store shared memory without uniform form") (sm86-lds-store ,shared (sm86-stack-address b91 ur)))
               (,def-mac ldl (:doc "LDL: load local memory") (sm86-stack-load (,local-slot cpu) (sm86-local-address b91 ur)))
               (,def-mac stl (:doc "STL: store local memory") (sm86-stack-store (,local-slot cpu) (sm86-local-address b91 ur)))
               (,def-mac stl-nou (:doc "STL.NOU: store local memory without uniform form") (sm86-stack-store (,local-slot cpu) (sm86-local-address nil 0)))))

       ;; ---- Shared global and shared atomics --------------------------------
       (,def-mac atomg (:doc "ATOMG: global memory atomic")
         (sass128-global-atomic (sass128-atom-global-addr e ur e) t ,is-sm89))
       (,def-mac atomg-nou (:doc "ATOMG.NOU: global memory atomic without uniform register")
         ,(if is-sm89
              `(sass128-global-atomic (sass128-atom-global-addr e nil 0) t t)
              `(if (and (= e 1) (or (= kind 0) (= kind 1)))
                   (if (not (sass128-atomic-int-ok-p kind how))
                       (raise :not-described)
                       (if (= rd 255)
                           (shade-atomic-global-void (sm86-atomic-op) (reg gpr ra) (reg gpr (min 255 (+ ra 1))) (wrap 32 (sext 24 offset)) (reg gpr data))
                           (set-reg gpr rd (shade-atomic-global (sm86-atomic-op) (reg gpr ra) (reg gpr (min 255 (+ ra 1))) (wrap 32 (sext 24 offset)) (reg gpr data)))))
                   (sass128-global-atomic (sass128-atom-global-addr e nil 0) t nil))))
       (,def-mac red (:doc "RED: global memory atomic reduction")
         ,(if is-sm89
              `(sass128-global-atomic (sass128-atom-global-addr e (if (= b91 1) ur 63) e) nil t)
              `(if (and (= e 1) (= b91 0) (or (= kind 0) (= kind 1)))
                   (if (not (sass128-atomic-int-ok-p kind how))
                       (raise :not-described)
                       (shade-atomic-global-void (sm86-atomic-op) (reg gpr ra) (reg gpr (min 255 (+ ra 1))) (wrap 32 (sext 24 offset)) (reg gpr data)))
                   (sass128-global-atomic (sass128-atom-global-addr e (if (= b91 1) ur 63) e) nil nil))))
       (,def-mac atoms (:doc "ATOMS: shared memory atomic")
         (sass128-shared-atomic (sass128-atom-stack-addr b91 ur) ,is-sm89))
       (,def-mac atoms-nou (:doc "ATOMS.NOU: shared memory atomic without uniform form")
         (sass128-shared-atomic (sass128-atom-stack-addr b91 ur) ,is-sm89))
       (,def-mac atoms-popc-inc (:doc "ATOMS.POPC.INC: shared memory warp population count increment")
         (let* ((idx (ash (sass128-atom-stack-addr nil 63) -2))
                (old (shared-word idx)))
           (setf (shared-word idx) (wrap 32 (+ old 1))))))))

(defmacro define-sass128-ldst-for-model ()
  `(define-sass128-ldst ,(%sass128-sym (nvsass-sem-isa))))

(define-sass128-ldst-for-model)
