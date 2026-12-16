;;;; relocate.lisp - the dynamic relocations of every module, and their symbols bound across modules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What Horizon's rtld does before a program's code runs, for each module
;;;; in load order: its RELA and REL tables (DT_RELA, DT_REL), its RELR table
;;;; (DT_RELR) and its jump slots (DT_JMPREL, RELA or REL as DT_PLTREL says).
;;;; [ELF] and [AAELF64] (ELF for the Arm 64-bit Architecture, 5.7.12
;;;; "Dynamic relocations"):
;;;;
;;;;   R_AARCH64_RELATIVE      1027  B + A
;;;;   R_AARCH64_ABS64          257  S + A
;;;;   R_AARCH64_GLOB_DAT      1025  S + A
;;;;   R_AARCH64_JUMP_SLOT     1026  S + A
;;;;   R_AARCH64_TLS_DTPMOD64  1028  module index (1-based)
;;;;   R_AARCH64_TLS_DTPREL64  1029  S_tls + A
;;;;   R_AARCH64_TLS_TPREL64   1030  T_m + S_tls + A
;;;;
;;;; B the module's base, A the addend (REL: the word at the place), S the
;;;; symbol's address, S_tls its offset inside its module's TLS block, T_m its
;;;; module's static TLS offset from TP (from *MOD-TLS-OFF*, default +TCB-SIZE+).
;;;; A symbol is looked up by name in every module in load
;;;; order, the first that defines it as global or weak (st_shndx not 0,
;;;; binding 1 or 2) wins; one no module defines is 0 and counted in
;;;; *REL-UNRESOLVED* (the HLE will bind the SDK's to its own functions). A
;;;; RELR entry ([ELF] gABI, DT_RELR): an even word is the offset of a word to
;;;; relocate by B, and the bitmaps after it cover the 63 words that follow
;;;; it, bit i the word i words on. The loader does not call this: on the
;;;; console the program relocates itself (program.lisp). It is for a linker
;;;; that runs in place of rtld, as ScarletNX's own_linker ([SCARLETNX] linker.c),
;;;; and horizon_load checks it against the test rtld (tests/os/horizon/rtld.s).

(in-package :os.horizon)

(defconstant +r-abs64+ 257)
(defconstant +r-abs32+ 258)
(defconstant +r-glob-dat+ 1025)
(defconstant +r-jump-slot+ 1026)
(defconstant +r-relative+ 1027)
(defconstant +r-tls-dtpmod64+ 1028)
(defconstant +r-tls-dtprel64+ 1029)
(defconstant +r-tls-tprel64+ 1030)
(defconstant +tcb-size+ #x10)
(defconstant +shn-common+ #xFFF2)
(defconstant +stt-file+ 4)
(defconstant +stt-func+ 2)
(defconstant +stb-weak+ 2)

(declaim (type u32 *rel-relative* *rel-abs* *rel-glob* *rel-jump* *rel-relr* *rel-tls* *rel-unresolved* *rel-unknown*))
(defparameter *rel-relative* 0)
(defparameter *rel-abs* 0)
(defparameter *rel-glob* 0)
(defparameter *rel-jump* 0)
(defparameter *rel-relr* 0)
(defparameter *rel-tls* 0)
(defparameter *rel-unresolved* 0)
(defparameter *rel-unknown* 0)

(defmacro def-tls-offsets ()
  `(progn
     (declaim (type (simple-array u64 (,+max-modules+)) *mod-tls-off*))
     (defparameter *mod-tls-off* (make-array ,+max-modules+ :element-type 'u64 :initial-element +tcb-size+))))
(def-tls-offsets)

(defun tls-offsets-reset ()
  "reset all modules' static TLS offsets to the AArch64 Variant I TCB size"
  (dotimes (m +max-modules+) (setf (aref *mod-tls-off* m) +tcb-size+))
  nil)

(defun str= (a b)
  "T when the NUL-terminated strings at A and B (wide) are equal"
  (declare (type u64 a b))
  (let ((i 0))
    (declare (type u64 i))
    (loop
      (let ((x (wr8 (+ a i))))
        (when (/= x (wr8 (+ b i))) (return nil))
        (when (= x 0) (return t))
        (setq i (+ i 1))))))

(defconstant +sym-buckets+ 65536)
(defconstant +sym-bucket-mask+ #xFFFF)
(defconstant +sym-index-max+ 131072)

(defmacro def-sym-index ()
  `(progn
     (declaim (type (simple-array u32 (,+sym-buckets+)) *sym-head* *sym-local-head*)
              (type (simple-array u8 (,+sym-index-max+)) *sym-entry-mod*)
              (type (simple-array u32 (,+sym-index-max+)) *sym-entry-hash* *sym-entry-next* *sym-local-next*)
              (type (simple-array u64 (,+sym-index-max+)) *sym-entry-name* *sym-entry-addr*)
              (type (simple-array u64 (,+max-modules+))
                    *sym-snap-base* *sym-snap-symtab* *sym-snap-strtab* *sym-snap-nsyms*)
              (type u64 *sym-index-gen*)
              (type u32 *sym-index-nmods* *sym-index-count*)
              (type u8 *sym-index-built* *sym-index-overflow* *sym-index-overflow-noted*))
     (defparameter *sym-head* (make-array ,+sym-buckets+ :element-type 'u32 :initial-element 0))
     (defparameter *sym-local-head* (make-array ,+sym-buckets+ :element-type 'u32 :initial-element 0))
     (defparameter *sym-entry-mod* (make-array ,+sym-index-max+ :element-type 'u8 :initial-element 0))
     (defparameter *sym-entry-hash* (make-array ,+sym-index-max+ :element-type 'u32 :initial-element 0))
     (defparameter *sym-entry-next* (make-array ,+sym-index-max+ :element-type 'u32 :initial-element 0))
     (defparameter *sym-local-next* (make-array ,+sym-index-max+ :element-type 'u32 :initial-element 0))
     (defparameter *sym-entry-name* (make-array ,+sym-index-max+ :element-type 'u64 :initial-element 0))
     (defparameter *sym-entry-addr* (make-array ,+sym-index-max+ :element-type 'u64 :initial-element 0))
     (defparameter *sym-snap-base* (make-array ,+max-modules+ :element-type 'u64 :initial-element 0))
     (defparameter *sym-snap-symtab* (make-array ,+max-modules+ :element-type 'u64 :initial-element 0))
     (defparameter *sym-snap-strtab* (make-array ,+max-modules+ :element-type 'u64 :initial-element 0))
     (defparameter *sym-snap-nsyms* (make-array ,+max-modules+ :element-type 'u64 :initial-element 0))))
(def-sym-index)
(defparameter *sym-index-gen* #xFFFFFFFFFFFFFFFF)
(defparameter *sym-index-nmods* 0)
(defparameter *sym-index-count* 0)
(defparameter *sym-index-built* 0)
(defparameter *sym-index-overflow* 0)
(defparameter *sym-index-overflow-noted* 0)

(defun sym-name-hash (a)
  "32-bit FNV-1a hash of the NUL-terminated string at wide address A"
  (declare (type u64 a))
  (let ((h #x811C9DC5) (i 0))
    (declare (type u32 h) (type u64 i))
    (loop
      (let ((b (wr8 (+ a i))))
        (declare (type u8 b))
        (when (= b 0) (return h))
        (setq h (wrap 32 (* (logxor h b) #x01000193))
              i (+ i 1))))))

(defun sym-local-bucket (h m)
  (declare (type u32 h m))
  (logand (logxor h (wrap 32 (* m #x9E3779B1))) +sym-bucket-mask+))

(defun sym-index-valid-p ()
  "T when the symbol hash index matches the currently loaded modules"
  (when (or (= *sym-index-built* 0)
            (/= *sym-index-gen* *mod-gen*)
            (/= *sym-index-nmods* *mod-count*))
    (return-from sym-index-valid-p nil))
  (dotimes (m *mod-count* t)
    (when (or (/= (aref *sym-snap-base* m) (aref *mod-base* m))
              (/= (aref *sym-snap-symtab* m) (aref *mod-symtab* m))
              (/= (aref *sym-snap-strtab* m) (aref *mod-strtab* m))
              (/= (aref *sym-snap-nsyms* m) (aref *mod-nsyms* m)))
      (return-from sym-index-valid-p nil))))

(defun sym-index-build ()
  "Build global and per-module hash indices over all loaded modules' defined symbols"
  (when (/= *sym-index-built* 0)
    (dotimes (b +sym-buckets+)
      (setf (aref *sym-head* b) 0
            (aref *sym-local-head* b) 0)))
  (setq *sym-index-count* 0
        *sym-index-overflow* 0
        *sym-index-gen* *mod-gen*
        *sym-index-nmods* *mod-count*
        *sym-index-built* 1)
  (dotimes (m *mod-count*)
    (setf (aref *sym-snap-base* m) (aref *mod-base* m)
          (aref *sym-snap-symtab* m) (aref *mod-symtab* m)
          (aref *sym-snap-strtab* m) (aref *mod-strtab* m)
          (aref *sym-snap-nsyms* m) (aref *mod-nsyms* m)))
  (let ((total 0))
    (declare (type u64 total))
    ;; Insert modules and symbols in reverse order so bucket chains preserve first-match load/symtab order
    (dotimes (km *mod-count*)
      (let* ((m (- *mod-count* 1 km))
             (base (aref *mod-base* m))
             (symtab (aref *mod-symtab* m))
             (strtab (aref *mod-strtab* m))
             (nsyms (aref *mod-nsyms* m)))
        (declare (type u32 m) (type u64 base symtab strtab nsyms))
        (dotimes (ki nsyms)
          (let* ((i (- nsyms 1 ki))
                 (s (+ base symtab (* i +sym-size+)))
                 (info (wr8 (+ s 4)))
                 (bind (ash info -4))
                 (stype (logand info #xF))
                 (shndx (ash (wr32 (+ s 4)) -16))
                 (nidx (wr32 s)))
            (when (and (/= nidx 0) (/= shndx 0) (/= shndx +shn-common+) (/= stype +stt-file+))
              (incf total)
              (if (>= *sym-index-count* +sym-index-max+)
                  (setq *sym-index-overflow* 1)
                  (let* ((e *sym-index-count*)
                         (ep1 (+ e 1))
                         (name-addr (+ base strtab nidx))
                         (h (sym-name-hash name-addr))
                         (lb (sym-local-bucket h m)))
                    (declare (type u32 e ep1 h lb) (type u64 name-addr))
                    (setq *sym-index-count* ep1)
                    (setf (aref *sym-entry-mod* e) m
                          (aref *sym-entry-name* e) name-addr
                          (aref *sym-entry-addr* e) (wrap 64 (+ base (wr64 (+ s 8))))
                          (aref *sym-entry-hash* e) h
                          (aref *sym-local-next* e) (aref *sym-local-head* lb)
                          (aref *sym-local-head* lb) ep1)
                    (if (and (or (= bind 1) (= bind 2)) (/= (wr8 name-addr) 0))
                        (let ((gb (logand h +sym-bucket-mask+)))
                          (declare (type u32 gb))
                          (setf (aref *sym-entry-next* e) (aref *sym-head* gb)
                                (aref *sym-head* gb) ep1))
                        (setf (aref *sym-entry-next* e) 0)))))))))
    (when (and (/= *sym-index-overflow* 0) (= *sym-index-overflow-noted* 0))
      (setq *sym-index-overflow-noted* 1)
      (say 0 "relocate: symbol index overflow (" (udec total) " symbols > " (udec +sym-index-max+) "); falling back to linear scan")))
  nil)

(defun sym-index-ensure ()
  (unless (sym-index-valid-p)
    (sym-index-build))
  nil)

(defun symbol-find-in-linear (m name)
  (declare (type u32 m) (type u64 name))
  (let ((base (aref *mod-base* m)) (found 0) (done 0))
    (declare (type u64 found) (type u8 done))
    (dotimes (i (aref *mod-nsyms* m))
      (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
             (info (wr8 (+ s 4)))
             (stype (logand info #xF))
             (shndx (ash (wr32 (+ s 4)) -16))
             (nidx (wr32 s)))
        (when (and (= done 0) (/= nidx 0) (/= shndx 0) (/= shndx +shn-common+) (/= stype +stt-file+)
                   (str= (+ base (aref *mod-strtab* m) nidx) name))
          (setq found (+ base (wr64 (+ s 8))) done 1))))
    found))

(defun symbol-find-in (m name)
  "the address of the defined symbol named by string NAME (wide) in module M, or 0"
  (declare (type u32 m) (type u64 name))
  (when (= (aref *mod-nsyms* m) 0) (return-from symbol-find-in 0))
  (sym-index-ensure)
  (when (or (>= m *mod-count*) (/= *sym-index-overflow* 0))
    (return-from symbol-find-in (symbol-find-in-linear m name)))
  (let* ((h (sym-name-hash name))
         (cur (aref *sym-local-head* (sym-local-bucket h m))))
    (declare (type u32 h cur))
    (loop while (/= cur 0) do
      (let ((e (- cur 1)))
        (declare (type u32 e))
        (when (and (= (aref *sym-entry-mod* e) m)
                   (= (aref *sym-entry-hash* e) h)
                   (str= (aref *sym-entry-name* e) name))
          (return-from symbol-find-in (aref *sym-entry-addr* e)))
        (setq cur (aref *sym-local-next* e))))
    0))

(defun symbol-find-linear (name)
  (declare (type u64 name))
  (let ((found 0) (done 0))
    (declare (type u64 found) (type u8 done))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m)))
        (dotimes (i (aref *mod-nsyms* m))
          (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
                 (info (wr8 (+ s 4)))
                 (bind (ash info -4))
                 (stype (logand info #xF))
                 (shndx (ash (wr32 (+ s 4)) -16))
                 (nidx (wr32 s)))
            (when (and (= done 0) (/= nidx 0) (/= shndx 0) (/= shndx +shn-common+) (/= stype +stt-file+)
                       (or (= bind 1) (= bind 2))
                       (/= (wr8 (+ base (aref *mod-strtab* m) nidx)) 0)
                       (str= (+ base (aref *mod-strtab* m) nidx) name))
              (setq found (+ base (wr64 (+ s 8))) done 1))))))
    found))

(defun symbol-find (name)
  "the address of the global or weak symbol named by the string at NAME
   (wide), defined in the first module that has it -> the address, or 0"
  (declare (type u64 name))
  (when (or (= *mod-count* 0) (= (wr8 name) 0)) (return-from symbol-find 0))
  (sym-index-ensure)
  (when (/= *sym-index-overflow* 0)
    (return-from symbol-find (symbol-find-linear name)))
  (let* ((h (sym-name-hash name))
         (cur (aref *sym-head* (logand h +sym-bucket-mask+))))
    (declare (type u32 h cur))
    (loop while (/= cur 0) do
      (let ((e (- cur 1)))
        (declare (type u32 e))
        (when (and (= (aref *sym-entry-hash* e) h)
                   (str= (aref *sym-entry-name* e) name))
          (return-from symbol-find (aref *sym-entry-addr* e)))
        (setq cur (aref *sym-entry-next* e))))
    0))

(defun symbol-find-mod-linear (name)
  "linear scan fallback returning (values mod-idx sym-val found-flag) for NAME"
  (declare (type u64 name))
  (let ((found-m 0) (found-v 0) (done 0))
    (declare (type u32 found-m) (type u64 found-v) (type u8 done))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m)))
        (dotimes (i (aref *mod-nsyms* m))
          (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
                 (info (wr8 (+ s 4)))
                 (bind (ash info -4))
                 (stype (logand info #xF))
                 (shndx (ash (wr32 (+ s 4)) -16))
                 (nidx (wr32 s)))
            (when (and (= done 0) (/= nidx 0) (/= shndx 0) (/= shndx +shn-common+) (/= stype +stt-file+)
                       (or (= bind 1) (= bind 2))
                       (/= (wr8 (+ base (aref *mod-strtab* m) nidx)) 0)
                       (str= (+ base (aref *mod-strtab* m) nidx) name))
              (setq found-m m found-v (wr64 (+ s 8)) done 1))))))
    (values found-m found-v done)))

(defun symbol-find-mod (name)
  "global/weak lookup for wide string NAME -> (values mod-idx sym-val found-flag)"
  (declare (type u64 name))
  (when (or (= *mod-count* 0) (= (wr8 name) 0))
    (return-from symbol-find-mod (values 0 0 0)))
  (sym-index-ensure)
  (when (/= *sym-index-overflow* 0)
    (return-from symbol-find-mod (symbol-find-mod-linear name)))
  (let* ((h (sym-name-hash name))
         (cur (aref *sym-head* (logand h +sym-bucket-mask+))))
    (declare (type u32 h cur))
    (loop while (/= cur 0) do
      (let ((e (- cur 1)))
        (declare (type u32 e))
        (when (and (= (aref *sym-entry-hash* e) h)
                   (str= (aref *sym-entry-name* e) name))
          (let ((dm (aref *sym-entry-mod* e)))
            (declare (type u32 dm))
            (return-from symbol-find-mod
              (values dm (wrap 64 (- (aref *sym-entry-addr* e) (aref *mod-base* dm))) 1))))
        (setq cur (aref *sym-entry-next* e))))
    (values 0 0 0)))

(defun symbol-find-after-linear (m0 name)
  (declare (type (signed-byte 32) m0) (type u64 name))
  (let ((found 0) (done 0))
    (declare (type u64 found) (type u8 done))
    (loop for m from (+ m0 1) below *mod-count* do
      (let ((base (aref *mod-base* m)))
        (when (/= base 0)
          (dotimes (i (aref *mod-nsyms* m))
            (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
                   (info (wr8 (+ s 4)))
                   (bind (ash info -4))
                   (stype (logand info #xF))
                   (shndx (ash (wr32 (+ s 4)) -16))
                   (nidx (wr32 s)))
              (when (and (= done 0) (/= nidx 0) (/= shndx 0) (/= shndx +shn-common+) (/= stype +stt-file+)
                         (or (= bind 1) (= bind 2))
                         (/= (wr8 (+ base (aref *mod-strtab* m) nidx)) 0)
                         (str= (+ base (aref *mod-strtab* m) nidx) name))
                (setq found (wrap 64 (+ base (wr64 (+ s 8)))) done 1)))))))
    found))

(defun symbol-find-after (caller-pc name)
  "the address of the global or weak symbol NAME in a module loaded after the one containing CALLER-PC -> address, or 0"
  (declare (type u64 caller-pc name))
  (when (or (= *mod-count* 0) (= (wr8 name) 0)) (return-from symbol-find-after 0))
  (let ((m0 -1))
    (declare (type (signed-byte 32) m0))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m))
            (size (aref *mod-size* m)))
        (declare (type u64 base size))
        (when (and (= m0 -1) (/= base 0) (>= caller-pc base) (< caller-pc (+ base size)))
          (setq m0 m))))
    (when (< m0 0) (return-from symbol-find-after (symbol-find name)))
    (sym-index-ensure)
    (when (/= *sym-index-overflow* 0)
      (return-from symbol-find-after (symbol-find-after-linear m0 name)))
    (let* ((h (sym-name-hash name))
           (cur (aref *sym-head* (logand h +sym-bucket-mask+))))
      (declare (type u32 h cur))
      (loop while (/= cur 0) do
        (let ((e (- cur 1)))
          (declare (type u32 e))
          (when (and (> (aref *sym-entry-mod* e) m0)
                     (= (aref *sym-entry-hash* e) h)
                     (str= (aref *sym-entry-name* e) name))
            (return-from symbol-find-after (aref *sym-entry-addr* e)))
          (setq cur (aref *sym-entry-next* e))))
      0)))

(defun symbol-resolve (m index)
  "resolve module M's symbol INDEX -> (values addr status) where status is 0=found, 1=weak-unresolved, 2=unresolved"
  (declare (type u32 m) (type u64 index))
  (if (or (= index 0) (>= index (aref *mod-nsyms* m)))
      (values 0 2)
      (let* ((base (aref *mod-base* m)) (s (+ base (aref *mod-symtab* m) (* index +sym-size+)))
             (shndx (ash (wr32 (+ s 4)) -16)) (bind (ash (wr8 (+ s 4)) -4))
             (other (logand (wr8 (+ s 5)) 3)))
        (cond ((and (/= shndx 0) (= bind 0))
               (values (+ base (wr64 (+ s 8))) 0))        ; a local symbol: its own
              ((/= other 0)
               (let ((a (symbol-find-in m (+ base (aref *mod-strtab* m) (wr32 s)))))
                 (cond ((/= a 0) (values a 0))
                       ((= bind +stb-weak+) (values 0 1))
                       (t (setq *rel-unresolved* (+ *rel-unresolved* 1))
                          (values 0 2)))))
              (t
               (let ((a (symbol-find (+ base (aref *mod-strtab* m) (wr32 s)))))
                 (cond ((/= a 0) (values a 0))
                       ((= bind +stb-weak+) (values 0 1))
                       (t (setq *rel-unresolved* (+ *rel-unresolved* 1))
                          (values 0 2)))))))))

(defun symbol-value-of (m index)
  "S of module M's symbol INDEX: its definition in some module, or 0"
  (declare (type u32 m) (type u64 index))
  (multiple-value-bind (a status) (symbol-resolve m index)
    (declare (ignore status))
    a))

(defun relocate-symbol (m offset type sym addend)
  "apply one symbol relocation (ABS64, ABS32, GLOB_DAT, JUMP_SLOT) of module M at OFFSET"
  (declare (type u32 m) (type u64 offset type sym addend))
  (let ((base (aref *mod-base* m)))
    (multiple-value-bind (addr status) (symbol-resolve m sym)
      (declare (type u64 addr) (type (unsigned-byte 8) status))
      (cond ((<= status 1)
             ;; Found (status 0) -> addr + addend; unresolved weak (status 1) -> addend
             (if (= type +r-abs32+)
                 (ww32 (+ base offset) (wrap 32 (+ addr addend)))
                 (ww64 (+ base offset) (wrap 64 (+ addr addend)))))
            ;; derived from ScarletNX relocate.c (link_one) —
            ;; unresolved non-weak JUMP_SLOT keeps base + lazy PLT0 stub; ABS64/ABS32/GLOB_DAT stay untouched
            ((= type +r-jump-slot+)
             (ww64 (+ base offset) (wrap 64 (+ base (wr64 (+ base offset))))))))
    (cond ((or (= type +r-abs64+) (= type +r-abs32+)) (setq *rel-abs* (+ *rel-abs* 1)))
          ((= type +r-glob-dat+) (setq *rel-glob* (+ *rel-glob* 1)))
          ((= type +r-jump-slot+) (setq *rel-jump* (+ *rel-jump* 1)))))
  nil)

(defun symbol-resolve-tls (m index)
  "resolve module M's TLS symbol INDEX -> (values def-m sym-val status) where status is 0=found, 1=weak-unresolved, 2=unresolved"
  (declare (type u32 m) (type u64 index))
  (cond ((= index 0) (values m 0 0))
        ((>= index (aref *mod-nsyms* m)) (values m 0 2))
        (t
         (let* ((base (aref *mod-base* m))
                (s (+ base (aref *mod-symtab* m) (* index +sym-size+)))
                (shndx (ash (wr32 (+ s 4)) -16))
                (bind (ash (wr8 (+ s 4)) -4))
                (other (logand (wr8 (+ s 5)) 3)))
           (cond ((and (/= shndx 0) (= bind 0))
                  (values m (wr64 (+ s 8)) 0))
                 ((/= other 0)
                  (let ((a (symbol-find-in m (+ base (aref *mod-strtab* m) (wr32 s)))))
                    (cond ((/= a 0) (values m (wrap 64 (- a base)) 0))
                          ((= bind +stb-weak+) (values m 0 1))
                          (t (setq *rel-unresolved* (+ *rel-unresolved* 1))
                             (values m 0 2)))))
                 (t
                  (multiple-value-bind (dm val ok)
                      (symbol-find-mod (+ base (aref *mod-strtab* m) (wr32 s)))
                    (declare (type u32 dm) (type u64 val) (type u8 ok))
                    (cond ((/= ok 0) (values dm val 0))
                          ((= bind +stb-weak+) (values m 0 1))
                          (t (setq *rel-unresolved* (+ *rel-unresolved* 1))
                             (values m 0 2))))))))))

(defun relocate-tls (m offset type sym addend)
  "apply AArch64 TLS relocation TYPE (DTPMOD64, DTPREL64, TPREL64) of module M at OFFSET"
  (declare (type u32 m) (type u64 offset type sym addend))
  (let ((base (aref *mod-base* m)))
    (multiple-value-bind (def-m val status) (symbol-resolve-tls m sym)
      (declare (type u32 def-m) (type u64 val) (type (unsigned-byte 8) status))
      (when (<= status 1)
        (cond ((= type +r-tls-dtpmod64+)
               (ww64 (+ base offset) (wrap 64 (+ def-m 1))))
              ((= type +r-tls-dtprel64+)
               (ww64 (+ base offset) (wrap 64 (+ val addend))))
              ((= type +r-tls-tprel64+)
               (ww64 (+ base offset) (wrap 64 (+ (aref *mod-tls-off* def-m) val addend))))))))
  (setq *rel-tls* (+ *rel-tls* 1))
  nil)

(defun relocate-one (m offset type sym addend)
  "apply one relocation of module M at OFFSET"
  (declare (type u32 m) (type u64 offset type sym addend))
  (let ((base (aref *mod-base* m)))
    (when (< (+ offset 8) (+ (aref *mod-size* m) 1))
      (cond ((= type +r-relative+)
             (ww64 (+ base offset) (wrap 64 (+ base addend)))
             (setq *rel-relative* (+ *rel-relative* 1)))
            ((or (= type +r-abs64+) (= type +r-abs32+) (= type +r-glob-dat+) (= type +r-jump-slot+))
             (relocate-symbol m offset type sym addend))
            ((or (= type +r-tls-dtpmod64+) (= type +r-tls-dtprel64+) (= type +r-tls-tprel64+))
             (relocate-tls m offset type sym addend))
            ((= type 0) nil)
            (t (setq *rel-unknown* (+ *rel-unknown* 1)))))))

(defun relocate-table (m table size rela)
  "module M's relocations at TABLE (SIZE bytes): RELA = 1 for Elf64_Rela (24
   bytes), 0 for Elf64_Rel (16)"
  (declare (type u32 m) (type u64 table size) (type u8 rela))
  (let ((base (aref *mod-base* m)) (entry (if (= rela 1) 24 16)))
    (dotimes (i (floor size entry))
      (let* ((r (+ base table (* i entry)))
             (offset (wr64 r)) (info (wr64 (+ r 8))))
        (relocate-one m offset (ldb (byte 32 0) info) (ash info -32)
                      (if (= rela 1) (wr64 (+ r 16)) (wr64 (+ base offset))))))))

(defun relocate-relr (m)
  (declare (type u32 m))
  (let ((base (aref *mod-base* m)) (mod-size (aref *mod-size* m)) (where 0))
    (declare (type u64 mod-size where))
    (dotimes (i (floor (aref *mod-relrsz* m) 8))
      (let ((e (wr64 (+ base (aref *mod-relr* m) (* 8 i)))))
        (if (= (logand e 1) 0)
            (progn
              (when (< (+ e 8) (+ mod-size 1))
                (ww64 (+ base e) (wrap 64 (+ base (wr64 (+ base e)))))
                (setq *rel-relr* (+ *rel-relr* 1)))
              (setq where (+ e 8)))
            (progn
              (dotimes (k 63)
                (when (logbitp (+ k 1) e)
                  (let ((off (+ where (* 8 k))))
                    (declare (type u64 off))
                    (when (< (+ off 8) (+ mod-size 1))
                      (ww64 (+ base off) (wrap 64 (+ base (wr64 (+ base off)))))
                      (setq *rel-relr* (+ *rel-relr* 1))))))
              (setq where (+ where (* 63 8)))))))))

(defun relocate-reset ()
  "no relocation counted"
  (setq *rel-relative* 0 *rel-abs* 0 *rel-glob* 0 *rel-jump* 0 *rel-relr* 0 *rel-tls* 0
        *rel-unresolved* 0 *rel-unknown* 0)
  nil)

(defun relocate-module (m)
  "apply module M's relocations"
  (declare (type u32 m))
  (when (/= (aref *mod-relasz* m) 0) (relocate-table m (aref *mod-rela* m) (aref *mod-relasz* m) 1))
  (when (/= (aref *mod-relsz* m) 0) (relocate-table m (aref *mod-rel* m) (aref *mod-relsz* m) 0))
  (when (/= (aref *mod-relrsz* m) 0) (relocate-relr m))
  (when (/= (aref *mod-pltrelsz* m) 0)
    (relocate-table m (aref *mod-jmprel* m) (aref *mod-pltrelsz* m)
                    (if (= (aref *mod-pltrel* m) dt-rel) 0 1))))

(defun relocate-all ()
  "apply every module's relocations, in load order"
  (relocate-reset)
  (dotimes (m *mod-count*)
    (relocate-module m)))

;;; ---- the trace of the imports (*HORIZON-TRACE*, --log 4) --------------------------------------
;;;
;;; The program's rtld binds the imports, not the loader (program.lisp). The
;;; trace names the imports that it can find wrong, from the modules'
;;; relocation tables (RELA, REL, the jump slots) and symbol tables:
;;;
;;;   * at the boot (IMPORT-TRACE 0): each symbol relocation (ABS64,
;;;     GLOB_DAT, JUMP_SLOT) whose symbol is undefined in its module and
;;;     defined global or weak in no module (SYMBOL-FIND): rtld cannot bind
;;;     it. "weak" when the import is weak, which rtld binds to 0.
;;;   * at an exception at address 0 (IMPORT-TRACE 1): each symbol
;;;     relocation whose word holds 0 at that time.
;;;
;;; Each line gives the module, the symbol's name and the address of the
;;; word (the slot). The trace only reads guest memory.

(defun say-module-at (a)
  "write \" (MODULE+0xOFFSET)\" of address A, or \" (no module)\""
  (declare (type u64 a))
  (let ((m *mod-count*))
    (declare (type u32 m))
    (dotimes (i *mod-count*)
      (when (and (= m *mod-count*) (>= a (aref *mod-base* i)) (< (- a (aref *mod-base* i)) (aref *mod-size* i)))
        (setq m i)))
    (if (= m *mod-count*)
        (host-write-string " (no module)")
        (progn (host-write-string " (")
               (host-write-bytes (aref *mod-name* m) (aref *mod-namelen* m))
               (host-write-string "+0x")
               (host-write-hex (- a (aref *mod-base* m)) 1)
               (host-write-string ")"))))
  nil)

(defun say-wide-name (a)
  "write the NUL-terminated name at wide A, 128 bytes at most (staged, then written)"
  (declare (type u64 a))
  (let ((top *stage-top*) (n 0))
    (declare (type u64 top n))
    (loop while (and (< n 128) (/= (wr8 (+ a n)) 0)) do (setq n (+ n 1)))
    (let ((buf (stage-alloc (wrap 32 (max n 1)))))
      (declare (type u64 buf))
      (when (/= buf 0)
        (dotimes (i n) (mem-write 8 (+ buf i) (wr8 (+ a i))))
        (host-write-bytes buf (wrap 32 n))))
    (setq *stage-top* top))
  nil)

(defun say-symbol-at (a)
  "write \"MODULE NAME +0xOFFSET size 0xSIZE\" of the function symbol of the largest value that holds A
   (STT_FUNC, shndx and nidx /= 0, size > 0, base+value <= A < base+value+size), or \"none\""
  (declare (type u64 a))
  (let ((bm *mod-count*) (bn 0) (bv 0) (bs 0) (bo 0))
    (declare (type u32 bm bn) (type u64 bv bs bo))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m)))
        (declare (type u64 base))
        (dotimes (i (aref *mod-nsyms* m))
          (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
                 (stype (logand (wr8 (+ s 4)) #xF))
                 (shndx (ash (wr32 (+ s 4)) -16))
                 (nidx (wr32 s))
                 (value (wr64 (+ s 8)))
                 (size (wr64 (+ s 16)))
                 (start (+ base value)))
            (declare (type u64 s stype shndx nidx value size start))
            (when (and (= stype +stt-func+) (/= shndx 0) (/= nidx 0) (> size 0)
                       (<= start a) (< a (+ start size))
                       (or (= bm *mod-count*) (> value bv)))
              (setq bm m bn nidx bv value bs size bo (- a start)))))))
    (if (= bm *mod-count*)
        (host-write-string "none")
        (progn
          (host-write-bytes (aref *mod-name* bm) (aref *mod-namelen* bm))
          (host-write-string " ")
          (say-wide-name (+ (aref *mod-base* bm) (aref *mod-strtab* bm) bn))
          (host-write-string " +0x")
          (host-write-hex bo 1)
          (host-write-string " size 0x")
          (host-write-hex bs 1)))
    nil))

(defun say-words-around (a)
  "write the 9 words around A (A-16 to A+16), one to a line: \"nx: [trace] word ADDR WORD\", ADDR 10 digits,
   WORD 8 (the wide reads never fault: a page that is not there reads zero)"
  (declare (type u64 a))
  (let ((p (wrap 64 (- a 16))))
    (declare (type u64 p))
    (dotimes (i 9)
      (host-write-string "nx: [trace] word ")
      (host-write-hex p 10)
      (host-write-string " ")
      (host-write-hex (wr32 p) 8)
      (host-newline)
      (setq p (wrap 64 (+ p 4)))))
  nil)

(defun import-trace-table (m table size rela zero)
  "the lines of module M's relocations at TABLE (SIZE bytes, RELA 1 for Elf64_Rela) for IMPORT-TRACE"
  (declare (type u32 m) (type u64 table size) (type u8 rela zero))
  (let ((base (aref *mod-base* m)) (entry (if (= rela 1) 24 16)))
    (declare (type u64 base entry))
    (dotimes (i (floor size entry))
      (let* ((r (+ base table (* i entry))) (offset (wr64 r)) (info (wr64 (+ r 8)))
             (type (ldb (byte 32 0) info)) (index (ash info -32)))
        (declare (type u64 r offset info type index))
        (when (and (/= index 0) (or (= type +r-abs64+) (= type +r-glob-dat+) (= type +r-jump-slot+)))
          (let* ((s (+ base (aref *mod-symtab* m) (* index +sym-size+)))
                 (name (+ base (aref *mod-strtab* m) (wr32 s)))
                 (shndx (ash (wr32 (+ s 4)) -16)) (bind (ash (wr8 (+ s 4)) -4)))
            (declare (type u64 s name shndx bind))
            (when (if (= zero 1)
                      (= (wr64 (+ base offset)) 0)
                      (and (= shndx 0) (= (symbol-find name) 0)))
              (host-write-string (if (= zero 1) "nx: [trace] import 0: " "nx: [trace] import unbound: "))
              (host-write-bytes (aref *mod-name* m) (aref *mod-namelen* m))
              (host-write-string ", ")
              (say-wide-name name)
              (host-write-string ", slot ")
              (host-write-hex (+ base offset) 10)
              (when (= bind 2) (host-write-string ", weak"))
              (host-newline)))))))
  nil)

(defun import-trace (zero)
  "a line for each import that no module defines (ZERO 0), or whose slot holds 0 (ZERO 1)"
  (declare (type u8 zero))
  (dotimes (m *mod-count*)
    (when (/= (aref *mod-relasz* m) 0) (import-trace-table m (aref *mod-rela* m) (aref *mod-relasz* m) 1 zero))
    (when (/= (aref *mod-relsz* m) 0) (import-trace-table m (aref *mod-rel* m) (aref *mod-relsz* m) 0 zero))
    (when (/= (aref *mod-pltrelsz* m) 0)
      (import-trace-table m (aref *mod-jmprel* m) (aref *mod-pltrelsz* m)
                          (if (= (aref *mod-pltrel* m) dt-rel) 0 1) zero)))
  nil)
