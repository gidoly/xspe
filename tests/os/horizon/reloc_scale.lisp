;;;; reloc_scale.lisp - Horizon symbol lookup parity, cache invalidation, and linear relocation scaling.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon)

(defvar *rs-fails* 0)
(defvar *rs-qptr* #x600000)

(defun rs-check (label got expected)
  (unless (= got expected)
    (incf *rs-fails*)
    (format t "FAIL ~A: got ~X want ~X~%" label got expected)))

(defun rs-put-str (ea s)
  (dotimes (k (length s))
    (ww8 (+ ea k) (char-code (char s k))))
  (ww8 (+ ea (length s)) 0)
  (+ (length s) 1))

(defun rs-put-cstr (s)
  (let ((p *rs-qptr*))
    (incf *rs-qptr* (rs-put-str p s))
    p))

(defun rs-put-sym (sym-base idx name-off info other shndx val)
  (let ((ent (+ sym-base (* idx 24))))
    (ww32 ent name-off)
    (ww8 (+ ent 4) info)
    (ww8 (+ ent 5) other)
    (ww16 (+ ent 6) shndx)
    (ww64 (+ ent 8) val)))

(defun rs-check-parity (label name-s nmods)
  (let* ((p (rs-put-cstr name-s))
         (g-idx (symbol-find p))
         (g-lin (symbol-find-linear p)))
    (rs-check (concatenate 'string label "/global") g-idx g-lin)
    (dotimes (m nmods)
      (rs-check (format nil "~A/mod~D" label m)
                (symbol-find-in m p)
                (symbol-find-in-linear m p)))
    g-idx))

;;; 1. Precedence, visibility/binding/section edge cases, and invalidation
(stage-reset)
(module-reset)
(let* ((n0 (stage-alloc 8))
       (n1 (stage-alloc 8)))
  (put-literal n0 "mod0")
  (put-literal n1 "mod1")
  (let* ((m0 (module-add +mod-nso+ n0 4 #x200000 0))
         (m1 (module-add +mod-nso+ n1 4 #x400000 0))
         (b0 (aref *mod-base* m0))
         (b1 (aref *mod-base* m1))
         (st0 (+ b0 #x10000))
         (sy0 (+ b0 #x40000))
         (st1 (+ b1 #x10000))
         (sy1 (+ b1 #x40000))
         (o0 1)
         (o1 1))
    (ww8 st0 0)
    (ww8 st1 0)
    ;; Module 0: duplicate global, hidden, local, undef, common, file
    (let ((d0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_dup"))
      (rs-put-sym sy0 1 d0 #x12 0 1 #x1110))
    (let ((h0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_vis"))
      (rs-put-sym sy0 2 h0 #x12 2 1 #x1200))
    (let ((l0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_loc"))
      (rs-put-sym sy0 3 l0 #x02 0 1 #x1300))
    (let ((u0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_undef"))
      (rs-put-sym sy0 4 u0 #x12 0 0 0))
    (let ((c0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_common"))
      (rs-put-sym sy0 5 c0 #x11 0 #xFFF2 #x1500))
    (let ((f0 o0)) (incf o0 (rs-put-str (+ st0 o0) "sym_file"))
      (rs-put-sym sy0 6 f0 #x04 0 #xFFF1 #x1600))
    (setf (aref *mod-strtab* m0) #x10000
          (aref *mod-strsz* m0) o0
          (aref *mod-symtab* m0) #x40000
          (aref *mod-nsyms* m0) 7)
    ;; Module 1: global fallbacks
    (let ((d1 o1)) (incf o1 (rs-put-str (+ st1 o1) "sym_dup"))
      (rs-put-sym sy1 1 d1 #x12 0 1 #x2220))
    (let ((h1 o1)) (incf o1 (rs-put-str (+ st1 o1) "sym_vis"))
      (rs-put-sym sy1 2 h1 #x12 0 1 #x2200))
    (let ((l1 o1)) (incf o1 (rs-put-str (+ st1 o1) "sym_loc"))
      (rs-put-sym sy1 3 l1 #x12 0 1 #x2300))
    (let ((u1 o1)) (incf o1 (rs-put-str (+ st1 o1) "sym_undef"))
      (rs-put-sym sy1 4 u1 #x12 0 1 #x2400))
    (setf (aref *mod-strtab* m1) #x10000
          (aref *mod-strsz* m1) o1
          (aref *mod-symtab* m1) #x40000
          (aref *mod-nsyms* m1) 5)
    ;; Parity and expected precedence checks
    (rs-check "dup-prec" (rs-check-parity "dup" "sym_dup" 2) (+ b0 #x1110))
    (rs-check-parity "vis" "sym_vis" 2)
    (rs-check-parity "loc" "sym_loc" 2)
    (rs-check "undef-fallback" (rs-check-parity "undef" "sym_undef" 2) (+ b1 #x2400))
    (rs-check-parity "common" "sym_common" 2)
    (rs-check-parity "file" "sym_file" 2)
    (rs-check "missing" (rs-check-parity "missing" "sym_missing" 2) 0)
    ;; In-place *mod-nsyms* growth must invalidate cached symbol index
    (rs-check "pre-late" (rs-check-parity "pre-late" "sym_late" 2) 0)
    (let ((late-off o0))
      (incf o0 (rs-put-str (+ st0 o0) "sym_late"))
      (rs-put-sym sy0 7 late-off #x12 0 1 #x1770)
      (setf (aref *mod-strsz* m0) o0
            (aref *mod-nsyms* m0) 8))
    (rs-check "post-late" (rs-check-parity "post-late" "sym_late" 2) (+ b0 #x1770))
    ;; module-reset at same base must invalidate cached symbol index
    (module-reset)
    (let* ((mr (module-add +mod-nso+ n0 4 #x200000 0))
           (br (aref *mod-base* mr))
           (str (+ br #x10000))
           (syr (+ br #x40000))
           (or0 1))
      (ww8 str 0)
      (incf or0 (rs-put-str (+ str or0) "sym_after_reset"))
      (rs-put-sym syr 1 1 #x12 0 1 #x1880)
      (setf (aref *mod-strtab* mr) #x10000
            (aref *mod-strsz* mr) or0
            (aref *mod-symtab* mr) #x40000
            (aref *mod-nsyms* mr) 2)
      (rs-check "stale-after-reset" (rs-check-parity "stale" "sym_late" 1) 0)
      (rs-check "fresh-after-reset" (rs-check-parity "fresh" "sym_after_reset" 1) (+ br #x1880)))))

;;; 2. Scaled N=2000 relocation correctness & sub-quadratic timing check
(stage-reset)
(module-reset)
(let ((sname (stage-alloc 8)))
  (put-literal sname "scale")
  (let* ((m (module-add +mod-nso+ sname 5 #x200000 0))
       (base (aref *mod-base* m))
       (strtab #x10000)
       (symtab #x40000)
       (rela #x80000)
       (got #x100000)
       (st (+ base strtab))
       (sy (+ base symtab))
       (ra (+ base rela))
       (nsyms 2000)
       (nrelocs 2000)
       (so 1))
  (ww8 st 0)
  (loop for i from 1 to nsyms do
    (let ((nm (format nil "sym_~D" i)))
      (rs-put-sym sy i so #x12 0 1 (+ #x1000 (* i 4)))
      (incf so (rs-put-str (+ st so) nm))))
  (dotimes (r nrelocs)
    (let ((e (+ ra (* r 24)))
          (idx (+ 1 (mod (* r 7919) nsyms))))
      (ww64 e (+ got (* r 8)))
      (ww64 (+ e 8) (logior (ash idx 32) +r-abs64+))
      (ww64 (+ e 16) r)))
  (setf (aref *mod-strtab* m) strtab
        (aref *mod-strsz* m) so
        (aref *mod-symtab* m) symtab
        (aref *mod-nsyms* m) (+ nsyms 1)
        (aref *mod-rela* m) rela
        (aref *mod-relasz* m) (* nrelocs 24))
  (let ((t0 (get-internal-real-time)))
    (relocate-all)
    (let ((dt-ms (floor (- (get-internal-real-time) t0) 1000)))
      (rs-check "rel-abs-count" *rel-abs* nrelocs)
      (rs-check "rel-unresolved" *rel-unresolved* 0)
      (rs-check "rel-unknown" *rel-unknown* 0)
      ;; Spot-check resolved GOT words: base + (#x1000 + idx*4) + addend(=r)
      (dolist (r '(0 1 777 1999))
        (let ((idx (+ 1 (mod (* r 7919) nsyms))))
          (rs-check (format nil "got[~D]" r)
                    (wr64 (+ base got (* r 8)))
                    (+ base #x1000 (* idx 4) r))))
      (rs-check "scale-under-2s" (if (< dt-ms 2000) 1 0) 1)))))

;;; 3. Overflow past +sym-index-max+ (131072): prints one-time note and falls back cleanly
(stage-reset)
(module-reset)
(let ((oname (stage-alloc 8)))
  (put-literal oname "ovf")
  (let* ((m (module-add +mod-nso+ oname 3 #x200000 0))
         (base (aref *mod-base* m))
         (strtab #x10000)
         (symtab #x40000)
         (st (+ base strtab))
         (sy (+ base symtab))
         (n (+ +sym-index-max+ 3)))
    (ww8 st 0)
    (rs-put-str (+ st 1) "a")
    (rs-put-str (+ st 3) "ovf_tail")
    ;; Index 1 ("ovf_tail") is processed last in reverse build order, so it overflows past 131072
    (rs-put-sym sy 1 3 #x12 0 1 #x3330)
    (loop for i from 2 to n do
      (rs-put-sym sy i 1 #x12 0 1 (+ #x4000 i)))
    (setf (aref *mod-strtab* m) strtab
          (aref *mod-strsz* m) 12
          (aref *mod-symtab* m) symtab
          (aref *mod-nsyms* m) (+ n 1))
    (let ((pz (rs-put-cstr "ovf_tail")))
      ;; First lookup builds index, hits overflow, emits the one-time note, falls back to linear
      (rs-check "ovf-global-1" (symbol-find pz) (+ base #x3330))
      (rs-check "ovf-flag" *sym-index-overflow* 1)
      (rs-check "ovf-noted" *sym-index-overflow-noted* 1)
      ;; Subsequent lookups and an in-place *mod-nsyms* rebuild must not re-print the note
      (rs-check "ovf-global-2" (symbol-find pz) (+ base #x3330))
      (rs-check "ovf-mod-1" (symbol-find-in m pz) (+ base #x3330))
      (rs-put-sym sy (+ n 1) 1 #x12 0 1 #x9990)
      (setf (aref *mod-nsyms* m) (+ n 2))
      (rs-check "ovf-rebuild-no-repeat" (symbol-find pz) (+ base #x3330)))))

(format t "reloc_scale fails=~D~%" *rs-fails*)
(when (> *rs-fails* 0) (error "reloc_scale failed"))
