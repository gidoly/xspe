;;;; rtti.lisp - the Switch's RTTI reader, fed by the loader from the modules' dynamic symbols, relocated.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program's modules follow aapcs64's C++ object model (src/core/abi.lisp: Itanium, 8-byte
;;;; pointers). NX-RTTI is its reader (src/core/rtti.lisp) and NX-VTSYM the modules and vtable
;;;; symbols that feed it (src/lib/rttisym.lisp). PROGRAM-RTTI, which PROGRAM-FINISH calls once the
;;;; modules are placed and their MOD0s read, gives each module:
;;;;
;;;;   the image        its text, read-only data and data segments, each a piece
;;;;   the code         its text
;;;;   the vtables      each symbol of its dynamic symbol table defined in it whose name is a
;;;;                    vtable's, [base + st_value, base + st_value + st_size), checked: one that is
;;;;                    too small, leaves the module or overlaps another is refused by name. The
;;;;                    type_info classes' vtables are another module's exports (the sdk's)
;;;;   by shape         a module that names no vtable: its data segment, where .data.rel.ro is
;;;;
;;;; The reader reads the words as the relocations leave them (a vtable's type_info and slots, a
;;;; type_info's vptr, name and bases are pointers). Where the loader relocates the program (an ExeFS
;;;; with no rtld, program.lisp) it reads them so. Elsewhere the program relocates itself, after
;;;; the loader: its rtld, or an NRO's crt0. There the loader relocates it as rtld would
;;;; (relocate.lisp, which horizon_load checks against the test rtld) with a journal in the staging
;;;; area, feeds the reader, and writes every word back (RELOCATE-UNDO), so the program's own
;;;; relocation starts from the file's words. A query of the reader that reads a slot (PREFIX-DEVIRT,
;;;; PREFIX-HOOK-SLOTS) reads the relocated word once the program has relocated itself. A module
;;;; mapped while the program runs (ldr:ro's NROs) is not given.

(in-package :os.horizon)

(defmacro nx-rtti-read (n a) (ecase n (1 `(wr8 ,a)) (2 `(wr16 ,a)) (4 `(wr32 ,a)) (8 `(wr64 ,a))))
(defmacro nx-rtti-byte (a) `(wr8 ,a))

(define-rtti nx-rtti :abi aapcs64 :read nx-rtti-read :classes 16384 :vtables 32768 :bases 32768)
(define-rtti-symbols nx-vtsym :rtti nx-rtti :abi aapcs64 :byte nx-rtti-byte :digits 10 :modules +max-modules+)

(defun program-rtti-symbols (m v)
  "each symbol of module M's dynamic symbol table defined in it, given to NX-VTSYM as its module V's -> how many
   name a vtable"
  (declare (type u32 m v))
  (let ((base (aref *mod-base* m)) (n 0))
    (declare (type u64 base) (type u32 n))
    (dotimes (i (aref *mod-nsyms* m))
      (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
             (shndx (wr16 (+ s 6)))
             (name (wr32 s)))
        (declare (type u64 s shndx name))
        (when (and (/= shndx 0) (< shndx shn-loreserve) (< name (aref *mod-strsz* m))
                   (/= (nx-vtsym-symbol v (+ base (aref *mod-strtab* m) name) (wrap 64 (+ base (wr64 (+ s 8))))
                                        (wr64 (+ s 16)))
                       0))
          (setq n (+ n 1)))))
    n))

(defun program-rtti-declare ()
  "each module given to NX-VTSYM: its segments, its code, its vtable symbols -> how many name a vtable"
  (nx-vtsym-reset)
  (let ((named 0))
    (declare (type u32 named))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m)))
        (declare (type u64 base))
        (when (/= (aref *mod-size* m) 0)
          (let* ((tlo (+ base (aref *mod-text* m))) (thi (+ tlo (aref *mod-text-size* m)))
                 (v (nx-vtsym-module tlo thi)))
            (declare (type u64 tlo thi) (type u32 v))
            (when (/= v #xFFFFFFFF)
              (when (< tlo thi) (nx-vtsym-piece v tlo thi 0))
              (when (/= (aref *mod-ro-size* m) 0)
                (nx-vtsym-piece v (+ base (aref *mod-ro* m)) (+ base (aref *mod-ro* m) (aref *mod-ro-size* m)) 0))
              (when (/= (aref *mod-data-size* m) 0)
                (nx-vtsym-piece v (+ base (aref *mod-data* m)) (+ base (aref *mod-data* m) (aref *mod-data-size* m))
                                1))
              (setq named (+ named (program-rtti-symbols m v))))))))
    named))

(defun program-rtti (relocated)
  "NX-RTTI fed from the program's modules (header), RELOCATED 1 when the loader has relocated them -> the
   vtables it read"
  (declare (type u8 relocated))
  (let ((named (program-rtti-declare)))
    (declare (type u32 named))
    (nx-vtsym-check)
    (setq nx-rtti-nmethods 0)
    (if (= relocated 1)
        (progn
          (nx-vtsym-feed)
          (nx-rtti-collect-methods))
        ;; the program relocates itself: relocated here as it will be, read, and put back
        (let* ((top *stage-top*) (bound (relocate-bound))
               (j (if (< bound #x1000000) (stage-alloc (wrap 32 (* 16 bound))) 0)))
          (declare (type u32 top j) (type u64 bound))
          (if (= j 0)
              (progn (nx-vtsym-reset) (nx-rtti-reset) (setq nx-rtti-nmethods 0)
                     (say 1 "rtti: no room in the staging area to keep the " (udec bound)
                          " words the relocations write: the modules are not read before they relocate themselves"))
              (progn
                (say 2 "rtti: the modules relocated as the program will relocate them, read, and put back ("
                     (udec bound) " words at most)")
                (relocate-journal j (wrap 32 bound))
                (relocate-all)
                (say 2 "rtti: " (udec *rel-journal-n*) " words written")
                (if (/= *rel-journal-lost* 0)
                    (progn (say 0 "rtti: " (udec *rel-journal-lost*) " words written past the journal's "
                                (udec bound) ": the program's words are not all put back")
                           (nx-rtti-reset) (setq nx-rtti-nmethods 0))
                    (progn
                      (nx-vtsym-feed)
                      (nx-rtti-collect-methods)))
                (relocate-undo)
                (relocate-reset)))
          (setq *stage-top* top)))
    ;; the counts (each refusal is said by name at level 1, by the check)
    (say 2 "rtti: " (udec *mod-count*) " modules, " (udec named) " vtable symbols, " (udec nx-vtsym-accepted)
         " accepted, " (udec nx-vtsym-refused) " refused, " (udec nx-vtsym-aliases) " aliased; " (udec nx-rtti-nvt)
         " vtables, " (udec nx-rtti-ncls) " classes")
    nx-rtti-nvt))
