;;;; program.lisp - a program loaded: an NRO, or an ExeFS's NPDM and NSOs, placed for the program to relocate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (program-load-nro path len): the NRO named by the LEN bytes at PATH (a
;;;; host path staged in the flat space), at +CODE-BASE+, with the NPDM
;;;; defaults. (program-load-exefs dir len): the ExeFS folder DIR: its
;;;; main.npdm if it has one, then the NSOs it has of rtld, main, subsdk0 to
;;;; subsdk9 and sdk, in that order, one after another (ScarletNX's
;;;; loader.c, module_names and load_modules), or FMT-E-IO when DIR is
;;;; missing on the host. (program-load-dump path len):
;;;; the same files from the ExeFS of an NSP's or XCI's program, read in place
;;;; (dump.lisp). (program-load-image path len): the machine's IMAGE, any of
;;;; them. Each reads each module's MOD0
;;;; -> FMT-OK, or a negative FMT-E- code. *PROGRAM-ENTRY* is then the first
;;;; module's base, where the main thread starts (an ExeFS's rtld, else main).
;;;;
;;;; Who relocates: on the console the loader only places the modules, and
;;;; the program's first code applies the relocations. An ExeFS's rtld
;;;; relocates itself and then each module, and binds their symbols
;;;; ([SWITCHBREW] "Rtld"). A homebrew NRO or single-module ExeFS
;;;; relocates itself in its crt0 (libnx's __nx_dynamic, RELA, REL and
;;;; RELR), so the loader applies no relocation to them. When an ExeFS has
;;;; no rtld and module 0 starts with UDF (#0 or #1) rather than an entry
;;;; instruction, PROGRAM-FINISH zeroes each module's BSS, runs
;;;; RELOCATE-ALL, appends a synthetic bootstrap module calling
;;;; nn::init::Start with the loaded modules' DT_INIT and DT_FINI tables,
;;;; and enters there. Then the RTTI reader is fed from the modules
;;;; (rtti.lisp), relocated for it and put back where the program relocates
;;;; itself.

(in-package :os.horizon)

(declaim (type u64 *program-entry*))
(defparameter *program-entry* 0)

;; the staged copy of the host file named by the LEN bytes at PATH -> its
;; address in the flat space, its size in *STAGED-SIZE*; 0 when it is missing
(declaim (type u32 *staged-size* *nacp-size*)
         (type (simple-array u8 (#x4000)) *nacp-bytes*))
(defparameter *staged-size* 0)
(defconstant +nacp-max+ #x4000)
(defparameter *nacp-bytes* (make-array #x4000 :element-type 'u8 :initial-element 0))
(defparameter *nacp-size* 0)

(defun nacp-reset ()
  "clear any loaded control.nacp bytes"
  (setq *nacp-size* 0)
  nil)

(defun nacp-stage-set (f size)
  "copy up to +NACP-MAX+ bytes of control.nacp staged at flat F into *NACP-BYTES*"
  (declare (type u32 f size))
  (let ((n (min size +nacp-max+)))
    (declare (type u32 n))
    (dotimes (i n) (setf (aref *nacp-bytes* i) (mem-read 8 (+ f i))))
    (setq *nacp-size* n))
  nil)

(defun nacp-present-p ()
  "T when a control.nacp was loaded for the program"
  (/= *nacp-size* 0))

(defun nacp-u8 (off)
  "the byte at OFF of *NACP-BYTES*, or 0 when absent or past *NACP-SIZE*"
  (declare (type u32 off))
  (if (< off *nacp-size*) (aref *nacp-bytes* off) 0))

(defun nacp-u32 (off)
  "little-endian u32 at OFF of *NACP-BYTES*, or 0 when absent or past *NACP-SIZE*"
  (declare (type u32 off))
  (if (<= (+ off 4) *nacp-size*)
      (logior (aref *nacp-bytes* off)
              (ash (aref *nacp-bytes* (+ off 1)) 8)
              (ash (aref *nacp-bytes* (+ off 2)) 16)
              (ash (aref *nacp-bytes* (+ off 3)) 24))
      0))

(defun nacp-u64 (off)
  "little-endian u64 at OFF of *NACP-BYTES*, or 0 when absent or past *NACP-SIZE*"
  (declare (type u32 off))
  (if (<= (+ off 8) *nacp-size*)
      (logior (nacp-u32 off) (ash (nacp-u32 (+ off 4)) 32))
      0))

(defun stage-file (path len)
  (declare (type u32 path len))
  (let ((h (host-file-open path len)))
    (if (< h 0)
        0
        (let* ((size (host-file-size h)) (f (if (and (> size 0) (< size stage-size)) (stage-alloc size) 0)))
          (when (/= f 0)
            (if (= (host-file-read h 0 f size) size)
                (setq *staged-size* size)
                (setq f 0)))
          (host-file-close h)
          f))))

(defun a64-adr (reg disp)
  "encode A64 ADR X<REG>, #DISP (byte offset)"
  (declare (type u8 reg) (type (signed-byte 64) disp))
  (let ((d (logand disp #x1FFFFF)))
    (declare (type u32 d))
    (logior #x10000000 (ash (logand d 3) 29) (ash (ash d -2) 5) reg)))

(defun a64-b (wdisp)
  "encode A64 B #WDISP (4-byte word offset)"
  (declare (type (signed-byte 64) wdisp))
  (logior #x14000000 (logand wdisp #x3FFFFFF)))

(defun a64-ldr-lit (reg wdisp)
  "encode A64 LDR X<REG>, #WDISP (4-byte word offset)"
  (declare (type u8 reg) (type (signed-byte 64) wdisp))
  (logior #x58000000 (ash (logand wdisp #x7FFFF) 5) reg))

(defmacro find-symbol-literal (s)
  "look up wide symbol name S via transient scratch at *MOD-NEXT* -> address or 0"
  (let ((w (gensym "W")) (a (gensym "A")))
    `(let ((,w *mod-next*) (,a 0))
       (declare (type u64 ,w ,a))
       (when (<= (+ ,w ,(+ (length s) 1)) (aspace-code-end))
         ,@(loop for c across s for i from 0 collect `(ww8 (+ ,w ,i) ,(char-code c)))
         (ww8 (+ ,w ,(length s)) 0)
         (setq ,a (symbol-find ,w))
         (dotimes (i ,(+ (length s) 1)) (ww8 (+ ,w i) 0)))
       ,a)))

(defun find-nn-init-start ()
  "address of nn::init::Start in the loaded modules, or 0"
  (let ((a (find-symbol-literal "_ZN2nn4init5StartEmmPFvvES2_S2_")))
    (declare (type u64 a))
    (if (/= a 0) a (find-symbol-literal "_ZN2nn4init5StartEmmPFvvES2_"))))

(defun zero-module-bss (m)
  "zero module M's MOD0 BSS span when present and in bounds"
  (declare (type u32 m))
  (let ((base (aref *mod-base* m))
        (mod0 (aref *mod-mod0* m))
        (s (aref *mod-bss-start* m))
        (e (aref *mod-bss-end* m))
        (size (aref *mod-size* m)))
    (declare (type u64 base mod0 s e size))
    (when (and (/= mod0 0) (< s e) (<= e size))
      (host-wmem-zero (wa (+ base s)) (- e s)))))

(defun bootstrap-no-rtld (start)
  "relocate loaded modules and emit a bootstrap calling nn::init::Start at START -> FMT-OK or FMT-E-SPACE"
  (declare (type u64 start))
  (let ((real *mod-count*)
        (sname (stage-alloc 4)))
    (declare (type u32 real sname))
    (when (= sname 0) (return-from bootstrap-no-rtld fmt-e-space))
    (put-literal sname "init")
    (dotimes (m real)
      (zero-module-bss m)
      (setf (aref *mod-text-hashed* m) 0))
    (relocate-all)
    (let ((init-cnt 0) (fini-cnt 0))
      (declare (type u64 init-cnt fini-cnt))
      (dotimes (m real)
        (when (/= (aref *mod-init* m) 0) (setq init-cnt (+ init-cnt 1)))
        (let ((isz (floor (aref *mod-init-arraysz* m) 8)))
          (declare (type u64 isz))
          (when (> isz #x20000) (return-from bootstrap-no-rtld fmt-e-space))
          (setq init-cnt (+ init-cnt isz)))
        (when (/= (aref *mod-fini* m) 0) (setq fini-cnt (+ fini-cnt 1)))
        (let ((fsz (floor (aref *mod-fini-arraysz* m) 8)))
          (declare (type u64 fsz))
          (when (> fsz #x20000) (return-from bootstrap-no-rtld fmt-e-space))
          (setq fini-cnt (+ fini-cnt fsz))))
      (when (> (+ init-cnt fini-cnt) #x20000) (return-from bootstrap-no-rtld fmt-e-space))
      (let ((stub-size (page-up (+ #x68 (* 8 (+ init-cnt 1 fini-cnt 1))))))
        (declare (type u64 stub-size))
        (when (> stub-size #x100000) (return-from bootstrap-no-rtld fmt-e-space))
        (let ((stub (module-add +mod-nso+ sname 4 stub-size 0)))
          (declare (type (signed-byte 32) stub))
          (when (< stub 0) (return-from bootstrap-no-rtld fmt-e-space))
          (setf (aref *mod-text* stub) 0 (aref *mod-text-size* stub) stub-size
                (aref *mod-ro* stub) stub-size (aref *mod-data* stub) stub-size)
          (let* ((b (aref *mod-base* stub))
                 (init-off #x68)
                 (fini-off 0)
                 (p 0))
            (declare (type u64 b p) (type u32 init-off fini-off))
            ;; collect DT_INIT / DT_INIT_ARRAY (reverse load order) and DT_FINI_ARRAY / DT_FINI (load order), 0-terminated
            (setq p (+ b init-off))
            (dotimes (k real)
              (let* ((m (- real 1 k))
                     (fn (aref *mod-init* m))
                     (arr (aref *mod-init-array* m))
                     (sz (aref *mod-init-arraysz* m)))
                (declare (type u32 m) (type u64 fn arr sz))
                (when (and (/= fn 0) (<= (+ p 24) (+ b stub-size)))
                  (ww64 p (+ (aref *mod-base* m) fn))
                  (setq p (+ p 8)))
                (when (/= sz 0)
                  (dotimes (i (floor sz 8))
                    (let ((ent (wr64 (+ (aref *mod-base* m) arr (* 8 i)))))
                      (declare (type u64 ent))
                      (when (and (/= ent 0) (<= (+ p 24) (+ b stub-size)))
                        (ww64 p ent)
                        (setq p (+ p 8))))))))
            (ww64 p 0)
            (setq fini-off (wrap 32 (+ (- p b) 8)))
            (setq p (+ b fini-off))
            (dotimes (m real)
              (let ((fn (aref *mod-fini* m))
                    (arr (aref *mod-fini-array* m))
                    (sz (aref *mod-fini-arraysz* m)))
                (declare (type u64 fn arr sz))
                (when (/= sz 0)
                  (let ((cnt (floor sz 8)))
                    (declare (type u64 cnt))
                    (dotimes (k cnt)
                      (let ((ent (wr64 (+ (aref *mod-base* m) arr (* 8 (- cnt 1 k))))))
                        (declare (type u64 ent))
                        (when (and (/= ent 0) (<= (+ p 16) (+ b stub-size)))
                          (ww64 p ent)
                          (setq p (+ p 8)))))))
                (when (and (/= fn 0) (<= (+ p 16) (+ b stub-size)))
                  (ww64 p (+ (aref *mod-base* m) fn))
                  (setq p (+ p 8)))))
            (ww64 p 0)
            ;; +0x00: b entry (+0x38); +0x04: ready; +0x08: init; +0x10: fini; +0x18: walk; +0x38: entry
            (ww32 b (a64-b 14))
            (ww32 (+ b #x04) #xD65F03C0)                    ; ret (ready)
            (ww32 (+ b #x08) (a64-adr 9 (- init-off #x08))) ; adr x9, init_tbl
            (ww32 (+ b #x0C) (a64-b 3))                     ; b walk
            (ww32 (+ b #x10) (a64-adr 9 (- fini-off #x10))) ; adr x9, fini_tbl
            (ww32 (+ b #x14) (a64-b 1))                     ; b walk
            (ww32 (+ b #x18) #xA9BF7BF3)                    ; stp x19, x30, [sp, #-16]!
            (ww32 (+ b #x1C) #xAA0903F3)                    ; mov x19, x9
            (ww32 (+ b #x20) #xF8408668)                    ; ldr x8, [x19], #8
            (ww32 (+ b #x24) #xB4000068)                    ; cbz x8, +12
            (ww32 (+ b #x28) #xD63F0100)                    ; blr x8
            (ww32 (+ b #x2C) #x17FFFFFD)                    ; b -12
            (ww32 (+ b #x30) #xA8C17BF3)                    ; ldp x19, x30, [sp], #16
            (ww32 (+ b #x34) #xD65F03C0)                    ; ret
            (ww32 (+ b #x38) #xAA0103E0)                    ; mov x0, x1 (main_thread_handle)
            (ww32 (+ b #x3C) (a64-ldr-lit 1 7))             ; ldr x1, main_base_slot (+0x58)
            (ww32 (+ b #x40) (a64-adr 2 (- #x04 #x40)))     ; adr x2, ready
            (ww32 (+ b #x44) (a64-adr 3 (- #x08 #x44)))     ; adr x3, init
            (ww32 (+ b #x48) (a64-adr 4 (- #x10 #x48)))     ; adr x4, fini
            (ww32 (+ b #x4C) (a64-ldr-lit 8 5))             ; ldr x8, start_slot (+0x60)
            (ww32 (+ b #x50) #xD63F0100)                    ; blr x8
            (ww32 (+ b #x54) #x14000000)                    ; b .
            (ww64 (+ b #x58) (aref *mod-base* 0))
            (ww64 (+ b #x60) start)
            (setq *program-entry* b)
            fmt-ok))))))

(defun program-finish ()
  "read each module's MOD0; relocate and emit a bootstrap stub when no rtld is present; feed the RTTI reader
   (rtti.lisp) -> FMT-OK or FMT-E-"
  (let ((r fmt-ok) (relocated 0))
    (declare (type u8 relocated))
    (dotimes (m *mod-count*)
      (when (= r fmt-ok) (setq r (mod0-read m))))
    (when (= r fmt-ok)
      (if (and (= *npdm-is64* 1) (> *mod-count* 0) (= (aref *mod-kind* 0) +mod-nso+) (<= (wr32 (aref *mod-base* 0)) 1))
          (let ((start (find-nn-init-start)))
            (declare (type u64 start))
            (if (/= start 0)
                (setq r (bootstrap-no-rtld start) relocated 1)
                (setq *program-entry* (aref *mod-base* 0))))
          (setq *program-entry* (aref *mod-base* 0))))
    (when (and (= r fmt-ok) (= *npdm-is64* 1)) (program-rtti relocated))
    r))

(defun program-load-nro (path len)
  (declare (type u32 path len))
  (setq *program-dump* 0)
  (module-reset)
  (nacp-reset)
  (npdm-default)
  (let ((f (stage-file path len)))
    (if (= f 0)
        fmt-e-io
        (let ((m (nro-load f *staged-size* path len)))
          (when (>= m 0)
            (nro-assets f *staged-size* path len)
            (when (> *nro-nacp-size* 0)
              (nacp-stage-set (wrap 32 (+ f *nro-nacp-off*)) (wrap 32 *nro-nacp-size*))))
          (if (< m 0) m (program-finish))))))


;; where the ExeFS's files are: *EXEFS-DUMP* 0, the folder of *EXEFS-DIR-LEN* bytes staged at *EXEFS-DIR*; 1, the
;; program's NCA (dump.lisp)
(declaim (type u32 *exefs-dir* *exefs-dir-len* *exefs-dump*))
(defparameter *exefs-dir* 0)
(defparameter *exefs-dir-len* 0)
(defparameter *exefs-dump* 0)

(defun path-sep-p (c)
  "T when host path byte C is a directory separator ('/' or '\\')"
  (declare (type u32 c))
  (or (= c 47) (= c 92)))

;; optional mod overlay folders (--mod DIR, --mods-dir DIR): <mod>/exefs/<name> overrides or adds ExeFS files.
;; *MOD-DIR* / *MOD-DIR-LEN* are kept in sync with the latest active mod for backwards compatibility.
(declaim (type (simple-array u8 (512)) *mod-dir*) (type u32 *mod-dir-len*))
(defvar *mod-dir* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *mod-dir-len* 0)

(defun program-add-mod (p len)
  "Append one active mod overlay root from LEN bytes at flat P (up to +MAX-MOD-DIRS+)."
  (declare (type u32 p len))
  (let ((n len))
    (declare (type u32 n))
    (loop while (and (> n 1) (path-sep-p (mem-read 8 (+ p (- n 1)))))
          do (setq n (- n 1)))
    (setq n (min n +mod-path-max+))
    (when (> n 0)
      (when (and (< *mod-dir-count* +max-mod-dirs+) (<= (+ *mod-dir-used* n) +mod-arena-bytes+))
        (let ((idx *mod-dir-count*) (base *mod-dir-used*))
          (declare (type u32 idx base))
          (dotimes (i n) (setf (aref *mod-dirs* (+ base i)) (mem-read 8 (+ p i))))
          (setf (aref *mod-dir-offs* idx) base)
          (setf (aref *mod-dir-lens* idx) n)
          (setq *mod-dir-used* (+ base n))
          (setq *mod-dir-count* (+ idx 1))))
      (dotimes (i n) (setf (aref *mod-dir* i) (mem-read 8 (+ p i))))
      (setq *mod-dir-len* n)))
  nil)

(defun program-set-mod (p len)
  "Set the optional mod overlay folder from LEN bytes at flat P (0 disables all active mods)."
  (declare (type u32 p len))
  (setq *mod-dir-count* 0 *mod-dir-used* 0 *mod-dir-len* 0)
  (when (> len 0) (program-add-mod p len))
  nil)

(defun program-add-mods-dir (p len)
  "Scan a parent mods/ directory (LEN bytes at flat P) in sorted lexicographical order, adding each non-hidden subdir."
  (declare (type u32 p len))
  (let ((dlen len))
    (declare (type u32 dlen))
    (loop while (and (> dlen 1) (path-sep-p (mem-read 8 (+ p (- dlen 1)))))
          do (setq dlen (- dlen 1)))
    (when (> dlen 0)
      (let* ((top *stage-top*)
             (ent (stage-alloc 256))
             (full (stage-alloc +mod-path-max+)))
        (declare (type u32 top ent full))
        (when (and (/= ent 0) (/= full 0))
          (let ((idx 0) (sep (if (path-sep-p (mem-read 8 (+ p (- dlen 1)))) 0 1)))
            (declare (type u32 idx sep))
            (loop
              (let ((e (host-file-dirent p dlen idx ent 256)))
                (declare (type (signed-byte 32) e))
                (when (< e 0) (return))
                (let ((is-dir (if (/= (logand e #x10000) 0) 1 0))
                      (elen (logand (wrap 32 e) #xFFFF)))
                  (declare (type u32 is-dir elen))
                  (when (and (= is-dir 1) (> elen 0) (/= (mem-read 8 ent) 46))
                    (let ((flen (+ dlen sep elen)))
                      (declare (type u32 flen))
                      (when (<= flen +mod-path-max+)
                        (guest-move full p dlen)
                        (when (= sep 1) (mem-write 8 (+ full dlen) 47))
                        (guest-move (+ full dlen sep) ent elen)
                        (program-add-mod full flen))))))
              (setq idx (+ idx 1)))))
        (setq *stage-top* top))))
  nil)

(defun exefs-mod-stage-slot (mi name nlen)
  "If active mod MI (< +MAX-MOD-DIRS+, or +MAX-MOD-DIRS+ for legacy *MOD-DIR*) has exefs/<NAME>, stage it -> addr or 0."
  (declare (type u32 mi name nlen))
  (let ((mlen (if (< mi +max-mod-dirs+) (aref *mod-dir-lens* mi) *mod-dir-len*))
        (mbase (if (< mi +max-mod-dirs+) (aref *mod-dir-offs* mi) 0)))
    (declare (type u32 mlen mbase))
    (if (= mlen 0)
        0
        (let* ((top *stage-top*)
               (lastb (if (< mi +max-mod-dirs+)
                          (aref *mod-dirs* (+ mbase (- mlen 1)))
                          (aref *mod-dir* (- mlen 1))))
               (sep (if (path-sep-p lastb) 0 1))
               (total (+ mlen sep 6 nlen))
               (p (stage-alloc total)))
          (declare (type u32 top lastb sep total p))
          (if (= p 0)
              0
              (progn
                (if (< mi +max-mod-dirs+)
                    (dotimes (i mlen) (mem-write 8 (+ p i) (aref *mod-dirs* (+ mbase i))))
                    (dotimes (i mlen) (mem-write 8 (+ p i) (aref *mod-dir* i))))
                (when (= sep 1) (mem-write 8 (+ p mlen) 47))
                (put-literal (+ p mlen sep) "exefs/")
                (guest-move (+ p mlen sep 6) name nlen)
                (let ((f (stage-file p total)))
                  (declare (type u32 f))
                  (if (/= f 0)
                      f
                      (progn (setq *stage-top* top) 0)))))))))

(defun exefs-mod-stage (name nlen)
  "Search active mods in reverse order (last mod wins) for <mod>/exefs/<NAME> -> address (*STAGED-SIZE* set), else 0."
  (declare (type u32 name nlen))
  (if (> *mod-dir-count* 0)
      (progn
        (dotimes (k *mod-dir-count*)
          (let* ((mi (- *mod-dir-count* 1 k))
                 (f (exefs-mod-stage-slot mi name nlen)))
            (declare (type u32 mi f))
            (when (/= f 0) (return-from exefs-mod-stage f))))
        0)
      (exefs-mod-stage-slot +max-mod-dirs+ name nlen)))

(defun exefs-stage (name nlen)
  "the ExeFS's file named by the NLEN bytes staged at NAME, staged -> its address, its size in *STAGED-SIZE*; 0 when
   the ExeFS has none (or, from a dump, when it cannot be read: *DUMP-ERROR* says it)"
  (declare (type u32 name nlen))
  (let ((mf (exefs-mod-stage name nlen)))
    (declare (type u32 mf))
    (if (/= mf 0)
        mf
        (if (= *exefs-dump* 1)
            (let ((f (dump-exefs-stage name nlen)))
              (declare (type u32 f))
              (setq *staged-size* *dump-staged-size*)
              f)
            (let* ((sep (if (and (> *exefs-dir-len* 0)
                                 (path-sep-p (mem-read 8 (+ *exefs-dir* (- *exefs-dir-len* 1)))))
                            0
                            1))
                   (p (stage-alloc (+ *exefs-dir-len* sep nlen))))
              (declare (type u32 sep p))
              (if (= p 0)
                  0
                  (progn (guest-move p *exefs-dir* *exefs-dir-len*)
                         (when (= sep 1) (mem-write 8 (+ p *exefs-dir-len*) 47))  ; /
                         (guest-move (+ p *exefs-dir-len* sep) name nlen)
                         (stage-file p (+ *exefs-dir-len* sep nlen)))))))))

(defmacro load-exefs-file (name r form)
  "the ExeFS's file NAME (a literal) staged, FORM run with F its address and SIZE its size when it is there and R is
   FMT-OK; a dump's file that cannot be read sets R"
  `(when (= ,r fmt-ok)
     (let ((n (stage-alloc ,(length name))))
       (declare (type u32 n))
       (when (/= n 0)
         (put-literal n ,name)
         (let ((f (exefs-stage n ,(length name))) (size *staged-size*))
           (declare (type u32 f size) (ignorable size))
           (cond ((/= f 0) ,form)
                 ((and (= *exefs-dump* 1) (/= *dump-error* fmt-ok)) (setq ,r *dump-error*))))))))

(defmacro load-exefs-module (name r)
  `(load-exefs-file ,name ,r
     (let ((m (nso-load f size n ,(length name))))
       (if (< m 0)
           (setq ,r m)
           (when (> (mod-apply-patches (wrap 32 m)) 0)
             (setf (aref *mod-text-hashed* (wrap 32 m)) 0))))))

(defmacro horizon-a32-wide-p ()
  (if (and (find-package :isa.a32)
           (getf (find-mem (find-symbol "ARM" "ISA.A32") nil) :space))
      t
      nil))

(defun program-load-modules ()
  "the ExeFS's main.npdm if it has one, then its NSOs -> FMT-OK or a FMT-E- code"
  (let ((r fmt-ok))
    (declare (type (signed-byte 32) r))
    (load-exefs-file "main.npdm" r (setq r (npdm-read f size)))
    (load-exefs-module "rtld" r)
    (load-exefs-module "main" r)
    (load-exefs-module "subsdk0" r)
    (load-exefs-module "subsdk1" r)
    (load-exefs-module "subsdk2" r)
    (load-exefs-module "subsdk3" r)
    (load-exefs-module "subsdk4" r)
    (load-exefs-module "subsdk5" r)
    (load-exefs-module "subsdk6" r)
    (load-exefs-module "subsdk7" r)
    (load-exefs-module "subsdk8" r)
    (load-exefs-module "subsdk9" r)
    (load-exefs-module "sdk" r)
    (when (= r fmt-ok)
      (let ((top *stage-top*))
        (load-exefs-file "control.nacp" r (nacp-stage-set f size))
        (setq *stage-top* top)))
    (cond ((/= r fmt-ok) r)
          ((= *mod-count* 0) fmt-e-notfound)
          ((and (= *npdm-is64* 0) (not (horizon-a32-wide-p)))
           (say 0 "nx: the program is 32-bit (NPDM is64 = 0): this build has no AArch32 support")
           fmt-e-unsupported)
          (t (program-finish)))))

(defun host-path-missing-p (p n)
  "1 when neither an openable file nor a directory entry sits at the N bytes at P, else 0"
  (declare (type u32 p n))
  (let ((h (host-file-open p n)))
    (declare (type (signed-byte 32) h))
    (if (>= h 0)
        (progn (host-file-close (wrap 32 h)) 0)
        (let* ((top *stage-top*) (b (stage-alloc 16))
               (e (if (= b 0) -1 (host-file-dirent p n 0 b 16))))
          (declare (type u32 top b) (type (signed-byte 32) e))
          (setq *stage-top* top)
          (if (>= e 0) 0 1)))))

(defun load-game-dir-nacp (dir len)
  "when ExeFS had no control.nacp, try its parent game folder's control.nacp (ScarletNX layout)"
  (declare (type u32 dir len))
  (let* ((k (game-dir-len dir len))
         (glen (if (> k 0) k 1))
         (sep (if (and (> k 0) (path-sep-p (mem-read 8 (+ dir (- k 1))))) 0 1))
         (top *stage-top*)
         (p (stage-alloc (+ glen sep 12))))
    (declare (type u32 k glen sep top p))
    (when (/= p 0)
      (if (> k 0) (guest-move p dir k) (mem-write 8 p 46))
      (when (= sep 1) (mem-write 8 (+ p glen) 47))
      (put-literal (+ p glen sep) "control.nacp")
      (let ((f (stage-file p (+ glen sep 12))))
        (declare (type u32 f))
        (when (/= f 0) (nacp-stage-set f *staged-size*)))
      (setq *stage-top* top)))
  nil)

(defun program-load-exefs (dir len)
  (declare (type u32 dir len))
  (module-reset)
  (nacp-reset)
  (npdm-default)
  (setq *exefs-dump* 0 *exefs-dir* dir *exefs-dir-len* len *program-dump* 0)
  (let ((r (program-load-modules)))
    (declare (type (signed-byte 32) r))
    (when (and (= r fmt-ok) (= *nacp-size* 0))
      (load-game-dir-nacp dir len))
    (if (and (= r fmt-e-notfound) (= (host-path-missing-p dir len) 1))
        fmt-e-io
        r)))

(defun program-load-dump (p n)
  "the program of the NSP or XCI named by the N bytes at P (dump.lisp), its update laid over it when one is given
   (DUMP-OPTIONS) or in it -> FMT-OK or a FMT-E- code (said)"
  (declare (type u32 p n))
  (module-reset)
  (nacp-reset)
  (npdm-default)
  (let ((r (dump-load p n)))
    (declare (type (signed-byte 32) r))
    (if (/= r fmt-ok)
        r
        (progn (setq *exefs-dump* 1)
               (setq r (program-load-modules))
               (when (and (= r fmt-ok) (= *nacp-size* 0) (> *dump-nacp-size* 0))
                 (dotimes (i *dump-nacp-size*) (setf (aref *nacp-bytes* i) (aref *dump-nacp* i)))
                 (setq *nacp-size* *dump-nacp-size*))
               (unless (= r fmt-ok) (setq *program-dump* 0))
               r))))

;; what program-load-image loaded: 0 an NRO, 1 an ExeFS folder, 2 a dump
(defconstant +program-nro+ 0)
(defconstant +program-exefs+ 1)
(defconstant +program-dump+ 2)
(declaim (type u32 *program-kind*))
(defparameter *program-kind* 0)

(defun nro-name-p (p n)
  "T when the N bytes at P end in .nro, without case"
  (declare (type u32 p n))
  (and (>= n 4) (= (mem-read 8 (+ p (- n 4))) 46)
       (= (upcase8 (mem-read 8 (+ p (- n 3)))) 78) (= (upcase8 (mem-read 8 (+ p (- n 2)))) 82)
       (= (upcase8 (mem-read 8 (+ p (- n 1)))) 79)))

(defun program-load-image (p n)
  "the program the machine's IMAGE names, the N bytes at P: an NRO (a name that ends in .nro), an NSP or an XCI (the
   file's first bytes say it), else an ExeFS folder -> FMT-OK or a FMT-E- code; *PROGRAM-KIND* says which"
  (declare (type u32 p n))
  (cond ((nro-name-p p n) (setq *program-kind* +program-nro+ *program-dump* 0) (program-load-nro p n))
        ((/= (dump-file-kind p n) dump-none) (setq *program-kind* +program-dump+) (program-load-dump p n))
        (t (setq *program-kind* +program-exefs+) (program-load-exefs p n))))

(declaim (type u32 *game-dir-len*))
(defparameter *game-dir-len* 0)

(defun game-dir-len (p n)
  "the length of the game folder of the ExeFS folder named by the N bytes at
   flat P: its parent, \"/\" or \"X:\\\" for a folder at the root. 0 when the
   name has no \"/\" or \"\\\" (the caller gives \".\")"
  (declare (type u32 p n))
  (let ((k n))
    (declare (type u32 k))
    (loop while (and (> k 1)
                     (path-sep-p (mem-read 8 (+ p (- k 1))))
                     (not (and (= k 3) (= (mem-read 8 (+ p 1)) 58))))
          do (setq k (- k 1)))
    (loop while (and (> k 0) (not (path-sep-p (mem-read 8 (+ p (- k 1)))))) do (setq k (- k 1)))
    (cond ((= k 0) 0)
          ((= k 1) 1)
          ((and (= k 3) (= (mem-read 8 (+ p 1)) 58)) 3)
          (t (- k 1)))))

(defun program-game-dir (p n)
  "the game folder of the program PROGRAM-LOAD-IMAGE loaded from the N bytes at flat P: the parent of an ExeFS
   folder, as the extraction leaves it, \".\" for a name with no \"/\" or \"\\\" -> its flat address; its length in
   *GAME-DIR-LEN*, 0 for an NRO and a dump (an NRO has none; a dump's RomFS is in it)"
  (declare (type u32 p n))
  (setq *game-dir-len* (if (= *program-kind* +program-exefs+) (game-dir-len p n) 0))
  (if (and (= *program-kind* +program-exefs+) (= *game-dir-len* 0))
      (let ((d (stage-alloc 1)))
        (setq *game-dir-len* (put-literal d "."))
        d)
      p))
