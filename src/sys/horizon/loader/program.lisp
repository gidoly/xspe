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
;;;; ([SWITCHBREW] "Rtld"). A homebrew NRO relocates itself in its crt0
;;;; (libnx's __nx_dynamic, RELA, REL and RELR). ScarletNX's runtime does
;;;; not relocate an NRO, and it relocates an ExeFS only when it runs it
;;;; in place of rtld, which then does not run ([SCARLETNX] linker.c,
;;;; own_linker). So the loader here applies no relocation, as the
;;;; console's: applied two times, a RELR or REL word gets the base two
;;;; times. An ExeFS with no rtld is one module that relocates itself
;;;; (libnx's crt0), else it does not run, as on the console.
;;;; relocate.lisp holds what rtld does, for a linker that runs in place
;;;; of rtld; the loader does not call it.

(in-package :sys.horizon)

(declaim (type u64 *program-entry*))
(defparameter *program-entry* 0)

;; the staged copy of the host file named by the LEN bytes at PATH -> its
;; address in the flat space, its size in *STAGED-SIZE*; 0 when it is missing
(declaim (type u32 *staged-size*))
(defparameter *staged-size* 0)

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

(defun program-finish ()
  "read each module's MOD0 -> FMT-OK or a FMT-E- code"
  (let ((r fmt-ok))
    (dotimes (m *mod-count*)
      (when (= r fmt-ok) (setq r (mod0-read m))))
    (when (= r fmt-ok)
      (setq *program-entry* (aref *mod-base* 0)))
    r))

(defun program-load-nro (path len)
  (declare (type u32 path len))
  (setq *program-dump* 0)
  (module-reset)
  (npdm-default)
  (let ((f (stage-file path len)))
    (if (= f 0)
        fmt-e-io
        (let ((m (nro-load f *staged-size* path len)))
          (when (>= m 0) (nro-assets f *staged-size* path len))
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

(defun exefs-stage (name nlen)
  "the ExeFS's file named by the NLEN bytes staged at NAME, staged -> its address, its size in *STAGED-SIZE*; 0 when
   the ExeFS has none (or, from a dump, when it cannot be read: *DUMP-ERROR* says it)"
  (declare (type u32 name nlen))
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
                   (stage-file p (+ *exefs-dir-len* sep nlen)))))))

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
       (when (< m 0) (setq ,r m)))))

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
    (cond ((/= r fmt-ok) r)
          ((= *mod-count* 0) fmt-e-notfound)
          ((= *npdm-is64* 0) fmt-e-unsupported)        ; a 32-bit program: A32 is another ISA's work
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

(defun program-load-exefs (dir len)
  (declare (type u32 dir len))
  (module-reset)
  (npdm-default)
  (setq *exefs-dump* 0 *exefs-dir* dir *exefs-dir-len* len *program-dump* 0)
  (let ((r (program-load-modules)))
    (declare (type (signed-byte 32) r))
    (if (and (= r fmt-e-notfound) (= (host-path-missing-p dir len) 1))
        fmt-e-io
        r)))

(defun program-load-dump (p n)
  "the program of the NSP or XCI named by the N bytes at P (dump.lisp), its update laid over it when one is given
   (DUMP-OPTIONS) or in it -> FMT-OK or a FMT-E- code (said)"
  (declare (type u32 p n))
  (module-reset)
  (npdm-default)
  (let ((r (dump-load p n)))
    (declare (type (signed-byte 32) r))
    (if (/= r fmt-ok)
        r
        (progn (setq *exefs-dump* 1)
               (setq r (program-load-modules))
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
