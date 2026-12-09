;; Horizon's loader on a multi-module ExeFS with no rtld (nortld_main.s,
;; nortld_sdk.s): main starts with UDF #1 (0x1) and sdk exports
;; nn::init::Start. The loader zeroes BSS, applies relocations, and enters a
;; synthetic 1-page bootstrap module calling nn::init::Start with (handle,
;; main_base, ready, init, fini). Works for both nx (exefs_nortld) and ounce
;; (exefs2_nortld). Only computed values are printed, no path.
(in-package :sys.horizon)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~44A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun fix (name)
  (let ((path (concatenate 'string *fix-dir* "/" name)))
    (ref-host-file-slurp path)
    path))

(let* ((dir (if (= +acid-magic+ #x300) "exefs2_nortld" "exefs_nortld")))
  (stage-reset)
  (fix (concatenate 'string dir "/main.npdm"))
  (fix (concatenate 'string dir "/main"))
  (fix (concatenate 'string dir "/sdk"))
  (multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/" dir))
    (want "load no-rtld ExeFS" (program-load-exefs p n) fmt-ok))
  (want "modules (main, sdk, bootstrap)" *mod-count* 3)
  (want "main at +code-base+" (aref *mod-base* 0) +code-base+)
  (want "main starts with UDF #1" (wr32 (aref *mod-base* 0)) 1)
  (want "sdk after main" (aref *mod-base* 1) (+ (aref *mod-base* 0) (aref *mod-size* 0)))
  (want "bootstrap module appended after sdk" (aref *mod-base* 2) (+ (aref *mod-base* 1) (aref *mod-size* 1)))
  (want "entry at bootstrap module" *program-entry* (aref *mod-base* 2))
  (let ((cpu (make-a64)))
    (setf (a64-pc cpu) *program-entry*
          (aref (a64-x cpu) 1) #xDEAD0001
          (aref (a64-x cpu) 31) #x4000000000)
    (a64-run cpu 0 100000)
    (want "  stopped at svc" (a64-exc cpu) +exc-syscall+)
    (want "  svc #0x7" (ldb (byte 16 5) (wr32 (a64-pc cpu))) 7)
    (want "  x0: main_thread_handle" (aref (a64-x cpu) 0) #xDEAD0001)
    (want "  x1: main_base" (aref (a64-x cpu) 1) +code-base+)
    (want "  x2: init/fini order 1..4" (aref (a64-x cpu) 2) #x04030201)
    (want "  x3: main_check (REL + BSS)" (aref (a64-x cpu) 3) #x11223301)))

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
