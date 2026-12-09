;; The Switch 2's loader: Horizon's loader (src/sys/horizon) with the
;; Switch 2's parameters (src/sys/ounce/params.lisp), on the programs of
;; tests/sys/horizon (mkfix.cmake). hello.nro loads (an NRO has no NPDM);
;; exefs2/, the test rtld, main and subsdk0 with a Switch 2 NPDM (nxpack
;; npdm2: its ACID's magic at 0x300), loads and runs to its svc #0x7 (its
;; rtld relocates it) with the values the assembly leaves; exefs/, the same with a Switch NPDM (its
;; magic at 0x200), is refused. Only computed values are printed, no path.
(in-package :sys.horizon)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~40A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun stage-string (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun fix (name)
  (let ((path (concatenate 'string *fix-dir* "/" name)))
    (ref-host-file-slurp path)
    path))

(defvar *cpu* (make-a64))

;; run from the program's entry to its svc #0x7, the stack at the top of the space's half
(defun run-program ()
  (setf *cpu* (make-a64))
  (setf (a64-pc *cpu*) *program-entry* (aref (a64-x *cpu*) 31) #x4000000000)
  (a64-run *cpu* 0 100000)
  (want "  stopped at svc" (a64-exc *cpu*) +exc-syscall+)
  (want "  svc #0x7" (ldb (byte 16 5) (wr32 (a64-pc *cpu*))) 7))

(defun x (n) (aref (a64-x *cpu*) n))

;;; ---- the parameters ([SCARLETNX] loader/ounce.h, hle/services/ldr.c) ----
(want "the ACID's magic at" +acid-magic+ #x300)
(want "the Switch's ACID magic at" +acid-magic-other+ #x200)
(want "an NRR's header" +nrr-header-size+ #x4D0)
(want "an NRR's size at" +nrr-size-at+ #x4B8)

;;; ---- hello.nro ----
(stage-reset)
(multiple-value-bind (p n) (stage-string (fix "hello.nro"))
  (want "load hello.nro" (program-load-nro p n) fmt-ok))
(want "entry" *program-entry* +code-base+)
(want "modules" *mod-count* 1)
(run-program)
(want "x1: counter" (x 1) #x0123456789ABCDEF)
(want "table[0], RELR, the base one time" (wr64 (+ +code-base+ #x2018)) (+ +code-base+ #x2008))

;;; ---- exefs2: a Switch 2 NPDM, the test rtld, main, subsdk0 ----
(stage-reset)
(fix "exefs2/main.npdm") (fix "exefs2/rtld") (fix "exefs2/main") (fix "exefs2/subsdk0")
(multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs2"))
  (want "load the Switch 2 ExeFS" (program-load-exefs p n) fmt-ok))
(want "npdm: 64-bit" *npdm-is64* 1)
(want "npdm: stack" *npdm-stack* #x40000)
(want "npdm: program id" *npdm-title* #x0100000000001234)
(want "modules" *mod-count* 3)
(want "main after rtld" (aref *mod-base* 1) (+ (aref *mod-base* 0) (aref *mod-size* 0)))
(want "subsdk0 after main" (aref *mod-base* 2) (+ (aref *mod-base* 1) (aref *mod-size* 1)))
(run-program)
(want "x0: helper_fn(5) = 5 * 3 + 0x40" (x 0) #x4F)
(want "x1: helper_value through main's GOT" (x 1) #x40)
(want "x2: main's own data, RELATIVE" (x 2) #x3333333333333333)
(want "x3: helper_value through main's table, ABS64" (x 3) #x40)

;;; ---- exefs: the Switch's NPDM, refused by name ----
(stage-reset)
(fix "exefs/main.npdm") (fix "exefs/rtld") (fix "exefs/main") (fix "exefs/subsdk0")
(multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/exefs"))
  (want "a Switch NPDM refused" (program-load-exefs p n) fmt-e-unsupported))
(want "  no module loaded" *mod-count* 0)

;;; ---- NPDM ThreadInfo capability: 6 cores (0..5) and priority mask ----
(let ((aci (stage-alloc #x40)))
  (dotimes (i #x40) (mem-write 8 (+ aci i) 0))
  (mem-write 32 (+ aci #x30) (bswap 32 #x20))
  (mem-write 32 (+ aci #x34) (bswap 32 4))
  ;; ThreadInfo cap (type 7): lowest=59, highest=28, min_core=0, max_core=5
  (npdm-default)
  (mem-write 32 (+ aci #x20) (bswap 32 (logior #x7 (ash 59 4) (ash 28 10) (ash 0 16) (ash 5 24))))
  (npdm-caps-read aci #x40)
  (want "npdm: 6-core mask (0..5)" *npdm-core-mask* #x3F)
  (want "npdm: prio 28 allowed" (logand (ash *npdm-prio-mask* -28) 1) 1)
  (want "npdm: prio 27 refused" (logand (ash *npdm-prio-mask* -27) 1) 0)
  ;; max_core=6 (>= +cores+ 6) is refused, keeping defaults
  (npdm-default)
  (mem-write 32 (+ aci #x20) (bswap 32 (logior #x7 (ash 59 4) (ash 28 10) (ash 0 16) (ash 6 24))))
  (npdm-caps-read aci #x40)
  (want "npdm: max_core 6 refused, default mask" *npdm-core-mask* #xF))

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
