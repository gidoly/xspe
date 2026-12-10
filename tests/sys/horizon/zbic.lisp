;; Horizon's loader on ZBIC-compressed NSOs: zbic-frame-wide on a compressed
;; ZBIC frame with -1 FSE sequence counts into wide memory, then loading an
;; ExeFS whose main NSO has ZBIC-compressed segments (flags 0xBF, exefs_zbic
;; and exefs2_zbic) and running it in the A64 interpreter to svc #0x7.
;; Only computed values are printed, no path.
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

(stage-reset)
(let* ((zvec '(#x5A #x42 #x49 #x43 #x20 #x08 #xBD #x00 #x00 #x20 #x41 #x42 #x43 #x44 #x01 #xA8
               #x84 #xE4 #xAB #x7F #x76 #x83 #xE2 #xC3 #xCF #x83 #xE1 #xF7 #xCF #xFC #xFF #x03))
       (src (stage-alloc (length zvec)))
       (dst (+ +code-base+ #x100000)))
  (loop for b in zvec for i from 0 do (mem-write 8 (+ src i) b))
  (want "zbic-frame-wide compressed (-1 counts)" (zbic-frame-wide src (length zvec) dst 64) 8)
  (want "  used all input bytes" *zstd-used* (length zvec))
  (want "  wide bytes: ABCDDDDD" (wr64 dst) #x4444444444434241)
  (want "  wide room overflow refused" (wrap 64 (zbic-frame-wide src (length zvec) dst 4)) (wrap 64 zstd-e-space))
  (ww64 dst 0))

(let* ((dir (if (= +acid-magic+ #x300) "exefs2_zbic" "exefs_zbic")))
  (stage-reset)
  (fix (concatenate 'string dir "/main.npdm"))
  (fix (concatenate 'string dir "/rtld"))
  (fix (concatenate 'string dir "/main"))
  (fix (concatenate 'string dir "/subsdk0"))
  (multiple-value-bind (p n) (stage-string (concatenate 'string *fix-dir* "/" dir))
    (want "load ZBIC ExeFS" (program-load-exefs p n) fmt-ok))
  (want "modules (rtld, main, subsdk0)" *mod-count* 3)
  (want "entry: rtld" *program-entry* +code-base+)
  (want "main after rtld" (aref *mod-base* 1) (+ (aref *mod-base* 0) (aref *mod-size* 0)))
  (want "subsdk0 after main" (aref *mod-base* 2) (+ (aref *mod-base* 1) (aref *mod-size* 1)))
  (let ((cpu (make-a64)))
    (setf (a64-pc cpu) *program-entry*
          (aref (a64-x cpu) 31) #x4000000000)
    (a64-run cpu 0 100000)
    (want "  stopped at svc" (a64-exc cpu) +exc-syscall+)
    (want "  svc #0x7" (ldb (byte 16 5) (wr32 (a64-pc cpu))) 7)
    (want "  x0: helper_fn(5) = 5 * 3 + 0x40" (aref (a64-x cpu) 0) #x4F)
    (want "  x1: helper_value through GOT" (aref (a64-x cpu) 1) #x40)
    (want "  x2: main own data (RELATIVE)" (aref (a64-x cpu) 2) #x3333333333333333)
    (want "  x3: helper_value (ABS64)" (aref (a64-x cpu) 3) #x40)))

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
