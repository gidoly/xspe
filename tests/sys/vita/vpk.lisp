;; vpk.lisp - streaming VPK install (src/sys/vita/loader/vpk.lisp) with a staging area smaller than its members:
;; stored and deflated members larger than the staging area, vpk-same-p on a second install, bad CRC-32 leaving no
;; partial or .new file behind, and a staging-too-small refusal returning FMT-E-SPACE (-6), not FMT-E-FORMAT (-2).
(in-package :sys.vita)

;; ---- simple growable byte buffer (plain simple-array for ctil eval) ----------------------------

(defun t-buf-new (&optional (cap 256))
  (cons (make-array cap :element-type '(unsigned-byte 8) :initial-element 0) 0))

(defun t-buf-push (b byte)
  (let* ((v (car b)) (n (cdr b)) (cap (length v)))
    (when (>= n cap)
      (let ((nv (make-array (* cap 2) :element-type '(unsigned-byte 8) :initial-element 0)))
        (dotimes (i n) (setf (aref nv i) (aref v i)))
        (setf (car b) nv v nv)))
    (setf (aref v n) (logand byte #xFF)
          (cdr b) (+ n 1)))
  b)

(defun t-buf-bytes (b)
  (let* ((v (car b)) (n (cdr b))
         (out (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i n out) (setf (aref out i) (aref v i)))))

;; ---- in-memory host-file and host-fs harness ---------------------------------------------------

(defparameter *t-files* (make-hash-table :test #'equal))
(defparameter *t-fs* (make-hash-table :test #'equal))
(defparameter *t-handles* (make-hash-table))
(defparameter *t-next-h* 10)

(defun t-guest-str (ea len)
  (let ((s (make-string len)))
    (dotimes (i len s)
      (setf (char s i) (code-char (mem-read 8 (wrap 32 (+ ea i))))))))

(defun t-copy-to-guest (vec off ea n)
  (dotimes (i n)
    (mem-write 8 (wrap 32 (+ ea i)) (aref vec (+ off i)))))

(defun t-copy-from-guest (ea n)
  (let ((v (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i n v)
      (setf (aref v i) (mem-read 8 (wrap 32 (+ ea i)))))))

(setf (symbol-function 'lib::host-file-open)
      (lambda (path len)
        (let* ((name (t-guest-str path len))
               (vec (gethash name *t-files*)))
          (if (null vec)
              -1
              (let ((h *t-next-h*))
                (incf *t-next-h*)
                (setf (gethash h *t-handles*) (list :file vec))
                h))))
      (symbol-function 'lib::host-file-size)
      (lambda (h)
        (let ((ent (gethash h *t-handles*)))
          (if ent (length (second ent)) -1)))
      (symbol-function 'lib::host-file-read)
      (lambda (h off ea n)
        (let ((ent (gethash h *t-handles*)))
          (if (null ent)
              -1
              (let* ((vec (second ent))
                     (avail (max 0 (- (length vec) off)))
                     (k (min n avail)))
                (t-copy-to-guest vec off ea k)
                k))))
      (symbol-function 'lib::host-file-close)
      (lambda (h) (remhash h *t-handles*) 0)
      (symbol-function 'host-fs-mkdir)
      (lambda (path len) (declare (ignore path len)) 0)
      (symbol-function 'host-fs-stat)
      (lambda (path len)
        (let ((vec (gethash (t-guest-str path len) *t-fs*)))
          (if vec (length vec) -1)))
      (symbol-function 'host-fs-open)
      (lambda (path len flags)
        (let ((name (t-guest-str path len)))
          (if (/= (logand flags #o100) 0)
              (let ((buf (t-buf-new 4096))
                    (h *t-next-h*))
                (incf *t-next-h*)
                (setf (gethash name *t-fs*) (t-buf-bytes buf)
                      (gethash h *t-handles*) (list :fsw name buf))
                h)
              (let ((vec (gethash name *t-fs*)))
                (if (null vec)
                    -1
                    (let ((h *t-next-h*))
                      (incf *t-next-h*)
                      (setf (gethash h *t-handles*) (list :fsr vec 0))
                      h))))))
      (symbol-function 'host-fs-read)
      (lambda (h ea n)
        (let ((ent (gethash h *t-handles*)))
          (if (or (null ent) (not (eq (first ent) :fsr)))
              -1
              (let* ((vec (second ent))
                     (pos (third ent))
                     (k (min n (max 0 (- (length vec) pos)))))
                (t-copy-to-guest vec pos ea k)
                (setf (third ent) (+ pos k))
                k))))
      (symbol-function 'host-fs-write)
      (lambda (h ea n)
        (let ((ent (gethash h *t-handles*)))
          (if (or (null ent) (not (eq (first ent) :fsw)))
              -1
              (let ((buf (third ent)))
                (dotimes (i n)
                  (t-buf-push buf (mem-read 8 (wrap 32 (+ ea i)))))
                n))))
      (symbol-function 'host-fs-close)
      (lambda (h)
        (let ((ent (gethash h *t-handles*)))
          (when (and ent (eq (first ent) :fsw))
            (setf (gethash (second ent) *t-fs*) (t-buf-bytes (third ent)))))
        (remhash h *t-handles*)
        0)
      (symbol-function 'host-fs-unlink)
      (lambda (path len) (remhash (t-guest-str path len) *t-fs*) 0)
      (symbol-function 'host-fs-replace)
      (lambda (from flen to tlen)
        (let* ((f (t-guest-str from flen))
               (dst (t-guest-str to tlen))
               (vec (gethash f *t-fs*)))
          (if (null vec)
              -1
              (progn
                (remhash f *t-fs*)
                (setf (gethash dst *t-fs*) vec)
                0)))))

;; ---- VPK builder helpers -----------------------------------------------------------------------

(defun t-put-u16 (buf v)
  (t-buf-push buf (logand v #xFF))
  (t-buf-push buf (logand (ash v -8) #xFF)))

(defun t-put-u32 (buf v)
  (dotimes (k 4)
    (t-buf-push buf (logand (ash v (* -8 k)) #xFF))))

(defun t-put-bytes (buf vec)
  (dotimes (i (length vec))
    (t-buf-push buf (aref vec i))))

(defun t-put-str (buf s)
  (dotimes (i (length s))
    (t-buf-push buf (char-code (char s i)))))

(defun t-make-sfo (title)
  (let ((b (t-buf-new 64))
        (n (+ (length title) 1))
        (keys 36)
        (data 48))
    (t-buf-push b 0) (t-put-str b "PSF")
    (t-put-u32 b #x101) (t-put-u32 b keys) (t-put-u32 b data) (t-put-u32 b 1)
    (t-put-u16 b 0) (t-put-u16 b #x0204) (t-put-u32 b n) (t-put-u32 b 16) (t-put-u32 b 0)
    (t-put-str b "TITLE_ID")
    (dotimes (i 4) (t-buf-push b 0))
    (t-put-str b title)
    (dotimes (i (- 16 (length title))) (t-buf-push b 0))
    (t-buf-bytes b)))

(defun t-crc32-vec (vec)
  (let* ((top *stage-top*) (n (length vec)) (ea (stage-alloc (max n 1))))
    (dotimes (i n) (mem-write 8 (wrap 32 (+ ea i)) (aref vec i)))
    (let ((c (crc32 ea n)))
      (setq *stage-top* top)
      c)))

(defun t-deflate-vec (vec)
  (let* ((top *stage-top*) (n (length vec))
         (src (stage-alloc (max n 1)))
         (room (+ n 65536))
         (dst (stage-alloc room)))
    (dotimes (i n) (mem-write 8 (wrap 32 (+ src i)) (aref vec i)))
    (let* ((got (deflate-fixed src n dst room))
           (out (t-copy-from-guest dst got)))
      (setq *stage-top* top)
      out)))

(defun t-make-vpk (entries)
  "ENTRIES: list of (name method raw-vec &optional bad-crc-p raw-payload) -> VPK byte vector"
  (let ((out (t-buf-new 65536))
        (dir (t-buf-new 1024)))
    (dolist (e entries)
      (let* ((name (first e)) (method (second e)) (raw (third e)) (bad (fourth e)) (override (fifth e))
             (payload (or override (if (= method 8) (t-deflate-vec raw) raw)))
             (crc (logxor (t-crc32-vec raw) (if bad 1 0)))
             (off (cdr out))
             (nlen (length name))
             (csize (length payload))
             (usize (length raw)))
        ;; local header
        (t-put-u32 out +zip-local+) (t-put-u16 out 20) (t-put-u16 out 0) (t-put-u16 out method)
        (t-put-u32 out 0) (t-put-u32 out crc) (t-put-u32 out csize) (t-put-u32 out usize)
        (t-put-u16 out nlen) (t-put-u16 out 0) (t-put-str out name) (t-put-bytes out payload)
        ;; central directory entry
        (t-put-u32 dir +zip-entry+) (t-put-u16 dir 20) (t-put-u16 dir 20) (t-put-u16 dir 0)
        (t-put-u16 dir method) (t-put-u32 dir 0) (t-put-u32 dir crc) (t-put-u32 dir csize)
        (t-put-u32 dir usize) (t-put-u16 dir nlen) (t-put-u16 dir 0) (t-put-u16 dir 0)
        (t-put-u16 dir 0) (t-put-u16 dir 0) (t-put-u32 dir 0) (t-put-u32 dir off)
        (t-put-str dir name)))
    (let ((doff (cdr out)) (dbytes (t-buf-bytes dir)) (cnt (length entries)))
      (t-put-bytes out dbytes)
      (t-put-u32 out +zip-end+) (t-put-u16 out 0) (t-put-u16 out 0)
      (t-put-u16 out cnt) (t-put-u16 out cnt) (t-put-u32 out (length dbytes)) (t-put-u32 out doff) (t-put-u16 out 0))
    (t-buf-bytes out)))

(defun t-make-pattern (n seed)
  "N bytes mixing runs, 32 KiB-spanning repeats, and varying bytes so LZ77 exercises window sliding"
  (let ((v (make-array n :element-type '(unsigned-byte 8) :initial-element 0)) (s seed))
    (dotimes (i n v)
      (setq s (logand (+ (* s 1103515245) 12345) #x7FFFFFFF))
      (setf (aref v i)
            (cond ((and (>= i 40000) (< (mod i 1024) 256)) (aref v (- i 30000)))
                  ((< (mod i 512) 64) (logand (+ seed (ash i -9)) #xFF))
                  (t (logand (ash s -16) #xFF)))))))

(defun t-vec-equal (a b)
  (and (not (null a)) (not (null b)) (= (length a) (length b))
       (loop for i below (length a) always (= (aref a i) (aref b i)))))

(defun t-run-install (vpk-name stage-budget)
  "run VPK-INSTALL on VPK-NAME with only STAGE-BUDGET bytes free in the staging area -> return value"
  (let* ((saved *stage-top*)
         (end (+ (the u64 stage-base) stage-size))
         (p (stage-alloc (+ (length vpk-name) 1)))
         (out (stage-alloc 64)))
    (dotimes (i (length vpk-name)) (mem-write 8 (wrap 32 (+ p i)) (char-code (char vpk-name i))))
    (setq *stage-top* (wrap 32 (- end stage-budget)))
    (let ((r (vpk-install p (length vpk-name) out)))
      (setq *stage-top* saved)
      r)))

;; ---- test cases --------------------------------------------------------------------------------

(setq *fmt-verbose* 0)
(stage-reset)

;; 160 KiB payloads (larger than the 96 KiB staging budget below)
(defparameter *t-sfo* (t-make-sfo "TEST00009"))
(defparameter *t-stored* (t-make-pattern 163840 17))
(defparameter *t-deflated* (t-make-pattern 163840 99))

(setf (gethash "good.vpk" *t-files*)
      (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                        (list "rom/big_stored.bin" 0 *t-stored*)
                        (list "rom/big_deflated.bin" 8 *t-deflated*))))
(setf (gethash "bad_stored.vpk" *t-files*)
      (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                        (list "rom/big_stored.bin" 0 *t-stored* t))))
(setf (gethash "bad_deflated.vpk" *t-files*)
      (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                        (list "rom/big_deflated.bin" 8 *t-deflated* t))))

;; 1. First install with 96 KiB staging (< 160 KiB stored and deflated members)
(clrhash *t-fs*)
(let ((r (t-run-install "good.vpk" (* 96 1024))))
  (format t "install(96KiB): r=~D written=~D same=~D stored-ok=~A deflated-ok=~A~%"
          r *vpk-written* *vpk-same*
          (t-vec-equal (gethash "/vita/ux0/app/TEST00009/rom/big_stored.bin" *t-fs*) *t-stored*)
          (t-vec-equal (gethash "/vita/ux0/app/TEST00009/rom/big_deflated.bin" *t-fs*) *t-deflated*)))

;; 2. Second install with 96 KiB staging: vpk-same-p verifies both 160 KiB files in pieces
(let ((r (t-run-install "good.vpk" (* 96 1024))))
  (format t "again(96KiB): r=~D written=~D same=~D~%" r *vpk-written* *vpk-same*))

;; 3. Bad CRC-32 on 160 KiB stored member: fails with FMT-E-FORMAT, no partial or .new left behind
(clrhash *t-fs*)
(let ((r (t-run-install "bad_stored.vpk" (* 96 1024))))
  (format t "bad-stored: r=~D dest=~A tmp=~A~%"
          r
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_stored.bin" *t-fs*)))
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_stored.bin.new" *t-fs*)))))

;; 4. Bad CRC-32 on 160 KiB deflated member: fails with FMT-E-FORMAT, no partial or .new left behind
(clrhash *t-fs*)
(let ((r (t-run-install "bad_deflated.vpk" (* 96 1024))))
  (format t "bad-deflated: r=~D dest=~A tmp=~A~%"
          r
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_deflated.bin" *t-fs*)))
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_deflated.bin.new" *t-fs*)))))

;; 5. Staging area too small for streaming inflate (16 KiB < 34 KiB minimum): returns FMT-E-SPACE (-6), not FMT-E-FORMAT (-2)
(clrhash *t-fs*)
(let ((r (t-run-install "good.vpk" (* 16 1024))))
  (format t "tiny-stage(16KiB): r=~D is-space=~A dest=~A tmp=~A~%"
          r (= r fmt-e-space)
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_deflated.bin" *t-fs*)))
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/big_deflated.bin.new" *t-fs*)))))

;; 6. Temp-file collision avoidance: archive containing both foo.new and foo (and pre-existing foo.new on error)
(defparameter *t-foo* (t-make-pattern 4096 31))
(defparameter *t-foo-new* (t-make-pattern 2048 73))
(setf (gethash "collide.vpk" *t-files*)
      (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                        (list "rom/foo.new" 0 *t-foo-new*)
                        (list "rom/foo" 8 *t-foo*))))
(setf (gethash "collide_bad.vpk" *t-files*)
      (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                        (list "rom/foo" 8 *t-foo* t))))

(clrhash *t-fs*)
(let ((r (t-run-install "collide.vpk" (* 96 1024))))
  (format t "collide-ok: r=~D foo-ok=~A foo-new-ok=~A tmp0=~A~%"
          r
          (t-vec-equal (gethash "/vita/ux0/app/TEST00009/rom/foo" *t-fs*) *t-foo*)
          (t-vec-equal (gethash "/vita/ux0/app/TEST00009/rom/foo.new" *t-fs*) *t-foo-new*)
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo.new.0" *t-fs*)))))

(clrhash *t-fs*)
(setf (gethash "/vita/ux0/app/TEST00009/rom/foo.new" *t-fs*) *t-foo-new*)
(let ((r (t-run-install "collide_bad.vpk" (* 96 1024))))
  (format t "collide-bad: r=~D foo=~A foo-new-intact=~A tmp0=~A~%"
          r
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo" *t-fs*)))
          (t-vec-equal (gethash "/vita/ux0/app/TEST00009/rom/foo.new" *t-fs*) *t-foo-new*)
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo.new.0" *t-fs*)))))

;; 7. Compressed byte count mismatch on deflated member (trailing garbage and truncated stream)
(let* ((good-comp (t-deflate-vec *t-foo*))
       (trailing (let ((v (make-array (+ (length good-comp) 16) :element-type '(unsigned-byte 8) :initial-element #xAA)))
                   (dotimes (i (length good-comp) v) (setf (aref v i) (aref good-comp i)))))
       (trunc (let ((v (make-array (- (length good-comp) 8) :element-type '(unsigned-byte 8) :initial-element 0)))
                (dotimes (i (length v) v) (setf (aref v i) (aref good-comp i))))))
  (setf (gethash "trailing_comp.vpk" *t-files*)
        (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                          (list "rom/foo" 8 *t-foo* nil trailing)))
        (gethash "trunc_comp.vpk" *t-files*)
        (t-make-vpk (list (list "sce_sys/param.sfo" 8 *t-sfo*)
                          (list "rom/foo" 8 *t-foo* nil trunc)))))

(clrhash *t-fs*)
(let ((r (t-run-install "trailing_comp.vpk" (* 96 1024))))
  (format t "trailing-comp: r=~D is-inflate=~A dest=~A tmp=~A~%"
          r (= r fmt-e-inflate)
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo" *t-fs*)))
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo.new" *t-fs*)))))

(clrhash *t-fs*)
(let ((r (t-run-install "trunc_comp.vpk" (* 96 1024))))
  (format t "trunc-comp: r=~D is-inflate=~A dest=~A tmp=~A~%"
          r (= r fmt-e-inflate)
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo" *t-fs*)))
          (not (null (gethash "/vita/ux0/app/TEST00009/rom/foo.new" *t-fs*)))))
