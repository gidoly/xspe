;;;; file.lisp - the files: NT paths on the host, the file objects, their I/O.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A file object is a handle of kind +OBJ-FILE+ (object.lisp) whose payload is a slot of the
;;;; arrays below. Its host path is kept in guest memory (a pool of vm-alloc regions) with its
;;;; length. Its host file is open for reading (HOST-FILE-OPEN) or for reading and writing
;;;; (HOST-FILE-OPEN-RW, HOST-FILE-CREATE). A directory has no host file: its entries are the
;;;; HOST-FILE-DIRENT ones. A file under a --dll-dir, or opened from such a file, is read only.
;;;;
;;;; NT path to host path ([WINESRC] dlls/ntdll/unix/file.c, nt_to_unix_file_name, facts):
;;;; - \??\ or \DosDevices\ is removed; C: (any case) is the program's directory;
;;;; - \windows\NAME and \windows\system32\NAME look for NAME in each --dll-dir (read only);
;;;; - any other name of the C: drive is relative to the program's directory;
;;;; - each component is looked up in its host directory, case ignored, and takes the disk's name;
;;;; - anything else (\Device\..., another drive) is an object path: STATUS_OBJECT_PATH_NOT_FOUND.
;;;;
;;;; Gaps: the host has no file times (every time is +FIXED-FILETIME+); byte-range locks are not
;;;; implemented; a name is ASCII (a byte above 7Fh is one UTF-16 unit of that value); the I/O is
;;;; synchronous, so nothing is pending to cancel and a flush has nothing to write.

(in-package :os.win32)

;;; ---- the state ----------------------------------------------------------------------------------

(defconstant +file-max+ 512)
(defconstant +fixed-filetime+ #x01D0000000000000)   ; gap: the host has no file times
(defconstant +fo-none+ #xFFFFFFFF)                  ; no host file (a directory)
(defconstant +fo-console+ #xFFFFFFFE)               ; the kit's console (a standard handle's)
(defconstant +fo-chunk+ #x100000)                   ; a region of the path pool

;; the scratch: offsets from +FILE-SCRATCH+ (the buffer area of layout.lisp, 40000h to 5FFFFh)
(defconstant +file-scratch+ (+ +buf-base+ #x40000))
(defconstant +fs-u8+ +file-scratch+)                ; the NT name as UTF-8 (4000h bytes)
(defconstant +fs-name+ (+ +file-scratch+ #x4000))   ; a directory entry's name (100h bytes)
(defconstant +fs-out+ (+ +file-scratch+ #x10000))   ; the host path (10000h bytes): the path functions' DST
(defconstant +fs-args+ (+ +file-scratch+ #x20000))  ; an --dll-dir item (arg-item: its dst and 400h more)
(defconstant +fs-zero+ (+ +file-scratch+ #x21000))  ; zeros for a file's growth (1000h bytes)

(declaim (type (simple-array u8 (#.+file-max+)) *fo-used* *fo-dir* *fo-ro* *fo-delete*)
         (type (simple-array u32 (#.+file-max+)) *fo-host* *fo-plen* *fo-access* *fo-options*
               *fo-dpos* *fo-mlen*)
         (type (simple-array u64 (#.+file-max+)) *fo-pos* *fo-path* *fo-mask*)
         (type (simple-array u8 (32)) *file-said*)
         (type u64 *fo-pool-top* *fo-pool-end* *fs-info*)
         (type u32 *nt-ro* *nt-found* *nt-dir* *fs-nlen* *fs-isdir*)
         (type s64 *fs-size*))
(defparameter *fo-used* (make-array +file-max+ :element-type 'u8 :initial-element 0))
(defparameter *fo-dir* (make-array +file-max+ :element-type 'u8 :initial-element 0))
(defparameter *fo-ro* (make-array +file-max+ :element-type 'u8 :initial-element 0))
(defparameter *fo-delete* (make-array +file-max+ :element-type 'u8 :initial-element 0))
(defparameter *fo-host* (make-array +file-max+ :element-type 'u32 :initial-element +fo-none+))
(defparameter *fo-plen* (make-array +file-max+ :element-type 'u32 :initial-element 0))
(defparameter *fo-access* (make-array +file-max+ :element-type 'u32 :initial-element 0))
(defparameter *fo-options* (make-array +file-max+ :element-type 'u32 :initial-element 0))
(defparameter *fo-dpos* (make-array +file-max+ :element-type 'u32 :initial-element 0))
(defparameter *fo-mlen* (make-array +file-max+ :element-type 'u32 :initial-element 0))
(defparameter *fo-mask* (make-array +file-max+ :element-type 'u64 :initial-element 0))   ; the pool address of a pattern
(defparameter *fo-pos* (make-array +file-max+ :element-type 'u64 :initial-element 0))
(defparameter *fo-path* (make-array +file-max+ :element-type 'u64 :initial-element 0))
(defparameter *file-said* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *fo-pool-top* 0)
(defparameter *fo-pool-end* 0)
(defparameter *fs-info* 0)                ; the information of the last call here (IO_STATUS_BLOCK's)
(defparameter *nt-ro* 0)                  ; the last path: a read-only file (under a --dll-dir)
(defparameter *nt-found* 0)               ; the last path: its last component exists
(defparameter *nt-dir* 0)                 ; the last path: its last component is a directory
(defparameter *fs-nlen* 0)                ; the directory entry of the listing: its name's length
(defparameter *fs-isdir* 0)
(defparameter *fs-size* 0)

(defun file-reset ()
  "a new process: no file object is open"
  (dotimes (i +file-max+) (setf (aref *fo-used* i) 0))
  nil)

;; say the text once (one id of *FILE-SAID* per call site)
(defmacro file-say-once (id &rest items)
  `(when (= (aref *file-said* ,id) 0)
     (setf (aref *file-said* ,id) 1)
     (say 0 ,@items)))

;; say the items once, then the status (an unsupported call: STATUS_NOT_IMPLEMENTED or _NOT_SUPPORTED)
(defmacro file-refuse (id status &rest items)
  `(progn (file-say-once ,id ,@items) ,status))

(defun file-pool-put (src n)
  "N bytes at SRC kept in the path pool -> their guest address, 0 when no memory is left. The pool is
   vm-alloc regions, so its addresses may be above 4 GiB (nt/vm.lisp)"
  (declare (type u32 src) (type u64 n))
  (let ((ok 1))
    (declare (type u32 ok))
    (when (> (+ *fo-pool-top* n) *fo-pool-end*)
      (let* ((size (max +fo-chunk+ n)) (base (vm-alloc size)))
        (declare (type u64 size base))
        (if (= base 0)
            (setq ok 0)
            (setq *fo-pool-top* base *fo-pool-end* (+ base size)))))
    (if (= ok 0)
        0
        (let ((at *fo-pool-top*))
          (declare (type u64 at))
          (guest-move at src n)
          (setq *fo-pool-top* (+ at n))
          at))))

(defun file-stage-copy (src n)
  "N bytes at SRC (a guest address of any size, a pool path) copied into the staging area, so a host call reads
   them at a low address -> the staging address, 0 when the area is full. The caller sets *STAGE-TOP* back, as
   Horizon's file-read does (src/os/horizon/fs/files.lisp, FILE-READ)"
  (declare (type u64 src) (type u32 n))
  (let ((buf (stage-alloc n)))
    (declare (type u32 buf))
    (if (= buf 0) 0 (progn (guest-move buf src n) buf))))

(defun file-new ()
  "a free file object's slot (now in use), +FILE-MAX+ when none is free"
  (let ((s +file-max+))
    (declare (type u32 s))
    (dotimes (i +file-max+)
      (when (and (= s +file-max+) (= (aref *fo-used* i) 0))
        (setq s i)
        (setf (aref *fo-used* i) 1)))
    s))

(defun file-of (h)
  "the slot of the file object handle H, +FILE-MAX+ when H names no file object"
  (declare (type u64 h))
  (if (= (obj-kind h) +obj-file+)
      (let ((s (obj-payload h))) (if (< s +file-max+) s +file-max+))
      +file-max+))

;; the contract of the object table (object.lisp's OBJ-RELEASE) and of the section code (vm.lisp)
(defun file-release (payload)
  "the last handle of the file object PAYLOAD ended: its host file closed, a pending delete done"
  (declare (type u32 payload))
  (when (and (< payload +file-max+) (= (aref *fo-used* payload) 1))
    (when (and (/= (aref *fo-host* payload) +fo-none+) (/= (aref *fo-host* payload) +fo-console+))
      (host-file-close (aref *fo-host* payload)))
    (when (and (= (aref *fo-delete* payload) 1) (= (aref *fo-dir* payload) 0))
      (let* ((top *stage-top*)
             (plen (aref *fo-plen* payload))
             (p (file-stage-copy (aref *fo-path* payload) plen)))
        (declare (type u32 top plen p))
        (when (/= p 0) (host-file-remove p plen))
        (setq *stage-top* top)))
    (setf (aref *fo-used* payload) 0))
  nil)

(defun file-host-path (payload dst)
  "the host path of the file object PAYLOAD written at DST -> its length, 0 when none"
  (declare (type u32 payload dst))
  (if (and (< payload +file-max+) (= (aref *fo-used* payload) 1))
      (let ((n (aref *fo-plen* payload)))
        (guest-move dst (aref *fo-path* payload) n)
        n)
      0))

;;; ---- a host file's bytes at any guest address -------------------------------------------------

;; a piece of a file through the staging area: the size Horizon moves at a time (fs-chunk, files.lisp)
(defconstant +file-piece+ #x10000)

(defun file-direct-p (ea n)
  "1 when the N bytes at EA are all below 4 GiB: the host reads or writes them at EA itself"
  (declare (type u64 ea n))
  (if (and (< ea #x100000000) (<= (+ ea n) #x100000000)) 1 0))

(defun file-read-guest (h off ea n)
  "N bytes of the host file H at byte OFF into the guest at EA, at any address (a program's buffer, a region
   above 4 GiB). Below 4 GiB the host reads at EA; otherwise a piece at a time through the staging area, copied
   to EA, as Horizon's FILE-READ does (src/os/horizon/fs/files.lisp) -> the bytes read (fewer at the end of the
   file), a negative HOST-FILE- code. *STAGE-TOP* is set back"
  (declare (type u32 h) (type u64 off ea n))
  (if (= (file-direct-p ea n) 1)
      (host-file-read h off ea (wrap 32 n))
      (let ((top *stage-top*) (buf (stage-alloc +file-piece+)) (end n) (done 0) (got 0))
        (declare (type u32 top buf) (type u64 end done) (type s64 got))
        (if (= buf 0)
            (progn (say 0 "win32: a file transfer past 4 GiB found the staging area full: an I/O error")
                   (setq got host-file-eio))
            (loop while (and (< done end) (>= got 0)) do
              (let* ((k (min +file-piece+ (- end done)))
                     (g (host-file-read h (+ off done) buf (wrap 32 k))))
                (declare (type u64 k) (type s64 g))
                (cond ((< g 0) (setq got g))
                      ((= g 0) (setq end done))
                      (t (guest-move (+ ea done) buf (wrap 64 g))
                         (setq done (+ done g)))))))
        (setq *stage-top* top)
        (if (< got 0) got done))))

(defun file-write-guest (h off ea n)
  "N bytes of the guest at EA, at any address, into the host file H at byte OFF. Below 4 GiB the host writes at
   EA; otherwise a piece at a time, copied through the staging area, as Horizon's FILE-WRITE does
   (src/os/horizon/fs/files.lisp) -> the bytes written (fewer when the host fails), a negative HOST-FILE- code.
   *STAGE-TOP* is set back"
  (declare (type u32 h) (type u64 off ea n))
  (if (= (file-direct-p ea n) 1)
      (host-file-write h off ea (wrap 32 n))
      (let ((top *stage-top*) (buf (stage-alloc +file-piece+)) (done 0) (got 0))
        (declare (type u32 top buf) (type u64 done) (type s64 got))
        (if (= buf 0)
            (progn (say 0 "win32: a file transfer past 4 GiB found the staging area full: an I/O error")
                   (setq got host-file-eio))
            (loop while (and (< done n) (>= got 0)) do
              (let* ((k (min +file-piece+ (- n done))))
                (declare (type u64 k))
                (guest-move buf (+ ea done) k)
                (let ((g (host-file-write h (+ off done) buf (wrap 32 k))))
                  (declare (type s64 g))
                  (cond ((/= g k) (setq got (if (< g 0) g host-file-eio)))
                        (t (setq done (+ done k))))))))
        (setq *stage-top* top)
        (if (< got 0) got done))))

;;; ---- NT names: UTF-8 and the components -----------------------------------------------------

;; the ASCII literal S at the bytes of +FS-U8+ from START to END, case ignored (a macro: S is a literal)
(defmacro u8-lit-ci (start end s)
  (let ((a (gensym "A")))
    `(let ((,a ,start))
       (and (= (- ,end ,a) ,(length s))
            ,@(loop for c across s for k from 0
                    collect `(= (upcase8 (mem-read 8 (+ +fs-u8+ ,a ,k)))
                                ,(char-code (char-upcase c))))))))

;; the ASCII literal S at byte AT of +FS-U8+, below N8, case ignored
(defmacro u8-prefix-ci (at n8 s)
  (let ((a (gensym "A")))
    `(let ((,a ,at))
       (and (<= (+ ,a ,(length s)) ,n8) (u8-lit-ci ,a (+ ,a ,(length s)) ,s)))))

(defun u8-at (i)
  "byte I of the NT name in UTF-8"
  (declare (type u32 i))
  (mem-read 8 (+ +fs-u8+ i)))

(defun u8-comp-end (p n8)
  "the end of the component that starts at P: the next separator (\\) or N8"
  (declare (type u32 p n8))
  (let ((e p))
    (declare (type u32 e))
    (loop while (and (< e n8) (/= (u8-at e) 92)) do (setq e (+ e 1)))
    e))

(defun u8-skip-seps (p n8)
  "P past the separators (\\) at P"
  (declare (type u32 p n8))
  (let ((q p))
    (declare (type u32 q))
    (loop while (and (< q n8) (= (u8-at q) 92)) do (setq q (+ q 1)))
    q))

(defun nt-utf8 (wbuf wlen)
  "the WLEN bytes of UTF-16 at WBUF as UTF-8 at +FS-U8+ -> the length, -1 when it does not fit"
  (declare (type u64 wbuf) (type u32 wlen))
  (let ((n 0) (i 0) (c 0) (units (ash wlen -1)) (bad 0))
    (declare (type u32 n i c units bad))
    (loop while (and (< i units) (= bad 0)) do
      (setq c (mem-read 16 (+ wbuf (* 2 i)) :le))
      (cond ((> (+ n 3) #x4000) (setq bad 1))
            ((< c #x80)
             (mem-write 8 (+ +fs-u8+ n) c)
             (setq n (+ n 1)))
            ((< c #x800)
             (mem-write 8 (+ +fs-u8+ n) (wrap 8 (logior #xC0 (ash c -6))))
             (mem-write 8 (+ +fs-u8+ n 1) (wrap 8 (logior #x80 (logand c #x3F))))
             (setq n (+ n 2)))
            (t
             (mem-write 8 (+ +fs-u8+ n) (wrap 8 (logior #xE0 (ash c -12))))
             (mem-write 8 (+ +fs-u8+ n 1) (wrap 8 (logior #x80 (logand (ash c -6) #x3F))))
             (mem-write 8 (+ +fs-u8+ n 2) (wrap 8 (logior #x80 (logand c #x3F))))
             (setq n (+ n 3))))
      (setq i (+ i 1)))
    (if (= bad 1) -1 n)))

(defun file-name-eq (cs n)
  "the N bytes of +FS-U8+ at CS equal the entry name at +FS-NAME+, case ignored (ASCII) -> 1 or 0"
  (declare (type u32 cs n))
  (let ((eq 1))
    (declare (type u32 eq))
    (dotimes (i n)
      (when (/= (upcase8 (mem-read 8 (+ +fs-name+ i))) (upcase8 (u8-at (+ cs i))))
        (setq eq 0)))
    eq))

(defun u8-comp-bad-p (cs ce)
  "1 when +FS-U8+ CS..CE contains a '/' or NUL byte (unsafe to append to a POSIX host path)"
  (declare (type u32 cs ce))
  (let ((i cs) (bad 0))
    (declare (type u32 i bad))
    (loop while (and (< i ce) (= bad 0)) do
      (let ((c (u8-at i)))
        (declare (type u32 c))
        (when (or (= c 0) (= c 47)) (setq bad 1)))
      (setq i (+ i 1)))
    bad))

(defun nt-dll-name (p n8)
  "the start of NAME in the DLL form \\windows\\NAME or \\windows\\system32\\NAME, the separators from P on;
   -1 when the name is not that form"
  (declare (type u32 p n8))
  (let* ((s1 (u8-skip-seps p n8)) (e1 (u8-comp-end s1 n8)) (s2 (u8-skip-seps e1 n8))
         (e2 (u8-comp-end s2 n8)) (r -1) (re 0))
    (declare (type u32 s1 e1 s2 e2 re) (type s32 r))
    (when (u8-lit-ci s1 e1 "windows")
      (cond ((and (< s2 n8) (u8-lit-ci s2 e2 "system32"))
             (let* ((s3 (u8-skip-seps e2 n8)) (e3 (u8-comp-end s3 n8)))
               (declare (type u32 s3 e3))
               (when (and (< s3 n8) (>= (u8-skip-seps e3 n8) n8))
                 (setq r s3 re e3))))
            ((and (< s2 n8) (>= (u8-skip-seps e2 n8) n8))
             (setq r s2 re e2))))
    (when (>= r 0)
      (let ((rl (- re (wrap 32 r))))
        (declare (type u32 rl))
        (when (or (= rl 0)
                  (= (u8-comp-bad-p (wrap 32 r) re) 1)
                  (and (= rl 1) (= (u8-at (wrap 32 r)) 46))
                  (and (= rl 2) (= (u8-at (wrap 32 r)) 46) (= (u8-at (+ (wrap 32 r) 1)) 46)))
          (setq r -1))))
    r))

(defun nt-find (dst dl cs ce)
  "the entry of the host directory at DST (DL bytes) named by +FS-U8+ CS..CE, case ignored: its disk
   name is appended to DST -> the new length, -1 when there is none. *NT-DIR* 1 for a directory"
  (declare (type u32 dst dl cs ce))
  (let* ((clen (- ce cs)) (idx 0) (r (host-file-dirent dst dl 0 +fs-name+ 255)) (found -1))
    (declare (type u32 clen idx) (type s32 r found))
    (loop while (and (>= r 0) (< found 0)) do
      (let ((nlen (logand r #xFFFF)))
        (declare (type u32 nlen))
        (when (and (= nlen clen) (= (file-name-eq cs clen) 1))
          (mem-write 8 (+ dst dl) 47)
          (guest-move (+ dst dl 1) +fs-name+ nlen)
          (setq found (+ dl 1 nlen))
          (setq *nt-dir* (if (>= r #x10000) 1 0))))
      (setq idx (+ idx 1))
      (setq r (host-file-dirent dst dl idx +fs-name+ 255)))
    found))

(defun nt-walk (dst p n8 dl)
  "the components of +FS-U8+ from P on, found under the host directory at DST (DL bytes), appended to DST
   -> the length. *NT-FOUND* 1 when the last one exists; 0 when only the last one is missing (its name
   is appended as written). -1 when a directory on the way is missing or is a file, -2 when '..' or a
   symbolic link escapes below DL, -4 when a component holds '/' or NUL"
  (declare (type u32 dst p n8 dl))
  (let ((s (u8-skip-seps p n8)) (cur dl) (res 0) (e 0) (nx 0) (r 0) (stop 0))
    (declare (type u32 s cur e nx stop) (type s32 res r))
    (setq *nt-found* 1 *nt-dir* 1)
    (loop while (and (< s n8) (= stop 0)) do
      (setq e (u8-comp-end s n8))
      (setq nx (u8-skip-seps e n8))
      (let ((clen (- e s)))
        (declare (type u32 clen))
        (cond ((= (u8-comp-bad-p s e) 1)
               (setq *nt-found* 0 *nt-dir* 0 res -4 stop 1))
              ((and (= clen 1) (= (u8-at s) 46))
               nil)
              ((and (= clen 2) (= (u8-at s) 46) (= (u8-at (+ s 1)) 46))
               (if (<= cur dl)
                   (setq *nt-found* 0 *nt-dir* 0 res -2 stop 1)
                   (progn
                     (loop while (and (> cur dl) (/= (mem-read 8 (+ dst (- cur 1))) 47)) do
                       (setq cur (- cur 1)))
                     (when (> cur dl) (setq cur (- cur 1)))
                     (setq *nt-found* 1 *nt-dir* 1))))
              (t
               (setq r (nt-find dst cur s e))
               (cond ((>= r 0)
                      (cond ((= (host-file-confined-p dst dl dst (wrap 32 r)) 0)
                             (setq *nt-found* 0 *nt-dir* 0 res -2 stop 1))
                            (t
                             (when (and (< nx n8) (= *nt-dir* 0))
                               (setq res -1 stop 1))
                             (setq cur (wrap 32 r)))))
                     ((>= nx n8)
                      (mem-write 8 (+ dst cur) 47)
                      (guest-move (+ dst cur 1) (+ +fs-u8+ s) clen)
                      (setq cur (+ cur 1 clen))
                      (if (= (host-file-confined-p dst dl dst cur) 0)
                          (setq *nt-found* 0 *nt-dir* 0 res -2 stop 1)
                          (setq *nt-found* 0 *nt-dir* 0 stop 1)))
                     (t (setq res -1 stop 1))))))
      (setq s nx))
    (when (and (>= res 0) (= (host-file-confined-p dst dl dst cur) 0))
      (setq *nt-found* 0 *nt-dir* 0 res -2))
    (if (< res 0) res cur)))

(defun dll-item (k)
  "the --dll-dir item K (from 0), in +FS-ARGS+ -> its length, -1 when there is none"
  (declare (type u32 k))
  (if (= *opt-dll-dir* #xFFFFFFFF) -1 (arg-item *opt-dll-dir* k 58 +fs-args+)))

(defun nt-dll-find (dst dn n8)
  "the NAME of the DLL form (+FS-U8+ from DN to N8, trailing separators stripped) in the --dll-dirs, in order:
   the path at DST -> its length. When no directory has it: the first directory's path with the name,
   *NT-FOUND* 0. -1 when there is no --dll-dir. Always read only"
  (declare (type u32 dst dn n8))
  (let ((de (u8-comp-end dn n8)) (k 0) (n (dll-item 0)) (r -1))
    (declare (type u32 de k) (type s32 n r))
    (loop while (and (>= n 0) (< r 0)) do
      (when (> n 0)
        (guest-move dst +fs-args+ n)
        (setq r (nt-find dst n dn de))
        (when (and (>= r 0) (= (host-file-confined-p dst (wrap 32 n) dst (wrap 32 r)) 0))
          (setq r -1)))
      (setq k (+ k 1))
      (when (< r 0) (setq n (dll-item k))))
    (cond ((>= r 0)
           (setq *nt-found* 1 *nt-ro* 1)
           r)
          (t
           (let ((n0 (dll-item 0)))
             (declare (type s32 n0))
             (if (<= n0 0)
                 -1
                 (progn
                   (guest-move dst +fs-args+ n0)
                   (mem-write 8 (+ dst n0) 47)
                   (guest-move (+ dst n0 1) (+ +fs-u8+ dn) (- de dn))
                   (if (= (host-file-confined-p dst (wrap 32 n0) dst (wrap 32 (+ n0 1 (- de dn)))) 0)
                       -2
                       (progn
                         (setq *nt-found* 0 *nt-dir* 0 *nt-ro* 1)
                         (+ n0 1 (- de dn)))))))))))

(defun nt-path-to-host (wbuf wlen dst)
  "the NT path of WLEN bytes of UTF-16 at WBUF as a host path, UTF-8, at DST -> its length (*NT-FOUND* and
   *NT-DIR* tell the last component's state; *NT-RO* 1 for a --dll-dir file). -1 a directory on the way is
   missing or a file, -2 an object path (\\Device\\..., another drive, or an escape), -4 a name too long"
  (declare (type u64 wbuf) (type u32 wlen dst))
  (let ((n8 (nt-utf8 wbuf wlen)) (p 0) (pre 0) (r -4))
    (declare (type s32 n8 r) (type u32 p pre))
    (setq *nt-ro* 0 *nt-found* 0 *nt-dir* 0)
    (when (>= n8 0)
      (cond ((u8-prefix-ci 0 n8 "\\??\\") (setq p 4 pre 1))
            ((u8-prefix-ci 0 n8 "\\DosDevices\\") (setq p 12 pre 1)))
      (cond ((and (<= (+ p 2) n8) (= (u8-at (+ p 1)) 58))
             (cond ((or (= (u8-at p) 67) (= (u8-at p) 99))
                    (setq p (+ p 2))
                    (if (and (< p n8) (/= (u8-at p) 92))
                        (setq r -2)
                        (let ((dn (nt-dll-name p n8)))
                          (declare (type s32 dn))
                          (cond ((>= dn 0) (setq r (nt-dll-find dst dn n8)))
                                ((= *prog-dir-len* 0) (setq r -2))
                                (t
                                 (guest-move dst *prog-path* *prog-dir-len*)
                                 (setq r (nt-walk dst p n8 *prog-dir-len*)))))))
                   (t (setq r -2))))
            ((= pre 1) (setq r -2))
            ((and (< p n8) (= (u8-at p) 92)) (setq r -2))
            ((= *prog-dir-len* 0) (setq r -2))
            (t
             (guest-move dst *prog-path* *prog-dir-len*)
             (setq r (nt-walk dst 0 n8 *prog-dir-len*)))))
    (when (= r -2)
      (file-say-once 0 "win32: an object path is not a file, so not found: " (text +fs-u8+ (wrap 32 n8))))
    r))

(defun file-root-path (root wbuf wlen dst)
  "the relative NT name of WLEN bytes of UTF-16 at WBUF under the file object ROOT, its host path at DST:
   the result of NT-PATH-TO-HOST. -1 when ROOT is no file object"
  (declare (type u64 root wbuf) (type u32 wlen dst))
  (let* ((slot (file-of root)) (n8 (nt-utf8 wbuf wlen)) (r -1))
    (declare (type u32 slot) (type s32 n8 r))
    (setq *nt-ro* 0 *nt-found* 0 *nt-dir* 0)
    (cond ((>= slot +file-max+) (setq r -1))
          ((or (= (aref *fo-dir* slot) 0) (= (aref *fo-plen* slot) 0)) (setq r -1))
          ((< n8 0) (setq r -4))
          ((and (> n8 0) (= (u8-at 0) 92)) (setq r -4))
          (t
           (setq *nt-ro* (aref *fo-ro* slot))
           (guest-move dst (aref *fo-path* slot) (aref *fo-plen* slot))
           (setq r (nt-walk dst 0 n8 (aref *fo-plen* slot)))))
    r))

(defun file-oa-path (oa dst)
  "the host path of the name of OBJECT_ATTRIBUTES OA (relative to its RootDirectory's file object) at DST:
   the result of NT-PATH-TO-HOST, -4 when the object has no name"
  (declare (type u64 oa))
  (let ((name (oa-name oa)) (root (oa-root oa)) (r -4))
    (declare (type s32 r))
    (cond ((= name 0) (setq r -4))
          ((= root 0)
           (setq r (nt-path-to-host (ustr-buf name) (wrap 32 (ustr-len name)) dst)))
          (t
           (setq r (file-root-path root (ustr-buf name) (wrap 32 (ustr-len name)) dst))))
    r))

(defun file-path-status (r)
  "the NTSTATUS of a path that NT-PATH-TO-HOST refused (-1, -2 or -4)"
  (declare (type s32 r))
  (cond ((= r -4) +status-object-name-invalid+)
        (t +status-object-path-not-found+)))

(defun file-wants-write (access)
  "1 when the ACCESS mask asks to write (FILE_WRITE_DATA, FILE_APPEND_DATA, GENERIC_WRITE, GENERIC_ALL)"
  (declare (type u32 access))
  (if (or (/= (logand access #x50000006) 0) (/= (logand access #x10000000) 0)) 1 0))

(defun file-attr-bits (isdir ro)
  "the FILE_ATTRIBUTE_ bits of an object (a directory, a read-only file)"
  (declare (type u32 isdir ro))
  (cond ((= isdir 1) (logior #x10 (if (= ro 1) 1 0)))
        ((= ro 1) 1)
        (t #x80)))

;;; ---- the path's file object: open and create (NtCreateFile, NtOpenFile) -----------------------

(defun file-open (handle-out access oa io disp options)
  "NtCreateFile and NtOpenFile: the object OA names, opened (DISP: FILE_SUPERSEDE .. FILE_OVERWRITE_IF) with
   ACCESS and OPTIONS (FILE_DIRECTORY_FILE, FILE_NON_DIRECTORY_FILE, FILE_DELETE_ON_CLOSE): its handle at
   HANDLE-OUT, IO's status and information set -> the status. [WINESRC] dlls/ntdll/unix/file.c, NtCreateFile"
  (declare (type u64 handle-out oa io) (type u32 access disp options))
  (if (= (pipe-name-p oa) 1)
      (pipe-open handle-out access oa io)
      (file-open-path handle-out access oa io disp options)))

(defun file-open-path (handle-out access oa io disp options)
  "FILE-OPEN of a name that is not a pipe's: a host file or directory"
  (declare (type u64 handle-out oa io) (type u32 access disp options))
  (let ((st 0) (info 0) (plen -1) (act -1) (ro 0) (found 0) (isdir 0) (want-dir 0) (no-dir 0)
        (hn +fo-none+) (slot +file-max+) (h2 0) (pa 0))
    (declare (type u32 st info found isdir want-dir no-dir hn slot h2 ro) (type u64 pa) (type s32 plen act))
    (setq want-dir (if (/= (logand options 1) 0) 1 0))
    (setq no-dir (if (/= (logand options #x40) 0) 1 0))
    (cond ((> disp 5) (setq st +status-invalid-parameter+))
          ((= oa 0) (setq st +status-object-name-invalid+))
          (t (setq plen (file-oa-path oa +fs-out+))))
    (when (and (= st 0) (< plen 0))
      (setq st (file-path-status plen)))
    (when (= st 0)
      (setq ro *nt-ro* found *nt-found* isdir *nt-dir*)
      (cond ((and (= found 1) (= isdir 1) (= no-dir 1)) (setq st +status-file-is-a-directory+))
            ((and (= found 1) (= isdir 0) (= want-dir 1)) (setq st +status-not-a-directory+))
            ((= found 1)
             (cond ((or (= disp 1) (= disp 3)) (setq act 0 info 1))
                   ((= disp 2) (setq st +status-object-name-collision+))
                   ((= isdir 1) (setq st +status-file-is-a-directory+))
                   ((= disp 0) (setq act 1 info 0))
                   (t (setq act 1 info 3))))
            ((or (= disp 1) (= disp 4)) (setq st +status-object-name-not-found+))
            (t (setq act (if (= want-dir 1) 3 2) info 2))))
    (when (and (= st 0) (= ro 1) (or (>= act 1) (= (file-wants-write access) 1)))
      (setq st +status-access-denied+))
    (when (= st 0)
      (cond ((= act 0)
             (if (= isdir 1)
                 (setq hn +fo-none+)
                 (let ((r (if (= ro 1)
                              (host-file-open +fs-out+ plen)
                              (host-file-open-rw +fs-out+ plen))))
                   (declare (type s32 r))
                   (if (< r 0) (setq st +status-unsuccessful+) (setq hn r)))))
            ((or (= act 1) (= act 2))
             (let ((r (host-file-create +fs-out+ plen)))
               (declare (type s32 r))
               (if (< r 0) (setq st +status-access-denied+) (setq hn r))))
            ((= act 3)
             (if (< (host-file-mkdir +fs-out+ plen) 0)
                 (setq st +status-access-denied+)
                 (setq isdir 1 hn +fo-none+)))))
    (when (= st 0)
      (setq slot (file-new))
      (when (>= slot +file-max+)
        (setq st +status-insufficient-resources+))
      (when (= st 0)
        (setq pa (file-pool-put +fs-out+ plen))
        (when (= pa 0)
          (setq st +status-insufficient-resources+)))
      (when (= st 0)
        (setf (aref *fo-host* slot) hn
              (aref *fo-path* slot) pa
              (aref *fo-plen* slot) plen
              (aref *fo-dir* slot) isdir
              (aref *fo-ro* slot) ro
              (aref *fo-delete* slot) (if (/= (logand options #x1000) 0) 1 0)
              (aref *fo-access* slot) access
              (aref *fo-options* slot) options
              (aref *fo-pos* slot) 0
              (aref *fo-dpos* slot) 0
              (aref *fo-mlen* slot) 0
              (aref *fo-mask* slot) 0)
        (setq h2 (obj-new +obj-file+ slot access))
        (if (= h2 0)
            (setq st +status-insufficient-resources+)
            (put-u64 handle-out h2)))
      (when (/= st 0)
        (when (< slot +file-max+) (setf (aref *fo-used* slot) 0))
        (when (/= hn +fo-none+) (host-file-close hn))))
    (when (/= st 0) (setq info 0))
    (iosb-set io st info)
    st))

;;; ---- the attributes of a path (NtQueryAttributesFile, NtQueryFullAttributesFile, NtDeleteFile) -

(defun file-put-times (at)
  "the four times of the object at AT: the fixed time (gap: the host has none)"
  (declare (type u64 at))
  (mem-write 64 at +fixed-filetime+ :le)
  (mem-write 64 (+ at 8) +fixed-filetime+ :le)
  (mem-write 64 (+ at 16) +fixed-filetime+ :le)
  (mem-write 64 (+ at 24) +fixed-filetime+ :le)
  nil)

(defun file-put-basic (at attrs)
  "FILE_BASIC_INFORMATION (40 bytes) at AT"
  (declare (type u64 at) (type u32 attrs))
  (file-put-times at)
  (mem-write 32 (+ at 32) attrs :le)
  (mem-write 32 (+ at 36) 0 :le)
  nil)

(defun file-path-size (path plen)
  "the size of the host file at PATH (PLEN bytes) -> its size, 0 for a directory or a file it cannot open"
  (declare (type u32 path plen))
  (let ((h (host-file-open path plen)) (size 0))
    (declare (type s32 h) (type s64 size))
    (when (>= h 0)
      (setq size (host-file-size h))
      (host-file-close h))
    (if (< size 0) 0 size)))

(defun file-attributes (attr info)
  "NtQueryAttributesFile: FILE_BASIC_INFORMATION of the object OA names at INFO"
  (declare (type u64 attr info))
  (let ((plen (file-oa-path attr +fs-out+)) (st 0))
    (declare (type s32 plen) (type u32 st))
    (cond ((< plen 0) (setq st (file-path-status plen)))
          ((= *nt-found* 0) (setq st +status-object-name-not-found+))
          (t (file-put-basic info (file-attr-bits *nt-dir* *nt-ro*))))
    st))

(defun file-full-attributes (attr info)
  "NtQueryFullAttributesFile: FILE_NETWORK_OPEN_INFORMATION (56 bytes) of the object OA names at INFO"
  (declare (type u64 attr info))
  (let ((plen (file-oa-path attr +fs-out+)) (st 0) (size 0))
    (declare (type s32 plen) (type u32 st) (type u64 size))
    (cond ((< plen 0) (setq st (file-path-status plen)))
          ((= *nt-found* 0) (setq st +status-object-name-not-found+))
          (t
           (setq size (if (= *nt-dir* 1) 0 (file-path-size +fs-out+ plen)))
           (file-put-times info)
           (mem-write 64 (+ info 32) size :le)
           (mem-write 64 (+ info 40) size :le)
           (mem-write 32 (+ info 48) (file-attr-bits *nt-dir* *nt-ro*) :le)
           (mem-write 32 (+ info 52) 0 :le)))
    st))

(defun file-delete (attr)
  "NtDeleteFile: the file OA names is removed (a read only one, or a directory, is refused)"
  (declare (type u64 attr))
  (let ((plen (file-oa-path attr +fs-out+)) (st 0))
    (declare (type s32 plen) (type u32 st))
    (cond ((< plen 0) (setq st (file-path-status plen)))
          ((= *nt-found* 0) (setq st +status-object-name-not-found+))
          ((= *nt-dir* 1) (setq st +status-file-is-a-directory+))
          ((= *nt-ro* 1) (setq st +status-access-denied+))
          ((= (host-file-remove +fs-out+ plen) 0) (setq st +status-success+))
          (t (setq st +status-access-denied+)))
    st))

;;; ---- the file object's information (NtQueryInformationFile, NtSetInformationFile) --------------

(defun file-size-of (slot)
  "the size of the file object SLOT: 0 for a directory or the console"
  (declare (type u32 slot))
  (if (or (= (aref *fo-dir* slot) 1) (= (aref *fo-host* slot) +fo-none+) (= (aref *fo-host* slot) +fo-console+))
      0
      (let ((n (host-file-size (aref *fo-host* slot))))
        (declare (type s64 n))
        (if (< n 0) 0 n))))

(defun file-put-standard (at slot)
  "FILE_STANDARD_INFORMATION (24 bytes) of the file object SLOT at AT"
  (declare (type u64 at) (type u32 slot))
  (let ((size (wrap 64 (file-size-of slot))))
    (declare (type u64 size))
    (mem-write 64 at size :le)
    (mem-write 64 (+ at 8) size :le)
    (mem-write 32 (+ at 16) 1 :le)
    (mem-write 8 (+ at 20) (aref *fo-delete* slot))
    (mem-write 8 (+ at 21) (aref *fo-dir* slot))
    (mem-write 16 (+ at 22) 0 :le)
    nil))

(defun file-prog-skip (slot)
  "the bytes of the file's host path that are the program's directory and its slash (0 when elsewhere)"
  (declare (type u32 slot))
  (let ((plen (aref *fo-plen* slot)) (p0 (aref *fo-path* slot)) (d *prog-dir-len*) (same 1))
    (declare (type u32 plen d same) (type u64 p0))
    (if (and (> plen (+ d 1)) (= (mem-read 8 (+ p0 d)) 47))
        (progn
          (dotimes (i d)
            (when (/= (mem-read 8 (+ p0 i)) (mem-read 8 (+ *prog-path* i)))
              (setq same 0)))
          (if (= same 1) (+ d 1) 0))
        0)))

(defun file-put-name (at room slot)
  "the file object SLOT's name, FileNameInformation's (a length, then UTF-16 of \\ and the path below the
   program's directory, / as \\) at AT, ROOM bytes -> the status; *FS-INFO* the bytes written. The name is
   the host path, not the NT path, for a file outside the program's directory (gap)."
  (declare (type u64 at) (type u32 room slot))
  (let* ((plen (aref *fo-plen* slot)) (p0 (aref *fo-path* slot)) (skip (file-prog-skip slot))
         (n (+ 1 (- plen skip))) (total (+ 4 (* 2 n))) (st 0))
    (declare (type u32 plen skip n total st) (type u64 p0))
    (when (>= room 4) (mem-write 32 at (* 2 n) :le))
    (dotimes (k n)
      (when (<= (+ 4 (* 2 k) 2) room)
        (let ((c (if (= k 0) 92 (mem-read 8 (+ p0 skip k -1)))))
          (declare (type u32 c))
          (mem-write 16 (+ at 4 (* 2 k)) (if (= c 47) 92 c) :le))))
    (setq st (if (>= room total) 0 +status-buffer-overflow+))
    (setq *fs-info* (if (>= room total) total room))
    st))

(defun file-query-info (slot ptr len cls)
  "NtQueryInformationFile's class CLS for the file object SLOT, at PTR (LEN bytes) -> the status, *FS-INFO*
   the bytes written"
  (declare (type u32 slot len cls) (type u64 ptr))
  (let ((st 0) (need 0) (info 0))
    (declare (type u32 st need info))
    (setq *fs-info* 0)
    (cond ((= cls 9) (setq st (file-put-name ptr len slot)) (setq info *fs-info*))
          ((= cls 18)
           (cond ((< len 96) (setq st +status-info-length-mismatch+))
                 (t
                  (file-put-basic ptr (file-attr-bits (aref *fo-dir* slot) (aref *fo-ro* slot)))
                  (file-put-standard (+ ptr 40) slot)
                  (mem-write 64 (+ ptr 64) (+ slot 1) :le)
                  (mem-write 32 (+ ptr 72) 0 :le)
                  (mem-write 32 (+ ptr 76) (aref *fo-access* slot) :le)
                  (mem-write 64 (+ ptr 80) (aref *fo-pos* slot) :le)
                  (mem-write 32 (+ ptr 88) (aref *fo-options* slot) :le)
                  (mem-write 32 (+ ptr 92) 0 :le)
                  (setq st (file-put-name (+ ptr 96) (- len 96) slot))
                  (setq info (if (= st +status-buffer-overflow+) len (+ 96 *fs-info*))))))
          (t
           (cond ((= cls 4) (setq need 40))
                 ((= cls 5) (setq need 24))
                 ((= cls 6) (setq need 8))
                 ((= cls 7) (setq need 4))
                 ((= cls 8) (setq need 4))
                 ((= cls 14) (setq need 8))
                 ((= cls 16) (setq need 4))
                 ((= cls 17) (setq need 4))
                 ((= cls 34) (setq need 56))
                 ((= cls 35) (setq need 8))
                 ((= cls 59) (setq need 24))
                 (t (setq need 0)))
           (cond ((= need 0)
                  (setq st (file-refuse 1 +status-not-implemented+
                                        "win32: NtQueryInformationFile, class " (udec cls)
                                        " is not implemented")))
                 ((< len need) (setq st +status-info-length-mismatch+))
                 (t
                  (cond ((= cls 4) (file-put-basic ptr (file-attr-bits (aref *fo-dir* slot) (aref *fo-ro* slot))))
                        ((= cls 5) (file-put-standard ptr slot))
                        ((= cls 6) (mem-write 64 ptr (+ slot 1) :le))
                        ((= cls 7) (mem-write 32 ptr 0 :le))
                        ((= cls 8) (mem-write 32 ptr (aref *fo-access* slot) :le))
                        ((= cls 14) (mem-write 64 ptr (aref *fo-pos* slot) :le))
                        ((= cls 16) (mem-write 32 ptr (aref *fo-options* slot) :le))
                        ((= cls 17) (mem-write 32 ptr 0 :le))
                        ((= cls 34)
                         (let ((size (wrap 64 (file-size-of slot))))
                           (declare (type u64 size))
                           (file-put-times ptr)
                           (mem-write 64 (+ ptr 32) size :le)
                           (mem-write 64 (+ ptr 40) size :le)
                           (mem-write 32 (+ ptr 48) (file-attr-bits (aref *fo-dir* slot) (aref *fo-ro* slot)) :le)
                           (mem-write 32 (+ ptr 52) 0 :le)))
                        ((= cls 35)
                         (mem-write 32 ptr (file-attr-bits (aref *fo-dir* slot) (aref *fo-ro* slot)) :le)
                         (mem-write 32 (+ ptr 4) 0 :le))
                        (t
                         (mem-write 64 ptr (+ slot 1) :le)
                         (mem-write 64 (+ ptr 8) (+ slot 1) :le)
                         (mem-write 64 (+ ptr 16) 0 :le)))
                  (setq st +status-success+ info need)))))
    (when (/= st +status-success+) (setq info (if (= st +status-buffer-overflow+) info 0)))
    (setq *fs-info* info)
    st))

(defun file-grow (h cur new)
  "the host file H, CUR bytes long, grown to NEW bytes with zeros -> the status"
  (declare (type u32 h) (type u64 cur new))
  (let ((pos cur) (st 0))
    (declare (type u64 pos) (type u32 st))
    (guest-zero +fs-zero+ 4096)
    (loop while (and (< pos new) (= st 0)) do
      (let* ((n (min 4096 (- new pos))) (w (host-file-write h pos +fs-zero+ n)))
        (declare (type u64 n) (type s64 w))
        (if (/= w n)
            (setq st +status-unsuccessful+)
            (setq pos (+ pos n)))))
    st))

(defun file-shrink (slot new)
  "truncate the host file of SLOT to NEW bytes (NEW < current size) by rewriting through host-file-create -> status"
  (declare (type u32 slot) (type u64 new))
  (let* ((h (aref *fo-host* slot))
         (plen (aref *fo-plen* slot))
         (top *stage-top*)
         (path (file-stage-copy (aref *fo-path* slot) plen))
         (st +status-unsuccessful+))
    (declare (type u32 h plen top path st))
    (cond ((or (= h +fo-console+) (= h +fo-none+))
           (setq st +status-invalid-handle+))
          ((= path 0)
           (setq st +status-insufficient-resources+))
          ((<= new #x4000)
           (let ((got (if (= new 0) 0 (host-file-read h 0 +fs-u8+ (wrap 32 new)))))
             (declare (type s64 got))
             (when (= got new)
               (host-file-close h)
               (setf (aref *fo-host* slot) +fo-none+)
               (let ((nh (host-file-create path plen)))
                 (declare (type s32 nh))
                 (cond ((< nh 0)
                        (let ((rh (host-file-open-rw path plen)))
                          (declare (type s32 rh))
                          (when (>= rh 0) (setf (aref *fo-host* slot) (wrap 32 rh)))))
                       (t
                        (setf (aref *fo-host* slot) (wrap 32 nh))
                        (when (or (= new 0)
                                  (= (host-file-write (wrap 32 nh) 0 +fs-u8+ (wrap 32 new)) new))
                          (setq st +status-success+))))))))
          (t
           (let ((tpath (stage-alloc (+ plen 9)))
                 (tlen (+ plen 8))
                 (tfound 0))
             (declare (type u32 tpath tlen tfound))
             (when (/= tpath 0)
               (guest-move tpath path plen)
               (mem-write 8 (+ tpath plen) 46)
               (mem-write 8 (+ tpath plen 1) 126)
               (mem-write 8 (+ tpath plen 2) 116)
               (mem-write 8 (+ tpath plen 3) 114)
               (mem-write 8 (+ tpath plen 4) 117)
               (mem-write 8 (+ tpath plen 5) 110)
               (mem-write 8 (+ tpath plen 6) 99)
               ;; Probe .~trunc0..~trunc9 for a confined, unused sibling path (never overwrite or escape jail)
               (dotimes (d 10)
                 (when (= tfound 0)
                   (mem-write 8 (+ tpath plen 7) (+ 48 d))
                   (when (and (/= (host-file-confined-p *prog-path* *prog-dir-len* tpath tlen) 0)
                              (not (host-file-exists-p tpath tlen)))
                     (setq tfound 1))))
               (when (= tfound 1)
                 (let ((th (host-file-create tpath tlen)))
                   (declare (type s32 th))
                   (when (>= th 0)
                     (let ((off 0) (ok 1))
                       (declare (type u64 off) (type u32 ok))
                       (loop while (and (< off new) (= ok 1)) do
                         (let* ((k (min #x4000 (- new off)))
                                (g (host-file-read h off +fs-u8+ (wrap 32 k))))
                           (declare (type u64 k) (type s64 g))
                           (if (/= g k)
                               (setq ok 0)
                               (if (/= (host-file-write (wrap 32 th) off +fs-u8+ (wrap 32 k)) g)
                                   (setq ok 0)
                                   (setq off (+ off k))))))
                       (when (= ok 1)
                         (host-file-close h)
                         (setf (aref *fo-host* slot) +fo-none+)
                         (let ((nh (host-file-create path plen)))
                           (declare (type s32 nh))
                           (cond ((< nh 0)
                                  (let ((rh (host-file-open-rw path plen)))
                                    (declare (type s32 rh))
                                    (when (>= rh 0) (setf (aref *fo-host* slot) (wrap 32 rh)))))
                                 (t
                                  (setf (aref *fo-host* slot) (wrap 32 nh))
                                  (setq off 0)
                                  (loop while (and (< off new) (= ok 1)) do
                                    (let* ((k (min #x4000 (- new off)))
                                           (g (host-file-read (wrap 32 th) off +fs-u8+ (wrap 32 k))))
                                      (declare (type u64 k) (type s64 g))
                                      (if (/= g k)
                                          (setq ok 0)
                                          (if (/= (host-file-write (wrap 32 nh) off +fs-u8+ (wrap 32 k)) g)
                                              (setq ok 0)
                                              (setq off (+ off k))))))
                                  (when (= ok 1) (setq st +status-success+))))))
                       (host-file-close (wrap 32 th))
                       (host-file-remove tpath tlen)))))))))
    (setq *stage-top* top)
    st))

(defun file-set-info (slot ptr len cls)
  "NtSetInformationFile's class CLS for the file object SLOT, from PTR (LEN bytes) -> the status"
  (declare (type u32 slot len cls) (type u64 ptr))
  (let ((st 0))
    (declare (type u32 st))
    (cond ((= cls 20)
           (cond ((< len 8) (setq st +status-info-length-mismatch+))
                 ((= (aref *fo-dir* slot) 1) (setq st +status-file-is-a-directory+))
                 ((or (= (aref *fo-ro* slot) 1)
                      (= (logand (aref *fo-access* slot) #x52000002) 0))
                  (setq st +status-access-denied+))
                 (t
                  (let* ((new (mem-read 64 ptr :le)) (cur (wrap 64 (file-size-of slot))))
                    (declare (type u64 new cur))
                    (cond ((= new cur) (setq st +status-success+))
                          ((> new cur) (setq st (file-grow (aref *fo-host* slot) cur new)))
                          (t (setq st (file-shrink slot new))))))))
          ((= cls 13)
           (cond ((< len 1) (setq st +status-info-length-mismatch+))
                 ((and (/= (mem-read 8 ptr) 0) (= (aref *fo-ro* slot) 1)) (setq st +status-access-denied+))
                 (t (setf (aref *fo-delete* slot) (if (/= (mem-read 8 ptr) 0) 1 0))
                    (setq st +status-success+))))
          ((= cls 64)
           (cond ((< len 4) (setq st +status-info-length-mismatch+))
                 ((and (/= (logand (mem-read 32 ptr :le) 1) 0) (= (aref *fo-ro* slot) 1))
                  (setq st +status-access-denied+))
                 (t (setf (aref *fo-delete* slot) (logand (mem-read 32 ptr :le) 1))
                    (setq st +status-success+))))
          ((= cls 4)
           (setq st (if (< len 40) +status-info-length-mismatch+ +status-success+)))
          ((= cls 14)
           (cond ((< len 8) (setq st +status-info-length-mismatch+))
                 (t (setf (aref *fo-pos* slot) (mem-read 64 ptr :le))
                    (setq st +status-success+))))
          (t (setq st (file-refuse 2 +status-not-implemented+
                                   "win32: NtSetInformationFile, class " (udec cls)
                                   " is not implemented"))))
    st))

(defun file-info-call (handle io ptr len cls setp)
  "NtQueryInformationFile (SETP 0) or NtSetInformationFile (SETP 1) on the handle -> the status; IO set"
  (declare (type u64 handle io ptr) (type u32 len cls setp))
  (let ((slot (file-of handle)) (st 0) (info 0))
    (declare (type u32 slot st info))
    (cond ((>= slot +file-max+) (setq st +status-invalid-handle+))
          ((= setp 1) (setq st (file-set-info slot ptr len cls)))
          (t (setq st (file-query-info slot ptr len cls) info *fs-info*)))
    (when (/= st +status-success+) (when (/= st +status-buffer-overflow+) (setq info 0)))
    (iosb-set io st info)
    st))

(defun file-volume (slot ptr len cls)
  "NtQueryVolumeInformationFile's class CLS at PTR (LEN bytes) -> the status, *FS-INFO* the bytes written
   (a fixed volume of the host: gap, its sizes are not the host's)"
  (declare (type u32 slot len cls) (type u64 ptr))
  (let ((st 0) (need 0) (total #x100000) (avail #x80000))
    (declare (type u32 st need) (type u64 total avail))
    (setq *fs-info* 0)
    (cond ((= cls 4) (setq need 8))
          ((= cls 1) (setq need 24))
          ((= cls 3) (setq need 24))
          ((= cls 7) (setq need 32))
          ((= cls 5) (setq need 20))
          (t (setq need 0)))
    (cond ((= need 0)
           (setq st (file-refuse 4 +status-not-implemented+
                                 "win32: NtQueryVolumeInformationFile, class " (udec cls)
                                 " is not implemented")))
          ((< len need) (setq st +status-info-length-mismatch+))
          ((= cls 4)
           (mem-write 32 ptr 7 :le)
           (mem-write 32 (+ ptr 4) 0 :le)
           (setq *fs-info* 8))
          ((= cls 1)
           (mem-write 64 ptr +fixed-filetime+ :le)
           (mem-write 32 (+ ptr 8) 0 :le)
           (mem-write 32 (+ ptr 12) 0 :le)
           (mem-write 32 (+ ptr 16) 0 :le)
           (setq *fs-info* 24))
          ((= cls 3)
           (mem-write 64 ptr total :le)
           (mem-write 64 (+ ptr 8) avail :le)
           (mem-write 32 (+ ptr 16) 8 :le)
           (mem-write 32 (+ ptr 20) 512 :le)
           (setq *fs-info* 24))
          ((= cls 7)
           (mem-write 64 ptr total :le)
           (mem-write 64 (+ ptr 8) avail :le)
           (mem-write 64 (+ ptr 16) avail :le)
           (mem-write 32 (+ ptr 24) 8 :le)
           (mem-write 32 (+ ptr 28) 512 :le)
           (setq *fs-info* 32))
          (t
           ;; FILE_FS_ATTRIBUTE_INFORMATION: CASE_PRESERVED_NAMES | UNICODE_ON_DISK, "NTFS" (the name's
           ;; name, UTF-16: N T F S)
           (mem-write 32 ptr 6 :le)
           (mem-write 32 (+ ptr 4) 255 :le)
           (mem-write 32 (+ ptr 8) 8 :le)
           (mem-write 16 (+ ptr 12) 78 :le)
           (mem-write 16 (+ ptr 14) 84 :le)
           (mem-write 16 (+ ptr 16) 70 :le)
           (mem-write 16 (+ ptr 18) 83 :le)
           (setq *fs-info* 20)))
    (when (= st 0) (setq st +status-success+))
    st))

(defun file-volume-call (handle io ptr len cls)
  "NtQueryVolumeInformationFile on the handle -> the status; IO set"
  (declare (type u64 handle io ptr) (type u32 len cls))
  (let ((slot (file-of handle)) (st 0) (info 0))
    (declare (type u32 slot st info))
    (if (>= slot +file-max+)
        (setq st +status-invalid-handle+)
        (progn (setq st (file-volume slot ptr len cls))
               (setq info *fs-info*)))
    (when (/= st +status-success+) (setq info 0))
    (iosb-set io st info)
    st))

;;; ---- the data of a file object (NtReadFile, NtWriteFile) --------------------------------------

;; [WINESRC] dlls/ntdll/unix/file.c, NtWriteFile and NtReadFile on a standard handle: Wine gives a program the terminal's
;; descriptors 0, 1 and 2. Here they are the kit's console: a write's LEN bytes at BUF are written there, a piece at a time
;; through the scratch (below 4 GiB, as HOST-WRITE-BYTES takes; BUF may be above), and a read is the end of the file
;; (gap: the kit gives the program no input) -> the status; *FS-INFO* the bytes moved
(defun file-console-transfer (buf len write)
  (declare (type u64 buf) (type u32 len write))
  (if (= write 1)
      (let ((done 0))
        (declare (type u32 done))
        (loop while (< done len) do
          (let ((n (min (- len done) #x4000)))
            (declare (type u32 n))
            (guest-move +fs-u8+ (+ buf done) n)
            (host-write-bytes +fs-u8+ n)
            (setq done (+ done n))))
        (setq *fs-info* len)
        +status-success+)
      +status-end-of-file+))

;; [WINESRC] include/winternl.h, RTL_USER_PROCESS_PARAMETERS: StandardInput (20h), StandardOutput (28h) and StandardError
;; (30h) of the parameters at P: each a file object on the console (FILE-CONSOLE-TRANSFER), the input read only
(defun file-std-handles (p)
  (declare (type u64 p))
  (dotimes (k 3)
    (let ((slot (file-new)))
      (declare (type u32 slot))
      (when (< slot +file-max+)
        (setf (aref *fo-host* slot) +fo-console+ (aref *fo-dir* slot) 0 (aref *fo-ro* slot) (if (= k 0) 1 0)
              (aref *fo-delete* slot) 0 (aref *fo-pos* slot) 0 (aref *fo-plen* slot) 0
              (aref *fo-access* slot) (if (= k 0) #x80000000 #x40000000))
        (mem-write 64 (+ p #x20 (* 8 k)) (obj-new +obj-file+ slot (if (= k 0) #x80000000 #x40000000)) :le))))
  nil)

(defun file-transfer (slot buf len offset write)
  "the bytes of the file object SLOT at its position (or OFFSET's, a LARGE_INTEGER address, 0 none):
   LEN bytes at BUF read or written -> the status; *FS-INFO* the bytes moved"
  (declare (type u32 slot len write) (type u64 buf offset))
  (let* ((h (aref *fo-host* slot))
         (acc (aref *fo-access* slot))
         (off (aref *fo-pos* slot))
         (st 0))
    (declare (type u32 h acc st) (type u64 off))
    (setq *fs-info* 0)
    (when (/= h +fo-console+)
      (let ((append-only (and (= write 1)
                              (/= (logand acc 4) 0)
                              (= (logand acc #x52000002) 0)))
            (req-off (if (/= offset 0) (mem-read 64 offset :le) #xFFFFFFFFFFFFFFFE)))
        (declare (type u64 req-off))
        (cond ((or append-only (and (= write 1) (= req-off #xFFFFFFFFFFFFFFFF)))
               (let ((sz (host-file-size h)))
                 (declare (type s64 sz))
                 (setq off (if (> sz 0) (wrap 64 sz) 0))))
              ((/= req-off #xFFFFFFFFFFFFFFFE)
               (setq off req-off)))))
    (cond
      ((= h +fo-console+) (setq st (file-console-transfer buf len write)))
      ((= write 1)
       (let ((n (file-write-guest h off buf len)))
         (declare (type s64 n))
         (cond ((/= n len) (setq st +status-unsuccessful+))
               (t (setf (aref *fo-pos* slot) (+ off len))
                  (setq *fs-info* len st +status-success+)))))
      (t
       (let ((size (host-file-size h)))
         (declare (type s64 size))
         (cond ((= len 0) (setq st +status-success+))
               ((>= off size) (setq st +status-end-of-file+))
               (t
                (let ((r (file-read-guest h off buf (min len (- size off)))))
                  (declare (type s64 r))
                  (cond ((< r 0) (setq st +status-unsuccessful+))
                        (t (setf (aref *fo-pos* slot) (+ off r))
                           (setq *fs-info* r st +status-success+)))))))))
    st))

(defun file-signal (event)
  "an event handle EVENT (0: none) is signalled after an I/O; the threads waiting on objects run again"
  (declare (type u64 event))
  (when (and (/= event 0) (= (obj-kind event) +obj-event+))
    (sync-event-set (obj-payload event))
    (thread-wake +wait-objects+ 0))
  nil)

(defun file-io (handle event io buf len offset write)
  "NtReadFile (WRITE 0) or NtWriteFile (WRITE 1) on the handle: IO's status and information set, EVENT
   signalled -> the status"
  (declare (type u64 handle event io offset buf) (type u32 len write))
  (if (and (= (obj-kind handle) +obj-pipe+) (or (= event 0) (= (obj-kind event) +obj-event+)))
      (pipe-io handle event io buf len write)
      (file-io-file handle event io buf len offset write)))

(defun file-io-file (handle event io buf len offset write)
  "FILE-IO on a handle that is not a pipe end's"
  (declare (type u64 handle event io offset buf) (type u32 len write))
  (let ((st 0) (info 0) (slot (file-of handle)))
    (declare (type u32 st info slot))
    (cond ((and (/= event 0) (/= (obj-kind event) +obj-event+))
           (setq st +status-object-type-mismatch+))
          ((>= slot +file-max+) (setq st +status-invalid-handle+))
          ((= (aref *fo-dir* slot) 1) (setq st +status-file-is-a-directory+))
          ((and (= write 1)
                (or (= (aref *fo-ro* slot) 1)
                    (= (logand (aref *fo-access* slot) #x52000006) 0)))
           (setq st +status-access-denied+))
          (t (setq st (file-transfer slot buf len offset write))
             (setq info *fs-info*)))
    (when (/= st +status-success+) (setq info 0))
    (iosb-set io st info)
    (when (= st +status-success+) (file-signal event))
    st))

;;; ---- the directory listing (NtQueryDirectoryFile) ---------------------------------------------

(defun file-wild (pat pn nm nn)
  "1 when the NN bytes at NM match the pattern of PN bytes at PAT (* any run, ? one byte, ASCII case ignored)"
  (declare (type u64 pat) (type u32 pn nm nn))
  (let ((p 0) (n 0) (star -1) (mark 0) (ok 1))
    (declare (type u32 p n mark ok) (type s32 star))
    (loop while (and (< n nn) (= ok 1)) do
      (cond ((and (< p pn) (= (mem-read 8 (+ pat p)) 42))
             (setq star p mark n p (+ p 1)))
            ((and (< p pn)
                  (or (= (mem-read 8 (+ pat p)) 63)
                      (= (upcase8 (mem-read 8 (+ pat p))) (upcase8 (mem-read 8 (+ nm n))))))
             (setq p (+ p 1) n (+ n 1)))
            ((>= star 0)
             (setq p (+ star 1) mark (+ mark 1) n mark))
            (t (setq ok 0))))
    (when (= ok 1)
      (loop while (and (< p pn) (= (mem-read 8 (+ pat p)) 42)) do (setq p (+ p 1))))
    (if (and (= ok 1) (= p pn)) 1 0)))

(defun file-dir-name (slot k)
  "the entry K of the directory SLOT (0 ., 1 .., then the host's, in its order): its name in +FS-NAME+
   (*FS-NLEN*), *FS-ISDIR*, *FS-SIZE* -> 1, or 0 past the last"
  (declare (type u32 slot k))
  (cond ((= k 0)
         (put-literal +fs-name+ ".")
         (setq *fs-nlen* 1 *fs-isdir* 1 *fs-size* 0)
         1)
        ((= k 1)
         (put-literal +fs-name+ "..")
         (setq *fs-nlen* 2 *fs-isdir* 1 *fs-size* 0)
         1)
        (t
         ;; the pool's path is copied to the staging area: the host reads it at a low address
         (let* ((top *stage-top*) (plen (aref *fo-plen* slot))
                (path (file-stage-copy (aref *fo-path* slot) plen))
                (r (if (= path 0) host-file-eio (host-file-dirent path plen (- k 2) +fs-name+ 255))))
           (declare (type u32 top plen path) (type s32 r))
           (cond ((< r 0) (setq *stage-top* top) 0)
                 (t
                  (setq *fs-nlen* (logand r #xFFFF))
                  (setq *fs-isdir* (if (>= r #x10000) 1 0))
                  (setq *fs-size* (if (= *fs-isdir* 1) 0 (host-file-dirent-size path plen (- k 2))))
                  (setq *stage-top* top)
                  1))))))

(defun file-dir-name-off (cls)
  "the offset of the name in an entry of class CLS (1 directory, 2 full, 3 both, 12 names)"
  (declare (type u32 cls))
  (cond ((= cls 12) 12)
        ((= cls 2) 68)
        ((= cls 3) 94)
        (t 64)))

(defun file-dir-put (at cls k slot)
  "the entry K of the directory SLOT's class CLS (its name and fields from *FS-...*) at AT -> nothing"
  (declare (type u64 at) (type u32 cls k slot))
  (let ((name-off (file-dir-name-off cls)) (attrs (file-attr-bits *fs-isdir* (aref *fo-ro* slot))))
    (declare (type u32 name-off attrs))
    (guest-zero at name-off)
    (mem-write 32 (+ at 4) (+ k 1) :le)
    (cond ((= cls 12)
           (mem-write 32 (+ at 8) (* 2 *fs-nlen*) :le))
          (t
           (mem-write 64 (+ at 8) +fixed-filetime+ :le)
           (mem-write 64 (+ at 16) +fixed-filetime+ :le)
           (mem-write 64 (+ at 24) +fixed-filetime+ :le)
           (mem-write 64 (+ at 32) +fixed-filetime+ :le)
           (mem-write 64 (+ at 40) *fs-size* :le)
           (mem-write 64 (+ at 48) *fs-size* :le)
           (mem-write 32 (+ at 56) attrs :le)
           (mem-write 32 (+ at 60) (* 2 *fs-nlen*) :le)))
    (dotimes (i *fs-nlen*)
      (mem-write 16 (+ at name-off (* 2 i)) (mem-read 8 (+ +fs-name+ i)) :le))
    nil))

(defun file-list (slot buf len cls single restart mask)
  "the entries of the directory SLOT of class CLS into BUF (LEN bytes), from its position (RESTART 1: from
   the first). MASK: the UNICODE_STRING address of a pattern (0 none; kept for the next calls) -> the status;
   *FS-INFO* the bytes written"
  (declare (type u32 slot len cls single restart) (type u64 buf mask))
  (let ((used 0) (prev -1) (stop 0) (st 0) (k 0) (nl 0) (sz 0) (fits 0) (mlen 0))
    (declare (type u32 used stop st k nl sz fits mlen) (type s32 prev))
    (setq *fs-info* 0)
    (when (= restart 1) (setf (aref *fo-dpos* slot) 0))
    (when (/= mask 0)
      (let ((n8 (nt-utf8 (ustr-buf mask) (wrap 32 (ustr-len mask)))))
        (declare (type s32 n8))
        (cond ((< n8 0) (setq st +status-invalid-parameter+ stop 1))
              ((= n8 0)
               (setf (aref *fo-mlen* slot) 0))
              (t
               (let ((pa (file-pool-put +fs-u8+ n8)))
                 (declare (type u64 pa))
                 (if (= pa 0)
                     (setq st +status-insufficient-resources+ stop 1)
                     (setf (aref *fo-mask* slot) pa
                           (aref *fo-mlen* slot) n8)))))))
    (setq mlen (aref *fo-mlen* slot))
    (loop while (= stop 0) do
      (setq k (aref *fo-dpos* slot))
      (cond ((= (file-dir-name slot k) 0) (setq stop 1))
            ((and (> mlen 0)
                  (= (file-wild (aref *fo-mask* slot) mlen +fs-name+ *fs-nlen*) 0))
             (setf (aref *fo-dpos* slot) (+ k 1)))
            (t
             (setq nl *fs-nlen* sz *fs-size*)
             (let ((need (+ (file-dir-name-off cls) (* 2 nl))))
               (declare (type u32 need))
               (setq fits (if (<= (+ used (logand (+ need 7) #xFFFFFFF8)) len) 1 0))
               (cond ((= fits 0)
                      (when (= used 0) (setq st +status-buffer-overflow+))
                      (setq stop 1))
                     (t
                      (file-dir-put (+ buf used) cls k slot)
                      (when (>= prev 0)
                        (mem-write 32 (+ buf prev) (- used prev) :le))
                      (setq prev used)
                      (setq used (+ used (logand (+ need 7) #xFFFFFFF8)))
                      (setf (aref *fo-dpos* slot) (+ k 1))
                      (when (= single 1) (setq stop 1))))))))
    (cond ((and (= used 0) (= st 0)) (setq st +status-no-more-files+))
          ((= used 0) nil)
          (t (setq st +status-success+)))
    (setq *fs-info* used)
    st))

(defun file-dir-query (handle event io buf len cls single restart mask)
  "NtQueryDirectoryFile on the handle: IO's status and information set, EVENT signalled -> the status"
  (declare (type u64 handle event io mask buf) (type u32 len cls single restart))
  (let ((slot (file-of handle)) (st 0) (info 0))
    (declare (type u32 slot st info))
    (cond ((and (/= event 0) (/= (obj-kind event) +obj-event+))
           (setq st +status-object-type-mismatch+))
          ((>= slot +file-max+) (setq st +status-invalid-handle+))
          ((= (aref *fo-dir* slot) 0) (setq st +status-not-a-directory+))
          ((and (/= cls 1) (/= cls 2) (/= cls 3) (/= cls 12))
           (setq st (file-refuse 3 +status-not-implemented+
                                 "win32: NtQueryDirectoryFile, class " (udec cls)
                                 " is not implemented")))
          (t (setq st (file-list slot buf len cls single restart mask))
             (setq info *fs-info*)))
    (when (/= st +status-success+) (setq info 0))
    (iosb-set io st info)
    (when (= st +status-success+) (file-signal event))
    st))

;;; ---- the rest: flush, cancel, lock, the control codes ----------------------------------------

(defun file-flush (handle io)
  "NtFlushBuffersFile: every write went to the host when it was made (synchronous I/O): nothing to flush"
  (declare (type u64 handle io))
  (let ((st (if (>= (file-of handle) +file-max+) +status-invalid-handle+ +status-success+)))
    (iosb-set io st 0)
    st))

(defun file-cancel (handle io-status)
  "NtCancelIoFile and NtCancelIoFileEx: no request is pending (synchronous I/O) -> STATUS_NOT_FOUND"
  (declare (type u64 handle io-status))
  (let ((st (if (>= (file-of handle) +file-max+) +status-invalid-handle+ +status-not-found+)))
    (iosb-set io-status st 0)
    st))
