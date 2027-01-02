;;;; fs.lisp - Cafe OS host filesystem layer (/vol/content) backed by src/lib host-file-* [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps Cafe OS /vol/content/... paths (and relative paths under *fs-cwd*) onto a host content
;;;; directory configured by the board via CAFE-FS-SET-ROOT (e.g. --content DIR or sibling content/).
;;;; Keeps all path resolution confined inside *fs-root* (rejecting ".." segments) and performs I/O
;;;; through src/lib's host-file-open / host-file-size / host-file-read / host-file-close.

(in-package :os.cafe)

(defconstant +cafe-fs-max+      64)
(defconstant +cafe-fs-rel-max+  256)
(defconstant +cafe-fs-io-buf+   (+ +hle-data-base+ #x7000)) ; 2 KiB backing buffer for host-file-read
(defconstant +cafe-fs-io-chunk+ 2048)
(defconstant +cafe-fs-path-buf+ (+ +hle-data-base+ #x7800)) ; 1 KiB backing buffer for host-file-open path
(defconstant +cafe-fs-path-max+ 1020)

(defconstant +fs-status-ok+        0)
(defconstant +fs-status-max+       #xFFFFFFFD) ; -3 FS_STATUS_MAX [WUT]
(defconstant +fs-status-not-found+ #xFFFFFFFA) ; -6 FS_STATUS_NOT_FOUND [WUT]
(defconstant +fs-stat-file+        #x01000000) ; FS_STAT_FILE [WUT]
(defconstant +fs-stat-dir+         #x80000000) ; FS_STAT_DIRECTORY [WUT]

(declaim (type (simple-array (unsigned-byte 8) (512)) *fs-root* *fs-update-root*)
         (type (simple-array (unsigned-byte 8) (256)) *fs-cwd*)
         (type (simple-array (unsigned-byte 8) (16384)) *fs-rel*)
         (type (simple-array (unsigned-byte 16) (64)) *fs-rel-len*)
         (type (simple-array (unsigned-byte 8) (64)) *fs-used*)
         (type (simple-array (signed-byte 32) (64)) *fs-host-fd* *fs-disc-ent*)
         (type (simple-array (unsigned-byte 64) (64)) *fs-pos* *fs-size*)
         (type u32 *fs-root-len* *fs-update-root-len* *fs-cwd-len* *fs-opens* *fs-reads* *fs-misses*
               *fs-last-suffix-start* *fs-last-suffix-len*))
(defparameter *fs-root* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *fs-update-root* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *fs-cwd* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *fs-rel* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *fs-rel-len* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *fs-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *fs-host-fd* (make-array 64 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *fs-disc-ent* (make-array 64 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *fs-pos* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *fs-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *fs-root-len* 0)
(defparameter *fs-update-root-len* 0)
(defparameter *fs-cwd-len* 0)
(defparameter *fs-opens* 0)
(defparameter *fs-reads* 0)
(defparameter *fs-misses* 0)
(defparameter *fs-last-suffix-start* 0)
(defparameter *fs-last-suffix-len* 0)

(defun cafe-fs-set-default-cwd ()
  "Set *fs-cwd* to \"/vol/content\"."
  ;; "/vol/content" = 12 bytes
  (setf (aref *fs-cwd* 0) 47  (aref *fs-cwd* 1) 118 (aref *fs-cwd* 2) 111 (aref *fs-cwd* 3) 108
        (aref *fs-cwd* 4) 47  (aref *fs-cwd* 5) 99  (aref *fs-cwd* 6) 111 (aref *fs-cwd* 7) 110
        (aref *fs-cwd* 8) 116 (aref *fs-cwd* 9) 101 (aref *fs-cwd* 10) 110 (aref *fs-cwd* 11) 116
        *fs-cwd-len* 12)
  nil)

(defun cafe-fs-close-all ()
  "Close every open host file descriptor in *FS-HOST-FD* without clearing guest handle metadata."
  (dotimes (i +cafe-fs-max+)
    (when (>= (aref *fs-host-fd* i) 0)
      (host-file-close (wrap 32 (aref *fs-host-fd* i)))
      (setf (aref *fs-host-fd* i) -1)))
  nil)

(defun cafe-fs-open-rel (slot use-update)
  "Open saved relative path for handle SLOT under *FS-UPDATE-ROOT* (USE-UPDATE /= 0) or *FS-ROOT* -> host fd or -1."
  (declare (type u32 slot use-update))
  (let ((rlen (if (/= use-update 0) *fs-update-root-len* *fs-root-len*))
        (slen (aref *fs-rel-len* slot))
        (base (* slot +cafe-fs-rel-max+)))
    (declare (type u32 rlen slen base))
    (when (or (= rlen 0) (= slen 0) (> slen +cafe-fs-rel-max+) (> (+ rlen slen) +cafe-fs-path-max+))
      (return-from cafe-fs-open-rel -1))
    (let ((out 0))
      (declare (type u32 out))
      (if (/= use-update 0)
          (dotimes (i rlen)
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-update-root* i))
            (setq out (1+ out)))
          (dotimes (i rlen)
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-root* i))
            (setq out (1+ out))))
      (dotimes (i slen)
        (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-rel* (+ base i)))
        (setq out (1+ out)))
      (if (= (cafe-fs-suffix-safe-p rlen out) 0)
          -1
          (host-file-open +cafe-fs-path-buf+ out)))))

(defun cafe-fs-reopen-all ()
  "Re-open host file descriptors for every active Cafe OS handle after a save-state load."
  (dotimes (i +cafe-fs-max+)
    (setf (aref *fs-host-fd* i) -1)
    (when (and (/= (aref *fs-used* i) 0) (> (aref *fs-rel-len* i) 0))
      (let ((fd (if (> *fs-update-root-len* 0) (cafe-fs-open-rel i 1) -1)))
        (declare (type s32 fd))
        (when (< fd 0)
          (setq fd (cafe-fs-open-rel i 0)))
        (setf (aref *fs-host-fd* i) fd))))
  nil)

(defun cafe-fs-reset ()
  "Close any open Cafe OS host files and reset working directory (preserves *fs-root*)."
  (dotimes (i +cafe-fs-max+)
    (when (/= (aref *fs-used* i) 0)
      (when (>= (aref *fs-host-fd* i) 0)
        (host-file-close (wrap 32 (aref *fs-host-fd* i))))
      (setf (aref *fs-used* i) 0 (aref *fs-host-fd* i) -1 (aref *fs-disc-ent* i) -1
            (aref *fs-pos* i) 0 (aref *fs-size* i) 0
            (aref *fs-rel-len* i) 0)))
  (setq *fs-opens* 0 *fs-reads* 0 *fs-misses* 0)
  (cafe-fs-set-default-cwd)
  nil)

(defun cafe-fs-set-root (backing-addr len)
  "Configure host content root directory from LEN bytes in backing memory at BACKING-ADDR."
  (declare (type u32 backing-addr len))
  (let ((n (min len 511)))
    (declare (type u32 n))
    (loop while (and (> n 1) (= (mem-read 8 (wrap 32 (+ backing-addr (1- n)))) 47)) do
      (setq n (1- n)))
    (dotimes (i n)
      (setf (aref *fs-root* i) (mem-read 8 (wrap 32 (+ backing-addr i)))))
    (setq *fs-root-len* n))
  nil)

(defun cafe-fs-set-update-root (backing-addr len)
  "Configure host update overlay root directory from LEN bytes in backing memory at BACKING-ADDR."
  (declare (type u32 backing-addr len))
  (let ((n (min len 511)))
    (declare (type u32 n))
    (loop while (and (> n 1) (= (mem-read 8 (wrap 32 (+ backing-addr (1- n)))) 47)) do
      (setq n (1- n)))
    (dotimes (i n)
      (setf (aref *fs-update-root* i) (mem-read 8 (wrap 32 (+ backing-addr i)))))
    (setq *fs-update-root-len* n))
  nil)

(defun cafe-fs-set-root-from-image (backing-addr len)
  "Derive sibling content/ root from RPX image path at BACKING-ADDR (replacing .../code/<rpx> with .../content)."
  (declare (type u32 backing-addr len))
  (let ((slash 0) (found 0))
    (declare (type u32 slash found))
    (dotimes (i len)
      (when (= (mem-read 8 (wrap 32 (+ backing-addr i))) 47)
        (setq slash i found 1)))
    (when (= found 0)
      (setq *fs-root-len* 0)
      (return-from cafe-fs-set-root-from-image nil))
    ;; Check if parent folder ends with "/code" (5 bytes: 47 99 111 100 101)
    (let ((base-len slash))
      (declare (type u32 base-len))
      (when (and (>= slash 5)
                 (= (mem-read 8 (wrap 32 (+ backing-addr (- slash 5)))) 47)
                 (= (mem-read 8 (wrap 32 (+ backing-addr (- slash 4)))) 99)
                 (= (mem-read 8 (wrap 32 (+ backing-addr (- slash 3)))) 111)
                 (= (mem-read 8 (wrap 32 (+ backing-addr (- slash 2)))) 100)
                 (= (mem-read 8 (wrap 32 (+ backing-addr (1- slash)))) 101))
        (setq base-len (- slash 5)))
      (when (> (+ base-len 8) 511)
        (setq *fs-root-len* 0)
        (return-from cafe-fs-set-root-from-image nil))
      (dotimes (i base-len)
        (setf (aref *fs-root* i) (mem-read 8 (wrap 32 (+ backing-addr i)))))
      ;; Append "/content"
      (setf (aref *fs-root* base-len) 47
            (aref *fs-root* (1+ base-len)) 99
            (aref *fs-root* (+ base-len 2)) 111
            (aref *fs-root* (+ base-len 3)) 110
            (aref *fs-root* (+ base-len 4)) 116
            (aref *fs-root* (+ base-len 5)) 101
            (aref *fs-root* (+ base-len 6)) 110
            (aref *fs-root* (+ base-len 7)) 116
            *fs-root-len* (+ base-len 8))))
  nil)

(defun cafe-fs-prefix-vol-content-p (path-ea)
  "Non-zero when guest string at PATH-EA starts with \"/vol/content\" followed by NUL or '/'."
  (declare (type u32 path-ea))
  (if (and (= (cafe-hw-read8 path-ea) 47)
           (= (cafe-hw-read8 (wrap 32 (1+ path-ea))) 118)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 2))) 111)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 3))) 108)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 4))) 47)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 5))) 99)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 6))) 111)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 7))) 110)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 8))) 116)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 9))) 101)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 10))) 110)
           (= (cafe-hw-read8 (wrap 32 (+ path-ea 11))) 116)
           (let ((c12 (cafe-hw-read8 (wrap 32 (+ path-ea 12)))))
             (declare (type u8 c12))
             (or (= c12 0) (= c12 47))))
      1
      0))

(defun cafe-fs-suffix-safe-p (start end)
  "Non-zero when +cafe-fs-path-buf+[START..END) contains no backslash, colon or \"..\" segment."
  (declare (type u32 start end))
  (let ((i start) (seg-dots 0) (seg-len 0))
    (declare (type u32 i seg-dots seg-len))
    (loop while (< i end) do
      (let ((ch (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ i)))))
        (declare (type u8 ch))
        (when (or (= ch 92) (= ch 58)) ; reject '\\' and ':' (Windows separators / drive letters)
          (return-from cafe-fs-suffix-safe-p 0))
        (if (= ch 47)
            (progn
              (when (and (= seg-len 2) (= seg-dots 2)) (return-from cafe-fs-suffix-safe-p 0))
              (setq seg-dots 0 seg-len 0))
            (progn
              (when (= ch 46) (setq seg-dots (1+ seg-dots)))
              (setq seg-len (1+ seg-len))))
        (setq i (1+ i))))
    (if (and (= seg-len 2) (= seg-dots 2)) 0 1)))

(defun cafe-fs-build-host-path-with-root (guest-ea use-update)
  "Resolve guest Cafe OS path at GUEST-EA under *fs-update-root* (USE-UPDATE /= 0) or *fs-root* -> byte length, or 0."
  (declare (type u32 guest-ea use-update))
  (let ((rlen (if (/= use-update 0) *fs-update-root-len* *fs-root-len*)))
    (declare (type u32 rlen))
    (when (or (= guest-ea 0) (= rlen 0))
      (return-from cafe-fs-build-host-path-with-root 0))
    (let ((out 0) (src guest-ea) (c0 (cafe-hw-read8 guest-ea)))
      (declare (type u32 out src) (type u8 c0))
      (when (= c0 0) (return-from cafe-fs-build-host-path-with-root 0))
      ;; Copy host root prefix
      (if (/= use-update 0)
          (dotimes (i rlen)
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-update-root* i))
            (setq out (1+ out)))
          (dotimes (i rlen)
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-root* i))
            (setq out (1+ out))))
      (let ((suffix-start out))
        (declare (type u32 suffix-start))
        (cond
          ((/= (cafe-fs-prefix-vol-content-p guest-ea) 0)
           (setq src (wrap 32 (+ guest-ea 12)))
           (when (= (cafe-hw-read8 src) 47) (setq src (wrap 32 (1+ src)))))
          ((= c0 47)
           ;; Leading '/' outside /vol/content (e.g. /vol/save or /vol/meta): not under content root
           (return-from cafe-fs-build-host-path-with-root 0))
          (t
           ;; Relative path: append any sub-path of *fs-cwd* past "/vol/content"
           (when (> *fs-cwd-len* 12)
             (let ((k 12))
               (declare (type u32 k))
               (loop while (< k *fs-cwd-len*) do
                 (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-host-path-with-root 0))
                 (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-cwd* k))
                 (setq out (1+ out) k (1+ k)))))))
        ;; Ensure separator before relative suffix
        (when (/= (cafe-hw-read8 src) 0)
          (when (and (> out 0) (/= (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ (1- out)))) 47))
            (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-host-path-with-root 0))
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) 47)
            (setq out (1+ out))))
        ;; Copy guest suffix
        (loop
          (let ((ch (cafe-hw-read8 src)))
            (declare (type u8 ch))
            (when (= ch 0) (return))
            (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-host-path-with-root 0))
            (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) ch)
            (setq out (1+ out) src (wrap 32 (1+ src)))))
        ;; Validate the entire relative suffix (both *fs-cwd* sub-path and guest-ea) for '..', '\\' and ':'
        (if (= (cafe-fs-suffix-safe-p suffix-start out) 0)
            0
            (progn
              (setq *fs-last-suffix-start* suffix-start
                    *fs-last-suffix-len* (- out suffix-start))
              out))))))

(defun cafe-fs-build-host-path (guest-ea)
  "Resolve guest Cafe OS path at GUEST-EA into +cafe-fs-path-buf+ under *fs-root* -> byte length, or 0."
  (declare (type u32 guest-ea))
  (cafe-fs-build-host-path-with-root guest-ea 0))

(defun cafe-fs-open-host-path (guest-ea)
  "Open host file for GUEST-EA, checking *fs-update-root* before *fs-root* -> host fd (>= 0) or -1."
  (declare (type u32 guest-ea))
  (when (> *fs-update-root-len* 0)
    (let ((ulen (cafe-fs-build-host-path-with-root guest-ea 1)))
      (declare (type u32 ulen))
      (when (> ulen 0)
        (let ((ufd (host-file-open +cafe-fs-path-buf+ ulen)))
          (declare (type s32 ufd))
          (when (>= ufd 0)
            (return-from cafe-fs-open-host-path ufd))))))
  (let ((plen (cafe-fs-build-host-path-with-root guest-ea 0)))
    (declare (type u32 plen))
    (if (= plen 0)
        -1
        (host-file-open +cafe-fs-path-buf+ plen))))

(defun cafe-fs-write-stat (stat-ea size flags)
  "Populate 0x64-byte Cafe OS FSStat struct at STAT-EA [WUT]."
  (declare (type u32 stat-ea flags) (type u64 size))
  (when (/= stat-ea 0)
    (dotimes (i #x64)
      (cafe-hw-write8 (wrap 32 (+ stat-ea i)) 0))
    (let* ((sz32 (wrap 32 (min size #xFFFFFFFF)))
           (alloc (logand (wrap 32 (+ sz32 4095)) #xFFFFF000)))
      (declare (type u32 sz32 alloc))
      (cafe-hw-write32 stat-ea flags)
      (cafe-hw-write32 (wrap 32 (+ stat-ea #x04)) #x00000666)
      (cafe-hw-write32 (wrap 32 (+ stat-ea #x10)) sz32)
      (cafe-hw-write32 (wrap 32 (+ stat-ea #x14)) alloc)))
  nil)

(defun cafe-fs-log-miss (path-ea)
  "Log the first 16 missing Cafe OS FS paths at --log 2."
  (declare (type u32 path-ea))
  (when (and (>= *fmt-verbose* 2) (<= *fs-misses* 16) (/= path-ea 0))
    (let ((p path-ea) (n 0))
      (declare (type u32 p n))
      (say-on 2 "cafe: fs miss ")
      (loop
        (let ((b (cafe-hw-read8 p)))
          (declare (type u8 b))
          (when (or (= b 0) (>= n 160)) (return))
          (host-write-char b)
          (setq p (wrap 32 (1+ p)) n (1+ n))))
      (host-newline)))
  nil)

(defun cafe-fs-build-rel-suffix (guest-ea)
  "Extract relative /vol/content suffix of GUEST-EA into +cafe-fs-path-buf+ -> length > 0 or 0."
  (declare (type u32 guest-ea))
  (when (= guest-ea 0) (return-from cafe-fs-build-rel-suffix 0))
  (let ((out 0) (src guest-ea) (c0 (cafe-hw-read8 guest-ea)))
    (declare (type u32 out src) (type u8 c0))
    (when (= c0 0) (return-from cafe-fs-build-rel-suffix 0))
    (cond
      ((/= (cafe-fs-prefix-vol-content-p guest-ea) 0)
       (setq src (wrap 32 (+ guest-ea 12)))
       (when (= (cafe-hw-read8 src) 47) (setq src (wrap 32 (1+ src)))))
      ((= c0 47) (return-from cafe-fs-build-rel-suffix 0))
      (t
       (when (> *fs-cwd-len* 12)
         (let ((k 12))
           (declare (type u32 k))
           (loop while (< k *fs-cwd-len*) do
             (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-rel-suffix 0))
             (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) (aref *fs-cwd* k))
             (setq out (1+ out) k (1+ k))))
         (when (and (> out 0) (/= (cafe-hw-read8 src) 0)
                    (/= (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ (1- out)))) 47))
           (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-rel-suffix 0))
           (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) 47)
           (setq out (1+ out))))))
    (loop
      (let ((ch (cafe-hw-read8 src)))
        (declare (type u8 ch))
        (when (= ch 0) (return))
        (when (>= out +cafe-fs-path-max+) (return-from cafe-fs-build-rel-suffix 0))
        (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ out)) ch)
        (setq out (1+ out) src (wrap 32 (1+ src)))))
    (if (and (> out 0) (/= (cafe-fs-suffix-safe-p 0 out) 0))
        (progn
          (setq *fs-last-suffix-start* 0 *fs-last-suffix-len* out)
          out)
        0)))

(defun cafe-fs-open (path-ea out-handle)
  "FSOpenFile: open host file under update overlay, content root, or mounted disc FST -> 0 or negative FSStatus [WUT]."
  (declare (type u32 path-ea out-handle))
  (let ((fd (cafe-fs-open-host-path path-ea))
        (dent -1))
    (declare (type s32 fd dent))
    (when (< fd 0)
      (let ((rlen (cafe-fs-build-rel-suffix path-ea)))
        (declare (type u32 rlen))
        (when (> rlen 0)
          (setq dent (cafe-hw-disc-find +cafe-fs-path-buf+ rlen)))))
    (when (and (< fd 0) (< dent 0))
      (setq *fs-misses* (+ *fs-misses* 1))
      (cafe-fs-log-miss path-ea)
      (return-from cafe-fs-open +fs-status-not-found+))
    (dotimes (i +cafe-fs-max+)
      (when (= (aref *fs-used* i) 0)
        (let ((sz (if (>= fd 0)
                      (max 0 (host-file-size (wrap 32 fd)))
                      (the s64 (cafe-hw-disc-size (wrap 32 dent)))))
              (rlen (if (< *fs-last-suffix-len* +cafe-fs-rel-max+) *fs-last-suffix-len* 0))
              (base (* i +cafe-fs-rel-max+)))
          (declare (type s64 sz) (type u32 rlen base))
          (dotimes (k rlen)
            (setf (aref *fs-rel* (+ base k))
                  (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ *fs-last-suffix-start* k)))))
          (setf (aref *fs-rel-len* i) (wrap 16 rlen)
                (aref *fs-used* i) 1
                (aref *fs-host-fd* i) fd
                (aref *fs-disc-ent* i) dent
                (aref *fs-pos* i) 0
                (aref *fs-size* i) (wrap 64 sz)
                *fs-opens* (+ *fs-opens* 1))
          (when (/= out-handle 0)
            (cafe-hw-write32 out-handle (1+ i)))
          (return-from cafe-fs-open +fs-status-ok+))))
    (when (>= fd 0) (host-file-close (wrap 32 fd)))
    +fs-status-max+))

(defun cafe-fs-close (handle)
  "FSCloseFile: close 1-based FSFileHandle HANDLE -> FS_STATUS_OK [WUT]."
  (declare (type u32 handle))
  (when (and (>= handle 1) (<= handle +cafe-fs-max+))
    (let ((slot (1- handle)))
      (declare (type u32 slot))
      (when (/= (aref *fs-used* slot) 0)
        (when (>= (aref *fs-host-fd* slot) 0)
          (host-file-close (wrap 32 (aref *fs-host-fd* slot))))
        (setf (aref *fs-used* slot) 0 (aref *fs-host-fd* slot) -1 (aref *fs-disc-ent* slot) -1
              (aref *fs-pos* slot) 0 (aref *fs-size* slot) 0
              (aref *fs-rel-len* slot) 0))))
  +fs-status-ok+)

(defun cafe-fs-stat-path (path-ea stat-ea)
  "FSGetStat: stat host file under update overlay, content root, or mounted disc FST -> 0 or -6 [WUT]."
  (declare (type u32 path-ea stat-ea))
  (let ((fd (cafe-fs-open-host-path path-ea)))
    (declare (type s32 fd))
    (when (>= fd 0)
      (let ((sz (max 0 (host-file-size (wrap 32 fd)))))
        (declare (type s64 sz))
        (host-file-close (wrap 32 fd))
        (cafe-fs-write-stat stat-ea (wrap 64 sz) +fs-stat-file+)
        (return-from cafe-fs-stat-path +fs-status-ok+)))
    (let ((rlen (cafe-fs-build-rel-suffix path-ea)))
      (declare (type u32 rlen))
      (when (> rlen 0)
        (let ((dent (cafe-hw-disc-find +cafe-fs-path-buf+ rlen)))
          (declare (type s32 dent))
          (when (>= dent 0)
            (cafe-fs-write-stat stat-ea (the u64 (cafe-hw-disc-size (wrap 32 dent))) +fs-stat-file+)
            (return-from cafe-fs-stat-path +fs-status-ok+)))))
    +fs-status-not-found+))

(defun cafe-fs-stat-file (handle stat-ea)
  "FSGetStatFile: stat open 1-based HANDLE into 0x64-byte FSStat at STAT-EA -> 0 or -6 [WUT]."
  (declare (type u32 handle stat-ea))
  (if (or (< handle 1) (> handle +cafe-fs-max+) (= (aref *fs-used* (1- handle)) 0))
      +fs-status-not-found+
      (progn
        (cafe-fs-write-stat stat-ea (aref *fs-size* (1- handle)) +fs-stat-file+)
        +fs-status-ok+)))

(defun cafe-fs-read-at (handle dst-ea size count pos advance-p)
  "FSReadFile / FSReadFileWithPos: read COUNT items of SIZE bytes from HANDLE at POS -> items read [WUT]."
  (declare (type u32 handle dst-ea size count advance-p) (type u64 pos))
  (when (or (< handle 1) (> handle +cafe-fs-max+) (= size 0) (= count 0) (= dst-ea 0))
    (return-from cafe-fs-read-at 0))
  (let ((slot (1- handle)))
    (declare (type u32 slot))
    (when (or (= (aref *fs-used* slot) 0)
              (and (< (aref *fs-host-fd* slot) 0) (< (aref *fs-disc-ent* slot) 0)))
      (return-from cafe-fs-read-at +fs-status-not-found+))
    (let* ((host-fd (aref *fs-host-fd* slot))
           (disc-ent (aref *fs-disc-ent* slot))
           (fsize (aref *fs-size* slot))
           (want (min (* (the u64 size) (the u64 count)) (if (< pos fsize) (- fsize pos) 0)))
           (done 0))
      (declare (type s32 host-fd disc-ent) (type u64 fsize want done))
      (loop while (< done want) do
        (let* ((chunk (wrap 32 (min +cafe-fs-io-chunk+ (- want done))))
               (got (if (>= host-fd 0)
                        (host-file-read (wrap 32 host-fd) (+ pos done) +cafe-fs-io-buf+ chunk)
                        (the s64 (cafe-hw-disc-read (wrap 32 disc-ent) (+ pos done) +cafe-fs-io-buf+ chunk)))))
          (declare (type u32 chunk) (type s64 got))
          (when (<= got 0) (return))
          (let ((n (wrap 32 got)))
            (declare (type u32 n))
            (dotimes (i n)
              (cafe-hw-write8 (wrap 32 (+ dst-ea (wrap 32 done) i))
                              (mem-read 8 (wrap 32 (+ +cafe-fs-io-buf+ i)))))
            (setq done (+ done (the u64 n))))))
      (when (/= advance-p 0)
        (setf (aref *fs-pos* slot) (+ pos done)))
      (setq *fs-reads* (+ *fs-reads* 1))
      (wrap 32 (floor done (the u64 size))))))

(defun cafe-fs-get-pos (handle out-pos)
  "FSGetPosFile: store current file position of HANDLE into *OUT-POS -> 0 or -6 [WUT]."
  (declare (type u32 handle out-pos))
  (if (or (< handle 1) (> handle +cafe-fs-max+) (= (aref *fs-used* (1- handle)) 0))
      +fs-status-not-found+
      (progn
        (when (/= out-pos 0)
          (cafe-hw-write32 out-pos (wrap 32 (aref *fs-pos* (1- handle)))))
        +fs-status-ok+)))

(defun cafe-fs-set-pos (handle pos)
  "FSSetPosFile: seek open HANDLE to POS -> 0 or -6 [WUT]."
  (declare (type u32 handle pos))
  (if (or (< handle 1) (> handle +cafe-fs-max+) (= (aref *fs-used* (1- handle)) 0))
      +fs-status-not-found+
      (progn
        (setf (aref *fs-pos* (1- handle)) (the u64 pos))
        +fs-status-ok+)))

(defun cafe-fs-change-dir (path-ea)
  "FSChangeDir: update *fs-cwd* only for confined /vol/content paths with no '..', '\\' or ':' [WUT]."
  (declare (type u32 path-ea))
  (when (= path-ea 0) (return-from cafe-fs-change-dir +fs-status-not-found+))
  (let ((c0 (cafe-hw-read8 path-ea)))
    (declare (type u8 c0))
    (when (or (= c0 0) (and (= c0 47) (= (cafe-fs-prefix-vol-content-p path-ea) 0)))
      (return-from cafe-fs-change-dir +fs-status-not-found+))
    ;; Stage candidate cwd into +cafe-fs-path-buf+ and validate before committing to *fs-cwd*
    (let ((n 0) (src path-ea))
      (declare (type u32 n src))
      (when (/= c0 47)
        (dotimes (i *fs-cwd-len*)
          (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ n)) (aref *fs-cwd* i))
          (setq n (1+ n)))
        (when (and (> n 0) (/= (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ (1- n)))) 47))
          (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ n)) 47)
          (setq n (1+ n))))
      (loop
        (let ((ch (cafe-hw-read8 src)))
          (declare (type u8 ch))
          (when (= ch 0) (return))
          (when (>= n 255) (return-from cafe-fs-change-dir +fs-status-not-found+))
          (mem-write 8 (wrap 32 (+ +cafe-fs-path-buf+ n)) ch)
          (setq n (1+ n) src (wrap 32 (1+ src)))))
      (when (or (< n 12) (= (cafe-fs-suffix-safe-p 12 n) 0))
        (return-from cafe-fs-change-dir +fs-status-not-found+))
      (dotimes (i n)
        (setf (aref *fs-cwd* i) (mem-read 8 (wrap 32 (+ +cafe-fs-path-buf+ i)))))
      (setq *fs-cwd-len* n)))
  +fs-status-ok+)

(defun cafe-fs-get-cwd (buf max-len)
  "FSGetCwd: copy NUL-terminated *fs-cwd* into guest BUF -> 0 [WUT]."
  (declare (type u32 buf max-len))
  (when (and (/= buf 0) (> max-len *fs-cwd-len*))
    (dotimes (i *fs-cwd-len*)
      (cafe-hw-write8 (wrap 32 (+ buf i)) (aref *fs-cwd* i)))
    (cafe-hw-write8 (wrap 32 (+ buf *fs-cwd-len*)) 0))
  +fs-status-ok+)
