;;;; firmware.lisp - user-supplied firmware archives (registered .nca, system/archives/<id>.romfs, fonts/).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Loads a firmware directory (--firmware DIR) in MLE and HLE builds so
;;;; system data archives (MiiModel 0100000000000802, SystemVersion
;;;; 0100000000000809, TimeZoneBinary 010000000000080E, shared fonts
;;;; 0100000000000810..0816, NgWord/NgWord2 010000000000080A/0823,
;;;; ErrorMessage 0100000000000801, library applets 01000000000010XX, etc.)
;;;; and shared fonts (.bfttf / .ttf) come from the user's firmware dump
;;;; when provided, falling back cleanly to xspe's built-in synthesized
;;;; system archives and stand-in fonts when absent (ported from ScarletNX's
;;;; fs.c archive_node and pl.c fonts_fill conventions).
;;;;
;;;; Accepted directory layouts under --firmware DIR:
;;;;   * DIR/*.nca and DIR/registered/*.nca (plus split-NCA DIR/*.nca/00)
;;;;     decrypted in place through nca.lisp and keys.lisp (AES-XTS header,
;;;;     AES-CTR RomFS section; keys are zeroed after scan).
;;;;   * DIR/system/archives/<16-hex-id>.romfs, DIR/<16-hex-id>.romfs, or
;;;;     DIR/<16-hex-id>/romfs.bin (extracted RomFS images, no keys needed).
;;;;   * DIR/fonts/<FontName>.bfttf (XOR-decrypted in place) or .ttf.

(in-package :os.horizon)

(defconstant +fw-max+ 256)
(defconstant +fw-path-max+ 512)
(defconstant +fw-pool-max+ 65536)
(defconstant +fw-chunk+ #x10000)

(defconstant +fw-kind-none+ 0)
(defconstant +fw-kind-nca+ 1)
(defconstant +fw-kind-romfs+ 2)

;; Known system data archive IDs
(defconstant +fw-id-errormessage+ #x0100000000000801)
(defconstant +fw-id-miimodel+ #x0100000000000802)
(defconstant +fw-id-systemversion+ #x0100000000000809)
(defconstant +fw-id-ngword+ #x010000000000080A)
(defconstant +fw-id-timezone+ #x010000000000080E)
(defconstant +fw-id-font-ext+ #x0100000000000810)
(defconstant +fw-id-font-std+ #x0100000000000811)
(defconstant +fw-id-font-kr+ #x0100000000000812)
(defconstant +fw-id-font-tc+ #x0100000000000813)
(defconstant +fw-id-font-sc+ #x0100000000000814)
(defconstant +fw-id-font-ext-sc+ #x0100000000000815)
(defconstant +fw-id-font-ext2+ #x0100000000000816)
(defconstant +fw-id-ngword2+ #x0100000000000823)

(defconstant +fw-bfttf-magic+ #x36F81A1E)
(defconstant +fw-bfttf-key+ #x49621806)

(declaim (type (simple-array u8 (512)) *fw-dir*)
         (type (simple-array u8 (65536)) *fw-path-pool*)
         (type u32 *fw-dir-len* *fw-path-used* *fw-scanned* *fw-count* *fw-active-idx* *fw-version-loaded*)
         (type (signed-byte 32) *fw-active-h*)
         (type (simple-array u64 (256)) *fw-title* *fw-fsize* *fw-romfs-off* *fw-romfs-size*)
         (type (simple-array u32 (256)) *fw-path* *fw-path-len* *fw-sec-start* *fw-sec-end*)
         (type (simple-array u8 (256)) *fw-kind* *fw-ctype* *fw-sec* *fw-crypt* *fw-plain* *fw-keyed*
               *fw-version-bytes*)
         (type (simple-array u8 (4096)) *fw-key*)
         (type (simple-array u8 (2048)) *fw-ctr*)
         (type u64 *fw-found-off* *fw-found-size*))

(defparameter *fw-dir* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *fw-path-pool* (make-array 65536 :element-type 'u8 :initial-element 0))
(defparameter *fw-dir-len* 0)
(defparameter *fw-path-used* 0)
(defparameter *fw-scanned* 0)
(defparameter *fw-count* 0)
(defparameter *fw-active-idx* +fw-max+)
(defparameter *fw-active-h* -1)
(defparameter *fw-title* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *fw-fsize* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *fw-romfs-off* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *fw-romfs-size* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *fw-path* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *fw-path-len* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *fw-sec-start* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *fw-sec-end* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *fw-kind* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-ctype* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-sec* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-crypt* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-plain* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-keyed* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-key* (make-array 4096 :element-type 'u8 :initial-element 0))
;; Derived section keys are runtime-only and never serialized into save states
(define-run-variables *fw-key*)
(defparameter *fw-ctr* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *fw-version-bytes* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *fw-version-loaded* 0)
(defparameter *fw-found-off* 0)
(defparameter *fw-found-size* 0)

(defun fw-close-active ()
  "close the currently open firmware archive file handle, if any"
  (when (>= *fw-active-h* 0)
    (host-file-close (wrap 32 *fw-active-h*))
    (setq *fw-active-h* -1 *fw-active-idx* +fw-max+))
  nil)

(defun fw-reset ()
  "forget all indexed firmware archives, keys, and cached version bytes (preserves *FW-DIR*)"
  (fw-close-active)
  (setq *fw-scanned* 0 *fw-count* 0 *fw-path-used* 0 *fw-version-loaded* 0 *fw-found-off* 0 *fw-found-size* 0)
  (dotimes (i +fw-max+)
    (setf (aref *fw-title* i) 0 (aref *fw-kind* i) 0 (aref *fw-ctype* i) 0
          (aref *fw-path* i) 0 (aref *fw-path-len* i) 0
          (aref *fw-fsize* i) 0 (aref *fw-romfs-off* i) 0 (aref *fw-romfs-size* i) 0
          (aref *fw-sec* i) 0 (aref *fw-sec-start* i) 0 (aref *fw-sec-end* i) 0
          (aref *fw-crypt* i) 0 (aref *fw-plain* i) 0 (aref *fw-keyed* i) 0))
  (dotimes (i 4096) (setf (aref *fw-key* i) 0))
  (dotimes (i 2048) (setf (aref *fw-ctr* i) 0))
  (dotimes (i 256) (setf (aref *fw-version-bytes* i) 0))
  nil)

(defun fw-set-dir (path len)
  "configure the firmware root directory from LEN bytes at flat PATH (LEN 0 clears it)"
  (declare (type u32 path len))
  (fw-reset)
  (let ((n (min len +fw-path-max+)))
    (declare (type u32 n))
    (loop while (and (> n 0) (path-sep-p (mem-read 8 (+ path (- n 1)))))
          do (setq n (- n 1)))
    (dotimes (i n) (setf (aref *fw-dir* i) (mem-read 8 (+ path i))))
    (setq *fw-dir-len* n))
  nil)

;;; ---- small path and string helpers --------------------------------------------------------

(defun fw-lower (c)
  (declare (type u8 c))
  (if (and (>= c 65) (<= c 90)) (+ c 32) c))

(defun fw-hex-digit (c)
  "hex digit value 0..15 of ASCII byte C, or 16 if not hex"
  (declare (type u8 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (t 16)))

(defun fw-parse-hex16 (ea)
  "parse 16 hex digits at EA -> title ID, or 0 on invalid digit"
  (declare (type u32 ea))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i 16 v)
      (let ((d (fw-hex-digit (mem-read 8 (+ ea i)))))
        (declare (type u8 d))
        (when (>= d 16) (return-from fw-parse-hex16 0))
        (setq v (logior (ash v 4) d))))))

(defmacro fw-ends-ci (ea len suffix)
  (let ((n (length suffix)))
    `(and (>= ,len ,n)
          ,@(loop for i below n
                  collect `(= (fw-lower (mem-read 8 (+ ,ea (- ,len ,n) ,i)))
                              ,(char-code (char-downcase (char suffix i))))))))

(defmacro fw-eq-ci (ea len text)
  (let ((n (length text)))
    `(and (= ,len ,n)
          ,@(loop for i below n
                  collect `(= (fw-lower (mem-read 8 (+ ,ea ,i)))
                              ,(char-code (char-downcase (char text i))))))))

(defmacro fw-put-lit (ea text)
  `(progn
     ,@(loop for c across text for i from 0 collect `(mem-write 8 (+ ,ea ,i) ,(char-code c)))
     ,(length text)))

(defun fw-join-path (dst dir dlen name nlen)
  "write DIR '/' NAME at DST -> total byte length"
  (declare (type u32 dst dir dlen name nlen))
  (dotimes (i dlen) (mem-write 8 (+ dst i) (mem-read 8 (+ dir i))))
  (mem-write 8 (+ dst dlen) 47) ; '/'
  (dotimes (i nlen) (mem-write 8 (+ dst dlen 1 i) (mem-read 8 (+ name i))))
  (+ dlen 1 nlen))

(defun fw-pool-copy (src len)
  "store LEN bytes from flat SRC in *FW-PATH-POOL* -> pool offset + 1, or 0 if full"
  (declare (type u32 src len))
  (if (> (+ *fw-path-used* len) +fw-pool-max+)
      0
      (let ((off *fw-path-used*))
        (declare (type u32 off))
        (dotimes (i len) (setf (aref *fw-path-pool* (+ off i)) (mem-read 8 (+ src i))))
        (setq *fw-path-used* (+ off len))
        (+ off 1))))

(defun fw-copy-to-wide (src dst n)
  "copy N bytes from flat SRC to wide DST"
  (declare (type u32 src n) (type u64 dst))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (<= (+ i 4) n) do
      (ww32 (+ dst i) (at32 src i))
      (setq i (+ i 4)))
    (loop while (< i n) do
      (ww8 (+ dst i) (mem-read 8 (+ src i)))
      (setq i (+ i 1))))
  nil)

;;; ---- archive table indexing ---------------------------------------------------------------

(defun fw-find-raw (tid)
  "index of TID in *FW-TITLE* (without triggering a scan), or +FW-MAX+"
  (declare (type u64 tid))
  (dotimes (i *fw-count* +fw-max+)
    (when (= (aref *fw-title* i) tid) (return-from fw-find-raw i))))

(defun fw-alloc-slot (tid ctype rsize)
  "find existing slot to replace for TID (preferring Data over Program, or larger RomFS) or allocate a new one ->
   slot index, or +FW-MAX+ to skip"
  (declare (type u64 tid rsize) (type u8 ctype))
  (let ((ex (fw-find-raw tid)))
    (declare (type u32 ex))
    (cond ((< ex +fw-max+)
           (if (or (and (= ctype 3) (/= (aref *fw-ctype* ex) 3))
                   (and (= ctype (aref *fw-ctype* ex)) (> rsize (aref *fw-romfs-size* ex))))
               ex
               +fw-max+))
          ((< *fw-count* +fw-max+)
           (let ((idx *fw-count*))
             (declare (type u32 idx))
             (setq *fw-count* (+ *fw-count* 1))
             idx))
          (t +fw-max+))))

(defun fw-index-romfs (tid path plen)
  "register an extracted raw RomFS file at flat PATH/PLEN for title TID"
  (declare (type u64 tid) (type u32 path plen))
  (let ((h (host-file-open path plen)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from fw-index-romfs nil))
    (let ((sz (host-file-size h)))
      (declare (type (signed-byte 64) sz))
      (host-file-close (wrap 32 h))
      (when (< sz #x50) (return-from fw-index-romfs nil))
      (let ((idx (fw-alloc-slot tid 3 (wrap 64 sz))))
        (declare (type u32 idx))
        (when (< idx +fw-max+)
          (let ((sp (fw-pool-copy path plen)))
            (declare (type u32 sp))
            (when (/= sp 0)
              (setf (aref *fw-title* idx) tid
                    (aref *fw-kind* idx) +fw-kind-romfs+
                    (aref *fw-ctype* idx) 3
                    (aref *fw-path* idx) (- sp 1)
                    (aref *fw-path-len* idx) plen
                    (aref *fw-fsize* idx) (wrap 64 sz)
                    (aref *fw-romfs-off* idx) 0
                    (aref *fw-romfs-size* idx) (wrap 64 sz))))))))
  nil)

(defun fw-index-nca (path plen)
  "open NCA at flat PATH/PLEN in scratch slot 2; if Data(3) or Program(0) with a RomFS section, index it"
  (declare (type u32 path plen))
  (let ((h (host-file-open path plen)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from fw-index-nca nil))
    (let ((sz (host-file-size h)))
      (declare (type (signed-byte 64) sz))
      (when (and (>= sz nca-header-bytes)
                 (= (nca-open 2 h 0 (wrap 64 sz) path plen) fmt-ok))
        (let ((ctype (nca-type 2))
              (tid (nca-title 2)))
          (declare (type u8 ctype) (type u64 tid))
          ;; Index Data (3) system archives and Program (0) system/library applets
          (when (and (or (= ctype 3) (= ctype 0)) (/= tid 0))
            (let ((rsec 4))
              (declare (type u32 rsec))
              (dotimes (s 4)
                (when (and (= rsec 4) (nca-sec-present 2 s) (= (nca-sec-hash 2 s) 3))
                  (setq rsec s)))
              (when (and (< rsec 4) (= (nca-key-setup 2) fmt-ok))
                (let* ((fsh (nca-fsh 2 rsec))
                       (sec-bytes (- (nca-sec-end 2 rsec) (nca-sec-start 2 rsec)))
                       (roff (at64 fsh #x90))
                       (rsize (at64 fsh #x98))
                       (crypt (nca-sec-crypt 2 rsec)))
                  (declare (type u32 fsh crypt) (type u64 sec-bytes roff rsize))
                  (when (and (>= rsize #x50)
                             (<= roff sec-bytes)
                             (<= rsize (- sec-bytes roff))
                             (or (= (aref *nca-plain* 2) 1) (= crypt 1)
                                 (and (= crypt 3) (= (aref *nca-keyed* 2) 1))))
                    (let ((idx (fw-alloc-slot tid ctype rsize)))
                      (declare (type u32 idx))
                      (when (< idx +fw-max+)
                        (let ((sp (fw-pool-copy path plen)))
                          (declare (type u32 sp))
                          (when (/= sp 0)
                            (setf (aref *fw-title* idx) tid
                                  (aref *fw-kind* idx) +fw-kind-nca+
                                  (aref *fw-ctype* idx) ctype
                                  (aref *fw-path* idx) (- sp 1)
                                  (aref *fw-path-len* idx) plen
                                  (aref *fw-fsize* idx) (wrap 64 sz)
                                  (aref *fw-sec* idx) (wrap 8 rsec)
                                  (aref *fw-sec-start* idx) (at32 (aref *nca-hdr* 2) (+ #x240 (* #x10 rsec)))
                                  (aref *fw-sec-end* idx) (at32 (aref *nca-hdr* 2) (+ #x244 (* #x10 rsec)))
                                  (aref *fw-crypt* idx) (wrap 8 crypt)
                                  (aref *fw-plain* idx) (wrap 8 (aref *nca-plain* 2))
                                  (aref *fw-keyed* idx) (wrap 8 (aref *nca-keyed* 2))
                                  (aref *fw-romfs-off* idx) roff
                                  (aref *fw-romfs-size* idx) rsize)
                            (dotimes (i 16)
                              (setf (aref *fw-key* (+ (* 16 idx) i)) (aref *nca-key* (+ 32 i))))
                            (dotimes (i 8)
                              (setf (aref *fw-ctr* (+ (* 8 idx) i)) (mem-read 8 (+ fsh #x140 i)))))))))))))))
      (host-file-close (wrap 32 h))
      (setf (aref *nca-h* 2) -1)))
  nil)

(defun fw-scan-dir (dir dlen allow-sub)
  "scan directory DIR/DLEN for .nca files, split .nca/00 folders, <tid>.romfs files, and <tid>/romfs.bin folders"
  (declare (type u32 dir dlen allow-sub))
  (let* ((top *stage-top*)
         (name (stage-alloc 512))
         (full (stage-alloc 1024))
         (sub (stage-alloc 1024))
         (i 0))
    (declare (type u32 top name full sub i))
    (when (and (/= name 0) (/= full 0) (/= sub 0))
      (loop
        (let ((r (host-file-dirent dir dlen i name 512)))
          (declare (type (signed-byte 32) r))
          (when (< r 0) (return))
          (let ((is-dir (if (/= (logand r #x10000) 0) 1 0))
                (nlen (wrap 32 (logand r #xFFFF))))
            (declare (type u32 is-dir nlen))
            (when (<= (+ dlen 1 nlen) 1020)
              (let ((flen (fw-join-path full dir dlen name nlen)))
                (declare (type u32 flen))
                (cond
                  ;; Regular .nca file
                  ((and (= is-dir 0) (fw-ends-ci name nlen ".nca"))
                   (fw-index-nca full flen))
                  ;; Split .nca directory containing "00"
                  ((and (= is-dir 1) (fw-ends-ci name nlen ".nca") (<= (+ flen 3) 1020))
                   (let ((s2 (+ sub 0)))
                     (declare (type u32 s2))
                     (dotimes (k flen) (mem-write 8 (+ s2 k) (mem-read 8 (+ full k))))
                     (fw-put-lit (+ s2 flen) "/00")
                     (fw-index-nca s2 (+ flen 3))))
                  ;; Extracted <16-hex-tid>.romfs file
                  ((and (= is-dir 0) (= nlen 22) (fw-ends-ci name nlen ".romfs"))
                   (let ((tid (fw-parse-hex16 name)))
                     (declare (type u64 tid))
                     (when (/= tid 0) (fw-index-romfs tid full flen))))
                  ;; Extracted <16-hex-tid>/romfs.bin folder
                  ((and (= is-dir 1) (= nlen 16) (<= (+ flen 10) 1020))
                   (let ((tid (fw-parse-hex16 name)))
                     (declare (type u64 tid))
                     (when (/= tid 0)
                       (dotimes (k flen) (mem-write 8 (+ sub k) (mem-read 8 (+ full k))))
                       (fw-put-lit (+ sub flen) "/romfs.bin")
                       (fw-index-romfs tid sub (+ flen 10)))))
                  ;; Subdirectories registered/ or system/archives/
                  ((and (= is-dir 1) (= allow-sub 1) (fw-eq-ci name nlen "registered"))
                   (fw-scan-dir full flen 0))
                  ((and (= is-dir 1) (= allow-sub 1) (fw-eq-ci name nlen "system") (<= (+ flen 9) 1020))
                   (dotimes (k flen) (mem-write 8 (+ sub k) (mem-read 8 (+ full k))))
                   (fw-put-lit (+ sub flen) "/archives")
                   (fw-scan-dir sub (+ flen 9) 0))))))
          (setq i (+ i 1)))))
    (setq *stage-top* top))
  nil)

;;; ---- reading firmware archives & RomFS files ----------------------------------------------

(defun fw-activate (idx)
  "ensure firmware archive IDX is open and ready to read (slot 2 if NCA) -> 0 on success, -1 on error"
  (declare (type u32 idx))
  (when (>= idx *fw-count*) (return-from fw-activate -1))
  (when (and (= *fw-active-idx* idx) (>= *fw-active-h* 0)) (return-from fw-activate 0))
  (fw-close-active)
  (let* ((top *stage-top*)
         (plen (aref *fw-path-len* idx))
         (poff (aref *fw-path* idx))
         (pbuf (stage-alloc plen))
         (h -1))
    (declare (type u32 top plen poff pbuf) (type (signed-byte 32) h))
    (when (/= pbuf 0)
      (dotimes (i plen) (mem-write 8 (+ pbuf i) (aref *fw-path-pool* (+ poff i))))
      (setq h (host-file-open pbuf plen)))
    (setq *stage-top* top)
    (when (< h 0) (return-from fw-activate -1))
    (setq *fw-active-h* h *fw-active-idx* idx)
    (when (= (aref *fw-kind* idx) +fw-kind-nca+)
      (when (= (aref *nca-hdr* 2) 0) (nca-reset))
      (nca-slot-clear-sparse 2)
      (nca-slot-clear-ncz 2)
      (let* ((hdr (aref *nca-hdr* 2))
             (sec (aref *fw-sec* idx))
             (fsh (+ hdr #x400 (* #x200 sec))))
        (declare (type u32 hdr sec fsh))
        (guest-zero hdr nca-header-bytes)
        ;; Write section table entry (start/end in 0x200 units)
        (let ((st (aref *fw-sec-start* idx))
              (en (aref *fw-sec-end* idx))
              (ent (+ hdr #x240 (* #x10 sec))))
          (declare (type u32 st en ent))
          (dotimes (b 4)
            (mem-write 8 (+ ent b) (ldb (byte 8 (* 8 b)) st))
            (mem-write 8 (+ ent 4 b) (ldb (byte 8 (* 8 b)) en))))
        ;; Write section header hash=3 (RomFS), crypt, and counter upper half
        (mem-write 8 (+ fsh 3) 3)
        (mem-write 8 (+ fsh 4) (aref *fw-crypt* idx))
        (dotimes (i 8) (mem-write 8 (+ fsh #x140 i) (aref *fw-ctr* (+ (* 8 idx) i))))
        (setf (aref *nca-h* 2) h
              (aref *nca-at* 2) 0
              (aref *nca-size* 2) (aref *fw-fsize* idx)
              (aref *nca-packed-size* 2) (aref *fw-fsize* idx)
              (aref *nca-name* 2) 0
              (aref *nca-name-len* 2) 0
              (aref *nca-plain* 2) (aref *fw-plain* idx)
              (aref *nca-keyed* 2) (aref *fw-keyed* idx))
        (dotimes (i 16) (setf (aref *nca-key* (+ 32 i)) (aref *fw-key* (+ (* 16 idx) i))))))
    0))

(defun fw-romfs-size (idx)
  "byte size of firmware archive IDX's RomFS image"
  (declare (type u32 idx))
  (if (< idx *fw-count*) (aref *fw-romfs-size* idx) 0))

(defun fw-read-flat (idx off ea n)
  "read N bytes at OFF of firmware archive IDX's RomFS into flat EA -> 0, or -1 on error"
  (declare (type u32 idx ea n) (type u64 off))
  (when (= n 0) (return-from fw-read-flat 0))
  (when (or (>= idx *fw-count*)
            (> off (aref *fw-romfs-size* idx))
            (> n (- (aref *fw-romfs-size* idx) off)))
    (return-from fw-read-flat -1))
  (when (/= (fw-activate idx) 0) (return-from fw-read-flat -1))
  (if (= (aref *fw-kind* idx) +fw-kind-romfs+)
      (if (= (host-file-read (wrap 32 *fw-active-h*) off ea n) n) 0 -1)
      (nca-read 2 (aref *fw-sec* idx) (+ (aref *fw-romfs-off* idx) off) ea n)))

(defun fw-read-wide (idx off dst size)
  "read SIZE bytes at OFF of firmware archive IDX's RomFS into wide DST -> 0, or -1 on error"
  (declare (type u32 idx) (type u64 off dst size))
  (when (= size 0) (return-from fw-read-wide 0))
  (let* ((top *stage-top*)
         (chunk (min (wrap 32 (min size +fw-chunk+)) +fw-chunk+))
         (buf (stage-alloc chunk))
         (done 0)
         (r 0))
    (declare (type u32 top chunk buf) (type u64 done) (type (signed-byte 32) r))
    (if (= buf 0)
        (setq r -1)
        (loop while (and (= r 0) (< done size)) do
          (let ((m (wrap 32 (min (- size done) chunk))))
            (declare (type u32 m))
            (if (/= (fw-read-flat idx (+ off done) buf m) 0)
                (setq r -1)
                (progn
                  (fw-copy-to-wide buf (+ dst done) m)
                  (setq done (+ done m)))))))
    (setq *stage-top* top)
    r))

(defun fw-name-match-p (ea len name-ea name-len ext-mode)
  "EXT-MODE 0: exact match with NAME-EA/NAME-LEN; 1: ends with .bfttf; 2: ends with .ttf"
  (declare (type u32 ea len name-ea name-len ext-mode))
  (cond ((= ext-mode 1) (fw-ends-ci ea len ".bfttf"))
        ((= ext-mode 2) (fw-ends-ci ea len ".ttf"))
        ((/= len name-len) nil)
        (t (dotimes (i len t)
             (when (/= (mem-read 8 (+ ea i)) (mem-read 8 (+ name-ea i)))
               (return-from fw-name-match-p nil))))))

(defun fw-romfs-find-file (idx name-ea name-len ext-mode)
  "locate a file in firmware archive IDX's RomFS -> 1 (setting *FW-FOUND-OFF* and *FW-FOUND-SIZE*), or 0"
  (declare (type u32 idx name-ea name-len ext-mode))
  (setq *fw-found-off* 0 *fw-found-size* 0)
  (let* ((top *stage-top*) (hdr (stage-alloc #x50)) (found 0))
    (declare (type u32 top hdr found))
    (when (and (/= hdr 0) (= (fw-read-flat idx 0 hdr #x50) 0) (= (at64 hdr 0) #x50))
      (let ((ft-off (at64 hdr #x38))
            (ft-sz (at64 hdr #x40))
            (d-off (at64 hdr #x48)))
        (declare (type u64 ft-off ft-sz d-off))
        (when (and (> ft-sz 0) (<= ft-sz #x40000))
          (let ((ft (stage-alloc (wrap 32 ft-sz))))
            (declare (type u32 ft))
            (when (and (/= ft 0) (= (fw-read-flat idx ft-off ft (wrap 32 ft-sz)) 0))
              (let ((off 0) (lim (wrap 32 ft-sz)))
                (declare (type u32 off lim))
                (loop while (and (= found 0) (<= (+ off #x20) lim)) do
                  (let ((nl (at32 (+ ft off) #x1C)))
                    (declare (type u32 nl))
                    (if (> nl #x1000)
                        (return)
                        (let ((step (+ #x20 (logand (+ nl 3) (lognot 3)))))
                          (declare (type u32 step))
                          (when (and (<= (+ off step) lim)
                                     (fw-name-match-p (+ ft off #x20) nl name-ea name-len ext-mode))
                            (let ((rsize (aref *fw-romfs-size* idx))
                                  (foff (at64 (+ ft off) 8))
                                  (fsz (at64 (+ ft off) #x10)))
                              (declare (type u64 rsize foff fsz))
                              (when (and (<= d-off rsize)
                                         (<= foff (- rsize d-off))
                                         (<= fsz (- (- rsize d-off) foff)))
                                (setq *fw-found-off* (+ d-off foff)
                                      *fw-found-size* fsz
                                      found 1))))
                          (setq off (+ off step))))))))))))
    (setq *stage-top* top)
    found))

(defun fw-load-system-version ()
  "if SystemVersion (0100000000000809) is indexed, load its 256-byte /file into *FW-VERSION-BYTES*"
  (let ((idx (fw-find-raw +fw-id-systemversion+)))
    (declare (type u32 idx))
    (when (< idx +fw-max+)
      (let* ((top *stage-top*) (nm (stage-alloc 8)) (buf (stage-alloc 256)))
        (declare (type u32 top nm buf))
        (when (and (/= nm 0) (/= buf 0))
          (fw-put-lit nm "file")
          (when (and (= (fw-romfs-find-file idx nm 4 0) 1)
                     (>= *fw-found-size* 256)
                     (= (fw-read-flat idx *fw-found-off* buf 256) 0))
            (dotimes (i 256) (setf (aref *fw-version-bytes* i) (mem-read 8 (+ buf i))))
            (setq *fw-version-loaded* 1)
            (say 1 "firmware: loaded SystemVersion (0100000000000809)")))
        (setq *stage-top* top))))
  nil)

(defun fw-scan ()
  "index firmware archives under *FW-DIR* once -> number of indexed archives"
  (when (= *fw-scanned* 1) (return-from fw-scan *fw-count*))
  (setq *fw-scanned* 1)
  (when (= *fw-dir-len* 0) (return-from fw-scan 0))
  (when (= (aref *nca-hdr* 2) 0) (nca-reset))
  (let ((top *stage-top*))
    (declare (type u32 top))
    (keys-reset)
    (keys-load 0)
    (let ((dir (stage-alloc *fw-dir-len*)))
      (declare (type u32 dir))
      (when (/= dir 0)
        (dotimes (i *fw-dir-len*) (mem-write 8 (+ dir i) (aref *fw-dir* i)))
        (fw-scan-dir dir *fw-dir-len* 1)))
    (keys-forget)
    (setq *stage-top* top))
  (fw-load-system-version)
  (when (> *fw-count* 0)
    (say 1 "firmware: indexed " (udec *fw-count*) " archives"))
  *fw-count*)

(defun fw-entry-count ()
  "number of indexed firmware archives (scans on first call)"
  (fw-scan))

(defun fw-find (tid)
  "index of firmware archive for TID (scans on first call), or +FW-MAX+ when absent"
  (declare (type u64 tid))
  (fw-scan)
  (fw-find-raw tid))

;;; ---- shared font loading (.bfttf XOR decrypt or plain .ttf) -------------------------------

(defun fw-font-data-id (type)
  "system data archive ID for nn::pl::SharedFontType TYPE (0..5), or 0"
  (declare (type u32 type))
  (case type
    (0 +fw-id-font-std+)
    (1 +fw-id-font-sc+)
    (2 +fw-id-font-ext-sc+)
    (3 +fw-id-font-tc+)
    (4 +fw-id-font-kr+)
    (5 +fw-id-font-ext+)
    (t 0)))

(defun fw-font-name (type ea)
  "write ScarletNX/Horizon font filename stem for TYPE (0..5) at flat EA -> length"
  (declare (type u32 type ea))
  (case type
    (0 (fw-put-lit ea "FontStandard"))
    (1 (fw-put-lit ea "FontChineseSimplified"))
    (2 (fw-put-lit ea "FontExtendedChineseSimplified"))
    (3 (fw-put-lit ea "FontChineseTraditional"))
    (4 (fw-put-lit ea "FontKorean"))
    (5 (fw-put-lit ea "FontNintendoExtended"))
    (t 0)))

(defun fw-be32 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 24)
          (ash (mem-read 8 (+ ea 1)) 16)
          (ash (mem-read 8 (+ ea 2)) 8)
          (mem-read 8 (+ ea 3))))

(defun fw-decrypt-bfttf-chunk (src dst n)
  "XOR-decrypt N bytes of .bfttf body from flat SRC into wide DST (4-byte big-endian words XOR +FW-BFTTF-KEY+)"
  (declare (type u32 src n) (type u64 dst))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (<= (+ i 4) n) do
      (let ((w (logxor (fw-be32 (+ src i)) +fw-bfttf-key+)))
        (declare (type u32 w))
        (ww8 (+ dst i) (ldb (byte 8 24) w))
        (ww8 (+ dst i 1) (ldb (byte 8 16) w))
        (ww8 (+ dst i 2) (ldb (byte 8 8) w))
        (ww8 (+ dst i 3) (ldb (byte 8 0) w)))
      (setq i (+ i 4)))
    (loop while (< i n) do
      (ww8 (+ dst i) (logxor (mem-read 8 (+ src i))
                             (ldb (byte 8 (- 24 (* 8 (logand i 3)))) +fw-bfttf-key+)))
      (setq i (+ i 1))))
  nil)

(defun fw-load-bfttf-from-archive (idx off fsize dst max-size)
  "decrypt .bfttf at OFF/FSIZE of firmware archive IDX into wide DST (<= MAX-SIZE) -> decrypted size, or 0"
  (declare (type u32 idx) (type u64 off fsize dst max-size))
  (when (< fsize 8) (return-from fw-load-bfttf-from-archive 0))
  (let* ((top *stage-top*) (hdr (stage-alloc 8)) (out 0))
    (declare (type u32 top hdr out))
    (when (and (/= hdr 0) (= (fw-read-flat idx off hdr 8) 0) (= (fw-be32 hdr) +fw-bfttf-magic+))
      (let* ((raw (logxor (fw-be32 (+ hdr 4)) +fw-bfttf-key+))
             (dec (min (wrap 64 raw) (- fsize 8))))
        (declare (type u32 raw) (type u64 dec))
        (when (and (> dec 0) (<= dec max-size))
          (let* ((chunk (min (wrap 32 (min dec +fw-chunk+)) +fw-chunk+))
                 (buf (stage-alloc chunk))
                 (done 0)
                 (ok 1))
            (declare (type u32 chunk buf ok) (type u64 done))
            (if (= buf 0)
                (setq ok 0)
                (loop while (and (= ok 1) (< done dec)) do
                  (let ((m (wrap 32 (min (- dec done) chunk))))
                    (declare (type u32 m))
                    (if (/= (fw-read-flat idx (+ off 8 done) buf m) 0)
                        (setq ok 0)
                        (progn
                          (fw-decrypt-bfttf-chunk buf (+ dst done) m)
                          (setq done (+ done m)))))))
            (when (= ok 1) (setq out (wrap 32 dec)))))))
    (setq *stage-top* top)
    out))

(defun fw-load-font-host-file (path plen bfttf-p dst max-size)
  "load a host font file (.bfttf if BFTTF-P=1, else raw .ttf) into wide DST -> byte size, or 0"
  (declare (type u32 path plen bfttf-p) (type u64 dst max-size))
  (let ((h (host-file-open path plen)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from fw-load-font-host-file 0))
    (let* ((fsize (host-file-size h))
           (top *stage-top*)
           (out 0))
      (declare (type (signed-byte 64) fsize) (type u32 top out))
      (when (> fsize 0)
        (if (= bfttf-p 1)
            (when (>= fsize 8)
              (let ((hdr (stage-alloc 8)))
                (declare (type u32 hdr))
                (when (and (/= hdr 0) (= (host-file-read (wrap 32 h) 0 hdr 8) 8)
                           (= (fw-be32 hdr) +fw-bfttf-magic+))
                  (let* ((raw (logxor (fw-be32 (+ hdr 4)) +fw-bfttf-key+))
                         (dec (min (wrap 64 raw) (wrap 64 (- fsize 8)))))
                    (declare (type u32 raw) (type u64 dec))
                    (when (and (> dec 0) (<= dec max-size))
                      (let* ((chunk (min (wrap 32 (min dec +fw-chunk+)) +fw-chunk+))
                             (buf (stage-alloc chunk))
                             (done 0)
                             (ok 1))
                        (declare (type u32 chunk buf ok) (type u64 done))
                        (if (= buf 0)
                            (setq ok 0)
                            (loop while (and (= ok 1) (< done dec)) do
                              (let ((m (wrap 32 (min (- dec done) chunk))))
                                (declare (type u32 m))
                                (if (/= (host-file-read (wrap 32 h) (+ 8 done) buf m) m)
                                    (setq ok 0)
                                    (progn
                                      (fw-decrypt-bfttf-chunk buf (+ dst done) m)
                                      (setq done (+ done m)))))))
                        (when (= ok 1) (setq out (wrap 32 dec)))))))))
            (when (<= (wrap 64 fsize) max-size)
              (let* ((sz (wrap 64 fsize))
                     (chunk (min (wrap 32 (min sz +fw-chunk+)) +fw-chunk+))
                     (buf (stage-alloc chunk))
                     (done 0)
                     (ok 1))
                (declare (type u64 sz done) (type u32 chunk buf ok))
                (if (= buf 0)
                    (setq ok 0)
                    (loop while (and (= ok 1) (< done sz)) do
                      (let ((m (wrap 32 (min (- sz done) chunk))))
                        (declare (type u32 m))
                        (if (/= (host-file-read (wrap 32 h) done buf m) m)
                            (setq ok 0)
                            (progn
                              (fw-copy-to-wide buf (+ dst done) m)
                              (setq done (+ done m)))))))
                (when (= ok 1) (setq out (wrap 32 sz)))))))
      (setq *stage-top* top)
      (host-file-close (wrap 32 h))
      out)))

(defun fw-load-font (type dst max-size)
  "load shared font TYPE (0..5) from firmware archive or <fw-dir>/fonts/<Name>.{bfttf,ttf} into wide DST ->
   decrypted TTF byte size, or 0 when firmware does not provide it"
  (declare (type u32 type) (type u64 dst max-size))
  (when (= *fw-dir-len* 0) (return-from fw-load-font 0))
  (let* ((tid (fw-font-data-id type))
         (idx (if (/= tid 0) (fw-find tid) +fw-max+)))
    (declare (type u64 tid) (type u32 idx))
    ;; 1. Try firmware archive (NCA or extracted .romfs)
    (when (< idx +fw-max+)
      (when (= (fw-romfs-find-file idx 0 0 1) 1) ; .bfttf
        (let ((n (fw-load-bfttf-from-archive idx *fw-found-off* *fw-found-size* dst max-size)))
          (declare (type u32 n))
          (when (> n 0) (return-from fw-load-font n))))
      (when (= (fw-romfs-find-file idx 0 0 2) 1) ; plain .ttf
        (when (and (> *fw-found-size* 0) (<= *fw-found-size* max-size)
                   (= (fw-read-wide idx *fw-found-off* dst *fw-found-size*) 0))
          (return-from fw-load-font (wrap 32 *fw-found-size*)))))
    ;; 2. Try <fw-dir>/fonts/<Name>.bfttf then .ttf (ScarletNX convention)
    (let* ((top *stage-top*) (p (stage-alloc 1024)) (n 0))
      (declare (type u32 top p n))
      (when (/= p 0)
        (dotimes (i *fw-dir-len*) (mem-write 8 (+ p i) (aref *fw-dir* i)))
        (let* ((k (+ *fw-dir-len* (fw-put-lit (+ p *fw-dir-len*) "/fonts/")))
               (nl (fw-font-name type (+ p k))))
          (declare (type u32 k nl))
          (when (> nl 0)
            (let ((b (+ k nl)))
              (declare (type u32 b))
              (fw-put-lit (+ p b) ".bfttf")
              (setq n (fw-load-font-host-file p (+ b 6) 1 dst max-size))
              (when (= n 0)
                (fw-put-lit (+ p b) ".ttf")
                (setq n (fw-load-font-host-file p (+ b 4) 0 dst max-size)))))))
      (setq *stage-top* top)
      n)))
