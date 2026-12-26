;;;; sysdata.lisp - the system data a program opens by its id: MiiModel and NgWord2 made in code, any other an empty archive.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/filesystem/fs.c ([SCARLETNX]:
;;;; archive_node, filesrom_init, ngword2_*).
;;;;
;;;; fsp-srv's OpenDataStorageByDataId (src/os/horizon/service/fsp.lisp)
;;;; gives an IStorage of a system archive's RomFS image:
;;;;
;;;;   * MiiModel (0100000000000802): the Mii parts src/lib/mii makes
;;;;     (file.lisp's six files), laid out in a RomFS here at the first open,
;;;;     so that a program without Miis never makes them. A game that draws
;;;;     Miis reads its heads' parts from it.
;;;;   * NgWord2 (0100000000000823): the profanity filter's 52 pattern files
;;;;     (ac_0..15_{b1,b2,not_b}_nx, ac_common_{b1,b2,not_b}_nx, version.dat),
;;;;     synthesized at the first open so SDK <= 13.3 titles checking NgWord2
;;;;     at boot find a valid empty-list pattern set.
;;;;   * Any other: an archive with no file (said, with its id), as the
;;;;     console's would be to a program that finds nothing it looks for.
;;;;
;;;; The image is romfs.lisp's format (the header, the folder and file hash
;;;; tables and tables, the data at a multiple of 200h), every file in its
;;;; root folder, each file's data at a multiple of 16; a file whose bytes
;;;; are an earlier one's (MM-MODEL-SAME: the SRGB copies) shares them. It
;;;; stays in the staging area until it is reset (the machine's boot).
;;;; Not ported: a console's own system data from the player's dump.

(in-package :os.horizon.fs)

(defconstant +sysdata-miimodel+ #x0100000000000802)
(defconstant +sysdata-ngword2+ #x0100000000000823)
(defconstant +sd-none+ 0)
(defconstant +sd-miimodel+ 1)
(defconstant +sd-empty+ 2)
(defconstant +sd-ngword2+ 3)
(defconstant +sd-fw-base+ 16) ; +sd-fw-base+ + idx -> firmware archive idx (loader/firmware.lisp)
(defconstant +sd-files-max+ 64)
(defconstant +ngword2-files+ 52)
(defconstant +ngword2-ac-count+ 51)
(defconstant +ngword2-ac-size+ 44)

(declaim (type u32 *sd-image* *sd-size* *sd-ngword2* *sd-ngword2-size* *sd-empty* *sd-empty-size* *sd-at*)
         (type (simple-array u32 (64)) *sd-file-at* *sd-file-size*)
         (type (simple-array u8 (44)) *ngword2-ac*)
         (type (simple-array u8 (4)) *ngword2-version*))
(defparameter *sd-image* 0)                        ; the MiiModel's image, made at its first open
(defparameter *sd-size* 0)
(defparameter *sd-ngword2* 0)                      ; the NgWord2 image, made at its first open
(defparameter *sd-ngword2-size* 0)
(defparameter *sd-empty* 0)                        ; the empty archive's
(defparameter *sd-empty-size* 0)
(defparameter *sd-at* 0)                           ; the image being made
(defparameter *sd-file-at* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *sd-file-size* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *ngword2-ac*
  (make-array 44 :element-type 'u8 :initial-contents
              '(#x1F #x8B #x08 #x08 #xD5 #x2C #x09 #x5C #x04 #x00 #x61 #x63 #x72 #x61 #x77
                #x00 #xED #xC1 #x01 #x0D #x00 #x00 #x00 #xC2 #x20 #xFB #xA7 #xB6 #xC7 #x07
                #x0C #x00 #x00 #x00 #xC8 #x3B #x11 #x00 #x1C #xC7 #x00 #x10 #x00 #x00)))
(defparameter *ngword2-version* (make-array 4 :element-type 'u8 :initial-contents '(0 0 0 #x1A)))

(defun sysdata-reset ()
  "the images forgotten: the staging area they were in is reset"
  (setq *sd-image* 0 *sd-size* 0 *sd-ngword2* 0 *sd-ngword2-size* 0 *sd-empty* 0 *sd-empty-size* 0)
  nil)

(defun sd-32 (off v)
  (declare (type u32 off v))
  (dotimes (i 4) (mem-write 8 (+ *sd-at* off i) (ldb (byte 8 (* 8 i)) v))))
(defun sd-64 (off v)
  (declare (type u32 off v))
  (sd-32 off v)
  (sd-32 (+ off 4) 0))

(defun sd-hash (ea len)
  "the RomFS hash of the LEN bytes at EA, a name in the root folder (at table offset 0)"
  (declare (type u32 ea len))
  (let ((h (logxor 0 123456789)))
    (declare (type u32 h))
    (dotimes (i len) (setq h (logxor (rotr 32 h 5) (mem-read 8 (+ ea i)))))
    h))

(defmacro sd-put-lit (ea text)
  `(progn
     ,@(loop for c across text for k from 0 collect `(mem-write 8 (+ ,ea ,k) ,(char-code c)))
     ,(length text)))

(defun sd-ngword2-name (i ea)
  "write NgWord2 file I's name at flat EA -> its byte length"
  (declare (type u32 i ea))
  (cond ((< i 48)
         (let ((n (floor i 3)) (k (mod i 3)) (p 3))
           (declare (type u32 n k p))
           (sd-put-lit ea "ac_")
           (when (>= n 10)
             (mem-write 8 (+ ea p) (+ 48 (floor n 10)))
             (setq p (+ p 1)))
           (mem-write 8 (+ ea p) (+ 48 (mod n 10)))
           (mem-write 8 (+ ea p 1) 95) ; '_'
           (setq p (+ p 2))
           (cond ((= k 0) (setq p (+ p (sd-put-lit (+ ea p) "b1"))))
                 ((= k 1) (setq p (+ p (sd-put-lit (+ ea p) "b2"))))
                 (t (setq p (+ p (sd-put-lit (+ ea p) "not_b")))))
           (setq p (+ p (sd-put-lit (+ ea p) "_nx")))
           p))
        ((= i 48) (sd-put-lit ea "ac_common_b1_nx"))
        ((= i 49) (sd-put-lit ea "ac_common_b2_nx"))
        ((= i 50) (sd-put-lit ea "ac_common_not_b_nx"))
        (t (sd-put-lit ea "version.dat"))))

(defun sd-file-count (kind)
  (declare (type u32 kind))
  (cond ((= kind +sd-miimodel+) mm-model-files)
        ((= kind +sd-ngword2+) +ngword2-files+)
        (t 0)))

(defun sd-file-name (kind i ea)
  (declare (type u32 kind i ea))
  (if (= kind +sd-miimodel+) (mm-model-name i ea) (sd-ngword2-name i ea)))

(defun sd-file-same (kind i)
  (declare (type u32 kind i))
  (if (= kind +sd-miimodel+) (mm-model-same i) i))

(defun sd-file-room (kind i)
  (declare (type u32 kind i))
  (if (= kind +sd-miimodel+)
      (mm-model-file i 0)
      (if (< i +ngword2-ac-count+) +ngword2-ac-size+ 4)))

(defun sd-file-write (kind i dst)
  (declare (type u32 kind i dst))
  (if (= kind +sd-miimodel+)
      (mm-model-file i dst)
      (if (< i +ngword2-ac-count+)
          (progn
            (dotimes (k +ngword2-ac-size+) (mem-write 8 (+ dst k) (aref *ngword2-ac* k)))
            +ngword2-ac-size+)
          (progn
            (dotimes (k 4) (mem-write 8 (+ dst k) (aref *ngword2-version* k)))
            4))))

(defun sd-build (kind)
  "a RomFS image of KIND (+SD-EMPTY+, +SD-MIIMODEL+, +SD-NGWORD2+) in the staging area -> its address (its size in
   *SD-SIZE*, *SD-NGWORD2-SIZE*, or *SD-EMPTY-SIZE*), or 0 when the staging area has no room for it"
  (declare (type u32 kind))
  (let* ((count (sd-file-count kind))
         (top *stage-top*) (names (stage-alloc (* (max count 1) 32)))
         (dbuckets (romfs-buckets 1)) (fbuckets (romfs-buckets count))
         (dhash #x50) (dtab (+ dhash (* 4 dbuckets))) (fhash (+ dtab rom-dir-entry)) (ftab (+ fhash (* 4 fbuckets)))
         (fsize 0) (room 0) (fdata 0) (dsize 0) (image 0))
    (declare (type u32 count top names dbuckets fbuckets dhash dtab fhash ftab fsize room fdata dsize image))
    (when (> count +sd-files-max+) (setq *stage-top* top) (return-from sd-build 0))
    (dotimes (i count)
      (let ((len (sd-file-name kind i (+ names (* 32 i)))))
        (declare (type u32 len))
        (setq fsize (+ fsize (name-entry rom-file-entry len)))
        (when (= (sd-file-same kind i) i) (setq room (+ (logand (+ room 15) (lognot 15)) (sd-file-room kind i))))))
    (setq fdata (logand (+ ftab fsize #x1FF) (lognot #x1FF)) image (stage-alloc (+ fdata room)))
    (if (= image 0)
        (progn (setq *stage-top* top) 0)
        (progn
          (setq *sd-at* image)
          (dotimes (i (+ fdata room)) (mem-write 8 (+ image i) 0))
          ;; the files' bytes, each right after the one before
          (dotimes (i count)
            (let ((same (sd-file-same kind i)))
              (declare (type u32 same))
              (if (/= same i)
                  (setf (aref *sd-file-at* i) (aref *sd-file-at* same)
                        (aref *sd-file-size* i) (aref *sd-file-size* same))
                  (progn
                    (setq dsize (logand (+ dsize 15) (lognot 15)))
                    (setf (aref *sd-file-at* i) dsize
                          (aref *sd-file-size* i) (sd-file-write kind i (+ image fdata dsize)))
                    (setq dsize (+ dsize (aref *sd-file-size* i)))))))
          (dotimes (i dbuckets) (sd-32 (+ dhash (* 4 i)) rom-none))
          (dotimes (i fbuckets) (sd-32 (+ fhash (* 4 i)) rom-none))
          ;; the root folder, its files from table offset 0
          (sd-32 (+ dhash (* 4 (mod (sd-hash names 0) dbuckets))) 0)
          (sd-32 dtab 0) (sd-32 (+ dtab 4) rom-none) (sd-32 (+ dtab 8) rom-none)
          (sd-32 (+ dtab 12) (if (= count 0) rom-none 0)) (sd-32 (+ dtab 16) rom-none) (sd-32 (+ dtab 20) 0)
          (let ((off 0))
            (declare (type u32 off))
            (dotimes (i count)
              (let* ((nm (+ names (* 32 i))) (len (sd-file-name kind i nm)) (e (+ ftab off))
                     (b (mod (sd-hash nm len) fbuckets)) (next (+ off (name-entry rom-file-entry len))))
                (declare (type u32 nm len e b next))
                (sd-32 e 0)                         ; the root folder
                (sd-32 (+ e 4) (if (< (+ i 1) count) next rom-none))
                (sd-64 (+ e 8) (aref *sd-file-at* i))
                (sd-64 (+ e 16) (aref *sd-file-size* i))
                (dotimes (k 4) (mem-write 8 (+ image e 24 k) (mem-read 8 (+ image fhash (* 4 b) k))))
                (sd-32 (+ fhash (* 4 b)) off)
                (sd-32 (+ e 28) len)
                (dotimes (k len) (mem-write 8 (+ image e rom-file-entry k) (mem-read 8 (+ nm k))))
                (setq off next))))
          (sd-64 0 #x50) (sd-64 8 dhash) (sd-64 16 (* 4 dbuckets)) (sd-64 24 dtab) (sd-64 32 rom-dir-entry)
          (sd-64 40 fhash) (sd-64 48 (* 4 fbuckets)) (sd-64 56 ftab) (sd-64 64 fsize) (sd-64 72 fdata)
          (cond ((= kind +sd-miimodel+) (setq *sd-size* (+ fdata dsize)))
                ((= kind +sd-ngword2+) (setq *sd-ngword2-size* (+ fdata dsize)))
                (t (setq *sd-empty-size* (+ fdata dsize))))
          image))))

(defun sysdata-open (data-id)
  "the system data DATA-ID's image made if it is not yet -> +SD-FW-BASE+ + idx when provided by --firmware,
   else +SD-MIIMODEL+, +SD-NGWORD2+, or +SD-EMPTY+, or +SD-NONE+ when the staging area has no room for it (said)"
  (declare (type u64 data-id))
  (let ((fw (fw-find data-id)))
    (declare (type u32 fw))
    (when (< fw +fw-max+)
      (say 1 "fs: the system data " (hex data-id 16) " is from firmware (" (udec (fw-romfs-size fw)) " bytes)")
      (return-from sysdata-open (+ +sd-fw-base+ fw))))
  (cond ((= data-id +sysdata-miimodel+)
         (when (= *sd-image* 0)
           (setq *sd-image* (sd-build +sd-miimodel+))
           (if (= *sd-image* 0)
               (say 0 "fs: the system data 0100000000000802 (MiiModel) could not be made: the staging area has no "
                    "room for its six files")
               (say 1 "fs: the system data 0100000000000802 (MiiModel) is the kit's own Mii parts, made in code ("
                    (udec *sd-size*) " bytes)")))
         (if (= *sd-image* 0) +sd-none+ +sd-miimodel+))
        ((= data-id +sysdata-ngword2+)
         (when (= *sd-ngword2* 0)
           (setq *sd-ngword2* (sd-build +sd-ngword2+))
           (if (= *sd-ngword2* 0)
               (say 0 "fs: the system data 0100000000000823 (NgWord2) could not be made: the staging area has no room")
               (say 1 "fs: provided synthesized NgWord2 system archive 0100000000000823 ("
                    (udec *sd-ngword2-size*) " bytes)")))
         (if (= *sd-ngword2* 0) +sd-none+ +sd-ngword2+))
        (t
         (say 1 "fs: the system data " (hex data-id 16) " is none the kit has: an archive with no file")
         (when (= *sd-empty* 0) (setq *sd-empty* (sd-build +sd-empty+)))
         (if (= *sd-empty* 0) +sd-none+ +sd-empty+))))

(defun sysdata-size (which)
  (declare (type u32 which))
  (cond ((>= which +sd-fw-base+) (fw-romfs-size (- which +sd-fw-base+)))
        ((= which +sd-miimodel+) *sd-size*)
        ((= which +sd-ngword2+) *sd-ngword2-size*)
        (t *sd-empty-size*)))

(defun sysdata-read (which off dst size)
  "SIZE bytes at OFF of the image WHICH (inside it) to the wide space at DST -> 0, or -1 on error"
  (declare (type u32 which) (type u64 off dst size))
  (if (>= which +sd-fw-base+)
      (fw-read-wide (- which +sd-fw-base+) off dst size)
      (let ((base (cond ((= which +sd-miimodel+) *sd-image*)
                        ((= which +sd-ngword2+) *sd-ngword2*)
                        (t *sd-empty*))))
        (declare (type u32 base))
        (copy-to-wide (+ base (wrap 32 off)) dst size)
        0)))
