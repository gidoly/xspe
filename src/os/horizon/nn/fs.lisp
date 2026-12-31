;;;; fs.lisp - nn::fs native HLE hooks backed by OS.HORIZON.FS (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/nn/fs.c and src/nx/nn/fs.hook ([SCARLETNX]).
;;;; Self-contained inside OS.HORIZON.NN + OS.HORIZON.FS (no IPC dependency);
;;;; unknown mount names and non-native handles fall back via HOOK-ORIGINAL. *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defmacro nnfs-fsr (d) `(logior 2 (ash ,d 9)))

(defconstant +rc-nnfs-mount-exists+        (nnfs-fsr 60))
(defconstant +rc-nnfs-not-implemented+     (nnfs-fsr 3001))
(defconstant +rc-nnfs-cache-too-small+     (nnfs-fsr 6000))
(defconstant +rc-nnfs-precondition+        (nnfs-fsr 6000))
(defconstant +rc-nnfs-negative-count+      (nnfs-fsr 6001))
(defconstant +rc-nnfs-path-format+         (nnfs-fsr 6005))
(defconstant +rc-nnfs-different-mounts+    (nnfs-fsr 6034))
(defconstant +rc-nnfs-negative-offset+     (nnfs-fsr 6061))
(defconstant +rc-nnfs-negative-size+       (nnfs-fsr 6062))
(defconstant +rc-nnfs-null-argument+       (nnfs-fsr 6063))
(defconstant +rc-nnfs-bad-mount-name+      (nnfs-fsr 6065))
(defconstant +rc-nnfs-commit-name-count+   (nnfs-fsr 6071))
(defconstant +rc-nnfs-bad-dir-mode+        (nnfs-fsr 6074))
(defconstant +rc-nnfs-read-only+           (nnfs-fsr 6364))

(defconstant +nnfs-mounts+                 32)
(defconstant +nnfs-mount-len+              16)
(defconstant +nnfs-rom-files+              256)
(defconstant +nnfs-rom-dirs+               64)
(defconstant +nnfs-rom-none+               #xFFFFFFFF)
(defconstant +nnfs-path-max+               #x300)
(defconstant +nnfs-entry-size+             #x310)
(defconstant +nnfs-dir-no-size+            #x40000000)
(defconstant +nnfs-rom-auto-cache-max+     #x1000000) ; 16 MiB cap for auto-staged MountRom metadata cache
(defconstant +nnfs-rpc-slots+              64)        ; 64-entry RomFS path-lookup LRU cache
(defconstant +nnfs-rpc-buckets+            128)       ; hash index buckets (power of 2, load factor <= 0.5)
(defconstant +nnfs-rpc-path-max+           #x301)     ; normalized path slot stride (matches *FS-NORM*)

;; SaveDataType enum
(defconstant +nnfs-save-account+           1)
(defconstant +nnfs-save-device+            3)
(defconstant +nnfs-save-temporary+         4)
(defconstant +nnfs-save-cache+             5)

;; Handle tags (high bits distinguish native HLE handles from SDK accessor pointers)
(defconstant +nnfs-tag-mask+               #xFFFFFFFF00000000)
(defconstant +nnfs-tag-file+               #x4E4E463100000000) ; fsp folder file slot
(defconstant +nnfs-tag-dir+                #x4E4E463200000000) ; fsp folder dir slot
(defconstant +nnfs-tag-romfile+            #x4E4E463300000000) ; RomFS file slot
(defconstant +nnfs-tag-romdir+             #x4E4E463400000000) ; RomFS dir slot
(defconstant +nnfs-cache-list-handle+      #x4E4E463500000001)

;; Scratch addresses inside unused tail of +hook-base+ (+0xD000..+0xDCFF)
(defconstant +nnfs-scratch-attr+           (+ +hook-base+ #xD000)) ; 0x40 SaveDataAttribute
(defconstant +nnfs-scratch-romhdr+         (+ +hook-base+ #xD100)) ; 0x50 RomFS header
(defconstant +nnfs-scratch-roment+         (+ +hook-base+ #xD200)) ; 0x380 RomFS entry
(defconstant +nnfs-scratch-path+           (+ +hook-base+ #xD600)) ; 0x320 temp path

;; Mount kinds
(defconstant +nnfs-kind-free+              0)
(defconstant +nnfs-kind-fss+               1)
(defconstant +nnfs-kind-rom+               2)

(defmacro def-nnfs-state ()
  `(progn
     (declaim (type (simple-array (unsigned-byte 8) (,+nnfs-mounts+))
                    *nnfs-mnt-kind* *nnfs-mnt-ro* *nnfs-mnt-save-type* *nnfs-mnt-nlen* *nnfs-mnt-cache-ok*)
              (type (simple-array (unsigned-byte 32) (,+nnfs-mounts+)) *nnfs-mnt-fss* *nnfs-mnt-sd*)
              (type (simple-array (unsigned-byte 64) (,+nnfs-mounts+))
                    *nnfs-mnt-dhash* *nnfs-mnt-dmeta* *nnfs-mnt-fhash* *nnfs-mnt-fmeta*
                    *nnfs-mnt-dhash-off* *nnfs-mnt-dhash-sz* *nnfs-mnt-dmeta-off* *nnfs-mnt-dmeta-sz*
                    *nnfs-mnt-fhash-off* *nnfs-mnt-fhash-sz* *nnfs-mnt-fmeta-off* *nnfs-mnt-fmeta-sz*
                    *nnfs-mnt-data-off* *nnfs-mnt-img-sz*)
              (type (simple-array (unsigned-byte 8) (,(* +nnfs-mounts+ +nnfs-mount-len+))) *nnfs-mnt-name*)
              (type (unsigned-byte 64) *nnfs-rom-dhash-off* *nnfs-rom-dhash-sz*
                                       *nnfs-rom-dmeta-off* *nnfs-rom-dmeta-sz*
                                       *nnfs-rom-fhash-off* *nnfs-rom-fhash-sz*
                                       *nnfs-rom-fmeta-off* *nnfs-rom-fmeta-sz* *nnfs-rom-data-off*)
              (type (unsigned-byte 8) *nnfs-rom-hdr-ok* *nnfs-rom-stage-ok*)
              (type (unsigned-byte 32) *nnfs-rom-stage-dhash* *nnfs-rom-stage-dmeta*
                                       *nnfs-rom-stage-fhash* *nnfs-rom-stage-fmeta* *nnfs-rom-stage-end*)
              ;; Host-folder open files/dirs extra metadata (write mode / owner mount for Unmount check)
              (type (simple-array (unsigned-byte 8) (32)) *nnfs-hf-mnt* *nnfs-hf-mode* *nnfs-hf-dirty*)
              (type (simple-array (unsigned-byte 8) (16)) *nnfs-hd-mnt*)
              ;; Open RomFS files
              (type (simple-array (unsigned-byte 8) (,+nnfs-rom-files+)) *nnfs-rf-used* *nnfs-rf-mnt* *nnfs-rf-mode*)
              (type (simple-array (unsigned-byte 64) (,+nnfs-rom-files+)) *nnfs-rf-off* *nnfs-rf-size*)
              ;; Open RomFS dirs
              (type (simple-array (unsigned-byte 8) (,+nnfs-rom-dirs+)) *nnfs-rd-used* *nnfs-rd-mnt*)
              (type (simple-array (unsigned-byte 32) (,+nnfs-rom-dirs+))
                    *nnfs-rd-node* *nnfs-rd-mode* *nnfs-rd-cur-dir* *nnfs-rd-cur-file*)
              ;; 64-entry hash-indexed RomFS path-lookup LRU cache
              (type (simple-array (unsigned-byte 8) (,+nnfs-rpc-buckets+)) *nnfs-rpc-bkt*)
              (type (simple-array (unsigned-byte 8) (,+nnfs-rpc-slots+))
                    *nnfs-rpc-next* *nnfs-rpc-valid* *nnfs-rpc-kind*)
              (type (simple-array (unsigned-byte 32) (,+nnfs-rpc-slots+))
                    *nnfs-rpc-gen* *nnfs-rpc-len* *nnfs-rpc-node* *nnfs-rpc-tick*)
              (type (simple-array (unsigned-byte 64) (,+nnfs-rpc-slots+))
                    *nnfs-rpc-hash* *nnfs-rpc-foff* *nnfs-rpc-fsize*)
              (type (simple-array (unsigned-byte 8) (,(* +nnfs-rpc-slots+ +nnfs-rpc-path-max+)))
                    *nnfs-rpc-bytes*)
              (type (unsigned-byte 32) *nnfs-rom-hdr-gen* *nnfs-rpc-last-gen* *nnfs-rpc-clock*
                                       *nnfs-rpc-hits* *nnfs-rpc-misses* *nnfs-rpc-evicts*))
     (defparameter *nnfs-mnt-kind* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-mnt-ro* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-mnt-save-type* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-mnt-nlen* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-mnt-cache-ok* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-mnt-fss* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 32) :initial-element fs-none))
     (defparameter *nnfs-mnt-sd* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-mnt-dhash* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-dmeta* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fhash* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fmeta* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-dhash-off* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-dhash-sz* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-dmeta-off* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-dmeta-sz* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fhash-off* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fhash-sz* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fmeta-off* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-fmeta-sz* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-data-off* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-img-sz* (make-array ,+nnfs-mounts+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-mnt-name* (make-array ,(* +nnfs-mounts+ +nnfs-mount-len+) :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rom-dhash-off* 0)
     (defparameter *nnfs-rom-dhash-sz* 0)
     (defparameter *nnfs-rom-dmeta-off* 0)
     (defparameter *nnfs-rom-dmeta-sz* 0)
     (defparameter *nnfs-rom-fhash-off* 0)
     (defparameter *nnfs-rom-fhash-sz* 0)
     (defparameter *nnfs-rom-fmeta-off* 0)
     (defparameter *nnfs-rom-fmeta-sz* 0)
     (defparameter *nnfs-rom-data-off* 0)
     (defparameter *nnfs-rom-hdr-ok* 0)
     (defparameter *nnfs-rom-hdr-gen* 0)
     (defparameter *nnfs-rom-stage-ok* 0)
     (defparameter *nnfs-rom-stage-dhash* 0)
     (defparameter *nnfs-rom-stage-dmeta* 0)
     (defparameter *nnfs-rom-stage-fhash* 0)
     (defparameter *nnfs-rom-stage-fmeta* 0)
     (defparameter *nnfs-rom-stage-end* 0)
     (defparameter *nnfs-hf-mnt* (make-array 32 :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-hf-mode* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-hf-dirty* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-hd-mnt* (make-array 16 :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-rf-used* (make-array ,+nnfs-rom-files+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rf-mnt* (make-array ,+nnfs-rom-files+ :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-rf-mode* (make-array ,+nnfs-rom-files+ :element-type '(unsigned-byte 8) :initial-element 1))
     (defparameter *nnfs-rf-off* (make-array ,+nnfs-rom-files+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-rf-size* (make-array ,+nnfs-rom-files+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-rd-used* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rd-mnt* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-rd-node* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-rd-mode* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-rd-cur-dir* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 32) :initial-element +nnfs-rom-none+))
     (defparameter *nnfs-rd-cur-file* (make-array ,+nnfs-rom-dirs+ :element-type '(unsigned-byte 32) :initial-element +nnfs-rom-none+))
     (defparameter *nnfs-rpc-bkt* (make-array ,+nnfs-rpc-buckets+ :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-rpc-next* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 8) :initial-element #xFF))
     (defparameter *nnfs-rpc-valid* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rpc-kind* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rpc-gen* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-rpc-len* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-rpc-node* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 32) :initial-element +nnfs-rom-none+))
     (defparameter *nnfs-rpc-tick* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *nnfs-rpc-hash* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-rpc-foff* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-rpc-fsize* (make-array ,+nnfs-rpc-slots+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnfs-rpc-bytes* (make-array ,(* +nnfs-rpc-slots+ +nnfs-rpc-path-max+) :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *nnfs-rpc-last-gen* 0)
     (defparameter *nnfs-rpc-clock* 0)
     (defparameter *nnfs-rpc-hits* 0)
     (defparameter *nnfs-rpc-misses* 0)
     (defparameter *nnfs-rpc-evicts* 0)))
(def-nnfs-state)

(defun nnfs-rom-path-cache-invalidate ()
  "clear all 64 RomFS path-lookup cache entries and sync generation counter"
  (dotimes (b +nnfs-rpc-buckets+)
    (setf (aref *nnfs-rpc-bkt* b) #xFF))
  (dotimes (s +nnfs-rpc-slots+)
    (setf (aref *nnfs-rpc-next* s) #xFF
          (aref *nnfs-rpc-valid* s) 0
          (aref *nnfs-rpc-kind* s) 0
          (aref *nnfs-rpc-gen* s) 0
          (aref *nnfs-rpc-len* s) 0
          (aref *nnfs-rpc-node* s) +nnfs-rom-none+
          (aref *nnfs-rpc-tick* s) 0
          (aref *nnfs-rpc-hash* s) 0
          (aref *nnfs-rpc-foff* s) 0
          (aref *nnfs-rpc-fsize* s) 0))
  (setq *nnfs-rpc-last-gen* *romfs-gen*)
  nil)

(defun nnfs-rom-path-cache-reset ()
  "clear RomFS path-lookup cache entries and reset cache statistics"
  (nnfs-rom-path-cache-invalidate)
  (setq *nnfs-rpc-clock* 0
        *nnfs-rpc-hits* 0
        *nnfs-rpc-misses* 0
        *nnfs-rpc-evicts* 0)
  nil)

(defun nnfs-reset ()
  "clear nn::fs mount and open RomFS file/directory tables on install"
  (setq *nnfs-rom-dhash-off* 0 *nnfs-rom-dhash-sz* 0
        *nnfs-rom-dmeta-off* 0 *nnfs-rom-dmeta-sz* 0
        *nnfs-rom-fhash-off* 0 *nnfs-rom-fhash-sz* 0
        *nnfs-rom-fmeta-off* 0 *nnfs-rom-fmeta-sz* 0 *nnfs-rom-data-off* 0
        *nnfs-rom-hdr-ok* 0 *nnfs-rom-hdr-gen* 0 *nnfs-rom-stage-ok* 0
        *nnfs-rom-stage-dhash* 0 *nnfs-rom-stage-dmeta* 0
        *nnfs-rom-stage-fhash* 0 *nnfs-rom-stage-fmeta* 0 *nnfs-rom-stage-end* 0)
  (dotimes (i +nnfs-mounts+)
    (setf (aref *nnfs-mnt-kind* i) +nnfs-kind-free+ (aref *nnfs-mnt-ro* i) 0
          (aref *nnfs-mnt-save-type* i) 0 (aref *nnfs-mnt-nlen* i) 0
          (aref *nnfs-mnt-cache-ok* i) 0 (aref *nnfs-mnt-fss* i) fs-none
          (aref *nnfs-mnt-sd* i) 0
          (aref *nnfs-mnt-dhash* i) 0 (aref *nnfs-mnt-dmeta* i) 0
          (aref *nnfs-mnt-fhash* i) 0 (aref *nnfs-mnt-fmeta* i) 0
          (aref *nnfs-mnt-dhash-off* i) 0 (aref *nnfs-mnt-dhash-sz* i) 0
          (aref *nnfs-mnt-dmeta-off* i) 0 (aref *nnfs-mnt-dmeta-sz* i) 0
          (aref *nnfs-mnt-fhash-off* i) 0 (aref *nnfs-mnt-fhash-sz* i) 0
          (aref *nnfs-mnt-fmeta-off* i) 0 (aref *nnfs-mnt-fmeta-sz* i) 0
          (aref *nnfs-mnt-data-off* i) 0 (aref *nnfs-mnt-img-sz* i) 0))
  (dotimes (i (* +nnfs-mounts+ +nnfs-mount-len+)) (setf (aref *nnfs-mnt-name* i) 0))
  (dotimes (i 32) (setf (aref *nnfs-hf-mnt* i) #xFF (aref *nnfs-hf-mode* i) 0 (aref *nnfs-hf-dirty* i) 0))
  (dotimes (i 16) (setf (aref *nnfs-hd-mnt* i) #xFF))
  (dotimes (i +nnfs-rom-files+)
    (setf (aref *nnfs-rf-used* i) 0 (aref *nnfs-rf-mnt* i) #xFF (aref *nnfs-rf-mode* i) 1
          (aref *nnfs-rf-off* i) 0 (aref *nnfs-rf-size* i) 0))
  (dotimes (i +nnfs-rom-dirs+)
    (setf (aref *nnfs-rd-used* i) 0 (aref *nnfs-rd-mnt* i) #xFF (aref *nnfs-rd-node* i) 0
          (aref *nnfs-rd-mode* i) 0 (aref *nnfs-rd-cur-dir* i) +nnfs-rom-none+
          (aref *nnfs-rd-cur-file* i) +nnfs-rom-none+))
  (nnfs-rom-path-cache-reset)
  nil)

;;; ---- mount table & path splitting -----------------------------------------------------------------

(defun nnfs-check-mount-name (name reserved)
  "validate guest mount name at NAME -> 0 or rc-fs/rc-nnfs error; reserved allows '@'"
  (declare (type (unsigned-byte 64) name) (type (unsigned-byte 8) reserved))
  (when (= name 0) (return-from nnfs-check-mount-name +rc-nnfs-null-argument+))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (< n +nnfs-mount-len+) do
      (let ((c (wr8 (+ name n))))
        (declare (type (unsigned-byte 8) c))
        (when (= c 0) (return))
        (when (or (= c 47) (= c 58)) ; '/' or ':'
          (return-from nnfs-check-mount-name +rc-nnfs-bad-mount-name+))
        (setq n (+ n 1))))
    (when (or (= n 0) (= n +nnfs-mount-len+))
      (return-from nnfs-check-mount-name +rc-nnfs-bad-mount-name+))
    (let ((c0 (wr8 name)))
      (declare (type (unsigned-byte 8) c0))
      (when (and (= reserved 0) (= c0 64)) ; '@'
        (return-from nnfs-check-mount-name +rc-nnfs-bad-mount-name+))
      (when (and (= n 1) (or (and (>= c0 65) (<= c0 90)) (and (>= c0 97) (<= c0 122))))
        (return-from nnfs-check-mount-name +rc-nnfs-bad-mount-name+))))
  0)

(defun nnfs-mount-match-p (slot name nlen)
  (declare (type (unsigned-byte 32) slot nlen) (type (unsigned-byte 64) name))
  (and (/= (aref *nnfs-mnt-kind* slot) +nnfs-kind-free+)
       (= (aref *nnfs-mnt-nlen* slot) nlen)
       (dotimes (i nlen t)
         (when (/= (aref *nnfs-mnt-name* (+ (* slot +nnfs-mount-len+) i)) (wr8 (+ name i)))
           (return nil)))))

(defun nnfs-find-mount (name)
  "slot index of active mount named NAME (guest NUL-terminated), or +NNFS-MOUNTS+"
  (declare (type (unsigned-byte 64) name))
  (when (= name 0) (return-from nnfs-find-mount +nnfs-mounts+))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n +nnfs-mount-len+) (/= (wr8 (+ name n)) 0)) do (setq n (+ n 1)))
    (when (or (= n 0) (= n +nnfs-mount-len+)) (return-from nnfs-find-mount +nnfs-mounts+))
    (dotimes (m +nnfs-mounts+ +nnfs-mounts+)
      (when (nnfs-mount-match-p m name n) (return m)))))

(defun nnfs-alloc-mount (name nlen kind fss ro save-type)
  (declare (type (unsigned-byte 64) name)
           (type (unsigned-byte 32) nlen fss)
           (type (unsigned-byte 8) kind ro save-type))
  (let ((slot (dotimes (i +nnfs-mounts+ +nnfs-mounts+)
                (when (= (aref *nnfs-mnt-kind* i) +nnfs-kind-free+) (return i)))))
    (declare (type (unsigned-byte 32) slot))
    (when (= slot +nnfs-mounts+) (return-from nnfs-alloc-mount +nnfs-mounts+))
    (setf (aref *nnfs-mnt-kind* slot) kind
          (aref *nnfs-mnt-ro* slot) ro
          (aref *nnfs-mnt-save-type* slot) save-type
          (aref *nnfs-mnt-nlen* slot) (wrap 8 nlen)
          (aref *nnfs-mnt-cache-ok* slot) 0
          (aref *nnfs-mnt-sd* slot) 0
          (aref *nnfs-mnt-dhash* slot) 0
          (aref *nnfs-mnt-dmeta* slot) 0
          (aref *nnfs-mnt-fhash* slot) 0
          (aref *nnfs-mnt-fmeta* slot) 0
          (aref *nnfs-mnt-dhash-off* slot) 0
          (aref *nnfs-mnt-dhash-sz* slot) 0
          (aref *nnfs-mnt-dmeta-off* slot) 0
          (aref *nnfs-mnt-dmeta-sz* slot) 0
          (aref *nnfs-mnt-fhash-off* slot) 0
          (aref *nnfs-mnt-fhash-sz* slot) 0
          (aref *nnfs-mnt-fmeta-off* slot) 0
          (aref *nnfs-mnt-fmeta-sz* slot) 0
          (aref *nnfs-mnt-data-off* slot) 0
          (aref *nnfs-mnt-img-sz* slot) 0
          (aref *nnfs-mnt-fss* slot) fss)
    (dotimes (i nlen)
      (setf (aref *nnfs-mnt-name* (+ (* slot +nnfs-mount-len+) i)) (wr8 (+ name i))))
    slot))

(defun nnfs-mount-len (name)
  (declare (type (unsigned-byte 64) name))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n +nnfs-mount-len+) (/= (wr8 (+ name n)) 0)) do (setq n (+ n 1)))
    n))

(defun nnfs-resolve-path (slot path)
  "resolve guest PATH into native mount slot + normalized fs path in *FS-NORM* slot SLOT.
   Returns (values mount-slot result): mount-slot = +NNFS-MOUNTS+ when non-native (fallback to SDK)."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) path))
  (when (= path 0) (return-from nnfs-resolve-path (values +nnfs-mounts+ +rc-nnfs-null-argument+)))
  (let ((colon 0) (found 0))
    (declare (type (unsigned-byte 32) colon) (type (unsigned-byte 8) found))
    (loop while (and (< colon +nnfs-mount-len+) (= found 0)) do
      (let ((c (wr8 (+ path colon))))
        (declare (type (unsigned-byte 8) c))
        (cond ((= c 0) (return))
              ((= c 58) (setq found 1))
              (t (setq colon (+ colon 1))))))
    (when (or (= found 0) (= colon 0))
      (return-from nnfs-resolve-path (values +nnfs-mounts+ 0)))
    (let ((m (dotimes (i +nnfs-mounts+ +nnfs-mounts+)
               (when (nnfs-mount-match-p i path colon) (return i)))))
      (declare (type (unsigned-byte 32) m))
      (when (= m +nnfs-mounts+)
        (return-from nnfs-resolve-path (values +nnfs-mounts+ 0)))
      (let* ((sub (+ path colon 1))
             (c0 (wr8 sub)))
        (declare (type (unsigned-byte 64) sub) (type (unsigned-byte 8) c0))
        (when (and (/= c0 47) (/= c0 92)) ; '/' or '\\'
          (return-from nnfs-resolve-path (values m +rc-nnfs-path-format+)))
        (let ((r (fs-path-read slot sub +nnfs-path-max+)))
          (declare (type (unsigned-byte 32) r))
          (values m (if (= r rc-fs-directory-unobtainable) rc-fs-too-long-path r)))))))

;;; ---- RomFS reader & lookup ------------------------------------------------------------------------

(defmacro nnfs-without-machine (type &body body)
  "Run BODY with the machine scheduler lock released (matching sfdnsres/fsp host-thread pattern)."
  (let ((me (gensym "ME")) (who (gensym "WHO")) (saved (gensym "CUR"))
        (kp (gensym "KP")) (kt (gensym "KT")) (ks (gensym "KS")) (res (gensym "RES")))
    `(if (and (sched-host-mode-p) (= (host-sched-held) 1))
         (let* ((,me (host-sched-self))
                (,who (if (< ,me thread-max) ,me thread-max))
                (,saved *thr-current*)
                (,kp *k-parked*) (,kt *k-todo*) (,ks *k-svc-switched*)
                (,res 0))
           (declare (type (unsigned-byte 32) ,me ,who ,saved)
                    (type (unsigned-byte 8) ,kp ,kt ,ks)
                    (type ,type ,res))
           (when (< ,me thread-max)
             (hook-suspend-save ,me)
             (ipc-suspend-save ,me))
           (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0)
           (sched-host-unlock-step)
           (setq ,res (without-lock (machine) ,@body))
           (sched-host-relock-step ,saved)
           (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* ,me))
                 do (sched-park-world-wait ,who +sched-lc-step+))
           (setq *thr-current* ,saved
                 *k-parked* ,kp *k-todo* ,kt *k-svc-switched* ,ks)
           (when (< ,me thread-max)
             (ipc-suspend-restore ,me)
             (hook-suspend-restore ,me))
           ,res)
         (without-lock (machine) ,@body))))

(defun nnfs-rom-ensure ()
  "read RomFS header (0x50 bytes) into scratch once if *ROMFS-SIZE* >= 0x50 -> 1 ok, 0 none"
  (when (and (= *nnfs-rom-hdr-ok* 1) (= *nnfs-rom-hdr-gen* *romfs-gen*))
    (return-from nnfs-rom-ensure 1))
  (when (< *romfs-size* #x50) (return-from nnfs-rom-ensure 0))
  (when (/= (nnfs-without-machine (signed-byte 32) (romfs-read 0 +nnfs-scratch-romhdr+ #x50)) 0)
    (return-from nnfs-rom-ensure 0))
  (when (/= (wr64 +nnfs-scratch-romhdr+) #x50)
    (return-from nnfs-rom-ensure 0))
  (setq *nnfs-rom-dhash-off* (wr64 (+ +nnfs-scratch-romhdr+ #x08))
        *nnfs-rom-dhash-sz*  (wr64 (+ +nnfs-scratch-romhdr+ #x10))
        *nnfs-rom-dmeta-off* (wr64 (+ +nnfs-scratch-romhdr+ #x18))
        *nnfs-rom-dmeta-sz*  (wr64 (+ +nnfs-scratch-romhdr+ #x20))
        *nnfs-rom-fhash-off* (wr64 (+ +nnfs-scratch-romhdr+ #x28))
        *nnfs-rom-fhash-sz*  (wr64 (+ +nnfs-scratch-romhdr+ #x30))
        *nnfs-rom-fmeta-off* (wr64 (+ +nnfs-scratch-romhdr+ #x38))
        *nnfs-rom-fmeta-sz*  (wr64 (+ +nnfs-scratch-romhdr+ #x40))
        *nnfs-rom-data-off*  (wr64 (+ +nnfs-scratch-romhdr+ #x48))
        *nnfs-rom-hdr-ok*    1
        *nnfs-rom-hdr-gen*   *romfs-gen*
        *nnfs-rom-stage-ok*  0)
  1)

(defun nnfs-rom-stage-ensure ()
  "stage RomFS metadata tables once into flat staging memory when total <= +NNFS-ROM-AUTO-CACHE-MAX+ -> 1 ok, 0 none"
  (when (= *nnfs-rom-stage-ok* 1)
    (if (<= *nnfs-rom-stage-end* *stage-top*)
        (return-from nnfs-rom-stage-ensure 1)
        (setq *nnfs-rom-stage-ok* 0)))
  (let ((sum (+ *nnfs-rom-dhash-sz* *nnfs-rom-dmeta-sz* *nnfs-rom-fhash-sz* *nnfs-rom-fmeta-sz*)))
    (declare (type (unsigned-byte 64) sum))
    (when (or (= sum 0) (> sum +nnfs-rom-auto-cache-max+))
      (return-from nnfs-rom-stage-ensure 0))
    (let* ((top *stage-top*)
           (base (stage-alloc (wrap 32 sum))))
      (declare (type (unsigned-byte 32) top base))
      (when (= base 0)
        (setq *stage-top* top)
        (return-from nnfs-rom-stage-ensure 0))
      (let* ((a-dhash base)
             (a-dmeta (+ a-dhash (wrap 32 *nnfs-rom-dhash-sz*)))
             (a-fhash (+ a-dmeta (wrap 32 *nnfs-rom-dmeta-sz*)))
             (a-fmeta (+ a-fhash (wrap 32 *nnfs-rom-fhash-sz*))))
        (declare (type (unsigned-byte 32) a-dhash a-dmeta a-fhash a-fmeta))
        (if (and (or (= *nnfs-rom-dhash-sz* 0)
                     (= (nnfs-without-machine (signed-byte 32)
                          (romfs-read-flat *nnfs-rom-dhash-off* a-dhash (wrap 32 *nnfs-rom-dhash-sz*))) 0))
                 (or (= *nnfs-rom-dmeta-sz* 0)
                     (= (nnfs-without-machine (signed-byte 32)
                          (romfs-read-flat *nnfs-rom-dmeta-off* a-dmeta (wrap 32 *nnfs-rom-dmeta-sz*))) 0))
                 (or (= *nnfs-rom-fhash-sz* 0)
                     (= (nnfs-without-machine (signed-byte 32)
                          (romfs-read-flat *nnfs-rom-fhash-off* a-fhash (wrap 32 *nnfs-rom-fhash-sz*))) 0))
                 (or (= *nnfs-rom-fmeta-sz* 0)
                     (= (nnfs-without-machine (signed-byte 32)
                          (romfs-read-flat *nnfs-rom-fmeta-off* a-fmeta (wrap 32 *nnfs-rom-fmeta-sz*))) 0)))
            (progn
              (setq *nnfs-rom-stage-ok* 1
                    *nnfs-rom-stage-dhash* a-dhash
                    *nnfs-rom-stage-dmeta* a-dmeta
                    *nnfs-rom-stage-fhash* a-fhash
                    *nnfs-rom-stage-fmeta* a-fmeta
                    *nnfs-rom-stage-end* *stage-top*)
              1)
            (progn
              (setq *stage-top* top)
              0))))))

(defun nnfs-rom-flat-p (m)
  "1 when mount M uses auto-staged flat RomFS metadata cache, else 0"
  (declare (type (unsigned-byte 32) m))
  (if (and (< m +nnfs-mounts+) (= (aref *nnfs-mnt-cache-ok* m) 2)) 1 0))

(defun nnfs-rom-u8 (flat ea)
  (declare (type (unsigned-byte 8) flat) (type (unsigned-byte 64) ea))
  (if (= flat 1) (mem-read 8 (wrap 32 ea)) (wr8 ea)))

(defun nnfs-rom-u32 (flat ea)
  (declare (type (unsigned-byte 8) flat) (type (unsigned-byte 64) ea))
  (if (= flat 1) (mem-read 32 (wrap 32 ea) :le) (wr32 ea)))

(defun nnfs-rom-u64 (flat ea)
  (declare (type (unsigned-byte 8) flat) (type (unsigned-byte 64) ea))
  (if (= flat 1) (mem-read 64 (wrap 32 ea) :le) (wr64 ea)))

(defun nnfs-rom-cache-bytes ()
  "compute required MountRom cache size rounded to 8 bytes (minimum #x100)"
  (if (= (nnfs-rom-ensure) 0)
      0
      (let ((sum (+ *nnfs-rom-dhash-sz* *nnfs-rom-dmeta-sz* *nnfs-rom-fhash-sz* *nnfs-rom-fmeta-sz*)))
        (declare (type (unsigned-byte 64) sum))
        (logand (+ (max sum #x100) 7) (lognot 7)))))

(defun nnfs-mnt-sd-of (m)
  (declare (type (unsigned-byte 32) m))
  (if (< m +nnfs-mounts+) (aref *nnfs-mnt-sd* m) 0))

(defun nnfs-img-read (sd off dst size)
  "read SIZE bytes from SystemData image SD (when /= 0) or game RomFS (when = 0) at OFF into guest wide DST -> 0 ok"
  (declare (type (unsigned-byte 32) sd) (type (unsigned-byte 64) off dst size))
  (if (/= sd 0)
      (sysdata-read sd off dst size)
      (nnfs-without-machine (signed-byte 32) (romfs-read off dst size))))

(defun nnfs-sd-parse-hdr (sd)
  "parse and bounds-check the 0x50-byte RomFS header of SystemData image SD -> (values ok dho dhs dmo dms fho fhs fmo fms doff img-sz)"
  (declare (type (unsigned-byte 32) sd))
  (let ((img-sz (sysdata-size sd)))
    (declare (type (unsigned-byte 64) img-sz))
    (when (< img-sz #x50)
      (return-from nnfs-sd-parse-hdr (values 0 0 0 0 0 0 0 0 0 0 0)))
    (when (/= (sysdata-read sd 0 +nnfs-scratch-romhdr+ #x50) 0)
      (return-from nnfs-sd-parse-hdr (values 0 0 0 0 0 0 0 0 0 0 0)))
    (let ((hlen (wr64 +nnfs-scratch-romhdr+))
          (dho (wr64 (+ +nnfs-scratch-romhdr+ #x08)))
          (dhs (wr64 (+ +nnfs-scratch-romhdr+ #x10)))
          (dmo (wr64 (+ +nnfs-scratch-romhdr+ #x18)))
          (dms (wr64 (+ +nnfs-scratch-romhdr+ #x20)))
          (fho (wr64 (+ +nnfs-scratch-romhdr+ #x28)))
          (fhs (wr64 (+ +nnfs-scratch-romhdr+ #x30)))
          (fmo (wr64 (+ +nnfs-scratch-romhdr+ #x38)))
          (fms (wr64 (+ +nnfs-scratch-romhdr+ #x40)))
          (doff (wr64 (+ +nnfs-scratch-romhdr+ #x48))))
      (declare (type (unsigned-byte 64) hlen dho dhs dmo dms fho fhs fmo fms doff))
      (if (and (>= hlen #x50)
               (<= dho img-sz) (<= dhs (- img-sz dho))
               (<= dmo img-sz) (<= dms (- img-sz dmo))
               (<= fho img-sz) (<= fhs (- img-sz fho))
               (<= fmo img-sz) (<= fms (- img-sz fmo))
               (<= doff img-sz))
          (values 1 dho dhs dmo dms fho fhs fmo fms doff img-sz)
          (values 0 0 0 0 0 0 0 0 0 0 0)))))

(defun nnfs-rom-dhash-off (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-dhash-off* m) *nnfs-rom-dhash-off*))
(defun nnfs-rom-dhash-sz (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-dhash-sz* m) *nnfs-rom-dhash-sz*))
(defun nnfs-rom-dmeta-off (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-dmeta-off* m) *nnfs-rom-dmeta-off*))
(defun nnfs-rom-dmeta-sz (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-dmeta-sz* m) *nnfs-rom-dmeta-sz*))
(defun nnfs-rom-fhash-off (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-fhash-off* m) *nnfs-rom-fhash-off*))
(defun nnfs-rom-fhash-sz (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-fhash-sz* m) *nnfs-rom-fhash-sz*))
(defun nnfs-rom-fmeta-off (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-fmeta-off* m) *nnfs-rom-fmeta-off*))
(defun nnfs-rom-fmeta-sz (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-fmeta-sz* m) *nnfs-rom-fmeta-sz*))
(defun nnfs-rom-data-off (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-data-off* m) *nnfs-rom-data-off*))

(defun nnfs-rom-dir-addr (m node)
  "address of RomFS directory entry NODE for mount M (wide cache, flat staging cache, or scratch), or 0 if oob"
  (declare (type (unsigned-byte 32) m node))
  (let ((dms (nnfs-rom-dmeta-sz m)))
    (declare (type (unsigned-byte 64) dms))
    (when (or (= node +nnfs-rom-none+) (> (+ node 24) dms))
      (return-from nnfs-rom-dir-addr 0))
    (if (and (< m +nnfs-mounts+) (/= (aref *nnfs-mnt-cache-ok* m) 0))
        (+ (aref *nnfs-mnt-dmeta* m) node)
        (let ((n (min #x340 (- dms node))))
          (declare (type (unsigned-byte 64) n))
          (nnfs-img-read (nnfs-mnt-sd-of m) (+ (nnfs-rom-dmeta-off m) node) +nnfs-scratch-roment+ n)
          +nnfs-scratch-roment+))))

(defun nnfs-rom-file-addr (m node)
  "address of RomFS file entry NODE for mount M (wide cache, flat staging cache, or scratch), or 0 if oob"
  (declare (type (unsigned-byte 32) m node))
  (let ((fms (nnfs-rom-fmeta-sz m)))
    (declare (type (unsigned-byte 64) fms))
    (when (or (= node +nnfs-rom-none+) (> (+ node 32) fms))
      (return-from nnfs-rom-file-addr 0))
    (if (and (< m +nnfs-mounts+) (/= (aref *nnfs-mnt-cache-ok* m) 0))
        (+ (aref *nnfs-mnt-fmeta* m) node)
        (let ((n (min #x340 (- fms node))))
          (declare (type (unsigned-byte 64) n))
          (nnfs-img-read (nnfs-mnt-sd-of m) (+ (nnfs-rom-fmeta-off m) node) +nnfs-scratch-roment+ n)
          +nnfs-scratch-roment+))))

(defun nnfs-rom-dhash-bucket (m b)
  (declare (type (unsigned-byte 32) m b))
  (let ((ck (if (< m +nnfs-mounts+) (aref *nnfs-mnt-cache-ok* m) 0)))
    (declare (type (unsigned-byte 8) ck))
    (cond ((= ck 1) (wr32 (+ (aref *nnfs-mnt-dhash* m) (* 4 b))))
          ((= ck 2) (mem-read 32 (+ (wrap 32 (aref *nnfs-mnt-dhash* m)) (* 4 b)) :le))
          (t (nnfs-img-read (nnfs-mnt-sd-of m) (+ (nnfs-rom-dhash-off m) (* 4 b)) +nnfs-scratch-roment+ 4)
             (wr32 +nnfs-scratch-roment+)))))

(defun nnfs-rom-fhash-bucket (m b)
  (declare (type (unsigned-byte 32) m b))
  (let ((ck (if (< m +nnfs-mounts+) (aref *nnfs-mnt-cache-ok* m) 0)))
    (declare (type (unsigned-byte 8) ck))
    (cond ((= ck 1) (wr32 (+ (aref *nnfs-mnt-fhash* m) (* 4 b))))
          ((= ck 2) (mem-read 32 (+ (wrap 32 (aref *nnfs-mnt-fhash* m)) (* 4 b)) :le))
          (t (nnfs-img-read (nnfs-mnt-sd-of m) (+ (nnfs-rom-fhash-off m) (* 4 b)) +nnfs-scratch-roment+ 4)
             (wr32 +nnfs-scratch-roment+)))))

(defun nnfs-rom-hash (parent start end)
  "RomFS name hash of *FS-NORM*[START..END) under directory offset PARENT"
  (declare (type (unsigned-byte 32) parent start end))
  (let ((h (logxor parent 123456789))
        (len (- end start)))
    (declare (type (unsigned-byte 32) h len))
    (dotimes (i len)
      (setq h (logxor (rotr 32 h 5) (aref *fs-norm* (+ start i)))))
    h))

(defun nnfs-rom-seg-match-at (flat ent-addr start end name-off nlen max-nlen)
  (declare (type (unsigned-byte 8) flat) (type (unsigned-byte 64) ent-addr)
           (type (unsigned-byte 32) start end name-off nlen max-nlen))
  (and (= (- end start) nlen)
       (<= nlen max-nlen)
       (dotimes (i nlen t)
         (when (/= (aref *fs-norm* (+ start i)) (nnfs-rom-u8 flat (+ ent-addr name-off i)))
           (return nil)))))

(defun nnfs-rom-find-dir (m parent start end)
  "find child directory of PARENT matching *FS-NORM*[START..END) via RomFS hash table (fallback sibling walk)"
  (declare (type (unsigned-byte 32) m parent start end))
  (let ((nb (wrap 32 (ash (nnfs-rom-dhash-sz m) -2)))
        (dms (nnfs-rom-dmeta-sz m))
        (flat (nnfs-rom-flat-p m))
        (found +nnfs-rom-none+))
    (declare (type (unsigned-byte 32) nb found) (type (unsigned-byte 64) dms) (type (unsigned-byte 8) flat))
    (if (> nb 0)
        (let* ((b (mod (nnfs-rom-hash parent start end) nb))
               (cur (nnfs-rom-dhash-bucket m b))
               (limit (wrap 32 (min #x100000 (+ 1 (ash dms -4))))))
          (declare (type (unsigned-byte 32) b cur limit))
          (dotimes (_ limit)
            (when (or (= cur +nnfs-rom-none+) (/= found +nnfs-rom-none+)) (return))
            (let ((ea (nnfs-rom-dir-addr m cur)))
              (declare (type (unsigned-byte 64) ea))
              (when (= ea 0) (return))
              (let ((ep (nnfs-rom-u32 flat ea))
                    (nlen (nnfs-rom-u32 flat (+ ea 20)))
                    (next (nnfs-rom-u32 flat (+ ea 16)))
                    (max-nlen (wrap 32 (min #x328 (- dms (+ cur 24))))))
                (declare (type (unsigned-byte 32) ep nlen next max-nlen))
                (if (and (= ep parent) (nnfs-rom-seg-match-at flat ea start end 24 nlen max-nlen))
                    (setq found cur)
                    (if (= next cur) (setq cur +nnfs-rom-none+) (setq cur next)))))))
        (let ((pea (nnfs-rom-dir-addr m parent)))
          (declare (type (unsigned-byte 64) pea))
          (when (/= pea 0)
            (let ((cdir (nnfs-rom-u32 flat (+ pea 8))))
              (declare (type (unsigned-byte 32) cdir))
              (loop while (and (= found +nnfs-rom-none+) (/= cdir +nnfs-rom-none+)) do
                (let ((ea (nnfs-rom-dir-addr m cdir)))
                  (declare (type (unsigned-byte 64) ea))
                  (when (= ea 0) (return))
                  (let ((nlen (nnfs-rom-u32 flat (+ ea 20)))
                        (next (nnfs-rom-u32 flat (+ ea 4)))
                        (max-nlen (wrap 32 (min #x328 (- dms (+ cdir 24))))))
                    (declare (type (unsigned-byte 32) nlen next max-nlen))
                    (if (nnfs-rom-seg-match-at flat ea start end 24 nlen max-nlen)
                        (setq found cdir)
                        (setq cdir next)))))))))
    found))

(defun nnfs-rom-find-file (m parent start end)
  "find child file of PARENT matching *FS-NORM*[START..END) -> (values node foff fsize)"
  (declare (type (unsigned-byte 32) m parent start end))
  (let* ((sd (nnfs-mnt-sd-of m))
         (nb (wrap 32 (ash (nnfs-rom-fhash-sz m) -2)))
         (fms (nnfs-rom-fmeta-sz m))
         (doff (nnfs-rom-data-off m))
         (img-sz (if (/= sd 0) (aref *nnfs-mnt-img-sz* m) 0))
         (flat (nnfs-rom-flat-p m))
         (found +nnfs-rom-none+)
         (foff 0)
         (fsz 0))
    (declare (type (unsigned-byte 32) sd nb found) (type (unsigned-byte 8) flat)
             (type (unsigned-byte 64) fms doff img-sz foff fsz))
    (if (> nb 0)
        (let* ((b (mod (nnfs-rom-hash parent start end) nb))
               (cur (nnfs-rom-fhash-bucket m b))
               (limit (wrap 32 (min #x100000 (+ 1 (ash fms -4))))))
          (declare (type (unsigned-byte 32) b cur limit))
          (dotimes (_ limit)
            (when (or (= cur +nnfs-rom-none+) (/= found +nnfs-rom-none+)) (return))
            (let ((ea (nnfs-rom-file-addr m cur)))
              (declare (type (unsigned-byte 64) ea))
              (when (= ea 0) (return))
              (let ((ep (nnfs-rom-u32 flat ea))
                    (nlen (nnfs-rom-u32 flat (+ ea 28)))
                    (next (nnfs-rom-u32 flat (+ ea 24)))
                    (max-nlen (wrap 32 (min #x320 (- fms (+ cur 32))))))
                (declare (type (unsigned-byte 32) ep nlen next max-nlen))
                (if (and (= ep parent) (nnfs-rom-seg-match-at flat ea start end 32 nlen max-nlen))
                    (let ((rel (nnfs-rom-u64 flat (+ ea 8)))
                          (sz (nnfs-rom-u64 flat (+ ea 16))))
                      (declare (type (unsigned-byte 64) rel sz))
                      (if (or (= sd 0) (and (<= doff img-sz) (<= rel (- img-sz doff))))
                          (setq found cur foff (+ doff rel) fsz sz)
                          (return)))
                    (if (= next cur) (setq cur +nnfs-rom-none+) (setq cur next)))))))
        (let ((pea (nnfs-rom-dir-addr m parent)))
          (declare (type (unsigned-byte 64) pea))
          (when (/= pea 0)
            (let ((cfile (nnfs-rom-u32 flat (+ pea 12))))
              (declare (type (unsigned-byte 32) cfile))
              (loop while (and (= found +nnfs-rom-none+) (/= cfile +nnfs-rom-none+)) do
                (let ((ea (nnfs-rom-file-addr m cfile)))
                  (declare (type (unsigned-byte 64) ea))
                  (when (= ea 0) (return))
                  (let ((nlen (nnfs-rom-u32 flat (+ ea 28)))
                        (next (nnfs-rom-u32 flat (+ ea 4)))
                        (max-nlen (wrap 32 (min #x320 (- fms (+ cfile 32))))))
                    (declare (type (unsigned-byte 32) nlen next max-nlen))
                    (if (nnfs-rom-seg-match-at flat ea start end 32 nlen max-nlen)
                        (let ((rel (nnfs-rom-u64 flat (+ ea 8)))
                              (sz (nnfs-rom-u64 flat (+ ea 16))))
                          (declare (type (unsigned-byte 64) rel sz))
                          (if (or (= sd 0) (and (<= doff img-sz) (<= rel (- img-sz doff))))
                              (setq found cfile foff (+ doff rel) fsz sz)
                              (return)))
                        (setq cfile next)))))))))
    (values found foff fsz)))

(defun nnfs-rom-path-hash64 (base plen)
  "64-bit FNV-1a hash of normalized path *FS-NORM*[BASE..BASE+PLEN)"
  (declare (type (unsigned-byte 32) base plen))
  (let ((h #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) h))
    (dotimes (i plen h)
      (setq h (wrap 64 (* (logxor h (aref *fs-norm* (+ base i))) #x100000001B3))))))

(defun nnfs-rom-path-bytes-eq-p (s base plen)
  (declare (type (unsigned-byte 32) s base plen))
  (let ((sbase (* s +nnfs-rpc-path-max+)))
    (declare (type (unsigned-byte 32) sbase))
    (dotimes (i plen t)
      (when (/= (aref *nnfs-rpc-bytes* (+ sbase i)) (aref *fs-norm* (+ base i)))
        (return nil)))))

(defun nnfs-rom-path-cache-unlink (s)
  (declare (type (unsigned-byte 32) s))
  (let ((b (wrap 32 (logand (aref *nnfs-rpc-hash* s) (- +nnfs-rpc-buckets+ 1))))
        (prev #xFF)
        (cur 0))
    (declare (type (unsigned-byte 32) b prev cur))
    (setq cur (aref *nnfs-rpc-bkt* b))
    (loop while (/= cur #xFF) do
      (let ((nxt (aref *nnfs-rpc-next* cur)))
        (declare (type (unsigned-byte 32) nxt))
        (if (= cur s)
            (progn
              (if (= prev #xFF)
                  (setf (aref *nnfs-rpc-bkt* b) nxt)
                  (setf (aref *nnfs-rpc-next* prev) nxt))
              (setf (aref *nnfs-rpc-next* s) #xFF)
              (return))
            (setq prev cur cur nxt))))))

(defun nnfs-rom-path-cache-find (gen h base plen)
  (declare (type (unsigned-byte 32) gen base plen) (type (unsigned-byte 64) h))
  (let ((b (wrap 32 (logand h (- +nnfs-rpc-buckets+ 1))))
        (cur 0))
    (declare (type (unsigned-byte 32) b cur))
    (setq cur (aref *nnfs-rpc-bkt* b))
    (loop while (/= cur #xFF) do
      (when (and (= (aref *nnfs-rpc-valid* cur) 1)
                 (= (aref *nnfs-rpc-gen* cur) gen)
                 (= (aref *nnfs-rpc-hash* cur) h)
                 (= (aref *nnfs-rpc-len* cur) plen)
                 (nnfs-rom-path-bytes-eq-p cur base plen))
        (return-from nnfs-rom-path-cache-find cur))
      (setq cur (aref *nnfs-rpc-next* cur)))
    +nnfs-rpc-slots+))

(defun nnfs-rom-path-cache-put (gen h base plen kind node foff fsize)
  (declare (type (unsigned-byte 32) gen base plen kind node) (type (unsigned-byte 64) h foff fsize))
  (let ((victim +nnfs-rpc-slots+)
        (best-age 0))
    (declare (type (unsigned-byte 32) victim best-age))
    (dotimes (i +nnfs-rpc-slots+)
      (when (= (aref *nnfs-rpc-valid* i) 0)
        (setq victim i)
        (return)))
    (when (= victim +nnfs-rpc-slots+)
      (setq victim 0
            best-age (wrap 32 (- *nnfs-rpc-clock* (aref *nnfs-rpc-tick* 0))))
      (loop for i from 1 below +nnfs-rpc-slots+ do
        (let ((age (wrap 32 (- *nnfs-rpc-clock* (aref *nnfs-rpc-tick* i)))))
          (declare (type (unsigned-byte 32) age))
          (when (> age best-age)
            (setq victim i best-age age))))
      (nnfs-rom-path-cache-unlink victim)
      (setq *nnfs-rpc-evicts* (wrap 32 (+ *nnfs-rpc-evicts* 1))))
    (let ((sbase (* victim +nnfs-rpc-path-max+))
          (b (wrap 32 (logand h (- +nnfs-rpc-buckets+ 1)))))
      (declare (type (unsigned-byte 32) sbase b))
      (dotimes (i plen)
        (setf (aref *nnfs-rpc-bytes* (+ sbase i)) (aref *fs-norm* (+ base i))))
      (setq *nnfs-rpc-clock* (wrap 32 (+ *nnfs-rpc-clock* 1)))
      (setf (aref *nnfs-rpc-valid* victim) 1
            (aref *nnfs-rpc-kind* victim) (wrap 8 kind)
            (aref *nnfs-rpc-gen* victim) gen
            (aref *nnfs-rpc-hash* victim) h
            (aref *nnfs-rpc-len* victim) plen
            (aref *nnfs-rpc-node* victim) node
            (aref *nnfs-rpc-foff* victim) foff
            (aref *nnfs-rpc-fsize* victim) fsize
            (aref *nnfs-rpc-tick* victim) *nnfs-rpc-clock*
            (aref *nnfs-rpc-next* victim) (aref *nnfs-rpc-bkt* b)
            (aref *nnfs-rpc-bkt* b) (wrap 8 victim))))
  nil)

(defun nnfs-rom-lookup (m slot)
  "look up normalized path in *FS-NORM* slot SLOT on mount M -> (values kind node foff fsize):
   kind = 0 missing, 1 dir (node=dir-off), 2 file (node=file-off, foff, fsize).
   Uses a 64-entry hash-indexed LRU path cache keyed by (*ROMFS-GEN*, path) for the game RomFS."
  (declare (type (unsigned-byte 32) m slot))
  (let ((sd (nnfs-mnt-sd-of m)))
    (declare (type (unsigned-byte 32) sd))
    (when (and (= sd 0) (= (nnfs-rom-ensure) 0))
      (return-from nnfs-rom-lookup (values 0 +nnfs-rom-none+ 0 0)))
    (when (and (= sd 0) (/= *nnfs-rpc-last-gen* *romfs-gen*))
      (nnfs-rom-path-cache-invalidate))
    (let ((plen (aref *fs-norm-len* slot))
          (base (* slot +nnfs-rpc-path-max+)))
      (declare (type (unsigned-byte 32) plen base))
      (when (= plen 0) (return-from nnfs-rom-lookup (values 1 0 0 0)))
      (let* ((gen *romfs-gen*)
             (h (if (= sd 0) (nnfs-rom-path-hash64 base plen) 0))
             (hit (if (= sd 0) (nnfs-rom-path-cache-find gen h base plen) +nnfs-rpc-slots+)))
        (declare (type (unsigned-byte 32) gen hit) (type (unsigned-byte 64) h))
        (when (< hit +nnfs-rpc-slots+)
          (setq *nnfs-rpc-clock* (wrap 32 (+ *nnfs-rpc-clock* 1))
                *nnfs-rpc-hits* (wrap 32 (+ *nnfs-rpc-hits* 1)))
          (setf (aref *nnfs-rpc-tick* hit) *nnfs-rpc-clock*)
          (return-from nnfs-rom-lookup
            (values (aref *nnfs-rpc-kind* hit)
                    (aref *nnfs-rpc-node* hit)
                    (aref *nnfs-rpc-foff* hit)
                    (aref *nnfs-rpc-fsize* hit))))
        (when (= sd 0)
          (setq *nnfs-rpc-misses* (wrap 32 (+ *nnfs-rpc-misses* 1))))
        (let ((dir 0)
              (pos 0)
              (rkind 1)
              (rnode 0)
              (rfoff 0)
              (rfsize 0))
          (declare (type (unsigned-byte 32) dir pos rkind rnode) (type (unsigned-byte 64) rfoff rfsize))
          (loop while (< pos plen) do
            (let ((end pos))
              (declare (type (unsigned-byte 32) end))
              (loop while (and (< end plen) (/= (aref *fs-norm* (+ base end)) 47)) do
                (setq end (+ end 1)))
              (let ((last-p (= end plen))
                    (matched-dir (nnfs-rom-find-dir m dir (+ base pos) (+ base end))))
                (declare (type (unsigned-byte 32) matched-dir))
                (cond ((/= matched-dir +nnfs-rom-none+)
                       (setq dir matched-dir pos (+ end 1) rnode matched-dir))
                      (last-p
                       (multiple-value-bind (fnode foff fsz) (nnfs-rom-find-file m dir (+ base pos) (+ base end))
                         (declare (type (unsigned-byte 32) fnode) (type (unsigned-byte 64) foff fsz))
                         (if (/= fnode +nnfs-rom-none+)
                             (setq rkind 2 rnode fnode rfoff foff rfsize fsz)
                             (setq rkind 0 rnode +nnfs-rom-none+ rfoff 0 rfsize 0)))
                       (return))
                      (t
                       (setq rkind 0 rnode +nnfs-rom-none+ rfoff 0 rfsize 0)
                       (return))))))
          (when (= sd 0)
            (nnfs-rom-path-cache-put gen h base plen rkind rnode rfoff rfsize))
          (values rkind rnode rfoff rfsize))))))

;;; ---- mount implementations ------------------------------------------------------------------------

(defun nnfs-mount-rom-impl (name cache cache-size reserved)
  (declare (type (unsigned-byte 64) name cache cache-size) (type (unsigned-byte 8) reserved))
  (let ((rc (nnfs-check-mount-name name reserved)))
    (declare (type (unsigned-byte 32) rc))
    (when (/= rc 0) (return-from nnfs-mount-rom-impl rc))
    (when (/= (nnfs-find-mount name) +nnfs-mounts+) (return-from nnfs-mount-rom-impl +rc-nnfs-mount-exists+))
    (when (= (nnfs-rom-ensure) 0) (return-from nnfs-mount-rom-impl rc-fs-target-not-found))
    (let ((need (nnfs-rom-cache-bytes)))
      (declare (type (unsigned-byte 64) need))
      (when (and (/= cache 0) (< cache-size need))
        (return-from nnfs-mount-rom-impl +rc-nnfs-cache-too-small+))
      (let ((slot (nnfs-alloc-mount name (nnfs-mount-len name) +nnfs-kind-rom+ fs-none 1 0)))
        (declare (type (unsigned-byte 32) slot))
        (when (= slot +nnfs-mounts+)
          (return-from nnfs-mount-rom-impl rc-out-of-handles))
        (cond
          ((and (/= cache 0) (>= cache-size need))
           (let* ((a-dhash cache)
                  (a-dmeta (+ a-dhash *nnfs-rom-dhash-sz*))
                  (a-fhash (+ a-dmeta *nnfs-rom-dmeta-sz*))
                  (a-fmeta (+ a-fhash *nnfs-rom-fhash-sz*)))
             (declare (type (unsigned-byte 64) a-dhash a-dmeta a-fhash a-fmeta))
             (when (and (or (= *nnfs-rom-dhash-sz* 0)
                            (= (nnfs-without-machine (signed-byte 32)
                                 (romfs-read *nnfs-rom-dhash-off* a-dhash *nnfs-rom-dhash-sz*)) 0))
                        (or (= *nnfs-rom-dmeta-sz* 0)
                            (= (nnfs-without-machine (signed-byte 32)
                                 (romfs-read *nnfs-rom-dmeta-off* a-dmeta *nnfs-rom-dmeta-sz*)) 0))
                        (or (= *nnfs-rom-fhash-sz* 0)
                            (= (nnfs-without-machine (signed-byte 32)
                                 (romfs-read *nnfs-rom-fhash-off* a-fhash *nnfs-rom-fhash-sz*)) 0))
                        (or (= *nnfs-rom-fmeta-sz* 0)
                            (= (nnfs-without-machine (signed-byte 32)
                                 (romfs-read *nnfs-rom-fmeta-off* a-fmeta *nnfs-rom-fmeta-sz*)) 0)))
               (setf (aref *nnfs-mnt-cache-ok* slot) 1
                     (aref *nnfs-mnt-dhash* slot) a-dhash
                     (aref *nnfs-mnt-dmeta* slot) a-dmeta
                     (aref *nnfs-mnt-fhash* slot) a-fhash
                     (aref *nnfs-mnt-fmeta* slot) a-fmeta))))
          ((= cache 0)
           (when (= (nnfs-rom-stage-ensure) 1)
             (setf (aref *nnfs-mnt-cache-ok* slot) 2
                   (aref *nnfs-mnt-dhash* slot) *nnfs-rom-stage-dhash*
                   (aref *nnfs-mnt-dmeta* slot) *nnfs-rom-stage-dmeta*
                   (aref *nnfs-mnt-fhash* slot) *nnfs-rom-stage-fhash*
                   (aref *nnfs-mnt-fmeta* slot) *nnfs-rom-stage-fmeta*))))
        0))))

(defun nnfs-mount-save-impl (name kind attr ro)
  (declare (type (unsigned-byte 64) name attr) (type (unsigned-byte 8) kind ro))
  (let ((rc (nnfs-check-mount-name name 0)))
    (declare (type (unsigned-byte 32) rc))
    (when (/= rc 0) (return-from nnfs-mount-save-impl rc))
    (when (/= (nnfs-find-mount name) +nnfs-mounts+) (return-from nnfs-mount-save-impl +rc-nnfs-mount-exists+))
    (let ((fss (if (= ro 1) (fss-open-save-ro kind attr) (fss-open-save kind attr))))
      (declare (type (unsigned-byte 32) fss))
      (when (= fss fs-none) (return-from nnfs-mount-save-impl rc-out-of-handles))
      (when (= (nnfs-alloc-mount name (nnfs-mount-len name) +nnfs-kind-fss+ fss ro kind) +nnfs-mounts+)
        (fss-close fss)
        (return-from nnfs-mount-save-impl rc-out-of-handles))
      0)))

(defun nnfs-uid-to-attr (uid app)
  "populate +NNFS-SCRATCH-ATTR+ with SaveDataAttribute for 16B UID (or 0 for none) -> attr addr"
  (declare (type (unsigned-byte 64) uid app))
  (dotimes (i #x40) (ww8 (+ +nnfs-scratch-attr+ i) 0))
  (ww64 +nnfs-scratch-attr+ app)
  (when (/= uid 0)
    (ww64 (+ +nnfs-scratch-attr+ 8) (wr64 uid))
    (ww64 (+ +nnfs-scratch-attr+ 16) (wr64 (+ uid 8))))
  +nnfs-scratch-attr+)

(defun nnfs-cache-attr (index)
  "populate +NNFS-SCRATCH-ATTR+ with cache storage SaveDataAttribute for INDEX -> attr addr"
  (declare (type (unsigned-byte 16) index))
  (dotimes (i #x40) (ww8 (+ +nnfs-scratch-attr+ i) 0))
  (ww8 (+ +nnfs-scratch-attr+ #x20) +nnfs-save-cache+)
  (ww16 (+ +nnfs-scratch-attr+ #x22) index)
  +nnfs-scratch-attr+)

(defun nnfs-commit-mount (m)
  "commit native mount M if it is backed by a file system -> a result"
  (declare (type (unsigned-byte 32) m))
  (if (= (aref *nnfs-mnt-kind* m) +nnfs-kind-fss+)
      (fss-commit (aref *nnfs-mnt-fss* m))
      0))

(defun nnfs-mount-sd-impl (name)
  (declare (type (unsigned-byte 64) name))
  (let ((rc (nnfs-check-mount-name name 0)))
    (declare (type (unsigned-byte 32) rc))
    (when (/= rc 0) (return-from nnfs-mount-sd-impl rc))
    (when (/= (nnfs-find-mount name) +nnfs-mounts+) (return-from nnfs-mount-sd-impl +rc-nnfs-mount-exists+))
    (let ((fss (fss-open-sd)))
      (declare (type (unsigned-byte 32) fss))
      (when (= fss fs-none) (return-from nnfs-mount-sd-impl rc-out-of-handles))
      (when (= (nnfs-alloc-mount name (nnfs-mount-len name) +nnfs-kind-fss+ fss 0 0) +nnfs-mounts+)
        (fss-close fss)
        (return-from nnfs-mount-sd-impl rc-out-of-handles))
      0)))

;;; ---- native handle helpers ------------------------------------------------------------------------

(defun nnfs-handle-tag (h)
  (declare (type (unsigned-byte 64) h))
  (logand h +nnfs-tag-mask+))

(defun nnfs-handle-slot (h)
  (declare (type (unsigned-byte 64) h))
  (wrap 32 (logand h #xFFFFFFFF)))

(defun nnfs-native-file-p (h)
  (declare (type (unsigned-byte 64) h))
  (let ((tag (nnfs-handle-tag h))
        (s (nnfs-handle-slot h)))
    (declare (type (unsigned-byte 64) tag) (type (unsigned-byte 32) s))
    (or (and (= tag +nnfs-tag-file+) (< s 32) (/= (aref *nnfs-hf-mnt* s) #xFF))
        (and (= tag +nnfs-tag-romfile+) (< s +nnfs-rom-files+) (= (aref *nnfs-rf-used* s) 1)))))

(defun nnfs-native-dir-p (h)
  (declare (type (unsigned-byte 64) h))
  (let ((tag (nnfs-handle-tag h))
        (s (nnfs-handle-slot h)))
    (declare (type (unsigned-byte 64) tag) (type (unsigned-byte 32) s))
    (or (and (= tag +nnfs-tag-dir+) (< s 16) (/= (aref *nnfs-hd-mnt* s) #xFF))
        (and (= tag +nnfs-tag-romdir+) (< s +nnfs-rom-dirs+) (= (aref *nnfs-rd-used* s) 1)))))

(defun nnfs-read-file-impl (out-read h offset buf size)
  (declare (type (unsigned-byte 64) out-read h offset buf size))
  (let ((so (sext 64 offset))
        (sz (sext 64 size)))
    (declare (type (signed-byte 64) so sz))
    (when (< so 0) (return-from nnfs-read-file-impl +rc-nnfs-negative-offset+))
    (when (< sz 0) (return-from nnfs-read-file-impl +rc-nnfs-negative-size+))
    (when (and (> sz 0) (= buf 0)) (return-from nnfs-read-file-impl +rc-nnfs-null-argument+))
    (let ((tag (nnfs-handle-tag h))
          (s (nnfs-handle-slot h)))
      (declare (type (unsigned-byte 64) tag) (type (unsigned-byte 32) s))
      (if (= tag +nnfs-tag-file+)
          (multiple-value-bind (rc fh is-host n) (file-read-begin s offset size)
            (declare (type (unsigned-byte 32) rc fh) (type (unsigned-byte 8) is-host) (type (unsigned-byte 64) n))
            (cond ((/= rc rc-ok) rc)
                  ((= n 0)
                   (when (/= out-read 0) (ww64 out-read 0))
                   0)
                  (t (let ((got (nnfs-without-machine (signed-byte 64)
                                  (file-read-do fh is-host offset buf n))))
                       (declare (type (signed-byte 64) got))
                       (if (< got 0)
                           rc-fs-usable-space-not-enough
                           (progn
                             (when (/= out-read 0) (ww64 out-read (wrap 64 got)))
                             0))))))
          (let* ((m (aref *nnfs-rf-mnt* s))
                 (sd (nnfs-mnt-sd-of m))
                 (base (aref *nnfs-rf-off* s))
                 (fsize (aref *nnfs-rf-size* s))
                 (avail (if (< offset fsize) (- fsize offset) 0))
                 (n (min size avail)))
            (declare (type (unsigned-byte 32) m sd) (type (unsigned-byte 64) base fsize avail n))
            (when (> n 0)
              (when (/= sd 0)
                (let ((img-sz (aref *nnfs-mnt-img-sz* m)))
                  (declare (type (unsigned-byte 64) img-sz))
                  (setq n (if (and (< base img-sz) (< offset (- img-sz base)))
                              (min n (- (- img-sz base) offset))
                              0))))
              (when (> n 0)
                (nnfs-img-read sd (+ base offset) buf n)))
            (when (/= out-read 0) (ww64 out-read n))
            0)))))

(defun nnfs-rom-dir-step (d write-out dst max)
  "advance/count RomFS dir D; when WRITE-OUT=1 write entries to DST up to MAX -> entries read"
  (declare (type (unsigned-byte 32) d) (type (unsigned-byte 8) write-out) (type (unsigned-byte 64) dst max))
  (let* ((n 0)
         (m (aref *nnfs-rd-mnt* d))
         (flat (nnfs-rom-flat-p m))
         (mode (aref *nnfs-rd-mode* d))
         (cur-dir (aref *nnfs-rd-cur-dir* d))
         (cur-file (aref *nnfs-rd-cur-file* d)))
    (declare (type (unsigned-byte 64) n) (type (unsigned-byte 32) m mode cur-dir cur-file)
             (type (unsigned-byte 8) flat))
    (when (/= (logand mode 1) 0)
      (loop while (and (or (= write-out 0) (< n max)) (/= cur-dir +nnfs-rom-none+)) do
        (let ((ea (nnfs-rom-dir-addr m cur-dir)))
          (declare (type (unsigned-byte 64) ea))
          (when (= ea 0) (return))
          (let ((next (nnfs-rom-u32 flat (+ ea 4)))
                (nlen (min (nnfs-rom-u32 flat (+ ea 20)) #x2FF)))
            (declare (type (unsigned-byte 32) next nlen))
            (when (= write-out 1)
              (let ((at (+ dst (* n +nnfs-entry-size+))))
                (declare (type (unsigned-byte 64) at))
                (dotimes (i +nnfs-entry-size+) (ww8 (+ at i) 0))
                (dotimes (i nlen) (ww8 (+ at i) (nnfs-rom-u8 flat (+ ea 24 i))))
                (ww8 (+ at #x304) 0)))
            (setq cur-dir next n (+ n 1))))))
    (when (/= (logand mode 2) 0)
      (loop while (and (or (= write-out 0) (< n max)) (/= cur-file +nnfs-rom-none+)) do
        (let ((ea (nnfs-rom-file-addr m cur-file)))
          (declare (type (unsigned-byte 64) ea))
          (when (= ea 0) (return))
          (let ((next (nnfs-rom-u32 flat (+ ea 4)))
                (fsz (nnfs-rom-u64 flat (+ ea 16)))
                (nlen (min (nnfs-rom-u32 flat (+ ea 28)) #x2FF)))
            (declare (type (unsigned-byte 32) next nlen) (type (unsigned-byte 64) fsz))
            (when (= write-out 1)
              (let ((at (+ dst (* n +nnfs-entry-size+))))
                (declare (type (unsigned-byte 64) at))
                (dotimes (i +nnfs-entry-size+) (ww8 (+ at i) 0))
                (dotimes (i nlen) (ww8 (+ at i) (nnfs-rom-u8 flat (+ ea 32 i))))
                (ww8 (+ at #x304) 1)
                (when (= (logand mode +nnfs-dir-no-size+) 0)
                  (ww64 (+ at #x308) fsz))))
            (setq cur-file next n (+ n 1))))))
    (when (= write-out 1)
      (setf (aref *nnfs-rd-cur-dir* d) cur-dir
            (aref *nnfs-rd-cur-file* d) cur-file))
    n))

;;; ---- 90 64-bit defhook declarations from fs.hook --------------------------------------------------

(defhook nnfs-mount-rom "_ZN2nn2fs8MountRomEPKcPvm"
  :family nn-fs :ret :u32 :args ((name :addr) (cache :addr) (cache-size :u64))
  (nnfs-mount-rom-impl name cache cache-size 1))

(defhook nnfs-mount-rom-name "_ZN2nn2fs8MountRomEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-rom-impl name 0 0 1))

(defhook nnfs-query-mount-rom-cache-size "_ZN2nn2fs22QueryMountRomCacheSizeEPm"
  :family nn-fs :ret :u32 :args ((size :addr))
  (cond ((= size 0) +rc-nnfs-null-argument+)
        ((= (nnfs-rom-ensure) 0) rc-fs-target-not-found)
        (t (ww64 size (nnfs-rom-cache-bytes)) 0)))

(defhook nnfs-mount-rom-program "_ZN2nn2fs8MountRomEPKciPvm"
  :family nn-fs :ret :u32 :args ((name :addr) (program :i32) (cache :addr) (cache-size :u64))
  (if (/= program 0) rc-fs-target-not-found (nnfs-mount-rom-impl name cache cache-size 1)))

(defhook nnfs-query-mount-rom-cache-size-program "_ZN2nn2fs22QueryMountRomCacheSizeEPmi"
  :family nn-fs :ret :u32 :args ((size :addr) (program :i32))
  (cond ((= size 0) +rc-nnfs-null-argument+)
        ((or (/= program 0) (= (nnfs-rom-ensure) 0)) rc-fs-target-not-found)
        (t (ww64 size (nnfs-rom-cache-bytes)) 0)))

(defhook nnfs-mount-save-data "_ZN2nn2fs13MountSaveDataEPKcRKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((name :addr) (uid :addr))
  (nnfs-mount-save-impl name +nnfs-save-account+ (nnfs-uid-to-attr uid 0) 0))

(defhook nnfs-mount-device-save-data "_ZN2nn2fs19MountDeviceSaveDataEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-save-impl name +nnfs-save-device+ (nnfs-uid-to-attr 0 0) 0))

(defhook nnfs-mount-save-data-read-only "_ZN2nn2fs21MountSaveDataReadOnlyEPKcNS_13ApplicationIdERKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((name :addr) (application :u64) (uid :addr))
  (nnfs-mount-save-impl name +nnfs-save-account+ (nnfs-uid-to-attr uid application) 1))

(defhook nnfs-mount-save-data-read-only-user "_ZN2nn2fs21MountSaveDataReadOnlyEPKcNS_3ncm13ApplicationIdENS0_6UserIdE"
  :family nn-fs :ret :u32 :args ((name :addr) (application :u64) (uid-lo :u64) (uid-hi :u64))
  (dotimes (i #x40) (ww8 (+ +nnfs-scratch-attr+ i) 0))
  (ww64 +nnfs-scratch-attr+ application)
  (ww64 (+ +nnfs-scratch-attr+ 8) uid-lo)
  (ww64 (+ +nnfs-scratch-attr+ 16) uid-hi)
  (nnfs-mount-save-impl name +nnfs-save-account+ +nnfs-scratch-attr+ 1))

(defhook nnfs-is-save-data-existing "_ZN2nn2fs18IsSaveDataExistingENS_13ApplicationIdERKNS_7account3UidE"
  :family nn-fs :ret :bool :args ((application :u64) (uid :addr))
  (fss-save-exists-p +nnfs-save-account+ (nnfs-uid-to-attr uid application) 0))

(defhook nnfs-is-own-save-data-existing "_ZN2nn2fs18IsSaveDataExistingERKNS_7account3UidE"
  :family nn-fs :ret :bool :args ((uid :addr))
  (fss-save-exists-p +nnfs-save-account+ (nnfs-uid-to-attr uid 0) 0))

(defhook nnfs-is-save-data-existing-result "_ZN2nn2fs18IsSaveDataExistingEPbNS_13ApplicationIdERKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((out :addr) (application :u64) (uid :addr))
  (if (= out 0)
      +rc-nnfs-null-argument+
      (progn (ww8 out (fss-save-exists-p +nnfs-save-account+ (nnfs-uid-to-attr uid application) 0)) 0)))

(defhook nnfs-is-own-save-data-existing-result "_ZN2nn2fs18IsSaveDataExistingEPbRKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((out :addr) (uid :addr))
  (if (= out 0)
      +rc-nnfs-null-argument+
      (progn (ww8 out (fss-save-exists-p +nnfs-save-account+ (nnfs-uid-to-attr uid 0) 0)) 0)))

(defhook nnfs-mount-cache-storage "_ZN2nn2fs17MountCacheStorageEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-save-impl name +nnfs-save-cache+ (nnfs-cache-attr 0) 0))

(defhook nnfs-mount-cache-storage-index "_ZN2nn2fs17MountCacheStorageEPKci"
  :family nn-fs :ret :u32 :args ((name :addr) (index :i32))
  (if (< index 0)
      +rc-nnfs-negative-count+
      (nnfs-mount-save-impl name +nnfs-save-cache+ (nnfs-cache-attr (wrap 16 index)) 0)))

(defhook nnfs-mount-temporary-storage "_ZN2nn2fs21MountTemporaryStorageEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-save-impl name +nnfs-save-temporary+ (nnfs-uid-to-attr 0 0) 0))

(defhook nnfs-unmount "_ZN2nn2fs7UnmountEPKc"
  :family nn-fs :ret :void :args ((name :addr))
  (let ((m (nnfs-find-mount name)))
    (declare (type (unsigned-byte 32) m))
    (if (= m +nnfs-mounts+)
        (when (> *hook-depth* 0) (hook-original cpu))
        (progn
          (dotimes (i 32)
            (when (= (aref *nnfs-hf-mnt* i) m)
              (file-close i)
              (setf (aref *nnfs-hf-mnt* i) #xFF (aref *nnfs-hf-dirty* i) 0)))
          (dotimes (i 16)
            (when (= (aref *nnfs-hd-mnt* i) m)
              (dir-close i)
              (setf (aref *nnfs-hd-mnt* i) #xFF)))
          (dotimes (i +nnfs-rom-files+)
            (when (and (= (aref *nnfs-rf-used* i) 1) (= (aref *nnfs-rf-mnt* i) m))
              (setf (aref *nnfs-rf-used* i) 0 (aref *nnfs-rf-mnt* i) #xFF)))
          (dotimes (i +nnfs-rom-dirs+)
            (when (and (= (aref *nnfs-rd-used* i) 1) (= (aref *nnfs-rd-mnt* i) m))
              (setf (aref *nnfs-rd-used* i) 0 (aref *nnfs-rd-mnt* i) #xFF)))
          (when (and (= (aref *nnfs-mnt-kind* m) +nnfs-kind-fss+)
                     (/= (aref *nnfs-mnt-fss* m) fs-none))
            (fss-close (aref *nnfs-mnt-fss* m)))
          (setf (aref *nnfs-mnt-kind* m) +nnfs-kind-free+
                (aref *nnfs-mnt-fss* m) fs-none
                (aref *nnfs-mnt-sd* m) 0
                (aref *nnfs-mnt-cache-ok* m) 0
                (aref *nnfs-mnt-dhash* m) 0
                (aref *nnfs-mnt-dmeta* m) 0
                (aref *nnfs-mnt-fhash* m) 0
                (aref *nnfs-mnt-fmeta* m) 0
                (aref *nnfs-mnt-dhash-off* m) 0
                (aref *nnfs-mnt-dhash-sz* m) 0
                (aref *nnfs-mnt-dmeta-off* m) 0
                (aref *nnfs-mnt-dmeta-sz* m) 0
                (aref *nnfs-mnt-fhash-off* m) 0
                (aref *nnfs-mnt-fhash-sz* m) 0
                (aref *nnfs-mnt-fmeta-off* m) 0
                (aref *nnfs-mnt-fmeta-sz* m) 0
                (aref *nnfs-mnt-data-off* m) 0
                (aref *nnfs-mnt-img-sz* m) 0
                (aref *nnfs-mnt-nlen* m) 0))))
  nil)

(defhook nnfs-is-mounted "_ZN2nn2fs9IsMountedEPKc"
  :family nn-fs :ret :bool :args ((name :addr))
  (if (/= (nnfs-find-mount name) +nnfs-mounts+)
      1
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook nnfs-open-file "_ZN2nn2fs8OpenFileEPNS0_10FileHandleEPKci"
  :family nn-fs :ret :u32 :args ((handle :addr) (path :addr) (mode :i32))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= handle 0) +rc-nnfs-null-argument+)
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-fss+)
           (if (and (= (aref *nnfs-mnt-ro* m) 1) (/= (logand mode 2) 0))
               rc-fs-write-unpermitted
               (let ((res (fs-file-open (aref *nnfs-mnt-fss* m) (wrap 32 mode))))
                 (declare (type (unsigned-byte 32) res))
                 (when (= res 0)
                   (setf (aref *nnfs-hf-mnt* *fs-out*) (wrap 8 m)
                         (aref *nnfs-hf-mode* *fs-out*) (wrap 8 (logand mode 7))
                         (aref *nnfs-hf-dirty* *fs-out*) 0)
                   (ww64 handle (logior +nnfs-tag-file+ *fs-out*)))
                 res)))
          (t ; RomFS
           (if (or (= (logand mode 3) 0) (/= (logand mode (lognot 7)) 0) (/= (logand mode 2) 0))
               rc-fs-invalid-mode-for-file-open
               (multiple-value-bind (kind node foff fsize) (nnfs-rom-lookup m 0)
                 (declare (type (unsigned-byte 32) kind node) (type (unsigned-byte 64) foff fsize) (ignore node))
                 (if (/= kind 2)
                     rc-fs-path-not-found
                     (let ((rf (dotimes (i +nnfs-rom-files+ +nnfs-rom-files+)
                                 (when (= (aref *nnfs-rf-used* i) 0) (return i)))))
                       (declare (type (unsigned-byte 32) rf))
                       (if (= rf +nnfs-rom-files+)
                           rc-out-of-handles
                           (progn
                             (setf (aref *nnfs-rf-used* rf) 1 (aref *nnfs-rf-mnt* rf) (wrap 8 m)
                                   (aref *nnfs-rf-mode* rf) (wrap 8 (logand mode 7))
                                   (aref *nnfs-rf-off* rf) foff (aref *nnfs-rf-size* rf) fsize)
                             (ww64 handle (logior +nnfs-tag-romfile+ rf))
                             0))))))))))

(defhook nnfs-close-file "_ZN2nn2fs9CloseFileENS0_10FileHandleE"
  :family nn-fs :ret :void :args ((h :u64))
  (if (not (nnfs-native-file-p h))
      (when (> *hook-depth* 0) (hook-original cpu))
      (let ((tag (nnfs-handle-tag h)) (s (nnfs-handle-slot h)))
        (declare (type (unsigned-byte 64) tag) (type (unsigned-byte 32) s))
        (if (= tag +nnfs-tag-file+)
            (progn (file-close s)
                   (setf (aref *nnfs-hf-mnt* s) #xFF (aref *nnfs-hf-dirty* s) 0))
            (setf (aref *nnfs-rf-used* s) 0 (aref *nnfs-rf-mnt* s) #xFF))))
  nil)

(defhook nnfs-read-file "_ZN2nn2fs8ReadFileEPmNS0_10FileHandleElPvm"
  :family nn-fs :ret :u32 :args ((out-read :addr) (h :u64) (offset :i64) (buf :addr) (size :u64))
  (if (not (nnfs-native-file-p h))
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
      (if (= out-read 0)
          +rc-nnfs-null-argument+
          (nnfs-read-file-impl out-read h offset buf size))))

(defhook nnfs-read-file-option "_ZN2nn2fs8ReadFileEPmNS0_10FileHandleElPvmRKNS0_10ReadOptionE"
  :family nn-fs :ret :u32 :args ((out-read :addr) (h :u64) (offset :i64) (buf :addr) (size :u64) (opt :addr))
  (declare (ignore opt))
  (if (not (nnfs-native-file-p h))
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
      (if (= out-read 0)
          +rc-nnfs-null-argument+
          (nnfs-read-file-impl out-read h offset buf size))))

(defhook nnfs-read-file-exact "_ZN2nn2fs8ReadFileENS0_10FileHandleElPvm"
  :family nn-fs :ret :u32 :args ((h :u64) (offset :i64) (buf :addr) (size :u64))
  (if (not (nnfs-native-file-p h))
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
      (let ((r (nnfs-read-file-impl +nnfs-scratch-path+ h offset buf size)))
        (declare (type (unsigned-byte 32) r))
        (if (and (= r 0) (/= (wr64 +nnfs-scratch-path+) size))
            rc-fs-out-of-range
            r))))

(defhook nnfs-read-file-exact-option "_ZN2nn2fs8ReadFileENS0_10FileHandleElPvmRKNS0_10ReadOptionE"
  :family nn-fs :ret :u32 :args ((h :u64) (offset :i64) (buf :addr) (size :u64) (opt :addr))
  (declare (ignore opt))
  (if (not (nnfs-native-file-p h))
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
      (let ((r (nnfs-read-file-impl +nnfs-scratch-path+ h offset buf size)))
        (declare (type (unsigned-byte 32) r))
        (if (and (= r 0) (/= (wr64 +nnfs-scratch-path+) size))
            rc-fs-out-of-range
            r))))

(defhook nnfs-write-file "_ZN2nn2fs9WriteFileENS0_10FileHandleElPKvmRKNS0_11WriteOptionE"
  :family nn-fs :ret :u32 :args ((h :u64) (offset :i64) (buf :addr) (size :u64) (opt :addr))
  (declare (ignore opt))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((< offset 0) +rc-nnfs-negative-offset+)
        ((< (sext 64 size) 0) +rc-nnfs-negative-size+)
        ((and (> size 0) (= buf 0)) +rc-nnfs-null-argument+)
        ((= (nnfs-handle-tag h) +nnfs-tag-romfile+) rc-fs-write-unpermitted)
        (t
         (let* ((s (nnfs-handle-slot h))
                (r (file-write s offset buf size)))
           (declare (type (unsigned-byte 32) s r))
           (when (= r 0) (setf (aref *nnfs-hf-dirty* s) 1))
           r))))

(defhook nnfs-flush-file "_ZN2nn2fs9FlushFileENS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((h :u64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= (nnfs-handle-tag h) +nnfs-tag-romfile+) 0)
        (t
         (let ((s (nnfs-handle-slot h)))
           (declare (type (unsigned-byte 32) s))
           (file-flush s)
           (setf (aref *nnfs-hf-dirty* s) 0)
           0))))

(defhook nnfs-set-file-size "_ZN2nn2fs11SetFileSizeENS0_10FileHandleEl"
  :family nn-fs :ret :u32 :args ((h :u64) (size :i64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((< size 0) +rc-nnfs-negative-size+)
        ((= (nnfs-handle-tag h) +nnfs-tag-romfile+) rc-fs-unsupported-operation)
        (t (file-set-size (nnfs-handle-slot h) size))))

(defhook nnfs-get-file-size "_ZN2nn2fs11GetFileSizeEPlNS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((out-size :addr) (h :u64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= out-size 0) +rc-nnfs-null-argument+)
        ((= (nnfs-handle-tag h) +nnfs-tag-romfile+)
         (ww64 out-size (aref *nnfs-rf-size* (nnfs-handle-slot h))) 0)
        (t (ww64 out-size (file-size (nnfs-handle-slot h))) 0)))

(defhook nnfs-get-file-open-mode "_ZN2nn2fs15GetFileOpenModeENS0_10FileHandleE"
  :family nn-fs :ret :i32 :args ((h :u64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= (nnfs-handle-tag h) +nnfs-tag-romfile+) (aref *nnfs-rf-mode* (nnfs-handle-slot h)))
        (t (aref *nnfs-hf-mode* (nnfs-handle-slot h)))))

(defhook nnfs-query-range "_ZN2nn2fs10QueryRangeEPNS0_14QueryRangeInfoENS0_10FileHandleEll"
  :family nn-fs :ret :u32 :args ((info :addr) (h :u64) (offset :i64) (size :i64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= info 0) +rc-nnfs-null-argument+)
        ((< offset 0) +rc-nnfs-negative-offset+)
        ((< size 0) +rc-nnfs-negative-size+)
        (t (ww32 info 0) (ww32 (+ info 4) 0) (ww64 (+ info 8) 0) 0)))

(defhook nnfs-invalidate-cache "_ZN2nn2fs15InvalidateCacheENS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((h :u64))
  (if (nnfs-native-file-p h) 0 (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook nnfs-mount-rom-on-file "_ZN2nn2fs14MountRomOnFileEPKcNS0_10FileHandleEPvm"
  :family nn-fs :ret :u32 :args ((name :addr) (h :u64) (cache :addr) (cache-size :u64))
  (declare (ignore h))
  (nnfs-mount-rom-impl name cache cache-size 1))

(defhook nnfs-query-mount-rom-on-file-cache-size "_ZN2nn2fs28QueryMountRomOnFileCacheSizeEPmNS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((size :addr) (h :u64))
  (declare (ignore h))
  (cond ((= size 0) +rc-nnfs-null-argument+)
        ((= (nnfs-rom-ensure) 0) rc-fs-target-not-found)
        (t (ww64 size (nnfs-rom-cache-bytes)) 0)))

(defhook nnfs-query-unprepared-range "_ZN2nn2fs20QueryUnpreparedRangeEPNS0_5RangeENS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((range :addr) (h :u64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= range 0) +rc-nnfs-null-argument+)
        (t (ww64 range 0) (ww64 (+ range 8) 0) 0)))

(defhook nnfs-query-unprepared-range-detail "_ZN2nn2fs26QueryUnpreparedRangeDetailEPNS0_19UnpreparedRangeInfoENS0_10FileHandleE"
  :family nn-fs :ret :u32 :args ((info :addr) (h :u64))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= info 0) +rc-nnfs-null-argument+)
        (t (dotimes (i 24) (ww8 (+ info i) 0)) 0)))

(defhook nnfs-query-lazy-load-completion-rate "_ZN2nn2fs27QueryLazyLoadCompletionRateEPiNS0_10FileHandleEi"
  :family nn-fs :ret :u32 :args ((rate :addr) (h :u64) (unknown :i32))
  (declare (ignore unknown))
  (cond ((not (nnfs-native-file-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= rate 0) +rc-nnfs-null-argument+)
        (t (ww32 rate 100) 0)))

(defhook nnfs-ready-lazy-load-file "_ZN2nn2fs33ReadyLazyLoadFileForciblyForDebugENS0_10FileHandleEll"
  :family nn-fs :ret :u32 :args ((h :u64) (offset :i64) (size :i64))
  (declare (ignore offset size))
  (if (nnfs-native-file-p h) 0 (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook nnfs-open-directory "_ZN2nn2fs13OpenDirectoryEPNS0_15DirectoryHandleEPKci"
  :family nn-fs :ret :u32 :args ((handle :addr) (path :addr) (mode :i32))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= handle 0) +rc-nnfs-null-argument+)
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-fss+)
           (let ((res (fs-dir-open (aref *nnfs-mnt-fss* m) (wrap 32 mode))))
             (declare (type (unsigned-byte 32) res))
             (when (= res 0)
               (setf (aref *nnfs-hd-mnt* *fs-out*) (wrap 8 m))
               (ww64 handle (logior +nnfs-tag-dir+ *fs-out*)))
             res))
          (t ; RomFS
           (let ((umode (wrap 32 mode)))
             (declare (type (unsigned-byte 32) umode))
             (if (or (= (logand umode 3) 0) (/= (logand umode (lognot #x80000003)) 0))
                 +rc-nnfs-bad-dir-mode+
                 (multiple-value-bind (kind node foff fsize) (nnfs-rom-lookup m 0)
                   (declare (type (unsigned-byte 32) kind node) (type (unsigned-byte 64) foff fsize)
                            (ignore foff fsize))
                   (if (/= kind 1)
                       rc-fs-path-not-found
                       (let ((rd (dotimes (i +nnfs-rom-dirs+ +nnfs-rom-dirs+)
                                   (when (= (aref *nnfs-rd-used* i) 0) (return i)))))
                         (declare (type (unsigned-byte 32) rd))
                         (if (= rd +nnfs-rom-dirs+)
                             rc-out-of-handles
                             (let ((ea (nnfs-rom-dir-addr m node))
                                   (flat (nnfs-rom-flat-p m)))
                               (declare (type (unsigned-byte 64) ea) (type (unsigned-byte 8) flat))
                               (if (= ea 0)
                                   rc-fs-path-not-found
                                   (progn
                                     (setf (aref *nnfs-rd-used* rd) 1
                                           (aref *nnfs-rd-mnt* rd) (wrap 8 m)
                                           (aref *nnfs-rd-node* rd) node
                                           (aref *nnfs-rd-mode* rd) umode
                                           (aref *nnfs-rd-cur-dir* rd) (nnfs-rom-u32 flat (+ ea 8))
                                           (aref *nnfs-rd-cur-file* rd) (nnfs-rom-u32 flat (+ ea 12)))
                                     (ww64 handle (logior +nnfs-tag-romdir+ rd))
                                     0)))))))))))))

(defhook nnfs-read-directory "_ZN2nn2fs13ReadDirectoryEPlPNS0_14DirectoryEntryENS0_15DirectoryHandleEl"
  :family nn-fs :ret :u32 :args ((count :addr) (entries :addr) (h :u64) (max :i64))
  (cond ((not (nnfs-native-dir-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((< max 0) +rc-nnfs-negative-count+)
        ((or (= count 0) (and (> max 0) (= entries 0))) +rc-nnfs-null-argument+)
        ((= (nnfs-handle-tag h) +nnfs-tag-dir+)
         (ww64 count (dir-read (nnfs-handle-slot h) entries (wrap 64 max))) 0)
        (t
         (ww64 count (nnfs-rom-dir-step (nnfs-handle-slot h) 1 entries (wrap 64 max))) 0)))

(defhook nnfs-get-directory-entry-count "_ZN2nn2fs22GetDirectoryEntryCountEPlNS0_15DirectoryHandleE"
  :family nn-fs :ret :u32 :args ((count :addr) (h :u64))
  (cond ((not (nnfs-native-dir-p h)) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((= count 0) +rc-nnfs-null-argument+)
        ((= (nnfs-handle-tag h) +nnfs-tag-dir+)
         (ww64 count (dir-count (nnfs-handle-slot h))) 0)
        (t
         (let* ((d (nnfs-handle-slot h))
                (m (aref *nnfs-rd-mnt* d))
                (node (aref *nnfs-rd-node* d))
                (sd (aref *nnfs-rd-cur-dir* d))
                (sf (aref *nnfs-rd-cur-file* d))
                (ea (nnfs-rom-dir-addr m node))
                (flat (nnfs-rom-flat-p m)))
           (declare (type (unsigned-byte 32) d m node sd sf) (type (unsigned-byte 64) ea)
                    (type (unsigned-byte 8) flat))
           (when (/= ea 0)
             (setf (aref *nnfs-rd-cur-dir* d) (nnfs-rom-u32 flat (+ ea 8))
                   (aref *nnfs-rd-cur-file* d) (nnfs-rom-u32 flat (+ ea 12)))
             (ww64 count (nnfs-rom-dir-step d 0 0 0))
             (setf (aref *nnfs-rd-cur-dir* d) sd
                   (aref *nnfs-rd-cur-file* d) sf))
           0))))

(defhook nnfs-close-directory "_ZN2nn2fs14CloseDirectoryENS0_15DirectoryHandleE"
  :family nn-fs :ret :void :args ((h :u64))
  (if (not (nnfs-native-dir-p h))
      (when (> *hook-depth* 0) (hook-original cpu))
      (let ((tag (nnfs-handle-tag h)) (s (nnfs-handle-slot h)))
        (declare (type (unsigned-byte 64) tag) (type (unsigned-byte 32) s))
        (if (= tag +nnfs-tag-dir+)
            (progn (dir-close s) (setf (aref *nnfs-hd-mnt* s) #xFF))
            (setf (aref *nnfs-rd-used* s) 0 (aref *nnfs-rd-mnt* s) #xFF))))
  nil)

(defhook nnfs-get-entry-type "_ZN2nn2fs12GetEntryTypeEPNS0_18DirectoryEntryTypeEPKc"
  :family nn-fs :ret :u32 :args ((type :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= type 0) +rc-nnfs-null-argument+)
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-fss+)
           (let ((res (fs-entry-type (aref *nnfs-mnt-fss* m))))
             (declare (type (unsigned-byte 32) res))
             (when (= res 0) (ww32 type (wrap 32 *fs-out*)))
             res))
          (t
           (multiple-value-bind (kind node foff fsize) (nnfs-rom-lookup m 0)
             (declare (type (unsigned-byte 32) kind node) (type (unsigned-byte 64) foff fsize)
                      (ignore node foff fsize))
             (cond ((= kind 1) (ww32 type 0) 0)
                   ((= kind 2) (ww32 type 1) 0)
                   (t rc-fs-path-not-found)))))))

(defun nnfs-create-impl (path dir size)
  (declare (type (unsigned-byte 64) path size) (type (unsigned-byte 32) dir))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) (values 0 r))
          ((= m +nnfs-mounts+) (values 1 0))
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-rom+) (values 0 +rc-nnfs-read-only+))
          ((= (aref *nnfs-mnt-ro* m) 1) (values 0 rc-fs-write-unpermitted))
          (t (values 0 (fs-create (aref *nnfs-mnt-fss* m) dir size))))))

(defhook nnfs-create-file "_ZN2nn2fs10CreateFileEPKcl"
  :family nn-fs :ret :u32 :args ((path :addr) (size :i64))
  (if (< size 0)
      +rc-nnfs-negative-size+
      (multiple-value-bind (fb r) (nnfs-create-impl path 0 (wrap 64 size))
        (declare (type (unsigned-byte 32) fb r))
        (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
        r)))

(defhook nnfs-create-file-option "_ZN2nn2fs10CreateFileEPKcli"
  :family nn-fs :ret :u32 :args ((path :addr) (size :i64) (option :i32))
  (declare (ignore option))
  (if (< size 0)
      +rc-nnfs-negative-size+
      (multiple-value-bind (fb r) (nnfs-create-impl path 0 (wrap 64 size))
        (declare (type (unsigned-byte 32) fb r))
        (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
        r)))

(defhook nnfs-create-directory "_ZN2nn2fs15CreateDirectoryEPKc"
  :family nn-fs :ret :u32 :args ((path :addr))
  (multiple-value-bind (fb r) (nnfs-create-impl path 1 0)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defun nnfs-remove-impl (path how)
  (declare (type (unsigned-byte 64) path) (type (unsigned-byte 32) how))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) (values 0 r))
          ((= m +nnfs-mounts+) (values 1 0))
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-rom+) (values 0 +rc-nnfs-read-only+))
          ((= (aref *nnfs-mnt-ro* m) 1) (values 0 rc-fs-write-unpermitted))
          (t (values 0 (fs-remove (aref *nnfs-mnt-fss* m) how))))))

(defhook nnfs-delete-file "_ZN2nn2fs10DeleteFileEPKc"
  :family nn-fs :ret :u32 :args ((path :addr))
  (multiple-value-bind (fb r) (nnfs-remove-impl path 0)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-delete-directory "_ZN2nn2fs15DeleteDirectoryEPKc"
  :family nn-fs :ret :u32 :args ((path :addr))
  (multiple-value-bind (fb r) (nnfs-remove-impl path 1)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-delete-directory-recursively "_ZN2nn2fs26DeleteDirectoryRecursivelyEPKc"
  :family nn-fs :ret :u32 :args ((path :addr))
  (multiple-value-bind (fb r) (nnfs-remove-impl path 2)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-clean-directory-recursively "_ZN2nn2fs25CleanDirectoryRecursivelyEPKc"
  :family nn-fs :ret :u32 :args ((path :addr))
  (multiple-value-bind (fb r) (nnfs-remove-impl path 3)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defun nnfs-rename-impl (from to dir)
  (declare (type (unsigned-byte 64) from to) (type (unsigned-byte 32) dir))
  (multiple-value-bind (m1 r1) (nnfs-resolve-path 0 from)
    (declare (type (unsigned-byte 32) m1 r1))
    (multiple-value-bind (m2 r2) (nnfs-resolve-path 1 to)
      (declare (type (unsigned-byte 32) m2 r2))
      (cond ((and (/= r1 0) (/= m1 +nnfs-mounts+)) (values 0 r1))
            ((and (/= r2 0) (/= m2 +nnfs-mounts+)) (values 0 r2))
            ((and (= m1 +nnfs-mounts+) (= m2 +nnfs-mounts+)) (values 1 0))
            ((/= m1 m2) (values 0 +rc-nnfs-different-mounts+))
            ((= (aref *nnfs-mnt-kind* m1) +nnfs-kind-rom+) (values 0 +rc-nnfs-read-only+))
            ((= (aref *nnfs-mnt-ro* m1) 1) (values 0 rc-fs-write-unpermitted))
            (t (values 0 (fs-rename (aref *nnfs-mnt-fss* m1) dir)))))))

(defhook nnfs-rename-file "_ZN2nn2fs10RenameFileEPKcS2_"
  :family nn-fs :ret :u32 :args ((from :addr) (to :addr))
  (multiple-value-bind (fb r) (nnfs-rename-impl from to 0)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-rename-directory "_ZN2nn2fs15RenameDirectoryEPKcS2_"
  :family nn-fs :ret :u32 :args ((from :addr) (to :addr))
  (multiple-value-bind (fb r) (nnfs-rename-impl from to 1)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-get-free-space-size "_ZN2nn2fs16GetFreeSpaceSizeEPlPKc"
  :family nn-fs :ret :u32 :args ((size :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= size 0) +rc-nnfs-null-argument+)
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-rom+) (ww64 size 0) 0)
          (t (ww64 size fs-free-space) 0))))

(defhook nnfs-get-total-space-size "_ZN2nn2fs17GetTotalSpaceSizeEPlPKc"
  :family nn-fs :ret :u32 :args ((size :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= size 0) +rc-nnfs-null-argument+)
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-rom+)
           (ww64 size (if (/= (nnfs-mnt-sd-of m) 0) (aref *nnfs-mnt-img-sz* m) *romfs-size*)) 0)
          (t (ww64 size fs-total-space) 0))))

(defun nnfs-time-stamp-impl (stamp path raw)
  (declare (type (unsigned-byte 64) stamp path) (type (unsigned-byte 8) raw))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) (values 0 r))
          ((= m +nnfs-mounts+) (values 1 0))
          ((= stamp 0) (values 0 +rc-nnfs-null-argument+))
          ((= (aref *nnfs-mnt-kind* m) +nnfs-kind-rom+) (values 0 +rc-nnfs-not-implemented+))
          (t
           (let ((res (fs-time-stamp (aref *nnfs-mnt-fss* m))))
             (declare (type (unsigned-byte 32) res))
             (when (= res 0)
               (ww64 stamp *fs-out*)
               (ww64 (+ stamp 8) *fs-out*)
               (ww64 (+ stamp 16) *fs-out*)
               (ww8 (+ stamp 24) 1)
               (when (/= raw 0) (dotimes (i 7) (ww8 (+ stamp 25 i) 0))))
             (values 0 res))))))

(defhook nnfs-get-file-time-stamp "_ZN2nn2fs24GetFileTimeStampForDebugEPNS0_13FileTimeStampEPKc"
  :family nn-fs :ret :u32 :args ((stamp :addr) (path :addr))
  (multiple-value-bind (fb r) (nnfs-time-stamp-impl stamp path 0)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-get-file-time-stamp-raw "_ZN2nn2fs27GetFileTimeStampRawForDebugEPNS0_16FileTimeStampRawEPKc"
  :family nn-fs :ret :u32 :args ((stamp :addr) (path :addr))
  (multiple-value-bind (fb r) (nnfs-time-stamp-impl stamp path 1)
    (declare (type (unsigned-byte 32) fb r))
    (when (= fb 1) (when (> *hook-depth* 0) (hook-original cpu)))
    r))

(defhook nnfs-enable-individual-file-data-cache "_ZN2nn2fs29EnableIndividualFileDataCacheEPKcPvm"
  :family nn-fs :ret :u32 :args ((path :addr) (buffer :addr) (size :u64))
  (declare (ignore size))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r))
    (cond ((and (/= r 0) (/= m +nnfs-mounts+)) r)
          ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= buffer 0) +rc-nnfs-null-argument+)
          (t 0))))

(defhook nnfs-disable-individual-file-data-cache "_ZN2nn2fs30DisableIndividualFileDataCacheEPKc"
  :family nn-fs :ret :void :args ((path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r) (ignore r))
    (when (= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu))))
  nil)

(defhook nnfs-is-path-mounted "_ZN2nn2fs13IsPathMountedEPKc"
  :family nn-fs :ret :bool :args ((path :addr))
  (if (= path 0)
      0
      (let ((colon 0) (found 0))
        (declare (type (unsigned-byte 32) colon) (type (unsigned-byte 8) found))
        (loop while (and (< colon +nnfs-mount-len+) (= found 0)) do
          (let ((c (wr8 (+ path colon))))
            (declare (type (unsigned-byte 8) c))
            (cond ((= c 0) (return))
                  ((= c 58) (setq found 1))
                  (t (setq colon (+ colon 1))))))
        (let ((m (if (and (= found 1) (> colon 0))
                     (dotimes (i +nnfs-mounts+ +nnfs-mounts+)
                       (when (nnfs-mount-match-p i path colon) (return i)))
                     +nnfs-mounts+)))
          (declare (type (unsigned-byte 32) m))
          (if (/= m +nnfs-mounts+)
              1
              (progn (when (> *hook-depth* 0) (hook-original cpu)) 0))))))

(defhook nnfs-get-path-length-max "_ZN2nn2fs16GetPathLengthMaxEPmPKc"
  :family nn-fs :ret :u32 :args ((out :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r) (ignore r))
    (cond ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= out 0) +rc-nnfs-null-argument+)
          (t (ww64 out +nnfs-path-max+) 0))))

(defhook nnfs-get-entry-name-length-max "_ZN2nn2fs21GetEntryNameLengthMaxEPmPKc"
  :family nn-fs :ret :u32 :args ((out :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r) (ignore r))
    (cond ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= out 0) +rc-nnfs-null-argument+)
          (t (ww64 out +nnfs-path-max+) 0))))

(defhook nnfs-get-utf16-path-length-max "_ZN2nn2fs21GetUtf16PathLengthMaxEPbPmPKc"
  :family nn-fs :ret :u32 :args ((has :addr) (out :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r) (ignore r))
    (cond ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((or (= has 0) (= out 0)) +rc-nnfs-null-argument+)
          (t (ww8 has 0) (ww64 out 0) 0))))

(defhook nnfs-get-utf16-entry-name-length-max "_ZN2nn2fs26GetUtf16EntryNameLengthMaxEPbPmPKc"
  :family nn-fs :ret :u32 :args ((has :addr) (out :addr) (path :addr))
  (multiple-value-bind (m r) (nnfs-resolve-path 0 path)
    (declare (type (unsigned-byte 32) m r) (ignore r))
    (cond ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((or (= has 0) (= out 0)) +rc-nnfs-null-argument+)
          (t (ww8 has 0) (ww64 out 0) 0))))

(defhook nnfs-commit "_ZN2nn2fs6CommitEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (let ((m (nnfs-find-mount name)))
    (declare (type (unsigned-byte 32) m))
    (if (= m +nnfs-mounts+)
        (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
        (nnfs-commit-mount m))))

(defhook nnfs-commit-option "_ZN2nn2fs6CommitEPKcRKNS0_12CommitOptionE"
  :family nn-fs :ret :u32 :args ((name :addr) (option :addr))
  (declare (ignore option))
  (let ((m (nnfs-find-mount name)))
    (declare (type (unsigned-byte 32) m))
    (if (= m +nnfs-mounts+)
        (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
        (nnfs-commit-mount m))))

(defhook nnfs-commit-names "_ZN2nn2fs6CommitEPKPKci"
  :family nn-fs :ret :u32 :args ((names :addr) (count :i32))
  (cond ((< count 0) +rc-nnfs-negative-count+)
        ((> count 10) +rc-nnfs-commit-name-count+)
        ((and (> count 0) (= names 0)) +rc-nnfs-null-argument+)
        (t
         (let ((all-native 1))
           (declare (type (unsigned-byte 8) all-native))
           (dotimes (i count)
             (when (= (nnfs-find-mount (wr64 (+ names (* 8 i)))) +nnfs-mounts+)
               (setq all-native 0)))
           (if (= all-native 0)
               (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
               (let ((r 0))
                 (declare (type (unsigned-byte 32) r))
                 (dotimes (i count)
                   (when (= r 0)
                     (setq r (nnfs-commit-mount (nnfs-find-mount (wr64 (+ names (* 8 i))))))))
                 r))))))

(defhook nnfs-commit-save-data "_ZN2nn2fs14CommitSaveDataEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (let ((m (nnfs-find-mount name)))
    (declare (type (unsigned-byte 32) m))
    (if (= m +nnfs-mounts+)
        (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)
        (nnfs-commit-mount m))))

(defhook nnfs-mount-add-on-content "_ZN2nn2fs17MountAddOnContentEPKciPvm"
  :family nn-fs :ret :u32 :args ((name :addr) (index :i32) (cache :addr) (cache-size :u64))
  (declare (ignore name index cache cache-size))
  rc-fs-target-not-found)

(defhook nnfs-query-mount-add-on-content-cache-size "_ZN2nn2fs31QueryMountAddOnContentCacheSizeEPmi"
  :family nn-fs :ret :u32 :args ((size :addr) (index :i32))
  (declare (ignore index))
  (if (= size 0) +rc-nnfs-null-argument+ rc-fs-target-not-found))

(defhook nnfs-mount-system-data "_ZN2nn2fs15MountSystemDataEPKcNS_3ncm12SystemDataIdEPvm"
  :family nn-fs :ret :u32 :args ((name :addr) (id :u64) (cache :addr) (cache-size :u64))
  (let ((rc (nnfs-check-mount-name name 0)))
    (declare (type (unsigned-byte 32) rc))
    (cond ((/= rc 0) rc)
          ((and (= cache 0) (> cache-size 0)) +rc-nnfs-null-argument+)
          ((/= (nnfs-find-mount name) +nnfs-mounts+) +rc-nnfs-mount-exists+)
          (t
           (let ((sd (sysdata-open id)))
             (declare (type (unsigned-byte 32) sd))
             (if (= sd 0)
                 rc-fs-target-not-found
                 (multiple-value-bind (ok dho dhs dmo dms fho fhs fmo fms doff img-sz) (nnfs-sd-parse-hdr sd)
                   (declare (type (unsigned-byte 8) ok)
                            (type (unsigned-byte 64) dho dhs dmo dms fho fhs fmo fms doff img-sz))
                   (if (= ok 0)
                       rc-fs-target-not-found
                       (let ((need (logand (+ (max (+ dhs dms fhs fms) #x100) 7) (lognot 7))))
                         (declare (type (unsigned-byte 64) need))
                         (if (and (/= cache 0) (< cache-size need))
                             +rc-nnfs-cache-too-small+
                             (let ((slot (nnfs-alloc-mount name (nnfs-mount-len name) +nnfs-kind-rom+ fs-none 1 0)))
                               (declare (type (unsigned-byte 32) slot))
                               (if (= slot +nnfs-mounts+)
                                   rc-out-of-handles
                                   (progn
                                     (setf (aref *nnfs-mnt-sd* slot) sd
                                           (aref *nnfs-mnt-dhash-off* slot) dho
                                           (aref *nnfs-mnt-dhash-sz* slot) dhs
                                           (aref *nnfs-mnt-dmeta-off* slot) dmo
                                           (aref *nnfs-mnt-dmeta-sz* slot) dms
                                           (aref *nnfs-mnt-fhash-off* slot) fho
                                           (aref *nnfs-mnt-fhash-sz* slot) fhs
                                           (aref *nnfs-mnt-fmeta-off* slot) fmo
                                           (aref *nnfs-mnt-fmeta-sz* slot) fms
                                           (aref *nnfs-mnt-data-off* slot) doff
                                           (aref *nnfs-mnt-img-sz* slot) img-sz)
                                     (when (and (/= cache 0) (>= cache-size need))
                                       (let* ((a-dhash cache)
                                              (a-dmeta (+ a-dhash dhs))
                                              (a-fhash (+ a-dmeta dms))
                                              (a-fmeta (+ a-fhash fhs)))
                                         (declare (type (unsigned-byte 64) a-dhash a-dmeta a-fhash a-fmeta))
                                         (when (and (or (= dhs 0) (= (sysdata-read sd dho a-dhash dhs) 0))
                                                    (or (= dms 0) (= (sysdata-read sd dmo a-dmeta dms) 0))
                                                    (or (= fhs 0) (= (sysdata-read sd fho a-fhash fhs) 0))
                                                    (or (= fms 0) (= (sysdata-read sd fmo a-fmeta fms) 0)))
                                           (setf (aref *nnfs-mnt-cache-ok* slot) 1
                                                 (aref *nnfs-mnt-dhash* slot) a-dhash
                                                 (aref *nnfs-mnt-dmeta* slot) a-dmeta
                                                 (aref *nnfs-mnt-fhash* slot) a-fhash
                                                 (aref *nnfs-mnt-fmeta* slot) a-fmeta))))
                                     0)))))))))))))

(defhook nnfs-query-mount-system-data-cache-size "_ZN2nn2fs29QueryMountSystemDataCacheSizeEPmNS_3ncm12SystemDataIdE"
  :family nn-fs :ret :u32 :args ((size :addr) (id :u64))
  (if (= size 0)
      +rc-nnfs-null-argument+
      (let ((sd (sysdata-open id)))
        (declare (type (unsigned-byte 32) sd))
        (if (= sd 0)
            rc-fs-target-not-found
            (multiple-value-bind (ok dho dhs dmo dms fho fhs fmo fms doff img-sz) (nnfs-sd-parse-hdr sd)
              (declare (type (unsigned-byte 8) ok)
                       (type (unsigned-byte 64) dho dhs dmo dms fho fhs fmo fms doff img-sz)
                       (ignore dho dmo fho fmo doff img-sz))
              (if (= ok 0)
                  rc-fs-target-not-found
                  (progn
                    (ww64 size (logand (+ (max (+ dhs dms fhs fms) #x100) 7) (lognot 7)))
                    0)))))))

(defhook nnfs-ensure-save-data "_ZN2nn2fs14EnsureSaveDataERKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((uid :addr))
  (if (= uid 0)
      +rc-nnfs-null-argument+
      (let ((s (fss-open-save +nnfs-save-account+ (nnfs-uid-to-attr uid 0))))
        (declare (type (unsigned-byte 32) s))
        (if (= s fs-none)
            rc-out-of-handles
            (progn (fss-close s) 0)))))

(defhook nnfs-extend-save-data "_ZN2nn2fs14ExtendSaveDataERKNS_7account3UidEll"
  :family nn-fs :ret :u32 :args ((uid :addr) (size :i64) (journal-size :i64))
  (declare (ignore size journal-size))
  (if (= uid 0) +rc-nnfs-null-argument+ 0))

(defhook nnfs-get-save-data-size "_ZN2nn2fs15GetSaveDataSizeEPlS1_RKNS_7account3UidE"
  :family nn-fs :ret :u32 :args ((size :addr) (journal-size :addr) (uid :addr))
  (cond ((or (= size 0) (= journal-size 0) (= uid 0)) +rc-nnfs-negative-count+)
        (t (ww64 size #x400000) (ww64 journal-size #x100000) 0)))

(defhook nnfs-get-save-data-restore-flag "_ZN2nn2fs22GetSaveDataRestoreFlagEPbPKc"
  :family nn-fs :ret :u32 :args ((out :addr) (name :addr))
  (let ((m (nnfs-find-mount name)))
    (declare (type (unsigned-byte 32) m))
    (cond ((= m +nnfs-mounts+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
          ((= out 0) +rc-nnfs-null-argument+)
          ((/= (aref *nnfs-mnt-save-type* m) +nnfs-save-device+) +rc-nnfs-precondition+)
          (t (ww8 out 0) 0))))

(defhook nnfs-create-cache-storage "_ZN2nn2fs18CreateCacheStorageEill"
  :family nn-fs :ret :u32 :args ((index :i32) (size :i64) (journal-size :i64))
  (declare (ignore size journal-size))
  (if (< index 0)
      +rc-nnfs-negative-count+
      (let ((s (fss-open-save +nnfs-save-cache+ (nnfs-cache-attr (wrap 16 index)))))
        (declare (type (unsigned-byte 32) s))
        (if (= s fs-none)
            rc-out-of-handles
            (progn (fss-close s) 0)))))

(defhook nnfs-delete-cache-storage "_ZN2nn2fs18DeleteCacheStorageEi"
  :family nn-fs :ret :u32 :args ((index :i32))
  (if (< index 0)
      +rc-nnfs-negative-count+
      (fss-delete-save +nnfs-save-cache+ 0 (wrap 16 index))))

(defhook nnfs-get-cache-storage-size "_ZN2nn2fs19GetCacheStorageSizeEPlS1_i"
  :family nn-fs :ret :u32 :args ((size :addr) (journal-size :addr) (index :i32))
  (cond ((< index 0) +rc-nnfs-negative-count+)
        ((or (= size 0) (= journal-size 0)) +rc-nnfs-null-argument+)
        (t (let ((idx (wrap 16 index)))
             (declare (type (unsigned-byte 16) idx))
             (ww64 size (fss-save-size +nnfs-save-cache+ 0 idx 0))
             (ww64 journal-size (fss-save-size +nnfs-save-cache+ 0 idx 1))
             0))))

(defhook nnfs-open-cache-storage-list "_ZN2nn2fs20OpenCacheStorageListEPNS0_22CacheStorageListHandleE"
  :family nn-fs :ret :u32 :args ((handle :addr))
  (if (= handle 0) +rc-nnfs-null-argument+ (progn (ww64 handle +nnfs-cache-list-handle+) 0)))

(defhook nnfs-read-cache-storage-list "_ZN2nn2fs20ReadCacheStorageListEPiPNS0_16CacheStorageInfoENS0_22CacheStorageListHandleEi"
  :family nn-fs :ret :u32 :args ((count :addr) (infos :addr) (h :u64) (max :i32))
  (cond ((/= h +nnfs-cache-list-handle+) (when (> *hook-depth* 0) (hook-original cpu)) 0)
        ((< max 0) +rc-nnfs-negative-count+)
        ((or (= count 0) (= infos 0)) +rc-nnfs-null-argument+)
        (t (ww32 count 0) 0)))

(defhook nnfs-close-cache-storage-list "_ZN2nn2fs21CloseCacheStorageListENS0_22CacheStorageListHandleE"
  :family nn-fs :ret :void :args ((h :u64))
  (when (/= h +nnfs-cache-list-handle+) (when (> *hook-depth* 0) (hook-original cpu)))
  nil)

(defhook nnfs-is-enabled-access-log "_ZN2nn2fs6detail18IsEnabledAccessLogEv"
  :family nn-fs :ret :bool :args () 0)

(defhook nnfs-is-enabled-access-log-mask "_ZN2nn2fs6detail18IsEnabledAccessLogEj"
  :family nn-fs :ret :bool :args ((mask :u32))
  (declare (ignore mask))
  0)

(defhook nnfs-is-sd-card-inserted "_ZN2nn2fs16IsSdCardInsertedEv"
  :family nn-fs :ret :bool :args () 1)

(defhook nnfs-mount-sd-card "_ZN2nn2fs11MountSdCardEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-sd-impl name))

(defhook nnfs-mount-sd-card-for-debug "_ZN2nn2fs19MountSdCardForDebugEPKc"
  :family nn-fs :ret :u32 :args ((name :addr))
  (nnfs-mount-sd-impl name))

(defhook nnfs-mount-host-root "_ZN2nn2fs13MountHostRootEv"
  :family nn-fs :ret :u32 :args ()
  rc-fs-unsupported-operation)

(defhook nnfs-mount-host-root-option "_ZN2nn2fs13MountHostRootERKNS0_15MountHostOptionE"
  :family nn-fs :ret :u32 :args ((option :addr))
  (declare (ignore option))
  rc-fs-unsupported-operation)

(defhook nnfs-mount-host "_ZN2nn2fs9MountHostEPKcS2_"
  :family nn-fs :ret :u32 :args ((name :addr) (path :addr))
  (declare (ignore name path))
  rc-fs-unsupported-operation)

(defhook nnfs-mount-host-option "_ZN2nn2fs9MountHostEPKcS2_RKNS0_15MountHostOptionE"
  :family nn-fs :ret :u32 :args ((name :addr) (path :addr) (option :addr))
  (declare (ignore name path option))
  rc-fs-unsupported-operation)

(defhook nnfs-mount-host-for-system "_ZN2nn2fs18MountHostForSystemEPKcS2_"
  :family nn-fs :ret :u32 :args ((name :addr) (path :addr))
  (declare (ignore name path))
  rc-fs-unsupported-operation)
