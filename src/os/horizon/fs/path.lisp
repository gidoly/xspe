;;;; path.lisp - the file system's results, and a guest's path read and normalized as the file system server does.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; From ScarletNX's src/nx/hle/filesystem/fs.c ([SCARLETNX], read_path)
;;;; and src/common/filesystem/tree.c (parse_path, valid_name), at the
;;;; commit before its fsp-srv went (3e55ae45).
;;;;
;;;;   * A path comes in an X buffer of at most 0x301 bytes
;;;;     (nn::fssrv::sf::Path). No buffer or an empty one:
;;;;     DirectoryUnobtainable. No NUL in its first 0x301 bytes:
;;;;     TooLongPath.
;;;;   * It is relative to the file system's root, with or without a leading
;;;;     separator: "/" and "\" separate, "." is skipped, ".." takes the
;;;;     name before it away. A ".." above the root, or a name with a ":", is
;;;;     DirectoryUnobtainable.
;;;;   * The normalized path is the names joined with "/", "" for the root,
;;;;     in one of two slots (*FS-NORM*, PATH-MAX bytes each: a rename has
;;;;     two paths).
;;;;
;;;; Not checked yet: that the buffer's pages are mapped and readable (the
;;;; kit has no memory map yet).

(in-package :os.horizon.fs)

;; the results: Switchbrew "Error codes" ([SWITCHBREW]), module 2 (fs), description << 9 | 2, by the names of
;; ScarletNX's result_codes.inc
(defconstant rc-fs-path-not-found #x202)                                  ; 2-1 PathNotFound
(defconstant rc-fs-path-already-exists #x402)                             ; 2-2 PathAlreadyExists
(defconstant rc-fs-directory-not-empty #x1002)                            ; 2-8 DirectoryNotEmpty
(defconstant rc-fs-usable-space-not-enough #x3C02)                        ; 2-30 UsableSpaceNotEnough
(defconstant rc-fs-partition-not-found #x7D202)                           ; 2-1001 PartitionNotFound
(defconstant rc-fs-target-not-found #x7D402)                              ; 2-1002 TargetNotFound
(defconstant rc-fs-out-of-range #x177A02)                                 ; 2-3005 OutOfRange
(defconstant rc-fs-too-long-path #x2EE602)                                ; 2-6003 TooLongPath
(defconstant rc-fs-directory-unobtainable #x2EEC02)                       ; 2-6006 DirectoryUnobtainable
(defconstant rc-fs-directory-undeletable #x2F1E02)                        ; 2-6031 DirectoryUndeletable
(defconstant rc-fs-directory-unrenamable #x2F2002)                        ; 2-6032 DirectoryUnrenamable
(defconstant rc-fs-invalid-offset #x2F5A02)                               ; 2-6061 InvalidOffset
(defconstant rc-fs-invalid-size #x2F5C02)                                 ; 2-6062 InvalidSize
(defconstant rc-fs-invalid-mode-for-file-open #x2F7002)                   ; 2-6072 InvalidModeForFileOpen
(defconstant rc-fs-file-extension-without-open-mode-allow-append #x307202) ; 2-6201
(defconstant rc-fs-read-unpermitted #x307402)                             ; 2-6202 ReadUnpermitted
(defconstant rc-fs-write-unpermitted #x307602)                            ; 2-6203 WriteUnpermitted
(defconstant rc-fs-unsupported-operation #x313802)                        ; 2-6300 UnsupportedOperation
(defconstant rc-fs-write-mode-file-not-closed #x327202)                   ; 2-6457 WriteModeFileNotClosed

(defconstant path-max #x301)       ; nn::fssrv::sf::Path: 0x300 bytes and a NUL

(declaim (type (simple-array u8 (1538)) *fs-norm*) (type (simple-array u32 (2)) *fs-norm-len*))
(defparameter *fs-norm* (make-array 1538 :element-type 'u8 :initial-element 0))
(defparameter *fs-norm-len* (make-array 2 :element-type 'u32 :initial-element 0))

(defun fs-path-read (slot a size)
  "the guest's path in the SIZE bytes at A (the wide space) normalized into
   slot SLOT -> 0, or the result that refuses it"
  (declare (type u32 slot) (type u64 a size))
  (let ((n 0) (lim (min size path-max)) (base (* slot path-max)) (used 0) (i 0) (r 0))
    (declare (type u64 n lim i used) (type u32 base r))
    (setf (aref *fs-norm-len* slot) 0)
    (if (or (= a 0) (= size 0))
        rc-fs-directory-unobtainable
        (progn
          (loop while (and (< n lim) (/= (wr8 (+ a n)) 0)) do (setq n (+ n 1)))
          (if (= n lim)
              rc-fs-too-long-path
              (progn
                (loop while (and (< i n) (= r 0)) do
                  (loop while (and (< i n) (path-sep-p (wr8 (+ a i)))) do (setq i (+ i 1)))
                  (when (< i n)
                    (let ((e i) (colon 0))
                      (declare (type u64 e) (type u32 colon))
                      (loop while (and (< e n) (not (path-sep-p (wr8 (+ a e))))) do
                        (when (= (wr8 (+ a e)) 58) (setq colon 1))
                        (setq e (+ e 1)))
                      (let ((len (- e i)))
                        (declare (type u64 len))
                        (unless (and (= len 1) (= (wr8 (+ a i)) 46))                      ; "."
                          (if (and (= len 2) (= (wr8 (+ a i)) 46) (= (wr8 (+ a i 1)) 46))    ; ".."
                              (if (= used 0)
                                  (setq r rc-fs-directory-unobtainable)
                                  (progn
                                    (loop while (and (> used 0) (/= (aref *fs-norm* (+ base (- used 1))) 47))
                                          do (setq used (- used 1)))
                                    (when (> used 0) (setq used (- used 1)))))
                              (if (= colon 1)
                                  (setq r rc-fs-directory-unobtainable)
                                  (progn
                                    (when (> used 0)
                                      (setf (aref *fs-norm* (+ base used)) 47)
                                      (setq used (+ used 1)))
                                    (dotimes (k len) (setf (aref *fs-norm* (+ base used k)) (wr8 (+ a i k))))
                                    (setq used (+ used len)))))))
                      (setq i e))))
                (setf (aref *fs-norm-len* slot) (wrap 32 used))
                r))))))
