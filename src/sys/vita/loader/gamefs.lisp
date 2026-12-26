;;;; gamefs.lisp - where the game's files are read: a host folder, or the platform's file system (an installed VPK).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The game's folders (boot.lisp's +GAME-APP+ and +GAME-PATCH+) are host
;;;; paths read with lib's host-file functions when the game is a folder on
;;;; the host, and paths of the platform's file system (the host-fs functions
;;;; below --fs-root, as hle/io.lisp's ux0: is) when it is a VPK installed
;;;; into ux0:app/<title ID> (vpk.lisp): *GAME-FS* 1. The loader and app0:
;;;; read the game through GAME-OPEN and the rest, whichever it is.

(in-package :sys.vita)

;; the platform's guest file system (unix: below --fs-root; the PS3's src/sys/ps3/lv2/hosts.lisp
;; declares them with their reference implementations, declared again here)
(defhost host-fs-open ((path u32) (len u32) (flags u32)) s32 -1)
(defhost host-fs-close ((h u32)) s32 0)
(defhost host-fs-read ((h u32) (ea u32) (n u64)) s64 0)
(defhost host-fs-write ((h u32) (ea u32) (n u64)) s64 n)
(defhost host-fs-seek ((h u32) (off s64) (whence u32)) s64 off)
(defhost host-fs-size ((h u32)) s64 0)
(defhost host-fs-stat ((path u32) (len u32)) s64 -1)
(defhost host-fs-mkdir ((path u32) (len u32)) s32 0)
(defhost host-fs-unlink ((path u32) (len u32)) s32 -1)
(defhost host-fs-replace ((from u32) (flen u32) (to u32) (tlen u32)) s32 -1)
(defhost host-fs-dirent ((path u32) (len u32) (index u32) (name u32) (max u32)) s32 -1)
(defconstant +host-fs-isdir+ -3)
(defconstant +host-fs-dirent-dir+ #x10000)
;; host-fs-open's flags: write only, made when missing, cut to 0
(defconstant +host-fs-create+ (logior 1 #o100 #o1000))

(defun fs-mkdirs (p n)
  "every directory above the host-fs path P (N bytes)"
  (declare (type u32 p n))
  (loop for i from 1 below n
        do (when (= (mem-read 8 (+ p i)) 47) (host-fs-mkdir p i)))
  nil)

(declaim (type u8 *game-fs*))
(defparameter *game-fs* 0)               ; 1: the game's folders are paths of the platform's file system

(defun game-open (path len)
  "the game's file named by the LEN bytes at PATH, opened to read -> a handle, or a negative error"
  (declare (type u32 path len))
  (if (= *game-fs* 1) (host-fs-open path len 0) (host-file-open path len)))

(defun game-size (h) (declare (type u32 h)) (if (= *game-fs* 1) (host-fs-size h) (host-file-size h)))

(defun game-read (h off ea n)
  "N bytes of the game's file H at OFF into EA -> the count, or a negative error"
  (declare (type u32 h ea n) (type u64 off))
  (if (= *game-fs* 1)
      (let ((s (host-fs-seek h (wrap 64 off) 0))) (if (< s 0) s (host-fs-read h ea n)))
      (host-file-read h off ea n)))

(defun game-close (h) (declare (type u32 h)) (if (= *game-fs* 1) (host-fs-close h) (host-file-close h)))

(defun game-dirent (path len index name max)
  "entry INDEX of the game's directory named by the LEN bytes at PATH: its name at NAME (MAX bytes at most) ->
   its name's length, with +HOST-FS-DIRENT-DIR+ for a directory, or a negative error past the last"
  (declare (type u32 path len index name max))
  (if (= *game-fs* 1) (host-fs-dirent path len index name max) (host-file-dirent path len index name max)))

(defun game-file-p (path len)
  "1 when the game's file or directory named by the LEN bytes at PATH exists"
  (declare (type u32 path len))
  (if (= *game-fs* 1)
      (let ((s (host-fs-stat path len))) (if (or (>= s 0) (= s +host-fs-isdir+)) 1 0))
      (let ((h (host-file-open path len))) (if (< h 0) 0 (progn (host-file-close h) 1)))))

(defun game-stat (path len)
  "the game's file or directory named by the LEN bytes at PATH -> its size, +HOST-FS-ISDIR+ for a directory, or a
   negative error"
  (declare (type u32 path len))
  (if (= *game-fs* 1)
      (host-fs-stat path len)
      (let ((h (host-file-open path len)))
        (if (< h 0)
            h
            (let* ((top *stage-top*) (size (max 0 (host-file-size h)))
                   ;; a host directory can be opened, not read
                   (r (if (and (> size 0) (< (host-file-read h 0 (stage-alloc 1) 1) 0)) +host-fs-isdir+ size)))
              (declare (type s64 size r))
              (setq *stage-top* top)
              (host-file-close h)
              r)))))
