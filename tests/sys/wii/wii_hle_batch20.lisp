;;;; wii_hle_batch20.lisp - Wii/GC Batch 20: IPC u32 wrap guards (FS/ES/DI), ISFS_RENAME non-empty dir guard, ISFS_READDIR/GETUSAGE output vector index fix.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)

(defun b20-put-str (pa s)
  (let ((n (length s)))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0)))

(defun b20-put-vec (vec-pa idx ptr len)
  (let ((off (+ vec-pa (* idx 8))))
    (gc-write32 off ptr)
    (gc-write32 (+ off 4) len)))

;; 1. ipc-range-ok checks non-zero base and non-wrapping 32-bit [pa, pa + len).
(format t "ipc-range-ok: ~D ~D ~D ~D~%"
        (if (ipc-range-ok 0 4) 1 0)
        (if (ipc-range-ok #xFFFFFFF8 8) 1 0)
        (if (ipc-range-ok #xFFFFFFF8 9) 1 0)
        (if (ipc-range-ok #xFFFFFFFC 8) 1 0))

;; 2. ISFS control ioctls and ioctlv count bounds reject u32-wrapping spans and oversized counts.
(format t "fs-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-fs-ioctl #x02 0 0 #xFFFFFFF0 28)
        (ios-fs-ioctl #x05 #xFFFFFFD0 74 0 0)
        (ios-fs-ioctl #x06 #x1000 4 #xFFFFFFD0 74)
        (ios-fs-ioctl #x08 #xFFFFFFC0 128 0 0)
        (ios-fs-ioctl #x09 #xFFFFFFD0 74 0 0)
        (ios-fs-ioctlv #x04 33 0 #x1000)
        (ios-fs-ioctlv #x04 0 33 #x1000))

;; 3. Virtual NAND file read/write/ISFS_GETFILESTATS reject u32-wrapping guest buffers.
(let ((attr #x10000)
      (data #x10100))
  (dotimes (i 76) (gc-write8 (+ attr i) 0))
  (b20-put-str (+ attr 6) "/tmp/b20f")
  (gc-write8 (+ attr 70) 3)
  (gc-write8 (+ attr 71) 3)
  (gc-write8 (+ attr 72) 3)
  (ios-fs-ioctl #x09 attr 76 0 0)
  (b20-put-str (+ attr 6) "/tmp/b20f")
  (let ((slot (ios-fs-open-file (+ attr 6))))
    (gc-write32 data #x11223344)
    (format t "fs-file-wrap: ~D ~8,'0X ~8,'0X ~8,'0X~%"
            (ios-fs-write slot 0 data 4)
            (ios-fs-write slot 0 #xFFFFFFFE 4)
            (ios-fs-read slot 0 #xFFFFFFFE 4)
            (ios-fs-file-ioctl slot 0 #x0B #xFFFFFFFC 8))))

;; 4. ISFS_RENAME refuses overwriting a non-empty directory; READDIR/GETUSAGE index outputs at in-cnt.
(let ((attr #x10200)
      (ren #x10300)
      (vec #x10400)
      (path #x10500)
      (maxp #x10580)
      (buf #x10600)
      (cntp #x10680)
      (blkp #x10690)
      (inop #x10698))
  (dotimes (i 76) (gc-write8 (+ attr i) 0))
  (b20-put-str (+ attr 6) "/tmp/d1")
  (ios-fs-ioctl #x03 attr 76 0 0)
  (b20-put-str (+ attr 6) "/tmp/d2")
  (ios-fs-ioctl #x03 attr 76 0 0)
  (b20-put-str (+ attr 6) "/tmp/d2/c")
  (ios-fs-ioctl #x09 attr 76 0 0)
  (dotimes (i 128) (gc-write8 (+ ren i) 0))
  (b20-put-str ren "/tmp/d1")
  (b20-put-str (+ ren 64) "/tmp/d2")
  (let ((r-ren (ios-fs-ioctl #x08 ren 128 0 0)))
    (b20-put-str path "/tmp/d2")
    (gc-write32 maxp 4)
    (gc-write32 cntp 99)
    ;; in-cnt=3, out-cnt=2: outputs are at vector indices 3 and 4.
    (b20-put-vec vec 0 path 8)
    (b20-put-vec vec 1 maxp 4)
    (b20-put-vec vec 2 0 0)
    (b20-put-vec vec 3 buf 64)
    (b20-put-vec vec 4 cntp 4)
    (let ((r-rd (ios-fs-ioctlv #x04 3 2 vec))
          (rd-cnt (gc-read32 cntp)))
      (gc-write32 blkp 99)
      (gc-write32 inop 99)
      ;; in-cnt=2, out-cnt=2: outputs are at vector indices 2 and 3.
      (b20-put-vec vec 0 path 8)
      (b20-put-vec vec 1 0 0)
      (b20-put-vec vec 2 blkp 4)
      (b20-put-vec vec 3 inop 4)
      (let ((r-gu (ios-fs-ioctlv #x0C 2 2 vec))
            (gu-ino (gc-read32 inop)))
        (format t "fs-dir-ops: ~8,'0X ~D ~D ~D ~D~%" r-ren r-rd rd-cnt r-gu gu-ino)))))

;; 5. ES_LAUNCHTITLE/ES_GETTITLEID and /dev/di ioctls reject u32-wrapping structs/buffers.
(let ((vec #x10700))
  (b20-put-vec vec 0 #xFFFFFFFC 8)
  (format t "es-di-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~D ~8,'0X~%"
          (ios-es-ioctlv #x08 1 0 vec)
          (ios-es-ioctlv #x20 0 1 vec)
          (ios-handle-di-ioctl #x12 0 0 #xFFFFFFF0 32)
          (ios-handle-di-ioctl #x71 #xFFFFFFF8 12 #x1000 16)
          (ios-handle-di-ioctl #x7E 0 0 #xFFFFFFE0 64)
          (ios-handle-di-ioctl #x8D #xFFFFFFF8 12 #x1000 16)
          (ios-handle-di-ioctl #xAB #xFFFFFFFC 8 0 0)
          (ios-handle-di-ioctl #xDA 0 0 #xFFFFFFE0 64)))

(format t "hle-batch20: done~%")
