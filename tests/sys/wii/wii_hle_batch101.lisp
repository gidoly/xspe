;;;; wii_hle_batch101.lisp - Wii HLE/MLE IOS Batch 101: /dev/es, /dev/fs, /dev/di integration & bounds audit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(defun b101-write-cstr (pa s)
  (declare (type u32 pa))
  (let ((n (length s)))
    (declare (type u32 n))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0)))

(defun b101-print-cstr (pa max-len)
  (declare (type u32 pa max-len))
  (let ((done 0))
    (declare (type u8 done))
    (dotimes (i max-len)
      (when (= done 0)
        (let ((b (gc-read8 (+ pa i))))
          (declare (type u8 b))
          (if (= b 0)
              (setq done 1)
              (format t "~C" (code-char b))))))))

(defun b101-set-vec (vec-pa idx ptr len)
  (declare (type u32 vec-pa idx ptr len))
  (let ((off (+ vec-pa (* idx 8))))
    (declare (type u32 off))
    (gc-write32 off ptr)
    (gc-write32 (+ off 4) len)))

(defun b101-write-fs-attr (pa path)
  (declare (type u32 pa))
  (dotimes (i 76) (gc-write8 (+ pa i) 0))
  (gc-write32 pa #x00001000)
  (gc-write16 (+ pa 4) #x3031)
  (b101-write-cstr (+ pa 6) path)
  (gc-write8 (+ pa 70) 3)
  (gc-write8 (+ pa 71) 3)
  (gc-write8 (+ pa 72) 1))

(gc-reset)

(let ((path #x10000)
      (vec  #x10100)
      (in   #x10200)
      (out  #x10800)
      (tik  #x11000))
  (declare (type u32 path vec in out tik))

  ;; 1. /dev/es end-to-end + ticket-without-TMD regression
  (b101-write-cstr path "/dev/es")
  (let ((esfd (ios-open path 0)))
    (declare (type u32 esfd))
    (format t "es-open: ~D~%" esfd)

    ;; GetDeviceID (#x07)
    (b101-set-vec vec 0 out 4)
    (let ((r (ios-es-ioctlv #x07 0 1 vec)))
      (format t "es-devid: ~D ~8,'0X~%" r (gc-read32 out)))

    ;; GetTitleCount (#x0E) and GetTitles (#x0F)
    (b101-set-vec vec 0 out 4)
    (let ((rc (ios-es-ioctlv #x0E 0 1 vec))
          (cnt (gc-read32 out)))
      (b101-set-vec vec 0 (+ out 16) 8)
      (let ((rt (ios-es-ioctlv #x0F 0 1 vec)))
        (format t "es-titles: ~D ~D ~D ~8,'0X ~8,'0X~%"
                rc cnt rt (gc-read32 (+ out 16)) (gc-read32 (+ out 20)))))

    ;; GetOwnedTitleCount (#x14)
    (b101-set-vec vec 0 out 4)
    (let ((r (ios-es-ioctlv #x14 0 1 vec)))
      (format t "es-owned: ~D ~D~%" r (gc-read32 out)))

    ;; GetStoredTMDSize (#x2C) and GetStoredTMD (#x2D)
    (b101-set-vec vec 0 out 4)
    (let ((rs (ios-es-ioctlv #x2C 0 1 vec))
          (tsz (gc-read32 out)))
      (b101-set-vec vec 0 (+ out 32) 520)
      (let ((rt (ios-es-ioctlv #x2D 0 1 vec)))
        (format t "es-tmd: ~D ~D ~D ~8,'0X~%" rs tsz rt (gc-read32 (+ out 32)))))

    ;; GetDataDir / GetTitleDir (#x1D)
    (b101-set-vec vec 0 out 32)
    (let ((r (ios-es-ioctlv #x1D 0 1 vec)))
      (format t "es-dir: ~D " r)
      (b101-print-cstr out 32)
      (format t "~%"))

    ;; GetDeviceCert (#x1E)
    (b101-set-vec vec 0 out 384)
    (let ((r (ios-es-ioctlv #x1E 0 1 vec)))
      (format t "es-cert: ~D ~8,'0X~%" r (gc-read32 out)))

    ;; Invalid ioctlv vector count (> 32)
    (format t "es-badvec: ~8,'0X~%" (ios-es-ioctlv #x07 33 0 vec))

    ;; Regression: ES_ADDTICKET without TMD must yield +ipc-enoent+ on #x2C/#x2D
    (dotimes (i 676) (gc-write8 (+ tik i) 0))
    (gc-write32 (+ tik #x1DC) #x00010001)
    (gc-write32 (+ tik #x1E0) #x48414243)
    (b101-set-vec vec 0 tik 676)
    (let ((rtik (ios-es-ioctlv #x01 1 0 vec)))
      (gc-write32 in #x00010001)
      (gc-write32 (+ in 4) #x48414243)
      (b101-set-vec vec 0 in 8)
      (b101-set-vec vec 1 out 4)
      (let ((rs (ios-es-ioctlv #x2C 1 1 vec)))
        (b101-set-vec vec 0 in 8)
        (b101-set-vec vec 1 (+ out 32) 520)
        (let ((rt (ios-es-ioctlv #x2D 1 1 vec)))
          (format t "es-tik-notmd: ~D ~8,'0X ~8,'0X~%" rtik rs rt))))

    ;; 2. /dev/fs end-to-end + wrapping read at EOF regression
    (b101-write-cstr path "/dev/fs")
    (let ((fsfd (ios-open path 0)))
      (declare (type u32 fsfd))
      (format t "fs-open: ~D~%" fsfd)

      ;; ISFS_CreateDir /tmp/b101 and ISFS_CreateFile /tmp/b101/a.bin
      (b101-write-fs-attr in "/tmp/b101")
      (let ((rd (ios-fs-ioctl #x03 in 76 0 0)))
        (b101-write-fs-attr in "/tmp/b101/a.bin")
        (let ((rf (ios-fs-ioctl #x09 in 76 0 0)))
          (format t "fs-create: ~D ~D~%" rd rf)))

      ;; Open, write, seek, read, getfilestats
      (b101-write-cstr path "/tmp/b101/a.bin")
      (let ((ffd (ios-open path 3)))
        (declare (type u32 ffd))
        (let ((slot (aref *ios-fd-slot* ffd)))
          (declare (type u32 slot))
          (gc-write32 in #x11223344)
          (gc-write32 (+ in 4) #x55667788)
          (let* ((nw (ios-fs-write slot 0 in 8))
                 (sp (ios-fs-seek slot nw 0 0)))
            (let ((nr (ios-fs-read slot sp out 8)))
              (let ((rst (ios-fs-file-ioctl slot nr #x0B (+ out 16) 8)))
                (format t "fs-rw: ~D ~D ~D ~D ~8,'0X ~8,'0X ~D ~D ~D~%"
                        ffd nw sp nr (gc-read32 out) (gc-read32 (+ out 4))
                        rst (gc-read32 (+ out 16)) (gc-read32 (+ out 20)))
                ;; Regression: wrapping buffer at EOF must return +fs-einval+ (#xFFFFFF9B)
                (format t "fs-eof-wrap: ~8,'0X~%" (ios-fs-read slot 8 #xFFFFFFFD 8))))))
        (let ((rc1 (ios-close ffd))
              (rc2 (ios-close ffd)))
          (format t "fs-close-file: ~D ~8,'0X~%" rc1 rc2)))

      ;; ISFS_Rename, ISFS_ReadDir (count-only), ISFS_Delete
      (dotimes (i 128) (gc-write8 (+ in i) 0))
      (b101-write-cstr in "/tmp/b101/a.bin")
      (b101-write-cstr (+ in 64) "/tmp/b101/b.bin")
      (let ((rren (ios-fs-ioctl #x08 in 128 0 0)))
        (b101-write-cstr path "/tmp/b101")
        (b101-set-vec vec 0 path 64)
        (b101-set-vec vec 1 out 4)
        (let ((rrd (ios-fs-ioctlv #x04 1 1 vec))
              (cnt (gc-read32 out))
              (rdel (ios-fs-ioctl #x07 path 64 0 0)))
          (format t "fs-ren-dir-del: ~D ~D ~D ~D~%" rren rrd cnt rdel)))

      ;; Invalid path (missing leading '/') rejection
      (b101-write-fs-attr in "badpath")
      (let ((rbp1 (ios-fs-ioctl #x09 in 76 0 0)))
        (b101-write-cstr path "badpath")
        (let ((rbp2 (ios-open path 0)))
          (format t "fs-bad-path: ~8,'0X ~8,'0X~%" rbp1 rbp2)))

      ;; 3. /dev/di end-to-end
      (b101-write-cstr path "/dev/di")
      (let ((difd (ios-open path 0)))
        (declare (type u32 difd))
        (format t "di-open: ~D~%" difd)
        (let ((ri (ios-handle-di-ioctl #x12 0 0 out 32)))
          (format t "di-inq: ~D ~8,'0X ~8,'0X~%" ri (gc-read32 out) (gc-read32 (+ out 4))))
        (let ((rid (ios-handle-di-ioctl #x70 0 0 (+ out 32) 32))
              (rcvr (ios-handle-di-ioctl #x7A 0 0 (+ out 64) 4))
              (rbad (ios-handle-di-ioctl #xFE 0 0 out 4)))
          (format t "di-id-cvr-bad: ~D ~D ~8,'0X ~8,'0X~%"
                  rid rcvr (gc-read32 (+ out 64)) rbad))

        ;; 4. Clean resource cleanup
        (format t "close-all: ~D ~D ~D~%"
                (ios-close esfd) (ios-close fsfd) (ios-close difd)))))

  (format t "hle-batch101: done~%"))
