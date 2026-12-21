;;;; tmio.lisp - Nintendo 3DS ARM9 TMIO SDMMC/eMMC NAND controller (#x10006000 / #x10007000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (notinline lle-load-file))

(defconstant +tmio-nand-max+ #x100000) ; 1 MiB static backing buffer (2048 x 512B sectors)

(declaim (type (simple-array u8 (#x100000)) *tmio-nand-buf*)
         (type u32 *tmio-nand-len*)
         (type (simple-array u16 (2)) *tmio-cmd* *tmio-portsel* *tmio-arg0* *tmio-arg1*
               *tmio-stop* *tmio-blkcnt* *tmio-stat0* *tmio-stat1*
               *tmio-mask0* *tmio-mask1* *tmio-clkctl* *tmio-blklen* *tmio-option*
               *tmio-rca*)
         (type (simple-array u16 (16)) *tmio-resp*)
         (type (simple-array u32 (2)) *tmio-d32-ctl* *tmio-d32-blklen* *tmio-d32-blkcnt*
               *tmio-data-pos* *tmio-data-rem*)
         (type (simple-array u8 (2)) *tmio-data-mode*))

(defparameter *tmio-nand-buf*   (make-array #x100000 :element-type 'u8 :initial-element 0))
(defparameter *tmio-nand-len*   0)
(defparameter *tmio-cmd*        (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-portsel*    (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg0*       (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg1*       (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stop*       (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blkcnt*     (make-array 2 :element-type 'u16 :initial-element 1))
(defparameter *tmio-resp*       (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stat0*      (make-array 2 :element-type 'u16 :initial-element #x0030))
(defparameter *tmio-stat1*      (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-mask0*      (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-mask1*      (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-clkctl*     (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blklen*     (make-array 2 :element-type 'u16 :initial-element 512))
(defparameter *tmio-option*     (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-rca*        (make-array 2 :element-type 'u16 :initial-element 1))
(defparameter *tmio-d32-ctl*    (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-d32-blklen* (make-array 2 :element-type 'u32 :initial-element 512))
(defparameter *tmio-d32-blkcnt* (make-array 2 :element-type 'u32 :initial-element 1))
(defparameter *tmio-data-pos*   (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-data-rem*   (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-data-mode*  (make-array 2 :element-type 'u8  :initial-element 0))

(defun tmio-reset ()
  "Reset both TMIO controllers (preserving any loaded NAND image)."
  (dotimes (i 2)
    (setf (aref *tmio-cmd* i) 0
          (aref *tmio-portsel* i) 0
          (aref *tmio-arg0* i) 0
          (aref *tmio-arg1* i) 0
          (aref *tmio-stop* i) 0
          (aref *tmio-blkcnt* i) 1
          (aref *tmio-stat0* i) #x0030 ; CARD_INSERT (bit 4) | CARD_PRESENT (bit 5)
          (aref *tmio-stat1* i) 0
          (aref *tmio-mask0* i) #xFFFF
          (aref *tmio-mask1* i) #xFFFF
          (aref *tmio-clkctl* i) 0
          (aref *tmio-blklen* i) 512
          (aref *tmio-option* i) 0
          (aref *tmio-rca* i) 1
          (aref *tmio-d32-ctl* i) 0
          (aref *tmio-d32-blklen* i) 512
          (aref *tmio-d32-blkcnt* i) 1
          (aref *tmio-data-pos* i) 0
          (aref *tmio-data-rem* i) 0
          (aref *tmio-data-mode* i) 0))
  (dotimes (i 16) (setf (aref *tmio-resp* i) 0))
  nil)

(defun tmio-nand-clear ()
  "Clear the backed eMMC NAND image buffer."
  (dotimes (i *tmio-nand-len*)
    (setf (aref *tmio-nand-buf* i) 0))
  (setq *tmio-nand-len* 0)
  nil)

(defun tmio-nand-write-byte (off val)
  "Write a single byte into the backed eMMC NAND image buffer."
  (declare (type u32 off) (type u8 val))
  (when (< off +tmio-nand-max+)
    (setf (aref *tmio-nand-buf* off) val)
    (when (>= off *tmio-nand-len*)
      (setq *tmio-nand-len* (+ off 1))))
  nil)

(defun tmio-load-nand (src len)
  "Copy LEN bytes from flat memory address SRC into the TMIO eMMC NAND buffer."
  (declare (type u32 src len))
  (let ((n (if (> len +tmio-nand-max+) +tmio-nand-max+ len)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *tmio-nand-buf* i) (mem-read 8 (wrap 32 (+ src i)))))
    (setq *tmio-nand-len* n)
    n))

(defun tmio-load-nand-file (path len)
  "Load an eMMC NAND image file PATH (length LEN) into the TMIO NAND buffer; -> bytes or < 0."
  (declare (type u32 path len))
  (let ((stage #x27000000))
    (declare (type u32 stage))
    (let ((rd (lle-load-file path len stage +tmio-nand-max+)))
      (declare (type s64 rd))
      (if (< rd 0)
          rd
          (let ((n (wrap 32 rd)))
            (declare (type u32 n))
            (tmio-load-nand stage n)
            (lle-zero-range stage n)
            rd)))))

(defun tmio-update-irq (idx)
  (declare (type u8 idx))
  (let ((en0 (logandc1 (aref *tmio-mask0* idx) #xFFFF))
        (en1 (logandc1 (aref *tmio-mask1* idx) #xFFFF)))
    (declare (type u32 en0 en1))
    (when (or (/= (logand (aref *tmio-stat0* idx) en0) 0)
              (/= (logand (aref *tmio-stat1* idx) en1) 0))
      (lle-irq9 (if (= idx 0) 16 18))))
  nil)

(defun tmio-set-resp32 (idx r0 r1 r2 r3)
  (declare (type u8 idx) (type u32 r0 r1 r2 r3))
  (let ((b (* idx 8)))
    (declare (type u32 b))
    (setf (aref *tmio-resp* b)       (logand r0 #xFFFF)
          (aref *tmio-resp* (+ b 1)) (logand (ash r0 -16) #xFFFF)
          (aref *tmio-resp* (+ b 2)) (logand r1 #xFFFF)
          (aref *tmio-resp* (+ b 3)) (logand (ash r1 -16) #xFFFF)
          (aref *tmio-resp* (+ b 4)) (logand r2 #xFFFF)
          (aref *tmio-resp* (+ b 5)) (logand (ash r2 -16) #xFFFF)
          (aref *tmio-resp* (+ b 6)) (logand r3 #xFFFF)
          (aref *tmio-resp* (+ b 7)) (logand (ash r3 -16) #xFFFF)))
  nil)

(defun tmio-d32-status (idx)
  (declare (type u8 idx))
  (let ((ctl (logandc2 (aref *tmio-d32-ctl* idx) #x0300))
        (st1 (aref *tmio-stat1* idx)))
    (declare (type u32 ctl st1))
    (logior ctl
            (if (logbitp 8 st1) #x0100 0)
            (if (logbitp 9 st1) #x0200 0))))

(defun tmio-start-transfer (idx mode lba multi-p)
  (declare (type u8 idx mode multi-p) (type u32 lba))
  (let* ((d32-p (logbitp 1 (aref *tmio-d32-ctl* idx)))
         (blen  (if d32-p (aref *tmio-d32-blklen* idx) (aref *tmio-blklen* idx)))
         (bcnt  (if (= multi-p 1)
                    (if (and d32-p (> (aref *tmio-d32-blkcnt* idx) 0))
                        (aref *tmio-d32-blkcnt* idx)
                        (if (> (aref *tmio-blkcnt* idx) 0) (aref *tmio-blkcnt* idx) 1))
                    1))
         (total (wrap 32 (* blen bcnt))))
    (declare (type u32 blen bcnt total))
    (setf (aref *tmio-data-mode* idx) mode
          (aref *tmio-data-pos* idx) (wrap 32 (* lba 512))
          (aref *tmio-data-rem* idx) total
          (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x0004)
          (aref *tmio-stat1* idx)
          (if (= mode 1)
              (logior (logandc2 (aref *tmio-stat1* idx) #x0200) #x0100)   ; RXRDY
              (logior (logandc2 (aref *tmio-stat1* idx) #x0100) #x0200)))) ; TXRQ
  nil)

(defun tmio-exec-cmd (idx raw-cmd)
  (declare (type u8 idx) (type u32 raw-cmd))
  (let* ((cmd (logand raw-cmd #x3F))
         (arg (logior (aref *tmio-arg0* idx) (ash (aref *tmio-arg1* idx) 16))))
    (declare (type u32 cmd arg))
    (case cmd
      (0  (setf (aref *tmio-data-mode* idx) 0
                (aref *tmio-data-rem* idx) 0
                (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300))
          (tmio-set-resp32 idx 0 0 0 0))
      (1  (tmio-set-resp32 idx #xC0FF8080 0 0 0))
      (2  (tmio-set-resp32 idx #x12345678 #x9ABCDEF0 #x004E414E #x44334453))
      (3  (let ((rca (if (= (logand (ash arg -16) #xFFFF) 0) 1 (logand (ash arg -16) #xFFFF))))
            (declare (type u32 rca))
            (setf (aref *tmio-rca* idx) rca)
            (tmio-set-resp32 idx (ash rca 16) 0 0 0)))
      (7  (tmio-set-resp32 idx #x00000900 0 0 0))
      (9  (tmio-set-resp32 idx #x005F0000 #x01234567 #x89ABCDEF #x00000000))
      (12 (setf (aref *tmio-data-mode* idx) 0
                (aref *tmio-data-rem* idx) 0
                (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)
                (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
          (tmio-set-resp32 idx #x00000900 0 0 0))
      (13 (tmio-set-resp32 idx #x00000900 0 0 0))
      (16 (setf (aref *tmio-blklen* idx) (logand (if (= arg 0) 512 arg) #xFFFF))
          (tmio-set-resp32 idx #x00000900 0 0 0))
      (17 (tmio-set-resp32 idx #x00000900 0 0 0)
          (tmio-start-transfer idx 1 arg 0))
      (18 (tmio-set-resp32 idx #x00000900 0 0 0)
          (tmio-start-transfer idx 1 arg 1))
      (24 (tmio-set-resp32 idx #x00000900 0 0 0)
          (tmio-start-transfer idx 2 arg 0))
      (25 (tmio-set-resp32 idx #x00000900 0 0 0)
          (tmio-start-transfer idx 2 arg 1))
      (t  (tmio-set-resp32 idx #x00000900 0 0 0)))
    (setf (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0001)) ; CMD_RESP_END
    (tmio-update-irq idx))
  nil)

(defun tmio-fifo-read-byte (idx)
  (declare (type u8 idx))
  (if (and (= (logand (aref *tmio-portsel* idx) 1) 1)
           (= (aref *tmio-data-mode* idx) 1)
           (> (aref *tmio-data-rem* idx) 0))
      (let* ((pos (aref *tmio-data-pos* idx))
             (b (if (< pos +tmio-nand-max+) (aref *tmio-nand-buf* pos) 0)))
        (declare (type u32 pos) (type u8 b))
        (setf (aref *tmio-data-pos* idx) (+ pos 1)
              (aref *tmio-data-rem* idx) (- (aref *tmio-data-rem* idx) 1))
        (when (= (aref *tmio-data-rem* idx) 0)
          (setf (aref *tmio-data-mode* idx) 0
                (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0100)
                (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
          (tmio-update-irq idx))
        b)
      0))

(defun tmio-fifo-write-byte (idx b)
  (declare (type u8 idx b))
  (when (and (= (aref *tmio-data-mode* idx) 2)
             (> (aref *tmio-data-rem* idx) 0))
    (let ((pos (aref *tmio-data-pos* idx)))
      (declare (type u32 pos))
      (when (and (= (logand (aref *tmio-portsel* idx) 1) 1) (< pos +tmio-nand-max+))
        (setf (aref *tmio-nand-buf* pos) b)
        (when (>= pos *tmio-nand-len*)
          (setq *tmio-nand-len* (+ pos 1))))
      (setf (aref *tmio-data-pos* idx) (+ pos 1)
            (aref *tmio-data-rem* idx) (- (aref *tmio-data-rem* idx) 1))
      (when (= (aref *tmio-data-rem* idx) 0)
        (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0200)
              (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
        (tmio-update-irq idx))))
  nil)

(defun tmio-read16 (idx off)
  (declare (type u8 idx) (type u32 off))
  (cond
    ((= off #x00) (aref *tmio-cmd* idx))
    ((= off #x02) (aref *tmio-portsel* idx))
    ((= off #x04) (aref *tmio-arg0* idx))
    ((= off #x06) (aref *tmio-arg1* idx))
    ((= off #x08) (aref *tmio-stop* idx))
    ((= off #x0A) (aref *tmio-blkcnt* idx))
    ((and (>= off #x0C) (< off #x1C))
     (aref *tmio-resp* (+ (* idx 8) (ash (- off #x0C) -1))))
    ((= off #x1C) (aref *tmio-stat0* idx))
    ((= off #x1E) (aref *tmio-stat1* idx))
    ((= off #x20) (aref *tmio-mask0* idx))
    ((= off #x22) (aref *tmio-mask1* idx))
    ((= off #x24) (aref *tmio-clkctl* idx))
    ((= off #x26) (aref *tmio-blklen* idx))
    ((= off #x28) (aref *tmio-option* idx))
    ((= off #x30)
     (let ((b0 (tmio-fifo-read-byte idx))
           (b1 (tmio-fifo-read-byte idx)))
       (declare (type u8 b0 b1))
       (logior b0 (ash b1 8))))
    ((= off #x100) (logand (tmio-d32-status idx) #xFFFF))
    ((= off #x104) (logand (aref *tmio-d32-blklen* idx) #xFFFF))
    ((= off #x108) (logand (aref *tmio-d32-blkcnt* idx) #xFFFF))
    (t 0)))

(defun tmio-write16 (idx off val)
  (declare (type u8 idx) (type u32 off val))
  (let ((v (logand val #xFFFF)))
    (declare (type u16 v))
    (cond
      ((= off #x00)
       (setf (aref *tmio-cmd* idx) v)
       (tmio-exec-cmd idx v))
      ((= off #x02) (setf (aref *tmio-portsel* idx) v))
      ((= off #x04) (setf (aref *tmio-arg0* idx) v))
      ((= off #x06) (setf (aref *tmio-arg1* idx) v))
      ((= off #x08) (setf (aref *tmio-stop* idx) v))
      ((= off #x0A) (setf (aref *tmio-blkcnt* idx) v))
      ((= off #x1C) (setf (aref *tmio-stat0* idx) (logior (logand (aref *tmio-stat0* idx) v) #x0020)))
      ((= off #x1E) (setf (aref *tmio-stat1* idx) (logand (aref *tmio-stat1* idx) v)))
      ((= off #x20) (setf (aref *tmio-mask0* idx) v) (tmio-update-irq idx))
      ((= off #x22) (setf (aref *tmio-mask1* idx) v) (tmio-update-irq idx))
      ((= off #x24) (setf (aref *tmio-clkctl* idx) v))
      ((= off #x26) (setf (aref *tmio-blklen* idx) v))
      ((= off #x28) (setf (aref *tmio-option* idx) v))
      ((= off #x30)
       (tmio-fifo-write-byte idx (logand v #xFF))
       (tmio-fifo-write-byte idx (logand (ash v -8) #xFF)))
      ((= off #x100) (setf (aref *tmio-d32-ctl* idx) (logandc2 v #x0300)))
      ((= off #x104) (setf (aref *tmio-d32-blklen* idx) v))
      ((= off #x108) (setf (aref *tmio-d32-blkcnt* idx) v))))
  nil)

(defun tmio-read (idx off width)
  (declare (type u8 idx width) (type u32 off))
  (let ((r (logand off #x1FF)))
    (declare (type u32 r))
    (cond
      ((= r #x10C)
       (let ((b0 (tmio-fifo-read-byte idx))
             (b1 (tmio-fifo-read-byte idx))
             (b2 (tmio-fifo-read-byte idx))
             (b3 (tmio-fifo-read-byte idx)))
         (declare (type u8 b0 b1 b2 b3))
         (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))))
      ((= r #x100) (tmio-d32-status idx))
      ((= r #x104) (aref *tmio-d32-blklen* idx))
      ((= r #x108) (aref *tmio-d32-blkcnt* idx))
      ((= width 4)
       (logior (tmio-read16 idx r)
               (ash (tmio-read16 idx (+ r 2)) 16)))
      (t (tmio-read16 idx r)))))

(defun tmio-write (idx off val width)
  (declare (type u8 idx width) (type u32 off val))
  (let ((r (logand off #x1FF)))
    (declare (type u32 r))
    (cond
      ((= r #x10C)
       (tmio-fifo-write-byte idx (logand val #xFF))
       (tmio-fifo-write-byte idx (logand (ash val -8) #xFF))
       (tmio-fifo-write-byte idx (logand (ash val -16) #xFF))
       (tmio-fifo-write-byte idx (logand (ash val -24) #xFF)))
      ((= r #x100) (setf (aref *tmio-d32-ctl* idx) (logandc2 val #x0300)))
      ((= r #x104) (setf (aref *tmio-d32-blklen* idx) (logand val #xFFFF)))
      ((= r #x108) (setf (aref *tmio-d32-blkcnt* idx) (logand val #xFFFF)))
      ((= width 4)
       (tmio-write16 idx r (logand val #xFFFF))
       (tmio-write16 idx (+ r 2) (logand (ash val -16) #xFFFF)))
      (t (tmio-write16 idx r val))))
  nil)
