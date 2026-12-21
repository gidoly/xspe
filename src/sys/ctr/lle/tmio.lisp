;;;; tmio.lisp - Nintendo 3DS ARM9 TMIO SDMMC/eMMC NAND controller (#x10006000 / #x10007000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (notinline lle-load-file))

(defconstant +tmio-nand-max+ #x100000) ; 1 MiB static backing buffer (2048 x 512B sectors)
(defconstant +tmio-sd-max+   #x100000) ; 1 MiB static SD card backing buffer

(declaim (type (simple-array u8 (#x100000)) *tmio-nand-buf* *tmio-sd-buf*)
         (type u32 *tmio-nand-len* *tmio-sd-len*)
         (type u8 *tmio-sd-inserted*)
         (type (simple-array u8 (512)) *tmio-aux-buf*)
         (type (simple-array u16 (2)) *tmio-cmd* *tmio-portsel* *tmio-arg0* *tmio-arg1*
               *tmio-stop* *tmio-blkcnt* *tmio-stat0* *tmio-stat1*
               *tmio-mask0* *tmio-mask1* *tmio-clkctl* *tmio-blklen* *tmio-option*
               *tmio-swrst*)
         (type (simple-array u16 (4)) *tmio-port-rca*)
         (type (simple-array u8 (4)) *tmio-port-hc*)
         (type (simple-array u16 (16)) *tmio-resp*)
         (type (simple-array u32 (2)) *tmio-d32-ctl* *tmio-d32-blklen* *tmio-d32-blkcnt*
               *tmio-data-pos* *tmio-data-rem*)
         (type (simple-array u8 (2)) *tmio-data-mode* *tmio-data-src* *tmio-app-cmd*))

(defparameter *tmio-nand-buf*     (make-array #x100000 :element-type 'u8 :initial-element 0))
(defparameter *tmio-nand-len*     0)
(defparameter *tmio-sd-buf*       (make-array #x100000 :element-type 'u8 :initial-element 0))
(defparameter *tmio-sd-len*       0)
(defparameter *tmio-sd-inserted*  1)
(defparameter *tmio-aux-buf*      (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *tmio-cmd*          (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-portsel*      (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg0*         (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg1*         (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stop*         (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blkcnt*       (make-array 2 :element-type 'u16 :initial-element 1))
(defparameter *tmio-resp*         (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stat0*        (make-array 2 :element-type 'u16 :initial-element #x01B0))
(defparameter *tmio-stat1*        (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-mask0*        (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-mask1*        (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-clkctl*       (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blklen*       (make-array 2 :element-type 'u16 :initial-element 512))
(defparameter *tmio-option*       (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmio-swrst*        (make-array 2 :element-type 'u16 :initial-element 1))
(defparameter *tmio-port-rca*     (make-array 4 :element-type 'u16 :initial-element 1))
(defparameter *tmio-port-hc*      (make-array 4 :element-type 'u8  :initial-element 1))
(defparameter *tmio-d32-ctl*      (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-d32-blklen*   (make-array 2 :element-type 'u32 :initial-element 512))
(defparameter *tmio-d32-blkcnt*   (make-array 2 :element-type 'u32 :initial-element 1))
(defparameter *tmio-data-pos*     (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-data-rem*     (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *tmio-data-mode*    (make-array 2 :element-type 'u8  :initial-element 0))
(defparameter *tmio-data-src*     (make-array 2 :element-type 'u8  :initial-element 0))
(defparameter *tmio-app-cmd*      (make-array 2 :element-type 'u8  :initial-element 0))

(defun tmio-refresh-live-stat0 (idx)
  (declare (type u8 idx))
  (let* ((port (logand (aref *tmio-portsel* idx) 1))
         (present (if (or (= port 1) (/= idx 0) (= *tmio-sd-inserted* 1)) 1 0))
         (st (logandc2 (aref *tmio-stat0* idx) #x01A0)))
    (declare (type u32 port st) (type u8 present))
    (setf (aref *tmio-stat0* idx)
          (logand (logior st #x0100 (if (= present 1) #x00A0 0)) #xFFFF)))
  nil)

(defun tmio-reset ()
  "Reset both TMIO controllers (preserving any loaded NAND and SD images)."
  (setq *tmio-sd-inserted* 1)
  (dotimes (i 2)
    (setf (aref *tmio-cmd* i) 0
          (aref *tmio-portsel* i) 0
          (aref *tmio-arg0* i) 0
          (aref *tmio-arg1* i) 0
          (aref *tmio-stop* i) 0
          (aref *tmio-blkcnt* i) 1
          (aref *tmio-stat0* i) #x0010 ; CARD_INSERT (bit 4)
          (aref *tmio-stat1* i) 0
          (aref *tmio-mask0* i) #xFFFF
          (aref *tmio-mask1* i) #xFFFF
          (aref *tmio-clkctl* i) 0
          (aref *tmio-blklen* i) 512
          (aref *tmio-option* i) 0
          (aref *tmio-swrst* i) 1
          (aref *tmio-d32-ctl* i) 0
          (aref *tmio-d32-blklen* i) 512
          (aref *tmio-d32-blkcnt* i) 1
          (aref *tmio-data-pos* i) 0
          (aref *tmio-data-rem* i) 0
          (aref *tmio-data-mode* i) 0
          (aref *tmio-data-src* i) 0
          (aref *tmio-app-cmd* i) 0)
    (tmio-refresh-live-stat0 i))
  (dotimes (i 4)
    (setf (aref *tmio-port-rca* i) 1
          (aref *tmio-port-hc* i) 1))
  (dotimes (i 16) (setf (aref *tmio-resp* i) 0))
  (dotimes (i 512) (setf (aref *tmio-aux-buf* i) 0))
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

(defun tmio-sd-clear ()
  "Clear the backed SD card image buffer."
  (dotimes (i *tmio-sd-len*)
    (setf (aref *tmio-sd-buf* i) 0))
  (setq *tmio-sd-len* 0)
  nil)

(defun tmio-sd-write-byte (off val)
  "Write a single byte into the backed SD card image buffer."
  (declare (type u32 off) (type u8 val))
  (when (< off +tmio-sd-max+)
    (setf (aref *tmio-sd-buf* off) val)
    (when (>= off *tmio-sd-len*)
      (setq *tmio-sd-len* (+ off 1))))
  nil)

(defun tmio-load-sd (src len)
  "Copy LEN bytes from flat memory address SRC into the TMIO SD card buffer."
  (declare (type u32 src len))
  (let ((n (if (> len +tmio-sd-max+) +tmio-sd-max+ len)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *tmio-sd-buf* i) (mem-read 8 (wrap 32 (+ src i)))))
    (setq *tmio-sd-len* n)
    n))

(defun tmio-load-sd-file (path len)
  "Load an SD card image file PATH (length LEN) into the TMIO SD buffer; -> bytes or < 0."
  (declare (type u32 path len))
  (let ((stage #x27000000))
    (declare (type u32 stage))
    (let ((rd (lle-load-file path len stage +tmio-sd-max+)))
      (declare (type s64 rd))
      (if (< rd 0)
          rd
          (let ((n (wrap 32 rd)))
            (declare (type u32 n))
            (tmio-load-sd stage n)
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

(defun tmio-sd-set-inserted (inserted)
  "Set SD card presence on TMIO0 port 0 (0=ejected, 1=inserted), firing card-detect IRQ9 #16."
  (declare (type u8 inserted))
  (let ((old *tmio-sd-inserted*)
        (nv  (if (= inserted 0) 0 1)))
    (declare (type u8 old nv))
    (setq *tmio-sd-inserted* nv)
    (cond
      ((and (= old 1) (= nv 0))
       (setf (aref *tmio-stat0* 0)
             (logior (logandc2 (aref *tmio-stat0* 0) #x0010) #x0008)) ; CARD_REMOVE
       (when (and (= (logand (aref *tmio-portsel* 0) 1) 0)
                  (/= (aref *tmio-data-mode* 0) 0))
         (setf (aref *tmio-data-mode* 0) 0
               (aref *tmio-data-rem* 0) 0
               (aref *tmio-data-src* 0) 0
               (aref *tmio-stat1* 0) (logandc2 (aref *tmio-stat1* 0) #x0300)))
       (tmio-refresh-live-stat0 0)
       (tmio-update-irq 0))
      ((and (= old 0) (= nv 1))
       (setf (aref *tmio-stat0* 0)
             (logior (logandc2 (aref *tmio-stat0* 0) #x0008) #x0010)) ; CARD_INSERT
       (tmio-refresh-live-stat0 0)
       (tmio-update-irq 0))
      (t (tmio-refresh-live-stat0 0))))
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

(defun tmio-start-aux-read (idx len)
  (declare (type u8 idx) (type u32 len))
  (setf (aref *tmio-data-mode* idx) 1
        (aref *tmio-data-src* idx) 1
        (aref *tmio-data-pos* idx) 0
        (aref *tmio-data-rem* idx) len
        (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x0004)
        (aref *tmio-stat1* idx)
        (logior (logandc2 (aref *tmio-stat1* idx) #x0200) #x0100)) ; RXRDY
  nil)

(defun tmio-start-transfer (idx mode arg multi-p)
  (declare (type u8 idx mode multi-p) (type u32 arg))
  (let* ((port  (logand (aref *tmio-portsel* idx) 1))
         (slot  (+ (* idx 2) port))
         (hc    (aref *tmio-port-hc* slot))
         (addr  (if (= hc 1) (wrap 32 (* arg 512)) arg))
         (d32-p (logbitp 1 (aref *tmio-d32-ctl* idx)))
         (blen  (if d32-p (aref *tmio-d32-blklen* idx) (aref *tmio-blklen* idx)))
         (bcnt  (if (= multi-p 1)
                    (if (and d32-p (> (aref *tmio-d32-blkcnt* idx) 0))
                        (aref *tmio-d32-blkcnt* idx)
                        (if (> (aref *tmio-blkcnt* idx) 0) (aref *tmio-blkcnt* idx) 1))
                    1))
         (total (wrap 32 (* blen bcnt))))
    (declare (type u32 port slot addr blen bcnt total) (type u8 hc))
    (setf (aref *tmio-data-mode* idx) mode
          (aref *tmio-data-src* idx) 0
          (aref *tmio-data-pos* idx) addr
          (aref *tmio-data-rem* idx) total
          (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x0004)
          (aref *tmio-stat1* idx)
          (if (= mode 1)
              (logior (logandc2 (aref *tmio-stat1* idx) #x0200) #x0100)   ; RXRDY
              (logior (logandc2 (aref *tmio-stat1* idx) #x0100) #x0200)))) ; TXRQ
  nil)

(defun tmio-exec-acmd (idx slot cmd arg)
  (declare (type u8 idx) (type u32 slot cmd arg))
  (case cmd
    (6  (tmio-set-resp32 idx #x00000920 0 0 0))
    (41 (when (/= arg 0)
          (setf (aref *tmio-port-hc* slot) (if (logbitp 30 arg) 1 0)))
        (tmio-set-resp32 idx (if (= (aref *tmio-port-hc* slot) 1) #xC0FF8000 #x80FF8000) 0 0 0))
    (42 (tmio-set-resp32 idx #x00000920 0 0 0))
    (51 (tmio-set-resp32 idx #x00000920 0 0 0)
        (dotimes (i 8) (setf (aref *tmio-aux-buf* i) 0))
        (setf (aref *tmio-aux-buf* 0) #x02
              (aref *tmio-aux-buf* 1) #x35)
        (tmio-start-aux-read idx 8))
    (t  (tmio-set-resp32 idx #x00000920 0 0 0)))
  nil)

(defun tmio-exec-std-cmd (idx port slot cmd arg)
  (declare (type u8 idx) (type u32 port slot cmd arg))
  (case cmd
    (0  (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-rem* idx) 0
              (aref *tmio-data-src* idx) 0
              (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300))
        (tmio-set-resp32 idx 0 0 0 0))
    (1  (when (/= arg 0)
          (setf (aref *tmio-port-hc* slot) (if (logbitp 30 arg) 1 0)))
        (tmio-set-resp32 idx #xC0FF8080 0 0 0))
    (2  (if (= port 0)
            (tmio-set-resp32 idx #x53444843 #x33445300 #x01020304 #x00534430)
            (tmio-set-resp32 idx #x12345678 #x9ABCDEF0 #x004E414E #x44334453)))
    (3  (if (= port 0)
            (progn
              (setf (aref *tmio-port-rca* slot) #x1234)
              (tmio-set-resp32 idx (ash #x1234 16) 0 0 0))
            (let* ((hi (logand (ash arg -16) #xFFFF))
                   (rca (if (= hi 0) 1 hi)))
              (declare (type u32 hi rca))
              (setf (aref *tmio-port-rca* slot) (logand rca #xFFFF))
              (tmio-set-resp32 idx (ash rca 16) 0 0 0))))
    (6  (tmio-set-resp32 idx #x00000900 0 0 0)
        (when (= port 0)
          (dotimes (i 64) (setf (aref *tmio-aux-buf* i) 0))
          (setf (aref *tmio-aux-buf* 0) #x00
                (aref *tmio-aux-buf* 1) #x01
                (aref *tmio-aux-buf* 13) #x03
                (aref *tmio-aux-buf* 16) (logand arg #xF))
          (tmio-start-aux-read idx 64)))
    (7  (tmio-set-resp32 idx #x00000900 0 0 0))
    (8  (if (= port 0)
            (tmio-set-resp32 idx (logand arg #xFFF) 0 0 0)
            (let* ((nsec (ash (+ *tmio-nand-len* 511) -9))
                   (scnt (if (> nsec 2048) nsec 2048)))
              (declare (type u32 nsec scnt))
              (tmio-set-resp32 idx #x00000900 0 0 0)
              (dotimes (i 512) (setf (aref *tmio-aux-buf* i) 0))
              (setf (aref *tmio-aux-buf* 192) 5
                    (aref *tmio-aux-buf* 196) #x07
                    (aref *tmio-aux-buf* 212) (logand scnt #xFF)
                    (aref *tmio-aux-buf* 213) (logand (ash scnt -8) #xFF)
                    (aref *tmio-aux-buf* 214) (logand (ash scnt -16) #xFF)
                    (aref *tmio-aux-buf* 215) (logand (ash scnt -24) #xFF))
              (tmio-start-aux-read idx 512))))
    (9  (if (= port 1)
            (tmio-set-resp32 idx #x005F0000 #x01234567 #x89ABCDEF #x00000000)
            (let* ((nsec (ash (+ *tmio-sd-len* 511) -9))
                   (sectors (if (> nsec 2048) nsec 2048))
                   (raw-csize (- (ash sectors -10) 1))
                   (csize (if (> raw-csize 1) raw-csize 1))
                   (r1 (logior (ash (logand csize #x3FFFFF) 8) #x7F)))
              (declare (type u32 nsec sectors raw-csize csize r1))
              (tmio-set-resp32 idx #x0A400000 r1 #x325B5900 #x00400E00))))
    (12 (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-rem* idx) 0
              (aref *tmio-data-src* idx) 0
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
    (55 (setf (aref *tmio-app-cmd* idx) 1)
        (tmio-set-resp32 idx #x00000920 0 0 0))
    (t  (tmio-set-resp32 idx #x00000900 0 0 0)))
  nil)

(defun tmio-exec-cmd (idx raw-cmd)
  (declare (type u8 idx) (type u32 raw-cmd))
  (let* ((cmd  (logand raw-cmd #x3F))
         (port (logand (aref *tmio-portsel* idx) 1))
         (slot (+ (* idx 2) port))
         (arg  (logior (aref *tmio-arg0* idx) (ash (aref *tmio-arg1* idx) 16))))
    (declare (type u32 cmd port slot arg))
    (if (and (= idx 0) (= port 0) (= *tmio-sd-inserted* 0))
        (progn
          (setf (aref *tmio-app-cmd* idx) 0
                (aref *tmio-stat1* idx) (logior (aref *tmio-stat1* idx) #x0040)) ; CMD_TIMEOUT
          (tmio-update-irq idx))
        (let ((acmd-p (if (or (logbitp 6 raw-cmd) (= (aref *tmio-app-cmd* idx) 1)) 1 0)))
          (declare (type u8 acmd-p))
          (setf (aref *tmio-app-cmd* idx) 0)
          (if (= acmd-p 1)
              (tmio-exec-acmd idx slot cmd arg)
              (tmio-exec-std-cmd idx port slot cmd arg))
          (setf (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0001)) ; CMD_RESP_END
          (tmio-update-irq idx))))
  nil)

(defun tmio-fifo-read-byte (idx)
  (declare (type u8 idx))
  (if (and (= (aref *tmio-data-mode* idx) 1)
           (> (aref *tmio-data-rem* idx) 0))
      (let* ((pos  (aref *tmio-data-pos* idx))
             (src  (aref *tmio-data-src* idx))
             (port (logand (aref *tmio-portsel* idx) 1))
             (b    (cond
                     ((= src 1)  (if (< pos 512) (aref *tmio-aux-buf* pos) 0))
                     ((= port 0) (if (< pos +tmio-sd-max+) (aref *tmio-sd-buf* pos) 0))
                     (t          (if (< pos +tmio-nand-max+) (aref *tmio-nand-buf* pos) 0)))))
        (declare (type u32 pos port) (type u8 src b))
        (setf (aref *tmio-data-pos* idx) (+ pos 1)
              (aref *tmio-data-rem* idx) (- (aref *tmio-data-rem* idx) 1))
        (when (= (aref *tmio-data-rem* idx) 0)
          (setf (aref *tmio-data-mode* idx) 0
                (aref *tmio-data-src* idx) 0
                (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0100)
                (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
          (tmio-update-irq idx))
        b)
      0))

(defun tmio-fifo-write-byte (idx b)
  (declare (type u8 idx b))
  (when (and (= (aref *tmio-data-mode* idx) 2)
             (> (aref *tmio-data-rem* idx) 0))
    (let ((pos  (aref *tmio-data-pos* idx))
          (port (logand (aref *tmio-portsel* idx) 1)))
      (declare (type u32 pos port))
      (if (= port 0)
          (when (< pos +tmio-sd-max+)
            (setf (aref *tmio-sd-buf* pos) b)
            (when (>= pos *tmio-sd-len*)
              (setq *tmio-sd-len* (+ pos 1))))
          (when (< pos +tmio-nand-max+)
            (setf (aref *tmio-nand-buf* pos) b)
            (when (>= pos *tmio-nand-len*)
              (setq *tmio-nand-len* (+ pos 1)))))
      (setf (aref *tmio-data-pos* idx) (+ pos 1)
            (aref *tmio-data-rem* idx) (- (aref *tmio-data-rem* idx) 1))
      (when (= (aref *tmio-data-rem* idx) 0)
        (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-src* idx) 0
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
    ((= off #xE0) (aref *tmio-swrst* idx))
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
      ((= off #x02)
       (setf (aref *tmio-portsel* idx) v)
       (tmio-refresh-live-stat0 idx))
      ((= off #x04) (setf (aref *tmio-arg0* idx) v))
      ((= off #x06) (setf (aref *tmio-arg1* idx) v))
      ((= off #x08)
       (setf (aref *tmio-stop* idx) (logand v #x0100))
       (when (and (logbitp 0 v) (/= (aref *tmio-data-mode* idx) 0))
         (setf (aref *tmio-data-mode* idx) 0
               (aref *tmio-data-rem* idx) 0
               (aref *tmio-data-src* idx) 0
               (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)
               (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
         (tmio-update-irq idx)))
      ((= off #x0A) (setf (aref *tmio-blkcnt* idx) v))
      ((= off #x1C)
       (setf (aref *tmio-stat0* idx) (logand (aref *tmio-stat0* idx) v))
       (tmio-refresh-live-stat0 idx))
      ((= off #x1E) (setf (aref *tmio-stat1* idx) (logand (aref *tmio-stat1* idx) v)))
      ((= off #x20) (setf (aref *tmio-mask0* idx) v) (tmio-update-irq idx))
      ((= off #x22) (setf (aref *tmio-mask1* idx) v) (tmio-update-irq idx))
      ((= off #x24) (setf (aref *tmio-clkctl* idx) v))
      ((= off #x26) (setf (aref *tmio-blklen* idx) v))
      ((= off #x28) (setf (aref *tmio-option* idx) v))
      ((= off #x30)
       (tmio-fifo-write-byte idx (logand v #xFF))
       (tmio-fifo-write-byte idx (logand (ash v -8) #xFF)))
      ((= off #xE0)
       (setf (aref *tmio-swrst* idx) v)
       (when (= (logand v 1) 0)
         (setf (aref *tmio-data-mode* idx) 0
               (aref *tmio-data-rem* idx) 0
               (aref *tmio-data-src* idx) 0
               (aref *tmio-app-cmd* idx) 0
               (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0340)
               (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x001D))
         (tmio-refresh-live-stat0 idx)))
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
