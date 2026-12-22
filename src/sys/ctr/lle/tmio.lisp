;;;; tmio.lisp - Nintendo 3DS TMIO SDMMC/eMMC/SDIO controllers (#x10006000, #x10007000, #x10122000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (notinline ndma-pump))

(defconstant +tmio-nand-max+ #x100000) ; 1 MiB static backing buffer (2048 x 512B sectors)
(defconstant +tmio-sd-max+   #x100000) ; 1 MiB static SD card backing buffer

(declaim (type (simple-array u8 (#x100000)) *tmio-nand-buf* *tmio-sd-buf*)
         (type u32 *tmio-nand-len* *tmio-sd-len*)
         (type s32 *tmio-nand-fh* *tmio-sd-fh*)
         (type u8 *tmio-nand-rw* *tmio-sd-rw* *tmio-sd-inserted*)
         (type u64 *tmio-nand-size* *tmio-sd-size*)
         (type (simple-array u8 (512)) *tmio-aux-buf* *sdio-cccr* *sdio-fbr1* *sdio-fn1*)
         (type (simple-array u8 (1536)) *tmio-sec-buf*)
         (type (simple-array u64 (3)) *tmio-data-pos* *tmio-sec-lba*)
         (type (simple-array u8 (3)) *tmio-sec-valid* *tmio-sec-dirty* *tmio-sec-port*)
         (type (simple-array u16 (3)) *tmio-cmd* *tmio-portsel* *tmio-arg0* *tmio-arg1*
               *tmio-stop* *tmio-blkcnt* *tmio-stat0* *tmio-stat1*
               *tmio-mask0* *tmio-mask1* *tmio-clkctl* *tmio-blklen* *tmio-option*
               *tmio-err0* *tmio-err1* *tmio-sdio-stat* *tmio-sdio-mask* *tmio-swrst*)
         (type (simple-array u16 (6)) *tmio-port-rca*)
         (type (simple-array u8 (6)) *tmio-port-hc* *tmio-port-state*)
         (type (simple-array u16 (24)) *tmio-resp*)
         (type (simple-array u32 (3)) *tmio-d32-ctl* *tmio-d32-blklen* *tmio-d32-blkcnt*
               *tmio-data-rem* *tmio-data-blen*)
         (type (simple-array u8 (3)) *tmio-data-mode* *tmio-data-src* *tmio-app-cmd*
               *tmio-data-multi* *tmio-data-d32* *tmio-sdio-fn* *tmio-sdio-inc*))

(defparameter *tmio-nand-buf*     (make-array #x100000 :element-type 'u8 :initial-element 0))
(defparameter *tmio-nand-len*     0)
(defparameter *tmio-nand-fh*      -1)
(defparameter *tmio-nand-rw*      0)
(defparameter *tmio-nand-size*    0)
(defparameter *tmio-sd-buf*       (make-array #x100000 :element-type 'u8 :initial-element 0))
(defparameter *tmio-sd-len*       0)
(defparameter *tmio-sd-fh*        -1)
(defparameter *tmio-sd-rw*        0)
(defparameter *tmio-sd-size*      0)
(defparameter *tmio-sd-inserted*  1)
(defparameter *tmio-aux-buf*      (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *sdio-cccr*         (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *sdio-fbr1*         (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *sdio-fn1*          (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *tmio-sec-buf*      (make-array 1536 :element-type 'u8 :initial-element 0))
(defparameter *tmio-sec-lba*      (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *tmio-sec-valid*    (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-sec-dirty*    (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-sec-port*     (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-cmd*          (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-portsel*      (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg0*         (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-arg1*         (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stop*         (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blkcnt*       (make-array 3 :element-type 'u16 :initial-element 1))
(defparameter *tmio-resp*         (make-array 24 :element-type 'u16 :initial-element 0))
(defparameter *tmio-stat0*        (make-array 3 :element-type 'u16 :initial-element #x01B0))
(defparameter *tmio-stat1*        (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-mask0*        (make-array 3 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-mask1*        (make-array 3 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-clkctl*       (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-blklen*       (make-array 3 :element-type 'u16 :initial-element 512))
(defparameter *tmio-option*       (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-err0*         (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-err1*         (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-sdio-stat*    (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *tmio-sdio-mask*    (make-array 3 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmio-swrst*        (make-array 3 :element-type 'u16 :initial-element 1))
(defparameter *tmio-port-rca*     (make-array 6 :element-type 'u16 :initial-element 1))
(defparameter *tmio-port-hc*      (make-array 6 :element-type 'u8  :initial-element 1))
(defparameter *tmio-port-state*   (make-array 6 :element-type 'u8  :initial-element 4))
(defparameter *tmio-d32-ctl*      (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *tmio-d32-blklen*   (make-array 3 :element-type 'u32 :initial-element 512))
(defparameter *tmio-d32-blkcnt*   (make-array 3 :element-type 'u32 :initial-element 1))
(defparameter *tmio-data-pos*     (make-array 3 :element-type 'u64 :initial-element 0))
(defparameter *tmio-data-rem*     (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *tmio-data-blen*    (make-array 3 :element-type 'u32 :initial-element 512))
(defparameter *tmio-data-mode*    (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-data-src*     (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-app-cmd*      (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-data-multi*   (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-data-d32*     (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-sdio-fn*      (make-array 3 :element-type 'u8  :initial-element 0))
(defparameter *tmio-sdio-inc*     (make-array 3 :element-type 'u8  :initial-element 0))

(defun tmio-read-sector (idx port lba)
  "Load 512-byte sector LBA for PORT (0=SD, 1=eMMC) into controller IDX's sector cache."
  (declare (type u8 idx port) (type u64 lba))
  (let ((base (* idx 512))
        (byte-off (ash lba 9))
        (fh (if (= port 0) *tmio-sd-fh* *tmio-nand-fh*)))
    (declare (type u32 base) (type u64 byte-off) (type s32 fh))
    (if (>= fh 0)
        (let* ((rd (host-file-read (wrap 32 fh) byte-off +tmio-buf+ 512))
               (got (if (> rd 0) (if (< rd 512) (wrap 32 rd) 512) 0)))
          (declare (type s64 rd) (type u32 got))
          (dotimes (i 512)
            (setf (aref *tmio-sec-buf* (+ base i))
                  (if (< i got) (mem-read 8 (+ +tmio-buf+ i)) 0))))
        (let ((limit (if (= port 0) +tmio-sd-max+ +tmio-nand-max+)))
          (declare (type u32 limit))
          (if (>= byte-off limit)
              (dotimes (i 512)
                (setf (aref *tmio-sec-buf* (+ base i)) 0))
              (let ((off32 (wrap 32 byte-off)))
                (declare (type u32 off32))
                (dotimes (i 512)
                  (let ((p (+ off32 i)))
                    (declare (type u32 p))
                    (setf (aref *tmio-sec-buf* (+ base i))
                          (if (< p limit)
                              (if (= port 0) (aref *tmio-sd-buf* p) (aref *tmio-nand-buf* p))
                              0))))))))
    (setf (aref *tmio-sec-lba* idx) lba
          (aref *tmio-sec-port* idx) port
          (aref *tmio-sec-valid* idx) 1
          (aref *tmio-sec-dirty* idx) 0))
  nil)

(defun tmio-write-sector (idx port lba)
  "Flush controller IDX's 512-byte sector cache to PORT (0=SD, 1=eMMC) at sector LBA."
  (declare (type u8 idx port) (type u64 lba))
  (let ((base (* idx 512))
        (byte-off (ash lba 9))
        (fh (if (= port 0) *tmio-sd-fh* *tmio-nand-fh*))
        (rw (if (= port 0) *tmio-sd-rw* *tmio-nand-rw*)))
    (declare (type u32 base) (type u64 byte-off) (type s32 fh) (type u8 rw))
    (if (>= fh 0)
        (when (= rw 1)
          (dotimes (i 512)
            (mem-write 8 (+ +tmio-buf+ i) (aref *tmio-sec-buf* (+ base i))))
          (let ((wr (host-file-write (wrap 32 fh) byte-off +tmio-buf+ 512)))
            (declare (type s64 wr))
            (when (> wr 0)
              (let ((end (+ byte-off (wrap 64 wr))))
                (declare (type u64 end))
                (if (= port 0)
                    (when (> end *tmio-sd-size*) (setq *tmio-sd-size* end))
                    (when (> end *tmio-nand-size*) (setq *tmio-nand-size* end)))))))
        (let ((limit (if (= port 0) +tmio-sd-max+ +tmio-nand-max+)))
          (declare (type u32 limit))
          (when (< byte-off limit)
            (let ((off32 (wrap 32 byte-off)))
              (declare (type u32 off32))
              (dotimes (i 512)
                (let ((p (+ off32 i)))
                  (declare (type u32 p))
                  (when (< p limit)
                    (if (= port 0)
                        (progn
                          (setf (aref *tmio-sd-buf* p) (aref *tmio-sec-buf* (+ base i)))
                          (when (>= p *tmio-sd-len*)
                            (setq *tmio-sd-len* (+ p 1))
                            (when (> *tmio-sd-len* *tmio-sd-size*)
                              (setq *tmio-sd-size* *tmio-sd-len*))))
                        (progn
                          (setf (aref *tmio-nand-buf* p) (aref *tmio-sec-buf* (+ base i)))
                          (when (>= p *tmio-nand-len*)
                            (setq *tmio-nand-len* (+ p 1))
                            (when (> *tmio-nand-len* *tmio-nand-size*)
                              (setq *tmio-nand-size* *tmio-nand-len*))))))))))))
    (setf (aref *tmio-sec-dirty* idx) 0))
  nil)

(defun tmio-cache-flush (idx)
  (declare (type u8 idx))
  (when (and (= (aref *tmio-sec-valid* idx) 1)
             (= (aref *tmio-sec-dirty* idx) 1))
    (tmio-write-sector idx (aref *tmio-sec-port* idx) (aref *tmio-sec-lba* idx)))
  nil)

(defun tmio-cache-invalidate ()
  (dotimes (i 3)
    (setf (aref *tmio-sec-valid* i) 0
          (aref *tmio-sec-dirty* i) 0))
  nil)

(defun tmio-close-nand ()
  "Close any host-file handle backing the TMIO eMMC NAND slot."
  (tmio-cache-invalidate)
  (when (>= *tmio-nand-fh* 0)
    (host-file-close (wrap 32 *tmio-nand-fh*))
    (setq *tmio-nand-fh* -1
          *tmio-nand-rw* 0))
  nil)

(defun tmio-close-sd ()
  "Close any host-file handle backing the TMIO SD card slot."
  (tmio-cache-invalidate)
  (when (>= *tmio-sd-fh* 0)
    (host-file-close (wrap 32 *tmio-sd-fh*))
    (setq *tmio-sd-fh* -1
          *tmio-sd-rw* 0))
  nil)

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
  "Reset all three TMIO controllers (preserving any loaded NAND and SD images)."
  (dotimes (i 3) (tmio-cache-flush i))
  (tmio-cache-invalidate)
  (setq *tmio-sd-inserted* 1)
  (dotimes (i 3)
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
          (aref *tmio-err0* i) 0
          (aref *tmio-err1* i) 0
          (aref *tmio-sdio-stat* i) 0
          (aref *tmio-sdio-mask* i) #xFFFF
          (aref *tmio-swrst* i) 1
          (aref *tmio-d32-ctl* i) 0
          (aref *tmio-d32-blklen* i) 512
          (aref *tmio-d32-blkcnt* i) 1
          (aref *tmio-data-pos* i) 0
          (aref *tmio-data-rem* i) 0
          (aref *tmio-data-blen* i) 512
          (aref *tmio-data-mode* i) 0
          (aref *tmio-data-src* i) 0
          (aref *tmio-app-cmd* i) 0
          (aref *tmio-data-multi* i) 0
          (aref *tmio-data-d32* i) 0
          (aref *tmio-sdio-fn* i) 0
          (aref *tmio-sdio-inc* i) 0)
    (tmio-refresh-live-stat0 i))
  (dotimes (i 6)
    (setf (aref *tmio-port-rca* i) 1
          (aref *tmio-port-hc* i) 1
          (aref *tmio-port-state* i) 4))
  (dotimes (i 24) (setf (aref *tmio-resp* i) 0))
  (dotimes (i 512)
    (setf (aref *tmio-aux-buf* i) 0
          (aref *sdio-cccr* i) 0
          (aref *sdio-fbr1* i) 0
          (aref *sdio-fn1* i) 0))
  (lle-irq11 #x4C 0)
  nil)

(defun tmio-update-irq (idx)
  "Update TMIO IRQ line: idx 0/1 -> ARM9 IRQ 16/18, idx 2 (ARM11 SDIO2) -> GIC SPI #x4C.
   UNVERIFIED: live-console routing of DATA32 FIFO IRQs (bits 11/12) and SDIO2 SPI #x4C polarity."
  (declare (type u8 idx))
  (let* ((en0 (logandc1 (aref *tmio-mask0* idx) #xFFFF))
         (en1 (logandc1 (aref *tmio-mask1* idx) #xFFFF))
         (ctl (aref *tmio-d32-ctl* idx))
         (st1 (aref *tmio-stat1* idx))
         (d32-irq (and (logbitp 1 ctl)
                       (or (and (logbitp 11 ctl) (logbitp 8 st1))
                           (and (logbitp 12 ctl) (logbitp 9 st1)))))
         (sdio-en (logandc1 (aref *tmio-sdio-mask* idx) #xFFFF))
         (active (if (or (/= (logand (aref *tmio-stat0* idx) en0) 0)
                         (/= (logand st1 en1) 0)
                         (/= (logand (aref *tmio-sdio-stat* idx) sdio-en) 0)
                         d32-irq)
                     1
                     0)))
    (declare (type u32 en0 en1 ctl st1 sdio-en) (type u8 active))
    (if (= idx 2)
        (lle-irq11 #x4C active)
        (when (= active 1)
          (lle-irq9 (if (= idx 0) 16 18)))))
  nil)

(defun tmio-dma-ready-p (idx)
  "Return 1 if TMIO controller IDX has DATA32 enabled with active RXRDY/TXRQ data."
  (declare (type u8 idx))
  (if (and (logbitp 1 (aref *tmio-d32-ctl* idx))
           (> (aref *tmio-data-rem* idx) 0)
           (/= (logand (aref *tmio-stat1* idx) #x0300) 0))
      1
      0))

(defun tmio-dma-rem-words (idx)
  "Remaining 32-bit words in active TMIO DATA32 transfer (rounded up)."
  (declare (type u8 idx))
  (ash (+ (aref *tmio-data-rem* idx) 3) -2))

(defun tmio-write-d32-ctl (idx val)
  "Write SD_DATA32_CTL (+0x100): bit 10 CLEAR_FIFO is a self-clearing strobe; bits 8..9 are RO status."
  (declare (type u8 idx) (type u32 val))
  (when (logbitp 10 val)
    (tmio-cache-flush idx)
    (when (/= (aref *tmio-data-mode* idx) 0)
      (let ((port (logand (aref *tmio-portsel* idx) 1)))
        (declare (type u32 port))
        (setf (aref *tmio-port-state* (+ (* idx 2) port)) 4)))
    (setf (aref *tmio-data-mode* idx) 0
          (aref *tmio-data-rem* idx) 0
          (aref *tmio-data-src* idx) 0
          (aref *tmio-data-multi* idx) 0
          (aref *tmio-data-d32* idx) 0
          (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)))
  (setf (aref *tmio-d32-ctl* idx) (logand val #x1802))
  (tmio-update-irq idx)
  (when (= (tmio-dma-ready-p idx) 1)
    (ndma-pump))
  nil)

(defun tmio-sd-set-absent-quiet ()
  "Mark SD slot empty on cold reset without firing a hotplug CARD_REMOVE IRQ."
  (setq *tmio-sd-inserted* 0)
  (setf (aref *tmio-stat0* 0) (logandc2 (aref *tmio-stat0* 0) #x0018))
  (tmio-refresh-live-stat0 0)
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
               (aref *tmio-data-multi* 0) 0
               (aref *tmio-data-d32* 0) 0
               (aref *tmio-port-state* 0) 4
               (aref *tmio-stat1* 0) (logandc2 (aref *tmio-stat1* 0) #x0300)))
       (when (and (= (aref *tmio-sec-valid* 0) 1) (= (aref *tmio-sec-port* 0) 0))
         (setf (aref *tmio-sec-valid* 0) 0
               (aref *tmio-sec-dirty* 0) 0))
       (tmio-refresh-live-stat0 0)
       (tmio-update-irq 0))
      ((and (= old 0) (= nv 1))
       (setf (aref *tmio-stat0* 0)
             (logior (logandc2 (aref *tmio-stat0* 0) #x0008) #x0010)) ; CARD_INSERT
       (tmio-refresh-live-stat0 0)
       (tmio-update-irq 0))
      (t (tmio-refresh-live-stat0 0))))
  nil)

(defun tmio-nand-clear ()
  "Clear the backed eMMC NAND image buffer and close any host-file backing."
  (tmio-close-nand)
  (dotimes (i *tmio-nand-len*)
    (setf (aref *tmio-nand-buf* i) 0))
  (setq *tmio-nand-len* 0
        *tmio-nand-size* 0)
  nil)

(defun tmio-nand-write-byte (off val)
  "Write a single byte into the backed eMMC NAND image buffer."
  (declare (type u32 off) (type u8 val))
  (when (< off +tmio-nand-max+)
    (tmio-cache-invalidate)
    (setf (aref *tmio-nand-buf* off) val)
    (when (>= off *tmio-nand-len*)
      (setq *tmio-nand-len* (+ off 1))
      (when (> *tmio-nand-len* *tmio-nand-size*)
        (setq *tmio-nand-size* *tmio-nand-len*))))
  nil)

(defun tmio-load-nand (src len)
  "Copy LEN bytes from flat memory address SRC into the TMIO eMMC NAND buffer."
  (declare (type u32 src len))
  (tmio-close-nand)
  (let ((n (if (> len +tmio-nand-max+) +tmio-nand-max+ len)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *tmio-nand-buf* i) (mem-read 8 (wrap 32 (+ src i)))))
    (setq *tmio-nand-len* n
          *tmio-nand-size* n)
    n))

(defun tmio-load-nand-file (path len)
  "Attach host file PATH (length LEN) directly to TMIO eMMC NAND (supports >= 2 GiB); -> size or < 0."
  (declare (type u32 path len))
  (let ((fh (host-file-open-rw path len))
        (rw 1))
    (declare (type s32 fh) (type u8 rw))
    (when (< fh 0)
      (setq fh (host-file-open path len)
            rw 0))
    (if (< fh 0)
        fh
        (let ((fsz (host-file-size (wrap 32 fh))))
          (declare (type s64 fsz))
          (if (< fsz 0)
              (progn
                (host-file-close (wrap 32 fh))
                fsz)
              (progn
                (tmio-close-nand)
                (setq *tmio-nand-fh* fh
                      *tmio-nand-rw* rw
                      *tmio-nand-size* (wrap 64 fsz)
                      *tmio-nand-len* (if (> fsz +tmio-nand-max+) +tmio-nand-max+ (wrap 32 fsz)))
                fsz))))))

(defun tmio-sd-clear ()
  "Clear the backed SD card image buffer and close any host-file backing."
  (tmio-close-sd)
  (dotimes (i *tmio-sd-len*)
    (setf (aref *tmio-sd-buf* i) 0))
  (setq *tmio-sd-len* 0
        *tmio-sd-size* 0)
  nil)

(defun tmio-sd-write-byte (off val)
  "Write a single byte into the backed SD card image buffer."
  (declare (type u32 off) (type u8 val))
  (when (< off +tmio-sd-max+)
    (tmio-cache-invalidate)
    (setf (aref *tmio-sd-buf* off) val)
    (when (>= off *tmio-sd-len*)
      (setq *tmio-sd-len* (+ off 1))
      (when (> *tmio-sd-len* *tmio-sd-size*)
        (setq *tmio-sd-size* *tmio-sd-len*))))
  nil)

(defun tmio-load-sd (src len)
  "Copy LEN bytes from flat memory address SRC into the TMIO SD card buffer."
  (declare (type u32 src len))
  (tmio-close-sd)
  (let ((n (if (> len +tmio-sd-max+) +tmio-sd-max+ len)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *tmio-sd-buf* i) (mem-read 8 (wrap 32 (+ src i)))))
    (setq *tmio-sd-len* n
          *tmio-sd-size* n)
    (tmio-sd-set-inserted 1)
    n))

(defun tmio-load-sd-file (path len)
  "Attach host file PATH (length LEN) directly to TMIO SD slot (supports >= 2 GiB); -> size or < 0."
  (declare (type u32 path len))
  (let ((fh (host-file-open-rw path len))
        (rw 1))
    (declare (type s32 fh) (type u8 rw))
    (when (< fh 0)
      (setq fh (host-file-open path len)
            rw 0))
    (if (< fh 0)
        fh
        (let ((fsz (host-file-size (wrap 32 fh))))
          (declare (type s64 fsz))
          (if (< fsz 0)
              (progn
                (host-file-close (wrap 32 fh))
                fsz)
              (progn
                (tmio-close-sd)
                (setq *tmio-sd-fh* fh
                      *tmio-sd-rw* rw
                      *tmio-sd-size* (wrap 64 fsz)
                      *tmio-sd-len* (if (> fsz +tmio-sd-max+) +tmio-sd-max+ (wrap 32 fsz)))
                (tmio-sd-set-inserted 1)
                fsz))))))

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
         (arg64 arg)
         (addr  (if (= hc 1) (ash arg64 9) arg64))
         (d32-p (logbitp 1 (aref *tmio-d32-ctl* idx)))
         (blen  (if d32-p (aref *tmio-d32-blklen* idx) (aref *tmio-blklen* idx)))
         (bcnt  (if (= multi-p 1)
                    (if (and d32-p (> (aref *tmio-d32-blkcnt* idx) 0))
                        (aref *tmio-d32-blkcnt* idx)
                        (if (> (aref *tmio-blkcnt* idx) 0) (aref *tmio-blkcnt* idx) 1))
                    1))
         (total (wrap 32 (* blen bcnt))))
    (declare (type u32 port slot blen bcnt total) (type u64 arg64 addr) (type u8 hc))
    ;; Zero-length block transfer completes immediately with DATA_END without arming RXRDY/TXRQ (UNVERIFIED live HW).
    (if (= total 0)
        (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-src* idx) 0
              (aref *tmio-data-pos* idx) addr
              (aref *tmio-data-rem* idx) 0
              (aref *tmio-data-blen* idx) 0
              (aref *tmio-data-multi* idx) 0
              (aref *tmio-data-d32* idx) 0
              (aref *tmio-port-state* slot) 4
              (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)
              (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
        (setf (aref *tmio-data-mode* idx) mode
              (aref *tmio-data-src* idx) 0
              (aref *tmio-data-pos* idx) addr
              (aref *tmio-data-rem* idx) total
              (aref *tmio-data-blen* idx) (if (> blen 0) blen 512)
              (aref *tmio-data-multi* idx) multi-p
              (aref *tmio-data-d32* idx) (if d32-p 1 0)
              (aref *tmio-port-state* slot) (if (= mode 1) 5 6)
              (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x0004)
              (aref *tmio-stat1* idx)
              (if (= mode 1)
                  (logior (logandc2 (aref *tmio-stat1* idx) #x0200) #x0100)   ; RXRDY
                  (logior (logandc2 (aref *tmio-stat1* idx) #x0100) #x0200))))) ; TXRQ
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

(defun sdio-reg-read (idx fn addr)
  "Read SDIO Function 0 (CCCR #x00..#xFF, FBR1 #x100..#x1FF) or Function 1 host register on controller IDX.
   UNVERIFIED: live wireless-chip Function 1 / FBR1 register semantics."
  (declare (type u8 idx) (type u32 fn addr))
  (let ((base (if (= idx 2) 256 0))
        (a (logand addr #xFF)))
    (declare (type u32 base a))
    (cond
      ((= fn 0)
       (cond
         ((< addr #x100)
          (case a
            (#x00 #x23) ; CCCR v2.0 / SDIO v2.0
            (#x03 (aref *sdio-cccr* (+ base #x02))) ; I/O Ready mirrors I/O Enable
            (#x08 #x17) ; Card Capability (SMB/LSC/etc., UNVERIFIED)
            (t (aref *sdio-cccr* (+ base a)))))
         ((< addr #x200)
          ;; Function 1 Basic Registers (FBR1 #x100..#x1FF, e.g. #x110/#x111 FN1 block size)
          (aref *sdio-fbr1* (+ base a)))
         (t 0)))
      ((= fn 1)
       (aref *sdio-fn1* (+ base a)))
      (t 0))))

(defun sdio-reg-write (idx fn addr val)
  "Write SDIO Function 0 (CCCR #x00..#xFF, FBR1 #x100..#x1FF) or Function 1 host register on controller IDX."
  (declare (type u8 idx val) (type u32 fn addr))
  (let ((base (if (= idx 2) 256 0))
        (a (logand addr #xFF)))
    (declare (type u32 base a))
    (cond
      ((= fn 0)
       (cond
         ((< addr #x100)
          (cond
            ((or (= a #x00) (= a #x03) (= a #x05) (= a #x08)) nil)
            ((and (= a #x06) (logbitp 3 val))
             ;; CCCR I/O Abort RES bit resets Function 0/FBR1/1 register windows and SDIO IRQ state
             (dotimes (i 256)
               (setf (aref *sdio-cccr* (+ base i)) 0
                     (aref *sdio-fbr1* (+ base i)) 0
                     (aref *sdio-fn1* (+ base i)) 0))
             (setf (aref *tmio-sdio-stat* idx) 0)
             (tmio-update-irq idx))
            ((= a #x04)
             (setf (aref *sdio-cccr* (+ base a)) val)
             (if (and (= (logand val #x03) #x03)
                      (logbitp 1 (aref *sdio-cccr* (+ base #x05))))
                 (setf (aref *tmio-sdio-stat* idx) (logior (aref *tmio-sdio-stat* idx) #x0001))
                 (setf (aref *tmio-sdio-stat* idx) (logandc2 (aref *tmio-sdio-stat* idx) #x0001)))
             (tmio-update-irq idx))
            (t (setf (aref *sdio-cccr* (+ base a)) val))))
         ((< addr #x200)
          ;; FBR1 #x100 is read-only interface code; other FBR1 bytes (e.g. #x110/#x111 block size) are writable.
          (when (/= a #x00)
            (setf (aref *sdio-fbr1* (+ base a)) val)))))
      ((= fn 1)
       (setf (aref *sdio-fn1* (+ base a)) val))))
  nil)

(defun tmio-sdio-raise-irq (idx)
  "Signal SDIO Function 1 interrupt on controller IDX (1=TMIO1, 2=TMIO2); sets CCCR #x05 bit 1
   and latches SDIO_IRQ_STAT (+0x38) bit 0 when CCCR #x04 IENM|IEN1 enabled (UNVERIFIED live TMIO offset/polarity)."
  (declare (type u8 idx))
  (when (or (= idx 1) (= idx 2))
    (let ((base (if (= idx 2) 256 0)))
      (declare (type u32 base))
      (setf (aref *sdio-cccr* (+ base #x05))
            (logior (aref *sdio-cccr* (+ base #x05)) #x02))
      (when (= (logand (aref *sdio-cccr* (+ base #x04)) #x03) #x03)
        (setf (aref *tmio-sdio-stat* idx) (logior (aref *tmio-sdio-stat* idx) #x0001))
        (tmio-update-irq idx))))
  nil)

(defun sdio-exec-cmd53 (idx arg)
  "Start SDIO CMD53 (IO_RW_EXTENDED) FIFO transfer on controller IDX."
  (declare (type u8 idx) (type u32 arg))
  (let* ((rw (if (logbitp 31 arg) 1 0))
         (fn (ldb (byte 3 28) arg))
         (blk-mode (if (logbitp 27 arg) 1 0))
         (inc (if (logbitp 26 arg) 1 0))
         (addr (ldb (byte 17 9) arg))
         (raw-cnt (logand arg #x1FF))
         (cnt (if (= raw-cnt 0) 512 raw-cnt))
         (d32-p (if (logbitp 1 (aref *tmio-d32-ctl* idx)) 1 0))
         (blen (if (= blk-mode 1)
                   (let* ((b (if (= d32-p 1) (aref *tmio-d32-blklen* idx) (aref *tmio-blklen* idx)))
                          (base (if (= idx 2) 256 0))
                          (fb (if (and (= b 0) (= fn 1))
                                  (logior (aref *sdio-fbr1* (+ base #x10))
                                          (ash (aref *sdio-fbr1* (+ base #x11)) 8))
                                  b)))
                     (declare (type u32 b base fb))
                     (if (= fb 0) 512 fb))
                   1))
         (total (min (* cnt blen) 65536)))
    (declare (type u8 rw blk-mode inc d32-p) (type u32 fn addr raw-cnt cnt blen total))
    (setf (aref *tmio-data-mode* idx) (if (= rw 1) 2 1)
          (aref *tmio-data-src* idx) 2
          (aref *tmio-sdio-fn* idx) (wrap 8 fn)
          (aref *tmio-sdio-inc* idx) inc
          (aref *tmio-data-pos* idx) addr
          (aref *tmio-data-rem* idx) total
          (aref *tmio-data-blen* idx) blen
          (aref *tmio-data-multi* idx) blk-mode
          (aref *tmio-data-d32* idx) d32-p
          (aref *tmio-stat1* idx)
          (logior (logandc2 (aref *tmio-stat1* idx) #x0300)
                  (if (= rw 1) #x0200 #x0100))
          (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x0004))
    (tmio-set-resp32 idx #x1000 0 0 0))
  nil)

(defun tmio-exec-std-cmd (idx port slot cmd arg)
  (declare (type u8 idx) (type u32 port slot cmd arg))
  (case cmd
    (0  (tmio-cache-flush idx)
        (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-rem* idx) 0
              (aref *tmio-data-src* idx) 0
              (aref *tmio-data-multi* idx) 0
              (aref *tmio-data-d32* idx) 0
              (aref *tmio-port-state* slot) 0
              (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300))
        (tmio-set-resp32 idx 0 0 0 0))
    (1  (when (/= arg 0)
          (setf (aref *tmio-port-hc* slot) (if (logbitp 30 arg) 1 0)))
        (tmio-set-resp32 idx #xC0FF8080 0 0 0))
    (2  (if (= port 0)
            (tmio-set-resp32 idx #x53444843 #x33445300 #x01020304 #x00534430)
            (tmio-set-resp32 idx #x12345678 #x9ABCDEF0 #x004E414E #x44334453)))
    (3  (setf (aref *tmio-port-state* slot) 3)
        (if (= port 0)
            (progn
              (setf (aref *tmio-port-rca* slot) #x1234)
              (tmio-set-resp32 idx (ash #x1234 16) 0 0 0))
            (let* ((hi (logand (ash arg -16) #xFFFF))
                   (rca (if (= hi 0) 1 hi)))
              (declare (type u32 hi rca))
              (setf (aref *tmio-port-rca* slot) (logand rca #xFFFF))
              (tmio-set-resp32 idx (ash rca 16) 0 0 0))))
    (5  (if (>= idx 1)
            ;; SDIO IO_SEND_OP_COND R4: IORDY=1, 1 I/O func, OCR=#xFF8000 (UNVERIFIED live OCR)
            (tmio-set-resp32 idx #x90FF8000 0 0 0)
            (tmio-set-resp32 idx 0 0 0 0)))
    (6  (tmio-set-resp32 idx #x00000900 0 0 0)
        (when (= port 0)
          (dotimes (i 64) (setf (aref *tmio-aux-buf* i) 0))
          (setf (aref *tmio-aux-buf* 0) #x00
                (aref *tmio-aux-buf* 1) #x01
                (aref *tmio-aux-buf* 13) #x03
                (aref *tmio-aux-buf* 16) (logand arg #xF))
          (tmio-start-aux-read idx 64)))
    (7  (setf (aref *tmio-port-state* slot) (if (= (logand (ash arg -16) #xFFFF) 0) 3 4))
        (tmio-set-resp32 idx #x00000900 0 0 0))
    (8  (if (= port 0)
            (tmio-set-resp32 idx (logand arg #xFFF) 0 0 0)
            (let* ((nsec (ash (+ *tmio-nand-size* 511) -9))
                   (scnt (if (> nsec 2048) (wrap 32 nsec) 2048)))
              (declare (type u64 nsec) (type u32 scnt))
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
            (let* ((nsec (ash (+ *tmio-sd-size* 511) -9))
                   (sectors (if (> nsec 2048) nsec 2048))
                   (raw-csize (- (ash sectors -10) 1))
                   (csize (if (> raw-csize 1) (wrap 32 raw-csize) 1))
                   (r1 (logior (ash (logand csize #x3FFFFF) 8) #x7F)))
              (declare (type u64 nsec sectors raw-csize) (type u32 csize r1))
              (tmio-set-resp32 idx #x0A400000 r1 #x325B5900 #x00400E00))))
    (12 (tmio-cache-flush idx)
        (setf (aref *tmio-data-mode* idx) 0
              (aref *tmio-data-rem* idx) 0
              (aref *tmio-data-src* idx) 0
              (aref *tmio-data-multi* idx) 0
              (aref *tmio-data-d32* idx) 0
              (aref *tmio-port-state* slot) 4
              (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)
              (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
        (tmio-set-resp32 idx #x00000900 0 0 0))
    (13 (tmio-set-resp32 idx (logior (ash (aref *tmio-port-state* slot) 9) #x100) 0 0 0))
    (16 (setf (aref *tmio-blklen* idx) (logand (if (= arg 0) 512 arg) #xFFFF))
        (tmio-set-resp32 idx #x00000900 0 0 0))
    (17 (tmio-set-resp32 idx #x00000900 0 0 0)
        (tmio-start-transfer idx 1 arg 0))
    (18 (tmio-set-resp32 idx #x00000900 0 0 0)
        (tmio-start-transfer idx 1 arg 1))
    (23 ;; CMD23 SET_BLOCK_COUNT: latch pre-defined multi-block count (UNVERIFIED live SDHC/eMMC interaction).
        (let ((cnt (logand arg #xFFFF)))
          (declare (type u16 cnt))
          (setf (aref *tmio-blkcnt* idx) cnt)
          (when (logbitp 1 (aref *tmio-d32-ctl* idx))
            (setf (aref *tmio-d32-blkcnt* idx) cnt)))
        (tmio-set-resp32 idx (logior (ash (aref *tmio-port-state* slot) 9) #x100) 0 0 0))
    (24 (tmio-set-resp32 idx #x00000900 0 0 0)
        (tmio-start-transfer idx 2 arg 0))
    (25 (tmio-set-resp32 idx #x00000900 0 0 0)
        (tmio-start-transfer idx 2 arg 1))
    (52 (if (>= idx 1)
            (let* ((rw (if (logbitp 31 arg) 1 0))
                   (fn (ldb (byte 3 28) arg))
                   (raw-flag (if (logbitp 27 arg) 1 0))
                   (addr (ldb (byte 17 9) arg))
                   (wdata (logand arg #xFF))
                   (rdata 0))
              (declare (type u8 rw raw-flag wdata rdata) (type u32 fn addr))
              (if (= rw 1)
                  (progn
                    (sdio-reg-write idx fn addr wdata)
                    (setq rdata (if (= raw-flag 1) (sdio-reg-read idx fn addr) wdata)))
                  (setq rdata (sdio-reg-read idx fn addr)))
              (tmio-set-resp32 idx (logior #x1000 rdata) 0 0 0))
            (tmio-set-resp32 idx #x00000900 0 0 0)))
    (53 (if (>= idx 1)
            (sdio-exec-cmd53 idx arg)
            (tmio-set-resp32 idx #x00000900 0 0 0)))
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
                (aref *tmio-err1* idx) (logior (aref *tmio-err1* idx) #x0040)
                (aref *tmio-stat1* idx) (logior (aref *tmio-stat1* idx) #x0040)) ; CMD_TIMEOUT
          (tmio-update-irq idx))
        (let ((acmd-p (if (or (logbitp 6 raw-cmd) (= (aref *tmio-app-cmd* idx) 1)) 1 0)))
          (declare (type u8 acmd-p))
          (setf (aref *tmio-app-cmd* idx) 0)
          (if (= acmd-p 1)
              (tmio-exec-acmd idx slot cmd arg)
              (tmio-exec-std-cmd idx port slot cmd arg))
          (setf (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0001)) ; CMD_RESP_END
          (tmio-update-irq idx)
          (when (= (tmio-dma-ready-p idx) 1)
            (ndma-pump)))))
  nil)

(defun tmio-on-block-done (idx rem)
  "Decrement multi-block SD_BLKCNT / SD_DATA32_BLKCNT at each block boundary (UNVERIFIED live latch timing)."
  (declare (type u8 idx) (type u32 rem))
  (let ((blen (aref *tmio-data-blen* idx)))
    (declare (type u32 blen))
    (when (and (= (aref *tmio-data-multi* idx) 1)
               (> blen 0)
               (= (mod rem blen) 0))
      (when (and (= (aref *tmio-data-d32* idx) 1)
                 (> (aref *tmio-d32-blkcnt* idx) 0))
        (setf (aref *tmio-d32-blkcnt* idx) (- (aref *tmio-d32-blkcnt* idx) 1)))
      (when (and (or (= (aref *tmio-data-d32* idx) 0)
                     (logbitp 8 (aref *tmio-stop* idx)))
                 (> (aref *tmio-blkcnt* idx) 0))
        (setf (aref *tmio-blkcnt* idx) (- (aref *tmio-blkcnt* idx) 1)))))
  nil)

(defun tmio-fifo-read-byte (idx)
  (declare (type u8 idx))
  (if (and (= (aref *tmio-data-mode* idx) 1)
           (> (aref *tmio-data-rem* idx) 0))
      (let* ((pos  (aref *tmio-data-pos* idx))
             (src  (aref *tmio-data-src* idx))
             (port (wrap 8 (logand (aref *tmio-portsel* idx) 1)))
             (b    0))
        (declare (type u64 pos) (type u8 src port b))
        (cond
          ((= src 1)
           (setq b (if (< pos 512) (aref *tmio-aux-buf* (wrap 32 pos)) 0)))
          ((= src 2)
           (setq b (sdio-reg-read idx (aref *tmio-sdio-fn* idx) (wrap 32 pos))))
          (t
           (let ((lba  (ash pos -9))
                 (boff (logand (wrap 32 pos) 511)))
             (declare (type u64 lba) (type u32 boff))
             (when (or (/= (aref *tmio-sec-valid* idx) 1)
                       (/= (aref *tmio-sec-port* idx) port)
                       (/= (aref *tmio-sec-lba* idx) lba))
               (tmio-cache-flush idx)
               (tmio-read-sector idx port lba))
             (setq b (aref *tmio-sec-buf* (+ (* idx 512) boff))))))
        (let ((next-pos (if (and (= src 2) (= (aref *tmio-sdio-inc* idx) 0))
                            pos
                            (+ pos 1)))
              (next-rem (- (aref *tmio-data-rem* idx) 1)))
          (declare (type u64 next-pos) (type u32 next-rem))
          (setf (aref *tmio-data-pos* idx) next-pos
                (aref *tmio-data-rem* idx) next-rem)
          (when (/= src 1)
            (tmio-on-block-done idx next-rem))
          (when (= next-rem 0)
            (setf (aref *tmio-data-mode* idx) 0
                  (aref *tmio-data-src* idx) 0
                  (aref *tmio-data-multi* idx) 0
                  (aref *tmio-data-d32* idx) 0
                  (aref *tmio-port-state* (+ (* idx 2) port)) 4
                  (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0100)
                  (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
            (tmio-update-irq idx)))
        b)
      (progn
        ;; FIFO underrun when reading without active RX transfer (UNVERIFIED exact CTR err1/stat1 bit).
        (setf (aref *tmio-err1* idx) (logior (aref *tmio-err1* idx) #x0010)
              (aref *tmio-stat1* idx) (logior (aref *tmio-stat1* idx) #x0010))
        (tmio-update-irq idx)
        0)))

(defun tmio-fifo-write-byte (idx b)
  (declare (type u8 idx b))
  (if (and (= (aref *tmio-data-mode* idx) 2)
           (> (aref *tmio-data-rem* idx) 0))
      (let* ((pos  (aref *tmio-data-pos* idx))
             (src  (aref *tmio-data-src* idx))
             (port (wrap 8 (logand (aref *tmio-portsel* idx) 1)))
             (lba  (ash pos -9))
             (boff (logand (wrap 32 pos) 511)))
        (declare (type u64 pos lba) (type u8 src port) (type u32 boff))
        (if (= src 2)
            (sdio-reg-write idx (aref *tmio-sdio-fn* idx) (wrap 32 pos) b)
            (progn
              (when (or (/= (aref *tmio-sec-valid* idx) 1)
                        (/= (aref *tmio-sec-port* idx) port)
                        (/= (aref *tmio-sec-lba* idx) lba))
                (tmio-cache-flush idx)
                (tmio-read-sector idx port lba))
              (setf (aref *tmio-sec-buf* (+ (* idx 512) boff)) b
                    (aref *tmio-sec-dirty* idx) 1)))
        (let ((next-pos (if (and (= src 2) (= (aref *tmio-sdio-inc* idx) 0))
                            pos
                            (+ pos 1)))
              (next-rem (- (aref *tmio-data-rem* idx) 1)))
          (declare (type u64 next-pos) (type u32 next-rem))
          (setf (aref *tmio-data-pos* idx) next-pos
                (aref *tmio-data-rem* idx) next-rem)
          (when (and (/= src 2) (or (= (logand (wrap 32 next-pos) 511) 0) (= next-rem 0)))
            (tmio-write-sector idx port lba))
          (tmio-on-block-done idx next-rem)
          (when (= next-rem 0)
            (setf (aref *tmio-data-mode* idx) 0
                  (aref *tmio-data-src* idx) 0
                  (aref *tmio-data-multi* idx) 0
                  (aref *tmio-data-d32* idx) 0
                  (aref *tmio-port-state* (+ (* idx 2) port)) 4
                  (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0200)
                  (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
            (tmio-update-irq idx))))
      (progn
        ;; FIFO overrun when writing without active TX transfer (UNVERIFIED exact CTR err1/stat1 bit).
        (setf (aref *tmio-err1* idx) (logior (aref *tmio-err1* idx) #x0020)
              (aref *tmio-stat1* idx) (logior (aref *tmio-stat1* idx) #x0020))
        (tmio-update-irq idx)))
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
    ((= off #x34) (aref *tmio-err0* idx))
    ((= off #x36) (aref *tmio-err1* idx))
    ((= off #x38) (aref *tmio-sdio-stat* idx))
    ((= off #x3A) (aref *tmio-sdio-mask* idx))
    ((= off #xE0) (aref *tmio-swrst* idx))
    ((= off #xE2) #x490C) ; SD_VERSION (UNVERIFIED exact CTR silicon revision constant)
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
       (setf (aref *tmio-portsel* idx) (logand v #x0003))
       (tmio-refresh-live-stat0 idx)
       (tmio-update-irq idx))
      ((= off #x04) (setf (aref *tmio-arg0* idx) v))
      ((= off #x06) (setf (aref *tmio-arg1* idx) v))
      ((= off #x08)
       (setf (aref *tmio-stop* idx) (logand v #x0100))
       (when (and (logbitp 0 v) (/= (aref *tmio-data-mode* idx) 0))
         (tmio-cache-flush idx)
         (let ((port (logand (aref *tmio-portsel* idx) 1)))
           (declare (type u32 port))
           (setf (aref *tmio-port-state* (+ (* idx 2) port)) 4))
         (setf (aref *tmio-data-mode* idx) 0
               (aref *tmio-data-rem* idx) 0
               (aref *tmio-data-src* idx) 0
               (aref *tmio-data-multi* idx) 0
               (aref *tmio-data-d32* idx) 0
               (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0300)
               (aref *tmio-stat0* idx) (logior (aref *tmio-stat0* idx) #x0004))
         (tmio-update-irq idx)))
      ((= off #x0A) (setf (aref *tmio-blkcnt* idx) v))
      ((= off #x1C)
       (setf (aref *tmio-stat0* idx) (logand (aref *tmio-stat0* idx) v))
       (tmio-refresh-live-stat0 idx)
       (tmio-update-irq idx))
      ((= off #x1E)
       (setf (aref *tmio-stat1* idx) (logand (aref *tmio-stat1* idx) v))
       (tmio-update-irq idx))
      ((= off #x20) (setf (aref *tmio-mask0* idx) v) (tmio-update-irq idx))
      ((= off #x22) (setf (aref *tmio-mask1* idx) v) (tmio-update-irq idx))
      ((= off #x24) (setf (aref *tmio-clkctl* idx) (logand v #x03FF)))
      ((= off #x26) (setf (aref *tmio-blklen* idx) (logand v #x03FF)))
      ((= off #x28) (setf (aref *tmio-option* idx) (logand v #xC0FF)))
      ((= off #x30)
       (tmio-fifo-write-byte idx (logand v #xFF))
       (tmio-fifo-write-byte idx (logand (ash v -8) #xFF)))
      ((= off #x34) (setf (aref *tmio-err0* idx) (logand (aref *tmio-err0* idx) v)))
      ((= off #x36) (setf (aref *tmio-err1* idx) (logand (aref *tmio-err1* idx) v)))
      ((= off #x38)
       (setf (aref *tmio-sdio-stat* idx) (logand (aref *tmio-sdio-stat* idx) v))
       (when (and (not (logbitp 0 (aref *tmio-sdio-stat* idx)))
                  (or (= idx 1) (= idx 2)))
         (let ((base (if (= idx 2) 256 0)))
           (declare (type u32 base))
           (setf (aref *sdio-cccr* (+ base #x05))
                 (logandc2 (aref *sdio-cccr* (+ base #x05)) #x02))))
       (tmio-update-irq idx))
      ((= off #x3A)
       (setf (aref *tmio-sdio-mask* idx) v)
       (tmio-update-irq idx))
      ((= off #xE0)
       (setf (aref *tmio-swrst* idx) (logand v #x0001))
       (when (= (logand v 1) 0)
         (tmio-cache-flush idx)
         (setf (aref *tmio-data-mode* idx) 0
               (aref *tmio-data-rem* idx) 0
               (aref *tmio-data-src* idx) 0
               (aref *tmio-data-multi* idx) 0
               (aref *tmio-data-d32* idx) 0
               (aref *tmio-app-cmd* idx) 0
               (aref *tmio-err0* idx) 0
               (aref *tmio-err1* idx) 0
               (aref *tmio-sdio-stat* idx) 0
               (aref *tmio-port-state* (* idx 2)) 4
               (aref *tmio-port-state* (+ (* idx 2) 1)) 4
               (aref *tmio-stat1* idx) (logandc2 (aref *tmio-stat1* idx) #x0370)
               (aref *tmio-stat0* idx) (logandc2 (aref *tmio-stat0* idx) #x001D))
         (when (or (= idx 1) (= idx 2))
           (let ((base (if (= idx 2) 256 0)))
             (declare (type u32 base))
             (setf (aref *sdio-cccr* (+ base #x05))
                   (logandc2 (aref *sdio-cccr* (+ base #x05)) #x02))))
         (tmio-refresh-live-stat0 idx)
         (tmio-update-irq idx)))
      ((= off #x100) (tmio-write-d32-ctl idx v))
      ((= off #x104) (setf (aref *tmio-d32-blklen* idx) (logand v #x03FF)))
      ((= off #x108) (setf (aref *tmio-d32-blkcnt* idx) v))))
  nil)

(defun tmio-read (idx off width)
  (declare (type u8 idx width) (type u32 off))
  (let ((r (logand off #x1FF)))
    (declare (type u32 r))
    (cond
      ((and (>= r #x10C) (< r #x110))
       (if (= width 1)
           (tmio-fifo-read-byte idx)
           (let ((b0 (tmio-fifo-read-byte idx))
                 (b1 (tmio-fifo-read-byte idx))
                 (b2 (if (= width 4) (tmio-fifo-read-byte idx) 0))
                 (b3 (if (= width 4) (tmio-fifo-read-byte idx) 0)))
             (declare (type u8 b0 b1 b2 b3))
             (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))))
      ((= width 1)
       (if (or (= r #x30) (= r #x31))
           (tmio-fifo-read-byte idx)
           (let* ((r16 (logand r #x1FE))
                  (shift (* (logand r 1) 8)))
             (declare (type u32 r16 shift))
             (logand (ash (tmio-read16 idx r16) (- shift)) #xFF))))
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
      ((and (>= r #x10C) (< r #x110))
       (tmio-fifo-write-byte idx (logand val #xFF))
       (when (>= width 2)
         (tmio-fifo-write-byte idx (logand (ash val -8) #xFF)))
       (when (= width 4)
         (tmio-fifo-write-byte idx (logand (ash val -16) #xFF))
         (tmio-fifo-write-byte idx (logand (ash val -24) #xFF))))
      ((= width 1)
       (cond
         ((or (= r #x30) (= r #x31))
          (tmio-fifo-write-byte idx (logand val #xFF)))
         ((= r #x00)
          ;; Split byte-lane write to SD_CMD: stage low byte without executing command until high byte (#x01) or >=16-bit write (UNVERIFIED live HW).
          (setf (aref *tmio-cmd* idx)
                (logior (logand (aref *tmio-cmd* idx) #xFF00)
                        (logand val #xFF))))
         ((= r #xE1)
          ;; Upper-byte write to SD_SWRST (+0xE1) does not touch bit 0 and must not re-trigger soft reset (UNVERIFIED live HW).
          (setf (aref *tmio-swrst* idx)
                (logior (logand (aref *tmio-swrst* idx) #x00FF)
                        (ash (logand val #xFF) 8))))
         (t
          (let* ((r16 (logand r #x1FE))
                 (shift (* (logand r 1) 8))
                 (lmask (ash #xFF shift))
                 (old (tmio-read16 idx r16))
                 (nv (logior (logandc2 old lmask) (ash (logand val #xFF) shift))))
            (declare (type u32 r16 shift lmask old nv))
            (tmio-write16 idx r16 nv)))))
      ((= r #x100) (tmio-write-d32-ctl idx val))
      ((= r #x104) (setf (aref *tmio-d32-blklen* idx) (logand val #x03FF)))
      ((= r #x108) (setf (aref *tmio-d32-blkcnt* idx) (logand val #xFFFF)))
      ((= width 4)
       (tmio-write16 idx r (logand val #xFFFF))
       (tmio-write16 idx (+ r 2) (logand (ash val -16) #xFFFF)))
      (t (tmio-write16 idx r val))))
  nil)
