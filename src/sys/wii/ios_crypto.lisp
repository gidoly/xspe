;;;; ios_crypto.lisp - Wii IOS hardware crypto devices (/dev/aes, /dev/sha).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after ios_fs.lisp and before hollywood.lisp (package :sys.gc).
;;;; Provides:
;;;;   - /dev/aes IOS_IOCTLV #x02 (AES_ENCRYPT) and #x03 (AES_DECRYPT):
;;;;     AES-128-CBC over arbitrary 16-byte-aligned buffers via 4 KiB chunked
;;;;     staging, reusing src/core/crypto/aes-modes.lisp and updating out1
;;;;     with the final ciphertext block as the chaining IV.
;;;;   - /dev/sha IOS_IOCTLV #x00 (SHA_INIT), #x01 (SHA_UPDATE), #x02 (SHA_FINAL):
;;;;     streaming SHA-1 over the 28-byte big-endian IOS context (state[5] +
;;;;     64-bit bit_count), reusing src/core/crypto/sha1.lisp.
;;;;
;;;; Live Wii game behavior: UNVERIFIED (covered by unit test wii_net_crypto).

(in-package :sys.gc)

(defconstant +ios-crypto-buf-size+ 4096) ; 4 KiB staging buffer (multiple of 16 and 64)

;; /dev/aes ioctlv selectors
(defconstant +aes-ioctlv-encrypt+ #x02)
(defconstant +aes-ioctlv-decrypt+ #x03)

;; /dev/sha ioctlv selectors
(defconstant +sha-ioctlv-init+ #x00)
(defconstant +sha-ioctlv-update+ #x01)
(defconstant +sha-ioctlv-final+ #x02)

(declaim (type u32 *ios-crypto-buf* *ios-crypto-said*)
         (type (simple-array (unsigned-byte 8) (16)) *ios-aes-key* *ios-aes-iv*)
         (type (simple-array (unsigned-byte 32) (5)) *ios-sha-h*))

(defparameter *ios-crypto-buf* 0)
(defparameter *ios-crypto-said* 0)
(defparameter *ios-aes-key* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ios-aes-iv* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ios-sha-h* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))

(defun ios-crypto-reset ()
  "reset /dev/aes and /dev/sha state and ensure the 4 KiB staging buffer is allocated"
  (setq *ios-crypto-said* 0)
  (dotimes (i 16)
    (setf (aref *ios-aes-key* i) 0
          (aref *ios-aes-iv* i) 0))
  (dotimes (i 5)
    (setf (aref *ios-sha-h* i) 0))
  (when (= *ios-crypto-buf* 0)
    (setq *ios-crypto-buf* (stage-alloc +ios-crypto-buf-size+)))
  nil)

;;; ---- Hollywood DMA memory hooks (MEM1/MEM2 default; overridden in LLE for Starlet SRAM) ------

(declaim (notinline hw-dma-ram-p hw-dma-read8 hw-dma-write8))

(defun hw-dma-ram-p (pa)
  "true if PA points to DMA-accessible RAM (MEM1 or MEM2 by default)"
  (declare (type u32 pa))
  (or (mem1-p pa 8) (mem2-p pa 8)))

(defun hw-dma-read8 (pa)
  "read 1 byte from DMA-accessible physical address PA"
  (declare (type u32 pa))
  (gc-read8 pa))

(defun hw-dma-write8 (pa val)
  "write 1 byte VAL to DMA-accessible physical address PA"
  (declare (type u32 pa) (type u8 val))
  (gc-write8 pa val)
  nil)

;;; ---- /dev/aes (AES-128-CBC) ------------------------------------------------------------------

(defun ios-aes-run (encrypt-p src-pa dst-pa byte-len)
  "run AES-128-CBC using *IOS-AES-KEY* and *IOS-AES-IV* over BYTE-LEN bytes from SRC-PA to DST-PA;
updates *IOS-AES-IV* with final chaining IV (*AES-IV*)"
  (declare (type u32 encrypt-p src-pa dst-pa byte-len))
  (when (= *ios-crypto-buf* 0)
    (setq *ios-crypto-buf* (stage-alloc +ios-crypto-buf-size+)))
  (aes-set-key-table *ios-aes-key* 0 128)
  (aes-set-iv-table *ios-aes-iv* 0)
  (let ((done 0))
    (declare (type u32 done))
    (loop while (< done byte-len) do
      (let ((chunk (min (- byte-len done) +ios-crypto-buf-size+)))
        (declare (type u32 chunk))
        (dotimes (i chunk)
          (mem-write 8 (+ *ios-crypto-buf* i) (hw-dma-read8 (wrap 32 (+ src-pa done i)))))
        (if (/= encrypt-p 0)
            (aes-cbc-encrypt *ios-crypto-buf* chunk)
            (aes-cbc-decrypt *ios-crypto-buf* chunk))
        (dotimes (i chunk)
          (hw-dma-write8 (wrap 32 (+ dst-pa done i)) (mem-read 8 (+ *ios-crypto-buf* i))))
        (setq done (+ done chunk)))))
  (dotimes (i 16)
    (setf (aref *ios-aes-iv* i) (aref *aes-iv* i)))
  nil)

(defun ios-aes-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/aes (#x02 encrypt, #x03 decrypt)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (when (and (/= ioctl +aes-ioctlv-encrypt+) (/= ioctl +aes-ioctlv-decrypt+))
    (when (= (logand *ios-crypto-said* 1) 0)
      (setq *ios-crypto-said* (logior *ios-crypto-said* 1))
      (say 1 "wii: /dev/aes IOS_IOCTLV " (hex ioctl 4) " is not implemented"))
    (return-from ios-aes-ioctlv +ipc-einval+))
  (when (or (< in-cnt 2) (< out-cnt 2) (> in-cnt 32) (> out-cnt 32)
            (not (ipc-range-ok vec-pa (* (+ in-cnt out-cnt) 8))))
    (return-from ios-aes-ioctlv +ipc-einval+))
  (let* ((src-pa (ipc-vec-ptr vec-pa 0))
         (src-len (ipc-vec-len vec-pa 0))
         (key-pa (ipc-vec-ptr vec-pa 1))
         (key-len (ipc-vec-len vec-pa 1))
         (dst-pa (ipc-vec-ptr vec-pa in-cnt))
         (dst-len (ipc-vec-len vec-pa in-cnt))
         (iv-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
         (iv-len (ipc-vec-len vec-pa (+ in-cnt 1))))
    (declare (type u32 src-pa src-len key-pa key-len dst-pa dst-len iv-pa iv-len))
    ;; UNVERIFIED exact hardware error code for u32-wrapping /dev/aes IPC pointers
    (when (or (< key-len 16) (not (ipc-range-ok key-pa 16))
              (< iv-len 16) (not (ipc-range-ok iv-pa 16))
              (/= (logand src-len 15) 0)
              (and (> src-len 0)
                   (or (< dst-len src-len)
                       (not (ipc-range-ok src-pa src-len))
                       (not (ipc-range-ok dst-pa src-len)))))
      (return-from ios-aes-ioctlv +ipc-einval+))
    (dotimes (i 16)
      (setf (aref *ios-aes-key* i) (gc-read8 (wrap 32 (+ key-pa i)))
            (aref *ios-aes-iv* i) (gc-read8 (wrap 32 (+ iv-pa i)))))
    (ios-aes-run (if (= ioctl +aes-ioctlv-encrypt+) 1 0) src-pa dst-pa src-len)
    ;; Write back the updated chaining IV (final ciphertext block) into out1
    (dotimes (i 16)
      (gc-write8 (wrap 32 (+ iv-pa i)) (aref *ios-aes-iv* i)))
    +ipc-ok+))

;;; ---- /dev/sha (streaming SHA-1) --------------------------------------------------------------

(defun ios-sha-load-ctx (ctx-pa)
  "load 5-word big-endian SHA-1 state from guest CTX-PA into *IOS-SHA-H*, returning 64-bit bit_count"
  (declare (type u32 ctx-pa))
  (dotimes (i 5)
    (setf (aref *ios-sha-h* i) (gc-read32 (wrap 32 (+ ctx-pa (* i 4))))))
  (logior (ash (the u64 (gc-read32 (wrap 32 (+ ctx-pa 20)))) 32)
          (the u64 (gc-read32 (wrap 32 (+ ctx-pa 24))))))

(defun ios-sha-store-ctx (ctx-pa bits)
  "store *IOS-SHA-H* and 64-bit bit_count BITS into 28-byte big-endian guest context at CTX-PA"
  (declare (type u32 ctx-pa) (type u64 bits))
  (dotimes (i 5)
    (gc-write32 (wrap 32 (+ ctx-pa (* i 4))) (aref *ios-sha-h* i)))
  (gc-write32 (wrap 32 (+ ctx-pa 20)) (wrap 32 (ash bits -32)))
  (gc-write32 (wrap 32 (+ ctx-pa 24)) (wrap 32 bits))
  nil)

(defun ios-sha-compress-guest (src-pa nbytes)
  "compress NBYTES (multiple of 64) from guest physical SRC-PA into *IOS-SHA-H*"
  (declare (type u32 src-pa nbytes))
  (when (= *ios-crypto-buf* 0)
    (setq *ios-crypto-buf* (stage-alloc +ios-crypto-buf-size+)))
  (let ((done 0))
    (declare (type u32 done))
    (loop while (< done nbytes) do
      (let ((chunk (min (- nbytes done) +ios-crypto-buf-size+)))
        (declare (type u32 chunk))
        (dotimes (i chunk)
          (mem-write 8 (+ *ios-crypto-buf* i) (hw-dma-read8 (wrap 32 (+ src-pa done i)))))
        (sha1-blocks *ios-sha-h* *ios-crypto-buf* (ash chunk -6))
        (setq done (+ done chunk)))))
  nil)

(defun ios-sha-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/sha (#x00 init, #x01 update, #x02 final)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  ;; UNVERIFIED exact hardware error code for u32-wrapping /dev/sha IPC pointers
  (when (or (< out-cnt 1) (> in-cnt 32) (> out-cnt 32)
            (not (ipc-range-ok vec-pa (* (+ in-cnt out-cnt) 8))))
    (return-from ios-sha-ioctlv +ipc-einval+))
  (let ((ctx-pa (ipc-vec-ptr vec-pa in-cnt))
        (ctx-len (ipc-vec-len vec-pa in-cnt)))
    (declare (type u32 ctx-pa ctx-len))
    (when (or (< ctx-len 28) (not (ipc-range-ok ctx-pa 28)))
      (return-from ios-sha-ioctlv +ipc-einval+))
    (case ioctl
      (#x00                             ; SHA_INIT
       (sha1-init *ios-sha-h*)
       (ios-sha-store-ctx ctx-pa 0)
       +ipc-ok+)
      (#x01                             ; SHA_UPDATE (64-byte blocks)
       (when (< in-cnt 1)
         (return-from ios-sha-ioctlv +ipc-einval+))
       (let ((in-pa (ipc-vec-ptr vec-pa 0))
             (in-len (ipc-vec-len vec-pa 0)))
         (declare (type u32 in-pa in-len))
         (when (and (> in-len 0) (or (not (ipc-range-ok in-pa in-len)) (/= (logand in-len 63) 0)))
           (return-from ios-sha-ioctlv +ipc-einval+))
         (let ((bits (ios-sha-load-ctx ctx-pa)))
           (declare (type u64 bits))
           (when (> in-len 0)
             (ios-sha-compress-guest in-pa in-len))
           (ios-sha-store-ctx ctx-pa (wrap 64 (+ bits (ash (the u64 in-len) 3))))
           +ipc-ok+)))
      (#x02                             ; SHA_FINAL
       (when (< in-cnt 1)
         (return-from ios-sha-ioctlv +ipc-einval+))
       (let ((in-pa (ipc-vec-ptr vec-pa 0))
             (in-len (ipc-vec-len vec-pa 0)))
         (declare (type u32 in-pa in-len))
         (when (and (> in-len 0) (not (ipc-range-ok in-pa in-len)))
           (return-from ios-sha-ioctlv +ipc-einval+))
         ;; UNVERIFIED exact hardware error code for short or u32-wrapping SHA_FINAL digest pointer
         (when (>= out-cnt 2)
           (let ((dig-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                 (dig-len (ipc-vec-len vec-pa (+ in-cnt 1))))
             (declare (type u32 dig-pa dig-len))
             (when (and (> dig-len 0) (or (< dig-len 20) (not (ipc-range-ok dig-pa 20))))
               (return-from ios-sha-ioctlv +ipc-einval+))))
         (when (= *ios-crypto-buf* 0)
           (setq *ios-crypto-buf* (stage-alloc +ios-crypto-buf-size+)))
         (let* ((bits (ios-sha-load-ctx ctx-pa))
                (whole (logand in-len #xFFFFFFC0))
                (left (logand in-len 63))
                (total-bits (wrap 64 (+ bits (ash (the u64 in-len) 3))))
                (pad-blocks (if (< left 56) 1 2)))
           (declare (type u64 bits total-bits) (type u32 whole left pad-blocks))
           (when (> whole 0)
             (ios-sha-compress-guest in-pa whole))
           (dotimes (i 128)
             (mem-write 8 (+ *ios-crypto-buf* i) 0))
           (dotimes (i left)
             (mem-write 8 (+ *ios-crypto-buf* i) (hw-dma-read8 (wrap 32 (+ in-pa whole i)))))
           (mem-write 8 (+ *ios-crypto-buf* left) #x80)
           (dotimes (i 8)
             (mem-write 8 (- (+ *ios-crypto-buf* (* 64 pad-blocks)) 1 i)
                        (ldb (byte 8 (* 8 i)) total-bits)))
           (sha1-blocks *ios-sha-h* *ios-crypto-buf* pad-blocks)
           (ios-sha-store-ctx ctx-pa total-bits)
           (when (>= out-cnt 2)
             (let ((dig-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                   (dig-len (ipc-vec-len vec-pa (+ in-cnt 1))))
               (declare (type u32 dig-pa dig-len))
               (when (and (>= dig-len 20) (ipc-range-ok dig-pa 20))
                 (dotimes (i 5)
                   (gc-write32 (wrap 32 (+ dig-pa (* i 4))) (aref *ios-sha-h* i))))))
           +ipc-ok+)))
      (t
       (when (= (logand *ios-crypto-said* 2) 0)
         (setq *ios-crypto-said* (logior *ios-crypto-said* 2))
         (say 1 "wii: /dev/sha IOS_IOCTLV " (hex ioctl 4) " is not implemented"))
       +ipc-einval+))))
