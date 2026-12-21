;;;; di.lisp - the disc interface: registers, cover status, disc image mounting and DMA reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/DVD/DVDInterface.cpp. The registers
;;;; at 0C006000h (and 0D006000h on Wii), 32 bits each:
;;;;
;;;;   00 DISR       BRK (0), DEINTMASK (1), DEINT (2), TCINTMASK (3),
;;;;                 TCINT (4), BRKINTMASK (5), BRKINT (6); interrupt status
;;;;                 bits are cleared by writing 1
;;;;   04 DICVR      CVR (0: 1 cover open / no disc, 0 cover closed / disc
;;;;                 present, read-only), CVRINTMASK (1), CVRINT (2, W1C)
;;;;   08-10         DICMDBUF0-2 (command words, high byte of 08 is opcode)
;;;;   14 DIMAR      DMA destination physical address (32-byte aligned)
;;;;   18 DILENGTH   DMA length in bytes (32-byte aligned, 0 on completion)
;;;;   1C DICR       TSTART (0), DMA (1), RW (2)
;;;;   20 DIIMMBUF   immediate command result word
;;;;   24 DICFG      drive configuration (read-only: 1)
;;;;
;;;; When no disc is mounted (*DI-FH* < 0), the cover reads open and a command
;;;; (TSTART) is refused and stops the run. When a GameCube disc image
;;;; (.iso/.gcm) is mounted, the cover reads closed and commands execute
;;;; synchronously, raising TCINT/DEINT and PI's DI interrupt line (+INT-DI+):
;;;;   12h INQUIRY        32-byte drive info DMA (model 2001/06/08)
;;;;   A8h READ / READ_ID subcommand 00h reads bytes at DICMDBUF1 << 2 into
;;;;                      DIMAR; subcommand 40h reads the 32-byte disc header
;;;;   ABh SEEK           validates disc offset DICMDBUF1 << 2
;;;;   E0h REQUEST_ERROR  returns (status << 24) | error in DIIMMBUF and clears
;;;;                      the latched error
;;;;   E1h-E4h            audio stream/status/config and stop-motor stubs

(in-package :sys.gc)

(defconstant +di-buf-size+ 4096)
(defconstant +gcm-magic+ #xC2339F3D)
(defconstant +wii-magic+ #x5D1C9EA3)
(defconstant +wii-part-table-off+ #x40000)
(defconstant +wii-cluster-raw+ #x8000)
(defconstant +wii-cluster-hdr+ #x400)
(defconstant +wii-cluster-data+ #x7C00)

(defconstant +di-sr-brk+ #x01)
(defconstant +di-sr-de-mask+ #x02)
(defconstant +di-sr-de-int+ #x04)
(defconstant +di-sr-tc-mask+ #x08)
(defconstant +di-sr-tc-int+ #x10)
(defconstant +di-sr-brk-mask+ #x20)
(defconstant +di-sr-brk-int+ #x40)

(defconstant +di-cvr-open+ #x01)
(defconstant +di-cvr-mask+ #x02)
(defconstant +di-cvr-int+ #x04)

(defconstant +di-err-none+ #x000000)
(defconstant +di-err-invalid-cmd+ #x052000)
(defconstant +di-err-out-of-range+ #x052100)
(defconstant +di-err-invalid-field+ #x052400)

(declaim (type (simple-array (unsigned-byte 32) (10)) *di-regs*)
         (type (simple-array (unsigned-byte 8) (16)) +wii-common-key+ *wii-title-key*)
         (type s32 *di-fh*)
         (type u64 *di-size* *wii-part-off* *wii-part-data-off* *wii-part-data-size* *wii-part-tmd-off*)
         (type u32 *di-buf* *di-hdr-buf* *di-sec-buf* *di-sec-cache* *di-error*
               *wii-part-tmd-size* *wii-title-id-hi* *wii-title-id-lo*)
         (type u8 *di-said* *wii-disc-p* *wii-no-crypt* *wii-part-open*))
(defparameter +wii-common-key+
  (make-array 16 :element-type '(unsigned-byte 8)
              :initial-contents '(#xEB #xE4 #x2A #x22 #x5E #x85 #x93 #xE4
                                  #x48 #xD9 #xC5 #x45 #x73 #x81 #xAA #xF7)))
(defparameter *di-regs* (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *di-fh* -1)                ; open host handle of the mounted disc image, or -1
(defparameter *di-size* 0)               ; size in bytes of the mounted disc image
(defparameter *di-buf* 0)                ; 4 KiB staging buffer for chunked DMA reads
(defparameter *di-hdr-buf* 0)            ; 1088-byte staging buffer for boot.bin and DOL headers
(defparameter *di-sec-buf* 0)            ; 33 KiB (#x8100) staging buffer for Wii cluster decrypt & partition meta
(defparameter *di-sec-cache* #xFFFFFFFF) ; cached Wii cluster index, or FFFFFFFFh
(defparameter *di-error* 0)              ; latched 24-bit drive error for REQUEST_ERROR (E0h)
(defparameter *di-said* 0)               ; 1 once an unknown DI command has been logged
(defparameter *wii-disc-p* 0)            ; 1 when a Wii disc image is mounted
(defparameter *wii-no-crypt* 0)          ; 1 when disc header 61h disables partition encryption
(defparameter *wii-part-open* 0)         ; 1 when a Wii partition is open
(defparameter *wii-part-off* 0)          ; physical disc offset of the open partition
(defparameter *wii-part-data-off* 0)     ; physical disc offset of open partition's data clusters
(defparameter *wii-part-data-size* 0)    ; physical byte size of open partition's data area
(defparameter *wii-part-tmd-off* 0)      ; physical disc offset of open partition's TMD
(defparameter *wii-part-tmd-size* 0)     ; byte size of open partition's TMD
(defparameter *wii-title-key* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wii-title-id-hi* 0)       ; high 32 bits of open partition's Title ID
(defparameter *wii-title-id-lo* 0)       ; low 32 bits of open partition's Title ID

(defun wii-disc-reset ()
  "clear Wii disc and open-partition state"
  (setq *di-sec-cache* #xFFFFFFFF
        *wii-disc-p* 0 *wii-no-crypt* 0 *wii-part-open* 0
        *wii-part-off* 0 *wii-part-data-off* 0 *wii-part-data-size* 0
        *wii-part-tmd-off* 0 *wii-part-tmd-size* 0
        *wii-title-id-hi* 0 *wii-title-id-lo* 0)
  (dotimes (i 16) (setf (aref *wii-title-key* i) 0))
  nil)

(defun di-disc-present-p ()
  "is a disc image currently mounted in the drive?"
  (>= *di-fh* 0))

(defun di-update-irq ()
  "update PI's DI interrupt line from DISR and DICVR"
  (let ((sr (aref *di-regs* 0)) (cvr (aref *di-regs* 1)))
    (declare (type u32 sr cvr))
    (pi-set +int-di+
            (if (or (and (logbitp 2 sr) (logbitp 1 sr))
                    (and (logbitp 4 sr) (logbitp 3 sr))
                    (and (logbitp 6 sr) (logbitp 5 sr))
                    (and (logbitp 2 cvr) (logbitp 1 cvr)))
                1 0)))
  nil)

(defun di-reset ()
  (when (>= *di-fh* 0)
    (host-file-close (wrap 32 *di-fh*))
    (setq *di-fh* -1 *di-size* 0 *rvz-stride* 0))
  (dotimes (i 10) (setf (aref *di-regs* i) 0))
  (setf (aref *di-regs* 1) +di-cvr-open+
        (aref *di-regs* 9) 1)            ; DICFG: hardware default
  (setq *di-error* 0 *di-said* 0)
  (wii-disc-reset)
  (when (= *di-buf* 0) (setq *di-buf* (stage-alloc +di-buf-size+)))
  (when (= *di-hdr-buf* 0) (setq *di-hdr-buf* (stage-alloc #x440)))
  (pi-set +int-di+ 0)
  nil)

(defun di-unmount ()
  "eject any mounted disc image: cover reads open and CVRINT is raised"
  (when (>= *di-fh* 0)
    (host-file-close (wrap 32 *di-fh*))
    (setq *di-fh* -1 *di-size* 0 *rvz-stride* 0))
  (wii-disc-reset)
  (setf (aref *di-regs* 1) (logior (aref *di-regs* 1) +di-cvr-open+ +di-cvr-int+))
  (di-update-irq)
  nil)

(defun di-mount-handle (h size)
  "mount open host file handle H (SIZE bytes) as the inserted disc: cover reads closed"
  (declare (type s32 h) (type u64 size))
  (when (and (>= *di-fh* 0) (/= *di-fh* h))
    (host-file-close (wrap 32 *di-fh*)))
  (setq *di-fh* h *di-size* size *rvz-stride* 0 *di-error* +di-err-none+)
  (wii-disc-reset)
  (when (= *di-hdr-buf* 0) (setq *di-hdr-buf* (stage-alloc #x440)))
  (let ((hu (wrap 32 h)))
    (declare (type u32 hu))
    (when (and (= (host-file-read hu 0 *di-hdr-buf* 4) 4)
               (rvz-magic-p (mem-read 32 *di-hdr-buf*)))
      (setq *di-size* (rvz-open hu size))
      (when (= *di-size* 0)
        (di-unmount)
        (return-from di-mount-handle nil)))
    (when (and (= +gc-wii+ 1)
               (= (di-image-read hu 0 *di-hdr-buf* #x80) #x80)
               (= (mem-read 32 (+ *di-hdr-buf* #x18)) +wii-magic+))
      (setq *wii-disc-p* 1
            *wii-no-crypt* (if (/= (mem-read 8 (+ *di-hdr-buf* #x61)) 0) 1 0))))
  (setf (aref *di-regs* 1) (logandc2 (aref *di-regs* 1) +di-cvr-open+))
  (di-update-irq)
  t)

(defun di-image-read (h off dst len)
  (declare (type u32 h dst len) (type u64 off))
  (if (and (/= *rvz-stride* 0) (= h *di-fh*))
      (rvz-read h off dst len)
      (host-file-read h off dst len)))

(defun di-dma-read-handle (h disc-off mar len)
  "stream LEN bytes from open host file H at DISC-OFF into physical RAM at MAR -> 0 or -1"
  (declare (type u32 h mar len) (type u64 disc-off))
  (when (= *di-buf* 0) (setq *di-buf* (stage-alloc +di-buf-size+)))
  (let ((done 0))
    (declare (type u32 done))
    (loop
      (when (>= done len) (return 0))
      (let* ((chunk (min (- len done) +di-buf-size+))
             (got (di-image-read h (+ disc-off (the u64 done)) *di-buf* chunk)))
        (declare (type u32 chunk) (type s64 got))
        (when (/= got chunk) (return -1))
        (dotimes (i chunk)
          (gc-write8 (+ mar done i) (mem-read 8 (+ *di-buf* i))))
        (setq done (+ done chunk))))))

(defun di-dma-read (disc-off mar len)
  "stream LEN bytes from the mounted disc at DISC-OFF into physical RAM at MAR -> 0 or -1"
  (declare (type u64 disc-off) (type u32 mar len))
  (if (or (< *di-fh* 0) (> disc-off *di-size*) (> len (- *di-size* disc-off)))
      -1
      (di-dma-read-handle (wrap 32 *di-fh*) disc-off mar len)))

;;; ---- Wii encrypted partition table, title-key decryption and cluster streaming --------------

(defun wii-open-partition (part-off)
  "open Wii partition at physical disc offset PART-OFF, decrypt its title key -> 0 or -1"
  (declare (type u64 part-off))
  (when (or (< *di-fh* 0) (> part-off *di-size*) (> #x2C0 (- *di-size* part-off)))
    (return-from wii-open-partition -1))
  (when (= *di-sec-buf* 0) (setq *di-sec-buf* (stage-alloc #x8100)))
  (setq *di-sec-cache* #xFFFFFFFF)
  (let* ((hu (wrap 32 *di-fh*))
         (got (di-image-read hu part-off *di-sec-buf* #x2C0)))
    (declare (type u32 hu) (type s64 got))
    (when (/= got #x2C0) (return-from wii-open-partition -1))
    (let* ((tmd-size (mem-read 32 (+ *di-sec-buf* #x2A4)))
           (tmd-rel (ash (the u64 (mem-read 32 (+ *di-sec-buf* #x2A8))) 2))
           (data-rel (ash (the u64 (mem-read 32 (+ *di-sec-buf* #x2B8))) 2))
           (data-size (ash (the u64 (mem-read 32 (+ *di-sec-buf* #x2BC))) 2))
           (tmd-off (+ part-off tmd-rel))
           (data-off (+ part-off data-rel))
           (iv-ea (+ *di-sec-buf* #x8000))
           (key-ea (+ *di-sec-buf* #x8010)))
      (declare (type u32 tmd-size iv-ea key-ea)
               (type u64 tmd-rel data-rel data-size tmd-off data-off))
      (when (or (= data-size 0) (> data-off *di-size*) (> data-size (- *di-size* data-off)))
        (return-from wii-open-partition -1))
      (when (and (> tmd-size 0) (or (> tmd-off *di-size*) (> (the u64 tmd-size) (- *di-size* tmd-off))))
        (return-from wii-open-partition -1))
      ;; IV = 8-byte Title ID (ticket + 1DCh) followed by 8 zero bytes
      (dotimes (i 8)
        (mem-write 8 (+ iv-ea i) (mem-read 8 (+ *di-sec-buf* #x1DC i)))
        (mem-write 8 (+ iv-ea 8 i) 0))
      ;; Encrypted Title Key (ticket + 1BFh, 16 bytes) decrypted with Wii common key
      (dotimes (i 16)
        (mem-write 8 (+ key-ea i) (mem-read 8 (+ *di-sec-buf* #x1BF i))))
      (aes-set-key-table +wii-common-key+ 0 128)
      (aes-set-iv iv-ea)
      (aes-cbc-decrypt key-ea 16)
      (dotimes (i 16) (setf (aref *wii-title-key* i) (mem-read 8 (+ key-ea i))))
      (setq *wii-title-id-hi* (mem-read 32 (+ *di-sec-buf* #x1DC))
            *wii-title-id-lo* (mem-read 32 (+ *di-sec-buf* #x1E0))
            *wii-part-off* part-off
            *wii-part-tmd-off* tmd-off
            *wii-part-tmd-size* tmd-size
            *wii-part-data-off* data-off
            *wii-part-data-size* data-size
            *wii-part-open* 1
            *di-sec-cache* #xFFFFFFFF)
      0)))

(defun wii-find-data-partition ()
  "scan Wii partition table at 40000h for the first DATA (type 0) partition -> physical offset or 0"
  (when (or (< *di-fh* 0) (< *di-size* (+ +wii-part-table-off+ #x20)))
    (return-from wii-find-data-partition 0))
  (when (= *di-sec-buf* 0) (setq *di-sec-buf* (stage-alloc #x8100)))
  (let* ((hu (wrap 32 *di-fh*))
         (tbl (+ *di-sec-buf* #x8000))
         (ent (+ *di-sec-buf* #x8020)))
    (declare (type u32 hu tbl ent))
    (when (/= (di-image-read hu +wii-part-table-off+ tbl #x20) #x20)
      (return-from wii-find-data-partition 0))
    (dotimes (g 4 0)
      (let* ((cnt (mem-read 32 (+ tbl (* 8 g))))
             (off (ash (the u64 (mem-read 32 (+ tbl (* 8 g) 4))) 2))
             (lim (min cnt 16)))
        (declare (type u32 cnt lim) (type u64 off))
        (dotimes (j lim)
          (let ((eoff (+ off (* (the u64 j) 8))))
            (declare (type u64 eoff))
            (when (and (<= (+ eoff 8) *di-size*)
                       (= (di-image-read hu eoff ent 8) 8))
              (let ((poff (ash (the u64 (mem-read 32 ent)) 2))
                    (ptype (mem-read 32 (+ ent 4))))
                (declare (type u64 poff) (type u32 ptype))
                (when (and (= ptype 0) (>= poff +wii-part-table-off+) (< poff *di-size*))
                  (return-from wii-find-data-partition poff))))))))))

(defun wii-fetch-cluster (cluster)
  "read and decrypt Wii partition cluster CLUSTER into *DI-SEC-BUF* -> 0 or -1"
  (declare (type u32 cluster))
  (when (= *di-sec-cache* cluster) (return-from wii-fetch-cluster 0))
  (when (or (< *di-fh* 0) (= *wii-part-open* 0)) (return-from wii-fetch-cluster -1))
  (when (= *di-sec-buf* 0) (setq *di-sec-buf* (stage-alloc #x8100)))
  (let* ((rel (* (the u64 cluster) +wii-cluster-raw+))
         (raw-off (+ *wii-part-data-off* rel)))
    (declare (type u64 rel raw-off))
    (when (or (> (+ rel +wii-cluster-raw+) *wii-part-data-size*)
              (> (+ raw-off +wii-cluster-raw+) *di-size*))
      (return-from wii-fetch-cluster -1))
    (let ((got (di-image-read (wrap 32 *di-fh*) raw-off *di-sec-buf* +wii-cluster-raw+)))
      (declare (type s64 got))
      (when (/= got +wii-cluster-raw+)
        (setq *di-sec-cache* #xFFFFFFFF)
        (return-from wii-fetch-cluster -1)))
    (when (= *wii-no-crypt* 0)
      ;; IV is raw ciphertext bytes 3D0h..3DFh of the cluster header (before touching hash block)
      (aes-set-key-table *wii-title-key* 0 128)
      (aes-set-iv (+ *di-sec-buf* #x3D0))
      (aes-cbc-decrypt (+ *di-sec-buf* +wii-cluster-hdr+) +wii-cluster-data+))
    (setq *di-sec-cache* cluster)
    0))

(defun wii-part-read (log-off dst len)
  "read LEN decrypted bytes from logical offset LOG-OFF of the open Wii partition into staging DST -> 0 or -1"
  (declare (type u64 log-off) (type u32 dst len))
  (when (or (< *di-fh* 0) (= *wii-part-open* 0)) (return-from wii-part-read -1))
  (let ((done 0))
    (declare (type u32 done))
    (loop
      (when (>= done len) (return 0))
      (let* ((cur (+ log-off (the u64 done)))
             (cluster (wrap 32 (floor cur +wii-cluster-data+)))
             (in-off (wrap 32 (mod cur +wii-cluster-data+)))
             (chunk (min (- len done) (- +wii-cluster-data+ in-off))))
        (declare (type u64 cur) (type u32 cluster in-off chunk))
        (when (/= (wii-fetch-cluster cluster) 0) (return -1))
        (let ((src (+ *di-sec-buf* +wii-cluster-hdr+ in-off)))
          (declare (type u32 src))
          (dotimes (i chunk)
            (mem-write 8 (+ dst done i) (mem-read 8 (+ src i)))))
        (setq done (+ done chunk))))))

(defun wii-part-dma-read (log-off mar len)
  "stream LEN decrypted bytes from logical offset LOG-OFF of the open Wii partition into physical RAM at MAR -> 0 or -1"
  (declare (type u64 log-off) (type u32 mar len))
  (when (or (< *di-fh* 0) (= *wii-part-open* 0)) (return-from wii-part-dma-read -1))
  (let ((done 0))
    (declare (type u32 done))
    (loop
      (when (>= done len) (return 0))
      (let* ((cur (+ log-off (the u64 done)))
             (cluster (wrap 32 (floor cur +wii-cluster-data+)))
             (in-off (wrap 32 (mod cur +wii-cluster-data+)))
             (chunk (min (- len done) (- +wii-cluster-data+ in-off))))
        (declare (type u64 cur) (type u32 cluster in-off chunk))
        (when (/= (wii-fetch-cluster cluster) 0) (return -1))
        (let ((src (+ *di-sec-buf* +wii-cluster-hdr+ in-off)))
          (declare (type u32 src))
          (dotimes (i chunk)
            (gc-write8 (+ mar done i) (mem-read 8 (+ src i)))))
        (setq done (+ done chunk))))))

(defun di-finish-ok ()
  (setf (aref *di-regs* 7) (logandc2 (aref *di-regs* 7) 1)
        (aref *di-regs* 0) (logior (aref *di-regs* 0) +di-sr-tc-int+))
  (setq *di-error* +di-err-none+)
  (di-update-irq)
  nil)

(defun di-finish-err (err)
  (declare (type u32 err))
  (setf (aref *di-regs* 7) (logandc2 (aref *di-regs* 7) 1)
        (aref *di-regs* 0) (logior (aref *di-regs* 0) +di-sr-de-int+))
  (setq *di-error* err)
  (di-update-irq)
  nil)

(defun di-cmd-inquiry (mar dlen)
  "INQUIRY (12h): 32-byte drive info DMA into physical RAM at MAR"
  (declare (type u32 mar dlen))
  (let ((n (if (> dlen 0) (min dlen 32) 32)))
    (declare (type u32 n))
    (dotimes (i 32) (mem-write 8 (+ *di-buf* i) 0))
    (mem-write 32 *di-buf* #x00000002)         ; revision 0, device code 2
    (mem-write 32 (+ *di-buf* 4) #x20010608)   ; drive date 2001-06-08
    (dotimes (i n) (gc-write8 (+ mar i) (mem-read 8 (+ *di-buf* i))))
    (setf (aref *di-regs* 5) (wrap 32 (+ mar n))
          (aref *di-regs* 6) 0))
  (di-finish-ok))

(defun di-exec-cmd ()
  "execute the command in DICMDBUF0-2 when DICR.TSTART is written 1"
  (if (< *di-fh* 0)
      (progn
        (say 0 "di: the command " (hex (aref *di-regs* 2) 8) " " (hex (aref *di-regs* 3) 8) " "
             (hex (aref *di-regs* 4) 8) " is not described (no disc drive): the run stops (pc "
             (hex (wrap 32 (ppu-pc *cpu*)) 8) ")")
        (setq *gc-stop* 3))
      (let* ((cmd0 (aref *di-regs* 2))
             (cmd1 (aref *di-regs* 3))
             (cmd2 (aref *di-regs* 4))
             (mar-mask (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0))
             (mar (logand (aref *di-regs* 5) mar-mask))
             (dlen (aref *di-regs* 6))
             (op (ldb (byte 8 24) cmd0)))
        (declare (type u32 cmd0 cmd1 cmd2 mar-mask mar dlen) (type u8 op))
        (case op
          (#x12 (di-cmd-inquiry mar dlen))
          (#xA8
           (let ((sub (logand cmd0 #xFF)))
             (declare (type u8 sub))
             (cond ((= sub #x00)
                    (let ((disc-off (ash (the u64 cmd1) 2))
                          (n (if (> dlen 0) dlen cmd2)))
                      (declare (type u64 disc-off) (type u32 n))
                      (if (= (di-dma-read disc-off mar n) 0)
                          (progn
                            (setf (aref *di-regs* 5) (wrap 32 (+ mar n))
                                  (aref *di-regs* 6) 0)
                            (di-finish-ok))
                          (di-finish-err +di-err-out-of-range+))))
                   ((= sub #x40)
                    (let ((n (if (> dlen 0) (min dlen #x20) #x20)))
                      (declare (type u32 n))
                      (if (= (di-dma-read 0 mar n) 0)
                          (progn
                            (setf (aref *di-regs* 5) (wrap 32 (+ mar n))
                                  (aref *di-regs* 6) 0)
                            (di-finish-ok))
                          (di-finish-err +di-err-out-of-range+))))
                   (t (di-finish-err +di-err-invalid-field+)))))
          (#xAB
           (let ((disc-off (ash (the u64 cmd1) 2)))
             (declare (type u64 disc-off))
             (if (<= disc-off *di-size*)
                 (di-finish-ok)
                 (di-finish-err +di-err-out-of-range+))))
          (#xE0
           ;; status byte 0 = DVD_STATUS_READY; low 24 bits = latched error code
           (setf (aref *di-regs* 8) *di-error*)
           (di-finish-ok))
          (#xE2
           (setf (aref *di-regs* 8) 0)
           (di-finish-ok))
          ((#xE1 #xE3 #xE4)
           (di-finish-ok))
          (t
           (when (= *di-said* 0)
             (setq *di-said* 1)
             (say 1 "di: command " (hex cmd0 8) " " (hex cmd1 8) " " (hex cmd2 8)
                  " is not described, returning invalid command (pc "
                  (hex (wrap 32 (ppu-pc *cpu*)) 8) ")"))
           (di-finish-err +di-err-invalid-cmd+)))))
  nil)

(defun di-read32 (off)
  (declare (type u32 off))
  (if (and (< off #x28) (= (mod off 4) 0))
      (aref *di-regs* (ash off -2))
      (progn (io-unknown +dev-di+ off 32 0 0) 0)))

(defun di-write32 (off v)
  (declare (type u32 off v))
  (cond ((or (>= off #x28) (/= (mod off 4) 0)) (io-unknown +dev-di+ off 32 1 v))
        ((= off #x00)
         (let* ((old (aref *di-regs* 0))
                (masks (logand v (logior +di-sr-de-mask+ +di-sr-tc-mask+ +di-sr-brk-mask+)))
                (kept (logandc2 (logand old (logior +di-sr-de-int+ +di-sr-tc-int+ +di-sr-brk-int+))
                                (logand v (logior +di-sr-de-int+ +di-sr-tc-int+ +di-sr-brk-int+)))))
           (declare (type u32 old masks kept))
           (when (logbitp 0 v)
             (setq kept (logior kept +di-sr-brk-int+))
             (setf (aref *di-regs* 7) (logandc2 (aref *di-regs* 7) 1)))
           (setf (aref *di-regs* 0) (logior masks kept))
           (di-update-irq)))
        ((= off #x04)
         ;; bit 0 is read-only cover state (0 closed when disc present, 1 open); bit 1 mask; bit 2 W1C
         (let ((cover (if (di-disc-present-p) 0 +di-cvr-open+)))
           (declare (type u32 cover))
           (setf (aref *di-regs* 1)
                 (logior cover (logand v +di-cvr-mask+)
                         (logandc2 (logand (aref *di-regs* 1) +di-cvr-int+) (logand v +di-cvr-int+))))
           (di-update-irq)))
        ((= off #x14)
         (setf (aref *di-regs* 5) (logand v (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0))))
        ((= off #x18)
         (setf (aref *di-regs* 6) (logand v #xFFFFFFE0)))
        ((= off #x1C)
         (setf (aref *di-regs* 7) (logand v 7))
         (when (logbitp 0 v) (di-exec-cmd)))
        ((= off #x24) nil)               ; DICFG is read-only
        (t (setf (aref *di-regs* (ash off -2)) v)))
  nil)
