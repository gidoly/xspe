;;;; starlet_lle_batch74.lisp - Wii LLE Batch 74: WBFS container WLBA remap,
;;;; encrypted Wii partition open/read with real SHA-1 H0/H1 hash tables,
;;;; /dev/di close/error/unencrypted-read, and coupled Broadway<->Starlet IPC
;;;; driving HW AES-128-CBC DMA + HW SHA-1 DMA H0 verification (pass & tamper fail).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and exception behavior.

(defun b74-put-be16 (vec off v)
  (declare (type (simple-array (unsigned-byte 8) (*)) vec)
           (type u32 off v))
  (setf (aref vec off) (ldb (byte 8 8) v)
        (aref vec (+ off 1)) (ldb (byte 8 0) v)))

(defun b74-put-be32 (vec off v)
  (declare (type (simple-array (unsigned-byte 8) (*)) vec)
           (type u32 off v))
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun b74-sha1-digest (buf nbytes h-arr out-ea)
  "compute SHA-1 of NBYTES (multiple of 64) at staging BUF into 20 bytes at OUT-EA"
  (declare (type u32 buf nbytes out-ea)
           (type (simple-array (unsigned-byte 32) (5)) h-arr))
  (let* ((pad-ea (stage-alloc 128))
         (bits (ash (the u64 nbytes) 3))
         (whole (logand nbytes #xFFFFFFC0))
         (left (logand nbytes 63))
         (pad-blocks (if (< left 56) 1 2)))
    (declare (type u32 pad-ea whole left pad-blocks) (type u64 bits))
    (sys.gc::sha1-init h-arr)
    (when (> whole 0)
      (sys.gc::sha1-blocks h-arr buf (ash whole -6)))
    (dotimes (i 128) (mem-write 8 (+ pad-ea i) 0))
    (dotimes (i left) (mem-write 8 (+ pad-ea i) (mem-read 8 (+ buf whole i))))
    (mem-write 8 (+ pad-ea left) #x80)
    (dotimes (i 8)
      (mem-write 8 (- (+ pad-ea (* 64 pad-blocks)) 1 i)
                 (ldb (byte 8 (* 8 i)) bits)))
    (sys.gc::sha1-blocks h-arr pad-ea pad-blocks)
    (dotimes (i 5)
      (let ((w (aref h-arr i)))
        (declare (type u32 w))
        (mem-write 8 (+ out-ea (* i 4) 0) (ldb (byte 8 24) w))
        (mem-write 8 (+ out-ea (* i 4) 1) (ldb (byte 8 16) w))
        (mem-write 8 (+ out-ea (* i 4) 2) (ldb (byte 8 8) w))
        (mem-write 8 (+ out-ea (* i 4) 3) (ldb (byte 8 0) w))))))

(defun b74-make-wbfs-image ()
  "build a 320 KiB synthetic WBFS container wrapping a 448 KiB encrypted Wii disc
with out-of-order WLBA map (0->2, 4->1, 5->4, 6->3) and real SHA-1 H0/H1 tables."
  (let ((disc (make-array #x70000 :element-type '(unsigned-byte 8) :initial-element 0))
        (wbfs (make-array #x50000 :element-type '(unsigned-byte 8) :initial-element 0))
        (plain (make-array #xF800 :element-type '(unsigned-byte 8) :initial-element 0))
        (tkey (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (h-arr (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
        (tmp (stage-alloc #x8000))
        (hdr-ea (stage-alloc #x400))
        (sub-ea (stage-alloc #x400)))
    (declare (type u32 tmp hdr-ea sub-ea))
    ;; Wii disc header at 00000h
    (b74-put-be32 disc #x0000 #x524D4745)
    (b74-put-be32 disc #x0004 #x30310000)
    (b74-put-be32 disc #x0018 sys.gc::+wii-magic+)
    ;; Partition table at 40000h: 1 DATA partition at 50000h
    (b74-put-be32 disc #x40000 1)
    (b74-put-be32 disc #x40004 (ash #x40020 -2))
    (b74-put-be32 disc #x40020 (ash #x50000 -2))
    (b74-put-be32 disc #x40024 0)
    ;; Ticket at 50000h: Title ID 00010000524D4745h + encrypted Title Key at +1BFh
    (b74-put-be32 disc #x501DC #x00010000)
    (b74-put-be32 disc #x501E0 #x524D4745)
    (dotimes (i 16)
      (setf (aref tkey i) (logand (+ (* i #x11) 0) #xFF))
      (mem-write 8 (+ tmp i) (aref tkey i)))
    (dotimes (i 8)
      (mem-write 8 (+ tmp 16 i) (aref disc (+ #x501DC i)))
      (mem-write 8 (+ tmp 24 i) 0))
    (sys.gc::aes-set-key-table sys.gc::+wii-common-key+ 0 128)
    (sys.gc::aes-set-iv (+ tmp 16))
    (sys.gc::aes-cbc-encrypt tmp 16)
    (dotimes (i 16)
      (setf (aref disc (+ #x501BF i)) (mem-read 8 (+ tmp i))))
    ;; Partition header at 502A4h..502BFh and synthetic TMD at 502C0h
    (b74-put-be32 disc #x502A4 #x40)
    (b74-put-be32 disc #x502A8 (ash #x2C0 -2))
    (b74-put-be32 disc #x502B8 (ash #x8000 -2))
    (b74-put-be32 disc #x502BC (ash #x10000 -2))
    (b74-put-be32 disc #x502C0 #x00010001)
    ;; Plaintext partition data: header at 0000h + cross-cluster payload at 7BF0h..7C2Fh
    (b74-put-be32 plain #x0000 #x524D4745)
    (b74-put-be32 plain #x0004 #x30310000)
    (b74-put-be32 plain #x0018 sys.gc::+wii-magic+)
    (dotimes (i 16)
      (b74-put-be32 plain (+ #x7BF0 (* 4 i)) (+ #xCAFE0000 i)))
    ;; Build and encrypt 2 clusters (cluster 0 at 58000h, cluster 1 at 60000h)
    (dotimes (c 2)
      (let ((raw-off (+ #x58000 (* c sys.gc::+wii-cluster-raw+)))
            (log-off (* c sys.gc::+wii-cluster-data+)))
        (declare (type u32 raw-off log-off))
        (dotimes (i #x400) (mem-write 8 (+ hdr-ea i) 0))
        ;; Compute real SHA-1 H0 for all 31 x 1 KiB sub-blocks
        (dotimes (s 31)
          (dotimes (i #x400)
            (mem-write 8 (+ sub-ea i) (aref plain (+ log-off (* s #x400) i))))
          (b74-sha1-digest sub-ea #x400 h-arr (+ hdr-ea (* s 20))))
        ;; Compute real SHA-1 H1 over the 0x280-byte H0 region
        (b74-sha1-digest hdr-ea #x280 h-arr (+ hdr-ea #x280))
        ;; Place cluster IV in 3D0h..3DFh BEFORE encrypting header (matches Wii disc layout:
        ;; real HW decrypts hash block with zero IV, data with raw ciphertext 3D0h..3DFh).
        (dotimes (i 16)
          (mem-write 8 (+ hdr-ea #x3D0 i) (logand (+ #xA0 (* c 16) i) #xFF)))
        ;; Save raw IV for data encryption, then encrypt header with zero IV while preserving
        ;; 3D0h..3DFh as raw IV bytes used by wii-fetch-cluster.
        (dotimes (i 16)
          (mem-write 8 (+ tmp i) (mem-read 8 (+ hdr-ea #x3D0 i)))
          (mem-write 8 (+ tmp 16 i) 0))
        ;; Encrypt H0/H1/H2 (000h..3CFh -> 0x3D0 bytes? Use 0x400 bytes, then store raw IV at 3D0h..3DFh)
        (sys.gc::aes-set-key-table tkey 0 128)
        (sys.gc::aes-set-iv (+ tmp 16))
        (sys.gc::aes-cbc-encrypt hdr-ea #x400)
        (dotimes (i 16)
          (mem-write 8 (+ hdr-ea #x3D0 i) (mem-read 8 (+ tmp i))))
        ;; Encrypt 7C00h-byte cluster data using Title Key + raw ciphertext IV from 3D0h..3DFh
        (dotimes (i sys.gc::+wii-cluster-raw+)
          (mem-write 8 (+ tmp i) (if (< i #x400)
                                     (mem-read 8 (+ hdr-ea i))
                                     (aref plain (+ log-off (- i #x400))))))
        (sys.gc::aes-set-key-table tkey 0 128)
        (sys.gc::aes-set-iv (+ tmp #x3D0))
        (sys.gc::aes-cbc-encrypt (+ tmp sys.gc::+wii-cluster-hdr+) sys.gc::+wii-cluster-data+)
        (dotimes (i sys.gc::+wii-cluster-raw+)
          (setf (aref disc (+ raw-off i)) (mem-read 8 (+ tmp i))))))
    ;; Wrap into 320 KiB WBFS container (hd_sec_sz_s=9 -> 512B, wbfs_sec_sz_s=16 -> 64 KiB)
    (b74-put-be32 wbfs 0 sys.gc::+wbfs-magic+)
    (b74-put-be32 wbfs 4 #x280)
    (setf (aref wbfs 8) 9
          (aref wbfs 9) 16
          (aref wbfs 12) 1)
    ;; Disc info header at 200h, WLBA table at 300h (out-of-order: 0->2, 4->1, 5->4, 6->3)
    (dotimes (i #x100)
      (setf (aref wbfs (+ #x200 i)) (aref disc i)))
    (b74-put-be16 wbfs (+ #x300 (* 0 2)) 2)
    (b74-put-be16 wbfs (+ #x300 (* 4 2)) 1)
    (b74-put-be16 wbfs (+ #x300 (* 5 2)) 4)
    (b74-put-be16 wbfs (+ #x300 (* 6 2)) 3)
    ;; Copy mapped 64 KiB blocks into physical WBFS slots
    (dotimes (i #x10000)
      (setf (aref wbfs (+ #x20000 i)) (aref disc (+ #x00000 i)))
      (setf (aref wbfs (+ #x10000 i)) (aref disc (+ #x40000 i)))
      (setf (aref wbfs (+ #x40000 i)) (aref disc (+ #x50000 i)))
      (setf (aref wbfs (+ #x30000 i)) (aref disc (+ #x60000 i))))
    wbfs))

;; 1. Mount WBFS container, open partition via /dev/di ioctlv #x8B, cross-cluster/WLBA read via #x71,
;;    verify close + post-close error + RequestError clear, and raw read cluster 0 ciphertext.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(let ((img (b74-make-wbfs-image)))
  (ref-host-file-put "b74_wii.wbfs" img)
  (setq *ref-host-args* '("b74_wii.wbfs")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x50000))

(let ((vec-pa    #x10010000)
      (in-pa     #x10010100)
      (tmd-pa    #x10010200)
      (read-pa   #x10010300)
      (err-pa    #x10010400)
      (raw-hdr   #x10030000)
      (raw-sub0  #x10030400)
      (dec-hdr   #x10031000)
      (dec-sub0  #x10032000)
      (req-pa    #x10020000)
      (code-pa   #x10021000))
  (declare (type u32 vec-pa in-pa tmd-pa read-pa err-pa
                     raw-hdr raw-sub0 dec-hdr dec-sub0 req-pa code-pa))
  ;; Explicit zero of MEM2 buffers used by Starlet (gc-reset does not clear MEM2).
  (dotimes (i 16)
    (arm-bus-write32 (+ req-pa (ash i 2)) 0)
    (arm-bus-write32 (+ dec-hdr (ash i 2)) 0))
  (dotimes (i 16)
    (arm-bus-write32 (+ dec-sub0 #x400 (ash i 2)) 0))

  ;; /dev/di DVDLowOpenPartition (#x8B ioctlv) for DATA partition at 50000h
  (sys.gc::gc-write32 (+ in-pa 0) #x8B000000)
  (sys.gc::gc-write32 (+ in-pa 4) (ash #x50000 -2))
  (sys.gc::gc-write32 (+ vec-pa 0) in-pa)
  (sys.gc::gc-write32 (+ vec-pa 4) 8)
  (sys.gc::gc-write32 (+ vec-pa 8) tmd-pa)
  (sys.gc::gc-write32 (+ vec-pa 12) #x40)
  (let ((rc-open (sys.gc::ios-handle-di-ioctlv #x8B 1 1 vec-pa))
        (tid-hi sys.gc::*wii-title-id-hi*)
        (tid-lo sys.gc::*wii-title-id-lo*))
    ;; Cross-cluster & cross-WLBA-boundary /dev/di DVDLowRead (#x71) at logical 7BF0h (64 bytes)
    (sys.gc::gc-write32 (+ in-pa 0) #x71000000)
    (sys.gc::gc-write32 (+ in-pa 4) #x40)
    (sys.gc::gc-write32 (+ in-pa 8) (ash #x7BF0 -2))
    (let ((rc-rd (sys.gc::ios-handle-di-ioctl #x71 in-pa 12 read-pa #x40))
          (w0 (sys.gc::gc-read32 (+ read-pa 0)))
          (w4 (sys.gc::gc-read32 (+ read-pa 16)))
          (w15 (sys.gc::gc-read32 (+ read-pa 60))))
      ;; Raw DVDLowUnencryptedRead (#x8D) of cluster 0 header (0x400) and sub-block 0 (0x400)
      (sys.gc::gc-write32 (+ in-pa 0) #x8D000000)
      (sys.gc::gc-write32 (+ in-pa 4) #x800)
      (sys.gc::gc-write32 (+ in-pa 8) (ash #x58000 -2))
      (let ((rc-raw (sys.gc::ios-handle-di-ioctl #x8D in-pa 12 raw-hdr #x800)))
        ;; Close partition (#x8C), verify post-close read error (#xE0) clears cleanly
        (let ((rc-cls (sys.gc::ios-handle-di-ioctl #x8C 0 0 0 0)))
          (sys.gc::gc-write32 (+ in-pa 0) #x71000000)
          (sys.gc::gc-write32 (+ in-pa 4) #x20)
          (sys.gc::gc-write32 (+ in-pa 8) 0)
          (let ((rc-post (sys.gc::ios-handle-di-ioctl #x71 in-pa 12 read-pa #x20))
                (rc-err (sys.gc::ios-handle-di-ioctl #xE0 0 0 err-pa 4))
                (err-code (sys.gc::gc-read32 err-pa)))
            (format t "wbfs-di: active ~D flags ~X open ~D tid ~8,'0X~8,'0X rd ~D w ~8,'0X/~8,'0X/~8,'0X raw ~D cls ~D post ~D err ~D/~8,'0X~%"
                    sys.gc::*wbfs-active* sys.gc::*wbfs-integrity-flags*
                    rc-open tid-hi tid-lo
                    rc-rd w0 w4 w15 rc-raw rc-cls rc-post rc-err err-code))))))

  ;; 2. Stage SHA-1 final padding block for 0x400-byte (0x2000-bit) message right after dec-sub0.
  ;;    (64-byte block at dec-sub0 + 0x400: 80 00 ... 00 00 20 00)
  (sys.gc::gc-write8 (+ dec-sub0 #x400) #x80)
  (sys.gc::gc-write8 (+ dec-sub0 #x43E) #x20)
  (sys.gc::gc-write8 (+ dec-sub0 #x43F) #x00)

  ;; Stage IPC request block for Starlet (LE words for ARM LDR):
  ;;   +0x00..+0x0C: Title Key BE32 words for HW_AES_KEY FIFO
  ;;   +0x10: raw-hdr PA, +0x14: dec-hdr PA, +0x18: raw-sub0 PA, +0x1C: dec-sub0 PA
  ;;   +0x20..+0x2C: raw ciphertext IV (3D0h..3DFh) read from WBFS-extracted cluster 0 header
  (arm-bus-write32 (+ req-pa #x00) #x00112233)
  (arm-bus-write32 (+ req-pa #x04) #x44556677)
  (arm-bus-write32 (+ req-pa #x08) #x8899AABB)
  (arm-bus-write32 (+ req-pa #x0C) #xCCDDEEFF)
  (arm-bus-write32 (+ req-pa #x10) raw-hdr)
  (arm-bus-write32 (+ req-pa #x14) dec-hdr)
  (arm-bus-write32 (+ req-pa #x18) raw-sub0)
  (arm-bus-write32 (+ req-pa #x1C) dec-sub0)
  (dotimes (i 4)
    (let ((b0 (sys.gc::gc-read8 (+ raw-hdr #x3D0 (* i 4) 0)))
          (b1 (sys.gc::gc-read8 (+ raw-hdr #x3D0 (* i 4) 1)))
          (b2 (sys.gc::gc-read8 (+ raw-hdr #x3D0 (* i 4) 2)))
          (b3 (sys.gc::gc-read8 (+ raw-hdr #x3D0 (* i 4) 3))))
      (declare (type u8 b0 b1 b2 b3))
      (arm-bus-write32 (+ req-pa #x20 (* i 4))
                       (logior (ash b0 24) (ash b1 16) (ash b2 8) b3))))

  ;; Stage Starlet ARM926EJ-S program at code-pa (10021000h):
  ;;   - Reads req-pa from HW_IPC_PPCMSG
  ;;   - Decrypts cluster 0 hash block (0x400) via HW AES-128-CBC DMA (zero IV)
  ;;   - Decrypts sub-block 0 (0x400) via HW AES-128-CBC DMA (raw IV from 3D0h..3DFh, +IRQ)
  ;;   - Computes SHA-1 of decrypted sub-block 0 via HW SHA-1 DMA (17 blocks = 0x440, +IRQ)
  ;;   - Compares all 5 digest words against decrypted H0[0] at dec-hdr[0..19]
  ;;   - Replies match (1/0) via HW_IPC_ARMMSG + HW_IPC_ARMCTRL (#x37)
  (arm-bus-write32 (+ code-pa #x000) #xE59FA128) ; LDR R10, =0D800000h
  (arm-bus-write32 (+ code-pa #x004) #xE59FB128) ; LDR R11, =0D020000h
  (arm-bus-write32 (+ code-pa #x008) #xE59FC128) ; LDR R12, =0D030000h
  (arm-bus-write32 (+ code-pa #x00C) #xE59A9000) ; LDR R9, [R10, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ code-pa #x010) #xE5990000) ; LDR R0, [R9, #0x00] (key0)
  (arm-bus-write32 (+ code-pa #x014) #xE58B000C) ; STR R0, [R11, #0x0C] (HW_AES_KEY)
  (arm-bus-write32 (+ code-pa #x018) #xE5990004) ; LDR R0, [R9, #0x04] (key1)
  (arm-bus-write32 (+ code-pa #x01C) #xE58B000C) ; STR R0, [R11, #0x0C]
  (arm-bus-write32 (+ code-pa #x020) #xE5990008) ; LDR R0, [R9, #0x08] (key2)
  (arm-bus-write32 (+ code-pa #x024) #xE58B000C) ; STR R0, [R11, #0x0C]
  (arm-bus-write32 (+ code-pa #x028) #xE599000C) ; LDR R0, [R9, #0x0C] (key3)
  (arm-bus-write32 (+ code-pa #x02C) #xE58B000C) ; STR R0, [R11, #0x0C]
  (arm-bus-write32 (+ code-pa #x030) #xE3A00000) ; MOV R0, #0 (zero IV)
  (arm-bus-write32 (+ code-pa #x034) #xE58B0010) ; STR R0, [R11, #0x10] (HW_AES_IV)
  (arm-bus-write32 (+ code-pa #x038) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x03C) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x040) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x044) #xE5990010) ; LDR R0, [R9, #0x10] (raw hdr src)
  (arm-bus-write32 (+ code-pa #x048) #xE58B0004) ; STR R0, [R11, #0x04] (HW_AES_SRC)
  (arm-bus-write32 (+ code-pa #x04C) #xE5990014) ; LDR R0, [R9, #0x14] (dec hdr dst)
  (arm-bus-write32 (+ code-pa #x050) #xE58B0008) ; STR R0, [R11, #0x08] (HW_AES_DST)
  (arm-bus-write32 (+ code-pa #x054) #xE59F00E0) ; LDR R0, =9800003Fh (dec 0x400)
  (arm-bus-write32 (+ code-pa #x058) #xE58B0000) ; STR R0, [R11, #0x00] (HW_AES_CTRL)
  (arm-bus-write32 (+ code-pa #x05C) #xE5990020) ; LDR R0, [R9, #0x20] (raw IV0)
  (arm-bus-write32 (+ code-pa #x060) #xE58B0010) ; STR R0, [R11, #0x10] (HW_AES_IV)
  (arm-bus-write32 (+ code-pa #x064) #xE5990024) ; LDR R0, [R9, #0x24] (raw IV1)
  (arm-bus-write32 (+ code-pa #x068) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x06C) #xE5990028) ; LDR R0, [R9, #0x28] (raw IV2)
  (arm-bus-write32 (+ code-pa #x070) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x074) #xE599002C) ; LDR R0, [R9, #0x2C] (raw IV3)
  (arm-bus-write32 (+ code-pa #x078) #xE58B0010) ; STR R0, [R11, #0x10]
  (arm-bus-write32 (+ code-pa #x07C) #xE5990018) ; LDR R0, [R9, #0x18] (raw sub0 src)
  (arm-bus-write32 (+ code-pa #x080) #xE58B0004) ; STR R0, [R11, #0x04] (HW_AES_SRC)
  (arm-bus-write32 (+ code-pa #x084) #xE599001C) ; LDR R0, [R9, #0x1C] (dec sub0 dst)
  (arm-bus-write32 (+ code-pa #x088) #xE58B0008) ; STR R0, [R11, #0x08] (HW_AES_DST)
  (arm-bus-write32 (+ code-pa #x08C) #xE59F00AC) ; LDR R0, =D800003Fh (dec 0x400 + IRQ)
  (arm-bus-write32 (+ code-pa #x090) #xE58B0000) ; STR R0, [R11, #0x00] (HW_AES_CTRL)
  (arm-bus-write32 (+ code-pa #x094) #xE59F00A8) ; LDR R0, =67452301h (SHA_H0)
  (arm-bus-write32 (+ code-pa #x098) #xE58C0008) ; STR R0, [R12, #0x08]
  (arm-bus-write32 (+ code-pa #x09C) #xE59F00A4) ; LDR R0, =EFCDAB89h (SHA_H1)
  (arm-bus-write32 (+ code-pa #x0A0) #xE58C000C) ; STR R0, [R12, #0x0C]
  (arm-bus-write32 (+ code-pa #x0A4) #xE59F00A0) ; LDR R0, =98BADCFEh (SHA_H2)
  (arm-bus-write32 (+ code-pa #x0A8) #xE58C0010) ; STR R0, [R12, #0x10]
  (arm-bus-write32 (+ code-pa #x0AC) #xE59F009C) ; LDR R0, =10325476h (SHA_H3)
  (arm-bus-write32 (+ code-pa #x0B0) #xE58C0014) ; STR R0, [R12, #0x14]
  (arm-bus-write32 (+ code-pa #x0B4) #xE59F0098) ; LDR R0, =C3D2E1F0h (SHA_H4)
  (arm-bus-write32 (+ code-pa #x0B8) #xE58C0018) ; STR R0, [R12, #0x18]
  (arm-bus-write32 (+ code-pa #x0BC) #xE599001C) ; LDR R0, [R9, #0x1C] (dec sub0 src)
  (arm-bus-write32 (+ code-pa #x0C0) #xE58C0004) ; STR R0, [R12, #0x04] (HW_SHA_SRC)
  (arm-bus-write32 (+ code-pa #x0C4) #xE59F008C) ; LDR R0, =C0000010h (SHA 17 blk + IRQ)
  (arm-bus-write32 (+ code-pa #x0C8) #xE58C0000) ; STR R0, [R12, #0x00] (HW_SHA_CTRL)
  (arm-bus-write32 (+ code-pa #x0CC) #xE5994014) ; LDR R4, [R9, #0x14] (dec hdr H0[0])
  (arm-bus-write32 (+ code-pa #x0D0) #xE28C5008) ; ADD R5, R12, #0x08 (&HW_SHA_H0)
  (arm-bus-write32 (+ code-pa #x0D4) #xE3A06005) ; MOV R6, #5
  (arm-bus-write32 (+ code-pa #x0D8) #xE3A07001) ; MOV R7, #1 (match)
  (arm-bus-write32 (+ code-pa #x0DC) #xE5D40000) ; LDRB R0, [R4, #0]
  (arm-bus-write32 (+ code-pa #x0E0) #xE5D41001) ; LDRB R1, [R4, #1]
  (arm-bus-write32 (+ code-pa #x0E4) #xE5D42002) ; LDRB R2, [R4, #2]
  (arm-bus-write32 (+ code-pa #x0E8) #xE5D43003) ; LDRB R3, [R4, #3]
  (arm-bus-write32 (+ code-pa #x0EC) #xE1811400) ; ORR R1, R1, R0, LSL #8
  (arm-bus-write32 (+ code-pa #x0F0) #xE1822401) ; ORR R2, R2, R1, LSL #8
  (arm-bus-write32 (+ code-pa #x0F4) #xE1833402) ; ORR R3, R3, R2, LSL #8
  (arm-bus-write32 (+ code-pa #x0F8) #xE5950000) ; LDR R0, [R5, #0]
  (arm-bus-write32 (+ code-pa #x0FC) #xE1500003) ; CMP R0, R3
  (arm-bus-write32 (+ code-pa #x100) #x1A000004) ; BNE mismatch
  (arm-bus-write32 (+ code-pa #x104) #xE2844004) ; ADD R4, R4, #4
  (arm-bus-write32 (+ code-pa #x108) #xE2855004) ; ADD R5, R5, #4
  (arm-bus-write32 (+ code-pa #x10C) #xE2566001) ; SUBS R6, R6, #1
  (arm-bus-write32 (+ code-pa #x110) #x1AFFFFF1) ; BNE loop
  (arm-bus-write32 (+ code-pa #x114) #xEA000000) ; B reply
  (arm-bus-write32 (+ code-pa #x118) #xE3A07000) ; MOV R7, #0 (mismatch)
  (arm-bus-write32 (+ code-pa #x11C) #xE58A7008) ; STR R7, [R10, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ code-pa #x120) #xE3A00037) ; MOV R0, #0x37 (IY1|IY2|Y1|Y2|W1C X1)
  (arm-bus-write32 (+ code-pa #x124) #xE58A000C) ; STR R0, [R10, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ code-pa #x128) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ code-pa #x12C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ code-pa #x130) #x0D800000) ; HW_IPC
  (arm-bus-write32 (+ code-pa #x134) #x0D020000) ; HW_AES
  (arm-bus-write32 (+ code-pa #x138) #x0D030000) ; HW_SHA
  (arm-bus-write32 (+ code-pa #x13C) #x9800003F) ; AES_DEC_64
  (arm-bus-write32 (+ code-pa #x140) #xD800003F) ; AES_DEC_64_IRQ
  (arm-bus-write32 (+ code-pa #x144) #x67452301) ; SHA_H0
  (arm-bus-write32 (+ code-pa #x148) #xEFCDAB89) ; SHA_H1
  (arm-bus-write32 (+ code-pa #x14C) #x98BADCFE) ; SHA_H2
  (arm-bus-write32 (+ code-pa #x150) #x10325476) ; SHA_H3
  (arm-bus-write32 (+ code-pa #x154) #xC3D2E1F0) ; SHA_H4
  (arm-bus-write32 (+ code-pa #x158) #xC0000010) ; SHA_17_IRQ

  ;; Clear IRQ flags, enable AES/SHA/IPC IRQ masks, Broadway submits IPC request
  (sys.gc::hw-write32 #x030 #xFFFFFFFF)
  (sys.gc::hw-write32 #x038 #xFFFFFFFF)
  (sys.gc::hw-write32 #x034 (logior sys.gc::+hw-irq-ipc+ sys.gc::+hw-irq-aes+ sys.gc::+hw-irq-sha+))
  (starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
  (starlet-mmio-write32 #x0D80000C #x30)
  (sys.gc::hw-write32 #x004 #x30)
  (sys.gc::hw-write32 #x000 req-pa)
  (sys.gc::hw-write32 #x004 #x31) ; X1 doorbell

  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) code-pa
        (arm-npc *starlet*) (+ code-pa 4))
  (starlet-step 140)
  (let ((ok-msg (sys.gc::hw-read32 #x008))
        (pirq (sys.gc::hw-read32 #x030))
        (id0 (sys.gc::gc-read32 dec-sub0))
        (mag (sys.gc::gc-read32 (+ dec-sub0 #x18)))
        (d0 (starlet-mmio-read32 #x0D030008))
        (d1 (starlet-mmio-read32 #x0D03000C))
        (d4 (starlet-mmio-read32 #x0D030018)))
    (format t "starlet-h0-ok: match ~D id ~8,'0X mag ~8,'0X h ~8,'0X ~8,'0X ~8,'0X irq ~D pc ~8,'0X~%"
            ok-msg id0 mag d0 d1 d4
            (if (and (/= (logand pirq sys.gc::+hw-irq-aes+) 0)
                     (/= (logand pirq sys.gc::+hw-irq-sha+) 0)
                     (/= (logand pirq sys.gc::+hw-irq-ipc+) 0))
                1 0)
            (arm-pc *starlet*)))

  ;; 3. Tamper 1 bit of decrypted sub-block 0 and re-run Starlet HW SHA-1 H0 verify entry (+0x94).
  (sys.gc::gc-write8 (+ dec-sub0 #x10) (logxor (sys.gc::gc-read8 (+ dec-sub0 #x10)) 1))
  (sys.gc::hw-write32 #x004 #x31)
  (setf (arm-pc *starlet*) (+ code-pa #x94)
        (arm-npc *starlet*) (+ code-pa #x98))
  (starlet-step 40)
  (format t "starlet-h0-bad: match ~D h ~8,'0X ~8,'0X ~8,'0X pc ~8,'0X~%"
          (sys.gc::hw-read32 #x008)
          (starlet-mmio-read32 #x0D030008)
          (starlet-mmio-read32 #x0D03000C)
          (starlet-mmio-read32 #x0D030018)
          (arm-pc *starlet*)))
