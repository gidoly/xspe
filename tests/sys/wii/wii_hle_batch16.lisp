;;;; wii_hle_batch16.lisp - Wii IOS Batch 16: ipc-vec u32 wrap, /dev/aes & /dev/sha cnt/vec/u64 guards, SDHC PRESENT_STATE subword mask, /dev/net zero-fill caps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)
(ios-crypto-reset)
(ios-sdio-reset)
(ios-net-reset)

;; 1. ipc-vec-ptr / ipc-vec-len wrap u32 offsets around #xFFFFFFFF without violating gc-read32's u32 contract.
(gc-write32 #x00000000 #x11223344)
(gc-write32 #x00000004 #x55667788)
(format t "ipc-vec-wrap: ~8,'0X ~8,'0X~%"
        (ipc-vec-ptr #xFFFFFFF8 1)
        (ipc-vec-len #xFFFFFFFC 0))

;; 2. ios-aes-ioctlv and ios-sha-ioctlv reject vec-pa=0 and out-of-range in-cnt/out-cnt (> 32).
(format t "crypto-guards: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-aes-ioctlv +aes-ioctlv-encrypt+ 2 2 0)
        (ios-aes-ioctlv +aes-ioctlv-encrypt+ #xFFFFFFFF 2 #x1000)
        (ios-sha-ioctlv +sha-ioctlv-init+ 0 1 0)
        (ios-sha-ioctlv +sha-ioctlv-final+ 33 1 #x1000))

;; 3. ios-sha-ioctlv SHA_UPDATE wraps 64-bit bit_count mod 2^64 without overflowing u64.
(let ((vec #x00002000)
      (ctx #x00002100))
  (gc-write32 (+ vec 0) #x00002200)
  (gc-write32 (+ vec 4) 64)
  (gc-write32 (+ vec 8) ctx)
  (gc-write32 (+ vec 12) 28)
  (gc-write32 (+ ctx 20) #xFFFFFFFF)
  (gc-write32 (+ ctx 24) #xFFFFFFF8)
  (let ((rc (ios-sha-ioctlv +sha-ioctlv-update+ 1 1 vec)))
    (format t "sha-u64-wrap: ~D ~8,'0X ~8,'0X~%"
            rc (gc-read32 (+ ctx 20)) (gc-read32 (+ ctx 24)))))

;; 4. sdio-hcreg-read clears PRESENT_STATE bit 16 (byte +0x26 bit 0) on subword reads as well as 32-bit reads.
(sdio-hcreg-write #x24 4 #x00010000)
(format t "sdio-present-subword: b=~2,'0X h=~4,'0X w=~8,'0X~%"
        (sdio-hcreg-read #x26 1)
        (sdio-hcreg-read #x25 2)
        (sdio-hcreg-read #x24 4))

;; 5. wd-zero-buf caps zero-fill at #x10000 bytes and wraps u32 addresses.
(gc-write8 #x00020000 #xA5)
(wd-zero-buf #x00010000 #xFFFFFFFF)
(format t "wd-zero-cap: first=~2,'0X after=~2,'0X~%"
        (gc-read8 #x00010000)
        (gc-read8 #x00020000))

;; 6. ios-ncd-ioctlv NCD_READ_CONFIG (#x03) caps zero-fill at #x10000 bytes.
(let ((vec #x00002300))
  (gc-write8 #x00040000 #x5A)
  (gc-write32 (+ vec 0) #x00030000)
  (gc-write32 (+ vec 4) #xFFFFFFFF)
  (let ((rc (ios-ncd-ioctlv #x03 0 1 vec)))
    (format t "ncd-zero-cap: rc=~D first=~2,'0X after=~2,'0X~%"
            rc (gc-read8 #x00030000) (gc-read8 #x00040000))))

(format t "hle-batch16: done~%")
