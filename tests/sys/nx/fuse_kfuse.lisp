;;;; fuse_kfuse.lisp - tests of T210 FUSE (7000_F800h) and KFUSE (7000_FC00h) (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +fuse+ #x7000F800)
(defconstant +kfuse+ #x7000FC00)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-fuse-defaults-and-ctrl ()
  (soc-reset)
  (check "FUSE reset defaults: FUSECTRL idle, SKU_INFO 83h, ODM4 204h"
         (list (soc-read32 (+ +fuse+ #x000))
               (soc-read32 (+ +fuse+ #x110))
               (soc-read32 (+ +fuse+ #x1D8)))
         '(#x00040000 #x83 #x204))
  ;; Direct cached write without FUSE_FUSEBYPASS is ignored
  (w32 (+ +fuse+ #x110) #x55)
  (check "FUSE cached write ignored without FUSEBYPASS"
         (soc-read32 (+ +fuse+ #x110))
         #x83)
  ;; FUSE_FUSECTRL READ of word 4 (110h = SKU_INFO) latches into FUSE_FUSERDATA (008h)
  (w32 (+ +fuse+ #x004) 4)
  (w32 (+ +fuse+ #x000) 1)
  (check "FUSECTRL READ latches SKU_INFO into FUSERDATA and returns idle"
         (list (soc-read32 (+ +fuse+ #x000))
               (soc-read32 (+ +fuse+ #x008)))
         '(#x00040000 #x83))
  ;; FUSE_FUSERDATA is read-only
  (w32 (+ +fuse+ #x008) #xDEADBEEF)
  (check "FUSERDATA ignores software writes"
         (soc-read32 (+ +fuse+ #x008))
         #x83)
  ;; FUSE_FUSECTRL WRITE burns bits (OR-only) into word 2 (108h)
  (w32 (+ +fuse+ #x004) 2)
  (w32 (+ +fuse+ #x00C) #x000000A5)
  (w32 (+ +fuse+ #x000) 2)
  (w32 (+ +fuse+ #x00C) #x00000050)
  (w32 (+ +fuse+ #x000) 2)
  (check "FUSECTRL WRITE is OR-only on cached fuse word"
         (soc-read32 (+ +fuse+ #x108))
         #x000000F5)
  ;; FUSE_FUSEBYPASS allows direct override of cached fuse words while unlocked
  (w32 (+ +fuse+ #x024) 1)
  (w32 (+ +fuse+ #x10C) #x12345678)
  (check "FUSEBYPASS enables direct cached fuse write"
         (soc-read32 (+ +fuse+ #x10C))
         #x12345678))

(defun test-fuse-locks ()
  (soc-reset)
  ;; Seed private key words via bypass mode before disabling private keys
  (w32 (+ +fuse+ #x024) 1)
  (w32 (+ +fuse+ #x1A4) #x11223344)
  (w32 (+ +fuse+ #x1B0) #x55667788)
  (w32 (+ +fuse+ #x1B4) #x99AABBCC)
  (w32 (+ +fuse+ #x024) 0)
  (check "FUSE private key readable before PRIVATEKEYDISABLE"
         (list (soc-read32 (+ +fuse+ #x1A4))
               (soc-read32 (+ +fuse+ #x1B0))
               (soc-read32 (+ +fuse+ #x1B4)))
         '(#x11223344 #x55667788 #x99AABBCC))
  ;; PRIVATEKEYDISABLE is sticky-1 and masks FUSE_PRIVATE_KEY0..4
  (w32 (+ +fuse+ #x028) 1)
  (w32 (+ +fuse+ #x028) 0)
  (check "PRIVATEKEYDISABLE sticky-1 and masks private keys"
         (list (soc-read32 (+ +fuse+ #x028))
               (soc-read32 (+ +fuse+ #x1A4))
               (soc-read32 (+ +fuse+ #x1B0))
               (soc-read32 (+ +fuse+ #x1B4)))
         '(1 #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF))
  ;; FUSE_WRITE_ACCESS_SW sticky-1 bit 0 sets status bit 16 and blocks writes
  (w32 (+ +fuse+ #x024) 1)
  (w32 (+ +fuse+ #x030) 1)
  (w32 (+ +fuse+ #x030) 0)
  (w32 (+ +fuse+ #x10C) #xCAFEBABE)
  (w32 (+ +fuse+ #x004) 2)
  (w32 (+ +fuse+ #x00C) #x0000FFFF)
  (w32 (+ +fuse+ #x000) 2)
  (check "WRITE_ACCESS_SW sticky-1 sets status bit 16 and blocks writes"
         (list (soc-read32 (+ +fuse+ #x030))
               (soc-read32 (+ +fuse+ #x10C))
               (soc-read32 (+ +fuse+ #x108)))
         '(#x00010001 0 0))
  ;; FUSE_FUSECTRL CMD_READ still succeeds when WRITE_ACCESS_SW is locked
  (w32 (+ +fuse+ #x004) 4)
  (w32 (+ +fuse+ #x000) 1)
  (check "FUSECTRL READ succeeds when WRITE_ACCESS_SW is locked"
         (list (soc-read32 (+ +fuse+ #x000))
               (soc-read32 (+ +fuse+ #x008)))
         '(#x00040000 #x83))
  ;; FUSE_DISABLEREGPROGRAM sticky-1 locks BYPASS, WRITE_ACCESS_SW, and WDATA
  (soc-reset)
  (w32 (+ +fuse+ #x02C) 1)
  (w32 (+ +fuse+ #x02C) 0)
  (w32 (+ +fuse+ #x024) 1)
  (w32 (+ +fuse+ #x030) 1)
  (w32 (+ +fuse+ #x00C) #xAABBCCDD)
  (w32 (+ +fuse+ #x10C) #x99887766)
  (check "DISABLEREGPROGRAM sticky-1 locks BYPASS/WDATA/cached writes"
         (list (soc-read32 (+ +fuse+ #x02C))
               (soc-read32 (+ +fuse+ #x024))
               (soc-read32 (+ +fuse+ #x030))
               (soc-read32 (+ +fuse+ #x00C))
               (soc-read32 (+ +fuse+ #x10C)))
         '(1 0 #x00010000 0 0)))

(defun test-kfuse ()
  (soc-reset)
  ;; KFUSE_STATE DONE+CRCPASS and ERRCOUNT 0, both RO
  (w32 (+ +kfuse+ #x080) 0)
  (w32 (+ +kfuse+ #x084) 9)
  (check "KFUSE_STATE DONE/CRCPASS and ERRCOUNT 0 are RO"
         (list (soc-read32 (+ +kfuse+ #x080))
               (soc-read32 (+ +kfuse+ #x084)))
         '(#x30000 0))
  ;; Populate test HDCP key words in KFUSE SRAM
  (setf (aref *kfuse-keys* 0) #xA0000001
        (aref *kfuse-keys* 1) #xA0000002
        (aref *kfuse-keys* 143) #xA0000090)
  ;; KFUSE_KEYS writes are ignored (RO)
  (w32 (+ +kfuse+ #x088) 0)
  (w32 (+ +kfuse+ #x08C) #xDEADBEEF)
  ;; Read without AUTOINC: address stays at 0
  (check "KFUSE_KEYS without AUTOINC holds address and ignores writes"
         (list (soc-read32 (+ +kfuse+ #x08C))
               (soc-read32 (+ +kfuse+ #x08C))
               (soc-read32 (+ +kfuse+ #x088)))
         '(#xA0000001 #xA0000001 0))
  ;; Read with AUTOINC (bit 16): advances 0 -> 1 -> 2
  (w32 (+ +kfuse+ #x088) #x10000)
  (check "KFUSE_KEYS with AUTOINC advances address"
         (list (soc-read32 (+ +kfuse+ #x08C))
               (soc-read32 (+ +kfuse+ #x08C))
               (soc-read32 (+ +kfuse+ #x088)))
         '(#xA0000001 #xA0000002 #x10002))
  ;; AUTOINC wraps cleanly from word 143 to word 0
  (w32 (+ +kfuse+ #x088) (logior #x10000 143))
  (check "KFUSE_KEYS AUTOINC wraps from 143 to 0"
         (list (soc-read32 (+ +kfuse+ #x08C))
               (soc-read32 (+ +kfuse+ #x088))
               (soc-read32 (+ +kfuse+ #x08C)))
         '(#xA0000090 #x10000 #xA0000001))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-fuse-defaults-and-ctrl)
(test-fuse-locks)
(test-kfuse)
(format t "nx_fuse_kfuse: all passed~%")
