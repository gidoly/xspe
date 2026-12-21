;;;; boot.lisp - the boot-direct start of the Switch (lle): a payload placed where the boot ROM's RCM leaves it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In a build with the boot-direct switch (lle) the emulator runs no boot
;;;; ROM: IMAGE is a payload (Hekate's, say: a flat binary for the BPMP, an
;;;; ARM7TDMI), placed in IRAM at 4001_0000h as the boot ROM's RCM mode
;;;; places a payload ([HEKATE] bdk/memory_map.h: IPL_LOAD_ADDR; its link
;;;; script starts there), with the SoC and the board at reset (SOC-RESET)
;;;; and the SD card's image from --sd. The payload is at most the IRAM
;;;; above it (192 KiB).
;;;;
;;;; The BPMP runs it (src/sys/nx/bpmp, an ARM7TDMI on this bus).

(in-package :sys.nx.soc)

(defconstant +payload+ #x40010000)

(defun nx-emmc (em emn)
  "the eMMC as the EMN bytes at flat EM name it: @SECTOR (decimal, or hex after 0x) a window of the SD card's
   image, else a file"
  (declare (type u32 em emn))
  (if (and (> emn 1) (= (mem-read 8 em) 64))
      (let* ((base (if (and (> emn 3) (= (mem-read 8 (+ em 1)) 48) (= (logior (mem-read 8 (+ em 2)) 32) 120)) 16 10))
             (v 0) (ok 1))
        (declare (type u64 v) (type u32 ok base))
        (loop for i from (if (= base 16) 3 1) below emn do
          (let* ((ch (logior (mem-read 8 (+ em i)) 32))
                 (d (cond ((and (>= ch 48) (<= ch 57)) (- ch 48)) ((and (= base 16) (>= ch 97) (<= ch 102)) (- ch 87)) (t 99))))
            (if (= d 99) (setq ok 0) (setq v (+ (* v base) d)))))
        (if (and (= ok 1) (= (soc-share-emmc v) 1))
            (say 0 "nx: the eMMC is the SD card's image from sector " (hex v 8))
            (say 0 "nx: --emmc @SECTOR: not a sector of the SD card's image: no eMMC")))
      (if (= (soc-insert-emmc em emn) 1)
          (say 0 "nx: the eMMC's image opened (its writes refused)")
          (say 0 "nx: the eMMC's image cannot be opened: no eMMC")))
  nil)

(defun nx-boot-direct (p n sd sdn keys keysn em emn fuse fusen)
  "the payload named by the N bytes at flat P into IRAM at 4001_0000h, the SoC at reset, the SD card's image
   named by the SDN bytes at flat SD (none when SDN is 0), the eMMC as the EMN bytes at EM give it (NX-EMMC;
   none when 0), the keys file named by the KEYSN bytes at KEYS (none when 0: NX-LOAD-KEYS), the fuse file
   named by the FUSEN bytes at FUSE (none when 0: NX-LOAD-FUSES) -> 0, or -1 (said)
   when the payload cannot be read"
  (declare (type u32 p n sd sdn keys keysn em emn fuse fusen))
  (soc-reset)
  (when (and (> sdn 0) (= (soc-insert-sd sd sdn) 0))
    (say 0 "nx: the SD card's image cannot be opened: no card in the slot"))
  (when (> emn 0) (nx-emmc em emn))
  (when (> keysn 0) (nx-load-keys keys keysn))
  (when (> fusen 0) (nx-load-fuses fuse fusen))
  (let ((h (host-file-open p n)))
    (if (< h 0)
        (progn (say 0 "nx: the payload cannot be opened") -1)
        (let* ((size (host-file-size h)) (room (- (+ +iram+ +iram-size+) +payload+)))
          (if (or (<= size 0) (> size room))
              (progn (say 0 "nx: a payload is 1 to " (udec room) " bytes; this one is " (udec size))
                     (host-file-close h) -1)
              (let ((buf (stage-alloc room)))
                (host-file-read h 0 buf size)
                (host-file-close h)
                (dev-dma-from-flat +payload+ buf size)
                (if (sd-present-p (sdhci-card *sdmmc1*))
                    (say 0 "nx: payload of " (udec size) " bytes at " (hex +payload+ 8) ", T210 at reset, SD card in")
                    (say 0 "nx: payload of " (udec size) " bytes at " (hex +payload+ 8) ", T210 at reset, no SD card"))
                0))))))

;;; ---- keys: what a TSEC keygen firmware would leave (an HLE answer, an open issue) ---------------

(defmacro keys-words (text len name k)
  "the 16-byte key NAME (a literal) of the staged keys file TEXT (LEN bytes, lib's KEYFILE-FIND) into *TSEC-KEYS*
   words K to K+3, its bytes little-endian -> 1, 0 when the file has no such key"
  (let ((b (gensym "B")) (r (gensym "R")) (top (gensym "TOP")))
    `(let* ((,top *stage-top*) (,b (stage-alloc 16)) (,r (keyfile-find-name ,text ,len ,name ,b 16)))
       (declare (type u32 ,top ,b) (type (signed-byte 32) ,r))
       (when (= ,r 1) (dotimes (i 4) (setf (aref *tsec-keys* (+ ,k i)) (mem-read 32 (+ ,b (* 4 i)) :le))))
       (dotimes (i 16) (mem-write 8 (+ ,b i) 0))
       (setq *stage-top* ,top)
       (if (= ,r 1) 1 0))))

(defmacro fuse-word (text len name off count)
  "the 32-bit fuse register NAME (a literal) in staged TEXT (LEN bytes, lib's KEYFILE-FIND-NAME) into *FUSE* at OFF
   (big-endian hex word, e.g. 00000001); increments COUNT when present"
  (let ((b (gensym "B")) (r (gensym "R")) (top (gensym "TOP")))
    `(let* ((,top *stage-top*) (,b (stage-alloc 4)) (,r (keyfile-find-name ,text ,len ,name ,b 4)))
       (declare (type u32 ,top ,b) (type (signed-byte 32) ,r))
       (when (= ,r 1)
         (soc-load-fuse-word ,off (mem-read 32 ,b :be))
         (setq ,count (+ ,count 1)))
       (dotimes (i 4) (mem-write 8 (+ ,b i) 0))
       (setq *stage-top* ,top))))

(defun nx-load-fuses (path len)
  "load T210 fuses from the file named by the LEN bytes at flat PATH: either a raw 1024-byte fuse image
   (words 100h..3FCh) or a name = hex text dump (production_mode, public_key0..7, boot_device_select,
   security_mode, private_key0..4, boot_device_info, reserved_odm0..7) -> 1 on success, 0 on error"
  (declare (type u32 path len))
  (let ((text (keyfile-stage path len #x100000)))
    (declare (type u32 text))
    (if (= text 0)
        (progn (if (= *keyfile-state* -2)
                   (say 0 "nx: the fuse file cannot be opened")
                   (say 0 "nx: the fuse file is " (dec *keyfile-size*) " bytes, or not read whole"))
               0)
        (let ((n *keyfile-len*))
          (declare (type u32 n))
          (if (= n #x400)
              (let ((ok (soc-load-fuses text n)))
                (guest-zero text n)
                (say 0 "nx: fuses: loaded raw 1024-byte fuse image")
                ok)
              (let ((cnt 0))
                (declare (type u32 cnt))
                (fuse-word text n "production_mode" #x100 cnt)
                (fuse-word text n "public_key0" #x164 cnt)
                (fuse-word text n "public_key1" #x168 cnt)
                (fuse-word text n "public_key2" #x16C cnt)
                (fuse-word text n "public_key3" #x170 cnt)
                (fuse-word text n "public_key4" #x174 cnt)
                (fuse-word text n "public_key5" #x178 cnt)
                (fuse-word text n "public_key6" #x17C cnt)
                (fuse-word text n "public_key7" #x180 cnt)
                (fuse-word text n "boot_device_select" #x194 cnt)
                (fuse-word text n "security_mode" #x1A0 cnt)
                (fuse-word text n "private_key0" #x1A4 cnt)
                (fuse-word text n "private_key1" #x1A8 cnt)
                (fuse-word text n "private_key2" #x1AC cnt)
                (fuse-word text n "private_key3" #x1B0 cnt)
                (fuse-word text n "private_key4" #x1B4 cnt)
                (fuse-word text n "boot_device_info" #x1BC cnt)
                (fuse-word text n "reserved_odm0" #x1C8 cnt)
                (fuse-word text n "reserved_odm1" #x1CC cnt)
                (fuse-word text n "reserved_odm2" #x1D0 cnt)
                (fuse-word text n "reserved_odm3" #x1D4 cnt)
                (fuse-word text n "reserved_odm4" #x1D8 cnt)
                (fuse-word text n "reserved_odm5" #x1DC cnt)
                (fuse-word text n "reserved_odm6" #x1E0 cnt)
                (fuse-word text n "reserved_odm7" #x1E4 cnt)
                (guest-zero text n)
                (say 0 "nx: fuses: loaded " (udec cnt) " fuse word(s)")
                (if (> cnt 0) 1 0)))))))

(defun nx-boot-irom (rom romn sd sdn keys keysn em emn fuse fusen)
  "coldboot T210 from the internal boot ROM file named by the ROMN bytes at flat ROM (1..+IROM-SIZE+ bytes),
   mapped at 0010_0000h with ARM exception vector alias at 0000_0000h -> 0, or -1 on error"
  (declare (type u32 rom romn sd sdn keys keysn em emn fuse fusen))
  (soc-reset)
  (when (and (> sdn 0) (= (soc-insert-sd sd sdn) 0))
    (say 0 "nx: the SD card's image cannot be opened: no card in the slot"))
  (when (> emn 0) (nx-emmc em emn))
  (when (> keysn 0) (nx-load-keys keys keysn))
  (when (> fusen 0) (nx-load-fuses fuse fusen))
  (let ((h (host-file-open rom romn)))
    (if (< h 0)
        (progn (say 0 "nx: the bootrom cannot be opened") -1)
        (let ((size (host-file-size h)))
          (if (or (<= size 0) (> size +irom-size+))
              (progn (say 0 "nx: a bootrom is 1 to " (udec +irom-size+) " bytes; this one is " (udec size))
                     (host-file-close h) -1)
              (let ((buf (stage-alloc +irom-size+)))
                (host-file-read h 0 buf size)
                (host-file-close h)
                (soc-load-irom buf (wrap 32 size))
                (say 0 "nx: irom of " (udec size) " bytes at " (hex +irom+ 8) ", T210 coldboot reset")
                0))))))

(defun nx-load-keys (path len)
  "the TSEC key and TSEC root key from the keys file named by the LEN bytes at flat PATH (lines name = hex,
   as Lockpick_RCM writes them, read by lib's keyfile.lisp: tsec_key, and the newest of tsec_root_key_02, _01,
   _00) -> 1 when both are there; the TSEC then answers STARTCPU (HLE, an open issue: dev/soc/tegra/tsec.lisp). A
   secure_boot_key line gives key slot 14 (SOC-SBK), zeros without one"
  (declare (type u32 path len))
  (let ((text (keyfile-stage path len #x100000)))
    (declare (type u32 text))
    (if (= text 0)
        (progn (if (= *keyfile-state* -2)
                   (say 0 "nx: the keys file cannot be opened")
                   (say 0 "nx: the keys file is " (dec *keyfile-size*) " bytes, or not read whole: a keys file is"
                        " from 1 to " (udec #x100000)))
               0)
        (let* ((n *keyfile-len*) (sbk (keys-words text n "secure_boot_key" 8)) (tsec (keys-words text n "tsec_key" 0))
               (root (cond ((= (keys-words text n "tsec_root_key_02" 4) 1) 3)
                           ((= (keys-words text n "tsec_root_key_01" 4) 1) 2)
                           ((= (keys-words text n "tsec_root_key_00" 4) 1) 1)
                           (t 0))))
          (declare (type u32 n sbk tsec root))
          (guest-zero text n)
          (unless (= sbk 1) (dotimes (i 4) (setf (aref *tsec-keys* (+ 8 i)) 0)))
          (soc-sbk)
          (if (= sbk 1)
              (say 0 "nx: keys: the SBK from secure_boot_key in key slot 14")
              (say 0 "nx: keys: no secure_boot_key: key slot 14 (the SBK) zeros, a console of its own"))
          (if (and (= tsec 1) (> root 0))
              (progn (setf (ttsec-answer *tsec*) 1)
                     (say 0 "nx: keys: the TSEC answers its keygen firmware (HLE, an open issue), root key "
                          (udec (- root 1)))
                     1)
              (progn (say 0 "nx: keys: no tsec_key and tsec_root_key_0N in the file: the TSEC stays refused") 0))))))
