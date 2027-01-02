;;;; wud.lisp - unit tests for Wii U WUD / WUX0 compressed disc image loader & /vol/content FS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.wiiu.wud
  (:use :cl :core :lib :isa.ppc :os.cafe :sys.wiiu))

(in-package :test.wiiu.wud)

(defvar *ok* 0)
(defvar *bad* 0)

(defun chk (name got want)
  (if (eql got want)
      (incf *ok*)
      (progn
        (format t "FAIL ~A: got ~S want ~S~%" name got want)
        (incf *bad*))))

(defun wr-le32 (ea v)
  (mem-write 8 ea (logand v #xFF))
  (mem-write 8 (+ ea 1) (logand (ash v -8) #xFF))
  (mem-write 8 (+ ea 2) (logand (ash v -16) #xFF))
  (mem-write 8 (+ ea 3) (logand (ash v -24) #xFF)))

(defun wr-le64 (ea v)
  (wr-le32 ea (logand v #xFFFFFFFF))
  (wr-le32 (+ ea 4) (logand (ash v -32) #xFFFFFFFF)))

(defun wr-be16 (ea v)
  (mem-write 8 ea (logand (ash v -8) #xFF))
  (mem-write 8 (+ ea 1) (logand v #xFF)))

(defun wr-be24 (ea v)
  (mem-write 8 ea (logand (ash v -16) #xFF))
  (mem-write 8 (+ ea 1) (logand (ash v -8) #xFF))
  (mem-write 8 (+ ea 2) (logand v #xFF)))

(defun wr-be32 (ea v)
  (mem-write 8 ea (logand (ash v -24) #xFF))
  (mem-write 8 (+ ea 1) (logand (ash v -16) #xFF))
  (mem-write 8 (+ ea 2) (logand (ash v -8) #xFF))
  (mem-write 8 (+ ea 3) (logand v #xFF)))

(defun wr-str (ea s)
  (dotimes (i (length s))
    (mem-write 8 (+ ea i) (char-code (char s i))))
  (length s))

(defun enc-aes-cbc (key-bytes iv-bytes data-ea len)
  (let* ((top *stage-top*)
         (kb (stage-alloc 16))
         (ivb (stage-alloc 16)))
    (dotimes (i 16) (mem-write 8 (+ kb i) (aref key-bytes i)))
    (aes-set-key kb 128)
    (if iv-bytes
        (progn
          (dotimes (i 16) (mem-write 8 (+ ivb i) (aref iv-bytes i)))
          (aes-set-iv ivb))
        (aes-set-iv-zero))
    (aes-cbc-encrypt data-ea len)
    (setq *stage-top* top)))

(defun build-minimal-elf32 (ea)
  "Write a minimal valid big-endian PowerPC ELF32 (entry 0x02000100, 1 PT_LOAD with 2 insns) -> size."
  ;; 52-byte ELF header + 32-byte phdr + 16 bytes code at offset 0x60 = 0x70 bytes
  (guest-zero ea #x80)
  (wr-be32 (+ ea 0) #x7F454C46)         ; EI_MAG
  (mem-write 8 (+ ea 4) 1)              ; ELFCLASS32
  (mem-write 8 (+ ea 5) 2)              ; ELFDATA2MSB
  (mem-write 8 (+ ea 6) 1)              ; EV_CURRENT
  (wr-be16 (+ ea 16) 2)                 ; ET_EXEC
  (wr-be16 (+ ea 18) 20)                ; EM_PPC
  (wr-be32 (+ ea 20) 1)                 ; EV_CURRENT
  (wr-be32 (+ ea 24) #x02000100)        ; e_entry
  (wr-be32 (+ ea 28) 52)                ; e_phoff
  (wr-be16 (+ ea 40) 52)                ; e_ehsize
  (wr-be16 (+ ea 42) 32)                ; e_phentsize
  (wr-be16 (+ ea 44) 1)                 ; e_phnum
  ;; PT_LOAD at +52
  (wr-be32 (+ ea 52) 1)                 ; p_type = PT_LOAD
  (wr-be32 (+ ea 56) #x60)              ; p_offset
  (wr-be32 (+ ea 60) #x02000100)        ; p_vaddr
  (wr-be32 (+ ea 64) #x02000100)        ; p_paddr
  (wr-be32 (+ ea 68) 16)                ; p_filesz
  (wr-be32 (+ ea 72) 16)                ; p_memsz
  (wr-be32 (+ ea 76) 5)                 ; PF_R | PF_X
  ;; Instructions at +0x60: li r3, 42; blr
  (wr-be32 (+ ea #x60) #x3860002A)
  (wr-be32 (+ ea #x64) #x4E800020)
  (wr-be32 (+ ea #x68) #x60000000)
  (wr-be32 (+ ea #x6C) #x60000000)
  #x70)

(defun build-synthetic-disc (base common-key disc-key title-key)
  "Build an 8-sector (256 KiB) synthetic encrypted WUD at BASE with SI (title.tik) + GM (FST, /code/game.rpx, /content/data/hello.bin)."
  ;; Logical layout (sector size = 0x8000 = 32 KiB, 8 logical sectors = 0x40000 bytes):
  ;;   sector 0..2 (0x00000..0x17FFF): disc header (zeros / "WUP-TEST")
  ;;   sector 3    (0x18000..0x1FFFF): TOC (encrypted with disc-key, IV=0)
  ;;   sector 4    (0x20000..0x27FFF): SI partition FST (encrypted with disc-key, IV=0)
  ;;   sector 5    (0x28000..0x2FFFF): SI content 0 (title.tik encrypted with disc-key, IV=cidx 0)
  ;;   sector 6    (0x30000..0x37FFF): GM partition FST (encrypted with title-key, IV=0)
  ;;   sector 7    (0x38000..0x3FFFF): GM content 0 (/code/game.rpx at +0x00, /content/data/hello.bin at +0x100, encrypted with title-key)
  (guest-zero base #x40000)
  (wr-str base "WUP-TEST-0000")

  ;; --- Sector 3 (0x18000): TOC ---
  (let ((toc (+ base #x18000)))
    (wr-be32 (+ toc 0) #xCCA6E67B)
    (wr-be32 (+ toc 4) #x8000)
    (wr-be32 (+ toc #x1C) 2)            ; 2 partitions: SI (LBA 4), GM (LBA 6)
    ;; Entry 0 at +0x800: "SI" at LBA 4
    (wr-str (+ toc #x800) "SI")
    (wr-be32 (+ toc #x820) 4)
    ;; Entry 1 at +0x880: "GM0005000010100000" at LBA 6
    (wr-str (+ toc #x880) "GM0005000010100000")
    (wr-be32 (+ toc #x8A0) 6)
    (enc-aes-cbc disc-key nil toc #x8000))

  ;; --- Sector 4 (0x20000): SI FST ---
  ;; Content 0 at offset 1 (1 * 0x8000 relative to SI = 0x28000), size 1, flags 0
  ;; FST entries: 0=root (next=2), 1=file "title.tik" (off=0, size=0x200, cidx=0)
  (let ((sif (+ base #x20000)))
    (wr-be32 (+ sif 0) #x46535400)      ; "FST\0"
    (wr-be32 (+ sif 4) #x8000)          ; offset factor
    (wr-be32 (+ sif 8) 1)               ; 1 content
    ;; Content 0 at +0x20
    (wr-be32 (+ sif #x20) 1)            ; offset = 1 sector
    (wr-be32 (+ sif #x24) 1)            ; size = 1 sector
    ;; Entries at +0x40
    (mem-write 8 (+ sif #x40) 1)        ; root dir
    (wr-be32 (+ sif #x48) 2)            ; nextIdx = 2 total entries
    (mem-write 8 (+ sif #x50) 0)        ; file
    (wr-be24 (+ sif #x51) 1)            ; nameOffset = 1 ("title.tik")
    (wr-be32 (+ sif #x54) 0)            ; fileOffset = 0
    (wr-be32 (+ sif #x58) #x200)        ; fileSize = 0x200
    (wr-be16 (+ sif #x5E) 0)            ; contentIdx = 0
    ;; String table at +0x60
    (mem-write 8 (+ sif #x60) 0)
    (wr-str (+ sif #x61) "title.tik")
    (enc-aes-cbc disc-key nil sif #x8000))

  ;; --- Sector 5 (0x28000): SI content 0 (title.tik) ---
  (let ((tik (+ base #x28000))
        (tid-iv (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; Title ID = 00 05 00 00 10 10 00 00 at +0x1DC
    (setf (aref tid-iv 0) #x00 (aref tid-iv 1) #x05 (aref tid-iv 2) #x00 (aref tid-iv 3) #x00
          (aref tid-iv 4) #x10 (aref tid-iv 5) #x10 (aref tid-iv 6) #x00 (aref tid-iv 7) #x00)
    (dotimes (i 8) (mem-write 8 (+ tik #x1DC i) (aref tid-iv i)))
    ;; Put plaintext title-key at +0x1BF and encrypt with common-key + tid-iv
    (dotimes (i 16) (mem-write 8 (+ tik #x1BF i) (aref title-key i)))
    (enc-aes-cbc common-key tid-iv (+ tik #x1BF) 16)
    ;; Encrypt SI content 0 with disc-key (IV = cidx 0 -> zero)
    (enc-aes-cbc disc-key nil tik #x8000))

  ;; --- Sector 6 (0x30000): GM FST ---
  ;; Entries:
  ;;   0: root dir (next=6)
  ;;   1: dir "code" (parent=0, next=3)
  ;;   2: file "game.rpx" (off=0x00, size=0x70, cidx=0)
  ;;   3: dir "content" (parent=0, next=6)
  ;;   4: dir "data" (parent=3, next=6)
  ;;   5: file "hello.bin" (off=0x105, size=19, cidx=0) -- intentionally unaligned offset 0x105!
  (let ((gmf (+ base #x30000)))
    (wr-be32 (+ gmf 0) #x46535400)
    (wr-be32 (+ gmf 4) #x8000)
    (wr-be32 (+ gmf 8) 1)
    ;; Content 0 at +0x20: offset=1 (0x38000), size=1, flags=0 (raw CBC)
    (wr-be32 (+ gmf #x20) 1)
    (wr-be32 (+ gmf #x24) 1)
    ;; Entries at +0x40 (6 * 16 = 0x60 bytes -> strtab at +0xA0)
    ;; 0: root
    (mem-write 8 (+ gmf #x40) 1) (wr-be32 (+ gmf #x48) 6)
    ;; 1: code (nameOff=1)
    (mem-write 8 (+ gmf #x50) 1) (wr-be24 (+ gmf #x51) 1) (wr-be32 (+ gmf #x54) 0) (wr-be32 (+ gmf #x58) 3)
    ;; 2: game.rpx (nameOff=6)
    (mem-write 8 (+ gmf #x60) 0) (wr-be24 (+ gmf #x61) 6) (wr-be32 (+ gmf #x64) 0) (wr-be32 (+ gmf #x68) #x70) (wr-be16 (+ gmf #x6E) 0)
    ;; 3: content (nameOff=15)
    (mem-write 8 (+ gmf #x70) 1) (wr-be24 (+ gmf #x71) 15) (wr-be32 (+ gmf #x74) 0) (wr-be32 (+ gmf #x78) 6)
    ;; 4: data (nameOff=23)
    (mem-write 8 (+ gmf #x80) 1) (wr-be24 (+ gmf #x81) 23) (wr-be32 (+ gmf #x84) 3) (wr-be32 (+ gmf #x88) 6)
    ;; 5: hello.bin (nameOff=28)
    (mem-write 8 (+ gmf #x90) 0) (wr-be24 (+ gmf #x91) 28) (wr-be32 (+ gmf #x94) #x105) (wr-be32 (+ gmf #x98) 19) (wr-be16 (+ gmf #x9E) 0)
    ;; String table at +0xA0
    (mem-write 8 (+ gmf #xA0) 0)
    (wr-str (+ gmf #xA1) "code")      ; 1..5
    (wr-str (+ gmf #xA6) "game.rpx")  ; 6..14
    (wr-str (+ gmf #xAF) "content")   ; 15..22
    (wr-str (+ gmf #xB7) "data")      ; 23..27
    (wr-str (+ gmf #xBC) "hello.bin") ; 28..37
    (enc-aes-cbc title-key nil gmf #x8000))

  ;; --- Sector 7 (0x38000): GM content 0 ---
  (let ((gm0 (+ base #x38000)))
    (build-minimal-elf32 gm0)
    (wr-str (+ gm0 #x105) "WUX0_CONTENT_OK_123")
    (enc-aes-cbc title-key nil gm0 #x8000))
  #x40000)

(defun build-wux0-from-raw (wux-ea raw-ea)
  "Pack the 8-sector raw disc at RAW-EA into a deduplicated WUX0 at WUX-EA with non-trivial LUT order."
  ;; Raw sectors 1 and 2 are both all-zero -> deduplicate to physical sector 0!
  ;; Map logical sectors 0..7 -> physical sectors:
  ;;   lsec 0 -> psec 1, lsec 1 -> psec 0, lsec 2 -> psec 0, lsec 3 -> psec 6,
  ;;   lsec 4 -> psec 5, lsec 5 -> psec 4, lsec 6 -> psec 3, lsec 7 -> psec 2.
  ;; Total physical sectors = 7 (saved 1 zero sector), data starts at aligned offset 0x8000.
  (let ((lut #(1 0 0 6 5 4 3 2)))
    (guest-zero wux-ea #x40000)
    (wr-le32 (+ wux-ea 0) #x30585557)   ; "WUX0"
    (wr-le32 (+ wux-ea 4) #x1099D02E)   ; version/magic2
    (wr-le32 (+ wux-ea 8) #x8000)       ; sectorSize = 32 KiB
    (wr-le32 (+ wux-ea 12) 0)           ; reserved
    (wr-le64 (+ wux-ea 16) #x40000)     ; uncompressedSize = 256 KiB
    (wr-le32 (+ wux-ea 24) 0)           ; flags
    (wr-le32 (+ wux-ea 28) 0)           ; reserved
    (dotimes (l 8)
      (wr-le32 (+ wux-ea 32 (* l 4)) (aref lut l)))
    ;; Copy each unique sector to dataOffset (0x8000) + psec * 0x8000
    (dotimes (l 8)
      (let ((p (aref lut l)))
        (guest-move (+ wux-ea #x8000 (* p #x8000)) (+ raw-ea (* l #x8000)) #x8000)))
    (+ #x8000 (* 7 #x8000))))

(defun run-wud-tests ()
  (wiiu-reset)
  (wiiu-wud-clear-keys)
  (stage-reset)
  ;; Synthetic test-only keys (zero retail keys!)
  (let ((ckey #( #x00 #x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F ))
        (dkey #( #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1A #x1B #x1C #x1D #x1E #x1F ))
        (tkey #( #xA0 #xA1 #xA2 #xA3 #xA4 #xA5 #xA6 #xA7 #xA8 #xA9 #xAA #xAB #xAC #xAD #xAE #xAF )))
    ;; 1. Load user-supplied common + disc keys via keyfile text (title key will be derived from SI title.tik!)
    (let* ((ktxt (concatenate 'string
                   "# synthetic test keys" (string #\Newline)
                   "wiiu_common_key = 000102030405060708090A0B0C0D0E0F" (string #\Newline)
                   "wiiu_disc_key   = 101112131415161718191A1B1C1D1E1F" (string #\Newline)))
           (kea (stage-alloc (length ktxt))))
      (wr-str kea ktxt)
      (chk "keys-loaded" (wiiu-wud-load-keys-text kea (length ktxt)) 2)
      (chk "have-common-key" *wiiu-wud-have-common-key* 1)
      (chk "have-disc-key" *wiiu-wud-have-disc-key* 1)
      (chk "no-title-key-yet" *wiiu-wud-have-title-key* 0))

    ;; 2. Build raw WUD & compressed WUX0 in staging memory
    (let* ((raw-ea (stage-alloc #x40000))
           (raw-sz (build-synthetic-disc raw-ea ckey dkey tkey))
           (wux-ea (stage-alloc #x40000))
           (wux-sz (build-wux0-from-raw wux-ea raw-ea)))

      ;; 3. Mount raw WUD first -> verify TOC, SI title.tik decryption, GM FST
      (chk "raw-mount" (wiiu-wud-mount-bytes raw-ea raw-sz) 0)
      (chk "raw-is-wux" *wiiu-wud-is-wux* 0)
      (chk "raw-parts" *wiiu-wud-part-count* 2)
      (chk "raw-si-base" *wiiu-wud-si-base* #x20000)
      (chk "raw-gm-base" *wiiu-wud-gm-base* #x30000)
      (chk "raw-title-key-derived" *wiiu-wud-have-title-key* 1)
      (chk "raw-fst-entries" *wiiu-wud-fst-entries* 6)
      (chk "raw-find-rpx" (wiiu-wud-find-rpx) 2)
      (wiiu-wud-unmount)

      ;; 4. Clear derived title key and mount compressed WUX0!
      (setq sys.wiiu::*wiiu-wud-have-title-key* 0)
      (chk "wux-mount" (wiiu-wud-mount-bytes wux-ea wux-sz) 0)
      (chk "wux-is-wux" *wiiu-wud-is-wux* 1)
      (chk "wux-sector-size" *wiiu-wud-sector-size* #x8000)
      (chk "wux-uncomp-size" *wiiu-wud-uncomp-size* #x40000)
      (chk "wux-sector-count" *wiiu-wud-sector-count* 8)
      (chk "wux-parts" *wiiu-wud-part-count* 2)
      (chk "wux-title-key-derived" *wiiu-wud-have-title-key* 1)
      (chk "wux-fst-entries" *wiiu-wud-fst-entries* 6)

      ;; 5. Cross-sector logical read through WUX0 LUT (span sector 0 -> sector 1)
      (let ((sbuf (stage-alloc 16)))
        (chk "wux-read-hdr" (wiiu-wud-read-logical 0 sbuf 8) 8)
        (chk "wux-hdr-w" (mem-read 8 sbuf) (char-code #\W))
        (chk "wux-hdr-u" (mem-read 8 (+ sbuf 1)) (char-code #\U))
        (chk "wux-hdr-p" (mem-read 8 (+ sbuf 2)) (char-code #\P)))

      ;; 6. Load /code/game.rpx from WUX0 into Espresso guest RAM
      (chk "wux-load-rpx" (wiiu-wud-load-rpx) 0)
      (chk "wux-entry" *wiiu-entry* #x02000100)
      (chk "wux-code-word0" (wiiu-peek32 #x02000100) #x3860002A)
      (chk "wux-code-word1" (wiiu-peek32 #x02000104) #x4E800020)

      ;; 7. Read /vol/content/data/hello.bin via Cafe OS FS (from mounted WUX0!)
      (let ((path-va #x10200000)
            (hnd-va  #x10200100)
            (stat-va #x10200200)
            (dst-va  #x10200300)
            (pstr "/vol/content/data/hello.bin"))
        (dotimes (i (length pstr))
          (wiiu-write8 (+ path-va i) (char-code (char pstr i))))
        (wiiu-write8 (+ path-va (length pstr)) 0)
        (chk "cafe-fs-stat" (os.cafe::cafe-fs-stat-path path-va stat-va) 0)
        (chk "cafe-fs-stat-size" (wiiu-read32 (+ stat-va #x10)) 19)
        (chk "cafe-fs-open" (os.cafe::cafe-fs-open path-va hnd-va) 0)
        (let ((h (wiiu-read32 hnd-va)))
          (chk "cafe-fs-handle-valid" (if (> h 0) 1 0) 1)
          (chk "cafe-fs-read" (os.cafe::cafe-fs-read-at h dst-va 1 19 0 1) 19)
          (let ((want "WUX0_CONTENT_OK_123") (match 1))
            (dotimes (i (length want))
              (when (/= (wiiu-read8 (+ dst-va i)) (char-code (char want i)))
                (setq match 0)))
            (chk "cafe-fs-content-match" match 1))
          (chk "cafe-fs-close" (os.cafe::cafe-fs-close h) 0)))
      (wiiu-wud-unmount)

      ;; 8. Overflow & truncation guards (WUX0 header, TOC, FST, raw/hashed CBC)
      (let ((bad-ea (stage-alloc #x20000)))
        ;; 8a. WUX0 usz = 0xFFFFFFFFFFFFFFFF (would overflow (+ usz (1- ssz)))
        (guest-zero bad-ea #x100)
        (wr-le32 bad-ea #x30585557)
        (wr-le32 (+ bad-ea 8) #x8000)
        (wr-le64 (+ bad-ea 16) #xFFFFFFFFFFFFFFFF)
        (chk "guard-wux-usz-max" (if (/= (wiiu-wud-mount-bytes bad-ea #x100) 0) 1 0) 1)

        ;; 8b. WUX0 huge scount exceeding u32 / file-size
        (wr-le64 (+ bad-ea 16) #x800000000000)
        (chk "guard-wux-scount-big" (if (/= (wiiu-wud-mount-bytes bad-ea #x100) 0) 1 0) 1)

        ;; 8c. WUX0 data-off > file-size
        (wr-le64 (+ bad-ea 16) #x40000)
        (chk "guard-wux-doff-oob" (if (/= (wiiu-wud-mount-bytes bad-ea #x100) 0) 1 0) 1)

        ;; 8d. Truncated TOC: got = 0xA00 < 0x800 + 8 * 0x80 (= 0xC00)
        (wiiu-wud-clear-keys)
        (guest-zero bad-ea #x18A00)
        (wr-be32 (+ bad-ea #x18000) #xCCA6E67B)
        (wr-be32 (+ bad-ea #x1801C) 8)
        (chk "guard-toc-trunc" (if (/= (wiiu-wud-mount-bytes bad-ea #x18A00) 0) 1 0) 1)

        ;; 8e. FST with raw-ncont > +wud-max-contents+ (must reject, not clamp)
        (guest-zero bad-ea #x2000)
        (wr-be32 bad-ea #x46535400) ; "FST\0"
        (wr-be32 (+ bad-ea 4) #x8000)
        (wr-be32 (+ bad-ea 8) 200)  ; > 128
        (setq sys.wiiu::*wiiu-wud-active* 2
              sys.wiiu::*wiiu-wud-is-wux* 0
              sys.wiiu::*wiiu-wud-mem-base* bad-ea
              sys.wiiu::*wiiu-wud-mem-size* #x2000
              sys.wiiu::*wiiu-wud-file-size* #x2000
              sys.wiiu::*wiiu-wud-uncomp-size* #x2000)
        (chk "guard-fst-ncont" (if (/= (sys.wiiu::wud-parse-fst 0 0) 0) 1 0) 1)

        ;; 8f. FST with total = 0x10000000 (u32 wrap on ent-off + total * 16)
        (wr-be32 (+ bad-ea 8) 1)
        (wr-be32 (+ bad-ea #x48) #x10000000)
        (chk "guard-fst-total-wrap" (if (/= (sys.wiiu::wud-parse-fst 0 0) 0) 1 0) 1)

        ;; 8g. wud-read-raw-cbc u32 wrap on aligned-len + 32
        (chk "guard-raw-cbc-wrap" (sys.wiiu::wud-read-raw-cbc 0 0 0 15 bad-ea #xFFFFFFF0 0) 0)

        ;; 8h. wud-read-hashed-cbc u64 wrap on file-off + len
        (chk "guard-hash-cbc-wrap" (sys.wiiu::wud-read-hashed-cbc 0 0 #xFFFFFFFFFFFFFFF0 bad-ea 32 0) 0)
        (wiiu-wud-unmount))))
  (when (> *bad* 0) (error "wiiu_wud: ~D failed" *bad*))
  (format t "wiiu_wud: ~D checks ok~%" *ok*))

(run-wud-tests)
