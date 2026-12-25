;; Firmware archive loader (src/os/horizon/loader/firmware.lisp):
;;   1. Fallback behavior with no --firmware directory:
;;      - sysdata-open falls back to synthesized NgWord2 and empty archive
;;      - pl:u serves built-in stand-in shared fonts
;;      - set:sys GetFirmwareVersion serves built-in 12.1.0
;;   2. Loaded firmware directory (/fw) with:
;;      - registered/*.nca plain NCA3 archives:
;;          * 0100000000000802 (MiiModel, Data NCA3)
;;          * 0100000000000809 (SystemVersion 18.1.0, Data NCA3)
;;          * 0100000000000811 (FontStandard .bfttf, Data NCA3)
;;          * 0100000000001008 (Library Applet Program NCA3, section 1 RomFS)
;;      - system/archives/010000000000080e.romfs (TimeZoneBinary, ScarletNX layout)
;;      - fonts/FontNintendoExtended.bfttf (XOR-encrypted .bfttf)
;;      - fonts/FontKorean.ttf (plain .ttf)
;;      Verified through fsp-srv (OpenDataStorageByDataId & OpenDataStorageByProgramId),
;;      pl:u (shared font shared memory & headers), and set:sys (GetFirmwareVersion),
;;      plus clean fallback for archives/fonts absent from /fw.
(in-package :os.horizon.ipc)

(defun be32 (a) (logior (ash (wr8 a) 24) (ash (wr8 (+ a 1)) 16) (ash (wr8 (+ a 2)) 8) (wr8 (+ a 3))))

(defun put-le32 (vec off v)
  (dotimes (i 4) (setf (aref vec (+ off i)) (ldb (byte 8 (* 8 i)) v))))

(defun put-le64 (vec off v)
  (dotimes (i 8) (setf (aref vec (+ off i)) (ldb (byte 8 (* 8 i)) v))))

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun make-single-file-romfs (name payload)
  "build a valid RomFS byte list holding one file NAME with PAYLOAD (byte list) in the root folder"
  (let* ((nlen (length name))
         (fent (+ #x20 (logand (+ nlen 3) (lognot 3))))
         (dhash #x50)
         (dtab (+ dhash 12))
         (fhash (+ dtab #x18))
         (ftab (+ fhash 12))
         (fdata #x200)
         (plen (length payload))
         (total (+ fdata (logand (+ plen 15) (lognot 15))))
         (buf (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-le64 buf 0 #x50)
    (put-le64 buf 8 dhash) (put-le64 buf 16 12)
    (put-le64 buf 24 dtab) (put-le64 buf 32 #x18)
    (put-le64 buf 40 fhash) (put-le64 buf 48 12)
    (put-le64 buf 56 ftab) (put-le64 buf 64 fent)
    (put-le64 buf 72 fdata)
    ;; root dir entry + hash
    (dotimes (i 3) (put-le32 buf (+ dhash (* 4 i)) #xFFFFFFFF))
    (put-le32 buf (+ dhash (* 4 (mod 123456789 3))) 0)
    (put-le32 buf dtab 0)
    (put-le32 buf (+ dtab 4) #xFFFFFFFF)
    (put-le32 buf (+ dtab 8) #xFFFFFFFF)
    (put-le32 buf (+ dtab 12) 0)
    (put-le32 buf (+ dtab 16) #xFFFFFFFF)
    (put-le32 buf (+ dtab 20) 0)
    ;; single file entry + hash
    (dotimes (i 3) (put-le32 buf (+ fhash (* 4 i)) #xFFFFFFFF))
    (let ((h 123456789))
      (dotimes (i nlen)
        (setq h (logxor (logior (ash h -5) (logand (ash h 27) #xFFFFFFFF)) (char-code (char name i)))))
      (put-le32 buf (+ fhash (* 4 (mod h 3))) 0))
    (put-le32 buf ftab 0)
    (put-le32 buf (+ ftab 4) #xFFFFFFFF)
    (put-le64 buf (+ ftab 8) 0)
    (put-le64 buf (+ ftab 16) plen)
    (put-le32 buf (+ ftab 24) #xFFFFFFFF)
    (put-le32 buf (+ ftab 28) nlen)
    (dotimes (i nlen) (setf (aref buf (+ ftab #x20 i)) (char-code (char name i))))
    (loop for b in payload for i from 0 do (setf (aref buf (+ fdata i)) b))
    (coerce buf 'list)))

(defun make-plain-nca (tid ctype sec romfs-bytes)
  "build a minimal decrypted NCA3 (plain magic NCA3, crypt=1) with ROMFS-BYTES in section SEC"
  (let* ((rlen (length romfs-bytes))
         (sec-start-blk 6) ; offset #xC00
         (sec-blks (ceiling rlen #x200))
         (total (+ #xC00 (* sec-blks #x200)))
         (buf (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
         (ent (+ #x240 (* #x10 sec)))
         (fsh (+ #x400 (* #x200 sec))))
    ;; NCA3 magic
    (setf (aref buf #x200) (char-code #\N) (aref buf #x201) (char-code #\C)
          (aref buf #x202) (char-code #\A) (aref buf #x203) (char-code #\3))
    (setf (aref buf #x205) ctype)
    (put-le64 buf #x210 tid)
    (put-le32 buf ent sec-start-blk)
    (put-le32 buf (+ ent 4) (+ sec-start-blk sec-blks))
    (setf (aref buf (+ fsh 3)) 3) ; HierarchicalIntegrity (RomFS)
    (setf (aref buf (+ fsh 4)) 1) ; Encryption = None
    (put-le64 buf (+ fsh #x90) 0) ; IVFC level 6 offset within section
    (put-le64 buf (+ fsh #x98) rlen)
    (loop for b in romfs-bytes for i from 0 do (setf (aref buf (+ #xC00 i)) b))
    (coerce buf 'list)))

(defun make-encrypted-nca (tid ctype sec romfs-bytes hdr-key kak-sys sec-key)
  "build a real encrypted NCA3 (AES-XTS header, key-area-key-system-00 encrypted section key, AES-CTR RomFS)"
  (let* ((rlen (length romfs-bytes))
         (sec-start-blk 6) ; offset #xC00
         (sec-blks (ceiling rlen #x200))
         (sec-bytes (* sec-blks #x200))
         (total (+ #xC00 sec-bytes))
         (top *stage-top*)
         (buf (stage-alloc total))
         (hk (stage-alloc 32))
         (kk (stage-alloc 16))
         (sk (stage-alloc 16))
         (iv (stage-alloc 16))
         (ent (+ buf #x240 (* #x10 sec)))
         (fsh (+ buf #x400 (* #x200 sec))))
    (dotimes (i total) (mem-write 8 (+ buf i) 0))
    (loop for b in hdr-key for i from 0 do (mem-write 8 (+ hk i) b))
    (loop for b in kak-sys for i from 0 do (mem-write 8 (+ kk i) b))
    (loop for b in sec-key for i from 0 do (mem-write 8 (+ sk i) b))
    ;; NCA3 header fields
    (mem-write 8 (+ buf #x200) (char-code #\N)) (mem-write 8 (+ buf #x201) (char-code #\C))
    (mem-write 8 (+ buf #x202) (char-code #\A)) (mem-write 8 (+ buf #x203) (char-code #\3))
    (mem-write 8 (+ buf #x205) ctype)
    (mem-write 8 (+ buf #x207) 2) ; key_area_key_system_00
    (dotimes (i 8) (mem-write 8 (+ buf #x210 i) (ldb (byte 8 (* 8 i)) tid)))
    (dotimes (i 4)
      (mem-write 8 (+ ent i) (ldb (byte 8 (* 8 i)) sec-start-blk))
      (mem-write 8 (+ ent 4 i) (ldb (byte 8 (* 8 i)) (+ sec-start-blk sec-blks))))
    ;; Encrypt section key into key area slot 2 (+#x320) with kak-sys (AES-128-ECB)
    (dotimes (i 16) (mem-write 8 (+ buf #x320 i) (mem-read 8 (+ sk i))))
    (aes-set-key kk 128)
    (aes-ecb-encrypt (+ buf #x320) 16)
    ;; Section header: RomFS (hash=3), AES-CTR (crypt=3), counter upper half at +#x140
    (mem-write 8 (+ fsh 3) 3)
    (mem-write 8 (+ fsh 4) 3)
    (dotimes (i 8) (mem-write 8 (+ fsh #x98 i) (ldb (byte 8 (* 8 i)) rlen)))
    (dotimes (i 8) (mem-write 8 (+ fsh #x140 i) (+ #x10 i)))
    ;; Write RomFS at +#xC00 and encrypt with AES-CTR
    (loop for b in romfs-bytes for i from 0 do (mem-write 8 (+ buf #xC00 i) b))
    ;; Counter IV: fsh+#x140..#x147 reversed, then big-endian block index (#xC00 / 16 = #xC0)
    (dotimes (i 8) (mem-write 8 (+ iv i) (mem-read 8 (+ fsh #x140 (- 7 i)))))
    (dotimes (i 8) (mem-write 8 (+ iv 8 i) (ldb (byte 8 (* 8 (- 7 i))) #xC0)))
    (aes-set-key sk 128)
    (aes-set-iv iv)
    (aes-ctr (+ buf #xC00) sec-bytes)
    ;; Encrypt #xC00 header with AES-XTS (big-endian tweak=1, decrypt=0, sector 0..5)
    (aes-xts hk buf #xC00 0 #x200 1 0)
    (let ((out (loop for i below total collect (mem-read 8 (+ buf i)))))
      (setq *stage-top* top)
      out)))

(defun make-bfttf (plain-bytes)
  "encrypt PLAIN-BYTES into a .bfttf byte list (magic 0x36F81A1E, XOR key 0x49621806)"
  (let* ((n (length plain-bytes))
         (padded (logand (+ n 3) (lognot 3)))
         (src (make-array padded :element-type '(unsigned-byte 8) :initial-element 0))
         (out (make-array (+ 8 padded) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for b in plain-bytes for i from 0 do (setf (aref src i) b))
    (put-be32 out 0 #x36F81A1E)
    (put-be32 out 4 (logxor n #x49621806))
    (loop for i from 0 below padded by 4 do
      (let ((w (logior (ash (aref src i) 24) (ash (aref src (+ i 1)) 16)
                       (ash (aref src (+ i 2)) 8) (aref src (+ i 3)))))
        (put-be32 out (+ 8 i) (logxor w #x49621806))))
    (coerce out 'list)))

(defun stage-str (s)
  (let ((p (stage-alloc (length s))))
    (dotimes (i (length s)) (mem-write 8 (+ p i) (char-code (char s i))))
    (values p (length s))))

(defun read-storage-bytes (st off n)
  (request 4 0 (append (words64 off) (words64 n)) :b (list (list +buf+ n)))
  (ask st (format nil "IStorage::Read off=~D n=~D" off n) 0)
  (loop for i below n collect (wr8 (+ +buf+ i))))

(defun open-data-storage (fsp data-id label)
  (request 4 202 (append (list 3 0) (words64 data-id)))
  (ask fsp label 0)
  (or (first *handles*) 0))

;;; ---- Part 1: Fallback without --firmware ------------------------------------------------

(format t "~%---- Part 1: fallback without --firmware~%")
(os.horizon:fw-set-dir 0 0)
(boot)

(let ((fsp (open-service "fsp-srv")))
  ;; NgWord2 fallback
  (let ((st (open-data-storage fsp #x0100000000000823 "OpenDataStorageByDataId NgWord2 (fallback)")))
    (request 4 4 '())
    (ask st "NgWord2 GetSize (fallback)" 2)
    (check "NgWord2 fallback has synthesized RomFS" (> (reply64 0) #x200) t))
  ;; TimeZoneBinary fallback (empty archive)
  (let ((st (open-data-storage fsp #x010000000000080E "OpenDataStorageByDataId TimeZoneBinary (fallback)")))
    (request 4 4 '())
    (ask st "TimeZoneBinary GetSize (fallback)" 2)
    (check "TimeZoneBinary fallback is empty RomFS (0x200 bytes)" (reply64 0) #x200)))

(let ((pl (open-service "pl:u")))
  (request 4 2 (list 0))
  (ask pl "pl:u GetSize 0 (fallback)" 1)
  (check "FontStandard fallback size" (reply32 0) 10))

(let ((setsys (open-service "set:sys")))
  (request 4 3 '() :c (list (list +buf+ #x100)))
  (ask setsys "set:sys GetFirmwareVersion (fallback)" 0)
  (check "FirmwareVersion fallback is 12.1.0" (list (wr8 +buf+) (wr8 (+ +buf+ 1)) (wr8 (+ +buf+ 2))) '(12 1 0)))

;;; ---- Part 2: Loaded firmware (/fw) ------------------------------------------------------

(format t "~%---- Part 2: loaded firmware (/fw)~%")
(defparameter *mii-payload* '(#x4D #x49 #x49 #x46 #x57 #x31 #x32 #x33)) ; "MIIFW123"
(defparameter *err-payload* '(#x45 #x52 #x52 #x45 #x4E #x43 #x33 #x21)) ; "ERRENC3!"
(defparameter *tz-payload* '(#x54 #x5A #x49 #x46 #x32 #x00 #x00 #x00))  ; "TZIF2..."
(defparameter *applet-payload* '(#x41 #x50 #x50 #x54 #x45 #x58 #x54 #x21)) ; "APPTEXT!"
(defparameter *font-std-ttf* '(#x00 #x01 #x00 #x00 #xAA #xBB #xCC #xDD #x11 #x22 #x33 #x44))
;; 15 bytes (non-4-byte-aligned: 3 words + 3 tail bytes) to verify tail XOR decryption
(defparameter *font-ext-ttf* '(#x00 #x01 #x00 #x00 #xEE #xFF #x55 #x66 #x77 #x88 #x99 #x00 #x12 #x34 #x56))
(defparameter *font-kr-ttf*  '(#x00 #x01 #x00 #x00 #x4B #x52 #x46 #x57 #x01 #x02 #x03 #x04 #x05 #x06))

(defparameter *test-hdr-key*
  '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10
    #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1A #x1B #x1C #x1D #x1E #x1F #x20))
(defparameter *test-kak-sys*
  '(#x21 #x22 #x23 #x24 #x25 #x26 #x27 #x28 #x29 #x2A #x2B #x2C #x2D #x2E #x2F #x30))
(defparameter *test-sec-key*
  '(#x41 #x42 #x43 #x44 #x45 #x46 #x47 #x48 #x49 #x4A #x4B #x4C #x4D #x4E #x4F #x50))

(defparameter *sysver-bytes*
  (let ((v (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref v 0) 18 (aref v 1) 1 (aref v 2) 0 (aref v 4) 1)
    (loop for c across "NX" for i from #x08 do (setf (aref v i) (char-code c)))
    (loop for c across "18.1.0" for i from #x68 do (setf (aref v i) (char-code c)))
    (coerce v 'list)))

(defparameter *mii-romfs* (make-single-file-romfs "ShapeHigh.dat" *mii-payload*))
(defparameter *err-romfs* (make-single-file-romfs "errmsg.dat" *err-payload*))
(defparameter *tz-romfs* (make-single-file-romfs "zoneinfo.dat" *tz-payload*))
(defparameter *applet-romfs* (make-single-file-romfs "applet_msg.txt" *applet-payload*))
(defparameter *sysver-romfs* (make-single-file-romfs "file" *sysver-bytes*))
(defparameter *font-std-romfs* (make-single-file-romfs "nintendo_udsg-r_std_003.bfttf" (make-bfttf *font-std-ttf*)))

(ref-host-file-put "/fw/prod.keys"
                   (map 'list #'char-code
                        (concatenate 'string
                                     "header_key = 0102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f20"
                                     (string #\Newline)
                                     "key_area_key_system_00 = 2122232425262728292a2b2c2d2e2f30"
                                     (string #\Newline))))
(setq os.horizon:*ref-nx-keys-paths* (list "/fw/prod.keys" nil))

(ref-host-file-put "/fw/registered/00000000000000000000000000000801.nca"
                   (make-encrypted-nca #x0100000000000801 3 0 *err-romfs*
                                       *test-hdr-key* *test-kak-sys* *test-sec-key*))
(ref-host-file-put "/fw/registered/00000000000000000000000000000802.nca"
                   (make-plain-nca #x0100000000000802 3 0 *mii-romfs*))
(ref-host-file-put "/fw/registered/00000000000000000000000000000809.nca"
                   (make-plain-nca #x0100000000000809 3 0 *sysver-romfs*))
(ref-host-file-put "/fw/registered/00000000000000000000000000000811.nca"
                   (make-plain-nca #x0100000000000811 3 0 *font-std-romfs*))
(ref-host-file-put "/fw/registered/00000000000000000000000000001008.nca"
                   (make-plain-nca #x0100000000001008 0 1 *applet-romfs*))
(ref-host-file-put "/fw/system/archives/010000000000080e.romfs" *tz-romfs*)
(ref-host-file-put "/fw/fonts/FontNintendoExtended.bfttf" (make-bfttf *font-ext-ttf*))
(ref-host-file-put "/fw/fonts/FontKorean.ttf" *font-kr-ttf*)

(multiple-value-bind (p n) (stage-str "/fw")
  (os.horizon:fw-set-dir p n))
(boot)

(check "firmware scan indexed 6 archives (including encrypted NCA3)" (os.horizon:fw-entry-count) 6)

;; 2a. fsp-srv OpenDataStorageByDataId & OpenDataStorageByProgramId
(let ((fsp (open-service "fsp-srv")))
  ;; ErrorMessage from AES-XTS + AES-CTR encrypted NCA3
  (let ((st (open-data-storage fsp #x0100000000000801 "OpenDataStorageByDataId ErrorMessage (encrypted NCA3)")))
    (request 4 4 '())
    (ask st "ErrorMessage GetSize (encrypted NCA3)" 2)
    (check "ErrorMessage size matches encrypted NCA3 RomFS" (reply64 0) (length *err-romfs*))
    (check "ErrorMessage payload decrypted from encrypted NCA3" (read-storage-bytes st #x200 8) *err-payload*))
  ;; MiiModel from NCA
  (let ((st (open-data-storage fsp #x0100000000000802 "OpenDataStorageByDataId MiiModel (firmware NCA)")))
    (request 4 4 '())
    (ask st "MiiModel GetSize (firmware)" 2)
    (check "MiiModel size matches firmware NCA RomFS" (reply64 0) (length *mii-romfs*))
    (check "MiiModel payload matches firmware NCA" (read-storage-bytes st #x200 8) *mii-payload*))
  ;; TimeZoneBinary from system/archives/<id>.romfs
  (let ((st (open-data-storage fsp #x010000000000080E "OpenDataStorageByDataId TimeZoneBinary (system/archives)")))
    (request 4 4 '())
    (ask st "TimeZoneBinary GetSize (firmware)" 2)
    (check "TimeZoneBinary size matches extracted RomFS" (reply64 0) (length *tz-romfs*))
    (check "TimeZoneBinary payload matches extracted RomFS" (read-storage-bytes st #x200 8) *tz-payload*))
  ;; NgWord2 absent from /fw -> clean fallback
  (let ((st (open-data-storage fsp #x0100000000000823 "OpenDataStorageByDataId NgWord2 (fallback when absent)")))
    (request 4 4 '())
    (ask st "NgWord2 GetSize (fallback)" 2)
    (check "NgWord2 still falls back to synthesized RomFS" (> (reply64 0) #x200) t))
  ;; Library Applet Program NCA via OpenDataStorageByProgramId
  (request 4 201 (words64 #x0100000000001008))
  (ask fsp "OpenDataStorageByProgramId Applet (firmware NCA)" 0)
  (let ((st (or (first *handles*) 0)))
    (request 4 4 '())
    (ask st "Applet GetSize (firmware)" 2)
    (check "Applet size matches firmware Program NCA RomFS" (reply64 0) (length *applet-romfs*))
    (check "Applet payload matches firmware Program NCA" (read-storage-bytes st #x200 8) *applet-payload*)))

;; 2b. pl:u shared fonts (NCA .bfttf + fonts/*.bfttf + fonts/*.ttf + stand-in fallbacks)
(let ((pl (open-service "pl:u"))
      (sizes nil)
      (offs nil))
  (dotimes (type 6)
    (request 4 2 (list type))
    (ask pl (format nil "pl:u GetSize ~D (firmware)" type) 1)
    (push (reply32 0) sizes)
    (request 4 3 (list type))
    (ask pl (format nil "pl:u GetSharedMemoryAddressOffset ~D (firmware)" type) 1)
    (push (reply32 0) offs))
  (setq sizes (reverse sizes) offs (reverse offs))
  (check "font sizes: 0=NCA(12) 1=fallback(11) 2=alias1(11) 3=fallback(13) 4=ttf(14) 5=bfttf(15)"
         sizes '(12 11 11 13 14 15))
  (let ((base (os.horizon.kernel::shm-backing os.horizon.service::*pl-shm*)))
    (check "FontStandard bytes decrypted from firmware NCA .bfttf"
           (loop for i below 12 collect (wr8 (+ base (nth 0 offs) i))) *font-std-ttf*)
    (check "FontStandard header magic & padded size"
           (list (wr32 (+ base (nth 0 offs) -8)) (logxor (be32 (+ base (nth 0 offs) -4)) #x49621806))
           '(#x18029A7F 12))
    (check "FontKorean bytes loaded from /fw/fonts/FontKorean.ttf"
           (loop for i below 14 collect (wr8 (+ base (nth 4 offs) i))) *font-kr-ttf*)
    (check "FontNintendoExtended 15-byte non-4B-aligned .bfttf decrypted with tail XOR"
           (loop for i below 15 collect (wr8 (+ base (nth 5 offs) i))) *font-ext-ttf*)))

;; 2c. set:sys GetFirmwareVersion from SystemVersion (0100000000000809)
(let ((setsys (open-service "set:sys")))
  (request 4 3 '() :c (list (list +buf+ #x100)))
  (ask setsys "set:sys GetFirmwareVersion (firmware 18.1.0)" 0)
  (check "FirmwareVersion loaded from 0100000000000809"
         (list (wr8 +buf+) (wr8 (+ +buf+ 1)) (wr8 (+ +buf+ 2)) (wr8 (+ +buf+ #x68)) (wr8 (+ +buf+ #x69)))
         (list 18 1 0 (char-code #\1) (char-code #\8))))

(format t "requests with no body here: ~D, to undeclared commands: ~D~%" *ipc-todo* *ipc-unknown*)
