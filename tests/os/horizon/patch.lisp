;;;; patch.lisp - Horizon ExeFS code patcher (IPS, IPS32, PCHTXT) and multi-mod precedence tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon)

(defvar *hp-fails* 0)

(defun hp-check (label got expected)
  (unless (= got expected)
    (incf *hp-fails*)
    (format t "FAIL ~A: got ~X want ~X~%" label got expected)))

(defun hp-stage-bytes (bytes)
  (let* ((n (length bytes))
         (p (stage-alloc n)))
    (loop for b in bytes for i from 0 do (mem-write 8 (+ p i) b))
    p))

(defun hp-stage-str (s)
  (let* ((n (length s))
         (p (stage-alloc n)))
    (dotimes (i n) (mem-write 8 (+ p i) (char-code (char s i))))
    p))

(defun hp-str-bytes (s)
  (loop for c across s collect (char-code c)))

(defun hp-clear-wide (base size)
  (dotimes (i size) (ww8 (+ base i) 0)))

(stage-reset)
(module-reset)

(let* ((mname (hp-stage-str "main"))
       (m (module-add +mod-nso+ mname 4 #x1000 0))
       (base (aref *mod-base* m))
       (size (aref *mod-size* m)))
  (hp-clear-wide base #x200)

  ;;; 1. IPS: standard record + RLE record + header < 0x100 skip + header straddle
  (let* ((ips (append
                (hp-str-bytes "PATCH")
                ;; header-only write at 0x000040 (4 bytes): must be skipped
                '(#x00 #x00 #x40  #x00 #x04  #xDE #xAD #xBE #xEF)
                ;; straddling header write at 0x0000FE (4 bytes: skip FE,FF; write 33,44 to base+0,base+1)
                '(#x00 #x00 #xFE  #x00 #x04  #x11 #x22 #x33 #x44)
                ;; standard write at 0x000104 (4 bytes: 1F 20 03 D5 -> base+0x04..0x07)
                '(#x00 #x01 #x04  #x00 #x04  #x1F #x20 #x03 #xD5)
                ;; RLE write at 0x000110 (6 bytes of 0xAA -> base+0x10..0x15)
                '(#x00 #x01 #x10  #x00 #x00  #x00 #x06 #xAA)
                (hp-str-bytes "EOF")))
         (top *stage-top*)
         (f (hp-stage-bytes ips)))
    (hp-check "ips-rc" (ips-apply f (length ips) base size) 0)
    (hp-check "ips-straddle-0" (wr8 (+ base 0)) #x33)
    (hp-check "ips-straddle-1" (wr8 (+ base 1)) #x44)
    (hp-check "ips-std-0" (wr8 (+ base #x04)) #x1F)
    (hp-check "ips-std-3" (wr8 (+ base #x07)) #xD5)
    (dotimes (k 6) (hp-check "ips-rle" (wr8 (+ base #x10 k)) #xAA))
    (hp-check "ips-rle-after" (wr8 (+ base #x16)) 0)
    (setq *stage-top* top))

  ;;; 2. IPS error cases (bad magic, truncated, out-of-bounds)
  (let* ((top *stage-top*)
         (bad-magic (hp-stage-bytes (hp-str-bytes "NOPE!")))
         (trunc (hp-stage-bytes (append (hp-str-bytes "PATCH") '(#x00 #x01 #x00 #x00 #x04 #xAA))))
         (oob (hp-stage-bytes (append (hp-str-bytes "PATCH")
                                      '(#x00 #x11 #x00 #x00 #x02 #x77 #x88)
                                      (hp-str-bytes "EOF")))))
    (hp-check "ips-bad-magic" (ips-apply bad-magic 5 base size) -1)
    (hp-check "ips-trunc" (ips-apply trunc 11 base size) -1)
    (hp-check "ips-oob" (ips-apply oob 15 base size) -1)
    (setq *stage-top* top))

  ;;; 3. IPS32: standard record + RLE record + EEOF
  (let* ((ips32 (append
                  (hp-str-bytes "IPS32")
                  ;; standard write at 0x00000120 (3 bytes: A1 B2 C3 -> base+0x20..0x22)
                  '(#x00 #x00 #x01 #x20  #x00 #x03  #xA1 #xB2 #xC3)
                  ;; RLE write at 0x00000130 (4 bytes of 0x55 -> base+0x30..0x33)
                  '(#x00 #x00 #x01 #x30  #x00 #x00  #x00 #x04 #x55)
                  (hp-str-bytes "EEOF")))
         (top *stage-top*)
         (f (hp-stage-bytes ips32)))
    (hp-check "ips32-rc" (ips-apply f (length ips32) base size) 0)
    (hp-check "ips32-std-0" (wr8 (+ base #x20)) #xA1)
    (hp-check "ips32-std-2" (wr8 (+ base #x22)) #xC3)
    (dotimes (k 4) (hp-check "ips32-rle" (wr8 (+ base #x30 k)) #x55))
    (setq *stage-top* top))

  ;;; 4. PCHTXT: @nsobid-, @enabled/@disabled, @flag offset_shift, @flag print_values, @little/@big, @stop,
  ;;;    quoted string with escapes, comments, duplicate offset override, and 2-pass atomicity on error
  (let* ((txt (format nil
                      "@nsobid-0123456789ABCDEF~%~
                       @flag print_values~%~
                       @flag offset_shift 0x100~%~
                       @little~%~
                       @disabled~%~
                       00000050 DEADBEEF // disabled must not write~%~
                       @enabled~%~
                       00000050 11223344 # comment~%~
                       00000050 55667788 // overwrites same offset~%~
                       @big~%~
                       @flag offset_shift -0x10~%~
                       00000170 \"hi\\n\"~%~
                       @stop~%~
                       00000050 FFFFFFFF~%~
                       @invalid_after_stop~%"))
         (top *stage-top*)
         (f (hp-stage-str txt))
         (bid (make-array 32 :element-type 'u8 :initial-element 0)))
    (hp-check "pch-bid-found" (pchtxt-build-id f (length txt) bid) 1)
    (hp-check "pch-bid-0" (aref bid 0) #x01)
    (hp-check "pch-bid-7" (aref bid 7) #xEF)
    (hp-check "pch-bid-8" (aref bid 8) 0)
    (hp-check "pch-rc" (pchtxt-apply f (length txt) base size) 0)
    ;; 0x50 + shift 0x100 = 0x150 -> base + 0x50
    (hp-check "pch-ovw-0" (wr8 (+ base #x50)) #x55)
    (hp-check "pch-ovw-3" (wr8 (+ base #x53)) #x88)
    ;; 0x170 + shift (-0x10) = 0x160 -> base + 0x60: "hi\n"
    (hp-check "pch-str-0" (wr8 (+ base #x60)) (char-code #\h))
    (hp-check "pch-str-1" (wr8 (+ base #x61)) (char-code #\i))
    (hp-check "pch-str-2" (wr8 (+ base #x62)) 10)
    (setq *stage-top* top))

  ;;; PCHTXT error atomicity: bad line later must leave earlier line unwritten
  (let* ((bad-txt (format nil "@enabled~%00000180 CAFE~%00000184 NOTHEX~%"))
         (top *stage-top*)
         (f (hp-stage-str bad-txt)))
    (hp-check "pch-bad-rc" (pchtxt-apply f (length bad-txt) base size) -1)
    (hp-check "pch-atomic" (wr8 (+ base #x80)) 0)
    (setq *stage-top* top))

  ;;; 5. Build-ID matching (trailing zero truncation), program-add-mods-dir (.hidden skip + sorted order),
  ;;;    multi-mod precedence (later mod wins for both patches and ExeFS overrides), program-set-mod compat
  ;; Module build ID: 01 23 45 67 89 AB CD EF 00 00 ... (little-endian in *mod-build-id-0*)
  (setf (aref *mod-build-id-0* m) #xEFCDAB8967452301
        (aref *mod-build-id-1* m) 0
        (aref *mod-build-id-2* m) 0
        (aref *mod-build-id-3* m) 0)
  ;; Hidden mod (must be skipped by program-add-mods-dir)
  (ref-host-file-put "mods/.hidden/exefs/0123456789abcdef.ips"
                     (append (hp-str-bytes "PATCH")
                             '(#x00 #x01 #x90 #x00 #x01 #xEE)
                             (hp-str-bytes "EOF")))
  ;; First mod: short lowercase build ID .ips writes 0x11 at +0x90 and 0x22 at +0x91
  (ref-host-file-put "mods/01_first/exefs/0123456789abcdef.ips"
                     (append (hp-str-bytes "PATCH")
                             '(#x00 #x01 #x90 #x00 #x02 #x11 #x22)
                             (hp-str-bytes "EOF")))
  (ref-host-file-put "mods/01_first/exefs/override.bin" '(#x10 #x20))
  ;; Second mod: matching PCHTXT (with extra trailing zeros, uppercase) overwrites +0x91 with 0x99
  (ref-host-file-put "mods/02_second/exefs/win.pchtxt"
                     (hp-str-bytes (format nil "@nsobid-0123456789ABCDEF00000000~%@enabled~%00000191 99~%")))
  ;; Second mod: non-matching PCHTXT must not apply
  (ref-host-file-put "mods/02_second/exefs/wrong.pchtxt"
                     (hp-str-bytes (format nil "@nsobid-DEADBEEF~%@enabled~%00000190 FF~%")))
  (ref-host-file-put "mods/02_second/exefs/override.bin" '(#x30 #x40))
  ;; Third mod added via program-add-mod: overwrites +0x92 with 0x77
  (ref-host-file-put "extra_mod/exefs/0123456789ABCDEF0000.IPS"
                     (append (hp-str-bytes "PATCH")
                             '(#x00 #x01 #x92 #x00 #x01 #x77)
                             (hp-str-bytes "EOF")))

  ;; Test program-set-mod backwards compatibility
  (let* ((top *stage-top*)
         (p1 (hp-stage-str "mods/01_first")))
    (program-set-mod p1 13)
    (hp-check "set-mod-count" *mod-dir-count* 1)
    (hp-check "set-mod-len" *mod-dir-len* 13)
    (program-set-mod 0 0)
    (hp-check "clear-mod-count" *mod-dir-count* 0)
    (hp-check "clear-mod-len" *mod-dir-len* 0)
    (setq *stage-top* top))

  ;; Test program-add-mods-dir + program-add-mod + mod-apply-patches + exefs-mod-stage precedence
  (let* ((top *stage-top*)
         (pm (hp-stage-str "mods"))
         (pe (hp-stage-str "extra_mod"))
         (pn (hp-stage-str "override.bin")))
    (program-add-mods-dir pm 4)
    (hp-check "mods-dir-count" *mod-dir-count* 2)
    (program-add-mod pe 9)
    (hp-check "mods-total-count" *mod-dir-count* 3)
    (hp-check "applied-count" (mod-apply-patches m) 3)
    (hp-check "prec-01-kept" (wr8 (+ base #x90)) #x11)
    (hp-check "prec-02-wins" (wr8 (+ base #x91)) #x99)
    (hp-check "prec-03-wins" (wr8 (+ base #x92)) #x77)
    (let ((ov (exefs-mod-stage pn 12)))
      (hp-check "exefs-ov-found" (if (/= ov 0) 1 0) 1)
      (hp-check "exefs-ov-b0" (mem-read 8 ov) #x30)
      (hp-check "exefs-ov-b1" (mem-read 8 (+ ov 1)) #x40))
    (program-set-mod 0 0)
    (setq *stage-top* top)))

(format t "horizon_patch fails=~D~%" *hp-fails*)
(when (> *hp-fails* 0) (error "horizon_patch failed"))
