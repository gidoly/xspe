;;;; wii_hle_ios_batch162.lisp - Wii HLE IOS Batch 162:
;;;;   - /dev/fs: ISFS_CREATEFILE (#x09), ISFS_SETATTR (#x05), ISFS_GETATTR (#x06)
;;;;     including 76-byte FSAttr trailing pad zeroing, ISFS_READDIR (#x04) count-only
;;;;     form, ISFS_GETSTATS (#x02), and ISFS_FORMAT (#x01) reset verification.
;;;;   - /dev/es: ES_GETDEVICEID (#x07), ES_GETBOOT2VERSION (#x1C),
;;;;     ES_GETCONSUMPTION (#x18), ES_ADDTICKET (#x01), full ES_ADDTITLESTART..FINISH
;;;;     (#x02..#x06) with multi-chunk ES_ADDCONTENTDATA, ES_ADDTITLECANCEL (#x17),
;;;;     ES_DELETETITLECONTENT (#x24), and ES_DELETETITLE (#x22).
;;;;   - /dev/aes & /dev/sha: multi-chunk (> 4096B) AES-128-CBC round-trip with IV
;;;;     chaining and unaligned check, plus multi-chunk SHA-1 streaming with 56-byte
;;;;     2-block padding boundary and unaligned check.
;;;;   - /dev/usb/oh1/57e/305: calibration EEPROM reads at 0xA40020..0xA400FF for
;;;;     Classic Controller Pro (mirror 0x30..0x3F), MotionPlus (fast 0x20..0x2F and
;;;;     slow 0x30..0x3F), and Balance Board (trailer 0x3C..0x3F and ref temp 0x60..0x61).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r16 (pa) (gc-read16 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(defun w16le (pa v)
  (w8 pa (logand v #xFF))
  (w8 (+ pa 1) (logand (ash v -8) #xFF)))

(defun write-cstr (pa s)
  (dotimes (i (length s))
    (w8 (+ pa i) (char-code (char s i))))
  (w8 (+ pa (length s)) 0))

(defun ipc-ack ()
  (w32 #x0D000004 #x16)
  (w32 #x0D000030 +hw-irq-ipc+))

(defun ipc-send (req-pa)
  (w32 #x0D000000 req-pa)
  (w32 #x0D000004 #x11))

(defun ipc-sync (req-pa)
  (ipc-send req-pa)
  (let ((res (r32 (+ req-pa 4))))
    (ipc-ack)
    res))

(defun ipc-open (req-pa path-pa path mode)
  (write-cstr path-pa path)
  (w32 req-pa 1)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) 0)
  (w32 (+ req-pa 12) path-pa)
  (w32 (+ req-pa 16) mode)
  (ipc-sync req-pa))

(defun ipc-close (req-pa fd)
  (w32 req-pa 2)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (ipc-sync req-pa))

(defun ipc-ioctl (req-pa fd ioctl in-pa in-len out-pa out-len)
  (w32 req-pa 6)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-pa)
  (w32 (+ req-pa 20) in-len)
  (w32 (+ req-pa 24) out-pa)
  (w32 (+ req-pa 28) out-len)
  (ipc-sync req-pa))

(defun ipc-ioctlv (req-pa fd ioctl in-cnt out-cnt vec-pa)
  (w32 req-pa 7)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-cnt)
  (w32 (+ req-pa 20) out-cnt)
  (w32 (+ req-pa 24) vec-pa)
  (ipc-sync req-pa))

(defun set-vec (vec-pa idx ptr len)
  (w32 (+ vec-pa (* idx 8)) ptr)
  (w32 (+ vec-pa (* idx 8) 4) len))

(defun bt-write-acl-hdr (buf handle dcid plen)
  (w16le buf (logior handle #x2000))
  (w16le (+ buf 2) (+ 4 plen))
  (w16le (+ buf 4) plen)
  (w16le (+ buf 6) dcid))

(defun bt-blk-out (req fd vec ep-pa len-pa buf total-len)
  (w8 ep-pa #x02)
  (w16 len-pa total-len)
  (set-vec vec 0 ep-pa 1)
  (set-vec vec 1 len-pa 2)
  (set-vec vec 2 buf total-len)
  (ipc-ioctlv req fd 1 3 0 vec))

(defun bt-blk-in-sync (req fd vec ep-pa len-pa buf max-len)
  (w8 ep-pa #x82)
  (w16 len-pa max-len)
  (set-vec vec 0 ep-pa 1)
  (set-vec vec 1 len-pa 2)
  (set-vec vec 2 buf max-len)
  (ipc-ioctlv req fd 1 2 1 vec))

(defun wm-write-reg8 (req-out req-in fd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf addr val)
  (bt-write-acl-hdr outbuf #x000B #x0041 8)
  (w8 (+ outbuf 8) #xA2)
  (w8 (+ outbuf 9) #x16)
  (w8 (+ outbuf 10) #x04)
  (w8 (+ outbuf 11) (logand (ash addr -16) #xFF))
  (w8 (+ outbuf 12) (logand (ash addr -8) #xFF))
  (w8 (+ outbuf 13) (logand addr #xFF))
  (w8 (+ outbuf 14) 1)
  (w8 (+ outbuf 15) val)
  (bt-blk-out req-out fd vec-out ep-out len-out outbuf 16)
  (bt-blk-in-sync req-in fd vec-in ep-in len-in inbuf 64))

(defun wm-read-reg (req-out req-in fd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf addr sz)
  (bt-write-acl-hdr outbuf #x000B #x0041 8)
  (w8 (+ outbuf 8) #xA2)
  (w8 (+ outbuf 9) #x17)
  (w8 (+ outbuf 10) #x04)
  (w8 (+ outbuf 11) (logand (ash addr -16) #xFF))
  (w8 (+ outbuf 12) (logand (ash addr -8) #xFF))
  (w8 (+ outbuf 13) (logand addr #xFF))
  (w8 (+ outbuf 14) (logand (ash sz -8) #xFF))
  (w8 (+ outbuf 15) (logand sz #xFF))
  (bt-blk-out req-out fd vec-out ep-out len-out outbuf 16)
  (bt-blk-in-sync req-in fd vec-in ep-in len-in inbuf 64))

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

;; ---- 1. /dev/fs: CREATEFILE, SETATTR, GETATTR (76B pad zeroing), READDIR count, FORMAT ----
(let ((req #x10001000) (path #x10001100) (vec #x10001200)
      (attr-in #x10001300) (attr-out #x10001400) (stat #x10001500)
      (cnt-pa #x10001540))
  (let ((fd (ipc-open req path "/dev/fs" 0)))
    (dotimes (i 76) (w8 (+ attr-in i) 0) (w8 (+ attr-out i) #xAA))
    (w32 attr-in #x00001234)
    (w16 (+ attr-in 4) #x3031)
    (write-cstr (+ attr-in 6) "/tmp/b162.bin")
    (w8 (+ attr-in 70) 3) (w8 (+ attr-in 71) 2) (w8 (+ attr-in 72) 1) (w8 (+ attr-in 73) #x07)
    (let ((rc-mk (ipc-ioctl req fd #x09 attr-in 76 0 0)))
      ;; Update perms/attr via ISFS_SETATTR
      (w32 attr-in #x00005678)
      (w16 (+ attr-in 4) #x3032)
      (w8 (+ attr-in 70) 3) (w8 (+ attr-in 71) 3) (w8 (+ attr-in 72) 0) (w8 (+ attr-in 73) #x05)
      (let* ((rc-sa (ipc-ioctl req fd #x05 attr-in 76 0 0))
             (rc-ga (ipc-ioctl req fd #x06 (+ attr-in 6) 64 attr-out 76))
             (uid (r32 attr-out))
             (gid (r16 (+ attr-out 4)))
             (p70 (r8 (+ attr-out 70))) (p71 (r8 (+ attr-out 71)))
             (p72 (r8 (+ attr-out 72))) (p73 (r8 (+ attr-out 73)))
             (pad74 (r8 (+ attr-out 74))) (pad75 (r8 (+ attr-out 75))))
        ;; Missing path -> -106 (#xFFFFFF96)
        (write-cstr path "/tmp/nope.bin")
        (let ((rc-miss (ipc-ioctl req fd #x06 path 64 attr-out 76)))
          ;; READDIR count-only on /tmp -> 1
          (write-cstr path "/tmp")
          (set-vec vec 0 path 64)
          (set-vec vec 1 cnt-pa 4)
          (let* ((rc-rd (ipc-ioctlv req fd #x04 1 1 vec))
                 (tmp-cnt (r32 cnt-pa))
                 (rc-st1 (ipc-ioctl req fd #x02 0 0 stat 28))
                 (ino1 (r32 (+ stat 24)))
                 (rc-fmt (ipc-ioctl req fd #x01 0 0 0 0))
                 (rc-st2 (ipc-ioctl req fd #x02 0 0 stat 28))
                 (ino2 (r32 (+ stat 24))))
            (format t "fs: mk ~D sa ~D ga ~D uid ~8,'0X gid ~4,'0X perm ~D/~D/~D attr ~2,'0X pad ~2,'0X/~2,'0X miss ~8,'0X rd ~D cnt ~D st1 ~D ino1 ~D fmt ~D st2 ~D ino2 ~D~%"
                    rc-mk rc-sa rc-ga uid gid p70 p71 p72 p73 pad74 pad75
                    rc-miss rc-rd tmp-cnt rc-st1 ino1 rc-fmt rc-st2 ino2)))))
    (ipc-close req fd)))

;; ---- 2. /dev/es: device/boot2/consumption + full import/cancel/delete lifecycle ----
(let ((req #x10002000) (path #x10002100) (vec #x10002200)
      (out4 #x10002300) (tik #x10002400) (tmd #x10002800)
      (tid #x10002B00) (cid #x10002B10) (cfd #x10002B20)
      (chunk1 #x10002B40) (chunk2 #x10002B80))
  (let ((fd (ipc-open req path "/dev/es" 0)))
    (set-vec vec 0 out4 4)
    (let ((r-dev (ipc-ioctlv req fd #x07 0 1 vec))
          (dev (r32 out4))
          (r-b2 (ipc-ioctlv req fd #x1C 0 1 vec))
          (b2 (r32 out4))
          (r-con (ipc-ioctlv req fd #x18 0 1 vec))
          (con (r32 out4)))
      (format t "es-info: dev ~D/~8,'0X b2 ~D/~D con ~D/~D~%" r-dev dev r-b2 b2 r-con con))

    ;; Prepare ticket (676B) & TMD (520B) for title 00010001/42313632
    (dotimes (i 676) (w8 (+ tik i) 0))
    (w32 (+ tik #x1DC) #x00010001)
    (w32 (+ tik #x1E0) #x42313632)
    (dotimes (i 520) (w8 (+ tmd i) 0))
    (w32 (+ tmd #x18C) #x00010001)
    (w32 (+ tmd #x190) #x42313632)
    (w32 tid #x00010001)
    (w32 (+ tid 4) #x42313632)
    (w32 cid #x00000007)
    (w32 cfd 0)
    (dotimes (i 16) (w8 (+ chunk1 i) (+ #x10 i)))
    (dotimes (i 16) (w8 (+ chunk2 i) (+ #xA0 i)))

    ;; Cancel while mid-content-import, then verify second cancel fails
    (set-vec vec 0 tmd 520)
    (let ((r-s0 (ipc-ioctlv req fd #x02 1 0 vec)))
      (set-vec vec 0 tid 8)
      (set-vec vec 1 cid 4)
      (let ((r-cs0 (ipc-ioctlv req fd #x03 2 0 vec))
            (r-can1 (ipc-ioctlv req fd #x17 0 0 vec))
            (r-can2 (ipc-ioctlv req fd #x17 0 0 vec)))
        (format t "es-cancel: s0 ~D cs0 ~D can1 ~D can2 ~8,'0X~%" r-s0 r-cs0 r-can1 r-can2)))

    ;; Full import: ticket -> start -> content start -> 2x data chunks -> content finish -> finish
    (set-vec vec 0 tik 676)
    (let ((r-tik (ipc-ioctlv req fd #x01 1 0 vec)))
      (set-vec vec 0 tmd 520)
      (let ((r-st (ipc-ioctlv req fd #x02 1 0 vec)))
        (set-vec vec 0 tid 8)
        (set-vec vec 1 cid 4)
        (let ((r-cs (ipc-ioctlv req fd #x03 2 0 vec)))
          (set-vec vec 0 cfd 4)
          (set-vec vec 1 chunk1 16)
          (let ((r-d1 (ipc-ioctlv req fd #x04 2 0 vec)))
            (set-vec vec 1 chunk2 16)
            (let ((r-d2 (ipc-ioctlv req fd #x04 2 0 vec)))
              (set-vec vec 0 cfd 4)
              (let ((r-cf (ipc-ioctlv req fd #x05 1 0 vec))
                    (r-tf (ipc-ioctlv req fd #x06 0 0 vec)))
                (set-vec vec 0 tid 8)
                (let ((r-dc (ipc-ioctlv req fd #x24 1 0 vec))
                      (r-dt1 (ipc-ioctlv req fd #x22 1 0 vec))
                      (r-dt2 (ipc-ioctlv req fd #x22 1 0 vec)))
                  (format t "es-import: tik ~D st ~D cs ~D d1 ~D d2 ~D cf ~D tf ~D dc ~D dt1 ~D dt2 ~8,'0X~%"
                          r-tik r-st r-cs r-d1 r-d2 r-cf r-tf r-dc r-dt1 r-dt2))))))))
    (ipc-close req fd)))

;; ---- 3. /dev/aes & /dev/sha: multi-chunk (> 4096B) streaming & edge cases ----
(let ((req #x10003000) (path #x10003100) (vec #x10003200)
      (key #x10003300) (iv-e #x10003320) (iv-d #x10003340)
      (plain #x10004000) (cipher #x10006000) (dec #x10008000)
      (ctx #x1000A000) (tail56 #x1000A100) (dig #x1000A200)
      (sz 4160))
  (dotimes (i 16)
    (w8 (+ key i) (logand (+ #x2B i) #xFF))
    (w8 (+ iv-e i) (logand (+ #x11 i) #xFF))
    (w8 (+ iv-d i) (logand (+ #x11 i) #xFF)))
  (dotimes (i sz)
    (w8 (+ plain i) (logand i #xFF)))
  (dotimes (i 56)
    (w8 (+ tail56 i) (logand (+ (* i 3) 7) #xFF)))

  ;; /dev/aes multi-chunk round-trip + unaligned rejection
  (let ((afd (ipc-open req path "/dev/aes" 0)))
    (set-vec vec 0 plain 15) (set-vec vec 1 key 16)
    (set-vec vec 2 cipher 16) (set-vec vec 3 iv-e 16)
    (let ((r-bad (ipc-ioctlv req afd #x02 2 2 vec)))
      (set-vec vec 0 plain sz) (set-vec vec 2 cipher sz)
      (let ((r-enc (ipc-ioctlv req afd #x02 2 2 vec)))
        (set-vec vec 0 cipher sz) (set-vec vec 2 dec sz) (set-vec vec 3 iv-d 16)
        (let ((r-dec (ipc-ioctlv req afd #x03 2 2 vec))
              (bad 0) (iv-eq 1))
          (dotimes (i sz)
            (when (/= (r8 (+ plain i)) (r8 (+ dec i)))
              (setq bad (+ bad 1))))
          (dotimes (i 16)
            (when (/= (r8 (+ iv-e i)) (r8 (+ iv-d i)))
              (setq iv-eq 0)))
          (format t "aes-mc: bad ~8,'0X enc ~D dec ~D diff ~D iv-eq ~D~%"
                  r-bad r-enc r-dec bad iv-eq))))
    (ipc-close req afd))

  ;; /dev/sha multi-chunk (4160B update + 56B 2-block final) + unaligned rejection
  (let ((sfd (ipc-open req path "/dev/sha" 0)))
    (set-vec vec 0 ctx 28)
    (let ((r-init (ipc-ioctlv req sfd #x00 0 1 vec)))
      (set-vec vec 0 plain 63) (set-vec vec 1 ctx 28)
      (let ((r-ubad (ipc-ioctlv req sfd #x01 1 1 vec)))
        (set-vec vec 0 plain sz) (set-vec vec 1 ctx 28)
        (let ((r-upd (ipc-ioctlv req sfd #x01 1 1 vec)))
          (set-vec vec 0 tail56 56) (set-vec vec 1 ctx 28) (set-vec vec 2 dig 20)
          (let ((r-fin (ipc-ioctlv req sfd #x02 1 2 vec)))
            (format t "sha-mc: init ~D ubad ~8,'0X upd ~D fin ~D dig ~8,'0X~8,'0X~8,'0X~8,'0X~8,'0X~%"
                    r-init r-ubad r-upd r-fin
                    (r32 dig) (r32 (+ dig 4)) (r32 (+ dig 8))
                    (r32 (+ dig 12)) (r32 (+ dig 16)))))))
    (ipc-close req sfd)))

;; ---- 4. /dev/usb/oh1/57e/305: calibration EEPROM reads (CCP, MotionPlus, Balance Board) ----
(let ((req0 #x1000B000) (path #x1000B100)
      (req-in #x1000B200) (req-out #x1000B240)
      (vec-in #x1000B300) (vec-out #x1000B340)
      (ep-in #x1000B3A0) (len-in #x1000B3A4)
      (ep-out #x1000B3B0) (len-out #x1000B3B4)
      (inbuf #x1000B400) (outbuf #x1000B500))
  (let ((btfd (ipc-open req0 path "/dev/usb/oh1/57e/305" 0)))
    (w8 ep-in #x81) (w16 len-in 64)
    (set-vec vec-in 0 ep-in 1) (set-vec vec-in 1 len-in 2) (set-vec vec-in 2 inbuf 64)
    (w8 outbuf #x03) (w8 (+ outbuf 1) #x0C) (w8 (+ outbuf 2) 0)
    (dotimes (i 6) (set-vec vec-out i (+ outbuf 32) 2))
    (set-vec vec-out 6 outbuf 3)
    (ipc-ioctlv req-out btfd 0 6 1 vec-out)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)
    (w8 outbuf #x05) (w8 (+ outbuf 1) #x04) (w8 (+ outbuf 2) 13)
    (w8 (+ outbuf 3) #x01) (w8 (+ outbuf 4) #x00) (w8 (+ outbuf 5) #x00)
    (w8 (+ outbuf 6) #xAB) (w8 (+ outbuf 7) #x17) (w8 (+ outbuf 8) #x00)
    (set-vec vec-out 6 outbuf 16)
    (ipc-ioctlv req-out btfd 0 6 1 vec-out)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)

    (bt-write-acl-hdr outbuf #x000B #x0001 8)
    (w8 (+ outbuf 8) #x02) (w8 (+ outbuf 9) 1) (w16le (+ outbuf 10) 4)
    (w16le (+ outbuf 12) #x0011) (w16le (+ outbuf 14) #x0060)
    (bt-blk-out req-out btfd vec-out ep-out len-out outbuf 16)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)

    (bt-write-acl-hdr outbuf #x000B #x0001 8)
    (w8 (+ outbuf 8) #x02) (w8 (+ outbuf 9) 2) (w16le (+ outbuf 10) 4)
    (w16le (+ outbuf 12) #x0013) (w16le (+ outbuf 14) #x0061)
    (bt-blk-out req-out btfd vec-out ep-out len-out outbuf 16)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)

    ;; 4a. Classic Controller Pro (ext 6): ID 0xFA + mirror calibration 0xA40030..0xA4003F
    (ios-bt-set-extension 6)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)
    (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA400FA 6)
    (let ((id0 (r8 (+ inbuf 15))) (id4 (r8 (+ inbuf 19))) (id5 (r8 (+ inbuf 20))))
      (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA40030 16)
      (format t "ccp-cal: id ~2,'0X/~2,'0X/~2,'0X m0 ~2,'0X m1 ~2,'0X m14 ~2,'0X m15 ~2,'0X~%"
              id0 id4 id5 (r8 (+ inbuf 15)) (r8 (+ inbuf 16)) (r8 (+ inbuf 29)) (r8 (+ inbuf 30))))

    ;; 4b. MotionPlus (ext 3): unactivated 0xA60020/0xA60030, then activate & read 0xA40020/0xA40030
    (ios-bt-set-extension 3)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)
    (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA60020 16)
    (let ((u0 (r8 (+ inbuf 15))) (u1 (r8 (+ inbuf 16))) (u6 (r8 (+ inbuf 21)))
          (u14 (r8 (+ inbuf 29))) (u15 (r8 (+ inbuf 30))))
      (wm-write-reg8 req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA600FE #x04)
      (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA40030 16)
      (format t "mp-cal: fast ~2,'0X/~2,'0X s ~2,'0X csum ~2,'0X/~2,'0X slow ~2,'0X/~2,'0X s ~2,'0X csum ~2,'0X/~2,'0X~%"
              u0 u1 u6 u14 u15
              (r8 (+ inbuf 15)) (r8 (+ inbuf 16)) (r8 (+ inbuf 21))
              (r8 (+ inbuf 29)) (r8 (+ inbuf 30))))

    ;; 4c. Balance Board (ext 4): trailer/checksum 0xA4003C..0xA4003F + ref temp 0xA40060..0xA40061
    (ios-bt-set-extension 4)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)
    (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA4003C 4)
    (let ((t2 (r8 (+ inbuf 17))) (t3 (r8 (+ inbuf 18))))
      (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA40060 2)
      (format t "bb-cal: csum ~2,'0X/~2,'0X temp ~2,'0X/~2,'0X~%"
              t2 t3 (r8 (+ inbuf 15)) (r8 (+ inbuf 16))))

    (let ((rc (ipc-close req0 btfd)))
      (format t "batch162-done: close ~D unknown ~D unmapped ~D~%"
              rc *io-unknown-count* *gc-unmapped*))))
