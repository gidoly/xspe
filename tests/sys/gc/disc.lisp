;;;; disc.lisp - synthetic GameCube disc image (.gcm) boot, apploader HLE and DI DMA / register tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds a tiny 16 KiB synthetic .gcm disc image in memory (registered via
;;;; ref-host-file-put) containing a valid DVD magic word (C2339F3Dh), bi2.bin,
;;;; a tiny FST, a payload at 3A00h, and a small Gekko DOL at 2800h assembled
;;;; with ppu-assemble. Boots the disc through dol-load + dol-boot, runs the
;;;; guest Gekko program (which performs a DI READ DMA into MEM1), and checks
;;;; low memory, cover status, DI INQUIRY / READ_DISC_ID / READ / SEEK /
;;;; REQUEST_ERROR, PI DI interrupts, and unmount behaviour.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

;; Guest program loaded from the synthetic .gcm's main DOL at 80004000h:
;;   - reads DICVR (CC006004h) into MEM1 00020000h
;;   - issues DI READ (A8000000h) of 64 bytes from disc offset 3A00h (word 0E80h) into 00010040h
;;   - reads DISR (CC006000h) and DIMAR (CC006014h) and DILENGTH (CC006018h) into 00020004h..0002000Ch
;;   - spins at the end (run bounded by *insn-limit*)
(defparameter *guest-code*
  (ppu-assemble
    '((lis 3 #xCC00) (ori 3 3 #x6000)         ; r3 = DI base (uncached via DBAT1)
      (lis 5 #x8002)                          ; r5 = result buffer at 80020000h
      (lwz 4 4 3) (stw 4 0 5)                ; [80020000h] = DICVR (expect 0: cover closed)
      (lis 4 #xA800) (stw 4 8 3)             ; DICMDBUF0 = A8000000h (READ)
      (li 4 #x0E80) (stw 4 #x0C 3)           ; DICMDBUF1 = 3A00h >> 2
      (li 4 #x40) (stw 4 #x10 3)             ; DICMDBUF2 = 64 bytes
      (lis 4 1) (ori 4 4 #x0040) (stw 4 #x14 3) ; DIMAR = 00010040h
      (li 4 #x40) (stw 4 #x18 3)             ; DILENGTH = 64 bytes
      (li 4 3) (stw 4 #x1C 3)                ; DICR = DMA | TSTART
      (lwz 4 0 3) (stw 4 4 5)                ; [80020004h] = DISR (TCINT set: 10h)
      (lwz 4 #x14 3) (stw 4 8 5)             ; [80020008h] = DIMAR after DMA (00010080h)
      (lwz 4 #x18 3) (stw 4 #x0C 5)          ; [8002000Ch] = DILENGTH after DMA (0)
      spin (b spin))
    #x80004000))

(defun make-synthetic-gcm ()
  "16 KiB synthetic .gcm disc image: header, bi2.bin, main DOL at 2800h, FST at 3800h, payload at 3A00h"
  (let ((img (make-array #x4000 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; 0000h-001Fh: synthetic disc header + GameCube DVD magic at 001Ch
    (put-be32 img #x0000 #x58585858)          ; synthetic 4-byte code "XXXX"
    (put-be32 img #x0004 #x30310000)          ; maker "01", disc 0, ver 0
    (put-be32 img #x001C #xC2339F3D)          ; DVD magic word
    ;; 0420h-042Ch: DOL offset, FST offset, FST size, FST max size
    (put-be32 img #x0420 #x2800)
    (put-be32 img #x0424 #x3800)
    (put-be32 img #x0428 #x0040)
    (put-be32 img #x042C #x0040)
    ;; 0440h: bi2.bin (simulated MEM1 size = 24 MiB at 0444h, country = 1 at 0458h)
    (put-be32 img #x0444 #x01800000)
    (put-be32 img #x0458 1)
    ;; 2800h: DOL header + text section 0 at DOL+100h -> 80004000h,
    ;;        data section 0 (index 7) at DOL+200h -> 80005010h (4 bytes, inside BSS),
    ;;        BSS at 80005000h (32 bytes)
    (let ((n (length *guest-code*)))
      (put-be32 img (+ #x2800 #x00) #x0100)
      (put-be32 img (+ #x2800 #x48) #x80004000)
      (put-be32 img (+ #x2800 #x90) (* 4 n))
      (put-be32 img (+ #x2800 #x1C) #x0200)
      (put-be32 img (+ #x2800 #x64) #x80005010)
      (put-be32 img (+ #x2800 #xAC) 4)
      (put-be32 img (+ #x2800 #xD8) #x80005000)
      (put-be32 img (+ #x2800 #xDC) #x20)
      (put-be32 img (+ #x2800 #xE0) #x80004000)
      (dotimes (i n)
        (put-be32 img (+ #x2900 (* 4 i)) (nth i *guest-code*)))
      (put-be32 img (+ #x2800 #x200) #x12345678))
    ;; 3800h: minimal FST root entry (type 1 = dir, 1 total entry)
    (put-be32 img #x3800 #x01000000)
    (put-be32 img #x3804 0)
    (put-be32 img #x3808 1)
    (put-be32 img #x380C #xA5A55A5A)
    ;; 3A00h: 64-byte payload read by guest DI DMA
    (dotimes (i 16)
      (put-be32 img (+ #x3A00 (* 4 i)) (+ #x11223300 i)))
    img))

;; Pre-seed BSS area with non-zero sentinel to verify DOL boot zeroes BSS
(gc-reset)
(mem-write 32 #x5000 #xDEADBEEF)
(mem-write 32 #x501C #xCAFEBABE)

(ref-host-file-put "synthetic.gcm" (make-synthetic-gcm))
(setq *ref-host-args* '("synthetic.gcm"))

(let ((rc (dol-load 0)))
  (dol-boot)
  (format t "boot: rc ~D entry ~8,'0X magic ~8,'0X id ~8,'0X cover ~8,'0X bss ~8,'0X ~8,'0X sdata ~8,'0X~%"
          rc *dol-entry* (r32 #x1C) (r32 #x00) (r32 #x0C006004) (r32 #x5000) (r32 #x501C) (r32 #x5010))
  (format t "lowmem: arenaLo ~8,'0X arenaHi ~8,'0X fst ~8,'0X/~X bi2 ~8,'0X sim ~8,'0X~%"
          (r32 #x30) (r32 #x34) (r32 #x38) (r32 #x3C) (r32 #xF4) (r32 #xF0))
  (let ((fst-pa (logand (r32 #x38) #x3FFFFFFF))
        (bi2-pa (logand (r32 #xF4) #x3FFFFFFF)))
    (format t "tables: fst ~8,'0X ~8,'0X ~8,'0X, bi2 sim ~8,'0X country ~D~%"
            (r32 fst-pa) (r32 (+ fst-pa 8)) (r32 (+ fst-pa #xC))
            (r32 (+ bi2-pa 4)) (r32 (+ bi2-pa #x18)))))

;; Run the booted Gekko program for 40 instructions: executes guest DI READ DMA from 3A00h -> 10040h
(setq *insn-limit* 40 *frame-limit* 0)
(gc-run)
(format t "guest: cover ~8,'0X sr ~8,'0X mar ~8,'0X len ~8,'0X data ~8,'0X ~8,'0X ~8,'0X~%"
        (r32 #x20000) (r32 #x20004) (r32 #x20008) (r32 #x2000C)
        (r32 #x10040) (r32 #x10044) (r32 #x1007C))

;; Clear TCINT, enable TCINTMASK + DEINTMASK, run INQUIRY (12h) and verify PI DI interrupt line
(w32 #x0C006000 #x1A)                       ; clear TCINT, enable DEINTMASK (2) + TCINTMASK (8)
(w32 #x0C006008 #x12000000)
(w32 #x0C00600C 0) (w32 #x0C006010 #x20)
(w32 #x0C006014 #x10000) (w32 #x0C006018 #x20)
(w32 #x0C00601C 3)
(format t "inquiry: ~8,'0X ~8,'0X sr ~8,'0X pi-di ~D"
        (r32 #x10000) (r32 #x10004) (r32 #x0C006000) (ldb (byte 1 2) (r32 #x0C003000)))
(w32 #x0C006000 #x1A)                       ; clear TCINT, keep masks
(format t ", cleared pi-di ~D~%" (ldb (byte 1 2) (r32 #x0C003000)))

;; READ_DISC_ID (A8000040h) DMA to 10020h
(w32 #x0C006008 #xA8000040)
(w32 #x0C00600C 0) (w32 #x0C006010 #x20)
(w32 #x0C006014 #x10020) (w32 #x0C006018 #x20)
(w32 #x0C00601C 3)
(format t "read-id: ~8,'0X ~8,'0X ~8,'0X~%" (r32 #x10020) (r32 #x10024) (r32 #x1003C))
(w32 #x0C006000 #x1A)

;; SEEK (ABh) within disc succeeds; out-of-range READ sets DEINT and REQUEST_ERROR returns 00052100h then 0
(w32 #x0C006008 #xAB000000) (w32 #x0C00600C #x0E80) (w32 #x0C006010 0) (w32 #x0C00601C 1)
(let ((sr-seek (r32 #x0C006000)))
  (w32 #x0C006000 #x1A)
  (w32 #x0C006008 #xA8000000) (w32 #x0C00600C #x2000) (w32 #x0C006010 #x40)
  (w32 #x0C006014 #x10080) (w32 #x0C006018 #x40) (w32 #x0C00601C 3)
  (let ((sr-err (r32 #x0C006000)))
    (w32 #x0C006000 #x1E)                   ; clear DEINT + TCINT, keep masks
    (w32 #x0C006008 #xE0000000) (w32 #x0C00600C 0) (w32 #x0C006010 0) (w32 #x0C00601C 1)
    (let ((err1 (r32 #x0C006020)))
      (w32 #x0C006000 #x1E)
      (w32 #x0C006008 #xE0000000) (w32 #x0C00601C 1)
      (format t "seek/err: seek-sr ~8,'0X err-sr ~8,'0X req-err ~8,'0X cleared ~8,'0X~%"
              sr-seek sr-err err1 (r32 #x0C006020)))))

;; Cover bit stays 0 when written with 1 while disc mounted; unmount opens cover and raises CVRINT + PI DI
(w32 #x0C006000 0)
(w32 #x0C006004 3)                          ; try writing cover=1, enable CVRINTMASK (2)
(let ((cvr-mounted (r32 #x0C006004)))
  (di-unmount)
  (format t "cover: mounted ~8,'0X ejected ~8,'0X pi-di ~D~%"
          cvr-mounted (r32 #x0C006004) (ldb (byte 1 2) (r32 #x0C003000))))
