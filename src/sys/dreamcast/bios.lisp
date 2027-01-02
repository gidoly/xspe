;;;; bios.lisp - Dreamcast HLE BIOS syscall vectors (0x8C0000B0..0x8C0000E0) and GDC GD-ROM service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Dreamcast commercial binaries invoke BIOS services indirectly through 32-bit function
;;;; pointers placed in Main RAM by the Boot ROM (Marcus Comstedt / KallistiOS docs):
;;;;   0x8C0000B0  SYSINFO   (r7=0 init, r7=2 icon, r7=3 id)
;;;;   0x8C0000B4  ROMFONT   (r7=0 font addr, r7=1 lock, r7=2 unlock)
;;;;   0x8C0000B8  FLASHROM  (r7=0 info, r7=1 read, r7=2 write, r7=3 delete)
;;;;   0x8C0000BC  GDROM     (r7=0 GDC commands r6=0..13; r7=-1 misc)
;;;;   0x8C0000C0  MISC      (r7=0 init, r7=1 set/get)
;;;;   0x8C0000E0  SYSTEM    (r7=0 reset/exit to menu)
;;;;
;;;; When no real 2 MiB Boot ROM is loaded (*bios-size* = 0), bios-install-hle writes the
;;;; vector pointers to trampoline stubs at 0x8C000100..0x8C000150 (each RTS; NOP), and
;;;; dreamcast-step dispatches dc-bios-syscall before executing the RTS.

(in-package :sys.dreamcast)

(defconstant +bios-stub-sysinfo+  #x00001000)
(defconstant +bios-stub-romfont+  #x00001010)
(defconstant +bios-stub-flashrom+ #x00001020)
(defconstant +bios-stub-gdrom+    #x00001030)
(defconstant +bios-stub-misc+     #x00001040)
(defconstant +bios-stub-system+   #x00001050)

;; GDC syscall request table (16 concurrent slots; 1-based request IDs)
(defconstant +gdc-max-reqs+ 16)

(declaim (type u32 *gdc-next-id* *gdc-data-mode* *gdc-sec-type* *gdc-sec-size*
               *gdc-dma-cb* *gdc-dma-cb-arg* *gdc-pio-cb* *gdc-pio-cb-arg*
               *bios-call-count* *gdc-read-count*)
         (type u8 *romfont-locked*)
         (type (simple-array u32 (16)) *gdc-req-id* *gdc-req-status* *gdc-req-bytes* *gdc-req-secs*)
         (type (simple-array u32 (96)) *romfont-5x6*))

(defparameter *gdc-next-id* 1)
(defparameter *gdc-data-mode* 0)
(defparameter *gdc-sec-type* 2048)
(defparameter *gdc-sec-size* 2048)
(defparameter *gdc-dma-cb* 0)
(defparameter *gdc-dma-cb-arg* 0)
(defparameter *gdc-pio-cb* 0)
(defparameter *gdc-pio-cb-arg* 0)
(defparameter *bios-call-count* 0)
(defparameter *gdc-read-count* 0)
(defparameter *romfont-locked* 0)
(defparameter *gdc-req-id* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gdc-req-status* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gdc-req-bytes* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *gdc-req-secs* (make-array 16 :element-type 'u32 :initial-element 0))

;;; Compact 5x6 bitmap table for ASCII 0x20..0x7F (30 bits/glyph: 6 rows x 5 bits, row 0 in bits 29..25)
(defparameter *romfont-5x6*
  (make-array 96 :element-type 'u32 :initial-contents
    '(#x00000000 #x08421004 #x14A00000 #x15F57D54 #x09E439E4 #x19224498 #x0C946A56 #x08400000
      #x04210842 #x10842108 #x00A8E8A0 #x0042F840 #x00000048 #x00007C00 #x00000004 #x02224480
      #x0E96D5CE #x0461084E #x1E13909F #x1E13843E #x1295FC21 #x1F87C43E #x0E87D4AE #x1F111084
      #x0E94EAEE #x0E94FC2E #x00400040 #x00400048 #x02220822 #x0007C07C #x08220888 #x0E911004
      #x0E957A0E #x0E95FC51 #x1E94F4AE #x0E94214E #x1C94A52C #x1F87C21F #x1F87C210 #x0E9434AE
      #x1195FC51 #x0E21084E #x0710852E #x11A62491 #x1084211F #x11DD6551 #x11D56551 #x0E94A52E
      #x1E94F210 #x0E94A56D #x1E94F491 #x0E83843E #x1F210842 #x1194A52E #x1194A544 #x1194ADEE
      #x11924491 #x1194E104 #x1F11111F #x0E42108E #x10410821 #x0E10842E #x04510000 #x0000001F
      #x08200000 #x000385EE #x1087D4AE #x0003C20E #x0107D4AE #x0003978E #x0643C421 #x0003D4EE
      #x1087D4A9 #x0401084E #x0200842C #x10856629 #x0C21084E #x0006B551 #x000794A9 #x000394AE
      #x000794BE #x0003D4E1 #x0006D210 #x0003C18E #x0423C426 #x0004A52E #x0004A544 #x0004ADEE
      #x0004A2A9 #x0004A56E #x0007C89F #x06218846 #x04210842 #x0C10610C #x00528000 #x1F94A53F)))

(defun bios-install-romfont ()
  "Populate +BIOS+ offset 0x100020 (A0100020h) with 96 12x24 monochrome ASCII glyphs (36 bytes/glyph)."
  (let ((base (+ +bios+ #x100020)))
    (declare (type u32 base))
    (dotimes (ch 96)
      (let ((bits (aref *romfont-5x6* ch))
            (gbase (+ base (* ch 36))))
        (declare (type u32 bits gbase))
        (dotimes (b 36) (mem-write 8 (+ gbase b) 0))
        ;; Expand 5x6 glyph (2x2 pixels/bit) into rows 6..17, columns 1..10 (12-bit MSB-first rows)
        (dotimes (row 6)
          (let ((row5 (logand (ash bits (- (* row 5) 25)) #x1F))
                (row12 0))
            (declare (type u32 row5 row12))
            (dotimes (col 5)
              (when (logbitp (- 4 col) row5)
                (setq row12 (logior row12 (ash 3 (- 9 (* col 2)))))))
            ;; Two identical scanlines (y = 6 + row*2, y+1) -> 3 bytes at gbase + (y/2)*3
            (let ((at (+ gbase (* (+ 3 row) 3))))
              (declare (type u32 at))
              (mem-write 8 at       (wrap 8 (ash row12 -4)))
              (mem-write 8 (1+ at) (wrap 8 (logior (ash (logand row12 #xF) 4) (ash row12 -8))))
              (mem-write 8 (+ at 2) (wrap 8 (logand row12 #xFF)))))))))
  nil)

(defun bios-reset ()
  "Reset HLE BIOS / GDC state."
  (setq *gdc-next-id* 1
        *gdc-data-mode* 0
        *gdc-sec-type* 2048
        *gdc-sec-size* 2048
        *gdc-dma-cb* 0
        *gdc-dma-cb-arg* 0
        *gdc-pio-cb* 0
        *gdc-pio-cb-arg* 0
        *bios-call-count* 0
        *gdc-read-count* 0
        *romfont-locked* 0)
  (dotimes (i +gdc-max-reqs+)
    (setf (aref *gdc-req-id* i) 0
          (aref *gdc-req-status* i) 0
          (aref *gdc-req-bytes* i) 0
          (aref *gdc-req-secs* i) 0))
  nil)

(declaim (type u8 *dc-language*))
(defparameter *dc-language* 1)          ; Dreamcast language: 0=JA, 1=EN (default), 2=DE, 3=FR, 4=ES, 5=IT
(define-run-variables *dc-language*)

(defun bios-install-hle ()
  "Write Dreamcast BIOS syscall vector pointers, metadata, and RTS;NOP trampolines into BIOS ROM."
  (let ((base +ram+)
        (rom +bios+))
    (declare (type u32 base rom))
    ;; Initialize unpopulated flash to 0xFF and format Partition 2 (0x1C000) with SYSCFG block 5
    (when (= *flash-size* 0)
      (dotimes (i +flash-max+) (mem-write 8 (+ +flash+ i) #xFF))
      ;; Partition 2 block 0 header: "KATANA_FLASH____" + part=2 + ver=0
      (let ((p2 (+ +flash+ #x1C000))
            (b1 (+ +flash+ #x1C040)))
        (declare (type u32 p2 b1))
        (mem-write 32 (+ p2 0)  #x4154414B :le) ; "KATA"
        (mem-write 32 (+ p2 4)  #x465F414E :le) ; "NA_F"
        (mem-write 32 (+ p2 8)  #x4853414C :le) ; "LASH"
        (mem-write 32 (+ p2 12) #x5F5F5F5F :le) ; "____"
        (mem-write 8  (+ p2 16) 2)
        (mem-write 8  (+ p2 17) 0)
        ;; Block 1: SYSCFG (block_id = 0x0005, English=1, Stereo=0, Autostart=1) + CCITT CRC-16
        (dotimes (i 62) (mem-write 8 (+ b1 i) 0))
        (mem-write 16 b1 #x0005 :le)
        (mem-write 8 (+ b1 7) *dc-language*) ; language (default 1 English)
        (mem-write 8 (+ b1 8) 0) ; Stereo
        (mem-write 8 (+ b1 9) 1) ; Autostart
        (mem-write 16 (+ b1 62) (wrap 16 (crc16-ccitt b1 62)) :le)
        ;; Partition 2 bitmap block (block 255 at 0x1FFC0): mark block 1 allocated
        (mem-write 8 (+ +flash+ #x1FFC0) #x7F))
      (setq *flash-size* +flash-max+))
    ;; System metadata at 0x8C000068..0x8C00007F (USA / English / NTSC / VGA-ready)
    (mem-write 32 (+ base #x68) #x00000000 :le)
    (mem-write 32 (+ base #x6C) #x00000000 :le)
    ;; 0x8C000070: country=1 (USA), language=*dc-language* (default 1 English), broadcast=0 (NTSC), 0
    (mem-write 32 (+ base #x70) (logior #x00000001 (ash (the u32 *dc-language*) 8)) :le)
    (mem-write 32 (+ base #x74) #x00000000 :le)
    ;; Syscall vector pointers at 0x8C0000B0..0x8C0000E0 -> Boot ROM trampolines (0xA00010xx)
    (mem-write 32 (+ base #xB0) #xA0001000 :le)
    (mem-write 32 (+ base #xB4) #xA0001010 :le)
    (mem-write 32 (+ base #xB8) #xA0001020 :le)
    (mem-write 32 (+ base #xBC) #xA0001030 :le)
    (mem-write 32 (+ base #xC0) #xA0001040 :le)
    (mem-write 32 (+ base #xE0) #xA0001050 :le)
    ;; Trampoline stubs in +bios+ (unwritable by guest RAM clears): RTS (0x000B) ; NOP (0x0009)
    (dotimes (i 7)
      (let ((off (+ #x1000 (* i #x10))))
        (declare (type u32 off))
        (mem-write 16 (+ rom off) #x000B :le)
        (mem-write 16 (+ rom (+ off 2)) #x0009 :le)))
    ;; P2 uncached RTE;NOP stub at 0x8C000010 (Shinobi interrupt epilogues JMP 0xAC000010)
    (mem-write 16 (+ base #x00) #x002B :le)
    (mem-write 16 (+ base #x02) #x0009 :le)
    (mem-write 16 (+ base #x10) #x002B :le)
    (mem-write 16 (+ base #x12) #x0009 :le)
    ;; Default exception/TLB/IRQ stubs at VBR (0x8C00F400) + 0x100/0x400/0x600: RTE; NOP
    (mem-write 16 (+ base #xF500) #x002B :le)
    (mem-write 16 (+ base #xF502) #x0009 :le)
    (mem-write 16 (+ base #xF800) #x002B :le)
    (mem-write 16 (+ base #xF802) #x0009 :le)
    (mem-write 16 (+ base #xFA00) #x002B :le)
    (mem-write 16 (+ base #xFA02) #x0009 :le)
    (bios-install-romfont))
  nil)

(defun bios-ram-ea (addr)
  "Map a Dreamcast Main RAM virtual/physical address into flat +ram+ offset."
  (declare (type u32 addr))
  (+ +ram+ (logand addr #x00FFFFFF)))

(defun gdc-alloc-req (secs bytes)
  "Allocate a completed GDC request slot and return its 1-based request ID."
  (declare (type u32 secs bytes))
  (let* ((id *gdc-next-id*)
         (slot (mod id +gdc-max-reqs+)))
    (declare (type u32 id slot))
    (setq *gdc-next-id* (if (= id #x7FFFFFFF) 1 (1+ id)))
    (setf (aref *gdc-req-id* slot) id
          (aref *gdc-req-status* slot) 2 ; GDC_STAT_COMPLETE
          (aref *gdc-req-secs* slot) secs
          (aref *gdc-req-bytes* slot) bytes)
    id))

(defun gdc-find-req (id)
  (declare (type u32 id))
  (let ((slot (mod id +gdc-max-reqs+)))
    (declare (type u32 slot))
    (if (= (aref *gdc-req-id* slot) id) slot #xFFFFFFFF)))

(defun gdc-req-cmd (cmd param-ptr)
  "Handle GDC_REQ_CMD (r6=0): execute GD-ROM command CMD with 32-bit param array at PARAM-PTR."
  (declare (type u32 cmd param-ptr))
  (let ((p0 (if (/= param-ptr 0) (dc-read32 param-ptr) 0))
        (p1 (if (/= param-ptr 0) (dc-read32 (+ param-ptr 4)) 0))
        (p2 (if (/= param-ptr 0) (dc-read32 (+ param-ptr 8)) 0)))
    (declare (type u32 p0 p1 p2))
    (cond
      ;; 16 = PIOREAD, 17 = DMAREAD: p0=start_fad, p1=num_sectors, p2=dst_addr
      ((or (= cmd 16) (= cmd 17))
       (let ((dst-off (logand p2 #x00FFFFFF)))
         (declare (type u32 dst-off))
         (dotimes (i p1)
           (let ((cur-off (logand (+ dst-off (* i 2048)) #x00FFFFFF)))
             (declare (type u32 cur-off))
             (if (= *cdisc-open* 1)
                 (cdisc-read-user (+ p0 i) (+ +ram+ cur-off))
                 (progn
                   (gdrom-read-sector (+ p0 i))
                   (dotimes (b 2048)
                     (mem-write 8 (+ +ram+ cur-off b) (aref *gd-pio-buf* b)))))))
         (dc-note-ram-range dst-off (* p1 2048))
         (setq *gdc-read-count* (+ *gdc-read-count* p1)
               *gd-sectors-read* (+ *gd-sectors-read* p1))
         (gdc-alloc-req p1 (* p1 2048))))

      ;; 18 = GETTOC, 19 = GETTOC2: p0=session, p1=dst_addr
      ((or (= cmd 18) (= cmd 19))
       (let ((dst (bios-ram-ea p1)))
         (declare (type u32 dst))
         (if (= *cdisc-open* 1)
             (dc-disc-fill-toc p0 dst)
             (progn
               (dotimes (i 102) (mem-write 32 (+ dst (* i 4)) #xFFFFFFFF :le))
               (mem-write 32 dst #x41000096 :le)
               (mem-write 32 (+ dst (* 99 4)) #x41010000 :le)
               (mem-write 32 (+ dst (* 100 4)) #x41010000 :le)
               (mem-write 32 (+ dst (* 101 4)) #x410861B4 :le)))
         (gdc-alloc-req 1 408)))

      ;; 20=PLAY (track range), 21=PLAY2 (FAD range)
      ((or (= cmd 20) (= cmd 21))
       (dc-aica-sync-all)
       (let ((sfad (if (= cmd 20)
                       (cdisc-track-start (max 1 (min *cdisc-tracks* p0)))
                       p0))
             (efad (if (= cmd 20)
                       (cdisc-track-end (max 1 (min *cdisc-tracks* p1)))
                       p1))
             (end-fad (if (= *cdisc-open* 1) *cdisc-end* 549300)))
         (declare (type u32 sfad efad end-fad))
         (when (< efad sfad) (setq efad end-fad))
         (setq *cdda-start* sfad
               *cdda-fad* sfad
               *cdda-end* efad
               *cdda-repeat* (logand p2 #xF)
               *cdda-pos* 588
               *cdda-playing* (if (and (= *cdisc-open* 1) (> efad sfad)) 1 0)))
       (gdc-alloc-req 0 0))

      ;; 22=PAUSE, 23=RELEASE, 36=STOP
      ((= cmd 22)
       (dc-aica-sync-all)
       (when (= *cdda-playing* 1) (setq *cdda-playing* 2))
       (gdc-alloc-req 0 0))
      ((= cmd 23)
       (dc-aica-sync-all)
       (when (= *cdda-playing* 2) (setq *cdda-playing* 1))
       (gdc-alloc-req 0 0))
      ((= cmd 36)
       (dc-aica-sync-all)
       (setq *cdda-playing* 0 *cdda-pos* 588)
       (gdc-alloc-req 0 0))

      ;; 24=INIT, 27=SEEK, 28=READ
      ((or (= cmd 24) (= cmd 27) (= cmd 28))
       (when (= cmd 24)
         (dc-aica-sync-all)
         (setq *cdda-playing* 0 *cdda-pos* 588))
       (gdc-alloc-req 0 0))

      ;; 33 = GETSCD: p0=format (1=subcode Q), p1=buf_size, p2=dst_addr
      ((= cmd 33)
       (dc-aica-sync-all)
       (when (/= p2 0)
         (let* ((dst (bios-ram-ea p2))
                (sz (min p1 100))
                (ast (case *cdda-playing*
                       (1 #x11) ; audio playback in progress
                       (2 #x12) ; audio playback paused
                       (3 #x13) ; audio playback completed
                       (t #x15))))
           (declare (type u32 dst sz) (type u8 ast))
           (dotimes (i sz) (mem-write 8 (+ dst i) 0))
           (when (>= sz 2)
             (mem-write 8 dst 0)
             (mem-write 8 (1+ dst) ast))
           (when (and (= p0 1) (>= sz 14))
             (let ((tr (max 1 (cdisc-track-of *cdda-fad*))))
               (declare (type u32 tr))
               (mem-write 8 (+ dst 4) #x01)
               (mem-write 8 (+ dst 5) (wrap 8 tr))
               (mem-write 8 (+ dst 6) 1)
               (mem-write 8 (+ dst 8) (ldb (byte 8 16) *cdda-fad*))
               (mem-write 8 (+ dst 9) (ldb (byte 8 8) *cdda-fad*))
               (mem-write 8 (+ dst 10) (ldb (byte 8 0) *cdda-fad*))))))
       (gdc-alloc-req 0 (min p1 100)))

      ;; 34 = GETSES: p0=session (0=count, 1=session1, 2=session2), p1=dst_addr
      ((= cmd 34)
       (when (/= p1 0)
         (let ((dst (bios-ram-ea p1))
               (end-fad (if (= *cdisc-open* 1) *cdisc-end* 549300))
               (hd-tr (if (= *cdisc-open* 1) (max 1 *cdisc-hd-start*) 3)))
           (declare (type u32 dst end-fad hd-tr))
           ;; 6 bytes: [status, 0, session_or_track, fad_hi, fad_mid, fad_lo]
           (cond
             ((= p0 0)
              (mem-write 8 dst 2) ; pause/ready
              (mem-write 8 (1+ dst) 0)
              (mem-write 8 (+ dst 2) 2) ; 2 sessions
              (mem-write 8 (+ dst 3) (ldb (byte 8 16) end-fad))
              (mem-write 8 (+ dst 4) (ldb (byte 8 8) end-fad))
              (mem-write 8 (+ dst 5) (ldb (byte 8 0) end-fad)))
             ((= p0 1)
              (mem-write 8 dst 2)
              (mem-write 8 (1+ dst) 0)
              (mem-write 8 (+ dst 2) 1)
              (mem-write 8 (+ dst 3) 0)
              (mem-write 8 (+ dst 4) 0)
              (mem-write 8 (+ dst 5) 150))
             (t
              (let ((fad (if (= *cdisc-open* 1) (cdisc-track-start hd-tr) 0)))
                (declare (type u32 fad))
                (mem-write 8 dst 2)
                (mem-write 8 (1+ dst) 0)
                (mem-write 8 (+ dst 2) (wrap 8 hd-tr))
                (mem-write 8 (+ dst 3) (ldb (byte 8 16) fad))
                (mem-write 8 (+ dst 4) (ldb (byte 8 8) fad))
                (mem-write 8 (+ dst 5) (ldb (byte 8 0) fad)))))))
       (gdc-alloc-req 0 6))

      ;; 35 = REQ_STAT / 38 = DMAREAD_STREAM_EX / 39 = PIOREAD_STREAM_EX
      ((or (= cmd 35) (= cmd 38) (= cmd 39))
       (gdc-alloc-req 0 0))

      ;; 40 = GET_VERS: p0=dst_addr (32-byte GDC version string)
      ((= cmd 40)
       (when (/= p0 0)
         (let ((dst (bios-ram-ea p0)))
           (declare (type u32 dst))
           ;; "GDC Version 1.10 1999-03-31\0" (28 bytes)
           (mem-write 32 dst #x20434447 :le)        ; "GDC "
           (mem-write 32 (+ dst 4) #x73726556 :le)  ; "Vers"
           (mem-write 32 (+ dst 8) #x206E6F69 :le)  ; "ion "
           (mem-write 32 (+ dst 12) #x30312E31 :le) ; "1.10"
           (mem-write 32 (+ dst 16) #x39393120 :le) ; " 199"
           (mem-write 32 (+ dst 20) #x33302D39 :le) ; "9-03"
           (mem-write 32 (+ dst 24) #x0031332D :le) ; "-31\0"
           (mem-write 32 (+ dst 28) 0 :le)))
       (gdc-alloc-req 0 28))

      (t
       (say 1 "dreamcast: GDC unknown cmd " (udec cmd) " p0=" (hex p0 8) " p1=" (hex p1 8))
       (gdc-alloc-req 0 0)))))

(defun bios-gdrom-syscall (cpu)
  "Dispatch Dreamcast GDROM (0x8C0000BC) BIOS syscall (r6=0 -> GDC func in r7; r6=-1 -> misc in r7)."
  (declare (type sh cpu))
  (let ((r4 (aref (sh-r cpu) 4))
        (r5 (aref (sh-r cpu) 5))
        (r6 (aref (sh-r cpu) 6))
        (r7 (aref (sh-r cpu) 7))
        (ret 0))
    (declare (type u32 r4 r5 r6 r7 ret))
    (cond
      ((= r6 0)
       (case r7
         ;; 0: GDC_REQ_CMD(cmd, param_ptr) -> req_id
         (0 (setq ret (gdc-req-cmd r4 r5)))
         ;; 1: GDC_GET_CMD_STAT(req_id, status_ptr) -> 2 (COMPLETE)
         (1 (let ((slot (gdc-find-req r4)))
              (declare (type u32 slot))
              (if (= slot #xFFFFFFFF)
                  (setq ret 0)
                  (let ((st (aref *gdc-req-status* slot)))
                    (declare (type u32 st))
                    (when (/= r5 0)
                      (let ((dst (bios-ram-ea r5)))
                        (declare (type u32 dst))
                        (mem-write 32 dst 0 :le)
                        (mem-write 32 (+ dst 4) 0 :le)
                        (mem-write 32 (+ dst 8) (aref *gdc-req-bytes* slot) :le)
                        (mem-write 32 (+ dst 12) 0 :le)))
                    (setf (aref *gdc-req-id* slot) 0
                          (aref *gdc-req-status* slot) 0)
                    (setq ret st)))))
         ;; 2: GDC_EXEC_SERVER() -> 0
         (2 (setq ret 0))
         ;; 3: GDC_INIT_SYSTEM() -> 0
         (3 (bios-reset) (setq ret 0))
         ;; 4: GDC_GET_DRV_STAT(stat_ptr) -> 0
         (4 (when (/= r4 0)
              (let ((dst (bios-ram-ea r4)))
                (declare (type u32 dst))
                ;; stat[0] = 2 (PAUSE / ready), stat[1] = 0x80 (GD-ROM)
                (mem-write 32 dst 2 :le)
                (mem-write 32 (+ dst 4) #x80 :le)))
            (setq ret 0))
         ;; 5: GDC_G1_DMA_END(cb, arg) -> 0
         (5 (setq *gdc-dma-cb* r4 *gdc-dma-cb-arg* r5 ret 0))
         ;; 6: GDC_REQ_DMA_TRANS(req_id, param) -> 0
         (6 (setq ret 0))
         ;; 7: GDC_CHECK_DMA_TRANS(req_id, size_ptr) -> 0 (not busy)
         (7 (when (/= r5 0) (mem-write 32 (bios-ram-ea r5) 0 :le))
            (setq ret 0))
         ;; 8: GDC_READ_ABORT(req_id) -> 0
         (8 (setq ret 0))
         ;; 9: GDC_RESET() -> 0
         (9 (setq ret 0))
         ;; 10: GDC_CHANGE_DATA_TYPE(param_ptr) -> 0
         (10 (when (/= r4 0)
               (let ((op (dc-read32 r4)))
                 (declare (type u32 op))
                 (if (= op 0)
                     (setq *gdc-data-mode* (dc-read32 (+ r4 4))
                           *gdc-sec-type* (dc-read32 (+ r4 8))
                           *gdc-sec-size* (dc-read32 (+ r4 12)))
                     (let ((dst (bios-ram-ea r4)))
                       (declare (type u32 dst))
                       (mem-write 32 (+ dst 4) *gdc-data-mode* :le)
                       (mem-write 32 (+ dst 8) *gdc-sec-type* :le)
                       (mem-write 32 (+ dst 12) *gdc-sec-size* :le)))))
             (setq ret 0))
         ;; 11: GDC_SET_PIO_CALLBACK(cb, arg) -> 0
         (11 (setq *gdc-pio-cb* r4 *gdc-pio-cb-arg* r5 ret 0))
         ;; 12/13: PIO trans
         (12 (setq ret 0))
         (13 (when (/= r5 0) (mem-write 32 (bios-ram-ea r5) 0 :le)) (setq ret 0))
         (t (setq ret 0))))
      ((= r6 #xFFFFFFFF)
       ;; GDROM misc (r7=0 init, r7=1 set/get vector -> return valid RTS;NOP stub)
       (say 1 "dreamcast: GDROM misc r4=" (hex r4 8) " r5=" (hex r5 8) " r7=" (hex r7 8))
       (setq ret (if (= r7 1) #xA0001060 0)))
      (t (setq ret 0)))
    (setf (aref (sh-r cpu) 0) ret))
  nil)

(defun bios-flashrom-syscall (cpu)
  "Dispatch Dreamcast FLASHROM (0x8C0000B8) BIOS syscall."
  (declare (type sh cpu))
  (let ((r4 (aref (sh-r cpu) 4))
        (r5 (aref (sh-r cpu) 5))
        (r6 (aref (sh-r cpu) 6))
        (r7 (aref (sh-r cpu) 7))
        (ret 0))
    (declare (type u32 r4 r5 r6 r7 ret))
    (cond
      ;; r7=0: flashrom_info(part, out_ptr) -> [offset, size]
      ((= r7 0)
       (let ((off 0) (sz 0))
         (declare (type u32 off sz))
         (case r4
           (0 (setq off #x1A000 sz #x2000))
           (1 (setq off #x18000 sz #x2000))
           (2 (setq off #x1C000 sz #x4000))
           (3 (setq off #x10000 sz #x8000))
           (4 (setq off #x00000 sz #x10000))
           (t (setq ret #xFFFFFFFF)))
         (when (and (= ret 0) (/= r5 0))
           (let ((dst (bios-ram-ea r5)))
             (declare (type u32 dst))
             (mem-write 32 dst off :le)
             (mem-write 32 (+ dst 4) sz :le)))))
      ;; r7=1: flashrom_read(offset, dst, size) -> bytes read
      ((= r7 1)
       (when (/= r5 0)
         (let ((dst (bios-ram-ea r5))
               (n (min r6 +flash-max+)))
           (declare (type u32 dst n))
           (dotimes (i n)
             (let ((fo (+ r4 i)))
               (declare (type u32 fo))
               (mem-write 8 (+ dst i) (if (< fo +flash-max+) (mem-read 8 (+ +flash+ fo)) #xFF))))
           (setq ret n))))
      ;; r7=2: flashrom_write(offset, src, size) -> bytes written
      ((= r7 2)
       (when (/= r5 0)
         (let ((src (bios-ram-ea r5))
               (n (min r6 +flash-max+)))
           (declare (type u32 src n))
           (dotimes (i n)
             (let ((fo (+ r4 i)))
               (declare (type u32 fo))
               (when (< fo +flash-max+)
                 (mem-write 8 (+ +flash+ fo) (mem-read 8 (+ src i))))))
           (setq ret n))))
      ;; r7=3: flashrom_delete(offset) - erase partition containing offset to 0xFF
      ((= r7 3)
       (let ((start 0) (sz 0))
         (declare (type u32 start sz))
         (cond
           ((and (>= r4 #x1C000) (< r4 #x20000)) (setq start #x1C000 sz #x4000))
           ((and (>= r4 #x1A000) (< r4 #x1C000)) (setq start #x1A000 sz #x2000))
           ((and (>= r4 #x18000) (< r4 #x1A000)) (setq start #x18000 sz #x2000))
           ((and (>= r4 #x10000) (< r4 #x18000)) (setq start #x10000 sz #x8000))
           ((< r4 #x10000) (setq start 0 sz #x10000)))
         (dotimes (i sz) (mem-write 8 (+ +flash+ start i) #xFF))))
      (t (setq ret 0)))
    (setf (aref (sh-r cpu) 0) ret))
  nil)

(defun dc-bios-syscall (cpu pa)
  "Intercept calls to HLE BIOS trampoline addresses PA (29-bit physical 0x00001000..0x00001050)."
  (declare (type sh cpu) (type u32 pa))
  (setq *bios-call-count* (+ *bios-call-count* 1))
  (let ((r4 (aref (sh-r cpu) 4))
        (r5 (aref (sh-r cpu) 5))
        (r6 (aref (sh-r cpu) 6))
        (r7 (aref (sh-r cpu) 7)))
    (declare (type u32 r4 r5 r6 r7))
    (if (or (/= pa +bios-stub-gdrom+) (/= r6 0))
        (say 1 "dreamcast: BIOS pa=" (hex pa 8) " pr=" (hex (sh-pr cpu) 8)
             " r4=" (hex r4 8) " r5=" (hex r5 8) " r6=" (hex r6 8) " r7=" (hex r7 8))
        (say 3 "dreamcast: GDC pr=" (hex (sh-pr cpu) 8)
             " r4=" (hex r4 8) " r5=" (hex r5 8) " r7=" (hex r7 8)))
    (cond
      ((= pa +bios-stub-sysinfo+)
       (setf (aref (sh-r cpu) 0) (if (= r7 3) #x8C000068 0)))
      ((= pa +bios-stub-romfont+)
       (cond
         ((= r7 0) (setf (aref (sh-r cpu) 0) #xA0100020))
         ((= r7 1)
          (if (= *romfont-locked* 0)
              (progn (setq *romfont-locked* 1) (setf (aref (sh-r cpu) 0) 0))
              (setf (aref (sh-r cpu) 0) #xFFFFFFFF)))
         ((= r7 2)
          (setq *romfont-locked* 0)
          (setf (aref (sh-r cpu) 0) 0))
         (t (setf (aref (sh-r cpu) 0) 0))))
      ((= pa +bios-stub-flashrom+)
       (bios-flashrom-syscall cpu))
      ((= pa +bios-stub-gdrom+)
       (bios-gdrom-syscall cpu))
      ((= pa +bios-stub-misc+)
       ;; 0x8C0000C0 MISC: r7=0 init, r7=1 set/get interrupt vector
       (setf (aref (sh-r cpu) 0) (if (= r7 1) #xA0001060 0)))
      ((= pa +bios-stub-system+)
       (say 1 "dreamcast: SYSTEM syscall r7=" (udec r7))
       (setf (aref (sh-r cpu) 0) 0)
       (when (= r7 0) (setq *dc-stop* 1)))))
  nil)
