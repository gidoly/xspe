;;;; dsp_cp_stall.lisp - Regression tests for GC/Wii commercial stall fixes:
;;;;   1. DSP INIT 2-word loader param capture + CARD/GBA/Zelda(JAudio) HLE mails
;;;;   2. 64 KiB boundary-crossing 16-bit CP_FIFO_WPTR_LO/HI without tearing + CP_FIFO_BP IRQ
;;;;   3. PI_INTSR write preserving active level-triggered device IRQ lines
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun send-mail (m)
  (w16 #x0C005000 (logand (ash m -16) #xFFFF))
  (w16 #x0C005002 (logand m #xFFFF)))
(defun pi-bit (b) (ldb (byte 1 b) (r32 #x0C003000)))
(defun pass (cycles) (setq *now* (+ *now* cycles)) (run-events))
(defun rd-cp32 (lo) (logior (ash (r16 (+ lo 2)) 16) (r16 lo)))

(gc-reset)
(w32 #x0C003000 #xFFFFFFFF)
(w16 #x0C00500A #x0100) ; enable DSPINTMSK
(r16 #x0C005004) (r16 #x0C005006) ; drain silent reset init mail #x80544348

;; 1. INIT 2-word loader captures all 6 params without misparsing #xF3550000 as a ucode command,
;;    then boots CARD ucode (small IRAM-only) and handles #xFF000000 -> #x00000001
(send-mail #x80F3A001) (send-mail #x00020000) ; IRAM MM addr
(send-mail #x80F3A002) (send-mail #x000000C0) ; IRAM len (192 bytes -> CARD)
(send-mail #x80F3C002) (send-mail #x00000000) ; IRAM dst
(send-mail #x80F3C001) (send-mail #x00021000) ; DRAM MM addr
(send-mail #x80F3B002) (send-mail #x00000000) ; DRAM len
(send-mail #x80F3B001) (send-mail #xF3550000) ; DRAM dst (must NOT trigger Zelda #xF355 reply)
(let ((cnt *dsp-mail-count*))
  (send-mail #x80F3D001) (send-mail #x00000010) ; boot PC -> #xDCD10000
  (let ((k1 *dsp-ucode-kind*)
        (bh (r16 #x0C005004)) (bl (r16 #x0C005006)))
    (w16 #x0C00500A #x0180)
    (send-mail #xFF000000) ; CARD unlock -> #x00000001 + DSPINT
    (let* ((cdsp (pi-bit 6)) (ch (r16 #x0C005004)) (cl (r16 #x0C005006)))
      (w16 #x0C00500A #x0180)
      (send-mail #xCDD10002) ; HALT -> #xDCD10003, resets ucode kind
      (let ((hh (r16 #x0C005004)) (hl (r16 #x0C005006)) (k2 *dsp-ucode-kind*))
        (format t "init-card: cnt=~D kind=~D boot=~4,'0X~4,'0X card=~4,'0X~4,'0X dsp=~D halt=~4,'0X~4,'0X kind2=~D~%"
                cnt k1 bh bl ch cl cdsp hh hl k2)))))

;; 2. INIT loader boots GBA ucode (#x01A0 IRAM-only) and handles #x00000000 -> #xDCD10003
(w16 #x0C00500A #x0180)
(send-mail #x80F3A001) (send-mail #x00020000)
(send-mail #x80F3A002) (send-mail #x000001A0)
(send-mail #x80F3B002) (send-mail #x00000000)
(send-mail #x80F3D001) (send-mail #x00000010)
(let ((k1 *dsp-ucode-kind*)
      (bh (r16 #x0C005004)) (bl (r16 #x0C005006)))
  (w16 #x0C00500A #x0180)
  (send-mail #x00000000)
  (let* ((gdsp (pi-bit 6)) (rh (r16 #x0C005004)) (rl (r16 #x0C005006)) (k2 *dsp-ucode-kind*))
    (format t "gba: kind=~D boot=~4,'0X~4,'0X reply=~4,'0X~4,'0X dsp=~D kind2=~D~%"
            k1 bh bl rh rl gdsp k2)))

;; 2b. INIT loader boots Zelda/JAudio ucode -> #xDCD10000; ready mail (#x88881111 or #xF3551111)
;;     stays hidden until #xDCD10000 is popped and ev-dsp-mail fires 4000 cycles later
(gc-write8 #x00040010 #x88) (gc-write8 #x00040011 #x88)
(w16 #x0C00500A #x0180)
(send-mail #x80F3A001) (send-mail #x00040000)
(send-mail #x80F3A002) (send-mail #x00001CE0)
(send-mail #x80F3C002) (send-mail #x00000000)
(send-mail #x80F3B002) (send-mail #x00000000)
(send-mail #x80F3D001) (send-mail #x00000010)
(let ((k1 *dsp-ucode-kind*))
  (w16 #x0C00500A #x0180)
  (let ((b1h (r16 #x0C005004)) (b1l (r16 #x0C005006))
        (m1 (ldb (byte 1 15) (r16 #x0C005004))) (d1p (pi-bit 6)))
    (pass 4000)
    (let ((d1 (pi-bit 6)) (r1h (r16 #x0C005004)) (r1l (r16 #x0C005006)))
      (w16 #x0C00500A #x0180)
      (let ((d1e (pi-bit 6)))
        (gc-write8 #x00042020 #xF3) (gc-write8 #x00042021 #x55)
        (send-mail #x80F3A001) (send-mail #x00042000)
        (send-mail #x80F3A002) (send-mail #x00001CE0)
        (send-mail #x80F3B002) (send-mail #x00000000)
        (send-mail #x80F3D001) (send-mail #x00000010)
        (let ((k2 *dsp-ucode-kind*))
          (w16 #x0C00500A #x0180)
          (let ((b2h (r16 #x0C005004)) (b2l (r16 #x0C005006))
                (m2 (ldb (byte 1 15) (r16 #x0C005004))) (d2p (pi-bit 6)))
            (pass 4000)
            (let ((d2 (pi-bit 6)) (r2h (r16 #x0C005004)) (r2l (r16 #x0C005006)))
              (w16 #x0C00500A #x0180)
              (let ((d2e (pi-bit 6)))
                (format t "zelda-boot: k1=~D b1=~4,'0X~4,'0X pre1=~D/~D dsp1=~D r1=~4,'0X~4,'0X/~D k2=~D b2=~4,'0X~4,'0X pre2=~D/~D dsp2=~D r2=~4,'0X~4,'0X/~D~%"
                        k1 b1h b1l m1 d1p d1 r1h r1l d1e k2 b2h b2l m2 d2p d2 r2h r2l d2e)))))))))

;; 3. Zelda/JAudio HLE mail sequences: #xF355xxxx, #x8888xxxx, 2-word #x8000xxxx, 4-word ARAM-DMA
(w16 #x0C00500A #x0180)
(send-mail #xF3550001)
(let ((fh (r16 #x0C005004)) (fl (r16 #x0C005006)))
  (w16 #x0C00500A #x0180)
  (send-mail #x88880002)
  (let ((eh (r16 #x0C005004)) (el (r16 #x0C005006)))
    (w16 #x0C00500A #x0180)
    (send-mail #x80000001) (send-mail #x00030000)
    (let ((ch (r16 #x0C005004)) (cl (r16 #x0C005006)))
      (w16 #x0C00500A #x0180)
      (mem-write 32 #x00010000 #xCAFEBABE)
      (send-mail #x8BF60000) (send-mail #x00010000) (send-mail #x00000400) (send-mail #x00000020)
      (let ((d1h (r16 #x0C005004)) (d1l (r16 #x0C005006)))
        (w16 #x0C00500A #x0180)
        (send-mail #x8BF60000) (send-mail #x00010040) (send-mail #x00000400) (send-mail #x80000020)
        (let ((d2h (r16 #x0C005004)) (d2l (r16 #x0C005006)))
          (format t "zelda: f3=~4,'0X~4,'0X m88=~4,'0X~4,'0X cmd=~4,'0X~4,'0X dma1=~4,'0X~4,'0X dma2=~4,'0X~4,'0X data=~8,'0X~%"
                  fh fl eh el ch cl d1h d1l d2h d2l (mem-read 32 #x00010040)))))))

;; 4. CP_FIFO_WPTR LO/HI drain (both halves) + CP_FIFO_BP IRQ
;;    Ring [00100000..00120000), burst 1 at 0010FFE0 (token 1111), burst 2 at 00110000 (token 2222),
;;    burst 3 at 00110020 (token 3333)
(dotimes (i 96) (gc-write8 (+ #x0010FFE0 i) 0))
(gc-write8 #x0010FFE0 #x61) (gc-write8 #x0010FFE1 #x47) (gc-write8 #x0010FFE2 #x00)
(gc-write8 #x0010FFE3 #x11) (gc-write8 #x0010FFE4 #x11)
(gc-write8 #x00110000 #x61) (gc-write8 #x00110001 #x47) (gc-write8 #x00110002 #x00)
(gc-write8 #x00110003 #x22) (gc-write8 #x00110004 #x22)
(gc-write8 #x00110020 #x61) (gc-write8 #x00110021 #x47) (gc-write8 #x00110022 #x00)
(gc-write8 #x00110023 #x33) (gc-write8 #x00110024 #x33)
(w16 #x0C000002 #x0000)
(w16 #x0C000020 #x0000) (w16 #x0C000022 #x0010) ; BASE = 00100000
(w16 #x0C000024 #xFFE0) (w16 #x0C000026 #x0011) ; END  = 0011FFE0
(w16 #x0C000038 #xFFE0) (w16 #x0C00003A #x0010) ; RPTR = 0010FFE0
(w16 #x0C000034 #xFFE0) (w16 #x0C000036 #x0010) ; WPTR = 0010FFE0
(w16 #x0C000030 #x0000) (w16 #x0C000032 #x0000) ; DIST = 0
(w16 #x0C00003C #x0000) (w16 #x0C00003E #x0011) ; BP   = 00110000
(w16 #x0C000002 #x0023)                         ; GPReadEnable | BPEnable | BPIntEnable
;; Write WPTR_LO first (crosses 64 KiB boundary: 0010FFE0 -> 00110020); wptr < rptr must NOT drain
(w16 #x0C000034 #x0020)
(let ((rp-mid (rd-cp32 #x0C000038))
      (tok-mid (r16 #x0C00100E)))
  ;; Write WPTR_HI -> drains Burst 1 and stops at BP=00110000 with CP_SR bit 4 & +int-cp+ raised
  (w16 #x0C000036 #x0011)
  (let ((rp-bp (rd-cp32 #x0C000038))
        (tok-bp (r16 #x0C00100E))
        (sr-bp (r16 #x0C000000))
        (cp-bp (pi-bit 11)))
    ;; Clear BPEnable -> clears BPInt, drops +int-cp+, drains Burst 2
    (w16 #x0C000002 #x0001)
    (format t "cp-bp: mid=~8,'0X/~4,'0X bp=~8,'0X/~4,'0X/~4,'0X/~D after=~8,'0X/~4,'0X/~4,'0X/~D~%"
            rp-mid tok-mid rp-bp tok-bp sr-bp cp-bp
            (rd-cp32 #x0C000038) (r16 #x0C00100E) (r16 #x0C000000) (pi-bit 11))
    ;; Unlinked CP FIFO drains when writing WPTR_HI (#x36) then WPTR_LO (#x34)
    (w16 #x0C000036 #x0011)
    (let ((rp-hi (rd-cp32 #x0C000038))
          (tok-hi (r16 #x0C00100E)))
      (w16 #x0C000034 #x0040)
      (format t "cp-lo: pre=~8,'0X/~4,'0X post=~8,'0X/~4,'0X~%"
              rp-hi tok-hi (rd-cp32 #x0C000038) (r16 #x0C00100E)))))

;; 4b. HashEctor CRC + #x8888 protocol does not false-positive when #xF355 also appears in IRAM
(gc-write8 #x00044000 #x01) (gc-write8 #x00044001 #x02)
(gc-write8 #x00044002 #x03) (gc-write8 #x00044003 #x04)
(gc-write8 #x00044010 #x88) (gc-write8 #x00044011 #x88)
(gc-write8 #x00044020 #xF3) (gc-write8 #x00044021 #x55)
(let ((h (dsp-iram-crc32 #x00044000 4)))
  (setq *dsp-iram-mm* #x00044000 *dsp-iram-len* #x1CE0)
  (format t "dsp-hash: ector=~8,'0X init=~8,'0X~%" h (dsp-zelda-init-mail))
  (setq *dsp-iram-mm* 0 *dsp-iram-len* 0))

;; 5. PI_INTSR write preserves active level-triggered device IRQ line (+int-dsp+ from DSPINT)
(setq *dspcr* (logior *dspcr* #x0080))
(dsp-update-interrupts)
(let ((pre (pi-bit 6)))
  (w32 #x0C003000 #xFFFFFFFF)
  (let ((post-w1c (pi-bit 6)))
    (w16 #x0C00500A #x0180)
    (format t "pi-lvl: pre=~D post-w1c=~D post-dev=~D~%" pre post-w1c (pi-bit 6))))

;; 6. HLE dsp-read16 #x06 clears DSPINT and drops +int-dsp+ when mailbox empties
(w16 #x0C00500A #x0180)
(dsp-send-mail #x12345678)
(let* ((pre-csr (r16 #x0C00500A)) (pre-dsp (pi-bit 6))
       (mh (r16 #x0C005004)) (ml (r16 #x0C005006))
       (post-csr (r16 #x0C00500A)) (post-dsp (pi-bit 6)))
  (format t "dspint-pop: pre=~4,'0X/~D mail=~4,'0X~4,'0X post=~4,'0X/~D~%"
          pre-csr pre-dsp mh ml post-csr post-dsp))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
