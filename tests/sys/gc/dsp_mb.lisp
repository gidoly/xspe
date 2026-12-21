;;;; dsp_mb.lisp - Shared GC/Wii DSP mailboxes (IN/OUT hi/lo) and DSP_CSR ARINT/DSPINT/AIDINT W1C & PI IRQ gating.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun pass (cycles) (setq *now* (+ *now* cycles)) (run-events))
(defun pi-dsp () (ldb (byte 1 6) (r32 #x0C003000)))

(gc-reset)
(w32 #x0C003000 #xFFFFFFFF)

;; Reset state: DSPCR has HALT (bit 2) and DSPInit (bit 11); mailboxes empty; PI DSP line low
(format t "init: csr=~4,'0X in=~4,'0X~4,'0X out=~4,'0X~4,'0X pi=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r16 #x0C005000) (r16 #x0C005002)
        (r16 #x0C005004) (r16 #x0C005006) (r32 #x0C003000) (pi-dsp))

;; CPU -> DSP mailbox (00 hi / 02 lo): hi write latches bit 15; lo write sends mail and clears bit 15
(w16 #x0C005000 #x8054)
(format t "mb-in-hi: ~4,'0X~4,'0X sent=~D~%"
        (r16 #x0C005000) (r16 #x0C005002) *dsp-mails-sent*)
(w16 #x0C005002 #x4348)
(format t "mb-in-lo: ~4,'0X~4,'0X sent=~D~%"
        (r16 #x0C005000) (r16 #x0C005002) *dsp-mails-sent*)

;; Second CPU -> DSP mail is counted without repeating the diagnostic message
(w16 #x0C005000 #xCDD1)
(w16 #x0C005002 #x0000)
(format t "mb-in-2: ~4,'0X~4,'0X sent=~D~%"
        (r16 #x0C005000) (r16 #x0C005002) *dsp-mails-sent*)

;; DSP -> CPU mailbox (04 hi / 06 lo): DSPInit 1->0 while HALT=1 sets DSPInitCode and holds mail
(w16 #x0C00500A #x0004)
(format t "mb-out-halt: csr=~4,'0X out=~4,'0X~4,'0X~%"
        (r16 #x0C00500A) (r16 #x0C005004) (r16 #x0C005006))

;; Clearing HALT delivers #x80544348; hi read preserves bit 15; lo read clears bit 15
(w16 #x0C00500A #x0000)
(format t "mb-out-hi: ~4,'0X ~4,'0X lo=~4,'0X after=~4,'0X~4,'0X~%"
        (r16 #x0C005004) (r16 #x0C005004) (r16 #x0C005006)
        (r16 #x0C005004) (r16 #x0C005006))

;; ARDMA completion raises ARINT (bit 5), busy bit 9 is read-only, ARINTMSK (bit 6) gates PI +int-dsp+
(mem-write 32 #x1000 #xDEADBEEF)
(w32 #x0C005020 #x1000)
(w32 #x0C005024 #x0200)
(w32 #x0C005028 32)
(let ((busy-pre (r16 #x0C00500A)))
  (w16 #x0C00500A #x0000)
  (format t "ar-busy: pre=~4,'0X kept=~4,'0X dsp=~D~%"
          busy-pre (r16 #x0C00500A) (pi-dsp)))
(pass 32)
(format t "ar-masked: csr=~4,'0X pi=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r32 #x0C003000) (pi-dsp))
(w16 #x0C00500A #x0040)
(format t "ar-en: csr=~4,'0X pi=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r32 #x0C003000) (pi-dsp))
(w16 #x0C00500A #x0060)
(format t "ar-clr: csr=~4,'0X pi=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r32 #x0C003000) (pi-dsp))

;; Reverse ARDMA (ARAM -> MEM1) round-trips data and raises ARINT with ARINTMSK still enabled
(w32 #x0C005020 #x1040)
(w32 #x0C005024 #x0200)
(w32 #x0C005028 (logior #x80000000 32))
(pass 32)
(format t "ar-back: data=~8,'0X csr=~4,'0X dsp=~D~%"
        (mem-read 32 #x1040) (r16 #x0C00500A) (pi-dsp))
(w16 #x0C00500A #x0020)

;; Independent W1C & mask gating for DSPINT (7/8), ARINT (5/6), and AIDINT (3/4)
(setq *dspcr* (logior *dspcr* #x0080))
(dsp-update-interrupts)
(format t "dspint-masked: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))
(w16 #x0C00500A #x0100)
(format t "dspint-en: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))
(setq *dspcr* (logior *dspcr* #x0028))
(dsp-update-interrupts)
(w16 #x0C00500A #x0108)
(format t "w1c-aid: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))
(w16 #x0C00500A #x0180)
(format t "w1c-dsp: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))
(w16 #x0C00500A #x0040)
(format t "ar-reen: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))
(w16 #x0C00500A #x0060)
(format t "ar-reclr: csr=~4,'0X dsp=~D~%" (r16 #x0C00500A) (pi-dsp))

;; AIDINT (3/4) gating and RES (bit 0) self-clear
(setq *dspcr* (logior *dspcr* #x0008))
(dsp-update-interrupts)
(w16 #x0C00500A #x0000)
(let ((m-off (pi-dsp)))
  (w16 #x0C00500A #x0010)
  (let ((m-on (pi-dsp)))
    (w16 #x0C00500A #x0000)
    (let ((latched (r16 #x0C00500A))
          (m-off2 (pi-dsp)))
      (w16 #x0C00500A #x0008)
      (format t "aid-gate: off=~D on=~D latched=~4,'0X off2=~D clr=~4,'0X dsp=~D~%"
              m-off m-on latched m-off2 (r16 #x0C00500A) (pi-dsp)))))

(w16 #x0C00500A #x0001)
(format t "res: csr=~4,'0X dsp=~D mail=~4,'0X~4,'0X~%"
        (r16 #x0C00500A) (pi-dsp) (r16 #x0C005004) (r16 #x0C005006))

;; INIT boot task (#x80F3D001 + PC -> #xDCD10000) and AX/Zelda resume (#xCDD10001 -> #xDCD10002) handshake
(w16 #x0C00500A #x0100)
(w16 #x0C005000 #x80F3)
(w16 #x0C005002 #xD001)
(w16 #x0C005000 #x0000)
(w16 #x0C005002 #x0010)
(let ((hi (r16 #x0C005004))
      (lo (r16 #x0C005006))
      (csr (r16 #x0C00500A))
      (dsp (pi-dsp)))
  (w16 #x0C00500A #x0180)
  (w16 #x0C005000 #xCDD1)
  (w16 #x0C005002 #x0001)
  (let ((rhi (r16 #x0C005004))
        (rlo (r16 #x0C005006))
        (rcsr (r16 #x0C00500A))
        (rdsp (pi-dsp)))
    (format t "init-boot: ~4,'0X~4,'0X csr=~4,'0X dsp=~D resume=~4,'0X~4,'0X rcsr=~4,'0X rdsp=~D~%"
            hi lo csr dsp rhi rlo rcsr rdsp)))

;; Multi-entry DSP->CPU mailbox FIFO ordering and DSPINT re-assert until last entry popped
(w16 #x0C00500A #x0180)
(dsp-send-mail #x11112222)
(dsp-send-mail #x33334444)
(dsp-send-mail #x55556666)
(let ((h1 (r16 #x0C005004)) (l1 (r16 #x0C005006)) (c1 (r16 #x0C00500A)))
  (w16 #x0C00500A #x0180)
  (let ((h2 (r16 #x0C005004)) (l2 (r16 #x0C005006)) (c2 (r16 #x0C00500A)))
    (w16 #x0C00500A #x0180)
    (let ((h3 (r16 #x0C005004)) (l3 (r16 #x0C005006)) (h4 (r16 #x0C005004)))
      (format t "fifo: ~4,'0X~4,'0X(~4,'0X) ~4,'0X~4,'0X(~4,'0X) ~4,'0X~4,'0X empty=~4,'0X~%"
              h1 l1 c1 h2 l2 c2 h3 l3 h4))))

;; AX (#xBABE0000 + cmdlist addr -> #xDCD10002) and Zelda/JAudio sync acks
(w16 #x0C00500A #x0180)
(w16 #x0C005000 #xBABE)
(w16 #x0C005002 #x0000)
(w16 #x0C005000 #x0012)
(w16 #x0C005002 #x3456)
(let ((ah (r16 #x0C005004)) (al (r16 #x0C005006)))
  (w16 #x0C005000 #xF355)
  (w16 #x0C005002 #x0000)
  (let ((zh1 (r16 #x0C005004)) (zl1 (r16 #x0C005006)))
    (w16 #x0C005000 #x8888)
    (w16 #x0C005002 #x0000)
    (format t "ucode: ax=~4,'0X~4,'0X z1=~4,'0X~4,'0X z2=~4,'0X~4,'0X~%"
            ah al zh1 zl1 (r16 #x0C005004) (r16 #x0C005006))))

;; Full 10-word INIT boot: Zelda/JAudio (dram=0) queues second mail (#x88881111 or #xF3551111); AX (dram!=0) only #xDCD10000
(defun send-mail32 (v)
  (w16 #x0C005000 (ash v -16))
  (w16 #x0C005002 (logand v #xFFFF)))
(defun send-init-task (iram-addr dram-addr iram-len)
  (send-mail32 #x80F3A001) (send-mail32 iram-addr)
  (send-mail32 #x80F3C002) (send-mail32 dram-addr)
  (send-mail32 #x80F3A002) (send-mail32 iram-len)
  (send-mail32 #x80F3B002) (send-mail32 #x00000000)
  (send-mail32 #x80F3D001) (send-mail32 #x00000010))
(dotimes (i 16) (w16 (+ #x2000 (* i 2)) 0))
(w16 #x0C00500A #x0180)
(send-init-task #x00002000 #x00000000 #x00000020)
(let ((d1h (r16 #x0C005004)) (d1l (r16 #x0C005006))
      (z1h (r16 #x0C005004)) (z1l (r16 #x0C005006)))
  (w16 #x200C #xF355)
  (w16 #x0C00500A #x0180)
  (send-init-task #x00002000 #x00000000 #x00000020)
  (let ((d2h (r16 #x0C005004)) (d2l (r16 #x0C005006))
        (z2h (r16 #x0C005004)) (z2l (r16 #x0C005006)))
    (w16 #x0C00500A #x0180)
    (send-init-task #x00002000 #x00003000 #x00000020)
    (let ((ah (r16 #x0C005004)) (al (r16 #x0C005006))
          (ae (r16 #x0C005004)))
      (format t "init-full: zdef=~4,'0X~4,'0X,~4,'0X~4,'0X zf355=~4,'0X~4,'0X,~4,'0X~4,'0X ax=~4,'0X~4,'0X,empty=~4,'0X~%"
              d1h d1l z1h z1l d2h d2l z2h z2l ah al ae))))

;; Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
