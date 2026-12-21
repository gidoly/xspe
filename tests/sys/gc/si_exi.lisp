;;;; si_exi.lisp - GameCube SI WR/WRST/transfer/poll and EXI IPL SRAM/RTC/DMA checks (UNVERIFIED against live games).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun r8 (pa) (gc-read8 pa))
(defun exi-imm (data len rw)
  "immediate transfer on channel 0 -> DATA after it"
  (w32 #x0C006810 data)
  (w32 #x0C00680C (logior 1 (ash rw 2) (ash (- len 1) 4)))
  (r32 #x0C006810))

(gc-reset)

;; SI: write SIC0OUTBUF -> WRST0 (bit 28) set, shadow still 0
(w32 #x0C006400 #x00400300)
(format t "si-wrst0: sr ~8,'0X out0 ~8,'0X sh0 ~8,'0X~%"
        (r32 #x0C006438) (r32 #x0C006400) (aref *si-out-shadow* 0))

;; SI: write SISR.WR (bit 31) -> WRST0 cleared, bit 31 not latched, shadow updated
(w32 #x0C006438 #x80000000)
(format t "si-wr: sr ~8,'0X sh0 ~8,'0X~%"
        (r32 #x0C006438) (aref *si-out-shadow* 0))

;; SI: write SIC1OUTBUF -> WRST1 (bit 20) set; vblank (si-poll-field) clears WRST1 and copies to shadow[1]
(w32 #x0C00640C #x00400102)
(let ((before (r32 #x0C006438)))
  (si-poll-field)
  (format t "si-poll-wr: before ~8,'0X after ~8,'0X sh1 ~8,'0X~%"
          before (r32 #x0C006438) (aref *si-out-shadow* 1)))

;; SI: SIPOLL with EN0 (bit 7) -> RDST0 (bit 29) and RDSTINT (bit 28); reading INBUFH clears both
(w32 #x0C006430 #x80)
(si-poll-field)
(format t "si-poll-en0: sr ~8,'0X rdstint ~D~%"
        (r32 #x0C006438) (ldb (byte 1 28) (r32 #x0C006434)))
(r32 #x0C006404)
(format t "si-poll-clr: sr ~8,'0X rdstint ~D~%"
        (r32 #x0C006438) (ldb (byte 1 28) (r32 #x0C006434)))

;; SI: transfer on empty channel 1 with TCINTMSK (bit 30): TCINT (bit 31), COMERR (bit 29),
;; NOREP1 (bit 19), PI +int-si+ asserted; W1C clears TCINT and NOREP1
(w32 #x0C006480 #x00000000)
(w32 #x0C006434 (logior 1 2 (ash 3 8) (ash 1 16) (ash 1 30)))
(format t "si-xfer: csr ~8,'0X sr ~8,'0X pi ~D~%"
        (r32 #x0C006434) (r32 #x0C006438)
        (if (/= (logand (r32 #x0C003000) +int-si+) 0) 1 0))
(w32 #x0C006434 (logior (ash 1 31) (ash 1 30) 2 (ash 3 8) (ash 1 16)))
(w32 #x0C006438 #x00080000)
(format t "si-w1c: csr ~8,'0X sr ~8,'0X pi ~D~%"
        (r32 #x0C006434) (r32 #x0C006438)
        (if (/= (logand (r32 #x0C003000) +int-si+) 0) 1 0))

;; EXI: IPL device (ch0 dev1, CS bit 8) with TCINTMASK (bit 2), immediate SRAM header read
(gc-reset)
(w32 #x0C006800 (logior #x100 4))
(exi-imm #x20000100 4 1)
(let ((hdr (exi-imm 0 4 0)))
  (format t "exi-sram-imm: hdr ~8,'0X tcint ~D pi ~D~%"
          hdr (ldb (byte 1 3) (r32 #x0C006800))
          (if (/= (logand (r32 #x0C003000) +int-exi+) 0) 1 0)))
(w32 #x0C006800 (logior 8 4))
(format t "exi-w1c: csr ~8,'0X pi ~D~%"
        (r32 #x0C006800)
        (if (/= (logand (r32 #x0C003000) +int-exi+) 0) 1 0))

;; EXI DMA read: 64 bytes of IPL SRAM into MEM1 00100000h; verify checksums and flags byte #x2C
(w32 #x0C006800 (logior #x100 4))
(exi-imm #x20000100 4 1)
(w32 #x0C006804 #x00100000)
(w32 #x0C006808 64)
(w32 #x0C00680C 3)
(format t "exi-sram-dma: hdr ~8,'0X flags ~2,'0X tcint ~D pi ~D~%"
        (r32 #x00100000) (r8 (+ #x00100000 19))
        (ldb (byte 1 3) (r32 #x0C006800))
        (if (/= (logand (r32 #x0C003000) +int-exi+) 0) 1 0))

;; EXI RTC read advances with *now*
(w32 #x0C006800 4)
(w32 #x0C006800 (logior #x100 4))
(exi-imm #x20000000 4 1)
(let ((t0 (exi-imm 0 4 0)))
  (w32 #x0C006800 4)
  (setq *now* (+ *now* (* 5 +cpu-hz+)))
  (w32 #x0C006800 (logior #x100 4))
  (exi-imm #x20000000 4 1)
  (let ((t1 (exi-imm 0 4 0)))
    (format t "exi-rtc: t0 ~D t1 ~D~%" t0 t1)))
