;;;; tests/isa/ixp/prog.lisp - two-context Intel IXP Microengine packet-forwarding program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ixp)

(defvar *cpu* (make-ixp))
(declaim (type ixp *cpu*))

(define-entry main "main" ()
  (host-wmem-reserve 28)
  (let ((cpu *cpu*)
        (hdr0 0)
        (hdr1 0)
        (dst-ip 0)
        (cam-res 0)
        (proto 0)
        (crc 0)
        (nn-tag 0)
        (nn-crc 0)
        (w0 0)
        (w1 0))
    (declare (type ixp cpu)
             (type (unsigned-byte 32) hdr0 hdr1 dst-ip cam-res proto crc nn-tag nn-crc w0 w1))
    (ixp-reset cpu)
    ;; Seed SRAM with 3-word IPv4 packet header fragment
    (ixp-set-word32 (+ +sram-base+ 0) #x4500003C)
    (ixp-set-word32 (+ +sram-base+ 4) #x4011A6EC)
    (ixp-set-word32 (+ +sram-base+ 8) #xC0A8010A)
    ;; Enable Context 1 at PC #x20 and populate CAM slot 2
    (ixp-ctx-set-pc cpu 1 #x20)
    (ixp-cam-clear cpu)
    (ixp-cam-write cpu 2 #xC0A8010A 3)

    ;; Context 0: fetch from SRAM, lookup flow, extract protocol, decrement TTL, compute CRC, pass via NN
    (ixp-sram-read cpu 0 0 3 0)
    (setq hdr0 (aref (ixp-sram-rd cpu) 0)
          hdr1 (aref (ixp-sram-rd cpu) 1)
          dst-ip (aref (ixp-sram-rd cpu) 2))
    (ixp-gpr-set cpu +bank-a+ 0 +addr-rel+ hdr0)
    (ixp-gpr-set cpu +bank-a+ 1 +addr-rel+ hdr1)
    (ixp-gpr-set cpu +bank-a+ 2 +addr-rel+ dst-ip)
    (setq cam-res (ixp-cam-lookup cpu (ixp-gpr-get cpu +bank-a+ 2 +addr-rel+)))
    (setq proto (ixp-ld-field cpu +bank-b+ 0 +addr-rel+ #b0001 2 hdr1 1))
    ;; Decrement TTL byte (bits [31:24] of word 1)
    (setq hdr1 (ixp-alu-shf cpu +bank-a+ 1 +addr-rel+ +alu-sub+ hdr1 #x01000000 +shf-none+ 0))
    (ixp-crc-init cpu #xFFFFFFFF)
    (ixp-crc-step cpu +crc-32-be+ hdr0 4)
    (setq crc (ixp-crc-step cpu +crc-32-be+ hdr1 4))
    (ixp-lmem-write cpu 0 0 0 crc)
    (ixp-nn-put cpu (logior (wrap 32 (ash cam-res 8)) proto))
    (ixp-nn-put cpu hdr1)
    (ixp-ctx-signal cpu 1 1)
    ;; Yield Context 0 waiting on signal bit 2 (mask = 4) -> runs Context 1
    (ixp-ctx-arb cpu 4 #x10)

    ;; Context 1: dequeue NN descriptor + updated header, write to DRAM, signal Context 0 bit 2, kill self
    (setq nn-tag (ixp-nn-get cpu +bank-a+ 0 +addr-rel+))
    (setq nn-crc (ixp-nn-get cpu +bank-a+ 1 +addr-rel+))
    (setf (aref (ixp-dram-wr cpu) 0) nn-tag
          (aref (ixp-dram-wr cpu) 1) nn-crc)
    (ixp-dram-write cpu 0 0 2 3)
    (ixp-ctx-signal cpu 0 2)
    (ixp-ctx-arb-kill cpu)

    ;; Back in Context 0 at #x10: verify LMEM CRC matches and kill Context 0
    (ixp-lmem-read cpu +bank-b+ 1 +addr-rel+ 0 0 0)
    (ixp-ctx-arb-kill cpu)

    (setq w0 (ixp-word32 (+ +dram-base+ 0))
          w1 (ixp-word32 (+ +dram-base+ 4)))
    (host-write-string "ixp: halted ")
    (host-write-dec (ixp-halted cpu))
    (host-write-string ", steps ")
    (host-write-dec (ixp-steps cpu))
    (host-write-string ", exc ")
    (host-write-dec (ixp-exc cpu))
    (host-write-string ", dram0 ")
    (host-write-dec w0)
    (host-write-string ", dram1 ")
    (host-write-dec w1)
    (host-write-string ", lmem0 ")
    (host-write-dec (ixp-gpr-get cpu +bank-b+ 1 +addr-rel+))
    (host-newline))
  0)
