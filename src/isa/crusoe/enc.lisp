;;;; enc.lisp - molecule and atom encoders for Transmeta Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defun crusoe-enc-alu (type op rd ra rb width)
  "Encode 32-bit ALU/LSU register-format atom word."
  (declare (type (unsigned-byte 8) type width)
           (type (unsigned-byte 16) op)
           (type (unsigned-byte 8) rd ra rb))
  (logior (ash (logand type 7) 29)
          (ash (logand op #x1FF) 20)
          (ash (logand rd #x3F) 14)
          (ash (logand ra #x3F) 8)
          (ash (logand rb #x3F) 2)
          (logand width 3)))

(defun crusoe-enc-alu-imm (type op rd ra imm8)
  "Encode 32-bit ALU/LSU immediate-format atom word."
  (declare (type (unsigned-byte 8) type rd ra imm8)
           (type (unsigned-byte 16) op))
  (logior (ash (logand type 7) 29)
          (ash (logand op #x1FF) 20)
          (ash (logand rd #x3F) 14)
          (ash (logand ra #x3F) 8)
          (logand imm8 #xFF)))

(defun crusoe-enc-lsu (op sel rb reg width)
  "Encode 32-bit LSU load/store atom word using selector SEL in rd (store) or ra (load)."
  (declare (type (unsigned-byte 16) op)
           (type (unsigned-byte 8) sel rb reg width))
  (if (/= (logand op 4) 0)
      (crusoe-enc-alu 0 op sel reg rb width)
      (crusoe-enc-alu 0 op reg sel rb width)))

(defun crusoe-enc-bru-direct (type cond b24 target)
  "Encode 32-bit BRU direct branch/jump/call word (8-byte aligned TARGET)."
  (declare (type (unsigned-byte 8) type cond b24)
           (type (unsigned-byte 32) target))
  (logior (ash (logand type 7) 29)
          (ash (logand cond #xF) 25)
          (ash (logand b24 1) 24)
          (logand (ash target -3) #x7FFFFF)))

(defun crusoe-enc-bru-indirect (type cond b24 b7-22 ra b0)
  "Encode 32-bit BRU indirect jump/call/return word via register RA."
  (declare (type (unsigned-byte 8) type cond b24 ra b0)
           (type (unsigned-byte 16) b7-22))
  (logior (ash (logand type 7) 29)
          (ash (logand cond #xF) 25)
          (ash (logand b24 1) 24)
          (ash 1 23)
          (ash (logand b7-22 #xFFFF) 7)
          (ash (logand ra #x3F) 1)
          (logand b0 1)))

(defun crusoe-enc-bru-ret (type cond)
  "Encode 32-bit BRU return atom (types 0, 1, 3)."
  (declare (type (unsigned-byte 8) type cond))
  (crusoe-enc-bru-direct type cond 0 0))

(defun crusoe-nop-alu ()
  "Canonical ALU filler NOP atom (op #x14B)."
  (crusoe-enc-alu-imm 0 #x14B 0 0 0))

(defun crusoe-nop-lsu ()
  "Canonical LSU filler NOP atom (op #x03B)."
  (crusoe-enc-alu-imm 0 #x03B 0 0 0))

(defun crusoe-with-hdr (word btype commit)
  "Set bits [31:29] of WORD to (commit<<2 | btype) while preserving bits [28:0]."
  (declare (type (unsigned-byte 32) word)
           (type (unsigned-byte 8) btype commit))
  (let ((hdr (logior (ash (logand commit 1) 2) (logand btype 3))))
    (declare (type (unsigned-byte 8) hdr))
    (logior (ash hdr 29) (logand word #x1FFFFFFF))))

(defun crusoe-pack-t0 (lsu alu0 alu1 bru commit)
  "Pack 128-bit type-0 bundle -> (values w0 w1 w2 w3)."
  (declare (type (unsigned-byte 32) lsu alu0 alu1 bru)
           (type (unsigned-byte 8) commit))
  (values bru (crusoe-with-hdr alu0 0 commit) alu1 lsu))

(defun crusoe-pack-t0-imm32 (lsu alu0 alu1 imm32)
  "Pack 128-bit type-0 long-immediate bundle (commit=0) -> (values w0 w1 w2 w3)."
  (declare (type (unsigned-byte 32) lsu alu0 alu1 imm32))
  (values imm32 (crusoe-with-hdr alu0 0 0) alu1 lsu))

(defun crusoe-pack-t1 (lsu alu1 commit)
  "Pack 64-bit type-1 bundle -> (values w0 w1 0 0)."
  (declare (type (unsigned-byte 32) lsu alu1)
           (type (unsigned-byte 8) commit))
  (values alu1 (crusoe-with-hdr lsu 1 commit) 0 0))

(defun crusoe-pack-t2 (alu0 alu1 commit)
  "Pack 64-bit type-2 bundle -> (values w0 w1 0 0)."
  (declare (type (unsigned-byte 32) alu0 alu1)
           (type (unsigned-byte 8) commit))
  (values alu1 (crusoe-with-hdr alu0 2 commit) 0 0))

(defun crusoe-pack-t2-imm32 (alu0 imm32 commit)
  "Pack 64-bit type-2 long-immediate bundle -> (values w0 w1 0 0)."
  (declare (type (unsigned-byte 32) alu0 imm32)
           (type (unsigned-byte 8) commit))
  (values imm32 (crusoe-with-hdr alu0 2 commit) 0 0))

(defun crusoe-pack-t3 (alu0 bru commit)
  "Pack 64-bit type-3 bundle -> (values w0 w1 0 0)."
  (declare (type (unsigned-byte 32) alu0 bru)
           (type (unsigned-byte 8) commit))
  (values bru (crusoe-with-hdr alu0 3 commit) 0 0))
