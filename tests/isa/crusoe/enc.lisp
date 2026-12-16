;;;; enc.lisp - Crusoe VLIW molecule and atom encoding tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(chk "model.tm5900" (not (null (member 'tm5900 (crusoe-models)))) t)

;; Atom encoders
(let ((w (crusoe-enc-alu 0 #x100 3 1 2 3)))
  (chk "alu.type"  (logand (ash w -29) 7) 0)
  (chk "alu.op"    (logand (ash w -20) #x1FF) #x100)
  (chk "alu.rd"    (logand (ash w -14) #x3F) 3)
  (chk "alu.ra"    (logand (ash w -8) #x3F) 1)
  (chk "alu.rb"    (logand (ash w -2) #x3F) 2)
  (chk "alu.w"     (logand w 3) 3))

(let ((wi (crusoe-enc-alu-imm 0 #x103 4 5 #xFE)))
  (chk "alui.op"   (logand (ash wi -20) #x1FF) #x103)
  (chk "alui.rd"   (logand (ash wi -14) #x3F) 4)
  (chk "alui.ra"   (logand (ash wi -8) #x3F) 5)
  (chk "alui.imm8" (logand wi #xFF) #xFE))

;; LSU selector placement: store puts sel in rd, load puts sel in ra
(let ((ld (crusoe-enc-lsu #x050 #x14 36 37 3))
      (st (crusoe-enc-lsu #x044 #x1C 39 38 3)))
  (chk "lsu.ld.rd" (logand (ash ld -14) #x3F) 37)
  (chk "lsu.ld.ra" (logand (ash ld -8) #x3F) #x14)
  (chk "lsu.ld.rb" (logand (ash ld -2) #x3F) 36)
  (chk "lsu.st.rd" (logand (ash st -14) #x3F) #x1C)
  (chk "lsu.st.ra" (logand (ash st -8) #x3F) 38)
  (chk "lsu.st.rb" (logand (ash st -2) #x3F) 39))

;; Filler nops
(chk "nop.alu.op" (logand (ash (crusoe-nop-alu) -20) #x1FF) #x14B)
(chk "nop.lsu.op" (logand (ash (crusoe-nop-lsu) -20) #x1FF) #x03B)

;; BRU direct, indirect, return
(let ((bd (crusoe-enc-bru-direct +bru-br5+ +cond-ne+ 0 #x128))
      (bc (crusoe-enc-bru-direct +bru-jmp+ 1 0 #x200))
      (bi (crusoe-enc-bru-indirect +bru-jmp+ 0 0 #x1234 9 1))
      (br (crusoe-enc-bru-ret +bru-ret+ 0)))
  (chk "bru.d.type" (logand (ash bd -29) 7) 5)
  (chk "bru.d.cond" (logand (ash bd -25) #xF) +cond-ne+)
  (chk "bru.d.tgt"  (ash (logand bd #x7FFFFF) 3) #x128)
  (chk "bru.c.call" (logand (ash bc -25) #xF) 1)
  (chk "bru.i.ind"  (logand (ash bi -23) 1) 1)
  (chk "bru.i.ra"   (logand (ash bi -1) #x3F) 9)
  (chk "bru.ret"    br 0))

;; All 4 bundle types + commit bits
(multiple-value-bind (w0 w1 w2 w3)
    (crusoe-pack-t0 (crusoe-nop-lsu) (crusoe-nop-alu) (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1)
  (chk "t0.type"   (logand (ash w1 -29) 3) 0)
  (chk "t0.commit" (logand (ash w1 -31) 1) 1)
  (chk "t0.w2"     w2 (crusoe-nop-alu))
  (chk "t0.w3"     w3 (crusoe-nop-lsu))
  (chk "t0.w0"     w0 0))

(multiple-value-bind (w0 w1 w2 w3)
    (crusoe-pack-t0-imm32 (crusoe-nop-lsu) (crusoe-enc-alu-imm 0 #x183 1 63 0) (crusoe-nop-alu) #x12345678)
  (chk "t0i.type"   (logand (ash w1 -29) 3) 0)
  (chk "t0i.commit" (logand (ash w1 -31) 1) 0)
  (chk "t0i.imm32"  w0 #x12345678)
  (chk "t0i.w2w3"   (logand w2 w3) (logand (crusoe-nop-alu) (crusoe-nop-lsu))))

(multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t1 (crusoe-nop-lsu) (crusoe-nop-alu) 1)
  (chk "t1.hdr" (ash w1 -29) 5)
  (chk "t1.w0"  w0 (crusoe-nop-alu))
  (chk "t1.pad" (+ w2 w3) 0))

(multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t2 (crusoe-nop-alu) (crusoe-nop-alu) 0)
  (chk "t2.hdr" (ash w1 -29) 2)
  (chk "t2.w0"  w0 (crusoe-nop-alu))
  (chk "t2.pad" (+ w2 w3) 0))

(multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t2-imm32 (crusoe-enc-alu-imm 0 #x183 2 63 0) #xCAFEBABE 1)
  (chk "t2i.hdr"  (ash w1 -29) 6)
  (chk "t2i.imm"  w0 #xCAFEBABE)
  (chk "t2i.pad"  (+ w2 w3) 0))

(multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t3 (crusoe-nop-alu) (crusoe-enc-bru-direct +bru-jmp+ 0 0 #x300) 1)
  (chk "t3.hdr" (ash w1 -29) 7)
  (chk "t3.tgt" (ash (logand w0 #x7FFFFF) 3) #x300)
  (chk "t3.pad" (+ w2 w3) 0))

(summary "crusoe_enc")
