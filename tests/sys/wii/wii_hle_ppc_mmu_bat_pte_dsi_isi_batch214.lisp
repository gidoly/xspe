;;;; wii_hle_ppc_mmu_bat_pte_dsi_isi_batch214.lisp - Wii/GC HLE/MLE Batch 214:
;;;;   Live Broadway PPC32 MMU Address Translation & Fault Suite:
;;;;     1. Custom DBAT3 mapping: remap VA 0xD0000000 -> PA 0x00020000 (128 KiB,
;;;;        overriding Wii default DBAT5), verifying bidirectional load/store
;;;;        aliasing with 0x80020000.
;;;;        Note: src/isa/ppc/oea.lisp ppc-bat-lookup does not enforce BATL.PP;
;;;;        PP read-only protection fault is tested on the hashed page table below.
;;;;     2. Segment registers (mtsr/mfsr) + SDR1 Hashed Page Table:
;;;;        - Primary hash PTE (H=0) lookup for 0x50000000 -> PA 0x00040000 (R=1, C=0).
;;;;        - Secondary hash PTE (H=1) lookup for 0x50001000 -> PA 0x00041000
;;;;          with store updating both R and C bits (R=1, C=1).
;;;;        - Read-only PTE (PP=3, key=0) at 0x50002000 -> load succeeds, store
;;;;          raises DSI 0x300 with DAR=0x50002000, DSISR=0x0A000000.
;;;;        - Unmapped page load at 0x50003000 -> DSI 0x300 (DSISR=0x40000000).
;;;;        - Unmapped page store at 0x50003004 -> DSI 0x300 (DSISR=0x42000000).
;;;;        - tlbie + tlbsync + PTE remap of 0x50000000 -> PA 0x00043000.
;;;;     3. Instruction translation & ISI 0x400 faults:
;;;;        - IBAT3 mapping 0x60000000 -> PA 0x00030000 (call via blrl).
;;;;        - Executable page via SR4 + PTE 0x40000000 -> PA 0x00044000 (R=1).
;;;;        - Unmapped instruction fetch 0x40001000 -> ISI 0x400 (SRR1=0x40002032).
;;;;        - No-execute segment (SR4.N=1) fetch 0x40000000 -> ISI 0x400 (SRR1=0x10002032).
;;;;     4. Verify done=B214D00E, unk=0, unmap=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand (ash (logand ra 31) 16) #x1F0000)
          (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-rlwinm (ra rs sh mb me)
  (logior (ash 21 26)
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand sh 31) 11)
          (ash (logand mb 31) 6)
          (ash (logand me 31) 1)))
(defun ppc-add (rd ra rb)
  (logior #x7C000214
          (ash (logand rd 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-mfspr (rd spr)
  (logior #x7C0002A6
          (ash (logand rd 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mfsr (rd sr)
  (logior #x7C0004A6 (ash (logand rd 31) 21) (ash (logand sr 15) 16)))
(defun ppc-mtsr (sr rs)
  (logior #x7C0001A4 (ash (logand rs 31) 21) (ash (logand sr 15) 16)))
(defun ppc-tlbie (rb)
  (logior #x7C000264 (ash (logand rb 31) 11)))
(defun ppc-tlbsync () #x7C00046C)
(defun ppc-blr () #x4E800020)
(defun ppc-blrl () #x4E800021)
(defun ppc-bctr () #x4E800420)
(defun ppc-rfi () #x4C000064)

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

(defun hex (v w) (format nil "~V,'0X" w v))

(defun pte-addr (sdr1 vsid ea hbit)
  (let* ((htaborg (logand sdr1 #xFFFF0000))
         (htabmask (ldb (byte 9 0) sdr1))
         (page-idx (ldb (byte 16 12) ea))
         (h1 (logxor (logand vsid #x7FFFF) page-idx))
         (h (if (= hbit 1) (logand (lognot h1) #x7FFFF) h1))
         (mid9 (logand (ldb (byte 9 10) h) htabmask))
         (lo10 (logand h #x3FF)))
    (logior htaborg (ash mid9 16) (ash lo10 6))))

(defun install-pte (sdr1 vsid ea hbit pa pp)
  (let* ((pte (pte-addr sdr1 vsid ea hbit))
         (api (ldb (byte 6 22) ea))
         (w0 (logior #x80000000 (ash (logand vsid #xFFFFFF) 7) (ash (logand hbit 1) 6) api))
         (w1 (logior (logand pa #xFFFFF000) (logand pp 3))))
    (gc-write32 pte w0)
    (gc-write32 (+ pte 4) w1)
    pte))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer at PA 0x00005000..0x000050FF
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Zero 64 KiB Hashed Page Table (HTAB) at PA 0x00100000..0x0010FFFF
(dotimes (i 16384)
  (gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Install real-mode 0x300 DSI handler
;; Buffer slots (PA 0x5000):
;;   +0x24 dsi_cnt
;;   +0x30 + i*0x10: dar, dsisr, srr1
(setq *asm-pc* #x00000300)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x24 11))
(emit (ppc-addi 8 9 1))
(emit (ppc-stw 8 #x24 11))
(emit (ppc-rlwinm 9 9 4 0 27))
(emit (ppc-add 10 11 9))
(emit (ppc-mfspr 8 19))            ; DAR
(emit (ppc-stw 8 #x30 10))
(emit (ppc-mfspr 8 18))            ; DSISR
(emit (ppc-stw 8 #x34 10))
(emit (ppc-mfspr 8 27))            ; SRR1
(emit (ppc-stw 8 #x38 10))
(emit (ppc-mfspr 9 26))            ; SRR0 += 4 (skip faulting load/store)
(emit (ppc-addi 9 9 4))
(emit (ppc-mtspr 26 9))
(emit (ppc-rfi))

;; Install real-mode 0x400 ISI handler
;; Buffer slots (PA 0x5000):
;;   +0x70 isi_cnt
;;   +0x80 + i*0x08: srr0, srr1
;; Redirects SRR0 to preloaded resume address in r15
(setq *asm-pc* #x00000400)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x70 11))
(emit (ppc-addi 8 9 1))
(emit (ppc-stw 8 #x70 11))
(emit (ppc-rlwinm 9 9 3 0 28))
(emit (ppc-add 10 11 9))
(emit (ppc-mfspr 8 26))            ; SRR0 (faulting fetch EA)
(emit (ppc-stw 8 #x80 10))
(emit (ppc-mfspr 8 27))            ; SRR1
(emit (ppc-stw 8 #x84 10))
(emit (ppc-mtspr 26 15))           ; redirect SRR0 -> r15
(emit (ppc-rfi))

;; Pre-seed target physical pages
(gc-write32 #x00020100 0)
(gc-write32 #x00020104 0)
(gc-write32 #x00040000 #x1111AAAA) ; primary PTE data page A
(gc-write32 #x00041000 0)          ; secondary PTE data page B
(gc-write32 #x00042000 #x3333CCCC) ; RO (PP=3) PTE data page C
(gc-write32 #x00043000 #x4444DDDD) ; remap target data page D

;; Tiny IBAT3 stub at PA 0x00060000 (128 KiB aligned, mapped at VA 0x60000000)
(setq *asm-pc* #x00060000)
(emit-li32 3 #x1B47300D)
(emit (ppc-blr))

;; Tiny SR4+PTE executable stub at PA 0x00044000 (mapped at VA 0x40000000)
(setq *asm-pc* #x00044000)
(emit-li32 3 #x4000E4EC)
(emit (ppc-blr))

;; Populate SDR1=0x00100000 Hashed Page Table entries
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *vsid4* #x000104)
(defparameter *pte-pri*  (install-pte *htab* *vsid5* #x50000000 0 #x00040000 2)) ; RW primary
(defparameter *pte-sec*  (install-pte *htab* *vsid5* #x50001000 1 #x00041000 2)) ; RW secondary
(defparameter *pte-ro*   (install-pte *htab* *vsid5* #x50002000 0 #x00042000 3)) ; RO primary
(defparameter *pte-code* (install-pte *htab* *vsid4* #x40000000 0 #x00044000 2)) ; exec primary

;; Assemble guest entry at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 12 #x80005000)          ; r12 = result buffer VA 0x80005000

;; 1. Custom DBAT3: VA 0xD0000000 -> PA 0x00020000 (128 KiB, Vs=1, Vp=0, PP=2)
;;    Overrides default Wii DBAT5 (0xD0000000 -> 0x10000000) for first 128 KiB.
(emit-li32 4 #xD0000002)
(emit (ppc-mtspr 542 4))           ; DBAT3U
(emit-li32 4 #x00020002)
(emit (ppc-mtspr 543 4))           ; DBAT3L
;; Write via DBAT3 VA 0xD0000100, read back via DBAT0 VA 0x80020100
(emit-li32 4 #xD0000100)
(emit-li32 5 #xD8A73A11)
(emit (ppc-stw 5 0 4))
(emit-li32 6 #x80020100)
(emit (ppc-lwz 7 0 6))
(emit (ppc-stw 7 #x00 12))         ; dbat3_alias_val = D8A73A11
;; Write via DBAT0 VA 0x80020104, read back via DBAT3 VA 0xD0000104
(emit-li32 5 #x8002BEEF)
(emit (ppc-stw 5 4 6))
(emit (ppc-lwz 7 4 4))
(emit (ppc-stw 7 #x04 12))         ; dbat3_rev_val = 8002BEEF

;; 2. Segment registers (mtsr/mfsr) + SDR1 Hashed Page Table
(emit-li32 4 #x00100000)
(emit (ppc-mtspr 25 4))            ; SDR1 = 0x00100000 (HTABMASK = 0)
(emit-li32 4 *vsid5*)
(emit (ppc-mtsr 5 4))              ; SR5: T=0, Ks=0, Kp=0, N=0, VSID=0x000105
(emit (ppc-mfsr 5 5))
(emit (ppc-stw 5 #x08 12))         ; sr5_readback = 00000105
(emit-li32 4 *vsid4*)
(emit (ppc-mtsr 4 4))              ; SR4: T=0, Ks=0, Kp=0, N=0, VSID=0x000104

;; Primary hash load (sets R=1, leaves C=0)
(emit-li32 4 #x50000000)
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x0C 12))         ; pte_pri_val = 1111AAAA

;; Secondary hash store + load (sets R=1, C=1)
(emit-li32 4 #x50001000)
(emit-li32 5 #x2222BBBB)
(emit (ppc-stw 5 0 4))
(emit (ppc-lwz 6 0 4))
(emit (ppc-stw 6 #x10 12))         ; pte_sec_val = 2222BBBB

;; RO page (PP=3, key=0): load succeeds, store faults DSI 0x300 (DSISR=0x0A000000)
(emit-li32 4 #x50002000)
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x14 12))         ; pte_ro_read = 3333CCCC
(emit-li32 5 #xBAD00001)
(emit (ppc-stw 5 0 4))             ; DSI fault 1: protect + store

;; Unmapped page load & store -> DSI 0x300 (DSISR=0x40000000, 0x42000000)
(emit-li32 4 #x50003000)
(emit (ppc-lwz 5 0 4))             ; DSI fault 2: not found load
(emit (ppc-stw 5 4 4))             ; DSI fault 3: not found store

;; tlbie + tlbsync + remap 0x50000000 PTE to PA 0x00043000
(emit-li32 4 #x50000000)
(emit (ppc-tlbie 4))
(emit (ppc-tlbsync))
(emit-li32 6 (logior #x80000000 *pte-pri*)) ; update PTE.w1 via DBAT0
(emit-li32 7 #x00043002)
(emit (ppc-stw 7 4 6))
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x18 12))         ; pte_remap_val = 4444DDDD

;; 3. IBAT3 executable mapping: VA 0x60000000 -> PA 0x00060000 (128 KiB aligned)
(emit-li32 4 #x60000002)
(emit (ppc-mtspr 534 4))           ; IBAT3U
(emit-li32 4 #x00060002)
(emit (ppc-mtspr 535 4))           ; IBAT3L
(emit-li32 4 #x60000000)
(emit (ppc-mtspr 8 4))             ; LR = 0x60000000
(emit (ppc-blrl))
(emit (ppc-stw 3 #x1C 12))         ; ibat3_ret = 1B47300D

;; Executable page via SR4 + PTE: VA 0x40000000 -> PA 0x00044000 (sets R=1)
(emit-li32 4 #x40000000)
(emit (ppc-mtspr 8 4))             ; LR = 0x40000000
(emit (ppc-blrl))
(emit (ppc-stw 3 #x20 12))         ; ipte_ret = 4000E4EC

;; Unmapped instruction fetch -> ISI 0x400 (SRR1 = 0x40002032), resume at 0x80010200
(emit-li32 15 #x80010200)
(emit-li32 4 #x40001000)
(emit (ppc-mtspr 9 4))             ; CTR = 0x40001000
(emit (ppc-bctr))

;; Resume target 1 at VA 0x80010200 (PA 0x00010200)
;; Set SR4.N = 1 (no-execute bit 28 = #x10000000) and jump to 0x40000000 -> ISI 0x400 (SRR1 = 0x10002032)
(setq *asm-pc* #x00010200)
(emit-li32 4 (logior #x10000000 *vsid4*))
(emit (ppc-mtsr 4 4))
(emit-li32 15 #x80010280)
(emit-li32 4 #x40000000)
(emit (ppc-mtspr 9 4))             ; CTR = 0x40000000
(emit (ppc-bctr))

;; Resume target 2 at VA 0x80010280 (PA 0x00010280): store done marker and spin
(setq *asm-pc* #x00010280)
(emit-li32 14 #xB214D00E)
(emit (ppc-stw 14 #xF0 12))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 500)
                   (/= (gc-read32 #x000050F0) #xB214D00E))
        do (setq *now* (+ *now* 12))
           (run-events)
           (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "dbat3: fwd=~A rev=~A~%"
          (hex (gc-read32 #x00005000) 8)
          (hex (gc-read32 #x00005004) 8))
  (format t "sr5: ~A~%" (hex (gc-read32 #x00005008) 8))
  (format t "pte-pri: val=~A remap=~A w1=~A~%"
          (hex (gc-read32 #x0000500C) 8)
          (hex (gc-read32 #x00005018) 8)
          (hex (gc-read32 (+ *pte-pri* 4)) 8))
  (format t "pte-sec: val=~A w1=~A~%"
          (hex (gc-read32 #x00005010) 8)
          (hex (gc-read32 (+ *pte-sec* 4)) 8))
  (format t "pte-ro: read=~A w1=~A~%"
          (hex (gc-read32 #x00005014) 8)
          (hex (gc-read32 (+ *pte-ro* 4)) 8))
  (format t "dsi: cnt=~D~%" (gc-read32 #x00005024))
  (format t "dsi0: dar=~A dsisr=~A srr1=~A~%"
          (hex (gc-read32 #x00005030) 8)
          (hex (gc-read32 #x00005034) 8)
          (hex (gc-read32 #x00005038) 8))
  (format t "dsi1: dar=~A dsisr=~A srr1=~A~%"
          (hex (gc-read32 #x00005040) 8)
          (hex (gc-read32 #x00005044) 8)
          (hex (gc-read32 #x00005048) 8))
  (format t "dsi2: dar=~A dsisr=~A srr1=~A~%"
          (hex (gc-read32 #x00005050) 8)
          (hex (gc-read32 #x00005054) 8)
          (hex (gc-read32 #x00005058) 8))
  (format t "exec: ibat3=~A ipte=~A w1=~A~%"
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 (+ *pte-code* 4)) 8))
  (format t "isi: cnt=~D~%" (gc-read32 #x00005070))
  (format t "isi0: srr0=~A srr1=~A~%"
          (hex (gc-read32 #x00005080) 8)
          (hex (gc-read32 #x00005084) 8))
  (format t "isi1: srr0=~A srr1=~A~%"
          (hex (gc-read32 #x00005088) 8)
          (hex (gc-read32 #x0000508C) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x000050F0) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch214: done~%"))
