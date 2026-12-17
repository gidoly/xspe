;; The GA10F's 3D engine (AMPERE_B, 0xC797) with its macro unit, the Turing one (src/dev/gpu/nvgpu/macro-mme2.lisp on
;; src/isa/nvmme), on hand-built pushbuffers: the upload of the code and the starts (0x45 to 0x48), the calls (0xE00 +
;; 2 n, increase-once), and what a macro reaches through the engine. The words come from tests/isa/nvmme/mme2_asm.lisp;
;; mme2_sem checks the unit itself against Mesa's simulator. Each result is worked out by hand from the rules in the
;; header of macro-mme2.lisp: Mesa's mme_tu104_state_sim for the data RAM, MME_DMA_READ, MME_DMA_SYNC and the
;; barrier of MME_DMA_READ_FIFOED (its hardware test dma_read_fifoed, [MESAMME]), and the HYPOTHESIS lines.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(defconstant +data+ #x9000)               ; 1000, 1001, ... for the DMA reads
(maxwell-reset)
(gmmu-map 0 +guest+ #x10000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun wl (ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
(defconstant +ch+ 21)
(defun run ()
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))
(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))
(defun regs (&rest ms) (mapcar (lambda (m) (mx-r3d +ch+ m)) ms))
(defun clear () (dotimes (i 4) (setf (mx-r3d +ch+ (+ #xD00 i)) 0)))

(dotimes (i 64) (gput (+ +data+ (* 4 i)) (+ 1000 i)))
;; the 3D class on subchannel 0, as the Switch 2's driver binds it ([SCARLETNX] docs/platforms/nx/ounce.md)
(w (h 1 0 0 1) #xC797)
(run)

;; macro K's words at code word 0x40 K, its start in slot K: the pointer, the words as a non-increasing batch, then
;; the start
(defun upload (k insns)
  (let ((ws (isa.nvmme::assemble insns)))
    (w (h 1 0 #x45 1) (* #x40 k) (h 3 0 #x46 (length ws)))
    (wl ws)
    (w (h 1 0 #x47 1) k (h 1 0 #x48 1) (* #x40 k))
    (run)))
(defun call (k &rest params)
  (clear)
  (if params
      (progn (w (h 5 0 (+ #xE00 (* 2 k)) (length params))) (wl params))
      (w (h 4 0 (+ #xE00 (* 2 k)) 0)))
  (run))

(defmacro with-asm (&body body)
  `(flet ((ins (&rest a) (apply #'isa.nvmme::ins a))
          (mov (&rest a) (apply #'isa.nvmme::mov a))
          (mov2 (&rest a) (apply #'isa.nvmme::mov2 a))
          (snd (&rest a) (apply #'isa.nvmme::snd a))
          (snd2 (&rest a) (apply #'isa.nvmme::snd2 a))
          (nop () (isa.nvmme::nop)))
     ,@body))

(with-asm
  ;; 0: Mesa's multi_param (mme2_sem's first case): the sends set the scratch registers 0xD0C, 0xD23, 0xD00, 0xD01
  (upload 0 (list (ins :d0 'r0 :a0 'load1 :d1 'r1 :a1 'load0 :i0 #x1D0C :m0 'imm0 :e0 'load0 :i1 #x1D23 :m1 'imm1
                       :e1 'load1)
                  (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
  ;; 1: SET_MME_DATA_RAM_ADDRESS 4, MME_DMA_READ of 2 words, DREAD 4 and 5; MME_DMA_SYNC 0xAB, DREAD 4; STATE of
  ;; 0x156
  (upload 1 (list (mov2 'r0 'imm 4 'r1 'imm 2) (snd #x156 'r0) (snd #x157 'r1)
                  (ins :op0 'dread :d0 'r3 :a0 'imm :i0 4 :op1 'dread :d1 'r4 :a1 'imm :i1 5)
                  (mov 'r2 'imm #xAB) (snd #x15C 'r2)
                  (ins :op0 'dread :d0 'r5 :a0 'imm :i0 4 :op1 'state :d1 'r6 :a1 'imm :i1 #x156)
                  (snd2 #xD00 'r3 #xD01 'r4) (snd2 #xD02 'r5 #xD03 'r6 1) (nop)))
  ;; 2: Mesa's dma_read_fifoed: MME_DMA_READ_FIFOED 2, the barrier, then two loads
  (upload 2 (list (mov 'r0 'imm 2) (snd #x158 'r0)
                  (mov2 'r0 'imm #x1000 'r1 'imm 1) (ins :op0 'extended :a0 'r0 :b0 'r1)
                  (mov2 'r2 'load0 0 'r3 'load1 0) (snd2 #xD00 'r2 #xD01 'r3 1) (nop)))
  ;; 3: method 0xFFF, increment 1: two sends of 0x11, to 0xFFF and to 0x1000
  (upload 3 (list (ins :i0 #x1FFF :i1 #x11 :m0 'imm0 :e0 'imm1 :e1 'imm1 :end 1) (nop)))
  ;; 4: two loads
  (upload 4 (list (mov2 'r0 'load0 0 'r1 'load1 0) (snd2 #xD00 'r0 #xD01 'r1 1) (nop))))

;; the memory address of the DMA reads, from the pushbuffer: A (bits 16:0 the high word), B
(w (h 1 0 #x154 2) 0 +data+)
(run)

(call 0 2581 3048)
(check "multi-param" (regs #xD0C #xD23 #xD00 #xD01) '(2581 3048 3048 2581))
(check "calls" *mx-macros* 1)
;; 1000 and 1001 to words 4 and 5; the sync's 0xAB over word 4; SET_MME_DATA_RAM_ADDRESS is 4
(call 1)
(check "dma-read" (regs #xD00 #xD01 #xD02 #xD03) '(1000 1001 #xAB 4))
(check "dram" (list (mx-mme2-dram +ch+ 4) (mx-mme2-dram +ch+ 5) (mx-mme2-dram +ch+ 6)) '(#xAB 1001 0))
;; the parameter 7 is not read: the loads take the FIFO's two words, and none past them
(call 2 7)
(check "fifoed" (list (regs #xD00 #xD01) isa.nvmme:*mme2-past-params*) '((1000 1001) 0))
;; 0xFFF only set (no call starts inside a call); 0x1000 dropped and counted
(let ((skipped *mx-skipped*))
  (call 3)
  (check "past-0xFFF" (list (mx-r3d +ch+ #xFFF) (- *mx-skipped* skipped)) '(#x11 1)))
;; HYPOTHESIS: one parameter past the call's last reads 0, counted
(call 4 5)
(check "past-param" (list (regs #xD00 #xD01) isa.nvmme:*mme2-past-params*) '((5 0) 1))
(check "calls" *mx-macros* 5)
;; a channel opens with a data RAM of 0
(maxwell-reset)
(check "reset" (list (mx-mme2-dram +ch+ 4) (mx-mme2-dram +ch+ 5) isa.nvmme:*mme2-past-params*) '(0 0 0))
(gmmu-map 0 +guest+ #x10000 0)

;; GA10F 0x45/0x48 instruction-group addressing, :compute (0xC7C0) MME2 dispatch, TSG sharing, and syncpoint shims:
;; upload two 2-instruction macros packed consecutively at instruction indices 0x100 and 0x102 (without * 3 scaling,
;; macro 6 at 0x102 would overwrite words 2..5 of macro 5 at 0x100)
(with-asm
  (let ((ws5 (isa.nvmme::assemble (list (mov2 'r0 'load0 0 'r1 'load1 0) (snd2 #xD00 'r0 #xD01 'r1 1) (nop))))
        (ws6 (isa.nvmme::assemble (list (mov2 'r0 'load0 0 'r1 'load1 0) (snd2 #xD02 'r0 #xD03 'r1 1) (nop)))))
    ;; Note: 3 instructions each (end=1 on 2nd + trailing nop), so stride is 3 instructions
    (w (h 1 0 0 1) #xC797 (h 1 1 0 1) #xC7C0)
    (w (h 1 0 #x45 1) #x100 (h 3 0 #x46 (length ws5)))
    (wl ws5)
    (w (h 1 0 #x47 1) 5 (h 1 0 #x48 1) #x100)
    (w (h 1 0 #x45 1) #x103 (h 3 0 #x46 (length ws6)))
    (wl ws6)
    (w (h 1 0 #x47 1) 6 (h 1 0 #x48 1) #x103)
    ;; call macro 5 on :3d and macro 6 on :compute
    (w (h 5 0 (+ #xE00 (* 2 5)) 2) #x11 #x22)
    (w (h 5 1 (+ #xE00 (* 2 6)) 2) #x33 #x44)
    (run)))
(check "ga10f-packed-3d-compute"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-rcomp +ch+ #xD02) (mx-rcomp +ch+ #xD03))
       '(#x11 #x22 #x33 #x44))

;; second channel sharing TSG MME tables executes macro 6 on :compute without re-uploading, and syncpoint shims
(defconstant +ch2+ 22)
(maxwell-channel-share +ch2+ +ch+)
(maxwell-syncpt-set-gva +ch2+ #x8000000000)
(let ((ws (list (h 1 1 0 1) #xC7C0
                (h 5 1 (+ #xE00 (* 2 6)) 2) #x55 #x66
                (h 1 1 #x6C0 4) #x80 #x00000000 1 #x1000F010
                (h 1 0 4 4) 0 +done+ (+ *runs* 1) (logior 2 (ash 1 24))))
      (va *opb*))
  (setq *runs* (+ *runs* 1))
  (loop for x in ws for i from 0 do (gput (+ va (* 4 i)) x))
  (setq *opb* (+ *opb* (* 4 (length ws))))
  (maxwell-submit-begin +ch2+ 1 0 +no-syncpt+ 0)
  (maxwell-submit-entry (logior va (ash (length ws) 42)))
  (maxwell-run 0))
(check "tsg-share-syncpt-shim"
       (list (mx-rcomp +ch2+ #xD02) (mx-rcomp +ch2+ #xD03) (maxwell-syncpt-read +ch2+)
             (mx-read32 (+ #x1000000 (* 4 +ch2+))) *mx-unmapped*)
       '(#x55 #x66 1 1 0))

;; AMPERE_B (0xC797) retains 0x982 SET_BINDLESS_TEXTURE even though clc797.h omits 0x2608
(let ((unrun *mx-unrun*))
  (w (h 1 0 #x982 1) #x15)
  (run)
  (check "ga10f-bindless-texture"
         (list (reg-3d +ch+ set-bindless-texture)
               (mxf :3d set-bindless-texture constant-buffer-slot-select (reg-3d +ch+ set-bindless-texture))
               (- *mx-unrun* unrun))
         '(#x15 #x15 0)))

;; :compute (0xC7C0) uploads macros directly via 0x45..0x48 and calls them via 0xE00 + 2n
(with-asm
  (let ((ws7 (isa.nvmme::assemble (list (mov2 'r0 'load0 0 'r1 'load1 0) (snd2 #xD04 'r0 #xD05 'r1 1) (nop)))))
    (w (h 1 1 0 1) #xC7C0)
    (w (h 1 1 #x45 1) #x120 (h 3 1 #x46 (length ws7)))
    (wl ws7)
    (w (h 1 1 #x47 1) 7 (h 1 1 #x48 1) #x120)
    (w (h 5 1 (+ #xE00 (* 2 7)) 2) #x77 #x88)
    (run)))
(check "compute-upload-0x45" (list (mx-rcomp +ch+ #xD04) (mx-rcomp +ch+ #xD05)) '(#x77 #x88))

;; GA10F CLEAR_REPORT_VALUE (0x54C) and REPORT_SEMAPHORE_EXECUTE (0x5A) on :3d and :compute
(let ((unrun0 *mx-unrun*)
      (unc0 *mx-reports-uncounted*))
  (dotimes (i 12) (gput (+ #xA000 (* 4 i)) #xEEEEEEEE))
  (gput #xA014 #x10)
  (w (h 1 0 #x54C 1) 1)
  ;; :3d two-word 64-bit release: payload 0x12345678:0xCAFEBABE, structure-size = 2 (two-words), payload-size64 = 1
  (w (h 1 0 #x56 5) #xCAFEBABE #x12345678 #xA000 0 (logior (ash 2 13) (ash 1 27)))
  ;; :3d report-only ZPASS_PIXEL_CNT64 (report 21 = 0x15): uncounted, writes nothing
  (w (h 1 0 #x56 5) #x4444 0 #xA010 0 (logior 2 (ash 21 7) (ash 1 13)))
  ;; :3d one-word release with red-add reduction: 0x10 + 0x25 = 0x35
  (w (h 1 0 #x56 5) #x25 0 #xA014 0 (logior (ash 1 13) (ash 1 20)))
  ;; :compute two-word 64-bit release: payload 0xBEEF0002:0xDEAD0001, structure-size = 2 (bits 4:3), payload-size64 = 1 (bit 12)
  (w (h 1 1 #x56 5) #xDEAD0001 #xBEEF0002 #xA020 0 (logior (ash 2 3) (ash 1 12)))
  (run)
  (check "ga10f-clear-and-report-exec"
         (list (reg-3d +ch+ clear-report-value)
               (- *mx-unrun* unrun0)
               (mx-read32 #xA000) (mx-read32 #xA004) (mx-read32 #xA008)
               (mx-read32 #xA010) (- *mx-reports-uncounted* unc0)
               (mx-read32 #xA014)
               (mx-read32 #xA020) (mx-read32 #xA024) (mx-read32 #xA028))
         '(1 0 #xCAFEBABE #x12345678 #xEEEEEEEE #xEEEEEEEE 1 #x35 #xDEAD0001 #xBEEF0002 #xEEEEEEEE)))
