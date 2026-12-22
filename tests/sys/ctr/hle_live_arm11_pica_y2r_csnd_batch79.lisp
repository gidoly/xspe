;;;; hle_live_arm11_pica_y2r_csnd_batch79.lisp - Live ARM11 Guest Machine Code Driving
;;;; PICA200 Command List Draw (gsp::Gpu ProcessCommandList + DisplayTransfer + SetBufferSwap),
;;;; y2r:u YUV->RGB Conversion & csnd:SND Audio Playback (Batch 79).
;;;;
;;;; Exercises live ARM11 machine code via (ctr-start) + (cpu-run) using real ARMv6 SVC
;;;; instructions (#x0A, #x17, #x1F, #x20, #x23, #x24, #x2D, #x32, #x03) and TLS IPC command
;;;; buffers (MRC p15, 0, Rd, c13, c0, 3):
;;;;   1. srv: (ConnectToPort -> RegisterClient -> GetServiceHandle for gsp::Gpu, y2r:u, csnd:SND).
;;;;   2. gsp::Gpu: AcquireRight, RegisterInterruptRelayQueue, MapMemoryBlock, SetLcdForceBlack(0),
;;;;      GX SetMemoryFill (clear 16x16 RGBA8 + D24S8 VRAM) + ProcessCommandList (live PICA200 VSH +
;;;;      TEV + DRAW_ARRAYS triangle draw) + DisplayTransfer (tiled VRAM -> linear FCRAM, flip=1),
;;;;      TriggerCmdReqQueue, WaitSynchronization1(hGspEv), verify PSC0(0)/P3D(5)/PPF(4) IRQs &
;;;;      rendered pixels in VRAM/FCRAM, SetBufferSwap + GetFrameBufferInfo.
;;;;   3. y2r:u: DriverInitialize, GetTransferEndEvent, SetInputFormat(YUV422_INDIV_8),
;;;;      SetOutputFormat(RGBA8), SetRotation(0), SetBlockAlignment(0), SetInputLineWidth(8),
;;;;      SetInputLines(8), SetStandardCoefficient(BT.601), SetAlpha(#xFF), SetSendingY/U/V,
;;;;      SetReceiving, StartConversion, IsBusyConversion=1, WaitSynchronization1(hY2rEv) (live
;;;;      delayed tick completion), IsBusyConversion=0, verify RGBA8 pixels in FCRAM, DriverFinalize.
;;;;   4. csnd:SND: Initialize + MapMemoryBlock CSND shmem, AcquireSoundChannels, FlushDataCache,
;;;;      enqueue PCM16 channel 8 play (#x000E) + UpdateState (#x0300) in CSND shmem,
;;;;      ExecuteCommands, verify finished + active channel state, SleepThread(12ms) to render live
;;;;      CSND audio frames into *cs-frame* / *out-frames*, ReleaseSoundChannels, Shutdown.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b79-pc* *b79-fail* *b79-cmd-size*))
(defparameter *b79-pc* 0)
(defparameter *b79-fail* 0)
(defparameter *b79-cmd-size* 0)

(defconstant +b79-code-base+    #x00100000)
(defconstant +b79-state+        #x08000000)
(defconstant +b79-res-base+     #x08000100)
(defconstant +b79-str-srv+      #x08000400)
(defconstant +b79-stacks-base+  #x0801C000)

(defconstant +b79-gsp-shm+      #x10000000)
(defconstant +b79-csnd-shm+     #x10004000)

(defconstant +b79-fb-pa+        #x18000000)
(defconstant +b79-fb-va+        #x1F000000)
(defconstant +b79-zb-pa+        #x18010000)
(defconstant +b79-zb-va+        #x1F010000)

(defconstant +b79-dt-out-va+    #x30000000)
(defconstant +b79-dt-out-pa+    #x20000000)
(defconstant +b79-y2r-y+        #x30004000)
(defconstant +b79-y2r-u+        #x30004100)
(defconstant +b79-y2r-v+        #x30004200)
(defconstant +b79-y2r-out+      #x30004400)
(defconstant +b79-cmd-va+       #x30006000)
(defconstant +b79-vbuf-va+      #x30010000)
(defconstant +b79-vbuf-pa+      #x20010000)
(defconstant +b79-csnd-pcm-va+  #x30012000)
(defconstant +b79-csnd-pcm-pa+  #x20012000)

;;; ---- State Offsets (relative to R10 = +b79-state+) ---------------------------------------------
;;   +0x04: hSrv       +0x08: hGsp       +0x0C: hY2r       +0x10: hCsnd
;;   +0x14: hGspEv     +0x18: hGspShm    +0x1C: hY2rEv     +0x20: hCsndMtx
;;   +0x24: hCsndShm

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b79-org (addr)
  (declare (type u32 addr))
  (setq *b79-pc* addr)
  nil)

(defun b79-emit (w)
  (declare (type u32 w))
  (wr32 *b79-pc* w)
  (setq *b79-pc* (+ *b79-pc* 4))
  nil)

(defun b79-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b79-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b79-mvn-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b79-emit (logior #xE3E00000 (ash rd 12) (logand imm8 #xFF))))

(defun b79-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b79-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b79-mov32 (rd val)
  (declare (type u32 rd val))
  (b79-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b79-orr-imm rd rd b1 12))
    (unless (= b2 0) (b79-orr-imm rd rd b2 8))
    (unless (= b3 0) (b79-orr-imm rd rd b3 4)))
  nil)

(defun b79-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b79-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b79-str (rd rn off)
  (declare (type u32 rd rn off))
  (b79-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b79-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b79-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b79-svc (n)
  (declare (type u32 n))
  (b79-emit (logior #xEF000000 (logand n #xFF))))

(defun b79-save-res (slot reg)
  "Store REG into results[SLOT] at +b79-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b79-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b79-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b79-mov32 0 val)
  (b79-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b79-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b79-ldr 0 10 state-off)
  (b79-svc #x32)
  nil)

(defun b79-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b79-cb-wr 0 #x00050100)
  (b79-cb-wr 1 w0)
  (b79-cb-wr 2 w1)
  (b79-cb-wr 3 len)
  (b79-cb-wr 4 0)
  (b79-send-sync #x04)
  (b79-ldr 1 12 #x84)
  (b79-save-res res-rc-slot 1)
  (b79-ldr 1 12 #x8C)
  (b79-str 1 10 dst-off)
  (b79-save-res res-h-slot 1)
  nil)

(defun b79-y2r-cmd1 (hdr val res-slot)
  "Send 1-word y2r:u IPC command and save reply rc."
  (declare (type u32 hdr val res-slot))
  (b79-cb-wr 0 hdr)
  (b79-cb-wr 1 val)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res res-slot 1)
  nil)

(defun b79-y2r-stream (cmd addr size unit gap res-slot)
  "Send y2r:u SetSending*/SetReceiving command and save reply rc."
  (declare (type u32 cmd addr size unit gap res-slot))
  (b79-cb-wr 0 (logior (ash cmd 16) #x0102))
  (b79-cb-wr 1 addr)
  (b79-cb-wr 2 size)
  (b79-cb-wr 3 unit)
  (b79-cb-wr 4 gap)
  (b79-cb-wr 5 0)
  (b79-cb-wr 6 #xFFFF8001)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res res-slot 1)
  nil)

(defun b79-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b79-ldr 0 10 state-off)
  (b79-svc #x23)
  nil)

;;; ---- PICA200 Command List & Data Buffer Setup (in Guest FCRAM) ---------------------------------

(defun b79-f32 (x) (f32-bits (float x 1.0)))
(defun b79-f24 (x) (isa.pica:pica-f32->f24 (b79-f32 x)))

(defun b79-pair (ea val reg mask extra group)
  (declare (type u32 ea val reg mask extra group))
  (wr32 ea val)
  (wr32 (+ ea 4) (logior (ldb (byte 16 0) reg)
                         (ash (ldb (byte 4 0) mask) 16)
                         (ash (ldb (byte 8 0) extra) 20)
                         (ash (ldb (byte 1 0) group) 31)))
  (+ ea 8))

(defun b79-reg (ea reg val)
  (declare (type u32 ea reg val))
  (b79-pair ea val reg #xF 0 0))

(defun b79-unif-f32 (ea idx x y z w)
  (declare (type u32 ea idx))
  (setq ea (b79-reg ea #x2C0 (logior (ldb (byte 7 0) idx) #x80000000)))
  (setq ea (b79-pair ea (b79-f32 w) #x2C1 #xF 3 0))
  (wr32 ea (b79-f32 z))
  (wr32 (+ ea 4) (b79-f32 y))
  (wr32 (+ ea 8) (b79-f32 x))
  (wr32 (+ ea 12) 0)
  (+ ea 16))

(defun b79-write-vertex (idx x y z w r g b a)
  (declare (type u32 idx))
  (let ((ea (+ +b79-vbuf-va+ (* idx 32))))
    (declare (type u32 ea))
    (wr32 ea (b79-f32 x)) (wr32 (+ ea 4) (b79-f32 y))
    (wr32 (+ ea 8) (b79-f32 z)) (wr32 (+ ea 12) (b79-f32 w))
    (wr32 (+ ea 16) (b79-f32 r)) (wr32 (+ ea 20) (b79-f32 g))
    (wr32 (+ ea 24) (b79-f32 b)) (wr32 (+ ea 28) (b79-f32 a)))
  nil)

(defun b79-populate-pica-cmdlist ()
  "Populate vertex buffer and PICA200 16x16 VSH + TEV + DRAW_ARRAYS command list in FCRAM."
  ;; Lower-left red triangle (-1,-1,-0.5,1), (1,-1,-0.5,1), (-1,1,-0.5,1)
  (b79-write-vertex 0 -1 -1 -0.5 1 1 0 0 1)
  (b79-write-vertex 1  1 -1 -0.5 1 1 0 0 1)
  (b79-write-vertex 2 -1  1 -0.5 1 1 0 0 1)
  (let ((p +b79-cmd-va+))
    (declare (type u32 p))
    ;; Framebuffer 16x16: RGBA8 at #x18000000, D24S8 at #x18010000
    (setq p (b79-reg p #x11E (logior 16 (ash 15 12))))
    (setq p (b79-reg p #x117 0))
    (setq p (b79-reg p #x11D (floor +b79-fb-pa+ 8)))
    (setq p (b79-reg p #x116 3))
    (setq p (b79-reg p #x11C (floor +b79-zb-pa+ 8)))
    (setq p (b79-reg p #x113 15))
    (setq p (b79-reg p #x115 3))
    ;; Viewport (0,0), half=(8,8), depth range=-1, near=0, depthmap=1, lighting off, cull off
    (setq p (b79-reg p #x041 (b79-f24 8)))
    (setq p (b79-reg p #x043 (b79-f24 8)))
    (setq p (b79-reg p #x068 0))
    (setq p (b79-reg p #x04D (b79-f24 -1)))
    (setq p (b79-reg p #x04E (b79-f24 0)))
    (setq p (b79-reg p #x06D 1))
    (setq p (b79-reg p #x1C6 1))
    (setq p (b79-reg p #x040 0))
    ;; Upload VSH program:
    ;;   0: MUL r0, c0, v0  (#x22020000)
    ;;   1: ADD o0, c1, r0  (#x00021800)
    ;;   2: MUL o1, c2, v1  (#x20222080)
    ;;   3: END             (#x88000000)
    (setq p (b79-reg p #x2CB 0))
    (setq p (b79-pair p #x22020000 #x2CC #xF 3 0))
    (wr32 p #x00021800) (wr32 (+ p 4) #x20222080) (wr32 (+ p 8) #x88000000) (wr32 (+ p 12) 0)
    (setq p (+ p 16))
    ;; Opdesc 0: xyzw mask + xyzw swizzles for src1/src2/src3
    (setq p (b79-reg p #x2D5 0))
    (setq p (b79-reg p #x2D6 #x0D86C36F))
    ;; VSH entrypoint=0, num_attr=1 (2 inputs), attr_map_low=#x10, outmap mask=3 (o0,o1)
    (setq p (b79-reg p #x2BA #x7FFF0000))
    (setq p (b79-reg p #x2B9 1))
    (setq p (b79-reg p #x2BB #x00000010))
    (setq p (b79-reg p #x2BD 3))
    (setq p (b79-reg p #x04F 2))
    (setq p (b79-reg p #x050 #x03020100))
    (setq p (b79-reg p #x051 #x0B0A0908))
    ;; Uniforms: c0=(1,1,1,1), c1=(0,0,0,0), c2=(1,1,1,1)
    (setq p (b79-unif-f32 p 0 1 1 1 1))
    (setq p (b79-unif-f32 p 1 0 0 0 0))
    (setq p (b79-unif-f32 p 2 1 1 1 1))
    ;; Vertex attribute loader 0: attr 0 = 4xf32, attr 1 = 4xf32, stride = 32, count = 2
    (setq p (b79-reg p #x200 (floor +b79-vbuf-pa+ 8)))
    (setq p (b79-reg p #x201 #x000000FF))
    (setq p (b79-reg p #x202 #x10000000))
    (setq p (b79-reg p #x203 0))
    (setq p (b79-reg p #x204 #x00000010))
    (setq p (b79-reg p #x205 #x20200000))
    ;; TEV stage 0 = REPLACE(primary), stages 1-5 = REPLACE(previous)
    (dolist (at '(#x0C0 #x0C8 #x0D0 #x0D8 #x0F0 #x0F8))
      (setq p (b79-reg p at (if (= at #x0C0) #x00000000 #x000F000F)))
      (setq p (b79-reg p (+ at 1) 0))
      (setq p (b79-reg p (+ at 2) 0))
      (setq p (b79-reg p (+ at 3) 0))
      (setq p (b79-reg p (+ at 4) 0)))
    ;; Depth write on, color write #xF, logic op COPY
    (setq p (b79-reg p #x100 0))
    (setq p (b79-reg p #x102 3))
    (setq p (b79-reg p #x104 0))
    (setq p (b79-reg p #x105 0))
    (setq p (b79-reg p #x107 (logior (ash #xF 8) (ash 1 12))))
    ;; Draw 3 vertices from offset 0 (DRAW_ARRAYS) + P3D IRQ (GPUREG_FINALIZE #x010)
    (setq p (b79-reg p #x25E 0))
    (setq p (b79-reg p #x228 3))
    (setq p (b79-reg p #x22A 0))
    (setq p (b79-reg p #x22E 1))
    (setq p (b79-reg p #x010 #x12345678))
    (setq *b79-cmd-size* (- p +b79-cmd-va+)))
  nil)

;;; ---- Main ARM11 Guest Program ------------------------------------------------------------------

(defun b79-build-main ()
  (b79-org +b79-code-base+)
  ;; R10 = +b79-state+, R12 = TLS base (via CP15 TPIDRURO)
  (b79-mov32 10 +b79-state+)
  (b79-mrc-tls 12)

  ;; === Part 1: srv: ConnectToPort -> RegisterClient -> GetServiceHandle ===
  (b79-mov32 1 +b79-str-srv+)
  (b79-svc #x2D)                        ; ConnectToPort("srv:")
  (b79-save-res 0 0)                    ; +ok+
  (b79-str 1 10 #x04)                   ; hSrv
  (b79-save-res 1 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b79-cb-wr 0 #x00010002)
  (b79-cb-wr 1 #x20)
  (b79-cb-wr 2 0)
  (b79-send-sync #x04)
  (b79-save-res 2 0)                    ; SVC rc = +ok+
  (b79-ldr 1 12 #x84)
  (b79-save-res 3 1)                    ; IPC rc = +ok+
  ;; Acquire handles to gsp::Gpu, y2r:u, csnd:SND
  (b79-get-service #x3A707367 #x7570473A 8 #x08 4 5)   ; "gsp::Gpu"
  (b79-get-service #x3A723279 #x00000075 5 #x0C 6 7)   ; "y2r:u"
  (b79-get-service #x646E7363 #x444E533A 8 #x10 8 9)   ; "csnd:SND"

  ;; === Part 2: gsp::Gpu PICA200 Draw + DisplayTransfer + SetBufferSwap ===
  ;; AcquireRight (#x00160042, flags=0, PID desc #x20, 0)
  (b79-cb-wr 0 #x00160042)
  (b79-cb-wr 1 0)
  (b79-cb-wr 2 #x20)
  (b79-cb-wr 3 0)
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 10 1)                   ; +ok+
  ;; CreateEvent(reset_type=0 one-shot) -> hGspEv
  (b79-mov-imm 1 0)
  (b79-svc #x17)
  (b79-save-res 11 0)                   ; +ok+
  (b79-str 1 10 #x14)                   ; hGspEv
  ;; RegisterInterruptRelayQueue (#x00130042, flags=1, CopyHandle desc=0, hGspEv)
  (b79-cb-wr 0 #x00130042)
  (b79-cb-wr 1 1)
  (b79-cb-wr 2 0)
  (b79-ldr 0 10 #x14)
  (b79-str 0 12 #x8C)
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 12 1)                   ; +gsp-first-init+ (#x2A07)
  (b79-ldr 1 12 #x88)
  (b79-save-res 13 1)                   ; thread = 0
  (b79-ldr 1 12 #x90)
  (b79-str 1 10 #x18)                   ; hGspShm
  (b79-save-res 14 1)
  ;; MapMemoryBlock(hGspShm, +b79-gsp-shm+, my=3 RW, other=DONTCARE)
  (b79-ldr 0 10 #x18)
  (b79-mov32 1 +b79-gsp-shm+)
  (b79-mov-imm 2 3)
  (b79-mov32 3 #x10000000)
  (b79-svc #x1F)
  (b79-save-res 15 0)                   ; +ok+
  ;; SetLcdForceBlack (#x000B0040, on=0)
  (b79-cb-wr 0 #x000B0040)
  (b79-cb-wr 1 0)
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 16 1)                   ; +ok+
  ;; Enqueue 3 GX commands in mapped GSP shared memory (R5 = +b79-gsp-shm+ + #x800):
  (b79-mov32 5 (+ +b79-gsp-shm+ #x800))
  ;;   Cmd 0 (+0x20): SetMemoryFill (id=2) clear RGBA8 color buffer (0) + D24S8 depth (#x00FFFFFF)
  (b79-mov-imm 0 2)
  (b79-str 0 5 #x20)
  (b79-mov32 0 +b79-fb-va+)
  (b79-str 0 5 #x24)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x28)
  (b79-mov32 0 (+ +b79-fb-va+ #x400))
  (b79-str 0 5 #x2C)
  (b79-mov32 0 +b79-zb-va+)
  (b79-str 0 5 #x30)
  (b79-mov32 0 #x00FFFFFF)
  (b79-str 0 5 #x34)
  (b79-mov32 0 (+ +b79-zb-va+ #x400))
  (b79-str 0 5 #x38)
  (b79-mov32 0 #x02010201)
  (b79-str 0 5 #x3C)
  ;;   Cmd 1 (+0x40): ProcessCommandList (id=1) -> PICA200 VSH + TEV + DRAW_ARRAYS
  (b79-mov-imm 0 1)
  (b79-str 0 5 #x40)
  (b79-mov32 0 +b79-cmd-va+)
  (b79-str 0 5 #x44)
  (b79-mov32 0 *b79-cmd-size*)
  (b79-str 0 5 #x48)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x4C)
  (b79-str 0 5 #x50)
  (b79-str 0 5 #x54)
  (b79-str 0 5 #x58)
  (b79-str 0 5 #x5C)
  ;;   Cmd 2 (+0x60): DisplayTransfer (id=3) tiled 16x16 RGBA8 VRAM -> linear 16x16 RGBA8 FCRAM (flip=1)
  (b79-mov-imm 0 3)
  (b79-str 0 5 #x60)
  (b79-mov32 0 +b79-fb-va+)
  (b79-str 0 5 #x64)
  (b79-mov32 0 +b79-dt-out-va+)
  (b79-str 0 5 #x68)
  (b79-mov32 0 #x00100010)              ; insize = 16x16
  (b79-str 0 5 #x6C)
  (b79-str 0 5 #x70)                    ; outsize = 16x16
  (b79-mov-imm 0 1)                     ; flags = flip(1), RGBA8->RGBA8, tiled->linear
  (b79-str 0 5 #x74)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x78)
  (b79-str 0 5 #x7C)
  ;; Commit GX queue header: index=0, pending=3
  (b79-mov32 0 #x00000300)
  (b79-str 0 5 0)
  ;; TriggerCmdReqQueue (#x000C0000)
  (b79-cb-wr 0 #x000C0000)
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 17 1)                   ; +ok+
  ;; WaitSynchronization1(hGspEv, infinite)
  (b79-ldr 0 10 #x14)
  (b79-mvn-imm 2 0)
  (b79-mvn-imm 3 0)
  (b79-svc #x24)
  (b79-save-res 18 0)                   ; +ok+
  ;; Inspect GSP interrupt queue at +b79-gsp-shm+ (R6): PSC0(0), P3D(5), PPF(4)
  (b79-mov32 6 +b79-gsp-shm+)
  (b79-ldr 0 6 0)
  (b79-save-res 19 0)                   ; #x00000300 (index=0, count=3)
  (b79-ldr 0 6 #x0C)
  (b79-save-res 20 0)                   ; #x00040500 (PSC0=0, P3D=5, PPF=4)
  ;; Clear interrupt queue
  (b79-mov-imm 0 0)
  (b79-str 0 6 0)
  (b79-str 0 6 #x0C)
  ;; Read DisplayTransfer linear RGBA8 pixels directly from ARM11 (+b79-dt-out-va+)
  (b79-mov32 4 +b79-dt-out-va+)
  (b79-ldr 0 4 0)                       ; (0,0) -> #xFF0000FF
  (b79-save-res 21 0)
  (b79-ldr 0 4 #x88)                    ; (2,2) -> #xFF0000FF
  (b79-save-res 22 0)
  (b79-ldr 0 4 #x3C)                    ; (15,0) -> 0
  (b79-save-res 23 0)
  (b79-ldr 0 4 #x3FC)                   ; (15,15) -> 0
  (b79-save-res 24 0)
  ;; SetBufferSwap (#x00050200, screen=0, FrameBufferInfo: left/right=+b79-dt-out-va+, stride=64, fmt=0)
  (b79-cb-wr 0 #x00050200)
  (b79-cb-wr 1 0)                       ; screen = 0 (top)
  (b79-cb-wr 2 0)                       ; active = 0
  (b79-cb-wr 3 +b79-dt-out-va+)         ; left
  (b79-cb-wr 4 +b79-dt-out-va+)         ; right
  (b79-cb-wr 5 64)                      ; stride = 16 * 4
  (b79-cb-wr 6 0)                       ; format = 0 (RGBA8)
  (b79-cb-wr 7 0)                       ; shown = 0
  (b79-cb-wr 8 0)                       ; unused = 0
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 25 1)                   ; +ok+
  ;; GetFrameBufferInfo (#x001F0080, thread=0, screen=0) -> verify latched left & stride
  (b79-cb-wr 0 #x001F0080)
  (b79-cb-wr 1 0)
  (b79-cb-wr 2 0)
  (b79-send-sync #x08)
  (b79-ldr 1 12 #x84)
  (b79-save-res 26 1)                   ; +ok+
  (b79-ldr 1 12 #x8C)
  (b79-save-res 27 1)                   ; left = +b79-dt-out-va+
  (b79-ldr 1 12 #x94)
  (b79-save-res 28 1)                   ; stride = 64

  ;; === Part 3: y2r:u Live YUV422 Planar -> RGBA8 Conversion ===
  ;; DriverInitialize (#x002B0000)
  (b79-cb-wr 0 #x002B0000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res 30 1)                   ; +ok+
  ;; GetTransferEndEvent (#x000F0000) -> hY2rEv at TLS+#x8C
  (b79-cb-wr 0 #x000F0000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res 31 1)                   ; +ok+
  (b79-ldr 1 12 #x8C)
  (b79-str 1 10 #x1C)                   ; hY2rEv
  (b79-save-res 32 1)
  ;; Configure 8x8 YUV422_INDIV_8 -> Linear RGBA8, BT.601, alpha=#xFF
  (b79-y2r-cmd1 #x00010040 0 33)        ; SetInputFormat(0 = YUV422_INDIV_8)
  (b79-y2r-cmd1 #x00030040 0 34)        ; SetOutputFormat(0 = RGBA8)
  (b79-y2r-cmd1 #x00050040 0 35)        ; SetRotation(0 = NONE)
  (b79-y2r-cmd1 #x00070040 0 36)        ; SetBlockAlignment(0 = LINE)
  (b79-y2r-cmd1 #x001A0040 8 37)        ; SetInputLineWidth(8)
  (b79-y2r-cmd1 #x001C0040 8 38)        ; SetInputLines(8)
  (b79-y2r-cmd1 #x00200040 0 39)        ; SetStandardCoefficient(0 = BT.601)
  (b79-y2r-cmd1 #x00220040 #xFF 40)     ; SetAlpha(#xFF)
  ;; SetSendingY/U/V & SetReceiving
  (b79-y2r-stream #x10 +b79-y2r-y+ 64 64 0 41)
  (b79-y2r-stream #x11 +b79-y2r-u+ 32 32 0 42)
  (b79-y2r-stream #x12 +b79-y2r-v+ 32 32 0 43)
  (b79-y2r-stream #x18 +b79-y2r-out+ 256 256 0 44)
  ;; StartConversion (#x00260000)
  (b79-cb-wr 0 #x00260000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res 45 1)                   ; +ok+
  ;; IsBusyConversion (#x00280000) -> 1
  (b79-cb-wr 0 #x00280000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x88)
  (b79-save-res 46 1)                   ; busy = 1
  ;; WaitSynchronization1(hY2rEv, infinite) -> blocks until +y2r-delay-ticks+ fires y2r-due
  (b79-ldr 0 10 #x1C)
  (b79-mvn-imm 2 0)
  (b79-mvn-imm 3 0)
  (b79-svc #x24)
  (b79-save-res 47 0)                   ; +ok+
  ;; IsBusyConversion (#x00280000) -> 0
  (b79-cb-wr 0 #x00280000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x88)
  (b79-save-res 48 1)                   ; busy = 0
  ;; Read converted RGBA8 pixels directly from ARM11 (+b79-y2r-out+)
  (b79-mov32 4 +b79-y2r-out+)
  (b79-ldr 0 4 0)                       ; pixel 0: #xFD0200FF
  (b79-save-res 49 0)
  (b79-ldr 0 4 8)                       ; pixel 2: #xFFFFFFFF
  (b79-save-res 50 0)
  (b79-ldr 0 4 16)                      ; pixel 4: #x808180FF
  (b79-save-res 51 0)
  ;; DriverFinalize (#x002C0000)
  (b79-cb-wr 0 #x002C0000)
  (b79-send-sync #x0C)
  (b79-ldr 1 12 #x84)
  (b79-save-res 52 1)                   ; +ok+

  ;; === Part 4: csnd:SND Audio Playback ===
  ;; Initialize (#x00010140, size=#x1000, master=#x100, chstate=#x120, capstate=#x300, direct=#x380)
  (b79-cb-wr 0 #x00010140)
  (b79-cb-wr 1 #x1000)
  (b79-cb-wr 2 #x100)
  (b79-cb-wr 3 #x120)
  (b79-cb-wr 4 #x300)
  (b79-cb-wr 5 #x380)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 55 1)                   ; +ok+
  (b79-ldr 1 12 #x8C)
  (b79-str 1 10 #x20)                   ; hCsndMtx
  (b79-save-res 56 1)
  (b79-ldr 1 12 #x90)
  (b79-str 1 10 #x24)                   ; hCsndShm
  (b79-save-res 57 1)
  ;; MapMemoryBlock(hCsndShm, +b79-csnd-shm+, my=3 RW, other=DONTCARE)
  (b79-ldr 0 10 #x24)
  (b79-mov32 1 +b79-csnd-shm+)
  (b79-mov-imm 2 3)
  (b79-mov32 3 #x10000000)
  (b79-svc #x1F)
  (b79-save-res 58 0)                   ; +ok+
  ;; AcquireSoundChannels (#x00050000) -> #xFFFFFF00 (channels 8..31)
  (b79-cb-wr 0 #x00050000)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 59 1)                   ; +ok+
  (b79-ldr 1 12 #x88)
  (b79-save-res 60 1)                   ; #xFFFFFF00
  ;; FlushDataCache (#x00090082, addr=+b79-csnd-pcm-va+, size=640, desc=0, proc=#xFFFF8001)
  (b79-cb-wr 0 #x00090082)
  (b79-cb-wr 1 +b79-csnd-pcm-va+)
  (b79-cb-wr 2 640)
  (b79-cb-wr 3 0)
  (b79-cb-wr 4 #xFFFF8001)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 61 1)                   ; +ok+
  ;; Populate 2-command CSND command list in mapped CSND shmem (R5 = +b79-csnd-shm+):
  (b79-mov32 5 +b79-csnd-shm+)
  ;;   Cmd 0 (+0x00): id=#x000E (configure + play channel 8 PCM16), next=#x0020
  (b79-mov32 0 #x000E0020)
  (b79-str 0 5 #x00)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x04)                    ; finished = 0
  (b79-mov32 0 #x08005408)              ; ch=8, loop=1(normal), fmt=1(PCM16), play=1, period=#x0800
  (b79-str 0 5 #x08)
  (b79-mov32 0 #x80008000)              ; L=#x8000, R=#x8000 (unity)
  (b79-str 0 5 #x0C)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x10)                    ; capture vol = 0
  (b79-mov32 0 +b79-csnd-pcm-pa+)       ; start PA
  (b79-str 0 5 #x14)
  (b79-str 0 5 #x18)                    ; loop PA
  (b79-mov32 0 640)                     ; size = 640 bytes (320 PCM16 samples)
  (b79-str 0 5 #x1C)
  ;;   Cmd 1 (+0x20): id=#x0300 (UpdateState), next=#xFFFF
  (b79-mov32 0 #x0300FFFF)
  (b79-str 0 5 #x20)
  (b79-mov-imm 0 0)
  (b79-str 0 5 #x24)
  ;; ExecuteCommands (#x00030040, offset=0)
  (b79-cb-wr 0 #x00030040)
  (b79-cb-wr 1 0)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 62 1)                   ; +ok+
  ;; Verify finished byte at [+b79-csnd-shm+ + 4] and channel 8 active at [+b79-csnd-shm+ + #x120]
  (b79-ldr 0 5 #x04)
  (b79-save-res 63 0)                   ; 1
  (b79-ldr 0 5 #x120)
  (b79-save-res 64 0)                   ; 1 (channel 8 active)
  ;; SleepThread(12_000_000 ns) via SVC #x0A so 2 CSND audio frames render & mix out
  (b79-mov32 0 12000000)
  (b79-mov-imm 1 0)
  (b79-svc #x0A)
  (b79-save-res 65 0)                   ; +ok+
  ;; ReleaseSoundChannels (#x00060000)
  (b79-cb-wr 0 #x00060000)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 66 1)                   ; +ok+
  ;; Shutdown (#x00020000)
  (b79-cb-wr 0 #x00020000)
  (b79-send-sync #x10)
  (b79-ldr 1 12 #x84)
  (b79-save-res 67 1)                   ; +ok+

  ;; === Part 5: Clean Unmap, Handle Teardown & ExitProcess ===
  (b79-ldr 0 10 #x18)
  (b79-mov32 1 +b79-gsp-shm+)
  (b79-svc #x20)                        ; UnmapMemoryBlock(hGspShm)
  (b79-save-res 68 0)                   ; +ok+
  (b79-ldr 0 10 #x24)
  (b79-mov32 1 +b79-csnd-shm+)
  (b79-svc #x20)                        ; UnmapMemoryBlock(hCsndShm)
  (b79-save-res 69 0)                   ; +ok+
  (b79-close-state-handle #x24)
  (b79-close-state-handle #x20)
  (b79-close-state-handle #x1C)
  (b79-close-state-handle #x18)
  (b79-close-state-handle #x14)
  (b79-close-state-handle #x10)
  (b79-close-state-handle #x0C)
  (b79-close-state-handle #x08)
  (b79-close-state-handle #x04)
  (b79-svc #x03)                        ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b79-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b79-fail* (+ *b79-fail* 1)))
  nil)

(defun b79-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b79-fail* (+ *b79-fail* 1)))
  nil)

(defun b79-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b79-res-base+ (* slot 4))))

(defun b79-vram-color (x y)
  (declare (type u32 x y))
  (rd32 (+ +b79-fb-va+ (isa.pica:pica-tile8-offset x (- 15 y) 16 4))))

(defun b79-vram-depth (x y)
  (declare (type u32 x y))
  (rd32 (+ +b79-zb-va+ (isa.pica:pica-tile8-offset x (- 15 y) 16 4))))

(defun b79-lit-pixels ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (y 16)
      (dotimes (x 16)
        (unless (= (b79-vram-color x y) 0) (setq n (+ n 1)))))
    n))

(defun run-hle-live-arm11-pica-y2r-csnd-batch79 ()
  (setq *b79-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (ctr-gpu-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, stacks, TLS, shared page, VRAM, and linear FCRAM (leave shmem VAs free)
  (ctr-map +b79-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b79-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b79-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b79-fb-va+ #x20000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b79-dt-out-va+ #x20000 +ms-continuous+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b79-state+ #x4000)
  (host-mem-zero +b79-dt-out-va+ #x800)
  ;; Populate "srv:\0"
  (wr32 +b79-str-srv+ #x3A767273)
  (wr8 (+ +b79-str-srv+ 4) 0)
  ;; Populate PICA200 vertex buffer & command list in FCRAM
  (b79-populate-pica-cmdlist)
  ;; Populate 8x8 planar YUV422 input buffers in FCRAM
  (dotimes (i 64) (wr8 (+ +b79-y2r-y+ i) 128))
  (dotimes (i 32) (wr8 (+ +b79-y2r-u+ i) 128) (wr8 (+ +b79-y2r-v+ i) 128))
  (wr8 (+ +b79-y2r-y+ 0) 76) (wr8 (+ +b79-y2r-y+ 1) 76)
  (wr8 (+ +b79-y2r-u+ 0) 84) (wr8 (+ +b79-y2r-v+ 0) 255)
  (wr8 (+ +b79-y2r-y+ 2) 255) (wr8 (+ +b79-y2r-y+ 3) 255)
  ;; Populate 320 PCM16 samples (+1234) in FCRAM for CSND channel 8
  (dotimes (k 320)
    (wr16 (+ +b79-csnd-pcm-va+ (* 2 k)) 1234))
  ;; Emit live ARM11 program & start CPU
  (b79-build-main)
  (ctr-start +b79-code-base+ #x0801F000)
  ;; Run live ARM11 + VBlank frame loop (max 5 frames)
  (let ((rc +cpu-go+) (frames 0))
    (declare (type u32 rc frames))
    (loop while (and (= *cpu-stopped* 0) (< frames 5))
          do (setq rc (cpu-run *next-vblank*))
             (when (= rc +cpu-go+)
               (setq frames (+ frames 1)
                     *vblanks* (+ *vblanks* 1)
                     *next-vblank* (+ *next-vblank* +frame-ticks+))
               (hle-vblank)
               (ctr-gpu-vblank)))
    ;; Execution health
    (b79-check 1 rc +cpu-stop+)
    (b79-check 2 *cpu-faulted* 0)
    (b79-check 3 (wrap 32 *exit-code*) 0)
    ;; Part 1: srv:
    (b79-check 10 (b79-res 0) +ok+)
    (b79-check-nz 11 (b79-res 1))
    (b79-check 12 (b79-res 2) +ok+)
    (b79-check 13 (b79-res 3) +ok+)
    (b79-check 14 (b79-res 4) +ok+)
    (b79-check-nz 15 (b79-res 5))
    (b79-check 16 (b79-res 6) +ok+)
    (b79-check-nz 17 (b79-res 7))
    (b79-check 18 (b79-res 8) +ok+)
    (b79-check-nz 19 (b79-res 9))
    ;; Part 2: gsp::Gpu PICA200 Draw + DisplayTransfer + SetBufferSwap
    (b79-check 25 (b79-res 10) +ok+)
    (b79-check 26 (b79-res 11) +ok+)
    (b79-check 27 (b79-res 12) +gsp-first-init+)
    (b79-check 28 (b79-res 13) 0)
    (b79-check-nz 29 (b79-res 14))
    (b79-check 30 (b79-res 15) +ok+)
    (b79-check 31 (b79-res 16) +ok+)
    (b79-check 32 (b79-res 17) +ok+)
    (b79-check 33 (b79-res 18) +ok+)
    (b79-check 34 (b79-res 19) #x00000300)
    (b79-check 35 (b79-res 20) #x00040500)
    (b79-check 36 (b79-res 21) #xFF0000FF)
    (b79-check 37 (b79-res 22) #xFF0000FF)
    (b79-check 38 (b79-res 23) 0)
    (b79-check 39 (b79-res 24) 0)
    (b79-check 40 (b79-res 25) +ok+)
    (b79-check 41 (b79-res 26) +ok+)
    (b79-check 42 (b79-res 27) +b79-dt-out-va+)
    (b79-check 43 (b79-res 28) 64)
    (b79-check 44 (b79-lit-pixels) 120)
    (b79-check 45 (b79-vram-color 0 0) #xFF0000FF)
    (b79-check 46 (b79-vram-color 2 2) #xFF0000FF)
    (b79-check 47 (b79-vram-depth 2 2) #x007FFFFF)
    (b79-check 48 *gsp-gx* 3)
    (b79-check 49 sys.ctr::*gx-fills* 2)
    (b79-check 50 sys.ctr::*gx-lists* 1)
    (b79-check 51 sys.ctr::*gx-transfers* 1)
    (b79-check 52 sys.ctr::*lcd-sets* 1)
    (b79-check 53 (aref sys.ctr::*lcd* 0) +b79-dt-out-pa+)
    ;; Part 3: y2r:u
    (b79-check 60 (b79-res 30) +ok+)
    (b79-check 61 (b79-res 31) +ok+)
    (b79-check-nz 62 (b79-res 32))
    (b79-check 63 (b79-res 33) +ok+)
    (b79-check 64 (b79-res 34) +ok+)
    (b79-check 65 (b79-res 35) +ok+)
    (b79-check 66 (b79-res 36) +ok+)
    (b79-check 67 (b79-res 37) +ok+)
    (b79-check 68 (b79-res 38) +ok+)
    (b79-check 69 (b79-res 39) +ok+)
    (b79-check 70 (b79-res 40) +ok+)
    (b79-check 71 (b79-res 41) +ok+)
    (b79-check 72 (b79-res 42) +ok+)
    (b79-check 73 (b79-res 43) +ok+)
    (b79-check 74 (b79-res 44) +ok+)
    (b79-check 75 (b79-res 45) +ok+)
    (b79-check 76 (b79-res 46) 1)
    (b79-check 77 (b79-res 47) +ok+)
    (b79-check 78 (b79-res 48) 0)
    (b79-check 79 (b79-res 49) #xFD0200FF)
    (b79-check 80 (b79-res 50) #xFFFFFFFF)
    (b79-check 81 (b79-res 51) #x808180FF)
    (b79-check 82 (b79-res 52) +ok+)
    (b79-check 83 *y2r-conversions* 1)
    ;; Part 4: csnd:SND
    (b79-check 90 (b79-res 55) +ok+)
    (b79-check-nz 91 (b79-res 56))
    (b79-check-nz 92 (b79-res 57))
    (b79-check 93 (b79-res 58) +ok+)
    (b79-check 94 (b79-res 59) +ok+)
    (b79-check 95 (b79-res 60) #xFFFFFF00)
    (b79-check 96 (b79-res 61) +ok+)
    (b79-check 97 (b79-res 62) +ok+)
    (b79-check 98 (b79-res 63) 1)
    (b79-check 99 (b79-res 64) 1)
    (b79-check 100 (b79-res 65) +ok+)
    (b79-check 101 (b79-res 66) +ok+)
    (b79-check 102 (b79-res 67) +ok+)
    (b79-check 103 (aref *cs-frame* 10) 1234)
    (b79-check 104 (aref *cs-frame* 11) 1234)
    (b79-check-nz 105 (if (>= *out-frames* 1) 1 0))
    ;; Part 5: Unmap & Zero-Unknown Health
    (b79-check 110 (b79-res 68) +ok+)
    (b79-check 111 (b79-res 69) +ok+)
    (b79-check 120 *srv-standins* 0)
    (b79-check 121 *svc-unknown* 0)
    (b79-check 122 *ipc-unknown-count* 0)
    (b79-check 123 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_pica_y2r_csnd_batch79: " (udec *b79-fail*) " failures")
  (if (= *b79-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-pica-y2r-csnd-batch79) 0)
  (error "ctr_hle_live_arm11_pica_y2r_csnd_batch79 failed"))
