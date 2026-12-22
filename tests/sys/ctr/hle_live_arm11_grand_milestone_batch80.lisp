;;;; hle_live_arm11_grand_milestone_batch80.lisp - Grand Milestone Batch 80: Unified Live ARM11
;;;; Multi-Thread Commercial-Game Milestone (Kernel Sync + User IPC/SHM + Core Services/VBlank/HID +
;;;; PICA200 Draw/DisplayTransfer/SetBufferSwap + Y2R + DSP/CSND Audio).
;;;;
;;;; Runs a single unified live ARM11 guest (main thread + worker/server thread via CreateThread)
;;;; via (ctr-start) + (cpu-run) + VBlank frame loop exercising all 4 commercial-game pillars:
;;;;   Pillar 1 (Kernel Multi-Thread Sync & User IPC):
;;;;     CreateMutex/ReleaseMutex, CreateSemaphore/ReleaseSemaphore, CreateEvent/SignalEvent,
;;;;     CreateMemoryBlock/MapMemoryBlock/UnmapMemoryBlock cross-thread alias coherence,
;;;;     CreatePort/ConnectToPort/AcceptSession/ReplyAndReceive/SendSyncRequest with PID +
;;;;     CopyHandle + StaticBuffer translation, and +r-session-closed+ teardown.
;;;;   Pillar 2 (Core OS Services & Live VBlank/HID):
;;;;     srv: (RegisterClient + GetServiceHandle x7), APT:U (GetLockHandle/Initialize/Enable/
;;;;     ReceiveParameter/InquireNotification), hid:USER (GetIPCHandles + MapMemoryBlock RO +
;;;;     live VBlank host button injection observed by ARM11), fs:USER (Initialize +
;;;;     OpenFileDirectly Mii NCCH RomFS + GetSize + Read + Close).
;;;;   Pillar 3 (PICA200 Graphics + Y2R):
;;;;     gsp::Gpu (AcquireRight, RegisterInterruptRelayQueue, MapMemoryBlock, SetLcdForceBlack,
;;;;     GX SetMemoryFill + ProcessCommandList VSH/TEV/DRAW_ARRAYS triangle + DisplayTransfer
;;;;     tiled->linear + TriggerCmdReqQueue + PSC0/P3D/PPF IRQs + SetBufferSwap +
;;;;     GetFrameBufferInfo) + y2r:u (8x8 YUV422_INDIV_8 -> RGBA8, WaitSynchronization1 on
;;;;     transfer end event, pixel verification).
;;;;   Pillar 4 (Audio + Zero-Unknown Health):
;;;;     dsp::DSP (LoadComponent, RegisterInterruptEvents, GetSemaphoreEventHandle, UnloadComponent)
;;;;     + csnd:SND (Initialize, MapMemoryBlock, AcquireSoundChannels, FlushDataCache, PCM16 ch8
;;;;     play + UpdateState, ExecuteCommands, SleepThread audio frame tick, ReleaseSoundChannels,
;;;;     Shutdown). Clean unmap, handle teardown, ExitProcess, and zero unknown/fault/standin checks.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b80-pc* *b80-fail* *b80-cmd-size*))
(defparameter *b80-pc* 0)
(defparameter *b80-fail* 0)
(defparameter *b80-cmd-size* 0)

(defconstant +b80-code-base+    #x00100000)
(defconstant +b80-fn-worker+    #x00104000)

(defconstant +b80-state+        #x08000000)
(defconstant +b80-res-base+     #x08000100)
(defconstant +b80-str-srv+      #x08000400)
(defconstant +b80-str-port+     #x08000420)
(defconstant +b80-apt-recv+     #x08000440)
(defconstant +b80-fs-arpath+    #x08000480)
(defconstant +b80-fs-fpath+     #x080004A0)
(defconstant +b80-fs-buf+       #x08000500)
(defconstant +b80-dsp-buf+      #x08000600)
(defconstant +b80-harr+         #x08000900)
(defconstant +b80-sbuf-send+    #x08000940)
(defconstant +b80-sbuf-recv+    #x08000980)
(defconstant +b80-trace+        #x08001000)

(defconstant +b80-shm-src+      #x08004000)
(defconstant +b80-shm-alias+    #x10040000)
(defconstant +b80-stacks-base+  #x0801C000)

(defconstant +b80-gsp-shm+      #x10000000)
(defconstant +b80-hid-shm+      #x10010000)
(defconstant +b80-csnd-shm+     #x10020000)

(defconstant +b80-fb-pa+        #x18000000)
(defconstant +b80-fb-va+        #x1F000000)
(defconstant +b80-zb-pa+        #x18010000)
(defconstant +b80-zb-va+        #x1F010000)

(defconstant +b80-dt-out-va+    #x30000000)
(defconstant +b80-dt-out-pa+    #x20000000)
(defconstant +b80-y2r-y+        #x30004000)
(defconstant +b80-y2r-u+        #x30004100)
(defconstant +b80-y2r-v+        #x30004200)
(defconstant +b80-y2r-out+      #x30004400)
(defconstant +b80-cmd-va+       #x30006000)
(defconstant +b80-vbuf-va+      #x30010000)
(defconstant +b80-vbuf-pa+      #x20010000)
(defconstant +b80-csnd-pcm-va+  #x30012000)
(defconstant +b80-csnd-pcm-pa+  #x20012000)

;;; ---- State Offsets (relative to R10 = +b80-state+) ---------------------------------------------
;;   +0x00: trace_count +0x04: hServerPort +0x08: hClientPort +0x0C: hClientSess
;;   +0x10: hMtx        +0x14: hSem        +0x18: hEvCopy     +0x1C: hShmBlk
;;   +0x20: hThrWorker  +0x24: hSrv        +0x28: hApt        +0x2C: hGsp
;;   +0x30: hHid        +0x34: hFs         +0x38: hDsp        +0x3C: hY2r
;;   +0x40: hCsnd       +0x44: hAptLock    +0x48: hAptNotif   +0x4C: hAptParam
;;   +0x50: hHidShm     +0x54: hHidPad1    +0x58: hHidPad2    +0x5C: hHidAccel
;;   +0x60: hHidGyro    +0x64: hHidDbg     +0x68: hFile       +0x6C: hGspEv
;;   +0x70: hGspShm     +0x74: hY2rEv      +0x78: hDspEv      +0x7C: hDspSem
;;   +0x80: hCsndMtx    +0x84: hCsndShm

;;; ---- ARM11 (ARMv6) Machine-Code Emitter Helpers ------------------------------------------------

(defun b80-org (addr)
  (declare (type u32 addr))
  (setq *b80-pc* addr)
  nil)

(defun b80-emit (w)
  (declare (type u32 w))
  (wr32 *b80-pc* w)
  (setq *b80-pc* (+ *b80-pc* 4))
  nil)

(defun b80-mov-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b80-emit (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF))))

(defun b80-mvn-imm (rd imm8)
  (declare (type u32 rd imm8))
  (b80-emit (logior #xE3E00000 (ash rd 12) (logand imm8 #xFF))))

(defun b80-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (b80-emit (logior #xE1A00000 (ash rd 12) (logand rm #xF))))

(defun b80-orr-imm (rd rn imm8 rot4)
  (declare (type u32 rd rn imm8 rot4))
  (b80-emit (logior #xE3800000 (ash rn 16) (ash rd 12) (ash (logand rot4 #xF) 8) (logand imm8 #xFF))))

(defun b80-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (b80-emit (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF))))

(defun b80-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (b80-emit (logior #xE0800000 (ash rn 16) (ash rd 12) (logand rm #xF))))

(defun b80-mov32 (rd val)
  (declare (type u32 rd val))
  (b80-mov-imm rd (logand val #xFF))
  (let ((b1 (logand (ash val -8) #xFF))
        (b2 (logand (ash val -16) #xFF))
        (b3 (logand (ash val -24) #xFF)))
    (declare (type u32 b1 b2 b3))
    (unless (= b1 0) (b80-orr-imm rd rd b1 12))
    (unless (= b2 0) (b80-orr-imm rd rd b2 8))
    (unless (= b3 0) (b80-orr-imm rd rd b3 4)))
  nil)

(defun b80-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (b80-emit (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b80-str (rd rn off)
  (declare (type u32 rd rn off))
  (b80-emit (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF))))

(defun b80-str-reg-lsl2 (rd rn rm)
  "STR Rd, [Rn, Rm, LSL #2]"
  (declare (type u32 rd rn rm))
  (b80-emit (logior #xE7800100 (ash rn 16) (ash rd 12) (logand rm #xF))))

(defun b80-mrc-tls (rd)
  "MRC p15, 0, Rd, c13, c0, 3 (read TPIDRURO = TLS base)"
  (declare (type u32 rd))
  (b80-emit (logior #xEE1D0F70 (ash rd 12))))

(defun b80-svc (n)
  (declare (type u32 n))
  (b80-emit (logior #xEF000000 (logand n #xFF))))

(defun b80-prologue ()
  "Load R10 = +b80-state+, R11 = +b80-trace+, R12 = TLS base."
  (b80-mov32 10 +b80-state+)
  (b80-mov32 11 +b80-trace+)
  (b80-mrc-tls 12)
  nil)

(defun b80-trace (tag)
  "Append TAG to trace[] using R10=state, R11=trace; clobbers R8, R9."
  (declare (type u32 tag))
  (b80-ldr 8 10 0)
  (b80-mov-imm 9 tag)
  (b80-str-reg-lsl2 9 11 8)
  (b80-add-imm 8 8 1)
  (b80-str 8 10 0)
  nil)

(defun b80-save-res (slot reg)
  "Store REG into results[SLOT] at +b80-res-base+ + SLOT*4."
  (declare (type u32 slot reg))
  (b80-str reg 10 (+ #x100 (* slot 4)))
  nil)

(defun b80-cb-wr (word val)
  "Write immediate VAL into TLS command buffer word WORD (R12 = TLS base); clobbers R0."
  (declare (type u32 word val))
  (b80-mov32 0 val)
  (b80-str 0 12 (+ #x80 (* word 4)))
  nil)

(defun b80-send-sync (state-off)
  "SendSyncRequest on handle at [R10 + state-off]."
  (declare (type u32 state-off))
  (b80-ldr 0 10 state-off)
  (b80-svc #x32)
  nil)

(defun b80-get-service (w0 w1 len dst-off res-rc-slot res-h-slot)
  "Call srv:GetServiceHandle(w0, w1, len, 0), save reply rc & moved session handle."
  (declare (type u32 w0 w1 len dst-off res-rc-slot res-h-slot))
  (b80-cb-wr 0 #x00050100)
  (b80-cb-wr 1 w0)
  (b80-cb-wr 2 w1)
  (b80-cb-wr 3 len)
  (b80-cb-wr 4 0)
  (b80-send-sync #x24)
  (b80-ldr 1 12 #x84)
  (b80-save-res res-rc-slot 1)
  (b80-ldr 1 12 #x8C)
  (b80-str 1 10 dst-off)
  (b80-save-res res-h-slot 1)
  nil)

(defun b80-y2r-cmd1 (hdr val res-slot)
  "Send 1-word y2r:u IPC command and save reply rc."
  (declare (type u32 hdr val res-slot))
  (b80-cb-wr 0 hdr)
  (b80-cb-wr 1 val)
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84)
  (b80-save-res res-slot 1)
  nil)

(defun b80-y2r-stream (cmd addr size unit gap res-slot)
  "Send y2r:u SetSending*/SetReceiving command and save reply rc."
  (declare (type u32 cmd addr size unit gap res-slot))
  (b80-cb-wr 0 (logior (ash cmd 16) #x0102))
  (b80-cb-wr 1 addr)
  (b80-cb-wr 2 size)
  (b80-cb-wr 3 unit)
  (b80-cb-wr 4 gap)
  (b80-cb-wr 5 0)
  (b80-cb-wr 6 #xFFFF8001)
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84)
  (b80-save-res res-slot 1)
  nil)

(defun b80-close-state-handle (state-off)
  "CloseHandle([R10 + state-off])."
  (declare (type u32 state-off))
  (b80-ldr 0 10 state-off)
  (b80-svc #x23)
  nil)

;;; ---- PICA200 Command List & Data Buffer Setup (in Guest FCRAM) ---------------------------------

(defun b80-f32 (x) (f32-bits (float x 1.0)))
(defun b80-f24 (x) (isa.pica:pica-f32->f24 (b80-f32 x)))

(defun b80-pair (ea val reg mask extra group)
  (declare (type u32 ea val reg mask extra group))
  (wr32 ea val)
  (wr32 (+ ea 4) (logior (ldb (byte 16 0) reg)
                         (ash (ldb (byte 4 0) mask) 16)
                         (ash (ldb (byte 8 0) extra) 20)
                         (ash (ldb (byte 1 0) group) 31)))
  (+ ea 8))

(defun b80-reg (ea reg val)
  (declare (type u32 ea reg val))
  (b80-pair ea val reg #xF 0 0))

(defun b80-unif-f32 (ea idx x y z w)
  (declare (type u32 ea idx))
  (setq ea (b80-reg ea #x2C0 (logior (ldb (byte 7 0) idx) #x80000000)))
  (setq ea (b80-pair ea (b80-f32 w) #x2C1 #xF 3 0))
  (wr32 ea (b80-f32 z))
  (wr32 (+ ea 4) (b80-f32 y))
  (wr32 (+ ea 8) (b80-f32 x))
  (wr32 (+ ea 12) 0)
  (+ ea 16))

(defun b80-write-vertex (idx x y z w r g b a)
  (declare (type u32 idx))
  (let ((ea (+ +b80-vbuf-va+ (* idx 32))))
    (declare (type u32 ea))
    (wr32 ea (b80-f32 x)) (wr32 (+ ea 4) (b80-f32 y))
    (wr32 (+ ea 8) (b80-f32 z)) (wr32 (+ ea 12) (b80-f32 w))
    (wr32 (+ ea 16) (b80-f32 r)) (wr32 (+ ea 20) (b80-f32 g))
    (wr32 (+ ea 24) (b80-f32 b)) (wr32 (+ ea 28) (b80-f32 a)))
  nil)

(defun b80-populate-pica-cmdlist ()
  "Populate vertex buffer and PICA200 16x16 VSH + TEV + DRAW_ARRAYS command list in FCRAM."
  ;; Lower-left red triangle (-1,-1,-0.5,1), (1,-1,-0.5,1), (-1,1,-0.5,1)
  (b80-write-vertex 0 -1 -1 -0.5 1 1 0 0 1)
  (b80-write-vertex 1  1 -1 -0.5 1 1 0 0 1)
  (b80-write-vertex 2 -1  1 -0.5 1 1 0 0 1)
  (let ((p +b80-cmd-va+))
    (declare (type u32 p))
    ;; Framebuffer 16x16: RGBA8 at #x18000000, D24S8 at #x18010000
    (setq p (b80-reg p #x11E (logior 16 (ash 15 12))))
    (setq p (b80-reg p #x117 0))
    (setq p (b80-reg p #x11D (floor +b80-fb-pa+ 8)))
    (setq p (b80-reg p #x116 3))
    (setq p (b80-reg p #x11C (floor +b80-zb-pa+ 8)))
    (setq p (b80-reg p #x113 15))
    (setq p (b80-reg p #x115 3))
    ;; Viewport (0,0), half=(8,8), depth range=-1, near=0, depthmap=1, lighting off, cull off
    (setq p (b80-reg p #x041 (b80-f24 8)))
    (setq p (b80-reg p #x043 (b80-f24 8)))
    (setq p (b80-reg p #x068 0))
    (setq p (b80-reg p #x04D (b80-f24 -1)))
    (setq p (b80-reg p #x04E (b80-f24 0)))
    (setq p (b80-reg p #x06D 1))
    (setq p (b80-reg p #x1C6 1))
    (setq p (b80-reg p #x040 0))
    ;; Upload VSH program: MUL r0,c0,v0; ADD o0,c1,r0; MUL o1,c2,v1; END
    (setq p (b80-reg p #x2CB 0))
    (setq p (b80-pair p #x22020000 #x2CC #xF 3 0))
    (wr32 p #x00021800) (wr32 (+ p 4) #x20222080) (wr32 (+ p 8) #x88000000) (wr32 (+ p 12) 0)
    (setq p (+ p 16))
    ;; Opdesc 0: xyzw mask + xyzw swizzles
    (setq p (b80-reg p #x2D5 0))
    (setq p (b80-reg p #x2D6 #x0D86C36F))
    ;; VSH entrypoint=0, num_attr=1 (2 inputs), attr_map_low=#x10, outmap mask=3 (o0,o1)
    (setq p (b80-reg p #x2BA #x7FFF0000))
    (setq p (b80-reg p #x2B9 1))
    (setq p (b80-reg p #x2BB #x00000010))
    (setq p (b80-reg p #x2BD 3))
    (setq p (b80-reg p #x04F 2))
    (setq p (b80-reg p #x050 #x03020100))
    (setq p (b80-reg p #x051 #x0B0A0908))
    ;; Uniforms: c0=(1,1,1,1), c1=(0,0,0,0), c2=(1,1,1,1)
    (setq p (b80-unif-f32 p 0 1 1 1 1))
    (setq p (b80-unif-f32 p 1 0 0 0 0))
    (setq p (b80-unif-f32 p 2 1 1 1 1))
    ;; Vertex attribute loader 0: attr 0 = 4xf32, attr 1 = 4xf32, stride = 32, count = 2
    (setq p (b80-reg p #x200 (floor +b80-vbuf-pa+ 8)))
    (setq p (b80-reg p #x201 #x000000FF))
    (setq p (b80-reg p #x202 #x10000000))
    (setq p (b80-reg p #x203 0))
    (setq p (b80-reg p #x204 #x00000010))
    (setq p (b80-reg p #x205 #x20200000))
    ;; TEV stage 0 = REPLACE(primary), stages 1-5 = REPLACE(previous)
    (dolist (at '(#x0C0 #x0C8 #x0D0 #x0D8 #x0F0 #x0F8))
      (setq p (b80-reg p at (if (= at #x0C0) #x00000000 #x000F000F)))
      (setq p (b80-reg p (+ at 1) 0))
      (setq p (b80-reg p (+ at 2) 0))
      (setq p (b80-reg p (+ at 3) 0))
      (setq p (b80-reg p (+ at 4) 0)))
    ;; Depth write on, color write #xF, logic op COPY
    (setq p (b80-reg p #x100 0))
    (setq p (b80-reg p #x102 3))
    (setq p (b80-reg p #x104 0))
    (setq p (b80-reg p #x105 0))
    (setq p (b80-reg p #x107 (logior (ash #xF 8) (ash 1 12))))
    ;; Draw 3 vertices from offset 0 (DRAW_ARRAYS) + P3D IRQ (GPUREG_FINALIZE #x010)
    (setq p (b80-reg p #x25E 0))
    (setq p (b80-reg p #x228 3))
    (setq p (b80-reg p #x22A 0))
    (setq p (b80-reg p #x22E 1))
    (setq p (b80-reg p #x010 #x12345678))
    (setq *b80-cmd-size* (- p +b80-cmd-va+)))
  nil)

;;; ---- Worker / User-IPC Server Thread (Priority #x28) -------------------------------------------

(defun b80-build-worker ()
  (b80-org +b80-fn-worker+)
  (b80-prologue)
  (b80-trace 1)
  ;; 1) Mutex handshake: wait for hMtx owned by Main -> blocks until Main releases
  (b80-ldr 0 10 #x10)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)                        ; WaitSynchronization1(hMtx, -1)
  (b80-save-res 3 0)                    ; +ok+
  (b80-trace 3)
  (b80-ldr 0 10 #x10)
  (b80-svc #x14)                        ; ReleaseMutex(hMtx)
  (b80-save-res 4 0)                    ; +ok+
  ;; 2) Semaphore handshake: wait for hSem (init=0) -> blocks until Main releases
  (b80-ldr 0 10 #x14)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)                        ; WaitSynchronization1(hSem, -1)
  (b80-save-res 5 0)                    ; +ok+
  (b80-trace 5)
  ;; 3) User IPC Server on named port "gm:b80"
  ;; Configure TLS static receive buffer 0: size=16 -> (16<<14)|2 = #x00040002
  (b80-mov32 0 #x00040002)
  (b80-str 0 12 #x180)
  (b80-mov32 0 +b80-sbuf-recv+)
  (b80-str 0 12 #x184)
  ;; handles[0] = hServerPort
  (b80-mov32 5 +b80-harr+)
  (b80-ldr 0 10 #x04)
  (b80-str 0 5 0)
  ;; ReplyAndReceive(handles, 1, 0) -> blocks until Main connects
  (b80-mov-reg 1 5)
  (b80-mov-imm 2 1)
  (b80-mov-imm 3 0)
  (b80-svc #x4F)
  (b80-save-res 6 0)                    ; +ok+
  (b80-save-res 7 1)                    ; index = 0
  (b80-trace 7)
  ;; AcceptSession(hServerPort) -> hServerSess (R6)
  (b80-ldr 1 10 #x04)
  (b80-svc #x4A)
  (b80-save-res 8 0)                    ; +ok+
  (b80-mov-reg 6 1)
  (b80-str 6 5 4)                       ; handles[1] = hServerSess
  ;; ReplyAndReceive(handles, 2, 0) -> blocks until Main sends IPC request
  (b80-mov-reg 1 5)
  (b80-mov-imm 2 2)
  (b80-mov-imm 3 0)
  (b80-svc #x4F)
  (b80-trace 9)
  ;; Inspect received IPC words + PID + CopyHandle + StaticBuffer
  (b80-ldr 2 12 #x84)                   ; #x11112222
  (b80-ldr 3 12 #x88)                   ; #x33334444
  (b80-ldr 4 12 #x90)                   ; PID = #x10
  (b80-save-res 9 4)
  ;; Signal copied hEvCopy at TLS+#x98 and close our copy
  (b80-ldr 0 12 #x98)
  (b80-mov-reg 4 0)
  (b80-svc #x18)                        ; SignalEvent
  (b80-save-res 10 0)                   ; +ok+
  (b80-mov-reg 0 4)
  (b80-svc #x23)                        ; CloseHandle(copied event)
  ;; Read received static buffer word 0 ("GAME" = #x454D4147)
  (b80-ldr 4 12 #xA0)
  (b80-ldr 0 4 0)
  (b80-save-res 11 0)
  ;; Map shared memory block hShmBlk at +b80-shm-alias+, verify sentinel & write response word
  (b80-ldr 0 10 #x1C)
  (b80-mov32 1 +b80-shm-alias+)
  (b80-mov-imm 2 3)                     ; my_perm = RW
  (b80-mov-imm 3 3)                     ; other_perm = RW (matches CreateMemoryBlock)
  (b80-svc #x1F)
  (b80-save-res 12 0)                   ; +ok+
  (b80-mov32 4 +b80-shm-alias+)
  (b80-ldr 0 4 0)
  (b80-save-res 13 0)                   ; #xCAFE8080
  (b80-mov32 0 #x8080BEEF)
  (b80-str 0 4 4)
  (b80-ldr 0 10 #x1C)
  (b80-mov32 1 +b80-shm-alias+)
  (b80-svc #x20)                        ; UnmapMemoryBlock
  (b80-save-res 14 0)                   ; +ok+
  ;; Write IPC reply: hdr=#x00010080, word1=+ok+, word2=word1+word2 (#x44446666)
  (b80-ldr 2 12 #x84)
  (b80-ldr 3 12 #x88)
  (b80-add-reg 7 2 3)
  (b80-mov32 0 #x00010080)
  (b80-str 0 12 #x80)
  (b80-mov-imm 0 0)
  (b80-str 0 12 #x84)
  (b80-str 7 12 #x88)
  ;; ReplyAndReceive(handles, 2, hServerSess) -> replies to Main, waits for close
  (b80-mov-reg 1 5)
  (b80-mov-imm 2 2)
  (b80-mov-reg 3 6)
  (b80-svc #x4F)
  (b80-save-res 21 0)                   ; +r-session-closed+
  (b80-save-res 22 1)                   ; index = 1
  (b80-trace 11)
  ;; Close hServerSess & hServerPort, ExitThread
  (b80-mov-reg 0 6)
  (b80-svc #x23)
  (b80-close-state-handle #x04)
  (b80-svc #x09)                        ; ExitThread
  nil)

;;; ---- Main ARM11 Guest Program (Priority #x30) --------------------------------------------------

(defun b80-build-main ()
  (b80-org +b80-code-base+)
  (b80-prologue)

  ;; === PILLAR 1: Kernel Multi-Thread Sync + User Named Port IPC + Shared Memory ===
  ;; CreateMutex(locked=1) -> hMtx
  (b80-mov-imm 1 1)
  (b80-svc #x13)
  (b80-save-res 0 0)                    ; +ok+
  (b80-str 1 10 #x10)
  ;; CreateSemaphore(init=0, max=2) -> hSem
  (b80-mov-imm 1 0)
  (b80-mov-imm 2 2)
  (b80-svc #x15)
  (b80-save-res 1 0)                    ; +ok+
  (b80-str 1 10 #x14)
  ;; CreateEvent(sticky=1) -> hEvCopy
  (b80-mov-imm 1 1)
  (b80-svc #x17)
  (b80-str 1 10 #x18)
  ;; CreateMemoryBlock(other=3 RW, addr=+b80-shm-src+, size=#x1000, my=3 RW) -> hShmBlk
  (b80-mov32 4 +b80-shm-src+)
  (b80-mov32 0 #xCAFE8080)
  (b80-str 0 4 0)
  (b80-mov-imm 0 3)
  (b80-mov-reg 1 4)
  (b80-mov32 2 #x1000)
  (b80-mov-imm 3 3)
  (b80-svc #x1E)
  (b80-str 1 10 #x1C)
  ;; CreatePort("gm:b80", maxSessions=2) -> hServerPort, hClientPort
  (b80-mov32 2 +b80-str-port+)
  (b80-mov-imm 3 2)
  (b80-svc #x47)
  (b80-save-res 2 0)                    ; +ok+
  (b80-str 1 10 #x04)
  (b80-str 2 10 #x08)
  ;; Spawn Worker/Server (prio #x28 -> preempts immediately: Trace 1 -> blocks on hMtx)
  (b80-mov-imm 0 #x28)
  (b80-mov32 1 +b80-fn-worker+)
  (b80-mov-imm 2 0)
  (b80-mov32 3 #x0801E000)
  (b80-mov-imm 4 0)
  (b80-svc #x08)
  (b80-str 1 10 #x20)                   ; hThrWorker
  (b80-trace 2)
  ;; ReleaseMutex(hMtx) -> wakes Worker (Trace 3 -> blocks on hSem)
  (b80-ldr 0 10 #x10)
  (b80-svc #x14)
  (b80-trace 4)
  ;; ReleaseSemaphore(hSem, 1) -> wakes Worker (Trace 5 -> blocks in ReplyAndReceive)
  (b80-ldr 1 10 #x14)
  (b80-mov-imm 2 1)
  (b80-svc #x16)
  (b80-trace 6)
  ;; ConnectToPort("gm:b80") -> wakes Worker (Trace 7 -> AcceptSession -> blocks)
  (b80-mov32 1 +b80-str-port+)
  (b80-svc #x2D)
  (b80-save-res 15 0)                   ; +ok+
  (b80-str 1 10 #x0C)                   ; hClientSess
  (b80-trace 8)
  ;; Build IPC request: cmd=1, 2 normal words, 6 translate (PID + CopyHandle + StaticBuffer)
  (b80-cb-wr 0 #x00010086)
  (b80-cb-wr 1 #x11112222)
  (b80-cb-wr 2 #x33334444)
  (b80-cb-wr 3 #x20)
  (b80-cb-wr 4 0)
  (b80-cb-wr 5 0)
  (b80-ldr 0 10 #x18)
  (b80-str 0 12 #x98)                   ; hEvCopy
  (b80-cb-wr 7 #x00020002)              ; StaticBuffer id=0, size=8
  (b80-cb-wr 8 +b80-sbuf-send+)
  (b80-send-sync #x0C)                  ; SendSyncRequest(hClientSess) -> Trace 9 -> reply
  (b80-trace 10)
  (b80-save-res 16 0)                   ; +ok+
  (b80-ldr 0 12 #x84)
  (b80-save-res 17 0)                   ; reply rc = +ok+
  (b80-ldr 0 12 #x88)
  (b80-save-res 18 0)                   ; #x44446666
  ;; Verify hEvCopy signaled by Worker
  (b80-ldr 0 10 #x18)
  (b80-mov-imm 2 0)
  (b80-mov-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 19 0)                   ; +ok+
  ;; Verify shared memory alias coherence: [+b80-shm-src+ + 4] == #x8080BEEF
  (b80-mov32 4 +b80-shm-src+)
  (b80-ldr 0 4 4)
  (b80-save-res 20 0)                   ; #x8080BEEF
  ;; Close hClientSess -> wakes Worker with +r-session-closed+ (Trace 11 -> ExitThread)
  (b80-close-state-handle #x0C)
  (b80-trace 12)
  ;; Join Worker and close Pillar 1 handles
  (b80-ldr 0 10 #x20)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 23 0)                   ; +ok+
  (b80-close-state-handle #x20)
  (b80-close-state-handle #x08)
  (b80-close-state-handle #x10)
  (b80-close-state-handle #x14)
  (b80-close-state-handle #x18)
  (b80-close-state-handle #x1C)

  ;; === PILLAR 2A: srv: -> APT:U, gsp::Gpu, hid:USER, fs:USER, dsp::DSP, y2r:u, csnd:SND ===
  (b80-mov32 1 +b80-str-srv+)
  (b80-svc #x2D)                        ; ConnectToPort("srv:")
  (b80-save-res 25 0)                   ; +ok+
  (b80-str 1 10 #x24)                   ; hSrv
  (b80-save-res 26 1)
  ;; RegisterClient (#x00010002, PID desc #x20, 0)
  (b80-cb-wr 0 #x00010002)
  (b80-cb-wr 1 #x20)
  (b80-cb-wr 2 0)
  (b80-send-sync #x24)
  (b80-ldr 1 12 #x84)
  (b80-save-res 27 1)                   ; +ok+
  ;; Acquire all 7 commercial-game service handles
  (b80-get-service #x3A545041 #x00000055 5 #x28 28 29) ; "APT:U"
  (b80-get-service #x3A707367 #x7570473A 8 #x2C 30 31) ; "gsp::Gpu"
  (b80-get-service #x3A646968 #x52455355 8 #x30 32 33) ; "hid:USER"
  (b80-get-service #x553A7366 #x00524553 7 #x34 34 35) ; "fs:USER"
  (b80-get-service #x3A707364 #x5053443A 8 #x38 36 37) ; "dsp::DSP"
  (b80-get-service #x3A723279 #x00000075 5 #x3C 38 39) ; "y2r:u"
  (b80-get-service #x646E7363 #x444E533A 8 #x40 40 41) ; "csnd:SND"

  ;; --- APT:U Startup Sequence ---
  (b80-cb-wr 0 #x00010040)              ; GetLockHandle
  (b80-cb-wr 1 0)
  (b80-send-sync #x28)
  (b80-ldr 1 12 #x84)
  (b80-save-res 42 1)                   ; +ok+
  (b80-ldr 1 12 #x94)
  (b80-str 1 10 #x44)                   ; hAptLock
  (b80-cb-wr 0 #x00020080)              ; Initialize(appId=#x300, attr=0)
  (b80-cb-wr 1 #x300)
  (b80-cb-wr 2 0)
  (b80-send-sync #x28)
  (b80-ldr 1 12 #x84)
  (b80-save-res 43 1)                   ; +ok+
  (b80-ldr 1 12 #x8C)
  (b80-str 1 10 #x48)                   ; hAptNotif
  (b80-ldr 1 12 #x90)
  (b80-str 1 10 #x4C)                   ; hAptParam
  ;; Verify startup Wakeup event signaled
  (b80-ldr 0 10 #x4C)
  (b80-mov-imm 2 0)
  (b80-mov-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 44 0)                   ; +ok+
  ;; Enable(0)
  (b80-cb-wr 0 #x00030040)
  (b80-cb-wr 1 0)
  (b80-send-sync #x28)
  (b80-ldr 1 12 #x84)
  (b80-save-res 45 1)                   ; +ok+
  ;; ReceiveParameter(#x300, 32) -> signal=1 (Wakeup)
  (b80-mov32 0 #x00080002)
  (b80-str 0 12 #x180)
  (b80-mov32 0 +b80-apt-recv+)
  (b80-str 0 12 #x184)
  (b80-cb-wr 0 #x000D0080)
  (b80-cb-wr 1 #x300)
  (b80-cb-wr 2 32)
  (b80-send-sync #x28)
  (b80-ldr 1 12 #x84)
  (b80-save-res 46 1)                   ; +ok+
  (b80-ldr 1 12 #x8C)
  (b80-save-res 47 1)                   ; signal = 1 (Wakeup)

  ;; --- hid:USER GetIPCHandles + MapMemoryBlock RO ---
  (b80-cb-wr 0 #x000A0000)
  (b80-send-sync #x30)
  (b80-ldr 1 12 #x84)
  (b80-save-res 48 1)                   ; +ok+
  (b80-ldr 1 12 #x8C) (b80-str 1 10 #x50) ; hHidShm
  (b80-ldr 1 12 #x90) (b80-str 1 10 #x54) ; hHidPad1
  (b80-ldr 1 12 #x94) (b80-str 1 10 #x58) ; hHidPad2
  (b80-ldr 1 12 #x98) (b80-str 1 10 #x5C) ; hHidAccel
  (b80-ldr 1 12 #x9C) (b80-str 1 10 #x60) ; hHidGyro
  (b80-ldr 1 12 #xA0) (b80-str 1 10 #x64) ; hHidDbg
  (b80-ldr 0 10 #x50)
  (b80-mov32 1 +b80-hid-shm+)
  (b80-mov-imm 2 1)                     ; RO
  (b80-mov32 3 #x10000000)
  (b80-svc #x1F)
  (b80-save-res 49 0)                   ; +ok+

  ;; --- fs:USER Initialize + OpenFileDirectly (Mii NCCH RomFS) + GetSize + Read + Close ---
  (b80-cb-wr 0 #x08010002)
  (b80-cb-wr 1 #x20)
  (b80-cb-wr 2 0)
  (b80-send-sync #x34)
  (b80-ldr 1 12 #x84)
  (b80-save-res 50 1)                   ; +ok+
  (b80-cb-wr 0 #x08030204)              ; OpenFileDirectly
  (b80-cb-wr 1 0)
  (b80-cb-wr 2 +ncch-archive+)
  (b80-cb-wr 3 2)
  (b80-cb-wr 4 16)
  (b80-cb-wr 5 2)
  (b80-cb-wr 6 20)
  (b80-cb-wr 7 1)
  (b80-cb-wr 8 0)
  (b80-cb-wr 9 #x00040802)
  (b80-cb-wr 10 +b80-fs-arpath+)
  (b80-cb-wr 11 #x00050002)
  (b80-cb-wr 12 +b80-fs-fpath+)
  (b80-send-sync #x34)
  (b80-ldr 1 12 #x84)
  (b80-save-res 51 1)                   ; +ok+
  (b80-ldr 1 12 #x8C)
  (b80-str 1 10 #x68)                   ; hFile
  (b80-save-res 52 1)
  ;; file:GetSize
  (b80-cb-wr 0 #x08040000)
  (b80-send-sync #x68)
  (b80-ldr 1 12 #x84)
  (b80-save-res 53 1)                   ; +ok+
  (b80-ldr 1 12 #x88)
  (b80-save-res 54 1)                   ; *mii-rom-size*
  ;; file:Read(offset=0, size=16)
  (b80-cb-wr 0 #x080200C2)
  (b80-cb-wr 1 0)
  (b80-cb-wr 2 0)
  (b80-cb-wr 3 16)
  (b80-cb-wr 4 #x0000010C)
  (b80-cb-wr 5 +b80-fs-buf+)
  (b80-send-sync #x68)
  (b80-ldr 1 12 #x84)
  (b80-save-res 55 1)                   ; +ok+
  (b80-ldr 1 12 #x88)
  (b80-save-res 56 1)                   ; 16
  (b80-mov32 4 +b80-fs-buf+)
  (b80-ldr 0 4 0) (b80-save-res 57 0)   ; #x00000028
  (b80-ldr 0 4 4) (b80-save-res 58 0)   ; #x00000028
  (b80-ldr 0 4 8) (b80-save-res 59 0)   ; #x0000000C
  (b80-ldr 0 4 12) (b80-save-res 60 0)  ; #x00000034
  ;; file:Close + CloseHandle(hFile)
  (b80-cb-wr 0 #x08080000)
  (b80-send-sync #x68)
  (b80-ldr 1 12 #x84)
  (b80-save-res 61 1)                   ; +ok+
  (b80-close-state-handle #x68)

  ;; === PILLAR 3A: gsp::Gpu PICA200 Triangle Draw + DisplayTransfer + SetBufferSwap ===
  (b80-cb-wr 0 #x00160042)              ; AcquireRight
  (b80-cb-wr 1 0)
  (b80-cb-wr 2 #x20)
  (b80-cb-wr 3 0)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84)
  (b80-save-res 65 1)                   ; +ok+
  ;; CreateEvent(0) -> hGspEv
  (b80-mov-imm 1 0)
  (b80-svc #x17)
  (b80-str 1 10 #x6C)
  ;; RegisterInterruptRelayQueue(flags=1, CopyHandle, hGspEv)
  (b80-cb-wr 0 #x00130042)
  (b80-cb-wr 1 1)
  (b80-cb-wr 2 0)
  (b80-ldr 0 10 #x6C)
  (b80-str 0 12 #x8C)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84)
  (b80-save-res 66 1)                   ; +gsp-first-init+
  (b80-ldr 1 12 #x90)
  (b80-str 1 10 #x70)                   ; hGspShm
  (b80-save-res 67 1)
  ;; MapMemoryBlock(hGspShm, +b80-gsp-shm+, my=3 RW, other=DONTCARE)
  (b80-ldr 0 10 #x70)
  (b80-mov32 1 +b80-gsp-shm+)
  (b80-mov-imm 2 3)
  (b80-mov32 3 #x10000000)
  (b80-svc #x1F)
  (b80-save-res 68 0)                   ; +ok+
  ;; SetLcdForceBlack(0)
  (b80-cb-wr 0 #x000B0040)
  (b80-cb-wr 1 0)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84)
  (b80-save-res 69 1)                   ; +ok+
  ;; Enqueue 3 GX commands in mapped GSP shmem (R5 = +b80-gsp-shm+ + #x800):
  (b80-mov32 5 (+ +b80-gsp-shm+ #x800))
  ;;   Cmd 0 (+0x20): SetMemoryFill (id=2) clear RGBA8 color + D24S8 depth
  (b80-mov-imm 0 2) (b80-str 0 5 #x20)
  (b80-mov32 0 +b80-fb-va+) (b80-str 0 5 #x24)
  (b80-mov-imm 0 0) (b80-str 0 5 #x28)
  (b80-mov32 0 (+ +b80-fb-va+ #x400)) (b80-str 0 5 #x2C)
  (b80-mov32 0 +b80-zb-va+) (b80-str 0 5 #x30)
  (b80-mov32 0 #x00FFFFFF) (b80-str 0 5 #x34)
  (b80-mov32 0 (+ +b80-zb-va+ #x400)) (b80-str 0 5 #x38)
  (b80-mov32 0 #x02010201) (b80-str 0 5 #x3C)
  ;;   Cmd 1 (+0x40): ProcessCommandList (id=1)
  (b80-mov-imm 0 1) (b80-str 0 5 #x40)
  (b80-mov32 0 +b80-cmd-va+) (b80-str 0 5 #x44)
  (b80-mov32 0 *b80-cmd-size*) (b80-str 0 5 #x48)
  (b80-mov-imm 0 0)
  (b80-str 0 5 #x4C) (b80-str 0 5 #x50) (b80-str 0 5 #x54) (b80-str 0 5 #x58) (b80-str 0 5 #x5C)
  ;;   Cmd 2 (+0x60): DisplayTransfer (id=3) tiled 16x16 RGBA8 -> linear FCRAM (flip=1)
  (b80-mov-imm 0 3) (b80-str 0 5 #x60)
  (b80-mov32 0 +b80-fb-va+) (b80-str 0 5 #x64)
  (b80-mov32 0 +b80-dt-out-va+) (b80-str 0 5 #x68)
  (b80-mov32 0 #x00100010) (b80-str 0 5 #x6C) (b80-str 0 5 #x70)
  (b80-mov-imm 0 1) (b80-str 0 5 #x74)
  (b80-mov-imm 0 0) (b80-str 0 5 #x78) (b80-str 0 5 #x7C)
  ;; Commit GX queue header: index=0, pending=3
  (b80-mov32 0 #x00000300) (b80-str 0 5 0)
  ;; TriggerCmdReqQueue (#x000C0000)
  (b80-cb-wr 0 #x000C0000)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84)
  (b80-save-res 70 1)                   ; +ok+
  ;; WaitSynchronization1(hGspEv, infinite) -> GX completion
  (b80-ldr 0 10 #x6C)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 71 0)                   ; +ok+
  ;; Inspect GSP interrupt queue (R6 = +b80-gsp-shm+): PSC0(0), P3D(5), PPF(4)
  (b80-mov32 6 +b80-gsp-shm+)
  (b80-ldr 0 6 0) (b80-save-res 72 0)   ; #x00000300
  (b80-ldr 0 6 #x0C) (b80-save-res 73 0) ; #x00040500
  ;; Clear interrupt queue before VBlank wait
  (b80-mov-imm 0 0) (b80-str 0 6 0) (b80-str 0 6 #x0C)
  ;; Read DisplayTransfer linear RGBA8 pixels from ARM11 (+b80-dt-out-va+)
  (b80-mov32 4 +b80-dt-out-va+)
  (b80-ldr 0 4 0) (b80-save-res 74 0)     ; (0,0) -> #xFF0000FF
  (b80-ldr 0 4 #x88) (b80-save-res 75 0)  ; (2,2) -> #xFF0000FF
  (b80-ldr 0 4 #x3C) (b80-save-res 76 0)  ; (15,0) -> 0
  (b80-ldr 0 4 #x3FC) (b80-save-res 77 0) ; (15,15) -> 0
  ;; SetBufferSwap + GetFrameBufferInfo
  (b80-cb-wr 0 #x00050200)
  (b80-cb-wr 1 0) (b80-cb-wr 2 0)
  (b80-cb-wr 3 +b80-dt-out-va+) (b80-cb-wr 4 +b80-dt-out-va+)
  (b80-cb-wr 5 64) (b80-cb-wr 6 0) (b80-cb-wr 7 0) (b80-cb-wr 8 0)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84) (b80-save-res 78 1) ; +ok+
  (b80-cb-wr 0 #x001F0080)
  (b80-cb-wr 1 0) (b80-cb-wr 2 0)
  (b80-send-sync #x2C)
  (b80-ldr 1 12 #x84) (b80-save-res 79 1) ; +ok+
  (b80-ldr 1 12 #x8C) (b80-save-res 80 1) ; +b80-dt-out-va+
  (b80-ldr 1 12 #x94) (b80-save-res 81 1) ; 64

  ;; === PILLAR 2B: Live VBlank Event Delivery & Host Button Injection ===
  ;; Block on WaitSynchronization1(hGspEv, infinite) until VBlank frame 1 fires
  (b80-ldr 0 10 #x6C)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 85 0)                   ; +ok+
  ;; Verify PDC0(2) and PDC1(3) interrupts in GSP shmem
  (b80-ldr 0 6 0) (b80-save-res 86 0)   ; #x00000200
  (b80-ldr 0 6 #x0C) (b80-save-res 87 0) ; #x00000302
  ;; Verify HID pad1 event signaled by VBlank hid-sample
  (b80-ldr 0 10 #x54)
  (b80-mov-imm 2 0)
  (b80-mov-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 88 0)                   ; +ok+
  ;; Read live HID pad state from mapped HID shmem (+b80-hid-shm+)
  (b80-mov32 7 +b80-hid-shm+)
  (b80-ldr 0 7 #x1C) (b80-save-res 89 0) ; current = #x00000519
  (b80-ldr 0 7 #x28) (b80-save-res 90 0) ; held    = #x00000519
  (b80-ldr 0 7 #x2C) (b80-save-res 91 0) ; pressed = #x00000519
  (b80-ldr 0 7 #x30) (b80-save-res 92 0) ; released = 0

  ;; === PILLAR 3B: y2r:u Live YUV422 Planar -> RGBA8 Conversion ===
  (b80-cb-wr 0 #x002B0000)              ; DriverInitialize
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84) (b80-save-res 95 1)
  (b80-cb-wr 0 #x000F0000)              ; GetTransferEndEvent
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84) (b80-save-res 96 1)
  (b80-ldr 1 12 #x8C) (b80-str 1 10 #x74) (b80-save-res 97 1) ; hY2rEv
  (b80-y2r-cmd1 #x00010040 0 98)        ; SetInputFormat(YUV422_INDIV_8)
  (b80-y2r-cmd1 #x00030040 0 99)        ; SetOutputFormat(RGBA8)
  (b80-y2r-cmd1 #x00050040 0 100)       ; SetRotation(NONE)
  (b80-y2r-cmd1 #x00070040 0 101)       ; SetBlockAlignment(LINE)
  (b80-y2r-cmd1 #x001A0040 8 102)       ; SetInputLineWidth(8)
  (b80-y2r-cmd1 #x001C0040 8 103)       ; SetInputLines(8)
  (b80-y2r-cmd1 #x00200040 0 104)       ; SetStandardCoefficient(BT.601)
  (b80-y2r-cmd1 #x00220040 #xFF 105)    ; SetAlpha(#xFF)
  (b80-y2r-stream #x10 +b80-y2r-y+ 64 64 0 106)
  (b80-y2r-stream #x11 +b80-y2r-u+ 32 32 0 107)
  (b80-y2r-stream #x12 +b80-y2r-v+ 32 32 0 108)
  (b80-y2r-stream #x18 +b80-y2r-out+ 256 256 0 109)
  (b80-cb-wr 0 #x00260000)              ; StartConversion
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84) (b80-save-res 110 1)
  (b80-cb-wr 0 #x00280000)              ; IsBusyConversion -> 1
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x88) (b80-save-res 111 1)
  ;; WaitSynchronization1(hY2rEv, infinite)
  (b80-ldr 0 10 #x74)
  (b80-mvn-imm 2 0)
  (b80-mvn-imm 3 0)
  (b80-svc #x24)
  (b80-save-res 112 0)                  ; +ok+
  (b80-cb-wr 0 #x00280000)              ; IsBusyConversion -> 0
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x88) (b80-save-res 113 1)
  ;; Verify converted RGBA8 pixels from ARM11
  (b80-mov32 4 +b80-y2r-out+)
  (b80-ldr 0 4 0) (b80-save-res 114 0)  ; #xFD0200FF
  (b80-ldr 0 4 8) (b80-save-res 115 0)  ; #xFFFFFFFF
  (b80-ldr 0 4 16) (b80-save-res 116 0) ; #x808180FF
  (b80-cb-wr 0 #x002C0000)              ; DriverFinalize
  (b80-send-sync #x3C)
  (b80-ldr 1 12 #x84) (b80-save-res 117 1)

  ;; === PILLAR 4: dsp::DSP + csnd:SND Audio ===
  ;; dsp::DSP LoadComponent + RegisterInterruptEvents + GetSemaphoreEventHandle + UnloadComponent
  (b80-cb-wr 0 #x001100C2)
  (b80-cb-wr 1 #x300) (b80-cb-wr 2 #xFF) (b80-cb-wr 3 #xFF)
  (b80-cb-wr 4 #x0000300A) (b80-cb-wr 5 +b80-dsp-buf+)
  (b80-send-sync #x38)
  (b80-ldr 1 12 #x84) (b80-save-res 120 1) ; +ok+
  (b80-ldr 1 12 #x88) (b80-save-res 121 1) ; loaded = 1
  (b80-mov-imm 1 0) (b80-svc #x17) (b80-str 1 10 #x78) ; hDspEv
  (b80-cb-wr 0 #x00150082) (b80-cb-wr 1 2) (b80-cb-wr 2 2) (b80-cb-wr 3 0)
  (b80-ldr 0 10 #x78) (b80-str 0 12 #x90)
  (b80-send-sync #x38)
  (b80-ldr 1 12 #x84) (b80-save-res 122 1) ; +ok+
  (b80-cb-wr 0 #x00160000)                 ; GetSemaphoreEventHandle
  (b80-send-sync #x38)
  (b80-ldr 1 12 #x84) (b80-save-res 123 1) ; +ok+
  (b80-ldr 1 12 #x8C) (b80-str 1 10 #x7C) (b80-save-res 124 1) ; hDspSem
  (b80-cb-wr 0 #x00150082) (b80-cb-wr 1 2) (b80-cb-wr 2 2) (b80-cb-wr 3 0) (b80-cb-wr 4 0)
  (b80-send-sync #x38)
  (b80-cb-wr 0 #x00120000)                 ; UnloadComponent
  (b80-send-sync #x38)
  (b80-ldr 1 12 #x84) (b80-save-res 125 1) ; +ok+

  ;; csnd:SND Initialize + MapMemoryBlock + PCM16 Play + ExecuteCommands + SleepThread + Shutdown
  (b80-cb-wr 0 #x00010140)
  (b80-cb-wr 1 #x1000) (b80-cb-wr 2 #x100) (b80-cb-wr 3 #x120)
  (b80-cb-wr 4 #x300) (b80-cb-wr 5 #x380)
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 126 1) ; +ok+
  (b80-ldr 1 12 #x8C) (b80-str 1 10 #x80) (b80-save-res 127 1) ; hCsndMtx
  (b80-ldr 1 12 #x90) (b80-str 1 10 #x84) (b80-save-res 128 1) ; hCsndShm
  (b80-ldr 0 10 #x84)
  (b80-mov32 1 +b80-csnd-shm+)
  (b80-mov-imm 2 3)
  (b80-mov32 3 #x10000000)
  (b80-svc #x1F)
  (b80-save-res 129 0)                     ; +ok+
  (b80-cb-wr 0 #x00050000)                 ; AcquireSoundChannels
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 130 1) ; +ok+
  (b80-ldr 1 12 #x88) (b80-save-res 131 1) ; #xFFFFFF00
  (b80-cb-wr 0 #x00090082)                 ; FlushDataCache
  (b80-cb-wr 1 +b80-csnd-pcm-va+) (b80-cb-wr 2 640) (b80-cb-wr 3 0) (b80-cb-wr 4 #xFFFF8001)
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 132 1) ; +ok+
  ;; Enqueue CSND ch8 PCM16 play (#x000E) + UpdateState (#x0300)
  (b80-mov32 5 +b80-csnd-shm+)
  (b80-mov32 0 #x000E0020) (b80-str 0 5 #x00)
  (b80-mov-imm 0 0) (b80-str 0 5 #x04)
  (b80-mov32 0 #x08005408) (b80-str 0 5 #x08)
  (b80-mov32 0 #x80008000) (b80-str 0 5 #x0C)
  (b80-mov-imm 0 0) (b80-str 0 5 #x10)
  (b80-mov32 0 +b80-csnd-pcm-pa+) (b80-str 0 5 #x14) (b80-str 0 5 #x18)
  (b80-mov32 0 640) (b80-str 0 5 #x1C)
  (b80-mov32 0 #x0300FFFF) (b80-str 0 5 #x20)
  (b80-mov-imm 0 0) (b80-str 0 5 #x24)
  (b80-cb-wr 0 #x00030040) (b80-cb-wr 1 0) ; ExecuteCommands
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 133 1) ; +ok+
  (b80-ldr 0 5 #x04) (b80-save-res 134 0)  ; finished = 1
  (b80-ldr 0 5 #x120) (b80-save-res 135 0) ; ch8 active = 1
  ;; SleepThread(12_000_000 ns) to tick & render live CSND audio frames
  (b80-mov32 0 12000000)
  (b80-mov-imm 1 0)
  (b80-svc #x0A)
  (b80-save-res 136 0)                     ; +ok+
  (b80-cb-wr 0 #x00060000)                 ; ReleaseSoundChannels
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 137 1) ; +ok+
  (b80-cb-wr 0 #x00020000)                 ; Shutdown
  (b80-send-sync #x40)
  (b80-ldr 1 12 #x84) (b80-save-res 138 1) ; +ok+

  ;; === Clean Unmap, Handle Teardown & ExitProcess ===
  (b80-ldr 0 10 #x70) (b80-mov32 1 +b80-gsp-shm+) (b80-svc #x20) (b80-save-res 145 0)
  (b80-ldr 0 10 #x50) (b80-mov32 1 +b80-hid-shm+) (b80-svc #x20) (b80-save-res 146 0)
  (b80-ldr 0 10 #x84) (b80-mov32 1 +b80-csnd-shm+) (b80-svc #x20) (b80-save-res 147 0)
  (dolist (off '(#x84 #x80 #x7C #x78 #x74 #x70 #x6C
                 #x64 #x60 #x5C #x58 #x54 #x50
                 #x4C #x48 #x44
                 #x40 #x3C #x38 #x34 #x30 #x2C #x28 #x24))
    (b80-close-state-handle off))
  (b80-svc #x03)                           ; ExitProcess
  nil)

;;; ---- Verification & Entry Point ----------------------------------------------------------------

(defun b80-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b80-fail* (+ *b80-fail* 1)))
  nil)

(defun b80-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero, got 0")
    (setq *b80-fail* (+ *b80-fail* 1)))
  nil)

(defun b80-res (slot)
  (declare (type u32 slot))
  (rd32 (+ +b80-res-base+ (* slot 4))))

(defun b80-vram-color (x y)
  (declare (type u32 x y))
  (rd32 (+ +b80-fb-va+ (isa.pica:pica-tile8-offset x (- 15 y) 16 4))))

(defun b80-vram-depth (x y)
  (declare (type u32 x y))
  (rd32 (+ +b80-zb-va+ (isa.pica:pica-tile8-offset x (- 15 y) 16 4))))

(defun b80-lit-pixels ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (y 16)
      (dotimes (x 16)
        (unless (= (b80-vram-color x y) 0) (setq n (+ n 1)))))
    n))

(defun run-hle-live-arm11-grand-milestone-batch80 ()
  (setq *b80-fail* 0 *fmt-verbose* 0 *main-prio* #x30)
  (stage-reset)
  (ctr-gpu-reset)
  (lib:ref-hid-reset)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  ;; Map code, state, shm-src, stacks, TLS, shared page, VRAM, and linear FCRAM
  (ctr-map +b80-code-base+ #x10000 +ms-static+ (logior +perm-r+ +perm-x+))
  (ctr-map +b80-state+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (fc-alloc +b80-shm-src+ #x1000 1)
  (ctr-map +b80-shm-src+ #x1000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +b80-stacks-base+ #x4000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map +shared-page+ #x1000 +ms-static+ +perm-r+)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b80-fb-va+ #x20000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map +b80-dt-out-va+ #x20000 +ms-continuous+ (logior +perm-r+ +perm-w+))
  (host-mem-zero +b80-state+ #x4000)
  (host-mem-zero +b80-shm-src+ #x1000)
  (host-mem-zero +b80-dt-out-va+ #x800)
  ;; Populate "srv:\0", "gm:b80\0", static buffer payload "GAME80\0\0"
  (wr32 +b80-str-srv+ #x3A767273) (wr8 (+ +b80-str-srv+ 4) 0)
  (wr32 +b80-str-port+ #x623A6D67) (wr32 (+ +b80-str-port+ 4) #x00003038)
  (wr32 +b80-sbuf-send+ #x454D4147) (wr32 (+ +b80-sbuf-send+ 4) #x00003038)
  ;; Populate NCCH archive path (+mii-archive+ = #x0004009B00010202)
  (wr32 +b80-fs-arpath+ #x00010202) (wr32 (+ +b80-fs-arpath+ 4) #x0004009B)
  ;; Populate minimal DSP1 CDC header at +b80-dsp-buf+
  (wr32 (+ +b80-dsp-buf+ #x100) #x31505344) (wr32 (+ +b80-dsp-buf+ #x104) #x300)
  ;; Populate PICA200 vertex buffer & command list in FCRAM
  (b80-populate-pica-cmdlist)
  ;; Populate 8x8 planar YUV422 input buffers in FCRAM
  (dotimes (i 64) (wr8 (+ +b80-y2r-y+ i) 128))
  (dotimes (i 32) (wr8 (+ +b80-y2r-u+ i) 128) (wr8 (+ +b80-y2r-v+ i) 128))
  (wr8 (+ +b80-y2r-y+ 0) 76) (wr8 (+ +b80-y2r-y+ 1) 76)
  (wr8 (+ +b80-y2r-u+ 0) 84) (wr8 (+ +b80-y2r-v+ 0) 255)
  (wr8 (+ +b80-y2r-y+ 2) 255) (wr8 (+ +b80-y2r-y+ 3) 255)
  ;; Populate 320 PCM16 samples (+1234) in FCRAM for CSND channel 8
  (dotimes (k 320) (wr16 (+ +b80-csnd-pcm-va+ (* 2 k)) 1234))
  ;; Emit live ARM11 Worker + Main programs & start CPU
  (b80-build-worker)
  (b80-build-main)
  (ctr-start +b80-code-base+ #x0801F000)
  ;; Run live ARM11 + VBlank frame loop (max 8 frames)
  (let ((rc +cpu-go+) (frames 0))
    (declare (type u32 rc frames))
    (loop while (and (= *cpu-stopped* 0) (< frames 8))
          do (setq rc (cpu-run *next-vblank*))
             (when (= rc +cpu-go+)
               (setq frames (+ frames 1))
               ;; Inject 3DS A + START + RIGHT + R + X = #x3828 -> 3DS #x0519 at frame 1
               (when (= frames 1)
                 (lib:ref-hid-set 0 #x3828))
               (setq *vblanks* (+ *vblanks* 1)
                     *next-vblank* (+ *next-vblank* +frame-ticks+))
               (hle-vblank)
               (ctr-gpu-vblank)))
    ;; Execution health
    (b80-check 1 rc +cpu-stop+)
    (b80-check 2 *cpu-faulted* 0)
    (b80-check 3 (wrap 32 *exit-code*) 0)
    (b80-check-nz 4 (if (>= frames 1) 1 0))
    (b80-check-nz 5 (if (>= *vblanks* 1) 1 0))
    ;; Pillar 1: Multi-thread sync + user IPC + shared memory + exact 12-step trace
    (b80-check 10 (rd32 +b80-state+) 12)
    (dotimes (i 12)
      (b80-check (+ 11 i) (rd32 (+ +b80-trace+ (* i 4))) (+ i 1)))
    (b80-check 30 (b80-res 0) +ok+)
    (b80-check 31 (b80-res 1) +ok+)
    (b80-check 32 (b80-res 2) +ok+)
    (b80-check 33 (b80-res 3) +ok+)
    (b80-check 34 (b80-res 4) +ok+)
    (b80-check 35 (b80-res 5) +ok+)
    (b80-check 36 (b80-res 6) +ok+)
    (b80-check 37 (b80-res 7) 0)
    (b80-check 38 (b80-res 8) +ok+)
    (b80-check 39 (b80-res 9) #x10)
    (b80-check 40 (b80-res 10) +ok+)
    (b80-check 41 (b80-res 11) #x454D4147)
    (b80-check 42 (b80-res 12) +ok+)
    (b80-check 43 (b80-res 13) #xCAFE8080)
    (b80-check 44 (b80-res 14) +ok+)
    (b80-check 45 (b80-res 15) +ok+)
    (b80-check 46 (b80-res 16) +ok+)
    (b80-check 47 (b80-res 17) +ok+)
    (b80-check 48 (b80-res 18) #x44446666)
    (b80-check 49 (b80-res 19) +ok+)
    (b80-check 50 (b80-res 20) #x8080BEEF)
    (b80-check 51 (b80-res 21) +r-session-closed+)
    (b80-check 52 (b80-res 22) 1)
    (b80-check 53 (b80-res 23) +ok+)
    ;; Pillar 2: srv:, APT:U, hid:USER, fs:USER, live VBlank
    (b80-check 60 (b80-res 25) +ok+)
    (b80-check-nz 61 (b80-res 26))
    (b80-check 62 (b80-res 27) +ok+)
    (b80-check 63 (b80-res 28) +ok+) (b80-check-nz 64 (b80-res 29))
    (b80-check 65 (b80-res 30) +ok+) (b80-check-nz 66 (b80-res 31))
    (b80-check 67 (b80-res 32) +ok+) (b80-check-nz 68 (b80-res 33))
    (b80-check 69 (b80-res 34) +ok+) (b80-check-nz 70 (b80-res 35))
    (b80-check 71 (b80-res 36) +ok+) (b80-check-nz 72 (b80-res 37))
    (b80-check 73 (b80-res 38) +ok+) (b80-check-nz 74 (b80-res 39))
    (b80-check 75 (b80-res 40) +ok+) (b80-check-nz 76 (b80-res 41))
    (b80-check 77 (b80-res 42) +ok+)
    (b80-check 78 (b80-res 43) +ok+)
    (b80-check 79 (b80-res 44) +ok+)
    (b80-check 80 (b80-res 45) +ok+)
    (b80-check 81 (b80-res 46) +ok+)
    (b80-check 82 (b80-res 47) 1)
    (b80-check 83 (b80-res 48) +ok+)
    (b80-check 84 (b80-res 49) +ok+)
    (b80-check 85 (b80-res 50) +ok+)
    (b80-check 86 (b80-res 51) +ok+)
    (b80-check-nz 87 (b80-res 52))
    (b80-check 88 (b80-res 53) +ok+)
    (b80-check 89 (b80-res 54) *mii-rom-size*)
    (b80-check 90 (b80-res 55) +ok+)
    (b80-check 91 (b80-res 56) 16)
    (b80-check 92 (b80-res 57) #x00000028)
    (b80-check 93 (b80-res 58) #x00000028)
    (b80-check 94 (b80-res 59) #x0000000C)
    (b80-check 95 (b80-res 60) #x00000034)
    (b80-check 96 (b80-res 61) +ok+)
    (b80-check 97 *fs-opens* 1)
    (b80-check 98 *fs-reads* 1)
    (b80-check 99 (b80-res 85) +ok+)
    (b80-check 100 (b80-res 86) #x00000200)
    (b80-check 101 (b80-res 87) #x00000302)
    (b80-check 102 (b80-res 88) +ok+)
    (b80-check 103 (b80-res 89) #x00000519)
    (b80-check 104 (b80-res 90) #x00000519)
    (b80-check 105 (b80-res 91) #x00000519)
    (b80-check 106 (b80-res 92) 0)
    (b80-check-nz 107 (if (>= *hid-samples* 1) 1 0))
    ;; Pillar 3: PICA200 Draw + DisplayTransfer + SetBufferSwap + Y2R
    (b80-check 110 (b80-res 65) +ok+)
    (b80-check 111 (b80-res 66) +gsp-first-init+)
    (b80-check-nz 112 (b80-res 67))
    (b80-check 113 (b80-res 68) +ok+)
    (b80-check 114 (b80-res 69) +ok+)
    (b80-check 115 (b80-res 70) +ok+)
    (b80-check 116 (b80-res 71) +ok+)
    (b80-check 117 (b80-res 72) #x00000300)
    (b80-check 118 (b80-res 73) #x00040500)
    (b80-check 119 (b80-res 74) #xFF0000FF)
    (b80-check 120 (b80-res 75) #xFF0000FF)
    (b80-check 121 (b80-res 76) 0)
    (b80-check 122 (b80-res 77) 0)
    (b80-check 123 (b80-res 78) +ok+)
    (b80-check 124 (b80-res 79) +ok+)
    (b80-check 125 (b80-res 80) +b80-dt-out-va+)
    (b80-check 126 (b80-res 81) 64)
    (b80-check 127 (b80-lit-pixels) 120)
    (b80-check 128 (b80-vram-color 0 0) #xFF0000FF)
    (b80-check 129 (b80-vram-color 2 2) #xFF0000FF)
    (b80-check 130 (b80-vram-depth 2 2) #x007FFFFF)
    (b80-check 131 *gsp-gx* 3)
    (b80-check 132 sys.ctr::*gx-fills* 2)
    (b80-check 133 sys.ctr::*gx-lists* 1)
    (b80-check 134 sys.ctr::*gx-transfers* 1)
    (b80-check 135 sys.ctr::*lcd-sets* 1)
    (b80-check 136 (aref sys.ctr::*lcd* 0) +b80-dt-out-pa+)
    (b80-check 140 (b80-res 95) +ok+)
    (b80-check 141 (b80-res 96) +ok+)
    (b80-check-nz 142 (b80-res 97))
    (b80-check 143 (b80-res 98) +ok+)
    (b80-check 144 (b80-res 99) +ok+)
    (b80-check 145 (b80-res 100) +ok+)
    (b80-check 146 (b80-res 101) +ok+)
    (b80-check 147 (b80-res 102) +ok+)
    (b80-check 148 (b80-res 103) +ok+)
    (b80-check 149 (b80-res 104) +ok+)
    (b80-check 150 (b80-res 105) +ok+)
    (b80-check 151 (b80-res 106) +ok+)
    (b80-check 152 (b80-res 107) +ok+)
    (b80-check 153 (b80-res 108) +ok+)
    (b80-check 154 (b80-res 109) +ok+)
    (b80-check 155 (b80-res 110) +ok+)
    (b80-check 156 (b80-res 111) 1)
    (b80-check 157 (b80-res 112) +ok+)
    (b80-check 158 (b80-res 113) 0)
    (b80-check 159 (b80-res 114) #xFD0200FF)
    (b80-check 160 (b80-res 115) #xFFFFFFFF)
    (b80-check 161 (b80-res 116) #x808180FF)
    (b80-check 162 (b80-res 117) +ok+)
    (b80-check 163 *y2r-conversions* 1)
    ;; Pillar 4: dsp::DSP + csnd:SND + Unmap & Zero-Unknown Health
    (b80-check 170 (b80-res 120) +ok+)
    (b80-check 171 (b80-res 121) 1)
    (b80-check 172 (b80-res 122) +ok+)
    (b80-check 173 (b80-res 123) +ok+)
    (b80-check-nz 174 (b80-res 124))
    (b80-check 175 (b80-res 125) +ok+)
    (b80-check 176 (b80-res 126) +ok+)
    (b80-check-nz 177 (b80-res 127))
    (b80-check-nz 178 (b80-res 128))
    (b80-check 179 (b80-res 129) +ok+)
    (b80-check 180 (b80-res 130) +ok+)
    (b80-check 181 (b80-res 131) #xFFFFFF00)
    (b80-check 182 (b80-res 132) +ok+)
    (b80-check 183 (b80-res 133) +ok+)
    (b80-check 184 (b80-res 134) 1)
    (b80-check 185 (b80-res 135) 1)
    (b80-check 186 (b80-res 136) +ok+)
    (b80-check 187 (b80-res 137) +ok+)
    (b80-check 188 (b80-res 138) +ok+)
    (b80-check 189 (aref *cs-frame* 10) 1234)
    (b80-check 190 (aref *cs-frame* 11) 1234)
    (b80-check-nz 191 (if (>= *out-frames* 1) 1 0))
    (b80-check 192 (b80-res 145) +ok+)
    (b80-check 193 (b80-res 146) +ok+)
    (b80-check 194 (b80-res 147) +ok+)
    (b80-check 195 *srv-standins* 0)
    (b80-check 196 *svc-unknown* 0)
    (b80-check 197 *ipc-unknown-count* 0)
    (b80-check 198 *ipc-todo-count* 0))
  (say 0 "ctr_hle_live_arm11_grand_milestone_batch80: " (udec *b80-fail*) " failures")
  (if (= *b80-fail* 0) 0 1))

(unless (= (run-hle-live-arm11-grand-milestone-batch80) 0)
  (error "ctr_hle_live_arm11_grand_milestone_batch80 failed"))
