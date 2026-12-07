;; NVN copy & uniform update tests -> end-to-end through Maxwell DMA, 2D and 3D engines.
(in-package :sys.nx.nvn)

(t-reset)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (cb (fourth objs))
       (gva (nvn-memory-pool-get-buffer-address mp))
       (texb (+ +t-obj-base+ #x500))
       (src-tex (+ +t-obj-base+ #x580))
       (dst-tex (+ +t-obj-base+ #x600))
       (bl-tex (+ +t-obj-base+ #x680))
       (reg (+ +t-obj-base+ #x700))
       (ub-data (+ +t-obj-base+ #x740))
       (handles (+ +t-obj-base+ #x780)))
  ;; prepare source buffer at pool + 0x10000 (4 words)
  (nw32 (+ +t-pool-mem+ #x10000) #x11223344)
  (nw32 (+ +t-pool-mem+ #x10004) #x55667788)
  (nw32 (+ +t-pool-mem+ #x10008) #x99AABBCC)
  (nw32 (+ +t-pool-mem+ #x1000C) #xDDEEFF00)

  ;; linear textures: 4x2 RGBA8 at pool + 0x12000 (src) and pool + 0x13000 (dst)
  (nvn-texture-builder-set-defaults texb)
  (nvn-texture-builder-set-device texb dev)
  (nvn-texture-builder-set-flags texb +nvn-tex-flag-linear+)
  (nvn-texture-builder-set-size-2d texb 4 2)
  (nvn-texture-builder-set-format texb #x25) ; RGBA8
  (nvn-texture-builder-set-stride texb 16)
  (nvn-texture-builder-set-storage texb mp #x12000)
  (nvn-texture-initialize src-tex texb)
  (nvn-texture-builder-set-storage texb mp #x13000)
  (nvn-texture-initialize dst-tex texb)

  ;; block-linear texture: 4x2 RGBA8 at pool + 0x14000
  (nvn-texture-builder-set-flags texb 0)
  (nvn-texture-builder-set-stride texb 0)
  (nvn-texture-builder-set-storage texb mp #x14000)
  (nvn-texture-initialize bl-tex texb)

  ;; copy region: 4x2x1 at (0,0,0)
  (nw32 reg 0) (nw32 (+ reg 4) 0) (nw32 (+ reg 8) 0)
  (nw32 (+ reg 12) 4) (nw32 (+ reg 16) 2) (nw32 (+ reg 20) 1)

  ;; populate src-tex with 8 pixels
  (dotimes (i 8) (nw32 (+ +t-pool-mem+ #x12000 (* 4 i)) (+ #xA0000000 i)))

  ;; inline UBO update payload (2 words)
  (nw32 ub-data #xDEADBEEF)
  (nw32 (+ ub-data 4) #x12345678)

  (nvn-cmd-begin-recording cb)
  ;; 1. CopyBufferToBuffer: +0x10000 -> +0x11000 (16 bytes)
  (nvn-cmd-copy-buffer-to-buffer cb (+ gva #x10000) (+ gva #x11000) 16 0)
  ;; 2. CopyTextureToTexture (2D blit): src-tex -> dst-tex
  (nvn-cmd-copy-texture-to-texture cb src-tex 0 reg dst-tex 0 reg 0)
  ;; 3. CopyBufferToTexture -> block-linear bl-tex, then CopyTextureToBuffer -> +0x16000
  (nvn-cmd-copy-buffer-to-texture cb (+ gva #x12000) bl-tex 0 reg 0)
  (nvn-cmd-copy-texture-to-buffer cb bl-tex 0 reg (+ gva #x16000) 0)
  ;; 4. UpdateUniformBuffer: 8 bytes at +0x18000 + 0x10
  (nvn-cmd-update-uniform-buffer cb (+ gva #x18000) #x100 #x10 8 ub-data)
  (nw64 handles (nvn-cmd-end-recording cb))

  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)

  (t-check "B2B copy words"
           (list (nr32 (+ +t-pool-mem+ #x11000)) (nr32 (+ +t-pool-mem+ #x1100C)))
           '(#x11223344 #xDDEEFF00))
  (t-check "T2T 2D blit pixels"
           (list (nr32 (+ +t-pool-mem+ #x13000)) (nr32 (+ +t-pool-mem+ #x1301C)))
           '(#xA0000000 #xA0000007))
  (t-check "B2T -> BL -> T2B roundtrip"
           (list (nr32 (+ +t-pool-mem+ #x16000)) (nr32 (+ +t-pool-mem+ #x1601C)))
           '(#xA0000000 #xA0000007))
  (t-check "UpdateUniformBuffer words"
           (list (nr32 (+ +t-pool-mem+ #x18010)) (nr32 (+ +t-pool-mem+ #x18014)))
           '(#xDEADBEEF #x12345678))
  (t-check "DMA copies executed" *mx-dma-copies* 3)

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
