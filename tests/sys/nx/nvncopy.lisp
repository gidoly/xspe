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

  ;; 5. Mipmapped 8x8 RGBA8 levels 0..2 via NVNtextureView + MIRROR_Y/X/Z + SetCopyImageStride
  (let ((mip-tex (+ +t-obj-base+ #x800))
        (arr-tex (+ +t-obj-base+ #x880))
        (view (+ +t-obj-base+ #x900))
        (mreg (+ +t-obj-base+ #x940)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb +nvn-tex-target-2d+)
    (nvn-texture-builder-set-size-2d texb 8 8)
    (nvn-texture-builder-set-levels texb 3)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x20000)
    (nvn-texture-initialize mip-tex texb)

    (nvn-texture-builder-set-target texb +nvn-tex-target-2d-array+)
    (nvn-texture-builder-set-size-3d texb 4 2 2)
    (nvn-texture-builder-set-levels texb 1)
    (nvn-texture-builder-set-storage texb mp #x2C000)
    (nvn-texture-initialize arr-tex texb)

    ;; fill source buffers for mip levels 0 (8x8), 1 (4x4), 2 (2x2)
    (dotimes (i 64) (nw32 (+ +t-pool-mem+ #x24000 (* 4 i)) (+ #xB0000000 i)))
    (dotimes (i 16) (nw32 (+ +t-pool-mem+ #x26000 (* 4 i)) (+ #xB1000000 i)))
    (dotimes (i 4) (nw32 (+ +t-pool-mem+ #x28000 (* 4 i)) (+ #xB2000000 i)))
    ;; fill 2-layer array source buffer with #x40 image stride
    (dotimes (i 8) (nw32 (+ +t-pool-mem+ #x30000 (* 4 i)) (+ #xC0000000 i)))
    (dotimes (i 8) (nw32 (+ +t-pool-mem+ #x30040 (* 4 i)) (+ #xC1000000 i)))

    (nvn-cmd-begin-recording cb)
    ;; upload & read back levels 0, 1, 2 via NVNtextureView
    (dolist (lvl-spec '((0 8 #x24000 #x25000) (1 4 #x26000 #x27000) (2 2 #x28000 #x29000)))
      (let ((lvl (first lvl-spec)) (dim (second lvl-spec))
            (in-off (third lvl-spec)) (out-off (fourth lvl-spec)))
        (nvn-zero view 16)
        (nw8 view 1)
        (nw8 (+ view 2) lvl)
        (nw8 (+ view 3) 1)
        (nw32 mreg 0) (nw32 (+ mreg 4) 0) (nw32 (+ mreg 8) 0)
        (nw32 (+ mreg 12) dim) (nw32 (+ mreg 16) dim) (nw32 (+ mreg 20) 1)
        (nvn-cmd-copy-buffer-to-texture cb (+ gva in-off) mip-tex view mreg 0)
        (nvn-cmd-copy-texture-to-buffer cb mip-tex view mreg (+ gva out-off) 0)))
    ;; MIRROR_Y on T2B (bl-tex 4x2 -> +0x2A000)
    (nvn-cmd-copy-texture-to-buffer cb bl-tex 0 reg (+ gva #x2A000) +nvn-copy-mirror-y+)
    ;; MIRROR_X on T2T (src-tex 4x2 -> dst-tex)
    (nvn-cmd-copy-texture-to-texture cb src-tex 0 reg dst-tex 0 reg +nvn-copy-mirror-x+)
    ;; MIRROR_Z + SetCopyImageStride #x40 on arr-tex (4x2x2)
    (nw32 (+ cb +cb-image-stride+) #x40)
    (nw32 mreg 0) (nw32 (+ mreg 4) 0) (nw32 (+ mreg 8) 0)
    (nw32 (+ mreg 12) 4) (nw32 (+ mreg 16) 2) (nw32 (+ mreg 20) 2)
    (nvn-cmd-copy-buffer-to-texture cb (+ gva #x30000) arr-tex 0 mreg +nvn-copy-mirror-z+)
    (nvn-cmd-copy-texture-to-buffer cb arr-tex 0 mreg (+ gva #x31000) 0)
    (nw32 (+ cb +cb-image-stride+) 0)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)

    (t-check "mip view B2T -> T2B pixels"
             (list (nr32 (+ +t-pool-mem+ #x25000)) (nr32 (+ +t-pool-mem+ #x250FC))
                   (nr32 (+ +t-pool-mem+ #x27000)) (nr32 (+ +t-pool-mem+ #x2703C))
                   (nr32 (+ +t-pool-mem+ #x29000)) (nr32 (+ +t-pool-mem+ #x2900C)))
             '(#xB0000000 #xB000003F #xB1000000 #xB100000F #xB2000000 #xB2000003))
    (t-check "T2B MIRROR_Y pixels"
             (list (nr32 (+ +t-pool-mem+ #x2A000)) (nr32 (+ +t-pool-mem+ #x2A01C)))
             '(#xA0000004 #xA0000003))
    (t-check "T2T MIRROR_X pixels"
             (list (nr32 (+ +t-pool-mem+ #x13000)) (nr32 (+ +t-pool-mem+ #x1301C)))
             '(#xA0000003 #xA0000004))
    (t-check "B2T MIRROR_Z + image stride slices"
             (list (nr32 (+ +t-pool-mem+ #x31000)) (nr32 (+ +t-pool-mem+ #x31040)))
             '(#xC1000000 #xC0000000)))

  ;; 6. WriteTexelsStrided refuses negative row/image strides cleanly
  (nw32 (+ +t-pool-mem+ #x10000) #x77777777)
  (nvn-texture-texels src-tex 0 reg (+ +t-pool-mem+ #x10000) -4 0 1)
  (nvn-texture-texels src-tex 0 reg (+ +t-pool-mem+ #x10000) 0 -16 1)
  (t-check "negative stride texel write ignored" (nr32 (+ +t-pool-mem+ #x12000)) #xA0000000)

  ;; 7. WriteTexelsStrided rejects 64-bit span overflow, CopyBufferToTexture rejects negative copy stride,
  ;; and CallCommands ignores negative count
  (let ((ovreg (+ +t-obj-base+ #x800)))
    (nw32 ovreg 0) (nw32 (+ ovreg 4) 0) (nw32 (+ ovreg 8) 0)
    (nw32 (+ ovreg 12) 4) (nw32 (+ ovreg 16) 2) (nw32 (+ ovreg 20) 20)
    (nvn-texture-texels src-tex 0 ovreg (+ +t-pool-mem+ #x10000) 0 #x1000000000000000 1)
    (t-check "64-bit span overflow texel write ignored" (nr32 (+ +t-pool-mem+ #x12000)) #xA0000000))

  (let ((dma-before *mx-dma-copies*))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-call-commands cb #xFFFFFFFF (+ +t-obj-base+ #x820))
    (nw32 (+ cb +cb-row-stride+) #xFFFFFFF0)
    (nvn-cmd-copy-buffer-to-texture cb (+ gva #x10000) src-tex 0 reg 0)
    (nw32 (+ cb +cb-row-stride+) 0)
    (nw32 (+ cb +cb-image-stride+) #xFFFFFFE0)
    (nvn-cmd-copy-buffer-to-texture cb (+ gva #x10000) src-tex 0 reg 0)
    (nw32 (+ cb +cb-image-stride+) 0)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (t-check "negative copy strides ignored" (- *mx-dma-copies* dma-before) 0)
    (t-check "src-tex unchanged after rejected copies" (nr32 (+ +t-pool-mem+ #x12000)) #xA0000000))

  ;; 8. Wave 6: compressed BC1_RGBA (4x4 blocks, bhp=4 > 1) B2T -> BL -> T2B block-height roundtrip
  (let ((bc-tex (+ +t-obj-base+ #x980))
        (bc-reg (+ +t-obj-base+ #xA00))
        (bc-src (+ +t-pool-mem+ #x34000))
        (bc-dst (+ +t-pool-mem+ #x36000)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb +nvn-tex-target-2d+)
    (nvn-texture-builder-set-size-2d texb 8 8)
    (nvn-texture-builder-set-format texb #x42) ; BC1_RGBA
    (nvn-texture-builder-set-storage texb mp #x35000)
    (nvn-texture-initialize bc-tex texb)
    (nw32 bc-reg 0) (nw32 (+ bc-reg 4) 0) (nw32 (+ bc-reg 8) 0)
    (nw32 (+ bc-reg 12) 8) (nw32 (+ bc-reg 16) 8) (nw32 (+ bc-reg 20) 1)
    (dotimes (i 8) (nw32 (+ bc-src (* 4 i)) (+ #xB0000001 i)))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-copy-buffer-to-texture cb (+ gva #x34000) bc-tex 0 bc-reg 0)
    (nvn-cmd-copy-texture-to-buffer cb bc-tex 0 bc-reg (+ gva #x36000) 0)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (t-check "BC1 8x8 B2T -> BL -> T2B roundtrip words"
             (list (nr32 bc-dst) (nr32 (+ bc-dst 12)) (nr32 (+ bc-dst 16)) (nr32 (+ bc-dst 28)))
             '(#xB0000001 #xB0000004 #xB0000005 #xB0000008)))

  ;; 9. CopyBufferToBuffer & UpdateUniformBuffer null/overflow/bounds clamping guards
  (let ((w0 *nvn-words-written*))
    (nvn-cmd-copy-buffer-to-buffer 0 (+ gva #x10000) (+ gva #x11000) 16 0)
    (nvn-cmd-copy-buffer-to-buffer cb 0 (+ gva #x11000) 16 0)
    (nvn-cmd-copy-buffer-to-buffer cb (+ gva #x10000) 0 16 0)
    (nvn-cmd-copy-buffer-to-buffer cb (+ gva #x10000) (+ gva #x11000) 0 0)
    (nvn-cmd-copy-buffer-to-buffer cb (+ gva #x10000) (+ gva #x11000) #x100000000 0)
    (nvn-cmd-update-uniform-buffer 0 (+ gva #x18000) #x100 0 8 ub-data)
    (nvn-cmd-update-uniform-buffer cb 0 #x100 0 8 ub-data)
    (nvn-cmd-update-uniform-buffer cb (+ gva #x18000) #x100 0 8 0)
    (nvn-cmd-update-uniform-buffer cb (+ gva #x18000) 0 0 8 ub-data)
    (nvn-cmd-update-uniform-buffer cb (+ gva #x18000) #x10 #x10 8 ub-data)
    (t-check "B2B and UBO invalid args emit nothing" (- *nvn-words-written* w0) 0))
  (nw32 (+ +t-pool-mem+ #x1810C) #x00000000)
  (nw32 (+ +t-pool-mem+ #x18110) #x55667788)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-update-uniform-buffer cb (+ gva #x18100) 16 12 16 ub-data)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "UBO update clamped to buffer-size leaves sentinel intact"
           (list (nr32 (+ +t-pool-mem+ #x1810C)) (nr32 (+ +t-pool-mem+ #x18110)))
           '(#xDEADBEEF #x55667788))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
