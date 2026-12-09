;;;; copy.lisp - NVN copies and inline uniform buffer updates, writing Maxwell DMA, 2D and 3D methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_copy.c, src/isa/sm53/dma.lisp and
;;;; src/isa/sm53/blit.lisp ([SCARLETNX], [OPENGPUDOC] clb0b5.h, cl902d.h, clb197.h).

(in-package :sys.nx.nvn)

;;; ---- CopyBufferToBuffer -> Maxwell DMA (subchannel 4) ------------------------------------------------------

(defun nvn-cmd-copy-buffer-to-buffer (cb src dst size flags)
  (declare (type (unsigned-byte 64) cb src dst size) (type (unsigned-byte 32) flags) (ignore flags))
  (when (> size 0)
    (nvn-emit-inc cb +nvn-sub-dma+ (mxr :dma offset-in-upper) 4)
    (nvn-emit-word cb (ldb (byte 8 32) src))
    (nvn-emit-word cb (ldb (byte 32 0) src))
    (nvn-emit-word cb (ldb (byte 8 32) dst))
    (nvn-emit-word cb (ldb (byte 32 0) dst))
    (nvn-emit-2 cb +nvn-sub-dma+ (mxr :dma line-length-in) (wrap 32 size) 1)
    (nvn-emit-1 cb +nvn-sub-dma+ (mxr :dma launch-dma)
                (mxw :dma launch-dma
                     (data-transfer-type non-pipelined)
                     (src-memory-layout pitch)
                     (dst-memory-layout pitch)
                     (multi-line-enable false))))
  nil)

;;; ---- CopyBufferToTexture & CopyTextureToBuffer & CopyTextureToTexture helpers ------------------------------

(defun nvn-copy-pitch (cb row-bytes)
  "the buffer's bytes from a row to the next: CB's copy row stride (SetCopyRowStride, cmdstate.lisp) when it is
   above 0, else the rows packed (ROW-BYTES)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) row-bytes))
  (let ((s (nr32 (+ cb +cb-row-stride+))))
    (declare (type (unsigned-byte 32) s))
    (if (and (> s 0) (< s #x80000000)) s row-bytes)))

(defun nvn-copy-image-stride (cb row-bytes rows)
  "the buffer's bytes from a slice to the next: CB's copy image stride (SetCopyImageStride) when above 0, else
   ROW-BYTES * ROWS"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) row-bytes rows))
  (let ((s (nr32 (+ cb +cb-image-stride+))))
    (declare (type (unsigned-byte 32) s))
    (if (and (> s 0) (< s #x80000000)) s (* row-bytes rows))))

(defun nvn-copy-raw-2d-fmt (bpb)
  "byte-preserving Maxwell 2D format code for BPB bytes per element/block (1, 2, 4, 8, 16), else 0"
  (declare (type (unsigned-byte 32) bpb))
  (case bpb
    (1 #xF3)
    (2 #xEE)
    (4 #xD5)
    (8 #xC6)
    (16 #xC2)
    (otherwise 0)))

(defun nvn-copy-bl-addr (base-gva level-off layer layer-sz)
  "slice/layer base address in a texture's storage"
  (declare (type (unsigned-byte 64) base-gva level-off layer-sz) (type (unsigned-byte 32) layer))
  (+ base-gva level-off (* layer layer-sz)))

(defun nvn-copy-tex-plane (tex view region)
  "resolve TEX, optional NVNtextureView VIEW and NVNcopyRegion REGION at level/block granularity;
   returns (values base-gva is-3d linear pitch bpb uw uh ld lbh level-off layer-sz base-layer fmt ux uy rz urw urh rd)"
  (declare (type (unsigned-byte 64) tex view region))
  (let* ((w (max 1 (nr32 (+ tex +tex-width+))))
         (h (max 1 (nr32 (+ tex +tex-height+))))
         (d (max 1 (nr32 (+ tex +tex-depth+))))
         (fmt (nr32 (+ tex +tex-format+)))
         (tflags (nr32 (+ tex +tex-flags+)))
         (tstride (nr32 (+ tex +tex-stride+)))
         (tbits (nr8 (+ tex +tex-bits+)))
         (orig-target (nr32 (+ tex +tex-target+)))
         (base-gva (nr64 (+ tex +tex-gpu+)))
         (vs (if (= view 0) 0 (nr8 view)))
         (level (if (logbitp 0 vs) (nr8 (+ view 2)) 0))
         (base-layer (if (logbitp 1 vs) (nr16 (+ view 6)) 0))
         (eff-fmt (if (logbitp 2 vs) (nr16 (+ view 4)) fmt))
         (eff-target (if (logbitp 3 vs) (nr8 (+ view 1)) orig-target))
         (rx (sext 32 (nr32 region)))
         (ry (sext 32 (nr32 (+ region 4))))
         (rz (max 0 (sext 32 (nr32 (+ region 8)))))
         (rw (sext 32 (nr32 (+ region 12))))
         (rh (sext 32 (nr32 (+ region 16))))
         (rd (sext 32 (nr32 (+ region 20)))))
    (declare (type (unsigned-byte 32) w h d fmt tflags tstride tbits orig-target level base-layer eff-fmt eff-target)
             (type (unsigned-byte 8) vs)
             (type (unsigned-byte 64) base-gva)
             (type (signed-byte 32) rx ry rz rw rh rd))
    (when (= eff-target +nvn-tex-target-1d-array+)
      (let ((y ry) (hc rh))
        (setq ry 0 rz (max 0 y) rh 1 rd hc)))
    (let* ((lw (max 1 (ash w (- level))))
           (lh (max 1 (ash h (- level))))
           (is-3d (= orig-target +nvn-tex-target-3d+))
           (ld (if is-3d (max 1 (ash d (- level))) 1))
           (linear (= (nvn-tex-linear-p tflags) 1))
           (bwh (nvn-tex-block-wh eff-fmt))
           (bw (ldb (byte 8 0) bwh))
           (bhp (ldb (byte 8 8) bwh))
           (bpb (nvn-tex-block-bytes eff-fmt))
           (uw (max 1 (floor (+ lw bw -1) bw)))
           (uh (max 1 (floor (+ lh bhp -1) bhp)))
           (lbh (nvn-tex-bh tbits h))
           (pitch (nvn-tex-pitch eff-fmt tflags tstride lw))
           (level-off (nvn-tex-level-offset fmt tflags tbits w h level))
           (layer-sz (nvn-tex-layer-size fmt tflags tstride tbits w h))
           (ux (floor (max 0 rx) bw))
           (uy (floor (max 0 ry) bhp))
           (urw (if (> rw 0) (floor (+ rw bw -1) bw) 0))
           (urh (if (> rh 0) (floor (+ rh bhp -1) bhp) 0)))
      (declare (type (unsigned-byte 32) lw lh ld bwh bw bhp bpb uw uh lbh pitch base-layer)
               (type (unsigned-byte 64) level-off layer-sz)
               (type (signed-byte 32) ux uy urw urh))
      (loop while (and (> lbh 0) (<= uh (ash 8 (- lbh 1)))) do (setq lbh (- lbh 1)))
      (values base-gva is-3d linear pitch bpb uw uh ld lbh level-off layer-sz base-layer eff-fmt
              ux uy rz urw urh (max 0 rd)))))

(defun nvn-copy-emit-2d-surface (cb base-reg format linear bh depth layer pitch w h gva)
  "emit 10 consecutive Maxwell 2D destination or source surface methods starting at BASE-REG"
  (declare (type (unsigned-byte 64) cb gva)
           (type (unsigned-byte 32) base-reg format bh depth layer pitch w h))
  (nvn-emit-inc cb +nvn-sub-2d+ base-reg 10)
  (nvn-emit-word cb format)
  (nvn-emit-word cb (if linear (mxv :2d set-dst-memory-layout v pitch)
                        (mxv :2d set-dst-memory-layout v blocklinear)))
  (nvn-emit-word cb (ash bh 4))
  (nvn-emit-word cb depth)
  (nvn-emit-word cb layer)
  (nvn-emit-word cb pitch)
  (nvn-emit-word cb w)
  (nvn-emit-word cb h)
  (nvn-emit-word cb (ldb (byte 8 32) gva))
  (nvn-emit-word cb (ldb (byte 32 0) gva))
  nil)

(defun nvn-copy-emit-2d (cb sfmt slin sbh sd sl spitch sw sh sgva sx sy srw srh
                            dfmt dlin dbh dd dl dpitch dw dh dgva dx dy drw drh flags)
  "emit one Maxwell 2D blit with mirror-X/Y and optional bilinear filter"
  (declare (type (unsigned-byte 64) cb sgva dgva)
           (type (unsigned-byte 32) sfmt sbh sd sl spitch sw sh sx sy srw srh
                 dfmt dbh dd dl dpitch dw dh dx dy drw drh flags))
  (let* ((mir-x (/= (logand flags +nvn-copy-mirror-x+) 0))
         (mir-y (/= (logand flags +nvn-copy-mirror-y+) 0))
         (du0 (floor (ash (wrap 64 srw) 32) drw))
         (dv0 (floor (ash (wrap 64 srh) 32) drh))
         (du (if mir-x (wrap 64 (- du0)) du0))
         (dv (if mir-y (wrap 64 (- dv0)) dv0))
         (sx0 (if mir-x (+ sx srw) sx))
         (sy0 (if mir-y (+ sy srh) sy)))
    (declare (type (unsigned-byte 64) du0 dv0 du dv)
             (type (unsigned-byte 32) sx0 sy0))
    (nvn-emit-imm cb +nvn-sub-2d+ (mxr :2d set-operation) (mxv :2d set-operation v srccopy))
    (nvn-copy-emit-2d-surface cb (mxr :2d set-dst-format) dfmt dlin dbh dd dl dpitch dw dh dgva)
    (nvn-copy-emit-2d-surface cb (mxr :2d set-src-format) sfmt slin sbh sd sl spitch sw sh sgva)
    (nvn-emit-imm cb +nvn-sub-2d+ (mxr :2d set-pixels-from-memory-sample-mode)
                  (if (/= (logand flags +nvn-copy-linear-filter+) 0)
                      (mxw :2d set-pixels-from-memory-sample-mode (origin center) (filter bilinear))
                      (mxw :2d set-pixels-from-memory-sample-mode (origin center) (filter point))))
    (nvn-emit-inc cb +nvn-sub-2d+ (mxr :2d set-pixels-from-memory-dst-x0) 12)
    (nvn-emit-word cb dx)
    (nvn-emit-word cb dy)
    (nvn-emit-word cb drw)
    (nvn-emit-word cb drh)
    (nvn-emit-word cb (ldb (byte 32 0) du))
    (nvn-emit-word cb (ldb (byte 32 32) du))
    (nvn-emit-word cb (ldb (byte 32 0) dv))
    (nvn-emit-word cb (ldb (byte 32 32) dv))
    (nvn-emit-word cb 0)
    (nvn-emit-word cb sx0)
    (nvn-emit-word cb 0)
    (nvn-emit-word cb sy0))
  nil)

(defun nvn-copy-emit-dma-slice (cb to-tex-p buf-gva buf-pitch tex-gva tex-pitch bpb linear lbh
                                   uw uh td tl ux uy row-bytes rows flip-buf-y-p)
  "emit one DMA copy between linear buffer BUF-GVA and linear or block-linear texture slice TEX-GVA"
  (declare (type (unsigned-byte 64) cb buf-gva tex-gva)
           (type (unsigned-byte 32) buf-pitch tex-pitch bpb lbh uw uh td tl ux uy row-bytes rows))
  (let* ((b-off (if flip-buf-y-p (* (- rows 1) buf-pitch) 0))
         (b-gva (+ buf-gva b-off))
         (b-pitch (if flip-buf-y-p (wrap 32 (- buf-pitch)) buf-pitch))
         (t-gva (if linear (+ tex-gva (* uy tex-pitch) (* ux bpb)) tex-gva))
         (in-gva (if to-tex-p b-gva t-gva))
         (out-gva (if to-tex-p t-gva b-gva))
         (in-pitch (if to-tex-p b-pitch tex-pitch))
         (out-pitch (if to-tex-p tex-pitch b-pitch)))
    (declare (type (unsigned-byte 64) b-off b-gva t-gva in-gva out-gva)
             (type (unsigned-byte 32) b-pitch in-pitch out-pitch))
    (nvn-emit-inc cb +nvn-sub-dma+ (mxr :dma offset-in-upper) 8)
    (nvn-emit-word cb (ldb (byte 8 32) in-gva))
    (nvn-emit-word cb (ldb (byte 32 0) in-gva))
    (nvn-emit-word cb (ldb (byte 8 32) out-gva))
    (nvn-emit-word cb (ldb (byte 32 0) out-gva))
    (nvn-emit-word cb in-pitch)
    (nvn-emit-word cb out-pitch)
    (nvn-emit-word cb row-bytes)
    (nvn-emit-word cb rows)
    (if linear
        (nvn-emit-1 cb +nvn-sub-dma+ (mxr :dma launch-dma)
                    (mxw :dma launch-dma
                         (data-transfer-type non-pipelined)
                         (src-memory-layout pitch)
                         (dst-memory-layout pitch)
                         (multi-line-enable true)))
        (progn
          (nvn-emit-inc cb +nvn-sub-dma+
                        (if to-tex-p (mxr :dma set-dst-block-size) (mxr :dma set-src-block-size)) 6)
          (nvn-emit-word cb (ash lbh 4))
          (nvn-emit-word cb (* uw bpb))
          (nvn-emit-word cb uh)
          (nvn-emit-word cb td)
          (nvn-emit-word cb tl)
          (nvn-emit-word cb (logior (logand (* ux bpb) #xFFFF) (ash (logand uy #xFFFF) 16)))
          (nvn-emit-1 cb +nvn-sub-dma+ (mxr :dma launch-dma)
                      (if to-tex-p
                          (mxw :dma launch-dma
                               (data-transfer-type non-pipelined)
                               (src-memory-layout pitch)
                               (dst-memory-layout blocklinear)
                               (multi-line-enable true))
                          (mxw :dma launch-dma
                               (data-transfer-type non-pipelined)
                               (src-memory-layout blocklinear)
                               (dst-memory-layout pitch)
                               (multi-line-enable true)))))))
  nil)

(defun nvn-cmd-copy-buf-tex (cb tex view region buf flags to-tex-p)
  "shared CopyBufferToTexture (TO-TEX-P = t) and CopyTextureToBuffer (TO-TEX-P = nil)"
  (declare (type (unsigned-byte 64) cb tex view region buf) (type (unsigned-byte 32) flags))
  (when (and (/= cb 0) (/= tex 0) (/= region 0) (/= buf 0))
    (multiple-value-bind (base-gva is-3d linear pitch bpb uw uh ld lbh level-off layer-sz base-layer eff-fmt
                          ux uy rz urw urh rd)
        (nvn-copy-tex-plane tex view region)
      (declare (type (unsigned-byte 64) base-gva level-off layer-sz)
               (type (unsigned-byte 32) pitch bpb uw uh ld lbh base-layer eff-fmt)
               (type (signed-byte 32) ux uy rz urw urh rd)
               (ignore eff-fmt))
      (when (and (/= base-gva 0) (> urw 0) (> urh 0) (> rd 0))
        (let* ((row-bytes (* urw bpb))
               (buf-pitch (nvn-copy-pitch cb row-bytes))
               (slice-bytes (nvn-copy-image-stride cb buf-pitch urh))
               (mir-x (/= (logand flags +nvn-copy-mirror-x+) 0))
               (mir-y (/= (logand flags +nvn-copy-mirror-y+) 0))
               (mir-z (/= (logand flags +nvn-copy-mirror-z+) 0))
               (fmt-2d (nvn-copy-raw-2d-fmt bpb))
               (use-2d (and mir-x (/= fmt-2d 0))))
          (declare (type (unsigned-byte 32) row-bytes buf-pitch slice-bytes fmt-2d))
          (dotimes (slice rd)
            (let* ((buf-gva (+ buf (* slice slice-bytes)))
                   (tslice (+ rz (if mir-z (- rd 1 slice) slice)))
                   (tex-base (if is-3d
                                 (if linear
                                     (nvn-copy-bl-addr base-gva level-off tslice layer-sz)
                                     (+ base-gva level-off))
                                 (nvn-copy-bl-addr base-gva level-off (+ base-layer tslice) layer-sz)))
                   (td (if (and is-3d (not linear)) ld 1))
                   (tl (if (and is-3d (not linear)) tslice 0)))
              (declare (type (unsigned-byte 64) buf-gva tex-base)
                       (type (unsigned-byte 32) tslice td tl))
              (if use-2d
                  (if to-tex-p
                      (nvn-copy-emit-2d cb fmt-2d t 0 1 0 buf-pitch urw urh buf-gva 0 0 urw urh
                                        fmt-2d linear lbh td tl pitch uw uh tex-base ux uy urw urh flags)
                      (let ((s-gva (if (and is-3d (not linear) (> tl 0))
                                       (+ tex-base (* tl (mx-bl-size (* uw bpb) uh 1 lbh 0)))
                                       tex-base)))
                        (declare (type (unsigned-byte 64) s-gva))
                        (nvn-copy-emit-2d cb fmt-2d linear lbh 1 0 pitch uw uh s-gva ux uy urw urh
                                          fmt-2d t 0 1 0 buf-pitch urw urh buf-gva 0 0 urw urh flags)))
                  (nvn-copy-emit-dma-slice cb to-tex-p buf-gva buf-pitch tex-base
                                           (if linear pitch row-bytes) bpb linear lbh
                                           uw uh td tl ux uy row-bytes urh mir-y))))))))
  nil)

(defun nvn-cmd-copy-buffer-to-texture (cb src dst-tex dst-view dst-region flags)
  (declare (type (unsigned-byte 64) cb src dst-tex dst-view dst-region) (type (unsigned-byte 32) flags))
  (nvn-cmd-copy-buf-tex cb dst-tex dst-view dst-region src flags t))

(defun nvn-cmd-copy-texture-to-buffer (cb src-tex src-view src-region dst flags)
  (declare (type (unsigned-byte 64) cb src-tex src-view src-region dst) (type (unsigned-byte 32) flags))
  (nvn-cmd-copy-buf-tex cb src-tex src-view src-region dst flags nil))

;;; ---- CopyTextureToTexture -> Fermi 2D (subchannel 3) -------------------------------------------------------

(defun nvn-cmd-copy-texture-to-texture (cb src-tex src-view src-region dst-tex dst-view dst-region flags)
  "blit region SRC-REGION of SRC-TEX (or SRC-VIEW) into DST-REGION of DST-TEX (or DST-VIEW) via Maxwell's 2D engine"
  (declare (type (unsigned-byte 64) cb src-tex src-view src-region dst-tex dst-view dst-region)
           (type (unsigned-byte 32) flags))
  (when (and (/= cb 0) (/= src-tex 0) (/= src-region 0) (/= dst-tex 0) (/= dst-region 0))
    (multiple-value-bind (s-base s-3d s-lin s-pitch s-bpb s-uw s-uh s-ld s-lbh s-lvl-off s-lay-sz s-base-l s-fmt
                          sx sy sz sw sh sd)
        (nvn-copy-tex-plane src-tex src-view src-region)
      (declare (type (unsigned-byte 64) s-base s-lvl-off s-lay-sz)
               (type (unsigned-byte 32) s-pitch s-bpb s-uw s-uh s-ld s-lbh s-base-l s-fmt)
               (type (signed-byte 32) sx sy sz sw sh sd)
               (ignore s-ld))
      (multiple-value-bind (d-base d-3d d-lin d-pitch d-bpb d-uw d-uh d-ld d-lbh d-lvl-off d-lay-sz d-base-l d-fmt
                            dx dy dz dw dh dd)
          (nvn-copy-tex-plane dst-tex dst-view dst-region)
        (declare (type (unsigned-byte 64) d-base d-lvl-off d-lay-sz)
                 (type (unsigned-byte 32) d-pitch d-bpb d-uw d-uh d-ld d-lbh d-base-l d-fmt)
                 (type (signed-byte 32) dx dy dz dw dh dd))
        (when (and (/= s-base 0) (/= d-base 0) (> sw 0) (> sh 0) (> sd 0) (> dw 0) (> dh 0) (> dd 0))
          (let* ((sc (nvn-fmt-color s-fmt))
                 (dc (nvn-fmt-color d-fmt))
                 (sfmt (if (and (or (= sc 0) (= dc 0)) (= s-bpb d-bpb)) (nvn-copy-raw-2d-fmt s-bpb) sc))
                 (dfmt (if (and (or (= sc 0) (= dc 0)) (= s-bpb d-bpb)) (nvn-copy-raw-2d-fmt d-bpb) dc))
                 (mir-z (/= (logand flags +nvn-copy-mirror-z+) 0)))
            (declare (type (unsigned-byte 32) sc dc sfmt dfmt))
            (when (and (/= sfmt 0) (/= dfmt 0))
              (dotimes (slice dd)
                (let* ((idx (if (= sd dd) slice (floor (* slice sd) dd)))
                       (ss (+ sz (if mir-z (- sd 1 idx) idx)))
                       (ds (+ dz slice))
                       (sgva (if s-3d
                                 (if s-lin
                                     (nvn-copy-bl-addr s-base s-lvl-off ss s-lay-sz)
                                     (+ s-base s-lvl-off (* ss (mx-bl-size (* s-uw s-bpb) s-uh 1 s-lbh 0))))
                                 (nvn-copy-bl-addr s-base s-lvl-off (+ s-base-l ss) s-lay-sz)))
                       (dgva (if (and d-3d (not d-lin))
                                 (+ d-base d-lvl-off)
                                 (nvn-copy-bl-addr d-base d-lvl-off
                                                   (if d-3d ds (+ d-base-l ds)) d-lay-sz)))
                       (dl-depth (if (and d-3d (not d-lin)) d-ld 1))
                       (dl-layer (if (and d-3d (not d-lin)) ds 0)))
                  (declare (type (unsigned-byte 32) idx ss ds dl-depth dl-layer)
                           (type (unsigned-byte 64) sgva dgva))
                  (nvn-copy-emit-2d cb sfmt s-lin s-lbh 1 0 s-pitch s-uw s-uh sgva sx sy sw sh
                                    dfmt d-lin d-lbh dl-depth dl-layer d-pitch d-uw d-uh dgva dx dy dw dh
                                    flags)))))))))
  nil)

;;; ---- UpdateUniformBuffer -> 3D LOAD_CONSTANT_BUFFER --------------------------------------------------------

(defun nvn-cmd-update-uniform-buffer (cb buffer buffer-size update-offset update-size data)
  "inline constant buffer update via 3D SET_CONSTANT_BUFFER_SELECTOR + LOAD_CONSTANT_BUFFER"
  (declare (type (unsigned-byte 64) cb buffer buffer-size update-offset update-size data))
  (let* ((words (ash (wrap 32 update-size) -2))
         (aligned (logand (+ (wrap 32 buffer-size) 255) (lognot 255)))
         (done 0))
    (declare (type (unsigned-byte 32) words aligned done))
    (when (> words 0)
      (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
      (nvn-emit-word cb aligned)
      (nvn-emit-word cb (ldb (byte 8 32) buffer))
      (nvn-emit-word cb (ldb (byte 32 0) buffer))
      (nvn-emit-word cb (wrap 32 update-offset))
      (loop while (< done words)
            do (let ((chunk (min 16 (- words done))))
                 (declare (type (unsigned-byte 32) chunk))
                 (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) chunk)
                 (dotimes (i chunk)
                   (nvn-emit-word cb (nr32 (+ data (* 4 (+ done i))))))
                 (setq done (+ done chunk))))))
  nil)
