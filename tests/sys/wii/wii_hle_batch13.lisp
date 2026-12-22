;;;; wii_hle_batch13.lisp - Wii/GC Batch 13: GX copy-span/host-pages/wrap-coord guards, io-unknown saturation, PI +int-acr+.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)

;; 1. isa.gx::copy-span must return 0 for XFB mode when h = 0 or w < 2.
(let ((cs-h0 (isa.gx::copy-span *gx* (ash 1 14) 64 0 0 4))
      (cs-w1 (isa.gx::copy-span *gx* (ash 1 14) 1 4 0 4))
      (cs-ok (isa.gx::copy-span *gx* (ash 1 14) 4 2 0 2)))
  (format t "copy-span: ~D ~D ~D~%" cs-h0 cs-w1 cs-ok))

;; 2. isa.gx:gx-copy-span must return 0 for empty extents (and w < 2 in XFB mode).
(let ((xfb-h0 (isa.gx:gx-copy-span (ash 1 6) 4 0 2))
      (xfb-w0 (isa.gx:gx-copy-span (ash 1 6) 0 4 2))
      (xfb-w1 (isa.gx:gx-copy-span (ash 1 6) 1 4 2))
      (xfb-ok (isa.gx:gx-copy-span (ash 1 6) 4 2 2))
      (tex-w0 (isa.gx:gx-copy-span 4 0 4 2))
      (tex-h0 (isa.gx:gx-copy-span 4 4 0 2))
      (tex-ok (isa.gx:gx-copy-span 4 4 4 2)))
  (format t "gx-copy-span: xfb ~D/~D/~D/~D tex ~D/~D/~D~%"
          xfb-h0 xfb-w0 xfb-w1 xfb-ok tex-w0 tex-h0 tex-ok))

;; 3. isa.gx:gx-host-pages-mark must guard u32 wraparound and cross-region spans.
(let ((pages (isa.gx:fl-host-pages *gx*)))
  (isa.gx:gx-host-pages-mark *gx* #x00001000 #x2000 1)
  (let ((p0 (aref pages 0))
        (p1 (aref pages 1))
        (p2 (aref pages 2))
        (p3 (aref pages 3)))
    (isa.gx:gx-host-pages-mark *gx* #xFFFFF000 #x2000 1)
    (let ((pw (aref pages 0)))
      (isa.gx:gx-host-pages-mark *gx* #x017FF000 #x10000000 1)
      (let ((px1 (aref pages 6143))
            (px2 (aref pages 6144)))
        (isa.gx:gx-host-pages-mark *gx* #x10001000 #x2000 1)
        (let ((m2-1 (aref pages 6145))
              (m2-2 (aref pages 6146)))
          (isa.gx:gx-host-pages-mark *gx* #x00001000 #x2000 0)
          (format t "gx-host-pages-mark: mem1 ~D/~D/~D/~D wrap ~D xreg ~D/~D mem2 ~D/~D dec ~D/~D~%"
                  p0 p1 p2 p3 pw px1 px2 m2-1 m2-2 (aref pages 1) (aref pages 2)))))))

;; 4. isa.gx::wrap-coord must return 0 when n = 0 instead of dividing by zero / underflowing.
(let ((c0 (isa.gx::wrap-coord 5 0 0))
      (c1 (isa.gx::wrap-coord 5 0 1))
      (c2 (isa.gx::wrap-coord 5 0 2))
      (cr (isa.gx::wrap-coord 5 4 1))
      (cm (isa.gx::wrap-coord 5 4 2)))
  (format t "wrap-coord: n0 ~D/~D/~D r ~D m ~D~%" c0 c1 c2 cr cm))

;; 5. io-unknown must saturate *io-unknown-count* at #xFFFFFFFF rather than wrapping u32.
(let ((saved-cnt *io-unknown-count*)
      (saved-v *fmt-verbose*))
  (setq *fmt-verbose* 0)
  (setq *io-unknown-count* #xFFFFFFFF)
  (io-unknown +dev-pi+ #xFC 32 0 0)
  (let ((sat *io-unknown-count*))
    (setq *io-unknown-count* saved-cnt)
    (setq *fmt-verbose* saved-v)
    (format t "io-unknown-sat: ~8,'0X~%" sat)))

;; 6. pi-write32 clearing +int-acr+ preserves +rsw-up+.
(pi-set +int-acr+ 1)
(pi-write32 #x00 +int-acr+)
(format t "pi-acr-clear: rsw ~D~%" (if (/= (logand *pi-cause* +rsw-up+) 0) 1 0))

(format t "hle-batch13: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
