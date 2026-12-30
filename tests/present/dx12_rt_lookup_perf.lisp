;;;; dx12_rt_lookup_perf.lisp - Deterministic RT-lookup performance regression test (exact, sub-rect crop, format alias, 2D-array slice copy, feedback snapshot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Records host_dx12p_* calls into *present-dx12-trace* and asserts exact deterministic budgets for GPU rect/slice
;;;; copies, zero GPU waits, zero CPU readbacks, and zero upload bytes across all RT-lookup paths.

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun trace-count (op)
  (let ((n 0))
    (dolist (e *present-dx12-trace* n)
      (when (and (consp e) (equal (car e) op))
        (incf n)))))

(defun dx12-rt-lookup-perf-main ()
  (let* ((p *present*)
         (g (make-gfx))
         (s *dx12gfx*)
         (rgba8 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))
         (rgba8-srgb (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB"))
         (d32f (dx12-value "DXGI_FORMAT_D32_FLOAT"))
         (r32f (dx12-value "DXGI_FORMAT_R32_FLOAT"))
         (d16 (dx12-value "DXGI_FORMAT_D16_UNORM"))
         (r16 (dx12-value "DXGI_FORMAT_R16_UNORM"))
         (hits 0))
    (present-open 1920 1080 2)
    (present-frame p)
    (rtcache-reset)
    (present-dx12gfx-reset s)
    (let ((up0 (pr-upload p)))
      ;; Seed active render targets in rtcache:
      ;;   slot 0: 1920x1080 RGBA8_UNORM colour RT at #x10000000
      ;;   slot 1: 1920x1080 D32_FLOAT depth RT at #x20000000
      ;;   slot 2: 1024x1024 D16_UNORM depth RT at #x28000000
      ;;   slots 3..6: 4-slice 512x512 D32_FLOAT cascaded shadow RTs at #x30000000 + s * #x100000
      (let ((rt-col (present-target 1920 1080 rgba8))
            (rt-d32 (present-target 1920 1080 d32f))
            (rt-d16 (present-target 1024 1024 d16))
            (rt-s0  (present-target 512 512 d32f))
            (rt-s1  (present-target 512 512 d32f))
            (rt-s2  (present-target 512 512 d32f))
            (rt-s3  (present-target 512 512 d32f)))
        (rtcache-record 0 rt-col 1 #x10000000 1920 1080 rgba8 #xD5 0 7680 0 (* 1920 1080 4) 0)
        (rtcache-record 1 rt-d32 1 #x20000000 1920 1080 d32f  #x0A 0 7680 0 (* 1920 1080 4) 1)
        (rtcache-record 2 rt-d16 1 #x28000000 1024 1024 d16   #x13 0 2048 0 (* 1024 1024 2) 1)
        (rtcache-record 3 rt-s0  1 #x30000000  512  512 d32f  #x0A 0 2048 0 (* 512 512 4) 1)
        (rtcache-record 4 rt-s1  1 #x30100000  512  512 d32f  #x0A 0 2048 0 (* 512 512 4) 1)
        (rtcache-record 5 rt-s2  1 #x30200000  512  512 d32f  #x0A 0 2048 0 (* 512 512 4) 1)
        (rtcache-record 6 rt-s3  1 #x30300000  512  512 d32f  #x0A 0 2048 0 (* 512 512 4) 1)
        (rtcache-mark-dirty rt-col)
        (rtcache-mark-dirty rt-d32)
        (rtcache-mark-dirty rt-d16)
        (rtcache-mark-dirty rt-s0)
        (rtcache-mark-dirty rt-s1)
        (rtcache-mark-dirty rt-s2)
        (rtcache-mark-dirty rt-s3)

        ;; Enable deterministic DX12 presenter call tracing
        (setq *present-dx12-trace* (list :start))

        ;; 1. Exact 2D RT lookup (non-attached) -> direct RT hit, 0 GPU copies
        (let ((img (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 1 nil nil rgba8 0 s)))
          (check "exact 2D RT hit" img rt-col)
          (check "exact 2D RT zero rect copies" (trace-count "copy-image-rect") 0)
          (incf hits))

        ;; 2. Format-aliased RT lookups:
        ;;    - Color sRGB/UNORM sibling must take the snapshot path (preserving sRGB conversion on typed RT)
        ;;    - Depth aliases (D32_FLOAT->R32_FLOAT, D16_UNORM->R16_UNORM) take direct RT with 0 copies
        (let ((img-srgb (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 1 nil nil rgba8-srgb 0 s))
              (img-r32  (present-dx12gfx-rt-lookup p g #x20000000 1920 1080 1 1 1 nil nil r32f 0 s))
              (img-r16  (present-dx12gfx-rt-lookup p g #x28000000 1024 1024 1 1 1 nil nil r16 0 s)))
          (check "sRGB/UNORM alias takes snapshot path" (and (/= img-srgb 0) (/= img-srgb rt-col)) t)
          (check "D32_FLOAT->R32_FLOAT alias RT hit" img-r32 rt-d32)
          (check "D16_UNORM->R16_UNORM alias RT hit" img-r16 rt-d16)
          (check "sRGB snapshot 1 copy, depth aliases 0 copies" (trace-count "copy-image-rect") 1)
          (incf hits 3))

        ;; 3. Sub-rect RT crop (1280x720 inside 1920x1080 RT):
        ;;    first sample copies once on GPU; repeat sample while write-gen unchanged copies 0 times;
        ;;    marking RT dirty bumps write-gen and triggers exactly 1 refresh copy.
        (let ((crop1 (present-dx12gfx-rt-lookup p g #x10000000 1280 720 1 1 1 nil nil rgba8 0 s))
              (crop2 (present-dx12gfx-rt-lookup p g #x10000000 1280 720 1 1 1 nil nil rgba8 0 s)))
          (check "sub-rect crop1 hit" (/= crop1 0) t)
          (check "sub-rect crop2 reuses same image" crop2 crop1)
          (check "sub-rect crop memoized to +1 GPU copy (total 2)" (trace-count "copy-image-rect") 2)
          (rtcache-mark-dirty rt-col)
          (let ((crop3 (present-dx12gfx-rt-lookup p g #x10000000 1280 720 1 1 1 nil nil rgba8 0 s)))
            (check "sub-rect crop3 reuses slot after dirty" crop3 crop1)
            (check "sub-rect crop3 refreshes with +1 GPU copy (total 3)" (trace-count "copy-image-rect") 3))
          (incf hits 3))

        ;; 4. Attached feedback RT snapshot: reuses snapshot within same barrier epoch,
        ;;    and refreshes with a fresh GPU copy after rtcache-texture-barrier.
        (setf (gfx-ref g color-target count) 1
              (gfx-ref g color-target 0 format) rgba8
              (gfx-ref g attachment 0 address) #x10000000
              (gfx-ref g attachment 0 view) (host-dx12p-image-view rt-col))
        (let ((fb1 (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 1 nil nil rgba8 0 s))
              (fb2 (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 1 nil nil rgba8 0 s)))
          (check "attached feedback snap1 hit" (and (/= fb1 0) (/= fb1 rt-col)) t)
          (check "attached feedback snap2 reuses slot" fb2 fb1)
          (check "attached feedback reuses within epoch (total 4)" (trace-count "copy-image-rect") 4)
          (rtcache-texture-barrier)
          (let ((fb3 (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 1 nil nil rgba8 0 s)))
            (check "attached feedback snap3 reuses slot after barrier" fb3 fb1)
            (check "attached feedback refreshes after barrier (total 5)" (trace-count "copy-image-rect") 5))
          (incf hits 3))
        (setf (gfx-ref g color-target count) 0
              (gfx-ref g color-target 0 format) 0
              (gfx-ref g attachment 0 address) 0
              (gfx-ref g attachment 0 view) 0)

        ;; 5. All-slices-RT 2D-array GPU slice copy (4 cascaded shadow slices):
        ;;    first sample copies 4 slices; repeat sample copies 0; dirtying 1 slice refreshes 4 slices;
        ;;    5-slice request (missing 5th slice) cleanly misses (returns 0).
        (let ((arr1 (present-dx12gfx-rt-lookup p g #x30000000 512 512 1 4 1 nil nil r32f #x100000 s))
              (arr2 (present-dx12gfx-rt-lookup p g #x30000000 512 512 1 4 1 nil nil r32f #x100000 s)))
          (check "2D-array 4-slice RT hit" (/= arr1 0) t)
          (check "2D-array repeat reuses same array image" arr2 arr1)
          (check "2D-array memoized to 4 slice copies" (trace-count "copy-image-slice") 4)
          (rtcache-mark-dirty rt-s2)
          (let ((arr3 (present-dx12gfx-rt-lookup p g #x30000000 512 512 1 4 1 nil nil r32f #x100000 s)))
            (check "2D-array refreshes on slice dirty" arr3 arr1)
            (check "2D-array dirty refresh copies 4 slices (total 8)" (trace-count "copy-image-slice") 8))
          (check "2D-array with missing 5th slice misses cleanly"
                 (present-dx12gfx-rt-lookup p g #x30000000 512 512 1 5 1 nil nil r32f #x100000 s) 0)
          (incf hits 3))

        ;; 6. All-mips-RT multi-mip GPU assembly (4-level mipchain 512->256->128->64):
        ;;    first lookup copies 4 mips on GPU; repeat copies 0; dirty mip 2 refreshes 4 mips;
        ;;    partial chain (missing mip 4) or unpopulated mip-offs misses cleanly.
        (let ((rt-m0 (present-target 512 512 rgba8))
              (rt-m1 (present-target 256 256 rgba8))
              (rt-m2 (present-target 128 128 rgba8))
              (rt-m3 (present-target  64  64 rgba8)))
          (rtcache-record 7  rt-m0 1 #x40000000 512 512 rgba8 #xD5 0 2048 0 (* 512 512 4) 0)
          (rtcache-record 8  rt-m1 1 #x40100000 256 256 rgba8 #xD5 0 1024 0 (* 256 256 4) 0)
          (rtcache-record 9  rt-m2 1 #x40140000 128 128 rgba8 #xD5 0  512 0 (* 128 128 4) 0)
          (rtcache-record 10 rt-m3 1 #x40150000  64  64 rgba8 #xD5 0  256 0 (*  64  64 4) 0)
          (rtcache-mark-dirty rt-m0)
          (rtcache-mark-dirty rt-m1)
          (rtcache-mark-dirty rt-m2)
          (rtcache-mark-dirty rt-m3)
          (gfx-rt-mip-offs-reset)
          (gfx-rt-mip-offs-set 0 0)
          (gfx-rt-mip-offs-set 1 #x100000)
          (gfx-rt-mip-offs-set 2 #x140000)
          (gfx-rt-mip-offs-set 3 #x150000)
          (let ((mip1 (present-dx12gfx-rt-lookup p g #x40000000 512 512 1 1 4 nil nil rgba8 0 s))
                (mip2 (present-dx12gfx-rt-lookup p g #x40000000 512 512 1 1 4 nil nil rgba8 0 s)))
            (check "multi-mip 4-level RT hit" (/= mip1 0) t)
            (check "multi-mip repeat reuses same mipchain image" mip2 mip1)
            (check "multi-mip memoized to 4 mip copies" (trace-count "copy-image-mip") 4)
            (rtcache-mark-dirty rt-m2)
            (let ((mip3 (present-dx12gfx-rt-lookup p g #x40000000 512 512 1 1 4 nil nil rgba8 0 s)))
              (check "multi-mip refreshes on mip dirty" mip3 mip1)
              (check "multi-mip dirty refresh copies 4 mips (total 8)" (trace-count "copy-image-mip") 8))
            (gfx-rt-mip-offs-set 4 #x154000)
            (let ((mip4 (present-dx12gfx-rt-lookup p g #x40000000 512 512 1 1 5 nil nil rgba8 0 s)))
              (check "multi-mip with unrendered 5th tail level still hits GPU RT" (/= mip4 0) t)
              (check "partial-mip copies 4 active mips (total 12)" (trace-count "copy-image-mip") 12))
            (incf hits 4)))

        ;; 7. Multi-mip texture without mip-offs must miss cleanly
        (gfx-rt-mip-offs-reset)
        (check "eff-levels=4 without mip-offs misses RT lookup cleanly"
               (present-dx12gfx-rt-lookup p g #x10000000 1920 1080 1 1 4 nil nil rgba8 0 s) 0)

        ;; 8. 2D-array multi-mip RT chain (2 slices x 2 mips)
        (let ((abase #x60000000)
              (astride #x200000))
          (dotimes (sl 2)
            (let* ((sb (+ abase (* sl astride)))
                   (m0 (present-target 256 256 d16))
                   (m1 (present-target 128 128 d16)))
              (rtcache-record (+ 11 (* sl 2)) m0 1 (+ sb #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
              (rtcache-record (+ 12 (* sl 2)) m1 1 (+ sb #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
              (rtcache-mark-dirty m0)
              (rtcache-mark-dirty m1)))
          (gfx-rt-mip-offs-reset)
          (gfx-rt-mip-offs-set 0 #x00000)
          (gfx-rt-mip-offs-set 1 #x20000)
          (let* ((a1 (present-dx12gfx-rt-lookup p g abase 256 256 1 2 2 nil nil r16 astride s))
                 (a2 (present-dx12gfx-rt-lookup p g abase 256 256 1 2 2 nil nil r16 astride s)))
            (check "2D-array 2x2 multi-mip RT hit" (/= a1 0) t)
            (check "2D-array 2x2 repeat reuses image" a2 a1)
            (check "2D-array 2x2 memoized to +4 mip copies (total 16)" (trace-count "copy-image-mip") 16)
            (incf hits 2)))

        ;; 9. Cubemap multi-mip RT chain (6 faces x 2 mips, is-cube=t)
        (let ((cbase #x70000000)
              (cstride #x20000))
          (dotimes (f 6)
            (let* ((fb (+ cbase (* f cstride)))
                   (m0 (present-target 64 64 rgba8))
                   (m1 (present-target 32 32 rgba8)))
              (rtcache-record (+ 15 (* f 2)) m0 1 (+ fb #x0000) 64 64 rgba8 #xD5 0 256 0 #x4000 0)
              (rtcache-record (+ 16 (* f 2)) m1 1 (+ fb #x4000) 32 32 rgba8 #xD5 0 128 0 #x1000 0)
              (rtcache-mark-dirty m0)
              (rtcache-mark-dirty m1)))
          (gfx-rt-mip-offs-reset)
          (gfx-rt-mip-offs-set 0 #x0000)
          (gfx-rt-mip-offs-set 1 #x4000)
          (let* ((c1 (present-dx12gfx-rt-lookup p g cbase 64 64 1 6 2 nil t rgba8 cstride s))
                 (c2 (present-dx12gfx-rt-lookup p g cbase 64 64 1 6 2 nil t rgba8 cstride s)))
            (check "cubemap 6x2 multi-mip RT hit" (/= c1 0) t)
            (check "cubemap 6x2 repeat reuses image" c2 c1)
            (check "cubemap 6x2 memoized to +12 mip copies (total 28)" (trace-count "copy-image-mip") 28)
            (incf hits 2)))

        ;; 10. Hybrid 2D-array RT overlay onto existing texcache image (Layer 0 active RT, Layer 1 guest memory)
        (let* ((hbase #x80000000)
               (hstride #x200000)
               (hsize (* 2 hstride))
               (hm0 (present-target 256 256 d16))
               (hm1 (present-target 128 128 d16))
               (htex (host-dx12p-texture 256 256 1 2 2 d16 0)))
          (rtcache-record 27 hm0 1 (+ hbase #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
          (rtcache-record 28 hm1 1 (+ hbase #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
          (rtcache-mark-dirty hm0)
          (rtcache-mark-dirty hm1)
          (gfx-rt-mip-offs-reset)
          (gfx-rt-mip-offs-set 0 #x00000)
          (gfx-rt-mip-offs-set 1 #x20000)
          ;; Read-only probe on uncached texture must not allocate a texcache entry.
          (let ((cnt0 (tcx-count *texcache*)))
            (check "hybrid RT overlay misses cleanly when texture is uncached"
                   (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
            (check "hybrid RT overlay read-only probe does not allocate" (tcx-count *texcache*) cnt0))
          (let ((slot (texcache-find hbase #x18167 256 256 1 2 0 1 512 hsize)))
            (texcache-set-image slot htex)
            (texcache-uploaded slot)
            (texcache-clear-dirty slot)
            (check "hybrid 2-layer with missing layer 1 misses pure RT lookup"
                   (present-dx12gfx-rt-lookup p g hbase 256 256 1 2 2 nil nil d16 hstride s) 0)
            (let* ((ov1 (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0))
                   (ov2 (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0)))
              (check "hybrid RT overlay hits existing texcache image" ov1 htex)
              (check "hybrid RT overlay repeat reuses image" ov2 htex)
              (check "hybrid RT overlay memoized to +2 mip copies (total 30)" (trace-count "copy-image-mip") 30)
              ;; Dirty non-RT layer 1 -> bail; simulate CPU re-upload clearing rt-gen -> next overlay must re-copy!
              (texcache-mark-dirty slot (+ hbase hstride) (+ hbase hstride #x1000))
              (check "hybrid RT overlay misses cleanly when non-RT layer 1 is dirty"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
              (texcache-uploaded slot)
              (texcache-clear-dirty slot)
              (check "texcache-uploaded clears rt-gen" (texcache-rt-gen slot) 0)
              (check "hybrid RT overlay re-copies after CPU re-upload fallback"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) htex)
              (check "hybrid RT overlay re-copy adds +2 mip copies (total 32)" (trace-count "copy-image-mip") 32)
              ;; Non-zero look-gen recheck:
              ;; (1) Without guest-bytes-hash hook (returns 0), bails cleanly when due, hits when not due.
              (texcache-reset-clean slot 5)
              (check "hybrid RT overlay bails when non-zero look-gen is due without hash hook"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 6) 0)
              (check "hybrid RT overlay hits when non-zero look-gen is not yet due"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 5) htex)
              ;; (2) With guest-bytes-hash hook:
              ;;     - Unseeded (prev == 0) on a due recheck MUST bail (never accept unverified RAM).
              ;;     - Seeding on a guaranteed-clean (not-due) hit records nonrt-hash; subsequent due frames
              ;;       with unchanged non-RT bytes pass & advance texcache-note-clean; mutated bytes bail.
              ;;     - RT/non-RT subset swap never collides because (sl, lv, addr, len) are mixed into hash.
              ;;     - 100%-RT skips recheck & clears nonrt-hash so Hybrid->100%-RT->Hybrid never reuses stale hash.
              (let ((fake-nonrt-val #x1122334455667788)
                    (hash-calls 0))
                (setf (symbol-function 'present-guest-bytes-hash)
                      (lambda (addr bytes)
                        (declare (ignore addr bytes))
                        (incf hash-calls)
                        fake-nonrt-val))
                (texcache-set-nonrt-hash slot 0)
                (texcache-reset-clean slot 5)
                (check "hybrid RT overlay bails on due recheck when nonrt-hash is unseeded (prev=0)"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 6) 0)
                ;; Not-due hit (gen=5 < check-serial=6) seeds nonrt-hash at guaranteed-clean point.
                (check "hybrid RT overlay seeds nonrt-hash on not-due hit"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 5) htex)
                (check "hybrid RT overlay seeded nonrt-hash is non-zero" (/= (texcache-nonrt-hash slot) 0) t)
                (check "hybrid RT overlay passes non-RT rehash on first due frame"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 6) htex)
                (check "hybrid RT overlay advances clean streak after first non-RT rehash"
                       (aref (tcx-clean *texcache*) slot) 1)
                (check "hybrid RT overlay passes non-RT rehash on second due frame"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 7) htex)
                (check "hybrid RT overlay advances clean streak on second due frame"
                       (aref (tcx-clean *texcache*) slot) 2)
                ;; Mutate non-RT guest memory without dirty bit -> must bail on next due frame.
                (setq fake-nonrt-val #x99AABBCCDDEEFF01)
                (check "hybrid RT overlay bails when non-RT guest bytes mutate on recheck"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 8) 0)
                (setq fake-nonrt-val #x1122334455667788)
                ;; RT/non-RT subset swap (Layer 0 CPU / Layer 1 RT) with identical byte hash must still bail.
                (let ((hm-l1m0 (present-target 256 256 d16))
                      (hm-l1m1 (present-target 128 128 d16)))
                  (rtcache-clear-slot *rtcache* 27)
                  (rtcache-clear-slot *rtcache* 28)
                  (rtcache-record 32 hm-l1m0 1 (+ hbase hstride #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
                  (rtcache-record 33 hm-l1m1 1 (+ hbase hstride #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
                  (check "hybrid RT overlay detects RT/non-RT subset swap on due recheck"
                         (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 8) 0)
                  ;; Restore Layer 0 RTs -> now 100%-RT (all 4 subresources active RTs).
                  (rtcache-record 27 hm0 1 (+ hbase #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
                  (rtcache-record 28 hm1 1 (+ hbase #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
                  (let ((hc-before hash-calls))
                    (texcache-reset-clean slot 5)
                    (check "100%-RT overlay hits even when look-gen is past check-serial"
                           (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 99) htex)
                    (check "100%-RT overlay skips guest-bytes-hash completely" (- hash-calls hc-before) 0)
                    (check "100%-RT overlay clears nonrt-hash" (texcache-nonrt-hash slot) 0))
                  (rtcache-clear-slot *rtcache* 32)
                  (rtcache-clear-slot *rtcache* 33)
                  ;; Hybrid->100%-RT->Hybrid: cleared nonrt-hash forces due recheck to bail cleanly.
                  (check "Hybrid->100%-RT->Hybrid bails on due recheck without stale hash"
                         (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 99) 0)
                  ;; Catch #2: Hybrid (clean >= 4) -> 100%-RT -> Hybrid on a NOT-DUE look-gen.
                  ;; Advance clean streak to 4 at frame 10 -> check-serial pushed to frame 12.
                  (texcache-reset-clean slot (ash 10 32))
                  (dotimes (k 4) (texcache-note-clean slot (ash 10 32)))
                  (check "Hybrid clean>=4 makes frame 11 not-due before 100%-RT"
                         (texcache-needs-recheck-p slot (ash 11 32)) 0)
                  (rtcache-record 32 hm-l1m0 1 (+ hbase hstride #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
                  (rtcache-record 33 hm-l1m1 1 (+ hbase hstride #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
                  (check "100%-RT overlay hits on not-due frame 11"
                         (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride (ash 11 32)) htex)
                  (check "100%-RT overlay resets check-serial to 0" (texcache-check-serial slot) 0)
                  (check "100%-RT overlay resets clean streak to 0" (aref (tcx-clean *texcache*) slot) 0)
                  (rtcache-clear-slot *rtcache* 32)
                  (rtcache-clear-slot *rtcache* 33)
                  (setq fake-nonrt-val #xDEADBEEF12345678)
                  (check "Hybrid after 100%-RT immediately sees needs-recheck-p=1 on formerly not-due frame 11"
                         (texcache-needs-recheck-p slot (ash 11 32)) 1)
                  (check "Hybrid->100%-RT->Hybrid bails on formerly not-due frame 11 instead of re-seeding"
                         (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride (ash 11 32)) 0)
                  (check "Hybrid->100%-RT->Hybrid bail leaves nonrt-hash at 0" (texcache-nonrt-hash slot) 0)
                  (setq fake-nonrt-val #x1122334455667788))
                ;; Real-world lifecycle: full upload -> texcache-seed-nonrt-hash -> next frame (gen+1, DUE!) HITS!
                (texcache-uploaded slot)
                (texcache-clear-dirty slot)
                (texcache-reset-clean slot 10)
                (check "texcache-seed-nonrt-hash seeds after full upload"
                       (/= (texcache-seed-nonrt-hash slot hbase d16 256 256 2 2 hstride hsize
                                                     *gfx-rt-mip-offs* (gfx-rt-mip-offs-count)) 0) t)
                (check "hybrid RT overlay hits on next frame (DUE gen+1) after upload seed"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 11) htex)
                (check "hybrid RT overlay advances clean streak after upload-seeded DUE hit"
                       (aref (tcx-clean *texcache*) slot) 1)
                ;; Catch #1 & #3: partial upload no-seed, clean-recheck seeding, and >4MiB skip-upload no-seed.
                (let ((orig-up (symbol-function 'present-texture-upload)))
                  (setf (symbol-function 'present-texture-upload)
                        (lambda (pp ii ww hh dd ll lv fm dk st)
                          (declare (ignore pp ww hh dd ll lv fm dk st))
                          (texcache-uploaded ii)
                          (values 1 0)))
                  ;; Watched partial upload (existing image + tight dirty range + ws/=0) must NOT seed nonrt-hash.
                  (texcache-wrote hbase #x1000)
                  (texcache-mark-dirty slot hbase (+ hbase #x1000))
                  (let ((orig-wprep (symbol-function 'texcache-wmem-prepare-upload)))
                    (unwind-protect
                        (progn
                          (setf (symbol-function 'texcache-wmem-prepare-upload)
                                (lambda (ii gg ss pp) (declare (ignore ii gg ss pp)) 1))
                          (multiple-value-bind (pimg pmade)
                              (present-dx12gfx-tex-cache-upload p hbase #x18167 256 256 1 2 2 0 1 512 hsize
                                                                1 d16 0 0 #xCAFE nil identity s 20 hstride)
                            (check "partial upload returns cached image and made=1" (list pimg pmade) (list htex 1))
                            (check "partial upload leaves nonrt-hash at 0 (no seed)" (texcache-nonrt-hash slot) 0)))
                      (setf (symbol-function 'texcache-wmem-prepare-upload) orig-wprep)))
                  ;; Regular clean recheck (texcache-recheck-hash match on <=4MiB) seeds unseeded nonrt-hash.
                  (multiple-value-bind (rimg rmade)
                      (present-dx12gfx-tex-cache-upload p hbase #x18167 256 256 1 2 2 0 1 512 hsize
                                                        1 d16 0 0 #xCAFE nil identity s 21 hstride)
                    (check "clean recheck hit returns cached image and made=0" (list rimg rmade) (list htex 0))
                    (check "clean recheck match seeds unseeded nonrt-hash" (/= (texcache-nonrt-hash slot) 0) t))
                  ;; Bounded RT-only dirty mark preserves nonrt-hash so due recheck verifies nh==prev and HITS;
                  ;; non-RT RAM mutation still bails; non-RT dirty mark still bails; full invalidation zeroes nonrt-hash.
                  (let ((nh-rt (texcache-nonrt-hash slot)))
                    (texcache-mark-dirty slot hbase (+ hbase #x1000))
                    (unless (= (texcache-nonrt-hash slot) nh-rt)
                      (error "dx12 RT-only texcache-mark-dirty cleared nonrt-hash"))
                    (unless (= (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 23) htex)
                      (error "dx12 hybrid RT overlay bailed after RT-only dirty mark on due recheck"))
                    (texcache-mark-dirty slot hbase (+ hbase #x1000))
                    (let ((saved-val fake-nonrt-val))
                      (setq fake-nonrt-val #x5566778899AABBCC)
                      (unless (= (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 24) 0)
                        (error "dx12 hybrid RT overlay did not bail on non-RT RAM mutation after RT-only dirty mark"))
                      (setq fake-nonrt-val saved-val))
                    (texcache-clear-dirty slot)
                    (texcache-mark-dirty slot (+ hbase hstride) (+ hbase hstride #x1000))
                    (unless (= (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 24) 0)
                      (error "dx12 hybrid RT overlay did not bail on non-RT texcache-mark-dirty overlap"))
                    (texcache-mark-dirty slot 0 #xFFFFFFFFFFFFFFFF)
                    (unless (= (texcache-nonrt-hash slot) 0)
                      (error "dx12 full texcache-mark-dirty did not zero nonrt-hash"))
                    (texcache-clear-dirty slot))
                  ;; > 16 MiB (+texcache-recheck-max-bytes+, here 18 MiB) empty-dirty skip-upload must NOT seed nonrt-hash (unverified bytes).
                  (let* ((big-base #x92000000)
                         (big-stride #x900000)
                         (big-size (* 2 big-stride))
                         (big-slot (texcache-find big-base #x18167 256 256 1 1 0 1 512 big-size)))
                    (texcache-set-image big-slot htex)
                    (texcache-uploaded big-slot)
                    (texcache-clear-dirty big-slot)
                    (rtcache-record 34 hm0 1 big-base 256 256 d16 #x13 0 512 0 #x20000 1)
                    (texcache-wrote big-base #x1000)
                    (multiple-value-bind (bimg bmade)
                        (present-dx12gfx-tex-cache-upload p big-base #x18167 256 256 1 2 1 0 1 512 big-size
                                                          1 d16 0 0 #xBEEF nil identity s 22 big-stride)
                      (check ">4MiB empty-dirty skip-upload returns cached image and made=0" (list bimg bmade) (list htex 0))
                      (check ">4MiB empty-dirty skip-upload leaves nonrt-hash at 0" (texcache-nonrt-hash big-slot) 0))
                    (rtcache-clear-slot *rtcache* 34))
                  (setf (symbol-function 'present-texture-upload) orig-up))
                (setf (symbol-function 'present-guest-bytes-hash)
                      (lambda (addr bytes) (declare (ignore addr bytes)) 0)))
              ;; texcache-wrote with empty dirty range must bail cleanly.
              (texcache-wrote (+ hbase hstride) #x1000)
              (check "hybrid RT overlay bails on texcache-wrote with empty dirty range"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
              (texcache-uploaded slot)
              (texcache-clear-dirty slot)
              ;; RT eviction/epoch recycling with same handle & write-gen=0 must force re-copy.
              (check "hybrid RT overlay primes rt-gen before epoch recycle"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) htex)
              (let ((c-before (trace-count "copy-image-mip")))
                (rtcache-record 27 hm0 1 (+ hbase #x00000) 256 256 d16 #x13 0 512 0 #x20000 1)
                (check "hybrid RT overlay re-copies after RT epoch recycle"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) htex)
                (check "hybrid RT overlay epoch recycle adds +2 mip copies"
                       (- (trace-count "copy-image-mip") c-before) 2))
              ;; *texcache-all-due* = 1 must bail to normal revalidation path.
              (setq *texcache-all-due* 1)
              (check "hybrid RT overlay bails when *texcache-all-due* is set"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
              (setq *texcache-all-due* 0)
              ;; 10a. Layer 1 active RT in a mismatched format (RGBA8 vs D16) -> must refuse overlay.
              (let ((hm-bad (present-target 256 256 rgba8)))
                (rtcache-record 29 hm-bad 1 (+ hbase hstride) 256 256 rgba8 #x25 0 1024 0 #x40000 0)
                (check "hybrid RT overlay refuses mismatched-format RT on layer 1"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
                (rtcache-clear-slot *rtcache* 29))
              ;; 10b. Layer 0 mip 0 is active RT, mip 1 is non-RT and dirtied by CPU -> must refuse overlay.
              (rtcache-clear-slot *rtcache* 28)
              (texcache-mark-dirty slot (+ hbase #x20000) (+ hbase #x21000))
              (check "hybrid RT overlay refuses when non-RT mip 1 is dirtied by CPU"
                     (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
              (texcache-clear-dirty slot)
              (rtcache-record 28 hm1 1 (+ hbase #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
              ;; 10c. Interior overlapping RT not at a (layer, level) boundary:
              ;; clean unattached interior RT in non-RT Layer 1 is coherent with guest RAM (allowed),
              ;; while dirty, color-attached, depth-attached (active-depth-only = nil), or
              ;; matched-RT-overlapping interior RTs must all refuse overlay.
              (let ((hm-int (present-target 64 64 d16))
                    (int-l1 (+ hbase hstride #x1000))
                    (int-l0 (+ hbase #x1000)))
                (rtcache-record 30 hm-int 1 int-l1 64 64 d16 #x13 0 128 0 #x4000 1)
                (check "hybrid RT overlay allows clean unattached interior RT in non-RT layer 1"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) htex)
                (rtcache-mark-dirty hm-int)
                (check "hybrid RT overlay refuses dirty interior RT in layer 1"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
                (rtcache-record 30 hm-int 1 int-l1 64 64 d16 #x13 0 128 0 #x4000 1)
                (setf (gfx-ref g color-target count) 1
                      (gfx-ref g attachment 0 address) int-l1
                      (gfx-ref g color-target 0 format) #x13)
                (check "hybrid RT overlay refuses color-attached interior RT"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
                (setf (gfx-ref g color-target count) 0
                      (gfx-ref g attachment 0 address) 0
                      (gfx-ref g color-target 0 format) 0
                      (gfx-ref g depth-attachment address) int-l1
                      (gfx-ref g depth-target format) #x13
                      (gfx-ref g depth test) 0
                      (gfx-ref g depth write) 0
                      (gfx-ref g stencil test) 0)
                (check "hybrid RT overlay refuses depth-attached interior RT (inactive depth)"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
                (setf (gfx-ref g depth-attachment address) 0
                      (gfx-ref g depth-target format) 0)
                ;; Interior RT overlapping matched RT hm0 must refuse even when clean (incl. after writeback),
                ;; and must preserve tcx-dirty-lo/hi without clearing it.
                (rtcache-record 30 hm-int 1 int-l0 64 64 d16 #x13 0 128 0 #x4000 1)
                (rtcache-mark-dirty hm-int)
                (rtcache-finish-writeback 30 int-l0 nil)
                (texcache-mark-dirty slot int-l0 (+ int-l0 #x4000))
                (check "hybrid RT overlay refuses interior RT overlapping matched RT hm0"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) 0)
                (check "hybrid RT overlay refusal preserves tcx-dirty-lo/hi"
                       (list (aref (tcx-dirty-lo *texcache*) slot) (aref (tcx-dirty-hi *texcache*) slot))
                       (list int-l0 (+ int-l0 #x4000)))
                (texcache-clear-dirty slot)
                (rtcache-clear-slot *rtcache* 30)
                ;; Covered zombie dirty RT eviction on full clear (DX12 parity)
                (let ((z-in (+ hbase #x2000))
                      (z-part (+ hbase #x1E000))
                      (z-att (+ hbase #x4000))
                      (zi (present-target 64 64 d16))
                      (zp (present-target 64 64 d16))
                      (za (present-target 64 64 d16)))
                  (rtcache-record 35 zi 1 z-in 64 64 d16 #x13 0 128 0 #x2000 1)
                  (rtcache-mark-dirty zi)
                  (rtcache-record 36 zp 1 z-part 64 64 d16 #x13 0 128 0 #x4000 1)
                  (rtcache-mark-dirty zp)
                  (rtcache-record 37 za 1 z-att 64 64 d16 #x13 0 128 0 #x2000 1)
                  (rtcache-mark-dirty za)
                  (setf (gfx-ref g depth-attachment address) z-att
                        (gfx-ref g depth-target format) #x13)
                  (unless (= (rtcache-evict-covered g hm0 #x2000 2) 0)
                    (error "dx12 rtcache-evict-covered evicted outside cleared-span"))
                  (unless (and (= (rtcache-evict-covered g hm0 0 2) 1)
                               (= (aref (rtc-image *rtcache*) 35) 0)
                               (= (aref (rtc-dirty *rtcache*) 35) 0)
                               (= (aref (rtc-image *rtcache*) 36) zp)
                               (= (aref (rtc-image *rtcache*) 37) za))
                    (error "dx12 rtcache-evict-covered containment/attached check failed"))
                  (setf (gfx-ref g depth-attachment address) 0
                        (gfx-ref g depth-target format) 0)
                  (rtcache-clear-slot *rtcache* 36)
                  (rtcache-clear-slot *rtcache* 37)
                  (setf (gfx-ref g clear write-mask) #xF
                        (gfx-ref g clear stencil-mask) #xFF)
                  (unless (and (= (rtcache-full-color-clear-p g 0 0 256 256 256 256) 1)
                               (= (rtcache-full-color-clear-p g 0 0 128 256 256 256) 0)
                               (= (rtcache-full-depth-clear-p g 2 0 0 0 256 256 256 256) 1)
                               (= (rtcache-full-depth-clear-p g 2 1 0 0 256 256 256 256) 0)
                               (= (rtcache-full-depth-clear-p g 6 1 0 0 256 256 256 256) 1))
                    (error "dx12 full-clear predicate check failed"))
                  ;; Verify rtcache-dims rejects 128x128 clear on a 256x256 RT inside a 128x128 pass
                  (multiple-value-bind (rw rh) (rtcache-dims hm0)
                    (unless (and (= rw 256) (= rh 256)
                                 (= (rtcache-full-color-clear-p g 0 0 128 128 rw rh) 0)
                                 (= (rtcache-full-depth-clear-p g 2 0 0 0 128 128 rw rh) 0))
                      (error "dx12 rtcache-dims partial-pass clear refusal failed")))))
              ;; 10d. Attached non-layer-0 RT flags *texcache-rt-ov-attached* and keeps rt-gen 0.
              (let ((hm-l1 (present-target 256 256 d16)))
                (rtcache-record 31 hm-l1 1 (+ hbase hstride) 256 256 d16 #x13 0 512 0 #x20000 1)
                (setf (gfx-ref g color-target count) 1
                      (gfx-ref g attachment 0 address) (+ hbase hstride)
                      (gfx-ref g color-target 0 format) #x13)
                (check "hybrid RT overlay hits with attached layer 1 RT"
                       (present-dx12gfx-rt-overlay-tex p g hbase #x18167 256 256 1 2 2 0 1 512 hsize d16 hstride 0) htex)
                (check "hybrid RT overlay flags attached non-layer-0 RT" *texcache-rt-ov-attached* 1)
                (check "hybrid RT overlay leaves rt-gen 0 when any slice is attached" (texcache-rt-gen slot) 0)
                (setf (gfx-ref g color-target count) 0
                      (gfx-ref g attachment 0 address) 0
                      (gfx-ref g color-target 0 format) 0)
                (rtcache-clear-slot *rtcache* 31))
              (incf hits 7))))

        ;; Deterministic performance-counter budget assertions
        (let ((rect-copies (trace-count "copy-image-rect"))
              (slice-copies (trace-count "copy-image-slice"))
              (mip-copies (trace-count "copy-image-mip"))
              (waits (trace-count "wait"))
              (readbacks (trace-count "read-image-rect"))
              (upload-bytes (- (pr-upload p) up0)))
          (setq *present-dx12-trace* nil)
          (check "zero upload bytes across all RT-lookup paths" upload-bytes 0)
          (check "zero GPU waits across all RT-lookup paths" waits 0)
          (check "zero CPU readbacks across all RT-lookup paths" readbacks 0)
          (format t "perf: rt_hits=~D rect_copies=~D slice_copies=~D mip_copies=~D upload_bytes=~D waits=~D readbacks=~D~%"
                  hits rect-copies slice-copies mip-copies upload-bytes waits readbacks)
          ;; 11. Silent-on-pass checks for single-layer multi-mip (layers=1, levels=3) and 6-face cubemap (layers=6, levels=1)
          ;;     hybrid RT overlay + dirty non-RT mip refusal.
          (let* ((mbase #x90000000)
                 (msize #x18000)
                 (mtex (host-dx12p-texture 128 128 1 1 3 rgba8 0))
                 (m1-rt (present-target 64 64 rgba8))
                 (mslot (texcache-find mbase #x18116 128 128 1 3 0 1 512 msize)))
            (texcache-set-image mslot mtex)
            (texcache-uploaded mslot)
            (texcache-clear-dirty mslot)
            (gfx-rt-mip-offs-reset)
            (gfx-rt-mip-offs-set 0 0)
            (gfx-rt-mip-offs-set 1 #x10000)
            (gfx-rt-mip-offs-set 2 #x14000)
            (rtcache-record 40 m1-rt 1 (+ mbase #x10000) 64 64 rgba8 #x25 0 256 0 #x4000 0)
            (setq *present-dx12-trace* (list :start))
            (let ((got (present-dx12gfx-rt-overlay-tex p g mbase #x18116 128 128 1 1 3 0 1 512 msize rgba8 msize 0)))
              (unless (and (= got mtex) (= (trace-count "copy-image-mip") 1) (= (trace-count "wait") 0))
                (error "dx12_rt_lookup_perf: single-layer multi-mip hybrid RT overlay failed (got=~D mip=~D w=~D)"
                       got (trace-count "copy-image-mip") (trace-count "wait"))))
            (texcache-mark-dirty mslot mbase (+ mbase #x1000))
            (unless (= (present-dx12gfx-rt-overlay-tex p g mbase #x18116 128 128 1 1 3 0 1 512 msize rgba8 msize 0) 0)
              (error "dx12_rt_lookup_perf: dirty non-RT mip 0 should refuse overlay"))
            (texcache-clear-dirty mslot)
            (rtcache-clear-slot *rtcache* 40))
          (let* ((cbase #x92000000)
                 (cstride #x4000)
                 (csize (* 6 cstride))
                 (ctex (host-dx12p-texture 64 64 1 6 1 rgba8 0))
                 (cf0 (present-target 64 64 rgba8))
                 (cf3 (present-target 64 64 rgba8))
                 (cslot (texcache-find cbase #x18116 64 64 1 1 0 #x201 256 csize)))
            (texcache-set-image cslot ctex)
            (texcache-uploaded cslot)
            (texcache-clear-dirty cslot)
            (gfx-rt-mip-offs-reset)
            (rtcache-record 41 cf0 1 cbase 64 64 rgba8 #x25 0 256 0 #x4000 0)
            (rtcache-record 42 cf3 1 (+ cbase (* 3 cstride)) 64 64 rgba8 #x25 0 256 0 #x4000 0)
            (setq *present-dx12-trace* (list :start))
            (let ((got (present-dx12gfx-rt-overlay-tex p g cbase #x18116 64 64 1 6 1 0 #x201 256 csize rgba8 cstride 0)))
              (unless (and (= got ctex) (= (trace-count "copy-image-mip") 2) (= (trace-count "wait") 0))
                (error "dx12_rt_lookup_perf: 6-face cubemap hybrid RT overlay failed (got=~D ctex=~D cf0=~D cf3=~D mip=~D w=~D)"
                       got ctex cf0 cf3 (trace-count "copy-image-mip") (trace-count "wait"))))
            (rtcache-clear-slot *rtcache* 41)
            (rtcache-clear-slot *rtcache* 42))
          ;; Depth-as-color format aliasing in DX12 hybrid RT overlay (D16->R16, D32F->R32F, D16->R32F reject)
          (let* ((dbase #x93000000)
                 (dstride #x28000)
                 (dsize (* 2 dstride))
                 (r16 (dx12-value "DXGI_FORMAT_R16_UNORM"))
                 (r32f (dx12-value "DXGI_FORMAT_R32_FLOAT"))
                 (d32f (dx12-value "DXGI_FORMAT_D32_FLOAT"))
                 (dtex16 (host-dx12p-texture 256 256 1 2 2 r16 0))
                 (dtex32 (host-dx12p-texture 256 256 1 2 2 r32f 0))
                 (dm0 (present-target 256 256 d16))
                 (dm1 (present-target 128 128 d16))
                 (dslot16 (texcache-find dbase #x18167 256 256 1 2 0 1 512 dsize))
                 (dslot32 (texcache-find dbase #x18138 256 256 1 2 0 1 1024 dsize)))
            (texcache-set-image dslot16 dtex16)
            (texcache-uploaded dslot16)
            (texcache-clear-dirty dslot16)
            (texcache-set-image dslot32 dtex32)
            (texcache-uploaded dslot32)
            (texcache-clear-dirty dslot32)
            (gfx-rt-mip-offs-reset)
            (gfx-rt-mip-offs-set 0 0)
            (gfx-rt-mip-offs-set 1 #x20000)
            (rtcache-record 43 dm0 1 dbase 256 256 d16 #x13 0 512 0 #x20000 1)
            (rtcache-record 44 dm1 1 (+ dbase #x20000) 128 128 d16 #x13 0 256 0 #x8000 1)
            (setq *present-dx12-trace* (list :start))
            (let ((got16 (present-dx12gfx-rt-overlay-tex p g dbase #x18167 256 256 1 2 2 0 1 512 dsize r16 dstride 0)))
              (unless (and (= got16 dtex16) (= (trace-count "copy-image-mip") 2) (= (trace-count "wait") 0)
                           (= (aref *texcache-rt-ov-alias* 0) 1) (= (aref *texcache-rt-ov-alias* 1) 1))
                (error "dx12_rt_lookup_perf: D16->R16 hybrid RT overlay failed (got=~D mip=~D w=~D)"
                       got16 (trace-count "copy-image-mip") (trace-count "wait"))))
            (unless (= (present-dx12gfx-rt-overlay-tex p g dbase #x18138 256 256 1 2 2 0 1 1024 dsize r32f dstride 0) 0)
              (error "dx12_rt_lookup_perf: D16->R32F hybrid RT overlay should refuse"))
            (let ((dm0f (present-target 256 256 d32f))
                  (dm1f (present-target 128 128 d32f)))
              (rtcache-record 43 dm0f 1 dbase 256 256 d32f #x14 0 1024 0 #x20000 1)
              (rtcache-record 44 dm1f 1 (+ dbase #x20000) 128 128 d32f #x14 0 512 0 #x8000 1)
              (setq *present-dx12-trace* (list :start))
              (let ((got32 (present-dx12gfx-rt-overlay-tex p g dbase #x18138 256 256 1 2 2 0 1 1024 dsize r32f dstride 0)))
                (unless (and (= got32 dtex32) (= (trace-count "copy-image-mip") 2) (= (trace-count "wait") 0)
                             (= (aref *texcache-rt-ov-alias* 0) 1))
                  (error "dx12_rt_lookup_perf: D32F->R32F hybrid RT overlay failed (got=~D mip=~D)"
                         got32 (trace-count "copy-image-mip")))))
            (rtcache-clear-slot *rtcache* 43)
            (rtcache-clear-slot *rtcache* 44))
          ;; Compressed 3D texture slices composed from block-sized 2D RTs (BC1/BC4 8B + BC7/ASTC 16B)
          (let* ((bc1 (dx12-value "DXGI_FORMAT_BC1_UNORM"))
                 (bc7 (dx12-value "DXGI_FORMAT_BC7_UNORM"))
                 (rg32ui (dx12-value "DXGI_FORMAT_R32G32_UINT"))
                 (rgba16ui (dx12-value "DXGI_FORMAT_R16G16B16A16_UINT"))
                 (rgba32ui (dx12-value "DXGI_FORMAT_R32G32B32A32_UINT"))
                 (bl-lay (gfx-code texture-layout block-linear))
                 (lin-lay (gfx-code texture-layout linear))
                 ;; 64x64x2 BC1 (4x4, 8B/block) -> 16x16 blocks, rowb=128 (2 GOBs), blocks_y=2 (lbh=0, lbd=0) -> slab=2*2*512=2048
                 (cbase1 #xA0000000)
                 (csize1 4096)
                 (ctex1 (host-dx12p-texture 64 64 2 1 1 bc1 2))
                 (cslot1 (texcache-find cbase1 #x18201 64 64 2 1 bl-lay 1 0 csize1))
                 (crt0 (present-target 16 16 rg32ui))
                 (crt1 (present-target 16 16 rgba16ui))
                 ;; 32x32x2 BC7 (4x4, 16B/block) -> 8x8 blocks, rowb=128 (2 GOBs), blocks_y=1 (lbh=0, lbd=0) -> slab=2*1*512=1024
                 (cbase7 #xA1000000)
                 (csize7 2048)
                 (ctex7 (host-dx12p-texture 32 32 2 1 1 bc7 2))
                 (cslot7 (texcache-find cbase7 #x18207 32 32 2 1 bl-lay 1 0 csize7))
                 (crt70 (present-target 8 8 rgba32ui))
                 (crt71 (present-target 8 8 rgba32ui))
                 (crt-small (present-target 4 4 rgba32ui)))
            (texcache-set-image cslot1 ctex1)
            (texcache-uploaded cslot1)
            (texcache-clear-dirty cslot1)
            (texcache-set-image cslot7 ctex7)
            (texcache-uploaded cslot7)
            (texcache-clear-dirty cslot7)
            ;; BC1 8B/block: slice 0 as RG32UI, slice 1 as RGBA16UI (depth-p = 0 for colour RTs)
            (rtcache-record 45 crt0 1 cbase1 16 16 rg32ui #x20 bl-lay 0 0 2048 0)
            (rtcache-record 46 crt1 1 (+ cbase1 2048) 16 16 rgba16ui #x21 bl-lay 0 0 2048 0)
            (setq *present-dx12-trace* (list :start))
            (let ((got1 (present-dx12gfx-rt-3d-comp-overlay p g cbase1 #x18201 64 64 2 1 4 4 8 0 0 bl-lay 1 0 csize1 bc1 0)))
              (unless (and (= got1 ctex1) (= (trace-count "copy-image-mip") 2) (= (trace-count "wait") 0)
                           (= (aref *texcache-rt-ov-w* 0) 16) (= (aref *texcache-rt-ov-h* 0) 16)
                           (= (aref *texcache-rt-ov-sub* 0) 0) (= (aref *texcache-rt-ov-sub* 1) 256)
                           (= (aref *texcache-rt-ov-alias* 0) 2) (= (aref *texcache-rt-ov-alias* 1) 2))
                (error "dx12_rt_lookup_perf: BC1 3D compressed RT slice overlay failed (got=~D mip=~D)"
                       got1 (trace-count "copy-image-mip"))))
            ;; BC7 16B/block: slice 0 & 1 as RGBA32UI (depth-p = 0)
            (rtcache-record 47 crt70 1 cbase7 8 8 rgba32ui #x22 bl-lay 0 0 1024 0)
            (rtcache-record 48 crt71 1 (+ cbase7 1024) 8 8 rgba32ui #x22 bl-lay 0 0 1024 0)
            (setq *present-dx12-trace* (list :start))
            (let ((got7 (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0)))
              (unless (and (= got7 ctex7) (= (trace-count "copy-image-mip") 2) (= (trace-count "wait") 0)
                           (= (aref *texcache-rt-ov-w* 0) 8) (= (aref *texcache-rt-ov-h* 0) 8)
                           (= (aref *texcache-rt-ov-sub* 1) 256))
                (error "dx12_rt_lookup_perf: BC7 3D compressed RT slice overlay failed (got=~D mip=~D)"
                       got7 (trace-count "copy-image-mip"))))
            ;; Negative tests: wrong format, undersized RT, lbd > 0, depth-p = 1, rspan > slab-size, linear layout, mismatched bh
            (rtcache-record 47 crt0 1 cbase7 8 8 rg32ui #x20 bl-lay 0 0 1024 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse 8B RG32UI RT"))
            (rtcache-record 47 crt-small 1 cbase7 4 4 rgba32ui #x22 bl-lay 0 0 1024 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse undersized 4x4 RT"))
            (rtcache-record 47 crt70 1 cbase7 8 8 rgba32ui #x22 bl-lay 0 0 1024 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 1 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse lbd > 0 (bl-bd = 1)"))
            (rtcache-record 47 crt70 1 cbase7 8 8 rgba32ui #x22 bl-lay 0 0 1024 1)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse depth-p = 1 RT"))
            (rtcache-record 47 crt70 1 cbase7 8 8 rgba32ui #x22 bl-lay 0 0 2048 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse rspan > slab-size"))
            (rtcache-record 47 crt70 1 cbase7 8 8 rgba32ui #x22 lin-lay 128 0 1024 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase7 #x18207 32 32 2 1 4 4 16 0 0 bl-lay 1 0 csize7 bc7 0) 0)
              (error "dx12_rt_lookup_perf: BC7 3D overlay should refuse linear RT"))
            ;; Mismatched bh: 64x64x2 BC1 (blk-h=16, bl-bh=1 -> lbh=1), RT has tile-mode bh=0
            (rtcache-record 45 crt0 1 cbase1 16 16 rg32ui #x20 bl-lay 0 0 2048 0)
            (unless (= (present-dx12gfx-rt-3d-comp-overlay p g cbase1 #x18201 64 64 2 1 4 4 8 1 0 bl-lay 1 0 csize1 bc1 0) 0)
              (error "dx12_rt_lookup_perf: BC1 3D overlay should refuse mismatched RT bh"))
            ;; Multi-mip (2 levels) + non-4x4 (ASTC-8x8 16B/block: 64x64x2 -> lv0 8x8x2 slab=1024, lv1 4x4x1 slab=512 -> total 2560)
            (let* ((mbase #xA2000000)
                   (msize 2560)
                   (mtex (host-dx12p-texture 64 64 2 1 2 bc7 2))
                   (mslot (texcache-find mbase #x18209 64 64 2 2 bl-lay 1 0 msize))
                   (mrt-lv1 (present-target 4 4 rgba32ui)))
              (texcache-set-image mslot mtex)
              (texcache-uploaded mslot)
              (texcache-clear-dirty mslot)
              (rtcache-record 45 crt70 1 mbase 8 8 rgba32ui #x22 bl-lay 0 0 1024 0)
              (rtcache-record 46 crt71 1 (+ mbase 1024) 8 8 rgba32ui #x22 bl-lay 0 0 1024 0)
              (rtcache-record 47 mrt-lv1 1 (+ mbase 2048) 4 4 rgba32ui #x22 bl-lay 0 0 512 0)
              (setq *present-dx12-trace* (list :start))
              (let ((gotm (present-dx12gfx-rt-3d-comp-overlay p g mbase #x18209 64 64 2 2 8 8 16 0 0 bl-lay 1 0 msize bc7 0)))
                (unless (and (= gotm mtex) (= (trace-count "copy-image-mip") 3)
                             (= (aref *texcache-rt-ov-sub* 2) 1)
                             (= (aref *texcache-rt-ov-w* 2) 4) (= (aref *texcache-rt-ov-h* 2) 4))
                  (error "dx12_rt_lookup_perf: multi-mip 8x8 compressed 3D overlay failed (got=~D mip=~D)"
                         gotm (trace-count "copy-image-mip")))))
            (rtcache-clear-slot *rtcache* 45)
            (rtcache-clear-slot *rtcache* 46)
            (rtcache-clear-slot *rtcache* 47)
            (rtcache-clear-slot *rtcache* 48)
            ;; Uncompressed 16x16x2 RGBA8 3D RT slice overlay (real mxgfx-target-span = 1024 << 1 for rt-bd=1,
            ;; plus bidirectional SRGB 3D <-> UNORM 2D RT matching and non-pow2 d=3 lbd=2 levels=2 padding)
            (let* ((srgb8 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB"))
                   (ubase #xA3000000)
                   (usize 2048)
                   (utex (host-dx12p-texture 16 16 2 1 1 srgb8 2))
                   (uslot (texcache-find ubase #x1820A 16 16 2 1 bl-lay 1 0 usize))
                   (urt0 (present-target 16 16 rgba8))
                   (urt1 (present-target 16 16 rgba8)))
              (texcache-set-image uslot utex)
              (texcache-uploaded uslot)
              (texcache-clear-dirty uslot)
              (rtcache-record 45 urt0 1 ubase 16 16 rgba8 #x23 bl-lay 0 #x11 2048 0)
              (rtcache-record 46 urt1 1 (+ ubase 1024) 16 16 rgba8 #x23 bl-lay 0 #x11 2048 0)
              (setq *present-dx12-trace* (list :start))
              (let ((gotu (present-dx12gfx-rt-3d-comp-overlay p g ubase #x1820A 16 16 2 1 1 1 4 1 1 bl-lay 1 0 usize srgb8 0)))
                (unless (and (= gotu utex) (= (trace-count "copy-image-mip") 2)
                             (= (aref *texcache-rt-ov-sub* 1) #x100)
                             (= (aref *texcache-rt-ov-w* 1) 16) (= (aref *texcache-rt-ov-h* 1) 16))
                  (error "dx12_rt_lookup_perf: uncompressed 16x16x2 SRGB<-UNORM 3D RT overlay failed (got=~D mip=~D)"
                         gotu (trace-count "copy-image-mip")))))
            (rtcache-clear-slot *rtcache* 45)
            (rtcache-clear-slot *rtcache* 46)
            (let* ((pbase #xA4000000)
                   (psize 4608)
                   (ptex (host-dx12p-texture 16 16 3 1 2 rgba8 2))
                   (pslot (texcache-find pbase #x1820A 16 16 3 2 bl-lay 1 0 psize))
                   (prt0 (present-target 16 16 rgba8))
                   (prt1 (present-target 16 16 rgba8))
                   (prt2 (present-target 16 16 rgba8))
                   (prt3 (present-target 8 8 rgba8)))
              (texcache-set-image pslot ptex)
              (texcache-uploaded pslot)
              (texcache-clear-dirty pslot)
              (rtcache-record 45 prt0 1 pbase 16 16 rgba8 #x23 bl-lay 0 #x21 4096 0)
              (rtcache-record 46 prt1 1 (+ pbase 1024) 16 16 rgba8 #x23 bl-lay 0 #x21 4096 0)
              (rtcache-record 47 prt2 1 (+ pbase 2048) 16 16 rgba8 #x23 bl-lay 0 #x21 4096 0)
              (rtcache-record 48 prt3 1 (+ pbase 4096) 8 8 rgba8 #x23 bl-lay 0 #x00 512 0)
              (setq *present-dx12-trace* (list :start))
              (let ((gotp (present-dx12gfx-rt-3d-comp-overlay p g pbase #x1820A 16 16 3 2 1 1 4 1 2 bl-lay 1 0 psize rgba8 0)))
                (unless (and (= gotp ptex) (= (trace-count "copy-image-mip") 4)
                             (= (aref *texcache-rt-ov-sub* 3) 1))
                  (error "dx12_rt_lookup_perf: d=3 lbd=2 levels=2 3D RT overlay failed (got=~D mip=~D)"
                         gotp (trace-count "copy-image-mip")))))
            (rtcache-clear-slot *rtcache* 45)
            (rtcache-clear-slot *rtcache* 46)
            (rtcache-clear-slot *rtcache* 47)
            (rtcache-clear-slot *rtcache* 48)
            ;; 13. DX12 same-typeless-family color RT format aliasing & strict cross-family rejection
            (let ((rgb10a2-un (dx12-value "DXGI_FORMAT_R10G10B10A2_UNORM"))
                  (rgb10a2-ui (dx12-value "DXGI_FORMAT_R10G10B10A2_UINT"))
                  (rgba8-ui (dx12-value "DXGI_FORMAT_R8G8B8A8_UINT"))
                  (bgra8-un (dx12-value "DXGI_FORMAT_B8G8R8A8_UNORM"))
                  (r32-ui (dx12-value "DXGI_FORMAT_R32_UINT"))
                  (r11g11b10 (dx12-value "DXGI_FORMAT_R11G11B10_FLOAT")))
              (unless (and (present-dx12gfx-fmt-alias-p rgb10a2-un rgb10a2-ui)
                           (present-dx12gfx-fmt-alias-p rgba8 rgba8-ui)
                           (present-dx12gfx-fmt-alias-p r32f r32-ui))
                (error "dx12_rt_lookup_perf: same DXGI typeless family alias failed"))
              (when (or (present-dx12gfx-fmt-alias-p rgba8 bgra8-un)
                        (present-dx12gfx-fmt-alias-p rgba8 r32-ui)
                        (present-dx12gfx-fmt-alias-p rgb10a2-un rgba8)
                        (present-dx12gfx-fmt-alias-p r11g11b10 rgba8)
                        ;; Zero format (DXGI_FORMAT_UNKNOWN) must never alias non-sRGB RTs
                        (present-dx12gfx-fmt-alias-p rgb10a2-un 0)
                        (present-dx12gfx-fmt-alias-p r32f 0)
                        (present-dx12gfx-fmt-alias-p 0 rgb10a2-un))
                (error "dx12_rt_lookup_perf: cross-family or zero DXGI alias must be rejected"))
              (let ((rt10 (present-target 128 128 rgb10a2-un))
                    (rt10-m1 (present-target 64 64 rgb10a2-un)))
                (rtcache-record 45 rt10 1 #xB0000000 128 128 rgb10a2-un #xD9 0 512 0 #x10000 0)
                (rtcache-record 46 rt10-m1 1 #xB0010000 64 64 rgb10a2-un #xD9 0 256 0 #x4000 0)
                (rtcache-mark-dirty rt10)
                (rtcache-mark-dirty rt10-m1)
                (let ((snap10 (present-dx12gfx-rt-lookup p g #xB0000000 128 128 1 1 1 nil nil rgb10a2-ui 0 s))
                      (miss10 (present-dx12gfx-rt-lookup p g #xB0000000 128 128 1 1 1 nil nil bgra8-un 0 s)))
                  (unless (and (/= snap10 0) (= miss10 0))
                    (error "dx12_rt_lookup_perf: R10G10B10A2 typeless alias lookup mismatch (snap=~D miss=~D)"
                           snap10 miss10)))
                ;; Multi-mip (2-level) aliased lookup: R10G10B10A2_UNORM RTs -> R10G10B10A2_UINT snapshot via copy-image-mip
                (gfx-rt-mip-offs-reset)
                (gfx-rt-mip-offs-set 0 0)
                (gfx-rt-mip-offs-set 1 #x10000)
                (setq *present-dx12-trace* (list :start))
                (let ((snap10-mm (present-dx12gfx-rt-lookup p g #xB0000000 128 128 1 1 2 nil nil rgb10a2-ui 0 s)))
                  (unless (and (/= snap10-mm 0) (= (trace-count "copy-image-mip") 2))
                    (error "dx12_rt_lookup_perf: multi-mip typeless alias lookup failed (snap=~D mips=~D)"
                           snap10-mm (trace-count "copy-image-mip"))))
                (gfx-rt-mip-offs-reset)
                (rtcache-clear-slot *rtcache* 45)
                (rtcache-clear-slot *rtcache* 46)))))))))

(dx12-rt-lookup-perf-main)
