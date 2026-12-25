;;;; units.lisp - the DS's :STREAM units (DEFUNIT, core/unit.lisp): 3D rasteriser and SPU audio output.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Both units route through CORE:CONCPLAN (src/core/sched/unit.lisp): on multi-core / 2-SMT builds with
;;;; :threads-host they offload onto worker threads pinned by :ROLE; under --deterministic, 1-core,
;;;; threadless, or non-:threads-host builds they fold inline onto the main thread with zero overhead.
;;;;
;;;;   nds-gx   wraps NDS-GPU-DRAW (3D scene rasterisation at line 214), synced before line 0,
;;;;            NDS-GPU-VBLANK, VRAM texture/palette bank remap, 3D render register writes, reset,
;;;;            and save-state.
;;;;   nds-spu  wraps SPU-OUT (48 kHz audio output), synced on reset and save-state.

(in-package :sys.nds)

(defunit nds-gx
  :body nds-gx-item
  :items 16 :batch 4 :arity 1
  :role :compute :work-ns 180000 :switches 1
  :reads (vram pal) :writes (fb) :pass-op :gfx-raster
  :syncs ((gx-vblank :wait-ns 15000 :late-weight 3)))

(defunit nds-spu
  :body nds-spu-item
  :items 64 :batch 16 :arity 2
  :role :io-wait :work-ns 40000 :switches 1
  :writes (pcm)
  :syncs ((spu-drain :wait-ns 10000 :late-weight 2)))

(sched:define-unit-stream nds-gx)
(sched:define-unit-stream nds-spu)
