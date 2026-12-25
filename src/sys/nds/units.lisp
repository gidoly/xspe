;;;; units.lisp - the DS's :STREAM unit (DEFUNIT, core/unit.lisp): 3D rasteriser.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Routes through CORE:CONCPLAN (src/core/sched/unit.lisp): on multi-core / 2-SMT builds with
;;;; :threads-host it offloads onto a worker thread pinned by :ROLE; under --deterministic, 1-core,
;;;; threadless, or non-:threads-host builds it folds inline onto the main thread with zero overhead.
;;;;
;;;;   nds-gx   wraps NDS-GPU-DRAW (3D scene rasterisation at line 214), synced before line 0,
;;;;            NDS-GPU-VBLANK, VRAM texture/palette bank remap, 3D render register writes, reset,
;;;;            and save-state.
;;;;            Audio output (SPU-OUT) stays direct on the main thread for shared lib-sound-out.

(in-package :sys.nds)

(defunit nds-gx
  :body nds-gx-item
  :items 16 :batch 4 :arity 1
  :role :compute :work-ns 180000 :switches 1
  :reads (vram pal) :writes (fb) :pass-op :gfx-raster
  :syncs ((gx-vblank :wait-ns 15000 :late-weight 3)))

(sched:define-unit-stream nds-gx)
