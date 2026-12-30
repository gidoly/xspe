;;;; window.lisp - NVNwindow and NVNwindowBuilder, the acquire of a window texture and the present to vi.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_queue.c ("window") and nvn_obj.h
;;;; (NvnWindowBuilder, NvnWindow) ([SCARLETNX]).
;;;;
;;;;   * The builder holds what the game's driver keeps in SDK 5's 0x2c
;;;;     bytes: four textures, their count, the active count and the present
;;;;     interval. It has no room for the device or the native window: the
;;;;     kit keeps the last of each that a builder was given, as ScarletNX
;;;;     does.
;;;;   * A window takes its textures in turn, the first "active" ones
;;;;     (SetNumActiveTextures; 0 or more than it has: all of them).
;;;;   * A present fences the window's own sync (+WIN-SYNC+, an NVNsync in
;;;;     the window's bytes) on the queue: a puller syncpoint increment
;;;;     after the work before the present. The present takes the texture
;;;;     shown before it off the display, and shows its own: both are free
;;;;     again at that point. Then the queue runs, and vi shows the texture
;;;;     (VI-SHOW-GPU): the presenter's image of the colour target at the
;;;;     texture's GPU address, or black when the GPU drew no target there.
;;;;   * AcquireTexture gives the next texture at once, and fences the
;;;;     game's sync on the point where that texture is free: signalled now
;;;;     when the queue reached it, else an increment of the sync's own
;;;;     syncpoint on the queue of the last present, after that present.
;;;;     QueueAcquireTexture makes the queue wait for that point instead.
;;;;
;;;; Where the kit differs from ScarletNX (said in the PR):
;;;;
;;;;   * Present-interval pacing: as ScarletNX's nvn_queue.c (pace /
;;;;     slot_wait), each present records its display slot on the virtual
;;;;     clock (+WIN-PACE+, +WIN-SHOWN-AT+) in multiples of the Switch 60 Hz
;;;;     vertical refresh period (+WIN-VSYNC-US+, 16667 us = 1000000 / 60),
;;;;     and AcquireTexture / QueueAcquireTexture parks the acquiring thread
;;;;     on the virtual clock until the texture's slot arrives so lower-
;;;;     priority worker threads sharing the core are not starved.
;;;;   * The color space and the HDR metadata (API 231, the Ounce's builder
;;;;     of 0x60 bytes and window of 0x180) have no body: the kit does not
;;;;     know the API version of the driver yet, and SDK 5's builder and
;;;;     window have no room for them.

(in-package :sys.nx.nvn)

(defconstant +nvn-magic-win+ #x004E4957)   ; "WIN\0"

;; NVNwindowBuilder (fits 0x2c): ScarletNX's NvnWindowBuilder
(defconstant +winb-texture+ 0)             ; 4 x u64 texture addresses
(defconstant +winb-count+ 32)              ; i16
(defconstant +winb-active+ 34)             ; i16: 0 for all of them
(defconstant +winb-interval+ 36)           ; i32
;; Ounce (API 231) builder fields past 0x2c (fits 0x60, ScarletNX NvnWindowBuilderHdr): UNVERIFIED
(defconstant +winb-color-space+ #x2C)      ; i32
(defconstant +winb-hdr+ #x30)              ; 12 x f32 (display[0..9], content[10..11])
(defconstant +win-hdr-words+ 13)           ; color_space (1) + hdr[12]

;; NVNwindow (fits 0x148, as ScarletNX's NvnWindow; these fields use 0xC0 bytes; +0x148..+0x17c on Ounce API 231)
(defconstant +win-magic+ 0)
(defconstant +win-count+ 4)                ; i32
(defconstant +win-interval+ 8)             ; i32
(defconstant +win-next+ 12)                ; i32: the texture the next acquire gives, before the modulo
(defconstant +win-crop+ 16)                ; 4 x i32: x, y, width, height
(defconstant +win-texture+ 32)             ; 4 x u64
(defconstant +win-active+ 64)              ; i32
(defconstant +win-shown+ 68)               ; u32: the bit of the texture on the display
(defconstant +win-native+ 72)              ; u64: the native window the builder named
(defconstant +win-presents+ 80)            ; u64
(defconstant +win-queue+ 88)               ; u64: the queue of the last present
(defconstant +win-syncpt+ 96)              ; 4 x u32: texture i is free when this syncpoint ...
(defconstant +win-value+ 112)              ; 4 x u32: ... reaches this value (syncpoint 0: free now)
(defconstant +win-sync+ 128)               ; an NVNsync (0x20): the presents' fence
(defconstant +win-wait+ 160)               ; an NVNsync (0x20): QueueAcquireTexture's wait, never finalized
(defconstant +win-pace+ 192)               ; u64: last present's display slot on the virtual clock (us)
(defconstant +win-shown-at+ 200)           ; 4 x u64: display slot (us) when texture i's last present is shown
(defconstant +win-pace-base+ 232)          ; u64: anchor time (us) for exact rational 60 Hz pacing
(defconstant +win-pace-ticks+ 240)         ; u64: accumulated 60 Hz vsync ticks since +win-pace-base+
(defconstant +win-color-space+ #x148)      ; i32 (Ounce API 231, ScarletNX NVN_WIN_HDR)
(defconstant +win-hdr+ #x14C)              ; 12 x f32

(defconstant +win-textures-max+ 4)
;; Switch 60 Hz display vertical refresh rate (exact rational 1000000 / 60 us per tick;
;; +win-vsync-us+ kept as integer ceiling for callers/tests).
(defconstant +win-vsync-hz+ 60)
(defconstant +win-vsync-us+ 16667)

(declaim (type (unsigned-byte 64) *nvn-win-device* *nvn-win-native* *nvn-presents* *nvn-presents-black*
               *nvn-presents-early*)
         (type (unsigned-byte 8) *nvn-unpaced*))
(defparameter *nvn-win-device* 0)          ; the last device a window builder was given
(defparameter *nvn-win-native* 0)          ; the last native window a window builder was given
(defparameter *nvn-presents* 0)            ; QueuePresentTexture calls
(defparameter *nvn-presents-black* 0)      ; presents of no texture the GPU drew: black
(defparameter *nvn-presents-early* 0)      ; presents shown before the queue reached them
(defparameter *nvn-unpaced* 0)             ; 1: --unpaced disables virtual-clock window slot pacing
(define-run-variables *nvn-unpaced*)

(defun nvn-set-unpaced (v)
  "Set whether virtual-clock window slot pacing is disabled (1 for --unpaced, 0 for paced)."
  (declare (type (unsigned-byte 8) v))
  (setq *nvn-unpaced* (if (/= v 0) 1 0))
  nil)

;;; ---- NVNwindowBuilder --------------------------------------------------------------------------------------

(defun nvn-window-builder-set-defaults (b)
  "no textures, all of them active, a present interval of 1 (and zero Ounce HDR metadata on GA10F or once used)"
  (declare (type (unsigned-byte 64) b))
  (nvn-zero b #x2c)
  (when (or (/= *nvn-win-hdr-used* 0) (mx-model-case (:ga10f t) (t nil)))
    (nvn-zero (+ b +winb-color-space+) (* 4 +win-hdr-words+)))
  (nw32 (+ b +winb-interval+) 1)
  nil)

(defun nvn-window-builder-set-device (b dev)
  (declare (type (unsigned-byte 64) b dev) (ignore b))
  (setq *nvn-win-device* dev)
  nil)

(defun nvn-window-builder-get-device (b)
  (declare (type (unsigned-byte 64) b) (ignore b))
  *nvn-win-device*)

(defun nvn-window-builder-set-native-window (b native)
  (declare (type (unsigned-byte 64) b native) (ignore b))
  (setq *nvn-win-native* native)
  nil)

(defun nvn-window-builder-get-native-window (b)
  (declare (type (unsigned-byte 64) b) (ignore b))
  *nvn-win-native*)

(defun nvn-window-builder-set-textures (b n textures)
  "the first N of the texture pointers at TEXTURES; NVN keeps 4 at most (said once)"
  (declare (type (unsigned-byte 64) b textures) (type (signed-byte 32) n))
  (when (/= b 0)
    (let ((k (if (= textures 0) 0 (if (< n 0) 0 (if (> n +win-textures-max+) +win-textures-max+ n)))))
      (declare (type (unsigned-byte 32) k))
      (when (and (/= textures 0) (/= k n) (nvn-say-once 13))
        (say 0 "nvn: a window of " (dec n) " textures: NVN keeps " (udec k)))
      (nw16 (+ b +winb-count+) (wrap 16 k))
      (dotimes (i k) (nw64 (+ b +winb-texture+ (* 8 i)) (nr64 (+ textures (* 8 i)))))))
  nil)

(defun nvn-window-builder-get-texture (b i)
  (declare (type (unsigned-byte 64) b) (type (signed-byte 32) i))
  (if (and (>= i 0) (< i (nr16 (+ b +winb-count+))) (< i +win-textures-max+))
      (nr64 (+ b +winb-texture+ (* 8 i)))
      0))

(defun nvn-window-builder-get-num-textures (b)
  (declare (type (unsigned-byte 64) b))
  (nr16 (+ b +winb-count+)))

(defun nvn-window-builder-set-num-active-textures (b n)
  "the textures the window takes in turn: its first N (0, or more than it has: all of them)"
  (declare (type (unsigned-byte 64) b) (type (signed-byte 32) n))
  (nw16 (+ b +winb-active+) (wrap 16 (if (< n 0) 0 (if (> n #x7FFF) #x7FFF n))))
  nil)

(defun nvn-window-builder-get-num-active-textures (b)
  (declare (type (unsigned-byte 64) b))
  (nr16 (+ b +winb-active+)))

(defun nvn-window-builder-set-present-interval (b interval)
  (declare (type (unsigned-byte 64) b) (type (signed-byte 32) interval))
  (nw32 (+ b +winb-interval+) (wrap 32 interval))
  nil)

(defun nvn-window-builder-get-present-interval (b)
  (declare (type (unsigned-byte 64) b))
  (nr32 (+ b +winb-interval+)))

;;; ---- NVNwindow ---------------------------------------------------------------------------------------------

(defun nvn-window-initialize (w b)
  "the builder's textures, counts and interval, the last native window, the presents' sync -> 1"
  (declare (type (unsigned-byte 64) w b))
  (when (or (= w 0) (= b 0))
    (return-from nvn-window-initialize 0))
  (nvn-zero w (+ +win-pace-ticks+ 8))
  (nw32 (+ w +win-magic+) +nvn-magic-win+)
  (nw32 (+ w +win-count+) (nr16 (+ b +winb-count+)))
  (nw32 (+ w +win-interval+) (nr32 (+ b +winb-interval+)))
  (nw32 (+ w +win-active+) (nr16 (+ b +winb-active+)))
  (nw64 (+ w +win-native+) *nvn-win-native*)
  (dotimes (i +win-textures-max+) (nw64 (+ w +win-texture+ (* 8 i)) (nr64 (+ b +winb-texture+ (* 8 i)))))
  (when (or (/= *nvn-win-hdr-used* 0) (mx-model-case (:ga10f t) (t nil)))
    (dotimes (i +win-hdr-words+)
      (nw32 (+ w +win-color-space+ (* 4 i)) (nr32 (+ b +winb-color-space+ (* 4 i))))))
  (nvn-sync-initialize (+ w +win-sync+) *nvn-win-device*)
  (let ((t0 (nr64 (+ w +win-texture+))))
    (declare (type (unsigned-byte 64) t0))
    (say 1 "nvn: window " (hex w 10) ": " (udec (nr32 (+ w +win-count+))) " textures, the first "
         (udec (if (= t0 0) 0 (nr32 (+ t0 +tex-width+)))) "x" (udec (if (= t0 0) 0 (nr32 (+ t0 +tex-height+))))
         " format " (hex (if (= t0 0) 0 (nr32 (+ t0 +tex-format+))) 2)
         ", present interval " (dec (sext 32 (nr32 (+ w +win-interval+))))))
  1)

(defun nvn-window-finalize (w)
  "the presents' syncpoint back to nvdrv"
  (declare (type (unsigned-byte 64) w))
  (when (and (/= w 0) (= (nr32 (+ w +win-magic+)) +nvn-magic-win+))
    (nvn-sync-finalize (+ w +win-sync+))
    (nw32 (+ w +win-magic+) 0))
  nil)

(defun nvn-window-active (w)
  "the textures the window takes in turn: the active ones, all when SetNumActiveTextures named none or too many"
  (declare (type (unsigned-byte 64) w))
  (let ((n (nr32 (+ w +win-count+))) (a (nr32 (+ w +win-active+))))
    (declare (type (unsigned-byte 32) n a))
    (if (and (/= a 0) (not (logbitp 31 a)) (< a n)) a n)))

(defun nvn-window-get-num-active-textures (w)
  (declare (type (unsigned-byte 64) w))
  (nvn-window-active w))

(defun nvn-window-set-num-active-textures (w n)
  "the textures taken in turn from the next acquire on"
  (declare (type (unsigned-byte 64) w) (type (signed-byte 32) n))
  (nw32 (+ w +win-active+) (wrap 32 n))
  nil)

(defun nvn-window-get-num-textures (w)
  (declare (type (unsigned-byte 64) w))
  (nr32 (+ w +win-count+)))

(defun nvn-window-get-native-window (w)
  (declare (type (unsigned-byte 64) w))
  (nr64 (+ w +win-native+)))

(defun nvn-window-set-present-interval (w interval)
  (declare (type (unsigned-byte 64) w) (type (signed-byte 32) interval))
  (nw32 (+ w +win-interval+) (wrap 32 interval))
  nil)

(defun nvn-window-get-present-interval (w)
  (declare (type (unsigned-byte 64) w))
  (nr32 (+ w +win-interval+)))

(defun nvn-window-set-crop (w x y width height)
  (declare (type (unsigned-byte 64) w) (type (signed-byte 32) x y width height))
  (nw32 (+ w +win-crop+) (wrap 32 x))
  (nw32 (+ w +win-crop+ 4) (wrap 32 y))
  (nw32 (+ w +win-crop+ 8) (wrap 32 width))
  (nw32 (+ w +win-crop+ 12) (wrap 32 height))
  nil)

(defun nvn-window-get-crop (w rect)
  "into an NVNrectangle at RECT: x, y, width, height"
  (declare (type (unsigned-byte 64) w rect))
  (when (and (/= w 0) (/= rect 0))
    (dotimes (i 4) (nw32 (+ rect (* 4 i)) (nr32 (+ w +win-crop+ (* 4 i))))))
  nil)

;;; ---- the acquire -------------------------------------------------------------------------------------------

(defun nvn-window-next (w index)
  "the next texture in turn, written to INDEX -> its number"
  (declare (type (unsigned-byte 64) w index))
  (let* ((n (nvn-window-active w))
         (i (if (= n 0) 0 (mod (nr32 (+ w +win-next+)) n))))
    (declare (type (unsigned-byte 32) n i))
    (nw32 (+ w +win-next+) (if (= n 0) 0 (mod (+ i 1) n)))
    (unless (= index 0) (nw32 index i))
    i))

(defun nvn-window-free-p (w i)
  "texture I's last present and the one after it are done (or it was never presented)"
  (declare (type (unsigned-byte 64) w) (type (unsigned-byte 32) i))
  (or (>= i +win-textures-max+)
      (= (nr32 (+ w +win-syncpt+ (* 4 i))) 0)
      (progn (nv-gpu-wait-idle)
             (maxwell-syncpt-reached-p (nr32 (+ w +win-syncpt+ (* 4 i))) (nr32 (+ w +win-value+ (* 4 i)))))))

(defun nvn-window-queue (w)
  "the queue of the window's last present, when it is still a queue -> its address, or 0"
  (declare (type (unsigned-byte 64) w))
  (let ((q (nr64 (+ w +win-queue+))))
    (declare (type (unsigned-byte 64) q))
    (if (and (/= q 0) (= (nr32 (+ q +q-magic+)) +nvn-magic-que+)) q 0)))

(defun nvn-window-pace (w now interval)
  "next display slot in virtual us for window W on exact rational 1000000/60 us cadence ([SCARLETNX] nvn_queue.c:699-705)"
  (declare (type (unsigned-byte 64) w now interval))
  (let ((prev (nr64 (+ w +win-pace+))))
    (declare (type (unsigned-byte 64) prev))
    (if (or (= interval 0) (= prev 0))
        (progn
          (nw64 (+ w +win-pace-base+) now)
          (nw64 (+ w +win-pace-ticks+) 0)
          (nw64 (+ w +win-pace+) now)
          now)
        (let ((base (nr64 (+ w +win-pace-base+)))
              (ticks (nr64 (+ w +win-pace-ticks+))))
          (declare (type (unsigned-byte 64) base ticks))
          (when (/= prev (+ base (floor (* ticks 1000000) +win-vsync-hz+)))
            (setq base prev ticks 0))
          (let* ((next-ticks (+ ticks interval))
                 (next (+ base (floor (* next-ticks 1000000) +win-vsync-hz+)))
                 (step-us (- next prev)))
            (declare (type (unsigned-byte 64) next-ticks next step-us))
            (if (or (<= now next) (< (- now next) step-us))
                (progn
                  (nw64 (+ w +win-pace-base+) base)
                  (nw64 (+ w +win-pace-ticks+) next-ticks)
                  (nw64 (+ w +win-pace+) next)
                  next)
                (progn
                  (nw64 (+ w +win-pace-base+) now)
                  (nw64 (+ w +win-pace-ticks+) 0)
                  (nw64 (+ w +win-pace+) now)
                  now)))))))

(defun nvn-window-slot-wait (w)
  "park acquiring thread on the virtual clock until the next texture's present slot arrives -> 1 if parked"
  (declare (type (unsigned-byte 64) w))
  (when (/= *nvn-unpaced* 0)
    (return-from nvn-window-slot-wait 0))
  (let ((iv (sext 32 (nr32 (+ w +win-interval+)))))
    (declare (type (signed-byte 32) iv))
    (when (<= iv 0)
      (return-from nvn-window-slot-wait 0)))
  (let* ((n (nvn-window-active w))
         (i (if (> n 0) (mod (nr32 (+ w +win-next+)) n) 0))
         (until (if (< i +win-textures-max+) (nr64 (+ w +win-shown-at+ (* 8 i))) 0))
         (now (sched:clock-now))
         (slot sched:*thr-current*))
    (declare (type (unsigned-byte 32) n i slot) (type (unsigned-byte 64) until now))
    (if (and (> until now)
             (= (aref sched:*thr-state* slot) sched:thread-ready)
             (/= os.horizon.nn::*hook-on-kcpu* 0))
        (progn
          (os.horizon.nn:hook-block-resume (aref os.horizon.kernel:*k-cpu* slot)
                                            os.horizon.kernel:wait-sleep 0 (- until now))
          1)
        0)))

(defun nvn-window-acquire-texture (w sync index)
  "the next texture in turn once its display slot arrives, and SYNC fenced on the point where it is free -> 0"
  (declare (type (unsigned-byte 64) w sync index))
  (when (= w 0) (return-from nvn-window-acquire-texture 0))
  (when (/= (nvn-window-slot-wait w) 0)
    (return-from nvn-window-acquire-texture 0))
  (let ((i (nvn-window-next w index)))
    (declare (type (unsigned-byte 32) i))
    (unless (= sync 0)
      (nvn-sync-gpu-run)
      (let ((q (nvn-window-queue w)))
        (declare (type (unsigned-byte 64) q))
        (if (or (nvn-window-free-p w i) (= q 0))
            (progn
              (nw32 (+ sync +snc-fenced+) 1)          ; signalled
              (let ((sp (nr32 (+ sync +snc-syncpt+))))
                (declare (type (unsigned-byte 32) sp))
                (when (/= sp 0)
                  (nw32 (+ sync +snc-value+) (maxwell-syncpt-read sp)))))
            ;; the present that frees the texture is on Q: an increment after it
            (nvn-queue-fence-sync q sync 0 0)))))
  0)

(defun nvn-queue-acquire-texture (q w index)
  "the next texture in turn once its display slot arrives, and Q's later work held until it is free -> 0"
  (declare (type (unsigned-byte 64) q w index))
  (when (or (= q 0) (= w 0)) (return-from nvn-queue-acquire-texture 0))
  (when (/= (nvn-window-slot-wait w) 0)
    (return-from nvn-queue-acquire-texture 0))
  (let ((i (nvn-window-next w index)))
    (declare (type (unsigned-byte 32) i))
    (unless (nvn-window-free-p w i)
      (let ((s (+ w +win-wait+)))
        (declare (type (unsigned-byte 64) s))
        (nw32 (+ s +snc-fenced+) 1)
        (nw32 (+ s +snc-syncpt+) (nr32 (+ w +win-syncpt+ (* 4 i))))
        (nw32 (+ s +snc-value+) (nr32 (+ w +win-value+ (* 4 i))))
        (nvn-queue-wait-sync q s)
        (nw32 (+ s +snc-fenced+) 0)
        (nw32 (+ s +snc-syncpt+) 0))))
  0)

;;; ---- the present -------------------------------------------------------------------------------------------

(defun nvn-fmt-nvcolor (fmt)
  "NVNformat -> NvColorFormat: 1 RGBA8888, 2 RGBX8888, 4 RGB565, 5 BGRA8888, 6 RGBA5551, 7 RGBA4444, else 0
   (the window texture's formats; VI's CPU present takes an NvColorFormat, not a Maxwell target format)"
  (declare (type (unsigned-byte 32) fmt))
  (case fmt
    (#x25 1)                    ; RGBA8
    (#x38 1)                    ; RGBA8_SRGB
    (#x6D 2)                    ; RGBX8
    (#x37 2)                    ; RGBX8_SRGB
    (#x95 4)                    ; BGR565
    (#x9A 5)                    ; BGRA8
    (#x9C 5)                    ; BGRA8_SRGB
    (#x97 6)                    ; BGR5A1
    (otherwise 0)))

(defun nvn-show-texture (tex &optional (flip-v 0))
  "present window texture TEX: the colour target the GPU drew, else the texture's guest memory (an NVN copy
   put the image there: the launcher composites that way) -> 1 when shown"
  (declare (type (unsigned-byte 64) tex) (type (unsigned-byte 32) flip-v))
  (let ((gva (nr64 (+ tex +tex-gpu+)))
        (w (nr32 (+ tex +tex-width+)))
        (h (nr32 (+ tex +tex-height+))))
    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) w h))
    (let ((ok (vi-show-gpu gva w h flip-v)))
      (declare (type (unsigned-byte 32) ok))
      (if (/= ok 0) 1
          (multiple-value-bind (base is-3d linear pitch bpb uw uh ld lbh level-off layer-sz base-layer fmt)
              (nvn-copy-tex-plane tex 0 0)
            (declare (type (unsigned-byte 64) base level-off layer-sz) (type (unsigned-byte 32) pitch bpb uw uh ld lbh base-layer fmt)
                     (ignore base is-3d uw uh ld level-off layer-sz base-layer))
            (let ((mem (nr64 (+ tex +tex-memory+)))
                  (size (nr64 (+ tex +tex-size+)))
                  (layout (if linear 1 3))
                  (cfmt (nvn-fmt-nvcolor fmt)))
              (declare (type (unsigned-byte 64) mem size) (type (unsigned-byte 32) layout cfmt))
              (if (and (/= mem 0) (/= cfmt 0))
                  (let ((ok2 (vi-show-gpu-cpu 0 mem w h pitch layout lbh cfmt size flip-v)))
                    (say 2 "nvn: [trace] show texture gva " (hex gva 10) " cpu " (hex mem 10)
                           " layout " (udec layout) " bh " (udec lbh) " pitch " (udec pitch)
                           " fmt " (udec cfmt) " gpu " (udec ok) " cpu-show " (udec ok2))
                    (if (/= ok2 0) 1 0))
                  0)))))))

(defun nvn-queue-present-texture (q w index)
  "texture INDEX of window W shown after Q's work before it: the window's sync fenced on Q, the textures it takes
   off the display free at that point, the queue run, then vi shows the texture"
  (declare (type (unsigned-byte 64) q w) (type (signed-byte 32) index))
  (when (or (= q 0) (= w 0)) (return-from nvn-queue-present-texture nil))
  (let* ((s (+ w +win-sync+))
         (listed (and (>= index 0) (< index +win-textures-max+) (< index (nr32 (+ w +win-count+)))))
         (tex (if listed (nr64 (+ w +win-texture+ (* 8 index))) 0)))
    (declare (type (unsigned-byte 64) s tex))
    (nvn-queue-fence-sync q s 0 0)
    (nw64 (+ w +win-queue+) q)
    (let ((sp (nr32 (+ s +snc-syncpt+))) (v (nr32 (+ s +snc-value+))))
      (declare (type (unsigned-byte 32) sp v))
      (when (and (>= index 0) (< index +win-textures-max+))
        ;; this present takes the texture shown before off the display, and shows this one
        (let ((shown (nr32 (+ w +win-shown+))))
          (declare (type (unsigned-byte 32) shown))
          (dotimes (i +win-textures-max+)
            (when (or (= i index) (logbitp i shown))
              (nw32 (+ w +win-syncpt+ (* 4 i)) sp)
              (nw32 (+ w +win-value+ (* 4 i)) v))))
        (nw32 (+ w +win-shown+) (ash 1 index)))
      (nvn-sync-gpu-run)
      (when (and (/= sp 0) (not (maxwell-syncpt-reached-p sp v)))
        (setq *nvn-presents-early* (+ *nvn-presents-early* 1))
        (when (nvn-say-once 14)
          (say 0 "nvn: a present is shown before its queue reached it (a channel waits): what the GPU drew so far "
               "(counted)"))))
    ;; Lower-left window rows count up, so NVN presents with FlipV ([SCARLETNX] nvn_queue.c:747-750).
    (let* ((dev (nr64 (+ q +q-device+)))
           (flip-v (if (and (/= dev 0) (= (nr32 (+ dev +dev-origin+)) +nvn-origin-upper-left+)) 0 1))
           (ok (if (and (/= tex 0) (= (nr32 (+ tex +tex-magic+)) +nvn-magic-tex+))
                   (nvn-show-texture tex flip-v)
                   (vi-show-gpu 0 0 0)))
           (iv (sext 32 (nr32 (+ w +win-interval+)))))
      (declare (type (unsigned-byte 64) dev) (type (unsigned-byte 32) flip-v ok) (type (signed-byte 32) iv))
      (let* ((interval (if (> iv 0) (the (unsigned-byte 64) iv) 0))
             (pslot (nvn-window-pace w (sched:clock-now) interval)))
        (declare (type (unsigned-byte 64) interval pslot))
        (when (and (>= index 0) (< index +win-textures-max+))
          (nw64 (+ w +win-shown-at+ (* 8 index)) (if (> interval 0) pslot 0))))
      (when (= ok 0)
        (setq *nvn-presents-black* (+ *nvn-presents-black* 1))
        (when (nvn-say-once 15)
          (say 0 "nvn: a present of a window texture the GPU drew no target at is black (counted)"))))
    (when (= (nr64 (+ w +win-presents+)) 0)
      (say 1 "nvn: the first present, texture " (dec index) " of window " (hex w 10)))
    (nw64 (+ w +win-presents+) (+ (nr64 (+ w +win-presents+)) 1))
    (setq *nvn-presents* (+ *nvn-presents* 1)))
  nil)

;;; ---- the hooks (nvn.hook's family window, and the queue's acquire and present) -----------------------------

(defhook nvn-window-builder-set-defaults "nvnWindowBuilderSetDefaults"
  :family window :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindowbuilder*)
  (nvn-window-builder-set-defaults b))
(defhook nvn-window-builder-set-device "nvnWindowBuilderSetDevice"
  :family window :ret :void :args ((b :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindowbuilder* nvn-nvndevice*)
  (nvn-window-builder-set-device b d))
(defhook nvn-window-builder-get-device "nvnWindowBuilderGetDevice"
  :family window :ret :addr :args ((b :addr))
  (nvn-window-builder-get-device b))
(defhook nvn-window-builder-set-native-window "nvnWindowBuilderSetNativeWindow"
  :family window :ret :void :args ((b :addr) (w :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindowbuilder* nvn-nvnnativewindow)
  (nvn-window-builder-set-native-window b w))
(defhook nvn-window-builder-get-native-window "nvnWindowBuilderGetNativeWindow"
  :family window :ret :addr :args ((b :addr)) :nvn-ret nvn-nvnnativewindow :nvn-args (nvn-const-nvnwindowbuilder*)
  (nvn-window-builder-get-native-window b))
(defhook nvn-window-builder-set-textures "nvnWindowBuilderSetTextures"
  :family window :ret :void :args ((b :addr) (n :i32) (textures :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindowbuilder* nvn-int nvn-nvntexture*const*)
  (nvn-window-builder-set-textures b n textures))
(defhook nvn-window-builder-get-texture "nvnWindowBuilderGetTexture"
  :family window :ret :addr :args ((b :addr) (i :i32))
  (nvn-window-builder-get-texture b i))
(defhook nvn-window-builder-get-num-textures "nvnWindowBuilderGetNumTextures"
  :family window :ret :i32 :args ((b :addr))
  (nvn-window-builder-get-num-textures b))
(defhook nvn-window-builder-set-num-active-textures "nvnWindowBuilderSetNumActiveTextures"
  :family window :ret :void :args ((b :addr) (n :i32))
  (nvn-window-builder-set-num-active-textures b n))
(defhook nvn-window-builder-get-num-active-textures "nvnWindowBuilderGetNumActiveTextures"
  :family window :ret :i32 :args ((b :addr))
  (nvn-window-builder-get-num-active-textures b))
(defhook nvn-window-builder-set-present-interval "nvnWindowBuilderSetPresentInterval"
  :family window :ret :void :args ((b :addr) (interval :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindowbuilder* nvn-int)
  (nvn-window-builder-set-present-interval b interval))
(defhook nvn-window-builder-get-present-interval "nvnWindowBuilderGetPresentInterval"
  :family window :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvnwindowbuilder*)
  (nvn-window-builder-get-present-interval b))
(defhook nvn-window-builder-set-color-space "nvnWindowBuilderSetColorSpace"
  :family window :ret :void :args ((b :addr) (space :i32))
  (setq *nvn-win-hdr-used* 1)
  (when (and (/= space 0) (nvn-say-once 68))
    (say 0 "nvn: a window builder's color space is kept for its getter (the textures' format says what frames hold)"))
  (nw32 (+ b +winb-color-space+) (wrap 32 space)) 0)
(defhook nvn-window-builder-get-color-space "nvnWindowBuilderGetColorSpace"
  :family window :ret :i32 :args ((b :addr))
  (nr32 (+ b +winb-color-space+)))
(defhook nvn-window-builder-set-hdr-display-metadata "nvnWindowBuilderSetHdrDisplayMetadata"
  :family window :ret :void
  :args ((b :addr) (rx :f32) (ry :f32) (gx :f32) (gy :f32) (bx :f32) (by :f32) (wx :f32) (wy :f32) (min :f32) (max :f32))
  (setq *nvn-win-hdr-used* 1)
  (nw32 (+ b +winb-hdr+) rx) (nw32 (+ b +winb-hdr+ 4) ry)
  (nw32 (+ b +winb-hdr+ 8) gx) (nw32 (+ b +winb-hdr+ 12) gy)
  (nw32 (+ b +winb-hdr+ 16) bx) (nw32 (+ b +winb-hdr+ 20) by)
  (nw32 (+ b +winb-hdr+ 24) wx) (nw32 (+ b +winb-hdr+ 28) wy)
  (nw32 (+ b +winb-hdr+ 32) min) (nw32 (+ b +winb-hdr+ 36) max) 0)
(defhook nvn-window-builder-get-hdr-display-metadata "nvnWindowBuilderGetHdrDisplayMetadata"
  :family window :ret :void
  :args ((b :addr) (rx :addr) (ry :addr) (gx :addr) (gy :addr) (bx :addr) (by :addr) (wx :addr) (wy :addr) (min :addr) (max :addr))
  (when (/= rx 0) (nw32 rx (nr32 (+ b +winb-hdr+))))
  (when (/= ry 0) (nw32 ry (nr32 (+ b +winb-hdr+ 4))))
  (when (/= gx 0) (nw32 gx (nr32 (+ b +winb-hdr+ 8))))
  (when (/= gy 0) (nw32 gy (nr32 (+ b +winb-hdr+ 12))))
  (when (/= bx 0) (nw32 bx (nr32 (+ b +winb-hdr+ 16))))
  (when (/= by 0) (nw32 by (nr32 (+ b +winb-hdr+ 20))))
  (when (/= wx 0) (nw32 wx (nr32 (+ b +winb-hdr+ 24))))
  (when (/= wy 0) (nw32 wy (nr32 (+ b +winb-hdr+ 28))))
  (when (/= min 0) (nw32 min (nr32 (+ b +winb-hdr+ 32))))
  (when (/= max 0) (nw32 max (nr32 (+ b +winb-hdr+ 36)))) 0)
(defhook nvn-window-builder-set-hdr-content-metadata "nvnWindowBuilderSetHdrContentMetadata"
  :family window :ret :void :args ((b :addr) (max-cll :f32) (max-fall :f32))
  (setq *nvn-win-hdr-used* 1)
  (nw32 (+ b +winb-hdr+ 40) max-cll) (nw32 (+ b +winb-hdr+ 44) max-fall) 0)
(defhook nvn-window-builder-get-hdr-content-metadata "nvnWindowBuilderGetHdrContentMetadata"
  :family window :ret :void :args ((b :addr) (max-cll :addr) (max-fall :addr))
  (when (and (/= b 0) (/= max-cll 0)) (nw32 max-cll (nr32 (+ b +winb-hdr+ 40))))
  (when (and (/= b 0) (/= max-fall 0)) (nw32 max-fall (nr32 (+ b +winb-hdr+ 44)))) 0)

(defhook nvn-window-initialize "nvnWindowInitialize"
  :family window :ret :bool :args ((w :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnwindow* nvn-const-nvnwindowbuilder*)
  (nvn-window-initialize w b))
(defhook nvn-window-finalize "nvnWindowFinalize"
  :family window :ret :void :args ((w :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindow*)
  (nvn-window-finalize w))
(defhook nvn-window-get-num-active-textures "nvnWindowGetNumActiveTextures"
  :family window :ret :i32 :args ((w :addr))
  (nvn-window-get-num-active-textures w))
(defhook nvn-window-set-num-active-textures "nvnWindowSetNumActiveTextures"
  :family window :ret :void :args ((w :addr) (n :i32))
  (nvn-window-set-num-active-textures w n))
(defhook nvn-window-get-num-textures "nvnWindowGetNumTextures"
  :family window :ret :i32 :args ((w :addr))
  (nvn-window-get-num-textures w))
(defhook nvn-window-get-native-window "nvnWindowGetNativeWindow"
  :family window :ret :addr :args ((w :addr)) :nvn-ret nvn-nvnnativewindow :nvn-args (nvn-const-nvnwindow*)
  (nvn-window-get-native-window w))
(defhook nvn-window-set-present-interval "nvnWindowSetPresentInterval"
  :family window :ret :void :args ((w :addr) (interval :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindow* nvn-int)
  (nvn-window-set-present-interval w interval))
(defhook nvn-window-get-present-interval "nvnWindowGetPresentInterval"
  :family window :ret :i32 :args ((w :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvnwindow*)
  (nvn-window-get-present-interval w))
(defhook nvn-window-set-crop "nvnWindowSetCrop"
  :family window :ret :void :args ((w :addr) (x :i32) (y :i32) (width :i32) (height :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindow* nvn-int nvn-int nvn-int nvn-int)
  (nvn-window-set-crop w x y width height))
(defhook nvn-window-get-crop "nvnWindowGetCrop"
  :family window :ret :void :args ((w :addr) (rect :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnwindow* nvn-nvnrectangle*)
  (nvn-window-get-crop w rect))
(defhook nvn-window-set-hdr-display-metadata "nvnWindowSetHdrDisplayMetadata"
  :family window :ret :void
  :args ((w :addr) (rx :f32) (ry :f32) (gx :f32) (gy :f32) (bx :f32) (by :f32) (wx :f32) (wy :f32) (min :f32) (max :f32))
  (setq *nvn-win-hdr-used* 1)
  (nw32 (+ w +win-hdr+) rx) (nw32 (+ w +win-hdr+ 4) ry)
  (nw32 (+ w +win-hdr+ 8) gx) (nw32 (+ w +win-hdr+ 12) gy)
  (nw32 (+ w +win-hdr+ 16) bx) (nw32 (+ w +win-hdr+ 20) by)
  (nw32 (+ w +win-hdr+ 24) wx) (nw32 (+ w +win-hdr+ 28) wy)
  (nw32 (+ w +win-hdr+ 32) min) (nw32 (+ w +win-hdr+ 36) max) 0)
(defhook nvn-window-get-hdr-display-metadata "nvnWindowGetHdrDisplayMetadata"
  :family window :ret :void
  :args ((w :addr) (rx :addr) (ry :addr) (gx :addr) (gy :addr) (bx :addr) (by :addr) (wx :addr) (wy :addr) (min :addr) (max :addr))
  (when (/= rx 0) (nw32 rx (nr32 (+ w +win-hdr+))))
  (when (/= ry 0) (nw32 ry (nr32 (+ w +win-hdr+ 4))))
  (when (/= gx 0) (nw32 gx (nr32 (+ w +win-hdr+ 8))))
  (when (/= gy 0) (nw32 gy (nr32 (+ w +win-hdr+ 12))))
  (when (/= bx 0) (nw32 bx (nr32 (+ w +win-hdr+ 16))))
  (when (/= by 0) (nw32 by (nr32 (+ w +win-hdr+ 20))))
  (when (/= wx 0) (nw32 wx (nr32 (+ w +win-hdr+ 24))))
  (when (/= wy 0) (nw32 wy (nr32 (+ w +win-hdr+ 28))))
  (when (/= min 0) (nw32 min (nr32 (+ w +win-hdr+ 32))))
  (when (/= max 0) (nw32 max (nr32 (+ w +win-hdr+ 36)))) 0)
(defhook nvn-window-set-hdr-content-metadata "nvnWindowSetHdrContentMetadata"
  :family window :ret :void :args ((w :addr) (max-cll :f32) (max-fall :f32))
  (setq *nvn-win-hdr-used* 1)
  (nw32 (+ w +win-hdr+ 40) max-cll) (nw32 (+ w +win-hdr+ 44) max-fall) 0)
(defhook nvn-window-get-hdr-content-metadata "nvnWindowGetHdrContentMetadata"
  :family window :ret :void :args ((w :addr) (max-cll :addr) (max-fall :addr))
  (when (and (/= w 0) (/= max-cll 0)) (nw32 max-cll (nr32 (+ w +win-hdr+ 40))))
  (when (and (/= w 0) (/= max-fall 0)) (nw32 max-fall (nr32 (+ w +win-hdr+ 44)))) 0)
(defhook nvn-window-acquire-texture "nvnWindowAcquireTexture"
  :family window :ret :i32 :args ((w :addr) (sync :addr) (index :addr)) :nvn-ret nvn-nvnwindowacquiretextureresult :nvn-args (nvn-nvnwindow* nvn-nvnsync* nvn-int*)
  (nvn-window-acquire-texture w sync index))

(defhook nvn-queue-acquire-texture "nvnQueueAcquireTexture"
  :family queue :ret :i32 :args ((q :addr) (w :addr) (index :addr)) :nvn-ret nvn-nvnqueueacquiretextureresult :nvn-args (nvn-nvnqueue* nvn-nvnwindow* nvn-int*)
  (nvn-queue-acquire-texture q w index))
(defhook nvn-queue-present-texture "nvnQueuePresentTexture"
  :family queue :ret :void :args ((q :addr) (w :addr) (index :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue* nvn-nvnwindow* nvn-int)
  (nvn-queue-present-texture q w index))
