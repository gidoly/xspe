;;;; vt.lisp - the media state's Apple VideoToolbox + Metal back end (tools/ctil/resolute/media/medvt.m) as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; UNVERIFIED on Apple Silicon HW: placeholder cost estimates until profiled on macOS/iOS Apple Silicon.
;;;;
;;;; A picture's Annex-B access unit is framed to AVCC on the CPU via the derived mfmt.h parsers (medvt_avcc.h,
;;;; zero FFmpeg), submitted asynchronously to the Apple Media Engine via VTDecompressionSessionDecodeFrame
;;;; (:issue), decoded into an IOSurface-backed NV12 CVPixelBuffer on the hardware engine, waited on via the
;;;; VideoToolbox completion callback (:wait), and bound directly to Metal R8Unorm/RG8Unorm textures via
;;;; CVMetalTextureCacheCreateTextureFromImage (zero CPU frame copy). CPU readback (CVPixelBufferLockBaseAddress)
;;;; is priced separately and only runs on demand when host-media-sample or host-media-image requests CPU bytes.

(in-package :isel)

(defhostisa vt-metal
  :row ("XSPE_MEDIA_HOST" "vt")
  :clock :monotonic
  :resources ((staging :slots 16)                  ; staged Annex-B packet buffer per stream (CTIL_MEDIA_MAX)
              (avcc :slots 16)                     ; length-prefixed AVCC buffer per stream
              (session :slots 16)                  ; VTDecompressionSessionRef per stream
              (surface :slots 24)                  ; IOSurface-backed NV12 CVPixelBuffer + CVMetalTexture pair
              (engine :slots 1))                   ; Apple Media Engine HW video decoder
  :sources ((ame :kind :fence)))                   ; VTDecompressionSession async completion callback

;; packet bytes staged from guest memory: memcpy, same baseline as ffmpeg/i915
(defhostcmd vt-metal stage
  :kind :work :reads () :writes (staging)
  :cost (:cpu 0 :per ((bytes 82))))

;; Annex-B -> AVCC framing and SPS/PPS check via derived mfmt.h (medvt_avcc.h): CPU only, zero FFmpeg
(defhostcmd vt-metal frame-avcc
  :kind :work :reads (staging) :writes (avcc)
  :cost (:cpu 1500 :per ((bytes 40))))

;; VTDecompressionSessionDecodeFrame (async) -> Apple Media Engine: UNVERIFIED placeholder estimates
(defhostcmd vt-metal submit
  :kind :issue :on :cpu :reads (avcc session) :writes (surface) :gives decoded
  :holds (avcc :until decoded)
  :cost-by-size ((qcif :cpu 12000) (qvga :cpu 14000) (hd720 :cpu 22000)))

;; Apple Media Engine HW decode into IOSurface NV12: UNVERIFIED placeholder estimates
(defhostcmd vt-metal engine
  :kind :work :on :gpu :takes decoded :reads (avcc session) :writes (surface)
  :cost-by-size ((qvga :gpu 450000) (hd720 :gpu 650000)))

;; wait for VTDecompressionSession async completion callback
(defhostcmd vt-metal wait
  :kind :wait :on :ame :takes decoded)

;; CVMetalTextureCacheCreateTextureFromImage (R8Unorm Y + RG8Unorm UV): zero CPU frame copy
(defhostcmd vt-metal bind-metal
  :kind :work :on :cpu :reads (surface)
  :cost (:cpu 3500))

;; on-demand CVPixelBufferLockBaseAddress + CPU plane access (only when host-media-sample / image asks)
(defhostcmd vt-metal readback
  :kind :work :on :cpu :reads (surface)
  :cost (:cpu 2000 :per ((bytes 82))))

;; host_media_decode (GPU-native path: zero CPU frame copy, ends at bind-metal)
(defhostcmd vt-metal decode
  :kind :sync :on :cpu
  :splits ((stage staging) (frame-avcc avcc) (submit avcc :gives decoded) (wait decoded) (bind-metal surface)))

;; host_media_flush: drain delayed frames from VTDecompressionSession and bind to Metal
(defhostcmd vt-metal flush
  :kind :sync :on :cpu
  :splits ((wait decoded) (bind-metal surface)))
