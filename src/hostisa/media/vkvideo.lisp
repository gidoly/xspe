;;;; vkvideo.lisp - the media state's Vulkan Video back end (tools/ctil/resolute/media/medvk.c) as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, docs/media.md. Models VK_KHR_video_queue + VK_KHR_video_decode_queue
;;;; (H.264 via VK_KHR_video_decode_h264; structured for H.265, VP9, and AV1 via
;;;; VK_KHR_video_decode_{h265,vp9,av1}). Bitstream syntax is parsed on the CPU by the
;;;; derived parsers (src/lib/mediafmt/h264.lisp -> mfmt.h), submitted on the video decode
;;;; queue (:issue, non-blocking), decoded in GPU silicon into a GPU-resident NV12 VkImage
;;;; (:work on :gpu), waited on via VkFence (:wait on :vkq), and either consumed directly by
;;;; the shared grv compute VIC shader (src/present/vicgrv.lisp, 0 CPU readback) or copied
;;;; back to linear host staging on demand (:work readback).

(in-package :isel)

(defhostisa vkvideo
  :row ("XSPE_MEDIA_HOST" "vkvideo")
  :clock :monotonic
  :resources ((staging :slots 3)                   ; host-visible bitstream buffers in flight
              (dpb :slots 17)                      ; H.264/HEVC/AV1 reference picture slots in VRAM
              (picture :slots 24)                  ; decoded NV12 GPU output surfaces
              (engine :slots 1))                   ; VK_QUEUE_VIDEO_DECODE_BIT_KHR
  :sources ((vkq :kind :fence)))                   ; VkFence signalled by video decode submit

;; copy guest bitstream into host-visible VK_BUFFER_USAGE_VIDEO_DECODE_SRC_BIT_KHR staging
(defhostcmd vkvideo stage
  :kind :work :reads () :writes (staging)
  :cost (:cpu 0 :per ((bytes 80))))

;; parse NAL/SPS/PPS/slice headers via derived mfmt.h and build DPB/picture parameters
(defhostcmd vkvideo parse
  :kind :work :reads (staging) :writes (dpb)
  :cost-by-size ((qcif :cpu 15000) (qvga :cpu 12000) (hd720 :cpu 18000)))

;; vkCmdBeginVideoCodingKHR + vkCmdDecodeVideoKHR + vkCmdEndVideoCodingKHR + vkQueueSubmit
(defhostcmd vkvideo submit
  :kind :issue :on :cpu :reads (staging dpb) :writes (picture) :gives decoded
  :holds (staging :until decoded)
  :cost-by-size ((qcif :cpu 25000) (qvga :cpu 25000) (hd720 :cpu 35000)))

;; fixed-function GPU video decode silicon (NVDEC / VCN / QuickSync)
(defhostcmd vkvideo engine
  :kind :work :on :gpu :takes decoded :reads (staging dpb) :writes (picture)
  :cost-by-size ((qvga :gpu 250000) (hd720 :gpu 450000)))

;; vkWaitForFences on the video decode submission
(defhostcmd vkvideo wait
  :kind :wait :on :vkq :takes decoded)

;; optional linear readback to CPU staging (skipped when consumed directly on GPU by vicgrv)
(defhostcmd vkvideo readback
  :kind :work :reads (picture)
  :cost (:cpu 0 :per ((bytes 120))))

;; host_media_decode: stage, parse, submit to GPU video queue, wait, optional readback
(defhostcmd vkvideo decode
  :kind :sync :on :cpu
  :splits ((stage staging) (parse dpb) (submit dpb :gives decoded) (wait decoded) (readback picture)))

;; host_media_flush: drain held reorder pictures in display order
(defhostcmd vkvideo flush
  :kind :sync :on :cpu
  :splits ((wait decoded) (readback picture)))
