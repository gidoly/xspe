;;;; d3d12video.lisp - the media state's Direct3D 12 Video back end (tools/ctil/resolute/media/meddx12.c)
;;;; as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, docs/media.md. The back end's steps for GPU-native video decode via
;;;; ID3D12VideoDevice / ID3D12VideoDecoder / ID3D12VideoDecodeCommandList. A picture's headers are parsed
;;;; with derived mfmt.h parsers (src/lib/mediafmt/), packed into DXVA picture/qmatrix/slice descriptors,
;;;; submitted on the VIDEO_DECODE command queue (an :issue returning before the engine finishes), and left
;;;; GPU-resident in a DXGI_FORMAT_NV12 texture so shared grv compute shaders sample Y/UV directly with
;;;; zero CPU frame copy. On-demand staging readback runs only when host-media-image or a CPU caller asks.
;;;;
;;;; Costs: placeholder upper-bound estimates until profiled on live D3D12 Video hardware via media_dx12video.

(in-package :isel)

(defhostisa d3d12video
  :row ("XSPE_MEDIA_HOST" "d3d12video")
  :clock :monotonic
  :resources ((staging :slots 3)                   ; upload bitstream ring buffers (256-byte aligned)
              (decoder :slots 16)                  ; active ID3D12VideoDecoder streams (CTIL_MEDIA_MAX)
              (picture :slots 24)                  ; GPU-resident DXGI_FORMAT_NV12 DPB textures (CTIL_MEDIA_SLOTS)
              (engine :slots 1))                   ; D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE queue
  :sources ((vdq :kind :fence)))                   ; ID3D12Fence signalled on VIDEO_DECODE queue completion

;; guest packet bytes staged into the stream's buffer (memcpy)
(defhostcmd d3d12video stage
  :kind :work :reads () :writes (staging)
  :cost (:cpu 0 :per ((bytes 82))))

;; derived mfmt.h header parse + DPB/POC/RefPicList update + DXVA_PicParams/Qmatrix/Slice_Short pack: CPU only
(defhostcmd d3d12video pack
  :kind :work :reads (staging) :writes (decoder)
  :cost-by-size ((qcif :cpu 12000) (qvga :cpu 10000) (hd720 :cpu 15000)))

;; DecodeFrame + ExecuteCommandLists + Signal on D3D12_COMMAND_LIST_TYPE_VIDEO_DECODE queue: non-blocking issue
(defhostcmd d3d12video submit
  :kind :issue :on :cpu :reads (staging decoder) :writes (picture) :gives decoded
  :holds (staging :until decoded)
  :cost-by-size ((qcif :cpu 18000) (qvga :cpu 18000) (hd720 :cpu 25000)))

;; hardware video decode engine pass into GPU-resident DXGI_FORMAT_NV12 texture
(defhostcmd d3d12video engine
  :kind :work :on :gpu :takes decoded :reads (staging decoder) :writes (picture)
  :cost-by-size ((qvga :gpu 400000) (hd720 :gpu 800000)))

;; ID3D12Fence wait on VIDEO_DECODE completion (GPU-side Queue::Wait for VIC compute, CPU wait only on readback)
(defhostcmd d3d12video wait
  :kind :wait :on :vdq :takes decoded)

;; optional on-demand CopyTextureRegion to READBACK heap when CPU planes are requested (0 on GPU-native path)
(defhostcmd d3d12video readback
  :kind :work :reads (picture)
  :cost (:cpu 0 :per ((bytes 120))))

;; decode as the HLE asks it (host_media_decode): stage, pack, submit; picture stays GPU-resident
(defhostcmd d3d12video decode
  :kind :sync :on :cpu
  :splits ((stage staging) (pack decoder) (submit decoder :gives decoded)))

;; flush as the HLE asks it (host_media_flush): emit held DPB pictures in output order
(defhostcmd d3d12video flush
  :kind :sync :on :cpu
  :splits ((wait decoded)))
