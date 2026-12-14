;;;; ffmpeg.lisp - the media state's ffmpeg back end (tools/ctil/resolute/media/medffm.c) as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, docs/media.md "Priced as a command ISA". libavcodec's decode is avcodec_send_packet then
;;;; avcodec_receive_frame; libswscale's conversion is sws_scale. With one thread a decoder (the media state
;;;; opens them so) the decode runs on the calling thread inside send-packet: a :sync command, whose cost is
;;;; the codec's, and receive-frame only hands the frame over. With FFmpeg's frame threads (not built: each
;;;; adds a frame of delay) send-packet is an :issue to a worker and receive-frame a :wait on it, the frame
;;;; THREADS - 1 packets late; with slice threads (built: an H.264 stream with several slices a picture, up to
;;;; XSPE_MEDIA_SLICE_THREADS) the decode is split across workers inside send-packet and still :sync. Declarations only: the media state's calls are the HLE's, not a solver's table yet.
;;;;
;;;; Costs: tests/media/bench.c (media_bench, label bench), fbsd-srv (FreeBSD 15, i5-9400, 6 cores), FFmpeg
;;;; 9.0.2 as cmake/ffmpeg.cmake builds it (x86-64 assembly on), 2026-12-09, ns. The host was shared (load
;;;; average about 21 on 6 cores while measured): medians and p99s of single calls over 3 s of passes over
;;;; tests/media/data's streams, read as upper bounds; the bench's "fastest pass" figures are within 10% of
;;;; the medians but for H.264's (docs/media.md, "The baseline"). The codecs without a stream in the repo
;;;; (ATRAC3, ATRAC3plus, ATRAC9, VP8, VP9) have no measured cost.

(in-package :isel)

(defhostisa ffmpeg
  :row ("XSPE_MEDIA_HOST" "ffmpeg")
  :clock :monotonic
  :resources ((decoder :slots 16)                  ; a stream's AVCodecContext (CTIL_MEDIA_MAX)
              (staging :slots 16)                  ; its input, handed to libavcodec by reference
              (picture :slots 24)                  ; a stream's picture slots (CTIL_MEDIA_SLOTS, get_buffer2)
              (sws :slots 16))                     ; its kept SwsContext
  :sources ((worker :kind :thread)))               ; a frame thread's completion (frame threads, unbuilt)

;; a decoder made: avcodec_open2 builds the codec's tables and contexts; AAC's open is the dear one
(defhostcmd ffmpeg open
  :kind :sync :on :cpu :writes (decoder)
  :cost-by-codec ((h264 :cpu 6272 :p99 11258) (jpeg :cpu 12469 :p99 16980) (mp3 :cpu 1982 :p99 2850)
                  (aac :cpu 254473 :p99 2194443)))

;; the packet into the staging: guest memory copied (host_media_input) or put a byte at a time (host_media_put)
(defhostcmd ffmpeg stage
  :kind :work :reads () :writes (staging)
  :cost (:cpu 0 :per ((bytes 82))))              ; memcpy, 82 ns a thousand bytes (64 KiB copies)

;; the staging's reference given to libavcodec: one thread, the decode itself; the picture into a slot
(defhostcmd ffmpeg send-packet
  :kind :sync :on :cpu :reads (staging) :writes (decoder picture) :gives decoded
  :holds (staging :until decoded)                ; the decoder may keep a packet it has not finished
  :cost-by-codec ((h264 :cpu 92472 :p99 281437)    ; 176x144 High, CABAC, 2 B-frames: 30 access units
                  (jpeg :cpu 166220 :p99 971103)   ; 320x240 4:2:0 baseline
                  (mp3 :cpu 28594 :p99 36681)      ; a 48 kHz stereo layer III frame, fixed point
                  (aac :cpu 7339 :p99 10960))      ; a 48 kHz stereo LC frame
  :on-mode ((:one-thread :never-waits t)
            (:slice-threads :never-waits t)
            (:frame-threads :issue t :gives frame-done :delay-packets (- threads 1))))

(defhostcmd ffmpeg receive-frame
  :kind :sync :on :cpu :takes decoded :reads (decoder) :writes (picture)
  :cost-by-codec ((h264 :cpu 428 :p99 856) (jpeg :cpu 396 :p99 1972) (mp3 :cpu 336 :p99 852) (aac :cpu 331 :p99 465))
  :on-mode ((:one-thread :never-waits t)
            (:frame-threads :wait t :takes frame-done :on :thread)))   ; ff_thread_receive_frame's condition wait

;; the decode as the HLE asks it: both, one call (host_media_decode)
(defhostcmd ffmpeg decode
  :kind :sync :on :cpu
  :splits ((stage staging) (send-packet staging :gives decoded) (receive-frame decoded)))

;; libswscale into guest memory (host_media_image), for the images a guest reads back: SWS_BILINEAR |
;; FULL_CHR_H_INT to RGBA, the SIMD path (subsampled chroma repeated), its context kept a stream; 0.48 ns a pixel
;; (176x144 and 320x240 alike; the accurate path, SWS_ACCURATE_RND, 6.2). Video is not converted here: its planes
;; are the presenter's to sample (docs/media.md, "Copies")
(defhostcmd ffmpeg sws-scale
  :kind :sync :on :cpu :reads (picture sws) :writes ()
  :cost (:cpu 0 :per ((pixels 480))))

;; grey from a full-range Y: the plane's rows copied, as stage's memcpy
(defhostcmd ffmpeg plane-copy
  :kind :work :reads (picture)
  :cost (:cpu 0 :per ((bytes 82))))
