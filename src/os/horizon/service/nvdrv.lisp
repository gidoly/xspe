;;;; nvdrv.lisp - nvdrv: the nvhost devices' fds, syncpoints and their events, the GPU channels' submissions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/nvdrv.c, nvdrv.h,
;;;; nvdrv_ctrl.h, nvdrv_ctrl_gpu.h and nvdrv_gpu.h ([SCARLETNX]); see
;;;; nvmem.lisp for Eden's files and copyright lines, which are this file's
;;;; too.
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's nvdrv.swipc first declared it (src/os/horizon/ipc/ifaces.lisp): nvdrv, nvdrv:a, nvdrv:s and
;;;; nvdrv:t serve the same commands.
;;;;
;;;;   * Open: an fd (1 to 255) for /dev/nvmap, nvhost-as-gpu, nvhost-ctrl,
;;;;     nvhost-ctrl-gpu or nvhost-gpu; any other path opens all the same,
;;;;     and its ioctls are answered with success (said once each). Close
;;;;     of an fd that is not open, as an ioctl on one, answers 8.
;;;;   * Ioctl, Ioctl2 (a second input) and Ioctl3 (a second output): the
;;;;     argument through the scratch buffer (nvmem.lisp). Its size is the
;;;;     one the ioctl number gives, else the larger buffer's; as-gpu and a
;;;;     GPU channel read up to the input's size past it.
;;;;   * Syncpoints and channels are the GPU device's
;;;;     (src/dev/gpu/nvgpu/syncpt.lisp): nvdrv keeps no syncpoint state (the
;;;;     maintainer's answer to question 2 of PR #221). An nvhost-gpu fd
;;;;     opens a channel on its first use, and the channel's number is its
;;;;     syncpoint's id, from 20 to 127. None free: the fd gets none.
;;;;   * nvhost-ctrl: each fd has 64 event slots, each with its kernel
;;;;     event at a fixed place (params.lisp, +EV-NV-CTRL+: the maintainer's
;;;;     answer to question 3 of PR #221), and another fd its events 1 to 3
;;;;     (+EV-NV-FD+). A slot is registered with EVENT_REGISTER or
;;;;     QueryEvent, until the fd closes. EVENT_WAIT_ASYNC arms a
;;;;     registered slot for a syncpoint's value and answers Timeout with the event
;;;;     value naming the slot (1 << 28 | the id's 12 bits << 16 | slot);
;;;;     each increment signals and disarms the armed slots whose value is
;;;;     reached. CLEAR_WAIT, UNREGISTER and KILL disarm and clear.
;;;;   * nvhost-ctrl-gpu: what the Tegra X1's GM20B reports.
;;;;   * nvhost-gpu: SUBMIT_GPFIFO (the entries after the header) and
;;;;     SUBMIT_GPFIFO_EX (the entries in Ioctl2's second input) queue a
;;;;     job on the channel (src/dev/gpu/nvgpu/puller.lisp): a fence wait
;;;;     first with FENCE_WAIT, the host's 2 increments after the entries
;;;;     with FENCE_INCREMENT. The fence answered promises every increment:
;;;;     the host's, and with INCREMENT_VALUE the fence value's, which the
;;;;     entries make themselves. The queue then runs, before the reply.
;;;;
;;;; When the GPU runs, the mode decides (the gpu-thread switch, the
;;;; maintainer's answer to question C1):
;;;;
;;;;   * mle (the switch off): on the calling thread, at each submission,
;;;;     at each increment the CPU makes, and at each services tick (a wait
;;;;     that a CPU write ends, or the 2 s that end any wait).
;;;;   * hle (the switch on): on a GPU thread of its own, unit +NV-GPU-UNIT+
;;;;     of the thread machinery (src/core/sched), which in the host mode has its
;;;;     own host thread, as the PS3's SPUs have. A submission, an increment
;;;;     of the CPU and the services tick wake it; its turn takes the
;;;;     machine lock, as a call does, and runs the queue while the guest
;;;;     threads run their code. With jobs still queued (a stream that waits
;;;;     for memory or a syncpoint) it looks again each +NV-GPU-POLL+
;;;;     microseconds. In the deterministic mode its turn comes before each
;;;;     pick (os-tick), and when no thread is ready.
;;;;
;;;; In both, a wait for a syncpoint and Close run the GPU on the calling
;;;; thread first, and a CPU increment signals the slots it reaches at once.
;;;;
;;;; A wait that blocks: SYNCPT_WAIT, SYNCPT_WAITEX and EVENT_WAIT with a
;;;; timeout (in ms; one past 2^31 has none) block the thread in ScarletNX
;;;; until the value or the time comes. Here the GPU runs first; for a
;;;; value still not reached the mode decides (the nv-short-wait switch,
;;;; the maintainer's answer to question C2):
;;;;
;;;;   * mle (the switch off): the request parks in the kernel (its
;;;;     request-park), on the syncpoint and the value, with the timeout as
;;;;     its deadline. Each check of the armed slots (after each run of the
;;;;     GPU, after each increment of the CPU) lets the requests whose value
;;;;     is reached come again; a deadline that passes does too. The request
;;;;     that comes again is answered: Success with the value, or Timeout
;;;;     when its time ran out first (counted, *NV-LATE-WAITS*).
;;;;   * hle (the switch on): Timeout at once (counted, *NV-SHORT-WAITS*,
;;;;     said once).
;;;;
;;;; The GA10F's (the Switch 2's GPU model, src/dev/gpu/nvgpu/model/ga10f.lisp),
;;;; as [SCARLETNX] answers a Switch 2 program (nvdrv.c; the cases of
;;;; tests/nvdrv_service.c):
;;;;
;;;;   * nvhost-ctrl-gpu: GET_CHARACTERISTICS of 0xE0+ bytes (0xC0E04705,
;;;;     and HOS 22.0.0+'s 0xC0E84705) gives the Ampere's characteristics
;;;;     (0xD0 or 0xD8 bytes) in Ioctl3's second output only
;;;;     (gpu_characteristics_s2), the classes the model's tables'; the
;;;;     request of 0xB0 bytes gives the GM20B's still, as ScarletNX's does.
;;;;     GET_TPC_MASKS gives six TPCs (0x3F); NUM_VSMS in its read and
;;;;     write form the {gpc, tpc} of twelve SMs, two in each TPC (24 bytes);
;;;;     GET_ENGINE_INFO (0x1F) the graphics, the graphics copy and the
;;;;     asynchronous copy engines.
;;;;   * nvhost-gpu: OPEN (0x20) succeeds; SET_PREEMPTION_MODE (0x1F) accepts
;;;;     the graphics and compute preemption modes (8 bytes);
;;;;     GET_USER_SYNCPOINT (0x1E) gives the channel's syncpoint at 8 and a
;;;;     GPU address of 0.
;;;;   * /dev/nvhost-tsg-gpu: a TSG groups channel fds. BIND_CHANNEL (1) and
;;;;     BIND_CHANNEL_EX (0xB, a subcontext below 64 and 16 bytes of 0) bind
;;;;     a GPU fd that no TSG has, UNBIND_CHANNEL (2) frees one this TSG has;
;;;;     another fd, a bound one or a bad subcontext is refused. Command 8
;;;;     takes a word that is not 0. The binding changes nothing here: the
;;;;     channels run in order already. Closing either fd ends it.
;;;;   * the GPU's address space: its GPU addresses below the end of the
;;;;     guest's space kept for fixed maps (nvmem.lisp).
;;;;
;;;;   * host1x channels (/dev/nvhost-nvdec, /dev/nvhost-vic, /dev/nvhost-nvjpg):
;;;;     32-bit IOVA map/unmap, syncpoints, 12-byte nvhost_cmdbuf submits, NVDEC
;;;;     H.264/VP8/VP9 decode, VIC composition, and GPU cache invalidation.

(in-package :os.horizon.service)

(defconstant nv-fds +nv-fds+)
(defconstant dev-none 0)
(defconstant dev-nvmap 1)
(defconstant dev-as 2)
(defconstant dev-ctrl 3)
(defconstant dev-ctrlgpu 4)
(defconstant dev-gpu 5)
(defconstant dev-other 6)
(defconstant dev-tsg 7)                 ; the GA10F's /dev/nvhost-tsg-gpu
;; ScarletNX host1x channels (nvhost-nvdec, nvhost-vic, nvhost-nvjpg verified; nvhost-nvenc, nvhost-msenc
;; and Ounce / Horizon control/profiler paths UNVERIFIED)
(defconstant dev-nvdec 8)
(defconstant dev-vic 9)
(defconstant dev-nvjpg 10)
(defconstant dev-nvenc 11)
(defconstant dev-msenc 12)
(defconstant dev-prof 13)
(defconstant dev-sched 14)
(defconstant dev-nvdisp 15)
(defconstant dev-h1x-ctrl 16)
(defconstant h1x-syncpts 16)
(defconstant +h1x-chans+ 32)
(defconstant +h1x-regs+ #x400)
(defconstant nv-slots +nv-ctrl-slots+)  ; a ctrl fd's event slots
(defconstant nv-chev +nv-fd-events+)    ; another fd's events, ids 1 to 3

(declaim (type (simple-array u8 (256)) *nvf-dev* *nvf-subctx* *nvf-h1x-ch*)
         (type (simple-array u8 (32)) *h1x-used*)
         (type (simple-array u32 (32)) *h1x-cls* *h1x-method* *h1x-payload*)
         (type (simple-array u32 (32768)) *h1x-regs*)
         (type (simple-array u32 (256)) *nvf-tsg*)
         (type (simple-array u32 (256)) *nvf-chan*)
         (type (simple-array u32 (4096)) *nvf-h1x-sp*)
         (type (simple-array u64 (256)) *nvf-user* *nvev-reg* *nvev-armed*)
         (type (simple-array u32 (16384)) *nvev-id* *nvev-thresh*)
         (type (simple-array u8 (128)) *nv-sess-init*)
         (type (simple-array u64 (128)) *nv-sess-aruid*)
         (type u64 *nv-short-waits* *nv-parked-waits* *nv-late-waits*
                   *h1x-vic-jobs* *h1x-nvdec-jobs* *h1x-nvjpg-jobs*))
(defparameter *nvf-dev* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *nvf-chan* (make-array 256 :element-type 'u32 :initial-element 0))     ; a GPU fd's channel
(defparameter *nvf-h1x-ch* (make-array 256 :element-type 'u8 :initial-element 0))    ; 1 + host1x channel slot
(defparameter *h1x-used* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *h1x-cls* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-method* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-payload* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-regs* (make-array 32768 :element-type 'u32 :initial-element 0))
(defparameter *nvf-h1x-sp* (make-array 4096 :element-type 'u32 :initial-element 0)) ; host1x channel syncpoints
(defparameter *nvf-user* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *nvf-tsg* (make-array 256 :element-type 'u32 :initial-element 0))      ; a GPU fd's TSG fd, 0: none
(defparameter *nvf-subctx* (make-array 256 :element-type 'u8 :initial-element 0))    ; and its subcontext
(defparameter *nv-sess-init* (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *nv-sess-aruid* (make-array 128 :element-type 'u64 :initial-element 0))
(defparameter *h1x-vic-jobs* 0)
(defparameter *h1x-nvdec-jobs* 0)
(defparameter *h1x-nvjpg-jobs* 0)

(declaim (type (simple-array s32 (32)) *h1x-dec-h*)
         (type (simple-array u32 (32)) *h1x-dec-app* *h1x-last-hdr-n*)
         (type (simple-array u8 (16384)) *h1x-last-hdr*)
         (type (simple-array u8 (512)) *nvdec-hdr-buf* *nvdec-rbsp*)
         (type (simple-array u8 (16)) *nvdec-zig4*)
         (type (simple-array u8 (64)) *nvdec-zig8*)
         (type (simple-array u8 (1972)) *vp9-default-probs* *vp9-new-probs* *vp9-old-probs*)
         (type (simple-array u8 (8192)) *vp9-comp*)
         (type (simple-array u8 (16384)) *vp9-out*)
         (type (simple-array u64 (256)) *vp9-ref-surf* *vp9-ref-age*)
         (type (simple-array u64 (32)) *vp9-frame-no*)
         (type (simple-array (signed-byte 32) (128)) *vp9-lf-ref*)
         (type (simple-array (signed-byte 32) (64)) *vp9-lf-mode*)
         (type (simple-array u8 (3200)) *vp9-last-seg*)
         (type (simple-array u8 (8)) *vic-sl-on* *vic-sl-vu* *vic-sl-mat-en*)
         (type (simple-array u32 (8)) *vic-sl-mat-sh* *vic-sl-sx0* *vic-sl-sy0* *vic-sl-dx0* *vic-sl-dy0*
                                      *vic-sl-w* *vic-sl-h* *vic-sl-alpha* *vic-sl-clo* *vic-sl-chi*
                                      *vic-sl-iy-pitch* *vic-sl-iy-h* *vic-sl-iy-bh* *vic-sl-iy-blk*
                                      *vic-sl-ic-pitch* *vic-sl-ic-h* *vic-sl-ic-bh* *vic-sl-ic-blk*)
         (type (simple-array u64 (8)) *vic-sl-iy-p* *vic-sl-iy-lim* *vic-sl-ic-p* *vic-sl-ic-lim*)
         (type (simple-array (signed-byte 32) (96)) *vic-sl-mat*))

(defparameter *h1x-dec-h* (make-array 32 :element-type 's32 :initial-element -1))
(defparameter *h1x-dec-app* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-last-hdr-n* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *h1x-last-hdr* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *nvdec-hdr-buf* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *nvdec-rbsp* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *nvdec-zig4*
  (make-array 16 :element-type 'u8 :initial-contents '(0 1 4 8 5 2 3 6 9 12 13 10 7 11 14 15)))
(defparameter *nvdec-zig8*
  (make-array 64 :element-type 'u8
              :initial-contents '(0 1 8 16 9 2 3 10 17 24 32 25 18 11 4 5 12 19 26 33 40 48 41 34 27 20 13 6 7 14 21
                                  28 35 42 49 56 57 50 43 36 29 22 15 23 30 37 44 51 58 59 52 45 38 31 39 46 53 60 61
                                  54 47 55 62 63)))
(defparameter *vp9-new-probs* (make-array 1972 :element-type 'u8 :initial-element 0))
(defparameter *vp9-old-probs* (make-array 1972 :element-type 'u8 :initial-element 0))
(defparameter *vp9-comp* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *vp9-out* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *vp9-ref-surf* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *vp9-ref-age* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *vp9-frame-no* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *vp9-lf-ref* (make-array 128 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp9-lf-mode* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp9-last-seg* (make-array 3200 :element-type 'u8 :initial-element 0))
(defparameter *vic-sl-on* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *vic-sl-vu* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *vic-sl-mat-en* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *vic-sl-mat-sh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-sx0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-sy0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-dx0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-dy0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-w* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-h* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-alpha* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-clo* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-chi* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-iy-pitch* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-iy-h* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-iy-bh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-iy-blk* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-ic-pitch* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-ic-h* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-ic-bh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-ic-blk* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-sl-iy-p* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-sl-iy-lim* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-sl-ic-p* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-sl-ic-lim* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-sl-mat* (make-array 96 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp9-default-probs*
  (make-array 1972 :element-type 'u8
    :initial-contents '(
      65 32 18 144 162 194 41 51 98 132 68 18 165 217 196 45 40 78 173 80 19 176 240 193
      64 35 46 221 135 38 194 248 121 96 85 29 199 122 141 0 147 63 159 0 148 133 118 0
      121 104 114 0 174 73 87 0 92 41 83 0 82 99 50 0 53 39 39 0 177 58 59 0
      68 26 63 0 52 79 25 0 17 14 12 0 222 34 30 0 72 16 44 0 58 32 12 0
      10 7 6 0 195 29 183 84 49 136 8 42 71 0 0 0 0 0 0 0 0 0 31 107
      169 35 99 159 17 82 140 8 66 114 2 44 76 1 19 32 40 132 201 29 114 187 13 91
      157 7 75 127 3 58 95 1 28 47 69 142 221 42 122 201 15 91 159 6 67 121 1 42
      77 1 17 31 102 148 228 67 117 204 17 82 154 6 59 114 2 39 75 1 15 29 156 57
      233 119 57 212 58 48 163 29 40 124 12 30 81 3 12 31 191 107 226 124 117 204 25 99
      155 0 0 0 0 0 0 0 0 0 29 148 210 37 126 194 8 93 157 2 68 118 1 39
      69 1 17 33 41 151 213 27 123 193 3 82 144 1 58 105 1 32 60 1 13 26 59 159
      220 23 126 198 4 88 151 1 66 114 1 38 71 1 18 34 114 136 232 51 114 207 11 83
      155 3 56 105 1 33 65 1 17 34 149 65 234 121 57 215 61 49 166 28 36 114 12 25
      76 3 16 42 214 49 220 132 63 188 42 65 137 0 0 0 0 0 0 0 0 0 85 137
      221 104 131 216 49 111 192 21 87 155 2 49 87 1 16 28 89 163 230 90 137 220 29 100
      183 10 70 135 2 42 81 1 17 33 108 167 237 55 133 222 15 97 179 4 72 135 1 45
      85 1 19 38 124 146 240 66 124 224 17 88 175 4 58 122 1 36 75 1 18 37 141 79
      241 126 70 227 66 58 182 30 44 136 12 34 96 2 20 47 229 99 249 143 111 235 46 109
      192 0 0 0 0 0 0 0 0 0 82 158 236 94 146 224 25 117 191 9 87 149 3 56
      99 1 33 57 83 167 237 68 145 222 10 103 177 2 72 131 1 41 79 1 20 39 99 167
      239 47 141 224 10 104 178 2 73 133 1 44 85 1 22 47 127 145 243 71 129 228 17 93
      177 3 61 124 1 41 84 1 21 52 157 78 244 140 72 231 69 58 184 31 44 137 14 38
      105 8 23 61 125 34 187 52 41 133 6 31 56 0 0 0 0 0 0 0 0 0 37 109
      153 51 102 147 23 87 128 8 67 101 1 41 63 1 19 29 31 154 185 17 127 175 6 96
      145 2 73 114 1 51 82 1 28 45 23 163 200 10 131 185 2 93 148 1 67 111 1 41
      69 1 14 24 29 176 217 12 145 201 3 101 156 1 69 111 1 39 63 1 14 23 57 192
      233 25 154 215 6 109 167 3 78 118 1 48 69 1 21 29 202 105 245 108 106 216 18 90
      144 0 0 0 0 0 0 0 0 0 33 172 219 64 149 206 14 117 177 5 90 141 2 61
      95 1 37 57 33 179 220 11 140 198 1 89 148 1 60 104 1 33 57 1 12 21 30 181
      221 8 141 198 1 87 145 1 58 100 1 31 55 1 12 20 32 186 224 7 142 198 1 86
      143 1 58 100 1 31 55 1 12 22 57 192 227 20 143 204 3 96 154 1 68 112 1 42
      69 1 19 32 212 35 215 113 47 169 29 48 105 0 0 0 0 0 0 0 0 0 74 129
      203 106 120 203 49 107 178 19 84 144 4 50 84 1 15 25 71 172 217 44 141 209 15 102
      173 6 76 133 2 51 89 1 24 42 64 185 231 31 148 216 8 103 175 3 74 131 1 46
      81 1 18 30 65 196 235 25 157 221 5 105 174 1 67 120 1 38 69 1 15 30 65 204
      238 30 156 224 7 107 177 2 70 124 1 42 73 1 18 34 225 86 251 144 104 235 42 99
      181 0 0 0 0 0 0 0 0 0 85 175 239 112 165 229 29 136 200 12 103 162 6 77
      123 2 53 84 75 183 239 30 155 221 3 106 171 1 74 128 1 44 76 1 17 28 73 185
      240 27 159 222 2 107 172 1 75 127 1 42 73 1 17 29 62 190 238 21 159 222 2 107
      172 1 72 122 1 40 71 1 18 32 61 199 240 27 161 226 4 113 180 1 76 129 1 46
      80 1 23 41 7 27 153 5 30 95 1 16 30 0 0 0 0 0 0 0 0 0 50 75
      127 57 75 124 27 67 108 10 54 86 1 33 52 1 12 18 43 125 151 26 108 148 7 83
      122 2 59 89 1 38 60 1 17 27 23 144 163 13 112 154 2 75 117 1 50 81 1 31
      51 1 14 23 18 162 185 6 123 171 1 78 125 1 51 86 1 31 54 1 14 23 15 199
      227 3 150 204 1 91 146 1 55 95 1 30 53 1 11 20 19 55 240 19 59 196 3 52
      105 0 0 0 0 0 0 0 0 0 41 166 207 104 153 199 31 123 181 14 101 152 5 72
      106 1 36 52 35 176 211 12 131 190 2 88 144 1 60 101 1 36 60 1 16 28 28 183
      213 8 134 191 1 86 142 1 56 96 1 30 53 1 12 20 20 190 215 4 135 192 1 84
      139 1 53 91 1 28 49 1 11 20 13 196 216 2 137 192 1 86 143 1 57 99 1 32
      56 1 13 24 211 29 217 96 47 156 22 43 87 0 0 0 0 0 0 0 0 0 78 120
      193 111 116 186 46 102 164 15 80 128 2 49 76 1 18 28 71 161 203 42 132 192 10 98
      150 3 69 109 1 44 70 1 18 29 57 186 211 30 140 196 4 93 146 1 62 102 1 38
      65 1 16 27 47 199 217 14 145 196 1 88 142 1 57 98 1 36 62 1 15 26 26 219
      229 5 155 207 1 94 151 1 60 104 1 36 62 1 16 28 233 29 248 146 47 220 43 52
      140 0 0 0 0 0 0 0 0 0 100 163 232 179 161 222 63 142 204 37 113 174 26 89
      137 18 68 97 85 181 230 32 146 209 7 100 164 3 71 121 1 45 77 1 18 30 65 187
      230 20 148 207 2 97 159 1 68 116 1 40 70 1 14 29 40 194 227 8 147 204 1 94
      155 1 65 112 1 39 66 1 14 26 16 208 228 3 151 207 1 98 160 1 67 117 1 41
      74 1 17 31 17 38 140 7 34 80 1 17 29 0 0 0 0 0 0 0 0 0 37 75
      128 41 76 128 26 66 116 12 52 94 2 32 55 1 10 16 50 127 154 37 109 152 16 82
      121 5 59 85 1 35 54 1 13 20 40 142 167 17 110 157 2 71 112 1 44 72 1 27
      45 1 11 17 30 175 188 9 124 169 1 74 116 1 48 78 1 30 49 1 11 18 10 222
      223 2 150 194 1 83 128 1 48 79 1 27 45 1 11 17 36 41 235 29 36 193 10 27
      111 0 0 0 0 0 0 0 0 0 85 165 222 177 162 215 110 135 195 57 113 168 23 83
      120 10 49 61 85 190 223 36 139 200 5 90 146 1 60 103 1 38 65 1 18 30 72 202
      223 23 141 199 2 86 140 1 56 97 1 36 61 1 16 27 55 218 225 13 145 200 1 86
      141 1 57 99 1 35 61 1 13 22 15 235 212 1 132 184 1 84 139 1 57 97 1 34
      56 1 14 23 181 21 201 61 37 123 10 38 71 0 0 0 0 0 0 0 0 0 47 106
      172 95 104 173 42 93 159 18 77 131 4 50 81 1 17 23 62 147 199 44 130 189 28 102
      154 18 75 115 2 44 65 1 12 19 55 153 210 24 130 194 3 93 146 1 61 97 1 31
      50 1 10 16 49 186 223 17 148 204 1 96 142 1 53 83 1 26 44 1 11 17 13 217
      212 2 136 180 1 78 124 1 50 83 1 29 49 1 14 23 197 13 247 82 17 222 25 17
      162 0 0 0 0 0 0 0 0 0 126 186 247 234 191 243 176 177 234 104 158 220 66 128
      186 55 90 137 111 197 242 46 158 219 9 104 171 2 65 125 1 44 80 1 17 91 104 208
      245 39 168 224 3 109 162 1 79 124 1 50 102 1 43 102 84 220 246 31 177 231 2 115
      180 1 79 134 1 55 77 1 60 79 43 243 240 8 180 217 1 115 166 1 84 121 1 51
      67 1 16 6 235 162 36 255 34 3 149 144 2 173 34 0 7 145 85 0 7 166 63 0
      7 94 66 0 8 64 46 0 17 81 31 0 25 29 30 0 9 102 187 225 239 183 119 96
      41 33 16 77 74 142 142 172 170 238 247 50 126 123 221 226 3 136 37 5 52 13 20 152
      15 101 100 66 192 128 64 32 64 96 128 128 224 144 192 168 192 176 192 198 198 245 216 128
      176 160 176 176 192 198 198 208 216 208 136 140 148 160 176 192 224 234 234 240 136 140 148 160
      176 192 224 234 234 240 128 128 64 96 112 64 128 128 64 96 112 64 64 96 64 64 96 64
      160 160 128 128)))

(defun dev-h1x-p (dev)
  (declare (type u8 dev))
  (and (>= dev dev-nvdec) (<= dev dev-msenc)))
(defparameter *nvev-id* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *nvev-thresh* (make-array 16384 :element-type 'u32 :initial-element 0))
(defparameter *nvev-reg* (make-array 256 :element-type 'u64 :initial-element 0))     ; a ctrl fd's slots registered
(defparameter *nvev-armed* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *nv-short-waits* 0)       ; blocking waits answered Timeout at once (hle)
(defparameter *nv-parked-waits* 0)      ; blocking waits parked in the kernel (mle)
(defparameter *nv-late-waits* 0)        ; of them, waits whose time ran out first: Timeout (mle)

(defmacro nvev (fd slot) `(+ (* ,fd nv-slots) (logand ,slot 63)))
(defmacro nvev-event (fd slot) `(+ +ev-nv-ctrl+ (nvev ,fd ,slot)))          ; the kernel event of a ctrl fd's slot
(defmacro nvfd-event (fd id) `(+ +ev-nv-fd+ (* ,fd nv-chev) ,id))           ; another fd's event ID

;;; ---- the ctrl slots' waits on the GPU's syncpoints --------------------------------------------------------------

(defconstant +nv-park-tag+ 1)           ; the top byte of a parked wait's word: nvdrv's syncpoint wait

(defmacro nv-park-word (id thresh)
  "the word a blocking wait parks on: the tag, the syncpoint's id, the value"
  `(logior (ash +nv-park-tag+ 56) (ash ,id 32) ,thresh))

(declaim (notinline nv-syncpt-hook nv-syncpt-wake-hook))
(defun nv-syncpt-hook () nil)
(defun nv-syncpt-wake-hook () nil)

(declaim (type u32 *h1x-nvdec-log-mask* *h1x-vic-log-mask* *h1x-submit-log-mask*))
(defparameter *h1x-nvdec-log-mask* 0)
(defparameter *h1x-vic-log-mask* 0)
(defparameter *h1x-submit-log-mask* 0)

(defun nv-events-check ()
  "the armed slots whose value is reached: signaled and disarmed; in an mle build, the parked waits whose value
   is reached come again"
  (let ((any 0))
    (declare (type u8 any))
    (dotimes (fd nv-fds)
      (when (/= (aref *nvev-armed* fd) 0)
        (dotimes (s nv-slots)
          (when (and (logbitp s (aref *nvev-armed* fd))
                     (maxwell-syncpt-reached-p (aref *nvev-id* (nvev fd s)) (aref *nvev-thresh* (nvev fd s))))
            (setf (aref *nvev-armed* fd) (logand (aref *nvev-armed* fd) (lognot (ash 1 s))))
            (event-signal (nvev-event fd s))
            (setq any 1)))))
    (build-case (:nv-short-wait nil)
                (t (do-parked-requests (slot w)
                     (when (and (= (ash w -56) +nv-park-tag+)
                                (maxwell-syncpt-reached-p (ldb (byte 24 32) w) (ldb (byte 32 0) w)))
                       (request-resume slot)
                       (setq any 1)))))
    (when (/= any 0)
      (nv-tex-units-forget-safe)))
  (when (/= *nv-sync-shim-cpu* 0)
    (dotimes (i 192) (ww32 (+ *nv-sync-shim-cpu* (* i 4)) (maxwell-syncpt-read i))))
  (nv-syncpt-hook)
  (nv-syncpt-wake-hook)
  nil)

;;; ---- the GPU (src/isa/sm53) on the system's clock -----------------------------------------

(defun gpu-ticks-of-ns (ns)
  "384 ticks every 625 ns (ScarletNX's snx_gpu_ticks_of_ns), with no overflow of the product"
  (declare (type u64 ns))
  (+ (* (floor ns 625) 384) (floor (* (mod ns 625) 384) 625)))

(defun gpu-ticks () "the GPU's timestamp at the virtual clock" (gpu-ticks-of-ns (* (clock-now) 1000)))

(declaim (type u8 *nv-gpu-busy* *nv-h1x-active* *nv-tex-forget-pending*)
         (type u32 *nv-gpu-waiters* *nv-gpu-wait-idle-owner* *nv-h1x-waiters*)
         (type (simple-array u64 (6)) *nv-gpu-wait-mask* *nv-h1x-wait-mask*))
(defparameter *nv-gpu-busy* 0)            ; 1: a thread is running maxwell-run unlocked
(defparameter *nv-h1x-active* 0)          ; 1: h1x-submit owns *nv-d* across unlocked host1x GPU calls
(defparameter *nv-tex-forget-pending* 0)  ; 1: deferred mx-tex-units-forget while *nv-gpu-busy* /= 0
(defparameter *nv-gpu-waiters* 0)         ; count of threads waiting for *nv-gpu-busy* == 0
(defparameter *nv-h1x-waiters* 0)         ; count of threads waiting for *nv-h1x-active* == 0
(defparameter *nv-gpu-wait-idle-owner* 0) ; 0: none, (+ (host-sched-self) 1): thread inside nv-events-check
(defparameter *nv-gpu-wait-mask* (make-array 6 :element-type 'u64 :initial-element 0))
(defparameter *nv-h1x-wait-mask* (make-array 6 :element-type 'u64 :initial-element 0))

(defun nv-tex-units-forget-safe ()
  "Under sched_lock: forget Maxwell texture units immediately when GPU is idle, else defer to nv-gpu-run-unlocked."
  (if (= *nv-gpu-busy* 0)
      (mx-tex-units-forget 0)
      (setq *nv-tex-forget-pending* 1))
  nil)

(defconstant +nv-stage-jobs+ 64)
(defconstant +nv-stage-entries+ 4096)

(declaim (type (simple-array u32 (64)) *nv-stage-ch* *nv-stage-base* *nv-stage-cnt*
                                       *nv-stage-incs* *nv-stage-wait-id* *nv-stage-wait-val*)
         (type (simple-array u64 (4096)) *nv-stage-ent*)
         (type u32 *nv-stage-njobs* *nv-stage-nent*))
(defvar *nv-stage-ch* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv-stage-base* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv-stage-cnt* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv-stage-incs* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv-stage-wait-id* (make-array 64 :element-type 'u32 :initial-element +no-syncpt+))
(defvar *nv-stage-wait-val* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv-stage-ent* (make-array 4096 :element-type 'u64 :initial-element 0))
(defparameter *nv-stage-njobs* 0)
(defparameter *nv-stage-nent* 0)

(defun nv-gpu-staged-count ()
  "Number of pending async GPFIFO batches staged under sched_lock."
  *nv-stage-njobs*)

(defun nv-gpu-stage-room-p (count)
  "Under sched_lock: T when the staging ring can immediately accept one batch of COUNT entries."
  (declare (type u32 count))
  (and (< *nv-stage-njobs* +nv-stage-jobs+)
       (<= (+ *nv-stage-nent* count) +nv-stage-entries+)))

(defun nv-gpu-stage-has-channel-p (ch)
  "Under sched_lock: T when any staged GPFIFO batch is queued for Maxwell channel CH."
  (declare (type u32 ch))
  (dotimes (j *nv-stage-njobs* nil)
    (when (= (aref *nv-stage-ch* j) ch)
      (return-from nv-gpu-stage-has-channel-p t))))

(defun nv-gpu-stage-begin (ch count &optional (incs 0) (wait-id +no-syncpt+) (wait-val 0))
  "Under sched_lock: reserve COUNT GPFIFO entries in the staging ring for channel CH with
   INCS host increments and optional syncpoint wait (WAIT-ID, WAIT-VAL) -> 1 ok, 0 full/invalid."
  (declare (type u32 ch count incs wait-id wait-val))
  (when (and (= count 0) (= incs 0) (= wait-id +no-syncpt+))
    (return-from nv-gpu-stage-begin 1))
  (when (or (>= ch +channels+)
            (> count +job-entries+)
            (>= *nv-stage-njobs* +nv-stage-jobs+)
            (> (+ *nv-stage-nent* count) +nv-stage-entries+))
    (return-from nv-gpu-stage-begin 0))
  (let ((j *nv-stage-njobs*)
        (base *nv-stage-nent*))
    (declare (type u32 j base))
    (setf (aref *nv-stage-ch* j) ch
          (aref *nv-stage-base* j) base
          (aref *nv-stage-cnt* j) 0
          (aref *nv-stage-incs* j) incs
          (aref *nv-stage-wait-id* j) wait-id
          (aref *nv-stage-wait-val* j) wait-val)
    (setq *nv-stage-njobs* (+ j 1)
          *nv-gpu-kick* 1))
  1)

(defun nv-gpu-stage-entry (e)
  "Under sched_lock: append one GPFIFO entry E by value to the most recently begun staged batch."
  (declare (type u64 e))
  (when (and (> *nv-stage-njobs* 0) (< *nv-stage-nent* +nv-stage-entries+))
    (let ((j (- *nv-stage-njobs* 1)))
      (declare (type u32 j))
      (setf (aref *nv-stage-ent* *nv-stage-nent*) e
            (aref *nv-stage-cnt* j) (+ (aref *nv-stage-cnt* j) 1))
      (setq *nv-stage-nent* (+ *nv-stage-nent* 1))))
  nil)

(defun nv-gpu-stage-drain-to-mx ()
  "Under sched_lock (with *nv-gpu-busy* == 0): transfer staged GPFIFO batches into Maxwell in strict FIFO order."
  (let ((done 0) (n *nv-stage-njobs*))
    (declare (type u32 done n))
    (loop while (< done n) do
      (let ((ch (aref *nv-stage-ch* done))
            (base (aref *nv-stage-base* done))
            (cnt (aref *nv-stage-cnt* done))
            (incs (aref *nv-stage-incs* done))
            (wait-id (aref *nv-stage-wait-id* done))
            (wait-val (aref *nv-stage-wait-val* done)))
        (declare (type u32 ch base cnt incs wait-id wait-val))
        (if (and (maxwell-submit-room-p cnt)
                 (= (maxwell-submit-begin ch cnt incs wait-id wait-val) 1))
            (progn
              (dotimes (i cnt)
                (maxwell-submit-entry (aref *nv-stage-ent* (+ base i))))
              (setq done (+ done 1)))
            (return))))
    (cond ((= done 0) nil)
          ((= done n)
           (setq *nv-stage-njobs* 0 *nv-stage-nent* 0))
          (t
           (let ((rem (- n done))
                 (new-ent 0))
             (declare (type u32 rem new-ent))
             (dotimes (k rem)
               (let ((src (+ done k))
                     (sbase (aref *nv-stage-base* (+ done k)))
                     (scnt (aref *nv-stage-cnt* (+ done k))))
                 (declare (type u32 src sbase scnt))
                 (setf (aref *nv-stage-ch* k) (aref *nv-stage-ch* src)
                       (aref *nv-stage-base* k) new-ent
                       (aref *nv-stage-cnt* k) scnt
                       (aref *nv-stage-incs* k) (aref *nv-stage-incs* src)
                       (aref *nv-stage-wait-id* k) (aref *nv-stage-wait-id* src)
                       (aref *nv-stage-wait-val* k) (aref *nv-stage-wait-val* src))
                 (dotimes (i scnt)
                   (setf (aref *nv-stage-ent* (+ new-ent i)) (aref *nv-stage-ent* (+ sbase i))))
                 (setq new-ent (+ new-ent scnt))))
             (setq *nv-stage-njobs* rem *nv-stage-nent* new-ent)))))
  nil)

(defun nv-gpu-sched-held-p ()
  "T when host-thread mode is active AND the calling host thread currently holds sched_lock."
  (and (sched-host-mode-p) (/= (host-sched-held) 0)))

(defun nv-gpu-wait-busy ()
  "Under sched_lock: wait until any in-flight unlocked maxwell-run or world-stop completes (does not drain staged jobs)."
  (when (nv-gpu-sched-held-p)
    (let ((me (host-sched-self)))
      (declare (type u32 me))
      (when (or (/= *nv-gpu-busy* 0)
                (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
        (let ((saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-waiters* (+ *nv-gpu-waiters* 1))
          (sched-wmask-add *nv-gpu-wait-mask* me)
          (loop while (or (/= *nv-gpu-busy* 0)
                          (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
                do (if (= *sched-world-stop* 1)
                       (sched-park-world-wait me +sched-lc-thread+)
                       (sched-lock-wait me 0 +sched-lc-thread+)))
          (sched-wmask-del *nv-gpu-wait-mask* me)
          (setq *nv-gpu-waiters* (- *nv-gpu-waiters* 1)
                *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (when (= *nv-gpu-waiters* 0) (sched-wmask-wake-all *nv-gpu-wait-mask*))))))
  nil)

(defun nv-h1x-wait-idle ()
  "Under sched_lock: wait until any in-flight h1x-submit releases *nv-d* ownership."
  (when (nv-gpu-sched-held-p)
    (let ((me (host-sched-self)))
      (declare (type u32 me))
      (when (or (/= *nv-h1x-active* 0)
                (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
        (let ((saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-h1x-waiters* (+ *nv-h1x-waiters* 1))
          (sched-wmask-add *nv-h1x-wait-mask* me)
          (loop while (or (/= *nv-h1x-active* 0)
                          (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
                do (if (= *sched-world-stop* 1)
                       (sched-park-world-wait me +sched-lc-thread+)
                       (sched-lock-wait me 0 +sched-lc-thread+)))
          (sched-wmask-del *nv-h1x-wait-mask* me)
          (setq *nv-h1x-waiters* (- *nv-h1x-waiters* 1)
                *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (when (= *nv-h1x-waiters* 0) (sched-wmask-wake-all *nv-h1x-wait-mask*))))))
  nil)

(defun nv-gpu-ensure-mbox-armed ()
  "Under sched_lock: ensure the dedicated GPU worker host thread is started and arm host-gpuown-mbox
   strictly when its host worker is running (prevents direct-submit / NVN HLE mailbox deadlocks)."
  (build-case
   (:gpu-thread
    (when (and (nv-gpu-sched-held-p) (/= (sched-conc-units-default-p) 0))
      (let ((w (aref sched::*unit-worker* +nv-gpu-unit+)))
        (declare (type u32 w))
        (when (and (= (aref sched::*unit-host* w) 0)
                   (= sched::*sched-stop* sched::sched-stop-running))
          (let ((saved-cur *thr-current*))
            (declare (type u32 saved-cur))
            (setf (aref sched::*unit-host* w) 1)
            (sched-lock-leave)
            (let ((rc (sched::host-sched-start (unit-who w))))
              (declare (type (signed-byte 32) rc))
              (sched-lock-enter sched::+sched-lc-unit+)
              (setq *thr-current* saved-cur)
              (when (< rc 0)
                (setf (aref sched::*unit-host* w) 0)))))
        (when (= (aref sched::*unit-host* w) 1)
          (core:host-gpuown-mbox-arm (unit-who w) 1)))))
   (t nil))
  nil)

(defun nv-gpu-async-worker-p ()
  "Under sched_lock: T when the dedicated :gpu-thread host worker is active and owns async Maxwell execution."
  (build-case
   (:gpu-thread
    (and (sched-host-mode-p)
         (/= (sched-conc-units-default-p) 0)
         (= (aref sched::*unit-host* (aref sched::*unit-worker* +nv-gpu-unit+)) 1)))
   (t nil)))

(defun nv-gpu-self-worker-p ()
  "Under sched_lock: T when the calling host thread IS the dedicated :gpu-thread worker."
  (build-case
   (:gpu-thread
    (and (nv-gpu-async-worker-p)
         (= (host-sched-self) (unit-who (aref sched::*unit-worker* +nv-gpu-unit+)))))
   (t nil)))

(defun nv-gpu-run-unlocked (now)
  "Drain staged GPFIFO batches and run Maxwell channels at NOW, releasing sched_lock in host-thread mode."
  (declare (type u64 now))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (loop
    (nv-gpu-wait-busy)
    (when (/= *nv-tex-forget-pending* 0)
      (setq *nv-tex-forget-pending* 0)
      (mx-tex-units-forget 0))
    (let ((prev-stage *nv-stage-njobs*))
      (declare (type u32 prev-stage))
      (nv-gpu-stage-drain-to-mx)
      (let ((drained (- prev-stage *nv-stage-njobs*))
            (prev-mx-njobs *mx-njobs*)
            (prev-mx-words *mx-words*))
        (declare (type u32 drained prev-mx-njobs) (type u64 prev-mx-words))
        (setq *nv-gpu-kick* 0)
        (if (nv-gpu-sched-held-p)
            (let ((me (host-sched-self))
                  (saved-cur *thr-current*)
                  (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
              (declare (type u32 me saved-cur) (type u8 kp kt ks))
              (when (< me thread-max)
                (hook-suspend-save me)
                (ipc-suspend-save me))
              (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                    *nv-gpu-busy* 1)
              (core:host-gpuown-mbox-enter-gpu)
              (sched-host-unlock-step)
              (without-lock (machine)
                (mx-gpuown-mbox-drain)
                (maxwell-run now)
                (loop
                  (mx-gpuown-mbox-drain)
                  (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
              (sched-host-relock-step saved-cur)
              (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                    do (sched-park-world-wait me +sched-lc-step+))
              (setq *thr-current* saved-cur
                    *k-parked* kp *k-todo* kt *k-svc-switched* ks
                    *nv-gpu-busy* 0)
              (when (< me thread-max)
                (ipc-suspend-restore me)
                (hook-suspend-restore me))
              (sched-wmask-wake-all *nv-gpu-wait-mask*))
            (without-lock (machine)
              (maxwell-run now)))
        (when (and (= *nv-gpu-kick* 0)
                   (or (= *nv-stage-njobs* 0)
                       (and (= drained 0)
                            (= *mx-njobs* prev-mx-njobs)
                            (= *mx-words* prev-mx-words))))
          (return)))))
  nil)

(defun nv-gpu-work-pending-p ()
  "Under sched_lock: T when the GPU worker has in-flight, kicked, staged, or queued Maxwell work."
  (or (/= *nv-gpu-busy* 0)
      (/= *nv-gpu-kick* 0)
      (/= *nv-stage-njobs* 0)
      (/= *mx-njobs* 0)))

(defun nv-gpu-wait-idle ()
  "Under sched_lock: wait until any in-flight unlocked maxwell-run completes AND drain all staged/queued batches."
  (let ((me (+ (host-sched-self) 1)))
    (declare (type u32 me))
    (when (= *nv-gpu-wait-idle-owner* me) (return-from nv-gpu-wait-idle nil))
    (if (and (nv-gpu-async-worker-p) (nv-gpu-sched-held-p) (not (nv-gpu-self-worker-p)))
        (let ((self (host-sched-self)))
          (declare (type u32 self))
          (when (or (nv-gpu-work-pending-p)
                    (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* self)))
            (let ((saved-cur *thr-current*)
                  (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*)
                  (prev-turns *nv-gpu-turns*)
                  (prev-stage *nv-stage-njobs*)
                  (prev-mx-njobs *mx-njobs*)
                  (prev-mx-words *mx-words*))
              (declare (type u32 saved-cur prev-stage prev-mx-njobs)
                       (type u64 prev-turns prev-mx-words)
                       (type u8 kp kt ks))
              (when (< self thread-max)
                (hook-suspend-save self)
                (ipc-suspend-save self))
              (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                    *nv-gpu-waiters* (+ *nv-gpu-waiters* 1))
              (sched-wmask-add *nv-gpu-wait-mask* self)
              (loop while (or (nv-gpu-work-pending-p)
                              (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* self)))
                    do (cond
                         ((and (= *sched-world-stop* 1) (/= sched::*sched-world-who* self))
                          (sched-park-world-wait self +sched-lc-thread+))
                         ((/= sched::*sched-stop* sched::sched-stop-running)
                          (return))
                         (t
                          (when (and (= *nv-gpu-busy* 0)
                                     (or (/= *nv-gpu-kick* 0) (/= *nv-stage-njobs* 0) (/= *mx-njobs* 0)))
                            (if (/= *nv-gpu-turns* prev-turns)
                                (if (and (= *nv-stage-njobs* prev-stage)
                                         (= *mx-njobs* prev-mx-njobs)
                                         (= *mx-words* prev-mx-words))
                                    (return)
                                    (setq prev-turns *nv-gpu-turns*
                                          prev-stage *nv-stage-njobs*
                                          prev-mx-njobs *mx-njobs*
                                          prev-mx-words *mx-words*))
                                nil)
                            (nv-gpu-kick))
                          (sched-lock-wait self 0 +sched-lc-thread+))))
              (sched-wmask-del *nv-gpu-wait-mask* self)
              (setq *nv-gpu-waiters* (- *nv-gpu-waiters* 1)
                    *thr-current* saved-cur
                    *k-parked* kp *k-todo* kt *k-svc-switched* ks)
              (when (< self thread-max)
                (ipc-suspend-restore self)
                (hook-suspend-restore self))
              (when (= *nv-gpu-waiters* 0) (sched-wmask-wake-all *nv-gpu-wait-mask*)))))
        (progn
          (nv-gpu-wait-busy)
          (loop while (/= *nv-stage-njobs* 0) do
            (let ((prev-stage *nv-stage-njobs*)
                  (prev-mx-njobs *mx-njobs*)
                  (prev-mx-words *mx-words*))
              (declare (type u32 prev-stage prev-mx-njobs) (type u64 prev-mx-words))
              (setq *maxwell-ticks* (gpu-ticks))
              (nv-gpu-run-unlocked (clock-now))
              (nv-gpu-wait-busy)
              (when (and (= *nv-stage-njobs* prev-stage)
                         (= *mx-njobs* prev-mx-njobs)
                         (= *mx-words* prev-mx-words))
                (return))
              (setq *nv-gpu-wait-idle-owner* me)
              (nv-events-check)
              (setq *nv-gpu-wait-idle-owner* 0))))))
  nil)

(defun nv-gpu-run ()
  "the channels' queue runs now, then the ctrl slots whose value it reached are signaled"
  (nv-gpu-wait-busy)
  (setq *nv-gpu-kick* 0
        *maxwell-ticks* (gpu-ticks))
  (nv-gpu-run-unlocked (clock-now))
  (nv-events-check)
  nil)

;;; ---- the GPU thread (hle: the gpu-thread switch) --------------------------------------------------------------

(defconstant +nv-gpu-unit+ 0)           ; the GPU thread: unit 0 of the thread machinery
(defconstant +nv-gpu-poll+ 1000)        ; microseconds between two looks at jobs still queued

(declaim (type u8 *nv-gpu-kick* *nv-kick-pending*) (type u64 *nv-gpu-look* *nv-gpu-turns*))
(defparameter *nv-gpu-kick* 0)          ; 1: the GPU thread has new work
(defparameter *nv-kick-pending* 0)      ; 1: nv-ioctl deferred nv-gpu-kick until after *nv-d* copy-out
(defparameter *nv-gpu-look* 0)          ; when the GPU thread looks again at jobs still queued
(defparameter *nv-gpu-turns* 0)         ; the GPU thread's turns

(defun nv-gpu-kick ()
  "new work for the GPU: mle or single-core host mode runs it inline when idle (else marks kick for the
   active runner's drain loop); multi-core hle (or deterministic) kicks the GPU unit"
  (build-case
    (:gpu-thread
     (if (and (sched-host-mode-p) (= (sched-conc-units-default-p) 0))
         (if (= *nv-gpu-busy* 0) (nv-gpu-run) (setq *nv-gpu-kick* 1))
         (progn (setq *nv-gpu-kick* 1) (sched-unit-wake +nv-gpu-unit+))))
    (t (if (= *nv-gpu-busy* 0) (nv-gpu-run) (setq *nv-gpu-kick* 1))))
  nil)

(defun nv-gpu-stage-drainable-p ()
  "T when at least one staged batch can immediately enter the Maxwell queue."
  (and (/= *nv-stage-njobs* 0)
       (maxwell-submit-room-p (aref *nv-stage-cnt* 0))))

(defun nv-gpu-try-indirect-unlocked (ch kind prim idx-type ind ib count-gva max-count stride)
  "Invoke MX-TRY-GPU-INDIRECT without holding the MACHINE lock (matching NV-GPU-RUN-UNLOCKED)."
  (declare (type u32 ch kind prim idx-type max-count stride)
           (type u64 ind ib count-gva))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (let ((ok nil))
    (if (nv-gpu-sched-held-p)
        (let ((me (host-sched-self))
              (saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 me saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-busy* 1)
          (core:host-gpuown-mbox-enter-gpu)
          (sched-host-unlock-step)
          (without-lock (machine)
            (mx-gpuown-mbox-drain)
            (setq ok (dev.gpu.nvgpu:mx-try-gpu-indirect ch kind prim idx-type ind ib count-gva max-count stride))
            (loop
              (mx-gpuown-mbox-drain)
              (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
          (sched-host-relock-step saved-cur)
          (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                do (sched-lock-wait me 0 +sched-lc-step+))
          (setq *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks
                *nv-gpu-busy* 0)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (sched-wmask-wake-all *nv-gpu-wait-mask*)
          (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
            (nv-gpu-kick)))
        (without-lock (machine)
          (setq ok (dev.gpu.nvgpu:mx-try-gpu-indirect ch kind prim idx-type ind ib count-gva max-count stride))))
    ok))

(defun nv-gpu-cpu-mem-sync-unlocked (cpu-va bytes before-p)
  "Invoke MX-CPU-MEM-WILL-WRITE (BEFORE-P /= 0) or MX-CPU-MEM-WROTE (BEFORE-P = 0) without holding the
   MACHINE lock (matching NV-GPU-TRY-INDIRECT-UNLOCKED), avoiding :GPU-WAIT lock-order violations and
   HLE :GPU-THREAD races."
  (declare (type u64 cpu-va bytes) (type u8 before-p))
  (when (or (= cpu-va 0) (= bytes 0))
    (return-from nv-gpu-cpu-mem-sync-unlocked nil))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (if (nv-gpu-sched-held-p)
      (let ((me (host-sched-self))
            (saved-cur *thr-current*)
            (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
        (declare (type u32 me saved-cur) (type u8 kp kt ks))
        (when (< me thread-max)
          (hook-suspend-save me)
          (ipc-suspend-save me))
        (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
              *nv-gpu-busy* 1)
        (core:host-gpuown-mbox-enter-gpu)
        (sched-host-unlock-step)
        (without-lock (machine)
          (mx-gpuown-mbox-drain)
          (if (/= before-p 0)
              (dev.gpu.nvgpu:mx-cpu-mem-will-write cpu-va bytes)
              (dev.gpu.nvgpu:mx-cpu-mem-wrote cpu-va bytes))
          (loop
            (mx-gpuown-mbox-drain)
            (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
        (sched-host-relock-step saved-cur)
        (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
              do (sched-lock-wait me 0 +sched-lc-step+))
        (setq *thr-current* saved-cur
              *k-parked* kp *k-todo* kt *k-svc-switched* ks
              *nv-gpu-busy* 0)
        (when (< me thread-max)
          (ipc-suspend-restore me)
          (hook-suspend-restore me))
        (sched-wmask-wake-all *nv-gpu-wait-mask*)
        (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
          (nv-gpu-kick)))
      (without-lock (machine)
        (if (/= before-p 0)
            (dev.gpu.nvgpu:mx-cpu-mem-will-write cpu-va bytes)
            (dev.gpu.nvgpu:mx-cpu-mem-wrote cpu-va bytes))))
  nil)

(defun nv-gpu-try-vic-unlocked (w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                                y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                                sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                                m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23
                                preserve-dst)
  "Invoke MX-TRY-GPU-VIC without holding the MACHINE lock (matching NV-GPU-TRY-INDIRECT-UNLOCKED /
   NV-GPU-CPU-MEM-SYNC-UNLOCKED), avoiding :GPU-WAIT / :COMPILE lock-order violations and HLE :GPU-THREAD races."
  (declare (type u64 src-y-ea src-uv-ea dst-ea)
           (type u32 w h src-y-lim src-uv-lim dst-lim y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                 sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (let ((ok 0))
    (declare (type u32 ok))
    (if (nv-gpu-sched-held-p)
        (let ((me (host-sched-self))
              (saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 me saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-busy* 1)
          (core:host-gpuown-mbox-enter-gpu)
          (sched-host-unlock-step)
          (without-lock (machine)
            (mx-gpuown-mbox-drain)
            (setq ok (dev.gpu.nvgpu:mx-try-gpu-vic
                      w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                      y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                      sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                      m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))
            (loop
              (mx-gpuown-mbox-drain)
              (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
          (sched-host-relock-step saved-cur)
          (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                do (sched-lock-wait me 0 +sched-lc-step+))
          (setq *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks
                *nv-gpu-busy* 0)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (sched-wmask-wake-all *nv-gpu-wait-mask*)
          (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
            (nv-gpu-kick)))
        (without-lock (machine)
          (setq ok (dev.gpu.nvgpu:mx-try-gpu-vic
                    w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                    y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                    sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                    m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))))
    ok))

(defun nv-vic-stage-slots-from-h1x ()
  "Populate global *vic-ms-* staging slots from *vic-sl-* while *nv-gpu-busy* = 1 (serialized)."
  (dev.gpu.nvgpu:mx-vic-slot-reset)
  (dotimes (s 8)
    (when (/= (aref *vic-sl-on* s) 0)
      (let ((mb (* s 12))
            (sbh (if (/= (aref *vic-sl-iy-blk* s) 0) (aref *vic-sl-iy-bh* s) 255)))
        (declare (type u32 mb sbh))
        (dev.gpu.nvgpu:mx-vic-slot-add
         (aref *vic-sl-dx0* s) (aref *vic-sl-dy0* s)
         (aref *vic-sl-w* s) (aref *vic-sl-h* s)
         (aref *vic-sl-sx0* s) (aref *vic-sl-sy0* s)
         (aref *vic-sl-w* s) (aref *vic-sl-h* s)
         (aref *vic-sl-iy-p* s) (wrap 32 (aref *vic-sl-iy-lim* s))
         (aref *vic-sl-ic-p* s) (wrap 32 (aref *vic-sl-ic-lim* s))
         (aref *vic-sl-iy-pitch* s) (aref *vic-sl-ic-pitch* s)
         sbh (aref *vic-sl-vu* s) (aref *vic-sl-mat-en* s) (aref *vic-sl-mat-sh* s)
         0 (aref *vic-sl-alpha* s) (aref *vic-sl-clo* s) (aref *vic-sl-chi* s)
         (ldb (byte 32 0) (aref *vic-sl-mat* mb))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 1)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 2)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 3)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 4)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 5)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 6)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 7)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 8)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 9)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 10)))
         (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 11)))))))
  nil)

(defun nv-gpu-try-vic-multi-unlocked (tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                                      dst-y-pitch dst-uv-pitch dst-bh flags
                                      bg0 bg1 bg2 bg3 preserve-dst)
  "Invoke MX-TRY-GPU-VIC-MULTI without holding the MACHINE lock (zero new lock-allow entries).
   Populates *vic-ms-* strictly after acquiring *nv-gpu-busy* = 1 so concurrent callers cannot race."
  (declare (type u64 dst-y-ea dst-uv-ea)
           (type u32 tx0 ty0 tx1 ty1 dst-y-lim dst-uv-lim dst-y-pitch dst-uv-pitch dst-bh flags
                 bg0 bg1 bg2 bg3 preserve-dst))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (let ((ok 0))
    (declare (type u32 ok))
    (if (nv-gpu-sched-held-p)
        (let ((me (host-sched-self))
              (saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 me saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-busy* 1)
          (nv-vic-stage-slots-from-h1x)
          (core:host-gpuown-mbox-enter-gpu)
          (sched-host-unlock-step)
          (without-lock (machine)
            (mx-gpuown-mbox-drain)
            (setq ok (dev.gpu.nvgpu:mx-try-gpu-vic-multi
                      tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                      dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst))
            (loop
              (mx-gpuown-mbox-drain)
              (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
          (sched-host-relock-step saved-cur)
          (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                do (sched-park-world-wait me +sched-lc-step+))
          (setq *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks
                *nv-gpu-busy* 0)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (sched-wmask-wake-all *nv-gpu-wait-mask*)
          (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
            (nv-gpu-kick)))
        (progn
          (nv-vic-stage-slots-from-h1x)
          (without-lock (machine)
            (setq ok (dev.gpu.nvgpu:mx-try-gpu-vic-multi
                      tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                      dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst)))))
    ok))

(defun nv-gpu-nvdec-publish-unlocked (luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch)
  "Invoke MX-NVDEC-PUBLISH without holding the MACHINE lock (zero new lock-allow entries)."
  (declare (type u64 luma-ea chroma-ea)
           (type u32 luma-lim chroma-lim y-pitch uv-pitch bh ch))
  (when (or (= luma-ea 0) (= chroma-ea 0) (= luma-lim 0) (= chroma-lim 0))
    (return-from nv-gpu-nvdec-publish-unlocked 0))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (let ((sl 0))
    (declare (type u32 sl))
    (if (nv-gpu-sched-held-p)
        (let ((me (host-sched-self))
              (saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 me saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-busy* 1)
          (core:host-gpuown-mbox-enter-gpu)
          (sched-host-unlock-step)
          (without-lock (machine)
            (mx-gpuown-mbox-drain)
            (setq sl (dev.gpu.nvgpu:mx-nvdec-publish
                      luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))
            (loop
              (mx-gpuown-mbox-drain)
              (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
          (sched-host-relock-step saved-cur)
          (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                do (sched-park-world-wait me +sched-lc-step+))
          (setq *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks
                *nv-gpu-busy* 0)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (sched-wmask-wake-all *nv-gpu-wait-mask*)
          (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
            (nv-gpu-kick)))
        (without-lock (machine)
          (setq sl (dev.gpu.nvgpu:mx-nvdec-publish
                    luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))))
    sl))

(defun nv-gpu-nvdec-invalidate-ch-unlocked (ch)
  "Invoke MX-NVDEC-INVALIDATE-CH after genuinely releasing sched_lock (zero new lock-allow entries)."
  (declare (type u32 ch))
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (if (nv-gpu-sched-held-p)
      (let ((me (host-sched-self))
            (saved-cur *thr-current*)
            (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
        (declare (type u32 me saved-cur) (type u8 kp kt ks))
        (when (< me thread-max)
          (hook-suspend-save me)
          (ipc-suspend-save me))
        (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
              *nv-gpu-busy* 1)
        (core:host-gpuown-mbox-enter-gpu)
        (sched-host-unlock-step)
        (without-lock (machine)
          (mx-gpuown-mbox-drain)
          (dev.gpu.nvgpu:mx-nvdec-invalidate-ch ch)
          (loop
            (mx-gpuown-mbox-drain)
            (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
        (sched-host-relock-step saved-cur)
        (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
              do (sched-park-world-wait me +sched-lc-step+))
        (setq *thr-current* saved-cur
              *k-parked* kp *k-todo* kt *k-svc-switched* ks
              *nv-gpu-busy* 0)
        (when (< me thread-max)
          (ipc-suspend-restore me)
          (hook-suspend-restore me))
        (sched-wmask-wake-all *nv-gpu-wait-mask*)
        (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
          (nv-gpu-kick)))
      (without-lock (machine)
        (dev.gpu.nvgpu:mx-nvdec-invalidate-ch ch)))
  nil)

(defun nv-gpu-drain-async-cwb ()
  "Drain pending async CWB / deferred semaphore / syncpt tickets after genuinely releasing sched_lock."
  (when (nv-gpu-sched-held-p) (nv-gpu-ensure-mbox-armed))
  (nv-gpu-wait-busy)
  (when (> (mx-async-cwb-pending-count) 0)
    (if (nv-gpu-sched-held-p)
        (let ((me (host-sched-self))
              (saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type u32 me saved-cur) (type u8 kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *nv-gpu-busy* 1)
          (core:host-gpuown-mbox-enter-gpu)
          (sched-host-unlock-step)
          (without-lock (machine)
            (mx-gpuown-mbox-drain)
            (mx-async-cwb-drain-all)
            (loop
              (mx-gpuown-mbox-drain)
              (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
          (sched-host-relock-step saved-cur)
          (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                do (sched-park-world-wait me +sched-lc-step+))
          (setq *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks
                *nv-gpu-busy* 0)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (sched-wmask-wake-all *nv-gpu-wait-mask*)
          (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
            (nv-gpu-kick)))
        (without-lock (machine)
          (mx-async-cwb-drain-all)))
    (nv-events-check))
  nil)

(defun nv-gpu-due-p ()
  "T when the GPU thread has a turn to take now: new work, drainable staged jobs, or queued/staged/async-cwb work whose look is due"
  (and (= *nv-gpu-busy* 0)
       (or (= *nv-gpu-kick* 1)
           (nv-gpu-stage-drainable-p)
           (and (or (/= *mx-njobs* 0) (/= *nv-stage-njobs* 0) (> (mx-async-cwb-pending-count) 0))
                (>= (clock-now) *nv-gpu-look*)))))

(defun nv-gpu-turn ()
  "a turn of the GPU thread: the queue runs; with jobs still queued, the next look is +NV-GPU-POLL+ later"
  (setq *nv-gpu-kick* 0 *nv-gpu-turns* (+ *nv-gpu-turns* 1))
  (nv-gpu-run)
  (setq *nv-gpu-look* (+ (clock-now) +nv-gpu-poll+))
  nil)

;; the machinery's hooks (src/core/sched/hooks.lisp) for the GPU thread;
;; os-unit-* dispatch across +nv-gpu-unit+ and +audren-unit+ lives in hooks.lisp.
(build-case
 (:gpu-thread
  (defun nv-gpu-worker-init (who)
    (declare (type u32 who))
    (core:host-gpuown-mbox-arm who 1)
    nil)
  (defun nv-gpu-urgent-p ()
    (and (= *nv-gpu-busy* 0) (/= (core:host-gpuown-mbox-pending-p) 0)))
  (defun nv-gpu-urgent-run ()
    (when (= *nv-gpu-busy* 0)
      (setq *nv-gpu-busy* 1)
      (core:host-gpuown-mbox-enter-gpu)
      (sched-lock-leave)
      (without-lock (machine)
        (loop
          (mx-gpuown-mbox-drain)
          (when (= (core:host-gpuown-mbox-leave-gpu) 0) (return))))
      (sched-lock-enter sched::+sched-lc-unit+)
      (setq *nv-gpu-busy* 0)
      (sched-wmask-wake-all *nv-gpu-wait-mask*)
      (when (or (/= *nv-gpu-kick* 0) (nv-gpu-stage-drainable-p))
        (nv-gpu-kick)))
    nil)
  ;; the deterministic mode: the turn before each pick; with no thread ready, new work keeps the run going and
  ;; jobs still queued give a deadline
  (defun os-tick () (when (and (not (sched-host-mode-p)) (nv-gpu-due-p)) (nv-gpu-turn)) nil)
  (defun os-busy-p () (or (= *nv-gpu-kick* 1) (nv-gpu-stage-drainable-p)))
  (defun os-idle-run () (nv-gpu-turn) 1)
  (defun nv-gpu-next-deadline ()
    (if (and (= *nv-gpu-busy* 0) (= *mx-njobs* 0) (= *nv-stage-njobs* 0) (= (mx-async-cwb-pending-count) 0))
        no-deadline *nv-gpu-look*)))
 (t
  (defun nv-gpu-worker-init (who) (declare (type u32 who) (ignore who)) nil)
  (defun nv-gpu-urgent-p () nil)
  (defun nv-gpu-urgent-run () nil)
  (defun nv-gpu-next-deadline () no-deadline)))

;;; ---- /dev/nvhost-ctrl -------------------------------------------------------------------------------------------

(defun nvev-register (fd slot)
  "ctrl fd FD's SLOT registered -> the kernel event of the slot"
  (declare (type u32 fd slot))
  (setf (aref *nvev-reg* fd) (logior (aref *nvev-reg* fd) (ash 1 (logand slot 63))))
  (nvev-event fd slot))

(defun nvev-disarm (fd slot)
  "the slot disarmed and its event cleared: the wait was cancelled"
  (declare (type u32 fd slot))
  (when (logbitp (logand slot 63) (aref *nvev-reg* fd))
    (setf (aref *nvev-armed* fd) (logand (aref *nvev-armed* fd) (lognot (ash 1 (logand slot 63)))))
    (event-clear (nvev-event fd slot)))
  nil)

(defun nv-blocking-wait (id thresh timeout)
  "a wait for syncpoint ID to reach THRESH that is not reached now, with TIMEOUT ms (past 2^31: none) -> the
   NvResult. hle: Timeout at once, counted, said once. mle: the request parks until the value or the time comes;
   when it comes again, its time ran out: Timeout, counted"
  (declare (type u32 id thresh timeout) (ignorable id thresh timeout))
  (build-case
   (:nv-short-wait
    (setq *nv-short-waits* (+ *nv-short-waits* 1))
    (when (nv-say-once 6)
      (say 0 "nvdrv: a syncpoint wait with a timeout is answered Timeout at once (hle)"))
    nv-timeout)
   (t
    (if (request-late-p)
        (progn (setq *nv-late-waits* (+ *nv-late-waits* 1)) nv-timeout)
        (progn (setq *nv-parked-waits* (+ *nv-parked-waits* 1))
               (request-park (nv-park-word id thresh) (if (logbitp 31 timeout) 0 (* (the u64 timeout) 1000)))
               nv-ok)))))

(defun nv-syncpt-ok-flush ()
  "Under sched_lock after a syncpoint wait succeeds: wait for any in-flight maxwell-run so GPU
   target/CWB state is never read concurrently, then flush dirty CPU-visible targets (or bump
   texture-cache coherence on the clean fast path) and forget Maxwell texture units."
  (when (/= *nv-gpu-busy* 0)
    (nv-gpu-wait-busy))
  (if (mx-flush-targets-needed-p)
      (mx-flush-targets)
      (mx-syncpt-bump-coherence))
  (mx-tex-units-forget 0)
  nil)

(defun ctrl-event-wait (fd async)
  (declare (type u32 fd) (type u8 async))
  (let ((id (d32 0)) (thresh (d32 4)) (slot (logand (d32 12) 63)) (timeout (d32 8)))
    (declare (type u32 id thresh slot timeout))
    (when (not (maxwell-syncpt-reached-p id thresh))
      (if (nv-gpu-async-worker-p)
          (cond
            ((or (/= async 0) (= timeout 0))
             (when (or (/= *nv-stage-njobs* 0) (/= *mx-njobs* 0)
                       (> (mx-async-cwb-pending-count) 0))
               (nv-gpu-kick)))
            (t
             (nv-gpu-wait-idle)
             (when (and (not (maxwell-syncpt-reached-p id thresh))
                        (> (mx-async-cwb-pending-count) 0))
               (nv-gpu-drain-async-cwb))
             (sd32 0 id) (sd32 4 thresh) (sd32 8 timeout)))
          (progn
            (nv-gpu-run)
            (when (and (= async 0) (/= timeout 0)
                       (not (maxwell-syncpt-reached-p id thresh))
                       (> (mx-async-cwb-pending-count) 0))
              (nv-gpu-drain-async-cwb)))))
    (let ((r (cond ((maxwell-syncpt-reached-p id thresh) nv-ok)
                   ((= timeout 0) nv-timeout)
                   ((= async 0) (nv-blocking-wait id thresh timeout))
                   (t (let ((i (nvev fd slot)))
                        (declare (type u32 i))
                        (when (logbitp slot (aref *nvev-reg* fd))
                          (event-clear (nvev-event fd slot))
                          (setf (aref *nvev-id* i) id (aref *nvev-thresh* i) thresh
                                (aref *nvev-armed* fd) (logior (aref *nvev-armed* fd) (ash 1 slot)))))
                      (nv-events-check)
                      (sd32 12 (logior (ash 1 28) (ash (logand id #xFFF) 16) slot))
                      nv-timeout))))
      (declare (type u32 r))
      (when (= r nv-ok)
        (nv-syncpt-ok-flush)
        (sd32 0 id) (sd32 4 thresh) (sd32 8 timeout)
        (sd32 12 (maxwell-syncpt-read id)))
      r)))

(defun ctrl-takes-syncpt-p (c)
  (declare (type u32 c))
  (or (and (>= c #x14) (<= c #x1A) (/= c #x17) (/= c #x18)) (= c #x1D) (= c #x1E)))

(defun ioctl-ctrl (fd cmd n)
  (declare (type u32 fd cmd n))
  (let ((c (nv-ioctl-cmd cmd)) (id (d32 0)))
    (declare (type u32 c id))
    (if (and (ctrl-takes-syncpt-p c) (>= id +syncpt-ids+))
        nv-bad-parameter
        (case c
          (#x14 (sd32 4 (maxwell-syncpt-read id)) nv-ok)                    ; SYNCPT_READ
          (#x15 (when (maxwell-syncpt-incr id) (nv-tex-units-forget-safe) (nv-events-check) (nv-gpu-kick)) nv-ok) ; SYNCPT_INCR
          ((#x16 #x19)                                                      ; SYNCPT_WAIT, WAITEX
           (let ((thresh (d32 4)) (timeout (d32 8)))
             (declare (type u32 thresh timeout))
             (when (not (maxwell-syncpt-reached-p id thresh))
               (if (nv-gpu-async-worker-p)
                   (cond
                     ((= timeout 0)
                      (when (or (/= *nv-stage-njobs* 0) (/= *mx-njobs* 0)
                                (> (mx-async-cwb-pending-count) 0))
                        (nv-gpu-kick)))
                     (t
                      (nv-gpu-wait-idle)
                      (when (and (not (maxwell-syncpt-reached-p id thresh))
                                 (> (mx-async-cwb-pending-count) 0))
                        (nv-gpu-drain-async-cwb))
                      (sd32 0 id) (sd32 4 thresh) (sd32 8 timeout)))
                   (progn
                     (nv-gpu-run)
                     (when (and (/= timeout 0)
                                (not (maxwell-syncpt-reached-p id thresh))
                                (> (mx-async-cwb-pending-count) 0))
                       (nv-gpu-drain-async-cwb)))))
             (let ((r (cond ((maxwell-syncpt-reached-p id thresh) nv-ok)
                            ((= timeout 0) nv-timeout)
                            (t (nv-blocking-wait id thresh timeout)))))
               (declare (type u32 r))
               (when (= r nv-ok)
                 (nv-syncpt-ok-flush)
                 (sd32 0 id) (sd32 4 thresh) (sd32 8 timeout))
               (when (>= n 16) (sd32 12 (maxwell-syncpt-read id)))
               r)))
          ((#x17 #x18) nv-ok)                                               ; MODULE_MUTEX, MODULE_REGRDWR
          (#x1A (sd32 4 (maxwell-syncpt-max id)) nv-ok)                     ; SYNCPT_READ_MAX
          (#x1B nv-config-var-not-found)                                    ; GET_CONFIG: a production console's
          (#x1C (nvev-disarm fd id) nv-ok)                                  ; EVENT_CLEAR_WAIT
          (#x1D (ctrl-event-wait fd 0))
          (#x1E (ctrl-event-wait fd 1))
          (#x1F (nvev-register fd id) nv-ok)                               ; EVENT_REGISTER
          (#x20 (nvev-disarm fd id) nv-ok)                                  ; EVENT_UNREGISTER
          (#x21 (let ((mask (d64 0)))                                       ; EVENT_KILL
                  (declare (type u64 mask))
                  (dotimes (s nv-slots) (when (logbitp s mask) (nvev-disarm fd s))))
                nv-ok)
          (otherwise (nv-unknown-ioctl cmd))))))

;;; ---- /dev/nvhost-ctrl-gpu: the GM20B (Eden's nvhost_ctrl_gpu.h, the NVGPU_GPU_* constants of Linux nvgpu) -------
;;; and the GA10F's (ScarletNX's gpu_characteristics_s2)

(defun ctrlgpu-characteristics (at)
  "IoctlGpuCharacteristics, 0xA0 bytes at AT"
  (declare (type u32 at))
  (dotimes (i #xA0) (sd8 (+ at i) 0))
  (sd32 at #x120) (sd32 (+ at 4) #xB) (sd32 (+ at 8) #xA1) (sd32 (+ at 12) 1)       ; GM200, GM20B, A1, one GPC
  (sd64 (+ at 16) #x40000)                                                          ; 256 KiB of L2, no video memory
  (sd32 (+ at 32) 2) (sd32 (+ at 36) #x20) (sd32 (+ at 40) #x20000) (sd32 (+ at 44) #x20000)   ; TPCs, AXI, pages
  (sd32 (+ at 48) #x1B) (sd32 (+ at 52) #x30000) (sd32 (+ at 56) 1)                 ; PDE coverage, 64K|128K, GPCs
  (sd32 (+ at 60) #x503) (sd32 (+ at 64) #x503) (sd32 (+ at 68) #x80) (sd32 (+ at 72) +gmmu-va-bits+)
  (sd64 (+ at 80) #x55)
  ;; FERMI_TWOD_A, MAXWELL_B, MAXWELL_COMPUTE_B, MAXWELL_CHANNEL_GPFIFO_A, KEPLER_INLINE_TO_MEMORY_B,
  ;; MAXWELL_DMA_COPY_A: the GM20B's, also in a build of another GPU model, as ScarletNX answers this request
  (sd32 (+ at 88) #x902D) (sd32 (+ at 92) #xB197) (sd32 (+ at 96) #xB1C0)
  (sd32 (+ at 100) #xB06F) (sd32 (+ at 104) #xA140) (sd32 (+ at 108) #xB0B5)
  (sd32 (+ at 112) 1) (sd32 (+ at 120) 2) (sd32 (+ at 124) 1) (sd32 (+ at 132) 1) (sd32 (+ at 136) #x21D70)
  (sd64 (+ at 144) #x6230326D67)                                                    ; "gm20b"
  nil)

(defconstant +ga10f-chars+ #x100)      ; where the GA10F's answers wait for the second output, past the request

(mx-model-case
 (:ga10f
  (defun ctrlgpu-characteristics-ga10f (at &optional (size #xD0))
    "the GA10F's IoctlGpuCharacteristics, SIZE bytes (>= 0xD0) at AT: the first 0x70 bytes in the GM20B's layout"
    (declare (type u32 at size))
    (dotimes (i (max #xD0 size)) (sd8 (+ at i) 0))
    (sd32 at #x170) (sd32 (+ at 4) #xE) (sd32 (+ at 8) #xA1) (sd32 (+ at 12) 1)    ; arch, impl, rev, one GPC
    (sd64 (+ at 16) #x100000)
    (sd32 (+ at #x20) 6) (sd32 (+ at #x24) #x20) (sd32 (+ at #x2C) #x10000)          ; TPCs a GPC, AXI, compression page
    (sd32 (+ at #x30) #x15) (sd32 (+ at #x38) 1)                                     ; PDE coverage bits, GPC mask
    (sd32 (+ at #x3C) #x808) (sd32 (+ at #x40) #x806) (sd32 (+ at #x44) #x60)       ; SM and SPA versions, warps
    (sd32 (+ at #x48) +gmmu-va-bits+)
    (sd64 (+ at #x50) #x935FAF1EDC0155)
    (sd32 (+ at #x58) +class-2d+) (sd32 (+ at #x5C) +class-3d+) (sd32 (+ at #x60) +class-compute+)
    (sd32 (+ at #x64) (mx-model-value :gpfifo-class)) (sd32 (+ at #x68) +class-i2m+) (sd32 (+ at #x6C) +class-dma+)
    ;; eight 16-bit ioctl limits
    (sd32 (+ at #x70) #x000F001F) (sd32 (+ at #x74) #x0021002B) (sd32 (+ at #x78) #xFFFF000D)
    (sd32 (+ at #x7C) #xFFFFFFFF)
    (sd32 (+ at #x84) 1) (sd32 (+ at #x88) 1) (sd32 (+ at #x8C) 1) (sd32 (+ at #x90) 4) (sd32 (+ at #x98) 1)
    (sd64 (+ at #xA8) #x6761313066)                                                  ; "ga10f"
    (sd32 (+ at #xB4) 2) (sd32 (+ at #xB8) #x40) (sd32 (+ at #xBC) 3) (sd32 (+ at #xC0) 7) (sd32 (+ at #xC4) 1)
    (sd32 (+ at #xC8) 1)
    nil)

  (defun ioctl-ctrlgpu-ga10f (cmd n)
    "the GA10F's answers that the GM20B's have no place for -> the NvResult, or #xFFFFFFFF for the GM20B's"
    (declare (type u32 cmd n))
    (case (nv-ioctl-cmd cmd)
      (5 (if (>= (nv-ioctl-length cmd) #xE0)                        ; GET_CHARACTERISTICS: 0xE0 (0xD0) or 0xE8+ (0xD8, HOS 22+)
             (let ((sz (min (- (nv-ioctl-length cmd) 16) #xD8)))
               (declare (type u32 sz))
               (ctrlgpu-characteristics-ga10f +ga10f-chars+ sz) (sd64 0 sz)
               (setq *nv-x-off* +ga10f-chars+ *nv-x-len* sz) nv-ok)
             #xFFFFFFFF))
      (6 (sd32 16 #x3F) (setq *nv-x-off* 16 *nv-x-len* 4) nv-ok)   ; GET_TPC_MASKS: six TPCs
      (#x13 (cond ((= (nv-ioctl-dir cmd) 3)                            ; NUM_VSMS: {gpc, tpc} of the twelve SMs
                   (dotimes (k 12)
                     (sd8 (+ +ga10f-chars+ (* 2 k)) 0) (sd8 (+ +ga10f-chars+ (* 2 k) 1) (floor k 2)))
                   (dotimes (i (min n 24)) (sd8 i (d8 (+ +ga10f-chars+ i))))
                   (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 24) nv-ok)
                  (t (sd32 0 12) (sd32 4 0) nv-ok)))
      (#x14 (if (= (nv-ioctl-dir cmd) 3)                            ; VSMS_MAPPING on Ounce: 12 SMs across 6 TPCs
                (progn (dotimes (k 12)
                         (sd8 (+ +ga10f-chars+ (* 2 k)) 0) (sd8 (+ +ga10f-chars+ (* 2 k) 1) (floor k 2)))
                       (dotimes (i (min n 24)) (sd8 i (d8 (+ +ga10f-chars+ i))))
                       (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 24) nv-ok)
                #xFFFFFFFF))
      (#x1F (dotimes (e 3)                                          ; GET_ENGINE_INFO: graphics, copy, async copy
              (sd32 (+ +ga10f-chars+ (* 16 e)) e) (sd32 (+ +ga10f-chars+ (* 16 e) 4) 0)
              (sd32 (+ +ga10f-chars+ (* 16 e) 8) e) (sd32 (+ +ga10f-chars+ (* 16 e) 12) 0))
            (sd32 0 48) (setq *nv-x-off* +ga10f-chars+ *nv-x-len* 48) nv-ok)
      (otherwise #xFFFFFFFF)))))

(defun ioctl-ctrlgpu (cmd n)
  (declare (type u32 cmd n) (ignorable n))
  (let ((r (mx-model-case (:ga10f (ioctl-ctrlgpu-ga10f cmd n)) (t #xFFFFFFFF))))
    (declare (type u32 r))
    (if (/= r #xFFFFFFFF) r (ioctl-ctrlgpu-gm20b cmd))))

(defun ioctl-ctrlgpu-gm20b (cmd)
  (declare (type u32 cmd))
  (case (nv-ioctl-cmd cmd)
    (1 (sd32 0 1) nv-ok)                                                    ; ZCULL_GET_CTX_SIZE
    (2 (sd32 0 #x20) (sd32 4 #x20) (sd32 8 #x400) (sd32 12 #x800) (sd32 16 #x20)   ; ZCULL_GET_INFO
       (sd32 20 #x20) (sd32 24 #xC0) (sd32 28 #x20) (sd32 32 #x40) (sd32 36 #x10)
       nv-ok)
    ((3 4) nv-ok)                                                           ; ZBC_SET_TABLE, ZBC_QUERY_TABLE
    (5 (ctrlgpu-characteristics 16) (sd64 0 #xA0) (setq *nv-x-off* 16 *nv-x-len* #xA0) nv-ok)
    (6 (sd32 16 3) (setq *nv-x-off* 16 *nv-x-len* 4) nv-ok)                 ; GET_TPC_MASKS
    (#x13 (sd32 0 2) (sd32 4 0)                                             ; NUM_VSMS, then {gpc, tpc} of each SM
          (sd32 #x100 #x01000000) (setq *nv-x-off* #x100 *nv-x-len* 4) nv-ok)
    (#x14 (if (= (nv-ioctl-dir cmd) 3)                                      ; VSMS_MAPPING, in its own buffer
              (progn (sd32 0 #x01000000) (setq *nv-x-off* 0 *nv-x-len* 4))
              (progn (sd32 0 7) (sd32 4 1)))                                ; ZBC_GET_ACTIVE_SLOT_MASK
          nv-ok)
    (#x15 (sd32 0 100) nv-ok)                                               ; PMU_GET_GPU_LOAD
    (#x1C (sd64 0 (gpu-ticks)) nv-ok)                                       ; GET_GPU_TIME
    (otherwise (nv-unknown-ioctl cmd))))

;;; ---- /dev/nvhost-gpu: a GPU channel ---------------------------------------------------------------------------

(defun nv-syncpt-alloc ()
  "allocate a syncpoint id from nvdrv/GPU's allocator -> id in [+SYNCPT-FIRST+, +CHANNELS+), or 0 when none is free"
  (nv-gpu-wait-idle)
  (maxwell-syncpt-alloc))

(defun nv-syncpt-free (id)
  "release syncpoint ID back to nvdrv/GPU's allocator"
  (declare (type u32 id))
  (nv-gpu-wait-idle)
  (maxwell-syncpt-free id)
  nil)

(defun nv-tsg-share (fd sp)
  "if FD is bound to a TSG that another channel FD in the same subcontext already joined, share its MME state with SP"
  (declare (type u32 fd sp))
  (let ((tsg (aref *nvf-tsg* fd))
        (shared nil))
    (declare (type u32 tsg))
    (when (and (/= tsg 0) (/= sp 0))
      (dotimes (other nv-fds)
        (when (and (not shared) (/= other fd) (= (aref *nvf-dev* other) dev-gpu)
                   (= (aref *nvf-tsg* other) tsg) (= (aref *nvf-subctx* other) (aref *nvf-subctx* fd))
                   (/= (aref *nvf-chan* other) 0))
          (maxwell-channel-share sp (aref *nvf-chan* other))
          (setq shared t)))))
  nil)

(defun gpu-channel (fd)
  "the fd's channel, opened on first use -> its number, which is its syncpoint's id, or 0 when none is free"
  (declare (type u32 fd))
  (when (= (aref *nvf-chan* fd) 0)
    (nv-gpu-wait-busy)
    (let ((sp (maxwell-channel-open)))
      (declare (type u32 sp))
      (setf (aref *nvf-chan* fd) sp)
      (when (/= sp 0) (nv-tsg-share fd sp))))
  (aref *nvf-chan* fd))

(defun gpu-submit (fd cmd n extra extra-size &optional (from-ioctl 0))
  "SUBMIT_GPFIFO (the entries after the 24-byte header) or SUBMIT_GPFIFO_EX (in EXTRA, guest memory)"
  (declare (type u32 fd cmd n) (type u64 extra extra-size) (type u8 from-ioctl))
  (let* ((num (d32 8)) (flags (d32 12)) (fid (d32 16)) (fval (d32 20)) (ex (= (nv-ioctl-cmd cmd) #x1B))
         (room (if ex (if (= extra 0) 0 (floor extra-size 8)) (if (> n 24) (floor (- n 24) 8) 0)))
         (sp (gpu-channel fd))
         (host (if (logbitp 1 flags) 2 0))
         (incs (+ host (if (logbitp 8 flags) fval 0)))
         (wait-id (if (and (logbitp 0 flags) (/= fid +no-syncpt+)) fid +no-syncpt+)))
    (declare (type u32 num flags fid fval room sp host incs wait-id))
    (when (> num room)
      (when (nv-say-once 7) (say 0 "nvdrv: SUBMIT_GPFIFO of " (udec num) " entries in a buffer of " (udec room)))
      (setq num room))
    (if (= sp 0)
        nv-insufficient-memory
        (let ((mode 0)) ; 0: none, 1: direct, 2: staged
          (declare (type u8 mode))
          (cond
            ((and (= *nv-gpu-busy* 0)
                  (= *nv-stage-njobs* 0)
                  (= (maxwell-submit-begin sp num host wait-id fval) 1))
             (setq mode 1))
            ((= (nv-gpu-stage-begin sp num host wait-id fval) 1)
             (setq mode 2))
            ((= from-ioctl 0)
             (nv-gpu-wait-idle)
             (if (or (>= fd nv-fds) (/= (aref *nvf-dev* fd) dev-gpu))
                 (return-from gpu-submit nv-invalid-state)
                 (progn
                   (setq sp (aref *nvf-chan* fd))
                   (when (= sp 0) (return-from gpu-submit nv-insufficient-memory))
                   (cond
                     ((and (= *nv-gpu-busy* 0)
                           (= *nv-stage-njobs* 0)
                           (= (maxwell-submit-begin sp num host wait-id fval) 1))
                      (setq mode 1))
                     ((= (nv-gpu-stage-begin sp num host wait-id fval) 1)
                      (setq mode 2)))))))
          (if (= mode 0)
              nv-insufficient-memory
              (let ((promised (maxwell-syncpt-promise sp incs)))
                (declare (type u32 promised))
                (if (= mode 1)
                    (dotimes (i num) (maxwell-submit-entry (if ex (wr64 (+ extra (* 8 i))) (d64 (+ 24 (* 8 i))))))
                    (dotimes (i num) (nv-gpu-stage-entry (if ex (wr64 (+ extra (* 8 i))) (d64 (+ 24 (* 8 i)))))))
                (if (/= from-ioctl 0)
                    (setq *nv-kick-pending* 1)
                    (nv-gpu-kick))
                (sd32 16 sp)
                (sd32 20 promised)
                nv-ok))))))

(defun ioctl-gpu (fd cmd n extra extra-size)
  (declare (type u32 fd cmd n) (type u64 extra extra-size))
  (case (nv-ioctl-cmd cmd)
    ((1 3 #xA #xB #xC #xD #x17 #x1D) nv-ok)                                ; channel set-up nothing here reads
    ((8 #x1B) (gpu-submit fd cmd n extra extra-size 1))
    (9 (sd64 8 (d32 0)) nv-ok)                                              ; ALLOC_OBJ_CTX: the class names the object
    (#x14 (setf (aref *nvf-user* fd) (d64 0)) nv-ok)                        ; SET_USER_DATA
    (#x15 (sd64 0 (aref *nvf-user* fd)) nv-ok)                              ; GET_USER_DATA
    (#x16 (dotimes (i n) (sd8 i 0)) nv-ok)                                  ; GET_ERROR_NOTIFICATION: none
    ((#x18 #x1A) (let ((sp (gpu-channel fd)))                         ; ALLOC_GPFIFO_EX / EX2: the fence as it stands
                  (declare (type u32 sp))
                  (sd32 12 sp) (sd32 16 (maxwell-syncpt-read sp)))
                nv-ok)
    (otherwise
     (mx-model-case
      (:ga10f (case (nv-ioctl-cmd cmd)
                (#x20 nv-ok)                                                ; OPEN
                (#x1E (if (< n 16)                                          ; GET_USER_SYNCPOINT: gpu_va, syncpoint_id, max
                          nv-bad-parameter
                          (let* ((sp (gpu-channel fd))
                                 (gva (if (= sp 0) 0 (maxwell-syncpt-gva sp))))
                            (declare (type u32 sp) (type u64 gva))
                            (when (and (/= sp 0) (= gva 0))
                              (setq gva (va-alloc va-unit va-unit))
                              (when (/= gva 0) (maxwell-syncpt-set-gva sp gva)))
                            (if (= gva 0)
                                nv-insufficient-memory
                                (progn (sd64 0 gva) (sd32 8 sp) (sd32 12 (maxwell-syncpt-read sp)) nv-ok)))))
                (#x1F (if (< n 8) nv-bad-parameter nv-ok))                  ; SET_PREEMPTION_MODE
                (otherwise (nv-unknown-ioctl cmd))))
      (t (nv-unknown-ioctl cmd))))))

;;; ---- /dev/nvhost-tsg-gpu: the GA10F's TSG, which groups channel fds -----------------------------------------------

(mx-model-case
 (:ga10f
  (defun ioctl-tsg (fd cmd)
    (declare (type u32 fd cmd))
    (let ((ch (d32 0)) (sub 0) (r nv-ok))
      (declare (type u32 ch sub r))
      (cond
        ((= cmd #xC0045408) (if (/= ch 0) nv-ok nv-bad-parameter))
        ((not (or (= cmd #xC0045401) (= cmd #xC0045402) (= cmd #xC018540B))) nv-not-implemented)
        (t
         (when (= cmd #xC018540B)                                   ; BIND_CHANNEL_EX: the subcontext, 16 bytes of 0
           (setq sub (d32 4))
           (when (>= sub 64) (setq r nv-bad-parameter))
           (dotimes (i 16) (when (/= (d8 (+ 8 i)) 0) (setq r nv-bad-parameter))))
         (cond ((/= r nv-ok) r)
               ((or (>= ch nv-fds) (/= (aref *nvf-dev* ch) dev-gpu)) nv-bad-parameter)
               ((= cmd #xC0045402)                                  ; UNBIND_CHANNEL: one this TSG has
                (if (/= (aref *nvf-tsg* ch) fd)
                    nv-bad-parameter
                    (progn (setf (aref *nvf-tsg* ch) 0 (aref *nvf-subctx* ch) 0) nv-ok)))
               ((/= (aref *nvf-tsg* ch) 0) nv-invalid-state)        ; bound already
               (t (setf (aref *nvf-tsg* ch) fd (aref *nvf-subctx* ch) sub)
                  (when (/= (aref *nvf-chan* ch) 0) (nv-tsg-share ch (aref *nvf-chan* ch)))
                  nv-ok))))))))

;;; ---- host1x channels: /dev/nvhost-nvdec, /dev/nvhost-vic, /dev/nvhost-nvjpg ---------------------------------------

(defconstant +h1x-cmdbuf-size+ 12)
(defconstant +h1x-cb-words+ #x100000)
(defconstant +h1x-job-words+ (ash 1 24))

(defun h1x-chan-alloc (dev)
  "allocate a host1x channel slot for DEV -> 1 + slot, or 0 when full"
  (declare (type u8 dev))
  (let ((slot 0))
    (declare (type u8 slot))
    (dotimes (c +h1x-chans+)
      (when (and (= slot 0) (= (aref *h1x-used* c) 0))
        (setf (aref *h1x-used* c) 1
              (aref *h1x-cls* c) (cond ((= dev dev-vic) #x5D)
                                       ((= dev dev-nvdec) #xF0)
                                       (t #xC0))
              (aref *h1x-method* c) 0
              (aref *h1x-payload* c) 0)
        (let ((base (* c +h1x-regs+)))
          (declare (type u32 base))
          (dotimes (r +h1x-regs+) (setf (aref *h1x-regs* (+ base r)) 0)))
        (setq slot (+ c 1))))
    slot))

(defun h1x-dec-close (c)
  "close any host media decoder bound to host1x channel C"
  (declare (type u32 c))
  (nv-gpu-nvdec-invalidate-ch-unlocked c)
  (let ((h (aref *h1x-dec-h* c)))
    (declare (type s32 h))
    (when (>= h 0) (host-media-close (ldb (byte 32 0) h)))
    (setf (aref *h1x-dec-h* c) -1
          (aref *h1x-dec-app* c) 0
          (aref *h1x-last-hdr-n* c) 0))
  (setf (aref *vp9-frame-no* c) 0)
  (dotimes (i 8)
    (setf (aref *vp9-ref-surf* (+ (* c 8) i)) 0
          (aref *vp9-ref-age* (+ (* c 8) i)) 0))
  (dotimes (i 4) (setf (aref *vp9-lf-ref* (+ (* c 4) i)) 0))
  (dotimes (i 2) (setf (aref *vp9-lf-mode* (+ (* c 2) i)) 0))
  (dotimes (i 100) (setf (aref *vp9-last-seg* (+ (* c 100) i)) 0))
  nil)

(defun h1x-chan-free (fd)
  "release host1x channel slot held by FD"
  (declare (type u32 fd))
  (let ((s (aref *nvf-h1x-ch* fd)))
    (declare (type u8 s))
    (when (/= s 0)
      (h1x-dec-close (- s 1))
      (setf (aref *h1x-used* (- s 1)) 0
            (aref *nvf-h1x-ch* fd) 0)))
  nil)

(defun h1x-owns-syncpt-p (fd id)
  (declare (type u32 fd id))
  (if (= id 0)
      nil
      (let ((base (* fd h1x-syncpts)) (found nil))
        (declare (type u32 base))
        (dotimes (i h1x-syncpts found)
          (when (= (aref *nvf-h1x-sp* (+ base i)) id) (setq found t))))))

(defun h1x-get-syncpt (fd n)
  (declare (type u32 fd n))
  (if (< n 8)
      nv-bad-parameter
      (let ((idx (d32 0)))
        (declare (type u32 idx))
        (if (>= idx h1x-syncpts)
            nv-bad-parameter
            (let* ((slot (+ (* fd h1x-syncpts) idx))
                   (sp (aref *nvf-h1x-sp* slot)))
              (declare (type u32 slot sp))
              (when (= sp 0)
                (setq sp (nv-syncpt-alloc))
                (setf (aref *nvf-h1x-sp* slot) sp))
              (if (= sp 0)
                  nv-insufficient-memory
                  (progn (sd32 4 sp) nv-ok)))))))

(defun h1x-map-buffer (n)
  (declare (type u32 n))
  (if (< n 12)
      nv-bad-parameter
      (let ((count (min (d32 0) (floor (- n 12) 8)))
            (r nv-ok))
        (declare (type u32 count r))
        (dotimes (i count)
          (let* ((at (+ 12 (* 8 i)))
                 (e (h1x-iova-map (d32 at))))
            (declare (type u32 at e))
            (sd32 (+ at 4) *h1x-iova-out*)
            (when (and (/= e nv-ok) (= r nv-ok)) (setq r e))))
        r)))

(defun h1x-wait-threshold (cur v)
  "resolve 24-bit host1x WaitSyncpt threshold V nearest current CUR (UNVERIFIED)"
  (declare (type u32 cur v))
  (let* ((range (ash 1 24))
         (tval (logior (logand cur (lognot (- range 1))) (logand v #xFFFFFF)))
         (diff (sext 32 (wrap 32 (- tval cur)))))
    (declare (type u32 range tval) (type (signed-byte 32) diff))
    (if (< diff (- (ash range -1))) (wrap 32 (+ tval range)) tval)))

(defun h1x-control-method (ch method v)
  "execute CH_CLASS_CONTROL method METHOD with payload V on channel CH"
  (declare (type u32 ch method v))
  (case method
    (#x08 (let ((id (ash v -24))
                (th (h1x-wait-threshold (maxwell-syncpt-read (ash v -24)) v)))
            (declare (type u32 id th))
            (when (not (maxwell-syncpt-reached-p id th)) (nv-gpu-run))))
    (#x4E (setf (aref *h1x-payload* ch) v))
    (#x50 (when (not (maxwell-syncpt-reached-p v (aref *h1x-payload* ch))) (nv-gpu-run))))
  nil)

(defun h1x-gob-x (x)
  (declare (type u32 x))
  (mx-model-case
    (:ga10f (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15)))
    (t (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)))))

(defun h1x-gob-y (y)
  (declare (type u32 y))
  (mx-model-case
    (:ga10f (logior (ash (logand y 4) 5) (ash (logand y 3) 4)))
    (t (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))))

(defun h1x-bl-row-base (y wb bh)
  "y-dependent byte base of row Y in a block-linear surface WB bytes wide, 2^BH GOBs high"
  (declare (type u32 y wb bh))
  (let* ((gy (ash y -3))
         (gobs-x (ash (+ wb 63) -6))
         (block-bytes (ash 512 bh))
         (in-block (ash (logand gy (- (ash 1 bh) 1)) 9)))
    (declare (type u32 gy gobs-x block-bytes) (type u64 in-block))
    (+ (* (the u64 (ash gy (- bh))) gobs-x block-bytes) in-block (h1x-gob-y y))))

(defun h1x-bl-x-off (x bh)
  "x-dependent byte offset in a block-linear surface 2^BH GOBs high"
  (declare (type u32 x bh))
  (+ (ash (the u64 (ash x -6)) (+ 9 bh)) (h1x-gob-x x)))

(defun h1x-bl-offset (x y wb h bh)
  "byte offset of (X, Y) in a block-linear surface WB bytes wide, H rows high, 2^BH GOBs high"
  (declare (type u32 x y wb h bh) (ignore h))
  (+ (h1x-bl-x-off x bh) (h1x-bl-row-base y wb bh)))

(defun nvdec-stage-wmem (mh dst-off bits len)
  "stage LEN bytes from wide guest address BITS into media stream MH at DST-OFF (8-byte wr64 chunks)"
  (declare (type u32 mh dst-off len) (type u64 bits))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (<= (+ i 8) len) do
      (let ((w (wr64 (+ bits i)))
            (o (+ dst-off i)))
        (declare (type u64 w) (type u32 o))
        (host-media-put mh o (logand (ldb (byte 32 0) w) #xFF))
        (host-media-put mh (+ o 1) (logand (ldb (byte 32 0) (ash w -8)) #xFF))
        (host-media-put mh (+ o 2) (logand (ldb (byte 32 0) (ash w -16)) #xFF))
        (host-media-put mh (+ o 3) (logand (ldb (byte 32 0) (ash w -24)) #xFF))
        (host-media-put mh (+ o 4) (logand (ldb (byte 32 0) (ash w -32)) #xFF))
        (host-media-put mh (+ o 5) (logand (ldb (byte 32 0) (ash w -40)) #xFF))
        (host-media-put mh (+ o 6) (logand (ldb (byte 32 0) (ash w -48)) #xFF))
        (host-media-put mh (+ o 7) (logand (ldb (byte 32 0) (ash w -56)) #xFF)))
      (setq i (+ i 8)))
    (loop while (< i len) do
      (host-media-put mh (+ dst-off i) (wr8 (+ bits i)))
      (setq i (+ i 1))))
  nil)

(defun nvdec-put-status (st ok mbs)
  (declare (type u64 st) (type u32 mbs))
  (when (/= st 0)
    (ww32 st (if ok mbs 0))
    (ww32 (+ st 4) 0)
    (ww32 (+ st 8) 100000)
    (ww32 (+ st 12) (if ok 0 1)))
  nil)

(defun nvdec-ensure-decoder (ch app codec)
  "ensure host media decoder for host1x channel CH and CODEC; returns handle or < 0 if unavailable"
  (declare (type u32 ch app codec))
  (let ((h (aref *h1x-dec-h* ch)))
    (declare (type s32 h))
    (when (and (>= h 0) (= (aref *h1x-dec-app* ch) app))
      (return-from nvdec-ensure-decoder h))
    (h1x-dec-close ch)
    (setq h (host-media-open-config codec 0 0 1 0 0))
    (when (>= h 0)
      (setf (aref *h1x-dec-h* ch) h
            (aref *h1x-dec-app* ch) app))
    h))

(defun nvdec-write-pic (mh luma-iova chroma-iova pitch-y pitch-c bh surf-w surf-h ch)
  "write the decoded NVDEC picture from MH into block-linear NV12 guest surfaces and publish GPU-resident copy; T on success"
  (declare (type u32 mh pitch-y pitch-c bh surf-w surf-h ch) (type u64 luma-iova chroma-iova))
  (let ((dw (host-media-width mh))
        (dh (host-media-height mh)))
    (declare (type u32 dw dh))
    (when (or (= dw 0) (= dh 0) (> bh 5))
      (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-nvdec-log-mask* #x100) 0))
        (setq *h1x-nvdec-log-mask* (logior *h1x-nvdec-log-mask* #x100))
        (say 2 "nvdec: write-pic skipped (dw=" (udec dw) " dh=" (udec dh) " bh=" (udec bh) ")"))
      (return-from nvdec-write-pic nil))
    (let* ((pw (min dw (min surf-w (min pitch-y (logand pitch-c (lognot 1))))))
           (ph (min dh surf-h))
           (gob-rows (ash 1 (+ 3 bh)))
           (ext-y (* (logand (+ pitch-y 63) (lognot 63))
                     (logand (+ surf-h (- gob-rows 1)) (lognot (- gob-rows 1)))))
           (ch-rows (ash (+ surf-h 1) -1))
           (ext-c (* (logand (+ pitch-c 63) (lognot 63))
                     (logand (+ ch-rows (- gob-rows 1)) (lognot (- gob-rows 1)))))
           (py (h1x-iova-guest luma-iova ext-y))
           (pc (h1x-iova-guest chroma-iova ext-c)))
      (declare (type u32 pw ph gob-rows ch-rows) (type u64 ext-y ext-c py pc))
      (when (or (= pw 0) (= ph 0) (= py 0) (= pc 0))
        (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-nvdec-log-mask* #x200) 0))
          (setq *h1x-nvdec-log-mask* (logior *h1x-nvdec-log-mask* #x200))
          (say 2 "nvdec: write-pic unmapped (pw=" (udec pw) " ph=" (udec ph)
               " py=0x" (hex py 10) " pc=0x" (hex pc 10) ")"))
        (return-from nvdec-write-pic nil))
      (when (and (/= py 0) (> ext-y 0)) (nv-gpu-cpu-mem-sync-unlocked py ext-y 1))
      (when (and (/= pc 0) (> ext-c 0)) (nv-gpu-cpu-mem-sync-unlocked pc ext-c 1))
      (let ((fast-y (and (= dw pw) (= (logand pw 3) 0))))
        (dotimes (y ph)
          (let ((rb (+ py (h1x-bl-row-base y pitch-y bh))))
            (declare (type u64 rb))
            (if fast-y
                (let ((cols4 (ash pw -2))
                      (row-w (* y (ash dw -2)))
                      (x4 0))
                  (declare (type u32 cols4 row-w x4))
                  (loop while (<= (+ x4 2) cols4) do
                    (let ((w0 (ldb (byte 32 0) (host-media-sample mh 4 (+ row-w x4))))
                          (w1 (ldb (byte 32 0) (host-media-sample mh 4 (+ row-w x4 1)))))
                      (declare (type u32 w0 w1))
                      (ww64 (+ rb (h1x-bl-x-off (ash x4 2) bh))
                            (logior (the u64 w0) (ash (the u64 w1) 32))))
                    (setq x4 (+ x4 2)))
                  (when (< x4 cols4)
                    (let ((w32 (ldb (byte 32 0) (host-media-sample mh 4 (+ row-w x4)))))
                      (declare (type u32 w32))
                      (ww32 (+ rb (h1x-bl-x-off (ash x4 2) bh)) w32))))
                (let ((row-b (* y dw)))
                  (declare (type u32 row-b))
                  (dotimes (x pw)
                    (ww8 (+ rb (h1x-bl-x-off x bh))
                         (logand (host-media-sample mh 0 (+ row-b x)) #xFF))))))))
      (let* ((cw-bytes (* (ash (+ pw 1) -1) 2))
             (c-rows (ash (+ ph 1) -1))
             (dec-cw (ash (+ dw 1) -1))
             (fast-c (and (= dw pw) (= (logand cw-bytes 3) 0))))
        (declare (type u32 cw-bytes c-rows dec-cw))
        (dotimes (y c-rows)
          (let ((rb (+ pc (h1x-bl-row-base y pitch-c bh))))
            (declare (type u64 rb))
            (if fast-c
                (let ((cols4 (ash cw-bytes -2))
                      (row-w (* y (ash cw-bytes -2)))
                      (x4 0))
                  (declare (type u32 cols4 row-w x4))
                  (loop while (<= (+ x4 2) cols4) do
                    (let ((w0 (ldb (byte 32 0) (host-media-sample mh 8 (+ row-w x4))))
                          (w1 (ldb (byte 32 0) (host-media-sample mh 8 (+ row-w x4 1)))))
                      (declare (type u32 w0 w1))
                      (ww64 (+ rb (h1x-bl-x-off (ash x4 2) bh))
                            (logior (the u64 w0) (ash (the u64 w1) 32))))
                    (setq x4 (+ x4 2)))
                  (when (< x4 cols4)
                    (let ((w32 (ldb (byte 32 0) (host-media-sample mh 8 (+ row-w x4)))))
                      (declare (type u32 w32))
                      (ww32 (+ rb (h1x-bl-x-off (ash x4 2) bh)) w32))))
                (let ((row-u (* y dec-cw)))
                  (declare (type u32 row-u))
                  (dotimes (x (ash (+ pw 1) -1))
                    (let ((xb (ash x 1)))
                      (declare (type u32 xb))
                      (ww8 (+ rb (h1x-bl-x-off xb bh))
                           (logand (host-media-sample mh 1 (+ row-u x)) #xFF))
                      (ww8 (+ rb (h1x-bl-x-off (+ xb 1) bh))
                           (logand (host-media-sample mh 2 (+ row-u x)) #xFF)))))))))
      (when (and (/= py 0) (> ext-y 0)) (nv-gpu-cpu-mem-sync-unlocked py ext-y 0))
      (when (and (/= pc 0) (> ext-c 0)) (nv-gpu-cpu-mem-sync-unlocked pc ext-c 0))
      (when (and (/= py 0) (/= pc 0) (> ext-y 0) (> ext-c 0)
                 (<= ext-y #xFFFFFFFF) (<= ext-c #xFFFFFFFF))
        (nv-gpu-nvdec-publish-unlocked (ldb (byte 39 0) py) (wrap 32 ext-y)
                                       (ldb (byte 39 0) pc) (wrap 32 ext-c)
                                       pitch-y pitch-c bh ch))
      (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-nvdec-log-mask* #x400) 0))
        (setq *h1x-nvdec-log-mask* (logior *h1x-nvdec-log-mask* #x400))
        (say 2 "nvdec: wrote " (udec pw) "x" (udec ph) " NV12 (ext-y=" (udec ext-y) " ext-c=" (udec ext-c) ")"))
      t)))

;;; ---- H.264 parameter sets and packet builder (ported from ScarletNX nvdec.c) ------------------------

(defun nvdec-bw-bit (buf bytes bit-pos ovf b)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf b))
  (if (or (/= ovf 0) (>= bytes 512))
      (values bytes bit-pos 1)
      (progn
        (when (= bit-pos 0) (setf (aref buf bytes) 0))
        (when (/= b 0) (setf (aref buf bytes) (logior (aref buf bytes) (ash #x80 (- bit-pos)))))
        (let ((np (+ bit-pos 1)))
          (declare (type u32 np))
          (if (= np 8) (values (+ bytes 1) 0 0) (values bytes np 0))))))

(defun nvdec-bw-bits (buf bytes bit-pos ovf v n)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf v n))
  (let ((i n))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (multiple-value-setq (bytes bit-pos ovf)
        (nvdec-bw-bit buf bytes bit-pos ovf (logand (ash v (- i)) 1)))))
  (values bytes bit-pos ovf))

(defun nvdec-bw-ue (buf bytes bit-pos ovf v)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf v))
  (let ((x (+ (the u64 v) 1))
        (len 0))
    (declare (type u64 x) (type u32 len))
    (loop while (/= (ash x (- (+ len 1))) 0) do (setq len (+ len 1)))
    (multiple-value-setq (bytes bit-pos ovf) (nvdec-bw-bits buf bytes bit-pos ovf 0 len))
    (let ((i (+ len 1)))
      (declare (type u32 i))
      (loop while (> i 0) do
        (setq i (- i 1))
        (multiple-value-setq (bytes bit-pos ovf)
          (nvdec-bw-bit buf bytes bit-pos ovf (logand (ldb (byte 32 0) (ash x (- i))) 1))))))
  (values bytes bit-pos ovf))

(defun nvdec-bw-se (buf bytes bit-pos ovf v)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf) (type (signed-byte 32) v))
  (let ((code (if (> v 0) (- (* 2 (ldb (byte 32 0) v)) 1) (* 2 (ldb (byte 32 0) (- v))))))
    (declare (type u32 code))
    (nvdec-bw-ue buf bytes bit-pos ovf code)))

(defun nvdec-bw-end (buf bytes bit-pos ovf)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf))
  (multiple-value-setq (bytes bit-pos ovf) (nvdec-bw-bit buf bytes bit-pos ovf 1))
  (loop while (/= bit-pos 0) do
    (when (/= ovf 0) (return))
    (multiple-value-setq (bytes bit-pos ovf) (nvdec-bw-bit buf bytes bit-pos ovf 0)))
  (values bytes bit-pos ovf))

(defun nvdec-bw-scaling-list (buf bytes bit-pos ovf guest-ptr n)
  (declare (type (simple-array u8 (512)) buf) (type u32 bytes bit-pos ovf n) (type u64 guest-ptr))
  (let ((last-scale 8))
    (declare (type (signed-byte 32) last-scale))
    (dotimes (i n)
      (let* ((zi (if (= n 16) (aref *nvdec-zig4* i) (aref *nvdec-zig8* i)))
             (v (wr8 (+ guest-ptr zi)))
             (delta (- (the (signed-byte 32) v) last-scale)))
        (declare (type u32 zi v) (type (signed-byte 32) delta))
        (when (> delta 127) (setq delta (- delta 256)))
        (when (< delta -128) (setq delta (+ delta 256)))
        (multiple-value-setq (bytes bit-pos ovf) (nvdec-bw-se buf bytes bit-pos ovf delta))
        (setq last-scale v))))
  (values bytes bit-pos ovf))

(defun nvdec-h264-nal-unit (dst off cap header rbsp n)
  "write Annex B NAL unit with emulation prevention to DST[OFF..CAP) -> bytes written or 0"
  (declare (type (simple-array u8 (512)) dst rbsp) (type u32 off cap header n))
  (when (< (- cap off) 5) (return-from nvdec-h264-nal-unit 0))
  (setf (aref dst off) 0 (aref dst (+ off 1)) 0 (aref dst (+ off 2)) 0 (aref dst (+ off 3)) 1
        (aref dst (+ off 4)) (logand header #xFF))
  (let ((o (+ off 5))
        (zeros 0))
    (declare (type u32 o zeros))
    (dotimes (i n)
      (let ((b (aref rbsp i)))
        (declare (type u8 b))
        (when (and (>= zeros 2) (<= b 3))
          (when (>= o cap) (return-from nvdec-h264-nal-unit 0))
          (setf (aref dst o) 3)
          (setq o (+ o 1) zeros 0))
        (when (>= o cap) (return-from nvdec-h264-nal-unit 0))
        (setf (aref dst o) b)
        (setq o (+ o 1) zeros (if (= b 0) (+ zeros 1) 0))))
    (- o off)))

(defun nvdec-h264-compose-ps (pic)
  "compose H.264 SPS + PPS from H264DecoderContext at guest PIC into *NVDEC-HDR-BUF* -> length or 0"
  (declare (type u64 pic))
  (let* ((lo (wr32 (+ pic #xB0)))
         (hi (wr32 (+ pic #xB4)))
         (chroma-idc (logand (ash lo -12) 3))
         (poc-type (logand (ash lo -14) 3))
         (pw-mbs (wr32 (+ pic #x64)))
         (fh-mbs (wr32 (+ pic #x68)))
         (mbs-only (if (/= (wr32 (+ pic #x60)) 0) 1 0))
         (t8x8 (if (/= (wr32 (+ pic #x88)) 0) 1 0))
         (l0 (wr32 (+ pic #x78)))
         (l1 (wr32 (+ pic #x7C)))
         (max-ref (max 4 (let ((m (max l0 l1))) (if (< m 15) (+ m 1) 16)))))
    (declare (type u32 lo hi chroma-idc poc-type pw-mbs fh-mbs mbs-only t8x8 l0 l1 max-ref))
    (when (or (= pw-mbs 0) (= fh-mbs 0) (> pw-mbs 256) (> fh-mbs 256) (and (= mbs-only 0) (< fh-mbs 2)))
      (return-from nvdec-h264-compose-ps 0))
    (let ((bytes 0) (bp 0) (ovf 0) (sps-len 0) (pps-len 0))
      (declare (type u32 bytes bp ovf sps-len pps-len))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bits *nvdec-rbsp* bytes bp ovf 100 8))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bits *nvdec-rbsp* bytes bp ovf 0 8))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bits *nvdec-rbsp* bytes bp ovf 51 8))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf chroma-idc))
      (when (= chroma-idc 3)
        (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 0)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf
                                                        (logand (ash (wr32 (+ pic #x2D0)) -1) 1)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf (logand (ash lo -8) #xF)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf poc-type))
      (cond ((= poc-type 0)
             (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf (wr32 (+ pic #x58)))))
            ((= poc-type 1)
             (multiple-value-setq (bytes bp ovf)
               (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (if (/= (wr32 (+ pic #x5C)) 0) 1 0)))
             (multiple-value-setq (bytes bp ovf) (nvdec-bw-se *nvdec-rbsp* bytes bp ovf 0))
             (multiple-value-setq (bytes bp ovf) (nvdec-bw-se *nvdec-rbsp* bytes bp ovf 0))
             (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf max-ref))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf (- pw-mbs 1)))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf (- (if (= mbs-only 1) fh-mbs (ash fh-mbs -1)) 1)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf mbs-only))
      (when (= mbs-only 0)
        (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (logand lo 1))))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (logand (ash lo -1) 1)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-end *nvdec-rbsp* bytes bp ovf))
      (when (/= ovf 0) (return-from nvdec-h264-compose-ps 0))
      (setq sps-len (nvdec-h264-nal-unit *nvdec-hdr-buf* 0 512 #x67 *nvdec-rbsp* bytes))
      (when (= sps-len 0) (return-from nvdec-h264-compose-ps 0))
      (setq bytes 0 bp 0 ovf 0)
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (if (/= (wr32 (+ pic #x70)) 0) 1 0)))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (if (/= (wr32 (+ pic #x74)) 0) 1 0)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf l0))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-ue *nvdec-rbsp* bytes bp ovf l1))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (logand (ash lo -2) 1)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bits *nvdec-rbsp* bytes bp ovf (logand hi 3) 2))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-se *nvdec-rbsp* bytes bp ovf (sext 6 (logand (ash lo -16) #x3F))))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-se *nvdec-rbsp* bytes bp ovf 0))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-se *nvdec-rbsp* bytes bp ovf (sext 5 (logand (ash lo -22) #x1F))))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (if (/= (wr32 (+ pic #x80)) 0) 1 0)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (logand (ash lo -3) 1)))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf (if (/= (wr32 (+ pic #x84)) 0) 1 0)))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf t8x8))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 1))
      (dotimes (i 6)
        (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf 1))
        (multiple-value-setq (bytes bp ovf)
          (nvdec-bw-scaling-list *nvdec-rbsp* bytes bp ovf (+ pic #x1C0 (* 16 i)) 16)))
      (when (= t8x8 1)
        (let ((n8 (if (= chroma-idc 3) 6 2)))
          (declare (type u32 n8))
          (dotimes (i n8)
            (let ((pres (if (< i 2) 1 0)))
              (declare (type u32 pres))
              (multiple-value-setq (bytes bp ovf) (nvdec-bw-bit *nvdec-rbsp* bytes bp ovf pres))
              (when (= pres 1)
                (multiple-value-setq (bytes bp ovf)
                  (nvdec-bw-scaling-list *nvdec-rbsp* bytes bp ovf (+ pic #x220 (* 64 i)) 64)))))))
      (multiple-value-setq (bytes bp ovf)
        (nvdec-bw-se *nvdec-rbsp* bytes bp ovf (sext 5 (ash lo -27))))
      (multiple-value-setq (bytes bp ovf) (nvdec-bw-end *nvdec-rbsp* bytes bp ovf))
      (when (/= ovf 0) (return-from nvdec-h264-compose-ps 0))
      (setq pps-len (nvdec-h264-nal-unit *nvdec-hdr-buf* sps-len 512 #x68 *nvdec-rbsp* bytes))
      (if (= pps-len 0) 0 (+ sps-len pps-len)))))

(defun nvdec-h264-nal-ok-p (b)
  (declare (type u8 b))
  (let ((typ (logand b #x1F)))
    (declare (type u32 typ))
    (and (= (ash b -7) 0) (>= typ 1) (<= typ 23))))

(defun nvdec-h264-avcc-p (bits len)
  (declare (type u64 bits) (type u32 len))
  (let ((o 0))
    (declare (type u32 o))
    (loop while (< o len) do
      (when (< (- len o) 5) (return-from nvdec-h264-avcc-p nil))
      (let ((nlen (logior (ash (wr8 (+ bits o)) 24) (ash (wr8 (+ bits o 1)) 16)
                          (ash (wr8 (+ bits o 2)) 8) (wr8 (+ bits o 3)))))
        (declare (type u32 nlen))
        (when (or (= nlen 0) (> nlen (- len o 4)) (not (nvdec-h264-nal-ok-p (wr8 (+ bits o 4)))))
          (return-from nvdec-h264-avcc-p nil))
        (setq o (+ o 4 nlen))))
    (/= len 0)))

(defun nvdec-h264-annex-b-p (bits len)
  (declare (type u64 bits) (type u32 len))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (and (< i len) (= (wr8 (+ bits i)) 0)) do (setq i (+ i 1)))
    (and (>= i 2) (< (+ i 1) len) (= (wr8 (+ bits i)) 1) (nvdec-h264-nal-ok-p (wr8 (+ bits i 1))))))

(defun nvdec-h264-stage (ch mh hn bits len)
  "stage optional SPS/PPS prefix and H.264 bitstream into MH -> (values total-bytes prefix-sent)"
  (declare (type u32 ch mh hn len) (type u64 bits))
  (let* ((base (* ch 512))
         (same (= hn (aref *h1x-last-hdr-n* ch))))
    (declare (type u32 base))
    (when same
      (dotimes (i hn)
        (when (/= (aref *nvdec-hdr-buf* i) (aref *h1x-last-hdr* (+ base i)))
          (setq same nil)
          (return))))
    (let* ((prefix (if same 0 hn))
           (avcc (nvdec-h264-avcc-p bits len))
           (annexb (if avcc nil (nvdec-h264-annex-b-p bits len)))
           (bare (if (or avcc annexb (= len 0)) nil (nvdec-h264-nal-ok-p (wr8 bits)))))
      (declare (type u32 prefix))
      (when (not (or avcc annexb bare)) (return-from nvdec-h264-stage (values 0 0)))
      (dotimes (i prefix) (host-media-put mh i (aref *nvdec-hdr-buf* i)))
      (let ((o prefix))
        (declare (type u32 o))
        (cond (annexb
               (nvdec-stage-wmem mh o bits len)
               (setq o (+ o len)))
              (bare
               (host-media-put mh o 0) (host-media-put mh (+ o 1) 0) (host-media-put mh (+ o 2) 1)
               (setq o (+ o 3))
               (nvdec-stage-wmem mh o bits len)
               (setq o (+ o len)))
              (t
               (let ((i 0))
                 (declare (type u32 i))
                 (loop while (< i len) do
                   (let ((nlen (logior (ash (wr8 (+ bits i)) 24) (ash (wr8 (+ bits i 1)) 16)
                                       (ash (wr8 (+ bits i 2)) 8) (wr8 (+ bits i 3)))))
                     (declare (type u32 nlen))
                     (host-media-put mh o 0) (host-media-put mh (+ o 1) 0)
                     (host-media-put mh (+ o 2) 0) (host-media-put mh (+ o 3) 1)
                     (setq o (+ o 4))
                     (nvdec-stage-wmem mh o (+ bits i 4) nlen)
                     (setq o (+ o nlen) i (+ i 4 nlen)))))))
        (values o prefix)))))

(defun nvdec-h264-job (ch base st)
  (declare (type u32 ch base) (type u64 st))
  (let* ((pic (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #x300))
         (pic-sm (if (= pic 0) (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #x6C) 0))
         (mw (if (/= pic 0) (wr32 (+ pic #x64)) (if (/= pic-sm 0) (wr32 (+ pic-sm #x64)) 0)))
         (mh-mbs (if (/= pic 0) (wr32 (+ pic #x68)) (if (/= pic-sm 0) (wr32 (+ pic-sm #x68)) 0)))
         (mbs (* mw mh-mbs))
         (mbs-synth (if (and (> mw 0) (<= mw 256) (> mh-mbs 0) (<= mh-mbs 256)) mbs 1))
         (len (if (/= pic 0) (wr32 (+ pic #x48)) 0))
         (mh (nvdec-ensure-decoder ch 3 media-h264)))
    (declare (type u64 pic pic-sm) (type u32 mw mh-mbs mbs mbs-synth len) (type s32 mh))
    (when (< mh 0)
      (nvdec-put-status st t mbs-synth)
      (return-from nvdec-h264-job nil))
    (let ((bits (if (and (/= pic 0) (> len 0) (<= len #x1000000))
                    (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x102))) 8) len)
                    0)))
      (declare (type u64 bits))
      (when (or (= pic 0) (= bits 0))
        (setf (aref *h1x-last-hdr-n* ch) 0)
        (nvdec-put-status st nil mbs)
        (return-from nvdec-h264-job nil))
      (let ((hn (nvdec-h264-compose-ps pic)))
        (declare (type u32 hn))
        (when (= hn 0)
          (setf (aref *h1x-last-hdr-n* ch) 0)
          (nvdec-put-status st nil mbs)
          (return-from nvdec-h264-job nil))
        (multiple-value-bind (total prefix) (nvdec-h264-stage ch (ldb (byte 32 0) mh) hn bits len)
          (declare (type u32 total prefix))
          (when (= total 0)
            (setf (aref *h1x-last-hdr-n* ch) 0)
            (nvdec-put-status st nil mbs)
            (return-from nvdec-h264-job nil))
          (let ((r (host-media-decode (ldb (byte 32 0) mh) total)))
            (declare (type s32 r))
            (when (< r 0)
              (setf (aref *h1x-last-hdr-n* ch) 0)
              (nvdec-put-status st nil mbs)
              (return-from nvdec-h264-job nil))
            (when (> prefix 0)
              (let ((hbase (* ch 512)))
                (declare (type u32 hbase))
                (dotimes (i hn) (setf (aref *h1x-last-hdr* (+ hbase i)) (aref *nvdec-hdr-buf* i)))
                (setf (aref *h1x-last-hdr-n* ch) hn)))
            (let* ((lo (wr32 (+ pic #xB0)))
                   (hi (wr32 (+ pic #xB4)))
                   (field-2nd (and (/= (logand (ash lo -5) 1) 0) (/= (logand (ash lo -7) 1) 0)
                                   (> (host-media-width (ldb (byte 32 0) mh)) 0)))
                   (idx (logand (ash hi -2) #x7F))
                   (sfmt (wr32 (+ pic #x6C))))
              (declare (type u32 lo hi idx sfmt))
              (when (or (and (= r 0) (not field-2nd)) (>= idx 17) (/= (logand sfmt 3) 0))
                (setf (aref *h1x-last-hdr-n* ch) 0)
                (nvdec-put-status st nil mbs)
                (return-from nvdec-h264-job nil))
              (let* ((luma-iova (ash (+ (the u64 (aref *h1x-regs* (+ base #x10C idx))) (wr32 (+ pic #x9C))) 8))
                     (chroma-iova (ash (+ (the u64 (aref *h1x-regs* (+ base #x11D idx))) (wr32 (+ pic #xA8))) 8))
                     (ok (nvdec-write-pic (ldb (byte 32 0) mh) luma-iova chroma-iova
                                          (wr32 (+ pic #x8C)) (wr32 (+ pic #x90))
                                          (+ (logand (ash sfmt -2) 7) 1) (* mw 16) (* mh-mbs 16) ch)))
                (nvdec-put-status st ok mbs))))))))
  nil)

;;; ---- VP8 job (ported from ScarletNX nvdec.c) --------------------------------------------------------

(defun nvdec-vp8-header (key version first-part w h out)
  (declare (type u32 version first-part w h) (type (simple-array u8 (512)) out))
  (let ((tag (logior (if key 0 1) (ash version 1) (ash 1 4) (ash first-part 5))))
    (declare (type u32 tag))
    (setf (aref out 0) (logand tag #xFF)
          (aref out 1) (logand (ash tag -8) #xFF)
          (aref out 2) (logand (ash tag -16) #xFF))
    (if (not key)
        3
        (progn
          (setf (aref out 3) #x9D (aref out 4) #x01 (aref out 5) #x2A
                (aref out 6) (logand w #xFF) (aref out 7) (logand (ash w -8) #xFF)
                (aref out 8) (logand h #xFF) (aref out 9) (logand (ash h -8) #xFF))
          10))))

(defun nvdec-vp8-job (ch base st)
  (declare (type u32 ch base) (type u64 st))
  (let* ((pic (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #xC0))
         (w (if (/= pic 0) (wr16 (+ pic #x38)) 0))
         (h (if (/= pic 0) (wr16 (+ pic #x3A)) 0))
         (mbs (if (and (> w 0) (> h 0)) (* (ash (+ w 15) -4) (ash (+ h 15) -4)) 1))
         (mh (nvdec-ensure-decoder ch 5 lib::media-vp8)))
    (declare (type u64 pic) (type u32 w h mbs) (type s32 mh))
    (when (< mh 0)
      (nvdec-put-status st t mbs)
      (return-from nvdec-vp8-job nil))
    (when (= pic 0)
      (nvdec-put-status st nil 0)
      (return-from nvdec-vp8-job nil))
    (let* ((len (wr32 (+ pic #x48)))
           (key (/= (wr8 (+ pic #x3C)) 0))
           (version (wr8 (+ pic #x3D)))
           (first-part (wr32 (+ pic #x40)))
           (bits (if (and (> len 0) (<= len #x1000000) (> w 0) (> h 0) (<= w 4096) (<= h 4096)
                          (<= version 7) (<= first-part len) (<= first-part #x7FFFF))
                     (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x102))) 8) len)
                     0)))
      (declare (type u32 len version first-part) (type u64 bits))
      (when (= bits 0)
        (nvdec-put-status st nil mbs)
        (return-from nvdec-vp8-job nil))
      (let ((hn (nvdec-vp8-header key version first-part w h *nvdec-hdr-buf*))
            (mhu (ldb (byte 32 0) mh)))
        (declare (type u32 hn mhu))
        (dotimes (i hn) (host-media-put mhu i (aref *nvdec-hdr-buf* i)))
        (nvdec-stage-wmem mhu hn bits len)
        (let ((r (host-media-decode mhu (+ hn len))))
          (declare (type s32 r))
          (when (<= r 0)
            (nvdec-put-status st nil mbs)
            (return-from nvdec-vp8-job nil))
          (let* ((sfmt (wr8 (+ pic #x3E)))
                 (sy (wr32 (+ pic #x4C)))
                 (sc (wr32 (+ pic #x50)))
                 (min-y (ash (+ w 15) -4))
                 (min-c (ash (+ (* (ash (+ w 1) -1) 2) 15) -4)))
            (declare (type u32 sfmt sy sc min-y min-c))
            (when (or (/= (logand sfmt 3) 0) (< sy min-y) (< sc min-c)
                      (> sy #xFFFFFFF) (> sc #xFFFFFFF))
              (nvdec-put-status st nil mbs)
              (return-from nvdec-vp8-job nil))
            (let* ((luma-iova (ash (+ (the u64 (aref *h1x-regs* (+ base #x10C 3))) (wr32 (+ pic #x5C))) 8))
                   (chroma-iova (ash (+ (the u64 (aref *h1x-regs* (+ base #x11D 3))) (wr32 (+ pic #x68))) 8))
                   (ok (nvdec-write-pic mhu luma-iova chroma-iova (* sy 16) (* sc 16)
                                        (+ (logand (ash sfmt -2) 7) 1) w h ch)))
              (nvdec-put-status st ok mbs)))))))
  nil)

;;; ---- VP9 frame rebuilder and job (ported from ScarletNX vp9_rebuild.cpp & nvdec.c) ------------------

(defun vp9-calc-min-tile-cols (w)
  (declare (type u32 w))
  (let ((sb (ash (+ w 63) -6)) (m 0))
    (declare (type u32 sb m))
    (loop while (< (ash 64 m) sb) do (setq m (+ m 1)))
    m))

(defun vp9-calc-max-tile-cols (w)
  (declare (type u32 w))
  (let ((sb (ash (+ w 63) -6)) (m 1))
    (declare (type u32 sb m))
    (loop while (>= (ash sb (- m)) 4) do (setq m (+ m 1)))
    (- m 1)))

(defun vp9-bs-flush (pos bbuf bpos)
  (declare (type u32 pos bbuf bpos))
  (if (= bpos 0)
      (values pos 0 0)
      (progn
        (setf (aref *vp9-out* pos) (logand bbuf #xFF))
        (values (+ pos 1) 0 0))))

(defun vp9-bs-write-bits (pos bbuf bpos v bits)
  (declare (type u32 pos bbuf bpos v bits))
  (let ((vpos 0) (rem bits))
    (declare (type u32 vpos rem))
    (loop while (> rem 0) do
      (when (= bpos 8) (multiple-value-setq (pos bbuf bpos) (vp9-bs-flush pos bbuf bpos)))
      (let* ((free (- 8 bpos))
             (copy (min rem free))
             (mask (- (ash 1 copy) 1))
             (ss (- (- bits vpos) copy))
             (ds (- free copy)))
        (declare (type u32 free copy mask ss ds))
        (setq bbuf (logior bbuf (ash (logand (ash v (- ss)) mask) ds))
              vpos (+ vpos copy)
              bpos (+ bpos copy)
              rem (- rem copy))))
    (values pos bbuf bpos)))

(defun vp9-bs-write-s (pos bbuf bpos v bits)
  (declare (type u32 pos bbuf bpos bits) (type (signed-byte 32) v))
  (let ((sign (if (< v 0) 1 0))
        (av (if (< v 0) (ldb (byte 32 0) (- v)) (ldb (byte 32 0) v))))
    (declare (type u32 sign av))
    (vp9-bs-write-bits pos bbuf bpos (logior (ash av 1) sign) (+ bits 1))))

(defun vp9-bs-write-dq (pos bbuf bpos v)
  (declare (type u32 pos bbuf bpos) (type (signed-byte 32) v))
  (if (= v 0)
      (vp9-bs-write-bits pos bbuf bpos 0 1)
      (progn
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 1 1))
        (vp9-bs-write-s pos bbuf bpos v 4))))

(defun vp9-rc-bit (low rng cnt rstart rend bit prob)
  (declare (type u32 low rng rstart rend prob) (type (signed-byte 32) cnt))
  (let* ((lr rng)
         (split (+ 1 (ash (* (- lr 1) prob) -8)))
         (r2 (if (/= bit 0) (- lr split) split))
         (l2 (if (/= bit 0) (+ low split) low))
         (sh 0))
    (declare (type u32 lr split r2 l2 sh))
    (when (> r2 0)
      (loop while (< (ash r2 sh) 128) do (setq sh (+ sh 1))))
    (setq r2 (ash r2 sh)
          cnt (+ cnt (the (signed-byte 32) sh)))
    (when (>= cnt 0)
      (let ((off (- (the (signed-byte 32) sh) cnt)))
        (declare (type (signed-byte 32) off))
        (when (logbitp (- 32 off) l2)
          (let ((at rend))
            (declare (type u32 at))
            (loop while (and (> at rstart) (= (aref *vp9-comp* (- at 1)) #xFF)) do
              (setq at (- at 1))
              (setf (aref *vp9-comp* at) 0))
            (if (> at rstart)
                (setf (aref *vp9-comp* (- at 1)) (+ (aref *vp9-comp* (- at 1)) 1))
                (when (> rstart 0)
                  (setq rstart (- rstart 1))
                  (setf (aref *vp9-comp* rstart) 1)))))
        (setf (aref *vp9-comp* rend) (logand (ash l2 (- (- 24 off))) #xFF))
        (setq rend (+ rend 1)
              l2 (logand (ash l2 off) #xFFFFFF)
              sh (ldb (byte 32 0) cnt)
              cnt (- cnt 8))))
    (setq l2 (logand (ash l2 sh) #xFFFFFFFF))
    (values l2 r2 cnt rstart rend)))

(defun vp9-rc-bits (low rng cnt rstart rend val size)
  (declare (type u32 low rng rstart rend val size) (type (signed-byte 32) cnt))
  (let ((i size))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (multiple-value-setq (low rng cnt rstart rend)
        (vp9-rc-bit low rng cnt rstart rend (logand (ash val (- i)) 1) 128))))
  (values low rng cnt rstart rend))

(defun vp9-remap-prob (new-p old-p)
  (declare (type u32 new-p old-p))
  (let* ((np (- new-p 1))
         (op (- old-p 1))
         (inv (> (* op 2) #xFF))
         (a (if inv (- #xFE np) np))
         (b (if inv (- #xFE op) op))
         (rec (cond ((> a (* b 2)) a)
                    ((>= a b) (* (- a b) 2))
                    (t (- (* (- b a) 2) 1))))
         (i (if (> rec 1) (- rec 1) 0))
         (q (floor (+ i 7) 13)))
    (declare (type u32 np op a b rec i q))
    (if (= (mod (+ i 7) 13) 0) (- q 1) (+ i 20 (- q)))))

(defun vp9-rc-prob-update (low rng cnt rstart rend new-p old-p)
  (declare (type u32 low rng rstart rend new-p old-p) (type (signed-byte 32) cnt))
  (if (= new-p old-p)
      (vp9-rc-bit low rng cnt rstart rend 0 252)
      (let ((d (vp9-remap-prob new-p old-p)))
        (declare (type u32 d))
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 252))
        (cond ((< d 16)
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 0 128))
               (vp9-rc-bits low rng cnt rstart rend d 4))
              ((< d 32)
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 0 128))
               (vp9-rc-bits low rng cnt rstart rend (- d 16) 4))
              ((< d 64)
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 0 128))
               (vp9-rc-bits low rng cnt rstart rend (- d 32) 5))
              (t
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 128))
               (let* ((v2 (- d 64))
                      (delta (- (the (signed-byte 32) v2) 65)))
                 (declare (type u32 v2) (type (signed-byte 32) delta))
                 (if (< delta 0)
                     (vp9-rc-bits low rng cnt rstart rend v2 7)
                     (progn
                       (multiple-value-setq (low rng cnt rstart rend)
                         (vp9-rc-bits low rng cnt rstart rend (+ (ldb (byte 32 0) (ash delta -1)) 65) 7))
                       (vp9-rc-bits low rng cnt rstart rend (logand delta 1) 1)))))))))

(defun vp9-rc-prob-range (low rng cnt rstart rend off len aligned4)
  (declare (type u32 low rng rstart rend off len) (type (signed-byte 32) cnt))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i len) do
      (when (or (not aligned4) (/= (logand i 3) 3))
        (multiple-value-setq (low rng cnt rstart rend)
          (vp9-rc-prob-update low rng cnt rstart rend
                              (aref *vp9-new-probs* (+ off i)) (aref *vp9-old-probs* (+ off i)))))
      (setq i (+ i 1))))
  (values low rng cnt rstart rend))

(defun vp9-rc-mv-update (low rng cnt rstart rend new-p old-p)
  (declare (type u32 low rng rstart rend new-p old-p) (type (signed-byte 32) cnt))
  (if (= new-p old-p)
      (vp9-rc-bit low rng cnt rstart rend 0 252)
      (progn
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 1 252))
        (vp9-rc-bits low rng cnt rstart rend (ash new-p -1) 7))))

(defun vp9-rc-mv-range (low rng cnt rstart rend off len)
  (declare (type u32 low rng rstart rend off len) (type (signed-byte 32) cnt))
  (dotimes (i len)
    (multiple-value-setq (low rng cnt rstart rend)
      (vp9-rc-mv-update low rng cnt rstart rend
                        (aref *vp9-new-probs* (+ off i)) (aref *vp9-old-probs* (+ off i)))))
  (values low rng cnt rstart rend))

(defun vp9-unpack-probs (probs)
  "unpack NVDEC 0xEA0 entropy table at PROBS into *VP9-NEW-PROBS* matching Vp9EntropyProbs layout (1972 B)"
  (declare (type u64 probs))
  ;; y_mode_prob [0..35]: 4 contexts x 9 modes
  (dotimes (i 4)
    (dotimes (j 9)
      (setf (aref *vp9-new-probs* (+ (* 9 i) j))
            (wr8 (if (< j 8) (+ probs #x480 (* i 8) j) (+ probs #x47C i))))))
  ;; partition_prob [36..99] (64)
  (dotimes (i 64) (setf (aref *vp9-new-probs* (+ 36 i)) (wr8 (+ probs #x4E0 i))))
  ;; coef_probs [100..1827] (1728: skip every 4th of 2304 at +0x5A0)
  (let ((dst 100) (src 0))
    (declare (type u32 dst src))
    (loop while (< src 2304) do
      (setf (aref *vp9-new-probs* dst) (wr8 (+ probs #x5A0 src))
            (aref *vp9-new-probs* (+ dst 1)) (wr8 (+ probs #x5A0 src 1))
            (aref *vp9-new-probs* (+ dst 2)) (wr8 (+ probs #x5A0 src 2)))
      (setq dst (+ dst 3) src (+ src 4))))
  ;; switchable_interp [1828..1835] (8)
  (dotimes (i 8) (setf (aref *vp9-new-probs* (+ 1828 i)) (wr8 (+ probs #x52A i))))
  ;; inter_mode [1836..1863] (28)
  (dotimes (i 28) (setf (aref *vp9-new-probs* (+ 1836 i)) (wr8 (+ probs #x400 i))))
  ;; intra_inter [1864..1867] (4)
  (dotimes (i 4) (setf (aref *vp9-new-probs* (+ 1864 i)) (wr8 (+ probs #x41C i))))
  ;; comp_inter [1868..1872] (5)
  (dotimes (i 5) (setf (aref *vp9-new-probs* (+ 1868 i)) (wr8 (+ probs #x532 i))))
  ;; single_ref [1873..1882] (10)
  (dotimes (i 10) (setf (aref *vp9-new-probs* (+ 1873 i)) (wr8 (+ probs #x580 i))))
  ;; comp_ref [1883..1887] (5)
  (dotimes (i 5) (setf (aref *vp9-new-probs* (+ 1883 i)) (wr8 (+ probs #x58A i))))
  ;; tx_32x32 [1888..1893] (6), tx_16x16 [1894..1897] (4), tx_8x8 [1898..1899] (2)
  (dotimes (i 6) (setf (aref *vp9-new-probs* (+ 1888 i)) (wr8 (+ probs #x476 i))))
  (dotimes (i 4) (setf (aref *vp9-new-probs* (+ 1894 i)) (wr8 (+ probs #x472 i))))
  (dotimes (i 2) (setf (aref *vp9-new-probs* (+ 1898 i)) (wr8 (+ probs #x470 i))))
  ;; skip_probs [1900..1902] (3), joints [1903..1905] (3), sign [1906..1907] (2)
  (dotimes (i 3) (setf (aref *vp9-new-probs* (+ 1900 i)) (wr8 (+ probs #x537 i))))
  (dotimes (i 3) (setf (aref *vp9-new-probs* (+ 1903 i)) (wr8 (+ probs #x53B i))))
  (dotimes (i 2) (setf (aref *vp9-new-probs* (+ 1906 i)) (wr8 (+ probs #x53E i))))
  ;; classes [1908..1927] (20), class_0 [1928..1929] (2), prob_bits [1930..1949] (20)
  (dotimes (i 20) (setf (aref *vp9-new-probs* (+ 1908 i)) (wr8 (+ probs #x54C i))))
  (dotimes (i 2) (setf (aref *vp9-new-probs* (+ 1928 i)) (wr8 (+ probs #x540 i))))
  (dotimes (i 20) (setf (aref *vp9-new-probs* (+ 1930 i)) (wr8 (+ probs #x56C i))))
  ;; class_0_fr [1950..1961] (12), fr [1962..1967] (6), class_0_hp [1968..1969] (2), hp [1970..1971] (2)
  (dotimes (i 12) (setf (aref *vp9-new-probs* (+ 1950 i)) (wr8 (+ probs #x560 i))))
  (dotimes (i 6) (setf (aref *vp9-new-probs* (+ 1962 i)) (wr8 (+ probs #x542 i))))
  (dotimes (i 2) (setf (aref *vp9-new-probs* (+ 1968 i)) (wr8 (+ probs #x548 i))))
  (dotimes (i 2) (setf (aref *vp9-new-probs* (+ 1970 i)) (wr8 (+ probs #x54A i))))
  nil)

(defun vp9-write-seg (ch pic probs pos bbuf bpos)
  (declare (type u32 ch pos bbuf bpos) (type u64 pic probs))
  (let ((enabled (/= (wr8 (+ pic #x80)) 0)))
    (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if enabled 1 0) 1))
    (when (not enabled) (return-from vp9-write-seg (values pos bbuf bpos)))
    (let ((umap (/= (wr8 (+ pic #x81)) 0)))
      (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if umap 1 0) 1))
      (when umap
        (dotimes (i 7)
          (let ((p (wr8 (+ probs #x387 i))))
            (declare (type u8 p))
            (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if (/= p 255) 1 0) 1))
            (when (/= p 255) (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos p 8)))))
        (let ((tupd (/= (wr8 (+ pic #x82)) 0)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if tupd 1 0) 1))
          (when tupd
            (dotimes (i 3)
              (let ((p (wr8 (+ probs #x38E i))))
                (declare (type u8 p))
                (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if (/= p 255) 1 0) 1))
                (when (/= p 255) (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos p 8)))))))))
    (let ((sbase (* ch 100))
          (same t))
      (declare (type u32 sbase))
      (dotimes (i 100)
        (when (/= (aref *vp9-last-seg* (+ sbase i)) (wr8 (+ pic #x80 i)))
          (setq same nil)
          (return)))
      (when same
        (return-from vp9-write-seg (vp9-bs-write-bits pos bbuf bpos 0 1)))
      (dotimes (i 100) (setf (aref *vp9-last-seg* (+ sbase i)) (wr8 (+ pic #x80 i))))
      (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 1 1))
      (multiple-value-setq (pos bbuf bpos)
        (vp9-bs-write-bits pos bbuf bpos (if (/= (wr8 (+ pic #x83)) 0) 1 0) 1))
      (dotimes (i 8)
        (let ((qe (if (/= (wr8 (+ pic #x84 (* i 4))) 0) 1 0))
              (le (if (/= (wr8 (+ pic #x84 (* i 4) 1)) 0) 1 0))
              (re (if (/= (wr8 (+ pic #x84 (* i 4) 2)) 0) 1 0))
              (se (if (/= (wr8 (+ pic #x84 (* i 4) 3)) 0) 1 0)))
          (declare (type u32 qe le re se))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos qe 1))
          (when (= qe 1)
            (multiple-value-setq (pos bbuf bpos)
              (vp9-bs-write-s pos bbuf bpos (sext 16 (wr16 (+ pic #xA4 (* i 8)))) 8)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos le 1))
          (when (= le 1)
            (multiple-value-setq (pos bbuf bpos)
              (vp9-bs-write-s pos bbuf bpos (sext 16 (wr16 (+ pic #xA4 (* i 8) 2))) 6)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos re 1))
          (when (= re 1)
            (multiple-value-setq (pos bbuf bpos)
              (vp9-bs-write-bits pos bbuf bpos (logand (wr16 (+ pic #xA4 (* i 8) 4)) 3) 2)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos se 1))))
      (values pos bbuf bpos))))

(defun vp9-compose-comp-hdr (intra-only lossless tx-mode interp ref-mode hp-mv sb0 sb1 sb2 sb3)
  "range-encode VP9 compressed header into *VP9-COMP* -> (values rstart rend)"
  (declare (type u32 tx-mode interp ref-mode sb0 sb1 sb2 sb3) (ignorable sb0))
  (let ((low 0) (rng #xFF) (cnt -24) (rstart 512) (rend 512))
    (declare (type u32 low rng rstart rend) (type (signed-byte 32) cnt))
    ;; VpxRangeEncoder constructor writes 0 at half_probability
    (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 0 128))
    (when (not lossless)
      (if (>= tx-mode 3)
          (progn
            (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bits low rng cnt rstart rend 3 2))
            (multiple-value-setq (low rng cnt rstart rend)
              (vp9-rc-bit low rng cnt rstart rend (if (= tx-mode 4) 1 0) 128)))
          (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bits low rng cnt rstart rend tx-mode 2))))
    (when (= tx-mode 4)
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1898 2 nil))
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1894 4 nil))
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1888 6 nil)))
    ;; WriteCoefProbabilityUpdate
    (dotimes (blk 4)
      (let ((bbase (+ 100 (* blk 432)))
            (upd nil))
        (declare (type u32 bbase))
        (dotimes (k 432)
          (when (/= (aref *vp9-new-probs* (+ bbase k)) (aref *vp9-old-probs* (+ bbase k)))
            (setq upd t) (return)))
        (multiple-value-setq (low rng cnt rstart rend)
          (vp9-rc-bit low rng cnt rstart rend (if upd 1 0) 128))
        (when upd
          (let ((idx bbase))
            (declare (type u32 idx))
            (dotimes (i 2)
              (dotimes (j 2)
                (dotimes (k 6)
                  (dotimes (l 6)
                    (when (or (/= k 0) (< l 3))
                      (dotimes (c 3)
                        (multiple-value-setq (low rng cnt rstart rend)
                          (vp9-rc-prob-update low rng cnt rstart rend
                                              (aref *vp9-new-probs* (+ idx c))
                                              (aref *vp9-old-probs* (+ idx c))))))
                    (setq idx (+ idx 3))))))))
        (when (= blk tx-mode) (return))))
    ;; skip_probs [1900..1902]
    (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1900 3 nil))
    (when (not intra-only)
      ;; inter_mode [1836..1863] aligned4
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1836 28 t))
      (when (= interp 4)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1828 8 nil)))
      ;; intra_inter [1864..1867]
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1864 4 nil))
      (when (or (/= (logand sb1 1) (logand sb2 1)) (/= (logand sb1 1) (logand sb3 1)))
        (if (>= ref-mode 1)
            (progn
              (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bits low rng cnt rstart rend 1 1))
              (multiple-value-setq (low rng cnt rstart rend)
                (vp9-rc-bit low rng cnt rstart rend (if (= ref-mode 2) 1 0) 128)))
            (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bits low rng cnt rstart rend 0 1))))
      (when (= ref-mode 2)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1868 5 nil)))
      (when (/= ref-mode 1)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1873 10 nil)))
      (when (/= ref-mode 0)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 1883 5 nil)))
      ;; y_mode [0..35], partition [36..99] aligned4, joints [1903..1905]
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 0 36 nil))
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-prob-range low rng cnt rstart rend 36 64 t))
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend 1903 3))
      ;; sign [1906..1907], classes [1908..1927], class_0 [1928..1929], prob_bits [1930..1949]
      (dotimes (i 2)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1906 i) 1))
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1908 (* i 10)) 10))
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1928 i) 1))
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1930 (* i 10)) 10)))
      ;; class_0_fr [1950..1961], fr [1962..1967]
      (dotimes (i 2)
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1950 (* i 6)) 6))
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend (+ 1962 (* i 3)) 3)))
      (when hp-mv
        (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-mv-range low rng cnt rstart rend 1968 4))))
    (dotimes (i 32)
      (multiple-value-setq (low rng cnt rstart rend) (vp9-rc-bit low rng cnt rstart rend 0 128)))
    (values rstart rend)))

(defun nvdec-vp9-rebuild (ch base pic probs)
  "rebuild VP9 frame header + SNXV metadata into *VP9-OUT* -> total header bytes or 0 on invalid"
  (declare (type u32 ch base) (type u64 pic probs))
  (let* ((w (wr16 (+ pic #x60)))
         (h (wr16 (+ pic #x62)))
         (pitch-y (wr16 (+ pic #x64)))
         (pitch-c (wr16 (+ pic #x66)))
         (flags (wr32 (+ pic #x68)))
         (tx-mode (wr8 (+ pic #x77)))
         (ltcols (wr8 (+ pic #x7E)))
         (ltrows (wr8 (+ pic #x7F))))
    (declare (type u32 w h pitch-y pitch-c flags tx-mode ltcols ltrows))
    (when (or (= w 0) (> w 4096) (= h 0) (> h 4096) (< pitch-y w) (< pitch-c w)
              (< ltcols (vp9-calc-min-tile-cols w)) (> ltcols (vp9-calc-max-tile-cols w))
              (> ltrows 2) (> tx-mode 4))
      (return-from nvdec-vp9-rebuild 0))
    ;; Emit SNXV header at 0..0xEA7
    (let* ((key (/= (logand flags 1) 0))
           (err-res (/= (logand flags 8) 0))
           (last-shown (/= (logand flags 16) 0))
           (intra-only (if key t (/= (logand flags 32) 0)))
           (show-frame (or key (not intra-only)))
           (last-inv (if last-shown 0 1)))
      (setf (aref *vp9-out* 0) #x56 (aref *vp9-out* 1) #x58 (aref *vp9-out* 2) #x4E (aref *vp9-out* 3) #x53
            (aref *vp9-out* 4) (logand last-inv #xFF) (aref *vp9-out* 5) 0 (aref *vp9-out* 6) 0 (aref *vp9-out* 7) 0)
      (dotimes (i #xEA0) (setf (aref *vp9-out* (+ 8 i)) (wr8 (+ probs i))))
      (vp9-unpack-probs probs)
      (dotimes (i 1972) (setf (aref *vp9-old-probs* i) (aref *vp9-default-probs* i)))
      (let ((pos #xEA8) (bbuf 0) (bpos 0)
            (cur0 (ash (the u64 (aref *h1x-regs* (+ base #x10C 0))) 8))
            (cur1 (ash (the u64 (aref *h1x-regs* (+ base #x10C 1))) 8))
            (cur2 (ash (the u64 (aref *h1x-regs* (+ base #x10C 2))) 8))
            (cur3 (ash (the u64 (aref *h1x-regs* (+ base #x10C 3))) 8))
            (rbase (* ch 8))
            (lfbase (* ch 4))
            (lmbase (* ch 2))
            (sbase (* ch 100)))
        (declare (type u32 pos bbuf bpos rbase lfbase lmbase sbase) (type u64 cur0 cur1 cur2 cur3))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 2 2))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 2))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 1))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if key 0 1) 1))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if show-frame 1 0) 1))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if err-res 1 0) 1))
        (cond (key
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos #x498342 24))
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 3))
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 1))
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- w 1) 16))
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- h 1) 16))
               (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 1))
               (let ((fn (+ (aref *vp9-frame-no* ch) 1)))
                 (declare (type u64 fn))
                 (setf (aref *vp9-frame-no* ch) fn)
                 (dotimes (sl 8)
                   (setf (aref *vp9-ref-surf* (+ rbase sl)) cur3
                         (aref *vp9-ref-age* (+ rbase sl)) fn)))
               (setf (aref *vp9-lf-ref* lfbase) 1 (aref *vp9-lf-ref* (+ lfbase 1)) 0
                     (aref *vp9-lf-ref* (+ lfbase 2)) -1 (aref *vp9-lf-ref* (+ lfbase 3)) -1
                     (aref *vp9-lf-mode* lmbase) 0 (aref *vp9-lf-mode* (+ lmbase 1)) 0)
               (dotimes (i 100) (setf (aref *vp9-last-seg* (+ sbase i)) 0)))
              (t
               (when (not show-frame)
                 (multiple-value-setq (pos bbuf bpos)
                   (vp9-bs-write-bits pos bbuf bpos (if intra-only 1 0) 1)))
               (when (or err-res intra-only)
                 (setf (aref *vp9-lf-ref* lfbase) 1 (aref *vp9-lf-ref* (+ lfbase 1)) 0
                       (aref *vp9-lf-ref* (+ lfbase 2)) -1 (aref *vp9-lf-ref* (+ lfbase 3)) -1
                       (aref *vp9-lf-mode* lmbase) 0 (aref *vp9-lf-mode* (+ lmbase 1)) 0)
                 (dotimes (i 100) (setf (aref *vp9-last-seg* (+ sbase i)) 0)))
               (when (not err-res)
                 (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 2)))
               (let ((ri0 0) (ri1 0) (ri2 0) (used 0) (rslot 0) (oldest #xFFFFFFFFFFFFFFFF) (new-out 0))
                 (declare (type u32 ri0 ri1 ri2 used rslot) (type u64 oldest new-out))
                 (dotimes (ref 3)
                   (let ((target (case ref (0 cur0) (1 cur1) (t cur2)))
                         (newest 0) (pick 0))
                     (declare (type u64 target newest) (type u32 pick))
                     (dotimes (sl 8)
                       (when (and (= (aref *vp9-ref-surf* (+ rbase sl)) target)
                                  (>= (aref *vp9-ref-age* (+ rbase sl)) newest))
                         (setq pick sl newest (aref *vp9-ref-age* (+ rbase sl)))))
                     (setq used (logior used (ash 1 pick)))
                     (case ref (0 (setq ri0 pick)) (1 (setq ri1 pick)) (t (setq ri2 pick)))))
                 (dotimes (sl 8)
                   (when (and (= (logand used (ash 1 sl)) 0) (< (aref *vp9-ref-age* (+ rbase sl)) oldest))
                     (setq rslot sl oldest (aref *vp9-ref-age* (+ rbase sl)))))
                 (dotimes (sl 8)
                   (when (and (= (aref *vp9-ref-surf* (+ rbase sl)) cur3)
                              (>= (aref *vp9-ref-age* (+ rbase sl)) new-out))
                     (setq rslot sl new-out (aref *vp9-ref-age* (+ rbase sl)))))
                 (let ((rflags (ash 1 rslot)))
                   (declare (type u32 rflags))
                   (if intra-only
                       (progn
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos #x498342 24))
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos rflags 8))
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- w 1) 16))
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- h 1) 16))
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 1)))
                       (progn
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos rflags 8))
                         (dotimes (k 3)
                           (let ((idx (case k (0 ri0) (1 ri1) (t ri2)))
                                 (sb (logand (wr8 (+ pic #x6C k 1)) 1)))
                             (declare (type u32 idx sb))
                             (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos idx 3))
                             (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos sb 1))))
                         (let ((found nil))
                           (dotimes (k 3)
                             (when found (return))
                             (let ((rw (wr16 (+ pic #x48 (* k 8))))
                                   (rh (wr16 (+ pic #x48 (* k 8) 2))))
                               (declare (type u32 rw rh))
                               (setq found (and (= rw w) (= rh h)))
                               (multiple-value-setq (pos bbuf bpos)
                                 (vp9-bs-write-bits pos bbuf bpos (if found 1 0) 1))))
                           (when (not found)
                             (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- w 1) 16))
                             (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (- h 1) 16))))
                         (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 1))
                         (multiple-value-setq (pos bbuf bpos)
                           (vp9-bs-write-bits pos bbuf bpos (if (/= (wr8 (+ pic #x78)) 0) 1 0) 1))
                         (let ((iflt (wr8 (+ pic #x79))))
                           (declare (type u32 iflt))
                           (multiple-value-setq (pos bbuf bpos)
                             (vp9-bs-write-bits pos bbuf bpos (if (= iflt 4) 1 0) 1))
                           (when (/= iflt 4)
                             (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos iflt 2)))))))
                 (let ((fn (+ (aref *vp9-frame-no* ch) 1)))
                   (declare (type u64 fn))
                   (setf (aref *vp9-frame-no* ch) fn
                         (aref *vp9-ref-surf* (+ rbase rslot)) cur3
                         (aref *vp9-ref-age* (+ rbase rslot)) fn)))))
        (when (not err-res)
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 1 1))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 1 1)))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos 0 2))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (logand (wr8 (+ pic #x70)) #x3F) 6))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (logand (wr8 (+ pic #x71)) 7) 3))
        (let ((mr-en (/= (wr8 (+ pic #xE4)) 0)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if mr-en 1 0) 1))
          (when mr-en
            (let ((upd nil))
              (dotimes (i 4)
                (when (/= (aref *vp9-lf-ref* (+ lfbase i)) (sext 8 (wr8 (+ pic #xE5 i)))) (setq upd t)))
              (dotimes (i 2)
                (when (/= (aref *vp9-lf-mode* (+ lmbase i)) (sext 8 (wr8 (+ pic #xE9 i)))) (setq upd t)))
              (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if upd 1 0) 1))
              (when upd
                (dotimes (i 4)
                  (let* ((nv (sext 8 (wr8 (+ pic #xE5 i))))
                         (df (/= (aref *vp9-lf-ref* (+ lfbase i)) nv)))
                    (declare (type (signed-byte 32) nv))
                    (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if df 1 0) 1))
                    (when df (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-s pos bbuf bpos nv 6)))
                    (setf (aref *vp9-lf-ref* (+ lfbase i)) nv)))
                (dotimes (i 2)
                  (let* ((nv (sext 8 (wr8 (+ pic #xE9 i))))
                         (df (/= (aref *vp9-lf-mode* (+ lmbase i)) nv)))
                    (declare (type (signed-byte 32) nv))
                    (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if df 1 0) 1))
                    (when df (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-s pos bbuf bpos nv 6)))
                    (setf (aref *vp9-lf-mode* (+ lmbase i)) nv)))))))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (wr8 (+ pic #x72)) 8))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-dq pos bbuf bpos (sext 8 (wr8 (+ pic #x73)))))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-dq pos bbuf bpos (sext 8 (wr8 (+ pic #x75)))))
        (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-dq pos bbuf bpos (sext 8 (wr8 (+ pic #x74)))))
        (multiple-value-setq (pos bbuf bpos) (vp9-write-seg ch pic probs pos bbuf bpos))
        (let* ((min-tc (vp9-calc-min-tile-cols w))
               (max-tc (vp9-calc-max-tile-cols w))
               (diff (- ltcols min-tc))
               (mask (- (ash 1 diff) 1)))
          (declare (type u32 min-tc max-tc diff mask))
          (if (< ltcols max-tc)
              (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (ash mask 1) (+ diff 1)))
              (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos mask diff)))
          (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if (/= ltrows 0) 1 0) 1))
          (when (/= ltrows 0)
            (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos (if (> ltrows 1) 1 0) 1))))
        (multiple-value-bind (rstart rend)
            (vp9-compose-comp-hdr intra-only (/= (wr8 (+ pic #x76)) 0) tx-mode (wr8 (+ pic #x79))
                                  (wr8 (+ pic #x7A)) (/= (wr8 (+ pic #x78)) 0)
                                  (wr8 (+ pic #x6C)) (wr8 (+ pic #x6D)) (wr8 (+ pic #x6E)) (wr8 (+ pic #x6F)))
          (declare (type u32 rstart rend))
          (let ((clen (- rend rstart)))
            (declare (type u32 clen))
            (multiple-value-setq (pos bbuf bpos) (vp9-bs-write-bits pos bbuf bpos clen 16))
            (multiple-value-setq (pos bbuf bpos) (vp9-bs-flush pos bbuf bpos))
            (dotimes (i clen)
              (setf (aref *vp9-out* (+ pos i)) (aref *vp9-comp* (+ rstart i))))
            (+ pos clen)))))))

(defun nvdec-vp9-job (ch base st)
  (declare (type u32 ch base) (type u64 st))
  (let* ((pic (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #x100))
         (probs (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x170))) 8) #xEA0))
         (w (if (/= pic 0) (wr16 (+ pic #x60)) 0))
         (h (if (/= pic 0) (wr16 (+ pic #x62)) 0))
         (mbs (if (and (> w 0) (> h 0)) (* (ash (+ w 15) -4) (ash (+ h 15) -4)) 1))
         (mh (nvdec-ensure-decoder ch 9 lib::media-vp9)))
    (declare (type u64 pic probs) (type u32 w h mbs) (type s32 mh))
    (when (< mh 0)
      (nvdec-put-status st t mbs)
      (return-from nvdec-vp9-job nil))
    (let* ((len (if (/= pic 0) (wr32 (+ pic #x30)) 0))
           (bits (if (and (/= pic 0) (/= probs 0) (> len 0) (<= len #x1000000))
                     (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x102))) 8) len)
                     0)))
      (declare (type u32 len) (type u64 bits))
      (when (= bits 0)
        (nvdec-put-status st nil mbs)
        (return-from nvdec-vp9-job nil))
      (let ((hn (nvdec-vp9-rebuild ch base pic probs))
            (mhu (ldb (byte 32 0) mh)))
        (declare (type u32 hn mhu))
        (when (= hn 0)
          (nvdec-put-status st nil mbs)
          (return-from nvdec-vp9-job nil))
        (dotimes (i hn) (host-media-put mhu i (aref *vp9-out* i)))
        (nvdec-stage-wmem mhu hn bits len)
        (let ((r (host-media-decode mhu (+ hn len))))
          (declare (type s32 r))
          (when (< r 0)
            (nvdec-put-status st nil mbs)
            (return-from nvdec-vp9-job nil))
          (when (> r 0)
            (let ((layout (wr8 (+ pic #x40))))
              (declare (type u32 layout))
              (when (= (logand layout 3) 0)
                (nvdec-write-pic mhu
                                 (ash (the u64 (aref *h1x-regs* (+ base #x10C 3))) 8)
                                 (ash (the u64 (aref *h1x-regs* (+ base #x11D 3))) 8)
                                 (wr16 (+ pic #x64)) (wr16 (+ pic #x66))
                                 (+ (logand (ash layout -2) 7) 1) w h ch))))
          (nvdec-put-status st t mbs)))))
  nil)

(defun nvdec-h265-job (ch base st)
  "NVDEC H.265 (HEVC, app=7) decode job via host-media-open-config lib::media-h265; UNVERIFIED on live Switch H.265 titles."
  (declare (type u32 ch base) (type u64 st))
  (let* ((pic (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #x300))
         (w (if (/= pic 0) (wr16 (+ pic #x60)) 0))
         (h (if (/= pic 0) (wr16 (+ pic #x62)) 0))
         (mbs (if (and (> w 0) (> h 0)) (* (ash (+ w 15) -4) (ash (+ h 15) -4)) 1))
         (mh (nvdec-ensure-decoder ch 7 lib::media-h265)))
    (declare (type u64 pic) (type u32 w h mbs) (type s32 mh))
    (when (< mh 0)
      (nvdec-put-status st t mbs)
      (return-from nvdec-h265-job nil))
    (let* ((len (if (/= pic 0) (wr32 (+ pic #x34)) 0))
           (bits (if (and (/= pic 0) (> len 0) (<= len #x1000000))
                     (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x102))) 8) len)
                     0)))
      (declare (type u32 len) (type u64 bits))
      (when (= bits 0)
        (nvdec-put-status st nil mbs)
        (return-from nvdec-h265-job nil))
      (let ((mhu (ldb (byte 32 0) mh)))
        (declare (type u32 mhu))
        (dotimes (i len) (host-media-put mhu i (wr8 (+ bits i))))
        (let ((r (host-media-decode mhu len)))
          (declare (type s32 r))
          (when (< r 0)
            (nvdec-put-status st nil mbs)
            (return-from nvdec-h265-job nil))
          (let ((ok nil))
            (when (> r 0)
              (let* ((sfmt (wr32 (+ pic #x6C)))
                     (idx (logand (wr32 (+ pic #x9C)) #x1F))
                     (pitch-y (wr32 (+ pic #x64)))
                     (pitch-c (wr32 (+ pic #x68)))
                     (bh (+ (logand (ash sfmt -2) 7) 1)))
                (declare (type u32 sfmt idx pitch-y pitch-c bh))
                (when (and (< idx 17) (= (logand sfmt 3) 0) (> pitch-y 0) (> pitch-c 0))
                  (setq ok (nvdec-write-pic mhu
                                            (ash (the u64 (aref *h1x-regs* (+ base #x10C idx))) 8)
                                            (ash (the u64 (aref *h1x-regs* (+ base #x11D idx))) 8)
                                            pitch-y pitch-c bh w h ch)))))
            (nvdec-put-status st ok mbs))))))
  nil)

(defun h1x-nvdec-execute (ch)
  "execute an NVDEC job (H.264/VP8/H.265/VP9 decode) and write nvdec_status_s"
  (declare (type u32 ch))
  (let* ((base (* ch +h1x-regs+))
         (app (aref *h1x-regs* (+ base #x80)))
         (st (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x109))) 8) 16)))
    (declare (type u32 base app) (type u64 st))
    (when (and (>= lib:*fmt-verbose* 2) (< app 8) (= (logand *h1x-nvdec-log-mask* (ash 1 app)) 0))
      (setq *h1x-nvdec-log-mask* (logior *h1x-nvdec-log-mask* (ash 1 app)))
      (say 2 "nvdec: execute app=" (udec app) " (3=h264 5=vp8 7=h265-stub 9=vp9)"))
    (when (and (>= lib:*fmt-verbose* 2) (= app 9) (= (logand *h1x-nvdec-log-mask* #x800) 0))
      (setq *h1x-nvdec-log-mask* (logior *h1x-nvdec-log-mask* #x800))
      (say 2 "nvdec: execute app=9 (vp9)"))
    (cond ((= app 3) (nvdec-h264-job ch base st))
          ((= app 5) (nvdec-vp8-job ch base st))
          ((= app 7) (nvdec-h265-job ch base st))
          ((= app 9) (nvdec-vp9-job ch base st))
          (t (let* ((pic (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x101))) 8) #x100))
                    (mbs (if (/= pic 0) (* (wr32 (+ pic #x64)) (wr32 (+ pic #x68))) 1)))
               (declare (type u64 pic) (type u32 mbs))
               (nvdec-put-status st nil (if (= mbs 0) 1 mbs)))))
    (setq *h1x-nvdec-jobs* (+ *h1x-nvdec-jobs* 1)))
  nil)

;;; ---- VIC compositor (ported from ScarletNX vic.c / vic_ref.c) -------------------------------------

(defun vic-yuv-p (fmt)
  (declare (type u32 fmt))
  (or (= fmt 67) (= fmt 68)))

(defun vic-row-bytes (padded need blk)
  (declare (type u32 padded need))
  (if (>= padded need)
      padded
      (if blk need (logand (+ need 255) (lognot 255)))))

(defun vic-plane-map (iova pitch rows blk bh)
  "map VIC surface plane -> (values guest-addr limit)"
  (declare (type u64 iova) (type u32 pitch rows bh))
  (when (or (= iova 0) (= pitch 0) (= rows 0)) (return-from vic-plane-map (values 0 0)))
  (let* ((gob-row (* (ash (+ pitch 63) -6) 64))
         (block-rows (ash 1 (+ 3 bh)))
         (ext (if blk
                  (* gob-row (* (floor (+ rows block-rows -1) block-rows) block-rows))
                  (* (the u64 pitch) rows)))
         (p (h1x-iova-guest iova ext)))
    (declare (type u64 gob-row block-rows ext p))
    (when (and (= p 0) blk)
      (setq ext (* gob-row rows)
            p (h1x-iova-guest iova ext)))
    (if (= p 0) (values 0 0) (values p ext))))

(defun vic-plane-off (x y pitch h bh blk)
  (declare (type u32 x y pitch h bh blk))
  (if (/= blk 0)
      (h1x-bl-offset x y pitch h bh)
      (+ (* (the u64 y) pitch) x)))

(defun vic-plane-rd (p lim x y pitch h bh blk)
  (declare (type u64 p lim) (type u32 x y pitch h bh blk))
  (let ((o (vic-plane-off x y pitch h bh blk)))
    (declare (type u64 o))
    (if (< o lim) (wr8 (+ p o)) 0)))

(defun vic-plane-wr (p lim o pix10)
  (declare (type u64 p lim o) (type u32 pix10))
  (when (< o lim)
    (let ((v (ash pix10 -2)))
      (declare (type u32 v))
      (ww8 (+ p o) (if (> v 255) 255 v))))
  nil)

(defun vic-resolve-slots (cfg base tw th oyuv)
  (declare (type u64 cfg) (type u32 base tw th) (type boolean oyuv))
  (dotimes (s 8)
    (setf (aref *vic-sl-on* s) 0)
    (let* ((sl (+ cfg #x90 (* s #xB0)))
           (sc (wr64 (+ sl #x40)))
           (sizes (wr64 (+ sl #x48)))
           (lr (wr64 (+ sl #x20)))
           (tb (wr64 (+ sl #x28)))
           (dst (wr64 (+ sl #x30)))
           (ca (wr64 (+ sl #x10)))
           (fmt (ldb (byte 7 0) sc))
           (blk (/= (ldb (byte 4 11) sc) 0))
           (bh (ldb (byte 4 15) sc))
           (iw (+ 1 (ldb (byte 14 32) sc)))
           (ih (+ 1 (ldb (byte 14 46) sc)))
           (sx0 (ldb (byte 14 16) lr)) (sx1 (ldb (byte 14 48) lr))
           (sy0 (ldb (byte 14 16) tb)) (sy1 (ldb (byte 14 48) tb))
           (dx0 (ldb (byte 14 0) dst)) (dx1 (ldb (byte 14 16) dst))
           (dy0 (ldb (byte 14 32) dst)) (dy1 (ldb (byte 14 48) dst)))
      (declare (type u64 sl sc sizes lr tb dst ca)
               (type u32 fmt bh iw ih sx0 sx1 sy0 sy1 dx0 dx1 dy0 dy1))
      (when (and (/= (logand (wr64 sl) 1) 0) (vic-yuv-p fmt) (> tw 0) (> th 0))
        (when oyuv
          (setq sx0 (logand sx0 (lognot 1)) sy0 (logand sy0 (lognot 1))
                dx0 (logand dx0 (lognot 1)) dy0 (logand dy0 (lognot 1))))
        (when (and (<= sx0 sx1) (<= sy0 sy1) (<= dx0 dx1) (<= dy0 dy1))
          (let ((w (min (+ (- sx1 sx0) 1) (+ (- dx1 dx0) 1)))
                (h (min (+ (- sy1 sy0) 1) (+ (- dy1 dy0) 1))))
            (declare (type u32 w h))
            (when (and (< sx0 iw) (< sy0 ih) (< dx0 tw) (< dy0 th))
              (setq w (min w (min (- tw dx0) (- iw sx0)))
                    h (min h (min (- th dy0) (- ih sy0))))
              (let ((sbase (+ base #x100 (* s 24)))
                    (iblk (if blk 1 0)))
                (declare (type u32 sbase iblk))
                (multiple-value-bind (iyp iylim)
                    (vic-plane-map (ash (the u64 (aref *h1x-regs* sbase)) 8)
                                   (vic-row-bytes (+ 1 (ldb (byte 14 0) sizes)) iw blk) ih blk bh)
                  (multiple-value-bind (icp iclim)
                      (vic-plane-map (ash (the u64 (aref *h1x-regs* (+ sbase 1))) 8)
                                     (vic-row-bytes (* (+ 1 (ldb (byte 14 32) sizes)) 2)
                                                    (* (ash (+ iw 1) -1) 2) blk)
                                     (ash (+ ih 1) -1) blk bh)
                    (declare (type u64 iyp iylim icp iclim))
                    (when (and (/= iyp 0) (/= icp 0))
                      (let ((m0 (wr64 (+ sl #x60))) (m1 (wr64 (+ sl #x68)))
                            (m2 (wr64 (+ sl #x70))) (m3 (wr64 (+ sl #x78))))
                        (declare (type u64 m0 m1 m2 m3))
                        (setf (aref *vic-sl-on* s) 1
                              (aref *vic-sl-vu* s) (if (= fmt 67) 1 0)
                              (aref *vic-sl-mat-en* s) (ldb (byte 1 63) m1)
                              (aref *vic-sl-mat-sh* s) (ldb (byte 4 60) m0)
                              (aref *vic-sl-sx0* s) sx0 (aref *vic-sl-sy0* s) sy0
                              (aref *vic-sl-dx0* s) dx0 (aref *vic-sl-dy0* s) dy0
                              (aref *vic-sl-w* s) w (aref *vic-sl-h* s) h
                              (aref *vic-sl-clo* s) (ldb (byte 10 0) ca)
                              (aref *vic-sl-chi* s) (ldb (byte 10 10) ca)
                              (aref *vic-sl-alpha* s) (ldb (byte 10 32) ca)
                              (aref *vic-sl-iy-p* s) iyp (aref *vic-sl-iy-lim* s) iylim
                              (aref *vic-sl-iy-pitch* s) (vic-row-bytes (+ 1 (ldb (byte 14 0) sizes)) iw blk)
                              (aref *vic-sl-iy-h* s) ih (aref *vic-sl-iy-bh* s) bh (aref *vic-sl-iy-blk* s) iblk
                              (aref *vic-sl-ic-p* s) icp (aref *vic-sl-ic-lim* s) iclim
                              (aref *vic-sl-ic-pitch* s) (vic-row-bytes (* (+ 1 (ldb (byte 14 32) sizes)) 2)
                                                                        (* (ash (+ iw 1) -1) 2) blk)
                              (aref *vic-sl-ic-h* s) (ash (+ ih 1) -1) (aref *vic-sl-ic-bh* s) bh
                              (aref *vic-sl-ic-blk* s) iblk)
                        (dotimes (row 3)
                          (let ((rbase (+ (* s 12) (* row 4)))
                                (sh (* 20 row)))
                            (declare (type u32 rbase sh))
                            (setf (aref *vic-sl-mat* rbase) (sext 20 (ldb (byte 20 sh) m0))
                                  (aref *vic-sl-mat* (+ rbase 1)) (sext 20 (ldb (byte 20 sh) m1))
                                  (aref *vic-sl-mat* (+ rbase 2)) (sext 20 (ldb (byte 20 sh) m2))
                                  (aref *vic-sl-mat* (+ rbase 3)) (sext 20 (ldb (byte 20 sh) m3))))))))))))))))
  nil)

(defun vic-slot-apply (s x y)
  "evaluate VIC slot S at output (X, Y) -> (values r10 g10 b10 a10)"
  (declare (type u32 s x y))
  (let* ((sx (+ (aref *vic-sl-sx0* s) (- x (aref *vic-sl-dx0* s))))
         (sy (+ (aref *vic-sl-sy0* s) (- y (aref *vic-sl-dy0* s))))
         (pair (logand sx (lognot 1)))
         (vu (aref *vic-sl-vu* s))
         (q0 (ash (vic-plane-rd (aref *vic-sl-iy-p* s) (aref *vic-sl-iy-lim* s) sx sy
                                (aref *vic-sl-iy-pitch* s) (aref *vic-sl-iy-h* s)
                                (aref *vic-sl-iy-bh* s) (aref *vic-sl-iy-blk* s))
                  2))
         (q1 (ash (vic-plane-rd (aref *vic-sl-ic-p* s) (aref *vic-sl-ic-lim* s) (+ pair vu) (ash sy -1)
                                (aref *vic-sl-ic-pitch* s) (aref *vic-sl-ic-h* s)
                                (aref *vic-sl-ic-bh* s) (aref *vic-sl-ic-blk* s))
                  2))
         (q2 (ash (vic-plane-rd (aref *vic-sl-ic-p* s) (aref *vic-sl-ic-lim* s) (+ pair (- 1 vu)) (ash sy -1)
                                (aref *vic-sl-ic-pitch* s) (aref *vic-sl-ic-h* s)
                                (aref *vic-sl-ic-bh* s) (aref *vic-sl-ic-blk* s))
                  2)))
    (declare (type u32 sx sy pair vu q0 q1 q2))
    (if (= (aref *vic-sl-mat-en* s) 0)
        (values q0 q1 q2 (aref *vic-sl-alpha* s))
        (let ((r0 0) (r1 0) (r2 0)
              (msh (aref *vic-sl-mat-sh* s))
              (clo (the (signed-byte 32) (aref *vic-sl-clo* s)))
              (chi (the (signed-byte 32) (aref *vic-sl-chi* s))))
          (declare (type u32 r0 r1 r2 msh) (type (signed-byte 32) clo chi))
          (dotimes (c 3)
            (let* ((mb (+ (* s 12) (* c 4)))
                   (sum (+ (* (the (signed-byte 64) q0) (aref *vic-sl-mat* mb))
                           (* (the (signed-byte 64) q1) (aref *vic-sl-mat* (+ mb 1)))
                           (* (the (signed-byte 64) q2) (aref *vic-sl-mat* (+ mb 2)))))
                   (v (ash (+ (ash sum (- (the (signed-byte 32) msh)))
                              (aref *vic-sl-mat* (+ mb 3)))
                           -8))
                   (cv (if (< v clo) clo (if (> v chi) chi v))))
              (declare (type u32 mb) (type (signed-byte 64) sum v cv))
              (case c
                (0 (setq r0 (ldb (byte 10 0) cv)))
                (1 (setq r1 (ldb (byte 10 0) cv)))
                (t (setq r2 (ldb (byte 10 0) cv))))))
          (values r0 r1 r2 (aref *vic-sl-alpha* s))))))

(defun vic-plane-extent (pitch rows bh blk)
  "full byte extent required for a VIC plane of PITCH bytes x ROWS rows"
  (declare (type u32 pitch rows bh blk))
  (if (/= blk 0)
      (let ((gob-row (* (ash (+ pitch 63) -6) 64))
            (block-rows (ash 1 (+ 3 bh))))
        (declare (type u64 gob-row block-rows))
        (* gob-row (* (floor (+ rows block-rows -1) block-rows) block-rows)))
      (* (the u64 pitch) rows)))

(defun vic-pack-rgba (p0 p1 p2 p3 rb)
  "pack 4x 10-bit VIC channels into little-endian RGBA8 (RB=0) or BGRA8 (RB=2) u32"
  (declare (type u32 p0 p1 p2 p3 rb))
  (let* ((c0 (min 255 (ash p0 -2)))
         (c1 (min 255 (ash p1 -2)))
         (c2 (min 255 (ash p2 -2)))
         (c3 (min 255 (ash p3 -2))))
    (declare (type u32 c0 c1 c2 c3))
    (if (= rb 0)
        (logior c0 (ash c1 8) (ash c2 16) (ash c3 24))
        (logior c2 (ash c1 8) (ash c0 16) (ash c3 24)))))

(defun vic-clear-rgba-fast (oyp oy-pitch bh oblk tx0 ty0 tx1 ty1 bg-pix)
  "fill target rect [TX0..TX1) x [TY0..TY1) of a validated 4-bpp RGBA/BGRA surface with BG-PIX"
  (declare (type u64 oyp) (type u32 oy-pitch bh oblk tx0 ty0 tx1 ty1 bg-pix))
  (let ((bg64 (logior (the u64 bg-pix) (ash (the u64 bg-pix) 32)))
        (y ty0))
    (declare (type u64 bg64) (type u32 y))
    (loop while (< y ty1) do
      (let ((oy-rb (+ oyp (if (/= oblk 0) (h1x-bl-row-base y oy-pitch bh) (* (the u64 y) oy-pitch))))
            (x tx0))
        (declare (type u64 oy-rb) (type u32 x))
        (when (and (< x tx1) (/= (logand x 1) 0))
          (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash x 2) bh) (ash x 2))) bg-pix)
          (setq x (+ x 1)))
        (loop while (<= (+ x 2) tx1) do
          (ww64 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash x 2) bh) (ash x 2))) bg64)
          (setq x (+ x 2)))
        (when (< x tx1)
          (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash x 2) bh) (ash x 2))) bg-pix)))
      (setq y (+ y 1))))
  nil)

(defun vic-eval-pix (q0 c0 c1 c2 m00 m10 m20 m03 m13 m23 msh clo chi a8 rb)
  "evaluate one VIC 3x4 color-matrix pixel -> packed RGBA8/BGRA8 u32 (bit-exact with vic-slot-apply)"
  (declare (type u32 q0 msh a8 rb)
           (type (signed-byte 64) c0 c1 c2)
           (type (signed-byte 32) m00 m10 m20 m03 m13 m23 clo chi))
  (let* ((v0 (ash (+ (ash (+ (* (the (signed-byte 64) q0) m00) c0) (- (the (signed-byte 32) msh))) m03) -8))
         (v1 (ash (+ (ash (+ (* (the (signed-byte 64) q0) m10) c1) (- (the (signed-byte 32) msh))) m13) -8))
         (v2 (ash (+ (ash (+ (* (the (signed-byte 64) q0) m20) c2) (- (the (signed-byte 32) msh))) m23) -8))
         (r8 (min 255 (ash (ldb (byte 10 0) (if (< v0 clo) clo (if (> v0 chi) chi v0))) -2)))
         (g8 (min 255 (ash (ldb (byte 10 0) (if (< v1 clo) clo (if (> v1 chi) chi v1))) -2)))
         (b8 (min 255 (ash (ldb (byte 10 0) (if (< v2 clo) clo (if (> v2 chi) chi v2))) -2))))
    (declare (type (signed-byte 64) v0 v1 v2) (type u32 r8 g8 b8))
    (if (= rb 0)
        (logior r8 (ash g8 8) (ash b8 16) (ash a8 24))
        (logior b8 (ash g8 8) (ash r8 16) (ash a8 24)))))

(defun vic-compose-fast-1slot (s oyp oylim oy-pitch sw sh bh oblk tx0 ty0 tx1 ty1 bgr bgg bgb bga rb)
  "specialized 1-slot 1:1 NV12/NV21 -> RGBA8/BGRA8 fast path (hoisted row bases + 2-pixel chroma pairs);
   returns T if handled, NIL if any strict pre-condition fails (caller falls back to general loop)"
  (declare (type u32 s oy-pitch sw sh bh oblk tx0 ty0 tx1 ty1 bgr bgg bgb bga rb)
           (type u64 oyp oylim))
  (let* ((sx0 (aref *vic-sl-sx0* s)) (sy0 (aref *vic-sl-sy0* s))
         (dx0 (aref *vic-sl-dx0* s)) (dy0 (aref *vic-sl-dy0* s))
         (w (aref *vic-sl-w* s)) (h (aref *vic-sl-h* s))
         (iy-p (aref *vic-sl-iy-p* s)) (iy-lim (aref *vic-sl-iy-lim* s))
         (iy-pitch (aref *vic-sl-iy-pitch* s)) (iy-h (aref *vic-sl-iy-h* s))
         (iy-bh (aref *vic-sl-iy-bh* s)) (iy-blk (aref *vic-sl-iy-blk* s))
         (ic-p (aref *vic-sl-ic-p* s)) (ic-lim (aref *vic-sl-ic-lim* s))
         (ic-pitch (aref *vic-sl-ic-pitch* s)) (ic-h (aref *vic-sl-ic-h* s))
         (ic-bh (aref *vic-sl-ic-bh* s)) (ic-blk (aref *vic-sl-ic-blk* s)))
    (declare (type u32 sx0 sy0 dx0 dy0 w h iy-pitch iy-h iy-bh iy-blk ic-pitch ic-h ic-bh ic-blk)
             (type u64 iy-p iy-lim ic-p ic-lim))
    (when (or (= (aref *vic-sl-mat-en* s) 0)
              (> bh 5) (> iy-bh 5) (> ic-bh 5)
              (= w 0) (= h 0) (>= tx0 tx1) (>= ty0 ty1)
              (< dx0 tx0) (< dy0 ty0) (> (+ dx0 w) tx1) (> (+ dy0 h) ty1)
              (> (+ dx0 w) sw) (> (+ dy0 h) sh)
              (> (+ sx0 w) iy-pitch) (> (+ sy0 h) iy-h)
              (> (+ (logand (+ sx0 (- w 1)) (lognot 1)) 2) ic-pitch)
              (>= (ash (+ sy0 (- h 1)) -1) ic-h)
              (< oylim (vic-plane-extent oy-pitch sh bh oblk))
              (< iy-lim (vic-plane-extent iy-pitch iy-h iy-bh iy-blk))
              (< ic-lim (vic-plane-extent ic-pitch ic-h ic-bh ic-blk)))
      (return-from vic-compose-fast-1slot nil))
    (when (not (and (= dx0 tx0) (= dy0 ty0) (= (+ dx0 w) tx1) (= (+ dy0 h) ty1)))
      (vic-clear-rgba-fast oyp oy-pitch bh oblk tx0 ty0 tx1 ty1 (vic-pack-rgba bgr bgg bgb bga rb)))
    (let* ((mb (* s 12))
           (m00 (aref *vic-sl-mat* mb))       (m01 (aref *vic-sl-mat* (+ mb 1)))
           (m02 (aref *vic-sl-mat* (+ mb 2))) (m03 (aref *vic-sl-mat* (+ mb 3)))
           (m10 (aref *vic-sl-mat* (+ mb 4))) (m11 (aref *vic-sl-mat* (+ mb 5)))
           (m12 (aref *vic-sl-mat* (+ mb 6))) (m13 (aref *vic-sl-mat* (+ mb 7)))
           (m20 (aref *vic-sl-mat* (+ mb 8))) (m21 (aref *vic-sl-mat* (+ mb 9)))
           (m22 (aref *vic-sl-mat* (+ mb 10))) (m23 (aref *vic-sl-mat* (+ mb 11)))
           (msh (aref *vic-sl-mat-sh* s))
           (clo (the (signed-byte 32) (aref *vic-sl-clo* s)))
           (chi (the (signed-byte 32) (aref *vic-sl-chi* s)))
           (a8 (min 255 (ash (aref *vic-sl-alpha* s) -2)))
           (vu (aref *vic-sl-vu* s)))
      (declare (type u32 mb msh a8 vu)
               (type (signed-byte 32) m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 clo chi))
      (dotimes (row h)
        (let* ((sy (+ sy0 row))
               (dy (+ dy0 row))
               (iy-rb (+ iy-p (if (/= iy-blk 0) (h1x-bl-row-base sy iy-pitch iy-bh) (* (the u64 sy) iy-pitch))))
               (ic-rb (+ ic-p (if (/= ic-blk 0) (h1x-bl-row-base (ash sy -1) ic-pitch ic-bh)
                                  (* (the u64 (ash sy -1)) ic-pitch))))
               (oy-rb (+ oyp (if (/= oblk 0) (h1x-bl-row-base dy oy-pitch bh) (* (the u64 dy) oy-pitch))))
               (col 0))
          (declare (type u32 sy dy col) (type u64 iy-rb ic-rb oy-rb))
          ;; Optional odd leading source pixel
          (when (and (< col w) (/= (logand (+ sx0 col) 1) 0))
            (let* ((sx (+ sx0 col))
                   (dx (+ dx0 col))
                   (pair (logand sx (lognot 1)))
                   (q0 (ash (wr8 (+ iy-rb (if (/= iy-blk 0) (h1x-bl-x-off sx iy-bh) sx))) 2))
                   (uv16 (wr16 (+ ic-rb (if (/= ic-blk 0) (h1x-bl-x-off pair ic-bh) pair))))
                   (b0 (logand uv16 #xFF))
                   (b1 (ash uv16 -8))
                   (q1 (ash (if (= vu 0) b0 b1) 2))
                   (q2 (ash (if (= vu 0) b1 b0) 2))
                   (c0 (+ (* (the (signed-byte 64) q1) m01) (* (the (signed-byte 64) q2) m02)))
                   (c1 (+ (* (the (signed-byte 64) q1) m11) (* (the (signed-byte 64) q2) m12)))
                   (c2 (+ (* (the (signed-byte 64) q1) m21) (* (the (signed-byte 64) q2) m22)))
                   (pix (vic-eval-pix q0 c0 c1 c2 m00 m10 m20 m03 m13 m23 msh clo chi a8 rb)))
              (declare (type u32 sx dx pair q0 uv16 b0 b1 q1 q2 pix) (type (signed-byte 64) c0 c1 c2))
              (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash dx 2) bh) (ash dx 2))) pix))
            (setq col (+ col 1)))
          ;; 2-pixel aligned chroma-pair loop
          (loop while (<= (+ col 2) w) do
            (let* ((sx (+ sx0 col))
                   (dx (+ dx0 col))
                   (y16 (wr16 (+ iy-rb (if (/= iy-blk 0) (h1x-bl-x-off sx iy-bh) sx))))
                   (uv16 (wr16 (+ ic-rb (if (/= ic-blk 0) (h1x-bl-x-off sx ic-bh) sx))))
                   (b0 (logand uv16 #xFF))
                   (b1 (ash uv16 -8))
                   (q1 (ash (if (= vu 0) b0 b1) 2))
                   (q2 (ash (if (= vu 0) b1 b0) 2))
                   (c0 (+ (* (the (signed-byte 64) q1) m01) (* (the (signed-byte 64) q2) m02)))
                   (c1 (+ (* (the (signed-byte 64) q1) m11) (* (the (signed-byte 64) q2) m12)))
                   (c2 (+ (* (the (signed-byte 64) q1) m21) (* (the (signed-byte 64) q2) m22)))
                   (pix0 (vic-eval-pix (ash (logand y16 #xFF) 2) c0 c1 c2 m00 m10 m20 m03 m13 m23 msh clo chi a8 rb))
                   (pix1 (vic-eval-pix (ash (ash y16 -8) 2) c0 c1 c2 m00 m10 m20 m03 m13 m23 msh clo chi a8 rb)))
              (declare (type u32 sx dx y16 uv16 b0 b1 q1 q2 pix0 pix1) (type (signed-byte 64) c0 c1 c2))
              (if (= (logand dx 1) 0)
                  (ww64 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash dx 2) bh) (ash dx 2)))
                        (logior (the u64 pix0) (ash (the u64 pix1) 32)))
                  (progn
                    (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash dx 2) bh) (ash dx 2))) pix0)
                    (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash (+ dx 1) 2) bh) (ash (+ dx 1) 2))) pix1))))
            (setq col (+ col 2)))
          ;; Optional odd trailing pixel
          (when (< col w)
            (let* ((sx (+ sx0 col))
                   (dx (+ dx0 col))
                   (pair (logand sx (lognot 1)))
                   (q0 (ash (wr8 (+ iy-rb (if (/= iy-blk 0) (h1x-bl-x-off sx iy-bh) sx))) 2))
                   (uv16 (wr16 (+ ic-rb (if (/= ic-blk 0) (h1x-bl-x-off pair ic-bh) pair))))
                   (b0 (logand uv16 #xFF))
                   (b1 (ash uv16 -8))
                   (q1 (ash (if (= vu 0) b0 b1) 2))
                   (q2 (ash (if (= vu 0) b1 b0) 2))
                   (c0 (+ (* (the (signed-byte 64) q1) m01) (* (the (signed-byte 64) q2) m02)))
                   (c1 (+ (* (the (signed-byte 64) q1) m11) (* (the (signed-byte 64) q2) m12)))
                   (c2 (+ (* (the (signed-byte 64) q1) m21) (* (the (signed-byte 64) q2) m22)))
                   (pix (vic-eval-pix q0 c0 c1 c2 m00 m10 m20 m03 m13 m23 msh clo chi a8 rb)))
              (declare (type u32 sx dx pair q0 uv16 b0 b1 q1 q2 pix) (type (signed-byte 64) c0 c1 c2))
              (ww32 (+ oy-rb (if (/= oblk 0) (h1x-bl-x-off (ash dx 2) bh) (ash dx 2))) pix))))))
    t))

(defun vic-compose-general (oyp oylim ocp oclim oy-pitch oc-pitch sh och bh oblk oyuv
                            tx0 ty0 tx1 ty1 bgr bgg bgb bga rb vu)
  "general per-pixel VIC slot composition loop (fallback for multi-slot, YUV output, or partial bounds)"
  (declare (type u64 oyp oylim ocp oclim)
           (type u32 oy-pitch oc-pitch sh och bh oblk tx0 ty0 tx1 ty1 bgr bgg bgb bga rb vu)
           (type boolean oyuv))
  (let ((y ty0))
    (declare (type u32 y))
    (loop while (< y ty1) do
      (let ((x tx0))
        (declare (type u32 x))
        (loop while (< x tx1) do
          (let ((p0 bgr) (p1 bgg) (p2 bgb) (p3 bga))
            (declare (type u32 p0 p1 p2 p3))
            (dotimes (s 8)
              (when (/= (aref *vic-sl-on* s) 0)
                (let ((dx0 (aref *vic-sl-dx0* s)) (dy0 (aref *vic-sl-dy0* s)))
                  (declare (type u32 dx0 dy0))
                  (when (and (>= x dx0) (< (- x dx0) (aref *vic-sl-w* s))
                             (>= y dy0) (< (- y dy0) (aref *vic-sl-h* s)))
                    (multiple-value-setq (p0 p1 p2 p3) (vic-slot-apply s x y))))))
            (if (not oyuv)
                (let ((o (vic-plane-off (* 4 x) y oy-pitch sh bh oblk)))
                  (declare (type u64 o))
                  (vic-plane-wr oyp oylim (+ o rb) p0)
                  (vic-plane-wr oyp oylim (+ o 1) p1)
                  (vic-plane-wr oyp oylim (+ o (- 2 rb)) p2)
                  (vic-plane-wr oyp oylim (+ o 3) p3))
                (progn
                  (vic-plane-wr oyp oylim (vic-plane-off x y oy-pitch sh bh oblk) p0)
                  (when (and (= (logand x 1) 0) (= (logand y 1) 0) (/= ocp 0))
                    (let ((o (vic-plane-off x (ash y -1) oc-pitch och bh oblk)))
                      (declare (type u64 o))
                      (vic-plane-wr ocp oclim (+ o vu) p1)
                      (vic-plane-wr ocp oclim (+ o (- 1 vu)) p2))))))
          (setq x (+ x 1))))
      (setq y (+ y 1))))
  nil)

(defun h1x-vic-execute (ch)
  "execute a VIC job (ConfigStruct background clear and YUV/RGBA slot composition; UNVERIFIED)"
  (declare (type u32 ch))
  (let* ((base (* ch +h1x-regs+))
         (cfg (h1x-iova-guest (ash (the u64 (aref *h1x-regs* (+ base #x1C2))) 8) #x610)))
    (declare (type u32 base) (type u64 cfg))
    (setq *h1x-vic-jobs* (+ *h1x-vic-jobs* 1))
    (when (= cfg 0)
      (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-vic-log-mask* 1) 0))
        (setq *h1x-vic-log-mask* (logior *h1x-vic-log-mask* 1))
        (say 2 "vic: execute skipped (cfg=0)"))
      (return-from h1x-vic-execute nil))
    (let* ((sc (wr64 (+ cfg #x20)))
           (sizes (wr64 (+ cfg #x28)))
           (out (wr64 (+ cfg #x10)))
           (lr (wr32 (+ cfg #x18)))
           (tb (wr32 (+ cfg #x1C)))
           (fmt (ldb (byte 7 0) sc))
           (blk (/= (ldb (byte 4 11) sc) 0))
           (bh (ldb (byte 4 15) sc))
           (sw (+ 1 (ldb (byte 14 32) sc)))
           (sh (+ 1 (ldb (byte 14 46) sc)))
           (oyuv (vic-yuv-p fmt))
           (bpp (cond ((or (= fmt 31) (= fmt 32) (= fmt 35)) 4) (oyuv 1) (t 0))))
      (declare (type u64 sc sizes out) (type u32 lr tb fmt bh sw sh bpp))
      (when (= bpp 0)
        (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-vic-log-mask* 2) 0))
          (setq *h1x-vic-log-mask* (logior *h1x-vic-log-mask* 2))
          (say 2 "vic: execute skipped (unsupported output fmt=" (udec fmt) ")"))
        (return-from h1x-vic-execute nil))
      (let ((oy-pitch (vic-row-bytes (* (+ 1 (ldb (byte 14 0) sizes)) bpp) (* sw bpp) blk))
            (oc-pitch (vic-row-bytes (* (+ 1 (ldb (byte 14 32) sizes)) 2) (* (ash (+ sw 1) -1) 2) blk))
            (oblk (if blk 1 0)))
        (declare (type u32 oy-pitch oc-pitch oblk))
        (multiple-value-bind (oyp oylim)
            (vic-plane-map (ash (the u64 (aref *h1x-regs* (+ base #x1C8))) 8) oy-pitch sh blk bh)
          (declare (type u64 oyp oylim))
          (when (= oyp 0)
            (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-vic-log-mask* 4) 0))
              (setq *h1x-vic-log-mask* (logior *h1x-vic-log-mask* 4))
              (say 2 "vic: execute skipped (oyp=0 " (udec sw) "x" (udec sh) " fmt=" (udec fmt) ")"))
            (return-from h1x-vic-execute nil))
          (multiple-value-bind (ocp oclim)
              (if oyuv
                  (vic-plane-map (ash (the u64 (aref *h1x-regs* (+ base #x1C9))) 8)
                                 oc-pitch (ash (+ sh 1) -1) blk bh)
                  (values 0 0))
            (declare (type u64 ocp oclim))
            (let* ((left (if oyuv (logand (ldb (byte 14 0) lr) (lognot 1)) (ldb (byte 14 0) lr)))
                   (right (ldb (byte 14 16) lr))
                   (top (if oyuv (logand (ldb (byte 14 0) tb) (lognot 1)) (ldb (byte 14 0) tb)))
                   (bottom (ldb (byte 14 16) tb))
                   (tx0 (if (and (>= right left) (>= bottom top) (< left sw) (< top sh)) left 0))
                   (ty0 (if (and (>= right left) (>= bottom top) (< left sw) (< top sh)) top 0))
                   (tx1 (if (and (>= right left) (>= bottom top) (< left sw) (< top sh)) (+ (min right (- sw 1)) 1) 0))
                   (ty1 (if (and (>= right left) (>= bottom top) (< left sw) (< top sh)) (+ (min bottom (- sh 1)) 1) 0))
                   (bgr (ldb (byte 10 16) out)) (bgg (ldb (byte 10 26) out))
                   (bgb (ldb (byte 10 36) out)) (bga (ldb (byte 10 6) out))
                   (rb (if (= fmt 32) 2 0))
                   (vu (if (= fmt 67) 1 0))
                   (och (ash (+ sh 1) -1)))
              (declare (type u32 left right top bottom tx0 ty0 tx1 ty1 bgr bgg bgb bga rb vu och))
              (vic-resolve-slots cfg base sw sh oyuv)
              (dotimes (s 8)
                (when (/= (aref *vic-sl-on* s) 0)
                  (let ((dx0 (aref *vic-sl-dx0* s)) (dy0 (aref *vic-sl-dy0* s))
                        (w (aref *vic-sl-w* s)) (h (aref *vic-sl-h* s)))
                    (declare (type u32 dx0 dy0 w h))
                    (if (or (>= dx0 tx1) (>= dy0 ty1) (<= (+ dx0 w) tx0) (<= (+ dy0 h) ty0))
                        (setf (aref *vic-sl-on* s) 0)
                        (progn
                          (when (< dx0 tx0)
                            (let ((cut (- tx0 dx0)))
                              (declare (type u32 cut))
                              (setf (aref *vic-sl-sx0* s) (+ (aref *vic-sl-sx0* s) cut)
                                    (aref *vic-sl-dx0* s) tx0
                                    (aref *vic-sl-w* s) (- w cut))))
                          (when (< dy0 ty0)
                            (let ((cut (- ty0 dy0)))
                              (declare (type u32 cut))
                              (setf (aref *vic-sl-sy0* s) (+ (aref *vic-sl-sy0* s) cut)
                                    (aref *vic-sl-dy0* s) ty0
                                    (aref *vic-sl-h* s) (- h cut))))
                          (setf (aref *vic-sl-w* s) (min (aref *vic-sl-w* s) (- tx1 (aref *vic-sl-dx0* s)))
                                (aref *vic-sl-h* s) (min (aref *vic-sl-h* s) (- ty1 (aref *vic-sl-dy0* s)))))))))
              (when (and (/= oyp 0) (> oylim 0)) (nv-gpu-cpu-mem-sync-unlocked oyp oylim 1))
              (when (and (/= ocp 0) (> oclim 0)) (nv-gpu-cpu-mem-sync-unlocked ocp oclim 1))
              (let ((n-active 0) (only-s 0) (gpu-ok 0))
                (declare (type u32 n-active only-s gpu-ok))
                (dotimes (s 8)
                  (when (/= (aref *vic-sl-on* s) 0)
                    (setq n-active (+ n-active 1) only-s s)))
                ;; Fast GPU compute offload via shared grv vicgrv-body (Vulkan & DX12) for single-slot YUV->RGBA8/BGRA8.
                (when (and (not oyuv) (= n-active 1) (< tx0 tx1) (< ty0 ty1)
                           (= (logand oy-pitch 3) 0) (<= bh 5)
                           (<= (aref *vic-sl-iy-bh* only-s) 5)
                           (= (aref *vic-sl-iy-bh* only-s) (aref *vic-sl-ic-bh* only-s))
                           (= (aref *vic-sl-iy-blk* only-s) (aref *vic-sl-ic-blk* only-s))
                           (= (aref *vic-sl-dx0* only-s) tx0)
                           (= (aref *vic-sl-dy0* only-s) ty0)
                           (= (aref *vic-sl-w* only-s) (- tx1 tx0))
                           (= (aref *vic-sl-h* only-s) (- ty1 ty0))
                           (<= (aref *vic-sl-iy-lim* only-s) #xFFFFFFFF)
                           (<= (aref *vic-sl-ic-lim* only-s) #xFFFFFFFF)
                           (<= oylim #xFFFFFFFF)
                           (>= oylim (vic-plane-extent oy-pitch sh bh oblk))
                           (>= (aref *vic-sl-iy-lim* only-s)
                               (vic-plane-extent (aref *vic-sl-iy-pitch* only-s) (aref *vic-sl-iy-h* only-s)
                                                 (aref *vic-sl-iy-bh* only-s) (aref *vic-sl-iy-blk* only-s)))
                           (>= (aref *vic-sl-ic-lim* only-s)
                               (vic-plane-extent (aref *vic-sl-ic-pitch* only-s) (aref *vic-sl-ic-h* only-s)
                                                 (aref *vic-sl-ic-bh* only-s) (aref *vic-sl-ic-blk* only-s))))
                  (let* ((s only-s)
                         (mb (* s 12))
                         (src-bh (if (/= (aref *vic-sl-iy-blk* s) 0) (aref *vic-sl-iy-bh* s) 255))
                         (dst-bh (if (/= oblk 0) bh 255))
                         (flags (logior 16 (if (/= rb 0) 4 0) (if (/= (aref *vic-sl-vu* s) 0) 8 0)))
                         (a-raw (ash (aref *vic-sl-alpha* s) -2))
                         (alpha8 (if (> a-raw 255) 255 a-raw))
                         (preserve-dst (if (and (= tx0 0) (= ty0 0) (= tx1 sw) (= ty1 sh)
                                                (= oblk 0) (= oy-pitch (* 4 sw))
                                                (= oylim (* (the u64 oy-pitch) sh)))
                                           0 1)))
                    (declare (type u32 s mb src-bh dst-bh flags a-raw alpha8 preserve-dst))
                    (setq gpu-ok (nv-gpu-try-vic-unlocked
                                  (aref *vic-sl-w* s) (aref *vic-sl-h* s)
                                  (aref *vic-sl-iy-p* s) (wrap 32 (aref *vic-sl-iy-lim* s))
                                  (aref *vic-sl-ic-p* s) (wrap 32 (aref *vic-sl-ic-lim* s))
                                  oyp (wrap 32 oylim)
                                  (aref *vic-sl-iy-pitch* s) (aref *vic-sl-ic-pitch* s) oy-pitch
                                  src-bh dst-bh flags
                                  (aref *vic-sl-sx0* s) (aref *vic-sl-sy0* s)
                                  (aref *vic-sl-dx0* s) (aref *vic-sl-dy0* s)
                                  (aref *vic-sl-mat-en* s) (aref *vic-sl-mat-sh* s) alpha8
                                  (aref *vic-sl-clo* s) (aref *vic-sl-chi* s)
                                  (ldb (byte 32 0) (aref *vic-sl-mat* mb))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 1)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 2)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 3)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 4)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 5)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 6)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 7)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 8)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 9)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 10)))
                                  (ldb (byte 32 0) (aref *vic-sl-mat* (+ mb 11)))
                                  preserve-dst))))
                ;; Multi-slot (0..7), background-clear, partial-rect, and NV12/NV21 output GPU offload via vicgrv
                (when (and (= gpu-ok 0) (< tx0 tx1) (< ty0 ty1)
                           (= (logand oy-pitch 3) 0)
                           (or (not oyuv) (= (logand oc-pitch 3) 0))
                           (<= bh 5) (<= oylim #xFFFFFFFF) (<= oclim #xFFFFFFFF))
                  (let ((all-ok 1))
                    (declare (type u32 all-ok))
                    (dotimes (s 8)
                      (when (/= (aref *vic-sl-on* s) 0)
                        (when (or (> (aref *vic-sl-iy-bh* s) 5)
                                  (/= (aref *vic-sl-iy-bh* s) (aref *vic-sl-ic-bh* s))
                                  (/= (aref *vic-sl-iy-blk* s) (aref *vic-sl-ic-blk* s))
                                  (> (aref *vic-sl-iy-lim* s) #xFFFFFFFF)
                                  (> (aref *vic-sl-ic-lim* s) #xFFFFFFFF))
                          (setq all-ok 0))))
                    (when (/= all-ok 0)
                      (let* ((dst-bh (if (/= oblk 0) bh 255))
                             (mflags (logior (if oyuv 64 0) (if (/= rb 0) 4 0) (if (/= vu 0) 8 0)))
                             (preserve-dst (if (and (= tx0 0) (= ty0 0) (= tx1 sw) (= ty1 sh)
                                                    (= oblk 0)
                                                    (= oy-pitch (if oyuv sw (* sw 4)))
                                                    (= oylim (* (the u64 oy-pitch) sh))
                                                    (or (not oyuv)
                                                        (and (= oc-pitch (* (ash (+ sw 1) -1) 2))
                                                             (= oclim (* (the u64 oc-pitch) och)))))
                                               0 1)))
                        (declare (type u32 dst-bh mflags preserve-dst))
                        (setq gpu-ok (nv-gpu-try-vic-multi-unlocked
                                      tx0 ty0 tx1 ty1 oyp (wrap 32 oylim) ocp (wrap 32 oclim)
                                      oy-pitch oc-pitch dst-bh mflags bgr bgg bgb bga preserve-dst))))))
                (when (and (= gpu-ok 0)
                           (not (and (= n-active 1) (not oyuv)
                                     (vic-compose-fast-1slot only-s oyp oylim oy-pitch sw sh bh oblk
                                                             tx0 ty0 tx1 ty1 bgr bgg bgb bga rb))))
                  (vic-compose-general oyp oylim ocp oclim oy-pitch oc-pitch sh och bh oblk oyuv
                                       tx0 ty0 tx1 ty1 bgr bgg bgb bga rb vu)))
              (when (and (/= oyp 0) (> oylim 0)) (nv-gpu-cpu-mem-sync-unlocked oyp oylim 0))
              (when (and (/= ocp 0) (> oclim 0)) (nv-gpu-cpu-mem-sync-unlocked ocp oclim 0))
              (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-vic-log-mask* 8) 0))
                (setq *h1x-vic-log-mask* (logior *h1x-vic-log-mask* 8))
                (say 2 "vic: composed " (udec sw) "x" (udec sh) " fmt=" (udec fmt)
                     " blk=" (udec oblk) " oylim=" (udec oylim) " oclim=" (udec oclim)))))))))
  nil)

(defun h1x-execute-command (dev ch method v)
  "dispatch one host1x word command to CONTROL or engine registers via THI"
  (declare (type u8 dev) (type u32 ch method v))
  (cond ((= (aref *h1x-cls* ch) #x01) (h1x-control-method ch method v))
        ((= method #x10) (setf (aref *h1x-method* ch) v))
        ((and (= method #x11) (< (aref *h1x-method* ch) +h1x-regs+))
         (let ((m (aref *h1x-method* ch)))
           (declare (type u32 m))
           (setf (aref *h1x-regs* (+ (* ch +h1x-regs+) m)) v)
           (when (= m #xC0)
             (cond ((= dev dev-vic) (h1x-vic-execute ch))
                   ((= dev dev-nvdec) (h1x-nvdec-execute ch))
                   ((= dev dev-nvjpg) (setq *h1x-nvjpg-jobs* (+ *h1x-nvjpg-jobs* 1))))))))
  nil)

(defun h1x-run-words (dev ch addr words)
  "interpret WORDS little-endian host1x opcodes from guest ADDR on DEV channel CH"
  (declare (type u8 dev) (type u32 ch words) (type u64 addr))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i words) do
      (let* ((c (wr32 (+ addr (* 4 i))))
             (mode (ash c -28))
             (method (ldb (byte 12 16) c))
             (val (logand c #xFFFF)))
        (declare (type u32 c mode method val))
        (setq i (+ i 1))
        (case mode
          (0 (setf (aref *h1x-cls* ch) (ldb (byte 10 6) val))
             (let ((mask (logand val #x3F)))
               (declare (type u32 mask))
               (dotimes (k 6)
                 (when (logbitp k mask)
                   (if (>= i words) (progn (setq i words) (return))
                       (progn (h1x-execute-command dev ch (+ method k) (wr32 (+ addr (* 4 i))))
                              (setq i (+ i 1))))))))
          ((1 2)
           (if (> val (- words i))
               (setq i words)
               (dotimes (k val)
                 (h1x-execute-command dev ch (if (= mode 1) (+ method k) method) (wr32 (+ addr (* 4 i))))
                 (setq i (+ i 1)))))
          (3 (dotimes (k 16)
               (when (logbitp k val)
                 (if (>= i words) (progn (setq i words) (return))
                     (progn (h1x-execute-command dev ch (+ method k) (wr32 (+ addr (* 4 i))))
                            (setq i (+ i 1)))))))
          (4 (h1x-execute-command dev ch method val))
          (otherwise (setq i words))))))
  nil)

(defun h1x-submit (fd n)
  "validate host1x submit buffers/syncpoints, promise fences, run valid command buffers, and advance syncpoints"
  (declare (type u32 fd n))
  (if (< n #x10)
      nv-bad-parameter
      (let* ((ncb (d32 0)) (nrel (d32 4)) (ninc (d32 8)) (nfe (d32 12))
             (o-inc (+ #x10 (* +h1x-cmdbuf-size+ ncb) (* 20 nrel)))
             (o-fe (+ o-inc (* 20 ninc))))
        (declare (type u64 ncb nrel ninc nfe o-inc o-fe))
        (if (> o-fe n)
            (progn
              (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-submit-log-mask* 1) 0))
                (setq *h1x-submit-log-mask* (logior *h1x-submit-log-mask* 1))
                (say 2 "host1x: submit rejected (o-fe=" (udec o-fe) " > n=" (udec n)
                     " ncb=" (udec ncb) " nrel=" (udec nrel) " ninc=" (udec ninc) ")"))
              nv-bad-parameter)
            (let ((foreign nil) (bad-sp 0) (total (+ 4 ncb (* 2 ninc))) (dev (aref *nvf-dev* fd))
                  (chslot (aref *nvf-h1x-ch* fd)))
              (declare (type u64 total) (type u32 bad-sp) (type u8 dev chslot))
              (dotimes (i ninc)
                (let ((sp (d32 (+ o-inc (* 20 i)))))
                  (declare (type u32 sp))
                  (unless (h1x-owns-syncpt-p fd sp)
                    (setq foreign t bad-sp sp))))
              (if foreign
                  (progn
                    (when (and (>= lib:*fmt-verbose* 2) (= (logand *h1x-submit-log-mask* 2) 0))
                      (setq *h1x-submit-log-mask* (logior *h1x-submit-log-mask* 2))
                      (say 2 "host1x: submit rejected (foreign syncpt " (udec bad-sp) " on dev=" (udec dev) ")"))
                    nv-bad-parameter)
                  (progn
                    ;; Validate total command buffer size budget first (H1_JOB_WORDS = 1<<24).
                    (dotimes (i ncb)
                      (let* ((at (+ #x10 (* +h1x-cmdbuf-size+ i)))
                             (memid (d32 at))
                             (off (d32 (+ at 4)))
                             (words (d32 (+ at 8)))
                             (addr (nvmap-get-info memid))
                             (sz *nvmap-last-size*))
                        (declare (type u32 at memid off words sz) (type u64 addr))
                        (when (and (/= addr 0) (> words 0) (<= words +h1x-cb-words+) (= (logand off 3) 0)
                                   (<= (+ (the u64 off) (* 4 (the u64 words))) sz))
                          (setq total (+ total words)))))
                    (if (> (- total 4) +h1x-job-words+)
                        nv-bad-parameter
                        (progn
                          ;; Promise fences before execution and fill out fences
                          (dotimes (i ninc)
                            (let* ((id (d32 (+ o-inc (* 20 i))))
                                   (cnt (min (d32 (+ o-inc (* 20 i) 4)) 65536))
                                   (promised (maxwell-syncpt-promise id cnt)))
                              (declare (type u32 id cnt promised))
                              (when (and (< i nfe) (<= (+ o-fe (* 4 (+ i 1))) n))
                                (sd32 (+ o-fe (* 4 i)) promised))))
                          ;; Execute each valid command buffer on this channel's host1x context.
                          ;; Hold *nv-h1x-active* = 1 across h1x-run-words so concurrent nv-ioctl calls
                          ;; (including SUBMIT_GPFIFO) wait before touching *nv-d*.
                          (when (/= chslot 0)
                            (let ((ch (- chslot 1)))
                              (declare (type u32 ch))
                              (setq *nv-h1x-active* 1)
                              (dotimes (i ncb)
                                (let* ((at (+ #x10 (* +h1x-cmdbuf-size+ i)))
                                       (memid (d32 at))
                                       (off (d32 (+ at 4)))
                                       (words (d32 (+ at 8)))
                                       (addr (nvmap-get-info memid))
                                       (sz *nvmap-last-size*))
                                  (declare (type u32 at memid off words sz) (type u64 addr))
                                  (when (and (/= addr 0) (> words 0) (<= words +h1x-cb-words+) (= (logand off 3) 0)
                                             (<= (+ (the u64 off) (* 4 (the u64 words))) sz))
                                    (h1x-run-words dev ch (+ addr off) words))))
                              (setq *nv-h1x-active* 0)
                              (sched-wmask-wake-all *nv-h1x-wait-mask*)))
                          ;; Advance syncpoints after command stream completion
                          (dotimes (i ninc)
                            (let* ((id (d32 (+ o-inc (* 20 i))))
                                   (cnt (min (d32 (+ o-inc (* 20 i) 4)) 65536)))
                              (declare (type u32 id cnt))
                              (dotimes (_ cnt) (maxwell-syncpt-incr id))))
                          (when (> ninc 0) (nv-events-check) (nv-gpu-kick))
                          nv-ok)))))))))

(defun ioctl-host1x (fd cmd n)
  (declare (type u32 fd cmd n))
  (let ((grp (nv-ioctl-group cmd))
        (nr (nv-ioctl-cmd cmd)))
    (declare (type u32 grp nr))
    (cond
      ((and (= grp #x48) (= nr 1)) nv-ok)                             ; SET_NVMAP_FD
      ((= grp 0)
       (case nr
         (1 (h1x-submit fd n))                                          ; SUBMIT
         (2 (h1x-get-syncpt fd n))                                      ; GET_SYNCPOINT
         (3 (if (< n 8) nv-bad-parameter (progn (sd32 4 0) nv-ok)))     ; GET_WAITBASE
         ((7 #x0B #x0D) nv-ok)                                          ; SET_SUBMIT_TIMEOUT / PRIORITY
         (9 (h1x-map-buffer n))                                         ; MAP_BUFFER
         (#xA nv-ok)                                                    ; UNMAP_BUFFER
         (#x23 (when (>= n 8) (sd32 0 614400000) (sd32 4 0)) nv-ok)     ; GET_CLK_RATE
         (#x24 nv-ok)                                                   ; SET_CLK_RATE
         (otherwise (nv-unknown-ioctl cmd))))
      (t (nv-unknown-ioctl cmd)))))

;;; ---- the fds and the commands ----------------------------------------------------------------------------------

(defun nv-path-byte (path size i)
  "byte I of the guest's path at PATH, SIZE bytes: 0 past them"
  (declare (type u64 path size i))
  (if (< i size) (wr8 (+ path i)) 0))

;; (nv-path-is path size "literal"): the guest's path is the literal, then a NUL (or its end)
(defmacro nv-path-is (path size s)
  `(and ,@(loop for c across s for i from 0 collect `(= (nv-path-byte ,path ,size ,i) ,(char-code c)))
        (= (nv-path-byte ,path ,size ,(length s)) 0)))

(defun nv-open-dev (path size)
  (declare (type u64 path size))
  (cond ((= path 0) dev-other)
        ((nv-path-is path size "/dev/nvmap") dev-nvmap)
        ((nv-path-is path size "/dev/nvhost-as-gpu") dev-as)
        ((nv-path-is path size "/dev/nvhost-ctrl") dev-ctrl)
        ((nv-path-is path size "/dev/nvhost-ctrl-gpu") dev-ctrlgpu)
        ((nv-path-is path size "/dev/nvhost-gpu") dev-gpu)
        ((and (mx-model-has :tsg) (nv-path-is path size "/dev/nvhost-tsg-gpu")) dev-tsg)
        ((nv-path-is path size "/dev/nvhost-nvdec") dev-nvdec)
        ((nv-path-is path size "/dev/nvhost-vic") dev-vic)
        ((nv-path-is path size "/dev/nvhost-nvjpg") dev-nvjpg)
        ((nv-path-is path size "/dev/nvhost-nvenc") dev-nvenc)
        ((nv-path-is path size "/dev/nvhost-msenc") dev-msenc)
        ((nv-path-is path size "/dev/nvhost-prof-gpu") dev-prof)
        ((nv-path-is path size "/dev/nvhost-sched-gpu") dev-sched)
        ((nv-path-is path size "/dev/nvdisp-ctrl") dev-nvdisp)
        ((or (nv-path-is path size "/dev/nvhost-ctrl-nvdec")
             (nv-path-is path size "/dev/nvhost-ctrl-vic")
             (nv-path-is path size "/dev/nvhost-ctrl-nvjpg")
             (nv-path-is path size "/dev/nvhost-ctrl-isp")
             (nv-path-is path size "/dev/nvhost-isp")
             (nv-path-is path size "/dev/nvhost-vi")
             (nv-path-is path size "/dev/nvhost-tsec"))
         dev-h1x-ctrl)
        (t dev-other)))

(defun nv-close (fd)
  "fd FD's channel (its queue run first) goes, its slots unregistered and its events cleared"
  (declare (type u32 fd))
  (nv-gpu-wait-idle)
  (when (and (= (aref *nvf-dev* fd) dev-gpu) (/= (aref *nvf-chan* fd) 0))
    (nv-gpu-run)
    (when (and (= (aref *nvf-dev* fd) dev-gpu) (/= (aref *nvf-chan* fd) 0))
      (let* ((sp (aref *nvf-chan* fd))
             (gva (maxwell-syncpt-gva sp)))
        (declare (type u32 sp) (type u64 gva))
        (setf (aref *nvf-chan* fd) 0)
        (when (/= gva 0) (va-free gva va-unit))
        (maxwell-channel-close sp))))
  (when (dev-h1x-p (aref *nvf-dev* fd))
    (h1x-chan-free fd)
    (let ((base (* fd h1x-syncpts)))
      (declare (type u32 base))
      (dotimes (i h1x-syncpts)
        (let ((sp (aref *nvf-h1x-sp* (+ base i))))
          (declare (type u32 sp))
          (when (/= sp 0)
            (nv-syncpt-free sp)
            (setf (aref *nvf-h1x-sp* (+ base i)) 0))))))
  (when (= (aref *nvf-dev* fd) dev-tsg)                ; its channels leave it
    (dotimes (c nv-fds) (when (= (aref *nvf-tsg* c) fd) (setf (aref *nvf-tsg* c) 0 (aref *nvf-subctx* c) 0))))
  (dotimes (k nv-chev) (event-clear (nvfd-event fd k)))
  (dotimes (s nv-slots) (event-clear (nvev-event fd s)))
  (as-fd-reset fd)
  (setf (aref *nvev-reg* fd) 0 (aref *nvev-armed* fd) 0 (aref *nvf-dev* fd) dev-none (aref *nvf-chan* fd) 0 (aref *nvf-user* fd) 0
        (aref *nvf-tsg* fd) 0 (aref *nvf-subctx* fd) 0)
  nil)

(defun nv-in-u32 (in nin off)
  "Read little-endian u32 at byte offset OFF from guest buffer IN (size NIN), zero-padding out-of-range bytes."
  (declare (type u64 in nin) (type u32 off))
  (let ((v 0))
    (declare (type u32 v))
    (when (/= in 0)
      (dotimes (i 4)
        (when (< (+ off i) nin)
          (setq v (logior v (ash (the u32 (wr8 (+ in off i))) (* 8 i)))))))
    v))

(defun nv-ioctl-needs-wait-idle-p (fd cmd in in-size out-size extra extra-size extra-out)
  "Under sched_lock: T when NV-IOCTL must drain via nv-gpu-wait-idle before populating *nv-d*.
   GPFIFO submit ioctls on an already-open channel skip the wait whenever direct or stage room is ready.
   When the dedicated :gpu-thread worker is active, GPU-safe ctrl/ctrlgpu/nvmap ioctls also skip the wait."
  (declare (type u32 fd cmd) (type u64 in in-size out-size extra extra-size) (type u8 extra-out))
  (when (>= fd nv-fds) (return-from nv-ioctl-needs-wait-idle-p t))
  (let ((dev (aref *nvf-dev* fd))
        (nr (nv-ioctl-cmd cmd))
        (nin (min in-size nv-scratch)))
    (declare (type u8 dev) (type u32 nr) (type u64 nin))
    (cond
      ((= dev dev-gpu)
       (cond
         ((and (/= nr 8) (/= nr #x1B)) t)
         ((= (aref *nvf-chan* fd) 0) t)
         (t
          (let* ((ex (= nr #x1B))
                 (n (nv-ioctl-length cmd))
                 (ex-ptr (if (= extra-out 0) extra 0))
                 (ex-sz (if (= extra-out 0) extra-size 0)))
            (declare (type u64 ex-ptr ex-sz) (type u32 n))
            (when (= n 0) (setq n (min (max in-size out-size) nv-scratch)))
            (setq n (min (max n in-size) nv-scratch))
            (let ((room (if ex (if (= ex-ptr 0) 0 (floor ex-sz 8)) (if (> n 24) (floor (- n 24) 8) 0)))
                  (num (nv-in-u32 in nin 8)))
              (declare (type u32 room num))
              (when (> num room) (setq num room))
              (not (or (and (= *nv-gpu-busy* 0) (= *nv-stage-njobs* 0) (maxwell-submit-room-p num))
                       (and (<= num +job-entries+) (nv-gpu-stage-room-p num)))))))))
      ((not (nv-gpu-async-worker-p)) t)
      ((= dev dev-ctrl)
       (case nr
         ((#x14 #x17 #x18 #x1A #x1B #x1C #x1E #x1F #x20 #x21) nil)
         ((#x16 #x19 #x1D)
          (let ((id (nv-in-u32 in nin 0))
                (thresh (nv-in-u32 in nin 4))
                (timeout (nv-in-u32 in nin 8)))
            (declare (type u32 id thresh timeout))
            (not (or (= timeout 0)
                     (and (< id +syncpt-ids+) (maxwell-syncpt-reached-p id thresh))))))
         (otherwise t)))
      ((= dev dev-ctrlgpu)
       (case nr
         ((#x05 #x06 #x13 #x14 #x15 #x1C) nil)
         (otherwise t)))
      ((= dev dev-nvmap)
       (case nr
         ((1 3 4 9 #xE) nil)
         (otherwise t)))
      (t t))))

(defun nv-ioctl (fd cmd in in-size out out-size extra extra-size extra-out)
  "an ioctl on FD -> its NvResult"
  (declare (type u32 fd cmd) (type u64 in in-size out out-size extra extra-size) (type u8 extra-out))
  (nv-h1x-wait-idle)
  (when (nv-ioctl-needs-wait-idle-p fd cmd in in-size out-size extra extra-size extra-out)
    (nv-gpu-wait-idle))
  (if (or (>= fd nv-fds) (= (aref *nvf-dev* fd) dev-none))
      nv-invalid-state
      (let* ((dev (aref *nvf-dev* fd))
             (nin (min in-size nv-scratch)) (nout (min out-size nv-scratch))
             (n (nv-ioctl-length cmd)) (r nv-ok))
        (declare (type u8 dev) (type u64 nin nout) (type u32 n r))
        (when (= n 0) (setq n (min (max in-size out-size) nv-scratch)))
        (when (or (= dev dev-as) (= dev dev-gpu) (dev-h1x-p dev)) (setq n (min (max n in-size) nv-scratch)))
        ;; the scratch zeroed as far as a handler reads or writes it (ScarletNX zeroes the whole of it)
        (dotimes (i (min (max n nout #x200) nv-scratch)) (setf (aref *nv-d* i) 0))
        (when (/= in 0) (dotimes (i nin) (setf (aref *nv-d* i) (wr8 (+ in i)))))
        (setq *nv-x-off* 0 *nv-x-len* 0 *nv-kick-pending* 0)
        (setq r (cond ((= dev dev-nvmap) (ioctl-nvmap cmd))
                      ((= dev dev-as) (ioctl-as fd cmd n))
                      ((= dev dev-ctrl) (ioctl-ctrl fd cmd n))
                      ((= dev dev-ctrlgpu) (ioctl-ctrlgpu cmd n))
                      ((= dev dev-gpu)
                       (ioctl-gpu fd cmd n (if (= extra-out 0) extra 0) (if (= extra-out 0) extra-size 0)))
                      ((= dev dev-tsg) (mx-model-case (:ga10f (ioctl-tsg fd cmd)) (t nv-ok)))
                      ((dev-h1x-p dev) (ioctl-host1x fd cmd n))
                      ((= dev dev-h1x-ctrl)
                       (let ((grp (nv-ioctl-group cmd)) (nr (nv-ioctl-cmd cmd)))
                         (declare (type u32 grp nr))
                         (cond ((and (= grp #x48) (= nr 1)) nv-ok)
                               ((and (= grp 0) (= nr #x23)) (when (>= n 8) (sd32 0 614400000) (sd32 4 0)) nv-ok)
                               ((and (= grp 0) (= nr #x24)) nv-ok)
                               (t (nv-unknown-ioctl cmd)))))
                      ((or (= dev dev-prof) (= dev dev-sched) (= dev dev-nvdisp)) nv-ok)
                      (t (nv-unknown-ioctl cmd))))
        ;; a parked request writes nothing: it comes again
        (when (and (/= out 0) (= *k-parked* 0)) (dotimes (i nout) (ww8 (+ out i) (aref *nv-d* i))))
        (when (and (= extra-out 1) (= *k-parked* 0) (/= extra 0)
                   (or (= dev dev-as) (= dev dev-ctrlgpu) (= dev dev-gpu)))
          (dotimes (i (min extra-size *nv-x-len*)) (ww8 (+ extra i) (d8 (+ *nv-x-off* i)))))
        (when (/= *nv-kick-pending* 0)
          (setq *nv-kick-pending* 0)
          (nv-gpu-kick))
        r)))

(defipc-command "nns::nvdrv::INvDrvServices" 0 "Open"
  :buffers ((path #x5))
  :outs ((fd u32) (error u32))
  (nv-gpu-wait-idle)
  (let ((slot 0))
    (declare (type u32 slot))
    (dotimes (k (- nv-fds 1))
      (when (and (= slot 0) (= (aref *nvf-dev* (+ k 1)) dev-none)) (setq slot (+ k 1))))
    (if (= slot 0)
        (setq fd #xFFFFFFFF error nv-file-operation-failed)
        (let ((d (nv-open-dev path path-size)) (hch 0))
          (declare (type u8 d hch))
          (if (and (dev-h1x-p d) (= (setq hch (h1x-chan-alloc d)) 0))
              (setq fd #xFFFFFFFF error nv-file-operation-failed)
              (progn
                (dotimes (k nv-chev) (event-clear (nvfd-event slot k)))
                (dotimes (s nv-slots) (event-clear (nvev-event slot s)))
                (as-fd-reset slot)
                (setf (aref *nvev-reg* slot) 0 (aref *nvev-armed* slot) 0
                      (aref *nvf-chan* slot) 0 (aref *nvf-user* slot) 0
                      (aref *nvf-tsg* slot) 0 (aref *nvf-subctx* slot) 0
                      (aref *nvf-dev* slot) d
                      (aref *nvf-h1x-ch* slot) hch)
                (setq fd slot error nv-ok))))))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 1 "Ioctl"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size 0 0 0)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 2 "Close"
  :args ((fd u32))
  :outs ((error u32))
  (if (and (< fd nv-fds) (/= (aref *nvf-dev* fd) dev-none))
      (progn (nv-close fd) (setq error nv-ok))
      (setq error nv-invalid-state))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 3 "Initialize"
  :args ((transfer-memory-size u32))
  :handles ((process copy) (transfer-memory copy))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-init* self) 1))
  (setq error nv-ok)
  rc-ok)

;; a ctrl fd's ids name its event slots, another device's ids 1 to 3 its own events
(defipc-command "nns::nvdrv::INvDrvServices" 4 "QueryEvent"
  :args ((fd u32) (event-id u32))
  :outs ((error u32))
  :out-handles ((event copy))
  (let ((dev (if (< fd nv-fds) (aref *nvf-dev* fd) dev-none)) (e 0))
    (declare (type u8 dev) (type u32 e))
    (cond ((= dev dev-none) (setq error nv-invalid-state event 0) rc-ok)
          (t
           (cond ((and (/= dev dev-ctrl) (>= event-id 1) (< event-id nv-chev))
                  (setq e (+ (nvfd-event fd event-id) 1)))
                 ((and (= dev dev-ctrl) (or (< event-id nv-slots) (= (ash event-id -28) 1)))
                  (setq e (+ (nvev-register fd (logand event-id 63)) 1))))
           (setq event (if (= e 0) (event-give 0) (event-new-handle (- e 1))) error nv-ok)
           (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nns::nvdrv::INvDrvServices" 5 "MapSharedMem"
  :args ((fd u32) (nvmap-handle u32))
  :handles ((transfer-memory copy))
  :outs ((error u32))
  (setq error (if (and (< fd nv-fds) (/= (aref *nvf-dev* fd) dev-none)) nv-ok nv-invalid-state))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 6 "GetStatus"
  :outs ((status "nns::nvdrv::NvDrvStatus") (error u32))
  (dotimes (i 8) (out-put (+ status (* i 4)) 4 0))
  (out-put status 4 #x04000000)
  (out-put (+ status 4) 4 #x04000000)
  (out-put (+ status 8) 4 #x00100000)
  (out-put (+ status 12) 4 #x00100000)
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 7 "SetAruidWithoutCheck"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-aruid* self) aruid))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 8 "SetAruid"
  :args ((aruid aruid))
  :outs ((error u32))
  (when (< self obj-max) (setf (aref *nv-sess-aruid* self) aruid))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 9 "DumpStatus"
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 10 "InitializeDevtools"
  :args ((size u32))
  :handles ((transfer-memory copy))
  :outs ((error u32))
  (setq error nv-ok)
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 11 "Ioctl2"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (inline-in #x21) (out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size inline-in inline-in-size 0)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 12 "Ioctl3"
  :args ((fd u32) (request u32))
  :buffers ((in #x21) (out #x22) (inline-out #x22))
  :outs ((error u32))
  (setq error (nv-ioctl fd request in in-size out out-size inline-out inline-out-size 1)) rc-ok)

(defipc-command "nns::nvdrv::INvDrvServices" 13 "SetGraphicsFirmwareMemoryMarginEnabled"
  :args ((enabled u64))
  rc-ok)

(defun nvdrv-reset ()
  (nv-gpu-wait-idle)
  (core:host-gpuown-mbox-arm 0 0)
  (dotimes (fd nv-fds)
    (setf (aref *nvf-dev* fd) dev-none (aref *nvf-chan* fd) 0 (aref *nvf-h1x-ch* fd) 0
          (aref *nvev-reg* fd) 0 (aref *nvev-armed* fd) 0
          (aref *nvf-tsg* fd) 0 (aref *nvf-subctx* fd) 0))
  (dotimes (c +h1x-chans+)
    (h1x-dec-close c)
    (setf (aref *h1x-used* c) 0 (aref *h1x-cls* c) 0 (aref *h1x-method* c) 0 (aref *h1x-payload* c) 0))
  (dotimes (i 4096) (setf (aref *nvf-h1x-sp* i) 0))
  (dotimes (i obj-max) (setf (aref *nv-sess-init* i) 0 (aref *nv-sess-aruid* i) 0))
  (setq *nv-said* 0 *nv-short-waits* 0 *nv-parked-waits* 0 *nv-late-waits* 0
        *nv-gpu-kick* 0 *nv-kick-pending* 0 *nv-gpu-look* 0 *nv-gpu-turns* 0 *nv-gpu-busy* 0 *nv-tex-forget-pending* 0 *nv-gpu-wait-idle-owner* 0 *nv-gpu-waiters* 0
        *nv-stage-njobs* 0 *nv-stage-nent* 0
        *h1x-vic-jobs* 0 *h1x-nvdec-jobs* 0 *h1x-nvjpg-jobs* 0
        *h1x-nvdec-log-mask* 0 *h1x-vic-log-mask* 0 *h1x-submit-log-mask* 0)
  (maxwell-reset)
  (nvmem-reset)
  nil)

(defun nvdrv-tick (now)
  "the GPU looks again at its waits: a CPU write, or the 2 s that end any wait"
  (declare (type u64 now) (ignorable now))
  (nv-gpu-kick)
  nil)

;;; ---- promoted nvdrv family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nns::nvdrv::INvDrvDebugFSServices" :prefix "si-nns-invdrvdebu" :fallback "stub_ok")

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 0 "DebugFSOpen"
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 1 "DebugFSClose"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 2 "GetDebugFSKeys"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 3 "GetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 4 "SetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(lock-allow machine :gpu-wait ioctl-ctrl :issue 5169)
