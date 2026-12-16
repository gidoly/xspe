;;;; dx12.lisp - Direct3D 12 / DXGI present (XSPE_GPU=dx12, tools/ctil/resolute/dx12/present.c) as the frame's command ISA: declared and measured.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. DXGI swapchain presentation (CreateSwapChainForHwnd, Present, GetFrameStatistics,
;;;; D3DKMTWaitForVerticalBlankEvent, high-resolution waitable timer fallback) is Windows host-only (never a guest
;;;; ISA; D3D12 device/command-list/PSO semantics live in src/isa/dx12/). Here is what the frame scheduler needs
;;;; for DXGI copy-vs-direct present pricing and vblank anchoring.
;;;;
;;;; Measured on live Windows 10.0.26300 (Windows 11), QPC 10,000,000 Hz, display 3840 x 2160 @ 60 Hz (32 bpp,
;;;; DWM qpcRefreshPeriod 16,666,900 ns), NVIDIA GeForce RTX 4090 (10de:2684, 24138 MiB, driver 621.01),
;;;; 2026-12-16, medians and 99th percentiles in ns (sync=0 n=300 after 30 warmup; sync=1 n=120 after 20 warmup;
;;;; wait/vblank n=60..200):
;;;;   1. Flip-model DXGI_SWAP_EFFECT_FLIP_DISCARD, DWM-composed windowed (1280 x 720, 3 buffers):
;;;;      - sync=0: ExecuteCommandLists+Signal 16300 (p99 73700); Present(0,0) 67700 (p99 186400);
;;;;        frame_end->Present 85100 (p99 783700); GetFrameStatistics 800 (p99 1800).
;;;;      - sync=1: ExecuteCommandLists+Signal 42500 (p99 76300); Present(1,0) 154700 (p99 382400);
;;;;        frame_end->Present 197500 (p99 423500); GetFrameStatistics 1200 (p99 2000);
;;;;        Present->SyncQPCTime 16531400 (p99 16639500) when promoted, 32603500 (p99 33029200, 2 vblanks)
;;;;        under DWM composition (non-DPI-aware scaled).
;;;;      - FRAME_LATENCY_WAITABLE_OBJECT sync=1: Present(1,0) 152900 (p99 400600); WaitForSingleObjectEx 9300
;;;;        (p99 32000, mean 148350); Present->SyncQPCTime 16486600 (p99 16593700).
;;;;      - GetFrameStatisticsMedia: E_FAIL (0x80004005) on desktop HWND swapchains without foreground flag.
;;;;   2. Flip-model DXGI_SWAP_EFFECT_FLIP_DISCARD, unoccluded borderless Independent Flip / ALLOW_TEARING (3840 x 2160):
;;;;      - Independent Flip sync=1: ExecuteCommandLists+Signal 39500 (p99 80000); Present(1,0) 139300 (p99 391200);
;;;;        frame_end->Present 180500 (p99 480600); GetFrameStatistics 800 (p99 2800);
;;;;        Present->SyncQPCTime 16523000 (p99 16617300, 1 vblank, ~144 us before scanout).
;;;;      - ALLOW_TEARING sync=0: ExecuteCommandLists+Signal 71300 (p99 156400); Present(0, ALLOW_TEARING) 144900
;;;;        (p99 1247100); frame_end->Present 229000 (p99 1317000); GetFrameStatistics 600 (p99 1900).
;;;;   3. Blt-model copy present (D3D11 windowed 1280 x 720, 1 backbuffer; D3D12 forbids non-flip swap effects):
;;;;      - DXGI_SWAP_EFFECT_DISCARD sync=0: Clear+Flush 41400 (p99 169900); Present(0,0) 18100 (p99 157700);
;;;;        frame_end->Present 62500 (p99 306400).
;;;;      - DXGI_SWAP_EFFECT_DISCARD sync=1: Clear+Flush 221000 (p99 372700); Present(1,0) blocks calling thread
;;;;        16449500 (p99 16967600); frame_end->Present 16694400 (p99 17159100).
;;;;      - DXGI_SWAP_EFFECT_SEQUENTIAL sync=0: Clear+Flush 49900 (p99 173100); Present(0,0) 17600 (p99 60300);
;;;;        frame_end->Present 65900 (p99 282100).
;;;;      - DXGI_SWAP_EFFECT_SEQUENTIAL sync=1: Clear+Flush 229200 (p99 474600); Present(1,0) blocks calling thread
;;;;        16428100 (p99 17141500); frame_end->Present 16666200 (p99 17346400).
;;;;      - GetFrameStatistics on Blt-model: DXGI_ERROR_UNSUPPORTED (0x887a0004, no vblank stamp).
;;;;   4. Missing GetFrameStatistics fallback:
;;;;      - D3DKMTWaitForVerticalBlankEvent: period 16667700 (p99 17614000); post-1ms wait 15306600 (p99 15681900).
;;;;      - IDXGIOutput::WaitForVBlank: period 16672900 (p99 16776000).
;;;;      - DwmFlush: period 16673500 (p99 18454500).
;;;;      - CreateWaitableTimerExW(HIGH_RESOLUTION) 4.7 ms pacing lateness: 451100 (p99 989000).

(in-package :isel)

(defhostisa dx12
  :row ("XSPE_GPU" "dx12")
  :clock :monotonic
  :presents t
  :mode :fifo                                   ; sync interval 1 (:fifo); flip sync=0 (:mailbox); ALLOW_TEARING (:immediate)
  :resources ((queue :queue) (swapchain :surface :modes (:fifo :mailbox :immediate)) (image :slots 3)
              (fence :slots 3))
  :sources ((gpu :kind :fence)
            ;; :latch DWM-composed desktop's composition deadline (conservative 1.5 ms; DWM adds up to 1 extra
            ;; vblank when forced to compose); :latch-real unoccluded independent flip (Present->SyncQPCTime
            ;; 16523000 ns on 16666900 ns refresh: ~144 us + Present p99 ~391 us -> 500 us)
            (vblank :kind :periodic :latch 1500000 :latch-real 500000 :latch-real-verified t))
  ;; Copy-vs-direct present and vblank anchor choices (HOSTISA-CHOOSE).
  ;;   present: independent-flip (direct unoccluded scanout, 0 copies) < dwm-flip (DWM-composed flip, 0 copies,
  ;;            degrades latency/direct scanout) < blt-copy (legacy blt copy present, 1 copy, floor).
  ;;   tearing: allow-tearing (DXGI_PRESENT_ALLOW_TEARING) < vsync (sync interval 1, floor).
  ;;   anchor:  frame-stats (IDXGISwapChain::GetFrameStatistics vblank stamp) < d3dkmt-vblank
  ;;            (D3DKMTWaitForVerticalBlankEvent fallback, degrades) < pace (pacing-only timer, no vblank anchor, floor).
  ;;   wait:    waitable (FRAME_LATENCY_WAITABLE_OBJECT WaitForSingleObjectEx) < fence-poll (GetCompletedValue, polls, floor).
  :choices ((present (independent-flip :needs (:dxgi-flip :dxgi-independent-flip))
                     (dwm-flip :needs (:dxgi-flip) :degrades 1)
                     (blt-copy :copies 1))
            (tearing (allow-tearing :needs (:dxgi-flip :dxgi-allow-tearing))
                     (vsync :degrades 1))
            (anchor (frame-stats :needs (:dxgi-flip :dxgi-frame-stats))
                    (d3dkmt-vblank :needs (:d3dkmt-vblank) :degrades 1)
                    (pace :degrades 1 :polls 1))
            (wait (waitable :needs (:dxgi-flip :dxgi-waitable))
                  (fence-poll :polls 1)))
  :scanout (:source vblank :complete get-frame-statistics :poll poll-frame-stats
            :issue (execute-command-lists present-flip)))

;; Command list submission + fence signal at frame end (D3D12 flip windowed sync=1, RTX 4090)
(defhostcmd dx12 execute-command-lists
  :kind :issue :operands ((image :slot)) :reads (image) :writes (queue fence) :gives done
  :cost (:cpu 42500 :p99 76300))

;; Default flip-model present (DWM-composed windowed sync=1, DXGI_SWAP_EFFECT_FLIP_DISCARD)
(defhostcmd dx12 present-flip
  :kind :issue :operands ((image :slot) (sync-interval :u32)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:fifo :may-wait :queue) (:mailbox :never-waits t) (:immediate :never-waits t))
  :cost (:cpu 154700 :p99 382400))

;; DWM-composed windowed flip-model variants (sync=0 and waitable swapchain)
(defhostcmd dx12 present-flip-dwm
  :kind :issue :operands ((image :slot) (sync-interval :u32)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:fifo :may-wait :queue) (:mailbox :never-waits t))
  :cost (:cpu 154700 :p99 382400))

(defhostcmd dx12 present-flip-dwm-sync0
  :kind :issue :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:mailbox :never-waits t))
  :cost (:cpu 67700 :p99 186400))

;; Unoccluded borderless independent-flip (sync=1) and ALLOW_TEARING (sync=0)
(defhostcmd dx12 present-flip-independent
  :kind :issue :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:fifo :may-wait :queue))
  :cost (:cpu 139300 :p99 391200))

(defhostcmd dx12 present-flip-tearing
  :kind :issue :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:immediate :never-waits t))
  :cost (:cpu 144900 :p99 1247100))

;; Blt-model copy presents (D3D11 DXGI_SWAP_EFFECT_DISCARD / SEQUENTIAL: sync=1 blocks calling thread for vblank)
(defhostcmd dx12 present-blt-discard
  :kind :sync :on :vblank :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :holds (image :until acquired)
  :cost (:cpu 16449500 :p99 16967600))

(defhostcmd dx12 present-blt-sequential
  :kind :sync :on :vblank :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :holds (image :until acquired)
  :cost (:cpu 16428100 :p99 17141500))

(defhostcmd dx12 present-blt-immediate
  :kind :sync :on :cpu :operands ((image :slot)) :reads (image) :writes (queue swapchain)
  :holds (image :until acquired)
  :cost (:cpu 18100 :p99 157700))

;; Vblank stamp & latency synchronization
(defhostcmd dx12 get-frame-statistics
  :kind :wait :takes shown :on :vblank
  :after 9300 :p99 32000                         ; WaitForSingleObjectEx(waitable) wakeup overhead
  :cost (:cpu 1200 :p99 2000))                   ; IDXGISwapChain::GetFrameStatistics CPU call

(defhostcmd dx12 poll-frame-stats
  :kind :poll :takes shown
  :cost (:cpu 1200 :p99 2000))                   ; IDXGISwapChain::GetFrameStatistics non-blocking poll

(defhostcmd dx12 wait-waitable
  :kind :wait :takes acquired :on :vblank
  :cost (:cpu 9300 :p99 32000))                  ; DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT

;; Missing GetFrameStatistics fallbacks (no swapchain vblank anchor)
(defhostcmd dx12 wait-d3dkmt-vblank
  :kind :wait :on :vblank
  :cost (:cpu 15306600 :p99 15681900))           ; D3DKMTWaitForVerticalBlankEvent post-1ms wait

(defhostcmd dx12 wait-pace-timer
  :kind :wait :on :kernel
  :late 451100 :p99 989000)                      ; CreateWaitableTimerExW(HIGH_RESOLUTION) 4.7 ms pacing lateness
