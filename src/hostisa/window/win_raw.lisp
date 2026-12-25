;;;; win_raw.lisp - the win_raw window back end (XSPE_WINDOW_HOST=win_raw) as a command ISA: Win32 HWND, DXGI Flip Model, and D3DKMT vblank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, docs/window.md. tools/ctil/resolute/window/winwin.c on Win32 (CTIL_WINDOW_WIN_RAW):
;;;; - Pump thread owns HWND creation and GetMessage so DefWindowProc's modal move/size loop never stalls frames;
;;;;   win_pump on the run thread is a non-blocking drain.
;;;; - DXGI Flip Model (DXGI_SWAP_EFFECT_FLIP_DISCARD [DXGI-FLIP]): shared win_dxgi_create_swapchain /
;;;;   win_dxgi_swapchain hooks configure DXGI_SWAP_CHAIN_FLAG_FRAME_LATENCY_WAITABLE_OBJECT
;;;;   (SetMaximumFrameLatency(1) + GetFrameLatencyWaitableObject) and DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING
;;;;   (checked via IDXGIFactory5::CheckFeatureSupport(DXGI_FEATURE_PRESENT_ALLOW_TEARING)); completed presents
;;;;   stamp frame_vblank via IDXGISwapChain::GetFrameStatistics (SyncQPCTime in monotonic QPC ns, SyncRefreshCount).
;;;; - Picture-in-memory path: top-down 32-bit DIB section [W32-DIB] blitted with StretchBlt + GdiFlush, paced under
;;;;   FIFO by gdi32.dll D3DKMTWaitForVerticalBlankEvent [W32-D3DKMT] (with D3DKMTGetScanLine raster queries and
;;;;   DwmFlush fallback without fabricated stamps).
;;;;
;;;; Measured live on Windows 11 (10.0.26300, QPC 10 MHz, 3840 x 2160 @ 60 Hz, NVIDIA GeForce RTX 4090,
;;;; driver 621.01), 2026-12-25, medians and 99th percentiles in ns:
;;;; - win_pump (n=300):                                  median       0 (p99      100)
;;;; - win_pic_show StretchBlt+GdiFlush 320x240 (n=200):  median   40000 (p99  2373800)
;;;; - D3DKMTGetScanLine (n=300):                         median   14300 (p99    37000)
;;;; - D3DKMTWaitForVerticalBlankEvent period (n=60):     median 16667700 (p99 16757700)
;;;; - DXGI Flip Model (FLIP_DISCARD, 0x840 waitable+tearing, 320x240, 2 buffers):
;;;;   - WaitForSingleObjectEx(waitable) sync=1 (n=60):   median 16595200 (p99 16646300)
;;;;   - Present(1, 0) (n=60):                            median   69500 (p99   108400)
;;;;   - GetFrameStatistics (n=60):                       median    2100 (p99     3300)
;;;;   - Present(0, DXGI_PRESENT_ALLOW_TEARING) (n=200):  median   23100 (p99   134600)

(in-package :isel)

(defhostisa win-raw
  :row ("XSPE_WINDOW_HOST" "win_raw")
  :clock :monotonic
  :shows-picture t
  :resources ((hwnd :surface) (dib :surface) (swapchain :surface :modes (:fifo :mailbox :immediate)))
  :sources ((vblank :kind :periodic :latch 1500000 :latch-real 500000 :latch-real-verified t))
  ;; Choices for DXGI Flip Model presentation, tearing, frame-latency pacing, and kernel vblank anchoring:
  ;;   present: independent-flip (FLIP_DISCARD direct scanout, 0 DWM copies) < dwm-flip (DWM composed) < dib-blt (1 copy)
  ;;   tearing: allow-tearing (DXGI_PRESENT_ALLOW_TEARING) < vsync (sync=1)
  ;;   wait:    waitable (FRAME_LATENCY_WAITABLE_OBJECT, max latency 1) < poll
  ;;   vblank:  frame-stats (IDXGISwapChain::GetFrameStatistics) < d3dkmt-vblank (D3DKMTWaitForVerticalBlankEvent) < dwm-flush
  :choices ((present (independent-flip :needs (:dxgi-flip :dxgi-independent-flip))
                     (dwm-flip :needs (:dxgi-flip) :degrades 1)
                     (dib-blt :copies 1))
            (tearing (allow-tearing :needs (:dxgi-flip :dxgi-allow-tearing))
                     (vsync :degrades 1))
            (wait (waitable :needs (:dxgi-flip :dxgi-waitable))
                  (poll :polls 1))
            (vblank (frame-stats :needs (:dxgi-flip :dxgi-frame-stats))
                    (d3dkmt-vblank :needs (:d3dkmt-vblank) :degrades 1)
                    (dwm-flush :degrades 1)))
  :scanout (:source vblank :complete wait-vblank :poll pump-events :issue stretch-blt))

(defhostcmd win-raw stretch-blt
  :kind :sync :reads (dib) :writes (hwnd)
  :cost (:cpu 40000 :p99 2373800))             ; StretchBlt + GdiFlush 320x240, RTX 4090 live

(defhostcmd win-raw wait-vblank
  :kind :wait :on :vblank
  :after 14300 :p99 37000)                     ; D3DKMTWaitForVerticalBlankEvent + D3DKMTGetScanLine query

(defhostcmd win-raw get-scanline
  :kind :poll
  :cost (:cpu 14300 :p99 37000))               ; D3DKMTGetScanLine (n=300, RTX 4090 live)

(defhostcmd win-raw present-flip
  :kind :issue :writes (swapchain)
  :on-mode ((:fifo :may-wait :queue) (:mailbox :never-waits t) (:immediate :never-waits t))
  :cost (:cpu 69500 :p99 108400))              ; IDXGISwapChain::Present(1, 0), FLIP_DISCARD waitable+tearing

(defhostcmd win-raw present-tearing
  :kind :issue :writes (swapchain)
  :on-mode ((:immediate :never-waits t))
  :cost (:cpu 23100 :p99 134600))              ; IDXGISwapChain::Present(0, DXGI_PRESENT_ALLOW_TEARING)

(defhostcmd win-raw get-frame-stats
  :kind :poll
  :cost (:cpu 2100 :p99 3300))                 ; IDXGISwapChain::GetFrameStatistics (n=60, RTX 4090 live)

(defhostcmd win-raw pump-events
  :kind :poll
  :cost (:cpu 100 :p99 100))                   ; win_pump non-blocking drain (n=300, RTX 4090 live)
