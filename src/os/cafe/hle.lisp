;;;; hle.lisp - Cafe OS's calls that are implemented (svc.lisp), via declarative hooks and 8-byte sc;blr thunks [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each registered Cafe OS symbol gets a fixed thunk slot at (+ +hle-thunk-base+ (* id 8)):
;;;;   +0: 44000002h  (sc)
;;;;   +4: 4E800020h  (blr)
;;;; When Espresso executes sc inside [+hle-thunk-base+, +hle-thunk-base+ + +hle-thunk-size+),
;;;; the board's run loop calls (cafe-dispatch cpu id), clears ppu-exc and advances pc to +4 (blr)
;;;; so control returns cleanly to the caller with r3/r4 set.
;;;;
;;;; Unknown function imports (.fimport_*) get deduplicated named thunk slots in [+cafe-unk-base+,
;;;; +cafe-unk-base+ + +cafe-unk-max+) and log their symbol name once on first call at log level >= 1.
;;;;
;;;; DEFCAFE takes a call's prototype from its declaration and registers it on src/core/hook.lisp
;;;; (hook-declare-syscall, hook-layout, hook-ret-place, and define-swi-dispatch on :ppc32-eabi),
;;;; which generates both CAFE-LOOKUP-IMPORT and CAFE-DISPATCH.

(in-package :os.cafe)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cafe-fnv32-string (s)
    (let ((h #x811C9DC5))
      (dotimes (i (length s) h)
        (setq h (logand (* (logxor h (char-code (char s i))) #x01000193) #xFFFFFFFF))))))

;;; ---- what a board gives (src/sys/wiiu/cafehw.lisp) -------------------------------------------
;;; The screen is 0 (the TV) or 1 (the GamePad). The TV's format is 0 (RGBA8888) or 1 (RGB565).

(declaim (notinline cafe-hw-read8 cafe-hw-write8 cafe-hw-read32 cafe-hw-write32 cafe-hw-backing cafe-hw-flat-ram-p
                    cafe-hw-mem-base cafe-hw-mem-size cafe-hw-exit
                    cafe-hw-fb cafe-hw-fb-width cafe-hw-fb-height cafe-hw-fb-stride cafe-hw-set-fb
                    cafe-hw-set-screen-buffer cafe-hw-set-tv-size cafe-hw-set-tv-format cafe-hw-set-enable
                    cafe-hw-flip cafe-hw-vsync cafe-hw-swap-count cafe-hw-flip-count cafe-hw-vbl-count
                    cafe-hw-advance-tb
                    cafe-hw-pad-hold cafe-hw-pad-axis
                    cafe-hw-gx2-clear-color cafe-hw-gx2-clear-depth cafe-hw-gx2-draw cafe-hw-gx2-draw-indexed
                    cafe-hw-gx2-copy-scanbuf cafe-hw-gx2-copy-surface
                    cafe-hw-disc-find cafe-hw-disc-size cafe-hw-disc-read))

(defun cafe-hw-read8 (ea)
  "the byte at effective address EA"
  (declare (ignorable ea))
  (error "CAFE-HW-READ8: the board defines none"))

(defun cafe-hw-write8 (ea v)
  "write the byte V at effective address EA"
  (declare (ignorable ea v))
  (error "CAFE-HW-WRITE8: the board defines none"))

(defun cafe-hw-read32 (ea)
  "the word at effective address EA"
  (declare (ignorable ea))
  (error "CAFE-HW-READ32: the board defines none"))

(defun cafe-hw-write32 (ea v)
  "write the word V at effective address EA"
  (declare (ignorable ea v))
  (error "CAFE-HW-WRITE32: the board defines none"))

(defun cafe-hw-backing (addr)
  "the backing address of guest RAM at ADDR, or #xFFFFFFFF"
  (declare (ignorable addr))
  (error "CAFE-HW-BACKING: the board defines none"))

(defun cafe-hw-flat-ram-p (a0 a1)
  "1 when data translation is off and backing-RAM range [A0, A1] lies in one flat non-code RAM region"
  (declare (type u32 a0 a1) (ignorable a0 a1))
  0)

(defun cafe-hw-mem-base (kind)
  "the guest base address of arena KIND (1: MEM1, 2: MEM2, 8: MEM0/FG)"
  (declare (ignorable kind))
  (error "CAFE-HW-MEM-BASE: the board defines none"))

(defun cafe-hw-mem-size (kind)
  "the size in bytes of arena KIND (1: MEM1, 2: MEM2, 8: MEM0/FG)"
  (declare (ignorable kind))
  (error "CAFE-HW-MEM-SIZE: the board defines none"))

(defun cafe-hw-exit (code)
  "the program is over with status CODE"
  (declare (ignorable code))
  (error "CAFE-HW-EXIT: the board defines none"))

(defun cafe-hw-fb (disp)
  "the scan-out address of screen DISP"
  (declare (ignorable disp))
  (error "CAFE-HW-FB: the board defines none"))

(defun cafe-hw-fb-width (disp)
  "the width of screen DISP"
  (declare (ignorable disp))
  (error "CAFE-HW-FB-WIDTH: the board defines none"))

(defun cafe-hw-fb-height (disp)
  "the height of screen DISP"
  (declare (ignorable disp))
  (error "CAFE-HW-FB-HEIGHT: the board defines none"))

(defun cafe-hw-fb-stride (disp)
  "the stride of screen DISP, in pixels"
  (declare (ignorable disp))
  (error "CAFE-HW-FB-STRIDE: the board defines none"))

(defun cafe-hw-set-fb (disp addr)
  "set the scan-out address of screen DISP"
  (declare (ignorable disp addr))
  (error "CAFE-HW-SET-FB: the board defines none"))

(defun cafe-hw-set-screen-buffer (disp addr)
  "set screen DISP's OSScreen buffer: the TV's is RGBA8888"
  (declare (ignorable disp addr))
  (error "CAFE-HW-SET-SCREEN-BUFFER: the board defines none"))

(defun cafe-hw-set-tv-size (w h)
  "set the TV's width, height and stride"
  (declare (ignorable w h))
  (error "CAFE-HW-SET-TV-SIZE: the board defines none"))

(defun cafe-hw-set-tv-format (fmt)
  "set the TV's format"
  (declare (ignorable fmt))
  (error "CAFE-HW-SET-TV-FORMAT: the board defines none"))

(defun cafe-hw-set-enable (disp on)
  "turn screen DISP on (1) or off (0)"
  (declare (ignorable disp on))
  (error "CAFE-HW-SET-ENABLE: the board defines none"))

(defun cafe-hw-gx2-clear-color (cb r g b a)
  "optional board GPU hook: clear GX2ColorBuffer CB with f32 bits (R G B A)"
  (declare (type u32 cb r g b a) (ignorable cb r g b a))
  nil)

(defun cafe-hw-gx2-clear-depth (db depth stencil flags)
  "optional board GPU hook: clear GX2DepthBuffer DB with f32 bits DEPTH, STENCIL, FLAGS"
  (declare (type u32 db depth stencil flags) (ignorable db depth stencil flags))
  nil)

(defun cafe-hw-gx2-draw (mode count offset instances)
  "optional board GPU hook: execute non-indexed GX2 draw"
  (declare (type u32 mode count offset instances) (ignorable mode count offset instances))
  nil)

(defun cafe-hw-gx2-draw-indexed (mode count idx-type indices offset instances)
  "optional board GPU hook: execute indexed GX2 draw"
  (declare (type u32 mode count idx-type indices offset instances)
           (ignorable mode count idx-type indices offset instances))
  nil)

(defun cafe-hw-gx2-copy-scanbuf (cb target)
  "optional board GPU hook: present GX2ColorBuffer CB to scan TARGET -> 1 if handled, 0 for CPU fallback"
  (declare (type u32 cb target) (ignorable cb target))
  0)

(defun cafe-hw-gx2-copy-surface (src src-lvl src-slice dst dst-lvl dst-slice)
  "optional board GPU hook: GPU-side surface copy -> 1 if handled, 0 for CPU fallback"
  (declare (type u32 src src-lvl src-slice dst dst-lvl dst-slice)
           (ignorable src src-lvl src-slice dst dst-lvl dst-slice))
  0)

(defun cafe-hw-disc-find (rel-ea rel-len)
  "optional board disc-FS hook: look up relative /vol/content path -> entry index >= 0 or -1"
  (declare (type u32 rel-ea rel-len) (ignorable rel-ea rel-len))
  -1)

(defun cafe-hw-disc-size (entry-idx)
  "optional board disc-FS hook: byte size of disc entry ENTRY-IDX"
  (declare (type u32 entry-idx) (ignorable entry-idx))
  0)

(defun cafe-hw-disc-read (entry-idx off dst-ea len)
  "optional board disc-FS hook: read LEN bytes from ENTRY-IDX at OFF into backing DST-EA -> bytes read"
  (declare (type u32 entry-idx dst-ea len) (type u64 off) (ignorable entry-idx off dst-ea len))
  0)

(defun cafe-hw-flip ()
  "count a swap and a flip, raise the vblank and end the frame"
  (error "CAFE-HW-FLIP: the board defines none"))

(defun cafe-hw-vsync ()
  "raise the vblank"
  (error "CAFE-HW-VSYNC: the board defines none"))

(defun cafe-hw-swap-count ()
  "the swaps so far"
  (error "CAFE-HW-SWAP-COUNT: the board defines none"))

(defun cafe-hw-advance-tb (target-tb)
  "advance the board clock to timebase TARGET-TB when all Cafe OS threads are waiting"
  (declare (type u64 target-tb) (ignorable target-tb))
  nil)

(defun cafe-hw-flip-count ()
  "the flips so far"
  (error "CAFE-HW-FLIP-COUNT: the board defines none"))

(defun cafe-hw-vbl-count ()
  "the vblanks so far"
  (error "CAFE-HW-VBL-COUNT: the board defines none"))

(defun cafe-hw-pad-hold ()
  "the GamePad's held buttons"
  (error "CAFE-HW-PAD-HOLD: the board defines none"))

(defun cafe-hw-pad-axis (idx)
  "the GamePad's analog stick axis IDX (0=LX, 1=LY, 2=RX, 3=RY) as s32 in [-32768, 32767] (+X right, +Y up)"
  (declare (type u32 idx) (ignore idx))
  0)

;;; ---- Cafe OS HLE memory layout inside +hle-data-base+ (32 KiB) [WUT] ------------------------

(defconstant +heap-start+ #x12000000)
(defconstant +heap-end+ (if (< (build-value :mem-size #x100000000) #x50000000) #x14000000 #x4E000000))

(defconstant +cafe-sysinfo-addr+    +hle-data-base+)                 ; 0x0000..0x001F OSSystemInfo (32 B)
(defconstant +cafe-exp-funcs-addr+  (+ +hle-data-base+ #x0020))      ; 0x0020..0x0027 MEMAllocatorFunctions (Exp)
(defconstant +cafe-frm-funcs-addr+  (+ +hle-data-base+ #x0028))      ; 0x0028..0x002F MEMAllocatorFunctions (Frm)
(defconstant +cafe-threads-base+    (+ +hle-data-base+ #x0040))      ; 0x0040..0x141F 3 x OSThread (0x6A0 B each)
(defconstant +cafe-thread-size+     #x06A0)
(defconstant +cafe-base-mem1-heap+  (+ +hle-data-base+ #x1440))      ; 32 B ExpHeap header for MEM_BASE_HEAP_MEM1
(defconstant +cafe-base-mem2-heap+  (+ +hle-data-base+ #x1460))      ; 32 B ExpHeap header for MEM_BASE_HEAP_MEM2
(defconstant +cafe-base-fg-heap+    (+ +hle-data-base+ #x1480))      ; 32 B ExpHeap header for MEM_BASE_HEAP_FG
(defconstant +cafe-data-alloc-base+ (+ +hle-data-base+ #x1500))      ; .dimport_* dynamic slots
(defconstant +cafe-data-end+        (+ +hle-data-base+ #x4000))      ; 0x4000..0x6FFF AX voices (96*0x80), 0x7000..0x7FFF fs.lisp scratch
(defconstant +cafe-data-max+        256)
(defconstant +cafe-unk-name-stride+ 48)

;; Heap header magic words and struct tags [WUT] (+os-thread-tag+ is in thread.lisp)
(defconstant +mem-exp-magic+  #x45585048) ; "EXPH"
(defconstant +mem-frm-magic+  #x46524D48) ; "FRMH"
(defconstant +os-event-tag+   #x65566E54) ; "eVnT"
(defconstant +os-sema-tag+    #x73506852) ; "sPhR"
(defconstant +os-msgq-tag+    #x6D536751) ; "mSgQ"
(defconstant +os-mutex-tag+   #x6D557458) ; "mUtX"
(defconstant +os-cond-tag+    #x634E6456) ; "cNdV"

(declaim (type u32 *cafe-calls* *cafe-unk-calls* *os-report-len* *heap-ptr*
               *cafe-data-cursor* *cafe-data-count* *cafe-unk-count*
               *cafe-base-mem1* *cafe-base-mem2* *cafe-base-fg*
               *cafe-tls-init-addr* *cafe-tls-init-size*
               *cafe-overlay-enabled* *cafe-overlay-base* *cafe-overlay-size*
               *gx2-swap-interval* *gx2-ctx-state* *fs-inited* *cafe-home-menu-enabled*
               *lc-dma-enabled* *lc-alloc-cursor* *vpad-prev-hold*)
         (type (simple-array (unsigned-byte 8) (1024)) *os-report-buf*)
         (type (simple-array (unsigned-byte 32) (256)) *cafe-data-hashes* *cafe-data-addrs*)
         (type (simple-array (unsigned-byte 32) (640)) *cafe-unk-hashes*)
         (type (simple-array (unsigned-byte 8) (640)) *cafe-unk-lens* *cafe-unk-seen*)
         (type (simple-array (unsigned-byte 8) (30720)) *cafe-unk-names*)
         (type (simple-array (unsigned-byte 32) (8)) *gx2-ev-cb* *gx2-ev-ud*)
         (type (simple-array (unsigned-byte 32) (384)) *cafe-id-counts*))
(defparameter *cafe-calls* 0)
(defparameter *cafe-unk-calls* 0)
(defparameter *os-report-len* 0)
(defparameter *os-report-buf* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *heap-ptr* +heap-start+)
(defparameter *cafe-data-cursor* +cafe-data-alloc-base+)
(defparameter *cafe-data-count* 0)
(defparameter *cafe-data-hashes* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cafe-data-addrs* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cafe-unk-count* 0)
(defparameter *cafe-unk-hashes* (make-array 640 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cafe-unk-lens* (make-array 640 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cafe-unk-seen* (make-array 640 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cafe-unk-names* (make-array 30720 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cafe-base-mem1* +cafe-base-mem1-heap+)
(defparameter *cafe-base-mem2* +cafe-base-mem2-heap+)
(defparameter *cafe-base-fg* +cafe-base-fg-heap+)
(defparameter *cafe-tls-init-addr* 0)
(defparameter *cafe-tls-init-size* 0)
(defparameter *cafe-overlay-enabled* 0)
(defparameter *cafe-overlay-base* 0)
(defparameter *cafe-overlay-size* 0)
(defparameter *gx2-swap-interval* 1)
(defparameter *gx2-ctx-state* 0)
(defparameter *fs-inited* 0)
(defparameter *cafe-home-menu-enabled* 1)
(defparameter *lc-dma-enabled* 0)
(defparameter *lc-alloc-cursor* 0)
(defparameter *vpad-prev-hold* 0)
(defparameter *gx2-ev-cb* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-ev-ud* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cafe-id-counts* (make-array 384 :element-type '(unsigned-byte 32) :initial-element 0))

(defun cafe-install-thunk (id)
  "Write one 8-byte (sc; blr) thunk at slot ID."
  (declare (type u32 id))
  (let ((a (cafe-thunk-addr id)))
    (declare (type u32 a))
    (mem-write 32 a #x44000002)        ; sc
    (mem-write 32 (+ a 4) #x4E800020)) ; blr
  nil)

(defun cafe-install-thunks ()
  "Populate 8-byte (sc; blr) stubs at +hle-thunk-base+ for all declared Cafe OS IDs."
  (dotimes (i +cafe-max-id+)
    (cafe-install-thunk i))
  nil)

(defun cafe-thread-addr (core)
  "Guest OSThread* address for Espresso CORE (0..2)."
  (declare (type u32 core))
  (let ((c (if (< core 3) core 1)))
    (declare (type u32 c))
    (wrap 32 (+ +cafe-threads-base+ (* c +cafe-thread-size+)))))

(defun cafe-init-heap-header (hdr magic start end flags)
  "Initialise a 32-byte Cafe OS heap header at guest backing address HDR."
  (declare (type u32 hdr magic start end flags))
  (cafe-hw-write32 hdr magic)
  (cafe-hw-write32 (wrap 32 (+ hdr 4)) start)
  (cafe-hw-write32 (wrap 32 (+ hdr 8)) end)
  (cafe-hw-write32 (wrap 32 (+ hdr 12)) start) ; head cursor
  (cafe-hw-write32 (wrap 32 (+ hdr 16)) end)   ; tail cursor
  (cafe-hw-write32 (wrap 32 (+ hdr 20)) 0)     ; last-alloc ptr
  (cafe-hw-write32 (wrap 32 (+ hdr 24)) 0)     ; last-alloc size
  (cafe-hw-write32 (wrap 32 (+ hdr 28)) flags)
  nil)

(defun cafe-init-system-structs ()
  "Populate OSSystemInfo, MEMAllocatorFunctions, per-core OSThread and base heaps in +hle-data-base+ [WUT]."
  ;; OSSystemInfo (0x20 bytes at +cafe-sysinfo-addr+)
  (mem-write 32 +cafe-sysinfo-addr+ 248625000)              ; +0x00 busClockSpeed
  (mem-write 32 (+ +cafe-sysinfo-addr+ 4) 1243125000)       ; +0x04 coreClockSpeed
  (mem-write 32 (+ +cafe-sysinfo-addr+ 8) 0)                ; +0x08 baseTime hi
  (mem-write 32 (+ +cafe-sysinfo-addr+ 12) 0)               ; +0x0C baseTime lo
  (mem-write 32 (+ +cafe-sysinfo-addr+ 16) #x00080000)      ; +0x10 l2CacheSize[0] = 512 KiB
  (mem-write 32 (+ +cafe-sysinfo-addr+ 20) #x00200000)      ; +0x14 l2CacheSize[1] = 2 MiB
  (mem-write 32 (+ +cafe-sysinfo-addr+ 24) #x00080000)      ; +0x18 l2CacheSize[2] = 512 KiB
  (mem-write 32 (+ +cafe-sysinfo-addr+ 28) 5)               ; +0x1C coreClockRatio
  ;; MEMAllocatorFunctions vtables (both delegate to MEMAllocFromAllocator / MEMFreeToAllocator)
  (let ((afn (cafe-thunk-addr +cafe-mem-alloc-from-allocator+))
        (ffn (cafe-thunk-addr +cafe-mem-free-to-allocator+)))
    (declare (type u32 afn ffn))
    (mem-write 32 +cafe-exp-funcs-addr+ afn)
    (mem-write 32 (+ +cafe-exp-funcs-addr+ 4) ffn)
    (mem-write 32 +cafe-frm-funcs-addr+ afn)
    (mem-write 32 (+ +cafe-frm-funcs-addr+ 4) ffn))
  ;; Per-core OSThread structs (0x6A0 bytes each, offsets verified against [WUT] coreinit/thread.h)
  (dotimes (c 3)
    (let ((th (cafe-thread-addr c))
          (stk-top (wrap 32 (- #x10FF0000 (* c #x40000)))))
      (declare (type u32 th stk-top))
      (mem-write 32 (+ th #x320) +os-thread-tag+)
      (mem-write 8 (+ th #x324) 2)                          ; OS_THREAD_STATE_RUNNING
      (mem-write 8 (+ th #x325) (ash 1 c))                  ; affinity attr bit
      (mem-write 16 (+ th #x326) c)                         ; id
      (mem-write 32 (+ th #x32C) 16)                        ; priority
      (mem-write 32 (+ th #x330) 16)                        ; basePriority
      (mem-write 32 (+ th #x394) stk-top)                   ; stackStart (high end)
      (mem-write 32 (+ th #x398) (wrap 32 (- stk-top #x40000))) ; stackEnd (low end)
      (mem-write 32 (+ th #x5BC) 2)))                       ; OS_THREAD_TYPE_APP
  ;; Base heaps: MEM1, MEM2 (starting at +heap-start+), FG/MEM0
  (let ((m1b (cafe-hw-mem-base 1))
        (m1s (cafe-hw-mem-size 1))
        (fgb (cafe-hw-mem-base 8))
        (fgs (cafe-hw-mem-size 8)))
    (declare (type u32 m1b m1s fgb fgs))
    (cafe-init-heap-header +cafe-base-mem1-heap+ +mem-exp-magic+ m1b (wrap 32 (+ m1b m1s)) 0)
    (cafe-init-heap-header +cafe-base-mem2-heap+ +mem-exp-magic+ +heap-start+ +heap-end+ 0)
    (cafe-init-heap-header +cafe-base-fg-heap+ +mem-exp-magic+ fgb (wrap 32 (+ fgb fgs)) 0))
  (setq *cafe-base-mem1* +cafe-base-mem1-heap+
        *cafe-base-mem2* +cafe-base-mem2-heap+
        *cafe-base-fg* +cafe-base-fg-heap+)
  nil)

(defun cafe-set-tls-template (addr size)
  "Record initialized TLS template (.thrdata/.tdata) guest address ADDR and SIZE."
  (declare (type u32 addr size))
  (setq *cafe-tls-init-addr* addr *cafe-tls-init-size* size)
  nil)

(defun cafe-reset ()
  (setq *cafe-calls* 0 *cafe-unk-calls* 0 *os-report-len* 0 *heap-ptr* +heap-start+
        *cafe-data-cursor* +cafe-data-alloc-base+ *cafe-data-count* 0
        *cafe-unk-count* 0 *cafe-tls-init-addr* 0 *cafe-tls-init-size* 0
        *cafe-overlay-enabled* 0 *cafe-overlay-base* 0 *cafe-overlay-size* 0
        *gx2-swap-interval* 1 *gx2-ctx-state* 0 *fs-inited* 0 *cafe-home-menu-enabled* 1
        *lc-dma-enabled* 0 *lc-alloc-cursor* 0 *vpad-prev-hold* 0)
  (dotimes (i 8) (setf (aref *gx2-ev-cb* i) 0 (aref *gx2-ev-ud* i) 0))
  (dotimes (i +cafe-max-id+) (setf (aref *cafe-id-counts* i) 0))
  (dotimes (i 1024) (setf (aref *os-report-buf* i) 0))
  (dotimes (i +cafe-data-max+)
    (setf (aref *cafe-data-hashes* i) 0 (aref *cafe-data-addrs* i) 0))
  (dotimes (i +cafe-unk-max+)
    (setf (aref *cafe-unk-hashes* i) 0 (aref *cafe-unk-lens* i) 0 (aref *cafe-unk-seen* i) 0))
  (dotimes (i #x2000)
    (mem-write 32 (wrap 32 (+ +hle-data-base+ (* i 4))) 0))
  (cafe-install-thunks)
  (cafe-init-system-structs)
  (cafe-fs-reset)
  (cafe-gx2-reset)
  (cafe-ax-reset)
  (cafe-sched-reset (cafe-thread-addr 1))
  nil)

(defun cafe-fnv32-guest (addr)
  "32-bit FNV-1a hash of NUL-terminated ASCII string at guest backing address ADDR."
  (declare (type u32 addr))
  (let ((h #x811C9DC5) (p addr) (n 0))
    (declare (type u32 h p n))
    (loop
      (let ((b (mem-read 8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 128)) (return h))
        (setq h (wrap 32 (* (logxor h b) #x01000193))
              p (wrap 32 (1+ p))
              n (1+ n))))))

(defun cafe-register-unknown-import (name-backing-addr)
  "Assign a deduplicated thunk slot (>= +cafe-unk-base+) and save the symbol name for first-call logging."
  (declare (type u32 name-backing-addr))
  (let ((h (cafe-fnv32-guest name-backing-addr)))
    (declare (type u32 h))
    (dotimes (i *cafe-unk-count*)
      (when (= (aref *cafe-unk-hashes* i) h)
        (return-from cafe-register-unknown-import (cafe-thunk-addr (+ +cafe-unk-base+ i)))))
    (if (>= *cafe-unk-count* +cafe-unk-max+)
        (cafe-thunk-addr +cafe-unknown-stub+)
        (let* ((slot *cafe-unk-count*)
               (id (+ +cafe-unk-base+ slot))
               (off (* slot +cafe-unk-name-stride+))
               (len 0))
          (declare (type u32 slot id off len))
          (loop while (< len +cafe-unk-name-stride+) do
            (let ((b (mem-read 8 (wrap 32 (+ name-backing-addr len)))))
              (declare (type u8 b))
              (when (= b 0) (return))
              (setf (aref *cafe-unk-names* (+ off len)) b)
              (setq len (1+ len))))
          (setf (aref *cafe-unk-hashes* slot) h
                (aref *cafe-unk-lens* slot) len
                (aref *cafe-unk-seen* slot) 0
                *cafe-unk-count* (1+ slot))
          (cafe-install-thunk id)
          (cafe-thunk-addr id)))))

(defun cafe-note-unknown-call (id)
  "Log an unimplemented Cafe OS import name once at log level >= 1 and count it."
  (declare (type u32 id))
  (setq *cafe-unk-calls* (+ *cafe-unk-calls* 1))
  (when (and (>= id +cafe-unk-base+) (< id (+ +cafe-unk-base+ *cafe-unk-count*)))
    (let ((slot (- id +cafe-unk-base+)))
      (declare (type u32 slot))
      (when (= (aref *cafe-unk-seen* slot) 0)
        (setf (aref *cafe-unk-seen* slot) 1)
        (when (>= *fmt-verbose* 1)
          (say-on 1 "cafe: unimplemented ")
          (let ((off (* slot +cafe-unk-name-stride+))
                (len (aref *cafe-unk-lens* slot)))
            (declare (type u32 off len))
            (dotimes (i len)
              (host-write-char (aref *cafe-unk-names* (+ off i)))))
          (host-newline)))))
  nil)

;;; ---- HLE helpers (heaps, memory ops, reporting, OSScreen) -----------------------------------

(defun cafe-heap-alloc (heap size align-u32)
  "Allocate SIZE bytes with signed alignment ALIGN-U32 from Cafe OS heap at HEAP (>0 head, <0 tail)."
  (declare (type u32 heap size align-u32))
  (when (= heap 0) (return-from cafe-heap-alloc 0))
  (let* ((head (cafe-hw-read32 (wrap 32 (+ heap 12))))
         (tail (cafe-hw-read32 (wrap 32 (+ heap 16))))
         (sz (if (> size 0) size 4))
         (sa (sext 32 align-u32)))
    (declare (type u32 head tail sz) (type (signed-byte 32) sa))
    (if (< sa 0)
        (let* ((mag (wrap 32 (- 0 sa)))
               (al (if (and (> mag 0) (= (logand mag (1- mag)) 0)) mag 4)))
          (declare (type u32 mag al))
          (if (or (< tail head) (< (- tail head) sz))
              0
              (let ((p (logand (wrap 32 (- tail sz)) (lognot (1- al)))))
                (declare (type u32 p))
                (if (< p head)
                    0
                    (progn
                      (cafe-hw-write32 (wrap 32 (+ heap 16)) p)
                      p)))))
        (let* ((al (if (and (> sa 0) (= (logand sa (1- sa)) 0)) (wrap 32 sa) 4))
               (p64 (logand (+ (the u64 head) (1- al)) (lognot (the u64 (1- al)))))
               (end64 (+ p64 sz)))
          (declare (type u32 al) (type u64 p64 end64))
          (if (> end64 (the u64 tail))
              0
              (let ((p (wrap 32 p64))
                    (nxt (wrap 32 end64)))
                (declare (type u32 p nxt))
                (cafe-hw-write32 (wrap 32 (+ heap 12)) nxt)
                (cafe-hw-write32 (wrap 32 (+ heap 20)) p)
                (cafe-hw-write32 (wrap 32 (+ heap 24)) sz)
                (when (= heap +cafe-base-mem2-heap+)
                  (setq *heap-ptr* nxt))
                p))))))

(defun cafe-heap-free (heap ptr)
  "Reclaim PTR when it is the most recent head allocation of HEAP."
  (declare (type u32 heap ptr))
  (when (and (/= heap 0) (/= ptr 0))
    (let ((last (cafe-hw-read32 (wrap 32 (+ heap 20)))))
      (declare (type u32 last))
      (when (= ptr last)
        (cafe-hw-write32 (wrap 32 (+ heap 12)) ptr)
        (cafe-hw-write32 (wrap 32 (+ heap 20)) 0)
        (cafe-hw-write32 (wrap 32 (+ heap 24)) 0)
        (when (= heap +cafe-base-mem2-heap+)
          (setq *heap-ptr* ptr)))))
  nil)

(defun cafe-heap-allocatable (heap align-u32)
  "Largest block allocatable from HEAP at alignment ALIGN-U32."
  (declare (type u32 heap align-u32))
  (when (= heap 0) (return-from cafe-heap-allocatable 0))
  (let* ((head (cafe-hw-read32 (wrap 32 (+ heap 12))))
         (tail (cafe-hw-read32 (wrap 32 (+ heap 16))))
         (sa (sext 32 align-u32))
         (mag (if (< sa 0) (wrap 32 (- 0 sa)) (wrap 32 sa)))
         (al (if (and (> mag 0) (= (logand mag (1- mag)) 0)) mag 4))
         (p64 (logand (+ (the u64 head) (1- al)) (lognot (the u64 (1- al))))))
    (declare (type u32 head tail mag al) (type (signed-byte 32) sa) (type u64 p64))
    (if (>= p64 (the u64 tail)) 0 (wrap 32 (- (the u64 tail) p64)))))

(defun cafe-heap-total-free (heap)
  (declare (type u32 heap))
  (when (= heap 0) (return-from cafe-heap-total-free 0))
  (let ((head (cafe-hw-read32 (wrap 32 (+ heap 12))))
        (tail (cafe-hw-read32 (wrap 32 (+ heap 16)))))
    (declare (type u32 head tail))
    (if (>= head tail) 0 (wrap 32 (- tail head)))))

(defun cafe-alloc (size align)
  "Allocate from the default MEM2 base heap (default align 64 when ALIGN is 0)."
  (declare (type u32 size align))
  (cafe-heap-alloc *cafe-base-mem2* size (if (= align 0) 64 align)))

(defun cafe-flat-ram-span-p (a0 a1)
  "1 when data translation is off and backing RAM range [A0, A1] lies inside one flat non-code RAM region, else 0."
  (declare (type u32 a0 a1))
  (if (and (<= a0 a1) (= (cafe-hw-flat-ram-p a0 a1) 1)) 1 0))

(defun cafe-mem-move (dst src size)
  "Overlap-safe copy from guest SRC to DST, using 64-bit flat backing RAM words when contiguous."
  (declare (type u32 dst src size))
  (when (and (/= dst src) (> size 0))
    (when (and (>= size 8)
               (< (+ (the u64 dst) (the u64 size)) #x100000000)
               (< (+ (the u64 src) (the u64 size)) #x100000000))
      (let* ((last (1- size))
             (d0 (cafe-hw-backing dst))
             (d1 (if (/= d0 #xFFFFFFFF) (cafe-hw-backing (wrap 32 (+ dst last))) #xFFFFFFFF))
             (s0 (if (/= d1 #xFFFFFFFF) (cafe-hw-backing src) #xFFFFFFFF))
             (s1 (if (/= s0 #xFFFFFFFF) (cafe-hw-backing (wrap 32 (+ src last))) #xFFFFFFFF)))
        (declare (type u32 last d0 d1 s0 s1))
        (when (and (/= d0 #xFFFFFFFF) (/= d1 #xFFFFFFFF)
                   (/= s0 #xFFFFFFFF) (/= s1 #xFFFFFFFF)
                   (= (cafe-flat-ram-span-p d0 d1) 1)
                   (= (cafe-flat-ram-span-p s0 s1) 1)
                   (= (wrap 32 (- d1 d0)) last)
                   (= (wrap 32 (- s1 s0)) last))
          (if (and (> d0 s0) (<= d0 s1))
              (let ((i size))
                (declare (type u32 i))
                (loop while (>= i 8) do
                  (setq i (- i 8))
                  (mem-write 64 (+ d0 i) (mem-read 64 (+ s0 i))))
                (loop while (> i 0) do
                  (setq i (1- i))
                  (mem-write 8 (+ d0 i) (mem-read 8 (+ s0 i)))))
              (let ((i 0))
                (declare (type u32 i))
                (loop while (<= (+ i 8) size) do
                  (mem-write 64 (+ d0 i) (mem-read 64 (+ s0 i)))
                  (setq i (+ i 8)))
                (loop while (< i size) do
                  (mem-write 8 (+ d0 i) (mem-read 8 (+ s0 i)))
                  (setq i (1+ i)))))
          (return-from cafe-mem-move dst))))
    (if (and (> dst src) (< dst (wrap 32 (+ src size))))
        (let ((i size))
          (declare (type u32 i))
          (loop while (> i 0) do
            (setq i (1- i))
            (cafe-hw-write8 (wrap 32 (+ dst i)) (cafe-hw-read8 (wrap 32 (+ src i))))))
        (dotimes (i size)
          (cafe-hw-write8 (wrap 32 (+ dst i)) (cafe-hw-read8 (wrap 32 (+ src i)))))))
  dst)

(defun cafe-mem-set (dst val size)
  "Fill SIZE guest bytes at DST with low 8 bits of VAL, using 64-bit flat backing RAM words when contiguous."
  (declare (type u32 dst val size))
  (let ((b (ldb (byte 8 0) val)))
    (declare (type u8 b))
    (when (and (>= size 8) (< (+ (the u64 dst) (the u64 size)) #x100000000))
      (let* ((last (1- size))
             (d0 (cafe-hw-backing dst))
             (d1 (if (/= d0 #xFFFFFFFF) (cafe-hw-backing (wrap 32 (+ dst last))) #xFFFFFFFF)))
        (declare (type u32 last d0 d1))
        (when (and (/= d0 #xFFFFFFFF) (/= d1 #xFFFFFFFF)
                   (= (cafe-flat-ram-span-p d0 d1) 1)
                   (= (wrap 32 (- d1 d0)) last))
          (let ((w64 (wrap 64 (* (the u64 b) #x0101010101010101)))
                (i 0))
            (declare (type u64 w64) (type u32 i))
            (loop while (<= (+ i 8) size) do
              (mem-write 64 (+ d0 i) w64)
              (setq i (+ i 8)))
            (loop while (< i size) do
              (mem-write 8 (+ d0 i) b)
              (setq i (1+ i))))
          (return-from cafe-mem-set dst))))
    (dotimes (i size)
      (cafe-hw-write8 (wrap 32 (+ dst i)) b)))
  dst)

(defun cafe-capture-report (ea)
  "Copy NUL-terminated message from guest EA into *os-report-buf*."
  (declare (type u32 ea))
  (let ((p ea) (n 0))
    (declare (type u32 p n))
    (loop
      (let ((b (cafe-hw-read8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 256)) (return))
        (when (< *os-report-len* 1024)
          (setf (aref *os-report-buf* *os-report-len*) b)
          (setq *os-report-len* (+ *os-report-len* 1)))
        (setq p (wrap 32 (1+ p)) n (1+ n)))))
  nil)

(defun cafe-screen-clear (disp colour)
  (declare (type u32 disp colour))
  (let* ((fb (cafe-hw-fb disp))
         (w (cafe-hw-fb-width disp))
         (h (cafe-hw-fb-height disp))
         (stride (cafe-hw-fb-stride disp))
         (ba (cafe-hw-backing fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF))
      (dotimes (y h)
        (let ((row (+ ba (* y stride 4))))
          (declare (type u32 row))
          (dotimes (x w)
            (mem-write 32 (wrap 32 (+ row (* x 4))) colour))))))
  nil)

(defun cafe-screen-put-pixel (disp x y colour)
  (declare (type u32 disp x y colour))
  (let* ((fb (cafe-hw-fb disp))
         (w (cafe-hw-fb-width disp))
         (h (cafe-hw-fb-height disp))
         (stride (cafe-hw-fb-stride disp))
         (ba (cafe-hw-backing fb)))
    (declare (type u32 fb w h stride ba))
    (when (and (/= fb 0) (/= ba #xFFFFFFFF) (< x w) (< y h))
      (mem-write 32 (wrap 32 (+ ba (* (+ x (* y stride)) 4))) colour)))
  nil)

;;; ---- declarative Cafe OS HLE hooks (src/core/hook.lisp) ------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cafe-outcomes* '(:go :ended)
    "the outcomes a Cafe OS HLE hook's body may have, :go its normal return")
  (defvar *cafe-imports* nil
    "((fnv32-hash . id) ...) collected by DEFCAFE for CAFE-LOOKUP-IMPORT")

  (defun cafe-handler-sym (id)
    (intern (format nil "CAFE/ID-~2,'0D" id) :os.cafe))

  (defun cafe-arg-form (place)
    "Turn a :ppc32-eabi HOOK-LAYOUT PLACE into an Espresso guest-state read form."
    (ecase (first place)
      (:r `(wrap 32 (aref (ppu-gpr cpu) ,(+ 3 (second place)))))
      (:rr `(logior (ash (wrap 32 (aref (ppu-gpr cpu) ,(+ 3 (second place)))) 32)
                    (wrap 32 (aref (ppu-gpr cpu) ,(+ 4 (second place))))))
      (:stack `(cafe-hw-read32 (wrap 32 (+ (wrap 32 (aref (ppu-gpr cpu) 1)) 8 ,(second place)))))))

  (defun cafe-ret-form (place form)
    "Turn a :ppc32-eabi HOOK-RET-PLACE PLACE and body FORM into an Espresso result write."
    (cond ((null place) form)
          ((eq (first place) :r)
           `(let ((res ,form))
              (declare (type u32 res))
              (unless (= (aref sched:*thr-state* sched:*thr-current*) sched:thread-waiting)
                (setf (aref (ppu-gpr cpu) ,(+ 3 (second place))) (wrap 32 res)))))
          ((eq (first place) :rr)
           `(let ((res ,form))
              (declare (type u64 res))
              (unless (= (aref sched:*thr-state* sched:*thr-current*) sched:thread-waiting)
                (setf (aref (ppu-gpr cpu) ,(+ 3 (second place))) (ldb (byte 32 32) res)
                      (aref (ppu-gpr cpu) ,(+ 4 (second place))) (ldb (byte 32 0) res)))))
          (t (error "DEFCAFE: unsupported :ppc32-eabi return place ~S" place)))))

(defmacro defcafe (name &body body)
  "Implement the declared call NAME (svc.lisp) as a Cafe OS HLE hook on src/core/hook.lisp (:ppc32-eabi)."
  (let ((decl (svc-decl-by-name name)))
    (unless decl
      (error "DEFCAFE: ~S is not declared (svc.lisp)" name))
    (let* ((id (first decl))
           (props (fourth decl))
           (plist (loop for k in '(:ret :args :variadic :outcomes)
                        when (member k props) append (list k (getf props k))))
           (sym-names (cons (third decl) (getf props :aliases)))
           (primary (first sym-names))
           (where (format nil "~A (Cafe ID ~D)" primary id))
           (h (cafe-handler-sym id))
           (args (getf plist :args))
           (ret (getf plist :ret))
           (ret-place (hook-ret-place :ppc32-eabi ret)))
      (hook-declare-syscall where primary :ppc32-eabi +hle-thunk-base+
                            (list :imm id) h plist
                            :selector-mask nil :outcomes *cafe-outcomes*)
      (dolist (s sym-names)
        (let ((hv (cafe-fnv32-string s)))
          (setq *cafe-imports* (acons hv id (remove hv *cafe-imports* :key #'car)))))
      `(defun ,h (cpu)
         (declare (type ppu cpu) (ignorable cpu))
         (let ,(loop for a in args for place in (hook-layout :ppc32-eabi args)
                     collect (list (first a) (cafe-arg-form place)))
           ,@(when args
               `((declare ,@(loop for a in args
                                  collect `(type ,(if (member (second a) '(:u64 :i64)) 'u64 'u32) ,(first a)))
                          (ignorable ,@(mapcar #'first args)))))
           ,(cafe-ret-form ret-place `(progn ,@body)))
         nil))))

;;; ---- coreinit / OSScreen / GX2 / VPAD / ProcUI implementations ------------------------------

(defcafe exit
  (cafe-hw-exit code)
  nil)

(defcafe os-get-core-id
  (aref (ppu-spr cpu) +spr-pir+))

(defcafe os-get-core-count
  3)

(defcafe os-get-time
  (ppu-timebase))

(defcafe os-get-tick
  (wrap 32 (ppu-timebase)))

(defcafe os-report
  (cafe-capture-report fmt)
  0)

(defcafe os-alloc
  (cafe-alloc size align))

(defcafe mem-alloc-default
  (cafe-heap-alloc *cafe-base-mem2* size 4))

(defcafe os-free
  (cafe-heap-free *cafe-base-mem2* ptr)
  0)

(defcafe os-screen-init 0)

(defcafe os-screen-get-buf-size
  (* (cafe-hw-fb-stride disp) (cafe-hw-fb-height disp) 4))

(defcafe os-screen-set-buf
  (cafe-hw-set-screen-buffer disp addr)
  0)

(defcafe os-screen-enable
  (cafe-hw-set-enable disp (if (/= enable 0) 1 0))
  0)

(defcafe os-screen-clear
  (cafe-screen-clear disp colour)
  0)

(defcafe os-screen-put-pixel
  (cafe-screen-put-pixel disp x y colour)
  0)

(defcafe os-screen-flip
  (when (= disp 0) (cafe-hw-flip))
  0)

(defcafe gx2-init 0)
(defcafe gx2-shutdown 0)

(defcafe gx2-set-tv-buf
  (cafe-hw-set-fb 0 addr)
  ;; GX2TVRenderMode [WUT]: 1=480p 640x480, 2=480p 854x480, 3=720p 1280x720, 5=1080p 1920x1080
  (case mode
    (0 (cafe-hw-set-tv-size 640 480))
    (1 (cafe-hw-set-tv-size 640 480))
    (2 (cafe-hw-set-tv-size 854 480))
    (3 (cafe-hw-set-tv-size 1280 720))
    (5 (cafe-hw-set-tv-size 1920 1080)))
  (when (= fmt #x08) (cafe-hw-set-tv-format 1))
  (when (or (= fmt #x1A) (= fmt #x41A)) (cafe-hw-set-tv-format 0))
  0)

(defcafe gx2-set-drc-buf
  (cafe-hw-set-fb 1 addr)
  0)

(defcafe gx2-set-tv-enable
  (cafe-hw-set-enable 0 (if (/= enable 0) 1 0))
  0)

(defcafe gx2-set-drc-enable
  (cafe-hw-set-enable 1 (if (/= enable 0) 1 0))
  0)

(defcafe gx2-copy-color
  ;; GX2ColorBuffer.surface.image is at offset +0x24 in GX2Surface [WUT]
  (when (/= cbuf 0)
    (when (= (cafe-hw-gx2-copy-scanbuf cbuf target) 0)
      (let ((img (cafe-hw-read32 (wrap 32 (+ cbuf #x24)))))
        (declare (type u32 img))
        (when (/= img 0)
          (cafe-hw-set-fb (if (/= (logand target 3) 0) 0 1) img)))))
  0)

(defcafe gx2-swap
  (cafe-hw-flip)
  (when (/= (cafe-other-ready-p) 0) (setq sched:*sched-switch* 1))
  0)

(defcafe gx2-flush 0)

(defcafe gx2-wait-vsync
  (if (/= (cafe-other-ready-p) 0)
      (cafe-sched-wait-vsync)
      (cafe-hw-vsync))
  0)

(defcafe gx2-get-swap-status
  (when (/= swap-ptr 0) (cafe-hw-write32 swap-ptr (cafe-hw-swap-count)))
  (when (/= flip-ptr 0) (cafe-hw-write32 flip-ptr (cafe-hw-flip-count)))
  (when (/= time-ptr 0) (cafe-hw-write32 time-ptr (wrap 32 (ppu-timebase))))
  (when (/= vbl-ptr 0) (cafe-hw-write32 vbl-ptr (cafe-hw-vbl-count)))
  0)

(defun cafe-vpad-norm-f32 (v)
  "Normalize signed 16-bit stick axis V (+X right, +Y up) to clamped IEEE-754 :f32 bits in [-1.0, 1.0]."
  (declare (type s32 v))
  (let ((c (if (< v -32767) -32767 (if (> v 32767) 32767 v))))
    (declare (type s32 c))
    (if (= c 0)
        0
        (f32-bits (/ (float c 1.0) 32767.0)))))

(defcafe vpad-init 0)

(defcafe vpad-read
  ;; Write VPADStatus (0xAC B): hold/trigger/release, left/right sticks, neutral sensors, battery [WUT vpad/input.h]
  (if (/= chan 0)
      (progn
        (when (/= err-ptr 0) (cafe-hw-write32 err-ptr #xFFFFFFFE)) ; VPAD_READ_INVALID_CONTROLLER (-2)
        0)
      (progn
        (when (and (/= buf 0) (> count 0))
          (let* ((lx (cafe-hw-pad-axis 0))
                 (ly (cafe-hw-pad-axis 1))
                 (rx (cafe-hw-pad-axis 2))
                 (ry (cafe-hw-pad-axis 3))
                 (emu (logior (if (<= lx -16384) #x40000000 0) ; VPAD_STICK_L_EMULATION_LEFT
                              (if (>= lx  16384) #x20000000 0) ; VPAD_STICK_L_EMULATION_RIGHT
                              (if (>= ly  16384) #x10000000 0) ; VPAD_STICK_L_EMULATION_UP
                              (if (<= ly -16384) #x08000000 0) ; VPAD_STICK_L_EMULATION_DOWN
                              (if (<= rx -16384) #x04000000 0) ; VPAD_STICK_R_EMULATION_LEFT
                              (if (>= rx  16384) #x02000000 0) ; VPAD_STICK_R_EMULATION_RIGHT
                              (if (>= ry  16384) #x01000000 0) ; VPAD_STICK_R_EMULATION_UP
                              (if (<= ry -16384) #x00800000 0))) ; VPAD_STICK_R_EMULATION_DOWN
                 (hold (logior (cafe-hw-pad-hold) emu))
                 (prev *vpad-prev-hold*)
                 (trig (logand hold (wrap 32 (lognot prev))))
                 (rel (logand prev (wrap 32 (lognot hold)))))
            (declare (type s32 lx ly rx ry) (type u32 emu hold prev trig rel))
            (setq *vpad-prev-hold* hold)
            (cafe-mem-set buf 0 #xAC)
            (cafe-hw-write32 buf hold)
            (cafe-hw-write32 (wrap 32 (+ buf #x04)) trig)
            (cafe-hw-write32 (wrap 32 (+ buf #x08)) rel)
            (cafe-hw-write32 (wrap 32 (+ buf #x0C)) (cafe-vpad-norm-f32 lx))
            (cafe-hw-write32 (wrap 32 (+ buf #x10)) (cafe-vpad-norm-f32 ly))
            (cafe-hw-write32 (wrap 32 (+ buf #x14)) (cafe-vpad-norm-f32 rx))
            (cafe-hw-write32 (wrap 32 (+ buf #x18)) (cafe-vpad-norm-f32 ry))
            ;; Neutral gravity (acc.y = -1.0, magnitude = 1.0, vertical.y = 1.0), identity direction, full battery
            (cafe-hw-write32 (wrap 32 (+ buf #x20)) #xBF800000)
            (cafe-hw-write32 (wrap 32 (+ buf #x28)) #x3F800000)
            (cafe-hw-write32 (wrap 32 (+ buf #x34)) #x3F800000)
            (cafe-hw-write32 (wrap 32 (+ buf #x6C)) #x3F800000)
            (cafe-hw-write32 (wrap 32 (+ buf #x7C)) #x3F800000)
            (cafe-hw-write32 (wrap 32 (+ buf #x8C)) #x3F800000)
            (cafe-hw-write8  (wrap 32 (+ buf #xA1)) 6)))
        (when (/= err-ptr 0) (cafe-hw-write32 err-ptr 0))
        1)))

(defcafe procui-init 0)
(defcafe procui-process 0) ; PROCUI_STATUS_IN_FOREGROUND
(defcafe procui-shutdown 0)

;;; ---- coreinit memory, cache, system info, heaps, threads, sync and CRT [WUT] ----------------

(defcafe os-block-move
  (cafe-mem-move dst src size))

(defcafe os-block-set
  (cafe-mem-set dst val size))

(defcafe dc-zero-range
  (cafe-mem-set addr 0 size)
  nil)

(defcafe dc-noop nil)

(defcafe os-get-mem-bound
  ;; OSMemoryType: 1 = OS_MEM1, 2 = OS_MEM2 [WUT]
  (if (and (/= kind 1) (/= kind 2))
      #xFFFFFFFF
      (let ((base (cafe-hw-mem-base kind))
            (sz (cafe-hw-mem-size kind)))
        (declare (type u32 base sz))
        (if (= sz 0)
            #xFFFFFFFF
            (progn
              (when (/= out-addr 0) (cafe-hw-write32 out-addr base))
              (when (/= out-size 0) (cafe-hw-write32 out-size sz))
              0)))))

(defcafe os-get-system-info
  +cafe-sysinfo-addr+)

(defcafe os-is-addr-valid
  (if (/= (cafe-hw-backing addr) #xFFFFFFFF) 1 0))

(defcafe os-is-debugger 0)

(defcafe os-get-stack-ptr
  (wrap 32 (aref (ppu-gpr cpu) 1)))

(defcafe os-fatal
  (when (/= msg 0) (cafe-capture-report msg))
  (cafe-hw-exit 1)
  nil)

(defcafe os-get-current-thread
  (cafe-current-thread-obj))

(defcafe os-get-thread-spec
  (if (< id 16)
      (cafe-hw-read32 (wrap 32 (+ (cafe-current-thread-obj) #x57C (* id 4))))
      0))

(defcafe os-set-thread-spec
  (when (< id 16)
    (cafe-hw-write32 (wrap 32 (+ (cafe-current-thread-obj) #x57C (* id 4))) val))
  nil)

(defcafe os-get-thread-prio
  (if (/= thread 0) (cafe-hw-read32 (wrap 32 (+ thread #x32C))) 16))

(defcafe os-set-thread-prio
  (when (/= thread 0)
    (cafe-hw-write32 (wrap 32 (+ thread #x32C)) prio)
    (cafe-hw-write32 (wrap 32 (+ thread #x330)) prio)
    (let ((slot (cafe-find-thread-slot thread))
          (p (sext 32 prio)))
      (declare (type u32 slot) (type (signed-byte 32) p))
      (when (and (< slot +cafe-thread-max+) (>= p 0) (<= p 31))
        (setf (aref sched:*thr-prio* slot) p)
        (setq sched:*sched-switch* 1))))
  1)

(defcafe os-get-thread-aff
  (if (/= thread 0) (cafe-hw-read8 (wrap 32 (+ thread #x325))) 2))

(defcafe os-set-thread-aff
  (when (/= thread 0)
    (let* ((aff (logand mask 7))
           (slot (cafe-find-thread-slot thread)))
      (declare (type u32 aff slot))
      (cafe-hw-write8 (wrap 32 (+ thread #x325)) (ldb (byte 8 0) mask))
      (when (and (< slot +cafe-thread-max+) (/= aff 0))
        (setf (aref sched:*thr-mask* slot) (the u64 aff))
        (setq sched:*sched-switch* 1))))
  1)

(defcafe os-set-thread-name
  (when (/= thread 0)
    (cafe-hw-write32 (wrap 32 (+ thread #x5C0)) name))
  nil)

(defcafe os-yield-thread
  (when (/= (cafe-other-ready-p) 0)
    (setq sched:*sched-switch* 1))
  nil)

(defcafe os-sleep-ticks
  (cafe-sched-sleep ticks)
  nil)
(defcafe os-init-thread-queue
  (when (/= queue 0) (cafe-mem-set queue 0 16))
  nil)

(defun cafe-mutex-init (mtx name)
  "Initialise OSMutex / OSFastMutex (0x2C bytes) [WUT]: +0x00 tag, +0x04 name, +0x1C owner, +0x20 count."
  (declare (type u32 mtx name))
  (when (/= mtx 0)
    (cafe-mem-set mtx 0 #x2C)
    (cafe-hw-write32 mtx +os-mutex-tag+)
    (cafe-hw-write32 (wrap 32 (+ mtx 4)) name))
  nil)

(defcafe os-init-mutex
  (cafe-mutex-init mtx 0)
  nil)

(defcafe os-init-mutex-ex
  (cafe-mutex-init mtx name)
  nil)

(defun cafe-ns-to-ticks (ns)
  "Convert positive nanoseconds NS to Espresso timebase ticks (62,156,250 Hz = bus/4) [WUT][DECAF]."
  (declare (type u64 ns))
  (let* ((secs (floor ns 1000000000))
         (rem (- ns (* secs 1000000000)))
         ;; Clamp seconds so (* ticks +tb-ratio+) stays below 2^64
         (csecs (if (> secs 10000000000) 10000000000 secs))
         (ticks (+ (* csecs 62156250) (floor (* rem 62156250) 1000000000))))
    (declare (type u64 secs rem csecs ticks))
    (if (and (> ns 0) (= ticks 0)) 1 ticks)))

(defcafe os-lock-mutex
  (when (/= mtx 0)
    (let ((cur (cafe-current-thread-obj))
          (owner (cafe-hw-read32 (wrap 32 (+ mtx #x1C))))
          (cnt (cafe-hw-read32 (wrap 32 (+ mtx #x20)))))
      (declare (type u32 cur owner cnt))
      (if (or (= owner 0) (= cnt 0) (= owner cur))
          (progn
            (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) cur)
            (cafe-hw-write32 (wrap 32 (+ mtx #x20)) (wrap 32 (1+ cnt)))
            (cafe-mtx-track-acquire sched:*thr-current* mtx))
          (cafe-sched-block-call cpu +cafe-wait-mutex+ mtx))))
  nil)

(defcafe os-trylock-mutex
  (if (= mtx 0)
      0
      (let ((cur (cafe-current-thread-obj))
            (owner (cafe-hw-read32 (wrap 32 (+ mtx #x1C))))
            (cnt (cafe-hw-read32 (wrap 32 (+ mtx #x20)))))
        (declare (type u32 cur owner cnt))
        (if (or (= owner 0) (= cnt 0) (= owner cur))
            (progn
              (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) cur)
              (cafe-hw-write32 (wrap 32 (+ mtx #x20)) (wrap 32 (1+ cnt)))
              (cafe-mtx-track-acquire sched:*thr-current* mtx)
              1)
            0))))

(defcafe os-unlock-mutex
  (when (/= mtx 0)
    (let ((cur (cafe-current-thread-obj))
          (owner (cafe-hw-read32 (wrap 32 (+ mtx #x1C))))
          (cnt (cafe-hw-read32 (wrap 32 (+ mtx #x20)))))
      (declare (type u32 cur owner cnt))
      (when (and (= owner cur) (> cnt 0))
        (let ((nc (1- cnt)))
          (declare (type u32 nc))
          (cafe-hw-write32 (wrap 32 (+ mtx #x20)) nc)
          (when (= nc 0)
            (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) 0)
            (cafe-mtx-track-release sched:*thr-current* mtx)
            (cafe-sched-wake-one +cafe-wait-mutex+ mtx))))))
  nil)

(defun cafe-cond-init (cond-var name)
  "Initialise OSCondition / OSFastCondition (0x1C bytes) [WUT]: +0x00 tag, +0x04 name."
  (declare (type u32 cond-var name))
  (when (/= cond-var 0)
    (cafe-mem-set cond-var 0 #x1C)
    (cafe-hw-write32 cond-var +os-cond-tag+)
    (cafe-hw-write32 (wrap 32 (+ cond-var 4)) name))
  nil)

(defcafe os-init-cond
  (cafe-cond-init cond-var 0)
  nil)

(defcafe os-init-cond-ex
  (cafe-cond-init cond-var name)
  nil)

(defcafe os-wait-cond
  (when (and (/= cond-var 0) (/= mtx 0))
    (let ((slot sched:*thr-current*)
          (cur (cafe-current-thread-obj))
          (saved (aref *ct-cond-count* sched:*thr-current*)))
      (declare (type u32 slot cur saved))
      (if (= saved 0)
          (let* ((cnt (cafe-hw-read32 (wrap 32 (+ mtx #x20))))
                 (keep (if (> cnt 0) cnt 1)))
            (declare (type u32 cnt keep))
            ;; Atomically release mutex and wake a mutex waiter before waiting on condition [WUT]
            (cafe-hw-write32 (wrap 32 (+ mtx #x20)) 0)
            (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) 0)
            (cafe-mtx-track-release slot mtx)
            (cafe-sched-wake-one +cafe-wait-mutex+ mtx)
            (setf (aref *ct-cond-count* slot) keep)
            (cafe-sched-block-call cpu +cafe-wait-cond+ cond-var))
          ;; Woken from condition: re-acquire mutex with saved recursion count
          (let ((owner (cafe-hw-read32 (wrap 32 (+ mtx #x1C))))
                (cnt (cafe-hw-read32 (wrap 32 (+ mtx #x20)))))
            (declare (type u32 owner cnt))
            (if (or (= owner 0) (= cnt 0) (= owner cur))
                (progn
                  (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) cur)
                  (cafe-hw-write32 (wrap 32 (+ mtx #x20)) saved)
                  (cafe-mtx-track-acquire slot mtx)
                  (setf (aref *ct-cond-count* slot) 0))
                (cafe-sched-block-call cpu +cafe-wait-mutex+ mtx))))))
  nil)

(defcafe os-signal-cond
  ;; Cafe OS OSSignalCond wakes all threads waiting on COND-VAR [WUT]
  (when (/= cond-var 0)
    (cafe-sched-wake-all +cafe-wait-cond+ cond-var))
  nil)

(defcafe os-init-event
  ;; OSEvent [WUT]: +0x00 tag, +0x0C value, +0x20 mode
  (when (/= ev 0)
    (cafe-mem-set ev 0 #x24)
    (cafe-hw-write32 ev +os-event-tag+)
    (cafe-hw-write32 (wrap 32 (+ ev #x0C)) (if (/= val 0) 1 0))
    (cafe-hw-write32 (wrap 32 (+ ev #x20)) mode))
  nil)

(defcafe os-signal-event
  (when (/= ev 0)
    (cafe-hw-write32 (wrap 32 (+ ev #x0C)) 1)
    (if (= (cafe-hw-read32 (wrap 32 (+ ev #x20))) 1)
        (cafe-sched-wake-one +cafe-wait-event+ ev)
        (cafe-sched-wake-all +cafe-wait-event+ ev)))
  nil)

(defcafe os-reset-event
  (when (/= ev 0)
    (cafe-hw-write32 (wrap 32 (+ ev #x0C)) 0))
  nil)

(defcafe os-wait-event
  ;; Mode 1 = auto-reset: clear value after waking; always block via sched when unsignalled [WUT]
  (if (= ev 0)
      0
      (if (= (cafe-hw-read32 (wrap 32 (+ ev #x0C))) 0)
          (progn
            (cafe-sched-block-call cpu +cafe-wait-event+ ev)
            0)
          (progn
            (when (= (cafe-hw-read32 (wrap 32 (+ ev #x20))) 1)
              (cafe-hw-write32 (wrap 32 (+ ev #x0C)) 0))
            1))))

(defcafe os-wait-event-timeout
  ;; OSWaitEventWithTimeout(ev, timeout_ns): return 1 if signalled, 0 on timeout [WUT][DECAF]
  (if (= ev 0)
      0
      (let ((cur sched:*thr-current*))
        (declare (type u32 cur))
        (cond ((/= (cafe-hw-read32 (wrap 32 (+ ev #x0C))) 0)
               (setf (aref *ct-timed-out* cur) 0)
               (when (= (cafe-hw-read32 (wrap 32 (+ ev #x20))) 1)
                 (cafe-hw-write32 (wrap 32 (+ ev #x0C)) 0))
               1)
              ((/= (aref *ct-timed-out* cur) 0)
               (setf (aref *ct-timed-out* cur) 0)
               0)
              ((<= (sext 64 timeout) 0) 0)
              (t
               (let ((due (wrap 64 (+ (ppu-timebase) (cafe-ns-to-ticks timeout)))))
                 (declare (type u64 due))
                 (cafe-sched-block-call-until cpu +cafe-wait-event+ ev (if (= due 0) 1 due)))
               0)))))

(defcafe os-init-sema
  ;; OSSemaphore [WUT]: +0x00 tag, +0x0C count
  (when (/= sem 0)
    (cafe-mem-set sem 0 #x20)
    (cafe-hw-write32 sem +os-sema-tag+)
    (cafe-hw-write32 (wrap 32 (+ sem #x0C)) count))
  nil)

(defcafe os-signal-sema
  (if (= sem 0)
      0
      (let ((c (cafe-hw-read32 (wrap 32 (+ sem #x0C)))))
        (declare (type u32 c))
        (cafe-hw-write32 (wrap 32 (+ sem #x0C)) (wrap 32 (1+ c)))
        (cafe-sched-wake-one +cafe-wait-sema+ sem)
        c)))

(defcafe os-wait-sema
  (if (= sem 0)
      0
      (let ((c (cafe-hw-read32 (wrap 32 (+ sem #x0C)))))
        (declare (type u32 c))
        (if (> c 0)
            (progn
              (cafe-hw-write32 (wrap 32 (+ sem #x0C)) (wrap 32 (1- c)))
              c)
            (progn
              (cafe-sched-block-call cpu +cafe-wait-sema+ sem)
              0)))))

(defcafe os-get-sema-count
  (if (= sem 0) 0 (cafe-hw-read32 (wrap 32 (+ sem #x0C)))))

(defcafe os-init-msgq
  ;; OSMessageQueue [WUT]: +0x00 tag, +0x2C messages, +0x30 size, +0x34 first, +0x38 used
  (when (/= mq 0)
    (cafe-mem-set mq 0 #x3C)
    (cafe-hw-write32 mq +os-msgq-tag+)
    (cafe-hw-write32 (wrap 32 (+ mq #x2C)) msgs)
    (cafe-hw-write32 (wrap 32 (+ mq #x30)) count))
  nil)

(defcafe os-send-msg
  (if (or (= mq 0) (= msg 0))
      0
      (let ((buf (cafe-hw-read32 (wrap 32 (+ mq #x2C))))
            (cap (cafe-hw-read32 (wrap 32 (+ mq #x30))))
            (first (cafe-hw-read32 (wrap 32 (+ mq #x34))))
            (used (cafe-hw-read32 (wrap 32 (+ mq #x38)))))
        (declare (type u32 buf cap first used))
        (cond ((or (= buf 0) (= cap 0)) 0)
              ((>= used cap)
               (when (/= (logand flags 1) 0)
                 (cafe-sched-block-call cpu +cafe-wait-msgq-send+ mq))
               0)
              (t
               (let ((slot (if (/= (logand flags 2) 0)
                               (if (= first 0) (1- cap) (1- first))
                               (mod (+ first used) cap))))
                 (declare (type u32 slot))
                 (when (/= (logand flags 2) 0)
                   (cafe-hw-write32 (wrap 32 (+ mq #x34)) slot))
                 (cafe-mem-move (wrap 32 (+ buf (* slot 16))) msg 16)
                 (cafe-hw-write32 (wrap 32 (+ mq #x38)) (1+ used))
                 (cafe-sched-wake-one +cafe-wait-msgq-recv+ mq)
                 1))))))

(defcafe os-recv-msg
  (if (or (= mq 0) (= msg 0))
      0
      (let ((buf (cafe-hw-read32 (wrap 32 (+ mq #x2C))))
            (cap (cafe-hw-read32 (wrap 32 (+ mq #x30))))
            (first (cafe-hw-read32 (wrap 32 (+ mq #x34))))
            (used (cafe-hw-read32 (wrap 32 (+ mq #x38)))))
        (declare (type u32 buf cap first used))
        (cond ((or (= buf 0) (= cap 0)) 0)
              ((= used 0)
               (when (/= (logand flags 1) 0)
                 (cafe-sched-block-call cpu +cafe-wait-msgq-recv+ mq))
               0)
              (t
               (cafe-mem-move msg (wrap 32 (+ buf (* first 16))) 16)
               (cafe-hw-write32 (wrap 32 (+ mq #x34)) (mod (1+ first) cap))
               (cafe-hw-write32 (wrap 32 (+ mq #x38)) (1- used))
               (cafe-sched-wake-one +cafe-wait-msgq-send+ mq)
               1)))))

(defcafe os-peek-msg
  (if (or (= mq 0) (= msg 0))
      0
      (let ((buf (cafe-hw-read32 (wrap 32 (+ mq #x2C))))
            (first (cafe-hw-read32 (wrap 32 (+ mq #x34))))
            (used (cafe-hw-read32 (wrap 32 (+ mq #x38)))))
        (declare (type u32 buf first used))
        (if (or (= buf 0) (= used 0))
            0
            (progn
              (cafe-mem-move msg (wrap 32 (+ buf (* first 16))) 16)
              1)))))

(defcafe mem-get-base-heap
  ;; MEMBaseHeapType [WUT]: 0 = MEM1, 1 = MEM2, 8 = FG
  (case arena
    (0 *cafe-base-mem1*)
    (1 *cafe-base-mem2*)
    (8 *cafe-base-fg*)
    (otherwise 0)))

(defcafe mem-set-base-heap
  (case arena
    (0 (let ((old *cafe-base-mem1*)) (declare (type u32 old)) (setq *cafe-base-mem1* heap) old))
    (1 (let ((old *cafe-base-mem2*)) (declare (type u32 old)) (setq *cafe-base-mem2* heap) old))
    (8 (let ((old *cafe-base-fg*)) (declare (type u32 old)) (setq *cafe-base-fg* heap) old))
    (otherwise 0)))

(defcafe mem-create-exp-heap
  (if (or (= addr 0) (< size 64))
      0
      (let ((start (logand (+ addr 47) #xFFFFFFF0))
            (end (wrap 32 (+ addr size))))
        (declare (type u32 start end))
        (cafe-init-heap-header addr +mem-exp-magic+ start end flags)
        addr)))

(defcafe mem-destroy-exp-heap heap)

(defcafe mem-alloc-exp-heap
  (cafe-heap-alloc heap size align))

(defcafe mem-free-exp-heap
  (cafe-heap-free heap ptr)
  nil)

(defcafe mem-exp-allocatable
  (cafe-heap-allocatable heap align))

(defcafe mem-exp-total-free
  (cafe-heap-total-free heap))

(defcafe mem-create-frm-heap
  (if (or (= addr 0) (< size 64))
      0
      (let ((start (logand (+ addr 47) #xFFFFFFF0))
            (end (wrap 32 (+ addr size))))
        (declare (type u32 start end))
        (cafe-init-heap-header addr +mem-frm-magic+ start end flags)
        addr)))

(defcafe mem-destroy-frm-heap heap)

(defcafe mem-alloc-frm-heap
  (cafe-heap-alloc heap size align))

(defcafe mem-free-frm-heap
  ;; mode bit 0: reset head; bit 1: reset tail [WUT]
  (when (/= heap 0)
    (when (/= (logand mode 1) 0)
      (cafe-hw-write32 (wrap 32 (+ heap 12)) (cafe-hw-read32 (wrap 32 (+ heap 4)))))
    (when (/= (logand mode 2) 0)
      (cafe-hw-write32 (wrap 32 (+ heap 16)) (cafe-hw-read32 (wrap 32 (+ heap 8))))))
  nil)

(defcafe mem-frm-allocatable
  (cafe-heap-allocatable heap align))

(defcafe mem-init-alloc-exp
  ;; MEMAllocator [WUT]: +0x00 funcs, +0x04 heap, +0x08 align, +0x0C param2
  (when (/= alloc 0)
    (cafe-hw-write32 alloc +cafe-exp-funcs-addr+)
    (cafe-hw-write32 (wrap 32 (+ alloc 4)) heap)
    (cafe-hw-write32 (wrap 32 (+ alloc 8)) align)
    (cafe-hw-write32 (wrap 32 (+ alloc 12)) 0))
  nil)

(defcafe mem-init-alloc-frm
  (when (/= alloc 0)
    (cafe-hw-write32 alloc +cafe-frm-funcs-addr+)
    (cafe-hw-write32 (wrap 32 (+ alloc 4)) heap)
    (cafe-hw-write32 (wrap 32 (+ alloc 8)) align)
    (cafe-hw-write32 (wrap 32 (+ alloc 12)) 0))
  nil)

(defcafe mem-alloc-from-allocator
  (if (= alloc 0)
      0
      (let ((heap (cafe-hw-read32 (wrap 32 (+ alloc 4))))
            (align (cafe-hw-read32 (wrap 32 (+ alloc 8)))))
        (declare (type u32 heap align))
        (cafe-heap-alloc heap size align))))

(defcafe mem-free-to-allocator
  (when (/= alloc 0)
    (let ((funcs (cafe-hw-read32 alloc))
          (heap (cafe-hw-read32 (wrap 32 (+ alloc 4)))))
      (declare (type u32 funcs heap))
      (when (= funcs +cafe-exp-funcs-addr+)
        (cafe-heap-free heap ptr))))
  nil)

(defcafe tls-get-addr
  ;; PowerPC SVR4 / Cafe OS per-thread TLS: ti = { module_index, offset } [WUT]
  (let* ((slot (if (< sched:*thr-current* +cafe-thread-max+) sched:*thr-current* 0))
         (base (aref *ct-tls-base* slot)))
    (declare (type u32 slot base))
    (when (= base 0)
      (let ((b (cafe-heap-alloc *cafe-base-mem2* #x4000 64)))
        (declare (type u32 b))
        (when (/= b 0)
          (cafe-mem-set b 0 #x4000)
          (when (and (/= *cafe-tls-init-addr* 0) (> *cafe-tls-init-size* 0))
            (let ((n (if (< *cafe-tls-init-size* #x4000) *cafe-tls-init-size* #x4000)))
              (declare (type u32 n))
              (dotimes (i n)
                (cafe-hw-write8 (wrap 32 (+ b i))
                                (cafe-hw-read8 (wrap 32 (+ *cafe-tls-init-addr* i)))))))
          (setf (aref *ct-tls-base* slot) b)
          (setq base b))))
    (if (or (= base 0) (= ti 0))
        0
        (wrap 32 (+ base (cafe-hw-read32 (wrap 32 (+ ti 4))))))))

(defcafe ghs-noop 0)

;;; ---- Overlay arena, GX2 display/context/event and FS/SAVE client lifecycle [WUT] -----------

(defun cafe-gx2-bpp (fmt)
  "Bytes per pixel for GX2SurfaceFormat FMT [WUT]."
  (declare (type u32 fmt))
  (case (logand fmt #xFF)
    ((#x05 #x07 #x08 #x0A #x0C) 2)
    (#x1F 8)
    (otherwise 4)))

(defcafe os-overlay-enabled-p
  *cafe-overlay-enabled*)

(defcafe os-enable-overlay
  ;; Dedicated Cafe OS Overlay Arena at 0xA0000000 (448 MiB on hardware) [WUT]
  (when (= *cafe-overlay-enabled* 0)
    (let ((base (cafe-hw-mem-base 9))
          (sz (cafe-hw-mem-size 9)))
      (declare (type u32 base sz))
      (when (/= sz 0)
        (setq *cafe-overlay-base* base
              *cafe-overlay-size* sz
              *cafe-overlay-enabled* 1))))
  (when (/= out-addr 0) (cafe-hw-write32 out-addr *cafe-overlay-base*))
  (when (/= out-size 0) (cafe-hw-write32 out-size *cafe-overlay-size*))
  nil)

(defcafe os-disable-overlay
  (setq *cafe-overlay-enabled* 0 *cafe-overlay-base* 0 *cafe-overlay-size* 0)
  nil)

(defcafe os-get-overlay-range
  (when (/= out-addr 0) (cafe-hw-write32 out-addr *cafe-overlay-base*))
  (when (/= out-size 0) (cafe-hw-write32 out-size *cafe-overlay-size*))
  nil)

(defcafe gx2-setup-ctx
  (cafe-gx2-setup-ctx state)
  nil)

(defcafe gx2-set-ctx
  (setq *gx2-ctx-state* state)
  nil)

(defcafe gx2-set-default-state
  (cafe-gx2-set-default-state)
  nil)

(defcafe gx2-calc-tv-size
  ;; GX2TVRenderMode [WUT]: 1=640x480, 2=854x480, 3=1280x720, 5=1920x1080
  (let* ((w (case mode (1 640) (2 896) (3 1280) (5 1920) (otherwise 1280)))
         (h (case mode (1 480) (2 480) (3 720) (5 1080) (otherwise 720)))
         (bpp (cafe-gx2-bpp fmt))
         (bufs (if (< buf-mode 1) 1 (if (> buf-mode 3) 3 buf-mode)))
         (sz (logand (wrap 32 (+ (* w h bpp bufs) 4095)) #xFFFFF000)))
    (declare (type u32 w h bpp bufs sz))
    (when (/= out-size 0) (cafe-hw-write32 out-size sz))
    (when (/= out-unk 0) (cafe-hw-write32 out-unk 0)))
  nil)

(defcafe gx2-calc-drc-size
  ;; GamePad DRC is 854x480 (896-pixel aligned pitch); mode 2 = dual DRC [WUT]
  (let* ((bpp (cafe-gx2-bpp fmt))
         (bufs (if (< buf-mode 1) 1 (if (> buf-mode 3) 3 buf-mode)))
         (mult (if (= mode 2) 2 1))
         (sz (logand (wrap 32 (+ (* 896 480 bpp bufs mult) 4095)) #xFFFFF000)))
    (declare (type u32 bpp bufs mult sz))
    (when (/= out-size 0) (cafe-hw-write32 out-size sz))
    (when (/= out-unk 0) (cafe-hw-write32 out-unk 0)))
  nil)

(defcafe gx2-set-tv-scale nil)
(defcafe gx2-set-drc-scale nil)

(defcafe gx2-set-swap-interval
  (setq *gx2-swap-interval* (if (= interval 0) 1 interval))
  nil)

(defcafe gx2-get-swap-interval *gx2-swap-interval*)
(defcafe gx2-get-tv-scan-mode 4) ; GX2_TV_SCAN_MODE_720P [WUT]
(defcafe gx2-get-drc-mode 1)     ; GX2_DRC_RENDER_MODE_SINGLE [WUT]

(defcafe gx2-set-event-cb
  (when (< ev-type 8)
    (setf (aref *gx2-ev-cb* ev-type) func
          (aref *gx2-ev-ud* ev-type) user-data))
  nil)

(defcafe gx2-get-event-cb
  (let ((cb (if (< ev-type 8) (aref *gx2-ev-cb* ev-type) 0))
        (ud (if (< ev-type 8) (aref *gx2-ev-ud* ev-type) 0)))
    (declare (type u32 cb ud))
    (when (/= func-out 0) (cafe-hw-write32 func-out cb))
    (when (/= ud-out 0) (cafe-hw-write32 ud-out ud)))
  nil)

(defcafe fs-init
  (setq *fs-inited* 1)
  nil)

(defcafe fs-shutdown
  (setq *fs-inited* 0)
  nil)

(defcafe fs-add-client 0) ; FS_STATUS_OK [WUT]
(defcafe fs-del-client 0)

(defcafe fs-init-cmd-block
  (when (/= block 0) (cafe-mem-set block 0 64))
  nil)

(defcafe fs-set-cmd-prio 0)
(defcafe fs-set-state-cb nil)
(defcafe fs-get-vol-state 1) ; FS_VOLUME_STATE_READY [WUT]
(defcafe fs-get-last-err 0)  ; FS_ERROR_OK [WUT]

(defcafe fs-get-cwd
  (cafe-fs-get-cwd buf max-len))

(defcafe fs-open-file
  (cafe-fs-open path out-handle))

(defcafe fs-close-file
  (cafe-fs-close handle))

(defcafe fs-get-stat
  (cafe-fs-stat-path path stat))

(defcafe fs-get-stat-file
  (cafe-fs-stat-file handle stat))

(defcafe fs-read-file
  (if (or (< handle 1) (> handle +cafe-fs-max+))
      +fs-status-not-found+
      (cafe-fs-read-at handle buf size count (aref *fs-pos* (1- handle)) 1)))

(defcafe fs-read-file-pos
  (cafe-fs-read-at handle buf size count (the u64 pos) 0))

(defcafe fs-get-pos-file
  (cafe-fs-get-pos handle out-pos))

(defcafe fs-set-pos-file
  (cafe-fs-set-pos handle pos))

(defcafe fs-change-dir
  (cafe-fs-change-dir path))

(defcafe save-init 0)
(defcafe save-shutdown nil)
(defcafe save-init-dir 0)

;;; ---- System settings (MCP, UC), KPAD/VPAD, ProcUI and GX2 timing/fence [WUT] ---------------

(defcafe mcp-open 1)
(defcafe mcp-close 0)

(defcafe mcp-get-sysprod
  ;; MCPSysProdSettings (0x46 bytes packed) [WUT]
  (when (/= out 0)
    (cafe-mem-set out 0 #x46)
    (cafe-hw-write32 out 2)                        ; +0x00 product_area = MCP_REGION_USA
    (cafe-hw-write8 (wrap 32 (+ out #x05)) 1)      ; +0x04 eeprom_version = 1 (BE16)
    (cafe-hw-write32 (wrap 32 (+ out #x08)) 2)     ; +0x08 game_region = MCP_REGION_USA
    ;; +0x10 ntsc_pal = "NTSC"
    (cafe-hw-write8 (wrap 32 (+ out #x10)) 78)
    (cafe-hw-write8 (wrap 32 (+ out #x11)) 84)
    (cafe-hw-write8 (wrap 32 (+ out #x12)) 83)
    (cafe-hw-write8 (wrap 32 (+ out #x13)) 67)
    ;; +0x15 wifi_5ghz_country_code = "US", +0x19 rev = 1
    (cafe-hw-write8 (wrap 32 (+ out #x15)) 85)
    (cafe-hw-write8 (wrap 32 (+ out #x16)) 83)
    (cafe-hw-write8 (wrap 32 (+ out #x19)) 1)
    ;; +0x1A code_id = "WUP"
    (cafe-hw-write8 (wrap 32 (+ out #x1A)) 87)
    (cafe-hw-write8 (wrap 32 (+ out #x1B)) 85)
    (cafe-hw-write8 (wrap 32 (+ out #x1C)) 80)
    ;; +0x42 version = 1 (unaligned BE32)
    (cafe-hw-write8 (wrap 32 (+ out #x45)) 1))
  0)

(defcafe uc-open 1)
(defcafe uc-close 0)

(defun cafe-fnv32-ea (ea)
  "32-bit FNV-1a hash of NUL-terminated ASCII string at guest effective address EA."
  (declare (type u32 ea))
  (let ((h #x811C9DC5) (p ea) (n 0))
    (declare (type u32 h p n))
    (loop
      (let ((b (cafe-hw-read8 p)))
        (declare (type u8 b))
        (when (or (= b 0) (>= n 128)) (return h))
        (setq h (wrap 32 (* (logxor h b) #x01000193))
              p (wrap 32 (1+ p))
              n (1+ n))))))

(defmacro define-uc-helper ()
  `(defun cafe-uc-default-u32 (key-ea)
     "Default unsigned 32-bit value for standard Cafe OS UserConfig keys [WUT]."
     (declare (type u32 key-ea))
     (case (cafe-fnv32-ea key-ea)
       ((,(cafe-fnv32-string "cafe.language")) 1)      ; English
       ((,(cafe-fnv32-string "cafe.cntry_reg")) 49)    ; USA
       ((,(cafe-fnv32-string "cafe.eula_agree")) 1)
       ((,(cafe-fnv32-string "cafe.eula_version")) 1)
       ((,(cafe-fnv32-string "tv.tv_resolution")) 3)   ; 720p
       (otherwise 0))))

(define-uc-helper)

(defcafe uc-read-sysconfig
  ;; UCSysConfig (0x54 bytes) [WUT]: +0x00 name[64], +0x44 type, +0x48 error, +0x4C size, +0x50 data
  (when (/= settings 0)
    (dotimes (i (min count 64))
      (let* ((ent (wrap 32 (+ settings (* i #x54))))
             (dtype (cafe-hw-read32 (wrap 32 (+ ent #x44))))
             (dsize (cafe-hw-read32 (wrap 32 (+ ent #x4C))))
             (dptr (cafe-hw-read32 (wrap 32 (+ ent #x50))))
             (val (cafe-uc-default-u32 ent)))
        (declare (type u32 ent dtype dsize dptr val))
        (cafe-hw-write32 (wrap 32 (+ ent #x48)) 0) ; UC_ERROR_OK
        (when (and (/= dptr 0) (> dsize 0))
          (cafe-mem-set dptr 0 (min dsize 256))
          (cond ((and (= dtype 1) (>= dsize 1)) (cafe-hw-write8 dptr (ldb (byte 8 0) val)))
                ((and (= dtype 2) (>= dsize 2))
                 (cafe-hw-write8 dptr (ldb (byte 8 8) val))
                 (cafe-hw-write8 (wrap 32 (1+ dptr)) (ldb (byte 8 0) val)))
                ((and (or (= dtype 3) (= dtype 4)) (>= dsize 4))
                 (cafe-hw-write32 dptr val)))))))
  0)

(defcafe kpad-init-ex nil)
(defcafe kpad-get-mpls-size #x10000)
(defcafe kpad-set-mpls-work nil)

(defcafe kpad-read-ex
  ;; KPAD_ERROR_NO_SAMPLES = -2 [WUT]
  (when (/= err-out 0)
    (cafe-hw-write32 err-out #xFFFFFFFE))
  0)

(defcafe vpad-get-tp-cal
  ;; VPADTouchData is 12 bytes [WUT]; copy uncalibrated directly as calibrated
  (when (and (/= cal-out 0) (/= uncal-in 0))
    (cafe-mem-move cal-out uncal-in 12))
  nil)

(defcafe procui-reg-cb nil)

(defcafe os-enable-home-menu
  (setq *cafe-home-menu-enabled* (if (/= enable 0) 1 0))
  1)

(defcafe os-is-home-menu *cafe-home-menu-enabled*)

(defcafe gx2-draw-done 1)

(defcafe gx2-sample-gpu-cycle
  (when (/= out-ptr 0)
    (let ((tb (ppu-timebase)))
      (declare (type u64 tb))
      (cafe-hw-write32 out-ptr (ldb (byte 32 32) tb))
      (cafe-hw-write32 (wrap 32 (+ out-ptr 4)) (ldb (byte 32 0) tb))))
  nil)

(defcafe gx2-gpu-to-cpu-time gpu-time)
(defcafe gx2-set-gpu-fence nil)

;;; ---- GX2 surfaces, samplers, textures, fetch shaders and display lists (gx2.lisp) [WUT] ---

(defcafe gx2-calc-gs-in-ring (cafe-gx2-calc-gs-ring item-size))
(defcafe gx2-calc-gs-out-ring (cafe-gx2-calc-gs-ring item-size))
(defcafe gx2-get-ctx-dl (cafe-gx2-get-ctx-dl state out-dl out-size) nil)
(defcafe gx2-calc-surface (cafe-gx2-calc-surface surf) nil)
(defcafe gx2-init-sampler (cafe-gx2-init-sampler sampler clamp filter) nil)
(defcafe gx2-init-tex-regs (cafe-gx2-init-texture-regs tex) nil)
(defcafe gx2-init-sampler-clamp (cafe-gx2-init-sampler-clamp sampler cx cy cz) nil)
(defcafe gx2-init-sampler-xy (cafe-gx2-init-sampler-xy sampler mag min aniso) nil)
(defcafe gx2-init-sampler-zm (cafe-gx2-init-sampler-zm sampler zf mipf) nil)
(defcafe gx2-init-sampler-lod (cafe-gx2-init-sampler-lod cpu sampler) nil)
(defcafe gx2-init-sampler-depth-cmp (cafe-gx2-sampler-set-bits sampler 0 22 7 cmp) nil)
(defcafe gx2-init-sampler-border (cafe-gx2-sampler-set-bits sampler 0 25 3 border) nil)
(defcafe gx2-copy-surface (cafe-gx2-copy-surface cpu src src-lvl src-slice dst dst-lvl dst-slice) nil)
(defcafe gx2-calc-fetch-size (cafe-gx2-calc-fetch-size attribs))
(defcafe gx2-init-fetch-shader (cafe-gx2-init-fetch-shader fs buf attrib-count attribs type) nil)
(defcafe gx2-init-db-hiz (cafe-gx2-init-db-hiz db enable) nil)
(defcafe gx2-begin-dl (cafe-gx2-begin-dl cpu buf bytes) nil)
(defcafe gx2-set-poly-ctl-reg (cafe-gx2-set-poly-ctl-reg cpu reg) nil)
(defcafe gx2-get-cur-dl (cafe-gx2-get-cur-dl cpu out-dl out-size))
(defcafe gx2-end-dl (cafe-gx2-end-dl cpu buf))
(defcafe gx2-dl-status (cafe-gx2-dl-status cpu))
(defcafe gx2-call-dl (cafe-gx2-call-dl cpu buf bytes) nil)
(defcafe gx2-copy-dl (cafe-gx2-copy-dl cpu buf bytes) nil)
(defcafe gx2-calc-hiz-info (cafe-gx2-calc-hiz-info db out-size out-align) nil)
(defcafe gx2-calc-aux-info (cafe-gx2-calc-aux-info cb out-size out-align) nil)
(defcafe gx2-get-surf-swizzle (if (/= surf 0) (cafe-hw-read32 (wrap 32 (+ surf #x34))) 0))
(defcafe gx2-set-surf-swizzle (when (/= surf 0) (cafe-hw-write32 (wrap 32 (+ surf #x34)) swizzle)) nil)
(defcafe gx2-init-cb-regs (cafe-gx2-init-cb-regs cb) nil)
(defcafe gx2-init-db-regs (cafe-gx2-init-db-regs db) nil)

;;; ---- GX2 shader resource queries, pipeline bindings and draws [WUT] ----------------------

(defcafe gx2-get-shader-gprs (cafe-gx2-shader-gprs shader))
(defcafe gx2-get-shader-stack (cafe-gx2-shader-stack shader))
(defcafe gx2-set-vs (cafe-gx2-set-vs cpu shader) nil)
(defcafe gx2-set-ps (cafe-gx2-set-ps cpu shader) nil)
(defcafe gx2-set-gs (cafe-gx2-set-gs cpu shader) nil)
(defcafe gx2-set-hs (cafe-gx2-set-hs cpu shader) nil)
(defcafe gx2-set-ds (cafe-gx2-set-ds cpu shader) nil)
(defcafe gx2-set-fs (cafe-gx2-set-fs cpu shader) nil)
(defcafe gx2-set-gs-in-ring (setq *gx2-gs-in-ring* buf) nil)
(defcafe gx2-set-gs-out-ring (setq *gx2-gs-out-ring* buf) nil)
(defcafe gx2-set-verify-level (setq *gx2-verify-level* level) nil)
(defcafe gx2-set-vs-ubo (cafe-gx2-set-ubo cpu 1 loc size ptr) nil)
(defcafe gx2-set-ps-ubo (cafe-gx2-set-ubo cpu 0 loc size ptr) nil)
(defcafe gx2-set-attrib-buf (cafe-gx2-set-attrib-buf cpu index size stride buf) nil)
(defcafe gx2-set-ps-tex (cafe-gx2-set-tex cpu 0 unit tex) nil)
(defcafe gx2-set-ps-smp (cafe-gx2-set-smp cpu 0 unit smp) nil)
(defcafe gx2-draw-ex (cafe-gx2-draw-ex cpu mode count offset instances) nil)
(defcafe gx2-draw-indexed-ex (cafe-gx2-draw-indexed-ex cpu mode count idx-type indices offset instances) nil)

;;; ---- Coreinit OSRendezvous & OSAlarm [WUT] ------------------------------------------------

(defcafe os-init-rendezvous
  (when (/= rendez 0) (cafe-mem-set rendez 0 16))
  nil)

(defcafe os-wait-rendezvous
  (if (= rendez 0)
      0
      (let ((c (cafe-gx2-core cpu))
            (m (logand mask 7))
            (all-ready 1))
        (declare (type u32 c m all-ready))
        (cafe-hw-write32 (wrap 32 (+ rendez (* c 4))) 1)
        (dotimes (i 3)
          (when (and (/= (logand m (ash 1 i)) 0)
                     (= (cafe-hw-read32 (wrap 32 (+ rendez (* i 4)))) 0))
            (setq all-ready 0)))
        (if (= all-ready 1)
            (progn
              (cafe-sched-wake-all +cafe-wait-rendez+ rendez)
              1)
            (progn
              (cafe-sched-block-call cpu +cafe-wait-rendez+ rendez)
              0)))))

(defcafe os-wait-rendezvous-timeout
  (if (= rendez 0)
      0
      (let ((cur sched:*thr-current*)
            (c (cafe-gx2-core cpu))
            (m (logand mask 7))
            (all-ready 1))
        (declare (type u32 cur c m all-ready))
        (cafe-hw-write32 (wrap 32 (+ rendez (* c 4))) 1)
        (dotimes (i 3)
          (when (and (/= (logand m (ash 1 i)) 0)
                     (= (cafe-hw-read32 (wrap 32 (+ rendez (* i 4)))) 0))
            (setq all-ready 0)))
        (cond ((= all-ready 1)
               (setf (aref *ct-timed-out* cur) 0)
               (cafe-sched-wake-all +cafe-wait-rendez+ rendez)
               1)
              ((/= (aref *ct-timed-out* cur) 0)
               (setf (aref *ct-timed-out* cur) 0)
               0)
              ((= timeout #xFFFFFFFFFFFFFFFF)
               ;; -1 means infinite wait [DECAF]
               (cafe-sched-block-call cpu +cafe-wait-rendez+ rendez)
               0)
              ((<= (sext 64 timeout) 0) 0)
              (t
               (let ((due (wrap 64 (+ (ppu-timebase) (cafe-ns-to-ticks timeout)))))
                 (declare (type u64 due))
                 (cafe-sched-block-call-until cpu +cafe-wait-rendez+ rendez (if (= due 0) 1 due)))
               0)))))

(defcafe os-create-alarm
  (when (/= alarm 0)
    (cafe-mem-set alarm 0 #x58)
    (cafe-hw-write32 alarm #x614C724D) ; "aLrM" [WUT]
    (cafe-hw-write32 (wrap 32 (+ alarm #x04)) name))
  nil)

(defcafe os-set-alarm-ud
  (when (/= alarm 0) (cafe-hw-write32 (wrap 32 (+ alarm #x38)) data))
  nil)

(defcafe os-get-alarm-ud
  (if (/= alarm 0) (cafe-hw-read32 (wrap 32 (+ alarm #x38))) 0))

(defcafe os-set-alarm
  (when (/= alarm 0)
    (cafe-hw-write32 (wrap 32 (+ alarm #x0C)) cb)
    (cafe-hw-write32 (wrap 32 (+ alarm #x18)) (ldb (byte 32 32) time))
    (cafe-hw-write32 (wrap 32 (+ alarm #x1C)) (ldb (byte 32 0) time))
    (cafe-hw-write32 (wrap 32 (+ alarm #x3C)) 1))
  1)

(defcafe os-set-periodic-alarm
  (when (/= alarm 0)
    (cafe-hw-write32 (wrap 32 (+ alarm #x0C)) cb)
    (cafe-hw-write32 (wrap 32 (+ alarm #x18)) (ldb (byte 32 32) start))
    (cafe-hw-write32 (wrap 32 (+ alarm #x1C)) (ldb (byte 32 0) start))
    (cafe-hw-write32 (wrap 32 (+ alarm #x28)) (ldb (byte 32 32) period))
    (cafe-hw-write32 (wrap 32 (+ alarm #x2C)) (ldb (byte 32 0) period))
    (cafe-hw-write32 (wrap 32 (+ alarm #x30)) (ldb (byte 32 32) start))
    (cafe-hw-write32 (wrap 32 (+ alarm #x34)) (ldb (byte 32 0) start))
    (cafe-hw-write32 (wrap 32 (+ alarm #x3C)) 1))
  1)

(defcafe os-cancel-alarm
  (when (/= alarm 0) (cafe-hw-write32 (wrap 32 (+ alarm #x3C)) 0))
  1)

(defcafe os-set-alarm-tag
  (when (/= alarm 0) (cafe-hw-write32 (wrap 32 (+ alarm #x10)) group))
  nil)

;;; ---- sndcore2 (AX) audio renderer, callbacks and DRCVS settings (snd.lisp) [WUT] ----------

(defcafe ax-init (cafe-ax-init 0) nil)
(defcafe ax-init-params (cafe-ax-init params) nil)
(defcafe ax-quit (setq *ax-inited* 0) nil)
(defcafe ax-is-init *ax-inited*)
(defcafe ax-set-mixer-sel (setq *ax-mixer-sel* sel) +ax-result-success+)
(defcafe ax-get-aux-cb (cafe-ax-get-aux-cb dev id bus out-cb out-ud))
(defcafe ax-reg-aux-cb (cafe-ax-reg-aux-cb dev id bus cb ud))
(defcafe ax-get-final-cb (cafe-ax-get-final-cb dev out-cb))
(defcafe ax-reg-final-cb (cafe-ax-reg-final-cb dev cb))
(defcafe ax-get-dev-mode (cafe-ax-get-dev-mode dev out-mode))
(defcafe ax-get-upsample-stage
  (when (/= out-post 0) (cafe-hw-write32 out-post (aref *ax-upsample-post* 0)))
  +ax-result-success+)
(defcafe ax-set-drcvs-mode (setq *ax-drcvs-mode* mode) +ax-result-success+)
(defcafe ax-get-drcvs-mode
  (when (/= out-mode 0) (cafe-hw-write32 out-mode *ax-drcvs-mode*))
  +ax-result-success+)
(defcafe ax-drcvs-noop +ax-result-success+)
(defcafe ax-reg-app-frame-cb (setq *ax-app-frame-cb* cb) +ax-result-success+)
(defcafe ax-reg-exceed-cb (setq *ax-exceed-cb* cb) +ax-result-success+)
(defcafe ax-init-profile 0)
(defcafe ax-get-samples-frame (if (= *ax-renderer* 0) 96 144))
(defcafe ax-get-samples-sec (if (= *ax-renderer* 0) 32000 48000))
(defcafe ax-acquire-voice (cafe-ax-acquire-voice prio cb ud))
(defcafe ax-acquire-voice-ex (cafe-ax-acquire-voice prio cb ud))
(defcafe ax-free-voice (cafe-ax-free-voice voice) nil)
(defcafe ax-set-voice-state (cafe-ax-set-voice-state voice state) nil)
(defcafe ax-is-voice-running (cafe-ax-is-voice-running voice))
(defcafe ax-get-max-voices +ax-max-voices+)
(defcafe ax-set-voice-offsets (cafe-ax-set-voice-offsets voice offs 0 0) nil)
(defcafe ax-set-voice-offsets-ex (cafe-ax-set-voice-offsets voice offs samples 1) nil)
(defcafe ax-get-voice-offsets (cafe-ax-get-voice-offsets voice offs) nil)
(defcafe ax-set-voice-cur-off (cafe-ax-set-voice-cur-off voice off) nil)
(defcafe ax-set-voice-loop-off (cafe-ax-set-voice-loop-off voice off) nil)
(defcafe ax-set-voice-end-off (cafe-ax-set-voice-end-off voice off) nil)
(defcafe ax-set-voice-loop (cafe-ax-set-voice-loop voice lp) nil)
(defcafe ax-set-voice-type (cafe-ax-set-voice-type voice vtype) nil)
(defcafe ax-set-voice-ve (cafe-ax-set-voice-ve voice ve) nil)
(defcafe ax-set-voice-ve-delta (cafe-ax-set-voice-ve-delta voice delta) nil)
(defcafe ax-set-voice-dev-mix (cafe-ax-set-voice-dev-mix voice dev bus mix))
(defcafe ax-set-voice-dev-mix-old (cafe-ax-set-voice-dev-mix voice dev bus mix))
(defcafe ax-set-voice-src (cafe-ax-set-voice-src voice src) nil)
(defcafe ax-set-voice-src-ratio
  (cafe-ax-set-voice-src-ratio-f32 voice (fcvt :f32 :f64 :rne (aref (ppu-fpr cpu) 1))))
(defcafe ax-set-voice-src-type (cafe-ax-set-voice-src-type voice stype) nil)
(defcafe ax-set-voice-adpcm (cafe-ax-set-voice-adpcm voice adpcm) nil)
(defcafe ax-set-voice-adpcm-loop (cafe-ax-set-voice-adpcm-loop voice loop-data) nil)
(defcafe ax-set-voice-priority (cafe-ax-set-voice-priority voice prio) nil)
(defcafe ax-dereg-app-frame-cb (cafe-ax-dereg-app-frame-cb cb))
(defcafe ax-voice-begin +ax-result-success+)
(defcafe ax-check-voice-offs (cafe-ax-check-voice-offs offs))
(defcafe ax-get-voice-cur-off-ex (cafe-ax-get-voice-cur-off-ex voice samples))
(defcafe ax-get-voice-loop-count (cafe-ax-get-voice-loop-count voice))
(defcafe ax-set-voice-cur-off-ex (cafe-ax-set-voice-cur-off-ex voice off samples) nil)
(defcafe ax-set-voice-loop-off-ex (cafe-ax-set-voice-loop-off-ex voice off samples) nil)
(defcafe ax-set-voice-end-off-ex (cafe-ax-set-voice-end-off-ex voice off samples) nil)
(defcafe ax-set-dev-vol (cafe-ax-set-dev-vol dev id vol))
(defcafe ax-get-dev-vol (cafe-ax-get-dev-vol dev id out-vol))
(defcafe ax-set-upsample-stage (cafe-ax-set-upsample-stage dev post))
(defcafe ax-set-dev-comp (if (< dev 3) +ax-result-success+ +ax-result-invalid-dev+))

;;; ---- Calendar time, GX2 version/invalidate, nn_act, nn_boss, nn_nfp and pad gyro [WUT] ---

(defcafe os-ticks-to-cal
  ;; OSCalendarTime (0x28 bytes) from Cafe OS epoch 2000-01-01 00:00:00 at 62.15625 MHz [WUT]
  (when (/= out 0)
    (let* ((tb-hz 62156250)
           (secs (floor ticks tb-hz))
           (rem-t (- ticks (* secs tb-hz)))
           (usec-total (floor (* rem-t 1000000) tb-hz))
           (msec (wrap 32 (floor usec-total 1000)))
           (usec (wrap 32 (mod usec-total 1000)))
           (s (wrap 32 (mod secs 60)))
           (mins (floor secs 60))
           (m (wrap 32 (mod mins 60)))
           (hrs (floor mins 60))
           (h (wrap 32 (mod hrs 24)))
           (days (floor hrs 24))
           (wday (wrap 32 (mod (+ days 6) 7))) ; 2000-01-01 was Saturday (6)
           (yr (+ 2000 (floor days 365)))
           (yday (wrap 32 (mod days 365)))
           (mon (wrap 32 (min 11 (floor yday 30))))
           (mday (wrap 32 (+ 1 (mod yday 30)))))
      (declare (type u64 secs rem-t usec-total mins hrs days yr)
               (type u32 msec usec s m h wday yday mon mday))
      (cafe-hw-write32 out s)
      (cafe-hw-write32 (wrap 32 (+ out #x04)) m)
      (cafe-hw-write32 (wrap 32 (+ out #x08)) h)
      (cafe-hw-write32 (wrap 32 (+ out #x0C)) mday)
      (cafe-hw-write32 (wrap 32 (+ out #x10)) mon)
      (cafe-hw-write32 (wrap 32 (+ out #x14)) (wrap 32 yr))
      (cafe-hw-write32 (wrap 32 (+ out #x18)) wday)
      (cafe-hw-write32 (wrap 32 (+ out #x1C)) yday)
      (cafe-hw-write32 (wrap 32 (+ out #x20)) msec)
      (cafe-hw-write32 (wrap 32 (+ out #x24)) usec)))
  nil)

(defcafe gx2-temp-gpu-ver 2) ; GX2_GPU_VERSION_2 (retail Latte) [WUT]
(defcafe gx2-invalidate
  (when (or (= mode 0) (/= (logand mode #x48) 0))
    (setq *gx2-shader-gen* (wrap 32 (+ *gx2-shader-gen* 1))))
  nil)
(defcafe nn-act-init 0)      ; nn::Result::Success
(defcafe nn-act-slot-no 1)   ; active account slot 1 [WUT]
(defcafe nn-nfp-state 1)     ; NFP_STATE_INIT [WUT]
(defcafe pad-gyro-noop nil)

;;; ---- Save (nn_save), Locked L1 Cache (LC*), GX2 render state/uniforms and IM [WUT] -------

(defcafe save-open-file +fs-status-not-found+)
(defcafe save-get-stat +fs-status-not-found+)
(defcafe save-flush-quota 0)

(defcafe lc-is-dma-enabled *lc-dma-enabled*)
(defcafe lc-enable-dma (setq *lc-dma-enabled* 1 *lc-alloc-cursor* 0) 1)
(defcafe lc-disable-dma (setq *lc-dma-enabled* 0 *lc-alloc-cursor* 0) nil)
(defcafe lc-get-unallocated (if (<= *lc-alloc-cursor* #x4000) (- #x4000 *lc-alloc-cursor*) 0))
(defcafe lc-get-allocatable #x4000)
(defcafe lc-alloc
  (let* ((sz (logand (wrap 32 (+ size 31)) #xFFFFFFE0))
         (cur *lc-alloc-cursor*))
    (declare (type u32 sz cur))
    (if (and (> sz 0) (<= (+ cur sz) #x4000))
        (progn
          (setq *lc-alloc-cursor* (+ cur sz))
          (wrap 32 (+ #xE0000000 cur)))
        0)))
(defcafe lc-dealloc
  (when (= addr #xE0000000) (setq *lc-alloc-cursor* 0))
  nil)
(defcafe lc-dma-blocks
  (let ((n (* (if (= blocks 0) 128 blocks) 32)))
    (declare (type u32 n))
    (when (and (/= dst 0) (/= src 0))
      (cafe-mem-move dst src n)))
  0)
(defcafe lc-wait-dma 0)

(defcafe gx2-set-shader-mode (cafe-gx2-set-shader-mode cpu mode) nil)
(defcafe gx2-set-viewport (cafe-gx2-set-viewport cpu) nil)
(defcafe gx2-set-scissor (cafe-gx2-set-scissor cpu x y w h) nil)
(defcafe gx2-set-color-buf (cafe-gx2-set-color-buf cpu cbuf target) nil)
(defcafe gx2-set-depth-buf (cafe-gx2-set-depth-buf cpu dbuf) nil)
(defcafe gx2-clear-color (cafe-gx2-clear-color cpu cbuf) nil)
(defcafe gx2-clear-depth (cafe-gx2-clear-depth cpu dbuf stencil flags) nil)
(defcafe gx2-set-vs-ureg (cafe-gx2-set-uniform-regs cpu 1 offset count values) nil)
(defcafe gx2-set-ps-ureg (cafe-gx2-set-uniform-regs cpu 0 offset count values) nil)
(defcafe gx2-set-state-reg (cafe-gx2-emit-state-reg cpu a) nil)
(defcafe im-enable-dim 0)

(defcafe gx2-set-vs-tex (cafe-gx2-set-tex cpu 1 unit tex) nil)
(defcafe gx2-set-vs-smp (cafe-gx2-set-smp cpu 1 unit smp) nil)
(defcafe gx2-set-depth-ctl (cafe-gx2-set-depth-ctl cpu z-en z-wr z-fn s-en bf-en fs-fn fs-zp fs-zf) nil)
(defcafe gx2-set-depth-ctl-reg (cafe-gx2-set-depth-ctl-reg cpu reg) nil)
(defcafe gx2-set-blend-ctl (cafe-gx2-set-blend-ctl cpu target c-src c-dst c-op sep-a a-src a-dst a-op) nil)
(defcafe gx2-set-blend-ctl-reg (cafe-gx2-set-blend-ctl-reg cpu reg) nil)
(defcafe gx2-set-blend-const (cafe-gx2-set-blend-const cpu) nil)
(defcafe gx2-set-blend-const-reg (cafe-gx2-set-blend-const-reg cpu reg) nil)
(defcafe gx2-set-color-ctl (cafe-gx2-set-color-ctl cpu rop3 blend-en multi-wr col-wr) nil)
(defcafe gx2-set-color-ctl-reg (cafe-gx2-set-color-ctl-reg cpu reg) nil)
(defcafe gx2-set-target-mask (cafe-gx2-set-target-mask cpu m0 m1 m2 m3 m4 m5 m6 m7) nil)
(defcafe gx2-set-target-mask-reg (cafe-gx2-set-target-mask-reg cpu reg) nil)
(defcafe gx2-set-poly-ctl (cafe-gx2-set-poly-ctl cpu face cull-f cull-b pmode pf pb off-f off-b) nil)
(defcafe gx2-set-cull-ctl (cafe-gx2-set-cull-ctl cpu face cull-f cull-b) nil)
(defcafe gx2-set-alpha-test (cafe-gx2-set-alpha-test cpu enable func) nil)
(defcafe gx2-set-alpha-test-reg (cafe-gx2-set-alpha-test-reg cpu reg) nil)
(defcafe gx2-set-stencil-mask (cafe-gx2-set-stencil-mask cpu fm fwm fref bm bwm bref) nil)
(defcafe gx2-set-stencil-mask-reg (cafe-gx2-set-stencil-mask-reg cpu reg) nil)
(defcafe gx2-clear-buffers (cafe-gx2-clear-buffers cpu cbuf dbuf stencil flags) nil)
(defcafe gx2-set-prim-restart (cafe-gx2-set-prim-restart cpu index) nil)
(defcafe gx2-init-depth-ctl-reg (cafe-gx2-init-depth-ctl-reg cpu reg z-en z-wr z-fn s-en bf-en fs-fn fs-zp) nil)
(defcafe gx2-init-blend-ctl-reg (cafe-gx2-init-blend-ctl-reg cpu reg target c-src c-dst c-op sep-a a-src a-dst) nil)
(defcafe gx2-init-color-ctl-reg (cafe-gx2-init-color-ctl-reg reg rop3 blend-en multi-wr col-wr) nil)
(defcafe gx2-init-target-mask-reg (cafe-gx2-init-target-mask-reg cpu reg m0 m1 m2 m3 m4 m5 m6) nil)
(defcafe gx2-init-poly-ctl-reg (cafe-gx2-init-poly-ctl-reg cpu reg face cull-f cull-b pmode pf pb off-f) nil)
(defcafe gx2-init-blend-const-reg (cafe-gx2-init-blend-const-reg cpu reg) nil)
(defcafe gx2-init-alpha-test-reg (cafe-gx2-init-alpha-test-reg cpu reg enable func) nil)
(defcafe gx2-init-stencil-mask-reg (cafe-gx2-init-stencil-mask-reg reg fm fwm fref bm bwm bref) nil)
(defcafe gx2-set-depth-only (cafe-gx2-set-depth-ctl-word cpu (cafe-gx2-pack-depth-ctl z-en z-wr z-fn 0 0 0 0 0 0 0 0 0 0)) nil)
(defcafe gx2-set-so-enable (cafe-gx2-set-so-enable cpu enable) nil)
(defcafe gx2-set-so-buf (cafe-gx2-set-so-buf cpu index stream) nil)
(defcafe gx2-set-so-ctx (cafe-gx2-set-so-ctx cpu index stream mode) nil)
(defcafe gx2-save-so-ctx (cafe-gx2-save-so-ctx cpu index stream) nil)

;;; ---- Cafe OS guest thread lifecycle (src/os/cafe/thread.lisp on src/core/sched) [WUT] -------

(defcafe os-create-thread
  (cafe-sched-create cpu thread entry argc argv stack stack-size prio attr))

(defcafe os-resume-thread
  (cafe-sched-resume thread))

(defcafe os-suspend-thread
  (cafe-sched-suspend thread))

(defcafe os-join-thread
  (cafe-sched-join cpu thread res-ptr))

(defcafe os-detach-thread
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (when (< slot +cafe-thread-max+)
      (setf (aref *ct-detached* slot) 1)
      (when (= (aref sched:*thr-state* slot) sched:thread-zombie)
        (setf (aref sched:*thr-state* slot) sched:thread-free
              (aref *ct-obj* slot) 0))))
  nil)

(defcafe os-cancel-thread
  (cafe-sched-cancel thread)
  nil)

(defcafe os-exit-thread
  (cafe-sched-exit code)
  nil)

(defcafe os-run-thread
  (cafe-sched-run-thread cpu thread entry argc argv))

(defcafe os-is-thread-terminated
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (if (or (>= slot +cafe-thread-max+)
            (= (aref sched:*thr-state* slot) sched:thread-zombie)
            (= (aref sched:*thr-state* slot) sched:thread-free))
        1
        0)))

(defcafe os-is-thread-suspended
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (if (and (< slot +cafe-thread-max+) (> (aref *ct-suspend* slot) 0)) 1 0)))

(defcafe os-check-active-threads
  (cafe-sched-ready-count))

(defmacro define-cafe-imports ()
  "Generate CAFE-LOOKUP-IMPORT, CAFE-REGISTER-IMPORT and CAFE-REGISTER-DATA-IMPORT from DEFCAFE's hash table."
  `(progn
     (defun cafe-lookup-import (name-backing-addr)
       "Map a Cafe OS import symbol name at NAME-BACKING-ADDR to its HLE function ID."
       (declare (type u32 name-backing-addr))
       (let ((h (cafe-fnv32-guest name-backing-addr)))
         (declare (type u32 h))
         (case h
           ,@(loop for (hv . id) in (reverse *cafe-imports*)
                   collect `((,hv) ,id))
           (otherwise +cafe-unknown-stub+))))
     (defun cafe-register-import (name-backing-addr)
       "Return the guest thunk address for Cafe OS import symbol at NAME-BACKING-ADDR."
       (declare (type u32 name-backing-addr))
       (let ((id (cafe-lookup-import name-backing-addr)))
         (declare (type u32 id))
         (if (= id +cafe-unknown-stub+)
             (cafe-register-unknown-import name-backing-addr)
             (cafe-thunk-addr id))))
     (defun cafe-register-data-import (name-backing-addr)
       "Return the guest data slot address for a Cafe OS .dimport_* symbol at NAME-BACKING-ADDR.
Known function-pointer exports (e.g. MEMAllocFromDefaultHeap) hold their thunk address;
unknown data imports resolve to a deduplicated zeroed guest RAM slot."
       (declare (type u32 name-backing-addr))
       (let ((h (cafe-fnv32-guest name-backing-addr)))
         (declare (type u32 h))
         (dotimes (i *cafe-data-count*)
           (when (= (aref *cafe-data-hashes* i) h)
             (return-from cafe-register-data-import (aref *cafe-data-addrs* i))))
         (let* ((id (cafe-lookup-import name-backing-addr))
                (known (/= id +cafe-unknown-stub+))
                (sz (if known 4 64))
                (al (if known 4 16))
                (cur (logand (+ *cafe-data-cursor* (1- al)) (lognot (1- al))))
                (slot (if (<= (+ cur sz) +cafe-data-end+) cur +cafe-data-end+)))
           (declare (type u32 id sz al cur slot))
           (when (<= (+ cur sz) +cafe-data-end+)
             (setq *cafe-data-cursor* (+ cur sz)))
           (when known
             (mem-write 32 slot (cafe-thunk-addr id)))
           (when (< *cafe-data-count* +cafe-data-max+)
             (setf (aref *cafe-data-hashes* *cafe-data-count*) h
                   (aref *cafe-data-addrs* *cafe-data-count*) slot
                   *cafe-data-count* (+ *cafe-data-count* 1)))
           slot)))
     (defun cafe-say-id-count (id cnt)
       "Print one Cafe OS call frequency line at --log 2."
       (declare (type u32 id cnt))
       (case id
         ,@(loop for d in *svc-decls*
                 collect `((,(first d)) (say 2 "cafe:   " ,(third d) ": " (udec cnt))))
         (otherwise (say 2 "cafe:   id " (udec id) ": " (udec cnt))))
       nil)
     (defun cafe-say-top-calls ()
       "Print the top 10 declared Cafe OS calls and scheduler counts at --log 2."
       (when (>= *fmt-verbose* 2)
         (say 2 "cafe: threads created " (udec *cafe-threads-created*)
              ", switches " (udec *cafe-context-switches*)
              ", ready " (udec (cafe-sched-ready-count))
              ", unknown " (udec *cafe-unk-calls*)
              ", fs open " (udec *fs-opens*)
              " read " (udec *fs-reads*)
              " miss " (udec *fs-misses*)
              ", draws " (udec *gx2-draws*))
         (let ((prev-max #xFFFFFFFF) (prev-id 256))
           (declare (type u32 prev-max prev-id))
           (dotimes (rank 10)
             (let ((best-c 0) (best-id 256))
               (declare (type u32 best-c best-id))
               (dotimes (i +cafe-max-id+)
                 (let ((c (aref *cafe-id-counts* i)))
                   (declare (type u32 c))
                   (when (and (> c 0)
                              (or (< c prev-max) (and (= c prev-max) (> i prev-id)))
                              (> c best-c))
                     (setq best-c c best-id i))))
               (when (= best-c 0) (return))
               (cafe-say-id-count best-id best-c)
               (setq prev-max best-c prev-id best-id)))))
       (when (>= *fmt-verbose* 3)
         (dotimes (i +cafe-thread-max+)
           (let ((st (aref sched:*thr-state* i)))
             (declare (type u8 st))
             (when (/= st sched:thread-free)
               (say 3 "cafe:   thr " (udec i)
                    " st=" (udec st)
                    " prio=" (udec (wrap 32 (aref sched:*thr-prio* i)))
                    " mask=" (hex (wrap 32 (aref sched:*thr-mask* i)) 2)
                    " wait=" (udec (aref sched:*thr-wait* i))
                    " obj=" (hex (wrap 32 (aref sched:*thr-wobj* i)) 8)
                    " pc=" (hex (wrap 32 (aref *ct-pc* i)) 8)
                    " entry=" (hex (aref *ct-entry* i) 8))))))
       nil)))

(define-cafe-imports)

(define-swi-dispatch cafe-dispatch
  :abi :ppc32-eabi
  :at +hle-thunk-base+
  :mask nil
  :cpu-sym cpu
  :cpu-type ppu
  :num-sym id
  :num-type u32
  :doc "Execute Cafe OS HLE function ID on Espresso CPU, updating r3/r4 per PowerPC EABI."
  :prologue ((setq *cafe-calls* (+ *cafe-calls* 1))
             (when (< id +cafe-max-id+)
               (setf (aref *cafe-id-counts* id) (+ (aref *cafe-id-counts* id) 1))))
  :otherwise ((cafe-note-unknown-call id)
              (setf (aref (ppu-gpr cpu) 3) 0)))
