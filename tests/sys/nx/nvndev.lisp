;; NVN device, memory pool, buffer, texture and descriptor pool tests.
(in-package :sys.nx.nvn)

(t-reset)

(let ((devb (+ +t-obj-base+ #x000))
      (dev (+ +t-obj-base+ #x040))
      (out (+ +t-obj-base+ #x080))
      (mpb (+ +t-obj-base+ #x100))
      (mp (+ +t-obj-base+ #x140))
      (bufb (+ +t-obj-base+ #x200))
      (buf (+ +t-obj-base+ #x240))
      (texb (+ +t-obj-base+ #x300))
      (tex (+ +t-obj-base+ #x380)))
  ;; device builder & device
  (nvn-device-builder-set-defaults devb)
  (nvn-device-builder-set-flags devb #x101)
  (t-check "device builder flags" (nvn-device-builder-get-flags devb) #x101)
  (t-check "device init" (nvn-device-initialize dev devb) 1)
  (t-check "default origin lower-left" (nvn-device-get-window-origin-mode dev) 0)
  (t-check "default depth minus-w" (nvn-device-get-depth-mode dev) 0)
  (nvn-device-set-window-origin-mode dev 1)
  (nvn-device-set-depth-mode dev 1)
  (t-check "origin upper-left" (nvn-device-get-window-origin-mode dev) 1)
  (t-check "depth zero" (nvn-device-get-depth-mode dev) 1)
  ;; invalid modes refused and old values kept
  (nvn-device-set-window-origin-mode dev 99)
  (nvn-device-set-depth-mode dev 42)
  (t-check "invalid origin kept" (nvn-device-get-window-origin-mode dev) 1)
  (t-check "invalid depth kept" (nvn-device-get-depth-mode dev) 1)
  (t-check "refusals counted" *nvn-refused* 2)
  ;; GetInteger
  (nvn-device-get-integer dev #x00 out)
  (t-check "API major" (nr32 out) 55)
  (nvn-device-get-integer dev #x01 out)
  (t-check "API minor" (nr32 out) 17)
  (nvn-device-get-integer dev #x04 out)
  (t-check "UBO align" (nr32 out) #x100)
  (t-check "extra device info queries"
           (mapcar (lambda (q) (nvn-device-get-integer dev q out) (nr32 out))
                   '(#x31 #x32 #x43 #x45 #x46 #x57 #x61))
           '(5 1 1 1 5 1 1))
  (t-check "memory pool and queue alignment queries"
           (mapcar (lambda (q) (nvn-device-get-integer dev q out) (nr32 out))
                   '(#x3A #x3C #x51 #x5B #x5D))
           '(#x10000 4 #x10000 #x1000 #x1000))
  ;; handles
  (t-check "texture handle" (nvn-device-get-texture-handle dev #x107 #x103) #x110300107)
  (t-check "separate tex handle" (nvn-device-get-separate-texture-handle dev #x25) #x100000025)
  (t-check "separate smp handle" (nvn-device-get-separate-sampler-handle dev #x12) #x1200000)
  (t-check "image handle" (nvn-device-get-image-handle dev #x7) #x7)
  ;; zero-size pools (mem /= 0 and mem = 0) succeed with reserved GPU VA and no GMMU mapping
  (nvn-memory-pool-builder-set-defaults mpb)
  (nvn-memory-pool-builder-set-device mpb dev)
  (nvn-memory-pool-builder-set-storage mpb +t-pool-mem+ 0)
  (nvn-memory-pool-builder-set-flags mpb #x24)
  (t-check "zero-size pool (mem/=0) init" (nvn-memory-pool-initialize mp mpb) 1)
  (let ((gva0 (nvn-memory-pool-get-buffer-address mp)))
    (t-check "zero-size pool (mem/=0) non-zero gpu addr" (/= gva0 0) t)
    (t-check "zero-size pool (mem/=0) size 0" (nvn-memory-pool-get-size mp) 0)
    (t-check "zero-size pool (mem/=0) map" (nvn-memory-pool-map mp) +t-pool-mem+)
    (t-check "zero-size pool (mem/=0) not mapped in GMMU" (gmmu-translate gva0) 0)
    (nvn-pool-sync-range mp 0 4096 t)
    (nvn-pool-sync-range mp 0 4096 nil)
    (nvn-memory-pool-finalize mp)
    (t-check "zero-size pool (mem/=0) finalize clears magic" (nr32 (+ mp +mp-magic+)) 0))
  (nvn-memory-pool-builder-set-defaults mpb)
  (nvn-memory-pool-builder-set-device mpb dev)
  (nvn-memory-pool-builder-set-storage mpb 0 0)
  (nvn-memory-pool-builder-set-flags mpb +nvn-pool-virtual+)
  (t-check "zero-size pool (mem=0) init" (nvn-memory-pool-initialize mp mpb) 1)
  (let ((gva1 (nvn-memory-pool-get-buffer-address mp)))
    (t-check "zero-size pool (mem=0) non-zero gpu addr" (/= gva1 0) t)
    (t-check "zero-size pool (mem=0) size 0" (nvn-memory-pool-get-size mp) 0)
    (t-check "zero-size pool (mem=0) map 0" (nvn-memory-pool-map mp) 0)
    (t-check "zero-size pool (mem=0) not mapped in GMMU" (gmmu-translate gva1) 0)
    (nvn-pool-sync-range mp 0 4096 t)
    (nvn-pool-sync-range mp 0 4096 nil)
    (nvn-memory-pool-finalize mp)
    (t-check "zero-size pool (mem=0) finalize clears magic" (nr32 (+ mp +mp-magic+)) 0))
  ;; memory pool maps into Maxwell GMMU
  (nvn-memory-pool-builder-set-defaults mpb)
  (nvn-memory-pool-builder-set-device mpb dev)
  (nvn-memory-pool-builder-set-storage mpb +t-pool-mem+ #x10000)
  (nvn-memory-pool-builder-set-flags mpb #x24)
  (t-check "pool init" (nvn-memory-pool-initialize mp mpb) 1)
  (let ((gva (nvn-memory-pool-get-buffer-address mp)))
    (nw32 +t-pool-mem+ #xCAFEBABE)
    (t-check "pool readable via Maxwell GMMU" (mx-read32 gva) #xCAFEBABE)
    (t-check "pool size" (nvn-memory-pool-get-size mp) #x10000)
    (t-check "pool flags" (nvn-memory-pool-get-flags mp) #x24)
    (t-check "pool map" (nvn-memory-pool-map mp) +t-pool-mem+)
    ;; buffer
    (nvn-buffer-builder-set-defaults bufb)
    (nvn-buffer-builder-set-device bufb dev)
    (nvn-buffer-builder-set-storage bufb mp #x200 #x400)
    (t-check "buffer init" (nvn-buffer-initialize buf bufb) 1)
    (t-check "buffer gpu addr" (nvn-buffer-get-address buf) (+ gva #x200))
    (t-check "buffer size" (nvn-buffer-get-size buf) #x400)
    (t-check "buffer map" (nvn-buffer-map buf) (+ +t-pool-mem+ #x200))
    ;; texture
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb 1)
    (nvn-texture-builder-set-size-2d texb 64 32)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x1000)
    (t-check "tex align BL" (nvn-texture-builder-get-storage-alignment texb) #x200)
    (t-check "tex size BL" (nvn-texture-builder-get-storage-size texb) 8192)
    (t-check "tex init" (nvn-texture-initialize tex texb) 1)
    (t-check "tex dims" (list (nvn-texture-get-width tex) (nvn-texture-get-height tex) (nvn-texture-get-format tex))
             '(64 32 #x25))
    (t-check "tex gpu addr" (nvn-texture-get-texture-address tex) (+ gva #x1000)))
  (nvn-memory-pool-finalize mp)
  (let ((t0 (nvn-device-get-current-timestamp-in-nanoseconds dev)))
    (sched:clock-skip 1000)
    (t-check "timestamp advances with virtual clock"
             (- (nvn-device-get-current-timestamp-in-nanoseconds dev) t0)
             1000000))
  (setq *maxwell-ticks* #x100000000000000)
  (t-check "large timestamp no overflow"
           (nvn-device-get-current-timestamp-in-nanoseconds dev)
           (nvn-ns-of-ticks #x100000000000000))
  (t-check "null device init refused" (nvn-device-initialize 0 devb) 0)
  (nvn-device-get-integer dev #x00 0)
  (nvn-device-finalize (+ dev #x100))
  (t-check "other device finalize keeps active device" (= *nvn-device* dev) t)
  (nvn-device-finalize dev)
  (t-check "device finalize clears active device" *nvn-device* 0))

;; Guest driver nvnDeviceGetInteger probing via hook-call-guest (API 53.313 + GLSLC 1.5..1.11 + fallback)
(os.horizon.kernel:kernel-reset)
(os.horizon.kernel::vm-reset)
(os.horizon.kernel::vm-change #x10000000 #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rx
                              os.horizon.kernel::ma-all 0)
(os.horizon.kernel::vm-change os.horizon.nn::+hook-base+ #xE000 7 os.horizon.kernel::ms-normal 7
                              os.horizon.kernel::ma-all 0)
(let ((cpu (aref os.horizon.kernel::*k-cpu* 0))
      (out (+ +t-obj-base+ #x080))
      (dev (+ +t-obj-base+ #x040))
      (fn-addr #x10000000)
      (noop-addr #x10000200))
  ;; Synthetic A64 nvnDeviceGetInteger(dev=x0, what=w1, out=x2): answers 53.313 & GLSLC 1.5..1.11
  (let ((pc fn-addr))
    (dolist (pair '((#x00 . 53) (#x01 . 313) (#x2E . 1) (#x2F . 1) (#x30 . 11) (#x31 . 5)))
      (nw32 pc (logior #x7100003F (ash (car pair) 10))) ; cmp w1, #enum
      (nw32 (+ pc 4) #x54000081)                        ; b.ne +16
      (nw32 (+ pc 8) (logior #x52800003 (ash (cdr pair) 5))) ; movz w3, #val
      (nw32 (+ pc 12) #xB9000043)                       ; str w3, [x2]
      (nw32 (+ pc 16) #xD65F03C0)                       ; ret
      (setq pc (+ pc 20)))
    (nw32 pc #xD65F03C0))                               ; ret
  ;; Synthetic A64 nvnBootstrapLoader trampoline at (hook-tramp-at 0) returning #x10000000
  (let ((tramp (os.horizon.nn::hook-tramp-at 0)))
    (nw32 tramp #xD2A20000)                             ; movz x0, #0x1000, lsl #16
    (nw32 (+ tramp 4) #xD65F03C0)                       ; ret
    ;; Synthetic no-op function leaving sentinel untouched
    (nw32 noop-addr #xD65F03C0)                         ; ret
    (t-reset)
    (setq os.horizon.kernel::*thr-current* 0
          os.horizon.kernel::*sched-switch* 0
          os.horizon.kernel::*npdm-is64* 1
          os.horizon.nn::*hook-depth* 1
          os.horizon.nn::*hook-on-kcpu* 1
          os.horizon.nn::*hook-site* 0)
    (setf (aref os.horizon.kernel::*thr-state* 0) os.horizon.kernel::thread-ready
          (aref os.horizon.nn::*hook-site-tramp* 0) 1)
    (nvn-driver-probe-bootstrap cpu)
    (t-check "probed driver API/GLSLC versions"
             (mapcar (lambda (q) (nvn-device-get-integer dev q out) (nr32 out))
                     '(#x00 #x01 #x2E #x2F #x30 #x31 #x04))
             '(53 313 1 1 11 5 #x100))
    ;; Second probe is a no-op (re-entrancy / once-only guard)
    (nw32 tramp #xD65F03C0)
    (nvn-driver-probe-bootstrap cpu)
    (t-check "second bootstrap probe keeps probed API major"
             (progn (nvn-device-get-integer dev #x00 out) (nr32 out))
             53)
    ;; nvn-reset clears probed versions back to GM20B defaults
    (nvn-reset)
    (t-check "nvn-reset restores default API major/minor"
             (list (progn (nvn-device-get-integer dev #x00 out) (nr32 out))
                   (progn (nvn-device-get-integer dev #x01 out) (nr32 out)))
             '(55 17))
    ;; Fallback when guest function leaves sentinel untouched
    (t-check "unwritten sentinel probe returns 0" (nvn-driver-probe-get-integer noop-addr) 0)
    (t-check "unwritten sentinel keeps default API major"
             (progn (nvn-device-get-integer dev #x00 out) (nr32 out))
             55)
    (setq os.horizon.nn::*hook-depth* 0
          os.horizon.nn::*hook-on-kcpu* 0)))
