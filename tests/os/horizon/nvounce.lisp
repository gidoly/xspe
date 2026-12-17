;; nvdrv for the Switch 2 (src/os/horizon/service/nvdrv.lisp, nvmem.lisp with the GPU model ga10f,
;; src/dev/gpu/nvgpu/model/ga10f.lisp, and the Switch 2's parameters, src/sys/ounce/params.lisp) through sm, with the
;; Switch 2's cases and values of ScarletNX's tests/nvdrv_service.c at 6954af42 ([SCARLETNX]): each "ok" line checks
;; what ScarletNX's test checks there, named by its function, or what its nvdrv.c answers (named). Then what only
;; the kit checks: the Switch's request of the characteristics still the GM20B's, and the GPU addresses of the
;; allocator and of a map at a fixed offset below the end of the guest's space.
(in-package :os.horizon.ipc)

(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x3000))
(defconstant +x+ (+ +buf+ #x5000))
(defun put (off v) (ww32 (+ +in+ off) v))
(defun put64 (off v) (ww64 (+ +in+ off) v))
(defun got (off) (wr32 (+ +out+ off)))
(defun got64 (off) (wr64 (+ +out+ off)))
(defun clear-in (n) (dotimes (i n) (ww8 (+ +in+ i) 0)))
(defun bfill (a n v) (dotimes (i n) (ww8 (+ a i) v)))

(boot)
(defparameter *nv* (open-service "nvdrv"))

(defun nv-open (path)
  (put-string +x+ path 64)
  (request 4 0 '() :a (list (list +x+ (length path))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (list (reply32 0) (reply32 1)))
;; Ioctl (1) with N bytes in and out -> the NvError; Ioctl3 (12) a second output of XN bytes at X. Each
;; AutoSelect buffer goes as the SDK sends it: in the A or B list, and an empty X descriptor beside the input.
(defun io (fd req n &key (cmd 1) (x 0) (xn 0) (nout n))
  (request 4 cmd (list fd req)
           :x (list (list 0 0 0))
           :a (list (list +in+ n))
           :b (append (list (list +out+ nout)) (when (= cmd 12) (list (list x xn)))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))
(defun nv-close (fd)
  (request 4 2 (list fd))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))
(defun dev (fd) (aref os.horizon.service::*nvf-dev* fd))
(defun tsg-of (fd) (list (aref os.horizon.service::*nvf-tsg* fd) (aref os.horizon.service::*nvf-subctx* fd)))

(format t "~%---- the TSG (main: the channel fds that a TSG groups)~%")
(defparameter *gpu* (first (nv-open "/dev/nvhost-gpu")))
(defparameter *ctrlgpu* (first (nv-open "/dev/nvhost-ctrl-gpu")))
(defparameter *ctrl* (first (nv-open "/dev/nvhost-ctrl")))
(defparameter *tsg* (first (nv-open "/dev/nvhost-tsg-gpu")))
(check "fds 1 to 4: nvhost-gpu, nvhost-ctrl-gpu, nvhost-ctrl, nvhost-tsg-gpu"
       (list *gpu* *ctrlgpu* *ctrl* *tsg* (mapcar #'dev '(1 2 3 4))) '(1 2 3 4 (5 4 3 7)))
(defun bind-ex (ch sub) (clear-in 24) (put 0 ch) (put 4 sub) (io *tsg* #xC018540B 24))
(defun tsg-io (cmd ch) (clear-in 4) (put 0 ch) (io *tsg* cmd 4))
(check "BIND_CHANNEL_EX of the GPU fd, subcontext 7" (list (bind-ex *gpu* 7) (tsg-of *gpu*)) (list 0 (list *tsg* 7)))
(check "a second bind: InvalidState" (bind-ex *gpu* 7) 8)
(check "subcontext 64: BadParameter" (bind-ex *gpu* 64) 4)
(check "UNBIND_CHANNEL" (list (tsg-io #xC0045402 *gpu*) (tsg-of *gpu*)) '(0 (0 0)))
(check "bound again" (bind-ex *gpu* 7) 0)
(check "the TSG's close ends the binding" (list (nv-close *tsg*) (tsg-of *gpu*)) '(0 (0 0)))
;; past ScarletNX's checks: its other refusals (ioctl_tsg)
(setq *tsg* (first (nv-open "/dev/nvhost-tsg-gpu")))
(check "BIND_CHANNEL of an fd that is no channel, and of one past the table: BadParameter"
       (list (tsg-io #xC0045401 *ctrl*) (tsg-io #xC0045401 300)) '(4 4))
(check "BIND_CHANNEL, then UNBIND_CHANNEL from another TSG: BadParameter"
       (let ((other (first (nv-open "/dev/nvhost-tsg-gpu"))))
         (list (tsg-io #xC0045401 *gpu*) (progn (clear-in 4) (put 0 *gpu*) (io other #xC0045402 4))
               (tsg-of *gpu*) (nv-close other)))
       (list 0 4 (list *tsg* 0) 0))
(clear-in 24) (put 0 *gpu*) (put 4 1) (put 20 1)
(check "BIND_CHANNEL_EX with a reserved byte set: BadParameter" (io *tsg* #xC018540B 24) 4)
(check "command 8: a word that is not 0" (list (tsg-io #xC0045408 1) (tsg-io #xC0045408 0)) '(0 4))
(check "another command: NotImplemented" (tsg-io #xC0045403 0) 1)
(check "the channel's close ends its binding" (let ((g (first (nv-open "/dev/nvhost-gpu"))))
                                                (list (tsg-io #xC0045401 g) (tsg-of g) (nv-close g) (tsg-of g)))
       (list 0 (list *tsg* 0) 0 '(0 0)))

;;; test_ioctl3, the Switch 2's requests
(format t "~%---- nvhost-ctrl-gpu (test_ioctl3)~%")
(clear-in #xE0) (put64 0 #xD0)
(bfill +x+ #xE0 #xCC)
(check "the 0xE0 request: the Ampere's characteristics in the second output only"
       (list (io *ctrlgpu* #xC0E04705 #xE0 :cmd 12 :x +x+ :xn #xD0) (got64 0) (wr32 +x+) (wr32 (+ +x+ 4))
             (wr32 (+ +x+ #x5C)) (wr64 (+ +x+ #xA8)) (wr8 (+ +x+ #xD0)) (got 16))
       '(0 #xD0 #x170 #xE #xC797 #x6761313066 #xCC 0))
(clear-in #xE8) (put64 0 #xD8)
(bfill +x+ #xE0 #xCC)
(check "the 0xE8 request (HOS 22.0.0+): 0xD8 bytes of the Ampere's characteristics in the second output"
       (list (io *ctrlgpu* #xC0E84705 #xE8 :cmd 12 :x +x+ :xn #xD8) (got64 0) (wr32 +x+) (wr32 (+ +x+ 4))
             (wr32 (+ +x+ #x5C)) (wr64 (+ +x+ #xA8)) (wr64 (+ +x+ #xD0)) (wr8 (+ +x+ #xD8)) (got 16))
       '(0 #xD8 #x170 #xE #xC797 #x6761313066 0 #xCC 0))
(check "its classes (2D, 3D, compute, GPFIFO, I2M, copy), SM versions, GPU VA bits (gpu_characteristics_s2)"
       (list (loop for o from #x58 to #x6C by 4 collect (wr32 (+ +x+ o))) (wr32 (+ +x+ #x3C)) (wr32 (+ +x+ #x40))
             (wr32 (+ +x+ #x48)) (wr32 (+ +x+ #x20)))
       '((#x902D #xC797 #xC7C0 #xC76F #xA140 #xC7B5) #x808 #x806 #x28 6))
;; past ScarletNX's checks: the rest of gpu_characteristics_s2's words
(check "its ioctl limits (eight u16 at 0x70), the chip's counts and masks"
       (list (loop for o from #x70 to #x7C by 4 collect (wr32 (+ +x+ o))) (wr32 (+ +x+ 8)) (wr64 (+ +x+ #x10))
             (wr32 (+ +x+ #x30)) (wr32 (+ +x+ #x44)) (wr64 (+ +x+ #x50))
             (loop for o in '(#x84 #x8C #x90 #xB4 #xB8 #xBC #xC0 #xC8) collect (wr32 (+ +x+ o))))
       '((#x000F001F #x0021002B #xFFFF000D #xFFFFFFFF) #xA1 #x100000 #x15 #x60 #x935FAF1EDC0155
         (1 1 4 2 #x40 3 7 1)))
(bfill +x+ 24 #xCC)
(check "NUM_VSMS in its read and write form: {gpc, tpc} of twelve SMs in 24 bytes"
       (list (io *ctrlgpu* #xC0084713 8 :cmd 12 :x +x+ :xn 24) (wr64 +x+) (wr8 (+ +x+ 22)) (wr8 (+ +x+ 23)))
       '(0 #x0100010000000000 0 5))
(check "GET_ENGINE_INFO: graphics, copy, async copy (16 bytes each)"
       (list (io *ctrlgpu* #xC010471F 16 :cmd 12 :x +x+ :xn 48) (got 0) (wr32 +x+) (wr32 (+ +x+ 16))
             (wr32 (+ +x+ 32)) (wr32 (+ +x+ 40)))
       '(0 48 0 1 2 2))
(clear-in #x18) (bfill +x+ 8 #xCC)
(check "GET_TPC_MASKS: six TPCs" (list (io *ctrlgpu* #xC0184706 #x18 :cmd 12 :x +x+ :xn 4) (got 16) (wr32 +x+)
                                       (wr8 (+ +x+ 4)))
       '(0 #x3F #x3F #xCC))
;; past ScarletNX's checks: the Switch's request answers as before, the GM20B's (gpu_characteristics)
(clear-in #xB0) (put64 0 #xA0)
(check "the 0xB0 request: the GM20B's characteristics, as ScarletNX answers it"
       (list (io *ctrlgpu* #xC0B04705 #xB0 :cmd 12 :x +x+ :xn #xA0) (wr32 +x+) (got (+ 16 92)) (got (+ 16 100)))
       '(0 #x120 #xB197 #xB06F))

(format t "~%---- nvhost-gpu: OPEN, GET_USER_SYNCPOINT, SET_PREEMPTION_MODE~%")
(check "OPEN" (io *gpu* #xC0044820 4) 0)
(clear-in 16) (bfill +out+ 16 #xCC)
(check "GET_USER_SYNCPOINT: GPU address in the allocator's range, the channel's syncpoint"
       (list (io *gpu* #xC010481E 16) (<= +as-size+ (got64 0) (- (ash 1 40) #x10000))
             (= (got 8) (aref os.horizon.service::*nvf-chan* *gpu*))
             (<= 20 (got 8) 127))
       '(0 t t t))
(check "its 8-byte form: BadParameter" (io *gpu* #xC008481E 8) 4)
(clear-in 8) (put 0 1) (put 4 2) (bfill +out+ 8 #xCC)
(check "SET_PREEMPTION_MODE" (list (io *gpu* #xC008481F 8) (got 0) (got 4)) '(0 1 2))
(check "SET_PREEMPTION_MODE 4-byte form: BadParameter" (io *gpu* #xC004481F 4) 4)

;;; test_gmmu_own_addresses, through nvhost-as-gpu (ScarletNX's checks are of gmmu_space_alloc, the NVN side)
(format t "~%---- nvhost-as-gpu: the GPU addresses below the guest's end (test_gmmu_own_addresses)~%")
(defparameter *as* (first (nv-open "/dev/nvhost-as-gpu")))
(defparameter *nvmap* (first (nv-open "/dev/nvmap")))
;; +AS-SIZE+ is hipc.lisp's: (ash 1 +aspace-bits+)
(defun as (cmd n) (io *as* (logior #xC0000000 (ash n 16) (ash #x41 8) cmd) n))
(defun tr (gva) (dev.gpu.nvgpu:gmmu-translate gva))
(defun nvmap (cmd n) (io *nvmap* (logior #xC0000000 (ash n 16) (ash 1 8) cmd) n))
(defun nvmap-new (size addr)
  (clear-in 32) (put 0 size) (nvmap 1 8)
  (let ((h (got 4)))
    (clear-in 32) (put 0 h) (put64 24 addr) (nvmap 4 32)
    h))
(defun alloc-space (pages page &optional (flags 0) (field 0))
  (clear-in 24) (put 0 pages) (put 4 page) (put 8 flags) (put64 16 field)
  (list (as 2 24) (got64 16)))
(defun free-space (gva pages page) (clear-in 16) (put64 0 gva) (put 8 pages) (put 12 page) (as 3 16))
(defconstant +s+ #x140000000)
(defconstant +n+ #x3C0000)
(check "the free ranges start at the first unit, not at the split"
       (list (aref os.horizon.service::*va-a* 0) os.horizon.service::va-lo) '(#x10000 #x10000))
(check "the allocator's own addresses start past the guest's space (AS_SIZE)"
       (let ((r (alloc-space 1 #x10000))) (list (first r) (>= (second r) +as-size+))) '(0 t))
(check "a fixed ALLOC_SPACE at a guest address below it"
       (first (alloc-space (floor +n+ #x1000) #x1000 1 +s+)) 0)
(defparameter *h* (nvmap-new #x4000 #x10000))
(clear-in 40) (put 0 1) (put 8 *h*) (put64 24 #x4000) (put64 32 +s+)
(check "MAP_BUFFER_EX at that fixed offset: the GPU address is the guest's"
       (list (as 6 40) (got64 32) (tr +s+) (tr (+ +s+ #x3FFF))) (list 0 +s+ #x10000 #x13FFF))
(check "FREE_SPACE gives the range back to the free ranges"
       (list (free-space +s+ (floor +n+ #x1000) #x1000) (tr +s+)
             (loop for k below os.horizon.service::*va-n*
                   thereis (and (<= (aref os.horizon.service::*va-a* k) +s+)
                                (>= (aref os.horizon.service::*va-e* k) (+ +s+ +n+)))))
       '(0 0 t))
(check "four more of the allocator's: each past the guest's space"
       (loop repeat 4 collect (let ((r (alloc-space 16 #x10000))) (and (= (first r) 0) (>= (second r) +as-size+))))
       '(t t t t))
(clear-in 64) (put 0 #x10000) (put64 16 #x8000000) (put64 24 #xC000000000)
(as 9 40)
(clear-in 64) (as 8 64)
(check "GET_VA_REGIONS after ALLOC_AS_EX with a zero split: the whole range as 4 KiB pages"
       (list (got 8) (got64 16) (got 24) (got64 32) (got64 40) (got64 56))
       (list 24 #x8000000 #x1000 (ash (- #xC000000000 #x8000000) -12) #xC000000000 0))
(clear-in 64) (bfill +x+ 48 #xCC)
(check "GET_VA_REGIONS Ioctl3 with a zero split writes 24 bytes in the second output"
       (list (io *as* #xC0404108 64 :cmd 12 :x +x+ :xn 48) (got 8) (wr64 +x+) (wr32 (+ +x+ 8))
             (wr64 (+ +x+ 16)) (wr8 (+ +x+ 24)))
       (list 0 24 #x8000000 #x1000 (ash (- #xC000000000 #x8000000) -12) #xCC))
(defparameter *as2* (first (nv-open "/dev/nvhost-as-gpu")))
(clear-in 64) (put 0 4) (put 4 1) (put64 16 #x8000000) (put64 24 #xA000000000)
(io *as2* #x40284109 40)
(clear-in 64) (bfill +x+ 48 #xCC)
(check "a second nvhost-as-gpu fd keeps its own zero-split range and 24-byte GET_VA_REGIONS"
       (list (io *as2* #xC0404108 64 :cmd 12 :x +x+ :xn 48) (got 8) (wr64 +x+) (wr32 (+ +x+ 8))
             (wr64 (+ +x+ 16)) (wr8 (+ +x+ 24))
             (progn (clear-in 64) (as 8 64) (list (got 8) (got64 32))))
       (list 0 24 #x8000000 #x1000 (ash (- #xA000000000 #x8000000) -12) #xCC
             (list 24 (ash (- #xC000000000 #x8000000) -12))))
(nv-close *as2*)

(format t "~%---- nvhost-as-gpu: GET_SYNC_RO_MAP and syncpoint shim~%")
(clear-in 16) (bfill +out+ 16 #xCC)
(check "GET_SYNC_RO_MAP returns 0x1000000, stride 4, count 192"
       (list (as #x0B 16) (got64 0) (got 8) (got 12))
       '(0 #x1000000 4 192))
(defparameter *shim-h* (nvmap-new #x1000 #x20000))
(clear-in 40) (put 0 1) (put 8 *shim-h*) (put64 24 #x1000) (put64 32 #x1000000)
(check "MAP_BUFFER_EX at 0x1000000 binds the syncpoint shim CPU page"
       (list (as 6 40) (got64 32) os.horizon.service::*nv-sync-shim-cpu*)
       '(0 #x1000000 #x20000))
(clear-in 4) (put 0 3)
(io *ctrl* #xC0040015 4)                                ; SYNCPT_INCR syncpoint 3
(check "syncpoint shim tracks syncpoint value at id * 4"
       (wr32 (+ #x20000 (* 3 4))) 1)
(clear-in 8) (put64 0 #x1000000)
(check "UNMAP_BUFFER clears the syncpoint shim CPU page"
       (list (as 5 8) os.horizon.service::*nv-sync-shim-cpu*)
       '(0 0))

(format t "~%---- nvhost-tsg-gpu: subcontext MME isolation~%")
(let* ((g0 (first (nv-open "/dev/nvhost-gpu")))
       (g1 (first (nv-open "/dev/nvhost-gpu")))
       (g2 (first (nv-open "/dev/nvhost-gpu"))))
  (bind-ex g0 0)
  (bind-ex g1 1)
  (bind-ex g2 0)
  (clear-in 16) (io g0 #xC010481E 16)
  (clear-in 16) (io g1 #xC010481E 16)
  (clear-in 16) (io g2 #xC010481E 16)
  (let ((c0 (aref os.horizon.service::*nvf-chan* g0))
        (c1 (aref os.horizon.service::*nvf-chan* g1))
        (c2 (aref os.horizon.service::*nvf-chan* g2)))
    (check "different subcontexts in one TSG keep separate MME groups; same subcontext shares"
           (list (= (dev.gpu.nvgpu:mx-mme-group c0) (dev.gpu.nvgpu:mx-mme-group c1))
                 (= (dev.gpu.nvgpu:mx-mme-group c0) (dev.gpu.nvgpu:mx-mme-group c2)))
           '(nil t)))
  (nv-close g2)
  (nv-close g1)
  (nv-close g0))

(format t "~%---- Ounce parity batch: NUM_VSMS read, VSMS_MAPPING, ALLOC_GPFIFO_EX, FREE_SPACE shim, host1x~%")
(clear-in 8) (bfill +out+ 8 #xCC)
(check "GA10F NUM_VSMS read-only returns 12"
       (list (io *ctrlgpu* #x80084713 8) (got 0) (got 4))
       '(0 12 0))
(clear-in 24) (bfill +x+ 24 #xCC)
(check "GA10F VSMS_MAPPING RW returns 24 bytes across 6 TPCs"
       (list (io *ctrlgpu* #xC0184714 24 :cmd 12 :x +x+ :xn 24) (wr8 +x+) (wr8 (+ +x+ 22)) (wr8 (+ +x+ 23)))
       '(0 0 0 5))
(clear-in 32)
(check "ALLOC_GPFIFO_EX (0x18) returns channel syncpoint fence"
       (list (io *gpu* #xC0204818 32) (= (got 12) (aref os.horizon.service::*nvf-chan* *gpu*)))
       '(0 t))
(let ((shim2 (nvmap-new #x1000 #x22000)))
  (clear-in 40) (put 0 1) (put 8 shim2) (put64 24 #x1000) (put64 32 #x1000000)
  (as 6 40)
  (check "FREE_SPACE covering 0x1000000 clears syncpoint shim"
         (list (/= os.horizon.service::*nv-sync-shim-cpu* 0)
               (free-space #x1000000 1 #x1000)
               os.horizon.service::*nv-sync-shim-cpu*)
         '(t 0 0))
  (clear-in 24) (put 0 shim2) (io *nvmap* #xC0180105 24))
(let ((ov (first (nv-open "/dev/nvhost-vic"))))
  (check "Ounce opens /dev/nvhost-vic and closes cleanly"
         (list (dev ov) (nv-close ov))
         '(9 0)))
