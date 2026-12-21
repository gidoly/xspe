;;;; spurswkl.lisp - cellSpurs workloads: the instance's workload table, and the kernel for a game's own policy module.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A SPURS instance runs up to 16 workloads. Each has a policy module, an
;;;; SPU program the kernel loads at LS 0xA00 and enters when it gives the
;;;; workload an SPU. A taskset's and a job chain's policy modules are the
;;;; firmware's, which the HLE stands for (spurs.lisp, spursjob.lisp). A
;;;; workload a game adds itself (cellSpursAddWorkloadWithAttribute) brings
;;;; its own policy module: guest code, which runs here on an SPU of the
;;;; pool with the HLE as its kernel.
;;;;
;;;; The workloads' state is the game's CellSpurs, kept as the console keeps
;;;; it: a policy module reads its first line and changes the ready counts
;;;; there with getllar and putllc, and the PPU's functions write the rest.
;;;;
;;;; The kernel. SPU k of an instance gets a slot of the pool the first time
;;;; a workload of a game is ready for it, and keeps it: its local store
;;;; holds the kernel's context at 0x100 and the policy module last loaded,
;;;; as the console's does. The kernel's two entry points hold stop
;;;; instructions the HLE answers: the exit to the kernel (0x808), where the
;;;; next workload is selected and entered, and the selection a policy
;;;; module polls (0x290). With no workload to run the SPU is parked;
;;;; every turn of the scheduler (spurs-dispatch) looks again, as the
;;;; console's idle SPU does when the CellSpurs' first line changes.
;;;;
;;;; The system service workload is not SPU code here. What it does for each
;;;; SPU (a workload's priority on it, whether it can run, the status bits
;;;; of a shutdown) the HLE reads from the CellSpurs when it selects, so a
;;;; change by the PPU reaches every SPU at once.
;;;;
;;;; Not modelled: an instance of the second version (32 workloads), the
;;;; workload trace, the SPU thread group and the handler threads of an
;;;; instance (cellSpursGetInfo gives their ids as 0), a shutdown completion
;;;; hook (kept in the CellSpurs, never called), an exception handler (kept,
;;;; never called: a policy module that stops or halts is said and its SPU
;;;; stays stopped).
;;;;
;;;; The CellSpurs and CellSpursWorkloadAttribute layouts, the checks and
;;;; codes of the PPU's functions, the kernel's context, its selection of a
;;;; workload (the weights), a policy module's registers at entry and the
;;;; system service's work follow RPCS3's cellSpurs.h, cellSpurs.cpp and
;;;; cellSpursSpu.cpp [RPCS3] (facts only). Where the selection there
;;;; compares a workload's unique id with the current workload's id, this
;;;; one compares it with the current unique id, which is what its comment
;;;; says the bit means (the same executable is loaded).

(in-package :sys.ps3.lv2)

(defconstant cell_spurs_policy_module_error_again #x80410801)
(defconstant cell_spurs_policy_module_error_inval #x80410802)
(defconstant cell_spurs_policy_module_error_srch #x80410805)
(defconstant cell_spurs_policy_module_error_perm #x80410809)
(defconstant cell_spurs_policy_module_error_busy #x8041080A)
(defconstant cell_spurs_policy_module_error_stat #x8041080F)
(defconstant cell_spurs_policy_module_error_align #x80410810)
(defconstant cell_spurs_policy_module_error_null_pointer #x80410811)

;; CellSpurs
(defconstant cs-ready #x00)                ; 16 bytes: SPUs each workload asks for
(defconstant cs-idle-request #x10)         ; 16 bytes: idle SPUs each workload asks for
(defconstant cs-contention #x20)           ; 16 bytes: SPUs each workload runs on
(defconstant cs-pending #x30)              ; 16 bytes: SPUs about to switch to each workload
(defconstant cs-min-contention #x40)
(defconstant cs-max-contention #x50)
(defconstant cs-flag #x6C)                 ; the workload flag (u32; 0xFFFFFFFF: not set)
(defconstant cs-signal #x70)               ; u16, bit 15 workload 0
(defconstant cs-srv-message #x72)          ; a bit per SPU: the system service has work on it
(defconstant cs-spu-idling #x73)           ; a bit per SPU
(defconstant cs-flags1 #x74)
(defconstant cs-nspus #x76)
(defconstant cs-flag-receiver #x77)        ; the workload the flag wakes, 0xFF none
(defconstant cs-state #x80)                ; 16 bytes
(defconstant cs-status #x90)               ; 16 bytes: a bit per SPU the workload is active on
(defconstant cs-event #xA0)                ; 16 bytes
(defconstant cs-enabled #xB0)              ; u32, bit 31 workload 0
(defconstant cs-msk-b #xB4)
(defconstant cs-srv-preempt #xC0)
(defconstant cs-sync #x100)                ; 128 bytes per workload
(defconstant cs-sync-handler #x00)         ;   the exception handler and its argument
(defconstant cs-sync-wait #x28)            ;   2 once a thread waits for the shutdown
(defconstant cs-sync-hook #x30)            ;   the shutdown completion hook and its argument
(defconstant cs-trace-buffer #x900)
(defconstant cs-trace-size #x948)
(defconstant cs-info #xB00)                ; 32 bytes per workload
(defconstant cs-info-arg #x08)
(defconstant cs-info-size #x10)
(defconstant cs-info-unique #x14)
(defconstant cs-info-priority #x18)
(defconstant cs-info-sys #xD00)
(defconstant cs-ppu0 #xD20)
(defconstant cs-ppu1 #xD28)
(defconstant cs-spu-tg #xD30)
(defconstant cs-spus #xD34)
(defconstant cs-exception #xD6C)
(defconstant cs-image-entry #xD74)
(defconstant cs-flags #xD80)
(defconstant cs-spu-priority #xD84)
(defconstant cs-ppu-priority #xD88)
(defconstant cs-prefix #xD8C)
(defconstant cs-prefix-size #xD9B)
(defconstant cs-revision #xDA0)
(defconstant cs-sdk-version #xDA4)
(defconstant cs-names #xE00)               ; 16 bytes per workload: class, instance

(defconstant spurs-flag-second-version #x00000004)      ; SAF_SECOND_VERSION
(defconstant spurs-sys-service 32)                      ; the system service's workload id
(defconstant spurs-max-contention 8)

(defconstant wkl-state-non-existent 0)
(defconstant wkl-state-preparing 1)
(defconstant wkl-state-runnable 2)
(defconstant wkl-state-shutting-down 3)
(defconstant wkl-state-removable 4)

(defconstant wkl-poll-ready-count 1)
(defconstant wkl-poll-signal 2)
(defconstant wkl-poll-flag 4)

(defconstant spurs-image-sys-service #x100)

(define-guest-struct cell-spurs-workload-attribute (:pack 4)
  (revision u32) (sdk-version u32) (pm u32) (size u32) (data u64) (priority u8 8)
  (min-contention u32) (max-contention u32) (name-class u32) (name-instance u32) (hook u32) (hook-arg u32))

(define-guest-struct cell-spurs-info (:pack 4)
  (nspus s32) (spu-priority s32) (ppu-priority s32) (exit-if-no-work u8) (spurs2 u8) (pad0 u16)
  (trace-buffer u32) (pad1 u32) (trace-buffer-size u64) (trace-mode u32) (spu-thread-group u32)
  (spu-threads u32 8) (handler-thread0 u64) (handler-thread1 u64) (name-prefix u8 16)
  (name-prefix-length u32) (deadline-miss u32) (deadline-meet u32))
(defconstant cell-spurs-info-size 280)

(define-guest-struct cell-spurs-workload-info (:pack 4)
  (data u64) (priority u8 8) (policy-module u32) (size-policy-module u32) (name-class u32) (name-instance u32)
  (contention u8) (min-contention u8) (max-contention u8) (ready-count u8) (idle-spu-request u8)
  (has-signal u8) (pad u16) (hook u32) (hook-arg u32))

;;; ---- the HLE's tables ---------------------------------------------------------------------

;; the kind of workload w of instance s, at 16 s + w
(declaim (type (simple-array (unsigned-byte 8) (64)) *wkl-kind*))
(defparameter *wkl-kind* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

;; the kernel of SPU k of instance s, at 8 s + k
(defconstant ks-none 0)                    ; no slot of the pool yet
(defconstant ks-idle 1)                    ; parked: no workload to run
(defconstant ks-workload 2)                ; in a policy module
(defconstant ks-stopped 3)                 ; its policy module stopped or halted
(declaim (type (simple-array (unsigned-byte 8) (32)) *ks-state* *ks-slot*)
         (type (simple-array (unsigned-byte 8) (4)) *sp-game-wkl*))
(defparameter *ks-state* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ks-slot* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
;; how many workloads of instance s have a policy module of the game
(defparameter *sp-game-wkl* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
;; the thread (its slot + 1; 0 none) in cellSpursWaitForWorkloadShutdown for workload w of instance s, at 16 s + w
(declaim (type (simple-array (unsigned-byte 8) (64)) *wkl-waiter*))
(defparameter *wkl-waiter* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

;; the kernel's context in the local store
(defconstant ks-ls-context #x100)
(defconstant ks-ls-loc-contention #x180)
(defconstant ks-ls-loc-pending #x190)
(defconstant ks-ls-priority #x1A0)
(defconstant ks-ls-spurs #x1C0)
(defconstant ks-ls-spu-num #x1C8)
(defconstant ks-ls-dma-tag #x1CC)
(defconstant ks-ls-current-addr #x1D0)
(defconstant ks-ls-current-unique #x1D8)
(defconstant ks-ls-current-id #x1DC)
(defconstant ks-ls-exit-addr #x1E0)
(defconstant ks-ls-select-addr #x1E4)
(defconstant ks-ls-module-id #x1E8)
(defconstant ks-ls-spu-idling #x1EB)
(defconstant ks-ls-runnable #x1EC)
(defconstant ks-ls-unique-ids #x220)
(defconstant ks-ls-guid #x280)
(defconstant ks-ls-info #x3FFE0)           ; the entered workload's 32 bytes of the CellSpurs
(defconstant ks-ls-module #xA00)
(defconstant ks-ls-stack #x3FFB0)

(defun wkl-reset ()
  (dotimes (i 64) (setf (aref *wkl-kind* i) wkl-kind-none (aref *wkl-waiter* i) 0))
  (dotimes (i 32) (setf (aref *ks-state* i) ks-none (aref *ks-slot* i) 0))
  (dotimes (i spurs-max) (setf (aref *sp-game-wkl* i) 0)))

(defun ks-ls-u8 (slot addr)
  (declare (type (unsigned-byte 32) slot addr))
  (wrap 32 (isa.spu:spu-ls-load (spu-cpu slot) addr 1)))

(defun ks-ls-put8 (slot addr v)
  (declare (type (unsigned-byte 32) slot addr v))
  (isa.spu:spu-ls-store (spu-cpu slot) addr 1 (ldb (byte 8 0) v))
  (spu-ls-changed slot addr 1))

;; (cs-line-locked spurs offset body...): BODY, a read-modify-write of the
;; CellSpurs' 128-byte line at OFFSET, which the SPUs' policy modules and
;; kernel change with getllar and putllc
(defmacro cs-line-locked (spurs offset &body body)
  `(spu-shared-line (+ ,spurs ,offset) ,@body))

;;; ---- an instance's CellSpurs ----------------------------------------------------------------

(defun spurs-cs-init (spurs revision sdk-version nspus spu-priority ppu-priority flags prefix prefix-size)
  "the CellSpurs of a new instance of the first version"
  (declare (type (unsigned-byte 32) spurs revision sdk-version nspus flags prefix prefix-size)
           (type (signed-byte 32) spu-priority ppu-priority))
  (guest-fill spurs 4096 0)
  (mem-write 32 (+ spurs cs-revision) revision)
  (mem-write 32 (+ spurs cs-sdk-version) sdk-version)
  (mem-write 64 (+ spurs cs-ppu0) #xFFFFFFFF)
  (mem-write 64 (+ spurs cs-ppu1) #xFFFFFFFF)
  (mem-write 32 (+ spurs cs-flags) flags)
  (mem-write 8 (+ spurs cs-prefix-size) prefix-size)
  (unless (= prefix 0) (guest-copy (+ spurs cs-prefix) prefix prefix-size))
  ;; workloads 16 to 31 do not exist in the first version
  (mem-write 32 (+ spurs cs-enabled) #xFFFF)
  (dotimes (i 8) (mem-write 8 (+ spurs cs-srv-preempt i) #xFF))
  (mem-write 64 (+ spurs cs-info-sys) spurs-image-sys-service)
  (mem-write 32 (+ spurs cs-info-sys cs-info-size) #x2200)
  (mem-write 8 (+ spurs cs-info-sys cs-info-unique) #xFF)
  (mem-write 8 (+ spurs cs-nspus) nspus)
  (mem-write 32 (+ spurs cs-spu-priority) (wrap 32 spu-priority))
  (mem-write 32 (+ spurs cs-ppu-priority) (wrap 32 ppu-priority))
  (mem-write 32 (+ spurs cs-image-entry) #x818)
  (mem-write 8 (+ spurs cs-flags1) (if (logtest flags spurs-flag-exit-if-no-work) #x80 0))
  (mem-write 8 (+ spurs cs-flag-receiver) #xFF)
  (mem-write 32 (+ spurs cs-flag) #xFFFFFFFF)
  ;; every SPU's kernel has found nothing to run
  (mem-write 8 (+ spurs cs-spu-idling) (- (ash 1 nspus) 1))
  nil)

(defun wkl-state (spurs wid)
  (declare (type (unsigned-byte 32) spurs wid))
  (mem-read 8 (+ spurs cs-state wid)))

(defun wkl-enabled-p (spurs wid)
  (declare (type (unsigned-byte 32) spurs wid))
  (logtest (mem-read 32 (+ spurs cs-enabled)) (ash #x80000000 (- wid))))

(defun wkl-info (spurs wid)
  "the address of workload WID's 32 bytes of SPURS"
  (declare (type (unsigned-byte 32) spurs wid))
  (+ spurs cs-info (* 32 wid)))

(defun wkl-unique-id (spurs wid pm)
  "the unique id of a workload whose policy module is at PM: that of another
   workload with the same module, else the lowest one no other has"
  (declare (type (unsigned-byte 32) spurs wid pm))
  (let ((used 0) (found 32))
    (declare (type (unsigned-byte 32) used found))
    (dotimes (i spurs-max-workload)
      (when (and (/= i wid) (logtest (mem-read 32 (+ spurs cs-msk-b)) (ash #x80000000 (- i))))
        (let ((u (mem-read 8 (+ (wkl-info spurs i) cs-info-unique))))
          (when (and (= found 32) (= (wrap 32 (mem-read 64 (wkl-info spurs i))) pm)) (setq found u))
          (setq used (logior used (ash 1 u))))))
    (when (= found 32)
      (dotimes (u 32) (when (and (= found 32) (not (logbitp u used))) (setq found u))))
    found))

(defun wkl-free-id (spurs)
  "the id the next workload of the CellSpurs at SPURS gets, or 16 when it has 16"
  (declare (type (unsigned-byte 32) spurs))
  (let ((enabled (mem-read 32 (+ spurs cs-enabled))))
    (dotimes (i spurs-max-workload spurs-max-workload)
      (unless (logtest enabled (ash #x80000000 (- i))) (return i)))))

(defun spurs-wkl-add (s kind pm size data priority min-contention max-contention name-class name-instance
                      hook hook-arg)
  "a new workload of instance S -> its id, or 16 when the instance has 16
   already. PRIORITY is the address of its 8 priorities (0: each one 1)"
  (declare (type (unsigned-byte 32) s kind pm size priority min-contention max-contention name-class
                 name-instance hook hook-arg)
           (type (unsigned-byte 64) data))
  (let* ((spurs (aref *sp-ea* s)) (wid spurs-max-workload))
    (cs-line-locked spurs cs-state
      (setq wid (wkl-free-id spurs))
      (when (< wid spurs-max-workload)
        (mem-write 32 (+ spurs cs-enabled) (logior (mem-read 32 (+ spurs cs-enabled)) (ash #x80000000 (- wid)))))
      0)
    (when (< wid spurs-max-workload)
      (let ((info (wkl-info spurs wid)) (sync (+ spurs cs-sync (* 128 wid))))
        (mem-write 64 info pm)
        (mem-write 64 (+ info cs-info-arg) data)
        (mem-write 32 (+ info cs-info-size) size)
        (dotimes (i 8)
          (mem-write 8 (+ info cs-info-priority i) (if (= priority 0) 1 (mem-read 8 (+ priority i)))))
        (mem-write 64 (+ spurs cs-names (* 16 wid)) name-class)
        (mem-write 64 (+ spurs cs-names (* 16 wid) 8) name-instance)
        (guest-fill sync 128 0)
        (mem-write 64 (+ sync cs-sync-hook) hook)
        (mem-write 64 (+ sync cs-sync-hook 8) hook-arg)
        (mem-write 8 (+ info cs-info-unique) (wkl-unique-id spurs wid pm))
        (cs-line-locked spurs 0
          (mem-write 8 (+ spurs cs-ready wid) 0)
          (mem-write 8 (+ spurs cs-idle-request wid) 0)
          (mem-write 8 (+ spurs cs-contention wid) 0)
          (mem-write 8 (+ spurs cs-pending wid) 0)
          (mem-write 8 (+ spurs cs-min-contention wid) (min min-contention spurs-max-contention))
          (mem-write 8 (+ spurs cs-max-contention wid) (min max-contention spurs-max-contention))
          (mem-write 16 (+ spurs cs-signal)
                     (logand (mem-read 16 (+ spurs cs-signal)) (lognot (ash #x8000 (- wid)))))
          (when (= (mem-read 8 (+ spurs cs-flag-receiver)) wid) (mem-write 8 (+ spurs cs-flag-receiver) #xFF))
          0)
        (cs-line-locked spurs cs-state
          (mem-write 8 (+ spurs cs-status wid) 0)
          (mem-write 8 (+ spurs cs-event wid) (if (= hook 0) 0 2))
          (mem-write 32 (+ spurs cs-msk-b) (logior (mem-read 32 (+ spurs cs-msk-b)) (ash #x80000000 (- wid))))
          (mem-write 8 (+ spurs cs-state wid) wkl-state-runnable)
          0)
        (setf (aref *wkl-kind* (+ (* 16 s) wid)) kind (aref *wkl-waiter* (+ (* 16 s) wid)) 0)
        (when (= kind wkl-kind-game) (setf (aref *sp-game-wkl* s) (+ (aref *sp-game-wkl* s) 1)))
        (spurs-log "spurs: workload " (udec wid) " of instance " (hex spurs 8) ": policy module " (hex pm 8) " of "
                   (udec size) " bytes, unique id " (udec (mem-read 8 (+ info cs-info-unique))))))
    wid))

(defun spurs-wkl-remove (s wid)
  "workload WID of instance S is no more: its id can be given again"
  (declare (type (unsigned-byte 32) s wid))
  (let ((spurs (aref *sp-ea* s)) (m (lognot (ash #x80000000 (- wid)))))
    (cs-line-locked spurs cs-state
      (mem-write 8 (+ spurs cs-state wid) wkl-state-non-existent)
      (mem-write 32 (+ spurs cs-enabled) (logand (mem-read 32 (+ spurs cs-enabled)) m))
      (mem-write 32 (+ spurs cs-msk-b) (logand (mem-read 32 (+ spurs cs-msk-b)) m))
      0)
    (when (= (aref *wkl-kind* (+ (* 16 s) wid)) wkl-kind-game)
      (setf (aref *sp-game-wkl* s) (- (aref *sp-game-wkl* s) 1)))
    (setf (aref *wkl-kind* (+ (* 16 s) wid)) wkl-kind-none)
    nil))

(defun wkl-check (spurs wid)
  "CELL_OK, or the error of a call on workload WID of the CellSpurs at SPURS"
  (declare (type (unsigned-byte 32) spurs wid))
  (cond ((= spurs 0) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand spurs 127) 0) cell_spurs_policy_module_error_align)
        ((= (spurs-find spurs) spurs-max) cell_spurs_policy_module_error_stat)
        ((>= wid spurs-max-workload) cell_spurs_policy_module_error_inval)
        ((not (wkl-enabled-p spurs wid)) cell_spurs_policy_module_error_srch)
        ((/= (mem-read 32 (+ spurs cs-exception)) 0) cell_spurs_policy_module_error_stat)
        (t cell_ok)))

;;; ---- the kernel: which workload an SPU runs ------------------------------------------------

(defun ks-loc (s k addr)
  "byte ADDR of the context of SPU K's kernel of instance S: 0 before it has a local store"
  (declare (type (unsigned-byte 32) s k addr))
  (if (= (aref *ks-state* (+ (* 8 s) k)) ks-none)
      0
      (ks-ls-u8 (aref *ks-slot* (+ (* 8 s) k)) addr)))

(defun ks-current (s k)
  "the workload SPU K of instance S is in: the system service's id when none"
  (declare (type (unsigned-byte 32) s k))
  (if (= (aref *ks-state* (+ (* 8 s) k)) ks-none)
      spurs-sys-service
      (spu-ls-u32 (aref *ks-slot* (+ (* 8 s) k)) ks-ls-current-id)))

(defun wkl-pick (s k poll)
  "the workload the kernel of SPU K of instance S selects now -> its id
   (the system service's: none) shifted left by 8, and the poll status. POLL
   1: a policy module asks, so the SPUs about to switch to a workload count
   as on it. Reads only"
  (declare (type (unsigned-byte 32) s k) (type (unsigned-byte 1) poll))
  (let* ((spurs (aref *sp-ea* s)) (current (ks-current s k))
         (current-unique (if (= (aref *ks-state* (+ (* 8 s) k)) ks-none)
                             32
                             (spu-ls-u32 (aref *ks-slot* (+ (* 8 s) k)) ks-ls-current-unique)))
         (flag-clear (= (mem-read 32 (+ spurs cs-flag)) 0))
         (receiver (mem-read 8 (+ spurs cs-flag-receiver)))
         (signals (mem-read 16 (+ spurs cs-signal)))
         (best spurs-sys-service) (best-weight 0) (status 0))
    (declare (type (unsigned-byte 32) best best-weight status))
    (unless (logbitp k (mem-read 8 (+ spurs cs-srv-message)))
      (dotimes (i spurs-max-workload)
        (let* ((info (wkl-info spurs i))
               (given (mem-read 8 (+ info cs-info-priority k)))
               (priority (if (= given 0) 0 (- 16 given)))
               (contention (wrap 8 (+ (- (mem-read 8 (+ spurs cs-contention i)) (ks-loc s k (+ ks-ls-loc-contention i)))
                                      (if (and (= poll 1) (/= i current))
                                          (- (mem-read 8 (+ spurs cs-pending i))
                                             (ks-loc s k (+ ks-ls-loc-pending i)))
                                          0))))
               (signal (logtest signals (ash #x8000 (- i))))
               (flag (and flag-clear (= receiver i)))
               (ready (min (mem-read 8 (+ spurs cs-ready i)) spurs-max-contention))
               (request (+ ready (min (mem-read 8 (+ spurs cs-idle-request i)) spurs-max-contention))))
          (declare (type (unsigned-byte 32) priority contention ready request))
          (when (and (= (aref *wkl-kind* (+ (* 16 s) i)) wkl-kind-game)
                     (= (wkl-state spurs i) wkl-state-runnable)
                     (/= priority 0)
                     (> (mem-read 8 (+ spurs cs-max-contention i)) contention)
                     (or flag signal (and (/= ready 0) (> request contention))))
            (let ((weight (logior (if (or flag signal (> ready contention)) #x8000 0)
                                  (ash (logand priority #x7F) 8)
                                  (if (= i current) #x80 0)
                                  (if (and (> contention 0) (> (mem-read 8 (+ spurs cs-min-contention i)) contention))
                                      #x40
                                      0)
                                  (ash (logand (- spurs-max-contention contention) #xF) 2)
                                  (if (= (mem-read 8 (+ info cs-info-unique)) current-unique) 2 0)
                                  1)))
              (declare (type (unsigned-byte 32) weight))
              (when (> weight best-weight)
                (setq best i best-weight weight
                      status (logior (if (> ready contention) wkl-poll-ready-count 0)
                                     (if signal wkl-poll-signal 0)
                                     (if flag wkl-poll-flag 0)))))))))
    (logior (ash best 8) status)))

(defun ks-service (s k slot)
  "the system service's turn on SPU K of instance S (its message bit is
   set): a workload that shuts down is no longer active on this SPU, and
   can be removed once it is active on none"
  (declare (type (unsigned-byte 32) s k slot) (ignorable slot))
  (let ((spurs (aref *sp-ea* s)))
    (cs-line-locked spurs 0
      (mem-write 8 (+ spurs cs-srv-message) (logand (mem-read 8 (+ spurs cs-srv-message)) (lognot (ash 1 k))))
      0)
    (dotimes (i spurs-max-workload)
      (when (= (wkl-state spurs i) wkl-state-shutting-down)
        (let ((left (cs-line-locked spurs cs-state
                      (let ((v (logand (mem-read 8 (+ spurs cs-status i)) (lognot (ash 1 k)))))
                        (mem-write 8 (+ spurs cs-status i) v)
                        (when (= v 0)
                          (mem-write 8 (+ spurs cs-state i) wkl-state-removable)
                          (mem-write 8 (+ spurs cs-event i) (logior (mem-read 8 (+ spurs cs-event i)) 1)))
                        v))))
          (when (= left 0)
            (spurs-log "spurs: workload " (udec i) " of instance " (hex spurs 8) " has shut down")
            (hle-retry-wake (+ spurs cs-sync (* 128 i)))))))
    nil))

(defun ks-select (s k slot poll)
  "the kernel of SPU K of instance S (pool slot SLOT) selects a workload, as
   wkl-pick finds it, and writes what follows from it to the CellSpurs and
   to its context -> the workload's id shifted left by 8, and the poll
   status. POLL 0: the SPU runs it next; POLL 1: its policy module asked"
  (declare (type (unsigned-byte 32) s k slot) (type (unsigned-byte 1) poll))
  (let* ((spurs (aref *sp-ea* s)) (current (spu-ls-u32 slot ks-ls-current-id)))
    (when (and (= poll 0) (logbitp k (mem-read 8 (+ spurs cs-srv-message)))) (ks-service s k slot))
    (cs-line-locked spurs 0
      (let* ((r (wkl-pick s k poll)) (wid (ash r -8)))
        (ks-ls-put8 slot ks-ls-spu-idling
                    (if (and (= wid spurs-sys-service) (not (logbitp k (mem-read 8 (+ spurs cs-srv-message))))) 1 0))
        (when (or (= poll 0) (= wid current))
          (when (< wid spurs-max-workload)
            (mem-write 16 (+ spurs cs-signal) (logand (mem-read 16 (+ spurs cs-signal)) (lognot (ash #x8000 (- wid))))))
          (when (= wid (mem-read 8 (+ spurs cs-flag-receiver))) (mem-write 32 (+ spurs cs-flag) #xFFFFFFFF)))
        (dotimes (i spurs-max-workload)
          (let ((mine (ks-ls-u8 slot (+ ks-ls-loc-contention i))) (mine-pending (ks-ls-u8 slot (+ ks-ls-loc-pending i))))
            (cond
              ((= poll 0)
               (mem-write 8 (+ spurs cs-contention i)
                          (wrap 8 (+ (- (mem-read 8 (+ spurs cs-contention i)) mine) (if (= i wid) 1 0))))
               (mem-write 8 (+ spurs cs-pending i) (wrap 8 (- (mem-read 8 (+ spurs cs-pending i)) mine-pending)))
               (ks-ls-put8 slot (+ ks-ls-loc-contention i) (if (= i wid) 1 0))
               (ks-ls-put8 slot (+ ks-ls-loc-pending i) 0))
              (t
               (let ((switch (and (/= wid current) (= i wid))))
                 (mem-write 8 (+ spurs cs-pending i)
                            (wrap 8 (+ (- (mem-read 8 (+ spurs cs-pending i)) mine-pending) (if switch 1 0))))
                 (ks-ls-put8 slot (+ ks-ls-loc-pending i) (if switch 1 0)))))))
        (when (= poll 0)
          (spu-ls-put32 slot ks-ls-current-id wid)
          (mem-write 8 (+ spurs cs-spu-idling)
                     (if (= wid spurs-sys-service)
                         (logior (mem-read 8 (+ spurs cs-spu-idling)) (ash 1 k))
                         (logand (mem-read 8 (+ spurs cs-spu-idling)) (lognot (ash 1 k))))))
        ;; the kernel leaves the CellSpurs' first line at the start of its context
        (spu-ls-from-mem slot ks-ls-context spurs 128)
        r))))

(defun ks-start (s k)
  "a slot of the pool for the kernel of SPU K of instance S, its context as
   the kernel's entry leaves it -> the slot, or SPU-MAX when the pool has none"
  (declare (type (unsigned-byte 32) s k))
  (let ((slot (spu-alloc spu-owner-wkl (+ (* 8 s) k))) (spurs (aref *sp-ea* s)))
    (unless (= slot spu-max)
      (spu-ls-put64 slot ks-ls-spurs spurs)
      (spu-ls-put32 slot ks-ls-spu-num k)
      (spu-ls-put32 slot ks-ls-dma-tag 31)
      (spu-ls-put32 slot ks-ls-current-unique 32)
      (spu-ls-put32 slot ks-ls-current-id spurs-sys-service)
      (spu-ls-put32 slot ks-ls-exit-addr spurs-ls-exit)
      (spu-ls-put32 slot ks-ls-select-addr spurs-ls-select)
      (spu-ls-put32 slot #x1F0 #xF0020000)
      (spu-ls-put32 slot #x200 #x20000)
      (spu-ls-put32 slot ks-ls-guid #x423A3A02)
      (spu-ls-put32 slot (+ ks-ls-guid 4) #x43F43A82)
      (spu-ls-put32 slot (+ ks-ls-guid 8) #x43F26502)
      (spu-ls-put32 slot (+ ks-ls-guid 12) #x420EB382)
      ;; the kernel's entry points: stops the HLE answers
      (spu-ls-put32 slot spurs-ls-exit spurs-ls-exit)
      (spu-ls-put32 slot spurs-ls-select spurs-ls-select)
      (setf (aref *ks-slot* (+ (* 8 s) k)) slot (aref *ks-state* (+ (* 8 s) k)) ks-idle)
      (spurs-log "spurs: SPU " (udec k) " of instance " (hex spurs 8) " is SPU " (udec slot) " of the pool"))
    slot))

(defun spurs-spu-free (s k)
  "release instance-local SPU K of SPURS instance S"
  (declare (type (unsigned-byte 32) s k))
  (when (< k 8)
    (setf (aref *sp-spu-busy* s) (logand (aref *sp-spu-busy* s) (lognot (ash 1 k))))))

(defun spurs-spu-claim (s wid pref)
  "claim a free instance-local SPU k in 0..nspus-1 of SPURS instance S on
   which workload WID has non-zero priority, preferring PREF (< 8) when free
   and eligible -> k, or 8 when none is free"
  (declare (type (unsigned-byte 32) s wid pref))
  (let* ((spurs (aref *sp-ea* s)) (n (aref *sp-nspu* s)) (busy (aref *sp-spu-busy* s))
         (pbase (+ (wkl-info spurs wid) cs-info-priority))
         (chosen 8))
    (declare (type (unsigned-byte 32) chosen))
    (when (and (< pref n) (not (logbitp pref busy)) (> (mem-read 8 (+ pbase pref)) 0))
      (setq chosen pref))
    (when (= chosen 8)
      (dotimes (k n)
        (when (and (= chosen 8) (not (logbitp k busy)) (> (mem-read 8 (+ pbase k)) 0))
          (setq chosen k))))
    (when (< chosen 8)
      (setf (aref *sp-spu-busy* s) (logior busy (ash 1 chosen))))
    chosen))

(defun ks-enter (s k slot r)
  "the kernel of SPU K of instance S enters the workload it selected (R, of
   ks-select), or parks the SPU when that is none"
  (declare (type (unsigned-byte 32) s k slot r))
  ;; a module is entered, and the kernel is come back to, with the
  ;; interrupts disabled: the vector at LS 0 is the module's own
  (setf (isa.spu:spu-ie (spu-cpu slot)) 0)
  (let* ((spurs (aref *sp-ea* s)) (wid (ash r -8)))
    (cond
      ((= wid spurs-sys-service)
       (spurs-spu-free s k)
       (setf (aref *ks-state* (+ (* 8 s) k)) ks-idle)
       (spu-park slot))
      (t
       (setf (aref *sp-spu-busy* s) (logior (aref *sp-spu-busy* s) (ash 1 k)))
       (let* ((info (wkl-info spurs wid)) (pm (wrap 32 (mem-read 64 info))))
         (spu-ls-from-mem slot ks-ls-info info 32)
         (dotimes (i spurs-max-workload)
           (let ((given (mem-read 8 (+ (wkl-info spurs i) cs-info-priority k))))
             (ks-ls-put8 slot (+ ks-ls-priority i) (if (= given 0) 0 (- 16 given)))
             (ks-ls-put8 slot (+ ks-ls-unique-ids i) (mem-read 8 (+ (wkl-info spurs i) cs-info-unique)))))
         (let ((runnable 0))
           (declare (type (unsigned-byte 32) runnable))
           (dotimes (i spurs-max-workload)
             (when (= (wkl-state spurs i) wkl-state-runnable) (setq runnable (logior runnable (ash #x8000 (- i))))))
           (spu-ls-put16 slot ks-ls-runnable runnable))
         (unless (= (wrap 32 (isa.spu:spu-ls-load (spu-cpu slot) (+ ks-ls-current-addr 4) 4)) pm)
           (spu-ls-from-mem slot ks-ls-module pm (min (mem-read 32 (+ info cs-info-size)) (- #x40000 ks-ls-module)))
           (spu-ls-put64 slot ks-ls-current-addr pm)
           (spu-ls-put32 slot ks-ls-current-unique (mem-read 8 (+ info cs-info-unique))))
         (spu-ls-put16 slot ks-ls-module-id 0)
         (spu-set-reg-word slot 0 spurs-ls-exit)
         (spu-set-reg-word slot 1 ks-ls-stack)
         (spu-set-reg-word slot 3 ks-ls-context)
         (spu-set-reg slot 4 (ash (mem-read 64 (+ info cs-info-arg)) 64))
         (spu-set-reg-word slot 5 (logand r #xFF))
         (setf (aref *ks-state* (+ (* 8 s) k)) ks-workload)
         (spurs-log "spurs: SPU " (udec k) " of instance " (hex spurs 8) " enters workload " (udec wid)
                    ", poll status " (udec (logand r #xFF)))
         (spu-go slot ks-ls-module))))
    nil))

(defun wkl-wanted-p (spurs)
  "can a workload of the CellSpurs at SPURS want an SPU: a ready count, a signal or the flag is set"
  (declare (type (unsigned-byte 32) spurs))
  (or (/= (mem-read 64 (+ spurs cs-ready)) 0) (/= (mem-read 64 (+ spurs cs-ready 8)) 0)
      (/= (mem-read 16 (+ spurs cs-signal)) 0)
      (and (= (mem-read 32 (+ spurs cs-flag)) 0) (/= (mem-read 8 (+ spurs cs-flag-receiver)) #xFF))))

(defun wkl-dispatch ()
  "each SPU of an instance that is in no workload selects one, if one of a game's is ready for it"
  (dotimes (s spurs-max)
    (when (and (/= (aref *sp-ea* s) 0) (/= (aref *sp-game-wkl* s) 0) (wkl-wanted-p (aref *sp-ea* s)))
      (dotimes (k (aref *sp-nspu* s))
        (let ((state (aref *ks-state* (+ (* 8 s) k))))
          (when (and (or (= state ks-none) (= state ks-idle))
                     (not (logbitp k (aref *sp-spu-busy* s)))
                     (/= (ash (wkl-pick s k 0) -8) spurs-sys-service))
            (let ((slot (if (= state ks-none) (ks-start s k) (aref *ks-slot* (+ (* 8 s) k)))))
              (unless (= slot spu-max)
                (ks-enter s k slot (ks-select s k slot 0))))))))))

(defun wkl-spu-stop (slot halted)
  "the SPU of a kernel stopped (HALTED 0) or halted (1)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 1) halted))
  (let* ((tag (aref *spu-tag* slot)) (s (ash tag -3)) (k (logand tag 7)) (cpu (spu-cpu slot))
         (pc (isa.spu:spu-pc cpu)))
    (cond
      ((and (= halted 0) (= pc (+ spurs-ls-exit 4)))
       (ks-enter s k slot (ks-select s k slot 0)))
      ((and (= halted 0) (= pc (+ spurs-ls-select 4)))
       ;; r3: 0 the kernel's own call, else a poll; the id and the status come back in r3's first doubleword
       (let ((r (ks-select s k slot (if (= (spu-reg-word slot 3) 0) 0 1))))
         (spu-set-reg slot 3 (ash (logior (ash (ash r -8) 32) (logand r #xFF)) 64))
         (spu-go slot (logand (spu-reg-word slot 0) #x3FFFC))))
      (t
       (lib:say 1 "spurs: the policy module of workload " (udec (spu-ls-u32 slot ks-ls-current-id)) " of instance "
                (hex (aref *sp-ea* s) 8) " stopped on SPU " (udec k) " at " (hex pc 5) ", stop code "
                (hex (isa.spu:spu-stop-code cpu) 4) ", halted " (udec halted)
                "; the SPU stays stopped (no exception handler is called)")
       (spurs-spu-free s k)
       (setf (aref *ks-state* (+ (* 8 s) k)) ks-stopped)))))

(defun wkl-instance-end (s)
  "instance S is finalized: its kernels' SPUs go back to the pool"
  (declare (type (unsigned-byte 32) s))
  (dotimes (k 8)
    (unless (= (aref *ks-state* (+ (* 8 s) k)) ks-none)
      (spu-release (aref *ks-slot* (+ (* 8 s) k)))
      (setf (aref *ks-state* (+ (* 8 s) k)) ks-none)))
  (dotimes (w spurs-max-workload) (setf (aref *wkl-kind* (+ (* 16 s) w)) wkl-kind-none))
  (setf (aref *sp-game-wkl* s) 0 (aref *sp-spu-busy* s) 0)
  nil)

;;; ---- the PPU's functions ----------------------------------------------------------------------

(defhle "cellSpurs" "_cellSpursWorkloadAttributeInitialize"
    ((attr u32) (revision u32) (sdk-version u32) (pm u32) (size u32) (data u64) (priority u32)
     (min-contention u32) (max-contention u32))
  (cond ((= attr 0) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand attr 7) 0) cell_spurs_policy_module_error_align)
        ((= pm 0) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand pm 15) 0) cell_spurs_policy_module_error_align)
        ((or (= min-contention 0) (/= (logand (mem-read 64 priority) #xF0F0F0F0F0F0F0F0) 0))
         cell_spurs_policy_module_error_inval)
        (t (guest-fill attr 512 0)
           (guest-set cell-spurs-workload-attribute revision attr revision)
           (guest-set cell-spurs-workload-attribute sdk-version attr sdk-version)
           (guest-set cell-spurs-workload-attribute pm attr pm)
           (guest-set cell-spurs-workload-attribute size attr size)
           (guest-set cell-spurs-workload-attribute data attr data)
           (guest-copy (+ attr (guest-offset cell-spurs-workload-attribute priority)) priority 8)
           (guest-set cell-spurs-workload-attribute min-contention attr min-contention)
           (guest-set cell-spurs-workload-attribute max-contention attr max-contention)
           cell_ok)))

(defhle "cellSpurs" "cellSpursWorkloadAttributeSetName" ((attr u32) (name-class u32) (name-instance u32))
  (cond ((= attr 0) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand attr 7) 0) cell_spurs_policy_module_error_align)
        (t (guest-set cell-spurs-workload-attribute name-class attr name-class)
           (guest-set cell-spurs-workload-attribute name-instance attr name-instance)
           cell_ok)))

(defhle "cellSpurs" "cellSpursAddWorkloadWithAttribute" ((spurs u32) (wid u32) (attr u32))
  (let ((s (spurs-find spurs)) (priority (+ attr (guest-offset cell-spurs-workload-attribute priority))))
    (cond ((= attr 0) cell_spurs_policy_module_error_null_pointer)
          ((/= (logand attr 7) 0) cell_spurs_policy_module_error_align)
          ((/= (guest-ref cell-spurs-workload-attribute revision attr) 1) cell_spurs_policy_module_error_inval)
          ((or (= spurs 0) (= wid 0) (= (guest-ref cell-spurs-workload-attribute pm attr) 0))
           cell_spurs_policy_module_error_null_pointer)
          ((or (/= (logand spurs 127) 0) (/= (logand (guest-ref cell-spurs-workload-attribute pm attr) 15) 0))
           cell_spurs_policy_module_error_align)
          ((or (= (guest-ref cell-spurs-workload-attribute min-contention attr) 0)
               (/= (logand (mem-read 64 priority) #xF0F0F0F0F0F0F0F0) 0))
           cell_spurs_policy_module_error_inval)
          ((= s spurs-max) cell_spurs_policy_module_error_stat)
          ((/= (mem-read 32 (+ spurs cs-exception)) 0) cell_spurs_policy_module_error_stat)
          (t (let ((w (spurs-wkl-add s wkl-kind-game
                                     (guest-ref cell-spurs-workload-attribute pm attr)
                                     (guest-ref cell-spurs-workload-attribute size attr)
                                     (guest-ref cell-spurs-workload-attribute data attr)
                                     priority
                                     (guest-ref cell-spurs-workload-attribute min-contention attr)
                                     (guest-ref cell-spurs-workload-attribute max-contention attr)
                                     (guest-ref cell-spurs-workload-attribute name-class attr)
                                     (guest-ref cell-spurs-workload-attribute name-instance attr)
                                     (guest-ref cell-spurs-workload-attribute hook attr)
                                     (guest-ref cell-spurs-workload-attribute hook-arg attr))))
               (mem-write 32 wid w)
               (cond ((= w spurs-max-workload) cell_spurs_policy_module_error_again)
                     (t (unless (= (guest-ref cell-spurs-workload-attribute hook attr) 0)
                          (lib:say 1 "spurs: workload " (udec w) " of instance " (hex spurs 8)
                                   " has a shutdown completion hook at "
                                   (hex (guest-ref cell-spurs-workload-attribute hook attr) 8)
                                   ", which the HLE never calls"))
                        cell_ok)))))))

(defhle "cellSpurs" "cellSpursRequestIdleSpu" ((spurs u32) (wid u32) (count u32))
  (cond ((= spurs 0) cell_spurs_core_error_null_pointer)
        ((/= (logand spurs 127) 0) cell_spurs_core_error_align)
        ((= (spurs-find spurs) spurs-max) cell_spurs_core_error_stat)
        ((or (>= wid spurs-max-workload) (>= count spurs-max-contention)) cell_spurs_core_error_inval)
        ((not (wkl-enabled-p spurs wid)) cell_spurs_core_error_srch)
        ((/= (mem-read 32 (+ spurs cs-exception)) 0) cell_spurs_core_error_stat)
        (t (cs-line-locked spurs 0 (mem-write 8 (+ spurs cs-idle-request wid) count) 0)
           (wkl-dispatch)
           cell_ok)))

(defhle "cellSpurs" "cellSpursReadyCountStore" ((spurs u32) (wid u32) (value u32))
  (cond ((= spurs 0) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand spurs 127) 0) cell_spurs_policy_module_error_align)
        ((= (spurs-find spurs) spurs-max) cell_spurs_policy_module_error_stat)
        ((or (>= wid spurs-max-workload) (> value 255)) cell_spurs_policy_module_error_inval)
        ((not (wkl-enabled-p spurs wid)) cell_spurs_policy_module_error_srch)
        ((or (/= (mem-read 32 (+ spurs cs-exception)) 0) (/= (wkl-state spurs wid) wkl-state-runnable))
         cell_spurs_policy_module_error_stat)
        (t (cs-line-locked spurs 0 (mem-write 8 (+ spurs cs-ready wid) value) 0)
           ;; the console's idle SPUs see the line change; here they look now
           (wkl-dispatch)
           cell_ok)))

;; the codes are the core's: the same numbers as the policy module's
(defhle "cellSpurs" "cellSpursSetPriorities" ((spurs u32) (wid u32) (priorities u32))
  (let ((r (wkl-check spurs wid)))
    (cond ((/= r cell_ok) (logior #x80410700 (logand r #xFF)))
          ((/= (logand (mem-read 64 priorities) #xF0F0F0F0F0F0F0F0) 0) cell_spurs_core_error_inval)
          (t (guest-copy (+ (wkl-info spurs wid) cs-info-priority) priorities 8)
             (wkl-dispatch)
             cell_ok))))

(defhle "cellSpurs" "cellSpursGetWorkloadFlag" ((spurs u32) (flag u32))
  (cond ((or (= spurs 0) (= flag 0)) cell_spurs_policy_module_error_null_pointer)
        ((/= (logand spurs 127) 0) cell_spurs_policy_module_error_align)
        (t (mem-write 32 flag (+ spurs #x60)) cell_ok)))

(defhle "cellSpurs" "_cellSpursWorkloadFlagReceiver" ((spurs u32) (wid u32) (is-set u32))
  (let ((r (wkl-check spurs wid)))
    (cond ((/= r cell_ok) r)
          (t (cs-line-locked spurs 0
               (let ((receiver (mem-read 8 (+ spurs cs-flag-receiver))))
                 (cond ((and (/= is-set 0) (/= receiver #xFF)) cell_spurs_policy_module_error_busy)
                       ((and (= is-set 0) (/= receiver wid)) cell_spurs_policy_module_error_perm)
                       (t (mem-write 32 (+ spurs cs-flag) #xFFFFFFFF)
                          (mem-write 8 (+ spurs cs-flag-receiver) (if (/= is-set 0) wid #xFF))
                          cell_ok))))))))

(defhle "cellSpurs" "cellSpursGetInfo" ((spurs u32) (info u32))
  (cond ((or (= spurs 0) (= info 0)) cell_spurs_core_error_null_pointer)
        ((/= (logand spurs 127) 0) cell_spurs_core_error_align)
        ((= (spurs-find spurs) spurs-max) cell_spurs_core_error_stat)
        (t (let ((flags (mem-read 32 (+ spurs cs-flags))) (n (mem-read 8 (+ spurs cs-prefix-size)))
                 (trace (wrap 32 (mem-read 64 (+ spurs cs-trace-buffer)))))
             (guest-fill info cell-spurs-info-size 0)
             (guest-set cell-spurs-info nspus info (mem-read 8 (+ spurs cs-nspus)))
             (guest-set cell-spurs-info spu-priority info (sext 32 (mem-read 32 (+ spurs cs-spu-priority))))
             (guest-set cell-spurs-info ppu-priority info (sext 32 (mem-read 32 (+ spurs cs-ppu-priority))))
             (guest-set cell-spurs-info exit-if-no-work info (if (logtest flags spurs-flag-exit-if-no-work) 1 0))
             (guest-set cell-spurs-info spurs2 info (if (logtest flags spurs-flag-second-version) 1 0))
             (guest-set cell-spurs-info trace-buffer info (logand trace (lognot 3)))
             (guest-set cell-spurs-info trace-buffer-size info (mem-read 64 (+ spurs cs-trace-size)))
             (guest-set cell-spurs-info trace-mode info (logand trace 3))
             (guest-set cell-spurs-info spu-thread-group info (mem-read 32 (+ spurs cs-spu-tg)))
             (dotimes (i 8) (guest-set cell-spurs-info spu-threads info i (mem-read 32 (+ spurs cs-spus (* 4 i)))))
             (guest-set cell-spurs-info handler-thread0 info (mem-read 64 (+ spurs cs-ppu0)))
             (guest-set cell-spurs-info handler-thread1 info (mem-read 64 (+ spurs cs-ppu1)))
             (guest-copy (+ info (guest-offset cell-spurs-info name-prefix)) (+ spurs cs-prefix) (min n 15))
             (guest-set cell-spurs-info name-prefix-length info n)
             cell_ok))))

;; RPCS3 has the structure and no body for this one: each field is the
;; workload's value of the same name; the checks are cellSpursGetWorkloadData's
;; there (unverified for this function)
(defhle "cellSpurs" "cellSpursGetWorkloadInfo" ((spurs u32) (wid u32) (info u32))
  (let ((r (wkl-check spurs wid)))
    (cond ((or (= spurs 0) (= info 0)) cell_spurs_policy_module_error_null_pointer)
          ((/= r cell_ok) r)
          (t (let ((w (wkl-info spurs wid)) (sync (+ spurs cs-sync (* 128 wid))))
               (guest-fill info 48 0)
               (guest-set cell-spurs-workload-info data info (mem-read 64 (+ w cs-info-arg)))
               (guest-copy (+ info (guest-offset cell-spurs-workload-info priority)) (+ w cs-info-priority) 8)
               (guest-set cell-spurs-workload-info policy-module info (wrap 32 (mem-read 64 w)))
               (guest-set cell-spurs-workload-info size-policy-module info (mem-read 32 (+ w cs-info-size)))
               (guest-set cell-spurs-workload-info name-class info (wrap 32 (mem-read 64 (+ spurs cs-names (* 16 wid)))))
               (guest-set cell-spurs-workload-info name-instance info
                          (wrap 32 (mem-read 64 (+ spurs cs-names (* 16 wid) 8))))
               (guest-set cell-spurs-workload-info contention info (mem-read 8 (+ spurs cs-contention wid)))
               (guest-set cell-spurs-workload-info min-contention info (mem-read 8 (+ spurs cs-min-contention wid)))
               (guest-set cell-spurs-workload-info max-contention info (mem-read 8 (+ spurs cs-max-contention wid)))
               (guest-set cell-spurs-workload-info ready-count info (mem-read 8 (+ spurs cs-ready wid)))
               (guest-set cell-spurs-workload-info idle-spu-request info (mem-read 8 (+ spurs cs-idle-request wid)))
               (guest-set cell-spurs-workload-info has-signal info
                          (if (logtest (mem-read 16 (+ spurs cs-signal)) (ash #x8000 (- wid))) 1 0))
               (guest-set cell-spurs-workload-info hook info (wrap 32 (mem-read 64 (+ sync cs-sync-hook))))
               (guest-set cell-spurs-workload-info hook-arg info (wrap 32 (mem-read 64 (+ sync cs-sync-hook 8))))
               cell_ok)))))

;; RPCS3 has no body for this one. The handler and its argument go to the
;; start of the workload's 128 bytes, where its CellSpurs comment puts them;
;; the checks are those of the other functions on a workload (unverified)
(defhle "cellSpurs" "cellSpursSetExceptionEventHandler" ((spurs u32) (wid u32) (handler u32) (arg u32))
  (let ((r (wkl-check spurs wid)))
    (cond ((/= r cell_ok) r)
          (t (mem-write 64 (+ spurs cs-sync (* 128 wid) cs-sync-handler) handler)
             (mem-write 64 (+ spurs cs-sync (* 128 wid) cs-sync-handler 8) arg)
             cell_ok))))

(defun wkl-active-spus (s wid)
  "a bit per SPU of instance S whose kernel is in workload WID"
  (declare (type (unsigned-byte 32) s wid))
  (let ((m 0))
    (declare (type (unsigned-byte 32) m))
    (dotimes (k 8 m)
      (when (and (= (aref *ks-state* (+ (* 8 s) k)) ks-workload) (= (ks-current s k) wid))
        (setq m (logior m (ash 1 k)))))))

(defhle "cellSpurs" "cellSpursShutdownWorkload" ((spurs u32) (wid u32))
  (let ((s (spurs-find spurs)))
    (cond ((= spurs 0) cell_spurs_policy_module_error_null_pointer)
          ((/= (logand spurs 127) 0) cell_spurs_policy_module_error_align)
          ((= s spurs-max) cell_spurs_policy_module_error_stat)
          ((>= wid spurs-max-workload) cell_spurs_policy_module_error_inval)
          ((/= (mem-read 32 (+ spurs cs-exception)) 0) cell_spurs_policy_module_error_stat)
          ((<= (wkl-state spurs wid) wkl-state-preparing) cell_spurs_policy_module_error_stat)
          ((/= (wkl-state spurs wid) wkl-state-runnable) cell_ok)          ; shutting down, or done
          (t (let ((active (if (= (aref *wkl-kind* (+ (* 16 s) wid)) wkl-kind-game) (wkl-active-spus s wid) 0)))
               (cs-line-locked spurs cs-state
                 (mem-write 8 (+ spurs cs-status wid) active)
                 (cond ((= active 0)
                        (mem-write 8 (+ spurs cs-state wid) wkl-state-removable)
                        (mem-write 8 (+ spurs cs-event wid) (logior (mem-read 8 (+ spurs cs-event wid)) 1)))
                       (t (mem-write 8 (+ spurs cs-state wid) wkl-state-shutting-down)))
                 0)
               (cond ((= active 0) (hle-retry-wake (+ spurs cs-sync (* 128 wid))))
                     ;; the system service has work on the SPUs the workload runs on: their
                     ;; policy modules see it at their next poll, and leave
                     (t (cs-line-locked spurs 0
                          (mem-write 8 (+ spurs cs-srv-message) (logior (mem-read 8 (+ spurs cs-srv-message)) active))
                          0)))
               cell_ok)))))

;; one thread may wait for a workload's shutdown: the mark it leaves in the
;; workload's 128 bytes refuses every later call. The thread waits by
;; calling again (hle-retry), so the HLE keeps who it is
(defhle "cellSpurs" "cellSpursWaitForWorkloadShutdown" ((spurs u32) (wid u32))
  (let* ((r (wkl-check spurs wid)) (s (spurs-find spurs)) (sync (+ spurs cs-sync (* 128 wid)))
         (me (+ *thr-current* 1)))
    (cond ((/= r cell_ok) r)
          ((and (/= (mem-read 32 (+ sync cs-sync-wait)) 0) (/= (aref *wkl-waiter* (+ (* 16 s) wid)) me))
           cell_spurs_policy_module_error_stat)
          (t (mem-write 32 (+ sync cs-sync-wait) 2)
             (cond ((logtest (mem-read 8 (+ spurs cs-event wid)) 1)
                    (setf (aref *wkl-waiter* (+ (* 16 s) wid)) 0)
                    cell_ok)
                   (t (setf (aref *wkl-waiter* (+ (* 16 s) wid)) me)
                      (cs-line-locked spurs cs-state
                        (mem-write 8 (+ spurs cs-event wid) (logior (mem-read 8 (+ spurs cs-event wid)) #x10))
                        0)
                      (hle-retry cpu sync)))))))

(defhle "cellSpurs" "cellSpursRemoveWorkload" ((spurs u32) (wid u32))
  (let ((r (wkl-check spurs wid)) (s (spurs-find spurs)))
    (cond ((/= r cell_ok) r)
          ((= (wkl-state spurs wid) wkl-state-shutting-down) cell_spurs_policy_module_error_busy)
          ((/= (wkl-state spurs wid) wkl-state-removable) cell_spurs_policy_module_error_stat)
          (t (when (= (mem-read 8 (+ spurs cs-flag-receiver)) wid)
               (cs-line-locked spurs 0
                 (mem-write 32 (+ spurs cs-flag) #xFFFFFFFF)
                 (mem-write 8 (+ spurs cs-flag-receiver) #xFF)
                 0))
             (spurs-wkl-remove s wid)
             cell_ok))))
