;;;; spursjob.lisp - cellSpurs job chains: the job manager's commands, each job on an SPU of the pool.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A job chain is a workload of an instance whose policy module, the job
;;;; manager, reads a list of 64-bit commands from the chain's PC and runs
;;;; the jobs they name. There is no firmware here, so the job manager is the
;;;; HLE: it reads the commands (JOB, JOBLIST, SYNC, NEXT, CALL, RET, GUARD,
;;;; END, ...) and runs each job alone on an SPU of the pool, one job of a
;;;; chain at a time, so a SYNC has nothing to wait for. END leaves the PC
;;;; on itself: the next cellSpursRunJobChain reads that command again (a
;;;; game appends a job over the END and runs the chain once more). A GUARD
;;;; stops the chain until cellSpursJobGuardNotify brings its count to 0.
;;;;
;;;; A job: its descriptor (the chain's descriptor size) at LS 0x3080, its
;;;; binary (sizeBinary 16-byte units from eaBinary) at LS 0x4C00, the
;;;; input DMA list's buffers one after the other (each start 16-byte
;;;; aligned) in the I/O buffer, each cache DMA list element in a buffer of
;;;; its own, then the output and scratch buffers, placed 128-byte aligned
;;;; after the binary up to 0x40000 minus sizeStack (default 4 KiB); the
;;;; job context at LS 0x3000; the stack below 0x40000. The job is called at
;;;; its binary's offset 0x10 with r3 the context and r4 the descriptor, and
;;;; returns to a stop word the HLE answers; the kernel context at 0x100 is
;;;; a task's (spurs.lisp).
;;;;
;;;; The chain, attribute and guard layouts, the command words, the checks
;;;; and codes follow RPCS3's cellSpurs.h and cellSpurs.cpp [RPCS3] (facts
;;;; only); RPCS3 has no job manager. The job descriptor's header, its DMA
;;;; lists, the job binary's entry and the context's fields (I/O buffer at
;;;; 0, cache buffers at 4, u16 numIoBuffer at 0x18 and u16 numCacheBuffer
;;;; at 0x1A, the output buffer at 0x1C, the scratch buffer at 0x20, the DMA
;;;; tag at 0x24, the descriptor's address at 0x28) were read from a game's
;;;; job binaries and descriptors.

(in-package :sys.ps3.lv2)

(defconstant cell_spurs_job_error_again #x80410A01)
(defconstant cell_spurs_job_error_inval #x80410A02)
(defconstant cell_spurs_job_error_perm #x80410A09)
(defconstant cell_spurs_job_error_fault #x80410A0D)
(defconstant cell_spurs_job_error_stat #x80410A0F)
(defconstant cell_spurs_job_error_align #x80410A10)
(defconstant cell_spurs_job_error_null_pointer #x80410A11)
(defconstant cell_spurs_job_error_memory_size #x80410A17)
(defconstant cell_spurs_job_error_unknown_command #x80410A18)
(defconstant cell_spurs_job_revision_1 1)

;; CellSpursJobChain
(defconstant jc-pc #x00)
(defconstant jc-link #x08)                ; 3 return addresses of CALL
(defconstant jc-is-halted #x23)
(defconstant jc-auto-ready-count #x24)
(defconstant jc-init-spu-count #x28)
(defconstant jc-tag1 #x2A)
(defconstant jc-tag2 #x2B)
(defconstant jc-val2c #x2C)
(defconstant jc-jm-ver #x2D)
(defconstant jc-max-grabbed-job #x70)
(defconstant jc-size-job-descriptor #x72)
(defconstant jc-workload-id #x74)
(defconstant jc-spurs #x78)
(defconstant jc-error #x80)
(defconstant jc-cause #x88)
(defconstant jc-sdk-ver #x90)
(defconstant jc-job-memory-check #x94)

(define-guest-struct cell-spurs-job-chain-attribute (:pack 4)
  (jm-ver u32) (sdk-ver u32) (job-chain-entry u32) (size-job-descriptor u16) (max-grabbed-job u16)
  (priorities u8 8) (max-contention u32) (auto-spu-count u8) (pad0 u8 3) (tag1 u32) (tag2 u32)
  (is-fixed-mem-alloc u8) (pad1 u8 3) (max-size-job-descriptor u32) (init-spu-count u32) (halt-on-error u32)
  (name u32) (job-memory-check u8))

;; CellSpursJobGuard
(defconstant jg-ncount0 #x00)
(defconstant jg-ncount1 #x04)
(defconstant jg-job-chain #x0C)
(defconstant jg-request-spu-count #x10)
(defconstant jg-auto-reset #x20)
(defconstant jg-zero #x30)

;; the job's local store
(defconstant jm-ls-exit #xB00)            ; the return address of a job: a stop word
(defconstant jm-ls-context #x3000)
(defconstant jm-ls-descriptor #x3080)
(defconstant jm-ls-binary #x4C00)
(defconstant jm-ls-default-stack #x1000)
(defconstant jm-ls-size #x40000)
(defconstant jm-ls-stack #x3FFF0)

;;; ---- the HLE's chains ------------------------------------------------------------------------------

(defconstant jc-max 8)
(defconstant jcs-free 0)
(defconstant jcs-idle 1)                  ; created, or stopped on END
(defconstant jcs-ready 2)                 ; reads its commands at the next dispatch
(defconstant jcs-job 3)                   ; a job runs on an SPU
(defconstant jcs-guard 4)                 ; waits for a guard's count to reach 0
(defconstant jcs-halted 5)                ; stopped on an error

(declaim (type (simple-array (unsigned-byte 32) (8)) *jc-ea* *jc-guard* *jc-list* *jc-list-i*)
         (type (simple-array (unsigned-byte 8) (8)) *jc-sp* *jc-state* *jc-spu* *jc-spu-id* *jc-shutdown*))
(defparameter *jc-ea* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *jc-sp* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *jc-state* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *jc-spu* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *jc-spu-id* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *jc-shutdown* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *jc-guard* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
;; the JOBLIST the chain is in (its address, 0 for none) and its next job
(defparameter *jc-list* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *jc-list-i* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun jc-reset ()
  (dotimes (i jc-max)
    (setf (aref *jc-ea* i) 0 (aref *jc-state* i) jcs-free (aref *jc-shutdown* i) 0 (aref *jc-list* i) 0)))

(defun jc-find (ea)
  "the HLE slot of the job chain at EA, or JC-MAX"
  (declare (type (unsigned-byte 32) ea))
  (dotimes (i jc-max jc-max)
    (when (and (/= ea 0) (= (aref *jc-ea* i) ea) (/= (aref *jc-state* i) jcs-free)) (return i))))

;;; ---- the attribute and the chain ----------------------------------------------------------------

(defun jc-check-attribute (sdk entry size-job max-grabbed prio tag1 tag2 auto-spu max-size init-spu)
  "CELL_OK, or the error of a job chain's parameters"
  (declare (type (unsigned-byte 32) sdk entry size-job max-grabbed prio tag1 tag2 auto-spu max-size init-spu))
  (let ((max-tag (if (< sdk #x19000) 31 30)) (bad-prio 0))
    (declare (type (unsigned-byte 32) bad-prio))
    (unless (= prio 0)
      (dotimes (i 8) (when (>= (mem-read 8 (+ prio i)) 16) (setq bad-prio 1))))
    (cond ((= entry 0) cell_spurs_job_error_null_pointer)
          ((/= (logand entry 7) 0) cell_spurs_job_error_align)
          ((or (= max-grabbed 0) (> max-grabbed 16)) cell_spurs_job_error_inval)
          ((or (> tag1 max-tag) (> tag2 max-tag)) cell_spurs_job_error_inval)
          ((= bad-prio 1) cell_spurs_job_error_inval)
          ((and (/= (mod size-job 128) 0) (/= size-job 64)) cell_spurs_job_error_inval)
          ((and (/= auto-spu 0) (> init-spu 255)) cell_spurs_job_error_inval)
          ((or (<= max-size 255) (> max-size #x400) (/= (mod max-size 128) 0)) cell_spurs_job_error_inval)
          (t cell_ok))))

(defhle "cellSpurs" "_cellSpursJobChainAttributeInitialize"
    ((jm-ver u32) (sdk-ver u32) (attr u32) (entry u32) (size-job u16) (max-grabbed u16) (prio u32)
     (max-contention u32) (auto-spu u8) (tag1 u32) (tag2 u32) (fixed-mem u8) (max-size u32) (init-spu u32))
  (cond ((= attr 0) cell_spurs_job_error_null_pointer)
        ((/= (logand attr 7) 0) cell_spurs_job_error_align)
        (t (let ((r (jc-check-attribute sdk-ver entry size-job max-grabbed prio tag1 tag2 auto-spu max-size init-spu)))
             (when (= r cell_ok)
               (guest-fill attr (guest-sizeof cell-spurs-job-chain-attribute) 0)
               (guest-set cell-spurs-job-chain-attribute jm-ver attr jm-ver)
               (guest-set cell-spurs-job-chain-attribute sdk-ver attr sdk-ver)
               (guest-set cell-spurs-job-chain-attribute job-chain-entry attr entry)
               (guest-set cell-spurs-job-chain-attribute size-job-descriptor attr size-job)
               (guest-set cell-spurs-job-chain-attribute max-grabbed-job attr max-grabbed)
               (unless (= prio 0)
                 (guest-copy (+ attr (guest-offset cell-spurs-job-chain-attribute priorities)) prio 8))
               (guest-set cell-spurs-job-chain-attribute max-contention attr max-contention)
               (guest-set cell-spurs-job-chain-attribute auto-spu-count attr auto-spu)
               (guest-set cell-spurs-job-chain-attribute tag1 attr tag1)
               (guest-set cell-spurs-job-chain-attribute tag2 attr tag2)
               (guest-set cell-spurs-job-chain-attribute is-fixed-mem-alloc attr fixed-mem)
               (guest-set cell-spurs-job-chain-attribute max-size-job-descriptor attr max-size)
               (guest-set cell-spurs-job-chain-attribute init-spu-count attr init-spu))
             r))))

(defhle "cellSpurs" "cellSpursJobChainAttributeSetHaltOnError" ((attr u32) (halt u8))
  (cond ((= attr 0) cell_spurs_job_error_null_pointer)
        ((/= (logand attr 7) 0) cell_spurs_job_error_align)
        (t (guest-set cell-spurs-job-chain-attribute halt-on-error attr (if (= halt 0) 0 1))
           cell_ok)))

(defhle "cellSpurs" "cellSpursJobChainAttributeSetName" ((attr u32) (name u32))
  (cond ((or (= attr 0) (= name 0)) cell_spurs_job_error_null_pointer)
        ((/= (logand attr 7) 0) cell_spurs_job_error_align)
        (t (guest-set cell-spurs-job-chain-attribute name attr name) cell_ok)))

(defhle "cellSpurs" "cellSpursCreateJobChainWithAttribute" ((spurs u32) (chain u32) (attr u32))
  (let ((s (spurs-find spurs)))
    (cond
      ((= attr 0) cell_spurs_job_error_null_pointer)
      ((/= (logand attr 7) 0) cell_spurs_job_error_align)
      (t
       (let ((r (jc-check-attribute (guest-ref cell-spurs-job-chain-attribute sdk-ver attr)
                                    (guest-ref cell-spurs-job-chain-attribute job-chain-entry attr)
                                    (guest-ref cell-spurs-job-chain-attribute size-job-descriptor attr)
                                    (guest-ref cell-spurs-job-chain-attribute max-grabbed-job attr)
                                    (+ attr (guest-offset cell-spurs-job-chain-attribute priorities))
                                    (guest-ref cell-spurs-job-chain-attribute tag1 attr)
                                    (guest-ref cell-spurs-job-chain-attribute tag2 attr)
                                    (guest-ref cell-spurs-job-chain-attribute auto-spu-count attr)
                                    (guest-ref cell-spurs-job-chain-attribute max-size-job-descriptor attr)
                                    (guest-ref cell-spurs-job-chain-attribute init-spu-count attr)))
             (jm (guest-ref cell-spurs-job-chain-attribute jm-ver attr))
             (slot (jc-find 0)))
         (dotimes (i jc-max)
           (when (and (= slot jc-max) (= (aref *jc-state* i) jcs-free)) (setq slot i)))
         (cond
           ((/= r cell_ok) r)
           ((or (= chain 0) (= spurs 0)) cell_spurs_job_error_null_pointer)
           ((or (/= (logand chain 127) 0) (/= (logand spurs 127) 0)) cell_spurs_job_error_align)
           ((not (or (= jm 2) (= jm 3))) cell_spurs_job_error_inval)
           (t (jc-create s chain attr slot))))))))

(defun jc-create (s chain attr slot)
  "make chain CHAIN of instance slot S from ATTR in HLE slot SLOT"
  (declare (type (unsigned-byte 32) s chain attr slot))
  (cond ((= s spurs-max) cell_spurs_job_error_stat)
        ((= slot jc-max)
         (lib:say 1 "spurs: " (udec jc-max) " job chains exist already; job chain " (hex chain 8)
                  " is refused (CELL_SPURS_JOB_ERROR_AGAIN)")
         cell_spurs_job_error_again)
        ;; a workload of the instance; its policy module, the firmware's job manager, is the HLE
        ((= (wkl-free-id (aref *sp-ea* s)) spurs-max-workload) cell_spurs_job_error_again)
        (t
         (guest-fill chain #x110 0)
         (mem-write 32 (+ chain jc-workload-id)
                    (spurs-wkl-add s wkl-kind-job-chain 0 0 chain
                                   (+ attr (guest-offset cell-spurs-job-chain-attribute priorities)) 1
                                   (guest-ref cell-spurs-job-chain-attribute max-contention attr) 0
                                   (guest-ref cell-spurs-job-chain-attribute name attr) 0 0))
         (mem-write 8 (+ chain jc-val2c)
                    (logior (ash (guest-ref cell-spurs-job-chain-attribute is-fixed-mem-alloc attr) 7)
                            (ash (logand (floor (- (guest-ref cell-spurs-job-chain-attribute max-size-job-descriptor attr)
                                                   #x100)
                                                128)
                                         7)
                                 4)))
         (mem-write 64 (+ chain jc-pc) (guest-ref cell-spurs-job-chain-attribute job-chain-entry attr))
         (mem-write 8 (+ chain jc-tag1) (guest-ref cell-spurs-job-chain-attribute tag1 attr))
         (mem-write 8 (+ chain jc-tag2) (guest-ref cell-spurs-job-chain-attribute tag2 attr))
         (mem-write 16 (+ chain jc-max-grabbed-job) (guest-ref cell-spurs-job-chain-attribute max-grabbed-job attr))
         (mem-write 16 (+ chain jc-size-job-descriptor) (guest-ref cell-spurs-job-chain-attribute size-job-descriptor attr))
         (mem-write 64 (+ chain jc-spurs) (aref *sp-ea* s))
         (mem-write 8 (+ chain jc-init-spu-count) (guest-ref cell-spurs-job-chain-attribute init-spu-count attr))
         (mem-write 8 (+ chain jc-jm-ver) (guest-ref cell-spurs-job-chain-attribute jm-ver attr))
         (mem-write 32 (+ chain jc-sdk-ver) (guest-ref cell-spurs-job-chain-attribute sdk-ver attr))
         (mem-write 8 (+ chain jc-job-memory-check)
                    (ash (guest-ref cell-spurs-job-chain-attribute job-memory-check attr) 1))
         (setf (aref *jc-ea* slot) chain (aref *jc-sp* slot) s (aref *jc-state* slot) jcs-idle
               (aref *jc-shutdown* slot) 0 (aref *jc-list* slot) 0)
         (spurs-log "spurs: job chain " (hex chain 8) " workload " (udec (mem-read 32 (+ chain jc-workload-id))))
         cell_ok)))

(defun jc-check-chain (chain)
  "CELL_OK, or the error of a call on job chain CHAIN"
  (declare (type (unsigned-byte 32) chain))
  (cond ((= chain 0) cell_spurs_job_error_null_pointer)
        ((/= (logand chain 127) 0) cell_spurs_job_error_align)
        ((>= (mem-read 32 (+ chain jc-workload-id)) cell_spurs_max_workload2) cell_spurs_job_error_inval)
        ((= (jc-find chain) jc-max) cell_spurs_job_error_stat)
        (t cell_ok)))

(defhle "cellSpurs" "cellSpursRunJobChain" ((chain u32))
  (let ((r (jc-check-chain chain)))
    (cond ((/= r cell_ok) r)
          ((<= (mem-read 8 (+ chain jc-jm-ver)) cell_spurs_job_revision_1) cell_spurs_job_error_perm)
          (t (let ((c (jc-find chain)))
               (when (= (aref *jc-state* c) jcs-idle) (setf (aref *jc-state* c) jcs-ready))
               cell_ok)))))

(defhle "cellSpurs" "cellSpursShutdownJobChain" ((chain u32))
  (let ((r (jc-check-chain chain)))
    (if (/= r cell_ok) r (progn (setf (aref *jc-shutdown* (jc-find chain)) 1) cell_ok))))

(defhle "cellSpurs" "cellSpursJoinJobChain" ((chain u32))
  (let ((r (jc-check-chain chain)))
    (cond ((/= r cell_ok) r)
          (t (let ((c (jc-find chain)))
               ;; the workload ends once shut down and not running a job
               (if (or (= (aref *jc-shutdown* c) 0) (= (aref *jc-state* c) jcs-job))
                   (hle-retry cpu chain)
                   (progn (setf (aref *jc-state* c) jcs-free)
                          (spurs-wkl-remove (aref *jc-sp* c) (mem-read 32 (+ chain jc-workload-id)))
                          (mem-write 32 (+ chain jc-workload-id) cell_spurs_max_workload2)
                          (mem-read 32 (+ chain jc-error)))))))))

;;; ---- guards -----------------------------------------------------------------------------------------

(defhle "cellSpurs" "cellSpursJobGuardInitialize"
    ((chain u32) (guard u32) (notify-count u32) (request-spu-count u8) (auto-reset u8))
  (cond ((or (= chain 0) (= guard 0)) cell_spurs_job_error_null_pointer)
        ((or (/= (logand chain 127) 0) (/= (logand guard 127) 0)) cell_spurs_job_error_align)
        ((>= (mem-read 32 (+ chain jc-workload-id)) cell_spurs_max_workload2) cell_spurs_job_error_inval)
        (t (guest-fill guard 128 0)
           (mem-write 32 (+ guard jg-ncount0) notify-count)
           (mem-write 32 (+ guard jg-ncount1) notify-count)
           (mem-write 32 (+ guard jg-request-spu-count) request-spu-count)
           (mem-write 32 (+ guard jg-auto-reset) auto-reset)
           (mem-write 32 (+ guard jg-job-chain) chain)
           cell_ok)))

(defhle "cellSpurs" "cellSpursJobGuardNotify" ((guard u32))
  (cond ((= guard 0) cell_spurs_job_error_null_pointer)
        ((/= (logand guard 127) 0) cell_spurs_job_error_align)
        ((= (mem-read 32 (+ guard jg-ncount0)) 0) cell_spurs_core_error_stat)
        (t (let ((n (spu-shared-line guard
                      (let ((v (- (mem-read 32 (+ guard jg-ncount0)) 1)))
                        (mem-write 32 (+ guard jg-ncount0) v)
                        v))))
             (when (= n 0)
               ;; the chain stopped on this guard goes on
               (dotimes (c jc-max)
                 (when (and (= (aref *jc-state* c) jcs-guard) (= (aref *jc-guard* c) guard))
                   (setf (aref *jc-state* c) jcs-ready))))
             cell_ok))))

(defhle "cellSpurs" "cellSpursJobGuardReset" ((guard u32))
  (cond ((= guard 0) cell_spurs_job_error_null_pointer)
        ((/= (logand guard 127) 0) cell_spurs_job_error_align)
        (t (mem-write 32 (+ guard jg-ncount0) (mem-read 32 (+ guard jg-ncount1))) cell_ok)))

;;; ---- the job manager ----------------------------------------------------------------------------

(defun jc-halt (c code cause)
  "chain slot C stops on error CODE at guest address CAUSE"
  (declare (type (unsigned-byte 32) c code cause))
  (let ((chain (aref *jc-ea* c)))
    (lib:say 1 "spurs: job chain " (hex (aref *jc-ea* c) 8) " halts with " (hex code 8) " at " (hex cause 8))
    (mem-write 32 (+ chain jc-error) code)
    (mem-write 64 (+ chain jc-cause) cause)
    (mem-write 8 (+ chain jc-is-halted) 1)
    (setf (aref *jc-state* c) jcs-halted)))

(defun jc-ls-put32 (slot ls v)
  (declare (type (unsigned-byte 32) slot ls v))
  (spu-ls-put32 slot ls v))

(defun jc-dma-list-end (desc first count ls)
  "the LS address after COUNT elements of the DMA list at DESC + FIRST starting at LS, 16-byte aligned"
  (declare (type (unsigned-byte 32) desc first count ls))
  (let ((p ls))
    (declare (type (unsigned-byte 32) p))
    (dotimes (i count)
      (let* ((e (mem-read 64 (+ desc first (* 8 i))))
             (size (logand (ash e -32) #x7FFF))
             (ea (logand e #xFFFFFFFF)))
        (when (> size 0)
          (setq p (logior (logand p (lognot 15)) (logand ea 15)))
          (setq p (logand (+ p size 15) (lognot 15))))))
    p))

(defun jc-dma-list (slot desc first count ls)
  "copy the COUNT elements of the DMA list at DESC + FIRST (the descriptor in
   guest memory) one after the other into the LS from LS -> the LS address
   after the last, 16-byte aligned"
  (declare (type (unsigned-byte 32) slot desc first count ls))
  (let ((p ls) (high (mem-read 32 (+ desc #xC))))
    (declare (type (unsigned-byte 32) p) (ignorable high))
    (dotimes (i count)
      (let* ((e (mem-read 64 (+ desc first (* 8 i))))
             (size (logand (ash e -32) #x7FFF))
             (ea (logand e #xFFFFFFFF)))
        (when (> size 0)
          (setq p (logior (logand p (lognot 15)) (logand ea 15)))
          (spu-ls-from-mem slot p ea size)
          (setq p (logand (+ p size 15) (lognot 15))))))
    p))

(defun jc-run-job (c desc)
  "start the job whose descriptor is at DESC on an SPU of the pool -> T, or NIL
   when no SPU is free (the command is read again later)"
  (declare (type (unsigned-byte 32) c desc))
  (let* ((chain (aref *jc-ea* c)) (s (aref *jc-sp* c))
         (dsize (mem-read 16 (+ chain jc-size-job-descriptor)))
         (bin (wrap 32 (mem-read 64 desc)))
         (bsize (* 16 (mem-read 16 (+ desc 8))))
         (dma-size (mem-read 16 (+ desc #xA)))
         (io-size (mem-read 32 (+ desc #x14)))
         (out-size (mem-read 32 (+ desc #x18)))
         (stack-req (* 16 (mem-read 16 (+ desc #x1C))))
         (stack-size (if (= stack-req 0) jm-ls-default-stack stack-req))
         (scratch-size (* 16 (mem-read 16 (+ desc #x1E))))
         (cache-size (mem-read 32 (+ desc #x24)))
         (ncache (floor cache-size 8))
         (ls-limit (if (> stack-size jm-ls-size) 0 (- jm-ls-size stack-size)))
         (io (logand (+ jm-ls-binary bsize 127) (lognot 127))))
    (cond
      ((or (= bin 0) (/= (logand bin 15) 0)) (jc-halt c cell_spurs_job_error_align desc) t)
      ((or (> (+ jm-ls-binary bsize) ls-limit) (> io ls-limit))
       (jc-halt c cell_spurs_job_error_memory_size desc) t)
      ((> ncache 4) (jc-halt c cell_spurs_job_error_inval desc) t)
      (t
       (let* ((after-io (jc-dma-list-end desc #x30 (floor dma-size 8) io))
              (cache (logand (+ (max after-io (+ io io-size)) 127) (lognot 127)))
              (p cache))
         (declare (type (unsigned-byte 32) p))
         (dotimes (i ncache)
           (setq p (logand (+ (jc-dma-list-end desc (+ #x30 dma-size (* 8 i)) 1 p) 127) (lognot 127))))
         (let* ((out p) (scratch (logand (+ out out-size 127) (lognot 127)))
                (end (+ scratch scratch-size)))
           (cond
             ((> end ls-limit)
              (jc-halt c cell_spurs_job_error_memory_size desc)
              t)
             (t
              (let* ((wid (mem-read 32 (+ chain jc-workload-id)))
                     (spu-id (spurs-spu-claim s wid 8)))
                (if (= spu-id 8)
                    nil
                    (let ((slot (spu-alloc spu-owner-job c)))
                      (if (= slot spu-max)
                          (progn (spurs-spu-free s spu-id) nil)
                          (progn
                            ;; the kernel context, as a task's
                            (spu-ls-put64 slot #x1C0 (aref *sp-ea* s))
                            (spu-ls-put32 slot #x1C8 spu-id)
                            (spu-ls-put32 slot #x1CC 31)
                            (spu-ls-put64 slot #x1D0 chain)
                            (spu-ls-put32 slot #x1DC wid)
                            (spu-ls-put32 slot jm-ls-exit jm-ls-exit)
                            (jc-dma-list slot desc #x30 (floor dma-size 8) io)
                            ;; the cache buffers, one per element of the cache DMA list
                            (dotimes (i 4) (jc-ls-put32 slot (+ jm-ls-context 4 (* 4 i)) 0))
                            (let ((cp cache))
                              (declare (type (unsigned-byte 32) cp))
                              (dotimes (i ncache)
                                (jc-ls-put32 slot (+ jm-ls-context 4 (* 4 i)) cp)
                                (setq cp (logand (+ (jc-dma-list slot desc (+ #x30 dma-size (* 8 i)) 1 cp) 127) (lognot 127)))))
                            (jc-ls-put32 slot jm-ls-context (if (and (= io-size 0) (= dma-size 0)) 0 io))
                            (jc-ls-put32 slot (+ jm-ls-context #x14) 0)
                            (jc-ls-put32 slot (+ jm-ls-context #x18)
                                         (logior (ash (floor dma-size 8) 16) ncache))
                            (jc-ls-put32 slot (+ jm-ls-context #x1C) (if (= out-size 0) 0 out))
                            (jc-ls-put32 slot (+ jm-ls-context #x20) (if (= scratch-size 0) 0 scratch))
                            (jc-ls-put32 slot (+ jm-ls-context #x24) 31)
                            (spu-ls-put64 slot (+ jm-ls-context #x28) desc)
                            (spu-ls-from-mem slot jm-ls-descriptor desc (max dsize #x80))
                            (spu-ls-from-mem slot jm-ls-binary bin bsize)
                            (spu-set-reg-word slot 0 jm-ls-exit)
                            (spu-set-reg-word slot 1 jm-ls-stack)
                            (spu-set-reg-word slot 3 jm-ls-context)
                            (spu-set-reg-word slot 4 jm-ls-descriptor)
                            (setf (aref *jc-spu* c) slot (aref *jc-spu-id* c) spu-id (aref *jc-state* c) jcs-job)
                            (spurs-log "spurs: job chain " (hex (aref *jc-ea* c) 8) " runs job " (hex desc 8) " (binary " (hex bin 8)
                                       ") on SPU " (udec slot) " (id " (udec spu-id) ")")
                            (spu-go slot (+ jm-ls-binary #x10))
                            t)))))))))))))

(defun jc-advance (chain)
  (declare (type (unsigned-byte 32) chain))
  (mem-write 64 (+ chain jc-pc) (+ (mem-read 64 (+ chain jc-pc)) 8)))

(defun jc-step (c)
  "read chain slot C's commands until a job starts, the chain stops, or 64 commands ran"
  (declare (type (unsigned-byte 32) c))
  (let ((chain (aref *jc-ea* c)) (n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (= (aref *jc-state* c) jcs-ready) (< n 64)) do
      (setq n (+ n 1))
      (let ((list (aref *jc-list* c)))
        (if (/= list 0)
            ;; within a JOBLIST: its jobs one by one, then the command after it
            (let ((i (aref *jc-list-i* c)))
              (if (>= i (mem-read 32 list))
                  (progn (setf (aref *jc-list* c) 0) (jc-advance chain))
                  (if (jc-run-job c (+ (wrap 32 (mem-read 64 (+ list 8))) (* i (mem-read 32 (+ list 4)))))
                      (setf (aref *jc-list-i* c) (+ i 1))
                      (setq n 64))))
            (let* ((pc (wrap 32 (mem-read 64 (+ chain jc-pc))))
                   (cmd (mem-read 64 pc))
                   (op (logand cmd 7))
                   (ea (wrap 32 (logand cmd #xFFFFFFF8))))
              (cond
                ((= cmd 0) (jc-advance chain))                                     ; NOP
                ((= op 0) (if (jc-run-job c ea) (jc-advance chain) (setq n 64)))   ; JOB, or no SPU free
                ((= op 1) (mem-write 64 (+ chain jc-pc) ea))                       ; RESET_PC
                ((= op 2) (jc-advance chain))                                      ; SYNC, LWSYNC: no job runs
                ((= op 3) (mem-write 64 (+ chain jc-pc) ea))                       ; NEXT
                ((= op 4)                                                          ; CALL
                 (let ((depth 3))
                   (dotimes (k 3)
                     (when (and (= depth 3) (= (mem-read 64 (+ chain jc-link (* 8 k))) 0)) (setq depth k)))
                   (if (= depth 3)
                       (jc-halt c cell_spurs_job_error_inval pc)
                       (progn (mem-write 64 (+ chain jc-link (* 8 depth)) (+ pc 8))
                              (mem-write 64 (+ chain jc-pc) ea)))))
                ((= op 5) (jc-advance chain))                                      ; FLUSH
                ((= op 6) (setf (aref *jc-list* c) ea (aref *jc-list-i* c) 0))     ; JOBLIST
                (t
                 (let ((sub (logand (ash cmd -3) 15)) (target (wrap 32 (logand cmd #xFFFFFF80))))
                   (cond
                     ((= sub 0) (jc-halt c cell_spurs_job_error_stat pc))          ; ABORT
                     ((= sub 1)                                                    ; GUARD
                      (let ((open (spu-shared-line target
                                    (if (= (mem-read 32 (+ target jg-ncount0)) 0)
                                        (progn (when (/= (mem-read 32 (+ target jg-auto-reset)) 0)
                                                 (mem-write 32 (+ target jg-ncount0) (mem-read 32 (+ target jg-ncount1))))
                                               1)
                                        0))))
                        (if (= open 1)
                            (jc-advance chain)
                            (setf (aref *jc-state* c) jcs-guard (aref *jc-guard* c) target))))
                     ((= sub 2) (jc-advance chain))                                ; SET_LABEL
                     ((= sub 14)                                                   ; RET
                      (let ((depth 3))
                        (dotimes (k 3)
                          (when (/= (mem-read 64 (+ chain jc-link (* 8 k))) 0) (setq depth k)))
                        (if (= depth 3)
                            (jc-halt c cell_spurs_job_error_inval pc)
                            (progn (mem-write 64 (+ chain jc-pc) (mem-read 64 (+ chain jc-link (* 8 depth))))
                                   (mem-write 64 (+ chain jc-link (* 8 depth)) 0)))))
                     ((= sub 15) (setf (aref *jc-state* c) jcs-idle))              ; END: the PC stays on it
                     (t (jc-halt c cell_spurs_job_error_unknown_command pc))))))))))))

(defun jc-dispatch ()
  "every ready chain reads its commands; a guarded chain whose count an SPU
   brought to 0, or an idle chain whose workload ready count was raised,
   resumes"
  (dotimes (c jc-max)
    (let ((st (aref *jc-state* c)))
      (cond
        ((and (= st jcs-guard) (= (mem-read 32 (+ (aref *jc-guard* c) jg-ncount0)) 0))
         (setf (aref *jc-state* c) jcs-ready)
         (jc-step c))
        ((= st jcs-idle)
         (let* ((chain (aref *jc-ea* c))
                (spurs (aref *sp-ea* (aref *jc-sp* c)))
                (wid (mem-read 32 (+ chain jc-workload-id))))
           (when (and (< wid spurs-max-workload) (/= (mem-read 8 (+ spurs cs-ready wid)) 0))
             (cs-line-locked spurs 0 (mem-write 8 (+ spurs cs-ready wid) 0) 0)
             (setf (aref *jc-state* c) jcs-ready)
             (jc-step c))))
        ((= st jcs-ready)
         (jc-step c))))))

(defun jc-spu-stop (slot halted)
  "the SPU of a job stopped (HALTED 0) or halted (1): the job ended at its
   return address, or failed"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 1) halted))
  (let* ((c (aref *spu-tag* slot)) (cpu (spu-cpu slot)) (pc (isa.spu:spu-pc cpu)))
    (cond
      ((and (= halted 0) (= pc (+ jm-ls-exit 4)))
       (spurs-spu-free (aref *jc-sp* c) (aref *jc-spu-id* c))
       (spu-release slot)
       (setf (aref *jc-state* c) jcs-ready)
       (jc-step c))
      (t
       (lib:say 1 "spurs: a job of chain " (hex (aref *jc-ea* c) 8) " stopped (halted " (udec halted) ") with code "
                (hex (isa.spu:spu-stop-code cpu) 4) " at " (hex pc 5))
       (spurs-spu-free (aref *jc-sp* c) (aref *jc-spu-id* c))
       (spu-release slot)
       (jc-halt c cell_spurs_job_error_fault (wrap 32 (mem-read 64 (+ (aref *jc-ea* c) jc-pc))))))))
