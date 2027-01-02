;;;; dispatch.lisp - the generated HLE and syscall dispatchers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Load last: DEFINE-HLE-DISPATCH reads the finished tables of nid.lisp.
;;;;   (hle-call cpu module nid)    call MODULE's function NID -> 0 done,
;;;;                                1 a TODO stub ran, 2 unknown NID
;;;;   (hle-call-index cpu index)   the same by function index (the trap)
;;;;   (hle-resolve module nid)     -> the function index, or -1
;;;;   (hle-find-module ea len)     the module named by the LEN guest bytes
;;;;                                at EA -> its index, or -1
;;;;   (hle-install-thunks)         write every known function's thunk + OPD
;;;;   (hle-bind-unknown module nid) -> an index for an unresolved import
;;;;   (lv2-syscall cpu)            the syscall in r11 -> 0 done, 1 TODO,
;;;;                                2 unknown (r3 = CELL_ENOSYS)
;;;; Unknown and TODO calls log through host-hle-log and leave
;;;; *HLE-UNIMPLEMENTED-RESULT* in r3.

(in-package :sys.ps3.lv2)

(defun hle-fail (cpu)
  (declare (type ppu cpu))
  (hle-set-result cpu s32 *hle-unimplemented-result*)
  (hle-return cpu))

(defconstant hle-unbound-max 16384)

(declaim (type (simple-array (unsigned-byte 16) (16384)) *hle-unbound-module*)
         (type (simple-array (unsigned-byte 32) (16384)) *hle-unbound-nid*)
         (type (unsigned-byte 32) *hle-unbound-count*))
(defparameter *hle-unbound-module* (make-array 16384 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *hle-unbound-nid* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hle-unbound-count* 0)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun hle-leaf (f)
    "the form running function F (an hle-fn-info) with CPU, -> 0 or 1"
    (if (hfn-todo f)
        `(progn (host-hle-log hle-log-todo ,(hfn-module f) ,(hfn-name f) ,(hfn-nid f))
                (hle-fail cpu)
                1)
        `(progn (,(hfn-sym f) cpu) 0)))

  (defun hle-unknown-form (module-name)
    `(progn (host-hle-log hle-log-unknown-nid ,module-name "" nid)
            (hle-fail cpu)
            2))

  (defun hle-module-case (leaf unknown)
    "a CASE over MODULE, then NID, choosing LEAF of each function"
    `(case module
       ,@(mapcar (lambda (m)
                   `(,(hmod-index m)
                     (case nid
                       ,@(mapcar (lambda (f) `(,(hfn-nid f) ,(funcall leaf f)))
                                 (sort (copy-list (hmod-fns m)) #'< :key #'hfn-nid))
                       (otherwise ,(funcall unknown (hmod-name m))))))
                 (hle-module-list))
       (otherwise ,(funcall unknown "?")))))

(defmacro define-hle-dispatch ()
  (let* ((fns (hle-fn-list)) (mods (hle-module-list))
         (weak (remove-if-not #'hfn-weak fns)) (nweak (max 1 (length weak))))
    `(progn
       (defconstant hle-function-count ,(length fns))
       ;; what the trap indices of this build's thunks mean (nid.lisp, hle-list-hash)
       (defconstant hle-table-hash ,(hle-list-hash fns))
       (defconstant hle-module-count ,(length mods))

       (defun hle-call (cpu module nid)
         (declare (type ppu cpu) (type (unsigned-byte 32) module nid))
         ,(hle-module-case #'hle-leaf #'hle-unknown-form))

       ;; calls per function since the reset, for profiles and hang reports
       (declaim (type (simple-array (unsigned-byte 64) (,(max 1 (length fns)))) *hle-calls*)
                (type (simple-array (unsigned-byte 64) (1024)) *lv2-calls*))
       (defparameter *hle-calls* (make-array ,(max 1 (length fns)) :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *lv2-calls* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))

       ;; the functions that have a path without the machine lock ((:lock :weak), abi.lisp), run without it
       ;; (hle-call-weak): the calls of each by thread slot, counted by the thread itself, and those of them
       ;; that took the lock on the way
       (defconstant hle-weak-count ,(length weak))
       (declaim (type (simple-array (unsigned-byte 64) (,(* 128 nweak))) *hle-weak-calls* *hle-weak-locked*))
       (defparameter *hle-weak-calls* (make-array ,(* 128 nweak) :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *hle-weak-locked* (make-array ,(* 128 nweak) :element-type '(unsigned-byte 64) :initial-element 0))
       (weak-globals :own *hle-weak-calls* *hle-weak-locked*)

       (defun hle-calls-reset ()
         (dotimes (i ,(max 1 (length fns))) (setf (aref *hle-calls* i) 0))
         (dotimes (i ,(* 128 nweak)) (setf (aref *hle-weak-calls* i) 0 (aref *hle-weak-locked* i) 0))
         (dotimes (i 1024) (setf (aref *lv2-calls* i) 0)))

       (defun hle-weak-sum (calls j)
         "the count of weak function J over every thread slot, from CALLS"
         (declare (type (simple-array (unsigned-byte 64) (,(* 128 nweak))) calls) (type (unsigned-byte 32) j))
         (let ((n 0))
           (declare (type (unsigned-byte 64) n))
           (dotimes (slot 128 n)
             (setq n (wrap 64 (+ n (aref calls (+ (* slot ,nweak) j))))))))

       (defun hle-call-weak (cpu index slot)
         "thread SLOT, without the machine lock, is at the trap of function INDEX: run it when it has a
          path without the lock -> T; NIL, nothing run, for any other function"
         (declare (type ppu cpu) (type (unsigned-byte 32) index slot) (ignorable cpu slot))
         (case index
           ,@(loop for f in weak for j from 0
                   collect `(,(hfn-index f)
                             (setf (aref *hle-weak-calls* (+ (* slot ,nweak) ,j))
                                   (wrap 64 (+ (aref *hle-weak-calls* (+ (* slot ,nweak) ,j)) 1)))
                             (,(hfn-sym f) cpu)
                             (when (sched-weak-held-p slot)
                               (setf (aref *hle-weak-locked* (+ (* slot ,nweak) ,j))
                                     (wrap 64 (+ (aref *hle-weak-locked* (+ (* slot ,nweak) ,j)) 1))))
                             t))
           (otherwise nil)))

       (defun hle-write-calls (least)
         "print every HLE function and syscall called at least LEAST times, with its count"
         (declare (type (unsigned-byte 64) least))
         ,@(mapcar (lambda (f)
                     (if (hfn-weak f)
                         ;; weak: done without the machine lock; strong: took it, on the way or before the call
                         (let ((j (position f weak)))
                           `(let* ((under (aref *hle-calls* ,(hfn-index f)))
                                   (without (hle-weak-sum *hle-weak-calls* ,j))
                                   (took (hle-weak-sum *hle-weak-locked* ,j))
                                   (n (wrap 64 (+ under without))))
                              (declare (type (unsigned-byte 64) under without took n))
                              (when (and (> n 0) (>= n least))
                                (host-write-string "calls ")
                                (host-write-udec n)
                                (host-write-string ,(format nil " ~A::~A (weak " (hfn-module f) (hfn-name f)))
                                (host-write-udec (- without took))
                                (host-write-string " strong ")
                                (host-write-udec (wrap 64 (+ under took)))
                                (host-write-string ")")
                                (host-newline))))
                         `(let ((n (aref *hle-calls* ,(hfn-index f))))
                            (when (and (> n 0) (>= n least))
                              (host-write-string "calls ")
                              (host-write-udec n)
                              (host-write-string ,(format nil " ~A::~A~%" (hfn-module f) (hfn-name f)))))))
                   fns)
         (dotimes (i 1024)
           (let ((n (aref *lv2-calls* i)))
             (when (and (> n 0) (>= n least))
               (host-write-string "calls ")
               (host-write-udec n)
               (host-write-string " syscall ")
               (host-write-udec i)
               (host-newline)))))

       (defun hle-write-call-name (call)
         "the name of CALL (a thread's last, *thr-last-call*): an HLE function (bit 31 and its index) or a syscall"
         (declare (type (unsigned-byte 32) call))
         (if (logbitp 31 call)
             (let ((idx (logand call #x7FFFFFFF)))
               (if (>= idx +hle-match-trap-base+)
                   (hle-match-write-name (- idx +hle-match-trap-base+))
                   (case idx
                     ,@(mapcar (lambda (f) `(,(hfn-index f) (host-write-string ,(format nil "~A::~A" (hfn-module f) (hfn-name f)))))
                               fns)
                     (otherwise (host-write-string "HLE function ") (host-write-udec idx)))))
             (case call
               ,@(mapcar (lambda (s) `(,(lv2-number s) (host-write-string ,(format nil "syscall ~D ~A" (lv2-number s) (lv2-name s)))))
                         (lv2-list))
               (otherwise (host-write-string "syscall ") (host-write-udec call))))
         nil)

       (defun hle-call-index (cpu index)
         (declare (type ppu cpu) (type (unsigned-byte 32) index))
         (when (< index hle-function-count)
           (setf (aref *hle-calls* index) (wrap 64 (+ (aref *hle-calls* index) 1))))
         (case index
           ,@(mapcar (lambda (f) `(,(hfn-index f) ,(hle-leaf f))) fns)
           (otherwise
            (cond ((>= index +hle-match-trap-base+)
                   (hle-match-call cpu (- index +hle-match-trap-base+)))
                  ((and (>= index hle-function-count)
                        (< (- index hle-function-count) *hle-unbound-count*))
                   (let ((j (- index hle-function-count)))
                     (hle-call cpu (aref *hle-unbound-module* j) (aref *hle-unbound-nid* j))))
                  (t
                   (let ((nid index))
                     ,(hle-unknown-form "?")))))))

       (defun hle-resolve (module nid)
         (declare (type (unsigned-byte 32) module nid))
         ,(hle-module-case (lambda (f) (hfn-index f)) (lambda (m) (declare (ignore m)) -1)))

       (defun hle-find-module (ea len)
         (declare (type (unsigned-byte 32) ea len))
         (cond
           ,@(mapcar (lambda (m)
                       `((and (= len ,(length (hmod-name m))) (guest-bytes= ea ,(hmod-name m)))
                         ,(hmod-index m)))
                     mods)
           (t -1)))

       (defun lv2-syscall (cpu)
         (declare (type ppu cpu))
         (let ((n (aref (ppu-gpr cpu) 11)))
           (when (< n 1024)
             (setf (aref *lv2-calls* n) (wrap 64 (+ (aref *lv2-calls* n) 1))))
           (case n
             ,@(mapcar (lambda (s)
                         `(,(lv2-number s)
                           ,(if (lv2-todo s)
                                `(progn (host-hle-log hle-log-todo-syscall "lv2" ,(lv2-name s) ,(lv2-number s))
                                        (setf (aref (ppu-gpr cpu) 3)
                                              (wrap 64 (sext 32 *hle-unimplemented-result*)))
                                        1)
                                `(progn (,(lv2-sym s) cpu) 0))))
                       (lv2-list))
             (otherwise
              (host-hle-log hle-log-unknown-syscall "lv2" "" (wrap 32 n))
              (setf (aref (ppu-gpr cpu) 3) (wrap 64 (sext 32 cell_enosys)))
              2)))))))

(define-ps3-match-dispatch)
(define-hle-dispatch)

;; A state's guest memory holds the thunks and import stubs of the build that saved it, each trap index the
;; position of a function in that build's list. *HLE-TABLE* records the list (its count and hash) with the state,
;; so a state from another list is refused rather than run with every later index calling the wrong function.
;; While a state loads, *HLE-TABLE-KEPT* holds the running machine's, which a failed load puts back.
(declaim (type (simple-array (unsigned-byte 32) (2)) *hle-table* *hle-table-kept*))
(defparameter *hle-table* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hle-table-kept* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))

;; (define-lv2-state :variables (sym ...)): the PS3's save state, main.lisp's and the tests': LV2's globals and
;; the thread machinery's (sched's define-machine-state), less the call counters. Those are for profiles and hang
;; reports, not the machine's: a state keeps none, so it does not depend on how many HLE functions the build has
;; (the list itself is checked: hle-state-after-load).
(defmacro define-lv2-state (&key variables)
  `(define-machine-state :packages (:sys.ps3.lv2) :variables ,variables
                         :except (*hle-calls* *lv2-calls* *hle-weak-calls* *hle-weak-locked* *hle-table-kept*
                                  *hle-match-table-kept* *hle-match-full-said*
                                  *hle-match-calls* *hle-match-rejected* *hle-match-check-addr* *hle-match-check-orig*
                                  +ps3-match-pat-fn+
                                  *ps3-sigmatch-hits* *ps3-sigmatch-hit-pat* *ps3-sigmatch-hit-addr*
                                  +ps3-sigmatch-node-off+ +ps3-sigmatch-node-mask+ +ps3-sigmatch-node-edge+
                                  +ps3-sigmatch-node-nedge+ +ps3-sigmatch-node-default+ +ps3-sigmatch-node-leaf+
                                  +ps3-sigmatch-node-nleaf+ +ps3-sigmatch-edge-key+ +ps3-sigmatch-edge-to+
                                  +ps3-sigmatch-leaf-pat+ +ps3-sigmatch-pat-first+ +ps3-sigmatch-pat-len+
                                  +ps3-sigmatch-word-value+ +ps3-sigmatch-word-mask+ +ps3-sigmatch-word-insn+
                                  +ps3-sigmatch-shift-key+ +ps3-sigmatch-shift-by+
                                  *spu-line-watch* *spu-line-watch-n* *spu-line-watch-kind*
                                  *spu-wait-sleeping* *spu-wait-want-sleep* *spu-ls-gen* *spu-line-watching*
                                  *spu-line-wakes* *spu-wait-wakes*
                                  *spu-line-looked* *spu-line-late* *spu-line-late-most*
                                  *codec-handle* *codec-said* *codec-next*
                                  *line-log* *ll-line* *ll-next* *ll-gets* *ll-get-usec* *ll-get-pc*
                                  *ll-usec* *ll-who* *ll-pc* *ll-word* *ll-op*
                                  *thr-woke-deadline* *plat-vblank-hz*
                                  *fs-fd-busy* *fs-fd-closing* *fs-fd-last-n*
                                  *fs-disc-busy* *fs-write-busy* *fs-keep-lock* *fs-waiters*
                                  *fs-dir-busy* *fs-dir-closing*)))

(defun hle-state-before-load ()
  "a state is about to load: what the running machine's list is, kept, and none until the file gives one"
  (setf (aref *hle-table-kept* 0) (aref *hle-table* 0) (aref *hle-table-kept* 1) (aref *hle-table* 1)
        (aref *hle-table* 0) 0 (aref *hle-table* 1) 0
        (aref *hle-match-table-kept* 0) (aref *hle-match-table* 0)
        (aref *hle-match-table-kept* 1) (aref *hle-match-table* 1)
        (aref *hle-match-table* 0) 0 (aref *hle-match-table* 1) 0)
  (setq *rsx-spu-owed* 0)                ; counted on the clock and the SPUs that go (spu.lisp)
  nil)

(defun hle-state-list-check ()
  "after a state's globals were loaded: 0 when its HLE function list is this build's, 1 another list, 2 none"
  (let ((n (aref *hle-table* 0)) (h (aref *hle-table* 1)))
    (cond ((and (= n hle-function-count) (= h hle-table-hash)) 0)
          ((and (= n 0) (= h 0)) 2)
          (t 1))))

(defun hle-state-match-check ()
  "after a state's globals were loaded: 0 when its DEFHLE-MATCH table matches this build's (or no matched
   sites were saved), 1 another table, 2 matched sites present with no table hash recorded"
  (let ((n (aref *hle-match-table* 0)) (h (aref *hle-match-table* 1)))
    (cond ((and (= n hle-match-pattern-count) (= h hle-match-table-hash)) 0)
          ((and (= n 0) (= h 0)) (if (= *hle-match-count* 0) 0 2))
          (t 1))))

(defun hle-state-after-load (r)
  "the state load's result R (host-state-load) -> R, or -4 when the state's HLE function or match list is not
   this build's, after saying both"
  (declare (type (signed-byte 32) r))
  (let ((n (aref *hle-table* 0)) (h (aref *hle-table* 1)) (k (hle-state-list-check))
        (mn (aref *hle-match-table* 0)) (mh (aref *hle-match-table* 1)) (mk (hle-state-match-check)))
    (cond ((/= r 0)
           ;; nothing loaded: the running machine's list again
           (setf (aref *hle-table* 0) (aref *hle-table-kept* 0) (aref *hle-table* 1) (aref *hle-table-kept* 1)
                 (aref *hle-match-table* 0) (aref *hle-match-table-kept* 0)
                 (aref *hle-match-table* 1) (aref *hle-match-table-kept* 1))
           r)
          ((and (= k 0) (= mk 0))
           (setf (aref *hle-match-table* 0) hle-match-pattern-count
                 (aref *hle-match-table* 1) hle-match-table-hash)
           (spu-wait-loaded)
           0)
          ((= k 2)
           (lib:say 0 "state: no HLE function list in it (saved before the list was recorded), this build has "
                    (udec hle-function-count) " (hash " (hex hle-table-hash 8) "): its imports may call the wrong"
                    " functions, so it is not run")
           -4)
          ((/= k 0)
           (lib:say 0 "state: from a build with " (udec n) " HLE functions (hash " (hex h 8) "), this one "
                    (udec hle-function-count) " (hash " (hex hle-table-hash 8) "): its imports would call the"
                    " wrong functions, so it is not run")
           -4)
          ((= mk 2)
           (lib:say 0 "state: has matched PPU sites without a match table hash, this build has "
                    (udec hle-match-pattern-count) " (hash " (hex hle-match-table-hash 8) "): not run")
           -4)
          (t
           (lib:say 0 "state: from a build with " (udec mn) " matched PPU patterns (hash " (hex mh 8) "), this one "
                    (udec hle-match-pattern-count) " (hash " (hex hle-match-table-hash 8) "): not run")
           -4))))

(defun hle-write-thunk (index)
  (declare (type (unsigned-byte 26) index))
  (mem-write 32 (hle-thunk-address index) (hle-trap-word index))
  (mem-write 32 (+ (hle-thunk-address index) 4) #x4E800020)   ; blr
  (mem-write 32 (hle-opd-address index) (hle-thunk-address index))
  (mem-write 32 (+ (hle-opd-address index) 4) 0))

(defun hle-install-thunks ()
  (dotimes (i hle-function-count) (hle-write-thunk i)))

(defun hle-bind-unknown (module nid)
  "an index whose thunk reports MODULE's unknown NID when called; -1 when full"
  (declare (type (unsigned-byte 32) module nid))
  (let ((found -1))
    (declare (type (signed-byte 32) found))
    (dotimes (j *hle-unbound-count*)
      (when (and (= (aref *hle-unbound-module* j) module) (= (aref *hle-unbound-nid* j) nid))
        (setq found j)))
    (cond ((>= found 0) (+ hle-function-count found))
          ((>= *hle-unbound-count* hle-unbound-max) -1)
          (t (let ((j *hle-unbound-count*))
               (setf (aref *hle-unbound-module* j) (wrap 16 module)
                     (aref *hle-unbound-nid* j) nid)
               (setq *hle-unbound-count* (1+ j))
               (hle-write-thunk (+ hle-function-count j))
               (+ hle-function-count j))))))

(defun hle-reset ()
  "Forget all HLE state (a new process)."
  (hle-calls-reset)
  (setf (aref *hle-table* 0) hle-function-count (aref *hle-table* 1) hle-table-hash
        (aref *hle-match-table* 0) hle-match-pattern-count (aref *hle-match-table* 1) hle-match-table-hash)
  (setq *hle-stop* hle-stop-none
        *hle-unbound-count* 0
        *prx-scratch* 0
        *pad-max-connect* 0
        *process-sdk-version* #xFFFFFFFF
        *process-authid* 0
        *process-ctrl-flags* 0
        *lv2-said* 0
        *gcm-system-mode* 0)
  (dotimes (i 16) (setf (aref *board-storage* i) 0))
  (setf (arena-count *user-arena*) (ash (build-line-size ps3 user) -16))
  (arena-reset *user-arena*)
  (dotimes (i 4096) (setf (aref *user-page-1m* i) 0 (aref *user-page-cont* i) 0))
  (arena-reset *sys-arena*)
  (arena-reset *stack-arena*)
  (ppu-thread-reset)
  (obj-reset)
  (mm-reset)
  (timer-recompute)
  (sched-reset)
  ;; declarative LV2 syncpoint hints for core:concplan (latency weights & multi-waiter event queue mux)
  (sched-conc-set-kind-hint wait-lwmutex 4 0)
  (sched-conc-set-kind-hint wait-mutex 3 0)
  (sched-conc-set-kind-hint wait-cond 2 0)
  (sched-conc-set-kind-hint wait-lwcond 2 0)
  (sched-conc-set-kind-hint wait-sema 2 0)
  (sched-conc-set-kind-hint wait-rlock 2 0)
  (sched-conc-set-kind-hint wait-wlock 2 0)
  (sched-conc-set-kind-hint wait-eflag 2 0)
  (sched-conc-set-kind-hint wait-equeue 2 1)
  (sched-conc-set-kind-hint wait-spu-group 2 0)
  (sched-conc-set-kind-hint wait-once 2 0)
  (setq *sched-insn* 0)
  (prx-thread-reset)
  (tls-reset)
  (sysutil-reset)
  (video-reset)
  (msgdlg-reset)
  (osk-reset)
  (gcm-reset)
  (plat-reset)
  (fs-reset)
  (kbmouse-reset)
  (net-reset)
  (nodevice-reset)
  (np-reset)
  (spu-reset)
  (codec-reset)
  (spurs-reset)
  (spurs-ef-reset)
  (prx-reset)
  (hle-match-reset)
  (sputhr-reset)
  (jc-reset)
  (csync-reset)
  (random-reset)
  (sys-heap-reset)
  (mempool-reset)
  (sail-reset)
  (resc-reset)
  (sq-reset)
  (fsdir-reset) (game-reset) (audio-reset) (avconf-reset) (savedata-reset) (trophy-reset)
  (temperature-reset)
  (pngdec-reset)
  (jpgdec-reset)
  (userinfo-reset)
  (mediaext-reset)
  (rtc-reset)
  (vsh-reset))

;; the PPU's opcode-1 trap (isa.ppc:hle-trap) lands here
(defun hle-trap (cpu index)
  (declare (type ppu cpu) (type (unsigned-byte 26) index))
  (hle-call-index cpu index)
  nil)

(defun hle-write-insn (insn)
  "the word INSN a run stopped at: a call of an HLE function by the function's name, or its NID where nothing answers
   it, as the number in the trap word is its place in the table and moves with every function added; else the word"
  (declare (type (unsigned-byte 32) insn))
  (let ((k (hle-trap-index insn)))
    (cond ((< k 0) (host-write-string "insn ") (host-write-hex insn 8))
          ((>= k +hle-match-trap-base+)
           (host-write-string "call ")
           (hle-match-write-name (- k +hle-match-trap-base+)))
          ((< k hle-function-count)
           (host-write-string "call ")
           (hle-write-call-name (logior #x80000000 k)))
          (t (host-write-string "call of unknown NID ")
             (host-write-hex (aref *hle-unbound-nid* (- k hle-function-count)) 8)))))
