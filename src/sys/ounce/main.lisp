;;;; main.lisp - the Switch 2 as a program: load a program, run it on Horizon's kernel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch 2's part of the emulator binary of XSPE_MACHINE=ounce, from
;;;; the Switch's (src/sys/nx/main.lisp) with no lle mode; the command
;;;; line's shared options, the run loop and save states are the run
;;;; interface's (src/run/machine.lisp). IMAGE is an NRO (a name that ends
;;;; in .nro), an NSP or an XCI (a game's dump, read in place with the
;;;; user's keys, src/os/horizon/loader/dump.lisp), or an ExeFS folder
;;;; (main.npdm, rtld, main, subsdk*, sdk):
;;;; Horizon's loader (src/os/horizon/loader) places and relocates it in the
;;;; wide space, and refuses an NPDM of the Switch by name (params.lisp). The
;;;; main thread starts at the first module's base, its stack pointer at
;;;; +CODE-BASE+ (the stack grows down below the code).
;;;;
;;;;   * In a build with the kernel (the services switch: the mle and hle
;;;;     modes, hle the default), the step that boots the kernel
;;;;     (horizon-boot, src/os/horizon/kernel/boot.lisp) resets the kernel,
;;;;     IPC and the services, launches the file system (the temporary
;;;;     storage emptied, the RomFS: a dump's, else the game folder's: the
;;;;     parent of the ExeFS folder; an NRO has none) and makes the main
;;;;     thread. The threads
;;;;     then run on the kernel until the process exits or a stop (said).
;;;;   * In a build with no kernel (-DXSPE_SERVICES=OFF), the main thread runs
;;;;     in the A64 interpreter until an SVC, where the run ends and says
;;;;     which.
;;;;
;;;; A save state does not hold the kernel's, IPC's and fs's state yet: a
;;;; build with the kernel refuses to load one.

(defpackage :sys.ounce.main
  (:use :cl :core :lib :isa.a64 :os.horizon :sys.ounce :run))

(in-package :sys.ounce.main)

(declaim (type u64 *opt-tv-resolution*))
(defparameter *opt-tv-resolution* 0)          ; 0 1080, 1 2160
(declaim (type u32 *opt-keys* *opt-title-keys* *opt-update*))
(defparameter *opt-keys* arg-none)
(defparameter *opt-title-keys* arg-none)
(defparameter *opt-update* arg-none)
(declaim (type u64 *opt-ldn-addr*))
(defparameter *opt-ldn-addr* 0)               ; 0 iface, 1 loop

(define-machine-options "IMAGE: a Switch 2 program: an NRO, an NSP or XCI (read in place, with the keys), or an ExeFS folder (main.npdm, main, subsdk*)"
  (:path "--keys" *opt-keys* "FILE" "prod.keys, read in place (default: ScarletNX's, in its data folder, else ~/.switch's)")
  (:path "--title-keys" *opt-title-keys* "FILE" "title.keys, for an NCA whose ticket the dump lacks (default: found as prod.keys is)")
  (:path "--update" *opt-update* "FILE" "an update's NSP or XCI, laid over the game's (default: the one IMAGE holds, if any)")
  (:word "--tv-resolution" *opt-tv-resolution* "R" "the picture am tells the game the TV in the dock shows: 1080 (1920x1080) or 2160 (3840x2160) (default 1080)" ("1080" "2160") :setting "TV_RESOLUTION")
  (:word "--ldn-addr" *opt-ldn-addr* "WHERE" "the address of local play (ldn) on --net lan and host: iface, the host's interface's (127.0.0.N when it has none); loop, 127.0.0.N, the first N that no other console on this host has, for several consoles on one host (default iface)" ("iface" "loop") :setting "LDN_ADDR"))

;; the TV's picture to am and ldn's address to ldn (src/os/horizon/service/am.lisp, ldn.lisp), in a build with
;; the services: their variables are found when this expands, not named where a build without them reads them
(defmacro ounce-apply-tv ()
  (when (build-has :services)
    `(progn (setq ,(find-symbol "*AM-TV-2160*" "OS.HORIZON.SERVICE") (if (= *opt-tv-resolution* 1) 1 0))
            (setq ,(find-symbol "*LDN-ADDR-LOOP*" "OS.HORIZON.SERVICE") (if (= *opt-ldn-addr* 1) 1 0)))))

;; the save state: with the kernel, the thread machinery's too (sched's define-machine-state); sched is loaded
;; with the kernel only, so its macro is found when this expands, not named where a build without it reads it
(defmacro ounce-define-state ()
  ;; a dump's keys (src/os/horizon/loader/nca.lisp, keys.lisp) are left out: a state is a file
  (if (build-has :services)
      `(,(find-symbol "DEFINE-MACHINE-STATE" "SCHED") :packages (:os.horizon :sys.ounce) :except (*nca-key* *tik-key*))
      `(define-state :packages (:os.horizon :sys.ounce) :except (*nca-key* *tik-key*))))

(ounce-define-state)

;; the main thread's stack: below the code region
(defconstant +stack-top+ +code-base+)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3) *horizon-trace* (if (>= *opt-log* 4) 1 0))
  (ounce-apply-tv)
  ;; the kernel's threads on host threads, unless the run is to be the same every time (--deterministic)
  (build-case (:services (horizon-threads *opt-deterministic*)) (t nil))
  nil)

(defun machine-deterministic-p ()
  "the kernel's threads on the deterministic scheduler: --deterministic, or a build without host threads"
  (build-case (:services (or (= *opt-deterministic* 1) (not (build-has :threads-host)))) (t t)))

(defun machine-size () (+ 1280 (* 65536 720)))

(defun machine-title-id ()
  (title-hex *npdm-title* 16))

;; the frames shown: with the kernel, vi's count (src/os/horizon/service/vi.lisp, *VI-SHOWN*), as the Switch's
;; (src/sys/nx/main.lisp, NX-FRAMES); with no kernel, none. vi's variable is found when this expands
(defmacro ounce-frames ()
  (if (build-has :services) (find-symbol "*VI-SHOWN*" "OS.HORIZON.SERVICE") 0))
(define-machine-counters :frames (ounce-frames) :insns *ounce-insns*
                         :clock (build-case (:services (horizon-clock)) (t 0)) :loaded ((apply-options) (rec-reset-if-any)))

(declaim (type u32 *path-arg-len*))
(defparameter *path-arg-len* 0)
(defun stage-path-arg (i)
  "command-line argument I staged, a path -> its address, its length in *PATH-ARG-LEN* (0 when I is ARG-NONE)"
  (declare (type u32 i))
  (let ((p (stage-alloc 4096)))
    (setq *path-arg-len* (if (= i arg-none) 0 (wrap 32 (max 0 (host-arg i p 4096)))))
    p))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve +aspace-bits+)
  (stage-reset)
  (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4096)))
    (if (<= n 0)
        fmt-e-io
        (let* ((u (stage-path-arg *opt-update*)) (un *path-arg-len*)
               (k (stage-path-arg *opt-keys*)) (kn *path-arg-len*)
               (tk (stage-path-arg *opt-title-keys*)) (tn *path-arg-len*))
          (declare (type u32 u un k kn tk tn))
          (dump-options u un k kn tk tn)
          (let ((r (program-load-image p n)))
            (declare (type (signed-byte 32) r))
            (when (= r fmt-ok)
              (if (= *program-entry* (aref *mod-base* 0))
                  (say 0 "ounce: " (udec *mod-count*) " modules from " (hex (aref *mod-base* 0) 10)
                       "; the program relocates itself, as on the console")
                  (say 0 "ounce: " (udec *mod-count*) " modules from " (hex (aref *mod-base* 0) 10)
                       "; relocated by the loader (no rtld)"))
              (build-case
                ;; the step that boots the kernel
                (:services (let ((d (program-game-dir p n)))
                             (when (/= (horizon-boot *program-entry* d *game-dir-len* +stack-top+) 0)
                               (setq r fmt-e-unsupported))))
                (t (let ((cpu *ounce-cpu*))
                     (setf (a64-pc cpu) *program-entry*
                           (aref (a64-x cpu) 31) +stack-top+)))))
            r)))))

(defun machine-run (until)
  "with the kernel: its threads up to virtual time UNTIL or a million
   instructions; else: the main thread until an exception, where the run ends"
  (declare (type u64 until) (ignorable until))
  (build-case
    (:services (let ((r (horizon-run until 1000000)))
                 (setq *ounce-insns* (+ *ounce-insns* *horizon-ran*))
                 (case r (0 +run-go+) (1 +run-exit+) (t +run-fault+))))
    (t (machine-run-interp))))

(defun machine-run-interp ()
  "the main thread in the A64 interpreter until an exception: no kernel, so the run ends there"
  (let* ((cpu *ounce-cpu*) (n (a64-run cpu 0 1000000)))
    (setq *ounce-insns* (+ *ounce-insns* n))
    (cond ((= (a64-exc cpu) 0) +run-go+)
          ((= (a64-exc cpu) +exc-syscall+)
           (let ((n (ldb (byte 16 5) (wmem-read 32 (ldb (byte +aspace-bits+ 0) (a64-pc cpu))))))
             (host-write-string "ounce: svc #")
             (host-write-hex n 2)
             (host-write-string " ")
             (svc-say-name n)
             (say 0 " at " (hex (a64-pc cpu) 10) ": no kernel in this build"))
           +run-exit+)
          (t (say 0 "ounce: exception " (udec (a64-exc cpu)) " at " (hex (a64-pc cpu) 10))
             +run-fault+))))

(defun machine-state-check (r)
  "a build with the kernel refuses a state (-4, run.lisp's +STATE-REFUSED+):
   it does not hold the kernel's, IPC's and fs's state"
  (declare (type (signed-byte 32) r))
  (build-case
    (:services (if (= r 0)
                   (progn (say 0 "ounce: a save state does not hold the kernel's state yet: refused") -4)
                   r))
    (t r)))

(defun machine-status ()
  (say 0 "ok frame " (udec (ounce-frames)) " insns " (udec *ounce-insns*)))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (nvn-lookups-say)                                     ; at --log 4, when no frame was shown
  (build-case (:services (horizon-summary)))
  (say 0 "run: instructions " (udec *ounce-insns*) ", frames " (udec (ounce-frames)))
  (rec-say-summary))

(define-machine-entry)
