;;;; main.lisp - the Switch as a program: load a program, run its main thread until the first SVC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch's part of the emulator binary of XSPE_MACHINE=nx; the command
;;;; line's shared options, the run loop and save states are the run
;;;; interface's (src/run/machine.lisp). IMAGE is an NRO (a name that ends
;;;; in .nro), an NSP or an XCI (a game's dump, read in place with the
;;;; user's keys: --keys, --title-keys, and --update for an update's dump
;;;; laid over it), or an ExeFS folder (main.npdm, rtld, main, subsdk*, sdk):
;;;; Horizon's loader (src/sys/horizon/loader) places and relocates it in the
;;;; wide space. The main thread starts at the first module's base, its
;;;; stack pointer at +CODE-BASE+ (the stack grows down below the code).
;;;;
;;;;   * In a build with the kernel (the services switch: the mle and hle
;;;;     modes, hle the default), the step
;;;;     that boots the kernel (horizon-boot, src/sys/horizon/kernel/boot.lisp)
;;;;     resets the kernel, IPC and the services, launches the file system
;;;;     (the temporary storage emptied, the RomFS: a dump's, else the game
;;;;     folder's: the parent of the ExeFS folder, as the extraction leaves
;;;;     it; an NRO has none) and makes the main thread. The threads then run on the kernel
;;;;     until the process exits or a stop (said).
;;;;   * In a build with neither the kernel nor the hardware
;;;;     (-DXSPE_SERVICES=OFF), the main thread runs in the A64 interpreter
;;;;     until an SVC: there is no kernel, so the run ends there and says
;;;;     which (src/sys/nx/README.md, "Plan").
;;;;   * In an lle build (the devices and boot-direct switches), IMAGE is a payload for
;;;;     the BPMP (Hekate's, say), placed in IRAM with the T210 and the board
;;;;     at reset and the SD card's image from --sd (soc/boot.lisp), run by
;;;;     the BPMP (bpmp/bpmp.lisp) a frame of the display at a time, the DC's
;;;;     picture shown; no Horizon program is loaded.
;;;;
;;;; A save state does not hold the kernel's, IPC's and fs's state yet: a
;;;; build with the kernel refuses to load one.

(defpackage :sys.nx.main
  (:use :cl :core :lib :isa.a64 :sys.horizon :sys.nx :run))

(in-package :sys.nx.main)

(declaim (type u32 *opt-sd*))
(defparameter *opt-sd* arg-none)
(declaim (type u32 *opt-keys*))
(defparameter *opt-keys* arg-none)
(declaim (type u32 *opt-emmc*))
(defparameter *opt-emmc* arg-none)
(declaim (type u32 *opt-title-keys* *opt-update*))
(defparameter *opt-title-keys* arg-none)
(defparameter *opt-update* arg-none)
(declaim (type u64 *opt-watch* *opt-watch-pa*))
(defparameter *opt-watch* 0)
(defparameter *opt-watch-pa* 0)
(declaim (type u64 *opt-ldn-addr*))
(defparameter *opt-ldn-addr* 0)               ; 0 iface, 1 loop

(build-case
  (:boot-direct
   (define-machine-options "IMAGE: a payload for the BPMP (as RCM loads one: Hekate's, say)"
     (:path "--sd" *opt-sd* "FILE" "the SD card's backing image, raw or Android sparse (img2simg), in SDMMC1's slot; writes last the run")
     (:path "--emmc" *opt-emmc* "FILE|@SECTOR" "the eMMC in SDMMC4: an image laid out as an emuMMC (BOOT0, BOOT1, the user area; its writes refused), or @SECTOR: the SD card's image from that sector (an emuMMC there; writes as the card's)")
     (:path "--keys" *opt-keys* "FILE" "a keys file (name = hex): with tsec_key and tsec_root_key_0N the TSEC answers its keygen firmware (HLE, an open issue)")
     (:number "--watch" *opt-watch* "VA" "say each CPU write to the 64 bytes from virtual VA (#x hex), any process's, with its pc (--log 1; default 0: none)")
     (:number "--watch-pa" *opt-watch-pa* "PA" "say each CPU write to the 64 bytes from physical PA, at any EL (default 0: none)")))
  (t (define-machine-options "IMAGE: a Switch program: an NRO, an NSP or XCI (read in place, with the keys), or an ExeFS folder (main.npdm, main, subsdk*)"
       (:path "--keys" *opt-keys* "FILE" "prod.keys, read in place (default: ScarletNX's, in its data folder, else ~/.switch's)")
       (:path "--title-keys" *opt-title-keys* "FILE" "title.keys, for an NCA whose ticket the dump lacks (default: found as prod.keys is)")
       (:path "--update" *opt-update* "FILE" "an update's NSP or XCI, laid over the game's (default: the one IMAGE holds, if any)")
       (:word "--ldn-addr" *opt-ldn-addr* "WHERE" "the address of local play (ldn) on --net lan and host: iface, the host's interface's (127.0.0.N when it has none); loop, 127.0.0.N, the first N that no other console on this host has, for several consoles on one host (default iface)" ("iface" "loop") :setting "LDN_ADDR"))))

;; ldn's address to the services (src/sys/horizon/service/ldn.lisp), in a build with them: ldn's variable is
;; found when this expands, not named where a build without them reads it
(defmacro nx-apply-ldn ()
  (when (build-has :services)
    `(setq ,(find-symbol "*LDN-ADDR-LOOP*" "SYS.HORIZON.SERVICE") (if (= *opt-ldn-addr* 1) 1 0))))

;; the save state: with the kernel, the thread machinery's too (sched's define-machine-state); sched is loaded
;; with the kernel only, so its macro is found when this expands, not named where a build without it reads it
(defmacro nx-define-state ()
  ;; a dump's keys (src/sys/horizon/loader/nca.lisp, keys.lisp) are left out: a state is a file
  (if (build-has :services)
      `(,(find-symbol "DEFINE-MACHINE-STATE" "SCHED") :packages (:sys.horizon :sys.nx) :except (*nca-key* *tik-key*))
      `(define-state :packages (:sys.horizon :sys.nx) :except (*nca-key* *tik-key*))))

(nx-define-state)

;; the main thread's stack: below the code region
(defconstant +stack-top+ +code-base+)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3) *horizon-trace* (if (>= *opt-log* 4) 1 0))
  (nx-apply-ldn)
  (setq *a64-watch-va* *opt-watch* *a64-watch-pa* *opt-watch-pa*)
  ;; the kernel's threads on host threads, unless the run is to be the same every time (--deterministic)
  (build-case (:services (horizon-threads *opt-deterministic*)) (t nil)))

(defun machine-deterministic-p ()
  "the kernel's threads on the deterministic scheduler: --deterministic, or a build without host threads"
  (build-case (:services (or (= *opt-deterministic* 1) (not (build-has :threads-host)))) (t t)))

(defun machine-size ()
  ;; boot-direct: the panel as the console shows it, 1280 x 720, at half its size
  (build-case (:boot-direct (+ 640 (* 65536 360))) (t (+ 1280 (* 65536 720)))))

;; the frames shown: with the kernel, vi's count (src/sys/horizon/service/vi.lisp, *VI-SHOWN*): each frame of the
;; shown layer once its fences are reached, from the binder's QUEUE_BUFFER or NVN's QueuePresentTexture, as
;; ScarletNX's g_frames counts frame_shown ([SCARLETNX], present.c); boot-direct: the display's frames. vi is
;; loaded with the kernel only, so its variable is found when this expands, not named where a build without it
;; reads it
(defmacro nx-frames ()
  (if (build-has :services) (find-symbol "*VI-SHOWN*" "SYS.HORIZON.SERVICE") '*nx-frames*))
(define-machine-counters :frames (nx-frames) :insns *nx-insns* :clock (build-case (:services (horizon-clock)) (t 0))
                         :loaded ((apply-options) (rec-reset-if-any)))

(defun machine-boot-direct ()
  "the payload into IRAM, the T210 at reset (soc/boot.lisp): the wide space holds IRAM and DRAM at their
   physical addresses"
  (host-wmem-reserve +aspace-bits+)
  (stage-reset)
  (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4096))
         (sd (stage-alloc 4096)) (sdn (if (= *opt-sd* arg-none) 0 (host-arg *opt-sd* sd 4096)))
         (ks (stage-alloc 4096)) (ksn (if (= *opt-keys* arg-none) 0 (host-arg *opt-keys* ks 4096)))
         (em (stage-alloc 4096)) (emn (if (= *opt-emmc* arg-none) 0 (host-arg *opt-emmc* em 4096))))
    (declare (type (signed-byte 32) n sdn ksn emn))
    (cond ((<= n 0) fmt-e-io)
          ((/= (nx-boot-direct p n sd (max sdn 0) ks (max ksn 0) em (max emn 0)) 0) fmt-e-io)
          (t (nx-cpu-direct-reset) fmt-ok))))

(defun machine-boot ()
  (apply-options)
  (build-case
    (:boot-direct (machine-boot-direct))
    (t (machine-boot-program))))

(declaim (type u32 *path-arg-len*))
(defparameter *path-arg-len* 0)
(defun stage-path-arg (i)
  "command-line argument I staged, a path -> its address, its length in *PATH-ARG-LEN* (0 when I is ARG-NONE)"
  (declare (type u32 i))
  (let ((p (stage-alloc 4096)))
    (setq *path-arg-len* (if (= i arg-none) 0 (wrap 32 (max 0 (host-arg i p 4096)))))
    p))

(defun machine-boot-program ()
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
                  (say 0 "nx: " (udec *mod-count*) " modules from " (hex (aref *mod-base* 0) 10)
                       "; the program relocates itself, as on the console")
                  (say 0 "nx: " (udec *mod-count*) " modules from " (hex (aref *mod-base* 0) 10)
                       "; relocated by the loader (no rtld)"))
              (build-case
                ;; the step that boots the kernel
                (:services (let ((d (program-game-dir p n)))
                             (when (/= (horizon-boot *program-entry* d *game-dir-len* +stack-top+) 0)
                               (setq r fmt-e-unsupported))))
                (t (let ((cpu *nx-cpu*))
                     (setf (a64-pc cpu) *program-entry*
                           (aref (a64-x cpu) 31) +stack-top+)))))
            r)))))

(defun machine-run (until)
  "with the kernel: its threads up to virtual time UNTIL or a million
   instructions; boot-direct: the BPMP for a frame of the display; else: the
   main thread until an exception, where the run ends"
  (declare (type u64 until) (ignorable until))
  (build-case
    (:services (let ((r (horizon-run until 1000000)))
                 (setq *nx-insns* (+ *nx-insns* *horizon-ran*))
                 (case r (0 +run-go+) (1 +run-exit+) (t +run-fault+))))
    (:boot-direct
     (let ((r (nx-run-direct *opt-insns*)))
       (setq *nx-insns* (nx-direct-insns) *nx-frames* (+ *nx-frames* 1))
       (case r (0 +run-go+) (1 +run-exit+) (t +run-fault+))))
    (t (machine-run-interp))))

(defun machine-run-interp ()
  "the main thread in the A64 interpreter until an exception: no kernel, so the run ends there"
  (let* ((cpu *nx-cpu*) (n (a64-run cpu 0 1000000)))
    (setq *nx-insns* (+ *nx-insns* n))
    (cond ((= (a64-exc cpu) 0) +run-go+)
          ((= (a64-exc cpu) +exc-syscall+)
           (let ((n (ldb (byte 16 5) (wmem-read 32 (ldb (byte +aspace-bits+ 0) (a64-pc cpu))))))
             (host-write-string "nx: svc #")
             (host-write-hex n 2)
             (host-write-string " ")
             (svc-say-name n)
             (say 0 " at " (hex (a64-pc cpu) 10) ": no kernel in this build"))
           +run-exit+)
          (t (say 0 "nx: exception " (udec (a64-exc cpu)) " at " (hex (a64-pc cpu) 10))
             +run-fault+))))

(defun machine-state-check (r)
  "a build with the kernel refuses a state (-4, run.lisp's +STATE-REFUSED+):
   it does not hold the kernel's, IPC's and fs's state"
  (declare (type (signed-byte 32) r))
  (build-case
    (:services (if (= r 0)
                   (progn (say 0 "nx: a save state does not hold the kernel's state yet: refused") -4)
                   r))
    (t r)))

(defun machine-status ()
  (say 0 "ok frame " (udec (nx-frames)) " insns " (udec *nx-insns*)))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (build-case (:boot-direct (nx-direct-summary)))
  (nvn-lookups-say)                                     ; at --log 4, when no frame was shown
  (build-case (:services (horizon-summary)))
  (say 0 "run: instructions " (udec *nx-insns*) ", frames " (udec (nx-frames)))
  (rec-say-summary))

(define-machine-entry)
