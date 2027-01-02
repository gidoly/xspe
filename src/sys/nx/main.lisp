;;;; main.lisp - the Switch as a program: load a program, run its main thread until the first SVC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch's part of the emulator binary of XSPE_MACHINE=nx; the command
;;;; line's shared options, the run loop and save states are the run
;;;; interface's (src/run/machine.lisp). IMAGE is an NRO (a name that ends
;;;; in .nro), an NSP or an XCI (a game's dump, read in place with the
;;;; user's keys: --keys, --title-keys, and --update for an update's dump
;;;; laid over it), or an ExeFS folder (main.npdm, rtld, main, subsdk*, sdk):
;;;; Horizon's loader (src/os/horizon/loader) places and relocates it in the
;;;; wide space. The main thread starts at the first module's base, its
;;;; stack pointer at +CODE-BASE+ (the stack grows down below the code).
;;;;
;;;;   * In a build with the kernel (the services switch: the mle and hle
;;;;     modes, hle the default), the step
;;;;     that boots the kernel (horizon-boot, src/os/horizon/kernel/boot.lisp)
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
;;;; A save state does not hold the kernel's, the services', IPC's and fs's
;;;; part of the machine yet: a build with them refuses to save or load one.
;;;; An lle build's holds the whole board (soc/state.lisp).

(defpackage :sys.nx.main
  (:use :cl :core :lib :isa.a64 :os.horizon :sys.nx :run))

(in-package :sys.nx.main)

(declaim (type u32 *opt-sd*))
(defparameter *opt-sd* arg-none)
(declaim (type u32 *opt-keys*))
(defparameter *opt-keys* arg-none)
(declaim (type u32 *opt-emmc*))
(defparameter *opt-emmc* arg-none)
(declaim (type u32 *opt-sd-keep* *opt-emmc-keep*))
(defparameter *opt-sd-keep* 0)
(defparameter *opt-emmc-keep* 0)
(declaim (type u32 *opt-bootrom* *opt-fuse*))
(defparameter *opt-bootrom* arg-none)
(defparameter *opt-fuse* arg-none)
(declaim (type u32 *opt-title-keys* *opt-update* *opt-mod* *opt-mods-dir* *opt-firmware*))
(defparameter *opt-title-keys* arg-none)
(defparameter *opt-update* arg-none)
(defparameter *opt-mod* arg-none)
(defparameter *opt-mods-dir* arg-none)
(defparameter *opt-firmware* arg-none)
(declaim (type u64 *opt-watch* *opt-watch-pa* *opt-a57-rate* *opt-a57-turn* *opt-a57-span* *opt-gpu-delay* *opt-kept*))
(defparameter *opt-watch* 0)
(defparameter *opt-watch-pa* 0)
(defparameter *opt-a57-rate* 1)
(defparameter *opt-kept* 1)
(defparameter *opt-a57-turn* 128)
(defparameter *opt-a57-span* 64)
(defparameter *opt-gpu-delay* 1000)          ; src/sys/nx/gpuchan says why so many
(declaim (type u64 *opt-rails*))
(defparameter *opt-rails* 0)                  ; 0 joycons, 1 none
(declaim (type u64 *opt-ldn-addr*))
(defparameter *opt-ldn-addr* 0)               ; 0 iface, 1 loop
(declaim (type u64 *opt-hook-verify* *opt-gpuwb* *opt-no-gpuwb* *opt-no-idle-skip*))
(defparameter *opt-hook-verify* 0)
(defparameter *opt-gpuwb* 0)
(defparameter *opt-no-gpuwb* 0)
(defparameter *opt-no-idle-skip* 0)

(build-case
  (:boot-direct
   (define-machine-options "IMAGE: a payload for the BPMP (as RCM loads one: Hekate's, say)"
     (:path "--sd" *opt-sd* "FILE" "the SD card's backing image, raw or Android sparse (img2simg), in SDMMC1's slot; writes last the run unless --sd-keep")
     (:flag "--sd-keep" *opt-sd-keep* "keep the SD card's writes in FILE.xov beside its image and load them at the next run (default: writes last the run)")
     (:path "--emmc" *opt-emmc* "FILE|@SECTOR" "the eMMC in SDMMC4: an image laid out as an emuMMC (BOOT0, BOOT1, the user area; writes last the run unless --emmc-keep), or @SECTOR: the SD card's image from that sector (an emuMMC there; its overlay is the SD image's)")
     (:flag "--emmc-keep" *opt-emmc-keep* "keep the eMMC's writes in FILE.xov beside its image and load them at the next run; with @SECTOR the file is the SD image's FILE.xov (default: writes last the run)")
     (:path "--keys" *opt-keys* "FILE" "a keys file (name = hex): with tsec_key and tsec_root_key_0N the TSEC answers its keygen firmware (HLE, an open issue)")
     (:path "--bootrom" *opt-bootrom* "FILE" "T210 internal boot ROM (iROM, up to 96 KiB) mapped at 0010_0000h with vector alias at 0; starts BPMP at 0010_0000h")
     (:path "--fuse" *opt-fuse* "FILE" "T210 fuse dump (raw 1024-byte image or name = hex text) loaded at coldboot")
     (:word "--rails" *opt-rails* "WHAT" "what is on the console's two rails: joycons, the left and the right one, the host's first pad their buttons and sticks; none (default joycons)" ("joycons" "none"))
     (:number "--watch" *opt-watch* "VA" "say each CPU write to the 64 bytes from virtual VA (#x hex), any process's, with its pc (--log 1; default 0: none)")
     (:number "--watch-pa" *opt-watch-pa* "PA" "say each CPU write to the 64 bytes from physical PA, at any EL (default 0: none)")
     (:number "--a57-rate" *opt-a57-rate* "K" "Cortex-A57 instructions per BPMP tick (32*K per us; a model of speed, not a cycle count; default 1)" :range (1 65536))
     (:number "--kept-translations" *opt-kept* "N" "the Cortex-A57s' recompiled blocks, kept from one run to the next in the shader cache's folder: 0 no, 1 yes (default), 2 a check: each block is made afresh and compared" :range (0 2))
     (:number "--a57-turn" *opt-a57-turn* "N" "instructions a Cortex-A57 core runs before the next one at work has its turn (default 128; 1: the finest order)" :range (1 65536))
     (:number "--a57-span" *opt-a57-span* "US" "microseconds that Cortex-A57 cores at work run in one go while nothing is due (default 64; 1: each by itself)" :range (1 4096))
     (:flag "--no-idle-skip" *opt-no-idle-skip* "run a loop that only waits instruction by instruction (default: one turn, and those alike up to the next event counted)")
     (:number "--gpu-delay" *opt-gpu-delay* "US" "microseconds from a doorbell to the end of its work, as the guest sees it: so long the GPU's work may take beside the CPUs, on a host thread (default 1000; 0: at once, the CPUs wait)" :range (0 16000))
     (:flag "--no-gpuwb" *opt-no-gpuwb* "what the GPU draws goes to memory at each of its semaphores, not when somebody touches it or never")))
  (t (define-machine-options "IMAGE: a Switch program: an NRO, an NSP or XCI (read in place, with the keys), or an ExeFS folder (main.npdm, main, subsdk*)"
       (:path "--keys" *opt-keys* "FILE" "prod.keys, read in place (default: ScarletNX's, in its data folder, else ~/.switch's)")
       (:path "--title-keys" *opt-title-keys* "FILE" "title.keys, for an NCA whose ticket the dump lacks (default: found as prod.keys is)")
       (:path "--update" *opt-update* "FILE" "an update's NSP or XCI, laid over the game's (default: the one IMAGE holds, if any)")
       (:path "--mod" *opt-mod* "DIR" "a mod folder (exefs/, romfs/) laid over the game's ExeFS and extracted RomFS; repeatable, later wins")
       (:path "--mods-dir" *opt-mods-dir* "DIR" "a parent folder of mod subdirectories (ScarletNX mods/ layout), applied in sorted order")
       (:setting "--save" "SAVE" "DIR" "save data root directory (default: FS-ROOT/nx/save)")
       (:path "--firmware" *opt-firmware* "DIR" "firmware directory (registered .nca archives, system/archives/<id>.romfs, or fonts/)")
       (:flag "--hook-verify" *opt-hook-verify* "each call of a hook that says what it may touch, the C library's first, runs the program's own code too: the differences and how many calls agreed; the threads on the deterministic scheduler")
       (:flag "--gpuwb" *opt-gpuwb* "arm live wide-memory page traps on GPU-owned render targets and compute writebacks (default: on when host-wmem-guard is supported)")
       (:flag "--no-gpuwb" *opt-no-gpuwb* "disable live wide-memory page traps for GPU-owned render targets and compute writebacks (eager writeback fallback)")
       (:flag "--no-idle-skip" *opt-no-idle-skip* "run a loop that only waits instruction by instruction (default: one turn, and those alike up to the next event counted)")
       (:word "--ldn-addr" *opt-ldn-addr* "WHERE" "the address of local play (ldn) on --net lan and host: iface, the host's interface's (127.0.0.N when it has none); loop, 127.0.0.N, the first N that no other console on this host has, for several consoles on one host (default iface)" ("iface" "loop")))))

;; ldn's address and system language to the services (src/os/horizon/service/ldn.lisp, set.lisp), in a build with them:
;; their variables are found when this expands, not named where a build without them reads them
(defmacro nx-apply-ldn ()
  (when (build-has :services)
    `(progn (setq ,(find-symbol "*LDN-ADDR-LOOP*" "OS.HORIZON.SERVICE") (if (= *opt-ldn-addr* 1) 1 0))
            (setq ,(find-symbol "*SET-LANGUAGE*" "OS.HORIZON.SERVICE") (lang-id)))))

;; the GPU's work on a host thread, unless the run is --deterministic or the work is done at once (--gpu-delay 0). The guest's
;; CPUs take turns on this one, so their barriers stay as they are
(defmacro nx-start-gpu ()
  (when (and (build-has :boot-direct) (build-has :threads-host))
    (flet ((of (name package) (or (find-symbol name package) (error "no ~A in ~A" name package))))
      `(progn (,(of "SCHED-CONC-SET-DETERMINISTIC" "SCHED") (if (or (= *opt-deterministic* 1) (= *opt-gpu-delay* 0)) 1 0))
              (,(of "SCHED-HOST-SET" "SCHED") (if (or (= *opt-deterministic* 1) (= *opt-gpu-delay* 0)) 0 1))
              (setq core::*guests-at-once* 0)
              (,(of "NX-GPU-THREAD-START" "SYS.NX.GPUCHAN"))))))

(defmacro nx-apply-a57-rate ()
  (when (build-has :boot-direct)
    `(setq ,(find-symbol "*CCPLEX-RATE*" "SYS.NX.CCPLEX") (wrap 32 *opt-a57-rate*)
           ,(find-symbol "*CCPLEX-QUANTUM*" "SYS.NX.CCPLEX") (wrap 32 *opt-a57-turn*)
           ,(find-symbol "*CCPLEX-SPAN*" "SYS.NX.CCPLEX") (wrap 32 *opt-a57-span*)
           ,(find-symbol "*GPUCHAN-DELAY*" "SYS.NX.GPUCHAN") *opt-gpu-delay*
           ,@(let ((on (and (find-package :rec) (find-symbol "*REC-KEPT-ON*" :rec)))) (when (and on (boundp on)) `(,on (wrap 8 *opt-kept*)))))))

(defmacro nx-apply-idle-skip ()
  (cond
    ((build-has :boot-direct)
     `(setq ,(find-symbol "*CCPLEX-IDLE-SKIP*" "SYS.NX.CCPLEX") (if (= *opt-no-idle-skip* 1) 0 1)))
    ((build-has :services)
     `(setq ,(find-symbol "*IDLE-SKIP*" "OS.HORIZON.KERNEL") (if (= *opt-no-idle-skip* 1) 0 1)))
    (t nil)))

(defmacro nx-say-idle-skip ()
  (cond
    ((build-has :boot-direct)
     (let ((skips (find-symbol "*CCPLEX-WAIT-SKIPS*" "SYS.NX.CCPLEX"))
           (insns (find-symbol "*CCPLEX-WAIT-INSNS*" "SYS.NX.CCPLEX")))
       `(when (> ,insns 0)
          (say 1 "run: loops that only wait, " (udec ,skips) " times, " (udec ,insns)
               " instructions counted without running (--no-idle-skip: run); turns run " (udec *wait-turns-run*)
               ", of them for nothing " (udec *wait-misses*)))))
    ((build-has :services)
     (let ((skips (find-symbol "*IDLE-SKIPS*" "OS.HORIZON.KERNEL"))
           (insns (find-symbol "*IDLE-INSNS*" "OS.HORIZON.KERNEL")))
       `(when (> ,insns 0)
          (say 1 "run: loops that only wait, " (udec ,skips) " times, " (udec ,insns)
               " instructions counted without running (--no-idle-skip: run); turns run " (udec *wait-turns-run*)
               ", of them for nothing " (udec *wait-misses*)))))
    (t nil)))

;; the save state: with the kernel, the thread machinery's too (sched's define-machine-state); sched is loaded
;; with the kernel only, so its macro is found when this expands, not named where a build without it reads it
(defmacro nx-define-state ()
  ;; a dump's keys (src/os/horizon/loader/nca.lisp, keys.lisp) are left out: a state is a file
  (if (build-has :services)
      `(,(find-symbol "DEFINE-MACHINE-STATE" "SCHED") :packages (:os.horizon :sys.nx))
      `(define-state
           :packages (:os.horizon :sys.nx ,@(when (build-has :devices) '(:sys.nx.soc :sys.nx.gpuchan :sys.nx.ccplex :sys.nx.bpmp
                                                                         :sys.nx.adsp :dev.soc.tegra :dev.bus.i2c)))
           ;; the board's: what the cores' model and the media keep outside their machine. The wait loops' proofs
           ;; (src/core/waitturn.lisp) only save the host time and start again
           :variables (*state-version*
                       ,@(when (build-has :devices)
                           `(,@(symbol-value (or (find-symbol "*GPUCHAN-NVGPU-STATE*" "SYS.NX.GPUCHAN")
                                                 (error "no *GPUCHAN-NVGPU-STATE* in SYS.NX.GPUCHAN")))
                             isa.a64::*a64-timer-gen* ,(or (find-symbol "*BLK-DISKS*" "DEV.STORAGE.BLK")
                                                           (error "no *BLK-DISKS* in DEV.STORAGE.BLK"))))))))

(nx-define-state)

;; an lle build's hooks: the board's (src/sys/nx/soc/state.lisp). Raise the version when a state gains or loses a part
;; of the machine
(defconstant +nx-state-version+ 9)  ; 9: the GPU's batches under way (sys/nx/gpuchan)
(defmacro nx-define-state-hooks ()
  (when (build-has :devices)
    (let* ((of (lambda (n) (or (find-symbol n "SYS.NX.SOC") (error "no ~A in SYS.NX.SOC" n))))
           (adsp-pkg (find-package "SYS.NX.ADSP"))
           (adsp-drop (and adsp-pkg (find-symbol "ADSP-WAIT-DROP" adsp-pkg))))
      `(progn
         (defun machine-before-save ()
           (,(find-symbol "MX-ASYNC-CWB-DRAIN-ALL" "DEV.GPU.NVGPU"))
           (,(funcall of "SOC-STATE-NOTE"))
           (setq *state-version* +nx-state-version+)
           nil)
         (defun machine-before-load ()
           (,(funcall of "SOC-STATE-FORGET"))
           ,@(when adsp-drop `((,adsp-drop)))
           (setq *state-version* 0)
           nil)
         (defun machine-state-check (r)
           (declare (type (signed-byte 32) r))
           (,(funcall of "SOC-STATE-CHECK") (state-version-check r +nx-state-version+)))))))
(nx-define-state-hooks)
(defmacro nx-state-resume ()
  "the run goes on after a save, which took the user's keys out of the machine"
  (when (build-has :devices) `(,(find-symbol "SOC-STATE-RESUME" "SYS.NX.SOC"))))
(defmacro nx-state-loaded ()
  "a state was loaded: resync kernel/sched C globals, drop user keys, and re-read GPU page tables"
  `(progn
     ,@(when (build-has :services)
         `((,(find-symbol "SCHED-STATE-LOADED" "SCHED"))
           (,(find-symbol "VM-STATE-LOADED" "OS.HORIZON.KERNEL"))))
     ,@(when (build-has :devices)
         `((nx-state-resume) (,(find-symbol "SOC-GPU-LOADED" "SYS.NX.SOC"))))))

;; the main thread's stack: below the code region
(defconstant +stack-top+ +code-base+)

;; the hooks judged by the program's own code (src/os/horizon/nn/verify.lisp), in a build with hooks: its variable
;; and its last lines are found when these expand, not named where a build without them reads them
(defmacro nx-apply-hook-verify ()
  (if (build-has :hle)
      `(setq ,(find-symbol "*HOOK-VERIFY*" "OS.HORIZON.NN") (if (= *opt-hook-verify* 1) 1 0))
      '(when (= *opt-hook-verify* 1) (say 0 "nx: --hook-verify: this build has no hooks to judge (they are the hle mode's)"))))
(defmacro nx-say-hook-verify ()
  (when (build-has :hle) `(,(find-symbol "HOOK-VERIFY-SAY" "OS.HORIZON.NN"))))

;; live GPU writeback page-trap gating (src/sys/nx/gpuwb.lisp), in builds with Vulkan or DX12 presenter.
;; Default ON only in safe configs (deterministic mode, or HLE with dedicated :gpu-thread and >1 host unit);
;; stays OFF in LLE (:boot-direct), MLE (:gpu-thread off + :threads-host on), and 1-core HLE unless --gpuwb is given.
(defmacro nx-apply-gpuwb ()
  (build-case
   ;; the console's own kernel: one thread at a time is at the presenter (sys/nx/gpuchan), and whoever touches a page is a
   ;; load or a store of this process, so the traps hold for every master of the bus
   (:boot-direct
    (let ((syms (and (find-package "DEV.GPU.NVGPU")
                     (remove nil (list (find-symbol "*MX-GPUOWN-TRAP-ENABLED*" "DEV.GPU.NVGPU") (find-symbol "*MX-GPUOWN-CWB-ENABLED*" "DEV.GPU.NVGPU"))))))
      `(progn ,@(loop for s in syms collect `(setq ,s (if (= *opt-no-gpuwb* 1) 0 1))))))
   (t
    (let ((sym (and (find-package "DEV.GPU.NVGPU")
                    (find-symbol "*MX-GPUOWN-TRAP-ENABLED*" "DEV.GPU.NVGPU")))
          (cwb-sym (and (find-package "DEV.GPU.NVGPU")
                        (find-symbol "*MX-GPUOWN-CWB-ENABLED*" "DEV.GPU.NVGPU")))
          (cu-sym (and (find-package "SCHED")
                       (find-symbol "SCHED-CONC-UNITS-DEFAULT-P" "SCHED"))))
      (if sym
          `(let ((on (cond
                       ((= *opt-no-gpuwb* 1) 0)
                       ((= *opt-gpuwb* 1) 1)
                       ((machine-deterministic-p) 1)
                       ,(if (and (build-has :gpu-thread) cu-sym)
                            `(t (if (/= (,cu-sym) 0) 1 0))
                            '(t 0)))))
             (declare (type (unsigned-byte 8) on))
             (setq ,sym on)
             ,@(when cwb-sym `((setq ,cwb-sym on))))
          '(when (= *opt-gpuwb* 1)
             (say 0 "nx: --gpuwb: this build has no GPU writeback trap layer (requires Vulkan or DX12 presenter)")))))))

(defmacro nx-apply-uma ()
  (let ((sym (and (find-package "DEV.GPU.NVGPU")
                  (find-symbol "*MX-UMA-SERIAL*" "DEV.GPU.NVGPU"))))
    (when sym `(setq ,sym (if (machine-deterministic-p) 1 0)))))

(defmacro nx-apply-bpmp-show ()
  "skip DC frame composition in headless lle runs that neither dump frames nor take a shot"
  (when (build-has :boot-direct)
    (let ((sym (and (find-package "SYS.NX.BPMP")
                    (find-symbol "*BPMP-SHOW-ENABLED*" "SYS.NX.BPMP"))))
      (when sym
        `(setq ,sym (if (or (= *opt-no-gpu* 1)
                            (and (= *opt-headless* 1) (= *opt-shot* 0) (= *opt-control* 0)
                                 (= (host-setting-given "PRESENT_DUMP") 0)))
                        0 1))))))

(defmacro nx-apply-rails ()
  "what this run wants on the rails (soc/rail.lisp)"
  (when (build-has :devices)
    `(setq ,(or (find-symbol "*RAIL-WANT*" "SYS.NX.SOC") (error "no *RAIL-WANT* in SYS.NX.SOC")) (if (= *opt-rails* 0) 1 0))))

(defmacro nx-rec-active-p ()
  "T at run time when the A64 recompiler is linked in and enabled (not --interp)."
  (let* ((p (find-package :rec))
         (en (and p (find-symbol "*REC-ENABLED*" p))))
    (if en `(/= ,en 0) nil)))

(defmacro nx-apply-a32-main ()
  "a 32-bit program's recompiler is the kit's main one (rec-kit:*main*, src/rec/second.lisp) once its header is read"
  (let ((main (and (find-package :rec-kit) (find-symbol "*MAIN*" :rec-kit))))
    (when (and main (boundp main))
      `(when (and (= *npdm-is64* 0) (nx-rec-active-p))
         (setq ,main 1)
         (say 0 "nx: a 32-bit program: A32's recompiler is the main one")))))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (build-case (:boot-direct nil)
    (t (setq *horizon-trace* (if (>= *opt-log* 4) 1 0)
             *program-rtti-enabled* (if (nx-rec-active-p) 1 0))))
  (nx-apply-ldn)
  (nx-apply-a57-rate)
  (nx-apply-idle-skip)
  (nx-start-gpu)
  (nx-apply-bpmp-show)
  (nx-apply-rails)
  (setq *a64-watch-va* *opt-watch* *a64-watch-pa* *opt-watch-pa*)
  ;; the kernel's threads on host threads, unless the run is to be the same every time (--deterministic)
  ;; or a hook is judged by the program's own code (--hook-verify)
  (build-case (:services (horizon-threads (if (machine-deterministic-p) 1 0))) (t nil))
  (nx-apply-hook-verify)
  (nx-apply-uma)
  (nx-apply-gpuwb))

(defun machine-deterministic-p ()
  "the kernel's threads on the deterministic scheduler: --deterministic, --hook-verify, or a build without host
   threads"
  (build-case (:services (or (= *opt-deterministic* 1) (= *opt-hook-verify* 1) (not (build-has :threads-host))))
              (t t)))

(defmacro nx-define-clock-host ()
  (if (build-has :services)
      `(defun machine-clock-host-p ()
         "T when the kernel runs guest threads on host threads, paced by the host clock"
         (,(or (find-symbol "SCHED-HOST-MODE-P" "SCHED")
               (error "missing sched symbol SCHED-HOST-MODE-P"))))
      '(defun machine-clock-host-p () nil)))

(nx-define-clock-host)

(defun machine-size ()
  ;; boot-direct: the panel as the console shows it, 1280 x 720, at half its size
  (build-case (:boot-direct (+ 640 (* 65536 360))) (t (+ 1280 (* 65536 720)))))

(defun machine-open ()
  (let* ((s (machine-size)) (w (ldb (byte 16 0) s)) (h (ldb (byte 16 16) s)))
    (declare (type u32 s w h))
    (present:present-video-mode w h 16 9))
  0)

;; Switch never calls host-vkp-upload-to-guest (it uses present-readback-get via dedicated writeback buffers):
;; the upload buffer may be device memory (ReBAR / UMA).
(defun machine-upload-write-only-p () t)

(defun machine-image-optional-p ()
  (build-case (:boot-direct (/= *opt-bootrom* arg-none)) (t nil)))

(defun machine-title-id ()
  (build-case (:boot-direct nil) (t (title-hex *npdm-title* 16))))

;; the frames shown: with the kernel, vi's count (src/os/horizon/service/vi.lisp, *VI-SHOWN*): each frame of the
;; shown layer once its fences are reached, from the binder's QUEUE_BUFFER or NVN's QueuePresentTexture, as
;; ScarletNX's g_frames counts frame_shown ([SCARLETNX], present.c); boot-direct: the display's frames. vi is
;; loaded with the kernel only, so its variable is found when this expands, not named where a build without it
;; reads it
(defmacro nx-frames ()
  (if (build-has :services) (find-symbol "*VI-SHOWN*" "OS.HORIZON.SERVICE") '*nx-frames*))
(define-machine-counters :frames (nx-frames) :insns *nx-insns* :clock (build-case (:services (horizon-clock)) (t 0))
                         :loaded ((nx-state-loaded) (apply-options) (rec-reset-if-any)))

(defmacro nx-pretrans-budget ()
  "Derived whole-CFG pre-translation block budget from the recompiler's table and region headroom."
  (let* ((p (find-package :rec))
         (fn (and p (find-symbol "REC-PRETRANS-BUDGET" p))))
    (if fn `(,fn) 0)))

(defmacro nx-pretranslate-module (m tlo thi entry budget)
  "Deterministically discover & pre-translate module M at [TLO, THI) when a JIT recompiler is linked."
  (let* ((p (find-package :rec))
         (fn-b (and p (find-symbol "REC-A64-DISC-BEGIN" p)))
         (fn-s (and p (find-symbol "REC-A64-DISC-SEED" p)))
         (fn-r (and p (find-symbol "REC-A64-DISC-RTTI-SEED" p)))
         (fn-ro (and p (find-symbol "REC-A64-DISC-ADD-RODATA" p)))
         (fn-c (and p (find-symbol "REC-A64-DISC-SET-CONTENT-ID" p)))
         (fn-p (and p (find-symbol "REC-A64-DISC-PRETRANSLATE" p)))
         (en   (and p (find-symbol "*REC-ENABLED*" p))))
    (if (and fn-b fn-s fn-r fn-p en)
        `(if (= ,en 0)
             0
             (progn
               (,fn-b)
               ,@(when fn-ro
                   `((let ((rsize (aref *mod-ro-size* ,m)))
                       (declare (type u64 rsize))
                       (when (> rsize 0)
                         (let* ((rlo (wrap 64 (+ (aref *mod-base* ,m) (aref *mod-ro* ,m))))
                                (rhi (wrap 64 (+ rlo rsize))))
                           (declare (type u64 rlo rhi))
                           (when (< rlo rhi)
                             (,fn-ro rlo rhi)))))))
               (,fn-s ,tlo ,tlo ,thi)
               (when (and (>= ,entry ,tlo) (< ,entry ,thi) (/= ,entry ,tlo))
                 (,fn-s ,entry ,tlo ,thi))
               (dotimes (k nx-rtti-nmethods)
                 (let ((a (nx-rtti-method k)))
                   (declare (type u64 a))
                   (when (and (>= a ,tlo) (< a ,thi))
                     (,fn-r a ,tlo ,thi))))
               ,@(when fn-c
                   `((when (= (aref *mod-text-hashed* ,m) 1)
                       (,fn-c (aref *mod-text-hash-0* ,m) (aref *mod-text-hash-1* ,m)
                              (aref *mod-text-hash-2* ,m) (aref *mod-text-hash-3* ,m)))))
               (,fn-p ,tlo ,thi ,budget)))
        0)))

(defmacro nx-pretranslate-omitted ()
  "Number of blocks omitted from persistent AOT cache due to multi-part capacity, or 0 if no rec linked."
  (let* ((p (find-package :rec))
         (om (and p (find-symbol "*REC-AOT-CACHE-OMITTED*" p))))
    (if om om 0)))

(build-case
  (:boot-direct nil)
  (t
   (defun nx-pretranslate-modules ()
     "Deterministically discover and pre-translate A64 entrypoints (seeds, static CFG, RTTI vtables,
      and DEFABI prologues) across loaded 64-bit modules in fixed order under a bounded budget."
     (let ((rem (nx-pretrans-budget))
           (total 0))
       (declare (type u32 rem total))
       (dotimes (m *mod-count*)
         (when (= rem 0) (return))
         (let* ((base (aref *mod-base* m))
                (tsize (aref *mod-text-size* m)))
           (declare (type u64 base tsize))
           (when (and (/= (aref *mod-size* m) 0) (> tsize 0))
             (let* ((tlo (wrap 64 (+ base (aref *mod-text* m))))
                    (thi (wrap 64 (+ tlo tsize))))
               (declare (type u64 tlo thi))
               (when (< tlo thi)
                 (let ((done (nx-pretranslate-module m tlo thi *program-entry* rem)))
                   (declare (type u32 done))
                   (setq total (+ total done)
                         rem (if (>= done rem) 0 (- rem done)))))))))
       (when (> total 0)
         (say 2 "nx: pre-translated " (udec total) " blocks across " (udec *mod-count*) " modules"))
       (let ((om (nx-pretranslate-omitted)))
         (declare (type u64 om))
         (when (> om 0)
           (say 2 "nx: aot-cache omitted " (udec om) " blocks (cache cap reached)")))
       total))))

(defun machine-boot-direct ()
  "the payload into IRAM, the T210 at reset (soc/boot.lisp): the wide space holds IRAM and DRAM at their
   physical addresses"
  (host-wmem-reserve +aspace-bits+)
  (stage-reset)
  (let* ((p (stage-alloc 4096)) (n (if (= *opt-image* arg-none) 0 (host-arg *opt-image* p 4096)))
         (sd (stage-alloc 4096)) (sdn (if (= *opt-sd* arg-none) 0 (host-arg *opt-sd* sd 4096)))
         (ks (stage-alloc 4096)) (ksn (if (= *opt-keys* arg-none) 0 (host-arg *opt-keys* ks 4096)))
         (em (stage-alloc 4096)) (emn (if (= *opt-emmc* arg-none) 0 (host-arg *opt-emmc* em 4096)))
         (rom (stage-alloc 4096)) (romn (if (= *opt-bootrom* arg-none) 0 (host-arg *opt-bootrom* rom 4096)))
         (fs (stage-alloc 4096)) (fsn (if (= *opt-fuse* arg-none) 0 (host-arg *opt-fuse* fs 4096))))
    (declare (type (signed-byte 32) n sdn ksn emn romn fsn))
    (cond ((/= *opt-bootrom* arg-none)
           (cond ((<= romn 0) fmt-e-io)
                 ((/= (nx-boot-irom rom romn sd (max sdn 0) ks (max ksn 0) em (max emn 0) fs (max fsn 0)
                                    *opt-sd-keep* *opt-emmc-keep*) 0) fmt-e-io)
                 (t (nx-cpu-direct-reset) fmt-ok)))
          ((<= n 0) fmt-e-io)
          ((/= (nx-boot-direct p n sd (max sdn 0) ks (max ksn 0) em (max emn 0) fs (max fsn 0)
                                 *opt-sd-keep* *opt-emmc-keep*) 0) fmt-e-io)
          (t (nx-cpu-direct-reset) fmt-ok))))

(defun machine-boot ()
  (apply-options)
  (build-case
    (:boot-direct (machine-boot-direct))
    (t (machine-boot-program))))

(build-case
  (:boot-direct nil)
  (t
   (defun nx-apply-mod-options ()
     "register all --mod and --mods-dir command-line arguments in order (later wins)"
     (program-set-mod 0 0)
     (when (or (/= *opt-mod* arg-none) (/= *opt-mods-dir* arg-none))
       (let* ((top *stage-top*) (buf (stage-alloc 4096)) (i 0))
         (declare (type u32 top buf i))
         (when (/= buf 0)
           (loop
             (when (= (host-arg-byte i 0) -2) (return))
             (cond ((and (arg-is i "--mod") (/= (host-arg-byte (1+ i) 0) -2))
                    (let ((n (host-arg (1+ i) buf 4096)))
                      (declare (type (signed-byte 32) n))
                      (when (> n 0) (program-add-mod buf (wrap 32 n))))
                    (setq i (+ i 2)))
                   ((and (arg-is i "--mods-dir") (/= (host-arg-byte (1+ i) 0) -2))
                    (let ((n (host-arg (1+ i) buf 4096)))
                      (declare (type (signed-byte 32) n))
                      (when (> n 0) (program-add-mods-dir buf (wrap 32 n))))
                    (setq i (+ i 2)))
                   (t (setq i (1+ i))))))
         (setq *stage-top* top)))
     nil)

   (defun machine-boot-program ()
     (host-wmem-reserve +aspace-bits+)
     (aspace-say)
     (stage-reset)
     (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4096)))
       (if (<= n 0)
           fmt-e-io
           (let* ((u (stage-path-arg *opt-update*)) (un *path-arg-len*)
                  (fw (stage-path-arg *opt-firmware*)) (fwn *path-arg-len*)
                  (k (stage-path-arg *opt-keys*)) (kn *path-arg-len*)
                  (tk (stage-path-arg *opt-title-keys*)) (tn *path-arg-len*))
             (declare (type u32 u un fw fwn k kn tk tn))
             (dump-options u un k kn tk tn)
             (fw-set-dir fw fwn)
             (nx-apply-mod-options)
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
                   (:services (nx-apply-a32-main)
                              (let ((d (program-game-dir p n)))
                                (when (/= (horizon-boot *program-entry* d *game-dir-len* +stack-top+) 0)
                                  (setq r fmt-e-unsupported))))
                   (t (let ((cpu *nx-cpu*))
                        (setf (a64-pc cpu) *program-entry*
                              (aref (a64-x cpu) 31) +stack-top+))))
                 (when (and (= r fmt-ok) (= *npdm-is64* 1) (nx-rec-active-p))
                   (nx-pretranslate-modules)))
               r)))))))

(defun machine-run (until)
  "with the kernel: its threads up to virtual time UNTIL or a million
   instructions; boot-direct: the BPMP for a frame of the display; else: the
   main thread until an exception, where the run ends"
  (declare (type u64 until) (ignorable until))
  (build-case
    (:services (let ((r (horizon-run until (if (= *opt-insns* 0) 0 1000000))))
                 (setq *nx-insns* (+ *nx-insns* *horizon-ran*))
                 (case r (0 +run-go+) (1 +run-exit+) (t +run-fault+))))
    (:boot-direct
     (nx-state-resume)
     (let ((r (nx-run-direct *opt-insns*)))
       (setq *nx-insns* (nx-direct-insns) *nx-frames* (+ *nx-frames* 1))
       (case r (0 +run-go+) (1 +run-exit+) (t +run-fault+))))
    (t (machine-run-interp))))

(build-case
  (:boot-direct nil)
  (t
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
                +run-fault+))))))

(defun machine-state-lacks-p (what save)
  "a build with the kernel saves and loads no state: it would hold OS.HORIZON's and SYS.NX's part of the machine alone"
  (declare (type string what) (type u8 save) (ignorable what save))
  (build-case
    (:services (host-write-string what)
               (say 0 ": a state does not hold the kernel's, the services', IPC's and the file system's part of the machine yet")
               t)
    (t nil)))

(defun machine-peek (address)
  "the word at ADDRESS (--peek ADDR): the program's memory, for a disassembler"
  (declare (type u32 address))
  (wmem-read 32 (ldb (byte +aspace-bits+ 0) (wrap 64 address))))

(defun machine-status ()
  (say 0 "ok frame " (udec (nx-frames)) " insns " (udec *nx-insns*)))

(defmacro nx-define-stall ()
  (flet ((ksym (s) (or (find-symbol s "OS.HORIZON.KERNEL") (error "missing os.horizon.kernel symbol ~A" s)))
         (ssym (s) (or (find-symbol s "SCHED") (error "missing sched symbol ~A" s))))
    (cond
      ((build-has :services)
       `(progn
          (defun nx-stall-write-state (st)
            (declare (type (unsigned-byte 8) st))
            (host-write-string
              (cond ((= st ,(ssym "THREAD-CREATED")) "created")
                    ((= st ,(ssym "THREAD-READY")) "ready")
                    ((= st ,(ssym "THREAD-WAITING")) "waiting")
                    ((= st ,(ssym "THREAD-ZOMBIE")) "zombie")
                    (t "?"))))

          (defun nx-stall-body ()
            (say 0 "nx: clock " (udec (,(ssym "CLOCK-NOW"))) " us, stop " (dec ,(ssym "*SCHED-STOP*"))
                 ", current slot " (udec ,(ssym "*THR-CURRENT*")))
            (dotimes (i ,(ssym "THREAD-MAX"))
              (let ((st (aref ,(ssym "*THR-STATE*") i)))
                (declare (type (unsigned-byte 8) st))
                (unless (= st ,(ssym "THREAD-FREE"))
                  (let ((w (aref ,(ssym "*THR-WAIT*") i))
                        (d (aref ,(ssym "*THR-DEADLINE*") i)))
                    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) d))
                    (host-write-string "nx:   thread ")
                    (host-write-udec (aref ,(ksym "*K-ID*") i))
                    (host-write-string " (slot ") (host-write-udec i)
                    (host-write-string ", handle ") (host-write-hex (aref ,(ksym "*K-HANDLE*") i) 8)
                    (host-write-string ") ")
                    (nx-stall-write-state st)
                    (when (and (= st ,(ssym "THREAD-WAITING")) (/= w ,(ssym "WAIT-NONE")))
                      (host-write-string " on ")
                      (,(ksym "HORIZON-WRITE-WAIT") w)
                      (cond ((or (= w ,(ksym "WAIT-SYNC")) (= w ,(ksym "WAIT-REPLY")))
                             (host-write-string " ") (host-write-udec (aref ,(ssym "*THR-WARG1*") i))
                             (host-write-string " handles at ") (host-write-hex (aref ,(ssym "*THR-WARG0*") i) 10))
                            ((= w ,(ksym "WAIT-REQUEST"))
                             (host-write-string " ") (host-write-hex (aref ,(ssym "*THR-WOBJ*") i) 16))
                            ((= w ,(ksym "WAIT-SETTLE"))
                             (host-write-string " ") (host-write-udec (aref ,(ssym "*THR-WOBJ*") i)))
                            ((and (/= w ,(ksym "WAIT-SLEEP")) (/= w ,(ksym "WAIT-PAUSE")))
                             (host-write-string " ") (host-write-hex (aref ,(ssym "*THR-WOBJ*") i) 10)))
                      (if (= d ,(ssym "NO-DEADLINE"))
                          (host-write-string ", no deadline")
                          (progn (host-write-string ", until ") (host-write-udec d) (host-write-string " us"))))
                    (when (,(ssym "SCHED-HOST-MODE-P"))
                      (host-write-string (if (= (aref ,(ssym "*THR-HOST*") i) 1) ", on a host thread" ", no host thread")))
                    (let ((pc (,(ksym "K-PC") i))
                          (lr (,(ksym "K-LR") i))
                          (sp (,(ksym "K-SP") i)))
                      (declare (type u64 pc lr sp))
                      (host-write-string ", prio ") (host-write-dec (aref ,(ssym "*THR-PRIO*") i))
                      (host-write-string ", core ") (host-write-dec (aref ,(ssym "*THR-CORE*") i))
                      (host-write-string ", pc ") (host-write-hex pc 10) (say-module-at pc)
                      (host-write-string ", lr ") (host-write-hex lr 10) (say-module-at lr)
                      (say 0 ", sp " (hex sp 10)))))))
            nil)

          (defun machine-stall-dump ()
            (if (,(ssym "SCHED-HOST-MODE-P"))
                (progn
                  (say 0 "  (host threads: said in the run's next turn, with the units at work)")
                  (setq ,(ssym "*SCHED-DUMP*") 1)
                  nil)
                (progn (nx-stall-body) t)))

          (defun ,(ssym "OS-STALL-DUMP") ()
            (nx-stall-body)
            (say 0 "run: watchdog: the run goes on")
            nil)

          (defun nx-stall-pending ()
            (unless (= ,(ssym "*SCHED-DUMP*") 0)
              (setq ,(ssym "*SCHED-DUMP*") 0)
              (say 0 "run: watchdog: the run ended before its next turn; its threads as it ended:")
              (if (,(ssym "SCHED-HOST-MODE-P"))
                  (progn
                    (,(ssym "HOST-SCHED-LOCK"))
                    (nx-stall-body)
                    (,(ssym "HOST-SCHED-UNLOCK")))
                  (nx-stall-body)))
            nil)))
      ((not (build-has :boot-direct))
       `(progn
          (defun machine-stall-dump ()
            (let* ((cpu *nx-cpu*)
                   (pc (a64-pc cpu))
                   (lr (aref (a64-x cpu) 30))
                   (sp (aref (a64-x cpu) 31)))
              (declare (type u64 pc lr sp))
              (host-write-string "nx: main thread, pc ") (host-write-hex pc 10) (say-module-at pc)
              (host-write-string ", lr ") (host-write-hex lr 10) (say-module-at lr)
              (say 0 ", sp " (hex sp 10))
              t))
          (defun nx-stall-pending () nil)))
      (t `(defun nx-stall-pending () nil)))))

(nx-define-stall)

(defmacro nx-define-gpu-summary ()
  (let* ((pkg (find-package :dev.gpu.nvgpu))
         (drawn (and pkg (find-symbol "*MX-VK-DRAWN*" pkg)))
         (unsh (and pkg (find-symbol "*MX-VK-UNSHADED*" pkg)))
         (why (and pkg (find-symbol "*MX-VK-WHY*" pkg)))
         (pb-say (and pkg (find-symbol "MX-PB-SUMMARY" pkg)))
         (ref-say (and pkg (find-symbol "MX-VK-REF-SAY-SUMMARY" pkg))))
    (if (and drawn unsh why)
        `(defun nx-gpu-summary ()
           (when (>= *fmt-verbose* 2)
             (host-write-string "nx: gpu drawn ") (host-write-udec ,drawn)
             (host-write-string ", unshaded ") (host-write-udec ,unsh)
             (host-write-string " (why:")
             (dotimes (i 10)
               (let ((c (aref ,why i)))
                 (declare (type u64 c))
                 (when (/= c 0)
                   (host-write-string " ") (host-write-udec i)
                   (host-write-string "=") (host-write-udec c))))
             (host-write-string ")") (host-newline))
           ,@(when pb-say `((,pb-say)))
           ,@(when ref-say `((,ref-say)))
           nil)
        '(defun nx-gpu-summary () nil))))

(nx-define-gpu-summary)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (nx-stall-pending)
  (build-case (:boot-direct (nx-direct-summary))
              (t (nvn-lookups-say)))                    ; at --log 4, when no frame was shown
  (build-case (:services (horizon-summary)))
  (nx-say-hook-verify)
  (nx-gpu-summary)
  (say 0 "run: instructions " (udec *nx-insns*) ", frames " (udec (nx-frames)))
  (nx-say-idle-skip)
  (rec-say-summary))

(define-machine-entry)
