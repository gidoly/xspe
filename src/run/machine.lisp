;;;; machine.lisp - one machine interface: the shared command line, run loop, control mode, save states and summary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An emulator binary is this file's entry around one machine. The
;;;; machine's main.lisp (its XSPE_MACHINE_MAIN) declares its own options
;;;; with DEFINE-MACHINE-OPTIONS (the shared ones below come first) and
;;;; defines again the hooks this file calls; nothing here knows which
;;;; machine it runs:
;;;;
;;;;   (machine-boot)            boot *OPT-IMAGE* -> 0, or an error (said)
;;;;   (machine-open)            after the presenter opened (its GPU's share) -> 0
;;;;   (machine-frames)          frames shown so far (flips, vblanks)
;;;;   (machine-clock)           the virtual clock, microseconds
;;;;   (machine-insns)           guest instructions run
;;;;   (machine-run until)       run on, at most to the next frame, the
;;;;                             instruction limit and virtual time UNTIL ->
;;;;                             +RUN-GO+, +RUN-EXIT+ (the program ended) or
;;;;                             +RUN-FAULT+ (said why)
;;;;   (machine-status)          the control mode's "ok frame ..." line
;;;;   (machine-trace frames)    the control mode's trace N -> 0, or -1 when the machine has none
;;;;   (machine-before-load)     a state is about to load
;;;;   (machine-before-save)     a state is about to be saved: what the machine keeps elsewhere (a GPU) into its globals
;;;;   (machine-state-check r)   host-state-load gave R -> R, or -4 when the machine refuses the globals the
;;;;                             file put in place (they replaced the running machine's), after saying why
;;;;   (machine-loaded)          a state was loaded: settings again, host caches reset
;;;;   (machine-summary real-us) the "run:" lines
;;;;   (machine-peek address)    a guest word, for --peek
;;;;   (machine-stall-dump)      the watchdog fired: every guest thread's
;;;;                             state, for a run that goes on with no new
;;;;                             frame -> T when said now, NIL when the
;;;;                             machine says it in its run's next turn
;;;;                             (where its threads are at work), with the
;;;;                             watchdog's last line
;;;;   (machine-needed-check)    defined by DEFINE-MACHINE-OPTIONS: 0, or -1
;;;;                             after saying which option this build's
;;;;                             mode needs (:needs) is not given
;;;;   (machine-options-check)   the options parsed: 0, or -1 after saying
;;;;                             (OPTION-ERROR) which the machine refuses
;;;;                             together or without another
;;;;   (machine-title-id)        the game's ID (a disc's serial, a title ID) to the
;;;;                             window's title being written -> T, or NIL
;;;;                             when the machine knows none
;;;;   (machine-image-optional-p) T when the machine runs with no IMAGE (the
;;;;                             q35's firmware): no IMAGE is then not refused
;;;;   (machine-upload-write-only-p) T when the machine's presenter never reads
;;;;                             the upload buffer back (host-vkp-upload-to-guest):
;;;;                             it may then be device memory the host writes
;;;;                             (present-open's mode 16)
;;;;   (machine-deterministic-p) T when this run's guest threads are on the
;;;;                             deterministic scheduler (or the machine has
;;;;                             none on host threads): states are saved and
;;;;                             loaded only then (state-refused-p)
;;;;
;;;; Time: paced (the default) the virtual clock never runs ahead of real
;;;; time (pace.lisp); --deterministic runs on the virtual clock alone, the
;;;; same run every time. Pads: a pad script applies its lines due at each
;;;; frame (host-pad-script-step); the control mode reads commands between
;;;; runs (host-control-read). Save states: the machine's DEFINE-STATE
;;;; globals with guest memory (host-state-save, -load; docs/run.md).
;;;; Frames: the presenter shows them (src/present), --dump-frames writes
;;;; them, the machine hashes its own (its options).

(in-package :run)

(defconstant +run-go+ 0)
(defconstant +run-exit+ 1)
(defconstant +run-fault+ 2)
(defconstant +run-stopped+ 3)   ; a signal asked the binary to stop (host-stop-requested)

;;; ---- the shared options ----------------------------------------------------------------------

(declaim (type u32 *opt-image*)
         (type u64 *opt-headless* *opt-no-gpu* *opt-frames* *opt-insns* *opt-deterministic* *opt-unpaced* *opt-log*
               *opt-control* *opt-peek* *opt-width* *opt-height* *opt-help* *opt-shot* *opt-watchdog*
               *opt-video-out* *opt-fullscreen* *opt-video-aspect* *opt-net* *opt-touch-overlay* *opt-astc-bc7*))
(defparameter *opt-image* arg-none)
(defparameter *opt-headless* 0)
(defparameter *opt-no-gpu* 0)
(defparameter *opt-frames* 0)          ; 0: no limit
(defparameter *opt-insns* 0)           ; 0: no limit
(defparameter *opt-deterministic* 0)
(defparameter *opt-unpaced* 0)
(defparameter *opt-log* 1)
(defparameter *opt-control* 0)
(defparameter *opt-peek* 0)            ; 0: none
(defparameter *opt-width* 0)           ; 0: the machine's (machine-size)
(defparameter *opt-height* 0)
(defparameter *opt-help* 0)
(defparameter *opt-watchdog* 60)       ; seconds of running with no new frame; 0: no watchdog
(defparameter *opt-shot* 0)
(defparameter *opt-video-out* 0)       ; the index of --video-out's word: 0 auto
(defparameter *opt-net* 0)             ; the index of --net's word: 0 loop, 1 off, 2 lan, 3 host
(defparameter *opt-fullscreen* 0)
(defparameter *opt-touch-overlay* 0)
(defparameter *opt-astc-bc7* 0)
(defparameter *opt-video-aspect* 0)    ; the index of --video-aspect's word, in the machine's words (its first: the default)
(declaim (type u64 *opt-interp* *opt-kept*))
(defparameter *opt-kept* 1)
(defparameter *opt-exact* 0)           ; --exact NAME: 1 + the weakening's place in EXACT-NAMES, 0 none
(defparameter *opt-interp* 0)          ; --interp: the CPU interpreted in a build with its recompiler (CPU-RECOMPILED-P)
(declaim (type u32 *opt-explore*))
(defparameter *opt-explore* arg-none)  ; --explore FILE: the argument's index (a build with the explore switch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *shared-options*
    '((:flag "--headless" *opt-headless* "render offscreen, no window (default: a window when a display is there)")
      (:flag "--touch-overlay" *opt-touch-overlay* "draw the raw touch controller overlay and map touches to pad 0")
      (:flag "--no-gpu" *opt-no-gpu* "no presenter: the GPU draws in the machine, nothing is shown")
      (:flag "--astc-bc7" *opt-astc-bc7* "transcode ASTC textures to BC7 on GPUs without native hardware ASTC (default: off, decode to RGBA8)")
      (:number "--frames" *opt-frames* "N" "stop after N frames (default 0: no limit)")
      (:number "--insns" *opt-insns* "N" "stop after N guest instructions (default 0: no limit)")
      (:setting "--dump-frames" "PRESENT_DUMP" "DIR" "headless: write each frame shown as DIR/frame-NNNNN.ppm (default: none written)")
      (:flag "--interp" *opt-interp* "interpret every guest instruction (default: recompiled where the machine has a recompiler onto this host, as a run's first line says)")
      (:number "--kept-translations" *opt-kept* "N" "the recompiler's blocks, kept from one run to the next in the shader cache's folder: 0 no, 1 yes (default), 2 a check: each block is made afresh and compared" :range (0 2))
      (:flag "--deterministic" *opt-deterministic* "time deterministic: the virtual clock alone, as fast as the host goes, the same run every time with the same input (default: time paced)")
      (:flag "--unpaced" *opt-unpaced* "time unpaced: keep host threads, no real-time run-loop pacing (on a host-clock machine, guest waits on the display's vertical blank still run at its rate; e.g. --vblank-hz on PS3)")
      (:number "--log" *opt-log* "N" "0 quiet, 1 boot and summary (default), more: the machine's")
      (:setting "--pad-script" "PAD_SCRIPT" "FILE" "pad 0 from FILE, the keyboard and the first gamepad merged over it (docs/run.md, \"Scripted input\"; default: the keyboard and the first gamepad)")
      (:setting "--pad-route" "PAD_ROUTE" "FILE" "a scripted run's input as the guest got it, the live presses merged over the script, written as a pad script that replays it (default: none written)")
      (:flag "--control" *opt-control* "commands on stdin: run N, press/release B, stick L|R X Y, shot, status, save F, load F, trace N, quit")
      (:setting "--control-log" "CONTROL_LOG" "FILE" "with --control: log the pad commands with their frames, a pad script (default: no log)")
      (:setting "--load-state" "LOAD_STATE" "FILE" "start from a save state (written by the control mode's save)")
      (:number "--picture-check" lib:*picture-check* "N" "of every N-th frame the picture that the graphics chip makes from the machine's rules is read back and compared with the processor's (default 0: never)")
      (:number "--width" *opt-width* "N" "the presenter's width (default 0: the machine's)")
      (:number "--height" *opt-height* "N" "the presenter's height (default 0: the machine's)")
      (:number "--peek" *opt-peek* "ADDR" "at the end: 64 guest words from ADDR (for a disassembler)")
      (:number "--watchdog" *opt-watchdog* "S" "after S seconds of running with no new frame, every guest thread's state, once (default 60; 0: never)")
      (:flag "--shot" *opt-shot* "headless: at the end, the shown frame to kit-shot.ppm")
      (:word "--video-out" *opt-video-out* "MODE" "the video modes the console offers the game: auto, the best it has (docs/run.md, \"Video out\"; default auto)" ("auto"))
      (:word "--net" *opt-net* "MODE" "the network the console has (docs/run.md, \"Network\"): loop, its loopback alone; off, none; lan and host, the host's network, in a build with it (default loop)" ("loop" "off" "lan" "host"))
      (:flag "--fullscreen" *opt-fullscreen* "the window full screen, at the screen's resolution, the picture in its aspect (default: a window the size of the console's mode)")
      (:path "--language" *opt-language* "CODE" "system/game language code (e.g. ja, en-US, fr, de, it, es, zh-CN, ko, nl, pt, ru, zh-TW, en-GB, fr-CA, es-419, pt-BR; default en-US)")
      (:flag "--help" *opt-help* "this text"))
    "the options every machine's binary takes")
  ;; --explore (docs/run.md, "Explore"): in a build with the explore switch an option, else refused with the switch
  ;; that puts it in a build (and no line of --help, which the GUI reads for it)
  (defun explore-option ()
    (if (member :explore (core::build-features))
        '(:path "--explore" *opt-explore* "FILE"
          "the main CPU's assembly in FILE (or its words, .word) through the kit's recompiler: the host code it makes, disassembled, on stdout; no IMAGE (docs/run.md, \"Explore\")")
        '(:refuse "--explore" "this kit was built without --explore (-DXSPE_WITH_EXPLORE=ON puts it in a build)")))
  ;; the machine's recompiler (cmake/switch.cmake: XSPE_MACHINE_REC, the interp switch; docs/rec.md)
  (defun rec-pairs ()
    "the machine's recompiler pairs onto the CPU host (the build model's :rec), whether the interp switch leaves
     them out of the build or not: nil for a machine with none there"
    (getf (find-model 'core::build nil) :rec))
  (defun cpu-recompiled-p ()
    "T in a build whose machine runs its CPU in its recompiler: it has a pair, the interp switch is off and
     src/rec is loaded (a test's binary may load the build model without it)"
    (and (rec-pairs) (not (member :interp (core::build-features))) (find-package :rec) t)))

;;; ---- shorthands -------------------------------------------------------------------------------
;;; QEMU's way of naming a machine's media and ROMs (docs/run.md, "Shorthands"): the same names on every
;;; machine, each the thing of that machine most like what QEMU means by it (--hda its first hard disk, or what
;;; it has for one: an S/370's DASD, a Quadra's SCSI disk). The catalog below is every shorthand; a machine
;;; declares the ones it takes among its options,
;;;
;;;   (:shorthand "--cdrom" VAR "FILE" "what it becomes")            as :path: VAR the argument's index
;;;   (:shorthand "--hda" VAR "FILE" "what" :through "--hdz")       a run of them: VAR a u32 array, one each
;;;   (... :through "--hdz" :rw RWVAR)                              and --hda-rw..--hdz-rw: the image written in
;;;                                                                 place (RWVAR's element 1), and --commit [NAME]
;;;                                                                 (src/dev/storage/blk, docs/run.md "Disks")
;;;   (:shorthand "-m" VAR "SIZE" "what" :mib (LO HI))              QEMU's -m: VAR the size in MiB (a M, G or T
;;;                                                                 suffix as QEMU's), LO to HI (HI nil: no top)
;;;   (... :mib (LO HI) :banks (:simms N :bits B :table TABLE))      and the board's banks, for the GUI's picture of
;;;                                                                 them (tools/gui, mopts.c): TABLE a list or a
;;;                                                                 constant of the machine, ((MIB D0 D1 ...) ...),
;;;                                                                 each bank's N SIMMs of D M words of B bits
;;;   (:device "-device" "DRIVER[,PROP=VALUE]..." "what" (DRIVER...))
;;;                                                                 QEMU's -device: the cards the machine's bus
;;;                                                                 takes, each with its properties (cli.lisp)
;;;
;;; and every other one is refused by name, with what it is and the ones the machine takes; a machine may give
;;; its own words for one with (:refuse "--NAME" "why"), and an option of its own of the same name (the PS1's
;;; --bios) is its own. A firmware path with a default is read with lib's ARG-PATH.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *shorthands*
    '((:qemu "--hda" "--hdz" "a hard disk")
      (:qemu "--cdrom" nil "a CD-ROM drive's disc")
      (:qemu "--fda" "--fdb" "a floppy disk")
      (:qemu "--sd" nil "an SD card")
      (:qemu "--bios" nil "the firmware's ROM image")
      (:qemu "--vgabios" nil "the video card's option ROM image, QEMU's romfile=")
      (:qemu "-m" nil "the RAM's size")
      (:qemu "-device" nil "a card on the machine's bus (DRIVER[,PROP=VALUE]...)"))
    "every shorthand: (:qemu FIRST LAST-OR-NIL \"what it stands for\")")
  (defun commit-option ()
    "--commit [NAME], of a machine whose disks take :rw: its variables the block medium's (src/dev/storage/blk)"
    (let ((p (or (find-package :dev.storage.blk)
                 (error ":rw on a machine's disks: the machine loads src/dev/storage/blk before src/run"))))
      (list :path-opt "--commit" (find-symbol "*OPT-COMMIT*" p) (find-symbol "*OPT-COMMIT-GIVEN*" p) "NAME"
            "commit the disks' overlays (IMAGE.xov) into their images before the run starts: all, or the one NAME names (hda..hdz or its image's path, the argument after --commit)")))
  (defun exact-names ()
    "the weakenings (src/core/weaken.lisp) that a run can switch off: those that this build takes and that a recompiler
     tests while it runs. A lock's is the build's, by its switch"
    (remove-if-not (lambda (n) (eq (first (getf (core::find-weakening n) :what)) :field)) (core::weakenings-taken)))
  (defun exact-options ()
    "--exact NAME, refused by a build that has no such name"
    (let ((names (exact-names)))
      (list (if names
                `(:word "--exact" *opt-exact* "NAME"
                  "keep exact what this build weakens under NAME (docs/relaxations.md; default none)"
                  ("none" ,@(mapcar (lambda (n) (string-downcase (symbol-name n))) names)))
                '(:refuse "--exact" "this kit weakens nothing that a run could keep exact (docs/relaxations.md)")))))
  (defun shorthand-names (first last) (if last (range-names first last) (list first)))
  (defun shorthand-of (o)
    "a machine's (:shorthand ...) as cli.lisp's form, or O"
    (if (eq (first o) :shorthand)
        (destructuring-bind (name var meta what &key through mib needs rw banks) (rest o)
          (declare (ignore banks))      ; the GUI's (the picture of the banks), not the run's
          (cond ((and through rw) (list :path-range name through var meta what :rw rw))
                (through (list :path-range name through var meta what))
                (mib (list :number name var meta what :range mib :unit :mib))
                (needs (list :path name var meta what :needs needs))
                (t (list :path name var meta what))))
        o))
  (defun shorthand-refusals (options)
    "the catalog's shorthands no option in OPTIONS (cli.lisp's forms, the shared ones among them) names, each as
     (:refuse-shorthand NAME WHY)"
    (let* ((own (loop for o in options
                      append (case (first o)
                               ((:arg :group) nil)
                               (:path-range (range-names (second o) (third o)))
                               (t (list (second o))))))
           (taken (loop for o in options
                        when (eq (first o) :path-range) collect (format nil "~A..~A" (second o) (third o))))
           (taken (append taken (loop for o in options
                                      when (and (member (first o) '(:path :number))
                                                (find (second o) *shorthands* :key #'second :test #'string=))
                                        collect (second o))))
           (said (if taken (format nil "; its shorthands: ~{~A~^, ~}" taken) "; it takes no shorthand")))
      (loop for (nil lo hi what) in *shorthands*
            append (loop for name in (shorthand-names lo hi)
                         unless (member name own :test #'string=)
                           collect (list :refuse-shorthand name
                                         (format nil "~A (QEMU's shorthand for ~A) names nothing this machine has~A"
                                                 name what said)))))))

;;; ---- the ACPI options ---------------------------------------------------------------------------------
;;; Every machine with ACPI tables (src/lib/acpi, XSPE_ACPI) takes the same options: it names (:acpi) among its
;;; options and gets them all, their variables src/lib/acpi/option.lisp's, which FORM-SET reads. A real board's
;;; firmware is emulated by its header fields and its dumped tables.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *acpi-options*
    '((:path "--acpi-oem-id" "*OPT-ACPI-OEM-ID*" "ID" "the OEM ID of every ACPI table and of the RSDP, up to 6 characters (default XSPE)")
      (:path "--acpi-oem-table-id" "*OPT-ACPI-OEM-TABLE-ID*" "ID" "the OEM Table ID of every ACPI table, up to 8 characters (default XSPE and the table's signature)")
      (:number "--acpi-oem-revision" "*OPT-ACPI-OEM-REVISION*" "N" "the OEM Revision of every ACPI table (default 1)" :range (0 #xFFFFFFFF))
      (:path "--acpi-creator-id" "*OPT-ACPI-CREATOR-ID*" "ID" "the Creator ID of every ACPI table, up to 4 characters (default XSPE)")
      (:number "--acpi-creator-revision" "*OPT-ACPI-CREATOR-REVISION*" "N" "the Creator Revision of every ACPI table (default 1)" :range (0 #xFFFFFFFF))
      (:path "--acpi-tables" "*OPT-ACPI-TABLES*" "FILE" "dumped ACPI tables (binary, acpidump's text or a RAM image) served in place of the machine's, their pointers and checksums made again")
      (:path "--acpi-merge" "*OPT-ACPI-MERGE*" "FILE" "dumped ACPI tables over the machine's: each in place of the machine's of its signature, an SSDT added"))
    "the ACPI options: (KIND NAME VARIABLE-IN-LIB.ACPI META WHAT ...)")
  (defun acpi-options ()
    "the ACPI options as cli.lisp's forms, their variables LIB.ACPI's (a machine that names (:acpi) loads it)"
    (let ((p (or (find-package :lib.acpi)
                 (error "(:acpi) among a machine's options: the machine loads src/lib/acpi (XSPE_ACPI) before src/run"))))
      (loop for (kind name var . rest) in *acpi-options*
            collect (list* kind name (or (find-symbol var p) (error "lib.acpi has no ~A" var)) rest)))))

;;; ---- the options a mode needs ------------------------------------------------------------------------
;;; A :path option (or a path shorthand) names the modes that need it, after "what": (:path "--bios" VAR "FILE"
;;; "what" :needs (:lle)), :mle and :lle only (hle replaces the system's own code). In a build of one of those modes (XSPE_MODE, the build model's :mode), a run without
;;; it is refused before the machine boots (MACHINE-NEEDED-CHECK); in the other modes it stays optional. The
;;; GUI (tools/gui/dumb.c) reads the same declaration, and asks for the file before a game starts.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun option-needs (o)
    "the modes that need option O (cli.lisp's form): its :needs, for a :path; nil for any other"
    (and (eq (first o) :path) (getf (nthcdr 5 o) :needs)))
  (defun needed-check (options)
    "MACHINE-NEEDED-CHECK's definition for OPTIONS (cli.lisp's forms), for this build's mode"
    (let* ((mode (getf (find-model 'core::build nil) :mode))
           (needed (remove-if-not (lambda (o) (and mode (member mode (option-needs o)))) options)))
      (dolist (o options)
        (dolist (m (option-needs o))
          (unless (member m '(:mle :lle))
            (error "~A's :needs names ~S: it takes :mle and :lle (hle replaces the system's own code, and needs no file of it)"
                   (second o) m))))
      `(defun machine-needed-check ()
         "0, or -1 after saying which option this build's mode needs (its :needs) is not given"
         (cond
           ,@(loop for o in needed
                   collect `((= ,(third o) arg-none)
                             (option-error
                               (host-write-string ,(format nil "~A ~A is needed in this build's mode, ~(~A~): ~A"
                                                           (second o) (fourth o) mode (fifth o))))
                             -1))
           (t 0))))))

;; (define-machine-options "what IMAGE is" option...): the command line, the
;; image, the shared options, the machine's (cli.lisp's forms; its :shorthand
;; forms the shorthands it takes, above), then the platform's settings that the
;; loaded subsystems declare (define-host-setting, src/core/host.lisp), each an
;; option, but those the machine declares itself with a (:setting ...) of its
;; own (its :needs, say): PARSE-ARGS, USAGE and MACHINE-NEEDED-CHECK. The parse
;; takes the whole command line, the settings' options among it, so the entry
;; does not parse them again (core's *OWN-COMMAND-LINE*, src/core/setting.lisp)
(defmacro define-machine-options (image &rest options)
  "(:video-aspect (W...) \"what\") among OPTIONS: the shared --video-aspect takes the machine's
   words W, the first its default, into *OPT-VIDEO-ASPECT*; (:acpi): the ACPI options (above)"
  (let* ((options (loop for o in options
                        append (cond ((eq (first o) :video-aspect)
                                      (list (list :word "--video-aspect" '*opt-video-aspect* "ASPECT" (third o) (second o))))
                                     ((eq (first o) :acpi) (acpi-options))
                                     ((and (eq (first o) :shorthand) (getf (nthcdr 5 o) :rw))
                                      (list (shorthand-of o) (commit-option)))
                                     (t (list (shorthand-of o))))))
         (own options)
         (declared (loop for o in (append *shared-options* own)
                         when (eq (first o) :setting) collect (third o)))
         (host-settings (remove-if (lambda (s) (member (third s) declared :test #'string=))
                                   (active-host-settings))))
    `(progn
      (eval-when (:compile-toplevel :load-toplevel :execute)
        (setq *own-command-line* t))
      ,(needed-check own)
      ;; what the user asks of this run is in no state, whatever package holds it. A list inside an option is not looked
      ;; into, on purpose: those of a :device are a card's registers' places, read at each access, so the card is the
      ;; machine's and stays in its state
      (define-run-variables ,@(loop for o in own
                                    append (remove-if-not (lambda (x)
                                                            (and x (symbolp x) (not (keywordp x))
                                                                 (char= (char (symbol-name x) 0) #\*)))
                                                          (rest o))))
      (define-options parse-args usage
       (:arg *opt-image* "IMAGE" ,image)
       (:group "options of every machine:")
       ,@*shared-options*
       ,(explore-option)
       ,@(exact-options)
       ,@(when own `((:group "options of this machine:") ,@own))
       ,@(when host-settings
           `((:group "options of the platform (settings its resolutes read):")
             ,@host-settings))
       ,@(shorthand-refusals (append *shared-options* (list (explore-option)) own host-settings)))
      (define-counter-printers))))

;;; ---- what the binary is, and how a run goes -----------------------------------------------------
;;; Four things, said in the same words by --help, by a run's first line and by docs/run.md:
;;;   mode    hle, mle or lle: the build's (XSPE_MODE; docs/design.md, "HLE, MLE and LLE")
;;;   cpu     recompiled (the default where the machine has a recompiler onto the CPU host) or interpreted:
;;;           --interp, the build's -DXSPE_MACHINE_INTERP=ON, or no recompiler for the machine on its host
;;;   time    paced (the default: the virtual clock never ahead of real time) or deterministic
;;;           (--deterministic: the virtual clock alone)
;;;   guest threads   on host threads, or on the deterministic scheduler (machine-deterministic-p)

(defmacro say-cpu ()
  "\"; cpu ...\" of a run's first line: what runs the machine's CPU, and the option or switch that changes it"
  (let ((host (getf (find-model 'core::build nil) :rec-host)))
    (cond ((cpu-recompiled-p)
           `(host-write-string (if (= *opt-interp* 1)
                                   "; cpu interpreted (--interp)"
                                   "; cpu recompiled (--interp: interpreted)")))
          ((and (rec-pairs) (member :interp (core::build-features)))
           `(host-write-string "; cpu interpreted (-DXSPE_MACHINE_INTERP=ON)"))
          (host `(host-write-string ,(format nil "; cpu interpreted (no recompiler for this machine on ~(~A~))" host)))
          (t `(host-write-string "; cpu interpreted (no recompiler in this build)")))))

(defmacro exact-p (name)
  "did the user ask for NAME to be kept exact (--exact)? nil where this build does not take the weakening"
  (let ((k (position name (exact-names) :test #'core::same-name-p)))
    (and k `(= *opt-exact* ,(1+ k)))))

(defmacro say-exact ()
  "a run's line with the weakening it keeps exact"
  (let ((names (exact-names)))
    (when names
      `(when (/= *opt-exact* 0)
         (host-write-string "run: kept exact (--exact): ")
         (host-write-string (case *opt-exact*
                              ,@(loop for n in names for k from 1 collect `(,k ,(string-downcase (symbol-name n))))
                              (t "")))
         (host-newline)))))

(defmacro say-weakenings (before)
  "a line with BEFORE and the weakenings that this build takes (src/core/weaken.lisp), none where it takes none: so a
   wrong picture can be traced to one by its name"
  (let ((names (core::weakenings-taken)))
    (when names
      `(progn (host-write-string ,(format nil "~A~{~A~^, ~} (docs/relaxations.md)" before
                                             (mapcar #'core::weakening-label names))) (host-newline)))))

(defmacro rec-set-enabled ()
  "--interp to the recompiler: off for the run, the machine's CPU interpreted, and a second guest it recompiles (the
   N64's RSP: *RSP-REC-ENABLED*, src/rec/n64x86.lisp) too (nothing in a build without it)"
  (when (cpu-recompiled-p)
    `(progn
       (setq ,(find-symbol "*REC-ENABLED*" :rec) (if (= *opt-interp* 1) 0 1))
       ,@(let ((on (find-symbol "*REC-KEPT-ON*" :rec)))
           (when (and on (boundp on))
             `((setq ,on (wrap 8 *opt-kept*))
               ;; a kept block calls through the entries' table, which a translation would have filled
               (when (/= ,on 0) (,(find-symbol "REC-ENTRIES-INIT-ALL" :rec))))))
       ,@(let ((rsp (find-symbol "*RSP-REC-ENABLED*" :rec)))
           (when (and rsp (boundp rsp))
             `((setq ,rsp (if (= *opt-interp* 1) 0 1))))))))

(defmacro rec-kept-end ()
  "the run is over: the translations that are kept (src/rec/kept.lisp) and not on the disk yet go there, and their counts
   are said, whatever the machine's own summary says of its recompiler"
  (when (cpu-recompiled-p)
    (flet ((s (n) (find-symbol n :rec)))
      (let ((on (s "*REC-KEPT-ON*")) (save (s "REC-KEPT-SAVE")))
        (when (and on (boundp on) save (fboundp save))
          `(when (and (/= ,on 0) (= *opt-interp* 0))
             (,save)
             (when (>= *fmt-verbose* 1) (,(s "REC-KEPT-SAY")))))))))

(defmacro build-words ()
  "\"machine M, mode MODE\" of this build, and the plan set its kit has (cmake/planset.cmake), at build time (a binary with
   no build model: a test's)"
  (format nil "machine ~(~A~), mode ~(~A~)~@[, plans of the set ~A~]" (build-value :machine :none) (build-value :mode :none)
          (getf (find-model 'core::plan-set) :name)))

(defmacro build-title-words ()
  "\"MACHINE-CPU-MODE\" of this build for a window's title, as \"ps3-cell-hle\": the machine, its main CPU's model
   where its machine.cmake names one (XSPE_MACHINE_CPU), and the mode, at build time"
  (format nil "~(~A~)~@[-~(~A~)~]-~(~A~)" (build-value :machine :none) (build-value :cpu nil) (build-value :mode :none)))

(defmacro build-host-words ()
  "the host this build is for, at build time: its system and its C compiler with their versions, \"FreeBSD 15.0 clang
   22.1.8\" (<build>/gen/hostwords.lisp)"
  (getf (find-model 'core::host-words) :words))

(defmacro build-cost-words ()
  "the cost models the build selected (XSPE_COST_GPU, XSPE_COST_CPU), at build time, as \", gpu ga104, cpu znver4\":
   one the build loads none of is left out, and both leave \"\""
  (format nil "~@[, gpu ~(~A~)~]~@[, cpu ~(~A~)~]" *cost-gpu* *cost-cpu*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun gpu-model-words ()
    "--help's line of the build's GPU cost model and why (src/isa/vk/gpus.lisp, *cost-gpu-device*), or nil in a
     build without Vulkan"
    (let ((d *cost-gpu-device*))
      (cond ((null d) nil)
            ((and *cost-gpu* (string-equal (string *cost-gpu*) (string (car d))))
             (format nil "gpu cost model: ~(~a~), this GPU's (~a)" (car d) (cdr d)))
            (t (format nil "gpu cost model: ~(~a~) (-DXSPE_COST_GPU); this GPU's would be ~(~a~) (~a)"
                       *cost-gpu* (car d) (cdr d)))))))

(defmacro say-gpu-model ()
  "--help's line of the build's GPU cost model and why, at build time; nothing in a build without Vulkan"
  (let ((w (gpu-model-words)))
    (and w `(progn (host-write-string ,w) (host-newline)))))

(defmacro build-modes-words ()
  "the modes the build's machine has, at build time: \"hle, mle, lle\""
  (format nil "~{~(~A~)~^, ~}" (or (build-value :modes nil) (list (build-value :mode :none)))))

(defun say-build ()
  "--help's lines after the usage line: the build's machine and mode, and what a run's first line says"
  (format t "this build: ~A (the build's, -DXSPE_MODE; the machine's modes: ~A)~%" (build-words) (build-modes-words))
  (format t "a run's first line says them, its CPU, its time and its scheduler: run: ~A" (build-words))
  (say-cpu)
  (format t "; time paced; guest threads on ~A~%"
            (if (build-has :threads-host) "host threads" "the deterministic scheduler"))
  (format t "  mode: hle hooks a game's known functions, mle answers the system's kernel and services, lle runs the ~
            system's own firmware on modelled hardware~%")
  (format t "  cpu: recompiled, where the machine has a recompiler onto this host (the default), or interpreted: ~
            --interp, -DXSPE_MACHINE_INTERP=ON, or no recompiler~%")
  (format t "  time: paced (the default) keeps the virtual clock from running ahead of real time; deterministic ~
            (--deterministic) runs on the virtual clock alone~%")
  (format t "~A~%"
            (if (build-has :threads-host)
                "  guest threads: on host threads (the default), or on the deterministic scheduler (--deterministic)"
                "  guest threads: on the deterministic scheduler (this build carries no host threads)"))
  (say-weakenings "  weakened: ")
  (say-gpu-model)
  nil)

(defun net-mode-of-word (w)
  "--net's word W as the network state's mode (src/lib/net.lisp)"
  (declare (type u64 w))
  (case w (1 +net-mode-off+) (2 +net-mode-lan+) (3 +net-mode-host+) (t +net-mode-loop+)))

(defun say-net-mode ()
  "a run's second line: the network the console has"
  (format t "~A~A~%"
            (case *net-mode*
              (0 "run: network off, no socket opens")
              (2 "run: network lan, the host's, to its loopback and its LAN alone")
              (3 "run: network host, the host's")
              (t "run: network loop, the console's loopback alone"))
            (if (build-has :net-host) " (--net: loop, off, lan, host)" " (--net: loop, off)"))
  nil)

(defun say-input-mode ()
  "a run's third line: that the host's input devices are not read (--input-dev none), or that a deterministic run
   reads them"
  (cond ((setting-is "INPUT_DEV" "none")
         (format t "run: the host's keyboard, pads and pointer are not read (--input-dev none): input is a ~
                   script's, or none~%"))
        ((and (= *opt-deterministic* 1) (not (build-has :input-none)))
         (format t "run: the host's keyboard, pads and pointer are read: a key or a button pressed changes this ~
                   --deterministic run (--input-dev none: not read)~%")))
  nil)

(defun say-run-mode ()
  "a run's first line: the build's machine and mode, what runs its CPU, this run's time and scheduler"
  (format t "run: ~A" (build-words))
  (say-cpu)
  (host-write-string (cond ((= *opt-deterministic* 1) "; time deterministic")
                           ((= *opt-unpaced* 1) "; time unpaced")
                           (t "; time paced")))
  (host-write-string (if (machine-deterministic-p)
                         "; guest threads on the deterministic scheduler"
                         "; guest threads on host threads"))
  (host-newline)
  (say-weakenings "run: this build weakens: ")
  (say-exact)
  (aes-say-software)
  nil)

;;; ---- the window's title ------------------------------------------------------------------------
;;; "ps3-cell-hle (50 FPS, 20 ms) - NPXX00000 - worst 34 ms, paced, host threads, 954cab1, FreeBSD 15.0 clang
;;; 22.1.8, <the Vulkan device>, gpu ga104, cpu znver4": the build's words (BUILD-TITLE-WORDS), the frames shown in
;;; the last second of real time, and the median and the longest of that second's frame times, a frame's time being
;;; the real time since the frame shown before it (none, no time). Where the words leave no room for the median in
;;; 32 characters it follows the ID, as "median 20 ms, worst 34 ms". After the first hyphen the game's ID when the machine knows one (MACHINE-TITLE-ID: the PS3's
;;; PARAM.SFO TITLE_ID, a PS1 or PS2 disc's serial), and no hyphen for it when there is none: as the binary is a
;;; core, its frontend has the machine and the ID, from which it finds the game's name; then what a reader of a
;;; picture of the window wants to know of the run and the build, in this order: the run's time (paced or deterministic) and its guest threads' scheduler, as a run's first line
;;; has them (SAY-RUN-MODE); the checkout's commit; the host's system and C compiler with their versions; the
;;; Vulkan device's name; the GPU and CPU cost models the build selected. A title bar often shows 32 characters
;;; or so: the words, the frames and the median come first and fit in 32; the words and the frames always do (cmake/switch.cmake refuses a build whose words do
;;; not), what is after the hyphen is as long as it needs. The window takes it a character at a time (present's
;;; host-vkp-title); the commit and the device's name are the platform's to add (host-vkp-title-fact).

(defmacro title-literal (&rest parts)
  "PARTS, strings known at build time (a macro's too), to the title being written"
  `(progn ,@(loop for part in parts
                  append (map 'list (lambda (c) `(present:host-vkp-title ,(char-code c)))
                              (if (stringp part) part (macroexpand part))))))

(defun title-number (v)
  "V in decimal to the title being written"
  (declare (type u32 v))
  (let ((d 1))
    (declare (type u32 d))
    (loop while (>= (floor v d) 10) do (setq d (* d 10)))
    (loop while (>= d 1) do
      (present:host-vkp-title (+ 48 (mod (floor v d) 10)))
      (setq d (floor d 10))))
  nil)

;; the frame times since the title was last written, counted by their whole milliseconds, so that any number of
;; frames has its median; a time of +TITLE-MS-BUCKETS+ - 1 ms or more is in the last count, and the longest is kept
;; beside them
(defconstant +title-ms-buckets+ 1024)
(declaim (type (simple-array u32 (1024)) *title-times*) (type u32 *title-worst*) (type u64 *title-shown-at*))
(defparameter *title-times* (make-array +title-ms-buckets+ :element-type 'u32 :initial-element 0)) ; 0: none
(defparameter *title-worst* 0)          ; the longest of them, ms
(defparameter *title-shown-at* 0)       ; when the last frame was shown, real microseconds; 0: none yet

(defun title-frame-shown (now)
  "a frame was shown at NOW, real microseconds"
  (declare (type u64 now))
  (when (/= *title-shown-at* 0)
    (let* ((ms (wrap 32 (floor (+ (wrap 64 (- now *title-shown-at*)) 500) 1000)))
           (b (min ms (- +title-ms-buckets+ 1))))
      (declare (type u32 ms b))
      (setf (aref *title-times* b) (wrap 32 (+ (aref *title-times* b) 1)))
      (setq *title-worst* (max *title-worst* ms))))
  (setq *title-shown-at* (max now 1))
  nil)

(defun core:frame-shown ()
  (title-frame-shown (host-real-usec))
  nil)

(defun title-times-clear ()
  "no frame time counted"
  (dotimes (i +title-ms-buckets+)
    (setf (aref *title-times* i) 0))
  (setq *title-worst* 0)
  nil)

(defun title-times-count ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +title-ms-buckets+)
      (setq n (wrap 32 (+ n (aref *title-times* i)))))
    n))

(defun title-time-at (rank)
  "the RANK-th shortest frame time counted, from 0, ms"
  (declare (type u32 rank))
  (let ((seen 0))
    (declare (type u32 seen))
    (dotimes (i +title-ms-buckets+)
      (setq seen (wrap 32 (+ seen (aref *title-times* i))))
      (when (> seen rank) (return-from title-time-at i))))
  0)

(defun title-median (n)
  "the median of the N frame times counted (N >= 1), ms, a half up, to the title being written: \"34 ms\", or
   \"1023+ ms\" when it reaches into the last count"
  (declare (type u32 n))
  (let ((lo (title-time-at (floor (1- n) 2)))
        (hi (title-time-at (floor n 2))))
    (declare (type u32 lo hi))
    (title-number (floor (+ lo hi 1) 2))
    (when (= hi (- +title-ms-buckets+ 1)) (title-literal "+")))
  (title-literal " ms")
  nil)

(defmacro title-head-times-p ()
  "1 when this build's words leave room for \" (999 FPS, 999 ms)\" in 32 characters"
  (if (<= (+ (length (macroexpand '(build-title-words))) 18) 32) 1 0))

(defun run-title (fps)
  "the window's title with FPS frames a second and the frame times counted"
  (declare (type u32 fps))
  (run-title-laid fps (title-head-times-p))
  nil)

(defun run-title-laid (fps head)
  "RUN-TITLE with the median in the first part (HEAD 1) or after the ID (HEAD 0)"
  (declare (type u32 fps head))
  (let ((n (title-times-count)))
    (declare (type u32 n))
    (title-literal (build-title-words) " (")
    (title-number fps)
    (title-literal " FPS")
    (when (and (= head 1) (> n 0))
      (title-literal ", ")
      (title-median n))
    (title-literal ") - ")
    (when (machine-title-id) (title-literal " - "))
    (when (> n 0)
      (when (= head 0)
        (title-literal "median ")
        (title-median n)
        (title-literal ", "))
      (title-literal "worst ")
      (title-number *title-worst*)
      (title-literal " ms, ")))
  (cond ((= *opt-deterministic* 1) (title-literal "deterministic, "))
        ((= *opt-unpaced* 1) (title-literal "unpaced, "))
        (t (title-literal "paced, ")))
  (if (machine-deterministic-p) (title-literal "deterministic scheduler, ") (title-literal "host threads, "))
  (present:host-vkp-title-fact 2)
  (title-literal ", " (build-host-words) ", ")
  (present:host-vkp-title-fact 1)
  (title-literal (build-cost-words))
  (present:host-vkp-title 0)
  nil)

(defun title-boot-serial (ea len)
  "the serial of a PS1 or PS2 disc whose boot file is the LEN bytes at EA (\"cdrom0:\\ABCD_123.45;1\"): its name
   from four letters and an underscore to the version's semicolon, as ABCD-12345, to the title being written -> T,
   or NIL (nothing written) for a name of another form"
  (declare (type u32 ea len))
  (let ((b 0) (e len))
    (declare (type u32 b e))
    (dotimes (i len)
      (let ((c (mem-read 8 (+ ea i))))
        (cond ((or (= c 92) (= c 58) (= c 47)) (setq b (1+ i) e len))
              ((and (= c 59) (= e len)) (setq e i)))))
    (let ((ok (if (and (>= e (+ b 6)) (< e (+ b 16)) (= (mem-read 8 (+ ea b 4)) 95)) 1 0)))
      (when (= ok 1)
        (dotimes (k 4)
          (let ((c (logior (mem-read 8 (+ ea b k)) 32)))
            (unless (and (>= c 97) (<= c 122)) (setq ok 0)))))
      (when (= ok 1)
        (loop for i from b below e do
          (let ((c (mem-read 8 (+ ea i))))
            (cond ((= c 95) (present:host-vkp-title 45))       ; _ as -
                  ((= c 46))                                  ; the dot dropped
                  (t (present:host-vkp-title c))))))
      (= ok 1))))

(defun title-hex (v digits)
  "V as DIGITS uppercase hexadecimal digits to the title being written -> T when V is non-zero, else NIL"
  (declare (type u64 v) (type u32 digits))
  (if (or (= v 0) (= digits 0))
      nil
      (progn
        (dotimes (i digits)
          (let ((d (ldb (byte 4 (* 4 (- digits 1 i))) v)))
            (present:host-vkp-title (if (< d 10) (+ 48 d) (+ 55 d)))))
        t)))

(defun title-word-code (w)
  "four ASCII bytes of a little-endian word W (a GBA or DS game code) to the title being written -> T when all
   four are printable non-space ASCII, else NIL"
  (declare (type u32 w))
  (let ((ok 1))
    (declare (type u32 ok))
    (dotimes (k 4)
      (let ((c (ldb (byte 8 (* 8 k)) w)))
        (unless (and (>= c 33) (<= c 126)) (setq ok 0))))
    (when (= ok 1)
      (dotimes (k 4)
        (present:host-vkp-title (ldb (byte 8 (* 8 k)) w))))
    (= ok 1)))

(defun title-bytes (ea len)
  "the printable ASCII ID in up to LEN guest bytes at EA (stopping at NUL, leading and trailing spaces trimmed)
   to the title being written -> T when non-empty and all printable ASCII, else NIL"
  (declare (type u32 ea len))
  (let ((end 0))
    (declare (type u32 end))
    (loop while (and (< end len) (/= (mem-read 8 (+ ea end)) 0)) do (setq end (1+ end)))
    (let ((b 0) (e end))
      (declare (type u32 b e))
      (loop while (and (< b e) (= (mem-read 8 (+ ea b)) 32)) do (setq b (1+ b)))
      (loop while (and (> e b) (= (mem-read 8 (+ ea (1- e))) 32)) do (setq e (1- e)))
      (let ((ok (if (> e b) 1 0)))
        (declare (type u32 ok))
        (loop for i from b below e do
          (let ((c (mem-read 8 (+ ea i))))
            (unless (and (>= c 32) (<= c 126)) (setq ok 0))))
        (when (= ok 1)
          (loop for i from b below e do
            (present:host-vkp-title (mem-read 8 (+ ea i)))))
        (= ok 1)))))

(defun title-sfo-id (sfo size disc-p)
  "the TITLE_ID (DISC-P 0) or DISC_ID (DISC-P 1) of an SFO (SIZE bytes at SFO) to the title being written -> T,
   or NIL when absent or malformed"
  (declare (type u32 sfo size disc-p))
  (when (and (/= sfo 0) (= (psf-check sfo size) fmt-ok))
    (let ((e (if (= disc-p 0)
                 (psf-entry-bounded sfo size "TITLE_ID")
                 (psf-entry-bounded sfo size "DISC_ID"))))
      (declare (type u32 e))
      (when (/= e 0)
        (let ((data-off (le32 (+ sfo 12)))
              (vlen (le32 (+ e 4)))
              (doff (le32 (+ e 12))))
          (declare (type u32 data-off vlen doff))
          (when (< doff (- size data-off))
            (return-from title-sfo-id
              (title-bytes (+ sfo data-off doff) (min 16 (min vlen (- (- size data-off) doff))))))))))
  nil)

(defun title-json-title-id (buf size)
  "the string value of \"titleId\" in a JSON file (SIZE bytes at BUF, a PS5 param.json) to the title being
   written -> T, or NIL when absent"
  (declare (type u32 buf size))
  (let ((done nil) (i 0))
    (declare (type u32 i))
    (loop while (and (not done) (>= size 9) (<= i (- size 9))) do
      (when (and (= (mem-read 8 (+ buf i)) 34) (bytes= (+ buf i) "\"titleId\""))
        (let ((j (+ i 9)))
          (declare (type u32 j))
          (loop while (and (< j size) (let ((c (mem-read 8 (+ buf j)))) (or (= c 32) (= c 9) (= c 10) (= c 13))))
                do (setq j (1+ j)))
          (when (and (< j size) (= (mem-read 8 (+ buf j)) 58))
            (setq j (1+ j))
            (loop while (and (< j size) (let ((c (mem-read 8 (+ buf j)))) (or (= c 32) (= c 9) (= c 10) (= c 13))))
                  do (setq j (1+ j)))
            (when (and (< j size) (= (mem-read 8 (+ buf j)) 34))
              (setq j (1+ j))
              (let ((start j))
                (declare (type u32 start))
                (loop while (and (< j size) (/= (mem-read 8 (+ buf j)) 34) (< (- j start) 16))
                      do (setq j (1+ j)))
                (when (and (< j size) (= (mem-read 8 (+ buf j)) 34))
                  (setq done (title-bytes (+ buf start) (- j start)))))))))
      (setq i (1+ i)))
    done))

(defun title-fps (frames us)
  "FRAMES shown in US microseconds of real time as frames a second, to the nearest"
  (declare (type u64 frames us))
  (if (= us 0) 0 (wrap 32 (floor (+ (* frames 1000000) (floor us 2)) us))))

(declaim (type u64 *title-at* *title-frames*))
(defparameter *title-at* 0)             ; when the title was last written, real microseconds
(defparameter *title-frames* 0)         ; the frames shown by then

(defun title-reset ()
  "the window is open: its title, no frame shown yet"
  (setq *title-at* (host-real-usec) *title-frames* (present:pr-frames present:*present*))
  (setq *title-shown-at* 0)
  (title-times-clear)
  (run-title 0)
  nil)

(defun title-step ()
  "once a second of real time: the frames shown in it, and their times, into the window's title"
  (let* ((p present:*present*) (now (host-real-usec)) (us (wrap 64 (- now *title-at*))))
    (declare (type u64 now us))
    (when (and (= (present:pr-open p) 1) (>= us 1000000))
      (run-title (title-fps (wrap 64 (- (present:pr-frames p) *title-frames*)) us))
      (title-times-clear)
      (setq *title-at* now *title-frames* (present:pr-frames p))))
  nil)

;;; ---- the hooks ---------------------------------------------------------------------------------
;;; Defined again by the machine's main.lisp: no direct calls.

(declaim (notinline machine-image-optional-p machine-upload-write-only-p))
(declaim (notinline machine-boot machine-open machine-frames machine-clock machine-insns machine-run
                    machine-status machine-trace machine-loaded machine-summary machine-peek machine-size machine-stall-dump
                    machine-before-load machine-before-save machine-state-check machine-deterministic-p machine-state-lacks-p
                    machine-rest machine-window-ask machine-clock-host-p
                    machine-options-check machine-title-id machine-exit-status))

(defun machine-boot () -1)
(defun machine-open () 0)
(defun machine-frames () 0)
(defun machine-clock () 0)
(defun machine-insns () 0)
(defun machine-run (until) (declare (type u64 until) (ignorable until)) +run-exit+)
(defun machine-status () (format t "ok~%") nil)
(defun machine-trace (frames) (declare (type u64 frames) (ignorable frames)) -1)
(defun machine-loaded () nil)
(defun machine-stall-dump ()
  (format t "run: watchdog: this machine shows no thread state~%")
  t)
(defun machine-deterministic-p () t)
;; A machine whose guest threads go on when MACHINE-RUN returns (the PS3's, on host threads) defines these three.
;; Every other one is at rest after each run, reads its window on the run loop's thread, and has a clock of its own.
(defun machine-rest ()
  "stop what still runs of the machine: the run loop's caller reads and changes it as a whole"
  nil)
(defun machine-window-ask ()
  "T: the turn's WINDOW-TURN is the thread's that draws (one that saw the window asked to close: WINDOW-CLOSE-NOTE);
   NIL: the run loop's thread does it now"
  nil)
(defun machine-clock-host-p ()
  "T when MACHINE-CLOCK is the host's own clock, which nothing has to hold to real time"
  nil)
(defun machine-state-lacks-p (what save)
  "T, after a line WHAT: why, when a state of this machine as it is now would not be whole (SAVE 1), or none ever is
   (SAVE 0 too, for a load)"
  (declare (type string what) (type u8 save) (ignorable what save))
  nil)
(defun machine-options-check () 0)
(defun machine-before-load () nil)
(defun machine-before-save () nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) r)
(defun machine-summary (real-us) (declare (type u64 real-us) (ignorable real-us)) nil)
(defun machine-exit-status () "the kit's exit status when the program ended (+run-exit+): its own, 0 here" 0)
(defun machine-peek (address) (declare (type u32 address) (ignorable address)) 0)
(defun machine-size () "the presenter's default width + 65536 * height" (+ 640 (* 65536 480)))
(defun machine-title-id () "the game's ID to the window's title being written -> T, or NIL when it has none" nil)
(defun machine-image-optional-p ()
  "T for a machine that runs with no IMAGE (a PC's firmware boots with no disk): run-main then refuses none"
  nil)

(defun machine-upload-write-only-p ()
  "T for a machine whose presenter never reads the upload buffer back (host-vkp-upload-to-guest): it may then
   be device memory the host writes (present-open's mode 16)"
  nil)

;; (define-state-version N): what the machine's states hold is of version N, and a state of another one is refused.
;; A machine raises N when a state gains or loses a part of the machine: the loader reports a global that the file
;; lacks and keeps the booted value (docs/run.md, "Save states"), which for a device's registers is a wrong machine.
;; DEFINE-STATE, which comes before it, names *STATE-VERSION* in its :variables; without it no build. It is 0 while a state
;; loads, so a file from before the machine had a version leaves 0.
(defconstant +state-refused+ -4)   ; machine-state-check refused the globals loaded: the machine cannot go on
(declaim (type u32 *state-version*))
(defparameter *state-version* 0)

(defun state-version-check (r version)
  "HOST-STATE-LOAD gave R -> R, or +STATE-REFUSED+ (said) when the state it loaded is not of VERSION"
  (declare (type (signed-byte 32) r) (type u32 version))
  (cond ((/= r 0) r)
        ((= *state-version* version) 0)
        (t (say 0 "run: the state was saved by another version of this machine's kit and is not loaded; the save files of"
                " the game are not touched (it is of version " (udec *state-version*) ", this kit loads version "
                (udec version) ")")
           +state-refused+)))

(defmacro define-state-version (version &key before-load before-save)
  "BEFORE-LOAD / BEFORE-SAVE: forms for the machine before a state is loaded or saved"
  (unless (member '*state-version* *ctil-state*)
    (error "DEFINE-STATE-VERSION ~S: no DEFINE-STATE before it has *STATE-VERSION* in its :variables, and the machine would ~
            refuse every state, as one of version 0" version))
  `(progn
     (defun machine-before-save () ,@before-save (setq *state-version* ,version) nil)
     (defun machine-before-load () ,@before-load (setq *state-version* 0) nil)
     (defun machine-state-check (r)
       (declare (type (signed-byte 32) r))
       (state-version-check r ,version))))

;; (define-machine-counters :frames F :insns I :clock C :loaded (FORM...)): the hooks most machines
;; define as one form each, in one place: (machine-frames) F, (machine-insns) I, (machine-clock) C,
;; and (machine-loaded) FORM... then nil; a key not given keeps the default above
(defmacro define-machine-counters (&key (frames nil frames-p) (insns nil insns-p) (clock nil clock-p)
                                        (loaded nil loaded-p))
  `(progn
     ,@(when frames-p `((defun machine-frames () ,frames)))
     ,@(when insns-p `((defun machine-insns () ,insns)))
     ,@(when clock-p `((defun machine-clock () ,clock)))
     ,@(when loaded-p `((defun machine-loaded () ,@loaded nil)))))

(defmacro define-machine-ram-peek (base mask)
  "Read a little-endian word for --peek, wrapping each byte inside the RAM window."
  `(defun machine-peek (address)
     (declare (type u32 address))
     (let ((a (logand address ,mask)))
       (declare (type u32 a))
       (logior (mem-read 8 (+ ,base a))
               (ash (mem-read 8 (+ ,base (logand (1+ a) ,mask))) 8)
               (ash (mem-read 8 (+ ,base (logand (+ a 2) ,mask))) 16)
               (ash (mem-read 8 (+ ,base (logand (+ a 3) ,mask))) 24)))))

(defmacro define-machine-frame (run stop frame-limit insn-limit &key exit-code slice ends)
  "Run to the next frame or instruction limit. Stop 1 is a limit, 2 a fault
unless the machine has an exit code, in which case 2 exits and 3 faults.
:SLICE (N COUNT): a machine with no picture, whose frame is a slice of N instructions, (RUN N), that COUNT counts:
STOP and FRAME-LIMIT are NIL. :ENDS ((:FAULT TEST ITEM...) (:EXIT TEST)...): the run's end is read from the machine, in
this order, in place of STOP's code (a stop at the very instruction of --insns is still one); a fault says its ITEMs."
  `(progn
     (defun machine-run (until)
       (declare (type u64 until) (ignore until))
       (setq ,@(when frame-limit `(,frame-limit (wrap 64 (+ (machine-frames) 1)))) ,insn-limit *opt-insns*
             ,@(when stop `(,stop 0)))
       (,run ,@(when slice (list (first slice))))
       ,@(when slice `((setq ,(second slice) (+ ,(second slice) 1))))
       ,(if ends
            `(cond ,@(loop for (end test . said) in ends
                           collect `(,test ,@(when said `((say 0 ,@said)))
                                           ,(ecase end (:fault '+run-fault+) (:exit '+run-exit+))))
                   (t +run-go+))
            `(case ,stop
               ,@(when exit-code '((2 +run-exit+)))
               (,(if exit-code 3 2) +run-fault+)
               (t +run-go+))))
     ,@(when exit-code `((defun machine-exit-status () (wrap 32 ,exit-code))))))

(defmacro rec-summary-if-any ()
  (let ((summary (and (find-package :rec) (find-symbol "REC-SUMMARY" :rec))))
    (when (and summary (fboundp summary)) `(when (= *opt-interp* 0) (,summary)))))

(defmacro define-machine-shell (&key counters frame boot video peek-be16 pc secondary
                                     (instruction-label "instructions"))
  "A frame machine with a big-endian word bus. PEEK-BE16 takes a reader and an
optional mask for the first address only. SECONDARY names another instruction
counter for both status and summary. FRAME takes DEFINE-MACHINE-FRAME arguments."
  (destructuring-bind ((frames insns clock) (options load power) (read16 &optional mask) (label count))
      (list counters boot peek-be16 (or secondary '(nil nil)))
    `(progn
       (define-machine-counters :frames ,frames :insns ,insns :clock ,clock
                                :loaded ((,options) (rec-reset-if-any)))
       (defun machine-peek (address)
         (declare (type u32 address))
         (let ((a ,(if mask `(logand address ,mask) 'address)))
           (declare (type u32 a))
           (logior (ash (,read16 a) 16) (,read16 (wrap 32 (+ a 2))))))
       (defun machine-boot ()
         (,options)
         (let ((r (,load *opt-image*)))
           (when (= r 0) (,power))
           r))
       (defun machine-open ()
         ,video
         0)
       (define-machine-frame ,@frame)
       (defun machine-status ()
         (say 0 "ok frame " (udec ,frames) " insns " (udec ,insns)
              ,@(when secondary `(,(format nil " ~A " label) (udec ,count)))
              " pc " ,pc)
         nil)
       (defun machine-summary (real-us)
         (declare (type u64 real-us))
         (let ((virtual ,clock))
           (say 0 ,(format nil "run: ~A " instruction-label) (udec ,insns)
                ,@(when secondary `(,(format nil ", ~A " label) (udec ,count)))
                ", frames " (udec ,frames) ", pc " ,pc)
           (say-run-times virtual real-us ,frames ,insns)
           (rec-summary-if-any))
         nil))))

;; (define-machine-files "NAME" (EA ROOM) :before (FORM...) :image (LOAD ARG...) :streams (("--input" VAR MAX LOAD)...)
;;  :loaded (COUNT "words") :after (FORM...)): the MACHINE-BOOT of a machine whose program and input are files read whole.
;; BEFORE; IMAGE to EA (at most ROOM bytes) and (LOAD EA SIZE ARG...) -> a fmt- status; the file of each stream's option
;; that was given, at most MAX bytes, (LOAD EA SIZE); then the line "NAME: COUNT words loaded", and AFTER. The first that
;; fails is said and ends it.
(defmacro define-machine-files (name (ea room) &key before image streams loaded after)
  `(defun machine-boot ()
     ,@before
     (let ((r (with-path-arg (size *opt-image* ,ea ,room ,(format nil "~A: the image" name) " whole")
                (,(first image) ,ea size ,@(rest image)))))
       ,@(loop for (option var max load) in streams
               collect `(when (and (= r fmt-ok) (/= ,var arg-none))
                          (setq r (with-path-arg (size ,var ,ea ,max ,(format nil "~A: ~A" name option)
                                                       ,(format nil " (max ~D bytes)" max))
                                    (,load ,ea size)
                                    fmt-ok))))
       (when (= r fmt-ok)
         (say 1 ,(format nil "~A: " name) (udec ,(first loaded)) ,(format nil " ~A loaded" (second loaded)))
         ,@after)
       r)))

;; (define-machine-report "NAME" :line (ITEM...) :dump ((A START COUNT STEP) TEST ITEM)): what such a machine says of itself.
;; REGISTERS: "NAME: ", then SAY's ITEMs; MACHINE-STATUS: the slices and instructions, then that line; MACHINE-SUMMARY:
;; the instructions, the line, and unless START (an option's variable) is FFFFFFFFh "words" and ITEM for each of COUNT
;; addresses A, STEP apart from START, where TEST holds.
(defmacro define-machine-report (name &key line dump)
  `(progn
     (defun registers () (say 0 ,(format nil "~A: " name) ,@line) nil)
     (defun machine-status ()
       (say 0 "ok slice " (udec (machine-frames)) " insns " (udec (machine-insns)))
       (registers))
     (defun machine-summary (real-us)
       (declare (type u64 real-us) (ignorable real-us))
       (say 1 "run: instructions " (udec (machine-insns)))
       (registers)
       ,@(when dump
           (destructuring-bind ((a start count step) test item) dump
             `((unless (= ,start #xFFFFFFFF)
                 (say-on 0 "words")
                 (dotimes (i ,count)
                   (let ((,a (+ ,start (* i ,step))))
                     (declare (type u32 ,a))
                     (when ,test (say-on 0 " " ,item))))
                 (host-newline)))))
       nil)))

;;; ---- the run --------------------------------------------------------------------------------

(declaim (type u8 *window-closed*))
(defparameter *window-closed* 0 "1 once a look saw the window asked to close: the run loop's thread's own")

(defun window-look ()
  "read the window's events, on the thread that has the window now (MACHINE-WINDOW-ASK): the presenter pumps them,
   and the window state's ring has a close with its stamp (WINDOW-EVENTS) -> T once the window was asked to close: by
   its close button, or by the tests' hand (the setting PAD_LIVE)"
  (or (= (present:present-poll) 1) (= (window-events) 1) (/= *win-close-ns* 0) (= (host-hand-close) 1)))

(defun window-turn (frames)
  "the window's and the pads' share of a turn of the run loop, for a machine that has it done on the thread that
   draws (MACHINE-WINDOW-ASK), which has shown FRAMES: the pads' script and the tests' hand read the devices, some of
   which are the window's, and the title is the window's too -> WINDOW-LOOK's answer, for WINDOW-CLOSE-NOTE"
  (declare (type u64 frames))
  (let ((closed (window-look)))
    (host-pad-script-step frames)
    (title-step)
    closed))

(defun window-close-note ()
  "the run loop's thread hears that a look, its own or the drawing thread's, saw the window asked to close"
  (setq *window-closed* 1)
  nil)

(defun window-closed-p ()
  "T once the window was asked to close"
  (/= *window-closed* 0))

(defun limit-reached-p ()
  (or (and (/= *opt-frames* 0) (>= (machine-frames) *opt-frames*))
      (and (/= *opt-insns* 0) (>= (machine-insns) *opt-insns*))
      (window-closed-p)))

(defun run-insns-left (most)
  "the guest instructions the next machine-run may run: MOST at the most, and no more than --insns leaves. None once it
   is reached, and passed: what the machine ran beside the loop is counted when it comes to rest (MACHINE-REST), which may
   be after the loop looked at the limit"
  (declare (type u64 most))
  (let ((ran (machine-insns)))
    (declare (type u64 ran))
    (cond ((= *opt-insns* 0) most)
          ((>= ran *opt-insns*) 0)
          (t (min most (- *opt-insns* ran))))))

;;; ---- the watchdog --------------------------------------------------------------------------------
;;; A run that goes on with no new frame (its guest threads run, livelocked, and show nothing) says once, after
;;; --watchdog seconds of it, what every guest thread is doing (machine-stall-dump), and goes on; the summary
;;; says it fired. The seconds are those the guest ran (machine-run): the control mode's pauses and the
;;; pacer's sleeps do not count, and a guest that runs no instruction (stopped, or deadlocked) does not fire it.

(declaim (type u64 *wd-frames* *wd-insns* *wd-run-us* *wd-fired-frame* *wd-fired-insns*) (type u8 *wd-fired*))
(defparameter *wd-frames* 0 "the frames at the last new one")
(defparameter *wd-insns* 0 "the instructions run at the last new frame")
(defparameter *wd-run-us* 0 "microseconds of running since the last new frame")
;; one of the two changes with each turn of the loop: its sign of life for a host that watches it from another thread
;; (LV2's, tools/ctil/resolute/lv2/lv2.c)
(define-host-var *wd-frames* "run_frames")
(define-host-var *wd-run-us* "run_still_us")
(defparameter *wd-fired* 0 "1: the watchdog fired (once a run)")
(defparameter *wd-fired-frame* 0 "the frame it fired at")
(defparameter *wd-fired-insns* 0 "the instructions run with no new frame when it fired")

(defun watchdog-step (frames insns us)
  "a machine-run of US real microseconds ended at FRAMES and INSNS -> T when the watchdog fires now"
  (declare (type u64 frames insns us))
  (if (/= frames *wd-frames*)
      (progn (setq *wd-frames* frames *wd-insns* insns *wd-run-us* 0) nil)
      (progn
        (setq *wd-run-us* (wrap 64 (+ *wd-run-us* us)))
        (when (and (/= *opt-watchdog* 0) (= *wd-fired* 0) (> insns *wd-insns*)
                   (>= *wd-run-us* (wrap 64 (* *opt-watchdog* 1000000))))
          (setq *wd-fired* 1 *wd-fired-frame* frames *wd-fired-insns* (- insns *wd-insns*))
          t))))

(defun run-until (table frames)
  "the virtual time the next machine-run may run to. Deterministic, none; paced with the frame's table (TABLE 1),
   a frame just ended (the machine's frames are not FRAMES) waits for the next one's start in the table's one
   deadline wait (HOST-FRAME-WAIT), and a frame then runs at once to its end; a guest that shows no frame for
   *FRAME-AHEAD* is paced; without the table, PACE-WAIT keeps the virtual clock to real time, and a clock that is
   the host's own (MACHINE-CLOCK-HOST-P) is there by itself: none"
  (declare (type u32 table) (type u64 frames))
  (cond ((or (= *opt-deterministic* 1) (= *opt-unpaced* 1)) #xFFFFFFFFFFFFFFFF)
        ((and (= table 0) (machine-clock-host-p)) #xFFFFFFFFFFFFFFFF)
        ((= table 0) (pace-wait (machine-clock)) (pace-limit))
        ;; this wait shows the picture that waits for its vblank, on this thread: nobody draws beside it
        ((/= (machine-frames) frames) (machine-rest) (with-time-bucket-void (:wait) (host-frame-wait (pace-due (machine-clock)))) (frame-limit))
        (t (when (>= (machine-clock) (frame-limit))
             (pace-wait (wrap 64 (- (machine-clock) *frame-ahead*))))
           (frame-limit))))

(defconstant +control-tend-usec+ 20000) ; how long the control mode waits for a command, and a paused run, before it tends the window

(defun window-paused-p ()
  "T while what shows the window wants the machine to stand still (the menu's screen, docs/window.md)"
  (/= (logand (host-win-get 0 win-flags) win-paused) 0))

(defun run-paused ()
  "the machine is at rest: tend the window until it may go on, is asked to close, or the run is stopped"
  (say 0 "run: paused by the window's owner at frame " (udec (machine-frames)))
  (loop while (and (window-paused-p) (not (window-closed-p)) (= (host-stop-requested) 0))
        do (host-sleep-usec +control-tend-usec+)
           (when (window-look) (window-close-note)))
  (say 0 "run: the pause is over")
  nil)

(defun run-loop ()
  "run until a limit or the end, and bring the machine to rest -> the last stop code. A pause is a rest between two
   such runs, so the pacer and the frame's table start anew after it. RUN-TURNS says +RUN-GO+ for a limit or a pause
   alone, so with no limit reached it was a pause, also when that is over before the machine has come to rest"
  (loop
    (let ((stop (run-turns)))
      (machine-rest)
      (unless (and (= stop +run-go+) (not (limit-reached-p)))
        (return stop))
      (run-paused))))

(defun run-turns ()
  "the run loop's turns until a limit, a pause or the end -> the last stop code"
  (pace-reset (machine-clock))
  (let ((table (if (or (= *opt-deterministic* 1) (= *opt-unpaced* 1)) 0 (host-frame-on))) (frames (machine-frames)))
    (declare (type u32 table) (type u64 frames))
   (loop
    (when (/= (host-stop-requested) 0) (return +run-stopped+))
    (let ((asked (machine-window-ask)))
      (if asked
          ;; the thread that draws looks at what the window's state says; the events of a window that gives them to
          ;; its opener alone are still this thread's to take
          (when (= (host-win-get 0 win-taker) win-taker-opener) (host-win-pump))
          (when (window-look) (window-close-note)))
      (when (or (limit-reached-p) (window-paused-p)) (return +run-go+))
      (unless asked
        (host-pad-script-step (machine-frames))
        (title-step)))
    (let ((until (run-until table frames)))
      (setq frames (machine-frames))
      (let* ((t0 (host-real-usec)) (stop (machine-run until)))
        (declare (type u64 t0))
        (when (watchdog-step (machine-frames) (machine-insns) (wrap 64 (- (host-real-usec) t0)))
          (say 0 "run: watchdog: " (udec *opt-watchdog*) " s of running with no new frame, at frame "
               (udec *wd-fired-frame*) ", " (udec *wd-fired-insns*) " instructions run meanwhile; the guest's threads:")
          (when (machine-stall-dump)
            (say 0 "run: watchdog: the run goes on")))
        (unless (= stop +run-go+)
          (return stop)))))))

(defun run-audio-unpaced-p ()
  "T when host audio backpressure pacing must be disabled: --deterministic, --unpaced, or a machine
   whose virtual clock is already the host's real-time clock (MACHINE-CLOCK-HOST-P), where blocking
   in HOST-AUDIO-WAIT would stall host-thread scheduling."
  (or (= *opt-deterministic* 1) (= *opt-unpaced* 1) (machine-clock-host-p)))

(defun load-state ()
  "load the state file (host-state-load) -> 0 loaded, 1 none, negative an error (+STATE-REFUSED+: the machine's
   own check, after the file replaced its globals)"
  (machine-units-rest)
  (machine-before-load)
  (let ((r (machine-state-check (host-state-load))))
    (when (= r 0)
      (net-loaded)
      (machine-loaded)
      (aout-state-loaded (if (run-audio-unpaced-p) 1 0)))
    r))

(defun state-refused-p (what save)
  "T, after saying why, when WHAT (the control mode's save or load of a state, SAVE 1 or 0; --load-state is refused with
   the options, run-main) cannot be done in this run: its guest threads are host threads, whose places in their code a state does not
   hold; or the machine has a part that a state does not hold (MACHINE-STATE-LACKS-P)"
  (declare (type string what) (type u8 save))
  (if (machine-deterministic-p)
      (machine-state-lacks-p what save)
      (progn
        (format t "~A needs the deterministic scheduler, and this run's guest threads are host threads: run it with ~
                  --deterministic~%" what)
        t)))

(defun control-loop ()
  "commands from the platform until quit or the end of the run -> the last stop code. While it waits for one the
   window's events are read every +CONTROL-TEND-USEC+, so the window keeps answering its window manager (one that
   does not is offered to be terminated, SIGABRT); a close asked meanwhile ends the run, as a close during a run
   does. Each answer starts on a line of its own, whatever the guest printed last"
  (loop
    (when (/= (host-stop-requested) 0) (return +run-stopped+))
    (let ((ready (host-control-wait (machine-frames) +control-tend-usec+)))
      (when (window-look) (window-close-note))
      (when (window-closed-p)
        (host-fresh-line)
        (say 0 "run: the window was asked to close while the control mode waited for a command: the run ends at frame "
             (udec (machine-frames)))
        (return +run-go+))
      (when (= ready 1)
        (let ((code (host-control-read (machine-frames))))
          (unless (= code 1) (host-fresh-line))
          (case code
            (0 (return +run-go+))
            (1 (setq *opt-frames* (+ (machine-frames) (host-control-arg)))
               (let ((stop (run-loop)))
                 (host-fresh-line)
                 (unless (= stop +run-go+)
                   (when (= stop +run-exit+) (say 0 "ok the program ended"))
                   (return stop)))
               (say 0 "ok frame " (udec (machine-frames))))
            (2 (say 0 "ok"))
            (3 (when (shot-or-say "error: ")
                 (say 0 "ok shot kit-shot.ppm frame " (udec (machine-frames)))))
            (4 (machine-status))
            (6 (unless (state-refused-p "error: save" 1)
                 (let ((r (progn (machine-units-rest) (machine-before-save) (host-state-save))))
                   (if (= r 0)
                       (say 0 "ok saved frame " (udec (machine-frames)))
                       (say 0 "error: the state was not saved (" (dec r) ")")))))
            (7 (unless (state-refused-p "error: load" 0)
                 (let ((r (load-state)))
                   (cond ((= r 0) (say 0 "ok loaded frame " (udec (machine-frames))))
                         ((= r +state-refused+)
                          (say 0 "error: the state was not loaded (" (dec r) "): it replaced the machine's globals, so the run stops")
                          (return +run-fault+))
                         (t (say 0 "error: the state was not loaded (" (dec r) ")"))))))
            (8 (let ((r (machine-trace (+ (machine-frames) (host-control-arg)))))
                 (host-fresh-line)
                 (if (= r 0)
                     (say 0 "ok trace to frame " (udec (+ (machine-frames) (host-control-arg))))
                     (say 0 "error: no trace on this machine"))))
            (otherwise (say 0 "error: not a command"))))))))

(defmacro explore-refusal ()
  "why this kit's --explore has nothing to show: it has no recompiler for the main CPU that the explorer drives"
  `(option-error
     (host-write-string
       ,(format nil "--explore shows what the recompiler makes of the main CPU's code, and this kit has none: ~A"
                (cond ((and (rec-pairs) (member :interp (core::build-features)))
                       "it was built with -DXSPE_MACHINE_INTERP=ON")
                      ((rec-pairs)
                       "its recompiler translates through block.lisp's hooks, which the explorer does not drive yet (docs/run.md, \"Explore\")")
                      (t "the machine's CPU is interpreted on this host"))))))

;; Defined again by src/run/explore.lisp in a build with the explorer (docs/lisp.md): no direct calls.
(declaim (notinline explore-main))

(defun explore-main (arg)
  "--explore FILE (argument ARG) -> the exit status. src/run/explore.lisp defines it again in a build whose main
   CPU has the explorer; here it is refused (the command line's status)"
  (declare (type u32 arg) (ignorable arg))
  (explore-refusal)
  2)

(defmacro input-host-word ()
  "the build's input back end (XSPE_INPUT_HOST), as configure names it"
  (substitute #\_ #\- (string-downcase (symbol-name (hid-input-host)))))

(defun shared-options-check ()
  "the shared options that are given for nothing -> 0, or -1 after saying which"
  (cond ((and (= *opt-no-gpu* 1) (= (host-setting-given "PRESENT_DUMP") 1))
         (option-error
           (host-write-string "--dump-frames writes the frames the presenter shows, and --no-gpu opens none: no frame would be written"))
         -1)
        ((and (= *opt-fullscreen* 1) (or (= *opt-headless* 1) (= *opt-no-gpu* 1)))
         (option-error
           (host-write-string (if (= *opt-no-gpu* 1)
                                  "--fullscreen fills the screen with the presenter's window, and --no-gpu opens none"
                                  "--fullscreen fills the screen with the presenter's window, and --headless opens it offscreen")))
         -1)
        ((and (= *opt-fullscreen* 1) (build-case (:gpu-voodoo t) (:gpu-pica t) (t nil)))
         (option-error
           (host-write-string "--fullscreen is not supported on this GPU host (XSPE_GPU=voodoo or pica)"))
         -1)
        ((and (>= *opt-net* 2) (= *opt-deterministic* 1) (build-has :net-host))
         (option-error
           (format t "~A with --deterministic: the host's network is not deterministic (loop or off is)"
                     (if (= *opt-net* 2) "--net lan" "--net host")))
         -1)
        ((and (>= *opt-net* 2) (not (build-has :net-host)))
         (option-error
           (format t "~A is the host's network, and this build has none (-DXSPE_NET_HOST=auto puts it in a build): ~
                     loop or off" (if (= *opt-net* 2) "--net lan" "--net host")))
         -1)
        ((and (= (host-setting-given "INPUT_DEV") 1) (not (setting-is "INPUT_DEV" "none")) (not (build-has :input-evdev)))
         (option-error
           (format t "--input-dev takes device paths from the evdev input back end alone, and this build's is ~A: ~
                     none, the devices not read, is the one value it has here" (input-host-word)))
         -1)
        ((and (= *opt-control* 0) (= (host-setting-given "CONTROL_LOG") 1))
         (option-error
           (host-write-string "--control-log logs the control mode's pad commands, and --control is not given: nothing would be logged"))
         -1)
        ((/= (lang-check) 0) -1)
        (t 0)))

(defmacro maybe-present-conc-mode (mode)
  (let ((fn (and (find-package :pconc) (find-symbol "PCONC-MODE-FLAGS" :pconc))))
    (if (and fn (fboundp fn))
        `(,fn ,mode)
        mode)))

(defmacro maybe-present-set-astc-bc7 (v)
  (let ((fn (and (find-package :present) (find-symbol "PRESENT-SET-ASTC-BC7" :present))))
    (if (and fn (fboundp fn))
        `(,fn (wrap 32 ,v))
        nil)))

(defmacro machine-units-rest ()
  "before a state is saved or loaded, a shot, and the end: no unit of the machine's is under way on a host thread (src/core/unit.lisp)"
  (let ((rest (and (find-package :core) (find-symbol "UNITS-REST" :core))))
    (and rest (macro-function rest) `(,rest))))

(defmacro maybe-say-units-plan ()
  (let ((fn (and (find-package :sched) (find-symbol "SCHED-UNITS-SAY-PLAN" :sched))))
    (if (and fn (fboundp fn))
        `(,fn)
        nil)))

(defmacro maybe-nvn-set-unpaced (v)
  (let ((fn (and (find-package :sys.nx.nvn) (find-symbol "NVN-SET-UNPACED" :sys.nx.nvn))))
    (if (and fn (fboundp fn))
        `(,fn ,v)
        nil)))

(declaim (notinline present::pixel-pictures-say))
(defun present::pixel-pictures-say ()
  "who made the machine's pictures, the graphics chip or the processor: src/present/pixelpicture.lisp defines it again"
  (when (/= lib:*picture-check* 0)
    (say 0 "--picture-check " (udec lib:*picture-check*) ": this binary makes no picture from its machine's rules, so none was compared"))
  nil)

(defun run-main ()
  "the binary: the command line, boot, the presenter, a state, the run, the summary -> the exit status"
  (unless (= (parse-args) 0)
    (return-from run-main 2))
  (when (= *opt-help* 1)
    (format t "usage: kit [options] IMAGE~%")
    (say-build)
    (usage)
    (counter-say-help)
    (return-from run-main 0))
  (unless (= *opt-explore* arg-none)
    (unless (= *opt-image* arg-none)
      (option-error (host-write-string "--explore FILE runs no game, and was given the IMAGE '")
                    (say-arg *opt-image*)
                    (host-write-string "'"))
      (return-from run-main 2))
    (return-from run-main (explore-main *opt-explore*)))
  (when (and (= *opt-image* arg-none) (not (machine-image-optional-p)))
    (option-error (host-write-string "no IMAGE given (kit [options] IMAGE)"))
    (return-from run-main 2))
  (unless (= (machine-needed-check) 0)
    (return-from run-main 2))
  (unless (= (shared-options-check) 0)
    (return-from run-main 2))
  (unless (= (machine-options-check) 0)
    (return-from run-main 2))
  (when (and (= (host-state-given) 1) (not (machine-deterministic-p)))
    (option-error
      (format t "--load-state needs the deterministic scheduler, and this run's guest threads are host threads: run ~
                it with --deterministic"))
    (return-from run-main 2))
  (when (and (= (host-state-given) 1) (machine-state-lacks-p "--load-state" 0))
    (return-from run-main 2))
  ;; a deterministic run starts from an empty file system (the maintainer's answer D (a)): what an earlier
  ;; run saved there (a game's save data) would take it another way; a root given (--fs-root)
  ;; is kept
  (when (and (= *opt-deterministic* 1) (= (host-setting-given "FS_ROOT") 0))
    (unless (= (host-setting-fresh-dir "FS_ROOT") 0)
      (option-error (host-write-string "--deterministic: no fresh file system root could be made: give one with --fs-root"))
      (return-from run-main 2)))
  ;; and nobody else writes there while it runs: a root is a deterministic run's alone, or any number of others'
  (unless (= (host-fs-root-hold (if (= *opt-deterministic* 1) 1 0)) 0)
    (option-error
      (host-write-string "the file system root (--fs-root) is in use by another run")
      (host-write-string (if (= *opt-deterministic* 1)
                             ", whose writes would take a --deterministic one another way: give this run a root of its own"
                             ", a --deterministic one, which these writes would take another way: give this run a root of its own")))
    (return-from run-main 2))
  ;; the host's input devices are read unless the run says none: a deterministic run too, which may be played
  (when (setting-is "INPUT_DEV" "none")
    (host-hid-devices 0))
  (rec-set-enabled)
  (aout-set-unpaced (if (run-audio-unpaced-p) 1 0))
  (maybe-nvn-set-unpaced (if (= *opt-unpaced* 1) 1 0))
  (unless (= (counter-init) 0)
    (return-from run-main 2))
  (setq *net-mode* (net-mode-of-word *opt-net*))
  (when (>= *opt-log* 1)
    (say-run-mode)
    (say-net-mode)
    (say-input-mode))
  (let ((r (machine-boot)))
    (unless (= r 0)
      (say-boot-error r)
      (return-from run-main 1)))
  ;; Re-apply after machine-boot once apply-options has finalized host-clock / scheduler mode
  (aout-set-unpaced (if (run-audio-unpaced-p) 1 0))
  (unless (= *opt-no-gpu* 1)
    (maybe-present-set-astc-bc7 *opt-astc-bc7*)
    (let* ((size (machine-size))
           (base-mode
             ;; a window full screen (4), or of the user's size (8), not the mode's;
             ;; the upload buffer never read back (16); a deterministic run (32);
             ;; pconc adds bit 64 (no async submit) / bit 128 (no async PSO) from core:concplan
             (logior (if (= *opt-headless* 1) 2 0) (if (= *opt-fullscreen* 1) 4 0)
                     (if (or (/= *opt-width* 0) (/= *opt-height* 0)) 8 0)
                     (if (machine-upload-write-only-p) 16 0)
                     (if (= *opt-deterministic* 1) 32 0)))
           (r (present:present-open (if (= *opt-width* 0) (ldb (byte 16 0) size) *opt-width*)
                                    (if (= *opt-height* 0) (ldb (byte 16 16) size) *opt-height*)
                                    (maybe-present-conc-mode base-mode))))
      (cond ((= r 0)
             (window-follow-init (if (and (= *opt-headless* 0) (= *opt-fullscreen* 0)
                                          (= *opt-width* 0) (= *opt-height* 0)
                                          (= *opt-deterministic* 0))
                                     1 0))
             (cond ((= *opt-touch-overlay* 1) (kit-touch-set-mode 2))
                   ((or (= (host-win-get 0 win-host) win-host-android)
                        (= (host-win-get 0 win-host) win-host-menu))
                    (kit-touch-set-mode 1)))
             (title-reset) (machine-open))
            ((= r -5)
             (say 0 "run: refused: a display is there and this binary has no window, built without SDL3 "
                  "(XSPE_WITH_SDL3=OFF, or SDL3 not found); give --headless or --no-gpu, or build it with SDL3")
             (return-from run-main 2))
            ;; the menu waits for this run's picture: a machine that runs on unseen is what its user cannot tell
            ;; from a hang (the window has said why)
            ((= (host-win-get 0 win-host) win-host-menu)
             (say 0 "run: refused: no presenter (" (dec r) ") on the menu's screen: the picture would not be seen; "
                  "give --headless to run without one")
             (return-from run-main 2))
            (t (say 0 "run: no presenter (" (dec r) "): frames are not shown")))))
  (when (>= *opt-log* 1)
    (maybe-say-units-plan))
  (let ((r (load-state)))
    (cond ((= r 0) (say 1 "run: state loaded at frame " (udec (machine-frames))))
          ((< r 0)
           (say 0 "run: the state was not loaded (" (dec r) ")")
           (present:present-close)
           (return-from run-main 1))))
  (time-buckets-start)
  (let* ((v0 (machine-clock))
         (t0 (host-real-usec))
         (stop (if (= *opt-control* 1) (control-loop) (run-loop)))
         (real (wrap 64 (- (host-real-usec) t0))))
    (time-buckets-finish)
    (when (= stop +run-exit+) (say 1 "run: the program ended"))
    ;; a close the presenter's pump saw first is still in the window's ring, its stamp unread
    (when (or (= (window-events) 1) (/= *win-close-ns* 0)) (window-close-note))
    ;; the control mode says its own close
    (when (and (= *opt-control* 0) (= stop +run-go+) (window-closed-p))
      (say 0 "run: the window was asked to close: the run ends at frame " (udec (machine-frames))))
    ;; the window's close, from the window system's stamp of it to here: how long the run took to stop
    (unless (= *win-close-ns* 0)
      (say 1 "run: the window was closed, " (udec (floor (wrap 64 (- (host-win-now) *win-close-ns*)) 1000))
           " us before the run stopped"))
    (when (= stop +run-stopped+) (say 0 "run: stopped by signal " (dec (host-stop-requested))))
    ;; what follows reads what they work on, and closes the presenter
    (machine-units-rest)
    (machine-summary real)
    (rec-kept-end)
    (counter-say-summary)
    (counter-say-table)
    ;; the host's network: its calls, on `lan' and `host' (none on `loop' and `off': tests/run, net_quiet)
    (when (or (>= *net-mode* +net-mode-lan+) (/= *net-host-calls* 0))
      (say 0 "run: host network calls " (udec *net-host-calls*)))
    (unless (= *wd-fired* 0)
      (say 0 "run: the watchdog fired at frame " (udec *wd-fired-frame*) ": " (udec *opt-watchdog*)
           " s of running with no new frame (--watchdog), " (udec *wd-fired-insns*) " instructions run meanwhile"))
    ;; the control mode waits for its commands in real time, which no machine time stands for
    (when (and (= *opt-deterministic* 0) (= *opt-unpaced* 0) (= *opt-control* 0))
      (say-pace (wrap 64 (- (machine-clock) v0)) real))
    (time-buckets-summary)
    (unless (= *opt-peek* 0)
      (dotimes (i 64)
        (let ((a (wrap 32 (+ *opt-peek* (* 4 i)))))
          (say 0 "peek " (hex a 8) " " (hex (machine-peek a) 8)))))
    (when (and (= *opt-shot* 1) (shot-or-say "run: "))
      (say 0 "run: shot kit-shot.ppm"))
    (present::pixel-pictures-say)
    (present:present-close)
    (cond ((= stop +run-fault+) 3)
          ((= stop +run-stopped+) (+ 128 (host-stop-requested)))   ; as the signal's default would
          ((= stop +run-exit+) (machine-exit-status))
          (t 0))))

(defun say-boot-error (code)
  "say why *OPT-IMAGE* did not boot: the IMAGE argument, status CODE and its reason when known"
  (declare (type s32 code))
  (when (>= *fmt-verbose* 0)
    (host-write-string "run: ")
    (say-arg *opt-image*)
    (format t " did not boot: ~D" code)
    (when (fmt-error-known-p code)
      (host-write-string ", ")
      (say-fmt-error code))
    (host-newline))
  nil)

(defun shot-or-say (prefix)
  "the shown frame to kit-shot.ppm -> T, or NIL after saying (PREFIX first) why no file was written"
  (declare (type string prefix))
  (machine-units-rest)
  (let ((r (present:present-shot "kit-shot.ppm")))
    (cond ((= r 0) t)
          ((= *opt-no-gpu* 1)
           (format t "~Ashot kit-shot.ppm not written: --no-gpu, so no presenter holds a frame~%" prefix)
           nil)
          (t
           (host-write-string prefix)
           (host-write-string "shot kit-shot.ppm not written: ")
           (host-write-string (cond ((= r -1) "no presenter is open")
                                    ((= *opt-headless* 0)
                                     "the presenter's read-back failed (windowed mode has no offscreen read-back; give --headless)")
                                    (t "the presenter's read-back failed")))
           (host-write-string " (")
           (host-write-dec r)
           (host-write-string ")")
           (host-newline)
           nil))))

(defun say-pace (virtual real)
  "a paced run's line: whether the machine kept up with real time (its VIRTUAL microseconds at least 98% of the
   REAL ones it took), both times, and when it fell behind, the fraction of real speed it ran at"
  (declare (type u64 virtual real))
  (let ((kept (>= (* virtual 100) (* real 98))))
    (host-write-string (if kept "run: paced, kept up with real time: virtual " "run: paced, fell behind real time: virtual "))
    (say-hundredths (ratio100 virtual 1000000))
    (host-write-string " s in real ")
    (say-hundredths (ratio100 real 1000000))
    (host-write-string " s")
    (unless kept
      (host-write-string ", ")
      (say-hundredths (ratio100 virtual real))
      (host-write-string " of real speed"))
    (host-newline))
  nil)

;; the binary's entry: in the machine's main.lisp, after its hooks
(defmacro define-machine-entry ()
  `(define-entry main "main" ()
     (host-exit-status (run-main))
     nil))

;;; ---- for the machines' summaries ---------------------------------------------------------------

;; a machine whose guest has a recompiler (src/rec, docs/rec.md): its counts for the summary, and its blocks dropped
;; (a state loaded, the guest's code changed). Each expands where the machine uses it, after src/rec: to nothing
;; in a build without it. A block's run is counted in the host thread's counters, which REC-ENTERED, REC-RAN
;; and REC-RAN-NATIVE read (a guest of define-rec-guest, A64's, counts there only).
(defmacro rec-say-summary ()
  (let* ((p (find-package :rec))
         (ran (and p (find-symbol "REC-RAN" p))))
    (when (and ran (fboundp ran))
      (flet ((s (n) (find-symbol n p)))
        (let ((top (find-symbol "REC-SAY-INTERP-TOP10" p)))
          `(progn
             (say 1 "run: blocks " (udec ,(s "*REC-BLOCKS*")) ", entered " (udec (,(s "REC-ENTERED")))
                  ", native " (udec ,(s "*REC-NATIVE*")) ", interpreted " (udec ,(s "*REC-FALLBACK*")))
             (say 1 "run: instructions in blocks " (udec (,(s "REC-RAN"))) ", native " (udec (,(s "REC-RAN-NATIVE"))))
             ,@(when (and top (fboundp top))
                 `((when (>= *fmt-verbose* 1) (,top))))))))))

(defmacro rec-reset-if-any ()
  (let* ((p (find-package :rec))
         (rst (and p (find-symbol "REC-RESET" p))))
    (when (and rst (fboundp rst)) `(,rst))))

(defun ratio100 (n d)
  "N / D with two decimals, as hundredths"
  (declare (type u64 n d))
  (if (= d 0) 0 (floor (* n 100) d)))

(defun say-hundredths (x)
  (declare (type u64 x))
  (format t "~D.~D~D" (floor x 100) (floor (mod x 100) 10) (mod x 10)))

(defun say-run-times (virtual real frames insns)
  "the summary's line of times: the machine's VIRTUAL and the REAL microseconds the run took, the FRAMES a second
   in each, and the INSNS a real microsecond (millions a second)"
  (declare (type u64 virtual real frames insns))
  (host-write-string "run: virtual ")
  (say-hundredths (ratio100 virtual 1000000))
  (host-write-string " s, real ")
  (say-hundredths (ratio100 real 1000000))
  (host-write-string " s; fps emulated ")
  (say-hundredths (ratio100 (* frames 1000000) virtual))
  (host-write-string ", real ")
  (say-hundredths (ratio100 (* frames 1000000) real))
  (format t "; ~D M instructions/s~%" (if (= real 0) 0 (floor insns real)))
  nil)
