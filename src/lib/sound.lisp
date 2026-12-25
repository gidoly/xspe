;;;; sound.lisp - a machine's sound output, declared: its chips, their clocks, the mix and the frames (DEFINE-MACHINE-SOUND).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What is true of a chip on every board stands in its own file (DEFSOUNDCHIP, src/core/soundchip.lisp).
;;;; A machine says which chips it has and what clocks them:
;;;;
;;;;   (define-machine-sound PREFIX
;;;;     (:clock HZ)                   ; what ADVANCE counts. (:clock HZ (COND HZ2)): HZ2 while COND holds (a region's crystal).
;;;;     (:chips (NAME CHIP KEY...) ...)
;;;;     (:frames RATE [:at NAME])     ; RATE frames a second for the host, 48000. :at NAME: they are taken at that chip's steps,
;;;;                                   ; else at the machine's clock
;;;;     (:mix [:saturate] SOURCE...)  ; NAME, or (NAME :shift N) for its level times 2^N, floored; without it: every chip,
;;;;                                   ; with it each of them once. :saturate, also alone, keeps the sum to 16 bits
;;;;     (:full LEVEL [BIAS])          ; the level that is 1.0 for the host, and what is added after the division (0.0)
;;;;     (:power-on FORM ...)          ; what a power-on does after the chips' resets
;;;;     (:tick NAME))                 ; also makes (NAME), which is (PREFIX-ADVANCE 1)
;;;;
;;;; A chip's clock is one of
;;;;
;;;;   :div N          its input is the machine's clock over N; without any of these: the machine's clock
;;;;   :hz HZ          its input has a crystal of its own, a number or a constant form. A step that is a whole number of the
;;;;                   machine's clocks is counted, another is the fraction, in whole Hz
;;;;   :every N        a step every N of the machine's clocks, where the emulated board departs from HZ
;;;;   :with :frame    a step before each frame, where nobody has said what clocks it
;;;;
;;;; and there are two sources without a chip: (NAME :level FORM), a bit or a DAC that a register holds, and (NAME :voice VOICE),
;;;; a voice of the board itself (DEFVOICE), whose clock is the frames.
;;;;
;;;; gives (PREFIX-POWER-ON) and (PREFIX-ADVANCE CLOCKS), and the machine's *AUDIO-ON* (0: nothing goes to the host),
;;;; *AUDIO-SAMPLES* and *AUDIO-NONZERO* (frames made, and those that were not silent).
;;;;
;;;; A machine that mixes by itself and only has samples to give away says what they are:
;;;;
;;;;   (define-sound-out NAME (:rate HZ [PER]) (:full LEVEL))
;;;;
;;;; gives (NAME LEFT RIGHT), called with each sample, HZ / PER a second (forms, read at each sample: a rate that a register
;;;; changes), LEVEL being 1.0 for the host; and (NAME-RESET). A frame takes the last sample that is there.
;;;;
;;;; The order in one ADVANCE: each chip but the one of :at runs up to the new time, in the order of :chips; then that chip,
;;;; and at each of its steps the frames that are due. Without :at the frames come last, all from where the chips stand at the
;;;; end of the call: a caller that advances by many frames at once hears only that.

(in-package :lib)

;;; ---- the frames ---------------------------------------------------------------------------------------

(defconstant +sound-block-frames+ 256 "stereo f32 frames per host audio block")
(defconstant +sound-block-bytes+ 2048 "bytes per 256-frame stereo f32 block")
(defconstant +sound-blocks+ 16 "staging blocks in the multi-buffer pool when :sched + :threads-host are active")

(declaim (type u32 *sound-block* *sound-at*) (type u64 *sound-periods*))
(defparameter *sound-block* 0 "256 stereo f32 frames in staging memory, big-endian (or base of 16-block pool); 0 before the first, 1 when there was no room")
(defparameter *sound-at* 0 "the frames in it")
(defparameter *sound-periods* 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sound-stream-available-p ()
    "T when :SCHED, CORE:DEFUNIT, SCHED:DEFINE-UNIT-STREAM, and :THREADS-HOST are all present."
    (let* ((sched (find-package :sched))
           (def-stm (and sched (find-symbol "DEFINE-UNIT-STREAM" sched)))
           (def-u (find-symbol "DEFUNIT" :core)))
      (and def-stm (fboundp def-stm)
           def-u (fboundp def-u)
           (member :threads-host (core::build-features))
           t))))

(defmacro define-sound-stream ()
  "When :SCHED + CORE:DEFUNIT + SCHED:DEFINE-UNIT-STREAM + :THREADS-HOST are present, declare the
   LIB-SOUND-OUT :stream unit (16 x 2048-byte staging pool, batch 4, :role :io-wait) and route
   SOUND-FRAME / SOUND-FRAMES-RESTART through it. Expands to NIL on non-:sched / non-:threads-host builds."
  (when (sound-stream-available-p)
    (let* ((sched (find-package :sched))
           (def-stm (find-symbol "DEFINE-UNIT-STREAM" sched))
           (def-u (find-symbol "DEFUNIT" :core)))
      `(progn
         (declaim (type u32 *sound-slot* *sound-queued*))
         (defparameter *sound-slot* 0 "current block index in the 16-block staging pool")
         (defparameter *sound-queued* 0 "staging blocks pushed since last sync (ring-reuse guard)")
         (defun sound-flush-block (ea period)
           "flush one completed 256-frame stereo f32 staging block to the host audio sink"
           (declare (type u64 ea period))
           (host-audio-block 0 (wrap 32 ea) 2 #x3F800000)
           (host-audio-period period)
           nil)
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (let ((*package* (find-package :lib)))
             (funcall (find-symbol "UNIT-DECLARE" :core) 'lib-sound-out
                      '(:body sound-flush-block :items 16 :batch 4 :arity 2
                        :role :io-wait :work-ns 35000 :switches 1
                        :writes (pcm)
                        :syncs ((audio-period :wait-ns 12000 :late-weight 3))))))
         (,def-stm lib-sound-out)
         (defun sound-stream-sync ()
           "drain all in-flight sound blocks and reset the ring-reuse counter"
           (lib-sound-out-sync)
           (setq *sound-queued* 0)
           nil)
         (defun sound-frame (left right)
           "one 48 kHz frame to the host, each side an f32 of -1 to 1, in blocks of 256 over a 16-block staging pool"
           (declare (type single-float left right))
           (when (= *sound-block* 0)
             (setq *sound-block* (stage-alloc (* +sound-blocks+ +sound-block-bytes+))
                   *sound-slot* 0
                   *sound-queued* 0)
             (when (= *sound-block* 0)
               (setq *sound-block* 1)            ; no address: so it is asked for once, and said once
               (say 0 "sound: the staging area is full, no sound is heard")))
           (when (> *sound-block* 1)
             (when (and (= *sound-at* 0) (>= *sound-queued* +sound-blocks+))
               (lib-sound-out-sync)
               (setq *sound-queued* 0))
             (let* ((base (+ *sound-block* (* *sound-slot* +sound-block-bytes+)))
                    (ea (+ base (* 8 *sound-at*))))
               (declare (type u32 base ea))
               (mem-write 32 ea (f32-bits left))
               (mem-write 32 (+ ea 4) (f32-bits right))
               (setq *sound-at* (+ *sound-at* 1))
               (when (>= *sound-at* +sound-block-frames+)
                 (let ((ea64 base)
                       (per *sound-periods*))
                   (declare (type u64 ea64 per))
                   (setq *sound-periods* (+ *sound-periods* 1)
                         *sound-at* 0
                         *sound-slot* (logand (+ *sound-slot* 1) (- +sound-blocks+ 1))
                         *sound-queued* (+ *sound-queued* 1))
                   (lib-sound-out-push ea64 per)))))
           nil)
         (defun sound-frames-restart ()
           (lib-sound-out-sync)
           (setq *sound-at* 0 *sound-slot* 0 *sound-queued* 0 *sound-periods* 0)
           nil)))))

(defmacro %sound-init-frames ()
  (if (sound-stream-available-p)
      '(define-sound-stream)
      '(progn
         (defun sound-stream-sync () nil)
         (defun sound-frame (left right)
           "one 48 kHz frame to the host, each side an f32 of -1 to 1, in blocks of 256; none without a block"
           (declare (type single-float left right))
           (when (= *sound-block* 0)
             (setq *sound-block* (stage-alloc +sound-block-bytes+))
             (when (= *sound-block* 0)
               (setq *sound-block* 1)            ; no address: so it is asked for once, and said once
               (say 0 "sound: the staging area is full, no sound is heard")))
           (when (> *sound-block* 1)
             (let ((ea (+ *sound-block* (* 8 *sound-at*))))
               (declare (type u32 ea))
               (mem-write 32 ea (f32-bits left))
               (mem-write 32 (+ ea 4) (f32-bits right)))
             (setq *sound-at* (+ *sound-at* 1))
             (when (>= *sound-at* +sound-block-frames+)
               (host-audio-block 0 *sound-block* 2 #x3F800000)
               (host-audio-period *sound-periods*)
               (setq *sound-periods* (+ *sound-periods* 1) *sound-at* 0)))
           nil)
         (defun sound-frames-restart ()
           (setq *sound-at* 0 *sound-periods* 0)
           nil))))

(declaim (notinline sound-frame sound-frames-restart sound-stream-sync))
(%sound-init-frames)

;;; ---- the machine --------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sound-choice (values conds)
    "the first of VALUES, or the one after it whose condition holds: a constant when they are all equal"
    (if (every (lambda (v) (eql v (first values))) values)
        (first values)
        `(cond ,@(mapcar #'list conds (rest values)) (t ,(first values)))))

  (defun sound-due (var add limit body)
    "BODY as often as VAR, with ADD more, holds LIMIT"
    `((setq ,var (+ ,var ,add))
      (loop while (>= ,var ,limit) do (setq ,var (- ,var ,limit)) ,@body)))

  (defun sound-sum (mix sources side saturate)
    "the levels that MIX names, of SIDE, added"
    (let ((terms (mapcar (lambda (m)
                           (let* ((shift (if (consp m) (getf (rest m) :shift) 0))
                                  (out (rest (assoc (if (consp m) (first m) m) sources)))
                                  (level `(the s32 ,(if (= side 0) (first out) (first (last out))))))
                             (if (= shift 0) level `(ash ,level ,shift))))
                         mix)))
      (let ((sum (if (rest terms) `(+ ,@terms) (first terms))))
        (if saturate `(max -32768 (min 32767 ,sum)) sum)))))

(defmacro define-sound-out (name &rest clauses)
  (let ((who (format nil "DEFINE-SOUND-OUT ~A" name)) (phase (intern (format nil "*~A-PHASE*" (symbol-name name)) *package*))
        (rate (rest (assoc :rate clauses))) (full (second (assoc :full clauses))))
    (dolist (c clauses)
      (unless (and (consp c) (member (first c) '(:rate :full))) (error "~A: ~S is no clause of it" who c))
      (when (/= 1 (count (first c) clauses :key #'first)) (error "~A: ~S is there twice" who (first c)))
      (when (> (length c) (if (eq (first c) :rate) 3 2)) (error "~A: ~S says too much" who c)))
    (unless (and rate full) (error "~A: (:rate HZ [PER]) and (:full LEVEL) are needed" who))
    (dolist (r rate) (when (constantp r) (sound-number who r)))
    (let* ((full (float (sound-number who full) 1.0))
           (frame `((sound-frame (/ (float left 1.0) ,full) (/ (float right 1.0) ,full))))
           (straight (and (null (rest rate)) (constantp (first rate)) (= (sound-number who (first rate)) 48000))))
      `(progn
         ,@(unless straight `((declaim (type u64 ,phase)) (defparameter ,phase 0)))
         (defun ,(intern (format nil "~A-RESET" (symbol-name name)) *package*) ()
           ,@(unless straight `((setq ,phase 0)))
           (sound-frames-restart))
         (defun ,name (left right)
           (declare (type s32 left right))
           ,@(if straight
                 frame
                 (sound-due phase (if (rest rate) `(* 48000 (the u64 ,(second rate))) 48000) (first rate) frame))
           nil)))))

(defmacro define-machine-sound (prefix &rest clauses)
  (let ((who (format nil "DEFINE-MACHINE-SOUND ~A" prefix))
        (state nil) (resets nil) (runs nil) (withs nil) (sources nil) (paced nil) (levels nil))
    (dolist (c clauses)
      (unless (and (consp c) (member (first c) '(:clock :chips :frames :mix :full :power-on :tick)))
        (error "~A: ~S is no clause of it" who c))
      (when (/= 1 (count (first c) clauses :key #'first)) (error "~A: ~S is there twice" who (first c)))
      (unless (case (first c)
                (:clock (every (lambda (h) (and (consp h) (= (length h) 2))) (cddr c)))
                (:full (and (<= (length c) 3) (every #'numberp (cddr c))))
                (:tick (and (= (length c) 2) (second c) (symbolp (second c))))
                (t (rest c)))
        (error "~A: ~S has too much, too little or what cannot stand there" who c)))
    (flet ((clause (key) (rest (assoc key clauses)))
           (needed (key) (or (rest (assoc key clauses)) (error "~A: ~S is missing" who key)))
           (whole-of (entry key) (let ((n (getf (cddr entry) key))) (when n (sound-count (format nil "~A, ~A" who (first entry)) n))))
           (name (fmt &rest args) (intern (string-upcase (apply #'format nil fmt args)) *package*)))
      (let* ((clock (needed :clock))
             (hzs (cons (sound-number who (first clock))
                        (mapcar (lambda (c) (sound-number who (second c))) (rest clock))))
             (conds (mapcar #'first (rest clock)))
             (hz (sound-choice hzs conds))
             (frames (needed :frames))
             (at (getf (rest frames) :at))
             (rate (sound-number who (first frames)))
             (full (float (sound-number who (first (needed :full))) 1.0))
             (bias (or (second (needed :full)) 0.0))
             (phase (name "*SOUND-PHASE*")) (on (name "*AUDIO-ON*"))
             (made (name "*AUDIO-SAMPLES*")) (heard (name "*AUDIO-NONZERO*"))
             (advance (name "~A-ADVANCE" prefix)) (frame (name "~A-FRAME" prefix)))
        (sound-words who '(:at) (rest frames))
        (when (and at (not (assoc at (needed :chips)))) (error "~A: frames at ~S, which is no chip of it" who at))
        (dolist (entry (needed :chips))
          (when (/= 1 (count (first entry) (needed :chips) :key #'first))
            (error "~A: two chips are named ~S" who (first entry)))
          (if (member (second entry) '(:level :voice))
              (progn
                (unless (and (= (length entry) 3) (not (eq (first entry) at)))
                  (error "~A: ~S is no chip and has no clock" who (first entry)))
                (if (eq (second entry) :level)
                    (push (list (first entry) (third entry)) sources)
                    (let ((level (name "~A-LEVEL" (first entry))))
                      (push level levels)
                      (push (list (first entry) level) sources)
                      (setq withs (append withs (voice-sound (third entry) level))))))
              (let* ((props (cddr entry)) (c (sound-chip (second entry))) (step (getf c :step)) (paces (eq (first entry) at))
                     (every-n (whole-of entry :every)) (div (or (whole-of entry :div) 1))
                     (var (name "*~A-CLOCKS*" (first entry))) (run nil))
                (sound-words (format nil "~A, ~A" who (first entry)) '(:hz :div :every :with) props)
                (when (> (length props) 2) (error "~A: ~S has more than one clock" who (first entry)))
                (push (cons (first entry) (getf c :out)) sources)
                (when (getf c :reset) (push (getf c :reset) resets))
                (cond
                  ((getf props :with)
                   (unless (eq (getf props :with) :frame)
                     (error "~A: ~S goes :with ~S, and :frame is all there is" who (first entry) (getf props :with)))
                   (when (or paces at)
                     (error "~A: ~S goes :with :frame, where the frames have a clock of their own" who (first entry)))
                   (setq withs (append withs (list step))))
                  (t
                   ;; a step is every P/Q of the machine's clocks
                   (let* ((q (if (getf props :hz) (sound-number who (getf props :hz)) 1))
                          (ps (mapcar (lambda (h) (or every-n (* (getf c :divider) (if (getf props :hz) h div)))) hzs))
                          (wholes (mapcar (lambda (h p) (floor (+ (* 2 h q) p) (* 2 p))) hzs ps))
                          (whole (sound-choice wholes conds))
                          (body (cons step (when paces
                                             (push `(,phase u64) state)
                                             (sound-due phase rate whole `((,frame)))))))
                     (when (member 0 wholes) (error "~A: ~S would step less than once in two seconds" who (first entry)))
                     (cond ((every (lambda (p) (= p q)) ps) (setq run `((dotimes (i clocks) ,@body))))
                           ((every (lambda (p) (= (mod p q) 0)) ps)
                            (push `(,var u32) state)
                            (setq run (sound-due var 'clocks (sound-choice (mapcar (lambda (p) (floor p q)) ps) conds) body)))
                           (t (push `(,var u64) state)
                              (setq run (sound-due var `(* (the u64 clocks) ,whole) hz body)))))))
                (if paces (setq paced run) (setq runs (append runs run))))))
        (unless at
          (push `(,phase u64) state)
          (setq paced (sound-due phase `(* (the u64 clocks) ,rate) hz `((,frame)))))
        (setq state (reverse state) sources (reverse sources) resets (reverse resets))
        (let* ((saturate (eq (first (clause :mix)) :saturate))
               (mix (or (if saturate (rest (clause :mix)) (clause :mix)) (mapcar #'first sources)))
               (stereo (some #'cddr sources)))
          (dolist (m mix)
            (unless (assoc (if (consp m) (first m) m) sources)
              (error "~A: ~S in :mix is none of ~{~S~^ ~}" who m (mapcar #'first sources)))
            (when (consp m)
              (sound-words who '(:shift) (rest m))
              (unless (integerp (getf (rest m) :shift 0)) (error "~A: the shift of ~S in :mix is no whole number" who m))))
          (dolist (s sources)
            (unless (= 1 (count (first s) mix :key (lambda (m) (if (consp m) (first m) m))))
              (error "~A: :mix has to name each chip once, ~S too" who (first s))))
          (flet ((f32 (v) (let ((x `(/ (float ,v 1.0) ,full))) (if (= bias 0.0) x `(+ ,x ,(float bias 1.0))))))
            `(progn
               (declaim (type u8 ,on) (type u64 ,made ,heard)
                        ,@(mapcar (lambda (s) `(type ,(second s) ,(first s))) state))
               (defparameter ,on 1)
               (defparameter ,made 0)
               (defparameter ,heard 0)
               ,@(mapcar (lambda (s) `(defparameter ,(first s) 0)) state)
               (defun ,(name "~A-POWER-ON" prefix) ()
                 ,@resets
                 (sound-frames-restart)
                 (setq ,@(mapcan (lambda (s) (list (first s) 0)) state) ,made 0 ,heard 0)
                 ,@(clause :power-on)
                 nil)
               (defun ,frame ()
                 (let ,(mapcar (lambda (l) (list l 0)) levels)
                   ,@(when levels `((declare (type s32 ,@levels))))
                   ,@withs
                   (let ((left ,(sound-sum mix sources 0 saturate))
                         ,@(when stereo `((right ,(sound-sum mix sources 1 saturate)))))
                     (declare (type s32 left ,@(when stereo '(right))))
                     (setq ,made (+ ,made 1))
                     (when ,(if stereo `(or (/= left 0) (/= right 0)) `(/= left 0))
                       (setq ,heard (+ ,heard 1)))
                     (when (= ,on 1)
                       (sound-frame ,(f32 'left) ,(f32 (if stereo 'right 'left))))))
                 nil)
               (defun ,advance (clocks)
                 (declare (type u32 clocks))
                 ,@runs
                 ,@paced
                 nil)
               ,@(when (clause :tick)
                   `((defun ,(first (clause :tick)) () (,advance 1)))))))))))
