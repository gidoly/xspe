;;;; soundchip.lisp - what is true of a sound chip on every board that has it, said once in the chip's file (DEFSOUNDCHIP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defsoundchip sn76489 :divider 16 :reset (sn-reset) :step (sn-step) :out ((sn-sample)))
;;;;
;;;;   :divider N      input clocks from one step to the next
;;;;   :reset FORM, :step FORM
;;;;   :out (LEVEL)    or (LEFT RIGHT): the signed levels that it gives now
;;;;
;;;;   :voices (NAME ...)   its voices (DEFVOICE): then :step's and :out's functions are made of them, each voice's clock in
;;;;                   this order, and the levels added
;;;;   :gate COND      with voices: the sum goes out while COND holds, else 0
;;;;   :latch PLACE    with voices: the sum is taken into PLACE at each step, and :out gives PLACE; for two sides (PLACE
;;;;                   PLACE). Each voice's level is taken at the end of its own clock
;;;;   :shift N, :clip BITS    with :latch: the sum shifted by N, then held within BITS signed bits. In :voices then,
;;;;                   (:shift N VOICE ...) is some of the voices, whose own sum is shifted by N before it is added
;;;;
;;;; A chip whose mix is more than a sum, or whose voices have clocks of their own, uses the halves by themselves:
;;;;   (defvoices NAME (VOICE ...) [:args ((A TYPE) ...)])    the function NAME: a clock of each of these voices, in this
;;;;                                     order; their lines may name the arguments
;;;;   (voices-sound (VOICE ...) SUM...) here, in a function: a clock of each, and its level added to the variables SUM, one a
;;;;                                     side; for a chip whose step has arguments, or that sends a voice to more places
;;;;   (voices-level (VOICE ...) [SIDE]) what they sound now, added; SIDE 1 is the right one
;;;;   (voice-now VOICE [SIDE])          one of equal voices, whose index is the caller's variable of that name
;;;;
;;;; A machine names the chip, its clock and its share of the mix in DEFINE-MACHINE-SOUND (src/lib/sound.lisp).
;;;;
;;;; A voice is a clock that goes through dividers, flip-flops and registers, and the level that comes out at the end:
;;;;
;;;;   (defvoice sn-tone (ch 3)                                            ; three equal ones, or () for one
;;;;     (:held (<= (aref *sn-tone* ch) 1) (aref *sn-out* ch) 1)
;;;;     (:every (aref *sn-tone* ch) :down (aref *sn-cnt* ch))
;;;;     (:toggle (aref *sn-out* ch))
;;;;     (:square (= (aref *sn-out* ch) 1) (aref *sn-vol-tab* (aref *sn-vol* ch))))
;;;;
;;;; Its lines stand in the clock's way, first to last. A PLACE is a variable, an AREF or a slot. These may stop the clock:
;;;;
;;;;   (:while COND)             it passes while COND holds
;;;;   (:while COND :silent)     and the voice gives 0 at a clock where COND did not hold: where the level is taken at each
;;;;                             clock, in a chip with :latch and for a board's own voice (:voice in DEFINE-MACHINE-SOUND)
;;;;   (:from (COND SOURCE) ...) another clock than the chip's step: the SOURCE of the first COND that holds, :clock for the
;;;;                             step or (WIRE [N]), the :pulse of a voice before
;;;;   (:held COND PLACE VALUE)  while COND holds PLACE is VALUE and the clock stops
;;;;   (:every PERIOD :down COUNTER)     one clock in PERIOD passes: COUNTER counts down and takes PERIOD at its end, so
;;;;                             a new period is heard when the running one is over
;;;;   (:every LAST :through COUNTER)    COUNTER counts down to 0 and takes LAST at the clock after: LAST + 1 clocks
;;;;   (:every PERIOD :up COUNTER)       COUNTER counts up from 0 and is compared with PERIOD at each clock
;;;;   (:every LAST :match COUNTER BITS) COUNTER counts up from 0 in BITS bits; the clock at which it is LAST passes,
;;;;                             LAST + 1 clocks after the one before; a LAST that it has gone past is met after the wrap
;;;;   (:every LIMIT :by STEP COUNTER [RELOAD] [:while COND])    a pitch: COUNTER goes up by STEP; as often as it has
;;;;                             reached LIMIT, while COND holds, it falls by LIMIT (to RELOAD and what is over) and a clock
;;;;                             passes
;;;;   (:every PERIOD :less STEP TIMER)  the other way round: TIMER, 32 bits with a sign, goes down by STEP; below 0 a clock
;;;;                             passes and PERIOD is added, once more where it is still below 0
;;;;   (:every INTERVAL :at NEXT NOW [:while COND])      a voice that is brought up to the time NOW: a clock passes at each
;;;;                             time NEXT until then, and the one after it is INTERVAL later, or never without COND
;;;;   (:toggle PLACE :rising)   PLACE turns over, and the clock passes when it becomes 1; :falling: when it becomes 0
;;;; and these always pass it on:
;;;;   (:toggle PLACE)           a flip-flop: 0 and 1 in turn
;;;;   (:shift PLACE :right BITS IN)     a shift register of BITS bits: the bit IN comes in at the top; :left: at the bottom
;;;;   (:add PLACE STEP BITS [WAVE])     a phase: STEP is added, in BITS bits; its lowest WAVE bits are one wave (BITS)
;;;;   (:ramp PLACE FIRST LAST :up UP :stopped FLAG (COND END) ...)     one step from FIRST to LAST while the bit UP is 1,
;;;;                             else from LAST to FIRST. A clock that finds it at the end takes the END of the first COND
;;;;                             that holds: :again (from its start), :turn (UP, a PLACE then, turns over), :stay, :start or a value:
;;;;                             there, and FLAG becomes 1
;;;;   (:choose PLACE (COND KIND [FORM]) ...)    a flip-flop that registers feed from several waves: the first COND that
;;;;                             holds says which, :square (it turns over), or :noise, :bits, :fm or :sample with the FORM
;;;;                             of it, or :duty FORM BITS, two levels by a phase of BITS bits; without a :square it is a
;;;;                             selector
;;;;   (:and PLACE (COND KIND FORM) ...)    several waves drive one DAC: PLACE is what the FORMs of all the COND that hold have
;;;;                             in common, bit by bit, and 0 where none holds; the KINDs are those of :choose, and :ramp
;;;;   (:fm OUT CALL)            the variable OUT, for the lines after it, is what CALL gives at this clock, a function that
;;;;                             DEFFM (src/dev/audio/fm) makes of a channel's operators, or one by hand; where the level is
;;;;                             taken at each clock
;;;;   (:call OUT CALL)          the same for a function that is neither FM nor a decoder, a filter or a speech synthesizer:
;;;;                             nothing of it can be read
;;;;   (:sample PLACE CALL)      CALL, a decoder, brings the next sample into PLACE
;;;;   (:envelope PHASE (N LAW [:until COND :next M [:clear PLACE]]) ...)        while PHASE is N the call LAW moves the
;;;;                             envelope a step, its arguments the rates; then, if COND holds, PHASE is M and PLACE 0
;;;;   (:lasts COUNTER FLAG)     COUNTER goes down by one, and FLAG to 0 at the clock that finds it at 0
;;;;   (:set PLACE FORM)         a register that takes FORM
;;;;   (:let (NAME TYPE FORM) ...)       values as they are now, for the lines after it
;;;;   (:branch LINE ...)        lines of their own on a branch: what stops the clock there does not stop it here
;;;;   (:pulse WIRE [N])         bit N (0) of WIRE is 1 for the rest of this step: voices after this one read it
;;;;   (:send BUS FORM [:clip BITS])     FORM is added to BUS, a name whose sum starts at 0 at each step: voices after this
;;;;                             one read it, a filter, an effect or the chip's volume; each sum held within BITS signed
;;;;                             bits, a constant. A PLACE for BUS is a register of the chip that somebody else clears.
;;;;                             A :level reads a bus only in a chip with :latch or in VOICES-SOUND, where alone levels
;;;;                             are taken with the wires; a SUM of VOICES-SOUND with a bus's name is that bus.
;;;;                             Refused: a bus read before all its senders, one that nothing reads and is no SUM, one
;;;;                             with a name that its sender binds, one that is a global variable
;;;;   (:keep PLACE)             PLACE is the voice's level now (its left one), for a mixer that comes later
;;;;   (:do FORM)                what the rest of the chip is told, as an interrupt
;;;; A network, as a reverb's, is a voice too. Its AT and D are places of a delay line (DEFDELAY below), (NAME OFFSET):
;;;; (NAME (- OFFSET N)) is the place N before it, in bytes and so even, as OFFSET is. The lines after :gain write (g X K) as
;;;; well:
;;;;   (:gain MUL)               (g X K) is (MUL X K), a sample X by a gain K, for these words; one a voice, before them
;;;;   (:taps V (K AT) ...)      V, s32, is the sum of the samples at each AT by its K; V is read by the lines after it
;;;;   (:reflect AT :from D :in X :wall W :iir K :back N)       [PSXSPX]'s reflection: the sample at AT takes X and the
;;;;                             sample at D by W, against the one N before AT, by K, and that one
;;;;   (:allpass V K :at AT :delay D)    an all-pass through the line at AT, D long, on V: V takes what comes out
;;;; The level, one line; RIGHT is the right side's, for a chip with two of :out. Lines after it come when the level has been
;;;; taken, with gates of their own:
;;;;   (:square ON AMP [RIGHT])  AMP while ON holds, else its negative
;;;;   (:on-off ON AMP [RIGHT])  AMP while ON holds, else 0
;;;;   (:wave SAMPLE AMP [RIGHT] [:shift N])     a signed sample times AMP, shifted by N (-1: halved, rounded down)
;;;;   (:level FORM [RIGHT])     a DAC: signed
;;;; With VOICES-SOUND there may be more sides than two, as the dry and the wet ones of a chip with a reverb.
;;;;
;;;; Of equal voices (VOICE N) is one, and (VOICE FROM BELOW) those from FROM below BELOW, forms: in DEFVOICES and
;;;; VOICES-SOUND, for a chip whose order of work is part of its sound.
;;;;
;;;; The lines are data. (VOICE-FACTS NAME) reads off them what a synthesizer, an OPL's voice among them, needs to play the
;;;; same note, as forms over the chip's registers: a list of
;;;;   :kinds ((COND KIND) ...)  :square :noise :bits :ramp :wave :sample :fm :dac, by the first COND that holds
;;;;   :num, :den                waves a second (of a noise: shifts) are the voice's clock * NUM / DEN; after :choose this is
;;;;                             the square's, if it has one, and the other kinds are looked at twice as often
;;;;   :call CALL                of :fm and :sample; an :fm has its pitch, levels and envelopes there, not here
;;;;   :envelope ((N LAW COND M) ...)    its envelope's phases
;;;;   :sends ((BUS FORM GATES) ...)  where else it goes than into the level's sum, each under its GATES (COND ...)
;;;;   :clock ((COND DEN) ...)   the voice's clock is the chip's step / DEN; (WIRE N) for DEN: a pulse of the voice's own kind
;;;;   :amp (LEFT [RIGHT])       the amplitude
;;;;   :gates (COND ...)         it sounds, or moves, while they hold
;;;;   :moving (COND ...)        gates that the voices themselves open and close: the note is thinned by them
;;;;   :with (VOICE ...)         other voices that its level reads
;;;;   :hidden (WORD ...)        what of these cannot be read, :kinds :num or :amp, because a function's body or a DAC hides
;;;;                             it: such a voice can only be played as samples
;;;;   :net (LINE ...)           of a voice with :gain: its lines in order but :let and :do, :branch's among them, over
;;;;                             its registers: what another host's effect unit is chosen by
;;;; (VOICE-FACT NAME WORD [N]) is the form itself, or the Nth of a list, where a program wants the value.
;;;;
;;;; (DEFDELAY NAME :type s16 :at POSITION :step FORM :length L :in (ARRAY BASE) [:when GATE]) is a delay line in memory
;;;; that the chip has already, as a reverb's work area in its sound RAM: s16, little-endian, in the byte array ARRAY, a
;;;; ring of L bytes from BASE, both forms read at each access. (NAME AT) is the sample AT bytes from the variable
;;;; POSITION, to read, and to write with SETF: a write is saturated to s16, and dropped unless GATE holds. (NAME-STEP)
;;;; moves POSITION to FORM, once a step of the network. AT, L and POSITION's distance from BASE are even and L is 2 or more,
;;;; so that both bytes of a sample are inside: an AT or L that is a constant is refused else, one out of the chip's registers
;;;; is so by how the chip counts them (in units of 8 bytes, say).
;;;;
;;;; Loaded with src/lib and by each chip (soundchip.cmake); no plan search reads it.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defdelay defsoundchip defvoice defvoices voices-sound voices-level voice-facts voice-fact voice-now voice-sound sound-chip sound-words sound-number sound-count))

  (defparameter *sound-chips* nil "(NAME . plist) of each DEFSOUNDCHIP")
  (defparameter *sound-voices* nil "(NAME (INDEX COUNT) or NIL, line ...) of each DEFVOICE")

  (defun sound-chip (name)
    (or (rest (assoc (symbol-name name) *sound-chips* :key #'symbol-name :test #'string=))
        (error "no sound chip ~S (DEFSOUNDCHIP); there are ~{~A~^, ~}" name (mapcar #'car *sound-chips*))))

  (defun sound-words (who words given)
    (when (oddp (length given)) (error "~A: ~S in ~S has no value" who (first (last given)) given))
    (loop for (key) on given by #'cddr
          do (unless (member key words) (error "~A has no word ~S (~{~S~^ ~})" who key words))))

  (defun sound-number (who form)
    "FORM's value now, a positive number"
    (let ((v (if (constantp form) (eval form) form)))
      (unless (and (numberp v) (> v 0)) (error "~A: ~S is no positive number known here" who form))
      v))

  (defun sound-count (who form)
    "FORM's value now, a whole number from 1 on"
    (let ((n (sound-number who form)))
      (unless (integerp n) (error "~A: ~S is no whole number" who form))
      n)))

;;; ---- voices --------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun voice-ramp (who place first last words)
    "the forms of a :ramp of PLACE"
    (let ((up (getf words :up)) (flag (getf words :stopped))
          (ends (loop with x = words while (keywordp (first x)) do (setf x (cddr x)) finally (return x))))
      (unless (and up ends (eq (first (first (last ends))) t))
        (error "DEFVOICE ~S: a :ramp needs :up and its ends, the last of them (T END)" who))
      (labels ((at (value) `((setf ,place ,value ,flag 1)))
               (end (e start)
                 (case e
                   (:again `((setf ,place ,start)))
                   (:turn `((setf ,up (logxor ,up 1))))
                   (:stay `((setf ,flag 1)))
                   (:start (at start))
                   (t (at e))))
               (way (start stop step)
                 `(if (/= ,place ,stop)
                      (setf ,place (+ ,place ,step))
                      (cond ,@(mapcar (lambda (e) (cons (first e) (end (second e) start))) ends)))))
        (when (and (null flag) (some (lambda (e) (not (member (second e) '(:again :turn)))) ends))
          (error "DEFVOICE ~S: a :ramp that can stop needs :stopped FLAG" who))
        `((if (= ,up 1) ,(way first last 1) ,(way last first -1))))))

  (defparameter *voice-levels* '(:square :on-off :wave :level) "the lines that say the level")

  (defun voice-top (bits)
    "the number of the highest of BITS bits, BITS a number or a form that is constant in the build"
    (- (if (integerp bits) bits (eval bits)) 1))

  (defun voice-mask (bits)
    (- (ash 2 (voice-top bits)) 1))

  (defun voice-keys (more)
    "MORE without the form that may stand before its keys"
    (if (keywordp (first more)) more (rest more)))

  (defparameter *voice-sizes*
    '((:while 1 2) (:from 1) (:held 3 3) (:toggle 1 2) (:shift 4 4) (:add 3 4) (:ramp 4) (:choose 2) (:and 2) (:fm 2 2) (:call 2 2)
      (:sample 2 2) (:envelope 2) (:lasts 2 2) (:set 2 2) (:let 1) (:branch 1) (:pulse 1 2) (:send 2 2) (:keep 1 1) (:do 1 1)
      (:down 3 3) (:through 3 3) (:up 3 3) (:match 4 4) (:less 4 4) (:by 4 5) (:at 4 4)
      (:square 2) (:on-off 2) (:wave 2) (:level 1) (:gain 1 1) (:taps 2) (:reflect 9) (:allpass 6 6))
    "(WORD FEWEST [MOST]): how much stands after each word of a line, or after :every by the way it counts, but for the last :while
of :by and :at, the :shift of :wave and the :clip of :send")

  (defun voice-named (who line given needed more)
    "GIVEN, the keys of LINE, has each of NEEDED and no other than those of MORE"
    (sound-words (format nil "DEFVOICE ~S: ~S" who (first line)) (append needed more) given)
    (dolist (key needed)
      (unless (getf given key) (error "DEFVOICE ~S: ~S wants ~S" who line key))))

  (defun voice-g (who)
    "the G that the lines of the voice WHO write"
    (intern "G" (symbol-package (if (consp who) (first who) who))))

  (defun voice-before (at n)
    "the place N before the place AT, (NAME OFFSET)"
    (append (butlast at) (list `(- ,(car (last at)) ,n))))

  (defun voice-places (who line places &rest offsets)
    "PLACES of LINE are (NAME OFFSET) of a delay line; what is constant of their offsets and of OFFSETS is even: at an odd
one a sample would be half of two, and at the line's end half outside it"
    (dolist (place places)
      (unless (and (consp place) (= (length place) 2) (symbolp (first place)))
        (error "DEFVOICE ~S: ~S has ~S for a place of a delay line, (NAME OFFSET)" who line place)))
    (dolist (off (append (mapcar #'second places) offsets))
      (when (and (constantp off) (not (and (integerp (eval off)) (evenp (eval off)))))
        (error "DEFVOICE ~S: ~S has the offset ~S; an s16 stands at an even byte" who line off))))

  (defun voice-check (who lines)
    "each of LINES has what its word needs and no more: what is left over would be dropped without a word"
    (dolist (l lines)
      (let* ((args (rest l)) (way (if (eq (first l) :every) (second args) (first l))) (size (rest (assoc way *voice-sizes*)))
             (tail (case way (:by (voice-keys (nthcdr 4 args))) (:at (nthcdr 4 args)) (:wave (member :shift args)) (:send (cddr args)) (t nil)))
             (n (- (length args) (length tail))))
        (unless (and (or (null size) (and (>= n (first size)) (<= n (or (second size) n))))
                     (or (null tail) (and (= (length tail) 2) (eq (first tail) (case way (:wave :shift) (:send :clip) (t :while)))))
                     (or (not (eq way :send)) (null tail)
                         (and (constantp (second tail)) (integerp (eval (second tail))) (<= 2 (eval (second tail)) 32)))
                     (or (not (member way *voice-levels*)) (notany #'keywordp (subseq args 0 n)))
                     (or (not (eq way :toggle)) (member (second args) '(nil :rising :falling)))
                     (or (not (eq way :let)) (every (lambda (v) (and (consp v) (= (length v) 3))) args)))
          (error "DEFVOICE ~S: ~S has too much, too little or a word that is not one of its own" who l))
        (case way
          (:reflect (voice-named who l (rest args) '(:from :in :wall :iir :back) nil)
           (voice-places who l (list (first args) (getf (rest args) :from)) (getf (rest args) :back)))
          (:allpass (voice-named who l (cddr args) '(:at :delay) nil)
           (voice-places who l (list (getf (cddr args) :at)) (getf (cddr args) :delay)))
          (:taps (unless (every (lambda (tap) (and (consp tap) (= (length tap) 2))) (rest args))
                   (error "DEFVOICE ~S: :taps wants (GAIN AT) each, not ~S" who l))
           (voice-places who l (mapcar #'second (rest args)))))
        (when (eq way :branch) (voice-check who args)))))

  (defun voice-clock (who lines)
    "LINES as forms, each inside what lets its clock through"
    (when lines
      (destructuring-bind (word &rest args) (first lines)
        (let ((then (voice-clock who (rest lines))) (a (first args)) (b (second args)) (c (third args)) (n (gensym "N")))
          (case word
            (:while (unless (or (null b) (eq b :silent)) (error "DEFVOICE ~S: ~S is no word of :while" who b))
              `((when ,a ,@then)))
            (:from `((when (cond ,@(mapcar (lambda (c)
                                             (let ((from (second c)))
                                               (list (first c) (if (eq from :clock) t `(logbitp ,(or (second from) 0) ,(first from))))))
                                           args))
                       ,@then)))
            (:held `((if ,a (setf ,b ,c) (progn ,@then))))
            (:every
             (case b
               (:by (destructuring-bind (step counter &rest more) (cddr args)
                      (let ((reload (unless (keywordp (first more)) (first more))) (gate (getf (voice-keys more) :while)))
                        `((setf ,counter (+ ,counter ,step))
                          (loop while ,(if gate `(and (>= ,counter ,a) ,gate) `(>= ,counter ,a))
                                do (setf ,counter ,(if reload `(+ ,reload (- ,counter ,a)) `(- ,counter ,a))) ,@then)))))
               (:at (destructuring-bind (next now &rest more) (cddr args)
                      (let ((gate (getf more :while)) (after `(+ ,next ,a)))
                        `((loop while (<= ,next ,now)
                                do ,@then
                                   (setf ,next ,(if gate `(if ,gate ,after #xFFFFFFFFFFFFFFFF) after)))))))
               (:down `((if (<= ,c 1) (progn (setf ,c ,a) ,@then) (setf ,c (- ,c 1)))))
               (:through `((if (= ,c 0) (progn (setf ,c ,a) ,@then) (setf ,c (- ,c 1)))))
               (:less (let ((timer (fourth args)))
                        `((let ((,n (- (sext 32 ,timer) ,c)))
                            (declare (type s32 ,n))
                            (cond ((< ,n 0)
                                   (setq ,n (+ ,n ,a))
                                   (when (< ,n 0) (setq ,n (+ ,n ,a)))
                                   (setf ,timer (wrap 32 ,n))
                                   ,@then)
                                  (t (setf ,timer (wrap 32 ,n))))))))
               (:up `((let ((,n (+ ,c 1)))
                        (declare (type u32 ,n))
                        (if (>= ,n ,a) (progn (setf ,c 0) ,@then) (setf ,c ,n)))))
               (:match `((if (/= ,c ,a)
                             (setf ,c (logand (+ ,c 1) ,(voice-mask (fourth args))))
                             (progn (setf ,c 0) ,@then))))
               (t (error "DEFVOICE ~S: ~S counts neither :down, :through, :up, :match, :by, :at nor :less" who (first lines)))))
            (:toggle `((setf ,a (logxor ,a 1)) ,@(if b `((when (= ,a ,(if (eq b :rising) 1 0)) ,@then)) then)))
            ((:fm :call) `((setq ,a ,b) ,@then))
            (:sample `(,b ,@then))
            (:shift
             (let ((in (fourth args)))
               `((setf ,a ,(case b
                             (:right `(logior (ash ,a -1) (ash ,in ,(voice-top c))))
                             (:left `(logand (logior (ash ,a 1) ,in) ,(voice-mask c)))
                             (t (error "DEFVOICE ~S: ~S shifts neither :right nor :left" who (first lines)))))
                 ,@then)))
            (:add `((setf ,a (logand (+ ,a ,b) ,(voice-mask c))) ,@then))
            (:ramp `(,@(voice-ramp who a b c (cdddr args)) ,@then))
            (:choose
             `((setf ,a (cond ,@(mapcar (lambda (c)
                                          (list (first c)
                                                (case (second c)
                                                  (:square `(logxor ,a 1))
                                                  ((:noise :bits :duty :fm :sample) (third c))
                                                  (t (error "DEFVOICE ~S: :choose knows no wave ~S" who c)))))
                                        (rest args))))
               ,@then))
            (:and
             (dolist (c (rest args))
               (unless (and (consp c) (= (length c) 3) (member (second c) '(:square :noise :bits :ramp :wave :fm :sample)))
                 (error "DEFVOICE ~S: :and wants (COND KIND FORM), not ~S" who c)))
             `((setf ,a (if (or ,@(mapcar #'first (rest args)))
                            (logand ,@(mapcar (lambda (c) `(if ,(first c) ,(third c) -1)) (rest args)))
                            0))
               ,@then))
            (:envelope
             (dolist (c (rest args))
               (sound-words (format nil "~S, phase ~S" who (first c)) '(:until :next :clear) (cddr c)))
             `((case ,a
                 ,@(mapcar (lambda (c)
                             (destructuring-bind (phase law &key until next clear) c
                               `(,phase ,law
                                        ,@(when until
                                            `((when ,until (setf ,a ,next ,@(when clear `(,clear 0)))))))))
                           (rest args))
                 (t nil))
               ,@then))
            (:lasts `((if (> ,a 0) (setf ,a (- ,a 1)) (setf ,b 0)) ,@then))
            (:set `((setf ,a ,b) ,@then))
            (:branch `(,@(voice-clock who args) ,@then))
            (:pulse `((setq ,a (logior ,a ,(if b `(ash 1 ,b) 1))) ,@then))
            (:send (let ((sum `(+ ,a (the s32 ,b))) (clip (fourth args)))
                     `((setf ,a ,(if clip `(sats ,(eval clip) ,sum) sum)) ,@then)))
            (:keep `((setf ,a ,(or (voice-level who) (error "DEFVOICE ~S: :keep without a level" who))) ,@then))
            (:do `(,a ,@then))
            (:gain `((macrolet ((,(voice-g who) (x k) (list ',a x k))) ,@then)))
            (:taps (let ((g (voice-g who)))
                     `((let ((,a (+ ,@(mapcar (lambda (tap) `(,g ,(second tap) ,(first tap))) (rest args)))))
                         (declare (type s32 ,a))
                         ,@then))))
            (:reflect
             (destructuring-bind (at &key from in wall iir back) args
               (let ((g (voice-g who)) (old (voice-before at back)))
                 `((setf ,at (+ (,g (- (+ ,in (,g ,from ,wall)) ,old) ,iir) ,old)) ,@then))))
            (:allpass
             (destructuring-bind (v k &key at delay) args
               (let ((g (voice-g who)) (old (voice-before at delay)))
                 `((setq ,v (- ,v (,g ,old ,k)))
                   (setf ,at ,v)
                   (setq ,v (+ (,g ,v ,k) ,old))
                   ,@then))))
            (:let `((let ,(mapcar (lambda (v) (list (first v) (third v))) args)
                      (declare ,@(mapcar (lambda (v) `(type ,(second v) ,(first v))) args))
                      ,@then)))
            (t (error "DEFVOICE ~S: ~S is no line of a voice" who (first lines))))))))

  (defun voice-of (name)
    "the voice NAME, or (NAME N): ((INDEX COUNT) or NIL, line ...)"
    (rest (or (assoc (if (consp name) (first name) name) *sound-voices*) (error "no voice ~S (DEFVOICE)" name))))

  (defun voice-each (name forms)
    "FORMS for each of the voices NAME, or for the one that (NAME N) says, or those of (NAME FROM BELOW)"
    (let ((index (first (voice-of name))))
      (cond ((and (consp name) index (= (length name) 3))
             (let ((i (gensym "I")))
               `((loop for ,i from ,(second name) below ,(third name)
                       do (let ((,(first index) ,i)) (declare (type u32 ,(first index))) ,@forms)))))
            ((consp name)
             (unless (and index (= (length name) 2))
               (error "DEFVOICE ~S: (VOICE N) and (VOICE FROM BELOW) are for equal voices" name))
             `((let ((,(first index) ,(second name))) (declare (type u32 ,(first index))) ,@forms)))
            (index `((dotimes ,index ,@forms)))
            (t forms))))

  (defun voice-lines (name)
    (remove-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of name))))

  (defun voice-late (name)
    "the lines that stand after the level's: they come after the level is taken, with gates of their own"
    (rest (member-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of name)))))

  (defun voice-early (name)
    (let ((lines (voice-lines name))) (subseq lines 0 (- (length lines) (length (voice-late name))))))

  (defun voice-amps (line)
    "the amplitudes of a level's LINE: (LEFT [RIGHT])"
    (let ((forms (if (eq (first line) :level) (rest line) (rest (rest line)))))
      (loop for f in forms until (eq f :shift) collect f)))

  (defun voice-level (name &optional (side 0))
    "the level of the voice NAME, left (0) or right (1), or NIL"
    (let ((l (find-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of name)))))
      (when l
        (let* ((amps (voice-amps l)) (shift (second (member :shift l)))
               (amp (if (and (= side 1) (null (rest amps))) (first amps) (nth side amps))))
          (when amp
            (case (first l)
              (:square `(if ,(second l) ,amp (- (the s32 ,amp))))
              (:on-off `(if ,(second l) ,amp 0))
              (:wave (let ((wave `(* (the s32 ,(second l)) (the s32 ,amp)))) (if shift `(ash ,wave ,shift) wave)))
              (t amp)))))))

  (defun voice-add (name sum &optional (side 0))
    "the voice NAME's level added to the variable SUM"
    (when (voice-level name side) `((setq ,sum (+ ,sum (the s32 ,(voice-level name side)))))))

  (defun voices-sum (voices side gate)
    "the levels of VOICES added, 0 while GATE, if there is one, does not hold"
    (let ((sum `(let ((sum 0))
                  (declare (type s32 sum))
                  ,@(loop for v in voices when (voice-level v side) append (voice-each v (voice-add v 'sum side)))
                  sum)))
      (if gate `(if ,gate ,sum 0) sum)))

  (defun voice-words (lines)
    "the words of LINES, those on branches too"
    (loop for l in lines append (if (eq (first l) :branch) (voice-words (rest l)) (list (first l)))))

  (defun voice-wires (lines)
    "the names that a :pulse in LINES gives"
    (loop for l in lines
          append (case (first l) (:pulse (list (second l))) (:branch (voice-wires (rest l))) (t nil))))

  (defun voice-flat (lines)
    "LINES, a :branch's in its place"
    (loop for l in lines append (if (eq (first l) :branch) (voice-flat (rest l)) (list l))))

  (defun voice-sends (lines)
    "what LINES send: ((BUS FORM) ...)"
    (loop for l in lines
          append (case (first l) (:send (list (list (second l) (third l)))) (:branch (voice-sends (rest l))) (t nil))))

  (defun voice-step (name)
    "a clock of the voice NAME"
    (when (or (some (lambda (l) (member :silent l)) (voice-lines name)) (intersection '(:fm :call) (voice-words (voice-lines name))))
      (error "DEFVOICE ~S: :silent, :fm and :call are for a voice whose level is taken at each clock" name))
    (voice-each name (append (voice-clock name (voice-early name)) (voice-clock name (voice-late name)))))

  (defun voice-sound (name &rest sums)
    "a clock of the voice NAME, and its level added to the variables SUMS, one a side"
    (let* ((early (voice-early name)) (late (voice-clock name (voice-late name)))
           (silent (member :silent (first early)))
           (outs (loop for l in early when (member (first l) '(:fm :call)) collect (second l)))
           (add (loop for sum in sums for side from 0 append (voice-add name sum side))))
      (when (some (lambda (l) (member :silent l)) (if silent (rest (voice-lines name)) (voice-lines name)))
        (error "DEFVOICE ~S: :silent stands in the first line" name))
      (let ((forms (if silent
                       `((when ,(second (first early)) ,@(voice-clock name (rest early)) ,@add ,@late))
                       (append (voice-clock name early) add late))))
        (voice-each name (if outs
                             `((let ,(mapcar (lambda (o) (list o 0)) outs) (declare (type s32 ,@outs)) ,@forms))
                             forms)))))

  (defun voice-buses-check (voices sums)
    "refuses a bus of VOICES that would sound as silence or as something else.  SUMS: the variables that the levels of
VOICES go into"
    (let ((wires (remove-duplicates (loop for v in voices append (voice-wires (voice-lines v))))))
      (flet ((sends-to (v bus) (assoc bus (voice-sends (voice-lines v)))))
        (dolist (bus (remove-duplicates (loop for v in voices
                                              append (remove-if-not #'symbolp (mapcar #'first (voice-sends (voice-lines v)))))))
          (let ((sender (find-if (lambda (v) (sends-to v bus)) voices)) (reader nil))
            (when (boundp bus)
              (error "DEFVOICE ~S: the bus ~S is a global variable; a bus is a name of no variable, its sum 0 at each step"
                     sender bus))
            (dolist (v voices)
              (when (and (sends-to v bus)
                         (or (member bus (voice-wires (voice-lines v)))
                             (eq bus (first (first (voice-of v))))
                             (some (lambda (l) (case (first l)
                                                 (:let (assoc bus (rest l)))
                                                 ((:taps :fm :call) (eq bus (second l)))
                                                 (t nil)))
                                   (voice-flat (voice-lines v)))))
                (error "DEFVOICE ~S: sends to the bus ~S, a name that it binds itself (a :let, a :taps, :fm, :call, its index, a :pulse)" v bus)))
            (when (member bus wires)
              (error "DEFVOICE ~S: sends to the bus ~S, a name that another voice pulses" sender bus))
            (dolist (v voices)
              (let ((level (find-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of v))))
                    (reads nil) (sends nil))
                (dolist (l (append (voice-flat (voice-early v)) (when level (list level)) (voice-flat (voice-late v))))
                  (when (voice-has (if (eq (first l) :send) (cddr l) (rest l)) bus)
                    (setq reads t reader (or reader v)))
                  (when (or (and (eq (first l) :send) (eq (second l) bus)) (and (eq l level) (member bus sums)))
                    (setq sends t)
                    (when reader
                      (error "DEFVOICE ~S: reads the bus ~S before ~S has sent to it, so before its sum is whole"
                             reader bus v))))
                (when (and reads sends (first (voice-of v)))
                  (error "DEFVOICE ~S: its equal voices read the bus ~S before all of them have sent to it" v bus))))
            (unless (or reader (member bus sums))
              (error "DEFVOICE ~S: nothing reads the bus ~S after it, and it is no SUM of VOICES-SOUND" sender bus)))))))

  (defun voice-wired (voices forms &optional sums)
    "FORMS inside the wires that VOICES pulse and the buses that they send to"
    (voice-buses-check voices sums)
    (let ((wires (remove-duplicates (loop for v in voices append (voice-wires (voice-lines v)))))
          (buses (remove-duplicates (loop for v in voices
                                          append (remove-if-not #'symbolp (mapcar #'first (voice-sends (voice-lines v))))))))
      (if (or wires buses)
          `((let ,(mapcar (lambda (w) (list w 0)) (append wires buses))
              (declare ,@(when wires `((type u32 ,@wires))) ,@(when buses `((type s32 ,@buses))))
              ,@forms))
          forms)))

  (defun voices-step (name voices args)
    "the function NAME of ARGS, ((NAME TYPE) ...): a clock of each of VOICES"
    `(defun ,name ,(mapcar #'first args)
       ,@(when args `((declare ,@(mapcar (lambda (a) `(type ,(second a) ,(first a))) args))))
       ,@(voice-wired voices (loop for v in voices append (voice-step v)))
       nil))

  (defun voices-latch (name voices places gate shift clip)
    "the function NAME: a clock of each of VOICES, and the sum of their levels into PLACES, the left one and the right one"
    (flet ((out (sum)
             (let* ((v (if shift `(ash ,sum ,shift) sum))
                    (v (if clip `(max ,(- (ash 1 (1- clip))) (min ,(- (ash 1 (1- clip)) 1) ,v)) v)))
               (if gate `(if ,gate ,v 0) v)))
           (sides (l r) (if (rest places) (append l r) l))
           (sound (vs) (loop for v in vs append (apply #'voice-sound v (if (rest places) '(left right) '(left))))))
      `(defun ,name ()
         (let ,(sides '((left 0)) '((right 0)))
           (declare (type s32 ,@(sides '(left) '(right))))
           ,@(voice-wired (loop for v in voices append (if (consp v) (cddr v) (list v)))
                          (loop for v in voices
                                append (if (consp v)
                                           `((let ,(sides '((all-left left)) '((all-right right)))
                                               (declare (type s32 ,@(sides '(all-left) '(all-right))))
                                               (setq ,@(sides '(left 0) '(right 0)))
                                               ,@(sound (cddr v))
                                               (setq ,@(sides `(left (+ all-left (ash left ,(second v))))
                                                              `(right (+ all-right (ash right ,(second v))))))))
                                           (sound (list v)))))
           (setf ,@(sides (list (first places) (out 'left)) (list (second places) (out 'right)))))
         nil)))

  ;; ---- what the lines say
  (defun voice-put (lets form)
    "FORM with the values of LETS, ((NAME . FORM) ...), for their names"
    (cond ((consp form) (cons (voice-put lets (car form)) (voice-put lets (cdr form))))
          ((and form (symbolp form) (assoc form lets)) (cdr (assoc form lets)))
          (t form)))

  (defun voice-has (form place)
    (or (equal form place) (and (consp form) (or (voice-has (car form) place) (voice-has (cdr form) place)))))

  (defun voice-moves (lines lets periods gates clock)
    "what LINES move: ((PLACE WORD ARGS PERIODS GATES CLOCK) ...), each with what its clock went through"
    (let ((out nil))
      (dolist (line lines (nreverse out))
        (let* ((word (first line)) (args (if (eq word :let) (rest line) (voice-put lets (rest line)))) (a (first args)))
          (case word
            (:while (setq gates (append gates (list a))))
            (:from (setq clock args))
            (:held (push (list (second args) word args periods gates clock) out)
             (setq gates (append gates (list `(not ,a)))))
            (:every
             (let ((more (nthcdr 4 args)))
               (setq periods (append periods
                                     (list (case (second args)
                                             ((:match :through) `(+ ,a 1))
                                             (:by (list :per (if (or (null more) (keywordp (first more))) a `(- ,a ,(first more)))
                                                        (third args)))
                                             (:at a)
                                             (:less (list :per a (third args)))
                                             (t `(max 1 ,a))))))
               (when (member (second args) '(:by :at))
                 (let ((gate (getf (voice-keys more) :while))) (when gate (setq gates (append gates (list gate))))))))
            (:let (let ((new (mapcar (lambda (v) (cons (first v) (voice-put lets (third v)))) args)))
                    (setq lets (append new lets))))
            (:branch (dolist (m (voice-moves args nil periods gates clock)) (push m out)))
            (:lasts (push (list (second args) word args periods gates clock) out))
            (:ramp (push (list a word args periods gates clock) out)
             (push (list (seventh args) :stopped args periods gates clock) out))
            ((:toggle :shift :add :choose :and :set :pulse :send :fm :sample :call)
             (push (list a word args periods gates clock) out)
             (when (and (eq word :toggle) (second args)) (setq periods (append periods (list 2))))))))))

  (defun voice-all-moves (name)
    (let ((first (first (voice-early name))))
      (append (voice-moves (voice-early name) nil nil nil '((t :clock)))
              (voice-moves (voice-late name) nil nil (when (member :silent first) (list (second first))) '((t :clock))))))

  (defun voice-reads-p (form place)
    "FORM reads bits of PLACE by CL's own operators, or is a function of PLACE alone"
    (cond ((atom form) t)
          ((equal form place) t)
          ((and (= (length form) 2) (equal (second form) place)) t)
          ((member (first form) '(logand logior logxor logbitp bit-at ash = /= if not and or 1+ 1- + - aref))
           (every (lambda (f) (voice-reads-p f place)) (rest form)))
          (t nil)))

  (defun voice-kinds (move others)
    "((COND KIND) ...) of what MOVE moves, or NIL if its lines do not say it"
    (let ((place (first move)) (word (second move)) (args (third move)))
      (case word
        (:toggle '((t :square)))
        (:add '((t :wave)))
        (:fm '((t :fm)))
        (:sample '((t :sample)))
        (:ramp '((t :ramp)))
        (:shift (let ((in (fourth args)))
                  (cond ((constantp in) '((t :bits)))
                        ((and (voice-has in place) (voice-reads-p in place)) '((t :noise))))))
        (:choose (mapcar (lambda (c) (list (first c) (if (eq (second c) :duty) :square (second c)))) (rest args)))
        (:and (mapcar (lambda (c) (list (first c) (second c))) (rest args)))
        (:set (let ((from (find-if (lambda (m) (and (not (equal (first m) place)) (voice-has (second args) (first m)))) others)))
                (when (and from (voice-reads-p (second args) (first from))) (voice-kinds from nil)))))))

  (defun voice-wire (wire)
    "the (VOICE . move) that pulses WIRE"
    (dolist (v *sound-voices*)
      (dolist (m (voice-all-moves (first v)))
        (when (and (eq (second m) :pulse) (eq (first m) wire)) (return-from voice-wire (cons (first v) m))))))

  (defun voice-times (forms) (cond
                               ((rest forms) (cons '* forms))
                               (forms (first forms))
                               (t 1)))

  (defun voice-dens (periods) (mapcar (lambda (p) (if (and (consp p) (eq (first p) :per)) (second p) p)) periods))

  (defun voice-nums (periods) (loop for p in periods when (and (consp p) (eq (first p) :per)) collect (third p)))

  (defun voice-facts (name)
    "what the voice NAME plays, as forms over its registers: see the head of this file"
    (let* ((moves (voice-all-moves name))
           (lets (let ((all nil))       ; the level's line sees the lets on the way to it
                   (dolist (l (voice-lines name) all)
                     (when (eq (first l) :let)
                       (setq all (append (mapcar (lambda (v) (cons (first v) (voice-put all (third v)))) (rest l)) all))))))
           (level (find-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of name))))
           (word (first level))
           (shape (voice-put lets (second level)))
           (halved (second (member :shift level)))
           (amp (mapcar (lambda (a) (if halved `(ash ,a ,halved) a)) (if (eq word :level) nil (voice-put lets (voice-amps level)))))
           (sends (loop for m in moves when (eq (second m) :send) collect m))
           (from (or (find-if (lambda (m)
                                (and (member (second m) '(:toggle :shift :add :ramp :choose :and :set :fm :sample :call))
                                     (cond (level (voice-has shape (first m)))
                                           (sends (some (lambda (s) (voice-has (second (third s)) (first m))) sends))
                                           (t t))))
                              (reverse moves))
                     (when (and (null level) sends) (first sends))))
           (from-kind (second from))
           (args (third from))
           (call (find-if (lambda (m) (and from (equal (first m) (first from)) (member (second m) '(:fm :sample :call)))) moves))
           (chosen (when (eq from-kind :choose) (find :sample (rest args) :key #'second)))
           (fm-p (eq (second call) :fm))
           (kinds (cond ((eq word :level) '((t :dac)))
                        ((and (eq from-kind :add) (member word '(:square :on-off))) '((t :square)))   ; a duty of its steps
                        (from (voice-kinds from moves))))
           (others (loop for v in *sound-voices*
                         unless (eq (first v) name)
                           append (mapcar (lambda (m) (cons (first v) m)) (voice-all-moves (first v)))))
           (moved (append (mapcar #'first (remove-if (lambda (m) (member (second m) '(:held :pulse))) moves)) (mapcar #'second others)))
           (wires (loop for v in *sound-voices* append (voice-wires (voice-lines (first v)))))
           (gates (fifth from)))
      (flet ((moving-p (g) (some (lambda (p) (voice-has g p)) moved))
             (den (source)
               (let ((wire (when (consp source) (voice-wire (first source)))))
                 (cond ((eq source :clock) 1)
                       ((and wire (not (eq (car wire) name))) (voice-times (voice-dens (fourth (cdr wire)))))
                       (t source)))))
        (list :index (first (voice-of name))
              :kinds kinds
              :num (unless fm-p
                     (voice-times (append (voice-nums (fourth from)) (when (eq from-kind :add) (list (second args))))))
              :den (unless fm-p (voice-times (append (voice-dens (fourth from))
                                        (case from-kind
                                          (:toggle '(2))
                                          (:choose (let ((duty (find :duty (rest args) :key #'second)))
                                                     (cond (duty (list (ash 1 (+ 1 (voice-top (fourth duty))))))
                                                           ((find :square (rest args) :key #'second) '(2)))))
                                          (:add (list (ash 1 (+ 1 (voice-top (or (fourth args) (third args)))))))
                                          (:ramp (list `(+ 1 (abs (- ,(third args) ,(second args))))))))))
              :call (if chosen (third chosen) (second (third call)))
              :envelope (loop for l in (voice-lines name)
                              when (eq (first l) :envelope)
                                return (mapcar (lambda (c) (list (first c) (voice-put lets (second c)) (getf (cddr c) :until)
                                                                 (getf (cddr c) :next)))
                                               (cddr l)))
              :net (let ((all (voice-flat (voice-lines name))))
                     (when (assoc :gain all)
                       (loop for l in all unless (member (first l) '(:let :do)) collect (voice-put lets l))))
              :sends (loop for m in sends collect (list (first m) (second (third m)) (fifth m)))
              :clock (mapcar (lambda (c) (list (first c) (den (second c)))) (sixth from))
              :amp amp
              :gates (remove-if #'moving-p gates)
              :moving (remove-if-not #'moving-p gates)
              :with (remove-duplicates
                     (loop for o in others
                           when (or (voice-has shape (second o))
                                    (voice-has amp (second o))
                                    (some (lambda (s) (voice-has (second (third s)) (second o))) sends))
                           collect (first o)))
              :hidden (append (when (null kinds) '(:kinds))
                              (when (or (null from) (some (lambda (g) (some (lambda (w) (voice-has g w)) wires)) gates)) '(:num))
                              (when (and level (null amp)) '(:amp))))))))

(defmacro defvoice (name index &rest lines)
  (unless (or (null index) (and (= (length index) 2) (symbolp (first index))))
    (error "DEFVOICE ~S: after the name stands (INDEX COUNT) or (), not ~S" name index))
  (when (> (count-if (lambda (l) (member (first l) *voice-levels*)) lines) 1)
    (error "DEFVOICE ~S: more than one level" name))
  (voice-check name lines)
  (let ((words (mapcar #'first (voice-flat lines))))
    (when (> (count :gain words) 1)
      (error "DEFVOICE ~S: more than one :gain" name))
    (when (and (member :gain words) (not (assoc :gain lines)))
      (error "DEFVOICE ~S: :gain inside a :branch; the lines after it would not have it" name))
    (unless (subsetp (subseq words 0 (or (position :gain words) (length words))) (set-difference words '(:taps :reflect :allpass)))
      (error "DEFVOICE ~S: :gain stands before :taps, :reflect and :allpass" name)))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sound-voices* (cons '(,name ,index ,@lines) (remove ',name *sound-voices* :key #'car)))
     ',name))

;;; ---- delay lines ---------------------------------------------------------------------------------------

(defmacro defdelay (name &key type at step length in ((:when gate) t))
  (unless (eq (and (symbolp type) (symbol-name type) (intern (symbol-name type) :keyword)) :s16)
    (error "DEFDELAY ~S: :type ~S, and only s16 is read and written" name type))
  (unless (and at (symbolp at) step length (consp in) (= (length in) 2))
    (error "DEFDELAY ~S: :at VARIABLE, :step FORM, :length L and :in (ARRAY BASE) are needed" name))
  (when (and (constantp length) (not (and (integerp (eval length)) (evenp (eval length)) (>= (eval length) 2))))
    (error "DEFDELAY ~S: :length ~S; a line of s16 has an even number of bytes, 2 or more" name length))
  (destructuring-bind (array base) in
    (let ((off (gensym "OFF")) (v (gensym "V")) (a (gensym "A")) (x (gensym "X"))
          (put (intern (format nil "~A-SET" name) (symbol-package name)))
          (move (intern (format nil "~A-STEP" name) (symbol-package name))))
      (let ((place `(let ((,a ,base)) (+ ,a (mod (+ (- ,at ,a) ,off) ,length)))))
        `(progn
           (defun ,name (,off)
             (declare (type s32 ,off))
             (let ((,a ,place))
               (sext 16 (logior (aref ,array ,a) (ash (aref ,array (+ ,a 1)) 8)))))
           (defun ,put (,off ,v)
             (declare (type s32 ,off ,v))
             (when ,gate
               (let ((,a ,place) (,x (sats 16 ,v)))
                 (setf (aref ,array ,a) (logand ,x #xFF) (aref ,array (+ ,a 1)) (logand (ash ,x -8) #xFF))))
             ,v)
           (defsetf ,name ,put)
           (defun ,move ()
             (setf ,at ,step)
             nil))))))

;;; ---- the chip ------------------------------------------------------------------------------------------

(defmacro voice-fact (name word &optional n)
  (let ((fact (getf (voice-facts name) word)))
    (if n (nth n fact) fact)))

(defmacro defvoices (name voices &key args)
  (voices-step name voices args))

(defmacro voices-sound (voices &rest sums)
  `(progn ,@(voice-wired voices (loop for v in voices append (apply #'voice-sound v sums)) sums) nil))

(defmacro voice-now (name &optional (side 0))
  (voice-level name side))

(defmacro voices-level (voices &optional (side 0))
  (voices-sum voices side nil))

(defmacro defsoundchip (name &rest props &key divider reset step out voices gate latch shift clip)
  (sound-words name '(:divider :reset :step :out :voices :gate :latch :shift :clip) props)
  (unless (and divider step (member (length out) '(1 2)))
    (error "DEFSOUNDCHIP ~S: :divider N, :step FORM and :out (LEVEL) or (LEFT RIGHT) are needed" name))
  (sound-count name divider)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *sound-chips* (cons '(,name :divider ,divider :reset ,reset :step ,step :out ,out)
                                 (remove ',name *sound-chips* :key #'car)))
       ',name)
     ,@(when voices
         (dolist (v voices)
           (when (and (consp v) (not (and latch (eq (first v) :shift) (integerp (second v)) (cddr v))))
             (error "DEFSOUNDCHIP ~S: ~S is no voice, and no (:shift N VOICE ...) of a chip with :latch" name v))
           (dolist (w (if (consp v) (cddr v) (list v)))
             (let ((level (find-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of w)))))
               (when (and level (> (length (voice-amps level)) (length out)))
                 (error "DEFSOUNDCHIP ~S: the voice ~S has more sides than :out" name w)))))
         (let ((latches (if (and latch (= (length out) 2)) latch (when latch (list latch)))))
           (unless (and (= (length step) 1) (every (lambda (o) (= (length o) 1)) out))
             (error "DEFSOUNDCHIP ~S: the voices make the functions of :step and :out, without arguments" name))
           (unless (or (null latch) (and (listp latches) (= (length latches) (length out))))
             (error "DEFSOUNDCHIP ~S: :latch ~S is not one place for each of :out" name latch))
           (unless latch
             (let* ((flat (loop for v in voices append (if (consp v) (cddr v) (list v))))
                    (buses (remove-duplicates (loop for v in flat
                                                    append (remove-if-not #'symbolp (mapcar #'first (voice-sends (voice-lines v))))))))
               (dolist (v flat)
                 (let ((level (find-if (lambda (l) (member (first l) *voice-levels*)) (rest (voice-of v)))))
                   (when level
                     (dolist (bus buses)
                       (when (and (voice-has (rest level) bus)
                                  (not (some (lambda (l) (and (eq (first l) :let) (assoc bus (rest l))))
                                             (voice-flat (voice-early v)))))
                         (error "DEFSOUNDCHIP ~S: ~S reads the bus ~S in its level; a level reads a bus only with :latch or VOICES-SOUND"
                                name v bus))))))))
           `(,(if latch (voices-latch (first step) voices latches gate shift clip) (voices-step (first step) voices nil))
             ,@(loop for o in out for side from 0
                     collect `(defun ,(first o) () ,(if latch (nth side latches) (voices-sum voices side gate)))))))
     ,@(when (or (and (or gate latch) (not voices)) (and (or shift clip) (not latch)))
         (error "DEFSOUNDCHIP ~S: :gate and :latch are for :voices, :shift and :clip for :latch" name))))
