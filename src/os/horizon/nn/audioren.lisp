;;;; audioren.lisp - nn::audio native audio renderer hooks (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/nn/audio_renderer.c and src/nx/nn/audio_renderer.hook ([SCARLETNX]).
;;;; Self-contained on top of OS.HORIZON.SERVICE's audren/audrdsp backend (src/os/horizon/service/audio.lisp),
;;;; without opening an audren:u session. *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defconstant +nn-ar-max+            128)
(defconstant +nn-ar-rev-max+        16)
(defconstant +nn-ar-header+         #x40)
(defconstant +nn-ar-info+           #x10)
(defconstant +nn-ar-params-size+    #x34)
(defconstant +nn-ar-hdr-voice-res+  #x10)
(defconstant +nn-ar-hdr-info+       #x28)
(defconstant +nn-ar-hdr-total+      #x3C)
(defconstant +nn-ar-diff-voice+     1)
(defconstant +nn-ar-diff-no-split+  2)
(defconstant +nn-ar-method-count+   18)

;; Disjoint scratch inside unused tail of +hook-base+ (+0xDE00..+0xDE3F)
(defconstant +nn-ar-scratch-params+ (+ +hook-base+ #xDE00))

;; Method indices matching ScarletNX's g_methods[M_BEHAVIOR_IN..M_VOICE_INFO_IN]
(defconstant +nn-ar-m-behavior-in+       0)
(defconstant +nn-ar-m-pool-in+           1)
(defconstant +nn-ar-m-voice-in+          2)
(defconstant +nn-ar-m-effect-in+         3)
(defconstant +nn-ar-m-splitter-in+       4)
(defconstant +nn-ar-m-mix-in+            5)
(defconstant +nn-ar-m-sink-in+           6)
(defconstant +nn-ar-m-perf-in+           7)
(defconstant +nn-ar-m-pool-out+          8)
(defconstant +nn-ar-m-voice-out+         9)
(defconstant +nn-ar-m-effect-out+       10)
(defconstant +nn-ar-m-sink-out+         11)
(defconstant +nn-ar-m-perf-out+         12)
(defconstant +nn-ar-m-behavior-out+     13)
(defconstant +nn-ar-m-revision+         14)
(defconstant +nn-ar-m-check-errors+     15)
(defconstant +nn-ar-m-voice-res-in+     16)
(defconstant +nn-ar-m-voice-info-in+    17)

(declaim (type (simple-array (unsigned-byte 8) (128)) *nn-ar-device*)
         (type (simple-array (unsigned-byte 64) (128)) *nn-ar-manual-ev*)
         (type (simple-array (unsigned-byte 64) (18)) *nn-ar-fn*)
         (type (unsigned-byte 8) *nn-ar-fn-found*)
         (type (unsigned-byte 64) *nn-ar-create-ev-fn* *nn-ar-signal-ev-fn*))
(defparameter *nn-ar-device* (make-array +nn-ar-max+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nn-ar-manual-ev* (make-array +nn-ar-max+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nn-ar-fn* (make-array +nn-ar-method-count+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nn-ar-fn-found* 0)
(defparameter *nn-ar-create-ev-fn* 0)
(defparameter *nn-ar-signal-ev-fn* 0)

(defun nn-audren-reset ()
  "clear native nn::audio renderer per-session metadata and resolved SDK manager symbols"
  (setq *nn-ar-fn-found* 0 *nn-ar-create-ev-fn* 0 *nn-ar-signal-ev-fn* 0)
  (dotimes (i +nn-ar-max+)
    (setf (aref *nn-ar-device* i) 0 (aref *nn-ar-manual-ev* i) 0))
  (dotimes (i +nn-ar-method-count+)
    (setf (aref *nn-ar-fn* i) 0))
  nil)

(defmacro nn-ar-bytes-at-p (addr text)
  (let ((g (gensym "A")))
    `(let ((,g ,addr))
       (declare (type (unsigned-byte 64) ,g))
       (and ,@(loop for c across text for i from 0 collect `(= (wr8 (+ ,g ,i)) ,(char-code c)))))))

(defmacro nn-ar-eq-at-p (addr len text)
  `(and (= ,len ,(length text)) (nn-ar-bytes-at-p ,addr ,text)))

(defmacro nn-ar-match-method-cases (rest rest-len value)
  (let ((cases '(("15BehaviorManager17UpdateInParameterE"              0)
                 ("17MemoryPoolManager17UpdateInParameterE"            1)
                 ("16VoiceInfoManager28UpdateVoiceRelatedParametersE"   2)
                 ("13EffectManager24UpdateEffectsInParameterE"          3)
                 ("19SplitterInfoManager17UpdateInParameterE"          4)
                 ("10MixManager20UpdateMixInParameterE"                 5)
                 ("11SinkManager21UpdateSinkInParameterE"               6)
                 ("24PerformanceBufferManager17UpdateInParameterE"     7)
                 ("17MemoryPoolManager15UpdateOutStatusE"               8)
                 ("16VoiceInfoManager20UpdateVoiceOutStatusE"           9)
                 ("13EffectManager21UpdateEffectOutStatusE"             10)
                 ("11SinkManager19UpdateSinkOutStatusE"                 11)
                 ("24PerformanceBufferManager15UpdateOutStatusE"        12)
                 ("15BehaviorManager15UpdateOutStatusE"                 13)
                 ("15BehaviorManager11GetRevisionE"                     14)
                 ("15BehaviorManager11CheckErrorsE"                     15)
                 ("16VoiceInfoManager37UpdateVoiceChannelResourceInParameterE" 16)
                 ("16VoiceInfoManager22UpdateVoiceInParameterE"         17))))
    `(cond ,@(loop for c in cases
                   for s = (first c)
                   for idx = (second c)
                   collect `((and (= (aref *nn-ar-fn* ,idx) 0)
                                  (>= ,rest-len ,(length s))
                                  (nn-ar-bytes-at-p ,rest ,s))
                             (setf (aref *nn-ar-fn* ,idx) ,value)
                             t))
           (t nil))))

(defun nn-ar-match-method (rest rest-len value)
  (declare (type (unsigned-byte 64) rest value) (type (unsigned-byte 32) rest-len))
  (nn-ar-match-method-cases rest rest-len value))

(defun nn-audren-capture-sym (name-addr len value)
  "record exported nn::os event helpers and nn::audio manager methods during hook-install"
  (declare (type (unsigned-byte 64) name-addr value) (type (unsigned-byte 32) len))
  (when (and (= *nn-ar-create-ev-fn* 0)
             (nn-ar-eq-at-p name-addr len "_ZN2nn2os17CreateSystemEventEPNS0_15SystemEventTypeENS0_14EventClearModeEb"))
    (setq *nn-ar-create-ev-fn* value))
  (when (and (= *nn-ar-signal-ev-fn* 0)
             (nn-ar-eq-at-p name-addr len "_ZN2nn2os17SignalSystemEventEPNS0_15SystemEventTypeE"))
    (setq *nn-ar-signal-ev-fn* value))
  (cond ((and (>= len 12) (nn-ar-bytes-at-p name-addr "_ZN2nn5audio"))
         (nn-ar-match-method (+ name-addr 12) (- len 12) value))
        ((and (>= len 13) (nn-ar-bytes-at-p name-addr "_ZNK2nn5audio"))
         (nn-ar-match-method (+ name-addr 13) (- len 13) value)))
  nil)

(defun nn-ar-method-used-p (m diffs)
  (declare (type (unsigned-byte 32) m diffs))
  (cond ((= m +nn-ar-m-voice-in+) (= (logand diffs +nn-ar-diff-voice+) 0))
        ((or (= m +nn-ar-m-voice-res-in+) (= m +nn-ar-m-voice-info-in+))
         (/= (logand diffs +nn-ar-diff-voice+) 0))
        ((= m +nn-ar-m-splitter-in+) (= (logand diffs +nn-ar-diff-no-split+) 0))
        (t t)))

(defun nn-ar-methods-ready-p (diffs)
  (declare (type (unsigned-byte 32) diffs))
  (when (/= *nn-ar-fn-found* 0)
    (return-from nn-ar-methods-ready-p (= *nn-ar-fn-found* 1)))
  (let ((missing 0))
    (declare (type (unsigned-byte 32) missing))
    (dotimes (k +nn-ar-method-count+)
      (when (and (nn-ar-method-used-p k diffs) (= (aref *nn-ar-fn* k) 0))
        (setq missing (+ missing 1))))
    (setq *nn-ar-fn-found* (if (> missing 0) 2 1))
    (= *nn-ar-fn-found* 1)))

(defun nn-ar-params-read (param rev-off)
  "convert guest AudioRendererParameter into AudioRendererParameterInternal at +NN-AR-SCRATCH-PARAMS+ ->
   (values revision rendering-device execution-mode)"
  (declare (type (unsigned-byte 64) param) (type (unsigned-byte 32) rev-off))
  (dotimes (i +nn-ar-params-size+) (ww8 (+ +nn-ar-scratch-params+ i) 0))
  (if (= rev-off #x30)
      (dotimes (i +nn-ar-params-size+)
        (ww8 (+ +nn-ar-scratch-params+ i) (wr8 (+ param i))))
      (progn
        (dotimes (i #x20)
          (ww8 (+ +nn-ar-scratch-params+ i) (wr8 (+ param i))))
        (ww8 (+ +nn-ar-scratch-params+ #x20) (wr8 (+ param #x20)))
        (ww8 (+ +nn-ar-scratch-params+ #x22) (wr8 (+ param #x2C)))
        (ww8 (+ +nn-ar-scratch-params+ #x23) (wr8 (+ param #x30)))
        (dotimes (i 8)
          (ww8 (+ +nn-ar-scratch-params+ #x24 i) (wr8 (+ param #x24 i))))
        (ww32 (+ +nn-ar-scratch-params+ #x2C) (if (> rev-off #x34) (wr32 (+ param #x34)) 0))
        (ww32 (+ +nn-ar-scratch-params+ #x30) (wr32 (+ param rev-off)))))
  (values (wr32 (+ +nn-ar-scratch-params+ #x30))
          (wr8 (+ +nn-ar-scratch-params+ #x22))
          (wr8 (+ +nn-ar-scratch-params+ #x23))))

(defun nn-ar-valid-id-p (id)
  (declare (type (unsigned-byte 64) id))
  (and (> id 0) (<= id +nn-ar-max+) (= (aref *ar-open* (- id 1)) 1)))

(defun nn-ar-open-impl (handle event param rev-off words)
  (declare (type (unsigned-byte 64) handle event param) (type (unsigned-byte 32) rev-off words))
  (when (= param 0) (return-from nn-ar-open-impl rc-audio-operation-failed))
  (multiple-value-bind (rev device exec-mode) (nn-ar-params-read param rev-off)
    (declare (type (unsigned-byte 32) rev device exec-mode))
    (when (> (audren-revision rev) +nn-ar-rev-max+)
      (return-from nn-ar-open-impl rc-audio-invalid-revision))
    (let ((rc (audren-open 0 +nn-ar-scratch-params+ 1 0 0 (if (= exec-mode 1) 1 0))))
      (declare (type (unsigned-byte 32) rc))
      (when (or (/= rc 0) (= *ar-made* 0))
        (return-from nn-ar-open-impl (if (/= rc 0) rc rc-audio-operation-failed)))
      (let* ((id *ar-made*)
             (o (- id 1)))
        (declare (type (unsigned-byte 32) id o))
        (setf (aref *nn-ar-device* o) (wrap 8 device)
              (aref *nn-ar-manual-ev* o) 0)
        (when (/= handle 0)
          (ww64 handle id)
          (when (= words 2) (ww64 (+ handle 8) 0)))
        (when (/= event 0)
          (if (and (= (aref *ar-manual* o) 1) (= device 1))
              (when (/= *nn-ar-create-ev-fn* 0)
                (hook-call-guest *nn-ar-create-ev-fn* event 1 0 0)
                (setf (aref *nn-ar-manual-ev* o) event))
              (let ((ev (aref *ar-ev* o)))
                (declare (type (unsigned-byte 32) ev))
                (let ((h (event-new-handle ev)))
                  (declare (type (unsigned-byte 32) h))
                  (when (/= h 0) (hook-attach-handle event h))))))
        0))))

(defun nn-ar-call-method (cpu config m a1 a2 a3)
  (declare (type a64 cpu) (type (unsigned-byte 64) config a1 a2 a3) (type (unsigned-byte 32) m))
  (let* ((mgr-off (case m
                    ((0 13 14 15) #x30)
                    ((1 8)        #x28)
                    ((2 9 16 17)  #x00)
                    ((3 10)       #x10)
                    (4            #x38)
                    (5            #x08)
                    ((6 11)       #x18)
                    (t            #x20)))
         (manager (wr64 (+ config mgr-off))))
    (declare (type (unsigned-byte 32) mgr-off) (type (unsigned-byte 64) manager))
    (hook-call-guest (aref *nn-ar-fn* m) manager a1 a2 a3)
    (aref (a64-x cpu) 0)))

(defun nn-ar-hdr-off (m)
  (declare (type (unsigned-byte 32) m))
  (case m
    ((0 13) #x04) ((1 8) #x08) ((2 9 17) #x0C) ((3 10) #x14)
    (4 #x24) (5 #x18) ((6 11) #x1C) ((7 12) #x20) (16 #x10) (t 0)))

(defun nn-ar-request-update-impl (cpu id config in in-size out out-size frames-off diffs)
  (declare (type a64 cpu)
           (type (unsigned-byte 64) id config in in-size out out-size)
           (type (unsigned-byte 32) frames-off diffs))
  (unless (nn-ar-valid-id-p id)
    (return-from nn-ar-request-update-impl rc-audio-invalid-handle))
  (unless (nn-ar-methods-ready-p diffs)
    (return-from nn-ar-request-update-impl rc-audio-operation-failed))
  (when (or (= in 0) (< in-size +nn-ar-header+) (= out 0) (< out-size +nn-ar-header+))
    (return-from nn-ar-request-update-impl rc-audio-invalid-update-info))
  (let* ((one (= (logand diffs +nn-ar-diff-voice+) 0))
         (sp (aref (a64-x cpu) 31))
         (slots (if one (- sp #x20) 0))
         (total +nn-ar-header+)
         (at (+ in +nn-ar-header+)))
    (declare (type (unsigned-byte 64) sp slots at) (type (unsigned-byte 32) total))
    (when one (setf (aref (a64-x cpu) 31) slots))
    (dotimes (i +nn-ar-header+) (ww8 (+ in i) 0))
    (ww32 in (wrap 32 (nn-ar-call-method cpu config +nn-ar-m-revision+ 0 0 0)))
    (loop for m from +nn-ar-m-behavior-in+ to +nn-ar-m-perf-in+ do
      (cond ((not (nn-ar-method-used-p m diffs))
             (when (= m +nn-ar-m-voice-in+)
               (let ((n0 (wrap 32 (nn-ar-call-method cpu config +nn-ar-m-voice-res-in+ at 0 0))))
                 (declare (type (unsigned-byte 32) n0))
                 (ww32 (+ in +nn-ar-hdr-voice-res+) n0)
                 (setq total (+ total n0) at (+ at n0))
                 (let ((n1 (wrap 32 (nn-ar-call-method cpu config +nn-ar-m-voice-info-in+ at 0 0))))
                   (declare (type (unsigned-byte 32) n1))
                   (ww32 (+ in #x0C) n1)
                   (setq total (+ total n1) at (+ at n1))))))
            ((= m +nn-ar-m-voice-in+)
             (let ((second (+ slots 8)))
               (declare (type (unsigned-byte 64) second))
               (ww64 slots 0)
               (ww64 second 0)
               (nn-ar-call-method cpu config m at slots second)
               (let ((nv (wr32 slots))
                     (nr (wr32 second)))
                 (declare (type (unsigned-byte 32) nv nr))
                 (ww32 (+ in +nn-ar-hdr-voice-res+) nr)
                 (ww32 (+ in (nn-ar-hdr-off m)) nv)
                 (setq total (+ total nr nv) at (+ at nr nv)))))
            (t
             (let ((n (wrap 32 (nn-ar-call-method cpu config m at 0 0))))
               (declare (type (unsigned-byte 32) n))
               (ww32 (+ in (nn-ar-hdr-off m)) n)
               (setq total (+ total n) at (+ at n))))))
    (ww32 (+ in +nn-ar-hdr-total+) total)
    (when (> total in-size)
      (when one (setf (aref (a64-x cpu) 31) sp))
      (return-from nn-ar-request-update-impl rc-audio-invalid-update-info))
    (let ((rc (audren-update (wrap 32 (- id 1)) in total out out-size)))
      (declare (type (unsigned-byte 32) rc))
      (cond ((= rc 0)
             (setq at (+ out +nn-ar-header+))
             (loop for m from +nn-ar-m-pool-out+ to +nn-ar-m-behavior-out+ while (= rc 0) do
               (let ((n (wrap 32 (nn-ar-call-method cpu config m at 0 0))))
                 (declare (type (unsigned-byte 32) n))
                 (if (/= n (wr32 (+ out (nn-ar-hdr-off m))))
                     (setq rc rc-audio-invalid-update-info)
                     (setq at (+ at n)))))
             (when (and (= rc 0) (/= frames-off 0))
               (let ((dst (wr64 (+ config frames-off))))
                 (declare (type (unsigned-byte 64) dst))
                 (when (/= dst 0) (ww64 dst (wr64 at))))
               (when (/= (wr32 (+ out +nn-ar-hdr-info+)) +nn-ar-info+)
                 (setq rc rc-audio-invalid-update-info)))
             (when (and (= rc 0) (/= (wr32 (+ out +nn-ar-hdr-total+)) out-size))
               (setq rc rc-audio-invalid-update-info))
             (when (= rc 0)
               (setq rc (wrap 32 (nn-ar-call-method cpu config +nn-ar-m-check-errors+ 0 0 0)))))
            ((= rc rc-audio-invalid-update-info)
             (nn-ar-call-method cpu config +nn-ar-m-check-errors+ 0 0 0)))
      (when one (setf (aref (a64-x cpu) 31) sp))
      rc)))

;;; ---- 64-bit defhook declarations from audio_renderer.hook -------------------------------------------

(defhook nnaudio-get-renderer-work-buffer-size "_ZN2nn5audio30GetAudioRendererWorkBufferSizeERKNS0_22AudioRendererParameterE"
  :family nn-audio-renderer :ret :usize :args ((param :addr))
  :key :sdk :lo #x000000 :hi #x020000 :layouts ((nn-audio-audio-renderer-parameter 0))
  (if (= param 0)
      0
      (progn
        (nn-ar-params-read param (field nn-audio-audio-renderer-parameter revision))
        (audren-work-size +nn-ar-scratch-params+))))

(defhook nnaudio-get-renderer-work-buffer-size "_ZN2nn5audio30GetAudioRendererWorkBufferSizeERKNS0_22AudioRendererParameterE"
  :family nn-audio-renderer :ret :usize :args ((param :addr))
  :key :sdk :lo #x030000 :hi #x060000 :layouts ((nn-audio-audio-renderer-parameter 1)))

(defhook nnaudio-get-renderer-work-buffer-size "_ZN2nn5audio30GetAudioRendererWorkBufferSizeERKNS0_22AudioRendererParameterE"
  :family nn-audio-renderer :ret :usize :args ((param :addr))
  :key :sdk :lo #x060000 :hi #x090000 :layouts ((nn-audio-audio-renderer-parameter 2)))

(defhook nnaudio-get-renderer-work-buffer-size "_ZN2nn5audio30GetAudioRendererWorkBufferSizeERKNS0_22AudioRendererParameterE"
  :family nn-audio-renderer :ret :usize :args ((param :addr))
  :key :sdk :lo #x090000 :hi #xFFFFFFFF :layouts ((nn-audio-audio-renderer-parameter 3)))

(defhook nnaudio-open-renderer-word "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :usize))
  :key :sdk :lo #x000000 :hi #x020000 :layouts ((nn-audio-audio-renderer-parameter 0))
  (declare (ignore work size))
  (nn-ar-open-impl handle 0 param (field nn-audio-audio-renderer-parameter revision) 1))

(defhook nnaudio-open-renderer-event-word "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :usize))
  :key :sdk :lo #x000000 :hi #x020000 :layouts ((nn-audio-audio-renderer-parameter 0))
  (declare (ignore work size))
  (nn-ar-open-impl handle event param (field nn-audio-audio-renderer-parameter revision) 1))

(defhook nnaudio-open-renderer "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x030000 :hi #x060000 :layouts ((nn-audio-audio-renderer-parameter 1))
  (declare (ignore work size))
  (nn-ar-open-impl handle 0 param (field nn-audio-audio-renderer-parameter revision) 2))

(defhook nnaudio-open-renderer "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x060000 :hi #x090000 :layouts ((nn-audio-audio-renderer-parameter 2)))

(defhook nnaudio-open-renderer "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x090000 :hi #xFFFFFFFF :layouts ((nn-audio-audio-renderer-parameter 3)))

(defhook nnaudio-open-renderer-event "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x030000 :hi #x060000 :layouts ((nn-audio-audio-renderer-parameter 1))
  (declare (ignore work size))
  (nn-ar-open-impl handle event param (field nn-audio-audio-renderer-parameter revision) 2))

(defhook nnaudio-open-renderer-event "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x060000 :hi #x090000 :layouts ((nn-audio-audio-renderer-parameter 2)))

(defhook nnaudio-open-renderer-event "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvm"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :u64))
  :key :sdk :lo #x090000 :hi #xFFFFFFFF :layouts ((nn-audio-audio-renderer-parameter 3)))

;; AArch32 OpenAudioRenderer overloads (size_t = unsigned int -> mangled suffix EPvj)
(defhook nnaudio-open-renderer32 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvj"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :usize))
  :a32 1
  :key :sdk :lo #x040000 :hi #x060000 :layouts ((nn-audio-audio-renderer-parameter 1))
  (declare (ignore work size))
  (nn-ar-open-impl handle 0 param (field nn-audio-audio-renderer-parameter revision) 2))

(defhook nnaudio-open-renderer32 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleERKNS0_22AudioRendererParameterEPvj"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (param :addr) (work :addr) (size :usize))
  :a32 1
  :key :sdk :lo #x090000 :hi #x0B0000 :layouts ((nn-audio-audio-renderer-parameter 3)))

(defhook nnaudio-open-renderer-event32 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvj"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :usize))
  :a32 1
  :key :sdk :lo #x040000 :hi #x060000 :layouts ((nn-audio-audio-renderer-parameter 1))
  (declare (ignore work size))
  (nn-ar-open-impl handle event param (field nn-audio-audio-renderer-parameter revision) 2))

(defhook nnaudio-open-renderer-event32 "_ZN2nn5audio17OpenAudioRendererEPNS0_19AudioRendererHandleEPNS_2os11SystemEventERKNS0_22AudioRendererParameterEPvj"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr) (param :addr) (work :addr) (size :usize))
  :a32 1
  :key :sdk :lo #x090000 :hi #x0B0000 :layouts ((nn-audio-audio-renderer-parameter 3)))

(defhook nnaudio-request-update-first "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (config :addr))
  :key :sdk :lo #x000000 :hi #x010000 :layouts ((nn-audio-audio-renderer-config 0))
  (if (= config 0)
      rc-audio-invalid-update-info
      (nn-ar-request-update-impl cpu renderer config
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in-size)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out-size)))
                                 0 (logior +nn-ar-diff-voice+ +nn-ar-diff-no-split+))))

(defhook nnaudio-request-update-word "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (config :addr))
  :key :sdk :lo #x010000 :hi #x020000 :layouts ((nn-audio-audio-renderer-config 1))
  (if (= config 0)
      rc-audio-invalid-update-info
      (nn-ar-request-update-impl cpu renderer config
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in-size)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out-size)))
                                 0 +nn-ar-diff-voice+)))

(defhook nnaudio-request-update "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr) (config :addr))
  :key :sdk :lo #x030000 :hi #x040000 :layouts ((nn-audio-audio-renderer-config 2))
  (declare (ignore context))
  (if (= config 0)
      rc-audio-invalid-update-info
      (nn-ar-request-update-impl cpu renderer config
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in-size)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out-size)))
                                 0 0)))

(defhook nnaudio-request-update "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr) (config :addr))
  :key :sdk :lo #x040000 :hi #x060000 :layouts ((nn-audio-audio-renderer-config 3)))

(defhook nnaudio-request-update-frames "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr) (config :addr))
  :key :sdk :lo #x060000 :hi #x090000 :layouts ((nn-audio-audio-renderer-config 4))
  (declare (ignore context))
  (if (= config 0)
      rc-audio-invalid-update-info
      (nn-ar-request-update-impl cpu renderer config
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config in-size)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out)))
                                 (wr64 (+ config (field nn-audio-audio-renderer-config out-size)))
                                 #x40 0)))

(defhook nnaudio-request-update-frames "_ZN2nn5audio26RequestUpdateAudioRendererENS0_19AudioRendererHandleEPKNS0_19AudioRendererConfigE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr) (config :addr))
  :key :sdk :lo #x090000 :hi #xFFFFFFFF :layouts ((nn-audio-audio-renderer-config 5)))

(defhook nnaudio-set-renderer-time-limit-word "_ZN2nn5audio34SetAudioRendererRenderingTimeLimitENS0_19AudioRendererHandleEi"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (percent :i32))
  :key :sdk :lo #x000000 :hi #x020000
  (when (nn-ar-valid-id-p renderer)
    (setf (aref *ar-limit* (- renderer 1)) (wrap 32 percent)))
  nil)

(defhook nnaudio-set-renderer-time-limit "_ZN2nn5audio34SetAudioRendererRenderingTimeLimitENS0_19AudioRendererHandleEi"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr) (percent :i32))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF
  (declare (ignore context))
  (when (nn-ar-valid-id-p renderer)
    (setf (aref *ar-limit* (- renderer 1)) (wrap 32 percent)))
  nil)

(defhook nnaudio-close-renderer "_ZN2nn5audio18CloseAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (when (nn-ar-valid-id-p renderer)
    (let ((o (- renderer 1)))
      (declare (type (unsigned-byte 32) o))
      (setf (aref *nn-ar-manual-ev* o) 0 (aref *nn-ar-device* o) 0)
      (audren-close o)))
  nil)

(defhook nnaudio-close-renderer "_ZN2nn5audio18CloseAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-start-renderer "_ZN2nn5audio18StartAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer)
      (progn (setf (aref *ar-state* (- renderer 1)) audren-started) 0)
      rc-audio-invalid-handle))

(defhook nnaudio-start-renderer "_ZN2nn5audio18StartAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-stop-renderer "_ZN2nn5audio17StopAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (when (nn-ar-valid-id-p renderer)
    (setf (aref *ar-state* (- renderer 1)) audren-stopped))
  nil)

(defhook nnaudio-stop-renderer "_ZN2nn5audio17StopAudioRendererENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-state "_ZN2nn5audio21GetAudioRendererStateENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (and (nn-ar-valid-id-p renderer) (= (aref *ar-state* (- renderer 1)) audren-started)) 0 1))

(defhook nnaudio-get-renderer-state "_ZN2nn5audio21GetAudioRendererStateENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-sample-rate "_ZN2nn5audio26GetAudioRendererSampleRateENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-rate* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-sample-rate "_ZN2nn5audio26GetAudioRendererSampleRateENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-sample-count "_ZN2nn5audio27GetAudioRendererSampleCountENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-samples* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-sample-count "_ZN2nn5audio27GetAudioRendererSampleCountENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-mix-buffer-count "_ZN2nn5audio30GetAudioRendererMixBufferCountENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-mix-buffers* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-mix-buffer-count "_ZN2nn5audio30GetAudioRendererMixBufferCountENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-time-limit "_ZN2nn5audio34GetAudioRendererRenderingTimeLimitENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-limit* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-time-limit "_ZN2nn5audio34GetAudioRendererRenderingTimeLimitENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-set-renderer-voice-drop "_ZN2nn5audio34SetAudioRendererVoiceDropParameterENS0_19AudioRendererHandleEf"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr) (parameter :f32))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (when (nn-ar-valid-id-p renderer)
    (setf (aref *ar-drop* (- renderer 1)) parameter))
  nil)

(defhook nnaudio-set-renderer-voice-drop "_ZN2nn5audio34SetAudioRendererVoiceDropParameterENS0_19AudioRendererHandleEf"
  :family nn-audio-renderer :ret :void :args ((renderer :addr) (context :addr) (parameter :f32))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-voice-drop "_ZN2nn5audio34GetAudioRendererVoiceDropParameterENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :f32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-drop* (- renderer 1)) #x3F800000))

(defhook nnaudio-get-renderer-voice-drop "_ZN2nn5audio34GetAudioRendererVoiceDropParameterENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :f32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-execution-mode "_ZN2nn5audio29GetAudioRendererExecutionModeENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *ar-manual* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-execution-mode "_ZN2nn5audio29GetAudioRendererExecutionModeENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-get-renderer-rendering-device "_ZN2nn5audio31GetAudioRendererRenderingDeviceENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (nn-ar-valid-id-p renderer) (aref *nn-ar-device* (- renderer 1)) 0))

(defhook nnaudio-get-renderer-rendering-device "_ZN2nn5audio31GetAudioRendererRenderingDeviceENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :i32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-query-renderer-event "_ZN2nn5audio29QueryAudioRendererSystemEventEPNS0_19AudioRendererHandleEPNS_2os11SystemEventE"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (let ((id (if (/= handle 0) (wr64 handle) 0)))
    (declare (type (unsigned-byte 64) id))
    (cond ((not (nn-ar-valid-id-p id)) rc-audio-invalid-handle)
          ((= (aref *ar-manual* (- id 1)) 1) rc-audio-not-supported)
          ((= event 0) rc-audio-operation-failed)
          (t
           (let ((h (event-new-handle (aref *ar-ev* (- id 1)))))
             (declare (type (unsigned-byte 32) h))
             (cond ((= h 0) rc-audio-operation-failed)
                   ((hook-attach-handle event h) 0)
                   (t rc-audio-operation-failed)))))))

(defhook nnaudio-query-renderer-event "_ZN2nn5audio29QueryAudioRendererSystemEventEPNS0_19AudioRendererHandleEPNS_2os11SystemEventE"
  :family nn-audio-renderer :ret :u32 :args ((handle :addr) (event :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)

(defhook nnaudio-execute-renderer "_ZN2nn5audio29ExecuteAudioRendererRenderingENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x000000 :hi #x020000
  (declare (ignore context))
  (if (not (nn-ar-valid-id-p renderer))
      rc-audio-invalid-handle
      (let* ((o (- renderer 1))
             (mev (aref *nn-ar-manual-ev* o)))
        (declare (type (unsigned-byte 32) o) (type (unsigned-byte 64) mev))
        (when (and (/= mev 0) (/= *nn-ar-signal-ev-fn* 0))
          (hook-call-guest *nn-ar-signal-ev-fn* mev 0 0 0))
        0)))

(defhook nnaudio-execute-renderer "_ZN2nn5audio29ExecuteAudioRendererRenderingENS0_19AudioRendererHandleE"
  :family nn-audio-renderer :ret :u32 :args ((renderer :addr) (context :addr))
  :key :sdk :lo #x030000 :hi #xFFFFFFFF)
