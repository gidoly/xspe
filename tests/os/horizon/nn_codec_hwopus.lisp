;; nn_codec_hwopus.lisp - Switch (nx) native nn::codec Hardware Opus Decoder hooks
;; (src/os/horizon/nn/codec.lisp, backed by os.horizon.service's hwopus pool & lib.opus).
(in-package :os.horizon.nn)

(defconstant +hwopus-scratch+ #x06200000)
(defparameter *cpu* (make-a64))

(defun check-eq (label got want)
  (unless (equal got want)
    (error "~A: got ~S, expected ~S" label got want))
  (format t "ok: ~A~%" label))

(defun hwopus-test-fnv (name)
  (let ((h #xCBF29CE484222325))
    (loop for c across name
          do (setq h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001B3))))
    h))

;; 1. hook-find resolves all 23 unique nn::codec Hardware Opus mangled symbols (64-bit Pvm + 32-bit Pvj)
(let ((syms '("_ZN2nn5codec19HardwareOpusDecoder10InitializeEiiPvm"
              "_ZN2nn5codec19HardwareOpusDecoder10SetContextEPKvm"
              "_ZN2nn5codec19HardwareOpusDecoder8FinalizeEv"
              "_ZNK2nn5codec19HardwareOpusDecoder17GetWorkBufferSizeEii"
              "_ZN2nn5codec19HardwareOpusDecoder17DecodeInterleavedEPmPiPsmPKvm"
              "_ZN2nn5codec30HardwareOpusMultiStreamDecoder10InitializeEiiiiPKhPvm"
              "_ZN2nn5codec30HardwareOpusMultiStreamDecoder10SetContextEPKvm"
              "_ZN2nn5codec30HardwareOpusMultiStreamDecoder17DecodeInterleavedEPmPiPsmPKvm"
              "_ZN2nn5codec30HardwareOpusMultiStreamDecoder8FinalizeEv"
              "_ZNK2nn5codec30HardwareOpusMultiStreamDecoder17GetWorkBufferSizeEiiii"
              "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiPvmi"
              "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiPvji"
              "_ZN2nn5codec33DecodeOpusInterleavedWithHardwareEPNS0_23HardwareOpusDecoderTypeEPmPiPsmPKvm"
              "_ZN2nn5codec33DecodeOpusInterleavedWithHardwareEPNS0_23HardwareOpusDecoderTypeEPjPiPsjPKvj"
              "_ZN2nn5codec40InitializeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeEiiiiPKhPvmi"
              "_ZN2nn5codec40InitializeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeEiiiiPKhPvji"
              "_ZN2nn5codec44DecodeOpusMultiStreamInterleavedWithHardwareEPNS0_34HardwareOpusMultiStreamDecoderTypeEPmPiPsmPKvm"
              "_ZN2nn5codec44DecodeOpusMultiStreamInterleavedWithHardwareEPNS0_34HardwareOpusMultiStreamDecoderTypeEPjPiPsjPKvj"
              "_ZN2nn5codec38FinalizeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeE"
              "_ZN2nn5codec36GetHardwareOpusDecoderWorkBufferSizeEii"
              "_ZN2nn5codec36GetHardwareOpusDecoderWorkBufferSizeEiii"
              "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiii"
              "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiiii"))
      (found 0))
  (dolist (s syms)
    (let ((idx (hook-find (hwopus-test-fnv s) (length s))))
      (when (>= idx 0) (incf found))))
  (check-eq "hook-find resolves all 23 hwopus symbols" found 23))

;; 2. GetHardwareOpusDecoderWorkBufferSize & GetHardwareOpusMultiStreamDecoderWorkBufferSize
(check-eq "work buffer size 48kHz stereo" (hk/hwopus-work-size *cpu* 48000 2) #xE000)
(check-eq "work buffer size 48kHz stereo dsp" (hk/hwopus-work-size-dsp *cpu* 48000 2 0) #x2000)
(check-eq "work buffer size invalid rate" (hk/hwopus-work-size *cpu* 44100 2) 0)
(check-eq "work buffer size invalid channels 3" (hk/hwopus-work-size *cpu* 48000 3) 0)
(check-eq "work buffer size invalid channels 0" (hk/hwopus-work-size *cpu* 48000 0) 0)
(check-eq "multi work buffer size 5.1ch" (hk/hwopus-multi-work-size *cpu* 48000 6 4 2) #x26000)

;; 3. HardwareOpusDecoder class Initialize -> SetContext -> DecodeInterleaved -> Finalize
(let ((obj (+ +hwopus-scratch+ #x100))
      (work (+ +hwopus-scratch+ #x200))
      (pkt (+ +hwopus-scratch+ #x300))
      (consumed (+ +hwopus-scratch+ #x400))
      (samples (+ +hwopus-scratch+ #x408))
      (pcm (+ +hwopus-scratch+ #x1000))
      (silence '(0 0 0 3 0 0 0 0 #xF8 #xFF #xFF)))
  (dotimes (i #x40) (ww8 (+ obj i) 0))
  (loop for b in silence for i from 0 do (ww8 (+ pkt i) b))
  (check-eq "class init 48kHz stereo" (hk/hwopus-class-init *cpu* obj 48000 2 work #xE000) 0)
  (check-eq "class init flag set" (wr8 (+ obj 8)) 1)
  (check-eq "class init rate stored" (wr32 (+ obj #xC)) 48000)
  (check-eq "class init channels stored" (wr32 (+ obj #x10)) 2)
  (check-eq "class set context" (hk/hwopus-class-set-context *cpu* obj work 16) 0)
  (check-eq "class decode short input" (hk/hwopus-class-decode *cpu* obj consumed samples pcm #x4000 pkt 4) 6)
  (check-eq "class decode short output" (hk/hwopus-class-decode *cpu* obj consumed samples pcm 16 pkt (length silence)) 7)
  (ww64 consumed 0)
  (ww32 samples 0)
  (check-eq "class decode silence" (hk/hwopus-class-decode *cpu* obj consumed samples pcm #x4000 pkt (length silence)) 0)
  (check-eq "class decode consumed" (wr64 consumed) (length silence))
  (check-eq "class decode samples" (wr32 samples) 960)
  (hk/hwopus-class-finalize *cpu* obj)
  (check-eq "class finalize clears flag" (wr8 (+ obj 8)) 0)
  (check-eq "class finalize frees slot" (hwopus-nn-find obj) hwopus-max-decoders))

;; 4. HardwareOpusMultiStreamDecoder class Initialize -> SetContext -> Finalize
(let ((obj (+ +hwopus-scratch+ #x5000))
      (map-ea (+ +hwopus-scratch+ #x5100))
      (work (+ +hwopus-scratch+ #x5200))
      (ch-map '(0 4 1 2 3 5)))
  (dotimes (i #x40) (ww8 (+ obj i) 0))
  (loop for b in ch-map for i from 0 do (ww8 (+ map-ea i) b))
  (check-eq "multi class init 5.1ch" (hk/hwopus-class-multi-init *cpu* obj 48000 6 4 2 map-ea work #x26000) 0)
  (check-eq "multi class init flag set" (wr8 (+ obj 8)) 1)
  (check-eq "multi class init streams" (wr32 (+ obj #x14)) 4)
  (check-eq "multi class init stereo" (wr32 (+ obj #x18)) 2)
  (check-eq "multi class set context" (hk/hwopus-class-set-context *cpu* obj work 16) 0)
  (hk/hwopus-class-multi-finalize *cpu* obj)
  (check-eq "multi class finalize clears flag" (wr8 (+ obj 8)) 0)
  (check-eq "multi class finalize frees slot" (hwopus-nn-find obj) hwopus-max-decoders))

;; 5. C-style timed HardwareOpusDecoderType Initialize -> Reset -> Decode -> Finalize
(let ((dec (+ +hwopus-scratch+ #x6000))
      (work (+ +hwopus-scratch+ #x6100))
      (pkt (+ +hwopus-scratch+ #x6200))
      (consumed (+ +hwopus-scratch+ #x6300))
      (samples (+ +hwopus-scratch+ #x6308))
      (pcm (+ +hwopus-scratch+ #x7000))
      (silence '(0 0 0 3 0 0 0 0 #xF8 #xFF #xFF)))
  (dotimes (i #x40) (ww8 (+ dec i) 0))
  (loop for b in silence for i from 0 do (ww8 (+ pkt i) b))
  (check-eq "timed init 48kHz stereo" (hk/hwopus-init-timed *cpu* dec 48000 2 work #xE000 0) 0)
  (check-eq "timed init object word set" (> (wr64 dec) 0) t)
  (hk/codec-decoder-reset *cpu* dec)
  (check-eq "timed reset sets flag" (wr8 (+ dec #x28)) 1)
  (check-eq "timed decode after reset" (hk/hwopus-decode-timed *cpu* dec consumed samples pcm #x4000 pkt (length silence)) 0)
  (check-eq "timed decode clears reset flag" (wr8 (+ dec #x28)) 0)
  (check-eq "timed decode samples" (wr32 samples) 960)
  (hk/codec-decoder-finalize *cpu* dec)
  (check-eq "timed finalize clears header" (wr64 dec) 0)
  (check-eq "timed finalize frees slot" (hwopus-nn-find dec) hwopus-max-decoders))

;; 6. SDK 5 reset must not overwrite byte +0x28; unknown finalize falls through to hook-original
(let ((dec5 (+ +hwopus-scratch+ #x8000))
      (work (+ +hwopus-scratch+ #x8100))
      (pkt (+ +hwopus-scratch+ #x8200))
      (consumed (+ +hwopus-scratch+ #x8300))
      (samples (+ +hwopus-scratch+ #x8308))
      (pcm (+ +hwopus-scratch+ #x9000))
      (unknown (+ +hwopus-scratch+ #xA000))
      (silence '(0 0 0 3 0 0 0 0 #xF8 #xFF #xFF)))
  (dotimes (i #x40) (ww8 (+ dec5 i) 0))
  (ww8 (+ dec5 #x28) #xA5)
  (loop for b in silence for i from 0 do (ww8 (+ pkt i) b))
  (check-eq "sdk5 init 48kHz stereo" (hk/hwopus-init *cpu* dec5 48000 2 work #xE000 0) 0)
  (let ((slot5 (hwopus-nn-find dec5)))
    (check-eq "sdk5 reset keeps guest byte +0x28"
              (progn (hk/codec-decoder-reset *cpu* dec5) (wr8 (+ dec5 #x28))) #xA5)
    (check-eq "sdk5 reset marks internal pending flag" (aref *hwopus-nn-reset-pend* slot5) 1)
    (check-eq "sdk5 decode clears pending reset"
              (progn (hk/hwopus-decode *cpu* dec5 consumed samples pcm #x4000 pkt (length silence))
                     (aref *hwopus-nn-reset-pend* slot5)) 0)
    (ww64 unknown #xDEADBEEF)
    (let ((saved-tramp (aref *hook-site-tramp* *hook-site*))
          (saved-pc-set *hook-pc-set*))
      (setf (aref *hook-site-tramp* *hook-site*) 1
            *hook-pc-set* 0)
      (hk/codec-decoder-finalize *cpu* unknown)
      (check-eq "unknown finalize falls through to hook-original" *hook-pc-set* 1)
      (setf (aref *hook-site-tramp* *hook-site*) saved-tramp
            *hook-pc-set* saved-pc-set))
    (check-eq "unknown finalize leaves guest object untouched" (wr64 unknown) #xDEADBEEF)
    (check-eq "unknown finalize leaves owned slot open" (hwopus-nn-find dec5) slot5))
  (hk/codec-decoder-finalize *cpu* dec5)
  (check-eq "sdk5 finalize frees slot" (hwopus-nn-find dec5) hwopus-max-decoders))
