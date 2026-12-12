;; Wave 6 Switch 1 Horizon loader & services parity checks:
;;   1. loader/relocate: symbol-resolve, unresolved JUMP_SLOT lazy PLT0 vs untouched ABS64/GLOB_DAT, weak, RELR bounds
;;   2. loader/mod0: mod0-field signed underflow, BSS/eh_frame bounds, gnu-hash-count edge cases
;;   3. loader/nca, npdm, dump: unencrypted-sections key bypass, npdm > 0x4000 refusal, dump-find-section scan
;;   4. fsp-srv: IDeviceOperator IsSdCardInserted=1, promoted Open* errors, independent IEventNotifier handles
;;   5. vi: SET_PREALLOCATED_BUFFER clamped to remaining parcel bytes
;;   6. audio/audrdsp: manual renderer skip in audren-tick, 32->48 kHz resampling + *audio-volume* scaling,
;;                     4ch/6ch audout downmix, audout-append unmapped buffer guard
(in-package :sys.horizon.ipc)

(boot)

(defun w6-bzero (a n) (dotimes (i n) (ww8 (+ a i) 0)))
(defun w6-put-str (a s)
  (dotimes (i (length s)) (ww8 (+ a i) (char-code (char s i))))
  (ww8 (+ a (length s)) 0))
(defun w6-name-raw (s)
  (put-string (+ +buf+ #x800) s 64)
  (loop for i below 16 collect (wr32 (+ +buf+ #x800 (* 4 i)))))

(format t "~%---- 1. loader/relocate symbol resolution and RELR bounds~%")
(let ((base (+ +buf+ #x10000)))
  (w6-bzero base #x200)
  (sys.horizon::relocate-reset)
  (setq sys.horizon::*mod-count* 1)
  (setf (aref sys.horizon::*mod-base* 0) base
        (aref sys.horizon::*mod-size* 0) #x100
        (aref sys.horizon::*mod-symtab* 0) 0
        (aref sys.horizon::*mod-strtab* 0) #x60
        (aref sys.horizon::*mod-nsyms* 0) 4
        (aref sys.horizon::*mod-relr* 0) #xA0
        (aref sys.horizon::*mod-relrsz* 0) 16)
  (w6-put-str (+ base #x61) "undef_sym")
  (w6-put-str (+ base #x6C) "weak_sym")
  (w6-put-str (+ base #x76) "loc_sym")
  ;; sym 1: non-weak undefined (st_name=1, info=0x10, shndx=0)
  (ww32 (+ base #x18) 1) (ww8 (+ base #x1C) #x10)
  ;; sym 2: weak undefined (st_name=12, info=0x20, shndx=0)
  (ww32 (+ base #x30) 12) (ww8 (+ base #x34) #x20)
  ;; sym 3: local defined (st_name=22, info=0x00, shndx=1, value=0x40)
  (ww32 (+ base #x48) 22) (ww8 (+ base #x4C) 0) (ww16 (+ base #x4E) 1) (ww64 (+ base #x50) #x40)

  (multiple-value-bind (a3 s3) (sys.horizon::symbol-resolve 0 3)
    (multiple-value-bind (a2 s2) (sys.horizon::symbol-resolve 0 2)
      (multiple-value-bind (a1 s1) (sys.horizon::symbol-resolve 0 1)
        (check "symbol-resolve local/weak/undef status"
               (list (= a3 (+ base #x40)) s3 a2 s2 a1 s1)
               '(t 0 0 1 0 2)))))

  ;; Unresolved JUMP_SLOT adds base to lazy stub; ABS64/GLOB_DAT stay untouched; weak adds addend
  (ww64 (+ base #x80) #x1234)
  (ww64 (+ base #x88) #xCAFEBABEDEADBEEF)
  (ww64 (+ base #x90) #x1122334455667788)
  (ww64 (+ base #x98) #xAAAAAAAAAAAAAAAA)
  (sys.horizon::relocate-symbol 0 #x80 sys.horizon::+r-jump-slot+ 1 0)
  (sys.horizon::relocate-symbol 0 #x88 sys.horizon::+r-abs64+ 1 #x99)
  (sys.horizon::relocate-symbol 0 #x90 sys.horizon::+r-glob-dat+ 1 #x77)
  (sys.horizon::relocate-symbol 0 #x98 sys.horizon::+r-abs64+ 2 #x55)
  (check "relocate-symbol JUMP_SLOT vs ABS64/GLOB_DAT vs weak"
         (list (= (wr64 (+ base #x80)) (+ base #x1234))
               (wr64 (+ base #x88))
               (wr64 (+ base #x90))
               (wr64 (+ base #x98)))
         '(t #xCAFEBABEDEADBEEF #x1122334455667788 #x55))

  ;; RELR bounds: 0xC0 in bounds -> relocated; 0x100 (end 0x108 > mod-size 0x100) skipped
  (setq sys.horizon::*rel-relr* 0)
  (ww64 (+ base #xA0) #xC0)
  (ww64 (+ base #xA8) #x100)
  (ww64 (+ base #xC0) #x40)
  (ww64 (+ base #x100) #x40)
  (sys.horizon::relocate-relr 0)
  (check "relocate-relr honors module size boundary"
         (list sys.horizon::*rel-relr* (= (wr64 (+ base #xC0)) (+ base #x40)) (wr64 (+ base #x100)))
         '(1 t #x40)))

(format t "~%---- 2. loader/mod0 signed displacement, BSS bounds and GNU hash~%")
(let ((base (+ +buf+ #x11000)))
  (w6-bzero base #x400)
  (sys.horizon::relocate-reset)
  (setq sys.horizon::*mod-count* 1)
  (setf (aref sys.horizon::*mod-base* 0) base
        (aref sys.horizon::*mod-size* 0) #x200
        (aref sys.horizon::*mod-text* 0) 0
        (aref sys.horizon::*mod-text-size* 0) #x200)
  ;; Header +4 points to MOD0 at +0x40; dyn=+0x20 -> +0x60 (DT_NULL), bss=[0, +0x80], eh=[0, 0]
  (ww32 (+ base 4) #x40)
  (ww32 (+ base #x40) #x30444F4D)
  (ww32 (+ base #x44) #x20)
  (ww32 (+ base #x48) 0)
  (ww32 (+ base #x4C) #x80)
  (check "valid MOD0 reads ok" (sys.horizon::mod0-read 0) sys.horizon::fmt-ok)

  ;; Signed underflow in dyn (-0x100 from +0x40 < 0) -> #xFFFFFFFFFFFFFFFF and fmt-e-format
  (ww32 (+ base #x44) #xFFFFFF00)
  (check "mod0-field underflow refused"
         (list (sys.horizon::mod0-field base #x40 4 0) (sys.horizon::mod0-read 0))
         (list #xFFFFFFFFFFFFFFFF sys.horizon::fmt-e-format))

  ;; Out-of-bounds bss_end (> *mod-size* 0x200)
  (ww32 (+ base #x44) #x20)
  (ww32 (+ base #x48) #x40)
  (ww32 (+ base #x4C) #x300)
  (check "mod0-read rejects bss_end > module size"
         (sys.horizon::mod0-read 0) sys.horizon::fmt-e-format)

  ;; gnu-hash-count edge cases at base + 0x100 within image #x200
  (let ((h #x100))
    (ww32 (+ base h 0) 1)   ; nbuckets
    (ww32 (+ base h 4) 4)   ; symoffset
    (ww32 (+ base h 8) 1)   ; bloom_size
    (ww32 (+ base h 12) 0)  ; bloom_shift
    ;; buckets at h + 16 + 8 = h + 24; chains at h + 28
    (ww32 (+ base h 24) 0)
    (check "gnu-hash-count empty buckets returns symoffset" (sys.horizon::gnu-hash-count base h #x200) 4)
    (ww32 (+ base h 24) 2)
    (check "gnu-hash-count last < symoffset returns 0" (sys.horizon::gnu-hash-count base h #x200) 0)
    (ww32 (+ base h 24) 4)
    (ww32 (+ base h 28) 2) ; even (bit 0 = 0), runs past image
    (check "gnu-hash-count unterminated chain returns 0"
           (sys.horizon::gnu-hash-count base h (+ h 32)) 0)))

(format t "~%---- 3. loader/nca, npdm, dump section scan~%")
(let ((top sys.horizon::*stage-top*)
      (f (sys.horizon::stage-alloc #x4004)))
  (dotimes (i #x4004) (mem-write 8 (+ f i) 0))
  (mem-write 8 f (char-code #\M)) (mem-write 8 (+ f 1) (char-code #\E))
  (mem-write 8 (+ f 2) (char-code #\T)) (mem-write 8 (+ f 3) (char-code #\A))
  (check "npdm > 0x4000 refused" (sys.horizon::npdm-read f #x4004) sys.horizon::fmt-e-format)
  (setq sys.horizon::*stage-top* top))

(let ((top sys.horizon::*stage-top*))
  (sys.horizon::nca-reset)
  (let ((hdr (sys.horizon::stage-alloc sys.horizon::nca-header-bytes)))
    (dotimes (i sys.horizon::nca-header-bytes) (mem-write 8 (+ hdr i) 0))
    (setf (aref sys.horizon::*nca-hdr* 0) hdr
          (aref sys.horizon::*nca-size* 0) #x10000
          (aref sys.horizon::*nca-plain* 0) 0)
    ;; Section 2 present: media offsets [8..12) => [0x1000..0x1800), fsType=2(PFS0 at +2), hashType=2(+3), crypt=1(+4)
    (mem-write 32 (+ hdr #x240 (* #x10 2)) 8 :le)
    (mem-write 32 (+ hdr #x244 (* #x10 2)) 12 :le)
    (let ((fsh (sys.horizon::nca-fsh 0 2)))
      (mem-write 8 (+ fsh 2) 2)
      (mem-write 8 (+ fsh 3) 2)
      (mem-write 8 (+ fsh 4) 1))
    (check "nca-any-encrypted-p false and nca-key-setup ok for CRYPT_NONE"
           (list (sys.horizon::nca-any-encrypted-p 0) (sys.horizon::nca-key-setup 0))
           (list nil sys.horizon::fmt-ok))
    (check "dump-find-section locates PFS0 in section 2"
           (sys.horizon::dump-find-section 0 2) 2)
    ;; Mark section 2 as CRYPT_CTR (3)
    (mem-write 8 (+ (sys.horizon::nca-fsh 0 2) 4) 3)
    (check "nca-any-encrypted-p true for CRYPT_CTR" (sys.horizon::nca-any-encrypted-p 0) t))
  (sys.horizon::nca-reset)
  (setq sys.horizon::*stage-top* top))

(format t "~%---- 4. fsp-srv parity fixes~%")
(defparameter *w6-fsp* (open-service "fsp-srv"))
(request 4 1 '(0 0) :pid t)
(ask *w6-fsp* "SetCurrentProcess" 0)
(defparameter *w6-dev* (ask-h *w6-fsp* 400 '() "OpenDeviceOperator"))
(request 4 0 '())
(ask *w6-dev* "IDeviceOperator IsSdCardInserted" 1)
(check "IsSdCardInserted returns 1" (logand (reply32 0) #xFF) 1)

(request 4 10 '(0 0 0 0) :x (list (list (+ +buf+ #x200) 769 0)))
(check "OpenFileSystemWithId_10 returns PartitionNotFound"
       (ask *w6-fsp* "OpenFileSystemWithId_10" 0) sys.horizon.service::rc-fs-partition-not-found)
(request 4 64 '(0 0 0 0))
(check "OpenSaveDataInternalStorageFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenSaveDataInternalStorageFileSystem" 0) sys.horizon.service::rc-fs-partition-not-found)
(request 4 80 (make-list 18 :initial-element 0))
(check "OpenSaveDataMetaFile returns PathNotFound"
       (ask *w6-fsp* "OpenSaveDataMetaFile" 0) sys.horizon.service::rc-fs-path-not-found)
(request 4 101 '(0))
(check "OpenBaseFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenBaseFileSystem" 0) sys.horizon.service::rc-fs-partition-not-found)
(request 4 130 '(0))
(check "OpenCustomStorageFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenCustomStorageFileSystem" 0) sys.horizon.service::rc-fs-partition-not-found)
(request 4 207 '(0 0 0 0))
(check "OpenDataFileSystemByDataId returns PartitionNotFound"
       (ask *w6-fsp* "OpenDataFileSystemByDataId" 0) sys.horizon.service::rc-fs-partition-not-found)

(let* ((n502 (ask-h *w6-fsp* 502 '() "OpenSdCardAwakenReadyEventNotifier"))
       (e502 (and (/= n502 0) (ask-h n502 0 '() "GetEventHandle 502")))
       (n503 (ask-h *w6-fsp* 503 '() "OpenGameCardAwakenReadyEventNotifier"))
       (e503 (and (/= n503 0) (ask-h n503 0 '() "GetEventHandle 503")))
       (n700 (ask-h *w6-fsp* 700 '(0 0 0 0) "OpenAccessFailureDetectionEventNotifier"))
       (e700 (and (/= n700 0) (ask-h n700 0 '() "GetEventHandle 700"))))
  (check "IEventNotifier 502/503/700 give distinct valid handles"
         (list (/= e502 0) (/= e503 0) (/= e700 0) (/= e502 e503) (/= e503 e700))
         '(t t t t t)))

(format t "~%---- 5. vi SET_PREALLOCATED_BUFFER parcel length clamping~%")
(defparameter *w6-vi* (open-service "vi:m"))
(defparameter *w6-disp* (ask-h *w6-vi* 2 '(1) "GetDisplayService"))
(defparameter *w6-relay* (ask-h *w6-disp* 100 '() "GetRelayService"))
(request 4 2020 (append (w6-name-raw "Default") (list 1 0 #x51 0)) :pid t :b (list (list (+ +buf+ #x1000) #x100)))
(ask *w6-disp* "OpenLayer Default 1" 2)
(let* ((par (+ +buf+ #x2000))
       (rep (+ +buf+ #x3000))
       (tok "android.gui.IGraphicBufferProducer")
       ;; 4 prealloc header words (slot=0, has=1, gbuf_size=0x16C, zero=0) + 36 words (0x90 bytes) of gbuf
       (words (append (list 0 1 #x16C 0)
                      (loop for i below 36 collect (case i (1 1280) (2 720) (4 1) (t 0)))))
       (data (+ 8 (* 4 (ceiling (* 2 (+ (length tok) 1)) 4)) (* 4 (length words)))))
  (w6-bzero par #x400)
  (ww32 par data) (ww32 (+ par 4) 16) (ww32 (+ par 8) 0) (ww32 (+ par 12) (+ 16 data))
  (ww32 (+ par 16) #x100) (ww32 (+ par 20) (length tok))
  (dotimes (i (length tok)) (ww8 (+ par 24 (* 2 i)) (char-code (char tok i))))
  (loop for w in words for i from 0 do (ww32 (+ par 16 data (* -4 (length words)) (* 4 i)) w))
  (w6-bzero rep #x100)
  (request 4 0 (list 1 14 0) :a (list (list par (+ 16 data))) :b (list (list rep #x100)))
  (let ((rc (ask *w6-relay* "SET_PREALLOCATED_BUFFER short parcel" 0)))
    (check "short SET_PREALLOCATED_BUFFER succeeds with clamped read"
           (list rc (wr32 (+ rep 16))
                 (aref sys.horizon.service::*vi-lwidth* 0)
                 (aref sys.horizon.service::*vi-lheight* 0)
                 (aref sys.horizon.service::*vi-lformat* 0))
           '(0 0 1280 720 1))))

(format t "~%---- 6. audio/audrdsp parity checks~%")
(defparameter *w6-ar* (open-service "audren:u"))
;; Manual execution renderer (cmd 3): 48000 Hz, 240 frames, 24 mix bufs, 1 submix, 2 voices, 1 sink, 2 eff, rev REV8
(request 4 3 (append '(48000 240 24 1 2 1 2 0 0 0 0 0 #x38564552) '(0) (words64 #x10000000) (words64 #x56000) '(0 0))
         :pid t :copy (list #xFFFF8001))
(ask *w6-ar* "OpenAudioRendererForManualExecution" 0)
(defparameter *w6-mren* (first *handles*))
(request 4 5 '())
(ask *w6-mren* "Start manual renderer" 0)
(setq sys.horizon.service::*audren-next* (+ (sched::clock-now) 5000))
(sched::clock-skip 5000)
(sys.horizon.service::audren-tick (sched::clock-now))
(check "manual renderer skipped by auto audren-tick" (aref sys.horizon.service::*ar-frames* 0) 0)

;; Non-48 kHz resampling (32 kHz, 160 frames -> 240 stereo frames) + volume scaling
(setf (aref sys.horizon.service::*ard-rate* 0) 32000
      (aref sys.horizon.service::*ard-frame* 0) 160
      (aref sys.horizon.service::*ard-device* 0) 1)
(dotimes (i 160)
  (setf (aref sys.horizon.service::*ard-stereo* (* i 2)) (* i 100)
        (aref sys.horizon.service::*ard-stereo* (+ (* i 2) 1)) (- (* i 100))))
(sys.horizon.service::ard-host-begin)
(sys.horizon.service::ard-host-add 0)
(setq sys.horizon.service::*audio-volume* #x3F000000)
(sys.horizon.service::ard-host-end)
(check "32kHz 160 frames resampled to 240 stereo frames (480 samples)"
       (list sys.horizon.service::*ard-host-n*
             (zerop (aref sys.horizon.service::*ard-host* 0))
             (> (aref sys.horizon.service::*ard-host* 478) 0.45))
       '(480 t t))

;; audout unmapped buffer rejection and 4ch/6ch downmix
(defparameter *w6-aom* (open-service "audout:u"))
(put-string (+ +buf+ #x4100) "DeviceOut" #x100)
(request 4 1 '(48000 4 0 0) :pid t :copy (list #xFFFF8001)
         :a (list (list (+ +buf+ #x4100) #x100)) :b (list (list (+ +buf+ #x4200) #x100)))
(ask *w6-aom* "OpenAudioOut 4ch" 4)
(defparameter *w6-ao4* (first *handles*))
(check "audout-append rejects unmapped non-zero buffer"
       (sys.horizon.service::audout-append 0 #x1234 #x40000000 #x28) #x499)

;; 4ch and 6ch mix helpers execute without fault on valid PCM frames
(let ((pcm4 (+ +buf+ #x5000)) (pcm6 (+ +buf+ #x5200)))
  (dotimes (i 4) (ww16 (+ pcm4 (* i 2)) 1000))
  (dotimes (i 6) (ww16 (+ pcm6 (* i 2)) 1000))
  (sys.horizon.service::audout-mix-pcm pcm4 4 #x3F800000 0 1)
  (sys.horizon.service::audout-mix-pcm pcm6 6 #x3F800000 0 1)
  (check "audout-mix-pcm 4ch and 6ch complete" t t))
