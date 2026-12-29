;; Wave 6 Switch 1 Horizon loader & services parity checks:
;;   1. loader/relocate: symbol-resolve, unresolved JUMP_SLOT lazy PLT0 vs untouched ABS64/GLOB_DAT, weak, RELR bounds
;;   2. loader/mod0: mod0-field signed underflow, BSS/eh_frame bounds, gnu-hash-count edge cases
;;   3. loader/nca, npdm, dump: unencrypted-sections key bypass, npdm > 0x4000 refusal, dump-find-section scan
;;   4. fsp-srv: IDeviceOperator IsSdCardInserted=1, promoted Open* errors, independent IEventNotifier handles
;;   5. vi: SET_PREALLOCATED_BUFFER clamped to remaining parcel bytes
;;   6. audio/audrdsp: manual renderer skip in audren-tick, 32->48 kHz resampling + *audio-volume* scaling,
;;                     4ch/6ch audout downmix, audout-append unmapped buffer guard
(in-package :os.horizon.ipc)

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
  (os.horizon::relocate-reset)
  (setq os.horizon::*mod-count* 1)
  (setf (aref os.horizon::*mod-base* 0) base
        (aref os.horizon::*mod-size* 0) #x100
        (aref os.horizon::*mod-symtab* 0) 0
        (aref os.horizon::*mod-strtab* 0) #x60
        (aref os.horizon::*mod-nsyms* 0) 4
        (aref os.horizon::*mod-relr* 0) #xA0
        (aref os.horizon::*mod-relrsz* 0) 16)
  (w6-put-str (+ base #x61) "undef_sym")
  (w6-put-str (+ base #x6C) "weak_sym")
  (w6-put-str (+ base #x76) "loc_sym")
  ;; sym 1: non-weak undefined (st_name=1, info=0x10, shndx=0)
  (ww32 (+ base #x18) 1) (ww8 (+ base #x1C) #x10)
  ;; sym 2: weak undefined (st_name=12, info=0x20, shndx=0)
  (ww32 (+ base #x30) 12) (ww8 (+ base #x34) #x20)
  ;; sym 3: local defined (st_name=22, info=0x00, shndx=1, value=0x40)
  (ww32 (+ base #x48) 22) (ww8 (+ base #x4C) 0) (ww16 (+ base #x4E) 1) (ww64 (+ base #x50) #x40)

  (multiple-value-bind (a3 s3) (os.horizon::symbol-resolve 0 3)
    (multiple-value-bind (a2 s2) (os.horizon::symbol-resolve 0 2)
      (multiple-value-bind (a1 s1) (os.horizon::symbol-resolve 0 1)
        (check "symbol-resolve local/weak/undef status"
               (list (= a3 (+ base #x40)) s3 a2 s2 a1 s1)
               '(t 0 0 1 0 2)))))

  ;; Unresolved JUMP_SLOT adds base to lazy stub; ABS64/GLOB_DAT stay untouched; weak adds addend
  (ww64 (+ base #x80) #x1234)
  (ww64 (+ base #x88) #xCAFEBABEDEADBEEF)
  (ww64 (+ base #x90) #x1122334455667788)
  (ww64 (+ base #x98) #xAAAAAAAAAAAAAAAA)
  (os.horizon::relocate-symbol 0 #x80 os.horizon::+r-jump-slot+ 1 0)
  (os.horizon::relocate-symbol 0 #x88 os.horizon::+r-abs64+ 1 #x99)
  (os.horizon::relocate-symbol 0 #x90 os.horizon::+r-glob-dat+ 1 #x77)
  (os.horizon::relocate-symbol 0 #x98 os.horizon::+r-abs64+ 2 #x55)
  (check "relocate-symbol JUMP_SLOT vs ABS64/GLOB_DAT vs weak"
         (list (= (wr64 (+ base #x80)) (+ base #x1234))
               (wr64 (+ base #x88))
               (wr64 (+ base #x90))
               (wr64 (+ base #x98)))
         '(t #xCAFEBABEDEADBEEF #x1122334455667788 #x55))

  ;; RELR bounds: 0xC0 in bounds -> relocated; 0x100 (end 0x108 > mod-size 0x100) skipped
  (setq os.horizon::*rel-relr* 0)
  (ww64 (+ base #xA0) #xC0)
  (ww64 (+ base #xA8) #x100)
  (ww64 (+ base #xC0) #x40)
  (ww64 (+ base #x100) #x40)
  (os.horizon::relocate-relr 0)
  (check "relocate-relr honors module size boundary"
         (list os.horizon::*rel-relr* (= (wr64 (+ base #xC0)) (+ base #x40)) (wr64 (+ base #x100)))
         '(1 t #x40)))

(format t "~%---- 2. loader/mod0 signed displacement, BSS bounds and GNU hash~%")
(let ((base (+ +buf+ #x11000)))
  (w6-bzero base #x400)
  (os.horizon::relocate-reset)
  (setq os.horizon::*mod-count* 1)
  (setf (aref os.horizon::*mod-base* 0) base
        (aref os.horizon::*mod-size* 0) #x200
        (aref os.horizon::*mod-text* 0) 0
        (aref os.horizon::*mod-text-size* 0) #x200)
  ;; Header +4 points to MOD0 at +0x40; dyn=+0x20 -> +0x60 (DT_NULL), bss=[0, +0x80], eh=[0, 0]
  (ww32 (+ base 4) #x40)
  (ww32 (+ base #x40) #x30444F4D)
  (ww32 (+ base #x44) #x20)
  (ww32 (+ base #x48) 0)
  (ww32 (+ base #x4C) #x80)
  (check "valid MOD0 reads ok" (os.horizon::mod0-read 0) os.horizon::fmt-ok)

  ;; Signed underflow in dyn (-0x100 from +0x40 < 0) -> #xFFFFFFFFFFFFFFFF and fmt-e-format
  (ww32 (+ base #x44) #xFFFFFF00)
  (check "mod0-field underflow refused"
         (list (os.horizon::mod0-field base #x40 4 0) (os.horizon::mod0-read 0))
         (list #xFFFFFFFFFFFFFFFF os.horizon::fmt-e-format))

  ;; Out-of-bounds bss_end (> *mod-size* 0x200)
  (ww32 (+ base #x44) #x20)
  (ww32 (+ base #x48) #x40)
  (ww32 (+ base #x4C) #x300)
  (check "mod0-read rejects bss_end > module size"
         (os.horizon::mod0-read 0) os.horizon::fmt-e-format)

  ;; gnu-hash-count edge cases at base + 0x100 within image #x200
  (let ((h #x100))
    (ww32 (+ base h 0) 1)   ; nbuckets
    (ww32 (+ base h 4) 4)   ; symoffset
    (ww32 (+ base h 8) 1)   ; bloom_size
    (ww32 (+ base h 12) 0)  ; bloom_shift
    ;; buckets at h + 16 + 8 = h + 24; chains at h + 28
    (ww32 (+ base h 24) 0)
    (check "gnu-hash-count empty buckets returns symoffset" (os.horizon::gnu-hash-count base h #x200) 4)
    (ww32 (+ base h 24) 2)
    (check "gnu-hash-count last < symoffset returns 0" (os.horizon::gnu-hash-count base h #x200) 0)
    (ww32 (+ base h 24) 4)
    (ww32 (+ base h 28) 2) ; even (bit 0 = 0), runs past image
    (check "gnu-hash-count unterminated chain returns 0"
           (os.horizon::gnu-hash-count base h (+ h 32)) 0)))

(format t "~%---- 3. loader/nca, npdm, dump section scan~%")
(let ((top os.horizon::*stage-top*)
      (f (os.horizon::stage-alloc #x4004)))
  (dotimes (i #x4004) (mem-write 8 (+ f i) 0))
  (mem-write 8 f (char-code #\M)) (mem-write 8 (+ f 1) (char-code #\E))
  (mem-write 8 (+ f 2) (char-code #\T)) (mem-write 8 (+ f 3) (char-code #\A))
  (check "npdm > 0x4000 refused" (os.horizon::npdm-read f #x4004) os.horizon::fmt-e-format)
  (setq os.horizon::*stage-top* top))

(let ((top os.horizon::*stage-top*))
  (os.horizon::nca-reset)
  (let ((hdr (os.horizon::stage-alloc os.horizon::nca-header-bytes)))
    (dotimes (i os.horizon::nca-header-bytes) (mem-write 8 (+ hdr i) 0))
    (setf (aref os.horizon::*nca-hdr* 0) hdr
          (aref os.horizon::*nca-size* 0) #x10000
          (aref os.horizon::*nca-plain* 0) 0)
    ;; Section 2 present: media offsets [8..12) => [0x1000..0x1800), fsType=2(PFS0 at +2), hashType=2(+3), crypt=1(+4)
    (mem-write 32 (+ hdr #x240 (* #x10 2)) 8 :le)
    (mem-write 32 (+ hdr #x244 (* #x10 2)) 12 :le)
    (let ((fsh (os.horizon::nca-fsh 0 2)))
      (mem-write 8 (+ fsh 2) 2)
      (mem-write 8 (+ fsh 3) 2)
      (mem-write 8 (+ fsh 4) 1))
    (check "nca-any-encrypted-p false and nca-key-setup ok for CRYPT_NONE"
           (list (os.horizon::nca-any-encrypted-p 0) (os.horizon::nca-key-setup 0))
           (list nil os.horizon::fmt-ok))
    (check "dump-find-section locates PFS0 in section 2"
           (os.horizon::dump-find-section 0 2) 2)
    ;; Mark section 2 as CRYPT_CTR (3)
    (mem-write 8 (+ (os.horizon::nca-fsh 0 2) 4) 3)
    (check "nca-any-encrypted-p true for CRYPT_CTR" (os.horizon::nca-any-encrypted-p 0) t))
  (os.horizon::nca-reset)
  (setq os.horizon::*stage-top* top))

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
       (ask *w6-fsp* "OpenFileSystemWithId_10" 0) os.horizon.service::rc-fs-partition-not-found)
(request 4 64 '(0 0 0 0))
(check "OpenSaveDataInternalStorageFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenSaveDataInternalStorageFileSystem" 0) os.horizon.service::rc-fs-partition-not-found)
(request 4 80 (make-list 18 :initial-element 0))
(check "OpenSaveDataMetaFile returns PathNotFound"
       (ask *w6-fsp* "OpenSaveDataMetaFile" 0) os.horizon.service::rc-fs-path-not-found)
(request 4 101 '(0))
(check "OpenBaseFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenBaseFileSystem" 0) os.horizon.service::rc-fs-partition-not-found)
(request 4 130 '(0))
(check "OpenCustomStorageFileSystem returns PartitionNotFound"
       (ask *w6-fsp* "OpenCustomStorageFileSystem" 0) os.horizon.service::rc-fs-partition-not-found)
(request 4 207 '(0 0 0 0))
(check "OpenDataFileSystemByDataId returns PartitionNotFound"
       (ask *w6-fsp* "OpenDataFileSystemByDataId" 0) os.horizon.service::rc-fs-partition-not-found)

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
                 (aref os.horizon.service::*vi-lwidth* 0)
                 (aref os.horizon.service::*vi-lheight* 0)
                 (aref os.horizon.service::*vi-lformat* 0))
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
(setq os.horizon.service::*audren-next* (+ (sched::clock-now) 5000))
(sched::clock-skip 5000)
(os.horizon.service::audren-tick (sched::clock-now))
(check "manual renderer skipped by auto audren-tick" (aref os.horizon.service::*ar-frames* 0) 0)

;; Non-48 kHz resampling (32 kHz, 160 frames -> 240 stereo frames) + volume scaling
(setf (aref os.horizon.service::*ard-rate* 0) 32000
      (aref os.horizon.service::*ard-frame* 0) 160
      (aref os.horizon.service::*ard-device* 0) 1)
(dotimes (i 160)
  (setf (aref os.horizon.service::*ard-stereo* (* i 2)) (* i 100)
        (aref os.horizon.service::*ard-stereo* (+ (* i 2) 1)) (- (* i 100))))
(os.horizon.service::ard-host-begin)
(os.horizon.service::ard-host-add 0)
(setq os.horizon.service::*audio-volume* #x3F000000)
(os.horizon.service::ard-host-end (os.horizon.service::bits-f32 os.horizon.service::*audio-volume*))
(check "32kHz 160 frames resampled to 240 stereo frames (480 samples)"
       (list os.horizon.service::*ard-host-n*
             (zerop (aref os.horizon.service::*ard-host* 0))
             (> (aref os.horizon.service::*ard-host* 478) 0.45))
       '(480 t t))

;; audout unmapped buffer rejection and 4ch/6ch downmix
(defparameter *w6-aom* (open-service "audout:u"))
(put-string (+ +buf+ #x4100) "DeviceOut" #x100)
(request 4 1 '(48000 4 0 0) :pid t :copy (list #xFFFF8001)
         :a (list (list (+ +buf+ #x4100) #x100)) :b (list (list (+ +buf+ #x4200) #x100)))
(ask *w6-aom* "OpenAudioOut 4ch" 4)
(defparameter *w6-ao4* (first *handles*))
(check "audout-append rejects unmapped non-zero buffer"
       (os.horizon.service::audout-append 0 #x1234 #x40000000 #x28) #x499)

;; 4ch and 6ch surround downmix produce exact stereo s16 frames scaled by *audio-volume* (0.5)
;; (input PCM normalized by /32768, output quantized by aud-f32-s16 using *32767)
(let ((pcm4 (+ +buf+ #x5000)) (pcm6 (+ +buf+ #x5200))
      (p0 (lib::aout-pos)))
  ;; 4ch: FL=1000, FR=2000, RL=1000, RR=4000 -> L=trunc(853.5*32767/32768)=853, R=trunc(2414*32767/32768)=2413
  (ww16 pcm4 1000) (ww16 (+ pcm4 2) 2000) (ww16 (+ pcm4 4) 1000) (ww16 (+ pcm4 6) 4000)
  (os.horizon.service::audout-mix-pcm pcm4 4 #x3F800000 0 1)
  (let* ((p1 (lib::aout-pos))
         (f4 (+ lib::*aout-ea* (* 4 (mod p0 lib::*aout-frames*))))
         (l4 (sext 16 (mem-read 16 f4 :le)))
         (r4 (sext 16 (mem-read 16 (+ f4 2) :le))))
    ;; 6ch: FL=1000, FR=2000, FC=4000, LFE=8000, RL=1000, RR=4000
    ;; mid = 0.707*4000 + 0.251*8000 = 4836 -> L=trunc(3271.5*32767/32768)=3271, R=trunc(4832*32767/32768)=4831
    (ww16 pcm6 1000) (ww16 (+ pcm6 2) 2000) (ww16 (+ pcm6 4) 4000)
    (ww16 (+ pcm6 6) 8000) (ww16 (+ pcm6 8) 1000) (ww16 (+ pcm6 10) 4000)
    (os.horizon.service::audout-mix-pcm pcm6 6 #x3F800000 0 1)
    (let* ((p2 (lib::aout-pos))
           (f6 (+ lib::*aout-ea* (* 4 (mod p1 lib::*aout-frames*))))
           (l6 (sext 16 (mem-read 16 f6 :le)))
           (r6 (sext 16 (mem-read 16 (+ f6 2) :le))))
      (check "audout-mix-pcm 4ch and 6ch stereo downmix"
             (list (- p1 p0) l4 r4 (- p2 p1) l6 r6)
             '(1 853 2413 1 3271 4831)))))

(format t "~%---- 7. ngc ProfanityFilterOption 0x18-byte request compatibility~%")
(defparameter *w6-ngc* (open-service "ngc:u"))
(put-string +buf+ "hello" 6)
(put-string (+ +buf+ #x100) "xxxxxxxx" 9)
(request 4 1 '(#xFFFF 0 0 0 0 0) :a (list (list +buf+ 6)))
(check "ngc Check accepts 0x18-byte request" (list (ask *w6-ngc* "ngc Check 0x18" 1) (reply32 0)) '(0 0))
(request 4 2 '(#xFFFF 0 0 0 0 0) :a (list (list +buf+ 6)) :b (list (list (+ +buf+ #x100) 9)))
(check "ngc Mask accepts 0x18-byte request"
       (list (ask *w6-ngc* "ngc Mask 0x18" 1) (reply32 0) (guest-string (+ +buf+ #x100) 9))
       '(0 0 "hello"))

(format t "~%---- 8. fsp-srv promoted configuration and info handlers~%")
(request 4 630 '(0))
(ask *w6-fsp* "SetSdCardAccessibility 0" 0)
(request 4 631 '())
(check "IsSdCardAccessible tracks SetSdCardAccessibility"
       (list (ask *w6-fsp* "IsSdCardAccessible 0" 1) (logand (reply32 0) #xFF))
       '(0 0))
(request 4 630 '(1))
(ask *w6-fsp* "SetSdCardAccessibility 1" 0)
(request 4 1004 '(3))
(ask *w6-fsp* "SetGlobalAccessLogMode 3" 0)
(request 4 1005 '())
(check "GetGlobalAccessLogMode returns 3"
       (list (ask *w6-fsp* "GetGlobalAccessLogMode" 1) (reply32 0))
       '(0 3))
(request 4 1003 '())
(check "DisableAutoSaveDataCreation ok" (ask *w6-fsp* "DisableAutoSaveDataCreation" 0) 0)
(request 4 800 '())
(check "GetAndClearErrorInfo zeroes 0x80 bytes"
       (list (ask *w6-fsp* "GetAndClearErrorInfo" 32) (reply32 0) (reply32 31))
       '(0 0 0))
(dotimes (i #x80) (ww8 (+ +buf+ #x600 i) #xAA))
(request 4 800 '() :c (list (list (+ +buf+ #x600) #x80)))
(check "GetAndClearErrorInfo zeroes [21.0+] 0x1A C buffer"
       (list (ask *w6-fsp* "GetAndClearErrorInfo 21.0+" 32) (wr32 (+ +buf+ #x600)) (wr32 (+ +buf+ #x67C)))
       '(0 0 0))
(request 4 1009 '())
(check "GetAndClearMemoryReportInfo zeroes 0x80 bytes"
       (list (ask *w6-fsp* "GetAndClearMemoryReportInfo" 32) (reply32 0) (reply32 31))
       '(0 0 0))
(request 4 1012 '(0))
(check "GetFsStackUsage returns 0"
       (list (ask *w6-fsp* "GetFsStackUsage" 1) (reply32 0))
       '(0 0))

(format t "~%---- 9. promoted apm, bpc:b/bpc:r, clkrst, psm:manu, and pl:sys handlers~%")
(defparameter *w6-apm* (open-service "apm"))
(request 4 7 '())
(check "apm IManager GetCurrentPerformanceConfiguration"
       (list (ask *w6-apm* "apm GetCurrentPerformanceConfiguration" 1) (reply32 0))
       '(0 #x00020003))
(request 4 2 '())
(check "apm IManager GetThrottlingState" (ask *w6-apm* "apm GetThrottlingState" 10) 0)
(let* ((priv-obj (obj-new (iface-of "nn::apm::IManagerPrivileged") 0))
       (priv-h (session-new priv-obj))
       (apm-ses (ask-h priv-h 0 '() "IManagerPrivileged OpenSession")))
  (request 4 1 '(1))
  (check "IManagerPrivileged session GetPerformanceConfiguration"
         (list (ask apm-ses "apm priv GetPerformanceConfiguration" 1) (reply32 0))
         '(0 #x00020003)))

(defparameter *w6-bpcb* (open-service "bpc:b"))
(request 4 0 '())
(check "bpc:b GetSleepButtonState" (list (ask *w6-bpcb* "GetSleepButtonState" 1) (logand (reply32 0) #xFF)) '(0 0))
(defparameter *w6-bpcbev* (ask-h *w6-bpcb* 1 '() "GetPowerButtonEvent"))
(check "bpc:b GetPowerButtonEvent valid" (/= *w6-bpcbev* 0) t)

(defparameter *w6-bpcr* (open-service "bpc:r"))
(request 4 0 '())
(check "bpc:r GetRtcTime non-zero wall clock" (list (ask *w6-bpcr* "GetRtcTime initial" 2) (> (reply64 0) 0)) '(0 t))
(request 4 1 '(#x12345678 0))
(ask *w6-bpcr* "SetRtcTime" 0)
(request 4 0 '())
(check "bpc:r GetRtcTime reads set value" (list (ask *w6-bpcr* "GetRtcTime after set" 2) (reply64 0)) '(0 #x12345678))
(request 4 2 '())
(check "bpc:r GetRtcResetDetected" (list (ask *w6-bpcr* "GetRtcResetDetected" 1) (logand (reply32 0) #xFF)) '(0 0))
(request 4 4 '(1))
(check "bpc:r SetUpRtcResetOnShutdown" (ask *w6-bpcr* "SetUpRtcResetOnShutdown" 0) 0)

(defparameter *w6-psmmanu* (open-service "psm:manu"))
(request 4 0 '())
(check "psm:manu EnableVdd50StateControl" (ask *w6-psmmanu* "EnableVdd50StateControl" 0) 0)
(request 4 2 '(1))
(check "psm:manu SetVdd50State"
       (list (ask *w6-psmmanu* "SetVdd50State" 0) os.horizon.service::*si-psm-vdd50-en* os.horizon.service::*si-psm-vdd50-state*)
       '(0 1 1))
(request 4 1 '())
(check "psm:manu DisableVdd50StateControl"
       (list (ask *w6-psmmanu* "DisableVdd50StateControl" 0) os.horizon.service::*si-psm-vdd50-en*)
       '(0 0))

(let* ((imm-obj (obj-new (iface-of "nn::clkrst::IImmediateManager") 0))
       (imm-h (session-new imm-obj))
       (clk-ses (ask-h imm-h 0 '(1 0) "clkrst IImmediateManager OpenSession")))
  (request 4 7 '(#x2FAF0800))
  (ask clk-ses "clkrst SetClockRate" 0)
  (request 4 8 '())
  (check "clkrst IImmediateManager session SetClockRate/GetClockRate"
         (list (ask clk-ses "clkrst GetClockRate" 1) (reply32 0))
         '(0 #x2FAF0800)))

(let* ((plsys-obj (obj-new (iface-of "nn::pl::detail::IPlatformServiceManagerForSystem") 0))
       (plsys-h (session-new plsys-obj)))
  (request 4 0 '(0))
  (check "pl:sys RequestLoad" (ask plsys-h "pl:sys RequestLoad" 0) 0)
  (request 4 1 '(0))
  (check "pl:sys GetLoadState=1" (list (ask plsys-h "pl:sys GetLoadState" 1) (reply32 0)) '(0 1))
  (request 4 4 '())
  (let ((pl-shm (ask-h plsys-h 4 '() "pl:sys GetSharedMemoryNativeHandle")))
    (check "pl:sys GetSharedMemoryNativeHandle valid" (/= pl-shm 0) t)))

(format t "~%---- 10. am and acc promoted/stub handlers~%")
(defparameter *w6-am* (open-service "appletOE"))
(defparameter *w6-proxy* (ask-h *w6-am* 0 '(0 0) "OpenApplicationProxy" :pid t :copy '(#xFFFF8001)))
(defparameter *w6-csg* (ask-h *w6-proxy* 0 '() "GetCommonStateGetter"))
(defparameter *w6-self* (ask-h *w6-proxy* 1 '() "GetSelfController"))
(defparameter *w6-dispc* (ask-h *w6-proxy* 4 '() "GetDisplayController"))
(defparameter *w6-wind* (ask-h *w6-proxy* 10 '() "GetProcessWindingController"))
(request 4 2 '())
(check "am GetThisAppletKind=0" (list (ask *w6-csg* "GetThisAppletKind" 2) (reply64 0)) '(0 0))
(request 4 8 '())
(check "am GetBootMode=0" (list (ask *w6-csg* "GetBootMode" 1) (logand (reply32 0) #xFF)) '(0 0))
(request 4 68 '())
(check "am GetBuiltInDisplayType=0" (list (ask *w6-csg* "GetBuiltInDisplayType" 1) (reply32 0)) '(0 0))
(request 4 66 '(1))
(ask *w6-csg* "SetCpuBoostMode 1" 0)
(request 4 67 '())
(ask *w6-csg* "CancelCpuBoostMode" 0)
(request 4 91 '())
(check "am CancelCpuBoostMode restores Config7" (list (ask *w6-csg* "GetCurrentPerformanceConfiguration" 1) (reply32 0)) '(0 #x00020003))
(request 4 13 '(#x00010001))
(check "am SetFocusHandlingMode updates state"
       (list (ask *w6-self* "SetFocusHandlingMode" 0) os.horizon.service::*am-focus-notify* os.horizon.service::*am-focus-bg* os.horizon.service::*am-focus-suspend*)
       '(0 1 0 1))
(defparameter *w6-cap* (ask-h *w6-dispc* 10 '() "AcquireLastApplicationCaptureBuffer"))
(check "am IDisplayController AcquireLastApplicationCaptureBuffer" (/= *w6-cap* 0) t)
(request 4 22 '())
(check "am IDisplayController AcquireLastApplicationCaptureSharedBuffer"
       (list (ask *w6-dispc* "AcquireLastApplicationCaptureSharedBuffer" 2) (reply64 0))
       '(0 0))
(request 4 0 '())
(check "am IProcessWindingController GetLaunchReason" (list (ask *w6-wind* "GetLaunchReason" 1) (reply32 0)) '(0 0))

(defparameter *w6-accsu* (open-service "acc:su"))
(defparameter *w6-accuid* (list #x89ABCDEF #x01234567 #x76543210 #xFEDCBA98))
(defparameter *w6-baas-sys* (ask-h *w6-accsu* 102 *w6-accuid* "GetBaasAccountManagerForSystemService"))
(defparameter *w6-baas-adm* (ask-h *w6-accsu* 250 *w6-accuid* "GetBaasAccountAdministrator"))
(request 4 120 '())
(check "acc baas sys GetNintendoAccountId non-zero" (list (ask *w6-baas-sys* "GetNintendoAccountId" 2) (/= (reply64 0) 0)) '(0 t))
(request 4 132 '(60))
(let ((async-sys (ask-h *w6-baas-sys* 132 '(60) "RefreshNintendoAccountUserResourceCacheAsyncIfSecondsElapsed")))
  (check "acc baas sys RefreshIfSecondsElapsed returns needed=1 and async"
         (list (logand (reply32 0) #xFF) (/= async-sys 0))
         '(1 t))
  (request 4 1 '())
  (check "acc IAsyncContext Cancel" (ask async-sys "IAsyncContext Cancel" 0) 0))
(let ((async-adm (ask-h *w6-baas-adm* 401 '(0 0) "RefreshServiceEntryRequirementCacheForOnlinePlayAsync")))
  (check "acc baas adm RefreshServiceEntryRequirementCacheForOnlinePlayAsync" (/= async-adm 0) t))
