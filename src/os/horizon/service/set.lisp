;;;; set.lisp - set and set:sys: the system's language, region, nickname, firmware version and settings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/set.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/set/settings_server.cpp,
;;;; settings_types.h, system_settings_server.cpp,
;;;; src/core/file_sys/system_archive/system_version.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2021 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's set.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * nn::settings::Language, 0 to 17, each with its LanguageCode (8
;;;;     characters, NUL-padded), the region of a console sold with it and
;;;;     its keyboard layout. *SET-LANGUAGE* is the system's (1, English
;;;;     (US); one out of range is taken as 1).
;;;;   * GetAvailableLanguageCodes (1) lists 15 at most, as before 4.0.0;
;;;;     GetAvailableLanguageCodes2 (5) all 18. Each writes as many as the
;;;;     buffer holds.
;;;;   * MakeLanguageCode (2): LanguageOutOfRange past 17.
;;;;   * GetDeviceNickName (11): "xspe", cut to leave room for the NUL.
;;;;   * GetFirmwareVersion (3, 4): 12.1.0, the version ScarletNX reports
;;;;     (whose languages are the 18 here), laid out as the SystemVersion
;;;;     archive holds it.
;;;;   * set:sys's settings are kept for the run, each at first as on a
;;;;     console fresh from the factory: the vibration's volume 1.0, the
;;;;     battery percentage on, the rest 0, the keyboard layout the
;;;;     language's until it is set.
;;;;   * GetSettingsItemValue (38): no setting is kept, the value is empty
;;;;     (size 0), as the @stub GetSettingsItemValueSize says.
;;;;
;;;;   * GetKeyCodeMap (7) and GetKeyCodeMap2 (9): the 4 KiB key code map
;;;;     of the language (UNVERIFIED, from ScarletNX).

(in-package :os.horizon.service)

;; the result: Switchbrew "Error codes", module 105, description << 9 | module
(defconstant rc-set-language-out-of-range #x4E269) ; 105-625 LanguageOutOfRange

(defconstant set-languages 18)
(defconstant set-languages-v1 15)  ; GetAvailableLanguageCodes, from before 4.0.0

;; the LanguageCode of each Language, its 8 bytes as a word
(declaim (type (simple-array (unsigned-byte 64) (18)) *set-code*)
         (type (simple-array (unsigned-byte 8) (18)) *set-region* *set-layout*))
(defparameter *set-code*
  (make-array 18 :element-type '(unsigned-byte 64)
                 :initial-contents '(#x616A             ; ja
                                     #x53552D6E65       ; en-US
                                     #x7266             ; fr
                                     #x6564             ; de
                                     #x7469             ; it
                                     #x7365             ; es
                                     #x4E432D687A       ; zh-CN
                                     #x6F6B             ; ko
                                     #x6C6E             ; nl
                                     #x7470             ; pt
                                     #x7572             ; ru
                                     #x57542D687A       ; zh-TW
                                     #x42472D6E65       ; en-GB
                                     #x41432D7266       ; fr-CA
                                     #x3931342D7365     ; es-419
                                     #x736E61482D687A   ; zh-Hans
                                     #x746E61482D687A   ; zh-Hant
                                     #x52422D7470)))    ; pt-BR
;; nn::settings::system::RegionCode: 0 Japan, 1 USA, 2 Europe, 4 HongKongTaiwanKorea, 5 China
(defparameter *set-region*
  (make-array 18 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 2 2 2 5 4 2 2 2 4 2 1 1 5 4 1)))
;; nn::settings::KeyboardLayout: 0 Japanese, 1 EnglishUs, 2 EnglishUsInternational, 3 EnglishUk, 4 French,
;; 5 FrenchCa, 6 Spanish, 7 SpanishLatin, 8 German, 9 Italian, 10 Portuguese, 11 Russian, 12 Korean,
;; 13 ChineseSimplified, 14 ChineseTraditional
(defparameter *set-layout*
  (make-array 18 :element-type '(unsigned-byte 8) :initial-contents '(0 1 4 8 9 6 13 12 2 10 11 14 3 5 7 13 14 10)))

;; the system's language, and set:sys's settings for the run
(declaim (type (unsigned-byte 32) *set-language* *set-color-set* *set-vibration* *set-keyboard-layout*
               *set-telemetry-ev* *set-fatal-ev* *set-vphym-ev* *set-chat-trans-ev* *set-push-notif-ev*)
         (type (signed-byte 64) *set-shutdown-rtc*)
         (type (unsigned-byte 8) *set-lock-screen* *set-quest* *set-battery-percentage* *set-speaker-auto-mute*
               *set-layout-set*))
(defparameter *set-language* 1)
(defparameter *set-telemetry-ev* event-max)
(defparameter *set-fatal-ev* event-max)
(defparameter *set-vphym-ev* event-max)
(defparameter *set-chat-trans-ev* event-max)
(defparameter *set-push-notif-ev* event-max)
(declaim (type (signed-byte 32) *set-region-override*)
         (type (simple-array (unsigned-byte 8) (128)) *set-nickname*)
         (type (simple-array (unsigned-byte 32) (4)) *set-audio-mode*))
(defparameter *set-region-override* -1)
(defparameter *set-nickname* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *set-audio-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *set-color-set* 0)            ; nn::settings::system::ColorSet: 0 BasicWhite
(defparameter *set-vibration* #x3F800000)   ; the volume, an f32's bits: 1.0
(defparameter *set-keyboard-layout* 0)
(defparameter *set-shutdown-rtc* 0)
(defparameter *set-lock-screen* 0)
(defparameter *set-quest* 0)
(defparameter *set-battery-percentage* 1)
(defparameter *set-speaker-auto-mute* 0)
(defparameter *set-layout-set* 0)

;; set's part of SERVICES-RESET (hooks.lisp)
(defun set-reset ()
  "set:sys's settings as on a console fresh from the factory"
  (setq *set-color-set* 0 *set-vibration* #x3F800000 *set-keyboard-layout* 0 *set-shutdown-rtc* 0
        *set-lock-screen* 0 *set-quest* 0 *set-battery-percentage* 1 *set-speaker-auto-mute* 0
        *set-layout-set* 0 *set-region-override* -1
        *set-telemetry-ev* event-max *set-fatal-ev* event-max *set-vphym-ev* event-max
        *set-chat-trans-ev* event-max *set-push-notif-ev* event-max)
  (dotimes (i 128) (setf (aref *set-nickname* i) 0))
  (dotimes (i nickname-length)
    (setf (aref *set-nickname* i) (ldb (byte 8 (* 8 i)) +nickname+)))
  (dotimes (i 4) (setf (aref *set-audio-mode* i) 1))
  nil)

(defmacro set-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun set-language ()
  (if (< *set-language* set-languages) *set-language* 1))

(defun set-list-languages (a size max)
  "up to MAX codes into the buffer of SIZE bytes at A, as many as fit -> how many"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) max))
  (if (= a 0)
      0
      (let ((n (min max (ash size -3))))
        (declare (type (unsigned-byte 32) n))
        (dotimes (i n) (ww64 (+ a (* 8 i)) (aref *set-code* i)))
        n)))

;; nn::settings::system::FirmwareVersion, 0x100 bytes as the SystemVersion
;; archive holds them: major, minor and micro at 0..2, the revision's major
;; and minor at 4 and 5, the platform at 0x08, the version hash at 0x28 (left
;; empty), the display version at 0x68 and the display title at 0x80
(defmacro define-firmware-version (&rest fields)
  (let ((bytes (make-array 256 :initial-element 0)))
    (loop for (off v) on fields by #'cddr
          do (if (stringp v)
                 (dotimes (i (length v)) (setf (aref bytes (+ off i)) (char-code (char v i))))
                 (setf (aref bytes off) v)))
    `(defun set-firmware-byte (i)
       "byte I of the firmware version"
       (declare (type (unsigned-byte 32) i))
       (case i
         ,@(loop for i from 0 below 256 unless (= (aref bytes i) 0) collect `(,i ,(aref bytes i)))
         (t 0)))))

(define-firmware-version 0 12 1 1 2 0 4 1 #x08 "NX" #x68 "12.1.0" #x80 "NintendoSDK Firmware for NX 12.1.0-1.0")

(defun set-firmware-version (a size)
  (declare (type (unsigned-byte 64) a size))
  (when (/= a 0)
    (dotimes (i (min size 256)) (ww8 (+ a i) (set-firmware-byte i))))
  nil)

(defconstant +nickname+ #x65707378)   ; "xspe"
(defconstant nickname-length 4)

;; UNVERIFIED: nn::kpr::KeyCodeMap tables ported from ScarletNX key_code_map.inc (set.c).
(defconstant set-kcm-bytes 14559)
(defconstant set-kcm-size #x1000)
(declaim (type (simple-array (unsigned-byte 8) (14559)) *set-kcm-bytes*)
         (type (simple-array (unsigned-byte 8) (18)) *set-kcm-id*)
         (type (simple-array (unsigned-byte 32) (14)) *set-kcm-off* *set-kcm-len*))
(defparameter *set-kcm-id*
  (make-array 18 :element-type '(unsigned-byte 8) :initial-contents '(0 1 2 3 4 5 6 7 1 8 9 10 11 12 13 6 10 8)))
(defparameter *set-kcm-off*
  (make-array 14 :element-type '(unsigned-byte 32) :initial-contents '(0 1940 3003 3866 4729 5792 6655 7318 8381 9244 10307 11770 12833 13696)))
(defparameter *set-kcm-len*
  (make-array 14 :element-type '(unsigned-byte 32) :initial-contents '(1940 1063 863 863 1063 863 663 1063 863 1063 1463 1063 863 863)))
(defparameter *set-kcm-bytes*
  (make-array 14559 :element-type '(unsigned-byte 8) :initial-contents '(
    #x07 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x88 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x61 #x30
    #x61 #x30 #xC1 #x30 #xC1 #x30 #x01 #x10 #x62 #x00 #x42 #x00 #x53 #x30 #x53 #x30 #xB3 #x30 #xB3 #x30 #x01 #x10 #x63 #x00
    #x43 #x00 #x5D #x30 #x5D #x30 #xBD #x30 #xBD #x30 #x01 #x10 #x64 #x00 #x44 #x00 #x57 #x30 #x57 #x30 #xB7 #x30 #xB7 #x30
    #x01 #x10 #x65 #x00 #x45 #x00 #x44 #x30 #x43 #x30 #xA4 #x30 #xA3 #x30 #x01 #x10 #x66 #x00 #x46 #x00 #x6F #x30 #x6F #x30
    #xCF #x30 #xCF #x30 #x01 #x10 #x67 #x00 #x47 #x00 #x4D #x30 #x4D #x30 #xAD #x30 #xAD #x30 #x01 #x10 #x68 #x00 #x48 #x00
    #x4F #x30 #x4F #x30 #xAF #x30 #xAF #x30 #x01 #x10 #x69 #x00 #x49 #x00 #x6B #x30 #x6B #x30 #xCB #x30 #xCB #x30 #x01 #x10
    #x6A #x00 #x4A #x00 #x7E #x30 #x7E #x30 #xDE #x30 #xDE #x30 #x01 #x10 #x6B #x00 #x4B #x00 #x6E #x30 #x6E #x30 #xCE #x30
    #xCE #x30 #x01 #x10 #x6C #x00 #x4C #x00 #x8A #x30 #x8A #x30 #xEA #x30 #xEA #x30 #x01 #x10 #x6D #x00 #x4D #x00 #x82 #x30
    #x82 #x30 #xE2 #x30 #xE2 #x30 #x01 #x10 #x6E #x00 #x4E #x00 #x7F #x30 #x7F #x30 #xDF #x30 #xDF #x30 #x01 #x10 #x6F #x00
    #x4F #x00 #x89 #x30 #x89 #x30 #xE9 #x30 #xE9 #x30 #x01 #x10 #x70 #x00 #x50 #x00 #x5B #x30 #x5B #x30 #xBB #x30 #xBB #x30
    #x01 #x10 #x71 #x00 #x51 #x00 #x5F #x30 #x5F #x30 #xBF #x30 #xBF #x30 #x01 #x10 #x72 #x00 #x52 #x00 #x59 #x30 #x59 #x30
    #xB9 #x30 #xB9 #x30 #x01 #x10 #x73 #x00 #x53 #x00 #x68 #x30 #x68 #x30 #xC8 #x30 #xC8 #x30 #x01 #x10 #x74 #x00 #x54 #x00
    #x4B #x30 #x4B #x30 #xAB #x30 #xAB #x30 #x01 #x10 #x75 #x00 #x55 #x00 #x6A #x30 #x6A #x30 #xCA #x30 #xCA #x30 #x01 #x10
    #x76 #x00 #x56 #x00 #x72 #x30 #x72 #x30 #xD2 #x30 #xD2 #x30 #x01 #x10 #x77 #x00 #x57 #x00 #x66 #x30 #x66 #x30 #xC6 #x30
    #xC6 #x30 #x01 #x10 #x78 #x00 #x58 #x00 #x55 #x30 #x55 #x30 #xB5 #x30 #xB5 #x30 #x01 #x10 #x79 #x00 #x59 #x00 #x93 #x30
    #x93 #x30 #xF3 #x30 #xF3 #x30 #x01 #x10 #x7A #x00 #x5A #x00 #x64 #x30 #x63 #x30 #xC4 #x30 #xC3 #x30 #x00 #x10 #x31 #x00
    #x21 #x00 #x6C #x30 #x6C #x30 #xCC #x30 #xCC #x30 #x00 #x10 #x32 #x00 #x22 #x00 #x75 #x30 #x75 #x30 #xD5 #x30 #xD5 #x30
    #x00 #x10 #x33 #x00 #x23 #x00 #x42 #x30 #x41 #x30 #xA2 #x30 #xA1 #x30 #x00 #x10 #x34 #x00 #x24 #x00 #x46 #x30 #x45 #x30
    #xA6 #x30 #xA5 #x30 #x00 #x10 #x35 #x00 #x25 #x00 #x48 #x30 #x47 #x30 #xA8 #x30 #xA7 #x30 #x00 #x10 #x36 #x00 #x26 #x00
    #x4A #x30 #x49 #x30 #xAA #x30 #xA9 #x30 #x00 #x10 #x37 #x00 #x27 #x00 #x84 #x30 #x83 #x30 #xE4 #x30 #xE3 #x30 #x00 #x10
    #x38 #x00 #x28 #x00 #x86 #x30 #x85 #x30 #xE6 #x30 #xE5 #x30 #x00 #x10 #x39 #x00 #x29 #x00 #x88 #x30 #x87 #x30 #xE8 #x30
    #xE7 #x30 #x00 #x10 #x30 #x00 #x00 #x00 #x8F #x30 #x92 #x30 #xEF #x30 #xF2 #x30 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x2D #x00 #x3D #x00 #x7B #x30 #x7B #x30
    #xDB #x30 #xDB #x30 #x00 #x10 #x5E #x00 #x7E #x00 #x78 #x30 #x78 #x30 #xD8 #x30 #xD8 #x30 #x00 #x10 #x40 #x00 #x60 #x00
    #x9E #xFF #x9E #xFF #x9E #xFF #x9E #xFF #x00 #x10 #x5B #x00 #x7B #x00 #x9F #xFF #x62 #xFF #x9F #xFF #x62 #xFF #x00 #x10
    #x5D #x00 #x7D #x00 #x80 #x30 #x63 #xFF #xE0 #x30 #x63 #xFF #x00 #x10 #x5D #x00 #x7D #x00 #x80 #x30 #x63 #xFF #xE0 #x30
    #x63 #xFF #x00 #x10 #x3B #x00 #x2B #x00 #x8C #x30 #x8C #x30 #xEC #x30 #xEC #x30 #x00 #x10 #x3A #x00 #x2A #x00 #x51 #x30
    #x51 #x30 #xB1 #x30 #xB1 #x30 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2C #x00
    #x3C #x00 #x6D #x30 #x64 #xFF #xCD #x30 #x64 #xFF #x00 #x10 #x2E #x00 #x3E #x00 #x8B #x30 #x61 #xFF #xEB #x30 #x61 #xFF
    #x00 #x10 #x2F #x00 #x3F #x00 #x81 #x30 #x65 #xFF #xE1 #x30 #x65 #xFF #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10
    #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00
    #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00
    #x32 #x00 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00
    #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00
    #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00
    #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20
    #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #x30 #x00 #x00 #x00
    #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x2E #x00 #x00 #x00 #x2E #x00 #x00 #x10 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x10 #x5C #x00 #x5F #x00 #x8D #x30 #x8D #x30 #xED #x30 #xED #x30 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x70 #xFF #x70 #xFF #x70 #xFF #x70 #xFF #x01 #x00 #x00 #x03
    #x05 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x61 #x00 #x41 #x00 #xE1 #x00 #xC1 #x00 #x01 #x10
    #x62 #x00 #x42 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #xA9 #x00 #xA2 #x00 #x03 #x10 #x64 #x00 #x44 #x00
    #xF0 #x00 #xD0 #x00 #x03 #x10 #x65 #x00 #x45 #x00 #xE9 #x00 #xC9 #x00 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x00 #x00
    #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x69 #x00
    #x49 #x00 #xED #x00 #xCD #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00
    #x00 #x00 #x03 #x10 #x6C #x00 #x4C #x00 #xF8 #x00 #xD8 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #xB5 #x00 #x00 #x00 #x03 #x10
    #x6E #x00 #x4E #x00 #xF1 #x00 #xD1 #x00 #x03 #x10 #x6F #x00 #x4F #x00 #xF3 #x00 #xD3 #x00 #x03 #x10 #x70 #x00 #x50 #x00
    #xF6 #x00 #xD6 #x00 #x03 #x10 #x71 #x00 #x51 #x00 #xE4 #x00 #xC4 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #xAE #x00 #x00 #x00
    #x01 #x10 #x73 #x00 #x53 #x00 #xDF #x00 #xA7 #x00 #x03 #x10 #x74 #x00 #x54 #x00 #xFE #x00 #xDE #x00 #x03 #x10 #x75 #x00
    #x55 #x00 #xFA #x00 #xDA #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x77 #x00 #x57 #x00 #xE5 #x00
    #xC5 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x79 #x00 #x59 #x00 #xFC #x00 #xDC #x00 #x03 #x10
    #x7A #x00 #x5A #x00 #xE6 #x00 #xC6 #x00 #x00 #x10 #x31 #x00 #x21 #x00 #xA1 #x00 #xB9 #x00 #x00 #x10 #x32 #x00 #x40 #x00
    #xB2 #x00 #x00 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #xB3 #x00 #x00 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #xA4 #x00 #xA3 #x00
    #x00 #x10 #x35 #x00 #x25 #x00 #xAC #x20 #x00 #x00 #x00 #x10 #x36 #x00 #x02 #x03 #xBC #x00 #x00 #x00 #x00 #x10 #x37 #x00
    #x26 #x00 #xBD #x00 #x00 #x00 #x00 #x10 #x38 #x00 #x2A #x00 #xBE #x00 #x00 #x00 #x00 #x10 #x39 #x00 #x28 #x00 #x18 #x20
    #x00 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x19 #x20 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #xA5 #x00 #x00 #x00
    #x00 #x10 #x3D #x00 #x2B #x00 #xD7 #x00 #xF7 #x00 #x00 #x10 #x5B #x00 #x7B #x00 #xAB #x00 #x00 #x00 #x00 #x10 #x5D #x00
    #x7D #x00 #xBB #x00 #x00 #x00 #x00 #x10 #x5C #x00 #x7C #x00 #xAC #x00 #xA6 #x00 #x00 #x10 #x5C #x00 #x7C #x00 #xAC #x00
    #xA6 #x00 #x00 #x10 #x3B #x00 #x3A #x00 #xB6 #x00 #xB0 #x00 #x00 #x10 #x0D #x03 #x0E #x03 #xB4 #x00 #xA8 #x00 #x00 #x10
    #x00 #x03 #x03 #x03 #x00 #x00 #x00 #x00 #x02 #x10 #x2C #x00 #x3C #x00 #xE7 #x00 #xC7 #x00 #x00 #x10 #x2E #x00 #x3E #x00
    #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x3F #x00 #xBF #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00
    #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00
    #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20
    #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF #x20 #x00 #x00 #x33 #x00
    #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00
    #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #xFF #x20 #x00 #x00
    #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00
    #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x2E #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00
    #x3D #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51
    #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x01 #x10 #x64 #x00 #x44
    #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #xAC #x20 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47
    #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x01 #x10 #x6A #x00 #x4A
    #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x01 #x10 #x2C #x00 #x3F
    #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00 #x01 #x10 #x70 #x00 #x50
    #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x00 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53
    #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x01 #x10 #x76 #x00 #x56
    #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x01 #x10 #x79 #x00 #x59
    #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00 #x01 #x10 #x26 #x00 #x31 #x00 #x00 #x00 #x01 #x10 #xE9 #x00 #x32
    #x00 #x03 #x03 #x01 #x10 #x22 #x00 #x33 #x00 #x23 #x00 #x01 #x10 #x27 #x00 #x34 #x00 #x7B #x00 #x01 #x10 #x28 #x00 #x35
    #x00 #x5B #x00 #x01 #x10 #x2D #x00 #x36 #x00 #x7C #x00 #x01 #x10 #xE8 #x00 #x37 #x00 #x00 #x03 #x01 #x10 #x5F #x00 #x38
    #x00 #x5C #x00 #x01 #x10 #xE7 #x00 #x39 #x00 #x5E #x00 #x01 #x10 #xE0 #x00 #x30 #x00 #x40 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x01 #x10 #x29 #x00 #xB0 #x00 #x5D #x00 #x01 #x10 #x3D #x00 #x2B
    #x00 #x7D #x00 #x01 #x10 #x02 #x03 #x08 #x03 #x00 #x00 #x01 #x10 #x24 #x00 #xA3 #x00 #xA4 #x00 #x01 #x10 #x2A #x00 #xB5
    #x00 #x00 #x00 #x01 #x10 #x2A #x00 #xB5 #x00 #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #x00 #x00 #x01 #x10 #xF9 #x00 #x25
    #x00 #x00 #x00 #x00 #x10 #xB2 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x3B #x00 #x2E #x00 #x00 #x00 #x01 #x10 #x3A #x00 #x2F
    #x00 #x00 #x00 #x01 #x10 #x21 #x00 #xA7 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A
    #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x33
    #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x36
    #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x39
    #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x00 #x10 #x3C #x00 #x3E
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D
    #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00
    #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x01 #x10 #x64 #x00 #x44 #x00
    #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #xAC #x20 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00
    #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x01 #x10 #x6A #x00 #x4A #x00
    #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00
    #xB5 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00 #x01 #x10 #x70 #x00 #x50 #x00
    #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x40 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00
    #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x01 #x10 #x76 #x00 #x56 #x00
    #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00
    #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x00 #x00 #x01 #x10 #x31 #x00 #x21 #x00 #x00 #x00 #x01 #x10 #x32 #x00 #x22 #x00
    #xB2 #x00 #x01 #x10 #x33 #x00 #xA7 #x00 #xB3 #x00 #x01 #x10 #x34 #x00 #x24 #x00 #x00 #x00 #x01 #x10 #x35 #x00 #x25 #x00
    #x00 #x00 #x01 #x10 #x36 #x00 #x26 #x00 #x00 #x00 #x01 #x10 #x37 #x00 #x2F #x00 #x7B #x00 #x01 #x10 #x38 #x00 #x28 #x00
    #x5B #x00 #x01 #x10 #x39 #x00 #x29 #x00 #x5D #x00 #x01 #x10 #x30 #x00 #x3D #x00 #x7D #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x01 #x10 #xDF #x00 #x3F #x00 #x5C #x00 #x00 #x10 #x01 #x03 #x00 #x03
    #x00 #x00 #x01 #x10 #xFC #x00 #xDC #x00 #x00 #x00 #x01 #x10 #x2B #x00 #x2A #x00 #x7E #x00 #x01 #x10 #x23 #x00 #x27 #x00
    #x00 #x00 #x01 #x10 #x23 #x00 #x27 #x00 #x00 #x00 #x01 #x10 #xF6 #x00 #xD6 #x00 #x00 #x00 #x01 #x10 #xE4 #x00 #xC4 #x00
    #x00 #x00 #x00 #x10 #x02 #x03 #xB0 #x00 #x00 #x00 #x01 #x10 #x2C #x00 #x3B #x00 #x00 #x00 #x01 #x10 #x2E #x00 #x3A #x00
    #x00 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00
    #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x33 #x00
    #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x36 #x00
    #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x39 #x00
    #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x2C #x00 #x00 #x00 #x00 #x10 #x3C #x00 #x3E #x00
    #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00
    #x3D #x01 #x00 #x00 #x03 #x05 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x00
    #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x00 #x00 #x01
    #x10 #x64 #x00 #x44 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #xAC #x20 #x00 #x00 #x01 #x10 #x66 #x00 #x46
    #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x00
    #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6B
    #x00 #x4B #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #x00
    #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00 #x00 #x00 #x01
    #x10 #x70 #x00 #x50 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x72 #x00 #x52
    #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x00
    #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x77
    #x00 #x57 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x00
    #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x31 #x00 #x21 #x00 #x00 #x00 #x00 #x00 #x00
    #x10 #x32 #x00 #x22 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x33 #x00 #xA3 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x34 #x00 #x24
    #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #xAC #x20 #x00 #x00 #x00 #x10 #x36 #x00 #x26 #x00 #x00 #x00 #x00
    #x00 #x00 #x10 #x37 #x00 #x2F #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x38 #x00 #x28 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x39
    #x00 #x29 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x30 #x00 #x3D #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x27 #x00 #x3F
    #x00 #x00 #x00 #x00 #x00 #x00 #x10 #xEC #x00 #x5E #x00 #x7E #x00 #x00 #x00 #x00 #x10 #xE8 #x00 #xE9 #x00 #x5B #x00 #x7B
    #x00 #x00 #x10 #x2B #x00 #x2A #x00 #x5D #x00 #x7D #x00 #x00 #x10 #xF9 #x00 #xA7 #x00 #x60 #x00 #x00 #x00 #x00 #x10 #xF9
    #x00 #xA7 #x00 #x60 #x00 #x00 #x00 #x00 #x10 #xF2 #x00 #xE7 #x00 #x40 #x00 #x00 #x00 #x00 #x10 #xE0 #x00 #xB0 #x00 #x23
    #x00 #x00 #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2C #x00 #x3B #x00 #x00 #x00 #x00 #x00 #x00
    #x10 #x2E #x00 #x3A #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D
    #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF
    #x20 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35
    #x00 #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #x37
    #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #xFF #x20 #x00
    #x00 #x30 #x00 #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2C #x00 #x00 #x00 #x2C #x00 #x00 #x10 #x3C #x00 #x3E #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x10 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x01 #x10 #x61 #x00 #x41 #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00
    #x01 #x10 #x64 #x00 #x44 #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #xAC #x20 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00
    #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00
    #x01 #x10 #x6A #x00 #x4A #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00
    #x01 #x10 #x6D #x00 #x4D #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00
    #x01 #x10 #x70 #x00 #x50 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x00 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00
    #x01 #x10 #x73 #x00 #x53 #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00
    #x01 #x10 #x76 #x00 #x56 #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00
    #x01 #x10 #x79 #x00 #x59 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00 #x00 #x10 #x31 #x00 #x21 #x00 #x7C #x00
    #x00 #x10 #x32 #x00 #x22 #x00 #x40 #x00 #x00 #x10 #x33 #x00 #xB7 #x00 #x23 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #x03 #x03
    #x00 #x10 #x35 #x00 #x25 #x00 #xAC #x20 #x00 #x10 #x36 #x00 #x26 #x00 #xAC #x00 #x00 #x10 #x37 #x00 #x2F #x00 #x00 #x00
    #x00 #x10 #x38 #x00 #x28 #x00 #x00 #x00 #x00 #x10 #x39 #x00 #x29 #x00 #x00 #x00 #x00 #x10 #x30 #x00 #x3D #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x27 #x00 #x3F #x00 #x00 #x00
    #x00 #x10 #xA1 #x00 #xBF #x00 #x00 #x00 #x00 #x10 #x00 #x03 #x02 #x03 #x5B #x00 #x00 #x10 #x2B #x00 #x2A #x00 #x5D #x00
    #x01 #x10 #xE7 #x00 #xC7 #x00 #x7D #x00 #x01 #x10 #xE7 #x00 #xC7 #x00 #x7D #x00 #x01 #x10 #xF1 #x00 #xD1 #x00 #x00 #x00
    #x00 #x10 #x01 #x03 #x08 #x03 #x7B #x00 #x00 #x10 #xBA #x00 #xAA #x00 #x5C #x00 #x00 #x10 #x2C #x00 #x3B #x00 #x00 #x00
    #x00 #x10 #x2E #x00 #x3A #x00 #x00 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00
    #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00
    #x00 #x10 #x3C #x00 #x3E #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x10 #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01
    #x10 #x61 #x00 #x41 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x01 #x10 #x64 #x00 #x44 #x00 #x01
    #x10 #x65 #x00 #x45 #x00 #x01 #x10 #x66 #x00 #x46 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x01
    #x10 #x69 #x00 #x49 #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x01
    #x10 #x6D #x00 #x4D #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x01 #x10 #x70 #x00 #x50 #x00 #x01
    #x10 #x71 #x00 #x51 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x01
    #x10 #x75 #x00 #x55 #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x01
    #x10 #x79 #x00 #x59 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x10 #x31 #x00 #x21 #x00 #x00 #x10 #x32 #x00 #x40 #x00 #x00
    #x10 #x33 #x00 #x23 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x00 #x10 #x36 #x00 #x5E #x00 #x00
    #x10 #x37 #x00 #x26 #x00 #x00 #x10 #x38 #x00 #x2A #x00 #x00 #x10 #x39 #x00 #x28 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x10 #x20 #x00 #x20 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x10 #x3D #x00 #x2B #x00 #x00 #x10 #x5B #x00 #x7B #x00 #x00
    #x10 #x5D #x00 #x7D #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x10 #x3B #x00 #x3A #x00 #x00
    #x10 #x27 #x00 #x22 #x00 #x00 #x10 #x60 #x00 #x7E #x00 #x00 #x10 #x2C #x00 #x3C #x00 #x00 #x10 #x2E #x00 #x3E #x00 #x00
    #x10 #x2F #x00 #x3F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x10 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #xFF
    #x20 #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #xFF
    #x20 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00
    #x10 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x11 #x00
    #x00 #x00 #x05 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x41 #x31 #x41 #x31
    #x01 #x10 #x62 #x00 #x42 #x00 #x60 #x31 #x60 #x31 #x01 #x10 #x63 #x00 #x43 #x00 #x4A #x31 #x4A #x31 #x01 #x10 #x64 #x00
    #x44 #x00 #x47 #x31 #x47 #x31 #x01 #x10 #x65 #x00 #x45 #x00 #x37 #x31 #x38 #x31 #x01 #x10 #x66 #x00 #x46 #x00 #x39 #x31
    #x39 #x31 #x01 #x10 #x67 #x00 #x47 #x00 #x4E #x31 #x4E #x31 #x01 #x10 #x68 #x00 #x48 #x00 #x57 #x31 #x57 #x31 #x01 #x10
    #x69 #x00 #x49 #x00 #x51 #x31 #x51 #x31 #x01 #x10 #x6A #x00 #x4A #x00 #x53 #x31 #x53 #x31 #x01 #x10 #x6B #x00 #x4B #x00
    #x4F #x31 #x4F #x31 #x01 #x10 #x6C #x00 #x4C #x00 #x63 #x31 #x63 #x31 #x01 #x10 #x6D #x00 #x4D #x00 #x61 #x31 #x61 #x31
    #x01 #x10 #x6E #x00 #x4E #x00 #x5C #x31 #x5C #x31 #x01 #x10 #x6F #x00 #x4F #x00 #x50 #x31 #x52 #x31 #x01 #x10 #x70 #x00
    #x50 #x00 #x54 #x31 #x56 #x31 #x01 #x10 #x71 #x00 #x51 #x00 #x42 #x31 #x43 #x31 #x01 #x10 #x72 #x00 #x52 #x00 #x31 #x31
    #x32 #x31 #x01 #x10 #x73 #x00 #x53 #x00 #x34 #x31 #x34 #x31 #x01 #x10 #x74 #x00 #x54 #x00 #x45 #x31 #x46 #x31 #x01 #x10
    #x75 #x00 #x55 #x00 #x55 #x31 #x55 #x31 #x01 #x10 #x76 #x00 #x56 #x00 #x4D #x31 #x4D #x31 #x01 #x10 #x77 #x00 #x57 #x00
    #x48 #x31 #x49 #x31 #x01 #x10 #x78 #x00 #x58 #x00 #x4C #x31 #x4C #x31 #x01 #x10 #x79 #x00 #x59 #x00 #x5B #x31 #x5B #x31
    #x01 #x10 #x7A #x00 #x5A #x00 #x4B #x31 #x4B #x31 #x00 #x10 #x31 #x00 #x21 #x00 #x31 #x00 #x21 #x00 #x00 #x10 #x32 #x00
    #x40 #x00 #x32 #x00 #x40 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #x33 #x00 #x23 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #x34 #x00
    #x24 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x35 #x00 #x25 #x00 #x00 #x10 #x36 #x00 #x5E #x00 #x36 #x00 #x5E #x00 #x00 #x10
    #x37 #x00 #x26 #x00 #x37 #x00 #x26 #x00 #x00 #x10 #x38 #x00 #x2A #x00 #x38 #x00 #x2A #x00 #x00 #x10 #x39 #x00 #x28 #x00
    #x39 #x00 #x28 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x30 #x00 #x29 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x2D #x00
    #x5F #x00 #x00 #x10 #x3D #x00 #x2B #x00 #x3D #x00 #x2B #x00 #x00 #x10 #x5B #x00 #x7B #x00 #x5B #x00 #x7B #x00 #x00 #x10
    #x5D #x00 #x7D #x00 #x5D #x00 #x7D #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x00 #x10 #x5C #x00 #x7C #x00
    #x5C #x00 #x7C #x00 #x00 #x10 #x3B #x00 #x3A #x00 #x3B #x00 #x3A #x00 #x00 #x10 #x27 #x00 #x22 #x00 #x27 #x00 #x22 #x00
    #x00 #x10 #x60 #x00 #x7E #x00 #x60 #x00 #x7E #x00 #x00 #x10 #x2C #x00 #x3C #x00 #x2C #x00 #x3C #x00 #x00 #x10 #x2E #x00
    #x3E #x00 #x2E #x00 #x3E #x00 #x00 #x10 #x2F #x00 #x3F #x00 #x2F #x00 #x3F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10
    #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00
    #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF #x20 #x00 #x00
    #x33 #x00 #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x20 #x00
    #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #xFF #x20
    #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #xFF #x20 #x00 #x00 #x30 #x00
    #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x2E #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00
    #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61
    #x00 #x41 #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x01 #x10 #x64
    #x00 #x44 #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #xAC #x20 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x01 #x10 #x67
    #x00 #x47 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x01 #x10 #x6A
    #x00 #x4A #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x01 #x10 #x6D
    #x00 #x4D #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00 #x01 #x10 #x70
    #x00 #x50 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x00 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x01 #x10 #x73
    #x00 #x53 #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x01 #x10 #x76
    #x00 #x56 #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x01 #x10 #x79
    #x00 #x59 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00 #x00 #x10 #x31 #x00 #x21 #x00 #x00 #x00 #x00 #x10 #x32
    #x00 #x22 #x00 #x40 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #xA3 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #xA7 #x00 #x00 #x10 #x35
    #x00 #x25 #x00 #x00 #x00 #x00 #x10 #x36 #x00 #x26 #x00 #x00 #x00 #x00 #x10 #x37 #x00 #x2F #x00 #x7B #x00 #x00 #x10 #x38
    #x00 #x28 #x00 #x5B #x00 #x00 #x10 #x39 #x00 #x29 #x00 #x5D #x00 #x00 #x10 #x30 #x00 #x3D #x00 #x7D #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10 #x27 #x00 #x3F #x00 #x00 #x00 #x00 #x10 #xAB
    #x00 #xBB #x00 #x00 #x00 #x00 #x10 #x2B #x00 #x2A #x00 #x08 #x03 #x00 #x10 #x01 #x03 #x00 #x03 #x00 #x00 #x00 #x10 #x03
    #x03 #x02 #x03 #x00 #x00 #x00 #x10 #x03 #x03 #x02 #x03 #x00 #x00 #x01 #x10 #xE7 #x00 #xC7 #x00 #x00 #x00 #x00 #x10 #xBA
    #x00 #xAA #x00 #x00 #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x10 #x2C #x00 #x3B #x00 #x00 #x00 #x00 #x10 #x2E
    #x00 #x3A #x00 #x00 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A
    #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #xFF #x20 #x00
    #x00 #x33 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00 #xFF #x20 #x00
    #x00 #x36 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #xFF #x20 #x00
    #x00 #x39 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x00 #x10 #x3C
    #x00 #x3E #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D
    #x00 #x3D #x00 #x3D #x09 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x11 #x10 #x61 #x00
    #x41 #x00 #x44 #x04 #x24 #x04 #x11 #x10 #x62 #x00 #x42 #x00 #x38 #x04 #x18 #x04 #x11 #x10 #x63 #x00 #x43 #x00 #x41 #x04
    #x21 #x04 #x11 #x10 #x64 #x00 #x44 #x00 #x32 #x04 #x12 #x04 #x11 #x10 #x65 #x00 #x45 #x00 #x43 #x04 #x23 #x04 #x11 #x10
    #x66 #x00 #x46 #x00 #x30 #x04 #x10 #x04 #x11 #x10 #x67 #x00 #x47 #x00 #x3F #x04 #x1F #x04 #x11 #x10 #x68 #x00 #x48 #x00
    #x40 #x04 #x20 #x04 #x11 #x10 #x69 #x00 #x49 #x00 #x48 #x04 #x28 #x04 #x11 #x10 #x6A #x00 #x4A #x00 #x3E #x04 #x1E #x04
    #x11 #x10 #x6B #x00 #x4B #x00 #x3B #x04 #x1B #x04 #x11 #x10 #x6C #x00 #x4C #x00 #x34 #x04 #x14 #x04 #x11 #x10 #x6D #x00
    #x4D #x00 #x4C #x04 #x2C #x04 #x11 #x10 #x6E #x00 #x4E #x00 #x42 #x04 #x22 #x04 #x11 #x10 #x6F #x00 #x4F #x00 #x49 #x04
    #x29 #x04 #x11 #x10 #x70 #x00 #x50 #x00 #x37 #x04 #x17 #x04 #x11 #x10 #x71 #x00 #x51 #x00 #x39 #x04 #x19 #x04 #x11 #x10
    #x72 #x00 #x52 #x00 #x3A #x04 #x1A #x04 #x11 #x10 #x73 #x00 #x53 #x00 #x4B #x04 #x2B #x04 #x11 #x10 #x74 #x00 #x54 #x00
    #x35 #x04 #x15 #x04 #x11 #x10 #x75 #x00 #x55 #x00 #x33 #x04 #x13 #x04 #x11 #x10 #x76 #x00 #x56 #x00 #x3C #x04 #x1C #x04
    #x11 #x10 #x77 #x00 #x57 #x00 #x46 #x04 #x26 #x04 #x11 #x10 #x78 #x00 #x58 #x00 #x47 #x04 #x27 #x04 #x11 #x10 #x79 #x00
    #x59 #x00 #x3D #x04 #x1D #x04 #x11 #x10 #x7A #x00 #x5A #x00 #x4F #x04 #x2F #x04 #x00 #x10 #x31 #x00 #x21 #x00 #x31 #x00
    #x21 #x00 #x00 #x10 #x32 #x00 #x40 #x00 #x32 #x00 #x22 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #x33 #x00 #x16 #x21 #x00 #x10
    #x34 #x00 #x24 #x00 #x34 #x00 #x3B #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x35 #x00 #x25 #x00 #x00 #x10 #x36 #x00 #x5E #x00
    #x36 #x00 #x3A #x00 #x00 #x10 #x37 #x00 #x26 #x00 #x37 #x00 #x3F #x00 #x00 #x10 #x38 #x00 #x2A #x00 #x38 #x00 #x2A #x00
    #x00 #x10 #x39 #x00 #x28 #x00 #x39 #x00 #x28 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x30 #x00 #x29 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x00 #x10
    #x2D #x00 #x5F #x00 #x2D #x00 #x5F #x00 #x00 #x10 #x3D #x00 #x2B #x00 #x3D #x00 #x2B #x00 #x10 #x10 #x5B #x00 #x7B #x00
    #x45 #x04 #x25 #x04 #x10 #x10 #x5D #x00 #x7D #x00 #x4A #x04 #x2A #x04 #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x2F #x00
    #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x2F #x00 #x10 #x10 #x3B #x00 #x3A #x00 #x36 #x04 #x16 #x04 #x10 #x10 #x27 #x00
    #x22 #x00 #x4D #x04 #x2D #x04 #x10 #x10 #x60 #x00 #x7E #x00 #x51 #x04 #x01 #x04 #x10 #x10 #x2C #x00 #x3C #x00 #x31 #x04
    #x11 #x04 #x10 #x10 #x2E #x00 #x3E #x00 #x4E #x04 #x2E #x04 #x00 #x10 #x2F #x00 #x3F #x00 #x2E #x00 #x2C #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00
    #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00
    #x32 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #xFF #x20
    #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00
    #x00 #x00 #x37 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00
    #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2C #x00 #x00 #x00 #x2C #x00 #x00 #x10 #x5C #x00
    #x7C #x00 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x61 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x07 #x31 #x00 #x00 #xE5 #x65 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x16
    #x31 #x00 #x00 #x08 #x67 #x00 #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x0F #x31 #x00 #x00 #xD1 #x91 #x00 #x00 #x01 #x10 #x64
    #x00 #x44 #x00 #x0E #x31 #x00 #x00 #x28 #x67 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #x0D #x31 #x00 #x00 #x34 #x6C #x00
    #x00 #x01 #x10 #x66 #x00 #x46 #x00 #x11 #x31 #x00 #x00 #x6B #x70 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x15 #x31 #x00
    #x00 #x1F #x57 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x18 #x31 #x00 #x00 #xF9 #x7A #x00 #x00 #x01 #x10 #x69 #x00 #x49
    #x00 #x1B #x31 #x00 #x00 #x08 #x62 #x00 #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x28 #x31 #x00 #x00 #x41 #x53 #x00 #x00 #x01
    #x10 #x6B #x00 #x4B #x00 #x1C #x31 #x00 #x00 #x27 #x59 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x20 #x31 #x00 #x00 #x2D
    #x4E #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #x29 #x31 #x00 #x00 #x00 #x4E #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x19
    #x31 #x00 #x00 #x13 #x5F #x00 #x00 #x01 #x10 #x6F #x00 #x4F #x00 #x1F #x31 #x00 #x00 #xBA #x4E #x00 #x00 #x01 #x10 #x70
    #x00 #x50 #x00 #x23 #x31 #x00 #x00 #xC3 #x5F #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x06 #x31 #x00 #x00 #x4B #x62 #x00
    #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x10 #x31 #x00 #x00 #xE3 #x53 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x0B #x31 #x00
    #x00 #x38 #x5C #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x14 #x31 #x00 #x00 #xFF #x5E #x00 #x00 #x01 #x10 #x75 #x00 #x55
    #x00 #x27 #x31 #x00 #x00 #x71 #x5C #x00 #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x12 #x31 #x00 #x00 #x73 #x59 #x00 #x00 #x01
    #x10 #x77 #x00 #x57 #x00 #x0A #x31 #x00 #x00 #x30 #x75 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x0C #x31 #x00 #x00 #xE3
    #x96 #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x17 #x31 #x00 #x00 #x5C #x53 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x08
    #x31 #x00 #x00 #x5A #x00 #x00 #x00 #x00 #x10 #x31 #x00 #x21 #x00 #x05 #x31 #x00 #x00 #x31 #x00 #x21 #x00 #x00 #x10 #x32
    #x00 #x40 #x00 #x09 #x31 #x00 #x00 #x32 #x00 #x40 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #xC7 #x02 #x00 #x00 #x33 #x00 #x23
    #x00 #x00 #x10 #x34 #x00 #x24 #x00 #xCB #x02 #x00 #x00 #x34 #x00 #x24 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x13 #x31 #x00
    #x00 #x35 #x00 #x25 #x00 #x00 #x10 #x36 #x00 #x5E #x00 #xCA #x02 #x00 #x00 #x36 #x00 #x5E #x00 #x00 #x10 #x37 #x00 #x26
    #x00 #xD9 #x02 #x00 #x00 #x37 #x00 #x26 #x00 #x00 #x10 #x38 #x00 #x2A #x00 #x1A #x31 #x00 #x00 #x38 #x00 #x2A #x00 #x00
    #x10 #x39 #x00 #x28 #x00 #x1E #x31 #x00 #x00 #x39 #x00 #x28 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x22 #x31 #x00 #x00 #x30
    #x00 #x29 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x20 #x00 #x20
    #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x26 #x31 #x00 #x00 #x2D #x00 #x5F #x00 #x00 #x10 #x3D #x00 #x2B #x00 #x3D #x00 #x2B
    #x00 #x3D #x00 #x2B #x00 #x00 #x10 #x5B #x00 #x7B #x00 #x5B #x00 #x7B #x00 #x5B #x00 #x7B #x00 #x00 #x10 #x5D #x00 #x7D
    #x00 #x5D #x00 #x7D #x00 #x5D #x00 #x7D #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x00
    #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x00 #x10 #x3B #x00 #x3A #x00 #x24 #x31 #x00 #x00 #x3B
    #x00 #x3A #x00 #x00 #x10 #x27 #x00 #x22 #x00 #x27 #x00 #x22 #x00 #x27 #x00 #x22 #x00 #x00 #x10 #x60 #x00 #x7E #x00 #x60
    #x00 #x7E #x00 #x60 #x00 #x7E #x00 #x00 #x10 #x2C #x00 #x3C #x00 #x1D #x31 #x00 #x00 #x2C #x00 #x3C #x00 #x00 #x10 #x2E
    #x00 #x3E #x00 #x21 #x31 #x00 #x00 #x2E #x00 #x3E #x00 #x00 #x10 #x2F #x00 #x3F #x00 #x25 #x31 #x00 #x00 #x2F #x00 #x3F
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F
    #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x2A #x00 #x00
    #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x2B #x00 #x2B
    #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00
    #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF #x20 #x00
    #x00 #x33 #x00 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00 #x34 #x00 #x00 #x00 #x34
    #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36
    #x00 #x00 #x00 #x36 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #xFF #x20 #x00 #x00 #x38
    #x00 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #x00 #x00 #x39 #x00 #xFF
    #x20 #x00 #x00 #x30 #x00 #x00 #x00 #x30 #x00 #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x2E #x00 #x00
    #x00 #x2E #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D
    #x00 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x03 #x05 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x03 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x03 #x10 #x61 #x00 #x41 #x00 #xE1 #x00 #xC1 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00 #x00 #x00 #x01 #x10
    #x63 #x00 #x43 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x64 #x00 #x44 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x65 #x00 #x45 #x00
    #xE9 #x00 #xC9 #x00 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x00 #x00
    #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x69 #x00 #x49 #x00 #xED #x00 #xCD #x00 #x01 #x10 #x6A #x00
    #x4A #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00
    #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00 #x00 #x00 #x03 #x10
    #x6F #x00 #x4F #x00 #xF3 #x00 #xD3 #x00 #x01 #x10 #x70 #x00 #x50 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00
    #x00 #x00 #x00 #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x00 #x00 #x00 #x00
    #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00 #x00 #x00 #x03 #x10 #x75 #x00 #x55 #x00 #xFA #x00 #xDA #x00 #x01 #x10 #x76 #x00
    #x56 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00
    #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00 #x00 #x00 #x00 #x10
    #x31 #x00 #x21 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x32 #x00 #x22 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x33 #x00 #xA3 #x00
    #x00 #x00 #x00 #x00 #x00 #x10 #x34 #x00 #x24 #x00 #xAC #x20 #x00 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x00 #x00 #x00 #x00
    #x00 #x10 #x36 #x00 #x5E #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x37 #x00 #x26 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x38 #x00
    #x2A #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x39 #x00 #x28 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x30 #x00 #x29 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00
    #x20 #x00 #x20 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x2B #x00 #x00 #x00 #x00 #x00
    #x00 #x10 #x5B #x00 #x7B #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x5D #x00 #x7D #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x23 #x00
    #x7E #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x23 #x00 #x7E #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3B #x00 #x3A #x00 #x00 #x00
    #x00 #x00 #x00 #x10 #x27 #x00 #x40 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x60 #x00 #xAC #x00 #xA6 #x00 #x00 #x00 #x00 #x10
    #x2C #x00 #x3C #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2E #x00 #x3E #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x3F #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00
    #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00 #x2D #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00
    #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00 #x31 #x00 #xFF #x20
    #x00 #x00 #x32 #x00 #x00 #x00 #x32 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #x33 #x00 #xFF #x20 #x00 #x00 #x34 #x00
    #x00 #x00 #x34 #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x20 #x00 #x35 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #x36 #x00
    #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00 #x37 #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #x38 #x00 #xFF #x20 #x00 #x00
    #x39 #x00 #x00 #x00 #x39 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00 #x30 #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00
    #x2E #x00 #x00 #x10 #x5C #x00 #x7C #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00
    #x00 #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00
    #x00 #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x01 #x10 #x64 #x00 #x44 #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #x00
    #x00 #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00
    #x00 #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00
    #x00 #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #xB5 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00
    #x00 #x01 #x10 #x6F #x00 #x4F #x00 #xA7 #x00 #x01 #x10 #x70 #x00 #x50 #x00 #xB6 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x00
    #x00 #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00
    #x00 #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00
    #x00 #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00
    #x00 #x00 #x10 #x31 #x00 #x21 #x00 #xB1 #x00 #x00 #x10 #x32 #x00 #x22 #x00 #x40 #x00 #x00 #x10 #x33 #x00 #x2F #x00 #xA3
    #x00 #x00 #x10 #x34 #x00 #x24 #x00 #xA2 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #xA4 #x00 #x00 #x10 #x36 #x00 #x3F #x00 #xAC
    #x00 #x00 #x10 #x37 #x00 #x26 #x00 #xA6 #x00 #x00 #x10 #x38 #x00 #x2A #x00 #xB2 #x00 #x00 #x10 #x39 #x00 #x28 #x00 #xB3
    #x00 #x00 #x10 #x30 #x00 #x29 #x00 #xBC #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20
    #x00 #x00 #x10 #x2D #x00 #x5F #x00 #xBD #x00 #x00 #x10 #x3D #x00 #x2B #x00 #xBE #x00 #x00 #x10 #x02 #x03 #x02 #x03 #x5B
    #x00 #x00 #x10 #x27 #x03 #x08 #x03 #x5D #x00 #x00 #x10 #x3C #x00 #x3E #x00 #x7D #x00 #x00 #x10 #x3C #x00 #x3E #x00 #x7D
    #x00 #x00 #x10 #x3B #x00 #x3A #x00 #x7E #x00 #x00 #x10 #x00 #x03 #x00 #x03 #x7B #x00 #x00 #x10 #x23 #x00 #x7C #x00 #x5C
    #x00 #x00 #x10 #x2C #x00 #x27 #x00 #xAF #x00 #x00 #x10 #x2E #x00 #x2E #x00 #x2D #x00 #x01 #x10 #xE9 #x00 #xC9 #x00 #x01
    #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D
    #x00 #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00
    #x00 #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00
    #x00 #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00
    #x00 #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00
    #x00 #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x00 #x10 #xAB #x00 #xBB #x00 #xB0 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00 #x3D #x01 #x00 #x00 #x01 #x04 #x00 #x00 #x00
    #x64 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x01 #x10 #x61 #x00 #x41 #x00 #x00 #x00 #x01 #x10 #x62 #x00 #x42 #x00 #x00 #x00
    #x01 #x10 #x63 #x00 #x43 #x00 #x00 #x00 #x01 #x10 #x64 #x00 #x44 #x00 #x00 #x00 #x01 #x10 #x65 #x00 #x45 #x00 #x00 #x00
    #x01 #x10 #x66 #x00 #x46 #x00 #x00 #x00 #x01 #x10 #x67 #x00 #x47 #x00 #x00 #x00 #x01 #x10 #x68 #x00 #x48 #x00 #x00 #x00
    #x01 #x10 #x69 #x00 #x49 #x00 #x00 #x00 #x01 #x10 #x6A #x00 #x4A #x00 #x00 #x00 #x01 #x10 #x6B #x00 #x4B #x00 #x00 #x00
    #x01 #x10 #x6C #x00 #x4C #x00 #x00 #x00 #x01 #x10 #x6D #x00 #x4D #x00 #x00 #x00 #x01 #x10 #x6E #x00 #x4E #x00 #x00 #x00
    #x01 #x10 #x6F #x00 #x4F #x00 #x00 #x00 #x01 #x10 #x70 #x00 #x50 #x00 #x00 #x00 #x01 #x10 #x71 #x00 #x51 #x00 #x40 #x00
    #x01 #x10 #x72 #x00 #x52 #x00 #x00 #x00 #x01 #x10 #x73 #x00 #x53 #x00 #x00 #x00 #x01 #x10 #x74 #x00 #x54 #x00 #x00 #x00
    #x01 #x10 #x75 #x00 #x55 #x00 #x00 #x00 #x01 #x10 #x76 #x00 #x56 #x00 #x00 #x00 #x01 #x10 #x77 #x00 #x57 #x00 #x00 #x00
    #x01 #x10 #x78 #x00 #x58 #x00 #x00 #x00 #x01 #x10 #x79 #x00 #x59 #x00 #x00 #x00 #x01 #x10 #x7A #x00 #x5A #x00 #x00 #x00
    #x00 #x10 #x31 #x00 #x21 #x00 #x00 #x00 #x00 #x10 #x32 #x00 #x22 #x00 #x00 #x00 #x00 #x10 #x33 #x00 #x23 #x00 #x00 #x00
    #x00 #x10 #x34 #x00 #x24 #x00 #x00 #x00 #x00 #x10 #x35 #x00 #x25 #x00 #x00 #x00 #x00 #x10 #x36 #x00 #x26 #x00 #x00 #x00
    #x00 #x10 #x37 #x00 #x2F #x00 #x00 #x00 #x00 #x10 #x38 #x00 #x28 #x00 #x00 #x00 #x00 #x10 #x39 #x00 #x29 #x00 #x00 #x00
    #x00 #x10 #x30 #x00 #x3D #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x20 #x00 #x20 #x00 #x20 #x00
    #x00 #x10 #x27 #x00 #x3F #x00 #x5C #x00 #x00 #x10 #xBF #x00 #xA1 #x00 #x00 #x00 #x00 #x10 #x01 #x03 #x08 #x03 #x00 #x00
    #x00 #x10 #x2B #x00 #x2A #x00 #x7E #x00 #x00 #x10 #x7D #x00 #x5D #x00 #x00 #x03 #x00 #x10 #x7D #x00 #x5D #x00 #x00 #x03
    #x01 #x10 #xF1 #x00 #xD1 #x00 #x00 #x00 #x00 #x10 #x7B #x00 #x5B #x00 #x02 #x03 #x00 #x10 #x7C #x00 #xB0 #x00 #xAC #x00
    #x00 #x10 #x2C #x00 #x3B #x00 #x00 #x00 #x00 #x10 #x2E #x00 #x3A #x00 #x00 #x00 #x00 #x10 #x2D #x00 #x5F #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x10 #x2F #x00 #x2F #x00 #x2F #x00 #x00 #x10 #x2A #x00 #x2A #x00 #x2A #x00 #x00 #x10 #x2D #x00 #x2D #x00 #x2D #x00
    #x00 #x10 #x2B #x00 #x2B #x00 #x2B #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x31 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x32 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x33 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x34 #x00 #x00 #x00
    #xFF #x20 #x20 #x00 #x35 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x36 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x37 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x38 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x39 #x00 #x00 #x00 #xFF #x20 #x00 #x00 #x30 #x00 #x00 #x00
    #xFF #x20 #x00 #x00 #x2E #x00 #x00 #x00 #x00 #x10 #x3C #x00 #x3E #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x10 #x3D #x00 #x3D #x00 #x3D)))

(defun set-key-code-map (a size)
  "the language's key code map (0x1000 bytes, zero-padded) into A of SIZE bytes"
  (declare (type (unsigned-byte 64) a size))
  (let* ((k (aref *set-kcm-id* (set-language)))
         (off (aref *set-kcm-off* k))
         (len (aref *set-kcm-len* k))
         (n (min size set-kcm-size))
         (copy-len (min n len)))
    (declare (type (unsigned-byte 32) k off len) (type (unsigned-byte 64) n copy-len))
    (dotimes (i copy-len) (ww8 (+ a i) (aref *set-kcm-bytes* (+ off i))))
    (dotimes (i (- n copy-len)) (ww8 (+ a copy-len i) 0)))
  nil)

(defipc-command "nn::settings::ISettingsServer" 0 "GetLanguageCode"
  :outs ((code "nn::settings::LanguageCode"))
  (out-put code 8 (aref *set-code* (set-language)))
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 1 "GetAvailableLanguageCodes"
  :buffers ((codes #xA (bytes 8)))
  :outs ((count i32))
  (setq count (set-list-languages codes codes-size set-languages-v1))
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 2 "MakeLanguageCode"
  :args ((language u32))
  :outs ((code "nn::settings::LanguageCode"))
  (if (>= language set-languages)
      rc-set-language-out-of-range
      (progn (out-put code 8 (aref *set-code* language)) rc-ok)))

(defipc-command "nn::settings::ISettingsServer" 3 "GetAvailableLanguageCodeCount"
  :outs ((count i32))
  (setq count (min set-languages set-languages-v1))
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 4 "GetRegionCode"
  :outs ((region i32))
  (setq region (if (>= *set-region-override* 0)
                   *set-region-override*
                   (aref *set-region* (set-language))))
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 5 "GetAvailableLanguageCodes2"
  :buffers ((codes #x6 (bytes 8)))
  :outs ((count i32))
  (setq count (set-list-languages codes codes-size set-languages))
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 6 "GetAvailableLanguageCodeCount2"
  :outs ((count i32))
  (setq count set-languages)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 7 "GetKeyCodeMap"
  :buffers ((map #x16 (bytes #x1000)))
  (set-key-code-map map map-size)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 8 "GetQuestFlag"
  :outs ((quest b8))
  (setq quest *set-quest*)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 9 "GetKeyCodeMap2"
  :buffers ((map #x16 (bytes #x1000)))
  (set-key-code-map map map-size)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 11 "GetDeviceNickName"
  :buffers ((name #x16 (bytes #x80)))
  (when (> name-size 0)
    (dotimes (i name-size) (ww8 (+ name i) 0))
    (let ((lim (min (- name-size 1) 127)))
      (declare (type (unsigned-byte 32) lim))
      (dotimes (i lim)
        (let ((b (aref *set-nickname* i)))
          (declare (type (unsigned-byte 8) b))
          (ww8 (+ name i) b)))))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 3 "GetFirmwareVersion"
  :buffers ((version #x1A (bytes #x100)))
  (set-firmware-version version version-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 4 "GetFirmwareVersion2"
  :buffers ((version #x1A (bytes #x100)))
  (set-firmware-version version version-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 7 "GetLockScreenFlag"
  :outs ((flag b8))
  (setq flag *set-lock-screen*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 8 "SetLockScreenFlag"
  :args ((flag b8))
  (setq *set-lock-screen* (if (/= flag 0) 1 0)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 23 "GetColorSetId"
  :outs ((id i32))
  (setq id (sext 32 *set-color-set*)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 24 "SetColorSetId"
  :args ((id i32))
  (setq *set-color-set* (wrap 32 id)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 35 "GetVibrationMasterVolume"
  :outs ((volume f32))
  (setq volume *set-vibration*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 36 "SetVibrationMasterVolume"
  :args ((volume f32))
  (setq *set-vibration* volume) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 37 "GetSettingsItemValueSize"
  :buffers ((name #x19 (bytes #x48)) (key #x19 (bytes #x48)))
  :outs ((size u64))
  (setq size 0) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 38 "GetSettingsItemValue"
  :buffers ((name #x19 (bytes #x48)) (key #x19 (bytes #x48)) (value #x6))
  :outs ((size u64))
  (dotimes (i value-size) (ww8 (+ value i) 0))
  (setq size 0)
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 45 "GetSpeakerAutoMuteFlag"
  :outs ((flag b8))
  (setq flag *set-speaker-auto-mute*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 46 "SetSpeakerAutoMuteFlag"
  :args ((flag b8))
  (setq *set-speaker-auto-mute* (if (/= flag 0) 1 0)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 47 "GetQuestFlag"
  :outs ((flag b8))
  (setq flag *set-quest*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 48 "SetQuestFlag"
  :args ((flag b8))
  (setq *set-quest* (if (/= flag 0) 1 0)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 62 "GetDebugModeFlag"
  :outs ((debug b8))
  (setq debug 0) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 90 "GetMiiAuthorId"
  :outs ((id "nn::util::Uuid"))
  (out-put id 8 0) (out-put (+ id 8) 8 0) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 91 "SetShutdownRtcValue"
  :args ((value i64))
  (setq *set-shutdown-rtc* value) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 99 "GetBatteryPercentageFlag"
  :outs ((flag b8))
  (setq flag *set-battery-percentage*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 100 "SetBatteryPercentageFlag"
  :args ((flag b8))
  (setq *set-battery-percentage* (if (/= flag 0) 1 0)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 136 "GetKeyboardLayout"
  :outs ((layout u32))
  (setq layout (if (= *set-layout-set* 1) *set-keyboard-layout* (aref *set-layout* (set-language))))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 137 "SetKeyboardLayout"
  :args ((layout u32))
  (setq *set-keyboard-layout* layout *set-layout-set* 1) rc-ok)

;;; ---- promoted set family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *si-kv-20* *si-kv-21* *si-kv-22* *si-kv-30* *si-kv-31* *si-kv-32* *si-kv-33* *si-kv-37* *si-kv-39* *si-kv-45* *si-kv-52* *si-kv-53* *si-kv-55* *si-kv-57* *si-kv-58* *si-kv-60* *si-kv-61* *si-kv-64* *si-kv-65* *si-kv-66* *si-kv-69* *si-kv-72* *si-kv-74* *si-kv-75* *si-kv-76* *si-kv-79* *si-set-color-set*)
  (type (unsigned-byte 64) *si-kv-36* *si-kv-38* *si-kv-41* *si-kv-47* *si-kv-62* *si-kv-77*)
  (type (unsigned-byte 8) *si-kv-24* *si-kv-25* *si-kv-26* *si-kv-27* *si-kv-29* *si-kv-34* *si-kv-35* *si-kv-40* *si-kv-42* *si-kv-43* *si-kv-44* *si-kv-46* *si-kv-48* *si-kv-49* *si-kv-50* *si-kv-51* *si-kv-54* *si-kv-59* *si-kv-63* *si-kv-67* *si-kv-68* *si-kv-70* *si-kv-71* *si-kv-73* *si-kv-78* *si-kv-80* *si-kv-81* *si-kv-82* *si-kv-83* *si-kv-84* *si-kv-85* *si-kv-86* *si-set-auto-upd* *si-set-bt-en* *si-set-nfc-en* *si-set-wlan-en*)
)

(defparameter *si-kv-20* 0)
(defparameter *si-kv-21* 0)
(defparameter *si-kv-22* 0)
(defparameter *si-kv-24* 0)
(defparameter *si-kv-25* 0)
(defparameter *si-kv-26* 0)
(defparameter *si-kv-27* 0)
(defparameter *si-kv-29* 0)
(defparameter *si-kv-30* 0)
(defparameter *si-kv-31* 0)
(defparameter *si-kv-32* 0)
(defparameter *si-kv-33* 0)
(defparameter *si-kv-34* 0)
(defparameter *si-kv-35* 0)
(defparameter *si-kv-36* 0)
(defparameter *si-kv-37* 0)
(defparameter *si-kv-38* 0)
(defparameter *si-kv-39* 0)
(defparameter *si-kv-40* 0)
(defparameter *si-kv-41* 0)
(defparameter *si-kv-42* 0)
(defparameter *si-kv-43* 0)
(defparameter *si-kv-44* 0)
(defparameter *si-kv-45* 0)
(defparameter *si-kv-46* 0)
(defparameter *si-kv-47* 0)
(defparameter *si-kv-48* 0)
(defparameter *si-kv-49* 0)
(defparameter *si-kv-50* 0)
(defparameter *si-kv-51* 0)
(defparameter *si-kv-52* 0)
(defparameter *si-kv-53* 0)
(defparameter *si-kv-54* 0)
(defparameter *si-kv-55* 0)
(defparameter *si-kv-57* 0)
(defparameter *si-kv-58* 0)
(defparameter *si-kv-59* 0)
(defparameter *si-kv-60* 0)
(defparameter *si-kv-61* 0)
(defparameter *si-kv-62* 0)
(defparameter *si-kv-63* 0)
(defparameter *si-kv-64* 0)
(defparameter *si-kv-65* 0)
(defparameter *si-kv-66* 0)
(defparameter *si-kv-67* 0)
(defparameter *si-kv-68* 0)
(defparameter *si-kv-69* 0)
(defparameter *si-kv-70* 0)
(defparameter *si-kv-71* 0)
(defparameter *si-kv-72* 0)
(defparameter *si-kv-73* 0)
(defparameter *si-kv-74* 0)
(defparameter *si-kv-75* 0)
(defparameter *si-kv-76* 0)
(defparameter *si-kv-77* 0)
(defparameter *si-kv-78* 0)
(defparameter *si-kv-79* 0)
(defparameter *si-kv-80* 0)
(defparameter *si-kv-81* 0)
(defparameter *si-kv-82* 0)
(defparameter *si-kv-83* 0)
(defparameter *si-kv-84* 0)
(defparameter *si-kv-85* 0)
(defparameter *si-kv-86* 0)
(defparameter *si-set-auto-upd* 1)
(defparameter *si-set-bt-en* 1)
(defparameter *si-set-color-set* 0)
(defparameter *si-set-nfc-en* 1)
(defparameter *si-set-wlan-en* 1)

(defun set-extra-reset ()
  "reset set batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-20* 0 *si-kv-21* 0 *si-kv-22* 0 *si-kv-24* 0 *si-kv-25* 0 *si-kv-26* 0 *si-kv-27* 0 *si-kv-29* 0 *si-kv-30* 0 *si-kv-31* 0 *si-kv-32* 0 *si-kv-33* 0 *si-kv-34* 0 *si-kv-35* 0)
  (setq *si-kv-36* 0 *si-kv-37* 0 *si-kv-38* 0 *si-kv-39* 0 *si-kv-40* 0 *si-kv-41* 0 *si-kv-42* 0 *si-kv-43* 0 *si-kv-44* 0 *si-kv-45* 0 *si-kv-46* 0 *si-kv-47* 0 *si-kv-48* 0 *si-kv-49* 0)
  (setq *si-kv-50* 0 *si-kv-51* 0 *si-kv-52* 0 *si-kv-53* 0 *si-kv-54* 0 *si-kv-55* 0 *si-kv-57* 0 *si-kv-58* 0 *si-kv-59* 0 *si-kv-60* 0 *si-kv-61* 0 *si-kv-62* 0 *si-kv-63* 0 *si-kv-64* 0)
  (setq *si-kv-65* 0 *si-kv-66* 0 *si-kv-67* 0 *si-kv-68* 0 *si-kv-69* 0 *si-kv-70* 0 *si-kv-71* 0 *si-kv-72* 0 *si-kv-73* 0 *si-kv-74* 0 *si-kv-75* 0 *si-kv-76* 0 *si-kv-77* 0 *si-kv-78* 0)
  (setq *si-kv-79* 0 *si-kv-80* 0 *si-kv-81* 0 *si-kv-82* 0 *si-kv-83* 0 *si-kv-84* 0 *si-kv-85* 0 *si-kv-86* 0 *si-set-auto-upd* 1 *si-set-bt-en* 1 *si-set-color-set* 0 *si-set-nfc-en* 1 *si-set-wlan-en* 1)
  nil)

(defipc-interface "nn::settings::IFactorySettingsServer" :prefix "si-setti-ifactoryse" :services ("set:cal") :fallback "stub_ok")
(defipc-interface "nn::settings::IFirmwareDebugSettingsServer" :prefix "si-setti-ifirmwared" :services ("set:fd") :fallback "stub_ok")
(defipc-interface "nn::settings::ISettingsItemKeyIterator" :prefix "si-setti-isettingsi" :fallback "stub_ok")

(defmacro set-put-ascii (out-raw size text)
  "write NUL-padded literal ASCII TEXT into OUT-RAW up to literal SIZE bytes at macroexpand time"
  (let ((n (min size (length text)))
        (forms (list `(sysh-zero-out ,out-raw ,size))))
    (dotimes (i n)
      (push `(out-put (+ ,out-raw ,i) 1 ,(char-code (char text i))) forms))
    `(progn ,@(nreverse forms) nil)))

(defipc-command "nn::settings::IFactorySettingsServer" 0 "GetBluetoothBdAddress"
  :outs ((out-raw (bytes #x6 2)))
  (out-put out-raw 1 #x02) (out-put (+ out-raw 1) 1 #x00) (out-put (+ out-raw 2) 1 #x00)
  (out-put (+ out-raw 3) 1 #x53) (out-put (+ out-raw 4) 1 #x58) (out-put (+ out-raw 5) 1 #x01)
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 1 "GetConfigurationId1"
  :outs ((out-raw (bytes #x1e 2)))
  (set-put-ascii out-raw 30 "XAW10000000001") rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 2 "GetAccelerometerOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 3 "GetAccelerometerScale"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 4 "GetGyroscopeOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 5 "GetGyroscopeScale"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 6 "GetWirelessLanMacAddress"
  :outs ((out-raw (bytes #x6 2)))
  (out-put out-raw 1 #x02) (out-put (+ out-raw 1) 1 #x00) (out-put (+ out-raw 2) 1 #x00)
  (out-put (+ out-raw 3) 1 #x53) (out-put (+ out-raw 4) 1 #x58) (out-put (+ out-raw 5) 1 #x02)
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 7 "GetWirelessLanCountryCodeCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 8 "GetWirelessLanCountryCodes"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (>= buf0-size 4)
    (ww8 buf0 #x55) (ww8 (+ buf0 1) #x53)
    (out-put out-raw 4 1))
  (when (< buf0-size 4) (out-put out-raw 4 0))
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 9 "GetSerialNumber"
  :outs ((out-raw (bytes #x18 8)))
  (set-put-ascii out-raw 24 "XAW10000000001") rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 10 "SetInitialSystemAppletProgramId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 11 "SetOverlayDispProgramId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 12 "GetBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 14 "GetEciDeviceCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 15 "GetEticketDeviceCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 16 "GetSslKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 17 "GetSslCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 18 "GetGameCardKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 19 "GetGameCardCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 20 "GetEciDeviceKey"
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 21 "GetEticketDeviceKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 22 "GetSpeakerParameter"
  :outs ((out-raw (bytes #x5a 2)))
  (sysh-zero-out out-raw 90) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 23 "GetLcdVendorId"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 24 "GetEciDeviceCertificate2"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 25 "GetEciDeviceKey2"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 26 "GetAmiiboKey"
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 27 "GetAmiiboEcqvCertificate"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 28 "GetAmiiboEcdsaCertificate"
  :outs ((out-raw (bytes #x74 4)))
  (sysh-zero-out out-raw 116) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 29 "GetAmiiboEcqvBlsKey"
  :outs ((out-raw (bytes #x48 8)))
  (sysh-zero-out out-raw 72) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 30 "GetAmiiboEcqvBlsCertificate"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 31 "GetAmiiboEcqvBlsRootCertificate"
  :outs ((out-raw (bytes #x94 4)))
  (sysh-zero-out out-raw 148) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 32 "GetUsbTypeCPowerSourceCircuitVersion"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 33 "GetAnalogStickModuleTypeL"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 34 "GetAnalogStickModelParameterL"
  :outs ((out-raw (bytes #x12 2)))
  (sysh-zero-out out-raw 18) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 35 "GetAnalogStickFactoryCalibrationL"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 36 "GetAnalogStickModuleTypeR"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 37 "GetAnalogStickModelParameterR"
  :outs ((out-raw (bytes #x12 2)))
  (sysh-zero-out out-raw 18) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 38 "GetAnalogStickFactoryCalibrationR"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 39 "GetConsoleSixAxisSensorModuleType"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 40 "GetConsoleSixAxisSensorHorizontalOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 41 "GetBatteryVersion"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 42 "GetDeviceId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 43 "GetConsoleSixAxisSensorMountType"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 119 "GetRegionCode"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 2 "SetSettingsItemValue"
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x5))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 3 "ResetSettingsItemValue"
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 4 "ISettingsItemKeyIterator"
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::settings::ISettingsItemKeyIterator"))
  (sysmisc-give out-obj0 "nn::settings::ISettingsItemKeyIterator"))

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 10 "ReadSettings"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 11 "ResetSettings"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 20 "SetWebInspectorFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 21 "SetAllowedSslHosts"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 22 "SetHostFsMountPoint"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 23 "SetMemoryUsageRateFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 24 "CommitSettings"
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 27 "SetHttpAuthConfigs"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 0 "GoNext"
  rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 1 "GetKeySize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 2 "GetKey"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISettingsServer" 10 "GetFirmwareVersionForDebug"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISettingsServer" 12 "GetKeyCodeMapByPort"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 0 "SetLanguageCode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 1 "SetNetworkSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 2 "GetNetworkSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 5 "GetFirmwareVersionDigest"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 9 "GetBacklightSettings"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 10 "SetBacklightSettings"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 11 "SetBluetoothDevicesSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 12 "GetBluetoothDevicesSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 13 "GetExternalSteadyClockSourceId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 14 "SetExternalSteadyClockSourceId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 15 "GetUserSystemClockContext"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 16 "SetUserSystemClockContext"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 17 "GetAccountSettings"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-20*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 18 "SetAccountSettings"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-20* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 19 "GetAudioVolume"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 20 "SetAudioVolume"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 21 "GetEulaVersions"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 22 "SetEulaVersions"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 25 "GetConsoleInformationUploadFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-35*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 26 "SetConsoleInformationUploadFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-35* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 27 "GetAutomaticApplicationDownloadFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-24*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 28 "SetAutomaticApplicationDownloadFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-24* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 29 "GetNotificationSettings"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 30 "SetNotificationSettings"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 31 "GetAccountNotificationSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 32 "SetAccountNotificationSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 39 "GetTvSettings"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 40 "SetTvSettings"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 41 "GetEdid"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 42 "SetEdid"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 43 "GetAudioOutputMode"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((target (wr32 in-raw)))
    (declare (type (unsigned-byte 32) target))
    (out-put out-raw 4 (if (< target 4) (aref *set-audio-mode* target) 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 44 "SetAudioOutputMode"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw))
        (mode (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target mode))
    (when (< target 4)
      (setf (aref *set-audio-mode* target) mode)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 49 "GetDataDeletionSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-36*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 50 "SetDataDeletionSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-36* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 51 "GetInitialSystemAppletProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 52 "GetOverlayDispProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 53 "GetDeviceTimeZoneLocationName"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 54 "SetDeviceTimeZoneLocationName"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 55 "GetWirelessCertificationFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 56 "GetWirelessCertificationFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 57 "SetRegionCode"
  :args ((in-raw (bytes #x4 4)))
  (let ((code (wr32 in-raw)))
    (declare (type (unsigned-byte 32) code))
    (when (<= code 5)
      (setq *set-region-override* code)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 58 "GetNetworkSystemClockContext"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 59 "SetNetworkSystemClockContext"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 60 "IsUserSystemClockAutomaticCorrectionEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-84*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 61 "SetUserSystemClockAutomaticCorrectionEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-84* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 63 "GetPrimaryAlbumStorage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-61*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 64 "SetPrimaryAlbumStorage"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-61* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 65 "GetUsb30EnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-81*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 66 "SetUsb30EnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-81* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 67 "GetBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 68 "GetSerialNumber"
  :outs ((out-raw (bytes #x18 8)))
  (set-put-ascii out-raw 24 "XAW10000000001") rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 69 "GetNfcEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-nfc-en*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 70 "SetNfcEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-nfc-en* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 71 "GetSleepSettings"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 72 "SetSleepSettings"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 73 "GetWirelessLanEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-85*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 74 "SetWirelessLanEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-85* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 75 "GetInitialLaunchSettings"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 76 "SetInitialLaunchSettings"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 77 "GetDeviceNickName"
  :buffers ((buf0 #x16 (bytes #x80)))
  (when (> buf0-size 0)
    (sysmisc-zero-buf buf0 buf0-size)
    (let ((lim (min (- buf0-size 1) 127)))
      (declare (type (unsigned-byte 32) lim))
      (dotimes (i lim)
        (ww8 (+ buf0 i) (aref *set-nickname* i)))))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 78 "SetDeviceNickName"
  :buffers ((buf0 #x15 (bytes #x80)))
  (dotimes (i 128) (setf (aref *set-nickname* i) 0))
  (when (> buf0-size 0)
    (let ((lim (min buf0-size 127)) (done 0))
      (declare (type (unsigned-byte 32) lim done))
      (dotimes (i lim)
        (when (= done 0)
          (let ((b (wr8 (+ buf0 i))))
            (declare (type (unsigned-byte 8) b))
            (if (= b 0)
                (setq done 1)
                (setf (aref *set-nickname* i) b)))))))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 79 "GetProductModel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 80 "GetLdnChannel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-53*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 81 "SetLdnChannel"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-53* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 82 "AcquireTelemetryDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (set-give-event *set-telemetry-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::settings::ISystemSettingsServer" 83 "GetTelemetryDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 84 "GetPtmBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 85 "SetPtmBatteryLot"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 86 "GetPtmFuelGaugeParameter"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 87 "SetPtmFuelGaugeParameter"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 88 "GetBluetoothEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-bt-en*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 89 "SetBluetoothEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-bt-en* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 92 "GetShutdownRtcValue"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 93 "AcquireFatalDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (set-give-event *set-fatal-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::settings::ISystemSettingsServer" 94 "GetFatalDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 95 "GetAutoUpdateEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-auto-upd*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 96 "SetAutoUpdateEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-auto-upd* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 97 "GetNxControllerSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 98 "SetNxControllerSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 101 "GetExternalRtcResetFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-40*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 102 "SetExternalRtcResetFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-40* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 103 "GetUsbFullKeyEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-83*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 104 "SetUsbFullKeyEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-83* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 105 "SetExternalSteadyClockInternalOffset"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-41* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 106 "GetExternalSteadyClockInternalOffset"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-41*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 107 "GetBacklightSettingsEx"
  :outs ((out-raw (bytes #x2c 4)))
  (sysh-zero-out out-raw 44) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 108 "SetBacklightSettingsEx"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 109 "GetHeadphoneVolumeWarningCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-45*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 110 "SetHeadphoneVolumeWarningCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-45* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 111 "GetBluetoothAfhEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-26*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 112 "SetBluetoothAfhEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-26* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 113 "GetBluetoothBoostEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-27*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 114 "SetBluetoothBoostEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-27* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 115 "GetInRepairProcessEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-49*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 116 "SetInRepairProcessEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-49* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 117 "GetHeadphoneVolumeUpdateFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-44*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 118 "SetHeadphoneVolumeUpdateFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-44* (wr8 in-raw)) rc-ok)

;; UNVERIFIED: promoted from stubs/settings.lisp
(defipc-command "nn::settings::ISystemSettingsServer" 119 "NeedsToUpdateHeadphoneVolume"
  :outs ((needed b8))
  (setq needed 0) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 120 "GetPushNotificationActivityModeOnSleep"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-66*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 121 "SetPushNotificationActivityModeOnSleep"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-66* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 122 "GetServiceDiscoveryControlSettings"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-69*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 123 "SetServiceDiscoveryControlSettings"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-69* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 124 "GetErrorReportSharePermission"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-39*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 125 "SetErrorReportSharePermission"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-39* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 126 "GetAppletLaunchFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-22*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 127 "SetAppletLaunchFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-22* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 128 "GetConsoleSixAxisSensorAccelerationBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 129 "SetConsoleSixAxisSensorAccelerationBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 130 "GetConsoleSixAxisSensorAngularVelocityBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 131 "SetConsoleSixAxisSensorAngularVelocityBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 132 "GetConsoleSixAxisSensorAccelerationGain"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 133 "SetConsoleSixAxisSensorAccelerationGain"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 134 "GetConsoleSixAxisSensorAngularVelocityGain"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 135 "SetConsoleSixAxisSensorAngularVelocityGain"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 138 "GetWebInspectorFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 139 "GetAllowedSslHosts"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 140 "GetHostFsMountPoint"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 141 "GetRequiresRunRepairTimeReviser"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-67*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 142 "SetRequiresRunRepairTimeReviser"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-67* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 143 "SetBlePairingSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 144 "GetBlePairingSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 145 "GetConsoleSixAxisSensorAngularVelocityTimeBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 146 "SetConsoleSixAxisSensorAngularVelocityTimeBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 147 "GetConsoleSixAxisSensorAngularAcceleration"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 148 "SetConsoleSixAxisSensorAngularAcceleration"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 149 "GetRebootlessSystemUpdateVersion"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 150 "GetDeviceTimeZoneLocationUpdatedTime"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 151 "SetDeviceTimeZoneLocationUpdatedTime"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 152 "GetUserSystemClockAutomaticCorrectionUpdatedTime"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 153 "SetUserSystemClockAutomaticCorrectionUpdatedTime"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 154 "GetAccountOnlineStorageSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 155 "SetAccountOnlineStorageSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 156 "GetPctlReadyFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-59*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 157 "SetPctlReadyFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-59* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 158 "GetAnalogStickUserCalibrationL"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 159 "SetAnalogStickUserCalibrationL"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 160 "GetAnalogStickUserCalibrationR"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 161 "SetAnalogStickUserCalibrationR"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 162 "GetPtmBatteryVersion"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-63*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 163 "SetPtmBatteryVersion"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-63* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 164 "GetUsb30HostEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-82*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 165 "SetUsb30HostEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-82* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 166 "GetUsb30DeviceEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-80*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 167 "SetUsb30DeviceEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-80* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 168 "GetThemeId"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 169 "SetThemeId"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 170 "GetChineseTraditionalInputMethod"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-32*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 171 "SetChineseTraditionalInputMethod"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-32* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 172 "GetPtmCycleCountReliability"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-64*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 173 "SetPtmCycleCountReliability"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-64* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 174 "GetHomeMenuScheme"
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 175 "GetThemeSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-77*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 176 "SetThemeSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-77* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 177 "GetThemeKey"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 178 "SetThemeKey"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 179 "GetZoomFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-86*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 180 "SetZoomFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-86* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 181 "GetT"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-71*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 182 "SetT"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-71* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 183 "GetPlatformRegion"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-60*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 184 "SetPlatformRegion"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-60* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 185 "GetHomeMenuSchemeModel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 186 "GetMemoryUsageRateFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 187 "GetTouchScreenMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-79*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 188 "SetTouchScreenMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-79* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 189 "GetButtonConfigSettingsFull"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 190 "SetButtonConfigSettingsFull"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 191 "GetButtonConfigSettingsEmbedded"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 192 "SetButtonConfigSettingsEmbedded"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 193 "GetButtonConfigSettingsLeft"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 194 "SetButtonConfigSettingsLeft"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 195 "GetButtonConfigSettingsRight"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 196 "SetButtonConfigSettingsRight"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 197 "GetButtonConfigRegisteredSettingsEmbedded"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 198 "SetButtonConfigRegisteredSettingsEmbedded"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 199 "GetButtonConfigRegisteredSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 200 "SetButtonConfigRegisteredSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 201 "GetFieldTestingFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-42*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 202 "SetFieldTestingFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-42* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 203 "GetPanelCrcMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-58*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 204 "SetPanelCrcMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-58* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 205 "GetNxControllerSettingsEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 206 "SetNxControllerSettingsEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 207 "GetHearingProtectionSafeguardFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-46*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 208 "SetHearingProtectionSafeguardFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-46* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 209 "GetHearingProtectionSafeguardRemainingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-47*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 210 "SetHearingProtectionSafeguardRemainingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-47* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 211 "GetWirelessCertificationHtmlFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 212 "GetWirelessCertificationHtmlFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 213 "GetWirelessCertificationJpegFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 214 "GetWirelessCertificationJpegFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 215 "GetHighContrastFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-48*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 216 "SetHighContrastFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-48* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 217 "GetTextToSpeechFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-73*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 218 "SetTextToSpeechFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-73* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 219 "GetTextMagnificationRatio"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-72*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 220 "SetTextMagnificationRatio"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-72* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 221 "GetForceMonauralOutputFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-43*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 222 "SetForceMonauralOutputFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-43* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 223 "GetUsbAudioVolumeSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 224 "SetUsbAudioVolumeSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 225 "GetTitleIconKeepFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-78*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 226 "SetTitleIconKeepFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-78* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 227 "GetBoldTextFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-29*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 228 "SetBoldTextFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-29* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 229 "GetSpeechToTextFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-70*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 230 "SetSpeechToTextFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-70* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 235 "GetColorFilterType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-33*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 236 "SetColorFilterType"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-33* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 237 "GetPrioritizedOutputAudioDeviceSettings"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 238 "SetPrioritizedOutputAudioDeviceSettings"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 239 "GetPrioritizedInputAudioDeviceSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-62*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 240 "SetPrioritizedInputAudioDeviceSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-62* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 241 "GetTextToSpeechVoiceTypeForUi"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-75*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 242 "SetTextToSpeechVoiceTypeForUi"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-75* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 243 "GetLcdFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-52*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 244 "SetLcdFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-52* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 245 "GetTvHdrSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 246 "SetTvHdrSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 247 "IsColorInversionEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-34*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 248 "SetColorInversionEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-34* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 249 "GetKeyRemapEnableFlagOnQuickSettings"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-51*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 250 "SetKeyRemapEnableFlagOnQuickSettings"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-51* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 251 "GetAccountIdentificationSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 252 "SetAccountIdentificationSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 253 "GetDeviceLockPinCodeLength"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 254 "GetDeviceLockPinCode"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 255 "SetDeviceLockPinCode"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 256 "GetDeviceLockEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 257 "GetDeviceLockStartPenaltyTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-38*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 258 "SetDeviceLockStartPenaltyTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-38* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 259 "GetDeviceLockErrorCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-37*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 260 "SetDeviceLockErrorCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-37* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 261 "GetBatteryCareModeEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-25*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 262 "SetBatteryCareModeEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-25* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 263 "AcquireVphymDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (set-give-event *set-vphym-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::settings::ISystemSettingsServer" 264 "GetVphymDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 265 "GetInitialLaunchSettings_265"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 266 "SetInitialLaunchSettings_266"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 267 "GetManufacturingTimeStamp"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 268 "SetManufacturingTimeStamp"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 269 "GetInputNoiseReductionForCommunicationFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-50*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 270 "SetInputNoiseReductionForCommunicationFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-50* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 271 "GetChatTranscriptionSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 272 "SetChatTranscriptionSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 273 "GetBuiltInMicrophoneGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-30*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 274 "SetBuiltInMicrophoneGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-30* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 275 "GetBuiltInMicrophoneJackGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-31*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 276 "SetBuiltInMicrophoneJackGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-31* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 277 "GetUsbAudioInputDeviceGainSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 278 "SetUsbAudioInputDeviceGainSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 279 "SetBluetoothStackFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 280 "SetHidDebugOcdUsbFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 281 "SetHidDebugRailFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 282 "ConvertToProductModel"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 283 "ConvertToProductModelName"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 284 "GetSaveDataPurgedForRepairFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-68*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 285 "SetSaveDataPurgedForRepairFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-68* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 286 "GetAppletParameterSet"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 287 "SetAppletParameterSet"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 288 "BindChatTranscriptionSettingsChangedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (set-give-event *set-chat-trans-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::settings::ISystemSettingsServer" 289 "GetDefaultAccountIdentificationFlagSet"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 290 "GetMouseEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-54*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 291 "SetMouseEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-54* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 292 "GetTextToSpeechVoiceVolume"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-76*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 293 "SetTextToSpeechVoiceVolume"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-76* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 294 "GetTextToSpeechVoiceSpeed"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-74*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 295 "SetTextToSpeechVoiceSpeed"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-74* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 296 "GetSleepSettingsEx"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 297 "SetSleepSettingsEx"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 298 "GetMousePointerSpeedScale"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-55*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 299 "SetMousePointerSpeedScale"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-55* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 300 "AcquirePushNotificationDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (set-give-event *set-push-notif-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::settings::ISystemSettingsServer" 301 "GetPushNotificationDirtyFlags"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 302 "GetTvHdrSettingsEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 303 "SetTvHdrSettingsEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 304 "GetOunceProControllerMicrophoneJackGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-57*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 305 "SetOunceProControllerMicrophoneJackGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-57* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 306 "GetPinCodeReregistrationGuideAccounts"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 307 "SetPinCodeReregistrationGuideAccounts"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 308 "GetChatTranscriptionSettings_308"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 309 "SetChatTranscriptionSettings_309"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 310 "GetDeviceLockPinCodeLsbParity"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 311 "VerifyDeviceLockPinCode"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 312 "GetDeviceLockVeificationForbiddenFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 315 "GetHttpAuthConfigs"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 319 "GetAccountUserSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 320 "SetAccountUserSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 321 "GetDefaultAccountUserSettings"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 324 "GetPtmQhClearCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-65*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 325 "SetPtmQhClearCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-65* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 326 "GetAirPlaneModeRestoreFlagSet"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-21*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 327 "SetAirPlaneModeRestoreFlagSet"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-21* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 328 "DeleteSettingsPerAccount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)
