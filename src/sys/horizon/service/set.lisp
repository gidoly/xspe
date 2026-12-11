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
;;;; ScarletNX's set.swipc first declared them (src/sys/horizon/ipc/ifaces.lisp).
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

(in-package :sys.horizon.service)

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
(declaim (type (unsigned-byte 32) *set-language* *set-color-set* *set-vibration* *set-keyboard-layout*)
         (type (signed-byte 64) *set-shutdown-rtc*)
         (type (unsigned-byte 8) *set-lock-screen* *set-quest* *set-battery-percentage* *set-speaker-auto-mute*
               *set-layout-set*))
(defparameter *set-language* 1)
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
        *set-layout-set* 0)
  nil)

(defun set-language ()
  (if (< *set-language* set-languages) *set-language* 1))

(defun set-list-languages (a size max)
  "up to MAX codes into the buffer of SIZE bytes at A, as many as fit -> how many"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) max))
  (let ((n (min max (ash size -3))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (ww64 (+ a (* 8 i)) (aref *set-code* i)))
    n))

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
  (dotimes (i (min size 256)) (ww8 (+ a i) (set-firmware-byte i)))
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

;; UNVERIFIED: ported from ScarletNX set.c / key_code_map.inc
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
  (setq region (aref *set-region* (set-language)))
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

;; UNVERIFIED: ported from ScarletNX set.c
(defipc-command "nn::settings::ISettingsServer" 7 "GetKeyCodeMap"
  :buffers ((map #x16 (bytes #x1000)))
  (set-key-code-map map map-size)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 8 "GetQuestFlag"
  :outs ((quest b8))
  (setq quest *set-quest*)
  rc-ok)

;; UNVERIFIED: ported from ScarletNX set.c
(defipc-command "nn::settings::ISettingsServer" 9 "GetKeyCodeMap2"
  :buffers ((map #x16 (bytes #x1000)))
  (set-key-code-map map map-size)
  rc-ok)

(defipc-command "nn::settings::ISettingsServer" 11 "GetDeviceNickName"
  :buffers ((name #x16 (bytes #x80)))
  (when (> name-size 0)
    (dotimes (i name-size) (ww8 (+ name i) 0))
    (dotimes (i (min (- name-size 1) nickname-length))
      (ww8 (+ name i) (ldb (byte 8 (* 8 i)) +nickname+))))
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

;; UNVERIFIED: empty settings store -> size 0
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

;; UNVERIFIED: retail debug flag off, zero Mii author id (matches mii.lisp), tracked shutdown RTC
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
