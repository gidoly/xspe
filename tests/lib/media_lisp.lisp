;;;; media_lisp.lisp - pure-Lisp media backend tests (src/lib/media/{yuv,jpeg,mp3,audsp,aac,atrac3,atrac3p,atrac9,backend}.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_media_lisp) and lowered to C (lower_lib_media_lisp); both print the same.
;;;; Exercises YUV/NV12/Grey/RGB -> MEDIA-PIXEL-{ARGB,RGBA,RGB,GREY,BGRA,RGB565} across BT.601/709/2020
;;;; and full/limited range, real 16x8 JPEG decode (all pixel formats + packed plane readback),
;;;; real 3-frame stereo 440Hz/660Hz MP3 decode (bit reservoir, MS stereo, IMDCT, polyphase filterbank),
;;;; AAC-LC (ADTS + raw ASC), ATRAC3 (single + joint-stereo), ATRAC3+ (stereo + gain + GHA), ATRAC9 (CPE 4x superframe),
;;;; interleaved multi-stream staging, and error/refusal handling.

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 8) (273)) *mlt-jpg*)
         (type (simple-array (unsigned-byte 8) (1152)) *mlt-mp3*)
         (type (simple-array (unsigned-byte 8) (991)) *mlt-aac*)
         (type (simple-array (unsigned-byte 8) (768)) *mlt-at3-s*)
         (type (simple-array (unsigned-byte 8) (384)) *mlt-at3-j*)
         (type (simple-array (unsigned-byte 8) (1024)) *mlt-at3p*)
         (type (simple-array (unsigned-byte 8) (960)) *mlt-at9*))

(defparameter *mlt-jpg*
  (make-array 273 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xFF #xD8 #xFF #xFE #x00 #x10 #x4C #x61 #x76 #x63 #x36 #x32 #x2E #x32 #x38 #x2E
    #x31 #x30 #x33 #x00 #xFF #xDB #x00 #x43 #x00 #x08 #x04 #x04 #x04 #x04 #x04 #x05
    #x05 #x05 #x05 #x05 #x05 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06 #x06
    #x06 #x06 #x07 #x07 #x07 #x08 #x08 #x08 #x07 #x07 #x07 #x06 #x06 #x07 #x07 #x08
    #x08 #x08 #x08 #x09 #x09 #x09 #x08 #x08 #x08 #x08 #x09 #x09 #x0A #x0A #x0A #x0C
    #x0C #x0B #x0B #x0E #x0E #x0E #x11 #x11 #x14 #xFF #xC4 #x00 #x5E #x00 #x01 #x01
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x05 #x07
    #x01 #x01 #x01 #x01 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x06 #x05 #x04 #x07 #x10 #x00 #x02 #x03 #x01 #x01 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x05 #x07 #x23 #xA2 #x32 #x42 #x11 #x00 #x02
    #x02 #x01 #x05 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x06
    #x04 #x23 #x41 #x31 #x32 #xA1 #x81 #x51 #x42 #xFF #xC0 #x00 #x11 #x08 #x00 #x08
    #x00 #x10 #x03 #x01 #x12 #x00 #x02 #x12 #x00 #x03 #x12 #x00 #xFF #xDA #x00 #x0C
    #x03 #x01 #x00 #x02 #x11 #x03 #x11 #x00 #x3F #x00 #x01 #x4C #x55 #xCD #x19 #x28
    #x4A #x7C #x94 #x66 #x38 #x6B #x67 #x21 #xA9 #x99 #x20 #xAD #xBE #xEC #xB7 #xCC
    #x84 #x16 #xFE #x3A #x03 #x53 #x15 #x73 #x46 #x4A #x12 #x9F #x26 #xF9 #x8E #x1A
    #xD9 #xC8 #x6A #x66 #x4E #xDE #xB6 #xFB #xB2 #xDF #x32 #x10 #x5B #xF8 #xE8 #xFF
    #xD9)))

(defparameter *mlt-mp3*
  (make-array 1152 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xFF #xFB #x94 #x04 #x00 #x00 #x02 #x91 #x10 #xCE #x95 #x68 #xC0 #x00 #x51 #xA2
    #x19 #xD2 #xAC #xA4 #x00 #x0B #x78 #x7D #x4D #xB9 #xB6 #x80 #x01 #x6E #x8F #xAA
    #x77 #x34 #xD0 #x00 #x07 #xAA #xF3 #x56 #xA4 #xD2 #x9D #x32 #x61 #x53 #x98 #xC7
    #x20 #x35 #xCE #x8E #x04 #x03 #x74 #xC0 #xCF #x0A #x16 #x06 #xCA #xD2 #x1D #x07
    #xD2 #x2D #x63 #xB1 #x37 #x2E #x1F #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x20 #x82
    #x17 #x64 #xC9 #x93 #x4C #x1F #x78 #x80 #x10 #x04 #x31 #x38 #x3F #xC1 #x07 #x4E
    #x74 #xFB #xBA #x7D #xDD #x3E #xEE #x9F #xE2 #x00 #x18 #x3F #x87 #xC1 #x03 #x95
    #x00 #xC3 #xFC #x10 #xE9 #xF7 #x03 #xD5 #x79 #x86 #x19 #x8A #x39 #x92 #x49 #x92
    #x49 #x8E #x19 #x7C #xDD #x20 #x01 #x86 #xE4 #x07 #xEF #x27 #xBE #x27 #x3B #x66
    #x88 #xE5 #xAF #x58 #xEC #xED #xAF #xBB #xE1 #x81 #x40 #x20 #x08 #x06 #x05 #x04
    #x88 #x18 #x9C #xD1 #xA3 #x46 #xD8 #x3E #xF1 #x00 #x20 #x08 #x62 #x70 #x7F #x82
    #x0E #x9C #xE9 #xF7 #x74 #xFB #xBA #x7D #xDD #x3F #xCA #x00 #xC1 #xFC #x3E #x08
    #x1C #xA8 #x06 #x1F #xE0 #x87 #x4F #xB8 #x00 #x00 #xB2 #xC0 #x20 #x0C #x08 #x04
    #x01 #x81 #x00 #xC0 #x00 #x01 #x23 #x86 #x9F #x8C #x0C #x05 #x35 #x1D #xD1 #xD0
    #x33 #x44 #xF3 #x38 #x20 #xD6 #x04 #x0E #xAD #xD9 #xA8 #x87 #xF9 #x91 #x8A #x18
    #x88 #x94 #x53 #xDE #x5E #x02 #x3A #x03 #xA7 #xC0 #x72 #x89 #x30 #x5E #xBF #x12
    #xE2 #x44 #x7A #xFE #x30 #xA4 #x90 #xF6 #x1E #xC6 #x3F #xF9 #x74 #x91 #x32 #x2F
    #x17 #x8E #xFC #xA8 #x48 #x1A #x12 #xFF #x09 #x03 #x42 #x50 #x97 #xF8 #x34 #x25
    #x09 #x03 #x42 #x52 #x50 #x02 #xCD #x80 #x80 #x60 #x30 #x14 #x08 #x06 #x03 #x80
    #x00 #x4A #xA0 #x68 #x09 #x84 #x77 #x94 #xA4 #xB0 #x97 #x63 #x22 #x48 #xCA #x6F
    #x0C #xB2 #x66 #x39 #x19 #xF0 #x66 #x44 #x21 #x89 #x10 #xA2 #x13 #xE1 #x88 #x9E
    #x50 #x19 #xA0 #x07 #x1F #x09 #xE8 #xEE #x18 #x6F #xC2 #x7C #x38 #x44 #xC7 #xF1
    #x19 #x24 #x87 #xB0 #xE2 #x26 #xFF #xE5 #xD2 #xE9 #x91 #x78 #xBC #x77 #xE5 #x42
    #x40 #xD0 #x97 #xF8 #x48 #x1A #x12 #x84 #xBF #xC1 #xA1 #x28 #x48 #x1A #x12 #x80
    #xFF #xFB #x94 #x04 #x00 #x08 #x82 #x96 #x08 #x44 #x47 #x7C #x00 #x00 #x55 #x42
    #x88 #xA6 #xEF #xB4 #x00 #x08 #x8C #x23 #x10 #x2E #xFF #x82 #x41 #x2F #x8A #x22
    #xA5 #xAF #xD4 #x88 #x00 #x00 #x23 #x8A #x30 #x0E #x40 #x9E #x30 #x46 #xC1 #x9C
    #x30 #x50 #xC0 #xE3 #x30 #x88 #x82 #x1B #x31 #x73 #x9B #x57 #x39 #x34 #x5D #x12
    #x33 #x0B #xC6 #x6E #x31 #x26 #xC3 #x52 #x30 #x58 #xC0 #x95 #x30 #x17 #x40 #xD1
    #x30 #x57 #x81 #x33 #x30 #x3E #x80 #xF5 #x30 #x3B #x00 #x1F #x0C #x01 #x96 #x33
    #x50 #x28 #xB5 #xED #xED #x27 #xAE #x8D #x15 #xFF #xB3 #xF5 #xF6 #xCD #x2B #xFF
    #xF7 #xFE #xEB #xE6 #xCE #xFF #xB4 #x01 #x1A #x00 #x00 #x14 #x01 #x01 #x08 #x03
    #x66 #x01 #xD0 #x0A #x66 #x04 #x20 #x14 #x66 #x01 #xC0 #x15 #x86 #x0A #x68 #x40
    #x06 #x1E #x88 #xD2 #x86 #x40 #x2B #x15 #x46 #xBC #xE0 #xCE #xE6 #x22 #xA8 #xC9
    #x86 #x17 #x08 #x43 #xC6 #x12 #xD8 #x2F #xC6 #x04 #x98 #x07 #x06 #x01 #x08 #x00
    #x26 #x01 #xA0 #x04 #xE5 #xE9 #x58 #x85 #x9A #x02 #x62 #x4A #x24 #x6D #x30 #x7F
    #xFD #x97 #x72 #xF1 #xCE #x3F #x5F #xFF #xFF #xFF #xF6 #xED #x60 #x0C #x96 #x20
    #xCC #xCF #x24 #x0D #x48 #x35 #xCE #x75 #x76 #x0C #x75 #x02 #xD7 #x4F #xC3 #x03
    #x9E #x0C #x80 #x80 #x72 #xCC #x27 #x50 #x18 #x8E #x08 #x54 #x31 #x92 #x58 #xC3
    #x09 #xB3 #x1A #xA5 #x8C #xCC #x44 #x07 #x02 #x61 #xA9 #x9D #x77 #x2A #xAD #x6F
    #xB8 #x56 #x3F #xFE #xAF #xE8 #xB7 #xAB #x57 #xFF #xE9 #xFD #x34 #xE8 #xFF #xFD
    #x60 #x99 #x60 #x2D #x39 #x88 #x0F #x01 #x14 #x33 #xA3 #xCD #xD2 #x43 #xEB #x3C
    #xC1 #x12 #x03 #x20 #xC5 #x17 #x2A #x98 #xD9 #x78 #x07 #x98 #xC1 #x76 #x15 #x90
    #x0E #x87 #x4E #x01 #x26 #x10 #x98 #x88 #x1A #x02 #x43 #x07 #x09 #x08 #xD4 #x21
    #xE4 #xF9 #x68 #xFE #x93 #x77 #xFD #xF7 #x31 #xD2 #xB1 #x4B #x95 #xFF #x7F #xAF
    #xFE #xEF #xFB #xAD #xEA #x24 #xFB #x76 #x7D #x3A #x7E #xDA #x53 #x10 #x53 #x51
    #x4C #xCB #x8C #x4C #x0C #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #xFF #xFB #x94 #x04 #x00 #x0C #x82 #x56 #x08 #x43 #x8B #x9F #xE0 #x20 #x4B #xA2
    #x98 #xCA #x7F #x85 #x46 #x08 #x10 #x23 #x10 #x2E #xFF #x82 #x41 #x2A #x0A #x62
    #xA5 #xAF #xD0 #x90 #xE2 #x8C #xB2 #xA8 #x30 #x74 #x84 #xC0 #x2E #x08 #x20 #xC0
    #xB5 #x12 #x74 #xC2 #x66 #x6E #x20 #xD4 #x08 #x8C #x4C #xC2 #xC8 #x13 #xB0 #xC1
    #x21 #x08 #x6C #xDD #x12 #xA3 #x60 #x21 #x8D #xB2 #x3D #x35 #xD0 #x88 #xE4 #x60
    #x21 #xE3 #x3B #x99 #x1B #x04 #xC7 #x53 #x3B #xDA #x9D #x27 #x11 #x7A #x77 #x78
    #xB6 #xFF #x19 #x57 #x6D #x3F #xD9 #xFD #xFB #x3B #x96 #xE5 #xDD #xFE #x40 #x00
    #x01 #x75 #x09 #x48 #x96 #x9A #x6A #xDE #x46 #x02 #x20 #x05 #xC9 #x80 #x3C #x0C
    #x02 #x48 #xC0 #xBC #x01 #x44 #xC3 #xCD #x26 #xBC #xD3 #x5E #x00 #xC4 #xC0 #xD4
    #x0F #xD8 #xD4 #x10 #x63 #x1C #x12 #xCC #x1E #x18 #x02 #x01 #x51 #x39 #x86 #xBE
    #xD5 #x6F #xCE #xDA #xD6 #xFB #xFE #xE9 #x84 #x13 #xA3 #xB7 #xE8 #xDB #xFB #xFF
    #xA7 #xF5 #x69 #xFD #x66 #x3D #x7F #xB9 #x3F #xFD #x64 #x01 #x8F #xE2 #x61 #x99
    #x01 #x49 #xAA #x60 #x20 #x3D #x2C #x31 #xEE #x40 #x73 #x3F #xDE #x40 #xA8 #x32
    #x21 #x40 #x59 #x30 #xAB #x80 #x7E #x39 #xFA #xDC #xCE #xAB #xB3 #x13 #x2A #x82
    #xAA #x31 #xC2 #x4A #x89 #x49 #x6A #x53 #x9C #x6E #x9A #xFB #xF6 #xC7 #x22 #xEA
    #x3F #xA3 #x7E #xCF #x75 #x37 #xFF #xFD #x3F #xE8 #xD0 #x03 #x94 #x2A #x2A #x62
    #xA2 #xB1 #x6C #x4C #x18 #x83 #x28 #x8C #xDD #xE0 #x30 #x2B #x81 #x59 #x30 #xF6
    #xD9 #x8F #x34 #xFD #x02 #x31 #x30 #x1D #x03 #xEA #x30 #x91 #x81 #x24 #x30 #x25
    #x00 #x59 #x03 #x6E #x88 #x0C #xA0 #xB0 #x06 #x0C #x17 #x02 #x27 #x62 #xA9 #x91
    #x75 #x26 #x98 #xBB #xEF #xFB #x6C #x67 #xF6 #xAE #xFF #xA7 #x47 #xD9 #xFE #x8A
    #xFD #x5F #xF5 #xFF #xFD #x09 #x88 #x29 #xA8 #xA6 #x65 #xC6 #x26 #x06 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))

(defparameter *mlt-aac*
  (make-array 991 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xFF #xF1 #x4C #x80 #x1D #x3F #xFC #xDC #x00 #x4C #x61 #x76 #x63 #x36 #x33 #x2E
    #x31 #x2E #x31 #x30 #x32 #x00 #x42 #x54 #x1F #xFF #xFF #xFF #xC0 #x09 #x8B #x45
    #x39 #x8A #x43 #xD5 #x3D #xBC #x57 #xAE #xB8 #xE3 #x7E #x73 #x8B #x5D #x5A #xD5
    #x75 #x79 #x18 #x3A #xA4 #x89 #x00 #x9B #xA6 #x1F #xE1 #x59 #xA0 #xCF #xDB #x17
    #x63 #x7D #x27 #x35 #x10 #x10 #xE5 #x92 #x66 #x6F #xF0 #xDA #xDF #xFA #xE0 #xDA
    #x4D #x17 #xA4 #xED #x58 #x9A #xD5 #x76 #x9B #x61 #xD0 #xAC #xB6 #x2C #xA7 #x3A
    #xB8 #xE4 #xAE #x36 #x6A #xCC #xF6 #x26 #xE5 #x65 #xB9 #x48 #xD3 #x35 #x8E #x8D
    #x9E #xA5 #x92 #xA5 #x92 #x7D #x6C #xD5 #xFA #x76 #x9A #x46 #x99 #xAC #x73 #xEB
    #x67 #xD6 #xCF #xAD #x94 #xAA #x52 #xB8 #xCA #xE6 #xAF #xCA #x55 #x29 #x54 #xB4
    #xD6 #xAC #x75 #x63 #x84 #xD8 #x68 #xC3 #x46 #x1E #x1A #xB1 #xD5 #x8E #xAC #x64
    #x9A #x49 #x9E #x67 #x99 #xE6 #x92 #x69 #x1A #x46 #x92 #x69 #x26 #x7A #x1E #x67
    #x9A #x46 #xA9 #xAA #x6A #x9B #x8F #x1E #x3C #x72 #xE5 #x8A #x28 #xA2 #x8A #x28
    #xA2 #x8A #x28 #xA2 #x8A #x28 #xA2 #x98 #x1F #x6A #x9E #xDE #x2B #xD7 #x5C #x71
    #xBF #x39 #xC5 #xAE #xAD #x6A #xBA #xBC #x8C #x1D #x52 #x44 #x80 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x70 #xFF #xF1 #x4C #x80 #x25 #x3F #xFC
    #x21 #x4C #x6C #xFE #x07 #xFC #x7F #xC7 #xFC #x4C #x5B #x27 #xBA #xCC #x44 #xC2
    #x6C #xD4 #x4A #x2A #xEA #x6D #x2F #x6F #xA9 #xC5 #xB6 #xB5 #x72 #xDF #xFC #x7D
    #x7D #xFC #x89 #x7A #xBB #xFF #xFB #x9F #x1F #xAF #x02 #x5E #xAE #x7F #xFD #xBF
    #x8F #xD7 #x50 #x6A #xF5 #xE8 #x6D #x4E #xCD #x58 #x1D #x00 #xEF #x3C #xF3 #x35
    #x96 #xCB #x3D #xC2 #x8B #xDF #xEC #xAC #x66 #x7A #x44 #xD5 #x83 #x6D #x47 #x3A
    #x2C #xB4 #x36 #xD5 #x39 #xD6 #xB2 #xE0 #xAA #x66 #x71 #x30 #xAB #xFE #x48 #x4F
    #xCA #x42 #x6F #x5E #x09 #x09 #x09 #x09 #xBC #xE1 #x21 #x21 #x27 #x1D #xC2 #x42
    #x42 #x4E #x4C #xB7 #x77 #x09 #x09 #x09 #x38 #xB6 #x9D #xDC #x24 #x24 #xA8 #x4C
    #xD9 #x3B #xBF #xF2 #xF1 #xFC #x30 #xEC #x94 #x41 #xAE #x7A #xD1 #x62 #xD5 #x27
    #xF3 #x6D #xD8 #xD3 #x5C #x93 #x96 #x08 #xE2 #x5B #x5A #x61 #xA0 #x26 #xCE #xB6
    #x7D #x54 #x98 #x56 #xA6 #x96 #x94 #x30 #xBF #xF1 #x81 #xBE #x4C #x0C #x56 #xE8
    #x30 #x30 #x31 #xBB #xB9 #x03 #x03 #x1B #x56 #x4E #x0C #x0C #x0D #x2C #xAA #x77
    #x70 #x60 #x60 #x63 #x72 #xCA #xEE #xFF #xCF #xF9 #xFA #x35 #x40 #x37 #xEA #xBD
    #xCD #x5A #x86 #x1D #x75 #xE5 #xF0 #xE3 #xB3 #xD3 #xA6 #x0C #xD2 #xD4 #x97 #xFE
    #x4E #x89 #x09 #x09 #x09 #x09 #x09 #x09 #x09 #x09 #x09 #x38 #x12 #x12 #x72 #x60
    #x76 #xE1 #xEB #xD8 #xF5 #xEC #x7A #xF5 #xA5 #xED #xF5 #x38 #xB6 #xD6 #xAE #x5B
    #xFF #x8F #xAF #xBF #x91 #x2C #x7F #xF4 #xF8 #xFD #x78 #x12 #xC7 #xFF #x4F #x8F
    #xD7 #x50 #x68 #xF4 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x1C #xFF #xF1 #x4C #x80 #x1B #xBF #xFC #x21 #x7A #x0F #xFF #xFF #xFE #x00
    #x04 #x2D #xB6 #x8E #xC3 #x41 #xE9 #x84 #x9A #x11 #x0E #x84 #x42 #xF1 #xD7 #xDB
    #xF8 #xF8 #xEB #x8E #xBA #x9A #xD5 #x49 #x5C #x54 #xA9 #x32 #x1D #xF6 #xAB #x4A
    #x95 #xAD #x6F #x05 #x2D #xF5 #xEC #x4B #x31 #x7C #x54 #xF7 #x60 #xDB #xA5 #xF2
    #xB2 #x4B #x4C #xA4 #x1F #x5E #xC0 #x81 #xF6 #x6C #x7C #x1F #xB3 #x12 #x18 #x3E
    #xCD #x63 #x02 #xAA #xA5 #x7B #x87 #xEA #x3F #x51 #xFF #xC7 #xF2 #x3B #x35 #xFB
    #x0A #xD2 #x5D #xAD #xF5 #x2F #x82 #xEB #x58 #xE5 #x4E #xE4 #x73 #x9D #xA7 #x8C
    #xE5 #x36 #x15 #x28 #x32 #x6D #x3D #xB5 #x65 #x56 #x25 #x41 #xB1 #x6B #x3B #x3A
    #xD5 #xA9 #x31 #x0C #xD9 #xB3 #x65 #x58 #xB0 #x3E #x18 #x61 #x86 #x0E #x2C #xD8
    #xE3 #x8E #x2C #x55 #xBC #x9A #xD4 #xD4 #x41 #x41 #x47 #x6D #x05 #x05 #x05 #xA2
    #x15 #xCF #x02 #x9E #x19 #xA3 #x02 #xD3 #x24 #x4F #x07 #x53 #x1B #xAF #x3B #x19
    #xA2 #x3D #x8B #x64 #x41 #x9C #xAE #xED #x28 #x88 #x51 #xD6 #x9F #xC7 #xA1 #xF0
    #xE8 #x7C #x2F #x1D #x7D #xBF #x8F #x8E #xB8 #xEB #xA9 #xAD #x54 #x95 #xC5 #x4A
    #x93 #x21 #xDF #x6A #xB4 #x16 #xD8 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x07 #xFF
    #xF1 #x4C #x80 #x1E #x1F #xFC #x21 #x1A #x0F #xFF #xFF #xFA #x58 #x03 #x6D #x9E
    #x0A #xCC #xD0 #xB0 #x74 #x4A #x1D #x0B #x0B #x42 #xA3 #xD2 #x3B #xE7 #xFB #xFF
    #xF4 #xFF #x7F #xF6 #xF3 #xCF #xC7 #x19 #x2B #x35 #xBB #xEA #x15 #x1F #xFC #xEE
    #x39 #x5E #xB7 #x2A #x28 #x33 #x4F #x15 #x55 #x9A #x8E #xF4 #xDA #x62 #x79 #x83
    #x82 #x55 #x2F #xCC #xFB #xCE #x83 #x54 #x7C #xE6 #x3C #x48 #xFA #x0A #xFE #x28
    #xF3 #x63 #xDE #x7E #xAC #xAA #x8A #xA8 #xAA #x85 #x4A #x92 #xA8 #x19 #x96 #x71
    #xA0 #x90 #x50 #x19 #x76 #x61 #xA3 #xBA #x7C #xF2 #xFA #xDD #xA7 #x04 #x99 #xFE
    #x92 #xD1 #x24 #xE1 #x97 #xE3 #xD0 #xB7 #x0D #x40 #xFF #xAB #xBE #xB7 #x8F #x62
    #xEA #x5D #x9B #xA3 #x14 #xB7 #x92 #xB2 #xF9 #x5D #x05 #x2B #x48 #x3B #x38 #xA8
    #x78 #xDA #x1C #x06 #xFA #x0C #x2C #x39 #xED #x02 #x06 #xBE #xAD #x6B #x06 #xE4
    #x1C #x1A #x7A #xF8 #xD0 #x34 #x61 #x27 #x14 #xD3 #xA2 #x7C #x1C #xA6 #x25 #xD3
    #xE9 #x85 #x5F #x97 #xAB #x33 #xC1 #x36 #xE8 #xBA #xB9 #xEF #x53 #x1F #xBE #x30
    #x6D #x1C #x68 #x44 #x3A #x21 #x0E #x84 #x45 #xA1 #xF1 #xE9 #x1D #xF3 #xFD #xFF
    #xFA #x7F #xBF #xFB #x79 #xE7 #xE3 #x8C #x95 #x9A #xDD #xF5 #x0A #x8F #xFE #x77
    #x1C #xAF #x42 #x28 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #xE0)))

(defparameter *mlt-at3-s*
  (make-array 768 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xA3 #x00 #x00 #x90 #xD9 #x78 #xCF #xED #xA0 #x05 #x25 #xC0 #xA7 #x2E #x4E #x3F
    #x13 #xD0 #xC8 #xEC #x11 #xB9 #x7B #xEC #xF7 #x92 #x22 #x39 #x0B #x27 #xD5 #xAC
    #xA7 #xA5 #x67 #xFF #xB2 #xCA #x3C #x9B #x1D #x76 #x7F #x3D #x9E #xDD #xE4 #x3E
    #x7E #xD6 #xB8 #x8F #x52 #xF6 #x79 #xBE #x77 #xFF #x4D #x76 #x0F #xCB #xBF #xBF
    #x1C #xFF #xDA #xE6 #xB3 #xE8 #xBE #x60 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #xA3 #x00 #x00 #x90 #xD9 #x78 #xC7 #x5D #x00 #x29 #x77 #x09 #xCB #xBA #x76 #x08
    #xDF #x8A #x57 #xA1 #x91 #xD7 #xF8 #xBE #xF7 #xAB #x52 #xD7 #xB3 #xDB #xB5 #x2D
    #x7E #xDE #xFA #xCF #xD0 #xC9 #xDF #xF5 #xCC #xEE #x3B #x9C #x9C #x99 #x1F #x99
    #xAF #xBF #x73 #x89 #xA6 #xFE #xB9 #xF1 #xFB #xAE #x7D #xE8 #x56 #x9F #xB6 #x56
    #xDF #x55 #xFE #x4F #x9F #xB3 #x7C #xBE #x44 #xBB #xD7 #xEC #xB9 #x67 #x95 #x77
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #xA3 #x4A #x46 #x82 #x62 #x3C #x00 #x02 #xBB #x90 #xE5 #xDC #xA7 #xA1 #x92 #x08
    #xDC #x7E #x29 #x5E #xDA #x67 #x99 #xB4 #x93 #xB8 #x54 #xE1 #x27 #x72 #x7F #x76
    #x8B #x22 #x51 #x75 #xB4 #x46 #x05 #xA4 #x5E #x6E #xC7 #xFC #xC1 #x26 #x79 #x17
    #x6B #x6B #xF3 #xED #x7B #x8A #x1C #x6C #x5E #x89 #x9C #x47 #xA6 #xB8 #x10 #x18
    #xEC #x39 #xB4 #x75 #x6B #x6F #x93 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #xA3 #x4C #x47 #x82 #x72 #x44 #x00 #x02 #xBC #xA1 #x2E #xE5 #x27 #xE2 #x96 #x19
    #x1D #x82 #x37 #x1F #x76 #x6E #x5B #x3E #x28 #x8D #xBD #x61 #xE7 #x1A #xCA #x3F
    #xC4 #x98 #xAA #x5E #x2A #xE6 #xB4 #x53 #xE1 #x34 #x09 #x85 #xB5 #x89 #x3A #x7E
    #x99 #xEE #x38 #x66 #x7F #x3B #xCD #xAF #xD0 #x89 #xE6 #x69 #xEA #x69 #x6F #xAF
    #x8A #xD1 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))

(defparameter *mlt-at3-j*
  (make-array 384 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #xA2 #x00 #x01 #x04 #xE0 #xDC #xA4 #xE3 #xF1 #x3D #x0C #x8E #xC1 #x3F #x6B #xBF
    #xCD #xDE #xDD #xFF #x4C #xDE #xA7 #x39 #xFF #x8B #x73 #x5F #xBA #x4B #x97 #x66
    #x8D #xB8 #xEC #xDF #x39 #xDE #xCC #xF6 #x75 #xD9 #x52 #xE9 #xBF #xC8 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x94 #xFD #xA1
    #x3C #xBC #x5F #xBF #x7F #x1E #x7E #x9E #xFF #x4D #xBE #xF7 #x9D #x9B #x79 #xD9
    #xF8 #x4B #xEC #x2F #x7E #x23 #xD8 #xE9 #x28 #xA7 #x00 #x00 #xBE #x11 #xF8 #xF8
    #xA2 #x4A #x46 #x82 #x62 #x3C #x00 #x58 #xD9 #x78 #xC7 #xB5 #x00 #x23 #x2E #x05
    #x38 #x9E #x86 #x48 #x23 #x71 #xF8 #x80 #xBD #x75 #x08 #xCE #xB4 #xB1 #xF2 #x21
    #x12 #x39 #xF3 #x1B #x74 #x5E #x0F #x0E #x7F #x97 #x69 #x60 #x30 #xDB #x3F #x29
    #x0F #xE1 #xB6 #x53 #x2A #xF2 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x0B #x34 #xFD #xAC #xA0 #x1B
    #x35 #x7F #x0E #x5F #xC3 #x4A #x43 #xB2 #x30 #x0B #xD7 #xDF #xD7 #xDE #x6C #x64
    #x58 #x8A #x9F #x84 #xBB #x0B #x00 #x44 #x72 #x82 #x47 #x4C #xCE #xB6 #xF8 #xF8)))

(defparameter *mlt-at3p*
  (make-array 1024 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #x2B #x05 #x39 #x41 #x4E #x5C #x27 #x28 #x29 #xCB #x88 #xE3 #xD0 #x45 #x23 #x8F
    #x41 #x14 #x8E #x3C #x36 #xF4 #x32 #x3B #x04 #x6E #x3F #x13 #x6F #x00 #x6C #xB1
    #xB8 #x6C #x58 #xD9 #x3F #x5F #xFE #x7B #xBD #x2F #x7B #xC4 #x72 #xF9 #xFA #xE7
    #xC7 #x9E #xF9 #xE7 #x3A #x6E #xE3 #xF7 #x9B #xFB #x49 #xD7 #x7E #xFE #x8F #xE7
    #x79 #x51 #xF2 #xE3 #xBF #x77 #xD5 #xFF #x1F #xC3 #xDC #x7F #x5A #x7F #x8E #xFA
    #x59 #xF9 #xBF #xFC #x7F #xF4 #x7E #x6B #x4F #x79 #xA7 #xEC #x6C #x37 #xD6 #x01
    #x3D #x77 #x40 #x55 #x79 #x24 #x50 #x04 #x8E #xFE #x3E #xD5 #x9F #xEA #xC7 #xF7
    #x43 #xFB #xA3 #xFD #xD8 #xF6 #xAC #x7B #x54 #x7D #xBB #x1D #x5D #xC8 #x3F #x55
    #xFD #x77 #xDC #xA7 #x54 #x54 #xBB #x7F #xC8 #x3C #x6B #xA3 #xBC #xEA #x97 #x1A
    #xE7 #xCF #x9D #xB7 #xF6 #x19 #x3D #x87 #xFB #xB7 #xC7 #xF7 #xF7 #x7D #xD4 #x77
    #xFA #xFD #xDF #xF1 #xEA #xF5 #x3E #xAF #xF9 #xD7 #x7B #xD4 #x3E #x6F #x0F #x31
    #xF7 #xF5 #x9F #xAF #xD5 #xE1 #xFC #x7C #xAF #x74 #xB1 #xFC #x7F #xEF #xEB #xFF
    #xE5 #xCF #xF7 #xEB #xF7 #xED #xF9 #x30 #xEE #xF0 #x6C #xFF #xF7 #x07 #xFE #xF7
    #x79 #x9F #xE3 #xB7 #xEE #x7F #x5F #xAB #xE2 #xDD #xEB #xF6 #xFF #x72 #xE3 #xF0
    #xF8 #x5F #xE1 #xE5 #xF1 #xDD #xAE #x3C #x9F #xA1 #xC3 #x19 #xF1 #x1B #xFF #xBF
    #xB1 #x9F #x33 #xB7 #xFB #x7B #x39 #x71 #x1B #x7F #xB7 #xA1 #x97 #x13 #xBF #xEB
    #x7A #xDB #xF2 #xDE #x79 #x3F #xC6 #xDF #xC7 #xEB #x40 #x60 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x2B #x05 #x39 #x41 #x4E #x5C #x82 #xD6 #xB5 #x8E #xBF #x0C #x72 #xBA #xFC #x31
    #xCA #xEB #xE3 #x8F #xC4 #xDB #xD0 #xC8 #xEC #x11 #xB8 #xFE #x0A #x72 #xF0 #x53
    #x80 #x9C #xBB #x82 #x9C #xBF #xB7 #xCA #xBF #x9F #xD2 #x75 #xBF #x96 #x7F #x37
    #x71 #xBC #xD3 #xFF #xA6 #xE8 #x3C #xCA #xE1 #xF5 #xBF #x67 #x07 #xEE #xF2 #xFC
    #xD4 #xF7 #xFF #x33 #xDF #xFC #xCF #x7F #xF1 #x7E #xFF #xEE #x7D #xDE #x43 #xFC
    #x8F #xF2 #x9F #xF6 #x7E #x3F #xBF #xEE #xBD #xDD #x71 #xE1 #xB7 #xDF #xFF #xF0
    #xFF #x3A #xB6 #xFF #x55 #xF0 #xEB #xD4 #x83 #x5F #x93 #x87 #x3B #x57 #xFF #xC7
    #xFF #x60 #xFE #xF1 #xFE #x57 #xD0 #xC4 #xFE #xFF #xC7 #xF8 #x7C #x1F #xBF #xD2
    #x7F #x77 #xBB #xF0 #xBC #xBF #x1B #xFA #xFE #x9D #xB5 #xA2 #xF3 #x7F #xEF #x34
    #xDF #xCC #xBF #xCA #xB7 #x7E #x99 #xFA #x7F #xC2 #xF4 #x8F #xEE #x78 #xB6 #xF0
    #xF8 #x14 #xD7 #x57 #xA3 #x83 #xD5 #x75 #xFF #x33 #xE7 #x0F #xFA #x07 #xCB #x70
    #x59 #x56 #x9E #xFF #xD5 #xD9 #xED #x62 #xDE #xD4 #xF0 #x47 #xDE #x57 #xF1 #xB7
    #xCE #xEB #x4F #x91 #x8E #xB5 #xF6 #xDD #xCF #xC3 #xE5 #xE3 #xF9 #xC7 #xD9 #x7E
    #x6F #xEF #x4D #x0F #xA6 #x5F #x9B #xFA #xC7 #xC7 #xDF #xCF #xBB #x7F #xBF #x28
    #xFC #xE3 #x1F #xBF #x39 #xED #x7D #xFC #x3F #xFF #xFF #x3C #xAE #x1C #xF8 #xE7
    #xEF #x7F #xE7 #x3F #xFF #x9F #x89 #xCE #xBF #xBD #xEF #x3E #x13 #xBA #x2F #xA1
    #x6D #x29 #xF8 #xDD #x55 #x9B #xAA #x1E #x08 #xFE #xED #x21 #xBC #x53 #xCA #x7E
    #xC5 #x98 #x9E #xFE #xE6 #x79 #xFB #x89 #xEF #xFE #x6F #x9F #xF8 #xBE #x7E #xE6
    #x7B #xFB #x9B #xE7 #xFE #x27 #xB5 #x7D #xBD #xD1 #x08 #x0B #x01 #x65 #x10 #x80
    #xD2 #x16 #x5C #xD6 #xC7 #xE4 #x7E #x08 #x85 #xF4 #x24 #x39 #xA4 #x42 #xEA #x2E
    #xA9 #x64 #x69 #x23 #xF0 #x20 #xBE #x84 #x85 #xD4 #x2C #x98 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))

(defparameter *mlt-at9*
  (make-array 960 :element-type '(unsigned-byte 8) :initial-contents
   '(
    #x18 #xF2 #x34 #xF3 #x9C #x6A #xF8 #x21 #x8A #x84 #xF7 #xC6 #x75 #x7C #x67 #x57
    #xC5 #x6D #x3A #x56 #xD3 #xA5 #x6D #x3A #x46 #xAC #x5C #xAA #x55 #xD7 #xEB #xBA
    #x71 #x75 #x9A #x00 #x86 #x30 #xF8 #x6E #x78 #x0D #xFF #x47 #xA2 #x1D #x14 #x63
    #x03 #xD6 #x1B #x93 #xA6 #xEC #x8C #x3F #x3F #x62 #xC0 #x98 #x22 #xC3 #x32 #xF8
    #xAB #x8B #xD7 #xE1 #x36 #xE4 #x7B #x61 #xD8 #xE6 #xE7 #x55 #x00 #x39 #x6B #x89
    #xBB #x3B #x2E #x9A #x39 #x49 #x18 #x67 #x13 #x98 #x8A #xCC #x2C #xD9 #xB6 #x2C
    #x3F #x6C #x3E #x0C #xA0 #x4C #x58 #x0A #x66 #xAE #x6F #xF8 #xE6 #x22 #xC5 #xB4
    #x14 #x85 #xFC #xBA #x3A #x85 #xD4 #x1B #xE5 #xE3 #xAD #xBB #xDB #xC4 #x43 #xE1
    #x7C #x36 #xFD #x49 #xB6 #x48 #xAA #xDD #x37 #xB2 #xF8 #xB9 #xFA #x41 #x70 #x1D
    #xA9 #xD0 #xF9 #x48 #x99 #xD1 #x96 #xFD #xC9 #xE9 #xB6 #x95 #x44 #x2E #x6D #x21
    #xA3 #x67 #x8C #x98 #x03 #xB8 #x9D #xAB #xA7 #x4D #x1D #x67 #xB9 #xC8 #x7A #x97
    #xA5 #xAE #xDD #x38 #xFA #xB8 #x4D #x44 #x0A #xA4 #x48 #x91 #x22 #x44 #x89 #x19
    #xA1 #xF2 #x3D #x8B #xC5 #xBD #x11 #x2D #xDB #x0D #xD9 #xEC #xA5 #x05 #x31 #x3D
    #x36 #x92 #x52 #x4B #xEE #xFF #xE2 #x74 #x89 #xBB #x2C #x54 #xE7 #xD8 #xFE #xE3
    #x35 #xA4 #x48 #x91 #x22 #x44 #x89 #x1F #xFF #x03 #x97 #xAD #x86 #x5B #x21 #x8E
    #x6D #xD0 #x73 #x33 #xA7 #xC0 #x13 #x2F #x99 #x7E #x19 #x9F #x55 #xDE #xC2 #x1F
    #x3F #x4B #xD8 #x35 #xD3 #x47 #xB2 #xE6 #x70 #x9C #x7A #x52 #xF8 #xDA #x01 #xFE
    #x5D #xEB #xF7 #xB5 #xB1 #xF9 #xF6 #x7C #x7F #x6A #x4E #x47 #x3D #xE0 #xED #x38
    #xD5 #xF0 #x43 #x15 #x0B #x66 #xA3 #x43 #x43 #x43 #x43 #x43 #x43 #x5C #xDA #x36
    #xA8 #x58 #x02 #x2F #x95 #x80 #xB2 #x7D #x7A #xAB #xD3 #x7A #x7F #x30 #xE3 #x34
    #x38 #x08 #xA3 #x25 #x7F #x01 #x02 #x51 #x2C #x76 #x92 #x7E #x7E #xB4 #x66 #xD4
    #xE2 #x51 #x14 #xE9 #x33 #x51 #xA1 #xA1 #xA1 #xA1 #xA1 #xA1 #xA1 #x0B #xEF #x8F
    #x01 #x9C #x1B #xA4 #x12 #xDC #xC9 #xD5 #xFE #xDB #x27 #xE8 #x8C #x6F #xFE #xFC
    #x77 #x82 #x69 #xD5 #x31 #x91 #xA2 #xC6 #x9E #x73 #x8F #xAB #x84 #xD4 #x40 #x81
    #x58 #x44 #xF4 #xF2 #x52 #x53 #xF3 #xCF #x49 #x25 #x3F #x2F #x47 #xBA #x31 #x3E
    #x11 #xFE #xF3 #x80 #x79 #xCB #x8F #x83 #x67 #xB0 #x3B #xD5 #xEA #xB6 #x9F #xFF
    #xAB #x72 #x4B #xB2 #x4F #x07 #xA9 #x13 #x92 #x9F #x8C #x77 #xE8 #x32 #xD0 #x2D
    #x24 #x84 #x0D #xAE #x2F #x26 #x29 #x90 #xAF #x4C #x62 #xB7 #x86 #x85 #xD9 #xAE
    #x7D #x77 #x86 #xBC #xA1 #x45 #x0A #x28 #x51 #x42 #x8A #x14 #x50 #xA2 #x85 #x14
    #xE9 #x1C #xF9 #x5D #x5F #x05 #x73 #x02 #x23 #xBC #x59 #xA9 #xEE #x67 #x22 #x53
    #x7D #xF9 #x97 #x0B #xC1 #xFE #x2B #xE6 #x9E #x3E #xE1 #x7C #x20 #xE1 #x5A #xBE
    #xEC #x92 #x9C #x40 #xE9 #x4D #x6C #xBE #xF9 #xC0 #x3C #x67 #x51 #xD2 #x2C #xE3
    #x96 #x05 #x90 #xAB #xBB #x77 #xE7 #x5C #x03 #xED #x7C #x50 #xA4 #x5E #x20 #xD8
    #xD5 #x76 #x57 #x64 #x25 #x3E #xE9 #xA0 #xAB #x17 #x11 #xEB #xC5 #x8B #x55 #xD7
    #x93 #x96 #x7B #x10 #x88 #x6D #xC3 #x40 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))

(defvar *mlt-fails* 0)

(defun mlt-check (label ok)
  (declare (type u32 ok))
  (host-write-string label)
  (if (= ok 1)
      (host-write-string " ok")
      (progn (setq *mlt-fails* (+ *mlt-fails* 1)) (host-write-string " WRONG")))
  (host-newline))

(defun mlt-abs (x)
  (declare (type s32 x))
  (if (< x 0) (- x) x))

(defun mlt-test-yuv ()
  ;; 1. BT.601 full-range YUV420P -> RGBA (4x4 flat grey: Y=128, U=128, V=128 -> 128,128,128,255)
  (let ((y-ea #x00020000) (u-ea #x00020100) (v-ea #x00020200) (dst #x00021000))
    (declare (type u32 y-ea u-ea v-ea dst))
    (dotimes (i 16) (mem-write 8 (+ y-ea i) 128))
    (dotimes (i 4)  (mem-write 8 (+ u-ea i) 128) (mem-write 8 (+ v-ea i) 128))
    (let ((ok 1))
      (declare (type u32 ok))
      (when (/= (media-yuv-convert-guest y-ea u-ea v-ea 4 2 4 4 +ml-yuv420p+ +media-matrix-bt601+ +media-range-full+ dst 16 media-pixel-rgba) 0)
        (setq ok 0))
      (dotimes (i 16)
        (let ((a (+ dst (* i 4))))
          (when (or (/= (mem-read 8 a) 128) (/= (mem-read 8 (+ a 1)) 128)
                    (/= (mem-read 8 (+ a 2)) 128) (/= (mem-read 8 (+ a 3)) 255))
            (setq ok 0))))
      (mlt-check "yuv420p bt601 full grey->rgba" ok))
    ;; 2. BT.709 limited-range NV12 -> BGRA & RGB565 (Y=16 -> black 0,0,0; Y=235 -> white 255,255,255)
    (let ((nv-uv #x00020300) (ok 1))
      (declare (type u32 nv-uv ok))
      (dotimes (i 8) (mem-write 8 (+ y-ea i) 16))
      (dotimes (i 8) (mem-write 8 (+ y-ea 8 i) 235))
      (dotimes (i 8) (mem-write 8 (+ nv-uv i) 128))
      (when (/= (media-yuv-convert-guest y-ea nv-uv 0 4 4 4 4 +ml-nv12+ +media-matrix-bt709+ +media-range-limited+ dst 16 media-pixel-bgra) 0)
        (setq ok 0))
      (when (or (/= (mem-read 8 dst) 0) (/= (mem-read 8 (+ dst 3)) 255)
                (/= (mem-read 8 (+ dst 32)) 255) (/= (mem-read 8 (+ dst 33)) 255)
                (/= (mem-read 8 (+ dst 34)) 255) (/= (mem-read 8 (+ dst 35)) 255))
        (setq ok 0))
      (when (/= (media-yuv-convert-guest y-ea nv-uv 0 4 4 4 4 +ml-nv12+ +media-matrix-bt709+ +media-range-limited+ dst 8 media-pixel-rgb565) 0)
        (setq ok 0))
      (when (or (/= (mem-read 16 dst :le) 0) (/= (mem-read 16 (+ dst 16) :le) #xFFFF))
        (setq ok 0))
      (mlt-check "nv12 bt709 limited->bgra+rgb565" ok))
    ;; 3. BT.2020 full-range GRAY8 -> ARGB
    (let ((ok 1))
      (declare (type u32 ok))
      (dotimes (i 16) (mem-write 8 (+ y-ea i) (* i 16)))
      (when (/= (media-yuv-convert-guest y-ea 0 0 4 0 4 4 +ml-gray8+ +media-matrix-bt2020+ +media-range-full+ dst 16 media-pixel-argb) 0)
        (setq ok 0))
      (dotimes (i 16)
        (let ((a (+ dst (* i 4))) (v (* i 16)))
          (when (or (/= (mem-read 8 a) 255) (/= (mem-read 8 (+ a 1)) v)
                    (/= (mem-read 8 (+ a 2)) v) (/= (mem-read 8 (+ a 3)) v))
            (setq ok 0))))
      (mlt-check "gray8 bt2020 full->argb" ok))))

(defun mlt-test-jpeg ()
  (let ((src-ea #x00010000) (dst-ea #x00030000))
    (declare (type u32 src-ea dst-ea))
    (dotimes (i 273) (mem-write 8 (+ src-ea i) (aref *mlt-jpg* i)))
    (let ((h (media-lisp-open media-jpeg)))
      (declare (type s32 h))
      (mlt-check "jpeg open" (if (>= h 0) 1 0))
      (let* ((hu (the u32 h))
             (inr (media-lisp-input hu src-ea 273))
             (decr (media-lisp-decode hu 273)))
        (declare (type u32 hu) (type s32 inr decr))
        (mlt-check "jpeg input+decode" (if (and (= inr 273) (= decr 1)) 1 0))
        (mlt-check "jpeg dims+color"
                   (if (and (= (media-lisp-width hu) 16) (= (media-lisp-height hu) 8)
                            (= (media-lisp-components hu) 3) (= (media-lisp-color hu) media-color-ycbcr))
                       1 0))
        ;; Verify all 4 MEDIA-PIXEL-* formats (ARGB, RGBA, RGB, GREY) with non-contiguous pitch 80
        (let ((all-ok 1))
          (declare (type u32 all-ok))
          (loop for fmt from 1 to 4 do
            (let ((bpp (case fmt (3 3) (4 1) (t 4))))
              (declare (type u32 bpp))
              (when (/= (media-lisp-image hu dst-ea 80 fmt) 0) (setq all-ok 0))
              (dotimes (y 8)
                (dotimes (x 16)
                  (let* ((p (+ dst-ea (* 80 y) (* bpp x)))
                         (wr (* 16 x))
                         (wg (* 32 y))
                         (wb 128)
                         (wl (truncate (+ (* 299 wr) (* 587 wg) (* 114 wb) 500) 1000)))
                    (declare (type u32 p wr wg wb wl))
                    (case fmt
                      (1 (when (or (/= (mem-read 8 p) 255)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 1))) (the s32 wr))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 2))) (the s32 wg))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 3))) (the s32 wb))) 6))
                           (setq all-ok 0)))
                      (2 (when (or (> (mlt-abs (- (the s32 (mem-read 8 p)) (the s32 wr))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 1))) (the s32 wg))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 2))) (the s32 wb))) 6)
                                   (/= (mem-read 8 (+ p 3)) 255))
                           (setq all-ok 0)))
                      (3 (when (or (> (mlt-abs (- (the s32 (mem-read 8 p)) (the s32 wr))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 1))) (the s32 wg))) 6)
                                   (> (mlt-abs (- (the s32 (mem-read 8 (+ p 2))) (the s32 wb))) 6))
                           (setq all-ok 0)))
                      (t (when (> (mlt-abs (- (the s32 (mem-read 8 p)) (the s32 wl))) 6)
                           (setq all-ok 0)))))))))
          (mlt-check "jpeg image argb+rgba+rgb+grey" all-ok))
        ;; Verify packed picture sample readback (ch 0..2, ch 4..6, ch 8 NV12)
        (let* ((y0 (media-lisp-sample hu 0 0))
               (y1 (media-lisp-sample hu 0 1))
               (y2 (media-lisp-sample hu 0 2))
               (y3 (media-lisp-sample hu 0 3))
               (p4 (wrap 32 (media-lisp-sample hu 4 0)))
               (want4 (logior (logand y0 #xFF) (ash (logand y1 #xFF) 8)
                              (ash (logand y2 #xFF) 16) (ash (logand y3 #xFF) 24)))
               (nv (wrap 32 (media-lisp-sample hu 8 0)))
               (u0 (logand (media-lisp-sample hu 1 0) #xFF))
               (v0 (logand (media-lisp-sample hu 2 0) #xFF))
               (pack-ok (if (and (= p4 want4) (= (logand nv #xFF) u0) (= (logand (ash nv -8) #xFF) v0)) 1 0)))
          (declare (type s32 y0 y1 y2 y3) (type u32 p4 want4 nv u0 v0 pack-ok))
          ;; Verify odd/non-aligned dimensions (13x5, YUV420p) on packed ch 4/5/6 & NV12 ch 8 (row-straddle + tail)
          (let ((ow (aref *ml-width* hu)) (oh (aref *ml-height* hu)) (ol (aref *ml-layout* hu))
                (oyp (aref *ml-ypitch* hu)) (ocp (aref *ml-cpitch* hu)) (oc (aref *ml-codec* hu)))
            (declare (type u32 ow oh ol oyp ocp oc))
            (setf (aref *ml-width* hu) 13 (aref *ml-height* hu) 5
                  (aref *ml-layout* hu) +ml-yuv420p+ (aref *ml-ypitch* hu) 16 (aref *ml-cpitch* hu) 8)
            ;; Test both *jpeg-plane-* path and VP9 zero-copy *vid-pool-* path
            (dotimes (mode 2)
              (when (= mode 1)
                (vid-slot-init 0 13 5 64)
                (let ((yo (aref *vid-slot-yo* 0)) (ys (aref *vid-slot-ys* 0))
                      (co (aref *vid-slot-co* 0)) (cs (aref *vid-slot-cs* 0)))
                  (declare (type u32 yo ys co cs))
                  (dotimes (ry 5)
                    (dotimes (rx 13)
                      (setf (aref *vid-pool-y* (+ yo (* ry ys) rx)) (wrap 8 (+ (* ry 17) rx 3)))))
                  (dotimes (ry 3)
                    (dotimes (rx 7)
                      (setf (aref *vid-pool-u* (+ co (* ry cs) rx)) (wrap 8 (+ (* ry 23) rx 41))
                            (aref *vid-pool-v* (+ co (* ry cs) rx)) (wrap 8 (+ (* ry 29) rx 97))))))
                (vid-set-out-slot 0)
                (setf (aref *ml-codec* hu) media-vp9))
              ;; Check all words + 1 past-end word for ch 4 (Y: 65B -> 18 words), ch 5/6 (U/V: 21B -> 7 words), ch 8 (NV12: 42B -> 12 words)
              (dotimes (ci 4)
                (let ((ch (case ci (0 4) (1 5) (2 6) (t 8)))
                      (pch (case ci (0 0) (1 1) (2 2) (t 8)))
                      (nw (case ci (0 18) (1 7) (2 7) (t 12))))
                  (declare (type u32 ch pch nw))
                  (dotimes (wi nw)
                    (let* ((base (* wi 4))
                           (got (wrap 32 (media-lisp-sample hu ch wi)))
                           (ref (logior (media-lisp-pic-byte hu pch base)
                                        (ash (media-lisp-pic-byte hu pch (+ base 1)) 8)
                                        (ash (media-lisp-pic-byte hu pch (+ base 2)) 16)
                                        (ash (media-lisp-pic-byte hu pch (+ base 3)) 24))))
                      (declare (type u32 base got ref))
                      (when (/= got ref) (setq pack-ok 0)))))))
            (setf (aref *ml-width* hu) ow (aref *ml-height* hu) oh (aref *ml-layout* hu) ol
                  (aref *ml-ypitch* hu) oyp (aref *ml-cpitch* hu) ocp (aref *ml-codec* hu) oc))
          (mlt-check "jpeg sample packed+nv12" pack-ok))
        (mlt-check "jpeg flush" (if (= (media-lisp-flush hu) 0) 1 0))
        (media-lisp-close hu)))))

(defun mlt-test-mp3 ()
  (let ((src-ea #x00018000))
    (declare (type u32 src-ea))
    (let ((h (media-lisp-open media-mp3)))
      (declare (type s32 h))
      (mlt-check "mp3 open" (if (>= h 0) 1 0))
      (let ((hu (the u32 h))
            (ok 1)
            (peak-l 0)
            (peak-r 0)
            (zc-l 0)
            (zc-r 0))
        (declare (type u32 hu ok peak-l peak-r zc-l zc-r))
        (dotimes (fr 3)
          (let ((off (* fr 384)))
            (declare (type u32 off))
            (dotimes (i 384) (mem-write 8 (+ src-ea i) (aref *mlt-mp3* (+ off i))))
            (let* ((inr (media-lisp-input hu src-ea 384))
                   (ns (media-lisp-decode hu 384)))
              (declare (type s32 inr ns))
              (when (or (/= inr 384) (/= ns 1152) (/= (media-lisp-channels hu) 2))
                (setq ok 0))
              ;; On frame 2 (steady-state 440Hz L / 660Hz R at 48kHz), check amplitude and zero-crossings
              (when (= fr 2)
                (let ((prev-l 0) (prev-r 0))
                  (declare (type s32 prev-l prev-r))
                  (dotimes (i 1152)
                    (let ((sl (media-lisp-sample hu 0 i))
                          (sr (media-lisp-sample hu 1 i)))
                      (declare (type s32 sl sr))
                      (let ((al (mlt-abs sl)) (ar (mlt-abs sr)))
                        (declare (type u32 al ar))
                        (when (> al peak-l) (setq peak-l al))
                        (when (> ar peak-r) (setq peak-r ar)))
                      (when (and (> i 0) (< prev-l 0) (>= sl 0)) (setq zc-l (+ zc-l 1)))
                      (when (and (> i 0) (< prev-r 0) (>= sr 0)) (setq zc-r (+ zc-r 1)))
                      (setq prev-l sl prev-r sr))))))))
        (mlt-check "mp3 3-frame decode+channels" ok)
        ;; 440Hz over 1152/48000s = 10.56 cycles (10..11 rising ZC); 660Hz = 15.84 cycles (15..16 rising ZC)
        (mlt-check "mp3 stereo 440hz/660hz tone"
                   (if (and (> peak-l 6000) (> peak-r 6000)
                            (>= zc-l 10) (<= zc-l 11)
                            (>= zc-r 15) (<= zc-r 16))
                       1 0))
        (mlt-check "mp3 flush" (if (= (media-lisp-flush hu) 0) 1 0))
        (media-lisp-close hu)))))

(defun mlt-sample-close-p (hu ch idx want tol)
  (declare (type u32 hu ch idx tol) (type s32 want))
  (<= (mlt-abs (- (media-lisp-sample hu ch idx) want)) (the s32 tol)))

(defun mlt-test-aac ()
  ;; 4-frame stereo 48kHz AAC-LC (ADTS and raw ASC #x11 #x90); oracle checkpoints from FFmpeg
  (let ((src-ea #x0001A000)
        (cfg-ea #x00019000))
    (declare (type u32 src-ea cfg-ea))
    (let ((h (media-lisp-open media-aac)))
      (declare (type s32 h))
      (mlt-check "aac open" (if (>= h 0) 1 0))
      (let ((hu (the u32 h))
            (ok 1)
            (off 0))
        (declare (type u32 hu ok off))
        (dotimes (fr 4)
          (let ((flen (case fr (0 233) (1 297) (2 221) (t 240))))
            (declare (type u32 flen))
            (dotimes (i flen) (mem-write 8 (+ src-ea i) (aref *mlt-aac* (+ off i))))
            (let* ((inr (media-lisp-input hu src-ea flen))
                   (ns (media-lisp-decode hu flen)))
              (declare (type s32 inr ns))
              (when (or (/= inr (the s32 flen)) (/= ns 1024) (/= (media-lisp-channels hu) 2))
                (setq ok 0)))
            (setq off (+ off flen))))
        (mlt-check "aac 4-frame adts decode+channels" ok)
        (let ((ora (if (and (mlt-sample-close-p hu 0 64 2236 1)
                            (mlt-sample-close-p hu 0 128 -977 1)
                            (mlt-sample-close-p hu 0 192 -542 1)
                            (mlt-sample-close-p hu 0 256 1925 1)
                            (mlt-sample-close-p hu 1 71 1352 1)
                            (mlt-sample-close-p hu 1 135 152 1)
                            (mlt-sample-close-p hu 1 199 -1599 1)
                            (mlt-sample-close-p hu 1 263 2610 1))
                       1 0)))
          (declare (type u32 ora))
          (mlt-check "aac adts oracle samples" ora))
        (mlt-check "aac flush" (if (= (media-lisp-flush hu) 0) 1 0))
        (media-lisp-close hu)))
    ;; Same 4 frames stripped of 7-byte ADTS header via 2-byte AudioSpecificConfig (#x11 #x90)
    (mem-write 8 cfg-ea #x11)
    (mem-write 8 (+ cfg-ea 1) #x90)
    (let ((h (media-lisp-open-config media-aac cfg-ea 2 0 2 48000)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0))
            (off 0))
        (declare (type u32 hu ok off))
        (when (= ok 1)
          (dotimes (fr 4)
            (let* ((flen (case fr (0 233) (1 297) (2 221) (t 240)))
                   (rlen (- flen 7)))
              (declare (type u32 flen rlen))
              (dotimes (i rlen) (mem-write 8 (+ src-ea i) (aref *mlt-aac* (+ off 7 i))))
              (let* ((inr (media-lisp-input hu src-ea rlen))
                     (ns (media-lisp-decode hu rlen)))
                (declare (type s32 inr ns))
                (when (or (/= inr (the s32 rlen)) (/= ns 1024) (/= (media-lisp-channels hu) 2))
                  (setq ok 0)))
              (setq off (+ off flen))))
          (when (not (and (mlt-sample-close-p hu 0 64 2236 1)
                          (mlt-sample-close-p hu 0 256 1925 1)
                          (mlt-sample-close-p hu 1 199 -1599 1)
                          (mlt-sample-close-p hu 1 263 2610 1)))
            (setq ok 0))
          ;; Corrupt raw frame refused cleanly
          (media-lisp-put hu 0 #xFF)
          (media-lisp-put hu 1 #x00)
          (when (>= (media-lisp-decode hu 2) 0) (setq ok 0))
          (media-lisp-close hu))
        (mlt-check "aac raw asc+oracle+corrupt" ok)))))

(defun mlt-test-atrac3 ()
  (let ((src-ea #x0001B000)
        (cfg-ea #x00019100))
    (declare (type u32 src-ea cfg-ea))
    ;; 1. Single-channel stereo (LP2, 384B frames, 14B WAV extradata)
    (dotimes (i 14) (mem-write 8 (+ cfg-ea i) 0))
    (mem-write 8 cfg-ea 1)
    (mem-write 8 (+ cfg-ea 3) 16)
    (mem-write 8 (+ cfg-ea 10) 1)
    (let ((h (media-lisp-open-config media-atrac3 cfg-ea 14 384 2 44100)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0)))
        (declare (type u32 hu ok))
        (when (= ok 1)
          (dotimes (fr 2)
            (let ((off (* fr 384)))
              (declare (type u32 off))
              (dotimes (i 384) (mem-write 8 (+ src-ea i) (aref *mlt-at3-s* (+ off i))))
              (let* ((inr (media-lisp-input hu src-ea 384))
                     (ns (media-lisp-decode hu 384)))
                (declare (type s32 inr ns))
                (when (or (/= inr 384) (/= ns 1024) (/= (media-lisp-channels hu) 2))
                  (setq ok 0)))))
          (when (not (and (mlt-sample-close-p hu 0 64 -30 0)
                          (mlt-sample-close-p hu 0 128 -311 0)
                          (mlt-sample-close-p hu 0 192 175 0)
                          (mlt-sample-close-p hu 0 256 -187 0)
                          (mlt-sample-close-p hu 1 135 -177 0)
                          (mlt-sample-close-p hu 1 199 -91 0)
                          (mlt-sample-close-p hu 1 263 381 0)
                          (mlt-sample-close-p hu 1 327 -123 0)))
            (setq ok 0))
          (when (/= (media-lisp-flush hu) 0) (setq ok 0))
          (media-lisp-close hu))
        (mlt-check "atrac3 single 2-frame+oracle" ok)))
    ;; 2. Joint-stereo (LP4, 192B frames, rev-SU2 + 0xF8 sync + matrix + weighting)
    (mem-write 8 (+ cfg-ea 6) 1)
    (mem-write 8 (+ cfg-ea 8) 1)
    (let ((h (media-lisp-open-config media-atrac3 cfg-ea 14 192 2 44100)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0)))
        (declare (type u32 hu ok))
        (when (= ok 1)
          (dotimes (fr 2)
            (let ((off (* fr 192)))
              (declare (type u32 off))
              (dotimes (i 192) (mem-write 8 (+ src-ea i) (aref *mlt-at3-j* (+ off i))))
              (let* ((inr (media-lisp-input hu src-ea 192))
                     (ns (media-lisp-decode hu 192)))
                (declare (type s32 inr ns))
                (when (or (/= inr 192) (/= ns 1024) (/= (media-lisp-channels hu) 2))
                  (setq ok 0)))))
          (when (not (and (mlt-sample-close-p hu 0 64 74 0)
                          (mlt-sample-close-p hu 0 128 -234 0)
                          (mlt-sample-close-p hu 0 192 -374 0)
                          (mlt-sample-close-p hu 0 256 20 0)
                          (mlt-sample-close-p hu 1 71 -518 0)
                          (mlt-sample-close-p hu 1 135 297 0)
                          (mlt-sample-close-p hu 1 199 270 0)
                          (mlt-sample-close-p hu 1 263 -504 0)))
            (setq ok 0))
          (when (/= (media-lisp-flush hu) 0) (setq ok 0))
          (media-lisp-close hu))
        (mlt-check "atrac3 joint-stereo 2-frame+oracle" ok)))
    ;; Bad config refused cleanly
    (mlt-check "atrac3 err bad config"
               (if (< (media-lisp-open-config media-atrac3 cfg-ea 5 384 2 44100) 0) 1 0))))

(defun mlt-test-atrac3p ()
  ;; 2-frame stereo ATRAC3+ (WL+SF+CT+spec+pow+swap+neg+win+gain+GHA+IPQF)
  (let ((src-ea #x0001C000))
    (declare (type u32 src-ea))
    (let ((h (media-lisp-open-config media-atrac3plus 0 0 512 2 48000)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0)))
        (declare (type u32 hu ok))
        (when (= ok 1)
          (dotimes (fr 2)
            (let ((off (* fr 512)))
              (declare (type u32 off))
              (dotimes (i 512) (mem-write 8 (+ src-ea i) (aref *mlt-at3p* (+ off i))))
              (let* ((inr (media-lisp-input hu src-ea 512))
                     (ns (media-lisp-decode hu 512)))
                (declare (type s32 inr ns))
                (when (or (/= inr 512) (/= ns 2048) (/= (media-lisp-channels hu) 2))
                  (setq ok 0)))))
          (when (not (and (mlt-sample-close-p hu 0 128 930 0)
                          (mlt-sample-close-p hu 0 256 -413 0)
                          (mlt-sample-close-p hu 0 384 84 0)
                          (mlt-sample-close-p hu 0 512 532 0)
                          (mlt-sample-close-p hu 1 135 149 0)
                          (mlt-sample-close-p hu 1 263 231 0)
                          (mlt-sample-close-p hu 1 391 -257 0)
                          (mlt-sample-close-p hu 1 519 -796 0)))
            (setq ok 0))
          (when (/= (media-lisp-flush hu) 0) (setq ok 0))
          ;; Corrupt frame (start bit = 1) refused cleanly
          (media-lisp-put hu 0 #x80)
          (media-lisp-put hu 1 #x00)
          (when (>= (media-lisp-decode hu 2) 0) (setq ok 0))
          (media-lisp-close hu))
        (mlt-check "atrac3+ stereo 2-frame+oracle+corrupt" ok)))))

(defun mlt-test-atrac9 ()
  ;; Stereo CPE 4-frame superframe (1024 samples/ch, IS + SF0..4 + BEX2/3), 12B & raw 4B config
  (let ((src-ea #x0001D000)
        (cfg-ea #x00019200))
    (declare (type u32 src-ea cfg-ea))
    ;; 12-byte extradata: [2 0 0 0  254 116 29 240  0 0 0 0]
    (dotimes (i 12) (mem-write 8 (+ cfg-ea i) 0))
    (mem-write 8 cfg-ea 2)
    (mem-write 8 (+ cfg-ea 4) 254)
    (mem-write 8 (+ cfg-ea 5) 116)
    (mem-write 8 (+ cfg-ea 6) 29)
    (mem-write 8 (+ cfg-ea 7) 240)
    (dotimes (i 960) (mem-write 8 (+ src-ea i) (aref *mlt-at9* i)))
    (let ((h (media-lisp-open-config media-atrac9 cfg-ea 12 960 2 48000)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0)))
        (declare (type u32 hu ok))
        (when (= ok 1)
          (let* ((inr (media-lisp-input hu src-ea 960))
                 (ns (media-lisp-decode hu 960)))
            (declare (type s32 inr ns))
            (when (or (/= inr 960) (/= ns 1024) (/= (media-lisp-channels hu) 2))
              (setq ok 0)))
          (when (not (and (mlt-sample-close-p hu 0 64 251 0)
                          (mlt-sample-close-p hu 0 128 267 0)
                          (mlt-sample-close-p hu 0 192 -1820 0)
                          (mlt-sample-close-p hu 0 256 -852 0)
                          (mlt-sample-close-p hu 1 71 52 0)
                          (mlt-sample-close-p hu 1 135 -5023 0)
                          (mlt-sample-close-p hu 1 199 -31 0)
                          (mlt-sample-close-p hu 1 263 -1681 0)))
            (setq ok 0))
          (when (/= (media-lisp-flush hu) 0) (setq ok 0))
          (media-lisp-close hu))
        (mlt-check "atrac9 stereo 4x-sf 12b-cfg+oracle" ok)))
    ;; Same packet opened with raw 4-byte 0xFE config
    (let ((h (media-lisp-open-config media-atrac9 (+ cfg-ea 4) 4 960 2 48000)))
      (declare (type s32 h))
      (let ((hu (the u32 h))
            (ok (if (>= h 0) 1 0)))
        (declare (type u32 hu ok))
        (when (= ok 1)
          (let* ((inr (media-lisp-input hu src-ea 960))
                 (ns (media-lisp-decode hu 960)))
            (declare (type s32 inr ns))
            (when (or (/= inr 960) (/= ns 1024) (/= (media-lisp-channels hu) 2)
                      (not (mlt-sample-close-p hu 1 135 -5023 0)))
              (setq ok 0)))
          (media-lisp-close hu))
        (mlt-check "atrac9 raw 4b-cfg+oracle" ok)))
    ;; Invalid ATRAC9 magic refused cleanly
    (mem-write 8 (+ cfg-ea 4) #x00)
    (mlt-check "atrac9 err bad config"
               (if (< (media-lisp-open-config media-atrac9 (+ cfg-ea 4) 4 960 2 48000) 0) 1 0))))

(defun mlt-test-errors-and-multistream ()
  ;; Unknown codec check and H.264 open/close check
  (mlt-check "err unknown codec" (if (= (media-lisp-open 0) host-media-unknown) 1 0))
  (let ((hh (media-lisp-open media-h264)))
    (declare (type s32 hh))
    (mlt-check "h264 open+close" (if (>= hh 0) 1 0))
    (when (>= hh 0) (media-lisp-close (the u32 hh))))
  ;; Interleaved multi-stream staging (put bytes to h1 and h2 out of order, decode both cleanly)
  (let ((h1 (media-lisp-open media-jpeg))
        (h2 (media-lisp-open media-mp3)))
    (declare (type s32 h1 h2))
    (let ((u1 (the u32 h1)) (u2 (the u32 h2)))
      (declare (type u32 u1 u2))
      (dotimes (i 273) (media-lisp-put u1 i (aref *mlt-jpg* i)))
      (dotimes (i 384) (media-lisp-put u2 i (aref *mlt-mp3* i)))
      (let ((r1 (media-lisp-decode u1 273))
            (r2 (media-lisp-decode u2 384)))
        (declare (type s32 r1 r2))
        (mlt-check "interleaved multistream jpeg+mp3"
                   (if (and (= r1 1) (= (media-lisp-width u1) 16) (= r2 1152)) 1 0)))
      ;; Corrupt JPEG refused cleanly
      (media-lisp-put u1 0 #x00)
      (media-lisp-put u1 1 #x00)
      (media-lisp-put u1 2 #x00)
      (media-lisp-put u1 3 #x00)
      (mlt-check "err corrupt jpeg" (if (< (media-lisp-decode u1 4) 0) 1 0))
      (media-lisp-close u1)
      (media-lisp-close u2))))

(define-entry main "main" ()
  (setq *mlt-fails* 0)
  (mlt-test-yuv)
  (mlt-test-jpeg)
  (mlt-test-mp3)
  (mlt-test-aac)
  (mlt-test-atrac3)
  (mlt-test-atrac3p)
  (mlt-test-atrac9)
  (mlt-test-errors-and-multistream)
  (host-write-string "fails=")
  (host-write-udec *mlt-fails*)
  (host-newline)
  nil)
