;;;; maple.lisp - Dreamcast Maple Bus DMA, Sega Controller HID mapping and device replies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

;;; ---------------------------------------------------------------------------
;;; 1. Controller HID mapping
;;; ---------------------------------------------------------------------------

(defhid-pad dc-pad
  (c     :button :place (25 25)   :bit 0  :low t)
  (b     :button :place (40 0)    :bit 1  :low t)
  (a     :button :place (30 10)   :bit 2  :low t)
  (start :button :place (0 10)    :bit 3  :low t :role :start)
  (up    :button :place (-30 -10) :bit 4  :low t)
  (down  :button :place (-30 10)  :bit 5  :low t)
  (left  :button :place (-40 0)   :bit 6  :low t)
  (right :button :place (-20 0)   :bit 7  :low t)
  (z     :button :place (15 25)   :bit 8  :low t)
  (y     :button :place (30 -10)  :bit 9  :low t)
  (x     :button :place (20 0)    :bit 10 :low t)
  (d     :button :place (0 -10)   :bit 11 :low t :role :select)
  (lt    :axis   :axis :z :place (-30 -30) :form :u8)
  (rt    :axis   :axis :z :place (30 -30)  :form :u8)
  (lx    :axis   :axis :x :place (-15 -15) :form :u8)
  (ly    :axis   :axis :y :place (-15 -15) :form :u8))

;;; ---------------------------------------------------------------------------
;;; 2. State
;;; ---------------------------------------------------------------------------

(declaim (type u64 *maple-in*))
(defparameter *maple-in* 0)

(defun maple-reset ()
  (setq *maple-in* 0
        *maple-dma-count* 0)
  nil)

;;; ---------------------------------------------------------------------------
;;; 3. Pad word helpers
;;; ---------------------------------------------------------------------------

(defun maple-pad-word0 ()
  "Pack the first condition word: [kcode15..0 | rt23..16 | lt31..24]."
  (let* ((btns (logior (hid-pad-buttons dc-pad *maple-in* 0) #xF000))
         (rt   (hid-pad-axis dc-pad rt 0 *maple-in*))
         (lt   (hid-pad-axis dc-pad lt 0 *maple-in*)))
    (declare (type u32 btns rt lt))
    (logior btns
            (ash rt 16)
            (ash lt 24))))

(defun maple-pad-word1 ()
  "Pack the second condition word: [lx7..0 | ly15..8 | 0x80 at bits 31..16]."
  (let* ((lx (hid-pad-axis dc-pad lx 0 *maple-in*))
         (ly (hid-pad-axis dc-pad ly 0 *maple-in*)))
    (declare (type u32 lx ly))
    (logior lx
            (ash ly 8)
            #x80800000)))

;;; ---------------------------------------------------------------------------
;;; 4. Low-level write helper
;;; ---------------------------------------------------------------------------

(defun maple-write-u32 (addr v)
  "Write a 32-bit LE word into RAM at ADDR."
  (declare (type u32 addr v))
  (let ((a (logand addr #x00FFFFFC)))
    (declare (type u32 a))
    (mem-write 32 (+ +ram+ a) v :le))
  nil)

;;; ---------------------------------------------------------------------------
;;; 5. Maple DMA handler
;;; ---------------------------------------------------------------------------

(defun maple-dma-start ()
  "Process up to 16 Maple descriptors when *sb-mden* is asserted."
  (when (= *sb-mden* 1)
    (setq *maple-in* (host-hid-sample 0))
    (setq *maple-dma-count* (+ *maple-dma-count* 1))

    (let ((addr (logand *sb-mdstar* #x00FFFFE0))
          (done 0))
      (declare (type u32 addr) (type u8 done))
      (dotimes (desc 16)
        (when (= done 0)
          (let* ((h1       (mem-read 32 (+ +ram+ (logand addr #x00FFFFFF)) :le))
                 (recv     (mem-read 32 (+ +ram+ (logand (+ addr 4) #x00FFFFFF)) :le))
                 (len-words (+ (logand h1 #xFF) 1))
                 (port     (ldb (byte 2 16) h1))
                 (last     (ldb (byte 1 31) h1))
                 (mhdr     (mem-read 32 (+ +ram+ (logand (+ addr 8) #x00FFFFFF)) :le))
                 (cmd      (logand mhdr #xFF))
                 (dst      (ldb (byte 8 8) mhdr))
                 (src      (ldb (byte 8 16) mhdr)))
            (declare (type u32 h1 recv len-words port last mhdr cmd dst src))

            ;; Port 0 with a device attached?
            (if (and (= port 0) (/= (logand dst #x20) 0))
                ;; Connected – dispatch on command
                (cond
                  ((= cmd #x01)
                   ;; MDC_DeviceRequest → standard controller reply
                   (maple-write-u32 recv
                     (logior #x05 (ash src 8) (ash dst 16) (ash 28 24)))
                   (maple-write-u32 (+ recv 4)  #x01000000)
                   (maple-write-u32 (+ recv 8)  #xFE060F00)
                   (maple-write-u32 (+ recv 12) 0)
                   (maple-write-u32 (+ recv 16) 0)
                   ;; Zero remaining 24 words then stamp area code
                   (dotimes (i 24)
                     (maple-write-u32 (+ recv 20 (* 4 i)) 0))
                   (maple-write-u32 (+ recv 20) #x000000FF))

                  ((or (= cmd #x03) (= cmd #x04))
                   ;; DeviceReset / DeviceKill → ACK header only
                   (maple-write-u32 recv
                     (logior #x07 (ash src 8) (ash dst 16))))

                  ((= cmd #x09)
                   ;; MDCF_GetCondition → pad state
                   (maple-write-u32 recv
                     (logior #x08 (ash src 8) (ash dst 16) (ash 3 24)))
                   (maple-write-u32 (+ recv 4)  #x01000000)
                   (maple-write-u32 (+ recv 8)  (maple-pad-word0))
                   (maple-write-u32 (+ recv 12) (maple-pad-word1)))

                  (t
                   ;; Unknown command → MDRE_UnknownCmd
                   (maple-write-u32 recv #xFFFFFFFC)))

              ;; Unconnected port – no response
              (maple-write-u32 recv #xFFFFFFFF))

            ;; Advance to next descriptor
            (setq addr (+ addr 8 (* len-words 4)))

            ;; Stop after the LAST descriptor
            (when (= last 1)
              (setq done 1))))

      ;; Signal completion
      (setq *sb-mdst* 0)
      (holly-raise-nrm +ist-maple-dma+)))
  nil))
