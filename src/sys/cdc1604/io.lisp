;;;; io.lisp - CDC 1604 six buffered I/O channels, console typewriter and paper tape reader/punch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements the four equipment hooks of src/isa/cdc48/io.lisp (XSPE_CDC48_IO OFF):
;;;;   - cdc48-exf-select (cpu code):
;;;;       #o0010  select Console Typewriter in 6-bit CDC BCD mode (8 chars/word, MSB first)
;;;;       #o0011  select Console Typewriter in 7-bit ASCII mode (1 char/word, bits 6..0)
;;;;       #o0020  select Paper Tape Reader (1 byte/word from input buffer)
;;;;       #o0030  select Paper Tape Punch (1 byte/word to punch buffer)
;;;;       #o0040..#o0047  set channel completion interrupt mask (low 3 bits)
;;;;   - cdc48-exf-sense (cpu code):
;;;;       #o0210  Console Typewriter ready (1)
;;;;       #o0220  Paper Tape Reader has data ready (1 if bytes remain, 0 at EOF)
;;;;       #o0201..#o0206  channel C transfer-complete flag (1 if done, clears latch)
;;;;   - cdc48-transfer (cpu kind m n):
;;;;       kind 1..6: start concurrent buffered channel C (odd = input, even = output)
;;;;                  using the buffer control word at core address M:
;;;;                  bits 38..24 = FWA (15-bit), bits 14..0 = LWA (15-bit)
;;;;       kind 8 (INT): synchronous N-word input from selected equipment into M..M+N-1
;;;;       kind 9 (OUT): synchronous N-word output from M..M+N-1 to selected equipment
;;;;   - cdc48-channel-active (cpu c):
;;;;       returns 1 while buffered channel C (1..6) is actively transferring words, else 0

(in-package :sys.cdc1604)

(defconstant +mwords+ 32768)
(defconstant +equip-none+ 0)
(defconstant +equip-tty-bcd+ 1)
(defconstant +equip-tty-ascii+ 2)
(defconstant +equip-pt-read+ 3)
(defconstant +equip-pt-punch+ 4)

(declaim (type cdc48 *cpu*)
         (type u64 *insns* *slices* *loaded* *insn-limit* *slice-limit*)
         (type u8 *c1604-stop* *slice-done* *selected-equip* *tty-host-echo* *chan-int-mask*)
         (type u32 *tty-out-len* *pt-in-pos* *pt-in-len* *pt-out-len*)
         (type (simple-array u8 (1024)) *tty-out* *pt-in-buf* *pt-out-buf*)
         (type (simple-array u8 (7)) *chan-active* *chan-done* *chan-equip*)
         (type (simple-array u16 (7)) *chan-cur* *chan-lwa*))

(defvar *cpu* (make-cdc48))
(defparameter *insns* 0)
(defparameter *slices* 0)
(defparameter *loaded* 0)
(defparameter *insn-limit* 0)
(defparameter *slice-limit* 0)
(defparameter *c1604-stop* 0)
(defparameter *slice-done* 0)
(defparameter *selected-equip* +equip-tty-bcd+)
(defparameter *tty-host-echo* 0)
(defparameter *chan-int-mask* 0)

(defparameter *tty-out* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *tty-out-len* 0)
(defparameter *pt-in-buf* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *pt-in-pos* 0)
(defparameter *pt-in-len* 0)
(defparameter *pt-out-buf* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *pt-out-len* 0)

;; Buffered channels 1..6 (index 0 unused)
(defparameter *chan-active* (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-done*   (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-equip*  (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *chan-cur*    (make-array 7 :element-type 'u16 :initial-element 0))
(defparameter *chan-lwa*    (make-array 7 :element-type 'u16 :initial-element 0))

(defun c1604-word (a)
  "read 48-bit word from core storage address A (0..32767)"
  (declare (type u32 a))
  (logand (mem-read 64 (* 8 (logand a #x7FFF)) :be) #xFFFFFFFFFFFF))

(defun c1604-set-word (a v)
  "write 48-bit word V to core storage address A (0..32767)"
  (declare (type u32 a) (type u64 v))
  (mem-write 64 (* 8 (logand a #x7FFF)) (logand v #xFFFFFFFFFFFF) :be)
  nil)

(defun c1604-bcd-to-ascii (c)
  "convert 6-bit CDC 1604 internal BCD code C (0..63) to ASCII byte"
  (declare (type u8 c))
  (let ((v (logand c 63)))
    (declare (type u8 v))
    (cond
      ((and (>= v #o00) (<= v #o11)) (+ 48 v))            ; '0'..'9'
      ((and (>= v #o21) (<= v #o31)) (+ 65 (- v #o21)))   ; 'A'..'I'
      ((and (>= v #o41) (<= v #o51)) (+ 74 (- v #o41)))   ; 'J'..'R'
      ((and (>= v #o62) (<= v #o71)) (+ 83 (- v #o62)))   ; 'S'..'Z'
      ((= v #o60) 32)                                     ; ' '
      ((= v #o73) 44)                                     ; ','
      ((= v #o33) 46)                                     ; '.'
      ((= v #o52) 33)                                     ; '!'
      ((= v #o53) 36)                                     ; '$'
      ((= v #o54) 42)                                     ; '*'
      ((= v #o20) 43)                                     ; '+'
      ((= v #o40) 45)                                     ; '-'
      ((= v #o61) 47)                                     ; '/'
      ((= v #o13) 61)                                     ; '='
      ((= v #o74) 40)                                     ; '('
      ((= v #o34) 41)                                     ; ')'
      ((= v #o14) 10)                                     ; '\n'
      (t 32))))

(defun c1604-tty-emit (ch)
  (declare (type u8 ch))
  (when (< *tty-out-len* 1024)
    (setf (aref *tty-out* *tty-out-len*) ch)
    (setq *tty-out-len* (+ *tty-out-len* 1)))
  (when (= *tty-host-echo* 1)
    (host-write-char ch))
  nil)

(defun c1604-tty-reset ()
  (setq *tty-out-len* 0 *pt-out-len* 0)
  nil)

(defun c1604-pt-load-bytes (buf len)
  "load LEN bytes from guest scratch BUF into the paper tape reader buffer"
  (declare (type u32 buf len))
  (let ((n (min len 1024)))
    (declare (type u32 n))
    (dotimes (i n)
      (setf (aref *pt-in-buf* i) (mem-read 8 (+ buf i))))
    (setq *pt-in-pos* 0 *pt-in-len* n))
  nil)

(defun c1604-io-reset ()
  (setq *selected-equip* +equip-tty-bcd+
        *chan-int-mask* 0
        *tty-out-len* 0
        *pt-out-len* 0)
  (dotimes (c 7)
    (setf (aref *chan-active* c) 0
          (aref *chan-done* c) 0
          (aref *chan-equip* c) +equip-tty-bcd+
          (aref *chan-cur* c) 0
          (aref *chan-lwa* c) 0))
  nil)

(defun c1604-emit-word (equip w)
  "output one 48-bit word W to equipment EQUIP"
  (declare (type u8 equip) (type u64 w))
  (cond
    ((= equip +equip-tty-bcd+)
     (dotimes (k 8)
       (let ((code (logand (ash w (- (* 6 (- 7 k)))) 63)))
         (declare (type u8 code))
         (c1604-tty-emit (c1604-bcd-to-ascii code)))))
    ((= equip +equip-tty-ascii+)
     (c1604-tty-emit (logand w #x7F)))
    ((= equip +equip-pt-punch+)
     (when (< *pt-out-len* 1024)
       (setf (aref *pt-out-buf* *pt-out-len*) (logand w #xFF))
       (setq *pt-out-len* (+ *pt-out-len* 1)))))
  nil)

(defun c1604-read-word (equip)
  "read one 48-bit word from input equipment EQUIP -> word, or #xFFFFFFFFFFFFFFFF on EOF"
  (declare (type u8 equip))
  (if (and (= equip +equip-pt-read+) (< *pt-in-pos* *pt-in-len*))
      (let ((b (aref *pt-in-buf* *pt-in-pos*)))
        (declare (type u8 b))
        (setq *pt-in-pos* (+ *pt-in-pos* 1))
        (the u64 b))
      #xFFFFFFFFFFFFFFFF))

(defun c1604-tick-channels ()
  "advance active buffered channels 1..6 by one word transfer per CPU step"
  (loop for c from 1 to 6 do
    (when (= (aref *chan-active* c) 1)
      (let ((cur (aref *chan-cur* c))
            (lwa (aref *chan-lwa* c))
            (eqp (aref *chan-equip* c)))
        (declare (type u16 cur lwa) (type u8 eqp))
        (if (= cur lwa)
            (setf (aref *chan-active* c) 0
                  (aref *chan-done* c) 1)
            (progn
              ;; Odd channels (1,3,5) = input, even channels (2,4,6) = output
              (if (= (logand c 1) 1)
                  (let ((w (c1604-read-word eqp)))
                    (declare (type u64 w))
                    (if (= w #xFFFFFFFFFFFFFFFF)
                        (setf (aref *chan-active* c) 0
                              (aref *chan-done* c) 1)
                        (progn
                          (c1604-set-word cur w)
                          (let ((next (logand (+ cur 1) #x7FFF)))
                            (declare (type u16 next))
                            (setf (aref *chan-cur* c) next)
                            (when (= next lwa)
                              (setf (aref *chan-active* c) 0
                                    (aref *chan-done* c) 1))))))
                  (progn
                    (c1604-emit-word eqp (c1604-word cur))
                    (let ((next (logand (+ cur 1) #x7FFF)))
                      (declare (type u16 next))
                      (setf (aref *chan-cur* c) next)
                      (when (= next lwa)
                        (setf (aref *chan-active* c) 0
                              (aref *chan-done* c) 1))))))))))
  nil)

;;; ---- ISA.CDC48 equipment hooks (XSPE_CDC48_IO OFF) ----------------------------------

(in-package :isa.cdc48)

(defun cdc48-exf-select (cpu code)
  (declare (type cdc48 cpu) (type (unsigned-byte 32) code) (ignore cpu))
  (cond
    ((= code #o0010) (setq sys.cdc1604::*selected-equip* sys.cdc1604::+equip-tty-bcd+))
    ((= code #o0011) (setq sys.cdc1604::*selected-equip* sys.cdc1604::+equip-tty-ascii+))
    ((= code #o0020) (setq sys.cdc1604::*selected-equip* sys.cdc1604::+equip-pt-read+))
    ((= code #o0030) (setq sys.cdc1604::*selected-equip* sys.cdc1604::+equip-pt-punch+))
    ((and (>= code #o0040) (<= code #o0047))
     (setq sys.cdc1604::*chan-int-mask* (logand code 7))))
  nil)

(defun cdc48-exf-sense (cpu code)
  (declare (type cdc48 cpu) (type (unsigned-byte 32) code) (ignore cpu))
  (cond
    ((= code #o0210) (the (unsigned-byte 32) 1))
    ((= code #o0220)
     (the (unsigned-byte 32) (if (< sys.cdc1604::*pt-in-pos* sys.cdc1604::*pt-in-len*) 1 0)))
    ((and (>= code #o0201) (<= code #o0206))
     (let* ((ch (- code #o0200))
            (d (aref sys.cdc1604::*chan-done* ch)))
       (declare (type (unsigned-byte 8) ch d))
       (setf (aref sys.cdc1604::*chan-done* ch) 0)
       (the (unsigned-byte 32) d)))
    (t (the (unsigned-byte 32) 0))))

(defun cdc48-transfer (cpu kind m n)
  (declare (type cdc48 cpu) (type (unsigned-byte 32) kind m n) (ignore cpu))
  (cond
    ;; Buffered channels 1..6: control word at M has FWA in bits 38..24 and LWA in bits 14..0
    ((and (>= kind 1) (<= kind 6))
     (let* ((bcw (sys.cdc1604::c1604-word m))
            (fwa (logand (ash bcw -24) #x7FFF))
            (lwa (logand bcw #x7FFF))
            (eqp (if (= (logand kind 1) 1)
                     sys.cdc1604::+equip-pt-read+
                     (if (or (= sys.cdc1604::*selected-equip* sys.cdc1604::+equip-tty-bcd+)
                             (= sys.cdc1604::*selected-equip* sys.cdc1604::+equip-tty-ascii+)
                             (= sys.cdc1604::*selected-equip* sys.cdc1604::+equip-pt-punch+))
                         sys.cdc1604::*selected-equip*
                         sys.cdc1604::+equip-tty-bcd+))))
       (declare (type (unsigned-byte 64) bcw) (type (unsigned-byte 16) fwa lwa) (type (unsigned-byte 8) eqp))
       (setf (aref sys.cdc1604::*chan-cur* kind) fwa
             (aref sys.cdc1604::*chan-lwa* kind) lwa
             (aref sys.cdc1604::*chan-equip* kind) eqp
             (aref sys.cdc1604::*chan-done* kind) 0
             (aref sys.cdc1604::*chan-active* kind) (if (= fwa lwa) 0 1))
       (when (= fwa lwa)
         (setf (aref sys.cdc1604::*chan-done* kind) 1))
       (the (unsigned-byte 32) 1)))
    ;; INT (kind 8): synchronous input of N words into M..M+N-1
    ((= kind 8)
     (let ((ok 1))
       (declare (type (unsigned-byte 32) ok))
       (dotimes (i n)
         (let ((w (sys.cdc1604::c1604-read-word sys.cdc1604::*selected-equip*)))
           (declare (type (unsigned-byte 64) w))
           (if (= w #xFFFFFFFFFFFFFFFF)
               (progn (setq ok 0) (return))
               (sys.cdc1604::c1604-set-word (logand (+ m i) #x7FFF) w))))
       (the (unsigned-byte 32) ok)))
    ;; OUT (kind 9): synchronous output of N words from M..M+N-1
    ((= kind 9)
     (dotimes (i n)
       (sys.cdc1604::c1604-emit-word sys.cdc1604::*selected-equip*
                                    (sys.cdc1604::c1604-word (logand (+ m i) #x7FFF))))
     (the (unsigned-byte 32) 1))
    (t (the (unsigned-byte 32) 0))))

(defun cdc48-channel-active (cpu c)
  (declare (type cdc48 cpu) (type (unsigned-byte 32) c) (ignore cpu))
  (if (and (>= c 1) (<= c 6))
      (the (unsigned-byte 32) (aref sys.cdc1604::*chan-active* c))
      (the (unsigned-byte 32) 0)))

(in-package :sys.cdc1604)
