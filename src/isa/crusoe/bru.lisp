;;;; bru.lisp - branch unit (BRU) core:definsn semantics for Transmeta Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defcrusoe bru-jmp  :bru 4 :direct   t "BRU type 4: direct/indirect jump or call (cond bit 0 sets sr58)")
(defcrusoe bru-br5  :bru 5 :direct   t "BRU type 5: conditional branch on latched condition")
(defcrusoe bru-br7  :bru 7 :direct   t "BRU type 7: conditional branch (reuses type 5 condition encoding)")
(defcrusoe bru-ret  :bru 0 :direct   t "BRU type 0: return through sr58 (or indirect jump/call)")
(defcrusoe bru-ret1 :bru 1 :direct   t "BRU type 1: conditional return through sr58")
(defcrusoe bru-ret3 :bru 3 :direct   t "BRU type 3: conditional return through sr58")

;;; ---- Declarative core:definsn BRU Table (34-bit: slot [33:32] = 11, btype [31:29]) --------------

(definsn crusoe bru-jmp "11 100 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 4: direct/indirect jump or call")
  (let* ((ra (logand (ash payload -1) #x3F))
         (target (ash payload 3))
         (dest (if (/= ind 0) (crusoe-snap-get cpu ra) target)))
    (declare (type (unsigned-byte 8) ra) (type (unsigned-byte 32) target dest))
    (when (/= (logand ccode 1) 0)
      (crusoe-sr-write cpu 0 58 (wrap 32 (+ (crusoe-atom-pc cpu) (crusoe-atom-bsize cpu)))))
    (setf (crusoe-atom-taken cpu) 1
          (crusoe-atom-target cpu) dest))
  nil)

(definsn crusoe bru-br5 "11 101 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 5: conditional branch")
  (when (crusoe-cond-p cpu ccode)
    (let* ((ra (logand (ash payload -1) #x3F))
           (target (ash payload 3))
           (dest (if (/= ind 0) (crusoe-snap-get cpu ra) target)))
      (declare (type (unsigned-byte 8) ra) (type (unsigned-byte 32) target dest))
      (setf (crusoe-atom-taken cpu) 1
            (crusoe-atom-target cpu) dest)))
  nil)

(definsn crusoe bru-br7 "11 111 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 7: conditional branch")
  (when (crusoe-cond-p cpu ccode)
    (let* ((ra (logand (ash payload -1) #x3F))
           (target (ash payload 3))
           (dest (if (/= ind 0) (crusoe-snap-get cpu ra) target)))
      (declare (type (unsigned-byte 8) ra) (type (unsigned-byte 32) target dest))
      (setf (crusoe-atom-taken cpu) 1
            (crusoe-atom-target cpu) dest)))
  nil)

(definsn crusoe bru-ret "11 000 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 0: return through sr58 (or indirect jump/call)")
  (when (/= (logand ccode 1) 0)
    (crusoe-sr-write cpu 0 58 (wrap 32 (+ (crusoe-atom-pc cpu) (crusoe-atom-bsize cpu)))))
  (let* ((ra (logand (ash payload -1) #x3F))
         (dest (if (/= ind 0)
                   (crusoe-snap-get cpu ra)
                   (crusoe-sr-read cpu 0 58))))
    (declare (type (unsigned-byte 8) ra) (type (unsigned-byte 32) dest))
    (setf (crusoe-atom-taken cpu) 1
          (crusoe-atom-target cpu) dest))
  nil)

(definsn crusoe bru-ret-c1 "11 001 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 1: conditional return through sr58")
  (when (crusoe-cond-p cpu ccode)
    (setf (crusoe-atom-taken cpu) 1
          (crusoe-atom-target cpu) (crusoe-sr-read cpu 0 58)))
  nil)

(definsn crusoe bru-ret-c3 "11 011 ccode:4 - ind:1 payload:23"
  (:doc "BRU type 3: conditional return through sr58")
  (when (crusoe-cond-p cpu ccode)
    (setf (crusoe-atom-taken cpu) 1
          (crusoe-atom-target cpu) (crusoe-sr-read cpu 0 58)))
  nil)
