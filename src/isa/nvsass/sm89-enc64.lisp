;;;; sm89-enc64.lisp - Static-subset u64-pair runtime encoders for SM89 instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generates (sm89-enc-lo/<NAME> fields...) -> u64 (bits 0..63) and
;;;; (sm89-enc-hi/<NAME> fields...) -> u64 (bits 64..127) plus SM89-SET-CTRL-HI
;;;; for ctil --emit static runtime compatibility (no 128-bit integers).

(in-package :isa.nvsass)

(defun sm89-set-ctrl-hi (hi stall yield wr-bar rd-bar wait-mask reuse)
  "Return high 64 bits of SM89 word with scheduling control bits 105..125 (hi 41..61) set."
  (declare (type u64 hi) (type u32 stall yield wr-bar rd-bar wait-mask reuse))
  (the u64
       (logior (logand hi #xC00001FFFFFFFFFF)
               (ash (the u64 (logand stall #xF)) 41)
               (ash (the u64 (logand yield 1)) 45)
               (ash (the u64 (logand wr-bar 7)) 46)
               (ash (the u64 (logand rd-bar 7)) 49)
               (ash (the u64 (logand wait-mask #x3F)) 52)
               (ash (the u64 (logand reuse #xF)) 58))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %sm89-enc64-name (prefix name)
    (intern (concatenate 'string prefix (symbol-name name)) :isa.nvsass)))

(defmacro define-sm89-encoders-64 ()
  `(progn
     ,@(loop for e in (sm89-encodings)
             for name = (first e)
             for encoding = (second e)
             for form = (fourth e)
             for fn-lo = (%sm89-enc64-name "SM89-ENC-LO/" name)
             for fn-hi = (%sm89-enc64-name "SM89-ENC-HI/" name)
             append
             (multiple-value-bind (mask match fields excludes) (core::parse-encoding encoding 128)
               (declare (ignore mask excludes))
               (let* ((bit91 (or (assoc 'ub fields) (assoc 'uc fields)
                                 (and (eql form 1)
                                      (char= (char (symbol-name name) 0) #\U)
                                      (not (member name '(umov-ir umov-ur))))))
                      (base-lo (logand match #xFFFFFFFFFFFFFFFF))
                      (base-hi (logior (logand (ash match -64) #xFFFFFFFFFFFFFFFF)
                                       (if bit91 (ash 1 27) 0)))
                      (params (mapcar #'first fields))
                      (decls `((declare ,@(mapcar (lambda (f)
                                                    `(type ,(if (> (third f) 32) 'u64 'u32) ,(first f)))
                                                  fields)
                                        (ignorable ,@params))))
                      (lo-terms nil)
                      (hi-terms nil))
                 (dolist (f fields)
                   (let ((fname (first f)) (pos (second f)) (w (third f)))
                     (when (< pos 64)
                       (let* ((wlo (min w (- 64 pos)))
                              (mlo (1- (ash 1 wlo))))
                         (push `(ash (the u64 (logand (the u64 ,fname) ,mlo)) ,pos) lo-terms))
                       (when (> (+ pos w) 64)
                         (let* ((whi (- (+ pos w) 64))
                                (mhi (1- (ash 1 whi)))
                                (sh (- pos 64)))
                           (push `(logand (ash (the u64 ,fname) ,sh) ,mhi) hi-terms))))
                     (when (>= pos 64)
                       (let ((mhi (1- (ash 1 w)))
                             (sh (- pos 64)))
                         (push `(ash (the u64 (logand (the u64 ,fname) ,mhi)) ,sh) hi-terms)))))
                 `((defun ,fn-lo ,params ,@decls (the u64 (logior ,base-lo ,@(nreverse lo-terms))))
                   (defun ,fn-hi ,params ,@decls (the u64 (logior ,base-hi ,@(nreverse hi-terms))))
                   (export '(,fn-lo ,fn-hi) :isa.nvsass)))))))

(define-sm89-encoders-64)
