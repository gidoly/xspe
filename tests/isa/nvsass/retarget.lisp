;;;; retarget.lisp - SM89's encodings at SM120's places (src/isa/nvsass/retarget.lisp), with XSPE_NVSASS_SM120.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The places that differ, each as the kernels that ran on an RTX 5080 (d3dkmt_nv_grv_sm120_hw) have them.

(in-package :isa.nvsass)

(defun word (lo hi)
  (declare (type u64 lo hi))
  (logior lo (ash hi 64)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro expect (name got want)
    `(let ((g ,got) (w ,want))
       (unless (eql g w)
         (error "retarget: ~A is #x~X, not #x~X" ,name g w)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (expect "SM120's SIDL table" (nvsass-sidl-arch) :sm120)
  (expect "SM120's instruction set" (nvsass-sem-isa) 'sm89)
  ;; BRA's offset has 56 bits, split: 16..23 and 34..81; -4 is all ones but the two low bits
  (let ((w (word (sm89-enc-lo/bra 0 0 0 #xFFFFFFFFFFFC 0 0 0) (sm89-enc-hi/bra 0 0 0 #xFFFFFFFFFFFC 0 0 0))))
    (expect "bra's low byte" (ldb (byte 8 16) w) #xFC)
    (expect "bra's upper 48 bits" (ldb (byte 48 34) w) #xFFFFFFFFFFFF))
  ;; URZ, all ones of a wider field: 63 on SM89 is 255, at 32..39; another uniform register keeps its number
  (let ((z (word (sm89-enc-lo/ldg 0 0 0 0 0 0 0 0 0 0 63 2 3 0 7) (sm89-enc-hi/ldg 0 0 0 0 0 0 0 0 0 0 63 2 3 0 7)))
        (u (word (sm89-enc-lo/ldg 0 0 0 0 0 0 0 0 0 0 40 2 3 0 7) (sm89-enc-hi/ldg 0 0 0 0 0 0 0 0 0 0 40 2 3 0 7))))
    (expect "ldg's URZ" (ldb (byte 8 32) z) 255)
    (expect "ldg's UR40" (ldb (byte 8 32) u) 40))
  ;; LDC's offset is in no field of the generated table: its bits stay (38..53)
  (let ((w (word (sm89-enc-lo/ldc 0 4 0 #x44 255 7 0 7) (sm89-enc-hi/ldc 0 4 0 #x44 255 7 0 7))))
    (expect "ldc's offset" (ldb (byte 16 38) w) #x44)
    (expect "ldc's base" (ldb (byte 8 24) w) 255))
  ;; FRND's format is split (75..76, 84..85) and SM120 widens each part: SM89's two parts stay where they are
  (let ((w (word (sm89-enc-lo/frnd-rr 3 0 0 3 0 0 0 0 0 0 7) (sm89-enc-hi/frnd-rr 3 0 0 3 0 0 0 0 0 0 7))))
    (expect "frnd's upper format" (ldb (byte 2 84) w) 3)
    (expect "frnd's lower format" (ldb (byte 2 75) w) 3))
  ;; REDUX's uniform destination, whose field is not named U..., keeps URZ too
  (let ((w (sm89-enc-lo/redux 0 0 5 63 0 7)))
    (expect "redux's URZ" (ldb (byte 8 16) w) 255))
  ;; SM120's MOV has no constant-bank operand
  (expect "mov-cr" (fboundp (intern "SM89-ENC-LO/MOV-CR" :isa.nvsass)) nil)
  ;; SM120 adds unmapped free fields (e.g. URE [55:48] on TEX/TLD4/TXD): retarget refuses instead of emitting 0
  (dolist (sym '("SM89-ENC-LO/TEX-U" "SM89-ENC-LO/TLD4-U" "SM89-ENC-LO/TXD-U"))
    (expect sym (fboundp (intern sym :isa.nvsass)) nil))
  (let ((e (assoc 'tex-u (sm89-encodings))))
    (multiple-value-bind (mask match fields) (core::parse-encoding (second e) 128)
      (expect "nvsass-retarget tex-u" (nvsass-retarget match mask fields :sm120) nil)))
  ;; every encoder: each bit of each argument changes the word, so none lands on a bit its class fixes (LDG's MEMDESC)
  (let ((encoders 0))
    (dolist (e (sm89-encodings))
      (let ((lo (intern (concatenate 'string "SM89-ENC-LO/" (symbol-name (first e))) :isa.nvsass))
            (hi (intern (concatenate 'string "SM89-ENC-HI/" (symbol-name (first e))) :isa.nvsass)))
        (when (fboundp lo)
          (incf encoders)
          (multiple-value-bind (mask match fields) (core::parse-encoding (second e) 128)
            (declare (ignore mask match))
            (flet ((of (field value)
                     (let ((args (mapcar (lambda (f) (if (eq f field) value 0)) fields)))
                       (word (apply lo args) (apply hi args)))))
              (let ((zero (of nil 0)))
                (dolist (f fields)
                  (dotimes (i (third f))
                    (when (= (of f (ash 1 i)) zero)
                      (error "retarget: bit ~D of ~A's ~A does not reach the word" i (first e) (first f)))))))))))
    (expect "encoders" encoders 218)))
