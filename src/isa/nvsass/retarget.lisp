;;;; retarget.lisp - a later SM's place for each field of an SM89 encoding, read from DocumentSASS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/sm89-enc.lisp names the fields the instruction bodies read. DocumentSASS (gen/sidl-sm*.lisp) names the
;;;; fields of each instruction class of each SM. A field of an encoding is matched to SM89's by its bits, and the
;;;; same name in the same class of the target SM says where each bit goes there ([DOCUMENTSASS]). No encoding of
;;;; a later SM is written by hand, and a build of SM89 does not load this file.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun %retarget-bits (spec)
    "The absolute bit positions of a SIDL field SPEC (hi lo [hi lo ...], most significant first), bit 0 of the
value first."
    (loop for (hi . lo) in (reverse (%sidl-spec-pairs spec))
          append (loop for b from lo to hi collect b)))

  (defun %retarget-places (was-spec now-spec)
    "Each bit of the SIDL field WAS-SPEC with its bit of NOW-SPEC ((old . new) ...), and the bits NOW-SPEC adds, as
second value. A field split the same way in both grows range by range (FRND's format); else as one string of bits
(BRA's offset, split on SM120 alone)."
    (let ((was (reverse (%sidl-spec-pairs was-spec)))
          (now (reverse (%sidl-spec-pairs now-spec)))
          (places nil)
          (added nil))
      (flet ((bits (r) (loop for b from (cdr r) to (car r) collect b))
             (pair (o n)
               (loop while (and o n) do (push (cons (pop o) (pop n)) places))
               (setq added (append added n))))
        (if (= (length was) (length now))
            (mapc (lambda (o n) (pair (bits o) (bits n))) was now)
            (pair (loop for r in was append (bits r)) (loop for r in now append (bits r)))))
      (values places added)))

  (defun %retarget-class (mask match fields)
    "The SM89 SIDL class of the encoding MASK/MATCH: its fixed bits agree with the encoding (a bit the encoding
leaves free is 0 in a word), and its fields cover the most bits of FIELDS."
    (let ((best nil) (score -1))
      (dolist (e (nvsass-sidl-entries :sm89) best)
        (let ((emask (logior (sidl-mask-lo e) (ash (sidl-mask-hi e) 64)))
              (evalue (logior (sidl-val-lo e) (ash (sidl-val-hi e) 64)))
              (covered 0))
          (dolist (f fields)
            (loop for b from (second f) below (+ (second f) (third f))
                  unless (logbitp b mask) do (setq covered (logior covered (ash 1 b)))))
          (when (= (logand match emask (lognot covered)) (logand evalue (lognot covered)))
            (let ((n (loop for s in (sidl-fields e)
                           sum (loop for b in (%retarget-bits (cdr s)) count (logbitp b covered)))))
              (when (> n score)
                (setq best e score n))))))))

  (defun %retarget-target (old arch)
    "OLD's class on ARCH: the one of its name, else, where ARCH renamed it, the one of its mnemonic and 12-bit opcode
that names every field of OLD with the fewest others."
    (or (nvsass-sidl-by-class (sidl-class-name old) arch)
        (let ((best nil) (extra 0))
          (dolist (e (nvsass-sidl-by-mnemonic (sidl-mnemonic old) arch) best)
            (when (and (= (logand (sidl-val-lo e) #xFFF) (logand (sidl-val-lo old) #xFFF))
                       (every (lambda (f) (assoc (car f) (sidl-fields e) :test #'string-equal)) (sidl-fields old)))
              (let ((n (- (length (sidl-fields e)) (length (sidl-fields old)))))
                (when (or (null best) (< n extra))
                  (setq best e extra n))))))))

  (defun %retarget-segments (name pairs)
    "PAIRS ((value-bit . word-bit) ...) of field NAME as runs (NAME value-bit width word-bit)."
    (let ((runs nil))
      (dolist (p (sort (copy-list pairs) #'< :key #'car) (nreverse runs))
        (let ((r (car runs)))
          (if (and r (= (car p) (+ (second r) (third r))) (= (cdr p) (+ (fourth r) (third r)))
                   (/= (cdr p) 64))
              (incf (third r))
              (push (list name (car p) 1 (cdr p)) runs))))))

  (defun nvsass-widen (name from to table-name)
    "The form that gives field NAME's value of FROM bits in TO: a signed offset sign-extended, a uniform register's
all-ones (URZ) kept all ones, and any other value as it is. TABLE-NAME is the field's SIDL name (URA, RA-URB, URD)."
    (cond ((member (symbol-name name) '("OFFSET" "TARGET") :test #'string=)
           `(if (logbitp ,(1- from) ,name) (logior ,name ,(- (ash 1 to) (ash 1 from))) ,name))
          ((search "UR" (string-upcase (symbol-name table-name)))
           `(if (= ,name ,(1- (ash 1 from))) ,(1- (ash 1 to)) ,name))
          (t name)))

  (defun nvsass-retarget (match mask fields arch)
    "Encoding MATCH/MASK with FIELDS ((name position width) ...) of SM89 on ARCH: (values base segments widened),
BASE the fixed bits, SEGMENTS runs (name value-bit width word-bit) and WIDENED ((name from to table-name) ...) for each
field ARCH gives more bits. A bit that a field gives is not in BASE, though the class fixes it (LDG's MEMDESC): the
caller's value is the word's. NIL when ARCH has no class of that name or does not name a field's bits."
    (let ((old (%retarget-class mask match fields)))
      (unless old
        (return-from nvsass-retarget nil))
      (let ((new (%retarget-target old arch))
            (segments nil)
            (widened nil))
        (unless new
          (return-from nvsass-retarget nil))
        (dolist (f fields)
          (let* ((pairs nil) (name (first f)) (width (third f)) (top width))
            (dotimes (i width)
              (let* ((bit (+ (second f) i))
                     (s (find-if (lambda (s) (member bit (%retarget-bits (cdr s)))) (sidl-fields old))))
                (unless s
                  ;; a bit no field of the table names (LDC's offset): the same bit, where ARCH names none there
                  (when (some (lambda (n) (member bit (%retarget-bits (cdr n)))) (sidl-fields new))
                    (return-from nvsass-retarget nil))
                  (push (cons i bit) pairs))
                (when s
                  (let ((t-spec (assoc (car s) (sidl-fields new) :test #'string-equal)))
                    (if (null t-spec)
                        ;; renamed in place: ARCH has a field over the same bit under another name
                        (if (some (lambda (n) (member bit (%retarget-bits (cdr n)))) (sidl-fields new))
                            (push (cons i bit) pairs)
                            (return-from nvsass-retarget nil))
                        (multiple-value-bind (places added) (%retarget-places (cdr s) (cdr t-spec))
                          (let ((place (assoc bit places)))
                            (unless place
                              (return-from nvsass-retarget nil))
                            (push (cons i (cdr place)) pairs)
                            ;; the field's last bit: what ARCH adds above the whole of it
                            (when (and (= i (1- width)) added)
                              (dolist (b added)
                                (push (cons top b) pairs)
                                (incf top))
                              (push (list name width top (car s)) widened)))))))))
            (setq segments (append segments (%retarget-segments name pairs)))))
        (let ((placed (reduce #'logior (mapcar (lambda (s) (ash (1- (ash 1 (third s))) (fourth s))) segments)
                              :initial-value 0))
              (new-fixed (logior (sidl-mask-lo new) (ash (sidl-mask-hi new) 64))))
          ;; refuse target-only free fields (e.g. SM120 URE [55:48] on TEX/TLD4/TXD) not placed or fixed
          (dolist (nf (sidl-fields new))
            (unless (assoc (car nf) (sidl-fields old) :test #'string-equal)
              (let ((bits (%retarget-bits (cdr nf))))
                (when (and (not (some (lambda (b) (logbitp b placed)) bits))
                           (some (lambda (b) (not (logbitp b new-fixed))) bits))
                  (return-from nvsass-retarget nil)))))
          (values (logandc2 (logior (sidl-val-lo new) (ash (sidl-val-hi new) 64)) placed)
                  segments widened))))))
