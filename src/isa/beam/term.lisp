;;;; term.lisp - Erlang BEAM heap term constructors and accessors (lists and tuples).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defbeam put_list
  (:trap ((> (+ (beam-htop cpu) 16) (beam-hlim cpu)) :refused))
  (let ((p (beam-htop cpu)))
    (declare (type (unsigned-byte 32) p))
    (set-mem 64 p (xreg rs1))
    (set-mem 64 (+ p 8) (xreg rs2))
    (setf (beam-htop cpu) (wrap 32 (+ p 16)))
    (set-xreg rd (tag-list p))))

(defbeam get_list
  (:trap ((not (list-p (xreg rs2))) :badarg))
  (let ((p (wrap 32 (untag-list (xreg rs2)))))
    (declare (type (unsigned-byte 32) p))
    (set-xreg rd (mem 64 p))
    (set-xreg rs1 (mem 64 (+ p 8)))))

(defbeam get_hd
  (:trap ((not (list-p (xreg rs1))) :badarg))
  (let ((p (wrap 32 (untag-list (xreg rs1)))))
    (declare (type (unsigned-byte 32) p))
    (set-xreg rd (mem 64 p))))

(defbeam get_tl
  (:trap ((not (list-p (xreg rs1))) :badarg))
  (let ((p (wrap 32 (untag-list (xreg rs1)))))
    (declare (type (unsigned-byte 32) p))
    (set-xreg rd (mem 64 (+ p 8)))))

(defbeam put_tuple2
  (:trap ((> (+ (beam-htop cpu) (* (+ rs2 1) 8)) (beam-hlim cpu)) :refused))
  (let ((p (beam-htop cpu))
        (bytes (* (+ rs2 1) 8)))
    (declare (type (unsigned-byte 32) p bytes))
    (set-mem 64 p (ash rs2 6))
    (dotimes (i rs2)
      (set-mem 64 (+ p 8 (* i 8)) (xreg (logand (+ rs1 i) 255))))
    (setf (beam-htop cpu) (wrap 32 (+ p bytes)))
    (set-xreg rd (tag-boxed p))))

(defbeam get_tuple_element
  (:trap ((not (boxed-p (xreg rs1))) :badarg)
         ((/= (logand (mem 64 (wrap 32 (untag-boxed (xreg rs1)))) #x3F) +hdr-tuple+) :badarg)
         ((>= rs2 (ash (mem 64 (wrap 32 (untag-boxed (xreg rs1)))) -6)) :oob))
  (let ((p (wrap 32 (untag-boxed (xreg rs1)))))
    (declare (type (unsigned-byte 32) p))
    (set-xreg rd (mem 64 (+ p 8 (* rs2 8))))))

(defbeam set_tuple_element
  (:trap ((not (boxed-p (xreg rs1))) :badarg)
         ((/= (logand (mem 64 (wrap 32 (untag-boxed (xreg rs1)))) #x3F) +hdr-tuple+) :badarg)
         ((>= rs2 (ash (mem 64 (wrap 32 (untag-boxed (xreg rs1)))) -6)) :oob))
  (let ((p (wrap 32 (untag-boxed (xreg rs1)))))
    (declare (type (unsigned-byte 32) p))
    (set-mem 64 (+ p 8 (* rs2 8)) (xreg rd))))
