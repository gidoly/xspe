;;;; src/isa/ceva/cevax/defcevax.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cevax-encodings* nil
    "((name encoding cells syntax) ...) recorded in definition order."))

(defmacro defcevaxenc (name encoding &key (cells 1) syntax)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *cevax-encodings*
           (cons (list ',name ,encoding ,cells ,syntax)
                 (remove ',name *cevax-encodings* :key #'first)))
     ',name))

(defmacro defcevax (name encoding &rest options-and-body)
  "Define CEVA-X instruction semantics for NAME with 16-bit primary ENCODING."
  (let ((opts nil)
        (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    `(definsn ceva ,name ,encoding ,@(nreverse opts)
       (block cevax-sem ,@body 0))))

(defun cevax-fetch-cell (cpu byte-addr)
  "Read 16-bit cell at logical BYTE-ADDR using 16-byte line reversal when enabled."
  (declare (type cevax cpu) (type (unsigned-byte 32) byte-addr))
  (let ((phys (if (= (cevax-line-rev cpu) 1)
                  (cevax-lmap (logand byte-addr #x3FFFF))
                  (logand byte-addr #x3FFFF))))
    (with-isa (ceva)
      (mem 16 phys))))

(defun cevax-next-word (cpu)
  "Read next 16-bit execution-order cell at NPC and advance NPC by 2."
  (declare (type cevax cpu))
  (let* ((addr (cevax-npc cpu))
         (w (cevax-fetch-cell cpu addr)))
    (setf (cevax-npc cpu) (logand (+ addr 2) #x3FFFF))
    w))
