;;;; detilebody.lisp - the detile shader's body, the same for every SX sink: the lane's form in SX's terms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Vulkan and the raw i915 host build the same grv nodes through sxgrv.lisp. Binding 1 holds
;;;; the source and destination words. Parameter zero is the block's byte offset.
;;;;
;;;;   (detile-body-defun body lane es)   the form (defun BODY () ...) of LANE with the layout words ES

(in-package :present)

;;; ---- a lane's body in SX's terms ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun detile-strip (body)
    "BODY without its declarations"
    (remove-if (lambda (x) (and (consp x) (eq (car x) 'declare))) body))

  (defun detile-form (f)
    "lane form F as an SX form (see the header)"
    (cond
      ((integerp f) f)
      ((and (symbolp f) (> (length (symbol-name f)) 2) (char= (char (symbol-name f) 0) #\+)
            (char= (char (symbol-name f) (- (length (symbol-name f)) 1)) #\+))
       `(sx-const ,f))
      ((atom f) f)
      ((assoc (car f) *shade-lanes*)
       (destructuring-bind (params body) (cdr (assoc (car f) *shade-lanes*))
         (detile-form (sublis (mapcar #'cons params (cdr f)) body))))
      ((eq (car f) 'wrap)
       (if (>= (second f) 32)
           (detile-form (third f))
           `(logand ,(detile-form (third f)) ,(- (ash 1 (second f)) 1))))
      ((member (car f) '(let let*))
       (let ((body (detile-strip (cddr f))))
         `(let ,(mapcar (lambda (b) (list (first b) (detile-form (second b)))) (second f))
            ,(detile-form (car (last body))))))
      ((eq (car f) 'progn) (detile-form (car (last (detile-strip (cdr f))))))
      ((and (eq (car f) 'ash) (not (integerp (third f))))
       (let ((k (third f)))
         (if (and (consp k) (eq (car k) '-) (null (cddr k)))
             `(shr ,(detile-form (second f)) ,(detile-form (second k)))
             `(shl ,(detile-form (second f)) ,(detile-form k)))))
      ((member (car f) '(truncate rem))
       `(,(if (eq (car f) 'truncate) 'detile-div 'detile-rem) (sx ,(detile-form (second f)))
         (sx ,(detile-form (third f)))))
      (t (cons (car f) (mapcar #'detile-form (cdr f)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun detile-body-defun (body lane es &optional retile &key padded)
    "(defun BODY () ...): the shader's function over the block's words (detile.lisp's header), from LANE.
     When RETILE is non-nil, also emit the mode=2 word-aligned linear->tiled retile path.
     When PADDED or RETILE is non-nil, honour optional padded row pitch in header word 14 (0 = tight row-bytes)."
    (if (or padded retile)
        `(defun ,body ()
          "the shader's function: word w of the output from the source bytes LANE puts there"
          (let* ((w (sx (+ (sx-gid 0) (* (sx-gid 1) (param 6)))))
                 (merge (sx-when-begin (sx (< w (param 0)))))
                 (op (sx (param 14)))
                 (pitch (sx (if (> op 0) op (param 3))))
                 ,@(loop for e in es for k from 8 collect `(,e (sx (param ,k)))))
            (declare (type u32 w merge op pitch ,@es))
            ;; the word path: one offset, one load
            (let ((m2 (sx-when-begin (sx (= (param 7) 1)))))
              (declare (type u32 m2))
              (let* ((i (sx (ash w 2))) (row (detile-div i pitch)) (x (detile-rem i pitch)))
                (declare (type u32 i row x))
                (let ((mx (sx-when-begin (sx (< x (param 3))))))
                  (declare (type u32 mx))
                  (let* ((y (detile-rem row (sx (param 4)))) (z (detile-div row (sx (param 4))))
                         (off (sx ,(detile-form `(,lane x y z ,@es)))))
                    (declare (type u32 y z off))
                    (detile-store (sx (+ (param 2) w)) (sx (param (min (+ (param 1) (lsr off 2)) (param 5))))))
                  (sx-when-end mx)))
              (sx-when-end m2))
            ;; the byte path: four offsets, four loads
            (let ((m2 (sx-when-begin (sx (= (param 7) 0)))))
              (declare (type u32 m2))
              (let* ((i0 (sx (ash w 2))) (row0 (detile-div i0 pitch)) (x0 (detile-rem i0 pitch)))
                (declare (type u32 i0 row0 x0))
                (let ((mx (sx-when-begin (sx (< x0 (param 3))))))
                  (declare (type u32 mx))
                  (let ((v (sx 0)))
                    (declare (type u32 v))
                    (dotimes (b 4)
                      (let* ((i (sx (+ i0 (sx-const b)))) (row (detile-div i pitch))
                             (x (detile-rem i pitch)) (y (detile-rem row (sx (param 4)))) (z (detile-div row (sx (param 4))))
                             (off (sx ,(detile-form `(,lane x y z ,@es))))
                             (raw (sx (logand (lsr (param (min (+ (param 1) (lsr off 2)) (param 5))) (shl (logand off 3) 3))
                                              255)))
                             (byte (sx (if (< x (param 3)) raw 0))))
                        (declare (type u32 i row x y z off raw byte))
                        (setq v (sx (logior v (shl byte (sx-const (* 8 b))))))))
                    (detile-store (sx (+ (param 2) w)) v))
                  (sx-when-end mx)))
              (sx-when-end m2))
            ;; the retile word path (mode 2): linear source word -> tiled destination word.
            ;; Callers must enforce word-aligned (>= 4B) transfers so lanes never race on sub-word RMW.
            ,@(when retile
                `((let ((m2 (sx-when-begin (sx (= (param 7) 2)))))
                    (declare (type u32 m2))
                    (let* ((i (sx (ash w 2))) (row (detile-div i pitch)) (x (detile-rem i pitch)))
                      (declare (type u32 i row x))
                      (let ((mx (sx-when-begin (sx (< x (param 3))))))
                        (declare (type u32 mx))
                        (let* ((y (detile-rem row (sx (param 4)))) (z (detile-div row (sx (param 4))))
                               (off (sx ,(detile-form `(,lane x y z ,@es))))
                               (off-w (sx (lsr off 2))))
                          (declare (type u32 y z off off-w))
                          (let ((mb (sx-when-begin (sx (< off-w (param 5))))))
                            (declare (type u32 mb))
                            (detile-store (sx (+ (param 2) off-w))
                                          (sx (param (+ (param 1) w))))
                            (sx-when-end mb)))
                        (sx-when-end mx)))
                    (sx-when-end m2))))
            (sx-when-end merge))
          nil)
        `(defun ,body ()
          "the shader's function: word w of the output from the source bytes LANE puts there"
          (let* ((w (sx (+ (sx-gid 0) (* (sx-gid 1) (param 6)))))
                 (merge (sx-when-begin (sx (< w (param 0)))))
                 ,@(loop for e in es for k from 8 collect `(,e (sx (param ,k)))))
            (declare (type u32 w merge ,@es))
            ;; the word path: one offset, one load
            (let ((m2 (sx-when-begin (sx (= (param 7) 1)))))
              (declare (type u32 m2))
              (let* ((i (sx (ash w 2))) (row (detile-div i (sx (param 3)))) (x (detile-rem i (sx (param 3))))
                     (y (detile-rem row (sx (param 4)))) (z (detile-div row (sx (param 4))))
                     (off (sx ,(detile-form `(,lane x y z ,@es)))))
                (declare (type u32 i row x y z off))
                (detile-store (sx (+ (param 2) w)) (sx (param (min (+ (param 1) (lsr off 2)) (param 5))))))
              (sx-when-end m2))
            ;; the byte path: four offsets, four loads
            (let ((m2 (sx-when-begin (sx (= (param 7) 0)))) (v (sx 0)))
              (declare (type u32 m2 v))
              (dotimes (b 4)
                (let* ((i (sx (+ (ash w 2) (sx-const b)))) (row (detile-div i (sx (param 3))))
                       (x (detile-rem i (sx (param 3)))) (y (detile-rem row (sx (param 4)))) (z (detile-div row (sx (param 4))))
                       (off (sx ,(detile-form `(,lane x y z ,@es))))
                       (byte (sx (logand (lsr (param (min (+ (param 1) (lsr off 2)) (param 5))) (shl (logand off 3) 3))
                                         255))))
                  (declare (type u32 i row x y z off byte))
                  (setq v (sx (logior v (shl byte (sx-const (* 8 b))))))))
              (detile-store (sx (+ (param 2) w)) v)
              (sx-when-end m2))
            (sx-when-end merge))
          nil))))

(defun detile-div (a b)
  "A / B (grv nodes of values that are not negative)"
  (declare (type u32 a b))
  (sxg-node "sdiv" a b))

(defun detile-rem (a b)
  "A rem B (grv nodes of values that are not negative)"
  (declare (type u32 a b))
  (sxg-node "srem" a b))

(defun detile-store (index value)
  "word INDEX (a grv node) of the block := VALUE"
  (declare (type u32 index value))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0) (sxg-node "shl" index (sxg-const 2))) value))

(defmacro define-detile-body (name lane n &optional retile &key padded)
  (let ((body (intern (format nil "~A-BODY" (symbol-name name)) (symbol-package name)))
        (es (loop for k below n collect (intern (format nil "E~D" k) :present))))
    (detile-body-defun body lane es retile :padded padded)))
