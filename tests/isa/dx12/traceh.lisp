;;;; traceh.lisp - generate dx12trace.h from host-dx12-* declarations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(defun dx12-c-type (ty)
  (cond
    ((equal ty '(unsigned-byte 64)) "uint64_t")
    ((equal ty '(unsigned-byte 32)) "uint32_t")
    ((equal ty '(signed-byte 32)) "int32_t")
    ((equal ty '(unsigned-byte 8)) "uint8_t")
    ((eq ty 'single-float) "float")
    ((null ty) "void")
    ((and (consp ty) (eq (car ty) 'simple-array)) "uint8_t *")
    (t (error "unsupported host C type ~S" ty))))

(defun dx12-c-name (sym)
  (substitute #\_ #\- (string-downcase (symbol-name sym))))

(format t "#ifndef CTIL_DX12TRACE_H~%#define CTIL_DX12TRACE_H~%~%")
(format t "#include <stdint.h>~%#include \"ctilrt.h\"~%~%")
(dolist (e (reverse *ctil-hosts*))
  (let ((sym (first e))
        (params (second e))
        (ret (third e)))
    (when (let ((n (symbol-name sym)))
            (and (>= (length n) 10) (string= n "HOST-DX12-" :end1 10)))
      (format t "~A CTIL_N(~A)(~{~A ~A~^, ~});~%"
              (dx12-c-type ret)
              (dx12-c-name sym)
              (if params
                  (loop for (pn pt) in params
                        append (list (dx12-c-type pt) (dx12-c-name pn)))
                  (list "void" ""))))))
(format t "~%#endif~%")
