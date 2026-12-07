;;;; layout.lisp - host 64-bit C ABI sizes, alignments and member offsets of Direct3D 12 types.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Computes C struct and union layouts for every D3D12/DXGI type in
;;;; gen/structs.lisp under the 64-bit DirectX-Headers ABI (Windows x64 LLP64
;;;; and Linux/macOS LP64 via wsl/winadapter.h, where LONG/DWORD/BOOL/HRESULT
;;;; and all enums are 32-bit, and SIZE_T, pointers, and COM interface handles
;;;; are 64-bit).
;;;;
;;;; Anonymous nested unions and structs (emitted with member name "") have
;;;; their members hoisted into the enclosing struct's layout list at their
;;;; true offsets so (dx12-offsetof "D3D12_CLEAR_VALUE" "Color") and
;;;; (dx12-offsetof "D3D12_RESOURCE_BARRIER" "Transition") match offsetof().
;;;;
;;;; tests/isa/dx12/layout.lisp verifies every non-anonymous struct against cc
;;;; and the real directx/d3d12.h.

(in-package :isa.dx12)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dx12-c-scalars*
    '(("char" 1) ("int8_t" 1) ("uint8_t" 1) ("int16_t" 2) ("uint16_t" 2)
      ("int" 4) ("int32_t" 4) ("uint32_t" 4) ("float" 4)
      ("int64_t" 8) ("uint64_t" 8) ("double" 8) ("size_t" 8) ("void*" 8))
    "C scalar types and their size (= alignment) on 64-bit targets")

  (defun dx12-dim (d)
    (if (integerp d) d (dx12-find-value d)))

  (defun dx12-round-up (x a) (* a (ceiling x a)))

  (defun dx12-type-layout (name)
    "-> size, alignment of the C type NAME (not a pointer)"
    (let ((c (assoc name *dx12-c-scalars* :test #'string=)))
      (if c
          (values (second c) (second c))
          (let ((ty (dx12-find-type name)))
            (ecase (dx12t-kind ty)
              (:handle (values 8 8))
              ((:enum :bitmask) (let ((n (floor (dx12t-base ty) 8))) (values n n)))
              (:basetype (dx12-type-layout (dx12t-base ty)))
              ((:struct :union) (let ((l (dx12-layout ty))) (values (first l) (second l)))))))))

  (defun dx12-member-layout (m)
    "-> size, alignment of member M (its array dimensions included)"
    (multiple-value-bind (size align)
        (if (> (dx12m-ptr m) 0) (values 8 8) (dx12-type-layout (dx12m-type m)))
      (dolist (d (dx12m-array m))
        (setq size (* size (dx12-dim d))))
      (values size align)))

  (defun dx12-hoist-anon (entries sub-ty base-off)
    "prepend hoisted members of anonymous nested struct/union SUB-TY at BASE-OFF onto ENTRIES"
    (let ((sub-layout (dx12-layout sub-ty)))
      (dolist (e (third sub-layout) entries)
        (let ((shifted (if (fourth e)
                           (list (first e) (+ base-off (second e)) (third e) (fourth e) (fifth e))
                           (list (first e) (+ base-off (second e)) (third e)))))
          (push shifted entries)))))

  (defun dx12-layout (ty)
    "(size align ((member-name offset size [bitpos bitwidth]) ...)) of a struct or union"
    (let ((ty (if (dx12-type-p ty) ty (dx12-find-type ty))))
      (or (dx12t-layout ty)
          (setf (dx12t-layout ty)
                (let ((off 0) (size 0) (align 1) (entries nil)
                      (bitpos nil) (bit-unit 0))
                  (dolist (m (dx12t-members ty))
                    (multiple-value-bind (msize malign) (dx12-member-layout m)
                      (setq align (max align malign))
                      (cond
                        ((eq (dx12t-kind ty) :union)
                         (if (string= (dx12m-name m) "")
                             (setq entries (dx12-hoist-anon entries (dx12-find-type (dx12m-type m)) 0))
                             (push (list (dx12m-name m) 0 msize) entries))
                         (setq size (max size msize)))
                        ((dx12m-bits m)
                         (when (or (null bitpos)
                                   (/= msize bit-unit)
                                   (> (+ bitpos (dx12m-bits m)) (* 8 msize)))
                           (when bitpos (setq off (+ off bit-unit)))
                           (setq off (dx12-round-up off malign)
                                 bitpos 0
                                 bit-unit msize))
                         (push (list (dx12m-name m) off msize bitpos (dx12m-bits m)) entries)
                         (setq bitpos (+ bitpos (dx12m-bits m))
                               size (+ off msize)))
                        (t
                         (when bitpos (setq off size bitpos nil bit-unit 0))
                         (setq off (dx12-round-up off malign))
                         (if (string= (dx12m-name m) "")
                             (setq entries (dx12-hoist-anon entries (dx12-find-type (dx12m-type m)) off))
                             (push (list (dx12m-name m) off msize) entries))
                         (setq off (+ off msize) size off)))))
                  (list (dx12-round-up size align) align (nreverse entries)))))))

  (defun dx12-member-offset (ty name)
    (let* ((ty (if (dx12-type-p ty) ty (dx12-find-type ty)))
           (key (dx12-key name))
           (entries (third (dx12-layout ty)))
           (e (find key entries :key (lambda (x) (dx12-key (first x))) :test #'string=)))
      (unless e
        (error "~A has no member ~A (known: ~{~A~^, ~})"
               (dx12t-name ty) name (mapcar #'first entries)))
      (second e))))

(defmacro dx12-sizeof (type)
  "the host 64-bit size in bytes of the Direct3D 12 / DXGI type TYPE"
  (nth-value 0 (dx12-type-layout (dx12t-name (dx12-find-type type)))))

(defmacro dx12-offsetof (type member)
  "the offset in bytes of MEMBER (name or keyword, e.g. :min-depth) in TYPE"
  (dx12-member-offset type member))
