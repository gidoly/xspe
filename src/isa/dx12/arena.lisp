;;;; arena.lisp - bump arena for Direct3D 12 C ABI descriptor structs and pointer-free writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Guest code and emit helpers allocate C descriptors (Dx12Viewport,
;;;; Dx12GraphicsPipelineDesc, Dx12RootSignatureDesc, etc.) in a fixed
;;;; 512 KiB byte vector inside dx12-model rather than calling malloc, and
;;;; pass (dx12a-base + offset) as uint64_t pointers to host_dx12_* calls.

(in-package :isa.dx12)

(defmacro dx12-arena-capacity () 524288)

(defstruct (dx12-arena (:conc-name dx12a-))
  (bytes (make-array 524288 :element-type '(unsigned-byte 8) :initial-element 0)
         :type (simple-array (unsigned-byte 8) (524288)))
  (base 0 :type (unsigned-byte 64))
  (ptr 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 8)))

(defhost host-dx12-arena-base ((bytes (simple-array (unsigned-byte 8) (524288))))
    (unsigned-byte 64)
  "the host base address of BYTES; the reference model uses offsets from 0"
  0)

(defun dx12a-init (a)
  (setf (dx12a-base a) (host-dx12-arena-base (dx12a-bytes a))
        (dx12a-ptr a) 0
        (dx12a-overflow a) 0)
  a)

(defun dx12a-reset (a)
  (setf (dx12a-ptr a) 0
        (dx12a-overflow a) 0))

(defun dx12a-off (a addr)
  (the (unsigned-byte 32) (- addr (dx12a-base a))))

(defun dx12a-alloc (a size align)
  (declare (type (unsigned-byte 32) size align))
  (let* ((mask (the (unsigned-byte 32) (1- align)))
         (start (the (unsigned-byte 32) (logand (+ (dx12a-ptr a) mask) (lognot mask))))
         (end (the (unsigned-byte 32) (+ start size)))
         (bytes (dx12a-bytes a)))
    (if (> end (dx12-arena-capacity))
        (progn (setf (dx12a-overflow a) 1) 0)
        (progn
          (dotimes (i size)
            (setf (aref bytes (+ start i)) 0))
          (setf (dx12a-ptr a) end)
          (+ (dx12a-base a) start)))))

(defmacro define-dx12-arena-access (&rest widths)
  `(progn
     ,@(mapcan
         (lambda (bits)
           (let ((n (floor bits 8))
                 (get (intern (format nil "DX12A-GET~D" bits)))
                 (put (intern (format nil "DX12A-PUT~D" bits))))
             `((defun ,get (a off)
                 (declare (type (unsigned-byte 32) off))
                 (let ((bytes (dx12a-bytes a))
                       (v 0))
                   (declare (type (unsigned-byte ,bits) v))
                   ,@(loop for i below n
                           collect `(setf v (logior v (ash (the (unsigned-byte ,bits)
                                                            (aref bytes (+ off ,i)))
                                                          ,(* i 8)))))
                   v))
               (defun ,put (a off value)
                 (declare (type (unsigned-byte 32) off)
                          (type (unsigned-byte ,bits) value))
                 (let ((bytes (dx12a-bytes a)))
                   ,@(loop for i below n
                           collect `(setf (aref bytes (+ off ,i))
                                          (ldb (byte 8 ,(* i 8)) value))))
                 value))))
         widths)))

(define-dx12-arena-access 8 16 32 64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-scalar-class (type ptr)
    (cond
      ((> ptr 0) :u64)
      ((member type '("void*" "uint64_t" "size_t") :test #'string=) :u64)
      ((string= type "int64_t") :s64)
      ((string= type "uint32_t") :u32)
      ((member type '("int" "int32_t") :test #'string=) :s32)
      ((string= type "wchar_t") (if (= (dx12-wchar-bytes) 2) :u16 :u32))
      ((string= type "uint16_t") :u16)
      ((string= type "int16_t") :s16)
      ((member type '("char" "uint8_t") :test #'string=) :u8)
      ((string= type "int8_t") :s8)
      ((string= type "float") :f32)
      ((string= type "double") :f64)
      (t
       (let ((ty (dx12-find-type type)))
         (ecase (dx12t-kind ty)
           (:handle :u64)
           ((:enum :bitmask) (case (dx12t-base ty)
                              (8 :u8) (16 :u16) (32 :u32) (64 :u64)
                              (t (error "unsupported DX12 enum width ~D on ~A"
                                        (dx12t-base ty) type))))
           (:basetype (dx12-scalar-class (dx12t-base ty) 0)))))))

  (defun dx12-split-path (path)
    "split PATH (keyword/symbol/string) on '.' or '->' into field segments with optional [i] indices"
    (let* ((s (string path))
           (n (length s))
           (parts nil)
           (i 0))
      (loop while (< i n) do
        (let ((j i))
          (loop while (and (< j n)
                           (char/= (char s j) #\.)
                           (not (and (< (1+ j) n)
                                     (char= (char s j) #\-)
                                     (char= (char s (1+ j)) #\>))))
                do (incf j))
          (push (subseq s i j) parts)
          (cond ((>= j n) (setq i n))
                ((char= (char s j) #\.) (setq i (1+ j)))
                (t (setq i (+ j 2))))))
      (nreverse parts)))

  (defun dx12-parse-seg (seg)
    "split SEG like 'rt_blend[0]' into field name string and list of integer indices"
    (let ((lb (position #\[ seg)))
      (if (null lb)
          (values seg nil)
          (let ((name (subseq seg 0 lb))
                (indices nil)
                (pos lb)
                (n (length seg)))
            (loop while (and (< pos n) (char= (char seg pos) #\[)) do
              (let ((rb (position #\] seg :start (1+ pos))))
                (unless rb
                  (error "malformed array subscript in ~S" seg))
                (push (parse-integer (subseq seg (1+ pos) rb)) indices)
                (setq pos (1+ rb))))
            (values name (nreverse indices))))))

  (defun dx12-find-hoisted-entry (ty seg-name)
    (let* ((key (dx12-key seg-name))
           (nkey (dx12-key-norm seg-name))
           (entries (third (dx12-layout ty))))
      (or (find key entries :key (lambda (e) (dx12-key (first e))) :test #'string=)
          (find nkey entries :key (lambda (e) (dx12-key-norm (first e))) :test #'string=))))

  (defun dx12-unwrap-type (type)
    (let ((ty (dx12-find-type type)))
      (loop while (eq (dx12t-kind ty) :basetype) do
        (setq ty (dx12-find-type (dx12t-base ty))))
      ty))

  (defun dx12-resolve (type path)
    "-> (values offset scalar-class bitpos bitwidth)"
    (if (null path)
        (values 0 (dx12-scalar-class type 0) nil nil)
        (let ((ty (dx12-unwrap-type type))
              (off 0)
              (segs (dx12-split-path path))
              (last-class nil)
              (last-bitpos nil)
              (last-bitwidth nil))
          (do ((rest segs (cdr rest)))
              ((null rest) (values off last-class last-bitpos last-bitwidth))
            (multiple-value-bind (seg-name indices) (dx12-parse-seg (car rest))
              (let ((m (dx12-find-member ty seg-name nil)))
                (cond
                  (m
                   (incf off (dx12-member-offset ty seg-name))
                   (when indices
                     (let ((dims (mapcar #'dx12-dim (dx12m-array m))))
                       (unless (= (length indices) (length dims))
                         (error "~A.~A expects ~D array index/indices, got ~D (~A)"
                                (dx12t-name ty) seg-name (length dims) (length indices) indices))
                       (let ((elem-size (if (> (dx12m-ptr m) 0)
                                            8
                                            (nth-value 0 (dx12-type-layout (dx12m-type m)))))
                             (stride 1))
                         (loop for idx in (reverse indices)
                               for dim in (reverse dims)
                               do (when (or (< idx 0) (>= idx dim))
                                    (error "array index ~D out of range [0, ~D) for ~A.~A"
                                           idx dim (dx12t-name ty) seg-name))
                                  (incf off (* idx stride elem-size))
                                  (setq stride (* stride dim))))))
                   (if (cdr rest)
                       (progn
                         (when (> (dx12m-ptr m) 0)
                           (error "cannot traverse through pointer member ~A.~A in static resolve"
                                  (dx12t-name ty) seg-name))
                         (setq ty (dx12-unwrap-type (dx12m-type m))))
                       (progn
                         (setq last-class (dx12-scalar-class (dx12m-type m) (dx12m-ptr m)))
                         (when (dx12m-bits m)
                           (let ((e (find (dx12-key seg-name) (third (dx12-layout ty))
                                          :key (lambda (x) (dx12-key (first x)))
                                          :test #'string=)))
                             (setq last-bitpos (fourth e)
                                   last-bitwidth (fifth e)))))))
                  (t
                   ;; Support anonymous nested union/struct hoisted fields (e.g. Color, Transition).
                   (let ((e (dx12-find-hoisted-entry ty seg-name)))
                     (unless e
                       (error "~A has no member ~A (known: ~{~A~^, ~})"
                              (dx12t-name ty) seg-name
                              (mapcar #'first (third (dx12-layout ty)))))
                     (incf off (second e))
                     (when (cdr rest)
                       (error "cannot traverse nested hoisted member ~A.~A without direct member type"
                              (dx12t-name ty) seg-name))
                     (let ((sz (third e)))
                       (setq last-class (case sz (1 :u8) (2 :u16) (4 :u32) (8 :u64)
                                              (t (error "non-scalar hoisted member ~A.~A (size ~D)"
                                                        (dx12t-name ty) seg-name sz)))
                             last-bitpos (fourth e)
                             last-bitwidth (fifth e))))))))))))

  (defun dx12-type-c-name (type)
    (if (assoc type *dx12-c-scalars* :test #'string=)
        type
        (let ((ty (dx12-find-type type)))
          (if (eq (dx12t-kind ty) :basetype)
              (dx12-type-c-name (dx12t-base ty))
              (dx12t-name ty))))))

(defmacro dx12-elt (type addr i)
  (multiple-value-bind (size align) (dx12-type-layout (dx12-type-c-name type))
    (declare (ignore align))
    `(+ ,addr (* ,i ,size))))

(defmacro dx12-alloc (a type &optional (count 1))
  (multiple-value-bind (size align) (dx12-type-layout (dx12-type-c-name type))
    `(dx12a-alloc ,a (* ,count ,size) ,align)))

(defmacro dx12-read (a type addr &optional path)
  (multiple-value-bind (off cls bitpos bitwidth) (dx12-resolve type path)
    (let* ((base-off `(+ (dx12a-off ,a ,addr) ,off))
           (raw (case cls
                  ((:u8 :s8) `(dx12a-get8 ,a ,base-off))
                  ((:u16 :s16) `(dx12a-get16 ,a ,base-off))
                  ((:u32 :s32 :f32) `(dx12a-get32 ,a ,base-off))
                  ((:u64 :s64) `(dx12a-get64 ,a ,base-off))
                  (t (error "unsupported DX12 scalar class ~S for ~A.~A" cls type path)))))
      (cond
        (bitpos `(ldb (byte ,bitwidth ,bitpos) ,raw))
        ((eq cls :f32) `(bits-f32 ,raw))
        ((eq cls :s8) `(sext 8 ,raw))
        ((eq cls :s16) `(sext 16 ,raw))
        ((eq cls :s32) `(sext 32 ,raw))
        ((eq cls :s64) `(sext 64 ,raw))
        (t raw)))))

(defmacro dx12-set (a type addr &rest keys-and-values)
  (let ((av (gensym "A"))
        (bv (gensym "OFF"))
        (forms nil))
    (loop for (k v) on keys-and-values by #'cddr do
      (unless k
        (error "dx12-set expects key/value pairs"))
      (multiple-value-bind (off cls bitpos bitwidth) (dx12-resolve type k)
        (let ((foff `(+ ,bv ,off)))
          (push
            (cond
              (bitpos
               (let ((get (case cls (:u8 'dx12a-get8) (:u16 'dx12a-get16) (:u32 'dx12a-get32) (:u64 'dx12a-get64)
                            (t (error "unsupported bitfield class ~S" cls))))
                     (put (case cls (:u8 'dx12a-put8) (:u16 'dx12a-put16) (:u32 'dx12a-put32) (:u64 'dx12a-put64)
                            (t (error "unsupported bitfield class ~S" cls))))
                     (mask (ash (1- (ash 1 bitwidth)) bitpos)))
                 `(,put ,av ,foff
                        (logior (logand (,get ,av ,foff) (lognot ,mask))
                                (ash (logand ,v ,(1- (ash 1 bitwidth))) ,bitpos)))))
              ((eq cls :f32) `(dx12a-put32 ,av ,foff (f32-bits ,v)))
              ((eq cls :s8) `(dx12a-put8 ,av ,foff (ldb (byte 8 0) ,v)))
              ((eq cls :s16) `(dx12a-put16 ,av ,foff (ldb (byte 16 0) ,v)))
              ((eq cls :s32) `(dx12a-put32 ,av ,foff (ldb (byte 32 0) ,v)))
              ((eq cls :s64) `(dx12a-put64 ,av ,foff (ldb (byte 64 0) ,v)))
              ((eq cls :u8) `(dx12a-put8 ,av ,foff ,v))
              ((eq cls :u16) `(dx12a-put16 ,av ,foff ,v))
              ((eq cls :u32) `(dx12a-put32 ,av ,foff ,v))
              ((eq cls :u64) `(dx12a-put64 ,av ,foff ,v))
              (t (error "unsupported DX12 scalar class ~S for ~A.~A" cls type k)))
            forms))))
    `(let ((,av ,a)
           (,bv (dx12a-off ,a ,addr)))
       ,@(nreverse forms)
       ,addr)))
