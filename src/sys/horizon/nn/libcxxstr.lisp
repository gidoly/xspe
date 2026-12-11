;;;; libcxxstr.lisp - string: libc++ std::__1::basic_string<char> hooks on 64-bit guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/libcxx_string.c ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Completes all 41 declarations from stubs/string.lisp:
;;;;   * Reads and updates libc++'s 24-byte SSO layout directly in guest memory
;;;;     (short: byte 0 = size << 1, data = self + 1, cap = 22;
;;;;      long: word 0 = (cap + 1) | 1, word 1 = size, word 2 = data).
;;;;   * Heap allocations for long buffers call guest operator new/delete (_Znwm/_ZdlPv)
;;;;     recorded at hook-install via hook-call-guest; overflow/out-of-range/missing
;;;;     allocator delegates to hook-original before changing guest memory.

(in-package :sys.horizon.nn)

(defconstant +str-short-cap+ 22)
(defconstant +str-npos+ #xFFFFFFFFFFFFFFFF)
(defconstant +str-max-size+ (ash 1 62))

(declaim (type (unsigned-byte 64) *hook-sym-new* *hook-sym-delete*))
(defparameter *hook-sym-new* 0)
(defparameter *hook-sym-delete* 0)

(defun str-long-p (self)
  (declare (type (unsigned-byte 64) self))
  (/= (logand (wr8 self) 1) 0))

(defun str-size (self)
  (declare (type (unsigned-byte 64) self))
  (if (str-long-p self) (wr64 (+ self 8)) (ash (wr8 self) -1)))

(defun str-cap (self)
  (declare (type (unsigned-byte 64) self))
  (if (str-long-p self) (- (logand (wr64 self) #xFFFFFFFFFFFFFFFE) 1) +str-short-cap+))

(defun str-data (self)
  (declare (type (unsigned-byte 64) self))
  (if (str-long-p self) (wr64 (+ self 16)) (+ self 1)))

(defun str-set-size (self n)
  (declare (type (unsigned-byte 64) self n))
  (if (str-long-p self)
      (progn (ww64 (+ self 8) n) (ww8 (+ (wr64 (+ self 16)) n) 0))
      (progn (ww8 self (wrap 8 (ash n 1))) (ww8 (+ self 1 n) 0)))
  nil)

(defun str-set-long (self data cap size)
  (declare (type (unsigned-byte 64) self data cap size))
  (ww64 self (logior (+ cap 1) 1))
  (ww64 (+ self 8) size)
  (ww64 (+ self 16) data)
  (ww8 (+ data size) 0)
  nil)

(defun str-recommend (n)
  (declare (type (unsigned-byte 64) n))
  (if (<= n +str-short-cap+) +str-short-cap+ (- (logand (+ n 16) #xFFFFFFFFFFFFFFF0) 1)))

(defun str-cstr-len (s)
  (declare (type (unsigned-byte 64) s))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (loop while (/= (wr8 (+ s n)) 0) do (setq n (+ n 1)))
    n))

(defun str-guest-copy (dst src n)
  (declare (type (unsigned-byte 64) dst src n))
  (cond ((or (= n 0) (= dst src)) nil)
        ((< dst src) (dotimes (i n) (ww8 (+ dst i) (wr8 (+ src i)))))
        (t (let ((i n))
             (declare (type (unsigned-byte 64) i))
             (loop while (> i 0) do (setq i (- i 1)) (ww8 (+ dst i) (wr8 (+ src i)))))))
  nil)

(defun str-guest-fill (dst ch n)
  (declare (type (unsigned-byte 64) dst n) (type (unsigned-byte 8) ch))
  (dotimes (i n) (ww8 (+ dst i) ch))
  nil)

(defun str-buf-new (bytes)
  (declare (type (unsigned-byte 64) bytes))
  (if (or (= *hook-sym-new* 0) (= *hook-on-kcpu* 0) (= (hook-call-guest *hook-sym-new* bytes 0 0 0) 0))
      0
      (aref (a64-x (aref *k-cpu* *thr-current*)) 0)))

(defun str-buf-delete (p)
  (declare (type (unsigned-byte 64) p))
  (when (and (/= p 0) (/= *hook-sym-delete* 0) (/= *hook-on-kcpu* 0))
    (hook-call-guest *hook-sym-delete* p 0 0 0))
  nil)

(defun str-own (cpu)
  (declare (type a64 cpu))
  (when (> *hook-depth* 0) (hook-original cpu))
  0)

(defun str-init-impl (self src n fill reserve)
  "initialize basic_string at SELF -> 1 ok, 0 needs original fallback"
  (declare (type (unsigned-byte 64) self src n reserve) (type (unsigned-byte 8) fill))
  (when (or (> n +str-max-size+) (> reserve +str-max-size+)) (return-from str-init-impl 0))
  (let ((res (if (< reserve n) n reserve)))
    (declare (type (unsigned-byte 64) res))
    (if (> res +str-short-cap+)
        (let* ((cap (str-recommend res))
               (p (str-buf-new (+ cap 1))))
          (declare (type (unsigned-byte 64) cap p))
          (when (= p 0) (return-from str-init-impl 0))
          (if (/= src 0) (str-guest-copy p src n) (str-guest-fill p fill n))
          (str-set-long self p cap n)
          1)
        (progn
          (if (/= src 0) (str-guest-copy (+ self 1) src n) (str-guest-fill (+ self 1) fill n))
          (ww8 self (wrap 8 (ash n 1)))
          (ww8 (+ self 1 n) 0)
          1))))

(defun str-splice-impl (self pos n-del src n fill)
  "replace N-DEL bytes at POS with N bytes from SRC (or FILL) -> 1 ok, 0 needs original fallback"
  (declare (type (unsigned-byte 64) self pos n-del src n) (type (unsigned-byte 8) fill))
  (let* ((sz (str-size self))
         (cap (str-cap self))
         (d (str-data self))
         (was-long (if (str-long-p self) 1 0))
         (rem (- sz n-del))
         (tail (- rem pos)))
    (declare (type (unsigned-byte 64) sz cap d rem tail) (type (unsigned-byte 8) was-long))
    (when (> rem (- +str-max-size+ n)) (return-from str-splice-impl 0))
    (let ((new-sz (+ rem n)))
      (declare (type (unsigned-byte 64) new-sz))
      (if (<= new-sz cap)
          (progn
            ;; If SRC overlaps shifted tail inside the same buffer, fall back safely before modifying
            (when (and (/= src 0) (/= tail 0) (/= n n-del) (> (+ src n) d) (< src (+ d cap 1)))
              (return-from str-splice-impl 0))
            (when (and (/= tail 0) (/= n n-del))
              (str-guest-copy (+ d pos n) (+ d pos n-del) tail))
            (if (/= src 0)
                (str-guest-copy (+ d pos) src n)
                (str-guest-fill (+ d pos) fill n))
            (str-set-size self new-sz)
            1)
          (let* ((want (if (> new-sz (* 2 cap)) new-sz (* 2 cap)))
                 (ncap (str-recommend want))
                 (p (str-buf-new (+ ncap 1))))
            (declare (type (unsigned-byte 64) want ncap p))
            (when (= p 0) (return-from str-splice-impl 0))
            (str-guest-copy p d pos)
            (if (/= src 0)
                (str-guest-copy (+ p pos) src n)
                (str-guest-fill (+ p pos) fill n))
            (str-guest-copy (+ p pos n) (+ d pos n-del) tail)
            (str-set-long self p ncap new-sz)
            (when (/= was-long 0) (str-buf-delete d))
            1)))))

(defun str-assign-impl (self src n fill)
  (declare (type (unsigned-byte 64) self src n) (type (unsigned-byte 8) fill))
  (let ((cap (str-cap self))
        (d (str-data self)))
    (declare (type (unsigned-byte 64) cap d))
    (if (<= n cap)
        (progn
          (if (/= src 0) (str-guest-copy d src n) (str-guest-fill d fill n))
          (str-set-size self n)
          1)
        (str-splice-impl self 0 (str-size self) src n fill))))

(defun str-compare-bytes (a na b nb)
  (declare (type (unsigned-byte 64) a na b nb))
  (let ((m (if (< na nb) na nb)))
    (declare (type (unsigned-byte 64) m))
    (dotimes (i m)
      (let ((x (wr8 (+ a i)))
            (y (wr8 (+ b i))))
        (declare (type (unsigned-byte 8) x y))
        (when (/= x y) (return-from str-compare-bytes (if (< x y) -1 1)))))
    (cond ((< na nb) -1) ((> na nb) 1) (t 0))))

;;; ---- construction & destruction --------------------------------------------------------------------------------

(defhook string-drop "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEED1Ev"
  :family string :ret :void :args ((self :addr))
  (when (str-long-p self) (str-buf-delete (str-data self)))
  nil)

(defhook string-drop "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEED2Ev"
  :family string :ret :void :args ((self :addr)))

(defhook string-init "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6__initEPKcm"
  :family string :ret :void :args ((self :addr) (s :addr) (n :u64))
  (when (= (str-init-impl self s n 0 0) 0) (str-own cpu))
  nil)

(defhook string-init-reserve "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6__initEPKcmm"
  :family string :ret :void :args ((self :addr) (s :addr) (n :u64) (reserve :u64))
  (when (= (str-init-impl self s n 0 reserve) 0) (str-own cpu))
  nil)

(defhook string-init-fill "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6__initEmc"
  :family string :ret :void :args ((self :addr) (n :u64) (ch :u8))
  (when (= (str-init-impl self 0 n ch 0) 0) (str-own cpu))
  nil)

(defhook string-init-range "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6__initIPKcEENS_9enable_ifIXsr21__is_forward_iteratorIT_EE5valueEvE4typeESA_SA_"
  :family string :ret :void :args ((self :addr) (first :addr) (last :addr))
  (when (or (< last first) (= (str-init-impl self first (- last first) 0 0) 0)) (str-own cpu))
  nil)

(defhook string-init-range "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6__initIPcEENS_9enable_ifIXsr21__is_forward_iteratorIT_EE5valueEvE4typeES9_S9_"
  :family string :ret :void :args ((self :addr) (first :addr) (last :addr)))

(defhook string-from-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC1B6v15007IDnEEPKc"
  :family string :ret :void :args ((self :addr) (s :addr))
  (when (= (str-init-impl self s (str-cstr-len s) 0 0) 0) (str-own cpu))
  nil)

(defhook string-from-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC1B7v170006ILi0EEEPKc"
  :family string :ret :void :args ((self :addr) (s :addr)))

(defhook string-from-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC2B6v15007IDnEEPKc"
  :family string :ret :void :args ((self :addr) (s :addr)))

(defhook string-from-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC2B7v170006ILi0EEEPKc"
  :family string :ret :void :args ((self :addr) (s :addr)))

(defhook string-copy "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC1ERKS5_"
  :family string :ret :void :args ((self :addr) (str :addr))
  (if (not (str-long-p str))
      (str-guest-copy self str 24)
      (when (= (str-init-impl self (str-data str) (str-size str) 0 0) 0) (str-own cpu)))
  nil)

(defhook string-copy "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC2ERKS5_"
  :family string :ret :void :args ((self :addr) (str :addr)))

(defhook string-copy-alloc "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC1ERKS5_RKS4_"
  :family string :ret :void :args ((self :addr) (str :addr) (alloc :addr))
  (declare (ignore alloc))
  (if (not (str-long-p str))
      (str-guest-copy self str 24)
      (when (= (str-init-impl self (str-data str) (str-size str) 0 0) 0) (str-own cpu)))
  nil)

(defhook string-copy-alloc "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC2ERKS5_RKS4_"
  :family string :ret :void :args ((self :addr) (str :addr) (alloc :addr)))

(defhook string-copy-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC1ERKS5_mmRKS4_"
  :family string :ret :void :args ((self :addr) (str :addr) (pos :u64) (n :u64) (alloc :addr))
  (declare (ignore alloc))
  (let ((sz (str-size str)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((take (if (> n (- sz pos)) (- sz pos) n)))
          (declare (type (unsigned-byte 64) take))
          (when (= (str-init-impl self (+ (str-data str) pos) take 0 0) 0) (str-own cpu)))))
  nil)

(defhook string-copy-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEC2ERKS5_mmRKS4_"
  :family string :ret :void :args ((self :addr) (str :addr) (pos :u64) (n :u64) (alloc :addr)))

;;; ---- assignment ------------------------------------------------------------------------------------------------

(defhook string-assign "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6assignEPKcm"
  :family string :ret :addr :args ((self :addr) (s :addr) (n :u64))
  (if (= (str-assign-impl self s n 0) 0) (str-own cpu) self))

(defhook string-assign-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6assignEPKc"
  :family string :ret :addr :args ((self :addr) (s :addr))
  (if (= (str-assign-impl self s (str-cstr-len s) 0) 0) (str-own cpu) self))

(defhook string-assign-fill "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6assignEmc"
  :family string :ret :addr :args ((self :addr) (n :u64) (ch :u8))
  (if (= (str-assign-impl self 0 n ch) 0) (str-own cpu) self))

(defhook string-assign-char "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEaSEc"
  :family string :ret :addr :args ((self :addr) (ch :u8))
  (if (= (str-assign-impl self 0 1 ch) 0) (str-own cpu) self))

(defhook string-assign-string "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEEaSERKS5_"
  :family string :ret :addr :args ((self :addr) (str :addr))
  (if (= self str)
      self
      (if (= (str-assign-impl self (str-data str) (str-size str) 0) 0) (str-own cpu) self)))

(defhook string-assign-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6assignERKS5_mm"
  :family string :ret :addr :args ((self :addr) (str :addr) (pos :u64) (n :u64))
  (let ((sz (str-size str)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((take (if (> n (- sz pos)) (- sz pos) n)))
          (declare (type (unsigned-byte 64) take))
          (if (= (str-assign-impl self (+ (str-data str) pos) take 0) 0) (str-own cpu) self)))))

;;; ---- appending, inserting, erasing, replacing, growing ---------------------------------------------------------

(defhook string-append "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6appendEPKcm"
  :family string :ret :addr :args ((self :addr) (s :addr) (n :u64))
  (if (= (str-splice-impl self (str-size self) 0 s n 0) 0) (str-own cpu) self))

(defhook string-append-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6appendEPKc"
  :family string :ret :addr :args ((self :addr) (s :addr))
  (if (= (str-splice-impl self (str-size self) 0 s (str-cstr-len s) 0) 0) (str-own cpu) self))

(defhook string-append-fill "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6appendEmc"
  :family string :ret :addr :args ((self :addr) (n :u64) (ch :u8))
  (if (= (str-splice-impl self (str-size self) 0 0 n ch) 0) (str-own cpu) self))

(defhook string-append-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6appendERKS5_mm"
  :family string :ret :addr :args ((self :addr) (str :addr) (pos :u64) (n :u64))
  (let ((sz (str-size str)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((take (if (> n (- sz pos)) (- sz pos) n)))
          (declare (type (unsigned-byte 64) take))
          (if (= (str-splice-impl self (str-size self) 0 (+ (str-data str) pos) take 0) 0)
              (str-own cpu)
              self)))))

(defhook string-push-back "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE9push_backEc"
  :family string :ret :void :args ((self :addr) (ch :u8))
  (when (= (str-splice-impl self (str-size self) 0 0 1 ch) 0) (str-own cpu))
  nil)

(defhook string-resize "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6resizeEmc"
  :family string :ret :void :args ((self :addr) (n :u64) (ch :u8))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (<= n sz)
        (str-set-size self n)
        (when (= (str-splice-impl self sz 0 0 (- n sz) ch) 0) (str-own cpu))))
  nil)

(defhook string-reserve "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7reserveEm"
  :family string :ret :void :args ((self :addr) (n :u64))
  (let ((cap (str-cap self)))
    (declare (type (unsigned-byte 64) cap))
    (cond ((> n +str-max-size+) (str-own cpu))
          ((<= n cap) nil)
          (t
           (let* ((ncap (str-recommend n))
                  (p (str-buf-new (+ ncap 1)))
                  (old (str-data self))
                  (sz (str-size self))
                  (was-long (if (str-long-p self) 1 0)))
             (declare (type (unsigned-byte 64) ncap p old sz) (type (unsigned-byte 8) was-long))
             (if (= p 0)
                 (str-own cpu)
                 (progn
                   (str-guest-copy p old sz)
                   (str-set-long self p ncap sz)
                   (when (/= was-long 0) (str-buf-delete old))))))))
  nil)

(defhook string-insert "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertEmPKcm"
  :family string :ret :addr :args ((self :addr) (pos :u64) (s :addr) (n :u64))
  (if (or (> pos (str-size self)) (= (str-splice-impl self pos 0 s n 0) 0)) (str-own cpu) self))

(defhook string-insert-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertEmPKc"
  :family string :ret :addr :args ((self :addr) (pos :u64) (s :addr))
  (if (or (> pos (str-size self)) (= (str-splice-impl self pos 0 s (str-cstr-len s) 0) 0)) (str-own cpu) self))

(defhook string-insert-fill "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertEmmc"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n :u64) (ch :u8))
  (if (or (> pos (str-size self)) (= (str-splice-impl self pos 0 0 n ch) 0)) (str-own cpu) self))

(defhook string-insert-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertEmRKS5_mm"
  :family string :ret :addr :args ((self :addr) (pos :u64) (str :addr) (pos2 :u64) (n :u64))
  (let ((sz (str-size self))
        (osz (str-size str)))
    (declare (type (unsigned-byte 64) sz osz))
    (if (or (> pos sz) (> pos2 osz))
        (str-own cpu)
        (let ((take (if (> n (- osz pos2)) (- osz pos2) n)))
          (declare (type (unsigned-byte 64) take))
          (if (= (str-splice-impl self pos 0 (+ (str-data str) pos2) take 0) 0) (str-own cpu) self)))))

(defhook string-insert-at "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertENS_11__wrap_iterIPKcEEc"
  :family string :ret :addr :args ((self :addr) (at :addr) (ch :u8))
  (let* ((d (str-data self))
         (pos (wrap 64 (- at d))))
    (declare (type (unsigned-byte 64) d pos))
    (if (or (< at d) (> pos (str-size self)) (= (str-splice-impl self pos 0 0 1 ch) 0))
        (str-own cpu)
        (+ (str-data self) pos))))

(defhook string-insert-range "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE6insertIPhEENS_9enable_ifIXaasr21__is_forward_iteratorIT_EE5valuesr38__libcpp_string_gets_noexcept_iteratorIS9_EE5valueENS_11__wrap_iterIPcEEE4typeENSA_IPKcEES9_S9_"
  :family string :ret :addr :args ((self :addr) (at :addr) (first :addr) (last :addr))
  (let* ((d (str-data self))
         (pos (wrap 64 (- at d))))
    (declare (type (unsigned-byte 64) d pos))
    (if (or (< at d) (> pos (str-size self)) (< last first)
            (= (str-splice-impl self pos 0 first (- last first) 0) 0))
        (str-own cpu)
        (+ (str-data self) pos))))

(defhook string-erase "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE5eraseEmm"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n :u64))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((del (if (> n (- sz pos)) (- sz pos) n)))
          (declare (type (unsigned-byte 64) del))
          (str-splice-impl self pos del 0 0 0)
          self))))

(defhook string-replace "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7replaceEmmPKcm"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n1 :u64) (s :addr) (n2 :u64))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((del (if (> n1 (- sz pos)) (- sz pos) n1)))
          (declare (type (unsigned-byte 64) del))
          (if (= (str-splice-impl self pos del s n2 0) 0) (str-own cpu) self)))))

(defhook string-replace-cstr "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7replaceEmmPKc"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n1 :u64) (s :addr))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((del (if (> n1 (- sz pos)) (- sz pos) n1)))
          (declare (type (unsigned-byte 64) del))
          (if (= (str-splice-impl self pos del s (str-cstr-len s) 0) 0) (str-own cpu) self)))))

(defhook string-replace-fill "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7replaceEmmmc"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n1 :u64) (n2 :u64) (ch :u8))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((del (if (> n1 (- sz pos)) (- sz pos) n1)))
          (declare (type (unsigned-byte 64) del))
          (if (= (str-splice-impl self pos del 0 n2 ch) 0) (str-own cpu) self)))))

(defhook string-replace-sub "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7replaceEmmRKS5_mm"
  :family string :ret :addr :args ((self :addr) (pos :u64) (n1 :u64) (str :addr) (pos2 :u64) (n2 :u64))
  (let ((sz (str-size self))
        (osz (str-size str)))
    (declare (type (unsigned-byte 64) sz osz))
    (if (or (> pos sz) (> pos2 osz))
        (str-own cpu)
        (let ((del (if (> n1 (- sz pos)) (- sz pos) n1))
              (take (if (> n2 (- osz pos2)) (- osz pos2) n2)))
          (declare (type (unsigned-byte 64) del take))
          (if (= (str-splice-impl self pos del (+ (str-data str) pos2) take 0) 0) (str-own cpu) self)))))

(defun str-grow-impl (self old-cap delta-cap old-size n-copy n-del n-add src)
  (declare (type (unsigned-byte 64) self old-cap delta-cap old-size n-copy n-del n-add src))
  (when (or (> delta-cap (- +str-max-size+ old-cap)) (> (+ n-copy n-del) old-size))
    (return-from str-grow-impl 0))
  (let* ((old (str-data self))
         (was-long (if (str-long-p self) 1 0))
         (want (+ old-cap delta-cap))
         (cap (if (< old-cap (ash +str-max-size+ -1))
                  (str-recommend (if (> want (* 2 old-cap)) want (* 2 old-cap)))
                  (- +str-max-size+ 1)))
         (rest (- old-size n-del n-copy))
         (p (str-buf-new (+ cap 1))))
    (declare (type (unsigned-byte 64) old want cap rest p) (type (unsigned-byte 8) was-long))
    (when (= p 0) (return-from str-grow-impl 0))
    (str-guest-copy p old n-copy)
    (when (/= src 0) (str-guest-copy (+ p n-copy) src n-add))
    (str-guest-copy (+ p n-copy n-add) (+ old n-copy n-del) rest)
    (when (/= was-long 0) (str-buf-delete old))
    (ww64 self (logior (+ cap 1) 1))
    (ww64 (+ self 16) p)
    (when (/= src 0)
      (ww64 (+ self 8) (+ n-copy n-add rest))
      (ww8 (+ p n-copy n-add rest) 0))
    1))

(defhook string-grow-by "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE9__grow_byEmmmmmm"
  :family string :ret :void
  :args ((self :addr) (old-cap :u64) (delta-cap :u64) (old-size :u64) (n-copy :u64) (n-del :u64) (n-add :u64))
  (when (= (str-grow-impl self old-cap delta-cap old-size n-copy n-del n-add 0) 0) (str-own cpu))
  nil)

(defhook string-grow-by-and-replace "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE21__grow_by_and_replaceEmmmmmmPKc"
  :family string :ret :void
  :args ((self :addr) (old-cap :u64) (delta-cap :u64) (old-size :u64) (n-copy :u64) (n-del :u64) (n-add :u64) (s :addr))
  (when (= (str-grow-impl self old-cap delta-cap old-size n-copy n-del n-add s) 0) (str-own cpu))
  nil)

;;; ---- reading, comparing, searching -----------------------------------------------------------------------------

(defhook string-at "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE2atEm"
  :family string :ret :addr :args ((self :addr) (n :u64))
  (if (>= n (str-size self)) (str-own cpu) (+ (str-data self) n)))

(defhook string-at "_ZNSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE2atEm"
  :family string :ret :addr :args ((self :addr) (n :u64)))

(defhook string-copy-out "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE4copyEPcmm"
  :family string :ret :u64 :args ((self :addr) (dst :addr) (n :u64) (pos :u64))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((take (if (> n (- sz pos)) (- sz pos) n)))
          (declare (type (unsigned-byte 64) take))
          (str-guest-copy dst (+ (str-data self) pos) take)
          take))))

(defhook string-compare-cstr "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7compareEPKc"
  :family string :ret :i32 :args ((self :addr) (s :addr))
  (str-compare-bytes (str-data self) (str-size self) s (str-cstr-len s)))

(defhook string-compare-sub "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7compareEmmPKcm"
  :family string :ret :i32 :args ((self :addr) (pos :u64) (n1 :u64) (s :addr) (n2 :u64))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (or (> pos sz) (= n2 +str-npos+))
        (str-own cpu)
        (let ((take (if (> n1 (- sz pos)) (- sz pos) n1)))
          (declare (type (unsigned-byte 64) take))
          (str-compare-bytes (+ (str-data self) pos) take s n2)))))

(defhook string-compare-sub-cstr "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7compareEmmPKc"
  :family string :ret :i32 :args ((self :addr) (pos :u64) (n1 :u64) (s :addr))
  (let ((sz (str-size self)))
    (declare (type (unsigned-byte 64) sz))
    (if (> pos sz)
        (str-own cpu)
        (let ((take (if (> n1 (- sz pos)) (- sz pos) n1)))
          (declare (type (unsigned-byte 64) take))
          (str-compare-bytes (+ (str-data self) pos) take s (str-cstr-len s))))))

(defhook string-compare-sub-sub "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE7compareEmmRKS5_mm"
  :family string :ret :i32 :args ((self :addr) (pos1 :u64) (n1 :u64) (str :addr) (pos2 :u64) (n2 :u64))
  (let ((sz1 (str-size self))
        (sz2 (str-size str)))
    (declare (type (unsigned-byte 64) sz1 sz2))
    (if (or (> pos1 sz1) (> pos2 sz2))
        (str-own cpu)
        (let ((t1 (if (> n1 (- sz1 pos1)) (- sz1 pos1) n1))
              (t2 (if (> n2 (- sz2 pos2)) (- sz2 pos2) n2)))
          (declare (type (unsigned-byte 64) t1 t2))
          (str-compare-bytes (+ (str-data self) pos1) t1 (+ (str-data str) pos2) t2)))))

(defhook string-find-char "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE4findEcm"
  :family string :ret :u64 :args ((self :addr) (ch :u8) (pos :u64))
  (let ((d (str-data self))
        (sz (str-size self)))
    (declare (type (unsigned-byte 64) d sz))
    (loop for i from pos below sz do
      (when (= (wr8 (+ d i)) ch) (return-from hk/string-find-char i)))
    +str-npos+))

(defhook string-rfind-char "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE5rfindEcm"
  :family string :ret :u64 :args ((self :addr) (ch :u8) (pos :u64))
  (let ((d (str-data self))
        (sz (str-size self)))
    (declare (type (unsigned-byte 64) d sz))
    (when (= sz 0) (return-from hk/string-rfind-char +str-npos+))
    (let ((i (if (< pos sz) (+ pos 1) sz)))
      (declare (type (unsigned-byte 64) i))
      (loop while (> i 0) do
        (setq i (- i 1))
        (when (= (wr8 (+ d i)) ch) (return-from hk/string-rfind-char i))))
    +str-npos+))

(defun str-match-at-p (a b n)
  (declare (type (unsigned-byte 64) a b n))
  (dotimes (j n t)
    (when (/= (wr8 (+ a j)) (wr8 (+ b j))) (return nil))))

(defhook string-find "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE4findEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (let ((d (str-data self))
        (sz (str-size self)))
    (declare (type (unsigned-byte 64) d sz))
    (cond ((> pos sz) +str-npos+)
          ((= n 0) pos)
          (t
           (let ((i pos))
             (declare (type (unsigned-byte 64) i))
             (loop while (<= n (- sz i)) do
               (when (str-match-at-p (+ d i) s n) (return-from hk/string-find i))
               (setq i (+ i 1))))
           +str-npos+))))

(defhook string-rfind "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE5rfindEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (let ((d (str-data self))
        (sz (str-size self)))
    (declare (type (unsigned-byte 64) d sz))
    (when (> n sz) (return-from hk/string-rfind +str-npos+))
    (let ((i (if (< pos (- sz n)) pos (- sz n))))
      (declare (type (unsigned-byte 64) i))
      (loop
        (when (str-match-at-p (+ d i) s n) (return-from hk/string-rfind i))
        (when (= i 0) (return-from hk/string-rfind +str-npos+))
        (setq i (- i 1))))))

(defun str-in-set-p (set n ch)
  (declare (type (unsigned-byte 64) set n) (type (unsigned-byte 8) ch))
  (dotimes (j n nil)
    (when (= (wr8 (+ set j)) ch) (return t))))

(defun str-find-of (self s pos n want-p last-p)
  (declare (type (unsigned-byte 64) self s pos n) (type (unsigned-byte 8) want-p last-p))
  (let ((d (str-data self))
        (sz (str-size self)))
    (declare (type (unsigned-byte 64) d sz))
    (if (= last-p 0)
        (let ((i pos))
          (declare (type (unsigned-byte 64) i))
          (loop while (< i sz) do
            (let ((hit (if (str-in-set-p s n (wr8 (+ d i))) 1 0)))
              (declare (type (unsigned-byte 8) hit))
              (when (= hit want-p) (return-from str-find-of i)))
            (setq i (+ i 1)))
          +str-npos+)
        (if (= sz 0)
            +str-npos+
            (let ((i (if (< pos sz) (+ pos 1) sz)))
              (declare (type (unsigned-byte 64) i))
              (loop while (> i 0) do
                (setq i (- i 1))
                (let ((hit (if (str-in-set-p s n (wr8 (+ d i))) 1 0)))
                  (declare (type (unsigned-byte 8) hit))
                  (when (= hit want-p) (return-from str-find-of i))))
              +str-npos+)))))

(defhook string-find-first-of "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE13find_first_ofEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (if (= n 0) +str-npos+ (str-find-of self s pos n 1 0)))

(defhook string-find-last-of "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE12find_last_ofEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (if (= n 0) +str-npos+ (str-find-of self s pos n 1 1)))

(defhook string-find-first-not-of "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE17find_first_not_ofEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (str-find-of self s pos n 0 0))

(defhook string-find-last-not-of "_ZNKSt3__112basic_stringIcNS_11char_traitsIcEENS_9allocatorIcEEE16find_last_not_ofEPKcmm"
  :family string :ret :u64 :args ((self :addr) (s :addr) (pos :u64) (n :u64))
  (str-find-of self s pos n 0 1))
