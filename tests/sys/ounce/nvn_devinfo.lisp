;;;; nvn_devinfo.lisp - NVN2 device info values and libc mem-move edge cases on Switch 2 (ounce, UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.nvn)

(defun t-dev-int (dev out what)
  (nw32 out #xDEAD1234)
  (nvn-device-get-integer dev what out)
  (nr32 out))

(defun t-fill-seq (addr n start)
  (loop for i below n do (nw8 (+ addr i) (+ start i))))

(defun t-read-bytes (addr n)
  (loop for i below n collect (nr8 (+ addr i))))

(t-reset)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (out (+ +t-obj-base+ #x800))
       (buf (+ +t-pool-mem+ #x30000))
       (dst (+ +t-pool-mem+ #x30100)))
  ;; 1. NVN2 device info constants on ounce (UNVERIFIED)
  (t-check "api-major" (t-dev-int dev out #x00) 231)
  (t-check "api-minor" (t-dev-int dev out #x01) 16)
  (t-check "glslc-max-major" (t-dev-int dev out #x2E) 201)
  (t-check "glslc-min-major" (t-dev-int dev out #x2F) 201)
  (t-check "glslc-max-minor" (t-dev-int dev out #x30) 11)
  (t-check "glslc-min-minor" (t-dev-int dev out #x31) 5)
  (t-check "ubo-bindings" (t-dev-int dev out #x02) 14)
  (t-check "pool-page-size" (t-dev-int dev out #x3A) #x10000)
  (t-check "out-null" (if (null (nvn-device-get-integer dev #x00 0)) 1 0) 1)

  ;; 2. libc mem-move edge cases: n=0 and dst==src return cleanly without touching memory
  (nw8 buf #xAA)
  (t-check "memmove n=0"
           (if (and (null (os.horizon.nn::mem-move 0 0 0))
                    (null (os.horizon.nn::mem-move buf (+ buf 1) 0))
                    (= (nr8 buf) #xAA))
               1 0)
           1)
  (t-check "memmove dst==src"
           (if (and (null (os.horizon.nn::mem-move 0 0 #xFFFFFFFFFFFFFFF8))
                    (null (os.horizon.nn::mem-move buf buf 16))
                    (= (nr8 buf) #xAA))
               1 0)
           1)

  ;; 3. Normal non-overlapping copy (19 bytes: 2x 8-byte words + 3 tail bytes)
  (t-fill-seq buf 19 1)
  (os.horizon.nn::mem-move dst buf 19)
  (t-check "memmove normal" (t-read-bytes dst 19)
           '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19))

  ;; 4. Overlapping forward copy (dst < src)
  (t-fill-seq buf 15 0)
  (os.horizon.nn::mem-move buf (+ buf 3) 12)
  (t-check "memmove overlap-fwd" (t-read-bytes buf 12)
           '(3 4 5 6 7 8 9 10 11 12 13 14))

  ;; 5. Overlapping backward copy (dst > src, byte-wise and 8-byte-wise)
  (t-fill-seq buf 15 0)
  (os.horizon.nn::mem-move (+ buf 3) buf 12)
  (t-check "memmove overlap-bwd-byte" (t-read-bytes (+ buf 3) 12)
           '(0 1 2 3 4 5 6 7 8 9 10 11))
  (t-fill-seq buf 27 0)
  (os.horizon.nn::mem-move (+ buf 8) buf 19)
  (t-check "memmove overlap-bwd-word" (t-read-bytes (+ buf 8) 19)
           '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18)))
