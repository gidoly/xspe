;;;; steps_run.lisp - the kernels that are written in steps (core/step.lisp) on this machine's CPU: SHA-256 and SHA-1.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Compiled as a kit compiles them, with the steps that the build found for its host (cmake/hosthw.cmake), so what
;;;; core_steps shows for the DEFINSNs is shown here for the instructions. On a host that has none it is the text alone.
;;;;  - the published vectors: for the hashes 0, 3, 56, 112 and 1000000 bytes
;;;;  - each length from 0 to 300 at changing addresses: the digest of all answers, by Python (hashlib)
;;;;  - the kernel against its own text: random states, each address modulo 16
;;;;  - a CPU that has a kernel's instructions runs them: the CPU is asked here, not the kernel's own question
;;;;  - 16 bytes of guest memory at once (HOST-STEP-READ), also past the memory's end
;;;;  - 2 MiB in unequal pieces, by Python as well

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 32) (8)) *run-a* *run-b*) (type (simple-array (unsigned-byte 32) (5)) *run-a1* *run-b1*)
         (type u32 *run-fails* *run-seed*))
(defparameter *run-a* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *run-b* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *run-a1* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *run-b1* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *run-fails* 0)
(defparameter *run-seed* 1)

(defun run-random ()
  (setq *run-seed* (wrap 32 (+ (* *run-seed* 1664525) 1013904223)))
  (the u32 (logxor *run-seed* (ash *run-seed* -15))))

(defun run-fill (ea n seed)
  (declare (type u32 ea n seed))
  (dotimes (i n) (mem-write 8 (+ ea i) (logand (+ (* i 73) seed) #xFF))))

(defmacro run-check (name &rest forms)
  "NAME and whether all of FORMS hold"
  `(let ((ok (if (and ,@forms) 1 0)))
     (declare (type u32 ok))
     (when (= ok 0) (setq *run-fails* (+ *run-fails* 1)))
     (host-write-string (if (= ok 1) ,(format nil "~A: ok" name) ,(format nil "~A: WRONG" name)))
     (host-newline)))

(defmacro digest-is (ea hex)
  "whether the digest HEX stands at EA"
  `(let ((ok 1))
     (declare (type u32 ok))
     ,@(loop for i below (length hex) by 8
             collect `(when (/= (mem-read 32 (+ ,ea ,(floor i 2)) :be) ,(parse-integer hex :start i :end (+ i 8) :radix 16)) (setq ok 0)))
     (= ok 1)))

(defmacro message-is (f buf out text hex)
  `(progn ,@(loop for c across text for i from 0 collect `(mem-write 8 (+ ,buf ,i) ,(char-code c)))
          (,f ,buf ,(length text) ,out)
          (digest-is ,out ,hex)))

;; the kernel's text, which has a name of its own where the build found instructions for its steps
(defmacro kernel-text (name) (or (find-symbol (format nil "~A/TEXT" name) :lib) name))
(defmacro text-of (name &rest args) `(,(macroexpand-1 `(kernel-text ,name)) ,@args))

(defmacro as-its-text (kernel words a b buf)
  "whether KERNEL ends in the state that its text ends in, for random states and blocks"
  `(let ((ok 1))
     (declare (type u32 ok))
     (dotimes (n 192)
       (let ((ea (+ ,buf (logand n 15))) (blocks (mod n 6)))
         (declare (type u32 ea blocks))
         (dotimes (i ,words) (let ((x (run-random))) (declare (type u32 x)) (setf (aref ,a i) x (aref ,b i) x)))
         (dotimes (i (* 16 blocks)) (mem-write 32 (+ ea (* 4 i)) (run-random)))
         (,kernel ,a ea blocks)
         (text-of ,kernel ,b ea blocks)
         (dotimes (i ,words) (when (/= (aref ,a i) (aref ,b i)) (setq ok 0)))))
     (= ok 1)))

(defmacro each-length (f bytes buf out all hex)
  "whether the digests of the messages of 0 to 300 bytes, one behind the other, have the digest HEX"
  `(progn
     (dotimes (n 301)
       (let ((ea (+ ,buf (mod n 17))))
         (declare (type u32 ea))
         (run-fill ea n (logand n #xFF))
         (,f ea n (+ ,all (* n ,bytes)))))
     (,f ,all ,(* 301 bytes) ,out)
     (digest-is ,out ,hex)))

(defmacro in-pieces (init blocks h words buf tail hex)
  "whether 2 MiB at BUF in pieces of 16384, 1, 8191 and 8192 blocks, then the padding, have the digest HEX"
  `(progn
     (,init ,h)
     (,blocks ,h ,buf 16384)
     (,blocks ,h (+ ,buf #x100000) 1)
     (,blocks ,h (+ ,buf #x100040) 8191)
     (,blocks ,h (+ ,buf #x180000) 8192)
     (dotimes (i 64) (mem-write 8 (+ ,tail i) 0))
     (mem-write 8 ,tail #x80)
     (mem-write 32 (+ ,tail 60) #x1000000 :be)
     (,blocks ,h ,tail 1)
     (and ,@(loop for i below words collect `(= (aref ,h ,i) ,(parse-integer hex :start (* 8 i) :end (* 8 (+ i 1)) :radix 16))))))

(defun run-cpu-has-p (leaf reg x86 a64)
  "1 when this CPU has all the bits X86 of CPUID's LEAF in the register REG, or on A64 all the bits A64 of HOST-A64-FEATURES"
  (declare (type u32 leaf reg x86) (type u64 a64))
  (if (= 1 (host-cpuid-ok))
      (if (and (>= (the u32 (host-cpuid 0 0 0)) leaf) (= x86 (logand x86 (the u32 (host-cpuid leaf 0 reg))))) 1 0)
      (if (and (/= a64 0) (= a64 (logand a64 (host-a64-features)))) 1 0)))

(defmacro runs-the-hosts (kernel &rest has)
  "whether KERNEL goes the way of the host's instructions (define-kernel's NAME/WAY) where the CPU has them, which each of HAS
   says; true where the kit's C compiler takes none"
  `(or (= 0 (logand ,@has)) (= 0 (core::host-step-asm)) (= 1 (,(find-symbol (format nil "~A/WAY" kernel) (symbol-package kernel))))))

(define-entry main "main" ()
  (stage-reset)
  (let ((buf (stage-alloc #x200100)) (all (stage-alloc 16384)) (out (stage-alloc 64)) (tail (stage-alloc 64)))
    (declare (type u32 buf all out tail))
    ;; SHA (leaf 7) with SSSE3 and SSE4.1; bits 21 and 20 of HOST-A64-FEATURES, SHA2 and SHA1
    (run-check "a CPU with the instructions of a kernel runs them"
      (runs-the-hosts sha256-blocks (run-cpu-has-p 7 1 #x20000000 #x200000) (run-cpu-has-p 1 2 #x80200 #x200000))
      (runs-the-hosts sha1-blocks (run-cpu-has-p 7 1 #x20000000 #x100000) (run-cpu-has-p 1 2 #x80200 #x100000)))
    (run-check "sha256, the published vectors"
      (message-is sha256-message buf out "" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
      (message-is sha256-message buf out "abc" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
      (message-is sha256-message buf out "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
                  "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")
      (message-is sha256-message buf out "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"
                  "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1")
      (progn (dotimes (i 1000000) (mem-write 8 (+ buf i) #x61))
             (sha256-message buf 1000000 out)
             (digest-is out "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0")))
    (run-check "sha1, the published vectors"
      (message-is sha1-message buf out "" "da39a3ee5e6b4b0d3255bfef95601890afd80709")
      (message-is sha1-message buf out "abc" "a9993e364706816aba3e25717850c26c9cd0d89d")
      (message-is sha1-message buf out "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq" "84983e441c3bd26ebaae4aa1f95129e5e54670f1")
      (message-is sha1-message buf out "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"
                  "a49b2446a02c645bf419f995b67091253a04a259")
      (progn (dotimes (i 1000000) (mem-write 8 (+ buf i) #x61))
             (sha1-message buf 1000000 out)
             (digest-is out "34aa973cd4c4daa4f61eeb2bdbad27316534016f")))
    (run-check "sha256, each length from 0 to 300"
      (each-length sha256-message 32 buf out all "a4644b2f9375673f20018aa651093c50cd91a5a9102a367878fd1d7c943d9fb2"))
    (run-check "sha1, each length from 0 to 300"
      (each-length sha1-message 20 buf out all "0582d66858da59341dcca69377a1fdd0d5341414"))
    (run-check "sha256 as its text" (as-its-text sha256-blocks 8 *run-a* *run-b* buf))
    (run-check "sha1 as its text" (as-its-text sha1-blocks 5 *run-a1* *run-b1* buf))
    (run-fill buf #x200000 42)
    (run-check "sha256, 2 MiB in pieces"
      (in-pieces sha256-init sha256-blocks *run-a* 8 buf tail "00b90d0e52b9413027406b8762581c6adfe6d389c5ea6d9da0a77dbd27507320"))
    (run-check "sha1, 2 MiB in pieces"
      (in-pieces sha1-init sha1-blocks *run-a1* 5 buf tail "e69c3b485cd9343482ec63bfeb99726dc4b7f9c6"))
    (dotimes (i 16) (mem-write 8 (wrap 32 (+ #xFFFFFFF8 i)) (+ i 1)) (mem-write 8 (+ buf i 3) (+ i 1)))
    (run-check "16 bytes at once, and past the memory's top"
      (= (core::host-step-read (+ buf 3)) #x100F0E0D0C0B0A090807060504030201)
      (= (core::host-step-read #xFFFFFFF8) #x100F0E0D0C0B0A090807060504030201)))
  (if (> *run-fails* 0) 1 0))
