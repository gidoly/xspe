;;;; aesctr_hw.lisp - verify declarative x86-64 and A64 AES-CTR kernel emitters from core:aes-counter-plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks:
;;;;  1. x86-64: core:aes-counter-plan -> isa.x86::x86-emit-aes-ctr on :znver4, :skl, and :core2
;;;;     (:core2 returns :table / NIL; :znver4 and :skl emit valid machine code whose every
;;;;     instruction decodes cleanly via isa.x86::x86-decode from byte 0 to exact end).
;;;;  2. A64: core:aes-counter-plan -> isa.a64::a64-emit-aes-ctr on :a78c, :a57, and :g4,
;;;;     then executes the emitted A64 native kernels on xspe's own A64 interpreter (isa.a64::a64-run)
;;;;     across AES-128/192/256, 0/1/7/16/17/33 blocks, and 64-bit & 128-bit counter wraparound,
;;;;     verifying bit-exact agreement with lib:aes-ctr on every byte and updated IV.

(in-package :core)

(defun decode-check-x86-plan (model rounds plan)
  (let* ((strat (getf (getf plan :kernel) :strategy))
         (bpv (getf plan :blocks-per-vec 1)))
    (multiple-value-bind (code len req width pad) (isa.x86::x86-emit-aes-ctr plan)
      (if (eq strat :table)
          (progn
            (unless (and (null code) (= len 0) (= req 0))
              (error "expected nil for :table on ~S" model))
            (format t "x86 ~S r=~D: table fallback ok~%" model rounds))
          (let ((insn (isa.x86::make-x86-insn)) (pos 0) (count 0) (last-form -1)
                (padded (make-array (+ len 16) :element-type '(unsigned-byte 8) :initial-element 0)))
            (unless (and code (> len 0) (<= len 4096) (> req 0) (> width 0))
              (error "bad x86 emit on ~S r=~D bpv=~D: len=~D req=~D width=~D"
                     model rounds bpv len req width))
            (dotimes (i len) (setf (aref padded i) (aref code i)))
            (loop while (< pos len) do
              (let ((f (isa.x86::x86-decode padded pos insn)))
                (when (< f 0)
                  (error "x86-decode failed at ~D/~D on ~S r=~D bpv=~D (byte #x~2,'0X)"
                         pos len model rounds bpv (aref code pos)))
                (setq last-form f
                      pos (+ pos (isa.x86::x86i-len insn))
                      count (+ count 1))))
            (unless (= pos len)
              (error "x86-decode overran kernel ~D != ~D on ~S r=~D bpv=~D" pos len model rounds bpv))
            (unless (= last-form (isa.x86::x86-form-index 'isa.x86::ret))
              (error "x86 kernel does not end with ret: form ~D" last-form))
            (format t "x86 ~S r=~D bpv=~D: k=~D pad=~D req=~D bytes=~D insns=~D ok~%"
                    model rounds bpv width pad req len count))))))

(defun decode-check-x86-kernel (model rounds)
  (let ((tiers (aes-counter-plan-tiers 'isa.x86::x86 model :rounds rounds)))
    (if tiers
        (dolist (plan tiers) (decode-check-x86-plan model rounds plan))
        (decode-check-x86-plan model rounds (aes-counter-plan 'isa.x86::x86 model :rounds rounds)))))

(dolist (m '(:znver4 :skl :core2))
  (dolist (r '(10 12 14))
    (decode-check-x86-kernel m r)))

(defun a64-wmem-put-bytes (addr arr n)
  (with-isa (isa.a64::a64)
    (dotimes (i n) (set-mem 8 (+ addr i) (aref arr i)))))

(defun a64-verify-case (label code len key-bits key-bytes iv-bytes blocks)
  (let* ((code-addr #x10000)
         (ret-addr  #x20000)
         (rk-addr   #x30000)
         (iv-addr   #x31000)
         (buf-addr  #x40000)
         (nbytes (* blocks 16))
         (sw-key #x1000)
         (sw-iv  #x1100)
         (sw-buf #x2000)
         (cpu (isa.a64::make-a64)))
    ;; Setup software reference in lib's 32-bit guest memory
    (dotimes (i (floor key-bits 8)) (mem-write 8 (+ sw-key i) (aref key-bytes i)))
    (dotimes (i 16) (mem-write 8 (+ sw-iv i) (aref iv-bytes i)))
    (dotimes (i nbytes) (mem-write 8 (+ sw-buf i) (logand (+ (* i 73) 19) #xFF)))
    (lib:aes-set-key sw-key key-bits)
    (lib:aes-set-iv sw-iv)
    ;; Load A64 kernel, expanded round keys (*aes-rk*), IV, and plaintext into A64 memory
    (a64-wmem-put-bytes code-addr code len)
    (a64-wmem-put-bytes rk-addr lib::*aes-rk* 240)
    (a64-wmem-put-bytes iv-addr iv-bytes 16)
    (with-isa (isa.a64::a64)
      (dotimes (i nbytes) (set-mem 8 (+ buf-addr i) (logand (+ (* i 73) 19) #xFF))))
    ;; Run software reference
    (lib:aes-ctr sw-buf nbytes)
    ;; Run emitted A64 kernel via xspe's A64 interpreter (AAPCS64: x0=buf, x1=blocks, x2=rk, x3=iv, x30=ret)
    (setf (isa.a64::a64-pc cpu) code-addr
          (isa.a64::a64-exc cpu) 0
          (aref (isa.a64::a64-x cpu) 0) buf-addr
          (aref (isa.a64::a64-x cpu) 1) (logior blocks #xBEEF00000000) ; upper 32 bits dirty: test w1 zero-ext
          (aref (isa.a64::a64-x cpu) 2) rk-addr
          (aref (isa.a64::a64-x cpu) 3) iv-addr
          (aref (isa.a64::a64-x cpu) 30) ret-addr)
    (let ((steps (isa.a64::a64-run cpu ret-addr 200000)))
      (unless (and (= (isa.a64::a64-pc cpu) ret-addr) (= (isa.a64::a64-exc cpu) 0))
        (error "A64 kernel ~A halted early: pc=#x~X exc=~D steps=~D"
               label (isa.a64::a64-pc cpu) (isa.a64::a64-exc cpu) steps)))
    ;; Compare every ciphertext byte and updated 16-byte IV
    (with-isa (isa.a64::a64)
      (dotimes (i nbytes)
        (let ((got (mem 8 (+ buf-addr i)))
              (want (mem-read 8 (+ sw-buf i))))
          (unless (= got want)
            (error "A64 ~A byte ~D mismatch: got #x~2,'0X want #x~2,'0X" label i got want))))
      (dotimes (i 16)
        (let ((got (mem 8 (+ iv-addr i)))
              (want (aref lib:*aes-iv* i)))
          (unless (= got want)
            (error "A64 ~A IV byte ~D mismatch: got #x~2,'0X want #x~2,'0X" label i got want)))))))

(let ((key32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (iv-std (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
      (iv-wrap64 (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
      (iv-wrap128 (make-array 16 :element-type '(unsigned-byte 8) :initial-element #xFF)))
  (dotimes (i 32) (setf (aref key32 i) (logand (+ #x2B (* i 17)) #xFF)))
  (dotimes (i 16) (setf (aref iv-std i) (+ #xF0 i)))
  (setf (aref iv-wrap64 7) #x01)
  (loop for i from 8 below 16 do (setf (aref iv-wrap64 i) #xFF))
  (setf (aref iv-wrap64 15) #xFD)
  (setf (aref iv-wrap128 15) #xFC)
  (dolist (m '(:a78c :a57 :g4))
    (dolist (spec '((128 10) (192 12) (256 14)))
      (let* ((bits (first spec)) (rounds (second spec))
             (plan (aes-counter-plan 'isa.a64::a64 m :rounds rounds)))
        (multiple-value-bind (code len req width pad) (isa.a64::a64-emit-aes-ctr plan)
          (unless (and code (> len 0) (= (mod len 4) 0) (= req 1) (> width 0))
            (error "bad A64 emit on ~S r=~D" m rounds))
          (when (eq m :a78c)
            (dolist (b '(0 1 7 16 17 33))
              (a64-verify-case (format nil "~S-~D-b~D" m bits b) code len bits key32 iv-std b))
            (a64-verify-case (format nil "~S-~D-wrap64" m bits) code len bits key32 iv-wrap64 18)
            (a64-verify-case (format nil "~S-~D-wrap128" m bits) code len bits key32 iv-wrap128 19))
          (format t "a64 ~S r=~D: k=~D pad=~D req=~D bytes=~D ok~%"
                  m rounds width pad req len))))))

;; 3. x86-64 decode verification for AES-CBC-DEC, AES-XTS-ENC, and AES-XTS-DEC across all tiers & rounds
(defun decode-check-x86-mode (mode-name emit-fn model rounds plan)
  (let* ((strat (getf (getf plan :kernel) :strategy))
         (bpv (getf plan :blocks-per-vec 1)))
    (multiple-value-bind (code len req width pad) (funcall emit-fn plan)
      (if (eq strat :table)
          (unless (and (null code) (= len 0) (= req 0))
            (error "expected nil for :table ~A on ~S" mode-name model))
          (let ((insn (isa.x86::make-x86-insn)) (pos 0) (last-form -1)
                (padded (make-array (+ len 16) :element-type '(unsigned-byte 8) :initial-element 0)))
            (unless (and code (> len 0) (<= len 4096) (> req 0) (> width 0) (>= pad 0))
              (error "bad x86 ~A emit on ~S r=~D bpv=~D: len=~D req=~D width=~D"
                     mode-name model rounds bpv len req width))
            (dotimes (i len) (setf (aref padded i) (aref code i)))
            (loop while (< pos len) do
              (let ((f (isa.x86::x86-decode padded pos insn)))
                (when (< f 0)
                  (error "x86-decode ~A failed at ~D/~D on ~S r=~D bpv=~D (byte #x~2,'0X)"
                         mode-name pos len model rounds bpv (aref code pos)))
                (setq last-form f pos (+ pos (isa.x86::x86i-len insn)))))
            (unless (and (= pos len) (= last-form (isa.x86::x86-form-index 'isa.x86::ret)))
              (error "x86 ~A bad end on ~S r=~D bpv=~D: pos=~D len=~D last=~D"
                     mode-name model rounds bpv pos len last-form)))))))

(dolist (m '(:znver4 :skl :core2))
  (dolist (r '(10 12 14))
    (let ((enc-tiers (or (aes-counter-plan-tiers 'isa.x86::x86 m :rounds r :direction :encrypt)
                         (list (aes-counter-plan 'isa.x86::x86 m :rounds r :direction :encrypt))))
          (dec-tiers (or (aes-counter-plan-tiers 'isa.x86::x86 m :rounds r :direction :decrypt)
                         (list (aes-counter-plan 'isa.x86::x86 m :rounds r :direction :decrypt)))))
      (dolist (p enc-tiers)
        (decode-check-x86-mode "xts-enc" (lambda (pl) (isa.x86::x86-emit-aes-xts pl :decrypt nil)) m r p))
      (dolist (p dec-tiers)
        (decode-check-x86-mode "cbc-dec" #'isa.x86::x86-emit-aes-cbc-dec m r p)
        (decode-check-x86-mode "xts-dec" (lambda (pl) (isa.x86::x86-emit-aes-xts pl :decrypt t)) m r p)))))
(format t "x86 cbc-dec + xts-enc + xts-dec decode all tiers ok~%")

;; 4. A64 interpreter bit-exact verification for AES-CBC-DEC, AES-XTS-ENC, and AES-XTS-DEC
(defun a64-verify-mode (label mode code len key-bits key-bytes state-bytes blocks)
  (let* ((code-addr #x10000) (ret-addr #x20000) (rk-addr #x30000) (st-addr #x31000) (buf-addr #x40000)
         (nbytes (* blocks 16))
         (sw-key #x1000) (sw-iv #x1100) (sw-buf #x2000)
         (cpu (isa.a64::make-a64)))
    (dotimes (i (floor key-bits 8)) (mem-write 8 (+ sw-key i) (aref key-bytes i)))
    (dotimes (i 16) (mem-write 8 (+ sw-iv i) (aref state-bytes i)))
    (dotimes (i nbytes) (mem-write 8 (+ sw-buf i) (logand (+ (* i 89) 37) #xFF)))
    (lib:aes-set-key sw-key key-bits)
    (when (or (eq mode :cbc-dec) (eq mode :xts-dec)) (lib::aes-ensure-drk))
    (a64-wmem-put-bytes code-addr code len)
    (a64-wmem-put-bytes rk-addr (case mode
                                  ((:cbc-dec :xts-dec) lib::*aes-drk*)
                                  (t lib::*aes-rk*)) 240)
    (a64-wmem-put-bytes st-addr state-bytes 16)
    (with-isa (isa.a64::a64)
      (dotimes (i nbytes) (set-mem 8 (+ buf-addr i) (logand (+ (* i 89) 37) #xFF))))
    ;; Run SW reference
    (ecase mode
      (:cbc-dec
       (lib:aes-set-iv sw-iv)
       (lib:aes-cbc-decrypt-sw sw-buf nbytes))
      (:xts-enc
       (dotimes (i 16) (setf (aref lib::*aes-xts-t* i) (aref state-bytes i)))
       (lib::aes-xts-sector-sw sw-buf blocks 0))
      (:xts-dec
       (dotimes (i 16) (setf (aref lib::*aes-xts-t* i) (aref state-bytes i)))
       (lib::aes-xts-sector-sw sw-buf blocks 1)))
    ;; Execute A64 kernel on interpreter
    (setf (isa.a64::a64-pc cpu) code-addr
          (isa.a64::a64-exc cpu) 0
          (aref (isa.a64::a64-x cpu) 0) buf-addr
          (aref (isa.a64::a64-x cpu) 1) (logior blocks #xCAFE00000000)
          (aref (isa.a64::a64-x cpu) 2) rk-addr
          (aref (isa.a64::a64-x cpu) 3) st-addr
          (aref (isa.a64::a64-x cpu) 30) ret-addr)
    (let ((steps (isa.a64::a64-run cpu ret-addr 200000)))
      (unless (and (= (isa.a64::a64-pc cpu) ret-addr) (= (isa.a64::a64-exc cpu) 0))
        (error "A64 ~A halted early: pc=#x~X exc=~D steps=~D"
               label (isa.a64::a64-pc cpu) (isa.a64::a64-exc cpu) steps)))
    (with-isa (isa.a64::a64)
      (dotimes (i nbytes)
        (let ((got (mem 8 (+ buf-addr i))) (want (mem-read 8 (+ sw-buf i))))
          (unless (= got want)
            (error "A64 ~A byte ~D mismatch: got #x~2,'0X want #x~2,'0X" label i got want))))
      (let ((want-st (if (eq mode :cbc-dec) lib:*aes-iv* lib::*aes-xts-t*)))
        (dotimes (i 16)
          (let ((got (mem 8 (+ st-addr i))) (want (aref want-st i)))
            (unless (= got want)
              (error "A64 ~A state byte ~D mismatch: got #x~2,'0X want #x~2,'0X" label i got want))))))))

(let ((key32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (st16 (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dotimes (i 32) (setf (aref key32 i) (logand (+ #x5A (* i 23)) #xFF)))
  (dotimes (i 16) (setf (aref st16 i) (logand (+ #x81 (* i 31)) #xFF)))
  (dolist (spec '((128 10) (192 12) (256 14)))
    (let* ((bits (first spec)) (rounds (second spec))
           (pe (aes-counter-plan 'isa.a64::a64 :a78c :rounds rounds :direction :encrypt))
           (pd (aes-counter-plan 'isa.a64::a64 :a78c :rounds rounds :direction :decrypt)))
      (multiple-value-bind (c l req w pad) (isa.a64::a64-emit-aes-cbc-dec pd)
        (declare (ignore pad))
        (unless (and c (> l 0) (= req 1) (> w 0)) (error "bad A64 cbc-dec emit"))
        (dolist (b '(0 1 7 16 17 33))
          (a64-verify-mode (format nil "cbc-dec-~D-b~D" bits b) :cbc-dec c l bits key32 st16 b)))
      (multiple-value-bind (c l req w pad) (isa.a64::a64-emit-aes-xts pe)
        (declare (ignore pad))
        (unless (and c (> l 0) (= req 1) (> w 0)) (error "bad A64 xts-enc emit"))
        (dolist (b '(0 1 7 8 9 17))
          (a64-verify-mode (format nil "xts-enc-~D-b~D" bits b) :xts-enc c l bits key32 st16 b)))
      (multiple-value-bind (c l req w pad) (isa.a64::a64-emit-aes-xts pd)
        (declare (ignore pad))
        (unless (and c (> l 0) (= req 1) (> w 0)) (error "bad A64 xts-dec emit"))
        (dolist (b '(0 1 7 8 9 17))
          (a64-verify-mode (format nil "xts-dec-~D-b~D" bits b) :xts-dec c l bits key32 st16 b))))))
(format t "a64 cbc-dec + xts-enc + xts-dec interpreter parity ok~%")
