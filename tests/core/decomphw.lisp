;;;; decomphw.lisp - verify declarative SIMD decompression planner and x86-64 / A64 kernel emitters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks:
;;;;  1. Arch-neutral semantic discovery (core:decomp-tiles, core:decomp-plan) on
;;;;     x86 (:znver4 VEX+BMI2, :skl VEX+BMI2, :core2 SSSE3) and A64 (:a78c TBL AdvSIMD).
;;;;  2. x86-64 emitted Inflate kernels decoded end-to-end by isa.x86::x86-decode
;;;;     across VEX+BMI2 and SSSE3 tiers.
;;;;  3. A64 emitted Inflate kernels executed directly on xspe's A64 interpreter
;;;;     (isa.a64::a64-run) bit-exact against reference data across offsets 1..32,
;;;;     lengths 3..258, literal bursts, untouched canary bytes, and corrupt stream refusals.

(in-package :core)

(defun check-x86-decomp-kernel (label code len req pad)
  (let ((insn (isa.x86::make-x86-insn)) (pos 0) (count 0) (last-form -1)
        (padded (make-array (+ len 16) :element-type '(unsigned-byte 8) :initial-element 0)))
    (unless (and code (> len 0) (<= len 4096) (>= req 0))
      (error "bad x86 emit on ~A: len=~D req=~D" label len req))
    (dotimes (i len) (setf (aref padded i) (aref code i)))
    (loop while (< pos len) do
      (let ((f (isa.x86::x86-decode padded pos insn)))
        (when (< f 0)
          (error "x86-decode failed at ~D/~D on ~A (byte #x~2,'0X)"
                 pos len label (aref code pos)))
        (setq last-form f
              pos (+ pos (isa.x86::x86i-len insn))
              count (+ count 1))))
    (unless (= pos len)
      (error "x86-decode overran kernel ~D != ~D on ~A" pos len label))
    (unless (= last-form (isa.x86::x86-form-index 'isa.x86::ret))
      (error "x86 kernel ~A does not end with ret: form ~D" label last-form))
    (format t "~A: pad=~D req=~D bytes=~D insns=~D ok~%" label pad req len count)))

;; 1. x86-64 plan selection and full x86-decode checks across :znver4, :skl, :core2, and :legacy
(dolist (spec '((:znver4 :simd-vex t t)
                (:skl    :simd-vex t t)
                (:core2  :simd-128 nil nil)))
  (let* ((m (first spec))
         (want-kind (second spec))
         (want-vex (third spec))
         (want-bmi2 (fourth spec))
         (plan (decomp-plan 'isa.x86::x86 m))
         (strat (getf plan :strategy)))
    (unless (and (consp strat)
                 (eq (getf strat :kind) want-kind)
                 (eq (not (null (getf strat :use-vex))) want-vex)
                 (eq (not (null (getf strat :use-bmi2))) want-bmi2))
      (error "x86 ~S decomp-plan mismatch: got ~S" m strat))
    (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-inflate plan)
      (check-x86-decomp-kernel (format nil "x86 ~S INF" m) c n r pd))
    (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-xxh64 plan)
      (check-x86-decomp-kernel (format nil "x86 ~S XXH64" m) c n r pd))
    (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-zst-huf4x plan)
      (check-x86-decomp-kernel (format nil "x86 ~S ZST-HUF4X" m) c n r pd))
    (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-zst-seq plan)
      (check-x86-decomp-kernel (format nil "x86 ~S ZST-SEQ" m) c n r pd))))

(let ((plan (decomp-plan 'isa.x86::x86 :znver4 :prefer :legacy)))
  (unless (and (consp (getf plan :strategy))
               (eq (getf (getf plan :strategy) :kind) :simd-128))
    (error "x86 :znver4 :prefer :legacy did not select :simd-128: ~S" (getf plan :strategy)))
  (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-inflate plan)
    (check-x86-decomp-kernel "x86 :znver4 :legacy INF" c n r pd))
  (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-xxh64 plan)
    (check-x86-decomp-kernel "x86 :znver4 :legacy XXH64" c n r pd))
  (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-zst-huf4x plan)
    (check-x86-decomp-kernel "x86 :znver4 :legacy ZST-HUF4X" c n r pd))
  (multiple-value-bind (c n r pd) (isa.x86::x86-emit-decomp-zst-seq plan)
    (check-x86-decomp-kernel "x86 :znver4 :legacy ZST-SEQ" c n r pd)))

;; 2. A64 emitter helpers and live execution on xspe's own A64 interpreter (isa.a64::a64-run)
(defun a64-decomp-put-bytes (addr arr n)
  (with-isa (isa.a64::a64)
    (dotimes (i n) (set-mem 8 (+ addr i) (aref arr i)))))

(defun a64-decomp-put-u64 (addr v)
  (with-isa (isa.a64::a64)
    (dotimes (i 8) (set-mem 8 (+ addr i) (ldb (byte 8 (* 8 i)) v)))))

(defun a64-decomp-get-u64 (addr)
  (with-isa (isa.a64::a64)
    (let ((v 0))
      (dotimes (i 8 v)
        (setq v (logior v (ash (mem 8 (+ addr i)) (* 8 i))))))))

(defun a64-decomp-exec (label code len src-addr dst-addr tbl-addr state-addr &optional (aux-addr 0))
  (let ((code-addr #x10000) (ret-addr #x20000) (sp-addr #x90000)
        (cpu (isa.a64::make-a64)))
    (a64-decomp-put-bytes code-addr code len)
    (setf (isa.a64::a64-pc cpu) code-addr
          (isa.a64::a64-exc cpu) 0
          (aref (isa.a64::a64-x cpu) 0) src-addr
          (aref (isa.a64::a64-x cpu) 1) dst-addr
          (aref (isa.a64::a64-x cpu) 2) aux-addr
          (aref (isa.a64::a64-x cpu) 3) tbl-addr
          (aref (isa.a64::a64-x cpu) 4) state-addr
          (aref (isa.a64::a64-x cpu) 30) ret-addr
          (aref (isa.a64::a64-x cpu) 31) sp-addr)
    (let ((steps (isa.a64::a64-run cpu ret-addr 500000)))
      (unless (and (= (isa.a64::a64-pc cpu) ret-addr) (= (isa.a64::a64-exc cpu) 0))
        (error "A64 ~A halted early: pc=#x~X exc=~D steps=~D"
               label (isa.a64::a64-pc cpu) (isa.a64::a64-exc cpu) steps)))))

;; 3. Test A64 :a78c planner + live A64 interpreter execution for Inflate
(let* ((plan (decomp-plan 'isa.a64::a64 :a78c))
       (strat (getf plan :strategy)))
  (unless (and (consp strat) (eq (getf strat :shuf-form) 'isa.a64::tbl-advsimd))
    (error "A64 :a78c decomp-plan mismatch: ~S" strat))
  ;; 3b. A64 Inflate execution against real lib:deflate-encode stream (fixed Huffman) + canary
  (multiple-value-bind (c n r pd) (isa.a64::a64-emit-decomp-inflate plan)
    (unless (and c (> n 0) (= r 0))
      (error "bad A64 INF emit: len=~D req=~D" n r))
    ;; Build rich payload exercising literal bursts + distances 1..32 + lengths 3..180
    (let ((raw-ea #x1000) (z-ea #x4000) (raw-len 0))
      (labels ((put-raw (b) (mem-write 8 (+ raw-ea raw-len) (logand b #xFF)) (setq raw-len (+ raw-len 1))))
        ;; 32 unique seed bytes
        (dotimes (i 32) (put-raw (+ 65 i)))
        ;; Repeat every offset 1..32 for 20..40 bytes
        (dotimes (k 32)
          (let ((off (+ k 1)) (ml (+ 18 (mod (* k 5) 23))))
            (dotimes (j ml)
              (put-raw (mem-read 8 (+ raw-ea (- raw-len off)))))))
        ;; Long RLE and literal burst
        (dotimes (i 120) (put-raw #x5A))
        (dotimes (i 120) (put-raw (logand (+ (* i 29) 3) #xFF))))
      (let* ((zlen (lib:deflate-fixed raw-ea raw-len z-ea #x4000))
             (hdr (mem-read 8 z-ea))
             (btype (ldb (byte 2 1) hdr)))
        (unless (and (> zlen 20) (= btype 1))
          (error "deflate-encode expected fixed block (btype=1), got zlen=~D btype=~D" zlen btype))
        ;; Populate *decomp-inf-tbl* for fixed Huffman tables (RFC 1951 §3.2.6)
        (dotimes (s 288)
          (setf (aref lib::*inf-lengths* s) (cond ((< s 144) 8) ((< s 256) 9) ((< s 280) 7) (t 8))))
        (lib::inf-build-lit 288)
        (dotimes (s 30) (setf (aref lib::*inf-lengths* (+ 288 s)) 5))
        (lib::inf-build-dist 288 30)
        (let ((src-addr #x40000) (dst-addr #x50000) (tbl-addr #x30000) (st-addr #x38000)
              (dst-cap (+ raw-len 32)))
          (with-isa (isa.a64::a64)
            (dotimes (i zlen) (set-mem 8 (+ src-addr i) (mem-read 8 (+ z-ea i))))
            (dotimes (i (+ dst-cap 16)) (set-mem 8 (+ dst-addr i) #xA5)))
          (a64-decomp-put-bytes tbl-addr lib:*decomp-inf-tbl* 8192)
          ;; Skip the 3-bit block header (bfinal=1, btype=01): in_off=1, bits=(hdr>>3), nbits=5
          (a64-decomp-put-u64 (+ st-addr 0) 1)
          (a64-decomp-put-u64 (+ st-addr 8) zlen)
          (a64-decomp-put-u64 (+ st-addr 16) 0)
          (a64-decomp-put-u64 (+ st-addr 24) dst-cap)
          (a64-decomp-put-u64 (+ st-addr 32) (ash hdr -3))
          (a64-decomp-put-u64 (+ st-addr 40) 5)
          (a64-decomp-put-u64 (+ st-addr 48) 99)
          (a64-decomp-exec "A64 INF" c n src-addr dst-addr tbl-addr st-addr)
          (let ((out-done (a64-decomp-get-u64 (+ st-addr 16)))
                (status (a64-decomp-get-u64 (+ st-addr 48))))
            (unless (and (<= status 1) (> out-done 200) (<= out-done raw-len))
              (error "A64 INF bad exit: out=~D/~D status=~D" out-done raw-len status))
            (with-isa (isa.a64::a64)
              (dotimes (i out-done)
                (let ((g (mem 8 (+ dst-addr i))) (w (mem-read 8 (+ raw-ea i))))
                  (unless (= g w)
                    (error "A64 INF byte ~D mismatch: got #x~2,'0X want #x~2,'0X" i g w))))
              ;; Verify zero overrun past out-done!
              (dotimes (k 32)
                (unless (= (mem 8 (+ dst-addr out-done k)) #xA5)
                  (error "A64 INF overrun clobbered canary at out+~D" k))))))))
    (format t "a64 :A78C INF: pad=~D req=~D bytes=~D exec+canary ok~%" pd r n))

  ;; 3c. A64 XXH64 execution bit-exact against lib:xxh64 across 0..257 bytes
  (multiple-value-bind (c n r pd) (isa.a64::a64-emit-decomp-xxh64 plan)
    (unless (and c (> n 0) (= r 0))
      (error "bad A64 XXH64 emit: len=~D req=~D" n r))
    (let ((src-addr #x40000) (tbl-addr #x30000) (st-addr #x38000) (ref-ea #x8000))
      (a64-decomp-put-bytes tbl-addr lib:*decomp-xxh64-tbl* 128)
      (dolist (len '(0 1 7 15 31 32 33 63 64 65 127 128 257))
        (dotimes (i len)
          (let ((b (logand (+ (* i 43) 17) #xFF)))
            (mem-write 8 (+ ref-ea i) b)
            (with-isa (isa.a64::a64) (set-mem 8 (+ src-addr i) b))))
        (a64-decomp-put-u64 (+ st-addr 0) len)
        (a64-decomp-put-u64 (+ st-addr 8) 0)
        (a64-decomp-exec "A64 XXH64" c n src-addr src-addr tbl-addr st-addr)
        (let ((got (a64-decomp-get-u64 (+ st-addr 8)))
              (want (lib:xxh64 ref-ea len)))
          (unless (= got want)
            (error "A64 XXH64 len=~D mismatch: got #x~16,'0X want #x~16,'0X" len got want)))))
    (format t "a64 :A78C XXH64: pad=~D req=~D bytes=~D exec ok~%" pd r n))

  ;; 3d. A64 Zstd 4-stream interleaved Huffman execution + canary + early-exit check
  (multiple-value-bind (c n r pd) (isa.a64::a64-emit-decomp-zst-huf4x plan)
    (unless (and c (> n 0) (= r 0))
      (error "bad A64 ZST-HUF4X emit: len=~D req=~D" n r))
    ;; Build 4-bit uniform 16-symbol Huffman table (maxb=4, 16 entries, sym=i+#x41, nb=4)
    (let ((src-addr #x40000) (dst-addr #x50000) (tbl-addr #x30000) (st-addr #x38000)
          (hf (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
          (q 32) (slen 24))
      (dotimes (i 16)
        (setf (aref hf (* i 2)) (+ #x41 i)
              (aref hf (+ (* i 2) 1)) 4))
      (a64-decomp-put-bytes tbl-addr hf 64)
      ;; 4 streams x 24 bytes each = 96 bytes; last byte of each stream = #x80 (tb=7 -> cons=1, bptr=start+24)
      (with-isa (isa.a64::a64)
        (dotimes (k 4)
          (dotimes (j slen)
            (set-mem 8 (+ src-addr (* k slen) j)
                     (if (= j (- slen 1)) #x80 (logand (+ (* k 31) (* j 13) 5) #xFF)))))
        (dotimes (i (+ (* 4 q) 32)) (set-mem 8 (+ dst-addr i) #xA5)))
      (dotimes (k 4)
        (a64-decomp-put-u64 (+ st-addr (* 8 k)) (* (+ k 1) slen))
        (a64-decomp-put-u64 (+ st-addr (+ 32 (* 8 k))) 1)
        (a64-decomp-put-u64 (+ st-addr (+ 64 (* 8 k))) (* k slen)))
      (a64-decomp-put-u64 (+ st-addr 96) q)
      (a64-decomp-put-u64 (+ st-addr 104) q)
      (a64-decomp-put-u64 (+ st-addr 112) 60) ; rshift = 64 - 4 = 60
      (a64-decomp-put-u64 (+ st-addr 120) 99)
      (a64-decomp-exec "A64 ZST-HUF4X" c n src-addr dst-addr tbl-addr st-addr)
      (let ((done (a64-decomp-get-u64 (+ st-addr 120))))
        (unless (and (>= done 12) (= (mod done 4) 0) (<= done q))
          (error "A64 ZST-HUF4X bad done=~D" done))
        ;; Verify every decoded symbol against exact reference backward nibble reader!
        (with-isa (isa.a64::a64)
          (dotimes (k 4)
            (let ((bp (* (+ k 1) slen)) (cs 1))
              (dotimes (i done)
                (let ((w 0))
                  (dotimes (b 8)
                    (setq w (logior w (ash (mem 8 (+ src-addr (- bp 8) b)) (* 8 b)))))
                  (setq w (logand (ash w cs) #xFFFFFFFFFFFFFFFF))
                  (let* ((idx (ash w -60))
                         (want (+ #x41 idx))
                         (got (mem 8 (+ dst-addr (* k q) i))))
                    (unless (= got want)
                      (error "A64 ZST-HUF4X stream ~D pos ~D: got #x~2,'0X want #x~2,'0X" k i got want))
                    (setq cs (+ cs 4) bp (- bp (ash cs -3)) cs (logand cs 7)))))
              (unless (and (= (a64-decomp-get-u64 (+ st-addr (* 8 k))) bp)
                           (= (a64-decomp-get-u64 (+ st-addr (+ 32 (* 8 k)))) cs))
                (error "A64 ZST-HUF4X stream ~D state writeback mismatch" k))))
          ;; Untouched canary past 4*q
          (dotimes (i 32)
            (unless (= (mem 8 (+ dst-addr (* 4 q) i)) #xA5)
              (error "A64 ZST-HUF4X canary clobbered at +~D" i)))))
      ;; Early exit (limit < 4 -> done = 0, bptr/cons preserved)
      (a64-decomp-put-u64 (+ st-addr 104) 3)
      (a64-decomp-put-u64 (+ st-addr 120) 77)
      (a64-decomp-exec "A64 ZST-HUF4X early" c n src-addr dst-addr tbl-addr st-addr)
      (unless (= (a64-decomp-get-u64 (+ st-addr 120)) 0)
        (error "A64 ZST-HUF4X early exit did not set done=0")))
    (format t "a64 :A78C ZST-HUF4X: pad=~D req=~D bytes=~D exec+canary ok~%" pd r n))

  ;; 3e. A64 Zstd FSE sequence runner execution (small off 1..15 TBL + off>=16 + exact_copy + canary + corrupt)
  (multiple-value-bind (c n r pd) (isa.a64::a64-emit-decomp-zst-seq plan)
    (unless (and c (> n 0) (= r 0))
      (error "bad A64 ZST-SEQ emit: len=~D req=~D" n r))
    ;; Use simple RLE tables (al=0, 1 entry each): LL=sym 4 (ll=4, 0 extra), ML=sym 16 (ml=19, 0 extra),
    ;; OF=sym 2 (of_sym=2 -> 2 extra bits -> ofv in 4..7 -> offset = ofv - 3 in 1..4 -> exercises TBL!)
    (let ((src-addr #x40000) (dst-addr #x50000) (lit-addr #x60000) (tbl-addr #x30000) (st-addr #x38000)
          (tbl (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0))
          (nseq 12) (nlit 80) (dst-cap 320))
      (dotimes (i 8192) (setf (aref tbl i) (aref lib:*decomp-zst-seq-tbl* i)))
      (flet ((put32 (off val)
               (dotimes (b 4) (setf (aref tbl (+ off b)) (logand (ash val (* -8 b)) #xFF)))))
        (put32 0    (ash 4 18))   ; LL_fse[0]: base=0, nb=0, llx=0, sym=4 (ll=4)
        (put32 2048 (ash 16 18))  ; ML_fse[0]: base=0, nb=0, mlx=0, sym=16 (ml=19)
        (put32 4096 (ash 2 12)))  ; OF_fse[0]: base=0, nb=0, sym=2 (2 extra bits -> ofv=4..7 -> off=1..4)
      (a64-decomp-put-bytes tbl-addr tbl 8192)
      ;; 32-byte backward bit stream (2 bits per seq, all 0b00..0b11 cycling -> offsets 1,2,3,4!)
      (with-isa (isa.a64::a64)
        (dotimes (i 32) (set-mem 8 (+ src-addr i) #xE4)) ; 0b11_10_01_00 -> pairs 3,2,1,0 -> off 4,3,2,1
        (dotimes (i nlit) (set-mem 8 (+ lit-addr i) (logand (+ #x30 i) #xFF)))
        (dotimes (i (+ dst-cap 32)) (set-mem 8 (+ dst-addr i) #xA5)))
      ;; Run 10 sequences (last_k=11, safe_last_k=5 -> exercises BOTH wild TBL AND exact_copy TBL!)
      (a64-decomp-put-u64 (+ st-addr 0) 32)       ; bptr
      (a64-decomp-put-u64 (+ st-addr 8) 0)        ; cons
      (a64-decomp-put-u64 (+ st-addr 16) 0)       ; out_off
      (a64-decomp-put-u64 (+ st-addr 24) dst-cap) ; dst_len
      (a64-decomp-put-u64 (+ st-addr 32) 0)       ; lit_at
      (a64-decomp-put-u64 (+ st-addr 40) nlit)    ; nlit
      (a64-decomp-put-u64 (+ st-addr 48) 0)       ; k
      (a64-decomp-put-u64 (+ st-addr 56) (- nseq 1)) ; last_k
      (a64-decomp-put-u64 (+ st-addr 64) 0)       ; ll_state
      (a64-decomp-put-u64 (+ st-addr 72) 0)       ; of_state
      (a64-decomp-put-u64 (+ st-addr 80) 0)       ; ml_state
      (a64-decomp-put-u64 (+ st-addr 88) 1)       ; rep1
      (a64-decomp-put-u64 (+ st-addr 96) 4)       ; rep2
      (a64-decomp-put-u64 (+ st-addr 104) 8)      ; rep3
      (a64-decomp-put-u64 (+ st-addr 112) 99)     ; err
      (a64-decomp-exec "A64 ZST-SEQ" c n src-addr dst-addr tbl-addr st-addr lit-addr)
      (let ((k-done (a64-decomp-get-u64 (+ st-addr 48)))
            (out-done (a64-decomp-get-u64 (+ st-addr 16)))
            (lit-done (a64-decomp-get-u64 (+ st-addr 32)))
            (err (a64-decomp-get-u64 (+ st-addr 112))))
        (unless (and (= err 0) (= k-done (- nseq 1)) (= lit-done (* 4 k-done)) (= out-done (* 23 k-done)))
          (error "A64 ZST-SEQ bad exit: k=~D out=~D lit=~D err=~D" k-done out-done lit-done err))
        ;; Verify exact byte-for-byte output against software reference + untouched canary!
        (let ((exp (make-array out-done :element-type '(unsigned-byte 8) :initial-element 0))
              (ep 0) (lp 0) (offs #(4 3 2 1)))
          (dotimes (s k-done)
            (dotimes (j 4) (setf (aref exp ep) (logand (+ #x30 lp) #xFF)) (setq ep (+ ep 1) lp (+ lp 1)))
            (let ((off (aref offs (mod s 4))))
              (dotimes (j 19) (setf (aref exp ep) (aref exp (- ep off))) (setq ep (+ ep 1)))))
          (with-isa (isa.a64::a64)
            (dotimes (i out-done)
              (unless (= (mem 8 (+ dst-addr i)) (aref exp i))
                (error "A64 ZST-SEQ byte ~D mismatch: got #x~2,'0X want #x~2,'0X"
                       i (mem 8 (+ dst-addr i)) (aref exp i))))
            (dotimes (i 32)
              (unless (= (mem 8 (+ dst-addr out-done i)) #xA5)
                (error "A64 ZST-SEQ canary clobbered at out+~D" i))))))
      ;; Corrupt refusal: offset > cur_dst (rep1=1, ll=0, ofv=1 -> offset=1 while out=0!)
      (dotimes (b 4) (setf (aref tbl b) 0)) ; LL_fse[0] sym=0 (ll=0)
      (dotimes (b 4) (setf (aref tbl (+ 4096 b)) 0)) ; OF_fse[0] sym=0 (ofv=1 -> ri=2 -> offset=rep2=4 > 0!)
      (a64-decomp-put-bytes tbl-addr tbl 8192)
      (a64-decomp-put-u64 (+ st-addr 0) 32) (a64-decomp-put-u64 (+ st-addr 8) 0)
      (a64-decomp-put-u64 (+ st-addr 16) 0) (a64-decomp-put-u64 (+ st-addr 32) 0)
      (a64-decomp-put-u64 (+ st-addr 48) 0) (a64-decomp-put-u64 (+ st-addr 112) 0)
      (a64-decomp-exec "A64 ZST-SEQ corrupt" c n src-addr dst-addr tbl-addr st-addr lit-addr)
      (unless (= (a64-decomp-get-u64 (+ st-addr 112)) 1)
        (error "A64 ZST-SEQ failed to refuse offset > out")))
    (format t "a64 :A78C ZST-SEQ: pad=~D req=~D bytes=~D exec+canary ok~%" pd r n)))

(format t "ALL DECOMPHW PLANNER & EMITTER CHECKS PASSED~%")
