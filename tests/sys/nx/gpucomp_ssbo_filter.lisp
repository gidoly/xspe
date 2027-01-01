;;;; gpucomp_ssbo_filter.lisp - verify declarative CB global-pointer tracking (core:grv -> progs -> gpucomp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defvar *ssbo-vas* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *ssbo-szs* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *ssbo-cnt* 0)

(defun record-ssbo (gva sz)
  (declare (type (unsigned-byte 64) gva sz))
  (when (< *ssbo-cnt* 32)
    (setf (aref *ssbo-vas* *ssbo-cnt*) gva
          (aref *ssbo-szs* *ssbo-cnt*) sz)
    (setq *ssbo-cnt* (+ *ssbo-cnt* 1)))
  nil)

(defun gput32 (gva val)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) val))
  (wmem-write 32 (ldb (byte 39 0) (gmmu-translate gva)) val))

(defun check= (label got want)
  (unless (= got want)
    (error "~A: expected #x~X (~D), got #x~X (~D)" label want want got got)))

(defun run-grv-tracking-tests ()
  ;; 1. Static CB loads via grvxl-storage-word, grvxl-array-at-cbank, and raw cbank
  ;;    feeding grvxl-window-load64 / store64 / atomic64 with address arithmetic.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (c2 (core:grv "const" :imm 2))
         (tid (core:grv "local-id" :imm 0))
         (off (core:grv "shl" tid c2))
         ;; c[1][4..5] via grvxl-storage-word (bank 1 -> first=2, size=3)
         (lo1 (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) (core:grv "const" :imm 4)))
         (hi1 (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) (core:grv "const" :imm 5)))
         (alo1 (core:grv "add" lo1 off))
         ;; c[7][0..1] via grvxl-array-at-cbank (bank 7, word 0 -> idx = (7 << 10) | 0)
         (lo7 (core:grvxl-array-at-cbank 8 10 #x3FF 1024 (core:grv "const" :imm (logior (ash 7 10) 0))))
         (hi7 (core:grvxl-array-at-cbank 8 10 #x3FF 1024 (core:grv "const" :imm (logior (ash 7 10) 1))))
         ;; c[7][2..3] via raw cbank node
         (lo7b (core:grv "cbank" (core:grv "const" :imm 2) :imm 7))
         (hi7b (core:grv "cbank" (core:grv "const" :imm 3) :imm 7))
         ;; c[7][4..5] via raw cbank node (will hold misaligned pointer in runtime test)
         (lo7c (core:grv "cbank" (core:grv "const" :imm 4) :imm 7))
         (hi7c (core:grv "cbank" (core:grv "const" :imm 5) :imm 7))
         ;; c[0][#x44..#x45] explicit descriptor load (bank 0 must NOT enter c[1..7] list or set dynamic)
         (lo0 (core:grvxl-storage-word (core:grv "const" :imm 0) (core:grv "const" :imm 1) (core:grv "const" :imm #x44)))
         (hi0 (core:grvxl-storage-word (core:grv "const" :imm 0) (core:grv "const" :imm 1) (core:grv "const" :imm #x45)))
         ;; Unrelated c[1][0..1] float constant load (never feeds window op -> must NOT be recorded!)
         (unused-f1 (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) (core:grv "const" :imm 0)))
         (mem (core:grv "const" :imm 0)))
    (declare (ignore unused-f1))
    (core:grvxl-window-load64 alo1 hi1 c0)
    (core:grvxl-window-store64 mem 0 lo7 hi7 c0 c2)
    (core:grvxl-window-atomic64 mem 0 0 lo7b hi7b c0 c2)
    (core:grvxl-window-load64 lo7c hi7c c0)
    (core:grvxl-window-load64 lo0 hi0 c0)
    (check= "grv static dynamic" (core:grvxl-win-cb-dynamic) 0)
    (check= "grv static count" (core:grvxl-win-cb-count) 4)
    (check= "grv slot[0] c[1][4]" (core:grvxl-win-cb-slot 0) (logior (ash 1 16) 4))
    (check= "grv slot[1] c[7][0]" (core:grvxl-win-cb-slot 1) (logior (ash 7 16) 0))
    (check= "grv slot[2] c[7][2]" (core:grvxl-win-cb-slot 2) (logior (ash 7 16) 2))
    (check= "grv slot[3] c[7][4]" (core:grvxl-win-cb-slot 3) (logior (ash 7 16) 4))

    ;; 1b. grv-reset (called by grv-expand-graph / grv-p-coalesce-gammas) preserves win-cb-*,
    ;;     while grvxl-win-cb-reset clears them.
    (core:grv-reset)
    (check= "grv-reset preserves dynamic" (core:grvxl-win-cb-dynamic) 0)
    (check= "grv-reset preserves count" (core:grvxl-win-cb-count) 4)
    (check= "grv-reset preserves slot[0]" (core:grvxl-win-cb-slot 0) (logior (ash 1 16) 4))
    (core:grvxl-win-cb-reset)
    (check= "grvxl-win-cb-reset clears count" (core:grvxl-win-cb-count) 0)
    (check= "grvxl-win-cb-reset clears dynamic" (core:grvxl-win-cb-dynamic) 0))

  ;; 2. Dynamic CB index must set dynamic == 1 (and grv-reset preserves dynamic == 1).
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (tid (core:grv "local-id" :imm 0))
         (dyn-lo (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) tid)))
    (core:grvxl-window-load64 dyn-lo c0 c0)
    (check= "grv dynamic CB index" (core:grvxl-win-cb-dynamic) 1)
    (core:grv-reset)
    (check= "grv-reset preserves dynamic=1" (core:grvxl-win-cb-dynamic) 1))

  ;; 3. Untraceable pointer (e.g. non-CB source) must set dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (tid (core:grv "local-id" :imm 0)))
    (core:grvxl-window-load64 tid c0 c0)
    (check= "grv untraceable ptr" (core:grvxl-win-cb-dynamic) 1))

  ;; 4. add(untraceable_phi, cb_stride) with non-const untraceable hi must set dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (phi-lo (core:grv "local-id" :imm 0))
         (phi-hi (core:grv "local-id" :imm 1))
         (cb-stride (core:grv "cbank" (core:grv "const" :imm 2) :imm 1))
         (lo (core:grv "add" phi-lo cb-stride)))
    (core:grvxl-window-load64 lo phi-hi c0)
    (check= "grv add(phi,cb_stride) non-const hi" (core:grvxl-win-cb-dynamic) 1))

  ;; 5. Partial select(cond, cb_lo, untraceable_phi) must set dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (tid (core:grv "local-id" :imm 0))
         (cond (core:grv "ne" tid c0))
         (cb-lo (core:grv "cbank" (core:grv "const" :imm 0) :imm 1))
         (cb-hi (core:grv "cbank" (core:grv "const" :imm 1) :imm 1))
         (sel-lo (core:grv "select" cond cb-lo tid)))
    (core:grvxl-window-load64 sel-lo cb-hi c0)
    (check= "grv partial select dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 6. select(cond, cb(1,0), cb(1,4)) with hi = select(cond, cb(1,1), const 0)
  ;;    lacks a matching hi pair for cb(1,4) -> must fail closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (tid (core:grv "local-id" :imm 0))
         (cond (core:grv "ne" tid c0))
         (lo-a (core:grv "cbank" (core:grv "const" :imm 0) :imm 1))
         (hi-a (core:grv "cbank" (core:grv "const" :imm 1) :imm 1))
         (lo-b (core:grv "cbank" (core:grv "const" :imm 4) :imm 1))
         (sel-lo (core:grv "select" cond lo-a lo-b))
         (sel-hi (core:grv "select" cond hi-a c0)))
    (core:grvxl-window-load64 sel-lo sel-hi c0)
    (check= "grv unpaired mixed select dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 6b. select(cond, cb(1,0), cb(1,4)) with fully paired hi = select(cond, cb(1,1), cb(1,5)) records BOTH arms.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (tid (core:grv "local-id" :imm 0))
         (cond (core:grv "ne" tid c0))
         (lo-a (core:grv "cbank" (core:grv "const" :imm 0) :imm 1))
         (hi-a (core:grv "cbank" (core:grv "const" :imm 1) :imm 1))
         (lo-b (core:grv "cbank" (core:grv "const" :imm 4) :imm 1))
         (hi-b (core:grv "cbank" (core:grv "const" :imm 5) :imm 1))
         (sel-lo (core:grv "select" cond lo-a lo-b))
         (sel-hi (core:grv "select" cond hi-a hi-b)))
    (core:grvxl-window-load64 sel-lo sel-hi c0)
    (check= "grv paired select dynamic" (core:grvxl-win-cb-dynamic) 0)
    (check= "grv paired select count" (core:grvxl-win-cb-count) 2)
    (check= "grv paired select[0]" (core:grvxl-win-cb-slot 0) (logior (ash 1 16) 0))
    (check= "grv paired select[1]" (core:grvxl-win-cb-slot 1) (logior (ash 1 16) 4)))

  ;; 6c. Carry-in-hi add(c[1][1], select(ult(...), 1, 0)) with untraceable lo phi + mismatched cb_stride
  ;;     must NEVER bypass (lo, hi) pair matching -> fails closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (c1 (core:grv "const" :imm 1))
         (phi-lo (core:grv "local-id" :imm 0))
         (cb-stride (core:grv "cbank" (core:grv "const" :imm 2) :imm 1))
         (hi-base (core:grv "cbank" (core:grv "const" :imm 1) :imm 1))
         (lo (core:grv "add" phi-lo cb-stride))
         (carry (core:grv "select" (core:grv "ult" lo phi-lo) c1 c0))
         (hi (core:grv "add" hi-base carry)))
    (core:grvxl-window-load64 lo hi c0)
    (check= "grv carry-in-hi untraceable lo phi dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 6d. Valid 64-bit carry add(c[1][1], select(ult(add(c[1][0], tid), c[1][0]), 1, 0)) pairs c[1][0..1].
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (c1 (core:grv "const" :imm 1))
         (tid (core:grv "local-id" :imm 0))
         (lo-base (core:grv "cbank" (core:grv "const" :imm 0) :imm 1))
         (hi-base (core:grv "cbank" (core:grv "const" :imm 1) :imm 1))
         (lo (core:grv "add" lo-base tid))
         (carry (core:grv "select" (core:grv "ult" lo lo-base) c1 c0))
         (hi (core:grv "add" hi-base carry)))
    (core:grvxl-window-load64 lo hi c0)
    (check= "grv valid carry dynamic" (core:grvxl-win-cb-dynamic) 0)
    (check= "grv valid carry count" (core:grvxl-win-cb-count) 1)
    (check= "grv valid carry slot[0]" (core:grvxl-win-cb-slot 0) (logior (ash 1 16) 0)))

  ;; 6e. Unpaired hi = const 0 packs bit 31 (#x80000000); unpaired hi = const non-zero fails closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (c1 (core:grv "const" :imm 1))
         (lo (core:grv "cbank" (core:grv "const" :imm 6) :imm 1)))
    (core:grvxl-window-load64 lo c0 c0)
    (check= "grv unpaired hi=0 dynamic" (core:grvxl-win-cb-dynamic) 0)
    (check= "grv unpaired hi=0 count" (core:grvxl-win-cb-count) 1)
    (check= "grv unpaired hi=0 bit31" (core:grvxl-win-cb-slot 0) (logior #x80000000 (ash 1 16) 6))
    (core:grvxl-window-load64 lo c1 c0)
    (check= "grv unpaired hi=1 dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 7. > 32-node arithmetic chain overflow must fail closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (cb-lo (core:grv "cbank" (core:grv "const" :imm 0) :imm 1))
         (cur cb-lo))
    (dotimes (i 34)
      (setq cur (core:grv "add" cur (core:grv "const" :imm (+ i 1)))))
    (core:grvxl-window-load64 cur c0 c0)
    (check= "grv >32-node chain overflow" (core:grvxl-win-cb-dynamic) 1))

  ;; 7b. > 512 tagged CB loads must fail closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let ((first (core:grv "const" :imm 2))
        (size (core:grv "const" :imm 3)))
    (dotimes (i 513)
      (core:grvxl-storage-word first size (core:grv "const" :imm i)))
    (check= "grv >512 tags dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 7c. > 16 tracked CB slots must fail closed to dynamic == 1.
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let ((c0 (core:grv "const" :imm 0)))
    (dotimes (i 17)
      (let ((lo (core:grv "cbank" (core:grv "const" :imm (* 2 i)) :imm 1))
            (hi (core:grv "cbank" (core:grv "const" :imm (+ (* 2 i) 1)) :imm 1)))
        (core:grvxl-window-load64 lo hi c0)))
    (check= "grv >16 slots dynamic" (core:grvxl-win-cb-dynamic) 1))

  ;; 8. progs-prestore defaults win-cb-dynamic to 1 (safe fallback until disk cache serializes win-cb),
  ;;    and progs-adopt-hash preserves win-cb-* across cross-VA adoption.
  (present:progs-reset)
  (let* ((stage (gfx-code shade-stage compute))
         (pidx (present:progs-prestore stage 99 #x9999 64 99 0 16))
         (sidx (present:progs-store #x60000 0 stage 77 #x7777 #x60000 64 77 0 16)))
    (check= "progs-prestore win-cb-dynamic" (present:progs-win-cb-dynamic pidx) 1)
    (present:progs-set-win-cb sidx 2 0)
    (present:progs-set-win-cb-slot sidx 0 (logior (ash 1 16) 4))
    (present:progs-set-win-cb-slot sidx 1 (logior #x80000000 (ash 1 16) 6))
    (let ((didx (present:progs-adopt-hash sidx #x70000 0 stage 77 #x70000 64)))
      (assert (/= didx sidx))
      (check= "progs-adopt-hash win-cb-dynamic" (present:progs-win-cb-dynamic didx) 0)
      (check= "progs-adopt-hash win-cb-count" (present:progs-win-cb-count didx) 2)
      (check= "progs-adopt-hash slot[0]" (present:progs-win-cb-slot didx 0) (logior (ash 1 16) 4))
      (check= "progs-adopt-hash slot[1]" (present:progs-win-cb-slot didx 1) (logior #x80000000 (ash 1 16) 6)))))

(defun run-ssbo-filter-test ()
  (run-grv-tracking-tests)

  ;; Re-run static graph to populate core:grvxl-win-cb-* for progs copy
  (core:grvxl-win-cb-reset)
  (core:grv-reset)
  (let* ((c0 (core:grv "const" :imm 0))
         (lo1 (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) (core:grv "const" :imm 4)))
         (hi1 (core:grvxl-storage-word (core:grv "const" :imm 2) (core:grv "const" :imm 3) (core:grv "const" :imm 5)))
         ;; Unpaired hi = const 0 in c[1][6] (c[1][7] holds #xDEADBEEF garbage)
         (lo1b (core:grv "cbank" (core:grv "const" :imm 6) :imm 1))
         (lo7a (core:grv "cbank" (core:grv "const" :imm 0) :imm 7))
         (hi7a (core:grv "cbank" (core:grv "const" :imm 1) :imm 7))
         (lo7b (core:grv "cbank" (core:grv "const" :imm 2) :imm 7))
         (hi7b (core:grv "cbank" (core:grv "const" :imm 3) :imm 7))
         (lo7c (core:grv "cbank" (core:grv "const" :imm 4) :imm 7))
         (hi7c (core:grv "cbank" (core:grv "const" :imm 5) :imm 7)))
    (core:grvxl-window-load64 lo1 hi1 c0)
    (core:grvxl-window-load64 lo1b c0 c0)
    (core:grvxl-window-load64 lo7a hi7a c0)
    (core:grvxl-window-load64 lo7b hi7b c0)
    (core:grvxl-window-load64 lo7c hi7c c0))

  (maxwell-reset)
  (gmmu-reset)
  (present:progs-reset)

  (let* ((cb0-va #x10000000)
         (cb1-va #x10010000)
         (cb7-va #x10020000)
         (c0-desc1-va #x00200000)
         (c0-desc2-va #x00300000)
         (hle-lo-va #x12340000)      ; hi == 0 NVN HLE pointer in tracked c[1][4..5]
         (hle-hi0-va #x12350000)     ; unpaired hi == const 0 pointer in c[1][6], c[1][7] == #xDEADBEEF
         (f1-va #x3F800000)          ; hi == 0 float 1.0f in untracked c[1][0..1]
         (fneg0-va #x80000000)       ; hi == 0 float -0.0f in untracked c[1][2..3]
         (hi1-va #x11406A000)        ; hi == 1 in tracked c[7][0..1]
         (hiff-va #xFF20000000)      ; hi == #xFF in tracked c[7][2..3]
         (misalign-va #x12340002)    ; misaligned lo in tracked c[7][4..5]
         (stage (gfx-code shade-stage compute))
         (idx-static (present:progs-store #x40000 0 stage 1 #x111 #x40000 64 1 0 16))
         (idx-dyn    (present:progs-store #x50000 0 stage 2 #x222 #x50000 64 2 0 16)))

    ;; Copy static grv tracking into idx-static
    (let ((wcn (core:grvxl-win-cb-count))
          (wcd (core:grvxl-win-cb-dynamic)))
      (present:progs-set-win-cb idx-static wcn wcd)
      (dotimes (k wcn)
        (present:progs-set-win-cb-slot idx-static k (core:grvxl-win-cb-slot k))))
    ;; Mark idx-dyn as dynamic fallback
    (present:progs-set-win-cb idx-dyn 0 1)

    ;; Map CBs and all target regions in GMMU
    (gmmu-map cb0-va #x10000000 #x1000 0)
    (gmmu-map cb1-va #x10010000 #x1000 0)
    (gmmu-map cb7-va #x10020000 #x1000 0)
    (gmmu-map c0-desc1-va #x10030000 #x2000 0)
    (gmmu-map c0-desc2-va #x10040000 #x2000 0)
    (gmmu-map hle-lo-va   #x10050000 #x3000 0)
    (gmmu-map hle-hi0-va  #x10058000 #x2000 0)
    (gmmu-map f1-va       #x10060000 #x10000 0)
    (gmmu-map fneg0-va    #x10070000 #x10000 0)
    (gmmu-map hi1-va      #x10080000 #x4000 0)
    (gmmu-map hiff-va     #x10090000 #x2000 0)

    ;; Confirm bogus float-constant addresses really are mapped & valid VAs
    (assert (/= (isel:mxgfx-valid-va-p f1-va) 0))
    (assert (/= (gmmu-translate f1-va) 0))
    (assert (/= (isel:mxgfx-valid-va-p fneg0-va) 0))
    (assert (/= (gmmu-translate fneg0-va) 0))

    ;; Zero c[0], c[1], c[7]
    (dotimes (w 1024)
      (gput32 (+ cb0-va (* 4 w)) 0)
      (gput32 (+ cb1-va (* 4 w)) 0)
      (gput32 (+ cb7-va (* 4 w)) 0))

    ;; Explicit NVN compute SSBO descriptors in c[0] at #x44 and #xC4 (both hi == 0)
    (gput32 (+ cb0-va (* 4 #x44)) c0-desc1-va)
    (gput32 (+ cb0-va (* 4 (+ #x44 1))) 0)
    (gput32 (+ cb0-va (* 4 (+ #x44 2))) #x1234)
    (gput32 (+ cb0-va (* 4 #xC4)) c0-desc2-va)
    (gput32 (+ cb0-va (* 4 (+ #xC4 1))) 0)
    (gput32 (+ cb0-va (* 4 (+ #xC4 2))) #x5678)

    ;; c[1]: untracked float constants at words 0..3, tracked hi==0 HLE pointer at words 4..5,
    ;;       unpaired hi==const 0 pointer at word 6 with #xDEADBEEF garbage at word 7.
    (gput32 (+ cb1-va 0) f1-va)
    (gput32 (+ cb1-va 4) 0)
    (gput32 (+ cb1-va 8) fneg0-va)
    (gput32 (+ cb1-va 12) 0)
    (gput32 (+ cb1-va 16) hle-lo-va)
    (gput32 (+ cb1-va 20) 0)
    (gput32 (+ cb1-va 24) hle-hi0-va)
    (gput32 (+ cb1-va 28) #xDEADBEEF)

    ;; c[7]: tracked hi==1 at words 0..1, tracked hi==#xFF at words 2..3, misaligned lo at words 4..5
    (gput32 (+ cb7-va 0) (ldb (byte 32 0) hi1-va))
    (gput32 (+ cb7-va 4) (ash hi1-va -32))
    (gput32 (+ cb7-va 8) (ldb (byte 32 0) hiff-va))
    (gput32 (+ cb7-va 12) (ash hiff-va -32))
    (gput32 (+ cb7-va 16) misalign-va)
    (gput32 (+ cb7-va 20) 0)

    ;; Bind c[0], c[1], c[7] in compute launch state
    (setq *mx-launch-cb-on* (logior 1 (ash 1 1) (ash 1 7)))
    (setf (aref *mx-launch-cb-addr* 0) cb0-va (aref *mx-launch-cb-size* 0) #x1000
          (aref *mx-launch-cb-addr* 1) cb1-va (aref *mx-launch-cb-size* 1) #x1000
          (aref *mx-launch-cb-addr* 7) cb7-va (aref *mx-launch-cb-size* 7) #x1000)

    ;; (a)+(b)+(c)+(e)+(f): Static tracked path collects c[0] #x44/#xC4 + c[1][4] (hi==0) +
    ;; c[1][6] (unpaired hi==const 0 ignoring #xDEADBEEF in c[1][7]) + c[7][0] (hi==1) + c[7][2] (hi==#xFF),
    ;; and ignores untracked c[1][0..3] float constants AND misaligned c[7][4]!
    (setq *ssbo-cnt* 0)
    (mx-comp-collect-ssbos record-ssbo idx-static)
    (check= "static collected count" *ssbo-cnt* 6)
    (check= "static[0] c[0] #x44 va" (aref *ssbo-vas* 0) c0-desc1-va)
    (check= "static[0] c[0] #x44 sz" (aref *ssbo-szs* 0) #x1234)
    (check= "static[1] c[0] #xC4 va" (aref *ssbo-vas* 1) c0-desc2-va)
    (check= "static[1] c[0] #xC4 sz" (aref *ssbo-szs* 1) #x5678)
    (check= "static[2] c[1][4] hi==0 va" (aref *ssbo-vas* 2) hle-lo-va)
    (check= "static[2] c[1][4] hi==0 sz" (aref *ssbo-szs* 2) #x3000)
    (check= "static[3] c[1][6] unpaired hi==0 va" (aref *ssbo-vas* 3) hle-hi0-va)
    (check= "static[3] c[1][6] unpaired hi==0 sz" (aref *ssbo-szs* 3) #x2000)
    (check= "static[4] c[7][0] hi==1 va" (aref *ssbo-vas* 4) hi1-va)
    (check= "static[4] c[7][0] hi==1 sz" (aref *ssbo-szs* 4) #x4000)
    (check= "static[5] c[7][2] hi==#xFF va" (aref *ssbo-vas* 5) hiff-va)
    (check= "static[5] c[7][2] hi==#xFF sz" (aref *ssbo-szs* 5) #x2000)

    ;; (d): Dynamic fallback path scans all bound c[1..7] qwords with (< hi #x100)
    (setq *ssbo-cnt* 0)
    (mx-comp-collect-ssbos record-ssbo idx-dyn)
    (check= "dynamic fallback count" *ssbo-cnt* 7)
    (check= "dynamic[2] f1-va scanned" (aref *ssbo-vas* 2) f1-va)
    (check= "dynamic[3] fneg0-va scanned" (aref *ssbo-vas* 3) fneg0-va)
    (check= "dynamic[4] hle-lo-va scanned" (aref *ssbo-vas* 4) hle-lo-va)
    (check= "dynamic[5] hi1-va scanned" (aref *ssbo-vas* 5) hi1-va)
    (check= "dynamic[6] hiff-va scanned" (aref *ssbo-vas* 6) hiff-va)

    (format t "nx_gpucomp_ssbo_filter OK~%")))

(run-ssbo-filter-test)
