;;;; discovera32.lisp - Declarative A32 (aapcs32) CFG, DEFABI prologue, and 32-bit RTTI discovery test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies define-rec-discover on isa.a32::a32 + core::aapcs32 (lowered to C99):
;;;;   1. Direct classifier checks: BL, BLNE, B, BNE, BX lr, BXNE lr, BLX r0,
;;;;      LDMIA SP! {r4, pc}, LDMIA SP! {r4, r5}, STMDB SP! {r4-r11, lr},
;;;;      STMDBNE SP! {r4, lr}, SUB SP, SP, #16, UDF.
;;;;   2. End-to-end CFG walk + unvisited STMDB SP! prologue scan + boundary-gated SUB SP
;;;;      + 32-bit Itanium RTTI vtable discovery (accepting aligned A32 methods and rejecting
;;;;      odd Thumb bit-0 vtable entries purely via ISA instruction alignment).

(in-package :rec)

(defconstant +disc-base+ #x10000)
(defconstant +disc-size+ #x1000)
(declaim (type (simple-array u8 (4096)) *disc-mem*))
(defparameter *disc-mem* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

(defun disc-r32-le (addr)
  (declare (type u64 addr))
  (let ((off (wrap 32 (- addr +disc-base+))))
    (declare (type u32 off))
    (if (> (+ off 4) +disc-size+)
        0
        (logior (aref *disc-mem* off)
                (ash (aref *disc-mem* (+ off 1)) 8)
                (ash (aref *disc-mem* (+ off 2)) 16)
                (ash (aref *disc-mem* (+ off 3)) 24)))))

(defun disc-w32-le (addr v)
  (declare (type u64 addr) (type u32 v))
  (let ((off (wrap 32 (- addr +disc-base+))))
    (declare (type u32 off))
    (setf (aref *disc-mem* off)       (ldb (byte 8 0) v)
          (aref *disc-mem* (+ off 1)) (ldb (byte 8 8) v)
          (aref *disc-mem* (+ off 2)) (ldb (byte 8 16) v)
          (aref *disc-mem* (+ off 3)) (ldb (byte 8 24) v))
    nil))

(defmacro disc-rtti-read-le (n a)
  (ecase n
    (1 `(aref *disc-mem* (wrap 32 (- ,a +disc-base+))))
    (4 `(disc-r32-le ,a))))

(core:define-rtti a32rt :abi core::aapcs32 :read disc-rtti-read-le :classes 16 :vtables 16 :bases 16)

(define-rec-discover a32d :isa isa.a32::a32 :abi core::aapcs32
  :decode isa.a32::a32-decode :fetch disc-r32-le :max-funcs 64 :max-blocks 256)

(defparameter *ok* 1)

(defun check (name ok)
  (unless ok
    (setq *ok* 0)
    (host-write-string "FAIL ") (host-write-string name) (host-newline))
  nil)

(defun test-classify ()
  ;; Direct A32 classifier checks:
  ;; BL +0x20 from #x10000: (imm24 = (0x20 - 8)/4 = 6) -> #xEB000006
  (check "cls-bl"       (= (a32d-classify #xEB000006 #x10000) +disc-kind-call+))
  (check "cls-bl-tgt"   (= a32d-last-tgt #x10020))
  ;; BLNE +0x20 from #x10000 -> #x1B000006
  (check "cls-blne"     (= (a32d-classify #x1B000006 #x10000) +disc-kind-cond-call+))
  (check "cls-blne-tgt" (= a32d-last-tgt #x10020))
  ;; B +0x20 from #x10000 -> #xEA000006
  (check "cls-b"        (= (a32d-classify #xEA000006 #x10000) +disc-kind-branch+))
  (check "cls-b-tgt"    (= a32d-last-tgt #x10020))
  ;; BNE +0x20 from #x10000 -> #x1A000006
  (check "cls-bne"      (= (a32d-classify #x1A000006 #x10000) +disc-kind-cond-br+))
  ;; BX lr (#xE12FFF1E) vs BXNE lr (#x112FFF1E)
  (check "cls-bxlr"     (= (a32d-classify #xE12FFF1E #x10000) +disc-kind-ret+))
  (check "cls-bxnelr"   (= (a32d-classify #x112FFF1E #x10000) +disc-kind-other+))
  ;; BLX r0 (#xE12FFF30)
  (check "cls-blxr0"    (= (a32d-classify #xE12FFF30 #x10000) +disc-kind-icall+))
  ;; LDMIA SP!, {r4, pc} (#xE8BD8010) vs LDMIA SP!, {r4, r5} (#xE8BD0030)
  (check "cls-pop-pc"   (= (a32d-classify #xE8BD8010 #x10000) +disc-kind-ret+))
  (check "cls-pop-nopc" (= (a32d-classify #xE8BD0030 #x10000) +disc-kind-other+))
  ;; 1-reg POP {pc} = LDR pc, [sp], #4 (#xE49DF004)
  (check "cls-ldr-pc"   (= (a32d-classify #xE49DF004 #x10000) +disc-kind-ret+))
  ;; STMDB SP!, {r4-r11, lr} (#xE92D4FF0) vs STMDBNE SP!, {r4, lr} (#x192D4010)
  (check "cls-push"     (= (a32d-classify #xE92D4FF0 #x10000) +disc-kind-prologue+))
  (check "cls-pushne"   (= (a32d-classify #x192D4010 #x10000) +disc-kind-other+))
  ;; STMDB SP!, {r0, r1} (#xE92D0003) saves only caller-saved -> SP-SUB; STMIA SP!, {r4, lr} (#xE8AD4010) grows up -> OTHER
  (check "cls-push-cs"  (= (a32d-classify #xE92D0003 #x10000) +disc-kind-sp-sub+))
  (check "cls-stmia-sp" (= (a32d-classify #xE8AD4010 #x10000) +disc-kind-other+))
  ;; SUB SP, SP, #16 (#xE24DD010) vs SUBNE SP, SP, #16 (#x124DD010) vs ADD r0, r0, #1 (#xE2800001)
  (check "cls-sub-sp"   (= (a32d-classify #xE24DD010 #x10000) +disc-kind-sp-sub+))
  (check "cls-subne-sp" (= (a32d-classify #x124DD010 #x10000) +disc-kind-other+))
  (check "cls-add"      (= (a32d-classify #xE2800001 #x10000) +disc-kind-other+))
  ;; UDF #0 (#xE7F000F0) and illegal cond=15 (NV) encodings (#xF000F020, #xF12FFF1E, #xF2800001, #xFFFFFFFF)
  (check "cls-udf"      (= (a32d-classify #xE7F000F0 #x10000) +disc-kind-invalid+))
  (check "cls-nv-br"    (= (a32d-classify #xF000F020 #x10000) +disc-kind-invalid+))
  (check "cls-nv-bx"    (= (a32d-classify #xF12FFF1E #x10000) +disc-kind-invalid+))
  (check "cls-nv-add"   (= (a32d-classify #xF0800001 #x10000) +disc-kind-invalid+))
  (check "cls-nv-all1"  (= (a32d-classify #xFFFFFFFF #x10000) +disc-kind-invalid+))
  nil)

(defun test-end-to-end ()
  (dotimes (i +disc-size+) (setf (aref *disc-mem* i) 0))
  ;; Text window: [#x10000, #x10100)
  ;; #x10000 (seed): PUSH {r4, lr}; BL #x10020; SUB SP, SP, #8 (mid-body, must NOT be fn); POP {r4, pc}
  (disc-w32-le #x10000 #xE92D4010) ; STMDB SP!, {r4, lr}
  (disc-w32-le #x10004 #xEB000005) ; BL #x10020 (pc+8=#x1000C, delta=#x14 -> 5)
  (disc-w32-le #x10008 #xE24DD008) ; SUB SP, SP, #8 (mid-body)
  (disc-w32-le #x1000C #xE8BD8010) ; LDMIA SP!, {r4, pc}
  ;; #x10020 (BL callee): ADD r0, r0, #1; BX lr
  (disc-w32-le #x10020 #xE2800001) ; ADD r0, r0, #1
  (disc-w32-le #x10024 #xE12FFF1E) ; BX lr
  ;; #x10040 (unvisited strong prologue): STMDB SP!, {r4-r11, lr}; POP {r4-r11, pc}
  (disc-w32-le #x10040 #xE92D4FF0) ; STMDB SP!, {r4-r11, lr}
  (disc-w32-le #x10044 #xE8BD8FF0) ; LDMIA SP!, {r4-r11, pc}
  ;; #x10048 (boundary-gated SUB SP right after POP {pc}): SUB SP, SP, #16; ADD SP, SP, #16; BX lr
  (disc-w32-le #x10048 #xE24DD010) ; SUB SP, SP, #16
  (disc-w32-le #x1004C #xE28DD010) ; ADD SP, SP, #16
  (disc-w32-le #x10050 #xE12FFF1E) ; BX lr
  ;; #x10080 (RTTI vtable A32 method): ADD r0, r0, #7; BX lr
  (disc-w32-le #x10080 #xE2800007)
  (disc-w32-le #x10084 #xE12FFF1E)
  ;; 32-bit Itanium RTTI layout in rodata [#x10200, #x10600):
  ;;   typeinfo vtable address-point at #x10208 (vtable start #x10200)
  ;;   class typeinfo "3Foo" at #x10240 -> name at #x10280
  ;;   vtable at #x10400: offset-to-top = 0, typeinfo = #x10240,
  ;;     slot0 (#x10408) = #x10080 (aligned A32 method -> MUST be discovered via a32rt-scan)
  ;;     slot1 (#x1040C) = 0 (end of vtable)
  (let ((ro-lo #x10200) (ro-hi #x10600)
        (tiv-cls #x10208) (ti-foo #x10240) (name-foo #x10280) (vt-foo #x10400))
    (setf (aref *disc-mem* (wrap 32 (- name-foo +disc-base+))) 51        ; '3'
          (aref *disc-mem* (wrap 32 (- (+ name-foo 1) +disc-base+))) 70  ; 'F'
          (aref *disc-mem* (wrap 32 (- (+ name-foo 2) +disc-base+))) 111 ; 'o'
          (aref *disc-mem* (wrap 32 (- (+ name-foo 3) +disc-base+))) 111 ; 'o'
          (aref *disc-mem* (wrap 32 (- (+ name-foo 4) +disc-base+))) 0)
    (disc-w32-le ti-foo tiv-cls)
    (disc-w32-le (+ ti-foo 4) name-foo)
    (disc-w32-le vt-foo 0)
    (disc-w32-le (+ vt-foo 4) ti-foo)
    (disc-w32-le (+ vt-foo 8) #x10080)
    (disc-w32-le (+ vt-foo 12) 0)

    (a32rt-reset)
    (a32rt-ranges #x10000 ro-hi ro-lo ro-hi #x10000 #x10100)
    (a32rt-set-typeinfo-vtable 1 (- tiv-cls 8))
    (a32rt-scan)
    (let ((nrtti (a32rt-collect-methods)))
      (declare (type u32 nrtti))
      (check "e2e-rtti-cnt"    (= nrtti 1))
      (check "e2e-rtti-slot0"  (= (a32rt-method 0) #x10080))
      (a32d-begin)
      (a32d-seed #x10000 #x10000 #x10100)
      ;; Feed RTTI-discovered vtable methods + explicit odd Thumb bit-0 & null 0 pointers
      (dotimes (i nrtti) (a32d-rtti-seed (a32rt-method i) #x10000 #x10100))
      (a32d-rtti-seed #x10091 #x10000 #x10100)
      (a32d-rtti-seed 0 #x10000 #x10100)
      (let ((n (a32d-run #x10000 #x10100)))
        (declare (type u32 n))
        (check "e2e-seed"        (a32d-has-func-p #x10000))
        (check "e2e-bl-callee"   (a32d-has-func-p #x10020))
        (check "e2e-mid-sub-no"  (not (a32d-has-func-p #x10008)))
        (check "e2e-push-prolog" (a32d-has-func-p #x10040))
        (check "e2e-sub-bound"   (a32d-has-func-p #x10048))
        (check "e2e-rtti-a32"    (a32d-has-func-p #x10080))
        (check "e2e-rtti-odd-no" (not (a32d-has-func-p #x10091)))
        (check "e2e-rtti-null"   (not (a32d-has-func-p 0)))
        (check "e2e-count"       (= n 5)))))
  nil)

(define-entry main "main" ()
  (test-classify)
  (test-end-to-end)
  (if (= *ok* 1)
      (progn (host-write-string "PASS rec_discover_a32") (host-newline) 0)
      1))
