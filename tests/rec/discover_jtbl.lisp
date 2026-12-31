;;;; discover_jtbl.lisp - Unit tests for DEFINSN-driven static jump-table & constant-pool discovery (eval + CTIL C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies ISA-neutral jump-table & constant-pool code-pointer discovery in src/rec/discover.lisp on A64:
;;;;   1. Relative jump table with CMP + B.HI bound (ADRP + ADD + LDRSW + ADD + BR), including negative signed offset
;;;;      and verifying the bound excludes an adjacent valid-looking entry beyond the CMP limit.
;;;;   2. Unbounded relative jump tables: LDRB + ADD LSL #2 + BR and LDRH + ADD UXTW #2 + BR, plus CMP + B.HS bound.
;;;;   3. Constant-pool code pointers: LDR literal -> BR, ADRP + LDR uimm -> BLR (records function with +disc-src-jtbl+),
;;;;      and 64-bit absolute pointer jump table (LDR reg LSL #3 -> BR).
;;;;   4. Negative & safety cases: out-of-segment, misaligned, non-executable (.rodata) targets, undeclared writable
;;;;      segment tables, and bounded termination on a >512-entry table.

(in-package :rec)

(defconstant +jt-base+ #x10000)
(defconstant +jt-size+ #x3000)
(declaim (type (simple-array u8 (12288)) *jt-mem*))
(defparameter *jt-mem* (make-array 12288 :element-type '(unsigned-byte 8) :initial-element 0))

(defun jt-r32-le (addr)
  (declare (type u64 addr))
  (if (or (< addr +jt-base+) (> (- addr +jt-base+) (- +jt-size+ 4)))
      0
      (let ((off (wrap 32 (- addr +jt-base+))))
        (declare (type u32 off))
        (logior (aref *jt-mem* off)
                (ash (aref *jt-mem* (+ off 1)) 8)
                (ash (aref *jt-mem* (+ off 2)) 16)
                (ash (aref *jt-mem* (+ off 3)) 24)))))

(defun jt-w8 (addr v)
  (declare (type u64 addr) (type u8 v))
  (let ((off (wrap 32 (- addr +jt-base+))))
    (declare (type u32 off))
    (setf (aref *jt-mem* off) v))
  nil)

(defun jt-w16-le (addr v)
  (declare (type u64 addr) (type u32 v))
  (jt-w8 addr (ldb (byte 8 0) v))
  (jt-w8 (wrap 64 (+ addr 1)) (ldb (byte 8 8) v)))

(defun jt-w32-le (addr v)
  (declare (type u64 addr) (type u32 v))
  (jt-w8 addr (ldb (byte 8 0) v))
  (jt-w8 (wrap 64 (+ addr 1)) (ldb (byte 8 8) v))
  (jt-w8 (wrap 64 (+ addr 2)) (ldb (byte 8 16) v))
  (jt-w8 (wrap 64 (+ addr 3)) (ldb (byte 8 24) v)))

(defun jt-w64-le (addr v)
  (declare (type u64 addr v))
  (jt-w32-le addr (ldb (byte 32 0) v))
  (jt-w32-le (wrap 64 (+ addr 4)) (ldb (byte 32 32) v)))

(define-rec-discover jtd :isa isa.a64::a64 :abi core::aapcs64
  :decode isa.a64::a64-decode :fetch jt-r32-le :max-funcs 64 :max-blocks 1024)

(defmacro define-jt-fixtures ()
  (flet ((wa (name &rest fields) (apply #'core:isa-encode 'isa.a64::a64 name fields))
         (rel19 (from to) (ldb (byte 19 0) (ash (- to from) -2)))
         (adr-imm (from to)
           (let ((d (ldb (byte 21 0) (- to from))))
             (values (ldb (byte 19 2) d) (ldb (byte 2 0) d))))
         (adrp-imm (from to)
           (let* ((pfrom (logand from (lognot #xFFF)))
                  (pto (logand to (lognot #xFFF)))
                  (dp (ldb (byte 21 0) (ash (- pto pfrom) -12))))
             (values (ldb (byte 19 2) dp) (ldb (byte 2 0) dp)))))
    (multiple-value-bind (p1-hi p1-lo) (adrp-imm #x10000 #x11000)
      (multiple-value-bind (a-bt-hi a-bt-lo) (adr-imm #x10100 #x10140)
        (multiple-value-bind (a-cb-hi a-cb-lo) (adr-imm #x10104 #x10160)
          (multiple-value-bind (p2-hi p2-lo) (adrp-imm #x10200 #x11000)
            (multiple-value-bind (a-hb-hi a-hb-lo) (adr-imm #x10208 #x10240)
              (multiple-value-bind (p3-hi p3-lo) (adrp-imm #x10300 #x11000)
                (multiple-value-bind (p4-hi p4-lo) (adrp-imm #x10400 #x11000)
                  (multiple-value-bind (p5-hi p5-lo) (adrp-imm #x10500 #x12000)
                    (multiple-value-bind (p6-hi p6-lo) (adrp-imm #x10600 #x11000)
                      `(progn
                           (defconstant +jt-ret+        ,(wa 'isa.a64::ret :rn 30))
                           (defconstant +jt-add1+       ,(wa 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0))
                           (defconstant +jt-br-x2+      ,(wa 'isa.a64::br :rn 2))
                           (defconstant +jt-br-x8+      ,(wa 'isa.a64::br :rn 8))
                           (defconstant +jt-blr-x8+     ,(wa 'isa.a64::blr :rn 8))
                           ;; Case 1 (#x10000): hoisted ADRP/ADD to #x11020 + CMP X0, #2 + B.HI #x10080 + LDRSW + ADD + BR
                           (defconstant +jt-c1-adrp+    ,(wa 'isa.a64::adrp :rd 1 :immhi p1-hi :immlo p1-lo))
                           (defconstant +jt-c1-add+     ,(wa 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 #x020 :sh 0))
                           (defconstant +jt-c1-cmp2+    ,(wa 'isa.a64::subs-addsub-imm-64 :rd 31 :rn 0 :imm12 2 :sh 0))
                           (defconstant +jt-c1-bhi+     ,(wa 'isa.a64::b-cond :cond 8 :imm19 (rel19 #x1000C #x10080)))
                           (defconstant +jt-c1-ldrsw+   ,(wa 'isa.a64::ldrsw-reg :rt 2 :rn 1 :rm 0 :option 3 :s 1))
                           (defconstant +jt-c1-add2+    ,(wa 'isa.a64::add-addsub-shift-64 :rd 2 :rn 1 :rm 2 :shift 0 :imm6 0))
                           ;; Case 2 (#x10100): unbounded LDRB + ADD LSL #2 + BR
                           (defconstant +jt-c2-adr-tbl+ ,(wa 'isa.a64::adr :rd 1 :immhi a-bt-hi :immlo a-bt-lo))
                           (defconstant +jt-c2-adr-bas+ ,(wa 'isa.a64::adr :rd 3 :immhi a-cb-hi :immlo a-cb-lo))
                           (defconstant +jt-c2-ldrb+    ,(wa 'isa.a64::ldrb-reg :rt 2 :rn 1 :rm 0 :option 3 :s 0))
                           (defconstant +jt-c2-add-sh2+ ,(wa 'isa.a64::add-addsub-shift-64 :rd 2 :rn 3 :rm 2 :shift 0 :imm6 2))
                           ;; Case 3 (#x10200): unbounded LDRH + ADD UXTW #2 + BR
                           (defconstant +jt-c3-adrp+    ,(wa 'isa.a64::adrp :rd 1 :immhi p2-hi :immlo p2-lo))
                           (defconstant +jt-c3-add+     ,(wa 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 #x040 :sh 0))
                           (defconstant +jt-c3-adr-bas+ ,(wa 'isa.a64::adr :rd 3 :immhi a-hb-hi :immlo a-hb-lo))
                           (defconstant +jt-c3-ldrh+    ,(wa 'isa.a64::ldrh-reg :rt 2 :rn 1 :rm 0 :option 3 :s 1))
                           (defconstant +jt-c3-add-ext+ ,(wa 'isa.a64::add-addsub-ext-64 :rd 2 :rn 3 :rm 2 :option 2 :imm3 2))
                           ;; Case 4 (#x10280): CMP W0, #1 + B.HS #x102B0 (bound = 1) + LDRH + ADD + BR
                           (defconstant +jt-c4-cmp1+    ,(wa 'isa.a64::subs-addsub-imm-32 :rd 31 :rn 0 :imm12 1 :sh 0))
                           (defconstant +jt-c4-bhs+     ,(wa 'isa.a64::b-cond :cond 2 :imm19 (rel19 #x1028C #x102B0)))
                           ;; Case 5 (#x10300): LDR literal -> BR, ADRP+LDR uimm -> BLR, 64-bit ptr table -> BR
                           (defconstant +jt-c5-ldrlit+  ,(wa 'isa.a64::ldr-lit-64 :rt 8 :imm19 (rel19 #x10300 #x10310)))
                           (defconstant +jt-c5-adrp+    ,(wa 'isa.a64::adrp :rd 8 :immhi p3-hi :immlo p3-lo))
                           (defconstant +jt-c5-ldruimm+ ,(wa 'isa.a64::ldr-64-uimm :rt 8 :rn 8 :imm12 12)) ; +96 = #x11060
                           (defconstant +jt-c5-adrp-pt+ ,(wa 'isa.a64::adrp :rd 1 :immhi p4-hi :immlo p4-lo))
                           (defconstant +jt-c5-add-pt+  ,(wa 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 #x080 :sh 0))
                           (defconstant +jt-c5-ldr64r+  ,(wa 'isa.a64::ldr-64-reg :rt 8 :rn 1 :rm 0 :option 3 :s 1))
                           ;; Negative cases (#x10500..#x10700)
                           (defconstant +jt-neg-lit1+   ,(wa 'isa.a64::ldr-lit-64 :rt 8 :imm19 (rel19 #x10500 #x10510)))
                           (defconstant +jt-neg-lit2+   ,(wa 'isa.a64::ldr-lit-64 :rt 8 :imm19 (rel19 #x10520 #x10530)))
                           (defconstant +jt-neg-lit3+   ,(wa 'isa.a64::ldr-lit-64 :rt 8 :imm19 (rel19 #x10540 #x10550)))
                           (defconstant +jt-neg-adrp-rw+ ,(wa 'isa.a64::adrp :rd 8 :immhi p5-hi :immlo p5-lo))
                           (defconstant +jt-neg-ldru-rw+ ,(wa 'isa.a64::ldr-64-uimm :rt 8 :rn 8 :imm12 0))
                           ;; Bounded termination test (#x10600 -> #x11100 huge 600-entry pointer table)
                           (defconstant +jt-big-adrp+   ,(wa 'isa.a64::adrp :rd 1 :immhi p6-hi :immlo p6-lo))
                           (defconstant +jt-big-add+    ,(wa 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 #x100 :sh 0))
                           ;; Regression fixtures: ADD SXTW #2 (option=6, imm3=2), unscaled LDRSW (s=0),
                           ;; and ADR base #x10400 from #x10104 / #x10208
                           (defconstant +jt-add-sxtw2+  ,(wa 'isa.a64::add-addsub-ext-64 :rd 2 :rn 3 :rm 2 :option 6 :imm3 2))
                           (defconstant +jt-ldrsw-s0+   ,(wa 'isa.a64::ldrsw-reg :rt 2 :rn 1 :rm 0 :option 3 :s 0))
                           (defconstant +jt-adr-x3-400+ ,(multiple-value-bind (h l) (adr-imm #x10104 #x10400)
                                                           (wa 'isa.a64::adr :rd 3 :immhi h :immlo l)))
                           (defconstant +jt-adr-x3-400b+ ,(multiple-value-bind (h l) (adr-imm #x10208 #x10400)
                                                            (wa 'isa.a64::adr :rd 3 :immhi h :immlo l)))))))))))))))

(define-jt-fixtures)

(declaim (type u32 *jt-fails*))
(defparameter *jt-fails* 0)

(defun jt-check (ok label)
  (declare (type u8 ok))
  (when (= ok 0)
    (setq *jt-fails* (+ *jt-fails* 1))
    (host-write-string "FAIL: ")
    (host-write-string label)
    (host-newline))
  nil)

(defun test-jtbl-relative ()
  (dotimes (i +jt-size+) (setf (aref *jt-mem* i) 0))
  (let ((text-lo #x10000)
        (text-hi #x10800)
        (ro-lo   #x11000)
        (ro-hi   #x11400))
    (declare (type u64 text-lo text-hi ro-lo ro-hi))
    ;; ---- Test 1: ADRP+ADD (hoisted) + CMP X0, #2 + B.HI #x10080 + LDRSW + ADD + BR ----
    ;; Table at #x11020 with 4 entries (relative to #x11020):
    ;;   idx 0 -> #x10040 (negative 32-bit offset: #x10040 - #x11020 = -0xFE0)
    ;;   idx 1 -> #x10050 (negative 32-bit offset: #x10050 - #x11020 = -0xFD0)
    ;;   idx 2 -> #x10060 (negative 32-bit offset: #x10060 - #x11020 = -0xFC0)
    ;;   idx 3 -> #x10070 (beyond CMP #2 + B.HI bound -> MUST NOT be visited!)
    (jt-w32-le #x10000 +jt-c1-adrp+)
    (jt-w32-le #x10004 +jt-c1-add+)
    (jt-w32-le #x10008 +jt-c1-cmp2+)
    (jt-w32-le #x1000C +jt-c1-bhi+)
    (jt-w32-le #x10010 +jt-c1-ldrsw+)
    (jt-w32-le #x10014 +jt-c1-add2+)
    (jt-w32-le #x10018 +jt-br-x2+)
    (jt-w32-le #x10040 +jt-ret+)
    (jt-w32-le #x10050 +jt-ret+)
    (jt-w32-le #x10060 +jt-ret+)
    (jt-w32-le #x10070 +jt-ret+)
    (jt-w32-le #x10080 +jt-ret+)
    (jt-w32-le #x11020 (wrap 32 (- #x10040 #x11020)))
    (jt-w32-le #x11024 (wrap 32 (- #x10050 #x11020)))
    (jt-w32-le #x11028 (wrap 32 (- #x10060 #x11020)))
    (jt-w32-le #x1102C (wrap 32 (- #x10070 #x11020)))

    ;; ---- Test 2: Unbounded ADR + LDRB + ADD LSL #2 + BR ----
    ;; Table at #x10140 (inline in .text), base at #x10160:
    ;;   idx 0 -> off 0  -> #x10160
    ;;   idx 1 -> off 4  -> #x10170
    ;;   idx 2 -> off 8  -> #x10180
    ;;   idx 3 -> off 255 -> #x10160 + 1020 = #x1055C? Wait: use #x10160 + 255*4 = #x1055C (still < #x10800!),
    ;;   so put sentinel in #x10143 such that base + 4*val >= text-hi -> let's shrink text-hi? No, put base at #x10760
    ;;   or simply check with a smaller text-hi per subtest! Here #x10160 + 255*4 = #x1055C, so let's run subtests
    ;;   cleanly or use #x10600+ for Test 2? Even simpler: keep text-hi = #x10500 for Test 1..3!
    ;;   #x10160 + 255*4 = #x1055C >= #x10500 -> cleanly out-of-segment!
    (setq text-hi #x10500)
    (jt-w32-le #x10100 +jt-c2-adr-tbl+)
    (jt-w32-le #x10104 +jt-c2-adr-bas+)
    (jt-w32-le #x10108 +jt-c2-ldrb+)
    (jt-w32-le #x1010C +jt-c2-add-sh2+)
    (jt-w32-le #x10110 +jt-br-x2+)
    (jt-w8 #x10140 0)
    (jt-w8 #x10141 4)
    (jt-w8 #x10142 8)
    (jt-w8 #x10143 #xFF)
    (jt-w32-le #x10160 +jt-ret+)
    (jt-w32-le #x10170 +jt-ret+)
    (jt-w32-le #x10180 +jt-ret+)

    ;; ---- Test 3: Unbounded ADRP+ADD + LDRH + ADD UXTW #2 + BR ----
    ;; Table at #x11040, base at #x10240:
    ;;   idx 0 -> 0  -> #x10240
    ;;   idx 1 -> 4  -> #x10250
    ;;   idx 2 -> #x400 -> #x10240 + #x1000 = #x11240 (>= text-hi -> stops!)
    (jt-w32-le #x10200 +jt-c3-adrp+)
    (jt-w32-le #x10204 +jt-c3-add+)
    (jt-w32-le #x10208 +jt-c3-adr-bas+)
    (jt-w32-le #x1020C +jt-c3-ldrh+)
    (jt-w32-le #x10210 +jt-c3-add-ext+)
    (jt-w32-le #x10214 +jt-br-x2+)
    (jt-w16-le #x11040 0)
    (jt-w16-le #x11042 4)
    (jt-w16-le #x11044 #x0400)
    (jt-w32-le #x10240 +jt-ret+)
    (jt-w32-le #x10250 +jt-ret+)

    ;; ---- Test 4: CMP W0, #1 + B.HS #x102B0 (bound = 1) + LDRH + ADD + BR ----
    ;; Reuse #x11040 table (base #x10298 -> wait, ADR #x10240? Let's use base #x102C0 via ADRP+ADD #x102C0,
    ;; or reuse #x10240? Reuse #x11048 table with base = #x10240? Even simpler: #x10280 runs separately!)
    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10000 text-lo text-hi)
    (jtd-seed #x10100 text-lo text-hi)
    (jtd-seed #x10200 text-lo text-hi)
    (jtd-run text-lo text-hi)
    ;; Verify Test 1 (bounded LDRSW)
    (jt-check (if (jtd-visited-p #x10040) 1 0) "rel ldrsw case 0")
    (jt-check (if (jtd-visited-p #x10050) 1 0) "rel ldrsw case 1")
    (jt-check (if (jtd-visited-p #x10060) 1 0) "rel ldrsw case 2")
    (jt-check (if (not (jtd-visited-p #x10070)) 1 0) "rel ldrsw bound excludes idx 3")
    (jt-check (if (jtd-visited-p #x10080) 1 0) "rel ldrsw default")
    ;; Verify Test 2 (unbounded LDRB)
    (jt-check (if (jtd-visited-p #x10160) 1 0) "rel ldrb case 0")
    (jt-check (if (jtd-visited-p #x10170) 1 0) "rel ldrb case 1")
    (jt-check (if (jtd-visited-p #x10180) 1 0) "rel ldrb case 2")
    ;; Verify Test 3 (unbounded LDRH + ADD UXTW #2)
    (jt-check (if (jtd-visited-p #x10240) 1 0) "rel ldrh case 0")
    (jt-check (if (jtd-visited-p #x10250) 1 0) "rel ldrh case 1")
    (jt-check (if (= (jtd-njtbl-targets) 8) 1 0) "rel njtbl=8")

    ;; ---- Test 4 (isolated): CMP W0, #1 + B.HS (bound = 1 -> only idx 0!) ----
    ;; Reuse #x11020 table where idx 0=#x10040, idx 1=#x10050.
    (jt-w32-le #x10280 +jt-c1-adrp+)
    (jt-w32-le #x10284 +jt-c1-add+)
    (jt-w32-le #x10288 +jt-c4-cmp1+)
    (jt-w32-le #x1028C +jt-c4-bhs+)
    (jt-w32-le #x10290 +jt-c1-ldrsw+)
    (jt-w32-le #x10294 +jt-c1-add2+)
    (jt-w32-le #x10298 +jt-br-x2+)
    (jt-w32-le #x102B0 +jt-ret+)
    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10280 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (jtd-visited-p #x10040) 1 0) "b.hs bound includes idx 0")
    (jt-check (if (not (jtd-visited-p #x10050)) 1 0) "b.hs bound excludes idx 1")
    (jt-check (if (jtd-visited-p #x102B0) 1 0) "b.hs default")))

(defun test-const-pool-and-ptr-table ()
  (dotimes (i +jt-size+) (setf (aref *jt-mem* i) 0))
  (let ((text-lo #x10000)
        (text-hi #x10500)
        (ro-lo   #x11000)
        (ro-hi   #x11400))
    (declare (type u64 text-lo text-hi ro-lo ro-hi))
    ;; 1. LDR X8, [PC + #16] (#x10310) -> BR X8 -> target #x10340
    (jt-w32-le #x10300 +jt-c5-ldrlit+)
    (jt-w32-le #x10304 +jt-br-x8+)
    (jt-w64-le #x10310 #x10340)
    (jt-w32-le #x10340 +jt-ret+)
    ;; 2. ADRP X8, #x11000; LDR X8, [X8, #96] (#x11060) -> BLR X8 -> callee #x10360
    (jt-w32-le #x10320 +jt-c5-adrp+)
    (jt-w32-le #x10324 +jt-c5-ldruimm+)
    (jt-w32-le #x10328 +jt-blr-x8+)
    (jt-w32-le #x1032C +jt-ret+)
    (jt-w64-le #x11060 #x10360)
    (jt-w32-le #x10360 +jt-ret+)
    ;; 3. 64-bit absolute code-pointer jump table at #x11080: [#x10440, #x10450, 0]
    (jt-w32-le #x10400 +jt-c5-adrp-pt+)
    (jt-w32-le #x10404 +jt-c5-add-pt+)
    (jt-w32-le #x10408 +jt-c5-ldr64r+)
    (jt-w32-le #x1040C +jt-br-x8+)
    (jt-w64-le #x11080 #x10440)
    (jt-w64-le #x11088 #x10450)
    (jt-w64-le #x11090 0)
    (jt-w32-le #x10440 +jt-ret+)
    (jt-w32-le #x10450 +jt-ret+)

    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10300 text-lo text-hi)
    (jtd-seed #x10320 text-lo text-hi)
    (jtd-seed #x10400 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (jtd-visited-p #x10340) 1 0) "ldr literal -> br target")
    (jt-check (if (jtd-visited-p #x10360) 1 0) "adrp+ldr uimm -> blr visited")
    (jt-check (if (jtd-has-func-p #x10360) 1 0) "adrp+ldr uimm -> blr recorded as func")
    (jt-check (if (= (aref jtd-counts +disc-src-jtbl+) 1) 1 0) "jtbl func count=1")
    (jt-check (if (jtd-visited-p #x10440) 1 0) "abs ptr table idx 0")
    (jt-check (if (jtd-visited-p #x10450) 1 0) "abs ptr table idx 1")
    (jt-check (if (= (jtd-njtbl-targets) 4) 1 0) "const-pool+ptrtbl njtbl=4")))

(defun test-negative-and-bounded ()
  (dotimes (i +jt-size+) (setf (aref *jt-mem* i) 0))
  (let ((text-lo #x10000)
        (text-hi #x10800)
        (ro-lo   #x11000)
        (ro-hi   #x12800))
    (declare (type u64 text-lo text-hi ro-lo ro-hi))
    ;; Negative 1: out-of-segment target (#x20000)
    (jt-w32-le #x10500 +jt-neg-lit1+)
    (jt-w32-le #x10504 +jt-br-x8+)
    (jt-w64-le #x10510 #x20000)
    ;; Negative 2: misaligned target (#x10562)
    (jt-w32-le #x10520 +jt-neg-lit2+)
    (jt-w32-le #x10524 +jt-br-x8+)
    (jt-w64-le #x10530 #x10562)
    ;; Negative 3: non-executable (.rodata) target (#x11000)
    (jt-w32-le #x10540 +jt-neg-lit3+)
    (jt-w32-le #x10544 +jt-br-x8+)
    (jt-w64-le #x10550 #x11000)
    ;; Negative 4: undeclared writable segment (#x12000 not registered via add-rodata!)
    (jt-w32-le #x10580 +jt-neg-adrp-rw+)
    (jt-w32-le #x10584 +jt-neg-ldru-rw+)
    (jt-w32-le #x10588 +jt-br-x8+)
    (jt-w64-le #x12000 #x105A0)
    (jt-w32-le #x105A0 +jt-ret+)

    (jtd-begin)
    ;; Only register [#x11000, #x11400), NOT #x12000!
    (jtd-add-rodata ro-lo #x11400)
    (jtd-seed #x10500 text-lo text-hi)
    (jtd-seed #x10520 text-lo text-hi)
    (jtd-seed #x10540 text-lo text-hi)
    (jtd-seed #x10580 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (not (jtd-visited-p #x20000)) 1 0) "reject out-of-segment")
    (jt-check (if (not (jtd-visited-p #x10562)) 1 0) "reject misaligned")
    (jt-check (if (not (jtd-visited-p #x11000)) 1 0) "reject non-executable rodata")
    (jt-check (if (not (jtd-visited-p #x105A0)) 1 0) "reject undeclared writable pool")
    (jt-check (if (= (jtd-njtbl-targets) 0) 1 0) "negative njtbl=0")

    ;; Bounded termination on >512-entry garbage/repeating table at #x11100 (600 valid-looking pointers)
    (jt-w32-le #x10600 +jt-big-adrp+)
    (jt-w32-le #x10604 +jt-big-add+)
    (jt-w32-le #x10608 +jt-c5-ldr64r+)
    (jt-w32-le #x1060C +jt-br-x8+)
    (jt-w32-le #x10640 +jt-ret+)
    (dotimes (i 600)
      (jt-w64-le (wrap 64 (+ #x11100 (* (the u64 i) 8))) #x10640))
    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10600 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (jtd-visited-p #x10640) 1 0) "bounded huge table visits target")
    (jt-check (if (<= (jtd-njtbl-targets) +disc-jtbl-max+) 1 0) "bounded huge table respects cap")))

(defun test-extension-and-bounds-regressions ()
  (dotimes (i +jt-size+) (setf (aref *jt-mem* i) 0))
  (let ((text-lo #x10000)
        (text-hi #x10800)
        (ro-lo   #x11000)
        (ro-hi   #x11400))
    (declare (type u64 text-lo text-hi ro-lo ro-hi))
    ;; Regression 1: LDRB (#x80 = +128) + ADD X2, X3 (#x10400), W2, SXTW #2 -> #x10400 + 512 = #x10600 (NOT #x10200!)
    (jt-w32-le #x10100 +jt-c2-adr-tbl+)     ; X1 = #x10140
    (jt-w32-le #x10104 +jt-adr-x3-400+)     ; X3 = #x10400
    (jt-w32-le #x10108 +jt-c2-ldrb+)        ; W2 = byte[X1 + X0]
    (jt-w32-le #x1010C +jt-add-sxtw2+)      ; X2 = X3 + SXTW(W2) << 2
    (jt-w32-le #x10110 +jt-br-x2+)
    (jt-w8 #x10140 #x80)                    ; +128 -> #x10400 + #x200 = #x10600
    (jt-w8 #x10141 #xFF)                    ; +255 -> #x10400 + #x3FC = #x107FC? Make sentinel out-of-seg via text-hi=#x10700!
    (jt-w32-le #x10600 +jt-ret+)
    (jt-w32-le #x10200 +jt-ret+)
    ;; Regression 2: LDRSW (-4 = #xFFFFFFFC) + ADD X2, X3 (#x10400), W2, UXTW #2 -> #x10400 + (#xFFFFFFFC << 2) (OOB, NOT #x103F0!)
    (jt-w32-le #x10200 +jt-c3-adrp+)        ; X1 = #x11000
    (jt-w32-le #x10204 +jt-c3-add+)         ; X1 = #x11040
    (jt-w32-le #x10208 +jt-adr-x3-400b+)    ; X3 = #x10400
    (jt-w32-le #x1020C +jt-c1-ldrsw+)       ; X2 = sext32(word[X1 + X0*4])
    (jt-w32-le #x10210 +jt-c3-add-ext+)     ; X2 = X3 + UXTW(W2) << 2
    (jt-w32-le #x10214 +jt-br-x2+)
    (jt-w32-le #x11040 #xFFFFFFFC)
    (jt-w32-le #x103F0 +jt-ret+)
    ;; Regression 3: Unscaled LDRSW (s=0, stride=1 < elem=4) must be rejected!
    (jt-w32-le #x10000 +jt-c1-adrp+)
    (jt-w32-le #x10004 +jt-c1-add+)
    (jt-w32-le #x10008 +jt-ldrsw-s0+)
    (jt-w32-le #x1000C +jt-c1-add2+)
    (jt-w32-le #x10010 +jt-br-x2+)
    (jt-w32-le #x11020 (wrap 32 (- #x10040 #x11020)))
    (jt-w32-le #x10040 +jt-ret+)

    (setq text-hi #x10700)
    ;; Run Regression 1 isolated so we verify #x10600 IS visited and #x10200 is NOT visited
    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10100 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (jtd-visited-p #x10600) 1 0) "ldrb #x80 + sxtw#2 -> +512")
    (jt-check (if (not (jtd-visited-p #x10200)) 1 0) "ldrb #x80 + sxtw#2 does not wrap to -512")
    ;; Run Regressions 2 and 3
    (jtd-begin)
    (jtd-add-rodata ro-lo ro-hi)
    (jtd-seed #x10200 text-lo text-hi)
    (jtd-seed #x10000 text-lo text-hi)
    (jtd-run text-lo text-hi)
    (jt-check (if (not (jtd-visited-p #x103F0)) 1 0) "ldrsw -4 + uxtw#2 does not sign-ext")
    (jt-check (if (not (jtd-visited-p #x10040)) 1 0) "unscaled ldrsw stride<elem rejected")
    ;; Regression 4: Unaligned RO boundary check in jtd-readable-p
    (jtd-begin)
    (jtd-add-rodata #x11002 #x1100E)
    (jt-check (if (not (jtd-readable-p #x11002 1 text-lo text-hi)) 1 0) "unaligned ro-lo rejected")
    (jt-check (if (not (jtd-readable-p #x1100C 1 text-lo text-hi)) 1 0) "unaligned ro-hi rejected")
    (jt-check (if (jtd-readable-p #x11004 4 text-lo text-hi) 1 0) "aligned interior ro accepted")))

(define-entry main "main" ()
  (setq *jt-fails* 0)
  (test-jtbl-relative)
  (test-const-pool-and-ptr-table)
  (test-negative-and-bounded)
  (test-extension-and-bounds-regressions)
  (when (= *jt-fails* 0)
    (host-write-string "rec_discover_jtbl: rel(ldrsw/bhi=3,bhs=1,ldrb=3,ldrh=2) pool(lit+blr+ptrtbl=4) neg=0 cap<=512 reg=ok")
    (host-newline))
  (if (= *jt-fails* 0) 0 1))

#-ctil (main)
