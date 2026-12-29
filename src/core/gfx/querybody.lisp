;;;; querybody.lisp - shared grv compute shader bodies for GPU occlusion-query predication,
;;;; 64-bit report comparison, and transform-feedback indirect-draw argument building.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral RVSDG bodies over sxgrv.lisp (binding 1 flat SSBO block at param 0):
;;;; lowered automatically to SPIR-V (grvspv) and DXIL (grvdxil) without
;;;; per-backend shader duplication.
;;;;
;;;;   (query-pred-body)    sums N 64-bit query results onto (prev_lo, prev_hi) with carry
;;;;                        -> u64 {(sum_lo != 0 && sum_hi != 0) ? 1 : 0, 0}
;;;;                        (matching mx-render-on-p's (and (/= w0 0) (/= w1 0)))
;;;;   (query-cmp-body)     sums optional 64-bit query segments onto two 64-bit values A, B
;;;;                        with carry and writes u64 {A != B ? 1 : 0, 0}
;;;;   (xfb-indirect-body)  converts [stride, bytes] -> DrawIndirectCommand {bytes/stride, 1, 0, 0}

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(query-pred-body query-cmp-body xfb-indirect-body)))

(defun qbody-load (index)
  "Load u32 word INDEX (a grv node) from the flat SSBO block (binding 1)."
  (declare (type u32 index))
  (sxg-load 1 (sxg-node "add" (sxg-node "param" :imm 0) (sxg-node "shl" index (sxg-const 2)))))

(defun qbody-store (index value)
  "Store u32 VALUE at word INDEX (a grv node) of the flat SSBO block (binding 1)."
  (declare (type u32 index value))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0) (sxg-node "shl" index (sxg-const 2))) value))

(defun qbody-accum64 (v-lo v-hi v-i n-segs src-w)
  "Emit a loop adding N-SEGS 64-bit counts at SRC-W onto (V-LO, V-HI) with 64-bit carry."
  (declare (type u32 v-lo v-hi v-i n-segs src-w))
  (sx-store v-i 5 (sxg-const 0))
  (sx-loop-enter)
  (sx-loop-cond (sxg-node "ult" (sx-load 5 v-i) n-segs))
  (let* ((idx (sx-load 5 v-i))
         (w (sxg-node "add" src-w (sxg-node "shl" idx (sxg-const 1))))
         (c-lo (qbody-load w))
         (c-hi (qbody-load (sxg-node "add" w (sxg-const 1))))
         (cur-lo (sx-load 5 v-lo))
         (cur-hi (sx-load 5 v-hi))
         (sum-lo (sxg-node "add" cur-lo c-lo))
         (carry (sxg-node "select" (sxg-node "ult" sum-lo cur-lo) (sxg-const 1) (sxg-const 0)))
         (sum-hi (sxg-node "add" (sxg-node "add" cur-hi c-hi) carry)))
    (declare (type u32 idx w c-lo c-hi cur-lo cur-hi sum-lo carry sum-hi))
    (sx-store v-lo 5 sum-lo)
    (sx-store v-hi 5 sum-hi)
    (sx-store v-i 5 (sxg-node "add" idx (sxg-const 1))))
  (sx-loop-cont)
  (sx-loop-exit)
  nil)

(defun query-pred-body ()
  "64-bit occlusion-query predicate reduction (1 active invocation, 64-lane workgroup).
   Sums N-SEGS 64-bit counts onto (prev_lo, prev_hi) with 64-bit carry and writes
   u64 {(sum_lo != 0 && sum_hi != 0) ? 1 : 0, 0} to match mx-render-on-p bit-for-bit.
   Block header words (param 0..4):
     0: n_segs   (number of 64-bit query counts copied at src_word)
     1: src_word (word index >= 8 where 64-bit query counts start)
     2: dst_word (8-byte-aligned word index >= 8 for 64-bit predicate {0/1, 0})
     3: prev_lo  (already-accumulated 64-bit count low 32 bits)
     4: prev_hi  (already-accumulated 64-bit count high 32 bits)"
  (let ((merge (sx-when-begin (sxg-node "eq" (sx-gid 0) (sxg-const 0)))))
    (declare (type u32 merge))
    (let* ((n-segs (sxg-param (sxg-const 0)))
           (src-w (sxg-param (sxg-const 1)))
           (dst-w (sxg-param (sxg-const 2)))
           (prev-lo (sxg-param (sxg-const 3)))
           (prev-hi (sxg-param (sxg-const 4)))
           (v-lo (sx-private 5))
           (v-hi (sx-private 5))
           (v-i (sx-private 5)))
      (declare (type u32 n-segs src-w dst-w prev-lo prev-hi v-lo v-hi v-i))
      (sx-store v-lo 5 prev-lo)
      (sx-store v-hi 5 prev-hi)
      (qbody-accum64 v-lo v-hi v-i n-segs src-w)
      (let* ((lo-nz (sxg-node "ne" (sx-load 5 v-lo) (sxg-const 0)))
             (hi-nz (sxg-node "ne" (sx-load 5 v-hi) (sxg-const 0)))
             (hi-one (sxg-node "select" hi-nz (sxg-const 1) (sxg-const 0)))
             (pred (sxg-node "select" lo-nz hi-one (sxg-const 0))))
        (declare (type u32 lo-nz hi-nz hi-one pred))
        (qbody-store dst-w pred)
        (qbody-store (sxg-node "add" dst-w (sxg-const 1)) (sxg-const 0))))
    (sx-when-end merge))
  nil)

(defun query-cmp-body ()
  "64-bit pair comparison for conditional rendering (render-if-equal / render-if-not-equal).
   Writes u64 {A != B ? 1 : 0, 0} at dst_word so render-if-not-equal uses invert=0 and
   render-if-equal uses invert=1.
   Block header words (param 0..4) + initial values (words 8..11):
     0: n_segs_a    1: src_a_word (>= 12)
     2: n_segs_b    3: src_b_word (>= 12)
     4: dst_word    (8-byte-aligned >= 12)
     8..9:  prev_a_lo, prev_a_hi
     10..11: prev_b_lo, prev_b_hi"
  (let ((merge (sx-when-begin (sxg-node "eq" (sx-gid 0) (sxg-const 0)))))
    (declare (type u32 merge))
    (let* ((na (sxg-param (sxg-const 0)))
           (sa (sxg-param (sxg-const 1)))
           (nb (sxg-param (sxg-const 2)))
           (sb (sxg-param (sxg-const 3)))
           (dst-w (sxg-param (sxg-const 4)))
           (v-alo (sx-private 5))
           (v-ahi (sx-private 5))
           (v-blo (sx-private 5))
           (v-bhi (sx-private 5))
           (v-i (sx-private 5)))
      (declare (type u32 na sa nb sb dst-w v-alo v-ahi v-blo v-bhi v-i))
      (sx-store v-alo 5 (qbody-load (sxg-const 8)))
      (sx-store v-ahi 5 (qbody-load (sxg-const 9)))
      (sx-store v-blo 5 (qbody-load (sxg-const 10)))
      (sx-store v-bhi 5 (qbody-load (sxg-const 11)))
      (qbody-accum64 v-alo v-ahi v-i na sa)
      (qbody-accum64 v-blo v-bhi v-i nb sb)
      (let* ((diff-bits (sxg-node "or"
                                  (sxg-node "xor" (sx-load 5 v-alo) (sx-load 5 v-blo))
                                  (sxg-node "xor" (sx-load 5 v-ahi) (sx-load 5 v-bhi))))
             (pred (sxg-node "select" (sxg-node "ne" diff-bits (sxg-const 0)) (sxg-const 1) (sxg-const 0))))
        (declare (type u32 diff-bits pred))
        (qbody-store dst-w pred)
        (qbody-store (sxg-node "add" dst-w (sxg-const 1)) (sxg-const 0))))
    (sx-when-end merge))
  nil)

(defun xfb-indirect-body ()
  "Transform-feedback control block -> DrawIndirectCommand {stride ? bytes/stride : 0, 1, 0, 0}.
   Block header words (param 0..1):
     0: src_word (word index >= 8 holding [stride, bytes_written])
     1: dst_word (word index >= 8 holding 4-word DrawIndirectCommand)"
  (let ((merge (sx-when-begin (sxg-node "eq" (sx-gid 0) (sxg-const 0)))))
    (declare (type u32 merge))
    (let* ((src-w (sxg-param (sxg-const 0)))
           (dst-w (sxg-param (sxg-const 1)))
           (stride (qbody-load src-w))
           (bytes (qbody-load (sxg-node "add" src-w (sxg-const 1))))
           (nz (sxg-node "ne" stride (sxg-const 0)))
           (safe-stride (sxg-node "select" nz stride (sxg-const 1)))
           (vcount (sxg-node "select" nz (sxg-node "udiv" bytes safe-stride) (sxg-const 0))))
      (declare (type u32 src-w dst-w stride bytes nz safe-stride vcount))
      (qbody-store dst-w vcount)
      (qbody-store (sxg-node "add" dst-w (sxg-const 1)) (sxg-const 1))
      (qbody-store (sxg-node "add" dst-w (sxg-const 2)) (sxg-const 0))
      (qbody-store (sxg-node "add" dst-w (sxg-const 3)) (sxg-const 0)))
    (sx-when-end merge))
  nil)
