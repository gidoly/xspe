;;;; gcmplan.lisp - arch-neutral stitched single-pass AES-GCM planner (AES-CTR + GHASH).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Combines semantic discovery from plan.lisp (AES-ROUND-TILES) and crcplan.lisp (CRC-TILES)
;;;; to pair compatible vector widths (128-, 256-, and 512-bit) for single-pass stitched
;;;; AES-GCM (counter encryption/decryption interleaved with Karatsuba/schoolbook GHASH).
;;;; Prices candidate widths and unroll depths via CORE:CHOOSE-LOOP-PLAN, CORE:PORTCOST
;;;; (execution-port bottleneck + macro-fusion), and CORE:UARCH (ROB/PRF/LSQ window pressure
;;;; and wide-pipe modeling). Zero ISA- or vendor-specific tokens appear here.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(aes-gcm-plan aes-gcm-stitched-kernel))

  (defun gcm-uarch-spec (bpv rounds k karatsuba-p)
    "Build a CORE:UARCH window-occupancy descriptor for K wide lanes (K*BPV blocks/iter)."
    (let* ((aes-ops (* rounds bpv))
           (clmul-ops (if karatsuba-p 3 4))
           (per-lane-uops (+ (* (if (>= bpv 4) 2 1) (+ rounds clmul-ops 5)) 2))
           (fixed-uops (+ (cond
                            ((>= bpv 4) 26)
                            ((= bpv 2) 18)
                            (t 12)) 4)))
      (declare (ignore aes-ops))
      (list :uops (+ (* k per-lane-uops) fixed-uops)
            :int-defs 4
            :vec-defs (+ (* k (+ rounds clmul-ops 4)) 12)
            :loads (+ (* k 2) (if (>= bpv 4) 6 rounds))
            :stores k
            :int-live 4
            :vec-live (if (>= bpv 4) 16 8))))

  (defun aes-gcm-stitched-kernel (model layout round last clmul-tile rounds)
    "Build a CHOOSE-LOOP-PLAN kernel descriptor for single-pass stitched AES-GCM pairing
     AES round/last tiles (ROUND, LAST) with carryless-multiply tile CLMUL-TILE at matching
     vector width BPV (1, 2, or 4 16-byte blocks per vector)."
    (let* ((bpv (or (seventh (car round)) 1))
           (w (crc-width-key bpv))
           (karatsuba-p (>= bpv 4))
           (clmul-per-vec (if karatsuba-p 3 4))
           ;; Cap unroll K to register-resident stitched widths:
           ;;   512-bit (32 vec regs): K <= 8 (32 blocks = 512B/iter, 2x16-block Karatsuba,
           ;;     1 reduction per 512B, round keys cached in vector regs, H powers in aligned L1D)
           ;;   256-bit (16 vec regs): K <= 4 (8 blocks = 128B/iter)
           ;;   128-bit (16/32 vec regs): K <= 4 (4 blocks = 64B/iter)
           (max-k (if (>= bpv 4) 8 4))
           (vbudget (if (>= bpv 4) (* 2 max-k) (min (* 2 max-k) (getf layout :vector-budget 8))))
           (aes-seq (append (loop repeat (1- rounds) append round) last))
           (aes-lat (loop for x in aes-seq sum (fourth x)))
           (aes-rtp (loop for x in aes-seq sum (fifth x)))
           (aes-bytes (loop for x in aes-seq sum (third x)))
           (aes-uops (loop for x in aes-seq sum (sixth x)))
           (clm-lat (getf clmul-tile :lat))
           (clm-rtp (getf clmul-tile :rtp))
           (clm-bytes (getf clmul-tile :bytes))
           (clm-uops (getf clmul-tile :uops))
           (clm-cls (getf clmul-tile :cost-class))
           (aes-cls (let ((row (cdr (assoc (caar round) (getf (find-model model) :aes-costs)))))
                      (and row (keywordp (car row)) (car row))))
           (port-ops
            (and aes-cls clm-cls
                 (crc-port-op-list
                  model
                  (append
                   (list (list rounds aes-cls w)
                         (list clmul-per-vec clm-cls w)
                         (list 1 :vload w)
                         (list 1 :vstore w)
                         (list (if karatsuba-p 3 2) :vshuf w)
                         (list (if karatsuba-p 5 6) :valu w))))))
           (fixed-ops
            (and port-ops
                 (crc-port-op-list
                  model
                  (append
                   (when (>= bpv 4)
                     (list (list 3 :vperm :z)
                           (list 3 :valu :y)
                           (list 1 :valu :z)))
                   (when (>= bpv 2)
                     (list (list 3 :vperm :y)
                           (list 3 :valu :x)))
                   (list (list 2 clm-cls :x)
                         (list 2 :vshift :x)
                         (list 2 :vshuf :x)
                         (list 5 :valu :x)
                         (list 2 :alu :x)
                         (list 1 :cmp :x :branch)
                         (list 1 :branch :x))))))
           (strat (list :kind :stitched
                        :round (mapcar #'second round)
                        :last (mapcar #'second last)
                        :clmul (getf clmul-tile :form)
                        :blocks-per-vec bpv
                        :bits (* 128 bpv)
                        :karatsuba karatsuba-p
                        :key-xor (if (eq (caar round) :key-first) :after :before))))
      (append (list :strategy strat
                    :vectors 2
                    :vector-budget vbudget
                    :items-per-lane bpv
                    :data-bytes (* 32 bpv)
                    :ops 1
                    :latency (max (float aes-lat) (* 2.0 (float clm-lat)))
                    :rtp (+ (float aes-rtp) (* (float clmul-per-vec) (float clm-rtp)))
                    :cmp-branch-backedge t
                    :bytes (+ aes-bytes (* clmul-per-vec clm-bytes)
                              (getf layout :lane-overhead 6) 24)
                    :uops (+ aes-uops (* clmul-per-vec clm-uops) 10))
              (when (and port-ops fixed-ops)
                (list :port-ops port-ops :fixed-port-ops fixed-ops))
              layout)))

  (defun aes-gcm-table-kernel (layout model rounds)
    "Software AES T-table CTR + 4-bit Shoup GHASH fallback descriptor."
    (let ((load-lat (max 1 (model-prop model :load-use-latency))))
      (append (list :strategy :table
                    :gprs 4
                    :gpr-budget (max 4 (getf layout :gpr-budget 4))
                    :items-per-lane 1
                    :data-bytes 32
                    :table-bytes 4352
                    :ops (+ (* 16 rounds) 32)
                    :latency (float load-lat)
                    :rtp 1.0
                    :bytes 220
                    :uops (+ (* 24 rounds) 48))
              layout)))

  (defun aes-gcm-plan (target model &key (rounds 10) (offset 0) max-blocks-per-vec)
    "Select a single-pass stitched AES-GCM plan for TARGET and MODEL at ROUNDS (10 or 14).
     Pairs discovered AES round/last tiles with matching-width CLMUL tiles, prices candidates
     with CORE:CHOOSE-LOOP-PLAN + CORE:PORTCOST, and evaluates CORE:UARCH backend penalties.
     Returns a plist with :rounds, :width, :pad, :cost, :blocks-per-vec, :blocks-per-iter,
     :karatsuba, :port-guided, :uarch-penalty, :uarch-bottleneck, :wide-mode, :kernel; or NIL."
    (unless (member rounds '(10 14))
      (error "AES-GCM requires 10 (AES-128) or 14 (AES-256) rounds, got ~S" rounds))
    (let* ((aes-tiles (aes-round-tiles target model))
           (clm-tiles (remove-if-not (lambda (x) (eq (getf x :kind) :clmul))
                                     (crc-tiles target model)))
           (props (find-model model))
           (layout (list* :offset offset (or (getf props :ctr-layout)
                                             '(:gpr-budget 8 :vector-budget 12 :branch-bytes 4))))
           (kernels nil))
      (dolist (a aes-tiles)
        (dolist (b aes-tiles)
          (let ((bpv (or (seventh a) 1)))
            (when (and (= bpv (or (seventh b) 1))
                       (or (null max-blocks-per-vec) (<= bpv max-blocks-per-vec)))
              (let ((clm (find bpv clm-tiles :key (lambda (x) (getf x :lanes 1)))))
                (when clm
                  (cond
                    ((and (eq (car a) :round) (eq (car b) :last))
                     (push (aes-gcm-stitched-kernel model layout (list a) (list b) clm rounds) kernels))
                    ((and (eq (car a) :key-first) (eq (car b) :mix))
                     (push (aes-gcm-stitched-kernel model layout (list a b) (list a) clm rounds) kernels)))))))))
      (push (aes-gcm-table-kernel layout model rounds) kernels)
      (setq kernels (nreverse kernels))
      (multiple-value-bind (k pad strategy cost) (choose-loop-plan model kernels)
        (when k
          (let* ((chosen (find strategy kernels :key (lambda (x) (getf x :strategy)) :test #'equal))
                 (bpv (if (consp strategy) (getf strategy :blocks-per-vec 1) 1))
                 (karat (and (consp strategy) (getf strategy :karatsuba)))
                 (uarch-pen 0.0d0)
                 (uarch-bot :none)
                 (wide-mode :none))
            (when (and (consp strategy) (fboundp 'uarch-loop-penalty-cycles))
              (multiple-value-bind (adj bd)
                  (uarch-loop-penalty-cycles model
                                             (list* :base-cycles (* cost k bpv)
                                                    (gcm-uarch-spec bpv rounds k karat))
                                             :unroll 1 :live-iters 2
                                             :width-bits (* 128 bpv) :base-width 256)
                (declare (ignore adj))
                (setq uarch-pen (getf bd :total-penalty 0.0d0)
                      uarch-bot (getf bd :bottleneck :none)
                      wide-mode (getf bd :wide-mode :none))))
            (list :rounds rounds
                  :width k
                  :pad pad
                  :cost cost
                  :blocks-per-vec bpv
                  :blocks-per-iter (* bpv k)
                  :karatsuba karat
                  :port-guided (and chosen (getf chosen :port-ops) t)
                  :uarch-penalty uarch-pen
                  :uarch-bottleneck uarch-bot
                  :wide-mode wide-mode
                  :kernel chosen)))))))
