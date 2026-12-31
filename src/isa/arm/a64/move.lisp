;;;; move.lisp - A64 wide moves, bitfields and extracts, written by hand from the stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp: the Sail of gen/stubs.lisp (a64.sail) in the normalized
;;;; vocabulary, DEFA64W the two widths of a body.

(in-package :isa.a64)

;;; ---- MOVZ, MOVN, MOVK ([a64.sail] execute_..._insert_movewide) --------------------
;; imm16 at hw * 16 in zeros (MOVZ), its complement (MOVN), or in Rd's old
;; value (MOVK); hw 2 and 3 are undefined in the 32-bit form; Rd 31 the
;; zero register
(defmacro movewide (w kind)
  `(if ,(if (= w 32) `(= (bit-at hw 1) 1) nil)
       (raise :illegal)
       (let* ((pos (* 16 hw))
              (r ,(if (eq kind :k) `(dpb imm16 (byte 16 pos) (xreg rd ,w)) `(ash imm16 pos))))
         (set-x rd ,w ,(if (eq kind :n) `(wrap ,w (lognot r)) 'r)))))

(defa64w movz (w) (movewide w :z))
(defa64w movn (w) (movewide w :n))
(defa64w movk (w) (movewide w :k))

;;; ---- SBFM, BFM, UBFM ([a64.sail] execute_aarch64_instrs_integer_bitfield) --------
;; the aliases (LSL, LSR, ASR, SBFX, UBFX, BFI, BFXIL, SXTB, UXTH ...) are
;; these encodings. N must be the width's (1 for 64, 0 for 32), and immr and
;; imms below 32 in the 32-bit form. bot is Rd (BFM) or zeros, with ROR(Rn,
;; immr) where wmask is set; top is Rn's bit imms copied (SBFM) or that
;; destination; the result top outside tmask and bot inside it
(defmacro bitfield (w extend inzero)
  `(if ,(if (= w 64) `(= n 0) `(or (= n 1) (= (bit-at immr 5) 1) (= (bit-at imms 5) 1)))
       (raise :illegal)
       (let* ((wmask (bit-mask ,w n imms immr :w))
              (tmask (bit-mask ,w n imms immr :t))
              (dst ,(if inzero 0 `(xreg rd ,w)))
              (src (xreg rn ,w))
              (bot (logior (logand dst (wrap ,w (lognot wmask))) (logand (rotr ,w src immr) wmask)))
              (top ,(if extend `(if (= (bit-at src imms) 1) (ones ,w) 0) 'dst)))
         (set-x rd ,w (logior (logand top (wrap ,w (lognot tmask))) (logand bot tmask))))))

(defa64w sbfm (w) (bitfield w t t))
(defa64w bfm (w) (bitfield w nil nil))
(defa64w ubfm (w) (bitfield w nil t))

;;; ---- EXTR ([a64.sail] execute_..._extract_immediate) ---------------------------
;; W bits of Rn:Rm from bit imms; N must equal sf, imms below 32 in the 32-bit form
(defmacro extr-body (w)
  `(if ,(if (= w 64) `(= n 0) `(or (= n 1) (= (bit-at imms 5) 1)))
       (raise :illegal)
       ;; Rm's bits from imms up, then Rn's low imms bits above them: the same
       ;; bits as (ash (logior (ash rn w) rm) (- imms)), with no value of 2w
       ;; bits, which ctil does not shift by a run-time amount (README.md)
       (let ((hi (xreg rn ,w)) (lo (xreg rm ,w)))
         (set-x rd ,w (if (= imms 0)
                          lo
                          (logior (ash lo (- (logand imms ,(1- w))))
                                  (wrap ,w (ash hi (logand (- ,w imms) ,(1- w))))))))))

(defa64w extr (w) (extr-body w))
