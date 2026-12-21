;;;; mte.lisp - A64 memory tagging (FEAT_MTE): the pointer tag instructions the tree describes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From the Arm ARM's shared pseudocode (DDI 0487, J1.2; sail-arm's Armv9.4-A model,
;;;; instrs64.sail, BSD-3-Clause-Clear; docs/a64-from-sail.md):
;;;;
;;;;   AllocationTagFromAddress(address) = address<59:56>
;;;;   AddressWithAllocationTag(address, tag) = address with <59:56> = tag, or 0000 when
;;;;                                            AllocationTagAccessIsEnabled is false
;;;;   AllocationTagAccessIsEnabled = SCTLR_EL1.ATA/ATA0, HCR_EL2.ATA, SCR_EL3.ATA and PSTATE.TCO
;;;;                                   together allow it
;;;;   ChooseNonExcludedTag(tag, offset, exclude) = tag advanced by offset, skipping the tags
;;;;                                   EXCLUDE marks (0 when EXCLUDE is all ones)
;;;;   ChooseRandomNonExcludedTag(exclude) = any tag EXCLUDE does not mark
;;;;   RandomTag() = an IMPLEMENTATION DEFINED 4-bit value
;;;;
;;;; GMI (insert tag mask) needs no tag state: mask[address<59:56>] = 1.
;;;;
;;;; IRG, ADDG and SUBG read the EL1 state the HLE OS owns, which EL0 cannot see: the model gives
;;;; it as facts (:mte-access, :gcr-exclude, :gcr-rrnd; g4: access on, no excluded tags, RRND on).
;;;; With RRND on RGSR_EL1 is never read; *RGSR-TAG* is the seed of a model with it off (one for the
;;;; process, as the Android machine has one CPU). RandomTag is the generic counter's low four bits.

(in-package :isa.a64)

(defvar *rgsr-tag* 0
  "RGSR_EL1.TAG, the allocation tag seed IRG reads and writes when GCR_EL1.RRND is 0")

(defun mte-tag-of (address)
  "AllocationTagFromAddress: the logical address tag, bits 59:56"
  (declare (type u64 address))
  (bit-field address 56 4))

(defun mte-with-tag (address tag)
  "AddressWithAllocationTag: ADDRESS with its tag bits replaced by TAG"
  (declare (type u64 address tag))
  (logior (logand address #xF0FFFFFFFFFFFFFF) (ash tag 56)))

(defun mte-skip-excluded (tag exclude)
  "the first tag from TAG on (wrapping at 16) that EXCLUDE does not mark"
  (declare (type u64 tag exclude))
  (dotimes (i 16 tag)
    (when (= (bit-at exclude tag) 0)
      (return tag))
    (setq tag (logand (+ tag 1) 15))))

(defun mte-choose-non-excluded (tag offset exclude)
  "AArch64_ChooseNonExcludedTag: TAG advanced by OFFSET, skipping EXCLUDE's tags"
  (declare (type u64 tag offset exclude))
  (if (= exclude #xFFFF)
      0
      (let ((tag (mte-skip-excluded tag exclude)))
        (dotimes (i offset tag)
          (setq tag (mte-skip-excluded (logand (+ tag 1) 15) exclude))))))

(defun mte-random-tag (cpu)
  "AArch64_RandomTag, IMPLEMENTATION DEFINED: the generic counter's low four bits"
  (declare (type a64 cpu))
  (logand (a64-counter cpu) 15))

;; GMI: insert tag mask (FEAT_MTE)
(defa64 gmi (:doc "insert tag mask") (:feature :mte)
  (let ((a (xreg-sp rn 64))
        (m (xreg rm 64)))
    (set-x rd 64 (logior m (ash 1 (mte-tag-of a))))))

;; ADDG: add with tag (FEAT_MTE); the address is the operand plus uimm6 scaled by the tag granule
(defa64 addg (:doc "add with tag") (:feature :mte)
  (let* ((operand (xreg-sp rn 64))
         (rtag (if (model-value :mte-access)
                   (mte-choose-non-excluded (mte-tag-of operand) uimm4 (model-value :gcr-exclude))
                   0))
         (result (mte-with-tag (wrap 64 (+ operand (ash uimm6 4))) rtag)))
    (set-x-sp rd 64 result)))

;; SUBG: subtract with tag (FEAT_MTE); the tag still advances by uimm4
(defa64 subg (:doc "subtract with tag") (:feature :mte)
  (let* ((operand (xreg-sp rn 64))
         (rtag (if (model-value :mte-access)
                   (mte-choose-non-excluded (mte-tag-of operand) uimm4 (model-value :gcr-exclude))
                   0))
         (result (mte-with-tag (wrap 64 (- operand (ash uimm6 4))) rtag)))
    (set-x-sp rd 64 result)))

;; IRG: insert random tag (FEAT_MTE); the second source is an extra exclusion mask
(defa64 irg (:doc "insert random tag") (:feature :mte)
  (let* ((operand (xreg-sp rn 64))
         (exclude (logior (logand (xreg rm 64) #xFFFF) (model-value :gcr-exclude)))
         (rtag (if (model-value :mte-access)
                   (if (model-value :gcr-rrnd)
                       (if (= exclude #xFFFF) 0 (mte-skip-excluded (mte-random-tag cpu) exclude))
                       (let ((tag (mte-choose-non-excluded *rgsr-tag* (mte-random-tag cpu) exclude)))
                         (setq *rgsr-tag* tag)
                         tag))
                   0))
         (result (mte-with-tag operand rtag)))
    (set-x-sp rd 64 result)))
