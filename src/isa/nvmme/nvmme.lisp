;;;; nvmme.lisp - Unified NVIDIA macro unit entry points across mme and mme2 models
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvmme)

(defun make-nvmme ()
  "allocate macro unit state for the active nvmme model"
  (nvmme-model-case
    (:mme (make-mme))
    (:mme2 (make-mme2))))

(defun nvmme-decode (word)
  "decode instruction WORD for the active nvmme model"
  (nvmme-model-case
    (:mme (mme-decode word))
    (:mme2 (mme2-decode word))))

(defun nvmme-execute (cpu insn)
  "execute decoded INSN on CPU for the active nvmme model"
  (nvmme-model-case
    (:mme (mme-execute cpu insn))
    (:mme2 (mme2-execute cpu insn))))

(defun nvmme-start (cpu pc &optional (first 0))
  "start a macro at PC on CPU (FIRST is mme's initial parameter and ignored on mme2)"
  (declare (ignorable first))
  (nvmme-model-case
    (:mme (mme-start cpu pc first))
    (:mme2 (mme2-start cpu pc))))

(defun nvmme-step (cpu)
  "execute one macro step on CPU for the active nvmme model"
  (nvmme-model-case
    (:mme (mme-step cpu))
    (:mme2 (mme2-step cpu))))

(defun nvmme-run (cpu)
  "run CPU until the macro ends, pauses, or hits its step cap"
  (nvmme-model-case
    (:mme (mme-run cpu))
    (:mme2 (mme2-run cpu))))

(defun nvmme-pause (cpu)
  "request CPU to pause at its next safe point"
  (nvmme-model-case
    (:mme (mme-pause cpu))
    (:mme2 (mme2-pause cpu))))

(defun nvmme-resume (cpu)
  "clear a pause and continue executing CPU"
  (nvmme-model-case
    (:mme (mme-resume cpu))
    (:mme2 (mme2-resume cpu))))
