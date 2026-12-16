;;;; exec.lisp - CRX guest decoder, executor, fetch, length, step, run, start, and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defun crx-illegal (cpu insn)
  (declare (type crx-cpu cpu) (type u32 insn) (ignore insn))
  (with-isa (crx)
    (block crx-sem (raise :illegal) 0)))

(define-decoder crx-decode crx)
(define-executor crx-execute crx :illegal crx-illegal)

(defun crx-fetch (cpu addr)
  "Fetch two little-endian 16-bit halfwords at ADDR as (w0 << 16) | w1."
  (declare (type crx-cpu cpu) (type u32 addr))
  (with-isa (crx)
    (let* ((w0 (mem 16 addr))
           (w1 (mem 16 (wrap 32 (+ addr 2)))))
      (declare (type u16 w0 w1))
      (logior (ash (the u32 w0) 16) (the u32 w1)))))

(defun crx-insn-length (w)
  "Return instruction length in bytes (2, 4, or 6) for normalized fetch word W."
  (declare (type u32 w))
  (let ((op4  (ldb (byte 4 28) w))
        (op8  (ldb (byte 8 24) w))
        (op12 (ldb (byte 12 20) w))
        (op16 (ldb (byte 16 16) w))
        (src4 (ldb (byte 4 20) w))
        (d4   (ldb (byte 4 16) w))
        (d8   (ldb (byte 8 16) w)))
    (declare (type u8 op4 op8 src4 d4 d8) (type u16 op12 op16))
    (cond
      ((or (= op4 0) (= op4 1))
       (if (= src4 14) 4 2))
      ((= op4 2)
       (cond ((= src4 14) 4) ((= src4 15) 6) (t 2)))
      ((= op4 7)
       (cond ((= d8 #x7E) 4) ((= d8 #x7F) 6) (t 2)))
      ((or (= op4 8) (= op4 9) (= op4 10) (= op4 12) (= op4 13) (= op4 14))
       (cond ((= d4 14) 4) ((= d4 15) 6) (t 2)))
      ((= op4 3)
       (cond
         ((and (>= op16 #x3002) (<= op16 #x3007)) 2)
         ((= op12 #x300) 4)
         ((= op12 #x301) 4)
         ((= op12 #x311) 6)
         ((and (>= op12 #x304) (<= op12 #x30A)) 4)
         ((and (>= op12 #x30C) (<= op12 #x30E)) (if (= src4 14) 6 4))
         ((and (>= op12 #x314) (<= op12 #x31E)) 6)
         ((or (and (>= op12 #x320) (<= op12 #x32E))
              (and (>= op12 #x340) (<= op12 #x34E))
              (and (>= op12 #x360) (<= op12 #x36E))
              (and (>= op12 #x380) (<= op12 #x38E))
              (and (>= op12 #x3A0) (<= op12 #x3AE))
              (and (>= op12 #x3C0) (<= op12 #x3CE))
              (= op8 #x3E))
          4)
         ((or (and (>= op12 #x330) (<= op12 #x33E))
              (and (>= op12 #x350) (<= op12 #x35E))
              (and (>= op12 #x370) (<= op12 #x37E))
              (and (>= op12 #x390) (<= op12 #x39E))
              (and (>= op12 #x3B0) (<= op12 #x3BE))
              (and (>= op12 #x3D0) (<= op12 #x3DE)))
          6)
         (t 2)))
      (t 2))))

(defun crx-step (cpu)
  "Execute one CRX instruction on CPU; returns 0."
  (declare (type crx-cpu cpu))
  (if (/= (crx-cpu-stop cpu) 0)
      0
      (with-isa (crx)
        (let* ((w (crx-fetch cpu (insn-pc)))
               (len (crx-insn-length w)))
          (declare (type u32 w) (type u8 len))
          (step-begin len)
          (crx-execute cpu w)
          (if (= (crx-cpu-exc cpu) 0)
              (step-end)
              (setf (crx-cpu-stop cpu) 2)))
        0)))

(defun crx-run (cpu n)
  "Execute up to N CRX instructions on CPU, returning steps taken."
  (declare (type crx-cpu cpu) (type u32 n))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k n) (= (crx-cpu-stop cpu) 0) (= (crx-cpu-exc cpu) 0))
          do (crx-step cpu) (setq k (+ k 1)))
    k))

(defun crx-start (cpu pc sp)
  "Clear CRX CPU state and start at byte PC with stack pointer SP (r15)."
  (declare (type crx-cpu cpu) (type u32 pc sp))
  (dotimes (i 16)
    (setf (aref (crx-cpu-r cpu) i) 0
          (aref (crx-cpu-u cpu) i) 0))
  (setf (aref (crx-cpu-r cpu) 15) sp
        (crx-cpu-hi cpu) 0
        (crx-cpu-lo cpu) 0
        (crx-cpu-uhi cpu) 0
        (crx-cpu-ulo cpu) 0
        (crx-cpu-psr cpu) 0
        (crx-cpu-intbase cpu) 0
        (crx-cpu-isp cpu) 0
        (crx-cpu-cfg cpu) 0
        (crx-cpu-cpcfg cpu) 0
        (crx-cpu-cen cpu) 0
        (crx-cpu-pc cpu) pc
        (crx-cpu-npc cpu) pc
        (crx-cpu-exc cpu) 0
        (crx-cpu-exc-vec cpu) 0
        (crx-cpu-stop cpu) 0)
  0)

(defun crx-reset (cpu)
  "Reset CRX CPU state at PC = 0 and SP = 0."
  (declare (type crx-cpu cpu))
  (crx-start cpu 0 0))
