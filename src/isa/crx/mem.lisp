;;;; mem.lisp - CRX loads, stores, post-inc, indexed, stack push/pop/loadm/storm, and mem bit ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defmacro crx-ldst-ea-disp4 (rb disp4 w1 scale)
  "Compute 32-bit effective address for base+disp4/16/32 formats (0x8..0xA, 0xC..0xE)."
  `(let ((base (reg gpr ,rb)))
     (declare (type u32 base))
     (cond
       ((= ,disp4 14) (wrap 32 (+ base (sext 16 ,w1))))
       ((= ,disp4 15) (wrap 32 (+ base (crx-i32 ,w1))))
       (t (wrap 32 (+ base (* ,disp4 ,scale)))))))

(defmacro def-crx-ldst (load-name stor-name width base-opc4 ext-opc)
  "Define load/store addressing modes for WIDTH (8, 16, 32)."
  (let* ((scale (ecase width (8 1) (16 2) (32 4)))
         (mnem-ld (string-downcase (symbol-name load-name)))
         (mnem-st (string-downcase (symbol-name stor-name)))
         (ld-base (symbol-name load-name))
         (st-base (symbol-name stor-name)))
    `(progn
       ;; Base + disp4/16/32 (0x8..0xA load, 0xC..0xE stor)
       (defcrx ,(intern (format nil "~A-BASE" ld-base))
               ,(format nil "~4,'0B rd:4 rb:4 d4:4 w1:16" base-opc4)
         (:asm ,mnem-ld rd rb d4 w1)
         (crx-write-gpr-w rd ,width (mem ,width (crx-ldst-ea-disp4 rb d4 w1 ,scale))))
       (defcrx ,(intern (format nil "~A-BASE" st-base))
               ,(format nil "~4,'0B rs:4 rb:4 d4:4 w1:16" (+ base-opc4 4))
         (:asm ,mnem-st rs rb d4 w1)
         (set-mem ,width (crx-ldst-ea-disp4 rb d4 w1 ,scale) (crx-read-gpr-w rs ,width)))

       ;; abs16 (0xFFFF0000 | addr16) & abs32
       (defcrx ,(intern (format nil "~A-ABS16" ld-base))
               ,(format nil "0011 0010 ~4,'0B rd:4 a16:16" ext-opc)
         (:asm ,mnem-ld rd a16)
         (crx-write-gpr-w rd ,width (mem ,width (logior #xFFFF0000 a16))))
       (defcrx ,(intern (format nil "~A-ABS32" ld-base))
               ,(format nil "0011 0011 ~4,'0B rd:4 a16h:16" ext-opc)
         (:asm ,mnem-ld rd a16h)
         (crx-write-gpr-w rd ,width (mem ,width (crx-i32 a16h))))

       (defcrx ,(intern (format nil "~A-ABS16" st-base))
               ,(format nil "0011 0100 ~4,'0B rs:4 a16:16" ext-opc)
         (:asm ,mnem-st rs a16)
         (set-mem ,width (logior #xFFFF0000 a16) (crx-read-gpr-w rs ,width)))
       (defcrx ,(intern (format nil "~A-ABS32" st-base))
               ,(format nil "0011 0101 ~4,'0B rs:4 a16h:16" ext-opc)
         (:asm ,mnem-st rs a16h)
         (set-mem ,width (crx-i32 a16h) (crx-read-gpr-w rs ,width)))

       ;; Post-increment rbase + disps12 (0x328+ext load, 0x348+ext stor)
       (defcrx ,(intern (format nil "~A-INC" ld-base))
               ,(format nil "0011 0010 ~4,'0B rd:4 rb:4 d12:12" (+ 8 ext-opc))
         (:asm ,mnem-ld rd rb d12)
         (let ((a (reg gpr rb)))
           (declare (type u32 a))
           (crx-write-gpr-w rd ,width (mem ,width a))
           (set-reg gpr rb (wrap 32 (+ a (sext 12 d12))))))
       (defcrx ,(intern (format nil "~A-INC" st-base))
               ,(format nil "0011 0100 ~4,'0B rs:4 rb:4 d12:12" (+ 8 ext-opc))
         (:asm ,mnem-st rs rb d12)
         (let ((a (reg gpr rb)))
           (declare (type u32 a))
           (set-mem ,width a (crx-read-gpr-w rs ,width))
           (set-reg gpr rb (wrap 32 (+ a (sext 12 d12))))))

       ;; Indexed (rb + (ri << scl) + disp6/22): 0x32C/0x33C load, 0x34C/0x35C stor
       (defcrx ,(intern (format nil "~A-IDX6" ld-base))
               ,(format nil "0011 0010 ~4,'0B rd:4 rb:4 ri:4 sc:2 d6:6" (+ 12 ext-opc))
         (:asm ,mnem-ld rd rb ri sc d6)
         (let ((ea (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 6 d6)))))
           (declare (type u32 ea))
           (crx-write-gpr-w rd ,width (mem ,width ea))))
       (defcrx ,(intern (format nil "~A-IDX22" ld-base))
               ,(format nil "0011 0011 ~4,'0B rd:4 rb:4 ri:4 sc:2 d6h:6" (+ 12 ext-opc))
         (:asm ,mnem-ld rd rb ri sc d6h)
         (let* ((d22 (logior (ash d6h 16) (crx-w2)))
                (ea (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 22 d22)))))
           (declare (type u32 d22 ea))
           (crx-write-gpr-w rd ,width (mem ,width ea))))

       (defcrx ,(intern (format nil "~A-IDX6" st-base))
               ,(format nil "0011 0100 ~4,'0B rs:4 rb:4 ri:4 sc:2 d6:6" (+ 12 ext-opc))
         (:asm ,mnem-st rs rb ri sc d6)
         (let ((ea (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 6 d6)))))
           (declare (type u32 ea))
           (set-mem ,width ea (crx-read-gpr-w rs ,width))))
       (defcrx ,(intern (format nil "~A-IDX22" st-base))
               ,(format nil "0011 0101 ~4,'0B rs:4 rb:4 ri:4 sc:2 d6h:6" (+ 12 ext-opc))
         (:asm ,mnem-st rs rb ri sc d6h)
         (let* ((d22 (logior (ash d6h 16) (crx-w2)))
                (ea (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 22 d22)))))
           (declare (type u32 d22 ea))
           (set-mem ,width ea (crx-read-gpr-w rs ,width))))

       ;; Store 4-bit immediate forms (0x360..0x37E)
       (defcrx ,(intern (format nil "~A-IMM-ABS16" st-base))
               ,(format nil "0011 0110 ~4,'0B u4:4 a16:16" ext-opc)
         (:asm ,mnem-st u4 a16)
         (set-mem ,width (logior #xFFFF0000 a16) u4))
       (defcrx ,(intern (format nil "~A-IMM-ABS32" st-base))
               ,(format nil "0011 0111 ~4,'0B u4:4 a16h:16" ext-opc)
         (:asm ,mnem-st u4 a16h)
         (set-mem ,width (crx-i32 a16h) u4))
       (defcrx ,(intern (format nil "~A-IMM-DISP12" st-base))
               ,(format nil "0011 0110 ~4,'0B u4:4 rb:4 d12:12" (+ 4 ext-opc))
         (:asm ,mnem-st u4 rb d12)
         (set-mem ,width (wrap 32 (+ (reg gpr rb) (sext 12 d12))) u4))
       (defcrx ,(intern (format nil "~A-IMM-DISP28" st-base))
               ,(format nil "0011 0111 ~4,'0B u4:4 rb:4 d12h:12" (+ 4 ext-opc))
         (:asm ,mnem-st u4 rb d12h)
         (let ((d28 (logior (ash d12h 16) (crx-w2))))
           (declare (type u32 d28))
           (set-mem ,width (wrap 32 (+ (reg gpr rb) (sext 28 d28))) u4)))
       (defcrx ,(intern (format nil "~A-IMM-INC" st-base))
               ,(format nil "0011 0110 ~4,'0B u4:4 rb:4 d12:12" (+ 8 ext-opc))
         (:asm ,mnem-st u4 rb d12)
         (let ((a (reg gpr rb)))
           (declare (type u32 a))
           (set-mem ,width a u4)
           (set-reg gpr rb (wrap 32 (+ a (sext 12 d12))))))
       (defcrx ,(intern (format nil "~A-IMM-IDX6" st-base))
               ,(format nil "0011 0110 ~4,'0B u4:4 rb:4 ri:4 sc:2 d6:6" (+ 12 ext-opc))
         (:asm ,mnem-st u4 rb ri sc d6)
         (set-mem ,width (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 6 d6))) u4))
       (defcrx ,(intern (format nil "~A-IMM-IDX22" st-base))
               ,(format nil "0011 0111 ~4,'0B u4:4 rb:4 ri:4 sc:2 d6h:6" (+ 12 ext-opc))
         (:asm ,mnem-st u4 rb ri sc d6h)
         (let ((d22 (logior (ash d6h 16) (crx-w2))))
           (declare (type u32 d22))
           (set-mem ,width (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 22 d22))) u4))))))

(def-crx-ldst loadb storb 8  #x8 #x0)
(def-crx-ldst loadw storw 16 #x9 #x1)
(def-crx-ldst loadd stord 32 #xA #x2)

;;; ---- Push / Pop / Popret / Loadm / Storm ----

(defun crx-push-mask (cpu rptr mask user-p extra-ra)
  "Push selected registers in MASK onto stack pointed by RPTR (pre-decrement by 4)."
  (declare (type crx-cpu cpu) (type (unsigned-byte 4) rptr) (type u16 mask) (type u8 user-p extra-ra))
  (with-isa (crx)
    (let ((sp (aref (crx-cpu-r cpu) rptr)))
      (declare (type u32 sp))
      (if (= mask 0)
          (progn
            (setq sp (wrap 32 (- sp 4)))
            (set-mem 32 sp (if (/= user-p 0) (crx-cpu-ulo cpu) (crx-cpu-lo cpu)))
            (setq sp (wrap 32 (- sp 4)))
            (set-mem 32 sp (if (/= user-p 0) (crx-cpu-uhi cpu) (crx-cpu-hi cpu))))
          (let ((i 15))
            (declare (type (signed-byte 16) i))
            (loop while (>= i 0) do
              (when (/= (logand mask (ash 1 i)) 0)
                (setq sp (wrap 32 (- sp 4)))
                (set-mem 32 sp (if (/= user-p 0) (aref (crx-cpu-u cpu) i) (aref (crx-cpu-r cpu) i))))
              (setq i (1- i)))))
      (when (/= extra-ra 0)
        (setq sp (wrap 32 (- sp 4)))
        (set-mem 32 sp (aref (crx-cpu-r cpu) 14)))
      (setf (aref (crx-cpu-r cpu) rptr) sp)))
  0)

(defun crx-pop-mask (cpu rptr mask user-p extra-ra)
  "Pop selected registers in MASK from stack pointed by RPTR (post-increment by 4)."
  (declare (type crx-cpu cpu) (type (unsigned-byte 4) rptr) (type u16 mask) (type u8 user-p extra-ra))
  (with-isa (crx)
    (let ((sp (aref (crx-cpu-r cpu) rptr)))
      (declare (type u32 sp))
      (when (/= extra-ra 0)
        (setf (aref (crx-cpu-r cpu) 14) (mem 32 sp))
        (setq sp (wrap 32 (+ sp 4))))
      (if (= mask 0)
          (progn
            (if (/= user-p 0)
                (setf (crx-cpu-uhi cpu) (mem 32 sp))
                (setf (crx-cpu-hi cpu) (mem 32 sp)))
            (setq sp (wrap 32 (+ sp 4)))
            (if (/= user-p 0)
                (setf (crx-cpu-ulo cpu) (mem 32 sp))
                (setf (crx-cpu-lo cpu) (mem 32 sp)))
            (setq sp (wrap 32 (+ sp 4))))
          (dotimes (i 16)
            (when (/= (logand mask (ash 1 i)) 0)
              (let ((v (mem 32 sp)))
                (declare (type u32 v))
                (if (/= user-p 0)
                    (setf (aref (crx-cpu-u cpu) i) v)
                    (setf (aref (crx-cpu-r cpu) i) v)))
              (setq sp (wrap 32 (+ sp 4))))))
      (setf (aref (crx-cpu-r cpu) rptr) sp)))
  0)

;; Single-register push/pop/popret using SP (r15)
(defcrx push-r "1111 1111 1011 rs:4 ----------------"
  (:asm "push" rs)
  (let ((sp (wrap 32 (- (reg gpr 15) 4))))
    (declare (type u32 sp))
    (set-mem 32 sp (reg gpr rs))
    (set-reg gpr 15 sp)))

(defcrx pop-r "1111 1111 1100 rd:4 ----------------"
  (:asm "pop" rd)
  (let ((sp (reg gpr 15)))
    (declare (type u32 sp))
    (set-reg gpr rd (mem 32 sp))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))))

(defcrx popret-r "1111 1111 1101 rd:4 ----------------"
  (:asm "popret" rd)
  (let ((sp (reg gpr 15)))
    (declare (type u32 sp))
    (set-reg gpr rd (mem 32 sp))
    (set-reg gpr 15 (wrap 32 (+ sp 4)))
    (branch-to (reg gpr 14))))

;; Multi-register stack & loadm/storm forms
(defcrx loadm-pop "0011 0010 0100 rb:4 mask:16"
  (:asm "pop" rb mask)
  (crx-pop-mask cpu rb mask 0 0))

(defcrx loadma "0011 0010 0101 rb:4 mask:16"
  (:asm "loadma" rb mask)
  (crx-pop-mask cpu rb mask 1 0))

(defcrx popret-mask "0011 0010 0110 rb:4 mask:16"
  (:asm "popret" rb mask)
  (crx-pop-mask cpu rb mask 0 0)
  (branch-to (reg gpr 14)))

(defcrx popx-mask "0011 0010 0111 rb:4 mask:16"
  (:asm "popx" rb mask)
  (crx-pop-mask cpu rb mask 0 1))

(defcrx storm "0011 0100 0100 rb:4 mask:16"
  (:asm "storm" rb mask)
  (crx-push-mask cpu rb mask 0 0))

(defcrx storma "0011 0100 0101 rb:4 mask:16"
  (:asm "storma" rb mask)
  (crx-push-mask cpu rb mask 1 0))

(defcrx push-mask "0011 0100 0110 rb:4 mask:16"
  (:asm "push" rb mask)
  (crx-push-mask cpu rb mask 0 0))

(defcrx pushx-mask "0011 0100 0111 rb:4 mask:16"
  (:asm "pushx" rb mask)
  (crx-push-mask cpu rb mask 0 1))

;;; ---- Memory bit instructions (cbit/sbit/tbit b/w/d) ----

(defmacro crx-mem-bit-do (kind width ea bit)
  `(let* ((addr ,ea)
          (b ,bit)
          (v (mem ,width addr))
          (mask (ash 1 b)))
     (declare (type u32 addr v mask) (type u8 b))
     (crx-set-psr-bit cpu +psr-f+ (logand (ash v (- b)) 1))
     ,@(ecase kind
         (:clear `((set-mem ,width addr (logand v (wrap ,width (lognot mask))))))
         (:set   `((set-mem ,width addr (logior v mask))))
         (:test  nil))))

(defmacro def-crx-mem-bit (stem kind width opc1 diff rbase-bits ubits)
  "Define CRX rbase, abs16, abs32, disp12, disp28, idx6, idx22 bit instructions."
  (let* ((kname (symbol-name stem))
         (mnem (string-downcase kname))
         (pbits (- 16 ubits))
         (fmt (format nil "~~~D,'0B" pbits)))
    `(progn
       ;; rbase (16-bit)
       (defcrx ,(intern (format nil "~A-RBASE" kname))
               ,(format nil "~A u:~D rb:4 ----------------" rbase-bits ubits)
         (:asm ,mnem u rb)
         (crx-mem-bit-do ,kind ,width (reg gpr rb) u))
       ;; abs16
       (defcrx ,(intern (format nil "~A-ABS16" kname))
               ,(concatenate 'string (format nil fmt opc1) (format nil " u:~D a16:16" ubits))
         (:asm ,mnem u a16)
         (crx-mem-bit-do ,kind ,width (logior #xFFFF0000 a16) u))
       ;; abs32
       (defcrx ,(intern (format nil "~A-ABS32" kname))
               ,(concatenate 'string (format nil fmt (+ opc1 diff)) (format nil " u:~D a16h:16" ubits))
         (:asm ,mnem u a16h)
         (crx-mem-bit-do ,kind ,width (crx-i32 a16h) u))
       ;; rbase + disps12
       (defcrx ,(intern (format nil "~A-DISP12" kname))
               ,(concatenate 'string (format nil fmt (+ opc1 (* 2 diff))) (format nil " u:~D rb:4 d12:12" ubits))
         (:asm ,mnem u rb d12)
         (crx-mem-bit-do ,kind ,width (wrap 32 (+ (reg gpr rb) (sext 12 d12))) u))
       ;; rbase + disps28
       (defcrx ,(intern (format nil "~A-DISP28" kname))
               ,(concatenate 'string (format nil fmt (+ opc1 (* 3 diff))) (format nil " u:~D rb:4 d12h:12" ubits))
         (:asm ,mnem u rb d12h)
         (let ((d28 (logior (ash d12h 16) (crx-w2))))
           (declare (type u32 d28))
           (crx-mem-bit-do ,kind ,width (wrap 32 (+ (reg gpr rb) (sext 28 d28))) u)))
       ;; rindex + disps6
       (defcrx ,(intern (format nil "~A-IDX6" kname))
               ,(concatenate 'string (format nil fmt (+ opc1 (* 4 diff))) (format nil " u:~D rb:4 ri:4 sc:2 d6:6" ubits))
         (:asm ,mnem u rb ri sc d6)
         (crx-mem-bit-do ,kind ,width (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 6 d6))) u))
       ;; rindex + disps22
       (defcrx ,(intern (format nil "~A-IDX22" kname))
               ,(concatenate 'string (format nil fmt (+ opc1 (* 5 diff))) (format nil " u:~D rb:4 ri:4 sc:2 d6h:6" ubits))
         (:asm ,mnem u rb ri sc d6h)
         (let ((d22 (logior (ash d6h 16) (crx-w2))))
           (declare (type u32 d22))
           (crx-mem-bit-do ,kind ,width (wrap 32 (+ (reg gpr rb) (ash (reg gpr ri) sc) (sext 22 d22))) u))))))

(def-crx-mem-bit cbitb :clear 8  #x700 #x20 "111111100" 3)
(def-crx-mem-bit sbitb :set   8  #x701 #x20 "111111101" 3)
(def-crx-mem-bit tbitb :test  8  #x702 #x20 "111111110" 3)

(def-crx-mem-bit cbitw :clear 16 #x382 #x10 "10111101" 4)
(def-crx-mem-bit sbitw :set   16 #x383 #x10 "10111110" 4)
(def-crx-mem-bit tbitw :test  16 #x384 #x10 "10111111" 4)

(def-crx-mem-bit cbitd :clear 32 #x1C3 #x08 "1111011" 5)
(def-crx-mem-bit sbitd :set   32 #x1C4 #x08 "1111100" 5)
(def-crx-mem-bit tbitd :test  32 #x1C5 #x08 "1111101" 5)
