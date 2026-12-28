;;;; grvcache.lisp - LRU register cache and reusable frame-slot spill allocator for grv back ends.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Companion to grvalloc.lisp for two-pass (walk 0 liveness, walk 1 emission) grv back ends with a
;;;; finite vector/scalar register file backed by reusable spill slots in a frame (and control-flow
;;;; or call-out boundaries where registers are flushed to their home slots):
;;;;   - walk 0 records definition and last-use positions in *GRV-P-POS* / *GRV-P-END* (grvpass.lisp);
;;;;   - walk 1 caches live values in 0..REGS-1, pins operands and plan temporaries via reference
;;;;     counts, evicts the least-recently-used unpinned value to its reusable home slot when full,
;;;;     and flushes live dirty values at boundaries.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-grv-ra-cache) :core))

(defmacro define-grv-ra-cache (prefix &key regs slots home-lo home-limit mode pos
                                           load store refuse-reg refuse-slot)
  "Define a static-subset LRU register cache and reusable spill-slot allocator under PREFIX:
     <PREFIX>-RA-RESET, <PREFIX>-HOME-OF, <PREFIX>-FORGET-REG, <PREFIX>-SPILL, <PREFIX>-BOUNDARY,
     <PREFIX>-ALLOC, <PREFIX>-TEMP, <PREFIX>-REF, <PREFIX>-UNPIN-RELEASE, <PREFIX>-USE,
     <PREFIX>-VALUE, <PREFIX>-VALUE-OF, <PREFIX>-ARG, <PREFIX>-DEF, <PREFIX>-DEF-POS,
     <PREFIX>-STORE-VALUE.
   Hooks:
     (LOAD (r y) ...)        load value Y into register R (rematerialize or load from home slot)
     (STORE (r s) ...)       store register R into spill slot S
     (REFUSE-REG () ...)     called when no unpinned register is available
     (REFUSE-SLOT () ...)    called when no spill slot is available below HOME-LIMIT."
  (unless (and (integerp regs) (<= 1 regs 255))
    (error "define-grv-ra-cache: :regs ~S must be in 1..255 (node-reg is u8 storing r+1)" regs))
  (labels ((sym (&rest parts) (intern (format nil "~{~A~}" parts) (symbol-package prefix)))
           (var (s) (sym "*" prefix "-" s "*"))
           (fun (s) (sym prefix "-" s))
           (form (f &rest args)
             (if (null (first f))
                 `(progn ,@(rest f))
                 `(let ,(mapcar #'list (first f) args)
                    (declare (ignorable ,@(first f)) (type u32 ,@(first f)))
                    ,@(rest f)))))
    (let ((home (var "HOME"))
          (node-reg (var "NODE-REG"))
          (reg-node (var "REG-NODE"))
          (reg-age (var "REG-AGE"))
          (reg-state (var "REG-STATE"))
          (reg-ref (var "REG-REF"))
          (slot-end (var "SLOT-END"))
          (age (var "AGE"))
          (rv (gensym "R")) (xv (gensym "X")) (yv (gensym "Y")) (y0v (gensym "Y0"))
          (kv (gensym "K")) (sv (gensym "S")) (limv (gensym "LIM")) (bestv (gensym "BEST")))
      `(progn
         (declaim (type (simple-array u16 (,(grv-nodes-cap))) ,home)
                  (type (simple-array u8 (,(grv-nodes-cap))) ,node-reg)
                  (type (simple-array u32 (,regs)) ,reg-node ,reg-age)
                  (type (simple-array u8 (,regs)) ,reg-state ,reg-ref)
                  (type (simple-array u32 (,slots)) ,slot-end)
                  (type u32 ,age))
         (defvar ,home (make-array ,(grv-nodes-cap) :element-type 'u16 :initial-element 0)
           "a node's spill slot, 0 none yet")
         (defvar ,node-reg (make-array ,(grv-nodes-cap) :element-type 'u8 :initial-element 0)
           "the register + 1 holding a node, 0 none")
         (defvar ,reg-node (make-array ,regs :element-type 'u32 :initial-element 0))
         (defvar ,reg-age (make-array ,regs :element-type 'u32 :initial-element 0))
         (defvar ,reg-state (make-array ,regs :element-type 'u8 :initial-element 0)
           "0 free, 1 clean cached value, 2 dirty cached value not in home, 3 temporary")
         (defvar ,reg-ref (make-array ,regs :element-type 'u8 :initial-element 0)
           "active pin references to a register")
         (defvar ,slot-end (make-array ,slots :element-type 'u32 :initial-element 0)
           "position through which a spill slot is occupied")
         (defparameter ,age 0)

         (defun ,(fun "RA-RESET") ()
           "Reset cache and spill-slot tables at the start of a walk."
           (setq ,age 0)
           (dotimes (,rv ,regs) (setf (aref ,reg-state ,rv) 0 (aref ,reg-ref ,rv) 0))
           (dotimes (,xv *grv-n*) (setf (aref ,node-reg ,xv) 0 (aref ,home ,xv) 0))
           (dotimes (,sv ,slots) (setf (aref ,slot-end ,sv) 0))
           nil)

         (defun ,(fun "HOME-OF") (,xv)
           "Value X's reusable spill slot (allocated now if X has none)."
           (declare (type u32 ,xv))
           (when (= (aref ,home ,xv) 0)
             (let ((,sv ,home-lo) (,limv ,home-limit))
               (declare (type u32 ,sv ,limv))
               (loop
                 (when (>= ,sv ,limv) ,(form refuse-slot) (return))
                 (when (< (aref ,slot-end ,sv) ,pos)
                   (setf (aref ,slot-end ,sv) (max (aref *grv-p-end* ,xv) ,pos) (aref ,home ,xv) ,sv)
                   (return))
                 (setq ,sv (+ ,sv 1)))))
           (max (aref ,home ,xv) ,home-lo))

         (defun ,(fun "FORGET-REG") (,rv)
           (declare (type u32 ,rv))
           (when (or (= (aref ,reg-state ,rv) 1) (= (aref ,reg-state ,rv) 2))
             (setf (aref ,node-reg (aref ,reg-node ,rv)) 0))
           (setf (aref ,reg-state ,rv) 0 (aref ,reg-ref ,rv) 0)
           nil)

         (defun ,(fun "SPILL") (,rv)
           "Spill register R to its home slot when dirty and still live at or after POS."
           (declare (type u32 ,rv))
           (when (= (aref ,reg-state ,rv) 2)
             (let ((,xv (aref ,reg-node ,rv)))
               (declare (type u32 ,xv))
               (when (>= (aref *grv-p-end* ,xv) ,pos)
                 ,(form store rv `(,(fun "HOME-OF") ,xv)))
               (setf (aref ,reg-state ,rv) 1)))
           nil)

         (defun ,(fun "BOUNDARY") ()
           "Control-flow or call-out boundary: spill live values to home slots and clear the cache."
           (setq ,pos (+ ,pos 1))
           (dotimes (,rv ,regs) (,(fun "SPILL") ,rv) (,(fun "FORGET-REG") ,rv))
           nil)

         (defun ,(fun "ALLOC") ()
           "Allocate a free register, or evict the least-recently-used unpinned cached value."
           (let ((,bestv +grv-none+))
             (declare (type u32 ,bestv))
             (dotimes (,rv ,regs)
               (when (and (= ,bestv +grv-none+) (= (aref ,reg-state ,rv) 0)) (setq ,bestv ,rv)))
             (when (= ,bestv +grv-none+)
               (dotimes (,rv ,regs)
                 (when (and (or (= (aref ,reg-state ,rv) 1) (= (aref ,reg-state ,rv) 2))
                            (= (aref ,reg-ref ,rv) 0)
                            (or (= ,bestv +grv-none+) (< (aref ,reg-age ,rv) (aref ,reg-age ,bestv))))
                   (setq ,bestv ,rv)))
               (if (= ,bestv +grv-none+)
                   (progn ,(form refuse-reg) (setq ,bestv 0))
                   (progn (,(fun "SPILL") ,bestv) (,(fun "FORGET-REG") ,bestv))))
             (setq ,age (+ ,age 1))
             (setf (aref ,reg-age ,bestv) ,age)
             ,bestv))

         (defun ,(fun "TEMP") ()
           "Allocate a pinned temporary register (state 3, ref 1)."
           (if (= ,mode 0)
               0
               (let ((,rv (,(fun "ALLOC"))))
                 (declare (type u32 ,rv))
                 (setf (aref ,reg-state ,rv) 3 (aref ,reg-ref ,rv) 1)
                 ,rv)))

         (defun ,(fun "REF") (,rv)
           "Increment pin reference count on register R."
           (declare (type u32 ,rv))
           (when (= ,mode 1) (setf (aref ,reg-ref ,rv) (+ (aref ,reg-ref ,rv) 1)))
           ,rv)

         (defun ,(fun "UNPIN-RELEASE") (,rv)
           "Decrement pin count on R; release temporary registers when unreferenced."
           (declare (type u32 ,rv))
           (when (= ,mode 1)
             (when (> (aref ,reg-ref ,rv) 0) (setf (aref ,reg-ref ,rv) (- (aref ,reg-ref ,rv) 1)))
             (when (and (= (aref ,reg-ref ,rv) 0) (= (aref ,reg-state ,rv) 3))
               (setf (aref ,reg-state ,rv) 0)))
           nil)

         (defun ,(fun "USE") (,yv)
           "Record a read of value Y at POS during walk 0."
           (declare (type u32 ,yv))
           (when (= ,mode 0) (grv-p-use-pos ,yv ,pos))
           nil)

         (defun ,(fun "VALUE-OF") (,yv)
           "Return a pinned register holding canonical value Y."
           (declare (type u32 ,yv))
           (,(fun "USE") ,yv)
           (if (= ,mode 0)
               0
               (if (/= (aref ,node-reg ,yv) 0)
                   (let ((,rv (- (aref ,node-reg ,yv) 1)))
                     (declare (type u32 ,rv))
                     (setq ,age (+ ,age 1))
                     (setf (aref ,reg-age ,rv) ,age (aref ,reg-ref ,rv) (+ (aref ,reg-ref ,rv) 1))
                     ,rv)
                   (let ((,rv (,(fun "ALLOC"))))
                     (declare (type u32 ,rv))
                     ,(form load rv yv)
                     (setf (aref ,reg-state ,rv) 1 (aref ,reg-node ,rv) ,yv (aref ,node-reg ,yv) (+ ,rv 1)
                           (aref ,reg-ref ,rv) 1)
                     ,rv))))

         (defun ,(fun "VALUE") (,y0v)
           "Return a pinned register holding value Y0 (through *GRV-P-ALIAS*)."
           (declare (type u32 ,y0v))
           (let ((,yv (aref *grv-p-alias* ,y0v)))
             (declare (type u32 ,yv))
             (,(fun "VALUE-OF") ,yv)))

         (defun ,(fun "ARG") (,xv ,kv)
           "Return a pinned register holding operand K of node X."
           (declare (type u32 ,xv ,kv))
           (,(fun "VALUE") (grv-arg-of ,xv ,kv)))

         (defun ,(fun "DEF") (,xv ,rv)
           "Bind node X's result to register R (walk 1), or record its definition position (walk 0)."
           (declare (type u32 ,xv ,rv))
           (if (= ,mode 0)
               (grv-p-def-pos ,xv ,pos)
               (progn
                 (when (/= (aref ,node-reg ,xv) 0) (,(fun "FORGET-REG") (- (aref ,node-reg ,xv) 1)))
                 (setf (aref ,reg-state ,rv) 2 (aref ,reg-node ,rv) ,xv (aref ,node-reg ,xv) (+ ,rv 1)
                       (aref ,reg-ref ,rv) 0)))
           nil)

         (defun ,(fun "DEF-POS") (,xv)
           "Record definition position of node X (for slot-stored region outputs)."
           (declare (type u32 ,xv))
           (when (= ,mode 0) (grv-p-def-pos ,xv ,pos))
           nil)

         (defun ,(fun "STORE-VALUE") (,rv ,xv)
           "Store register R into node X's home slot and detach any cached register for X."
           (declare (type u32 ,rv ,xv))
           (when (= ,mode 1)
             (when (/= (aref ,node-reg ,xv) 0) (,(fun "FORGET-REG") (- (aref ,node-reg ,xv) 1)))
             ,(form store rv `(,(fun "HOME-OF") ,xv)))
           nil)))))
