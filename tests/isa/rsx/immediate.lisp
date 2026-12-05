;; immediate vertex data: the SET_VERTEX_DATA*_M methods as each attribute's current value, and
;; between SET_BEGIN_END(primitive) and SET_BEGIN_END(0) the vertices made by completing attribute 0,
;; drawn as a run in order with the batch's ranges; INLINE_ARRAY's vertices in the arrays' formats
;; join the same run (after util.lisp)

(in-package :isa.rsx)

(defun f (x) (f32-bits x))

;; the draws, as a presenter sees them: each immediate vertex's attributes 0, 1 and 3
(defun rsx-event (rsx kind)
  (when (= kind +rsx-event-draw+)
    (let ((g (rsx-gfx rsx)) (n (rsx-immediate-count rsx)))
      (format t "  draw: kind ~D count ~D first ~D topology ~D, immediate vertices ~D~%"
              (gfx-draw-kind g) (gfx-draw-count g) (gfx-draw-first g) (gfx-primitive-topology g) n)
      (dotimes (v (min n 5))
        (format t "    vertex ~D:" v)
        (dolist (a '(0 1 3))
          (format t " a~D (~{~A~^ ~})" a
                  (loop for k below 4 collect (bits-f32 (aref (rsx-immediate rsx) (+ (* 64 v) (* 4 a) k))))))
        (terpri))))
  nil)

(defun current (r i)
  "attribute I's current value, four floats"
  (loop for k below 4 collect (bits-f32 (aref (rsx-regs r) (+ (ash #x1C00 -2) (* 4 i) k)))))

(defparameter *source*
  `(;; a quad as a game draws its resolve: arrays off, (u v 1) in attribute 1 by DATA3F_M (four
    ;; words an attribute: attribute 1 at #x1510), the position by DATA2F_M; attribute 3 set once
    q1
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT 2 2 2 2)
    ((NV4097_SET_VERTEX_DATA4UB_M 3) #xFF804000)
    (NV4097_SET_BEGIN_END 8)
    ((NV4097_SET_VERTEX_DATA3F_M 4) 0.0 0.0 1.0) ((NV4097_SET_VERTEX_DATA2F_M 0) -1.0 1.0)
    ((NV4097_SET_VERTEX_DATA3F_M 4) 0.0 1.0 1.0) ((NV4097_SET_VERTEX_DATA2F_M 0) -1.0 -1.0)
    ((NV4097_SET_VERTEX_DATA3F_M 4) 1.0 1.0 1.0) ((NV4097_SET_VERTEX_DATA2F_M 0) 1.0 -1.0)
    ((NV4097_SET_VERTEX_DATA3F_M 4) 1.0 0.0 1.0) ((NV4097_SET_VERTEX_DATA2F_M 0) 1.0 1.0)
    (NV4097_SET_BEGIN_END 0)
    ;; screen positions in shorts (DATA2S_M: x in the low half), attribute 1 as shorts too; only
    ;; the write that completes attribute 0 makes a vertex: attribute 1's second write counts
    q2
    (NV4097_SET_BEGIN_END 5)
    ((NV4097_SET_VERTEX_DATA2S_M 1) #x01000000) ((NV4097_SET_VERTEX_DATA2S_M 0) #x009000EC)
    ((NV4097_SET_VERTEX_DATA2S_M 1) #x01000200) ((NV4097_SET_VERTEX_DATA2S_M 0) #xFFF0FFFE)
    ((NV4097_SET_VERTEX_DATA2S_M 0) #x7FFF8000)
    (NV4097_SET_BEGIN_END 0)
    ;; a range, two immediate vertices, a range: three draws, in that order
    q3
    (NV4097_SET_BEGIN_END 5)
    (NV4097_DRAW_ARRAYS ,(ash 2 24))
    ((NV4097_SET_VERTEX_DATA4F_M 0) 0.25 0.5 0.75 1.0)
    ((NV4097_SET_VERTEX_DATA1F_M 0) 2.0)
    (NV4097_DRAW_ARRAYS ,(logior 3 (ash 2 24)))
    (NV4097_SET_BEGIN_END 0)
    ;; outside a batch the methods only set the current value: no draw. Elements: two words an
    ;; attribute for SCALED4S_M and 4S_M (attributes 4 and 6), four for DATA3F_M (attribute 8)
    q4
    ((NV4097_SET_VERTEX_DATA_SCALED4S_M 8) #x7FFF8000 #x0000C000)
    ((NV4097_SET_VERTEX_DATA4S_M 12) #x0003FFFD #x00000001)
    ((NV4097_SET_VERTEX_DATA4UB_M 5) #x80FF0040)
    ((NV4097_SET_VERTEX_DATA1F_M 7) 3.5)
    ((NV4097_SET_VERTEX_DATA3F_M 32) 1.0 2.0 3.0 9.0)
    ((NV4097_SET_VERTEX_DATA2F_M 0) 7.0 8.0)
    ;; a batch the store cannot hold: 1030 vertices
    q5
    (NV4097_SET_BEGIN_END 1)
    ,@(loop for v below 1030 collect `((NV4097_SET_VERTEX_DATA1F_M 0) ,(float v)))
    (NV4097_SET_BEGIN_END 0)
    ;; inline vertices in the arrays' formats: attribute 0 three floats, 3 four bytes (16 bytes a
    ;; vertex); attribute 1, with no array, its current value
    q6
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x32 0 0 #x44)
    (NV4097_SET_BEGIN_END 5)
    (:ni NV4097_INLINE_ARRAY -1.0 1.0 0.5 #xFF8000FF  1.0 -1.0 0.25 #x00FF0080  0.0 0.0 0.0 #x01020304)
    (NV4097_SET_BEGIN_END 0)
    ;; 10 bytes a vertex: three S1 shorts (8 bytes, the fourth unused) and one half float; two
    ;; vertices in five words, the second across a word
    q7
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x31 #x13 0 0)
    (NV4097_SET_BEGIN_END 1)
    (:ni NV4097_INLINE_ARRAY #x7FFF8000 #x40000000 #x3C00C001 #x00008001 #x0000BC00)
    (NV4097_SET_BEGIN_END 0)
    ;; a CMP word (x in the low 11 bits, y, z), and three words for 8-byte vertices: one left over
    q8
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x16 0 0 0)
    (NV4097_SET_BEGIN_END 1)
    (:ni NV4097_INLINE_ARRAY ,(logior #x3FF (ash #x400 11) (ash #x100 22)))
    (NV4097_SET_BEGIN_END 0)
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x22 0 0 0)
    (NV4097_SET_BEGIN_END 1)
    (:ni NV4097_INLINE_ARRAY 1.0 2.0 3.0)
    (NV4097_SET_BEGIN_END 0)
    ;; no array on, and indices into the arrays: said once each, nothing drawn
    q9
    (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT 2 2 2 2)
    (NV4097_SET_BEGIN_END 5)
    (:ni NV4097_INLINE_ARRAY #x3F800000 #x40000000)
    (NV4097_ARRAY_ELEMENT16 #x00010000)
    (NV4097_SET_BEGIN_END 0)
    (NV4097_SET_BEGIN_END 5)
    (:ni NV4097_INLINE_ARRAY #x40400000)
    (NV4097_ARRAY_ELEMENT32 2)
    (NV4097_SET_BEGIN_END 0)
    done
    (:jump done)))
(defparameter *commands* (rsx-assemble #x1000 *source*))
(defun at (label) (cdr (assoc label (rsx-assemble-labels #x1000 *source*))))

(defvar *rsx* (new-rsx))
(load-commands #x1000 *commands*)

(defun step-to (label title)
  (format t "~A:~%" title)
  (set-put (at label))
  (rsx-run *rsx* 10000)
  (format t "  draws ~D, run open ~D~%" (rsx-draws *rsx*) (rsx-immediate-count *rsx*)))

(step-to 'q2 "a quad: DATA3F_M (u v 1), DATA2F_M positions, attribute 3 by DATA4UB_M")
(step-to 'q3 "a triangle list in DATA2S_M shorts, attribute 1 written between them")
(step-to 'q4 "a range, two immediate vertices (DATA4F_M, then DATA1F_M), a range")
(step-to 'q5 "outside a batch")
(dolist (i '(0 4 5 6 7 8))
  (format t "  attribute ~D: ~{~A~^ ~}~%" i (current *rsx* i)))
(format t "  the unused fourth word of DATA3F_M attribute 8, as written: ~X~%"
        (aref (rsx-regs *rsx*) (+ (ash #x1500 -2) (* 4 8) 3)))
(step-to 'q6 "1030 vertices in one batch")
(step-to 'q7 "INLINE_ARRAY: floats and bytes, attribute 1 from its register")
(step-to 'q8 "INLINE_ARRAY: S1 and a half float, 10 bytes a vertex")
(step-to 'q9 "INLINE_ARRAY: a CMP word; 12 bytes for vertices of 8")
(step-to 'done "INLINE_ARRAY with no array on and ARRAY_ELEMENT16/32, twice each")
(rsx-reset *rsx*)
(format t "after a reset: run open ~D, attribute 0 ~{~A~^ ~}~%" (rsx-immediate-count *rsx*) (current *rsx* 0))
