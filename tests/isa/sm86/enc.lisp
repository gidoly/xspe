;; SM86's encodings: every encoding parses at 128 bits, its name is its own,
;; and it fixes the low 12 bits (the opcode and an ALU instruction's form,
;; sm86.decode)
(in-package :isa.sm86)

(let ((names (mapcar #'first (sm86-encodings))) (fails 0))
  (dolist (e (sm86-encodings))
    (let ((mask (parse-encoding (second e) 128)))
      (unless (= (ldb (byte 12 0) mask) #xFFF)
        (format t "~A does not fix bits 0-11~%" (first e))
        (incf fails))))
  (format t "~D encodings, ~D names~%" (length (sm86-encodings)) (length (remove-duplicates names)))
  (format t "iadd3-rr: ~A~%" (sm86-encoding 'iadd3-rr))
  (format t "~:[FAIL~;PASS~]~%" (and (= fails 0) (= (length names) (length (remove-duplicates names))))))

;; the warp step: HMMA (opcode #x23C, sm86.decode), which has no semantics
;; yet, raises :illegal in the first active lane and keeps the pc; guarded
;; by !PT it runs in no lane
(let ((w (make-sm86-warp)))
  (with-isa (sm86)
    (set-mem 128 #x4000 (logior #x23C (ash 7 12)))
    (set-mem 128 #x4010 (logior #x23C (ash 7 12) (ash 1 15))))
  (setf (sm86-warp-pc w) #x4000 (sm86-warp-mask w) 6)
  (sm86-warp-step w)
  (format t "illegal: exc ~D pc ~X lane1 exc ~D lane2 exc ~D~%" (sm86-warp-exc w) (sm86-warp-pc w)
          (sm86-exc (aref (sm86-warp-lanes w) 1)) (sm86-exc (aref (sm86-warp-lanes w) 2)))
  (setf (sm86-warp-exc w) 0 (sm86-warp-pc w) #x4010)
  (sm86-warp-step w)
  (format t "@!PT: exc ~D pc ~X~%" (sm86-warp-exc w) (sm86-warp-pc w)))
