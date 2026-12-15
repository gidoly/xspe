;;;; Verify #922: multi-multiply lane plans and modular sum decompositions prove within tight budget.
(in-package :isel)

(dolist (name '(isa.ppc::vsrh isa.ppc::vsrw isa.ppc::vmsumubm isa.ppc::vmsummbm
                isa.ppc::vmsumuhm isa.ppc::vmsumshm isa.ppc::vmladduhm))
  (let* ((*prove-budget* 1)
         (v (second (assoc name (ppu-x86-tilings))))
         (r (and v (prove-ppu-variant name v)))
         (st (aig-stats)))
    (format t "~A (budget=1): ~S zero-conflicts=~S~%" name (car r) (= (second st) 0))))

(let ((fields '((a . 128) (b . 128) (c . 128))))
  (let ((g '(wrap 128 (vmap 32 (lambda (a0 b0 c0)
                                  (wrap 32 (saturate -2147483648 2147483647
                                                     (+ (* (sext 8 (bit-field a0 0 8)) (bit-field b0 0 8))
                                                        (* (sext 8 (bit-field a0 8 8)) (bit-field b0 8 8))
                                                        (* (sext 8 (bit-field a0 16 8)) (bit-field b0 16 8))
                                                        (* (sext 8 (bit-field a0 24 8)) (bit-field b0 24 8))
                                                        c0))))
                            a b c)))
        (h '(wrap 128 (vmap 32 (lambda (a0 b0 c0)
                                  (wrap 32 (saturate -2147483648 2147483647
                                                     (+ c0
                                                        (* (ash (sext 32 (wrap 32 (ash (logand a0 255) 24))) -24)
                                                           (logand b0 255))
                                                        (* (ash (sext 32 (wrap 32 (ash (logand a0 65280) 16))) -24)
                                                           (logand (ash b0 -8) 255))
                                                        (* (ash (sext 32 (wrap 32 (ash (logand a0 16711680) 8))) -24)
                                                           (logand (ash b0 -16) 255))
                                                        (* (ash (sext 32 a0) -24)
                                                           (ash b0 -24))))))
                            a b c)))
        (bad '(wrap 128 (vmap 32 (lambda (a0 b0 c0)
                                    (wrap 32 (saturate -2147483648 2147483647
                                                       (+ c0
                                                          (* (ash (sext 32 (wrap 32 (ash (logand a0 255) 24))) -24)
                                                             (logand b0 127))
                                                          (* (ash (sext 32 (wrap 32 (ash (logand a0 65280) 16))) -24)
                                                             (logand (ash b0 -8) 255))
                                                          (* (ash (sext 32 (wrap 32 (ash (logand a0 16711680) 8))) -24)
                                                             (logand (ash b0 -16) 255))
                                                          (* (ash (sext 32 a0) -24)
                                                             (ash b0 -24))))))
                              a b c))))
    (let ((*prove-budget* 100))
      (format t "4-mul saturate congruence (budget=100): ~S~%" (car (prove-same g h :fields fields))))
    (let ((*prove-budget* 4000))
      (format t "4-mul saturate mutant: ~S~%" (car (prove-same g bad :fields fields))))))
