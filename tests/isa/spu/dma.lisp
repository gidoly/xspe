;; MFC: DMA get / put round trip with tag status, mailboxes (with a channel
;; stall and resume), a list get, getllar / putllc

(in-package :isa.spu)

(dotimes (i 8) (mem-write 32 (+ #x10000 (* 4 i)) (* #x01010101 (1+ i))))
(let ((cpu (run-spu
            '((ila 1 #x1000) (wrch 16 1)          ; MFC_LSA
              (il 2 0) (wrch 17 2)                ; MFC_EAH
              (ilhu 3 1) (wrch 18 3)              ; MFC_EAL = 0x10000
              (il 4 32) (wrch 19 4)               ; MFC_Size
              (il 5 3) (wrch 20 5)                ; MFC_TagID
              (il 6 #x40) (wrch 21 6)             ; MFC_Cmd get
              (il 7 8) (wrch 22 7)                ; MFC_WrTagMask: tag 3
              (il 8 2) (wrch 23 8) (rdch 9 24)    ; wait for all
              (lqa 10 #x1000) (lqa 11 #x1010)
              (il 12 1) (a 10 10 12) (a 11 11 12)
              (stqa 10 #x1000) (stqa 11 #x1010)
              (ilhu 3 2) (wrch 18 3)              ; MFC_EAL = 0x20000
              (il 6 #x20) (wrch 21 6)             ; put
              (wrch 23 8) (rdch 9 24)
              (rchcnt 14 29)                      ; inbound mailbox count: 0
              (rdch 13 29)                        ; blocks until the PPU writes
              (wrch 28 13)                        ; echo it to the outbound mailbox
              (stop #x10)))))
  (format t "waiting ~A ch ~A~%" (spu-status cpu) (spu-wait-ch cpu))
  (spu-write-in-mbox cpu #xCAFE)
  (format t "resumed ~A status ~X stop ~X~%" (spu-run cpu 100) (spu-status cpu) (spu-stop-code cpu))
  (show-regs cpu 9 14)
  (format t "out mbox ~A ~X~%" (spu-out-mbox-count cpu) (spu-read-out-mbox cpu))
  (format t "put ~{~8,'0X~^ ~}~%" (loop for i below 8 collect (mem-read 32 (+ #x20000 (* 4 i))))))

;; list get: two elements, the second lands at the base + 16 with its EA's low bits
(mem-write 128 #x30000 #x000102030405060708090A0B0C0D0E0F)
(mem-write 64 #x30108 #x1112131415161718)
(let ((cpu (make-spu)))
  (ls-write 64 #x2000 #x0000001000030000)
  (ls-write 64 #x2008 #x0000000800030108)
  (run-spu '((ila 1 #x3000) (wrch 16 1) (ila 3 #x2000) (wrch 18 3) (il 4 16) (wrch 19 4)
             (il 6 #x44) (wrch 21 6)
             (lqa 10 #x3000) (lqa 11 #x3010) (stop 0))
           :cpu cpu)
  (show-regs cpu 10 11))

;; lock line: getllar, putllc succeeds, a second putllc fails
(mem-write 32 #x40004 41)
(let ((cpu (run-spu
            '((ila 1 #x4000) (wrch 16 1) (ilhu 3 4) (wrch 18 3)
              (il 6 #xD0) (wrch 21 6) (rdch 20 27)      ; getllar, atomic status 4
              (lqa 10 #x4000) (il 12 1) (a 10 10 12) (stqa 10 #x4000)
              (il 6 #xB4) (wrch 21 6) (rdch 21 27)      ; putllc: 0
              (wrch 21 6) (rdch 22 27)                  ; no reservation: 1
              (il 4 3) (wrch 19 4) (il 6 #x40) (wrch 21 6) ; bad size: MFC error
              (stop 0)))))
  (show-regs cpu 20 21 22)
  (format t "line ~X ~X error ~X~%" (mem-read 32 #x40000) (mem-read 32 #x40004) (spu-mfc-error cpu))
  (mfc-error-say cpu) (terpri))

;; what the report says of each refused command: its LSA, EA and size and the rule they break
(dolist (c '((#x40 3 #x1000 #x10000) (#x20 4 #x1002 #x10002) (#x40 8 #x1008 #x10004)
             (#x40 32 #x1008 #x10008) (#x44 12 #x1000 #x2000) (#x10 16 #x1000 #x10000)))
  (let ((cpu (make-spu)))
    (destructuring-bind (cmd size lsa ea) c
      (mfc-execute cpu cmd 0 size lsa ea))
    (format t "status ~X error ~X: " (spu-status cpu) (spu-mfc-error cpu))
    (mfc-error-say cpu) (terpri)))
;; a list element: its own LSA, EA and size
(let ((cpu (make-spu)))
  (ls-write 32 #x2000 6) (ls-write 32 #x2004 #x10003)           ; 6 bytes from #x10003
  (mfc-execute cpu #x44 0 8 #x1000 #x2000)
  (format t "list: error ~X: " (spu-mfc-error cpu))
  (mfc-error-say cpu) (terpri))
