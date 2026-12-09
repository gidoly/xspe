;; vi queued-buffer presentation hook (src/sys/horizon/service/vi.lisp VI-SHOW-SLOT and
;; src/sys/horizon/service/nvmem.lisp NVH-CPU-ADDR / NVH-CPU-LIMIT) -> ISA.SM53:MX-SHOW-BUFFER.
(in-package :sys.horizon.ipc)

(defparameter *shown-args* nil)
(defparameter *show-rc* 1)
(defun isa.sm53::mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                                 crop-l crop-t crop-r crop-b transform cpu-bytes)
  (setq *shown-args* (list cpu-addr width height pitch layout block-height-log2 format
                           crop-l crop-t crop-r crop-b transform cpu-bytes))
  *show-rc*)

(boot)

;; Open nvdrv and allocate a mapped buffer at #x10000000 (#x40000 bytes).
(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x3000))
(defconstant +x+ (+ +buf+ #x5000))
(defparameter *nv* (open-service "nvdrv"))
(defun nv-open (path)
  (put-string +x+ path 64)
  (request 4 0 '() :a (list (list +x+ (length path))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))
(defparameter *nvmap* (nv-open "/dev/nvmap"))
(defun nvmap-io (cmd n)
  (request 4 1 (list *nvmap* (logior #xC0000000 (ash n 16) (ash 1 8) cmd))
           :x (list (list 0 0 0)) :a (list (list +in+ n)) :b (list (list +out+ n)))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))

(sys.horizon.kernel:vm-alloc-map #x10000000 #x40000)
(dotimes (i 32) (ww8 (+ +in+ i) 0))
(ww32 +in+ #x40000)
(nvmap-io 1 8)
(defparameter *h* (wr32 (+ +out+ 4)))
(dotimes (i 32) (ww8 (+ +in+ i) 0))
(ww32 +in+ *h*)
(ww64 (+ +in+ 24) #x10000000)
(nvmap-io 4 32)

(check "nvmap handle resolved with offset and limit"
       (list (sys.horizon.service::nvh-cpu-addr *h* #x1000)
             (sys.horizon.service::nvh-cpu-limit *h* #x1000)
             (sys.horizon.service::nvh-cpu-addr *h* #x40000)
             (sys.horizon.service::nvh-cpu-addr 999 0))
       (list #x10001000 #x3F000 0 0))

;; Open vi:m display/layer, bind buffer queue slot 0, and QueueBuffer with offset + pitch 0 fallback.
(defparameter *vi* (open-service "vi:m"))
(defparameter *disp* (ask-h *vi* 2 '(1) "GetDisplayService"))
(defparameter *relay* (ask-h *disp* 100 '() "GetRelayService"))
(defconstant +win+ (+ +buf+ #x2000))
(put-string +buf+ "Default" 64)
(request 4 2020 (append (loop for i below 16 collect (wr32 (+ +buf+ (* 4 i)))) (list 1 0 #x51 0))
         :pid t :b (list (list +win+ #x100)))
(ipc-request *disp* +msg+ +msg-size+)

(defconstant +par+ (+ +buf+ #x4000))
(defconstant +rep+ (+ +buf+ #x4400))
(defconstant +gbuf+ #x16C)
(defun bfill (a n v) (dotimes (i n) (ww8 (+ a i) v)))
(defun parcel (words)
  (let* ((tok "android.gui.IGraphicBufferProducer")
         (data (+ 8 (* 4 (ceiling (* 2 (+ (length tok) 1)) 4)) (* 4 (length words)))))
    (bfill +par+ #x400 0)
    (ww32 +par+ data) (ww32 (+ +par+ 4) 16) (ww32 (+ +par+ 8) 0) (ww32 (+ +par+ 12) (+ 16 data))
    (ww32 (+ +par+ 16) #x100) (ww32 (+ +par+ 20) (length tok))
    (dotimes (i (length tok)) (ww8 (+ +par+ 24 (* 2 i)) (char-code (char tok i))))
    (loop for w in words for i from 0 do (ww32 (+ +par+ 16 data (* -4 (length words)) (* 4 i)) w))
    (+ 16 data)))
(defun transact (code words)
  (let ((n (parcel words)))
    (bfill +rep+ #x400 #xCC)
    (request 4 0 (list 1 code 0) :a (list (list +par+ n)) :b (list (list +rep+ #x400)))
    (ipc-request *relay* +msg+ +msg-size+)
    (reply-data)
    (wr32 (+ +msg+ (reply-data) 8))))

(defparameter *gb* (make-array +gbuf+ :initial-element 0))
(defun gb-put (off v) (dotimes (i 4) (setf (aref *gb* (+ off i)) (ldb (byte 8 (* 8 i)) v))))
(gb-put 4 320) (gb-put 8 240) (gb-put #x0C 320) (gb-put #x10 4)
(gb-put #x2C *h*) (gb-put #x6C 3) (gb-put #x70 0) (gb-put #x78 #x1000) (gb-put #x80 2)
(defun gb-words ()
  (loop for i below (/ +gbuf+ 4) collect (loop for b below 4 sum (ash (aref *gb* (+ (* 4 i) b)) (* 8 b)))))

(transact 10 '(0 2 0))
(transact 14 (append (list 0 1 +gbuf+ 0) (gb-words)))
(transact 3 '(0 320 240 4 0))
(transact 1 '(0))

(defun qbi (slot crop transform)
  (append (list slot 84 0 0 0 0)
          crop
          (list 0 transform 0 0 1 1 5 0)
          (loop for i below 3 append (list #xFFFFFFFF 0))))

(setq *shown-args* nil *show-rc* 1)
(transact 7 (qbi 0 '(1 2 301 202) 5))
(check "presented frame resolves nvmap + offset, stride*bpp pitch, crop, transform, limit"
       *shown-args*
       (list #x10001000 320 240 640 3 2 4 1 2 301 202 5 #x3F000))
(check "shown frame increments *vi-shown* without warning"
       (list sys.horizon.service::*vi-shown* (aref sys.horizon.service::*vi-state* 0))
       (list 1 sys.horizon.service::slot-free))

;; Second frame: unmapped nvmap handle -> warning emitted once, still frees slot and counts shown.
(gb-put #x2C 0)
(transact 14 (append (list 0 1 +gbuf+ 0) (gb-words)))
(transact 3 '(0 320 240 4 0))
(setq *shown-args* nil *show-rc* 0)
(transact 7 (qbi 0 '(0 0 0 0) 0))
(check "unpresented frame still counts shown and frees slot"
       (list sys.horizon.service::*vi-shown* (aref sys.horizon.service::*vi-state* 0))
       (list 2 sys.horizon.service::slot-free))
