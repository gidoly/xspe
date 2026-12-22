;;;; starlet_lle_batch48.lisp - Wii LLE Batch 48: Starlet ARM926EJ-S MMU TLB-hit
;;;; permission FSR symmetry, selective MVA invalidation, and 64-bit bus fault-stop,
;;;; /dev/fs ipc-range-ok wrapping pointer guards & virtual NAND edge cases,
;;;; /dev/net/ip/top socket fd pool/bind/fcntl/offline errors, and /dev/net/ssl
;;;; context pool + /dev/usb/kbd 16-slot ring buffer FIFO/full/LED round-trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun b48-set-vec (vec-pa idx ptr len)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8)) ptr)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8) 4) len))

(defun b48-write-cstr (pa str)
  (let ((n (length str)))
    (dotimes (i n)
      (sys.gc::gc-write8 (+ pa i) (char-code (char str i))))
    (sys.gc::gc-write8 (+ pa n) 0)))

(defun b48-write-fsattr (pa uid gid path perm)
  (dotimes (i 74)
    (sys.gc::gc-write8 (+ pa i) 0))
  (sys.gc::gc-write32 pa uid)
  (sys.gc::gc-write16 (+ pa 4) gid)
  (b48-write-cstr (+ pa 6) path)
  (sys.gc::gc-write8 (+ pa 70) perm)
  (sys.gc::gc-write8 (+ pa 71) perm)
  (sys.gc::gc-write8 (+ pa 72) perm))

;; 1. Starlet ARM926EJ-S MMU TLB-hit permission FSR symmetry (#x0D Section vs #x0F Page),
;;    selective CP15 c8,c7,1 MVA TLB invalidation, and 64-bit bus fault-stop on first word.
;;    Page tables are little-endian (arm-bus-write32).
;; UNVERIFIED against live Hollywood Starlet hardware.
(gc-reset)
(starlet-reset)
(let ((ttbr0 #x00010000)
      (l2    #x00014000))
  ;; L1[0x010]: 1 MiB Section VA 01000000h -> PA 01000000h, dom 0, AP=1 (priv RW, user none).
  (arm-bus-write32 (+ ttbr0 #x40) #x01000402)
  ;; L1[0x020]: Coarse L2 table at 00014000h, dom 0.
  (arm-bus-write32 (+ ttbr0 #x80) (logior l2 1))
  ;; L2[0x00]: 64 KiB Large page VA 02000000h -> PA 00200000h, uniform AP=1 (priv RW, user none).
  (arm-bus-write32 l2 #x00200551)
  ;; L2[0x10..0x11]: 4 KiB Small pages VA 02010000h / 02011000h -> PA 00210000h / 00211000h, AP=3.
  (arm-bus-write32 (+ l2 #x40) #x00210FF2)
  (arm-bus-write32 (+ l2 #x44) #x00211FF2)
  (setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) ttbr0
        (aref (arm-cp15 *starlet*) +cp15-dacr+) 1
        (aref (arm-cp15 *starlet*) +cp15-control+) #x2001)
  (starlet-tlb-flush)
  ;; User mode permission faults: Section miss/hit -> DFSR 0Dh, Large page miss/hit -> DFSR 0Fh.
  (setf (arm-cpsr *starlet*) #xD0
        (arm-exc *starlet*) 0)
  (arm-bus-read32 #x01000000)
  (let ((sec-miss (aref (arm-cp15 *starlet*) +cp15-dfsr+)))
    (setf (arm-exc *starlet*) 0)
    (arm-bus-read32 #x01000000)
    (let ((sec-hit (aref (arm-cp15 *starlet*) +cp15-dfsr+)))
      (setf (arm-exc *starlet*) 0)
      (arm-bus-read32 #x02000000)
      (let ((lrg-miss (aref (arm-cp15 *starlet*) +cp15-dfsr+)))
        (setf (arm-exc *starlet*) 0)
        (arm-bus-read32 #x02000000)
        (let ((lrg-hit (aref (arm-cp15 *starlet*) +cp15-dfsr+)))
          ;; Populate 4 KiB Small pages at idx 16 (02010000h) and idx 17 (02011000h).
          (setf (arm-exc *starlet*) 0)
          (arm-bus-read32 #x02010000)
          (arm-bus-read32 #x02011000)
          (arm-cp15-written *starlet* #x0871 #x02010000)
          (let ((v16 (aref *starlet-tlb-valid* 16))
                (v17 (aref *starlet-tlb-valid* 17))
                (v0  (aref *starlet-tlb-valid* 0)))
            ;; 64-bit read/write fault-stop on first word (must only increment fault count once each).
            (setq *starlet-mmu-faults* 0)
            (setf (arm-exc *starlet*) 0)
            (arm-bus-read64 #x01000000)
            (let ((f-rd *starlet-mmu-faults*))
              (setf (arm-exc *starlet*) 0)
              (arm-bus-write64 #x01000000 #x1122334455667788)
              (let ((f-wr *starlet-mmu-faults*)
                    (exc-nz (if (/= (arm-exc *starlet*) 0) 1 0)))
                ;; Privileged 64-bit round-trip on 4 KiB Small page VA 02010000h.
                (setf (arm-cpsr *starlet*) #xD3
                      (arm-exc *starlet*) 0)
                (arm-bus-write64 #x02010000 #x1122334455667788)
                (let ((rw (arm-bus-read64 #x02010000)))
                  (format t "mmu-tlb: sec ~X/~X lrg ~X/~X inv ~D/~D/~D f64 ~D/~D/~D rw ~X~%"
                          sec-miss sec-hit lrg-miss lrg-hit v16 v17 v0 f-rd f-wr exc-nz rw))))))))))

;; 2. /dev/fs ipc-range-ok wrapping pointer guards & virtual NAND edge cases.
;; UNVERIFIED against live IOS FS module.
(gc-reset)
(starlet-reset)
(sys.gc::ios-fs-reset)
(let ((attr #x10020000)
      (buf  #x10020100)
      (out  #x10020200)
      (vec  #x10020300)
      (ren  #x10020400))
  (let ((w-vec (sys.gc::ios-fs-ioctlv #x04 1 1 #xFFFFFFF8))
        (w-ga  (sys.gc::ios-fs-ioctl #x06 0 0 out 74))
        (w-del (sys.gc::ios-fs-ioctl #x07 0 0 0 0)))
    (b48-write-fsattr attr 1 2 "/tmp/b48" 3)
    (let ((cd1 (sys.gc::ios-fs-ioctl #x03 attr 74 0 0))
          (cd2 (sys.gc::ios-fs-ioctl #x03 attr 74 0 0)))
      (b48-write-fsattr attr 1 2 "/tmp/b48/f" 3)
      (let ((cf (sys.gc::ios-fs-ioctl #x09 attr 74 0 0)))
        (b48-write-cstr buf "/tmp/b48/f")
        (let ((slot (sys.gc::ios-fs-open-file buf)))
          (dotimes (i 5)
            (sys.gc::gc-write8 (+ buf i) (+ #x41 i)))
          (sys.gc::ios-fs-write slot 0 buf 5)
          (let ((s-set (sys.gc::ios-fs-seek slot 0 3 0))
                (s-ovr (sys.gc::ios-fs-seek slot 3 4 1))
                (s-und (sys.gc::ios-fs-seek slot 3 #xFFFFFFF0 1))
                (s-end (sys.gc::ios-fs-seek slot 0 0 2))
                (s-bad (sys.gc::ios-fs-seek slot 0 0 3))
                (rd1 (sys.gc::ios-fs-read slot 3 out 8))
                (rd2 (sys.gc::ios-fs-read slot 5 out 8)))
            (dotimes (i 128) (sys.gc::gc-write8 (+ ren i) 0))
            (b48-write-cstr ren "/tmp/b48/f")
            (b48-write-cstr (+ ren 64) "/tmp/b48")
            (let ((rc-ren (sys.gc::ios-fs-ioctl #x08 ren 128 0 0)))
              (b48-write-cstr buf "/tmp/b48")
              (b48-set-vec vec 0 buf 64)
              (b48-set-vec vec 1 out 4)
              (b48-set-vec vec 2 (+ out 4) 4)
              (let ((rc-usg (sys.gc::ios-fs-ioctlv #x0C 1 2 vec))
                    (u-blk (sys.gc::gc-read32 out))
                    (u-ino (sys.gc::gc-read32 (+ out 4))))
                (let ((rc-del (sys.gc::ios-fs-ioctl #x07 buf 64 0 0)))
                  (b48-write-cstr buf "/tmp/b48/f")
                  (let ((rc-gone (sys.gc::ios-fs-ioctl #x06 buf 64 out 74)))
                    (format t "fs-guard: wrap ~X/~X/~X dir ~D/~X/~D sk ~D/~X/~X/~D/~X rd ~D/~D ren ~X usg ~D/~D/~D del ~D/~X~%"
                            w-vec w-ga w-del cd1 cd2 cf
                            s-set s-ovr s-und s-end s-bad
                            rd1 rd2 rc-ren rc-usg u-blk u-ino rc-del rc-gone)))))))))))

;; 3. /dev/net/ip/top 16-slot socket pool exhaustion, close/reuse, bind/getsockname, fcntl, errors.
;; UNVERIFIED against live IOS socket stack.
(sys.gc::ios-net-reset)
(let ((in  #x10030000)
      (out #x10030100)
      (ok 0))
  (sys.gc::gc-write32 in 2) ; AF_INET
  (sys.gc::gc-write32 (+ in 4) 1) ; SOCK_STREAM
  (sys.gc::gc-write32 (+ in 8) 0)
  (dotimes (i 16)
    (when (= (sys.gc::ios-so-ioctl #x0E in 12 0 0) i)
      (setq ok (+ ok 1))))
  (let ((full (sys.gc::ios-so-ioctl #x0E in 12 0 0)))
    (sys.gc::gc-write32 in 3)
    (let ((cl1 (sys.gc::ios-so-ioctl #x03 in 4 0 0))
          (cl2 (sys.gc::ios-so-ioctl #x03 in 4 0 0)))
      (sys.gc::gc-write32 in 2)
      (sys.gc::gc-write32 (+ in 4) 1)
      (sys.gc::gc-write32 (+ in 8) 0)
      (let ((re (sys.gc::ios-so-ioctl #x0E in 12 0 0)))
        (dotimes (i 12) (sys.gc::gc-write8 (+ in i) 0))
        (sys.gc::gc-write32 in 3)
        (sys.gc::gc-write8 (+ in 10) #x1F)
        (sys.gc::gc-write8 (+ in 11) #x90)
        (sys.gc::ios-so-ioctl #x02 in 12 0 0)
        (dotimes (i 16) (sys.gc::gc-write8 (+ out i) 0))
        (sys.gc::ios-so-ioctl #x07 in 4 out 16)
        (let ((port (logior (ash (sys.gc::gc-read8 (+ out 2)) 8)
                            (sys.gc::gc-read8 (+ out 3)))))
          (sys.gc::gc-write32 in 3)
          (sys.gc::gc-write32 (+ in 4) 4) ; F_SETFL
          (sys.gc::gc-write32 (+ in 8) #x800)
          (let ((f-set (sys.gc::ios-so-ioctl #x05 in 12 0 0)))
            (sys.gc::gc-write32 (+ in 4) 3) ; F_GETFL
            (sys.gc::gc-write32 (+ in 8) 0)
            (let ((f-get (sys.gc::ios-so-ioctl #x05 in 12 0 0))
                  (e-con (sys.gc::ios-so-ioctl #x04 in 12 0 0))
                  (e-pr  (sys.gc::ios-so-ioctl #x06 in 4 0 0)))
              (format t "so-pool: ok ~D full ~X cl ~D/~X re ~D port ~X fl ~D/~X err ~X/~X~%"
                      ok full cl1 cl2 re port f-set f-get e-con e-pr))))))))

;; 4. /dev/net/ssl 8-slot context pool exhaustion/shutdown/reuse + /dev/usb/kbd 16-slot FIFO/LEDs.
;; UNVERIFIED against live IOS SSL and keyboard drivers.
(sys.gc::ios-net-reset)
(sys.gc::ios-sdio-reset)
(let ((vec #x10030200)
      (res #x10030240)
      (arg #x10030250)
      (ok 0))
  (b48-set-vec vec 0 res 4)
  (b48-set-vec vec 1 arg 4)
  (sys.gc::gc-write32 arg 0)
  (dotimes (i 8)
    (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)
    (when (= (sys.gc::gc-read32 res) (+ i 1))
      (setq ok (+ ok 1))))
  (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)
  (let ((full (sys.gc::gc-read32 res)))
    (sys.gc::gc-write32 arg 4)
    (sys.gc::ios-ssl-ioctlv #x06 1 1 vec)
    (let ((sd1 (sys.gc::gc-read32 res)))
      (sys.gc::ios-ssl-ioctlv #x06 1 1 vec)
      (let ((sd2 (sys.gc::gc-read32 res)))
        (sys.gc::gc-write32 arg 1)
        (sys.gc::ios-ssl-ioctlv #x03 1 1 vec)
        (let ((hs (sys.gc::gc-read32 res)))
          (sys.gc::gc-write32 arg 0)
          (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)
          (let ((re (sys.gc::gc-read32 res))
                (k-ok 0))
            (dotimes (i 16)
              (setq k-ok (+ k-ok (sys.gc::ios-kbd-push-event 2 0 (+ i 1) 0))))
            (let ((k-full (sys.gc::ios-kbd-push-event 2 0 99 0))
                  (r1 (sys.gc::ios-kbd-read #x10030300 16))
                  (k1 (sys.gc::gc-read8 #x1003030A)))
              (dotimes (i 14)
                (sys.gc::ios-kbd-read #x10030300 16))
              (let ((r16 (sys.gc::ios-kbd-read #x10030300 16))
                    (k16 (sys.gc::gc-read8 #x1003030A))
                    (r-emp (sys.gc::ios-kbd-read #x10030300 16)))
                (sys.gc::gc-write8 #x10030320 5)
                (let ((l-rc (sys.gc::ios-kbd-ioctl #x00 #x10030320 1 0 0)))
                  (sys.gc::gc-write8 #x10030321 0)
                  (sys.gc::ios-kbd-ioctl #x01 0 0 #x10030321 1)
                  (format t "ssl-kbd: ok ~D full ~X sd ~D/~X hs ~X re ~D kbd ~D/~D/~D/~D/~D/~D/~D led ~D/~D~%"
                          ok full sd1 sd2 hs re k-ok k-full r1 k1 r16 k16 r-emp
                          l-rc (sys.gc::gc-read8 #x10030321)))))))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)