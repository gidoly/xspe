;;;; sb_sysreg.lisp - tests of T210 SB system registers (6000_C200h) (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sb+ #x6000C200)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-sb-defaults-and-rw ()
  (soc-reset)
  (check "SB reset defaults"
         (list (soc-read32 (+ +sb+ #x000))
               (soc-read32 (+ +sb+ #x004))
               (soc-read32 (+ +sb+ #x008))
               (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x034))
               (soc-read32 (+ +sb+ #x100)))
         '(0 0 0 0 0 0))
  ;; PIROM_START (004h) and PFCFG (008h) retain writes
  (w32 (+ +sb+ #x004) #x00100000)
  (w32 (+ +sb+ #x008) #x0000A5A5)
  (check "SB_PIROM_START and SB_PFCFG R/W retention"
         (list (soc-read32 (+ +sb+ #x004))
               (soc-read32 (+ +sb+ #x008)))
         '(#x00100000 #x0000A5A5)))

(defun test-sb-sticky-csr ()
  (soc-reset)
  ;; PIROM_DISABLE (bit 4) is sticky-1
  (w32 (+ +sb+ #x000) #x10)
  (w32 (+ +sb+ #x000) 0)
  (check "SB_CSR.PIROM_DISABLE sticky-1"
         (soc-read32 (+ +sb+ #x000))
         #x10)
  ;; NS_RST_VEC_WR_DIS (bit 1) is sticky-1 and preserves bit 4
  (w32 (+ +sb+ #x000) #x02)
  (w32 (+ +sb+ #x000) 0)
  (check "SB_CSR.NS_RST_VEC_WR_DIS sticky-1 preserves PIROM_DISABLE"
         (soc-read32 (+ +sb+ #x000))
         #x12))

(defun test-sb-reset-vector-lock ()
  (soc-reset)
  ;; Before NS_RST_VEC_WR_DIS, both secure and non-secure writes succeed
  (setq *soc-ns* 0)
  (w32 (+ +sb+ #x030) #x40010001)
  (w32 (+ +sb+ #x034) #x00000001)
  (w32 (+ +sb+ #x100) #x40020000)
  (check "secure writes before lock update reset vectors"
         (list (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x034))
               (soc-read32 (+ +sb+ #x100))
               (soc-cpu-reset-vector))
         '(#x40010001 #x00000001 #x40020000 #x140010000))
  (setq *soc-ns* 1)
  (w32 (+ +sb+ #x030) #x80010001)
  (w32 (+ +sb+ #x034) #x00000002)
  (w32 (+ +sb+ #x100) #x80020000)
  (check "non-secure writes before lock update reset vectors"
         (list (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x034))
               (soc-read32 (+ +sb+ #x100)))
         '(#x80010001 #x00000002 #x80020000))
  ;; Engage NS_RST_VEC_WR_DIS (bit 1)
  (setq *soc-ns* 0)
  (w32 (+ +sb+ #x000) #x02)
  ;; Non-secure writes are now blocked
  (setq *soc-ns* 1)
  (w32 (+ +sb+ #x030) #xDEAD0001)
  (w32 (+ +sb+ #x034) #x0000BEEF)
  (w32 (+ +sb+ #x100) #xCAFE0000)
  (check "non-secure writes blocked after NS_RST_VEC_WR_DIS"
         (list (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x034))
               (soc-read32 (+ +sb+ #x100)))
         '(#x80010001 #x00000002 #x80020000))
  ;; Secure writes still succeed when NS_RST_VEC_WR_DIS is set
  (setq *soc-ns* 0)
  (w32 (+ +sb+ #x030) #x90010001)
  (w32 (+ +sb+ #x034) #x00000003)
  (w32 (+ +sb+ #x100) #x90020000)
  (check "secure writes allowed after NS_RST_VEC_WR_DIS"
         (list (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x034))
               (soc-read32 (+ +sb+ #x100))
               (soc-cpu-reset-vector))
         '(#x90010001 #x00000003 #x90020000 #x390010000))
  ;; soc-reset clears sticky locks and restores non-secure write access
  (soc-reset)
  (setq *soc-ns* 1)
  (w32 (+ +sb+ #x030) #x40030001)
  (w32 (+ +sb+ #x100) #x40040000)
  (check "soc-reset clears SB_CSR lock and restores NS writes"
         (list (soc-read32 (+ +sb+ #x000))
               (soc-read32 (+ +sb+ #x030))
               (soc-read32 (+ +sb+ #x100)))
         '(0 #x40030001 #x40040000))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-sb-defaults-and-rw)
(test-sb-sticky-csr)
(test-sb-reset-vector-lock)
(format t "nx_sb_sysreg: all passed~%")
