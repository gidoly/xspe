;; What GetInfo answers a Switch program (horizon_getinfo, getinfo.lisp), worked out from [SCARLETNX], not
;; from xspe's output: src/nx/memory/mem.c's LAYOUT39 (the alias region 64 GiB at 4 GiB, the heap region
;; 8 GiB at 0x1100000000, the stack region 2 GiB at 0x1300000000), the ASLR region from the code region's
;; 0x8000000 to the 39-bit space's end (512 GiB, mem.h's AS_TOP), and src/nx/hle/svc/svc_mem.c's pool of the
;; 4 GiB console, 3285 MiB = #xCD500000 (pool_of), less the NPDM's 16 MiB of system resource for 21. With no
;; module, stack or heap, the memory used (7) is the system resource alone, and 22 (7 less it) is 0 (used_memory).
;; (id value)
(in-package :sys.horizon.kernel)
(defparameter *info-want*
  '((2 #x100000000) (3 #x1000000000) (4 #x1100000000) (5 #x200000000) (6 #xCD500000) (7 #x1000000)
    (12 #x8000000) (13 #x7FF8000000) (14 #x1300000000) (15 #x80000000) (16 #x1000000)
    (18 #x0100000000010000) (21 #xCC500000) (22 0) (23 1) (28 0)
    (0 #xF) (1 #xFFFFFFFFFFFFFFF0) (17 0) (20 #x6020000) (24 96) (29 0) (30 0) (31 0) (32 0) (33 #x1000)
    (36 #x7FF8000000) (37 0) (38 0)))
