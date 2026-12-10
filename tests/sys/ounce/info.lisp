;; What GetInfo answers a Switch 2 program (ounce_getinfo, tests/sys/horizon/getinfo.lisp), worked out from
;; [SCARLETNX], not from xspe's output: docs/platforms/nx/ounce.md ("a 9152 MiB application pool, the 12 GiB
;; heap region ... and a 128 GiB alias region, the sizes GetInfo answers a native program on the console"),
;; src/nx/memory/mem.c's LAYOUT39 changed by mem_layout_large_heap (the heap region 4 GiB more, the stack
;; region 4 GiB up) and mem_layout_ounce_alias (the alias region 64 GiB more, the heap and stack regions
;; 64 GiB up): the alias region 128 GiB at 4 GiB, the heap region 12 GiB at 0x2100000000, the stack region
;; 2 GiB at 0x2400000000. The pool: svc_mem.c's OUNCE_POOL, 9152 MiB = #x23C000000, less the NPDM's 16 MiB of
;; system resource for 21 ("21 the same less its 16 MiB of system resource"). 28 is 0 (mem.c). The ASLR
;; region as the Switch's. 7 and 22 as the Switch's: the system resource alone, then 0 (used_memory).
;; (id value)
(in-package :sys.horizon.kernel)
(defparameter *info-want*
  '((2 #x100000000) (3 #x2000000000) (4 #x2100000000) (5 #x300000000) (6 #x23C000000) (7 #x1000000)
    (12 #x8000000) (13 #x7FF8000000) (14 #x2400000000) (15 #x80000000) (16 #x1000000)
    (18 #x0100000000010000) (21 #x23B000000) (22 0) (23 1) (28 0)
    (0 #xF) (1 #xFFFFFFFFFFFFFFF0) (17 0) (20 #x6020000) (24 96) (29 0) (30 0) (31 0) (32 0) (33 #x1000)
    (36 #x7FF8000000) (37 0) (38 0)))
