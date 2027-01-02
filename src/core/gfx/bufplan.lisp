;;;; bufplan.lisp - zero copy as a solver strategy: buffers described by their facts, each flow's strategy derived.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A backend does not write its zero-copy paths by hand. It declares facts: its memories (where bytes are, how
;;;; the CPU and the GPU reach them), the rates of its accesses, the layouts a producer can write and the layouts a
;;;; consumer accepts, each with its price; and the run-time facts it learns at open (its classes). The solver
;;;; derives, for every class, which way each consumer takes a flow's bytes: in the producer's own (native) layout,
;;;; through a conversion the consumer forces, or as today. The backend's code then keeps only the branch the plan
;;;; chose (BUFPLAN-CASE). The method is the recompiler fold's: describe facts, let the solver derive.
;;;;
;;;; The core names no vendor concept. A memory is :host or :device memory; the CPU sees it :cached, :wc
;;;; (write-combined) or :none; the GPU reaches it :local or :remote. A vendor's quirks (a BAR's size, a
;;;; write-combining flag, which copy engine is cheap) enter as a backend's facts and rates: numbers.
;;;;
;;;; ---- The declarations (a backend's file) ---------------------------------------------------------------------
;;;;
;;;; (define-buffer-host HOST
;;;;   :memories ((NAME :where :host|:device :cpu :cached|:wc|:none :gpu :local|:remote|:none) ...)
;;;;   :rates    ((KEY RATE) ...)        ; KEY a list such as (:cpu :read :cached) or (:call :ffi); RATE femtoseconds
;;;;                                     ; a byte (a call, for :call keys), (:fit MODEL COMMAND GROUP) for the :bytes
;;;;                                     ; term of a measured Vulkan fit (src/core/cost.lisp), or nil: not measured
;;;;   :classes  (FACT ...)              ; booleans the run learns at open (at most 8): one plan for each combination
;;;;   :engines  ((ENGINE :max-bytes N :available nil) ...)   ; what moves bytes: :cpu-copy, :gpu-copy (a copy
;;;;                                     ; engine), :gpu-compute, :inline-write (data in the command stream); the
;;;;                                     ; most one call takes; nil: the host has it but it is not usable here
;;;;   :in-flight N)                     ; submissions the GPU may have in flight
;;;;
;;;; A memory may declare :ops (:clean :inv): the CPU caches it and the GPU does not snoop it (an SoC's WRITEBACK
;;;; memory). A buffer placed there owes the operations: :inv-before-cpu-read when the CPU reads what the GPU
;;;; wrote in place, :clean-before-gpu-read when the CPU writes it (BUFPLAN-BUFFER-OBLIGED).
;;;;
;;;; An import is a memory too: (NAME :where :host :cpu ... :gpu :remote :from MEMORY :align N :limit BYTES
;;;;   :ops (:clean :inv) :when FACT :available nil): MEMORY's pages made GPU-visible where they are (pinned host
;;;;   pages), at an alignment, within a limit, with the cache operations each use needs.
;;;;
;;;; (define-buffer HOST NAME :memory MEM|(:if FACT MEM MEM)|(:any-of MEM ...) :writer :gpu|:cpu :ring DEPTH
;;;;   :bytes N                          ; written a frame (a placed buffer's price)
;;;;   :size N :align N                  ; its allocation (an import needs both)
;;;;   :truth (:two-owners BITMAP)       ; the CPU and the GPU each hold some pages' newest bytes
;;;;   :mutability :immutable|:mutable   ; an immutable source needs no wait before the CPU writes it
;;;;   :writes :seq|:random              ; the CPU's writes in order or not: out of order is never write-combined
;;;;   :lifetime :submit :peak N :flushes N :granule N :bytes-available nil
;;;;                                     ; a slice each submission takes (command stream, arguments, uploads):
;;;;                                     ; a frame's peak bytes in at most N submissions (early flushes + 1),
;;;;                                     ; taken in granules; nil: its byte ring is not written yet
;;;;   :access (TERM ...)                ; what writing and reading it costs, :mem in a key its memory
;;;;   :cpu-reads ((READ :kind :value|:check :bytes N :count N :terms (TERM ...)   ; every CPU read of it
;;;;                     :shadow (TERM ...)        ; a value kept where the CPU reads it too: the writer's extra stores
;;;;                     :inline (TERM ...)        ; a value written into the command stream instead
;;;;                     :saves (TERM ...) :hit PERCENT)   ; a check: the work it skips, and how often it does
;;;;               ...)
;;;;   :layouts ((LAYOUT TERM ...) ...)) ; the layouts the writer can produce, each with the price of producing it;
;;;;                                     ; (LAYOUT :available nil :when FACT TERM ...): one it cannot write yet, or
;;;;                                     ; only where a run-time fact holds
;;;;
;;;; (define-buffer-flow HOST FLOW :from BUFFER :bytes N
;;;;   :consumers ((CONSUMER :when FACT              ; active only in the classes where FACT holds (omit: always)
;;;;                 :latency-ok FRAMES              ; how many frames late it may see the bytes (a deferred hash: 2)
;;;;                 :options ((OPTION :via :in-place|:copy|:import|:target
;;;;                                   :layouts (LAYOUT ...)          ; taken as they are
;;;;                                   :convert ((LAYOUT TERM ...) ...) ; taken through a conversion, priced
;;;;                                   :terms (TERM ...)              ; what the option costs
;;;;                                   :reads-source t                ; the CPU reads the source in place (fusable)
;;;;                                   :hold FRAMES                   ; how long it keeps the source's slot
;;;;                                   :defer t                       ; read when the slot retires, not waited for
;;;;                                   :memory MEM                    ; :via :target: the consumer's buffer's memory
;;;;                                   :when FACT :available nil)      ; nil: its mechanism is not written yet
;;;;                           ...))
;;;;                ...)
;;;;   :today ((PASS :when FACT TERM ...) ...)   ; the passes the code makes now, priced the same way
;;;;   :intermediates (BUFFER ...))              ; buffers today's passes copy through
;;;;
;;;; (define-buffer-copy HOST COPY :from BUFFER :to BUFFER :bytes (MIN MAX)  ; a copy whose size the run knows
;;;;   :when FACT                                   ; read only in the classes where FACT holds (omit: always)
;;;;   :options ((OPTION :engine ENGINE :terms (TERM ...) :when FACT :available nil
;;;;                     :import :src|:dst|(:src :dst)    ; that end reached through its memory's import
;;;;                     :write-in-place t                ; the source's writer writes the destination instead
;;;;                     :reuse-of OTHER :check (TERM ...) :hit PERCENT   ; OTHER skipped when the content was
;;;;                                                      ; copied before: the check always, OTHER on a miss
;;;;                     :moves :span|:dirty) ...)        ; by runs (BUFPLAN-RUNS-CASE): the bytes it moves
;;;;   :today OPTION)                               ; the option the code takes now
;;;;   In a copy's TERM, :src and :dst in a key stand for the source's and destination's memory (an imported end:
;;;;   the import's): ((:cpu :write :dst) :bytes 1) is a rate a byte of the CPU's stores into that memory.
;;;;
;;;; A LAYOUT is (FOURCC MODIFIER), keywords: (:xr24 :linear), (:xb24 :ubwc), (:rgba8 :optimal). A TERM is
;;;; (KEY UNIT FACTOR): UNIT :bytes (the flow's bytes), :words (bytes / 4) or :n (a count), times FACTOR.
;;;;
;;;; ---- The plan ------------------------------------------------------------------------------------------------
;;;;
;;;; For each class (a combination of the host's facts) the solver tries every layout the producer can write and,
;;;; for each active consumer, every option: legal when its mechanism is available, its :when holds, and the
;;;; producer's layout is one it takes or converts; a CPU read of :wc memory is never legal. Two consumers that
;;;; both read the source in place on the CPU are fused: one read pass (its :read and :call terms counted once).
;;;; Today's passes are a candidate too. A price is a sum of terms; a term whose rate is not measured is kept as
;;;; a symbol. Two prices compare by their numbers when every rate is known, else by dominance (one is no more
;;;; than the other in every unknown term and in the known sum); a choice that needs a rate nobody measured is not
;;;; made: today's way stays, and the plan says which rate is missing. A cost in speed, never a wrong result.
;;;;
;;;; A flow no consumer reads in a class is elided there, today's passes with it.
;;;;
;;;; Native layouts first: a conversion is taken only where a consumer forces it. Of the legal candidates, those
;;;; with the fewest conversions are kept, whatever their price, and the others are named. A consumer's option of
;;;; :via :target has the producer write the consumer's own buffer (a display's scanout buffer, in its fourcc and
;;;; modifier): no copy, the producer's buffer not written. Legal when the producer's writer reaches the buffer's
;;;; :memory and the layout is one it takes; one target a plan, and another consumer that reads the source on the
;;;; CPU reads the target, so its memory must be CPU-readable.
;;;;
;;;; A copy's plan is an engine by size. An option is legal when its mechanism is available, its :when holds, the
;;;; host has its engine, and the engine reaches both memories: the CPU's (:cpu-copy) cannot read :wc or :none
;;;; memory nor write :none; a GPU's (:gpu-copy, :gpu-compute) cannot reach a memory the GPU cannot (:gpu :none);
;;;; :inline-write reads the source on the CPU and is legal up to its :max-bytes. Each option's price is a line in
;;;; the bytes (its :n terms the launch). With every rate measured, the cheapest line at each size: the sizes
;;;; where two lines cross are the thresholds, derived, not tuned. With one unmeasured, one option for every size
;;;; that is no more than each other at both ends of their common sizes (a span copy against today's word by
;;;; word: one call against a call a word, the same bytes), else today's, and the plan names the rates. A copy
;;;; whose :when does not hold is elided. Buffers no flow or copy names are unread: their allocation is elided.
;;;;
;;;; An option that imports an end is legal when the host imports that end's memory (the import written, its :when
;;;; holding), the buffer is aligned as the import needs and its :size within the import's :limit, and, for a
;;;; destination the CPU writes, who holds each page's truth is declared. The engine then meets the import's
;;;; memory there. Without a copy's snapshot, the GPU reads a CPU-written source when the copy runs, not when it
;;;; is queued: the CPU waits on that range's fence before writing it again (:wait-before-cpu-write). Written in
;;;; place into a buffer whose truth two owners share, a run takes only the pages older on the CPU
;;;; (:older-pages-only): a run across a page newer on the CPU would overwrite it. The import's :ops add
;;;; :clean-before-gpu-read and :inv-before-cpu-read.
;;;;
;;;; A buffer's CPU reads decide which memories it may take. In each memory each read takes a way: in place
;;;; (never in :wc or :none memory), a shadow (a value the writer also keeps where the CPU reads it: the buffer
;;;; becomes write-only), inline (into the command stream, within :inline-write's :max-bytes), or, for a check
;;;; that only skips work, dropped (its read gone, the work always done; a check that never hits is dropped by
;;;; dominance, no rate needed). A memory where a read has no legal way is not legal. The buffer of (:any-of ...)
;;;; takes the cheapest legal memory no more than every other, else today's (the first), and the plan names the
;;;; rates that decide. Where today's own reads break a fact (a CPU read of write-combined memory), the plan says
;;;; so and takes a legal way.
;;;;
;;;; Strategies, per consumer: native (the consumer takes the producer's layout, in place or by import: no copy),
;;;; target (the producer writes the consumer's buffer), copy (a copy into the consumer in the same layout),
;;;; convert (a copy that changes the layout), fused (a read folded into another consumer's pass), today. Buffers of :intermediates the plan does not use are elided.
;;;;
;;;; ---- The check -----------------------------------------------------------------------------------------------
;;;;
;;;; BUFPLAN-CHECK proves a plan's ordering for a bounded run: every interleaving of the GPU's writes, its
;;;; retirements, the consumers' reads and releases over DEPTH + 2 frames of a ring of DEPTH slots, with N in
;;;; flight. It fails a read before the GPU's write retired (unless the plan waits on the fence), and a write into
;;;; a slot a consumer of an older frame still holds (unless the plan waits for its release). The obligations a
;;;; plan carries: :fence-before-read when a consumer reads what the GPU wrote, :release-before-reuse when one
;;;; holds the slot past its read.
;;;;
;;;; BUFPLAN-CHECK-IN-PLACE proves an imported end's obligations: every interleaving of copies queued, run (in
;;;; order, up to the host's in-flight depth) and CPU writes of their pages. It fails a run that reads a page the
;;;; CPU wrote after the copy was queued, and a run written back over a page newer on the CPU, unless the
;;;; obligations prevent it. The copy's table prints both for every legal option that imports.
;;;;
;;;; ---- Written in place, and where a buffer is placed --------------------------------------------------------
;;;;
;;;; A copy's option of :write-in-place t has the source's writer write straight into the destination's mapping:
;;;; the copy and the source's array go. Legal when the source's writer is the CPU, the CPU reaches the
;;;; destination, and, where the destination is write-combined, the CPU writes in order (not :writes :random);
;;;; the destination's own CPU reads decide its memory as before (a read of what was written in place is
;;;; shadowed there). Its bytes are the destination's slot until the GPU's read retired: :release-before-reuse,
;;;; proved by the ring check. A copy's end of (:any-of ...) is in the memory the plan places it in.
;;;;
;;;; A memory may carry :when FACT (legal only where a run-time fact holds: all of a device's memory visible to
;;;; the CPU, a fast enough link) and :limit BYTES (a mapped window, or the share of it a backend lets one buffer
;;;; take): a buffer is placed there only within it, its :size declared. Reads by every invocation of a batch
;;;; are an :access term whose factor is the invocations: the placement weighs them like any other.
;;;;
;;;; ---- Deferred reads, and dirty runs or their span -------------------------------------------------------------
;;;;
;;;; A flow's option of :defer t reads the slot when its fence retires instead of waiting on it: legal when the
;;;; consumer's :latency-ok is at least the source's ring depth (the frames a slot may take to retire). It drops
;;;; the stall of today's wait (a term the backend prices) and carries :read-at-retire (the fence kept per slot).
;;;;
;;;; A copy of dirty granules (a readback of the pages wanted) may move their span, first to last (one launch,
;;;; the clean bytes between too), or each run (a launch a run, only the dirty bytes). An option declares which
;;;; (:moves) and prices a run with a TERM of unit :runs. The solver takes an option no more than every other at
;;;; every volume (dirty <= span, runs >= 1) by dominance, with no rate; with every rate measured, the lines are
;;;; compared at run time on the run's span, dirty bytes and runs (BUFPLAN-RUNS-CASE); else today's stays and the
;;;; plan names the rates.
;;;;
;;;; ---- Passes: barriers by hazard, what a launch makes stale; residency ----------------------------------------
;;;;
;;;; (define-buffer-pass HOST PASS :reads (BUFFER ...) :writes (BUFFER | (BUFFER :region|:all) ...) :agent :gpu|:cpu)
;;;; A pass is a kind of launch (a rect copy, a batch of draws, the picture) and what it touches. Between two
;;;; passes the barrier follows from their hazards, not from habit: none when the later one neither reads what
;;;; the earlier writes nor writes what it reads or writes; :wait (an execution dependency) when it only writes
;;;; what the earlier reads; :visible when it reads or writes what the earlier wrote; :host when the later is
;;;; the CPU's. The host's :barrier-today names what the code emits after every pass now; the table counts the
;;;; pairs that need less. A pass makes stale only the tracked copies of the buffers it writes, of the region its
;;;; launch names (:region) or all (:all): a dispatch that writes the picture does not clear the digests of the
;;;; GS's memory.
;;;;
;;;; A buffer leaves the per-submission list (always valid in the GPU's address space) when the host's
;;;; :always-valid mapping is usable (t; nil: not written; absent: none) and the buffer is not :exported to
;;;; another process nor in an imported memory. The host's (:submit :handle) rate prices each listed handle, and
;;;; :submits a frame how many lists.
;;;;
;;;; ---- Rings of submissions ------------------------------------------------------------------------------------
;;;;
;;;; A buffer of :lifetime :submit is taken by each submission. Today's way (:slots) gives it :ring slices of a
;;;; frame's peak; a submission takes a whole slice, so an early flush takes the next and, with the ring full,
;;;; waits on the oldest in the middle of a frame. A byte ring (:bytes) gives each submission its own bytes after
;;;; the head, freed at its own fence: submissions on one queue run in order, so the CPU waits only where the
;;;; head would write over bytes whose fence has not retired (:wait-on-wrap), and on a submit table of the
;;;; fences in flight. The solver sizes it (the in-flight depth's frames at peak, a table of their submissions),
;;;; runs both ways with the GPU as slow as the frame's own throttle lets it, and takes the way with fewer waits
;;;; beyond the frame's, then less memory; ties keep today's. The table prints each way, and the check: the
;;;; plan's way without its wait writes over a submission in flight.
;;;;
;;;; ---- What a backend's code writes -----------------------------------------------------------------------------
;;;;
;;;; (bufplan-case (HOST FLOW CONSUMER) (OPTION form ...) ... (:fused form ...) (:today form ...))
;;;;   expands to the clause of the option the plan chose; :fused is taken when the consumer's read is fused into
;;;;   another's pass; :today when the plan keeps today's passes. When the choice differs between classes, it
;;;;   expands to a switch on the class the run set; else to the one clause, with no test.
;;;; (bufplan-copy-case (HOST COPY BYTES) (OPTION form ...) ... (:elide form ...))
;;;;   expands to the clause of the option the plan chose at BYTES: a test of BYTES against each threshold, none
;;;;   when one option takes every size; switched on the class where the classes differ.
;;;; (bufplan-read-case (HOST BUFFER READ) (:in-place form ...) (:shadow ...) (:inline ...) (:drop ...))
;;;;   the clause of the way the plan chose for READ of BUFFER.
;;;; (bufplan-memory-case (HOST BUFFER) (MEMORY form ...) ...)   the memory the plan placed BUFFER in.
;;;; (bufplan-copy-obliged (HOST COPY) OBLIGATION)   t when the run's class lets COPY's plan take an option that
;;;;   carries OBLIGATION, else nil: where the CPU writes the source, it waits on the range's fence under it.
;;;; (bufplan-imported (HOST BUFFER))     t when a copy's plan in the run's class may reach BUFFER through its
;;;;   memory's import: the backend imports it at open.
;;;; (bufplan-memory-align (HOST MEMORY))  the declared byte alignment of MEMORY, a constant
;;;; (bufplan-memory-limit (HOST MEMORY))  the declared byte limit of MEMORY, a constant or nil
;;;; (bufplan-runs-case (HOST COPY SPAN DIRTY RUNS) (OPTION form ...) ...)   the option for a run of SPAN bytes
;;;;   first to last, DIRTY bytes in RUNS runs: one clause, or a comparison of the measured lines at run time.
;;;; (bufplan-barrier (HOST A B))           the barrier pass B needs after pass A (:none :wait :visible :host)
;;;; (bufplan-invalidates (HOST PASS BUFFER))  what PASS makes stale of BUFFER (:none :region :all)
;;;; (bufplan-always-valid (HOST BUFFER))   t when BUFFER leaves the per-submission list
;;;; (bufplan-ring-case (HOST BUFFER) (:slots form ...) (:bytes form ...))   the way of ring buffer BUFFER;
;;;;   (bufplan-ring-size (HOST BUFFER)) its bytes and (bufplan-ring-fences (HOST BUFFER)) its submit table.
;;;; (bufplan-set-class HOST FACT VALUE)   at open: the run's fact (VALUE 0 or 1)
;;;;
;;;; ---- Counters -------------------------------------------------------------------------------------------------
;;;;
;;;; (bufplan-count (HOST NAME . PATH) BYTES)       a move's bytes and one call; PATH is a copy's option, or a
;;;;                                                ; flow's consumer and option, or :today and a pass
;;;; (bufplan-sample (HOST NAME . PATH) BYTES NS)   the same, timed by the backend's clock: the sums of a line
;;;; (bufplan-counter-report [HOST])                bytes and calls by way; a timed copy's line (launch + rate a
;;;;                                                ; byte) and the unmeasured rates of its terms it gives
;;;;
;;;; docs/zerocopy.md is not written yet: the design is in the PR that adds this file.

(in-package :core)

(declaim (type (simple-array u8 (32)) *bufplan-classes*))
(defvar *bufplan-classes* (make-array 32 :element-type 'u8 :initial-element 0)
  "each host's class (by its index): the bits of its facts the run set at open")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *bufplan-hosts* nil "((host :index I :memories ... :rates ... :classes ... :buffers ... :flows ...) ...)")

  (defun bufplan-host (host)
    (or (cdr (assoc host *bufplan-hosts*)) (error "bufplan: no host ~S (define-buffer-host)" host)))

  (defun register-buffer-host (host props)
    (let ((old (cdr (assoc host *bufplan-hosts*))))
      (when (> (length (getf props :classes)) 8)
        (error "define-buffer-host ~S: at most 8 classes" host))
      (dolist (e (getf props :engines))
        (unless (member (car e) '(:cpu-copy :gpu-copy :gpu-compute :inline-write))
          (error "define-buffer-host ~S: engine ~S is not :cpu-copy, :gpu-copy, :gpu-compute or :inline-write"
                 host (car e))))
      (dolist (m (getf props :memories))
        (unless (member (getf (cdr m) :where) '(:host :device))
          (error "define-buffer-host ~S: memory ~S is not :where :host or :device" host (car m)))
        (unless (member (getf (cdr m) :cpu) '(:cached :wc :none))
          (error "define-buffer-host ~S: memory ~S's :cpu is not :cached, :wc or :none" host (car m))))
      (setq *bufplan-hosts*
            (cons (cons host (list* :index (if old (getf old :index) (length *bufplan-hosts*))
                                    :buffers nil :flows nil :copies nil :passes nil props))
                  (remove host *bufplan-hosts* :key #'car)))
      (when (> (length *bufplan-hosts*) 32)
        (error "bufplan: at most 32 hosts"))
      host))

  (defun bufplan-put (host key name props)
    (let* ((h (bufplan-host host)) (l (remove name (getf h key) :key #'car)))
      (setf (getf (cdr (assoc host *bufplan-hosts*)) key) (append l (list (cons name props))))
      name))

  (defun bufplan-memory (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :memories)))
        (error "bufplan ~S: no memory ~S" host name)))

  (defun bufplan-buffer (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :buffers)))
        (error "bufplan ~S: no buffer ~S" host name)))

  (defun bufplan-buffer-memory (host buffer facts)
    "the name of BUFFER's memory under FACTS: its :memory, or of (:if FACT A B) A when FACT holds, else B"
    (let ((m (getf buffer :memory)))
      (cond ((and (consp m) (eq (car m) :if)) (if (member (second m) facts) (third m) (fourth m)))
            ((and (consp m) (eq (car m) :any-of)) (second m))   ; placed by BUFPLAN-READS-SOLVE; today's first
            (t m))))

  (defun bufplan-flow (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :flows)))
        (error "bufplan ~S: no flow ~S" host name)))

  ;; ---- prices ----------------------------------------------------------------------------------------------

  (defun bufplan-fit-rate (model command group)
    "femtoseconds a byte of the :bytes term of MODEL's measured GPU fit of COMMAND in GROUP, or nil"
    (let* ((m (and (fboundp 'find-cost-model) (find-cost-model model nil)))
           (e (and m (find (cons command group) (costm-commands m) :key #'car :test #'equal)))
           (term (and e (assoc :bytes (getf (second e) :terms)))))
      (and term (round (* (second term) 1000000)))))

  (defun bufplan-rate (host key)
    "HOST's rate of KEY (femtoseconds), or nil when it is not measured"
    (let ((r (second (assoc key (getf (bufplan-host host) :rates) :test #'equal))))
      (if (and (consp r) (eq (car r) :fit)) (apply #'bufplan-fit-rate (cdr r)) r)))

  (defun bufplan-terms (terms bytes)
    "TERMS ((key unit factor) ...) for a flow of BYTES -> ((key . count) ...), like keys added"
    (let ((out nil) (by-key (make-hash-table :test 'equal)))
      (dolist (tm terms (nreverse out))
        (destructuring-bind (key unit factor) tm
          (let ((n (* factor (ecase unit (:bytes bytes) (:words (floor bytes 4)) ((:n :runs) 1))))
                (entry (gethash key by-key)))
            (if entry
                (setf (cdr entry) (+ (cdr entry) n))
                (let ((pair (cons key n)))
                  (setf (gethash key by-key) pair)
                  (push pair out))))))))

  (defun bufplan-add (a b)
    (let ((out nil) (by-key (make-hash-table :test 'equal)))
      (dolist (c a)
        (let ((pair (cons (car c) (cdr c))))
          (setf (gethash (car c) by-key) pair)
          (push pair out)))
      (dolist (c b (nreverse out))
        (let ((entry (gethash (car c) by-key)))
          (if entry
              (setf (cdr entry) (+ (cdr entry) (cdr c)))
              (let ((pair (cons (car c) (cdr c))))
                (setf (gethash (car c) by-key) pair)
                (push pair out)))))))

  (defun bufplan-split (host counts)
    "-> the known femtoseconds of COUNTS, and the unknown ((key . count) ...)"
    (let ((known 0) (unknown nil))
      (dolist (c counts)
        (let ((r (bufplan-rate host (car c))))
          (if r (setq known (+ known (* r (cdr c)))) (push c unknown))))
      (values known (reverse unknown))))

  (defun bufplan-le (host a b)
    "-> :yes when price A is no more than B, :no when it is more, :unknown when an unmeasured rate decides"
    (multiple-value-bind (ka ua) (bufplan-split host a)
      (multiple-value-bind (kb ub) (bufplan-split host b)
        (if (and (null ua) (null ub))
            (if (<= ka kb) :yes :no)
            (let ((ha (make-hash-table :test 'equal)) (hb (make-hash-table :test 'equal))
                  (keys nil) (seen (make-hash-table :test 'equal)))
              (dolist (e ua)
                (setf (gethash (car e) ha) (cdr e))
                (unless (gethash (car e) seen) (setf (gethash (car e) seen) t) (push (car e) keys)))
              (dolist (e ub)
                (setf (gethash (car e) hb) (cdr e))
                (unless (gethash (car e) seen) (setf (gethash (car e) seen) t) (push (car e) keys)))
              (let ((all-le t) (all-ge t) (any-gt nil))
                (dolist (k keys)
                  (let ((va (gethash k ha 0)) (vb (gethash k hb 0)))
                    (when (> va vb) (setq all-le nil any-gt t))
                    (when (< va vb) (setq all-ge nil))))
                (cond ((and (<= ka kb) all-le) :yes)
                      ((and (> ka kb) all-ge) :no)
                      ((and (>= ka kb) all-ge any-gt) :no)
                      (t :unknown))))))))

  ;; ---- the solver ------------------------------------------------------------------------------------------

  (defun bufplan-class-facts (host class)
    "the facts true in CLASS (a bitmask over HOST's :classes)"
    (loop for f in (getf (bufplan-host host) :classes) for i from 0
          when (logbitp i class) collect f))

  (defun bufplan-holds (when facts)
    (or (null when) (member when facts)))

  (defun bufplan-option-for (host flow consumer option layout facts)
    "-> (strategy counts) for OPTION of CONSUMER when the producer writes LAYOUT, or (nil why)"
    (let* ((p (cdr option)) (bytes (getf flow :bytes))
           (src (bufplan-buffer host (getf flow :from)))
           (mem (bufplan-memory host (bufplan-buffer-memory host src facts)))
           (late (getf (cdr (assoc consumer (getf flow :consumers))) :latency-ok 0))
           (ring (or (getf src :ring) 1)))
      (cond ((null (getf p :available t))
             (list nil "its mechanism is not written yet"))
            ;; deferred: read when the slot retires, up to the ring's depth of frames after it was written
            ((and (getf p :defer) (< late ring))
             (list nil (format nil "may see it ~D frames late, the slot retires up to ~D later" late ring)))
            ((not (bufplan-holds (getf p :when) facts))
             (list nil (format nil "needs ~(~A~)" (getf p :when))))
            ((eq (getf p :via) :target)
             ;; the producer writes the consumer's own buffer (a display's scanout buffer): no copy
             (let* ((tm (bufplan-memory host (getf p :memory))) (writer (getf src :writer))
                    (bad (cond ((and (eq writer :gpu) (eq (getf tm :gpu) :none)) "the GPU cannot reach its memory")
                               ((and (eq writer :cpu) (eq (getf tm :cpu) :none)) "the CPU cannot reach its memory")
                               ((and (eq writer :cpu) (eq (getf tm :cpu) :wc) (eq (getf src :writes) :random))
                                "the CPU writes out of order, its memory is write-combined"))))
               (cond (bad (list nil bad))
                     ((member layout (getf p :layouts) :test #'equal) (list :target (bufplan-terms (getf p :terms) bytes)))
                     (t (list nil (format nil "takes no ~(~A~)/~(~A~) layout" (first layout) (second layout)))))))
            ((and (getf p :reads-source) (eq (getf mem :cpu) :wc))
             (list nil "a CPU read of write-combined memory"))
            ((and (getf p :reads-source) (eq (getf mem :cpu) :none))
             (list nil "the CPU cannot reach the source"))
            ((member layout (getf p :layouts) :test #'equal)
             (list (if (eq (getf p :via) :copy) :copy :native) (bufplan-terms (getf p :terms) bytes)))
            ((assoc layout (getf p :convert) :test #'equal)
             (list :convert (bufplan-terms (append (getf p :terms) (cdr (assoc layout (getf p :convert) :test #'equal)))
                                           bytes)))
            (t (list nil (format nil "takes no ~(~A~)/~(~A~) layout" (first layout) (second layout)))))))

  (defun bufplan-fuse (choices)
    "CHOICES ((consumer option strategy counts reads-source) ...): the second and later consumers that read the
     source on the CPU in place lose their :read and :call counts (one pass) -> the choices, fused ones marked"
    (let ((first nil))
      (mapcar (lambda (c)
                (destructuring-bind (consumer option strategy counts reads) c
                  (cond ((not reads) c)
                        ((not first) (setq first consumer) c)
                        (t (list consumer option :fused
                                 (remove-if (lambda (k) (and (consp (car k))
                                                             (or (eq (first (car k)) :call)
                                                                 (and (eq (first (car k)) :cpu) (eq (second (car k)) :read)))))
                                            counts)
                                 reads first)))))
              choices)))

  (defun bufplan-target-why (host flow pp)
    "why the combination PP ((consumer option strategy counts reads-source) ...) cannot be, or nil: one consumer's
     buffer is the producer's target; then there is one target, and the others that read the source on the CPU
     read that buffer: its memory must be one the CPU reads (not write-combined, not out of reach)"
    (let ((targets (remove-if-not (lambda (ch) (eq (third ch) :target)) pp)))
      (cond ((null targets) nil)
            ((cdr targets) "two consumers' buffers cannot both be the producer's target")
            (t (let* ((tc (first targets))
                      (o (assoc (second tc) (getf (cdr (assoc (first tc) (getf flow :consumers))) :options)))
                      (tm (bufplan-memory host (getf (cdr o) :memory)))
                      (reader (find-if (lambda (ch) (and (not (eq ch tc)) (fifth ch))) pp)))
                 (when (and reader (member (getf tm :cpu) '(:wc :none)))
                   (format nil "~(~A~) ~(~A~) reads ~(~A~)'s target on the CPU, in ~(~A~) memory" (first reader)
                           (second reader) (first tc) (getf (cdr o) :memory))))))))

  (defun bufplan-candidates (host flowname facts)
    "every legal plan of FLOWNAME under FACTS: ((layout choices counts) ...), and the reasons of the illegal ones"
    (let* ((flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (active (remove-if-not (lambda (c) (bufplan-holds (getf (cdr c) :when) facts)) (getf flow :consumers)))
           (out nil) (why nil))
      (dolist (row (getf src :layouts))
        (let* ((layout (car row)) (partial (list nil))
               (props (let ((r (cdr row)) (pout nil))
                        (loop while (keywordp (car r)) do (push (car r) pout) (push (cadr r) pout) (setq r (cddr r)))
                        (nreverse pout)))
               (lay (cons layout (nthcdr (length props) (cdr row))))
               (row-why (cond ((null (getf props :available t)) "the producer cannot write it yet")
                              ((not (bufplan-holds (getf props :when) facts))
                               (format nil "the producer writes it only under ~(~A~)" (getf props :when))))))
          (when row-why
            (push (format nil "~(~A~)/~(~A~): ~A" (first layout) (second layout) row-why) why)
            (setq partial nil))
          ;; every combination of one legal option a consumer
          (dolist (c (and (not row-why) active))
            (let ((next nil))
              (dolist (o (getf (cdr c) :options))
                (destructuring-bind (strategy x) (bufplan-option-for host flow (car c) o layout facts)
                  (if strategy
                      (dolist (pp partial)
                        (push (append pp (list (list (car c) (car o) strategy x (getf (cdr o) :reads-source)))) next))
                      (pushnew (format nil "~(~A~) ~(~A~) for ~(~A~)/~(~A~): ~A" (car c) (car o) (first layout)
                                       (second layout) x)
                               why :test #'string=))))
              (setq partial (nreverse next))))
          (dolist (pp partial)
            (let ((tw (bufplan-target-why host flow pp)))
              (if tw
                  (pushnew (format nil "~(~A~)/~(~A~): ~A" (first layout) (second layout) tw) why :test #'string=)
                  (let* ((choices (bufplan-fuse pp))
                         (counts (reduce #'bufplan-add (mapcar #'fourth choices)
                                         :initial-value (bufplan-terms (cdr lay) (getf flow :bytes)))))
                    (push (list layout choices counts) out)))))))
      (values (nreverse out) (nreverse why))))

  (defun bufplan-today (host flowname facts)
    (let ((flow (bufplan-flow host flowname)) (counts nil))
      (dolist (pass (getf flow :today) counts)
        (let* ((p (cdr pass)) (when (and (eq (car p) :when) (second p)))
               (terms (if (eq (car p) :when) (cddr p) p)))
          (when (bufplan-holds when facts)
            (setq counts (bufplan-add counts (bufplan-terms terms (getf flow :bytes)))))))))

  (defun bufplan-conversions (cand)
    "the consumers of candidate CAND (layout choices counts) that take the producer's layout through a conversion"
    (count-if (lambda (ch) (eq (third ch) :convert)) (second cand)))

  (defun bufplan-solve (host flowname class)
    "the plan of FLOWNAME in CLASS: (:layout L :choices ((consumer option strategy counts ...) ...) :counts C
     :today-counts T :note why-today-stays :rejected (why ...)). The cheapest candidate that is no more than
     every other and than today's; today's when an unmeasured rate decides"
    (let ((facts (bufplan-class-facts host class)) (today nil))
      (setq today (bufplan-today host flowname facts))
      (unless (some (lambda (c) (bufplan-holds (getf (cdr c) :when) facts)) (getf (bufplan-flow host flowname) :consumers))
        ;; no reader in this class: the flow is elided, today's passes with it
        (return-from bufplan-solve (list :elided t :counts nil :today-counts today)))
      (multiple-value-bind (cands why) (bufplan-candidates host flowname facts)
        ;; conversion only where a consumer forces it: the candidates with the fewest conversions, whatever
        ;; their price (a layout taken natively is always preferred)
        (let ((least (and cands (reduce #'min (mapcar #'bufplan-conversions cands)))))
          (dolist (c cands)
            (when (> (bufplan-conversions c) least)
              (dolist (ch (second c))
                (when (eq (third ch) :convert)
                  (pushnew (format nil "~(~A~) ~(~A~) for ~(~A~)/~(~A~): converts, and fewer conversions are legal"
                                   (first ch) (second ch) (first (first c)) (second (first c)))
                           why :test #'string=)))))
          (setq cands (remove-if (lambda (c) (> (bufplan-conversions c) least)) cands)))
        (let ((best nil) (note nil))
          (dolist (c cands)
            (when (and (eq (bufplan-le host (third c) today) :yes)
                       (every (lambda (o) (or (eq o c) (eq (bufplan-le host (third c) (third o)) :yes))) cands))
              (unless best (setq best c))))
          (unless best
            (setq note (if cands
                           (let ((u nil))
                             (dolist (c cands)
                               (dolist (k (nth-value 1 (bufplan-split host (third c))))
                                 (pushnew (car k) u :test #'equal)))
                             (format nil "an unmeasured rate decides:~{ ~A~}"
                                     (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) (reverse u))))
                           "no legal candidate")))
          (list :layout (and best (first best)) :choices (and best (second best)) :counts (if best (third best) today)
                :today-counts today :note note :rejected why
                ;; the legal ways not chosen: (consumer . option)
                :dearer (let ((alt nil))
                          (dolist (c cands (reverse alt))
                            (dolist (ch (second c))
                              (unless (and best (find-if (lambda (b) (and (eq (first b) (first ch)) (eq (second b) (second ch))))
                                                         (second best)))
                                (pushnew (cons (first ch) (second ch)) alt :test #'equal))))))))))

  (defun bufplan-obligations (host flowname plan)
    "the sync a plan carries: :fence-before-read (the GPU writes what a consumer reads), :release-before-reuse
     (the slot is written again only after its consumers let it go: at their read, or HOLD frames later)"
    (let* ((flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (holds (mapcar (lambda (ch)
                            (let* ((c (assoc (first ch) (getf flow :consumers)))
                                   (o (assoc (second ch) (getf (cdr c) :options))))
                              (or (getf (cdr o) :hold) 0)))
                          (getf plan :choices))))
      (declare (ignore holds))
      ;; a consumer reads the slot, so the ring waits for it before the slot is written again; a GPU writer's
      ;; bytes are read after its fence
      (append (and (eq (getf src :writer) :gpu) (list :fence-before-read))
              (list :release-before-reuse)
              ;; a deferred read: the fence is tracked per slot and read at its retire, never waited on
              (and (some (lambda (ch)
                           (let* ((c (assoc (first ch) (getf flow :consumers)))
                                  (o (assoc (second ch) (getf (cdr c) :options))))
                             (getf (cdr o) :defer)))
                         (getf plan :choices))
                   (list :read-at-retire)))))

  ;; ---- the check -------------------------------------------------------------------------------------------

  (defun bufplan-check (depth in-flight hold obligations)
    "every interleaving of DEPTH + 2 frames through a ring of DEPTH slots, IN-FLIGHT on the GPU at most, a consumer
     holding a slot HOLD frames past its read, under OBLIGATIONS -> (:ok states) or (:violation what frame)"
    (let* ((n (+ depth 2)) (seen (make-hash-table :test 'equal)) (bad nil)
           (fence (member :fence-before-read obligations))
           (release (member :release-before-reuse obligations)))
      ;; a frame's state: bit 0 written, 1 retired, 2 read, 3 released (15: through)
      (labels ((has (s f b) (logbitp b (nth f s)))
               (with-bit (s f b) (let ((c (copy-list s))) (setf (nth f c) (logior (nth f c) (ash 1 b))) c))
               (busy (s) (loop for g below n count (and (has s g 0) (not (has s g 1)))))
               ;; the events of frame F that may happen in S: (bit . violation-or-nil)
               (events (s f)
                 (let ((out nil) (old (- f depth)))
                   ;; the GPU writes frame F into slot F mod DEPTH, after frame F - 1, within IN-FLIGHT, once the
                   ;; slot's older frame retired (and was let go, under :release-before-reuse)
                   (when (and (not (has s f 0)) (or (= f 0) (has s (1- f) 0)) (< (busy s) in-flight)
                              (or (< old 0) (and (has s old 1) (or (not release) (has s old 3)))))
                     (push (cons 0 (and (>= old 0) (not (has s old 3)) "a write into a slot a consumer still holds"))
                           out))
                   (when (and (has s f 0) (not (has s f 1)) (or (= f 0) (has s (1- f) 1)))
                     (push (cons 1 nil) out))
                   (when (and (has s f 0) (not (has s f 2)) (or (not fence) (has s f 1)))
                     (push (cons 2 (and (not (has s f 1)) "a read before the GPU's write retired")) out))
                   (when (and (has s f 2) (not (has s f 3)) (or (= hold 0) (>= (+ f hold) n) (has s (+ f hold) 2)))
                     (push (cons 3 nil) out))
                   out))
               (walk (s)
                 (unless (or bad (gethash s seen))
                   (setf (gethash s seen) t)
                   (let ((any nil))
                     (dotimes (f n)
                       (dolist (e (events s f))
                         (setq any t)
                         (cond (bad)
                               ((cdr e) (setq bad (list :violation (cdr e) f)))
                               (t (walk (with-bit s f (car e)))))))
                     ;; nothing can happen and a frame is not through: the ring cannot move
                     (when (and (not any) (not bad) (some (lambda (x) (/= x 15)) s))
                       (setq bad (list :violation "the ring cannot move: too few slots for the holds"
                                       (position-if (lambda (x) (/= x 15)) s))))))))
        (walk (make-list n :initial-element 0))
        (or bad (list :ok (hash-table-count seen))))))

  ;; ---- the table -------------------------------------------------------------------------------------------

  (defun bufplan-counts-string (host counts)
    (multiple-value-bind (known unknown) (bufplan-split host counts)
      (let ((us (mapcar (lambda (u) (format nil "~D ~(~{~A~^-~}~)" (cdr u) (car u))) unknown)))
        (cond ((null us) (format nil "~D fs" known))
              ((= known 0) (format nil "~{~A~^ + ~}" us))
              (t (format nil "~D fs~{ + ~A~}" known us))))))

  (defun bufplan-table (host flowname)
    "print FLOWNAME's plan in every class of HOST: each consumer's strategy, the price against today's, the
     intermediates elided, the obligations and the check"
    (let* ((h (bufplan-host host)) (flow (bufplan-flow host flowname))
           (src (bufplan-buffer host (getf flow :from)))
           (nclass (ash 1 (length (getf h :classes)))))
      (format t "~(~A~) ~(~A~): ~D bytes from ~(~A~)~%" host flowname (getf flow :bytes) (getf flow :from))
      (dotimes (class nclass)
        (let* ((facts (bufplan-class-facts host class)) (plan (bufplan-solve host flowname class)))
          (format t "  class~{ ~(~A~)~}~A:~%" facts (if facts "" " (none)"))
          (cond
            ((getf plan :elided)
             (format t "    elided: no consumer reads it (today ~A)~%"
                     (bufplan-counts-string host (getf plan :today-counts))))
            ((getf plan :choices)
              (progn
                (format t "    producer writes ~(~A~)/~(~A~)~%" (first (getf plan :layout)) (second (getf plan :layout)))
                (dolist (ch (getf plan :choices))
                  (format t "    ~(~A~): ~(~A~) (~(~A~)~A)~%" (first ch) (third ch) (second ch)
                          (if (eq (third ch) :fused) (format nil ", into ~(~A~)'s pass" (sixth ch)) "")))
                (let ((elided (remove-if (lambda (b) (find b (getf plan :choices) :key #'second))
                                         (getf flow :intermediates))))
                  (when elided (format t "    elided:~{ ~(~A~)~}~%" elided)))
                (let ((tc (find :target (getf plan :choices) :key #'third)))
                  (when tc
                    (format t "    ~(~A~) not written: the producer writes ~(~A~)'s buffer~%" (getf flow :from)
                            (first tc))))
                (format t "    price ~A, today ~A~%" (bufplan-counts-string host (getf plan :counts))
                        (bufplan-counts-string host (getf plan :today-counts)))
                (let* ((ob (bufplan-obligations host flowname plan))
                       (hold (reduce #'max (mapcar (lambda (ch)
                                                     (let* ((c (assoc (first ch) (getf flow :consumers)))
                                                            (o (assoc (second ch) (getf (cdr c) :options))))
                                                       (or (getf (cdr o) :hold) 0)))
                                                   (getf plan :choices))
                                     :initial-value 0))
                       (r (bufplan-check (or (getf src :ring) 1) (or (getf h :in-flight) 1) hold
                                        ;; a CPU writer's bytes are there when its write returns
                                        (if (eq (getf src :writer) :cpu) (cons :fence-before-read ob) ob))))
                  (format t "    obligations:~{ ~(~A~)~}~A; check ~A~%" ob (if ob "" " none")
                          (if (eq (car r) :ok)
                              (format nil "ok (~D states)" (second r))
                              (format nil "fails: ~A, frame ~D" (second r) (third r)))))))
            (t
              (format t "    today's passes stay: ~A (today ~A)~%" (getf plan :note)
                      (bufplan-counts-string host (getf plan :today-counts)))))
          (when (getf plan :choices)
            (dolist (d (getf plan :dearer)) (format t "    not taken: ~(~A~) ~(~A~): dearer~%" (car d) (cdr d))))
          (dolist (w (getf plan :rejected)) (format t "    not taken: ~A~%" w))))))

  ;; ---- copies: the engine by size --------------------------------------------------------------------------

  (defun bufplan-copy (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :copies)))
        (error "bufplan ~S: no copy ~S" host name)))

  ;; ---- imports: a memory's pages made GPU-visible where they are ---------------------------------------------

  (defun bufplan-option-imports (option)
    "the ends OPTION of a copy reaches through an import: a list of :src and :dst"
    (let ((i (getf (cdr option) :import))) (if (listp i) i (list i))))

  (defun bufplan-import-of (host memname facts)
    "-> HOST's import of memory MEMNAME under FACTS, (name . plist), and nil; or nil and why there is none to take"
    (let ((im (find-if (lambda (m) (eq (getf (cdr m) :from) memname)) (getf (bufplan-host host) :memories))))
      (cond ((null im) (values nil (format nil "the host imports no ~(~A~) memory" memname)))
            ((null (getf (cdr im) :available t))
             (values nil (format nil "its import (~(~A~)) is not written yet" (car im))))
            ((not (bufplan-holds (getf (cdr im) :when) facts))
             (values nil (format nil "its import (~(~A~)) needs ~(~A~)" (car im) (getf (cdr im) :when))))
            (t (values im nil)))))

  (defun bufplan-end-memory (host bufname facts imported)
    "-> the name of the memory an engine meets at buffer BUFNAME's end under FACTS (when IMPORTED, the import's),
     and why the import cannot be taken (nil: it can; the buffer's own memory is named then)"
    (let* ((buf (bufplan-buffer host bufname)) (mname (bufplan-placed-memory host bufname facts)))
      (if (not imported)
          (values mname nil)
          (multiple-value-bind (im why) (bufplan-import-of host mname facts)
            (let ((ip (cdr im)) (align (or (getf buf :align) 1)))
              (cond (why (values mname why))
                    ((< align (or (getf ip :align) 1))
                     (values mname (format nil "aligned to ~D bytes, its import needs ~D" align (getf ip :align))))
                    ((and (getf ip :limit) (null (getf buf :size)))
                     (values mname (format nil "its size is not declared, its import takes ~D bytes at most" (getf ip :limit))))
                    ((and (getf ip :limit) (> (getf buf :size) (getf ip :limit)))
                     (values mname (format nil "~D bytes, its import takes ~D at most" (getf buf :size) (getf ip :limit))))
                    ;; a CPU-written buffer written by the GPU in place: who holds each page's truth decides which
                    ;; pages a run may write
                    ((and (eq imported :dst) (eq (getf buf :writer) :cpu) (null (getf buf :truth)))
                     (values mname "written by the CPU, and who holds its pages' truth is not declared (:truth)"))
                    (t (values (car im) nil))))))))

  (defun bufplan-copy-ends (host copy facts &optional option)
    "-> the names of the memories COPY's engine meets at its source and destination under FACTS (an end OPTION
     imports: the import's memory), and why an import of OPTION cannot be taken (nil: it can)"
    (let ((imp (and option (bufplan-option-imports option))))
      (multiple-value-bind (s swhy) (bufplan-end-memory host (getf copy :from) facts (and (member :src imp) :src))
        (multiple-value-bind (d dwhy) (bufplan-end-memory host (getf copy :to) facts (and (member :dst imp) :dst))
          (values (list s d)
                  (cond (swhy (format nil "~(~A~): ~A" (getf copy :from) swhy))
                        (dwhy (format nil "~(~A~): ~A" (getf copy :to) dwhy))))))))

  (defun bufplan-copy-obligations (host copy option facts)
    "what taking OPTION of COPY obliges under FACTS. An imported source the CPU writes: the GPU reads it when the
     copy runs, not when it is queued (a copy's snapshot is gone), so the CPU waits on the range's fence before
     writing it again (:wait-before-cpu-write). An imported destination: the GPU writes the CPU's pages in place,
     so the CPU waits too, and when two owners share the truth a run writes only the pages older on the CPU
     (:older-pages-only). The import's coherence operations: :clean-before-gpu-read, :inv-before-cpu-read"
    (let* ((imp (bufplan-option-imports option)) (out nil)
           (src (bufplan-buffer host (getf copy :from))) (dst (bufplan-buffer host (getf copy :to))))
      (flet ((ops (buf) (getf (cdr (bufplan-import-of host (bufplan-buffer-memory host buf facts) facts)) :ops)))
        (when (member :src imp)
          (when (member :clean (ops src)) (push :clean-before-gpu-read out))
          (when (and (eq (getf src :writer) :cpu) (not (eq (getf src :mutability) :immutable)))
            (push :wait-before-cpu-write out)))
        (when (getf (cdr option) :write-in-place) (push :release-before-reuse out))
        (when (member :dst imp)
          (when (and (consp (getf dst :truth)) (eq (car (getf dst :truth)) :two-owners))
            (push :older-pages-only out))
          (when (eq (getf dst :writer) :cpu) (pushnew :wait-before-cpu-write out))
          (when (member :inv (ops dst)) (push :inv-before-cpu-read out))))
      (nreverse out)))

  (defun bufplan-check-in-place (mode depth obligations)
    "every interleaving, up to DEPTH copies in flight and DEPTH + 1 of each event, of a copy's queueing (Q), the
     GPU's run of it (X, in queue order) and a CPU write (W), under OBLIGATIONS.
     MODE :read: the GPU reads a CPU-written page in place; each run must see the page as it was when its copy
     was queued (what a copy's snapshot gave). MODE :write: the GPU writes pages back in place; page a is older on
     the CPU (the GPU's is newer: a run wants it), page b newer on the CPU; W makes a newer on the CPU. A run must
     not overwrite a page newer on the CPU. A run takes its pages when it is queued: the run of pages lo..hi,
     or, under :older-pages-only, the pages older on the CPU then. Under :wait-before-cpu-write a W waits until
     every queued run has run. -> (:ok states) or (:violation what events)"
    (let ((wait (member :wait-before-cpu-write obligations)) (older (member :older-pages-only obligations))
          (k (1+ depth)) (seen (make-hash-table :test 'equal)) (bad nil))
      ;; a state: (queued run writes page pending); page is a's owner (:gpu :cpu :both); pending: each queued and
      ;; not yet run copy's snapshot (:read) or pages (:write), the oldest first. Breadth first: a failure is
      ;; reported with its shortest interleaving
      (let ((queue (list (cons (list 0 0 0 :gpu nil) nil))) (next nil))
        (setf (gethash (list 0 0 0 :gpu nil) seen) t)
        (loop while (and queue (not bad)) do
          (dolist (item queue)
            (unless bad
              (destructuring-bind (nq nx nw page pending) (car item)
                (let ((path (cdr item)) (succ nil))
                  ;; Q
                  (when (and (< nq k) (< (- nq nx) depth))
                    (push (cons (list (1+ nq) nx nw page
                                      (append pending
                                              (list (cond
                                                      ((eq mode :read) nw)
                                                      (older (and (eq page :gpu) (list :a)))
                                                      (t (list :a :b))))))
                                (cons :q path))
                          succ))
                  ;; X
                  (when (< nx nq)
                    (let ((e (car pending)) (p (cons :x path)))
                      (cond ((and (eq mode :read) (/= e nw))
                             (setq bad (list :violation "the GPU read a page the CPU wrote after the copy was queued"
                                             (reverse p))))
                            ((and (eq mode :write) (member :b e))
                             (setq bad (list :violation "a run overwrote a page newer on the CPU" (reverse p))))
                            ((and (eq mode :write) (member :a e) (eq page :cpu))
                             (setq bad (list :violation "a run overwrote a page the CPU wrote after it was queued"
                                             (reverse p))))
                            (t (push (cons (list nq (1+ nx) nw (if (and (eq mode :write) (member :a e)) :both page)
                                                 (cdr pending))
                                           p)
                                     succ)))))
                  ;; W
                  (when (and (< nw k) (or (not wait) (= nq nx)))
                    (push (cons (list nq nx (1+ nw) (if (eq mode :write) :cpu page) pending) (cons :w path)) succ))
                  (dolist (n (reverse succ))
                    (unless (gethash (car n) seen)
                      (setf (gethash (car n) seen) t)
                      (push n next)))))))
          (setq queue (reverse next) next nil)))
        (or bad (list :ok (hash-table-count seen)))))

  (defun bufplan-copy-check (host copy option facts)
    "OPTION's obligations under FACTS and the in-place check of each end it imports -> (obligations result ...)"
    (let* ((ob (bufplan-copy-obligations host copy option facts)) (imp (bufplan-option-imports option))
           (depth (or (getf (bufplan-host host) :in-flight) 1)))
      (cons ob (append (and (member :src imp) (list (bufplan-check-in-place :read depth ob)))
                       (and (member :dst imp) (list (bufplan-check-in-place :write depth ob)))))))

  (defun bufplan-check-string (r)
    (if (eq (car r) :ok)
        (format nil "ok (~D states)" (second r))
        (format nil "fails: ~A (~(~{~A~^ ~}~))" (second r) (third r))))

  (defun bufplan-write-in-place-why (host copy src dst)
    "why the writer of COPY's source cannot write straight into its destination (memory plists SRC and DST), or
     nil: the source must be the CPU's, written in order where the destination is write-combined"
    (declare (ignore src))
    (let ((from (bufplan-buffer host (getf copy :from))))
      (cond ((not (eq (getf from :writer) :cpu)) "the source's writer is not the CPU")
            ((eq (getf dst :cpu) :none) "the CPU cannot reach the destination")
            ((and (eq (getf dst :cpu) :wc) (eq (getf from :writes) :random))
             "the CPU writes the source out of order, the destination is write-combined"))))

  (defun bufplan-write-in-place-check (host copy)
    "a copy written in place: its bytes are the destination's slot until the GPU's read of it retired. The ring
     check of the destination (its :ring, the host's in-flight depth) under :release-before-reuse"
    (let ((dst (bufplan-buffer host (getf copy :to))))
      (bufplan-check (or (getf dst :ring) 1) (or (getf (bufplan-host host) :in-flight) 1) 0
                     '(:fence-before-read :release-before-reuse))))

  (defun bufplan-copy-terms (host copy option facts)
    "OPTION's terms, :src and :dst in a key replaced by the names of the memories its engine meets at the source
     and the destination (an imported end: the import's)"
    (let ((ends (bufplan-copy-ends host copy facts option)))
      (mapcar (lambda (tm)
                (cons (mapcar (lambda (k) (case k
                                            (:src (first ends))
                                            (:dst (second ends))
                                            (t k)))
                              (first tm))
                      (cdr tm)))
              (getf (cdr option) :terms))))

  (defun bufplan-copy-counts (host copy option facts bytes)
    "OPTION's counts for BYTES. An option of :reuse-of OTHER :check (TERM ...) :hit PERCENT skips OTHER's copy when
     the source's content is one already copied (a texture decoded before): the check always, OTHER's counts the
     (100 - PERCENT) of the times it misses (rounded down)"
    (let ((of (getf (cdr option) :reuse-of)))
      (if of
          (bufplan-add (bufplan-terms (bufplan-copy-terms host copy (list (car option) :terms (getf (cdr option) :check))
                                                          facts)
                                      bytes)
                       (mapcar (lambda (c) (cons (car c) (floor (* (cdr c) (- 100 (getf (cdr option) :hit 0))) 100)))
                               (bufplan-copy-counts host copy (assoc of (getf copy :options)) facts bytes)))
          (bufplan-terms (bufplan-copy-terms host copy option facts) bytes))))

  (defun bufplan-copy-range (host copy option facts)
    (let ((of (getf (cdr option) :reuse-of)))
      (if (and of (getf (cdr option) :available t))
          (let ((r (bufplan-copy-range-1 host copy (assoc of (getf copy :options)) facts)))
            (if (first r) r (list nil (format nil "reuses ~(~A~): ~A" of (second r)))))
          (bufplan-copy-range-1 host copy option facts))))

  (defun bufplan-copy-range-1 (host copy option facts)
    "-> (lo hi): the sizes OPTION of COPY may take under FACTS, or (nil why)"
    (let* ((p (cdr option)) (engine (getf p :engine))
           (e (assoc engine (getf (bufplan-host host) :engines)))
           (ends (bufplan-copy-ends host copy facts option))
           (import-why (nth-value 1 (bufplan-copy-ends host copy facts option)))
           (src (bufplan-memory host (first ends))) (dst (bufplan-memory host (second ends)))
           (lo (first (getf copy :bytes))) (hi (second (getf copy :bytes)))
           (cap (and e (getf (cdr e) :max-bytes)))
           (cpu-read (cond ((eq (getf src :cpu) :none) "the CPU cannot reach the source")
                           ((eq (getf src :cpu) :wc) "a CPU read of write-combined memory")))
           (gpu-reach (cond ((eq (getf src :gpu) :none) "the GPU cannot reach the source")
                            ((eq (getf dst :gpu) :none) "the GPU cannot reach the destination")))
           (why (cond ((null (getf p :available t)) "its mechanism is not written yet")
                      ((not (bufplan-holds (getf p :when) facts)) (format nil "needs ~(~A~)" (getf p :when)))
                      (import-why import-why)
                      ((and (getf p :write-in-place) (bufplan-write-in-place-why host copy src dst)))
                      ((null e) (format nil "the host has no ~(~A~) engine" engine))
                      ((null (getf (cdr e) :available t)) (format nil "the host's ~(~A~) is not usable" engine))
                      ((eq engine :cpu-copy)
                       (or cpu-read (and (eq (getf dst :cpu) :none) "the CPU cannot reach the destination")))
                      ((eq engine :inline-write)
                       (or cpu-read (and (eq (getf dst :gpu) :none) "the GPU cannot reach the destination")))
                      (t gpu-reach))))
      (cond (why (list nil why))
            ((and cap (< cap lo)) (list nil (format nil "~D bytes at least, the engine takes ~D at most" lo cap)))
            (t (list lo (if cap (min cap hi) hi))))))

  (defun bufplan-copy-solve (host name class)
    "COPY's plan in CLASS: (:elided t) when nothing reads it, else (:segments ((lo hi option) ...) :note why
     :rejected (why ...) :today-bad why). With every rate measured, the cheapest option at each size: the
     thresholds are where the lines cross (derived, not tuned). With a rate unmeasured, one option for every
     size that is no more than each other at both ends of their common sizes, or today's"
    (let* ((facts (bufplan-class-facts host class)) (copy (bufplan-copy host name))
           (lo (first (getf copy :bytes))) (hi (second (getf copy :bytes))) (today (getf copy :today))
           (legal nil) (why nil) (today-bad nil))
      (unless (bufplan-holds (getf copy :when) facts)
        (return-from bufplan-copy-solve (list :elided t)))
      (dolist (o (getf copy :options))
        (let ((r (bufplan-copy-range host copy o facts)))
          (if (first r)
              (push (list (car o) (first r) (second r)) legal)
              (progn (when (eq (car o) today) (setq today-bad (second r)))
                     (push (format nil "~(~A~): ~A" (car o) (second r)) why)))))
      ;; today's first: it wins a tie
      (setq legal (reverse legal) why (reverse why))
      (setq legal (append (remove-if-not (lambda (l) (eq (car l) today)) legal)
                          (remove-if (lambda (l) (eq (car l) today)) legal)))
      (flet ((counts (opt b) (bufplan-copy-counts host copy (assoc opt (getf copy :options)) facts b)))
        (cond
          ((null legal)
           (list :segments nil :note "no legal option" :rejected why :today-bad today-bad))
          ((every (lambda (l) (and (null (nth-value 1 (bufplan-split host (counts (car l) 0))))
                                   (null (nth-value 1 (bufplan-split host (counts (car l) 400))))))
                  legal)
           ;; each line: (option lo hi fixed slope-per-400-bytes); 400 x price(b) = 400 fixed + slope b, in integers (400:
           ;; exact for a term in words and for a reuse's whole percent)
           (let ((lines (mapcar (lambda (l)
                                  (let ((f (bufplan-split host (counts (car l) 0))))
                                    (list (car l) (second l) (third l) f (- (bufplan-split host (counts (car l) 400)) f))))
                                legal))
                 (starts (list lo)) (segs nil))
             (dolist (a lines)
               (when (< (third a) hi) (push (+ (third a) 1) starts))
               (dolist (b lines)
                 ;; a's line rises above b's past their crossing: the first size there starts a segment
                 (let ((den (- (fifth a) (fifth b))))
                   (when (> den 0)
                     (let ((x (+ (floor (* 400 (- (fourth b) (fourth a))) den) 1)))
                       (when (and (> x lo) (<= x hi)) (push x starts)))))))
             (setq starts (sort (remove-duplicates starts) #'<))
             (do ((r starts (cdr r))) ((null r))
               (let ((s (car r)) (e (if (cdr r) (- (cadr r) 1) hi)) (best nil) (bp 0))
                 (dolist (l lines)
                   (when (and (<= (second l) s) (<= s (third l)))
                     (let ((p (+ (* 400 (fourth l)) (* (fifth l) s))))
                       (when (or (null best) (< p bp)) (setq best (car l) bp p)))))
                 (if (and segs (eq (third (car segs)) best))
                     (setf (second (car segs)) e)
                     (push (list s e best) segs))))
             (list :segments (reverse segs) :rejected why :today-bad today-bad)))
          (t
           (let ((pick nil) (unknown nil))
             (dolist (c legal)
               (when (and (null pick) (= (second c) lo) (= (third c) hi)
                          (every (lambda (o)
                                   (or (eq o c)
                                       (and (eq (bufplan-le host (counts (car c) (second o)) (counts (car o) (second o))) :yes)
                                            (eq (bufplan-le host (counts (car c) (third o)) (counts (car o) (third o))) :yes))))
                                 legal))
                 (setq pick (car c))))
             (if pick
                 (list :segments (list (list lo hi pick)) :rejected why :today-bad today-bad)
                 (progn
                   (dolist (c legal)
                     (dolist (k (nth-value 1 (bufplan-split host (counts (car c) hi))))
                       (pushnew (car k) unknown :test #'equal)))
                   (list :segments (and (not today-bad) (list (list lo hi today)))
                         :note (format nil "an unmeasured rate decides:~{ ~A~}"
                                       (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) (reverse unknown)))
                         :rejected why :today-bad today-bad)))))))))

  (defun bufplan-copy-table (host name)
    "print COPY's plan in every class of HOST: the option at each size, its price at the ends, today's"
    (let* ((h (bufplan-host host)) (copy (bufplan-copy host name)) (today (getf copy :today))
           (nclass (ash 1 (length (getf h :classes)))))
      (format t "~(~A~) ~(~A~): ~D..~D bytes from ~(~A~) to ~(~A~), today ~(~A~)~%" host name
              (first (getf copy :bytes)) (second (getf copy :bytes)) (getf copy :from) (getf copy :to) today)
      (dotimes (class nclass)
        (let* ((facts (bufplan-class-facts host class)) (plan (bufplan-copy-solve host name class)))
          (format t "  class~{ ~(~A~)~}~A:~%" facts (if facts "" " (none)"))
          (flet ((price (opt b)
                   (bufplan-counts-string host (bufplan-copy-counts host copy (assoc opt (getf copy :options)) facts b))))
            (cond
              ((getf plan :elided) (format t "    elided: nothing reads it~%"))
              (t
               (when (getf plan :today-bad)
                 (format t "    today's ~(~A~) breaks a fact: ~A~%" today (getf plan :today-bad)))
               (if (getf plan :note)
                   (format t "    ~A: ~A~%" (if (getf plan :segments) "today's stays" "no plan") (getf plan :note))
                   (dolist (s (getf plan :segments))
                     (format t "    ~D..~D bytes: ~(~A~) (~(~A~)), ~A at ~D, ~A at ~D~%" (first s) (second s) (third s)
                             (getf (cdr (assoc (third s) (getf copy :options))) :engine)
                             (price (third s) (first s)) (first s) (price (third s) (second s)) (second s))))
               (when (and (null (getf plan :note)) (not (getf plan :today-bad))
                          (notevery (lambda (s) (eq (third s) today)) (getf plan :segments)))
                 (let ((lo (first (getf copy :bytes))) (hi (second (getf copy :bytes))))
                   (format t "    today ~(~A~): ~A at ~D, ~A at ~D~%" today (price today lo) lo (price today hi) hi)))
               ;; each legal option that imports an end: what taking it obliges, and the check of that
               (let ((taken (mapcar #'third (getf plan :segments))))
                 (dolist (o (getf copy :options))
                   (when (and (getf (cdr o) :write-in-place) (first (bufplan-copy-range host copy o facts)))
                     (let ((r (bufplan-write-in-place-check host copy)))
                       (format t "    ~(~A~)~A: ~(~A~) written in place into ~(~A~)~A; obliges release-before-reuse; check ~A~%"
                               (car o) (if (member (car o) taken) "" " (if taken)") (getf copy :from) (getf copy :to)
                               (if (every (lambda (x) (eq x (car o))) taken)
                                   (format nil ", ~(~A~) elided" (getf copy :from)) "")
                               (if (eq (car r) :ok) (format nil "ok (~D states)" (second r))
                                   (format nil "fails: ~A, frame ~D" (second r) (third r))))))
                   (when (and (getf (cdr o) :import) (first (bufplan-copy-range host copy o facts)))
                     (let ((r (bufplan-copy-check host copy o facts)))
                       (format t "    ~(~A~)~A obliges~{ ~(~A~)~}~A; check~{ ~A~^,~}~%" (car o)
                               (if (member (car o) taken) "" " (if taken)") (car r) (if (car r) "" " nothing")
                               (mapcar #'bufplan-check-string (cdr r)))))))
               (dolist (w (getf plan :rejected)) (format t "    not taken: ~A~%" w)))))))))

  (defun bufplan-unread-buffers (host)
    "HOST's buffers no flow and no copy names: nothing reads them, their allocation is elided"
    (let* ((h (bufplan-host host))
           (named (append (mapcar (lambda (f) (getf (cdr f) :from)) (getf h :flows))
                          (mapcan (lambda (f) (copy-list (getf (cdr f) :intermediates))) (getf h :flows))
                          (mapcan (lambda (c) (list (getf (cdr c) :from) (getf (cdr c) :to))) (getf h :copies)))))
      (remove-if (lambda (b) (member b named)) (mapcar #'car (getf h :buffers)))))

  ;; ---- CPU reads of a buffer: in place, shadowed, dropped; the buffer's memory --------------------------------

  (defun bufplan-buffer-memories (buffer facts host)
    "the memories BUFFER may be placed in under FACTS: its :any-of (today's first), else its one memory"
    (let ((m (getf buffer :memory)))
      (if (and (consp m) (eq (car m) :any-of)) (cdr m) (list (bufplan-buffer-memory host buffer facts)))))

  (defun bufplan-mem-terms (terms mem)
    "TERMS with :mem in a key replaced by the memory's name"
    (mapcar (lambda (tm) (cons (mapcar (lambda (k) (if (eq k :mem) mem k)) (first tm)) (cdr tm))) terms))

  (defun bufplan-scale (counts num den)
    "COUNTS x NUM / DEN, each count rounded down"
    (mapcar (lambda (c) (cons (car c) (floor (* (cdr c) num) den))) counts))

  (defun bufplan-read-in-place (read memname)
    "the counts of READ in place in MEMNAME (a check also does the work it fails to skip), legal or not"
    (let* ((p (cdr read)) (bytes (getf p :bytes)) (n (or (getf p :count) 1))
           (counts (bufplan-scale (bufplan-terms (bufplan-mem-terms (getf p :terms) memname) bytes) n 1)))
      (if (eq (getf p :kind) :check)
          (bufplan-add counts (bufplan-scale (bufplan-terms (bufplan-mem-terms (getf p :saves) memname)
                                                            (or (getf p :saved-bytes) bytes))
                                             (* n (- 100 (getf p :hit 0))) 100))
          counts)))

  (defun bufplan-read-ways (host read memname)
    "the legal ways of READ (a :cpu-reads entry) when its buffer is in MEMNAME: ((way counts obligation) ...),
     and the reasons of the illegal ones"
    (let* ((p (cdr read)) (mem (bufplan-memory host memname)) (bytes (getf p :bytes)) (n (or (getf p :count) 1))
           (inline (assoc :inline-write (getf (bufplan-host host) :engines)))
           (work (bufplan-terms (bufplan-mem-terms (getf p :saves) memname) (or (getf p :saved-bytes) bytes)))
           (ways nil) (why nil))
      ;; in place: the CPU reads the buffer's memory (a check also does the work it fails to skip)
      (cond ((eq (getf mem :cpu) :wc) (push "in-place: a CPU read of write-combined memory" why))
            ((eq (getf mem :cpu) :none) (push "in-place: the CPU cannot reach the memory" why))
            (t (push (list :in-place (bufplan-read-in-place read memname) nil) ways)))
      (if (eq (getf p :kind) :check)
          ;; a check whose only use is to skip work: dropped, the work always done
          (push (list :drop (bufplan-scale work n 1) nil) ways)
          (progn
            ;; a value: kept where the CPU reads it (the writer writes both), or written into the command stream
            (if (getf p :shadow)
                (push (list :shadow (bufplan-scale (bufplan-terms (getf p :shadow) bytes) n 1) :writer-writes-shadow) ways)
                (push "shadow: not bounded (no :shadow price)" why))
            (when (getf p :inline)
              (cond ((null inline) (push "inline: the host has no inline-write engine" why))
                    ((and (getf (cdr inline) :max-bytes) (> bytes (getf (cdr inline) :max-bytes)))
                     (push (format nil "inline: ~D bytes, the engine takes ~D at most" bytes (getf (cdr inline) :max-bytes))
                           why))
                    (t (push (list :inline (bufplan-scale (bufplan-terms (getf p :inline) bytes) n 1) :writer-writes-inline)
                             ways))))))
      (values (reverse ways) (reverse why))))

  (defun bufplan-pick (host ways today)
    "the way among WAYS ((way counts ...) ...) no more than every other, TODAY's first among equals -> the way and
     nil; else today's when legal, or the first, and the unmeasured rates that decide"
    (let ((order (append (remove-if-not (lambda (w) (eq (car w) today)) ways)
                         (remove-if (lambda (w) (eq (car w) today)) ways))))
      (dolist (w order)
        (when (every (lambda (o) (or (eq o w) (eq (bufplan-le host (second w) (second o)) :yes))) ways)
          (return-from bufplan-pick (values w nil))))
      (let ((u nil))
        (dolist (w ways) (dolist (k (nth-value 1 (bufplan-split host (second w)))) (pushnew (car k) u :test #'equal)))
        (values (first order) (reverse u)))))

  (defun bufplan-memory-why (host buf memname facts)
    "why buffer BUF cannot be placed in memory MEMNAME under FACTS, or nil: the memory's :when does not hold (a
     run-time fact such as all of a device's memory visible to the CPU), the buffer's :size passes the memory's
     :limit (a mapped window's size, a weight the backend sets below it), or the CPU writes the buffer out of
     order (:writes :random) and the memory is write-combined"
    (let ((mem (bufplan-memory host memname)))
      (cond ((not (bufplan-holds (getf mem :when) facts)) (format nil "needs ~(~A~)" (getf mem :when)))
            ((and (getf mem :limit) (null (getf buf :size)))
             (format nil "its size is not declared, the memory takes ~D bytes at most" (getf mem :limit)))
            ((and (getf mem :limit) (> (getf buf :size) (getf mem :limit)))
             (format nil "~D bytes, the memory takes ~D at most" (getf buf :size) (getf mem :limit)))
            ((and (eq (getf mem :cpu) :wc) (eq (getf buf :writer) :cpu) (eq (getf buf :writes) :random))
             "the CPU writes it out of order, the memory is write-combined"))))

  (defun bufplan-facts-class (host facts)
    "the class (a bitmask over HOST's :classes) in which exactly FACTS hold"
    (let ((c 0) (i 0))
      (dolist (f (getf (bufplan-host host) :classes) c)
        (when (member f facts) (setq c (logior c (ash 1 i))))
        (setq i (1+ i)))))

  (defun bufplan-placed-memory (host bufname facts)
    "the name of buffer BUFNAME's memory under FACTS: the plan's placement for (:any-of ...), else its memory"
    (let ((buf (bufplan-buffer host bufname)))
      (if (and (consp (getf buf :memory)) (eq (car (getf buf :memory)) :any-of))
          (or (getf (bufplan-reads-solve host bufname (bufplan-facts-class host facts)) :memory)
              (bufplan-buffer-memory host buf facts))
          (bufplan-buffer-memory host buf facts))))

  (defun bufplan-reads-solve (host name class)
    "buffer NAME's memory and the way of each CPU read in CLASS: (:memory M :ways ((read way obligation) ...)
     :counts C :today-counts T :note why :places ((memory legal-p ways-or-why counts) ...)). In each memory each
     read takes its cheapest legal way (in place, a shadow, the command stream, or dropped when it is a check);
     a memory where a read has no legal way is not legal. The memory: the cheapest legal one no more than
     every other, else today's (the first) when legal, and the rates that decide"
    (let* ((facts (bufplan-class-facts host class)) (buf (bufplan-buffer host name))
           (mems (bufplan-buffer-memories buf facts host)) (bytes (or (getf buf :bytes) 0))
           (places nil) (today-counts nil) (today-mem (first mems)))
      (dolist (m mems)
        (let ((counts (bufplan-terms (bufplan-mem-terms (getf buf :access) m) bytes)) (chosen nil) (notes nil)
              (bad (bufplan-memory-why host buf m facts)))
          (dolist (r (and (not bad) (getf buf :cpu-reads)))
            (multiple-value-bind (ways why) (bufplan-read-ways host r m)
              (if (null ways)
                  (setq bad (format nil "~(~A~) has no legal way:~{ ~A;~}" (car r) why))
                  (multiple-value-bind (w unknown) (bufplan-pick host ways :in-place)
                    (when unknown (push (format nil "~(~A~): an unmeasured rate decides:~{ ~A~}" (car r)
                                                (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) unknown))
                                        notes))
                    (setq counts (bufplan-add counts (second w)))
                    (push (list (car r) (first w) (third w) why) chosen)))
              ;; today: every read in place, in today's memory
              (when (eq m today-mem)
                (setq today-counts (bufplan-add today-counts (bufplan-read-in-place r m))))))
          (when (eq m today-mem)
            (setq today-counts (bufplan-add (bufplan-terms (bufplan-mem-terms (getf buf :access) m) bytes) today-counts)))
          (push (list m (not bad) (if bad bad (reverse chosen)) counts (reverse notes)) places)))
      (setq places (reverse places))
      (let* ((legal (remove-if-not #'second places))
             (best (find-if (lambda (p) (every (lambda (o) (or (eq o p) (eq (bufplan-le host (fourth p) (fourth o)) :yes)))
                                               legal))
                            legal))
             (note nil))
        (unless best
          (setq best (or (and (second (first places)) (first places)) (first legal)))
          (when best
            (let ((u nil))
              (dolist (p legal) (dolist (k (nth-value 1 (bufplan-split host (fourth p)))) (pushnew (car k) u :test #'equal)))
              (setq note (format nil "an unmeasured rate decides:~{ ~A~}"
                                 (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) (reverse u)))))))
        (list :memory (and best (first best)) :ways (and best (third best)) :counts (and best (fourth best))
              :today-counts today-counts :note note :places places
              :today-bad (let ((tp (first places)))
                           (remove nil (mapcar (lambda (r)
                                                 (and (not (assoc :in-place (bufplan-read-ways host r (first tp))))
                                                      (car r)))
                                               (getf buf :cpu-reads))))))))

  (defun bufplan-memory-obligations (host name memname ways)
    "the coherence operations buffer NAME owes in memory MEMNAME (its :ops: a memory the CPU caches and the GPU
     does not snoop), given its reads' WAYS ((read way obligation) ...): a GPU-written buffer the CPU reads in
     place is invalidated first (:inv-before-cpu-read); a CPU-written buffer is cleaned before the GPU reads it
     (:clean-before-gpu-read)"
    (let ((ops (getf (bufplan-memory host memname) :ops)) (buf (bufplan-buffer host name)) (out nil))
      (when (and (member :inv ops) (eq (getf buf :writer) :gpu) (some (lambda (w) (eq (second w) :in-place)) ways))
        (push :inv-before-cpu-read out))
      (when (and (member :clean ops) (eq (getf buf :writer) :cpu))
        (push :clean-before-gpu-read out))
      out))

  (defun bufplan-reads-table (host name)
    "print buffer NAME's plan in every class: each memory it may take, each CPU read's way there, the choice"
    (let* ((h (bufplan-host host)) (buf (bufplan-buffer host name)) (nclass (ash 1 (length (getf h :classes)))))
      (format t "~(~A~) ~(~A~): ~D bytes, ~D CPU reads~%" host name (or (getf buf :bytes) 0)
              (length (getf buf :cpu-reads)))
      (dotimes (class nclass)
        (let* ((facts (bufplan-class-facts host class)) (plan (bufplan-reads-solve host name class)))
          (format t "  class~{ ~(~A~)~}~A:~%" facts (if facts "" " (none)"))
          (when (getf plan :today-bad)
            (format t "    today's in-place reads break a fact:~{ ~(~A~)~} (a CPU read of ~(~A~))~%" (getf plan :today-bad)
                    (first (first (getf plan :places)))))
          (dolist (p (getf plan :places))
            (if (second p)
                (progn
                  (format t "    ~(~A~):~{ ~A~^,~}; price ~A~%" (first p)
                          (mapcar (lambda (w) (format nil "~(~A~) ~(~A~)" (first w) (second w))) (third p))
                          (bufplan-counts-string host (fourth p)))
                  (dolist (w (third p))
                    (dolist (y (fourth w)) (format t "      ~(~A~) not ~A~%" (first w) y)))
                  (dolist (nt (fifth p)) (format t "      ~A~%" nt)))
                (format t "    ~(~A~): not legal: ~A~%" (first p) (third p))))
          (if (getf plan :memory)
              (let ((ob (append (remove-duplicates (remove nil (mapcar #'third (getf plan :ways))))
                                (bufplan-memory-obligations host name (getf plan :memory) (getf plan :ways)))))
                (format t "    plan: ~(~A~)~A; obligations:~{ ~(~A~)~}~A; today ~A~%" (getf plan :memory)
                        (if (getf plan :note) (format nil ", today's memory stays (~A)" (getf plan :note)) "")
                        ob (if ob "" " none")
                        (bufplan-counts-string host (getf plan :today-counts))))
              (format t "    plan: none: no memory is legal~%"))))))

  (defun bufplan-read-key (host name read class)
    "the clause BUFPLAN-READ-CASE takes for READ of buffer NAME in CLASS"
    (let ((w (assoc read (getf (bufplan-reads-solve host name class) :ways))))
      (if w (second w) :in-place)))

  ;; ---- counters: the bytes each way moves ------------------------------------------------------------------

  (defvar *bufplan-counter-keys* nil "((host name . path) ...): the counters, the newest first; index = position from the end")

  (defun bufplan-counter-register (host name path)
    (let ((key (list* host name path)))
      (unless (member key *bufplan-counter-keys* :test #'equal)
        (when (>= (length *bufplan-counter-keys*) 128)
          (error "bufplan: at most 128 counters (~S)" key))
        (push key *bufplan-counter-keys*))
      key))

  (defun bufplan-counter-index (host name path)
    (let ((p (position (list* host name path) *bufplan-counter-keys* :test #'equal)))
      (unless p
        (error "bufplan-count ~S ~S: no counter ~S (a copy's option, or a flow's (consumer option) or (:today pass))"
               host name path))
      (- (length *bufplan-counter-keys*) 1 p)))

  (defun bufplan-flow-counters (host name)
    "a counter for each way of flow NAME: each (consumer option), each (:today pass)"
    (let ((flow (bufplan-flow host name)))
      (dolist (c (getf flow :consumers))
        (dolist (o (getf (cdr c) :options))
          (bufplan-counter-register host name (list (car c) (car o)))))
      (dolist (p (getf flow :today))
        (bufplan-counter-register host name (list :today (car p))))))

  (defun bufplan-copy-counters (host name)
    "a counter for each option of copy NAME"
    (dolist (o (getf (bufplan-copy host name) :options))
      (bufplan-counter-register host name (list (car o)))))

  ;; ---- rings of submits: a submit's bytes freed at its own fence ---------------------------------------------

  (defun bufplan-ring-take (buf)
    "the bytes one submission of BUF takes: its frame's peak over its submissions, up to its granule"
    (let* ((n (max 1 (or (getf buf :flushes) 1))) (g (max 1 (or (getf buf :granule) 1)))
           (b (ceiling (getf buf :peak) n)))
      (* g (ceiling b g))))

  (defun bufplan-ring-run (way size take flushes depth table frames wrap-wait)
    "FRAMES frames of FLUSHES submissions of TAKE bytes through a ring of SIZE bytes, the GPU as slow as the frame
     throttle lets it be (frame F starts once frame F - DEPTH retired: that wait is the frame's). WAY :slots: each
     submission takes a whole slot of SIZE / DEPTH bytes, the next slot in turn, once its older user retired (today:
     an early flush takes a new slot). WAY :bytes: each takes its bytes after the head; the oldest retire first; a
     submit table of TABLE fences. Under WRAP-WAIT the CPU waits for the fence of what it would write over; else it
     writes. -> (:waits N :at (frame . submission) :overwrite (frame . submission) :peak-in-flight N)"
    (let ((r 0) (waits 0) (at nil) (over nil) (most 0)
          (slots (if (eq way :slots) (max 1 depth) 0)))
      (dotimes (f frames)
        ;; the frame's own wait: every submission of frame F - DEPTH retired
        (setq r (max r (* (+ (- f depth) 1) flushes)))
        (dotimes (j flushes)
          (let* ((s (+ (* f flushes) j))
                 ;; the oldest submission still in flight this one would need retired
                 (need (if (eq way :slots)
                           (- s slots)
                           (max (- s (floor size take)) (- s table)))))
            (when (>= need r)
              (if wrap-wait
                  (progn (setq waits (1+ waits) r (1+ need))
                         (unless at (setq at (cons f j))))
                  (unless over (setq over (cons f j)))))
            (setq most (max most (- (1+ s) r))))))
      (list :waits waits :at at :overwrite over :peak-in-flight most)))

  (defun bufplan-ring-solve (host name)
    "ring buffer NAME's plan: (:way W :size S :table T :ways ((way size table run why) ...)). :slots is today's (its
     DEPTH slices of a frame's peak, :ring); :bytes one ring sized to DEPTH frames of its peak (the in-flight depth),
     a table of DEPTH frames' submissions. The way with fewer waits beyond the frame's, then less memory; ties keep
     today's. A way whose mechanism is not written (:bytes-available nil) is refused, and why"
    (let* ((h (bufplan-host host)) (buf (bufplan-buffer host name)) (depth (or (getf h :in-flight) 1))
           (flushes (max 1 (or (getf buf :flushes) 1))) (take (bufplan-ring-take buf))
           (frames (+ depth 2)) (ways nil))
      ;; today: DEPTH slots, each a frame's peak; a submission takes a whole slot
      (let ((size (* (or (getf buf :ring) depth) (getf buf :peak))))
        (push (list :slots size 0 (bufplan-ring-run :slots size (getf buf :peak) flushes (or (getf buf :ring) depth) 0
                                                    frames t)
                    nil)
              ways))
      (let* ((size (* depth flushes take)) (table (* depth flushes))
             (host-table (getf h :submit-table)))
        (push (list :bytes size (or host-table table)
                    (bufplan-ring-run :bytes size take flushes depth (or host-table table) frames t)
                    (cond ((null (getf buf :bytes-available t)) "its mechanism is not written yet")))
              ways))
      (setq ways (reverse ways))
      (let ((best (first ways)))
        (dolist (w (cdr ways))
          (unless (fifth w)
            (let ((a (getf (fourth w) :waits)) (b (getf (fourth best) :waits)))
              (when (or (< a b) (and (= a b) (< (second w) (second best))))
                (setq best w)))))
        (list :way (first best) :size (second best) :table (third best) :ways ways))))

  (defun bufplan-ring-table (host name)
    "print ring buffer NAME's ways: size, table, the waits beyond the frame's in the worst case, the plan; and the
     check without the wrap wait"
    (let* ((buf (bufplan-buffer host name)) (plan (bufplan-ring-solve host name)))
      (format t "~(~A~) ~(~A~): ~D bytes a frame at peak in ~D submissions (~D bytes each), ~D in flight~%" host name
              (getf buf :peak) (max 1 (or (getf buf :flushes) 1)) (bufplan-ring-take buf)
              (or (getf (bufplan-host host) :in-flight) 1))
      (dolist (w (getf plan :ways))
        (let ((run (fourth w)))
          (format t "  ~(~A~): ~D bytes~A, ~D waits beyond the frame's~A~A~%" (first w) (second w)
                  (if (eq (first w) :bytes) (format nil ", a table of ~D fences" (third w)) "")
                  (getf run :waits)
                  (if (getf run :at) (format nil " (the first at frame ~D, submission ~D)" (car (getf run :at))
                                             (cdr (getf run :at)))
                      "")
                  (if (fifth w) (format nil "; not taken: ~A" (fifth w)) ""))))
      (let ((w (assoc (getf plan :way) (getf plan :ways))) (depth (or (getf (bufplan-host host) :in-flight) 1))
            (flushes (max 1 (or (getf buf :flushes) 1))))
        ;; the check: the plan's way without its wait writes over a submission still in flight
        (let ((bare (bufplan-ring-run (first w) (second w)
                                      (if (eq (first w) :slots) (getf buf :peak) (bufplan-ring-take buf))
                                      flushes (if (eq (first w) :slots) (or (getf buf :ring) depth) depth)
                                      (third w) (+ depth 2) nil)))
          (format t "  plan: ~(~A~), ~D bytes; obligations: wait-on-wrap (without it: ~A)~%" (getf plan :way)
                  (getf plan :size)
                  (if (getf bare :overwrite)
                      (format nil "a write over a submission in flight at frame ~D, submission ~D"
                              (car (getf bare :overwrite)) (cdr (getf bare :overwrite)))
                      "no write over a submission in flight"))))))

  ;; ---- a copy of dirty runs or of their span ---------------------------------------------------------------

  (defun bufplan-runs-line (host copy option facts)
    "OPTION's price as a line in the run's volumes: ((var key weight) ...) over :span (the bytes from the first
     dirty granule to the last), :dirty (the dirty granules' bytes), :runs (the dirty runs) and :one. KEY is
     :known with WEIGHT its femtoseconds a unit when the term's rate is measured, else the term's key with WEIGHT
     its count a unit. A :bytes or :words term moves the option's :moves (:span or :dirty)"
    (let ((moves (or (getf (cdr option) :moves) :span)) (out nil))
      (dolist (tm (bufplan-copy-terms host copy option facts) (reverse out))
        (destructuring-bind (key unit factor) tm
          (let* ((var (ecase unit ((:bytes :words) moves) (:runs :runs) (:n :one)))
                 (w (if (eq unit :words) (/ factor 4) factor))
                 (r (bufplan-rate host key)))
            (push (if r (list var :known (* r w)) (list var key w)) out))))))

  (defun bufplan-runs-weight (line key var)
    (let ((x 0)) (dolist (c line x) (when (and (eq (first c) var) (equal (second c) key)) (setq x (+ x (third c)))))))

  (defun bufplan-runs-le (a b)
    "line A is no more than line B at every volume (0 <= dirty <= span, runs >= 1), key by key: on each, A's
     span weight no more than B's, its span and dirty together no more than B's, its runs weight no more than
     B's, and its runs and launch together no more than B's"
    (every (lambda (k)
             (flet ((w (l v) (bufplan-runs-weight l k v)))
               (and (<= (w a :span) (w b :span))
                    (<= (+ (w a :span) (w a :dirty)) (+ (w b :span) (w b :dirty)))
                    (<= (w a :runs) (w b :runs))
                    (<= (+ (w a :runs) (w a :one)) (+ (w b :runs) (w b :one))))))
           (remove-duplicates (mapcar #'second (append a b)) :test #'equal)))

  (defun bufplan-runs-solve (host name class)
    "copy NAME's plan by runs in CLASS: (:pick option) when one legal option is no more than every other at
     every volume (by dominance, BUFPLAN-RUNS-LE: no rate needed), else (:compare ((option . line) ...)) when
     every rate is known: the run takes the cheapest at its volumes; else today's (:pick today :note why).
     (:elided t) when its :when does not hold"
    (let* ((facts (bufplan-class-facts host class)) (copy (bufplan-copy host name)) (today (getf copy :today))
           (legal nil) (why nil))
      (unless (bufplan-holds (getf copy :when) facts)
        (return-from bufplan-runs-solve (list :elided t)))
      (dolist (o (getf copy :options))
        (let ((r (bufplan-copy-range host copy o facts)))
          (if (first r) (push o legal) (push (format nil "~(~A~): ~A" (car o) (second r)) why))))
      (setq legal (reverse legal) why (reverse why))
      (setq legal (append (remove-if-not (lambda (o) (eq (car o) today)) legal)
                          (remove-if (lambda (o) (eq (car o) today)) legal)))
      (let* ((lines (mapcar (lambda (o) (cons (car o) (bufplan-runs-line host copy o facts))) legal))
             (unknown (remove-duplicates (remove :known (mapcan (lambda (l) (mapcar #'second (cdr l))) lines))
                                         :test #'equal))
             (pick (car (find-if (lambda (a) (every (lambda (b) (or (eq a b) (bufplan-runs-le (cdr a) (cdr b)))) lines))
                                 lines))))
        (cond ((null legal) (list :pick nil :note "no legal option" :rejected why))
              (pick (list :pick pick :lines lines :rejected why))
              ((null unknown) (list :compare lines :rejected why))
              (t (list :pick today :lines lines :rejected why
                       :note (format nil "an unmeasured rate decides:~{ ~A~}"
                                     (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) unknown))))))))

  (defun bufplan-runs-string (line)
    (format nil "~{~A~^ + ~}"
            (mapcar (lambda (c)
                      (format nil "~A ~A"
                              (cond ((eq (second c) :known) (format nil "~D fs" (round (third c))))
                                    ((= (third c) 1) (format nil "~(~{~A~^-~}~)" (second c)))
                                    (t (format nil "~A x ~(~{~A~^-~}~)" (third c) (second c))))
                              (ecase (first c)
                                (:span "a byte of the span") (:dirty "a dirty byte") (:runs "a run") (:one "once"))))
                    line)))

  (defun bufplan-runs-table (host name)
    "print copy NAME's plan by runs in every class: each option's line, the pick or the run-time comparison"
    (let* ((h (bufplan-host host)) (copy (bufplan-copy host name)))
      (format t "~(~A~) ~(~A~): dirty runs from ~(~A~) to ~(~A~), today ~(~A~)~%" host name (getf copy :from)
              (getf copy :to) (getf copy :today))
      (dotimes (class (ash 1 (length (getf h :classes))))
        (let ((plan (bufplan-runs-solve host name class)) (facts (bufplan-class-facts host class)))
          (format t "  class~{ ~(~A~)~}~A:~%" facts (if facts "" " (none)"))
          (cond ((getf plan :elided) (format t "    elided: nothing reads it~%"))
                (t
                 (dolist (l (or (getf plan :lines) (getf plan :compare)))
                   (format t "    ~(~A~): ~A~%" (car l) (bufplan-runs-string (cdr l))))
                 (cond ((getf plan :compare) (format t "    plan: the cheapest at the run's span, dirty bytes and runs~%"))
                       ((getf plan :note) (format t "    plan: today's ~(~A~) stays: ~A~%" (getf plan :pick) (getf plan :note)))
                       (t (format t "    plan: ~(~A~)~%" (getf plan :pick))))))
          (dolist (w (getf plan :rejected)) (format t "    not taken: ~A~%" w))))))

  ;; ---- passes: barriers by hazard, what a pass invalidates; residency --------------------------------------

  (defun bufplan-pass (host name)
    (or (cdr (assoc name (getf (bufplan-host host) :passes)))
        (error "bufplan ~S: no pass ~S (define-buffer-pass)" host name)))

  (defun bufplan-pass-writes (pass)
    "the buffers PASS writes: ((buffer . scope) ...), scope :region (the part its launch names) or :all"
    (mapcar (lambda (w) (if (consp w) (cons (first w) (or (second w) :all)) (cons w :all))) (getf pass :writes)))

  (defun bufplan-barrier-key (host a b)
    "the barrier between pass A and a later pass B: (kind why ...). :none when B neither reads what A writes, nor
     writes what A reads or writes; :wait (an execution dependency) when B only writes what A reads; :visible
     (A's writes made visible to B's reads) for the GPU; :host when B is the CPU's (A's writes written back where
     the CPU reads them)"
    (let* ((pa (bufplan-pass host a)) (pb (bufplan-pass host b))
           (aw (mapcar #'car (bufplan-pass-writes pa))) (bw (mapcar #'car (bufplan-pass-writes pb)))
           (raw (remove-if-not (lambda (x) (member x aw)) (getf pb :reads)))
           (waw (remove-if-not (lambda (x) (member x aw)) bw))
           (war (remove-if-not (lambda (x) (member x (getf pa :reads))) bw)))
      (cond ((or raw waw)
             (list (if (eq (getf pb :agent) :cpu) :host :visible)
                   (format nil "~{~A~^; ~}"
                           (append (and raw (list (format nil "reads~{ ~(~A~)~}, written by ~(~A~)" raw a)))
                                   (and waw (list (format nil "writes~{ ~(~A~)~}, written by ~(~A~) too" waw a)))))))
            (war (list :wait (format nil "writes~{ ~(~A~)~}, read by ~(~A~)" war a)))
            (t (list :none "no buffer in common")))))

  (defun bufplan-barrier-table (host)
    "print, for each ordered pair of HOST's passes, the barrier the later one needs after the earlier, and the
     barriers today's code emits (one after every pass, the strongest) against the plan's"
    (let* ((passes (mapcar #'car (getf (bufplan-host host) :passes))) (none 0) (weaker 0))
      (format t "~(~A~) barriers (today: ~(~A~) after every pass)~%" host (getf (bufplan-host host) :barrier-today))
      (dolist (a passes)
        (dolist (b passes)
          (let ((k (bufplan-barrier-key host a b)))
            (cond ((eq (first k) :none) (setq none (1+ none)))
                  ((not (eq (first k) (getf (bufplan-host host) :barrier-today))) (setq weaker (1+ weaker))))
            (format t "  ~(~A~) then ~(~A~): ~(~A~) (~A)~%" a b (first k) (second k)))))
      (format t "  ~D of ~D pairs need no barrier, ~D a weaker one~%" none (* (length passes) (length passes)) weaker)))

  (defun bufplan-invalidates-key (host pass buffer)
    "what PASS's launch makes stale of BUFFER's tracked copies (a digest of each granule): :none when it does not
     write BUFFER, :region (the granules its launch names) or :all"
    (let ((w (assoc buffer (bufplan-pass-writes (bufplan-pass host pass)))))
      (if w (cdr w) :none)))

  (defun bufplan-residency (host name)
    "buffer NAME's residency: (:always-valid nil) when the host's always-valid mapping is usable and the buffer is
     neither exported to another process nor in an imported memory; else (:per-submit why): named on every
     submission's list"
    (let* ((h (bufplan-host host)) (buf (bufplan-buffer host name))
           (r (getf h :always-valid :absent)) (mem (getf buf :memory)))
      (cond ((eq r :absent) (list :per-submit "the host has no always-valid mapping"))
            ((null r) (list :per-submit "the host's always-valid mapping is not written yet"))
            ((getf buf :exported) (list :per-submit "exported to another process"))
            ((and (symbolp mem) (getf (bufplan-memory host mem) :from)) (list :per-submit "in an imported memory"))
            (t (list :always-valid nil)))))

  (defun bufplan-residency-table (host)
    "print each buffer's residency and the per-submission price of the list today and planned"
    (let* ((h (bufplan-host host)) (bufs (mapcar #'car (getf h :buffers)))
           (listed (remove-if-not (lambda (b) (eq (first (bufplan-residency host b)) :per-submit)) bufs))
           (n (or (getf h :submits) 1)))
      (format t "~(~A~) residency (~D submissions a frame)~%" host n)
      (dolist (b bufs)
        (let ((r (bufplan-residency host b)))
          (format t "  ~(~A~): ~(~A~)~@[ (~A)~]~%" b (first r) (second r))))
      (format t "  a frame's lists: ~A, today ~A~%"
              (bufplan-counts-string host (list (cons '(:submit :handle) (* n (length listed)))))
              (bufplan-counts-string host (list (cons '(:submit :handle) (* n (length bufs))))))))

  ;; ---- what the backend's code reads -----------------------------------------------------------------------

  (defun bufplan-class-switch (h keys body)
    "the form that takes, in each class C, (funcall BODY (nth C KEYS)): each clause's body once. One clause: no
     test. Two that one fact's bit tells apart: a test of that bit. Else a CASE on the class, the classes of a
     clause grouped, the last group the fallthrough"
    (let ((groups nil) (bit nil) (cls `(aref *bufplan-classes* ,(getf h :index))))
      ;; ((key class ...) ...), in the order of their first class
      (let ((c 0))
        (dolist (k keys)
          (let ((g (assoc k groups :test #'equal)))
            (if g (setf (cdr g) (append (cdr g) (list c))) (setq groups (append groups (list (list k c))))))
          (setq c (1+ c))))
      (when (= (length groups) 2)
        (dotimes (b (integer-length (- (length keys) 1)))
          (when (and (null bit)
                     (every (lambda (c) (logbitp b c)) (cdr (second groups)))
                     (every (lambda (c) (not (logbitp b c))) (cdr (first groups))))
            (setq bit b))))
      (cond ((null (cdr groups)) (funcall body (car (first groups))))
            (bit `(if (logbitp ,bit ,cls) ,(funcall body (car (second groups))) ,(funcall body (car (first groups)))))
            (t `(case ,cls
                  ,@(mapcar (lambda (g) `(,(cdr g) ,(funcall body (car g)))) (butlast groups))
                  (t ,(funcall body (car (car (last groups))))))))))

  (defun bufplan-copy-taken (host name class)
    "the options copy NAME's plan in CLASS may take (at some size): none when it is elided"
    (let ((plan (bufplan-copy-solve host name class)) (today (getf (bufplan-copy host name) :today)))
      (cond ((getf plan :elided) nil)
            ((null (getf plan :segments)) (list today))
            (t (remove-duplicates (mapcar (lambda (s) (or (third s) today)) (getf plan :segments)))))))

  (defun bufplan-copy-obliged-key (host name obligation class)
    "whether an option copy NAME's plan in CLASS may take carries OBLIGATION: :yes or :no"
    (let ((copy (bufplan-copy host name)) (facts (bufplan-class-facts host class)))
      (if (some (lambda (o) (member obligation (bufplan-copy-obligations host copy (assoc o (getf copy :options)) facts)))
                (bufplan-copy-taken host name class))
          :yes :no)))

  (defun bufplan-imported-key (host buffer class)
    "whether a copy's plan in CLASS may take an option that imports BUFFER's memory: :yes or :no"
    (if (some (lambda (c)
                (some (lambda (o)
                        (let ((imp (bufplan-option-imports (assoc o (getf (cdr c) :options)))))
                          (or (and (member :src imp) (eq (getf (cdr c) :from) buffer))
                              (and (member :dst imp) (eq (getf (cdr c) :to) buffer)))))
                      (bufplan-copy-taken host (car c) class)))
              (getf (bufplan-host host) :copies))
        :yes :no))

  (defun bufplan-choice-key (host flow consumer class)
    "the clause BUFPLAN-CASE takes for CONSUMER in CLASS: its option, :fused, or :today"
    (let* ((plan (bufplan-solve host flow class)) (ch (assoc consumer (getf plan :choices))))
      (cond ((getf plan :elided) :inactive)
            ((null (getf plan :choices)) :today)
            ((null ch) :inactive)
            ((eq (third ch) :fused) :fused)
            (t (second ch))))))

(defmacro define-buffer-host (host &rest props)
  "HOST's memories, rates, classes and in-flight depth (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-buffer-host ',host ',props)))

(defmacro define-buffer (host name &rest props)
  "buffer NAME of HOST: :memory, :writer, :ring, :layouts (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(let ((m (getf props :memory)))
         (mapcar (lambda (x) `(bufplan-memory ',host ',x))
                 (cond ((and (consp m) (eq (car m) :if)) (cddr m))
                       ((and (consp m) (eq (car m) :any-of)) (cdr m))
                       (t (list m)))))
     (bufplan-put ',host :buffers ',name ',props)))

(defmacro define-buffer-flow (host name &rest props)
  "flow NAME of HOST: :from, :bytes, :consumers, :today, :intermediates (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (bufplan-buffer ',host ',(getf props :from))
     (bufplan-put ',host :flows ',name ',props)
     (bufplan-flow-counters ',host ',name)))

(defmacro bufplan-case ((host flow consumer) &body clauses)
  "the clause of the option the plan chose for CONSUMER of FLOW (the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes))))
         (keys (loop for c below n collect (bufplan-choice-key host flow consumer c))))
    (flet ((body (k)
             (let ((cl (or (assoc k clauses) (and (eq k :inactive) (assoc :today clauses)))))
               (unless cl
                 (error "bufplan-case ~S ~S ~S: the plan chose ~S, which has no clause" host flow consumer k))
               `(progn ,@(cdr cl)))))
      (bufplan-class-switch h keys #'body))))

(defmacro define-buffer-pass (host name &rest props)
  "pass NAME of HOST: :reads (BUFFER ...), :writes (BUFFER | (BUFFER :region|:all) ...), :agent :gpu|:cpu (the
   file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(mapcar (lambda (b) `(bufplan-buffer ',host ',(if (consp b) (car b) b)))
               (append (getf props :reads) (getf props :writes)))
     (bufplan-put ',host :passes ',name ',props)))

(defmacro bufplan-barrier ((host a b))
  "the barrier pass B needs after pass A: :none, :wait, :visible or :host, a constant (the file's header)"
  (first (bufplan-barrier-key host a b)))

(defmacro bufplan-invalidates ((host pass buffer))
  "what PASS makes stale of BUFFER's tracked copies: :none, :region or :all, a constant (the file's header)"
  (bufplan-invalidates-key host pass buffer))

(defmacro bufplan-always-valid ((host buffer))
  "t when BUFFER leaves the per-submission list (always valid in the GPU's address space), else nil"
  (eq (first (bufplan-residency host buffer)) :always-valid))

(defmacro define-buffer-copy (host name &rest props)
  "copy NAME of HOST: :from, :to, :bytes (MIN MAX), :when, :options, :today (the file's header)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (bufplan-buffer ',host ',(getf props :from))
     (bufplan-buffer ',host ',(getf props :to))
     (unless (assoc ',(getf props :today) ',(getf props :options))
       (error "define-buffer-copy ~S ~S: today's ~S is not one of its options" ',host ',name ',(getf props :today)))
     (bufplan-put ',host :copies ',name ',props)
     (bufplan-copy-counters ',host ',name)))

(defmacro bufplan-copy-case ((host name bytes) &body clauses)
  "the clause of the option the plan chose for copy NAME at BYTES (the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes))))
         (today (getf (bufplan-copy host name) :today)) (b (gensym "BYTES")))
    (labels ((clause (k)
               (let ((cl (assoc k clauses)))
                 (unless cl
                   (error "bufplan-copy-case ~S ~S: the plan chose ~S, which has no clause" host name k))
                 `(progn ,@(cdr cl))))
             (body (plan)
               (let ((segs (getf plan :segments)))
                 (cond ((getf plan :elided) (clause :elide))
                       ((null segs) (clause today))
                       ((null (cdr segs)) (clause (or (third (car segs)) today)))
                       (t `(cond ,@(mapcar (lambda (s) `((<= ,b ,(second s)) ,(clause (or (third s) today))))
                                           (butlast segs))
                                 (t ,(clause (or (third (car (last segs))) today)))))))))
      ;; each class's expansion is its key: classes that expand alike share one body
      `(let ((,b ,bytes))
         (declare (ignorable ,b))
         ,(bufplan-class-switch h (loop for c below n collect (body (bufplan-copy-solve host name c)))
                                (lambda (form) form))))))

;;; ---- counters ------------------------------------------------------------------------------------------------
;;; A counter for each way bytes can move: each option of a copy, each (consumer option) and (:today pass) of a
;;; flow. BUFPLAN-COUNT adds a move's bytes and one call; BUFPLAN-SAMPLE adds one timed by the backend's own clock
;;; (the core has none), and keeps the sums a straight line is fitted from: launch + bytes x rate. A rate a
;;; plan names as unmeasured is measured by running today's way with samples on, and read off
;;; BUFPLAN-COUNTER-REPORT; the backend writes it into its :rates.

(declaim (type (simple-array u64 (256)) *bufplan-counts*))
(defvar *bufplan-counts* (make-array 256 :element-type 'u64 :initial-element 0)
  "each counter's bytes and calls (two entries a counter)")
(declaim (type (simple-array double-float (640)) *bufplan-sums*))
(defvar *bufplan-sums* (make-array 640 :element-type 'double-float :initial-element 0d0)
  "each counter's timed samples (five entries a counter): their number, sum of bytes, of ns, of bytes^2, of bytes x ns")

(defmacro bufplan-count ((host name &rest path) bytes)
  "BYTES moved by PATH of NAME (a copy's option; a flow's consumer and option, or :today and a pass): one call"
  (let ((i (bufplan-counter-index host name path)))
    `(progn (setf (aref *bufplan-counts* ,(* 2 i)) (wrap 64 (+ (aref *bufplan-counts* ,(* 2 i)) ,bytes)))
            (setf (aref *bufplan-counts* ,(+ 1 (* 2 i))) (wrap 64 (+ (aref *bufplan-counts* ,(+ 1 (* 2 i))) 1)))
            nil)))

(defun bufplan-sample-at (i bytes ns)
  (declare (type u32 i) (type u64 bytes ns))
  (let ((b (float bytes 1d0)) (tt (float ns 1d0)) (s *bufplan-sums*) (k (* 5 i)))
    (setf (aref *bufplan-counts* (* 2 i)) (wrap 64 (+ (aref *bufplan-counts* (* 2 i)) bytes)))
    (setf (aref *bufplan-counts* (+ 1 (* 2 i))) (wrap 64 (+ (aref *bufplan-counts* (+ 1 (* 2 i))) 1)))
    (setf (aref s k) (+ (aref s k) 1d0)
          (aref s (1+ k)) (+ (aref s (1+ k)) b)
          (aref s (+ k 2)) (+ (aref s (+ k 2)) tt)
          (aref s (+ k 3)) (+ (aref s (+ k 3)) (* b b))
          (aref s (+ k 4)) (+ (aref s (+ k 4)) (* b tt)))
    nil))

(defmacro bufplan-sample ((host name &rest path) bytes ns)
  "as BUFPLAN-COUNT, the move timed: NS nanoseconds by the backend's clock"
  `(bufplan-sample-at ,(bufplan-counter-index host name path) ,bytes ,ns))

(defun bufplan-counters-reset ()
  (fill *bufplan-counts* 0)
  (fill *bufplan-sums* 0d0)
  nil)

(defun bufplan-measured (i)
  "counter I's fitted line -> launch and rate a byte in femtoseconds, and the samples; nil under two sizes"
  (let* ((s *bufplan-sums*) (k (* 5 i)) (n (aref s k)) (sb (aref s (1+ k))) (st (aref s (+ k 2)))
         (d (- (* n (aref s (+ k 3))) (* sb sb))))
    (when (and (>= n 2d0) (> d 0d0))
      (let* ((rate (/ (- (* n (aref s (+ k 4))) (* sb st)) d)) (launch (/ (- st (* rate sb)) n)))
        (values (round (* launch 1000000d0)) (round (* rate 1000000d0)) (round n))))))

(defun bufplan-counter-solve-rates (host name option launch rate)
  "the unmeasured rates of copy NAME's OPTION its fitted line gives: one per-byte key, one per-call key; or the
   keys the line holds together -> ((key . fs) ...) and the entangled keys"
  (let* ((h (bufplan-host host)) (copy (bufplan-copy host name))
         (facts (bufplan-class-facts host (aref *bufplan-classes* (getf h :index))))
         (terms (bufplan-copy-terms host copy (assoc option (getf copy :options)) facts))
         (ub nil) (un nil) (kb 0) (kn 0))
    ;; per-byte terms (a word is 4 bytes) and per-call terms, the known parts subtracted
    (dolist (tm terms)
      (destructuring-bind (key unit factor) tm
        (let ((r (bufplan-rate host key)) (per (if (eq unit :words) 4 1)))
          (cond ((eq unit :n) (if r (setq kn (+ kn (* r factor))) (push (list key factor 1) un)))
                (r (setq kb (+ kb (floor (* r factor) per))))
                (t (push (list key factor per) ub))))))
    (let ((out nil) (tied nil))
      (cond ((= (length ub) 1)
             (push (cons (first (car ub)) (floor (* (- rate kb) (third (car ub))) (second (car ub)))) out))
            (ub (setq tied (append tied (mapcar #'first ub)))))
      (cond ((= (length un) 1)
             (push (cons (first (car un)) (floor (- launch kn) (second (car un)))) out))
            (un (setq tied (append tied (mapcar #'first un)))))
      (values (reverse out) tied))))

(defun bufplan-counter-report (&optional host)
  "every counter that moved bytes (of HOST, or of all): its bytes and calls; a timed one its line, and the
   unmeasured rates the line gives"
  (let ((i 0))
    (dolist (key (reverse *bufplan-counter-keys*))
      (when (and (or (null host) (eq (first key) host)) (> (aref *bufplan-counts* (+ 1 (* 2 i))) 0))
        (format t "~(~A~) ~(~A~)~{ ~(~A~)~}: ~D bytes in ~D calls~%" (first key) (second key) (cddr key)
                (aref *bufplan-counts* (* 2 i)) (aref *bufplan-counts* (+ 1 (* 2 i))))
        (multiple-value-bind (launch rate n) (bufplan-measured i)
          (when launch
            (format t "  ~D samples: launch ~D fs + ~D fs a byte~%" n launch rate)
            ;; a copy's option: the rates its terms leave unmeasured
            (when (and (null (cdddr key)) (assoc (second key) (getf (bufplan-host (first key)) :copies)))
              (multiple-value-bind (got tied)
                  (bufplan-counter-solve-rates (first key) (second key) (third key) launch rate)
                (dolist (g got) (format t "  measures ~(~{~A~^-~}~): ~D fs~%" (car g) (cdr g)))
                (when tied
                  (format t "  measures together:~{ ~A~}~%"
                          (mapcar (lambda (k) (format nil "~(~{~A~^-~}~)" k)) tied))))))))
      (setq i (1+ i)))))

(defmacro bufplan-read-case ((host buffer read) &body clauses)
  "the clause of the way the plan chose for READ of BUFFER: :in-place, :shadow, :inline or :drop (the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes)))))
    (bufplan-class-switch h (loop for c below n collect (bufplan-read-key host buffer read c))
                          (lambda (k)
                            (let ((cl (assoc k clauses)))
                              (unless cl
                                (error "bufplan-read-case ~S ~S ~S: the plan chose ~S, which has no clause"
                                       host buffer read k))
                              `(progn ,@(cdr cl)))))))

(defmacro bufplan-memory-case ((host buffer) &body clauses)
  "the clause of the memory the plan placed BUFFER in (its allocation; the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes)))))
    (bufplan-class-switch h (loop for c below n collect (getf (bufplan-reads-solve host buffer c) :memory))
                          (lambda (k)
                            (let ((cl (assoc k clauses)))
                              (unless cl
                                (error "bufplan-memory-case ~S ~S: the plan chose ~S, which has no clause" host buffer k))
                              `(progn ,@(cdr cl)))))))

(defmacro bufplan-copy-obliged ((host copy) obligation)
  "t when the run's class lets copy COPY's plan take an option that carries OBLIGATION (:wait-before-cpu-write,
   :older-pages-only, :clean-before-gpu-read, :inv-before-cpu-read), else nil (the file's header)"
  (unless (member obligation '(:wait-before-cpu-write :older-pages-only :clean-before-gpu-read :inv-before-cpu-read
                                :release-before-reuse))
    (error "bufplan-copy-obliged ~S ~S: no obligation ~S" host copy obligation))
  (bufplan-copy host copy)
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes)))))
    (bufplan-class-switch h (loop for c below n collect (bufplan-copy-obliged-key host copy obligation c))
                          (lambda (k) (eq k :yes)))))

(defmacro bufplan-imported ((host buffer))
  "t when the run's class lets a copy's plan reach BUFFER through its memory's import (it is imported at open),
   else nil (the file's header)"
  (bufplan-buffer host buffer)
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes)))))
    (bufplan-class-switch h (loop for c below n collect (bufplan-imported-key host buffer c))
                          (lambda (k) (eq k :yes)))))

(defmacro bufplan-memory-align ((host memory))
  "MEMORY's declared byte alignment of HOST, a constant (the file's header)"
  (getf (bufplan-memory host memory) :align))

(defmacro bufplan-memory-limit ((host memory))
  "MEMORY's declared byte limit of HOST, a constant or nil (the file's header)"
  (getf (bufplan-memory host memory) :limit))

(defmacro bufplan-ring-case ((host buffer) &body clauses)
  "the clause of the way the plan takes ring buffer BUFFER: (:slots form ...) or (:bytes form ...) (the file's
   header)"
  (let* ((k (getf (bufplan-ring-solve host buffer) :way)) (cl (assoc k clauses)))
    (unless cl (error "bufplan-ring-case ~S ~S: the plan chose ~S, which has no clause" host buffer k))
    `(progn ,@(cdr cl))))

(defmacro bufplan-ring-size ((host buffer))
  "the bytes the plan gives ring buffer BUFFER (a constant)"
  (getf (bufplan-ring-solve host buffer) :size))

(defmacro bufplan-ring-fences ((host buffer))
  "the submit table the plan's byte ring of BUFFER needs: the fences of its submissions in flight (a constant)"
  (getf (bufplan-ring-solve host buffer) :table))

(defmacro bufplan-runs-case ((host copy span dirty runs) &body clauses)
  "the clause of the option copy COPY's plan takes for a run of SPAN bytes from its first dirty granule to its
   last, DIRTY bytes of dirty granules in RUNS runs: one clause when one option is no more at every volume, else
   the cheapest by the measured lines, compared at run time (the file's header)"
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes))))
         (vs (list (gensym "SPAN") (gensym "DIRTY") (gensym "RUNS"))))
    (labels ((clause (k)
               (let ((cl (assoc k clauses)))
                 (unless cl (error "bufplan-runs-case ~S ~S: the plan chose ~S, which has no clause" host copy k))
                 `(progn ,@(cdr cl))))
             (price (line)
               `(+ ,@(mapcar (lambda (c)
                               (let ((v (case (first c) (:span (first vs)) (:dirty (second vs)) (:runs (third vs)))))
                                 (if v `(* ,(round (third c)) ,v) (round (third c)))))
                             line)
                   0))
             (body (plan)
               (cond ((getf plan :elided) (clause :elide))
                     ((getf plan :compare)
                      (let ((lines (getf plan :compare)))
                        `(cond ,@(mapcar (lambda (l)
                                           `((and ,@(mapcar (lambda (o) `(<= ,(price (cdr l)) ,(price (cdr o))))
                                                            (remove l (member l lines))))
                                             ,(clause (car l))))
                                         (butlast lines))
                               (t ,(clause (car (car (last lines))))))))
                     (t (clause (getf plan :pick))))))
      `(let ((,(first vs) ,span) (,(second vs) ,dirty) (,(third vs) ,runs))
         (declare (ignorable ,@vs))
         ,(bufplan-class-switch h (loop for c below n collect (body (bufplan-runs-solve host copy c)))
                                (lambda (form) form))))))

(defmacro bufplan-buffer-obliged ((host buffer) obligation)
  "t when buffer BUFFER, in the memory the run's class places it, owes OBLIGATION (:inv-before-cpu-read,
   :clean-before-gpu-read), else nil (the file's header)"
  (unless (member obligation '(:inv-before-cpu-read :clean-before-gpu-read))
    (error "bufplan-buffer-obliged ~S ~S: no obligation ~S" host buffer obligation))
  (let* ((h (bufplan-host host)) (n (ash 1 (length (getf h :classes)))))
    (bufplan-class-switch h (loop for c below n
                                  collect (let ((plan (bufplan-reads-solve host buffer c)))
                                            (if (and (getf plan :memory)
                                                     (member obligation (bufplan-memory-obligations
                                                                         host buffer (getf plan :memory) (getf plan :ways))))
                                                :yes :no)))
                          (lambda (k) (eq k :yes)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bufplan-dram-layout-advice (host bufname &key (model *cost-cpu*) (target :p99)
                                                       stride-bytes (access-count 8)
                                                       (read-ratio-pm 950) (llc-resident-p nil)
                                                       memory-budget-bytes)
    "Compute declarative DRAM channel-aliasing padding and hedged-replica advice for buffer
     BUFNAME of HOST using core:uarch-dram-channel-aliasing and core:uarch-select-replica-plan."
    (let* ((buf (bufplan-buffer host bufname))
           (fp (or (getf buf :size) (getf buf :bytes) 0))
           (sb (or stride-bytes (getf buf :stride) 0)))
      (uarch-select-replica-plan model
                                 :footprint-bytes fp
                                 :read-ratio-pm read-ratio-pm
                                 :llc-resident-p llc-resident-p
                                 :target target
                                 :stride-bytes sb
                                 :access-count access-count
                                 :memory-budget-bytes memory-budget-bytes)))

  (defun bufplan-dram-padded-stride (host bufname &key (model *cost-cpu*) stride-bytes (rows 8))
    "Return (values padded-stride pad-bytes aliasing) for buffer BUFNAME of HOST."
    (let* ((buf (bufplan-buffer host bufname))
           (sb (or stride-bytes (getf buf :stride) (getf buf :bytes) 0)))
      (if (and (integerp sb) (> sb 0))
          (dram-padded-stride sb :model model :rows rows)
          (values 0 0 nil)))))

(defmacro bufplan-set-class (host fact value)
  "the run's FACT of HOST (VALUE 0 or 1), at open"
  (let* ((h (bufplan-host host)) (bit (position fact (getf h :classes))))
    (unless bit (error "bufplan-set-class ~S: no class ~S (~S)" host fact (getf h :classes)))
    `(setf (aref *bufplan-classes* ,(getf h :index))
           (if (/= ,value 0)
               (logior (aref *bufplan-classes* ,(getf h :index)) ,(ash 1 bit))
               (logand (aref *bufplan-classes* ,(getf h :index)) ,(logxor #xFF (ash 1 bit)))))))
