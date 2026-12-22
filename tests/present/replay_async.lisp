;;;; replay_async.lisp - backend-neutral present-replay-async-* facade checks (src/present/vkgfx.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun replay-async-main ()
  (present-vkgfx-reset *vkgfx* 0)
  (check "default async disabled" *progs-async-enabled* 0)
  (check "sync bypass enqueue returns cap"
         (present-replay-async-enqueue #x100 #x200 0) (+progs-async-cap+))
  (check "sync bypass recorded" (paq-sync-bypasses *progs-async*) 1)
  (check "sync bypass poll idle"
         (present-replay-async-poll #x100 #x200 0) (+progs-async-state-idle+))
  (check "sync bypass pending 0" (present-replay-async-pending) 0)
  (check "enable returns 1" (present-replay-async-enable 1) 1)
  (let ((s1 (present-replay-async-enqueue #x100 #x200 0)))
    (check "enqueue key1 valid slot" (< s1 (+progs-async-cap+)) t)
    (check "dedup returns same slot" (present-replay-async-enqueue #x100 #x200 0) s1)
    (let ((s2 (present-replay-async-enqueue #x300 #x400 1)))
      (check "enqueue key2 valid slot" (< s2 (+progs-async-cap+)) t)
      (check "enqueue key2 distinct" (/= s1 s2) t))
    (check "pending before pump" (present-replay-async-pending) 2)
    (check "poll key1 queued"
           (present-replay-async-poll #x100 #x200 0) (+progs-async-state-queued+))
    (check "pump budget 1" (present-replay-async-pump 1) 1)
    (check "poll key1 compiling"
           (present-replay-async-poll #x100 #x200 0) (+progs-async-state-compiling+))
    (check "poll key2 still queued"
           (present-replay-async-poll #x300 #x400 1) (+progs-async-state-queued+))
    (check "pump budget 4 drains remaining 1" (present-replay-async-pump 4) 1)
    (check "pump when empty returns 0" (present-replay-async-pump 2) 0)
    (check "complete key1" (progs-async-complete s1 #xBEEF) 1)
    (check "poll key1 ready"
           (present-replay-async-poll #x100 #x200 0) (+progs-async-state-ready+))
    (check "pending after complete" (present-replay-async-pending) 1))
  (present-replay-async-stats)
  (present-replay-async-reset)
  (check "reset clears pending" (present-replay-async-pending) 0)
  (check "reset clears poll key1"
         (present-replay-async-poll #x100 #x200 0) (+progs-async-state-idle+))
  (present-replay-async-enqueue #x500 #x600 0)
  (present-vkgfx-reset *vkgfx* 0)
  (check "vkgfx-reset clears async pending" (present-replay-async-pending) 0)
  (check "disable returns 0" (present-replay-async-enable 0) 0)
  nil)

(replay-async-main)
