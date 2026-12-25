;;;; workreplay.lisp - consecutive WORKER-MAP :failed rounds with cache writes (issue #4853).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On Win32, each worker round restarts ctil and replays prior %cache-read
;;;; and %worker-results outcomes. With --workers 1 and --workers 4, a first
;;;; isolated map that fails items and writes its cache entry must not desync
;;;; a second isolated map's worker replay in the same ctil process.

(in-package :core)

(let ((cache-path (%setting "workreplay-cache")))
  (unless (and cache-path (plusp (length cache-path)))
    (error "workreplay: missing --set workreplay-cache=..."))
  (let ((r1 (let ((cached (%cache-read cache-path)))
              (if cached
                  (read-from-string cached)
                  (let ((out (worker-map
                              (lambda (i)
                                (when (or (= i 4) (= i 8))
                                  (error "boom-1-~D" i))
                                (* i i))
                              '(1 2 3 4 5 6 7 8 9 10)
                              :what "first replay search"
                              :failed (lambda (i msg)
                                        (list :failed i
                                              (cond ((search "boom-1-4" msg) "boom-1-4")
                                                    ((search "boom-1-8" msg) "boom-1-8")
                                                    (t msg)))))))
                    (%cache-write cache-path (prin1-to-string out))
                    out))))
        (r2 (worker-map
             (lambda (i)
               (when (= i 2)
                 (error "boom-2-~D" i))
               (+ i 100))
             '(1 2 3 4)
             :what "second replay search"
             :failed (lambda (i msg)
                       (list :failed i (if (search "boom-2-2" msg) "boom-2-2" msg))))))
    (format t "r1=~S~%r2=~S~%" r1 r2)))
