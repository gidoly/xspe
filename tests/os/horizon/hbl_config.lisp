(in-package :os.horizon.kernel)

;; SwitchBrew Homebrew ABI LoaderConfig for standalone NRO boot:
;; verifies that horizon-boot writes the correct ConfigEntry records,
;; the NUL-terminated path string, and main-thread register state.

(defun check-eq (msg got want)
  (if (= got want)
      (format t "ok: ~A~%" msg)
      (format t "FAIL: ~A (got 0x~X, want 0x~X)~%" msg got want)))

;; Test 1: NRO boot triggers hbl-config-setup
(module-reset)
(setq *mod-count* 1)
(setf (aref *mod-kind* 0) +mod-nro+)
(horizon-boot #x08000000 0 0 #x08000000)
(os-setup 0)

;; main thread x0 = config base, x1 = -1
(check-eq "x0 == hbl-config-base" (aref (a64-x (aref *k-cpu* 0)) 0) +hbl-config-base+)
(check-eq "x1 == #xFFFFFFFFFFFFFFFF" (aref (a64-x (aref *k-cpu* 0)) 1) #xFFFFFFFFFFFFFFFF)

;; Entry 0 (+0x00): MainThreadHandle, key=1, val0=main-handle
(check-eq "entry0 key" (wr32 (+ +hbl-config-base+ #x00)) 1)
(check-eq "entry0 flags" (wr32 (+ +hbl-config-base+ #x04)) 0)
(check-eq "entry0 val0 == handle" (wr64 (+ +hbl-config-base+ #x08)) (aref *k-handle* 0))
(check-eq "entry0 val1" (wr64 (+ +hbl-config-base+ #x10)) 0)

;; Entry 1 (+0x18): Argv, key=5, val1=path address
(check-eq "entry1 key" (wr32 (+ +hbl-config-base+ #x18)) 5)
(check-eq "entry1 flags" (wr32 (+ +hbl-config-base+ #x1C)) 0)
(check-eq "entry1 val0" (wr64 (+ +hbl-config-base+ #x20)) 0)
(check-eq "entry1 val1 == path addr" (wr64 (+ +hbl-config-base+ #x28)) (+ +hbl-config-base+ #x200))

;; verify "sdmc" written at path address (little-endian)
(check-eq "path starts with sdmc" (wr32 (+ +hbl-config-base+ #x200)) #x636D6473)

;; Entry 2 (+0x30): SyscallAvailableHint, key=6, val0=val1=all-ones
(check-eq "entry2 key" (wr32 (+ +hbl-config-base+ #x30)) 6)
(check-eq "entry2 flags" (wr32 (+ +hbl-config-base+ #x34)) 0)
(check-eq "entry2 val0" (wr64 (+ +hbl-config-base+ #x38)) #xFFFFFFFFFFFFFFFF)
(check-eq "entry2 val1" (wr64 (+ +hbl-config-base+ #x40)) #xFFFFFFFFFFFFFFFF)

;; Entry 3 (+0x48): AppletType, key=7, val0=0, val1=0
(check-eq "entry3 key" (wr32 (+ +hbl-config-base+ #x48)) 7)
(check-eq "entry3 flags" (wr32 (+ +hbl-config-base+ #x4C)) 0)
(check-eq "entry3 val0" (wr64 (+ +hbl-config-base+ #x50)) 0)
(check-eq "entry3 val1" (wr64 (+ +hbl-config-base+ #x58)) 0)

;; Entry 4 (+0x60): EndOfList, key=0, val0=0, val1=0
(check-eq "entry4 key" (wr32 (+ +hbl-config-base+ #x60)) 0)
(check-eq "entry4 flags" (wr32 (+ +hbl-config-base+ #x64)) 0)
(check-eq "entry4 val0" (wr64 (+ +hbl-config-base+ #x68)) 0)
(check-eq "entry4 val1" (wr64 (+ +hbl-config-base+ #x70)) 0)

;; Test 2: NSO boot does NOT trigger hbl-config-setup
(module-reset)
(setq *mod-count* 1)
(setf (aref *mod-kind* 0) +mod-nso+)
(horizon-boot #x08000000 0 0 #x08000000)
(os-setup 0)

;; main thread registers remain at kernel defaults (no HBL override)
(check-eq "NSO: x0 == 0" (aref (a64-x (aref *k-cpu* 0)) 0) 0)
(check-eq "NSO: x1 == handle" (aref (a64-x (aref *k-cpu* 0)) 1) (aref *k-handle* 0))

(defmacro set-nro-path (s)
  `(progn
     ,@(loop for c across s for i from 0 collect `(setf (aref *nro-path* ,i) ,(char-code c)))
     (setq *nro-path-len* ,(length s))
     (nro-derive-sd-path)))

(defmacro check-guest-str (msg addr want)
  `(let ((ok 1))
     ,@(loop for c across want for i from 0
             collect `(when (/= (wr8 (+ ,addr ,i)) ,(char-code c)) (setq ok 0)))
     (when (/= (wr8 (+ ,addr ,(length want))) 0) (setq ok 0))
     (check-eq ,msg ok 1)))

;; Test 3: Windows NRO path containing \switch\ derives sdmc:/switch/...
(module-reset)
(setq *mod-count* 1)
(setf (aref *mod-kind* 0) +mod-nro+)
(set-nro-path "C:\\sd\\switch\\megazeux\\megazeux.nro")
(horizon-boot #x08000000 0 0 #x08000000)
(os-setup 0)
(check-guest-str "win switch argv" (+ +hbl-config-base+ #x200) "sdmc:/switch/megazeux/megazeux.nro")

;; Test 4: nested POSIX path picks last switch/ segment and normalizes case
(module-reset)
(setq *mod-count* 1)
(setf (aref *mod-kind* 0) +mod-nro+)
(set-nro-path "/home/switch/sd/Switch/hbmenu.nro")
(horizon-boot #x08000000 0 0 #x08000000)
(os-setup 0)
(check-guest-str "posix nested Switch argv" (+ +hbl-config-base+ #x200) "sdmc:/switch/hbmenu.nro")

;; Test 5: path without switch/ falls back to sdmc:/switch/app.nro
(module-reset)
(setq *mod-count* 1)
(setf (aref *mod-kind* 0) +mod-nro+)
(set-nro-path "/tmp/test.nro")
(horizon-boot #x08000000 0 0 #x08000000)
(os-setup 0)
(check-guest-str "fallback non-switch argv" (+ +hbl-config-base+ #x200) "sdmc:/switch/app.nro")
