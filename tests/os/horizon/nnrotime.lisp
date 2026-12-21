;; Regression test for nn::ro and nn::time native hooks (UNVERIFIED), running on
;; horizon kernel + nn alone without service IPC files.
(in-package :os.horizon.nn)

(defconstant +base+ #x06100000)
(defconstant +epoch+ 1767225600) ; 2026-01-01 00:00:00 UTC
(defparameter *cpu* (make-a64))

(defun put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

(defun get-cstr (addr n)
  (map 'string #'code-char (loop for i below n for c = (wr8 (+ addr i)) until (= c 0) collect c)))

(defun build-test-nro (base &key (sym-name "nro_ping") (sym-val #x200))
  "write a 0x3000-byte NRO0 with MOD0 + DT_HASH/STRTAB/SYMTAB exporting SYM-NAME -> SYM-VAL"
  (dotimes (i #x3000) (ww8 (+ base i) 0))
  (ww32 base #xD503201F)
  (ww32 (+ base 4) #x80)                           ; MOD0 at +0x80
  (ww32 (+ base #x10) #x304F524E)                  ; "NRO0"
  (ww32 (+ base #x14) 0)
  (ww32 (+ base #x18) #x3000)                      ; total size
  (ww32 (+ base #x20) 0)      (ww32 (+ base #x24) #x1000) ; text
  (ww32 (+ base #x28) #x1000) (ww32 (+ base #x2C) #x1000) ; ro
  (ww32 (+ base #x30) #x2000) (ww32 (+ base #x34) #x1000) ; data
  (ww32 (+ base #x38) #x1000)                      ; bss size
  ;; MOD0 at +0x80
  (let ((mod0 (+ base #x80)))
    (ww32 mod0 #x30444F4D)                          ; "MOD0"
    (ww32 (+ mod0 4) (- #x1100 #x80))              ; dyn offset from mod0 -> +0x1100
    (ww32 (+ mod0 8) (- #x3000 #x80))              ; bss_start
    (ww32 (+ mod0 12) (- #x4000 #x80))             ; bss_end
    (ww32 (+ mod0 24) (- #x2200 #x80)))            ; module_object -> +0x2200
  ;; .dynamic at +0x1100
  (let ((dyn (+ base #x1100)))
    (ww64 (+ dyn #x00) 4)      (ww64 (+ dyn #x08) #x1200) ; DT_HASH
    (ww64 (+ dyn #x10) 5)      (ww64 (+ dyn #x18) #x1300) ; DT_STRTAB
    (ww64 (+ dyn #x20) 6)      (ww64 (+ dyn #x28) #x1400) ; DT_SYMTAB
    (ww64 (+ dyn #x30) 10)     (ww64 (+ dyn #x38) #x40)   ; DT_STRSZ
    (ww64 (+ dyn #x40) 0)      (ww64 (+ dyn #x48) 0))     ; DT_NULL
  ;; DT_HASH at +0x1200: nbucket=1, nchain=2
  (ww32 (+ base #x1200) 1) (ww32 (+ base #x1204) 2)
  ;; DT_STRTAB at +0x1300: \0 + sym-name
  (ww8 (+ base #x1300) 0)
  (put-cstr (+ base #x1301) sym-name)
  ;; DT_SYMTAB at +0x1400: entry 0 null, entry 1 global func at sym-val
  (let ((s1 (+ base #x1400 24)))
    (ww32 s1 1)                                    ; st_name
    (ww8 (+ s1 4) (logior (ash 1 4) 2))            ; STB_GLOBAL | STT_FUNC
    (ww16 (+ s1 6) 1)                              ; shndx = 1
    (ww64 (+ s1 8) sym-val)                        ; st_value
    (ww64 (+ s1 16) 16)))

(kernel-reset)
(nnro-reset)
(nntime-reset)
(vm-alloc-map +base+ #x20000)

;; ---- 1. nn::ro ----
(let ((port (+ +base+ #x100))
      (bsz (+ +base+ #x120))
      (info (+ +base+ #x200))
      (nrr (+ +base+ #x1000))
      (bad-nrr (+ +base+ #x2000))
      (nro (+ +base+ #x4000))
      (bss (+ +base+ #x8000))
      (nro2 (+ +base+ #xA000))
      (bss2 (+ +base+ #xE000))
      (mod1 (+ +base+ #x300))
      (mod2 (+ +base+ #x340))
      (name (+ +base+ #x400))
      (out-addr (+ +base+ #x440)))
  (hk/nnro-initialize *cpu*)
  (put-cstr port "ro:1")
  (hk/nnro-initialize-with-port-name *cpu* port)
  (format t "ro kind=~D~%" *nnro-kind*)

  ;; NRR registration & invalid magic
  (ww32 bad-nrr #x12345678)
  (ww32 nrr #x3052524E)
  (ww32 (+ nrr +nrr-size-at+) #x1000)
  (format t "ro nrr bad=~X ok=~X state=~D same-nrr=~D~%"
          (hk/nnro-register-module-info *cpu* info bad-nrr)
          (hk/nnro-register-module-info *cpu* info nrr)
          (wr32 info)
          (if (= (wr64 (+ info 8)) nrr) 1 0))
  (hk/nnro-unregister-module-info *cpu* info)
  (format t "ro nrr after-unreg state=~D~%" (wr32 info))
  (format t "ro invalid-addr=(~X ~X ~X ~X ~X ~X)~%"
          (hk/nnro-register-module-info *cpu* 0 nrr)
          (hk/nnro-register-module-info *cpu* info 0)
          (hk/nnro-register-module-info *cpu* info (+ nrr 4))
          (hk/nnro-load-module *cpu* 0 nro bss #x1000 0)
          (hk/nnro-load-module *cpu* mod1 0 bss #x1000 0)
          (hk/nnro-load-module *cpu* mod1 nro 0 #x1000 0))

  ;; GetBufferSize & invalid NRO magic
  (build-test-nro nro :sym-name "ro_sym" :sym-val #x200)
  (build-test-nro nro2 :sym-name "ro_sym" :sym-val #x440)
  (hk/nnro-get-buffer-size *cpu* bsz nro)
  (ww32 bad-nrr #xDEADBEEF)
  (format t "ro bufsz=~X bad-nro=~X~%"
          (wr64 bsz)
          (hk/nnro-load-module *cpu* mod1 bad-nrr bss #x1000 0))

  ;; Load 2 NROs, test LookupSymbol, LookupModuleSymbol, LookupNextSymbol, UnloadModule
  (let ((r1 (hk/nnro-load-module *cpu* mod1 nro bss #x1000 0))
        (r2 (hk/nnro-load-module *cpu* mod2 nro2 bss2 #x1000 0))
        (b1 (aref *nnro-nro-base* 0))
        (b2 (aref *nnro-nro-base* 1)))
    (put-cstr name "ro_sym")
    (let ((lk1 (hk/nnro-lookup-symbol *cpu* out-addr name))
          (a-all (wr64 out-addr)))
      (let ((lkm2 (hk/nnro-lookup-module-symbol *cpu* out-addr mod2 name))
            (a-m2 (wr64 out-addr)))
        (setf (aref (a64-x *cpu*) 30) (+ b1 #x100))
        (let ((lkn (hk/nnro-lookup-next-symbol *cpu* out-addr name))
              (a-next (wr64 out-addr)))
          (put-cstr name "no_such_sym")
          (let ((lk-miss (hk/nnro-lookup-symbol *cpu* out-addr name)))
            (format t "ro load=(~X ~X) state=(~D ~D) sym=(~X ~D ~X ~D ~X ~D miss=~X)~%"
                    r1 r2 (wr32 (+ mod1 8)) (wr32 (+ mod2 8))
                    lk1 (if (= a-all (+ b1 #x200)) 1 0)
                    lkm2 (if (= a-m2 (+ b2 #x440)) 1 0)
                    lkn (if (= a-next (+ b2 #x440)) 1 0)
                    lk-miss)))))
    (hk/nnro-unload-module *cpu* mod1)
    (hk/nnro-unload-module *cpu* mod2)
    (format t "ro after-unload state=(~D ~D)~%" (wr32 (+ mod1 8)) (wr32 (+ mod2 8))))
  (hk/nnro-finalize *cpu*))

;; ---- 2. nn::time ----
(let ((out (+ +base+ #x1000))
      (ctx (+ +base+ #x1040))
      (pt (+ +base+ #x1080))
      (ts (+ +base+ #x10C0))
      (ts2 (+ +base+ #x1100))
      (loc (+ +base+ #x1140))
      (rule (+ +base+ #x4000))
      (tm (+ +base+ #x8100))
      (cal (+ +base+ #x8120))
      (cinfo (+ +base+ #x8140))
      (cnt (+ +base+ #x8180))
      (pout (+ +base+ #x81A0))
      (snap1 (+ +base+ #x8200))
      (snap2 (+ +base+ #x8300))
      (snap3 (+ +base+ #x8400))
      (span (+ +base+ #x8500))
      (names (+ +base+ #x9000)))
  (format t "time uninit get=~X is=~D now=~D~%"
          (hk/nntime-user-get-current-time *cpu* out)
          (hk/nntime-is-initialized *cpu*)
          (hk/nntime-user-now *cpu*))
  (format t "time init=(~X ~X mismatch=~X) is=~D fin1=~X is1=~D fin2=~X is2=~D~%"
          (hk/nntime-initialize *cpu*)
          (hk/nntime-initialize *cpu*)
          (hk/nntime-initialize-for-menu *cpu*)
          (hk/nntime-is-initialized *cpu*)
          (hk/nntime-finalize *cpu*)
          (hk/nntime-is-initialized *cpu*)
          (hk/nntime-finalize *cpu*)
          (hk/nntime-is-initialized *cpu*))
  (hk/nntime-initialize *cpu*)
  (format t "time epoch user-now=~D steady=~D year=~D zones=~D~%"
          (hk/nntime-user-now *cpu*)
          (hk/nntime-steady-now *cpu*)
          (hk/nntime-initial-year *cpu*)
          (hk/nntime-total-location-name-count *cpu*))
  (clock-skip 10000000) ; +10s
  (hk/nntime-user-get-current-time *cpu* out)
  (hk/nntime-user-get-context *cpu* ctx)
  (hk/nntime-steady-get-current-time-point *cpu* pt)
  (hk/nntime-user-get-current-timespec *cpu* ts)
  (hk/nntime-steady-get-current-timespec *cpu* ts2)
  (format t "time +10s out=~D steady=~D ts=(~D,~D) sts=(~D,~D) ctx-eq-pt=~D set=~X~%"
          (wr64 out)
          (hk/nntime-steady-now *cpu*)
          (wr64 ts) (wr64 (+ ts 8))
          (wr64 ts2) (wr64 (+ ts2 8))
          (if (and (= (wr64 (+ ctx 16)) (wr64 (+ pt 8)))
                   (= (wr64 (+ ctx 24)) (wr64 (+ pt 16))))
              1 0)
          (hk/nntime-set-ephemeral-time *cpu* out))

  ;; Adjustable clocks & snapshots
  (hk/nntime-snapshot-create-adjustable *cpu* snap1)
  (clock-skip 5000000) ; +5s -> +15s total
  (hk/nntime-adjustable-user-adjust *cpu*)
  (hk/nntime-snapshot-create-adjustable *cpu* snap2)
  (hk/nntime-snapshot-create-standard *cpu* snap3)
  (format t "time adj-now=~D std-now=~D span-ok=~D span-ns=~D diff=~D~%"
          (hk/nntime-adjustable-user-now *cpu*)
          (hk/nntime-user-now *cpu*)
          (hk/nntime-span-between *cpu* span snap1 snap2)
          (wr64 span)
          (hk/nntime-user-difference *cpu* snap1 snap3))

  ;; Timezones & calendar conversion
  (hk/nntime-get-time-zone-rule-version *cpu* out)
  (hk/nntime-get-device-location-name *cpu* loc)
  (let ((dev-loc (get-cstr loc 8)))
    (hk/nntime-load-location-name-list *cpu* cnt names 3 0)
    (let ((list-cnt (wr32 cnt)))
      (put-cstr loc "Etc/GMT+5")
      (let ((r-ok (hk/nntime-load-time-zone-rule *cpu* rule loc)))
        (put-cstr loc "Mars/Olympus")
        (let ((r-bad (hk/nntime-load-time-zone-rule *cpu* rule loc)))
          (ww64 tm +epoch+) ; 2026-01-01 00:00:00 UTC -> 2025-12-31 19:00:00 in Etc/GMT+5 (-18000s)
          (let ((c-utc (hk/nntime-to-calendar-time *cpu* cal cinfo tm))
                (u-y (sext 16 (wr16 cal))) (u-m (wr8 (+ cal 2))) (u-d (wr8 (+ cal 3))) (u-h (wr8 (+ cal 4)))
                (u-dow (wr32 cinfo)) (u-doy (wr32 (+ cinfo 4))))
            (let ((c-tz (hk/nntime-to-calendar-time-rule *cpu* cal cinfo tm rule))
                  (t-y (sext 16 (wr16 cal))) (t-m (wr8 (+ cal 2))) (t-d (wr8 (+ cal 3))) (t-h (wr8 (+ cal 4)))
                  (t-off (sext 32 (wr32 (+ cinfo 20)))))
              (let ((p-tz (hk/nntime-to-posix-time-rule *cpu* cnt pout 2 cal rule)))
                (format t "time tz ver=~S dev=~S list=(~D ~S ~S ~S) rule=(~X ~X)~%"
                        (get-cstr out 16) dev-loc
                        list-cnt (get-cstr names 16) (get-cstr (+ names #x24) 16) (get-cstr (+ names #x48) 16)
                        r-ok r-bad)
                (format t "time cal utc=(~X ~D-~2,'0D-~2,'0D ~2,'0D dow=~D doy=~D) tz=(~X ~D-~2,'0D-~2,'0D ~2,'0D off=~D) posix=(~X ~D eq=~D)~%"
                        c-utc u-y u-m u-d u-h u-dow u-doy
                        c-tz t-y t-m t-d t-h t-off
                        p-tz (wr64 pout) (if (= (wr64 pout) +epoch+) 1 0))
                ;; Calendar per-month/leap validation and null-pointer guards in ToPosixTime
                (flet ((try-date (y m d)
                         (ww64 cal (logior (ldb (byte 16 0) y) (ash m 16) (ash d 24)))
                         (hk/nntime-to-posix-time-rule *cpu* cnt pout 1 cal rule)))
                  (format t "time posix-val=(~X ~X ~X ~X ~X ~X null=~X)~%"
                          (try-date 2023 2 29) (try-date 1900 2 29)
                          (try-date 2024 2 30) (try-date 2024 4 31)
                          (try-date 2024 2 29) (try-date 2000 2 29)
                          (hk/nntime-to-posix-time-rule *cpu* 0 pout 1 cal rule)))))))))))
