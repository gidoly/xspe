;;;; appcont.lisp - the application's content (libSceAppContent): its parameters, add-on content (none),
;;;; download data, temporary data, entitlements.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The game has no add-on content and no entitlement: nothing mounts, lists, downloads or is
;;;; playable but the game itself; it is not a game trial and not a PlayStation-for-trial title; the
;;;; store country is not known. Download data lives in "/download0".."/download2", temporary data in
;;;; "/temp0". Arguments, results and error codes as shadPS4's src/core/libraries/app_content
;;;; [SHADPS4], [ANYPS5] core/libs/prx/libSceAppContent/Export.cpp (SceTypes.hpp:
;;;; NpUnifiedEntitlementLabel {data[17], padding[3]}) and [KYTYPS5] src/libs/libAppContent.cpp.

(in-package :os.orbis)

;; SceAppContentBootParam: attr (no add-on content at boot) and reserved bytes
;; initialized: once Initialize ran (the calls that need it say NOT_INITIALIZED, as [ANYPS5])
(defconstant +ac-error-not-initialized+ #x80D90001)
(declaim (type u8 *ac-init*))
(defparameter *ac-init* 0)
(defhle "libSceAppContent" "sceAppContentInitialize" :ret :i32 :args ((init :addr) (boot :addr))
  (when (/= boot 0) (dotimes (i 8) (mem-write 32 (+ boot (* 4 i)) 0 :le)))
  (setq *ac-init* 1)
  0)
(defhle "libSceAppContent" "sceAppContentAppParamGetInt" :ret :i32 :args ((id :u32) (out :addr)) (mem-write 32 out 0 :le) 0)
(defhle "libSceAppContent" "sceAppContentGetAddcontInfoList" :ret :i32 :args ((label :u32) (list :addr) (n :u32) (hit :addr))
  (when (/= hit 0) (mem-write 32 hit 0 :le))
  0)
;; Add-on content: there is none, so none mounts (the mount point, 16 bytes, cleared) and none is
;; mounted. Download data: the quota sceAppContentDownload1Expand / 2Expand declared free in "/download1" and
;; "/download2" (0 KiB until then; "/download0" none). Temporary
;; data: "/temp0", one mount (BUSY a second time), with 1 GiB free (KytyPS5's answer when the host's
;; is not known). Arguments, mount points and error codes as [ANYPS5] core/libs/prx/libSceAppContent/
;; Export.cpp and [KYTYPS5] src/libs/libAppContent.cpp. The kernel's file calls do not reach "/temp0"
;; yet (kernel.lisp's mounts are "/savedataN" and "/data")
(defconstant +ac-error-parameter+ #x80D90002)
(defconstant +ac-error-busy+ #x80D90003)
(defconstant +ac-error-not-mounted+ #x80D90004)
(defconstant +ac-error-not-found+ #x80D90005)
(declaim (type (simple-array u64 (3)) *ac-dl-quota*))
(defparameter *ac-dl-quota* (make-array 3 :element-type 'u64 :initial-element 0))
(declaim (type u32 *ac-temp-mounted*))
(defparameter *ac-temp-mounted* 0)

(defhle "libSceAppContent" "sceAppContentAddcontMount" :ret :i32 :args ((service :u32) (label :addr) (mp :addr))
  (cond ((or (= mp 0) (= label 0)) +ac-error-parameter+)
        (t (guest-zero (wrap 32 mp) 16) +ac-error-not-found+)))
(defhle "libSceAppContent" "sceAppContentAddcontUnmount" :ret :i32 :args ((mp :addr))
  (if (= mp 0) +ac-error-parameter+ +ac-error-not-found+))
(defhle "libSceAppContent" "sceAppContentDownloadDataGetAvailableSpaceKb" :ret :i32 :args ((mp :addr) (out :addr))
  (cond ((or (= mp 0) (= out 0)) +ac-error-parameter+)
        ((not (and (bytes= mp "/download") (>= (mem-read 8 (+ mp 9)) 48) (<= (mem-read 8 (+ mp 9)) 50)
                   (= (mem-read 8 (+ mp 10)) 0)))
         +ac-error-not-mounted+)
        (t (mem-write 64 out (floor (aref *ac-dl-quota* (- (mem-read 8 (+ mp 9)) 48)) 1024) :le) 0)))
(defun ac-temp-p (mp)
  "is the mount point at MP \"/temp0\", mounted?"
  (declare (type u64 mp))
  (and (= *ac-temp-mounted* 1) (bytes= mp "/temp0") (= (mem-read 8 (+ mp 6)) 0)))
;; (option mount-point): option 1 formats it (clears it) as it mounts
(defhle "libSceAppContent" "sceAppContentTemporaryDataMount2" :ret :i32 :args ((option :u32) (mp :addr))
  (cond ((or (= mp 0) (> (wrap 32 option) 1)) +ac-error-parameter+)
        ((= *ac-temp-mounted* 1) +ac-error-busy+)
        (t (guest-zero (wrap 32 mp) 16)
           (put-literal mp "/temp0")
           (setq *ac-temp-mounted* 1)
           0)))
(defhle "libSceAppContent" "sceAppContentTemporaryDataFormat" :ret :i32 :args ((mp :addr))
  (cond ((= mp 0) +ac-error-parameter+)
        ((not (ac-temp-p mp)) +ac-error-not-mounted+)
        (t 0)))
(defhle "libSceAppContent" "sceAppContentTemporaryDataGetAvailableSpaceKb" :ret :i32 :args ((mp :addr) (out :addr))
  (cond ((or (= mp 0) (= out 0)) +ac-error-parameter+)
        ((not (ac-temp-p mp)) +ac-error-not-mounted+)
        (t (mem-write 64 out 1048576 :le) 0)))

;;; ---- the rest of what the references describe -----------------------------------------------------

(defconstant +ac-error-drm-no-entitlement+ #x80D90007)
(defconstant +ac-error-get-store-country+ #x80D91000)

;; an entitlement label (NpUnifiedEntitlementLabel): given, its three padding bytes 0 (a PS5 game's SDK
;; is past [ANYPS5]'s 0x01500000 and 0x03500000 thresholds, *unverified* for every title)
(defun ac-label-ok-p (label)
  (declare (type u64 label))
  (and (/= label 0) (= (mem-read 8 (+ label 17)) 0) (= (mem-read 8 (+ label 18)) 0) (= (mem-read 8 (+ label 19)) 0)))
;; (service-label label out?) of an add-on: none exists; ERR when it is not found
(defmacro define-ac-addcont (name params out err)
  `(defhle "libSceAppContent" ,name (service label ,@params)
     (cond ((= *ac-init* 0) +ac-error-not-initialized+)
           ,@(when out `(((= ,out 0) +ac-error-parameter+)))
           ((not (ac-label-ok-p label)) +ac-error-parameter+)
           (t ,err))))
(define-ac-addcont "sceAppContentAddcontDelete" () nil +ac-error-not-found+)
(define-ac-addcont "sceAppContentAddcontEnqueueDownload" () nil +ac-error-not-found+)
(define-ac-addcont "sceAppContentAddcontEnqueueDownloadSp" () nil +ac-error-not-found+)
(define-ac-addcont "sceAppContentAddcontShrink" () nil +ac-error-not-found+)
(define-ac-addcont "sceAppContentCheckBundleLicenseOnDisc" () nil +ac-error-not-found+)
(define-ac-addcont "sceAppContentGetAddcontDownloadProgress" (progress) progress +ac-error-not-found+)
(define-ac-addcont "sceAppContentGetPlayableStatus" (status) status +ac-error-not-found+)
(define-ac-addcont "sceAppContentGetAddcontInfo" (info) info +ac-error-drm-no-entitlement+)
(define-ac-addcont "sceAppContentGetEntitlementKey" (key) key +ac-error-drm-no-entitlement+)
(define-ac-addcont "sceAppContentGetDownloadedStoreCountry" (country) country +ac-error-get-store-country+)
;; by entitlement id (a string)
(defhle "libSceAppContent" "sceAppContentAddcontEnqueueDownloadByEntitlemetId" :ret :i32 :args ((id :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((= id 0) +ac-error-parameter+) (t +ac-error-not-found+)))
(defhle "libSceAppContent" "sceAppContentAddcontMountByEntitlemetId" :ret :i32 :args ((id :addr) (mp :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((or (= id 0) (= mp 0)) +ac-error-parameter+) (t +ac-error-not-found+)))
(defhle "libSceAppContent" "sceAppContentGetAddcontInfoByEntitlementId" :ret :i32 :args ((id :addr) (info :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((or (= id 0) (= info 0)) +ac-error-parameter+)
        (t +ac-error-drm-no-entitlement+)))
;; (iro-tag list n *hit): none
(defhle "libSceAppContent" "sceAppContentGetAddcontInfoListByIroTag" :ret :i32 :args ((tag :u32) (list :addr) (n :u32) (hit :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        ((and (or (= list 0) (= (wrap 32 n) 0)) (= hit 0)) +ac-error-parameter+)
        (t (when (/= hit 0) (mem-write 32 hit 0 :le)) 0)))
;; (u32*): not a game trial, not a PlayStation-for-trial title
(defmacro define-ac-flag (name)
  `(defhle "libSceAppContent" ,name (out)
     (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((= out 0) +ac-error-parameter+)
           (t (mem-write 32 out 0 :le) 0))))
(define-ac-flag "sceAppContentGetGameTrialsFlag")
(define-ac-flag "sceAppContentGetPftFlag")

;; download data: "/download0", "/download1" or "/download2", NUL-ended
(defun ac-download-p (mp)
  (declare (type u64 mp))
  (and (bytes= mp "/download") (>= (mem-read 8 (+ mp 9)) 48) (<= (mem-read 8 (+ mp 9)) 50) (= (mem-read 8 (+ mp 10)) 0)))
;; (mount-point): its files cleared; none is kept here
(defhle "libSceAppContent" "sceAppContentDownloadDataFormat" :ret :i32 :args ((mp :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((= mp 0) +ac-error-parameter+)
        ((not (ac-download-p mp)) +ac-error-not-mounted+) (t 0)))
;; (mount-point size_t*): the file system's block size, 32 KiB (*unverified*: [ANYPS5] answers the host's)
(defhle "libSceAppContent" "sceAppContentDownloadDataGetBlockSize" :ret :i32 :args ((mp :addr) (out :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((or (= out 0) (= mp 0)) +ac-error-parameter+)
        ((not (ac-download-p mp)) +ac-error-not-mounted+)
        (t (mem-write 64 out #x8000 :le) 0)))
;; (size): "/download0/1/2" may hold SIZE bytes (a quota only grows). AnyPS5
;; (core/libs/prx/libSceAppContent/Export.cpp, commit 4c882c3, facts only, GPL-2.0-only) creates the host
;; directory and keeps the maximum; download0 accepts size 0 (it still makes the directory), download1/2
;; refuse size 0.
(defhle "libSceAppContent" "sceAppContentDownload0Expand" :ret :i32 :args ((size :usize))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        (t (when (> size (aref *ac-dl-quota* 0)) (setf (aref *ac-dl-quota* 0) size)) 0)))
(defmacro define-ac-expand (name i)
  `(defhle "libSceAppContent" ,name (size)
     (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((= size 0) +ac-error-parameter+)
           (t (when (> size (aref *ac-dl-quota* ,i)) (setf (aref *ac-dl-quota* ,i) size)) 0))))
(define-ac-expand "sceAppContentDownload1Expand" 1)
(define-ac-expand "sceAppContentDownload2Expand" 2)
;; temporary data: the first mount formats it (Mount2's option 1)
(defhle "libSceAppContent" "sceAppContentTemporaryDataMount" :ret :i32 :args ((mp :addr))
  (cond ((= mp 0) +ac-error-parameter+)
        ((= *ac-temp-mounted* 1) +ac-error-busy+)
        (t (guest-zero (wrap 32 mp) 16) (put-literal mp "/temp0") (setq *ac-temp-mounted* 1) 0)))
(defhle "libSceAppContent" "sceAppContentTemporaryDataUnmount" :ret :i32 :args ((mp :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+) ((= mp 0) +ac-error-parameter+)
        ((not (ac-temp-p mp)) +ac-error-not-mounted+)
        (t (setq *ac-temp-mounted* 0) 0)))

;;; ---- checked, no known result --------------------------------------------------------------------
;;; AnyPS5 (core/libs/prx/libSceAppContent/Export.cpp, commit 4c882c3, facts only, GPL-2.0-only) checks
;;; the arguments, then returns NotImplemented (logged, 0). The checks are kept; the missing behaviour is
;;; named by TODO.

(defhle "libSceAppContent" "sceAppContentGetRegion" :ret :i32 :args ((region :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        ((= region 0) +ac-error-parameter+)
        (t (say 1 "hle: TODO sceAppContentGetRegion") 0)))
(defhle "libSceAppContent" "sceAppContentAppParamGetString" :ret :i32 :args ((param-id :u32) (value :addr) (value-size :usize))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        ((= value 0) +ac-error-parameter+)
        (t (say 1 "hle: TODO sceAppContentAppParamGetString") 0)))
(defhle "libSceAppContent" "sceAppContentRequestPatchInstall" :ret :i32 :args ((text :addr))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        ((= text 0) +ac-error-parameter+)
        (t (say 1 "hle: TODO sceAppContentRequestPatchInstall") 0)))
(defhle "libSceAppContent" "sceAppContentDownload0Shrink" :ret :i32 :args ((size :usize))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        (t (say 1 "hle: TODO sceAppContentDownload0Shrink") 0)))
(defhle "libSceAppContent" "sceAppContentDownload1Shrink" :ret :i32 :args ((size :usize))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        (t (say 1 "hle: TODO sceAppContentDownload1Shrink") 0)))
(defhle "libSceAppContent" "sceAppContentDownload2Shrink" :ret :i32 :args ((size :usize))
  (cond ((= *ac-init* 0) +ac-error-not-initialized+)
        ((= size 0) +ac-error-parameter+)
        (t (say 1 "hle: TODO sceAppContentDownload2Shrink") 0)))

(defhle-todo "libSceAppContent"
  "sceAppContentUnknown_SWVxsi_ZBlw" "#SWVxsi-ZBlw")
