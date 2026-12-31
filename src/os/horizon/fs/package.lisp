;;;; package.lisp - the OS.HORIZON.FS package: the storage behind Horizon's file system service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What fsp-srv (src/os/horizon/service/fsp.lisp) serves, and later the
;;;; SDK's nn::fs functions that the kit answers natively, with no IPC: the
;;;; game's RomFS from its extracted folder, and the folders of the save data
;;;; and of the SD card in the platform's file system (src/os/horizon/fs/README.md).

(defpackage :os.horizon.fs
  (:use :cl :core :lib :lib.mii :os.horizon)
  (:import-from :os.horizon.kernel #:rc-ok #:rc-out-of-handles)
  (:export
    ;; the results (path.lisp)
    #:rc-fs-path-not-found #:rc-fs-path-already-exists #:rc-fs-directory-not-empty
    #:rc-fs-usable-space-not-enough #:rc-fs-partition-not-found #:rc-fs-target-not-found #:rc-fs-out-of-range
    #:rc-fs-too-long-path #:rc-fs-directory-unobtainable #:rc-fs-directory-undeletable
    #:rc-fs-directory-unrenamable #:rc-fs-invalid-offset #:rc-fs-invalid-size #:rc-fs-invalid-mode-for-file-open
    #:rc-fs-file-extension-without-open-mode-allow-append #:rc-fs-read-unpermitted #:rc-fs-write-unpermitted
    #:rc-fs-unsupported-operation #:rc-fs-write-mode-file-not-closed
    ;; a guest path (path.lisp)
    #:fs-path-read #:*fs-norm* #:*fs-norm-len*
    ;; the RomFS (romfs.lisp)
    #:romfs-init #:romfs-init-dump #:romfs-init-nro #:romfs-read #:romfs-read-flat
    #:romfs-read-direct-begin #:romfs-read-direct-end #:*romfs-size* #:*romfs-kind* #:+romfs-none+ #:+romfs-image+
    #:+romfs-built+ #:+romfs-dump+
    #:*romfs-dirs* #:*romfs-files* #:*romfs-meta-size* #:*romfs-data-off* #:*romfs-gen*
    #:*romfs-cache-hits* #:*romfs-cache-misses* #:*romfs-cache-saves*
    ;; the system data by its id (sysdata.lisp)
    #:sysdata-open #:sysdata-size #:sysdata-read #:sysdata-reset #:+sd-none+ #:+sd-miimodel+ #:+sd-empty+ #:+sd-ngword2+ #:+sd-fw-base+
    ;; the file systems of folders, their files and directories (files.lisp)
    #:fss-max #:file-max #:dir-max #:fs-none #:fss-open-save #:fss-open-save-ro #:fss-open-sd #:fss-close
    #:fss-commit #:fss-delete-save #:fss-delete-save-by-id #:fss-save-exists-p #:fss-save-size #:fs-set-save-root
    #:fs-create #:fs-remove
    #:fs-rename #:fs-entry-type #:fs-file-open #:fs-dir-open #:fs-time-stamp #:*fs-out* #:file-read
    #:file-read-begin #:file-read-staged #:file-read-end #:file-write
    #:file-flush #:file-set-size #:file-size #:file-close #:dir-read #:dir-count #:dir-close #:fs-files-reset
    #:fs-free-space #:fs-total-space #:*fss-used* #:*file-used* #:*dir-used*
    ;; the launch (files.lisp)
    #:fs-launch #:fs-temp-empty
    ;; the reference's platform file system, for the tests (host.lisp)
    #:ref-nx-fs-reset #:ref-nx-fs-put #:ref-nx-fs-dump #:*ref-nx-name-max*))
