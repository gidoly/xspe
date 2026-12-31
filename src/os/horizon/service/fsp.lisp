;;;; fsp.lisp - fsp-srv: the game's RomFS as an IStorage, its saves and the SD card as IFileSystems.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/filesystem/fs.c ([SCARLETNX]: the
;;;; nn_fssrv_sf_* handlers, at the commit before its fsp-srv went, 3e55ae45).
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's fs.swipc first declared them (src/os/horizon/ipc/ifaces.lisp). The storage is
;;;; src/os/horizon/fs: an IFileSystem, an IFile and an IDirectory each
;;;; keep their slot of its tables in *OBJ-DATA*, and give it back when
;;;; their last reference goes (FSP-OBJ-FREED, hooks.lisp).
;;;;
;;;;   * OpenSaveDataFileSystem (51), its forms by system save id (52) and
;;;;     read-only (53): the save of the attribute's type (the
;;;;     SaveDataAttribute at 8: the program id at 0, the user id at 8, the
;;;;     system save id at 0x18, the type at 0x20). OpenSdCardFileSystem
;;;;     (18): the SD card. IsSdCardAccessible (631): yes.
;;;;   * OpenDataStorageByCurrentProcess (200), by the program id when it is
;;;;     the game's (201), with program index 0 (205): the RomFS. A game with
;;;;     no RomFS gets a storage of size 0 (said once). Another program or
;;;;     index: TargetNotFound.
;;;;   * OpenDataStorageByDataId (202): a system data's RomFS image
;;;;     (src/os/horizon/fs/sysdata.lisp: the MiiModel made in code, any
;;;;     other an archive with no file); TargetNotFound, said, when the
;;;;     staging area has no room for it.
;;;;   * The file systems and storages of other partitions (0, 2, 7, 8, 9,
;;;;     11, 12, 17, 19, 30, 31, 36, 100, 110, 203, 204, 206, 1008):
;;;;     PartitionNotFound, as on a console with no such content (204 with
;;;;     an index past 0: TargetNotFound).
;;;;   * GetProgramIndexForAccessLog (1011): program 0 of 1.
;;;;   * A transfer (IStorage and IFile Read and Write): a negative offset is
;;;;     InvalidOffset, a negative size or one past the buffer InvalidSize.
;;;;     The RomFS is read-only (Write and SetSize: UnsupportedOperation); a
;;;;     read past its end is OutOfRange.
;;;;   * IFileSystem, IFile and IDirectory: src/os/horizon/fs/files.lisp.
;;;;
;;;;   * OpenSaveDataInfoReader (60, 61, 62): ISaveDataInfoReader whose
;;;;     ReadSaveDataInfo answers 0 entries (from ScarletNX).
;;;;   * ReadSaveDataFileSystemExtraDataWithMaskBySaveDataAttribute (71):
;;;;     attribute, owner and am's sizes masked into extra_data
;;;;     (from ScarletNX).
;;;;   * OpenDeviceOperator (400), OpenSaveDataTransferProhibiter (83),
;;;;     Open*DetectionEventNotifier / OpenSystemDataUpdateEventNotifier
;;;;     (500, 501, 510) and OpenMultiCommitManager (1200): sub-objects and
;;;;     unsignaled detection events, IMultiCommitManager Add/Commit across
;;;;     up to 10 open file systems (from ScarletNX).

(in-package :os.horizon.service)

(defconstant rc-fs-invalid-argument #x2EE202)                    ; 2-6001 InvalidArgument
(defconstant rc-fs-multi-commit-has-overlapping-targets #x327E02) ; 2-6463 MultiCommitHasOverlappingTargets
(defconstant rc-fs-multi-commit-file-system-limit #x346C02)       ; 2-6710 MultiCommitFileSystemLimit
(defconstant +fs-multi-commit-max+ 10)
(defconstant +fs-extra-data-size+ #x200)
(defconstant +fs-extra-owner+ #x40)
(defconstant +fs-extra-available+ #x58)
(defconstant +fs-extra-journal+ #x60)

(defconstant +fsp-reg-cap+ 8)

(declaim
  (type u8 *fsp-save-root-set* *fsp-prog-verif-enabled*)
  (type u32 *fsp-said* *fsp-sd-accessible* *fsp-access-log-mode* *fsp-auto-save-disabled*
        *fsp-access-log-bytes* *fsp-reg-count*)
  (type u64 *fsp-current-pid* *fsp-loader-pid* *fsp-reg-current-pid*)
  (type (simple-array u8 (16)) *fsp-sd-seed*)
  (type (simple-array u8 (8)) *fsp-reg-used* *fsp-reg-storage*)
  (type (simple-array u64 (8)) *fsp-reg-pid* *fsp-reg-prog*))

(defparameter *fsp-said* 0)   ; bit 0: no RomFS said
(defparameter *fsp-sd-accessible* 1)
(defparameter *fsp-access-log-mode* 0)
(defparameter *fsp-auto-save-disabled* 0)
(defparameter *fsp-current-pid* 0)
(defparameter *fsp-loader-pid* 0)
(defparameter *fsp-reg-current-pid* 0)
(defparameter *fsp-save-root-set* 0)
(defparameter *fsp-prog-verif-enabled* 1)
(defparameter *fsp-access-log-bytes* 0)
(defparameter *fsp-sd-seed* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *fsp-reg-count* 0)
(defparameter *fsp-reg-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *fsp-reg-pid* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *fsp-reg-prog* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *fsp-reg-storage* (make-array 8 :element-type 'u8 :initial-element 0))

(declaim (notinline fsp-save-size))
(defun fsp-save-size (type journal)
  (declare (type (unsigned-byte 32) type journal) (ignorable type journal))
  0)

(defun fsp-reset ()
  (fs-files-reset)
  (sysdata-reset)
  (setq *fsp-said* 0 *fsp-sd-accessible* 1 *fsp-access-log-mode* 0 *fsp-auto-save-disabled* 0
        *fsp-current-pid* 0 *fsp-loader-pid* 0 *fsp-reg-current-pid* 0
        *fsp-save-root-set* 0 *fsp-prog-verif-enabled* 1 *fsp-access-log-bytes* 0
        *fsp-reg-count* 0)
  (dotimes (i 16) (setf (aref *fsp-sd-seed* i) 0))
  (dotimes (i +fsp-reg-cap+)
    (setf (aref *fsp-reg-used* i) 0 (aref *fsp-reg-pid* i) 0
          (aref *fsp-reg-prog* i) 0 (aref *fsp-reg-storage* i) 0))
  nil)

;; the last reference to object O went: its slot of the storage's tables back
(defun fsp-obj-freed (o)
  (declare (type u32 o))
  (let ((i (aref *obj-iface* o)) (d (aref *obj-data* o)))
    (cond ((= i (iface-of "nn::fssrv::sf::IFileSystem")) (fss-close d))
          ((= i (iface-of "nn::fssrv::sf::IFile")) (file-close d))
          ((= i (iface-of "nn::fssrv::sf::IDirectory")) (dir-close d))
          ((= i (iface-of "nn::fssrv::sf::IEventNotifier")) (event-unref d))))
  nil)

(defmacro fsp-give-plain (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) 0)))
       (declare (type u32 ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

(defmacro fsp-give-notifier (var)
  (let ((e (gensym "EV")) (o (gensym "OBJ")))
    `(let ((,e (event-new 0)))
       (declare (type u32 ,e))
       (if (= ,e event-max)
           rc-out-of-handles
           (let ((,o (obj-new (iface-of "nn::fssrv::sf::IEventNotifier") 0)))
             (declare (type u32 ,o))
             (if (= ,o obj-max)
                 (progn (event-unref ,e) rc-out-of-handles)
                 (progn (setf (aref *obj-data* ,o) ,e) (setq ,var (+ ,o 1)) rc-ok)))))))

;; byte I of nn::fs::SaveDataExtraData (ScarletNX fs.c)
(defun fsp-extra-byte (attribute i owner available journal)
  (declare (type u64 attribute owner available journal) (type u32 i))
  (cond ((< i 8) (ldb (byte 8 (* 8 i)) owner))
        ((< i #x40) (wr8 (+ attribute i)))
        ((and (>= i +fs-extra-owner+) (< i (+ +fs-extra-owner+ 8)))
         (ldb (byte 8 (* 8 (- i +fs-extra-owner+))) owner))
        ((and (>= i +fs-extra-available+) (< i (+ +fs-extra-available+ 8)))
         (ldb (byte 8 (* 8 (- i +fs-extra-available+))) available))
        ((and (>= i +fs-extra-journal+) (< i (+ +fs-extra-journal+ 8)))
         (ldb (byte 8 (* 8 (- i +fs-extra-journal+))) journal))
        (t 0)))

;; an object of IFACE that keeps the storage's slot SLOT (FS-NONE: none was
;; free), into the output VAR -> the result; the slot closed with CLOSE when
;; no object is free
(defmacro fsp-give (var iface slot close)
  (let ((s (gensym "SLOT")) (o (gensym "OBJ")))
    `(let ((,s ,slot))
       (declare (type u32 ,s))
       (if (= ,s fs-none)
           rc-out-of-handles
           (let ((,o (obj-new (iface-of ,iface) 0)))
             (declare (type u32 ,o))
             (if (= ,o obj-max)
                 (progn (,close ,s) rc-out-of-handles)
                 (progn (setf (aref *obj-data* ,o) ,s) (setq ,var (+ ,o 1)) rc-ok)))))))

(defun fsp-storage ()
  "the RomFS's storage -> an object's index + 1, or 0"
  (when (and (= *romfs-kind* +romfs-none+) (= (logand *fsp-said* 1) 0))
    (setq *fsp-said* (logior *fsp-said* 1))
    (ipc-say 1 "fsp-srv: the game has no RomFS: its storage is empty"))
  (let ((o (obj-new (iface-of "nn::fssrv::sf::IStorage") 0)))
    (declare (type u32 o))
    (if (= o obj-max) 0 (+ o 1))))

(defmacro fsp-give-storage (var)
  (let ((s (gensym "S")))
    `(let ((,s (fsp-storage)))
       (if (= ,s 0) rc-out-of-handles (progn (setq ,var ,s) rc-ok)))))

(defun fsp-give-sysdata (data-id)
  "an IStorage of the system data DATA-ID (sysdata.lisp: the MiiModel, or an archive with no file) -> an object's
   index + 1; 0 with no object free; #xFFFFFFFF when its image could not be made"
  (declare (type u64 data-id))
  (let ((which (sysdata-open data-id)))
    (declare (type u32 which))
    (if (= which +sd-none+)
        #xFFFFFFFF
        (let ((o (obj-new (iface-of "nn::fssrv::sf::IStorage") 0)))
          (declare (type u32 o))
          (if (= o obj-max) 0 (progn (setf (aref *obj-data* o) which) (+ o 1)))))))

(defun fsp-check-transfer (offset size buffer-size)
  "a transfer of SIZE bytes at OFFSET (signed) through a buffer of
   BUFFER-SIZE bytes -> 0, or the result that refuses it"
  (declare (type (signed-byte 64) offset size) (type u64 buffer-size))
  (cond ((< offset 0) rc-fs-invalid-offset)
        ((< size 0) rc-fs-invalid-size)
        ((> size buffer-size) rc-fs-invalid-size)
        (t rc-ok)))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 0 "OpenFileSystem"
  :args ((type "nn::fs::FileSystemProxyType"))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

;; UNVERIFIED: record calling process id
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1 "SetCurrentProcess"
  :args ((pid pid))
  (setq *fsp-current-pid* pid)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 2 "OpenDataFileSystemByCurrentProcess"
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 7 "OpenFileSystemWithPatch"
  :args ((program-id "nn::ncm::ProgramId") (type "nn::fs::FileSystemProxyType"))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 8 "OpenFileSystemWithId"
  :args ((program-id "nn::ncm::ProgramId") (type "nn::fs::FileSystemProxyType"))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 9 "OpenDataFileSystemByProgramId"
  :args ((program-id "nn::ncm::ProgramId"))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 11 "OpenBisFileSystem"
  :args ((partition-id u32))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 12 "OpenBisStorage"
  :args ((partition-id u32))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 17 "OpenHostFileSystem"
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 18 "OpenSdCardFileSystem"
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (fsp-give filesystem "nn::fssrv::sf::IFileSystem" (fss-open-sd) fss-close))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 19 "FormatSdCardFileSystem"
  rc-fs-partition-not-found)

(defun fsp-create-save (kind attr)
  "ensure host save folder exists for KIND and SaveDataAttribute ADDR, closing handle immediately (UNVERIFIED)"
  (declare (type u32 kind) (type u64 attr))
  (let ((s (fss-open-save kind attr)))
    (declare (type u32 s))
    (if (= s fs-none)
        rc-out-of-handles
        (progn (fss-close s) rc-ok))))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 22 "CreateSaveDataFileSystem"
  :args ((attribute "nn::fs::SaveDataAttribute") (creation-info "nn::fs::SaveDataCreationInfo")
         (meta-info "nn::fs::SaveDataMetaInfo"))
  (fsp-create-save (wr8 (+ attribute #x20)) attribute))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 23 "CreateSaveDataFileSystemBySystemSaveDataId"
  :args ((attribute "nn::fs::SaveDataAttribute") (creation-info "nn::fs::SaveDataCreationInfo"))
  (fsp-create-save (wr8 (+ attribute #x20)) attribute))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 25 "DeleteSaveDataFileSystemBySaveDataSpaceId"
  :args ((space-id "nn::fs::SaveDataSpaceId") (save-data-id u64))
  (fss-delete-save-by-id save-data-id))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 26 "FormatSdCardDryRun"
  rc-ok)

;; UNVERIFIED: host filesystem handles exFAT-sized files cleanly
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 27 "IsExFatSupported"
  :outs ((supported b8))
  (setq supported 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 28 "DeleteSaveDataFileSystemBySaveDataAttribute"
  :args ((space-id "nn::fs::SaveDataSpaceId") (attribute "nn::fs::SaveDataAttribute"))
  (fss-delete-save (wr8 (+ attribute #x20)) attribute (wr16 (+ attribute #x22))))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 30 "OpenGameCardStorage"
  :args ((handle u32) (partition u32))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 31 "OpenGameCardFileSystem"
  :args ((handle u32) (partition u32))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 32 "ExtendSaveDataFileSystem"
  :args ((space-id "nn::fs::SaveDataSpaceId") (save-data-id u64) (available-size i64) (journal-size i64))
  (if (or (< available-size 0) (< journal-size 0)) rc-fs-invalid-size rc-ok))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 33 "DeleteCacheStorage"
  :args ((index u16))
  (fss-delete-save 5 0 index))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 34 "GetCacheStorageSize"
  :args ((index u16))
  :outs ((size i64) (journal-size i64))
  (setq size (fss-save-size 5 0 index 0)
        journal-size (fss-save-size 5 0 index 1))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 35 "CreateSaveDataFileSystemWithHashSalt"
  :args ((attribute "nn::fs::SaveDataAttribute") (creation-info "nn::fs::SaveDataCreationInfo")
         (meta-info "nn::fs::SaveDataMetaInfo") (salt "nn::fs::HashSalt"))
  (fsp-create-save (wr8 (+ attribute #x20)) attribute))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 36 "OpenHostFileSystemWithOption"
  :args ((option u32))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 37 "CreateSaveDataFileSystemWithCreationInfo2"
  :buffers ((creation-info #x19 (bytes #x200)))
  (if (< creation-info-size #x40)
      rc-fs-invalid-argument
      (fsp-create-save (wr8 (+ creation-info #x20)) creation-info)))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 51 "OpenSaveDataFileSystem"
  :args ((space-id "nn::fs::SaveDataSpaceId") (attribute "nn::fs::SaveDataAttribute"))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (fsp-give filesystem "nn::fssrv::sf::IFileSystem" (fss-open-save (wr8 (+ attribute #x20)) attribute) fss-close))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 52 "OpenSaveDataFileSystemBySystemSaveDataId"
  :args ((space-id "nn::fs::SaveDataSpaceId") (attribute "nn::fs::SaveDataAttribute"))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (fsp-give filesystem "nn::fssrv::sf::IFileSystem" (fss-open-save (wr8 (+ attribute #x20)) attribute) fss-close))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 53 "OpenReadOnlySaveDataFileSystem"
  :args ((space-id "nn::fs::SaveDataSpaceId") (attribute "nn::fs::SaveDataAttribute"))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (fsp-give filesystem "nn::fssrv::sf::IFileSystem" (fss-open-save-ro (wr8 (+ attribute #x20)) attribute) fss-close))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 60 "OpenSaveDataInfoReader"
  :out-objects ((reader "nn::fssrv::sf::ISaveDataInfoReader"))
  (fsp-give-plain reader "nn::fssrv::sf::ISaveDataInfoReader"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 61 "OpenSaveDataInfoReaderBySaveDataSpaceId"
  :args ((space-id "nn::fs::SaveDataSpaceId"))
  :out-objects ((reader "nn::fssrv::sf::ISaveDataInfoReader"))
  (fsp-give-plain reader "nn::fssrv::sf::ISaveDataInfoReader"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 62 "OpenSaveDataInfoReaderOnlyCacheStorage"
  :out-objects ((reader "nn::fssrv::sf::ISaveDataInfoReader"))
  (fsp-give-plain reader "nn::fssrv::sf::ISaveDataInfoReader"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 71 "ReadSaveDataFileSystemExtraDataWithMaskBySaveDataAttribute"
  :args ((space-id "nn::fs::SaveDataSpaceId") (attribute "nn::fs::SaveDataAttribute"))
  :buffers ((extra-data #x6) (mask #x5))
  (let* ((prog (wr64 attribute))
         (type (wr8 (+ attribute #x20)))
         (owner (if (and (/= type 0) (= prog 0)) *npdm-title* prog))
         (available (fsp-save-size type 0))
         (journal (fsp-save-size type 1))
         (n (min +fs-extra-data-size+ (min extra-data-size mask-size))))
    (declare (type u64 prog owner available journal n) (type u32 type))
    (dotimes (i n)
      (ww8 (+ extra-data i) (logand (fsp-extra-byte attribute i owner available journal) (wr8 (+ mask i)))))
    rc-ok))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 83 "OpenSaveDataTransferProhibiter"
  :args ((application-id "nn::ncm::ApplicationId"))
  :out-objects ((prohibiter "nn::fssrv::sf::ISaveDataTransferProhibiter"))
  (fsp-give-plain prohibiter "nn::fssrv::sf::ISaveDataTransferProhibiter"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 100 "OpenImageDirectoryFileSystem"
  :args ((storage-id u32))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 110 "OpenContentStorageFileSystem"
  :args ((content-storage-id u32))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 200 "OpenDataStorageByCurrentProcess"
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  (fsp-give-storage storage))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 201 "OpenDataStorageByProgramId"
  :args ((program-id "nn::ncm::ProgramId"))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  (cond ((= program-id *npdm-title*) (fsp-give-storage storage))
        ((< (fw-find program-id) +fw-max+)
         (let ((s (fsp-give-sysdata program-id)))
           (declare (type u32 s))
           (cond ((= s 0) rc-out-of-handles)
                 ((= s #xFFFFFFFF) rc-fs-target-not-found)
                 (t (setq storage s) rc-ok))))
        (t rc-fs-target-not-found)))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 202 "OpenDataStorageByDataId"
  :args ((data-id "nn::ncm::DataId") (storage-id "nn::ncm::StorageId"))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  (let ((s (fsp-give-sysdata data-id)))
    (declare (type u32 s))
    (cond ((= s 0) rc-out-of-handles)
          ((= s #xFFFFFFFF) rc-fs-target-not-found)
          (t (setq storage s) rc-ok))))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 203 "OpenPatchDataStorageByCurrentProcess"
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 204 "OpenDataFileSystemWithProgramIndex"
  :args ((program-index u8))
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (if (/= program-index 0) rc-fs-target-not-found rc-fs-partition-not-found))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 205 "OpenDataStorageWithProgramIndex"
  :args ((program-index u8))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  (if (/= program-index 0) rc-fs-target-not-found (fsp-give-storage storage)))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 206 "OpenDataStorageByPath"
  :args ((attributes "nn::fs::ContentAttributes") (type u32))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((storage "nn::fssrv::sf::IStorage"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 400 "OpenDeviceOperator"
  :out-objects ((device-operator "nn::fssrv::sf::IDeviceOperator"))
  (fsp-give-plain device-operator "nn::fssrv::sf::IDeviceOperator"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 500 "OpenSdCardDetectionEventNotifier"
  :out-objects ((notifier "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier notifier))

;; UNVERIFIED: ported from ScarletNX fs.c
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 501 "OpenGameCardDetectionEventNotifier"
  :out-objects ((notifier "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier notifier))

;; UNVERIFIED: ported from ScarletNX fs.c
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 510 "OpenSystemDataUpdateEventNotifier"
  :out-objects ((notifier "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier notifier))

;; UNVERIFIED: store 16-byte SD card encryption seed
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 620 "SetSdCardEncryptionSeed"
  :args ((seed "nn::fs::EncryptionSeed"))
  (dotimes (i 16) (setf (aref *fsp-sd-seed* i) (wr8 (+ seed i))))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 630 "SetSdCardAccessibility"
  :args ((accessible b8))
  (setq *fsp-sd-accessible* (if (/= accessible 0) 1 0))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 631 "IsSdCardAccessible"
  :outs ((accessible b8))
  (setq accessible *fsp-sd-accessible*) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 632 "TestExternalKey"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 800 "GetAndClearErrorInfo"
  :outs ((info "nn::fs::FileSystemProxyErrorInfo"))
  ;; UNVERIFIED: offline HLE zeroes FileSystemProxyErrorInfo (0x80 bytes), both inline (<21.0.0)
  ;; and into the type-0x1A C pointer buffer when supplied ([21.0.0+])
  (sysh-zero-out info #x80)
  (when (/= (rq-buf buf-c 0) 0)
    (let ((sz (rq-buf-size buf-c 0)))
      (declare (type (unsigned-byte 64) sz))
      (sysmisc-zero-buf (rq-buf buf-c 0) (if (< sz #x80) sz #x80))))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1003 "DisableAutoSaveDataCreation"
  (setq *fsp-auto-save-disabled* 1)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1004 "SetGlobalAccessLogMode"
  :args ((mode u32))
  (setq *fsp-access-log-mode* mode)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1005 "GetGlobalAccessLogMode"
  :outs ((mode u32))
  (setq mode *fsp-access-log-mode*)
  rc-ok)

;; UNVERIFIED: accept SD access log buffer and accumulate byte count
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1006 "OutputAccessLogToSdCard"
  :buffers ((log #x5))
  (setq *fsp-access-log-bytes* (+ *fsp-access-log-bytes* (wrap 32 log-size)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1007 "RegisterUpdatePartition"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1008 "OpenRegisteredUpdatePartition"
  :out-objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1009 "GetAndClearMemoryReportInfo"
  :outs ((info "nn::fs::MemoryReportInfo"))
  ;; UNVERIFIED: offline HLE zeroes MemoryReportInfo (0x80 bytes)
  (sysh-zero-out info #x80)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1011 "GetProgramIndexForAccessLog"
  :outs ((program-index u32) (program-count u32))
  (setq program-index 0 program-count 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1012 "GetFsStackUsage"
  :args ((type u32))
  :outs ((usage u32))
  ;; UNVERIFIED: zero stack usage reported in offline HLE
  (setq usage 0)
  rc-ok)

;; UNVERIFIED: clear save-data root path flag
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1013 "UnsetSaveDataRootPath"
  (setq *fsp-save-root-set* 0)
  rc-ok)

;; UNVERIFIED: ported from ScarletNX fs.c
(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1200 "OpenMultiCommitManager"
  :out-objects ((manager "nn::fssrv::sf::IMultiCommitManager"))
  (fsp-give-plain manager "nn::fssrv::sf::IMultiCommitManager"))

(defmacro fsp-without-machine (type &body body)
  "Run BODY with the machine scheduler lock released (matching sfdnsres/nvdrv host-thread pattern)."
  (let ((me (gensym "ME")) (who (gensym "WHO")) (saved (gensym "CUR"))
        (kp (gensym "KP")) (kt (gensym "KT")) (ks (gensym "KS")) (res (gensym "RES")))
    `(if (and (sched-host-mode-p) (= (host-sched-held) 1))
         (let* ((,me (host-sched-self))
                (,who (if (< ,me thread-max) ,me thread-max))
                (,saved *thr-current*)
                (,kp *k-parked*) (,kt *k-todo*) (,ks *k-svc-switched*)
                (,res 0))
           (declare (type (unsigned-byte 32) ,me ,who ,saved)
                    (type (unsigned-byte 8) ,kp ,kt ,ks)
                    (type ,type ,res))
           (when (< ,me thread-max)
             (hook-suspend-save ,me)
             (ipc-suspend-save ,me))
           (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0)
           (sched-host-unlock-step)
           (setq ,res (without-lock (machine) ,@body))
           (sched-host-relock-step ,saved)
           (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* ,me))
                 do (sched-park-world-wait ,who +sched-lc-step+))
           (setq *thr-current* ,saved
                 *k-parked* ,kp *k-todo* ,kt *k-svc-switched* ,ks)
           (when (< ,me thread-max)
             (ipc-suspend-restore ,me)
             (hook-suspend-restore ,me))
           ,res)
         (without-lock (machine) ,@body))))

;;; ---- IStorage: the RomFS, or a system data's (its object's data: 0, or sysdata.lisp's) -------

(defipc-command "nn::fssrv::sf::IStorage" 0 "Read"
  :args ((offset i64) (size i64))
  :buffers ((buffer #x46))
  (let ((r (fsp-check-transfer offset size buffer-size)) (which (aref *obj-data* self)))
    (declare (type u32 which))
    (cond ((/= r rc-ok) r)
          ((= size 0) rc-ok)
          ((/= which 0)
           (let ((total (sysdata-size which)))
             (if (or (> offset total) (> size (- total offset)))
                 rc-fs-out-of-range
                 (progn (sysdata-read which offset buffer size) rc-ok))))
          ((or (> offset *romfs-size*) (> size (- *romfs-size* offset))) rc-fs-out-of-range)
          ((/= (fsp-without-machine (signed-byte 32) (romfs-read offset buffer size)) 0) rc-fs-out-of-range)
          (t rc-ok))))

(defipc-command "nn::fssrv::sf::IStorage" 1 "Write"
  :args ((offset i64) (size i64))
  :buffers ((buffer #x45))
  (let ((r (fsp-check-transfer offset size buffer-size)))
    (if (/= r rc-ok) r rc-fs-unsupported-operation)))

(defipc-command "nn::fssrv::sf::IStorage" 2 "Flush"
  rc-ok)

(defipc-command "nn::fssrv::sf::IStorage" 3 "SetSize"
  :args ((size i64))
  (if (< size 0) rc-fs-invalid-size rc-fs-unsupported-operation))

(defipc-command "nn::fssrv::sf::IStorage" 4 "GetSize"
  :outs ((size i64))
  (setq size (if (= (aref *obj-data* self) 0) *romfs-size* (sysdata-size (aref *obj-data* self))))
  rc-ok)

(defipc-command "nn::fssrv::sf::IStorage" 5 "OperateRange"
  :args ((operation-id i32) (offset i64) (size i64))
  :outs ((info "nn::fs::QueryRangeInfo"))
  rc-ok)

;;; ---- IFileSystem, IFile, IDirectory: the folders --------------------------------------------

;; the path in the buffer PATH read into path slot SLOT, then BODY -> the
;; path's result, or BODY's
(defmacro with-fs-path ((slot path) &body body)
  (let ((r (gensym "R")))
    `(let ((,r (fs-path-read ,slot ,path ,(intern (concatenate 'string (symbol-name path) "-SIZE") (symbol-package path)))))
       (if (/= ,r rc-ok) ,r (progn ,@body)))))

(defipc-command "nn::fssrv::sf::IFileSystem" 0 "CreateFile"
  :args ((size i64) (option i32))
  :buffers ((path #x19 (bytes #x301)))
  (if (< size 0) rc-fs-invalid-size (with-fs-path (0 path) (fs-create (aref *obj-data* self) 0 size))))

(defipc-command "nn::fssrv::sf::IFileSystem" 1 "DeleteFile"
  :buffers ((path #x19 (bytes #x301)))
  (with-fs-path (0 path) (fs-remove (aref *obj-data* self) 0)))

(defipc-command "nn::fssrv::sf::IFileSystem" 2 "CreateDirectory"
  :buffers ((path #x19 (bytes #x301)))
  (with-fs-path (0 path) (fs-create (aref *obj-data* self) 1 0)))

(defipc-command "nn::fssrv::sf::IFileSystem" 3 "DeleteDirectory"
  :buffers ((path #x19 (bytes #x301)))
  (with-fs-path (0 path) (fs-remove (aref *obj-data* self) 1)))

(defipc-command "nn::fssrv::sf::IFileSystem" 4 "DeleteDirectoryRecursively"
  :buffers ((path #x19 (bytes #x301)))
  (with-fs-path (0 path) (fs-remove (aref *obj-data* self) 2)))

(defipc-command "nn::fssrv::sf::IFileSystem" 5 "RenameFile"
  :buffers ((old-path #x19 (bytes #x301)) (new-path #x19 (bytes #x301)))
  (with-fs-path (0 old-path) (with-fs-path (1 new-path) (fs-rename (aref *obj-data* self) 0))))

(defipc-command "nn::fssrv::sf::IFileSystem" 6 "RenameDirectory"
  :buffers ((old-path #x19 (bytes #x301)) (new-path #x19 (bytes #x301)))
  (with-fs-path (0 old-path) (with-fs-path (1 new-path) (fs-rename (aref *obj-data* self) 1))))

(defipc-command "nn::fssrv::sf::IFileSystem" 7 "GetEntryType"
  :buffers ((path #x19 (bytes #x301)))
  :outs ((type u32))
  (with-fs-path (0 path)
    (let ((r (fs-entry-type (aref *obj-data* self))))
      (setq type *fs-out*)
      r)))

(defipc-command "nn::fssrv::sf::IFileSystem" 8 "OpenFile"
  :args ((mode u32))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((file "nn::fssrv::sf::IFile"))
  (with-fs-path (0 path)
    (let ((r (fs-file-open (aref *obj-data* self) mode)))
      (if (/= r rc-ok) r (fsp-give file "nn::fssrv::sf::IFile" (wrap 32 *fs-out*) file-close)))))

(defipc-command "nn::fssrv::sf::IFileSystem" 9 "OpenDirectory"
  :args ((mode u32))
  :buffers ((path #x19 (bytes #x301)))
  :out-objects ((directory "nn::fssrv::sf::IDirectory"))
  (with-fs-path (0 path)
    (let ((r (fs-dir-open (aref *obj-data* self) mode)))
      (if (/= r rc-ok) r (fsp-give directory "nn::fssrv::sf::IDirectory" (wrap 32 *fs-out*) dir-close)))))

(defipc-command "nn::fssrv::sf::IFileSystem" 10 "Commit"
  (fss-commit (aref *obj-data* self)))

(defipc-command "nn::fssrv::sf::IFileSystem" 11 "GetFreeSpaceSize"
  :buffers ((path #x19 (bytes #x301)))
  :outs ((size i64))
  (with-fs-path (0 path) (setq size fs-free-space) rc-ok))

(defipc-command "nn::fssrv::sf::IFileSystem" 12 "GetTotalSpaceSize"
  :buffers ((path #x19 (bytes #x301)))
  :outs ((size i64))
  (with-fs-path (0 path) (setq size fs-total-space) rc-ok))

(defipc-command "nn::fssrv::sf::IFileSystem" 13 "CleanDirectoryRecursively"
  :buffers ((path #x19 (bytes #x301)))
  (with-fs-path (0 path) (fs-remove (aref *obj-data* self) 3)))

(defipc-command "nn::fssrv::sf::IFileSystem" 14 "GetFileTimeStampRaw"
  :buffers ((path #x19 (bytes #x301)))
  :outs ((timestamp "nn::fs::FileTimeStampRaw"))
  (with-fs-path (0 path)
    (let ((r (fs-time-stamp (aref *obj-data* self))))
      (when (= r rc-ok)
        (setq *fs-out* (time-guest-date *fs-out*))
        (out-put timestamp 8 *fs-out*)
        (out-put (+ timestamp 8) 8 *fs-out*)
        (out-put (+ timestamp 16) 8 *fs-out*)
        (out-put (+ timestamp 24) 1 1))
      r)))

(defipc-command "nn::fssrv::sf::IFileSystem" 15 "QueryEntry"
  :args ((query-id i32))
  :buffers ((out-buffer #x46) (in-buffer #x45) (path #x19 (bytes #x301)))
  (with-fs-path (0 path) (sysmisc-zero-buf out-buffer out-buffer-size) rc-ok))

;; UNVERIFIED: offline HLE zeroes FileSystemAttribute (has_value = 0 so callers apply default limits)
(defipc-command "nn::fssrv::sf::IFileSystem" 16 "GetFileSystemAttribute"
  :outs ((attribute "nn::fs::FileSystemAttribute"))
  (sysh-zero-out attribute #xC0)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFile" 0 "Read"
  :args ((option "nn::fs::ReadOption") (offset i64) (size i64))
  :buffers ((buffer #x46))
  :outs ((bytes-read i64))
  (let ((r (fsp-check-transfer offset size buffer-size)))
    (if (/= r rc-ok)
        r
        (multiple-value-bind (rc h is-host n) (file-read-begin (aref *obj-data* self) offset size)
          (declare (type u32 rc h) (type u8 is-host) (type u64 n))
          (cond ((/= rc rc-ok) (setq bytes-read 0) rc)
                ((= n 0) (setq bytes-read 0) rc-ok)
                (t (let ((got (fsp-without-machine (signed-byte 64)
                                (file-read-do h is-host offset buffer n))))
                     (declare (type (signed-byte 64) got))
                     (if (< got 0)
                         (progn (setq bytes-read 0) rc-fs-usable-space-not-enough)
                         (progn (setq bytes-read got) rc-ok)))))))))

(defipc-command "nn::fssrv::sf::IFile" 1 "Write"
  :args ((option "nn::fs::WriteOption") (offset i64) (size i64))
  :buffers ((buffer #x45))
  (let ((r (fsp-check-transfer offset size buffer-size)))
    (if (/= r rc-ok) r (file-write (aref *obj-data* self) offset buffer size))))

(defipc-command "nn::fssrv::sf::IFile" 2 "Flush"
  (file-flush (aref *obj-data* self)))

(defipc-command "nn::fssrv::sf::IFile" 3 "SetSize"
  :args ((size i64))
  (if (< size 0) rc-fs-invalid-size (file-set-size (aref *obj-data* self) size)))

(defipc-command "nn::fssrv::sf::IFile" 4 "GetSize"
  :outs ((size i64))
  (setq size (file-size (aref *obj-data* self))) rc-ok)

(defipc-command "nn::fssrv::sf::IFile" 5 "OperateRange"
  :args ((operation-id i32) (offset i64) (size i64))
  :outs ((info "nn::fs::QueryRangeInfo"))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDirectory" 0 "Read"
  :buffers ((entries #x6 (bytes #x310)))
  :outs ((count i64))
  (setq count (if (= entries 0) 0 (dir-read (aref *obj-data* self) entries (min #xFFFFFFFF (floor entries-size #x310)))))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDirectory" 1 "GetEntryCount"
  :outs ((count i64))
  (setq count (dir-count (aref *obj-data* self)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IEventNotifier" 0 "GetEventHandle"
  :out-handles ((event copy))
  (let ((h (event-new-handle (aref *obj-data* self))))
    (declare (type u32 h))
    (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))

(defipc-command "nn::fssrv::sf::IMultiCommitManager" 1 "Add"
  :objects ((filesystem "nn::fssrv::sf::IFileSystem"))
  (if (or (= filesystem 0)
          (/= (aref *obj-iface* (- filesystem 1)) (iface-of "nn::fssrv::sf::IFileSystem")))
      rc-fs-invalid-argument
      (let* ((slot (aref *obj-data* (- filesystem 1)))
             (bit (ash 1 slot))
             (added (aref *obj-data* self))
             (n 0))
        (declare (type u32 slot bit added n))
        (dotimes (i fss-max)
          (when (/= (logand added (ash 1 i)) 0) (setq n (+ n 1))))
        (cond ((/= (logand added bit) 0) rc-fs-multi-commit-has-overlapping-targets)
              ((>= n +fs-multi-commit-max+) rc-fs-multi-commit-file-system-limit)
              (t (setf (aref *obj-data* self) (logior added bit)) rc-ok)))))

(defipc-command "nn::fssrv::sf::IMultiCommitManager" 2 "Commit"
  (let ((added (aref *obj-data* self))
        (r rc-ok))
    (declare (type u32 added r))
    (dotimes (i fss-max)
      (when (and (= r rc-ok) (/= (logand added (ash 1 i)) 0))
        (if (= (aref *fss-used* i) 0)
            (setq r rc-fs-path-not-found)
            (setq r (fss-commit i)))))
    r))

;;; the commands with no body here

(defipc-command "nn::fssrv::sf::ISaveDataInfoReader" 0 "ReadSaveDataInfo"
  :buffers ((infos #x6 (bytes #x60)))
  :outs ((count i64))
  (setq count 0)
  rc-ok)

;; UNVERIFIED: stateful program registry and loader process tracking
(defipc-command "nn::fssrv::sf::IProgramRegistry" 0 "RegisterProgram"
  :args ((process-id u64) (program-id u64) (storage-id u8) (data-size i64) (desc-size i64))
  :buffers ((data #x5) (desc #x5))
  (if (or (< data-size 0) (< desc-size 0))
      rc-fs-invalid-argument
      (let ((slot +fsp-reg-cap+))
        (declare (type u32 slot))
        (dotimes (i +fsp-reg-cap+)
          (cond ((and (/= (aref *fsp-reg-used* i) 0) (= (aref *fsp-reg-pid* i) process-id))
                 (setq slot i) (return))
                ((and (= (aref *fsp-reg-used* i) 0) (= slot +fsp-reg-cap+))
                 (setq slot i))))
        (when (< slot +fsp-reg-cap+)
          (when (= (aref *fsp-reg-used* slot) 0) (setq *fsp-reg-count* (+ *fsp-reg-count* 1)))
          (setf (aref *fsp-reg-used* slot) 1
                (aref *fsp-reg-pid* slot) process-id
                (aref *fsp-reg-prog* slot) program-id
                (aref *fsp-reg-storage* slot) storage-id))
        rc-ok)))

(defipc-command "nn::fssrv::sf::IProgramRegistry" 1 "UnregisterProgram"
  :args ((process-id u64))
  (dotimes (i +fsp-reg-cap+)
    (when (and (/= (aref *fsp-reg-used* i) 0) (= (aref *fsp-reg-pid* i) process-id))
      (setf (aref *fsp-reg-used* i) 0 (aref *fsp-reg-pid* i) 0
            (aref *fsp-reg-prog* i) 0 (aref *fsp-reg-storage* i) 0)
      (when (> *fsp-reg-count* 0) (setq *fsp-reg-count* (- *fsp-reg-count* 1)))))
  rc-ok)

(defipc-command "nn::fssrv::sf::IProgramRegistry" 2 "SetCurrentProcess"
  :args ((pid pid))
  (setq *fsp-reg-current-pid* pid)
  rc-ok)

(defipc-command "nn::fssrv::sf::IProgramRegistry" 256 "SetEnabledProgramVerification"
  :args ((enabled b8))
  (setq *fsp-prog-verif-enabled* (if (/= enabled 0) 1 0))
  rc-ok)

;; UNVERIFIED: no packaged code FS is mounted separately from the loaded ExeFS; zero verification data and answer PartitionNotFound
(defipc-command "nn::fssrv::sf::IFileSystemProxyForLoader" 0 "OpenCodeFileSystem"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (dotimes (i buf0-size) (ww8 (+ buf0 i) 0))
  rc-fs-partition-not-found)

;; UNVERIFIED: offline HLE reports programs non-archived and records loader process id
(defipc-command "nn::fssrv::sf::IFileSystemProxyForLoader" 1 "IsArchivedProgram"
  :args ((process-id u64))
  :outs ((archived b8))
  (setq archived 0)
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxyForLoader" 2 "SetCurrentProcess"
  :args ((pid pid))
  (setq *fsp-loader-pid* pid)
  rc-ok)

;;; ---- promoted fsp family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *si-fs-access-log* *si-kv-8* *fsp-access-fail-ev*)
)

(defparameter *si-fs-access-log* 0)
(defparameter *si-kv-8* 0)
(defparameter *fsp-access-fail-ev* event-max)

(defun fsp-extra-reset ()
  "reset fsp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-fs-access-log* 0 *si-kv-8* 0 *fsp-access-fail-ev* event-max)
  nil)

(defipc-interface "nn::fssrv::sf::ISaveDataChunkExporter" :prefix "si-fssrv-isavedatac" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkImporter" :prefix "si-fssrv-isavedatac-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkIterator" :prefix "si-fssrv-isavedatac-3" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionExporter" :prefix "si-fssrv-isavedatad" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionImporter" :prefix "si-fssrv-isavedatad-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataExporter" :prefix "si-fssrv-isavedatae" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataImporter" :prefix "si-fssrv-isavedatai" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataMover" :prefix "si-fssrv-isavedatam" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManager" :prefix "si-fssrv-isavedatat" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForRepair" :prefix "si-fssrv-isavedatat-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" :prefix "si-fssrv-isavedatat-3" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" :prefix "si-fssrv-isavedatat-4" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::IWiper" :prefix "si-fssrv-iwiper" :fallback "stub_ok")

(defipc-command "nn::fssrv::sf::IDeviceOperator" 0 "IsSdCardInserted"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 1 "GetSdCardSpeedMode"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 2 "GetSdCardCid"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 3 "GetSdCardUserAreaSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 4 "GetSdCardProtectedAreaSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 5 "GetAndClearSdCardErrorInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 6 "GetSdCardHostControllerStatus"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 7 "SetSdCardActivationMode"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 8 "TryGetSdCardInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 100 "GetMmcCid"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 101 "GetMmcSpeedMode"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 110 "EraseMmc"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 111 "GetMmcPartitionSize"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 112 "GetMmcPatrolCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 113 "GetAndClearMmcErrorInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 114 "GetMmcExtendedCsd"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 115 "SuspendMmcPatrol"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 116 "ResumeMmcPatrol"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 117 "EraseMmcWithRange"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 118 "MarkBeforeEraseMmcPartitionUserData"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 119 "CheckAfterEraseMmcPartitionUserData"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 200 "IsGameCardInserted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 201 "EraseGameCard"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 202 "GetGameCardHandle"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 203 "GetGameCardUpdatePartitionInfo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 204 "FinalizeGameCardDriver"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 205 "GetGameCardAttribute"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 206 "GetGameCardDeviceCertificate"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 207 "GetGameCardAsicInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 208 "GetGameCardIdSet"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 209 "WriteToGameCardDirectly"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 210 "SetVerifyWriteEnalbleFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 211 "GetGameCardImageHash"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 212 "GetGameCardDeviceIdForProdCard"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 213 "EraseAndWriteParamDirectly"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 214 "ReadParamDirectly"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 215 "ForceEraseGameCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 216 "GetGameCardErrorInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 217 "GetGameCardErrorReportInfo"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 218 "GetGameCardDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 219 "ChallengeCardExistence"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 220 "GetGameCardCompatibilityType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 221 "GetGameCardAsicCertificate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 222 "GetGameCardCardHeader"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 223 "SetGameCardSessionCreationDelay"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 224 "GetGameCardApplicationIdList"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 225 "RegisterGameCardConfigurationData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 226 "GetGameCardDetailedErrorReportInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 300 "SetSpeedEmulationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-8* (wr32 in-raw)) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 301 "GetSpeedEmulationMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-8*) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 302 "SetApplicationStorageSpeed"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 303 "SetGameCardClockRateForSpeedEmulation"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 304 "ClearGameCardClockRateForSpeedEmulation"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 400 "SuspendSdmmcControl"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 401 "ResumeSdmmcControl"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 402 "GetSdmmcConnectionStatus"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 500 "SetDeviceSimulationEvent"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 501 "ClearDeviceSimulationEvent"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFile" 6 "OperateRangeWithBuffer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 10 "OpenFileSystemWithId_10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 13 "InvalidateBisCache"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 21 "DeleteSaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  (fss-delete-save-by-id (wr64 in-raw)))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 24 "RegisterSaveDataFileSystemAtomicDeletion"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 29 "IsInitializationMode"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 38 "DetachSdCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 39 "ShutdownStorage"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 40 "FixSaveDataCertificate"
  :args ((in-raw (bytes #xc8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 57 "ReadSaveDataFileSystemExtraDataBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 58 "ReadSaveDataFileSystemExtraData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 59 "WriteSaveDataFileSystemExtraData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 64 "OpenSaveDataInternalStorageFileSystem"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 65 "UpdateSaveDataMacForDebug"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 66 "WriteSaveDataFileSystemExtraDataWithMask"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 67 "FindSaveDataWithFilter"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 68 "OpenSaveDataInfoReaderWithFilter"
  :args ((in-raw (bytes #x50 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataInfoReader"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataInfoReader"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 69 "ReadSaveDataFileSystemExtraDataBySaveDataAttribute"
  :args ((in-raw (bytes #x48 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 70 "WriteSaveDataFileSystemExtraDataWithMaskBySaveDataAttribute"
  :args ((in-raw (bytes #x48 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 80 "OpenSaveDataMetaFile"
  :args ((in-raw (bytes #x48 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFile"))
  rc-fs-path-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 81 "OpenSaveDataTransferManager"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManager"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManager"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 82 "OpenSaveDataTransferManagerVersion2"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerWithDivision"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerWithDivision"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 84 "ListAccessibleSaveDataOwnerId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 85 "OpenSaveDataTransferManagerForSaveDataRepair"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 86 "OpenSaveDataMover"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataMover"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataMover"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 87 "OpenSaveDataTransferManagerForRepair"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 88 "OpenSaveDataTransferManagerForSaveDataRepairWithPolicy"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 101 "OpenBaseFileSystem"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 102 "FormatBaseFileSystem"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 130 "OpenCustomStorageFileSystem"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 207 "OpenDataFileSystemByDataId"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  rc-fs-partition-not-found)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 502 "OpenSdCardAwakenReadyEventNotifier"
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier out-obj0))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 503 "OpenGameCardAwakenReadyEventNotifier"
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier out-obj0))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 511 "NotifySystemDataUpdateEvent"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 520 "SimulateDeviceDetectionEvent"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 601 "QuerySaveDataTotalSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 602 "VerifySaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 603 "CorruptSaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 604 "CreatePaddingFile"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 605 "DeleteAllPaddingFiles"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 606 "GetRightsId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 607 "RegisterExternalKey"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 608 "UnregisterAllExternalKey"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 610 "GetRightsIdAndKeyGenerationByPath"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 611 "SetCurrentPosixTimeWithTimeDifference"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 612 "GetFreeSpaceSizeForSaveData"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x400000000) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 613 "VerifySaveDataFileSystemBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 614 "CorruptSaveDataFileSystemBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 615 "QuerySaveDataInternalStorageTotalSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 616 "GetSaveDataCommitId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 617 "UnregisterExternalKey"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 618 "GetProgramId"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 651 "RegisterCpDeviceUniqueKey"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 660 "GetProcessEnvironmentSource"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 700 "OpenAccessFailureDetectionEventNotifier"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (fsp-give-notifier out-obj0))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 701 "GetAccessFailureDetectionEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (svc-give-event *fsp-access-fail-ev* out-handle0))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 702 "IsAccessFailureDetected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 710 "ResolveAccessFailure"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 720 "AbandonAccessFailure"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 810 "RegisterProgramIndexMapInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 820 "GetContentStorageInfoIndex"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1001 "SetSaveDataSize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1002 "SetSaveDataRootPath"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1016 "FlushAccessLogOnSdCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1017 "OutputApplicationInfoAccessLog"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1018 "SetDebugOption"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1019 "UnsetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1020 "OpenMemoryStressor"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1101 "OverrideSaveDataTransferKeyForTest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1110 "CorruptSaveDataFileSystemByOffset"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1300 "OpenBisWiper"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::fssrv::sf::IWiper"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IWiper"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1400 "NotifyErrorContextServiceReady"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkExporter" 0 "Pull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkExporter" 16 "GetRestRawDataSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkImporter" 0 "Push"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 0 "Next"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 1 "IsEnd"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 16 "GetId"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 0 "SetDivisionCount"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 1 "ReadSaveDataExtraData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 16 "OpenSaveDataDiffChunkIterator"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 48 "OpenSaveDataChunkExporter"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 66 "CancelExport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 67 "SuspendExport"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 71 "GetInitialDataMac"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 72 "FinalizeExport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 73 "GetInitialDataMacKeyGeneration"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 74 "GetKeySeed_74"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 75 "GetLocalKeySeedPackage"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 80 "GetImportInitialDataAad"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 81 "SetExportInitialDataAad"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 96 "GetReportInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 0 "ReadSaveDataExtraData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 16 "OpenSaveDataDiffChunkIterator"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 32 "InitializeImport"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 33 "FinalizeImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 34 "CancelImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 35 "GetImportContext"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 36 "SuspendImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 37 "FinalizeImportWithoutSwap"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 48 "OpenSaveDataChunkImporter"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 64 "GetImportInitialDataAad"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 80 "GetReportInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 0 "GetSaveDataInfo"
  :buffers ((buf0 #x1a u8 96))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 1 "GetRestSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 16 "Pull"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 17 "PullInitialData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 0 "GetSaveDataInfo"
  :buffers ((buf0 #x1a u8 96))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 1 "GetRestSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 16 "Push"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 17 "Finalize"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 8 "Register"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 16 "Process"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 18 "Cancel"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 16 "SetToken"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 32 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 64 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataImporter"))
  (sysh-zero-out out-raw 8) (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForRepair" 80 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForRepair" 90 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 16 "SetKeyPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 80 "OpenSaveDataExporterAndGetEncryptedKey"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 81 "PrepareOpenSaveDataImporter"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 90 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 91 "OpenSaveDataImporter2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 100 "OpenSaveDataExporterWithKey"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 110 "OpenSaveDataImporterWithKey"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 8 "SetMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 9 "SetAttribute"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 16 "SetKeySeedPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 17 "SetLocalKeySeedPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 32 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 33 "OpenSaveDataExporterForDiffExport"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 34 "OpenSaveDataExporterByContext"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 63 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 512) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 68 "OpenSaveDataImporterByContext"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 69 "CancelSuspendingImport"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 70 "CancelSuspendingImportByAttribute"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 80 "SwapSecondary"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IWiper" 0 "Startup"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IWiper" 16 "Process_2"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(lock-allow machine :file os.horizon.fs::fs-mkdirs :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-kind :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-create :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-remove-tree :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-drop-tree :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-dir-bytes :issue 5210)
(lock-allow machine :file os.horizon.fs::fss-open-save-impl :issue 5210)
(lock-allow machine :file os.horizon.fs::fss-commit :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-remove :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-rename :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-time-stamp :issue 5210)
(lock-allow machine :file os.horizon.fs::fs-file-open :issue 5210)
(lock-allow machine :file os.horizon.fs::file-size :issue 5210)
(lock-allow machine :file os.horizon.fs::file-write :issue 5210)
(lock-allow machine :file os.horizon.fs::file-set-size :issue 5210)
(lock-allow machine :file os.horizon.fs::file-close :issue 5210)
(lock-allow machine :file os.horizon.fs::dir-next-entry :issue 5210)
(lock-allow machine :file os.horizon.fs::dir-read :issue 5210)
(lock-allow machine :file sysdata-read :issue 5210)
(lock-allow machine :file fsp-open-data-storage-by-program-id :issue 5210)
(lock-allow machine :file sysdata-open :issue 5210)
