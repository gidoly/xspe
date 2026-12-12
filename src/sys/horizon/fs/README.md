<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/horizon/fs: the storage of Horizon's file system service

Package `SYS.HORIZON.FS`. What fsp-srv (src/sys/horizon/service/fsp.lisp)
serves, and later the SDK's `nn::fs` functions that the kit answers with
no IPC. The behaviour is ScarletNX's `src/nx/hle/filesystem/fs.c` and
`src/common/filesystem/tree.c` at the commit before its fsp-srv went
(3e55ae45, [SCARLETNX]); its RomFS builder is Eden's
`fsmitm_romfsbuild.cpp` ([EDEN]).

| File | What |
|---|---|
| `package.lisp` | `SYS.HORIZON.FS` |
| `host.lisp` | the platform's file system (the `host-fs-` interfaces, as the PS3's lv2 declares them, and `host-fs-name-max`), with a reference in memory for the tests |
| `path.lisp` | fs's results; a guest's path read from its buffer and normalized (separators, `.`, `..`, the refusals) into one of two slots |
| `romfs.lisp` | the game's RomFS: a dump's, decrypted from its NCA as it is read (src/sys/horizon/loader/dump.lisp), an NRO's, among its assets, read in place from the NRO's file (`romfs-init-nro`), its folder's `romfs.bin` read in place, or an image made from its `romfs/` folder (the header and tables in the staging area, sized when the folder is read; each file's data read from its host file) |
| `sysdata.lisp` | the system data a program opens by its id (fsp-srv's OpenDataStorageByDataId): the MiiModel (0100000000000802, `src/lib/mii`'s six files) in a RomFS image made at its first open, any other id an archive with no file |
| `files.lisp` | the file systems of folders: the saves (`/nx/save/<title>/<kind>`, with explicit `SaveDataAttribute` `program_id` / `system_save_data_id` support) and the SD card (`/nx/sdmc`) below the platform's file system root, their open files, clipped directory entry reads, and I/O errors |

The RomFS's tables are sized when its folder is read: a first walk counts
the folders, the files and the bytes of their names, then one region of
the staging area holds them (48 bytes for each folder or file, the names,
the header and tables). The other tables are fixed: 16 file systems, 32
files and 16 directories open; a full table refuses the next open with
OutOfHandles, said once.

The save folders' names fit the host: `host-fs-name-max` tells the
longest name. On a host with 8.3 names (MS-DOS), each 16-digit id is two
folders of 8 digits, and a user's save is `user/` and four folders of 8
digits: `/nx/save/01000000/000ab000/user/01234567/89abcdef/...`. The map is
the same on each run, and no two ids share a path.

Not ported yet: the journal of a save (Commit has nothing to do), the
save's size and extra data, the
mods' RomFS laid over the game's (an update's is, in a dump:
src/sys/horizon/loader/dump.lisp). Read-only saves (`OpenReadOnlySaveDataFileSystem`) refuse writes with `WriteUnpermitted`.

The launch (`fs-launch`, files.lisp): the step that boots the kernel in the
kit binary (src/sys/horizon/kernel/boot.lisp, from src/sys/nx/main.lisp)
empties the program's temporary storage, as the console does at each
launch, then mounts the RomFS: a dump's (`romfs-init-dump`, read from its
NCA), else the game folder's (`romfs-init`): the parent of the ExeFS folder,
as the extraction leaves it. An NRO has no game folder: its RomFS is the one
among its assets, after its image (`romfs-init-nro`, its place kept by
src/sys/horizon/loader/nro.lisp), read in place from the NRO's file; an NRO
with none has no RomFS (said once). The game folder is the maintainer's
choice (PR #119, answer 6).

Not done: the names that a game gives its own files in a save are kept
as they are, also on an 8.3 host. The maintainer chose this for now (PR
#119, answer 8). A map of them, with a map file in each save, is open
work: issue #156.

Tests: `horizon_fs` and `horizon_fs_run` (tests/sys/horizon,
src/sys/horizon/service/README.md); `horizon_fs_big`, a RomFS of 4201
files, checked by a reader in the test; `kit_nx_game`, the binary on a game
folder (its RomFS mounted, its temporary storage emptied); `horizon_kern_fs_ldr_batch` covers explicit `SaveDataAttribute` id resolution.
