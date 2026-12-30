#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-machines.py - light multi-machine ctil syntax, macro, and type/lowering check.

Reuses a single existing ctil binary (no per-machine CMake build trees and no C
compilation) to resolve each machine's exact Lisp file list from
src/files.cmake via `cmake -P`, then runs `ctil --check` to parse, macroexpand,
evaluate top-level forms, and lower/type-check every reachable function, struct,
and global declaration without emitting C.

Catches reader/syntax errors, missing packages, bad macroexpansions, invalid
runtime types (e.g. `(type i64 ...)`), and lowering/type-inference failures
across machines and GPU configurations (both Vulkan `vk` and no-Vulkan `sw`)
from any build tree. A GPU `sw+lv2` is the software rasterizer in a kit for
another platform (XSPE_PLATFORM=lv2, the PS3's GameOS: a PowerPC host, a window
of guest memory), and sw+lv2+lisp the same with its host functions in Lisp over
LV2's calls (XSPE_LV2_LISP_HOST=ON). vk+none is a kit with Vulkan's presenter and no Vulkan
(XSPE_WITH_VULKAN=OFF): the layer src/hostisa/gpu/none.lisp answers the
presenter's host functions, and the case also writes the C and refuses a call of
a host function that the unix resolute's headers do not declare.

A GPU with +rec (sw+rec, sw+rec-a64, sw+lv2+rec) is the machine with its recompiler
onto the CPU host, x86-64 where none is named: src/rec and the pair's glue, which the other
cases leave out. The pair's plans take a search of minutes, so sample-plans.lisp searches
a few instructions and proves none: enough for each macro of the recompiler to
expand. Such a case also walks the functions as --names does, since no
entry reaches much of a recompiler, and it says how many of the sampled instructions
had a plan. It does not say that a kit's own plans fit: a kit's build does. +default
is +rec where the machine's build has a recompiler in that mode, and the interpreter
where it has none (the N64's lle).

The default cases are the list below, of the cards, platforms and recompilers that are worth a
case of their own, and every machine in every mode: its modes are those that its machine.cmake
sets (XSPE_MACHINE_MODES) and its card is the one that a build on a Linux with Vulkan takes for
that mode, so neither is written here and a new machine or mode has its case at once. A mode that
the list has with that card and its recompiler or +default is not checked twice. --which has a part of
them (plain and rec: the list's, without and with a recompiler; modes: the machines' own), and
--part K/N one of N equal parts of what is left, the largest cases dealt out first.

A run of the default cases starts with check-reads.py: every Lisp file of the tree
through ctil's reader. --unloaded lists the files that no default case loads.

--names asks another question of the same file lists: which names do the loaded
functions call that nobody defines? It lowers nothing, so it also sees what no
entry reaches, and takes about as long as the load (tools/ci/undefined-names.lisp
walks the functions). A name
that is right all the same, or that waits for its repair, has a line with its
reason in tools/ci/undefined-names-ok.txt. The list may only shrink: a run of every
default case fails on a line that no case needed. What --names does not see:
- a call in a function that a macro makes under a name no file writes, unless
  a function it does walk calls that one;
- a name that is defined with other arguments than the call gives;
- the rest of a function in which a macro refuses its form: that is a failure
  of its own, which names the function, and the walk goes on after it (at most
  NAMES_REFUSED of them a machine);
- the calls in a file that the case leaves out (the names it defines count as
  defined);
- a part of a machine: a test's own file list is not whole, and most of what it
  misses is only in the files it does not load. Whole machines only.
"""

import argparse
import concurrent.futures
import os
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# (machine, gpu, exclude_basenames) combinations covering the hosts: both Vulkan (vk) and
# no-Vulkan (sw), other cards, platforms, and each recompiler pair. Every machine's every mode
# comes beside them from the machines themselves (every_mode).
# Machines whose heavy GPU shader SAT translators run at load time exclude only
# the SAT-searching translator file so the OS/HLE/CPU/service Lisp still lowers
# in seconds. The Switch 2 (ounce) has no sw case: its machine.cmake declares vk and
# dx12 alone.
DEFAULT_CASES = (
    ('ps3', 'vk', ()),
    ('ps3', 'sw', ()),
    ('ps3', 'i915', ()),
    ('ps3', 'amdgpu', ()),
    ('ps3', 'adreno', ()),
    ('ps4', 'vk', ()),
    ('ps5', 'vk', ()),
    ('nx', 'vk', ('gpuvk-sm53.lisp', 'gpuvk-prog.lisp')),
    ('nx', 'dx12', ('gpudx12-sm53.lisp',)),
    ('nx', 'sw', ()),
    ('nx', 'i915', ()),
    ('ounce', 'vk', ('gpuvk-sm86.lisp', 'gpuvk-prog.lisp')),
    ('ounce', 'dx12', ('gpudx12-sm53.lisp',)),
    ('dreamcast', 'dx12', ()),
    ('ps2', 'vk', ()),
    ('ps2', 'sw', ()),
    ('n64', 'vk', ()),
    ('n64', 'sw', ()),
    ('nds', 'vk', ()),
    ('md', 'sw', ()),
    ('ps1', 'vk', ()),
    ('ps1', 'sw', ()),
    ('psp', 'vk', ()),
    ('ctr', 'vk', ()),
    ('gc', 'vk', ()),
    ('wii', 'vk', ()),
    ('android/arm64', 'sw', ()),
    ('adsp', 'vk', ()),
    ('s390', 'sw', ()),
    ('coco', 'vk', ()),
    ('gba', 'sw+lv2', ()),
    ('gba', 'sw+lv2+lisp', ()),
    ('n64', 'sw+lv2', ()),
    ('ps2', 'vk+none', ()),
    # with the recompiler, a case a pair: a32, mips (and VU1), ppc and spu, a64, m68k and z80 on x86-64, the machines
    # whose run loop is a file of src/rec, then the A64 and the PowerPC host
    ('gba', 'sw+rec', ()),
    ('ps1', 'sw+rec', ()),
    ('ps2', 'sw+rec', ()),
    ('n64', 'sw+rec', ()),
    ('psp', 'sw+rec', ()),
    ('ps3', 'sw+rec', ()),
    ('gc', 'vk+rec', ()),
    ('nx', 'sw+rec', ()),
    ('md', 'sw+rec', ()),
    ('sms', 'sw+rec', ()),
    ('ps3', 'sw+rec-a64', ()),
    ('gc', 'sw+rec-a64', ()),
    ('nx', 'sw+rec-a64', ()),
    ('gba', 'sw+lv2+rec', ()),
)
REC_TIMES = 2  # a case with its recompiler may take so many times --timeout


def may_recompile(gpu: str) -> bool:
    """whether a case may load a recompiler: +rec asks for it, +default takes what the machine's build has"""
    return '+rec' in gpu or '+default' in gpu


def left_out_of(machine: str, card: str):
    """the files that a case of MACHINE with this CARD leaves out, whatever its other options are"""
    return next((ex for m, g, ex in DEFAULT_CASES if ex and m == machine and g.split('+')[0] == card), ())


# the last files of a kit whose presenter's API has no driver (cmake/kit.cmake, xspe_gpu_none)
NO_DRIVER = ('src/hostisa/body.lisp', 'src/hostisa/gpu/none.lisp')

# When a case leaves out gpuvk-prog.lisp (which depends on the SAT shader translator
# gpuvk-sm53.lisp or gpuvk-sm86.lisp), keep gpudraw.lisp loaded and stub only the two
# program-translation entry points gpudraw.lisp calls, returning non-constant values so
# ctil --check still lowers the full draw/clear/writeback/present paths.
MXVK_PROG_STUB = """(in-package :dev.gpu.nvgpu)
(defun mx-vk-program (p ch stage &optional (key 0) (surf-formats 0))
  (declare (type present:present p) (type (unsigned-byte 32) ch surf-formats)
           (type (unsigned-byte 8) stage) (type (unsigned-byte 64) key)
           (ignore p))
  (logxor ch (ash stage 32) key surf-formats))
(defun mx-vk-comp-dispatch (p ch)
  (declare (type present:present p) (type (unsigned-byte 32) ch)
           (ignore p))
  (logand ch 1))
"""

# When a case leaves out gpudx12-sm53.lisp (which runs the SM53/SM86 DXIL SAT shader
# translator at load time), keep gpupresent.lisp loaded and stub only the two
# program-translation entry points gpupresent.lisp calls, returning non-constant values
# so ctil --check still lowers the full draw/clear/writeback/present paths.
MXDX12_PROG_STUB = """(in-package :mxdx12)
(defun mx-dx12-program (stage base-key tex-types flip-y origin-bottom depth-neg-one &optional (surf-formats 0) (attr-def 4))
  (declare (type (unsigned-byte 8) stage flip-y origin-bottom depth-neg-one)
           (type (unsigned-byte 32) base-key surf-formats attr-def)
           (type (unsigned-byte 64) tex-types))
  (logxor (the (unsigned-byte 64) stage) base-key tex-types flip-y origin-bottom depth-neg-one surf-formats attr-def))
(defun mx-dx12-comp-translate (code tx ty tz lds-dwords &optional (surf-formats 0))
  (declare (type (unsigned-byte 64) code)
           (type (unsigned-byte 32) tx ty tz lds-dwords surf-formats))
  (the (unsigned-byte 32) (logand (logxor code tx ty tz lds-dwords surf-formats) #xFFFFFFFF)))
"""

RESOLVE_CMAKE = r"""cmake_minimum_required(VERSION 3.28)
set(CMAKE_SOURCE_DIR "${SRC}")
set(CMAKE_BINARY_DIR "${BIN}")
set(PROJECT_SOURCE_DIR "${SRC}")
set(PROJECT_BINARY_DIR "${BIN}")
set(CMAKE_CURRENT_SOURCE_DIR "${SRC}")
set(CMAKE_CURRENT_BINARY_DIR "${BIN}")
set(CMAKE_SYSTEM_PROCESSOR "x86_64")
set(CMAKE_SYSTEM_NAME "Linux")
set(CMAKE_DISABLE_FIND_PACKAGE_PkgConfig TRUE)
set(XSPE_GEN_DIR "${BIN}/gen")
file(MAKE_DIRECTORY "${XSPE_GEN_DIR}")
set(XSPE_MACHINE "${MACHINE}")
# the card that a build of the machine in MODE ("": its first) takes on a Linux with Vulkan when none is named (cmake/gpuslots.cmake)
function(_cm_card out mode)
    include("${SRC}/cmake/gpudefault.cmake")
    foreach(var XSPE_MACHINE_AUTO_GPUS XSPE_MACHINE_GPUS)
        xspe_machine_list(gpus ${var} "${SRC}/src/sys/${MACHINE}/machine.cmake" "${mode}")
        if(gpus)
            break()
        endif()
    endforeach()
    if(NOT gpus)
        set(gpus vk)
    endif()
    xspe_default_gpu(card why unix Linux dynamic "" "" ON OFF OFF "${gpus}" "" "${SRC}")
    set(${out} ${card} PARENT_SCOPE)
endfunction()

# GPU[+OPTION...], where GPU auto is that card: none, a platform, lisp (the LV2 host's functions in Lisp), a mode (hle, mle or lle; without one the
# machine's default), or rec[-HOST], the recompiler onto HOST (x86)
set(host_layers)
set(XSPE_HOST "x86")
set(XSPE_MACHINE_INTERP ON)
string(REPLACE "+" ";" options "${GPU}")
list(POP_FRONT options GPU)
foreach(option ${options})
    if(option STREQUAL "none")
        set(host_layers ${NO_DRIVER})
    elseif(option STREQUAL "lisp")
        include("${SRC}/tools/lv2/lv2prog.cmake")
        xspe_lv2_lisp_host(host_layers "${SRC}")
    elseif(option MATCHES "^(hle|mle|lle)$")
        set(XSPE_MODE "${option}")
    elseif(option MATCHES "^rec(-(.+))?$")
        set(XSPE_MACHINE_INTERP OFF)
        if(CMAKE_MATCH_2)
            set(XSPE_HOST "${CMAKE_MATCH_2}")
        endif()
    elseif(option STREQUAL "default")
        unset(XSPE_MACHINE_INTERP) # recompiled or interpreted, as a build of the machine in this mode is
    else()
        set(XSPE_PLATFORM "${option}")
    endif()
endforeach()
if(GPU STREQUAL "auto")
    _cm_card(GPU "${XSPE_MODE}")
endif()
set(XSPE_GPU "${GPU}")
set(XSPE_WITH_EXPLORE OFF)
set(XSPE_GPU_MODEL "generic")
set(XSPE_CPU_MODEL "generic")
set(XSPE_WINDOW_MODEL "generic")
set(XSPE_COST_CPU "generic")
set(XSPE_HOST_COST_GPU "generic")
set(XSPE_COST_GPU "generic")
set(XSPE_WINDOW_HOST "none")
set(XSPE_INPUT_HOST "none")
set(XSPE_AUDIO_HOST "none")
set(XSPE_MEDIA_HOST "none")
set(XSPE_NET_HOST "none")
set(XSPE_FILE_HOST "pread")
set(XSPE_WAIT_HOST "poll")
set(XSPE_SYNC_HOST "futex")
if(XSPE_PLATFORM STREQUAL "lv2")
    set(XSPE_HOST "ppc")
    set(XSPE_WINDOW_HOST "lv2_rsx")
    set(XSPE_FILE_HOST "lv2_fs")
    set(XSPE_WAIT_HOST "native")
elseif(DEFINED XSPE_PLATFORM)
    message(FATAL_ERROR "check-machines: no hosts are named here for XSPE_PLATFORM=${XSPE_PLATFORM}")
endif()

function(_cm_write_if_changed path content)
    if(EXISTS "${path}")
        file(READ "${path}" cur)
        if("${cur}" STREQUAL "${content}")
            return()
        endif()
    endif()
    file(WRITE "${path}" "${content}")
endfunction()

set(XSPE_HOST_CPU_LISP "${XSPE_GEN_DIR}/hostcpu.lisp")
_cm_write_if_changed("${XSPE_HOST_CPU_LISP}"
    "(in-package :isa.x86)\n(defmodel host :family x86 :isa x86 :role :host :march \"generic\" :source \"check\" :features (:sse :sse2))\n")
set(XSPE_TEXDEC_SPV_LISP "${XSPE_GEN_DIR}/texdecspv.lisp")
_cm_write_if_changed("${XSPE_TEXDEC_SPV_LISP}"
    "(in-package :present)\n(declaim (type (simple-array u32 (1)) *texdec-spv-data*) (type (simple-array u32 (40)) *texdec-spv-off* *texdec-spv-len*))\n(defparameter *texdec-spv-data* (make-array 1 :element-type 'u32 :initial-element 0))\n(defparameter *texdec-spv-off* (make-array 40 :element-type 'u32 :initial-element 0))\n(defparameter *texdec-spv-len* (make-array 40 :element-type 'u32 :initial-element 0))\n")
set(XSPE_GRVSPV_PLANS "${XSPE_GEN_DIR}/grvspvpl.lisp")
_cm_write_if_changed("${XSPE_GRVSPV_PLANS}"
    "(in-package :isel)\n(define-grvspv-plans :spv () ())\n")

if(MACHINE STREQUAL "ps3")
    set(XSPE_PS3_FONT_LISP "${XSPE_GEN_DIR}/ps3font.lisp")
    _cm_write_if_changed("${XSPE_PS3_FONT_LISP}"
        "(in-package :sys.ps3.lv2)\n(defun flash-font-path (which ea)\n  (declare (type (unsigned-byte 32) which ea) (ignorable which ea))\n  0)\n")
elseif(MACHINE STREQUAL "ps1")
    set(XSPE_PS1_FONT_LISP "${XSPE_GEN_DIR}/ps1font.lisp")
    _cm_write_if_changed("${XSPE_PS1_FONT_LISP}"
        "(in-package :sys.ps1.bios)\n(declaim (type u32 *kanji-font1-bytes* *kanji-font2-bytes*) (type (simple-array u32 (1)) *kanji-font1* *kanji-font2*))\n(defparameter *kanji-font1-bytes* 0)\n(defparameter *kanji-font2-bytes* 0)\n(defparameter *kanji-font1* (make-array 1 :element-type 'u32 :initial-element 0))\n(defparameter *kanji-font2* (make-array 1 :element-type 'u32 :initial-element 0))\n")
elseif(MACHINE STREQUAL "ctr")
    set(XSPE_CTR_FONT_LISP "${XSPE_GEN_DIR}/ctrfont.lisp")
    _cm_write_if_changed("${XSPE_CTR_FONT_LISP}"
        "(in-package :sys.ctr.hle)\n(defun shared-font-path (ea)\n  (declare (type u32 ea) (ignorable ea))\n  0)\n")
endif()

include("${SRC}/src/files.cmake")
if(MODES) # not a case: how many files the machine has, then each mode with its card (every_mode)
    list(LENGTH XSPE_LISP out)
    foreach(mode ${XSPE_MACHINE_MODES})
        _cm_card(card ${mode})
        string(APPEND out " ${mode}:${card}")
    endforeach()
    _cm_write_if_changed("${OUT}" "${out}\n")
    return()
endif()
# the platform's and the GPU's layers after those that the case names (cmake/kit.cmake)
list(PREPEND host_layers "${SRC}/src/hostisa/body.lisp")
if(DEFINED XSPE_PLATFORM AND XSPE_PLATFORM STREQUAL "lv2")
    list(APPEND host_layers "${SRC}/src/hostisa/platform/lv2body.lisp")
else()
    list(APPEND host_layers "${SRC}/src/hostisa/platform/unixbody.lisp")
endif()
if(GPU STREQUAL "vk" AND NOT host_layers MATCHES "/gpu/none.lisp")
    list(APPEND host_layers "${SRC}/src/hostisa/gpu/vkbody.lisp")
elseif(GPU STREQUAL "dx12")
    list(APPEND host_layers "${SRC}/src/hostisa/gpu/dx12body.lisp")
endif()
# the pictures that the GPU makes from the machine's own rules, right before the machine's entry (cmake/kit.cmake): the
# nodes' function that a kit's build writes to a file is made in place here, so the search's files come along
set(pixels)
if(XSPE_PIXEL_RULES)
    set(stub "(in-package :isel)\n")
    foreach(p ${XSPE_PIXEL_RULES})
        string(REPLACE ":" ";" p "${p}")
        list(GET p 0 isa)
        list(GET p 1 rules)
        string(APPEND stub "(macrolet ((nodes () (written-pixel-nodes 'core::${isa}-${rules}-nodes 'isa.${isa}::${rules}))) (nodes))\n")
    endforeach()
    _cm_write_if_changed("${XSPE_GEN_DIR}/pixelnodes.lisp" "${stub}")
    set(pixels ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_FILES} "${XSPE_GEN_DIR}/pixelnodes.lisp")
else()
    set(pixels ${XSPE_PIXEL_FILES})
endif()
# the machine's loops over lines of pixels, before its entry too: the file with the form itself, made in place, where a kit's
# build writes out what it defines (cmake/pixelloops.lisp)
foreach(p ${XSPE_MACHINE_LOOPS})
    string(REPLACE ":" ";" p "${p}")
    list(GET p 2 file)
    list(APPEND pixels ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS} "${SRC}/${file}")
endforeach()
set(all ${XSPE_LISP} ${host_layers} ${pixels} ${XSPE_MAIN})
list(REMOVE_DUPLICATES all)

# The recompiler's plans come from a search of minutes: a few of each pair's in their place (sample-plans.lisp), right
# before recplans.lisp asks for them (only the pairs the machine's recompiler actually takes, matching recplans.lisp)
if(NOT XSPE_MACHINE_INTERP)
    set(rec_sample_pairs ${XSPE_MACHINE_REC_PAIRS})
    if(DEFINED XSPE_REC_MACHINE_REGMAP_${MACHINE}${XSPE_HOST})
        string(REGEX REPLACE " .*" "" _rm_g "${XSPE_REC_MACHINE_REGMAP_${MACHINE}${XSPE_HOST}}")
        xspe_pair_name(${_rm_g} _rm_p)
        xspe_pair_name(${XSPE_HOST} _rm_h)
        list(APPEND rec_sample_pairs "${_rm_p}${_rm_h}")
    endif()
    set(stub "(in-package :isel)\n")
    foreach(pair ${xspe_isel_host_pairs})
        if(pair IN_LIST rec_sample_pairs)
            string(TOUPPER "${pair}" _P)
            xspe_lisp_declared(_decl define-auto-pair "${pair}" ${XSPE_ISEL_${_P}})
            if(_decl MATCHES ":var ([^ )]+)")
                set(var ${CMAKE_MATCH_1})
                set(several nil)
                if(_decl MATCHES ":guests ")
                    set(several t)
                endif()
                string(APPEND stub "(sample-auto-pair \"${pair}\" '${var} ${several} 24)\n")
            endif()
        endif()
    endforeach()
    _cm_write_if_changed("${XSPE_GEN_DIR}/samplepairs.lisp" "${stub}")
    list(FIND all "${SRC}/src/isel/recplans.lisp" at)
    if(at LESS 0)
        message(FATAL_ERROR "check-machines: ${MACHINE} with its recompiler loads no src/isel/recplans.lisp (pairs: ${XSPE_MACHINE_REC_PAIRS})")
    endif()
    list(INSERT all ${at} "${SRC}/tools/ci/sample-plans.lisp" "${XSPE_GEN_DIR}/samplepairs.lisp")
endif()

# Supply empty grv plan-switch stubs when a kit loads a grv backend without build-time SAT plans
foreach(_grv_spec
        "grvx64;define-grvx64-plans;:x64"
        "grvspv;define-grvspv-plans;:spv"
        "grvrsx;define-grvrsx-vp-plans;:rsx-vp;define-grvrsx-fp-plans;:rsx-fp"
        "grvrdna;define-grvrdna-plans;:rdna"
        "grvadreno;define-grvadreno-plans;:adreno"
        "grvi915;define-grv-host-plans;:i915"
        "grvdxil;define-grvdxil-plans;:dxil"
        "grvdxbc;define-grvdxbc-plans;:dxbc"
        "grvcuda;define-grvcuda-plans;:cuda")
    list(POP_FRONT _grv_spec _grv_name)
    list(FIND all "${SRC}/src/isel/${_grv_name}.lisp" _grv_at)
    set(_grv_stub "${XSPE_GEN_DIR}/${_grv_name}pl.lisp")
    list(FIND all "${_grv_stub}" _grv_has)
    if(_grv_at GREATER_EQUAL 0 AND _grv_has LESS 0)
        set(_forms "(in-package :isel)\n")
        while(_grv_spec)
            list(POP_FRONT _grv_spec _grv_macro _grv_host)
            string(APPEND _forms "(${_grv_macro} ${_grv_host} () ())\n")
        endwhile()
        _cm_write_if_changed("${_grv_stub}" "${_forms}")
        math(EXPR _grv_at "${_grv_at} + 1")
        list(INSERT all ${_grv_at} "${_grv_stub}")
    endif()
endforeach()

string(JOIN "\n" out ${all})
_cm_write_if_changed("${OUT}" "${out}\n")
"""


def resolve(root: Path, cmake: str, work_dir: Path, script: Path, machine: str, gpu: str, timeout: int, modes: bool = False):
    """the case's folder, its Lisp files in order, and '' or why they are not known; with MODES, in place of the files the
    line of the machine's file count, modes and cards"""
    mdir = work_dir / f'{machine.replace("/", "_")}_{gpu}'
    mdir.mkdir(parents=True, exist_ok=True)
    files_out = mdir / 'files.txt'
    r = subprocess.run(
        [
            cmake,
            f'-DSRC={root.as_posix()}',
            f'-DBIN={mdir.as_posix()}',
            f'-DMACHINE={machine}',
            f'-DGPU={gpu}',
            f'-DOUT={files_out.as_posix()}',
            f'-DMODES={int(modes)}',
            f'-DNO_DRIVER={";".join((root / f).as_posix() for f in NO_DRIVER)}',
            '-P',
            str(script),
        ],
        cwd=str(mdir),
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    if r.returncode != 0:
        return mdir, [], f'cmake -P resolve failed:\n{(r.stderr or r.stdout or "").strip()}'
    return mdir, [line.strip() for line in files_out.read_text(encoding='utf-8').splitlines() if line.strip()], ''


def every_mode(root: Path, cmake: str, work_dir: Path, script: Path, timeout: int, jobs: int):
    """a case for each mode of each machine that DEFAULT_CASES has not as a build is (the mode's card, +rec or +default, and
    nothing else that changes it), the machine with the most files first; ValueError when a machine does not say its modes"""
    sys_dir = root / 'src/sys'
    machines = sorted(p.parent.relative_to(sys_dir).as_posix() for p in sys_dir.rglob('machine.cmake'))
    if not machines:
        raise ValueError(f'no machine.cmake under {sys_dir}')
    with concurrent.futures.ThreadPoolExecutor(max_workers=jobs) as pool:
        said = list(pool.map(lambda m: resolve(root, cmake, work_dir, script, m, 'auto', timeout, modes=True), machines))
    cases = []
    for m, (_, lines, why) in zip(machines, said):
        count, *modes = lines[0].split() if lines else ['0']
        if why or not modes:
            raise ValueError(f'{m}: {why or "src/sys/" + m + "/machine.cmake sets no XSPE_MACHINE_MODES"}')
        modes = [x.split(':') for x in modes]
        have = set()
        for machine, gpu, _ in DEFAULT_CASES:
            card, *options = gpu.split('+')
            if machine == m and may_recompile(gpu) and not set(options) - {'rec', 'default', 'hle', 'mle', 'lle'}:
                have.add((next((o for o in options if o in ('hle', 'mle', 'lle')), modes[0][0]), card))
        cases += [(int(count), m, f'{card}+{mode}+default', left_out_of(m, card)) for mode, card in modes if (mode, card) not in have]
    return tuple(c[1:] for c in sorted(cases, key=lambda c: (-c[0], *c[1:3])))


def unloaded(root: Path, cmake: str, work_dir: Path, script: Path, timeout: int, jobs: int) -> int:
    """print each folder of src and tools with the Lisp files that no default case loads"""
    loaded, by = set(), {}
    cases = DEFAULT_CASES + every_mode(root, cmake, work_dir, script, timeout, jobs)
    with concurrent.futures.ThreadPoolExecutor(max_workers=jobs) as pool:
        for (m, g, ex), (_, files, why) in zip(
            cases, pool.map(lambda c: resolve(root, cmake, work_dir, script, c[0], c[1], timeout), cases)
        ):
            if why:
                print(f'{m}:{g}: {why}', file=sys.stderr)
                return 1
            loaded.update(os.path.realpath(f) for f in files if os.path.basename(f) not in ex)
    count = 0
    for d in ('src', 'tools'):
        for f in sorted((root / d).rglob('*.lisp')):
            count += 1
            if os.path.realpath(f) not in loaded:
                by.setdefault(f.parent.relative_to(root), []).append(f.name)
    for folder, names in by.items():
        print(f'{folder} ({len(names)}): {" ".join(names)}')
    print(f'check-machines: {sum(map(len, by.values()))} of {count} Lisp files in no default case (check-reads.py reads them)')
    return 0


def write_if_changed(path: Path, text: str) -> None:
    if path.exists() and path.read_text(encoding='utf-8') == text:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding='utf-8')


NAMES_LISP = 'tools/ci/undefined-names.lisp'
NAMES_OK = 'tools/ci/undefined-names-ok.txt'
NAMES_REFUSED = 8  # functions a macro refuses to expand in, a machine: each costs another load
IN_PACKAGE = re.compile(r'\s*\(in-package\s+[:#"]*([^\s)"]+)', re.I)
DEFINITION = re.compile(r'\s{0,4}\(def[a-z0-9-]*\s+([^\s()"\';`,]+)', re.I)


def names_defined(files):
    """(package, name) of each definition in the text of FILES, in order"""
    seeds = {}
    for f in files:
        package = 'CL-USER'
        for line in Path(f).read_text(encoding='utf-8', errors='replace').splitlines():
            m = IN_PACKAGE.match(line)
            if m:
                package = m.group(1).upper()
                continue
            m = DEFINITION.match(line)
            if m:
                seeds[package, m.group(1).upper().replace('|', '').replace('\\', '')] = True
    return list(seeds)


def names_symbol(text: str):
    """(package, name) of a symbol as ctil prints it in the package CORE"""
    package, _, name = text.replace('::', ':').rpartition(':')
    return package or 'CORE', name


def names_ok(root: Path):
    """{(name, function): reason} of NAMES_OK: NAME FUNCTION REASON a line, the name - for a macro's refusal"""
    out = {}
    path = root / NAMES_OK
    if path.is_file():
        for k, line in enumerate(path.read_text(encoding='utf-8').splitlines(), 1):
            if line.strip() and not line.startswith('#'):
                words = line.split(None, 2)
                if len(words) < 3:
                    raise ValueError(f'{NAMES_OK}:{k}: "{line}" is not NAME FUNCTION REASON')
                out[words[0], words[1]] = words[2]
    return out


def names_walk(files, skipped):
    """the Lisp that walks the functions of FILES but SKIPPED (undefined-names.lisp loaded before it)"""
    skips = ''.join('(un-skip "%s" "%s")\n' % names_symbol(f) for f in skipped)
    seeds = ''.join(f'(un-seed "{p}" "{n}")\n' for p, n in names_defined(files))
    return f'(in-package :core)\n{skips}{seeds}(un-run)\n'


def names_said(text: str):
    """what a walk printed: the function it was in last, [(name, function)] that nobody defines, whether it ended"""
    walked, missed, ended = None, [], False
    for line in text.splitlines():
        if line.startswith('@ '):
            walked = line[2:]
        elif line.startswith('? '):
            missed.append(tuple(line[2:].split(' ', 1)))
        elif line.startswith('= '):
            ended = True
    return walked, missed, ended


def names_of(ctil: Path, root: Path, mdir: Path, files, left_out, timeout: int):
    """what the loaded functions of FILES call: [(name, function)] that neither they nor the files LEFT_OUT define, and
    [(function, why)] in which a macro refused its form. ValueError when the files do not load"""
    elsewhere, missed, refused = set(names_defined(left_out)), {}, []
    while True:
        last = mdir / 'names.lisp'
        write_if_changed(last, names_walk(files, [f for f, _ in refused]))
        rsp = mdir / 'names.rsp'
        write_if_changed(rsp, '\n'.join([*map(str, files), str(root / NAMES_LISP), str(last)]) + '\n')
        c = subprocess.run([str(ctil), '--workers', '2', '--eval', f'@{rsp}'], capture_output=True, text=True, timeout=timeout)
        walked, said, ended = names_said(c.stdout)
        missed.update((m, True) for m in said)
        if ended:
            return [m for m in missed if names_symbol(m[0]) not in elsewhere], refused
        why = (c.stderr or c.stdout).strip()
        if walked is None:
            raise ValueError(why)
        refused.append((walked, why.splitlines()[0] if why else f'ctil exited {c.returncode}'))
        if len(refused) > NAMES_REFUSED:
            raise ValueError(f'a macro refuses its form in more than {NAMES_REFUSED} functions, the last {walked}: {why}')


def hosts_undeclared(root: Path, kit_c: Path):
    """the host functions that the C of KIT_C calls and no header the unix resolute includes declares"""
    resolutes = root / 'tools/ctil/resolute'
    todo, seen, declared = [resolutes / 'unix/unix.h', resolutes / 'common/ctilrt.h'], set(), set()
    while todo:
        path = todo.pop()
        if path in seen:
            continue
        seen.add(path)
        text = path.read_text(encoding='utf-8', errors='replace')
        declared.update(re.findall(r'CTIL_N\((host_\w+)\)', text))
        for name in re.findall(r'^\s*#\s*include\s+"([^"]+)"', text, re.M):
            todo += [p for p in (path.parent / name, *sorted(resolutes.glob(f'*/{name}'))) if p.is_file()][:1]
    called = set()
    with kit_c.open(encoding='utf-8', errors='replace') as f:
        for line in f:
            called.update(re.findall(r'\bkit_(host_\w+)\(', line))
    return sorted(called - declared)


def run_case(
    *,
    root: Path,
    ctil: Path,
    cmake: str,
    work_dir: Path,
    resolve_script: Path,
    machine: str,
    gpu: str,
    exclude: tuple[str, ...],
    cache: str | None,
    cache_max: str | None,
    timeout: int,
    names=None,
):
    t0 = time.monotonic()
    mdir, files, why = resolve(root, cmake, work_dir, resolve_script, machine, gpu, timeout)
    t1 = time.monotonic()
    if why:
        return (machine, gpu, False, 0, t1 - t0, 0.0, why)
    left_out = [f for f in files if os.path.basename(f) in exclude]
    files = [f for f in files if f not in left_out]
    if any(os.path.basename(f) == 'gpuvk-prog.lisp' for f in left_out) and any(
        os.path.basename(f) == 'gpudraw.lisp' for f in files
    ):
        stub = mdir / 'gen' / 'mxvkprog.lisp'
        write_if_changed(stub, MXVK_PROG_STUB)
        idx = next(i for i, f in enumerate(files) if os.path.basename(f) == 'gpudraw.lisp')
        files.insert(idx + 1, stub.as_posix())
    if any(os.path.basename(f) == 'gpudx12-sm53.lisp' for f in left_out) and any(
        os.path.basename(f) == 'gpupresent.lisp' for f in files
    ):
        stub = mdir / 'gen' / 'mxdx12prog.lisp'
        write_if_changed(stub, MXDX12_PROG_STUB)
        idx = next(i for i, f in enumerate(files) if os.path.basename(f) == 'gpupresent.lisp')
        files.insert(idx + 1, stub.as_posix())

    if names is not None:
        ok, needed = names
        try:
            missed, refused = names_of(ctil, root, mdir, files, left_out, timeout)
        except subprocess.TimeoutExpired:
            return (machine, gpu, False, len(files), t1 - t0, float(timeout), f'ctil --eval timed out after {timeout}s')
        except ValueError as e:
            return (machine, gpu, False, len(files), t1 - t0, time.monotonic() - t1, str(e))
        needed.update(m for m in [*missed, *(('-', f) for f, _ in refused)] if m in ok)
        bad = [f'{n} is called in {f}, and nobody defines it' for n, f in missed if (n, f) not in ok]
        bad += [f'a macro refuses its form in {f}: {why}' for f, why in refused if ('-', f) not in ok]
        return (machine, gpu, not bad, len(files), t1 - t0, time.monotonic() - t1, '\n'.join(bad))

    rec = may_recompile(gpu)
    walk = []
    if rec:
        # the recompiler's functions that no entry reaches are not lowered: the walk of --names after the same load
        ok = names_ok(root)
        last = mdir / 'names.lisp'
        write_if_changed(last, names_walk(files, [f for n, f in ok if n == '-']))
        walk = [str(root / NAMES_LISP), str(last)]
    rsp = mdir / 'check.rsp'
    write_if_changed(rsp, '\n'.join([*files, *walk]) + '\n')

    kit_c = mdir / 'kit.c' if gpu.endswith('+none') else None
    cmd = [str(ctil), '--emit', str(kit_c), '-R', 'unix'] if kit_c else [str(ctil), '--check']
    if rec:
        # the sample's searches: with one worker each would make the pair's tiles again, within its own budget
        cmd.extend(['--workers', '2'])
    if cache and cache.upper() != 'OFF':
        cmd.extend(['--cache', cache])
        if cache_max:
            cmd.extend(['--cache-max', cache_max])
    cmd.append(f'@{rsp}')

    try:
        c = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired as e:
        # ctil says first when its engines are of another tree's Lisp: then they run as Lisp, many times slower
        said = (e.stderr or b'').decode('utf-8', 'replace').strip().splitlines()[:3]
        return (machine, gpu, False, len(files), t1 - t0, float(timeout), '\n'.join([f'ctil --check timed out after {timeout}s', *said]))
    t2 = time.monotonic()
    walked, missed, ended = names_said(c.stdout) if rec else (None, [], True)
    if c.returncode != 0:
        msg = (c.stderr or c.stdout or '').strip()
        if walked is not None and not ended:
            msg = f'a macro refuses its form in {walked}: {msg}'
        return (machine, gpu, False, len(files), t1 - t0, t2 - t1, msg)
    if rec:
        bad = [f'{n} is called in {f}, and nobody defines it' for n, f in missed if (n, f) not in ok]
        if not ended:
            bad.append('the walk of the functions did not end')
        if bad:
            return (machine, gpu, False, len(files), t1 - t0, t2 - t1, '\n'.join(bad))
        sample = ', '.join(' '.join(x.split()[1:]) for x in c.stdout.splitlines() if x.startswith('sample '))
        return (machine, gpu, True, len(files), t1 - t0, t2 - t1, f'plans sampled: {sample or "none"}')
    if kit_c:
        missing = hosts_undeclared(root, kit_c)
        kit_c.unlink()
        if missing:
            msg = 'host functions with neither a body in a layer nor a C function: ' + ' '.join(missing)
            return (machine, gpu, False, len(files), t1 - t0, t2 - t1, msg)
    said = 'left out: ' + ' '.join(os.path.basename(f) for f in left_out) if left_out else ''
    return (machine, gpu, True, len(files), t1 - t0, t2 - t1, said)


def parse_case_arg(spec: str):
    parts = spec.split(':')
    machine = parts[0]
    gpu = parts[1] if len(parts) > 1 and parts[1] else 'vk'
    return (machine, gpu, left_out_of(machine, gpu.split('+')[0]))


def parse_part(spec: str):
    m = re.fullmatch(r'(\d+)/(\d+)', spec)
    if not m or not 1 <= int(m[1]) <= int(m[2]):
        raise argparse.ArgumentTypeError(f'{spec} is not K/N with K from 1 to N')
    return int(m[1]), int(m[2])


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--ctil', required=True, type=Path, help='Path to existing ctil binary')
    ap.add_argument('--root', type=Path, default=ROOT, help='Repository source root')
    ap.add_argument('--cmake', default='cmake', help='Path to cmake executable')
    ap.add_argument('--cache', default=None, help='ctil run cache directory (or OFF)')
    ap.add_argument('--cache-max', default=None, help='ctil run cache limit in MiB')
    ap.add_argument('--work-dir', type=Path, default=None, help='Persistent scratch dir for stable stub paths')
    ap.add_argument('--jobs', type=int, default=min(6, os.cpu_count() or 1), help='Parallel machine workers')
    ap.add_argument(
        '--names',
        action='store_true',
        help='say the names that loaded functions call and nobody defines, in place of ctil --check. '
        'Not seen: a part of a machine, and the rest of a function whose macro refuses its form (above)',
    )
    ap.add_argument('--timeout', type=int, default=240, help=f'Per-machine timeout in seconds ({REC_TIMES} times it with a recompiler)')
    ap.add_argument(
        '--which',
        choices=('all', 'plain', 'rec', 'modes'),
        default='all',
        help="of the default cases: the list's without a recompiler, the list's with one, or every machine's every mode",
    )
    ap.add_argument('--part', type=parse_part, default=(1, 1), metavar='K/N', help='the Kth of N parts of the cases')
    ap.add_argument('--unloaded', action='store_true', help='list the Lisp files of src and tools that no default case loads')
    ap.add_argument('cases', nargs='*', help='Optional machine[:gpu] filters (default: the default cases, above)')
    args = ap.parse_args()

    root = args.root.resolve()
    ctil = args.ctil.resolve()
    if not ctil.is_file():
        print(f'check-machines: ctil binary not found: {ctil}', file=sys.stderr)
        return 2

    names = None
    if args.names:
        try:
            names = (names_ok(root), set())
        except ValueError as e:
            print(f'check-machines: {e}', file=sys.stderr)
            return 2

    tmp_ctx = None
    if args.work_dir is not None:
        work_dir = args.work_dir.resolve()
        work_dir.mkdir(parents=True, exist_ok=True)
    else:
        tmp_ctx = tempfile.TemporaryDirectory(prefix='xspe-check-machines-')
        work_dir = Path(tmp_ctx.name)

    try:
        resolve_script = work_dir / 'resolve.cmake'
        write_if_changed(resolve_script, RESOLVE_CMAKE)

        if args.unloaded:
            return unloaded(root, args.cmake, work_dir, resolve_script, args.timeout, max(1, args.jobs))

        t_start = time.monotonic()
        if args.cases:
            cases = tuple(parse_case_arg(c) for c in args.cases)
        else:
            cases = tuple(c for c in DEFAULT_CASES if args.which == 'all' or may_recompile(c[1]) == (args.which == 'rec'))
            if args.which == 'modes':
                cases = ()
            if args.which in ('all', 'modes'):
                cases += every_mode(root, args.cmake, work_dir, resolve_script, args.timeout, max(1, args.jobs))
        part, parts = args.part
        cases = cases[part - 1 :: parts]
        if not cases:
            raise ValueError(f'--which {args.which} --part {part}/{parts} has no case')
        jobs = max(1, min(args.jobs, len(cases)))
        failures = []
        floor = not args.cases and names is None and args.which in ('all', 'plain') and part == 1
        if floor:
            r = subprocess.run(
                [sys.executable, str(ROOT / 'tools/ci/check-reads.py'), '--ctil', str(ctil), '--root', str(root), '--jobs', str(args.jobs)],
                capture_output=True,
                text=True,
            )
            said = (r.stdout + r.stderr).strip().splitlines()
            print(f'{"FAIL" if r.returncode else "PASS"} {"every file":14s} {said[-1] if said else "check-reads said nothing"}', flush=True)
            if r.returncode:
                failures.append(('every file', '', ''))
                for line in said[:-1]:
                    print(f'  {line}', flush=True)
        with concurrent.futures.ThreadPoolExecutor(max_workers=jobs) as pool:
            futs = [
                pool.submit(
                    run_case,
                    root=root,
                    ctil=ctil,
                    cmake=args.cmake,
                    work_dir=work_dir,
                    resolve_script=resolve_script,
                    machine=m,
                    gpu=g,
                    exclude=ex,
                    cache=args.cache,
                    cache_max=args.cache_max,
                    timeout=args.timeout * (REC_TIMES if may_recompile(g) else 1),
                    names=names,
                )
                for m, g, ex in cases
            ]
            for fut in futs:
                machine, gpu, ok, nfiles, t_res, t_chk, err = fut.result()
                tag = 'PASS' if ok else 'FAIL'
                print(
                    f'{tag} {machine:14s} gpu={gpu:3s} ({nfiles:3d} files, resolve {t_res:.2f}s, check {t_chk:.2f}s)',
                    flush=True,
                )
                if ok and err:
                    print(f'  {err}', flush=True)
                if not ok:
                    failures.append((machine, gpu, err))
                    for line in err.splitlines()[:20]:
                        print(f'  {line}', flush=True)

        total = time.monotonic() - t_start
        asked = len(cases) + floor
        print(f'check-machines: {asked - len(failures)}/{asked} passed in {total:.2f}s (jobs={jobs})', flush=True)
        stale = sorted(set(names[0]) - names[1]) if names and not args.cases and args.which == 'all' and parts == 1 and not failures else []
        for name, function in stale:
            print(f'{NAMES_OK}: no machine needs the line of {name} in {function}: drop it', flush=True)
        return 1 if failures or stale else 0
    except ValueError as e:
        print(f'FAIL check-machines: {e}', flush=True)
        return 1
    finally:
        if tmp_ctx is not None:
            tmp_ctx.cleanup()


if __name__ == '__main__':
    sys.exit(main())
