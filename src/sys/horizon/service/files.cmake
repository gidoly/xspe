# SPDX-License-Identifier: GPL-3.0-or-later
# Horizon's services (README.md), in load order: their DEFIPC-COMMAND forms on
# the IPC area's interfaces, after the storage of fsp-srv (../fs). nvdrv
# drives the GPU's channels of src/isa/sm53 (a guest ISA of the Switch,
# loaded before the machine's areas; the tests put XSPE_MME and XSPE_SM53_GM20B
# first). hooks.lisp comes last. ipc/files.cmake includes this file before
# its dispatch.lisp, which makes each interface's dispatch from the bodies.
include(${CMAKE_CURRENT_LIST_DIR}/../fs/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rand.lisp
    ${CMAKE_CURRENT_LIST_DIR}/set.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/time.lisp
    ${CMAKE_CURRENT_LIST_DIR}/accpic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/acc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/am.lisp
    ${CMAKE_CURRENT_LIST_DIR}/apm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hidlay.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvmem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvdrv.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gsv.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bsd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/miirand.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mii.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldnlan.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldn.lisp
    ${CMAKE_CURRENT_LIST_DIR}/misc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nifm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sfdnsres.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nsd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/spl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audrdsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ngc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ldr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ssl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysmisc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysbatch_g.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysbatch_h.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysbatch_i.lisp)
# the declarations of the commands with no body yet (stubs/README.md)
include(${CMAKE_CURRENT_LIST_DIR}/stubs/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/hooks.lisp)
