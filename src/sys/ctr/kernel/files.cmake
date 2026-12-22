# SPDX-License-Identifier: GPL-3.0-or-later
# The 3DS's HLE (src/sys/ctr/machine.cmake's XSPE_MACHINE_HLE_AREAS): Horizon's kernel (objects and handles, threads,
# the SVCs), the CTR IPC (../ipc: the interfaces' declarations, their commands' in ../service, and the
# requests), the services (../service). The machine (src/sys/ctr) does not depend on it: it calls its hooks
# (ctr-svc, hle-boot, hle-tick, hle-vblank, hle-say-summary), which do little without it. The last file makes the
# dispatch.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/hle.lisp
    ${CMAKE_CURRENT_LIST_DIR}/thread.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../ipc/iface.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../ipc/ifaces.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../ipc/ipc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/srv.lisp
    ${XSPE_CTR_FONT_LISP}
    ${CMAKE_CURRENT_LIST_DIR}/../service/font.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/apt.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/fs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/hid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/gsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../audio/source.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../audio/dsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../audio/csnd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../audio/out.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/dsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/csnd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/y2r.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/misc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/am.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/frd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/mic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ir.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/cam.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/applets.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/cro.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ldr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/uds.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/boss.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/cecd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/nfc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/news.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/qtm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/dlp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/act.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ssl.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/http.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ps.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/gsplcd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/mvd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/err.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/nim.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/mcu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ptm_ext.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ns.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/pxi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/ir_u.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/nwm_ext.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/pm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/am_sys.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../service/cfg_nor.lisp
    ${CMAKE_CURRENT_LIST_DIR}/last.lisp)
