# SPDX-License-Identifier: GPL-3.0-or-later
# Horizon's tables, made from a ScarletNX tree and committed (docs/design.md, "Tables of another project"):
#   src/sys/horizon/gen/svc.lisp          the SVC table (tools/svcgen) from src/nx/hle/svc/hos.svc
#   src/sys/horizon/ipc/gen/ifaces.lisp   the IPC interfaces (tools/swipcgen) from its .swipc files and the
#                                         copies xspe keeps (src/sys/horizon/service)
#   src/sys/horizon/nn/gen/hooks.lisp     the nn hooks' declarations (tools/hookgen) from src/nx/nn/hooks.hook,
#                                         pl.hook and audio.hook
# A build reads the committed files and needs no ScarletNX tree. They are made again only on request: with
# -DXSPE_REGEN=ON and -DXSPE_SCARLETNX_DIR=<a ScarletNX checkout>, the targets horizon_svc_gen, horizon_ipc_gen and
# horizon_hook_gen rewrite them and the tests horizon_svc_regen, horizon_ipc_regen and horizon_hook_regen check them
# (docs/refs.md [SCARLETNX] names the commit they were last made from).
set(XSPE_SCARLETNX_DIR "" CACHE PATH "a ScarletNX checkout: with XSPE_REGEN, the input of the tables made from it")
set(XSPE_SVC_LISP ${PROJECT_SOURCE_DIR}/src/sys/horizon/gen/svc.lisp)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    set(XSPE_HOS_SVC ${XSPE_SCARLETNX_DIR}/src/nx/hle/svc/hos.svc)
    if(NOT EXISTS ${XSPE_HOS_SVC})
        message(FATAL_ERROR "XSPE_SCARLETNX_DIR=${XSPE_SCARLETNX_DIR}: no src/nx/hle/svc/hos.svc")
    endif()
    add_subdirectory(${PROJECT_SOURCE_DIR}/tools/svcgen)
    set(XSPE_SVCGEN_ARGS ${XSPE_HOS_SVC} CACHE INTERNAL "")
    add_custom_target(horizon_svc_gen
        COMMAND svcgen --out ${XSPE_SVC_LISP} ${XSPE_SVCGEN_ARGS}
        COMMENT "svcgen: src/sys/horizon/gen/svc.lisp from ScarletNX's hos.svc"
        VERBATIM)
    # the IPC interfaces: the shared types first, then each service's file; then the files xspe keeps of its own
    # (src/sys/horizon/service: the .swipc files that ScarletNX removed when it answered them natively, each as
    # its last commit before the removal had it: fs.swipc, time.swipc, pl.swipc; and copies of the files of the
    # services that xspe ports, at the commit docs/refs.md [SCARLETNX] names: acc.swipc, vi.swipc (am.swipc
    # names its IHOSBinderDriver), am.swipc, hid.swipc, nvdrv.swipc; the Switch 2's native_video.swipc, whose
    # types gsv.swipc's commands take, and gsv.swipc; bsd.swipc; misc.swipc (the small services: mii's, apm's,
    # nfp's, nfc's, aoc's, csrng's and the ec managers' bodies here, the others stubs), ldn.swipc, pctl.swipc,
    # audio.swipc and ngc.swipc (their last forms, before ScarletNX answered nn::pctl, the audio device, the
    # hardware Opus decoder and the profanity filter natively), last, so that the interfaces before them keep their
    # numbers; then nifm.swipc, dns.swipc, ldr.swipc (ldr:ro and ro:1) and ssl.swipc (ssl and ssl:s), each after the
    # ones before it)
    if(NOT TARGET swipcgen)
        add_subdirectory(${PROJECT_SOURCE_DIR}/tools/swipcgen)
    endif()
    set(XSPE_SWIPCGEN_ARGS --root ${XSPE_SCARLETNX_DIR}/src
        nx/hle/services/types.swipc nx/hle/services/sm.swipc nx/hle/services/set.swipc
        --root ${PROJECT_SOURCE_DIR}/src sys/horizon/service/fs.swipc sys/horizon/service/time.swipc
        sys/horizon/service/pl.swipc sys/horizon/service/acc.swipc
        sys/horizon/service/vi.swipc sys/horizon/service/am.swipc sys/horizon/service/hid.swipc
        sys/horizon/service/nvdrv.swipc sys/horizon/service/native_video.swipc sys/horizon/service/gsv.swipc
        sys/horizon/service/bsd.swipc sys/horizon/service/misc.swipc sys/horizon/service/ldn.swipc sys/horizon/service/pctl.swipc
        sys/horizon/service/audio.swipc sys/horizon/service/ngc.swipc
        sys/horizon/service/nifm.swipc sys/horizon/service/dns.swipc sys/horizon/service/ldr.swipc
        sys/horizon/service/ssl.swipc
        CACHE INTERNAL "")
    # the nn hooks (tools/hookgen) from ScarletNX's hooks.hook, pl.hook (nn::pl) and audio.hook (nn::audio's outs,
    # ins and device)
    add_subdirectory(${PROJECT_SOURCE_DIR}/tools/hookgen)
    set(XSPE_HOOKGEN_ARGS --root ${XSPE_SCARLETNX_DIR}/src nx/nn/hooks.hook nx/nn/pl.hook nx/nn/audio.hook
        nx/gpu/nvn/nvn.hook
        CACHE INTERNAL "")
    add_custom_target(horizon_hook_gen
        COMMAND hookgen -o ${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/gen/hooks.lisp ${XSPE_HOOKGEN_ARGS}
        COMMENT "hookgen: src/sys/horizon/nn/gen/hooks.lisp from ScarletNX's hooks.hook, pl.hook, audio.hook and nvn.hook"
        VERBATIM)
    add_custom_target(horizon_ipc_gen
        COMMAND swipcgen -o ${PROJECT_SOURCE_DIR}/src/sys/horizon/ipc/gen/ifaces.lisp ${XSPE_SWIPCGEN_ARGS}
        COMMENT "swipcgen: src/sys/horizon/ipc/gen/ifaces.lisp from ScarletNX's .swipc files"
        VERBATIM)
endif()
