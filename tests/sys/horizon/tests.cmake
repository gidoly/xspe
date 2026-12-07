# SPDX-License-Identifier: GPL-3.0-or-later
# Horizon's loader (src/sys/horizon): an NRO, and an ExeFS of an NPDM and two
# NSOs behind a test rtld, made from this directory's assembly (mkfix.cmake:
# llvm-mc, ld.lld, nxpack.c), loaded and run by the A64 interpreter to their
# SVC. Each relocates itself, as on the console: the NRO in its crt0, the
# ExeFS in its rtld.
# Without llvm-mc or ld.lld the tests are not added.
set(hz_t ${CMAKE_CURRENT_LIST_DIR})
# the shared area's tests run with the Switch's parameters in every build,
# the Switch 2's too (its own are tests/sys/ounce's); the build's again at
# the end of this file
set(hz_params_build ${XSPE_HORIZON_PARAMS})
set(XSPE_HORIZON_PARAMS ${PROJECT_SOURCE_DIR}/src/sys/horizon/params.lisp)
find_program(XSPE_LLVM_MC llvm-mc)
find_program(XSPE_LD_LLD ld.lld)
if(XSPE_LLVM_MC AND XSPE_LD_LLD)
    set(hz_out ${CMAKE_CURRENT_BINARY_DIR}/horizon)
    add_test(NAME horizon_fixtures
        COMMAND ${CMAKE_COMMAND} -DMC=${XSPE_LLVM_MC} -DLD=${XSPE_LD_LLD} -DCC=${CMAKE_C_COMPILER}
            -DSRC=${hz_t} -DOUT=${hz_out} -P ${hz_t}/mkfix.cmake)
    set_tests_properties(horizon_fixtures PROPERTIES FIXTURES_SETUP horizon_fix)
    set(hz_files ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0})
    set(XSPE_LISP_SAVED ${XSPE_LISP})
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/sys/horizon/files.cmake)
    set(hz_area ${XSPE_LISP})
    set(XSPE_LISP ${XSPE_LISP_SAVED})
    xspe_eval_test(horizon_load ${hz_files} ${hz_area} ${hz_out}/paths.lisp ${hz_t}/load.lisp)
    set_tests_properties(horizon_load PROPERTIES FIXTURES_REQUIRED horizon_fix)
endif()
# In a build of the Switch (XSPE_MACHINE=nx): the emulator binary loads the
# NRO and the ExeFS and relocates them. With the kernel (the services switch) the
# step that boots it launches the file system and the main thread, which runs
# on the kernel to its ExitProcess; without, the A64 interpreter runs it to
# that SVC, where the run ends. An lle binary (boot-direct) takes a payload
# for the BPMP instead: no program to load.
if(XSPE_LLVM_MC AND XSPE_LD_LLD AND TARGET ${XSPE_PREFIX} AND XSPE_MACHINE STREQUAL "nx" AND NOT XSPE_BOOT_DIRECT)
    if(XSPE_SERVICES)
        set(hz_kit_nro "the program relocates itself, as on the console\nfs: an NRO has no game folder: no RomFS\nnx: the process exited")
        set(hz_kit_exefs "the program relocates itself, as on the console\nfs: the game has no RomFS [^\n]*\nnx: the process exited")
    else()
        set(hz_kit_nro "the program relocates itself, as on the console\nnx: svc #07 ExitProcess at [0-9A-F]+: no kernel in this build")
        set(hz_kit_exefs "${hz_kit_nro}")
    endif()
    foreach(p hello.nro exefs)
        string(REPLACE "." "_" pn ${p})
        add_test(NAME kit_nx_${pn} COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu
            --fs-root ${hz_out}/kitfs ${hz_out}/${p})
        set_tests_properties(kit_nx_${pn} PROPERTIES FIXTURES_REQUIRED horizon_fix
            PASS_REGULAR_EXPRESSION "${hz_kit_${pn}}")
    endforeach()
    # the same ExeFS with a Switch 2 NPDM (exefs2/, its ACID's magic at 0x300): refused by name
    add_test(NAME kit_nx_ounce_refused COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu
        --fs-root ${hz_out}/kitfs ${hz_out}/exefs2)
    set_tests_properties(kit_nx_ounce_refused PROPERTIES FIXTURES_REQUIRED horizon_fix PASS_REGULAR_EXPRESSION
        "npdm: refused: the NPDM is a Switch 2 program's [^\n]*XSPE_MACHINE=ounce runs it\nrun: the image did not boot")
    # the step that boots the kernel mounts the game folder's RomFS and empties
    # the temporary storage (kitgame.cmake)
    if(XSPE_SERVICES)
        add_test(NAME kit_nx_game
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DFIX=${hz_out} -DOUT=${hz_out}/kitgame
                -P ${hz_t}/kitgame.cmake)
        set_tests_properties(kit_nx_game PROPERTIES FIXTURES_REQUIRED horizon_fix PASS_REGULAR_EXPRESSION "PASS")
    endif()
endif()
# The SVC table (src/sys/horizon/gen/svc.lisp, made from ScarletNX's hos.svc and committed: cmake/horizon.cmake)
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/files.cmake)
set(hz_area_svc ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
xspe_eval_test(horizon_svc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_t}/svc.lisp)
# two views of the same pages of the wide space (src/core/mem.lisp, HOST-WMEM-ALIAS: the hle mode's map of a shared
# memory): the reference evaluated, and the unix resolute's memory with no file behind it, mapped at both places
set(hz_alias ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_t}/wmalias.lisp)
xspe_eval_test(horizon_alias ${hz_alias} ${hz_t}/wmaliasr.lisp)
xspe_lower_run(lower_horizon_alias horizon_alias ${hz_alias})
# HOST-WMEM-ZERO past the end of the wide space: the unix resolute stops with the size and the address
xspe_lower_run(lower_horizon_wzpast horizon_wzpast ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc}
    ${hz_t}/wzpast.lisp NO_ECL)
set_tests_properties(lower_horizon_wzpast PROPERTIES
    PASS_REGULAR_EXPRESSION "a[ \n]+zeroing[ \n]+of[ \n]+0x2000[ \n]+bytes[ \n]+at[ \n]+0x7ffffff000[ \n]+is[ \n]+outside[ \n]+the[ \n]+wide[ \n]+space")
# Horizon's kernel on the thread machinery (src/sys/horizon/kernel, with IPC inside it): kern.s's
# threads, mutexes, condition variables, address arbitration and exclusives,
# in the deterministic mode (evaluated) and in the host mode (lowered, a host
# thread for each guest thread; no ECL oracle: the reference has no threads)
if(XSPE_LLVM_MC AND XSPE_LD_LLD)
    set(XSPE_LISP_SAVED ${XSPE_LISP})
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/sys/horizon/kernel/files.cmake)
    set(hz_kernel ${XSPE_MME} ${XSPE_SM53_GM20B} ${XSPE_LISP})
    # the nn hooks (src/sys/horizon/nn, the hle area) after the kernel, for the tests of the hooks
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/files.cmake)
    set(hz_nn ${XSPE_LISP})
    set(XSPE_LISP ${XSPE_LISP_SAVED})
    xspe_eval_test(horizon_kernel ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel}
        ${hz_out}/kpaths.lisp ${hz_t}/kernprog.lisp ${hz_t}/kernel.lisp)
    set_tests_properties(horizon_kernel PROPERTIES FIXTURES_REQUIRED horizon_fix)
    add_test(NAME lower_horizon_kernel_host
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_BINARY_DIR}/tests/lower
            "-DINPUT=${XSPE_CORE};${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp;${XSPE_LIB};${XSPE_A64_EL0};${hz_area_svc};${hz_kernel};${hz_out}/kpaths.lisp;${hz_t}/kernprog.lisp;${hz_t}/kernhost.lisp"
            -DNAME=horizon_kernel_host -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_horizon_kernel_host.out ${xspe_golden_args}
            -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(lower_horizon_kernel_host PROPERTIES LABELS golden TIMEOUT 300 FIXTURES_REQUIRED horizon_fix)
    # A64's atomics (FEAT_LSE, src/isa/a64/lse.lisp) from four threads of lse.s, on the same kernel: in the
    # deterministic mode (evaluated), and in the host mode (lowered, a host thread for each guest thread, the
    # atomics host atomics: the a64-cas switch), where an atomic that another thread splits loses a count. On the
    # a78c model, which has FEAT_LSE (el0, the Switch's, has not)
    xspe_eval_test(a64_lse_kernel ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_A78C} ${hz_area_svc} ${hz_kernel}
        ${hz_out}/kpaths.lisp ${hz_t}/lsekern.lisp ${hz_t}/lserun.lisp)
    set_tests_properties(a64_lse_kernel PROPERTIES FIXTURES_REQUIRED horizon_fix)
    add_test(NAME a64_lse_host
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_BINARY_DIR}/tests/lower
            "-DINPUT=${XSPE_CORE};${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp;${XSPE_LIB};${XSPE_A64_A78C};${hz_area_svc};${hz_kernel};${hz_out}/kpaths.lisp;${hz_t}/lsekern.lisp;${hz_t}/lsehost.lisp"
            -DNAME=a64_lse_host -DEXPECTED=${XSPE_GOLDEN_DIR}/a64_lse_host.out ${xspe_golden_args}
            -P ${PROJECT_SOURCE_DIR}/tests/lowcmp.cmake)
    set_tests_properties(a64_lse_host PROPERTIES LABELS golden TIMEOUT 300 FIXTURES_REQUIRED horizon_fix)
    # IPC from A64 code (src/sys/horizon/ipc): ipc.s's main thread opens sm
    # through svcConnectToNamedPort and sends requests to sm and set
    xspe_eval_test(horizon_ipc_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel}
        ${hz_out}/ipaths.lisp ${hz_t}/ipcrun.lisp)
    set_tests_properties(horizon_ipc_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # fsp-srv from A64 code (src/sys/horizon/service/fsp.lisp): fsread.s's main
    # thread opens a synthetic RomFS through sm and fsp-srv, and reads a file of it
    xspe_eval_test(horizon_fs_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel}
        ${hz_out}/ipaths.lisp ${hz_t}/fsrun.lisp)
    set_tests_properties(horizon_fs_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # am and hid from A64 code (src/sys/horizon/service/am.lisp, hid.lisp): amhid.s's main thread opens the
    # application proxy and its message event, then hid's applet resource and shared memory, and reads Npad No1
    xspe_eval_test(horizon_amhid_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel}
        ${hz_out}/ipaths.lisp ${hz_t}/amhid.lisp)
    set_tests_properties(horizon_amhid_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # the nn hooks from A64 code (src/sys/horizon/nn): nn.s exports functions the table declares, with bodies that
    # answer wrong; the install traps the described ones, and the hooks answer
    xspe_eval_test(horizon_nn_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnrun.lisp)
    set_tests_properties(horizon_nn_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # nn::os's locks and waits (src/sys/horizon/nn/os.lisp, light.lisp): two threads of nnos.s hand a critical
    # section, a condition variable, a semaphore, a message queue and an event to each other
    xspe_eval_test(horizon_nnos_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnosrun.lisp)
    set_tests_properties(horizon_nnos_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # the nn hooks' allocator (src/sys/horizon/nn/alloc.lisp): nnalloc.s's malloc, realloc, calloc,
    # posix_memalign, strdup, free and operator delete, and a free of a pointer of its own
    xspe_eval_test(horizon_nnalloc_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnallocr.lisp)
    set_tests_properties(horizon_nnalloc_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # the nn hooks' memory functions (src/sys/horizon/nn/libc.lisp): nnlibc.s's memcpy and memmove, with
    # ranges that overlap both ways, and memset
    xspe_eval_test(horizon_nnlibc_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnlibcr.lisp)
    set_tests_properties(horizon_nnlibc_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # the nn hooks' string and memory functions (src/sys/horizon/nn/libcstr.lisp): nnstr.s's 55 calls of
    # the comparisons, searches, copies, memset_s, strtok and strtok_r
    xspe_eval_test(horizon_nnstr_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnstrr.lisp)
    set_tests_properties(horizon_nnstr_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
    # the nn hooks' character classes, number conversions and integer arithmetic
    # (src/sys/horizon/nn/libcnum.lisp): nnnum.s's calls, with the strtol cases that run their own code
    xspe_eval_test(horizon_nnnum_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel} ${hz_nn}
        ${hz_out}/npaths.lisp ${hz_t}/nnnumr.lisp)
    set_tests_properties(horizon_nnnum_run PROPERTIES FIXTURES_REQUIRED horizon_fix)
endif()
# Horizon's IPC (src/sys/horizon/ipc): CMIF and TIPC messages written into
# guest memory, served, and the replies of sm, set and set:sys, the kernel's
# refusals and sf's, the control requests and a domain
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/kernel/files.cmake)
set(hz_kernel_ipc ${XSPE_MME} ${XSPE_SM53_GM20B} ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
xspe_eval_test(horizon_ipc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/ipc.lisp)
# the kernel's events and shared memory (src/sys/horizon/kernel/event.lisp, shmem.lisp), which the
# services keep and hand out: their handles, the waits and the maps, with the refusals
xspe_eval_test(horizon_kobj ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/kobj.lisp)
# the same in an hle build (hlebuild.lisp, right after core): the map a second view of the pages, with no copy
# (the shm-alias switch)
xspe_eval_test(horizon_kobj_hle ${XSPE_CORE} ${hz_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc}
    ${hz_kernel_ipc} ${hz_t}/kobj.lisp)
# GetInfo (src/sys/horizon/kernel/info.lisp) with the Switch's parameters: the regions and the memory, each
# against ScarletNX's value (infonx.lisp), the refusals, and an id with no answer here (ounce_getinfo, in
# tests/sys/ounce, has the Switch 2's)
xspe_eval_test(horizon_getinfo ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/infonx.lisp ${hz_t}/getinfo.lisp)
# the process's memory map (src/sys/horizon/kernel/vmem.lisp): a module, the main stack and the TLS blocks at
# the boot, then QueryMemory, SetMemoryPermission, SetMemoryAttribute and SetHeapSize with their refusals and
# the account of GetInfo 7 and 22, each against ScarletNX's value
xspe_eval_test(horizon_vmem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/vmem.lisp)
# fsp-srv and its storage (src/sys/horizon/service/fsp.lisp, src/sys/horizon/fs): a
# synthetic RomFS and save folder, through IStorage, IFileSystem, IFile and IDirectory
xspe_eval_test(horizon_fs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/fs.lisp)
# a RomFS of more than 4096 files, its tables sized when the folder is read
xspe_eval_test(horizon_fs_big ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/fsbig.lisp)
# the services a program opens at its boot (src/sys/horizon/service): time, acc, am and hid through
# sm, each answer checked against ScarletNX's (svcmsg.lisp's CHECK lines)
foreach(svc time acc am hid)
    xspe_eval_test(horizon_${svc} ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
        ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/${svc}svc.lisp)
endforeach()
# the shared area with the Switch 2's parameters (src/sys/ounce/params.lisp), for the tests of what only the Switch 2
# has
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
set(XSPE_HORIZON_PARAMS ${PROJECT_SOURCE_DIR}/src/sys/ounce/params.lisp)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/files.cmake)
set(XSPE_HORIZON_PARAMS ${PROJECT_SOURCE_DIR}/src/sys/horizon/params.lisp)
set(hz_area_ounce ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/files.cmake)
set(hz_nn_s2 ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
# the Switch 2's graphics supervisor (src/sys/horizon/service/gsv.lisp) through am's GetGraphicsSupervisor: its
# sessions, native memories, images and video pools, and am's resolution with the TV at 3840x2160 (horizon_gsv);
# the camera's session, with no camera plugged in (horizon_camera). Each answer checked against ScarletNX's. With
# the Switch's parameters, am refuses command 2000 by name, as a command that the Switch does not have
# (horizon_gsv_nx)
xspe_eval_test(horizon_gsv ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_ounce} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/gsvsvc.lisp)
xspe_eval_test(horizon_camera ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_ounce} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/camsvc.lisp)
xspe_eval_test(horizon_gsv_nx ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/gsvnx.lisp)
# the Switch 2 SDK's hooks of nn::pl and nn::audio's audio ins (src/sys/horizon/nn/pl.lisp, audio.lisp), with the
# Switch 2's parameters (horizon_nn_s2: the microphone) and the Switch's (horizon_nn_s2_nx: none)
xspe_eval_test(horizon_nn_s2 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_ounce} ${hz_kernel_ipc}
    ${hz_nn_s2} ${hz_t}/nns2.lisp)
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/files.cmake)
xspe_eval_test(horizon_nn_s2_nx ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${XSPE_LISP} ${hz_t}/nns2.lisp)
set(XSPE_LISP ${XSPE_LISP_SAVED})
# nvdrv (src/sys/horizon/service/nvdrv.lisp, nvmem.lisp) through sm, with the cases and values of ScarletNX's
# nvdrv_service.c, and a pushbuffer that a GPU channel of src/isa/sm53 runs
xspe_eval_test(horizon_nvdrv ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/nvdrvsvc.lisp)
# the same in an hle build (hlebuild.lisp, right after core): the choices of nvdrv that differ by mode
xspe_eval_test(horizon_nvdrv_hle ${XSPE_CORE} ${hz_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc}
    ${hz_kernel_ipc} ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/nvdrvsvc.lisp)
# nvdrv of the Switch 2 (the GPU model ga10f, src/isa/sm53/model/ga10f.lisp, and the Switch 2's parameters,
# src/sys/ounce/params.lisp) in every build: the TSG, the Ampere's characteristics and the GPU addresses below the
# end of the guest's space, with the cases and values of ScarletNX's nvdrv_service.c
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
set(XSPE_HORIZON_PARAMS ${PROJECT_SOURCE_DIR}/src/sys/ounce/params.lisp)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/files.cmake)
set(hz_area_ounce ${XSPE_LISP})
set(XSPE_HORIZON_PARAMS ${PROJECT_SOURCE_DIR}/src/sys/horizon/params.lisp)
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/kernel/files.cmake)
set(hz_kernel_ounce ${XSPE_MME2} ${XSPE_SM53_GA10F} ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
xspe_eval_test(horizon_nvdrv_ounce ${XSPE_CORE} ${hz_t}/hlebuild.lisp ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_ounce}
    ${hz_kernel_ounce} ${hz_t}/ipcmsg.lisp ${hz_t}/svcmsg.lisp ${hz_t}/nvounce.lisp)
# HID's shared memory layout (src/sys/horizon/service/hidlay.lisp), and its golden file against
# ScarletNX's hid_layout.h (hidlay.cmake)
xspe_eval_test(horizon_hid_layout ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${hz_area_svc} ${hz_kernel_ipc}
    ${hz_t}/hidlay.lisp)
# (with XSPE_REGEN: a check against another project's sources, as the tables' *_regen tests are)
if(XSPE_REGEN AND XSPE_SCARLETNX_DIR)
    add_test(NAME horizon_hid_layout_scarletnx
        COMMAND ${CMAKE_COMMAND} -DGOLDEN=${XSPE_GOLDEN_DIR}/horizon_hid_layout.out
            -DHEADER=${XSPE_SCARLETNX_DIR}/src/nx/hle/services/hid_layout.h -P ${hz_t}/hidlay.cmake)
    set_tests_properties(horizon_hid_layout_scarletnx PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
endif()
# The committed tables made from ScarletNX against a fresh run of their generators on the tree XSPE_SCARLETNX_DIR
# names (XSPE_REGEN, cmake/horizon.cmake): the SVC table (src/sys/horizon/gen/svc.lisp), the interface table
# (src/sys/horizon/ipc/gen/ifaces.lisp) and the nn hooks' table (src/sys/horizon/nn/gen/hooks.lisp)
if(XSPE_REGEN AND TARGET svcgen)
    add_test(NAME horizon_svc_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:svcgen>;--out;@OUT@;${XSPE_SVCGEN_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/svcgen/svc.lisp -DREF=${XSPE_SVC_LISP}
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
endif()
if(XSPE_REGEN AND TARGET swipcgen AND XSPE_SWIPCGEN_ARGS)
    add_test(NAME horizon_ipc_regen
        COMMAND ${CMAKE_COMMAND} -DSWIPCGEN=$<TARGET_FILE:swipcgen> "-DARGS=${XSPE_SWIPCGEN_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/swipcgen
            -DREF=${PROJECT_SOURCE_DIR}/src/sys/horizon/ipc/gen/ifaces.lisp -P ${hz_t}/regen.cmake)
endif()
if(XSPE_REGEN AND TARGET hookgen)
    add_test(NAME horizon_hook_regen
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:hookgen>;-o;@OUT@;${XSPE_HOOKGEN_ARGS}"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/hookgen/hooks.lisp
            -DREF=${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/gen/hooks.lisp
            -P ${PROJECT_SOURCE_DIR}/tests/regenfile.cmake)
endif()
set(XSPE_HORIZON_PARAMS ${hz_params_build})
