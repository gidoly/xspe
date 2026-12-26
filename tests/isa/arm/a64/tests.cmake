# SPDX-License-Identifier: GPL-3.0-or-later
# A64 (docs/a64-from-sail.md): the instruction groups on words
# llvm-mc encoded, and a program evaluated and lowered to C.
set(a64_t ${CMAKE_CURRENT_LIST_DIR})
# each test names its model's files (XSPE_A64_EL0, XSPE_A64_A78C, XSPE_A64_A57: tests/CMakeLists.txt). A test
# with an instruction after ARMv8.0 (the atomics, the ordered accesses after LDAR, FlagM, PAuth, RDM, DotProd)
# runs on a78c, which has every instruction of el0 and those
xspe_eval_test(a64_sem ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/sem.lisp)
# the SIMD and FP, crypto, CRC32 and the other integer instructions on hand-worked values
# what the barriers order where the guest's threads run at once
xspe_eval_test(a64_order ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/core/orderbuild.lisp ${XSPE_A64_EL0} ${a64_t}/order.lisp)
xspe_eval_test(a64_vsem ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/vsem.lisp)
# the encodings each EL0 model leaves undefined where its console does (Q3 of the Switch 2's plan): the
# Cortex-A78C's features after ARMv8.0 run in a78c and are UNDEFINED in el0 (their hints NOPs); the features
# the A78C has not are UNDEFINED in both
xspe_eval_test(a64_undef_a78c ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/undef.lisp)
xspe_eval_test(a64_undef_el0 ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/undef.lisp)
# the Tensor G4 model (the Pixel 9): the device's features, and the HWCAP words and vector length they came with
xspe_eval_test(a64_g4 ${XSPE_CORE} ${XSPE_A64_G4} ${a64_t}/g4.lisp)
# known errors of external AArch64 models and emulators (#4068, [CRYPTONOTES-15]): signed products/shifts, 64-bit div, ld1
xspe_eval_test(a64_errata ${XSPE_CORE} ${XSPE_A64_G4} ${a64_t}/errata.lisp)
# GMI (FEAT_MTE) runs on the g4 model and is undefined on el0, which has no MTE
xspe_eval_test(a64_mte ${XSPE_CORE} ${XSPE_A64_G4} ${a64_t}/mte.lisp)
xspe_eval_test(a64_mte_el0 ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/mte.lisp)
xspe_eval_test(a64_prog ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/prog.lisp ${a64_t}/run.lisp)
xspe_lower_test(a64 ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/prog.lisp)
# the same for a program of SIMD and FP instructions
xspe_eval_test(a64_vprog ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/vprog.lisp ${a64_t}/run.lisp)
xspe_lower_test(a64v ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/vprog.lisp)
# FRINTX's Inexact and the conversions to and from fixed point with as many fraction bits as the integer has,
# on hand-worked values, evaluated and lowered; then in an hle build (hlebuild.lisp, right after core): the
# same values, and of FPSR's cumulative flags the one an hle build keeps, FRINTX's Inexact
# (src/isa/arm/a64/fp.lisp)
xspe_eval_test(a64_fpfix ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/fpfix.lisp ${a64_t}/run.lisp)
xspe_lower_test(a64fpfix ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/fpfix.lisp)
xspe_eval_test(a64_fpfix_hle ${XSPE_CORE} ${a64_t}/hlebuild.lisp ${XSPE_A64_EL0} ${a64_t}/fpfix.lisp ${a64_t}/run.lisp)
xspe_lower_test(a64fpfix_hle ${XSPE_CORE} ${a64_t}/hlebuild.lisp ${XSPE_A64_EL0} ${a64_t}/fpfix.lisp)
xspe_eval_test(a64_fpfz_hle ${XSPE_CORE} ${a64_t}/hlebuild.lisp ${XSPE_A64_EL0} ${a64_t}/fpfz.lisp ${a64_t}/run.lisp)
# the loads and stores, the exclusives, the ordered accesses, SVC and BRK
xspe_eval_test(a64_ldst ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/ldst.lisp)
# the store-exclusives as host compare-and-swaps (the a64-cas switch,
# XSPE_THREADS_HOST): with one thread, the same results, evaluated and lowered
ctil_golden(a64_ldst_cas --eval ${XSPE_GOLDEN_DIR}/a64_ldst.out
    ${XSPE_CORE} ${xspe_tests}/core/casmode.lisp ${XSPE_A64_A78C} ${a64_t}/ldst.lisp)
xspe_eval_test(a64_cas_lockfree ${XSPE_CORE} ${xspe_tests}/core/casmode.lisp ${XSPE_A64_A78C} ${a64_t}/cas_lockfree.lisp)
xspe_eval_test(a64_cas_fallback_locked ${XSPE_CORE} ${a64_t}/casmode_no128.lisp ${XSPE_A64_A78C} ${a64_t}/cas_lockfree.lisp)
if(WIN32)
    add_executable(a64_cas128_fallback_race ${a64_t}/cas128_fallback_race.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/win32.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
    target_include_directories(a64_cas128_fallback_race PRIVATE
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32)
    target_link_libraries(a64_cas128_fallback_race PRIVATE Threads::Threads)
else()
    add_executable(a64_cas128_fallback_race ${a64_t}/cas128_fallback_race.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/unix.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
    target_include_directories(a64_cas128_fallback_race PRIVATE
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix)
    target_link_libraries(a64_cas128_fallback_race PRIVATE Threads::Threads m)
endif()
target_compile_definitions(a64_cas128_fallback_race PRIVATE
    CTIL_PREFIX=kit "CTIL_ENV_PREFIX=\"KIT_\"" CTIL_FORCE_CAS128_FALLBACK)
add_test(NAME a64_cas128_fallback_race COMMAND a64_cas128_fallback_race)
add_test(NAME lower_a64_cas
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_a64_cas.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
        "-DINPUT=${XSPE_CORE};${xspe_tests}/core/casmode.lisp;${XSPE_A64_EL0};${a64_t}/prog.lisp"
        -DNAME=a64_cas -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_a64.out ${xspe_golden_args} ${xspe_lowcmp_cache} -P ${xspe_tests}/lowcmp.cmake)
set_tests_properties(lower_a64_cas PROPERTIES LABELS golden)
# the atomics (FEAT_LSE, src/isa/arm/a64/lse.lisp): a64_sem's cases again as host atomics (the a64-cas switch,
# core's RMW-MEM), with the same results; a program of them evaluated, lowered with the plain read and write,
# and lowered with the unix resolute's host atomics, all three with the same output
ctil_golden(a64_sem_cas --eval ${XSPE_GOLDEN_DIR}/a64_sem.out
    ${XSPE_CORE} ${xspe_tests}/core/casmode.lisp ${XSPE_A64_A78C} ${a64_t}/sem.lisp)
xspe_eval_test(a64_lseprog ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/lseprog.lisp ${a64_t}/run.lisp)
xspe_lower_test(a64lse ${XSPE_CORE} ${XSPE_A64_A78C} ${a64_t}/lseprog.lisp)
add_test(NAME lower_a64lse_cas
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_a64lse_cas.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
        "-DINPUT=${XSPE_CORE};${xspe_tests}/core/casmode.lisp;${XSPE_A64_A78C};${a64_t}/lseprog.lisp"
        -DNAME=a64lse_cas -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_a64lse.out ${xspe_golden_args} ${xspe_lowcmp_cache} -P ${xspe_tests}/lowcmp.cmake)
set_tests_properties(lower_a64lse_cas PROPERTIES LABELS golden)
# pointer authentication with the keys an HLE system gives (src/isa/arm/a64/pauth.lisp, the build models
# pckeys.lisp in hle and pckmle.lisp in mle): ComputePAC against [QARMA]'s vector and round trips (a64_pacsem);
# a program of them evaluated, and lowered in hle and in mle, all three with the same output; the lowered C of
# both modes holds the keys as literals and reads no key or enable bit at run time (pacfold.cmake). With no
# keys, a64_sem's PAuth cases keep the pointer as before
xspe_eval_test(a64_pacsem ${XSPE_CORE} ${a64_t}/pckeys.lisp ${XSPE_A64_A78C} ${a64_t}/pacsem.lisp)
xspe_eval_test(a64_pacprog ${XSPE_CORE} ${a64_t}/pckeys.lisp ${XSPE_A64_A78C} ${a64_t}/pacprog.lisp ${a64_t}/run.lisp)
foreach(mode hle mle)
    if(mode STREQUAL "hle")
        set(a64_pac_build ${a64_t}/pckeys.lisp)
    else()
        set(a64_pac_build ${a64_t}/pckmle.lisp)
    endif()
    add_test(NAME lower_a64pac_${mode}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_optdir}/lower_a64pac_${mode}.rsp -DPREFIX=${XSPE_PREFIX} ${XSPE_CC_ARG}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DOUT=${CMAKE_CURRENT_BINARY_DIR}/lower
            "-DINPUT=${XSPE_CORE};${a64_pac_build};${XSPE_A64_A78C};${a64_t}/pacprog.lisp"
            -DNAME=a64pac_${mode} -DEXPECTED=${XSPE_GOLDEN_DIR}/lower_a64pac.out ${xspe_golden_args}
            ${xspe_lowcmp_cache} -P ${xspe_tests}/lowcmp.cmake)
    set_tests_properties(lower_a64pac_${mode} PROPERTIES LABELS golden)
    add_test(NAME a64_pacfold_${mode}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_pacfold_${mode}.rsp -DPREFIX=${XSPE_PREFIX}
            "-DINPUT=${XSPE_CORE};${a64_pac_build};${XSPE_A64_A78C};${a64_t}/pacprog.lisp"
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/pacfold_${mode}.c -P ${a64_t}/pacfold.cmake)
endforeach()
# the system instructions at EL0: MRS, MSR, DC ZVA, hints and barriers
xspe_eval_test(a64_sys ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/sys.lisp)
# extended ARMv8.x/v9.x features (BC.cond, BFCVT, FJCVTZS, FRINT32/64, SYSL, system & PAuth hints)
set(XSPE_A64_EXT ${XSPE_A64})
list(TRANSFORM XSPE_A64_EXT REPLACE "/model/${XSPE_A64_MODEL}\\.lisp$" "/../../../../tests/isa/arm/a64/extmodel.lisp")
xspe_eval_test(a64_extfeat ${XSPE_CORE} ${XSPE_A64_EXT} ${a64_t}/extfeat.lisp)
# the groups against qemu-aarch64 -cpu cortex-a57 (qemu/qemu.cmake): left out, and configure says so,
# without qemu-aarch64 or the LLVM tools
find_program(XSPE_QEMU_AARCH64 qemu-aarch64)
find_program(XSPE_LLVM_OBJCOPY llvm-objcopy)
find_program(XSPE_LLVM_MC llvm-mc)
find_program(XSPE_LD_LLD ld.lld)
if(XSPE_QEMU_AARCH64 AND XSPE_LLVM_MC AND XSPE_LD_LLD AND XSPE_LLVM_OBJCOPY)
    set(a64_qemu_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0})
    string(REPLACE ";" "\;" a64_qemu_lisp "${a64_qemu_lisp}")
    set(a64_qemu_a78c_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_A78C})
    string(REPLACE ";" "\;" a64_qemu_a78c_lisp "${a64_qemu_a78c_lisp}")
    add_test(NAME a64_qemu
        COMMAND ${CMAKE_COMMAND} "-DQEMU=${XSPE_QEMU_AARCH64}" -DMC=${XSPE_LLVM_MC} -DLD=${XSPE_LD_LLD}
            -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_qemu.rsp "-DLISP=${a64_qemu_lisp}"
            -DSRC=${a64_t}/qemu -DOUT=${CMAKE_CURRENT_BINARY_DIR}/a64_qemu -P ${a64_t}/qemu/qemu.cmake)
    # the same routines, the atomics (qemu/lse.s: FEAT_LSE) and RDM, DotProd and FlagM (qemu/a78c.s) on the
    # a78c model, in a CPU of qemu's that has every EL0 feature of the Switch 2's Cortex-A78C
    # (src/sys/ounce/README.md); qemu has no A78C of its own
    add_test(NAME a64_qemu_a78c
        COMMAND ${CMAKE_COMMAND} "-DQEMU=${XSPE_QEMU_AARCH64}" -DCPU=neoverse-v1 -DBODIES=body,lse,a78c
            -DMC=${XSPE_LLVM_MC} -DLD=${XSPE_LD_LLD} -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_qemu_a78c.rsp
            "-DLISP=${a64_qemu_a78c_lisp}" -DSRC=${a64_t}/qemu -DOUT=${CMAKE_CURRENT_BINARY_DIR}/a64_qemu_a78c
            -P ${a64_t}/qemu/qemu.cmake)
    # the SIMD and FP groups: a record after each checked instruction (qemu/simd.cmake)
    add_test(NAME a64_qemu_simd
        COMMAND ${CMAKE_COMMAND} "-DQEMU=${XSPE_QEMU_AARCH64}" -DMC=${XSPE_LLVM_MC} -DLD=${XSPE_LD_LLD}
            -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_qemu_simd.rsp "-DLISP=${a64_qemu_lisp}"
            -DSRC=${a64_t}/qemu -DOUT=${CMAKE_CURRENT_BINARY_DIR}/a64_qemu_simd -P ${a64_t}/qemu/simd.cmake)
    add_test(NAME a64_qemu_vec
        COMMAND ${CMAKE_COMMAND} -DNAME=vec "-DQEMU=${XSPE_QEMU_AARCH64}" -DMC=${XSPE_LLVM_MC} -DLD=${XSPE_LD_LLD}
            -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_qemu_vec.rsp "-DLISP=${a64_qemu_lisp}"
            -DSRC=${a64_t}/qemu -DOUT=${CMAKE_CURRENT_BINARY_DIR}/a64_qemu_vec -P ${a64_t}/qemu/simd.cmake)
else()
    message(STATUS "a64_qemu: not registered, it needs qemu-aarch64, llvm-mc, ld.lld and llvm-objcopy")
endif()
# the a57 model, the privileged Cortex-A57 (src/isa/arm/a64/README.md): the machine's inputs, WFI and
# WFE, timers, the TLB, the refusals; a program from reset to EL0, evaluated and lowered to C
xspe_eval_test(a64_a57 ${XSPE_CORE} ${XSPE_A64_A57} ${a64_t}/a57.lisp)
xspe_eval_test(a64_a57prog ${XSPE_CORE} ${XSPE_A64_A57} ${a64_t}/a57prog.lisp ${a64_t}/run.lisp)
xspe_lower_test(a57 ${XSPE_CORE} ${XSPE_A64_A57} ${a64_t}/a57prog.lisp)
# the a57 model against qemu-system-aarch64 -M virt,secure=on,virtualization=on (qsys/qsys.cmake):
# left out, and configure says so, without qemu-system-aarch64 or the LLVM tools
find_program(XSPE_QEMU_SYSTEM_AARCH64 qemu-system-aarch64)
if(XSPE_QEMU_SYSTEM_AARCH64 AND XSPE_LLVM_MC AND XSPE_LLVM_OBJCOPY)
    set(a64_qsys_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_A57})
    string(REPLACE ";" "\;" a64_qsys_lisp "${a64_qsys_lisp}")
    add_test(NAME a64_qsys
        COMMAND ${CMAKE_COMMAND} "-DQEMU=${XSPE_QEMU_SYSTEM_AARCH64}" -DMC=${XSPE_LLVM_MC}
            -DOBJCOPY=${XSPE_LLVM_OBJCOPY} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/a64_qsys.rsp "-DLISP=${a64_qsys_lisp}"
            -DSRC=${a64_t}/qsys -DOUT=${CMAKE_CURRENT_BINARY_DIR}/a64_qsys -P ${a64_t}/qsys/qsys.cmake)
else()
    message(STATUS "a64_qsys: not registered, it needs qemu-system-aarch64, llvm-mc and llvm-objcopy")
endif()
# its prices: core's generic CPU model, by what each instruction's semantics do
xspe_eval_test(a64_cost ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/cost.lisp)
# hardware-calibrated A64 silicon cost models (SM6115 A53/A73 and SM8750 Oryon Perf/Prime, Amberlith soccost)
xspe_eval_test(a64_cost_silicon ${XSPE_CORE} ${XSPE_A64_EL0} ${a64_t}/cost_silicon.lisp)
# tools/isameas's A64 kernels (tools/isameas/README.md), on any host: the instructions of each kind from the
# description, written as a bench.c that a runner on an A64 core times. llvm-mc, where it is, disassembles every
# word of every kernel (none refused) and finds the reference's chain of adds (tools/isameas/mccheck.cmake)
find_program(XSPE_LLVM_MC llvm-mc)
string(REPLACE ";" "|" isameas_a64_input "${XSPE_CORE};${XSPE_A64_A78C}")
set(isameas_a64_args -DCTIL=$<TARGET_FILE:ctil> -DRUN_CACHE=OFF -DCC=${CMAKE_C_COMPILER} -DISA=a64 -DINPUT=${isameas_a64_input}
    -DBASE=a64-oryon-perf -DNAME=isameastest "-DDOC=the test isameas_a64; a doc with a semicolon")
set(isameas_a64_pass "isameas: [0-9]+ forms of [0-9]+ classes")
if(XSPE_LLVM_MC)
    list(APPEND isameas_a64_args -DMC=${XSPE_LLVM_MC} -DTRIPLE=aarch64 -DMATTR=+all "-DWANT=add.x1, x0, #1")
    string(APPEND isameas_a64_pass ".*mccheck: [0-9]+ kernels, [0-9]+ words, each an instruction to llvm-mc")
endif()
add_test(NAME isameas_a64
    COMMAND ${CMAKE_COMMAND} ${isameas_a64_args} -DRUN=OFF -DWORK=${CMAKE_CURRENT_BINARY_DIR}/isameas_a64
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/isameas_a64/isameastest.lisp -P ${PROJECT_SOURCE_DIR}/tools/isameas/isameas.cmake)
set_tests_properties(isameas_a64 PROPERTIES TIMEOUT 120 PASS_REGULAR_EXPRESSION "${isameas_a64_pass}")
# and on an A64 Linux host, timed: one run, plausible figures, a model that loads
if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(arm64|ARM64|aarch64|AARCH64)$" AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
    add_test(NAME isameas_a64_run
        COMMAND ${CMAKE_COMMAND} ${isameas_a64_args} -DRUNS=1 -DCHECK=ON -DWORK=${CMAKE_CURRENT_BINARY_DIR}/isameas_a64_run
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/isameas_a64_run/isameastest.lisp -P ${PROJECT_SOURCE_DIR}/tools/isameas/isameas.cmake)
    set_tests_properties(isameas_a64_run PROPERTIES TIMEOUT 300
        PASS_REGULAR_EXPRESSION "forms, 0 refused.*rows measured.*plausible.*model isameastest loads, [0-9]+ classes")
endif()
