# SPDX-License-Identifier: GPL-3.0-or-later
# tools/xcc (-DXSPE_BUILD_XCC=ON), against golden files: the tree of a program of
# ours, a node a line with each expression's C type; a program it refuses;
# what each target decides (sizes, alignment, char, the types of the
# built-in headers), one file a target; and programs lowered to the C
# bitcode and run, each also built by the C compiler of the build.
if(XSPE_BUILD_XCC AND TARGET xcc)
    set(cc_t ${CMAKE_CURRENT_LIST_DIR})
    function(xspe_cc_test name mode input)
        set(nz_arg)
        if(ARGN STREQUAL "EXPECT_NONZERO")
            set(nz_arg -DEXPECT_NONZERO=ON)
        endif()
        add_test(NAME ${name}
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:xcc> "-DMODE=${mode}" -DINPUT=${cc_t}/${input}
                -DEXPECTED=${PROJECT_SOURCE_DIR}/tests/golden/${name}.out ${nz_arg}
                -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${PROJECT_BINARY_DIR} -DACCEPT=${XSPE_ACCEPT}
                -P ${PROJECT_SOURCE_DIR}/tests/golden.cmake)
        set_tests_properties(${name} PROPERTIES LABELS golden)
    endfunction()
    xspe_cc_test(xcc_tree --tree tree.c)
    xspe_cc_test(xcc_refuse --tree refuse.c EXPECT_NONZERO)
    xspe_cc_test(xcc_options "-D WIDTH=3 -DFLAG -I ${cc_t}/inc --tree" options.c)
    # the POSIX declarations of ctil's unix path: each call a name no file defines
    xspe_cc_test(xcc_posix "-t x86_64-sysv -k --bitcode" posix.c EXPECT_NONZERO)
    add_test(NAME xcc_posix_resolute
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_posix_resolute -P ${cc_t}/posix_resolute.cmake)
    add_test(NAME xcc_packed
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCC=${CMAKE_C_COMPILER}
            "-DCORE=${XSPE_CORE}" "-DCBC=${XSPE_CBC}" -DSRC=${PROJECT_SOURCE_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_packed -P ${cc_t}/packed.cmake)
    add_test(NAME xcc_rawinit
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCC=${CMAKE_C_COMPILER}
            "-DCORE=${XSPE_CORE}" "-DCBC=${XSPE_CBC}" -DSRC=${PROJECT_SOURCE_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_rawinit -P ${cc_t}/rawinit.cmake)
    add_test(NAME xcc_winhdr
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCC=${CMAKE_C_COMPILER}
            "-DCORE=${XSPE_CORE}" "-DCBC=${XSPE_CBC}" -DSRC=${PROJECT_SOURCE_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_winhdr -P ${cc_t}/winhdr.cmake)
    add_test(NAME xcc_winprofile COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_winprofile -P ${cc_t}/winprofile.cmake)
    # Only register the integration tests with an unpacked llvm-mingw pin.
    set(win_cache "${CPM_SOURCE_CACHE}")
    if(NOT win_cache)
        set(win_cache "${PROJECT_SOURCE_DIR}/.cache/cpm")
    endif()
    file(READ "${PROJECT_SOURCE_DIR}/cpmfile.json" win_pins)
    string(JSON win_version GET "${win_pins}" llvm-mingw version)
    string(JSON win_url GET "${win_pins}" llvm-mingw url)
    get_filename_component(win_archive "${win_url}" NAME)
    string(REGEX REPLACE "[.]tar[.]xz$" "" win_dir "${win_archive}")
    set(win_pin "${win_cache}/llvmmingw/llvm-mingw-${win_version}/${win_dir}")
    if(IS_DIRECTORY "${win_pin}")
        foreach(arch aarch64 x86_64)
            add_test(NAME xcc_winprofile_${arch} COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                -DSRC=${PROJECT_SOURCE_DIR} -DARCH=${arch} "-DPIN=${win_pin}"
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_winprofile_${arch} -P ${cc_t}/winprofile.cmake)
        endforeach()
        set_tests_properties(xcc_winprofile_aarch64 PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: ARM64")
    endif()
    foreach(target x86_64-sysv aarch64-aapcs mipsel-o32 arm-aapcs i386-sysv)
        string(REPLACE "-" "_" cc_target_id ${target})
        xspe_cc_test(xcc_layout_${cc_target_id} "-t ${target} --tree" layout.c)
    endforeach()
    # the lowering: a small program's words, a word a line; a program it
    # refuses; and lower.c run by the C bitcode's interpreter for each target,
    # from the image xcc writes at build time (the values are those a C
    # compiler gives for the same file)
    xspe_cc_test(xcc_bitcode "-t x86_64-sysv --bitcode" small.c)
    xspe_cc_test(xcc_lower_refuse --bitcode nolower.c EXPECT_NONZERO)
    # __attribute__((cleanup)) refused: jumps into a scope, and each declaration that takes none
    xspe_cc_test(xcc_cujump "-k --bitcode" cujump.c EXPECT_NONZERO)
    add_test(NAME xcc_cuparse
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t} -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_cuparse.out
            -DACCEPT=${XSPE_ACCEPT} -P ${cc_t}/cuparse.cmake)
    set_tests_properties(xcc_cuparse PROPERTIES LABELS golden)
    # -k: every refusal and every name no file defines, then the count;
    # one file given twice is two that define the same names
    xspe_cc_test(xcc_keep_going "-k --bitcode" nolower.c EXPECT_NONZERO)
    xspe_cc_test(xcc_undefined "-k --bitcode" undef.c EXPECT_NONZERO)
    xspe_cc_test(xcc_defined_twice "--bitcode ${cc_t}/undef.c" undef.c EXPECT_NONZERO)
    set(cc_images)
    foreach(target x86_64-sysv aarch64-aapcs mipsel-o32 arm-aapcs)
        string(REPLACE "-" "_" cc_target_id ${target})
        set(cc_image ${CMAKE_CURRENT_BINARY_DIR}/xcc_run_${cc_target_id}.lisp)
        add_custom_command(OUTPUT ${cc_image}
            COMMAND xcc -t ${target} --lisp -o ${cc_image} ${cc_t}/lower.c
            DEPENDS xcc ${cc_t}/lower.c
            COMMENT "xcc: tests/xcc/lower.c as bitcode for ${target}"
            VERBATIM)
        list(APPEND cc_images ${cc_image})
        xspe_eval_test(xcc_run_${cc_target_id} ${XSPE_CORE} ${XSPE_CBC} ${cc_image} ${cc_t}/lower.lisp)
    endforeach()
    # the same program with each object in the frame (--frame): the lowering
    # without the assignment of registers gives the same answers
    set(cc_image ${CMAKE_CURRENT_BINARY_DIR}/xcc_run_frame.lisp)
    add_custom_command(OUTPUT ${cc_image}
        COMMAND xcc --frame --lisp -o ${cc_image} ${cc_t}/lower.c
        DEPENDS xcc ${cc_t}/lower.c
        COMMENT "xcc: tests/xcc/lower.c as bitcode, objects in the frame"
        VERBATIM)
    list(APPEND cc_images ${cc_image})
    xspe_eval_test(xcc_run_frame ${XSPE_CORE} ${XSPE_CBC} ${cc_image} ${cc_t}/lower.lisp)
    # big-endian targets, in the bitcode's interpreter built big-endian (cbcbe.lisp): lower.c, and the layouts
    # that are the byte order's own (bigend.c)
    foreach(cc_case "m68k-elf|lower" "m68k-sysv|bigend" "ppc32-sysv|bigend")
        string(REPLACE "|" ";" cc_case "${cc_case}")
        list(GET cc_case 0 target)
        list(GET cc_case 1 cc_src)
        string(REPLACE "-" "_" cc_target_id ${target})
        set(cc_name xcc_${cc_src}_${cc_target_id})
        set(cc_image ${CMAKE_CURRENT_BINARY_DIR}/${cc_name}.lisp)
        add_custom_command(OUTPUT ${cc_image}
            COMMAND xcc -t ${target} --lisp -o ${cc_image} ${cc_t}/${cc_src}.c
            DEPENDS xcc ${cc_t}/${cc_src}.c
            COMMENT "xcc: tests/xcc/${cc_src}.c as bitcode for ${target}"
            VERBATIM)
        list(APPEND cc_images ${cc_image})
        set(cc_driver ${cc_t}/lower.lisp)
        if(cc_src STREQUAL "bigend")
            set(cc_driver ${cc_t}/bigend.lisp)
        endif()
        xspe_eval_test(${cc_name} ${XSPE_CORE} ${cc_t}/cbcbe.lisp ${XSPE_CBC} ${cc_image} ${cc_driver})
    endforeach()
    if(TARGET cbcaot)
        add_test(NAME xcc_be_target
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DSRC=${cc_t}/betarget.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_be_target -P ${cc_t}/betarget.cmake)
    endif()
    find_package(Threads REQUIRED)
    # a program of one or more files, x86_64-sysv, run two ways against one
    # golden file: check(k) in the C bitcode's interpreter (run.lisp), and
    # the same files built by the C compiler of the build with driver.c, on
    # an x86-64 build machine (whose ABI is the target's)
    # a file named libc/F is xcc's C library's tools/xcc/libc/F, lowered with
    # the program; the native build takes the host's C library instead.
    # XCC_ONLY: no native build (the program calls the bitcode's own sys)
    # NO_KIT: no run on the kit of XSPE_MACHINE=cbc (the program stands in for a part of the library)
    # NATIVE_ONLY: only the native build and the ahead-of-time one (the program calls the host by name, which only
    # --native lowers)
    macro(xcc_program name)
        set(cc_flags)   # -std=, -fpermissive: for xcc and the build's C compiler alike
        set(cc_srcs)
        set(cc_lib)
        set(cc_native ON)
        set(cc_kit ON)
        set(cc_lowered ON)
        foreach(f ${ARGN})
            if(f STREQUAL "XCC_ONLY")
                set(cc_native OFF)
            elseif(f STREQUAL "NO_KIT")
                set(cc_kit OFF)
            elseif(f STREQUAL "NATIVE_ONLY")
                set(cc_lowered OFF)
            elseif(f MATCHES "^-std=|^-fpermissive$")
                list(APPEND cc_flags ${f})
            elseif(f MATCHES "^libc/")
                list(APPEND cc_lib ${PROJECT_SOURCE_DIR}/tools/xcc/${f})
            else()
                list(APPEND cc_srcs ${cc_t}/${f})
            endif()
        endforeach()
        if(cc_lowered)
            set(cc_image ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}.lisp)
            add_custom_command(OUTPUT ${cc_image} ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}.bin
                COMMAND xcc ${cc_flags} --lisp -o ${cc_image} --image ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}.bin
                    ${cc_srcs} ${cc_lib}
                DEPENDS xcc ${cc_srcs} ${cc_lib}
                COMMENT "xcc: tests/xcc ${ARGN} as bitcode"
                VERBATIM)
            list(APPEND cc_images ${cc_image})
            # lowered to C by ctil and run, the words read from their file: the
            # evaluator runs the bitcode at some 20,000 instructions a second,
            # which the library's tests outgrow
            xspe_lower_run(xcc_${name} xcc_${name} ${XSPE_CORE} ${XSPE_CBC}
                ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
                ${cc_image} ${cc_t}/runfile.lisp NO_ECL)
        endif()
        if(cc_native AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
            add_executable(xcc_${name}_cc ${cc_t}/driver.c ${cc_srcs})
            target_compile_options(xcc_${name}_cc PRIVATE -w ${cc_flags})
            if("-fpermissive" IN_LIST cc_flags AND CMAKE_C_COMPILER_ID MATCHES "Clang")
                # Clang has these two of -fpermissive's as errors of their own, which it leaves out by name alone
                target_compile_options(xcc_${name}_cc PRIVATE -Wno-implicit-int -Wno-implicit-function-declaration)
            endif()
            target_link_libraries(xcc_${name}_cc PRIVATE m Threads::Threads)
            # FreeBSD's C library answers some cases another way than glibc and ours: these programs, built with
            # it, have a golden of their own there, with every line. The differences are the library's to
            # choose (errno after a strtol that converts nothing, qsort's order of equal keys, the first digit
            # of %a, the payload of nan(chars), strerror's texts and numbers) but for one of scanf's: its
            # golden holds FreeBSD's bug, so that a fixed FreeBSD shows as a failure. C11 7.21.6.2p9 makes an
            # input item the longest matching sequence; its vfscanf.c cuts a number at 512 characters
            # (BUF 513), so check 7's field of 606 is read as two.
            set(cc_golden ${XSPE_GOLDEN_DIR}/xcc_${name}.out)
            if(CMAKE_SYSTEM_NAME STREQUAL "FreeBSD" AND "${name}" MATCHES "^(libc|printf|strtod|scanf|unistd)$")
                set(cc_golden ${XSPE_GOLDEN_DIR}/xcc_${name}.freebsd.out)
            endif()
            add_test(NAME xcc_${name}_cc
                COMMAND ${CMAKE_COMMAND} -DPROG=$<TARGET_FILE:xcc_${name}_cc>
                    -DEXPECTED=${cc_golden} -P ${cc_t}/native.cmake)
            set_tests_properties(xcc_${name}_cc PROPERTIES LABELS golden)
        endif()
        # in a build of the C bitcode's own machine (XSPE_MACHINE=cbc), a third way: the files with
        # driver.c and the library's start, stdio and system calls as one program (xcc --exe), run by
        # the kit, recompiled
        if(cc_kit AND cc_lowered AND XSPE_MACHINE STREQUAL "cbc" AND TARGET ${XSPE_PREFIX})
            set(cc_kit_lib ${cc_lib})
            foreach(f start.c sys.c malloc.c)
                list(APPEND cc_kit_lib ${PROJECT_SOURCE_DIR}/tools/xcc/libc/${f})
            endforeach()
            list(REMOVE_DUPLICATES cc_kit_lib)
            set(cc_exe ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}.exe)
            add_custom_command(OUTPUT ${cc_exe}
                COMMAND xcc ${cc_flags} --exe ${cc_exe} ${cc_t}/driver.c ${cc_srcs} ${cc_kit_lib}
                DEPENDS xcc ${cc_t}/driver.c ${cc_srcs} ${cc_kit_lib}
                COMMENT "xcc: tests/xcc ${ARGN} with driver.c as a program for the kit"
                VERBATIM)
            list(APPEND cc_images ${cc_exe})
            add_test(NAME xcc_${name}_kit
                COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DIMAGE=${cc_exe}
                    -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_${name}.out -P ${cc_t}/kit.cmake)
            set_tests_properties(xcc_${name}_kit PROPERTIES LABELS golden TIMEOUT 600)
        endif()
        # ahead of time (tools/cbcaot): the kit's program made with --native, its blocks an object that
        # links with the runtime, run as a binary of its own
        if(cc_kit AND TARGET cbcaot)
            set(cc_aot_lib ${cc_lib})
            foreach(f start.c sys.c malloc.c)
                list(APPEND cc_aot_lib ${PROJECT_SOURCE_DIR}/tools/xcc/libc/${f})
            endforeach()
            list(REMOVE_DUPLICATES cc_aot_lib)
            set(cc_aot ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}_aot.exe)
            add_custom_command(OUTPUT ${cc_aot}
                COMMAND xcc ${cc_flags} --native --exe ${cc_aot} ${cc_t}/driver.c ${cc_srcs} ${cc_aot_lib}
                DEPENDS xcc ${cc_t}/driver.c ${cc_srcs} ${cc_aot_lib}
                COMMENT "xcc: tests/xcc ${ARGN} with driver.c as a native program for cbcaot"
                VERBATIM)
            list(APPEND cc_images ${cc_aot})
            add_test(NAME xcc_${name}_aot
                COMMAND ${CMAKE_COMMAND} -DCBCAOT=$<TARGET_FILE:cbcaot> -DRT=$<TARGET_FILE:cbcaot_rt>
                    -DCC=${CMAKE_C_COMPILER} -DIMAGE=${cc_aot} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}_aot
                    -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_${name}.out "-DEXEC_REFUSED=${cc_exec_refused_${name}}"
                    -P ${cc_t}/aot.cmake)
            set_tests_properties(xcc_${name}_aot PROPERTIES LABELS golden TIMEOUT 300)
        endif()
    endmacro()
    # an image the host enters through its thunks (tools/cbcaot): aotlib.c with aothost.c, a resolute whose
    # main calls the image's kit_main, as a kit's C would be
    if(TARGET cbcaot)
        if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
            add_library(xcc_aot_resolute STATIC ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32/win32.c
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c)
            target_include_directories(xcc_aot_resolute PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/win32 ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix
                ${XSPE_GEN_DIR})
        else()
            add_library(xcc_aot_resolute STATIC ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/unix.c
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/media.c ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix/oss.c)
            target_include_directories(xcc_aot_resolute PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common
                ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/unix ${XSPE_GEN_DIR})
        endif()
        target_compile_definitions(xcc_aot_resolute PRIVATE CTIL_PREFIX=${XSPE_PREFIX}
            "CTIL_ENV_PREFIX=\"${xspe_env_prefix}_\"")
        add_test(NAME xcc_aotlib
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DLIB=$<TARGET_FILE:cbcaot_lib> -DRESOLUTE=$<TARGET_FILE:xcc_aot_resolute> -DCC=${CMAKE_C_COMPILER}
                -DSRC=${cc_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_aotlib -DNM=${CMAKE_NM}
                -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_aotlib.out -P ${cc_t}/aotlib.cmake)
        set_tests_properties(xcc_aotlib PROPERTIES LABELS golden TIMEOUT 300)
        # the same with a function of seven integer arguments given to the host, whose call is refused by name
        add_test(NAME xcc_aotlib_noway
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DLIB=$<TARGET_FILE:cbcaot_lib> -DRESOLUTE=$<TARGET_FILE:xcc_aot_resolute> -DCC=${CMAKE_C_COMPILER}
                -DSRC=${cc_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_aotlib_noway -DDEFINE=AOT_NO_WAY -DSTATUS=3
                "-DMATCH=pointer to one word 2\ncbcaot: the host called aot_sum7 at 0x[0-9a-f]+, whose signature [iw]:iiiiiii passes the seventh of its 7 integer arguments on the stack, which no way in reads\n$"
                -P ${cc_t}/aotlib.cmake)
        set_tests_properties(xcc_aotlib_noway PROPERTIES LABELS golden TIMEOUT 300)
        # exceptions of a C++ host through an image of xcc -fexceptions, and forced unwinds in it
        find_program(XSPE_TEST_CXX NAMES c++ g++ clang++)
        if(XSPE_TEST_CXX AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$" AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
            add_test(NAME xcc_eh
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    -DLIB=$<TARGET_FILE:cbcaot_lib> -DRESOLUTE=$<TARGET_FILE:xcc_aot_resolute> -DCXX=${XSPE_TEST_CXX} -DCC=${CMAKE_C_COMPILER}
                    -DSRC=${cc_t} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_eh -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_eh.out
                    -DACCEPT=${XSPE_ACCEPT} -P ${cc_t}/eh.cmake)
            set_tests_properties(xcc_eh PROPERTIES LABELS golden TIMEOUT 600)
        endif()
        # the unix resolute's header built by xcc, its image entered by the resolute's own main: the host's
        # thread-local objects a kit's C reaches, from host threads at once, and a host function that takes
        # and gives structs (resolute.c)
        add_test(NAME xcc_resolute
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DLIB=$<TARGET_FILE:cbcaot_lib> -DRESOLUTE=$<TARGET_FILE:xcc_aot_resolute> -DCC=${CMAKE_C_COMPILER}
                -DSRC=${cc_t} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute -DGEN=${XSPE_GEN_DIR}
                -DPREFIX=${XSPE_PREFIX} -DENV=${xspe_env_prefix}_ -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_resolute
                -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_resolute.out -P ${cc_t}/resolute.cmake)
        set_tests_properties(xcc_resolute PROPERTIES LABELS golden TIMEOUT 300)
        add_test(NAME xcc_runtime_dispatch
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DRT=$<TARGET_FILE:cbcaot_rt> -DLIB=$<TARGET_FILE:cbcaot_lib> -DCC=${CMAKE_C_COMPILER}
                -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_runtime_dispatch
                -P ${cc_t}/runtime_dispatch.cmake)
        set_tests_properties(xcc_runtime_dispatch PROPERTIES TIMEOUT 300)
        if(UNIX AND NOT APPLE)
            add_test(NAME xcc_handler_state
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    -DLIB=$<TARGET_FILE:cbcaot_lib> -DCC=${CMAKE_C_COMPILER} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_handler_state -P ${cc_t}/handler_state.cmake)
            set_tests_properties(xcc_handler_state PROPERTIES TIMEOUT 300)
        endif()
        # programs ahead of time alone, with the library (their memory is the host's, past what the
        # bitcode's own machine and its interpreter have): xcc_<name>_aot against golden/xcc_<name>.out, any
        # further arguments given to xcc
        macro(xcc_aot_only name file)
            set(cc_only_files ${cc_t}/${file})
            foreach(f start.c sys.c malloc.c)
                list(APPEND cc_only_files ${PROJECT_SOURCE_DIR}/tools/xcc/libc/${f})
            endforeach()
            set(cc_only ${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}_aot.exe)
            add_custom_command(OUTPUT ${cc_only}
                COMMAND xcc --native --exe ${cc_only} ${ARGN} ${cc_only_files}
                DEPENDS xcc ${cc_only_files}
                COMMENT "xcc: tests/xcc/${file} as a native program for cbcaot"
                VERBATIM)
            list(APPEND cc_images ${cc_only})
            add_test(NAME xcc_${name}_aot
                COMMAND ${CMAKE_COMMAND} -DCBCAOT=$<TARGET_FILE:cbcaot> -DRT=$<TARGET_FILE:cbcaot_rt>
                    -DCC=${CMAKE_C_COMPILER} -DIMAGE=${cc_only} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_${name}_aot
                    -DEXPECTED=${XSPE_GOLDEN_DIR}/xcc_${name}.out "-DEXEC_REFUSED=${cc_exec_refused_${name}}"
                    -P ${cc_t}/aot.cmake)
            set_tests_properties(xcc_${name}_aot PROPERTIES LABELS golden TIMEOUT 300)
        endmacro()
        # a freed large block's memory goes back to the host (unmap.c reads Linux's /proc), and
        # sparse_load.c checks Linux's mincore on untouched zero pages in initialized data plus fork
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            xcc_aot_only(sparse_load sparse_load.c ${PROJECT_SOURCE_DIR}/tools/xcc/libc/proc.c)
            xcc_aot_only(unmap unmap.c)
        endif()
        # middle-sized blocks taken and freed by the million within the addresses map has
        xcc_aot_only(churn churn.c)
        # floats worked out right before a call of the host, whose functions --exec has no linker to give
        set(cc_exec_refused_host_float significandf significand dremf)
        xcc_aot_only(host_float host_float.c)
        # the allocator's slab table at a small limit
        xcc_aot_only(mallocmax mallocmax.c -DXCC_MALLOC_SLABS=8)
        # freed map ranges coalesce, zero, and recycle past 64 GiB cumulative (#4895)
        xcc_aot_only(map_recycle map_recycle.c)
    endif()
    xcc_program(agg agg.c)
    # __attribute__((cleanup)): every way out of a scope, the build's C compiler the same
    xcc_program(cleanup cleanup.c)
    # old-style definitions: C23 takes `int f();` for f(void), so this one is read as gnu17, with what -fpermissive lets
    xcc_program(knr knr.c -std=gnu17 -fpermissive)
    # GNU C90, in two files
    xcc_program(gnu89 gnu89.c gnu89i.c -std=gnu89 NO_KIT)
    xcc_program(libfn libfn.c)
    xcc_program(builtins builtins.c)
    xcc_program(flt flt.c)
    xcc_program(vararg vararg.c)
    xcc_program(statics statics.c)
    # what cbcaot's aotopt (src/rec/aot.lisp) changes in a block, each answer the C compiler's
    xcc_program(aotopt aotopt.c)
    # per-function extra GPR alias expansion and partial scratch suspension (src/rec/aot.lisp, fpreg.lisp, #964)
    xcc_program(aotecap aotecap.c)
    # 8-bit and 16-bit atomics in 8..16 live-value loops (src/rec/emit{rv64,ppc,a64,x86}.lisp, #5305)
    xcc_program(aotatom aotatom.c)
    # 3-way compare fold (opt.lisp) and specialised clone function symbols (optinl.lisp, lstmt.lisp)
    xcc_program(cmp3way cmp3way.c)
    # SIB constant-store fusion for window st{8,16,32,64}-kv (tools/cbcaot/fpreg.lisp, #3063)
    xcc_program(sibkv sibkv.c)
    # idiom-sym-copy signed-byte sum and narrowed 32-bit copy soundness (tools/cbcaot/idiom.lisp, #5101)
    xcc_program(idnarrow idnarrow.c)
    # AVX 2-wide packed f64 pair dataflow, vunpcklpd/vmovddup elision, and 2-wide reg RMW (fpreg.lisp, #3063)
    xcc_program(fppair fppair.c)
    # Single-block bottom-tested (do-while) loop idioms (tools/cbcaot/idiom.lisp, #3063)
    xcc_program(sumdw sumdw.c)
    # 2-address RMW/copy recolour affinity (recolour.lisp) and bottom-tested loop LICM/IV (opt.lisp, #3063)
    xcc_program(recolaff recolaff.c)
    xcc_program(loopopt loopopt.c)
    # calls lowered in place (lower.c, "inlining"), each answer a call's; the listing without the call
    xcc_program(inline inline.c)
    add_test(NAME xcc_inline_listing
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t} -P ${cc_t}/inline.cmake)
    # offsets taken by the loads and stores, constants folded, masks as zero-extensions (lower.c, addr_off and
    # gen), each answer the C compiler's; the listing with the folded words
    xcc_program(fold fold.c)
    add_test(NAME xcc_fold_listing
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t} -P ${cc_t}/fold.cmake)
    xcc_program(link link_a.c link_b.c)
    # malloc.c and what it needs: qsort merges through allocated storage
    xcc_program(libc libc.c libc/sys.c libc/malloc.c)
    xcc_program(libc_ext libc_ext.c libc/proc.c libc/pthread.c libc/sys.c libc/malloc.c)
    # NO_KIT: its own __xcc_pages stands for libc/sys.c's, which the kit's program holds
    xcc_program(malloc malloc.c libc/malloc.c NO_KIT)
    xcc_program(sys sys.c libc/sys.c libc/malloc.c XCC_ONLY)
    xcc_program(printf printf.c libc/sys.c libc/malloc.c)
    xcc_program(strtod strtod.c libc/strtod.c)
    xcc_program(wchar wchar.c -std=gnu2x libc/strtod.c libc/sys.c libc/malloc.c)
    # <string.h>, the library's own, built into xcc (src/lib/libc): no file of the program names it
    xcc_program(strings strings.c)
    # the rest of the headers declared in src/lib/libc; sys.c for abort and the clocks, malloc.c for qsort
    xcc_program(cstd cstd.c -std=gnu2x libc/sys.c libc/malloc.c)
    xcc_program(scanf scanf.c libc/strtod.c libc/sys.c libc/malloc.c)
    xcc_program(errno errno.c libc/sys.c libc/malloc.c NATIVE_ONLY)
    xcc_program(fork fork.c libc/sys.c libc/malloc.c NATIVE_ONLY)
    xcc_program(unistd unistd.c libc/sys.c libc/malloc.c)
    xcc_program(jmp jmp.c)
    # 1 MiB and 8000 bytes nothing initialises: the image file stays under 64 KiB
    xcc_program(bss bss.c)
    # GNU C that gcc.c-torture showed wrongly lowered, and the host's variadic functions
    xcc_program(c2 c2.c)
    add_test(NAME xcc_c2host
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/c2host -P ${cc_t}/c2host.cmake)
    # calls of the host with --native: hcall and the host table, a second
    # signature refused by name, no host without --native
    add_test(NAME xcc_hostcall
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR} -P ${cc_t}/hostcall.cmake)
    # the cc command line (tools/xcc/README.md, "The cc command line"): -c objects read as one program give the
    # files' words, -E, -std=, -U, -MD, and each flag that xcc does not take yet refused by name
    add_test(NAME xcc_ccline
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
            -DINC=${PROJECT_BINARY_DIR}/tools/xcc/gen
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ccline -P ${cc_t}/ccline.cmake)
    # deep nesting is taken or refused by a stated limit, never a crash
    add_test(NAME xcc_deep
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_deep
            -P ${cc_t}/deep.cmake)
    # 1 MiB host stack (Windows PE default without --stack, or ulimit -s 1024): never compute 0 nesting levels
    if(WIN32)
        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            add_test(NAME xcc_smallstack
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
                    -DPYTHON=${Python3_EXECUTABLE} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_smallstack
                    -P ${cc_t}/smallstack.cmake)
        endif()
    else()
        add_test(NAME xcc_smallstack
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_smallstack -P ${cc_t}/smallstack.cmake)
    endif()
    add_test(NAME xcc_warn
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
            -DGEN=${PROJECT_BINARY_DIR}/tools/xcc/gen -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_warn -P ${cc_t}/warn.cmake)
    # the link (tools/xcc/README.md, "The link"): a program and xcc's C library to the image cbcaot --exec takes,
    # with cbcstub.sh for that cbcaot (xcc_exec runs the real one)
    if(NOT WIN32)
        add_test(NAME xcc_cclink
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSTUB=${cc_t}/cbcstub.sh -DSRC=${PROJECT_SOURCE_DIR}
                -DAR=${CMAKE_AR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cclink -P ${cc_t}/cclink.cmake)
        # -ffreestanding, -nostdlib and the like, and the limits the ABI gives; cbcstub.sh for cbcaot
        add_test(NAME xcc_freest
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSTUB=${cc_t}/cbcstub.sh -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_freest -P ${cc_t}/freest.cmake)
    endif()
    # xcc -o with the real cbcaot (L1): an executable that cbcaot writes, with no linker and no C compiler
    if(TARGET cbcaot)
        if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
            add_test(NAME xcc_fence
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DSRC=${cc_t}/fence.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_fence -P ${cc_t}/fence.cmake)
        endif()
        add_test(NAME xcc_cas128_wait
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/cas128_wait.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cas128_wait -P ${cc_t}/cas128_wait.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            set(cc_consttab_cross)
            if(TARGET cbcaot_a64)
                list(APPEND cc_consttab_cross "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            if(TARGET cbcaot_rv64)
                list(APPEND cc_consttab_cross "-DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>")
            endif()
            add_test(NAME xcc_consttab_lut
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_consttab_cross}
                    -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_consttab_lut
                    -P ${cc_t}/consttab_lut.cmake)
            set(cc_waitprobe_a64)
            if(TARGET cbcaot_a64_runtime)
                set(cc_waitprobe_a64 -DA64=ON)
            endif()
            add_test(NAME xcc_hostos_waitprobe
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCPU=${CMAKE_SYSTEM_PROCESSOR}
                    ${cc_waitprobe_a64} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_hostos_waitprobe -P ${cc_t}/hostos_waitprobe.cmake)
        endif()
        if(NOT WIN32)
            add_test(NAME xcc_dead_gc
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSTUB=${cc_t}/cbcstub.sh
                    -DINC=${PROJECT_SOURCE_DIR}/tools/cbcaot -DSRC=${cc_t}/dead_gc.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_dead_gc -P ${cc_t}/dead_gc.cmake)
        endif()
        set(cc_dwarf_extra)
        if(TARGET cbcaot_a64)
            list(APPEND cc_dwarf_extra "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>" "-DREPO_SRC=${PROJECT_SOURCE_DIR}")
        endif()
        xspe_validation_test(NAME xcc_dwarf TOOLS LLVM_DWARFDUMP READELF LLVM_SYMBOLIZER ADDR2LINE
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/dwarf.c
                ${cc_dwarf_extra} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_dwarf -P ${cc_t}/dwarf.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
            foreach(mode custom own system)
                add_test(NAME xcc_dynelf_${mode}
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER}
                        -DMODE=${mode} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_dynelf_${mode}
                        -P ${cc_t}/dynelf.cmake)
            endforeach()
        endif()
        add_test(NAME xcc_exec
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/exec.c -DSTART=${cc_t}/start.c
                -DDATAPAGE=${cc_t}/datapage.c -DFARBSS=${cc_t}/farbss.c -DPOSIX=${cc_t}/process.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_exec -P ${cc_t}/exec.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            find_package(Python3 COMPONENTS Interpreter QUIET)
            if(Python3_Interpreter_FOUND)
                add_test(NAME xcc_exec_said
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/datapage.c
                        -DPYTHON=${Python3_EXECUTABLE} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_exec_said
                        -P ${cc_t}/execsaid.cmake)
                set_tests_properties(xcc_exec_said PROPERTIES SKIP_REGULAR_EXPRESSION "skipped: this kernel")
            endif()
            set(cc_fpres_cross)
            if(TARGET cbcaot_a64)
                list(APPEND cc_fpres_cross "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            if(TARGET cbcaot_rv64)
                list(APPEND cc_fpres_cross "-DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>")
            endif()
            # a register that is a float in a loop and an integer word's result after it
            set(cc_float_home)
            if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
                list(APPEND cc_float_home -DBASELINE=x86-64)
            endif()
            add_test(NAME xcc_float_home
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_float_home} -DSRC=${cc_t}/float_home.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_float_home -P ${cc_t}/float_home.cmake)
            # random words of the bitcode through cbcaot, against words.py's own evaluation of them, and random programs of
            # floats with host calls and loop idioms, against clang or, without one, the build's C compiler (randrun.py):
            # for the build's processor and for the baseline one (SSE2, two-address float words)
            find_package(Python3 COMPONENTS Interpreter QUIET)
            if(Python3_Interpreter_FOUND AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
                foreach(cpu host baseline)
                    set(cc_words_cpu --march=native)
                    if(cpu STREQUAL "baseline")
                        set(cc_words_cpu --march=x86-64)
                    endif()
                    add_test(NAME xcc_words_${cpu}
                        COMMAND ${Python3_EXECUTABLE} -B ${cc_t}/words.py $<TARGET_FILE:xcc>
                            ${PROJECT_SOURCE_DIR}/tools/xcc/libc $<TARGET_FILE:cbcaot> $<TARGET_FILE:cbcaot_rt>
                            ${CMAKE_C_COMPILER} ${CMAKE_CURRENT_BINARY_DIR}/xcc_words_${cpu} 40 ${cc_words_cpu})
                    add_test(NAME xcc_randfloat_${cpu}
                        COMMAND ${Python3_EXECUTABLE} -B ${cc_t}/randfloat.py $<TARGET_FILE:xcc>
                            ${PROJECT_SOURCE_DIR}/tools/xcc/libc $<TARGET_FILE:cbcaot> $<TARGET_FILE:cbcaot_rt>
                            ${CMAKE_C_COMPILER} ${CMAKE_CURRENT_BINARY_DIR}/xcc_randfloat_${cpu} 1 30 ${cc_words_cpu})
                endforeach()
                # and of small structs and unions, whose code does not depend on the processor
                add_test(NAME xcc_randstruct
                    COMMAND ${Python3_EXECUTABLE} -B ${cc_t}/randstruct.py $<TARGET_FILE:xcc>
                        ${PROJECT_SOURCE_DIR}/tools/xcc/libc $<TARGET_FILE:cbcaot> $<TARGET_FILE:cbcaot_rt>
                        ${CMAKE_C_COMPILER} ${CMAKE_CURRENT_BINARY_DIR}/xcc_randstruct 1 40 --march=native)
            endif()
            add_test(NAME xcc_fp_loop_res
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_fpres_cross}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/fp_loop_res.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_fp_loop_res -P ${cc_t}/fp_loop_res.cmake)
            set(cc_idiom_extra "-DCBCAOT=$<TARGET_FILE:cbcaot>")
            if(TARGET cbcaot_a64)
                list(APPEND cc_idiom_extra "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            if(TARGET cbcaot_rv64)
                list(APPEND cc_idiom_extra "-DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>")
            endif()
            get_filename_component(cc_c_dir "${CMAKE_C_COMPILER}" DIRECTORY)
            find_program(XSPE_LLVM_OBJDUMP NAMES llvm-objdump llvm-objdump-23 HINTS "${cc_c_dir}")
            if(XSPE_LLVM_OBJDUMP)
                list(APPEND cc_idiom_extra "-DOBJDUMP=${XSPE_LLVM_OBJDUMP}")
            endif()
            xspe_validation_test(NAME xcc_idiom_synth TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_idiom_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/idiom_synth.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_idiom_synth -P ${cc_t}/idiom_synth.cmake)
            xspe_validation_test(NAME xcc_idiom_volatile TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_idiom_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/idiom_volatile.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_idiom_volatile -P ${cc_t}/idiom_volatile.cmake)
            xspe_validation_test(NAME xcc_vol_local TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> ${cc_idiom_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/vol_local.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_vol_local -P ${cc_t}/vol_local.cmake)
        endif()
        add_test(NAME xcc_goto_loop
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/goto_loop.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_goto_loop -P ${cc_t}/goto_loop.cmake)
        add_test(NAME xcc_itimer_stat_dir
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/itimer_stat_dir.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_itimer_stat_dir -P ${cc_t}/itimer_stat_dir.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
            set(cc_callargs_extra)
            if(XSPE_LLVM_OBJDUMP)
                list(APPEND cc_callargs_extra "-DOBJDUMP=${XSPE_LLVM_OBJDUMP}")
            endif()
            xspe_validation_test(NAME xcc_callargs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_callargs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/callargs.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_callargs -P ${cc_t}/callargs.cmake)
            if(XSPE_LLVM_OBJDUMP)
                add_test(NAME xcc_chains
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DCC=${CMAKE_C_COMPILER}
                        -DOBJDUMP=${XSPE_LLVM_OBJDUMP} -DPYTHON=${Python3_EXECUTABLE} -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc
                        -DSRC=${cc_t}/chains.c -DCHECK=${cc_t}/chains.py -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_chains
                        -P ${cc_t}/chains.cmake)
                if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
                    set(cc_switches_cross)
                    if(TARGET cbcaot_a64)
                        list(APPEND cc_switches_cross "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
                    endif()
                    add_test(NAME xcc_switches
                        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DCC=${CMAKE_C_COMPILER}
                            -DOBJDUMP=${XSPE_LLVM_OBJDUMP} -DPYTHON=${Python3_EXECUTABLE}
                            -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/switches.c -DCHECK=${cc_t}/switches.py
                            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_switches ${cc_switches_cross} -P ${cc_t}/switches.cmake)
                    add_test(NAME xcc_switchgen
                        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DPYTHON=${Python3_EXECUTABLE}
                            -DGEN=${cc_t}/switchgen.py -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_switchgen -P ${cc_t}/switchgen.cmake)
                endif()
            endif()
            set(cc_callframe_cross)
            if(TARGET cbcaot_a64)
                list(APPEND cc_callframe_cross "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            if(TARGET cbcaot_rv64)
                list(APPEND cc_callframe_cross "-DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>")
            endif()
            add_test(NAME xcc_callframe
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_callframe_cross}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/callframe.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_callframe -P ${cc_t}/callframe.cmake)
            set_tests_properties(xcc_callframe PROPERTIES TIMEOUT 300)
        endif()
        add_test(NAME xcc_kit_subleq
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_kit_subleq -P ${cc_t}/kit_subleq.cmake)
        add_test(NAME xcc_frame
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/frame.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_frame -P ${cc_t}/frame.cmake)
        if(XSPE_LLVM_OBJDUMP AND CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64)$")
            add_test(NAME xcc_coldblocks
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DOBJDUMP=${XSPE_LLVM_OBJDUMP}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/coldblocks.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_coldblocks -P ${cc_t}/coldblocks.cmake)
        endif()
        add_test(NAME xcc_frame_values
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/frame_values.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_frame_values -P ${cc_t}/frame_values.cmake)
        add_test(NAME xcc_tail
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/tail.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_tail -P ${cc_t}/tail.cmake)
        add_test(NAME xcc_constant_saves
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/constant_saves.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_constant_saves -P ${cc_t}/constant_saves.cmake)
        add_test(NAME xcc_noreturn
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc
                -DSRC=${cc_t}/noreturn.c -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_noreturn -P ${cc_t}/noreturn.cmake)
        add_test(NAME xcc_ldsink
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ldsink -P ${cc_t}/ldsink.cmake)
        add_test(NAME xcc_mainret
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/mainret.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_mainret -P ${cc_t}/mainret.cmake)
        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            add_test(NAME xcc_randprog
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER}
                    -DPYTHON=${Python3_EXECUTABLE} -DGEN=${cc_t}/randprog.py
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_randprog -P ${cc_t}/randprog.cmake)
        endif()
        add_test(NAME xcc_local_color
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/local_color.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_local_color -P ${cc_t}/local_color.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64)$")
            set(cc_cost_extra)
            if(XSPE_LLVM_OBJDUMP)
                list(APPEND cc_cost_extra "-DOBJDUMP=${XSPE_LLVM_OBJDUMP}")
            endif()
            xspe_validation_test(NAME xcc_native_cost TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_cost_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/native_cost.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_native_cost -P ${cc_t}/native_cost.cmake)
        endif()
        add_test(NAME xcc_range
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/range.c
                -DFRAME=${cc_t}/range_frame.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_range -P ${cc_t}/range.cmake)
        add_test(NAME xcc_switch
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/switch.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_switch -P ${cc_t}/switch.cmake)
        add_test(NAME xcc_thread
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/thread.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_thread -P ${cc_t}/thread.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64)$")
            set(cc_regs_extra)
            if(XSPE_LLVM_OBJDUMP)
                list(APPEND cc_regs_extra "-DOBJDUMP=${XSPE_LLVM_OBJDUMP}")
            endif()
            xspe_validation_test(NAME xcc_native_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DSRC=${cc_t}/native_regs.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_native_regs -P ${cc_t}/native_regs.cmake)
            xspe_validation_test(NAME xcc_aotecap_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DDRIVER=${cc_t}/driver.c -DSRC=${cc_t}/aotecap.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_aotecap_regs -P ${cc_t}/aotecap.cmake)
            xspe_validation_test(NAME xcc_sibkv_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DDRIVER=${cc_t}/driver.c -DSRC=${cc_t}/sibkv.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_sibkv_regs -P ${cc_t}/sibkv.cmake)
            xspe_validation_test(NAME xcc_fppair_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DDRIVER=${cc_t}/driver.c -DSRC=${cc_t}/fppair.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_fppair_regs -P ${cc_t}/fppair.cmake)
            xspe_validation_test(NAME xcc_sumdw_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DDRIVER=${cc_t}/driver.c -DSRC=${cc_t}/sumdw.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_sumdw_regs -P ${cc_t}/sumdw.cmake)
            xspe_validation_test(NAME xcc_recolaff_regs TOOLS OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> ${cc_regs_extra}
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc -DDRIVER=${cc_t}/driver.c -DSRC=${cc_t}/recolaff.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_recolaff_regs -P ${cc_t}/recolaff.cmake)
        endif()
        add_test(NAME xcc_opt
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER}
                -DSRC=${cc_t}/opt.c -DSMALL=${cc_t}/small.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_opt -P ${cc_t}/opt.cmake)
        add_test(NAME xcc_ir_inline_sqrt
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc
                -DSRC=${cc_t}/ir_inline_sqrt.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ir_inline_sqrt -P ${cc_t}/ir_inline_sqrt.cmake)
        add_test(NAME xcc_ir_inline_xunit
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                -DINC=${PROJECT_SOURCE_DIR}/tools/cbcaot
                -DSRC_A=${cc_t}/ir_inline_xunit_a.c -DSRC_B=${cc_t}/ir_inline_xunit_b.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ir_inline_xunit -P ${cc_t}/ir_inline_xunit.cmake)
        add_test(NAME xcc_cmp3way_ir
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/cmp3way.c -P ${cc_t}/cmp3way.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            find_package(Python3 COMPONENTS Interpreter QUIET)
            if(Python3_Interpreter_FOUND)
                set(cc_p1_r3_a64)
                if(TARGET cbcaot_a64)
                    list(APPEND cc_p1_r3_a64 "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
                endif()
                add_test(NAME xcc_p1_r3_standalone
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                        ${cc_p1_r3_a64} -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc
                        -DSRC=${cc_t}/p1_r3_standalone.c -DPYTHON=${Python3_EXECUTABLE}
                        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_p1_r3_standalone -P ${cc_t}/p1_r3_standalone.cmake)
            endif()
            set(cc_divwidths_a64)
            if(TARGET cbcaot_a64 AND XSPE_XCC_A64_RUN)
                list(APPEND cc_divwidths_a64 "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>" "-DRUN=${XSPE_XCC_A64_RUN}"
                    -DLIBC=${PROJECT_SOURCE_DIR}/tools/xcc/libc)
            endif()
            add_test(NAME xcc_divwidths
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/divwidths.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_divwidths ${cc_divwidths_a64} -P ${cc_t}/divwidths.cmake)
            add_test(NAME xcc_qsort_malloc
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/qsort_malloc.c
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_qsort_malloc -P ${cc_t}/qsort_malloc.cmake)
            add_test(NAME xcc_r2_cbcaot_lib
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                    -DCBCAOT_LIB_C=${PROJECT_BINARY_DIR}/tools/cbcaot/cbcaot_lib.c
                    -DCBCAOT_RT_C=${PROJECT_BINARY_DIR}/tools/cbcaot/cbcaot_rt.c
                    -DGEN=${XSPE_GEN_DIR} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_r2_cbcaot_lib -P ${cc_t}/r2_cbcaot_lib.cmake)
            if(TARGET cbcaot_lib)
                add_test(NAME xcc_page16k
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                        -DLIB=$<TARGET_FILE:cbcaot_lib> -DCC=${CMAKE_C_COMPILER}
                        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_page16k -P ${cc_t}/page16k.cmake)
            endif()
            if(Python3_Interpreter_FOUND)
                add_test(NAME xcc_runtime_above_image
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                        -DSRC=${cc_t}/runtime_above_image.c -DPYTHON=${Python3_EXECUTABLE}
                        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_runtime_above_image
                        -P ${cc_t}/runtime_above_image.cmake)
            endif()
            add_test(NAME xcc_start_dispatch
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/start_dispatch.c
                    -DINC=${PROJECT_SOURCE_DIR}/tools/cbcaot
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_start_dispatch -P ${cc_t}/start_dispatch.cmake)
            add_test(NAME xcc_stream_lex
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_stream_lex -P ${cc_t}/stream_lex.cmake)
        endif()
        add_test(NAME xcc_realpath
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCC=${CMAKE_C_COMPILER} -DSRC=${cc_t}/realpath.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_realpath -P ${cc_t}/realpath.cmake)
        add_test(NAME xcc_sys_ext
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/sys_ext.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_sys_ext -P ${cc_t}/sys_ext.cmake)
        add_test(NAME xcc_sysctl
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
                -DRUN_HOST=ON -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_sysctl -P ${cc_t}/sysctl.cmake)
        add_test(NAME xcc_threads_sockets
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/threads_sockets.c
                -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_threads_sockets -P ${cc_t}/threads_sockets.cmake)
        add_test(NAME xcc_tls_align
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/tls_align.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_tls_align -P ${cc_t}/tls_align.cmake)
        add_test(NAME xcc_rlimit_cpuid
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/rlimit_cpuid.c
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_rlimit_cpuid -P ${cc_t}/rlimit_cpuid.cmake)
        add_test(NAME xcc_weak
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_weak -P ${cc_t}/weak.cmake)
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            find_package(Python3 COMPONENTS Interpreter QUIET)
            if(Python3_Interpreter_FOUND)
                add_test(NAME xcc_x1_nostdlib
                    COMMAND ${CMAKE_COMMAND} -DRUNTIME=$<TARGET_FILE:cbcaot_exe>
                        -DPYTHON=${Python3_EXECUTABLE} -P ${cc_t}/x1_nostdlib.cmake)
            endif()
        endif()

        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            add_test(NAME xcc_link_deps
                COMMAND ${Python3_EXECUTABLE} ${cc_t}/linkdeps.py ${CMAKE_CTEST_COMMAND} ${PROJECT_BINARY_DIR})
        endif()

        # These drivers link with xcc's sibling cbcaot without passing its path to CTest.
        foreach(name IN ITEMS
                c2host cas128_wait ccline constant_saves divwidths dwarf dynelf_custom dynelf_own dynelf_system exec
                exec_said float_home fp_loop_res frame frame_values goto_loop hostos_waitprobe ir_inline_sqrt
                itimer_stat_dir ldsink local_color mainret noreturn opt qsort_malloc randprog range realpath
                runtime_above_image stream_lex switch switchgen sys_ext sysctl tail thread tls_align weak)
            if(TEST xcc_${name})
                set_property(TEST xcc_${name} APPEND PROPERTY LABELS build:cbcaot)
            endif()
        endforeach()
    endif()
    # the same for AArch64 (cbcaot_a64 and its runtime, XSPE_XCC_A64_CC: N3, N6): the executable and its headers
    # here; with XSPE_XCC_A64_RUN, a command that runs an AArch64 executable with its arguments
    # (tests/xcc/a64run-adb.sh SERIAL, qemu-aarch64), its run, the start's, the data page's, the large .bss's, and
    # where the command's programs see this machine's files (not adb's), the calls of a process (as xcc_exec's)
    set(XSPE_XCC_A64_RUN "" CACHE STRING
        "a command that runs an AArch64 executable of xcc's (tests/xcc/a64run-adb.sh SERIAL, qemu-aarch64): xcc_a64_exec")
    if(TARGET cbcaot_a64_runtime)
        add_test(NAME xcc_a64_exehead
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/exec.c -DXCC_TARGET=aarch64-aapcs
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_a64_exehead -P ${cc_t}/exec.cmake)
        if(XSPE_XCC_A64_RUN)
            separate_arguments(cc_a64_run UNIX_COMMAND "${XSPE_XCC_A64_RUN}")
            set(cc_a64_posix)
            if(NOT XSPE_XCC_A64_RUN MATCHES "adb")
                set(cc_a64_posix -DPOSIX=${cc_t}/process.c)
            endif()
            add_test(NAME xcc_a64_exec
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${cc_t}/exec.c -DSTART=${cc_t}/start.c
                    -DDATAPAGE=${cc_t}/datapage.c -DFARBSS=${cc_t}/farbss.c -DXCC_TARGET=aarch64-aapcs "-DRUN=${cc_a64_run}"
                    ${cc_a64_posix} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_a64_exec
                    -P ${cc_t}/exec.cmake)
            set_tests_properties(xcc_a64_exec PROPERTIES RUN_SERIAL ON)
        endif()
    endif()
    if(TARGET cbcaot_a64)
        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            set(cc_a64_shared_args)
            if(TARGET cbcaot)
                list(APPEND cc_a64_shared_args "-DCBCAOT=$<TARGET_FILE:cbcaot>")
            endif()
            if(TARGET cbcaot_lib_a64)
                list(APPEND cc_a64_shared_args "-DLIBRT=$<TARGET_FILE:cbcaot_lib_a64>" ${XSPE_CC_ARG})
            endif()
            add_test(NAME xcc_a64_shared
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>
                    ${cc_a64_shared_args} -DPYTHON=${Python3_EXECUTABLE} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_a64_shared -P ${cc_t}/a64shared.cmake)
            # its loads and stores are the host's, not calls of the interpreter's step
            add_test(NAME xcc_a64_native
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>
                    -DPYTHON=${Python3_EXECUTABLE} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_a64_native -P ${cc_t}/a64native.cmake)
        endif()
        if(XSPE_PLATFORM STREQUAL "unix" AND NOT WIN32)
            add_test(NAME cbcaot_a64_veneer
                COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DPREFIX=${XSPE_PREFIX}
                    ${XSPE_CC_ARG} -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/cbcaot_a64_veneer
                    "-DINPUT=${XSPE_CORE};${PROJECT_SOURCE_DIR}/src/lib/package.lisp;${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp;${PROJECT_SOURCE_DIR}/src/run/package.lisp;${PROJECT_SOURCE_DIR}/src/run/hosts.lisp;${PROJECT_SOURCE_DIR}/src/rec/elfout.lisp;${PROJECT_SOURCE_DIR}/src/rec/elfexe.lisp;${PROJECT_SOURCE_DIR}/tools/cbcaot/elfso.lisp;${cc_t}/a64veneer.lisp"
                    -P ${cc_t}/a64veneer.cmake)
        endif()
    endif()
    if(TARGET cbcaot AND TARGET cbcaot_a64)
        add_test(NAME xcc_cross_obj
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64> -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cross_obj -P ${cc_t}/cross_obj.cmake)
        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            get_filename_component(cc_clang_dir "${CMAKE_C_COMPILER}" DIRECTORY)
            find_program(cc_llvm_objdump NAMES llvm-objdump HINTS "${cc_clang_dir}")
            find_program(cc_llvm_readobj NAMES llvm-readobj HINTS "${cc_clang_dir}")
            set(cc_macho_args)
            if(TARGET cbcaot_rv64)
                list(APPEND cc_macho_args "-DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>")
            endif()
            if(cc_llvm_objdump)
                list(APPEND cc_macho_args "-DOBJDUMP=${cc_llvm_objdump}")
            endif()
            if(cc_llvm_readobj)
                list(APPEND cc_macho_args "-DREADOBJ=${cc_llvm_readobj}")
            endif()
            if(NOT WIN32)
                list(APPEND cc_macho_args "-DSTUB=${cc_t}/cbcstub.sh")
            endif()
            xspe_validation_test(NAME xcc_macho TOOLS OBJDUMP READOBJ
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    -DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64> ${cc_macho_args} -DPYTHON=${Python3_EXECUTABLE}
                    -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_macho
                    -P ${cc_t}/macho.cmake)
        endif()
    endif()
    if(TARGET cbcaot)
        find_package(Python3 COMPONENTS Interpreter QUIET)
        if(Python3_Interpreter_FOUND)
            if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
                add_test(NAME xcc_bss_align COMMAND ${Python3_EXECUTABLE} -B ${cc_t}/bssalign.py ${cc_t}/bssalign.c
                    $<TARGET_FILE:xcc> $<TARGET_FILE:xcc_nodirs> $<TARGET_FILE:cbcaot>
                    ${CMAKE_CURRENT_BINARY_DIR}/xcc_bss_align)
            endif()
            set(cc_dosexe_args)
            if(TARGET cbcaot_a64)
                list(APPEND cc_dosexe_args "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            xspe_validation_test(NAME xcc_dosexe TOOLS LLVM_READOBJ LLVM_OBJDUMP
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    ${cc_dosexe_args} -DPYTHON=${Python3_EXECUTABLE} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_dosexe -P ${cc_t}/dosexe.cmake)
            set(cc_pe_exec_args "-DPIN=${win_pin}")
            if(TARGET cbcaot_a64)
                list(APPEND cc_pe_exec_args "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
            endif()
            if(TARGET cbcaot_win64_runtime)
                list(APPEND cc_pe_exec_args "-DWIN64_RT=${PROJECT_BINARY_DIR}/tools/cbcaot/cbcaot_exe_win64.exe")
            endif()
            if(TARGET cbcaot_winarm64_runtime)
                list(APPEND cc_pe_exec_args "-DWINARM64_RT=${PROJECT_BINARY_DIR}/tools/cbcaot/cbcaot_exe_winarm64.exe")
            endif()
            if(NOT WIN32)
                list(APPEND cc_pe_exec_args "-DSTUB=${cc_t}/cbcstub.sh")
            endif()
            xspe_validation_test(NAME xcc_pe_exec TOOLS LLVM_READOBJ LLD_LINK
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    ${cc_pe_exec_args} -DPYTHON=${Python3_EXECUTABLE} -DCC=${CMAKE_C_COMPILER}
                    -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_pe_exec
                    -P ${cc_t}/peexec.cmake)
            add_test(NAME xcc_min_base
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                    -DPYTHON=${Python3_EXECUTABLE} -DSRC=${PROJECT_SOURCE_DIR}
                    -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_min_base
                    -P ${cc_t}/minbase.cmake)
            if(WIN32)
                set_tests_properties(xcc_pe_exec PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: native PE ABI")
                add_test(NAME xcc_pe_runtime_above_image
                    COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc>
                        -DSRC=${cc_t}/pe_runtime_above_image.c -DPYTHON=${Python3_EXECUTABLE}
                        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_pe_runtime_above_image
                        -P ${cc_t}/pe_runtime_above_image.cmake)
            endif()
            if((WIN32 OR CMAKE_SYSTEM_NAME STREQUAL "Linux") AND TARGET ctil AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
                set(win_driver xcc)
                if(NOT WIN32)
                    set(win_driver xcc_nodirs)
                endif()
                function(xcc_winlink_test test script)
                    add_test(NAME ${test} COMMAND ${CMAKE_COMMAND}
                        -DXCC=$<TARGET_FILE:${win_driver}> ${cc_pe_exec_args} -DCBCAOT=$<TARGET_FILE:cbcaot>
                        -DPYTHON=${Python3_EXECUTABLE} ${ARGN}
                        -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${test}
                        -P ${cc_t}/${script})
                    add_test(NAME ${test}_live COMMAND ${CMAKE_COMMAND} -DLIVE=ON
                        -DPYTHON=${Python3_EXECUTABLE} ${ARGN}
                        -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${test}
                        -P ${cc_t}/${script})
                    set_tests_properties(${test} PROPERTIES FIXTURES_SETUP ${test})
                    set_tests_properties(${test}_live PROPERTIES FIXTURES_REQUIRED ${test})
                    set_tests_properties(${test} ${test}_live PROPERTIES TIMEOUT 300 SKIP_REGULAR_EXPRESSION "SKIP:")
                endfunction()
                xcc_winlink_test(xcc_kit_a2600 kit_a2600_win64.cmake
                    -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCC=${CMAKE_C_COMPILER})
                if(TARGET ctil1)
                    xcc_winlink_test(xcc_ctil_win64 ctil_win64.cmake
                        "-DCTIL_SRCS=$<TARGET_PROPERTY:ctil_objs,SOURCES>"
                        -DCTIL1=$<TARGET_FILE:ctil1> -DCTIL_BIN=${PROJECT_BINARY_DIR}/tools/ctil)
                endif()
            endif()
        endif()
    endif()
    if(TARGET cbcaot_rv64)
        add_test(NAME xcc_rv64_obj
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT_RV64=$<TARGET_FILE:cbcaot_rv64>
                -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_rv64_obj
                -P ${cc_t}/rv64obj.cmake)
    endif()
    if(TARGET cbcaot_ppc64)
        add_test(NAME xcc_ppc64_obj
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT_PPC64=$<TARGET_FILE:cbcaot_ppc64>
                -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ppc64_obj
                -P ${cc_t}/ppc64obj.cmake)
    endif()
    foreach(_arch_spec
            "cbcaot_i386|i386|i386-sysv|7f454c460101|0100|0300"
            "cbcaot_a32|a32|arm-aapcs|7f454c460101|0100|2800"
            "cbcaot_mips|mips|mipsel-o32|7f454c460101|0100|0800"
            "cbcaot_sh|sh|sh-elf|7f454c460101|0100|2a00"
            "cbcaot_ppc32|ppc32||7f454c460102|0001|0014"
            "cbcaot_m68k|m68k||7f454c460102|0001|0004")
        string(REPLACE "|" ";" _p "${_arch_spec}")
        list(GET _p 0 _t)
        list(GET _p 1 _h)
        list(GET _p 2 _xt)
        list(GET _p 3 _id)
        list(GET _p 4 _et)
        list(GET _p 5 _em)
        if(TARGET ${_t})
            set(_no_atomics OFF)
            if(NOT _h STREQUAL "i386")
                set(_no_atomics ON)
            endif()
            add_test(NAME xcc_${_h}_obj
                COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:${_t}>
                    -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_${_h}_obj
                    -DXCC_TARGET=${_xt} -DIDENT=${_id} -DETYPE=${_et} -DEMACHINE=${_em}
                    -DNO_ATOMICS=${_no_atomics} -P ${cc_t}/archobj.cmake)
        endif()
    endforeach()
    # xcc with no system C compiler (nocc.cmake): a dist's xcc (no XCC_LIBC_DIR, no XCC_CBCAOT) shares xcc_objs
    # with xcc, links xcc_paths.c with empty paths, links with the library and cbcaot beside it, and answers
    # cmake/hostcpu.cmake as hostcpu.c does
    if(TARGET cbcaot AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
        add_executable(xcc_nodirs $<TARGET_OBJECTS:xcc_objs> ${PROJECT_SOURCE_DIR}/tools/xcc/xcc_paths.c)
        set_target_properties(xcc_nodirs PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
        target_compile_options(xcc_nodirs PRIVATE -Wall -Wextra)
        target_compile_definitions(xcc_nodirs PRIVATE CTIL_PREFIX=xcc "CTIL_ENV_PREFIX=\"XCC_\"")
        target_include_directories(xcc_nodirs PRIVATE ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common)
        target_link_libraries(xcc_nodirs PRIVATE m Threads::Threads)
        add_test(NAME xcc_nocc
            COMMAND ${CMAKE_COMMAND} -DNODIRS=$<TARGET_FILE:xcc_nodirs> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DRUNTIME=$<TARGET_FILE:cbcaot_exe> -DCC=${CMAKE_C_COMPILER} -DCPU=${CMAKE_SYSTEM_PROCESSOR}
                -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_nocc -P ${cc_t}/nocc.cmake)
        set_tests_properties(xcc_nocc PROPERTIES TIMEOUT 900)
    endif()
    # -march, -mtune, -mcpu, -m32 and -m64 (tools/xcc/README.md, "The CPU of the link"): each level's macros, the
    # queries of cmake/hostcpu.cmake, and the CPU that the link gives cbcaot
    if(NOT WIN32)
        add_test(NAME xcc_march
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSTUB=${cc_t}/cbcstub.sh -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_march -P ${cc_t}/march.cmake)
    endif()
    # C7: cbcaot --march, --features and --mtune lowering, runtime feature gating and baseline cbcaot_exe
    if(TARGET cbcaot AND TARGET cbcaot_exe)
        set(cc_c7_args)
        if(TARGET cbcaot_a64)
            list(APPEND cc_c7_args "-DCBCAOT_A64=$<TARGET_FILE:cbcaot_a64>")
        endif()
        if(CMAKE_OBJDUMP)
            list(APPEND cc_c7_args "-DOBJDUMP=${CMAKE_OBJDUMP}")
        endif()
        xspe_validation_test(NAME xcc_c7_march TOOLS OBJDUMP
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
                -DRUNTIME=$<TARGET_FILE:cbcaot_exe> ${cc_c7_args} -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_c7_march -P ${cc_t}/c7march.cmake)
    endif()
    # Q1: /proc/cpuinfo fallback when host-cpuid-ok is 0 (simulated with --set xcc-no-cpuid=1)
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
        add_test(NAME xcc_proccpu
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DXCC=$<TARGET_FILE:xcc>
                -DCC=${CMAKE_C_COMPILER} -DSRC=${PROJECT_SOURCE_DIR}
                -DGEN=${PROJECT_BINARY_DIR}/tools/xcc/gen
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_proccpu -P ${cc_t}/proccpu.cmake)
    endif()
    # cmake/xcc.cmake, the compiler module (tools/xcc/README.md, "CMake"): a small project configured with xcc as
    # its C compiler and built by Ninja into xcc's objects
    find_program(xspe_cc_ninja ninja)
    add_test(NAME xcc_ar
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSTUB=${cc_t}/cbcstub.sh -DSRC=${PROJECT_SOURCE_DIR}
            -DAR=${CMAKE_AR} -DNINJA=${xspe_cc_ninja} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_ar -P ${cc_t}/ar.cmake)
    if(xspe_cc_ninja AND NOT WIN32)
        add_test(NAME xcc_cmake
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cmake -DNINJA=${xspe_cc_ninja} -P ${cc_t}/cmkxcc.cmake)
    endif()
    add_test(NAME xcc_bss_size
        COMMAND ${CMAKE_COMMAND} -DIMAGE=${CMAKE_CURRENT_BINARY_DIR}/xcc_bss.bin -DMAX=65536 -P ${cc_t}/imagesize.cmake)
    xcc_program(math math.c)
    # <math.h> and its kin from src/lib/libc alone, against correctly rounded values: no host's C library has all of
    # C23's, or rounds them so
    xcc_program(cmath cmath.c XCC_ONLY)
    # stage 3 of #214, in a build of the C bitcode's machine: ctil's C and the
    # library built by xcc, run by the kit, lower lower_cbc's files to the C
    # the ctil of the build's C compiler writes, byte for byte
    if(XSPE_MACHINE STREQUAL "cbc" AND TARGET ${XSPE_PREFIX})
        file(GLOB cc_ctil_srcs ${PROJECT_SOURCE_DIR}/tools/btil/src/*.c)
        list(SORT cc_ctil_srcs)
        set(cc_ctil_lib)
        # proc.c and scanf.c: btil's prof.c (--profile) sets its timer with sigaction and reads its samples with sscanf
        foreach(f start.c sys.c malloc.c strtod.c proc.c)
            list(APPEND cc_ctil_lib ${PROJECT_SOURCE_DIR}/tools/xcc/libc/${f})
        endforeach()
        set(cc_ctil_exe ${CMAKE_CURRENT_BINARY_DIR}/xcc_ctil.exe)
        set(cc_lisp_dir ${PROJECT_SOURCE_DIR}/tools/ctil/lisp)
        add_custom_command(OUTPUT ${cc_ctil_exe}
            COMMAND xcc --exe ${cc_ctil_exe} "-DCTIL_PRELUDE=\"${cc_lisp_dir}/prelude.lisp\""
                "-DCTIL_CLSYMS=\"${cc_lisp_dir}/clsyms.lisp\"" ${cc_ctil_srcs} ${cc_ctil_lib}
            DEPENDS xcc ${cc_ctil_srcs} ${cc_ctil_lib}
            WORKING_DIRECTORY ${PROJECT_SOURCE_DIR}/tools/btil/src
            COMMENT "xcc: tools/btil/src with the library, a program for the kit (stage 3)"
            VERBATIM)
        list(APPEND cc_images ${cc_ctil_exe})
        add_test(NAME xcc_stage3
            COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/xcc_stage3.rsp -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DEXE=${cc_ctil_exe} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/stage3
                "-DINPUT=${XSPE_CORE};${XSPE_CBC};${PROJECT_SOURCE_DIR}/tests/isa/cbc/prog.lisp" -P ${cc_t}/stage3.cmake)
        set_tests_properties(xcc_stage3 PROPERTIES TIMEOUT 1800)
        # an image with a host table: refused by the kit, which calls no host
        add_test(NAME xcc_kithost
            COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DXCC=$<TARGET_FILE:xcc>
                -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR} -P ${cc_t}/kithost.cmake)
    endif()
    # xcc builds ctil (#967): the ctil target's own C by xcc -o, with xcc's library and no system cc or linker (L1,
    # B3 to B9), into a binary that lowers this tree's machine to the kit.c the build's ctil wrote, byte for byte.
    # With __unix__: the worker processes and the run cache are the unix path (#967 item 8)
    if(CMAKE_OSX_ARCHITECTURES MATCHES "^(arm64|aarch64)$"
       OR (NOT CMAKE_OSX_ARCHITECTURES AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64|ARM64)$"))
        set(cc_ctil_aot_cbcaot cbcaot_a64)
    else()
        set(cc_ctil_aot_cbcaot cbcaot)
    endif()
    if(TARGET ${cc_ctil_aot_cbcaot} AND TARGET ctil_objs AND kit_c)
        get_target_property(cc_ctil_objs ctil_objs SOURCES)
        get_target_property(cc_ctil_engines ctil_engines3 SOURCES)
        # the engines' include directories (tools/btil/src and the resolutes' common headers) serve every file
        get_target_property(cc_ctil_incs ctil_engines3 INCLUDE_DIRECTORIES)
        set(cc_ctil_aot_srcs)
        foreach(f ${cc_ctil_objs} ${cc_ctil_engines} ${PROJECT_SOURCE_DIR}/tools/btil/src/paths.c)
            if(f MATCHES "\\.c$")
                if(NOT IS_ABSOLUTE ${f})
                    set(f ${PROJECT_SOURCE_DIR}/tools/ctil/${f})
                endif()
                list(APPEND cc_ctil_aot_srcs ${f})
            endif()
        endforeach()
        file(GLOB cc_ctil_aot_lib ${PROJECT_SOURCE_DIR}/tools/xcc/libc/*.c)
        # On Linux (static-PIE) and Windows (PE32+ base relocation table), cbcaot slides its runtime above the image
        # whatever its size, so xcc_ctil_aot keeps the full default CTIL_MAX_CONS (tools/btil/src/config.h). Other
        # hosts still link cbcaot_exe at fixed 0x70000000, where default CTIL_MAX_CONS=(3u<<24) reaches ~0x72EBA000,
        # so keep the halved cons cap there.
        set(cc_ctil_aot_defs "CTIL_PRELUDE=\"${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp\""
            "CTIL_CLSYMS=\"${PROJECT_SOURCE_DIR}/tools/ctil/lisp/clsyms.lisp\""
            CTIL_HAVE_ID)
        if(NOT WIN32 AND NOT CMAKE_SYSTEM_NAME STREQUAL "Linux")
            list(APPEND cc_ctil_aot_defs "CTIL_MAX_CONS=25165824")
        endif()
        # the identity of ctil's sources, the build's ctil's own: what a kit.c says of its translator has it in it
        get_target_property(cc_ctil_bin ctil_objs BINARY_DIR)
        list(APPEND cc_ctil_incs ${cc_ctil_bin})
        if(NOT CMAKE_BUILD_TYPE STREQUAL "Debug")
            list(APPEND cc_ctil_aot_defs NDEBUG)
        endif()
        # what the build's C compiler defines on a unix host, xcc does not: ctil's worker processes and run cache,
        # and on Linux the workers' end with ctil
        if(UNIX)
            list(APPEND cc_ctil_aot_defs __unix__)
        endif()
        if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
            list(APPEND cc_ctil_aot_defs __linux__)
        endif()
        set(cc_ctil_aot ${CMAKE_CURRENT_BINARY_DIR}/xcc_ctil_aot)
        add_custom_command(OUTPUT ${cc_ctil_aot}
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> "-DDEFS=${cc_ctil_aot_defs}"
                "-DINCS=${cc_ctil_incs}" "-DSRCS=${cc_ctil_aot_srcs}" -DOUT=${cc_ctil_aot} -P ${cc_t}/ctilaot.cmake
            DEPENDS xcc ${cc_ctil_aot_cbcaot} ctil ${cc_ctil_bin}/ctilid.h ${cc_ctil_aot_srcs} ${cc_ctil_aot_lib} ${cc_t}/ctilaot.cmake
            COMMENT "xcc: ctil's C by xcc -o, with xcc's library and no system cc"
            VERBATIM)
        list(APPEND cc_images ${cc_ctil_aot})
        # a run cache of its own (ctilkit.cmake), none of the build's (-DRUN_CACHE=OFF)
        add_test(NAME xcc_ctil_kit
            COMMAND ${CMAKE_COMMAND} -DCTIL=${cc_ctil_aot} -DRUN_CACHE=OFF -DKITC=${kit_c} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/ctil_kit
                -DSEARCH=${xspe_search_cache} -DWORKERS=${XSPE_CTIL_WORKERS}
                "-DARGS=-R;${xspe_resolutes};--prefix;${XSPE_PREFIX};${kit_lisp};${XSPE_MAIN}"
                -P ${cc_t}/ctilkit.cmake)
        # ctil by xcc is slow yet (#967 item 4): ten times clang's on the ps1 kit, its search cache warm or not
        set_tests_properties(xcc_ctil_kit PROPERTIES TIMEOUT 14400)
        # its workers end with it when it is killed (tools/btil/src/worker.c), as clang's ctil's (core_workkill)
        if(UNIX)
            add_test(NAME xcc_ctil_workkill
                COMMAND sh ${PROJECT_SOURCE_DIR}/tests/core/workkill.sh ${cc_ctil_aot} ${XSPE_CORE}
                    ${PROJECT_SOURCE_DIR}/tests/core/workkill.lisp)
            set_tests_properties(xcc_ctil_workkill PROPERTIES TIMEOUT 120)
        endif()
    endif()
    # #4395: generated xcc C files and cbcaot*.c hold neither the source tree path nor the build folder path
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        if(XSPE_XCC_GEN_FILES)
            set(cc_nopaths_files ${XSPE_XCC_GEN_FILES})
        else()
            set(cc_nopaths_files "${PROJECT_BINARY_DIR}/tools/xcc/xcc.c")
        endif()
        set(cc_nopaths_labels "build:xcc")
        foreach(t cbcaot cbcaot_a64 cbcaot_rv64 cbcaot_rt cbcaot_lib)
            if(TARGET ${t})
                list(APPEND cc_nopaths_files "${PROJECT_BINARY_DIR}/tools/cbcaot/${t}.c")
                list(APPEND cc_nopaths_labels "build:${t}")
            endif()
        endforeach()
        add_test(NAME xcc_cbcaot_no_paths
            COMMAND ${CMAKE_COMMAND} -DPYTHON=${Python3_EXECUTABLE}
                -DSOURCE_DIR=${PROJECT_SOURCE_DIR} -DBUILD_DIR=${PROJECT_BINARY_DIR}
                "-DFILES=${cc_nopaths_files}" -P ${cc_t}/nopaths.cmake)
        set_tests_properties(xcc_cbcaot_no_paths PROPERTIES LABELS "${cc_nopaths_labels}")
    endif()
    add_custom_target(xcc_run_images ALL DEPENDS ${cc_images})
endif()
# GCC's torture tests (XSPE_GCC_TORTURE)
include(${CMAKE_CURRENT_LIST_DIR}/torture-tests.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/kitc.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/kitcc.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/waitgen.cmake)
# the EBNF parser generator of xcc's front ends (tools/xcc/ebnf), which needs only ctil: small grammars run in
# the evaluator with what it refuses (xcc_ebnf), and lowered to C and run (lower_ebnf)
set(xcc_ebnf_lisp ${PROJECT_SOURCE_DIR}/src/core/package.lisp ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/bits.lisp ${PROJECT_SOURCE_DIR}/src/core/host.lisp
    ${PROJECT_SOURCE_DIR}/src/core/console.lisp ${PROJECT_SOURCE_DIR}/tools/xcc/ebnf/package.lisp
    ${PROJECT_SOURCE_DIR}/tools/xcc/ebnf/read.lisp ${PROJECT_SOURCE_DIR}/tools/xcc/ebnf/first.lisp
    ${PROJECT_SOURCE_DIR}/tools/xcc/ebnf/emit.lisp)
# the shared IR (tools/xcc/ir.md): its declarations load alone; a constant operand outside its class stops the
# build; the C front end emits words through it alone
set(xcc_ir_lisp ${PROJECT_SOURCE_DIR}/src/core/package.lisp ${PROJECT_SOURCE_DIR}/src/core/types.lisp
    ${PROJECT_SOURCE_DIR}/src/core/abi.lisp
    ${PROJECT_SOURCE_DIR}/src/core/bits.lisp ${PROJECT_SOURCE_DIR}/tools/xcc/ebnf/package.lisp
    ${PROJECT_SOURCE_DIR}/tools/xcc/src/package.lisp ${PROJECT_SOURCE_DIR}/tools/xcc/src/ir.lisp)
xspe_eval_test(xcc_ir ${xcc_ir_lisp} ${CMAKE_CURRENT_LIST_DIR}/ir.lisp)
xspe_eval_test(xcc_ir_refuse EXPECT_NONZERO ${xcc_ir_lisp} ${CMAKE_CURRENT_LIST_DIR}/err_ir.lisp)
add_test(NAME xcc_ir_seam
    COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR}/tools/xcc/src -P ${CMAKE_CURRENT_LIST_DIR}/irseam.cmake)
# the IR's unwinding (irunwind.lisp), from a front end of the test's own: xcc's sources but its command line, in
# small tables, run by the C bitcode's interpreter
if(XCC_LISP_SRCS)
    set(xcc_unwind_lisp ${XCC_LISP_SRCS})
    list(FILTER xcc_unwind_lisp EXCLUDE REGEX "/src/core/|/xcc/src/(main|nolock)\\.lisp$")   # nolock.lisp stands for core/lock.lisp
    xspe_eval_test(xcc_unwind ${XSPE_CORE} ${XSPE_CBC} ${xcc_unwind_lisp} ${CMAKE_CURRENT_LIST_DIR}/unwind.lisp)
    set(xcc_unwind_opts)
    foreach(c words=65536 labels=8192 data=65536 tls=4096 funcs=64 hosts=64 ctors=64 undef=64 gotos=64 calls=256
            lerr=4096 inits=256 dbg=64 sites=256 stubs=64 stubw=4096 text=65536 sbuf=4096 tok-t=256 nodes=256 lists=256)
        list(APPEND xcc_unwind_opts --set xcc-${c})
    endforeach()
    xspe_ctil_opts(TESTS xcc_unwind OPTS ${xcc_unwind_opts})
endif()
xspe_eval_test(xcc_ebnf ${xcc_ebnf_lisp} ${CMAKE_CURRENT_LIST_DIR}/ebnfgram.lisp ${CMAKE_CURRENT_LIST_DIR}/ebnf.lisp)
xspe_lower_test(ebnf ${xcc_ebnf_lisp} ${CMAKE_CURRENT_LIST_DIR}/ebnfgram.lisp ${CMAKE_CURRENT_LIST_DIR}/ebnflow.lisp)
# the Rust front end's lexer, grammar and tree (tools/xcc/rust): trees and refusals in the evaluator
# (xcc_rust_parse, xcc_rust_refuse), and lowered to C and run (lower_xcc_rust)
set(xcc_rust_lisp ${xcc_ebnf_lisp})
foreach(f package lex tree gram parse)
    list(APPEND xcc_rust_lisp ${PROJECT_SOURCE_DIR}/tools/xcc/rust/${f}.lisp)
endforeach()
foreach(t parse refuse)
    xspe_eval_test(xcc_rust_${t} ${xcc_rust_lisp} ${CMAKE_CURRENT_LIST_DIR}/rust/driver.lisp
        ${CMAKE_CURRENT_LIST_DIR}/rust/${t}.lisp)
endforeach()
xspe_lower_test(xcc_rust ${xcc_rust_lisp} ${CMAKE_CURRENT_LIST_DIR}/rust/lower.lisp)
# the checker (names, types, traits, matches, borrows): accepted programs with their types (xcc_rust_accept),
# errors and refusals (xcc_rust_reject), the borrow checker's verdicts (xcc_rust_borrow), and lowered to C and run (lower_xcc_rust_check)
set(xcc_rustck_lisp ${xcc_rust_lisp})
foreach(f package form marker cmp option ops iter prelude)
    list(APPEND xcc_rustck_lisp ${PROJECT_SOURCE_DIR}/src/lib/libcore/${f}.lisp)
endforeach()
foreach(f sem types resolve sig solve expr pat core region mir build flow borrow konst check)
    list(APPEND xcc_rustck_lisp ${PROJECT_SOURCE_DIR}/tools/xcc/rust/${f}.lisp)
endforeach()
foreach(t accept reject borrow)
    xspe_eval_test(xcc_rust_${t} ${xcc_rustck_lisp} ${CMAKE_CURRENT_LIST_DIR}/rust/driver.lisp
        ${CMAKE_CURRENT_LIST_DIR}/rust/typed.lisp ${CMAKE_CURRENT_LIST_DIR}/rust/${t}.lisp)
endforeach()
xspe_lower_test(xcc_rust_check ${xcc_rustck_lisp} ${CMAKE_CURRENT_LIST_DIR}/rust/cklower.lisp)
# the C++ front end's parser (tools/xcc/cxx): cxxparse's trees (xcc_cxx_tree) and what it refuses
# (xcc_cxx_refuse)
if(TARGET cxxparse)
    function(xcc_cxx_test name tree files)
        set(nz_arg)
        if(ARGN STREQUAL "EXPECT_NONZERO")
            set(nz_arg -DEXPECT_NONZERO=ON)
        endif()
        add_test(NAME ${name}
            COMMAND ${CMAKE_COMMAND} -DCXXPARSE=$<TARGET_FILE:cxxparse> "-DFILES=${files}" -DTREE=${tree}
                -DEXPECTED=${PROJECT_SOURCE_DIR}/tests/golden/${name}.out ${nz_arg} -DACCEPT=${XSPE_ACCEPT}
                -P ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cxx/run.cmake)
        set_tests_properties(${name} PROPERTIES LABELS golden)
    endfunction()
    xcc_cxx_test(xcc_cxx_tree ON "tree.cpp;more.cpp")
    xcc_cxx_test(xcc_cxx_refuse OFF
        "syntax.cpp;modules.cpp;body.cpp;fold.cpp;notype.cpp;delims.cpp;literal.cpp;badchar.cpp" EXPECT_NONZERO)
endif()
# the C++ checker: the units it accepts (xcc_cxx_accept), the errors it names (xcc_cxx_reject) and what it
# refuses as not checked (xcc_cxx_unchecked)
if(TARGET cxxcheck)
    function(xcc_cxxck_test name cases)
        set(nz_arg)
        if(ARGN STREQUAL "EXPECT_NONZERO")
            set(nz_arg -DEXPECT_NONZERO=ON)
        endif()
        add_test(NAME ${name}
            COMMAND ${CMAKE_COMMAND} -DCXXCHECK=$<TARGET_FILE:cxxcheck> -DCASES=${cases}
                -DWORK=${CMAKE_CURRENT_BINARY_DIR}/${name}
                -DEXPECTED=${PROJECT_SOURCE_DIR}/tests/golden/${name}.out ${nz_arg} -DACCEPT=${XSPE_ACCEPT}
                -P ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/cxx/cases.cmake)
        set_tests_properties(${name} PROPERTIES LABELS golden)
    endfunction()
    xcc_cxxck_test(xcc_cxx_accept ok.cpp)
    xcc_cxxck_test(xcc_cxx_reject bad.cpp EXPECT_NONZERO)
    xcc_cxxck_test(xcc_cxx_unchecked unchk.cpp)
    add_test(NAME xcc_cxx_mangle
        COMMAND ${CMAKE_COMMAND} -DCXXCHECK=$<TARGET_FILE:cxxcheck>
            -DEXPECTED=${PROJECT_SOURCE_DIR}/tests/golden/xcc_cxx_mangle.out -DACCEPT=${XSPE_ACCEPT}
            -P ${CMAKE_CURRENT_LIST_DIR}/cxx/mangle.cmake)
    set_tests_properties(xcc_cxx_mangle PROPERTIES LABELS golden)
endif()
# .rs programs built by xcc -o and run (rust/toir.lisp): their output and status, and what is refused
if(TARGET cbcaot AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
    add_test(NAME xcc_rust_run
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DSRC=${CMAKE_CURRENT_LIST_DIR}/rust/run
            -DGOLDEN=${PROJECT_SOURCE_DIR}/tests/golden/xcc_rust_run.out -DACCEPT=${XSPE_ACCEPT}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_rust_run -P ${CMAKE_CURRENT_LIST_DIR}/rust/run.cmake)
    set_tests_properties(xcc_rust_run PROPERTIES LABELS golden)
    add_test(NAME xcc_cxx_run
        COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot> -DCXX=${CMAKE_CXX_COMPILER}
            -DSRC=${CMAKE_CURRENT_LIST_DIR}/cxx/run
            -DGOLDEN=${PROJECT_SOURCE_DIR}/tests/golden/xcc_cxx_run.out -DACCEPT=${XSPE_ACCEPT}
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cxx_run -P ${CMAKE_CURRENT_LIST_DIR}/cxx/exec.cmake)
    if(TARGET cxxcheck)
        add_test(NAME xcc_cxx_stream_regress
            COMMAND ${CMAKE_COMMAND} -DCXXCHECK=$<TARGET_FILE:cxxcheck> -DXCC=$<TARGET_FILE:xcc>
                -DCBCAOT=$<TARGET_FILE:cbcaot> -DCC=${CMAKE_C_COMPILER}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/xcc_cxx_stream_regress
                -P ${CMAKE_CURRENT_LIST_DIR}/cxx/stream_regress.cmake)
    endif()
endif()
