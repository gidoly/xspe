# SPDX-License-Identifier: GPL-3.0-or-later
# build.cmake: fstest.nro, the horizon resolute with fstest.c's main, and the SD card's folder it runs in, below
# OUT/root (a kit's --fs-root). OUT/strict is such a folder too, with the program as a console runs it: its bss holds
# what the program before left there, where our loader gives zeros, and each SVC clears the registers that the console's
# kernel clears when it switched the thread meanwhile. There that can be any SVC, in our kernel it is some of them.
# -DCTIL, -DCC, -DLD, -DOBJCOPY, -DTOP (the source folder), -DOUT.
cmake_minimum_required(VERSION 3.28)
include(${TOP}/tools/horizon/hzgen.cmake)
function(run)
    execute_process(COMMAND ${ARGV} RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${ARGV}: ${rc}")
    endif()
endfunction()

set(rt ${TOP}/tools/ctil/resolute)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/gen ${OUT}/root/nx/sdmc/switch)
xspe_hzgen_inputs(inputs ${TOP})
xspe_hzgen_decls(decls ${TOP})
list(JOIN decls "," decls)
list(JOIN inputs "|" inputs)
run(${CMAKE_COMMAND} -DCTIL=${CTIL} "-DINPUT=${inputs}"
    "-DSETS=callers=${rt}/horizon/horizon.c,${rt}/horizon/hzsend.h,${rt}/horizon/codehz.c|decls=${decls}" -DOUT=${OUT}/gen/hzsys.h
    -P ${TOP}/tools/isagen/buildgen.cmake)

xspe_horizon_flags(cflags ldflags ${TOP} ${LD})
set(defs -DCTIL_PREFIX=kit "-DCTIL_ENV_PREFIX=\"KIT_\"" -DCTIL_ONE_THREAD -DCTIL_WINDOW_NO_VULKAN
    -DCTIL_MEM_WINDOW=16777216u "-DCTIL_AUDIO_HOST=\"none\"" -DCTIL_AUDIO_NONE -DCTIL_INPUT_NONE -DCTIL_FILE_HORIZON_FS -DCTIL_HZ_CODE_MIB=1)
xspe_horizon_includes(incs ${TOP})
list(TRANSFORM incs PREPEND -I)
list(APPEND incs -I${rt}/window -isystem ${rt}/common/inc)
# a kit includes step.h, whose questions to the CPU the console has to answer too; this program has no kernel, so no instruction
file(WRITE ${OUT}/gen/stepgen.h "")
file(WRITE ${OUT}/genstrict/stepgen.h "")

# NRO, the program with the hzsys.h of the folder GEN; its objects lie there too
function(program gen nro)
    set(objs)
    foreach(src ${rt}/horizon/start.c ${rt}/horizon/horizon.c ${rt}/horizon/hzrt.c ${rt}/horizon/hzmath.c ${rt}/horizon/codehz.c
            ${CMAKE_CURRENT_LIST_DIR}/fstest.c)
        get_filename_component(n ${src} NAME_WE)
        set(f)
        if(n MATCHES "^(start|hzrt|hzmath)$")
            set(f -fno-builtin)
        endif()
        run(${CC} ${cflags} ${f} ${defs} ${incs} -I${gen} -Werror -c ${src} -o ${gen}/${n}.o)
        list(APPEND objs ${gen}/${n}.o)
    endforeach()
    run(${CC} ${ldflags} ${objs} -o ${gen}/fstest.elf)
    if(OBJDUMP)
        execute_process(COMMAND ${OBJDUMP} -d ${gen}/fstest.elf OUTPUT_QUIET RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "${OBJDUMP} -d ${gen}/fstest.elf: ${rc}")
        endif()
    endif()
    run(${OBJCOPY} -O binary ${gen}/fstest.elf ${nro})
endfunction()

program(${OUT}/gen ${OUT}/root/nx/sdmc/switch/fstest.nro)
file(WRITE ${OUT}/root/nx/sdmc/switch/fstest.txt "# the test's options\n--first one two\nsecond\n")

# strict: x8 to x17, v0 to v7 and v16 to v31 are 0 after an SVC ([AMS] SvcHandler64)
set(cleared)
foreach(i RANGE 8 17)
    string(APPEND cleared " \"\\n\\tmov x${i}, xzr\"")
endforeach()
foreach(i RANGE 0 31)
    if(i LESS 8 OR i GREATER 15)
        string(APPEND cleared " \"\\n\\tmovi v${i}.2d, #0\"")
    endif()
endforeach()
file(READ ${OUT}/gen/hzsys.h hzsys)
string(REGEX REPLACE "(\"svc #[0-9]+\")" "\\1 SVC_CLEARED" strict "${hzsys}")
if(strict STREQUAL hzsys)
    message(FATAL_ERROR "hzsys.h holds no \"svc #N\" to clear registers after")
endif()
file(WRITE ${OUT}/genstrict/hzsys.h "#define SVC_CLEARED${cleared}\n${strict}")
file(COPY ${OUT}/root/ DESTINATION ${OUT}/strict)
program(${OUT}/genstrict ${OUT}/genstrict/fstest.nro)
run(${CC} -std=c99 -O1 -o ${OUT}/nxpack ${CMAKE_CURRENT_LIST_DIR}/../nxpack.c)
run(${OUT}/nxpack dirty ${OUT}/genstrict/fstest.nro ${OUT}/strict/nx/sdmc/switch/fstest.nro)

# the same program that stops itself with files open
foreach(way trap exception)
    file(COPY ${OUT}/strict/ DESTINATION ${OUT}/${way})
    file(WRITE ${OUT}/${way}/nx/sdmc/switch/fstest.txt "stop-${way}\n")
endforeach()
