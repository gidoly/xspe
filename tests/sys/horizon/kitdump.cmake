# SPDX-License-Identifier: GPL-3.0-or-later
# The emulator binary on mknsp.c's synthetic dumps (FIX/nsp: the fixtures' ExeFS in NSPs and XCIs, made-up keys):
# each is read in place and run as a game folder is (kitgame.cmake): the program from its NCA, the RomFS mounted
# from it. The keys come from --keys and --title-keys, or from where the platform finds them (ScarletNX's data
# folder, then ~/.switch: a home of the test's own, so that the user's are never read); an update is laid over
# the game with --update. Each refusal names what is missing. HOME and XDG_DATA_HOME are the test's in every run.
# cmake -DKIT=<binary> -DFIX=<the fixtures' folder> -DOUT=<dir> -DSERVICES=ON|OFF -P kitdump.cmake
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/home ${OUT}/xdg)
set(n ${FIX}/nsp)
if(SERVICES)
    set(ran "nx: the process exited")
else()
    set(ran "nx: svc #07 ExitProcess at ")
endif()
set(failed 0)

# run NAME: the binary with ARGN (the image last); every line of WANT must be in what it says
function(run name want)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env HOME=${OUT}/${name}-home XDG_DATA_HOME=${OUT}/${name}-xdg
        ${KIT} --headless --no-gpu --deterministic --fs-root ${OUT}/fs ${ARGN}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    message("---- ${name}\n${out}${err}")
    foreach(line ${want})
        string(FIND "${out}${err}" "${line}" at)
        if(at EQUAL -1)
            message("FAIL: ${name}: no line \"${line}\"")
            set(failed 1 PARENT_SCOPE)
        endif()
    endforeach()
endfunction()

set(loaded "nx: 3 modules from" "fs: the RomFS: the dump's, 529 bytes, read in place" "${ran}")
run(nsp "dump: the program: the NCA aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.nca, title 0100000000001234, master key generation 3, its title key's;${loaded}"
    --keys ${n}/nsp.keys ${n}/game.nsp)
run(xci "dump: the program: the NCA dddddddddddddddddddddddddddddddd.nca, title 0100000000001234, master key generation 3, its key area's;${loaded}"
    --keys ${n}/nsp.keys ${n}/game.xci)
run(keyarea "dump: the program: the NCA dddddddddddddddddddddddddddddddd.nca;${loaded}" --keys ${n}/nsp.keys ${n}/keyarea.xci)
run(title_keys "dump: the program: the NCA aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.nca;${loaded}"
    --keys ${n}/nsp.keys --title-keys ${n}/title.keys ${n}/notik.nsp)
run(update "dump: the update: the NCA eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee.nca, title 0100000000001234;nx: 4 modules from;fs: the RomFS: the dump's, 529 bytes, read in place;${ran}"
    --keys ${n}/nsp.keys --update ${n}/update.nsp ${n}/game.nsp)
# the platform's places: ~/.switch, then ScarletNX's data folder, which comes first
file(COPY ${n}/nsp.keys DESTINATION ${OUT}/switch-home/.switch)
file(RENAME ${OUT}/switch-home/.switch/nsp.keys ${OUT}/switch-home/.switch/prod.keys)
run(switch "${loaded}" ${n}/game.nsp)
file(COPY ${n}/nsp.keys DESTINATION ${OUT}/data-xdg/scarletnx)
file(RENAME ${OUT}/data-xdg/scarletnx/nsp.keys ${OUT}/data-xdg/scarletnx/prod.keys)
file(COPY ${n}/wrong.keys DESTINATION ${OUT}/data-home/.switch)
file(RENAME ${OUT}/data-home/.switch/wrong.keys ${OUT}/data-home/.switch/prod.keys)
run(data "${loaded}" ${n}/game.nsp)
# the refusals
set(nob "did not boot: ")
run(no_keys "keys: no prod.keys: --keys names one; none in ScarletNX's data folder or ~/.switch;${nob}" ${n}/game.nsp)
run(no_header_key "keys: ${n}/nohdr.keys (--keys) has no header_key, nor master_key_00 and header_key_source to make it;${nob}"
    --keys ${n}/nohdr.keys ${n}/game.nsp)
run(personal "1 personalized (their keys are one console's: not read);${nob}" --keys ${n}/nsp.keys ${n}/personal.nsp)
run(no_file "keys: ${OUT}/none.keys (--keys) cannot be opened;${nob}" --keys ${OUT}/none.keys ${n}/game.nsp)
if(failed)
    message(FATAL_ERROR "FAIL")
endif()
message("PASS")
