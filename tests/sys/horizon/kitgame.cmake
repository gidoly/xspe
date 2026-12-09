# SPDX-License-Identifier: GPL-3.0-or-later
# The step that boots the kernel in the emulator binary (src/sys/nx/main.lisp,
# horizon-boot): a game folder as the extraction leaves it, the fixtures'
# ExeFS in OUT/game/exefs and a synthetic romfs/ beside it (2 files, one in
# a subfolder), and a platform file system whose temporary storage of the
# NPDM's title (nxpack.c: 0100000000001234) holds a file and a folder. The
# binary runs the ExeFS on the kernel to its ExitProcess. Required: the
# RomFS made from romfs/, the temporary storage empty and still there, the
# system save untouched. On Windows, runs a second pass with backslashes.
# cmake -DKIT=<binary> -DFIX=<the fixtures' folder> -DOUT=<dir> -P kitgame.cmake
file(REMOVE_RECURSE ${OUT})
file(COPY ${FIX}/exefs DESTINATION ${OUT}/game)
file(WRITE ${OUT}/game/romfs/a.txt "the first file")
file(WRITE ${OUT}/game/romfs/b/c.txt "c")
file(WRITE ${OUT}/game/romfs/empty.bin "")
set(save ${OUT}/fs/nx/save/0100000000001234)
file(WRITE ${save}/system/keep.txt "kept")

function(check_kitgame exefs_arg)
    file(WRITE ${save}/temp/old.txt "from the last launch")
    file(WRITE ${save}/temp/sub/deep.txt "from the last launch")
    execute_process(COMMAND ${KIT} --headless --no-gpu --deterministic --fs-root ${OUT}/fs ${exefs_arg}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    message("${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "FAIL: the binary failed (${rc})")
    endif()
    foreach(line "fs: the RomFS: made from romfs/, 2 folders, 3 files, " "nx: the process exited")
        string(FIND "${out}" "${line}" at)
        if(at EQUAL -1)
            message(FATAL_ERROR "FAIL: no line \"${line}\"")
        endif()
    endforeach()
    file(GLOB left ${save}/temp/*)
    if(NOT IS_DIRECTORY ${save}/temp OR left)
        message(FATAL_ERROR "FAIL: the temporary storage is not an empty folder: ${left}")
    endif()
    if(NOT EXISTS ${save}/system/keep.txt)
        message(FATAL_ERROR "FAIL: the system save lost keep.txt")
    endif()
endfunction()

check_kitgame("${OUT}/game/exefs")
if(CMAKE_HOST_WIN32)
    string(REPLACE "/" "\\" bs_exefs "${OUT}/game/exefs")
    check_kitgame("${bs_exefs}")
endif()
message("PASS")
