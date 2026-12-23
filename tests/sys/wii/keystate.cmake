# SPDX-License-Identifier: GPL-3.0-or-later
# A state made with an encrypted disc's partition open: no key is in the file, another run that loads it reads the partition, and
# one without the user's key says so (keystate.lisp, built by lower_wii_keystate as EXE). All keys are made up.
# cmake -DEXE=<program> -DOUT=dir -P keystate.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(failed "")
function(run want)
    execute_process(COMMAND ${EXE} ${ARGN} WORKING_DIRECTORY ${OUT}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    message(STATUS "${ARGN}:\n${out}${err}")
    if(NOT rc EQUAL 0 OR NOT "${out}${err}" MATCHES "${want}")
        set(failed "${failed}\n  ${ARGN} (exit ${rc})" PARENT_SCOPE)
    endif()
endfunction()
foreach(kind 0 1)
    run("opened: 0, 0 bytes wrong\nsaved: 0\nafter it: 0 bytes wrong\n" save s${kind}.img ${kind} 0 --load-state state${kind})
    run("keys in the state: 0\n" look state${kind})
    foreach(room 0 100)
        run("loaded: 0\nthe partition after it: 0 bytes wrong\n" load l${kind}.img ${kind} ${room} --load-state state${kind})
    endforeach()
    run("loaded: 0\n.*cannot be opened again.*\nthe partition after it: 63488 bytes wrong\n"
        none n${kind}.img ${kind} 0 --load-state state${kind})
endforeach()
if(failed)
    message(FATAL_ERROR "not right:${failed}")
endif()
