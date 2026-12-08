# SPDX-License-Identifier: GPL-3.0-or-later
# Compile and run pipeline_records.c and vk_replay.c against the Vulkan resolute.
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(plat_libs ${VKLIB} -lpthread)
    set(test_bin ${OUT}/pipeline_records.exe)
    set(replay_bin ${OUT}/vk_replay.exe)
else()
    set(plat_libs ${VKLIB} -lm -pthread)
    set(test_bin ${OUT}/pipeline_records)
    set(replay_bin ${OUT}/vk_replay)
endif()

set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror ${cc_prefix})

execute_process(COMMAND ${CC} ${flags} -I${RT}/common -I${RT}/unix -I${RT}/vulkan -I${VKINC}
        ${T}/vk_replay.c ${RT}/vulkan/pipeline_replay.c ${plat_libs}
        -o ${replay_bin}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling vk_replay failed: ${err}")
endif()

# CLI refusal checks (no GPU needed)
execute_process(COMMAND ${replay_bin} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 2 OR NOT err MATCHES "usage: vk_replay RECORD")
    message(FATAL_ERROR "vk_replay usage (${rc}): ${out} ${err}")
endif()
execute_process(COMMAND ${replay_bin} --bogus OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 2 OR NOT err MATCHES "unknown option: --bogus")
    message(FATAL_ERROR "vk_replay --bogus (${rc}): ${out} ${err}")
endif()
execute_process(COMMAND ${replay_bin} ${OUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 1 OR NOT err MATCHES "device.txt is neither in ")
    message(FATAL_ERROR "vk_replay missing device.txt (${rc}): ${out} ${err}")
endif()

# Recorder + replay integration test on the live Vulkan device
execute_process(COMMAND ${CC} ${flags} -Wno-unused-parameter -I${RT}/common -I${RT}/unix -I${RT}/vulkan -I${VKINC}
        ${T}/pipeline_records.c ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c ${RT}/vulkan/pipeline_replay.c
        ${plat_libs} -o ${test_bin}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling pipeline_records failed: ${err}")
endif()

execute_process(COMMAND ${test_bin} ${OUT}/records OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(out MATCHES "SKIP: ")
    return()
endif()
if(NOT rc EQUAL 0 OR NOT out MATCHES "pipeline_records ok\n")
    message(FATAL_ERROR "pipeline_records failed (${rc}): ${out} ${err}")
endif()
# step 8's 20 records that cannot be written: 16 said one by one, the other 4 counted
string(REGEX MATCHALL "records-warn/[0-9a-f]+-[0-9]+ can't be made" said "${err}")
list(LENGTH said n_said)
if(NOT n_said EQUAL 16 OR NOT err MATCHES "4 more failures to record after the first 16 said above")
    message(FATAL_ERROR "pipeline_records: ${n_said} unwritten records said one by one, not 16, or the 4 past them not counted: ${err}")
endif()
# step 0: the folder name past the recorder's size, refused with its length
if(NOT err MATCHES "VK_PIPELINE_RECORDS is [0-9]+ bytes long, past the 1023 this build keeps: no pipeline records")
    message(FATAL_ERROR "pipeline_records: the long folder name was not refused with its length: ${err}")
endif()

# Also run vk_replay CLI against the retained failure record under OUT/records
file(GLOB rec_folders "${OUT}/records/*-*")
if(NOT rec_folders)
    message(FATAL_ERROR "expected retained failure record folder under ${OUT}/records")
endif()
list(GET rec_folders 0 one_rec)
execute_process(COMMAND ${replay_bin} ${one_rec} OUTPUT_VARIABLE rout ERROR_VARIABLE rerr RESULT_VARIABLE rrc)
message("${rout}${rerr}")
if(NOT rrc EQUAL 0 OR NOT rout MATCHES "the driver answered VK_SUCCESS")
    message(FATAL_ERROR "vk_replay on retained record failed (${rrc}): ${rout} ${rerr}")
endif()
