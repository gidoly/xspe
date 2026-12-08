# SPDX-License-Identifier: GPL-3.0-or-later
# Verify that tests/isa/vk/layout.lisp guards extension structs cleanly while still
# failing on a real struct size mismatch and when zero checks run.
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --eval ${INPUT}
    OUTPUT_FILE ${OUT}/layout.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
file(READ ${OUT}/layout.c src)
if(NOT src MATCHES "#ifdef VK_EXT_primitive_restart_index" OR NOT src MATCHES "n == 0 \\|\\| bad != 0")
    message(FATAL_ERROR "layout.c is missing expected extension guard or empty-check failure")
endif()
string(REPLACE "SIZE(VkOffset2D, 8, 4);" "SIZE(VkOffset2D, 999, 4);" bad_src "${src}")
if(bad_src STREQUAL src)
    message(FATAL_ERROR "VkOffset2D SIZE check not found in layout.c")
endif()
file(WRITE ${OUT}/layout_bad.c "${bad_src}")
execute_process(COMMAND ${CC} -std=c11 -Wall -Wextra -Werror -I${VKINC} ${OUT}/layout_bad.c -o ${OUT}/layout_bad
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling layout_bad.c failed: ${err}")
endif()
execute_process(COMMAND ${OUT}/layout_bad OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT out MATCHES "VkOffset2D: size 8 align 4, Lisp 999 4")
    message(FATAL_ERROR "expected layout mismatch failure, got rc=${rc}: ${out} ${err}")
endif()
