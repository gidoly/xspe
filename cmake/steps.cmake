# SPDX-License-Identifier: GPL-3.0-or-later
# The steps of the kernels that have one text for every host (src/core/step.lisp), as the build host runs them: XSPE_STEP_PLANS
# and XSPE_STEP_H (cmake/hosthw.cmake).
include_guard(GLOBAL)
include(${CMAKE_CURRENT_LIST_DIR}/hosthw.cmake)

# the files LIST with XSPE_STEP_PLANS behind the steps, before the first kernel
function(xspe_insert_step_plans list)
    if(XSPE_STEP_PLANS)
        list(GET XSPE_STEPS -1 last)
        list(FIND ${list} ${last} at)
        if(at GREATER_EQUAL 0)
            math(EXPR at "${at} + 1")
            list(INSERT ${list} ${at} ${XSPE_STEP_PLANS})
            set(${list} ${${list}} PARENT_SCOPE)
        endif()
    endif()
endfunction()
