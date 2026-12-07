# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch's T210 as a bus (src/sys/nx/soc), in a build with its devices
# (the lle mode): its CCPLEX blocks reached at their physical
# addresses as fusee's SetupCpu and StartCpu reach them, no CPU.
# The machine's files without its presenter glue (gpuvk.lisp, which needs the
# Maxwell ISA and the presenter, since 0c32d8b6): these tests drive no GPU.
set(nx_t_machine ${XSPE_NX})
list(FILTER nx_t_machine EXCLUDE REGEX "/gpuvk\\.lisp$")
if(XSPE_SOC)
    xspe_eval_test(nx_soc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc.lisp)
endif()
# The CCPLEX (src/sys/nx/ccplex): the a57 model's cores on that bus, their
# release and warm reset, the exclusive monitors' events.
if(XSPE_CCPLEX)
    xspe_eval_test(nx_ccplex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex.lisp)
endif()
# The NVN hooks' layer in hle (src/sys/nx/nvn, loaded through src/sys/horizon/nn):
# per-call-family tests checking the Maxwell methods emitted and their execution
# through src/isa/sm53 and sys/horizon/nn's single hook mechanism.
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/files.cmake)
set(nx_nvn_hz ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/kernel/files.cmake)
set(nx_nvn_kern ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/sys/horizon/nn/files.cmake)
set(nx_nvn_nn ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
foreach(t dev que st draw copy sync)
    xspe_eval_test(nx_nvn_${t} ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_MME} ${XSPE_SM53_GM20B}
        ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp ${CMAKE_CURRENT_LIST_DIR}/nvn${t}.lisp)
endforeach()
