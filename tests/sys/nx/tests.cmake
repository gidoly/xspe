# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch's T210 as a bus (src/sys/nx/soc), in a build with its devices
# (the lle mode): its CCPLEX blocks reached at their physical
# addresses as fusee's SetupCpu and StartCpu reach them, no CPU.
# The machine's files without its presenter glue (gpudraw.lisp and gpuvk-prog.lisp, which need the
# Maxwell ISA and the presenter, since 0c32d8b6; raster.lisp of a build on the software rasterizer): these tests drive no GPU.
set(nx_t_machine ${XSPE_NX})
list(FILTER nx_t_machine EXCLUDE REGEX "/(raster|swshow)\\.lisp$|/gpu(comp|comp-sm53|vk|vk-sm53|dx12|draw|vk-prog|present|wb)\\.lisp$|/isa/nvsass/")
if(XSPE_SOC)
    xspe_eval_test(nx_soc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc.lisp)
    xspe_eval_test(nx_soc64 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc64.lisp)
    xspe_eval_test(nx_soc_lic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc_lic.lisp)
    xspe_eval_test(nx_tmr_wdt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/tmr_wdt.lisp)
    xspe_eval_test(nx_bpmp_evp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/bpmp_evp.lisp)
    xspe_eval_test(nx_soc_media ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc_media.lisp)
    xspe_eval_test(nx_host1x_cdma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/host1x_cdma.lisp)
    xspe_eval_test(nx_host1x_vic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/host1x_vic.lisp)
    xspe_eval_test(nx_ccplex_tz ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tz.lisp)
    xspe_eval_test(nx_soc_state ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc_state.lisp)
    xspe_eval_test(nx_rail ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/rail.lisp)
    xspe_eval_test(nx_pmc_scratch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmc_scratch.lisp)
    xspe_eval_test(nx_ahb_gizmo ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ahb_gizmo.lisp)
    xspe_eval_test(nx_mc_smmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_smmu.lisp)
    xspe_eval_test(nx_mc_carveout ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_carveout.lisp)
    xspe_eval_test(nx_mc_tzdram ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_tzdram.lisp)
    xspe_eval_test(nx_dc_syncpt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/dc_syncpt.lisp)
    xspe_eval_test(nx_se_crypto ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/se_crypto.lisp)
    xspe_eval_test(nx_apbdma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/apbdma.lisp)
    xspe_eval_test(nx_i2c_gpio ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/i2c_gpio.lisp)
    xspe_eval_test(nx_touch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/touch.lisp)
    xspe_eval_test(nx_hda ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/hda.lisp)
    xspe_eval_test(nx_alc5639 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/alc5639.lisp)
    xspe_eval_test(nx_tsec_sdmmc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/tsec_sdmmc.lisp)
    xspe_eval_test(nx_fuse_kfuse ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/fuse_kfuse.lisp)
    xspe_eval_test(nx_sb_sysreg ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sb_sysreg.lisp)
    xspe_eval_test(nx_car_pll ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/car_pll.lisp)
    xspe_eval_test(nx_apb_misc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/apb_misc.lisp)
    xspe_eval_test(nx_rtc_alarm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/rtc_alarm.lisp)
    xspe_eval_test(nx_pwm_serial ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pwm_serial.lisp)
    xspe_eval_test(nx_ape_mbox ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ape_mbox.lisp)
    xspe_eval_test(nx_emc_dfll ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/emc_dfll.lisp)
    xspe_eval_test(nx_xusb_sysctr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/xusb_sysctr.lisp)
    xspe_eval_test(nx_unmapped ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/unmapped.lisp)
    xspe_eval_test(nx_bpmp_cache_flow ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/bpmp_cache_flow.lisp)
    xspe_eval_test(nx_dsi_syncpt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/dsi_syncpt.lisp)
    xspe_eval_test(nx_gm20b_bar0 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/gm20b_bar0.lisp)
    xspe_eval_test(nx_gm20b_channel ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${XSPE_SOC} ${XSPE_GPUCHAN} ${CMAKE_CURRENT_LIST_DIR}/gm20b_channel.lisp)
    xspe_eval_test(nx_gpuchan_sync ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${XSPE_SOC} ${XSPE_GPUCHAN} ${CMAKE_CURRENT_LIST_DIR}/gpuchan_sync.lisp)
    xspe_eval_test(nx_se_tz_ctxsav ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/se_tz_ctxsav.lisp)
    xspe_eval_test(nx_pmc_sec_clamp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmc_sec_clamp.lisp)
    xspe_eval_test(nx_wdt_expiry ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/wdt_expiry.lisp)
    xspe_eval_test(nx_pmic_mselect ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmic_mselect.lisp)
    xspe_eval_test(nx_sor_therm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sor_therm.lisp)
    xspe_eval_test(nx_mipi_dcb_sema ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mipi_dcb_sema.lisp)
    xspe_eval_test(nx_ipatch_usb1_actmon ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ipatch_usb1_actmon.lisp)
    xspe_eval_test(nx_sysctr1_qspi_adma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sysctr1_qspi_adma.lisp)
endif()
# The CCPLEX (src/sys/nx/ccplex): the a57 model's cores on that bus, their
# release and warm reset, the exclusive monitors' events.
if(XSPE_CCPLEX)
    xspe_eval_test(nx_ccplex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex.lisp)
    xspe_eval_test(nx_gic_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/gic_irq.lisp)
    xspe_eval_test(nx_ccplex_timer ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer.lisp)
    xspe_eval_test(nx_ccplex_wait ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_wait.lisp)
    xspe_eval_test(nx_ccplex_sleep ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sleep.lisp)
    xspe_eval_test(nx_ccplex_run ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_run.lisp)
    xspe_eval_test(nx_flow_ccplex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/flow_ccplex.lisp)
    xspe_eval_test(nx_ccplex_smp_gic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_gic.lisp)
    xspe_eval_test(nx_ccplex_el1_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el1_mmu.lisp)
    xspe_eval_test(nx_ccplex_timer_uart ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer_uart.lisp)
    xspe_eval_test(nx_ccplex_el0_svc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el0_svc.lisp)
    xspe_eval_test(nx_ccplex_gic_spi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gic_spi.lisp)
    xspe_eval_test(nx_ccplex_mmu_fault ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mmu_fault.lisp)
    xspe_eval_test(nx_ccplex_se_crypto ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_crypto.lisp)
    xspe_eval_test(nx_ccplex_sdmmc_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_boot.lisp)
    xspe_eval_test(nx_ccplex_rtc_i2c_pmc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_rtc_i2c_pmc.lisp)
    xspe_eval_test(nx_ccplex_mc_smmu_emc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mc_smmu_emc.lisp)
    xspe_eval_test(nx_ccplex_smp_sgi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_sgi.lisp)
    xspe_eval_test(nx_ccplex_tlbi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tlbi.lisp)
    xspe_eval_test(nx_ccplex_nvgpu_mmio ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_nvgpu_mmio.lisp)
    xspe_eval_test(nx_ccplex_host1x_dc_vic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_host1x_dc_vic.lisp)
    xspe_eval_test(nx_ccplex_el1_el0_svc_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el1_el0_svc_mmu.lisp)
    xspe_eval_test(nx_ccplex_timer_gic_preempt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer_gic_preempt.lisp)
    xspe_eval_test(nx_ccplex_el0_ipc_sharedmem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el0_ipc_sharedmem.lisp)
    xspe_eval_test(nx_ccplex_se_keyslot_sha_rng ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_keyslot_sha_rng.lisp)
    xspe_eval_test(nx_ccplex_tsec_pmc_keyload ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tsec_pmc_keyload.lisp)
    xspe_eval_test(nx_ccplex_car_emc_psci_smp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_car_emc_psci_smp.lisp)
    xspe_eval_test(nx_ccplex_nvgpu_host1x_syncpt_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_nvgpu_host1x_syncpt_irq.lisp)
    xspe_eval_test(nx_ccplex_horizon_kthread_futex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_kthread_futex.lisp)
    xspe_eval_test(nx_ccplex_horizon_full_boot_chain ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_full_boot_chain.lisp)
    xspe_eval_test(nx_ccplex_pk11_pk21_secmon_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pk11_pk21_secmon_boot.lisp)
    xspe_eval_test(nx_ccplex_dc_dsi_vsync_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_dc_dsi_vsync_irq.lisp)
    xspe_eval_test(nx_ccplex_apbdma_uart_spi_gpio_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_apbdma_uart_spi_gpio_irq.lisp)
    xspe_eval_test(nx_ccplex_xusb_dfll_dvfs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_xusb_dfll_dvfs.lisp)
    xspe_eval_test(nx_ccplex_sdmmc_emmc_dma_gpt_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_emmc_dma_gpt_boot.lisp)
    xspe_eval_test(nx_ccplex_smmu_pt_fault_dma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smmu_pt_fault_dma.lisp)
endif()
# The APE and its ADSP (src/sys/nx/soc/ape.lisp, src/sys/nx/adsp): reset lines,
# shared mailboxes, hardware semaphores, TSC latch, ARAM aperture, Cortex-A9
# execution, WFI reporting and private timer PPIs.
if(XSPE_ADSP)
    xspe_eval_test(nx_adsp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp.lisp)
    xspe_eval_test(nx_adsp_ptmr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp_ptmr.lisp)
    xspe_eval_test(nx_adsp_wfi_l2c ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp_wfi_l2c.lisp)
    xspe_eval_test(nx_ccplex_ape_adsp_mailbox_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_ape_adsp_mailbox_irq.lisp)
endif()
# The ADSP's blocks as machine code against its interpreter, its recompiler the second one of the program, in any lle
# build: with the plans of the integer instructions alone (adspplans.lisp), which are searched ahead
if(XSPE_ADSP AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(amd64|AMD64|x86_64)$")
    set(nx_adsp_rec_gen ${CMAKE_CURRENT_BINARY_DIR}/gen/nxrec)
    set(nx_adsp_rec_search_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${XSPE_X86_BUILD} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_A64X86}
        ${XSPE_ISEL_A32X86} ${CMAKE_CURRENT_LIST_DIR}/adspplans.lisp)
    set(nx_adsp_rec_lisp ${nx_adsp_rec_search_lisp})
    foreach(f package regmap)
        list(APPEND nx_adsp_rec_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
    endforeach()
    xspe_rec_auto_regmap(nx_adsp_rec_lisp ${nx_adsp_rec_gen} a64 x86)
    xspe_rec_shared(nx_adsp_rec_lisp)
    foreach(f hosts emit emitcore ../isa/x86/shortwords emitx86 vec space known gen merge genx86 block lcode ../isel/liveness
            guest a64)
        list(APPEND nx_adsp_rec_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
    endforeach()
    xspe_rec_second_guest(nx_adsp_rec_second ${nx_adsp_rec_gen} a32 x86 nxadsp)
    xspe_lower_run(nx_adsp_rec nx_adsp_rec NO_ECL DROP "^(instructions before the region is full|run: most interpreted):" ${nx_adsp_rec_lisp}
        --package-alias rec=rec-a32 ${nx_adsp_rec_second} ${CMAKE_CURRENT_LIST_DIR}/adsp_rec.lisp
        --package-alias-clear ${CMAKE_CURRENT_LIST_DIR}/adsp_rec_main.lisp)
    xspe_search_fixture(nx_adsp_rec_search TESTS nx_adsp_rec INPUT ${nx_adsp_rec_search_lisp})
endif()
# The BPMP (src/sys/nx/bpmp): ARM7TDMI execution from IRAM, FLOW_CTLR COP halt/wake,
# LIC COP IRQ delivery and EVP vector dispatch (UNVERIFIED live boot).
if(XSPE_BPMP)
    xspe_eval_test(nx_bpmp_step ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_step.lisp)
    xspe_eval_test(nx_bpmp_irq_wake ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_irq_wake.lisp)
    xspe_eval_test(nx_bpmp_halt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_halt.lisp)
    xspe_eval_test(nx_bpmp_adsp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_adsp.lisp)
    xspe_eval_test(nx_bpmp_wait ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_wait.lisp)
    # the guest profiler (XSPE_GUEST_PROFILE=ON) on the BPMP
    xspe_eval_test(nx_bpmp_guestprof ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/core/gpbuild.lisp ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_guestprof.lisp)
    xspe_eval_test(nx_irom_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/irom_boot.lisp)
    xspe_eval_test(nx_emmc_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/emmc_boot.lisp)
    xspe_eval_test(nx_sdhci_tz_diag ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sdhci_tz_diag.lisp)
    # what is written to --emmc FILE: an overlay of its own beside the SD card's
    xspe_eval_test(nx_emmc_overlay ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/emmc_overlay.lisp)
    xspe_eval_test(nx_pk11_reboot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/pk11_reboot.lisp)
    xspe_eval_test(nx_se_pmc_handoff ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/se_pmc_handoff.lisp)
    xspe_eval_test(nx_ccplex_handoff ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_handoff.lisp)
    xspe_eval_test(nx_ccplex_bpmp_sync ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_sync.lisp)
    xspe_eval_test(nx_ccplex_pkg1_pkg2_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pkg1_pkg2_boot.lisp)
    xspe_eval_test(nx_ccplex_bpmp_lp0_sleep_wake ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_lp0_sleep_wake.lisp)
    xspe_eval_test(nx_ccplex_rate ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_JOYCON} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_HDA} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_rate.lisp)
endif()
# The NVN hooks' layer in hle (src/sys/nx/nvn, loaded through src/os/horizon/nn):
# per-call-family tests checking the Maxwell methods emitted and their execution
# through src/isa/sm53 and os/horizon/nn's single hook mechanism.
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(nx_nvn_params_only_saved ${XSPE_HORIZON_PARAMS_ONLY})
set(XSPE_HORIZON_PARAMS_ONLY OFF)
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/os/horizon/files.cmake)
set(XSPE_HORIZON_PARAMS_ONLY ${nx_nvn_params_only_saved})
set(nx_nvn_hz ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/os/horizon/kernel/files.cmake)
set(nx_nvn_kern ${XSPE_LISP})
# 32-bit Horizon (AArch32, NPDM is64 = 0) execution, SVC ABI, Thumb interworking, and ELF32 MOD0/relocation
# The model of a 32-bit program and the wide space, whatever this build's machine has: an lle Switch's own models are its
# boot and audio processors' (XSPE_A32_MODELS)
xspe_a32_files(nx_a32_wide a57)
list(APPEND nx_a32_wide ${PROJECT_SOURCE_DIR}/src/isa/arm/a32/wide.lisp ${xspe_a32_body})
if(XSPE_A32 AND XSPE_DEV_GPU_NVGPU_GM20B)
    xspe_eval_test(nx_a32proc ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/a32build.lisp ${XSPE_LIB} ${XSPE_A64_EL0} ${nx_a32_wide}
        ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${nx_nvn_hz} ${nx_nvn_kern}
        ${CMAKE_CURRENT_LIST_DIR}/a32proc.lisp ${CMAKE_CURRENT_LIST_DIR}/a32procrun.lisp)
    if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
        set(nx_a32rec_lisp ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/a32build.lisp ${XSPE_LIB} ${XSPE_A64_EL0}
            ${nx_a32_wide} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${nx_nvn_hz} ${nx_nvn_kern}
            ${CMAKE_CURRENT_LIST_DIR}/a32proc.lisp ${XSPE_X86_BUILD} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86}
            ${XSPE_ISEL_A32X86} ${PROJECT_SOURCE_DIR}/src/isel/liveness.lisp
            ${PROJECT_SOURCE_DIR}/src/rec/package.lisp ${PROJECT_SOURCE_DIR}/src/rec/regmap.lisp)
        xspe_rec_auto_regmap(nx_a32rec_lisp "${CMAKE_CURRENT_BINARY_DIR}/gen/rec" a32 x86)
        foreach(f hosts emit emitcore ../isa/x86/shortwords emitx86 vec space known gen merge genx86 block lcode guest place
                a32)
            list(APPEND nx_a32rec_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
        endforeach()
        list(APPEND nx_a32rec_lisp ${PROJECT_SOURCE_DIR}/src/sys/nx/a32rec.lisp)
        xspe_lower_run(nx_a32proc_rec nx_a32proc_rec NO_ECL ${nx_a32rec_lisp} ${CMAKE_CURRENT_LIST_DIR}/a32procrec.lisp)
        if(XSPE_THREADS_HOST)
            set(nx_a32rec_host_lisp ${nx_a32rec_lisp})
            list(TRANSFORM nx_a32rec_host_lisp REPLACE "${CMAKE_CURRENT_LIST_DIR}/a32build\\.lisp$"
                "${CMAKE_CURRENT_LIST_DIR}/a32buildhost.lisp")
            xspe_lower_run(nx_a32proc_rec_host nx_a32proc_rec_host NO_ECL ${nx_a32rec_host_lisp}
                ${CMAKE_CURRENT_LIST_DIR}/a32procrechost.lisp)
        endif()
    endif()
endif()
set(XSPE_LISP)
# nn with the Switch's NVN hooks, as src/sys/nx/machine.cmake loads it, in a build of each machine
set(XSPE_NN_HOOK_AREAS_SAVED ${XSPE_NN_HOOK_AREAS})
set(XSPE_NN_HOOK_AREAS sys/nx/nvn)
include(${PROJECT_SOURCE_DIR}/src/os/horizon/nn/files.cmake)
set(XSPE_NN_HOOK_AREAS ${XSPE_NN_HOOK_AREAS_SAVED})
set(nx_nvn_nn ${XSPE_LISP})
set(XSPE_LISP ${XSPE_LISP_SAVED})
foreach(t dev que st draw copy sync win)
    xspe_eval_test(nx_nvn_${t} ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
        ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp ${CMAKE_CURRENT_LIST_DIR}/nvn${t}.lisp)
endforeach()
# the nn hooks as an outside tool collects them (tools/ipclist --hooks on src/os/horizon/nn and src/sys/nx/nvn)
# against ctil's table of them
find_program(XSPE_PYTHON3 python3)
add_test(NAME nx_hooklist
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/nx_hooklist.rsp -DPYTHON=${XSPE_PYTHON3} -DMODE=--hooks
        -DIPCLIST=${PROJECT_SOURCE_DIR}/tools/ipclist/ipclist.py
        "-DDIR=${PROJECT_SOURCE_DIR}/src/os/horizon/nn;${PROJECT_SOURCE_DIR}/src/sys/nx/nvn"
        "-DINPUT=${XSPE_CORE};${XSPE_LIB};${XSPE_A64_EL0};${XSPE_NVMME_MME};${XSPE_DEV_GPU_NVGPU_GM20B};${nx_nvn_hz};${nx_nvn_kern};${nx_nvn_nn};${CMAKE_CURRENT_LIST_DIR}/hooklist.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR} -P ${PROJECT_SOURCE_DIR}/tests/os/horizon/ipclist.cmake)
set_tests_properties(nx_hooklist PROPERTIES PASS_REGULAR_EXPRESSION "PASS")
# the trace at --log 4 of the NVN lookups (nvnBootstrapLoader, nvnDeviceGetProcAddress): a line for each one
# that gives 0, with its name, x30 and why, and the counts one time
xspe_eval_test(nx_nvn_trace ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvntrace.lisp)
# the state objects' getters (src/sys/nx/nvn/stateget.lisp) and the debug calls (debug.lisp), called and
# looked up
xspe_eval_test(nx_nvn_get ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnget.lisp)
# the command buffer's binds into the driver's constant banks (src/sys/nx/nvn/cmdbind.lisp, bank.lisp), its
# dynamic state and its fields (cmdstate.lisp), run through the 3D engine
xspe_eval_test(nx_nvn_bind ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvnbind.lisp)
# the command buffer's other work (src/sys/nx/nvn/cmdwork.lisp): clears, reports, texture draws, transform
# feedback, copied commands and downsamples, run through the 3D and copy engines
xspe_eval_test(nx_nvn_work ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvnwork.lisp)
# the device's handles, timestamps and hints, its command and message buffers, and the events' getters
# (src/sys/nx/nvn/devext.lisp), each through its hook's trap
xspe_eval_test(nx_nvn_devx ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvndevx.lisp)
# the state objects' other fields: the advanced blend modes and the multisample extras (src/sys/nx/nvn/stateext.lisp),
# each through its hook's trap, and their bind through the 3D engine; the sync's and the window's debug labels
xspe_eval_test(nx_nvn_stx ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvnstx.lisp)
# the Switch 2's DLSS: the network builder, the network and the parameters (src/sys/nx/nvn/dlss.lisp), each through
# its hook's trap
xspe_eval_test(nx_nvn_dlss ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvndlss.lisp)
# the texture builder, texture, texture view and texture pool calls (src/sys/nx/nvn/texture.lisp)
xspe_eval_test(nx_nvn_tex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvntex.lisp)
# the sampler builder, sampler and sampler pool calls (src/sys/nx/nvn/sampler.lisp)
xspe_eval_test(nx_nvn_smp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnsmp.lisp)
# the memory pool and buffer calls (src/sys/nx/nvn/pool.lisp)
xspe_eval_test(nx_nvn_pool ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnpool.lisp)
# the program builder, program and queue calls (src/sys/nx/nvn/progqueue.lisp)
xspe_eval_test(nx_nvn_pq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnpq.lisp)
# NVNcommandBuffer out-of-memory callbacks through guest A64 code (src/sys/nx/nvn/emit.lisp,
# src/os/horizon/nn/dispatch.lisp)
xspe_eval_test(nx_nvn_cbmem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvncbmem.lisp)
# NVN draw-submit, batch emission, per-recording state diffing, CopyCommands & queue replay parity
xspe_eval_test(nx_nvn_submit_opt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${nx_nvn_hz} ${nx_nvn_kern} ${nx_nvn_nn} ${CMAKE_CURRENT_LIST_DIR}/nvnhelp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/nvn_submit_opt.lisp)
# Switch shipped-shader container scanner (src/sys/nx/shipped.lisp)
xspe_eval_test(nx_shipped_shaders ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${nx_nvn_hz}
    ${PROJECT_SOURCE_DIR}/src/sys/nx/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/shipped.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shipped_shaders.lisp)
# Switch shipped-shader O(1) dedup + bounded pre-translation perf regression (Row 5 Slice 4)
xspe_eval_test(nx_perf_shipped_prewarm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${nx_nvn_hz}
    ${PROJECT_SOURCE_DIR}/src/sys/nx/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/shipped.lisp
    ${CMAKE_CURRENT_LIST_DIR}/perf_shipped_prewarm.lisp)
set_property(TEST nx_perf_shipped_prewarm APPEND PROPERTY LABELS perf)
# Exact-mode shader host policy (gpuvk-sm53.lisp, ounce/gpuvk-sm86.lisp): :hle uses *-any*, :mle and :lle use exact
xspe_eval_test(nx_shader_hosts_hle ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuvk-sm53.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_sm53.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/ounce/gpuvk-sm86.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts.lisp)
xspe_eval_test(nx_shader_hosts_mle ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/mode_mle.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuvk-sm53.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_sm53.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/ounce/gpuvk-sm86.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts.lisp)
xspe_eval_test(nx_shader_hosts_lle ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/mode_lle.lisp
    ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuvk-sm53.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts_sm53.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/ounce/gpuvk-sm86.lisp ${CMAKE_CURRENT_LIST_DIR}/shader_hosts.lisp)
# Switch gpuvk-prog.lisp refuses shaders needing shaderInt64/imageCubeArray via present-vkgfx-takes (#3760)
xspe_eval_test(nx_gpuvk_int64_refusal ${XSPE_CORE} ${XSPE_LIB} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT}
    ${CMAKE_CURRENT_LIST_DIR}/gpuvk_int64_refusal_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuvk-prog.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuvk_int64_refusal.lisp)
# Switch gpuvk-prog.lisp refused-program summary count by instruction and fields (#6616)
xspe_eval_test(nx_gpuvk_refused_summary ${XSPE_CORE} ${XSPE_LIB} ${XSPE_NVSASS_SM53} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT}
    ${CMAKE_CURRENT_LIST_DIR}/gpuvk_refused_summary_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuvk-prog.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuvk_refused_summary.lisp)
# Switch gpuwb.lisp + core:gpuown ownership wiring (Row 1 Slice 4)
xspe_eval_test(nx_gpuown_wb ${XSPE_CORE} ${CMAKE_CURRENT_LIST_DIR}/rt1024build.lisp ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mxgfx.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/present/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/rtcache.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/texcache.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_present_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuwb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuown_wb.lisp)
xspe_lower_run(lower_nx_gpuown_wb nx_gpuown_wb_lower NO_ECL
    ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mxgfx.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/present/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/rtcache.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_present_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuwb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuown_wb_lower.lisp)
set_property(TEST lower_nx_gpuown_wb APPEND PROPERTY LABELS perf)
# Switch gpuwb.lisp block-linear depth/stencil upload parity (mx-put-stencil-slice & mx-put-ds-repack-slice)
xspe_eval_test(nx_bl_ds_stencil_upload ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mxgfx.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/present/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/rtcache.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_present_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuwb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bl_ds_stencil_upload.lisp)
# Switch gpuwb.lisp + rtcache.lisp chronological rtc-epoch writeback ordering for overlapping dirty RTs
xspe_eval_test(nx_wb_chronological_order ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mxgfx.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/present/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/rtcache.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_present_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuwb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wb_chronological_order.lisp)
# Switch gpuwb.lisp unaligned-height block-linear GPU RTWB eligibility + partial-band copy
xspe_eval_test(nx_gpuwb_unaligned_height ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64_EL0} ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/gpuown.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/mxgfx.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/vk/package.lisp
    ${PROJECT_SOURCE_DIR}/src/present/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/gfx/rtcache.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_present_stub.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/nx/gpuwb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuwb_unaligned_height.lisp)
# Switch gpucomp.lisp mx-comp-collect-ssbos declarative CB pointer tracking (core:grv -> progs -> gpucomp)
xspe_eval_test(nx_gpucomp_ssbo_filter ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/dev/gpu/nvgpu/hlebuild.lisp ${XSPE_LIB}
    ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${XSPE_NVSASS_SM53} ${XSPE_SPIRV} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
    ${XSPE_VK_PINNED} ${XSPE_PRESENT_VK}
    ${XSPE_ISEL_HANDLES} ${XSPE_ISEL_MXGFX} ${PROJECT_SOURCE_DIR}/src/sys/nx/gpucomp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpucomp_ssbo_filter.lisp)
