# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch's T210 as a bus (src/sys/nx/soc), in a build with its devices
# (the lle mode): its CCPLEX blocks reached at their physical
# addresses as fusee's SetupCpu and StartCpu reach them, no CPU.
# The machine's files without its presenter glue (gpudraw.lisp and gpuvk-prog.lisp, which need the
# Maxwell ISA and the presenter, since 0c32d8b6): these tests drive no GPU.
set(nx_t_machine ${XSPE_NX})
list(FILTER nx_t_machine EXCLUDE REGEX "/gpu(comp|comp-sm53|vk|vk-sm53|dx12|draw|vk-prog|present)\\.lisp$|/isa/nvsass/")
if(XSPE_SOC)
    xspe_eval_test(nx_soc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc.lisp)
    xspe_eval_test(nx_soc_lic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc_lic.lisp)
    xspe_eval_test(nx_tmr_wdt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/tmr_wdt.lisp)
    xspe_eval_test(nx_bpmp_evp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/bpmp_evp.lisp)
    xspe_eval_test(nx_soc_media ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/soc_media.lisp)
    xspe_eval_test(nx_host1x_cdma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/host1x_cdma.lisp)
    xspe_eval_test(nx_ccplex_tz ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tz.lisp)
    xspe_eval_test(nx_pmc_scratch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmc_scratch.lisp)
    xspe_eval_test(nx_ahb_gizmo ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ahb_gizmo.lisp)
    xspe_eval_test(nx_mc_smmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_smmu.lisp)
    xspe_eval_test(nx_mc_carveout ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_carveout.lisp)
    xspe_eval_test(nx_mc_tzdram ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mc_tzdram.lisp)
    xspe_eval_test(nx_dc_syncpt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/dc_syncpt.lisp)
    xspe_eval_test(nx_se_crypto ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/se_crypto.lisp)
    xspe_eval_test(nx_apbdma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/apbdma.lisp)
    xspe_eval_test(nx_i2c_gpio ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/i2c_gpio.lisp)
    xspe_eval_test(nx_tsec_sdmmc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/tsec_sdmmc.lisp)
    xspe_eval_test(nx_fuse_kfuse ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/fuse_kfuse.lisp)
    xspe_eval_test(nx_sb_sysreg ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sb_sysreg.lisp)
    xspe_eval_test(nx_car_pll ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/car_pll.lisp)
    xspe_eval_test(nx_apb_misc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/apb_misc.lisp)
    xspe_eval_test(nx_rtc_alarm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/rtc_alarm.lisp)
    xspe_eval_test(nx_pwm_serial ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pwm_serial.lisp)
    xspe_eval_test(nx_ape_mbox ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ape_mbox.lisp)
    xspe_eval_test(nx_emc_dfll ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/emc_dfll.lisp)
    xspe_eval_test(nx_xusb_sysctr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/xusb_sysctr.lisp)
    xspe_eval_test(nx_bpmp_cache_flow ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/bpmp_cache_flow.lisp)
    xspe_eval_test(nx_dsi_syncpt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/dsi_syncpt.lisp)
    xspe_eval_test(nx_gm20b_bar0 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/gm20b_bar0.lisp)
    xspe_eval_test(nx_se_tz_ctxsav ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/se_tz_ctxsav.lisp)
    xspe_eval_test(nx_pmc_sec_clamp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmc_sec_clamp.lisp)
    xspe_eval_test(nx_wdt_expiry ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/wdt_expiry.lisp)
    xspe_eval_test(nx_pmic_mselect ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/pmic_mselect.lisp)
    xspe_eval_test(nx_sor_therm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sor_therm.lisp)
    xspe_eval_test(nx_mipi_dcb_sema ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/mipi_dcb_sema.lisp)
    xspe_eval_test(nx_ipatch_usb1_actmon ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/ipatch_usb1_actmon.lisp)
    xspe_eval_test(nx_sysctr1_qspi_adma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/sysctr1_qspi_adma.lisp)
endif()
# The CCPLEX (src/sys/nx/ccplex): the a57 model's cores on that bus, their
# release and warm reset, the exclusive monitors' events.
if(XSPE_CCPLEX)
    xspe_eval_test(nx_ccplex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex.lisp)
    xspe_eval_test(nx_gic_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/gic_irq.lisp)
    xspe_eval_test(nx_ccplex_timer ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer.lisp)
    xspe_eval_test(nx_flow_ccplex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/flow_ccplex.lisp)
    xspe_eval_test(nx_ccplex_smp_gic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_gic.lisp)
    xspe_eval_test(nx_ccplex_el1_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el1_mmu.lisp)
    xspe_eval_test(nx_ccplex_timer_uart ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer_uart.lisp)
    xspe_eval_test(nx_ccplex_el0_svc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el0_svc.lisp)
    xspe_eval_test(nx_ccplex_gic_spi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gic_spi.lisp)
    xspe_eval_test(nx_ccplex_mmu_fault ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mmu_fault.lisp)
    xspe_eval_test(nx_ccplex_se_crypto ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_crypto.lisp)
    xspe_eval_test(nx_ccplex_sdmmc_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_boot.lisp)
    xspe_eval_test(nx_ccplex_rtc_i2c_pmc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_rtc_i2c_pmc.lisp)
    xspe_eval_test(nx_ccplex_mc_smmu_emc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mc_smmu_emc.lisp)
    xspe_eval_test(nx_ccplex_smp_sgi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_sgi.lisp)
    xspe_eval_test(nx_ccplex_nvgpu_mmio ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_nvgpu_mmio.lisp)
    xspe_eval_test(nx_ccplex_host1x_dc_vic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_host1x_dc_vic.lisp)
    xspe_eval_test(nx_ccplex_el1_el0_svc_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el1_el0_svc_mmu.lisp)
    xspe_eval_test(nx_ccplex_timer_gic_preempt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_timer_gic_preempt.lisp)
    xspe_eval_test(nx_ccplex_el0_ipc_sharedmem ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el0_ipc_sharedmem.lisp)
    xspe_eval_test(nx_ccplex_se_keyslot_sha_rng ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_keyslot_sha_rng.lisp)
    xspe_eval_test(nx_ccplex_tsec_pmc_keyload ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tsec_pmc_keyload.lisp)
    xspe_eval_test(nx_ccplex_car_emc_psci_smp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_car_emc_psci_smp.lisp)
    xspe_eval_test(nx_ccplex_nvgpu_host1x_syncpt_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_nvgpu_host1x_syncpt_irq.lisp)
    xspe_eval_test(nx_ccplex_horizon_kthread_futex ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_kthread_futex.lisp)
    xspe_eval_test(nx_ccplex_horizon_full_boot_chain ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_full_boot_chain.lisp)
    xspe_eval_test(nx_ccplex_dc_dsi_vsync_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_dc_dsi_vsync_irq.lisp)
    xspe_eval_test(nx_ccplex_apbdma_uart_spi_gpio_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_apbdma_uart_spi_gpio_irq.lisp)
    xspe_eval_test(nx_ccplex_xusb_dfll_dvfs ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_xusb_dfll_dvfs.lisp)
    xspe_eval_test(nx_ccplex_sdmmc_emmc_dma_gpt_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_emmc_dma_gpt_boot.lisp)
    xspe_eval_test(nx_ccplex_smmu_pt_fault_dma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smmu_pt_fault_dma.lisp)
    xspe_eval_test(nx_ccplex_horizon_mmu_el0_svc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_mmu_el0_svc.lisp)
    xspe_eval_test(nx_ccplex_se_rsa_kfuse_lock ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_rsa_kfuse_lock.lisp)
    xspe_eval_test(nx_ccplex_4core_smp_timer_sgi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_4core_smp_timer_sgi.lisp)
    xspe_eval_test(nx_ccplex_i2c_pmic_rtc_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_i2c_pmic_rtc_irq.lisp)
    xspe_eval_test(nx_ccplex_tmr_wdt_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tmr_wdt_irq.lisp)
    xspe_eval_test(nx_ccplex_soctherm_actmon_pwm_pinmux ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_soctherm_actmon_pwm_pinmux.lisp)
    xspe_eval_test(nx_ccplex_qspi_flash_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_qspi_flash_irq.lisp)
    xspe_eval_test(nx_ccplex_host1x_cdma_mlock_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_host1x_cdma_mlock_irq.lisp)
    xspe_eval_test(nx_ccplex_usb1_pd_alert_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_usb1_pd_alert_irq.lisp)
    xspe_eval_test(nx_ccplex_display_vic_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_display_vic_irq.lisp)
    xspe_eval_test(nx_ccplex_xusb_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_xusb_irq.lisp)
    xspe_eval_test(nx_ccplex_uartd_bt_hci_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_uartd_bt_hci_irq.lisp)
    xspe_eval_test(nx_ccplex_apbdma_uart_bc_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_apbdma_uart_bc_irq.lisp)
    xspe_eval_test(nx_ccplex_falcon_media_tsec_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_falcon_media_tsec_irq.lisp)
    xspe_eval_test(nx_ccplex_spi4_lsm6ds3h_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_spi4_lsm6ds3h_irq.lisp)
    xspe_eval_test(nx_ccplex_sdmmc4_adma2_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc4_adma2_irq.lisp)
    xspe_eval_test(nx_ccplex_sdmmc1_sdma_cd_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc1_sdma_cd_irq.lisp)
    xspe_eval_test(nx_ccplex_i2c_2_3_4_6_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_i2c_2_3_4_6_irq.lisp)
    xspe_eval_test(nx_ccplex_mc_emc_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mc_emc_irq.lisp)
    xspe_eval_test(nx_ccplex_spi2_spi3_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_spi2_spi3_irq.lisp)
    xspe_eval_test(nx_ccplex_sdmmc2_sdmmc3_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc2_sdmmc3_irq.lisp)
    xspe_eval_test(nx_ccplex_gpio_banks_masked_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gpio_banks_masked_irq.lisp)
    xspe_eval_test(nx_ccplex_dcb_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_dcb_irq.lisp)
    xspe_eval_test(nx_ccplex_se_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_irq.lisp)
    xspe_eval_test(nx_ccplex_tmr4_9_0_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tmr4_9_0_irq.lisp)
    xspe_eval_test(nx_ccplex_dc_host1x_syncpt_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_dc_host1x_syncpt_irq.lisp)
    xspe_eval_test(nx_ccplex_ape_fiq_mbox_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_ape_fiq_mbox_irq.lisp)
    xspe_eval_test(nx_ccplex_tz_sysctrl ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tz_sysctrl.lisp)
    xspe_eval_test(nx_ccplex_sysctr1_wdt_gpio6_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sysctr1_wdt_gpio6_irq.lisp)
    xspe_eval_test(nx_ccplex_lic_gpio2_uarte ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_lic_gpio2_uarte.lisp)
    xspe_eval_test(nx_ccplex_car_flow_fuse_evp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_car_flow_fuse_evp.lisp)
    xspe_eval_test(nx_ccplex_pmc_rtc_ape_misc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pmc_rtc_ape_misc.lisp)
    xspe_eval_test(nx_ccplex_apbdma_adv_ape_sema ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_apbdma_adv_ape_sema.lisp)
    xspe_eval_test(nx_ccplex_sor1_dpaux1_mipi_dsi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sor1_dpaux1_mipi_dsi.lisp)
    xspe_eval_test(nx_ccplex_gm20b_fecs_pmu_bar1 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gm20b_fecs_pmu_bar1.lisp)
    xspe_eval_test(nx_ccplex_irom_ipatch_usb1_fuse ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_irom_ipatch_usb1_fuse.lisp)
    xspe_eval_test(nx_ccplex_bus_qspi_dfll_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bus_qspi_dfll_edge.lisp)
    xspe_eval_test(nx_ccplex_se_ctx_save_tz_ns ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_ctx_save_tz_ns.lisp)
    xspe_eval_test(nx_ccplex_mc_emc_sdmmc_host1x_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mc_emc_sdmmc_host1x_edge.lisp)
    xspe_eval_test(nx_ccplex_flow_kfuse_actmon_adma_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_flow_kfuse_actmon_adma_edge.lisp)
    xspe_eval_test(nx_ccplex_lic_sema_media_misc_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_lic_sema_media_misc_edge.lisp)
    xspe_eval_test(nx_ccplex_tmr_wdt_rtc_uart_sysctr_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tmr_wdt_rtc_uart_sysctr_edge.lisp)
    xspe_eval_test(nx_ccplex_i2c_spi_sdmmc_xusb_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_i2c_spi_sdmmc_xusb_edge.lisp)
    xspe_eval_test(nx_ccplex_host1x_smmu_cdma_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_host1x_smmu_cdma_edge.lisp)
    xspe_eval_test(nx_ccplex_gm20b_irq_bar0_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gm20b_irq_bar0_edge.lisp)
    if(XSPE_ADSP)
        xspe_eval_test(nx_ccplex_adsp_smmu_irq_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
            ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
            ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_adsp_smmu_irq_edge.lisp)
    endif()
    xspe_eval_test(nx_ccplex_sdmmc_se_smmu_irq_edge ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_se_smmu_irq_edge.lisp)
    if(XSPE_BPMP)
        xspe_eval_test(nx_ccplex_bpmp_coldboot_smp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
            ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
            ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
            ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_coldboot_smp.lisp)
        if(XSPE_ADSP)
            xspe_eval_test(nx_ccplex_bpmp_adsp_3proc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
                ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
                ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
                ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_adsp_3proc.lisp)
        endif()
    endif()
    xspe_eval_test(nx_ccplex_gm20b_host1x_dc_timer ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gm20b_host1x_dc_timer.lisp)
    xspe_eval_test(nx_ccplex_el3_el2_el1_el0_tz ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el3_el2_el1_el0_tz.lisp)
    if(XSPE_BPMP)
        xspe_eval_test(nx_ccplex_bpmp_se_pkg_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
            ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
            ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
            ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_se_pkg_boot.lisp)
    endif()
    xspe_eval_test(nx_ccplex_smp_asid_mmu_gic ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_asid_mmu_gic.lisp)
    xspe_eval_test(nx_ccplex_mmu_perm_faults ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mmu_perm_faults.lisp)
    xspe_eval_test(nx_ccplex_exc_fpu_ctxswitch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_exc_fpu_ctxswitch.lisp)
    xspe_eval_test(nx_ccplex_at_dczva_excl_wfe ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_at_dczva_excl_wfe.lisp)
    xspe_eval_test(nx_ccplex_gic_prio_bpr_eoimode ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gic_prio_bpr_eoimode.lisp)
    xspe_eval_test(nx_ccplex_tz_secmon_fiq_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tz_secmon_fiq_irq.lisp)
    xspe_eval_test(nx_ccplex_el2_virt_timer ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el2_virt_timer.lisp)
    xspe_eval_test(nx_ccplex_el2_tge_tvm_trvm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el2_tge_tvm_trvm.lisp)
    if(XSPE_ADSP)
        xspe_eval_test(nx_ccplex_mc_smmu_multimaster_fault ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
            ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
            ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_mc_smmu_multimaster_fault.lisp)
    endif()
    xspe_eval_test(nx_ccplex_ttbr1_epd_tbi_split ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_ttbr1_epd_tbi_split.lisp)
    xspe_eval_test(nx_ccplex_el0_sctlr_cntkctl_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_el0_sctlr_cntkctl_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_cntkctl_jit_cache ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_cntkctl_jit_cache.lisp)
    xspe_eval_test(nx_ccplex_horizon_lazy_fpu_simd_ctx ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_lazy_fpu_simd_ctx.lisp)
    xspe_eval_test(nx_ccplex_horizon_align_brk_daif ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_align_brk_daif.lisp)
    xspe_eval_test(nx_ccplex_horizon_wfe_sev_pmu_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_wfe_sev_pmu_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_bicentennial_slice200 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_bicentennial_slice200.lisp)
    xspe_eval_test(nx_ccplex_horizon_pxn_wxn_tbi_epd ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_pxn_wxn_tbi_epd.lisp)
    xspe_eval_test(nx_ccplex_horizon_exc_undef_tsc_nested ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_exc_undef_tsc_nested.lisp)
    xspe_eval_test(nx_ccplex_horizon_spsel_excl_imo ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_spsel_excl_imo.lisp)
    xspe_eval_test(nx_ccplex_horizon_virq_vfiq_dual_timer ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_virq_vfiq_dual_timer.lisp)
    xspe_eval_test(nx_ccplex_horizon_milestone_slice205 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_milestone_slice205.lisp)
    xspe_eval_test(nx_ccplex_horizon_asid16_tlbi_aside1is ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_asid16_tlbi_aside1is.lisp)
    xspe_eval_test(nx_ccplex_wxn_align_sp_spsel ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_wxn_align_sp_spsel.lisp)
    xspe_eval_test(nx_ccplex_pmu_tpidr_contextidr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pmu_tpidr_contextidr.lisp)
    xspe_eval_test(nx_ccplex_tlbi_shootdown_cache ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_tlbi_shootdown_cache.lisp)
    xspe_eval_test(nx_ccplex_fpcr_fpsr_ieee754 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_fpcr_fpsr_ieee754.lisp)
    xspe_eval_test(nx_ccplex_wfe_wfi_traps_cache ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_wfe_wfi_traps_cache.lisp)
    xspe_eval_test(nx_ccplex_debug_brk_mdscr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_debug_brk_mdscr.lisp)
    xspe_eval_test(nx_ccplex_smp_timers_ppi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_timers_ppi.lisp)
    xspe_eval_test(nx_ccplex_smp_sgi_spinlock ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_smp_sgi_spinlock.lisp)
    xspe_eval_test(nx_ccplex_se_tz_keyslot_lock ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_tz_keyslot_lock.lisp)
    xspe_eval_test(nx_ccplex_se_keyunwrap_cmac_rsa ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_se_keyunwrap_cmac_rsa.lisp)
    xspe_eval_test(nx_ccplex_pmc_sema_tmr_lock ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pmc_sema_tmr_lock.lisp)
    xspe_eval_test(nx_ccplex_host1x_dc_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_host1x_dc_irq.lisp)
    xspe_eval_test(nx_ccplex_sdmmc_uart_rtc_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_sdmmc_uart_rtc_irq.lisp)
    xspe_eval_test(nx_ccplex_i2c_fuse_apbdma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_i2c_fuse_apbdma.lisp)
    xspe_eval_test(nx_ccplex_gpio_pwm_wdt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_gpio_pwm_wdt.lisp)
    xspe_eval_test(nx_ccplex_car_ape_evp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_car_ape_evp.lisp)
    xspe_eval_test(nx_ccplex_horizon_kernel_el0_svc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_kernel_el0_svc.lisp)
    xspe_eval_test(nx_ccplex_horizon_asid_switch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_asid_switch.lisp)
    xspe_eval_test(nx_ccplex_horizon_multiproc_ipc_sched ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_multiproc_ipc_sched.lisp)
    xspe_eval_test(nx_ccplex_horizon_demand_cow ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_demand_cow.lisp)
    xspe_eval_test(nx_ccplex_horizon_demand_cow_faults ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_demand_cow_faults.lisp)
    xspe_eval_test(nx_ccplex_horizon_smp_asid_shootdown ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_smp_asid_shootdown.lisp)
    xspe_eval_test(nx_ccplex_horizon_smp_tlbi_shootdown ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_smp_tlbi_shootdown.lisp)
    xspe_eval_test(nx_ccplex_horizon_smp_el0_preempt_ipi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_smp_el0_preempt_ipi.lisp)
    xspe_eval_test(nx_ccplex_horizon_4core_asid_broadcast ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_4core_asid_broadcast.lisp)
    xspe_eval_test(nx_ccplex_horizon_el3_el2_el1_el0_chain ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el3_el2_el1_el0_chain.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_smc_se ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_smc_se.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_sdmmc_host1x ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_sdmmc_host1x.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_i2c_rtc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_i2c_rtc.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_uart_dma_tmr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_uart_dma_tmr.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_gpio_fuse_wdt ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_gpio_fuse_wdt.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_car_ape_mc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_car_ape_mc.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_svc_smmu_pmc_sema ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_svc_smmu_pmc_sema.lisp)
    xspe_eval_test(nx_ccplex_horizon_soc_display_qspi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_soc_display_qspi.lisp)
    xspe_eval_test(nx_ccplex_horizon_soc_media_xusb ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_soc_media_xusb.lisp)
    xspe_eval_test(nx_ccplex_horizon_soc_gpu_dp_therm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_soc_gpu_dp_therm.lisp)
    xspe_eval_test(nx_ccplex_horizon_soc_sd1_dfll_mipi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_soc_sd1_dfll_mipi.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_fp_brk_recovery ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_fp_brk_recovery.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_wfi_jit_cntvct ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_wfi_jit_cntvct.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_uxn_tpidr_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_uxn_tpidr_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_sw_step_debug ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_sw_step_debug.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_hw_bp_wp_debug ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_hw_bp_wp_debug.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_tde_debug ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_tde_debug.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_tda_tpm_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_tda_tpm_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_virt_debug_milestone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_virt_debug_milestone.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_vpidr_ttlb ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_vpidr_ttlb.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_tacr_tpu_tpc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_tacr_tpu_tpc.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_tdz_tsw_tid3 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_tdz_tsw_tid3.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_tid1_tid2_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_tid1_tid2_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_full_trap_matrix_milestone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_full_trap_matrix_milestone.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_ap_ttbr1_isolation ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_ap_ttbr1_isolation.lisp)
    xspe_eval_test(nx_ccplex_horizon_l2_block_at_par ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_l2_block_at_par.lisp)
    xspe_eval_test(nx_ccplex_horizon_l1_block_af_epd0 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_l1_block_af_epd0.lisp)
    xspe_eval_test(nx_ccplex_horizon_vmalle1_mair_epd1 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_vmalle1_mair_epd1.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_mmu_hvc_el0 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_mmu_hvc_el0.lisp)
    xspe_eval_test(nx_ccplex_horizon_el3_el2_el1_mmu_stack ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el3_el2_el1_mmu_stack.lisp)
    xspe_eval_test(nx_ccplex_horizon_hcr_el2_traps ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_hcr_el2_traps.lisp)
    xspe_eval_test(nx_ccplex_horizon_hcr_el2_imo_virq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_hcr_el2_imo_virq.lisp)
    xspe_eval_test(nx_ccplex_horizon_scr_el3_irq_vfiq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_scr_el3_irq_vfiq.lisp)
    xspe_eval_test(nx_ccplex_horizon_gic_aiar_grp0_fiq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_gic_aiar_grp0_fiq.lisp)
    xspe_eval_test(nx_ccplex_horizon_gic_spi_affinity_prio ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_gic_spi_affinity_prio.lisp)
    xspe_eval_test(nx_ccplex_horizon_4core_sgi_filters_spi ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_4core_sgi_filters_spi.lisp)
    xspe_eval_test(nx_ccplex_horizon_4core_tlbi_aside1is_cntv ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_4core_tlbi_aside1is_cntv.lisp)
    xspe_eval_test(nx_ccplex_horizon_4core_milestone_slice210 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_4core_milestone_slice210.lisp)
    xspe_eval_test(nx_ccplex_horizon_full_virt_milestone160 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_full_virt_milestone160.lisp)
    xspe_eval_test(nx_ccplex_horizon_64k_granule_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_64k_granule_mmu.lisp)
    xspe_eval_test(nx_ccplex_horizon_16k_granule_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_16k_granule_mmu.lisp)
    xspe_eval_test(nx_ccplex_horizon_stage2_mmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_stage2_mmu.lisp)
    xspe_eval_test(nx_ccplex_horizon_stage2_iabt_at ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_stage2_iabt_at.lisp)
    xspe_eval_test(nx_ccplex_horizon_smp_stage2_vmid ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_smp_stage2_vmid.lisp)
    xspe_eval_test(nx_ccplex_horizon_stage2_64k_granule ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_stage2_64k_granule.lisp)
    xspe_eval_test(nx_ccplex_horizon_stage2_16k_granule ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_stage2_16k_granule.lisp)
    xspe_eval_test(nx_ccplex_horizon_el2_timer_pmu ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el2_timer_pmu.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_neon_crypto_crc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_neon_crypto_crc.lisp)
    xspe_eval_test(nx_ccplex_horizon_smp_sha_ldar_stage2 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_smp_sha_ldar_stage2.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_fpcr_fpsr_fma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_fpcr_fpsr_fma.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_neon_sat_perm ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_neon_sat_perm.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_excl_bitfield_mul ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_excl_bitfield_mul.lisp)
    xspe_eval_test(nx_ccplex_horizon_4core_stage2_vmid_milestone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_4core_stage2_vmid_milestone.lisp)
    xspe_eval_test(nx_ccplex_horizon_el0_crypto_crc_suite ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_el0_crypto_crc_suite.lisp)
    xspe_eval_test(nx_horizon_el0_fp_fma_round_slice212 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/horizon_el0_fp_fma_round_slice212.lisp)
    xspe_eval_test(nx_horizon_el0_neon_simd_slice213 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/horizon_el0_neon_simd_slice213.lisp)
    xspe_eval_test(nx_horizon_el0_alu_bitfield_excl_slice214 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/horizon_el0_alu_bitfield_excl_slice214.lisp)
    xspe_eval_test(nx_horizon_el0_isa_grand_milestone_slice215 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${CMAKE_CURRENT_LIST_DIR}/horizon_el0_isa_grand_milestone_slice215.lisp)
endif()
# The APE and its ADSP (src/sys/nx/soc/ape.lisp, src/sys/nx/adsp): reset lines,
# shared mailboxes, hardware semaphores, TSC latch, ARAM aperture, Cortex-A9
# execution, WFI reporting and private timer PPIs.
if(XSPE_ADSP)
    xspe_eval_test(nx_adsp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp.lisp)
    xspe_eval_test(nx_adsp_ptmr ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp_ptmr.lisp)
    xspe_eval_test(nx_adsp_wfi_l2c ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/adsp_wfi_l2c.lisp)
    xspe_eval_test(nx_ccplex_ape_adsp_mailbox_irq ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_ape_adsp_mailbox_irq.lisp)
endif()
# The BPMP (src/sys/nx/bpmp): ARM7TDMI execution from IRAM, FLOW_CTLR COP halt/wake,
# LIC COP IRQ delivery and EVP vector dispatch (UNVERIFIED live boot).
if(XSPE_BPMP)
    xspe_eval_test(nx_bpmp_step ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_step.lisp)
    xspe_eval_test(nx_bpmp_irq_wake ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_irq_wake.lisp)
    xspe_eval_test(nx_irom_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/irom_boot.lisp)
    xspe_eval_test(nx_emmc_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${CMAKE_CURRENT_LIST_DIR}/emmc_boot.lisp)
    xspe_eval_test(nx_pk11_reboot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/pk11_reboot.lisp)
    xspe_eval_test(nx_se_pmc_handoff ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/se_pmc_handoff.lisp)
    xspe_eval_test(nx_ccplex_handoff ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_handoff.lisp)
    xspe_eval_test(nx_ccplex_bpmp_sync ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_sync.lisp)
    xspe_eval_test(nx_ccplex_pkg1_pkg2_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_pkg1_pkg2_boot.lisp)
    xspe_eval_test(nx_ccplex_bpmp_lp0_sleep_wake ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_lp0_sleep_wake.lisp)
    xspe_eval_test(nx_ccplex_bpmp_coupled_ipc ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_coupled_ipc.lisp)
    xspe_eval_test(nx_ccplex_bpmp_smp_se_coldboot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_smp_se_coldboot.lisp)
    xspe_eval_test(nx_bpmp_horizon_el0_cold_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_horizon_el0_cold_boot.lisp)
    xspe_eval_test(nx_bpmp_horizon_4core_el0_cold_boot ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_horizon_4core_el0_cold_boot.lisp)
    xspe_eval_test(nx_ccplex_bpmp_stage2_soc_milestone ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_stage2_soc_milestone.lisp)
    xspe_eval_test(nx_ccplex_bpmp_pkg1_secmon_horizon_chain ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_bpmp_pkg1_secmon_horizon_chain.lisp)
    xspe_eval_test(nx_ccplex_horizon_milestone_slice195 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/ccplex_horizon_milestone_slice195.lisp)
    xspe_eval_test(nx_bpmp_ccplex_se_pmc_tmr_slice216 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_se_pmc_tmr_slice216.lisp)
    xspe_eval_test(nx_bpmp_ccplex_se_sha_fuse_i2c_slice217 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_se_sha_fuse_i2c_slice217.lisp)
    xspe_eval_test(nx_bpmp_ccplex_sdmmc_mc_rtc_slice218 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_sdmmc_mc_rtc_slice218.lisp)
    xspe_eval_test(nx_bpmp_ccplex_host1x_disp_gpio_slice219 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_host1x_disp_gpio_slice219.lisp)
    xspe_eval_test(nx_bpmp_ccplex_soc_grand_milestone_slice220 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_soc_grand_milestone_slice220.lisp)
    xspe_eval_test(nx_coldboot_5ctx_bpmp_el3_el2_el1_el0_slice221 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_5ctx_bpmp_el3_el2_el1_el0_slice221.lisp)
    xspe_eval_test(nx_coldboot_bpmp_smp4_el3_el1_el0_slice222 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_bpmp_smp4_el3_el1_el0_slice222.lisp)
    xspe_eval_test(nx_coldboot_bpmp_smp4_mmu_tlbi_cntv_slice223 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_bpmp_smp4_mmu_tlbi_cntv_slice223.lisp)
    xspe_eval_test(nx_coldboot_bpmp_smp4_asid_cow_smc_slice224 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_bpmp_smp4_asid_cow_smc_slice224.lisp)
    xspe_eval_test(nx_coldboot_bpmp_smp4_5ctx_grand_milestone_slice225 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_bpmp_smp4_5ctx_grand_milestone_slice225.lisp)
    xspe_eval_test(nx_bpmp_ccplex_car_apbmisc_wdt_pinmux_slice226 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_car_apbmisc_wdt_pinmux_slice226.lisp)
    xspe_eval_test(nx_bpmp_ccplex_se_cbc_ctr_rng_sb_slice227 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_se_cbc_ctr_rng_sb_slice227.lisp)
    xspe_eval_test(nx_bpmp_ccplex_se_ctr_cmac_keyunwrap_slice228 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_se_ctr_cmac_keyunwrap_slice228.lisp)
    xspe_eval_test(nx_bpmp_ccplex_i2c1_uart_pwm_dsi_slice229 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_i2c1_uart_pwm_dsi_slice229.lisp)
    xspe_eval_test(nx_bpmp_ccplex_crypto_periph_grand_milestone_slice230 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_ccplex_crypto_periph_grand_milestone_slice230.lisp)
    xspe_eval_test(nx_coldboot_el2_virt_stage2_cntvoff_slice231 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_el2_virt_stage2_cntvoff_slice231.lisp)
    xspe_eval_test(nx_coldboot_el2_s2_xn_at12_traps_slice232 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_el2_s2_xn_at12_traps_slice232.lisp)
    xspe_eval_test(nx_coldboot_el2_s2_virq_vfiq_cntp_slice233 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_el2_s2_virq_vfiq_cntp_slice233.lisp)
    xspe_eval_test(nx_coldboot_smp4_dual_vm_stage2_slice234 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_dual_vm_stage2_slice234.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_virt_grand_milestone_slice235 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_virt_grand_milestone_slice235.lisp)
    xspe_eval_test(nx_coldboot_smp4_el3_smc_monitor_slice236 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el3_smc_monitor_slice236.lisp)
    xspe_eval_test(nx_coldboot_smp4_debug_pmu_dczva_slice237 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_debug_pmu_dczva_slice237.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_crypto_crc_wfe_slice238 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_crypto_crc_wfe_slice238.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_neon_struct_tbl_sat_slice239 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_neon_struct_tbl_sat_slice239.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_full_arch_grand_milestone_slice240 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_full_arch_grand_milestone_slice240.lisp)
    xspe_eval_test(nx_coldboot_smp4_soc_host1x_smmu_dma_slice241 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_soc_host1x_smmu_dma_slice241.lisp)
    xspe_eval_test(nx_coldboot_smp4_soc_gm20b_xusb_ape_slice242 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_soc_gm20b_xusb_ape_slice242.lisp)
    xspe_eval_test(nx_coldboot_smp4_soc_tsec_emc_kfuse_sysctr_slice243 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_soc_tsec_emc_kfuse_sysctr_slice243.lisp)
    xspe_eval_test(nx_coldboot_smp4_soc_multibus_i2c_spi_uart_sdmmc_slice244 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_soc_multibus_i2c_spi_uart_sdmmc_slice244.lisp)
    xspe_eval_test(nx_coldboot_smp4_soc_full_tegra_grand_milestone_slice245 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_soc_full_tegra_grand_milestone_slice245.lisp)
    xspe_eval_test(nx_coldboot_smp4_gic_targeted_spi_dispatch_slice246 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_gic_targeted_spi_dispatch_slice246.lisp)
    xspe_eval_test(nx_coldboot_smp4_gic_prio_pmr_sgi_filters_slice247 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_gic_prio_pmr_sgi_filters_slice247.lisp)
    xspe_eval_test(nx_coldboot_smp4_timer_ppi_gic_active_slice248 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_timer_ppi_gic_active_slice248.lisp)
    xspe_eval_test(nx_coldboot_smp4_mmu_perm_asid_tlbi_slice249 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_mmu_perm_asid_tlbi_slice249.lisp)
    xspe_eval_test(nx_coldboot_smp4_gic_timer_mmu_grand_milestone_slice250 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_gic_timer_mmu_grand_milestone_slice250.lisp)
    xspe_eval_test(nx_coldboot_smp4_atomics_excl_ringbuf_slice251 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_atomics_excl_ringbuf_slice251.lisp)
    xspe_eval_test(nx_coldboot_smp4_fp64_fpcr_cptr_trap_slice252 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_fp64_fpcr_cptr_trap_slice252.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_bitfield_muldiv_cond_slice253 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_bitfield_muldiv_cond_slice253.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_s2_fault_hpfar_tlbi_slice254 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_s2_fault_hpfar_tlbi_slice254.lisp)
    xspe_eval_test(nx_coldboot_smp4_isa_el2_s2_grand_milestone_slice255 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_isa_el2_s2_grand_milestone_slice255.lisp)
    xspe_eval_test(nx_coldboot_smp4_at_par_el1_align_fault_slice256 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_at_par_el1_align_fault_slice256.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_traps_tsc_twi_tfp_slice257 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_traps_tsc_twi_tfp_slice257.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_cnthp_cntvoff_irq_slice258 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_cnthp_cntvoff_irq_slice258.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_virq_vfiq_injection_slice259 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_virq_vfiq_injection_slice259.lisp)
    xspe_eval_test(nx_coldboot_smp4_el2_hypervisor_grand_milestone_slice260 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el2_hypervisor_grand_milestone_slice260.lisp)
    xspe_eval_test(nx_coldboot_smp4_el3_smc_world_switch_cntps_slice261 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el3_smc_world_switch_cntps_slice261.lisp)
    xspe_eval_test(nx_coldboot_smp4_debug_hw_bp_wp_ss_brk_slice262 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_debug_hw_bp_wp_ss_brk_slice262.lisp)
    xspe_eval_test(nx_coldboot_smp4_pmu_user_trap_tpidrro_dczva_slice263 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_pmu_user_trap_tpidrro_dczva_slice263.lisp)
    xspe_eval_test(nx_coldboot_smp4_neon_adv_widen_narrow_bsl_slice264 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_neon_adv_widen_narrow_bsl_slice264.lisp)
    xspe_eval_test(nx_coldboot_smp4_el3_debug_pmu_neon_grand_milestone_slice265 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_el3_debug_pmu_neon_grand_milestone_slice265.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_crc32_crypto_ext_slice266 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_crc32_crypto_ext_slice266.lisp)
    xspe_eval_test(nx_coldboot_smp4_a64_neon_permute_fp_convert_slice267 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_a64_neon_permute_fp_convert_slice267.lisp)
    xspe_eval_test(nx_coldboot_smp4_pkg1_exosphere_horizon_boot_slice268 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_pkg1_exosphere_horizon_boot_slice268.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_ipc_kthread_futex_slice269 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_ipc_kthread_futex_slice269.lisp)
    xspe_eval_test(nx_coldboot_smp4_pkg1_exosphere_horizon_crypto_neon_ipc_milestone_slice270 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_pkg1_exosphere_horizon_crypto_neon_ipc_milestone_slice270.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_asid_shm_ipc_slice271 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_asid_shm_ipc_slice271.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_preempt_kthread_sched_slice272 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_preempt_kthread_sched_slice272.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_event_wait_sync_timeout_slice273 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_event_wait_sync_timeout_slice273.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_mutex_querymem_tick_slice274 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_mutex_querymem_tick_slice274.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_kernel_grand_milestone_slice275 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_kernel_grand_milestone_slice275.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_tegra_se_host1x_syncpt_slice276 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_tegra_se_host1x_syncpt_slice276.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_tegra_se_aes_sha_rtc_slice277 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_tegra_se_aes_sha_rtc_slice277.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_tegra_se_ctr_ecb_gpio_car_slice278 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_tegra_se_ctr_ecb_gpio_car_slice278.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_tegra_sdmmc_i2c_uart_mc_slice279 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_tegra_sdmmc_i2c_uart_mc_slice279.lisp)
    xspe_eval_test(nx_coldboot_smp4_tegra_soc_crypto_drivers_grand_milestone_slice280 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_tegra_soc_crypto_drivers_grand_milestone_slice280.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_setmemperm_ro_fault_tlbi_slice281 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_setmemperm_ro_fault_tlbi_slice281.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_wx_nro_jit_uxn_iabt_slice282 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_wx_nro_jit_uxn_iabt_slice282.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_demand_fault_tmem_unmap_slice283 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_demand_fault_tmem_unmap_slice283.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_codemem_alias_brk_exc_slice284 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_codemem_alias_brk_exc_slice284.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_vm_wx_jit_exc_grand_milestone_slice285 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_vm_wx_jit_exc_grand_milestone_slice285.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_condvar_pwk_prodcons_slice286 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_condvar_pwk_prodcons_slice286.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_named_port_session_ipc_slice287 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_named_port_session_ipc_slice287.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_reply_and_receive_server_slice288 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_reply_and_receive_server_slice288.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_accept_session_move_handle_ipc_slice289 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_accept_session_move_handle_ipc_slice289.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_ipc_sync_grand_milestone_slice290 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_ipc_sync_grand_milestone_slice290.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_thread_lifecycle_affinity_slice291 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_thread_lifecycle_affinity_slice291.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_heap_mapmem_procnum_reset_slice292 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_heap_mapmem_procnum_reset_slice292.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_thread_activity_context_debug_slice293 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_thread_activity_context_debug_slice293.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_physmem_shm_getinfo_slice294 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_physmem_shm_getinfo_slice294.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_os_thread_mem_grand_milestone_slice295 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_os_thread_mem_grand_milestone_slice295.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_userbuf_ipc_named_port_slice296 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_userbuf_ipc_named_port_slice296.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_shm_ro_fault_querymem_tmem_slice297 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_shm_ro_fault_querymem_tmem_slice297.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_codemem_jit_memattr_slice298 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_codemem_jit_memattr_slice298.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_resource_limit_break_slice299 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_resource_limit_break_slice299.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_kernel_grand_milestone_slice300 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_kernel_grand_milestone_slice300.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_create_start_terminate_process_slice301 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_create_start_terminate_process_slice301.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_debug_active_process_rw_mem_slice302 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_debug_active_process_rw_mem_slice302.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_debug_thread_ctx_query_mem_slice303 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_debug_thread_ctx_query_mem_slice303.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_ipc_shm_slice304 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_ipc_shm_slice304.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_spl_se_crypto_ipc_slice306 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_spl_se_crypto_ipc_slice306.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_nvdrv_host1x_fuse_ipc_slice307 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_nvdrv_host1x_fuse_ipc_slice307.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_fs_sdmmc_se_ipc_slice308 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_fs_sdmmc_se_ipc_slice308.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_ldr_smc_jit_ipc_slice309 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_ldr_smc_jit_ipc_slice309.lisp)
    xspe_eval_test(nx_coldboot_smp4_horizon_cross_asid_sysmodules_grand_milestone_slice310 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_A64} ${XSPE_A32} ${XSPE_HORIZON} ${nx_t_machine}
        ${XSPE_DEV} ${XSPE_GIC} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_BT} ${XSPE_GPIO} ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA}
        ${XSPE_SOC} ${XSPE_CCPLEX} ${XSPE_ADSP} ${CMAKE_CURRENT_LIST_DIR}/bpmp_present_stub.lisp
        ${XSPE_BPMP} ${CMAKE_CURRENT_LIST_DIR}/coldboot_smp4_horizon_cross_asid_sysmodules_grand_milestone_slice310.lisp)
endif()
# The NVN hooks' layer in hle (src/sys/nx/nvn, loaded through src/os/horizon/nn):
# per-call-family tests checking the Maxwell methods emitted and their execution
# through src/isa/sm53 and os/horizon/nn's single hook mechanism.
set(XSPE_LISP_SAVED ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/os/horizon/files.cmake)
set(nx_nvn_hz ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/os/horizon/kernel/files.cmake)
set(nx_nvn_kern ${XSPE_LISP})
# 32-bit Horizon (AArch32, NPDM is64 = 0) execution, SVC ABI, Thumb interworking, and ELF32 MOD0/relocation
# Always splice src/isa/arm/a32/wide.lisp before defa.lisp so nx_a32proc runs on every build (not only XSPE_A32_WIDE).
set(nx_a32_wide ${XSPE_A32})
list(REMOVE_ITEM nx_a32_wide "${PROJECT_SOURCE_DIR}/src/isa/arm/a32/bus.lisp")
if(NOT "${PROJECT_SOURCE_DIR}/src/isa/arm/a32/wide.lisp" IN_LIST nx_a32_wide)
    list(FIND nx_a32_wide "${PROJECT_SOURCE_DIR}/src/isa/arm/a32/defa.lisp" _nx_a32_defa_idx)
    if(_nx_a32_defa_idx GREATER_EQUAL 0)
        list(INSERT nx_a32_wide ${_nx_a32_defa_idx} "${PROJECT_SOURCE_DIR}/src/isa/arm/a32/wide.lisp")
    endif()
endif()
if(XSPE_A32 AND XSPE_DEV_GPU_NVGPU_GM20B)
    xspe_eval_test(nx_a32proc ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_A64_EL0} ${nx_a32_wide}
        ${XSPE_NVMME_MME} ${XSPE_DEV_GPU_NVGPU_GM20B} ${nx_nvn_hz} ${nx_nvn_kern}
        ${CMAKE_CURRENT_LIST_DIR}/a32proc.lisp)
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
