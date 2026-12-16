# SPDX-License-Identifier: GPL-3.0-or-later
# Tegra's blocks (src/dev/soc/tegra) and the families they derive from, in a
# build with them (the nx machine's lle mode): I2C with the PMIC,
# GPIO, MC and EMC, SDMMC with an SD card, DC, DSI, SE, TSEC.
if(XSPE_TEGRA)
    xspe_eval_test(dev_tegra ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/tegra.lisp)
    xspe_eval_test(dev_tegra_w8 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/w8_tegra.lisp)
    xspe_eval_test(dev_tegra_w10 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/w10_tegra.lisp)
    xspe_eval_test(dev_tegra_w12 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/w12_tegra.lisp)
    xspe_eval_test(dev_tegra_se_sha512 ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/se_sha512.lisp)
    xspe_eval_test(dev_tegra_se_rsa ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/se_rsa.lisp)
    xspe_eval_test(dev_tegra_dc_win ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/dc_win.lisp)
    xspe_eval_test(dev_tegra_apbdma_wrap ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/apbdma_wrap.lisp)
    xspe_eval_test(dev_tegra_spi_dma ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO} ${XSPE_FB}
        ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/spi_dma.lisp)
endif()
# Tegra's UART (uart.lisp) on a serial line (src/dev/io/serial) with its far end driven by hand: the reset values,
# Horizon's sequence on UART-D, the FIFOs and their triggers, RTS/CTS flow control, the RX timeout and EORD,
# loopback, 16450 mode
if(XSPE_TEGRA AND XSPE_SERIAL)
    xspe_eval_test(dev_uart ${XSPE_CORE} ${XSPE_LIB} ${XSPE_DEV} ${XSPE_I2C} ${XSPE_SPI} ${XSPE_SERIAL} ${XSPE_GPIO}
        ${XSPE_FB} ${XSPE_BLK} ${XSPE_SDCARD} ${XSPE_SDHCI} ${XSPE_TEGRA} ${CMAKE_CURRENT_LIST_DIR}/uart.lisp)
endif()
