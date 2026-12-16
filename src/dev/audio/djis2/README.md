# DJI Sparrow 2 (`src/dev/audio/djis2/`)

Memory-mapped controller, CPM DMA engine, and 4-channel PCM mixer for the DJI Sparrow 2 (`djis2`) CEVA-X audio/radio DSP, derived from [dev](file:../../dev/README.md) (`(:include dev)`) and using core's abstract audio bank and Q15 mixing arithmetic (`DEFAUDBANK`, `AUD-Q15`, `AUD-SAT16`).

## Registers (32-bit MMIO)
- `0x00` `ID` (RO `0x4500131F`), `0x04` `CTRL` (enable, self-clearing soft reset, dsp-run, sat-disable).
- `0x08`..`0x10` Program DMA (`PDMA_EXT`, `PDMA_INT`, `PDMA_CTRL`; clears busy bit 29, raises `IRQ_PDMA` bit 0).
- `0x1C`..`0x24` Data DMA (`DDMA_EXT`, `DDMA_INT`, `DDMA_CTRL`; bit 30 selects `ext -> dmem` vs `dmem -> ext`, clears busy bit 29, raises `IRQ_DDMA` bit 1).
- `0x30` `IRQ_STAT` (W1C: `PDMA`, `DDMA`, `FRAME`, `TRAP3`), `0x34` `IRQ_MASK` (drives `dev-irq`).
- `0x40` `RATE` (Hz, default `48000`), `0x44` `MASTER_GAIN` (Q15, default `0x7FFF`).
- `0x50 + ch * 0x10` (`ch` 0..3): `CH_CTRL` (bit 0 enable, bit 1 loop), `CH_BASE`, `CH_LEN`, `CH_GAIN`.
