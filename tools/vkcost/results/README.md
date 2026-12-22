# vkcost results

Each card's results, by what was measured:

    <vendor>/<family>/<chip>/<device>/<driver>/v<case set>/<run>/

- `vendor`: `amd`, `nvidia`, `intel`, `apple`... (from the vendorID);
- `family` and `chip`: `src/isa/vk/gpus.lisp`'s, in lower case (`rdna2/navi22`, `ada/ad102`); a chip the table lacks is
  `unknown/<vendorID>-<deviceID>`;
- `device`: the device under its chip, by what identifies it, not by a name it is sold under: its deviceID and PCI
  revision in lower-case hex (`73df-c5`; the deviceID alone where the system gives no revision); a phone, which has
  no PCI revision, by its SoC (`device.txt`'s `android:` line, `ro.soc.model`: `sm6115`). The name a card or phone
  is sold under stays as information: `device.txt`'s `device:` and `android:` lines and the index's `product`;
- `driver`: `device.txt`'s `driver-id:`, the driver's short name from its VkDriverId (`radv`, `amdvlk`, `nvidia`,
  `nvk`, `qualcomm`, `turnip`, `anv`...): a command costs what the driver makes of it as much as what the chip does;
- `v<case set>`: `device.txt`'s `vkcost: ... cases N` (../README.md, "Versions"). A new folder only for a new case
  set; runs again on the same case set and setup take the place of the old files, which git keeps;
- `run`: `reference/` is the five runs a cost model takes; another name says what differs (`cold/`, the whole machine)
  or what it studies (`dispatch-barrier/`); `missing/` the cases an older case set's folder lacks (`vkcost
  --missing-from`, ../README.md "Completing older results"), whose `report.md` and index row name the folder they
  complete (`missing` (completes `v1/reference`) in the column of runs). `report.md` beside the runs says which run is which and what stands out.

`aggregate.py` says the folder of the runs it joins. When a run was made is data, not a name: `device.txt`'s
`measured:` (ISO 8601, UTC; a join gives its first and last run's). A chip has many products, and a deviceID can too:
1002:73df is an RX 6700, 6700 XT, 6750 XT, 6750 GRE, 6700M, 6800M or a TDC-235, which the PCI revision tells apart (libdrm's
`amdgpu.ids`; `device.txt`'s `ids:` line, where the system gives it). Results go by device; a cost model goes by
chip (`navi22` takes `73df-c5`'s reference under RADV). The revision does not choose a model: the costs are the
chip's. The driver does not choose one today either; a model of a chip under one driver is possible later, its
results being apart already.

| vendor | family | chip | product | deviceID:revision | cases | measured | driver | folder | runs | model |
|---|---|---|---|---|---|---|---|---|---|---|
| amd | GCN5 | RAVEN | AMD Radeon Vega 8 (Ryzen 5 3550H) | 1002:15d8:c2 | 2 | 2026-12-20 | radv Mesa 26.3.2 | `amd/gcn5/raven/15d8-c2/radv/v2` | `reference` | `raven` |
| amd | RDNA2 | NAVI22 | AMD Radeon RX 6700 XT | 1002:73df:c5 | 1 | 2026-12-05 | radv Mesa 26.2.6 | `amd/rdna2/navi22/73df-c5/radv/v1` | `reference`, `cold` | |
| amd | RDNA2 | NAVI22 | AMD Radeon RX 6700 XT | 1002:73df:c5 | 2 | 2026-12-20 | radv Mesa 26.2.6 | `amd/rdna2/navi22/73df-c5/radv/v2` | `reference`, `dispatch-barrier` (2026-12-05) | `navi22` |
| amd | RDNA2 | RAPHAEL_MENDOCINO | AMD Radeon 610M (Ryzen 9 9950X3D) | 1002:13c0:c9 | 2 | 2026-12-11 | radv Mesa 26.3.1 | `amd/rdna2/raphael_mendocino/13c0-c9/radv/v2` | `reference` | `raphael` |
| amd | RDNA2 | RAPHAEL_MENDOCINO | AMD Radeon(TM) Graphics (Granite Ridge) | 1002:13c0:cb | 2 | 2026-12-21 | AMD proprietary driver 26.12.1 | `amd/rdna2/raphael_mendocino/13c0-cb/amd/v2` | `reference` | |
| amd | RDNA2 | VANGOGH | AMD Custom GPU 0932 (Steam Deck) | 1002:1435:ae | 2 | 2026-12-20 | radv Mesa 26.2.0-devel | `amd/rdna2/vangogh/1435-ae/radv/v2` | `reference` | `vangogh` |
| amd | RDNA3 | NAVI31 | AMD Radeon RX 7900 XT | 1002:744c:cc | 2 | 2026-12-21 | radv Mesa 26.3.1 | `amd/rdna3/navi31/744c-cc/radv/v2` | `reference` | `navi31` |
| amd | RDNA3 | NAVI32 | AMD Radeon RX 7800 XT | 1002:747e:c8 | 2 | 2026-12-20 | radv Mesa 26.3.1 | `amd/rdna3/navi32/747e-c8/radv/v2` | `reference` | `navi32` |
| amd | RDNA4 | GFX1201 | AMD Radeon RX 9070 XT | 1002:7550:c0 | 2 | 2026-12-05 | radv Mesa 26.3.1 | `amd/rdna4/gfx1201/7550-c0/radv/v2` | `reference` | |
| amd | RDNA4 | GFX1200 | AMD Radeon RX 9060 XT | 1002:7590:c0 | 2 | 2026-12-06 | radv Mesa 26.3.1 | `amd/rdna4/gfx1200/7590-c0/radv/v2` | `reference` | |
| nvidia | Ada | AD102 | NVIDIA GeForce RTX 4090 | 10de:2684:a1 | 1 | 2026-12-05 | NVIDIA 621.01 | `nvidia/ada/ad102/2684-a1/nvidia/v1` | `reference` | |
| nvidia | Ada | AD102 | NVIDIA GeForce RTX 4090 | 10de:2684:a1 | 2 | 2026-12-07 | NVIDIA 621.01 | `nvidia/ada/ad102/2684-a1/nvidia/v2` | `reference` | `ad102` |
| nvidia | Ada | AD104 | NVIDIA L4 | 10de:27b8:a1 | 2 | 2026-12-06 | NVIDIA 580.196.07 | `nvidia/ada/ad104/27b8-a1/nvidia/v2` | `reference` | |
| nvidia | Ampere | GA104 | NVIDIA GeForce RTX 3060 Ti | 10de:2489:a1 | 2 | 2026-12-20 | NVIDIA 620.85.02 | `nvidia/ampere/ga104/2489-a1/nvidia/v2` | `reference` | `ga104` |
| nvidia | Pascal | GP107 | NVIDIA GeForce GTX 1050 | 10de:1c91:a1 | 2 | 2026-12-20 | NVIDIA 580.196.11 | `nvidia/pascal/gp107/1c91-a1/nvidia/v2` | `reference` | `gp107` |
| nvidia | Turing | TU104 | Tesla T4 | 10de:1eb8:a1 | 2 | 2026-12-06 | NVIDIA 580.196.07 | `nvidia/turing/tu104/1eb8-a1/nvidia/v2` | `reference` | |
| qualcomm | Adreno6 | ADRENO610 | POCO M3 (Adreno 610) | 5143:6010000 | 1 | 2026-12-05 | PurpleVK public driver PurpleVK 26.3.0-devel | `qualcomm/adreno6/adreno610/sm6115/turnip/v1` | `reference` | |
| qualcomm | Adreno6 | ADRENO610 | POCO M3 (Adreno 610) | 5143:6010000 | 2 | 2026-12-06 | PurpleVK public driver PurpleVK 26.3.0-devel | `qualcomm/adreno6/adreno610/sm6115/turnip/v2` | `missing` (completes `v1/reference`) | |
| qualcomm | Adreno8 | ADRENO830 | POCO F8 Pro (Adreno 830) | 5143:44050001 | 2 | 2026-12-05 | Qualcomm Technologies Inc. Adreno Vulkan Driver | `qualcomm/adreno8/adreno830/sm8750/qualcomm/v2` | `reference` | |
| qualcomm | Adreno8 | ADRENO830 | POCO F8 Pro (Adreno 830) | 5143:44050001 | 2 | 2026-12-05 | PurpleVK public driver PurpleVK 26.3.0-devel | `qualcomm/adreno8/adreno830/sm8750/turnip/v2` | `reference` | |
| intel | Gen12 | RPL | Intel(R) Graphics (RPL-S) | 8086:a780:04 | 2 | 2026-12-22 | Intel open-source Mesa driver Mesa 26.3.1 | `intel/gen12/rpl/a780-04/anv/v2` | `reference` | |
| intel | Gen9 | KBL_GT2 | Intel HD Graphics 620 | 8086:5921:06 | 2 | 2026-12-05 | Intel open-source Mesa driver Mesa 26.1.8 | `intel/gen9/kbl_gt2/5921-06/anv/v2` | `reference` | |
| intel | Gen8 | BDW_GT2 | Intel HD Graphics 5500 | 8086:1616:09 | 2 | 2026-12-05 | Intel open-source Mesa driver Mesa 26.1.8 | `intel/gen8/bdw_gt2/1616-09/anv/v2` | `reference` | |

The test `vkcost_scripts` holds this table to the folders: a row for every `v<case set>` folder, its runs, and each
run's `device.txt` (case set, deviceID, revision, date, driver) and folder by the rule above. A run's `device.txt`
from before a line existed carries it marked as added, with its source.
