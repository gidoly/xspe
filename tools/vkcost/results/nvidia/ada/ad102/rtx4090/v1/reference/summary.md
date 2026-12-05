
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 150 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 175 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 188 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 184 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 1180 ns (N=4096) | 1166 ns..1199 ns | 2208 ns | 1186 ns | 355 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 187 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 185 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 313 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 154 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 167 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 570 ns (N=4096) | 569 ns..572 ns | 608 ns | 572 ns | 28 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 1152 ns (N=4096) | 1150 ns..1158 ns | 2112 ns | 1153 ns | 324 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 571 ns (N=4096) | 571 ns..572 ns | 608 ns | 573 ns | 29 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 166 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 152 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 156 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 571 ns (N=4096) | 569 ns..572 ns | 608 ns | 573 ns | 295 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 513 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 171 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 166 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 578 ns (N=4096) | 577 ns..580 ns | 608 ns | 577 ns | 266 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 1021 ns (N=4096) | 1020 ns..1023 ns | 1360 ns | 1023 ns | 228 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 140 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 157 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 185 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 169 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 132 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 169 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 211 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 1021 ns (N=4096) | 1020 ns..1023 ns | 1344 ns | 1023 ns | 226 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 137 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 129 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 154 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 130 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 124 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 571 ns (N=4096) | 571 ns..573 ns | 608 ns | 573 ns | 23 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 131 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 143 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 571 ns (N=4096) | 571 ns..575 ns | 608 ns | 572 ns | 24 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 157 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 187 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 253 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 1021 ns (N=4096) | 1020 ns..1027 ns | 1344 ns | 1023 ns | 216 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 1023 ns (N=4096) | 1022 ns..1025 ns | 1344 ns | 1024 ns | 249 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 2.50 ms (N=64) | 2.50 ms..2.50 ms | 2.50 ms | 2.50 ms | 149 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 19 ns (N=4096) | 19 ns..19 ns | 608 ns | 19 ns | 93 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 4211 ns (N=4096) | 4211 ns..4241 ns | 10.4 us | 4210 ns | 94 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 23 ns (N=4096) | 23 ns..23 ns | 608 ns | 22 ns | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 860 ns (N=4096) | 860 ns..860 ns | 11.9 us | 858 ns | 104 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 20 ns (N=4096) | 20 ns..20 ns | 128 ns | 20 ns | 35 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 263 ns (N=4096) | 263 ns..263 ns | 1248 ns | 263 ns | 90 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 80.6 us (N=1024) | 75.5 us..101.7 us | 157.1 us | 80.1 us | 96 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 67.5 us (N=4096) | 67.5 us..67.5 us | 67.7 us | 67.5 us | 95 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 19 ns (N=4096) | 19 ns..19 ns | 128 ns | 19 ns | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 162.1 us (N=1024) | 162.1 us..162.1 us | 161.6 us | 162.1 us | 114 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 2.50 ms (N=64) | 2.50 ms..2.50 ms | 2.50 ms | 2.50 ms | 144 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 1.08 ms (N=256) | 1.08 ms..1.08 ms | 1.08 ms | 1.08 ms | 111 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 21 ns (N=4096) | 21 ns..21 ns | 624 ns | 20 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 263 ns (N=4096) | 263 ns..263 ns | 448 ns | 263 ns | 34 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 4210 ns (N=4096) | 4210 ns..4210 ns | 4480 ns | 4210 ns | 95 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 263 ns (N=4096) | 263 ns..263 ns | 448 ns | 263 ns | 93 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 23 ns (N=4096) | 22 ns..23 ns | 128 ns | 23 ns | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 7861 ns (N=4096) | 7861 ns..7862 ns | 158.9 us | 7827 ns | 105 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 8.7 ns (N=4096) | 8.7 ns..8.7 ns | 576 ns | 8.6 ns | 34 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 7827 ns (N=4096) | 7827 ns..7828 ns | 9696 ns | 7827 ns | 105 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 858 ns (N=4096) | 858 ns..858 ns | 2784 ns | 858 ns | 107 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 263 ns (N=4096) | 263 ns..263 ns | 1248 ns | 263 ns | 34 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 8.6 ns (N=4096) | 8.6 ns..8.6 ns | 128 ns | 8.6 ns | 35 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 208 ns (N=4096) | 207 ns..227 ns | 0.0 ns | 208 ns | 42 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 102 ns (N=4096) | 101 ns..102 ns | 768 ns | 101 ns | 125 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 4072 ns (N=4096) | 4065 ns..4075 ns | 5200 ns | 4071 ns | 293 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 2904 ns (N=4096) | 2903 ns..2905 ns | 3968 ns | 2903 ns | 289 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 563 ns (N=4096) | 562 ns..563 ns | 0.0 ns | 563 ns | 75 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 76.1 us (N=1024) | 76.0 us..76.1 us | 68.2 us | 76.1 us | 128 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 11.1 us (N=4096) | 11.1 us..11.1 us | 12.3 us | 11.1 us | 293 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 16.1 us (N=4096) | 15.8 us..16.8 us | 6336 ns | 15.5 us | 126 ns |
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 3347 ns (N=4096) | 3347 ns..9059 ns | 1184 ns | 3348 ns | 128 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 1653 ns (N=4096) | 1651 ns..1671 ns | 992 ns | 1650 ns | 126 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 6214 ns (N=4096) | 6198 ns..6218 ns | 7296 ns | 6212 ns | 295 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 6420 ns (N=4096) | 6415 ns..6424 ns | 7536 ns | 6423 ns | 290 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 4138 ns (N=4096) | 4137 ns..4153 ns | 5216 ns | 4142 ns | 294 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 2821 ns (N=4096) | 2807 ns..2823 ns | 3984 ns | 2820 ns | 290 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 571 ns (N=4096) | 570 ns..579 ns | 1520 ns | 570 ns | 194 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 12 ns (N=4096) | 12 ns..13 ns | 0.0 ns | 12 ns | 42 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 6486 ns (N=4096) | 6359 ns..7254 ns | 7904 ns | 6322 ns | 291 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | 2.5 ns (N=4096) | 2.2 ns..2.5 ns | 0.0 ns | 2.7 ns | 26 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 3.0 ns (N=4096) | 2.8 ns..3.1 ns | 0.0 ns | 2.8 ns | 27 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | 82 ns (N=4096) | 82 ns..82 ns | 0.0 ns | 82 ns | 181 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 158 ns (N=4096) | 158 ns..162 ns | 1952 ns | 158 ns | 235 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 3.8 ns (N=4096) | 3.5 ns..4.0 ns | 0.0 ns | 3.7 ns | 28 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.5 ns | 0.0 ns | 2.3 ns | 24 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | 1.0 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 1.0 ns | 13 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 76 ns | 181 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 117 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 2.8 ns (N=4096) | 2.8 ns..3.0 ns | 0.0 ns | 2.7 ns | 33 ns |
| vkCmdPushConstants | 128 B | trivial | 7.8 ns (N=4096) | 7.8 ns..8.0 ns | 0.0 ns | 7.7 ns | 20 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 6.7 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 13 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.2 ns | 0.0 ns | 2.2 ns | 121 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | 10 ns (N=4096) | 9.8 ns..10 ns | 0.0 ns | 10 ns | 41 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.0 ns | 0.0 ns | 4.0 ns | 20 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 32 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 3.1 ns (N=4096) | 3.0 ns..3.2 ns | 0.0 ns | 3.0 ns | 30 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 5.8 ns (N=4096) | 5.5 ns..5.8 ns | 0.0 ns | 5.5 ns | 29 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 78 ns..78 ns | 0.0 ns | 78 ns | 209 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | 1.8 ns (N=4096) | 1.5 ns..1.8 ns | 0.0 ns | 1.8 ns | 6.6 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 4.5 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.3 ns | 43 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | 5.4 ns (N=4096) | 5.2 ns..5.5 ns | 0.0 ns | 5.5 ns | 7.4 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.1 ns | 0.0 ns | 4.0 ns | 10 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | 7.5 ns (N=4096) | 7.2 ns..7.5 ns | 0.0 ns | 7.7 ns | 35 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | 1.5 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.5 ns | 9.3 ns |
| vkCmdPushConstants | 4 B | trivial | 1.2 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.3 ns | 15 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 78 ns..78 ns | 0.0 ns | 77 ns | 209 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 35 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 107 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | 2.2 ns (N=4096) | 2.2 ns..2.5 ns | 0.0 ns | 2.3 ns | 19 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | 0.4 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.5 ns | 4.8 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 3.2 ns (N=4096) | 3.1 ns..3.5 ns | 0.0 ns | 3.0 ns | 35 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 178 ns (N=4096) | 178 ns..180 ns | 2016 ns | 178 ns | 389 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.5 ns..0.5 ns | 0.0 ns | 0.7 ns | 8.4 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.8 ns..4.0 ns | 0.0 ns | 3.7 ns | 29 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 2.2 ns (N=4096) | 2.0 ns..2.2 ns | 0.0 ns | 2.3 ns | 24 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 8.8 ns (N=4096) | 8.6 ns..8.9 ns | 0.0 ns | 8.7 ns | 41 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 4.0 ns (N=4096) | 4.0 ns..4.2 ns | 0.0 ns | 4.0 ns | 41 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 6.5 ns (N=4096) | 6.5 ns..6.8 ns | 0.0 ns | 6.3 ns | 34 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 156 ns (N=4096) | 156 ns..159 ns | 2016 ns | 156 ns | 208 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 7.2 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 1.0 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 1.0 ns | 5.8 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 14 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 2.8 ns (N=4096) | 2.5 ns..2.9 ns | 0.0 ns | 2.7 ns | 28 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.2 ns..2.5 ns | 0.0 ns | 2.3 ns | 28 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 11 ns (N=4096) | 10 ns..11 ns | 0.0 ns | 11 ns | 64 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 6.8 ns (N=4096) | 6.8 ns..7.0 ns | 0.0 ns | 6.7 ns | 30 ns |
| vkCmdPushConstants | 16 B | trivial | 1.5 ns (N=4096) | 1.5 ns..1.8 ns | 0.0 ns | 1.7 ns | 13 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | 4.0 ns (N=4096) | 4.0 ns..4.0 ns | 0.0 ns | 4.0 ns | 9.7 ns |
| vkCmdPushConstants | 64 B | trivial | 4.2 ns (N=4096) | 4.2 ns..4.5 ns | 0.0 ns | 4.3 ns | 19 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 8.0 ns (N=4096) | 8.0 ns..8.5 ns | 0.0 ns | 7.7 ns | 56 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 163 ns (N=4096) | 160 ns..178 ns | 1984 ns | 164 ns | 367 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 84 ns (N=4096) | 84 ns..84 ns | 0.0 ns | 84 ns | 212 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 3.2 ns (N=4096) | 3.2 ns..3.5 ns | 0.0 ns | 3.0 ns | 34 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 5.2 ns (N=4096) | 5.0 ns..5.8 ns | 0.0 ns | 5.3 ns | 41 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | 0.4 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.5 ns | 5.3 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 3.8 ns (N=4096) | 3.8 ns..4.1 ns | 0.0 ns | 3.7 ns | 47 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.6 ns..0.8 ns | 0.0 ns | 0.7 ns | 9.4 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 5.8 ns (N=4096) | 5.5 ns..5.9 ns | 0.0 ns | 5.7 ns | 53 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.7 ns | 6.7 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 33 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 1.2 ns (N=4096) | 1.1 ns..1.5 ns | 0.0 ns | 1.3 ns | 8.3 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 114 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | 5.0 ns (N=4096) | 4.8 ns..5.0 ns | 0.0 ns | 5.0 ns | 31 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.4 ns..2.8 ns | 0.0 ns | 2.3 ns | 31 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.5 ns..3.8 ns | 0.0 ns | 3.7 ns | 27 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 76 ns | 177 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 1228 ns (N=4096) | 1222 ns..1299 ns | 1600 ns | 1228 ns | 604 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 1161 ns (N=4096) | 1160 ns..1168 ns | 1408 ns | 1161 ns | 606 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 2849 ns (N=4096) | 2841 ns..2889 ns | 2208 ns | 2852 ns | 720 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 20 ns (N=4096) | 20 ns..20 ns | 880 ns | 20 ns | 435 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 385 ns (N=4096) | 385 ns..385 ns | 1072 ns | 385 ns | 370 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 1198 ns (N=4096) | 1198 ns..1199 ns | 2048 ns | 1198 ns | 608 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 23 ns (N=4096) | 23 ns..23 ns | 896 ns | 23 ns | 578 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 3979 ns (N=4096) | 3814 ns..4116 ns | 3696 ns | 3963 ns | 799 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 1342 ns (N=4096) | 1342 ns..1422 ns | 3072 ns | 1342 ns | 756 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 387 ns (N=4096) | 387 ns..392 ns | 1120 ns | 386 ns | 434 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 25 ns (N=4096) | 25 ns..25 ns | 1024 ns | 25 ns | 629 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 1545 ns (N=4096) | 1544 ns..1547 ns | 1712 ns | 1545 ns | 555 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 1161 ns (N=4096) | 1160 ns..1250 ns | 1440 ns | 1160 ns | 613 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 2813 ns (N=4096) | 2802 ns..2821 ns | 1392 ns | 2810 ns | 680 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 25 ns (N=4096) | 25 ns..25 ns | 976 ns | 25 ns | 525 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 139 ns (N=4096) | 138 ns..140 ns | 976 ns | 140 ns | 512 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 454 ns (N=4096) | 432 ns..558 ns | 1280 ns | 453 ns | 584 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 776 ns (N=4096) | 774 ns..802 ns | 1264 ns | 775 ns | 525 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 25 ns (N=4096) | 25 ns..25 ns | 992 ns | 25 ns | 648 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 308 ns (N=4096) | 308 ns..309 ns | 1616 ns | 308 ns | 514 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 1537 ns (N=4096) | 1536 ns..1538 ns | 1840 ns | 1537 ns | 535 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 704 ns (N=4096) | 701 ns..705 ns | 1344 ns | 704 ns | 445 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 138 ns (N=4096) | 138 ns..140 ns | 1040 ns | 139 ns | 505 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 205 ns (N=4096) | 205 ns..234 ns | 1104 ns | 205 ns | 504 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 3620 ns (N=4096) | 3587 ns..3635 ns | 1616 ns | 3621 ns | 659 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 4123 ns (N=4096) | 3983 ns..4130 ns | 3760 ns | 4121 ns | 659 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 1547 ns (N=4096) | 1544 ns..1620 ns | 1808 ns | 1544 ns | 662 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 773 ns (N=4096) | 772 ns..774 ns | 1312 ns | 773 ns | 510 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 385 ns (N=4096) | 385 ns..385 ns | 1120 ns | 385 ns | 439 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 20 ns (N=4096) | 20 ns..20 ns | 880 ns | 20 ns | 432 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 3529 ns (N=4096) | 3519 ns..3535 ns | 1568 ns | 3524 ns | 748 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 25 ns (N=4096) | 25 ns..25 ns | 912 ns | 25 ns | 536 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 385 ns (N=4096) | 385 ns..388 ns | 1136 ns | 385 ns | 371 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 582 ns (N=4096) | 581 ns..675 ns | 1248 ns | 583 ns | 493 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 23 ns (N=4096) | 23 ns..24 ns | 896 ns | 23 ns | 596 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 320 ns (N=4096) | 320 ns..321 ns | 1840 ns | 320 ns | 655 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 1198 ns (N=4096) | 1198 ns..1209 ns | 2048 ns | 1197 ns | 589 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 20 ns (N=4096) | 20 ns..20 ns | 896 ns | 20 ns | 369 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 205 ns (N=4096) | 205 ns..206 ns | 1152 ns | 205 ns | 439 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 1545 ns (N=4096) | 1544 ns..1546 ns | 1840 ns | 1545 ns | 675 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 23 ns (N=4096) | 23 ns..23 ns | 1376 ns | 22 ns | 509 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 20 ns (N=4096) | 20 ns..20 ns | 912 ns | 20 ns | 370 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 21 ns (N=4096) | 21 ns..21 ns | 1472 ns | 21 ns | 407 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 4789 ns (N=4096) | 4789 ns..4790 ns | 5120 ns | 4789 ns | 29 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 76.3 us (N=1024) | 76.3 us..76.3 us | 76.8 us | 76.3 us | 30 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 15 ns (N=4096) | 14 ns..20 ns | 0.0 ns | 15 ns | 31 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 93 ns (N=4096) | 93 ns..93 ns | 0.0 ns | 93 ns | 31 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 11 ns..14 ns | 0.0 ns | 11 ns | 31 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 151 ns (N=4096) | 151 ns..152 ns | 0.0 ns | 151 ns | 29 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 10 ns (N=4096) | 10 ns..12 ns | 0.0 ns | 11 ns | 31 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1196 ns (N=4096) | 1196 ns..1196 ns | 2048 ns | 1195 ns | 30 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 28 ns (N=4096) | 27 ns..28 ns | 0.0 ns | 27 ns | 31 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 19.2 us (N=4096) | 19.2 us..19.2 us | 19.5 us | 19.2 us | 30 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 42 ns (N=4096) | 42 ns..42 ns | 0.0 ns | 41 ns | 30 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 3.0 ns (N=4096) | 2.8 ns..3.0 ns | 0.0 ns | 3.0 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1193 ns (N=4096) | 1193 ns..1193 ns | 2048 ns | 1193 ns | 30 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 3245 ns (N=4096) | 486 ns..3566 ns | 2032 ns | 3287 ns | 283 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 19.2 us (N=4096) | 19.2 us..19.2 us | 20.5 us | 19.2 us | 31 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 4770 ns (N=4096) | 4770 ns..4771 ns | 5120 ns | 4770 ns | 29 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 4322 ns (N=4096) | 4316 ns..4331 ns | 7168 ns | 4319 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 10 ns..13 ns | 0.0 ns | 12 ns | 32 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 76.5 us (N=1024) | 76.5 us..76.5 us | 77.8 us | 76.5 us | 30 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 2.2 ns | 1197 ns | 94 ns | 1303 ns | 2974 ns | 4301 ns | 31.9 us | 31.9 us |
| trivial, blend off, depth on | 2.2 ns | 1201 ns | 94 ns | 1300 ns | 2974 ns | 4938 ns | 31.7 us | 31.9 us |
| trivial, blend on, depth off | 2.2 ns | 1199 ns | 94 ns | 1304 ns | 2994 ns | 4246 ns | 31.7 us | 31.9 us |
| trivial, blend on, depth on | 2.2 ns | 1202 ns | 93 ns | 1418 ns | 2994 ns | 5237 ns | 31.7 us | 31.9 us |
| medium, blend off, depth off | 2.2 ns | 2354 ns | 94 ns | 3002 ns | 2974 ns | 6406 ns | 31.7 us | 31.9 us |
| medium, blend off, depth on | 2.2 ns | 2418 ns | 94 ns | 3136 ns | 2994 ns | 7316 ns | 31.9 us | 31.9 us |
| medium, blend on, depth off | 2.2 ns | 2388 ns | 93 ns | 3093 ns | 2994 ns | 6478 ns | 31.7 us | 31.9 us |
| medium, blend on, depth on | 2.2 ns | 2462 ns | 94 ns | 3278 ns | 2994 ns | 7220 ns | 31.9 us | 31.9 us |
| heavy, blend off, depth off | 2.2 ns | 37.8 us | 94 ns | 43.7 us | 2974 ns | 68.5 us | 31.7 us | 139.7 us |
| heavy, blend off, depth on | 2.2 ns | 37.6 us | 94 ns | 43.7 us | 2994 ns | 68.9 us | 31.7 us | 140.7 us |
| heavy, blend on, depth off | 2.2 ns | 38.0 us | 94 ns | 43.7 us | 2974 ns | 68.6 us | 31.7 us | 140.6 us |
| heavy, blend on, depth on | 2.2 ns | 37.9 us | 94 ns | 43.6 us | 2974 ns | 69.1 us | 31.7 us | 140.3 us |
| **median** | 2.2 ns | 2403 ns | 94 ns | 3115 ns | 2984 ns | 6849 ns | 31.7 us | 31.9 us |

Median over every draw case: 2998 ns.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 161 ns | 241 ns | 890 ns | 7852 ns |
| medium | 160 ns | 241 ns | 887 ns | 7853 ns |
| heavy | 240 ns | 380 ns | 4623 ns | 72.8 us |
| **median** | 161 ns | 241 ns | 890 ns | 7853 ns |

Median over every dispatch case: 633 ns.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 15.7 us (N=4096) | 15.7 us..15.7 us | 17.5 us | 15.7 us | 219 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 1933 ns (N=4096) | 1915 ns..1952 ns | 2752 ns | 1934 ns | 629 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 261 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 717 ns (N=4096) | 717 ns..719 ns | 128 ns | 723 ns | 462 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 810 ns (N=4096) | 807 ns..811 ns | 224 ns | 815 ns | 271 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 808 ns (N=4096) | 807 ns..811 ns | 224 ns | 813 ns | 323 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 203 ns (N=4096) | 200 ns..206 ns | 0.0 ns | 204 ns | 565 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 8927 ns (N=4096) | 8918 ns..8957 ns | 9728 ns | 8887 ns | 414 ns |
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 58 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 16.8 us (N=4096) | 16.8 us..16.8 us | 17.3 us | 16.8 us | 539 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 1945 ns (N=4096) | 1917 ns..1956 ns | 2752 ns | 1954 ns | 461 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 717 ns (N=4096) | 717 ns..718 ns | 128 ns | 722 ns | 315 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 1727 ns (N=4096) | 1715 ns..1727 ns | 3744 ns | 1726 ns | 212 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 3354 ns (N=4096) | 3344 ns..3354 ns | 4096 ns | 3352 ns | 1539 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 1907 ns (N=4096) | 1889 ns..1925 ns | 2752 ns | 1902 ns | 420 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 8917 ns (N=4096) | 8877 ns..8917 ns | 9760 ns | 8893 ns | 631 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 898 ns (N=4096) | 897 ns..899 ns | 288 ns | 899 ns | 506 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 171 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 16.7 us (N=4096) | 16.7 us..16.7 us | 17.6 us | 16.7 us | 807 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 897 ns (N=4096) | 897 ns..899 ns | 288 ns | 902 ns | 312 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 15.7 us (N=4096) | 15.7 us..15.7 us | 17.2 us | 15.7 us | 211 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 1344 ns (N=4096) | 1344 ns..1429 ns | 2048 ns | 1344 ns | 720 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 1344 ns (N=4096) | 1344 ns..1428 ns | 2048 ns | 1343 ns | 654 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 66 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 728 ns (N=4096) | 727 ns..730 ns | 128 ns | 732 ns | 311 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 133 ns (N=4096) | 133 ns..133 ns | 288 ns | 131 ns | 68 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 1198 ns (N=4096) | 1198 ns..1215 ns | 2048 ns | 1198 ns | 575 ns |
| pair clear+draw | pass(load) + draw | trivial | 1196 ns (N=4096) | 1193 ns..1213 ns | 2048 ns | 1196 ns | 584 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 720 ns (N=4096) | 719 ns..726 ns | 128 ns | 723 ns | 275 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 2793 ns (N=4096) | 2781 ns..2821 ns | 3712 ns | 2796 ns | 808 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 2783 ns (N=4096) | 2781 ns..2803 ns | 3776 ns | 2784 ns | 537 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 8949 ns (N=4096) | 8914 ns..8990 ns | 9328 ns | 8956 ns | 461 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 739 ns (N=4096) | 738 ns..888 ns | 128 ns | 741 ns | 507 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 807 ns (N=4096) | 807 ns..808 ns | 224 ns | 813 ns | 458 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 1715 ns (N=4096) | 1715 ns..1723 ns | 3232 ns | 1715 ns | 212 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 133 ns (N=4096) | 133 ns..133 ns | 288 ns | 131 ns | 57 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 6422 ns | 6302 ns..11.0 us |
| vkQueueSubmit | 2 command buffers empty | 2 | 6734 ns | 6353 ns..11.0 us |
| vkQueueSubmit | 4 command buffers empty | 4 | 6575 ns | 6394 ns..10.7 us |
| vkQueueSubmit | 8 command buffers empty | 8 | 6691 ns | 6415 ns..10.2 us |
| vkQueueSubmit | 16 command buffers empty | 16 | 7069 ns | 6840 ns..11.1 us |
| vkQueueSubmit | 32 command buffers empty | 32 | 7359 ns | 6835 ns..11.2 us |
| vkQueueSubmit | 64 command buffers empty | 64 | 8362 ns | 8190 ns..13.5 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 6488 ns | 6343 ns..10.6 us |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 6606 ns | 6303 ns..12.5 us |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 6588 ns | 6347 ns..9092 ns |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 6788 ns | 6542 ns..11.2 us |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 7200 ns | 7003 ns..10.6 us |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 7494 ns | 7161 ns..13.2 us |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 8431 ns | 8072 ns..13.4 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 6428 ns | 6196 ns..11.8 us |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 6644 ns | 6293 ns..11.1 us |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 6741 ns | 6409 ns..9820 ns |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 7528 ns | 6387 ns..13.2 us |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 8216 ns | 6847 ns..13.1 us |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 8703 ns | 7116 ns..10.7 us |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 10.2 us | 8000 ns..16.5 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 6681 ns | 6255 ns..10.6 us |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 7606 ns | 6403 ns..12.3 us |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 6953 ns | 6505 ns..12.9 us |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 9244 ns | 6621 ns..12.8 us |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 7197 ns | 6897 ns..10.6 us |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 7497 ns | 7092 ns..13.9 us |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 8322 ns | 7977 ns..13.1 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 6594 ns | 6425 ns..9664 ns |
| vkWaitForFences | signaled fence | 1 | 228 ns | 226 ns..237 ns |
| vkGetFenceStatus | signaled fence | 1 | 216 ns | 216 ns..220 ns |
| vkResetFences | unsignaled fence | 1 | 163 ns | 163 ns..165 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 24 ns | 24 ns..24 ns |
| vkWaitSemaphores | value reached | 1 | 3299 ns | 3205 ns..3398 ns |
| vkSignalSemaphore | host signal | 1 | 1415 ns | 1376 ns..1504 ns |
| vkWaitForFences | submit+wait round trip | 1 | 41.5 us | 40.2 us..60.4 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 43.9 us | 41.4 us..54.7 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 50.1 us | 48.2 us..57.5 us |
