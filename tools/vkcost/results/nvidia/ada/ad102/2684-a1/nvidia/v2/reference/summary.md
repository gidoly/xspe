
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 155 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 153 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 154 ns |
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 140 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 578 ns (N=4096) | 562 ns..843 ns | 608 ns | 579 ns | 27 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 582 ns (N=4096) | 567 ns..1032 ns | 608 ns | 581 ns | 233 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 262 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 170 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 137 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 163 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 141 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 583 ns (N=4096) | 561 ns..900 ns | 608 ns | 589 ns | 23 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 599 ns (N=4096) | 565 ns..813 ns | 608 ns | 609 ns | 23 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 152 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 152 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 209 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 249 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 3876 ns (N=4096) | 1786 ns..4472 ns | 7808 ns | 4118 ns | 293 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 155 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 163 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 1106 ns (N=4096) | 1019 ns..1459 ns | 1344 ns | 1121 ns | 205 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 153 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 140 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 142 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 132 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 153 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 464 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 122 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 1185 ns (N=4096) | 1019 ns..1988 ns | 1376 ns | 1227 ns | 187 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 141 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 165 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 150 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 136 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 151 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 1258 ns (N=4096) | 1196 ns..1746 ns | 1984 ns | 1279 ns | 296 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 136 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 139 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 583 ns (N=4096) | 569 ns..797 ns | 608 ns | 587 ns | 243 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 139 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 162 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 602 ns (N=4096) | 571 ns..1024 ns | 640 ns | 616 ns | 28 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 1109 ns (N=4096) | 1019 ns..1575 ns | 1344 ns | 1139 ns | 199 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 1071 ns (N=4096) | 1020 ns..1455 ns | 1344 ns | 1087 ns | 192 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 90.8 us (N=1024) | 82.3 us..107.6 us | 157.1 us | 89.3 us | 99 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 263 ns (N=4096) | 263 ns..549 ns | 1248 ns | 263 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 8708 ns (N=4096) | 8338 ns..9412 ns | 158.9 us | 8823 ns | 106 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 8.6 ns (N=4096) | 8.6 ns..8.6 ns | 128 ns | 8.6 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 8.7 ns (N=4096) | 8.7 ns..9.0 ns | 576 ns | 8.7 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 8663 ns (N=4096) | 8273 ns..9028 ns | 9216 ns | 8700 ns | 106 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 4470 ns (N=4096) | 4261 ns..5089 ns | 10.4 us | 4547 ns | 93 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 888 ns (N=4096) | 866 ns..1338 ns | 12.3 us | 895 ns | 107 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 263 ns (N=4096) | 263 ns..413 ns | 480 ns | 262 ns | 33 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 1.20 ms (N=64) | 1.15 ms..1.32 ms | 1.09 ms | 1.21 ms | 154 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 22 ns (N=4096) | 22 ns..23 ns | 160 ns | 22 ns | 89 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 23 ns (N=4096) | 23 ns..23 ns | 608 ns | 23 ns | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 916 ns (N=4096) | 864 ns..1416 ns | 2752 ns | 935 ns | 104 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 79.0 us (N=1024) | 76.9 us..83.6 us | 67.8 us | 78.5 us | 96 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 2.90 ms (N=64) | 2.80 ms..2.94 ms | 2.51 ms | 2.92 ms | 173 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 263 ns (N=4096) | 263 ns..295 ns | 480 ns | 263 ns | 90 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 2.70 ms (N=64) | 2.66 ms..2.79 ms | 2.50 ms | 2.59 ms | 209 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 21 ns (N=4096) | 21 ns..21 ns | 608 ns | 20 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 20 ns (N=4096) | 20 ns..20 ns | 160 ns | 20 ns | 33 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 19 ns (N=4096) | 19 ns..19 ns | 608 ns | 19 ns | 90 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 179.0 us (N=1024) | 176.7 us..185.1 us | 161.2 us | 177.5 us | 117 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 4319 ns (N=4096) | 4257 ns..4766 ns | 4512 ns | 4349 ns | 92 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 263 ns (N=4096) | 263 ns..297 ns | 1248 ns | 263 ns | 90 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 19 ns (N=4096) | 19 ns..19 ns | 128 ns | 19 ns | 89 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 10.1 us (N=4096) | 9118 ns..10.9 us | 1216 ns | 10.2 us | 126 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 106 ns (N=4096) | 101 ns..106 ns | 880 ns | 107 ns | 122 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 2896 ns (N=4096) | 2837 ns..3173 ns | 3952 ns | 2914 ns | 284 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 6806 ns (N=4096) | 6311 ns..7355 ns | 7360 ns | 6982 ns | 290 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 3208 ns (N=4096) | 2861 ns..3412 ns | 4112 ns | 3324 ns | 280 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 84.9 us (N=1024) | 82.7 us..90.3 us | 67.8 us | 85.5 us | 128 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 9613 ns (N=4096) | 7958 ns..11.5 us | 7680 ns | 9489 ns | 286 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 1732 ns (N=4096) | 1657 ns..2234 ns | 1104 ns | 1750 ns | 122 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 576 ns (N=4096) | 576 ns..846 ns | 0.0 ns | 576 ns | 72 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 570 ns (N=4096) | 566 ns..837 ns | 1408 ns | 570 ns | 163 ns |
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 222 ns (N=4096) | 219 ns..870 ns | 0.0 ns | 222 ns | 41 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 23.4 us (N=4096) | 21.6 us..25.0 us | 6480 ns | 23.4 us | 124 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 12.3 us (N=4096) | 11.8 us..13.6 us | 12.5 us | 12.5 us | 287 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 7271 ns (N=4096) | 6722 ns..7741 ns | 7712 ns | 7485 ns | 283 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 4174 ns (N=4096) | 4064 ns..4767 ns | 5264 ns | 4279 ns | 284 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 12 ns (N=4096) | 12 ns..13 ns | 0.0 ns | 12 ns | 40 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 4496 ns (N=4096) | 4177 ns..4931 ns | 5520 ns | 4617 ns | 281 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | 7.5 ns (N=4096) | 7.2 ns..7.8 ns | 0.0 ns | 7.7 ns | 35 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 180 ns (N=4096) | 159 ns..437 ns | 2032 ns | 180 ns | 262 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 10 ns (N=4096) | 10 ns..13 ns | 0.0 ns | 10 ns | 54 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 3.2 ns (N=4096) | 3.2 ns..3.5 ns | 0.0 ns | 3.0 ns | 24 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.7 ns | 6.6 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 6.5 ns (N=4096) | 5.9 ns..8.6 ns | 0.0 ns | 6.3 ns | 45 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.8 ns | 0.0 ns | 2.3 ns | 16 ns |
| vkCmdPushConstants | 16 B | trivial | 1.5 ns (N=4096) | 1.5 ns..1.8 ns | 0.0 ns | 1.7 ns | 13 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.2 ns..4.0 ns | 512 ns | 3.3 ns | 23 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 8.1 ns (N=4096) | 7.8 ns..9.8 ns | 0.0 ns | 8.2 ns | 49 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 6.8 ns (N=4096) | 6.8 ns..7.0 ns | 0.0 ns | 6.7 ns | 22 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 13 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.7 ns | 4.8 ns |
| vkCmdPushConstants | 4 B | trivial | 1.2 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.3 ns | 14 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.5 ns..0.8 ns | 0.0 ns | 0.7 ns | 8.2 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 7.0 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | 5.5 ns (N=4096) | 5.2 ns..5.5 ns | 0.0 ns | 5.7 ns | 7.3 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | 10 ns (N=4096) | 9.8 ns..10 ns | 0.0 ns | 10 ns | 41 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 77 ns..78 ns | 0.0 ns | 77 ns | 202 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | 0.2 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.3 ns | 5.2 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.6 ns..0.8 ns | 0.0 ns | 0.7 ns | 9.0 ns |
| vkCmdPushConstants | 64 B | trivial | 4.2 ns (N=4096) | 4.2 ns..4.5 ns | 0.0 ns | 4.3 ns | 18 ns |
| vkCmdPushConstants | 128 B | trivial | 8.0 ns (N=4096) | 7.8 ns..8.0 ns | 0.0 ns | 8.0 ns | 19 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 180 ns (N=4096) | 179 ns..448 ns | 2048 ns | 179 ns | 381 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 6.5 ns (N=4096) | 6.5 ns..6.8 ns | 0.0 ns | 6.3 ns | 25 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 76 ns | 174 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | 2.5 ns (N=4096) | 2.2 ns..2.8 ns | 0.0 ns | 2.7 ns | 25 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 75 ns | 176 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 1.0 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 1.0 ns | 5.7 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.5 ns | 0.0 ns | 2.3 ns | 116 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 176 ns (N=4096) | 176 ns..179 ns | 1888 ns | 176 ns | 374 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 24 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 8.8 ns (N=4096) | 8.8 ns..10 ns | 0.0 ns | 8.7 ns | 34 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | 2.5 ns (N=4096) | 2.2 ns..2.6 ns | 0.0 ns | 2.7 ns | 19 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 96 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 6.9 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 159 ns (N=4096) | 158 ns..178 ns | 2000 ns | 159 ns | 236 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.2 ns | 0.0 ns | 4.0 ns | 11 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 4.0 ns (N=4096) | 3.5 ns..4.1 ns | 0.0 ns | 3.7 ns | 21 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 2.8 ns (N=4096) | 2.8 ns..3.2 ns | 0.0 ns | 2.7 ns | 24 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 112 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.8 ns..4.0 ns | 0.0 ns | 3.7 ns | 21 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 5.8 ns (N=4096) | 5.5 ns..5.8 ns | 0.0 ns | 5.7 ns | 21 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 78 ns..78 ns | 512 ns | 77 ns | 199 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 27 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.5 ns..3.8 ns | 0.0 ns | 3.7 ns | 20 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | 1.0 ns (N=4096) | 0.9 ns..1.2 ns | 0.0 ns | 1.0 ns | 13 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | 1.8 ns (N=4096) | 1.5 ns..2.1 ns | 0.0 ns | 2.0 ns | 6.6 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | 4.0 ns (N=4096) | 4.0 ns..4.1 ns | 0.0 ns | 4.0 ns | 9.9 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 5.2 ns (N=4096) | 5.0 ns..6.0 ns | 0.0 ns | 5.3 ns | 33 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 2.2 ns (N=4096) | 2.0 ns..2.5 ns | 0.0 ns | 2.3 ns | 15 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 4.2 ns (N=4096) | 3.9 ns..5.2 ns | 0.0 ns | 4.0 ns | 40 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 3.0 ns (N=4096) | 2.8 ns..3.5 ns | 0.0 ns | 2.8 ns | 20 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 25 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 1.2 ns (N=4096) | 1.1 ns..1.5 ns | 0.0 ns | 1.3 ns | 8.1 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 4.5 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.3 ns | 35 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | 1.5 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.7 ns | 9.4 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 3.5 ns (N=4096) | 3.0 ns..4.0 ns | 0.0 ns | 3.3 ns | 27 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.2 ns..2.8 ns | 0.0 ns | 2.3 ns | 23 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 14 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 4.0 ns (N=4096) | 3.8 ns..4.2 ns | 0.0 ns | 3.8 ns | 34 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 110 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 84 ns (N=4096) | 84 ns..84 ns | 0.0 ns | 84 ns | 197 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | 82 ns (N=4096) | 82 ns..82 ns | 0.0 ns | 82 ns | 174 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.0 ns | 0.0 ns | 4.0 ns | 20 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.5 ns..2.8 ns | 512 ns | 2.7 ns | 21 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.4 ns..2.9 ns | 0.0 ns | 2.3 ns | 20 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | 5.0 ns (N=4096) | 4.8 ns..5.1 ns | 0.0 ns | 5.0 ns | 30 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 25 ns (N=4096) | 25 ns..26 ns | 896 ns | 25 ns | 571 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 4537 ns (N=4096) | 4278 ns..5220 ns | 3712 ns | 4761 ns | 812 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 3038 ns (N=4096) | 2961 ns..3403 ns | 2224 ns | 3052 ns | 726 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 21 ns (N=4096) | 21 ns..24 ns | 1520 ns | 20 ns | 438 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 4494 ns (N=4096) | 4294 ns..5001 ns | 3648 ns | 4547 ns | 681 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 20 ns (N=4096) | 20 ns..20 ns | 928 ns | 20 ns | 397 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 153 ns (N=4096) | 20 ns..239 ns | 928 ns | 167 ns | 459 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 781 ns (N=4096) | 777 ns..1087 ns | 1392 ns | 782 ns | 526 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 704 ns (N=4096) | 700 ns..1024 ns | 1488 ns | 703 ns | 522 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 20 ns (N=4096) | 20 ns..20 ns | 944 ns | 20 ns | 385 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 1637 ns (N=4096) | 1559 ns..2103 ns | 1920 ns | 1664 ns | 687 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 4508 ns (N=4096) | 4331 ns..4955 ns | 1664 ns | 4573 ns | 679 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 25 ns (N=4096) | 25 ns..25 ns | 1008 ns | 25 ns | 670 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 20 ns (N=4096) | 20 ns..20 ns | 992 ns | 20 ns | 455 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 1563 ns (N=4096) | 1558 ns..1658 ns | 1760 ns | 1565 ns | 570 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 23 ns (N=4096) | 23 ns..31 ns | 960 ns | 23 ns | 620 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 4449 ns (N=4096) | 4226 ns..4983 ns | 1616 ns | 4484 ns | 797 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 25 ns (N=4096) | 25 ns..26 ns | 928 ns | 25 ns | 567 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 467 ns (N=4096) | 465 ns..1023 ns | 1152 ns | 466 ns | 404 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 1965 ns (N=4096) | 1628 ns..2317 ns | 1856 ns | 2077 ns | 581 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 23 ns (N=4096) | 23 ns..24 ns | 1024 ns | 23 ns | 615 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 22 ns (N=4096) | 22 ns..22 ns | 960 ns | 21 ns | 511 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 882 ns (N=4096) | 831 ns..1202 ns | 1728 ns | 849 ns | 529 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 23 ns (N=4096) | 23 ns..23 ns | 1568 ns | 22 ns | 596 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 388 ns (N=4096) | 387 ns..688 ns | 1040 ns | 387 ns | 452 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 3178 ns (N=4096) | 3011 ns..3826 ns | 1472 ns | 3224 ns | 720 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 156 ns (N=4096) | 155 ns..156 ns | 1616 ns | 155 ns | 533 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 211 ns (N=4096) | 210 ns..742 ns | 1136 ns | 211 ns | 504 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 25 ns (N=4096) | 25 ns..25 ns | 960 ns | 25 ns | 668 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 1224 ns (N=4096) | 1193 ns..1658 ns | 1536 ns | 1244 ns | 636 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 589 ns (N=4096) | 584 ns..859 ns | 1280 ns | 589 ns | 444 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 1281 ns (N=4096) | 1218 ns..1521 ns | 1744 ns | 1302 ns | 594 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 1408 ns (N=4096) | 1352 ns..1836 ns | 3072 ns | 1430 ns | 729 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 1805 ns (N=4096) | 1560 ns..2265 ns | 1872 ns | 1883 ns | 676 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 22 ns (N=4096) | 22 ns..22 ns | 944 ns | 22 ns | 521 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 388 ns (N=4096) | 386 ns..709 ns | 1088 ns | 388 ns | 386 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 1234 ns (N=4096) | 1165 ns..1673 ns | 1536 ns | 1258 ns | 637 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 499 ns (N=4096) | 464 ns..776 ns | 1376 ns | 506 ns | 602 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 391 ns (N=4096) | 390 ns..637 ns | 1248 ns | 391 ns | 446 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 319 ns (N=4096) | 319 ns..673 ns | 1856 ns | 319 ns | 690 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 1198 ns (N=4096) | 1198 ns..1472 ns | 2048 ns | 1197 ns | 623 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 211 ns (N=4096) | 210 ns..388 ns | 1136 ns | 211 ns | 435 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 1470 ns (N=4096) | 1214 ns..2041 ns | 3072 ns | 1561 ns | 650 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 27 ns (N=4096) | 27 ns..28 ns | 0.0 ns | 27 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 22.6 us (N=4096) | 21.8 us..23.5 us | 19.5 us | 22.6 us | 26 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 86.1 us (N=1024) | 84.2 us..88.2 us | 77.8 us | 86.7 us | 27 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 3.0 ns (N=4096) | 2.8 ns..3.2 ns | 512 ns | 3.0 ns | 15 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 42 ns (N=4096) | 42 ns..42 ns | 0.0 ns | 41 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 15 ns (N=4096) | 15 ns..15 ns | 0.0 ns | 14 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 12 ns (N=4096) | 11 ns..13 ns | 0.0 ns | 11 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 21.5 us (N=4096) | 21.1 us..23.2 us | 20.5 us | 21.5 us | 26 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 656 ns (N=4096) | 329 ns..1407 ns | 2048 ns | 789 ns | 254 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 10 ns..15 ns | 0.0 ns | 12 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 78.4 us (N=1024) | 78.1 us..82.8 us | 77.8 us | 78.6 us | 25 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 4926 ns (N=4096) | 4769 ns..5426 ns | 7168 ns | 4980 ns | 16 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1220 ns (N=4096) | 1198 ns..1603 ns | 2048 ns | 1227 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1250 ns (N=4096) | 1202 ns..1675 ns | 2048 ns | 1266 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 152 ns (N=4096) | 152 ns..152 ns | 512 ns | 151 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 5190 ns (N=4096) | 4841 ns..5377 ns | 5120 ns | 5322 ns | 25 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 92 ns (N=4096) | 92 ns..92 ns | 0.0 ns | 92 ns | 23 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 11 ns..13 ns | 0.0 ns | 12 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 5391 ns (N=4096) | 4845 ns..5756 ns | 6144 ns | 5531 ns | 25 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 2.2 ns | 1247 ns | 94 ns | 1450 ns | 3298 ns | 4708 ns | 33.7 us | 34.2 us |
| trivial, blend off, depth on | 2.2 ns | 1199 ns | 94 ns | 1355 ns | 3356 ns | 6840 ns | 34.3 us | 34.9 us |
| trivial, blend on, depth off | 2.2 ns | 1296 ns | 93 ns | 1451 ns | 3051 ns | 4563 ns | 34.1 us | 33.1 us |
| trivial, blend on, depth on | 2.5 ns | 1245 ns | 94 ns | 1358 ns | 3401 ns | 6443 ns | 34.7 us | 40.5 us |
| medium, blend off, depth off | 2.2 ns | 2360 ns | 93 ns | 3243 ns | 3311 ns | 7190 ns | 33.7 us | 35.0 us |
| medium, blend off, depth on | 2.2 ns | 2391 ns | 94 ns | 3205 ns | 3338 ns | 8199 ns | 34.7 us | 46.6 us |
| medium, blend on, depth off | 2.2 ns | 2528 ns | 93 ns | 3420 ns | 3086 ns | 7560 ns | 34.5 us | 33.9 us |
| medium, blend on, depth on | 2.2 ns | 2551 ns | 111 ns | 3618 ns | 3132 ns | 8018 ns | 44.5 us | 37.5 us |
| heavy, blend off, depth off | 2.2 ns | 41.1 us | 94 ns | 48.1 us | 3512 ns | 75.3 us | 34.5 us | 151.8 us |
| heavy, blend off, depth on | 2.2 ns | 40.8 us | 94 ns | 48.1 us | 3283 ns | 77.5 us | 34.9 us | 154.0 us |
| heavy, blend on, depth off | 2.2 ns | 40.8 us | 94 ns | 47.2 us | 3340 ns | 76.6 us | 35.1 us | 153.8 us |
| heavy, blend on, depth on | 2.5 ns | 41.2 us | 94 ns | 47.4 us | 3026 ns | 75.8 us | 34.4 us | 143.7 us |
| **median** | 2.2 ns | 2460 ns | 94 ns | 3331 ns | 3304 ns | 7789 ns | 34.5 us | 39.0 us |

Median over every draw case: 3378 ns.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 158 ns | 241 ns | 919 ns | 6555 ns |
| medium | 160 ns | 241 ns | 947 ns | 8242 ns |
| heavy | 240 ns | 381 ns | 4973 ns | 77.7 us |
| **median** | 160 ns | 241 ns | 947 ns | 8242 ns |

Median over every dispatch case: 650 ns.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 56 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 1975 ns (N=4096) | 1905 ns..2500 ns | 2448 ns | 1990 ns | 407 ns |
| pair clear+draw | pass(load) + draw | trivial | 1216 ns (N=4096) | 1198 ns..1619 ns | 3072 ns | 1215 ns | 611 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 820 ns (N=4096) | 811 ns..1095 ns | 224 ns | 829 ns | 225 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 2058 ns (N=4096) | 1950 ns..2452 ns | 2448 ns | 2093 ns | 476 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 16.9 us (N=4096) | 16.7 us..18.1 us | 17.7 us | 16.9 us | 221 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 957 ns (N=4096) | 900 ns..1347 ns | 320 ns | 972 ns | 438 ns |
| pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute | medium | 797 ns (N=4096) | 796 ns..1142 ns | 2048 ns | 798 ns | 730 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 209 ns (N=4096) | 207 ns..213 ns | 496 ns | 209 ns | 630 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 1814 ns (N=4096) | 1716 ns..2232 ns | 3680 ns | 1830 ns | 208 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 132 ns (N=4096) | 132 ns..132 ns | 320 ns | 132 ns | 67 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 18.8 us (N=4096) | 18.3 us..20.2 us | 17.5 us | 18.8 us | 545 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 3361 ns (N=4096) | 2923 ns..3711 ns | 3680 ns | 3547 ns | 539 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 1938 ns (N=4096) | 1728 ns..2388 ns | 3712 ns | 1986 ns | 213 ns |
| pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute | medium | 826 ns (N=4096) | 823 ns..1114 ns | 1984 ns | 828 ns | 740 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 794 ns (N=4096) | 733 ns..1299 ns | 128 ns | 816 ns | 404 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 773 ns (N=4096) | 721 ns..1167 ns | 128 ns | 797 ns | 301 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 945 ns (N=4096) | 898 ns..1334 ns | 320 ns | 964 ns | 276 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 18.3 us (N=4096) | 18.1 us..18.9 us | 17.3 us | 18.1 us | 774 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 1989 ns (N=4096) | 1934 ns..2522 ns | 2752 ns | 2003 ns | 570 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 2200 ns (N=4096) | 1998 ns..2391 ns | 3072 ns | 2139 ns | 615 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 874 ns (N=4096) | 815 ns..1560 ns | 224 ns | 889 ns | 304 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 1718 ns (N=4096) | 1431 ns..2162 ns | 2048 ns | 1815 ns | 646 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 762 ns (N=4096) | 734 ns..1173 ns | 128 ns | 771 ns | 266 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 5993 ns (N=4096) | 4512 ns..6355 ns | 4096 ns | 5118 ns | 1613 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 17.9 us (N=4096) | 16.7 us..18.6 us | 17.4 us | 18.0 us | 215 ns |
| pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute | medium | 865 ns (N=4096) | 860 ns..1292 ns | 2048 ns | 868 ns | 752 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 1388 ns (N=4096) | 1344 ns..1829 ns | 3072 ns | 1405 ns | 733 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 9753 ns (N=4096) | 9285 ns..9876 ns | 9728 ns | 9913 ns | 584 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 65 ns |
| pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute | medium | 1566 ns (N=4096) | 1505 ns..1992 ns | 2048 ns | 1587 ns | 726 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 295 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 770 ns (N=4096) | 722 ns..1440 ns | 128 ns | 789 ns | 232 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 3000 ns (N=4096) | 2827 ns..3414 ns | 3680 ns | 3008 ns | 770 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 9847 ns (N=4096) | 9306 ns..10.1 us | 9728 ns | 10.1 us | 410 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 9823 ns (N=4096) | 9233 ns..10.1 us | 9728 ns | 10.0 us | 481 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 156 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 792 ns (N=4096) | 729 ns..1186 ns | 128 ns | 809 ns | 446 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 853 ns (N=4096) | 811 ns..1254 ns | 224 ns | 873 ns | 404 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 131 ns (N=4096) | 131 ns..131 ns | 320 ns | 131 ns | 57 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 8028 ns | 6518 ns..18.8 us |
| vkQueueSubmit | 2 command buffers empty | 2 | 7616 ns | 6347 ns..13.2 us |
| vkQueueSubmit | 4 command buffers empty | 4 | 7622 ns | 6352 ns..12.8 us |
| vkQueueSubmit | 8 command buffers empty | 8 | 10.5 us | 6774 ns..18.0 us |
| vkQueueSubmit | 16 command buffers empty | 16 | 11.3 us | 7367 ns..18.7 us |
| vkQueueSubmit | 32 command buffers empty | 32 | 13.4 us | 10.9 us..20.6 us |
| vkQueueSubmit | 64 command buffers empty | 64 | 15.2 us | 12.2 us..20.8 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 9244 ns | 6541 ns..15.8 us |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 10.1 us | 6561 ns..17.0 us |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 10.3 us | 6580 ns..15.5 us |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 7834 ns | 6773 ns..15.5 us |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 8312 ns | 6940 ns..17.0 us |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 11.0 us | 7232 ns..16.8 us |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 10.6 us | 8283 ns..15.7 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 7259 ns | 6423 ns..13.0 us |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 7116 ns | 6427 ns..13.9 us |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 7275 ns | 6528 ns..15.6 us |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 11.4 us | 7481 ns..16.6 us |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 11.8 us | 7619 ns..19.4 us |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 12.3 us | 7496 ns..21.1 us |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 17.5 us | 12.3 us..24.1 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 9628 ns | 6900 ns..22.1 us |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 10.4 us | 6845 ns..22.5 us |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 9447 ns | 6640 ns..18.6 us |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 10.7 us | 7067 ns..17.0 us |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 9000 ns | 6880 ns..17.5 us |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 11.7 us | 7617 ns..21.2 us |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 15.9 us | 9109 ns..30.4 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 7547 ns | 6427 ns..13.5 us |
| vkWaitForFences | signaled fence | 1 | 220 ns | 219 ns..261 ns |
| vkGetFenceStatus | signaled fence | 1 | 211 ns | 208 ns..230 ns |
| vkResetFences | unsignaled fence | 1 | 156 ns | 156 ns..197 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 23 ns | 23 ns..24 ns |
| vkWaitSemaphores | value reached | 1 | 3352 ns | 3265 ns..3607 ns |
| vkSignalSemaphore | host signal | 1 | 1424 ns | 1416 ns..1616 ns |
| vkWaitForFences | submit+wait round trip | 1 | 36.8 us | 35.3 us..97.8 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 40.0 us | 37.3 us..72.3 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 47.7 us | 44.3 us..136.2 us |
