
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 147 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 158 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 176 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 169 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 1157 ns (N=4096) | 1151 ns..1174 ns | 2160 ns | 1152 ns | 298 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 183 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 168 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 427 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 155 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 162 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 571 ns (N=4096) | 570 ns..574 ns | 608 ns | 572 ns | 28 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 1150 ns (N=4096) | 1149 ns..1160 ns | 2112 ns | 1151 ns | 304 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 571 ns (N=4096) | 571 ns..574 ns | 608 ns | 573 ns | 29 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 163 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 163 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 189 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 571 ns (N=4096) | 571 ns..577 ns | 608 ns | 572 ns | 244 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 636 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 157 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 163 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 579 ns (N=4096) | 578 ns..580 ns | 608 ns | 579 ns | 229 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 1023 ns (N=4096) | 1022 ns..1029 ns | 1344 ns | 1024 ns | 226 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 155 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 154 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 228 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 155 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 145 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 159 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 161 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 303 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 1022 ns (N=4096) | 1022 ns..1024 ns | 1344 ns | 1023 ns | 205 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 148 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 148 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 161 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 146 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 141 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 571 ns (N=4096) | 571 ns..574 ns | 608 ns | 573 ns | 24 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 149 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 148 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 571 ns (N=4096) | 571 ns..574 ns | 608 ns | 573 ns | 24 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 162 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 147 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 180 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 368 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 1022 ns (N=4096) | 1021 ns..1023 ns | 1344 ns | 1023 ns | 211 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 1023 ns (N=4096) | 1022 ns..1029 ns | 1376 ns | 1023 ns | 218 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 2.50 ms (N=64) | 2.50 ms..2.51 ms | 2.50 ms | 2.50 ms | 145 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 19 ns (N=4096) | 19 ns..19 ns | 608 ns | 19 ns | 92 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 4222 ns (N=4096) | 4208 ns..4223 ns | 10.4 us | 4220 ns | 94 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 23 ns (N=4096) | 23 ns..23 ns | 608 ns | 22 ns | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 860 ns (N=4096) | 860 ns..862 ns | 12.1 us | 858 ns | 112 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 20 ns (N=4096) | 20 ns..20 ns | 128 ns | 20 ns | 34 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 263 ns (N=4096) | 263 ns..263 ns | 1248 ns | 262 ns | 94 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 93.6 us (N=1024) | 89.6 us..95.6 us | 157.1 us | 91.6 us | 97 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 67.3 us (N=4096) | 67.3 us..67.4 us | 68.0 us | 67.3 us | 95 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 19 ns (N=4096) | 19 ns..19 ns | 128 ns | 19 ns | 90 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 164.4 us (N=1024) | 164.3 us..164.7 us | 160.7 us | 164.4 us | 113 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 2.50 ms (N=64) | 2.50 ms..2.51 ms | 2.50 ms | 2.50 ms | 157 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 1.08 ms (N=256) | 1.08 ms..1.08 ms | 1.08 ms | 1.08 ms | 107 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 21 ns (N=4096) | 21 ns..21 ns | 608 ns | 20 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 263 ns (N=4096) | 263 ns..263 ns | 448 ns | 263 ns | 34 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 4207 ns (N=4096) | 4207 ns..4207 ns | 4512 ns | 4207 ns | 95 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 264 ns (N=4096) | 264 ns..264 ns | 448 ns | 264 ns | 94 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 23 ns (N=4096) | 23 ns..23 ns | 128 ns | 23 ns | 90 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 7861 ns (N=4096) | 7860 ns..7900 ns | 158.8 us | 7827 ns | 107 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 8.7 ns (N=4096) | 8.7 ns..8.7 ns | 576 ns | 8.6 ns | 33 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 7827 ns (N=4096) | 7827 ns..7866 ns | 9728 ns | 7827 ns | 106 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 864 ns (N=4096) | 858 ns..864 ns | 2752 ns | 863 ns | 103 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 262 ns (N=4096) | 262 ns..262 ns | 1248 ns | 261 ns | 34 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 8.7 ns (N=4096) | 8.7 ns..8.7 ns | 128 ns | 8.7 ns | 34 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 213 ns (N=4096) | 211 ns..215 ns | 0.0 ns | 213 ns | 42 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 102 ns (N=4096) | 102 ns..102 ns | 816 ns | 102 ns | 130 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 4012 ns (N=4096) | 4008 ns..4015 ns | 4992 ns | 4011 ns | 332 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 2798 ns (N=4096) | 2796 ns..2802 ns | 3904 ns | 2799 ns | 327 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 563 ns (N=4096) | 562 ns..563 ns | 0.0 ns | 563 ns | 75 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 79.0 us (N=1024) | 78.8 us..79.1 us | 66.6 us | 79.1 us | 137 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 11.1 us (N=4096) | 11.1 us..11.2 us | 12.4 us | 11.1 us | 333 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 10.3 us (N=4096) | 8284 ns..16.0 us | 6304 ns | 8627 ns | 133 ns |
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 3261 ns (N=4096) | 3260 ns..3262 ns | 1264 ns | 3260 ns | 134 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 1621 ns (N=4096) | 1621 ns..1623 ns | 1072 ns | 1618 ns | 134 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 6192 ns (N=4096) | 6189 ns..6195 ns | 7216 ns | 6191 ns | 331 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 6376 ns (N=4096) | 6375 ns..6419 ns | 7616 ns | 6377 ns | 330 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 4136 ns (N=4096) | 4135 ns..4138 ns | 5360 ns | 4141 ns | 330 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 2782 ns (N=4096) | 2781 ns..2784 ns | 3920 ns | 2775 ns | 330 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 570 ns (N=4096) | 570 ns..570 ns | 1536 ns | 569 ns | 138 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 13 ns (N=4096) | 12 ns..13 ns | 0.0 ns | 12 ns | 41 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 6298 ns (N=4096) | 6297 ns..6298 ns | 7776 ns | 6296 ns | 329 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | 2.5 ns (N=4096) | 2.2 ns..2.5 ns | 0.0 ns | 2.7 ns | 26 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 3.0 ns (N=4096) | 2.8 ns..3.0 ns | 0.0 ns | 3.0 ns | 21 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | 82 ns (N=4096) | 82 ns..82 ns | 0.0 ns | 82 ns | 176 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 160 ns (N=4096) | 158 ns..161 ns | 1840 ns | 160 ns | 232 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 3.8 ns (N=4096) | 3.5 ns..4.0 ns | 0.0 ns | 3.7 ns | 21 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.2 ns | 0.0 ns | 2.3 ns | 16 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | 1.0 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 1.0 ns | 13 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 76 ns | 176 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 118 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 2.8 ns (N=4096) | 2.8 ns..3.0 ns | 0.0 ns | 2.7 ns | 25 ns |
| vkCmdPushConstants | 128 B | trivial | 8.0 ns (N=4096) | 7.8 ns..8.0 ns | 0.0 ns | 8.0 ns | 20 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 6.8 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 13 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 2.2 ns (N=4096) | 2.0 ns..2.2 ns | 0.0 ns | 2.3 ns | 118 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | 10 ns (N=4096) | 9.8 ns..10 ns | 0.0 ns | 10 ns | 41 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.0 ns | 0.0 ns | 4.0 ns | 21 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 24 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 3.2 ns (N=4096) | 3.0 ns..3.2 ns | 0.0 ns | 3.3 ns | 23 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 5.8 ns (N=4096) | 5.5 ns..5.8 ns | 0.0 ns | 5.5 ns | 21 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 78 ns..78 ns | 0.0 ns | 78 ns | 194 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | 1.8 ns (N=4096) | 1.5 ns..1.9 ns | 0.0 ns | 2.0 ns | 6.7 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 4.6 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.5 ns | 35 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | 5.4 ns (N=4096) | 5.2 ns..5.5 ns | 0.0 ns | 5.5 ns | 7.5 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | 4.0 ns (N=4096) | 4.0 ns..4.0 ns | 0.0 ns | 4.0 ns | 10 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | 7.5 ns (N=4096) | 7.4 ns..7.5 ns | 0.0 ns | 7.7 ns | 36 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | 1.5 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.7 ns | 9.4 ns |
| vkCmdPushConstants | 4 B | trivial | 1.2 ns (N=4096) | 1.2 ns..1.5 ns | 0.0 ns | 1.3 ns | 15 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 78 ns (N=4096) | 77 ns..78 ns | 0.0 ns | 77 ns | 203 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 28 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 102 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | 2.2 ns (N=4096) | 2.1 ns..2.5 ns | 0.0 ns | 2.3 ns | 20 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.7 ns | 5.0 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 3.2 ns (N=4096) | 3.0 ns..3.4 ns | 0.0 ns | 3.0 ns | 28 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 159 ns (N=4096) | 158 ns..166 ns | 1984 ns | 159 ns | 366 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | 0.5 ns (N=4096) | 0.5 ns..0.6 ns | 0.0 ns | 0.7 ns | 8.4 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.8 ns..4.0 ns | 512 ns | 3.7 ns | 22 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 2.2 ns (N=4096) | 2.0 ns..2.2 ns | 0.0 ns | 2.3 ns | 16 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 8.8 ns (N=4096) | 8.8 ns..9.0 ns | 0.0 ns | 8.7 ns | 33 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 4.0 ns (N=4096) | 3.8 ns..4.2 ns | 0.0 ns | 4.0 ns | 34 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 6.5 ns (N=4096) | 6.5 ns..6.8 ns | 0.0 ns | 6.3 ns | 25 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 158 ns (N=4096) | 157 ns..158 ns | 1920 ns | 157 ns | 204 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 0.7 ns | 7.2 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 1.0 ns (N=4096) | 0.8 ns..1.0 ns | 0.0 ns | 1.0 ns | 5.9 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 14 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.5 ns..2.8 ns | 0.0 ns | 2.3 ns | 21 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.2 ns..2.5 ns | 0.0 ns | 2.3 ns | 20 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 11 ns (N=4096) | 10 ns..11 ns | 0.0 ns | 10 ns | 56 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 6.8 ns (N=4096) | 6.8 ns..7.0 ns | 0.0 ns | 6.7 ns | 21 ns |
| vkCmdPushConstants | 16 B | trivial | 1.5 ns (N=4096) | 1.5 ns..1.8 ns | 0.0 ns | 1.7 ns | 13 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | 4.0 ns (N=4096) | 4.0 ns..4.1 ns | 0.0 ns | 4.0 ns | 9.6 ns |
| vkCmdPushConstants | 64 B | trivial | 4.2 ns (N=4096) | 4.2 ns..4.5 ns | 0.0 ns | 4.3 ns | 19 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 8.0 ns (N=4096) | 8.0 ns..8.2 ns | 512 ns | 8.0 ns | 50 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 163 ns (N=4096) | 159 ns..179 ns | 1888 ns | 163 ns | 387 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 84 ns (N=4096) | 84 ns..84 ns | 0.0 ns | 84 ns | 198 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 3.2 ns (N=4096) | 3.2 ns..3.5 ns | 0.0 ns | 3.0 ns | 25 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 5.2 ns (N=4096) | 5.0 ns..5.5 ns | 0.0 ns | 5.0 ns | 33 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | 0.2 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.3 ns | 5.3 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 4.0 ns (N=4096) | 3.8 ns..4.0 ns | 0.0 ns | 3.7 ns | 41 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | 0.8 ns (N=4096) | 0.6 ns..0.8 ns | 0.0 ns | 0.7 ns | 9.2 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 5.8 ns (N=4096) | 5.5 ns..6.0 ns | 0.0 ns | 5.7 ns | 45 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | 0.2 ns (N=4096) | 0.2 ns..0.5 ns | 0.0 ns | 0.3 ns | 6.8 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 4.8 ns (N=4096) | 4.5 ns..4.8 ns | 0.0 ns | 4.7 ns | 26 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 1.2 ns (N=4096) | 1.1 ns..1.4 ns | 0.0 ns | 1.3 ns | 8.2 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 113 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | 5.0 ns (N=4096) | 4.8 ns..5.0 ns | 0.0 ns | 5.0 ns | 31 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 2.5 ns (N=4096) | 2.4 ns..2.8 ns | 0.0 ns | 2.3 ns | 23 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 3.8 ns (N=4096) | 3.5 ns..3.8 ns | 0.0 ns | 3.7 ns | 20 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 76 ns (N=4096) | 76 ns..76 ns | 0.0 ns | 76 ns | 176 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 1253 ns (N=4096) | 1242 ns..1951 ns | 1584 ns | 1253 ns | 586 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 1160 ns (N=4096) | 1159 ns..1170 ns | 1408 ns | 1160 ns | 607 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 2979 ns (N=4096) | 2876 ns..3013 ns | 2928 ns | 2992 ns | 712 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 20 ns (N=4096) | 20 ns..20 ns | 1056 ns | 20 ns | 441 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 464 ns (N=4096) | 390 ns..468 ns | 1120 ns | 467 ns | 371 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 1198 ns (N=4096) | 1198 ns..1198 ns | 3056 ns | 1198 ns | 605 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 23 ns (N=4096) | 23 ns..23 ns | 960 ns | 23 ns | 581 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 4161 ns (N=4096) | 4123 ns..4227 ns | 3744 ns | 4140 ns | 814 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 1342 ns (N=4096) | 1342 ns..1342 ns | 3072 ns | 1342 ns | 737 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 387 ns (N=4096) | 386 ns..387 ns | 1120 ns | 387 ns | 432 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 25 ns (N=4096) | 25 ns..25 ns | 944 ns | 25 ns | 642 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 1546 ns (N=4096) | 1540 ns..1549 ns | 1824 ns | 1545 ns | 560 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 1161 ns (N=4096) | 1159 ns..1166 ns | 1440 ns | 1161 ns | 604 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 2963 ns (N=4096) | 2872 ns..3013 ns | 1536 ns | 2984 ns | 688 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 25 ns (N=4096) | 25 ns..25 ns | 896 ns | 25 ns | 541 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 139 ns (N=4096) | 138 ns..140 ns | 896 ns | 140 ns | 520 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 542 ns (N=4096) | 541 ns..554 ns | 1456 ns | 542 ns | 582 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 779 ns (N=4096) | 779 ns..851 ns | 1488 ns | 779 ns | 528 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 25 ns (N=4096) | 25 ns..25 ns | 896 ns | 25 ns | 663 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 156 ns (N=4096) | 155 ns..156 ns | 1600 ns | 155 ns | 498 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 1547 ns (N=4096) | 1543 ns..1550 ns | 1872 ns | 1547 ns | 547 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 585 ns (N=4096) | 584 ns..703 ns | 1328 ns | 585 ns | 425 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 22 ns (N=4096) | 22 ns..22 ns | 896 ns | 22 ns | 512 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 211 ns (N=4096) | 209 ns..212 ns | 1120 ns | 210 ns | 481 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 4219 ns (N=4096) | 4179 ns..4250 ns | 1616 ns | 4262 ns | 665 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 4246 ns (N=4096) | 4236 ns..4286 ns | 3616 ns | 4237 ns | 669 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 1628 ns (N=4096) | 1550 ns..1628 ns | 1792 ns | 1628 ns | 657 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 775 ns (N=4096) | 772 ns..778 ns | 1280 ns | 775 ns | 517 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 386 ns (N=4096) | 386 ns..387 ns | 1184 ns | 386 ns | 444 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 20 ns (N=4096) | 20 ns..20 ns | 992 ns | 20 ns | 431 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 4194 ns (N=4096) | 4125 ns..4225 ns | 1632 ns | 4229 ns | 764 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 25 ns (N=4096) | 25 ns..25 ns | 992 ns | 25 ns | 520 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 467 ns (N=4096) | 387 ns..468 ns | 1104 ns | 466 ns | 388 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 585 ns (N=4096) | 584 ns..588 ns | 1312 ns | 585 ns | 486 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 23 ns (N=4096) | 23 ns..23 ns | 944 ns | 23 ns | 592 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 320 ns (N=4096) | 320 ns..320 ns | 1888 ns | 320 ns | 667 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 1196 ns (N=4096) | 1196 ns..1199 ns | 2048 ns | 1195 ns | 601 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 138 ns (N=4096) | 136 ns..140 ns | 1024 ns | 139 ns | 376 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 212 ns (N=4096) | 211 ns..314 ns | 1088 ns | 211 ns | 419 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 1546 ns (N=4096) | 1543 ns..1549 ns | 1856 ns | 1544 ns | 681 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 23 ns (N=4096) | 23 ns..23 ns | 1520 ns | 22 ns | 553 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 139 ns (N=4096) | 137 ns..142 ns | 928 ns | 141 ns | 375 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 21 ns (N=4096) | 21 ns..21 ns | 1360 ns | 21 ns | 435 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 4800 ns (N=4096) | 4800 ns..4801 ns | 5120 ns | 4800 ns | 25 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 76.6 us (N=1024) | 76.6 us..76.6 us | 76.8 us | 76.6 us | 25 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 15 ns (N=4096) | 15 ns..16 ns | 1024 ns | 14 ns | 23 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 92 ns (N=4096) | 92 ns..92 ns | 0.0 ns | 92 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 12 ns (N=4096) | 12 ns..12 ns | 0.0 ns | 12 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 150 ns (N=4096) | 150 ns..151 ns | 0.0 ns | 150 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 11 ns..12 ns | 0.0 ns | 12 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1197 ns (N=4096) | 1197 ns..1198 ns | 2048 ns | 1196 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 28 ns (N=4096) | 27 ns..28 ns | 0.0 ns | 27 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 19.2 us (N=4096) | 19.2 us..19.2 us | 20.5 us | 19.2 us | 25 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 42 ns (N=4096) | 42 ns..42 ns | 512 ns | 41 ns | 23 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 3.0 ns (N=4096) | 2.8 ns..3.0 ns | 0.0 ns | 3.0 ns | 16 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 1194 ns (N=4096) | 1194 ns..1194 ns | 2048 ns | 1193 ns | 24 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 260 ns (N=4096) | 259 ns..262 ns | 2048 ns | 261 ns | 235 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 19.2 us (N=4096) | 19.2 us..19.2 us | 20.5 us | 19.2 us | 25 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 4789 ns (N=4096) | 4789 ns..4789 ns | 5120 ns | 4787 ns | 25 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 4325 ns (N=4096) | 4314 ns..4375 ns | 7168 ns | 4321 ns | 16 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 11 ns (N=4096) | 10 ns..11 ns | 0.0 ns | 12 ns | 23 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 76.6 us (N=1024) | 76.6 us..76.6 us | 79.9 us | 76.5 us | 25 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 2.2 ns | 1201 ns | 94 ns | 1304 ns | 2974 ns | 4313 ns | 31.9 us | 31.9 us |
| trivial, blend off, depth on | 2.2 ns | 1202 ns | 94 ns | 1394 ns | 2994 ns | 6479 ns | 31.7 us | 31.9 us |
| trivial, blend on, depth off | 2.2 ns | 1199 ns | 94 ns | 1303 ns | 2994 ns | 4179 ns | 31.9 us | 31.9 us |
| trivial, blend on, depth on | 2.2 ns | 1202 ns | 94 ns | 1444 ns | 2994 ns | 5497 ns | 31.7 us | 37.5 us |
| medium, blend off, depth off | 2.2 ns | 2374 ns | 94 ns | 3096 ns | 2994 ns | 6658 ns | 31.9 us | 31.9 us |
| medium, blend off, depth on | 2.2 ns | 2461 ns | 93 ns | 3224 ns | 2994 ns | 7848 ns | 31.7 us | 32.5 us |
| medium, blend on, depth off | 2.2 ns | 2463 ns | 94 ns | 3226 ns | 2994 ns | 6808 ns | 31.7 us | 31.9 us |
| medium, blend on, depth on | 2.2 ns | 2546 ns | 94 ns | 3316 ns | 2994 ns | 7290 ns | 31.9 us | 31.9 us |
| heavy, blend off, depth off | 2.2 ns | 37.7 us | 94 ns | 43.9 us | 2974 ns | 68.8 us | 31.7 us | 139.3 us |
| heavy, blend off, depth on | 2.2 ns | 37.8 us | 94 ns | 43.6 us | 2994 ns | 69.4 us | 31.7 us | 139.9 us |
| heavy, blend on, depth off | 2.2 ns | 37.7 us | 94 ns | 43.7 us | 2994 ns | 69.5 us | 31.7 us | 139.7 us |
| heavy, blend on, depth on | 2.2 ns | 37.9 us | 94 ns | 43.7 us | 2974 ns | 69.2 us | 31.9 us | 140.0 us |
| **median** | 2.2 ns | 2462 ns | 94 ns | 3225 ns | 2994 ns | 7049 ns | 31.7 us | 32.2 us |

Median over every draw case: 3045 ns.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 158 ns | 240 ns | 890 ns | 7905 ns |
| medium | 178 ns | 240 ns | 887 ns | 7906 ns |
| heavy | 216 ns | 380 ns | 4614 ns | 72.8 us |
| **median** | 178 ns | 240 ns | 890 ns | 7906 ns |

Median over every dispatch case: 633 ns.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 15.8 us (N=4096) | 15.8 us..15.8 us | 17.6 us | 15.8 us | 215 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 1926 ns (N=4096) | 1894 ns..1945 ns | 2752 ns | 1927 ns | 580 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 296 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 713 ns (N=4096) | 713 ns..714 ns | 112 ns | 718 ns | 429 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 813 ns (N=4096) | 812 ns..819 ns | 192 ns | 819 ns | 246 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 817 ns (N=4096) | 813 ns..820 ns | 224 ns | 823 ns | 319 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 209 ns (N=4096) | 206 ns..210 ns | 0.0 ns | 210 ns | 581 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 8887 ns (N=4096) | 8871 ns..8910 ns | 9312 ns | 8888 ns | 404 ns |
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 57 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 16.8 us (N=4096) | 16.8 us..16.9 us | 17.5 us | 16.8 us | 529 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 1909 ns (N=4096) | 1885 ns..1933 ns | 2240 ns | 1903 ns | 462 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 715 ns (N=4096) | 715 ns..717 ns | 96 ns | 720 ns | 318 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 1716 ns (N=4096) | 1715 ns..1716 ns | 3728 ns | 1715 ns | 213 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 3334 ns (N=4096) | 3334 ns..3335 ns | 4096 ns | 3334 ns | 1542 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 1921 ns (N=4096) | 1894 ns..1956 ns | 2752 ns | 1925 ns | 410 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 8878 ns (N=4096) | 8873 ns..8942 ns | 9424 ns | 8880 ns | 573 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 890 ns (N=4096) | 890 ns..891 ns | 288 ns | 891 ns | 455 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 203 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 16.8 us (N=4096) | 16.7 us..16.8 us | 17.6 us | 16.8 us | 767 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 893 ns (N=4096) | 893 ns..899 ns | 288 ns | 897 ns | 287 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 15.8 us (N=4096) | 15.7 us..15.8 us | 17.4 us | 15.8 us | 216 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 1344 ns (N=4096) | 1344 ns..1344 ns | 2048 ns | 1344 ns | 695 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 1344 ns (N=4096) | 1344 ns..1428 ns | 2048 ns | 1342 ns | 640 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 17 ns (N=4096) | 17 ns..17 ns | 128 ns | 17 ns | 64 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 723 ns (N=4096) | 723 ns..725 ns | 128 ns | 727 ns | 282 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 131 ns (N=4096) | 131 ns..131 ns | 288 ns | 131 ns | 66 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 1193 ns (N=4096) | 1193 ns..1198 ns | 2048 ns | 1193 ns | 606 ns |
| pair clear+draw | pass(load) + draw | trivial | 1198 ns (N=4096) | 1198 ns..1213 ns | 3072 ns | 1198 ns | 604 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 715 ns (N=4096) | 714 ns..716 ns | 128 ns | 720 ns | 248 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 2775 ns (N=4096) | 2747 ns..2778 ns | 3680 ns | 2778 ns | 770 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 2789 ns (N=4096) | 2755 ns..2806 ns | 3712 ns | 2790 ns | 531 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 8949 ns (N=4096) | 8918 ns..9002 ns | 9248 ns | 8951 ns | 467 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 727 ns (N=4096) | 727 ns..727 ns | 128 ns | 728 ns | 466 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 816 ns (N=4096) | 816 ns..817 ns | 224 ns | 821 ns | 431 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 1717 ns (N=4096) | 1716 ns..1727 ns | 3680 ns | 1717 ns | 211 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 132 ns (N=4096) | 132 ns..132 ns | 304 ns | 131 ns | 57 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 6409 ns | 6220 ns..8211 ns |
| vkQueueSubmit | 2 command buffers empty | 2 | 6466 ns | 6239 ns..10.9 us |
| vkQueueSubmit | 4 command buffers empty | 4 | 6609 ns | 6150 ns..9215 ns |
| vkQueueSubmit | 8 command buffers empty | 8 | 6675 ns | 6403 ns..9849 ns |
| vkQueueSubmit | 16 command buffers empty | 16 | 6909 ns | 6767 ns..11.0 us |
| vkQueueSubmit | 32 command buffers empty | 32 | 7444 ns | 7106 ns..10.1 us |
| vkQueueSubmit | 64 command buffers empty | 64 | 8356 ns | 8078 ns..12.3 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 6509 ns | 6212 ns..9238 ns |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 6406 ns | 6301 ns..10.5 us |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 6659 ns | 6356 ns..8967 ns |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 6825 ns | 6512 ns..10.2 us |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 6969 ns | 6797 ns..9669 ns |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 7556 ns | 7308 ns..12.3 us |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 8491 ns | 8345 ns..13.3 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 6512 ns | 6140 ns..9649 ns |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 6550 ns | 6465 ns..8090 ns |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 6512 ns | 6286 ns..10.1 us |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 6778 ns | 6408 ns..8494 ns |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 7028 ns | 6943 ns..10.6 us |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 7450 ns | 6858 ns..10.6 us |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 8206 ns | 8044 ns..12.0 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 6506 ns | 6248 ns..8801 ns |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 6556 ns | 6431 ns..10.6 us |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 6609 ns | 6474 ns..9660 ns |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 6731 ns | 6453 ns..9968 ns |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 7034 ns | 6928 ns..9990 ns |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 7466 ns | 6839 ns..12.0 us |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 8266 ns | 8119 ns..12.1 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 6644 ns | 6542 ns..9477 ns |
| vkWaitForFences | signaled fence | 1 | 228 ns | 228 ns..232 ns |
| vkGetFenceStatus | signaled fence | 1 | 217 ns | 216 ns..220 ns |
| vkResetFences | unsignaled fence | 1 | 164 ns | 163 ns..165 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 24 ns | 24 ns..24 ns |
| vkWaitSemaphores | value reached | 1 | 3291 ns | 3166 ns..3534 ns |
| vkSignalSemaphore | host signal | 1 | 1358 ns | 1334 ns..1413 ns |
| vkWaitForFences | submit+wait round trip | 1 | 30.7 us | 30.5 us..32.5 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 33.2 us | 31.0 us..38.5 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 39.5 us | 37.5 us..46.5 us |
