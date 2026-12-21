
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 720 ns | 0.1 ns | 73 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 440 ns | 0.0 ns | 62 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 548 ns (N=4096) | 547 ns..616 ns | 1240 ns | 543 ns | 282 ns |
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 800 ns | 0.0 ns | 40 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 260 ns (N=4096) | 260 ns..274 ns | 280 ns | 248 ns | 11 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 1326 ns (N=4096) | 1322 ns..1339 ns | 1600 ns | 1325 ns | 69 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 760 ns | 0.0 ns | 86 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 480 ns | 0.0 ns | 64 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 680 ns | 0.0 ns | 73 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 548 ns (N=4096) | 547 ns..549 ns | 1280 ns | 548 ns | 264 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 260 ns (N=4096) | 260 ns..260 ns | 260 ns | 260 ns | 14 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 720 ns | 0.0 ns | 74 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 260 ns (N=4096) | 260 ns..260 ns | 280 ns | 258 ns | 12 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 760 ns | 0.0 ns | 48 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 400 ns | 0.0 ns | 56 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.3 ns (N=4096) | 0.2 ns..0.3 ns | 720 ns | 0.1 ns | 106 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 46 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 680 ns | 0.1 ns | 172 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 1404 ns (N=4096) | 1401 ns..1416 ns | 3320 ns | 1406 ns | 77 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 46 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.2 ns..0.3 ns | 760 ns | 0.0 ns | 59 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 760 ns | 0.0 ns | 64 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 680 ns | 0.0 ns | 64 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 400 ns | 0.1 ns | 55 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 640 ns | 0.0 ns | 46 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 520 ns | 0.0 ns | 47 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 760 ns | 0.1 ns | 154 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 0.1 ns (N=4096) | 0.1 ns..0.1 ns | 360 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 560 ns | 0.0 ns | 41 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 720 ns | 0.0 ns | 41 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 45 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 0.2 ns (N=4096) | 0.1 ns..0.2 ns | 640 ns | 0.0 ns | 47 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 680 ns | 0.0 ns | 47 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 1403 ns (N=4096) | 1398 ns..1413 ns | 2600 ns | 1404 ns | 128 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 760 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 480 ns | 0.0 ns | 41 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 1324 ns (N=4096) | 1321 ns..1338 ns | 1600 ns | 1324 ns | 117 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 47 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 1040 ns | 0.0 ns | 40 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 0.3 ns (N=4096) | 0.2 ns..0.3 ns | 720 ns | 0.0 ns | 84 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 260 ns (N=4096) | 260 ns..296 ns | 280 ns | 248 ns | 13 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.2 ns | 760 ns | 0.0 ns | 54 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 0.1 ns (N=4096) | 0.1 ns..0.2 ns | 600 ns | 0.0 ns | 46 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 4366 ns (N=4096) | 4354 ns..4506 ns | 165.7 us | 4329 ns | 885 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 171 ns (N=4096) | 171 ns..171 ns | 1600 ns | 171 ns | 186 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 144.4 us (N=1024) | 143.7 us..153.7 us | 153.7 us | 144.3 us | 195 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 170 ns (N=4096) | 169 ns..170 ns | 280 ns | 194 ns | 185 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 171 ns (N=4096) | 145 ns..171 ns | 960 ns | 193 ns | 188 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 4285 ns (N=4096) | 4264 ns..4320 ns | 4220 ns | 4290 ns | 185 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 463 ns (N=4096) | 461 ns..463 ns | 13.0 us | 460 ns | 885 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 173 ns (N=4096) | 172 ns..174 ns | 10.5 us | 195 ns | 185 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 169 ns (N=4096) | 169 ns..170 ns | 320 ns | 193 ns | 185 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 192.0 us (N=1024) | 191.7 us..192.3 us | 244.4 us | 191.7 us | 883 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 414 ns (N=4096) | 413 ns..415 ns | 3480 ns | 414 ns | 888 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 414 ns (N=4096) | 412 ns..415 ns | 2960 ns | 415 ns | 889 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 171 ns (N=4096) | 112 ns..172 ns | 400 ns | 197 ns | 184 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 3404 ns (N=4096) | 3372 ns..3426 ns | 10.4 us | 3419 ns | 885 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 2.60 ms (N=64) | 2.59 ms..2.73 ms | 2.58 ms | 2.60 ms | 1198 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 414 ns (N=4096) | 413 ns..415 ns | 2320 ns | 415 ns | 881 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 2.45 ms (N=64) | 2.44 ms..2.60 ms | 2.44 ms | 2.45 ms | 250 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 169 ns (N=4096) | 169 ns..170 ns | 960 ns | 187 ns | 184 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 169 ns (N=4096) | 106 ns..169 ns | 320 ns | 195 ns | 186 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 414 ns (N=4096) | 413 ns..415 ns | 2940 ns | 415 ns | 888 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 196.8 us (N=1024) | 196.4 us..197.0 us | 194.3 us | 196.4 us | 193 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 460 ns (N=4096) | 459 ns..461 ns | 2080 ns | 460 ns | 891 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 415 ns (N=4096) | 413 ns..415 ns | 3680 ns | 415 ns | 889 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 413 ns (N=4096) | 411 ns..414 ns | 2660 ns | 415 ns | 887 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 5531 ns (N=4096) | 5482 ns..5711 ns | 11.3 us | 5540 ns | 941 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 389 ns (N=4096) | 387 ns..392 ns | 1140 ns | 390 ns | 951 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 1460 ns (N=4096) | 1455 ns..1470 ns | 5200 ns | 1460 ns | 1012 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 7728 ns (N=4096) | 7689 ns..7739 ns | 17.5 us | 7705 ns | 997 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 1461 ns (N=4096) | 1456 ns..1470 ns | 5120 ns | 1463 ns | 1007 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 45.5 us (N=4096) | 44.7 us..45.7 us | 54.8 us | 45.8 us | 942 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 6114 ns (N=4096) | 6058 ns..6168 ns | 17.5 us | 6157 ns | 1000 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 2866 ns (N=4096) | 2843 ns..2957 ns | 5640 ns | 2871 ns | 952 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 1199 ns (N=4096) | 1198 ns..1200 ns | 2520 ns | 1198 ns | 377 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 518 ns (N=4096) | 515 ns..524 ns | 320 ns | 590 ns | 382 ns |
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 1540 ns (N=4096) | 1539 ns..1545 ns | 3720 ns | 1540 ns | 731 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 11.1 us (N=4096) | 10.9 us..11.4 us | 20.9 us | 11.2 us | 941 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 18.5 us (N=4096) | 18.4 us..18.6 us | 46.2 us | 18.5 us | 1001 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 9162 ns (N=4096) | 9136 ns..9258 ns | 22.0 us | 9159 ns | 1000 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 3550 ns (N=4096) | 3533 ns..3560 ns | 10.8 us | 3527 ns | 1005 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 272 ns (N=4096) | 271 ns..273 ns | 1120 ns | 273 ns | 403 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 3273 ns (N=4096) | 3244 ns..3305 ns | 10.6 us | 3285 ns | 1013 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 11 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 13 ns (N=4096) | 13 ns..13 ns | 240 ns | 13 ns | 30 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 5.2 ns (N=4096) | 5.1 ns..5.6 ns | 880 ns | 5.1 ns | 27 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 9.7 ns (N=4096) | 9.7 ns..9.7 ns | 1640 ns | 9.7 ns | 38 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 3.0 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 9.7 ns (N=4096) | 9.7 ns..9.7 ns | 1600 ns | 9.7 ns | 23 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 5.9 ns (N=4096) | 5.7 ns..6.1 ns | 1120 ns | 5.7 ns | 9.1 ns |
| vkCmdPushConstants | 16 B | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.0 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 86 ns (N=4096) | 86 ns..86 ns | 880 ns | 86 ns | 29 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 5.1 ns (N=4096) | 5.1 ns..5.2 ns | 840 ns | 5.1 ns | 25 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 5.1 ns (N=4096) | 5.1 ns..5.1 ns | 840 ns | 5.1 ns | 18 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.5 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.7 ns |
| vkCmdPushConstants | 4 B | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.2 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.5 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 3.0 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 8.6 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 13 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 331 ns (N=4096) | 255 ns..431 ns | 840 ns | 355 ns | 193 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.5 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.6 ns |
| vkCmdPushConstants | 64 B | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 5.6 ns |
| vkCmdPushConstants | 128 B | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 5.9 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 89 ns (N=4096) | 89 ns..89 ns | 280 ns | 89 ns | 36 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 86 ns (N=4096) | 86 ns..86 ns | 880 ns | 86 ns | 35 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 60 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.6 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 58 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.5 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 9.5 ns (N=4096) | 8.1 ns..9.6 ns | 840 ns | 9.5 ns | 67 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 23 ns (N=4096) | 20 ns..23 ns | 280 ns | 23 ns | 26 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 5.1 ns (N=4096) | 5.1 ns..5.2 ns | 840 ns | 5.1 ns | 20 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 12 ns (N=4096) | 12 ns..12 ns | 840 ns | 12 ns | 29 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.8 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 29 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.7 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 7.5 ns (N=4096) | 7.5 ns..7.6 ns | 260 ns | 7.7 ns | 17 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 6.1 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 5.1 ns (N=4096) | 5.1 ns..5.1 ns | 840 ns | 5.1 ns | 12 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 5.1 ns (N=4096) | 5.1 ns..5.2 ns | 880 ns | 5.1 ns | 11 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 6.5 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 160 ns (N=4096) | 160 ns..161 ns | 920 ns | 160 ns | 103 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 163 ns (N=4096) | 163 ns..164 ns | 1620 ns | 163 ns | 127 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 274 ns (N=4096) | 273 ns..498 ns | 880 ns | 269 ns | 221 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 5.2 ns (N=4096) | 5.1 ns..5.6 ns | 920 ns | 5.1 ns | 30 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 5.2 ns (N=4096) | 5.1 ns..5.9 ns | 880 ns | 5.3 ns | 36 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 17 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | -20 ns | 0.0 ns | 3.0 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.8 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 15 ns (N=4096) | 14 ns..20 ns | 840 ns | 15 ns | 29 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 5.2 ns (N=4096) | 5.1 ns..5.2 ns | 880 ns | 5.1 ns | 9.9 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 5.1 ns (N=4096) | 5.1 ns..5.1 ns | 880 ns | 5.1 ns | 22 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 154 ns (N=4096) | 90 ns..155 ns | 1600 ns | 154 ns | 27 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 6.4 ns (N=4096) | 5.5 ns..7.2 ns | 880 ns | 6.8 ns | 21 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 5.0 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 20 ns (N=4096) | 20 ns..20 ns | 880 ns | 20 ns | 24 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.4 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 23 ns (N=4096) | 23 ns..23 ns | 1600 ns | 23 ns | 30 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 83 ns (N=4096) | 82 ns..83 ns | 880 ns | 83 ns | 28 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.5 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 164 ns (N=4096) | 164 ns..164 ns | 1640 ns | 163 ns | 42 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 4.0 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 345 ns (N=4096) | 272 ns..449 ns | 880 ns | 312 ns | 204 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 60 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 10 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 82 ns (N=4096) | 82 ns..83 ns | 880 ns | 82 ns | 30 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 82 ns (N=4096) | 82 ns..82 ns | 880 ns | 82 ns | 29 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 9.5 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 321 ns (N=4096) | 321 ns..323 ns | 440 ns | 322 ns | 280 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 5861 ns (N=4096) | 5692 ns..6073 ns | 53.1 us | 5924 ns | 3001 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 4150 ns (N=4096) | 4024 ns..4498 ns | 4680 ns | 4160 ns | 2277 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 122 ns (N=4096) | 98 ns..165 ns | 200 ns | 131 ns | 78 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 5999 ns (N=4096) | 5850 ns..6105 ns | 11.1 us | 5986 ns | 3166 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 125 ns (N=4096) | 124 ns..125 ns | 160 ns | 142 ns | 140 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 67 ns (N=4096) | 67 ns..86 ns | 160 ns | 67 ns | 84 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 159 ns (N=4096) | 111 ns..191 ns | 200 ns | 178 ns | 104 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 1561 ns (N=4096) | 1539 ns..1781 ns | 3920 ns | 1566 ns | 852 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 123 ns (N=4096) | 84 ns..125 ns | 160 ns | 131 ns | 142 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 196 ns (N=4096) | 170 ns..321 ns | 440 ns | 170 ns | 152 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 5931 ns (N=4096) | 5850 ns..6082 ns | 7120 ns | 5866 ns | 3165 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 170 ns (N=4096) | 170 ns..170 ns | 240 ns | 170 ns | 152 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 101 ns (N=4096) | 67 ns..124 ns | 160 ns | 113 ns | 84 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 320 ns (N=4096) | 318 ns..321 ns | 240 ns | 326 ns | 282 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 136 ns (N=4096) | 136 ns..138 ns | 200 ns | 136 ns | 119 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 5795 ns (N=4096) | 5663 ns..6026 ns | 54.1 us | 5805 ns | 2993 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 320 ns (N=4096) | 317 ns..321 ns | 240 ns | 366 ns | 280 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 126 ns (N=4096) | 78 ns..126 ns | 160 ns | 143 ns | 141 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 320 ns (N=4096) | 318 ns..322 ns | 280 ns | 342 ns | 280 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 136 ns (N=4096) | 136 ns..177 ns | 200 ns | 136 ns | 117 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 190 ns (N=4096) | 189 ns..190 ns | 200 ns | 191 ns | 104 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 101 ns (N=4096) | 101 ns..103 ns | 160 ns | 101 ns | 104 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 126 ns (N=4096) | 125 ns..130 ns | 240 ns | 126 ns | 101 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 126 ns (N=4096) | 125 ns..126 ns | 260 ns | 126 ns | 83 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 4167 ns (N=4096) | 4040 ns..4374 ns | 8560 ns | 4189 ns | 2272 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 1035 ns (N=4096) | 1035 ns..1036 ns | 1660 ns | 1035 ns | 400 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 1544 ns (N=4096) | 1537 ns..1713 ns | 3900 ns | 1544 ns | 850 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 200 ns (N=4096) | 171 ns..320 ns | 360 ns | 184 ns | 153 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 145 ns (N=4096) | 135 ns..156 ns | 200 ns | 149 ns | 116 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 1650 ns (N=4096) | 1558 ns..1803 ns | 3880 ns | 1609 ns | 930 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 2863 ns (N=4096) | 2807 ns..3067 ns | 17.1 us | 2789 ns | 1576 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 4123 ns (N=4096) | 4121 ns..4124 ns | 5100 ns | 4120 ns | 1410 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 203 ns (N=4096) | 170 ns..320 ns | 280 ns | 170 ns | 153 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 158 ns (N=4096) | 114 ns..168 ns | 200 ns | 177 ns | 103 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 124 ns (N=4096) | 67 ns..125 ns | 160 ns | 143 ns | 138 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 256 ns (N=4096) | 158 ns..256 ns | 360 ns | 256 ns | 117 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 2856 ns (N=4096) | 2801 ns..3048 ns | 17.6 us | 2757 ns | 1579 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 86 ns (N=4096) | 67 ns..125 ns | 160 ns | 93 ns | 82 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 2018 ns (N=4096) | 2006 ns..2216 ns | 5800 ns | 2018 ns | 1172 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 565 ns (N=4096) | 563 ns..572 ns | 2200 ns | 564 ns | 239 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 1683 ns (N=4096) | 1598 ns..1900 ns | 5200 ns | 1698 ns | 926 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 565 ns (N=4096) | 564 ns..566 ns | 2200 ns | 565 ns | 240 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 218 ns (N=4096) | 217 ns..224 ns | 1040 ns | 217 ns | 12 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 9639 ns (N=4096) | 9621 ns..9681 ns | 11.8 us | 9640 ns | 15 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 38.6 us (N=4096) | 38.5 us..38.6 us | 39.7 us | 38.6 us | 14 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 15 ns (N=4096) | 15 ns..15 ns | 1600 ns | 14 ns | 9.9 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 228 ns (N=4096) | 227 ns..268 ns | 1080 ns | 227 ns | 11 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 272 ns (N=4096) | 138 ns..272 ns | 960 ns | 273 ns | 11 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 270 ns (N=4096) | 270 ns..272 ns | 1760 ns | 262 ns | 12 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 9609 ns (N=4096) | 9564 ns..9698 ns | 19.7 us | 9585 ns | 14 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 39 ns (N=4096) | 39 ns..39 ns | 280 ns | 39 ns | 16 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 84 ns (N=4096) | 84 ns..198 ns | 880 ns | 89 ns | 12 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 38.7 us (N=4096) | 38.7 us..38.7 us | 39.8 us | 38.7 us | 14 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 6730 ns (N=4096) | 6726 ns..6747 ns | 36.0 us | 6730 ns | 13 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 605 ns (N=4096) | 600 ns..616 ns | 2120 ns | 605 ns | 12 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 634 ns (N=4096) | 608 ns..646 ns | 3500 ns | 632 ns | 12 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 600 ns (N=4096) | 594 ns..606 ns | 1480 ns | 600 ns | 11 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 2404 ns (N=4096) | 2327 ns..2442 ns | 6720 ns | 2368 ns | 19 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 564 ns (N=4096) | 555 ns..565 ns | 2480 ns | 564 ns | 12 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 72 ns (N=4096) | 72 ns..72 ns | 880 ns | 78 ns | 11 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 2423 ns (N=4096) | 2418 ns..2436 ns | 4140 ns | 2424 ns | 15 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 5.1 ns | 557 ns | 46 ns | 1317 ns | 1451 ns | 6728 ns | 15.4 us | 24.0 us |
| trivial, blend off, depth on | 5.1 ns | 585 ns | 46 ns | 1321 ns | 1450 ns | 6641 ns | 15.4 us | 24.0 us |
| trivial, blend on, depth off | 5.1 ns | 1952 ns | 46 ns | 2387 ns | 1449 ns | 6725 ns | 15.4 us | 24.0 us |
| trivial, blend on, depth on | 5.1 ns | 1953 ns | 46 ns | 2458 ns | 1449 ns | 7003 ns | 15.4 us | 24.0 us |
| medium, blend off, depth off | 6.6 ns | 3035 ns | 46 ns | 3740 ns | 1450 ns | 7168 ns | 15.4 us | 25.4 us |
| medium, blend off, depth on | 5.1 ns | 3046 ns | 46 ns | 3745 ns | 1450 ns | 7789 ns | 15.5 us | 25.9 us |
| medium, blend on, depth off | 9.5 ns | 3043 ns | 46 ns | 3537 ns | 1449 ns | 5690 ns | 15.4 us | 23.9 us |
| medium, blend on, depth on | 5.2 ns | 3078 ns | 46 ns | 3555 ns | 1449 ns | 6030 ns | 15.4 us | 24.2 us |
| heavy, blend off, depth off | 5.1 ns | 51.5 us | 47 ns | 57.8 us | 1450 ns | 90.9 us | 15.5 us | 173.7 us |
| heavy, blend off, depth on | 5.1 ns | 51.5 us | 47 ns | 57.7 us | 1450 ns | 89.3 us | 15.4 us | 173.3 us |
| heavy, blend on, depth off | 5.1 ns | 51.4 us | 47 ns | 57.6 us | 1450 ns | 88.3 us | 15.4 us | 172.9 us |
| heavy, blend on, depth on | 5.6 ns | 51.6 us | 49 ns | 57.7 us | 1450 ns | 88.5 us | 15.5 us | 173.1 us |
| **median** | 5.1 ns | 3044 ns | 46 ns | 3647 ns | 1450 ns | 7086 ns | 15.4 us | 24.8 us |

Median over every draw case: 3308 ns.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 7.5 ns | 47 ns | 248 ns | 3806 ns |
| medium | 9.8 ns | 26 ns | 258 ns | 4243 ns |
| heavy | 13 ns | 339 ns | 5074 ns | 82.8 us |
| **median** | 9.8 ns | 47 ns | 258 ns | 4243 ns |

Median over every dispatch case: 253 ns.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 313 ns (N=4096) | 311 ns..315 ns | 480 ns | 351 ns | 199 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 774 ns (N=4096) | 773 ns..774 ns | 1280 ns | 773 ns | 246 ns |
| pair clear+draw | pass(load) + draw | trivial | 561 ns (N=4096) | 560 ns..566 ns | 2160 ns | 560 ns | 241 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 869 ns (N=4096) | 868 ns..876 ns | 1080 ns | 870 ns | 243 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 779 ns (N=4096) | 778 ns..779 ns | 1280 ns | 779 ns | 249 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 8806 ns (N=4096) | 8765 ns..8866 ns | 16.4 us | 8812 ns | 393 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 1718 ns (N=4096) | 1717 ns..1729 ns | 2080 ns | 1717 ns | 521 ns |
| pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute | medium | 814 ns (N=4096) | 813 ns..821 ns | 1480 ns | 816 ns | 69 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 1552 ns (N=4096) | 1545 ns..1801 ns | 3960 ns | 1551 ns | 888 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 328 ns (N=4096) | 328 ns..328 ns | 880 ns | 328 ns | 347 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 369 ns (N=4096) | 366 ns..370 ns | 360 ns | 425 ns | 397 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 9008 ns (N=4096) | 8999 ns..9022 ns | 18.8 us | 8988 ns | 458 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 988 ns (N=4096) | 987 ns..989 ns | 1560 ns | 988 ns | 463 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 374 ns (N=4096) | 373 ns..375 ns | 720 ns | 375 ns | 393 ns |
| pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute | medium | 605 ns (N=4096) | 603 ns..606 ns | 1000 ns | 613 ns | 71 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 909 ns (N=4096) | 907 ns..915 ns | 1040 ns | 909 ns | 289 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 908 ns (N=4096) | 906 ns..915 ns | 1120 ns | 909 ns | 254 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 756 ns (N=4096) | 755 ns..756 ns | 1080 ns | 699 ns | 455 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 9515 ns (N=4096) | 9485 ns..9731 ns | 19.5 us | 9403 ns | 519 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 779 ns (N=4096) | 778 ns..779 ns | 1400 ns | 778 ns | 286 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 565 ns (N=4096) | 557 ns..569 ns | 2360 ns | 556 ns | 240 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 867 ns (N=4096) | 866 ns..875 ns | 1600 ns | 850 ns | 250 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 3367 ns (N=4096) | 3365 ns..3370 ns | 5440 ns | 3365 ns | 1124 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 970 ns (N=4096) | 969 ns..978 ns | 1480 ns | 971 ns | 312 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 2986 ns (N=4096) | 2979 ns..3008 ns | 6920 ns | 2984 ns | 1428 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 8793 ns (N=4096) | 8756 ns..8853 ns | 7160 ns | 8805 ns | 344 ns |
| pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute | medium | 612 ns (N=4096) | 612 ns..613 ns | 1480 ns | 600 ns | 70 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 3370 ns (N=4096) | 3368 ns..3372 ns | 5900 ns | 3368 ns | 1120 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 4765 ns (N=4096) | 4736 ns..4929 ns | 9640 ns | 4714 ns | 288 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 310 ns (N=4096) | 308 ns..312 ns | 480 ns | 358 ns | 211 ns |
| pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute | medium | 734 ns (N=4096) | 732 ns..735 ns | 1600 ns | 734 ns | 70 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 760 ns | 0.0 ns | 83 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 908 ns (N=4096) | 906 ns..915 ns | 1160 ns | 908 ns | 244 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 1544 ns (N=4096) | 1543 ns..1545 ns | 2240 ns | 1544 ns | 522 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 4770 ns (N=4096) | 4747 ns..4932 ns | 9680 ns | 4721 ns | 248 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 4777 ns (N=4096) | 4750 ns..4935 ns | 9640 ns | 4729 ns | 259 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 840 ns | 0.0 ns | 46 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 1796 ns (N=4096) | 1793 ns..1808 ns | 3080 ns | 1796 ns | 368 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 868 ns (N=4096) | 867 ns..870 ns | 1080 ns | 870 ns | 286 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 211 ns (N=4096) | 210 ns..212 ns | 320 ns | 234 ns | 349 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 3256 ns | 3125 ns..3527 ns |
| vkQueueSubmit | 2 command buffers empty | 2 | 3348 ns | 3311 ns..3622 ns |
| vkQueueSubmit | 4 command buffers empty | 4 | 3694 ns | 3657 ns..3836 ns |
| vkQueueSubmit | 8 command buffers empty | 8 | 4470 ns | 4401 ns..4598 ns |
| vkQueueSubmit | 16 command buffers empty | 16 | 5858 ns | 5719 ns..6145 ns |
| vkQueueSubmit | 32 command buffers empty | 32 | 8665 ns | 8483 ns..8919 ns |
| vkQueueSubmit | 64 command buffers empty | 64 | 14.4 us | 14.2 us..14.9 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 3331 ns | 3298 ns..3583 ns |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 3642 ns | 3528 ns..3814 ns |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 3935 ns | 3894 ns..4081 ns |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 4573 ns | 4534 ns..4780 ns |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 5946 ns | 5869 ns..6254 ns |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 8726 ns | 8544 ns..9254 ns |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 14.8 us | 14.3 us..15.1 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 3164 ns | 3117 ns..3251 ns |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 3319 ns | 3273 ns..3452 ns |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 3647 ns | 3610 ns..3834 ns |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 4401 ns | 4304 ns..4501 ns |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 5810 ns | 5637 ns..6158 ns |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 8491 ns | 8400 ns..8618 ns |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 14.1 us | 14.0 us..14.6 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 3328 ns | 3307 ns..3378 ns |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 3600 ns | 3544 ns..3780 ns |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 3955 ns | 3851 ns..4245 ns |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 4609 ns | 4524 ns..4712 ns |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 5912 ns | 5800 ns..6270 ns |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 8840 ns | 8537 ns..9635 ns |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 14.6 us | 14.4 us..15.2 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 3321 ns | 3269 ns..3415 ns |
| vkWaitForFences | signaled fence | 1 | 320 ns | 319 ns..329 ns |
| vkGetFenceStatus | signaled fence | 1 | 305 ns | 304 ns..310 ns |
| vkResetFences | unsignaled fence | 1 | 243 ns | 241 ns..248 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 286 ns | 284 ns..289 ns |
| vkWaitSemaphores | value reached | 1 | 336 ns | 333 ns..339 ns |
| vkSignalSemaphore | host signal | 1 | 381 ns | 372 ns..403 ns |
| vkWaitForFences | submit+wait round trip | 1 | 21.0 us | 20.7 us..23.4 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 21.9 us | 21.8 us..22.8 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 21.3 us | 21.1 us..23.1 us |
