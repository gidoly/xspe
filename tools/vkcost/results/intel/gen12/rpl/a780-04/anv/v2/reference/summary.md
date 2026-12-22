
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 65 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 75 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 72 ns (N=4096) | 72 ns..77 ns | 0.0 ns | 75 ns | 80 ns |
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 13 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 623 ns (N=4096) | 619 ns..674 ns | 1562 ns | 625 ns | 31 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 570 ns (N=4096) | 567 ns..610 ns | 1667 ns | 571 ns | 41 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 19 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 75 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 14 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1224 ns | 0.0 ns | 46 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 72 ns (N=4096) | 72 ns..77 ns | 0.0 ns | 75 ns | 70 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 398 ns (N=4096) | 395 ns..402 ns | 1302 ns | 399 ns | 29 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 65 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 623 ns (N=4096) | 619 ns..664 ns | 1562 ns | 624 ns | 31 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 23 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 66 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 116 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 25 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 209 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 1208 ns (N=4096) | 1200 ns..1284 ns | 2083 ns | 1210 ns | 84 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1224 ns | 0.0 ns | 25 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1224 ns | 0.0 ns | 16 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 0.4 ns (N=4096) | 0.4 ns..0.4 ns | 1458 ns | 0.0 ns | 23 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 39 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1224 ns | 0.0 ns | 66 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 15 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 1042 ns | 0.0 ns | 22 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | -0.0 ns | 23 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 24 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 0.2 ns (N=4096) | 0.2 ns..0.3 ns | 1042 ns | 0.0 ns | 9.8 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1302 ns | 0.0 ns | 16 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 13 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 15 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | -0.0 ns | 23 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 14 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1224 ns | 0.0 ns | 23 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 1380 ns (N=4096) | 1374 ns..1449 ns | 2292 ns | 1384 ns | 125 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 15 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | -0.0 ns | 13 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 542 ns (N=4096) | 538 ns..579 ns | 1875 ns | 543 ns | 75 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 24 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 13 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1198 ns | 0.0 ns | 74 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 429 ns (N=4096) | 424 ns..437 ns | 1328 ns | 427 ns | 26 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 0.4 ns (N=4096) | 0.3 ns..0.4 ns | 1458 ns | 0.0 ns | 13 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1302 ns | 0.0 ns | 25 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 110.5 us (N=1024) | 110.4 us..110.8 us | 110.6 us | 110.4 us | 676 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 3473 ns (N=4096) | 3465 ns..3496 ns | 4896 ns | 3462 ns | 540 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 328.8 us (N=256) | 328.8 us..329.5 us | 330.1 us | 328.8 us | 696 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 688 ns (N=4096) | 682 ns..698 ns | 2135 ns | 684 ns | 531 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 685 ns (N=4096) | 681 ns..696 ns | 2135 ns | 680 ns | 529 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 328.8 us (N=256) | 328.8 us..329.5 us | 330.1 us | 328.8 us | 701 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 7166 ns (N=4096) | 7163 ns..7179 ns | 10.1 us | 7153 ns | 624 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 42.7 us (N=4096) | 42.7 us..42.7 us | 44.0 us | 42.7 us | 542 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 3472 ns (N=4096) | 3465 ns..3490 ns | 4922 ns | 3463 ns | 540 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 3.02 ms (N=64) | 3.02 ms..3.03 ms | 3.01 ms | 3.02 ms | 1524 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 706 ns (N=4096) | 701 ns..715 ns | 2188 ns | 701 ns | 616 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 709 ns (N=4096) | 699 ns..719 ns | 2240 ns | 706 ns | 615 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 42.7 us (N=4096) | 42.7 us..42.7 us | 44.0 us | 42.7 us | 542 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 110.1 us (N=1024) | 110.1 us..110.5 us | 110.1 us | 110.1 us | 675 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 2.74 ms (N=64) | 2.73 ms..2.75 ms | 2.73 ms | 2.74 ms | 1513 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 1158 ns (N=4096) | 1153 ns..1166 ns | 2708 ns | 1153 ns | 626 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 5.25 ms (N=16) | 5.24 ms..5.25 ms | 5.25 ms | 5.25 ms | 3372 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 924 ns (N=4096) | 918 ns..929 ns | 2344 ns | 921 ns | 531 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 922 ns (N=4096) | 916 ns..928 ns | 2344 ns | 917 ns | 531 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 706 ns (N=4096) | 700 ns..713 ns | 2240 ns | 703 ns | 617 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 5.25 ms (N=16) | 5.24 ms..5.25 ms | 5.25 ms | 5.25 ms | 3367 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 7174 ns (N=4096) | 7170 ns..7188 ns | 10.1 us | 7161 ns | 626 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 1158 ns (N=4096) | 1153 ns..1170 ns | 2708 ns | 1154 ns | 627 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 692 ns (N=4096) | 686 ns..700 ns | 2240 ns | 688 ns | 616 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 993 ns (N=4096) | 968 ns..1001 ns | 3594 ns | 997 ns | 516 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 5941 ns (N=4096) | 5937 ns..5952 ns | 7083 ns | 5931 ns | 385 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 32.8 us (N=4096) | 32.8 us..32.8 us | 34.2 us | 32.8 us | 507 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 155.4 us (N=1024) | 155.3 us..155.7 us | 154.7 us | 155.4 us | 564 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 32.7 us (N=4096) | 32.7 us..32.7 us | 34.5 us | 32.7 us | 506 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 8475 ns (N=4096) | 8467 ns..8499 ns | 10.1 us | 8466 ns | 508 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 167.5 us (N=1024) | 167.4 us..167.8 us | 169.0 us | 167.4 us | 560 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 812 ns (N=4096) | 805 ns..820 ns | 3385 ns | 808 ns | 499 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 42.3 us (N=4096) | 42.3 us..42.3 us | 59.6 us | 42.3 us | 196 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 8040 ns (N=4096) | 8036 ns..8090 ns | 12.5 us | 8040 ns | 235 ns |
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 744 ns (N=4096) | 729 ns..764 ns | 3281 ns | 742 ns | 418 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 2698 ns (N=4096) | 2659 ns..2734 ns | 4323 ns | 2696 ns | 510 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 329.3 us (N=256) | 329.1 us..330.1 us | 330.7 us | 329.3 us | 658 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 167.0 us (N=1024) | 167.0 us..167.4 us | 168.9 us | 167.0 us | 566 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 74.2 us (N=1024) | 74.2 us..74.5 us | 74.3 us | 74.2 us | 557 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 875 ns (N=4096) | 874 ns..886 ns | 2500 ns | 873 ns | 274 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 108.2 us (N=1024) | 108.2 us..108.5 us | 110.1 us | 108.2 us | 555 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 23 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 320 ns (N=4096) | 315 ns..393 ns | 2604 ns | 319 ns | 93 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..93 ns | 2812 ns | 71 ns | 109 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 74 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 3.8 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 95 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 32 ns |
| vkCmdPushConstants | 16 B | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 9.5 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 40 ns (N=4096) | 40 ns..49 ns | 2812 ns | 40 ns | 95 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 103 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 40 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 52 ns | 0.0 ns | 2.9 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 3.0 ns |
| vkCmdPushConstants | 4 B | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 9.8 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.4 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 52 ns | 0.0 ns | 3.4 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 8.8 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 29 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 47 ns (N=4096) | 47 ns..57 ns | 2812 ns | 46 ns | 186 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 52 ns | 0.0 ns | 2.9 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.9 ns |
| vkCmdPushConstants | 64 B | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.7 ns |
| vkCmdPushConstants | 128 B | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 9.7 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 510 ns (N=4096) | 505 ns..576 ns | 2604 ns | 508 ns | 108 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 47 ns (N=4096) | 47 ns..62 ns | 2812 ns | 46 ns | 96 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 74 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 11 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 26 ns | 0.0 ns | 78 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 5.2 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 119 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 303 ns (N=4096) | 303 ns..377 ns | 2604 ns | 302 ns | 56 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..93 ns | 2812 ns | 71 ns | 110 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 68 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 26 ns | -0.0 ns | 7.7 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 78 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 3.2 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 303 ns (N=4096) | 303 ns..372 ns | 2604 ns | 302 ns | 48 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 52 ns | 0.0 ns | 9.3 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 37 ns (N=4096) | 37 ns..49 ns | 2812 ns | 36 ns | 89 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 37 ns (N=4096) | 37 ns..49 ns | 2812 ns | 36 ns | 95 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 10 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 40 ns (N=4096) | 40 ns..53 ns | 2812 ns | 39 ns | 121 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 35 ns (N=4096) | 35 ns..47 ns | 2812 ns | 35 ns | 122 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 40 ns (N=4096) | 40 ns..47 ns | 2812 ns | 39 ns | 212 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 53 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 74 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 21 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 6.6 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 7.9 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 64 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 29 ns (N=4096) | 29 ns..38 ns | 2812 ns | 28 ns | 32 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 87 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 35 ns (N=4096) | 35 ns..47 ns | 2812 ns | 35 ns | 88 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 110 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 5.4 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 85 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 2.9 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 73 ns (N=4096) | 73 ns..94 ns | 2812 ns | 71 ns | 66 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 147 ns (N=4096) | 146 ns..161 ns | 2812 ns | 146 ns | 111 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 10 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 147 ns (N=4096) | 147 ns..173 ns | 2812 ns | 146 ns | 117 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | 0.0 ns (N=4096) | -0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 8.1 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 89 ns (N=4096) | 89 ns..108 ns | 2812 ns | 88 ns | 363 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 100 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | -0.0 ns | 8.6 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 40 ns (N=4096) | 40 ns..54 ns | 2812 ns | 40 ns | 91 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 40 ns (N=4096) | 40 ns..54 ns | 2812 ns | 40 ns | 90 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | 0.0 ns (N=4096) | 0.0 ns..0.0 ns | 0.0 ns | 0.0 ns | 17 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 192 ns (N=4096) | 191 ns..199 ns | 104 ns | 193 ns | 509 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 4506 ns (N=4096) | 4499 ns..4612 ns | 6510 ns | 4515 ns | 2203 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 3480 ns (N=4096) | 3473 ns..3654 ns | 5417 ns | 3488 ns | 1671 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 157 ns (N=4096) | 154 ns..191 ns | 104 ns | 158 ns | 84 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 4529 ns (N=4096) | 4502 ns..4683 ns | 6510 ns | 4543 ns | 2405 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 172 ns (N=4096) | 171 ns..211 ns | 104 ns | 172 ns | 205 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 172 ns (N=4096) | 171 ns..211 ns | 104 ns | 172 ns | 141 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 178 ns (N=4096) | 178 ns..221 ns | 104 ns | 178 ns | 209 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 877 ns (N=4096) | 869 ns..893 ns | 3490 ns | 875 ns | 615 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 171 ns (N=4096) | 171 ns..206 ns | 104 ns | 172 ns | 205 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 192 ns (N=4096) | 191 ns..208 ns | 104 ns | 192 ns | 354 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 4514 ns (N=4096) | 4498 ns..4662 ns | 6510 ns | 4501 ns | 2403 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 191 ns (N=4096) | 191 ns..210 ns | 104 ns | 192 ns | 350 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 171 ns (N=4096) | 171 ns..213 ns | 104 ns | 172 ns | 143 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 191 ns (N=4096) | 191 ns..201 ns | 104 ns | 192 ns | 510 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 184 ns (N=4096) | 184 ns..214 ns | 104 ns | 185 ns | 278 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 4665 ns (N=4096) | 4630 ns..4723 ns | 6510 ns | 4694 ns | 2205 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 191 ns (N=4096) | 191 ns..200 ns | 104 ns | 192 ns | 509 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 172 ns (N=4096) | 171 ns..213 ns | 104 ns | 172 ns | 205 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 191 ns (N=4096) | 191 ns..194 ns | 104 ns | 192 ns | 509 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 184 ns (N=4096) | 184 ns..207 ns | 104 ns | 185 ns | 278 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 178 ns (N=4096) | 178 ns..217 ns | 104 ns | 178 ns | 207 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 178 ns (N=4096) | 178 ns..215 ns | 104 ns | 178 ns | 209 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 171 ns (N=4096) | 171 ns..212 ns | 104 ns | 172 ns | 166 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 172 ns (N=4096) | 171 ns..213 ns | 104 ns | 172 ns | 142 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 3597 ns (N=4096) | 3551 ns..3723 ns | 5417 ns | 3643 ns | 1670 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 16.5 us (N=4096) | 16.5 us..16.6 us | 12.0 us | 16.5 us | 250 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 917 ns (N=4096) | 870 ns..927 ns | 3490 ns | 928 ns | 616 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 192 ns (N=4096) | 191 ns..209 ns | 104 ns | 192 ns | 350 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 184 ns (N=4096) | 184 ns..217 ns | 104 ns | 185 ns | 281 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 936 ns (N=4096) | 912 ns..973 ns | 3490 ns | 953 ns | 696 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 1815 ns (N=4096) | 1741 ns..1835 ns | 4479 ns | 1855 ns | 1159 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 75.8 us (N=1024) | 75.8 us..76.0 us | 63.6 us | 75.8 us | 1266 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 191 ns (N=4096) | 191 ns..211 ns | 104 ns | 192 ns | 351 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 178 ns (N=4096) | 178 ns..218 ns | 104 ns | 178 ns | 211 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 172 ns (N=4096) | 171 ns..206 ns | 104 ns | 172 ns | 205 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 185 ns (N=4096) | 184 ns..216 ns | 104 ns | 185 ns | 279 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 1796 ns (N=4096) | 1699 ns..1844 ns | 4479 ns | 1829 ns | 1160 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 172 ns (N=4096) | 171 ns..213 ns | 104 ns | 172 ns | 140 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 19.1 us (N=4096) | 19.1 us..19.2 us | 20.0 us | 19.1 us | 817 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 42.1 us (N=4096) | 42.1 us..42.1 us | 44.6 us | 42.1 us | 482 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 971 ns (N=4096) | 870 ns..977 ns | 3490 ns | 973 ns | 696 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 42.1 us (N=4096) | 42.1 us..42.1 us | 44.6 us | 42.1 us | 482 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 531 ns (N=4096) | 530 ns..595 ns | 5625 ns | 529 ns | 77 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 658.0 us (N=256) | 657.9 us..658.9 us | 664.1 us | 657.9 us | 234 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 2.63 ms (N=64) | 2.63 ms..2.64 ms | 2.64 ms | 2.63 ms | 643 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 29 ns (N=4096) | 29 ns..38 ns | 2865 ns | 28 ns | 32 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 532 ns (N=4096) | 530 ns..602 ns | 5677 ns | 530 ns | 76 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 191 ns (N=4096) | 191 ns..247 ns | 5469 ns | 190 ns | 74 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 192 ns (N=4096) | 191 ns..245 ns | 5365 ns | 191 ns | 76 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 657.9 us (N=256) | 657.9 us..658.9 us | 664.2 us | 657.9 us | 235 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 1365 ns (N=4096) | 1357 ns..1424 ns | 3542 ns | 1367 ns | 90 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 901 ns (N=4096) | 895 ns..930 ns | 3750 ns | 903 ns | 108 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 2.63 ms (N=64) | 2.63 ms..2.63 ms | 2.64 ms | 2.63 ms | 656 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 99.7 us (N=1024) | 99.6 us..99.7 us | 103.8 us | 99.7 us | 57 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 41.1 us (N=4096) | 41.1 us..41.2 us | 45.6 us | 41.1 us | 114 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 41.1 us (N=4096) | 41.1 us..41.2 us | 45.7 us | 41.1 us | 114 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 1887 ns (N=4096) | 1885 ns..1949 ns | 6823 ns | 1883 ns | 81 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 164.5 us (N=1024) | 164.5 us..164.8 us | 170.6 us | 164.5 us | 114 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 1888 ns (N=4096) | 1885 ns..1938 ns | 6875 ns | 1884 ns | 81 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 1044 ns (N=4096) | 1031 ns..1079 ns | 3906 ns | 1046 ns | 112 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 164.5 us (N=1024) | 164.5 us..164.6 us | 170.5 us | 164.5 us | 113 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 29 ns | 41.1 us | 2359 ns | 46.1 us | 75.1 us | 99.6 us | 808.1 us | 806.2 us |
| trivial, blend off, depth on | 29 ns | 47.1 us | 2360 ns | 60.0 us | 75.1 us | 120.9 us | 808.1 us | 812.5 us |
| trivial, blend on, depth off | 29 ns | 41.1 us | 2360 ns | 46.1 us | 75.1 us | 117.2 us | 808.1 us | 806.3 us |
| trivial, blend on, depth on | 29 ns | 41.1 us | 2359 ns | 46.1 us | 75.1 us | 125.0 us | 808.1 us | 812.2 us |
| medium, blend off, depth off | 29 ns | 93.2 us | 2359 ns | 114.9 us | 75.1 us | 275.3 us | 808.0 us | 1.08 ms |
| medium, blend off, depth on | 29 ns | 108.9 us | 2360 ns | 117.5 us | 75.1 us | 277.4 us | 808.1 us | 1.08 ms |
| medium, blend on, depth off | 29 ns | 93.1 us | 2360 ns | 114.6 us | 75.1 us | 274.7 us | 808.0 us | 1.08 ms |
| medium, blend on, depth on | 29 ns | 108.1 us | 2360 ns | 116.8 us | 75.1 us | 276.5 us | 808.0 us | 1.08 ms |
| heavy, blend off, depth off | 29 ns | 1.43 ms | 2361 ns | 1.52 ms | 75.1 us | 3.59 ms | 808.0 us | 11.14 ms |
| heavy, blend off, depth on | 29 ns | 1.43 ms | 2361 ns | 1.52 ms | 75.1 us | 3.59 ms | 808.0 us | 11.14 ms |
| heavy, blend on, depth off | 29 ns | 1.43 ms | 2361 ns | 1.52 ms | 75.1 us | 3.59 ms | 808.0 us | 11.14 ms |
| heavy, blend on, depth on | 29 ns | 1.43 ms | 2361 ns | 1.52 ms | 75.1 us | 3.59 ms | 808.0 us | 11.14 ms |
| **median** | 29 ns | 100.7 us | 2360 ns | 115.9 us | 75.1 us | 275.9 us | 808.0 us | 1.08 ms |

Median over every draw case: 108.5 us.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 303 ns | 990 ns | 11.5 us | 179.5 us |
| medium | 298 ns | 990 ns | 11.5 us | 179.5 us |
| heavy | 300 ns | 10.8 us | 173.3 us | 2.77 ms |
| **median** | 300 ns | 990 ns | 11.5 us | 179.5 us |

Median over every dispatch case: 11.1 us.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 1426 ns (N=4096) | 1402 ns..1465 ns | 2865 ns | 1442 ns | 1048 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 43.7 us (N=4096) | 43.6 us..43.7 us | 44.4 us | 43.7 us | 590 ns |
| pair clear+draw | pass(load) + draw | trivial | 42.1 us (N=4096) | 42.1 us..42.1 us | 44.6 us | 42.1 us | 479 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 2511 ns (N=4096) | 2484 ns..2521 ns | 3255 ns | 2510 ns | 588 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 43.7 us (N=4096) | 43.6 us..43.7 us | 44.4 us | 43.7 us | 594 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 657.7 us (N=256) | 657.7 us..659.2 us | 658.9 us | 657.7 us | 1283 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 4968 ns (N=4096) | 4960 ns..4997 ns | 5729 ns | 4960 ns | 1149 ns |
| pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute | medium | 662 ns (N=4096) | 657 ns..746 ns | 2865 ns | 663 ns | 77 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 879 ns (N=4096) | 870 ns..918 ns | 3490 ns | 876 ns | 642 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 85.4 us (N=1024) | 85.4 us..85.5 us | 86.7 us | 85.4 us | 1122 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 2855 ns (N=4096) | 2849 ns..2880 ns | 4375 ns | 2847 ns | 1047 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 658.6 us (N=256) | 658.6 us..660.2 us | 659.3 us | 658.6 us | 1369 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 86.4 us (N=1024) | 86.4 us..86.4 us | 87.1 us | 86.4 us | 1216 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 85.4 us (N=1024) | 85.4 us..85.5 us | 86.7 us | 85.4 us | 1128 ns |
| pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute | medium | 846 ns (N=4096) | 838 ns..917 ns | 2865 ns | 848 ns | 77 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 1747 ns (N=4096) | 1728 ns..1764 ns | 2526 ns | 1743 ns | 600 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 1751 ns (N=4096) | 1728 ns..1767 ns | 2552 ns | 1750 ns | 597 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 3901 ns (N=4096) | 3893 ns..3936 ns | 4635 ns | 3890 ns | 1136 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 659.6 us (N=256) | 659.5 us..661.1 us | 660.3 us | 659.6 us | 1394 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 43.7 us (N=4096) | 43.6 us..43.7 us | 44.4 us | 43.6 us | 601 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 42.1 us (N=4096) | 42.1 us..42.1 us | 44.6 us | 42.1 us | 479 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 2496 ns (N=4096) | 2482 ns..2516 ns | 3281 ns | 2490 ns | 591 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 59.0 us (N=4096) | 59.0 us..59.0 us | 47.3 us | 59.0 us | 1024 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 2451 ns (N=4096) | 2436 ns..2482 ns | 3177 ns | 2446 ns | 1137 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 59.0 us (N=4096) | 59.0 us..59.0 us | 47.4 us | 59.0 us | 1215 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 657.7 us (N=256) | 657.7 us..659.2 us | 659.0 us | 657.7 us | 1340 ns |
| pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute | medium | 1361 ns (N=4096) | 1354 ns..1428 ns | 3854 ns | 1362 ns | 83 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 58.7 us (N=4096) | 58.7 us..58.7 us | 46.7 us | 58.7 us | 985 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 329.8 us (N=256) | 329.8 us..330.5 us | 330.5 us | 329.8 us | 756 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 1422 ns (N=4096) | 1395 ns..1459 ns | 2865 ns | 1437 ns | 1042 ns |
| pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute | medium | 11.8 us (N=4096) | 11.8 us..11.9 us | 14.3 us | 11.8 us | 83 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 27 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 1748 ns (N=4096) | 1725 ns..1768 ns | 2552 ns | 1747 ns | 596 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 87.3 us (N=1024) | 87.3 us..87.4 us | 88.0 us | 87.3 us | 1235 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 329.8 us (N=256) | 329.8 us..330.4 us | 330.5 us | 329.8 us | 736 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 329.8 us (N=256) | 329.8 us..330.5 us | 330.5 us | 329.8 us | 737 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 0.3 ns (N=4096) | 0.3 ns..0.3 ns | 1250 ns | 0.0 ns | 19 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 3474 ns (N=4096) | 3453 ns..3493 ns | 4375 ns | 3463 ns | 1145 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 2511 ns (N=4096) | 2477 ns..2516 ns | 3281 ns | 2508 ns | 602 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 2854 ns (N=4096) | 2849 ns..2906 ns | 4375 ns | 2844 ns | 1042 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 7161 ns | 7090 ns..7487 ns |
| vkQueueSubmit | 2 command buffers empty | 2 | 7227 ns | 7174 ns..7604 ns |
| vkQueueSubmit | 4 command buffers empty | 4 | 7369 ns | 7277 ns..7751 ns |
| vkQueueSubmit | 8 command buffers empty | 8 | 7512 ns | 7461 ns..7868 ns |
| vkQueueSubmit | 16 command buffers empty | 16 | 7911 ns | 7866 ns..8105 ns |
| vkQueueSubmit | 32 command buffers empty | 32 | 8690 ns | 8645 ns..8915 ns |
| vkQueueSubmit | 64 command buffers empty | 64 | 10.3 us | 10.2 us..10.4 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 7211 ns | 7100 ns..7559 ns |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 7255 ns | 7151 ns..7870 ns |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 7331 ns | 7245 ns..7801 ns |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 7592 ns | 7483 ns..7876 ns |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 7947 ns | 7873 ns..8210 ns |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 8784 ns | 8704 ns..9015 ns |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 10.3 us | 10.2 us..10.8 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 7129 ns | 7027 ns..7484 ns |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 7169 ns | 7090 ns..7523 ns |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 7292 ns | 7205 ns..7712 ns |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 7438 ns | 7365 ns..7825 ns |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 7798 ns | 7760 ns..8194 ns |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 8565 ns | 8526 ns..8687 ns |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 9993 ns | 9959 ns..10.2 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 7142 ns | 7019 ns..7537 ns |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 7206 ns | 7089 ns..7597 ns |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 7344 ns | 7166 ns..7683 ns |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 7444 ns | 7354 ns..7783 ns |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 7806 ns | 7714 ns..8042 ns |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 8605 ns | 8547 ns..8807 ns |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 9989 ns | 9849 ns..10.3 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 7168 ns | 7126 ns..7263 ns |
| vkWaitForFences | signaled fence | 1 | 397 ns | 391 ns..401 ns |
| vkGetFenceStatus | signaled fence | 1 | 242 ns | 240 ns..245 ns |
| vkResetFences | unsignaled fence | 1 | 190 ns | 189 ns..192 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 230 ns | 229 ns..231 ns |
| vkWaitSemaphores | value reached | 1 | 409 ns | 407 ns..415 ns |
| vkSignalSemaphore | host signal | 1 | 324 ns | 320 ns..337 ns |
| vkWaitForFences | submit+wait round trip | 1 | 43.6 us | 43.4 us..48.6 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 45.3 us | 45.1 us..45.5 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 50.9 us | 50.3 us..51.6 us |
