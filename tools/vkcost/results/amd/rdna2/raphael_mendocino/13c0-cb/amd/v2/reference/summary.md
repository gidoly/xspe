
## Sync

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 |  | 401 ns (N=4096) | 398 ns..498 ns | 480 ns | 405 ns | 200 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 106 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 |  | 1563 ns (N=4096) | 1433 ns..1636 ns | 1160 ns | 1570 ns | 378 ns |
| vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 |  | 126 ns (N=4096) | 125 ns..133 ns | -40 ns | 127 ns | 67 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 |  | 148 ns (N=4096) | 143 ns..178 ns | 40 ns | 149 ns | 14 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 |  | 581 ns (N=4096) | 573 ns..650 ns | 560 ns | 586 ns | 146 ns |
| vkCmdPipelineBarrier2 | 8 buffer barriers 256B transfer->transfer in one call, sync2 |  | 87 ns (N=4096) | 86 ns..136 ns | -40 ns | 88 ns | 239 ns |
| vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 |  | 105 ns (N=4096) | 104 ns..105 ns | -40 ns | 105 ns | 102 ns |
| vkCmdPipelineBarrier2 | 1 buffer barriers 256B transfer->transfer in one call, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 72 ns |
| vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 |  | 399 ns (N=4096) | 396 ns..400 ns | 480 ns | 398 ns | 182 ns |
| vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 |  | 1579 ns (N=4096) | 1423 ns..1634 ns | 1160 ns | 1643 ns | 453 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 |  | 142 ns (N=4096) | 142 ns..145 ns | 40 ns | 142 ns | 13 ns |
| vkCmdPipelineBarrier2 | 1 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 400 ns (N=4096) | 398 ns..403 ns | 480 ns | 403 ns | 116 ns |
| vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 |  | 143 ns (N=4096) | 142 ns..151 ns | 40 ns | 143 ns | 21 ns |
| vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 |  | 739 ns (N=4096) | 706 ns..800 ns | 560 ns | 740 ns | 85 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 |  | 105 ns (N=4096) | 104 ns..106 ns | -40 ns | 105 ns | 126 ns |
| vkCmdPipelineBarrier2 | 2 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 402 ns (N=4096) | 399 ns..405 ns | 480 ns | 404 ns | 169 ns |
| vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 88 ns | 116 ns |
| vkCmdPipelineBarrier2 | 4 image barriers 1024 rgba8 color-attachment<->shader-read in one call, sync2 |  | 667 ns (N=4096) | 488 ns..684 ns | 480 ns | 728 ns | 271 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 |  | 762 ns (N=4096) | 735 ns..890 ns | 720 ns | 771 ns | 221 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 |  | 87 ns (N=4096) | 86 ns..89 ns | -40 ns | 88 ns | 92 ns |
| vkCmdPipelineBarrier2 | 4 buffer barriers 256B transfer->transfer in one call, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 142 ns |
| vkCmdPipelineBarrier | memory all->all, sync1 |  | 782 ns (N=4096) | 776 ns..826 ns | 600 ns | 788 ns | 88 ns |
| vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 |  | 397 ns (N=4096) | 395 ns..400 ns | 480 ns | 399 ns | 106 ns |
| vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 134 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 101 ns |
| vkCmdPipelineBarrier | execution only all->all, sync1 |  | 532 ns (N=4096) | 529 ns..533 ns | 440 ns | 535 ns | 78 ns |
| vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 |  | 161 ns (N=4096) | 160 ns..167 ns | 0.0 ns | 162 ns | 70 ns |
| vkCmdPipelineBarrier2 | 16 buffer barriers 256B transfer->transfer in one call, sync2 |  | 196 ns (N=4096) | 134 ns..278 ns | -40 ns | 233 ns | 428 ns |
| vkCmdPipelineBarrier2 | execution only all->all, sync2 |  | 530 ns (N=4096) | 527 ns..532 ns | 440 ns | 531 ns | 79 ns |
| vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 |  | 207 ns (N=4096) | 201 ns..218 ns | 80 ns | 211 ns | 123 ns |
| vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 |  | 727 ns (N=4096) | 711 ns..759 ns | 520 ns | 731 ns | 85 ns |
| vkCmdPipelineBarrier2 | 2 buffer barriers 256B transfer->transfer in one call, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 173 ns |
| vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 76 ns |
| vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 |  | 128 ns (N=4096) | 126 ns..134 ns | -40 ns | 128 ns | 117 ns |
| vkCmdPipelineBarrier | memory transfer->fragment, sync1 |  | 127 ns (N=4096) | 125 ns..134 ns | -40 ns | 128 ns | 66 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 |  | 646 ns (N=4096) | 632 ns..688 ns | 600 ns | 653 ns | 101 ns |
| vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 75 ns |
| vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 |  | 161 ns (N=4096) | 160 ns..168 ns | 0.0 ns | 162 ns | 71 ns |
| vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 |  | 494 ns (N=4096) | 489 ns..517 ns | 440 ns | 498 ns | 83 ns |
| vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 |  | 127 ns (N=4096) | 125 ns..133 ns | -40 ns | 127 ns | 66 ns |
| vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 |  | 87 ns (N=4096) | 86 ns..88 ns | -40 ns | 87 ns | 75 ns |
| vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 |  | 402 ns (N=4096) | 398 ns..403 ns | 480 ns | 403 ns | 136 ns |
| vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 |  | 267 ns (N=4096) | 267 ns..277 ns | 200 ns | 267 ns | 66 ns |
| vkCmdPipelineBarrier2 | memory all->all, sync2 |  | 784 ns (N=4096) | 766 ns..838 ns | 600 ns | 786 ns | 86 ns |
| vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 |  | 203 ns (N=4096) | 201 ns..211 ns | 80 ns | 205 ns | 70 ns |

## Copies

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src host-visible |  | 233.3 us (N=1024) | 224.4 us..240.2 us | 229.2 us | 232.2 us | 187 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src host-visible |  | 292 ns (N=4096) | 292 ns..292 ns | 440 ns | 292 ns | 15 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src host-visible |  | 213.8 us (N=1024) | 205.8 us..222.6 us | 203.4 us | 213.7 us | 89 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src device-local |  | 62 ns (N=4096) | 61 ns..62 ns | 120 ns | 62 ns | 15 ns |
| vkCmdCopyBuffer | buffer->buffer 64B, src host-visible |  | 62 ns (N=4096) | 61 ns..62 ns | 120 ns | 62 ns | 15 ns |
| vkCmdCopyBuffer | buffer->buffer 4MiB, src device-local |  | 117.2 us (N=1024) | 110.3 us..124.0 us | 118.7 us | 112.4 us | 85 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src host-visible |  | 14.4 us (N=4096) | 14.0 us..14.9 us | 14.2 us | 14.2 us | 144 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src host-visible |  | 13.0 us (N=4096) | 12.6 us..13.7 us | 12.3 us | 13.0 us | 79 ns |
| vkCmdCopyBuffer | buffer->buffer 16KiB, src device-local |  | 291 ns (N=4096) | 291 ns..291 ns | 440 ns | 291 ns | 15 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src device-local |  | 4.67 ms (N=16) | 4.53 ms..4.88 ms | 4.56 ms | 4.71 ms | 575 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src device-local |  | 115 ns (N=4096) | 65 ns..124 ns | 320 ns | 113 ns | 151 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 16x16 (1KiB), src host-visible |  | 111 ns (N=4096) | 73 ns..117 ns | 300 ns | 127 ns | 143 ns |
| vkCmdCopyBuffer | buffer->buffer 256KiB, src device-local |  | 7182 ns (N=4096) | 6932 ns..7577 ns | 6600 ns | 7304 ns | 146 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 1024x1024 (4MiB), src device-local |  | 216.6 us (N=1024) | 210.8 us..243.1 us | 204.4 us | 219.7 us | 153 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4096x4096 (64MiB), src host-visible |  | 11.12 ms (N=16) | 7.59 ms..13.33 ms | 9.25 ms | 11.14 ms | 584 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src device-local |  | 557 ns (N=4096) | 553 ns..733 ns | 1040 ns | 560 ns | 262 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src host-visible |  | 7.26 ms (N=16) | 7.14 ms..7.31 ms | 7.24 ms | 7.24 ms | 350 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src host-visible |  | 74 ns (N=4096) | 74 ns..74 ns | 160 ns | 74 ns | 18 ns |
| vkCmdCopyBuffer | buffer->buffer 1KiB, src device-local |  | 74 ns (N=4096) | 73 ns..74 ns | 160 ns | 74 ns | 15 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src host-visible |  | 93 ns (N=4096) | 68 ns..97 ns | 280 ns | 95 ns | 151 ns |
| vkCmdCopyBuffer | buffer->buffer 64MiB, src device-local |  | 1.94 ms (N=64) | 1.70 ms..2.04 ms | 1.76 ms | 1.93 ms | 242 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 256x256 (256KiB), src device-local |  | 14.7 us (N=4096) | 13.9 us..15.4 us | 13.7 us | 15.1 us | 213 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 64x64 (16KiB), src host-visible |  | 559 ns (N=4096) | 549 ns..574 ns | 1040 ns | 532 ns | 141 ns |
| vkCmdCopyBufferToImage | buffer->image rgba8 4x4 (64B), src device-local |  | 88 ns (N=4096) | 67 ns..92 ns | 280 ns | 96 ns | 141 ns |

## Clears and blits

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdClearColorImage | color rgba16f 1024x1024 |  | 149.8 us (N=1024) | 143.8 us..156.6 us | 136.7 us | 150.1 us | 940 ns |
| vkCmdClearColorImage | color rgba8 256x256 |  | 4524 ns (N=4096) | 4427 ns..4661 ns | 5200 ns | 4592 ns | 661 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), nearest |  | 75.4 us (N=1024) | 72.7 us..83.9 us | 86.8 us | 75.9 us | 855 ns |
| vkCmdBlitImage | rgba32f 1024->512 (scaled), linear |  | 620.1 us (N=256) | 574.2 us..636.7 us | 652.9 us | 620.0 us | 1029 ns |
| vkCmdBlitImage | rgba8 1024->512 (scaled), linear |  | 82.3 us (N=1024) | 77.6 us..84.9 us | 73.8 us | 82.6 us | 951 ns |
| vkCmdClearColorImage | color rgba8 4096x4096 |  | 1.11 ms (N=64) | 1.08 ms..1.15 ms | 1.07 ms | 1.11 ms | 972 ns |
| vkCmdBlitImage | rgba8->rgba16f 1024->1024 (format conversion), linear |  | 190.3 us (N=1024) | 178.9 us..203.1 us | 183.5 us | 190.4 us | 772 ns |
| vkCmdClearColorImage | color rgba8 1024x1024 |  | 69.8 us (N=1024) | 67.6 us..73.7 us | 66.9 us | 69.4 us | 792 ns |
| vkCmdClearAttachments | depth d32, full 1024x1024, in pass |  | 20.4 us (N=4096) | 19.4 us..21.9 us | 26.2 us | 20.6 us | 769 ns |
| vkCmdClearDepthStencilImage | depth d32 1024x1024 |  | 70.0 us (N=4096) | 68.0 us..72.7 us | 68.3 us | 70.0 us | 788 ns |
| vkCmdClearAttachments | color rgba8, full 1024x1024, in pass |  | 27.8 us (N=4096) | 25.8 us..30.4 us | 24.3 us | 28.2 us | 735 ns |
| vkCmdClearColorImage | color rgba32f 1024x1024 |  | 326.2 us (N=256) | 313.3 us..339.8 us | 326.6 us | 323.6 us | 774 ns |
| vkCmdBlitImage | rgba32f 1024->1024 (unscaled), linear |  | 872.5 us (N=256) | 835.3 us..924.9 us | 799.6 us | 863.6 us | 790 ns |
| vkCmdBlitImage | rgba16f 1024->1024 (unscaled), linear |  | 342.4 us (N=256) | 316.4 us..357.9 us | 308.5 us | 342.7 us | 801 ns |
| vkCmdBlitImage | rgba16f 1024->512 (scaled), linear |  | 157.6 us (N=1024) | 153.6 us..169.9 us | 152.7 us | 155.4 us | 770 ns |
| vkCmdClearAttachments | color rgba8, 64x64 rect, in pass |  | 849 ns (N=4096) | 742 ns..922 ns | 1720 ns | 897 ns | 1011 ns |
| vkCmdBlitImage | rgba8 1024->1024 (unscaled), linear |  | 147.7 us (N=1024) | 137.6 us..156.6 us | 140.0 us | 151.3 us | 870 ns |

## Binds and dynamic state (alone, and with a 3-vertex draw in one pixel)

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 12 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) | trivial | 15 ns (N=4096) | 15 ns..15 ns | 80 ns | 15 ns | 25 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 33 ns |
| vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 128 ns |
| vkCmdSetColorWriteMaskEXT | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.2 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 30 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 29 ns |
| vkCmdPushConstants | 16 B | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 13 ns |
| vkCmdSetDepthBias | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 23 ns |
| vkCmdBindDescriptorSets | 3 set(s), alternate two groups, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 32 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 24 ns |
| vkCmdSetDepthTestEnable | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.3 ns |
| vkCmdSetDepthWriteEnable | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.2 ns |
| vkCmdPushConstants | 4 B | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 11 ns |
| vkCmdSetScissor | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 4.2 ns |
| vkCmdSetColorBlendEnableEXT | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 2.9 ns |
| vkCmdBindVertexBuffers | 1 binding, alternate buffers | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 9.8 ns |
| vkCmdBindDescriptorSets | 4 set(s), alternate two groups | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 26 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) | trivial | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 68 ns |
| vkCmdSetFrontFace | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.1 ns |
| vkCmdSetDepthCompareOp | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.2 ns |
| vkCmdPushConstants | 64 B | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 27 ns |
| vkCmdPushConstants | 128 B | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 49 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) | trivial|medium | 68 ns (N=4096) | 61 ns..69 ns | 80 ns | 71 ns | 45 ns |
| vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..105 ns | 960 ns | 105 ns | 126 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on | trivial | 11 ns (N=4096) | 11 ns..13 ns | -40 ns | 11 ns | 23 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 18 ns |
| vkCmdBindPipeline | graphics, switch state depth off<->on | trivial | 5.9 ns (N=4096) | 5.9 ns..5.9 ns | -40 ns | 6.0 ns | 23 ns |
| vkCmdSetBlendConstants | alternate values | trivial dynamic | 4.6 ns (N=4096) | 4.5 ns..4.9 ns | -40 ns | 4.7 ns | 8.7 ns |
| vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 14 ns | 64 ns |
| vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) | trivial | 68 ns (N=4096) | 66 ns..70 ns | 100 ns | 72 ns | 44 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 30 ns |
| vkCmdPushConstants | 128 B, +draw(3, 1px) | trivial | 33 ns (N=4096) | 31 ns..35 ns | 960 ns | 39 ns | 75 ns |
| vkCmdSetViewport | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 5.4 ns |
| vkCmdBindPipeline | graphics, same pipeline again | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 19 ns |
| vkCmdSetCullMode | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.3 ns |
| vkCmdDispatch | 1 group, alone (the +dispatch baseline) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 120 ns | 14 ns | 16 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 12 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 32 ns |
| vkCmdSetStencilReference | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..105 ns | 960 ns | 105 ns | 24 ns |
| vkCmdBindPipeline | compute, switch trivial<->medium | trivial|medium | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 5.7 ns |
| vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) | trivial dynamic | 110 ns (N=4096) | 108 ns..111 ns | 960 ns | 110 ns | 148 ns |
| vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..105 ns | 960 ns | 105 ns | 88 ns |
| vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) | trivial | 102 ns (N=4096) | 94 ns..147 ns | 960 ns | 102 ns | 204 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 14 ns | 42 ns |
| vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 126 ns |
| vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 22 ns |
| vkCmdBindIndexBuffer | uint32, alternate offsets | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 5.2 ns |
| vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 21 ns |
| vkCmdPushConstants | 64 B, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 14 ns | 41 ns |
| vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) | trivial dynamic | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 16 ns |
| vkCmdBindDescriptorSets | 1 set(s), alternate two groups, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 28 ns |
| vkCmdSetBlendConstants | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 980 ns | 105 ns | 22 ns |
| vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 31 ns |
| vkCmdSetDepthBias | alternate values | trivial dynamic | 5.0 ns (N=4096) | 5.0 ns..5.5 ns | -40 ns | 5.1 ns | 11 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 14 ns | 54 ns |
| vkCmdSetStencilReference | alternate values | trivial dynamic | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 5.3 ns |
| vkCmdPushConstants | 16 B, +draw(3, 1px) | trivial | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 28 ns |
| vkCmdSetScissor | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 32 ns |
| vkCmdBindDescriptorSets | compute, 1 set, alternate | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 6.5 ns |
| vkCmdSetViewport | alternate values, +draw(3, 1px) | trivial dynamic | 113 ns (N=4096) | 111 ns..115 ns | 980 ns | 115 ns | 49 ns |
| vkCmdBindPipeline | compute, same pipeline again | trivial | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 3.1 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) | trivial|medium | 212 ns (N=4096) | 173 ns..241 ns | 960 ns | 218 ns | 148 ns |
| vkCmdBindPipeline | graphics, switch shaders trivial<->medium | trivial|medium | -0.0 ns (N=4096) | -0.0 ns..0.0 ns | -40 ns | - | 39 ns |
| vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 18 ns |
| vkCmdSetCullMode | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..105 ns | 960 ns | 105 ns | 29 ns |
| vkCmdSetFrontFace | alternate values, +draw(3, 1px) | trivial dynamic | 105 ns (N=4096) | 105 ns..106 ns | 960 ns | 105 ns | 54 ns |
| vkCmdBindDescriptorSets | 2 set(s), alternate two groups | trivial | -0.0 ns (N=4096) | -0.0 ns..-0.0 ns | -40 ns | - | 12 ns |

## Rendering begin and end

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/store, render pass object |  | 200 ns (N=4096) | 171 ns..205 ns | 160 ns | 212 ns | 99 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/dontcare |  | 116.5 us (N=1024) | 106.7 us..135.0 us | 100.8 us | 120.2 us | 2445 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/dontcare |  | 86.4 us (N=1024) | 80.3 us..92.9 us | 73.1 us | 87.2 us | 1748 ns |
| vkCmdBeginRendering+End | only depth d32 1024, load/store |  | 67 ns (N=4096) | 54 ns..69 ns | 40 ns | 71 ns | 97 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/dontcare, render pass object |  | 111.8 us (N=1024) | 106.2 us..122.2 us | 104.2 us | 111.8 us | 2356 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/store, render pass object |  | 69 ns (N=4096) | 63 ns..72 ns | 40 ns | 74 ns | 85 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/store |  | 70 ns (N=4096) | 59 ns..72 ns | 40 ns | 75 ns | 53 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/dontcare |  | 110 ns (N=4096) | 96 ns..112 ns | 120 ns | 116 ns | 73 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/dontcare |  | 27.3 us (N=4096) | 26.6 us..27.8 us | 23.3 us | 27.4 us | 712 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/store, render pass object |  | 72 ns (N=4096) | 69 ns..73 ns | 40 ns | 77 ns | 50 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/dontcare |  | 204 ns (N=4096) | 172 ns..221 ns | 160 ns | 214 ns | 113 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, clear/store, render pass object |  | 115.8 us (N=1024) | 107.8 us..125.4 us | 100.7 us | 117.1 us | 1866 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, load/store |  | 198 ns (N=4096) | 175 ns..204 ns | 160 ns | 208 ns | 113 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/store |  | 72 ns (N=4096) | 59 ns..74 ns | 40 ns | 74 ns | 81 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/dontcare, render pass object |  | 205 ns (N=4096) | 176 ns..208 ns | 160 ns | 218 ns | 97 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/store |  | 166 ns (N=4096) | 133 ns..173 ns | 120 ns | 177 ns | 93 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, clear/store |  | 110.5 us (N=1024) | 104.8 us..118.9 us | 97.7 us | 109.4 us | 1701 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, load/store, render pass object |  | 216 ns (N=4096) | 174 ns..221 ns | 160 ns | 233 ns | 97 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, load/dontcare, render pass object |  | 59 ns (N=4096) | 58 ns..72 ns | 40 ns | 60 ns | 49 ns |
| vkCmdBeginRenderPass+End | 4 color rgba8 1024, dontcare/dontcare, render pass object |  | 207 ns (N=4096) | 172 ns..213 ns | 160 ns | 220 ns | 97 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/store |  | 163 ns (N=4096) | 136 ns..169 ns | 120 ns | 174 ns | 94 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/store |  | 114 ns (N=4096) | 96 ns..120 ns | 80 ns | 122 ns | 74 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, load/dontcare |  | 113 ns (N=4096) | 96 ns..118 ns | 80 ns | 120 ns | 73 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store |  | 117 ns (N=4096) | 103 ns..119 ns | 80 ns | 125 ns | 78 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, load/dontcare |  | 71 ns (N=4096) | 60 ns..73 ns | 40 ns | 76 ns | 54 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, clear/store |  | 82.1 us (N=1024) | 77.3 us..89.3 us | 73.1 us | 82.6 us | 1554 ns |
| vkCmdBeginRendering+End | only depth d32 1024, clear/store |  | 10.4 us (N=4096) | 10.4 us..10.5 us | 11.6 us | 10.5 us | 797 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, clear/store |  | 28.9 us (N=4096) | 26.5 us..31.1 us | 27.5 us | 28.8 us | 845 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/store |  | 205 ns (N=4096) | 172 ns..221 ns | 180 ns | 214 ns | 195 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, load/dontcare |  | 162 ns (N=4096) | 134 ns..169 ns | 120 ns | 171 ns | 95 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/dontcare, render pass object |  | 27.4 us (N=4096) | 25.5 us..30.5 us | 24.5 us | 27.8 us | 813 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/dontcare |  | 56.1 us (N=4096) | 50.2 us..59.8 us | 54.5 us | 55.6 us | 972 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | trivial | 69.1 us (N=4096) | 67.6 us..72.1 us | 69.6 us | 69.4 us | 1884 ns |
| vkCmdBeginRendering+End | 4 color rgba8 1024, dontcare/dontcare |  | 193 ns (N=4096) | 172 ns..203 ns | 160 ns | 202 ns | 188 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, dontcare/store |  | 113 ns (N=4096) | 96 ns..121 ns | 80 ns | 119 ns | 74 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, dontcare/dontcare, render pass object |  | 69 ns (N=4096) | 62 ns..73 ns | 40 ns | 73 ns | 49 ns |
| vkCmdBeginRendering+End | 3 color rgba8 1024, dontcare/dontcare |  | 163 ns (N=4096) | 135 ns..168 ns | 120 ns | 165 ns | 95 ns |
| vkCmdBeginRendering+End | 2 color rgba8 1024, clear/store |  | 54.1 us (N=4096) | 50.6 us..59.6 us | 50.2 us | 54.0 us | 1041 ns |
| vkCmdBeginRendering+End | 1 color rgba8 1024, dontcare/dontcare |  | 69 ns (N=4096) | 59 ns..73 ns | 40 ns | 73 ns | 54 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store |  | 37.3 us (N=4096) | 36.4 us..39.1 us | 37.1 us | 36.9 us | 1304 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | trivial | 29.7 us (N=4096) | 29.6 us..30.0 us | 31.1 us | 29.7 us | 165 ns |
| vkCmdBeginRenderPass+End | 1 color rgba8 1024, clear/store, render pass object |  | 26.3 us (N=4096) | 25.0 us..27.3 us | 24.5 us | 26.4 us | 786 ns |
| vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | trivial | 29.7 us (N=4096) | 29.6 us..30.0 us | 31.6 us | 29.7 us | 140 ns |

## Other draws and dispatches

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 393 ns (N=4096) | 393 ns..398 ns | 1200 ns | 393 ns | 24 ns |
| vkCmdDrawIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 475.1 us (N=256) | 473.9 us..477.5 us | 474.2 us | 475.3 us | 53 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 1.90 ms (N=64) | 1.90 ms..1.92 ms | 1.90 ms | 1.90 ms | 147 ns |
| vkCmdDrawIndexed | 3 vertices, 1px | trivial, blend off, depth off | 14 ns (N=4096) | 14 ns..14 ns | 960 ns | 13 ns | 17 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, 1px | trivial, blend off, depth off | 422 ns (N=4096) | 422 ns..424 ns | 1200 ns | 422 ns | 19 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 110 ns (N=4096) | 110 ns..110 ns | 1000 ns | 109 ns | 19 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, 1px | trivial, blend off, depth off | 102 ns (N=4096) | 102 ns..104 ns | 1000 ns | 102 ns | 23 ns |
| vkCmdDrawIndexedIndirect | drawCount 16, 3 vertices each, half the target | trivial, blend off, depth off | 478.1 us (N=256) | 475.2 us..481.1 us | 474.1 us | 478.8 us | 48 ns |
| vkCmdDispatchIndirect | 64 groups of 64 | trivial | 150 ns (N=4096) | 150 ns..150 ns | 320 ns | 149 ns | 15 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 66 ns (N=4096) | 66 ns..67 ns | 7720 ns | 67 ns | 28 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, half the target | trivial, blend off, depth off | 1.91 ms (N=64) | 1.90 ms..1.92 ms | 1.91 ms | 1.91 ms | 166 ns |
| vkCmdDrawIndexed | 98304 vertices, half the target | trivial, blend off, depth off | 136.0 us (N=1024) | 129.4 us..144.3 us | 133.0 us | 134.7 us | 32 ns |
| vkCmdDrawIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 29.9 us (N=4096) | 29.7 us..30.4 us | 31.2 us | 30.0 us | 35 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, half the target | trivial, blend off, depth off | 30.0 us (N=4096) | 29.7 us..30.3 us | 31.4 us | 30.0 us | 19 ns |
| vkCmdDrawIndexedIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 1671 ns (N=4096) | 1671 ns..1677 ns | 2440 ns | 1671 ns | 20 ns |
| vkCmdDrawIndexedIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 120.7 us (N=1024) | 119.6 us..122.2 us | 120.5 us | 121.0 us | 27 ns |
| vkCmdDrawIndirect | drawCount 64, 3 vertices each, 1px | trivial, blend off, depth off | 1557 ns (N=4096) | 1556 ns..1563 ns | 2320 ns | 1557 ns | 24 ns |
| vkCmdDrawIndexedIndirect | drawCount 1, 3 vertices each, 1px | trivial, blend off, depth off | 29 ns (N=4096) | 29 ns..29 ns | 1000 ns | 29 ns | 17 ns |
| vkCmdDrawIndirect | drawCount 4, 3 vertices each, half the target | trivial, blend off, depth off | 120.5 us (N=1024) | 119.5 us..122.0 us | 124.5 us | 120.5 us | 36 ns |

## Compound: a draw with the pipeline it runs (GPU ns per draw, at the largest N)

| pipeline | 3 vertices, 1px (vertex-bound) | 3 vertices, half the 1024x1024 target | 3072 vertices, 1px (vertex-bound) | 3072 vertices, half the 1024x1024 target | 98304 vertices, 1px (vertex-bound) | 98304 vertices, half the 1024x1024 target | 1048575 vertices, 1px (vertex-bound) | 1048575 vertices, half the 1024x1024 target |
|---|---|---|---|---|---|---|---|---|
| trivial, blend off, depth off | 14 ns | 29.6 us | 1379 ns | 42.6 us | 44.1 us | 139.6 us | 470.5 us | 470.5 us |
| trivial, blend off, depth on | 14 ns | 29.7 us | 1379 ns | 51.8 us | 44.1 us | 164.0 us | 470.5 us | 501.9 us |
| trivial, blend on, depth off | 14 ns | 59.0 us | 1379 ns | 66.7 us | 44.1 us | 122.4 us | 470.5 us | 472.1 us |
| trivial, blend on, depth on | 14 ns | 59.1 us | 1379 ns | 69.8 us | 44.1 us | 173.6 us | 470.6 us | 479.5 us |
| medium, blend off, depth off | 14 ns | 118.4 us | 1379 ns | 165.5 us | 44.1 us | 357.9 us | 470.6 us | 731.4 us |
| medium, blend off, depth on | 14 ns | 118.3 us | 1379 ns | 179.3 us | 44.1 us | 427.8 us | 470.4 us | 726.4 us |
| medium, blend on, depth off | 14 ns | 118.3 us | 1379 ns | 158.2 us | 44.1 us | 323.0 us | 470.4 us | 725.7 us |
| medium, blend on, depth on | 14 ns | 118.1 us | 1379 ns | 167.6 us | 44.1 us | 384.8 us | 470.5 us | 707.9 us |
| heavy, blend off, depth off | 14 ns | 2.60 ms | 1429 ns | 2.92 ms | 44.1 us | 4.45 ms | 470.5 us | 10.26 ms |
| heavy, blend off, depth on | 14 ns | 2.60 ms | 1436 ns | 2.75 ms | 44.1 us | 4.45 ms | 470.6 us | 10.26 ms |
| heavy, blend on, depth off | 14 ns | 2.60 ms | 1429 ns | 2.92 ms | 44.1 us | 4.45 ms | 470.5 us | 10.26 ms |
| heavy, blend on, depth on | 14 ns | 2.60 ms | 1436 ns | 2.76 ms | 44.1 us | 4.46 ms | 470.6 us | 10.26 ms |
| **median** | 14 ns | 118.3 us | 1379 ns | 166.5 us | 44.1 us | 371.3 us | 470.5 us | 726.0 us |

Median over every draw case: 120.4 us.

## Compound: a dispatch with its pipeline (GPU ns per dispatch)

| pipeline | 1 groups of 64 | 64 groups of 64 | 1024 groups of 64 | 16384 groups of 64 |
|---|---|---|---|---|
| trivial | 14 ns | 150 ns | 4287 ns | 67.4 us |
| medium | 15 ns | 547 ns | 8739 ns | 140.0 us |
| heavy | 303 ns | 19.4 us | 310.5 us | 4.97 ms |
| **median** | 15 ns | 547 ns | 8739 ns | 140.0 us |

Median over every dispatch case: 6513 ns.

## Pairs, merges and reorders

| command | variant | pipeline | GPU/cmd (N max) | p5..p95 | GPU at N=1 | slope | CPU record |
|---|---|---|---|---|---|---|---|
| pair copy+copy | copy 64B; copy 64B (one call, two regions) |  | 125 ns (N=4096) | 124 ns..125 ns | 200 ns | 125 ns | 20 ns |
| pair barrier+copy | copy 256KiB; barrier transfer->transfer |  | 8334 ns (N=4096) | 8058 ns..8810 ns | 8680 ns | 8343 ns | 183 ns |
| pair clear+draw | pass(load) + draw | trivial | 29.8 us (N=4096) | 29.8 us..30.2 us | 31.5 us | 29.8 us | 212 ns |
| pair barrier+copy | copy 4KiB; barrier transfer->transfer |  | 548 ns (N=4096) | 528 ns..627 ns | 460 ns | 556 ns | 145 ns |
| pair barrier+barrier | copy 256KiB; one barrier with both (merged) |  | 8870 ns (N=4096) | 8435 ns..9857 ns | 9240 ns | 8824 ns | 201 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (two calls, disjoint) |  | 241.9 us (N=1024) | 221.1 us..253.6 us | 222.7 us | 249.3 us | 265 ns |
| reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier |  | 1128 ns (N=4096) | 1088 ns..1243 ns | 1060 ns | 1138 ns | 196 ns |
| pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute | medium | 557 ns (N=4096) | 548 ns..586 ns | 560 ns | 556 ns | 91 ns |
| pair clear+draw | pass(load op clear), no draw | trivial | 28.1 us (N=4096) | 27.3 us..29.5 us | 25.8 us | 27.6 us | 890 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (one call, two regions) |  | 14.8 us (N=4096) | 14.1 us..16.4 us | 13.4 us | 14.7 us | 119 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (two calls, disjoint) |  | 235 ns (N=4096) | 235 ns..237 ns | 360 ns | 236 ns | 27 ns |
| reorder copies | copy A 4MiB; copy B 4MiB; barrier |  | 253.4 us (N=1024) | 236.1 us..267.1 us | 228.7 us | 253.2 us | 277 ns |
| reorder copies | copy A 256KiB; copy B 256KiB; barrier |  | 16.8 us (N=4096) | 15.7 us..18.4 us | 15.6 us | 17.1 us | 268 ns |
| pair copy+copy | copy 256KiB; copy 256KiB (two calls, disjoint) |  | 14.7 us (N=4096) | 14.2 us..15.4 us | 13.8 us | 14.7 us | 155 ns |
| pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute | medium | 633 ns (N=4096) | 621 ns..655 ns | 640 ns | 623 ns | 128 ns |
| pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) |  | 1157 ns (N=4096) | 1128 ns..1292 ns | 1040 ns | 1166 ns | 167 ns |
| pair barrier+barrier | copy 64B; one barrier with both (merged) |  | 1016 ns (N=4096) | 995 ns..1055 ns | 840 ns | 1024 ns | 125 ns |
| reorder copies | copy A 4KiB; copy B 4KiB; barrier |  | 719 ns (N=4096) | 708 ns..754 ns | 640 ns | 720 ns | 100 ns |
| reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier |  | 257.5 us (N=1024) | 235.3 us..302.8 us | 226.1 us | 258.4 us | 395 ns |
| pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) |  | 8872 ns (N=4096) | 8548 ns..9279 ns | 8460 ns | 8919 ns | 376 ns |
| pair clear+draw | pass(dontcare) + draw | trivial | 30.1 us (N=4096) | 29.9 us..30.4 us | 31.2 us | 30.0 us | 164 ns |
| pair barrier+barrier | copy 4KiB; one barrier with both (merged) |  | 1134 ns (N=4096) | 1131 ns..1194 ns | 1000 ns | 1139 ns | 124 ns |
| pair clear+draw | pass(load op clear) + draw | trivial | 61.2 us (N=1024) | 60.4 us..62.7 us | 61.2 us | 61.1 us | 1108 ns |
| reorder copies | copy A 64B; copy B 64B; barrier |  | 454 ns (N=4096) | 448 ns..494 ns | 400 ns | 456 ns | 137 ns |
| pair clear+draw | clear-image + barriers + pass(load) + draw | trivial | 60.0 us (N=4096) | 58.0 us..63.3 us | 55.8 us | 59.3 us | 890 ns |
| pair copy+copy | copy 4MiB; copy 4MiB (one call, two regions) |  | 257.0 us (N=256) | 229.7 us..288.7 us | 231.2 us | 252.8 us | 132 ns |
| pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute | medium | 1274 ns (N=4096) | 1267 ns..1295 ns | 1280 ns | 1274 ns | 92 ns |
| pair clear+draw | pass(load) + vkCmdClearAttachments + draw | trivial | 59.3 us (N=4096) | 57.5 us..63.5 us | 60.2 us | 59.6 us | 793 ns |
| pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) |  | 124.0 us (N=1024) | 115.5 us..131.8 us | 113.8 us | 123.2 us | 268 ns |
| pair copy+copy | copy 64B; copy 64B (two calls, disjoint) |  | 124 ns (N=4096) | 124 ns..126 ns | 200 ns | 124 ns | 27 ns |
| pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute | medium | 11.3 us (N=4096) | 11.3 us..11.4 us | 11.3 us | 11.3 us | 91 ns |
| pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) |  | 846 ns (N=4096) | 837 ns..947 ns | 680 ns | 849 ns | 149 ns |
| pair barrier+copy | copy 64B; barrier transfer->transfer |  | 406 ns (N=4096) | 383 ns..428 ns | 360 ns | 414 ns | 87 ns |
| reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier |  | 16.4 us (N=4096) | 15.6 us..17.8 us | 15.6 us | 16.5 us | 470 ns |
| pair barrier+copy | copy 4MiB; barrier transfer->transfer |  | 115.4 us (N=1024) | 107.9 us..119.2 us | 107.7 us | 115.7 us | 184 ns |
| pair barrier+barrier | copy 4MiB; one barrier with both (merged) |  | 112.9 us (N=1024) | 106.1 us..125.1 us | 115.5 us | 113.2 us | 205 ns |
| pair barrier+barrier | idle: one barrier with both (merged) |  | 709 ns (N=4096) | 706 ns..737 ns | 520 ns | 714 ns | 101 ns |
| reorder copies | copy A 64B; barrier; copy B 64B; barrier |  | 775 ns (N=4096) | 761 ns..828 ns | 720 ns | 776 ns | 181 ns |
| pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) |  | 1320 ns (N=4096) | 1289 ns..1340 ns | 1160 ns | 1331 ns | 167 ns |
| pair copy+copy | copy 4KiB; copy 4KiB (one call, two regions) |  | 235 ns (N=4096) | 235 ns..236 ns | 360 ns | 235 ns | 20 ns |

## CPU time (no GPU timestamps)

| call | variant | n | median | p5..p95 |
|---|---|---|---|---|
| vkQueueSubmit | 1 command buffers empty | 1 | 6931 ns | 5360 ns..10.5 us |
| vkQueueSubmit | 2 command buffers empty | 2 | 8088 ns | 6591 ns..11.5 us |
| vkQueueSubmit | 4 command buffers empty | 4 | 10.8 us | 5918 ns..15.5 us |
| vkQueueSubmit | 8 command buffers empty | 8 | 10.3 us | 6027 ns..18.9 us |
| vkQueueSubmit | 16 command buffers empty | 16 | 10.2 us | 6678 ns..14.2 us |
| vkQueueSubmit | 32 command buffers empty | 32 | 11.6 us | 7194 ns..15.6 us |
| vkQueueSubmit | 64 command buffers empty | 64 | 13.6 us | 10.0 us..19.6 us |
| vkQueueSubmit | 1 command buffers fill64 | 1 | 7138 ns | 5664 ns..11.6 us |
| vkQueueSubmit | 2 command buffers fill64 | 2 | 6378 ns | 5049 ns..9125 ns |
| vkQueueSubmit | 4 command buffers fill64 | 4 | 7166 ns | 5199 ns..10.4 us |
| vkQueueSubmit | 8 command buffers fill64 | 8 | 6712 ns | 5305 ns..10.8 us |
| vkQueueSubmit | 16 command buffers fill64 | 16 | 7203 ns | 5624 ns..13.7 us |
| vkQueueSubmit | 32 command buffers fill64 | 32 | 9084 ns | 6178 ns..11.7 us |
| vkQueueSubmit | 64 command buffers fill64 | 64 | 11.6 us | 7290 ns..15.3 us |
| vkQueueSubmit2 | 1 command buffers empty | 1 | 6997 ns | 5040 ns..10.5 us |
| vkQueueSubmit2 | 2 command buffers empty | 2 | 8362 ns | 5327 ns..12.0 us |
| vkQueueSubmit2 | 4 command buffers empty | 4 | 7906 ns | 5282 ns..11.9 us |
| vkQueueSubmit2 | 8 command buffers empty | 8 | 9441 ns | 7164 ns..12.2 us |
| vkQueueSubmit2 | 16 command buffers empty | 16 | 10.5 us | 7172 ns..15.5 us |
| vkQueueSubmit2 | 32 command buffers empty | 32 | 11.2 us | 8002 ns..16.7 us |
| vkQueueSubmit2 | 64 command buffers empty | 64 | 12.9 us | 10.3 us..15.7 us |
| vkQueueSubmit2 | 1 command buffers fill64 | 1 | 7716 ns | 5339 ns..10.5 us |
| vkQueueSubmit2 | 2 command buffers fill64 | 2 | 7184 ns | 5081 ns..10.1 us |
| vkQueueSubmit2 | 4 command buffers fill64 | 4 | 6634 ns | 5147 ns..10.4 us |
| vkQueueSubmit2 | 8 command buffers fill64 | 8 | 7638 ns | 5346 ns..10.7 us |
| vkQueueSubmit2 | 16 command buffers fill64 | 16 | 8491 ns | 5590 ns..12.1 us |
| vkQueueSubmit2 | 32 command buffers fill64 | 32 | 8341 ns | 6278 ns..13.6 us |
| vkQueueSubmit2 | 64 command buffers fill64 | 64 | 12.1 us | 8427 ns..19.1 us |
| vkQueueSubmit2 | 1 command buffer empty, timeline signal | 1 | 7462 ns | 5286 ns..9826 ns |
| vkWaitForFences | signaled fence | 1 | 241 ns | 236 ns..268 ns |
| vkGetFenceStatus | signaled fence | 1 | 184 ns | 184 ns..195 ns |
| vkResetFences | unsignaled fence | 1 | 237 ns | 230 ns..252 ns |
| vkGetSemaphoreCounterValue | timeline | 1 | 3.5 ns | 3.5 ns..3.6 ns |
| vkWaitSemaphores | value reached | 1 | 1496 ns | 1461 ns..1898 ns |
| vkSignalSemaphore | host signal | 1 | 588 ns | 581 ns..762 ns |
| vkWaitForFences | submit+wait round trip | 1 | 49.1 us | 44.8 us..91.2 us |
| vkWaitSemaphores | submit+wait round trip | 1 | 49.0 us | 45.9 us..57.9 us |
| vkQueueWaitIdle | submit+wait round trip | 1 | 43.8 us | 37.9 us..49.2 us |
