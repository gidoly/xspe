| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdClearColorImage | color | 217.9 ± 12 | bytes: 0.0006474 ± 1.02e-05 | 5 | 4% |
| cpu_record | vkCmdClearColorImage | color | 947.5 ± 3.28 | bytes: -1.081e-07 ± 1.05e-07 | 5 | 1% |
| gpu | vkCmdBindDescriptorSets | alone | 0 ± 0 | sets: 0 ± 0 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 5.704 ± 0.0555 | sets: 1.913 ± 0.0241 | 4 | 1% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 5.014 ± 1.29 | vertices: 0.01549 ± 0.00202; pixels: 0.004383 ± 0.000721 | 8 | 46% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 10.14 ± 0.461 | vertices: 9.199e-07 ± 7.53e-07; pixels: 2.406e-06 ± 1.23e-06 | 8 | 12% |
| gpu | vkCmdDraw | medium, blend off, depth on | 5.012 ± 1.1 | vertices: 0.01535 ± 0.00175; pixels: 0.006864 ± 0.00093 | 8 | 35% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 10.27 ± 1.65 | vertices: 2.189e-07 ± 2.93e-06; pixels: 6.098e-06 ± 5.12e-06 | 8 | 57% |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 13.12 ± 0.361 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 30.25 ± 0.761 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 0.22 ± 0.0301 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 72.57 ± 1.42 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 59.2 | color attachments: 65.43 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 93.09 | color attachments: 46.65 | 2 | 0% |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 377.3 ± 115 | bytes: 0.0008122 ± 0.000485 | 6 | 98% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 883.2 ± 4.53 | bytes: 4.668e-06 ± 2.14e-07 | 6 | 2% |
| gpu | vkCmdDrawIndirect | 1px | 90.04 ± 33.3 | draws: 7.911 ± 3.26 | 4 | 55% |
| cpu_record | vkCmdDrawIndirect | 1px | 11.76 ± 0.195 | draws: -0.002379 ± 0.00587 | 4 | 3% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 4.975 ± 2.01 | vertices: 0.01595 ± 0.00315; pixels: 0.00138 ± 0.000401 | 8 | 66% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 9.898 ± 0.483 | vertices: 2.066e-06 ± 8.2e-07; pixels: 1.241e-06 ± 1.27e-06 | 8 | 13% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 0.14 ± 0.0344 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 62.1 ± 0.662 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth on | 5.058 ± 1.53 | vertices: 0.01462 ± 0.00257; pixels: 0.1211 ± 0.0198 | 8 | 55% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 9.973 ± 0.714 | vertices: 2.648e-06 ± 1.28e-06; pixels: 5.764e-06 ± 2.02e-06 | 8 | 16% |
| gpu | vkCmdBeginRendering+End | clear/dontcare | 182.7 ± 96 | color attachments: 1363 ± 55 | 4 | 4% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 137.3 ± 5.67 | color attachments: 715.7 ± 3.21 | 4 | 0% |
| gpu | vkCmdDispatch | heavy | 8.25 ± 0.302 | groups of 64: 5.052 ± 0.0654 | 4 | 2% |
| cpu_record | vkCmdDispatch | heavy | 17.9 ± 1.05 | groups of 64: 0.000226 ± 0.000146 | 4 | 12% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 122.4 ± 37 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 78.24 ± 6.66 | | 1 | |
| gpu | vkCmdCopyBuffer | src host-visible | 168 ± 71 | bytes: 4.471e-05 ± 0.000547 | 6 | 100% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 186.4 ± 1.19 | bytes: 9.482e-07 ± 5.56e-08 | 6 | 2% |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 548.1 ± 15.3 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 281.5 ± 3.88 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth off | 5.057 ± 1.52 | vertices: 0.01461 ± 0.00256; pixels: 0.1208 ± 0.0196 | 8 | 55% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 9.782 ± 0.627 | vertices: 2.823e-06 ± 1.17e-06; pixels: 6.442e-06 ± 1.83e-06 | 8 | 19% |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | 200.4 | color attachments: 1450 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 185.2 | color attachments: 745.2 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 0.23 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 39.91 ± 0.464 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 260.1 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 11.4 ± 0.086 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 1326 ± 2.35 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 68.56 ± 1.84 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 0.1949 ± 0.0224 | buffer barriers: 0.006775 ± 0.00326 | 5 | 21% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 30.9 ± 1.28 | buffer barriers: 7.293 ± 0.315 | 5 | 4% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 4.994 ± 2.06 | vertices: 0.01596 ± 0.00322; pixels: 0.001313 ± 0.000393 | 8 | 66% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 10.09 ± 0.609 | vertices: 1.967e-06 ± 1.02e-06; pixels: 8.807e-07 ± 1.59e-06 | 8 | 12% |
| gpu | pair copy+copy | one call, two regions | 210.9 ± 88.3 | bytes: 0.0004336 ± 0.000307 | 4 | 56% |
| cpu_record | pair copy+copy | one call, two regions | 255.4 ± 51.3 | bytes: 1.116e-05 ± 1.49e-05 | 4 | 29% |
| gpu | vkCmdBindDescriptorSets | +draw | 5.936 ± 2.12 | sets: -0.1558 ± 0.737 | 4 | 42% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 19.9 ± 0.516 | sets: 1.72 ± 0.201 | 4 | 2% |
| gpu | vkCmdBeginRendering+End | load/store | 36.29 ± 32.2 | color attachments: 36.36 ± 16 | 4 | 43% |
| cpu_record | vkCmdBeginRendering+End | load/store | 61.86 ± 5.52 | color attachments: 21 ± 2.4 | 4 | 5% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | 42.79 ± 31.4 | color attachments: 49.31 ± 16.1 | 4 | 26% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 60.31 ± 6.48 | color attachments: 21.25 ± 2.83 | 4 | 6% |
| gpu | vkCmdCopyBuffer | src device-local | 138.6 ± 54.7 | bytes: 0.0004656 ± 0.000348 | 6 | 84% |
| cpu_record | vkCmdCopyBuffer | src device-local | 184.9 ± 0.345 | bytes: 1.274e-07 ± 1.31e-08 | 6 | 1% |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 9.68 ± 1.98 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 37.81 ± 1.57 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 5.097 ± 0.754 | vertices: 0.01515 ± 0.00116; pixels: 0.00661 ± 0.000602 | 8 | 20% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 10.36 ± 1.61 | vertices: 2.102e-07 ± 2.72e-06; pixels: 4.701e-06 ± 4.74e-06 | 8 | 58% |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 773.6 ± 1.5 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 246.4 ± 2.24 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 3.04 ± 0 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 0.2 ± 0.0387 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 64.33 ± 7.24 | | 1 | |
| gpu | vkCmdDraw | trivial, blend on, depth off | 5.014 ± 1.25 | vertices: 0.01549 ± 0.00195; pixels: 0.004331 ± 0.000686 | 8 | 44% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 10.33 ± 0.569 | vertices: 9.854e-07 ± 9.33e-07; pixels: 2.245e-06 ± 1.52e-06 | 8 | 12% |
| gpu | vkCmdDraw | medium, blend on, depth off | 9.107 ± 1.42 | vertices: 0.01472 ± 0.00122; pixels: 0.006507 ± 0.000619 | 8 | 21% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 10.38 ± 1.17 | vertices: 1.636e-07 ± 2.04e-06; pixels: 6.742e-06 ± 3.54e-06 | 8 | 32% |
| gpu | vkCmdDraw | heavy, blend off, depth off | 5.057 ± 1.54 | vertices: 0.01461 ± 0.00259; pixels: 0.1213 ± 0.02 | 8 | 55% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 9.399 ± 0.689 | vertices: 3.248e-06 ± 1.31e-06; pixels: 6.366e-06 ± 2.01e-06 | 8 | 18% |
| gpu | vkCmdBeginRenderPass+End | load/store | 57.91 | color attachments: 65.4 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 95.39 | color attachments: 46.23 | 2 | 0% |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 5.9 ± 1.96 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 9.1 ± 0.477 | | 1 | |
| gpu | vkCmdPushConstants | alone | 0 ± 0 | bytes: 0 ± 0 | 4 | 0% |
| cpu_record | vkCmdPushConstants | alone | 4.011 ± 0.31 | bytes: 0.01657 ± 0.00529 | 4 | 10% |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 85.93 ± 1.45 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 28.78 ± 0.985 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, nearest | 1460 ± 1.72 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 1012 ± 2.21 | | 1 | |
| gpu | vkCmdBeginRendering+End | load/dontcare | 80.46 ± 37.6 | color attachments: 21.74 ± 16 | 4 | 22% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 61.63 ± 6.82 | color attachments: 20.72 ± 2.97 | 4 | 6% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 5.13 ± 0.795 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 18.19 ± 0.735 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/store | 266.8 | color attachments: 1416 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 179.3 | color attachments: 746.4 | 2 | 0% |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 560.5 ± 2.51 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 240.9 ± 1.47 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 0.25 ± 0.0215 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 72.97 ± 10.9 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 2.55 ± 0.628 | | 1 | |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 868.8 ± 0.997 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 243.1 ± 1.72 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 778.6 ± 0.593 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 249.3 ± 3.82 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth on | 5.542 ± 1.65 | vertices: 0.01485 ± 0.00259; pixels: 0.121 ± 0.0195 | 8 | 54% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 9.579 ± 0.634 | vertices: 3.394e-06 ± 1.22e-06; pixels: 6.22e-06 ± 1.86e-06 | 8 | 18% |
| gpu | pair copy+copy | two calls, disjoint | 280.2 ± 113 | bytes: 0.0004458 ± 0.000332 | 4 | 54% |
| cpu_record | pair copy+copy | two calls, disjoint | 274.9 ± 62 | bytes: 1.495e-05 ± 1.87e-05 | 4 | 31% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 548 ± 8.12 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 264.1 ± 3.13 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 260.1 ± 0.043 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 13.83 ± 5.74 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 2.69 ± 0.555 | | 1 | |
| gpu | vkCmdDrawIndirect | half the target | 2.379 ± 1.95 | draws: 603.2 ± 1.01 | 4 | 0% |
| cpu_record | vkCmdDrawIndirect | half the target | 13.58 ± 1.05 | draws: 0.01982 ± 0.033 | 4 | 11% |
| gpu | vkCmdDispatch | trivial | 7.83 ± 2.66 | groups of 64: 0.2514 ± 0.0585 | 4 | 49% |
| cpu_record | vkCmdDispatch | trivial | 17.26 ± 0.175 | groups of 64: 0.000261 ± 2.53e-05 | 4 | 2% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 4.47 ± 0.0774 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 1718 ± 1.16 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 521.1 ± 3.15 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 3.02 ± 0.176 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 4145 | dst pixels: 0.01367 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 995.4 | dst pixels: 5.608e-06 | 2 | 0% |
| gpu | vkCmdDraw | medium, blend off, depth off | 6.437 ± 1.31 | vertices: 0.01516 ± 0.00161; pixels: 0.006808 ± 0.000853 | 8 | 30% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 10.31 ± 1.22 | vertices: 6.426e-07 ± 2.09e-06; pixels: 4.512e-06 ± 3.53e-06 | 8 | 42% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 8.57 ± 0.219 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 0.1765 ± 0.0441 | image barriers: 0.02671 ± 0.0188 | 3 | 15% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 41.2 ± 0.267 | image barriers: 32.69 ± 0.142 | 3 | 0% |
| gpu | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 814 ± 1.39 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 69.32 ± 0.632 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 1552 ± 18.4 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 888 ± 3.71 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 330.5 ± 52.2 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 193.3 ± 1.52 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 260.1 ± 0.0516 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 11.91 ± 0.0946 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 857.4 | dst pixels: 0.002304 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 1005 | dst pixels: 7.82e-06 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 78.35 ± 25.5 | color attachments: 26.32 ± 11.1 | 4 | 17% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 61.34 ± 6.86 | color attachments: 20.88 ± 2.99 | 4 | 6% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 61 | color attachments: 64.75 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 94.36 | color attachments: 46.79 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 0.21 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 47.51 ± 4.74 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 0.14 ± 0.0387 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 55.52 ± 0.782 | | 1 | |
| gpu | vkCmdDispatch | medium | 9.564 ± 0.286 | groups of 64: 0.2502 ± 0.00513 | 4 | 3% |
| cpu_record | vkCmdDispatch | medium | 17.32 ± 0.0584 | groups of 64: 0.0001702 ± 7.96e-06 | 4 | 1% |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 375 ± 86.2 | bytes: 0.0007904 ± 0.00029 | 6 | 72% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 886.6 ± 1.65 | bytes: -6.014e-08 ± 5.98e-08 | 6 | 1% |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 9008 ± 3.4 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 458 ± 3.88 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 988.2 ± 1.29 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 462.7 ± 6.11 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 2.55 ± 0.0258 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/store | 168.5 ± 73.9 | color attachments: 1364 ± 42.5 | 4 | 3% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 137.5 ± 9.03 | color attachments: 714.8 ± 5.11 | 4 | 1% |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 2.56 ± 0.606 | | 1 | |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 14.61 ± 2.34 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 9.86 ± 0.288 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 604.8 ± 85.2 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 70.68 ± 3.62 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 908.8 ± 0.464 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 289.3 ± 3.35 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 74.71 ± 31.4 | draws: 9.01 ± 3.66 | 4 | 59% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 11.07 ± 0.0788 | draws: 0.002356 ± 0.0024 | 4 | 1% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 907.7 ± 0.696 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 253.7 ± 2.75 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 0.19 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 46.14 ± 1.2 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | 59.07 | color attachments: 65.29 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 90.34 | color attachments: 47.44 | 2 | 0% |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 1404 ± 4.14 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 76.91 ± 2.03 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 755.5 ± 0.439 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 454.9 ± 4.11 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 0.19 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 46.45 ± 1.69 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 89.17 ± 34.1 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 35.99 ± 0.284 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 6114 ± 53.7 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 1000 ± 3.9 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 86.04 ± 33.8 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 34.66 ± 0.37 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | 33.16 ± 7.94 | draws: 599 ± 3.95 | 4 | 1% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 14.32 ± 1.9 | draws: 0.001739 ± 0.0569 | 4 | 24% |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 60.15 ± 0.645 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 9515 ± 5.36 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 518.8 ± 1.61 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 0.19 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 63.55 ± 0.735 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 39.17 ± 14.6 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 15.79 ± 0.168 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 58.26 ± 0.533 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 4.47 ± 0.0344 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 0.22 ± 0.0301 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 63.91 ± 0.705 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 9.49 ± 1.96 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 66.89 ± 4.38 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 1199 ± 3.16 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 376.6 ± 2.46 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 22.87 ± 4.75 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 25.61 ± 0.206 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 778.6 ± 0.868 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 286.1 ± 2.21 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 0.15 ± 0.0387 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 55.35 ± 7.18 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 0.2 ± 0.0516 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 39.28 ± 0.34 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 5.13 ± 2.01 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 20.39 ± 0.537 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 0.17 ± 0.0344 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 45.96 ± 1.33 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 21.57 ± 4.01 | bytes: -0.07597 ± 0.0408 | 3 | 14% |
| cpu_record | vkCmdPushConstants | +draw | 29.45 ± 0.651 | bytes: -0.006103 ± 0.00778 | 3 | 2% |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 517.8 ± 2.29 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 381.8 ± 2.84 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 7.82 ± 1.07 | | 1 | |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 564.8 ± 5.7 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 239.9 ± 2.72 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 125.7 ± 23.5 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 100.7 ± 2.15 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 0.15 ± 0.0258 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 47 ± 4.73 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 29.45 ± 0.383 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 2.73 ± 0.0215 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 867.4 ± 93.2 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 250.4 ± 1.03 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 7.51 ± 1.96 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 17.38 ± 0.503 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 6.08 ± 0.0516 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 267 | pixels: 0.001214 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 402.2 | pixels: 0.0003137 | 2 | 0% |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 3367 ± 14.3 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 1124 ± 2.31 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 970.4 ± 0.529 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 312.5 ± 4.37 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 5.13 ± 1.95 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 11.82 ± 0.408 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 6730 ± 12.6 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 12.99 ± 0.752 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 2986 ± 69.8 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 1428 ± 4.16 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 5.14 ± 1.97 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 10.6 ± 0.469 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 1035 ± 7.76 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 399.7 ± 1.73 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 0.09 ± 0.0301 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 38.75 ± 0.52 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 612.3 ± 44 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 69.89 ± 9.17 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 6.55 ± 0.267 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 160.2 ± 30.9 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 103.1 ± 1.37 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 0.15 ± 0.0301 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 40.63 ± 4.58 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 163.2 ± 3.5 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 126.9 ± 2.51 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 0.18 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 41.07 ± 0.314 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 274.1 ± 17.7 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 220.6 ± 0.903 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 4123 ± 22.2 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1410 ± 2.47 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 5.15 ± 1.98 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 29.58 ± 11.4 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 3370 ± 13.7 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 1120 ± 7.77 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 5.25 ± 1.97 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 36.5 ± 1.87 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 0.17 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 46.95 ± 2.93 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 16.56 ± 0.125 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 0.19 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 39.42 ± 5.61 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 1680 | dst pixels: 0.007135 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 1007 | dst pixels: -6.943e-06 | 2 | 0% |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 4765 ± 6.28 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 287.8 ± 1.85 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 3.04 ± 0.0258 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 4.84 ± 0.0387 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 734 ± 6.84 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 69.61 ± 0.843 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 0.17 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 47.06 ± 1.24 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 1403 ± 3.14 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 128.3 ± 1.7 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 5.15 ± 1.96 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 9.91 ± 2.67 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 0.21 ± 0.043 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 82.83 ± 1.45 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 154.2 ± 33.2 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 26.94 ± 0.907 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 908.3 ± 0.512 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 243.6 ± 1.98 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 0.22 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 39.1 ± 0.692 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 0.14 ± 0.0301 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 41.08 ± 5.97 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 1544 ± 1.96 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 522.3 ± 3.37 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 6.39 ± 1.95 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 21.27 ± 0.684 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 1324 ± 2.79 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 117.1 ± 3.46 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 5 ± 0.116 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 0.19 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 47.03 ± 0.868 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 19.75 ± 7.58 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 23.97 ± 8.68 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 0.25 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 39.81 ± 0.576 | | 1 | |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 4770 ± 9.45 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 247.8 ± 10.7 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 4777 ± 11.7 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 259.5 ± 3.96 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 2.37 ± 0.0129 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 0.22 ± 0.0516 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 46.23 ± 0.512 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 1796 ± 0.572 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 368 ± 2.07 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 868 ± 0.752 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 286 ± 5.2 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 2018 ± 107 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 1172 ± 6.39 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 82.52 ± 33.4 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 28.33 ± 0.873 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 7.5 ± 0.314 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 163.8 ± 31.7 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 41.58 ± 1.09 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 4 ± 0.0774 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 0.27 ± 0.0387 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 83.52 ± 1.41 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 260.2 ± 0.0946 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 12.75 ± 0.133 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 564.7 ± 25.7 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 238.6 ± 2.72 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 345.1 ± 38.6 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 204.2 ± 2.24 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 59.61 ± 0.714 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 10.01 ± 0.0903 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 0.2 ± 0.043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 54.41 ± 1.01 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 82.39 ± 8.05 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 29.82 ± 0.533 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 0.15 ± 0.0344 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 46.18 ± 1.14 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 565.2 ± 2.55 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 240.1 ± 0.911 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 82.46 ± 30.6 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 29.09 ± 0.374 | | 1 | |
| cpu | vkQueueSubmit | empty | 3029 ± 20.3 | command buffers: 176.6 ± 1.78 | 7 | 2% |
| cpu | vkQueueSubmit | fill64 | 3202 ± 37.4 | command buffers: 176.3 ± 3.21 | 7 | 2% |
| cpu | vkQueueSubmit2 | empty | 2980 ± 13.4 | command buffers: 174.1 ± 1.17 | 7 | 1% |
| cpu | vkQueueSubmit2 | fill64 | 3199 ± 29.1 | command buffers: 176.5 ± 2.49 | 7 | 2% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 3321 ± 98 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 320.1 ± 5.56 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 305.5 ± 3.91 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 243.4 ± 2.64 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 285.7 ± 5.41 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 335.5 ± 2.78 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 381.4 ± 2.98 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 2.096e+04 ± 83.7 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 2.193e+04 ± 627 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 2.128e+04 ± 603 | | 1 | |
