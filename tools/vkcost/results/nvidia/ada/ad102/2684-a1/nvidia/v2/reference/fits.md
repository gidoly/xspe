| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdClearColorImage | color | -64.29 ± 87.4 | bytes: 0.0006388 ± 0.000223 | 5 | 54% |
| cpu_record | vkCmdClearColorImage | color | 122.9 ± 0.884 | bytes: 7.377e-08 ± 2.9e-08 | 5 | 2% |
| gpu | vkCmdBindDescriptorSets | alone | -1.776e-15 ± 2.42e-15 | sets: 2.5 ± 1.44e-15 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 19.58 ± 0.566 | sets: 5.224 ± 0.24 | 4 | 2% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 2.386 ± 0.373 | vertices: 0.0344 ± 0.00244; pixels: 0.002448 ± 0.000259 | 8 | 28% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 15.72 ± 0.0518 | vertices: 7.185e-07 ± 7.77e-08; pixels: 1.885e-07 ± 1.28e-07 | 8 | 1% |
| gpu | vkCmdDraw | medium, blend off, depth on | 2.138 ± 0.393 | vertices: 0.03449 ± 0.00295; pixels: 0.005277 ± 0.000622 | 8 | 25% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 15.86 ± 0.124 | vertices: 2.69e-07 ± 1.83e-07; pixels: 2.603e-07 ± 3.07e-07 | 8 | 2% |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 179.6 ± 34.1 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 261.7 ± 17.7 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 155.1 ± 4.42 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 18.47 | color attachments: 1.687 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 338.6 | color attachments: 57.97 | 2 | 0% |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 12.37 ± 5.86 | bytes: 0.01737 ± 0.00372 | 6 | 60% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 90.9 ± 0.932 | bytes: 1.233e-06 ± 5.97e-08 | 6 | 3% |
| gpu | vkCmdDrawIndirect | 1px | 8.358 ± 1.27 | draws: 1.217 ± 0.171 | 4 | 14% |
| cpu_record | vkCmdDrawIndirect | 1px | 23.67 ± 0.049 | draws: -0.006922 ± 0.00147 | 4 | 0% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 2.144 ± 0.368 | vertices: 0.03331 ± 0.00259; pixels: 0.002401 ± 0.000278 | 8 | 34% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 15.85 ± 0.102 | vertices: 7.636e-07 ± 1.52e-07; pixels: -1.809e-07 ± 2.51e-07 | 8 | 2% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 153.5 ± 3 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth on | 2.144 ± 0.613 | vertices: 0.03317 ± 0.00504; pixels: 0.09627 ± 0.0148 | 8 | 45% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 15.63 ± 0.19 | vertices: 7.028e-07 ± 2.91e-07; pixels: 1.959e-06 ± 4.82e-07 | 8 | 3% |
| gpu | vkCmdBeginRendering+End | clear/dontcare | -360.3 ± 374 | color attachments: 999.2 ± 251 | 4 | 28% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 415.7 ± 19.8 | color attachments: 98.86 ± 8.29 | 4 | 3% |
| gpu | vkCmdDispatch | heavy | 200.3 ± 46.7 | groups of 64: 4.242 ± 0.679 | 4 | 24% |
| cpu_record | vkCmdDispatch | heavy | 225.7 ± 0.767 | groups of 64: 0.002257 ± 0.000105 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 20.78 ± 57 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 438.4 ± 15.6 | | 1 | |
| gpu | vkCmdCopyBuffer | src host-visible | 10.15 ± 5.39 | bytes: 0.002703 ± 0.00118 | 6 | 93% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 37.16 ± 8.11 | bytes: 2.789e-06 ± 1.36e-06 | 6 | 65% |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 154.3 ± 2.41 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth off | 2.143 ± 0.608 | vertices: 0.03354 ± 0.00505; pixels: 0.09549 ± 0.0145 | 8 | 45% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 15.74 ± 0.192 | vertices: 9.022e-07 ± 2.95e-07; pixels: 1.594e-06 ± 4.86e-07 | 8 | 4% |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | -713.1 | color attachments: 1302 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 365.1 | color attachments: 78.95 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 139.9 ± 1.22 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 577.7 ± 10.1 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 27.47 ± 0.645 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 581.6 ± 51.5 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 233 ± 8.28 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 0 ± 0 | buffer barriers: 0 ± 0 | 5 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 111.2 ± 14.1 | buffer barriers: 19.46 ± 3.17 | 5 | 16% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 2.15 ± 0.121 | vertices: 0.03196 ± 0.000821; pixels: 0.00248 ± 9.52e-05 | 8 | 7% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 15.65 ± 0.127 | vertices: 5.135e-07 ± 1.9e-07; pixels: 1.758e-07 ± 3.16e-07 | 8 | 3% |
| gpu | pair copy+copy | one call, two regions | 18.5 ± 9.33 | bytes: 0.002635 ± 0.000987 | 4 | 69% |
| cpu_record | pair copy+copy | one call, two regions | 61.02 ± 18.6 | bytes: 1.944e-05 ± 1.23e-05 | 4 | 66% |
| gpu | vkCmdBindDescriptorSets | +draw | 2.242 ± 0.191 | sets: 2.038 ± 0.0934 | 4 | 3% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 34.85 ± 0.23 | sets: 4.882 ± 0.0921 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | load/store | 27.46 ± 29.3 | color attachments: -1.097 ± 9.76 | 4 | 83% |
| cpu_record | vkCmdBeginRendering+End | load/store | 379.7 ± 20.2 | color attachments: 73.87 ± 8.32 | 4 | 3% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | -54.75 ± 41.4 | color attachments: 438 ± 25.6 | 4 | 6% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 366.6 ± 20.6 | color attachments: 81.62 ± 8.59 | 4 | 4% |
| gpu | vkCmdCopyBuffer | src device-local | 10.06 ± 3.86 | bytes: 0.002646 ± 0.000714 | 6 | 80% |
| cpu_record | vkCmdCopyBuffer | src device-local | 37.58 ± 8.41 | bytes: 1.265e-06 ± 7.96e-07 | 6 | 63% |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 3.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 24.08 ± 0.447 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 2.142 ± 0.368 | vertices: 0.03571 ± 0.00289; pixels: 0.005651 ± 0.000632 | 8 | 20% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 15.58 ± 0.07 | vertices: 5.352e-07 ± 1.05e-07; pixels: 1.075e-06 ± 1.75e-07 | 8 | 1% |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 1975 ± 74.3 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 407.4 ± 6.9 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 0.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 6.57 ± 0.043 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 170.2 ± 12.3 | | 1 | |
| gpu | vkCmdDraw | trivial, blend on, depth off | 2.154 ± 0.0902 | vertices: 0.03103 ± 0.000597; pixels: 0.002533 ± 7.26e-05 | 8 | 5% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 15.7 ± 0.0904 | vertices: 4.799e-07 ± 1.35e-07; pixels: 2.617e-07 ± 2.25e-07 | 8 | 2% |
| gpu | vkCmdDraw | medium, blend on, depth off | 2.152 ± 0.303 | vertices: 0.03151 ± 0.0021; pixels: 0.005555 ± 0.000506 | 8 | 21% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 15.93 ± 0.116 | vertices: 5.746e-07 ± 1.73e-07; pixels: -1.708e-07 ± 2.87e-07 | 8 | 2% |
| gpu | vkCmdDraw | heavy, blend off, depth off | 2.142 ± 0.597 | vertices: 0.03368 ± 0.00498; pixels: 0.09639 ± 0.0144 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 15.72 ± 0.178 | vertices: 3.971e-07 ± 2.7e-07; pixels: 1.885e-06 ± 4.51e-07 | 8 | 3% |
| gpu | vkCmdBeginRenderPass+End | load/store | 18.42 | color attachments: 1.71 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 324.7 | color attachments: 60.58 | 2 | 0% |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 2.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 15.65 ± 0.224 | | 1 | |
| gpu | vkCmdPushConstants | alone | 0.9051 ± 0.16 | bytes: 0.05134 ± 0.00699 | 4 | 15% |
| cpu_record | vkCmdPushConstants | alone | 13.19 ± 1.2 | bytes: 0.04891 ± 0.0201 | 4 | 10% |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0.322 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 22.68 ± 0.365 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, nearest | 2896 ± 142 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 284.1 ± 2.38 | | 1 | |
| gpu | vkCmdBeginRendering+End | load/dontcare | -32.46 ± 37.2 | color attachments: 427.2 ± 22.8 | 4 | 7% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 370.6 ± 15.8 | color attachments: 82.02 ± 6.57 | 4 | 3% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 6.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 21.57 ± 0.396 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/store | -1221 | color attachments: 1432 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 354.2 | color attachments: 81.28 | 2 | 0% |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 1216 ± 23.4 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 611.4 ± 17.4 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 163.2 ± 0.641 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 0.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 12.71 ± 0.675 | | 1 | |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 819.9 ± 26.3 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 225.1 ± 3.77 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 2058 ± 1.21e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 476.2 ± 20.2 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth on | 2.398 ± 0.64 | vertices: 0.03212 ± 0.00459; pixels: 0.09609 ± 0.0138 | 8 | 42% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 15.63 ± 0.227 | vertices: 4.636e-07 ± 3.47e-07; pixels: 2.253e-06 ± 5.8e-07 | 8 | 5% |
| gpu | pair copy+copy | two calls, disjoint | 18.54 ± 9.83 | bytes: 0.002525 ± 0.00101 | 4 | 70% |
| cpu_record | pair copy+copy | two calls, disjoint | 71.71 ± 20.4 | bytes: 1.883e-05 ± 1.2e-05 | 4 | 62% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 141.3 ± 14.3 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 583.2 ± 10.6 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 23.01 ± 0.499 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 0.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 4.81 ± 0.0817 | | 1 | |
| gpu | vkCmdDrawIndirect | half the target | -162.8 ± 43.9 | draws: 1385 ± 24.5 | 4 | 3% |
| cpu_record | vkCmdDrawIndirect | half the target | 24.79 ± 0.293 | draws: 0.02882 ± 0.00925 | 4 | 2% |
| gpu | vkCmdDispatch | trivial | 179.6 ± 36.4 | groups of 64: 0.449 ± 0.101 | 4 | 30% |
| cpu_record | vkCmdDispatch | trivial | 225.3 ± 2.35 | groups of 64: 0.003145 ± 0.000334 | 4 | 2% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | 0.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 8.15 ± 0.0946 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 957 ± 404 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 438.3 ± 18.7 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 0.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 7.04 ± 0.155 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 4960 | dst pixels: 0.00704 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 291.4 | dst pixels: -4.539e-06 | 2 | 0% |
| gpu | vkCmdDraw | medium, blend off, depth off | 2.149 ± 0.295 | vertices: 0.03216 ± 0.00208; pixels: 0.005184 ± 0.000463 | 8 | 19% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 15.73 ± 0.135 | vertices: 5.429e-07 ± 2.02e-07; pixels: 5.368e-07 ± 3.36e-07 | 8 | 2% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 5.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 7.3 ± 0.666 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 0 ± 0 | image barriers: 0 ± 0 | 3 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 120.8 ± 22.7 | image barriers: 34.37 ± 10.5 | 3 | 9% |
| gpu | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 796.8 ± 22.1 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 730.4 ± 29 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 209.2 ± 1.4 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 630.2 ± 16.9 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 77.5 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 201.6 ± 10.6 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 599.2 ± 289 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 22.97 ± 0.748 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 2778 | dst pixels: 0.001638 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 279.8 | dst pixels: 1.615e-06 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 18.41 ± 0.17 | color attachments: 1.689 ± 0.0664 | 4 | 1% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 380.2 ± 11.8 | color attachments: 73.81 ± 4.86 | 4 | 2% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 101 | color attachments: 365.6 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 349.1 | color attachments: 55.23 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 152.2 ± 6.26 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 152.5 ± 4.14 | | 1 | |
| gpu | vkCmdDispatch | medium | 177.6 ± 27.8 | groups of 64: 0.5572 ± 0.0922 | 4 | 21% |
| cpu_record | vkCmdDispatch | medium | 207.4 ± 3.09 | groups of 64: -0.0001578 ± 0.000372 | 4 | 3% |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 12.89 ± 3.27 | bytes: 0.01598 ± 0.00183 | 6 | 30% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 90.31 ± 0.55 | bytes: 9.516e-07 ± 3.18e-08 | 6 | 2% |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 1.883e+04 ± 1.39e+04 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 545.3 ± 39.6 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 3361 ± 1.92e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 539.1 ± 8.49 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | 0.25 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 5.15 ± 0.0516 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/store | -319.5 ± 412 | color attachments: 509.7 ± 335 | 4 | 62% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 404.1 ± 11.4 | color attachments: 100.5 ± 4.79 | 4 | 2% |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 8.98 ± 0.086 | | 1 | |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 3 ± 0.107 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 15.03 ± 0.159 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 826.1 ± 717 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 740.1 ± 22.1 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 793.5 ± 266 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 404.4 ± 10.1 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 8.154 ± 1.18 | draws: 2.099 ± 0.211 | 4 | 12% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 23.84 ± 0.0719 | draws: -0.004195 ± 0.00216 | 4 | 0% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 773.1 ± 221 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 301 ± 8.94 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 148.7 ± 4.56 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | -137.7 | color attachments: 525.6 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 321.7 | color attachments: 64.71 | 2 | 0% |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 3876 ± 1.35e+03 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 292.9 ± 20.9 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 945.3 ± 336 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 276.4 ± 6.72 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 154.5 ± 10.8 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 179.5 ± 47.2 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 381.5 ± 34.5 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 9613 ± 4.38e+03 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 285.5 ± 8.07 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 6.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 24.68 ± 0.318 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | -29.82 ± 76.3 | draws: 1286 ± 40.2 | 4 | 5% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 24.42 ± 0.581 | draws: 0.01569 ± 0.0179 | 4 | 4% |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 75.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 174.2 ± 4.96 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 1.835e+04 ± 5.17e+03 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 774 ± 60.8 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 1106 ± 332 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 204.9 ± 4.88 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 656.1 ± 1.32e+03 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 253.6 ± 40.7 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 75.5 ± 0.322 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 176.1 ± 3.41 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 1 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 5.73 ± 0.0301 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 152.7 ± 3.17 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 2.25 ± 0.322 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 115.8 ± 2.53 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 576 ± 194 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 71.78 ± 1.23 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 176.5 ± 72.3 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 374.1 ± 13.4 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 1989 ± 57.4 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 570.5 ± 9.99 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 140.2 ± 2.49 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 142.5 ± 5.62 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 4.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 24.17 ± 0.426 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 132.1 ± 0.589 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 2.714 ± 0.308 | bytes: 0.04435 ± 0.00569 | 3 | 6% |
| cpu_record | vkCmdPushConstants | +draw | 26.83 ± 2.15 | bytes: 0.05968 ± 0.0281 | 3 | 6% |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 569.9 ± 49 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 163.2 ± 28.4 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | 2.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 19.02 ± 0.292 | | 1 | |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 2200 ± 896 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 614.7 ± 61.2 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 22.74 ± 0.0817 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 596.4 ± 30.9 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 153.2 ± 4.2 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 96.37 ± 2.51 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 6.92 ± 0.0215 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 874 ± 557 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 304.1 ± 13.3 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 159.2 ± 9.41 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 236.4 ± 24.6 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 10.64 ± 0.138 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 11.68 | pixels: 0.0002005 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 40.2 | pixels: 6.798e-07 | 2 | 0% |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 1718 ± 988 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 645.8 ± 109 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 761.8 ± 410 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 265.7 ± 11.8 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 4 ± 0.537 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 21.45 ± 0.439 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 4926 ± 3.03e+03 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 15.93 ± 0.301 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 5993 ± 2.39e+03 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 1613 ± 97.8 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 2.75 ± 0.322 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 24.41 ± 0.305 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 155.7 ± 67.1 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 533.3 ± 12 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 121.6 ± 2.7 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 865 ± 11.9 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 751.8 ± 112 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 111.7 ± 4.85 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 21.35 ± 0.421 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 1185 ± 898 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 187 ± 8.99 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 5.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 21.12 ± 0.404 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 140.7 ± 3.86 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 77.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 198.6 ± 5.31 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1408 ± 57 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 728.8 ± 9.73 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 4.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 27.42 ± 0.537 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 1388 ± 110 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 732.5 ± 21.9 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 19.73 ± 0.546 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 150 ± 6.38 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 1 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 13.48 ± 0.254 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 136.4 ± 4.9 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 3142 | dst pixels: 0.003938 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 284.3 | dst pixels: -1.005e-06 | 2 | 0% |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 9753 ± 595 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 584 ± 13.8 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 1.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 6.59 ± 0.0344 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 4 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 9.91 ± 0.202 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 1566 ± 812 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 726.4 ± 41.1 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 150.8 ± 2.23 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 1258 ± 1.17e+03 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 296 ± 10.4 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 2.25 ± 0.215 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 15.43 ± 1.08 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 295.1 ± 5.37 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 3 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 20.36 ± 0.499 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 770.3 ± 554 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 232.5 ± 17.5 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 136.1 ± 0.486 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 139.4 ± 2.08 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 3000 ± 2.25e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 769.7 ± 41.6 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 4.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 24.68 ± 0.189 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 582.8 ± 240 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 242.8 ± 5.12 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 1.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 8.13 ± 0.189 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 148.9 ± 8.58 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 4.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 34.56 ± 0.623 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 138.8 ± 3.91 | | 1 | |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 9847 ± 6.52e+03 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 410.4 ± 5.16 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 9823 ± 7.62e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 480.6 ± 10.9 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | 1.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 9.39 ± 0.163 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 156.5 ± 29.7 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 792 ± 515 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 445.6 ± 14.3 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 853 ± 293 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 404.1 ± 8.17 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 319.2 ± 161 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 690.2 ± 71.6 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 22.62 ± 0.189 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 13.79 ± 0.0731 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 4 ± 0.482 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 33.91 ± 0.563 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 110 ± 2.29 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 162.3 ± 2.39 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 601.9 ± 252 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 28.36 ± 0.916 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 1198 ± 943 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 623.3 ± 330 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 84 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 197.3 ± 4.16 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 82 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 173.6 ± 3.82 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 20.39 ± 0.043 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 1109 ± 604 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 198.5 ± 3.51 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 20.64 ± 0.43 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 1071 ± 53.1 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 191.7 ± 6.4 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 1470 ± 875 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 650.2 ± 98.6 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.43 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 20.06 ± 0.447 | | 1 | |
| cpu | vkQueueSubmit | empty | 7894 ± 491 | command buffers: 136.5 ± 26.5 | 7 | 15% |
| cpu | vkQueueSubmit | fill64 | 8925 ± 594 | command buffers: 26.34 ± 23.7 | 7 | 17% |
| cpu | vkQueueSubmit2 | empty | 7286 ± 577 | command buffers: 172.2 ± 34.5 | 7 | 24% |
| cpu | vkQueueSubmit2 | fill64 | 9256 ± 525 | command buffers: 84.75 ± 25.2 | 7 | 18% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 7547 ± 1.89e+03 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 220.2 ± 4 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 210.6 ± 8.13 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 156.4 ± 2.79 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 23.4 ± 0.451 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 3352 ± 43.8 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 1424 ± 61.9 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 3.676e+04 ± 3.16e+03 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 3.999e+04 ± 7.43e+03 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 4.774e+04 ± 7.69e+03 | | 1 | |
