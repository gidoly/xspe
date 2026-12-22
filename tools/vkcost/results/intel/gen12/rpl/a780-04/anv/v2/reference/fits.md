| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdClearColorImage | color | 348 ± 559 | bytes: 0.0001078 ± 6.51e-05 | 5 | 94% |
| cpu_record | vkCmdClearColorImage | color | 451.8 ± 35.7 | bytes: 1.117e-06 ± 1.23e-06 | 5 | 18% |
| gpu | vkCmdBindDescriptorSets | alone | 0 ± 0 | sets: 0 ± 0 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 5.176 ± 0.00283 | sets: 5.894 ± 0.00142 | 4 | 0% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 26.35 ± 1.1 | vertices: 0.7644 ± 0.0142; pixels: 0.08142 ± 0.0022 | 8 | 6% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 38.08 ± 3.92 | vertices: 5.869e-05 ± 1.16e-05; pixels: 5.219e-06 ± 1.07e-05 | 8 | 25% |
| gpu | vkCmdDraw | medium, blend off, depth on | 26.22 ± 4.35 | vertices: 0.8057 ± 0.0613; pixels: 0.2269 ± 0.0222 | 8 | 29% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 38.93 ± 3.7 | vertices: 5.056e-05 ± 1.11e-05; pixels: 3.132e-05 ± 1.2e-05 | 8 | 24% |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 320.1 ± 17.3 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 92.77 ± 0.959 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 0.3 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 65.44 ± 0.46 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 165 | color attachments: 6.82 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 103.8 | color attachments: 101.3 | 2 | 0% |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 689 ± 79.9 | bytes: 0.02821 ± 0.00291 | 6 | 31% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 619.9 ± 2.07 | bytes: 1.33e-05 ± 1.66e-07 | 6 | 1% |
| gpu | vkCmdDrawIndirect | 1px | 127.1 ± 140 | draws: 25.05 ± 16 | 4 | 83% |
| cpu_record | vkCmdDrawIndirect | 1px | 84.56 ± 10.2 | draws: -0.08118 ± 0.301 | 4 | 22% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 26.41 ± 1.9 | vertices: 0.7527 ± 0.0245; pixels: 0.09683 ± 0.0045 | 8 | 11% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 37.91 ± 3.81 | vertices: 5.866e-05 ± 1.13e-05; pixels: 5.984e-06 ± 1.05e-05 | 8 | 24% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 0.3 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 75.26 ± 1.81 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth on | 26.29 ± 12.2 | vertices: 0.7818 ± 0.189; pixels: 3.244 ± 0.812 | 8 | 77% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 37.29 ± 5.55 | vertices: 7.276e-05 ± 2.15e-05; pixels: 0.0001293 ± 2.81e-05 | 8 | 39% |
| gpu | vkCmdBeginRendering+End | clear/dontcare | -326.4 ± 171 | color attachments: 1177 ± 112 | 4 | 12% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 86.23 ± 8.22 | color attachments: 530.7 ± 4.69 | 4 | 1% |
| gpu | vkCmdDispatch | heavy | 131 ± 2.11 | groups of 64: 168.5 ± 0.653 | 4 | 1% |
| cpu_record | vkCmdDispatch | heavy | 54.61 ± 6.71 | groups of 64: 0.001834 ± 0.00113 | 4 | 26% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 156.5 ± 5.05 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 84.03 ± 4.54 | | 1 | |
| gpu | vkCmdCopyBuffer | src host-visible | 765.7 ± 167 | bytes: 0.09135 ± 0.0156 | 6 | 42% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 531.1 ± 2.85 | bytes: 4.209e-05 ± 5.5e-07 | 6 | 2% |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 72.17 ± 0.12 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 79.9 ± 1.6 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth off | 26.3 ± 12.2 | vertices: 0.7818 ± 0.189; pixels: 3.244 ± 0.812 | 8 | 77% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 37.44 ± 5.6 | vertices: 7.316e-05 ± 2.17e-05; pixels: 0.0001283 ± 2.81e-05 | 8 | 39% |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | -261.9 | color attachments: 1198 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 126 | color attachments: 569.6 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 0.3 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 13.04 ± 0.176 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 623.2 ± 2.03 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 31.33 ± 0.469 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 570.2 ± 0.417 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 41.17 ± 0.628 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 0.294 ± 0.00305 | buffer barriers: -0.0003349 ± 0.000367 | 5 | 2% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 13.06 ± 0.122 | buffer barriers: 0.7164 ± 0.0199 | 5 | 1% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 26.45 ± 2.06 | vertices: 0.7369 ± 0.0261; pixels: 0.07824 ± 0.00406 | 8 | 13% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 38.41 ± 3.93 | vertices: 5.926e-05 ± 1.16e-05; pixels: 4.372e-06 ± 1.07e-05 | 8 | 24% |
| gpu | pair copy+copy | one call, two regions | 1551 ± 451 | bytes: 0.09613 ± 0.0245 | 4 | 39% |
| cpu_record | pair copy+copy | one call, two regions | 1062 ± 19.9 | bytes: 3.356e-05 ± 5.65e-06 | 4 | 4% |
| gpu | vkCmdBindDescriptorSets | +draw | 73.08 ± 0.0389 | sets: 0.036 ± 0.0142 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 79.9 ± 0.648 | sets: 7.346 ± 0.252 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | load/store | 164.8 ± 0.551 | color attachments: 6.552 ± 0.207 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | load/store | 71.75 ± 2.19 | color attachments: 68.94 ± 1.08 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | 165.1 ± 0.343 | color attachments: 6.476 ± 0.129 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 70.44 ± 1.16 | color attachments: 69.65 ± 0.571 | 4 | 0% |
| gpu | vkCmdCopyBuffer | src device-local | 767.4 ± 167 | bytes: 0.09134 ± 0.0156 | 6 | 42% |
| cpu_record | vkCmdCopyBuffer | src device-local | 531.9 ± 2.27 | bytes: 4.208e-05 ± 4.37e-07 | 6 | 1% |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 28.65 ± 0.396 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 74.49 ± 0.417 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 26.22 ± 4.35 | vertices: 0.8059 ± 0.0613; pixels: 0.2254 ± 0.0221 | 8 | 29% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 38.74 ± 3.71 | vertices: 5.081e-05 ± 1.12e-05; pixels: 3.176e-05 ± 1.2e-05 | 8 | 25% |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 4.365e+04 ± 3.57 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 590.1 ± 4.54 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 3.75 ± 0 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 75.42 ± 1.85 | | 1 | |
| gpu | vkCmdDraw | trivial, blend on, depth off | 26.39 ± 0.775 | vertices: 0.7569 ± 0.00993; pixels: 0.08067 ± 0.00154 | 8 | 4% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 38 ± 3.99 | vertices: 5.9e-05 ± 1.18e-05; pixels: 5.224e-06 ± 1.09e-05 | 8 | 25% |
| gpu | vkCmdDraw | medium, blend on, depth off | 26.21 ± 5.03 | vertices: 0.8096 ± 0.0708; pixels: 0.2046 ± 0.0234 | 8 | 32% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 38.6 ± 3.69 | vertices: 5.035e-05 ± 1.12e-05; pixels: 3.22e-05 ± 1.2e-05 | 8 | 25% |
| gpu | vkCmdDraw | heavy, blend off, depth off | 26.31 ± 12.2 | vertices: 0.7817 ± 0.189; pixels: 3.244 ± 0.812 | 8 | 77% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 37.47 ± 5.58 | vertices: 7.36e-05 ± 2.17e-05; pixels: 0.0001287 ± 2.8e-05 | 8 | 39% |
| gpu | vkCmdBeginRenderPass+End | load/store | 164.9 | color attachments: 6.61 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 103.7 | color attachments: 101.2 | 2 | 0% |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 28.66 ± 0.0043 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 32.44 ± 0.516 | | 1 | |
| gpu | vkCmdPushConstants | alone | 0 ± 0 | bytes: 0 ± 0 | 4 | 0% |
| cpu_record | vkCmdPushConstants | alone | 9.161 ± 0.989 | bytes: -0.00304 ± 0.0139 | 4 | 16% |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 40.33 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 95.29 ± 0.886 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, nearest | 3.28e+04 ± 3.85 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 507.1 ± 10 | | 1 | |
| gpu | vkCmdBeginRendering+End | load/dontcare | 164.9 ± 0.667 | color attachments: 6.545 ± 0.251 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 71.18 ± 2.32 | color attachments: 70.03 ± 1.14 | 4 | 1% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 28.66 ± 0.404 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 40.35 ± 0.567 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/store | -210.6 | color attachments: 1181 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 126.4 | color attachments: 569.2 | 2 | 0% |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 4.207e+04 ± 2.97 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 479.1 ± 0.331 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 46.03 ± 1.48 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 2.86 ± 0.0688 | | 1 | |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 2511 ± 74.5 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 588 ± 4.38 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 4.365e+04 ± 1.38 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 593.7 ± 3.37 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth on | 26.3 ± 12.2 | vertices: 0.7818 ± 0.189; pixels: 3.244 ± 0.812 | 8 | 77% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 36.56 ± 5.45 | vertices: 7.355e-05 ± 2.15e-05; pixels: 0.0001303 ± 2.8e-05 | 8 | 39% |
| gpu | pair copy+copy | two calls, disjoint | 1547 ± 451 | bytes: 0.09616 ± 0.0245 | 4 | 39% |
| cpu_record | pair copy+copy | two calls, disjoint | 1064 ± 23.2 | bytes: 2.66e-05 ± 6.36e-06 | 4 | 4% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 72.3 ± 1.19 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 69.72 ± 0.396 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 397.8 ± 1.5 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 29.35 ± 0.129 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 3.04 ± 0.0688 | | 1 | |
| gpu | vkCmdDrawIndirect | half the target | -4.098 ± 12.3 | draws: 4.112e+04 ± 6.36 | 4 | 0% |
| cpu_record | vkCmdDrawIndirect | half the target | 93.01 ± 10.1 | draws: 8.433 ± 1.06 | 4 | 12% |
| gpu | vkCmdDispatch | trivial | 291.6 ± 0.373 | groups of 64: 10.92 ± 0.009 | 4 | 0% |
| cpu_record | vkCmdDispatch | trivial | 49.3 ± 1.23 | groups of 64: 0.00162 ± 0.00021 | 4 | 5% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 7.37 ± 3.53 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 4968 ± 1.54 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 1149 ± 3.96 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 3.39 ± 0.0688 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 9.742e+04 | dst pixels: 0.2211 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 533.2 | dst pixels: 0.0001187 | 2 | 0% |
| gpu | vkCmdDraw | medium, blend off, depth off | 26.2 ± 5.04 | vertices: 0.8096 ± 0.071; pixels: 0.205 ± 0.0235 | 8 | 32% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 38.52 ± 3.57 | vertices: 5.075e-05 ± 1.09e-05; pixels: 3.231e-05 ± 1.17e-05 | 8 | 25% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 8.76 ± 0.15 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 0.285 ± 0.00328 | image barriers: 0.003554 ± 0.00126 | 3 | 1% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 16.35 ± 2.8 | image barriers: 48.79 ± 1.71 | 3 | 2% |
| gpu | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 662.1 ± 18.6 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 76.73 ± 0.692 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 879.2 ± 43.2 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 642 ± 6.31 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 46.59 ± 0.0086 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 185.6 ± 1.41 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 622.8 ± 2.21 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 31.07 ± 0.314 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 7530 | dst pixels: 0.09604 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 490.2 | dst pixels: 6.208e-05 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 164.6 ± 0.579 | color attachments: 6.634 ± 0.218 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 74.17 ± 1.24 | color attachments: 68.51 ± 0.607 | 4 | 1% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 165.4 | color attachments: 6.44 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 103.4 | color attachments: 101.7 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 22.52 ± 4.01 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 66.33 ± 0.357 | | 1 | |
| gpu | vkCmdDispatch | medium | 287.6 ± 0.581 | groups of 64: 10.94 ± 0.0142 | 4 | 0% |
| cpu_record | vkCmdDispatch | medium | 49.18 ± 1.18 | groups of 64: 0.001628 ± 0.000203 | 4 | 5% |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 680.8 ± 92.2 | bytes: 0.02844 ± 0.00345 | 6 | 37% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 619.6 ± 1.86 | bytes: 1.347e-05 ± 1.51e-07 | 6 | 1% |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 6.586e+05 ± 105 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 1369 ± 26 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 8.637e+04 ± 4.79 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 1216 ± 7.63 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 2.86 ± 0.112 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/store | -310.5 ± 229 | color attachments: 1188 ± 149 | 4 | 15% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 87.52 ± 8.24 | color attachments: 530.4 ± 4.7 | 4 | 1% |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 2.85 ± 0.0344 | | 1 | |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 28.66 ± 0 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 31.88 ± 0.224 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 845.6 ± 1.07 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 76.77 ± 1.93 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 1747 ± 8.47 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 600.5 ± 5.41 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 121.5 ± 145 | draws: 25.42 ± 16.4 | 4 | 86% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 82.8 ± 11.7 | draws: -0.06072 ± 0.348 | 4 | 26% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 1751 ± 105 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 596.5 ± 3.2 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 0.31 ± 0.0172 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 24.61 ± 3.51 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | 165.3 | color attachments: 6.513 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 103.9 | color attachments: 101.4 | 2 | 0% |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 1208 ± 3.65 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 84.05 ± 0.847 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 3901 ± 3.27 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 1136 ± 10.1 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 24.64 ± 3.35 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 509.7 ± 22 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 108.5 ± 1.38 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 1.675e+05 ± 8.4 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 560.5 ± 8.88 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 46.6 ± 0.0129 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 95.66 ± 0.782 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | -3.742 ± 12.3 | draws: 4.112e+04 ± 6.34 | 4 | 0% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 93.06 ± 9.98 | draws: 8.587 ± 1.06 | 4 | 12% |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 74.36 ± 1.65 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 6.596e+05 ± 104 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 1394 ± 19.2 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 0.36 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 22.82 ± 3.83 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 1365 ± 2.68 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 89.82 ± 1.24 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 78.13 ± 1.07 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 0.01 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 5.23 ± 0.0215 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 0.31 ± 0.0043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 38.84 ± 0.0774 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 28.65 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 119 ± 1.61 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 4.23e+04 ± 4.48 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 195.8 ± 2.21 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 302.6 ± 7.8 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 55.88 ± 0.778 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 4.365e+04 ± 3.45 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 601 ± 4 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 0.29 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 66.15 ± 0.421 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 14.82 ± 0.112 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 73.24 ± 1.9 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 109.8 ± 1 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 0.25 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 21.69 ± 4.13 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 73.22 ± 0.0219 | bytes: 6.76e-05 ± 0.000263 | 3 | 0% |
| cpu_record | vkCmdPushConstants | +draw | 65 ± 2.63 | bytes: 0.01423 ± 0.0321 | 3 | 3% |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 8040 ± 0.959 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 235.4 ± 1.25 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 7.7 ± 0.525 | | 1 | |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 4.207e+04 ± 2.78 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 479 ± 0.537 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 171.5 ± 0.404 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 165.7 ± 0.301 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 0.29 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 22.57 ± 4.04 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 78.15 ± 0.886 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 3.22 ± 0.0086 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 2496 ± 9.9 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 591.1 ± 5.77 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 302.6 ± 0.55 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 47.64 ± 0.482 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 0.01 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 9.33 ± 0.15 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 875.1 | pixels: -0.0001252 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 273.2 | pixels: 0.0001382 | 2 | 0% |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 5.9e+04 ± 11.3 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 1024 ± 3.17 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 2451 ± 68.8 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 1137 ± 9.68 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 36.84 ± 0.516 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 88.72 ± 0.989 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 9.967e+04 ± 13.7 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 57.21 ± 0.658 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 5.9e+04 ± 6.32 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 1215 ± 3.36 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 37.01 ± 1.64 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 94.84 ± 0.684 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 1.649e+04 ± 4.58 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 250.1 ± 0.572 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 0.25 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 9.83 ± 0.0774 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 1361 ± 2.41 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 82.53 ± 0.439 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 10.36 ± 0.15 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 39.62 ± 1.14 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 120.8 ± 0.52 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 0.32 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 15.54 ± 0 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 35.24 ± 2.16 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 121.5 ± 0.761 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 0.3 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 12.51 ± 0 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 39.62 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 212.5 ± 0.606 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 7.584e+04 ± 16.7 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1266 ± 3.37 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 28.65 ± 0.0043 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 53.16 ± 0.658 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 5.872e+04 ± 9.46 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 984.8 ± 2.43 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 28.65 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 74.22 ± 0.451 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 0.29 ± 0.0043 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 23.04 ± 3.93 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 20.75 ± 0.765 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 0.31 ± 0.0129 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 14.47 ± 0 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 4.328e+04 | dst pixels: 0.118 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 554.4 | dst pixels: 1.062e-05 | 2 | 0% |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 3.298e+05 ± 3.28 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 756.1 ± 4.66 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 6.61 ± 0.305 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 0.01 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 7.86 ± 0.0172 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 1.184e+04 ± 3.64 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 82.72 ± 0.176 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 0.31 ± 0.0172 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 22.94 ± 3.95 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 1380 ± 6.17 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 124.5 ± 2.19 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 28.66 ± 0.0043 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 32.2 ± 0.645 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 0.31 ± 0.0086 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 26.7 ± 0.0817 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 35.24 ± 0.0086 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 87.98 ± 0.585 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 1748 ± 74.4 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 595.5 ± 3.03 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 14.82 ± 0.0774 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 0.29 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 12.68 ± 0 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 8.732e+04 ± 4.62 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 1235 ± 4.82 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 73.34 ± 3.8 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 110.3 ± 0.516 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 542.1 ± 17.4 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 74.74 ± 1.57 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 5.36 ± 0.0172 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 0.31 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 23.58 ± 3.5 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 73.25 ± 0.954 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 85.44 ± 0.305 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 0.29 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 13.4 ± 0.0774 | | 1 | |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 3.298e+05 ± 2.88 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 736.5 ± 1.64 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 3.298e+05 ± 1.09 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 737.4 ± 8.73 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | 0.01 ± 0.0043 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 2.85 ± 0.0731 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 0.3 ± 0.0086 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 18.75 ± 0.271 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 3474 ± 5.86 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 1145 ± 10.1 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 2511 ± 37.6 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 601.6 ± 5.43 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 1.913e+04 ± 10.6 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 816.7 ± 4.57 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 146.5 ± 3.62 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 110.7 ± 0.86 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 10.36 ± 0 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 146.7 ± 7.09 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 117 ± 0.735 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 8.12 ± 0.172 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 0.29 ± 0.0086 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 74.34 ± 1.32 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 429.1 ± 1.06 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 26.2 ± 0.138 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 4.207e+04 ± 2.89 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 482.2 ± 0.378 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 88.96 ± 0.193 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 363 ± 1.49 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 0 ± 0.0043 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 99.97 ± 2.67 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 8.58 ± 0 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 0.36 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 13.4 ± 0 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 40.35 ± 1.16 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 90.96 ± 0.985 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 0.32 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 25.36 ± 3.16 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 4.207e+04 ± 3.53 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 482.2 ± 0.576 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 40.34 ± 0.0086 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 90.42 ± 0.963 | | 1 | |
| cpu | vkQueueSubmit | empty | 7133 ± 10.8 | command buffers: 48.76 ± 0.476 | 7 | 1% |
| cpu | vkQueueSubmit | fill64 | 7164 ± 14.3 | command buffers: 49.25 ± 0.632 | 7 | 0% |
| cpu | vkQueueSubmit2 | empty | 7085 ± 8.45 | command buffers: 45.56 ± 0.369 | 7 | 0% |
| cpu | vkQueueSubmit2 | fill64 | 7114 ± 17.7 | command buffers: 45.19 ± 0.774 | 7 | 1% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 7168 ± 119 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 396.6 ± 5.66 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 241.7 ± 2.03 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 190.2 ± 1.5 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 229.8 ± 2.66 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 409.1 ± 6.4 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 324.5 ± 3.1 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 4.363e+04 ± 517 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 4.532e+04 ± 609 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 5.089e+04 ± 1.17e+03 | | 1 | |
