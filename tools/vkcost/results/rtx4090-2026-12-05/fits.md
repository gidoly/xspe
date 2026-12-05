| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdDraw | medium, blend off, depth off | 2.159 ± 0.242 | vertices: 0.03019 ± 0.00161; pixels: 0.005108 ± 0.000373 | 8 | 16% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 15.96 ± 0.128 | vertices: 2.533e-07 ± 1.89e-07; pixels: 4.617e-07 ± 3.17e-07 | 8 | 2% |
| gpu | vkCmdBindDescriptorSets | alone | -5.329e-15 ± 4.22e-15 | sets: 2.5 ± 2.51e-15 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 20.81 ± 0.243 | sets: 5.031 ± 0.102 | 4 | 1% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 2.15 ± 0.25 | vertices: 0.03189 ± 0.00169; pixels: 0.002461 ± 0.000194 | 8 | 20% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 15.92 ± 0.125 | vertices: 3.203e-07 ± 1.85e-07; pixels: 3.425e-07 ± 3.1e-07 | 8 | 2% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 2.154 ± 0.352 | vertices: 0.03108 ± 0.00232; pixels: 0.002445 ± 0.000269 | 8 | 33% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 15.87 ± 0.194 | vertices: 2.919e-07 ± 2.89e-07; pixels: 7.123e-07 ± 4.85e-07 | 8 | 4% |
| gpu | vkCmdDraw | medium, blend off, depth on | 2.157 ± 0.327 | vertices: 0.03043 ± 0.00218; pixels: 0.005386 ± 0.000527 | 8 | 26% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 15.91 ± 0.133 | vertices: 2.975e-07 ± 1.97e-07; pixels: 5.645e-07 ± 3.3e-07 | 8 | 2% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 147.4 ± 3.77 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/dontcare | -465.2 ± 277 | color attachments: 1011 ± 196 | 4 | 24% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 373.1 ± 8.5 | color attachments: 110.5 ± 3.65 | 4 | 1% |
| gpu | vkCmdDraw | trivial, blend on, depth off | 2.159 ± 0.0339 | vertices: 0.03003 ± 0.000217; pixels: 0.002295 ± 2.5e-05 | 8 | 2% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 15.94 ± 0.109 | vertices: 3.1e-07 ± 1.62e-07; pixels: 4.536e-07 ± 2.71e-07 | 8 | 2% |
| gpu | vkCmdBeginRendering+End | load/dontcare | -15.43 ± 17.3 | color attachments: 399.7 ± 10.4 | 4 | 3% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 357.5 ± 13.9 | color attachments: 78.19 ± 5.76 | 4 | 2% |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 158.4 ± 8.87 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth off | 2.159 ± 0.247 | vertices: 0.03013 ± 0.00164; pixels: 0.005317 ± 0.000396 | 8 | 16% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 16.04 ± 0.0706 | vertices: 2.296e-07 ± 1.04e-07; pixels: 2.929e-07 ± 1.75e-07 | 8 | 1% |
| gpu | pair copy+copy | two calls, disjoint | 18.73 ± 9.81 | bytes: 0.00233 ± 0.000924 | 4 | 71% |
| cpu_record | pair copy+copy | two calls, disjoint | 71.13 ± 20.3 | bytes: 1.813e-05 ± 1.17e-05 | 4 | 62% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 19.92 ± 16.5 | color attachments: 1.432 ± 6.06 | 4 | 84% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 368.9 ± 6.44 | color attachments: 72.9 ± 2.65 | 4 | 1% |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 3 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 20.74 ± 0.494 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | -1.572 ± 2.27 | draws: 1199 ± 1.17 | 4 | 0% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 24.43 ± 0.0479 | draws: 0.009669 ± 0.00147 | 4 | 0% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 103 | color attachments: 361.1 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 312.6 | color attachments: 58.68 | 2 | 0% |
| gpu | vkCmdDraw | heavy, blend off, depth on | 2.153 ± 0.584 | vertices: 0.03127 ± 0.00451; pixels: 0.08819 ± 0.0129 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 15.64 ± 0.196 | vertices: 5.719e-07 ± 2.98e-07; pixels: 1.28e-06 ± 4.96e-07 | 8 | 4% |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 176.5 ± 14.6 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 82 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 175.8 ± 3.84 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 2.159 ± 0.277 | vertices: 0.03024 ± 0.00184; pixels: 0.00552 ± 0.000458 | 8 | 20% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 16.04 ± 0.0708 | vertices: 1.99e-07 ± 1.04e-07; pixels: 3.447e-07 ± 1.76e-07 | 8 | 1% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 168.8 ± 7.85 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 1926 ± 1.57e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 580.1 ± 48 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 11.96 | pixels: 0.0001918 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 41.21 | pixels: 9.957e-07 | 2 | 0% |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 1157 ± 978 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 297.6 ± 32.6 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 159.8 ± 9.03 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 232.1 ± 18 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 295.8 ± 25.7 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 3.75 ± 0 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 21.17 ± 0.4 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 713 ± 6.53 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 428.6 ± 22.9 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 1198 ± 316 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 605 ± 2.01 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 2.25 ± 0 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 15.89 ± 0.279 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 182.8 ± 2.76 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth off | 2.154 ± 0.58 | vertices: 0.0312 ± 0.00447; pixels: 0.08816 ± 0.0128 | 8 | 43% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 16.01 ± 0.0615 | vertices: 3.027e-07 ± 9.16e-08; pixels: 8.143e-07 ± 1.54e-07 | 8 | 1% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 2.159 ± 0.0482 | vertices: 0.03014 ± 0.000309; pixels: 0.002306 ± 3.56e-05 | 8 | 4% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 15.81 ± 0.155 | vertices: 4.015e-07 ± 2.31e-07; pixels: 6.062e-07 ± 3.87e-07 | 8 | 3% |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 1 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 13.43 ± 0.262 | | 1 | |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 12.39 ± 5.58 | bytes: 0.01711 ± 0.00347 | 6 | 54% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 92.41 ± 0.843 | bytes: 7.904e-07 ± 4.54e-08 | 6 | 3% |
| gpu | vkCmdDraw | heavy, blend on, depth off | 2.153 ± 0.584 | vertices: 0.03127 ± 0.00452; pixels: 0.08817 ± 0.0129 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 16.04 ± 0.0745 | vertices: 3.169e-07 ± 1.11e-07; pixels: 6.864e-07 ± 1.85e-07 | 8 | 1% |
| gpu | vkCmdDraw | heavy, blend on, depth on | 2.153 ± 0.581 | vertices: 0.03136 ± 0.00451; pixels: 0.08826 ± 0.0128 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 16.02 ± 0.0765 | vertices: 3.118e-07 ± 1.14e-07; pixels: 6.709e-07 ± 1.9e-07 | 8 | 2% |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 812.8 ± 5.75 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 246.3 ± 13.3 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 75.75 ± 0.43 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 176.3 ± 4.71 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 816.9 ± 6.5 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 319 ± 1.93 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1342 ± 185 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 737 ± 32.1 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 209.2 ± 87.6 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 581.1 ± 17 | | 1 | |
| gpu | vkCmdDispatch | medium | 191.6 ± 23.6 | groups of 64: 0.5231 ± 0.0702 | 4 | 18% |
| cpu_record | vkCmdDispatch | medium | 228 ± 2 | groups of 64: 0.002204 ± 0.000271 | 4 | 2% |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 8887 ± 7.62e+03 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 404.1 ± 19.8 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 168.3 ± 4.81 | | 1 | |
| gpu | pair copy+copy | one call, two regions | 18.73 ± 9.83 | bytes: 0.00233 ± 0.000926 | 4 | 71% |
| cpu_record | pair copy+copy | one call, two regions | 61.83 ± 19 | bytes: 1.945e-05 ± 1.25e-05 | 4 | 66% |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 0 ± 0 | buffer barriers: 0 ± 0 | 5 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 120.3 ± 13.9 | buffer barriers: 35.72 ± 3.67 | 5 | 13% |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 118 ± 4.74 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 155 ± 9.91 | | 1 | |
| gpu | vkCmdDispatch | heavy | 189.8 ± 32.3 | groups of 64: 4.069 ± 0.481 | 4 | 19% |
| cpu_record | vkCmdDispatch | heavy | 216.6 ± 22.5 | groups of 64: -0.0004009 ± 0.00263 | 4 | 22% |
| gpu | vkCmdCopyBuffer | src host-visible | 10.15 ± 5.45 | bytes: 0.002456 ± 0.0011 | 6 | 93% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 37.34 ± 8.44 | bytes: 1.916e-06 ± 1.06e-06 | 6 | 66% |
| gpu | vkCmdBeginRendering+End | load/store | 18.33 ± 0.123 | color attachments: 1.695 ± 0.048 | 4 | 1% |
| cpu_record | vkCmdBeginRendering+End | load/store | 362.3 ± 12 | color attachments: 72.67 ± 4.93 | 4 | 2% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 162.4 ± 7.58 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 2.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 25.2 ± 0.499 | | 1 | |
| gpu | vkCmdPushConstants | alone | 0.9051 ± 0.16 | bytes: 0.05134 ± 0.00699 | 4 | 15% |
| cpu_record | vkCmdPushConstants | alone | 13.58 ± 1.37 | bytes: 0.05478 ± 0.0232 | 4 | 12% |
| gpu | vkCmdDrawIndirect | half the target | -4.05 ± 1.07 | draws: 1198 ± 0.552 | 4 | 0% |
| cpu_record | vkCmdDrawIndirect | half the target | 24.43 ± 0.027 | draws: 0.01258 ± 0.000835 | 4 | 0% |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | 107.6 | color attachments: 359.6 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 330 | color attachments: 57.61 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | -0.6379 ± 3.21 | color attachments: 387.7 ± 1.92 | 4 | 1% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 366.8 ± 3.01 | color attachments: 79.05 ± 1.25 | 4 | 1% |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 0.75 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 6.76 ± 0.116 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 12.96 ± 0.254 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 8.182 ± 1.16 | draws: 2.085 ± 0.207 | 4 | 12% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 23.34 ± 0.343 | draws: 0.006771 ± 0.0105 | 4 | 2% |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 2.25 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 118.4 ± 2.96 | | 1 | |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 1.684e+04 ± 315 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 529.1 ± 4.17 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 1909 ± 53.2 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 461.5 ± 12.5 | | 1 | |
| gpu | vkCmdCopyBuffer | src device-local | 10.2 ± 3.98 | bytes: 0.002402 ± 0.00067 | 6 | 81% |
| cpu_record | vkCmdCopyBuffer | src device-local | 38.44 ± 8.45 | bytes: 1.181e-06 ± 7.57e-07 | 6 | 62% |
| gpu | vkCmdBeginRendering+End | clear/store | -383 ± 385 | color attachments: 573.8 ± 318 | 4 | 55% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 386.3 ± 9.76 | color attachments: 97.01 ± 4.11 | 4 | 2% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 714.9 ± 94 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 318 ± 34.8 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | load/store | 177.3 | color attachments: -38.04 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 320.4 | color attachments: 55.06 | 2 | 0% |
| gpu | vkCmdDrawIndirect | 1px | 8.427 ± 1.22 | draws: 1.22 ± 0.164 | 4 | 13% |
| cpu_record | vkCmdDrawIndirect | 1px | 23.57 ± 0.276 | draws: 0.005986 ± 0.0084 | 4 | 2% |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 20.56 ± 0.37 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 570.9 ± 133 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 27.5 ± 0.529 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 1150 ± 2.06e+03 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 303.9 ± 16.2 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 4.75 ± 0.43 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 24.05 ± 0.413 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 571.4 ± 175 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 29.03 ± 0.563 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 162.8 ± 10.7 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 3.25 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 23.34 ± 0.765 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 162.6 ± 10.4 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 5.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 21.04 ± 0.391 | | 1 | |
| gpu | vkCmdClearColorImage | color | -20.81 ± 51.2 | bytes: 0.0004632 ± 0.000104 | 5 | 61% |
| cpu_record | vkCmdClearColorImage | color | 132.3 ± 1.21 | bytes: 6.783e-08 ± 3.94e-08 | 5 | 2% |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 571.1 ± 182 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 244 ± 17.3 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 77.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 194 ± 4.46 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 1.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 6.74 ± 0.15 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 4.62 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 35.3 ± 0.636 | | 1 | |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 5.38 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 7.54 ± 0.138 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 10.29 ± 0.219 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 3334 ± 1.34e+03 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 1542 ± 33.3 | | 1 | |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 1921 ± 456 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 410.1 ± 16.3 | | 1 | |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 13.72 ± 2.68 | bytes: 0.01513 ± 0.00139 | 6 | 27% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 92.21 ± 1.14 | bytes: 2.23e-07 ± 4.71e-08 | 6 | 3% |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | 1.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 9.38 ± 0.176 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 157.4 ± 8.66 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 8878 ± 1.42e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 572.6 ± 60.2 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 0 ± 0 | image barriers: 0 ± 0 | 3 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 93.98 ± 2.76 | image barriers: 68.02 ± 1.45 | 3 | 1% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 155.7 ± 65.8 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 498.1 ± 14.4 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 579.1 ± 317 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 228.8 ± 24.4 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 1023 ± 787 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 226.1 ± 9.71 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 890.5 ± 517 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 455.5 ± 53.2 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 77.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 202.8 ± 2.48 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 203.2 ± 21.3 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 3223 | dst pixels: 0.003007 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 332.7 | dst pixels: -2.276e-06 | 2 | 0% |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 4.75 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 28.2 ± 0.486 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 1.676e+04 ± 2.24e+03 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 767.2 ± 11 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | -635.4 | color attachments: 1220 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 343.4 | color attachments: 81.52 | 2 | 0% |
| gpu | vkCmdBlitImage | rgba8, nearest | 2798 ± 62.2 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 326.8 ± 26.1 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 101.7 ± 2.71 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | 2.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 19.53 ± 0.447 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 893.3 ± 391 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 287.2 ± 22.4 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 155 ± 3.83 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 0.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 4.98 ± 0.0731 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 154.5 ± 1.64 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 154.8 ± 10 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 144.6 ± 9.6 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 1344 ± 1.09e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 694.8 ± 16.6 | | 1 | |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 1344 ± 1.12e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 639.6 ± 20 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 563.1 ± 33.4 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 74.69 ± 3.8 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 2.447 ± 0.208 | bytes: 0.04721 ± 0.00401 | 3 | 4% |
| cpu_record | vkCmdPushConstants | +draw | 27.74 ± 2.09 | bytes: 0.04693 ± 0.0268 | 3 | 6% |
| gpu | vkCmdBeginRenderPass+End | clear/store | -1124 | color attachments: 1336 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 337 | color attachments: 82.11 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 158.7 ± 4.21 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 158.8 ± 9.89 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 366.5 ± 24.7 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 4553 | dst pixels: 0.006252 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 329.9 | dst pixels: 2.975e-06 | 2 | 0% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | 0.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 8.45 ± 0.219 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 22.11 ± 0.357 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 2.25 ± 0 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 15.92 ± 0.288 | | 1 | |
| gpu | vkCmdDispatch | trivial | 175.7 ± 26.6 | groups of 64: 0.5308 ± 0.0852 | 4 | 19% |
| cpu_record | vkCmdDispatch | trivial | 207.8 ± 9.66 | groups of 64: 0.0005989 ± 0.00121 | 4 | 9% |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 160.6 ± 32.4 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 4 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 33.94 ± 0.722 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 6.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 25.07 ± 0.421 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 157.5 ± 4.41 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 204.2 ± 26.7 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 723.2 ± 187 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 282.1 ± 16 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | 0.75 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 7.18 ± 0.146 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 1 ± 0 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 5.87 ± 0.107 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 14.16 ± 0.219 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 21.12 ± 0.297 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 1022 ± 348 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 204.8 ± 13.8 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 20.39 ± 0.125 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 148.1 ± 7.69 | | 1 | |
| gpu | vkCmdBindDescriptorSets | +draw | 1.78 ± 0.313 | sets: 2.121 ± 0.157 | 4 | 5% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 35.26 ± 0.708 | sets: 5.041 ± 0.284 | 4 | 1% |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 3 ± 0 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 15.52 ± 0.301 | | 1 | |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 6.75 ± 0.322 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 21.39 ± 0.391 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 160.8 ± 5.42 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 146 ± 8.34 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 2331 | dst pixels: 0.001721 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 330.5 | dst pixels: -3.815e-08 | 2 | 0% |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 1193 ± 8.81 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 606 ± 23.8 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 175.9 | color attachments: -37.69 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 327.9 | color attachments: 48.01 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 140.7 ± 12.5 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 4 ± 0.752 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 9.62 ± 0.219 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 260.2 ± 4.2e+03 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 234.8 ± 42.4 | | 1 | |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 1198 ± 1.03e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 604.5 ± 8.67 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 571.2 ± 83 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 23.61 ± 0.473 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 162.8 ± 9.46 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 387.3 ± 12.9 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 84 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 198.5 ± 3.39 | | 1 | |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 3.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 24.71 ± 0.477 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 714.9 ± 84.9 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 247.6 ± 32.6 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 149.2 ± 9.82 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 147.7 ± 4.38 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 4325 ± 1.47e+03 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 15.95 ± 1.29 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 2775 ± 39.7 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 769.7 ± 12.6 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 320.1 ± 61.4 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 667.2 ± 22.8 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 2789 ± 1.16e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 531.3 ± 11.6 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 571.3 ± 200 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 23.63 ± 0.374 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | 0.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 5.31 ± 0.133 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 161.6 ± 1.99 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 146.6 ± 10.4 | | 1 | |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 569.8 ± 3.95 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 137.8 ± 21.2 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 8949 ± 1.24e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 466.6 ± 38.1 | | 1 | |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 9.16 ± 0.224 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 1196 ± 6.99 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 601.4 ± 29.3 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 727.1 ± 3.93 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 465.8 ± 51.6 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 816.1 ± 90.4 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 430.9 ± 12.1 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 0.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 6.79 ± 0.103 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 4.75 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 25.52 ± 0.378 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 1.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 8.18 ± 0.176 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 180.3 ± 5.05 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 22.66 ± 0.0602 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 552.7 ± 36.6 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 113.1 ± 5.04 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 6298 ± 2.19e+03 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 328.9 ± 21.9 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 1022 ± 49 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 210.9 ± 5.79 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 23.28 ± 0.482 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 1023 ± 1.64 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 217.5 ± 16 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 20.84 ± 50.7 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 434.8 ± 17.7 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 19.97 ± 0.361 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 76 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 175.5 ± 2.6 | | 1 | |
| cpu | vkQueueSubmit | empty | 6426 ± 20.4 | command buffers: 30.58 ± 0.852 | 7 | 1% |
| cpu | vkQueueSubmit | fill64 | 6475 ± 41.4 | command buffers: 32.16 ± 1.74 | 7 | 2% |
| cpu | vkQueueSubmit2 | empty | 6503 ± 36.2 | command buffers: 27.63 ± 1.48 | 7 | 2% |
| cpu | vkQueueSubmit2 | fill64 | 6512 ± 22.4 | command buffers: 28.2 ± 0.923 | 7 | 1% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 6644 ± 306 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 228.2 ± 6.41 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 216.9 ± 3.8 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 163.6 ± 3.22 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 24.1 ± 0.408 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 3291 ± 54.9 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 1358 ± 37.1 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 3.068e+04 ± 1.36e+03 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 3.317e+04 ± 966 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 3.949e+04 ± 1.6e+03 | | 1 | |
