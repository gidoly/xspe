| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdDraw | medium, blend off, depth off | 2.159 ± 0.213 | vertices: 0.03004 ± 0.00141; pixels: 0.00501 ± 0.000323 | 8 | 13% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 23.69 ± 0.262 | vertices: 4.585e-07 ± 3.85e-07; pixels: -5.126e-07 ± 6.44e-07 | 8 | 3% |
| gpu | vkCmdBindDescriptorSets | alone | -5.329e-15 ± 4.22e-15 | sets: 2.5 ± 2.51e-15 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 20.67 ± 0.767 | sets: 4.934 ± 0.322 | 4 | 2% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 2.156 ± 0.207 | vertices: 0.03068 ± 0.00135; pixels: 0.002438 ± 0.000159 | 8 | 18% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 23.38 ± 0.168 | vertices: 2.366e-07 ± 2.47e-07; pixels: 2.926e-07 ± 4.15e-07 | 8 | 2% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 2.157 ± 0.158 | vertices: 0.03054 ± 0.00102; pixels: 0.002333 ± 0.000117 | 8 | 15% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 23.61 ± 0.193 | vertices: 2.862e-07 ± 2.84e-07; pixels: 2.485e-08 ± 4.75e-07 | 8 | 2% |
| gpu | vkCmdDraw | medium, blend off, depth on | 2.158 ± 0.29 | vertices: 0.03033 ± 0.00193; pixels: 0.005244 ± 0.000457 | 8 | 22% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 23.93 ± 0.167 | vertices: 1.339e-07 ± 2.42e-07; pixels: -5.73e-07 ± 4.08e-07 | 8 | 2% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 150.1 ± 9.78 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/dontcare | -425.8 ± 258 | color attachments: 969.8 ± 181 | 4 | 23% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 391.9 ± 12.4 | color attachments: 104.9 ± 5.25 | 4 | 2% |
| gpu | vkCmdDraw | trivial, blend on, depth off | 2.159 ± 0.0389 | vertices: 0.03005 ± 0.000249; pixels: 0.0023 ± 2.87e-05 | 8 | 2% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 23.41 ± 0.157 | vertices: 2.061e-07 ± 2.32e-07; pixels: 7.859e-07 ± 3.91e-07 | 8 | 2% |
| gpu | vkCmdBeginRendering+End | load/dontcare | 0.9591 ± 0.657 | color attachments: 386.4 ± 0.391 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 356.3 ± 11.2 | color attachments: 78.61 ± 4.67 | 4 | 2% |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 175.2 ± 6.04 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth off | 2.159 ± 0.223 | vertices: 0.03004 ± 0.00148; pixels: 0.005112 ± 0.000345 | 8 | 13% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 23.7 ± 0.21 | vertices: 4.159e-07 ± 3.09e-07; pixels: -3.377e-07 ± 5.16e-07 | 8 | 2% |
| gpu | pair copy+copy | two calls, disjoint | 18.72 ± 9.88 | bytes: 0.002315 ± 0.000926 | 4 | 72% |
| cpu_record | pair copy+copy | two calls, disjoint | 72.47 ± 20.4 | bytes: 1.852e-05 ± 1.18e-05 | 4 | 61% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 20.09 ± 16.6 | color attachments: 1.388 ± 6.07 | 4 | 84% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 365.3 ± 4.06 | color attachments: 71.18 ± 1.67 | 4 | 1% |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 3 ± 0.215 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 26.79 ± 1.45 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | -0.7767 ± 1.57 | draws: 1197 ± 0.814 | 4 | 0% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 29.77 ± 0.548 | draws: 0.002056 ± 0.0165 | 4 | 3% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 0.96 | color attachments: 384 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 314.6 | color attachments: 55.07 | 2 | 0% |
| gpu | vkCmdDraw | heavy, blend off, depth on | 2.153 ± 0.584 | vertices: 0.03136 ± 0.00453; pixels: 0.08801 ± 0.0129 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 23.57 ± 0.25 | vertices: -5.54e-08 ± 3.66e-07; pixels: 3.941e-07 ± 6.19e-07 | 8 | 2% |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 187.9 ± 6.6 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 82.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 181.2 ± 2.71 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 2.158 ± 0.287 | vertices: 0.03028 ± 0.00191; pixels: 0.005374 ± 0.000463 | 8 | 20% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 23.37 ± 0.251 | vertices: 3.669e-07 ± 3.71e-07; pixels: 2.558e-07 ± 6.2e-07 | 8 | 3% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 184 ± 5.68 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 1933 ± 38.3 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 629.4 ± 12.9 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 11.73 | pixels: 0.0001873 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 41.7 | pixels: 7.659e-08 | 2 | 0% |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 1180 ± 6.6e+03 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 354.6 ± 6.43 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 158.5 ± 9.89 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 235 ± 16.1 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 261.1 ± 8.79 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 3.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 28.1 ± 0.546 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 717.3 ± 255 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 462.1 ± 8.94 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 1198 ± 690 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 607.6 ± 29.3 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 2.25 ± 0.0559 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 24.06 ± 0.825 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 187.3 ± 0.963 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth off | 2.154 ± 0.578 | vertices: 0.03129 ± 0.00447; pixels: 0.08813 ± 0.0127 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 23.78 ± 0.113 | vertices: -3.571e-07 ± 1.64e-07; pixels: 4.405e-07 ± 2.8e-07 | 8 | 1% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 2.159 ± 0.0475 | vertices: 0.03011 ± 0.000305; pixels: 0.002301 ± 3.5e-05 | 8 | 3% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 23.42 ± 0.206 | vertices: 1.009e-07 ± 3.01e-07; pixels: 5.758e-07 ± 5.08e-07 | 8 | 2% |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 1 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 13.31 ± 0.335 | | 1 | |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 12.58 ± 5.34 | bytes: 0.01672 ± 0.00323 | 6 | 55% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 91.49 ± 0.866 | bytes: 8.635e-07 ± 4.82e-08 | 6 | 2% |
| gpu | vkCmdDraw | heavy, blend on, depth off | 2.154 ± 0.58 | vertices: 0.0312 ± 0.00447; pixels: 0.08844 ± 0.0128 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 24.07 ± 0.184 | vertices: -2.387e-07 ± 2.66e-07; pixels: -1.812e-07 ± 4.52e-07 | 8 | 2% |
| gpu | vkCmdDraw | heavy, blend on, depth on | 2.154 ± 0.581 | vertices: 0.03129 ± 0.0045; pixels: 0.08833 ± 0.0128 | 8 | 44% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 23.94 ± 0.0457 | vertices: -5.079e-07 ± 6.59e-08; pixels: 4.769e-07 ± 1.12e-07 | 8 | 0% |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 809.9 ± 52.3 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 271.1 ± 8.24 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 75.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 180.9 ± 5.18 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 807.5 ± 175 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 322.7 ± 20.9 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1342 ± 163 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 756.3 ± 58.6 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 203 ± 5.27 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 565.3 ± 11.3 | | 1 | |
| gpu | vkCmdDispatch | medium | 177.7 ± 26.6 | groups of 64: 0.5267 ± 0.0842 | 4 | 19% |
| cpu_record | vkCmdDispatch | medium | 231.4 ± 3.04 | groups of 64: 0.003203 ± 0.000433 | 4 | 2% |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 8927 ± 247 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 414.3 ± 3.53 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 185.4 ± 4.51 | | 1 | |
| gpu | pair copy+copy | one call, two regions | 18.73 ± 9.93 | bytes: 0.002317 ± 0.000931 | 4 | 72% |
| cpu_record | pair copy+copy | one call, two regions | 62.13 ± 19 | bytes: 1.872e-05 ± 1.22e-05 | 4 | 66% |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 0 ± 0 | buffer barriers: 0 ± 0 | 5 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 104.3 ± 1.41 | buffer barriers: 25.91 ± 0.353 | 5 | 2% |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 116.8 ± 4.2 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 154 ± 9.79 | | 1 | |
| gpu | vkCmdDispatch | heavy | 204.2 ± 41.6 | groups of 64: 4.015 ± 0.573 | 4 | 22% |
| cpu_record | vkCmdDispatch | heavy | 226.2 ± 23.4 | groups of 64: -0.005836 ± 0.002 | 4 | 22% |
| gpu | vkCmdCopyBuffer | src host-visible | 10.15 ± 5.46 | bytes: 0.002456 ± 0.0011 | 6 | 93% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 37.88 ± 8.32 | bytes: 1.689e-06 ± 9.52e-07 | 6 | 63% |
| gpu | vkCmdBeginRendering+End | load/store | 19.91 ± 16.5 | color attachments: 1.465 ± 6.05 | 4 | 83% |
| cpu_record | vkCmdBeginRendering+End | load/store | 366.3 ± 18 | color attachments: 69.6 ± 7.4 | 4 | 4% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 167.4 ± 5.18 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 2.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 33.09 ± 0.632 | | 1 | |
| gpu | vkCmdPushConstants | alone | 0.9151 ± 0.153 | bytes: 0.05035 ± 0.00657 | 4 | 15% |
| cpu_record | vkCmdPushConstants | alone | 13.57 ± 1.36 | bytes: 0.05279 ± 0.0229 | 4 | 12% |
| gpu | vkCmdDrawIndirect | half the target | -1.478 ± 3.36 | draws: 1194 ± 1.74 | 4 | 0% |
| cpu_record | vkCmdDrawIndirect | half the target | 29.82 ± 0.568 | draws: 0.0003727 ± 0.0172 | 4 | 3% |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | -1.587 | color attachments: 386.7 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 309.3 | color attachments: 61.32 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | -2.078 ± 1.89 | color attachments: 387.6 ± 1.13 | 4 | 0% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 360.5 ± 9.35 | color attachments: 80.9 ± 3.9 | 4 | 2% |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 6.74 ± 0.129 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 13.21 ± 0.886 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 7.68 ± 0.882 | draws: 2.124 ± 0.165 | 4 | 10% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 30.74 ± 0.00859 | draws: -0.02899 ± 0.00025 | 4 | 0% |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 2.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 121.1 ± 1.94 | | 1 | |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 1.684e+04 ± 266 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 538.7 ± 3.14 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 1945 ± 3.31e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 460.6 ± 9.23 | | 1 | |
| gpu | vkCmdCopyBuffer | src device-local | 10.12 ± 3.96 | bytes: 0.002391 ± 0.000667 | 6 | 81% |
| cpu_record | vkCmdCopyBuffer | src device-local | 38.73 ± 8.59 | bytes: 1.197e-06 ± 7.71e-07 | 6 | 64% |
| gpu | vkCmdBeginRendering+End | clear/store | -275.7 ± 367 | color attachments: 458.7 ± 292 | 4 | 61% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 420.8 ± 7.82 | color attachments: 83.23 ± 3.22 | 4 | 1% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 717.4 ± 5.1 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 314.5 ± 4.91 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | load/store | 18.43 | color attachments: 1.68 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 318.4 | color attachments: 51.55 | 2 | 0% |
| gpu | vkCmdDrawIndirect | 1px | 8.017 ± 1.34 | draws: 1.232 ± 0.185 | 4 | 15% |
| cpu_record | vkCmdDrawIndirect | 1px | 31.32 ± 0.519 | draws: -0.0103 ± 0.0155 | 4 | 3% |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 20.29 ± 0.396 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 570.3 ± 4.67 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 28.16 ± 0.86 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 1152 ± 2.74e+03 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 324.2 ± 19.2 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 4.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 31.92 ± 1.26 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 571.3 ± 562 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 28.88 ± 0.924 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 166.4 ± 5.09 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 3.12 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 30.25 ± 0.963 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 152 ± 6.41 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 5.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 29.32 ± 1.07 | | 1 | |
| gpu | vkCmdClearColorImage | color | -27.11 ± 60.1 | bytes: 0.0004849 ± 0.000129 | 5 | 57% |
| cpu_record | vkCmdClearColorImage | color | 125.9 ± 0.566 | bytes: 3.836e-08 ± 1.84e-08 | 5 | 1% |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 571.3 ± 44.8 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 295.2 ± 23.2 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 77.75 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 209.2 ± 8.39 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 1.75 ± 0 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 6.62 ± 0.0645 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 4.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 43.03 ± 1.1 | | 1 | |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 5.38 ± 0.107 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 7.42 ± 0.219 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 10.25 ± 0.224 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 3354 ± 440 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 1539 ± 204 | | 1 | |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 1907 ± 56.7 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 420.3 ± 43.5 | | 1 | |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 13.43 ± 2.82 | bytes: 0.01508 ± 0.00148 | 6 | 28% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 91.81 ± 1.16 | bytes: 2.937e-07 ± 4.95e-08 | 6 | 3% |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | 1.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 9.3 ± 0.168 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 170.9 ± 8.12 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 8917 ± 1.43e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 630.5 ± 58.3 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 0 ± 0 | image barriers: 0 ± 0 | 3 | 0% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 134.2 ± 9.46 | image barriers: 28.72 ± 4.24 | 3 | 3% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 308.2 ± 66 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 513.9 ± 48.7 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 577.8 ± 3.59 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 266.4 ± 2.18 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 1021 ± 0.903 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 228.1 ± 4.31 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 898.2 ± 19.5 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 506.4 ± 9.92 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 77.5 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 209.4 ± 4.32 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 0 ± 0 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 171 ± 7.72 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 3289 | dst pixels: 0.002986 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 293.3 | dst pixels: -2.975e-06 | 2 | 0% |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 4.75 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 35.33 ± 1.04 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 1.675e+04 ± 152 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 807.1 ± 11.6 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | -435.4 | color attachments: 1140 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 373.9 | color attachments: 71.14 | 2 | 0% |
| gpu | vkCmdBlitImage | rgba8, nearest | 2904 ± 557 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 288.6 ± 10.8 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 107.5 ± 5.25 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | 2.25 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 19.46 ± 0.224 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 897.5 ± 4.79 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 312.3 ± 9.08 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 140.2 ± 6.17 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 0.38 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 4.8 ± 0.0903 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 157.2 ± 8.6 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 168.7 ± 6.17 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 132.5 ± 7.59 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 1344 ± 1.07e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 719.6 ± 35.7 | | 1 | |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 1344 ± 1.53e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 654.4 ± 32.7 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 562.8 ± 8.87 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 74.95 ± 1.79 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 2.447 ± 0.208 | bytes: 0.04721 ± 0.00401 | 3 | 4% |
| cpu_record | vkCmdPushConstants | +draw | 35.44 ± 2.5 | bytes: 0.04987 ± 0.0317 | 3 | 6% |
| gpu | vkCmdBeginRenderPass+End | clear/store | -932.9 | color attachments: 1138 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 365.5 | color attachments: 73.46 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 148.5 ± 3.59 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 178.5 ± 8.49 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 389 ± 25.2 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 4585 | dst pixels: 0.006213 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 295.2 | dst pixels: -2.378e-06 | 2 | 0% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | 0.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 8.45 ± 0.559 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0.0559 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 28.61 ± 1.11 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 2.25 ± 0 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 23.71 ± 0.606 | | 1 | |
| gpu | vkCmdDispatch | trivial | 178.5 ± 26.6 | groups of 64: 0.5266 ± 0.0839 | 4 | 19% |
| cpu_record | vkCmdDispatch | trivial | 212.6 ± 3.92 | groups of 64: 0.004112 ± 0.000588 | 4 | 4% |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 168.5 ± 8.43 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 4 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 41.43 ± 1.06 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 6.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 33.5 ± 0.946 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 156.2 ± 143 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 208.4 ± 26.5 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 728 ± 1.13e+03 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 311.5 ± 14.7 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 7.18 ± 0.125 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 1 ± 0.0516 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 5.79 ± 0.168 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 14.44 ± 0.327 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 2.75 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 28.32 ± 0.765 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 1021 ± 1.62e+03 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 225.7 ± 6.97 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 28.2 ± 0.714 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 136.9 ± 7.8 | | 1 | |
| gpu | vkCmdBindDescriptorSets | +draw | 1.463 ± 0.213 | sets: 2.228 ± 0.11 | 4 | 3% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 42.19 ± 1.55 | sets: 5.22 ± 0.618 | 4 | 3% |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 3 ± 0 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 24.48 ± 1.04 | | 1 | |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 6.75 ± 0.322 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 29.71 ± 3.4 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 153.6 ± 7.33 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 130.4 ± 4.56 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 2383 | dst pixels: 0.001674 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 289 | dst pixels: 4.565e-06 | 2 | 0% |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 1198 ± 8.81 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 574.6 ± 16.3 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 18.49 | color attachments: 1.673 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 314 | color attachments: 55.47 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 123.8 ± 10.9 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 4 ± 0 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 9.73 ± 0.168 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 3245 ± 1.57e+03 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 283.3 ± 39.4 | | 1 | |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 1196 ± 541 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 583.9 ± 38.7 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 571.5 ± 66.2 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 23.35 ± 0.37 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 163.4 ± 10.4 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 366.5 ± 17.1 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 84 ± 0.215 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 211.7 ± 13.6 | | 1 | |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 3.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 33.68 ± 0.331 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 720.5 ± 79.4 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 275.1 ± 12 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 131.2 ± 2.96 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 143.3 ± 2.31 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 4322 ± 3.84e+03 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 24.34 ± 0.49 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 2793 ± 421 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 807.8 ± 54.5 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 320.4 ± 1.2 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 654.5 ± 9.92 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 2783 ± 4.58e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 537.4 ± 11.1 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 571.4 ± 3.1 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 23.54 ± 0.778 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | 0.38 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 5.35 ± 0.086 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 156.9 ± 6.36 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 149.2 ± 8.15 | | 1 | |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 570.9 ± 3.96 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 194.1 ± 8.98 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 8949 ± 1.49e+04 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 461.3 ± 3.54 | | 1 | |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 0.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 9.38 ± 0.189 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 1198 ± 116 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 589.2 ± 54.1 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 738.8 ± 5.37 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 507 ± 12.3 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 807.4 ± 4.94 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 457.7 ± 10.2 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 0.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 6.67 ± 0.168 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 4.75 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 33.48 ± 0.55 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 1.25 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 8.28 ± 0.172 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 0 ± 0 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 186.9 ± 6.38 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 22.77 ± 0.0645 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 508.7 ± 57.4 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 0 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 113.6 ± 6.53 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 6486 ± 406 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 290.8 ± 4.6 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 1021 ± 85.8 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 216.3 ± 21 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 2.5 ± 0.107 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 31.49 ± 2.01 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 1023 ± 283 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 248.9 ± 5.21 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 20.86 ± 50.3 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 407.4 ± 8.7 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 3.75 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 26.65 ± 0.649 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 76 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 176.6 ± 3.81 | | 1 | |
| cpu | vkQueueSubmit | empty | 6506 ± 55 | command buffers: 28.77 ± 2.27 | 7 | 3% |
| cpu | vkQueueSubmit | fill64 | 6530 ± 45.3 | command buffers: 30.48 ± 1.88 | 7 | 3% |
| cpu | vkQueueSubmit2 | empty | 6653 ± 169 | command buffers: 61.29 ± 7.84 | 7 | 7% |
| cpu | vkQueueSubmit2 | fill64 | 7227 ± 389 | command buffers: 15.84 ± 15 | 7 | 20% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 6594 ± 355 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 227.5 ± 4.6 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 216.2 ± 3.59 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 162.8 ± 3.03 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 24.15 ± 0.43 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 3299 ± 44.2 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 1415 ± 42.7 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 4.149e+04 ± 6.17e+03 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 4.387e+04 ± 6.27e+03 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 5.006e+04 ± 6.66e+03 | | 1 | |
