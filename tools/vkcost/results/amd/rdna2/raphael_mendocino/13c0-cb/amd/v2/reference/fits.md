| metric | command | group | A | per category | points | worst residual |
|---|---|---|---|---|---|---|
| gpu | vkCmdClearColorImage | color | -70.43 ± 382 | bytes: 0.0175 ± 0.000662 | 5 | 10% |
| cpu_record | vkCmdClearColorImage | color | 741.3 ± 56.7 | bytes: 3.645e-06 ± 2.16e-06 | 5 | 18% |
| gpu | vkCmdBindDescriptorSets | alone | -0.01 ± 9.01e-18 | sets: 0 ± 3.29e-18 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | alone | 11.67 ± 8.34 | sets: 1.015 ± 3.36 | 4 | 40% |
| gpu | vkCmdDraw | trivial, blend on, depth on | 12.2 ± 2.47 | vertices: 0.445 ± 0.0408; pixels: 0.1273 ± 0.0151 | 8 | 37% |
| cpu_record | vkCmdDraw | trivial, blend on, depth on | 15.78 ± 0.619 | vertices: 3.041e-05 ± 2.15e-06; pixels: 4.489e-06 ± 1.75e-06 | 8 | 12% |
| gpu | vkCmdDraw | medium, blend off, depth on | 12.13 ± 3.9 | vertices: 0.4674 ± 0.0699; pixels: 0.2865 ± 0.0525 | 8 | 55% |
| cpu_record | vkCmdDraw | medium, blend off, depth on | 18.07 ± 3.13 | vertices: 2.567e-05 ± 9.81e-06; pixels: 1.745e-05 ± 1.02e-05 | 8 | 40% |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 14.79 ± 0.0886 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate, +dispatch(1) [trivial] | 24.65 ± 9.35 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 401.3 ± 109 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 color-attachment<->shader-read, sync2 | 199.6 ± 20.2 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/store | 25.8 | color attachments: 43.67 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/store | 80.3 | color attachments: 4.647 | 2 | 0% |
| gpu | vkCmdCopyBufferToImage | rgba8, src host-visible | 76.85 ± 33.2 | bytes: 0.043 ± 0.0116 | 6 | 74% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src host-visible | 146 ± 3.18 | bytes: 6.646e-06 ± 4.05e-07 | 6 | 7% |
| gpu | vkCmdDrawIndirect | 1px | 37.44 ± 11.9 | draws: 21.25 ± 3.03 | 4 | 19% |
| cpu_record | vkCmdDrawIndirect | 1px | 24.85 ± 1.47 | draws: -0.01833 ± 0.0435 | 4 | 10% |
| gpu | vkCmdDraw | trivial, blend off, depth on | 12.15 ± 3.74 | vertices: 0.463 ± 0.0624; pixels: 0.07009 ± 0.0134 | 8 | 50% |
| cpu_record | vkCmdDraw | trivial, blend off, depth on | 16.02 ± 1.44 | vertices: 2.6e-05 ± 4.75e-06; pixels: 8.086e-06 ± 4.35e-06 | 8 | 26% |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 86.81 ± 0.0827 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->transfer-src, sync1 | 106.3 ± 44.5 | | 1 | |
| gpu | vkCmdDraw | heavy, blend off, depth on | 12.17 ± 4.58 | vertices: 0.4583 ± 0.0886; pixels: 5.969 ± 1.11 | 8 | 65% |
| cpu_record | vkCmdDraw | heavy, blend off, depth on | 17.19 ± 3.78 | vertices: 3.251e-05 ± 1.59e-05; pixels: 0.0002636 ± 5.67e-05 | 8 | 67% |
| gpu | vkCmdBeginRendering+End | clear/dontcare | -2376 ± 453 | color attachments: 2.955e+04 ± 277 | 4 | 1% |
| cpu_record | vkCmdBeginRendering+End | clear/dontcare | 145.4 ± 199 | color attachments: 505.6 ± 109 | 4 | 19% |
| gpu | vkCmdDispatch | heavy | 0.1522 ± 0.0109 | groups of 64: 303.2 ± 0.00544 | 4 | 0% |
| cpu_record | vkCmdDispatch | heavy | 17.91 ± 2.21 | groups of 64: 0.007382 ± 0.00151 | 4 | 23% |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, load/store | 66.52 ± 5.36 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, load/store | 96.84 ± 12.5 | | 1 | |
| gpu | vkCmdCopyBuffer | src host-visible | 51.99 ± 29.2 | bytes: 0.0235 ± 0.00963 | 6 | 78% |
| cpu_record | vkCmdCopyBuffer | src host-visible | 16.64 ± 4.32 | bytes: 5.729e-06 ± 2.47e-06 | 6 | 77% |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 1563 ± 29.3 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 undefined->color-attachment (discard), sync1 | 377.6 ± 116 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth off | 12.17 ± 4.51 | vertices: 0.4576 ± 0.0872; pixels: 6.119 ± 1.11 | 8 | 64% |
| cpu_record | vkCmdDraw | heavy, blend on, depth off | 15.06 ± 2.94 | vertices: 4.621e-05 ± 1.73e-05; pixels: 0.0002472 ± 4.51e-05 | 8 | 64% |
| gpu | vkCmdBeginRenderPass+End | clear/dontcare | -720 | color attachments: 2.812e+04 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/dontcare | 298.3 | color attachments: 514.4 | 2 | 0% |
| gpu | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 126.1 ± 0.727 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->fragment, sync2 | 67.31 ± 21.4 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 147.9 ± 5.61 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | reset, transfer->transfer, sync2 | 13.81 ± 6.47 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 581.4 ± 5.96 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait, transfer->transfer, sync2 | 146.2 ± 57.1 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer barriers | 73.07 ± 14.5 | buffer barriers: 4.424 ± 2.56 | 5 | 27% |
| cpu_record | vkCmdPipelineBarrier2 | buffer barriers | 57.44 ± 18.7 | buffer barriers: 23.4 ± 5.36 | 5 | 40% |
| gpu | vkCmdDraw | trivial, blend off, depth off | 12.18 ± 3.04 | vertices: 0.4553 ± 0.0497; pixels: 0.06681 ± 0.0102 | 8 | 43% |
| cpu_record | vkCmdDraw | trivial, blend off, depth off | 17.52 ± 2.52 | vertices: 3.471e-05 ± 8.64e-06; pixels: 1.307e-06 ± 6.6e-06 | 8 | 42% |
| gpu | pair copy+copy | one call, two regions | 101.9 ± 32.8 | bytes: 0.02482 ± 0.00501 | 4 | 30% |
| cpu_record | pair copy+copy | one call, two regions | 20.73 ± 7.51 | bytes: 1.41e-05 ± 8.6e-06 | 4 | 76% |
| gpu | vkCmdBindDescriptorSets | +draw | 13.55 ± 0.00775 | sets: -0.002 ± 0.00283 | 4 | 0% |
| cpu_record | vkCmdBindDescriptorSets | +draw | 26.94 ± 0.267 | sets: 1.504 ± 0.102 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | load/store | 26.08 ± 3.85 | color attachments: 44.39 ± 2.02 | 4 | 4% |
| cpu_record | vkCmdBeginRendering+End | load/store | 32.6 ± 0.648 | color attachments: 20.21 ± 0.303 | 4 | 1% |
| gpu | vkCmdBeginRendering+End | dontcare/dontcare | 25.7 ± 4.38 | color attachments: 43.18 ± 2.29 | 4 | 5% |
| cpu_record | vkCmdBeginRendering+End | dontcare/dontcare | 20.84 ± 19.3 | color attachments: 29.36 ± 9.9 | 4 | 26% |
| gpu | vkCmdCopyBuffer | src device-local | 53.38 ± 13.7 | bytes: 0.02182 ± 0.00347 | 6 | 41% |
| cpu_record | vkCmdCopyBuffer | src device-local | 15.49 ± 4.61 | bytes: 3.803e-06 ± 1.96e-06 | 6 | 89% |
| gpu | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 105.2 ± 0.0236 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values, +draw(3, 1px) [trivial dynamic] | 128.5 ± 9 | | 1 | |
| gpu | vkCmdDraw | medium, blend on, depth on | 12.13 ± 3.55 | vertices: 0.4663 ± 0.0633; pixels: 0.2811 ± 0.0464 | 8 | 50% |
| cpu_record | vkCmdDraw | medium, blend on, depth on | 19.93 ± 3.37 | vertices: 2.344e-05 ± 8.91e-06; pixels: 9.074e-06 ± 9.91e-06 | 8 | 41% |
| gpu | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 8334 ± 120 | | 1 | |
| cpu_record | pair barrier+copy | copy 256KiB; barrier transfer->transfer | 183.1 ± 66.7 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | -0.01 ± 0.0118 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values [trivial dynamic] | 3.25 ± 1.98 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 104.7 ± 0.112 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 4096 rgba8 transfer-dst<->general, sync1 | 102.2 ± 54.8 | | 1 | |
| gpu | vkCmdDraw | trivial, blend on, depth off | 12.23 ± 1.17 | vertices: 0.4386 ± 0.0193; pixels: 0.1211 ± 0.00689 | 8 | 13% |
| cpu_record | vkCmdDraw | trivial, blend on, depth off | 17.03 ± 1.91 | vertices: 3.404e-05 ± 6.67e-06; pixels: 7.124e-06 ± 5.57e-06 | 8 | 33% |
| gpu | vkCmdDraw | medium, blend on, depth off | 12.13 ± 3.03 | vertices: 0.468 ± 0.0542; pixels: 0.2765 ± 0.0385 | 8 | 41% |
| cpu_record | vkCmdDraw | medium, blend on, depth off | 15.49 ± 1.8 | vertices: 3.143e-05 ± 6.69e-06; pixels: 1.99e-05 ± 6.31e-06 | 8 | 37% |
| gpu | vkCmdDraw | heavy, blend off, depth off | 12.17 ± 4.51 | vertices: 0.4576 ± 0.0872; pixels: 6.12 ± 1.11 | 8 | 64% |
| cpu_record | vkCmdDraw | heavy, blend off, depth off | 17.06 ± 4.23 | vertices: 3.175e-05 ± 1.8e-05; pixels: 0.0002468 ± 5.73e-05 | 8 | 70% |
| gpu | vkCmdBeginRenderPass+End | load/store | 23.63 | color attachments: 48.19 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/store | 33.88 | color attachments: 15.84 | 2 | 0% |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 13.55 ± 0.0118 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial] | 28.69 ± 7.35 | | 1 | |
| gpu | vkCmdPushConstants | alone | -0.01 ± 1.81e-18 | bytes: 0 ± 2.51e-20 | 4 | 0% |
| cpu_record | vkCmdPushConstants | alone | 9.494 ± 0.735 | bytes: 0.2898 ± 0.0244 | 4 | 6% |
| gpu | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 105.3 ± 122 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values, +draw(3, 1px) [trivial dynamic] | 22.99 ± 13.1 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, nearest | 7.542e+04 ± 5.77e+03 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8, nearest | 855 ± 112 | | 1 | |
| gpu | vkCmdBeginRendering+End | load/dontcare | 26.25 ± 2 | color attachments: 44.53 ± 1.04 | 4 | 2% |
| cpu_record | vkCmdBeginRendering+End | load/dontcare | 34.32 ± 0.947 | color attachments: 19.88 ± 0.439 | 4 | 1% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 13.54 ± 0.171 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers, +draw(3, 1px) [trivial] | 24.05 ± 12.8 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | clear/store | -3605 | color attachments: 2.986e+04 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | clear/store | 426.3 | color attachments: 359.8 | 2 | 0% |
| gpu | pair clear+draw | pass(load) + draw [trivial] | 2.983e+04 ± 609 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + draw [trivial] | 212.1 ± 68.4 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 398.7 ± 1.68 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 d32 depth-attachment<->shader-read, sync1 | 182.4 ± 18.5 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values [trivial dynamic] | 3.27 ± 0.0118 | | 1 | |
| gpu | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 548.5 ± 40.6 | | 1 | |
| cpu_record | pair barrier+copy | copy 4KiB; barrier transfer->transfer | 145 ± 39.2 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 8870 ± 663 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; one barrier with both (merged) | 201.2 ± 78.8 | | 1 | |
| gpu | vkCmdDraw | heavy, blend on, depth on | 12.17 ± 4.58 | vertices: 0.4584 ± 0.0886; pixels: 5.971 ± 1.11 | 8 | 65% |
| cpu_record | vkCmdDraw | heavy, blend on, depth on | 28.67 ± 5.55 | vertices: 2.444e-05 ± 1.64e-05; pixels: 0.0002442 ± 5.15e-05 | 8 | 67% |
| gpu | pair copy+copy | two calls, disjoint | 102.2 ± 30.5 | bytes: 0.02441 ± 0.00459 | 4 | 28% |
| cpu_record | pair copy+copy | two calls, disjoint | 28.63 ± 9.72 | bytes: 3.055e-05 ± 1.61e-05 | 4 | 71% |
| gpu | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 1579 ± 15.8 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 rgba8 undefined->color-attachment (discard), sync2 | 453.4 ± 113 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 142.5 ± 2.66 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set, transfer->transfer, sync1 | 13.35 ± 0.112 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values [trivial dynamic] | 3.19 ± 0.0295 | | 1 | |
| gpu | vkCmdDrawIndirect | half the target | 162 ± 286 | draws: 2.981e+04 ± 148 | 4 | 1% |
| cpu_record | vkCmdDrawIndirect | half the target | 30.57 ± 2.56 | draws: 1.673 ± 0.21 | 4 | 8% |
| gpu | vkCmdDispatch | trivial | 10.94 ± 5.44 | groups of 64: 2.941 ± 0.691 | 4 | 33% |
| cpu_record | vkCmdDispatch | trivial | 15.64 ± 0.0407 | groups of 64: 0.0007765 ± 8.01e-06 | 4 | 0% |
| gpu | vkCmdSetScissor | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values [trivial dynamic] | 4.25 ± 0 | | 1 | |
| gpu | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 1128 ± 62.3 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; barrier; copy B 4KiB; barrier | 196.4 ± 12.2 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | -0.01 ± 0.0118 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values [trivial dynamic] | 2.88 ± 1.85 | | 1 | |
| gpu | vkCmdBlitImage | rgba32f, linear | 5.359e+05 | dst pixels: 0.321 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba32f, linear | 1108 | dst pixels: -0.000304 | 2 | 0% |
| gpu | vkCmdDraw | medium, blend off, depth off | 12.14 ± 3.37 | vertices: 0.4684 ± 0.0603; pixels: 0.281 ± 0.0438 | 8 | 46% |
| cpu_record | vkCmdDraw | medium, blend off, depth off | 17.86 ± 3.12 | vertices: 2.477e-05 ± 9.29e-06; pixels: 1.413e-05 ± 9.64e-06 | 8 | 42% |
| gpu | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindVertexBuffers | 1 binding, alternate buffers [trivial] | 9.79 ± 5.49 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image barriers | 282.2 ± 90 | image barriers: 84.81 ± 42.1 | 3 | 12% |
| cpu_record | vkCmdPipelineBarrier2 | image barriers | 64.77 ± 0.758 | image barriers: 51.67 ± 0.404 | 3 | 0% |
| gpu | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 557.1 ± 7.81 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1 groups of 64; barrier compute->compute [medium] | 91.19 ± 32 | | 1 | |
| gpu | pair clear+draw | pass(load op clear), no draw [trivial] | 2.815e+04 ± 2.34e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear), no draw [trivial] | 890.5 ± 26.4 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 105.1 ± 0.0532 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on, +draw(3, 1px) [trivial] | 68.48 ± 24.2 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 142.6 ± 0.478 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | reset, transfer->transfer, sync1 | 20.61 ± 6.38 | | 1 | |
| gpu | vkCmdBlitImage | rgba8, linear | 6.046e+04 | dst pixels: 0.08319 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba8, linear | 977.9 | dst pixels: -0.0001029 | 2 | 0% |
| gpu | vkCmdBeginRendering+End | dontcare/store | 26.46 ± 2.29 | color attachments: 44.61 ± 1.2 | 4 | 2% |
| cpu_record | vkCmdBeginRendering+End | dontcare/store | 46.86 ± 36.4 | color attachments: 19.96 ± 16.5 | 4 | 35% |
| gpu | vkCmdBeginRenderPass+End | load/dontcare | 10.59 | color attachments: 48.58 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | load/dontcare | 33.32 | color attachments: 15.95 | 2 | 0% |
| gpu | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 738.6 ± 136 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory color-attachment->fragment, sync1 | 84.91 ± 35.5 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 104.8 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->general, sync2 | 126.1 ± 39.6 | | 1 | |
| gpu | vkCmdDispatch | medium | 6.282 ± 0.0979 | groups of 64: 8.505 ± 0.031 | 4 | 1% |
| cpu_record | vkCmdDispatch | medium | 17.08 ± 2.84 | groups of 64: 0.0006502 ± 0.000489 | 4 | 36% |
| gpu | vkCmdCopyBufferToImage | rgba8, src device-local | 76.05 ± 22.4 | bytes: 0.04334 ± 0.00753 | 6 | 41% |
| cpu_record | vkCmdCopyBufferToImage | rgba8, src device-local | 159.9 ± 20.3 | bytes: 5.798e-06 ± 2.25e-06 | 6 | 39% |
| gpu | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 2.534e+05 ± 1.03e+04 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; copy B 4MiB; barrier | 276.7 ± 8.32 | | 1 | |
| gpu | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 1.678e+04 ± 1.62e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; copy B 256KiB; barrier | 267.6 ± 7.76 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values [trivial dynamic] | 3.08 ± 1.64 | | 1 | |
| gpu | vkCmdBeginRendering+End | clear/store | 1936 ± 1e+03 | color attachments: 2.671e+04 ± 583 | 4 | 2% |
| cpu_record | vkCmdBeginRendering+End | clear/store | 518.7 ± 102 | color attachments: 302.5 ± 47.2 | 4 | 8% |
| gpu | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetDepthCompareOp | alternate values [trivial dynamic] | 3.25 ± 1.74 | | 1 | |
| gpu | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 13.54 ± 0 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 3 vertices, 1px [trivial, blend off, depth off] | 17.05 ± 9.77 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 633 ± 102 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 16 groups of 64; barrier compute->compute [medium] | 127.8 ± 48.8 | | 1 | |
| gpu | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 1157 ± 17.9 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; barrier t->t; barrier color->fragment (two calls) | 167.2 ± 70.7 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | 1px | 2.434 ± 0.525 | draws: 26.32 ± 0.257 | 4 | 2% |
| cpu_record | vkCmdDrawIndexedIndirect | 1px | 18.12 ± 0.71 | draws: 0.0326 ± 0.0228 | 4 | 6% |
| gpu | pair barrier+barrier | copy 64B; one barrier with both (merged) | 1016 ± 14.9 | | 1 | |
| cpu_record | pair barrier+barrier | copy 64B; one barrier with both (merged) | 124.9 ± 40.3 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 87.22 ± 0.148 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 256B transfer->transfer, sync1 | 116.4 ± 31 | | 1 | |
| gpu | vkCmdBeginRenderPass+End | dontcare/dontcare | 22.63 | color attachments: 46.02 | 2 | 0% |
| cpu_record | vkCmdBeginRenderPass+End | dontcare/dontcare | 32.66 | color attachments: 16.19 | 2 | 0% |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 762.4 ± 22.4 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set+wait+reset, transfer->transfer, sync2 | 220.9 ± 70.9 | | 1 | |
| gpu | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 718.5 ± 15 | | 1 | |
| cpu_record | reorder copies | copy A 4KiB; copy B 4KiB; barrier | 100.2 ± 1.88 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 87.17 ± 120 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->transfer, sync1 | 91.87 ± 38.5 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 67.74 ± 6.48 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium, +dispatch(1) [trivial|medium] | 44.76 ± 22.2 | | 1 | |
| gpu | vkCmdBlitImage | rgba8->rgba16f, linear | 1.903e+05 ± 2.11e+04 | | 1 | |
| cpu_record | vkCmdBlitImage | rgba8->rgba16f, linear | 771.7 ± 2.6 | | 1 | |
| gpu | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 105.1 ± 0.207 | | 1 | |
| cpu_record | vkCmdSetDepthTestEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 125.6 ± 8.3 | | 1 | |
| gpu | vkCmdDrawIndexedIndirect | half the target | 100.5 ± 223 | draws: 2.993e+04 ± 115 | 4 | 1% |
| cpu_record | vkCmdDrawIndexedIndirect | half the target | 16.81 ± 1.22 | draws: 2.209 ± 0.156 | 4 | 8% |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 11.11 ± 0.721 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on [trivial] | 22.97 ± 9.1 | | 1 | |
| gpu | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 2.575e+05 ± 1.96e+04 | | 1 | |
| cpu_record | reorder copies | copy A 4MiB; barrier; copy B 4MiB; barrier | 395.2 ± 35.8 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory all->all, sync1 | 782.4 ± 22.7 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory all->all, sync1 | 88.2 ± 0.691 | | 1 | |
| gpu | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 149.6 ± 0.0354 | | 1 | |
| cpu_record | vkCmdDispatchIndirect | 64 groups of 64 [trivial] | 15.04 ± 0.0413 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 5.89 ± 0.0177 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state depth off<->on [trivial] | 22.78 ± 0.0473 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 4.58 ± 0.0236 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values [trivial dynamic] | 8.73 ± 1.65 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 397.5 ± 0.727 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 1024 d32 depth-attachment<->shader-read, sync2 | 105.5 ± 0.0709 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 13.81 ± 0.159 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again, +draw(3, 1px) [trivial] | 63.81 ± 19 | | 1 | |
| gpu | vkCmdClearAttachments | depth, in pass | 2.045e+04 ± 874 | | 1 | |
| cpu_record | vkCmdClearAttachments | depth, in pass | 769.3 ± 180 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 68.25 ± 1.42 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again, +dispatch(1) [trivial] | 44.41 ± 21.7 | | 1 | |
| gpu | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 8872 ± 496 | | 1 | |
| cpu_record | pair barrier+barrier | copy 256KiB; barrier t->t; barrier color->fragment (two calls) | 376.4 ± 105 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 86.84 ± 0.0473 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | image 4096 rgba8 transfer-dst<->transfer-src, sync2 | 134.3 ± 46.2 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 86.92 ± 0.248 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->transfer, sync2 | 100.8 ± 37.5 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 13.54 ± 0.1 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate, +draw(3, 1px) [trivial] | 30.05 ± 1.36 | | 1 | |
| gpu | vkCmdPipelineBarrier | execution only all->all, sync1 | 532.2 ± 0.449 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | execution only all->all, sync1 | 77.69 ± 0.786 | | 1 | |
| gpu | vkCmdPushConstants | +draw | 9.809 ± 6.07 | bytes: 0.1161 ± 0.106 | 3 | 25% |
| cpu_record | vkCmdPushConstants | +draw | 20.63 ± 3.93 | bytes: 0.3826 ± 0.0751 | 3 | 9% |
| gpu | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 6.996e+04 ± 1.52e+03 | | 1 | |
| cpu_record | vkCmdClearDepthStencilImage | depth d32 1024x1024 | 787.6 ± 246 | | 1 | |
| gpu | vkCmdSetViewport | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values [trivial dynamic] | 5.44 ± 0.23 | | 1 | |
| gpu | pair clear+draw | pass(dontcare) + draw [trivial] | 3.008e+04 ± 446 | | 1 | |
| cpu_record | pair clear+draw | pass(dontcare) + draw [trivial] | 163.6 ± 105 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 116.8 ± 5.29 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, load/store | 77.77 ± 0.88 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 161.2 ± 1.31 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->compute (same stage), sync1 | 70.12 ± 0.573 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, same pipeline again [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, same pipeline again [trivial] | 18.99 ± 0.0768 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values [trivial dynamic] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values [trivial dynamic] | 3.34 ± 1.92 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 1134 ± 56 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; one barrier with both (merged) | 124.2 ± 47 | | 1 | |
| gpu | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 14.32 ± 0 | | 1 | |
| cpu_record | vkCmdDispatch | 1 group, alone (the +dispatch baseline) [trivial] | 15.58 ± 0.142 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets [trivial] | 12.5 ± 6.27 | | 1 | |
| gpu | vkCmdClearAttachments | color, in pass | 743.5 | pixels: 0.02577 | 2 | 0% |
| cpu_record | vkCmdClearAttachments | color, in pass | 1012 | pixels: -0.0002636 | 2 | 0% |
| gpu | pair clear+draw | pass(load op clear) + draw [trivial] | 6.122e+04 ± 3.22e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load op clear) + draw [trivial] | 1108 ± 88.4 | | 1 | |
| gpu | reorder copies | copy A 64B; copy B 64B; barrier | 454.2 ± 118 | | 1 | |
| cpu_record | reorder copies | copy A 64B; copy B 64B; barrier | 137.2 ± 58.8 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 13.54 ± 0.0118 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets, +draw(3, 1px) [trivial] | 32.12 ± 9.29 | | 1 | |
| gpu | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 1.36e+05 ± 6e+03 | | 1 | |
| cpu_record | vkCmdDrawIndexed | 98304 vertices, half the target [trivial, blend off, depth off] | 31.57 ± 12.8 | | 1 | |
| gpu | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 5.996e+04 ± 2.05e+03 | | 1 | |
| cpu_record | pair clear+draw | clear-image + barriers + pass(load) + draw [trivial] | 889.7 ± 170 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 105 ± 0.295 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values, +draw(3, 1px) [trivial dynamic] | 24.07 ± 14 | | 1 | |
| gpu | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 1.045e+04 ± 27.3 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | only depth d32 1024, clear/store | 797 ± 202 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 530.3 ± 1.46 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | execution only all->all, sync2 | 79.24 ± 29.2 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 1274 ± 24.9 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 64 groups of 64; barrier compute->compute [medium] | 91.71 ± 45.4 | | 1 | |
| gpu | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | -0.01 ± 0.0118 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, switch trivial<->medium [trivial|medium] | 5.71 ± 0.23 | | 1 | |
| gpu | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 110.5 ± 2.52 | | 1 | |
| cpu_record | vkCmdSetColorBlendEnableEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 148.1 ± 37.8 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 207.2 ± 104 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->indirect+vertex-input, sync2 | 123.4 ± 36.1 | | 1 | |
| gpu | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 105.3 ± 0.0354 | | 1 | |
| cpu_record | vkCmdSetColorWriteMaskEXT | alternate values, +draw(3, 1px) [trivial dynamic] | 87.99 ± 45.8 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 726.8 ± 5.42 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory color-attachment->fragment, sync2 | 85.36 ± 30.5 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 102.1 ± 0.975 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch state blend off<->on, +draw(3, 1px) [trivial] | 204.4 ± 62 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 6.905e+04 ± 1.2e+03 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, clear/store, +draw(3, half the target) | 1884 ± 620 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 13.82 ± 0.00591 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets, +draw(3, 1px) [trivial] | 41.7 ± 22.5 | | 1 | |
| gpu | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 5.926e+04 ± 2.6e+03 | | 1 | |
| cpu_record | pair clear+draw | pass(load) + vkCmdClearAttachments + draw [trivial] | 792.7 ± 127 | | 1 | |
| gpu | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 105.1 ± 0.201 | | 1 | |
| cpu_record | vkCmdSetDepthWriteEnable | alternate values, +draw(3, 1px) [trivial dynamic] | 126 ± 0.632 | | 1 | |
| gpu | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 86.91 ± 0.372 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | buffer 64MiB transfer->compute, sync1 | 76.4 ± 30.5 | | 1 | |
| gpu | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdPushDescriptorSetKHR | 1 UBO, alternate offsets [trivial] | 21.78 ± 12.2 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 127.8 ± 105 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory transfer->transfer (same stage), sync2 | 117.1 ± 32.2 | | 1 | |
| gpu | vkCmdBlitImage | rgba16f, linear | 9.596e+04 | dst pixels: 0.235 | 2 | 0% |
| cpu_record | vkCmdBlitImage | rgba16f, linear | 759.4 | dst pixels: 3.986e-05 | 2 | 0% |
| gpu | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 1.24e+05 ± 1.95e+03 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; barrier t->t; barrier color->fragment (two calls) | 268.4 ± 116 | | 1 | |
| gpu | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindIndexBuffer | uint32, alternate offsets [trivial] | 5.15 ± 2.09 | | 1 | |
| gpu | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdSetDescriptorBufferOffsetsEXT | offsets only, alternate [trivial] | 21.09 ± 6.44 | | 1 | |
| gpu | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 1.134e+04 ± 23.2 | | 1 | |
| cpu_record | pair dispatch+barrier | dispatch 1024 groups of 64; barrier compute->compute [medium] | 91.49 ± 0.242 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 126.9 ± 2.85 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->fragment, sync1 | 66.03 ± 11.5 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 646.3 ± 86.8 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait+reset, transfer->transfer, sync1 | 100.7 ± 37.1 | | 1 | |
| gpu | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 13.54 ± 0.00591 | | 1 | |
| cpu_record | vkCmdDraw | 3 vertices, 1px, alone (the +draw baseline) [trivial dynamic] | 15.91 ± 8.22 | | 1 | |
| gpu | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 846 ± 22.4 | | 1 | |
| cpu_record | pair barrier+barrier | idle: barrier t->t; barrier color->fragment (two calls) | 148.7 ± 2.97 | | 1 | |
| gpu | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 105.2 ± 0.0266 | | 1 | |
| cpu_record | vkCmdSetBlendConstants | alternate values, +draw(3, 1px) [trivial dynamic] | 21.73 ± 0.585 | | 1 | |
| gpu | pair barrier+copy | copy 64B; barrier transfer->transfer | 405.6 ± 113 | | 1 | |
| cpu_record | pair barrier+copy | copy 64B; barrier transfer->transfer | 86.98 ± 44.6 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 86.84 ± 0.0827 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 256B transfer->transfer, sync2 | 74.83 ± 0.975 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 161.4 ± 0.207 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory compute->compute (same stage), sync2 | 70.59 ± 31.8 | | 1 | |
| gpu | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 1.635e+04 ± 1.06e+03 | | 1 | |
| cpu_record | reorder copies | copy A 256KiB; barrier; copy B 256KiB; barrier | 469.8 ± 125 | | 1 | |
| gpu | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 13.55 ± 0.165 | | 1 | |
| cpu_record | vkCmdBindDescriptorBuffersEXT+Offsets | bind buffers + set offsets, +draw(3, 1px) [trivial] | 30.59 ± 14.3 | | 1 | |
| gpu | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 494 ± 0.856 | | 1 | |
| cpu_record | vkCmdSetEvent/vkCmdWaitEvents | set+wait, transfer->transfer, sync1 | 82.93 ± 0.656 | | 1 | |
| gpu | vkCmdSetDepthBias | alternate values [trivial dynamic] | 5.04 ± 0.0177 | | 1 | |
| cpu_record | vkCmdSetDepthBias | alternate values [trivial dynamic] | 11.3 ± 1.97 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 126.9 ± 1.16 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory transfer->transfer (same stage), sync1 | 65.91 ± 26.5 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 13.8 ± 0.159 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial] | 53.85 ± 14.5 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 86.76 ± 0.39 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | buffer 64MiB transfer->compute, sync2 | 75.07 ± 0.786 | | 1 | |
| gpu | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 1.154e+05 ± 1.17e+04 | | 1 | |
| cpu_record | pair barrier+copy | copy 4MiB; barrier transfer->transfer | 183.9 ± 82.9 | | 1 | |
| gpu | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 1.129e+05 ± 1.07e+04 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4MiB; one barrier with both (merged) | 204.6 ± 12.9 | | 1 | |
| gpu | vkCmdSetStencilReference | alternate values [trivial dynamic] | -0.01 ± 0.0118 | | 1 | |
| cpu_record | vkCmdSetStencilReference | alternate values [trivial dynamic] | 5.3 ± 1.62 | | 1 | |
| gpu | pair barrier+barrier | idle: one barrier with both (merged) | 709.3 ± 7.8 | | 1 | |
| cpu_record | pair barrier+barrier | idle: one barrier with both (merged) | 101.1 ± 1.02 | | 1 | |
| gpu | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 774.8 ± 32.1 | | 1 | |
| cpu_record | reorder copies | copy A 64B; barrier; copy B 64B; barrier | 180.5 ± 2.02 | | 1 | |
| gpu | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 1320 ± 16.4 | | 1 | |
| cpu_record | pair barrier+barrier | copy 4KiB; barrier t->t; barrier color->fragment (two calls) | 167.5 ± 55.9 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 3.729e+04 ± 116 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth d32 1024, clear/store | 1304 ± 7.54 | | 1 | |
| gpu | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 105 ± 0.154 | | 1 | |
| cpu_record | vkCmdSetScissor | alternate values, +draw(3, 1px) [trivial dynamic] | 32.21 ± 0.413 | | 1 | |
| gpu | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | compute, 1 set, alternate [trivial] | 6.52 ± 3.43 | | 1 | |
| gpu | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 113.4 ± 0.532 | | 1 | |
| cpu_record | vkCmdSetViewport | alternate values, +draw(3, 1px) [trivial dynamic] | 49.01 ± 26.8 | | 1 | |
| gpu | vkCmdBindPipeline | compute, same pipeline again [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | compute, same pipeline again [trivial] | 3.08 ± 0.0177 | | 1 | |
| gpu | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 401.6 ± 1.33 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | image 1024 rgba8 color-attachment<->shader-read, sync1 | 135.6 ± 51.7 | | 1 | |
| gpu | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 267.1 ± 0.815 | | 1 | |
| cpu_record | vkCmdSetEvent2/vkCmdWaitEvents2 | set, transfer->transfer, sync2 | 65.86 ± 0.425 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 2.97e+04 ± 526 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, dontcare/store, +draw(3, half the target) | 165.2 ± 27 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 212.5 ± 34.8 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium] | 147.7 ± 30.9 | | 1 | |
| gpu | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindPipeline | graphics, switch shaders trivial<->medium [trivial|medium] | 38.7 ± 2.62 | | 1 | |
| gpu | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | -0.01 ± 0 | | 1 | |
| cpu_record | vkCmdBindDescriptorSets | 1 set, one dynamic UBO offset, alternate offsets [trivial] | 18.27 ± 5.55 | | 1 | |
| gpu | vkCmdPipelineBarrier2 | memory all->all, sync2 | 784.3 ± 10.3 | | 1 | |
| cpu_record | vkCmdPipelineBarrier2 | memory all->all, sync2 | 85.97 ± 1.94 | | 1 | |
| gpu | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 104.7 ± 0.0118 | | 1 | |
| cpu_record | vkCmdSetCullMode | alternate values, +draw(3, 1px) [trivial dynamic] | 29.24 ± 0.378 | | 1 | |
| gpu | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 203 ± 2.43 | | 1 | |
| cpu_record | vkCmdPipelineBarrier | memory compute->indirect+vertex-input, sync1 | 70.13 ± 0.396 | | 1 | |
| gpu | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 2.972e+04 ± 419 | | 1 | |
| cpu_record | vkCmdBeginRendering+End | 1 color rgba8 + depth, load/store, +draw(3, half the target) | 139.7 ± 11 | | 1 | |
| gpu | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 105 ± 0.656 | | 1 | |
| cpu_record | vkCmdSetFrontFace | alternate values, +draw(3, 1px) [trivial dynamic] | 53.88 ± 15.4 | | 1 | |
| cpu | vkQueueSubmit | empty | 8211 ± 633 | command buffers: 96.79 ± 30.5 | 7 | 20% |
| cpu | vkQueueSubmit | fill64 | 6461 ± 223 | command buffers: 76.97 ± 11.2 | 7 | 8% |
| cpu | vkQueueSubmit2 | empty | 7829 ± 402 | command buffers: 92.06 ± 19.5 | 7 | 13% |
| cpu | vkQueueSubmit2 | fill64 | 6968 ± 304 | command buffers: 68.7 ± 14.6 | 7 | 10% |
| cpu | vkQueueSubmit2 | 1 command buffer empty, timeline signal | 7462 ± 4.42e+03 | | 1 | |
| cpu | vkWaitForFences | signaled fence | 240.8 ± 40.5 | | 1 | |
| cpu | vkGetFenceStatus | signaled fence | 183.9 ± 17.7 | | 1 | |
| cpu | vkResetFences | unsignaled fence | 236.7 ± 30.4 | | 1 | |
| cpu | vkGetSemaphoreCounterValue | timeline | 3.5 ± 1.12 | | 1 | |
| cpu | vkWaitSemaphores | value reached | 1496 ± 330 | | 1 | |
| cpu | vkSignalSemaphore | host signal | 588.5 ± 127 | | 1 | |
| cpu | vkWaitForFences | submit+wait round trip | 4.914e+04 ± 1.47e+04 | | 1 | |
| cpu | vkWaitSemaphores | submit+wait round trip | 4.902e+04 ± 1.5e+04 | | 1 | |
| cpu | vkQueueWaitIdle | submit+wait round trip | 4.376e+04 ± 5.93e+03 | | 1 | |
