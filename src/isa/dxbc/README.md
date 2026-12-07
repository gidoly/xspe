# src/isa/dxbc: DirectX Bytecode (skeleton)

This directory reserves the `src/isa/dxbc` ISA slot for DirectX Bytecode
(DXBC, Shader Model 4.0 / 5.0 / 5.1) alongside `src/isa/dxil` (DXIL /
Shader Model 6.x) and `src/isa/dx12` (the Direct3D 12 host API ISA).

No `files.cmake` is present yet; it will be populated when DXBC container
parsing, instruction encodings, and shader semantics are described.
