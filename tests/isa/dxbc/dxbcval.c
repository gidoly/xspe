/* dxbcval.c - validate a DXBC SM 5.0/5.1 container using Windows d3dcompiler_47.dll (D3DDisassemble).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct D3DBlob D3DBlob;
typedef struct D3DBlobVtbl {
    HRESULT (__stdcall *QueryInterface)(D3DBlob *self, const GUID *riid, void **ppv);
    ULONG   (__stdcall *AddRef)(D3DBlob *self);
    ULONG   (__stdcall *Release)(D3DBlob *self);
    void   *(__stdcall *GetBufferPointer)(D3DBlob *self);
    SIZE_T  (__stdcall *GetBufferSize)(D3DBlob *self);
} D3DBlobVtbl;
struct D3DBlob { D3DBlobVtbl *vtbl; };

typedef HRESULT (__stdcall *D3DDisassembleProc)(
    LPCVOID pSrcData, SIZE_T SrcDataSize, UINT Flags, LPCSTR szComments, D3DBlob **ppDisassembly);

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: dxbcval <d3dcompiler_47.dll> <shader.dxbc>\n");
        return 2;
    }
    FILE *f = fopen(argv[2], "rb");
    if (!f) { perror(argv[2]); return 2; }
    if (fseek(f, 0, SEEK_END) != 0) { fclose(f); return 2; }
    long sz = ftell(f);
    if (sz <= 0 || fseek(f, 0, SEEK_SET) != 0) { fclose(f); return 2; }
    void *buf = malloc((size_t)sz);
    if (!buf || fread(buf, 1, (size_t)sz, f) != (size_t)sz) {
        fclose(f); free(buf); return 2;
    }
    fclose(f);

    HMODULE dll = LoadLibraryA(argv[1]);
    if (!dll) {
        fprintf(stderr, "LoadLibrary(%s) failed: %lu\n", argv[1], GetLastError());
        free(buf);
        return 2;
    }
    D3DDisassembleProc disasm = (D3DDisassembleProc)GetProcAddress(dll, "D3DDisassemble");
    if (!disasm) {
        fprintf(stderr, "GetProcAddress(D3DDisassemble) failed: %lu\n", GetLastError());
        free(buf);
        return 2;
    }

    D3DBlob *blob = NULL;
    HRESULT hr = disasm(buf, (SIZE_T)sz, 0, NULL, &blob);
    if (FAILED(hr) || !blob) {
        fprintf(stderr, "D3DDisassemble rejected DXBC container: 0x%lx\n", (unsigned long)hr);
        free(buf);
        return 1;
    }
    const char *text = (const char *)blob->vtbl->GetBufferPointer(blob);
    SIZE_T tlen = blob->vtbl->GetBufferSize(blob);
    if (!text || tlen == 0 || !strstr(text, "ret")) {
        fprintf(stderr, "D3DDisassemble returned unexpected disassembly (len=%zu)\n", (size_t)tlen);
        blob->vtbl->Release(blob);
        free(buf);
        return 1;
    }
    blob->vtbl->Release(blob);
    free(buf);
    return 0;
}
