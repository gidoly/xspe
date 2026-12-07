/* dxilval.c - validate a DXBC+DXIL container using Windows dxil.dll IDxcValidator.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef HRESULT (__stdcall *DxcCreateInstanceProc)(const GUID *rclsid, const GUID *riid, void **ppv);

static const GUID CLSID_DxcValidator = {
    0x8ca3e215, 0xf728, 0x4cf3, {0x8c, 0xdd, 0x88, 0xaf, 0x91, 0x75, 0x87, 0xa1}
};
static const GUID IID_IDxcValidator = {
    0xA6E82BD2, 0x1FD7, 0x4826, {0x98, 0x11, 0x28, 0x57, 0xE7, 0x97, 0xF4, 0x9A}
};
static const GUID IID_IDxcBlob = {
    0x8BA5FB08, 0x5195, 0x40e2, {0xAC, 0x58, 0x0D, 0x98, 0x9C, 0x3A, 0x01, 0x02}
};

typedef struct DxilBlob DxilBlob;
typedef struct DxilBlobVtbl {
    HRESULT (__stdcall *QueryInterface)(DxilBlob *self, const GUID *riid, void **ppv);
    ULONG (__stdcall *AddRef)(DxilBlob *self);
    ULONG (__stdcall *Release)(DxilBlob *self);
    void *(__stdcall *GetBufferPointer)(DxilBlob *self);
    SIZE_T (__stdcall *GetBufferSize)(DxilBlob *self);
} DxilBlobVtbl;
struct DxilBlob {
    DxilBlobVtbl *vtbl;
    void *data;
    SIZE_T size;
};

static HRESULT __stdcall blob_qi(DxilBlob *self, const GUID *riid, void **ppv) {
    if (memcmp(riid, &IID_IDxcBlob, sizeof(GUID)) == 0) {
        *ppv = self;
        return S_OK;
    }
    *ppv = NULL;
    return E_NOINTERFACE;
}
static ULONG __stdcall blob_addref(DxilBlob *self) { (void)self; return 1; }
static ULONG __stdcall blob_release(DxilBlob *self) { (void)self; return 1; }
static void *__stdcall blob_ptr(DxilBlob *self) { return self->data; }
static SIZE_T __stdcall blob_sz(DxilBlob *self) { return self->size; }
static DxilBlobVtbl blob_vtbl = { blob_qi, blob_addref, blob_release, blob_ptr, blob_sz };

typedef struct IDxcOperationResult IDxcOperationResult;
typedef struct IDxcOperationResultVtbl {
    HRESULT (__stdcall *QueryInterface)(IDxcOperationResult *self, const GUID *riid, void **ppv);
    ULONG (__stdcall *AddRef)(IDxcOperationResult *self);
    ULONG (__stdcall *Release)(IDxcOperationResult *self);
    HRESULT (__stdcall *GetStatus)(IDxcOperationResult *self, HRESULT *pStatus);
    HRESULT (__stdcall *GetResult)(IDxcOperationResult *self, void **ppResult);
    HRESULT (__stdcall *GetErrorBuffer)(IDxcOperationResult *self, void **ppErrors);
} IDxcOperationResultVtbl;
struct IDxcOperationResult { IDxcOperationResultVtbl *vtbl; };

typedef struct IDxcValidator IDxcValidator;
typedef struct IDxcValidatorVtbl {
    HRESULT (__stdcall *QueryInterface)(IDxcValidator *self, const GUID *riid, void **ppv);
    ULONG (__stdcall *AddRef)(IDxcValidator *self);
    ULONG (__stdcall *Release)(IDxcValidator *self);
    HRESULT (__stdcall *Validate)(IDxcValidator *self, void *pShader, UINT32 Flags, IDxcOperationResult **ppResult);
} IDxcValidatorVtbl;
struct IDxcValidator { IDxcValidatorVtbl *vtbl; };

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: dxilval <dxil.dll> <shader.dxo>\n");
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
    DxcCreateInstanceProc create = (DxcCreateInstanceProc)GetProcAddress(dll, "DxcCreateInstance");
    if (!create) { free(buf); return 2; }

    IDxcValidator *val = NULL;
    HRESULT hr = create(&CLSID_DxcValidator, &IID_IDxcValidator, (void **)&val);
    if (FAILED(hr) || !val) {
        fprintf(stderr, "DxcCreateInstance failed: 0x%lx\n", (unsigned long)hr);
        free(buf);
        return 2;
    }

    DxilBlob blob = { &blob_vtbl, buf, (SIZE_T)sz };
    IDxcOperationResult *res = NULL;
    hr = val->vtbl->Validate(val, &blob, 1 /* DxcValidatorFlags_InPlaceEdit */, &res);
    HRESULT status = E_FAIL;
    if (res) {
        res->vtbl->GetStatus(res, &status);
        if (FAILED(status)) {
            DxilBlob *err = NULL;
            if (SUCCEEDED(res->vtbl->GetErrorBuffer(res, (void **)&err)) && err) {
                fprintf(stderr, "DXIL validation error (0x%lx): %.*s\n",
                        (unsigned long)status,
                        (int)err->vtbl->GetBufferSize(err),
                        (char *)err->vtbl->GetBufferPointer(err));
                err->vtbl->Release(err);
            }
        }
        res->vtbl->Release(res);
    }
    val->vtbl->Release(val);
    free(buf);
    return SUCCEEDED(status) ? 0 : 1;
}
