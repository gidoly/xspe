/* d3d12run.c - validate/sign DXIL compute containers and run them on D3D12 hardware.
 * SPDX-License-Identifier: GPL-3.0-or-later */

#define COBJMACROS
#define INITGUID
#include <windows.h>
#include <d3d12.h>
#include <dxgi1_4.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define GDT_WORDS 32768u
#define GDT_BYTES (GDT_WORDS * 4u)
#define CBV_BYTES 256u

typedef HRESULT (__stdcall *DxcCreateInstanceProc)(const GUID *rclsid, const GUID *riid, void **ppv);
typedef HRESULT (WINAPI *PFN_CreateDXGIFactory1)(REFIID riid, void **ppFactory);
typedef HRESULT (WINAPI *PFN_D3D12CreateDevice)(IUnknown *pAdapter, D3D_FEATURE_LEVEL MinFL,
                                                REFIID riid, void **ppDevice);
typedef HRESULT (WINAPI *PFN_D3D12SerializeRootSignature)(const D3D12_ROOT_SIGNATURE_DESC *pRootSignature,
                                                          D3D_ROOT_SIGNATURE_VERSION Version,
                                                          ID3DBlob **ppBlob, ID3DBlob **ppErrorBlob);

static const GUID kCLSID_DxcValidator = {
    0x8ca3e215, 0xf728, 0x4cf3, {0x8c, 0xdd, 0x88, 0xaf, 0x91, 0x75, 0x87, 0xa1}
};
static const GUID kIID_IDxcValidator = {
    0xA6E82BD2, 0x1FD7, 0x4826, {0x98, 0x11, 0x28, 0x57, 0xE7, 0x97, 0xF4, 0x9A}
};
static const GUID kIID_IDxcBlob = {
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
    if (memcmp(riid, &kIID_IDxcBlob, sizeof(GUID)) == 0) {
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
static DxilBlobVtbl kBlobVtbl = { blob_qi, blob_addref, blob_release, blob_ptr, blob_sz };

typedef struct IDxcOpResult IDxcOpResult;
typedef struct IDxcOpResultVtbl {
    HRESULT (__stdcall *QueryInterface)(IDxcOpResult *self, const GUID *riid, void **ppv);
    ULONG (__stdcall *AddRef)(IDxcOpResult *self);
    ULONG (__stdcall *Release)(IDxcOpResult *self);
    HRESULT (__stdcall *GetStatus)(IDxcOpResult *self, HRESULT *pStatus);
    HRESULT (__stdcall *GetResult)(IDxcOpResult *self, void **ppResult);
    HRESULT (__stdcall *GetErrorBuffer)(IDxcOpResult *self, void **ppErrors);
} IDxcOpResultVtbl;
struct IDxcOpResult { IDxcOpResultVtbl *vtbl; };

typedef struct IDxcVal IDxcVal;
typedef struct IDxcValVtbl {
    HRESULT (__stdcall *QueryInterface)(IDxcVal *self, const GUID *riid, void **ppv);
    ULONG (__stdcall *AddRef)(IDxcVal *self);
    ULONG (__stdcall *Release)(IDxcVal *self);
    HRESULT (__stdcall *Validate)(IDxcVal *self, void *pShader, UINT32 Flags, IDxcOpResult **ppResult);
} IDxcValVtbl;
struct IDxcVal { IDxcValVtbl *vtbl; };

static void *read_all(const char *path, size_t *out_sz) {
    FILE *f = fopen(path, "rb");
    if (!f) { perror(path); return NULL; }
    if (fseek(f, 0, SEEK_END) != 0) { fclose(f); return NULL; }
    long sz = ftell(f);
    if (sz < 0 || fseek(f, 0, SEEK_SET) != 0) { fclose(f); return NULL; }
    void *buf = malloc((size_t)(sz > 0 ? sz : 1));
    if (!buf || (sz > 0 && fread(buf, 1, (size_t)sz, f) != (size_t)sz)) {
        fclose(f);
        free(buf);
        return NULL;
    }
    fclose(f);
    *out_sz = (size_t)sz;
    return buf;
}

static ID3D12Resource *create_buffer(ID3D12Device *dev, D3D12_HEAP_TYPE heap_type, UINT64 size,
                                     D3D12_RESOURCE_FLAGS flags, D3D12_RESOURCE_STATES init_state) {
    D3D12_HEAP_PROPERTIES hp;
    memset(&hp, 0, sizeof(hp));
    hp.Type = heap_type;

    D3D12_RESOURCE_DESC rd;
    memset(&rd, 0, sizeof(rd));
    rd.Dimension = D3D12_RESOURCE_DIMENSION_BUFFER;
    rd.Width = size;
    rd.Height = 1;
    rd.DepthOrArraySize = 1;
    rd.MipLevels = 1;
    rd.Format = DXGI_FORMAT_UNKNOWN;
    rd.SampleDesc.Count = 1;
    rd.Layout = D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
    rd.Flags = flags;

    ID3D12Resource *res = NULL;
    HRESULT hr = ID3D12Device_CreateCommittedResource(dev, &hp, D3D12_HEAP_FLAG_NONE,
                                                      &rd, init_state, NULL,
                                                      &IID_ID3D12Resource, (void **)&res);
    if (FAILED(hr)) {
        fprintf(stderr, "CreateCommittedResource(heap=%d, size=%llu) failed: 0x%lx\n",
                (int)heap_type, (unsigned long long)size, (unsigned long)hr);
        return NULL;
    }
    return res;
}

static void add_trans(D3D12_RESOURCE_BARRIER *b, ID3D12Resource *r,
                      D3D12_RESOURCE_STATES before, D3D12_RESOURCE_STATES after) {
    memset(b, 0, sizeof(*b));
    b->Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
    b->Transition.pResource = r;
    b->Transition.StateBefore = before;
    b->Transition.StateAfter = after;
    b->Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
}

static int sign_dxil(IDxcVal *val, void *buf, size_t sz, const char *name) {
    DxilBlob blob = { &kBlobVtbl, buf, (SIZE_T)sz };
    IDxcOpResult *res = NULL;
    HRESULT hr = val->vtbl->Validate(val, &blob, 1 /* DxcValidatorFlags_InPlaceEdit */, &res);
    HRESULT status = E_FAIL;
    if (res) {
        res->vtbl->GetStatus(res, &status);
        if (FAILED(status)) {
            DxilBlob *err = NULL;
            if (SUCCEEDED(res->vtbl->GetErrorBuffer(res, (void **)&err)) && err) {
                fprintf(stderr, "%s: DXIL validation error (0x%lx): %.*s\n", name,
                        (unsigned long)status,
                        (int)err->vtbl->GetBufferSize(err),
                        (char *)err->vtbl->GetBufferPointer(err));
                err->vtbl->Release(err);
            } else {
                fprintf(stderr, "%s: DXIL validation failed: 0x%lx\n", name, (unsigned long)status);
            }
        }
        res->vtbl->Release(res);
    } else {
        fprintf(stderr, "%s: IDxcValidator::Validate returned NULL result (hr=0x%lx)\n",
                name, (unsigned long)hr);
    }
    return SUCCEEDED(hr) && SUCCEEDED(status);
}

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: d3d12run <dxil.dll> <dir>\n");
        return 2;
    }
    const char *dxil_path = argv[1];
    const char *dir = argv[2];

    HMODULE h_d3d12 = LoadLibraryA("d3d12.dll");
    HMODULE h_dxgi = LoadLibraryA("dxgi.dll");
    HMODULE h_dxil = LoadLibraryA(dxil_path);
    if (!h_d3d12 || !h_dxgi || !h_dxil) {
        printf("SKIP: d3d12/dxgi/dxil.dll unavailable\n");
        return 0;
    }
    PFN_CreateDXGIFactory1 pCreateDXGIFactory1 =
        (PFN_CreateDXGIFactory1)GetProcAddress(h_dxgi, "CreateDXGIFactory1");
    PFN_D3D12CreateDevice pD3D12CreateDevice =
        (PFN_D3D12CreateDevice)GetProcAddress(h_d3d12, "D3D12CreateDevice");
    PFN_D3D12SerializeRootSignature pSerializeRS =
        (PFN_D3D12SerializeRootSignature)GetProcAddress(h_d3d12, "D3D12SerializeRootSignature");
    DxcCreateInstanceProc pDxcCreateInstance =
        (DxcCreateInstanceProc)GetProcAddress(h_dxil, "DxcCreateInstance");
    if (!pCreateDXGIFactory1 || !pD3D12CreateDevice || !pSerializeRS || !pDxcCreateInstance) {
        printf("SKIP: missing D3D12/DXIL entry points\n");
        return 0;
    }

    IDxcVal *val = NULL;
    HRESULT hr = pDxcCreateInstance(&kCLSID_DxcValidator, &kIID_IDxcValidator, (void **)&val);
    if (FAILED(hr) || !val) {
        fprintf(stderr, "DxcCreateInstance(DxcValidator) failed: 0x%lx\n", (unsigned long)hr);
        return 2;
    }

    IDXGIFactory1 *factory = NULL;
    if (FAILED(pCreateDXGIFactory1(&IID_IDXGIFactory1, (void **)&factory)) || !factory) {
        printf("SKIP: no DXGI factory\n");
        return 0;
    }

    IDXGIAdapter1 *adapter = NULL;
    ID3D12Device *device = NULL;
    DXGI_ADAPTER_DESC1 chosen_desc;
    memset(&chosen_desc, 0, sizeof(chosen_desc));
    for (UINT pass = 0; pass < 2 && !device; pass++) {
        for (UINT i = 0;; i++) {
            IDXGIAdapter1 *a = NULL;
            if (FAILED(IDXGIFactory1_EnumAdapters1(factory, i, &a))) break;
            DXGI_ADAPTER_DESC1 desc;
            IDXGIAdapter1_GetDesc1(a, &desc);
            int is_sw = (desc.Flags & DXGI_ADAPTER_FLAG_SOFTWARE) != 0;
            if ((pass == 0 && !is_sw) || (pass == 1 && is_sw)) {
                if (SUCCEEDED(pD3D12CreateDevice((IUnknown *)a, D3D_FEATURE_LEVEL_11_0,
                                                 &IID_ID3D12Device, (void **)&device))) {
                    adapter = a;
                    chosen_desc = desc;
                    break;
                }
            }
            IDXGIAdapter1_Release(a);
        }
    }
    if (!device) {
        printf("SKIP: no D3D12 device\n");
        return 0;
    }

    char adapter_name[256];
    WideCharToMultiByte(CP_UTF8, 0, chosen_desc.Description, -1, adapter_name, sizeof(adapter_name), NULL, NULL);
    printf("d3d12run: adapter %s\n", adapter_name);

    D3D12_COMMAND_QUEUE_DESC qd;
    memset(&qd, 0, sizeof(qd));
    qd.Type = D3D12_COMMAND_LIST_TYPE_DIRECT;
    ID3D12CommandQueue *queue = NULL;
    if (FAILED(ID3D12Device_CreateCommandQueue(device, &qd, &IID_ID3D12CommandQueue, (void **)&queue))) return 2;

    ID3D12CommandAllocator *alloc = NULL;
    if (FAILED(ID3D12Device_CreateCommandAllocator(device, D3D12_COMMAND_LIST_TYPE_DIRECT,
                                                   &IID_ID3D12CommandAllocator, (void **)&alloc))) return 2;

    ID3D12GraphicsCommandList *cl = NULL;
    if (FAILED(ID3D12Device_CreateCommandList(device, 0, D3D12_COMMAND_LIST_TYPE_DIRECT,
                                              alloc, NULL, &IID_ID3D12GraphicsCommandList, (void **)&cl))) return 2;
    ID3D12GraphicsCommandList_Close(cl);

    ID3D12Fence *fence = NULL;
    if (FAILED(ID3D12Device_CreateFence(device, 0, D3D12_FENCE_FLAG_NONE, &IID_ID3D12Fence, (void **)&fence))) return 2;
    HANDLE ev = CreateEventA(NULL, FALSE, FALSE, NULL);
    if (!ev) return 2;
    UINT64 fence_val = 0;

    D3D12_ROOT_PARAMETER rparams[2];
    memset(rparams, 0, sizeof(rparams));
    rparams[0].ParameterType = D3D12_ROOT_PARAMETER_TYPE_CBV;
    rparams[0].Descriptor.ShaderRegister = 0;
    rparams[0].Descriptor.RegisterSpace = 0;
    rparams[0].ShaderVisibility = D3D12_SHADER_VISIBILITY_ALL;
    rparams[1].ParameterType = D3D12_ROOT_PARAMETER_TYPE_UAV;
    rparams[1].Descriptor.ShaderRegister = 0;
    rparams[1].Descriptor.RegisterSpace = 0;
    rparams[1].ShaderVisibility = D3D12_SHADER_VISIBILITY_ALL;

    D3D12_ROOT_SIGNATURE_DESC rsd;
    memset(&rsd, 0, sizeof(rsd));
    rsd.NumParameters = 2;
    rsd.pParameters = rparams;
    rsd.Flags = D3D12_ROOT_SIGNATURE_FLAG_NONE;

    ID3DBlob *rs_blob = NULL, *rs_err = NULL;
    hr = pSerializeRS(&rsd, D3D_ROOT_SIGNATURE_VERSION_1_0, &rs_blob, &rs_err);
    if (FAILED(hr) || !rs_blob) {
        if (rs_err) {
            fprintf(stderr, "SerializeRootSignature: %s\n", (char *)rs_err->lpVtbl->GetBufferPointer(rs_err));
            rs_err->lpVtbl->Release(rs_err);
        }
        return 2;
    }
    ID3D12RootSignature *rs = NULL;
    hr = ID3D12Device_CreateRootSignature(device, 0,
                                          rs_blob->lpVtbl->GetBufferPointer(rs_blob),
                                          rs_blob->lpVtbl->GetBufferSize(rs_blob),
                                          &IID_ID3D12RootSignature, (void **)&rs);
    rs_blob->lpVtbl->Release(rs_blob);
    if (FAILED(hr) || !rs) { fprintf(stderr, "CreateRootSignature failed: 0x%lx\n", (unsigned long)hr); return 2; }

    ID3D12Resource *cbv_buf = create_buffer(device, D3D12_HEAP_TYPE_UPLOAD, CBV_BYTES,
                                            D3D12_RESOURCE_FLAG_NONE, D3D12_RESOURCE_STATE_GENERIC_READ);
    ID3D12Resource *uav_up = create_buffer(device, D3D12_HEAP_TYPE_UPLOAD, GDT_BYTES,
                                           D3D12_RESOURCE_FLAG_NONE, D3D12_RESOURCE_STATE_GENERIC_READ);
    ID3D12Resource *uav_gpu = create_buffer(device, D3D12_HEAP_TYPE_DEFAULT, GDT_BYTES,
                                            D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS, D3D12_RESOURCE_STATE_COMMON);
    ID3D12Resource *uav_rb = create_buffer(device, D3D12_HEAP_TYPE_READBACK, GDT_BYTES,
                                           D3D12_RESOURCE_FLAG_NONE, D3D12_RESOURCE_STATE_COPY_DEST);
    if (!cbv_buf || !uav_up || !uav_gpu || !uav_rb) return 2;

    char cases_path[1024];
    snprintf(cases_path, sizeof(cases_path), "%s/cases", dir);
    FILE *cf = fopen(cases_path, "r");
    if (!cf) { perror(cases_path); return 2; }

    D3D12_RESOURCE_STATES gpu_state = D3D12_RESOURCE_STATE_COMMON;
    unsigned n_cases = 0, n_failed = 0;
    char name[128];
    while (fgets(name, sizeof(name), cf)) {
        size_t len = strlen(name);
        while (len > 0 && (name[len - 1] == '\n' || name[len - 1] == '\r')) name[--len] = '\0';
        if (len == 0) continue;
        n_cases++;

        char p_dxo[1024], p_in[1024], p_cb0[1024], p_want[1024], p_sub[1024];
        snprintf(p_dxo, sizeof(p_dxo), "%s/%s.dxo", dir, name);
        snprintf(p_in, sizeof(p_in), "%s/%s.in", dir, name);
        snprintf(p_cb0, sizeof(p_cb0), "%s/%s.cb0", dir, name);
        snprintf(p_want, sizeof(p_want), "%s/%s.want", dir, name);
        snprintf(p_sub, sizeof(p_sub), "%s/%s.sub", dir, name);

        size_t sz_dxo = 0, sz_in = 0, sz_cb0 = 0, sz_want = 0, sz_sub = 0;
        void *dxo = read_all(p_dxo, &sz_dxo);
        void *in_data = read_all(p_in, &sz_in);
        void *cb0_data = read_all(p_cb0, &sz_cb0);
        uint32_t *want = (uint32_t *)read_all(p_want, &sz_want);
        uint8_t *sub = NULL;
        FILE *sf = fopen(p_sub, "rb");
        if (sf) {
            fclose(sf);
            sub = (uint8_t *)read_all(p_sub, &sz_sub);
            if (sub && sz_sub != GDT_WORDS) {
                fprintf(stderr, "%s: bad .sub size %zu\n", name, sz_sub);
                return 2;
            }
        }
        if (!dxo || !in_data || !cb0_data || !want ||
            sz_in != GDT_BYTES || sz_cb0 != 64u || sz_want != GDT_BYTES) {
            fprintf(stderr, "%s: bad input vector sizes (%zu, %zu, %zu)\n", name, sz_in, sz_cb0, sz_want);
            return 2;
        }
        if (!sign_dxil(val, dxo, sz_dxo, name)) return 1;

        D3D12_COMPUTE_PIPELINE_STATE_DESC pso_desc;
        memset(&pso_desc, 0, sizeof(pso_desc));
        pso_desc.pRootSignature = rs;
        pso_desc.CS.pShaderBytecode = dxo;
        pso_desc.CS.BytecodeLength = sz_dxo;
        ID3D12PipelineState *pso = NULL;
        hr = ID3D12Device_CreateComputePipelineState(device, &pso_desc, &IID_ID3D12PipelineState, (void **)&pso);
        if (FAILED(hr) || !pso) {
            fprintf(stderr, "%s: CreateComputePipelineState failed: 0x%lx\n", name, (unsigned long)hr);
            return 1;
        }

        void *mapped = NULL;
        D3D12_RANGE no_read = { 0, 0 };
        if (FAILED(ID3D12Resource_Map(cbv_buf, 0, &no_read, &mapped))) return 2;
        memset(mapped, 0, CBV_BYTES);
        memcpy(mapped, cb0_data, 64);
        ID3D12Resource_Unmap(cbv_buf, 0, NULL);

        if (FAILED(ID3D12Resource_Map(uav_up, 0, &no_read, &mapped))) return 2;
        memcpy(mapped, in_data, GDT_BYTES);
        ID3D12Resource_Unmap(uav_up, 0, NULL);

        if (FAILED(ID3D12CommandAllocator_Reset(alloc))) return 2;
        if (FAILED(ID3D12GraphicsCommandList_Reset(cl, alloc, pso))) return 2;

        D3D12_RESOURCE_BARRIER b;
        add_trans(&b, uav_gpu, gpu_state, D3D12_RESOURCE_STATE_COPY_DEST);
        ID3D12GraphicsCommandList_ResourceBarrier(cl, 1, &b);
        ID3D12GraphicsCommandList_CopyResource(cl, uav_gpu, uav_up);

        add_trans(&b, uav_gpu, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
        ID3D12GraphicsCommandList_ResourceBarrier(cl, 1, &b);

        ID3D12GraphicsCommandList_SetComputeRootSignature(cl, rs);
        ID3D12GraphicsCommandList_SetComputeRootConstantBufferView(cl, 0, ID3D12Resource_GetGPUVirtualAddress(cbv_buf));
        ID3D12GraphicsCommandList_SetComputeRootUnorderedAccessView(cl, 1, ID3D12Resource_GetGPUVirtualAddress(uav_gpu));
        ID3D12GraphicsCommandList_Dispatch(cl, 2, 1, 1);

        D3D12_RESOURCE_BARRIER post[2];
        memset(post, 0, sizeof(post));
        post[0].Type = D3D12_RESOURCE_BARRIER_TYPE_UAV;
        post[0].UAV.pResource = uav_gpu;
        add_trans(&post[1], uav_gpu, D3D12_RESOURCE_STATE_UNORDERED_ACCESS, D3D12_RESOURCE_STATE_COPY_SOURCE);
        ID3D12GraphicsCommandList_ResourceBarrier(cl, 2, post);
        ID3D12GraphicsCommandList_CopyResource(cl, uav_rb, uav_gpu);
        gpu_state = D3D12_RESOURCE_STATE_COPY_SOURCE;

        if (FAILED(ID3D12GraphicsCommandList_Close(cl))) return 2;
        ID3D12CommandList *lists[] = { (ID3D12CommandList *)cl };
        ID3D12CommandQueue_ExecuteCommandLists(queue, 1, lists);
        fence_val++;
        if (FAILED(ID3D12CommandQueue_Signal(queue, fence, fence_val))) return 2;
        if (ID3D12Fence_GetCompletedValue(fence) < fence_val) {
            if (FAILED(ID3D12Fence_SetEventOnCompletion(fence, fence_val, ev))) return 2;
            WaitForSingleObject(ev, INFINITE);
        }

        D3D12_RANGE rb_range = { 0, GDT_BYTES };
        const uint32_t *got = NULL;
        if (FAILED(ID3D12Resource_Map(uav_rb, 0, &rb_range, (void **)&got))) return 2;
        unsigned diff = 0, sub_diff = 0, shown = 0;
        for (unsigned w = 0; w < GDT_WORDS; w++) {
            if (got[w] != want[w]) {
                if (sub && sub[w]) {
                    sub_diff++;
                } else {
                    if (shown < 8) {
                        printf("  %s word %u (inv %u, slot %u): got 0x%08X want 0x%08X\n",
                               name, w, w >> 8, w & 255u, got[w], want[w]);
                        shown++;
                    }
                    diff++;
                }
            }
        }
        D3D12_RANGE no_write = { 0, 0 };
        ID3D12Resource_Unmap(uav_rb, 0, &no_write);
        if (sub) {
            printf("%s: %u words apart (%u subnormal-tainted words flushed under SM 6.0)\n",
                   name, diff, sub_diff);
        } else {
            printf("%s: %u words apart\n", name, diff);
        }
        if (diff != 0) n_failed++;

        ID3D12PipelineState_Release(pso);
        free(sub);
        free(dxo);
        free(in_data);
        free(cb0_data);
        free(want);
    }

    fclose(cf);
    CloseHandle(ev);
    ID3D12Resource_Release(uav_rb);
    ID3D12Resource_Release(uav_gpu);
    ID3D12Resource_Release(uav_up);
    ID3D12Resource_Release(cbv_buf);
    ID3D12RootSignature_Release(rs);
    ID3D12Fence_Release(fence);
    ID3D12GraphicsCommandList_Release(cl);
    ID3D12CommandAllocator_Release(alloc);
    ID3D12CommandQueue_Release(queue);
    ID3D12Device_Release(device);
    if (adapter) IDXGIAdapter1_Release(adapter);
    IDXGIFactory1_Release(factory);
    val->vtbl->Release(val);

    printf("%u cases, %u differ\n", n_cases, n_failed);
    return n_failed == 0 ? 0 : 1;
}
