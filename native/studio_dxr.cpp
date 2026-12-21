// Windows x64 DXR 1.1 renderer for a persistent, immutable Studio scene.
// The public ABI uses the packed linear-RGB scene shared with pathtrace.c.
#define NOMINMAX
#include <windows.h>
#include <d3d12.h>
#include <dxgi1_6.h>
#include <wrl/client.h>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <memory>
#include <stdexcept>
#include <vector>
#include "trace_shader.h"

using Microsoft::WRL::ComPtr;
using Buffer = ComPtr<ID3D12Resource>;
using I = int64_t;
extern "C" I hs3_prepare(I,I,I,I,I,I,I);

namespace {
thread_local char message[256];
void check(HRESULT result, const char *op) {
    if (FAILED(result)) {
        char detail[200];
        snprintf(detail, sizeof(detail), "%s: HRESULT %08x", op, unsigned(result));
        throw std::runtime_error(detail);
    }
}
#define DX(call) check((call), #call)

struct Renderer {
    ComPtr<ID3D12Device5> device;
    ComPtr<ID3D12CommandQueue> queue;
    ComPtr<ID3D12CommandAllocator> allocator;
    ComPtr<ID3D12GraphicsCommandList4> list;
    ComPtr<ID3D12Fence> fence;
    ComPtr<ID3D12RootSignature> root;
    ComPtr<ID3D12PipelineState> shader;
    UINT64 serial = 0, imageBytes = 0;
    Buffer blas[2], tlas, scene, output, readback;
    UINT config[20] = {};
    char name[256] = {};

    void init() {
        ComPtr<IDXGIFactory6> factory;
        DX(CreateDXGIFactory2(0, IID_PPV_ARGS(&factory)));
        for (UINT i=0;;i++) {
            ComPtr<IDXGIAdapter1> adapter;
            HRESULT hr = factory->EnumAdapterByGpuPreference(i, DXGI_GPU_PREFERENCE_HIGH_PERFORMANCE,
                                                              IID_PPV_ARGS(&adapter));
            if (hr == DXGI_ERROR_NOT_FOUND) throw std::runtime_error("DXR 1.1 hardware required");
            DX(hr);
            DXGI_ADAPTER_DESC1 info = {};
            DX(adapter->GetDesc1(&info));
            if (info.Flags & DXGI_ADAPTER_FLAG_SOFTWARE) continue;
            ComPtr<ID3D12Device5> candidate;
            if (FAILED(D3D12CreateDevice(adapter.Get(),D3D_FEATURE_LEVEL_12_0,
                                         IID_PPV_ARGS(&candidate)))) continue;
            D3D12_FEATURE_DATA_D3D12_OPTIONS5 feature = {};
            if (FAILED(candidate->CheckFeatureSupport(D3D12_FEATURE_D3D12_OPTIONS5,&feature,sizeof(feature))) ||
                feature.RaytracingTier < D3D12_RAYTRACING_TIER_1_1) continue;
            WideCharToMultiByte(CP_UTF8,0,info.Description,-1,name,sizeof(name),nullptr,nullptr);
            device = candidate;
            break;
        }
        D3D12_COMMAND_QUEUE_DESC q = {};
        DX(device->CreateCommandQueue(&q,IID_PPV_ARGS(&queue)));
        DX(device->CreateFence(0,D3D12_FENCE_FLAG_NONE,IID_PPV_ARGS(&fence)));
        DX(device->CreateCommandAllocator(q.Type,IID_PPV_ARGS(&allocator)));
        DX(device->CreateCommandList(0,q.Type,allocator.Get(),nullptr,IID_PPV_ARGS(&list)));
        D3D12_ROOT_PARAMETER params[4] = {};
        params[0].ParameterType = D3D12_ROOT_PARAMETER_TYPE_SRV;
        params[1].ParameterType = D3D12_ROOT_PARAMETER_TYPE_SRV;
        params[1].Descriptor.ShaderRegister = 1;
        params[2].ParameterType = D3D12_ROOT_PARAMETER_TYPE_UAV;
        params[3].ParameterType = D3D12_ROOT_PARAMETER_TYPE_32BIT_CONSTANTS;
        params[3].Constants.Num32BitValues = 20;
        D3D12_ROOT_SIGNATURE_DESC signature = {};
        signature.NumParameters = 4;
        signature.pParameters = params;
        ComPtr<ID3DBlob> bytes,errors;
        DX(D3D12SerializeRootSignature(&signature,D3D_ROOT_SIGNATURE_VERSION_1,&bytes,&errors));
        DX(device->CreateRootSignature(0,bytes->GetBufferPointer(),bytes->GetBufferSize(),
                                      IID_PPV_ARGS(&root)));
        D3D12_COMPUTE_PIPELINE_STATE_DESC desc = {};
        desc.pRootSignature = root.Get();
        desc.CS = {studioShader,sizeof(studioShader)};
        DX(device->CreateComputePipelineState(&desc,IID_PPV_ARGS(&shader)));
    }
    Buffer buffer(UINT64 size,D3D12_RESOURCE_STATES state,
                  D3D12_HEAP_TYPE kind=D3D12_HEAP_TYPE_DEFAULT,bool writable=true) {
        D3D12_HEAP_PROPERTIES hp = {};
        hp.Type=kind;
        hp.CreationNodeMask=hp.VisibleNodeMask=1;
        D3D12_RESOURCE_DESC desc = {};
        desc.Dimension=D3D12_RESOURCE_DIMENSION_BUFFER;
        desc.Width=size;
        desc.Height=desc.SampleDesc.Count=1;
        desc.DepthOrArraySize=desc.MipLevels=1;
        desc.Layout=D3D12_TEXTURE_LAYOUT_ROW_MAJOR;
        if(writable)desc.Flags=D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS;
        Buffer b;
        DX(device->CreateCommittedResource(&hp,D3D12_HEAP_FLAG_NONE,&desc,state,nullptr,IID_PPV_ARGS(&b)));
        return b;
    }
    Buffer upload(const void *src,size_t size) {
        Buffer b=buffer(size,D3D12_RESOURCE_STATE_GENERIC_READ,D3D12_HEAP_TYPE_UPLOAD,false);
        D3D12_RANGE empty={};
        void *p=nullptr;
        DX(b->Map(0,&empty,&p));
        memcpy(p,src,size);
        b->Unmap(0,nullptr);
        return b;
    }
    void transition(Buffer &b,D3D12_RESOURCE_STATES from,D3D12_RESOURCE_STATES to) {
        D3D12_RESOURCE_BARRIER barrier={};
        barrier.Type=D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
        barrier.Transition={b.Get(),D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES,from,to};
        list->ResourceBarrier(1,&barrier);
    }
    void order() {
        D3D12_RESOURCE_BARRIER barrier={};
        barrier.Type=D3D12_RESOURCE_BARRIER_TYPE_UAV;
        list->ResourceBarrier(1,&barrier);
    }
    void submit() {
        DX(list->Close());
        ID3D12CommandList *commands[]={list.Get()};
        queue->ExecuteCommandLists(1,commands);
        DX(queue->Signal(fence.Get(),++serial));
        DX(fence->SetEventOnCompletion(serial,nullptr));
        DX(device->GetDeviceRemovedReason());
    }
    void build(const D3D12_BUILD_RAYTRACING_ACCELERATION_STRUCTURE_INPUTS &input,
               Buffer &result,Buffer &scratch) {
        D3D12_RAYTRACING_ACCELERATION_STRUCTURE_PREBUILD_INFO size={};
        device->GetRaytracingAccelerationStructurePrebuildInfo(&input,&size);
        if(!size.ResultDataMaxSizeInBytes)throw std::runtime_error("Empty acceleration structure");
        result=buffer(size.ResultDataMaxSizeInBytes,D3D12_RESOURCE_STATE_RAYTRACING_ACCELERATION_STRUCTURE);
        scratch=buffer(size.ScratchDataSizeInBytes,D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
        D3D12_BUILD_RAYTRACING_ACCELERATION_STRUCTURE_DESC build={};
        build.Inputs=input;
        build.DestAccelerationStructureData=result->GetGPUVirtualAddress();
        build.ScratchAccelerationStructureData=scratch->GetGPUVirtualAddress();
        list->BuildRaytracingAccelerationStructure(&build,0,nullptr);
        order();
    }
    void prepare(const double *data,UINT n,UINT width,UINT height,UINT ops) {
        const double *attributes=data+28+15*n;
        const UINT uv=28+15*n;
        std::vector<float> packed(uv+(ops?7*n+8*ops:0));
        const auto pack=[&](const double *p,UINT offset,UINT words) {
            for(UINT i=0;i<words;i++)packed[offset+i]=float(p[i]);
        };
        pack(data,0,28);
        memcpy(config+8,packed.data(),12*sizeof(float));
        std::vector<float> positions;
        std::vector<D3D12_RAYTRACING_AABB> spheres;
        UINT next=0;
        for(int kind=0;kind<2;kind++) for(UINT i=0;i<n;i++) {
            const double *p=data+28+15*i;
            if(p[0]!=kind)continue;
            if(!kind) {
                for(int j=1;j<=9;j++)positions.push_back(float(p[j]));
            }
            else {
                float x=float(p[1]),y=float(p[2]),z=float(p[3]),r=float(p[4]);
                spheres.push_back({x-r,y-r,z-r,x+r,y+r,z+r});
            }
            pack(p,28+15*next,15);
            if(ops)pack(attributes+7*i,uv+7*next,7);
            next++;
        }
        if(ops)pack(attributes+7*n,uv+7*n,8*ops);
        UINT64 bytes=packed.size()*sizeof(float);
        Buffer source=upload(packed.data(),bytes);
        scene=buffer(bytes,D3D12_RESOURCE_STATE_COPY_DEST,D3D12_HEAP_TYPE_DEFAULT,false);
        list->CopyResource(scene.Get(),source.Get());
        transition(scene,D3D12_RESOURCE_STATE_COPY_DEST,D3D12_RESOURCE_STATE_NON_PIXEL_SHADER_RESOURCE);
        D3D12_RAYTRACING_GEOMETRY_DESC geometry[2]={};
        UINT parts=0;
        Buffer points,boxes;
        if(!positions.empty()) {
            points=upload(positions.data(),positions.size()*sizeof(float));
            auto &g=geometry[parts++];
            g.Type=D3D12_RAYTRACING_GEOMETRY_TYPE_TRIANGLES;
            g.Flags=D3D12_RAYTRACING_GEOMETRY_FLAG_OPAQUE;
            g.Triangles.VertexFormat=DXGI_FORMAT_R32G32B32_FLOAT;
            g.Triangles.VertexCount=UINT(positions.size()/3);
            g.Triangles.VertexBuffer={points->GetGPUVirtualAddress(),12};
        }
        if(!spheres.empty()){
            boxes=upload(spheres.data(),spheres.size()*sizeof(spheres[0]));
            auto &g=geometry[parts++];
            g.Type=D3D12_RAYTRACING_GEOMETRY_TYPE_PROCEDURAL_PRIMITIVE_AABBS;
            g.AABBs.AABBCount=spheres.size();
            g.AABBs.AABBs={boxes->GetGPUVirtualAddress(),sizeof(spheres[0])};
        }
        D3D12_BUILD_RAYTRACING_ACCELERATION_STRUCTURE_INPUTS input={};
        input.Type=D3D12_RAYTRACING_ACCELERATION_STRUCTURE_TYPE_BOTTOM_LEVEL;
        input.Flags=D3D12_RAYTRACING_ACCELERATION_STRUCTURE_BUILD_FLAG_PREFER_FAST_TRACE;
        input.DescsLayout=D3D12_ELEMENTS_LAYOUT_ARRAY;
        input.NumDescs=1;
        // Each lower-level structure contains one geometry type. Mixing
        // triangle and procedural primitives here can omit sphere candidates.
        Buffer scratch[2],topScratch;
        D3D12_RAYTRACING_INSTANCE_DESC instance[2]={};
        for(UINT i=0;i<parts;i++) {
            input.pGeometryDescs=&geometry[i];
            build(input,blas[i],scratch[i]);
            auto &pose=instance[i];
            pose.Transform[0][0]=pose.Transform[1][1]=pose.Transform[2][2]=1;
            pose.InstanceMask=255;
            pose.AccelerationStructure=blas[i]->GetGPUVirtualAddress();
        }
        Buffer instances=upload(instance,parts*sizeof(instance[0]));
        input.Type=D3D12_RAYTRACING_ACCELERATION_STRUCTURE_TYPE_TOP_LEVEL;
        input.NumDescs=parts;
        input.InstanceDescs=instances->GetGPUVirtualAddress();
        build(input,tlas,topScratch);
        config[0]=width;config[1]=height;config[2]=UINT(positions.size()/9);config[3]=n;config[7]=ops;
        imageBytes=UINT64(width)*height*16;
        output=buffer(imageBytes,D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
        readback=buffer(imageBytes,D3D12_RESOURCE_STATE_COPY_DEST,D3D12_HEAP_TYPE_READBACK,false);
        submit();
    }
    void frame(UINT samples,UINT seed,void *dst) {
        DX(allocator->Reset());
        DX(list->Reset(allocator.Get(),shader.Get()));
        list->SetComputeRootSignature(root.Get());
        list->SetComputeRootShaderResourceView(0,tlas->GetGPUVirtualAddress());
        list->SetComputeRootShaderResourceView(1,scene->GetGPUVirtualAddress());
        list->SetComputeRootUnorderedAccessView(2,output->GetGPUVirtualAddress());
        const UINT batch=std::clamp(4000000u/(config[0]*config[1]),1u,16u);
        for(UINT j=0;j<samples;j+=batch) {
            if(j)order();
            config[4]=j;config[5]=std::min(batch,samples-j);config[6]=seed;
            list->SetComputeRoot32BitConstants(3,20,config,0);
            list->Dispatch((config[0]+7)/8,(config[1]+7)/8,1);
        }
        transition(output,D3D12_RESOURCE_STATE_UNORDERED_ACCESS,D3D12_RESOURCE_STATE_COPY_SOURCE);
        list->CopyResource(readback.Get(),output.Get());
        transition(output,D3D12_RESOURCE_STATE_COPY_SOURCE,D3D12_RESOURCE_STATE_UNORDERED_ACCESS);
        submit();
        void *p=nullptr;
        DX(readback->Map(0,nullptr,&p));
        memcpy(dst,p,size_t(imageBytes));
        D3D12_RANGE none={};
        readback->Unmap(0,&none);
    }
};
}
#define API extern "C" __declspec(dllexport)
API const char *hs3_dxr_error() { return message; }
API const char *hs3_dxr_name(Renderer *s) { return s?s->name:""; }
API void hs3_dxr_close(Renderer *s) { delete s; }
API Renderer *hs3_dxr_open(const double *data,I words,I n,I width,I height,I ops) {
    try {
        if(!data || n<1 || n>500000 || ops<0 || ops>65536 || width<1 || width>8192 ||
           height<1 || height>8192 || words!=28+15*n+(ops?7*n+8*ops:0))
            throw std::runtime_error("Invalid scene size");
        // Validate geometry, references and the camera using the same
        // checks as the CPU renderer before submitting any GPU work.
        std::vector<double> arena(size_t(words+19*n));
        std::copy_n(data,28+15*n,arena.data());
        if(ops)std::copy_n(data+28+15*n,7*n+8*ops,arena.data()+28+34*n);
        if(!hs3_prepare(reinterpret_cast<I>(arena.data()),I(arena.size()),n,width,height,ops,0))
            throw std::runtime_error("Invalid camera, material or primitive");
        auto s=std::make_unique<Renderer>();
        s->init();
        s->prepare(data,UINT(n),UINT(width),UINT(height),UINT(ops));
        return s.release();
    } catch(const std::exception &e) {
        snprintf(message,sizeof(message),"%s",e.what());
        return nullptr;
    }
}
API int hs3_dxr_render(Renderer *s,I samples,I seed,void *dst,I capacity,const double *camera) {
    try {
        if(!s || !dst || samples<1 || samples>4096 || seed<0 || seed>0xffffffffLL ||
           capacity<I(s->imageBytes)) throw std::runtime_error("Invalid render request");
        if(camera) {
            float data[12];
            for(int j=0;j<12;j++) {
                if(!(std::abs(camera[j])<=1e8))throw std::runtime_error("Invalid lens");
                data[j]=float(camera[j]);
            }
            auto length2=[](float x,float y,float z){return x*x+y*y+z*z;};
            if(length2(data[9],data[10],data[11])<1e-16f ||
               length2(data[4]*data[8]-data[5]*data[7],data[5]*data[6]-data[3]*data[8],
                       data[3]*data[7]-data[4]*data[6])<1e-24f)throw std::runtime_error("Degenerate lens");
            memcpy(s->config+8,data,sizeof(data));
        }
        s->frame(UINT(samples),UINT(seed),dst);
        return 1;
    } catch(const std::exception &e) {
        snprintf(message,sizeof(message),"%s",e.what());
        return 0;
    }
}
