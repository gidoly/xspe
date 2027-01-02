/* present.c - the vulkan resolute's device layer: device, frames, targets, presentation.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * What the presenter (src/present) cannot say in Vulkan commands alone:
 * the instance and the device, the images the RSX surfaces become, a
 * host-visible upload buffer, the frame's command buffer and its
 * submission, and showing an image: blitted to the window's swapchain (the
 * build's window host, tools/ctil/resolute/window: its surface), or to an
 * offscreen image that is read back (headless), whose pixels the
 * description can read and dump as a PPM.
 *
 * Layouts: colour targets stay in COLOR_ATTACHMENT_OPTIMAL (GENERAL on a
 * device that reads a pixel's colour in place, below), depth targets
 * in DEPTH_ATTACHMENT_OPTIMAL or DEPTH_STENCIL_ATTACHMENT_OPTIMAL, between
 * and within frames; a frame ends with the shown image blitted out and put
 * back. One frame is in flight: frame_begin waits for the last one.
 *
 * Textures (src/present/texture.lisp): sampled images with levels and
 * layers (cube faces, 3D slices) filled from the upload buffer, and a
 * write-back buffer that images are copied into for the description to
 * store in guest memory, or to hash (host_vkp_hash_rgb; host_vkp_hash_later
 * hashes a picture once its frame has run, in its slot's area of the
 * buffer, with no wait of its own). Every image's layout is tracked; host_vkp_image_use
 * moves it to what it is used as next (attachment, sampled, transfer).
 * The pipeline layout's set 0 is the texture set: 20 combined image
 * samplers. The description's planner puts them there (src/isa/vk/
 * sampler.lisp, VK-EMIT-DESCRIPTORS): pushed (VK_KHR_push_descriptor; the
 * set layout then made for pushes), or written into a set of tex_pool
 * (host_vkp_texture_pool; frame_begin empties it) and bound.
 *
 * A pixel's colour read in place (a Vita fragment program's GXP flag 7):
 * with VK_KHR_dynamic_rendering_local_read, colour targets carry
 * INPUT_ATTACHMENT usage and set 0 has binding 20, an input attachment (the
 * fragment stage). A pass whose draws read their colour has its colour
 * targets in GENERAL (host_vkp_image_use 5; src/present/frame.lisp), others
 * in COLOR_ATTACHMENT_OPTIMAL; host_vkp_read_barrier orders the earlier
 * draws' writes before such a draw's reads (a by-region barrier).
 *
 * What the device takes (host_vk_on, the description's VK-ON): the
 * extensions it was made with, and every other key (a command, a feature,
 * a form) but those the driver table (bans.h) or --vk-off turns off.
 * The planner of the description chooses among the plans that remain.
 *
 * The upload buffer: UPLOAD_SIZE bytes of offsets, one allocation where the
 * device gives one that large, else UPLOAD_SIZE / chunk allocations of a
 * power-of-two chunk (make_upload: the driver's maximum allocation size, a
 * heap of less than 16 x UPLOAD_SIZE, or an allocation refused). A range
 * the description uses lies in one chunk (src/present/frame.lisp keeps it
 * so); every offset here is an offset of the whole space, the chunk it
 * falls in found from it. Set 1 and the rasterizers' set are made once
 * per chunk. Its memory is host memory the device reads (HOST_VISIBLE |
 * HOST_COHERENT), or, when the description says it never reads the buffer
 * back (host_vkp_open's mode 16) and a DEVICE_LOCAL | HOST_VISIBLE |
 * HOST_COHERENT type lies on a heap of 16 x UPLOAD_SIZE or more (resizable
 * BAR; an integrated GPU's one heap), device memory the host writes through
 * the BAR: the shaders then read it without crossing the bus. The host only
 * writes it then (write-combined: reads would be uncached), and
 * host_vkp_upload_to_guest refuses. Which one is said at open when asked.
 *
 * Settings (the options, setting.h): --vk-device <n> picks a physical device (default: the
 * build's device by identity, gpupick.h; with none, the first discrete GPU); --vk-upload-chunk <MB> splits the upload buffer into chunks of
 * at most that size (a test of the split); --vk-upload-host 1 keeps it in host memory when
 * device memory was asked for (a test of the fallback), cached in host memory that the CPU
 * caches, where the host copies into images itself (a test of that way); --vk-off <key>,... turns keys off as the
 * driver table does (a test of the other plans); --dump-frames <dir> writes every
 * headless frame as <dir>/frame-NNNNN.ppm.
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <pthread.h>
#include <time.h>
#include <vulkan/vulkan.h>

#include "vulkan.h"
#include "vulkan_priv.h"
#include "../common/async_pso.h"
#include "../common/pso_save.h"
#include "../common/setting.h" /* the settings the run was given: CTIL_N(setting)("VK_OFF") */
#include "pipeline_record.h"
#include "bans.h"
#include "handover.h"       /* the frame handed to the thread that shows it in the window */
#include "swapcopy.h"       /* swap_copy: guest bytes to host bytes, every n reversed */
#include "unix.h"
#include "guestput.h"       /* a draw's arrays from guest memory in one call */
#include "vklimits.h"       /* this build's Vulkan limits, features, extensions (<build>/gen) */
#include "vkexts.h"         /* the extensions this build's Vulkan headers declare (<build>/gen, cmake/vkexts.cmake) */
#if defined(__has_include)
#if __has_include("vkgpu.h")
#include "vkgpu.h"          /* this build's GPU by identity (<build>/gen, cmake/vkgpuid.cmake) */
#endif
#endif
#include "gpupick.h"
#include "capacity.h"
#include "../common/present_limits.h"
#include "../common/gpu_slab.h"
#include "../common/gpu_timeline.h"
#include "../common/pbuf_pool.h"

/* The paths of optional extensions compiled in: in a baked build those vklimits.h's constants allow (the build's
   device or profile has them), in a dynamic build (KIT_VK_DYNAMIC: vklimits.h's names read the run's device,
   cmake/vkdynamic.cmake) every one the headers know, each behind the run's check (docs/build-models.md) */
#if defined(KIT_VK_DYNAMIC)
#define PRESENT_CUSTOM_BORDER 1
#elif defined(KIT_VK_EXTENSION_EXT_CUSTOM_BORDER_COLOR) && KIT_VK_FEATURE_CUSTOM_BORDER_COLORS && \
	KIT_VK_FEATURE_CUSTOM_BORDER_COLOR_WITHOUT_FORMAT
#define PRESENT_CUSTOM_BORDER 1
#else
#define PRESENT_CUSTOM_BORDER 0
#endif
#if XSPE_VK_HAS_KHR_SHADER_FMA && defined(KIT_VK_DYNAMIC)
#define PRESENT_FMA 1
#elif XSPE_VK_HAS_KHR_SHADER_FMA && defined(KIT_VK_EXTENSION_KHR_SHADER_FMA) && (KIT_VK_FEATURE_SHADER_FMA_FLOAT32 || KIT_VK_FEATURE_SHADER_FMA_FLOAT64)
#define PRESENT_FMA 1
#else
#define PRESENT_FMA 0
#endif

/* the build's window host (XSPE_WINDOW_HOST, docs/window.md): a window, unless it is none.
 * PRESENT_DMABUF: non-WSI zero-copy dma-buf presentation (x11_raw, x11_raw_iouring, wayland_raw, wayland_raw_iouring,
 * linux_kms) through window.h's win_dmabuf_import / _show / _idle and vkdmabuf.c, with no WSI surface or swapchain. */
#if defined(CTIL_WINDOW_X11_RAW) || defined(CTIL_WINDOW_X11_RAW_IOURING) || \
    defined(CTIL_WINDOW_WAYLAND) || defined(CTIL_WINDOW_KMS)
#define PRESENT_WINDOW 1
#define PRESENT_DMABUF 1
#elif defined(CTIL_WINDOW_COCOA) || defined(CTIL_WINDOW_SDL) || defined(CTIL_WINDOW_X11) || \
      defined(CTIL_WINDOW_WIN) || defined(CTIL_WINDOW_ANDROID)
#define PRESENT_WINDOW 1
#define PRESENT_DMABUF 0
#else
#define PRESENT_DMABUF 0
#endif

#ifdef PRESENT_WINDOW
#include "../window/window.h"
#include "hostframe.h"      /* the frame's deadline wait: its stamps, the way it shows (docs/hostisa.md) */
#if PRESENT_DMABUF
#include "vkdmabuf.c"
#endif
#ifdef CTIL_HOSTISA_TABLE
/* the build's table, its constants only (its rows are framewait.h's): the present path it priced for MAILBOX and
   IMMEDIATE (HOSTISA_VULKAN_PATH, src/hostisa/gpu/vk.lisp :paths) */
#define HOSTISA_CONSTANTS_ONLY 1
#include CTIL_HOSTISA_TABLE
#endif

/* window I's size in pixels to W and H, as the state has it (left as they are before the window says one) */
static void win_pixel_size(uint32_t i, uint32_t *w, uint32_t *h)
{
	uint32_t p = CTIL_N(win_load32)(&CTIL_N(win).pixels[CTIL_WIN_I(i)]);
	if ((p & 0xFFFF) && (p >> 16)) {
		*w = p & 0xFFFF;
		*h = p >> 16;
	}
}
#endif

extern VkDevice CTIL_N(vk_device);    /* vulkan.c: extension commands are looked up through it */
extern VkPipelineCache CTIL_N(vk_pipeline_cache);
extern uint32_t CTIL_N(vk_pipeline_cache_used);
extern struct async_pso *CTIL_N(vk_pso_q);
extern void (*CTIL_N(vk_retire_sampler_fn))(VkDevice dev, VkSampler s, const VkAllocationCallbacks *alloc);
extern void (*CTIL_N(vk_retire_image_view_fn))(VkDevice dev, VkImageView v, const VkAllocationCallbacks *alloc);
extern void (*CTIL_N(vk_flush_barriers_fn))(VkCommandBuffer cb);

#define VKP_BARRIER_BATCH_MAX 32u

#define MAX_IMAGES (P.cap.images)
#define UPLOAD_SIZE (P.cap.upload)
#ifdef CTIL_HAVE_HOST_VAR_VKP_STATE
#define VKP_STATE_SYNC() do { \
	CTIL_N(vkp_state).up_size = P.cap.upload; \
	CTIL_N(vkp_state).up_chunk = P.up_chunk; \
	CTIL_N(vkp_state).up_cached = P.up_cached; \
	CTIL_N(vkp_state).hash_n = P.hash_n; \
	CTIL_N(vkp_state).q_accum = P.q_accum; \
} while (0)
#define VKP_BAR_UPLOAD_CAP() (CTIL_N(vkp_state).bar_upload_cap)
#else
#define VKP_STATE_SYNC() ((void)0)
#define VKP_BAR_UPLOAD_CAP() (0u)
#endif
#define UPLOAD_CHUNKS VKP_CHUNK_SLOTS
#define WRITEBACK_SIZE (P.cap.writeback)
/* a picture copied at its frame's end to be hashed once the frame has run (host_vkp_hash_later): two hash banks
   occupy the upper half of the write-back buffer, indexed by (s & 1u) */
#define HASH_AREA_SIZE (WRITEBACK_SIZE / 4u)
#define HASH_AREA(s) (WRITEBACK_SIZE / 2u + ((s) & 1u) * HASH_AREA_SIZE)
#define HASH_RING 8 /* the hashes made and not yet taken */
#define TEXTURE_BINDINGS VKP_TEXTURE_SLOTS /* first non-sampler binding in the shader ABI */

struct target {
	VkImage image;
	VkImageView view;
	VkImageView *layer_views;
	VkDeviceMemory mem;
	uint64_t mem_bytes;
	uint32_t width, height, format, depth;
	VkImageLayout layout;
	uint32_t extent, layers, levels, flags;  /* textures: depth (3D), layers, levels, host_vkp_texture flags */
	uint32_t host_transfer;                  /* 1: created with VK_IMAGE_USAGE_HOST_TRANSFER_BIT_EXT */
	uint32_t poolable;                       /* 1: recyclable render target from host_vkp_image_layers */
	struct gpu_slab_block slab_block;
};

#define RASTER_PIPES 512 /* the rasterizers' compute pipelines kept (raster.lisp makes 4, gsqueue.lisp 6; a machine's
			   picture made from its rules one a program, 32 at most: pixelpicture.lisp) */
#define FRAMES_IN_FLIGHT 8 /* multi-buffered command buffers, fences, pools, and retire lists (matches ASYNC_SUBMIT_CAP) */
#define QUERY_POOL_CAP 8192 /* occlusion queries per frame-in-flight slot */
#define QUERY_MARK_CAP 256u /* batched occlusion-query marks pending readback */
#define RT_POOL_CAP (P.cap.pool)
#define RT_POOL_MAX_BYTES (P.cap.pool_bytes)
#define PIPE_CACHE_MAX_BYTES (P.cap.cache)

/* The queue has two users in a window, the frame's thread and the display's (show_thread), and Vulkan wants
   its submits, presents and waits one at a time: each takes this lock for the call alone. */
static pthread_mutex_t queue_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_mutex_t nvdec_lock = PTHREAD_MUTEX_INITIALIZER;

static VkResult queue_submit(const VkSubmitInfo *si, VkFence fence);
static void device_wait_idle(void);
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
static int show_start(void);
static uint64_t hf_ns(void);
static void show_stop(void);
static void show_mark_stale(uint32_t w);
static int show_stale(void);
static void show_remake(void);
#elif PRESENT_DMABUF
enum { DMABUF_SLOTS = 3 };
static int dmabuf_setup_all(void);
static void dmabuf_destroy_all(void);
static VkResult frame_present_dmabuf(VkCommandBuffer cb, struct target *src, uint32_t s, VkSubmitInfo *si,
				     uint64_t t_end);
#endif

/* a window's presentation (one a window: the multiplexer's windows, CTIL_WIN_N; docs/window.md, "Several screens") */
#if PRESENT_DMABUF
struct swin {
	uint32_t width, height;
	uint32_t asked;                        /* present mode last applied */
	uint32_t bank;                         /* 0 or 3 on Wayland (GBUFS=8) so resize never overwrites a held slot */
	struct vkdb_buf db[DMABUF_SLOTS];      /* exported linear XR24 dma-bufs (zero-copy path) */
	struct vkdb_buf old_db[DMABUF_SLOTS];  /* previous bank waiting for compositor release after resize */
	uint32_t old_bank;
	int old_active;
	VkSemaphore db_sem[DMABUF_SLOTS];      /* exportable SYNC_FD semaphore per slot */
	uint32_t db_next;
	uint64_t db_left[DMABUF_SLOTS];        /* when another picture took the slot's place, 0 for the one shown last */
	uint32_t db_late;                      /* the slots said to be held for long, a bit each */
	uint64_t none_since, none_free;        /* no slot free since then (0: one is), and the pictures skipped for it */
	int none_said;
	int dmabuf_ready;                      /* 1: zero-copy dma-bufs imported; 0: counted picture fallback */
	/* counted fallback path (lavapipe without dma-buf export, Xvfb without DRI3, Wayland without linux-dmabuf):
	   1 extra GPU copy (image -> host-visible buffer) + 1 CPU copy (buffer -> win_pic_begin) */
	struct target pic_img;
	VkBuffer pic_buf;
	VkDeviceMemory pic_mem;
	uint8_t *pic_ptr;
	uint32_t pic_w, pic_h;
};
#else
struct swin {
	VkSurfaceKHR surface;
	VkSwapchainKHR swapchain;
	VkImage images[8];
	uint32_t count;
	VkExtent2D extent;
	uint32_t format;
	uint32_t mode, asked;          /* the present mode in use (CTIL_WIN_FIFO ...), and the one asked for */
	VkSemaphore rendered[8];       /* an image's commands done: its present waits for it */
	VkSemaphore acquired_sem[FRAMES_IN_FLIGHT]; /* direct: the image acquired, the frame's commands wait for it */
	VkFence acquired;              /* copied: the image acquired, the display's thread waits for it on the CPU */
	struct target show;            /* copied: SHOW, the picture the display's thread copies to the image */
	int stale;                     /* the display's thread found the swapchain out of date (under queue_lock) */
};
#endif

static struct {
	int open, window;
	VkInstance inst;
	VkPhysicalDevice pd;
	VkDevice dev;
	VkPipelineCache pipe_cache;
	uint64_t pipe_cache_key_lo, pipe_cache_key_hi, pipe_cache_init_hash;
	size_t pipe_cache_init_size;
	struct pso_save_st pipe_cache_save;
	uint32_t pipe_cache_save_gen;
	VkQueue queue;
	uint32_t family;
	VkCommandPool pool;
	VkCommandBuffer cb[FRAMES_IN_FLIGHT];
	VkFence fence[FRAMES_IN_FLIGHT];
	VkFence one_shot_fence;
	VkSemaphore timeline_sem;
	int has_timeline;
	struct gpu_timeline tl;
	struct pbuf_pool pbuf_pool;
	uint64_t slot_ticket[FRAMES_IN_FLIGHT];
	int recording, submitted[FRAMES_IN_FLIGHT];
	uint64_t slot_submit_seq[FRAMES_IN_FLIGHT];
	int slot_submit_ok[FRAMES_IN_FLIGHT];
	struct gpu_slot_ring sr;
	struct async_rec rec_q;
	struct async_pso pso_q;
	VkImageMemoryBarrier pending_img_barriers[VKP_BARRIER_BATCH_MAX];
	uint32_t pending_img_barrier_n;
	VkCommandBuffer pending_barrier_cb;
	VkPipelineStageFlags pending_barrier_src_stage;
	VkPipelineStageFlags pending_barrier_dst_stage;
	uint32_t in_flight, slot, last_submit_slot;
	uint32_t width, height, frames;
	uint32_t vram_visible, frame_dump, use_direct, sync_wb;
	uint32_t host_image_copy, hic_uploads;
#if defined(VK_EXT_host_image_copy)
	PFN_vkCopyMemoryToImageEXT copy_mem_to_image;
	PFN_vkTransitionImageLayoutEXT transition_image_layout;
#endif
	uint32_t ext_mem_host;
	uint64_t ext_mem_host_align;
#ifdef VK_EXT_external_memory_host
	PFN_vkGetMemoryHostPointerPropertiesEXT get_mem_host_props;
	struct {
		VkBuffer buf;
		VkDeviceMemory mem;
		uint64_t size;
	} host_bufs[64];
#endif
	uint32_t last_shown_img, read_stale;
	uint8_t flip_v, last_shown_flip_v;
	/* lazy display/surface write-back: deferred until readback/pixel/dump/free or superseded by next flip */
	struct {
		uint32_t valid, image, width, height, texel_bytes, ea, dst_pitch, swap;
	} lazy_wb;
	/* the picture's place in the shown image (host_vkp_show_rect): 0 wide, all of it */
	uint32_t show_x, show_y, show_w, show_h;
	/* window: full screen */
	int fullscreen;
	/* the windows. Two ways to a swapchain's image (docs/window.md, "Present paths"):
	   - copied (FIFO on a window, where an acquire waits for a vertical blank): the frame's end only blits the
	     picture into each window's SHOW and says so (HAND); the display's thread (show_thread) waits for the
	     swapchains' next images and copies SHOW to them. So nobody who ends a frame waits for the display: its
	     caller holds the machine lock (src/core/sched). SHOW rests in TRANSFER_SRC_OPTIMAL between the commands of
	     either thread. The image the swapchain gives is waited for on the CPU by the display's thread: a batch
	     that waited on the GPU for it would hold every later batch of the shared queue, and the frame's thread
	     waits for those (frame_begin), the machine lock held.
	   - direct (DIRECT: MAILBOX or IMMEDIATE on every window, where an acquire does not wait for the display):
	     the frame's end acquires each window's image without waiting (a window with none free skips the frame),
	     blits the picture straight into it in the frame's own commands, and presents: no SHOW, no second copy,
	     no thread. */
	struct swin win[CTIL_WIN_N];
	int direct;
	struct handover hand;
	pthread_t shower;
	int shower_on;
	VkCommandPool show_pool;
	VkCommandBuffer show_cb;
	VkFence show_fence;
	/* --present-timing: the frame's end to its present's return, microseconds (the frames presented, their
	   sum, the most), and the frames a direct window skipped (no image free) */
	int timing;
	uint64_t t_end, t_n, t_sum, t_max, skipped;
#if PRESENT_DMABUF
	int dmabuf_dev_ok, dmabuf_foreign, dmabuf_fallback_said;
	char dmabuf_missing[256];
	uint64_t dmabuf_shown;       /* frames presented zero-copy via dma-buf (0 CPU copies, 0 extra GPU copies) */
	uint64_t dmabuf_pic_shown;   /* frames presented via counted picture fallback */
	uint64_t dmabuf_gpu_copies;  /* extra GPU copies (beyond the frame's own blit) */
	uint64_t dmabuf_cpu_copies;  /* CPU copies (readback buffer -> window picture memory) */
#endif
	/* the frame's table (docs/hostisa.md), one copied window: SCHED, the frame's end shows SHOW on the machine's
	   thread (show_try: acquire with timeout 0 and window 0's fence ACQUIRED polled, an image not free yet retried
	   at the deadline wait's wakes); PENDING, SHOW holds a frame not shown yet; ACQ_PENDING, an image acquired
	   whose fence is not signalled yet (ACQ_INDEX) */
	int sched, pending, acq_pending, show_cb_busy;
	uint64_t present_ns, presents;    /* show_try's time and count (--frame-stats) */
	uint32_t acq_index;
	/* VK_KHR_present_wait: each present's id (PID), and the stamp thread that waits for each and reads the clock:
	   (seq, ns) pairs in STAMPS, drained into the frame's grid at the machine's wakes */
	int present_wait, stamper_on, stamp_stop;
	PFN_vkWaitForPresentKHR wait_present;
	uint64_t pid, pid_waited, pid_seq[64];
	pthread_t stamper;
	pthread_mutex_t stamp_lock;
	pthread_cond_t stamp_cond;
	uint64_t stamps[64][2];
	uint32_t nstamps;
	/* headless: the shown image and its read-back copy */
	struct target out;
	struct target srgb_stage[FRAMES_IN_FLIGHT];
	VkBuffer read_buf;
	VkDeviceMemory read_mem;
	uint8_t *read_ptr;
	/* render targets, the upload buffer, the empty pipeline layout */
	struct vkp_capacity cap;
	uint64_t heap_free[VK_MAX_MEMORY_HEAPS];
	struct target img[VKP_IMAGE_SLOTS];
	uint32_t nimg;
	uint32_t img_gen[VKP_IMAGE_SLOTS];   /* how often free_slot gave each number (host_vkp_image_gen) */
	/* images freed while a frame is recording or in flight: destroyed once that slot's fence completes */
	struct target *retire[FRAMES_IN_FLIGHT];
	uint32_t nretire[FRAMES_IN_FLIGHT], capretire[FRAMES_IN_FLIGHT];
	struct target rt_pool[VKP_IMAGE_SLOTS / 2];
	uint32_t rt_pool_n;
	uint64_t rt_pool_bytes;
	struct gpu_slab_pool img_slabs;
	/* timeline-gated deferred destruction ring (image views, samplers, stream-out buffers) */
	struct gpu_defer_ring defer_ring;
	/* textures: the write-back buffer, the texture set layout */
	VkBuffer wb_buf;
	VkDeviceMemory wb_mem;
	uint8_t *wb_ptr;
	/* host_vkp_hash_later: the pixels copied into each slot's hash area (0 none), the hashes made, oldest first */
	uint32_t hash_px[FRAMES_IN_FLIGHT];
	uint64_t hashes[HASH_RING];
	uint32_t hash_head, hash_n;
	VkDescriptorSetLayout tex_layout;
	int push_descriptor, custom_border, local_read, depth_clip, color_write, fma, fma64;
	uint32_t max_push_descriptors;
	int provoking_vertex, list_restart, patch_list_restart;
	uint32_t vertex_attrib_divisor, vertex_attrib_zero_divisor, max_vertex_attrib_divisor;
	int tex_bc, tex_astc_ldr, tex_etc2; /* compressed texture features enabled on P.dev */
	int int64;                        /* shaderInt64 on: 64-bit integers in the rasterizers' shaders */
	int image_cube_array;             /* imageCubeArray on: SampledCubeArray / VK_IMAGE_VIEW_TYPE_CUBE_ARRAY */
	int float64;                      /* shaderFloat64 on: 64-bit floats in them (the GS's HLE depth) */
	int tess_shader;                  /* tessellationShader enabled on P.dev */
	int geom_shader;                  /* geometryShader enabled on P.dev */
	int mesh_shader;                  /* VK_EXT_mesh_shader (meshShader + taskShader) enabled on P.dev */
#ifdef VK_EXT_mesh_shader
	PFN_vkCmdDrawMeshTasksEXT cmd_draw_mesh_tasks;
#endif
	/* without VK_KHR_push_descriptor: each draw's textures are a set of
	   tex_pool[slot], which frame_begin empties once that slot's fence completes */
	VkDescriptorPool tex_pool[FRAMES_IN_FLIGHT];
	/* what the device takes (host_vk_on): the keys turned off, the extensions it was made with */
	uint32_t off[64], noff, prefer[64], nprefer, ext_on[32], next_on;
	uint32_t vk_on_key[128];
	uint8_t vk_on_val[128]; /* 0 = empty, 1 = off, 2 = on */
	uint32_t no_format;     /* render targets asked for with format 0 */
	VkBuffer up_buf[UPLOAD_CHUNKS];
	VkDeviceMemory up_mem[UPLOAD_CHUNKS];
	uint8_t *up_ptr[UPLOAD_CHUNKS];
	uint32_t up_chunk, up_n;          /* the chunk's bytes (a power of two), the allocations */
	uint32_t up_max_ssbo;             /* device's limits.maxStorageBufferRange */
	uint32_t up_want_local;           /* host_vkp_open's mode 16: the description never reads it back */
	uint32_t up_local;                /* 1: it is DEVICE_LOCAL memory the host writes (never reads) */
	uint32_t up_cached;               /* 1: all upload chunks have VK_MEMORY_PROPERTY_HOST_CACHED_BIT */
	uint8_t up_chunk_cached[UPLOAD_CHUNKS]; /* per-chunk VK_MEMORY_PROPERTY_HOST_CACHED_BIT */
	uint32_t up_bar_mask;             /* bit k = 1: chunk k is in BAR1 DEVICE_LOCAL memory */
	uint32_t up_gpu_end;              /* the frame's dispatches may write the upload space below this offset: they run
	                                     after the frame is recorded, so the host does not read there (0: none yet) */
	/* persistent device-local compute SSBO writeback buffer (bit 31 tags offsets into this buffer) */
	VkBuffer ssbo_buf;
	VkDeviceMemory ssbo_mem;
	uint32_t ssbo_size;
	/* lazy device-local scratch buffer for GPU depth-to-color image-mip alias copies (sized from P.cap) */
	VkBuffer depth_copy_buf;
	VkDeviceMemory depth_copy_mem;
	uint32_t depth_copy_size;
	/* GPU-staged NVDEC NV12 surface cache (4 slots x 4 MiB = 16 MiB device-local) for NVDEC -> VIC handoff */
	VkBuffer nvdec_buf;
	VkDeviceMemory nvdec_mem;
	struct {
		uint32_t valid, y_bytes, uv_bytes, y_pitch, uv_pitch, bh, gen, ch, uv_off;
		uint64_t luma_ea, luma_lim, chroma_ea, chroma_lim;
	} nvdec_slots[4];
	uint32_t nvdec_next;
	uint32_t nvdec_gen_ctr;
	/* CPU-cached scratch for texture staging when up_cached == 0 (avoids scattered WC writes & HIC WC reads) */
	uint8_t *tex_cpu_buf;
	uint32_t tex_cpu_cap;
	uint32_t tex_cpu_base;
	uint32_t tex_cpu_len;
	VkPipelineLayout layout;
	PFN_vkCmdBindVertexBuffers2 cmd_bind_vb2;
	PFN_vkCmdDrawIndirectCount cmd_draw_indirect_count;
	PFN_vkCmdDrawIndexedIndirectCount cmd_draw_indexed_indirect_count;
	uint32_t draw_indirect_first_instance;
	uint32_t multi_draw_indirect;
	uint32_t cond_render;
	uint32_t cond_active;
#if defined(VK_EXT_conditional_rendering)
	PFN_vkCmdBeginConditionalRenderingEXT cmd_begin_cond;
	PFN_vkCmdEndConditionalRenderingEXT cmd_end_cond;
#endif
	/* translated programs: set 1 = the constant banks (dynamic offsets into
	   the upload buffer); set 0 is empty without push descriptors */
	VkDescriptorSetLayout prog_layout;
	VkDescriptorPool dpool;
	VkDescriptorSet prog_set[UPLOAD_CHUNKS];
	/* the rasterizers' memory (host_vkp_raster_*): an R16_UINT storage image, the compute
	   pipelines' layout and set (0 the memory, 1 the parameters, 2 the output picture) */
	struct target raster;
	uint32_t raster_out;              /* the output picture: an image number, 0 none */
	VkDescriptorSetLayout raster_set_layout;
	VkPipelineLayout raster_layout;
	VkDescriptorPool raster_pool;
	VkDescriptorSet raster_set[UPLOAD_CHUNKS];
	VkDescriptorSet raster_recs_set[UPLOAD_CHUNKS];
	VkBuffer recs_buf;
	VkDeviceMemory recs_mem;
	uint8_t *recs_ptr;
	uint32_t recs_size;
	uint32_t recs_kind;
	uint32_t raster_data_range;        /* binding 3's bytes from a chunk's start: the chunk (make_upload
	                                      keeps a chunk within maxStorageBufferRange), less only when
	                                      that range is under UPLOAD_SIZE / UPLOAD_CHUNKS */
	VkPipeline raster_pipes[RASTER_PIPES]; /* the compute pipelines made, destroyed at close */
	uint32_t nraster_pipes;
	/* GCN compute programs (host_vkp_compute_*): set 0 = the textures and storage images, allocated
	   from dynamically grown comp_pools[slot] per dispatch with n > 0 (or comp_empty_set when n == 0;
	   frame_begin resets all allocated pools); set 1 = prog_layout */
	VkDescriptorSetLayout comp_set_layout;
	VkPipelineLayout comp_layout;
	uint32_t comp_sto_bindings;
	uint32_t frag_sto_bindings;
	int frag_sto_ok;
	VkDescriptorSetLayout frag_sto_layout;
	VkDescriptorPool frag_sto_pool[FRAMES_IN_FLIGHT];
	int sto_write_no_fmt;
	int sto_read_no_fmt;
	VkDescriptorPool comp_empty_pool;
	VkDescriptorSet comp_empty_set;
	VkDescriptorPool *comp_pools[FRAMES_IN_FLIGHT];
	uint32_t comp_pool_n[FRAMES_IN_FLIGHT];
	uint32_t comp_pool_cap[FRAMES_IN_FLIGHT];
	uint32_t comp_pool_cur[FRAMES_IN_FLIGHT];
	uint32_t comp_pool_used[FRAMES_IN_FLIGHT];
	uint32_t comp_sets[FRAMES_IN_FLIGHT];
	/* occlusion queries (ZPASS_PIXEL_CNT / SAMPLES_PASSED) */
	int occ_precise;
	VkQueryPool qpool[FRAMES_IN_FLIGHT];
	uint32_t q_used[FRAMES_IN_FLIGHT];
	uint32_t q_base[FRAMES_IN_FLIGHT];
	uint32_t q_dirty[FRAMES_IN_FLIGHT];
	uint64_t q_slot_gen[FRAMES_IN_FLIGHT];
	uint64_t q_gen;
	uint64_t q_accum;
	uint32_t q_active;
	struct {
		uint64_t accum;
		uint32_t begin[FRAMES_IN_FLIGHT];
		uint32_t end[FRAMES_IN_FLIGHT];
	} q_marks[QUERY_MARK_CAP];
	uint32_t q_mark_n;
	/* transform feedback / stream-out (set 2: bindings 8..11 SO buffers, binding 12 dynamic params) */
	int so_vertex_stores;
	VkDescriptorSetLayout so_layout;
	VkDescriptorPool so_pool[FRAMES_IN_FLIGHT];
	VkBuffer so_dummy;
	VkDeviceMemory so_dummy_mem;
	struct { VkBuffer buf; VkDeviceMemory mem; VkDeviceSize sz; } so_bufs[PRESENT_SO_BUFS];
	VkBuffer so_last_buf[4];
	uint32_t so_last_chunk;
	uint32_t so_last_slot;
	int so_last_valid;
	VkDescriptorSet so_last_set;
} P;

static void fail(const char *what, VkResult r)
{
	fprintf(stderr, "present: %s failed (%d)\n", what, (int)r);
}

static int32_t memory_type(uint32_t bits, VkMemoryPropertyFlags want)
{
	VkPhysicalDeviceMemoryProperties mp;
	uint32_t i;
	vkGetPhysicalDeviceMemoryProperties(P.pd, &mp);
	for (i = 0; i < mp.memoryTypeCount; i++)
		if ((bits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want)
			return (int32_t)i;
	return -1;
}

static int alloc_bind_type(VkMemoryRequirements *req, VkMemoryPropertyFlags want, VkDeviceMemory *mem, int32_t *out_type)
{
	VkMemoryAllocateInfo ai;
	int32_t t = memory_type(req->memoryTypeBits, want);
	VkResult r;
	if (t < 0)
		return -1;
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	ai.allocationSize = req->size;
	ai.memoryTypeIndex = (uint32_t)t;
	r = vkAllocateMemory(P.dev, &ai, NULL, mem);
	if (r != VK_SUCCESS) {
		fail("vkAllocateMemory", r);
		return -1;
	}
	if (out_type)
		*out_type = t;
	return 0;
}

static int alloc_bind(VkMemoryRequirements *req, VkMemoryPropertyFlags want, VkDeviceMemory *mem)
{
	return alloc_bind_type(req, want, mem, NULL);
}

/* a host-visible buffer of SIZE mapped at *PTR in memory of properties LOCAL (0: the host's, as make_buffer
   picks it), or -1; when OUT_CACHED is non-NULL, sets *OUT_CACHED from the bound memory type's HOST_CACHED bit */
static int make_buffer_in(VkDeviceSize size, VkBufferUsageFlags usage, VkMemoryPropertyFlags local, VkBuffer *buf,
	VkDeviceMemory *mem, uint8_t **ptr, uint8_t *out_cached);

static int make_buffer(VkDeviceSize size, VkBufferUsageFlags usage, VkBuffer *buf, VkDeviceMemory *mem,
	uint8_t **ptr)
{
	return make_buffer_in(size, usage, 0, buf, mem, ptr, NULL);
}

static int make_buffer_in(VkDeviceSize size, VkBufferUsageFlags usage, VkMemoryPropertyFlags local, VkBuffer *buf,
	VkDeviceMemory *mem, uint8_t **ptr, uint8_t *out_cached)
{
	VkBufferCreateInfo bi;
	VkMemoryRequirements req;
	int32_t mt = -1;
	void *p;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.size = size;
	bi.usage = usage;
	if (vkCreateBuffer(P.dev, &bi, NULL, buf) != VK_SUCCESS)
		return -1;
	vkGetBufferMemoryRequirements(P.dev, *buf, &req);
	if (local) {
		if (alloc_bind_type(&req, local, mem, &mt)) {
			vkDestroyBuffer(P.dev, *buf, NULL);
			*buf = VK_NULL_HANDLE;
			return -1;
		}
	} else
	/* what the host reads back is best cached (uncached reads are slow) */
	if (!((usage & VK_BUFFER_USAGE_TRANSFER_DST_BIT) &&
		    alloc_bind_type(&req, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
			    VK_MEMORY_PROPERTY_HOST_CACHED_BIT, mem, &mt) == 0) &&
	    alloc_bind_type(&req, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, mem, &mt)) {
		vkDestroyBuffer(P.dev, *buf, NULL);
		*buf = VK_NULL_HANDLE;
		return -1;
	}
	vkBindBufferMemory(P.dev, *buf, *mem, 0);
	if (ptr) {
		if (vkMapMemory(P.dev, *mem, 0, size, 0, &p) != VK_SUCCESS) {
			vkDestroyBuffer(P.dev, *buf, NULL);
			vkFreeMemory(P.dev, *mem, NULL);
			*buf = VK_NULL_HANDLE;
			*mem = VK_NULL_HANDLE;
			return -1;
		}
		*ptr = p;
	}
	if (out_cached) {
		VkPhysicalDeviceMemoryProperties mp;
		vkGetPhysicalDeviceMemoryProperties(P.pd, &mp);
		*out_cached = (mt >= 0 && (uint32_t)mt < mp.memoryTypeCount &&
			(mp.memoryTypes[mt].propertyFlags & VK_MEMORY_PROPERTY_HOST_CACHED_BIT)) ? 1u : 0u;
	}
	return 0;
}

/* the upload space at OFFSET for BYTES: its host address, NULL unless the range is in one chunk */
static uint8_t *up_at(uint32_t offset, uint32_t bytes)
{
	uint32_t k, local;
	if (P.tex_cpu_len && offset >= P.tex_cpu_base &&
	    (uint64_t)(offset - P.tex_cpu_base) + bytes <= P.tex_cpu_len)
		return P.tex_cpu_buf + (offset - P.tex_cpu_base);
	if (P.up_n == 0)
		return NULL;
	k = offset / P.up_chunk;
	local = offset % P.up_chunk;
	if (k >= P.up_n || (uint64_t)local + bytes > P.up_chunk)
		return NULL;
	return P.up_ptr[k] + local;
}

/* the chunk OFFSET falls in */
static uint32_t up_index(uint32_t offset)
{
	uint32_t k = P.up_chunk ? offset / P.up_chunk : 0;
	return k < P.up_n ? k : 0;
}

/* the upload space's allocations: UPLOAD_SIZE in one, or in chunks of half as much at each refusal */
static int make_upload(void)
{
	VkPhysicalDeviceMaintenance3Properties m3;
	VkPhysicalDeviceProperties2 pp;
	VkPhysicalDeviceMemoryProperties mp;
	VkBufferCreateInfo bi;
	VkMemoryRequirements req;
	VkBuffer probe;
	uint32_t chunk = P.cap.chunk, k, bar_cap = VKP_BAR_UPLOAD_CAP(), bar_mask = 0u;
	uint64_t bar_heap_free = 0ull;
	int32_t t, host_t = -1, local_t = -1;
	const char *why = NULL, *local_why = NULL;
	const VkMemoryPropertyFlags bar = VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT | VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
		VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
	VkMemoryPropertyFlags local = 0, cached = 0;
	VkBufferUsageFlags usage = VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT |
		VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT |
		VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT |
		VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT;
#if defined(VK_EXT_conditional_rendering)
	if (P.cond_render)
		usage |= VK_BUFFER_USAGE_CONDITIONAL_RENDERING_BIT_EXT;
#endif
	memset(&m3, 0, sizeof m3);
	m3.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MAINTENANCE_3_PROPERTIES;
	memset(&pp, 0, sizeof pp);
	pp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
	pp.pNext = &m3;
	vkGetPhysicalDeviceProperties2(P.pd, &pp);
	P.up_max_ssbo = pp.properties.limits.maxStorageBufferRange;
	if (m3.maxMemoryAllocationSize < chunk) {
		while (chunk > m3.maxMemoryAllocationSize && chunk > UPLOAD_SIZE / UPLOAD_CHUNKS)
			chunk >>= 1;
		why = "the driver's maximum allocation size";
	}
	/* a chunk binding 3 of the raster's set reaches whole (host_vkp_raster_data_range counts from a chunk's
	   start): else the offsets past maxStorageBufferRange are refused, and each frame of the second slot is
	   flushed at its first slice (lavapipe: 128 MiB of a 256 MiB chunk), so a frame's use of the space and the
	   frames submitted depend on the device */
	if (pp.properties.limits.maxStorageBufferRange < chunk) {
		while (chunk > pp.properties.limits.maxStorageBufferRange && chunk > UPLOAD_SIZE / UPLOAD_CHUNKS)
			chunk >>= 1;
		why = "the driver's maximum storage buffer range";
	}
	/* --vk-upload-chunk MB: chunks of at most that many megabytes (a power of two; for tests) */
	{
		const char *given = CTIL_N(setting)("VK_UPLOAD_CHUNK");
		if (given) {
			char *end;
			unsigned long mb = strtoul(given, &end, 10);
			if (end == given || *end || mb == 0)
				fprintf(stderr, "present: %s %s is not a number of megabytes from 1: the chunks stay %llu MB\n",
					CTIL_N(setting_said)("VK_UPLOAD_CHUNK"), given, (unsigned long long)(chunk >> 20));
			else {
				while (chunk > (2u << 20) && (chunk >> 20) > mb)
					chunk >>= 1;
				/* A smaller test chunk may require a smaller ring to fit the handle array. */
				if (UPLOAD_SIZE / chunk > UPLOAD_CHUNKS)
					P.cap.upload = chunk * UPLOAD_CHUNKS;
				if (chunk < UPLOAD_SIZE)
					why = CTIL_N(setting_said)("VK_UPLOAD_CHUNK");
			}
		}
	}
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.size = chunk;
	bi.usage = usage;
	vkGetPhysicalDeviceMemoryProperties(P.pd, &mp);
	const char *up_host = CTIL_N(setting)("VK_UPLOAD_HOST");
	int up_host_off = up_host && strcmp(up_host, "0") != 0;
	/* device memory the host writes (mode 16): a DEVICE_LOCAL | HOST_VISIBLE | HOST_COHERENT type on a heap of
	   16 x UPLOAD_SIZE or more, so the buffer is at most a sixteenth of it (a 256 MB BAR without resizable BAR
	   is not taken) */
	if (P.up_want_local && vkCreateBuffer(P.dev, &bi, NULL, &probe) == VK_SUCCESS) {
		vkGetBufferMemoryRequirements(P.dev, probe, &req);
		vkDestroyBuffer(P.dev, probe, NULL);
		host_t = memory_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
		t = memory_type(req.memoryTypeBits, bar);
		if (up_host_off)
			local_why = CTIL_N(setting_said)("VK_UPLOAD_HOST");
		else if (t < 0)
			local_why = "no DEVICE_LOCAL | HOST_VISIBLE | HOST_COHERENT memory type";
		else {
			uint32_t plan_up = UPLOAD_SIZE, plan_chunk = chunk;
			bar_heap_free = P.heap_free[mp.memoryTypes[t].heapIndex];
			vkp_bar_upload_plan(UPLOAD_SIZE, chunk, bar_cap, bar_heap_free, &plan_up, &plan_chunk, &bar_mask);
			if (bar_mask == 0u) {
				local_why = (bar_cap > 0u && bar_cap < (2u << 20))
					? "declarative BAR upload cap is below one upload chunk"
					: "the device memory the host sees cannot spare the upload budget";
			} else {
				local = bar;
				local_t = t;
				if (bar_cap > 0u && (plan_up != UPLOAD_SIZE || plan_chunk != chunk)) {
					P.cap.upload = plan_up;
					chunk = plan_chunk;
					if (chunk < UPLOAD_SIZE && !why)
						why = "declarative BAR upload cap";
				}
			}
		}
	}
	/* --vk-upload-host cached: the host memory that the CPU caches, which few devices list first */
	if (up_host && strcmp(up_host, "cached") == 0 && vkCreateBuffer(P.dev, &bi, NULL, &probe) == VK_SUCCESS) {
		vkGetBufferMemoryRequirements(P.dev, probe, &req);
		vkDestroyBuffer(P.dev, probe, NULL);
		cached = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
			VK_MEMORY_PROPERTY_HOST_CACHED_BIT;
		t = memory_type(req.memoryTypeBits, cached);
		if (t < 0) {
			cached = 0;
			t = memory_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
			fprintf(stderr, "present: %s cached: no HOST_VISIBLE | HOST_COHERENT | HOST_CACHED memory type; the upload "
				"buffer is in memory type %d, not cached\n", CTIL_N(setting_said)("VK_UPLOAD_HOST"), (int)t);
		} else {
			host_t = t;
			fprintf(stderr, "present: %s cached: the upload buffer is in cached host memory (memory type %d)\n",
				CTIL_N(setting_said)("VK_UPLOAD_HOST"), (int)t);
		}
	}
	/* the heap the upload memory comes from: one allocation at most a sixteenth of it */
	if (!local && chunk == UPLOAD_SIZE && vkCreateBuffer(P.dev, &bi, NULL, &probe) == VK_SUCCESS) {
		vkGetBufferMemoryRequirements(P.dev, probe, &req);
		vkDestroyBuffer(P.dev, probe, NULL);
		t = memory_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
		if (t >= 0 && P.heap_free[mp.memoryTypes[t].heapIndex] < 16ull * UPLOAD_SIZE) {
			chunk >>= 1;
			why = "the upload would exceed one sixteenth of the heap budget";
		}
	}
	for (;;) {
		P.up_chunk = chunk;
		VKP_STATE_SYNC();
		P.up_n = UPLOAD_SIZE / chunk;
		memset(P.up_chunk_cached, 0, sizeof P.up_chunk_cached);
		for (k = 0; k < P.up_n; k++) {
			VkMemoryPropertyFlags want = (local && (bar_mask & (1u << k))) ? local : cached;
			if (make_buffer_in(chunk, usage, want, &P.up_buf[k], &P.up_mem[k], &P.up_ptr[k],
				    &P.up_chunk_cached[k]))
				break;
		}
		if (k == P.up_n)
			break;
		while (k > 0) {
			k--;
			vkDestroyBuffer(P.dev, P.up_buf[k], NULL);
			vkFreeMemory(P.dev, P.up_mem[k], NULL);
		}
		P.up_n = 0;
		/* device memory refused: host memory, the chunk as it was */
		if (local) {
			local = 0;
			bar_mask = 0u;
			local_why = "its allocation was refused";
			continue;
		}
		if (chunk <= UPLOAD_SIZE / UPLOAD_CHUNKS)
			return -1;
		chunk >>= 1;
		why = "an allocation refused";
	}
	if (P.up_n > 1)
		fprintf(stderr, "present: the upload buffer is %u allocations of %u MB (%s)\n", (unsigned)P.up_n,
			(unsigned)(chunk >> 20), why ? why : "?");
	P.up_local = local != 0;
	P.up_bar_mask = local ? bar_mask : 0u;
	P.up_cached = P.up_n > 0u ? 1u : 0u;
	for (k = 0; k < P.up_n; k++)
		if (!P.up_chunk_cached[k]) {
			P.up_cached = 0u;
			break;
		}
	VKP_STATE_SYNC();
	{
		VkMemoryRequirements ureq;
		int32_t bt;
		vkGetBufferMemoryRequirements(P.dev, P.up_buf[0], &ureq);
		bt = memory_type(ureq.memoryTypeBits, bar);
		P.vram_visible = (bt >= 0 && !up_host_off &&
			P.heap_free[mp.memoryTypes[bt].heapIndex] >= 16ull * UPLOAD_SIZE) ? 1u : 0u;
	}
	if (P.up_want_local) {
		if (P.up_local) {
			uint32_t bar_n = 0u;
			for (k = 0; k < P.up_n; k++)
				if (P.up_bar_mask & (1u << k))
					bar_n++;
			if (bar_n < P.up_n) {
				uint32_t bar_bytes = bar_n * chunk;
				fprintf(stderr, "present: the upload buffer uses %u MB of device memory the host writes "
					"(memory type %d, heap of %llu MB, BAR cap) and spills %u MB to host memory\n",
					(unsigned)(bar_bytes >> 20), (int)local_t,
					(unsigned long long)(mp.memoryHeaps[mp.memoryTypes[local_t].heapIndex].size >> 20),
					(unsigned)((UPLOAD_SIZE - bar_bytes) >> 20));
			} else
				fprintf(stderr, "present: the upload buffer is in device memory the host writes (memory type %d, heap of "
					"%llu MB)\n", (int)local_t,
					(unsigned long long)(mp.memoryHeaps[mp.memoryTypes[local_t].heapIndex].size >> 20));
		}
		else
			fprintf(stderr, "present: the upload buffer is in host memory (memory type %d): %s\n", (int)host_t,
				local_why ? local_why : "?");
	}
	return 0;
}

static int is_depth(uint32_t format)
{
	return format == VK_FORMAT_D16_UNORM || format == VK_FORMAT_D16_UNORM_S8_UINT ||
		format == VK_FORMAT_D24_UNORM_S8_UINT || format == VK_FORMAT_D32_SFLOAT ||
		format == VK_FORMAT_D32_SFLOAT_S8_UINT || format == VK_FORMAT_X8_D24_UNORM_PACK32;
}

static int has_stencil(uint32_t format)
{
	return format == VK_FORMAT_D24_UNORM_S8_UINT || format == VK_FORMAT_D32_SFLOAT_S8_UINT ||
		format == VK_FORMAT_D16_UNORM_S8_UINT;
}

static VkImageAspectFlags aspects(uint32_t format)
{
	if (!is_depth(format))
		return VK_IMAGE_ASPECT_COLOR_BIT;
	return VK_IMAGE_ASPECT_DEPTH_BIT | (has_stencil(format) ? VK_IMAGE_ASPECT_STENCIL_BIT : 0);
}

static void layout_sync_src(VkImageLayout layout, uint32_t format,
	VkPipelineStageFlags *stage, VkAccessFlags *access)
{
	switch (layout) {
	case VK_IMAGE_LAYOUT_UNDEFINED:
		*stage = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
		*access = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL:
	case VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
		*access = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = VK_ACCESS_TRANSFER_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_PRESENT_SRC_KHR:
		*stage = VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_GENERAL:
		/* GENERAL is shared by compute storage, transfer, sampled reads, and local-read attachments */
		*stage = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_TRANSFER_WRITE_BIT;
		if (is_depth(format)) {
			*stage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
			*access |= VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
		}
		break;
	default:
		*stage = VK_PIPELINE_STAGE_ALL_COMMANDS_BIT;
		*access = VK_ACCESS_MEMORY_WRITE_BIT;
		break;
	}
}

static void layout_sync_dst(VkImageLayout layout, uint32_t format,
	VkPipelineStageFlags *stage, VkAccessFlags *access)
{
	switch (layout) {
	case VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
		*access = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL:
	case VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
		*access = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		*access = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_SHADER_READ_BIT;
		break;
	case VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		*access = VK_ACCESS_SHADER_READ_BIT;
		break;
	case VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = VK_ACCESS_TRANSFER_READ_BIT;
		break;
	case VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:
		*stage = VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = VK_ACCESS_TRANSFER_WRITE_BIT;
		break;
	case VK_IMAGE_LAYOUT_PRESENT_SRC_KHR:
		*stage = VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT;
		*access = 0;
		break;
	case VK_IMAGE_LAYOUT_GENERAL:
		*stage = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT;
		*access = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
			| VK_ACCESS_INPUT_ATTACHMENT_READ_BIT
			| VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		if (is_depth(format)) {
			*stage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
			*access |= VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT
				| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
		}
		break;
	default:
		*stage = VK_PIPELINE_STAGE_ALL_COMMANDS_BIT;
		*access = VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT;
		break;
	}
}

static void flush_img_barriers(VkCommandBuffer cb)
{
	if (P.pending_img_barrier_n == 0u)
		return;
	if (cb && cb != P.pending_barrier_cb)
		return;
	vkr_cmd_pipeline_barrier(P.pending_barrier_cb, P.pending_barrier_src_stage,
		P.pending_barrier_dst_stage, 0, 0, NULL, 0, NULL,
		P.pending_img_barrier_n, P.pending_img_barriers);
	P.pending_img_barrier_n = 0u;
	P.pending_barrier_cb = VK_NULL_HANDLE;
	P.pending_barrier_src_stage = 0;
	P.pending_barrier_dst_stage = 0;
}

static void barrier(VkCommandBuffer cb, VkImage image, uint32_t format, VkImageLayout from, VkImageLayout to)
{
	VkImageMemoryBarrier b;
	VkPipelineStageFlags src_stage, dst_stage;
	uint32_t i;
	if (from == to)
		return;
	memset(&b, 0, sizeof b);
	b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
	layout_sync_src(from, format, &src_stage, &b.srcAccessMask);
	layout_sync_dst(to, format, &dst_stage, &b.dstAccessMask);
	b.oldLayout = from;
	b.newLayout = to;
	b.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.image = image;
	b.subresourceRange.aspectMask = aspects(format);
	b.subresourceRange.levelCount = VK_REMAINING_MIP_LEVELS;
	b.subresourceRange.layerCount = VK_REMAINING_ARRAY_LAYERS;
	/* Only batch on the main recording command buffer to avoid racing with show_thread. */
	if (P.recording && cb == P.cb[P.slot]) {
		if (P.pending_img_barrier_n > 0u) {
			int need_flush = (cb != P.pending_barrier_cb ||
				P.pending_img_barrier_n >= VKP_BARRIER_BATCH_MAX ||
				src_stage != P.pending_barrier_src_stage ||
				dst_stage != P.pending_barrier_dst_stage);
			if (!need_flush) {
				for (i = 0; i < P.pending_img_barrier_n; i++) {
					if (P.pending_img_barriers[i].image == image) {
						need_flush = 1;
						break;
					}
				}
			}
			if (need_flush)
				flush_img_barriers(VK_NULL_HANDLE);
		}
		if (P.pending_img_barrier_n == 0u) {
			P.pending_barrier_cb = cb;
			P.pending_barrier_src_stage = src_stage;
			P.pending_barrier_dst_stage = dst_stage;
		}
		P.pending_img_barriers[P.pending_img_barrier_n++] = b;
		return;
	}
	vkr_cmd_pipeline_barrier(cb, src_stage, dst_stage, 0, 0, NULL, 0, NULL, 1, &b);
}

#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
/* direct present: the acquire semaphore wait is at TRANSFER_BIT, so chain UNDEFINED -> TRANSFER_DST on TRANSFER_BIT */
static void barrier_swapchain_acquire(VkCommandBuffer cb, VkImage image, uint32_t format)
{
	VkImageMemoryBarrier b;
	memset(&b, 0, sizeof b);
	b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
	b.srcAccessMask = 0;
	b.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	b.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	b.newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	b.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.image = image;
	b.subresourceRange.aspectMask = aspects(format);
	b.subresourceRange.levelCount = VK_REMAINING_MIP_LEVELS;
	b.subresourceRange.layerCount = VK_REMAINING_ARRAY_LAYERS;
	vkr_cmd_pipeline_barrier(cb, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, NULL, 0, NULL,
		1, &b);
}
#endif

static uint32_t drain_rt_pool(void);
static void destroy_image(struct target *t);

static void vk_slab_free_cb(uint64_t backing, void *ctx)
{
	(void)ctx;
	if (backing)
		vkFreeMemory(P.dev, (VkDeviceMemory)backing, NULL);
}

static int alloc_dedicated_image_mem(VkImage img, VkMemoryRequirements *req, VkDeviceMemory *out_mem)
{
	VkMemoryAllocateInfo ai;
	int32_t t = memory_type(req->memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	VkResult r;
#if defined(VK_VERSION_1_1)
	VkMemoryDedicatedAllocateInfo dai;
	memset(&dai, 0, sizeof dai);
	dai.sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO;
	dai.image = img;
#else
	(void)img;
#endif
	if (t < 0)
		return -1;
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
#if defined(VK_VERSION_1_1)
	ai.pNext = &dai;
#endif
	ai.allocationSize = req->size;
	ai.memoryTypeIndex = (uint32_t)t;
	r = vkAllocateMemory(P.dev, &ai, NULL, out_mem);
	if (r != VK_SUCCESS && drain_rt_pool() > 0u)
		r = vkAllocateMemory(P.dev, &ai, NULL, out_mem);
	if (r != VK_SUCCESS) {
		fail("vkAllocateMemory(dedicated)", r);
		return -1;
	}
	return 0;
}

static int alloc_image_mem(VkImage img, VkMemoryRequirements *req, VkDeviceMemory *out_mem,
	VkDeviceSize *out_off, struct gpu_slab_block *out_block)
{
	int requires_dedicated = 0;
	memset(out_block, 0, sizeof *out_block);
	*out_mem = VK_NULL_HANDLE;
	*out_off = 0;
#if defined(VK_VERSION_1_1)
	{
		VkImageMemoryRequirementsInfo2 info2;
		VkMemoryDedicatedRequirements ded;
		VkMemoryRequirements2 req2;
		memset(&info2, 0, sizeof info2);
		info2.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_REQUIREMENTS_INFO_2;
		info2.image = img;
		memset(&ded, 0, sizeof ded);
		ded.sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_REQUIREMENTS;
		memset(&req2, 0, sizeof req2);
		req2.sType = VK_STRUCTURE_TYPE_MEMORY_REQUIREMENTS_2;
		req2.pNext = &ded;
		vkGetImageMemoryRequirements2(P.dev, &info2, &req2);
		*req = req2.memoryRequirements;
		if (ded.requiresDedicatedAllocation)
			requires_dedicated = 1;
	}
#else
	vkGetImageMemoryRequirements(P.dev, img, req);
#endif
	if (requires_dedicated)
		return alloc_dedicated_image_mem(img, req, out_mem);
	if (req->size > 0u && req->size <= P.img_slabs.max_alloc) {
		int32_t t = memory_type(req->memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		if (t >= 0) {
			uint64_t bk = 0u;
			if (!gpu_slab_try_alloc(&P.img_slabs, (uint32_t)t, (uint64_t)req->size,
						(uint64_t)req->alignment, out_block, &bk)) {
				VkMemoryAllocateInfo ai;
				VkDeviceMemory slab_mem = VK_NULL_HANDLE;
				VkResult r;
				memset(&ai, 0, sizeof ai);
				ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
				ai.allocationSize = (VkDeviceSize)P.img_slabs.slab_size;
				ai.memoryTypeIndex = (uint32_t)t;
				r = vkAllocateMemory(P.dev, &ai, NULL, &slab_mem);
				if (r != VK_SUCCESS && drain_rt_pool() > 0u) {
					if (gpu_slab_try_alloc(&P.img_slabs, (uint32_t)t, (uint64_t)req->size,
							       (uint64_t)req->alignment, out_block, &bk)) {
						*out_mem = (VkDeviceMemory)bk;
						*out_off = (VkDeviceSize)out_block->off;
						return 0;
					}
					r = vkAllocateMemory(P.dev, &ai, NULL, &slab_mem);
				}
				if (r == VK_SUCCESS && slab_mem) {
					int si = gpu_slab_add_slab(&P.img_slabs, (uint32_t)t,
								   (uint64_t)slab_mem,
								   P.img_slabs.slab_size);
					if (si < 0 || !gpu_slab_alloc_from_slab(&P.img_slabs.slabs[si],
										(uint32_t)si,
										(uint64_t)req->size,
										(uint64_t)req->alignment,
										out_block)) {
						if (si < 0)
							vkFreeMemory(P.dev, slab_mem, NULL);
						bk = 0u;
					} else {
						bk = (uint64_t)slab_mem;
					}
				}
			}
			if (bk && out_block->active) {
				*out_mem = (VkDeviceMemory)bk;
				*out_off = (VkDeviceSize)out_block->off;
				return 0;
			}
		}
	}
	if (alloc_bind(req, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, out_mem)) {
		if (drain_rt_pool() == 0u || alloc_bind(req, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, out_mem))
			return -1;
	}
	return 0;
}

static int make_layered_image(struct target *t, uint32_t width, uint32_t height, uint32_t format,
	uint32_t layers, VkImageUsageFlags usage)
{
	VkImageCreateInfo ii;
	VkImageViewCreateInfo vi;
	VkMemoryRequirements req;
	VkResult r;
	if (layers == 0)
		layers = 1;
	memset(t, 0, sizeof *t);
	memset(&ii, 0, sizeof ii);
	ii.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	ii.flags = (is_depth(format) ? 0 : VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT) |
		   (((usage & VK_IMAGE_USAGE_STORAGE_BIT) &&
		     (format == VK_FORMAT_R8G8B8A8_SRGB || format == VK_FORMAT_B8G8R8A8_SRGB))
			    ? VK_IMAGE_CREATE_EXTENDED_USAGE_BIT
			    : 0);
	ii.imageType = VK_IMAGE_TYPE_2D;
	ii.format = (VkFormat)format;
	ii.extent.width = width;
	ii.extent.height = height;
	ii.extent.depth = 1;
	ii.mipLevels = 1;
	ii.arrayLayers = layers;
	ii.samples = VK_SAMPLE_COUNT_1_BIT;
	ii.tiling = VK_IMAGE_TILING_OPTIMAL;
	ii.usage = usage;
	ii.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	r = vkCreateImage(P.dev, &ii, NULL, &t->image);
	if (r != VK_SUCCESS && drain_rt_pool() > 0u)
		r = vkCreateImage(P.dev, &ii, NULL, &t->image);
	if (r != VK_SUCCESS) {
		fail("vkCreateImage", r);
		return -1;
	}
	{
		VkDeviceSize mem_off = 0;
		if (alloc_image_mem(t->image, &req, &t->mem, &mem_off, &t->slab_block)) {
			vkDestroyImage(P.dev, t->image, NULL);
			t->image = VK_NULL_HANDLE;
			return -1;
		}
		if (vkBindImageMemory(P.dev, t->image, t->mem, mem_off) != VK_SUCCESS) {
			destroy_image(t);
			return -1;
		}
	}
	t->mem_bytes = (uint64_t)req.size;
	t->width = width;
	t->height = height;
	t->format = format;
	t->depth = (uint32_t)is_depth(format);
	t->layout = VK_IMAGE_LAYOUT_UNDEFINED;
	t->layers = layers;
	if (!(usage & (VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT)))
		return 0;       /* a transfer image: no view */
	memset(&vi, 0, sizeof vi);
	vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	{
		VkImageViewUsageCreateInfo vu;
		if ((format == VK_FORMAT_R8G8B8A8_SRGB || format == VK_FORMAT_B8G8R8A8_SRGB) &&
		    (usage & VK_IMAGE_USAGE_STORAGE_BIT)) {
			memset(&vu, 0, sizeof vu);
			vu.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_USAGE_CREATE_INFO;
			vu.usage = usage & ~VK_IMAGE_USAGE_STORAGE_BIT;
			vi.pNext = &vu;
		}
		vi.image = t->image;
		vi.viewType = layers > 1 ? VK_IMAGE_VIEW_TYPE_2D_ARRAY : VK_IMAGE_VIEW_TYPE_2D;
		vi.format = (VkFormat)format;
		vi.subresourceRange.aspectMask = aspects(format);
		vi.subresourceRange.levelCount = 1;
		vi.subresourceRange.layerCount = layers;
		r = vkCreateImageView(P.dev, &vi, NULL, &t->view);
	}
	if (r != VK_SUCCESS) {
		fail("vkCreateImageView", r);
		return -1;
	}
	return 0;
}

static int make_image(struct target *t, uint32_t width, uint32_t height, uint32_t format, VkImageUsageFlags usage)
{
	return make_layered_image(t, width, height, format, 1, usage);
}

static void destroy_image(struct target *t)
{
	vkr_drain_before_destroy();
	if (t->layer_views) {
		uint32_t i;
		for (i = 0; i < t->layers; i++)
			if (t->layer_views[i])
				vkDestroyImageView(P.dev, t->layer_views[i], NULL);
		free(t->layer_views);
	}
	if (t->view)
		vkDestroyImageView(P.dev, t->view, NULL);
	if (t->image)
		vkDestroyImage(P.dev, t->image, NULL);
	if (t->slab_block.active)
		gpu_slab_free(&P.img_slabs, &t->slab_block);
	else if (t->mem)
		vkFreeMemory(P.dev, t->mem, NULL);
	memset(t, 0, sizeof *t);
}

static uint32_t drain_rt_pool(void)
{
	uint32_t i, freed = P.rt_pool_n;
	for (i = 0; i < P.rt_pool_n; i++)
		destroy_image(&P.rt_pool[i]);
	P.rt_pool_n = 0;
	P.rt_pool_bytes = 0;
	freed += gpu_slab_reclaim_empty(&P.img_slabs, 0, vk_slab_free_cb, NULL);
	return freed;
}

static void rt_pool_put(struct target *rt)
{
	int is_tex = ((rt->flags & 8u) != 0u);
	if (!rt->image || !rt->poolable || (!is_tex && (!rt->view || rt->extent > 1u || rt->levels > 1u)) ||
	    rt->mem_bytes > RT_POOL_MAX_BYTES) {
		destroy_image(rt);
		return;
	}
	while (P.rt_pool_n >= RT_POOL_CAP ||
	       (P.rt_pool_n > 0u && P.rt_pool_bytes + rt->mem_bytes > RT_POOL_MAX_BYTES)) {
		P.rt_pool_bytes -= P.rt_pool[0].mem_bytes;
		destroy_image(&P.rt_pool[0]);
		if (P.rt_pool_n > 1u)
			memmove(&P.rt_pool[0], &P.rt_pool[1], (P.rt_pool_n - 1u) * sizeof P.rt_pool[0]);
		P.rt_pool_n--;
		memset(&P.rt_pool[P.rt_pool_n], 0, sizeof P.rt_pool[0]);
	}
	P.rt_pool[P.rt_pool_n++] = *rt;
	P.rt_pool_bytes += rt->mem_bytes;
	memset(rt, 0, sizeof *rt);
}

enum {
	VKP_DEFER_VIEW = 1u,
	VKP_DEFER_SAMPLER = 2u,
	VKP_DEFER_SO_BUF = 3u,
	VKP_DEFER_PBUF = 4u
};

static void vkp_defer_free_cb(void *ctx, const struct gpu_defer_entry *e)
{
	(void)ctx;
	if (!P.dev || !e)
		return;
	if (e->kind == VKP_DEFER_VIEW) {
		if (e->u0)
			vkDestroyImageView(P.dev, (VkImageView)(uintptr_t)e->u0, NULL);
	} else if (e->kind == VKP_DEFER_SAMPLER) {
		if (e->u0)
			vkDestroySampler(P.dev, (VkSampler)(uintptr_t)e->u0, NULL);
	} else if (e->kind == VKP_DEFER_SO_BUF || e->kind == VKP_DEFER_PBUF) {
		if (e->u0)
			vkDestroyBuffer(P.dev, (VkBuffer)(uintptr_t)e->u0, NULL);
		if (e->u1)
			vkFreeMemory(P.dev, (VkDeviceMemory)(uintptr_t)e->u1, NULL);
	}
}

static void vkp_pbuf_destroy_cb(uint64_t handle, uint32_t slab_idx, uint64_t slab_off, uint64_t size, void *ctx)
{
	(void)slab_idx;
	(void)size;
	(void)ctx;
	if (!P.dev)
		return;
	if (handle)
		vkDestroyBuffer(P.dev, (VkBuffer)(uintptr_t)handle, NULL);
	if (slab_off)
		vkFreeMemory(P.dev, (VkDeviceMemory)(uintptr_t)slab_off, NULL);
}

static void vkp_reclaim_deferred(void)
{
	if (P.has_timeline && P.timeline_sem) {
		uint64_t done = 0;
		if (vkGetSemaphoreCounterValue(P.dev, P.timeline_sem, &done) == VK_SUCCESS)
			gpu_timeline_note_completed(&P.tl, done);
	}
	gpu_defer_reclaim(&P.defer_ring, gpu_timeline_completed(&P.tl), vkp_defer_free_cb, NULL);
	pbuf_pool_drain(&P.pbuf_pool, gpu_timeline_completed(&P.tl), vkp_pbuf_destroy_cb, NULL);
}

static void drain_retire(uint32_t s)
{
	uint32_t i;
	for (i = 0; i < P.nretire[s]; i++)
		rt_pool_put(&P.retire[s][i]);
	P.nretire[s] = 0;
	vkp_reclaim_deferred();
}

static void drain_all_retire(void) { uint32_t i; for (i = 0; i < FRAMES_IN_FLIGHT; i++) drain_retire(i); }

static uint32_t active_retire_slot(void)
{
	if (P.recording)
		return P.slot;
	if (P.last_submit_slot < FRAMES_IN_FLIGHT && P.submitted[P.last_submit_slot])
		return P.last_submit_slot;
	return gpu_slot_newest(&P.sr, P.submitted, FRAMES_IN_FLIGHT, P.slot);
}

static void retire_or_destroy_image_view(VkDevice dev, VkImageView v, const VkAllocationCallbacks *alloc)
{
	uint64_t ticket;
	if (!v)
		return;
	if (!P.open || dev != P.dev || alloc || (!P.recording && !gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT))) {
		vkr_drain_before_destroy();
		vkDestroyImageView(dev, v, alloc);
		return;
	}
	ticket = gpu_timeline_defer_ticket(&P.tl, P.recording);
	if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_VIEW, 0u, (uint64_t)(uintptr_t)v, 0u, NULL) != 0) {
		vkp_reclaim_deferred();
		if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_VIEW, 0u, (uint64_t)(uintptr_t)v, 0u, NULL) != 0) {
			if (P.recording)
				CTIL_N(host_vkp_flush)();
			device_wait_idle();
			drain_all_retire();
			gpu_defer_drain_all(&P.defer_ring, vkp_defer_free_cb, NULL);
			vkDestroyImageView(dev, v, alloc);
		}
	}
}

static void retire_or_destroy_sampler(VkDevice dev, VkSampler smp, const VkAllocationCallbacks *alloc)
{
	uint64_t ticket;
	if (!smp)
		return;
	if (!P.open || dev != P.dev || alloc || (!P.recording && !gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT))) {
		vkr_drain_before_destroy();
		vkDestroySampler(dev, smp, alloc);
		return;
	}
	ticket = gpu_timeline_defer_ticket(&P.tl, P.recording);
	if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_SAMPLER, 0u, (uint64_t)(uintptr_t)smp, 0u, NULL) != 0) {
		vkp_reclaim_deferred();
		if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_SAMPLER, 0u, (uint64_t)(uintptr_t)smp, 0u, NULL) != 0) {
			if (P.recording)
				CTIL_N(host_vkp_flush)();
			device_wait_idle();
			drain_all_retire();
			gpu_defer_drain_all(&P.defer_ring, vkp_defer_free_cb, NULL);
			vkDestroySampler(dev, smp, alloc);
		}
	}
}

static uint64_t hash_rgb(const uint8_t *p, uint32_t pixels);

/* a hash made (host_vkp_hash_later), after those before it; a full ring forgets its oldest */
static void hash_push(uint64_t h)
{
	if (P.hash_n == HASH_RING) {
		P.hash_head = (P.hash_head + 1) % HASH_RING;
		P.hash_n--;
	}
	P.hashes[(P.hash_head + P.hash_n) % HASH_RING] = h;
	P.hash_n++;
	VKP_STATE_SYNC();
}

/* Retire a fenced slot or discard a failed submission. Never wait on an unsubmitted query. */
static void slot_done(uint32_t s, int submit_ok)
{
	drain_retire(s);
	if (P.qpool[s] && P.q_used[s] > 0) {
		uint32_t j;
		if (submit_ok) {
			uint32_t min_off = P.q_used[s];
			int need_accum = (P.q_slot_gen[s] == P.q_gen && P.q_base[s] < P.q_used[s]);
			if (need_accum && P.q_base[s] < min_off)
				min_off = P.q_base[s];
			for (j = 0; j < P.q_mark_n; j++) {
				if (P.q_marks[j].begin[s] < P.q_marks[j].end[s] && P.q_marks[j].begin[s] < min_off)
					min_off = P.q_marks[j].begin[s];
			}
			if (min_off < P.q_used[s]) {
				uint32_t off = min_off;
				uint32_t rem = P.q_used[s] - off;
				uint64_t vals[256];
				int got = 0;
				while (rem > 0) {
					uint32_t chunk = rem > 256u ? 256u : rem;
					if (vkGetQueryPoolResults(P.dev, P.qpool[s], off, chunk,
								  (size_t)chunk * sizeof(uint64_t), vals, sizeof(uint64_t),
								  VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT) == VK_SUCCESS) {
						uint32_t k;
						if (need_accum && P.q_base[s] < off + chunk) {
							uint32_t lo = P.q_base[s] > off ? P.q_base[s] - off : 0u;
							for (k = lo; k < chunk; k++)
								P.q_accum += vals[k];
							got = 1;
						}
						for (j = 0; j < P.q_mark_n; j++) {
							uint32_t mb = P.q_marks[j].begin[s];
							uint32_t me = P.q_marks[j].end[s];
							if (mb < me && mb < off + chunk && me > off) {
								uint32_t lo = mb > off ? mb - off : 0u;
								uint32_t hi = me < off + chunk ? me - off : chunk;
								for (k = lo; k < hi; k++)
									P.q_marks[j].accum += vals[k];
							}
						}
					}
					off += chunk;
					rem -= chunk;
				}
				if (got)
					VKP_STATE_SYNC();
			}
		}
		for (j = 0; j < P.q_mark_n; j++) {
			P.q_marks[j].begin[s] = 0;
			P.q_marks[j].end[s] = 0;
		}
		P.q_used[s] = 0;
		P.q_base[s] = 0;
		P.q_dirty[s] = 1;
	}
	if (P.hash_px[s]) {
		hash_push(submit_ok ? hash_rgb(P.wb_ptr + HASH_AREA(s), P.hash_px[s]) : 0);
		P.hash_px[s] = 0;
	}
}

/* run one command buffer to completion (set-up work outside frames) */
static VkCommandBuffer one_shot_begin(void)
{
	VkCommandBufferAllocateInfo ai;
	VkCommandBufferBeginInfo bi;
	VkCommandBuffer cb;
	vkr_drain_before_destroy();
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	ai.commandPool = P.pool;
	ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	ai.commandBufferCount = 1;
	if (vkAllocateCommandBuffers(P.dev, &ai, &cb) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	vkBeginCommandBuffer(cb, &bi);
	return cb;
}

static void one_shot_end(VkCommandBuffer cb)
{
	VkSubmitInfo si;
	VkResult r;
	(void)async_rec_drain(&P.rec_q);
	vkEndCommandBuffer(cb);
	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &cb;
	pthread_mutex_lock(&queue_lock);
	r = vkQueueSubmit(P.queue, 1, &si, P.one_shot_fence);
	pthread_mutex_unlock(&queue_lock);
	if (r == VK_SUCCESS) {
		vkWaitForFences(P.dev, 1, &P.one_shot_fence, VK_TRUE, UINT64_MAX);
		vkResetFences(P.dev, 1, &P.one_shot_fence);
	} else {
		fail("vkQueueSubmit (one_shot)", r);
	}
	vkFreeCommandBuffers(P.dev, P.pool, 1, &cb);
}

static VkResult queue_submit(const VkSubmitInfo *si, VkFence fence)
{
	VkResult r;
	pthread_mutex_lock(&queue_lock);
	r = vkQueueSubmit(P.queue, 1, si, fence);
	pthread_mutex_unlock(&queue_lock);
	return r;
}

static VkResult vkp_submit_slot(uint32_t s, const VkSubmitInfo *base_si, uint64_t ticket)
{
	VkSubmitInfo si;
	VkTimelineSemaphoreSubmitInfo tsi;
	VkSemaphore sig_sems[CTIL_WIN_N + 1];
	uint64_t sig_vals[CTIL_WIN_N + 1];
	uint32_t i, nsig;
	if (!P.has_timeline || !P.timeline_sem || ticket == 0)
		return queue_submit(base_si, P.fence[s]);
	si = *base_si;
	nsig = si.signalSemaphoreCount;
	if (nsig > CTIL_WIN_N)
		nsig = CTIL_WIN_N;
	for (i = 0; i < nsig; i++) {
		sig_sems[i] = si.pSignalSemaphores[i];
		sig_vals[i] = 0; /* binary signal semaphores use dummy 0 value per Vulkan spec */
	}
	sig_sems[nsig] = P.timeline_sem;
	sig_vals[nsig] = ticket;
	nsig++;
	memset(&tsi, 0, sizeof tsi);
	tsi.sType = VK_STRUCTURE_TYPE_TIMELINE_SEMAPHORE_SUBMIT_INFO;
	tsi.pNext = si.pNext;
	tsi.waitSemaphoreValueCount = 0;
	tsi.pWaitSemaphoreValues = NULL;
	tsi.signalSemaphoreValueCount = nsig;
	tsi.pSignalSemaphoreValues = sig_vals;
	si.pNext = &tsi;
	si.signalSemaphoreCount = nsig;
	si.pSignalSemaphores = sig_sems;
	return queue_submit(&si, VK_NULL_HANDLE);
}

static int vkp_wait_slot_done(uint32_t s)
{
	uint64_t ticket = P.slot_ticket[s];
	if (!P.has_timeline || !P.timeline_sem) {
		int ok = (vkWaitForFences(P.dev, 1, &P.fence[s], VK_TRUE, UINT64_MAX) == VK_SUCCESS);
		if (ok) {
			vkResetFences(P.dev, 1, &P.fence[s]);
			gpu_timeline_note_wait(&P.tl, ticket);
		}
		P.slot_ticket[s] = 0;
		return ok;
	}
	if (ticket == 0)
		return 1;
	if (!gpu_timeline_is_done(&P.tl, ticket)) {
		uint64_t done = 0;
		if (vkGetSemaphoreCounterValue(P.dev, P.timeline_sem, &done) == VK_SUCCESS)
			gpu_timeline_note_completed(&P.tl, done);
		if (!gpu_timeline_is_done(&P.tl, ticket)) {
			VkSemaphoreWaitInfo wi;
			VkResult wr;
			memset(&wi, 0, sizeof wi);
			wi.sType = VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO;
			wi.semaphoreCount = 1;
			wi.pSemaphores = &P.timeline_sem;
			wi.pValues = &ticket;
			wr = vkWaitSemaphores(P.dev, &wi, UINT64_MAX);
			if (wr != VK_SUCCESS) {
				P.slot_ticket[s] = 0;
				return 0;
			}
			gpu_timeline_note_wait(&P.tl, ticket);
		}
	}
	P.slot_ticket[s] = 0;
	return 1;
}

static int vkp_rec_exec(void *ctx, uint32_t op, const void *payload,
			uint32_t bytes, uint64_t milestone_seq)
{
	const uint8_t *raw = (const uint8_t *)payload;
	(void)ctx;
	(void)bytes;
	(void)milestone_seq;
	switch (op) {
	case VKR_OP_BEGIN_CB: {
		const struct vkr_begin_cb *p = (const struct vkr_begin_cb *)payload;
		VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)p->cb;
		VkCommandBufferBeginInfo bi;
		vkResetCommandBuffer(cb, (VkCommandBufferResetFlags)p->reset_flags);
		memset(&bi, 0, sizeof bi);
		bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		bi.flags = (VkCommandBufferUsageFlags)p->begin_flags;
		vkBeginCommandBuffer(cb, &bi);
		return 0;
	}
	case VKR_OP_END_SUBMIT: {
		const struct vkr_end_submit *p = (const struct vkr_end_submit *)payload;
		VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)p->cb;
		VkSubmitInfo si;
		VkResult r;
		r = vkEndCommandBuffer(cb);
		if (r != VK_SUCCESS) {
			if (p->slot < FRAMES_IN_FLIGHT)
				__atomic_store_n(&P.slot_submit_ok[p->slot], 0, __ATOMIC_RELEASE);
			fail("vkEndCommandBuffer", r);
			return -1;
		}
		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		si.commandBufferCount = 1;
		si.pCommandBuffers = &cb;
		r = vkp_submit_slot(p->slot, &si, p->ticket);
		if (p->slot < FRAMES_IN_FLIGHT)
			__atomic_store_n(&P.slot_submit_ok[p->slot], (r == VK_SUCCESS) ? 1 : 0, __ATOMIC_RELEASE);
		if (r != VK_SUCCESS) {
			fail("vkQueueSubmit", r);
			return -1;
		}
#ifdef PRESENT_WINDOW
		if (p->notify_shower) {
			__atomic_store_n(&P.t_end, p->t_end, __ATOMIC_RELEASE);
			handover_put(&P.hand);
		}
#endif
		return 0;
	}
	case VKR_OP_SET_VIEWPORT: {
		const struct vkr_first_count *p = (const struct vkr_first_count *)payload;
		vkCmdSetViewport((VkCommandBuffer)(uintptr_t)p->cb, p->first, p->count,
			(const VkViewport *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_SET_SCISSOR: {
		const struct vkr_first_count *p = (const struct vkr_first_count *)payload;
		vkCmdSetScissor((VkCommandBuffer)(uintptr_t)p->cb, p->first, p->count,
			(const VkRect2D *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_SET_DYN_U32: {
		const struct vkr_dyn_u32 *p = (const struct vkr_dyn_u32 *)payload;
		VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)p->cb;
		switch (p->kind) {
		case VKR_DYN_DEPTH_TEST_ENABLE:
			vkCmdSetDepthTestEnable(cb, p->val);
			break;
		case VKR_DYN_DEPTH_WRITE_ENABLE:
			vkCmdSetDepthWriteEnable(cb, p->val);
			break;
		case VKR_DYN_DEPTH_COMPARE_OP:
			vkCmdSetDepthCompareOp(cb, (VkCompareOp)p->val);
			break;
		case VKR_DYN_CULL_MODE:
			vkCmdSetCullMode(cb, p->val);
			break;
		case VKR_DYN_FRONT_FACE:
			vkCmdSetFrontFace(cb, (VkFrontFace)p->val);
			break;
		default:
			break;
		}
		return 0;
	}
	case VKR_OP_SET_STENCIL_REF: {
		const struct vkr_stencil_ref *p = (const struct vkr_stencil_ref *)payload;
		vkCmdSetStencilReference((VkCommandBuffer)(uintptr_t)p->cb, p->face_mask, p->ref);
		return 0;
	}
	case VKR_OP_SET_BLEND_CONSTS: {
		const struct vkr_blend_consts *p = (const struct vkr_blend_consts *)payload;
		vkCmdSetBlendConstants((VkCommandBuffer)(uintptr_t)p->cb, p->bc);
		return 0;
	}
#if XSPE_VK_HAS_EXT_EXTENDED_DYNAMIC_STATE3
	case VKR_OP_SET_COLOR_BLEND_EQ_EXT: {
		const struct vkr_color_blend_eq_ext *p = (const struct vkr_color_blend_eq_ext *)payload;
		if (p->fn)
			p->fn((VkCommandBuffer)(uintptr_t)p->cb, p->first, p->count,
				(const VkColorBlendEquationEXT *)(raw + sizeof *p));
		return 0;
	}
#endif
	case VKR_OP_BIND_PIPELINE: {
		const struct vkr_bind_pipeline *p = (const struct vkr_bind_pipeline *)payload;
		vkCmdBindPipeline((VkCommandBuffer)(uintptr_t)p->cb,
			(VkPipelineBindPoint)p->bind_point, vkr_unpack_handle(VkPipeline, p->pipeline));
		return 0;
	}
	case VKR_OP_BIND_VERTEX_BUFFERS: {
		const struct vkr_first_count *p = (const struct vkr_first_count *)payload;
		uint64_t b_bytes = (uint64_t)p->count * (uint64_t)sizeof(VkBuffer);
		uint64_t o_off = vkr_align8_u64((uint64_t)sizeof *p + b_bytes);
		vkCmdBindVertexBuffers((VkCommandBuffer)(uintptr_t)p->cb, p->first, p->count,
			(const VkBuffer *)(raw + sizeof *p),
			(const VkDeviceSize *)(raw + (size_t)o_off));
		return 0;
	}
	case VKR_OP_BIND_VERTEX_BUFFERS2: {
		const struct vkr_bind_vb2 *p = (const struct vkr_bind_vb2 *)payload;
		VkBuffer buf = vkr_unpack_handle(VkBuffer, p->buffer);
		VkDeviceSize off = (VkDeviceSize)p->offset;
		VkDeviceSize sz = (VkDeviceSize)p->size;
		VkDeviceSize st = (VkDeviceSize)p->stride;
		if (p->fn)
			p->fn((VkCommandBuffer)(uintptr_t)p->cb, p->first, 1u, &buf, &off,
				p->has_size ? &sz : NULL, p->has_stride ? &st : NULL);
		return 0;
	}
	case VKR_OP_BIND_INDEX_BUFFER: {
		const struct vkr_bind_ib *p = (const struct vkr_bind_ib *)payload;
		vkCmdBindIndexBuffer((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkBuffer, p->buffer), (VkDeviceSize)p->offset,
			(VkIndexType)p->index_type);
		return 0;
	}
	case VKR_OP_BEGIN_RENDERING: {
		const struct vkr_begin_rendering *p = (const struct vkr_begin_rendering *)payload;
		const VkRenderingAttachmentInfo *atts = (const VkRenderingAttachmentInfo *)(raw + sizeof *p);
		VkRenderingInfo info = p->info;
		uint32_t idx = 0u;
		info.pColorAttachments = info.colorAttachmentCount > 0u ? atts : NULL;
		idx += info.colorAttachmentCount;
		info.pDepthAttachment = p->has_depth ? (atts + idx++) : NULL;
		info.pStencilAttachment = p->has_stencil ? (atts + idx++) : NULL;
		vkCmdBeginRendering((VkCommandBuffer)(uintptr_t)p->cb, &info);
		return 0;
	}
	case VKR_OP_END_RENDERING: {
		const struct vkr_cb_only *p = (const struct vkr_cb_only *)payload;
		vkCmdEndRendering((VkCommandBuffer)(uintptr_t)p->cb);
		return 0;
	}
	case VKR_OP_DRAW: {
		const struct vkr_draw *p = (const struct vkr_draw *)payload;
		vkCmdDraw((VkCommandBuffer)(uintptr_t)p->cb, p->vcount, p->icount, p->first_v, p->first_i);
		return 0;
	}
	case VKR_OP_DRAW_INDEXED: {
		const struct vkr_draw_indexed *p = (const struct vkr_draw_indexed *)payload;
		vkCmdDrawIndexed((VkCommandBuffer)(uintptr_t)p->cb, p->icount, p->inst_count,
			p->first_idx, p->voff, p->first_inst);
		return 0;
	}
	case VKR_OP_DRAW_INDIRECT: {
		const struct vkr_draw_indirect *p = (const struct vkr_draw_indirect *)payload;
		if (p->indexed)
			vkCmdDrawIndexedIndirect((VkCommandBuffer)(uintptr_t)p->cb,
				vkr_unpack_handle(VkBuffer, p->buffer), (VkDeviceSize)p->offset,
				p->draw_count, p->stride);
		else
			vkCmdDrawIndirect((VkCommandBuffer)(uintptr_t)p->cb,
				vkr_unpack_handle(VkBuffer, p->buffer), (VkDeviceSize)p->offset,
				p->draw_count, p->stride);
		return 0;
	}
	case VKR_OP_DRAW_INDIRECT_COUNT: {
		const struct vkr_draw_indirect_count *p = (const struct vkr_draw_indirect_count *)payload;
		if (p->fn)
			p->fn((VkCommandBuffer)(uintptr_t)p->cb, vkr_unpack_handle(VkBuffer, p->buffer),
				(VkDeviceSize)p->offset, vkr_unpack_handle(VkBuffer, p->count_buf),
				(VkDeviceSize)p->count_off, p->max_draws, p->stride);
		return 0;
	}
#ifdef VK_EXT_mesh_shader
	case VKR_OP_DRAW_MESH_TASKS: {
		const struct vkr_draw_mesh_tasks *p = (const struct vkr_draw_mesh_tasks *)payload;
		if (p->fn)
			p->fn((VkCommandBuffer)(uintptr_t)p->cb, p->gx, p->gy, p->gz);
		return 0;
	}
#endif
	case VKR_OP_CLEAR_ATTACHMENTS: {
		const struct vkr_clear_attachments *p = (const struct vkr_clear_attachments *)payload;
		uint64_t a_bytes = (uint64_t)p->att_count * (uint64_t)sizeof(VkClearAttachment);
		uint64_t r_off = vkr_align8_u64((uint64_t)sizeof *p + a_bytes);
		vkCmdClearAttachments((VkCommandBuffer)(uintptr_t)p->cb, p->att_count,
			(const VkClearAttachment *)(raw + sizeof *p), p->rect_count,
			(const VkClearRect *)(raw + (size_t)r_off));
		return 0;
	}
	case VKR_OP_BIND_DESC_SETS: {
		const struct vkr_bind_desc_sets *p = (const struct vkr_bind_desc_sets *)payload;
		uint64_t s_bytes = (uint64_t)p->set_count * (uint64_t)sizeof(VkDescriptorSet);
		uint64_t d_off = vkr_align8_u64((uint64_t)sizeof *p + s_bytes);
		vkCmdBindDescriptorSets((VkCommandBuffer)(uintptr_t)p->cb,
			(VkPipelineBindPoint)p->bind_point, vkr_unpack_handle(VkPipelineLayout, p->layout),
			p->first_set, p->set_count,
			p->set_count ? (const VkDescriptorSet *)(raw + sizeof *p) : NULL,
			p->dyn_count,
			p->dyn_count ? (const uint32_t *)(raw + (size_t)d_off) : NULL);
		return 0;
	}
	case VKR_OP_PUSH_DESC_SET: {
		const struct vkr_push_desc_set *p = (const struct vkr_push_desc_set *)payload;
		uint64_t w_bytes = (uint64_t)p->write_count * (uint64_t)sizeof(VkWriteDescriptorSet);
		uint64_t i_off = vkr_align8_u64((uint64_t)sizeof *p + w_bytes);
		uint64_t i_bytes = (uint64_t)p->img_count * (uint64_t)sizeof(VkDescriptorImageInfo);
		uint64_t b_off = vkr_align8_u64(i_off + i_bytes);
		uint64_t b_bytes = (uint64_t)p->buf_count * (uint64_t)sizeof(VkDescriptorBufferInfo);
		uint64_t t_off = vkr_align8_u64(b_off + b_bytes);
		const VkWriteDescriptorSet *ws = (const VkWriteDescriptorSet *)(raw + sizeof *p);
		const VkDescriptorImageInfo *ii = (const VkDescriptorImageInfo *)(raw + (size_t)i_off);
		const VkDescriptorBufferInfo *bi = (const VkDescriptorBufferInfo *)(raw + (size_t)b_off);
		const VkBufferView *ti = (const VkBufferView *)(raw + (size_t)t_off);
		VkWriteDescriptorSet stack_w[32];
		VkWriteDescriptorSet *wbuf = p->write_count <= 32u ? stack_w
			: (VkWriteDescriptorSet *)malloc((size_t)p->write_count * sizeof *wbuf);
		uint32_t i, ic = 0u, bc = 0u, tc = 0u;
		if (!wbuf)
			return -1;
		for (i = 0u; i < p->write_count; i++) {
			int k = vkr_desc_write_kind(ws[i].descriptorType);
			uint32_t dc = ws[i].descriptorCount;
			wbuf[i] = ws[i];
			if (dc == 0u)
				continue;
			if (k == 1) {
				wbuf[i].pImageInfo = ii + ic;
				ic += dc;
			} else if (k == 2) {
				wbuf[i].pBufferInfo = bi + bc;
				bc += dc;
			} else if (k == 3) {
				wbuf[i].pTexelBufferView = ti + tc;
				tc += dc;
			}
		}
		if (p->fn)
			p->fn((VkCommandBuffer)(uintptr_t)p->cb, (VkPipelineBindPoint)p->bind_point,
				vkr_unpack_handle(VkPipelineLayout, p->layout), p->set, p->write_count, wbuf);
		if (wbuf != stack_w)
			free(wbuf);
		return 0;
	}
	case VKR_OP_PIPELINE_BARRIER: {
		const struct vkr_pipeline_barrier *p = (const struct vkr_pipeline_barrier *)payload;
		uint64_t m_bytes = (uint64_t)p->mb_count * (uint64_t)sizeof(VkMemoryBarrier);
		uint64_t b_off = vkr_align8_u64((uint64_t)sizeof *p + m_bytes);
		uint64_t b_bytes = (uint64_t)p->bmb_count * (uint64_t)sizeof(VkBufferMemoryBarrier);
		uint64_t i_off = vkr_align8_u64(b_off + b_bytes);
		vkCmdPipelineBarrier((VkCommandBuffer)(uintptr_t)p->cb,
			(VkPipelineStageFlags)p->src_stage, (VkPipelineStageFlags)p->dst_stage,
			(VkDependencyFlags)p->dep_flags,
			p->mb_count, p->mb_count ? (const VkMemoryBarrier *)(raw + sizeof *p) : NULL,
			p->bmb_count, p->bmb_count ? (const VkBufferMemoryBarrier *)(raw + (size_t)b_off) : NULL,
			p->imb_count, p->imb_count ? (const VkImageMemoryBarrier *)(raw + (size_t)i_off) : NULL);
		return 0;
	}
	case VKR_OP_COPY_BUFFER: {
		const struct vkr_copy_buffer *p = (const struct vkr_copy_buffer *)payload;
		vkCmdCopyBuffer((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkBuffer, p->src), vkr_unpack_handle(VkBuffer, p->dst),
			p->count, (const VkBufferCopy *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_COPY_IMAGE: {
		const struct vkr_copy_image *p = (const struct vkr_copy_image *)payload;
		vkCmdCopyImage((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkImage, p->src), (VkImageLayout)p->src_layout,
			vkr_unpack_handle(VkImage, p->dst), (VkImageLayout)p->dst_layout,
			p->count, (const VkImageCopy *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_COPY_BUF_TO_IMG: {
		const struct vkr_copy_buf_img *p = (const struct vkr_copy_buf_img *)payload;
		vkCmdCopyBufferToImage((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkBuffer, p->src), vkr_unpack_handle(VkImage, p->dst),
			(VkImageLayout)p->layout, p->count,
			(const VkBufferImageCopy *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_COPY_IMG_TO_BUF: {
		const struct vkr_copy_buf_img *p = (const struct vkr_copy_buf_img *)payload;
		vkCmdCopyImageToBuffer((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkImage, p->src), (VkImageLayout)p->layout,
			vkr_unpack_handle(VkBuffer, p->dst), p->count,
			(const VkBufferImageCopy *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_BLIT_IMAGE: {
		const struct vkr_blit_image *p = (const struct vkr_blit_image *)payload;
		vkCmdBlitImage((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkImage, p->src), (VkImageLayout)p->src_layout,
			vkr_unpack_handle(VkImage, p->dst), (VkImageLayout)p->dst_layout,
			p->count, (const VkImageBlit *)(raw + sizeof *p), (VkFilter)p->filter);
		return 0;
	}
	case VKR_OP_FILL_BUFFER: {
		const struct vkr_fill_buffer *p = (const struct vkr_fill_buffer *)payload;
		vkCmdFillBuffer((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkBuffer, p->dst), (VkDeviceSize)p->offset,
			(VkDeviceSize)p->size, p->data);
		return 0;
	}
	case VKR_OP_CLEAR_COLOR_IMAGE: {
		const struct vkr_clear_color_image *p = (const struct vkr_clear_color_image *)payload;
		vkCmdClearColorImage((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkImage, p->img), (VkImageLayout)p->layout,
			&p->color, p->count, (const VkImageSubresourceRange *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_CLEAR_DS_IMAGE: {
		const struct vkr_clear_ds_image *p = (const struct vkr_clear_ds_image *)payload;
		vkCmdClearDepthStencilImage((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkImage, p->img), (VkImageLayout)p->layout,
			&p->ds, p->count, (const VkImageSubresourceRange *)(raw + sizeof *p));
		return 0;
	}
	case VKR_OP_DISPATCH: {
		const struct vkr_dispatch *p = (const struct vkr_dispatch *)payload;
		vkCmdDispatch((VkCommandBuffer)(uintptr_t)p->cb, p->gx, p->gy, p->gz);
		return 0;
	}
	case VKR_OP_DISPATCH_INDIRECT: {
		const struct vkr_dispatch_indirect *p = (const struct vkr_dispatch_indirect *)payload;
		vkCmdDispatchIndirect((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkBuffer, p->buf), (VkDeviceSize)p->offset);
		return 0;
	}
	case VKR_OP_QUERY_OP: {
		const struct vkr_query_op *p = (const struct vkr_query_op *)payload;
		VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)p->cb;
		VkQueryPool pool = vkr_unpack_handle(VkQueryPool, p->pool);
		if (p->kind == VKR_QUERY_RESET)
			vkCmdResetQueryPool(cb, pool, p->query, p->count);
		else if (p->kind == VKR_QUERY_BEGIN)
			vkCmdBeginQuery(cb, pool, p->query, (VkQueryControlFlags)p->flags);
		else
			vkCmdEndQuery(cb, pool, p->query);
		return 0;
	}
	case VKR_OP_COPY_QUERY_RESULTS: {
		const struct vkr_copy_query_results *p = (const struct vkr_copy_query_results *)payload;
		vkCmdCopyQueryPoolResults((VkCommandBuffer)(uintptr_t)p->cb,
			vkr_unpack_handle(VkQueryPool, p->pool), p->first, p->count,
			vkr_unpack_handle(VkBuffer, p->dst_buf), (VkDeviceSize)p->dst_off,
			(VkDeviceSize)p->stride, (VkQueryResultFlags)p->flags);
		return 0;
	}
#if defined(VK_EXT_conditional_rendering)
	case VKR_OP_COND_RENDER: {
		const struct vkr_cond_render *p = (const struct vkr_cond_render *)payload;
		if (p->begin) {
			VkConditionalRenderingBeginInfoEXT bi;
			memset(&bi, 0, sizeof bi);
			bi.sType = VK_STRUCTURE_TYPE_CONDITIONAL_RENDERING_BEGIN_INFO_EXT;
			bi.buffer = vkr_unpack_handle(VkBuffer, p->buf);
			bi.offset = (VkDeviceSize)p->offset;
			bi.flags = (VkConditionalRenderingFlagsEXT)p->flags;
			if (p->fn_begin)
				p->fn_begin((VkCommandBuffer)(uintptr_t)p->cb, &bi);
		} else {
			if (p->fn_end)
				p->fn_end((VkCommandBuffer)(uintptr_t)p->cb);
		}
		return 0;
	}
#endif
	default:
		return 0;
	}
}

static int vkp_enqueue_end_submit(uint32_t s, int notify_shower, uint64_t t_end, uint64_t *out_seq)
{
	uint64_t ticket = gpu_timeline_next(&P.tl);
	VkCommandBuffer cb = P.cb[s];
	P.slot_ticket[s] = ticket;
	__atomic_store_n(&P.slot_submit_ok[s], 0, __ATOMIC_RELAXED);
	if (out_seq)
		*out_seq = 0u;
	if (vkr_active_for(cb)) {
		struct vkr_end_submit *p = (struct vkr_end_submit *)async_rec_reserve(
			&P.rec_q, VKR_OP_END_SUBMIT, (uint32_t)sizeof *p);
		if (p) {
			uint64_t seq;
			p->cb = (uint64_t)(uintptr_t)cb;
			p->t_end = t_end;
			p->ticket = ticket;
			p->slot = s;
			p->notify_shower = notify_shower ? 1u : 0u;
			seq = async_rec_commit_milestone(&P.rec_q);
			CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
			if (out_seq)
				*out_seq = seq;
			return async_rec_err(&P.rec_q) == 0 ? 0 : -1;
		}
		(void)async_rec_drain(&P.rec_q);
	} else {
		vkr_drain_if_active(cb);
	}
	CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
	{
		VkSubmitInfo si;
		VkResult r;
		r = vkEndCommandBuffer(cb);
		if (r != VK_SUCCESS) {
			if (s < FRAMES_IN_FLIGHT)
				__atomic_store_n(&P.slot_submit_ok[s], 0, __ATOMIC_RELEASE);
			fail("vkEndCommandBuffer", r);
			return -1;
		}
		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		si.commandBufferCount = 1;
		si.pCommandBuffers = &cb;
		r = vkp_submit_slot(s, &si, ticket);
		if (s < FRAMES_IN_FLIGHT)
			__atomic_store_n(&P.slot_submit_ok[s], (r == VK_SUCCESS) ? 1 : 0, __ATOMIC_RELEASE);
		if (r != VK_SUCCESS) {
			fail("vkQueueSubmit", r);
			return -1;
		}
#ifdef PRESENT_WINDOW
		if (notify_shower) {
			__atomic_store_n(&P.t_end, t_end, __ATOMIC_RELEASE);
			handover_put(&P.hand);
		}
#else
		(void)notify_shower;
		(void)t_end;
#endif
	}
	return 0;
}

static int vkp_enqueue_slot(uint32_t s, int notify_shower, uint64_t t_end)
{
	return vkp_enqueue_end_submit(s, notify_shower, t_end, &P.slot_submit_seq[s]);
}

static int vkp_wait_slot_submit(uint32_t s)
{
	if (P.slot_submit_seq[s] > 0) {
		(void)async_rec_wait_milestone(&P.rec_q, P.slot_submit_seq[s]);
		P.slot_submit_seq[s] = 0;
		return __atomic_load_n(&P.slot_submit_ok[s], __ATOMIC_ACQUIRE);
	}
	return 1;
}

static void vkp_retire_submitted_slot(uint32_t s)
{
	uint32_t o;
	int submit_ok;
	if (P.hash_px[s] || P.q_mark_n > 0u)
		while ((o = gpu_slot_oldest_ordered(&P.sr, P.submitted, FRAMES_IN_FLIGHT, s, P.hash_px, P.q_used, P.q_mark_n)) < FRAMES_IN_FLIGHT)
			vkp_retire_submitted_slot(o);
	submit_ok = vkp_wait_slot_submit(s);
	if (submit_ok)
		submit_ok = vkp_wait_slot_done(s);
	else
		P.slot_ticket[s] = 0;
	P.submitted[s] = 0;
	P.sr.order[s] = 0;
	slot_done(s, submit_ok);
}

static void vkp_retire_failed_enqueue(uint32_t s)
{
	int submit_ok = 0;
	if (P.slot_submit_seq[s] > 0) {
		submit_ok = vkp_wait_slot_submit(s);
		if (submit_ok)
			submit_ok = vkp_wait_slot_done(s);
	}
	P.slot_ticket[s] = 0;
	P.submitted[s] = 0;
	P.sr.order[s] = 0;
	slot_done(s, submit_ok);
}

static void device_wait_idle(void)
{
	(void)async_rec_drain(&P.rec_q);
	pthread_mutex_lock(&queue_lock);
	vkDeviceWaitIdle(P.dev);
	pthread_mutex_unlock(&queue_lock);
}

static VkImageLayout attachment_layout(uint32_t format)
{
	if (!is_depth(format))
		return VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
	return has_stencil(format) ? VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL
				   : VK_IMAGE_LAYOUT_DEPTH_ATTACHMENT_OPTIMAL;
}

/* the device can make storage images of FORMAT (optimal tiling) */
static uint32_t storage_linear_format(uint32_t format)
{
	if (format == VK_FORMAT_R8G8B8A8_SRGB)
		return (uint32_t)VK_FORMAT_R8G8B8A8_UNORM;
	if (format == VK_FORMAT_B8G8R8A8_SRGB)
		return (uint32_t)VK_FORMAT_B8G8R8A8_UNORM;
	return format;
}

static int storage_ok(uint32_t format)
{
	VkFormatProperties fp;
	if (is_depth(format))
		return 0;
	vkGetPhysicalDeviceFormatProperties(P.pd, (VkFormat)format, &fp);
	return (fp.optimalTilingFeatures & VK_FORMAT_FEATURE_STORAGE_IMAGE_BIT) != 0;
}

/* ---- the instance and the device -------------------------------------------------------- */

static int has_extension(VkExtensionProperties *ext, uint32_t n, const char *name)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		if (!strcmp(ext[i].extensionName, name))
			return 1;
	return 0;
}

/* NAMES (NULL last) that the device has, on one stderr line ending in WHY (none: nothing said) */
static void say_had(VkExtensionProperties *ext, uint32_t n, const char *const *names, const char *why)
{
	unsigned i, c = 0;
	for (i = 0; names[i]; i++)
		if (has_extension(ext, n, names[i]))
			fprintf(stderr, c++ ? ", %s" : "present: warning: the device has %s", names[i]);
	if (c)
		fprintf(stderr, ", %s\n", why);
}

/* the extensions compiled out of this build (vkexts.h, cmake/vkexts.cmake) that the device has, said once: the
   build's Vulkan headers are older than the device (or XSPE_VK_EXT_OFF took them out), and the presenter goes
   without them, as on a device that has not them */
static void say_compiled_out(VkExtensionProperties *ext, uint32_t n)
{
	static const char *const lack[] = { XSPE_VK_HEADERS_LACK NULL };
	static const char *const off[] = { XSPE_VK_EXT_TAKEN_OFF NULL };
	static int said;
	char why[256];
	if (said)
		return;
	said = 1;
	snprintf(why, sizeof why, "which this build's Vulkan headers (VK_HEADER_VERSION %u) lack: the headers are older "
		 "than the device, and the build goes without them; newer Vulkan headers let it use them",
		 (unsigned)VK_HEADER_VERSION);
	say_had(ext, n, lack, why);
	say_had(ext, n, off, "which XSPE_VK_EXT_OFF took out of this build: it goes without them");
}

/* the device the run opens (gpupick.h): --vk-device, else the build's device by identity (<build>/gen/vkgpu.h),
   else the first discrete GPU; said on stderr ("present: Vulkan device ...") */
static int pick_device(void)
{
	VkPhysicalDevice pds[16];
	VkGpuId ids[16];
	VkGpuWant want;
	uint32_t n = 16, i;
	int has_want = vkgpu_build_want(&want), why, env_bad, pick;
	const char *env = CTIL_N(setting)("VK_DEVICE");
	VkPhysicalDeviceProperties pp;
	static const char *const said[] = {"", "chosen by --vk-device", "the build's device",
		"the first discrete GPU: a build with no device", "device 0: no discrete GPU, a build with no device"};
	if (vkEnumeratePhysicalDevices(P.inst, &n, pds) < 0 || n == 0)
		return -1;
	for (i = 0; i < n; i++)
		vkgpu_id_of(pds[i], &ids[i]);
	pick = vkgpu_choose(ids, n, env, has_want ? &want : NULL, &why, &env_bad);
	if (env_bad)
		fprintf(stderr, "present: %s %s is not a device of this system (0 to %u): not used\n",
			CTIL_N(setting_said)("VK_DEVICE"), env, (unsigned)(n - 1));
	if (pick < 0) {
		fprintf(stderr, "present: this build is for the Vulkan device %s (vendor %#x, device %#x, driver %u), "
			"which is none of this system's %u; --vk-device <n> opens another, with facts that "
			"are not its own (docs/run.md, \"The GPU a run opens\")\n", want.name, (unsigned)want.vendor,
			(unsigned)want.device, (unsigned)want.driver, (unsigned)n);
		return -1;
	}
	P.pd = pds[pick];
	vkGetPhysicalDeviceProperties(P.pd, &pp);
	fprintf(stderr, "present: Vulkan device %d of %u, %s (%s)\n", pick, (unsigned)n, pp.deviceName, said[why]);
	return 0;
}

/* the FNV-1a hash of a key's name, as the description's VK-KEY-HASH */
static uint32_t key_hash(const char *k)
{
	uint32_t h = 0x811C9DC5u;
	while (*k)
		h = (h ^ (uint8_t)*k++) * 0x01000193u;
	return h;
}

static int key_off(const char *k)
{
	uint32_t h = key_hash(k), i;
	for (i = 0; i < P.noff; i++)
		if (P.off[i] == h)
			return 1;
	return 0;
}

static void turn_off(const char *k)
{
	if (!key_off(k) && P.noff < 64)
		P.off[P.noff++] = key_hash(k);
}

static int key_preferred(const char *k)
{
	uint32_t h = key_hash(k), i;
	for (i = 0; i < P.nprefer; i++)
		if (P.prefer[i] == h)
			return 1;
	return 0;
}

static void mark_preferred(const char *k)
{
	const char *dot = strchr(k, '.');
	if (!key_preferred(k) && P.nprefer < 64)
		P.prefer[P.nprefer++] = key_hash(k);
	if (dot && dot[1] && !key_preferred(dot + 1) && P.nprefer < 64)
		P.prefer[P.nprefer++] = key_hash(dot + 1);
}

static const char *ban_system(void)
{
#if defined(__FreeBSD__)
	return "freebsd";
#elif defined(__OpenBSD__)
	return "openbsd";
#elif defined(__NetBSD__)
	return "netbsd";
#elif defined(__ANDROID__)
	return "android";
#elif defined(__linux__)
	return "linux";
#elif defined(_WIN32)
	return "windows";
#elif defined(__APPLE__)
	return "macos";
#else
	return "";
#endif
}

/* the driver table's lines that hold for the device, each said; --vk-off's keys */
static void vk_bans_apply(void)
{
	VkPhysicalDeviceDriverProperties dp;
	VkPhysicalDeviceProperties2 pp;
	struct vk_ban_device d;
	const char *env = CTIL_N(setting)("VK_OFF");
	unsigned i, k;
	memset(&dp, 0, sizeof dp);
	dp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRIVER_PROPERTIES;
	memset(&pp, 0, sizeof pp);
	pp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
	pp.pNext = &dp;
	vkGetPhysicalDeviceProperties2(P.pd, &pp);
	P.up_max_ssbo = pp.properties.limits.maxStorageBufferRange;
	d.driver_id = (uint32_t)dp.driverID;
	d.driver_version = pp.properties.driverVersion;
	d.system = ban_system();
#if defined(KIT_VK_BAN_CFG_COUNT) && KIT_VK_BAN_CFG_COUNT > 0
	{
		static const char *const cfg_keys[] = { KIT_VK_BAN_CFG_KEYS };
#if KIT_VK_BAN_APPLIED_COUNT > 0
		static const char *const applied_keys[] = { KIT_VK_BAN_APPLIED_KEYS };
#else
		static const char *const *const applied_keys = NULL;
#endif
		struct vk_ban_build build_info;
		struct vk_ban_runtime rt_info;
		build_info.driver_id = KIT_VK_BAN_BUILD_DRIVER_ID;
		build_info.driver_version = KIT_VK_BAN_BUILD_DRIVER_VERSION;
		build_info.vendor_id = KIT_VK_BAN_BUILD_VENDOR_ID;
		build_info.device_id = KIT_VK_BAN_BUILD_DEVICE_ID;
		build_info.driver_name = KIT_VK_BAN_BUILD_DRIVER_NAME;
		build_info.version_text = KIT_VK_BAN_BUILD_DRIVER_VERSION_TEXT;
		build_info.cfg_keys = cfg_keys;
		build_info.n_cfg = KIT_VK_BAN_CFG_COUNT;
		build_info.applied_keys = applied_keys;
		build_info.n_applied = KIT_VK_BAN_APPLIED_COUNT;
		rt_info.dev = d;
		rt_info.vendor_id = pp.properties.vendorID;
		rt_info.device_id = pp.properties.deviceID;
		rt_info.driver_name = dp.driverName;
		vk_bans_check(&build_info, &rt_info, stderr);
	}
#endif
	P.noff = 0;
	memset(P.vk_on_val, 0, sizeof P.vk_on_val);
	P.nprefer = 0;
	for (i = 0; i < sizeof vk_bans / sizeof vk_bans[0]; i++) {
		const struct vk_ban *b = &vk_bans[i];
		int holds = vk_ban_holds(b, &d), off = b->action[0] == 'o', prefer = b->action[0] == 'p', avoidable = 0;
		if (holds < 0) {
			fprintf(stderr, "present: driver table line for %s does not read (ScarletNX line %u)\n", b->key,
				b->line);
			continue;
		}
		if (!holds)
			continue;
		for (k = 0; k < sizeof vk_ban_avoidable / sizeof vk_ban_avoidable[0]; k++)
			if (!strcmp(vk_ban_avoidable[k], b->key))
				avoidable = 1;
		if (off)
			turn_off(b->key);
		else if (prefer)
			mark_preferred(b->key);
		{
			unsigned maj = (unsigned)(d.driver_version >> 22);
			unsigned min = d.driver_id == 4 ? (unsigned)(d.driver_version >> 14 & 0xffu)
							: (unsigned)(d.driver_version >> 12 & 0x3ffu);
			const char *verb = off ? "off" : (prefer ? "preferred" : "said");
			if (b->line)
				fprintf(stderr,
					"present: %s %s on this driver (%s %u.%u): it %s (%s; ScarletNX extension_bans.txt:%u)%s\n",
					b->key, verb, dp.driverName, maj, min, b->breaks, b->source,
					b->line, off && !avoidable ? "; xspe has no other way yet" : "");
			else
				fprintf(stderr, "present: %s %s on this driver (%s %u.%u): it %s (%s)%s\n",
					b->key, verb, dp.driverName, maj, min, b->breaks, b->source,
					off && !avoidable ? "; xspe has no other way yet" : "");
		}
	}
	while (env && *env) {
		char key[96];
		unsigned n = 0;
		while (*env && *env != ',' && n < sizeof key - 1)
			key[n++] = *env++;
		key[n] = 0;
		if (*env == ',')
			env++;
		if (n) {
			turn_off(key);
			fprintf(stderr, "present: %s off (%s)\n", key, CTIL_N(setting_said)("VK_OFF"));
		}
	}
}

/* NAME, an extension the presenter can use: enabled (added to NAMES) when the device has it and no key
   turns it off */
static int want_extension(VkExtensionProperties *ext, uint32_t n, const char *name, const char **names,
	uint32_t *next)
{
	if (!has_extension(ext, n, name) || key_off(name) || P.next_on >= 32)
		return 0;
	names[(*next)++] = name;
	P.ext_on[P.next_on++] = key_hash(name);
	return 1;
}

/* the description's VK-ON: 1 when the device takes the key of hash KEY. An extension the presenter
   can use is taken when the device was made with it; any other key unless it was turned off */
static const char *const known_extensions[] = {
	"VK_EXT_depth_clip_enable", "VK_EXT_provoking_vertex", "VK_EXT_color_write_enable",
	"VK_KHR_line_rasterization", "VK_EXT_line_rasterization", "VK_KHR_swapchain", "VK_KHR_push_descriptor",
	"VK_EXT_custom_border_color", "VK_EXT_depth_clip_control", "VK_EXT_depth_range_unrestricted",
	"VK_KHR_dynamic_rendering_local_read", "VK_KHR_shader_fma",
	"VK_EXT_primitive_topology_list_restart", "VK_EXT_vertex_attribute_divisor",
	"VK_EXT_vertex_attribute_divisor:zero", "depthBiasClamp",
};

#ifdef KIT_VK_DYNAMIC
/* a dynamic build's questions of the description (VK-FEATURE-RT, VK-LIMIT-RT; src/isa/vk/host.lisp): feature or
   limit INDEX of src/isa/vk/gen/limits.lisp, as kit_vk_rt_fill read it from the run's device */
uint32_t CTIL_N(host_vk_feature)(uint32_t index)
{
	if (index >= KIT_VK_RT_NFEATURES)
		return 0;
	return *(const VkBool32 *)((const char *)&kit_vk_rt + kit_vk_rt_feature_off[index]) ? 1u : 0u;
}

static const char *rt_limit_at(uint32_t index, uint32_t element)
{
	if (index >= KIT_VK_RT_NLIMITS || element >= kit_vk_rt_limit[index].count)
		return NULL;
	return (const char *)&kit_vk_rt + kit_vk_rt_limit[index].off + element * kit_vk_rt_limit[index].size;
}

uint64_t CTIL_N(host_vk_limit_u64)(uint32_t index, uint32_t element)
{
	const char *p = rt_limit_at(index, element);
	uint64_t v = 0;
	if (!p || kit_vk_rt_limit[index].flt)
		return 0;
	if (kit_vk_rt_limit[index].size == 8)
		memcpy(&v, p, 8);
	else if (kit_vk_rt_limit[index].size == 4) {
		uint32_t w;
		memcpy(&w, p, 4);
		v = w;
	}
	return v;
}

uint32_t CTIL_N(host_vk_limit_f32)(uint32_t index, uint32_t element)
{
	const char *p = rt_limit_at(index, element);
	uint32_t bits = 0;
	if (p && kit_vk_rt_limit[index].flt)
		memcpy(&bits, p, 4);
	return bits;
}
#endif

static uint32_t vk_on_eval(uint32_t key)
{
	uint32_t i, res = 1u;
	for (i = 0; i < P.noff; i++) {
		if (P.off[i] == key)
			return 0u;
	}
	for (i = 0; i < sizeof known_extensions / sizeof known_extensions[0]; i++) {
		if (key_hash(known_extensions[i]) == key) {
			uint32_t k;
			res = 0u;
			for (k = 0; k < P.next_on; k++) {
				if (P.ext_on[k] == key) {
					res = 1u;
					break;
				}
			}
			break;
		}
	}
	return res;
}

uint32_t CTIL_N(host_vk_on)(uint32_t key)
{
	uint32_t slot, step;
	if (!P.open)
		return 0;
	slot = (key ^ (key >> 8) ^ (key >> 16)) & 127u;
	for (step = 0u; step < 128u; step++) {
		uint32_t idx = (slot + step) & 127u;
		uint8_t v = P.vk_on_val[idx];
		if (v == 0u) {
			uint32_t res = vk_on_eval(key);
			P.vk_on_key[idx] = key;
			P.vk_on_val[idx] = res ? 2u : 1u;
			return res;
		}
		if (P.vk_on_key[idx] == key)
			return (v == 2u) ? 1u : 0u;
	}
	return vk_on_eval(key);
}

static uint64_t pipe_cache_fnv1a(uint64_t h, const uint8_t *data, size_t n)
{
	size_t i;
	for (i = 0; i < n; i++)
		h = (h ^ (uint64_t)data[i]) * 0x100000001B3ull;
	return h;
}

/* deterministic 128-bit blobcache key for this device's VkPipelineCache:
   vendorID, deviceID, driverVersion, pipelineCacheUUID, and domain tag "vk-pipe-cache-v1" */
static void pipe_cache_key(const VkPhysicalDeviceProperties *pp, uint64_t *lo, uint64_t *hi)
{
	static const char domain[] = "vk-pipe-cache-v1";
	static const uint8_t tag_lo[4] = { 'l', 'o', 0, 1 };
	static const uint8_t tag_hi[4] = { 'h', 'i', 0, 2 };
	uint8_t buf[12 + VK_UUID_SIZE + (sizeof domain - 1u)];
	uint32_t v = pp->vendorID, d = pp->deviceID, drv = pp->driverVersion;
	buf[0] = (uint8_t)(v & 0xFFu);
	buf[1] = (uint8_t)((v >> 8) & 0xFFu);
	buf[2] = (uint8_t)((v >> 16) & 0xFFu);
	buf[3] = (uint8_t)((v >> 24) & 0xFFu);
	buf[4] = (uint8_t)(d & 0xFFu);
	buf[5] = (uint8_t)((d >> 8) & 0xFFu);
	buf[6] = (uint8_t)((d >> 16) & 0xFFu);
	buf[7] = (uint8_t)((d >> 24) & 0xFFu);
	buf[8] = (uint8_t)(drv & 0xFFu);
	buf[9] = (uint8_t)((drv >> 8) & 0xFFu);
	buf[10] = (uint8_t)((drv >> 16) & 0xFFu);
	buf[11] = (uint8_t)((drv >> 24) & 0xFFu);
	memcpy(buf + 12, pp->pipelineCacheUUID, VK_UUID_SIZE);
	memcpy(buf + 12 + VK_UUID_SIZE, domain, sizeof domain - 1u);
	*lo = pipe_cache_fnv1a(pipe_cache_fnv1a(0xCBF29CE484222325ull, tag_lo, sizeof tag_lo), buf, sizeof buf);
	*hi = pipe_cache_fnv1a(pipe_cache_fnv1a(0x84222325CBF29CE4ull, tag_hi, sizeof tag_hi), buf, sizeof buf);
}

/* validate VkPipelineCacheHeaderVersionOne fields before handing a cached blob to the driver */
static int pipe_cache_blob_matches(const uint8_t *data, size_t n, const VkPhysicalDeviceProperties *pp)
{
	uint32_t hdr_size, hdr_ver, vendor_id, device_id;
	if (!data || n < 16u + VK_UUID_SIZE)
		return 0;
	memcpy(&hdr_size, data + 0, 4);
	memcpy(&hdr_ver, data + 4, 4);
	memcpy(&vendor_id, data + 8, 4);
	memcpy(&device_id, data + 12, 4);
	if (hdr_ver != (uint32_t)VK_PIPELINE_CACHE_HEADER_VERSION_ONE)
		return 0;
	if (hdr_size < 16u + VK_UUID_SIZE || (size_t)hdr_size > n)
		return 0;
	if (vendor_id != pp->vendorID || device_id != pp->deviceID)
		return 0;
	if (memcmp(data + 16, pp->pipelineCacheUUID, VK_UUID_SIZE) != 0)
		return 0;
	return 1;
}

/* open and seed P.pipe_cache from host_blobcache_get; fall back to an empty cache on miss or corrupt data */
static void pipe_cache_open(void)
{
	VkPhysicalDeviceProperties pp;
	VkPipelineCacheCreateInfo ci;
	uint8_t *buf = NULL;
	uint32_t cap = PIPE_CACHE_MAX_BYTES;
	int32_t got = 0;
	VkResult r;

	P.pipe_cache = VK_NULL_HANDLE;
	P.pipe_cache_init_size = 0;
	P.pipe_cache_init_hash = 0;
	CTIL_N(vk_pipeline_cache) = VK_NULL_HANDLE;
	CTIL_N(vk_pipeline_cache_used) = 0;

	vkGetPhysicalDeviceProperties(P.pd, &pp);
	pipe_cache_key(&pp, &P.pipe_cache_key_lo, &P.pipe_cache_key_hi);

	while (cap >= (2u << 20)) {
		buf = (uint8_t *)malloc(cap);
		if (buf)
			break;
		cap >>= 1;
	}
	if (buf) {
		got = CTIL_N(host_blobcache_get)(P.pipe_cache_key_lo, P.pipe_cache_key_hi, buf, cap);
		if (got <= 0 || !pipe_cache_blob_matches(buf, (size_t)got, &pp))
			got = 0;
	}

	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_PIPELINE_CACHE_CREATE_INFO;
	if (got > 0) {
		ci.initialDataSize = (size_t)got;
		ci.pInitialData = buf;
	}
	r = vkCreatePipelineCache(P.dev, &ci, NULL, &P.pipe_cache);
	if (r != VK_SUCCESS && got > 0) {
		got = 0;
		ci.initialDataSize = 0;
		ci.pInitialData = NULL;
		P.pipe_cache = VK_NULL_HANDLE;
		r = vkCreatePipelineCache(P.dev, &ci, NULL, &P.pipe_cache);
	}
	if (r == VK_SUCCESS) {
		if (got > 0) {
			P.pipe_cache_init_size = (size_t)got;
			P.pipe_cache_init_hash = pipe_cache_fnv1a(0xCBF29CE484222325ull, buf, (size_t)got);
		}
		CTIL_N(vk_pipeline_cache) = P.pipe_cache;
	} else {
		P.pipe_cache = VK_NULL_HANDLE;
	}
	pso_save_init(&P.pipe_cache_save, PSO_SAVE_DEFAULT_QUIET_NS);
	if (pso_save_str_is_disabled(CTIL_N(setting)("SHADER_CACHE")))
		pso_save_disable(&P.pipe_cache_save);
	P.pipe_cache_save_gen = 0;
	free(buf);
}

/* serialize P.pipe_cache back to host_blobcache_put if the blob changed.
 * Returns: 1 on success/unchanged/empty, 0 on transient error, -1 on
 * permanent non-retryable outcome (cache disabled or blob exceeds cap). */
static int pipe_cache_serialize_now(void)
{
	int attempt;
	if (P.pipe_cache == VK_NULL_HANDLE)
		return 1;
	if (pso_save_str_is_disabled(CTIL_N(setting)("SHADER_CACHE")))
		return -1;
	for (attempt = 0; attempt < 3; attempt++) {
		size_t sz = 0;
		uint8_t *buf;
		VkResult r = vkGetPipelineCacheData(P.dev, P.pipe_cache, &sz, NULL);
		if (r != VK_SUCCESS)
			return 0;
		if (sz == 0)
			return 1;
		if (sz > PIPE_CACHE_MAX_BYTES)
			return -1;
		buf = (uint8_t *)malloc(sz);
		if (!buf)
			return 0;
		r = vkGetPipelineCacheData(P.dev, P.pipe_cache, &sz, buf);
		if (r == VK_INCOMPLETE) {
			free(buf);
			continue;
		}
		if (r == VK_SUCCESS && sz > 0 && sz <= PIPE_CACHE_MAX_BYTES) {
			uint64_t h = pipe_cache_fnv1a(0xCBF29CE484222325ull, buf, sz);
			static int unfit_said;
			VkPhysicalDeviceProperties pp;
			/* what pipe_cache_open would refuse at the next start is not kept: llvmpipe of Mesa 26.2 gives
			 * 20 bytes with a header that says 32 */
			vkGetPhysicalDeviceProperties(P.pd, &pp);
			if (!pipe_cache_blob_matches(buf, sz, &pp)) {
				if (!unfit_said)
					fprintf(stderr, "present: the driver's pipeline cache (%zu bytes) has no whole header of this "
							"device: not kept\n", sz);
				unfit_said = 1;
				free(buf);
				return 1;
			}
			int status = 0;
			if (sz == P.pipe_cache_init_size && h == P.pipe_cache_init_hash) {
				status = 1;
			} else if (CTIL_N(host_blobcache_put)(P.pipe_cache_key_lo, P.pipe_cache_key_hi,
							      buf, (uint32_t)sz) > 0) {
				P.pipe_cache_init_size = sz;
				P.pipe_cache_init_hash = h;
				status = 1;
			}
			free(buf);
			return status;
		}
		free(buf);
		return 0;
	}
	return 0;
}

static int pipe_cache_save_job_fn(void *arg, uint64_t *out_handle)
{
	int status = pipe_cache_serialize_now();
	(void)arg;
	pso_save_finish(&P.pipe_cache_save, P.pipe_cache_save_gen, status);
	if (out_handle)
		*out_handle = (uint64_t)(status > 0 ? 1 : 0);
	return 0;
}

static void pipe_cache_maybe_persist(void)
{
	uint64_t now_ns;
	uint32_t started_gen = 0;
	if (P.pipe_cache == VK_NULL_HANDLE || pso_save_is_disabled(&P.pipe_cache_save))
		return;
	if (!async_pso_can_offload(&P.pso_q))
		return;
	if (!CTIL_N(vk_pipeline_cache_used) && !pso_save_is_dirty(&P.pipe_cache_save))
		return;
	now_ns = CTIL_N(host_vkp_now_ns)();
	if (CTIL_N(vk_pipeline_cache_used)) {
		CTIL_N(vk_pipeline_cache_used) = 0;
		pso_save_note(&P.pipe_cache_save, now_ns);
	}
	if (pso_save_ready(&P.pipe_cache_save, now_ns) &&
	    pso_save_try_begin(&P.pipe_cache_save, now_ns, async_pso_idle(&P.pso_q), &started_gen)) {
		struct async_pso_job job;
		memset(&job, 0, sizeof job);
		job.fn = pipe_cache_save_job_fn;
		P.pipe_cache_save_gen = started_gen;
		if (async_pso_enqueue(&P.pso_q, &job) == 0)
			pso_save_finish(&P.pipe_cache_save, started_gen, 0);
	}
}

/* serialize P.pipe_cache back to host_blobcache_put if pipelines were created and the blob changed, then destroy it */
static void pipe_cache_close(void)
{
	if (P.pipe_cache == VK_NULL_HANDLE)
		return;
	if (CTIL_N(vk_pipeline_cache_used) || pso_save_needs_exit_flush(&P.pipe_cache_save))
		(void)pipe_cache_serialize_now();
	vkDestroyPipelineCache(P.dev, P.pipe_cache, NULL);
	P.pipe_cache = VK_NULL_HANDLE;
	CTIL_N(vk_pipeline_cache) = VK_NULL_HANDLE;
	CTIL_N(vk_pipeline_cache_used) = 0;
}

#ifdef VK_EXT_external_memory_host
static const VkBufferUsageFlags host_import_usage =
    VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT |
    VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT | VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT;

static int host_import_supported(VkPhysicalDevice pd)
{
	VkPhysicalDeviceExternalBufferInfo info = {0};
	VkExternalBufferProperties props = {0};
	VkExternalMemoryFeatureFlags features;
	info.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_EXTERNAL_BUFFER_INFO;
	info.usage = host_import_usage;
	info.handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT;
	props.sType = VK_STRUCTURE_TYPE_EXTERNAL_BUFFER_PROPERTIES;
	vkGetPhysicalDeviceExternalBufferProperties(pd, &info, &props);
	features = props.externalMemoryProperties.externalMemoryFeatures;
	/* The import allocation has no VkMemoryDedicatedAllocateInfo. */
	return (features & VK_EXTERNAL_MEMORY_FEATURE_IMPORTABLE_BIT) &&
	       !(features & VK_EXTERNAL_MEMORY_FEATURE_DEDICATED_ONLY_BIT) &&
	       (props.externalMemoryProperties.compatibleHandleTypes & info.handleType);
}
#endif

static int plan_buffers(VkExtensionProperties *ext, uint32_t count)
{
	VkPhysicalDeviceProperties2 props;
	VkPhysicalDeviceMaintenance3Properties alloc;
	VkPhysicalDeviceMemoryProperties2 mem;
	VkPhysicalDeviceMemoryBudgetPropertiesEXT budget;
	const VkPhysicalDeviceLimits *l = &props.properties.limits;
	const VkPhysicalDeviceMemoryProperties *mp = &mem.memoryProperties;
	uint64_t host = 0, local = 0;
	uint32_t i;
	int available = has_extension(ext, count, VK_EXT_MEMORY_BUDGET_EXTENSION_NAME) &&
		!key_off(VK_EXT_MEMORY_BUDGET_EXTENSION_NAME);
	memset(&alloc, 0, sizeof alloc);
	alloc.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MAINTENANCE_3_PROPERTIES;
	memset(&props, 0, sizeof props);
	props.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
	props.pNext = &alloc;
	vkGetPhysicalDeviceProperties2(P.pd, &props);
	memset(&budget, 0, sizeof budget);
	budget.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_BUDGET_PROPERTIES_EXT;
	memset(&mem, 0, sizeof mem);
	mem.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2;
	mem.pNext = available ? &budget : NULL;
	vkGetPhysicalDeviceMemoryProperties2(P.pd, &mem);
	for (i = 0; i < mp->memoryHeapCount; i++) {
		uint64_t bytes = mp->memoryHeaps[i].size;
		if (available && budget.heapBudget[i]) {
			uint64_t used = budget.heapUsage[i];
			bytes = used < budget.heapBudget[i] ? vkp_less(bytes, budget.heapBudget[i] - used) : 0;
		} else {
			fprintf(stderr, "present: VK_EXT_memory_budget %s, heap %u size %llu bytes\n",
				available ? "returned zero" : "unavailable", i, (unsigned long long)bytes);
		}
		P.heap_free[i] = bytes;
		if ((mp->memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) && bytes > local)
			local = bytes;
	}
	for (i = 0; i < mp->memoryTypeCount; i++) {
		VkMemoryPropertyFlags need = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
		uint64_t bytes = P.heap_free[mp->memoryTypes[i].heapIndex];
		if ((mp->memoryTypes[i].propertyFlags & need) == need && bytes > host)
			host = bytes;
	}
	if (vkp_capacity_for(&P.cap, host, local, alloc.maxMemoryAllocationSize,
		l->maxStorageBufferRange, l->minStorageBufferOffsetAlignment,
		l->optimalBufferCopyOffsetAlignment, l->nonCoherentAtomSize,
		(uint32_t)vkp_less(l->maxPerStageDescriptorSampledImages, l->maxDescriptorSetSampledImages),
		(uint32_t)vkp_less(l->maxPerStageDescriptorSamplers, l->maxDescriptorSetSamplers),
		(uint32_t)vkp_less(l->maxPerStageDescriptorStorageImages, l->maxDescriptorSetStorageImages),
		l->maxBoundDescriptorSets, l->maxMemoryAllocationCount)) {
		fprintf(stderr, "present: insufficient Vulkan memory or descriptor limits (host %llu, local %llu bytes)\n",
			(unsigned long long)host, (unsigned long long)local);
		return -1;
	}
	if (P.cap.writeback > vkp_less(host, local) / 128)
		fprintf(stderr, "present: transfer budget below GS minimum, using %u writeback bytes\n", P.cap.writeback);
	return 0;
}

static int make_device(void)
{
	VkQueueFamilyProperties qf[16];
	uint32_t nq = 16, i, next = 0;
	VkExtensionProperties ext[512];
	uint32_t next_n = 512;
	const char *names[32];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo qi;
	VkDeviceCreateInfo di;
	VkPhysicalDeviceVulkan12Features f12;
	VkPhysicalDeviceVulkan13Features f13;
	VkPhysicalDeviceDepthClipEnableFeaturesEXT clip;
	VkPhysicalDeviceColorWriteEnableFeaturesEXT cw;
	VkPhysicalDeviceCustomBorderColorFeaturesEXT cb;
#if defined(VK_EXT_provoking_vertex)
	VkPhysicalDeviceProvokingVertexFeaturesEXT pv_f, has_pv;
#endif
#if defined(VK_EXT_primitive_topology_list_restart)
	VkPhysicalDevicePrimitiveTopologyListRestartFeaturesEXT lr_f, has_lr;
#endif
#if XSPE_VK_HAS_KHR_DYNAMIC_RENDERING_LOCAL_READ
	VkPhysicalDeviceDynamicRenderingLocalReadFeaturesKHR lr;
#endif
#if defined(VK_EXT_host_image_copy)
	VkPhysicalDeviceHostImageCopyFeaturesEXT hic_f;
#endif
	VkPhysicalDeviceDepthClipControlFeaturesEXT dcc;
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	VkPhysicalDevicePresentIdFeaturesKHR pid_f;
	VkPhysicalDevicePresentWaitFeaturesKHR pw_f;
#endif
#if PRESENT_FMA
	VkPhysicalDeviceShaderFmaFeaturesKHR fma;
#endif
#ifdef VK_EXT_mesh_shader
	VkPhysicalDeviceMeshShaderFeaturesEXT mesh_f;
#endif
	VkPhysicalDeviceFeatures2 f2, qf2;
	VkPhysicalDeviceVulkan12Features has12;
	VkPhysicalDeviceVulkan13Features has13;
#if defined(VK_KHR_maintenance5)
	VkPhysicalDeviceMaintenance5FeaturesKHR has_m5, m5_f;
#endif
	VkPhysicalDeviceDepthClipEnableFeaturesEXT has_clip;
	VkPhysicalDeviceColorWriteEnableFeaturesEXT has_cw;
#if PRESENT_CUSTOM_BORDER
	VkPhysicalDeviceCustomBorderColorFeaturesEXT has_cb;
#endif
#if PRESENT_FMA
	VkPhysicalDeviceShaderFmaFeaturesKHR has_fma;
#endif
	VkPhysicalDeviceFeatures has;
	VkResult r;

	vkGetPhysicalDeviceQueueFamilyProperties(P.pd, &nq, qf);
	P.family = nq;
	for (i = 0; i < nq; i++) {
		VkBool32 ok = VK_TRUE;
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
		uint32_t w;
		/* a family that presents to every window's surface */
		for (w = 0; w < CTIL_WIN_N && ok; w++)
			if (P.win[w].surface)
				vkGetPhysicalDeviceSurfaceSupportKHR(P.pd, i, P.win[w].surface, &ok);
#endif
		if ((qf[i].queueFlags & VK_QUEUE_GRAPHICS_BIT) && ok) {
			P.family = i;
			break;
		}
	}
	if (P.family == nq)
		return -1;
	vkEnumerateDeviceExtensionProperties(P.pd, NULL, &next_n, ext);
	say_compiled_out(ext, next_n);
	if (plan_buffers(ext, next_n))
		return -1;
#ifdef KIT_VK_DYNAMIC
	/* a dynamic build: the run's device, against the floor the build planned for */
	if (kit_vk_rt_fill(P.pd, ext, next_n))
		return -1;
#endif
	vk_bans_apply();
#ifdef KIT_VK_DYNAMIC
	/* the driver table's keys out of the run's facts, as a device build has them out at configure time */
	kit_vk_rt_bans(key_off);
#endif
	P.next_on = 0;
	memset(P.vk_on_val, 0, sizeof P.vk_on_val);
	/* Query actual physical-device support before enabling optional core/extension features so
	   vkCreateDevice never fails with VK_ERROR_FEATURE_NOT_PRESENT on a conforming GPU lacking an optional bit. */
	memset(&qf2, 0, sizeof qf2);
	qf2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
	memset(&has12, 0, sizeof has12);
	has12.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES;
	memset(&has13, 0, sizeof has13);
	has13.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES;
	has12.pNext = &has13;
	qf2.pNext = &has12;
#if defined(VK_KHR_maintenance5)
	memset(&has_m5, 0, sizeof has_m5);
	has_m5.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MAINTENANCE_5_FEATURES_KHR;
	if (has_extension(ext, next_n, "VK_KHR_maintenance5")) {
		has_m5.pNext = qf2.pNext;
		qf2.pNext = &has_m5;
	}
#endif
	memset(&has_clip, 0, sizeof has_clip);
	has_clip.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DEPTH_CLIP_ENABLE_FEATURES_EXT;
	if (has_extension(ext, next_n, "VK_EXT_depth_clip_enable")) {
		has_clip.pNext = qf2.pNext;
		qf2.pNext = &has_clip;
	}
	memset(&has_cw, 0, sizeof has_cw);
	has_cw.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_COLOR_WRITE_ENABLE_FEATURES_EXT;
	if (has_extension(ext, next_n, "VK_EXT_color_write_enable")) {
		has_cw.pNext = qf2.pNext;
		qf2.pNext = &has_cw;
	}
#if PRESENT_CUSTOM_BORDER
	memset(&has_cb, 0, sizeof has_cb);
	has_cb.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_CUSTOM_BORDER_COLOR_FEATURES_EXT;
	if (has_extension(ext, next_n, "VK_EXT_custom_border_color")) {
		has_cb.pNext = qf2.pNext;
		qf2.pNext = &has_cb;
	}
#endif
#if PRESENT_FMA
	memset(&has_fma, 0, sizeof has_fma);
	has_fma.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SHADER_FMA_FEATURES_KHR;
	if (has_extension(ext, next_n, "VK_KHR_shader_fma")) {
		has_fma.pNext = qf2.pNext;
		qf2.pNext = &has_fma;
	}
#endif
#if defined(VK_EXT_provoking_vertex)
	memset(&has_pv, 0, sizeof has_pv);
	has_pv.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROVOKING_VERTEX_FEATURES_EXT;
	if (has_extension(ext, next_n, "VK_EXT_provoking_vertex")) {
		has_pv.pNext = qf2.pNext;
		qf2.pNext = &has_pv;
	}
#endif
#if defined(VK_EXT_primitive_topology_list_restart)
	memset(&has_lr, 0, sizeof has_lr);
	has_lr.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PRIMITIVE_TOPOLOGY_LIST_RESTART_FEATURES_EXT;
	if (has_extension(ext, next_n, VK_EXT_PRIMITIVE_TOPOLOGY_LIST_RESTART_EXTENSION_NAME)) {
		has_lr.pNext = qf2.pNext;
		qf2.pNext = &has_lr;
	}
#endif
#if defined(VK_EXT_conditional_rendering)
	VkPhysicalDeviceConditionalRenderingFeaturesEXT has_cond, cond_f;
	memset(&has_cond, 0, sizeof has_cond);
	has_cond.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_CONDITIONAL_RENDERING_FEATURES_EXT;
	if (has_extension(ext, next_n, VK_EXT_CONDITIONAL_RENDERING_EXTENSION_NAME)) {
		has_cond.pNext = qf2.pNext;
		qf2.pNext = &has_cond;
	}
#endif
#if defined(VK_EXT_vertex_attribute_divisor)
	VkPhysicalDeviceVertexAttributeDivisorFeaturesEXT has_vad, vad_f;
	memset(&has_vad, 0, sizeof has_vad);
	has_vad.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VERTEX_ATTRIBUTE_DIVISOR_FEATURES_EXT;
	if (has_extension(ext, next_n, VK_EXT_VERTEX_ATTRIBUTE_DIVISOR_EXTENSION_NAME)) {
		has_vad.pNext = qf2.pNext;
		qf2.pNext = &has_vad;
	}
#endif
	vkGetPhysicalDeviceFeatures2(P.pd, &qf2);
	has = qf2.features;
	P.cond_render = 0;
#if defined(VK_EXT_conditional_rendering)
	if (has_cond.conditionalRendering && !key_off("VK_EXT_conditional_rendering") &&
	    want_extension(ext, next_n, VK_EXT_CONDITIONAL_RENDERING_EXTENSION_NAME, names, &next))
		P.cond_render = 1;
#endif
	P.vertex_attrib_divisor = 0;
	P.vertex_attrib_zero_divisor = 0;
	P.max_vertex_attrib_divisor = 0;
#if defined(VK_EXT_vertex_attribute_divisor)
	if (has_vad.vertexAttributeInstanceRateDivisor && !key_off("VK_EXT_vertex_attribute_divisor")) {
		VkPhysicalDeviceProperties2 qp2;
		VkPhysicalDeviceVertexAttributeDivisorPropertiesEXT vad_props;
		memset(&qp2, 0, sizeof qp2);
		memset(&vad_props, 0, sizeof vad_props);
		qp2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		vad_props.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VERTEX_ATTRIBUTE_DIVISOR_PROPERTIES_EXT;
		qp2.pNext = &vad_props;
		vkGetPhysicalDeviceProperties2(P.pd, &qp2);
		if (vad_props.maxVertexAttribDivisor >= 1u &&
		    want_extension(ext, next_n, VK_EXT_VERTEX_ATTRIBUTE_DIVISOR_EXTENSION_NAME, names, &next)) {
			P.vertex_attrib_divisor = 1u;
			P.max_vertex_attrib_divisor = vad_props.maxVertexAttribDivisor;
			if (has_vad.vertexAttributeInstanceRateZeroDivisor &&
			    !key_off("VK_EXT_vertex_attribute_divisor:zero") && P.next_on < 32) {
				P.vertex_attrib_zero_divisor = 1u;
				P.ext_on[P.next_on++] = key_hash("VK_EXT_vertex_attribute_divisor:zero");
			}
		}
	}
#endif
	/* the pipeline create info of src/isa/vk/emit.lisp chains these */
	P.depth_clip = has_clip.depthClipEnable && want_extension(ext, next_n, "VK_EXT_depth_clip_enable", names, &next);
	P.provoking_vertex = 0;
#if defined(VK_EXT_provoking_vertex)
	P.provoking_vertex = has_pv.provokingVertexLast &&
		want_extension(ext, next_n, "VK_EXT_provoking_vertex", names, &next);
#else
	want_extension(ext, next_n, "VK_EXT_provoking_vertex", names, &next);
#endif
	if (!P.provoking_vertex) {
		static int warned_pv;
		if (!warned_pv) {
			warned_pv = 1;
			fprintf(stderr, "present: VK_EXT_provoking_vertex (provokingVertexLast) is missing; "
				"src/isa/vk/emit.lisp chains VkPipelineRasterizationProvokingVertexStateCreateInfoEXT unconditionally\n");
		}
	}
	P.list_restart = 0;
	P.patch_list_restart = 0;
#if defined(VK_EXT_primitive_topology_list_restart)
	if ((has_lr.primitiveTopologyListRestart || has_lr.primitiveTopologyPatchListRestart) &&
	    want_extension(ext, next_n, VK_EXT_PRIMITIVE_TOPOLOGY_LIST_RESTART_EXTENSION_NAME, names, &next)) {
		P.list_restart = has_lr.primitiveTopologyListRestart == VK_TRUE;
		P.patch_list_restart = has_lr.primitiveTopologyPatchListRestart == VK_TRUE;
	}
#endif
	P.color_write = has_cw.colorWriteEnable && want_extension(ext, next_n, "VK_EXT_color_write_enable", names, &next);
	if (!want_extension(ext, next_n, "VK_KHR_line_rasterization", names, &next))
		want_extension(ext, next_n, "VK_EXT_line_rasterization", names, &next);
#if PRESENT_DMABUF
	if (P.window) {
		uint32_t dn = 0, dk;
		const char *const *de = vkdb_device_extensions(&dn);
		P.dmabuf_dev_ok = vkdb_supported(P.pd, P.dmabuf_missing, sizeof P.dmabuf_missing);
		if (P.dmabuf_dev_ok) {
			for (dk = 0; dk < dn; dk++)
				if (!want_extension(ext, next_n, de[dk], names, &next))
					P.dmabuf_dev_ok = 0;
#ifdef VK_EXT_QUEUE_FAMILY_FOREIGN_EXTENSION_NAME
			P.dmabuf_foreign = want_extension(ext, next_n, VK_EXT_QUEUE_FAMILY_FOREIGN_EXTENSION_NAME,
							  names, &next);
#endif
		}
	}
#else
	if (P.window)
		want_extension(ext, next_n, "VK_KHR_swapchain", names, &next);
#endif
	/* textures: pushed descriptors (the planner's other plan: a set of tex_pool), custom border colours
	   (build-time: vklimits.h) */
	P.push_descriptor = !key_off("vkCmdPushDescriptorSet") &&
		want_extension(ext, next_n, "VK_KHR_push_descriptor", names, &next);
	P.max_push_descriptors = 32u;
#ifdef VK_KHR_push_descriptor
	if (P.push_descriptor) {
		VkPhysicalDevicePushDescriptorPropertiesKHR pdp;
		VkPhysicalDeviceProperties2 p2;
		memset(&pdp, 0, sizeof pdp);
		pdp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PUSH_DESCRIPTOR_PROPERTIES_KHR;
		memset(&p2, 0, sizeof p2);
		p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		p2.pNext = &pdp;
		vkGetPhysicalDeviceProperties2(P.pd, &p2);
		if (pdp.maxPushDescriptors > 0u)
			P.max_push_descriptors = pdp.maxPushDescriptors;
	}
#endif
#if PRESENT_CUSTOM_BORDER
	P.custom_border = KIT_VK_FEATURE_CUSTOM_BORDER_COLORS && KIT_VK_FEATURE_CUSTOM_BORDER_COLOR_WITHOUT_FORMAT &&
		has_cb.customBorderColors && has_cb.customBorderColorWithoutFormat &&
		want_extension(ext, next_n, "VK_EXT_custom_border_color", names, &next);
#endif
	/* OpFmaKHR, where the build's translators write it (build-time: vklimits.h; gpuvk-sm53/sm86) */
	P.fma = 0; P.fma64 = 0;
#if PRESENT_FMA
	if (((KIT_VK_FEATURE_SHADER_FMA_FLOAT32 && has_fma.shaderFmaFloat32) || (KIT_VK_FEATURE_SHADER_FMA_FLOAT64 && has_fma.shaderFmaFloat64)) && want_extension(ext, next_n, "VK_KHR_shader_fma", names, &next)) {
		P.fma = KIT_VK_FEATURE_SHADER_FMA_FLOAT32 && has_fma.shaderFmaFloat32; P.fma64 = KIT_VK_FEATURE_SHADER_FMA_FLOAT64 && has_fma.shaderFmaFloat64;
	}
#endif
	/* clip z in [-w, w] (VK_EXT_depth_clip_control) and unrestricted viewport depth range
	   (VK_EXT_depth_range_unrestricted, paired with it by src/isel/gxmvk.lisp's form 1) */
	memset(&dcc, 0, sizeof dcc);
	dcc.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DEPTH_CLIP_CONTROL_FEATURES_EXT;
	if (has_extension(ext, next_n, "VK_EXT_depth_clip_control")) {
		memset(&f2, 0, sizeof f2);
		f2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		f2.pNext = &dcc;
		vkGetPhysicalDeviceFeatures2(P.pd, &f2);
		if (!dcc.depthClipControl || !want_extension(ext, next_n, "VK_EXT_depth_clip_control", names, &next))
			dcc.depthClipControl = VK_FALSE;
		dcc.pNext = NULL;
	}
	want_extension(ext, next_n, "VK_EXT_depth_range_unrestricted", names, &next);
	/* a pixel's colour read in place (headers without the extension: compiled out, the device taken as without it) */
	P.local_read = 0;
#if XSPE_VK_HAS_KHR_DYNAMIC_RENDERING_LOCAL_READ
	memset(&lr, 0, sizeof lr);
	lr.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DYNAMIC_RENDERING_LOCAL_READ_FEATURES_KHR;
	if (has_extension(ext, next_n, "VK_KHR_dynamic_rendering_local_read")) {
		memset(&f2, 0, sizeof f2);
		f2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		f2.pNext = &lr;
		vkGetPhysicalDeviceFeatures2(P.pd, &f2);
		if (lr.dynamicRenderingLocalRead)
			P.local_read = want_extension(ext, next_n, "VK_KHR_dynamic_rendering_local_read", names, &next);
		lr.pNext = NULL;
	}
#endif
	P.host_image_copy = 0;
#if defined(VK_EXT_host_image_copy)
	memset(&hic_f, 0, sizeof hic_f);
	hic_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_HOST_IMAGE_COPY_FEATURES_EXT;
	if (!key_off("VK_EXT_host_image_copy") && has_extension(ext, next_n, "VK_EXT_host_image_copy")) {
		VkPhysicalDeviceHostImageCopyPropertiesEXT hic_p;
		VkPhysicalDeviceProperties2 p2;
		memset(&f2, 0, sizeof f2);
		f2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		f2.pNext = &hic_f;
		vkGetPhysicalDeviceFeatures2(P.pd, &f2);
		memset(&hic_p, 0, sizeof hic_p);
		hic_p.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_HOST_IMAGE_COPY_PROPERTIES_EXT;
		memset(&p2, 0, sizeof p2);
		p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		p2.pNext = &hic_p;
		vkGetPhysicalDeviceProperties2(P.pd, &p2);
		if (hic_f.hostImageCopy && want_extension(ext, next_n, "VK_EXT_host_image_copy", names, &next))
			P.host_image_copy = 1;
		hic_f.pNext = NULL;
	}
#endif

	memset(&qi, 0, sizeof qi);
	qi.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qi.queueFamilyIndex = P.family;
	qi.queueCount = 1;
	qi.pQueuePriorities = &prio;
	memset(&cw, 0, sizeof cw);
	cw.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_COLOR_WRITE_ENABLE_FEATURES_EXT;
	cw.colorWriteEnable = VK_TRUE;
	memset(&clip, 0, sizeof clip);
	clip.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DEPTH_CLIP_ENABLE_FEATURES_EXT;
	clip.pNext = &cw;
	clip.depthClipEnable = VK_TRUE;
	memset(&f13, 0, sizeof f13);
	f13.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_3_FEATURES;
	f13.pNext = &clip;
	f13.dynamicRendering = VK_TRUE;
	f13.shaderDemoteToHelperInvocation = has13.shaderDemoteToHelperInvocation;
	memset(&f12, 0, sizeof f12);
	f12.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES;
	f12.pNext = &f13;
	f12.separateDepthStencilLayouts = VK_TRUE;
	f12.timelineSemaphore = has12.timelineSemaphore;
	P.has_timeline = (has12.timelineSemaphore == VK_TRUE) ? 1 : 0;
	memset(&f2, 0, sizeof f2);
	f2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
	f2.pNext = &f12;
	f2.features.fillModeNonSolid = has.fillModeNonSolid;
	f2.features.wideLines = has.wideLines;
	f2.features.depthClamp = has.depthClamp;
	f2.features.depthBiasClamp = !key_off("depthBiasClamp") && has.depthBiasClamp ? VK_TRUE : VK_FALSE;
	if (f2.features.depthBiasClamp == VK_TRUE && P.next_on < 32)
		P.ext_on[P.next_on++] = key_hash("depthBiasClamp");
	f2.features.depthBounds = KIT_VK_FEATURE_DEPTH_BOUNDS && has.depthBounds ? VK_TRUE : VK_FALSE;
	f2.features.logicOp = has.logicOp;
	f2.features.samplerAnisotropy = KIT_VK_FEATURE_SAMPLER_ANISOTROPY && has.samplerAnisotropy ? VK_TRUE : VK_FALSE;
	f2.features.textureCompressionBC =
		!key_off("textureCompressionBC") && KIT_VK_FEATURE_TEXTURE_COMPRESSION_BC && has.textureCompressionBC ? VK_TRUE : VK_FALSE;
	f2.features.textureCompressionASTC_LDR =
		!key_off("textureCompressionASTC_LDR") && KIT_VK_FEATURE_TEXTURE_COMPRESSION_ASTC_LDR && has.textureCompressionASTC_LDR ? VK_TRUE : VK_FALSE;
	f2.features.textureCompressionETC2 =
		!key_off("textureCompressionETC2") && KIT_VK_FEATURE_TEXTURE_COMPRESSION_ETC2 && has.textureCompressionETC2 ? VK_TRUE : VK_FALSE;
	f12.samplerMirrorClampToEdge = KIT_VK_FEATURE_SAMPLER_MIRROR_CLAMP_TO_EDGE && has12.samplerMirrorClampToEdge ? VK_TRUE : VK_FALSE;
	f12.samplerFilterMinmax = KIT_VK_FEATURE_SAMPLER_FILTER_MINMAX && has12.samplerFilterMinmax ? VK_TRUE : VK_FALSE;
	f12.shaderOutputLayer = has12.shaderOutputLayer;
	f12.shaderOutputViewportIndex = has12.shaderOutputViewportIndex;
	f12.drawIndirectCount = has12.drawIndirectCount;
	f2.features.drawIndirectFirstInstance = has.drawIndirectFirstInstance;
	P.draw_indirect_first_instance = has.drawIndirectFirstInstance == VK_TRUE;
	f2.features.multiDrawIndirect = has.multiDrawIndirect;
	P.multi_draw_indirect = has.multiDrawIndirect == VK_TRUE;
	f2.features.multiViewport = has.multiViewport;
	f2.features.shaderClipDistance = KIT_VK_FEATURE_SHADER_CLIP_DISTANCE && has.shaderClipDistance ? VK_TRUE : VK_FALSE; /* translated vertex programs */
	/* the GS's rasterizer (raster.lisp's 32-bit memory) needs it; asked of this device, not the build's */
	f2.features.robustBufferAccess = !key_off("robustBufferAccess") ? has.robustBufferAccess : VK_FALSE;
	f2.features.independentBlend = has.independentBlend;
	f2.features.sampleRateShading = has.sampleRateShading;
	f2.features.largePoints = has.largePoints;
	f2.features.occlusionQueryPrecise = has.occlusionQueryPrecise;
	P.occ_precise = has.occlusionQueryPrecise == VK_TRUE;
	f2.features.shaderInt64 = has.shaderInt64;
	P.int64 = has.shaderInt64 == VK_TRUE;
	f2.features.shaderFloat64 = has.shaderFloat64;
	P.float64 = has.shaderFloat64 == VK_TRUE;
	f2.features.tessellationShader = has.tessellationShader;
	P.tess_shader = has.tessellationShader == VK_TRUE;
	f2.features.geometryShader = has.geometryShader;
	P.geom_shader = has.geometryShader == VK_TRUE;
	f2.features.fragmentStoresAndAtomics = has.fragmentStoresAndAtomics;
	P.frag_sto_ok = has.fragmentStoresAndAtomics == VK_TRUE;
	f2.features.shaderStorageImageWriteWithoutFormat = has.shaderStorageImageWriteWithoutFormat;
	P.sto_write_no_fmt = has.shaderStorageImageWriteWithoutFormat == VK_TRUE;
	f2.features.shaderStorageImageReadWithoutFormat = has.shaderStorageImageReadWithoutFormat;
	P.sto_read_no_fmt = has.shaderStorageImageReadWithoutFormat == VK_TRUE;
	f2.features.imageCubeArray = has.imageCubeArray;
	P.image_cube_array = has.imageCubeArray == VK_TRUE;
	f2.features.vertexPipelineStoresAndAtomics = has.vertexPipelineStoresAndAtomics;
	P.so_vertex_stores = has.vertexPipelineStoresAndAtomics == VK_TRUE;
#if defined(KIT_VK_FORMAT_PICK) && !defined(KIT_VK_DYNAMIC)
	/* a spec or profile build samples the compressed formats the device has (present-pick-formats): enable them */
	f2.features.textureCompressionBC = !key_off("textureCompressionBC") ? has.textureCompressionBC : VK_FALSE;
	f2.features.textureCompressionASTC_LDR = !key_off("textureCompressionASTC_LDR") ? has.textureCompressionASTC_LDR : VK_FALSE;
	f2.features.textureCompressionETC2 = !key_off("textureCompressionETC2") ? has.textureCompressionETC2 : VK_FALSE;
#endif
	P.tex_bc = f2.features.textureCompressionBC == VK_TRUE;
	P.tex_astc_ldr = f2.features.textureCompressionASTC_LDR == VK_TRUE;
	P.tex_etc2 = f2.features.textureCompressionETC2 == VK_TRUE;
	if (!P.depth_clip)
		f13.pNext = P.color_write ? (void *)&cw : NULL;
	else if (!P.color_write)
		clip.pNext = NULL;
	memset(&di, 0, sizeof di);
	di.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	di.pNext = &f2;
	if (P.custom_border) {
		memset(&cb, 0, sizeof cb);
		cb.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_CUSTOM_BORDER_COLOR_FEATURES_EXT;
		cb.customBorderColors = VK_TRUE;
		cb.customBorderColorWithoutFormat = VK_TRUE;
		cb.pNext = f2.pNext;
		f2.pNext = &cb;
	}
#if XSPE_VK_HAS_KHR_DYNAMIC_RENDERING_LOCAL_READ
	if (P.local_read) {
		lr.dynamicRenderingLocalRead = VK_TRUE;
		lr.pNext = f2.pNext;
		f2.pNext = &lr;
	}
#endif
#if defined(VK_EXT_host_image_copy)
	if (P.host_image_copy) {
		hic_f.hostImageCopy = VK_TRUE;
		hic_f.pNext = f2.pNext;
		f2.pNext = &hic_f;
	}
#endif
#if defined(VK_KHR_maintenance5)
	if (has_m5.maintenance5 && want_extension(ext, next_n, "VK_KHR_maintenance5", names, &next)) {
		memset(&m5_f, 0, sizeof m5_f);
		m5_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MAINTENANCE_5_FEATURES_KHR;
		m5_f.maintenance5 = VK_TRUE;
		m5_f.pNext = f2.pNext;
		f2.pNext = &m5_f;
	}
#endif
	if (dcc.depthClipControl) {
		dcc.pNext = f2.pNext;
		f2.pNext = &dcc;
	}
#if PRESENT_FMA
	if (P.fma || P.fma64) {
		memset(&fma, 0, sizeof fma);
		fma.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SHADER_FMA_FEATURES_KHR;
		fma.shaderFmaFloat32 = P.fma ? VK_TRUE : VK_FALSE; fma.shaderFmaFloat64 = P.fma64 ? VK_TRUE : VK_FALSE;
		fma.pNext = f2.pNext; f2.pNext = &fma;
	}
#endif
#if defined(VK_EXT_provoking_vertex)
	if (P.provoking_vertex) {
		memset(&pv_f, 0, sizeof pv_f);
		pv_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROVOKING_VERTEX_FEATURES_EXT;
		pv_f.provokingVertexLast = VK_TRUE;
		pv_f.pNext = f2.pNext;
		f2.pNext = &pv_f;
	}
#endif
#if defined(VK_EXT_primitive_topology_list_restart)
	if (P.list_restart || P.patch_list_restart) {
		memset(&lr_f, 0, sizeof lr_f);
		lr_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PRIMITIVE_TOPOLOGY_LIST_RESTART_FEATURES_EXT;
		lr_f.primitiveTopologyListRestart = P.list_restart ? VK_TRUE : VK_FALSE;
		lr_f.primitiveTopologyPatchListRestart = P.patch_list_restart ? VK_TRUE : VK_FALSE;
		lr_f.pNext = f2.pNext;
		f2.pNext = &lr_f;
	}
#endif
#if defined(VK_EXT_conditional_rendering)
	if (P.cond_render) {
		memset(&cond_f, 0, sizeof cond_f);
		cond_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_CONDITIONAL_RENDERING_FEATURES_EXT;
		cond_f.conditionalRendering = VK_TRUE;
		cond_f.pNext = f2.pNext;
		f2.pNext = &cond_f;
	}
#endif
#if defined(VK_EXT_vertex_attribute_divisor)
	if (P.vertex_attrib_divisor) {
		memset(&vad_f, 0, sizeof vad_f);
		vad_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VERTEX_ATTRIBUTE_DIVISOR_FEATURES_EXT;
		vad_f.vertexAttributeInstanceRateDivisor = VK_TRUE;
		vad_f.vertexAttributeInstanceRateZeroDivisor = P.vertex_attrib_zero_divisor ? VK_TRUE : VK_FALSE;
		vad_f.pNext = f2.pNext;
		f2.pNext = &vad_f;
	}
#endif
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	/* VK_KHR_present_id and VK_KHR_present_wait, where the device has both: the vblank each frame was shown at,
	   the frame schedule's stamp (docs/hostisa.md) */
	P.present_wait = 0;
	if (P.window && has_extension(ext, next_n, "VK_KHR_present_id") && has_extension(ext, next_n, "VK_KHR_present_wait")) {
		VkPhysicalDeviceFeatures2 q2;
		memset(&q2, 0, sizeof q2);
		memset(&pid_f, 0, sizeof pid_f);
		memset(&pw_f, 0, sizeof pw_f);
		q2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		pid_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PRESENT_ID_FEATURES_KHR;
		pw_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PRESENT_WAIT_FEATURES_KHR;
		q2.pNext = &pid_f;
		pid_f.pNext = &pw_f;
		vkGetPhysicalDeviceFeatures2(P.pd, &q2);
		if (pid_f.presentId && pw_f.presentWait && want_extension(ext, next_n, "VK_KHR_present_id", names, &next) &&
		    want_extension(ext, next_n, "VK_KHR_present_wait", names, &next)) {
			pid_f.pNext = &pw_f;
			pw_f.pNext = f2.pNext;
			f2.pNext = &pid_f;
			P.present_wait = 1;
		}
	}
#endif
#ifdef VK_EXT_external_memory_host
	P.ext_mem_host = 0;
	P.ext_mem_host_align = 0;
	if (!key_off("VK_EXT_external_memory_host") &&
	    !key_off("VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT") &&
	    want_extension(ext, next_n, VK_EXT_EXTERNAL_MEMORY_HOST_EXTENSION_NAME, names, &next)) {
		VkPhysicalDeviceProperties2 p2;
		VkPhysicalDeviceExternalMemoryHostPropertiesEXT hp;
		memset(&p2, 0, sizeof p2);
		memset(&hp, 0, sizeof hp);
		p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
		hp.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_EXTERNAL_MEMORY_HOST_PROPERTIES_EXT;
		p2.pNext = &hp;
		vkGetPhysicalDeviceProperties2(P.pd, &p2);
		if (host_import_supported(P.pd) && hp.minImportedHostPointerAlignment > 0 &&
		    (hp.minImportedHostPointerAlignment & (hp.minImportedHostPointerAlignment - 1)) == 0) {
			P.ext_mem_host = 1;
			P.ext_mem_host_align = (uint64_t)hp.minImportedHostPointerAlignment;
		}
	}
#endif
#ifdef VK_EXT_mesh_shader
	P.mesh_shader = 0;
	P.cmd_draw_mesh_tasks = NULL;
	if (!key_off("VK_EXT_mesh_shader") && has_extension(ext, next_n, VK_EXT_MESH_SHADER_EXTENSION_NAME)) {
		VkPhysicalDeviceFeatures2 mq;
		memset(&mq, 0, sizeof mq);
		memset(&mesh_f, 0, sizeof mesh_f);
		mq.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
		mesh_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MESH_SHADER_FEATURES_EXT;
		mq.pNext = &mesh_f;
		vkGetPhysicalDeviceFeatures2(P.pd, &mq);
		if (mesh_f.meshShader && mesh_f.taskShader &&
		    want_extension(ext, next_n, VK_EXT_MESH_SHADER_EXTENSION_NAME, names, &next)) {
			memset(&mesh_f, 0, sizeof mesh_f);
			mesh_f.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MESH_SHADER_FEATURES_EXT;
			mesh_f.meshShader = VK_TRUE;
			mesh_f.taskShader = VK_TRUE;
			mesh_f.pNext = f2.pNext;
			f2.pNext = &mesh_f;
			P.mesh_shader = 1;
		}
	}
#endif
	di.queueCreateInfoCount = 1;
	di.pQueueCreateInfos = &qi;
	di.enabledExtensionCount = next;
	di.ppEnabledExtensionNames = names;
	r = vkCreateDevice(P.pd, &di, NULL, &P.dev);
	if (r != VK_SUCCESS) {
		fail("vkCreateDevice", r);
		return -1;
	}
	CTIL_N(vk_record_device)(P.pd, &di);
#if defined(VK_EXT_host_image_copy)
	if (P.host_image_copy) {
		P.copy_mem_to_image =
			(PFN_vkCopyMemoryToImageEXT)vkGetDeviceProcAddr(P.dev, "vkCopyMemoryToImageEXT");
		P.transition_image_layout =
			(PFN_vkTransitionImageLayoutEXT)vkGetDeviceProcAddr(P.dev, "vkTransitionImageLayoutEXT");
		if (!P.copy_mem_to_image || !P.transition_image_layout)
			P.host_image_copy = 0;
	}
#endif
#ifdef VK_EXT_mesh_shader
	if (P.mesh_shader) {
		P.cmd_draw_mesh_tasks =
			(PFN_vkCmdDrawMeshTasksEXT)vkGetDeviceProcAddr(P.dev, "vkCmdDrawMeshTasksEXT");
		if (!P.cmd_draw_mesh_tasks)
			P.mesh_shader = 0;
	}
#endif
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	if (P.present_wait) {
		P.wait_present = (PFN_vkWaitForPresentKHR)vkGetDeviceProcAddr(P.dev, "vkWaitForPresentKHR");
		if (!P.wait_present)
			P.present_wait = 0;
	}
#endif
	vkGetDeviceQueue(P.dev, P.family, 0, &P.queue);
#ifdef VK_EXT_external_memory_host
	P.get_mem_host_props = NULL;
	if (P.ext_mem_host) {
		P.get_mem_host_props = (PFN_vkGetMemoryHostPointerPropertiesEXT)
			vkGetDeviceProcAddr(P.dev, "vkGetMemoryHostPointerPropertiesEXT");
		if (!P.get_mem_host_props) {
			P.ext_mem_host = 0;
			P.ext_mem_host_align = 0;
		}
	}
#endif
	CTIL_N(vk_device) = P.dev;
	pipe_cache_open();
	P.cmd_bind_vb2 = NULL;
	if (!key_off("vkCmdBindVertexBuffers2")) {
		P.cmd_bind_vb2 = (PFN_vkCmdBindVertexBuffers2)vkGetDeviceProcAddr(P.dev, "vkCmdBindVertexBuffers2");
		if (!P.cmd_bind_vb2 && !key_off("vkCmdBindVertexBuffers2EXT"))
			P.cmd_bind_vb2 = (PFN_vkCmdBindVertexBuffers2)vkGetDeviceProcAddr(P.dev,
				"vkCmdBindVertexBuffers2EXT");
	}
	P.cmd_draw_indirect_count = NULL;
	P.cmd_draw_indexed_indirect_count = NULL;
	if (f12.drawIndirectCount) {
		P.cmd_draw_indirect_count = (PFN_vkCmdDrawIndirectCount)vkGetDeviceProcAddr(P.dev,
			"vkCmdDrawIndirectCount");
		if (!P.cmd_draw_indirect_count)
			P.cmd_draw_indirect_count = (PFN_vkCmdDrawIndirectCount)vkGetDeviceProcAddr(P.dev,
				"vkCmdDrawIndirectCountKHR");
		P.cmd_draw_indexed_indirect_count = (PFN_vkCmdDrawIndexedIndirectCount)vkGetDeviceProcAddr(P.dev,
			"vkCmdDrawIndexedIndirectCount");
		if (!P.cmd_draw_indexed_indirect_count)
			P.cmd_draw_indexed_indirect_count = (PFN_vkCmdDrawIndexedIndirectCount)vkGetDeviceProcAddr(P.dev,
				"vkCmdDrawIndexedIndirectCountKHR");
	}
#if defined(VK_EXT_conditional_rendering)
	P.cmd_begin_cond = NULL;
	P.cmd_end_cond = NULL;
	P.cond_active = 0;
	if (P.cond_render) {
		P.cmd_begin_cond = (PFN_vkCmdBeginConditionalRenderingEXT)vkGetDeviceProcAddr(P.dev,
			"vkCmdBeginConditionalRenderingEXT");
		P.cmd_end_cond = (PFN_vkCmdEndConditionalRenderingEXT)vkGetDeviceProcAddr(P.dev,
			"vkCmdEndConditionalRenderingEXT");
		if (!P.cmd_begin_cond || !P.cmd_end_cond)
			P.cond_render = 0;
	}
#endif
	return 0;
}

#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
/* window W's swapchain at the surface's size now; a second call (the window's size changed, or the swapchain is
 * out of date) makes the new one from the old, which then goes */
static int make_swapchain(uint32_t w)
{
	struct swin *sw = &P.win[w];
	VkSurfaceCapabilitiesKHR caps;
	VkSurfaceFormatKHR formats[32];
	uint32_t nf = 32, i;
	VkSwapchainCreateInfoKHR si;
	VkSemaphoreCreateInfo sem;
	VkSwapchainKHR old = sw->swapchain;
	VkResult r;
	vkGetPhysicalDeviceSurfaceCapabilitiesKHR(P.pd, sw->surface, &caps);
	vkGetPhysicalDeviceSurfaceFormatsKHR(P.pd, sw->surface, &nf, formats);
	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SWAPCHAIN_CREATE_INFO_KHR;
	si.surface = sw->surface;
	si.minImageCount = caps.minImageCount + 1;
	if (caps.maxImageCount && si.minImageCount > caps.maxImageCount)
		si.minImageCount = caps.maxImageCount;
	si.imageFormat = formats[0].format;
	si.imageColorSpace = formats[0].colorSpace;
	for (i = 0; i < nf; i++)
		if (formats[i].format == VK_FORMAT_B8G8R8A8_UNORM) {
			si.imageFormat = formats[i].format;
			si.imageColorSpace = formats[i].colorSpace;
		}
	si.imageExtent = caps.currentExtent;
	if (si.imageExtent.width == 0xFFFFFFFFu) {
		uint32_t pw = P.width, ph = P.height;
		win_pixel_size(w, &pw, &ph);
		si.imageExtent.width = pw;
		si.imageExtent.height = ph;
	}
	si.imageArrayLayers = 1;
	si.imageUsage = VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;
	si.imageSharingMode = VK_SHARING_MODE_EXCLUSIVE;
	si.preTransform = caps.currentTransform;
	si.compositeAlpha = VK_COMPOSITE_ALPHA_OPAQUE_BIT_KHR;
	/* the present mode the run wants (the window state's, --present), where the surface has it; FIFO, which every
	   surface has [VKSPEC] (VkPresentModeKHR), else. The one in use goes back into the state */
	si.presentMode = VK_PRESENT_MODE_FIFO_KHR;
	{
		static const VkPresentModeKHR want[3] = { VK_PRESENT_MODE_FIFO_KHR, VK_PRESENT_MODE_MAILBOX_KHR,
							  VK_PRESENT_MODE_IMMEDIATE_KHR };
		VkPresentModeKHR modes[8];
		uint32_t nm = 8, m = CTIL_N(win_load32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][CTIL_WIN_I(w)]);
		if (m < 3 && vkGetPhysicalDeviceSurfacePresentModesKHR(P.pd, sw->surface, &nm, modes) >= 0)
			for (i = 0; i < nm; i++)
				if (modes[i] == want[m])
					si.presentMode = want[m];
		sw->asked = m;
		sw->mode = m < 3 && si.presentMode == want[m] ? m : CTIL_WIN_FIFO;
		CTIL_N(win_store32)(&CTIL_N(win).present[CTIL_WIN_I(w)], sw->mode);
	}
	si.clipped = VK_TRUE;
	si.oldSwapchain = old;
	r = vkCreateSwapchainKHR(P.dev, &si, NULL, &sw->swapchain);
	if (old != VK_NULL_HANDLE)
		vkDestroySwapchainKHR(P.dev, old, NULL);
	for (i = 0; i < 8; i++)
		if (sw->rendered[i]) {
			vkDestroySemaphore(P.dev, sw->rendered[i], NULL);
			sw->rendered[i] = VK_NULL_HANDLE;
		}
	if (r != VK_SUCCESS) {
		sw->swapchain = VK_NULL_HANDLE;
		sw->count = 0;
		fail("vkCreateSwapchainKHR", r);
		return -1;
	}
	sw->extent = si.imageExtent;
	sw->format = (uint32_t)si.imageFormat;
	sw->count = 8;
	if (vkGetSwapchainImagesKHR(P.dev, sw->swapchain, &sw->count, sw->images) != VK_SUCCESS ||
	    sw->count < caps.minImageCount)
		return -1;
	/* 2-slot upload retirement caps presented frames in flight at 2; mid-frame flushes do not acquire images. */
	{
		uint32_t slots = sw->count - caps.minImageCount + 1u;
		if (slots < 2u && P.in_flight > 1u) {
			if (P.open)
				return -1;
			P.in_flight = 1u;
		}
	}
	memset(&sem, 0, sizeof sem);
	sem.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
	/* one a swapchain image: a present still waiting on an image's semaphore never shares it with the next */
	for (i = 0; i < sw->count; i++)
		vkCreateSemaphore(P.dev, &sem, NULL, &sw->rendered[i]);
	for (i = 0; i < FRAMES_IN_FLIGHT; i++)
		if (sw->acquired_sem[i] == VK_NULL_HANDLE)
			vkCreateSemaphore(P.dev, &sem, NULL, &sw->acquired_sem[i]);
	return 0;
}

/* every window's swapchain, and whether the frames go to them directly: MAILBOX or IMMEDIATE on all of them, and
   the direct path the one the build's table priced best (else copied in every mode, said once); with the paths
   unpriced for the build's device (HOSTISA_VULKAN_PATH 0), the mode's path, said once */
static int make_swapchains(void)
{
	uint32_t w;
	P.direct = 1;
	for (w = 0; w < CTIL_WIN_N; w++) {
		VkFormatProperties fp;
		if (make_swapchain(w))
			return -1;
		vkGetPhysicalDeviceFormatProperties(P.pd, (VkFormat)P.win[w].format, &fp);
		if (P.win[w].mode == CTIL_WIN_FIFO || !(fp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_DST_BIT))
			P.direct = 0;
	}
#if defined(HOSTISA_VULKAN_PATH) && defined(HC_VULKAN_PATH_DIRECT)
#if HOSTISA_VULKAN_PATH == 0
	/* the paths are priced on another device than the build's: the path the mode gives is kept, said once */
	{
		static int said;
		if (!said++)
			fprintf(stderr, "present: present path unpriced for %s: %s kept (src/hostisa/gpu/vk.lisp :paths, no cost "
					"model measured on this device)\n", HOSTISA_VULKAN_PATH_UNPRICED, P.direct ? "direct" : "copied");
	}
#else
	if (P.direct && HOSTISA_VULKAN_PATH != HC_VULKAN_PATH_DIRECT) {
		static int said;
		P.direct = 0;
		if (!said++)
			fprintf(stderr, "present: MAILBOX or IMMEDIATE, the frames copied, not direct: the build's table priced the "
					"copied path better (HOSTISA_VULKAN_PATH, src/hostisa/gpu/vk.lisp)\n");
	}
#endif
#endif
	P.use_direct = (uint32_t)P.direct;
	return 0;
}
#endif

/* the texture sets a frame may bind without push descriptors: its draws */
#define TEXTURE_SETS (P.cap.sets)

/* set 0 of the pipeline layout: TEXTURE_BINDINGS combined image samplers,
   pushed (VK_KHR_push_descriptor) or, without it, a set of tex_pool written
   and bound per draw (the description's planner: VK-EMIT-DESCRIPTORS) */
static int make_texture_set_layout(void)
{
	VkDescriptorSetLayoutBinding b[TEXTURE_BINDINGS];
	VkDescriptorSetLayoutBinding fb[1 + 8];
	VkDescriptorSetLayoutCreateInfo ci, fci;
	uint32_t i, n = 0, fn = 0, sto_n = 0;
	memset(b, 0, sizeof b);
	for (i = 0; i < P.cap.textures; i++) {
		b[n].binding = i;
		b[n].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
		b[n].descriptorCount = 1;
		b[n].stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_TESSELLATION_CONTROL_BIT | VK_SHADER_STAGE_TESSELLATION_EVALUATION_BIT | VK_SHADER_STAGE_GEOMETRY_BIT | VK_SHADER_STAGE_FRAGMENT_BIT
#ifdef VK_EXT_mesh_shader
			| (P.mesh_shader ? (VK_SHADER_STAGE_TASK_BIT_EXT | VK_SHADER_STAGE_MESH_BIT_EXT) : 0)
#endif
			;
		n++;
	}
	if (P.frag_sto_ok) {
		sto_n = P.cap.storage;
		if (sto_n > 8u)
			sto_n = 8u;
	}
	/* Vulkan spec (VUID-VkDescriptorSetLayoutCreateInfo-flags-00281): push descriptor layouts
	 * cannot exceed maxPushDescriptors. Input attachment (binding 32) and fragment storage images
	 * (bindings 33..40) live in set 3 so set 0 stays <= 32 samplers with both push_descriptor and
	 * local_read active simultaneously. */
	if (P.push_descriptor) {
		uint32_t limit = P.max_push_descriptors ? P.max_push_descriptors : 32u;
		if (n > limit) {
			fprintf(stderr, "present: set 0 needs %u bindings (> maxPushDescriptors %u); falling back to tex_pool\n",
				(unsigned)n, (unsigned)limit);
			P.push_descriptor = 0;
		}
	}
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	ci.flags = P.push_descriptor ? VK_DESCRIPTOR_SET_LAYOUT_CREATE_PUSH_DESCRIPTOR_BIT_KHR : 0;
	ci.bindingCount = n;
	ci.pBindings = b;
	if (vkCreateDescriptorSetLayout(P.dev, &ci, NULL, &P.tex_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_set_layout)(P.tex_layout, &ci);
	if (!P.push_descriptor) {
		VkDescriptorPoolSize ps;
		VkDescriptorPoolCreateInfo pi;
		uint32_t s;
		ps.type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
		ps.descriptorCount = TEXTURE_SETS * P.cap.textures;
		memset(&pi, 0, sizeof pi);
		pi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		pi.maxSets = TEXTURE_SETS;
		pi.poolSizeCount = 1;
		pi.pPoolSizes = &ps;
		for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
			if (vkCreateDescriptorPool(P.dev, &pi, NULL, &P.tex_pool[s]) != VK_SUCCESS)
				return -1;
		}
	}
	/* Set 3: optional local_read input attachment (binding 32) + fragment storage images (bindings 33..40),
	 * allocated only on draws that actually bind color-view or fs-su != 0. */
	memset(fb, 0, sizeof fb);
	if (P.local_read) {
		fb[fn].binding = TEXTURE_BINDINGS;
		fb[fn].descriptorType = VK_DESCRIPTOR_TYPE_INPUT_ATTACHMENT;
		fb[fn].descriptorCount = 1;
		fb[fn].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
		fn++;
	}
	for (i = 0; i < sto_n; i++) {
		fb[fn].binding = TEXTURE_BINDINGS + 1u + i;
		fb[fn].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
		fb[fn].descriptorCount = 1;
		fb[fn].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
		fn++;
	}
	P.frag_sto_bindings = sto_n;
	memset(&fci, 0, sizeof fci);
	fci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	fci.bindingCount = fn;
	fci.pBindings = fn ? fb : NULL;
	if (vkCreateDescriptorSetLayout(P.dev, &fci, NULL, &P.frag_sto_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_set_layout)(P.frag_sto_layout, &fci);
	if (fn > 0u) {
		VkDescriptorPoolSize fps[2];
		VkDescriptorPoolCreateInfo fpi;
		uint32_t s, nfps = 0, fsets = P.local_read ? TEXTURE_SETS : P.cap.so_sets;
		if (P.local_read) {
			fps[nfps].type = VK_DESCRIPTOR_TYPE_INPUT_ATTACHMENT;
			fps[nfps].descriptorCount = fsets;
			nfps++;
		}
		if (sto_n > 0u) {
			fps[nfps].type = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
			fps[nfps].descriptorCount = fsets * sto_n;
			nfps++;
		}
		memset(&fpi, 0, sizeof fpi);
		fpi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		fpi.maxSets = fsets;
		fpi.poolSizeCount = nfps;
		fpi.pPoolSizes = fps;
		for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
			if (vkCreateDescriptorPool(P.dev, &fpi, NULL, &P.frag_sto_pool[s]) != VK_SUCCESS)
				return -1;
		}
	}
	return 0;
}

uint32_t CTIL_N(host_vkp_frag_sto_bindings)(void)
{
	return P.frag_sto_bindings;
}

uint64_t CTIL_N(host_vkp_frag_sto_pool)(void)
{
	return (uint64_t)(uintptr_t)P.frag_sto_pool[P.slot];
}

uint64_t CTIL_N(host_vkp_frag_sto_set_layout)(void)
{
	return (uint64_t)(uintptr_t)P.frag_sto_layout;
}

/* the pool of texture sets (0 with push descriptors) and their layout, for the description's
   VK-EMIT-DESCRIPTORS: a frame that draws more than TEXTURE_SETS times with textures has its later draws'
   sets refused there */
uint64_t CTIL_N(host_vkp_texture_pool)(void)
{
	return (uint64_t)(uintptr_t)P.tex_pool[P.slot];
}

uint64_t CTIL_N(host_vkp_texture_set_layout)(void)
{
	return (uint64_t)(uintptr_t)P.tex_layout;
}

/* in the rendering, before a draw whose fragment program reads its pixel's colour (set 0's binding 20,
   the description's): the earlier draws' colour writes made visible to the draw's reads (a by-region
   barrier; overlapping primitives of one draw read each other's undefined) */
void CTIL_N(host_vkp_read_barrier)(uint64_t command_buffer)
{
	VkMemoryBarrier mb;
	if (!P.local_read)
		return;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_INPUT_ATTACHMENT_READ_BIT;
	vkr_cmd_pipeline_barrier((VkCommandBuffer)(uintptr_t)command_buffer, VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
		VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, VK_DEPENDENCY_BY_REGION_BIT, 1, &mb, 0, NULL, 0, NULL);
}

/* set 1 of the pipeline layout, for translated programs: bindings 0 and 1 =
   the RSX's vertex and fragment constant banks (src/isel/rsxspvt.lisp),
   uniform buffers in the upload buffer at dynamic offsets
   (host_vkp_bind_programs); binding 2 = a GCN draw's data (src/isel/gcnspvt.lisp:
   its scalar tables and the buffers it reads), a storage buffer of gcn_data_bytes()
   at a dynamic offset (host_vkp_bind_gcn) */
#define VP_BANK_BYTES (516 * 16)
#define FP_BANK_BYTES (256 * 16)

static uint32_t prog_offsets[3];
static int prog_bound_valid;
static uint32_t prog_bound_chunk;
static uint32_t prog_bound_offsets[3];

static uint32_t cb_table_bytes(void)
{
	if (P.up_n == 1) {
		if (P.up_chunk >= (128u << 20))
			return 64u << 20;
		if (P.up_chunk >= (32u << 20))
			return 16u << 20;
		return 0;
	}
	if (P.up_n >= 3 && (P.up_chunk >= (32u << 20) || (UPLOAD_SIZE >= (128u << 20) && P.up_chunk >= (16u << 20))))
		return P.up_chunk;
	return 0;
}

static uint32_t gcn_data_bytes(void)
{
	/* Leave space for dynamic offsets and exclude the persistent table. */
	uint32_t usable = P.up_n == 1 ? P.up_chunk - cb_table_bytes() : P.up_chunk;
	uint32_t win = usable / (P.up_n == 1 ? 4u : 2u);
	return win < P.up_max_ssbo ? win : P.up_max_ssbo;
}

/* set 1 at OFFSETS (offsets of the upload space), in CHUNK's set: a machine uses bindings 0
   and 1 or binding 2, and those of the other keep what they were, in range of any chunk */
static void bind_program_set(VkCommandBuffer cb, VkPipelineBindPoint point, VkPipelineLayout layout,
	const uint32_t *offsets, uint32_t chunk)
{
	uint32_t local[3], gcn_range;
	if (P.up_chunk == 0 || chunk >= P.up_n)
		return;
	gcn_range = gcn_data_bytes();
	local[0] = offsets[0] % P.up_chunk;
	local[1] = offsets[1] % P.up_chunk;
	local[2] = offsets[2] % P.up_chunk;
	if (VP_BANK_BYTES > P.up_chunk || (uint64_t)local[0] + VP_BANK_BYTES > P.up_chunk)
		local[0] = 0;
	if (FP_BANK_BYTES > P.up_chunk || (uint64_t)local[1] + FP_BANK_BYTES > P.up_chunk)
		local[1] = 0;
	if ((uint64_t)local[2] + gcn_range > P.up_chunk)
		local[2] = 0;
	if (point == VK_PIPELINE_BIND_POINT_GRAPHICS) {
		if (prog_bound_valid && prog_bound_chunk == chunk &&
		    prog_bound_offsets[0] == local[0] && prog_bound_offsets[1] == local[1] &&
		    prog_bound_offsets[2] == local[2])
			return;
		prog_bound_valid = 1;
		prog_bound_chunk = chunk;
		prog_bound_offsets[0] = local[0];
		prog_bound_offsets[1] = local[1];
		prog_bound_offsets[2] = local[2];
	}
	vkr_cmd_bind_descriptor_sets(cb, point, layout, 1, 1, &P.prog_set[chunk], 3, local);
}

static int make_program_set(void)
{
	VkDescriptorSetLayoutBinding b[4];
	VkDescriptorSetLayoutCreateInfo dl;
	VkDescriptorPoolSize ps[3];
	VkDescriptorPoolCreateInfo pi;
	VkDescriptorSetAllocateInfo ai;
	VkDescriptorBufferInfo bi[4];
	VkWriteDescriptorSet w[3];
	uint32_t i, tcb;
	memset(b, 0, sizeof b);
	for (i = 0; i < 4; i++) {
		b[i].binding = i;
		b[i].descriptorType = i < 2 ? VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC
					    : (i == 2 ? VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC
						      : VK_DESCRIPTOR_TYPE_STORAGE_BUFFER);
		b[i].descriptorCount = 1;
		b[i].stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_TESSELLATION_CONTROL_BIT | VK_SHADER_STAGE_TESSELLATION_EVALUATION_BIT | VK_SHADER_STAGE_GEOMETRY_BIT | VK_SHADER_STAGE_FRAGMENT_BIT | VK_SHADER_STAGE_COMPUTE_BIT
#ifdef VK_EXT_mesh_shader
			| (P.mesh_shader ? (VK_SHADER_STAGE_TASK_BIT_EXT | VK_SHADER_STAGE_MESH_BIT_EXT) : 0)
#endif
			;
	}
	memset(&dl, 0, sizeof dl);
	dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	dl.bindingCount = 4;
	dl.pBindings = b;
	if (vkCreateDescriptorSetLayout(P.dev, &dl, NULL, &P.prog_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_set_layout)(P.prog_layout, &dl);
	ps[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
	ps[0].descriptorCount = 2;
	ps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
	ps[1].descriptorCount = 1;
	ps[2].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	ps[2].descriptorCount = 1;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	ps[0].descriptorCount *= P.up_n;
	ps[1].descriptorCount *= P.up_n;
	ps[2].descriptorCount *= P.up_n;
	pi.maxSets = P.up_n;
	pi.poolSizeCount = 3;
	pi.pPoolSizes = ps;
	if (vkCreateDescriptorPool(P.dev, &pi, NULL, &P.dpool) != VK_SUCCESS)
		return -1;
	tcb = cb_table_bytes();
	for (i = 0; i < P.up_n; i++) {
		memset(&ai, 0, sizeof ai);
		ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool = P.dpool;
		ai.descriptorSetCount = 1;
		ai.pSetLayouts = &P.prog_layout;
		if (vkAllocateDescriptorSets(P.dev, &ai, &P.prog_set[i]) != VK_SUCCESS)
			return -1;
		bi[0].buffer = bi[1].buffer = bi[2].buffer = P.up_buf[i];
		bi[3].buffer = (P.up_n > 1 && tcb) ? P.up_buf[P.up_n - 1] : P.up_buf[i];
		bi[0].offset = bi[1].offset = bi[2].offset = 0;
		bi[0].range = VP_BANK_BYTES < P.up_chunk ? VP_BANK_BYTES : P.up_chunk;
		bi[1].range = FP_BANK_BYTES < P.up_chunk ? FP_BANK_BYTES : P.up_chunk;
		bi[2].range = gcn_data_bytes();
		bi[3].offset = (P.up_n > 1 && tcb) ? 0 : (tcb ? (P.up_chunk - tcb) : 0);
		bi[3].range = tcb ? tcb : P.up_chunk;
		memset(w, 0, sizeof w);
		w[0].sType = w[1].sType = w[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[0].dstSet = w[1].dstSet = w[2].dstSet = P.prog_set[i];
		w[0].descriptorCount = 2;
		w[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
		w[0].pBufferInfo = bi;
		w[1].dstBinding = 2;
		w[1].descriptorCount = 1;
		w[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
		w[1].pBufferInfo = &bi[2];
		w[2].dstBinding = 3;
		w[2].descriptorCount = 1;
		w[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[2].pBufferInfo = &bi[3];
		vkUpdateDescriptorSets(P.dev, 3, w, 0, NULL);
	}
	return 0;
}

uint32_t CTIL_N(host_vkp_shade_debug)(void)
{
	static int said;
	const char *v = CTIL_N(setting)("SHADE_DEBUG");
	char *end;
	unsigned long n;
	if (!v || !*v)
		return 0;
	n = strtoul(v, &end, 10);
	if (*end || n > 0xFFFFFFFFul) {
		if (!said)
			fprintf(stderr, "present: %s %s is not a number: the debug view is 0, none\n",
				CTIL_N(setting_said)("SHADE_DEBUG"), v);
		said = 1;
		return 0;
	}
	return (uint32_t)n;
}

/* the constant banks of the draws that follow: offsets into the upload buffer
   (multiples of minUniformBufferOffsetAlignment); a caller that binds only one
   stage's bank passes 0 for the other, so pick the chunk from the non-zero one */
void CTIL_N(host_vkp_bind_programs)(uint32_t vp_offset, uint32_t fp_offset)
{
	prog_offsets[0] = vp_offset;
	prog_offsets[1] = fp_offset;
	if (P.recording)
		bind_program_set(P.cb[P.slot], VK_PIPELINE_BIND_POINT_GRAPHICS, P.layout, prog_offsets,
			up_index(vp_offset ? vp_offset : fp_offset));
}

/* a GCN draw's data from OFFSET (a multiple of minStorageBufferOffsetAlignment, at most
   UPLOAD_SIZE - gcn_data_bytes()) for the draws that follow */
void CTIL_N(host_vkp_bind_gcn)(uint32_t offset)
{
	prog_offsets[2] = offset;
	if (P.recording)
		bind_program_set(P.cb[P.slot], VK_PIPELINE_BIND_POINT_GRAPHICS, P.layout, prog_offsets, up_index(offset));
}

void CTIL_N(host_vkp_bind_vertex_buffer)(uint64_t command_buffer, uint32_t binding, uint64_t buffer,
	uint64_t offset, uint64_t size)
{
	VkBuffer buf = (VkBuffer)(uintptr_t)buffer;
	VkDeviceSize off = (VkDeviceSize)offset;
	VkDeviceSize sz = (VkDeviceSize)size;
	uint32_t k;
	if (!P.open || !command_buffer || !buf || binding >= 16)
		return;
	for (k = 0; k < P.up_n; k++) {
		if (buf == P.up_buf[k]) {
			if (off >= P.up_chunk)
				return;
			if (sz == 0 || sz > (VkDeviceSize)P.up_chunk - off)
				sz = (VkDeviceSize)P.up_chunk - off;
			break;
		}
	}
	if (P.cmd_bind_vb2)
		vkr_cmd_bind_vertex_buffers2_one((VkCommandBuffer)(uintptr_t)command_buffer, P.cmd_bind_vb2,
			binding, buf, off, sz ? &sz : NULL, NULL);
	else
		vkr_cmd_bind_vertex_buffers((VkCommandBuffer)(uintptr_t)command_buffer, binding, 1, &buf, &off);
}

static void destroy_compute_layout(void)
{
	uint32_t s, k;
	if (P.comp_layout) {
		vkDestroyPipelineLayout(P.dev, P.comp_layout, NULL);
		P.comp_layout = VK_NULL_HANDLE;
	}
	for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
		for (k = 0; k < P.comp_pool_n[s]; k++) {
			if (P.comp_pools[s][k]) {
				vkDestroyDescriptorPool(P.dev, P.comp_pools[s][k], NULL);
				P.comp_pools[s][k] = VK_NULL_HANDLE;
			}
		}
		free(P.comp_pools[s]);
		P.comp_pools[s] = NULL;
		P.comp_pool_n[s] = 0;
		P.comp_pool_cap[s] = 0;
		P.comp_pool_cur[s] = 0;
		P.comp_pool_used[s] = 0;
		P.comp_sets[s] = 0;
	}
	if (P.comp_empty_pool) {
		vkDestroyDescriptorPool(P.dev, P.comp_empty_pool, NULL);
		P.comp_empty_pool = VK_NULL_HANDLE;
	}
	P.comp_empty_set = VK_NULL_HANDLE;
	if (P.comp_set_layout) {
		vkDestroyDescriptorSetLayout(P.dev, P.comp_set_layout, NULL);
		P.comp_set_layout = VK_NULL_HANDLE;
	}
}

int32_t CTIL_N(host_vkp_open)(uint32_t width, uint32_t height, uint32_t mode)
{
	VkApplicationInfo app;
	VkInstanceCreateInfo ii;
	VkCommandPoolCreateInfo pi;
	VkCommandBufferAllocateInfo ai;
	VkFenceCreateInfo fi;
	VkPipelineLayoutCreateInfo li;
	const char *exts[8];
	uint32_t next = 0;
	VkResult r;

	uint32_t kind = mode & 3;

	if (P.open)
		return 0;
	memset(&P, 0, sizeof P);
	VKP_STATE_SYNC();
	memset(prog_offsets, 0, sizeof prog_offsets);
	prog_bound_valid = 0;
	P.width = width;
	P.height = height;
	P.fullscreen = (mode & 4) != 0;
	P.up_want_local = (mode & 16) != 0;
#ifdef PRESENT_WINDOW
	if (kind == 1 || (kind == 0 && CTIL_N(win_available)())) {
		uint32_t w;
#if !PRESENT_DMABUF
		uint32_t n = 0, i;
		const char *const *se;
#endif
#if CTIL_SCREENS > 1
		{
			/* the screens' layout for the display (docs/window.md, "Layout"): the multiplexer's windows placed
			   so, or the one window's picture arranged so */
			uint32_t d = CTIL_N(win_display_now)();
			struct ctil_win_layout l;
			const char *ask = CTIL_N(setting)("SCREENS");
			if (CTIL_N(win_layout_ask)(ask))
				fprintf(stderr, "window: --screens %s is none of native, row and column: the layout that "
					"fits the display best is taken\n", ask);
			CTIL_N(win_layout_pick)(d & 0xFFFF, d >> 16, &l);
			CTIL_N(win_layout_say)();
		}
#endif
		for (w = 0; w < CTIL_WIN_N; w++) {
			uint32_t ww = width, wh = height;
#if CTIL_SCREENS > 1
			CTIL_N(win_screen_size)(w, width, height, &ww, &wh);
#endif
			if (CTIL_N(win_open)(w, ww, wh, CTIL_WIN_OPEN_VULKAN | (P.fullscreen ? CTIL_WIN_OPEN_FULLSCREEN : 0))) {
				while (w--)
					CTIL_N(win_close)(w);
				return -2;
			}
		}
#if !PRESENT_DMABUF
		se = CTIL_N(win_vk_extensions)(&n);
		for (i = 0; i < n && next < 8; i++)
			exts[next++] = se[i];
#endif
		P.window = 1;
		{
			const char *dump = CTIL_N(setting)("PRESENT_DUMP");
			if (dump)
				fprintf(stderr, "present: --dump-frames %s writes the frames of a headless "
					"run, and this one shows them in a window: none is written (give --headless)\n", dump);
		}
	}
#else
	if (kind == 1) {
		fprintf(stderr, "present: no window (built with no window host, XSPE_WINDOW_HOST=none)\n");
		return -2;
	}
	/* a display is there and a window is what the run asks for: this build has none to give */
	if (kind == 0 && (getenv("DISPLAY") != NULL || getenv("WAYLAND_DISPLAY") != NULL))
		return -5;
#endif
	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.pApplicationName = CTIL_NAME;
	app.apiVersion = VK_API_VERSION_1_3;
	memset(&ii, 0, sizeof ii);
	ii.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ii.pApplicationInfo = &app;
	ii.enabledExtensionCount = next;
	ii.ppEnabledExtensionNames = exts;
	r = vkCreateInstance(&ii, NULL, &P.inst);
	if (r != VK_SUCCESS) {
		fail("vkCreateInstance", r);
		goto open_fail_1;
	}
	if (pick_device())
		goto open_fail_1;
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	if (P.window) {
		uint32_t w;
		for (w = 0; w < CTIL_WIN_N; w++)
			if (CTIL_N(win_vk_surface)(w, P.inst, &P.win[w].surface))
				goto open_fail_2;
	}
#endif
	CTIL_N(vk_record_start)(CTIL_N(setting)("VK_PIPELINE_RECORDS"));
	if (make_device())
		goto open_fail_1;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	pi.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
	pi.queueFamilyIndex = P.family;
	vkCreateCommandPool(P.dev, &pi, NULL, &P.pool);
	P.in_flight = FRAMES_IN_FLIGHT;
	P.slot = 0;
	gpu_slot_ring_init(&P.sr);
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	ai.commandPool = P.pool;
	ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	ai.commandBufferCount = FRAMES_IN_FLIGHT;
	vkAllocateCommandBuffers(P.dev, &ai, P.cb);
	gpu_timeline_init(&P.tl);
	gpu_defer_init(&P.defer_ring);
	pbuf_pool_init(&P.pbuf_pool, PBUF_POOL_DEFAULT_BUDGET);
	memset(&fi, 0, sizeof fi);
	fi.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	{
		uint32_t s;
		VkQueryPoolCreateInfo qi;
		memset(&qi, 0, sizeof qi);
		qi.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
		qi.queryType = VK_QUERY_TYPE_OCCLUSION;
		qi.queryCount = QUERY_POOL_CAP;
		for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
			vkCreateFence(P.dev, &fi, NULL, &P.fence[s]);
			P.slot_submit_seq[s] = 0;
			P.slot_submit_ok[s] = 0;
			P.slot_ticket[s] = 0;
			if (vkCreateQueryPool(P.dev, &qi, NULL, &P.qpool[s]) == VK_SUCCESS)
				P.q_dirty[s] = 1;
		}
		vkCreateFence(P.dev, &fi, NULL, &P.one_shot_fence);
		if (P.has_timeline) {
			VkSemaphoreTypeCreateInfo stci;
			VkSemaphoreCreateInfo sci;
			memset(&stci, 0, sizeof stci);
			stci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO;
			stci.semaphoreType = VK_SEMAPHORE_TYPE_TIMELINE;
			stci.initialValue = 0;
			memset(&sci, 0, sizeof sci);
			sci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
			sci.pNext = &stci;
			if (vkCreateSemaphore(P.dev, &sci, NULL, &P.timeline_sem) != VK_SUCCESS) {
				P.timeline_sem = VK_NULL_HANDLE;
				P.has_timeline = 0;
			}
		}
	}
	gpu_slab_pool_init(&P.img_slabs, GPU_SLAB_DEFAULT_SIZE, GPU_SLAB_MAX_ALLOC);
	if (make_upload())
		goto open_fail_1;
	{
		VkDescriptorSetLayout sets[4];
		VkDescriptorSetLayoutBinding sob[5];
		VkDescriptorSetLayoutCreateInfo sdl;
		VkDescriptorPoolSize sps[2];
		VkDescriptorPoolCreateInfo spi;
		uint32_t si;
		memset(sob, 0, sizeof sob);
		for (si = 0; si < 5; si++) {
			sob[si].binding = 8u + si;
			sob[si].descriptorType = si < 4 ? VK_DESCRIPTOR_TYPE_STORAGE_BUFFER
							: VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
			sob[si].descriptorCount = 1;
			sob[si].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;
		}
		memset(&sdl, 0, sizeof sdl);
		sdl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
		sdl.bindingCount = 5;
		sdl.pBindings = sob;
		if (vkCreateDescriptorSetLayout(P.dev, &sdl, NULL, &P.so_layout) != VK_SUCCESS)
			goto open_fail_1;
		CTIL_N(vk_record_set_layout)(P.so_layout, &sdl);
		sps[0].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		sps[0].descriptorCount = 4u * P.cap.so_sets;
		sps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
		sps[1].descriptorCount = P.cap.so_sets;
		memset(&spi, 0, sizeof spi);
		spi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
		spi.maxSets = P.cap.so_sets;
		spi.poolSizeCount = 2;
		spi.pPoolSizes = sps;
		for (si = 0; si < FRAMES_IN_FLIGHT; si++)
			if (vkCreateDescriptorPool(P.dev, &spi, NULL, &P.so_pool[si]) != VK_SUCCESS)
				goto open_fail_1;
		if (make_buffer_in(256, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_VERTEX_BUFFER_BIT |
					VK_BUFFER_USAGE_TRANSFER_DST_BIT,
				   VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &P.so_dummy, &P.so_dummy_mem, NULL, NULL))
			goto open_fail_1;
		memset(&li, 0, sizeof li);
		li.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
		if (make_texture_set_layout()) {
			fail("the texture set layout", VK_ERROR_INITIALIZATION_FAILED);
			goto open_fail_1;
		}
		sets[0] = P.tex_layout;             /* set 0: textures (src/isel/rsxvktx.lisp) */
		if (make_program_set())
			goto open_fail_1;
		sets[1] = P.prog_layout;            /* set 1: the programs' constants (src/present/program.lisp) */
		sets[2] = P.so_layout;              /* set 2: stream-out buffers (8..11) + dynamic params (12) */
		sets[3] = P.frag_sto_layout;        /* set 3: fragment storage images (33..40) */
		li.setLayoutCount = 4;
		li.pSetLayouts = sets;
		if (vkCreatePipelineLayout(P.dev, &li, NULL, &P.layout) != VK_SUCCESS)
			goto open_fail_1;
		CTIL_N(vk_record_pipeline_layout)(P.layout, &li);
	}
	if (make_buffer(WRITEBACK_SIZE, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &P.wb_buf, &P.wb_mem, &P.wb_ptr))
		goto open_fail_1;
	P.ssbo_buf = VK_NULL_HANDLE;
	P.ssbo_mem = VK_NULL_HANDLE;
	P.ssbo_size = 0;
	if (P.cap.ssbo > 0 && P.cap.ssbo < 0x80000000u &&
	    make_buffer_in(P.cap.ssbo,
		    VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT |
		    VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT |
		    VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT,
		    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &P.ssbo_buf, &P.ssbo_mem, NULL, NULL) == 0)
		P.ssbo_size = P.cap.ssbo;
	P.depth_copy_buf = VK_NULL_HANDLE;
	P.depth_copy_mem = VK_NULL_HANDLE;
	P.depth_copy_size = 0;
#ifdef PRESENT_WINDOW
	if (P.window) {
		const char *mode = CTIL_N(setting)("PRESENT_MODE");
		P.timing = CTIL_N(setting)("PRESENT_TIMING") != NULL;
		/* --present-mode fifo|mailbox|immediate: the present mode wanted at the start, as host-win-want's (the
		   description may want another later) */
		if (mode) {
			uint32_t m = !strcmp(mode, "mailbox") ? CTIL_WIN_MAILBOX : !strcmp(mode, "immediate") ? CTIL_WIN_IMMEDIATE
				   : CTIL_WIN_FIFO, k;
			for (k = 0; k < CTIL_WIN_N; k++)
				CTIL_N(win_store32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][k], m);
		}
#if PRESENT_DMABUF
		CTIL_N(win_pump)();
		if (dmabuf_setup_all())
			goto open_fail_1;
#else
		if (make_swapchains() || show_start())
			goto open_fail_1;
#endif
	} else
#endif
	{
		if (make_image(&P.out, width, height, VK_FORMAT_R8G8B8A8_UNORM,
			    VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT))
			goto open_fail_1;
		if (make_buffer((VkDeviceSize)width * height * 4, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &P.read_buf,
			    &P.read_mem, &P.read_ptr))
			goto open_fail_1;
		memset(P.read_ptr, 0, (size_t)width * height * 4);
		P.out.layout = VK_IMAGE_LAYOUT_UNDEFINED;
		P.frame_dump = CTIL_N(setting)("PRESENT_DUMP") != NULL ? 1u : 0u;
	}
	{
		int allow_rec = async_rec_mode_allows(mode, CTIL_N(setting)("ASYNC_REC"));
		(void)async_rec_start_ex(&P.rec_q, vkp_rec_exec, NULL, ASYNC_REC_DEFAULT_CAP, allow_rec);
		CTIL_N(vk_rec_q) = &P.rec_q;
		CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
	}
	{
		int pso_det = async_pso_mode_deterministic(mode, CTIL_N(setting)("ASYNC_PSO"));
		(void)async_pso_start(&P.pso_q, pso_det);
		CTIL_N(vk_pso_q) = &P.pso_q;
	}
	P.open = 1;
	CTIL_N(vk_retire_sampler_fn) = retire_or_destroy_sampler;
	CTIL_N(vk_retire_image_view_fn) = retire_or_destroy_image_view;
	CTIL_N(vk_flush_barriers_fn) = flush_img_barriers;
	{
		const char *wb = CTIL_N(setting)("VK_SYNC_WRITEBACK");
		P.sync_wb = (wb && strcmp(wb, "0") != 0) ? 1u : 0u;
	}
	return 0;
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
open_fail_2:
	if (P.window) {
		uint32_t w;
		for (w = 0; w < CTIL_WIN_N; w++) {
			if (P.inst && P.win[w].surface) {
				vkDestroySurfaceKHR(P.inst, P.win[w].surface, NULL);
				P.win[w].surface = VK_NULL_HANDLE;
			}
			CTIL_N(win_close)(w);
		}
		P.window = 0;
	}
	if (P.inst) {
		vkDestroyInstance(P.inst, NULL);
		P.inst = VK_NULL_HANDLE;
	}
	return -2;
#endif
open_fail_1:
	if (P.dev != VK_NULL_HANDLE) {
		destroy_compute_layout();
		if (P.ssbo_buf) {
			vkDestroyBuffer(P.dev, P.ssbo_buf, NULL);
			P.ssbo_buf = VK_NULL_HANDLE;
		}
		if (P.ssbo_mem) {
			vkFreeMemory(P.dev, P.ssbo_mem, NULL);
			P.ssbo_mem = VK_NULL_HANDLE;
		}
		P.ssbo_size = 0;
		if (P.depth_copy_buf) {
			vkDestroyBuffer(P.dev, P.depth_copy_buf, NULL);
			P.depth_copy_buf = VK_NULL_HANDLE;
		}
		if (P.depth_copy_mem) {
			vkFreeMemory(P.dev, P.depth_copy_mem, NULL);
			P.depth_copy_mem = VK_NULL_HANDLE;
		}
		P.depth_copy_size = 0;
		destroy_image(&P.out);
	{
		uint32_t si;
		for (si = 0; si < FRAMES_IN_FLIGHT; si++)
			destroy_image(&P.srgb_stage[si]);
	}
		gpu_slab_pool_destroy(&P.img_slabs, vk_slab_free_cb, NULL);
	}
#ifdef PRESENT_WINDOW
	if (P.window) {
		uint32_t w;
		for (w = 0; w < CTIL_WIN_N; w++) {
#if !PRESENT_DMABUF
			if (P.inst && P.win[w].surface) {
				vkDestroySurfaceKHR(P.inst, P.win[w].surface, NULL);
				P.win[w].surface = VK_NULL_HANDLE;
			}
#endif
			CTIL_N(win_close)(w);
		}
		P.window = 0;
	}
#endif
	if (P.inst && !P.dev) {
		vkDestroyInstance(P.inst, NULL);
		P.inst = VK_NULL_HANDLE;
	}
	return -1;
}

#ifdef XSPE_GPU_MULTI
static void vkp_slots_close_all(void);
#else
#define vkp_slots_close_all() ((void)0)
#endif

void CTIL_N(host_vkp_close)(void)
{
	uint32_t i;
	if (!P.open)
		return;
	if (P.no_format > 1)
		fprintf(stderr, "present: %u render targets of format 0 asked for in all, none made\n",
			(unsigned)P.no_format);
	CTIL_N(vk_pso_q) = NULL;
	async_pso_stop(&P.pso_q);
	CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
	CTIL_N(vk_rec_q) = NULL;
	async_rec_stop(&P.rec_q);
	for (i = 0; i < FRAMES_IN_FLIGHT; i++) {
		P.slot_submit_seq[i] = 0;
		P.slot_submit_ok[i] = 0;
		P.submitted[i] = 0;
	}
	gpu_slot_ring_init(&P.sr);
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	show_stop();
#endif
	device_wait_idle();
	CTIL_N(vk_retire_sampler_fn) = NULL;
	CTIL_N(vk_retire_image_view_fn) = NULL;
	CTIL_N(vk_flush_barriers_fn) = NULL;
	P.pending_img_barrier_n = 0u;
	P.pending_barrier_cb = VK_NULL_HANDLE;
	P.cond_active = 0u;
	for (i = 0; i < FRAMES_IN_FLIGHT; i++) {
		drain_retire(i);
		free(P.retire[i]);
		P.retire[i] = NULL;
		P.capretire[i] = 0;
	}
	gpu_defer_drain_all(&P.defer_ring, vkp_defer_free_cb, NULL);
	if (CTIL_N(setting)("VKP_TIMELINE_STATS"))
		fprintf(stderr, "vkp: timeline=%d tickets=%llu waits=%llu wait_skips=%llu defer_reclaimed=%llu\n",
			P.has_timeline, (unsigned long long)P.tl.next_ticket, (unsigned long long)P.tl.waits,
			(unsigned long long)P.tl.wait_skips, (unsigned long long)P.defer_ring.reclaimed_total);
	gpu_defer_destroy(&P.defer_ring, vkp_defer_free_cb, NULL);
	pbuf_pool_reset(&P.pbuf_pool, vkp_pbuf_destroy_cb, NULL);
	for (i = 0; i < P.rt_pool_n; i++)
		destroy_image(&P.rt_pool[i]);
	P.rt_pool_n = 0;
	P.rt_pool_bytes = 0;
	for (i = 0; i < P.nimg; i++)
		destroy_image(&P.img[i]);
	destroy_image(&P.out);
	{
		uint32_t si;
		for (si = 0; si < FRAMES_IN_FLIGHT; si++)
			destroy_image(&P.srgb_stage[si]);
	}
	if (P.read_buf) {
		vkDestroyBuffer(P.dev, P.read_buf, NULL);
		vkFreeMemory(P.dev, P.read_mem, NULL);
	}
	for (i = 0; i < P.up_n; i++) {
		vkDestroyBuffer(P.dev, P.up_buf[i], NULL);
		vkFreeMemory(P.dev, P.up_mem[i], NULL);
	}
	P.up_n = 0;
	free(P.tex_cpu_buf);
	P.tex_cpu_buf = NULL;
	P.tex_cpu_cap = 0;
	P.tex_cpu_base = 0;
	P.tex_cpu_len = 0;
#ifdef VK_EXT_external_memory_host
	for (i = 0; i < (uint32_t)(sizeof P.host_bufs / sizeof P.host_bufs[0]); i++) {
		if (P.host_bufs[i].buf)
			vkDestroyBuffer(P.dev, P.host_bufs[i].buf, NULL);
		if (P.host_bufs[i].mem)
			vkFreeMemory(P.dev, P.host_bufs[i].mem, NULL);
		P.host_bufs[i].buf = VK_NULL_HANDLE;
		P.host_bufs[i].mem = VK_NULL_HANDLE;
		P.host_bufs[i].size = 0;
	}
#endif
	vkDestroyBuffer(P.dev, P.wb_buf, NULL);
	vkFreeMemory(P.dev, P.wb_mem, NULL);
	if (P.ssbo_buf) {
		vkDestroyBuffer(P.dev, P.ssbo_buf, NULL);
		P.ssbo_buf = VK_NULL_HANDLE;
	}
	if (P.ssbo_mem) {
		vkFreeMemory(P.dev, P.ssbo_mem, NULL);
		P.ssbo_mem = VK_NULL_HANDLE;
	}
	P.ssbo_size = 0;
	pthread_mutex_lock(&nvdec_lock);
	if (P.nvdec_buf) {
		vkDestroyBuffer(P.dev, P.nvdec_buf, NULL);
		P.nvdec_buf = VK_NULL_HANDLE;
	}
	if (P.nvdec_mem) {
		vkFreeMemory(P.dev, P.nvdec_mem, NULL);
		P.nvdec_mem = VK_NULL_HANDLE;
	}
	memset(P.nvdec_slots, 0, sizeof P.nvdec_slots);
	P.nvdec_next = 0;
	pthread_mutex_unlock(&nvdec_lock);
	if (P.depth_copy_buf) {
		vkDestroyBuffer(P.dev, P.depth_copy_buf, NULL);
		P.depth_copy_buf = VK_NULL_HANDLE;
	}
	if (P.depth_copy_mem) {
		vkFreeMemory(P.dev, P.depth_copy_mem, NULL);
		P.depth_copy_mem = VK_NULL_HANDLE;
	}
	P.depth_copy_size = 0;
	if (P.recs_buf) {
		vkDestroyBuffer(P.dev, P.recs_buf, NULL);
		vkFreeMemory(P.dev, P.recs_mem, NULL);
		P.recs_buf = VK_NULL_HANDLE;
		P.recs_mem = VK_NULL_HANDLE;
		P.recs_ptr = NULL;
	}
	destroy_image(&P.raster);
	for (i = 0; i < P.nraster_pipes; i++)
		vkDestroyPipeline(P.dev, P.raster_pipes[i], NULL);
	destroy_compute_layout();
	if (P.raster_layout) {
		vkDestroyPipelineLayout(P.dev, P.raster_layout, NULL);
		vkDestroyDescriptorPool(P.dev, P.raster_pool, NULL);
		vkDestroyDescriptorSetLayout(P.dev, P.raster_set_layout, NULL);
	}
	vkDestroyPipelineLayout(P.dev, P.layout, NULL);
	for (i = 0; i < PRESENT_SO_BUFS; i++)
		if (P.so_bufs[i].buf) {
			vkDestroyBuffer(P.dev, P.so_bufs[i].buf, NULL);
			vkFreeMemory(P.dev, P.so_bufs[i].mem, NULL);
			P.so_bufs[i].buf = VK_NULL_HANDLE;
			P.so_bufs[i].mem = VK_NULL_HANDLE;
			P.so_bufs[i].sz = 0;
		}
	if (P.so_dummy) {
		vkDestroyBuffer(P.dev, P.so_dummy, NULL);
		vkFreeMemory(P.dev, P.so_dummy_mem, NULL);
		P.so_dummy = VK_NULL_HANDLE;
		P.so_dummy_mem = VK_NULL_HANDLE;
	}
	for (i = 0; i < FRAMES_IN_FLIGHT; i++)
		if (P.so_pool[i]) {
			vkDestroyDescriptorPool(P.dev, P.so_pool[i], NULL);
			P.so_pool[i] = VK_NULL_HANDLE;
		}
	if (P.so_layout) {
		vkDestroyDescriptorSetLayout(P.dev, P.so_layout, NULL);
		P.so_layout = VK_NULL_HANDLE;
	}
	vkDestroyDescriptorPool(P.dev, P.dpool, NULL);
	vkDestroyDescriptorSetLayout(P.dev, P.prog_layout, NULL);
	for (i = 0; i < FRAMES_IN_FLIGHT; i++)
		if (P.frag_sto_pool[i]) {
			vkDestroyDescriptorPool(P.dev, P.frag_sto_pool[i], NULL);
			P.frag_sto_pool[i] = VK_NULL_HANDLE;
		}
	if (P.frag_sto_layout) {
		vkDestroyDescriptorSetLayout(P.dev, P.frag_sto_layout, NULL);
		P.frag_sto_layout = VK_NULL_HANDLE;
	}
	for (i = 0; i < FRAMES_IN_FLIGHT; i++)
		if (P.tex_pool[i])
			vkDestroyDescriptorPool(P.dev, P.tex_pool[i], NULL);
	if (P.tex_layout)
		vkDestroyDescriptorSetLayout(P.dev, P.tex_layout, NULL);
	for (i = 0; i < FRAMES_IN_FLIGHT; i++) {
		if (P.qpool[i])
			vkDestroyQueryPool(P.dev, P.qpool[i], NULL);
		if (P.fence[i])
			vkDestroyFence(P.dev, P.fence[i], NULL);
	}
	if (P.one_shot_fence)
		vkDestroyFence(P.dev, P.one_shot_fence, NULL);
	if (P.timeline_sem) {
		vkDestroySemaphore(P.dev, P.timeline_sem, NULL);
		P.timeline_sem = VK_NULL_HANDLE;
	}
	P.has_timeline = 0;
	vkDestroyCommandPool(P.dev, P.pool, NULL);
#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
	if (P.window) {
		uint32_t w, k;
		if (P.timing && P.t_n)
			fprintf(stderr, "present: %s: %llu frames presented, the frame's end to the present's return %llu us "
				"on average, %llu us at most; %llu skipped (no image free)\n",
				P.direct ? "direct" : "copied", (unsigned long long)P.t_n,
				(unsigned long long)(P.t_sum / P.t_n), (unsigned long long)P.t_max,
				(unsigned long long)P.skipped);
		if (P.show_pool) {
			vkDestroyFence(P.dev, P.show_fence, NULL);
			vkDestroyCommandPool(P.dev, P.show_pool, NULL);
			P.show_pool = VK_NULL_HANDLE;
		}
		for (w = 0; w < CTIL_WIN_N; w++) {
			struct swin *sw = &P.win[w];
			destroy_image(&sw->show);
			if (sw->acquired)
				vkDestroyFence(P.dev, sw->acquired, NULL);
			for (k = 0; k < 8; k++)
				if (sw->rendered[k])
					vkDestroySemaphore(P.dev, sw->rendered[k], NULL);
			for (k = 0; k < FRAMES_IN_FLIGHT; k++)
				if (sw->acquired_sem[k])
					vkDestroySemaphore(P.dev, sw->acquired_sem[k], NULL);
			vkDestroySwapchainKHR(P.dev, sw->swapchain, NULL);
		}
	}
#elif PRESENT_DMABUF
	if (P.window) {
		if (P.dmabuf_shown || P.dmabuf_pic_shown || P.skipped)
			fprintf(stderr, "present: dmabuf (" CTIL_WINDOW_HOST "): %llu frames zero-copy (0 CPU copies, "
				"0 extra GPU copies), %llu frames copied fallback (%llu extra GPU copies, %llu CPU copies), "
				"%llu skipped\n", (unsigned long long)P.dmabuf_shown, (unsigned long long)P.dmabuf_pic_shown,
				(unsigned long long)P.dmabuf_gpu_copies, (unsigned long long)P.dmabuf_cpu_copies,
				(unsigned long long)P.skipped);
		if (P.timing && P.t_n)
			fprintf(stderr, "present: dmabuf timing: %llu frames, %llu us average, %llu us max\n",
				(unsigned long long)P.t_n, (unsigned long long)(P.t_sum / P.t_n),
				(unsigned long long)P.t_max);
		dmabuf_destroy_all();
	}
#endif
	pipe_cache_close();
	gpu_slab_pool_destroy(&P.img_slabs, vk_slab_free_cb, NULL);
	vkDestroyDevice(P.dev, NULL);
	CTIL_N(vk_record_stop)();
	CTIL_N(vk_device) = VK_NULL_HANDLE;
#ifdef PRESENT_WINDOW
	if (P.window) {
		uint32_t w;
		for (w = 0; w < CTIL_WIN_N; w++) {
#if !PRESENT_DMABUF
			vkDestroySurfaceKHR(P.inst, P.win[w].surface, NULL);
#endif
			CTIL_N(win_close)(w);
		}
	}
#endif
	vkp_slots_close_all();
	vkDestroyInstance(P.inst, NULL);
	memset(&P, 0, sizeof P);
	VKP_STATE_SYNC();
}

uint64_t CTIL_N(host_vkp_device)(void)
{
	return (uint64_t)(uintptr_t)P.dev;
}

uint64_t CTIL_N(host_vkp_pipeline_layout)(void)
{
	return (uint64_t)(uintptr_t)P.layout;
}

int32_t CTIL_N(host_vkp_poll)(void)
{
#ifdef PRESENT_WINDOW
	if (P.window) {
		uint32_t w, closed = 0;
		CTIL_N(win_pump)();
		/* any window's close ends the run (docs/window.md, "Several screens") */
		for (w = 0; w < CTIL_WIN_N; w++)
			closed |= CTIL_N(host_win_get)(w, CTIL_WIN_GET_FLAGS) & CTIL_WIN_CLOSE;
		return closed != 0;
	}
#endif
	return 0;
}

/* the window's title, a character a call: 0 ends it and the window takes it at its next pump (the window state's,
 * host_win_title: in place, no copy here); without a window it is dropped */
void CTIL_N(host_vkp_title)(uint32_t c)
{
#ifdef PRESENT_WINDOW
	if (P.window) {
		uint32_t w;
		for (w = 0; w < CTIL_WIN_N; w++)
			CTIL_N(host_win_title)(w, c);
	}
#else
	(void)c;
#endif
}

/* window sizing for the console's output mode lives once above all presenters (src/lib/window.lisp,
 * src/present/winmode.lisp); keep this host hook for reference trace parity */
void CTIL_N(host_vkp_video_mode)(uint32_t width, uint32_t height)
{
	(void)width;
	(void)height;
}

/* the shown image's size now, width + 65536 * height: the window's in pixels, or the offscreen image's */
uint32_t CTIL_N(host_vkp_surface_size)(void)
{
	uint32_t w = P.width, h = P.height;
#ifdef PRESENT_WINDOW
	if (P.window)
		win_pixel_size(0, &w, &h);
#endif
	return (w & 0xFFFF) | (h & 0xFFFF) << 16;
}

/* the frames shown from now on fill X, Y, W x H of the shown image (the rest black); W 0: all of it, as a
 * rectangle that does not fit the image is */
void CTIL_N(host_vkp_show_rect)(uint32_t x, uint32_t y, uint32_t w, uint32_t h)
{
	P.show_x = x;
	P.show_y = y;
	P.show_w = w;
	P.show_h = h;
#ifdef PRESENT_WINDOW
	CTIL_N(win_picture)(x, y, w, h);
#endif
}

void CTIL_N(host_vkp_set_flip_v)(uint32_t flip)
{
	P.flip_v = flip ? 1u : 0u;
}

/* the checkout's commit, from the header cmake/commit.cmake makes at each build of the binary; a binary built
 * without it (a test's) has none to say */
#ifdef XSPE_HAVE_COMMIT_C
#include "xspe_commit.h"
#endif

/* a fact to the title being written: WHICH 1 the Vulkan device's name (before a device: "no device"), 2 the
 * checkout's commit; another is a "?" */
void CTIL_N(host_vkp_title_fact)(uint32_t which)
{
	VkPhysicalDeviceProperties pp;
	const char *s = "?";

	if (which == 1) {
		s = "no device";
		if (P.pd) {
			vkGetPhysicalDeviceProperties(P.pd, &pp);
			s = pp.deviceName;
		}
	} else if (which == 2) {
#ifdef XSPE_HAVE_COMMIT_C
		s = xspe_commit_string();
#else
		s = "no commit";
#endif
	}
	for (; *s; ++s)
		CTIL_N(host_vkp_title)((uint32_t)(unsigned char)*s);
}

/* ---- render targets ---------------------------------------------------------------------- */

/* the lowest free image number (a freed image's, or the next new one), of a new generation: every image gets its
   number here, so a cache that keeps something of an image by its number tells it from the next one with
   host_vkp_image_gen */
static uint32_t free_slot(void)
{
	uint32_t i;
	for (i = 0; i < P.nimg; i++)
		if (!P.img[i].image)
			break;
	if (i < MAX_IMAGES)
		P.img_gen[i]++;
	return i;
}

uint32_t CTIL_N(host_vkp_image_layers)(uint32_t width, uint32_t height, uint32_t format, uint32_t layers)
{
	struct target *t;
	VkCommandBuffer cb;
	VkImageUsageFlags usage = VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT;
	uint32_t slot = free_slot();
	if (!P.open || slot >= MAX_IMAGES || width == 0 || height == 0)
		return 0;
	if (layers == 0)
		layers = 1;
	if (format == VK_FORMAT_UNDEFINED) {
		/* a surface format with no Vulkan format under the build's limits */
		if (P.no_format++ == 0)
			fprintf(stderr, "present: render target %ux%u of format 0 (VK_FORMAT_UNDEFINED): its surface "
				"format has no Vulkan format under this build's limits; not made\n",
				(unsigned)width, (unsigned)height);
		return 0;
	}
	usage |= VK_IMAGE_USAGE_SAMPLED_BIT;
	usage |= is_depth(format) ? VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT : VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;
	if (P.local_read && !is_depth(format))
		usage |= VK_IMAGE_USAGE_INPUT_ATTACHMENT_BIT;   /* read in place (set 0 binding 20) */
	if (storage_ok(storage_linear_format(format)))
		usage |= VK_IMAGE_USAGE_STORAGE_BIT;     /* a compute program may store to it */
	t = &P.img[slot];
	cb = (VkCommandBuffer)(uintptr_t)CTIL_N(host_vkp_frame_begin)();
	if (!cb)
		return 0;
	{
		uint32_t pi;
		int pooled = 0;
		for (pi = P.rt_pool_n; pi > 0; pi--) {
			struct target *pt = &P.rt_pool[pi - 1u];
			if (pt->image && (pt->flags & 8u) == 0u && pt->width == width && pt->height == height &&
			    pt->format == format && pt->layers == layers && pt->extent == 1u && pt->levels == 1u) {
				uint32_t idx = pi - 1u;
				*t = *pt;
				P.rt_pool_bytes -= pt->mem_bytes;
				if (idx + 1u < P.rt_pool_n)
					memmove(&P.rt_pool[idx], &P.rt_pool[idx + 1u],
						(P.rt_pool_n - idx - 1u) * sizeof P.rt_pool[0]);
				P.rt_pool_n--;
				memset(&P.rt_pool[P.rt_pool_n], 0, sizeof P.rt_pool[0]);
				pooled = 1;
				break;
			}
		}
		if (!pooled && make_layered_image(t, width, height, format, layers, usage)) {
			destroy_image(t);
			return 0;
		}
		{
			VkImageSubresourceRange range;
			memset(&range, 0, sizeof range);
			range.aspectMask = aspects(format);
			range.levelCount = 1;
			range.layerCount = layers;
			barrier(cb, t->image, format, VK_IMAGE_LAYOUT_UNDEFINED,
				VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			flush_img_barriers(cb);
			if (is_depth(format)) {
				VkClearDepthStencilValue dz;
				dz.depth = 1.0f;
				dz.stencil = 0;
				vkr_cmd_clear_depth_stencil_image(cb, t->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &dz, 1, &range);
			} else {
				VkClearColorValue zero;
				memset(&zero, 0, sizeof zero);
				vkr_cmd_clear_color_image(cb, t->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &zero, 1, &range);
			}
			barrier(cb, t->image, format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, attachment_layout(format));
		}
	}
	t->layout = attachment_layout(format);
	t->levels = t->extent = 1;
	t->poolable = 1;
	if (slot == P.nimg)
		P.nimg++;
	return slot + 1;
}

uint32_t CTIL_N(host_vkp_image)(uint32_t width, uint32_t height, uint32_t format)
{
	return CTIL_N(host_vkp_image_layers)(width, height, format, 1);
}

uint64_t CTIL_N(host_vkp_image_view)(uint32_t image)
{
	if (!P.open || image == 0 || image > P.nimg)
		return 0;
	return (uint64_t)(uintptr_t)P.img[image - 1].view;
}

uint64_t CTIL_N(host_vkp_image_layer_view)(uint32_t image, uint32_t layer)
{
	struct target *t;
	VkImageViewCreateInfo vi;
	VkResult r;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image)
		return 0;
	t = &P.img[image - 1];
	if (layer >= t->layers)
		return 0;
	if (layer == 0 && t->layers <= 1)
		return (uint64_t)(uintptr_t)t->view;
	if (!t->layer_views) {
		t->layer_views = (VkImageView *)calloc(t->layers, sizeof(VkImageView));
		if (!t->layer_views)
			return 0;
	}
	if (t->layer_views[layer])
		return (uint64_t)(uintptr_t)t->layer_views[layer];
	memset(&vi, 0, sizeof vi);
	vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	{
		VkImageViewUsageCreateInfo vu;
		if (t->format == VK_FORMAT_R8G8B8A8_SRGB || t->format == VK_FORMAT_B8G8R8A8_SRGB) {
			memset(&vu, 0, sizeof vu);
			vu.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_USAGE_CREATE_INFO;
			vu.usage = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT |
				   VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT |
				   (P.local_read ? VK_IMAGE_USAGE_INPUT_ATTACHMENT_BIT : 0u);
			vi.pNext = &vu;
		}
		vi.image = t->image;
		vi.viewType = VK_IMAGE_VIEW_TYPE_2D;
		vi.format = (VkFormat)t->format;
		vi.subresourceRange.aspectMask = aspects(t->format);
		vi.subresourceRange.levelCount = 1;
		vi.subresourceRange.baseArrayLayer = layer;
		vi.subresourceRange.layerCount = 1;
		r = vkCreateImageView(P.dev, &vi, NULL, &t->layer_views[layer]);
	}
	if (r != VK_SUCCESS) {
		fail("vkCreateImageView(layer)", r);
		return 0;
	}
	return (uint64_t)(uintptr_t)t->layer_views[layer];
}

/* ---- the upload buffer -------------------------------------------------------------------- */

/* the buffer of the upload space's chunk K (its offsets K x chunk ... (K + 1) x chunk - 1) */
uint64_t CTIL_N(host_vkp_upload_buffer)(uint32_t k)
{
	return k < P.up_n ? (uint64_t)(uintptr_t)P.up_buf[k] : 0;
}

#ifndef CTIL_HOST_BODY_HOST_VKP_UPLOAD_SIZE
uint32_t CTIL_N(host_vkp_upload_size)(void)
{
	return UPLOAD_SIZE;
}
#endif

uint32_t CTIL_N(host_vkp_writeback_align)(void)
{
	return P.cap.alignment;
}

uint32_t CTIL_N(host_vkp_texture_bindings)(void)
{
	return P.cap.textures;
}

uint32_t CTIL_N(host_vkp_writeback_size)(void)
{
	return WRITEBACK_SIZE;
}

uint32_t CTIL_N(host_vkp_in_flight)(void)
{
	return P.open ? P.in_flight : 1u;
}

/* the bytes of a chunk of the upload space (UPLOAD_SIZE when it is one allocation) */
#ifndef CTIL_HOST_BODY_HOST_VKP_UPLOAD_CHUNK
uint32_t CTIL_N(host_vkp_upload_chunk)(void)
{
	return P.up_chunk;
}
#endif

/* 1 when the upload buffer's memory type has VK_MEMORY_PROPERTY_HOST_CACHED_BIT, else 0 */
#ifndef CTIL_HOST_BODY_HOST_VKP_UPLOAD_CACHED
uint32_t CTIL_N(host_vkp_upload_cached)(void)
{
	return P.up_cached;
}
#endif

/* 1 when a DEVICE_LOCAL | HOST_VISIBLE | HOST_COHERENT heap >= 16 x UPLOAD_SIZE is available (ReBAR/UMA) */
uint32_t CTIL_N(host_vkp_vram_visible)(void)
{
	return P.open ? P.vram_visible : 0u;
}

/* 1 when VK_EXT_host_image_copy is enabled on the active device */
uint32_t CTIL_N(host_vkp_host_image_copy)(void)
{
	return P.open ? P.host_image_copy : 0u;
}

/* 1 when VkPhysicalDeviceFeatures.textureCompressionASTC_LDR is enabled on the active device */
uint32_t CTIL_N(host_vkp_astc_ldr)(void)
{
	return P.open ? (uint32_t)P.tex_astc_ldr : 0u;
}

uint32_t CTIL_N(host_vkp_uma_capacity)(void)
{
#ifdef VK_EXT_external_memory_host
	VkPhysicalDeviceProperties props;
	if (P.open && P.ext_mem_host) {
		vkGetPhysicalDeviceProperties(P.pd, &props);
		if (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_CPU ||
		    props.deviceType == VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU)
			return (uint32_t)(sizeof P.host_bufs / sizeof P.host_bufs[0]);
	}
#endif
	return 0;
}

/* minImportedHostPointerAlignment in bytes when VK_EXT_external_memory_host is active, else 0 */
uint32_t CTIL_N(host_vkp_host_mem_import_align)(void)
{
	return (P.open && P.ext_mem_host) ? (uint32_t)P.ext_mem_host_align : 0u;
}

/* Import aligned host pointer range [ptr, ptr+size) as a VkBuffer via VK_EXT_external_memory_host.
   Returns buffer handle (non-zero) on success, or 0 cleanly when unsupported or unaligned. */
uint64_t CTIL_N(host_vkp_import_host_buffer)(uint64_t ptr, uint64_t size)
{
#ifdef VK_EXT_external_memory_host
	uint32_t slot, nslots = (uint32_t)(sizeof P.host_bufs / sizeof P.host_bufs[0]);
	uint32_t mask, best = UINT32_MAX, i;
	VkMemoryHostPointerPropertiesEXT hp;
	VkExternalMemoryBufferCreateInfo eb;
	VkBufferCreateInfo bi;
	VkMemoryRequirements mr;
	VkPhysicalDeviceMemoryProperties mp;
	VkImportMemoryHostPointerInfoEXT ip;
	VkMemoryAllocateInfo ai;
	VkBuffer buf = VK_NULL_HANDLE;
	VkDeviceMemory mem = VK_NULL_HANDLE;
	VkMemoryPropertyFlags want = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;

	if (!P.open || !P.ext_mem_host || !P.ext_mem_host_align || !P.get_mem_host_props || !ptr || !size)
		return 0;
	if ((ptr & (P.ext_mem_host_align - 1u)) != 0 || (size & (P.ext_mem_host_align - 1u)) != 0)
		return 0;

	for (slot = 0; slot < nslots; slot++)
		if (!P.host_bufs[slot].buf)
			break;
	if (slot >= nslots)
		return 0;

	memset(&hp, 0, sizeof hp);
	hp.sType = VK_STRUCTURE_TYPE_MEMORY_HOST_POINTER_PROPERTIES_EXT;
	if (P.get_mem_host_props(P.dev, VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT,
	                         (const void *)(uintptr_t)ptr, &hp) != VK_SUCCESS || !hp.memoryTypeBits)
		return 0;

	memset(&eb, 0, sizeof eb);
	eb.sType = VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_BUFFER_CREATE_INFO;
	eb.handleTypes = VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT;

	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.pNext = &eb;
	bi.size = size;
	bi.usage = host_import_usage;
	bi.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	if (vkCreateBuffer(P.dev, &bi, NULL, &buf) != VK_SUCCESS)
		return 0;

	VkBufferMemoryRequirementsInfo2 info = {0};
	VkMemoryDedicatedRequirements dedicated = {0};
	VkMemoryRequirements2 req = {0};
	info.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_REQUIREMENTS_INFO_2;
	info.buffer = buf;
	dedicated.sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_REQUIREMENTS;
	req.sType = VK_STRUCTURE_TYPE_MEMORY_REQUIREMENTS_2;
	req.pNext = &dedicated;
	vkGetBufferMemoryRequirements2(P.dev, &info, &req);
	mr = req.memoryRequirements;
	mask = mr.memoryTypeBits & hp.memoryTypeBits;
	if (dedicated.requiresDedicatedAllocation || !mask || mr.size > size) {
		vkDestroyBuffer(P.dev, buf, NULL);
		return 0;
	}

	vkGetPhysicalDeviceMemoryProperties(P.pd, &mp);
	for (i = 0; i < mp.memoryTypeCount; i++) {
		if ((mask & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want) {
			best = i;
			break;
		}
	}
	if (best == UINT32_MAX) {
		vkDestroyBuffer(P.dev, buf, NULL);
		return 0;
	}

	memset(&ip, 0, sizeof ip);
	ip.sType = VK_STRUCTURE_TYPE_IMPORT_MEMORY_HOST_POINTER_INFO_EXT;
	ip.handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT;
	ip.pHostPointer = (void *)(uintptr_t)ptr;

	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	ai.pNext = &ip;
	ai.allocationSize = size;
	ai.memoryTypeIndex = best;
	if (vkAllocateMemory(P.dev, &ai, NULL, &mem) != VK_SUCCESS) {
		vkDestroyBuffer(P.dev, buf, NULL);
		return 0;
	}
	if (vkBindBufferMemory(P.dev, buf, mem, 0) != VK_SUCCESS) {
		vkFreeMemory(P.dev, mem, NULL);
		vkDestroyBuffer(P.dev, buf, NULL);
		return 0;
	}

	P.host_bufs[slot].buf = buf;
	P.host_bufs[slot].mem = mem;
	P.host_bufs[slot].size = size;
	return (uint64_t)(uintptr_t)buf;
#else
	(void)ptr;
	(void)size;
	return 0;
#endif
}

/* Free a VkBuffer + VkDeviceMemory previously returned by host_vkp_import_host_buffer. */
void CTIL_N(host_vkp_free_imported_buffer)(uint64_t handle)
{
#ifdef VK_EXT_external_memory_host
	uint32_t i, nslots = (uint32_t)(sizeof P.host_bufs / sizeof P.host_bufs[0]);
	VkBuffer target = (VkBuffer)(uintptr_t)handle;
	if (!P.open || !handle)
		return;
	for (i = 0; i < nslots; i++) {
		if (P.host_bufs[i].buf == target) {
			vkr_drain_before_destroy();
			vkDestroyBuffer(P.dev, P.host_bufs[i].buf, NULL);
			if (P.host_bufs[i].mem)
				vkFreeMemory(P.dev, P.host_bufs[i].mem, NULL);
			P.host_bufs[i].buf = VK_NULL_HANDLE;
			P.host_bufs[i].mem = VK_NULL_HANDLE;
			P.host_bufs[i].size = 0;
			return;
		}
	}
#else
	(void)handle;
#endif
}

uint32_t CTIL_N(host_vkp_present_direct)(void)
{
	return (P.open && P.window && P.direct) ? 1u : 0u;
}

void CTIL_N(host_vkp_set_present_direct)(uint32_t on)
{
	P.use_direct = on ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_frame_dump)(void)
{
	return P.open ? P.frame_dump : 0u;
}

uint32_t CTIL_N(host_vkp_sync_writeback)(void)
{
	return P.open ? P.sync_wb : 0u;
}

void CTIL_N(host_vkp_set_frame_dump)(uint32_t on)
{
	P.frame_dump = on ? 1u : 0u;
}

uint64_t CTIL_N(host_vkp_now_ns)(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

/* what the device can do with FORMAT (a VkFormat) in optimal tiling: bit 0
   depth/stencil attachment, 1 colour attachment, 2 sampled, 3 transfer
   source, 4 transfer destination, 5 storage image; 0 when no device is open */
uint32_t CTIL_N(host_vkp_format_features)(uint32_t format)
{
	VkFormatProperties fp;
	VkFormatFeatureFlags f;
	if (!P.open)
		return 0;
	if ((format >= VK_FORMAT_BC1_RGB_UNORM_BLOCK && format <= VK_FORMAT_BC7_SRGB_BLOCK && !P.tex_bc) ||
	    (format >= VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK && format <= VK_FORMAT_EAC_R11G11_SNORM_BLOCK && !P.tex_etc2) ||
	    (format >= VK_FORMAT_ASTC_4x4_UNORM_BLOCK && format <= VK_FORMAT_ASTC_12x12_SRGB_BLOCK && !P.tex_astc_ldr))
		return 0;
	vkGetPhysicalDeviceFormatProperties(P.pd, (VkFormat)format, &fp);
	f = fp.optimalTilingFeatures;
	return ((f & VK_FORMAT_FEATURE_DEPTH_STENCIL_ATTACHMENT_BIT) ? 1u : 0u)
		| ((f & VK_FORMAT_FEATURE_COLOR_ATTACHMENT_BIT) ? 2u : 0u)
		| ((f & VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT) ? 4u : 0u)
		| ((f & VK_FORMAT_FEATURE_TRANSFER_SRC_BIT) ? 8u : 0u)
		| ((f & VK_FORMAT_FEATURE_TRANSFER_DST_BIT) ? 16u : 0u)
		| ((f & VK_FORMAT_FEATURE_STORAGE_IMAGE_BIT) ? 32u : 0u)
		| ((f & VK_FORMAT_FEATURE_BLIT_SRC_BIT) ? 64u : 0u)
		| ((f & VK_FORMAT_FEATURE_BLIT_DST_BIT) ? 128u : 0u);
}

/* 1 when KEY is off on this device (a driver table line, --vk-off), else 0 */
uint32_t CTIL_N(host_vkp_key_off)(const char *key)
{
	char kbuf[256];
	return key_off(ctil_kit_name(key, kbuf, sizeof kbuf)) ? 1u : 0u;
}

/* 1 when KEY is preferred on this device (a driver table "prefer" line), else 0 */
uint32_t CTIL_N(host_vkp_key_preferred)(const char *key)
{
	char kbuf[256];
	return key_preferred(ctil_kit_name(key, kbuf, sizeof kbuf)) ? 1u : 0u;
}

/* a line on stderr: what depends on the device (the GPU tests compare stdout) */
void CTIL_N(host_vkp_say)(const char *s)
{
	char sbuf[1024];
	fprintf(stderr, "%s\n", ctil_kit_str(s, sbuf, sizeof sbuf));
}

/* which depth/stencil formats the device can attach, one line on stderr */
void CTIL_N(host_vkp_say_depth_formats)(void)
{
	static const struct { VkFormat f; const char *name; } d[] = {
		{ VK_FORMAT_D24_UNORM_S8_UINT, "D24_UNORM_S8_UINT" }, { VK_FORMAT_D32_SFLOAT_S8_UINT, "D32_SFLOAT_S8_UINT" },
		{ VK_FORMAT_X8_D24_UNORM_PACK32, "X8_D24_UNORM_PACK32" }, { VK_FORMAT_D32_SFLOAT, "D32_SFLOAT" },
		{ VK_FORMAT_D16_UNORM, "D16_UNORM" },
	};
	size_t i;
	fprintf(stderr, "present: depth/stencil formats the device has:");
	for (i = 0; i < sizeof d / sizeof d[0]; i++)
		fprintf(stderr, " %s %s", d[i].name, (CTIL_N(host_vkp_format_features)(d[i].f) & 1) ? "yes" : "no");
	fprintf(stderr, "\n");
}

void CTIL_N(host_vkp_put8)(uint32_t offset, uint32_t value)
{
	uint8_t *q = up_at(offset, 1);
	if (q)
		*q = (uint8_t)value;
}

void CTIL_N(host_vkp_put16)(uint32_t offset, uint32_t value)
{
	uint16_t v = (uint16_t)value;
	uint8_t *q = up_at(offset, 2);
	if (q)
		memcpy(q, &v, 2);
}

void CTIL_N(host_vkp_put32)(uint32_t offset, uint32_t value)
{
	uint8_t *q = up_at(offset, 4);
	if (q)
		memcpy(q, &value, 4);
}

/* W0 at OFFSET and W1 behind it, each in the host's byte order as put32 writes it: no shift joins them */
void CTIL_N(host_vkp_put32x2)(uint32_t offset, uint32_t w0, uint32_t w1)
{
	uint32_t pair[2] = { w0, w1 };
	uint8_t *q = up_at(offset, 8);
	if (q) {
		memcpy(q, pair, 8);
	} else { /* not in one chunk: each word where it lies, if it lies in one; none past the space's end (no memory: ~0) */
		CTIL_N(host_vkp_put32)(offset, w0);
		if (offset <= UINT32_MAX - 4)
			CTIL_N(host_vkp_put32)(offset + 4, w1);
	}
}

void CTIL_N(host_vkp_put64)(uint32_t offset, uint64_t value)
{
	uint8_t *q = up_at(offset, 8);
	if (q)
		memcpy(q, &value, 8);
}

uint64_t CTIL_N(host_vkp_up_get64)(uint32_t offset)
{
	uint64_t v = 0;
	uint8_t *q = up_at(offset, 8);
	if (q)
		memcpy(&v, q, 8);
	return v;
}

void CTIL_N(host_vkp_put_bytes)(uint32_t offset, const uint8_t *src, uint32_t bytes)
{
	uint8_t *q;
	if (!src || bytes == 0)
		return;
	q = up_at(offset, bytes);
	if (q)
		memcpy(q, src, bytes);
}

/* COUNT of the 256 WORDS from word FROM at OFFSET: a parameter block or its bulk data in one copy */
void CTIL_N(host_vkp_put_words)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	uint8_t *q;
	if (from > 256 || count > 256 - from)
		return;
	q = up_at(offset, count * 4);
	if (q)
		memcpy(q, words + from, (size_t)count * 4);
}

/* COUNT 32-bit words of WORDS (up to PUT_SPAN_MAX, e.g. gsm-mem's 1048576 words or +PUT-SPAN-WORDS+)
   from word FROM into the upload buffer at OFFSET: bulk data or GS pages in one copy */
#define PUT_SPAN_MAX 1048576u
void CTIL_N(host_vkp_put_span)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	uint8_t *q;
	if (count == 0 || from > PUT_SPAN_MAX || count > PUT_SPAN_MAX - from)
		return;
	q = up_at(offset, count * 4);
	if (q)
		memcpy(q, words + from, (size_t)count * 4);
}

void CTIL_N(host_vkp_put_pages)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	CTIL_N(host_vkp_put_span)(offset, words, from, count);
}

/* COUNT 64-bit words of WORDS, a span of PUT_SPAN64_WORDS (hosts.lisp's +PUT-SPAN64-WORDS+), from word FROM
   into the upload buffer at OFFSET, each its low 32 bits first (the host is little-endian, as the device's
   words are): a GS transfer's words in one copy */
#define PUT_SPAN64_WORDS 524288u
void CTIL_N(host_vkp_put_span64)(uint32_t offset, const uint64_t *words, uint32_t from, uint32_t count)
{
	uint8_t *q;
	if (from > PUT_SPAN64_WORDS || count > PUT_SPAN64_WORDS - from)
		return;
	q = up_at(offset, count * 8);
	if (q)
		memcpy(q, words + from, (size_t)count * 8);
}

/* ---- frames --------------------------------------------------------------------------------- */

uint64_t CTIL_N(host_vkp_frame_begin)(void)
{
	VkCommandBufferBeginInfo bi;
	VkMemoryBarrier mb;
	uint32_t s = P.slot;
	if (!P.open)
		return 0;
	if (P.recording)
		return (uint64_t)(uintptr_t)P.cb[s];
	if (P.sr.up_switched) {
		uint32_t u;
		while ((u = gpu_slot_oldest_up(&P.sr, P.submitted, FRAMES_IN_FLIGHT, P.sr.cur_up)) < FRAMES_IN_FLIGHT)
			vkp_retire_submitted_slot(u);
		P.sr.up_switched = 0;
	}
	if (P.submitted[s])
		vkp_retire_submitted_slot(s);
	else if (P.slot_submit_seq[s] > 0)
		vkp_wait_slot_submit(s);
	P.sr.up_slot[s] = (uint8_t)P.sr.cur_up;
	/* Only slot_done may retire query ranges. Never reset a pool still referenced by a mark. */
	if (P.q_used[s] != 0)
		return 0;
	/* a picture copied in a frame whose submission failed: its hash 0, so the others keep their places */
	if (P.hash_px[s]) {
		hash_push(0);
		P.hash_px[s] = 0;
	}
	/* this slot's previous frame's descriptor sets are free again */
	if (P.tex_pool[s])
		vkResetDescriptorPool(P.dev, P.tex_pool[s], 0);
	if (P.frag_sto_pool[s])
		vkResetDescriptorPool(P.dev, P.frag_sto_pool[s], 0);
	{
		uint32_t k;
		for (k = 0; k < P.comp_pool_n[s]; k++)
			if (P.comp_pools[s][k])
				vkResetDescriptorPool(P.dev, P.comp_pools[s][k], 0);
		P.comp_pool_cur[s] = 0;
		P.comp_pool_used[s] = 0;
		P.comp_sets[s] = 0;
	}
	if (P.so_pool[s])
		vkResetDescriptorPool(P.dev, P.so_pool[s], 0);
	P.so_last_valid = 0;
	CTIL_N(vk_rec_cb) = P.cb[s];
	if (vkr_active_for(P.cb[s])) {
		struct vkr_begin_cb *p = (struct vkr_begin_cb *)async_rec_reserve(
			&P.rec_q, VKR_OP_BEGIN_CB, (uint32_t)sizeof *p);
		if (p) {
			p->cb = (uint64_t)(uintptr_t)P.cb[s];
			p->reset_flags = 0u;
			p->begin_flags = (uint32_t)VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
			async_rec_commit(&P.rec_q);
		} else {
			(void)async_rec_drain(&P.rec_q);
			vkResetCommandBuffer(P.cb[s], 0);
			memset(&bi, 0, sizeof bi);
			bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
			bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
			vkBeginCommandBuffer(P.cb[s], &bi);
		}
	} else {
		vkResetCommandBuffer(P.cb[s], 0);
		memset(&bi, 0, sizeof bi);
		bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
		vkBeginCommandBuffer(P.cb[s], &bi);
	}
	CTIL_N(vk_cmd_state_reset)((uint64_t)(uintptr_t)P.cb[s]);
	P.up_gpu_end = 0u;
	P.pending_img_barrier_n = 0u;
	P.pending_barrier_cb = VK_NULL_HANDLE;
	P.pending_barrier_src_stage = 0;
	P.pending_barrier_dst_stage = 0;
	P.cond_active = 0u;
	prog_bound_valid = 0;
	if (P.qpool[s]) {
		if (P.q_dirty[s]) {
			vkr_cmd_query_op(P.cb[s], P.qpool[s], VKR_QUERY_RESET, 0, QUERY_POOL_CAP, 0);
			P.q_dirty[s] = 0;
		}
	}
	{
		VkPipelineStageFlags src_stage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
			| VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT
			| VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT;
		VkPipelineStageFlags dst_stage = src_stage | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT;
		memset(&mb, 0, sizeof mb);
		mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		mb.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		mb.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_INPUT_ATTACHMENT_READ_BIT | VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
			| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT
			| VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_UNIFORM_READ_BIT
			| VK_ACCESS_INDIRECT_COMMAND_READ_BIT;
		vkr_cmd_pipeline_barrier(P.cb[s], src_stage, dst_stage, 0, 1, &mb, 0, NULL, 0, NULL);
	}
	P.recording = 1;
	return (uint64_t)(uintptr_t)P.cb[s];
}

void CTIL_N(host_vkp_pass_barrier)(void)
{
	VkMemoryBarrier mb;
	VkPipelineStageFlags src_stage, dst_stage;
	if (!P.recording)
		return;
	flush_img_barriers(P.cb[P.slot]);
	src_stage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
		| VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT
		| VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT
		| VK_PIPELINE_STAGE_TRANSFER_BIT;
	dst_stage = src_stage | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT | VK_PIPELINE_STAGE_VERTEX_SHADER_BIT
		| VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_INPUT_ATTACHMENT_READ_BIT | VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
		| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT
		| VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_UNIFORM_READ_BIT
		| VK_ACCESS_INDIRECT_COMMAND_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], src_stage, dst_stage, 0, 1, &mb, 0, NULL, 0, NULL);
}

void CTIL_N(host_vkp_pass_barrier_domains)(uint32_t domains)
{
	VkMemoryBarrier mb;
	VkPipelineStageFlags src_stage = 0, dst_stage = 0;
	if (!P.recording || domains == 0)
		return;
	flush_img_barriers(P.cb[P.slot]);
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	if (domains & 1u) { /* :color */
		src_stage |= VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
		mb.srcAccessMask |= VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
		dst_stage |= VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT;
		mb.dstAccessMask |= VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
			| VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	}
	if (domains & 2u) { /* :depth */
		src_stage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
		mb.srcAccessMask |= VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
		dst_stage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT
			| VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT;
		mb.dstAccessMask |= VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT
			| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT | VK_ACCESS_SHADER_READ_BIT
			| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	}
	if (domains & 4u) { /* :shader / :texture */
		src_stage |= VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		mb.srcAccessMask |= VK_ACCESS_SHADER_WRITE_BIT;
		dst_stage |= VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
		mb.dstAccessMask |= VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
			| VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT
			| VK_ACCESS_INDIRECT_COMMAND_READ_BIT;
	}
	if (src_stage == 0) {
		CTIL_N(host_vkp_pass_barrier)();
		return;
	}
	vkr_cmd_pipeline_barrier(P.cb[P.slot], src_stage, dst_stage, 0, 1, &mb, 0, NULL, 0, NULL);
}

static void clear_black(VkCommandBuffer cb, VkImage dst);

/* the clear's writes before the blits', into the same image */
static void transfer_barrier(VkCommandBuffer cb)
{
	VkMemoryBarrier mb;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	flush_img_barriers(cb);
	vkr_cmd_pipeline_barrier(cb, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &mb, 0, NULL, 0,
			     NULL);
}

static int is_srgb_color_format(uint32_t format)
{
	return format == (uint32_t)VK_FORMAT_R8G8B8A8_SRGB || format == (uint32_t)VK_FORMAT_B8G8R8A8_SRGB;
}

static VkFormat srgb_sibling_format(VkFormat format)
{
	if (format == VK_FORMAT_R8G8B8A8_UNORM)
		return VK_FORMAT_R8G8B8A8_SRGB;
	if (format == VK_FORMAT_B8G8R8A8_UNORM)
		return VK_FORMAT_B8G8R8A8_SRGB;
	return VK_FORMAT_UNDEFINED;
}

static void retire_or_destroy_target(struct target *t)
{
	uint32_t s = P.slot;
	if (!t->image)
		return;
	if (P.recording || gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT)) {
		if (P.nretire[s] >= P.capretire[s]) {
			uint32_t ncap = P.capretire[s] ? P.capretire[s] * 2u : 256u;
			struct target *nr = (struct target *)realloc(P.retire[s], (size_t)ncap * sizeof *nr);
			if (nr) {
				P.retire[s] = nr;
				P.capretire[s] = ncap;
			}
		}
		if (P.nretire[s] < P.capretire[s]) {
			P.retire[s][P.nretire[s]++] = *t;
			memset(t, 0, sizeof *t);
			return;
		}
	}
	destroy_image(t);
}

/* SRC's rectangle (SX, SY) SW x SH into DST's (DX, DY) DW x DH; SRC in TRANSFER_SRC_OPTIMAL, DST in
   TRANSFER_DST_OPTIMAL. When SRC is _SRGB and DST is _UNORM, avoid vkCmdBlitImage's implicit
   sRGB->linear decode (which darkens and oversaturates sRGB swapchain targets) by copying raw bytes
   when 1:1 unflipped same-channel-order, or blitting into a matching _SRGB stage image and raw-copying
   into DST. */
static void blit_rect(VkCommandBuffer cb, struct target *src, VkImage dst, VkFormat dst_fmt, int32_t sx, int32_t sy,
		      int32_t sw, int32_t sh, int32_t dx, int32_t dy, int32_t dw, int32_t dh, VkFilter filter)
{
	VkImageBlit b;
	if (dw <= 0 || dh <= 0)
		return;
	if (is_srgb_color_format(src->format)) {
		VkFormat stage_fmt = srgb_sibling_format(dst_fmt);
		if (stage_fmt != VK_FORMAT_UNDEFINED) {
			if (src->format == (uint32_t)stage_fmt && sw == dw && sh == dh && sw > 0 && sh > 0) {
				VkImageCopy cp;
				memset(&cp, 0, sizeof cp);
				cp.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				cp.srcSubresource.layerCount = 1;
				cp.srcOffset.x = sx;
				cp.srcOffset.y = sy;
				cp.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				cp.dstSubresource.layerCount = 1;
				cp.dstOffset.x = dx;
				cp.dstOffset.y = dy;
				cp.extent.width = (uint32_t)dw;
				cp.extent.height = (uint32_t)dh;
				cp.extent.depth = 1;
				flush_img_barriers(cb);
				vkr_cmd_copy_image(cb, src->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, dst,
					       VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &cp);
				return;
			}
			{
				struct target *st = &P.srgb_stage[P.slot];
				if (!st->image || st->width < (uint32_t)dw || st->height < (uint32_t)dh ||
				    st->format != (uint32_t)stage_fmt) {
					retire_or_destroy_target(st);
					if (make_image(st, (uint32_t)dw, (uint32_t)dh, (uint32_t)stage_fmt,
						       VK_IMAGE_USAGE_TRANSFER_DST_BIT |
							       VK_IMAGE_USAGE_TRANSFER_SRC_BIT) != 0)
						goto direct_blit;
				}
				barrier(cb, st->image, st->format, st->layout, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
				memset(&b, 0, sizeof b);
				b.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				b.srcSubresource.layerCount = 1;
				b.srcOffsets[0].x = sx;
				b.srcOffsets[0].y = sy;
				b.srcOffsets[1].x = sx + sw;
				b.srcOffsets[1].y = sy + sh;
				b.srcOffsets[1].z = 1;
				b.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				b.dstSubresource.layerCount = 1;
				b.dstOffsets[1].x = dw;
				b.dstOffsets[1].y = dh;
				b.dstOffsets[1].z = 1;
				flush_img_barriers(cb);
				vkr_cmd_blit_image(cb, src->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, st->image,
					       VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &b, filter);
				barrier(cb, st->image, st->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
					VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
				st->layout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
				{
					VkImageCopy cp;
					memset(&cp, 0, sizeof cp);
					cp.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
					cp.srcSubresource.layerCount = 1;
					cp.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
					cp.dstSubresource.layerCount = 1;
					cp.dstOffset.x = dx;
					cp.dstOffset.y = dy;
					cp.extent.width = (uint32_t)dw;
					cp.extent.height = (uint32_t)dh;
					cp.extent.depth = 1;
					flush_img_barriers(cb);
					vkr_cmd_copy_image(cb, st->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, dst,
						       VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &cp);
				}
				return;
			}
		}
	}
direct_blit:
	memset(&b, 0, sizeof b);
	b.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	b.srcSubresource.layerCount = 1;
	b.srcOffsets[0].x = sx;
	b.srcOffsets[0].y = sy;
	b.srcOffsets[1].x = sx + sw;
	b.srcOffsets[1].y = sy + sh;
	b.srcOffsets[1].z = 1;
	b.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	b.dstSubresource.layerCount = 1;
	b.dstOffsets[0].x = dx;
	b.dstOffsets[0].y = dy;
	b.dstOffsets[1].x = dx + dw;
	b.dstOffsets[1].y = dy + dh;
	b.dstOffsets[1].z = 1;
	flush_img_barriers(cb);
	vkr_cmd_blit_image(cb, src->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, dst, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		1, &b, filter);
}

/* SRC scaled into the picture's place (host_vkp_show_rect) of DST, DW x DH: the rest black */
static void blit(VkCommandBuffer cb, struct target *src, VkImage dst, VkFormat dst_fmt, uint32_t dw, uint32_t dh)
{
	uint32_t x = 0, y = 0, w = dw, h = dh;
	if (P.show_w != 0 && P.show_x + P.show_w <= dw && P.show_y + P.show_h <= dh) {
		x = P.show_x, y = P.show_y, w = P.show_w, h = P.show_h;
		if (w != dw || h != dh) {
			clear_black(cb, dst);
			transfer_barrier(cb);
		}
	}
	if (src->layout != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, src->image, src->format, src->layout, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	{
		int32_t sy = P.last_shown_flip_v ? (int32_t)src->height : 0;
		int32_t sh = P.last_shown_flip_v ? -(int32_t)src->height : (int32_t)src->height;
		blit_rect(cb, src, dst, dst_fmt, 0, sy, (int32_t)src->width, sh, (int32_t)x, (int32_t)y, (int32_t)w,
			  (int32_t)h, VK_FILTER_LINEAR);
	}
	if (src->layout != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, src->image, src->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, src->layout);
}

/* the windows' shows (a build with a window: PRESENT_WINDOW) */
#ifdef PRESENT_WINDOW
#if CTIL_SCREENS > 1
/* A machine of several screens (window.h, CTIL_SCREENS): SRC is its picture in the native layout; window W shows
   its screens as the layout has them (window.c win_layout_now): with the multiplexer screen W alone, without it
   every screen in the layout's place. The arrangement takes the largest whole scale of DW x DH (nearest: each
   pixel a square of pixels), or the largest fraction when it is larger than DST (linear); centred, the rest black.
   Each screen is one blit: no copy beside it. */
static void show_screens(VkCommandBuffer cb, struct target *src, uint32_t w, VkImage dst, VkFormat dst_fmt,
			 uint32_t dw, uint32_t dh)
{
	const struct ctil_win_layout *l = CTIL_N(win_layout_now)();
	struct ctil_win_rect at[CTIL_SCREENS];
	uint32_t nw, nh, lw, lh, tw, th, k, k0 = 0, k1 = CTIL_SCREENS;
	VkFilter filter = VK_FILTER_NEAREST;
	CTIL_N(win_native_size)(&nw, &nh);
#if CTIL_WIN_N > 1
	k0 = w < CTIL_SCREENS ? w : 0;
	k1 = k0 + 1;
	at[k0].x = at[k0].y = 0;
	at[k0].w = lw = l->at[k0].w;
	at[k0].h = lh = l->at[k0].h;
#else
	(void)w;
	for (k = 0; k < CTIL_SCREENS; k++)
		at[k] = l->at[k];
	lw = l->w;
	lh = l->h;
#endif
	if (dw >= lw && dh >= lh) {
		uint32_t s = dw / lw < dh / lh ? dw / lw : dh / lh;
		tw = lw * s;
		th = lh * s;
	} else {
		filter = VK_FILTER_LINEAR;
		if ((uint64_t)dw * lh <= (uint64_t)dh * lw) {
			tw = dw;
			th = (uint32_t)((uint64_t)lh * dw / lw);
		} else {
			th = dh;
			tw = (uint32_t)((uint64_t)lw * dh / lh);
		}
	}
	clear_black(cb, dst);
	transfer_barrier(cb);
	if (src->layout != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, src->image, src->format, src->layout, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	for (k = k0; k < k1; k++) {
		const struct ctil_win_rect *r = &CTIL_N(win_screens)[k];
		uint32_t ox = (dw - tw) / 2, oy = (dh - th) / 2;
		blit_rect(cb, src, dst, dst_fmt, (int32_t)((uint64_t)r->x * src->width / nw), (int32_t)((uint64_t)r->y * src->height / nh),
			  (int32_t)((uint64_t)r->w * src->width / nw), (int32_t)((uint64_t)r->h * src->height / nh),
			  (int32_t)(ox + (uint64_t)at[k].x * tw / lw), (int32_t)(oy + (uint64_t)at[k].y * th / lh),
			  (int32_t)((uint64_t)at[k].w * tw / lw), (int32_t)((uint64_t)at[k].h * th / lh), filter);
	}
	if (src->layout != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, src->image, src->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, src->layout);
}
#endif

/* SRC as window W shows it into DST, DW x DH in TRANSFER_DST_OPTIMAL (black for no SRC) */
static void show_into(VkCommandBuffer cb, struct target *src, uint32_t w, VkImage dst, VkFormat dst_fmt, uint32_t dw,
		      uint32_t dh)
{
	if (!src) {
		clear_black(cb, dst);
		return;
	}
#if CTIL_SCREENS > 1
	show_screens(cb, src, w, dst, dst_fmt, dw, dh);
#else
	(void)w;
	blit(cb, src, dst, dst_fmt, dw, dh);
#endif
}
#endif

static void clear_black(VkCommandBuffer cb, VkImage dst)
{
	VkClearColorValue black;
	VkImageSubresourceRange range;
	memset(&black, 0, sizeof black);
	black.float32[3] = 1.0f;
	memset(&range, 0, sizeof range);
	range.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	range.levelCount = 1;
	range.layerCount = 1;
	flush_img_barriers(cb);
	vkr_cmd_clear_color_image(cb, dst, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, &black, 1, &range);
}

/* ---- the windows' presentation ---------------------------------------------------------------- */

#if defined(PRESENT_WINDOW) && !PRESENT_DMABUF
/* --frame-stats 2: each present call's CPU time, its median and 99th percentile at the exit (the lavapipe cost
   model's numbers, src/isa/spirv/cost/mesa/lavapipe.lisp) */
enum { CS_ACQUIRE, CS_FENCE, CS_SUBMIT, CS_PRESENT, CS_N };
static const char *const cs_name[CS_N] = { "vkAcquireNextImageKHR", "vkGetFenceStatus", "vkQueueSubmit",
	"vkQueuePresentKHR" };
static uint32_t cs_t[CS_N][8192], cs_n[CS_N];
static int cs_on;

static int cs_cmp(const void *a, const void *b)
{
	uint32_t x = *(const uint32_t *)a, y = *(const uint32_t *)b;
	return x < y ? -1 : x > y;
}

static uint64_t cs_stamps, cs_stamp_err;
static char cs_device[VK_MAX_PHYSICAL_DEVICE_NAME_SIZE];
static int cs_stamp_last;
static void cs_say(void)
{
	int k;
	fprintf(stderr, "present: device %s\n", cs_device);
	fprintf(stderr, "present: VK_KHR_present_wait %s, %llu stamps, %llu waits failed (last %d)\n",
		P.present_wait ? "on" : "off", (unsigned long long)cs_stamps, (unsigned long long)cs_stamp_err,
		cs_stamp_last);
	for (k = 0; k < CS_N; k++) {
		uint32_t n = cs_n[k] < 8192 ? cs_n[k] : 8192;
		if (!n)
			continue;
		qsort(cs_t[k], n, sizeof cs_t[k][0], cs_cmp);
		fprintf(stderr, "present: %s: %u calls, median %u ns, p99 %u ns\n", cs_name[k], n, cs_t[k][n / 2],
			cs_t[k][(n * 99) / 100]);
	}
}

static void cs_open(void)
{
	const char *s = CTIL_N(setting)("FRAME_STATS");
	VkPhysicalDeviceProperties dp;
	cs_on = s && *s == '2';
	vkGetPhysicalDeviceProperties(P.pd, &dp);
	memcpy(cs_device, dp.deviceName, sizeof cs_device);
	if (cs_on)
		atexit(cs_say);
}

static void cs_add(int k, uint64_t t0)
{
	if (cs_on)
		cs_t[k][cs_n[k]++ % 8192] = (uint32_t)(hf_ns() - t0);
}

/* window 0's SHOW copied into its swapchain's image INDEX (acquired, its fence signalled) and presented, with the next present
   id where VK_KHR_present_wait is on -> the present's failure said (SAID: the last said, said once) */
static VkResult show_present(uint32_t index, VkResult said)
{
	struct swin *sw = &P.win[0];
	VkCommandBufferBeginInfo bi;
	VkImageCopy c;
	VkSubmitInfo si;
	VkPresentInfoKHR pi;
	VkPresentIdKHR pid;
	uint64_t id = 0, seq;
	VkResult r, w;
	/* the command buffer is free once the last frame's copy ran: long ago at a frame's pace */
	if (P.show_cb_busy) {
		if (vkGetFenceStatus(P.dev, P.show_fence) != VK_SUCCESS) {
			uint64_t t0 = hf_ns();
			vkWaitForFences(P.dev, 1, &P.show_fence, VK_TRUE, UINT64_MAX);
			CTIL_N(frame_blocked)(hf_ns() - t0);
		}
		vkResetFences(P.dev, 1, &P.show_fence);
		P.show_cb_busy = 0;
	}
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	vkBeginCommandBuffer(P.show_cb, &bi);
	barrier(P.show_cb, sw->images[index], sw->show.format, VK_IMAGE_LAYOUT_UNDEFINED,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	memset(&c, 0, sizeof c);
	c.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	c.srcSubresource.layerCount = 1;
	c.dstSubresource = c.srcSubresource;
	c.extent.width = sw->show.width < sw->extent.width ? sw->show.width : sw->extent.width;
	c.extent.height = sw->show.height < sw->extent.height ? sw->show.height : sw->extent.height;
	c.extent.depth = 1;
	vkr_cmd_copy_image(P.show_cb, sw->show.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, sw->images[index],
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
	barrier(P.show_cb, sw->images[index], sw->show.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_IMAGE_LAYOUT_PRESENT_SRC_KHR);
	vkEndCommandBuffer(P.show_cb);
	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &P.show_cb;
	si.signalSemaphoreCount = 1;
	si.pSignalSemaphores = &sw->rendered[index];
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
	pi.waitSemaphoreCount = 1;
	pi.pWaitSemaphores = &sw->rendered[index];
	pi.swapchainCount = 1;
	pi.pSwapchains = &sw->swapchain;
	pi.pImageIndices = &index;
	if (P.present_wait) {
		memset(&pid, 0, sizeof pid);
		pid.sType = VK_STRUCTURE_TYPE_PRESENT_ID_KHR;
		pid.swapchainCount = 1;
		pthread_mutex_lock(&P.stamp_lock);
		id = ++P.pid;
		pthread_mutex_unlock(&P.stamp_lock);
		pid.pPresentIds = &id;
		pi.pNext = &pid;
	}
	pthread_mutex_lock(&queue_lock);
	{
		uint64_t t0 = hf_ns(), t1;
		r = vkQueueSubmit(P.queue, 1, &si, P.show_fence);
		cs_add(CS_SUBMIT, t0);
		t1 = hf_ns();
		w = r == VK_SUCCESS ? vkQueuePresentKHR(P.queue, &pi) : VK_SUCCESS;
		cs_add(CS_PRESENT, t1);
	}
	if (w == VK_ERROR_OUT_OF_DATE_KHR)
		sw->stale = 1;  /* no failure: the frame's end makes the swapchain again */
	pthread_mutex_unlock(&queue_lock);
	if (r != VK_SUCCESS) {
		fail("vkQueueSubmit of the shown frame", r);
		return VK_ERROR_DEVICE_LOST;
	}
	P.show_cb_busy = 1;
	seq = CTIL_N(frame_shown)();
	if (id) {
		/* the stamp thread waits for this id */
		pthread_mutex_lock(&P.stamp_lock);
		P.pid_seq[id % 64] = seq;
		pthread_cond_signal(&P.stamp_cond);
		pthread_mutex_unlock(&P.stamp_lock);
	}
	if (w < 0 && w != said && w != VK_ERROR_OUT_OF_DATE_KHR)
		fprintf(stderr, "present: vkQueuePresentKHR failed (%d): the window shows no new frame until it "
			"presents again\n", (int)w);
	return w < 0 ? w : VK_SUCCESS;
}

/* --present-timing: a present returned, the frame ended at T_END (host_real_usec) */
static void timing_note(uint64_t t_end)
{
	uint64_t d = CTIL_N(host_real_usec)() - t_end;
	P.t_n++;
	P.t_sum += d;
	if (d > P.t_max)
		P.t_max = d;
}

/* Copied (FIFO): show the frames handed over (host_vkp_frame_end), each when every window's swapchain has an image
   for it: that wait is the display's pace, and here it holds nobody. Frames ended while one is shown are one to
   show, the last. The swapchains, their fences and semaphores are this thread's alone; the queue is shared. The
   windows' images are copied in one batch and presented in one vkQueuePresentKHR. */
static void *show_thread(void *arg)
{
	/* the last failure said of each call, so that a window stuck on one says it once */
	VkResult said = VK_SUCCESS, said_present = VK_SUCCESS;
	(void)arg;
	while (handover_take(&P.hand)) {
		VkCommandBufferBeginInfo bi;
		VkSubmitInfo si;
		VkPresentInfoKHR pi;
		VkSwapchainKHR scs[CTIL_WIN_N];
		VkSemaphore sems[CTIL_WIN_N];
		uint32_t index[CTIL_WIN_N], ws[CTIL_WIN_N], n = 0, w, k;
		uint64_t t_end = __atomic_load_n(&P.t_end, __ATOMIC_ACQUIRE);
		VkResult r, q;
		int stopped = 0;
		for (w = 0; w < CTIL_WIN_N && !stopped; w++) {
			struct swin *sw = &P.win[w];
			uint32_t i = 0;
			/* in turns of a tenth of a second, so that a window that gives no image (minimized) still closes */
			do
				r = vkAcquireNextImageKHR(P.dev, sw->swapchain, 100000000ull, VK_NULL_HANDLE, sw->acquired, &i);
			while ((r == VK_TIMEOUT || r == VK_NOT_READY) && !(stopped = handover_stopped(&P.hand)));
			if (r == VK_ERROR_OUT_OF_DATE_KHR)
				show_mark_stale(w);  /* no failure: the frame's end makes the swapchain again */
			if (r != VK_SUCCESS && r != VK_SUBOPTIMAL_KHR) {
				if (r != said && r != VK_TIMEOUT && r != VK_NOT_READY && r != VK_ERROR_OUT_OF_DATE_KHR)
					fprintf(stderr, "present: vkAcquireNextImageKHR failed (%d): the window shows no new frame "
						"until the swapchain gives an image\n", (int)r);
				said = r;
				continue;
			}
			said = VK_SUCCESS;
			do
				q = vkWaitForFences(P.dev, 1, &sw->acquired, VK_TRUE, 100000000ull);
			while (q == VK_TIMEOUT && !(stopped = handover_stopped(&P.hand)));
			if (q != VK_SUCCESS) {
				if (q != VK_TIMEOUT)
					fail("vkWaitForFences of the acquired image", q);
				/* stopped with the image not given yet, or a lost device: the thread ends */
				return NULL;
			}
			vkResetFences(P.dev, 1, &sw->acquired);
			ws[n] = w;
			index[n] = i;
			scs[n] = sw->swapchain;
			sems[n] = sw->rendered[i];
			n++;
		}
		if (n == 0)
			continue;
		memset(&bi, 0, sizeof bi);
		bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
		bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
		vkBeginCommandBuffer(P.show_cb, &bi);
		for (k = 0; k < n; k++) {
			struct swin *sw = &P.win[ws[k]];
			VkImageCopy c;
			VkImage img = sw->images[index[k]];
			barrier(P.show_cb, img, sw->show.format, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			memset(&c, 0, sizeof c);
			c.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
			c.srcSubresource.layerCount = 1;
			c.dstSubresource = c.srcSubresource;
			c.extent.width = sw->show.width < sw->extent.width ? sw->show.width : sw->extent.width;
			c.extent.height = sw->show.height < sw->extent.height ? sw->show.height : sw->extent.height;
			c.extent.depth = 1;
			vkr_cmd_copy_image(P.show_cb, sw->show.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, img,
				VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
			barrier(P.show_cb, img, sw->show.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
				VK_IMAGE_LAYOUT_PRESENT_SRC_KHR);
		}
		vkEndCommandBuffer(P.show_cb);
		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
		si.commandBufferCount = 1;
		si.pCommandBuffers = &P.show_cb;
		si.signalSemaphoreCount = n;
		si.pSignalSemaphores = sems;
		memset(&pi, 0, sizeof pi);
		pi.sType = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
		pi.waitSemaphoreCount = n;
		pi.pWaitSemaphores = sems;
		pi.swapchainCount = n;
		pi.pSwapchains = scs;
		pi.pImageIndices = index;
		pthread_mutex_lock(&queue_lock);
		{
			uint64_t t0 = hf_ns(), t1;
			r = vkQueueSubmit(P.queue, 1, &si, P.show_fence);
			cs_add(CS_SUBMIT, t0);
			t1 = hf_ns();
			q = r == VK_SUCCESS ? vkQueuePresentKHR(P.queue, &pi) : VK_SUCCESS;
			cs_add(CS_PRESENT, t1);
		}
		if (q == VK_ERROR_OUT_OF_DATE_KHR)
			for (k = 0; k < n; k++)
				P.win[ws[k]].stale = 1;  /* no failure: the frame's end makes the swapchain again */
		pthread_mutex_unlock(&queue_lock);
		if (r != VK_SUCCESS) {
			fail("vkQueueSubmit of the shown frame", r);
			continue;
		}
		CTIL_N(frame_shown)();  /* the frame's statistics (--frame-stats): its present's return */
		if (P.timing && t_end)
			timing_note(t_end);
		if (q < 0 && q != said_present && q != VK_ERROR_OUT_OF_DATE_KHR)
			fprintf(stderr, "present: vkQueuePresentKHR failed (%d): the window shows no new frame until it "
				"presents again\n", (int)q);
		said_present = q < 0 ? q : VK_SUCCESS;
		/* the command buffer is free for the next frame once this one ran */
		vkWaitForFences(P.dev, 1, &P.show_fence, VK_TRUE, UINT64_MAX);
		vkResetFences(P.dev, 1, &P.show_fence);
	}
	return NULL;
}

static uint64_t hf_ns(void)
{
	struct timespec ts;
	clock_gettime(CLOCK_MONOTONIC, &ts);
	return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

/* ---- the frame's table: SHOW shown on the machine's thread (docs/hostisa.md) ---- */

/* the frame in SHOW to the swapchain, without waiting: an image acquired with timeout 0 and its fence polled; an
   image not free yet (FIFO's queue full), or its fence not signalled, waits for the deadline wait's next wake */
static void show_try(void)
{
	VkResult r;
	uint64_t t0;
	if (!P.pending || !P.sched || P.win[0].swapchain == VK_NULL_HANDLE)
		return;
	t0 = hf_ns();
	if (!P.acq_pending) {
		uint32_t index = 0;
		r = vkAcquireNextImageKHR(P.dev, P.win[0].swapchain, 0, VK_NULL_HANDLE, P.win[0].acquired, &index);
		cs_add(CS_ACQUIRE, t0);
		if (r == VK_NOT_READY || r == VK_TIMEOUT)
			return;
		if (r == VK_ERROR_OUT_OF_DATE_KHR) {
			show_mark_stale(0);  /* the frame's end makes the swapchain again */
			return;
		}
		if (r != VK_SUCCESS && r != VK_SUBOPTIMAL_KHR) {
			fprintf(stderr, "present: vkAcquireNextImageKHR failed (%d): the frame is not shown\n", (int)r);
			P.pending = 0;
			return;
		}
		P.acq_pending = 1;
		P.acq_index = index;
	}
	{
		uint64_t t1 = hf_ns();
		r = vkGetFenceStatus(P.dev, P.win[0].acquired);
		cs_add(CS_FENCE, t1);
		if (r != VK_SUCCESS)
			return;
	}
	vkResetFences(P.dev, 1, &P.win[0].acquired);
	P.acq_pending = 0;
	P.pending = 0;
	show_present(P.acq_index, VK_SUCCESS);
	P.present_ns += hf_ns() - t0;
	P.presents++;
}

/* the stamps the stamp thread read, into the frame's grid: on the machine's thread, at the deadline wait's wakes */
static void show_drain(void)
{
	uint64_t st[64][2];
	uint32_t n, i;
	if (!P.present_wait)
		return;
	pthread_mutex_lock(&P.stamp_lock);
	n = P.nstamps;
	memcpy(st, P.stamps, n * sizeof st[0]);
	P.nstamps = 0;
	pthread_mutex_unlock(&P.stamp_lock);
	for (i = 0; i < n; i++)
		CTIL_N(frame_vblank)(st[i][0], st[i][1], 0);
}

static void show_wake(void)
{
	show_drain();
	show_try();
}

/* VK_KHR_present_wait's stamps: wait for each present id in turn and read the clock when it is shown. Nothing is
   handed back to the machine but the (frame, ns) pairs, drained at its wakes */
static void *stamp_thread(void *arg)
{
	(void)arg;
	pthread_mutex_lock(&P.stamp_lock);
	while (!P.stamp_stop) {
		uint64_t id = P.pid_waited + 1, seq;
		VkResult r;
		if (id > P.pid) {
			pthread_cond_wait(&P.stamp_cond, &P.stamp_lock);
			continue;
		}
		seq = P.pid_seq[id % 64];
		pthread_mutex_unlock(&P.stamp_lock);
		r = P.wait_present(P.dev, P.win[0].swapchain, id, 100000000ull);
		pthread_mutex_lock(&P.stamp_lock);
		if (r == VK_TIMEOUT)
			continue;
		if (r != VK_SUCCESS && r != VK_SUBOPTIMAL_KHR) {
			cs_stamp_err++;
			cs_stamp_last = (int)r;
		}
		if (r == VK_SUCCESS || r == VK_SUBOPTIMAL_KHR) {
			cs_stamps++;
			if (P.nstamps < 64) {
				P.stamps[P.nstamps][0] = seq;
				P.stamps[P.nstamps][1] = hf_ns();
				P.nstamps++;
			}
		}
		P.pid_waited = id;
	}
	pthread_mutex_unlock(&P.stamp_lock);
	return NULL;
}

static void stamp_start(void)
{
	if (!P.present_wait || P.stamper_on)
		return;
	P.stamp_stop = 0;
	P.pid_waited = P.pid;
	if (pthread_create(&P.stamper, NULL, stamp_thread, NULL) == 0)
		P.stamper_on = 1;
}

static void stamp_stop(void)
{
	if (!P.stamper_on)
		return;
	pthread_mutex_lock(&P.stamp_lock);
	P.stamp_stop = 1;
	pthread_cond_signal(&P.stamp_cond);
	pthread_mutex_unlock(&P.stamp_lock);
	pthread_join(P.stamper, NULL);
	P.stamper_on = 0;
}

/* window W's swapchain out of date, for the frame's end to make again: the display's thread uses it and may not */
static void show_mark_stale(uint32_t w)
{
	pthread_mutex_lock(&queue_lock);
	P.win[w].stale = 1;
	pthread_mutex_unlock(&queue_lock);
}

static int show_stale(void)
{
	int stale = 0;
	uint32_t w;
	pthread_mutex_lock(&queue_lock);
	for (w = 0; w < CTIL_WIN_N; w++)
		stale |= P.win[w].stale;
	pthread_mutex_unlock(&queue_lock);
	return stale;
}

/* window W's SHOW, the picture the frames are shown from, at its swapchain's size and black (copied only) */
static int show_picture(uint32_t w)
{
	struct swin *sw = &P.win[w];
	VkCommandBuffer cb;
	if (make_image(&sw->show, sw->extent.width, sw->extent.height, sw->format,
		    VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT))
		return -1;
	cb = one_shot_begin();
	if (!cb) {
		destroy_image(&sw->show);
		return -1;
	}
	barrier(cb, sw->show.image, sw->show.format, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	clear_black(cb, sw->show.image);
	barrier(cb, sw->show.image, sw->show.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	one_shot_end(cb);
	sw->show.layout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	return 0;
}

/* copied: the windows' SHOW pictures and the display's thread; direct: neither */
static int show_run(void)
{
	static int hooked, locks;
	uint32_t w;
	if (!locks) {
		locks = 1;
		pthread_mutex_init(&P.stamp_lock, NULL);
		pthread_cond_init(&P.stamp_cond, NULL);
		cs_open();
	}
	if (!hooked && CTIL_N(host_frame_on)()) {
		/* the stamps drained (and a pending copied frame shown) at the deadline wait's wakes */
		hooked = 1;
		CTIL_N(frame_on_wake)(show_wake);
	}
	/* direct (MAILBOX, IMMEDIATE): the frame's end acquires with no wait and presents on the machine's thread
	   already, table or not; only the stamps are added */
	P.sched = 0;
	if (P.direct) {
		if (CTIL_WIN_N == 1)
			stamp_start();
		return 0;
	}
	for (w = 0; w < CTIL_WIN_N; w++)
		if (show_picture(w))
			return -1;
	/* the build's table: one copied window shown on the machine's thread, unless the table says a display thread
	   (HW_HELPER); several windows keep the display thread (one present of them all) */
	P.sched = CTIL_WIN_N == 1 && CTIL_N(host_frame_on)() && CTIL_N(frame_way)() != CTIL_FRAME_WAY_HELPER;
	if (P.sched) {
		P.pending = P.acq_pending = 0;
		stamp_start();
		return 0;
	}
	handover_init(&P.hand);
	if (pthread_create(&P.shower, NULL, show_thread, NULL) != 0) {
		fprintf(stderr, "present: the display's thread did not start\n");
		handover_destroy(&P.hand);
		return -1;
	}
	P.shower_on = 1;
	return 0;
}

/* the display thread's own command buffer and fences, then show_run */
static int show_start(void)
{
	VkCommandPoolCreateInfo pi;
	VkCommandBufferAllocateInfo ai;
	VkFenceCreateInfo fi;
	uint32_t w;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	pi.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
	pi.queueFamilyIndex = P.family;
	vkCreateCommandPool(P.dev, &pi, NULL, &P.show_pool);
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	ai.commandPool = P.show_pool;
	ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	ai.commandBufferCount = 1;
	vkAllocateCommandBuffers(P.dev, &ai, &P.show_cb);
	memset(&fi, 0, sizeof fi);
	fi.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	vkCreateFence(P.dev, &fi, NULL, &P.show_fence);
	for (w = 0; w < CTIL_WIN_N; w++)
		vkCreateFence(P.dev, &fi, NULL, &P.win[w].acquired);
	return show_run();
}

/* the display's thread ends: the frame it shows is its last */
static void show_stop(void)
{
	stamp_stop();
	if (P.sched && P.acq_pending) {
		/* an image acquired and not presented: its fence before the swapchain goes */
		vkWaitForFences(P.dev, 1, &P.win[0].acquired, VK_TRUE, 1000000000ull);
		vkResetFences(P.dev, 1, &P.win[0].acquired);
		P.acq_pending = 0;
	}
	if (!P.shower_on)
		return;
	handover_stop(&P.hand);
	pthread_join(P.shower, NULL);
	handover_destroy(&P.hand);
	P.shower_on = 0;
}

/* the swapchains at the windows' sizes and present modes, and SHOW with them, made while the display's thread,
   which uses both, is stopped; a swapchain not made leaves no thread, and the windows show no new frame */
static void show_remake(void)
{
	VkFenceCreateInfo fi;
	uint32_t w;
	(void)async_rec_drain(&P.rec_q);
	show_stop();
	device_wait_idle();
	memset(&fi, 0, sizeof fi);
	fi.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	for (w = 0; w < CTIL_WIN_N; w++) {
		struct swin *sw = &P.win[w];
		sw->stale = 0;
		/* a thread stopped while it waited for an image left that image's fence to be signalled later: a new one */
		vkDestroyFence(P.dev, sw->acquired, NULL);
		vkCreateFence(P.dev, &fi, NULL, &sw->acquired);
		destroy_image(&sw->show);
	}
	if (make_swapchains())
		return;
	show_run();
}

/* direct (MAILBOX, IMMEDIATE): the frame's commands in CB end with the picture blitted into each window's acquired
   image; they are submitted, and the images presented -> the submit's result */
static VkResult frame_present_direct(VkCommandBuffer cb, struct target *src, uint32_t s, VkSubmitInfo *si,
				     uint64_t t_end)
{
	VkSemaphore waits[CTIL_WIN_N], sigs[CTIL_WIN_N];
	VkPipelineStageFlags stages[CTIL_WIN_N];
	VkSwapchainKHR scs[CTIL_WIN_N];
	uint32_t index[CTIL_WIN_N], n = 0, w;
	VkPresentInfoKHR pi;
	VkPresentIdKHR pid;
	uint64_t id = 0;
	VkResult r, q = VK_SUCCESS;
	for (w = 0; w < CTIL_WIN_N; w++) {
		struct swin *sw = &P.win[w];
		uint32_t i = 0;
		if (!sw->swapchain)
			continue;
		/* no wait: a window whose images are all queued skips this frame (the newest one wins anyway) */
		{
			uint64_t t0 = hf_ns();
			r = vkAcquireNextImageKHR(P.dev, sw->swapchain, 0, sw->acquired_sem[s], VK_NULL_HANDLE, &i);
			cs_add(CS_ACQUIRE, t0);
		}
		if (r == VK_ERROR_OUT_OF_DATE_KHR)
			sw->stale = 1;
		if (r != VK_SUCCESS && r != VK_SUBOPTIMAL_KHR) {
			P.skipped++;
			continue;
		}
		barrier_swapchain_acquire(cb, sw->images[i], sw->format);
		show_into(cb, src, w, sw->images[i], sw->format, sw->extent.width, sw->extent.height);
		barrier(cb, sw->images[i], sw->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_PRESENT_SRC_KHR);
		waits[n] = sw->acquired_sem[s];
		stages[n] = VK_PIPELINE_STAGE_TRANSFER_BIT;
		sigs[n] = sw->rendered[i];
		scs[n] = sw->swapchain;
		index[n] = i;
		n++;
	}
	if (P.q_active && P.qpool[s]) {
		vkr_cmd_query_op(cb, P.qpool[s], VKR_QUERY_END, P.q_used[s], 0, 0);
		P.q_used[s]++;
		P.q_active = 0;
	}
	flush_img_barriers(cb);
	(void)async_rec_drain(&P.rec_q);
	CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
	vkEndCommandBuffer(cb);
	si->waitSemaphoreCount = n;
	si->pWaitSemaphores = waits;
	si->pWaitDstStageMask = stages;
	si->signalSemaphoreCount = n;
	si->pSignalSemaphores = sigs;
	{
		uint64_t t0 = hf_ns();
		uint64_t ticket = gpu_timeline_next(&P.tl);
		P.slot_ticket[s] = ticket;
		r = vkp_submit_slot(s, si, ticket);
		if (r != VK_SUCCESS)
			P.slot_ticket[s] = 0;
		cs_add(CS_SUBMIT, t0);
	}
	if (r != VK_SUCCESS || n == 0)
		return r;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
	pi.waitSemaphoreCount = n;
	pi.pWaitSemaphores = sigs;
	pi.swapchainCount = n;
	pi.pSwapchains = scs;
	pi.pImageIndices = index;
	/* one window with VK_KHR_present_wait: the present's id, for the stamp thread (docs/hostisa.md) */
	if (P.present_wait && n == 1 && P.stamper_on) {
		memset(&pid, 0, sizeof pid);
		pid.sType = VK_STRUCTURE_TYPE_PRESENT_ID_KHR;
		pid.swapchainCount = 1;
		pthread_mutex_lock(&P.stamp_lock);
		id = ++P.pid;
		pthread_mutex_unlock(&P.stamp_lock);
		pid.pPresentIds = &id;
		pi.pNext = &pid;
	}
	pthread_mutex_lock(&queue_lock);
	{
		uint64_t t0 = hf_ns();
		q = vkQueuePresentKHR(P.queue, &pi);
		cs_add(CS_PRESENT, t0);
	}
	pthread_mutex_unlock(&queue_lock);
	if (q == VK_ERROR_OUT_OF_DATE_KHR)
		for (w = 0; w < CTIL_WIN_N; w++)
			P.win[w].stale = 1;
	else if (q < 0)
		fail("vkQueuePresentKHR", q);
	{
		uint64_t seq = CTIL_N(frame_shown)();
		if (id) {
			pthread_mutex_lock(&P.stamp_lock);
			P.pid_seq[id % 64] = seq;
			pthread_cond_signal(&P.stamp_cond);
			pthread_mutex_unlock(&P.stamp_lock);
		}
	}
	if (P.timing)
		timing_note(t_end);
	return r;
}
#elif PRESENT_DMABUF
/* ---- non-WSI zero-copy dma-buf presentation (x11_raw, x11_raw_iouring, wayland_raw, wayland_raw_iouring, linux_kms) ---- */

static void timing_note(uint64_t t_end)
{
	uint64_t d = CTIL_N(host_real_usec)() - t_end;
	P.t_n++;
	P.t_sum += d;
	if (d > P.t_max)
		P.t_max = d;
}

static void dmabuf_free_bank(struct vkdb_buf *bank)
{
	uint32_t k;
	for (k = 0; k < DMABUF_SLOTS; k++)
		if (bank[k].image || bank[k].mem || bank[k].fd >= 0)
			vkdb_free(P.dev, &bank[k]);
}

static void dmabuf_reap_old(uint32_t w)
{
	struct swin *sw = &P.win[w];
	uint32_t k;
	if (!sw->old_active)
		return;
	CTIL_N(win_pump)();
	for (k = 0; k < DMABUF_SLOTS; k++)
		if (!CTIL_N(win_dmabuf_idle)(w, sw->old_bank + k))
			return;
	dmabuf_free_bank(sw->old_db);
	sw->old_active = 0;
}

static void dmabuf_free_pic(struct swin *sw)
{
	destroy_image(&sw->pic_img);
	if (sw->pic_buf) {
		vkDestroyBuffer(P.dev, sw->pic_buf, NULL);
		vkFreeMemory(P.dev, sw->pic_mem, NULL);
		sw->pic_buf = VK_NULL_HANDLE;
		sw->pic_mem = VK_NULL_HANDLE;
		sw->pic_ptr = NULL;
	}
	sw->pic_w = sw->pic_h = 0;
}

/* counted picture fallback storage when zero-copy dma-buf export or window import is unavailable */
static int dmabuf_make_pic(struct swin *sw, uint32_t pw, uint32_t ph)
{
	VkFormat fmt = CTIL_WIN_PIC_BGRX ? VK_FORMAT_B8G8R8A8_UNORM : VK_FORMAT_R8G8B8A8_UNORM;
	dmabuf_free_pic(sw);
	if (make_image(&sw->pic_img, pw, ph, fmt, VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT))
		return -1;
	if (make_buffer((VkDeviceSize)pw * ph * 4, VK_BUFFER_USAGE_TRANSFER_DST_BIT, &sw->pic_buf, &sw->pic_mem,
			&sw->pic_ptr)) {
		destroy_image(&sw->pic_img);
		return -1;
	}
	sw->pic_img.layout = VK_IMAGE_LAYOUT_UNDEFINED;
	sw->pic_w = pw;
	sw->pic_h = ph;
	return 0;
}

static int dmabuf_setup(uint32_t w)
{
	struct swin *sw = &P.win[w];
	uint32_t pw = P.width, ph = P.height, k;
	int ok = P.dmabuf_dev_ok;
	const char *why = P.dmabuf_dev_ok ? NULL : (P.dmabuf_missing[0] ? P.dmabuf_missing : "device lacks dma-buf export");
	win_pixel_size(w, &pw, &ph);
	if (!pw)
		pw = P.width ? P.width : 640;
	if (!ph)
		ph = P.height ? P.height : 480;
	sw->width = pw;
	sw->height = ph;
	sw->asked = CTIL_N(win_load32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][CTIL_WIN_I(w)]);
	for (k = 0; k < DMABUF_SLOTS; k++)
		sw->db[k].fd = -1;
	if (ok) {
		VkExportSemaphoreCreateInfo xs;
		VkSemaphoreCreateInfo si;
		memset(&xs, 0, sizeof xs);
		xs.sType = VK_STRUCTURE_TYPE_EXPORT_SEMAPHORE_CREATE_INFO;
		xs.handleTypes = VK_EXTERNAL_SEMAPHORE_HANDLE_TYPE_SYNC_FD_BIT;
		memset(&si, 0, sizeof si);
		si.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
		si.pNext = &xs;
		for (k = 0; k < DMABUF_SLOTS; k++) {
			if (vkdb_make(P.pd, P.dev, pw, ph, &sw->db[k])) {
				why = "vkdb_make failed";
				ok = 0;
				break;
			}
			if (CTIL_N(win_dmabuf_import)(w, sw->bank + k, sw->db[k].fd, pw, ph, sw->db[k].stride,
						      sw->db[k].offset, sw->db[k].fourcc, sw->db[k].modifier)) {
				why = "window refused win_dmabuf_import";
				ok = 0;
				break;
			}
			if (!sw->db_sem[k] && vkCreateSemaphore(P.dev, &si, NULL, &sw->db_sem[k]) != VK_SUCCESS) {
				why = "exportable SYNC_FD semaphore failed";
				ok = 0;
				break;
			}
		}
	}
	if (ok) {
		sw->dmabuf_ready = 1;
		sw->db_next = 0;
		memset(sw->db_left, 0, sizeof sw->db_left);
		sw->db_late = 0;
		dmabuf_free_pic(sw);
		return 0;
	}
	dmabuf_free_bank(sw->db);
	sw->dmabuf_ready = 0;
	if (!P.dmabuf_fallback_said) {
		P.dmabuf_fallback_said = 1;
		fprintf(stderr, "present: zero-copy dma-buf unavailable on " CTIL_WINDOW_HOST " (%s); falling back to "
			"win_pic_begin/show (1 extra GPU copy + 1 CPU copy per frame, counted)\n",
			why ? why : "unsupported");
	}
	return dmabuf_make_pic(sw, pw, ph);
}

static int dmabuf_setup_all(void)
{
	uint32_t w;
	P.direct = 1;
	for (w = 0; w < CTIL_WIN_N; w++) {
		uint32_t k;
		for (k = 0; k < DMABUF_SLOTS; k++) {
			P.win[w].db[k].fd = -1;
			P.win[w].old_db[k].fd = -1;
		}
		if (dmabuf_setup(w))
			return -1;
		if (!P.win[w].dmabuf_ready)
			P.direct = 0;
	}
	P.use_direct = (uint32_t)P.direct;
	return 0;
}

static int dmabuf_resize(uint32_t w, uint32_t pw, uint32_t ph)
{
	struct swin *sw = &P.win[w];
	(void)pw;
	(void)ph;
	device_wait_idle();
	dmabuf_reap_old(w);
#if defined(CTIL_WINDOW_WAYLAND)
	/* Wayland compositor may hold the currently displayed slot until the next commit replaces it: retire into
	   old_db on the alternate bank (0..2 <-> 3..5) and free once win_dmabuf_idle reports free. On a back-to-back
	   configure while old_active is still 1, reuse sw->bank only if all its slots are idle; otherwise defer one
	   frame so win_dmabuf_import never hits a busy slot and demotes dmabuf_ready. */
	if (sw->dmabuf_ready && !sw->old_active) {
		uint32_t k;
		for (k = 0; k < DMABUF_SLOTS; k++) {
			sw->old_db[k] = sw->db[k];
			memset(&sw->db[k], 0, sizeof sw->db[k]);
			sw->db[k].fd = -1;
		}
		sw->old_bank = sw->bank;
		sw->old_active = 1;
		sw->bank = sw->bank ? 0 : DMABUF_SLOTS;
	} else if (sw->dmabuf_ready && sw->old_active) {
		uint32_t k;
		for (k = 0; k < DMABUF_SLOTS; k++)
			if (!CTIL_N(win_dmabuf_idle)(w, sw->bank + k))
				return 1;
		dmabuf_free_bank(sw->db);
	} else {
		dmabuf_free_bank(sw->db);
	}
#else
	dmabuf_free_bank(sw->db);
#endif
	dmabuf_setup(w);
	return 0;
}

static void dmabuf_destroy_all(void)
{
	uint32_t w, k;
	for (w = 0; w < CTIL_WIN_N; w++) {
		struct swin *sw = &P.win[w];
		dmabuf_free_bank(sw->db);
		if (sw->old_active) {
			dmabuf_free_bank(sw->old_db);
			sw->old_active = 0;
		}
		for (k = 0; k < DMABUF_SLOTS; k++)
			if (sw->db_sem[k]) {
				vkDestroySemaphore(P.dev, sw->db_sem[k], NULL);
				sw->db_sem[k] = VK_NULL_HANDLE;
			}
		dmabuf_free_pic(sw);
	}
}

/* how long a slot may be held once another picture has its place, and a window go without a free one, unsaid */
#define DMABUF_HELD_NS 1000000000u

/* window W's next slot that the window system has let go, or DMABUF_SLOTS. One that is held long after another picture
   took its place is said, once: it may never come back, and a window with none left stands still */
static uint32_t dmabuf_free_slot(uint32_t w, struct swin *sw)
{
	uint32_t n, k = sw->db_next;
	for (n = 0; n < DMABUF_SLOTS; n++, k = (k + 1) % DMABUF_SLOTS) {
		uint64_t now;
		if (CTIL_N(win_dmabuf_idle)(w, sw->bank + k))
			return k;
		if (!sw->db_left[k] || (sw->db_late & 1u << k))
			continue;
		now = CTIL_N(win_now_ns)();
		if (now - sw->db_left[k] > DMABUF_HELD_NS) {
			sw->db_late |= 1u << k;
			fprintf(stderr, "present: " CTIL_WINDOW_HOST " holds buffer %u of window %u for %llu ms since another "
				"picture took its place (%llu shown, %llu skipped so far)\n", k, w,
				(unsigned long long)((now - sw->db_left[k]) / 1000000u), (unsigned long long)P.dmabuf_shown,
				(unsigned long long)P.skipped);
		}
	}
	return DMABUF_SLOTS;
}

/* a picture of window W skipped for want of a free slot (FOUND 0), or a slot free again: a window that stands still for
   long is said with its number as it happens, and when it goes on */
static void dmabuf_none_free(uint32_t w, struct swin *sw, int found)
{
	uint64_t now;
	if (found && !sw->none_since)
		return;
	now = CTIL_N(win_now_ns)();
	if (found) {
		if (sw->none_said)
			fprintf(stderr, "present: window %u shows pictures again after %llu ms, %llu skipped meanwhile\n", w,
				(unsigned long long)((now - sw->none_since) / 1000000u), (unsigned long long)sw->none_free);
		sw->none_since = sw->none_free = 0;
		sw->none_said = 0;
		return;
	}
	P.skipped++;
	sw->none_free++;
	if (!sw->none_since)
		sw->none_since = now;
	if (!sw->none_said && now - sw->none_since > DMABUF_HELD_NS) {
		sw->none_said = 1;
		fprintf(stderr, "present: window %u stands still: " CTIL_WINDOW_HOST " holds all its %u buffers for %llu ms, "
			"%llu pictures skipped\n", w, DMABUF_SLOTS, (unsigned long long)((now - sw->none_since) / 1000000u),
			(unsigned long long)sw->none_free);
	}
}

/* zero-copy dma-buf presentation (0 CPU copies, 0 extra GPU copies past show_into) or counted readback fallback */
static VkResult frame_present_dmabuf(VkCommandBuffer cb, struct target *src, uint32_t s, VkSubmitInfo *si,
				     uint64_t t_end)
{
	VkSemaphore sigs[CTIL_WIN_N];
	uint32_t show_w[CTIL_WIN_N], show_k[CTIL_WIN_N], nshow = 0, w;
	int any_pic = 0;
	VkResult r;
	for (w = 0; w < CTIL_WIN_N; w++) {
		struct swin *sw = &P.win[w];
		uint32_t pw = sw->width, ph = sw->height;
		uint32_t m = CTIL_N(win_load32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][CTIL_WIN_I(w)]);
		dmabuf_reap_old(w);
		if (m != sw->asked) {
			sw->asked = m;
			CTIL_N(win_pump)();
		}
		win_pixel_size(w, &pw, &ph);
		if (pw > 0 && ph > 0 && (pw != sw->width || ph != sw->height)) {
			if (dmabuf_resize(w, pw, ph)) {
				P.skipped++;
				continue;
			}
		}
		if (sw->dmabuf_ready) {
			uint32_t k = dmabuf_free_slot(w, sw);
			if (k == DMABUF_SLOTS) {
				CTIL_N(win_pump)();
				k = dmabuf_free_slot(w, sw);
			}
			dmabuf_none_free(w, sw, k != DMABUF_SLOTS);
			if (k == DMABUF_SLOTS)
				continue;
			barrier(cb, sw->db[k].image, VK_FORMAT_B8G8R8A8_UNORM, VK_IMAGE_LAYOUT_UNDEFINED,
				VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			show_into(cb, src, w, sw->db[k].image, VK_FORMAT_B8G8R8A8_UNORM, sw->width, sw->height);
			/* release ownership to foreign queue (compositor / X server / KMS display) [VK-DMABUF] */
			{
				VkImageMemoryBarrier ib;
				memset(&ib, 0, sizeof ib);
				ib.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
				ib.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
				ib.newLayout = VK_IMAGE_LAYOUT_GENERAL;
				ib.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
				ib.dstAccessMask = 0;
				ib.srcQueueFamilyIndex = P.family;
#ifdef VK_QUEUE_FAMILY_FOREIGN_EXT
				ib.dstQueueFamilyIndex = P.dmabuf_foreign ? VK_QUEUE_FAMILY_FOREIGN_EXT
									  : VK_QUEUE_FAMILY_EXTERNAL;
#else
				ib.dstQueueFamilyIndex = VK_QUEUE_FAMILY_EXTERNAL;
#endif
				ib.image = sw->db[k].image;
				ib.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				ib.subresourceRange.levelCount = 1;
				ib.subresourceRange.layerCount = 1;
				flush_img_barriers(cb);
				vkr_cmd_pipeline_barrier(cb, VK_PIPELINE_STAGE_TRANSFER_BIT,
						     VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0, 0, NULL, 0, NULL, 1, &ib);
			}
			sigs[nshow] = sw->db_sem[k];
			show_w[nshow] = w;
			show_k[nshow] = k;
			nshow++;
		} else if (sw->pic_img.image && sw->pic_buf) {
			VkBufferImageCopy c;
			barrier(cb, sw->pic_img.image, sw->pic_img.format, sw->pic_img.layout,
				VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			show_into(cb, src, w, sw->pic_img.image, (VkFormat)sw->pic_img.format, sw->pic_w, sw->pic_h);
			barrier(cb, sw->pic_img.image, sw->pic_img.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
				VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
			memset(&c, 0, sizeof c);
			c.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
			c.imageSubresource.layerCount = 1;
			c.imageExtent.width = sw->pic_w;
			c.imageExtent.height = sw->pic_h;
			c.imageExtent.depth = 1;
			flush_img_barriers(cb);
			vkr_cmd_copy_image_to_buffer(cb, sw->pic_img.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
					       sw->pic_buf, 1, &c);
			sw->pic_img.layout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
			any_pic = 1;
		}
	}
	flush_img_barriers(cb);
	(void)async_rec_drain(&P.rec_q);
	CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
	vkEndCommandBuffer(cb);
	si->signalSemaphoreCount = nshow;
	si->pSignalSemaphores = nshow ? sigs : NULL;
	{
		uint64_t ticket = gpu_timeline_next(&P.tl);
		P.slot_ticket[s] = ticket;
		r = vkp_submit_slot(s, si, ticket);
		if (r != VK_SUCCESS)
			P.slot_ticket[s] = 0;
	}
	if (r != VK_SUCCESS)
		return r;
	for (w = 0; w < nshow; w++) {
		uint32_t wi = show_w[w], k = show_k[w];
		struct swin *sw = &P.win[wi];
		int sfd = -1;
		if (vkdb_sync_fd(P.dev, sw->db_sem[k], &sfd))
			sfd = -1;
		if (CTIL_N(win_dmabuf_show)(wi, sw->bank + k, sfd) == 0) {
			uint64_t now = CTIL_N(win_now_ns)();
			uint32_t o;
			P.dmabuf_shown++;
			sw->db_next = (k + 1) % DMABUF_SLOTS;
			for (o = 0; o < DMABUF_SLOTS; o++)
				if (!sw->db_left[o])
					sw->db_left[o] = now;
			sw->db_left[k] = 0;
		}
	}
	if (any_pic) {
		if (P.has_timeline)
			vkp_wait_slot_done(s);
		else
			vkWaitForFences(P.dev, 1, &P.fence[s], VK_TRUE, UINT64_MAX);
		for (w = 0; w < CTIL_WIN_N; w++) {
			struct swin *sw = &P.win[w];
			uint32_t *dst;
			if (sw->dmabuf_ready || !sw->pic_ptr)
				continue;
			dst = CTIL_N(win_pic_begin)(w, sw->pic_w, sw->pic_h);
			if (dst) {
				memcpy(dst, sw->pic_ptr, (size_t)sw->pic_w * sw->pic_h * 4);
				if (CTIL_N(win_pic_show)(w, sw->pic_w, sw->pic_h) == 0) {
					P.dmabuf_pic_shown++;
					P.dmabuf_gpu_copies++;
					P.dmabuf_cpu_copies++;
				}
			} else {
				P.skipped++;
			}
		}
	}
	CTIL_N(frame_shown)();
	if (P.timing)
		timing_note(t_end);
	return r;
}
#endif

static int32_t vkp_dump_host(const char *path);

static void dump_frame(void)
{
	const char *dir = CTIL_N(setting)("PRESENT_DUMP");
	char path[1024];
	if (!dir || P.window)
		return;
	snprintf(path, sizeof path, "%s/frame-%05u.ppm", dir, P.frames);
	vkp_dump_host(path);
}

/* headless: the frames submitted run to completion before the shown frame's pixels are read */
static void settle(void)
{
	if (gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT))
		CTIL_N(host_vkp_wait)();
}

static void materialize_lazy_writeback(void);

/* headless lazy readback (V12): when frame_dump == 0, host_vkp_frame_end elides the per-frame blit +
   copy-to-read_buf; materialize on demand before host_vkp_pixel, host_vkp_dump, or freeing the last shown image */
static void materialize_headless_readback(void)
{
	VkCommandBuffer cb;
	VkBufferImageCopy c;
	struct target *src;
	if (!P.open || P.window || !P.read_stale || !P.read_ptr)
		return;
	settle();
	src = (P.last_shown_img && P.last_shown_img <= P.nimg && P.img[P.last_shown_img - 1].image &&
	       !P.img[P.last_shown_img - 1].depth) ? &P.img[P.last_shown_img - 1] : NULL;
	cb = one_shot_begin();
	if (!cb)
		return;
	if (P.out.layout != VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL) {
		barrier(cb, P.out.image, P.out.format, P.out.layout, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
		P.out.layout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	}
	if (src)
		blit(cb, src, P.out.image, (VkFormat)P.out.format, P.width, P.height);
	else
		clear_black(cb, P.out.image);
	barrier(cb, P.out.image, P.out.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
		VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	memset(&c, 0, sizeof c);
	c.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	c.imageSubresource.layerCount = 1;
	c.imageExtent.width = P.width;
	c.imageExtent.height = P.height;
	c.imageExtent.depth = 1;
	vkr_cmd_copy_image_to_buffer(cb, P.out.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, P.read_buf, 1, &c);
	barrier(cb, P.out.image, P.out.format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
	one_shot_end(cb);
	P.read_stale = 0;
}

int32_t CTIL_N(host_vkp_frame_end)(uint32_t image)
{
	struct target *src = (image && image <= P.nimg && !P.img[image - 1].depth) ? &P.img[image - 1] : NULL;
	if (!P.open)
		return -1;
	P.last_shown_flip_v = P.flip_v;
	P.flip_v = 0u;
	CTIL_N(host_vkp_frame_begin)();
	{
		uint32_t s = P.slot;
		VkCommandBuffer cb = P.cb[s];
		if (P.cond_active)
			CTIL_N(host_vkp_cond_end)();
		if (P.q_active && P.qpool[s]) {
			vkr_cmd_query_op(cb, P.qpool[s], VKR_QUERY_END, P.q_used[s], 0, 0);
			P.q_used[s]++;
			P.q_active = 0;
		}
#ifdef PRESENT_WINDOW
		if (P.window) {
			VkSubmitInfo si;
			VkResult r;
			uint64_t t_end = P.timing ? CTIL_N(host_real_usec)() : 0;
			memset(&si, 0, sizeof si);
			si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
			si.commandBufferCount = 1;
			si.pCommandBuffers = &cb;
#if PRESENT_DMABUF
			r = frame_present_dmabuf(cb, src, s, &si, t_end);
#else
			uint32_t w;
			int remake = show_stale();
			/* a window's size changed (the console's mode, the user, full screen), its present mode is not the one
			   asked for, or a swapchain is out of date: swapchains of the windows' sizes and modes */
			for (w = 0; w < CTIL_WIN_N; w++) {
				struct swin *sw = &P.win[w];
				uint32_t pw = sw->extent.width, ph = sw->extent.height;
				uint32_t m = CTIL_N(win_load32)(&CTIL_N(win).want[CTIL_WIN_WANT_PRESENT][CTIL_WIN_I(w)]);
				win_pixel_size(w, &pw, &ph);
				if ((pw != sw->extent.width || ph != sw->extent.height) && pw > 0 && ph > 0)
					remake = 1;
				if (m != sw->asked)
					remake = 1;
			}
			if (remake)
				show_remake();
			if (P.direct && P.use_direct) {
				r = frame_present_direct(cb, src, s, &si, t_end);
			} else {
				/* the picture goes into each SHOW, and the display's thread is told: it does the waiting */
				for (w = 0; w < CTIL_WIN_N; w++) {
					struct swin *sw = &P.win[w];
					if (!sw->show.image)
						continue;
					barrier(cb, sw->show.image, sw->show.format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
						VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
					show_into(cb, src, w, sw->show.image, (VkFormat)sw->show.format, sw->show.width, sw->show.height);
					barrier(cb, sw->show.image, sw->show.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
						VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
				}
				flush_img_barriers(cb);
				if (P.shower_on) {
					r = (vkp_enqueue_slot(s, 1, t_end) == 0) ? VK_SUCCESS
										 : VK_ERROR_DEVICE_LOST;
				} else {
					uint64_t ticket = gpu_timeline_next(&P.tl);
					(void)async_rec_drain(&P.rec_q);
					CTIL_N(vk_rec_cb) = VK_NULL_HANDLE;
					vkEndCommandBuffer(cb);
					P.slot_ticket[s] = ticket;
					r = vkp_submit_slot(s, &si, ticket);
					if (r != VK_SUCCESS)
						P.slot_ticket[s] = 0;
					if (r == VK_SUCCESS && P.sched) {
						/* the frame's table: shown now if an image is free, else at the deadline wait's wakes */
						P.pending = 1;
						show_try();
					}
				}
			}
#endif
			P.recording = 0;
			P.submitted[s] = (r == VK_SUCCESS);
			if (r != VK_SUCCESS)
				vkp_retire_failed_enqueue(s);
			if (r == VK_SUCCESS) {
				gpu_slot_mark_submitted(&P.sr, s);
				P.last_submit_slot = s;
			}
			gpu_slot_advance(&P.sr, &P.slot, P.in_flight, 1);
			P.frames++;
			pipe_cache_maybe_persist();
			return r == VK_SUCCESS ? 0 : -1;
		}
#endif
		{
			if (P.frame_dump) {
				VkBufferImageCopy c;
				if (P.out.layout != VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL) {
					barrier(cb, P.out.image, P.out.format, P.out.layout,
						VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
					P.out.layout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
				}
				if (src)
					blit(cb, src, P.out.image, (VkFormat)P.out.format, P.width, P.height);
				else
					clear_black(cb, P.out.image);
				barrier(cb, P.out.image, P.out.format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
					VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
				memset(&c, 0, sizeof c);
				c.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
				c.imageSubresource.layerCount = 1;
				c.imageExtent.width = P.width;
				c.imageExtent.height = P.height;
				c.imageExtent.depth = 1;
				flush_img_barriers(cb);
				vkr_cmd_copy_image_to_buffer(cb, P.out.image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, P.read_buf, 1, &c);
				barrier(cb, P.out.image, P.out.format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
					VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
				P.read_stale = 0;
			} else {
				P.read_stale = 1;
			}
			P.last_shown_img = image;
			flush_img_barriers(cb);
			P.recording = 0;
			if (vkp_enqueue_slot(s, 0, 0) != 0) {
				vkp_retire_failed_enqueue(s);
				return -1;
			}
			P.submitted[s] = 1;
			gpu_slot_mark_submitted(&P.sr, s);
			P.last_submit_slot = s;
			P.frames++;
			if (P.frame_dump)
				dump_frame();
			gpu_slot_advance(&P.sr, &P.slot, P.in_flight, 1);
			pipe_cache_maybe_persist();
			return 0;
		}
	}
}

/* ---- the shown frame, headless ---------------------------------------------------------------- */

uint32_t CTIL_N(host_vkp_pixel)(uint32_t x, uint32_t y)
{
	const uint8_t *p;
	if (!P.read_ptr || x >= P.width || y >= P.height)
		return 0;
	materialize_lazy_writeback();
	materialize_headless_readback();
	settle();
	p = P.read_ptr + ((size_t)y * P.width + x) * 4;
	return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
}

static int32_t vkp_dump_host(const char *path)
{
	FILE *f;
	uint8_t *row;
	uint32_t x, y;
	if (!P.read_ptr)
		return -1;
	materialize_lazy_writeback();
	materialize_headless_readback();
	settle();
	f = fopen(path, "wb");
	if (!f)
		return -1;
	row = malloc((size_t)P.width * 3);
	if (!row) {
		fclose(f);
		return -1;
	}
#if !CTIL_EXEC_EBCDIC
	fprintf(f, "P6\n%u %u\n255\n", P.width, P.height);
#else
	{
		char hdr[64];
		int hn = snprintf(hdr, sizeof hdr, "P6\n%u %u\n255\n", P.width, P.height);
		int k;
		for (k = 0; k < hn && k < (int)sizeof hdr; k++)
			putc((int)ctil_host_to_guest_byte((uint8_t)hdr[k]), f);
	}
#endif
	for (y = 0; y < P.height; y++) {
		const uint8_t *p = P.read_ptr + (size_t)y * P.width * 4;
		for (x = 0; x < P.width; x++)
			memcpy(row + 3 * x, p + 4 * x, 3);
		fwrite(row, 3, P.width, f);
	}
	free(row);
	fclose(f);
	return 0;
}

int32_t CTIL_N(host_vkp_dump)(const char *path)
{
	char pbuf[1024];
	return vkp_dump_host(ctil_kit_name(path, pbuf, sizeof pbuf));
}

/* ---- textures (src/present/texture.lisp) ------------------------------------------------------ */

/* FLAGS: bit 0 cube (6 layers per cube), bit 1 3D, bit 2 a view may use another format of the
   same size (sRGB) -> the image number, 0 on failure. The image starts UNDEFINED. */
uint32_t CTIL_N(host_vkp_texture)(uint32_t width, uint32_t height, uint32_t depth, uint32_t layers,
	uint32_t levels, uint32_t format, uint32_t flags)
{
	VkImageCreateInfo ii;
	VkMemoryRequirements req;
	struct target *t;
	uint32_t slot = free_slot();
	if (!P.open || slot >= MAX_IMAGES || width == 0 || height == 0 || format == VK_FORMAT_UNDEFINED ||
	    ((flags & 2) && depth == 0))
		return 0;
	t = &P.img[slot];
	memset(t, 0, sizeof *t);
	{
		uint32_t want_d = (flags & 2u) ? depth : 1u;
		uint32_t want_lay = (flags & 2u) ? 1u : (layers ? layers : 1u);
		uint32_t want_lv = levels ? levels : 1u;
		uint32_t want_flags = flags | 8u;
		uint32_t pi;
		for (pi = P.rt_pool_n; pi > 0; pi--) {
			struct target *pt = &P.rt_pool[pi - 1u];
			if (pt->image && pt->flags == want_flags && pt->width == width && pt->height == height &&
			    pt->extent == want_d && pt->layers == want_lay && pt->levels == want_lv &&
			    pt->format == format) {
				uint32_t idx = pi - 1u;
				*t = *pt;
				/* Contents of a recycled texture are discarded; UNDEFINED is valid as oldLayout
				   and enables direct VK_EXT_host_image_copy on the next upload. */
				t->layout = VK_IMAGE_LAYOUT_UNDEFINED;
				P.rt_pool_bytes -= pt->mem_bytes;
				if (idx + 1u < P.rt_pool_n)
					memmove(&P.rt_pool[idx], &P.rt_pool[idx + 1u],
						(P.rt_pool_n - idx - 1u) * sizeof P.rt_pool[0]);
				P.rt_pool_n--;
				memset(&P.rt_pool[P.rt_pool_n], 0, sizeof P.rt_pool[0]);
				if (slot == P.nimg)
					P.nimg++;
				return slot + 1;
			}
		}
	}
	memset(&ii, 0, sizeof ii);
	ii.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	ii.flags = ((flags & 1) ? VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT : 0) |
		   (((flags & 2) && !is_depth(format)) ? VK_IMAGE_CREATE_2D_ARRAY_COMPATIBLE_BIT : 0) |
		   ((flags & 4) ? VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT : 0);
	ii.imageType = (flags & 2) ? VK_IMAGE_TYPE_3D : VK_IMAGE_TYPE_2D;
	ii.format = (VkFormat)format;
	ii.extent.width = width;
	ii.extent.height = height;
	ii.extent.depth = (flags & 2) ? depth : 1;
	ii.mipLevels = levels ? levels : 1;
	ii.arrayLayers = (flags & 2) ? 1 : (layers ? layers : 1);
	ii.samples = VK_SAMPLE_COUNT_1_BIT;
	ii.tiling = VK_IMAGE_TILING_OPTIMAL;
	ii.usage = VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	/* a compute program may store to a non-cube texture (sRGB / mutable aliases via EXTENDED_USAGE) */
	if (!(flags & 1) && storage_ok(storage_linear_format(format))) {
		ii.usage |= VK_IMAGE_USAGE_STORAGE_BIT;
		if (storage_linear_format(format) != format || (flags & 4))
			ii.flags |= VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT | VK_IMAGE_CREATE_EXTENDED_USAGE_BIT;
	}
#if defined(VK_EXT_host_image_copy)
	if (P.host_image_copy && !is_depth(format) && !(flags & 3u)) {
		VkFormatProperties3 fp3;
		VkFormatProperties2 fp2;
		memset(&fp3, 0, sizeof fp3);
		fp3.sType = VK_STRUCTURE_TYPE_FORMAT_PROPERTIES_3;
		memset(&fp2, 0, sizeof fp2);
		fp2.sType = VK_STRUCTURE_TYPE_FORMAT_PROPERTIES_2;
		fp2.pNext = &fp3;
		vkGetPhysicalDeviceFormatProperties2(P.pd, (VkFormat)format, &fp2);
		if (fp3.optimalTilingFeatures & VK_FORMAT_FEATURE_2_HOST_IMAGE_TRANSFER_BIT_EXT) {
			ii.usage |= VK_IMAGE_USAGE_HOST_TRANSFER_BIT_EXT;
			t->host_transfer = 1;
		}
	}
#endif
	ii.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	if (vkCreateImage(P.dev, &ii, NULL, &t->image) != VK_SUCCESS) {
		if (drain_rt_pool() == 0u || vkCreateImage(P.dev, &ii, NULL, &t->image) != VK_SUCCESS) {
			memset(t, 0, sizeof *t);
			return 0;
		}
	}
	{
		VkDeviceSize mem_off = 0;
		if (alloc_image_mem(t->image, &req, &t->mem, &mem_off, &t->slab_block)) {
			destroy_image(t);
			return 0;
		}
		if (vkBindImageMemory(P.dev, t->image, t->mem, mem_off) != VK_SUCCESS) {
			destroy_image(t);
			return 0;
		}
	}
	t->mem_bytes = (uint64_t)req.size;
	t->width = width;
	t->height = height;
	t->format = format;
	t->depth = (uint32_t)is_depth(format);
	t->layout = VK_IMAGE_LAYOUT_UNDEFINED;
	t->extent = ii.extent.depth;
	t->layers = ii.arrayLayers;
	t->levels = ii.mipLevels;
	t->flags = flags | 8;   /* bit 3: a texture */
	t->poolable = 1;
	if (slot == P.nimg)
		P.nimg++;
	return slot + 1;
}

/* forget IMAGE (a texture's; deferred until the active frame slot's fence completes) */
void CTIL_N(host_vkp_image_free)(uint32_t image)
{
	uint32_t s = active_retire_slot();
	if (image == 0 || image > P.nimg || !P.img[image - 1].image)
		return;
	if (image == P.last_shown_img) {
		if (P.read_stale)
			materialize_headless_readback();
		P.last_shown_img = 0;
	}
	if (P.lazy_wb.valid && P.lazy_wb.image == image)
		materialize_lazy_writeback();
	if (P.recording || gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT)) {
		if (P.nretire[s] >= P.capretire[s]) {
			uint32_t ncap = P.capretire[s] ? P.capretire[s] * 2u : 256u;
			struct target *nr = (struct target *)realloc(P.retire[s], (size_t)ncap * sizeof *nr);
			if (nr) {
				P.retire[s] = nr;
				P.capretire[s] = ncap;
			}
		}
		if (P.nretire[s] < P.capretire[s]) {
			P.retire[s][P.nretire[s]++] = P.img[image - 1];
			memset(&P.img[image - 1], 0, sizeof P.img[image - 1]);
			return;
		}
		if (!P.recording) {
			device_wait_idle();
			drain_all_retire();
			rt_pool_put(&P.img[image - 1]);
		}
		return;
	}
	rt_pool_put(&P.img[image - 1]);
}

/* the generation of IMAGE's number: another once the number went to another image */
uint32_t CTIL_N(host_vkp_image_gen)(uint32_t image)
{
	return image == 0 || image > MAX_IMAGES ? 0 : P.img_gen[image - 1];
}

uint64_t CTIL_N(host_vkp_image_handle)(uint32_t image)
{
	if (image == 0 || image > P.nimg)
		return 0;
	return (uint64_t)(uintptr_t)P.img[image - 1].image;
}

uint32_t CTIL_N(host_vkp_image_format)(uint32_t image)
{
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image)
		return 0;
	return P.img[image - 1].format;
}

uint32_t CTIL_N(host_vkp_image_mutable)(uint32_t image)
{
	const struct target *t;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image)
		return 0;
	t = &P.img[image - 1];
	return (!t->depth && (!(t->flags & 8u) || (t->flags & 4u))) ? 1u : 0u;
}

/* move IMAGE to what it is used as next, in the frame's commands: 0 attachment, 1 sampled,
   2 transfer source, 3 transfer destination, 4 storage (GENERAL; outside a rendering), 5 a colour
   attachment its draws read in place (GENERAL; src/present/frame.lisp) */
void CTIL_N(host_vkp_image_use)(uint32_t image, uint32_t use)
{
	struct target *t;
	VkImageLayout want;
	if (image == 0 || image > P.nimg || !P.img[image - 1].image)
		return;
	t = &P.img[image - 1];
	switch (use) {
	case 0: want = attachment_layout(t->format); break;
	/* a texture has no depth attachment usage, which DEPTH_STENCIL_READ_ONLY needs */
	case 1: want = t->depth && !(t->flags & 8) ? VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL
				: VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL; break;
	case 2: want = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL; break;
	case 4: want = VK_IMAGE_LAYOUT_GENERAL; break;
	case 5: want = t->depth ? attachment_layout(t->format) : VK_IMAGE_LAYOUT_GENERAL; break;
	default: want = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL; break;
	}
	if (want == t->layout)
		return;
	CTIL_N(host_vkp_frame_begin)();
	barrier(P.cb[P.slot], t->image, t->format, t->layout, want);
	t->layout = want;
}

/* record a copy of the upload buffer at OFFSET (tightly packed rows) into LEVEL, LAYER, box (X, Y, Z)
   WIDTH x HEIGHT x DEPTH of IMAGE; ASPECT (0 = image's depth/color default, else VkImageAspectFlags).
   The image is moved to transfer destination first */
void CTIL_N(host_vkp_tex_cpu_begin)(uint32_t offset, uint32_t bytes)
{
	P.tex_cpu_len = 0;
	if (!P.open || !P.host_image_copy || P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n ||
	    P.up_chunk_cached[up_index(offset)] || bytes == 0 || bytes > (64u * 1024u * 1024u))
		return;
	if (bytes > P.tex_cpu_cap) {
		uint32_t ncap = P.tex_cpu_cap ? P.tex_cpu_cap : (1u * 1024u * 1024u);
		uint8_t *nbuf;
		while (ncap < bytes)
			ncap = (ncap <= (32u * 1024u * 1024u)) ? (ncap * 2u) : (64u * 1024u * 1024u);
		nbuf = (uint8_t *)realloc(P.tex_cpu_buf, ncap);
		if (!nbuf)
			return;
		P.tex_cpu_buf = nbuf;
		P.tex_cpu_cap = ncap;
	}
	P.tex_cpu_base = offset;
	P.tex_cpu_len = bytes;
}

void CTIL_N(host_vkp_tex_cpu_end)(void)
{
	P.tex_cpu_len = 0;
}

void CTIL_N(host_vkp_texture_copy_box)(uint32_t image, uint32_t level, uint32_t layer, uint32_t x, uint32_t y,
	uint32_t z, uint32_t width, uint32_t height, uint32_t depth, uint32_t offset, uint32_t aspect)
{
	struct target *t;
	VkBufferImageCopy c;
	uint32_t eff_d, mw, mh, md;
	int from_cpu = 0;
	uint32_t cpu_off = 0, cpu_len = 0;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image || width == 0 || height == 0 ||
	    P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n) {
		P.tex_cpu_len = 0;
		return;
	}
	t = &P.img[image - 1];
	eff_d = depth ? depth : 1u;
	mw = level < 32 ? (t->width >> level) : 0u;
	mh = level < 32 ? (t->height >> level) : 0u;
	md = level < 32 ? ((t->extent ? t->extent : 1u) >> level) : 0u;
	if (!mw)
		mw = 1u;
	if (!mh)
		mh = 1u;
	if (!md)
		md = 1u;
	if (level >= t->levels || layer >= t->layers ||
	    (uint64_t)x + width > mw || (uint64_t)y + height > mh || (uint64_t)z + eff_d > md) {
		P.tex_cpu_len = 0;
		return;
	}
	if (P.tex_cpu_len) {
		if (offset >= P.tex_cpu_base && (offset - P.tex_cpu_base) < P.tex_cpu_len) {
			from_cpu = 1;
			cpu_off = offset - P.tex_cpu_base;
			cpu_len = P.tex_cpu_len - cpu_off;
		} else {
			fprintf(stderr,
				CTIL_NAME ": vkp texture copy offset %u outside staged CPU scratch [%u, +%u); refused\n",
				(unsigned)offset, (unsigned)P.tex_cpu_base, (unsigned)P.tex_cpu_len);
			P.tex_cpu_len = 0;
			return;
		}
	}
#if defined(VK_EXT_host_image_copy)
	/* Direct host-to-image copy for newly allocated (UNDEFINED) eligible 2D textures,
	   skipping the GPU staging buffer copy and command-buffer barrier.
	   Only run when the source pointer is CPU-cached (never read back Write-Combined ReBAR VRAM), and never
	   where a dispatch of this frame may write (a decoded or detiled texture): it has not run yet, and the
	   host would read what the slot's last frame left there. The copy in the command buffer comes after it. */
	if (((P.up_chunk_cached[up_index(offset)] && offset >= P.up_gpu_end) || from_cpu) && t->host_transfer && P.host_image_copy && !t->depth && !aspect &&
	    !(t->flags & 3u) && eff_d == 1u && t->levels == 1u && t->layers == 1u &&
	    t->layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		const uint8_t *src_ptr =
			from_cpu ? (P.tex_cpu_buf + cpu_off) : (P.up_ptr[up_index(offset)] + (offset % P.up_chunk));
		VkHostImageLayoutTransitionInfoEXT tr;
		VkMemoryToImageCopyEXT region;
		VkCopyMemoryToImageInfoEXT ci;
		memset(&tr, 0, sizeof tr);
		tr.sType = VK_STRUCTURE_TYPE_HOST_IMAGE_LAYOUT_TRANSITION_INFO_EXT;
		tr.image = t->image;
		tr.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		tr.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
		tr.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		tr.subresourceRange.baseMipLevel = 0;
		tr.subresourceRange.levelCount = t->levels;
		tr.subresourceRange.baseArrayLayer = 0;
		tr.subresourceRange.layerCount = t->layers;
		if (P.transition_image_layout(P.dev, 1, &tr) == VK_SUCCESS) {
			t->layout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
			memset(&region, 0, sizeof region);
			region.sType = VK_STRUCTURE_TYPE_MEMORY_TO_IMAGE_COPY_EXT;
			region.pHostPointer = src_ptr;
			region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
			region.imageSubresource.mipLevel = level;
			region.imageSubresource.baseArrayLayer = layer;
			region.imageSubresource.layerCount = 1;
			region.imageOffset.x = (int32_t)x;
			region.imageOffset.y = (int32_t)y;
			region.imageOffset.z = (int32_t)z;
			region.imageExtent.width = width;
			region.imageExtent.height = height;
			region.imageExtent.depth = eff_d;
			memset(&ci, 0, sizeof ci);
			ci.sType = VK_STRUCTURE_TYPE_COPY_MEMORY_TO_IMAGE_INFO_EXT;
			ci.dstImage = t->image;
			ci.dstImageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
			ci.regionCount = 1;
			ci.pRegions = &region;
			if (P.copy_mem_to_image(P.dev, &ci) == VK_SUCCESS) {
				P.hic_uploads++;
				if (from_cpu)
					P.tex_cpu_len = 0;
				return;
			}
		}
	}
#endif
	if (from_cpu) {
		uint32_t k = up_index(offset);
		uint32_t local = offset % P.up_chunk;
		if (k < P.up_n && (uint64_t)local + cpu_len <= P.up_chunk)
			memcpy(P.up_ptr[k] + local, P.tex_cpu_buf + cpu_off, cpu_len);
		P.tex_cpu_len = 0;
	}
	CTIL_N(host_vkp_image_use)(image, 3);
	memset(&c, 0, sizeof c);
	c.bufferOffset = offset % P.up_chunk;
	c.imageSubresource.aspectMask = aspect ? (VkImageAspectFlags)aspect
					       : (t->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT);
	c.imageSubresource.mipLevel = level;
	c.imageSubresource.baseArrayLayer = layer;
	c.imageSubresource.layerCount = 1;
	c.imageOffset.x = (int32_t)x;
	c.imageOffset.y = (int32_t)y;
	c.imageOffset.z = (int32_t)z;
	c.imageExtent.width = width;
	c.imageExtent.height = height;
	c.imageExtent.depth = eff_d;
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_copy_buffer_to_image(P.cb[P.slot], P.up_buf[up_index(offset)], t->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
}

/* record a copy of the upload buffer at OFFSET (tightly packed rows) into LEVEL, LAYER (or the
   3D level's DEPTH slices) of IMAGE; ASPECT (0 = image's depth/color default, else VkImageAspectFlags).
   The image is moved to transfer destination first */
void CTIL_N(host_vkp_texture_copy_aspect)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height, uint32_t depth, uint32_t offset, uint32_t aspect)
{
	CTIL_N(host_vkp_texture_copy_box)(image, level, layer, 0, 0, 0, width, height, depth, offset, aspect);
}

void CTIL_N(host_vkp_texture_copy)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height, uint32_t depth, uint32_t offset)
{
	CTIL_N(host_vkp_texture_copy_aspect)(image, level, layer, width, height, depth, offset, 0);
}

/* Copy a 2D/3D pitch-linear uncompressed color texture directly from the compute SSBO / upload buffer on GPU
   into IMAGE (level, layer), avoiding synchronous CPU writeback + re-upload. Caller must end any open dynamic
   rendering pass first. SRC_OFF with bit 31 set reads from persistent P.ssbo_buf at (SRC_OFF & 0x7FFFFFFF).
   Returns 1 on success, 0 on refusal. */
int32_t CTIL_N(host_vkp_copy_ssbo_to_tex)(uint32_t image, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height, uint32_t depth, uint32_t src_off, uint32_t row_texels, uint32_t texel_bytes)
{
	struct target *t;
	VkBuffer src_buf;
	VkBufferImageCopy c;
	VkMemoryBarrier pre;
	uint32_t mw, mh, md, eff_d, eff_row, sloc;
	uint64_t row_stride, copy_bytes;
	if (!P.open || !P.recording || image == 0u || image > P.nimg || !P.img[image - 1u].image ||
	    width == 0u || height == 0u || depth == 0u || texel_bytes == 0u || texel_bytes > 64u)
		return 0;
	t = &P.img[image - 1u];
	if ((t->depth && t->format != VK_FORMAT_D16_UNORM && t->format != VK_FORMAT_D32_SFLOAT) ||
	    t->format == VK_FORMAT_UNDEFINED ||
	    (t->format >= VK_FORMAT_BC1_RGB_UNORM_BLOCK && t->format <= VK_FORMAT_BC7_SRGB_BLOCK) ||
	    (t->format >= VK_FORMAT_ETC2_R8G8B8_UNORM_BLOCK && t->format <= VK_FORMAT_EAC_R11G11_SNORM_BLOCK) ||
	    (t->format >= VK_FORMAT_ASTC_4x4_UNORM_BLOCK && t->format <= VK_FORMAT_ASTC_12x12_SRGB_BLOCK))
		return 0;
	if (level >= t->levels || level >= 32u || layer >= t->layers)
		return 0;
	mw = t->width >> level;
	mh = t->height >> level;
	md = (t->extent ? t->extent : 1u) >> level;
	if (!mw)
		mw = 1u;
	if (!mh)
		mh = 1u;
	if (!md)
		md = 1u;
	eff_d = (t->flags & 2u) ? depth : 1u;
	if (width > mw || height > mh || eff_d > md)
		return 0;
	if (row_texels != 0u && row_texels < width)
		return 0;
	eff_row = row_texels ? row_texels : width;
	row_stride = (uint64_t)eff_row * texel_bytes;
	copy_bytes = (eff_d > 1u)
		? (row_stride * (uint64_t)height * (uint64_t)eff_d)
		: (row_stride * (uint64_t)(height - 1u) + (uint64_t)width * texel_bytes);
	if (copy_bytes == 0u)
		return 0;
	if ((src_off & 0x80000000u) != 0u) {
		sloc = src_off & 0x7FFFFFFFu;
		if (!P.ssbo_buf || copy_bytes > P.ssbo_size || (uint64_t)sloc > P.ssbo_size - copy_bytes)
			return 0;
		src_buf = P.ssbo_buf;
	} else {
		uint32_t sk;
		if (P.up_n == 0u || P.up_chunk == 0u)
			return 0;
		sk = src_off / P.up_chunk;
		sloc = src_off % P.up_chunk;
		if (sk >= P.up_n || !P.up_buf[sk] || copy_bytes > P.up_chunk || (uint64_t)sloc > P.up_chunk - copy_bytes)
			return 0;
		src_buf = P.up_buf[sk];
	}
	/* VUID-VkBufferImageCopy-bufferOffset-00193 / 07975: bufferOffset must be a multiple of BOTH 4 and texel_bytes. */
	if ((sloc & 3u) != 0u || (sloc % texel_bytes) != 0u)
		return 0;
	memset(&pre, 0, sizeof pre);
	pre.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	pre.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	pre.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_TRANSFER_BIT,
		0, 1, &pre, 0, NULL, 0, NULL);
	CTIL_N(host_vkp_image_use)(image, 3);
	flush_img_barriers(P.cb[P.slot]);
	memset(&c, 0, sizeof c);
	c.bufferOffset = sloc;
	c.bufferRowLength = (eff_row == width) ? 0u : eff_row;
	c.bufferImageHeight = 0u;
	c.imageSubresource.aspectMask = t->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT;
	c.imageSubresource.mipLevel = level;
	c.imageSubresource.baseArrayLayer = layer;
	c.imageSubresource.layerCount = 1u;
	c.imageOffset.x = 0;
	c.imageOffset.y = 0;
	c.imageOffset.z = 0;
	c.imageExtent.width = width;
	c.imageExtent.height = height;
	c.imageExtent.depth = eff_d;
	vkr_cmd_copy_buffer_to_image(P.cb[P.slot], src_buf, t->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
	CTIL_N(host_vkp_image_use)(image, 1);
	return 1;
}

/* Copy BYTES on GPU from a gfx-win-wb SSBO offset (bit 31 = persistent SSBO, else upload chunk) into upload/detile
   buffer at UP_OFF, with barriers so a subsequent detile compute dispatch reads it cleanly. Returns 1 on success. */
int32_t CTIL_N(host_vkp_copy_ssbo_to_upload)(uint32_t up_off, uint32_t ssbo_off, uint32_t bytes)
{
	VkBuffer src_buf;
	VkBufferCopy reg;
	VkMemoryBarrier mb;
	uint32_t sloc, dk, dloc;
	uint64_t end64;
	if (!P.open || !P.recording || bytes == 0u || P.up_n == 0u || P.up_chunk == 0u)
		return 0;
	if ((ssbo_off & 0x80000000u) != 0u) {
		sloc = ssbo_off & 0x7FFFFFFFu;
		if (!P.ssbo_buf || bytes > P.ssbo_size || (uint64_t)sloc > P.ssbo_size - bytes)
			return 0;
		src_buf = P.ssbo_buf;
	} else {
		uint32_t sk = ssbo_off / P.up_chunk;
		sloc = ssbo_off % P.up_chunk;
		if (sk >= P.up_n || !P.up_buf[sk] || bytes > P.up_chunk || (uint64_t)sloc > P.up_chunk - bytes)
			return 0;
		src_buf = P.up_buf[sk];
	}
	dk = up_off / P.up_chunk;
	dloc = up_off % P.up_chunk;
	if (dk >= P.up_n || !P.up_buf[dk] || bytes > P.up_chunk || (uint64_t)dloc > P.up_chunk - bytes)
		return 0;
	if (src_buf == P.up_buf[dk] &&
	    !((uint64_t)sloc + (uint64_t)bytes <= (uint64_t)dloc || (uint64_t)dloc + (uint64_t)bytes <= (uint64_t)sloc))
		return 0;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &mb, 0, NULL, 0, NULL);
	reg.srcOffset = sloc;
	reg.dstOffset = dloc;
	reg.size = bytes;
	vkr_cmd_copy_buffer(P.cb[P.slot], src_buf, P.up_buf[dk], 1, &reg);
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
		0, 1, &mb, 0, NULL, 0, NULL);
	end64 = (uint64_t)up_off + (uint64_t)bytes;
	if (end64 <= 0xFFFFFFFFull && (uint32_t)end64 > P.up_gpu_end)
		P.up_gpu_end = (uint32_t)end64;
	return 1;
}

/* BYTES of wide guest memory at EA into the upload buffer at OFFSET */
void CTIL_N(host_vkp_put_wmem)(uint32_t offset, uint64_t ea, uint32_t bytes)
{
	uint8_t *q = up_at(offset, bytes);
	uint8_t *src;
	uint32_t done = 0;
	if (!q || bytes == 0)
		return;
	src = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(src)) {
		memcpy(q, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		src = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(src)) {
			memcpy(q + done, src, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				q[done + i] = CTIL_N(host_wmem_read8)(ea + done + i);
		}
		done += n;
	}
}

/* BYTES of wide guest memory at EA into DST + DST_OFF */
void CTIL_N(host_vkp_get_wmem)(uint8_t *dst, uint32_t dst_off, uint64_t ea, uint32_t bytes)
{
	uint8_t *src;
	uint32_t done = 0;
	if (!dst || bytes == 0)
		return;
	dst += dst_off;
	src = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(src)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		src = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(src)) {
			memcpy(dst + done, src, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				dst[done + i] = CTIL_N(host_wmem_read8)(ea + done + i);
		}
		done += n;
	}
}

void CTIL_N(host_vkp_zero)(uint32_t offset, uint32_t bytes)
{
	uint8_t *q = up_at(offset, bytes);
	if (q && bytes)
		memset(q, 0, bytes);
}

/* BYTES of guest memory at EA into the upload buffer at OFFSET, every SWAP bytes reversed (0, 1: none) */
void CTIL_N(host_vkp_put_guest)(uint32_t offset, uint32_t ea, uint32_t bytes, uint32_t swap)
{
	uint8_t *q = up_at(offset, bytes);
	uint8_t *src;
	if (!q || (uint64_t)ea + bytes > 0x100000000ull)
		return;
	src = CTIL_N(mem_span)(ea, bytes);
	if (__builtin_expect(src != NULL, 1)) {
		swap_copy(q, src, bytes, swap);
		return;
	}
	if (swap <= 1) {
		CTIL_N(mem_copy_from)(q, ea, bytes);
		return;
	}
	if (swap <= 4096) {
		uint8_t buf[4096];
		uint32_t step = (4096u / swap) * swap;
		while (bytes >= swap) {
			uint32_t n = bytes < step ? (bytes / swap) * swap : step;
			CTIL_N(mem_copy_from)(buf, ea, n);
			swap_copy(q, buf, n, swap);
			q += n;
			ea += n;
			bytes -= n;
		}
		return;
	}
	{
		uint8_t *tmp = malloc(bytes);
		if (!tmp)
			return;
		CTIL_N(mem_copy_from)(tmp, ea, bytes);
		swap_copy(q, tmp, bytes, swap);
		free(tmp);
	}
}

/* COUNT indices of guest memory at EA, big-endian, 4 bytes each when WIDE else 2, into the upload buffer at OFFSET as
   u32, RESTART_INDEX as all ones when RESTART -> the largest other index but all ones in the low word, the smallest in
   the high word (0 and 0 for none), all ones when they do not fit: a draw's index array in one call rather than a call
   an index */
uint64_t CTIL_N(host_vkp_put_indices)(uint32_t offset, uint32_t ea, uint32_t count, uint32_t wide, uint32_t restart,
	uint32_t restart_index)
{
	return guest_put_indices(up_at, offset, ea, count, wide, restart, restart_index);
}

/* QUAD_COUNT sequential quad-list quads from vertex FIRST expanded into 6 * QUAD_COUNT u32 triangle-list
   indices (0, 1, 2, 0, 2, 3 per quad) at OFFSET in one call */
int32_t CTIL_N(host_vkp_put_quad_indices)(uint32_t offset, uint32_t quad_count, uint32_t first)
{
	return guest_put_quad_indices(up_at, offset, quad_count, first);
}

/* BYTES of the upload space at SRC to DST (both of this frame): a block a draw takes again whole */
/* the RSX's 1872 words of transform constants at OFFSET, zeros after them to BYTES: the words come from the host's
   memory, as the upload buffer is uncached where the GPU is discrete and reading it back is slow */
void CTIL_N(host_vkp_put_constants)(uint32_t offset, const uint32_t *words, uint32_t bytes)
{
	const uint32_t n = 1872 * 4;
	uint8_t *q = up_at(offset, bytes);
	if (!q)
		return;
	memcpy(q, words, bytes < n ? bytes : n);
	if (bytes > n)
		memset(q + n, 0, bytes - n);
}

/* COUNT elements of BYTES of guest memory, STRIDE apart from EA, into the upload buffer STEP apart from OFFSET,
   every SWAP bytes reversed: an array of interleaved vertices, the loop over them here rather than a call each */
void CTIL_N(host_vkp_put_guest_strided)(uint32_t offset, uint32_t ea, uint32_t count, uint32_t stride, uint32_t bytes,
	uint32_t step, uint32_t swap)
{
	guest_put_strided(up_at, offset, ea, count, stride, bytes, step, swap);
}

/* record a copy of WIDTH x HEIGHT texels at (X, Y) of level 0, layer 0 of IMAGE (ASPECT 0 = default
   depth/color, else VkImageAspectFlags) to the write-back buffer at OFFSET -> 0, or -1 when it does not fit */
int32_t CTIL_N(host_vkp_read_image_rect)(uint32_t image, uint32_t x, uint32_t y, uint32_t width, uint32_t height,
	uint32_t offset, uint32_t texel_bytes, uint32_t aspect)
{
	struct target *t;
	VkBufferImageCopy c;
	VkImageLayout was;
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image || width == 0 || height == 0 ||
	    texel_bytes == 0)
		return -1;
	t = &P.img[image - 1];
	if ((uint64_t)x + width > t->width || (uint64_t)y + height > t->height)
		return -1;
	if ((uint64_t)offset + (uint64_t)width * height * texel_bytes > WRITEBACK_SIZE)
		return -1;
	was = t->layout;
	CTIL_N(host_vkp_image_use)(image, 2);
	memset(&c, 0, sizeof c);
	c.bufferOffset = offset;
	c.imageSubresource.aspectMask = aspect ? (VkImageAspectFlags)aspect
					       : (t->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT);
	c.imageSubresource.layerCount = 1;
	c.imageOffset.x = (int32_t)x;
	c.imageOffset.y = (int32_t)y;
	c.imageExtent.width = width;
	c.imageExtent.height = height;
	c.imageExtent.depth = 1;
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_copy_image_to_buffer(P.cb[P.slot], t->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, P.wb_buf, 1, &c);
	if (was != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL && was != VK_IMAGE_LAYOUT_UNDEFINED) {
		barrier(P.cb[P.slot], t->image, t->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, was);
		t->layout = was;
	}
	return 0;
}

/* Copy WIDTH x HEIGHT of level 0, layer 0 of IMAGE into the upload/detile buffer at byte offset DST_OFF,
   followed by a TRANSFER_WRITE -> SHADER_READ barrier so a shared grv compute shader can read it on GPU.
   Returns 1 on success, 0 on refusal. */
int32_t CTIL_N(host_vkp_copy_image_to_upload)(uint32_t image, uint32_t width, uint32_t height, uint32_t dst_off,
	uint32_t texel_bytes, uint32_t aspect)
{
	struct target *t;
	VkBufferImageCopy c;
	VkMemoryBarrier mb;
	VkImageLayout was;
	uint32_t sk, sloc;
	uint64_t copy_bytes, end64;
	if (!P.open || !P.recording || image == 0u || image > P.nimg || !P.img[image - 1u].image ||
	    width == 0u || height == 0u || texel_bytes == 0u || texel_bytes > 64u ||
	    P.up_n == 0u || P.up_chunk == 0u)
		return 0;
	t = &P.img[image - 1u];
	if (width > t->width || height > t->height)
		return 0;
	sk = dst_off / P.up_chunk;
	sloc = dst_off % P.up_chunk;
	copy_bytes = (uint64_t)width * (uint64_t)height * (uint64_t)texel_bytes;
	if (sk >= P.up_n || !P.up_buf[sk] || copy_bytes == 0u || copy_bytes > P.up_chunk ||
	    (uint64_t)sloc > P.up_chunk - copy_bytes)
		return 0;
	if ((sloc & 3u) != 0u || (sloc % texel_bytes) != 0u)
		return 0;
	was = t->layout;
	CTIL_N(host_vkp_image_use)(image, 2);
	flush_img_barriers(P.cb[P.slot]);
	memset(&c, 0, sizeof c);
	c.bufferOffset = sloc;
	c.imageSubresource.aspectMask = aspect ? (VkImageAspectFlags)aspect
					       : (t->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT);
	c.imageSubresource.layerCount = 1u;
	c.imageExtent.width = width;
	c.imageExtent.height = height;
	c.imageExtent.depth = 1u;
	vkr_cmd_copy_image_to_buffer(P.cb[P.slot], t->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, P.up_buf[sk], 1, &c);
	if (was != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL && was != VK_IMAGE_LAYOUT_UNDEFINED) {
		barrier(P.cb[P.slot], t->image, t->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, was);
		t->layout = was;
	}
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
		0, 1, &mb, 0, NULL, 0, NULL);
	end64 = (uint64_t)dst_off + copy_bytes;
	if (end64 <= 0xFFFFFFFFull && (uint32_t)end64 > P.up_gpu_end)
		P.up_gpu_end = (uint32_t)end64;
	return 1;
}

/* record a blit of WIDTH x HEIGHT texels of level 0, layer 0 of image SRC onto DST's, nearest: the
   device's own reading of SRC's format (a compressed one decoded) written in DST's. SRC is moved to transfer
   source and DST to transfer destination first; the caller makes sure both formats can blit (format features
   bits 6 and 7). A depth image goes to one of its own format only -> 1, or 0 when it was not recorded */
uint32_t CTIL_N(host_vkp_image_blit)(uint32_t src, uint32_t dst, uint32_t level, uint32_t layer, uint32_t width,
	uint32_t height)
{
	struct target *s, *d;
	VkImageBlit b;
	if (!P.open || src == 0 || src > P.nimg || !P.img[src - 1].image || dst == 0 || dst > P.nimg ||
	    !P.img[dst - 1].image || src == dst || width == 0 || height == 0)
		return 0;
	s = &P.img[src - 1];
	d = &P.img[dst - 1];
	if (((s->depth || d->depth) && s->format != d->format) || width > s->width || height > s->height ||
	    level >= (d->levels ? d->levels : 1u) ||
	    layer >= (d->layers ? d->layers : 1u) || width > (d->width >> level ? d->width >> level : 1u) ||
	    height > (d->height >> level ? d->height >> level : 1u))
		return 0;
	CTIL_N(host_vkp_image_use)(src, 2);
	CTIL_N(host_vkp_image_use)(dst, 3);
	flush_img_barriers(P.cb[P.slot]);
	/* one format: a copy, which every colour format can (a blit is a feature of the format's) */
	if (s->format == d->format) {
		VkImageCopy c;
		memset(&c, 0, sizeof c);
		/* what a depth texture reads: its stencil stays behind */
		c.srcSubresource.aspectMask = s->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT;
		c.srcSubresource.layerCount = 1;
		c.dstSubresource = c.srcSubresource;
		c.dstSubresource.mipLevel = level;
		c.dstSubresource.baseArrayLayer = layer;
		c.extent.width = width;
		c.extent.height = height;
		c.extent.depth = 1;
		vkr_cmd_copy_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
		return 1;
	}
	memset(&b, 0, sizeof b);
	b.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	b.srcSubresource.layerCount = 1;
	b.dstSubresource = b.srcSubresource;
	b.dstSubresource.mipLevel = level;
	b.dstSubresource.baseArrayLayer = layer;
	b.srcOffsets[1].x = (int32_t)width;
	b.srcOffsets[1].y = (int32_t)height;
	b.srcOffsets[1].z = 1;
	b.dstOffsets[1] = b.srcOffsets[1];
	vkr_cmd_blit_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &b, VK_FILTER_NEAREST);
	return 1;
}

/* GPU-to-GPU subrect copy or filtered color blit from SRC to DST -> 1 if recorded, 0 to fall back */
static int vkp_fmt_int_class(VkFormat fmt)
{
	switch (fmt) {
	case VK_FORMAT_R8_UINT:
	case VK_FORMAT_R8G8_UINT:
	case VK_FORMAT_R8G8B8A8_UINT:
	case VK_FORMAT_B8G8R8A8_UINT:
	case VK_FORMAT_A2B10G10R10_UINT_PACK32:
	case VK_FORMAT_R16_UINT:
	case VK_FORMAT_R16G16_UINT:
	case VK_FORMAT_R16G16B16A16_UINT:
	case VK_FORMAT_R32_UINT:
	case VK_FORMAT_R32G32_UINT:
	case VK_FORMAT_R32G32B32A32_UINT:
		return 2;
	case VK_FORMAT_R8_SINT:
	case VK_FORMAT_R8G8_SINT:
	case VK_FORMAT_R8G8B8A8_SINT:
	case VK_FORMAT_B8G8R8A8_SINT:
	case VK_FORMAT_A2B10G10R10_SINT_PACK32:
	case VK_FORMAT_R16_SINT:
	case VK_FORMAT_R16G16_SINT:
	case VK_FORMAT_R16G16B16A16_SINT:
	case VK_FORMAT_R32_SINT:
	case VK_FORMAT_R32G32_SINT:
	case VK_FORMAT_R32G32B32A32_SINT:
		return 3;
	default:
		return 1;
	}
}

static void vkp_self_blit_barrier(uint32_t img_id, struct target *s)
{
	VkImageMemoryBarrier b;
	if (s->layout != VK_IMAGE_LAYOUT_GENERAL) {
		CTIL_N(host_vkp_image_use)(img_id, 4);
		flush_img_barriers(P.cb[P.slot]);
		return;
	}
	flush_img_barriers(P.cb[P.slot]);
	memset(&b, 0, sizeof b);
	b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
	b.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT |
			  VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT |
			  VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	b.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	b.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
	b.newLayout = VK_IMAGE_LAYOUT_GENERAL;
	b.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.image = s->image;
	b.subresourceRange.aspectMask = aspects(s->format);
	b.subresourceRange.levelCount = VK_REMAINING_MIP_LEVELS;
	b.subresourceRange.layerCount = VK_REMAINING_ARRAY_LAYERS;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT |
			VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, NULL, 0, NULL, 1, &b);
}

static void vkp_self_blit_post_barrier(struct target *s)
{
	VkImageMemoryBarrier b;
	VkPipelineStageFlags dst_stage = 0;
	memset(&b, 0, sizeof b);
	b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
	b.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	layout_sync_dst(VK_IMAGE_LAYOUT_GENERAL, s->format, &dst_stage, &b.dstAccessMask);
	b.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
	b.newLayout = VK_IMAGE_LAYOUT_GENERAL;
	b.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	b.image = s->image;
	b.subresourceRange.aspectMask = aspects(s->format);
	b.subresourceRange.levelCount = VK_REMAINING_MIP_LEVELS;
	b.subresourceRange.layerCount = VK_REMAINING_ARRAY_LAYERS;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, dst_stage, 0, 0, NULL, 0, NULL, 1, &b);
}

uint32_t CTIL_N(host_vkp_blit_image_rect)(uint32_t dst, uint32_t src, uint32_t dx, uint32_t dy, uint32_t dw, uint32_t dh,
	uint32_t sx, uint32_t sy, uint32_t sw, uint32_t sh, uint32_t dst_layer, uint32_t src_layer, uint8_t flags)
{
	struct target *s, *d;
	uint32_t slayers, dlayers;
	uint8_t linear = (flags & 1u) != 0u;
	uint8_t flip_h = (flags & 2u) != 0u;
	uint8_t flip_v = (flags & 4u) != 0u;
	int same_img;
	VkImageLayout src_lay, dst_lay;
	if (!P.open || !P.recording || src == 0 || src > P.nimg || !P.img[src - 1].image ||
	    dst == 0 || dst > P.nimg || !P.img[dst - 1].image ||
	    dw == 0 || dh == 0 || sw == 0 || sh == 0)
		return 0;
	s = &P.img[src - 1];
	d = &P.img[dst - 1];
	slayers = s->layers ? s->layers : 1u;
	dlayers = d->layers ? d->layers : 1u;
	if (s->depth != d->depth || src_layer >= slayers || dst_layer >= dlayers ||
	    sx > s->width || sw > s->width - sx || sy > s->height || sh > s->height - sy ||
	    dx > d->width || dw > d->width - dx || dy > d->height || dh > d->height - dy)
		return 0;
	same_img = (src == dst);
	if (same_img) {
		int overlap = (src_layer == dst_layer) &&
			(sx < dx + dw) && (dx < sx + sw) && (sy < dy + dh) && (dy < sy + sh);
		/* Also stage bilinear self-blits through tmp so the 2x2 VK_FILTER_LINEAR footprint
		   never reads adjacent destination texels on the same image. */
		if (overlap || linear) {
			uint32_t sfmt = s->format;
			uint32_t tmp = CTIL_N(host_vkp_image)(sw, sh, sfmt);
			uint32_t ok;
			if (!tmp)
				return 0;
			ok = CTIL_N(host_vkp_blit_image_rect)(tmp, src, 0, 0, sw, sh, sx, sy, sw, sh, 0, src_layer, 0);
			if (ok)
				ok = CTIL_N(host_vkp_blit_image_rect)(dst, tmp, dx, dy, dw, dh, 0, 0, sw, sh, dst_layer,
					0, flags);
			CTIL_N(host_vkp_image_free)(tmp);
			return ok;
		}
	}
	src_lay = same_img ? VK_IMAGE_LAYOUT_GENERAL : VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	dst_lay = same_img ? VK_IMAGE_LAYOUT_GENERAL : VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
	if (s->depth) {
		VkImageAspectFlags aspect;
		if (s->format != d->format || linear != 0)
			return 0;
		aspect = VK_IMAGE_ASPECT_DEPTH_BIT | (has_stencil(s->format) ? VK_IMAGE_ASPECT_STENCIL_BIT : 0u);
		if (dw == sw && dh == sh && !flip_h && !flip_v) {
			VkImageCopy c;
			if (same_img) {
				vkp_self_blit_barrier(src, s);
			} else {
				if (d->layout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)
					barrier(P.cb[P.slot], d->image, d->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
						VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
				CTIL_N(host_vkp_image_use)(src, 2);
				CTIL_N(host_vkp_image_use)(dst, 3);
				flush_img_barriers(P.cb[P.slot]);
			}
			memset(&c, 0, sizeof c);
			c.srcSubresource.aspectMask = aspect;
			c.srcSubresource.baseArrayLayer = src_layer;
			c.srcSubresource.layerCount = 1;
			c.srcOffset.x = (int32_t)sx;
			c.srcOffset.y = (int32_t)sy;
			c.dstSubresource.aspectMask = aspect;
			c.dstSubresource.baseArrayLayer = dst_layer;
			c.dstSubresource.layerCount = 1;
			c.dstOffset.x = (int32_t)dx;
			c.dstOffset.y = (int32_t)dy;
			c.extent.width = dw;
			c.extent.height = dh;
			c.extent.depth = 1;
			vkr_cmd_copy_image(P.cb[P.slot], s->image, src_lay, d->image, dst_lay, 1, &c);
			if (same_img)
				vkp_self_blit_post_barrier(s);
			return 1;
		}
		{
			VkFormatProperties sp;
			VkImageBlit b;
			vkGetPhysicalDeviceFormatProperties(P.pd, s->format, &sp);
			if (!(sp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_SRC_BIT) ||
			    !(sp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_DST_BIT))
				return 0;
			if (same_img) {
				vkp_self_blit_barrier(src, s);
			} else {
				if (d->layout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)
					barrier(P.cb[P.slot], d->image, d->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
						VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
				CTIL_N(host_vkp_image_use)(src, 2);
				CTIL_N(host_vkp_image_use)(dst, 3);
				flush_img_barriers(P.cb[P.slot]);
			}
			memset(&b, 0, sizeof b);
			b.srcSubresource.aspectMask = aspect;
			b.srcSubresource.baseArrayLayer = src_layer;
			b.srcSubresource.layerCount = 1;
			b.srcOffsets[0].x = (int32_t)(flip_h ? (sx + sw) : sx);
			b.srcOffsets[0].y = (int32_t)(flip_v ? (sy + sh) : sy);
			b.srcOffsets[1].x = (int32_t)(flip_h ? sx : (sx + sw));
			b.srcOffsets[1].y = (int32_t)(flip_v ? sy : (sy + sh));
			b.srcOffsets[1].z = 1;
			b.dstSubresource.aspectMask = aspect;
			b.dstSubresource.baseArrayLayer = dst_layer;
			b.dstSubresource.layerCount = 1;
			b.dstOffsets[0].x = (int32_t)dx;
			b.dstOffsets[0].y = (int32_t)dy;
			b.dstOffsets[1].x = (int32_t)(dx + dw);
			b.dstOffsets[1].y = (int32_t)(dy + dh);
			b.dstOffsets[1].z = 1;
			vkr_cmd_blit_image(P.cb[P.slot], s->image, src_lay, d->image, dst_lay, 1, &b, VK_FILTER_NEAREST);
			if (same_img)
				vkp_self_blit_post_barrier(s);
			return 1;
		}
	}
	if (s->format == d->format && dw == sw && dh == sh && !linear && !flip_h && !flip_v) {
		VkImageCopy c;
		if (same_img) {
			vkp_self_blit_barrier(src, s);
		} else {
			if (d->layout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)
				barrier(P.cb[P.slot], d->image, d->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
					VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			CTIL_N(host_vkp_image_use)(src, 2);
			CTIL_N(host_vkp_image_use)(dst, 3);
			flush_img_barriers(P.cb[P.slot]);
		}
		memset(&c, 0, sizeof c);
		c.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		c.srcSubresource.baseArrayLayer = src_layer;
		c.srcSubresource.layerCount = 1;
		c.srcOffset.x = (int32_t)sx;
		c.srcOffset.y = (int32_t)sy;
		c.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		c.dstSubresource.baseArrayLayer = dst_layer;
		c.dstSubresource.layerCount = 1;
		c.dstOffset.x = (int32_t)dx;
		c.dstOffset.y = (int32_t)dy;
		c.extent.width = dw;
		c.extent.height = dh;
		c.extent.depth = 1;
		vkr_cmd_copy_image(P.cb[P.slot], s->image, src_lay, d->image, dst_lay, 1, &c);
		if (same_img)
			vkp_self_blit_post_barrier(s);
		return 1;
	}
	{
		VkFormatProperties sp, dp;
		VkImageBlit b;
		int scls = vkp_fmt_int_class(s->format), dcls = vkp_fmt_int_class(d->format);
		if (scls != dcls || (linear && scls != 1))
			return 0;
		vkGetPhysicalDeviceFormatProperties(P.pd, s->format, &sp);
		vkGetPhysicalDeviceFormatProperties(P.pd, d->format, &dp);
		if (!(sp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_SRC_BIT) ||
		    !(dp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_DST_BIT) ||
		    (linear && !(sp.optimalTilingFeatures & VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT)))
			return 0;
		if (same_img) {
			vkp_self_blit_barrier(src, s);
		} else {
			if (d->layout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL)
				barrier(P.cb[P.slot], d->image, d->format, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
					VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
			CTIL_N(host_vkp_image_use)(src, 2);
			CTIL_N(host_vkp_image_use)(dst, 3);
			flush_img_barriers(P.cb[P.slot]);
		}
		memset(&b, 0, sizeof b);
		b.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		b.srcSubresource.baseArrayLayer = src_layer;
		b.srcSubresource.layerCount = 1;
		b.srcOffsets[0].x = (int32_t)(flip_h ? (sx + sw) : sx);
		b.srcOffsets[0].y = (int32_t)(flip_v ? (sy + sh) : sy);
		b.srcOffsets[1].x = (int32_t)(flip_h ? sx : (sx + sw));
		b.srcOffsets[1].y = (int32_t)(flip_v ? sy : (sy + sh));
		b.srcOffsets[1].z = 1;
		b.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		b.dstSubresource.baseArrayLayer = dst_layer;
		b.dstSubresource.layerCount = 1;
		b.dstOffsets[0].x = (int32_t)dx;
		b.dstOffsets[0].y = (int32_t)dy;
		b.dstOffsets[1].x = (int32_t)(dx + dw);
		b.dstOffsets[1].y = (int32_t)(dy + dh);
		b.dstOffsets[1].z = 1;
		vkr_cmd_blit_image(P.cb[P.slot], s->image, src_lay, d->image, dst_lay, 1, &b,
			linear ? VK_FILTER_LINEAR : VK_FILTER_NEAREST);
		if (same_img)
			vkp_self_blit_post_barrier(s);
		return 1;
	}
}

/* GPU-to-GPU copy of WIDTH x HEIGHT texels of level 0, layer 0 from SRC into level 0, layer DST_SLICE of DST -> 1 if recorded */
uint32_t CTIL_N(host_vkp_copy_image_slice)(uint32_t dst, uint32_t dst_slice, uint32_t src, uint32_t width, uint32_t height)
{
	struct target *s, *d;
	VkImageCopy c;
	VkImageAspectFlags aspect;
	if (!P.open || !P.recording || src == 0 || src > P.nimg || !P.img[src - 1].image ||
	    dst == 0 || dst > P.nimg || !P.img[dst - 1].image || src == dst || width == 0 || height == 0)
		return 0;
	s = &P.img[src - 1];
	d = &P.img[dst - 1];
	if (dst_slice >= (d->layers ? d->layers : 1u) ||
	    width > s->width || height > s->height || width > d->width || height > d->height ||
	    s->depth != d->depth || s->format != d->format)
		return 0;
	CTIL_N(host_vkp_image_use)(src, 2);
	CTIL_N(host_vkp_image_use)(dst, 3);
	flush_img_barriers(P.cb[P.slot]);
	aspect = s->depth ? ((s->format == VK_FORMAT_D24_UNORM_S8_UINT ||
			      s->format == VK_FORMAT_D32_SFLOAT_S8_UINT ||
			      s->format == VK_FORMAT_D16_UNORM_S8_UINT)
				     ? (VK_IMAGE_ASPECT_DEPTH_BIT | VK_IMAGE_ASPECT_STENCIL_BIT)
				     : VK_IMAGE_ASPECT_DEPTH_BIT)
			  : VK_IMAGE_ASPECT_COLOR_BIT;
	memset(&c, 0, sizeof c);
	c.srcSubresource.aspectMask = aspect;
	c.srcSubresource.baseArrayLayer = 0;
	c.srcSubresource.layerCount = 1;
	c.dstSubresource.aspectMask = aspect;
	c.dstSubresource.baseArrayLayer = dst_slice;
	c.dstSubresource.layerCount = 1;
	c.extent.width = width;
	c.extent.height = height;
	c.extent.depth = 1;
	vkr_cmd_copy_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
	return 1;
}

static int vkp_block_fmt_info(uint32_t fmt, uint32_t *bw, uint32_t *bh, uint32_t *bpb)
{
	switch (fmt) {
	case 131u: case 132u: case 133u: case 134u: /* BC1_RGB/RGBA UNORM/SRGB */
	case 139u: case 140u:                       /* BC4 UNORM/SNORM */
	case 147u: case 148u: case 149u: case 150u: /* ETC2_R8G8B8 / A1 */
	case 153u: case 154u:                       /* EAC_R11 */
		*bw = 4u; *bh = 4u; *bpb = 8u; return 1;
	case 135u: case 136u: case 137u: case 138u: /* BC2, BC3 */
	case 141u: case 142u: case 143u: case 144u: /* BC5, BC6H */
	case 145u: case 146u:                       /* BC7 */
	case 151u: case 152u: case 155u: case 156u: /* ETC2_RGBA8, EAC_R11G11 */
	case 157u: case 158u:                       /* ASTC_4x4 */
		*bw = 4u; *bh = 4u; *bpb = 16u; return 1;
	case 159u: case 160u: *bw = 5u; *bh = 4u; *bpb = 16u; return 1;
	case 161u: case 162u: *bw = 5u; *bh = 5u; *bpb = 16u; return 1;
	case 163u: case 164u: *bw = 6u; *bh = 5u; *bpb = 16u; return 1;
	case 165u: case 166u: *bw = 6u; *bh = 6u; *bpb = 16u; return 1;
	case 167u: case 168u: *bw = 8u; *bh = 5u; *bpb = 16u; return 1;
	case 169u: case 170u: *bw = 8u; *bh = 6u; *bpb = 16u; return 1;
	case 171u: case 172u: *bw = 8u; *bh = 8u; *bpb = 16u; return 1;
	case 173u: case 174u: *bw = 10u; *bh = 5u; *bpb = 16u; return 1;
	case 175u: case 176u: *bw = 10u; *bh = 6u; *bpb = 16u; return 1;
	case 177u: case 178u: *bw = 10u; *bh = 8u; *bpb = 16u; return 1;
	case 179u: case 180u: *bw = 10u; *bh = 10u; *bpb = 16u; return 1;
	case 181u: case 182u: *bw = 12u; *bh = 10u; *bpb = 16u; return 1;
	case 183u: case 184u: *bw = 12u; *bh = 12u; *bpb = 16u; return 1;
	default:
		return 0;
	}
}

static uint32_t vkp_uncomp_bpp(uint32_t fmt)
{
	/* Uncompressed Vulkan color formats only (depth/stencil 124..130 and compressed 131+ return 0). */
	if (fmt >= 9u && fmt <= 15u) return 1u;             /* R8 UNORM..SRGB */
	if ((fmt >= 2u && fmt <= 8u) ||                     /* R4G4B4A4/B4G4R4A4/R5G6B5/B5G6R5/R5G5B5A1 */
	    (fmt >= 16u && fmt <= 22u) ||                   /* R8G8 UNORM..SRGB */
	    (fmt >= 70u && fmt <= 76u))                     /* R16 UNORM..SFLOAT */
		return 2u;
	if ((fmt >= 37u && fmt <= 69u) ||                   /* R8G8B8A8/B8G8R8A8/A8B8G8R8/A2R10G10B10/A2B10G10R10 */
	    (fmt >= 77u && fmt <= 83u) ||                   /* R16G16 UNORM..SFLOAT */
	    (fmt >= 98u && fmt <= 100u) ||                  /* R32 UINT/SINT/SFLOAT */
	    fmt == 122u || fmt == 123u)                     /* B10G11R11_UFLOAT / E5B9G9R9_UFLOAT */
		return 4u;
	if ((fmt >= 91u && fmt <= 97u) ||                   /* R16G16B16A16 UNORM..SFLOAT */
	    (fmt >= 101u && fmt <= 103u))                   /* R32G32 UINT/SINT/SFLOAT */
		return 8u;
	if (fmt >= 107u && fmt <= 109u)                     /* R32G32B32A32 UINT/SINT/SFLOAT */
		return 16u;
	return 0u;
}

uint32_t CTIL_N(host_vkp_image_geom)(uint32_t image, uint32_t *out)
{
	struct target *t;
	if (!P.open || !out || image == 0u || image > P.nimg || !P.img[image - 1u].image)
		return 0u;
	t = &P.img[image - 1u];
	out[0] = t->width;
	out[1] = t->height;
	out[2] = t->extent ? t->extent : 1u;
	out[3] = t->layers ? t->layers : 1u;
	out[4] = t->levels ? t->levels : 1u;
	out[5] = t->format;
	out[6] = t->flags & 7u;
	return 1u;
}

uint32_t CTIL_N(host_vkp_copy_image_all)(uint32_t dst, uint32_t src)
{
	struct target *s, *d;
	uint32_t sd, dd, slayers, dlayers, slevels, dlevels, lv;
	VkImageAspectFlags aspect;
	VkImageLayout prev_src;
	VkImageCopy regions[16];
	uint32_t nreg = 0u;
	if (!P.open || src == 0u || src > P.nimg || !P.img[src - 1u].image ||
	    dst == 0u || dst > P.nimg || !P.img[dst - 1u].image || src == dst)
		return 0u;
	s = &P.img[src - 1u];
	d = &P.img[dst - 1u];
	sd = s->extent ? s->extent : 1u;
	dd = d->extent ? d->extent : 1u;
	slayers = s->layers ? s->layers : 1u;
	dlayers = d->layers ? d->layers : 1u;
	slevels = s->levels ? s->levels : 1u;
	dlevels = d->levels ? d->levels : 1u;
	if (s->width != d->width || s->height != d->height || sd != dd || slayers != dlayers ||
	    slevels != dlevels || s->depth != d->depth || s->format != d->format || (s->flags & 3u) != (d->flags & 3u))
		return 0u;
	if (!P.recording)
		CTIL_N(host_vkp_frame_begin)();
	if (!P.recording)
		return 0u;
	prev_src = s->layout;
	CTIL_N(host_vkp_image_use)(src, 2u);
	CTIL_N(host_vkp_image_use)(dst, 3u);
	flush_img_barriers(P.cb[P.slot]);
	aspect = s->depth ? ((s->format == VK_FORMAT_D24_UNORM_S8_UINT ||
			      s->format == VK_FORMAT_D32_SFLOAT_S8_UINT ||
			      s->format == VK_FORMAT_D16_UNORM_S8_UINT)
				     ? (VK_IMAGE_ASPECT_DEPTH_BIT | VK_IMAGE_ASPECT_STENCIL_BIT)
				     : VK_IMAGE_ASPECT_DEPTH_BIT)
			  : VK_IMAGE_ASPECT_COLOR_BIT;
	for (lv = 0u; lv < slevels; lv++) {
		VkImageCopy *c = &regions[nreg++];
		uint32_t mw = s->width >> lv;
		uint32_t mh = s->height >> lv;
		uint32_t md = sd >> lv;
		memset(c, 0, sizeof *c);
		c->srcSubresource.aspectMask = aspect;
		c->srcSubresource.mipLevel = lv;
		c->srcSubresource.baseArrayLayer = 0u;
		c->srcSubresource.layerCount = slayers;
		c->dstSubresource.aspectMask = aspect;
		c->dstSubresource.mipLevel = lv;
		c->dstSubresource.baseArrayLayer = 0u;
		c->dstSubresource.layerCount = slayers;
		c->extent.width = mw ? mw : 1u;
		c->extent.height = mh ? mh : 1u;
		c->extent.depth = md ? md : 1u;
		if (nreg == 16u || lv + 1u == slevels) {
			vkr_cmd_copy_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
				VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, nreg, regions);
			nreg = 0u;
		}
	}
	CTIL_N(host_vkp_image_use)(dst, 1u);
	if (prev_src == VK_IMAGE_LAYOUT_UNDEFINED || prev_src == VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL ||
	    prev_src == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL) {
		CTIL_N(host_vkp_image_use)(src, 1u);
	} else if (prev_src != s->layout) {
		barrier(P.cb[P.slot], s->image, s->format, s->layout, prev_src);
		s->layout = prev_src;
	}
	flush_img_barriers(P.cb[P.slot]);
	return 1u;
}

uint32_t CTIL_N(host_vkp_copy_image_mip)(uint32_t dst, uint32_t dst_level, uint32_t src, uint32_t width, uint32_t height)
{
	struct target *s, *d;
	VkImageCopy c;
	VkImageAspectFlags aspect;
	uint32_t lv = dst_level & 0xFFu;
	uint32_t ly = dst_level >> 8u;
	uint32_t dw, dh, dbw = 0u, dbh = 0u, dbpb = 0u;
	if (!P.open || !P.recording || src == 0 || src > P.nimg || !P.img[src - 1].image ||
	    dst == 0 || dst > P.nimg || !P.img[dst - 1].image || src == dst || width == 0 || height == 0)
		return 0;
	s = &P.img[src - 1];
	d = &P.img[dst - 1];
	if (lv >= (d->levels ? d->levels : 1u) || width > s->width || height > s->height)
		return 0;
	dw = d->width >> lv;
	if (!dw)
		dw = 1u;
	dh = d->height >> lv;
	if (!dh)
		dh = 1u;
	if (d->extent > 1u && !s->depth && !d->depth &&
	    vkp_block_fmt_info(d->format, &dbw, &dbh, &dbpb) &&
	    vkp_uncomp_bpp(s->format) == dbpb) {
		uint32_t dd = d->extent >> lv ? (d->extent >> lv) : 1u;
		uint32_t blk_w = (dw + dbw - 1u) / dbw;
		uint32_t blk_h = (dh + dbh - 1u) / dbh;
		uint64_t need = (uint64_t)width * (uint64_t)height * (uint64_t)dbpb;
		VkImageLayout prev_s = s->layout;
		VkBufferImageCopy bic_s, bic_d;
		VkBufferMemoryBarrier bb;
		if (ly >= dd || width > blk_w || height > blk_h)
			return 0;
		if (!P.depth_copy_buf) {
			uint32_t cap = (uint32_t)vkp_less(P.cap.writeback, P.cap.chunk);
			if (cap == 0 ||
			    make_buffer_in(cap, VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
				    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &P.depth_copy_buf, &P.depth_copy_mem, NULL, NULL) != 0)
				return 0;
			P.depth_copy_size = cap;
		}
		if (need == 0 || need > (uint64_t)P.depth_copy_size)
			return 0;
		CTIL_N(host_vkp_image_use)(src, 2);
		CTIL_N(host_vkp_image_use)(dst, 3);
		flush_img_barriers(P.cb[P.slot]);
		memset(&bic_s, 0, sizeof bic_s);
		bic_s.bufferOffset = 0;
		bic_s.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bic_s.imageSubresource.mipLevel = 0;
		bic_s.imageSubresource.baseArrayLayer = 0;
		bic_s.imageSubresource.layerCount = 1;
		bic_s.imageExtent.width = width;
		bic_s.imageExtent.height = height;
		bic_s.imageExtent.depth = 1;
		vkr_cmd_copy_image_to_buffer(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
			P.depth_copy_buf, 1, &bic_s);
		memset(&bb, 0, sizeof bb);
		bb.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
		bb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		bb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
		bb.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bb.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bb.buffer = P.depth_copy_buf;
		bb.offset = 0;
		bb.size = need;
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 0, NULL, 1, &bb, 0, NULL);
		memset(&bic_d, 0, sizeof bic_d);
		bic_d.bufferOffset = 0;
		bic_d.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bic_d.imageSubresource.mipLevel = lv;
		bic_d.imageSubresource.baseArrayLayer = 0;
		bic_d.imageSubresource.layerCount = 1;
		bic_d.imageOffset.z = (int32_t)ly;
		bic_d.imageExtent.width = (width * dbw < dw) ? (width * dbw) : dw;
		bic_d.imageExtent.height = (height * dbh < dh) ? (height * dbh) : dh;
		bic_d.imageExtent.depth = 1;
		vkr_cmd_copy_buffer_to_image(P.cb[P.slot], P.depth_copy_buf, d->image,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &bic_d);
		bb.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
		bb.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 0, NULL, 1, &bb, 0, NULL);
		if (prev_s != VK_IMAGE_LAYOUT_UNDEFINED && prev_s != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL) {
			barrier(P.cb[P.slot], s->image, s->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, prev_s);
			s->layout = prev_s;
		}
		return 1;
	}
	if (d->extent > 1u && !s->depth && !d->depth) {
		uint32_t dd = (d->extent >> lv) ? (d->extent >> lv) : 1u;
		uint32_t sbpp = vkp_uncomp_bpp(s->format);
		uint32_t dbpp = vkp_uncomp_bpp(d->format);
		VkImageLayout prev_s = s->layout;
		if (ly >= dd || width > dw || height > dh || sbpp == 0u || sbpp != dbpp)
			return 0;
		CTIL_N(host_vkp_image_use)(src, 2);
		CTIL_N(host_vkp_image_use)(dst, 3);
		flush_img_barriers(P.cb[P.slot]);
		memset(&c, 0, sizeof c);
		c.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		c.srcSubresource.mipLevel = 0;
		c.srcSubresource.baseArrayLayer = 0;
		c.srcSubresource.layerCount = 1;
		c.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		c.dstSubresource.mipLevel = lv;
		c.dstSubresource.baseArrayLayer = 0;
		c.dstSubresource.layerCount = 1;
		c.dstOffset.z = (int32_t)ly;
		c.extent.width = width;
		c.extent.height = height;
		c.extent.depth = 1;
		vkr_cmd_copy_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
		if (prev_s != VK_IMAGE_LAYOUT_UNDEFINED && prev_s != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL) {
			barrier(P.cb[P.slot], s->image, s->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, prev_s);
			s->layout = prev_s;
		}
		return 1;
	}
	if (ly >= (d->layers ? d->layers : 1u) || width > dw || height > dh)
		return 0;
	if (s->depth && !d->depth &&
	    ((s->format == VK_FORMAT_D16_UNORM && d->format == VK_FORMAT_R16_UNORM) ||
	     (s->format == VK_FORMAT_D32_SFLOAT && d->format == VK_FORMAT_R32_SFLOAT))) {
		uint32_t bpp = s->format == VK_FORMAT_D16_UNORM ? 2u : 4u;
		uint64_t need = (uint64_t)width * (uint64_t)height * (uint64_t)bpp;
		VkImageLayout prev_s = s->layout;
		VkBufferImageCopy bic_s, bic_d;
		VkBufferMemoryBarrier bb;
		if (!P.depth_copy_buf) {
			uint32_t cap = (uint32_t)vkp_less(P.cap.writeback, P.cap.chunk);
			if (cap == 0 ||
			    make_buffer_in(cap, VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
				    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &P.depth_copy_buf, &P.depth_copy_mem, NULL, NULL) != 0)
				return 0;
			P.depth_copy_size = cap;
		}
		if (need == 0 || need > (uint64_t)P.depth_copy_size)
			return 0;
		CTIL_N(host_vkp_image_use)(src, 2);
		CTIL_N(host_vkp_image_use)(dst, 3);
		flush_img_barriers(P.cb[P.slot]);
		memset(&bic_s, 0, sizeof bic_s);
		bic_s.bufferOffset = 0;
		bic_s.imageSubresource.aspectMask = VK_IMAGE_ASPECT_DEPTH_BIT;
		bic_s.imageSubresource.mipLevel = 0;
		bic_s.imageSubresource.baseArrayLayer = 0;
		bic_s.imageSubresource.layerCount = 1;
		bic_s.imageExtent.width = width;
		bic_s.imageExtent.height = height;
		bic_s.imageExtent.depth = 1;
		vkr_cmd_copy_image_to_buffer(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
			P.depth_copy_buf, 1, &bic_s);
		memset(&bb, 0, sizeof bb);
		bb.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
		bb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		bb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
		bb.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bb.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bb.buffer = P.depth_copy_buf;
		bb.offset = 0;
		bb.size = need;
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 0, NULL, 1, &bb, 0, NULL);
		memset(&bic_d, 0, sizeof bic_d);
		bic_d.bufferOffset = 0;
		bic_d.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bic_d.imageSubresource.mipLevel = lv;
		bic_d.imageSubresource.baseArrayLayer = ly;
		bic_d.imageSubresource.layerCount = 1;
		bic_d.imageExtent.width = width;
		bic_d.imageExtent.height = height;
		bic_d.imageExtent.depth = 1;
		vkr_cmd_copy_buffer_to_image(P.cb[P.slot], P.depth_copy_buf, d->image,
			VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &bic_d);
		bb.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
		bb.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 0, NULL, 1, &bb, 0, NULL);
		if (prev_s != VK_IMAGE_LAYOUT_UNDEFINED && prev_s != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL) {
			barrier(P.cb[P.slot], s->image, s->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, prev_s);
			s->layout = prev_s;
		}
		return 1;
	}
	if (s->depth != d->depth || s->format != d->format)
		return 0;
	CTIL_N(host_vkp_image_use)(src, 2);
	CTIL_N(host_vkp_image_use)(dst, 3);
	flush_img_barriers(P.cb[P.slot]);
	aspect = s->depth ? ((s->format == VK_FORMAT_D24_UNORM_S8_UINT ||
			      s->format == VK_FORMAT_D32_SFLOAT_S8_UINT ||
			      s->format == VK_FORMAT_D16_UNORM_S8_UINT)
				     ? (VK_IMAGE_ASPECT_DEPTH_BIT | VK_IMAGE_ASPECT_STENCIL_BIT)
				     : VK_IMAGE_ASPECT_DEPTH_BIT)
			  : VK_IMAGE_ASPECT_COLOR_BIT;
	memset(&c, 0, sizeof c);
	c.srcSubresource.aspectMask = aspect;
	c.srcSubresource.mipLevel = 0;
	c.srcSubresource.baseArrayLayer = 0;
	c.srcSubresource.layerCount = 1;
	c.dstSubresource.aspectMask = aspect;
	c.dstSubresource.mipLevel = lv;
	c.dstSubresource.baseArrayLayer = ly;
	c.dstSubresource.layerCount = 1;
	c.extent.width = width;
	c.extent.height = height;
	c.extent.depth = 1;
	vkr_cmd_copy_image(P.cb[P.slot], s->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, d->image,
		VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &c);
	return 1;
}

/* record a copy of WIDTH x HEIGHT texels of level 0, layer 0 of IMAGE (ASPECT 0 = default depth/color,
   else VkImageAspectFlags) to the write-back buffer at OFFSET -> 0, or -1 when it does not fit */
int32_t CTIL_N(host_vkp_read_image_aspect)(uint32_t image, uint32_t width, uint32_t height, uint32_t offset,
	uint32_t texel_bytes, uint32_t aspect)
{
	return CTIL_N(host_vkp_read_image_rect)(image, 0, 0, width, height, offset, texel_bytes, aspect);
}

int32_t CTIL_N(host_vkp_read_image)(uint32_t image, uint32_t width, uint32_t height, uint32_t offset,
	uint32_t texel_bytes)
{
	return CTIL_N(host_vkp_read_image_aspect)(image, width, height, offset, texel_bytes, 0);
}

void CTIL_N(host_vkp_wait)(void)
{
	uint32_t s;
	if (!P.open)
		return;
	(void)async_rec_drain(&P.rec_q);
	while ((s = gpu_slot_oldest(&P.sr, P.submitted, FRAMES_IN_FLIGHT)) < FRAMES_IN_FLIGHT)
		vkp_retire_submitted_slot(s);
	if (!P.recording) {
		drain_all_retire();
		gpu_defer_drain_all(&P.defer_ring, vkp_defer_free_cb, NULL);
	}
}

void CTIL_N(host_vkp_wait_last)(void)
{
	uint32_t s = P.last_submit_slot;
	if (!P.open || s >= FRAMES_IN_FLIGHT || !gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT))
		return;
	if (P.submitted[s])
		vkp_retire_submitted_slot(s);
	else if (P.slot_submit_seq[s] > 0)
		vkp_wait_slot_submit(s);
}

uint64_t CTIL_N(host_vkp_timeline_submitted)(void)
{
	return P.open ? P.tl.next_ticket : 0u;
}

uint64_t CTIL_N(host_vkp_timeline_completed)(void)
{
	uint32_t s;
	if (!P.open)
		return 0u;
	if (P.has_timeline && P.timeline_sem) {
		uint64_t done = 0;
		if (vkGetSemaphoreCounterValue(P.dev, P.timeline_sem, &done) == VK_SUCCESS)
			gpu_timeline_note_completed(&P.tl, done);
	} else {
		for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
			if (P.submitted[s] && P.slot_submit_seq[s] == 0 && P.fence[s] &&
			    vkGetFenceStatus(P.dev, P.fence[s]) == VK_SUCCESS)
				gpu_timeline_note_completed(&P.tl, P.slot_ticket[s]);
		}
	}
	return gpu_timeline_completed(&P.tl);
}

void CTIL_N(host_vkp_wait_timeline)(uint64_t ticket)
{
	uint32_t s;
	int submit_failed = 0;
	if (!P.open || ticket == 0)
		return;
	if (gpu_timeline_is_done(&P.tl, ticket))
		return;
	for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
		if (P.slot_submit_seq[s] > 0 && P.slot_ticket[s] > 0 && P.slot_ticket[s] <= ticket) {
			if (!vkp_wait_slot_submit(s)) {
				P.slot_ticket[s] = 0;
				submit_failed = 1;
			}
		}
	}
	if (submit_failed)
		return;
	if (P.has_timeline && P.timeline_sem) {
		uint64_t done = 0;
		if (vkGetSemaphoreCounterValue(P.dev, P.timeline_sem, &done) == VK_SUCCESS)
			gpu_timeline_note_completed(&P.tl, done);
		if (!gpu_timeline_is_done(&P.tl, ticket)) {
			VkSemaphoreWaitInfo wi;
			memset(&wi, 0, sizeof wi);
			wi.sType = VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO;
			wi.semaphoreCount = 1;
			wi.pSemaphores = &P.timeline_sem;
			wi.pValues = &ticket;
			if (vkWaitSemaphores(P.dev, &wi, UINT64_MAX) == VK_SUCCESS)
				gpu_timeline_note_wait(&P.tl, ticket);
		}
	} else {
		for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
			if (P.submitted[s] && P.slot_ticket[s] > 0 && P.slot_ticket[s] <= ticket)
				vkp_retire_submitted_slot(s);
		}
	}
}

/* BYTES of the write-back buffer at OFFSET into guest memory at EA, every SWAP bytes reversed */
void CTIL_N(host_vkp_get_guest)(uint32_t ea, uint32_t offset, uint32_t bytes, uint32_t swap)
{
	uint8_t *dst;
	const uint8_t *src;
	if ((uint64_t)offset + bytes > WRITEBACK_SIZE || (uint64_t)ea + bytes > 0x100000000ull)
		return;
	dst = CTIL_N(mem_span)(ea, bytes);
	src = P.wb_ptr + offset;
	if (__builtin_expect(dst != NULL, 1)) {
		swap_copy(dst, src, bytes, swap);
		return;
	}
	if (swap <= 1) {
		CTIL_N(mem_copy_to)(ea, src, bytes);
		return;
	}
	if (swap <= 4096) {
		uint8_t buf[4096];
		uint32_t step = (4096u / swap) * swap;
		while (bytes >= swap) {
			uint32_t n = bytes < step ? (bytes / swap) * swap : step;
			swap_copy(buf, src, n, swap);
			CTIL_N(mem_copy_to)(ea, buf, n);
			src += n;
			ea += n;
			bytes -= n;
		}
		return;
	}
	{
		uint8_t *tmp = malloc(bytes);
		if (!tmp)
			return;
		swap_copy(tmp, src, bytes, swap);
		CTIL_N(mem_copy_to)(ea, tmp, bytes);
		free(tmp);
	}
}

/* HEIGHT packed rows of ROW_BYTES from the write-back buffer at OFFSET into guest memory at EA with
   stride DST_PITCH, every SWAP bytes reversed, in one call */
void CTIL_N(host_vkp_get_guest_rect)(uint32_t ea, uint32_t offset, uint32_t row_bytes, uint32_t height,
	uint32_t dst_pitch, uint32_t swap)
{
	uint32_t y;
	uint64_t total_src, total_dst;
	uint8_t *dst_span;
	if (!P.wb_ptr || row_bytes == 0 || height == 0)
		return;
	if (dst_pitch < row_bytes)
		dst_pitch = row_bytes;
	total_src = (uint64_t)offset + (uint64_t)row_bytes * height;
	total_dst = (uint64_t)ea + (uint64_t)(height - 1u) * dst_pitch + row_bytes;
	if (total_src > WRITEBACK_SIZE || total_dst > 0x100000000ull)
		return;
	dst_span = CTIL_N(mem_span)(ea, (uint32_t)(total_dst - ea));
	if (__builtin_expect(dst_span != NULL, 1)) {
		const uint8_t *src = P.wb_ptr + offset;
		if (dst_pitch == row_bytes) {
			swap_copy(dst_span, src, row_bytes * height, swap);
			return;
		}
		for (y = 0; y < height; y++)
			swap_copy(dst_span + (size_t)y * dst_pitch, src + (size_t)y * row_bytes, row_bytes, swap);
		return;
	}
	for (y = 0; y < height; y++)
		CTIL_N(host_vkp_get_guest)((uint32_t)(ea + (uint64_t)y * dst_pitch), offset + y * row_bytes, row_bytes,
					   swap);
}

/* bytes X to X_END of rows Y to Y_END of a tile of 256 bytes by 64 rows, in the write-back buffer ROW_BYTES apart from
   OFFSET on, into the 16 KiB of guest memory that EA lies in: unit K of 32 bytes of row R goes to EA ^ PLACES[8 R + K],
   every SWAP bytes reversed */
void CTIL_N(host_vkp_get_guest_units)(uint32_t ea, uint32_t offset, uint32_t row_bytes, const uint16_t *places,
	uint32_t x, uint32_t x_end, uint32_t y, uint32_t y_end, uint32_t swap)
{
	const uint32_t tile = 16384, first = ea & (tile - 1);
	uint8_t *dst;
	if (!P.wb_ptr || x >= x_end || x_end > 256 || y >= y_end || y_end > 64 ||
	    offset + (uint64_t)(y_end - y - 1) * row_bytes + (x_end - x) > WRITEBACK_SIZE)
		return;
	dst = CTIL_N(mem_span)(ea - first, tile);
	for (; y < y_end; y++, offset += row_bytes) {
		uint32_t k, n;
		for (k = x; k < x_end; k += n) {
			const uint32_t to = ((first ^ places[y * 8 + k / 32]) & (tile - 1)) + k % 32;
			n = 32 - k % 32 < x_end - k ? 32 - k % 32 : x_end - k;
			if (__builtin_expect(dst == NULL, 0))
				CTIL_N(host_vkp_get_guest)(ea - first + to, offset + k - x, n, swap);
			else if (n == 32)
				swap_copy(dst + to, P.wb_ptr + offset + k - x, 32, swap);
			else
				swap_copy(dst + to, P.wb_ptr + offset + k - x, n, swap);
		}
	}
}

/* materialize any deferred surface write-back on demand (pixel/dump/free) without stalling regular frames */
static void materialize_lazy_writeback(void)
{
	struct target *t;
	VkCommandBuffer cb;
	VkBufferImageCopy c;
	VkImageLayout was;
	uint32_t image, width, height, texel_bytes, ea, dst_pitch, swap;
	if (!P.open || !P.lazy_wb.valid)
		return;
	image = P.lazy_wb.image;
	width = P.lazy_wb.width;
	height = P.lazy_wb.height;
	texel_bytes = P.lazy_wb.texel_bytes;
	ea = P.lazy_wb.ea;
	dst_pitch = P.lazy_wb.dst_pitch;
	swap = P.lazy_wb.swap;
	P.lazy_wb.valid = 0;
	if (image == 0 || image > P.nimg || !P.img[image - 1].image || width == 0 || height == 0 ||
	    (uint64_t)width * height * texel_bytes > WRITEBACK_SIZE)
		return;
	settle();
	t = &P.img[image - 1];
	was = t->layout;
	cb = one_shot_begin();
	if (!cb)
		return;
	if (was != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, t->image, t->format, was, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
	memset(&c, 0, sizeof c);
	c.bufferOffset = 0;
	c.imageSubresource.aspectMask = t->depth ? VK_IMAGE_ASPECT_DEPTH_BIT : VK_IMAGE_ASPECT_COLOR_BIT;
	c.imageSubresource.layerCount = 1;
	c.imageExtent.width = width;
	c.imageExtent.height = height;
	c.imageExtent.depth = 1;
	vkr_cmd_copy_image_to_buffer(cb, t->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, P.wb_buf, 1, &c);
	if (was != VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL)
		barrier(cb, t->image, t->format, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, was);
	one_shot_end(cb);
	CTIL_N(host_vkp_get_guest_rect)(ea, 0, width * texel_bytes, height, dst_pitch, swap);
}

/* register a lazy display/surface write-back: elided across frames until host_vkp_pixel/dump/free */
int32_t CTIL_N(host_vkp_defer_writeback)(uint32_t image, uint32_t width, uint32_t height, uint32_t texel_bytes,
	uint32_t ea, uint32_t dst_pitch, uint32_t swap)
{
	if (!P.open || image == 0 || image > P.nimg || !P.img[image - 1].image || width == 0 || height == 0 ||
	    (uint64_t)width * height * texel_bytes > WRITEBACK_SIZE)
		return -1;
	P.lazy_wb.valid = 1;
	P.lazy_wb.image = image;
	P.lazy_wb.width = width;
	P.lazy_wb.height = height;
	P.lazy_wb.texel_bytes = texel_bytes;
	P.lazy_wb.ea = ea;
	P.lazy_wb.dst_pitch = dst_pitch;
	P.lazy_wb.swap = swap;
	return 0;
}

/* a word of the write-back buffer (little-endian), BYTES 1, 2 or 4 */
uint32_t CTIL_N(host_vkp_get)(uint32_t offset, uint32_t bytes)
{
	uint32_t v = 0;
	if ((uint64_t)offset + bytes > WRITEBACK_SIZE || bytes > 4)
		return 0;
	memcpy(&v, P.wb_ptr + offset, bytes);
	return v;
}

/* COUNT 32-bit words of the write-back buffer at OFFSET into WORDS from word FROM in one copy */
void CTIL_N(host_vkp_get_span)(uint32_t offset, uint32_t *words, uint32_t from, uint32_t count)
{
	uint64_t bytes = (uint64_t)count * 4u;
	if (!P.wb_ptr || count == 0 || from > PUT_SPAN_MAX || count > PUT_SPAN_MAX - from ||
	    (uint64_t)offset + bytes > WRITEBACK_SIZE)
		return;
	memcpy(words + from, P.wb_ptr + offset, (size_t)bytes);
}

/* The allocation lives until presenter teardown. Reusing an offset is ordered
   on the same queue by the pre-copy barrier (ALL_GRAPHICS before TRANSFER). */
uint64_t CTIL_N(host_vkp_ssbo_buffer)(void)
{
	return P.open ? (uint64_t)(uintptr_t)P.ssbo_buf : 0;
}

uint32_t CTIL_N(host_vkp_ssbo_size)(void)
{
	return P.open ? P.ssbo_size : 0u;
}

/* Copy BYTES from the upload buffer at UP_OFF into the persistent device-local SSBO buffer at SSBO_OFF -> 1/0 */
int32_t CTIL_N(host_vkp_copy_up_to_ssbo)(uint32_t ssbo_off, uint32_t up_off, uint32_t bytes)
{
	VkBufferCopy reg;
	uint32_t sk, sloc;
	if (!P.open || !P.recording || !P.ssbo_buf || bytes == 0u || P.up_n == 0 || P.up_chunk == 0)
		return 0;
	if ((uint64_t)ssbo_off + bytes > P.ssbo_size)
		return 0;
	sk = up_off / P.up_chunk;
	sloc = up_off % P.up_chunk;
	if (sk >= P.up_n || !P.up_buf[sk] || (uint64_t)sloc + bytes > P.up_chunk)
		return 0;
	reg.srcOffset = sloc;
	reg.dstOffset = ssbo_off;
	reg.size = bytes;
	{
		VkMemoryBarrier pre;
		memset(&pre, 0, sizeof pre);
		pre.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		pre.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		pre.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		vkr_cmd_pipeline_barrier(P.cb[P.slot],
			VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
			VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 1, &pre, 0, NULL, 0, NULL);
	}
	vkr_cmd_copy_buffer(P.cb[P.slot], P.up_buf[sk], P.ssbo_buf, 1, &reg);
	{
		VkMemoryBarrier mb;
		VkPipelineStageFlags dst_stage = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT
			| VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_HOST_BIT;
		memset(&mb, 0, sizeof mb);
		mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
			| VK_ACCESS_UNIFORM_READ_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT
			| VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_INDIRECT_COMMAND_READ_BIT
			| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_HOST_READ_BIT;
#if defined(VK_EXT_conditional_rendering)
		if (P.cond_render) {
			mb.dstAccessMask |= VK_ACCESS_CONDITIONAL_RENDERING_READ_BIT_EXT;
			dst_stage |= VK_PIPELINE_STAGE_CONDITIONAL_RENDERING_BIT_EXT;
		}
#endif
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, dst_stage,
			0, 1, &mb, 0, NULL, 0, NULL);
	}
	return 1;
}

/* Copy BYTES between non-overlapping regions of the Vulkan upload/SSBO buffers on GPU -> 1 on success, 0 on failure.
   Bit 31 set on SRC_OFF or DST_OFF selects persistent P.ssbo_buf at (off & 0x7FFFFFFF). */
int32_t CTIL_N(host_vkp_copy_ssbo)(uint32_t dst_off, uint32_t src_off, uint32_t bytes)
{
	VkBufferCopy reg;
	VkBuffer src_buf, dst_buf;
	uint32_t dk = 0u, dloc, sloc;
	int dst_ssbo = ((dst_off & 0x80000000u) != 0u);
	int src_ssbo = ((src_off & 0x80000000u) != 0u);
	if (!P.open || !P.recording || bytes == 0u)
		return 0;
	if (dst_ssbo) {
		dloc = dst_off & 0x7FFFFFFFu;
		if (!P.ssbo_buf || (uint64_t)dloc + bytes > P.ssbo_size)
			return 0;
		dst_buf = P.ssbo_buf;
	} else {
		if (P.up_n == 0 || P.up_chunk == 0)
			return 0;
		dk = dst_off / P.up_chunk;
		dloc = dst_off % P.up_chunk;
		if (dk >= P.up_n || !P.up_buf[dk] || (uint64_t)dloc + bytes > P.up_chunk)
			return 0;
		dst_buf = P.up_buf[dk];
	}
	if (src_ssbo) {
		sloc = src_off & 0x7FFFFFFFu;
		if (!P.ssbo_buf || (uint64_t)sloc + bytes > P.ssbo_size)
			return 0;
		if (dst_ssbo && (uint64_t)dloc < (uint64_t)sloc + bytes && (uint64_t)sloc < (uint64_t)dloc + bytes)
			return 0;
		src_buf = P.ssbo_buf;
	} else {
		uint32_t sk;
		if (P.up_n == 0 || P.up_chunk == 0)
			return 0;
		sk = src_off / P.up_chunk;
		sloc = src_off % P.up_chunk;
		if (sk >= P.up_n || !P.up_buf[sk] || (uint64_t)sloc + bytes > P.up_chunk)
			return 0;
		if (!dst_ssbo && dk == sk && (uint64_t)dloc < (uint64_t)sloc + bytes && (uint64_t)sloc < (uint64_t)dloc + bytes)
			return 0;
		src_buf = P.up_buf[sk];
	}
	reg.srcOffset = sloc;
	reg.dstOffset = dloc;
	reg.size = bytes;
	{
		VkMemoryBarrier pre;
		memset(&pre, 0, sizeof pre);
		pre.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		pre.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		pre.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		vkr_cmd_pipeline_barrier(P.cb[P.slot],
			VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
			VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 1, &pre, 0, NULL, 0, NULL);
	}
	vkr_cmd_copy_buffer(P.cb[P.slot], src_buf, dst_buf, 1, &reg);
	if (!dst_ssbo && dst_off + bytes > P.up_gpu_end)
		P.up_gpu_end = dst_off + bytes;
	{
		VkMemoryBarrier mb;
		VkPipelineStageFlags dst_stage = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT
			| VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_HOST_BIT;
		memset(&mb, 0, sizeof mb);
		mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
		mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
			| VK_ACCESS_UNIFORM_READ_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT
			| VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_INDIRECT_COMMAND_READ_BIT
			| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_HOST_READ_BIT;
#if defined(VK_EXT_conditional_rendering)
		if (P.cond_render) {
			mb.dstAccessMask |= VK_ACCESS_CONDITIONAL_RENDERING_READ_BIT_EXT;
			dst_stage |= VK_PIPELINE_STAGE_CONDITIONAL_RENDERING_BIT_EXT;
		}
#endif
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, dst_stage,
			0, 1, &mb, 0, NULL, 0, NULL);
	}
	return 1;
}

/* BYTES of the write-back buffer at WB_OFF into wide guest memory at EA in bulk */
void CTIL_N(host_vkp_wb_to_wmem)(uint32_t wb_off, uint64_t ea, uint32_t bytes)
{
#ifdef CTIL_WMEM_SPAN_OK
	const uint8_t *src;
	uint8_t *dst;
	uint32_t done = 0;
	if (!P.wb_ptr || bytes == 0 || (uint64_t)wb_off + bytes > WRITEBACK_SIZE)
		return;
	src = (const uint8_t *)P.wb_ptr + wb_off;
	dst = CTIL_N(wmem_span)(ea, bytes);
	if (CTIL_WMEM_SPAN_OK(dst)) {
		memcpy(dst, src, bytes);
		return;
	}
	while (done < bytes) {
		uint32_t n = 4096u - (uint32_t)((ea + done) & 4095u);
		if (n > bytes - done)
			n = bytes - done;
		dst = CTIL_N(wmem_span)(ea + done, n);
		if (CTIL_WMEM_SPAN_OK(dst)) {
			memcpy(dst, src + done, n);
		} else {
			uint32_t i;
			for (i = 0; i < n; i++)
				CTIL_N(host_wmem_write8)(ea + done + i, src[done + i]);
		}
		done += n;
	}
#else
	(void)wb_off; (void)ea; (void)bytes;
#endif
}

/* the 64-bit FNV-1a of PIXELS RGBA8 pixels at P, each pixel's R G B taken as one word R << 16 | G << 8 | B (alpha
   left out): the PS2's picture hash, the CPU's (src/sys/ps2/present.lisp) */
static uint64_t hash_rgb(const uint8_t *p, uint32_t pixels)
{
	uint64_t h = 0xCBF29CE484222325ull;
	uint32_t i;
	for (i = 0; i < pixels; i++, p += 4)
		h = (h ^ ((uint32_t)p[0] << 16 | (uint32_t)p[1] << 8 | p[2])) * 0x100000001B3ull;
	return h;
}

/* the hash of PIXELS RGBA8 pixels of the write-back buffer at OFFSET (hash_rgb; after host_vkp_wait), 0 when they
   do not fit: one call for a picture instead of a host_vkp_get a pixel */
uint64_t CTIL_N(host_vkp_hash_rgb)(uint32_t offset, uint32_t pixels)
{
	if ((uint64_t)offset + (uint64_t)pixels * 4 > WRITEBACK_SIZE)
		return 0;
	return hash_rgb(P.wb_ptr + offset, pixels);
}

/* the hash of picture IMAGE (WIDTH x HEIGHT, RGBA8; hash_rgb) without waiting for it: the frame being recorded
   copies it into its slot's hash area, and the hash is made when that slot's fence is next waited for (the slot's
   next frame_begin, host_vkp_wait), after those of the frames before it; host_vkp_hashes and host_vkp_hash_take
   give them. -> 0, or -1 when no frame is recording, the slot's frame copies one already, or it does not fit (the
   caller then hashes it now: host_vkp_read_image, host_vkp_wait, host_vkp_hash_rgb) */
int32_t CTIL_N(host_vkp_hash_later)(uint32_t image, uint32_t width, uint32_t height)
{
	uint32_t s = P.slot, c;
	if (!P.open || !P.recording || P.hash_px[s] || width == 0 || height == 0 ||
	    (uint64_t)width * height * 4 > HASH_AREA_SIZE)
		return -1;
	while ((c = gpu_slot_hash_conflict(P.submitted, P.hash_px, FRAMES_IN_FLIGHT, s)) < FRAMES_IN_FLIGHT)
		vkp_retire_submitted_slot(c);
	if (CTIL_N(host_vkp_read_image)(image, width, height, HASH_AREA(s), 4) != 0)
		return -1;
	P.hash_px[s] = width * height;
	return 0;
}

/* the hashes host_vkp_hash_later made and host_vkp_hash_take has not given yet */
#ifndef CTIL_HOST_BODY_HOST_VKP_HASHES
uint32_t CTIL_N(host_vkp_hashes)(void)
{
	return P.hash_n;
}
#endif

/* the oldest of them, taken; 0 when there is none */
uint64_t CTIL_N(host_vkp_hash_take)(void)
{
	uint64_t h;
	if (P.hash_n == 0)
		return 0;
	h = P.hashes[P.hash_head];
	P.hash_head = (P.hash_head + 1) % HASH_RING;
	P.hash_n--;
	VKP_STATE_SYNC();
	return h;
}

/* ---- the rasterizers' memory ---------------------------------------------------------------------
   A GPU that keeps its frame buffer and textures in one memory of its own (the PS1's VRAM) is
   drawn by compute shaders (src/present/raster.lisp) into a storage image of that memory, R16_UINT
   (the PS1's halfwords) or R32_UINT (the GS's words), kept in the GENERAL layout. A dispatch reads
   its parameters from the upload buffer at a dynamic offset (binding 1) and bulk data (a transfer's
   words, a CLUT) from the whole chunk its parameters lie in (binding 3); a display shader writes the
   output picture (binding 2, RGBA8), which frame_end shows like any image. */

#define RASTER_PARAMS_BYTES 1024

/* the memory: WIDTH x HEIGHT texels of BITS (16 or 32) bits, zero -> 0, or negative */
int32_t CTIL_N(host_vkp_raster_open)(uint32_t width, uint32_t height, uint32_t bits)
{
	VkDescriptorSetLayoutBinding b[4];
	VkDescriptorSetLayoutCreateInfo dl;
	VkDescriptorPoolSize ps[3];
	VkDescriptorPoolCreateInfo pi;
	VkDescriptorSetAllocateInfo ai;
	VkPipelineLayoutCreateInfo li;
	VkImageViewCreateInfo vi;
	VkDescriptorImageInfo ii;
	VkDescriptorBufferInfo bi, bc;
	VkWriteDescriptorSet w[3];
	VkClearColorValue zero;
	VkImageSubresourceRange range;
	VkCommandBuffer cb;
	VkFormat format;
	VkPhysicalDeviceProperties dp;
	uint32_t i;
	if (!P.open)
		return -1;
	if (bits != 16 && bits != 32) {
		fprintf(stderr, "present: raster memory of %u-bit texels: only 16 and 32 are made\n", (unsigned)bits);
		return -1;
	}
	format = bits == 16 ? VK_FORMAT_R16_UINT : VK_FORMAT_R32_UINT;
	if (P.raster.image) {
		if (P.raster.format == (uint32_t)format && P.raster.width == width && P.raster.height == height)
			return 0;
		fprintf(stderr, "present: raster memory %ux%u of %u-bit texels asked, %ux%u of %u-bit texels already open: a run has one\n",
			(unsigned)width, (unsigned)height, (unsigned)bits, (unsigned)P.raster.width,
			(unsigned)P.raster.height, P.raster.format == VK_FORMAT_R16_UINT ? 16u : 32u);
		return -1;
	}
	if (make_image(&P.raster, width, height, format, VK_IMAGE_USAGE_STORAGE_BIT |
		    VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT))
		return -1;
	memset(&vi, 0, sizeof vi);
	vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	vi.image = P.raster.image;
	vi.viewType = VK_IMAGE_VIEW_TYPE_2D;
	vi.format = format;
	vi.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	vi.subresourceRange.levelCount = 1;
	vi.subresourceRange.layerCount = 1;
	if (vkCreateImageView(P.dev, &vi, NULL, &P.raster.view) != VK_SUCCESS)
		return -1;
	memset(b, 0, sizeof b);
	for (i = 0; i < 4; i++) {
		b[i].binding = i;
		b[i].descriptorCount = 1;
		b[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	}
	b[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
	b[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
	b[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
	b[3].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	memset(&dl, 0, sizeof dl);
	dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	dl.bindingCount = 4;
	dl.pBindings = b;
	if (vkCreateDescriptorSetLayout(P.dev, &dl, NULL, &P.raster_set_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_set_layout)(P.raster_set_layout, &dl);
	memset(&li, 0, sizeof li);
	li.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	li.setLayoutCount = 1;
	li.pSetLayouts = &P.raster_set_layout;
	if (vkCreatePipelineLayout(P.dev, &li, NULL, &P.raster_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_pipeline_layout)(P.raster_layout, &li);
	vkGetPhysicalDeviceProperties(P.pd, &dp);
	P.raster_data_range = P.up_chunk < dp.limits.maxStorageBufferRange ? P.up_chunk
		: dp.limits.maxStorageBufferRange & ~3u;
	ps[0].type = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
	ps[0].descriptorCount = 2;
	ps[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
	ps[1].descriptorCount = 1;
	ps[2].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	ps[2].descriptorCount = 1;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	ps[0].descriptorCount *= 2u * P.up_n;
	ps[1].descriptorCount *= 2u * P.up_n;
	ps[2].descriptorCount *= 2u * P.up_n;
	pi.maxSets = 2u * P.up_n;
	pi.poolSizeCount = 3;
	pi.pPoolSizes = ps;
	if (vkCreateDescriptorPool(P.dev, &pi, NULL, &P.raster_pool) != VK_SUCCESS)
		return -1;
	for (i = 0; i < P.up_n; i++) {
		memset(&ai, 0, sizeof ai);
		ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool = P.raster_pool;
		ai.descriptorSetCount = 1;
		ai.pSetLayouts = &P.raster_set_layout;
		if (vkAllocateDescriptorSets(P.dev, &ai, &P.raster_set[i]) != VK_SUCCESS)
			return -1;
		memset(&ii, 0, sizeof ii);
		ii.imageView = P.raster.view;
		ii.imageLayout = VK_IMAGE_LAYOUT_GENERAL;
		bi.buffer = P.up_buf[i];
		bi.offset = 0;
		bi.range = RASTER_PARAMS_BYTES;
		bc.buffer = P.up_buf[i];
		bc.offset = 0;
		bc.range = P.raster_data_range;
		memset(w, 0, sizeof w);
		w[0].sType = w[1].sType = w[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[0].dstSet = w[1].dstSet = w[2].dstSet = P.raster_set[i];
		w[0].dstBinding = 0;
		w[0].descriptorCount = 1;
		w[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
		w[0].pImageInfo = &ii;
		w[1].dstBinding = 1;
		w[1].descriptorCount = 1;
		w[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
		w[1].pBufferInfo = &bi;
		w[2].dstBinding = 3;
		w[2].descriptorCount = 1;
		w[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[2].pBufferInfo = &bc;
		vkUpdateDescriptorSets(P.dev, 3, w, 0, NULL);
	}
	memset(&zero, 0, sizeof zero);
	memset(&range, 0, sizeof range);
	range.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	range.levelCount = 1;
	range.layerCount = 1;
	cb = one_shot_begin();
	if (!cb) {
		destroy_image(&P.raster);
		return -1;
	}
	barrier(cb, P.raster.image, P.raster.format, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_GENERAL);
	vkr_cmd_clear_color_image(cb, P.raster.image, VK_IMAGE_LAYOUT_GENERAL, &zero, 1, &range);
	one_shot_end(cb);
	P.raster.layout = VK_IMAGE_LAYOUT_GENERAL;
	return 0;
}

/* PR 6: allocate dedicated batch records/states buffer in KIND memory (0 host-cached, 1 host-wc, 2 device-mapped)
   and bind it as binding 3 on P.raster_recs_set[0..up_n-1] -> 0 or -1 */
int32_t CTIL_N(host_vkp_recs_open)(uint32_t size, uint32_t kind)
{
	VkMemoryPropertyFlags want;
	VkDescriptorSetAllocateInfo ai;
	VkDescriptorImageInfo ii, oi;
	VkDescriptorBufferInfo bi, bc;
	VkWriteDescriptorSet w[4];
	uint32_t i;
	if (!P.open || !P.raster.image || !P.raster_pool || size == 0)
		return -1;
	if (P.recs_buf) {
		if (P.recs_size >= size)
			return 0;
		return -1;
	}
	if (kind == 2u)
		want = VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT | VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
			VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
	else if (kind == 0u)
		want = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
			VK_MEMORY_PROPERTY_HOST_CACHED_BIT;
	else
		want = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
	if (make_buffer_in(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, want, &P.recs_buf, &P.recs_mem, &P.recs_ptr, NULL)) {
		/* clean fallback to plain host-visible coherent if requested memory type is unavailable */
		if (make_buffer_in(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
			    VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
			    &P.recs_buf, &P.recs_mem, &P.recs_ptr, NULL))
			return -1;
	}
	P.recs_size = size;
	P.recs_kind = kind;
	for (i = 0; i < P.up_n; i++) {
		uint32_t nw = 3;
		memset(&ai, 0, sizeof ai);
		ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool = P.raster_pool;
		ai.descriptorSetCount = 1;
		ai.pSetLayouts = &P.raster_set_layout;
		if (vkAllocateDescriptorSets(P.dev, &ai, &P.raster_recs_set[i]) != VK_SUCCESS)
			return -1;
		memset(&ii, 0, sizeof ii);
		ii.imageView = P.raster.view;
		ii.imageLayout = VK_IMAGE_LAYOUT_GENERAL;
		bi.buffer = P.up_buf[i];
		bi.offset = 0;
		bi.range = RASTER_PARAMS_BYTES;
		bc.buffer = P.recs_buf;
		bc.offset = 0;
		bc.range = size;
		memset(w, 0, sizeof w);
		w[0].sType = w[1].sType = w[2].sType = w[3].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[0].dstSet = w[1].dstSet = w[2].dstSet = w[3].dstSet = P.raster_recs_set[i];
		w[0].dstBinding = 0;
		w[0].descriptorCount = 1;
		w[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
		w[0].pImageInfo = &ii;
		w[1].dstBinding = 1;
		w[1].descriptorCount = 1;
		w[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
		w[1].pBufferInfo = &bi;
		w[2].dstBinding = 3;
		w[2].descriptorCount = 1;
		w[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[2].pBufferInfo = &bc;
		if (P.raster_out && P.img[P.raster_out - 1].view) {
			memset(&oi, 0, sizeof oi);
			oi.imageView = P.img[P.raster_out - 1].view;
			oi.imageLayout = VK_IMAGE_LAYOUT_GENERAL;
			w[3].dstBinding = 2;
			w[3].descriptorCount = 1;
			w[3].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
			w[3].pImageInfo = &oi;
			nw = 4;
		}
		vkUpdateDescriptorSets(P.dev, nw, w, 0, NULL);
	}
	return 0;
}

void CTIL_N(host_vkp_recs_put32)(uint32_t offset, uint32_t value)
{
	if (P.recs_ptr && (uint64_t)offset + 4u <= P.recs_size)
		memcpy(P.recs_ptr + offset, &value, 4);
}

void CTIL_N(host_vkp_recs_put_span)(uint32_t offset, const uint32_t *words, uint32_t from, uint32_t count)
{
	uint64_t bytes = (uint64_t)count * 4u;
	if (!P.recs_ptr || count == 0 || from > PUT_SPAN_MAX || count > PUT_SPAN_MAX - from ||
	    (uint64_t)offset + bytes > P.recs_size)
		return;
	memcpy(P.recs_ptr + offset, words + from, (size_t)bytes);
}

uint64_t CTIL_N(host_vkp_raster_layout)(void)
{
	return (uint64_t)(uintptr_t)P.raster_layout;
}

/* the bytes from a chunk's start that binding 3 reaches: data a shader reads lies there */
uint32_t CTIL_N(host_vkp_raster_data_range)(void)
{
	return P.raster.image ? P.raster_data_range : 0u;
}

/* 1 when the device was made with shaderFloat64 (a shader may declare the Float64 capability) */
uint32_t CTIL_N(host_vkp_shader_float64)(void)
{
	return P.open && P.float64 ? 1u : 0u;
}

/* 1 when the device was made with shaderInt64 (a shader may declare the Int64 capability) */
uint32_t CTIL_N(host_vkp_shader_int64)(void)
{
	return P.open && P.int64 ? 1u : 0u;
}

/* 1 when the device was made with imageCubeArray (SampledCubeArray / VK_IMAGE_VIEW_TYPE_CUBE_ARRAY) */
uint32_t CTIL_N(host_vkp_image_cube_array)(void)
{
	return P.open && P.image_cube_array ? 1u : 0u;
}

/* 1 when the device was made with tessellationShader */
uint32_t CTIL_N(host_vkp_tess_ok)(void)
{
	return P.open && P.tess_shader ? 1u : 0u;
}

/* 1 when the device was made with geometryShader */
uint32_t CTIL_N(host_vkp_geom_ok)(void)
{
	return P.open && P.geom_shader ? 1u : 0u;
}

/* a compute pipeline of shader MODULE (entry "main") in the raster layout -> its handle, 0 on failure.
   MODULE is the call's to destroy, made into a pipeline or not; the pipeline lives until close */
struct vkp_cmp_pso_job {
	VkDevice dev;
	VkPipelineCache cache;
	const VkComputePipelineCreateInfo *ci;
	VkPipeline pipe;
	VkResult r;
};

static int vkp_cmp_pso_compile_fn(void *arg, uint64_t *out_handle)
{
	struct vkp_cmp_pso_job *j = (struct vkp_cmp_pso_job *)arg;
	j->pipe = VK_NULL_HANDLE;
	j->r = vkCreateComputePipelines(j->dev, j->cache, 1, j->ci, NULL, &j->pipe);
	if (out_handle)
		*out_handle = (j->r == VK_SUCCESS) ? (uint64_t)(uintptr_t)j->pipe : 0;
	return j->r == VK_SUCCESS ? 0 : -1;
}

static VkResult vkp_create_compute_pipeline(const VkComputePipelineCreateInfo *ci, VkPipeline *out_pipe)
{
	struct vkp_cmp_pso_job job;
	uint64_t handle = 0;
	job.dev = P.dev;
	job.cache = P.pipe_cache;
	job.ci = ci;
	job.pipe = VK_NULL_HANDLE;
	job.r = VK_ERROR_INITIALIZATION_FAILED;
	(void)async_pso_compile(&P.pso_q, vkp_cmp_pso_compile_fn, &job, &handle);
	*out_pipe = job.pipe;
	return job.r;
}

uint64_t CTIL_N(host_vkp_raster_pipeline)(uint64_t module)
{
	VkComputePipelineCreateInfo ci;
	VkPipeline pipe;
	VkResult r;
	if (!P.raster_layout || !module) {
		fprintf(stderr, "present: raster pipeline: no %s\n", module ? "layout" : "shader module");
		if (module && P.dev)
			vkDestroyShaderModule(P.dev, (VkShaderModule)(uintptr_t)module, NULL);
		return 0;
	}
	if (P.nraster_pipes == RASTER_PIPES) {
		fprintf(stderr, "present: raster pipeline: %u kept already, all there is room for; this one not made\n",
			(unsigned)P.nraster_pipes);
		vkDestroyShaderModule(P.dev, (VkShaderModule)(uintptr_t)module, NULL);
		return 0;
	}
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
	ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
	ci.stage.module = (VkShaderModule)(uintptr_t)module;
	ci.stage.pName = "main";
	ci.layout = P.raster_layout;
	r = vkp_create_compute_pipeline(&ci, &pipe);
	vkDestroyShaderModule(P.dev, ci.stage.module, NULL);
	if (r != VK_SUCCESS) {
		fail("vkCreateComputePipelines", r);
		return 0;
	}
	if (P.pipe_cache != VK_NULL_HANDLE)
		CTIL_N(vk_pipeline_cache_used) = 1u;
	P.raster_pipes[P.nraster_pipes++] = pipe;
	return (uint64_t)(uintptr_t)pipe;
}

/* PR 10: hazard-driven raster barrier derived from bufplan-barrier:
   KIND: 0 :none, 1 :wait (execution-only, 0 memory barriers), 2 :visible (memory barrier).
   SRC_STAGE / DST_STAGE: stage bitmask (1 compute, 2 transfer, 3 compute|transfer) */
void CTIL_N(host_vkp_raster_barrier)(uint32_t kind, uint32_t src_stage, uint32_t dst_stage)
{
	VkPipelineStageFlags ss = 0, ds = 0;
	VkMemoryBarrier mb;
	if (!P.open || kind == 0 || src_stage == 0 || dst_stage == 0)
		return;
	CTIL_N(host_vkp_frame_begin)();
	flush_img_barriers(P.cb[P.slot]);
	if (src_stage & 1u) ss |= VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
	if (src_stage & 2u) ss |= VK_PIPELINE_STAGE_TRANSFER_BIT;
	if (dst_stage & 1u) ds |= VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
	if (dst_stage & 2u) ds |= VK_PIPELINE_STAGE_TRANSFER_BIT;
	if (kind == 1u) {
		vkr_cmd_pipeline_barrier(P.cb[P.slot], ss, ds, 0, 0, NULL, 0, NULL, 0, NULL);
		return;
	}
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	if (src_stage & 1u) mb.srcAccessMask |= VK_ACCESS_SHADER_WRITE_BIT;
	if (src_stage & 2u) mb.srcAccessMask |= VK_ACCESS_TRANSFER_WRITE_BIT;
	if (dst_stage & 1u) mb.dstAccessMask |= VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT;
	if (dst_stage & 2u) mb.dstAccessMask |= VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], ss, ds, 0, 1, &mb, 0, NULL, 0, NULL);
}

/* in the frame: PIPELINE over GX x GY workgroups with the parameters at OFFSET of the upload
   buffer; caller emits the exact pre-pass hazard barrier via host_vkp_raster_barrier */
void CTIL_N(host_vkp_raster_dispatch)(uint64_t pipeline, uint32_t offset, uint32_t gx, uint32_t gy)
{
	if (!P.open || !P.raster_layout || !pipeline || gx == 0 || gy == 0 ||
	    P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n ||
	    (uint64_t)(offset % P.up_chunk) + RASTER_PARAMS_BYTES > P.up_chunk)
		return;
	CTIL_N(host_vkp_frame_begin)();
	CTIL_N(host_vk_cmd_bind_pipeline)((uint64_t)(uintptr_t)P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, pipeline);
	{
		uint32_t local = offset % P.up_chunk;
		vkr_cmd_bind_descriptor_sets(P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, P.raster_layout, 0, 1,
			&P.raster_set[up_index(offset)], 1, &local);
	}
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_dispatch(P.cb[P.slot], gx, gy, 1);
}

void CTIL_N(host_vkp_raster_dispatch_recs)(uint64_t pipeline, uint32_t offset, uint32_t gx, uint32_t gy)
{
	VkDescriptorSet set;
	if (!P.open || !P.raster_layout || !pipeline || gx == 0 || gy == 0 ||
	    P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n ||
	    (uint64_t)(offset % P.up_chunk) + RASTER_PARAMS_BYTES > P.up_chunk)
		return;
	CTIL_N(host_vkp_frame_begin)();
	CTIL_N(host_vk_cmd_bind_pipeline)((uint64_t)(uintptr_t)P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, pipeline);
	{
		uint32_t k = up_index(offset);
		uint32_t local = offset % P.up_chunk;
		set = P.recs_buf ? P.raster_recs_set[k] : P.raster_set[k];
		vkr_cmd_bind_descriptor_sets(P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, P.raster_layout, 0, 1,
			&set, 1, &local);
	}
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_dispatch(P.cb[P.slot], gx, gy, 1);
}

/* the upload buffer at OFFSET (W x H texels, rows packed) into the memory at (X, Y) */
void CTIL_N(host_vkp_raster_upload)(uint32_t x, uint32_t y, uint32_t w, uint32_t h, uint32_t offset)
{
	VkBufferImageCopy c;
	uint64_t bytes;
	if (!P.open || !P.raster.image || w == 0 || h == 0 || P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n ||
	    (uint64_t)x + w > P.raster.width || (uint64_t)y + h > P.raster.height)
		return;
	bytes = (uint64_t)w * h * (P.raster.format == VK_FORMAT_R16_UINT ? 2u : 4u);
	if ((uint64_t)(offset % P.up_chunk) + bytes > P.up_chunk)
		return;
	CTIL_N(host_vkp_frame_begin)();
	memset(&c, 0, sizeof c);
	c.bufferOffset = offset % P.up_chunk;
	c.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	c.imageSubresource.layerCount = 1;
	c.imageOffset.x = (int32_t)x;
	c.imageOffset.y = (int32_t)y;
	c.imageExtent.width = w;
	c.imageExtent.height = h;
	c.imageExtent.depth = 1;
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_copy_buffer_to_image(P.cb[P.slot], P.up_buf[up_index(offset)], P.raster.image, VK_IMAGE_LAYOUT_GENERAL, 1, &c);
}

/* the memory's rectangle (X, Y, W, H) into the write-back buffer at OFFSET, rows packed -> 0, or -1
   when it does not fit (host_vkp_flush and host_vkp_wait, then host_vkp_get read it) */
int32_t CTIL_N(host_vkp_raster_read)(uint32_t x, uint32_t y, uint32_t w, uint32_t h, uint32_t offset)
{
	VkBufferImageCopy c;
	if (!P.open || !P.raster.image || w == 0 || h == 0 ||
	    (uint64_t)x + w > P.raster.width || (uint64_t)y + h > P.raster.height ||
	    (uint64_t)offset + (uint64_t)w * h * (P.raster.format == VK_FORMAT_R16_UINT ? 2u : 4u) > WRITEBACK_SIZE)
		return -1;
	CTIL_N(host_vkp_frame_begin)();
	memset(&c, 0, sizeof c);
	c.bufferOffset = offset;
	c.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	c.imageSubresource.layerCount = 1;
	c.imageOffset.x = (int32_t)x;
	c.imageOffset.y = (int32_t)y;
	c.imageExtent.width = w;
	c.imageExtent.height = h;
	c.imageExtent.depth = 1;
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_copy_image_to_buffer(P.cb[P.slot], P.raster.image, VK_IMAGE_LAYOUT_GENERAL, P.wb_buf, 1, &c);
	return 0;
}

/* PR 7 (V6): copy NRUNS disjoint runs of GS pages (each STARTS[i]..STARTS[i]+COUNTS[i]-1, 2 rows per page)
   from the raster image into P.wb_buf at bufferOffset = STARTS[i] * 8192 in ONE vkCmdCopyImageToBuffer */
int32_t CTIL_N(host_vkp_raster_read_runs)(const uint32_t *starts, const uint32_t *counts, uint32_t nruns)
{
	VkBufferImageCopy regs[256];
	uint32_t i;
	if (!P.raster.image || nruns == 0 || nruns > 256 || P.raster.width < 1024 || P.raster.format != VK_FORMAT_R32_UINT)
		return -1;
	for (i = 0; i < nruns; i++) {
		uint32_t p = starts[i], n = counts[i];
		if (n == 0 || p + n > 512 || (uint64_t)(p + n) * 8192u > WRITEBACK_SIZE / 2u ||
		    2u * (p + n) > P.raster.height)
			return -1;
		memset(&regs[i], 0, sizeof regs[i]);
		regs[i].bufferOffset = (VkDeviceSize)p * 8192u;
		regs[i].imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		regs[i].imageSubresource.layerCount = 1;
		regs[i].imageOffset.x = 0;
		regs[i].imageOffset.y = (int32_t)(2u * p);
		regs[i].imageExtent.width = 1024;
		regs[i].imageExtent.height = 2u * n;
		regs[i].imageExtent.depth = 1;
	}
	CTIL_N(host_vkp_frame_begin)();
	flush_img_barriers(P.cb[P.slot]);
	vkr_cmd_copy_image_to_buffer(P.cb[P.slot], P.raster.image, VK_IMAGE_LAYOUT_GENERAL, P.wb_buf, nruns, regs);
	return 0;
}

/* the output picture, W x H RGBA8, as binding 2 (made again when its size changes) -> its image
   number, 0 on failure */
uint32_t CTIL_N(host_vkp_raster_output)(uint32_t w, uint32_t h)
{
	struct target *t;
	VkImageViewCreateInfo vi;
	VkDescriptorImageInfo ii;
	VkWriteDescriptorSet wr;
	uint32_t slot, k;
	if (!P.raster.image || w == 0 || h == 0)
		return 0;
	if (P.raster_out && P.img[P.raster_out - 1].width == w && P.img[P.raster_out - 1].height == h)
		return P.raster_out;
	/* the set is in the frame's commands: they run first */
	CTIL_N(host_vkp_flush)();
	CTIL_N(host_vkp_wait)();
	device_wait_idle();
	if (P.raster_out) {
		if (P.raster_out == P.last_shown_img) {
			if (P.read_stale)
				materialize_headless_readback();
			P.last_shown_img = 0;
		}
		destroy_image(&P.img[P.raster_out - 1]);
	}
	P.raster_out = 0;
	slot = free_slot();
	if (slot >= MAX_IMAGES)
		return 0;
	t = &P.img[slot];
	if (make_image(t, w, h, VK_FORMAT_R8G8B8A8_UNORM, VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT)) {
		destroy_image(t);
		return 0;
	}
	memset(&vi, 0, sizeof vi);
	vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	vi.image = t->image;
	vi.viewType = VK_IMAGE_VIEW_TYPE_2D;
	vi.format = VK_FORMAT_R8G8B8A8_UNORM;
	vi.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	vi.subresourceRange.levelCount = 1;
	vi.subresourceRange.layerCount = 1;
	if (vkCreateImageView(P.dev, &vi, NULL, &t->view) != VK_SUCCESS) {
		destroy_image(t);
		return 0;
	}
	t->layers = t->levels = t->extent = 1;
	CTIL_N(host_vkp_frame_begin)();
	barrier(P.cb[P.slot], t->image, t->format, VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_GENERAL);
	t->layout = VK_IMAGE_LAYOUT_GENERAL;
	memset(&ii, 0, sizeof ii);
	ii.imageView = t->view;
	ii.imageLayout = VK_IMAGE_LAYOUT_GENERAL;
	memset(&wr, 0, sizeof wr);
	wr.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	wr.dstBinding = 2;
	wr.descriptorCount = 1;
	wr.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
	wr.pImageInfo = &ii;
	for (k = 0; k < P.up_n; k++) {
		wr.dstSet = P.raster_set[k];
		vkUpdateDescriptorSets(P.dev, 1, &wr, 0, NULL);
		if (P.recs_buf && P.raster_recs_set[k]) {
			wr.dstSet = P.raster_recs_set[k];
			vkUpdateDescriptorSets(P.dev, 1, &wr, 0, NULL);
		}
	}
	if (slot == P.nimg)
		P.nimg++;
	P.raster_out = slot + 1;
	return P.raster_out;
}

/* ---- GCN compute programs ------------------------------------------------------------------------
   A PS4 compute dispatch (src/isel/pm4vkwg.lisp) runs in its own pipeline layout: set 0 =
   TEXTURE_BINDINGS combined image samplers then STORAGE_BINDINGS storage images (bindings 20..),
   written per dispatch into a set of comp_pool; set 1 = the programs' set, binding 2 the
   dispatch's data (its tables and the buffers it reads and stores to, host_vkp_upload_to_guest
   copying those back). */

#define STORAGE_BINDINGS 8      /* bindings 20..27; clamped to maxPerStageDescriptorStorageImages */
#define COMPUTE_SETS (P.cap.sets)

static int create_compute_pool(VkDescriptorPool *out, uint32_t max_sets)
{
	VkDescriptorPoolSize ps[2];
	VkDescriptorPoolCreateInfo pi;
	uint32_t nps = 0;
	if (P.cap.textures > 0u) {
		ps[nps].type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
		ps[nps].descriptorCount = max_sets * P.cap.textures;
		nps++;
	}
	if (P.comp_sto_bindings > 0u) {
		ps[nps].type = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
		ps[nps].descriptorCount = max_sets * P.comp_sto_bindings;
		nps++;
	}
	if (nps == 0u)
		return -1;
	memset(&pi, 0, sizeof pi);
	pi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	pi.maxSets = max_sets;
	pi.poolSizeCount = nps;
	pi.pPoolSizes = ps;
	return vkCreateDescriptorPool(P.dev, &pi, NULL, out) == VK_SUCCESS ? 0 : -1;
}

static int append_compute_pool(uint32_t slot)
{
	VkDescriptorPool pool = VK_NULL_HANDLE;
	if (P.comp_pool_n[slot] == P.comp_pool_cap[slot]) {
		size_t cap = P.comp_pool_cap[slot], ncap = cap ? cap * 2u : 4u;
		VkDescriptorPool *np;
		if (cap > (size_t)(UINT32_MAX / 2u) || ncap > SIZE_MAX / sizeof(VkDescriptorPool))
			return -1;
		np = (VkDescriptorPool *)realloc(P.comp_pools[slot], ncap * sizeof(VkDescriptorPool));
		if (!np)
			return -1;
		P.comp_pools[slot] = np;
		P.comp_pool_cap[slot] = (uint32_t)ncap;
	}
	if (create_compute_pool(&pool, COMPUTE_SETS))
		return -1;
	P.comp_pools[slot][P.comp_pool_n[slot]++] = pool;
	return 0;
}

static int make_compute_layout(void)
{
	VkDescriptorSetLayoutBinding b[TEXTURE_BINDINGS + STORAGE_BINDINGS];
	VkDescriptorSetLayoutCreateInfo dl;
	VkDescriptorSetLayout sets[2];
	VkPipelineLayoutCreateInfo li;
	VkDescriptorSetAllocateInfo ai;
	uint32_t i, s, sto_n = P.cap.storage;
	if (sto_n > STORAGE_BINDINGS)
		sto_n = STORAGE_BINDINGS;
	P.comp_sto_bindings = sto_n;
	memset(b, 0, sizeof b);
	for (i = 0; i < P.cap.textures + sto_n; i++) {
		b[i].binding = i < P.cap.textures ? i : TEXTURE_BINDINGS + i - P.cap.textures;
		b[i].descriptorType = i < P.cap.textures ? VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER
							   : VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
		b[i].descriptorCount = 1;
		b[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	}
	memset(&dl, 0, sizeof dl);
	dl.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	dl.bindingCount = P.cap.textures + sto_n;
	dl.pBindings = b;
	if (vkCreateDescriptorSetLayout(P.dev, &dl, NULL, &P.comp_set_layout) != VK_SUCCESS)
		return -1;
	CTIL_N(vk_record_set_layout)(P.comp_set_layout, &dl);
	sets[0] = P.comp_set_layout;
	sets[1] = P.prog_layout;
	memset(&li, 0, sizeof li);
	li.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	li.setLayoutCount = 2;
	li.pSetLayouts = sets;
	if (vkCreatePipelineLayout(P.dev, &li, NULL, &P.comp_layout) != VK_SUCCESS) {
		destroy_compute_layout();
		return -1;
	}
	CTIL_N(vk_record_pipeline_layout)(P.comp_layout, &li);
	if (create_compute_pool(&P.comp_empty_pool, 1u)) {
		destroy_compute_layout();
		return -1;
	}
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	ai.descriptorPool = P.comp_empty_pool;
	ai.descriptorSetCount = 1;
	ai.pSetLayouts = &P.comp_set_layout;
	if (vkAllocateDescriptorSets(P.dev, &ai, &P.comp_empty_set) != VK_SUCCESS) {
		destroy_compute_layout();
		return -1;
	}
	for (s = 0; s < FRAMES_IN_FLIGHT; s++) {
		if (append_compute_pool(s)) {
			destroy_compute_layout();
			return -1;
		}
		P.comp_pool_cur[s] = 0u;
		P.comp_pool_used[s] = 0u;
		P.comp_sets[s] = 0u;
	}
	return 0;
}

/* a compute pipeline of shader MODULE (entry "main") in the compute layout -> its handle, 0 on failure */
uint64_t CTIL_N(host_vkp_compute_pipeline)(uint64_t module)
{
	VkComputePipelineCreateInfo ci;
	VkPipeline pipe;
	VkResult r;
	if (!P.open || !module)
		return 0;
	if (!P.comp_layout && make_compute_layout()) {
		fail("the compute layout", VK_ERROR_INITIALIZATION_FAILED);
		return 0;
	}
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
	ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
	ci.stage.module = (VkShaderModule)(uintptr_t)module;
	ci.stage.pName = "main";
	ci.layout = P.comp_layout;
	r = vkp_create_compute_pipeline(&ci, &pipe);
	if (r != VK_SUCCESS) {
		fail("vkCreateComputePipelines", r);
		return 0;
	}
	if (P.pipe_cache != VK_NULL_HANDLE)
		CTIL_N(vk_pipeline_cache_used) = 1u;
	return (uint64_t)(uintptr_t)pipe;
}

static int32_t vkp_compute_dispatch_impl(uint64_t pipeline, uint32_t offset, uint32_t n, uint64_t writes,
	int indirect, uint32_t gx, uint32_t gy, uint32_t gz, VkBuffer ind_buf, VkDeviceSize ind_off)
{
	VkWriteDescriptorSet *w = (VkWriteDescriptorSet *)(uintptr_t)writes;
	VkDescriptorSetAllocateInfo ai;
	VkDescriptorSet set;
	VkMemoryBarrier mb;
	uint32_t offsets[3], end, i;
	if (!P.open || !P.comp_layout || !pipeline ||
	    (!indirect && (gx == 0 || gy == 0 || gz == 0)) ||
	    (indirect && !ind_buf) ||
	    (n > 0 && !w) || n > TEXTURE_BINDINGS + P.comp_sto_bindings ||
	    P.up_chunk == 0 || (offset / P.up_chunk) >= P.up_n ||
	    (uint64_t)(offset % P.up_chunk) + (uint64_t)gcn_data_bytes() > (uint64_t)P.up_chunk)
		return 0;
	for (i = 0; i < n; i++) {
		if ((w[i].dstBinding >= P.cap.textures && w[i].dstBinding < TEXTURE_BINDINGS) ||
		    w[i].dstBinding >= TEXTURE_BINDINGS + P.comp_sto_bindings) {
			static int warned_binding;
			if (!warned_binding++)
				fprintf(stderr, "present: compute write dstBinding %u exceeds limit %u\n",
					(unsigned)w[i].dstBinding, (unsigned)(TEXTURE_BINDINGS + P.comp_sto_bindings));
			return 0;
		}
	}
	CTIL_N(host_vkp_frame_begin)();
	if (n == 0u) {
		set = P.comp_empty_set;
	} else {
		uint32_t s = P.slot;
		VkResult ar = VK_ERROR_OUT_OF_POOL_MEMORY;
		if (P.comp_sets[s] >= P.cap.comp_sets_max) {
			fprintf(stderr, "present: compute set %u of this frame not allocated: the budget holds %u\n",
				(unsigned)P.comp_sets[s] + 1u, (unsigned)P.cap.comp_sets_max);
			return 0;
		}
		if (P.comp_pool_cur[s] < P.comp_pool_n[s] && P.comp_pool_used[s] < COMPUTE_SETS) {
			memset(&ai, 0, sizeof ai);
			ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
			ai.descriptorPool = P.comp_pools[s][P.comp_pool_cur[s]];
			ai.descriptorSetCount = 1;
			ai.pSetLayouts = &P.comp_set_layout;
			ar = vkAllocateDescriptorSets(P.dev, &ai, &set);
		}
		if (ar == VK_ERROR_OUT_OF_POOL_MEMORY || ar == VK_ERROR_FRAGMENTED_POOL) {
			uint32_t next = P.comp_pool_cur[s] + 1u;
			if (next >= P.comp_pool_n[s] && append_compute_pool(s))
				return 0;
			P.comp_pool_cur[s] = next;
			P.comp_pool_used[s] = 0u;
			memset(&ai, 0, sizeof ai);
			ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
			ai.descriptorPool = P.comp_pools[s][next];
			ai.descriptorSetCount = 1;
			ai.pSetLayouts = &P.comp_set_layout;
			ar = vkAllocateDescriptorSets(P.dev, &ai, &set);
		}
		if (ar != VK_SUCCESS)
			return 0;
		P.comp_pool_used[s]++;
		P.comp_sets[s]++;
		for (i = 0; i < n; i++)
			w[i].dstSet = set;
		vkUpdateDescriptorSets(P.dev, n, w, 0, NULL);
	}
	offsets[0] = prog_offsets[0];
	offsets[1] = prog_offsets[1];
	offsets[2] = offset;
	CTIL_N(host_vk_cmd_bind_pipeline)((uint64_t)(uintptr_t)P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, pipeline);
	vkr_cmd_bind_descriptor_sets(P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, P.comp_layout, 0, 1, &set, 0, NULL);
	bind_program_set(P.cb[P.slot], VK_PIPELINE_BIND_POINT_COMPUTE, P.comp_layout, offsets, up_index(offset));
	/* binding 2's window, which ends with the chunk at the latest */
	end = (up_index(offset) + 1u) * P.up_chunk;
	{
		uint32_t gcn_range = gcn_data_bytes();
		if (end - offset > gcn_range)
			end = offset + gcn_range;
	}
	if (end > P.up_gpu_end)
		P.up_gpu_end = end;
	flush_img_barriers(P.cb[P.slot]);
	if (indirect)
		vkr_cmd_dispatch_indirect(P.cb[P.slot], ind_buf, ind_off);
	else
		vkr_cmd_dispatch(P.cb[P.slot], gx, gy, gz);
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_INDIRECT_COMMAND_READ_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT
		| VK_ACCESS_INDEX_READ_BIT
		| VK_ACCESS_UNIFORM_READ_BIT | VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
		| VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_HOST_READ_BIT;
	{
		VkPipelineStageFlags dst_stage = VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT
			| VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT
			| VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT
			| VK_PIPELINE_STAGE_HOST_BIT;
#if defined(VK_EXT_conditional_rendering)
		if (P.cond_render) {
			mb.dstAccessMask |= VK_ACCESS_CONDITIONAL_RENDERING_READ_BIT_EXT;
			dst_stage |= VK_PIPELINE_STAGE_CONDITIONAL_RENDERING_BIT_EXT;
		}
#endif
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, dst_stage,
			0, 1, &mb, 0, NULL, 0, NULL);
	}
	return 1;
}

/* in the frame, outside a rendering: PIPELINE over GX x GY x GZ workgroups; set 0 written by the N
   writes at WRITES (VkWriteDescriptorSet, their set filled in here), the data at OFFSET (set 1,
   binding 2). A barrier after: what it stored is seen by the commands that follow */
int32_t CTIL_N(host_vkp_compute_dispatch)(uint64_t pipeline, uint32_t offset, uint32_t n, uint64_t writes,
	uint32_t gx, uint32_t gy, uint32_t gz)
{
	return vkp_compute_dispatch_impl(pipeline, offset, n, writes, 0, gx, gy, gz, VK_NULL_HANDLE, 0);
}

/* Indirect compute dispatch reading {gx, gy, gz} from upload ring (ARG_SRC=1) or persistent SSBO (ARG_SRC=2). */
int32_t CTIL_N(host_vkp_compute_dispatch_indirect)(uint64_t pipeline, uint32_t offset, uint32_t n, uint64_t writes,
	uint32_t arg_src, uint64_t arg_off)
{
	VkBuffer ind_buf = VK_NULL_HANDLE;
	VkDeviceSize ind_off = 0;
	if (!P.open || (arg_off & 3u) != 0u)
		return 0;
	if (arg_src == 1u) {
		uint64_t chunk, loc;
		if (P.up_chunk == 0u)
			return 0;
		chunk = arg_off / (uint64_t)P.up_chunk;
		loc = arg_off % (uint64_t)P.up_chunk;
		if (chunk >= (uint64_t)P.up_n || !P.up_buf[chunk] ||
		    loc > (uint64_t)P.up_chunk || (uint64_t)P.up_chunk - loc < 12u)
			return 0;
		ind_buf = P.up_buf[chunk];
		ind_off = (VkDeviceSize)loc;
	} else if (arg_src == 2u) {
		if (!P.ssbo_buf || arg_off > (uint64_t)P.ssbo_size || (uint64_t)P.ssbo_size - arg_off < 12u)
			return 0;
		ind_buf = P.ssbo_buf;
		ind_off = (VkDeviceSize)arg_off;
	} else {
		return 0;
	}
	return vkp_compute_dispatch_impl(pipeline, offset, n, writes, 1, 0, 0, 0, ind_buf, ind_off);
}

uint32_t CTIL_N(host_vkp_has_draw_indirect_count)(void)
{
	return (P.open && P.cmd_draw_indirect_count && P.cmd_draw_indexed_indirect_count) ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_has_draw_indirect_first_instance)(void)
{
	return (P.open && P.draw_indirect_first_instance) ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_has_multi_draw_indirect)(void)
{
	return (P.open && P.multi_draw_indirect) ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_max_vertex_attrib_divisor)(void)
{
	return (P.open && P.vertex_attrib_divisor) ? P.max_vertex_attrib_divisor : 0u;
}

uint32_t CTIL_N(host_vkp_has_vertex_attrib_zero_divisor)(void)
{
	return (P.open && P.vertex_attrib_divisor && P.vertex_attrib_zero_divisor) ? 1u : 0u;
}

/* Async GPU-side semaphore release + guest 614.4 MHz timestamp write into persistent P.ssbo_buf at SSBO_OFF.
   Writes 4 bytes (lo) when FOUR_WORDS == 0, or 16 bytes ({lo, hi, ts_lo, ts_hi}) when FOUR_WORDS != 0. */
uint32_t CTIL_N(host_vkp_write_gpu_sem)(uint32_t ssbo_off, uint32_t lo, uint32_t hi,
	uint32_t four_words, uint64_t fallback_ts)
{
	VkMemoryBarrier mb;
	uint32_t bytes = four_words ? 16u : 4u;
	uint32_t align_mask = four_words ? 7u : 3u;
	if (!P.open || !P.ssbo_buf || (ssbo_off & align_mask) != 0u ||
	    (uint64_t)ssbo_off > (uint64_t)P.ssbo_size || (uint64_t)P.ssbo_size - (uint64_t)ssbo_off < (uint64_t)bytes)
		return 0u;
	if (CTIL_N(host_vkp_frame_begin)() == 0)
		return 0u;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
		| VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
		0, 1, &mb, 0, NULL, 0, NULL);
	vkr_cmd_fill_buffer(P.cb[P.slot], P.ssbo_buf, (VkDeviceSize)ssbo_off, 4u, lo);
	if (four_words) {
		vkr_cmd_fill_buffer(P.cb[P.slot], P.ssbo_buf, (VkDeviceSize)(ssbo_off + 4u), 4u, hi);
		vkr_cmd_fill_buffer(P.cb[P.slot], P.ssbo_buf, (VkDeviceSize)(ssbo_off + 8u), 4u,
			(uint32_t)(fallback_ts & 0xFFFFFFFFu));
		vkr_cmd_fill_buffer(P.cb[P.slot], P.ssbo_buf, (VkDeviceSize)(ssbo_off + 12u), 4u,
			(uint32_t)(fallback_ts >> 32));
	}
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_INDIRECT_COMMAND_READ_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT
		| VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_UNIFORM_READ_BIT
		| VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT
		| VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_HOST_READ_BIT;
	{
		VkPipelineStageFlags dst_stage = VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT
			| VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT
			| VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT
			| VK_PIPELINE_STAGE_HOST_BIT;
#if defined(VK_EXT_conditional_rendering)
		if (P.cond_render) {
			mb.dstAccessMask |= VK_ACCESS_CONDITIONAL_RENDERING_READ_BIT_EXT;
			dst_stage |= VK_PIPELINE_STAGE_CONDITIONAL_RENDERING_BIT_EXT;
		}
#endif
		vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, dst_stage,
			0, 1, &mb, 0, NULL, 0, NULL);
	}
	return 1u;
}

void CTIL_N(host_vk_cmd_draw_indirect_count)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint64_t count_buffer, uint64_t count_offset, uint32_t max_draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || !count_buffer || max_draw_count == 0 || !P.cmd_draw_indirect_count ||
	    (offset & 3u) != 0 || (count_offset & 3u) != 0 || stride < 16u || (stride & 3u) != 0)
		return;
	if (CTIL_N(vk_flush_barriers_fn))
		CTIL_N(vk_flush_barriers_fn)((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw_indirect_count((VkCommandBuffer)(uintptr_t)command_buffer, P.cmd_draw_indirect_count,
		(VkBuffer)(uintptr_t)buffer, (VkDeviceSize)offset, (VkBuffer)(uintptr_t)count_buffer,
		(VkDeviceSize)count_offset, max_draw_count, stride);
}

void CTIL_N(host_vk_cmd_draw_indexed_indirect_count)(uint64_t command_buffer, uint64_t buffer, uint64_t offset,
	uint64_t count_buffer, uint64_t count_offset, uint32_t max_draw_count, uint32_t stride)
{
	if (!command_buffer || !buffer || !count_buffer || max_draw_count == 0 || !P.cmd_draw_indexed_indirect_count ||
	    (offset & 3u) != 0 || (count_offset & 3u) != 0 || stride < 20u || (stride & 3u) != 0)
		return;
	if (CTIL_N(vk_flush_barriers_fn))
		CTIL_N(vk_flush_barriers_fn)((VkCommandBuffer)(uintptr_t)command_buffer);
	vkr_cmd_draw_indirect_count((VkCommandBuffer)(uintptr_t)command_buffer, P.cmd_draw_indexed_indirect_count,
		(VkBuffer)(uintptr_t)buffer, (VkDeviceSize)offset, (VkBuffer)(uintptr_t)count_buffer,
		(VkDeviceSize)count_offset, max_draw_count, stride);
}


/* BYTES of the upload buffer at OFFSET into guest memory at EA (after host_vkp_wait); nothing when it is device memory
   the host only writes (host_vkp_open's mode 16) */
void CTIL_N(host_vkp_upload_to_guest)(uint32_t ea, uint32_t offset, uint32_t bytes)
{
	uint8_t *q = P.open && !P.up_local ? up_at(offset, bytes) : NULL;
	static int said;
	if (P.open && P.up_local && !said++)
		fprintf(stderr, "present: the upload buffer is device memory the host only writes (host_vkp_open's mode "
			"16): it is not read back into guest memory\n");
	if (!q || (uint64_t)ea + bytes > 0x100000000ull)
		return;
	CTIL_N(mem_copy_to)(ea, q, bytes);
}

int32_t CTIL_N(host_vkp_read_upload_at)(uint32_t offset, uint32_t dst_off, uint32_t bytes)
{
	VkBuffer src_buf;
	uint32_t local;
	VkBufferCopy c;
	if (!P.open || !P.recording || !P.wb_buf || bytes == 0 ||
	    (uint64_t)dst_off + bytes > WRITEBACK_SIZE)
		return -1;
	if ((offset & 0x80000000u) != 0u) {
		local = offset & 0x7FFFFFFFu;
		if (!P.ssbo_buf || (uint64_t)local + bytes > P.ssbo_size)
			return -1;
		src_buf = P.ssbo_buf;
	} else {
		uint32_t k;
		if (P.up_n == 0 || P.up_chunk == 0)
			return -1;
		k = offset / P.up_chunk;
		local = offset % P.up_chunk;
		if (k >= P.up_n || !P.up_buf[k] || (uint64_t)local + bytes > P.up_chunk)
			return -1;
		src_buf = P.up_buf[k];
	}
	{
		VkMemoryBarrier pre;
		memset(&pre, 0, sizeof pre);
		pre.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
		pre.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
		pre.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
		vkr_cmd_pipeline_barrier(P.cb[P.slot],
			VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
			VK_PIPELINE_STAGE_TRANSFER_BIT,
			0, 1, &pre, 0, NULL, 0, NULL);
	}
	c.srcOffset = local;
	c.dstOffset = dst_off;
	c.size = bytes;
	vkr_cmd_copy_buffer(P.cb[P.slot], src_buf, P.wb_buf, 1, &c);
	return 0;
}

int32_t CTIL_N(host_vkp_read_upload)(uint32_t offset, uint32_t bytes)
{
	return CTIL_N(host_vkp_read_upload_at)(offset, 0u, bytes);
}

#define VKP_NVDEC_SLOTS 4u
#define VKP_NVDEC_SLOT_BYTES (4u * 1024u * 1024u)
#define VKP_NVDEC_VA_MASK 0x7FFFFFFFFFULL

static int vkp_ensure_nvdec_buf_locked(void)
{
	if (P.nvdec_buf)
		return 1;
	if (!P.open || !P.dev)
		return 0;
	if (make_buffer_in((VkDeviceSize)VKP_NVDEC_SLOTS * VKP_NVDEC_SLOT_BYTES,
			   VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
			   VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &P.nvdec_buf, &P.nvdec_mem, NULL, NULL) != 0) {
		P.nvdec_buf = VK_NULL_HANDLE;
		P.nvdec_mem = VK_NULL_HANDLE;
		return 0;
	}
	return 1;
}

uint32_t CTIL_N(host_vkp_nvdec_publish)(uint64_t luma_ea, uint32_t luma_lim, uint64_t chroma_ea, uint32_t chroma_lim,
	uint32_t y_pitch, uint32_t uv_pitch, uint32_t bh, uint32_t ch, uint32_t up_y_off, uint32_t up_uv_off)
{
	uint64_t yva = luma_ea & VKP_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & VKP_NVDEC_VA_MASK;
	uint32_t uv_rel = (luma_lim + 15u) & ~15u;
	uint32_t ky, ku, ly, lu, idx, i, gen;
	VkBufferCopy regs[2];
	VkMemoryBarrier mb;
	if (!P.open || !P.recording || !luma_ea || !chroma_ea || !luma_lim || !chroma_lim ||
	    P.up_n == 0 || P.up_chunk == 0 || (uint64_t)uv_rel + (uint64_t)chroma_lim > VKP_NVDEC_SLOT_BYTES)
		return 0u;
	ky = up_y_off / P.up_chunk;
	ly = up_y_off % P.up_chunk;
	ku = up_uv_off / P.up_chunk;
	lu = up_uv_off % P.up_chunk;
	if (ky >= P.up_n || ku >= P.up_n || !P.up_buf[ky] || !P.up_buf[ku] ||
	    (uint64_t)ly + luma_lim > P.up_chunk || (uint64_t)lu + chroma_lim > P.up_chunk)
		return 0u;
	pthread_mutex_lock(&nvdec_lock);
	if (!vkp_ensure_nvdec_buf_locked()) {
		pthread_mutex_unlock(&nvdec_lock);
		return 0u;
	}
	idx = VKP_NVDEC_SLOTS;
	for (i = 0; i < VKP_NVDEC_SLOTS; i++) {
		if (P.nvdec_slots[i].valid && P.nvdec_slots[i].luma_ea == yva && P.nvdec_slots[i].chroma_ea == uva) {
			idx = i;
			break;
		}
	}
	if (idx >= VKP_NVDEC_SLOTS) {
		idx = P.nvdec_next % VKP_NVDEC_SLOTS;
		P.nvdec_next++;
	}
	gen = ++P.nvdec_gen_ctr;
	if (!gen)
		gen = ++P.nvdec_gen_ctr;
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_HOST_WRITE_BIT | VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_HOST_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &mb, 0, NULL, 0, NULL);
	regs[0].srcOffset = ly;
	regs[0].dstOffset = (VkDeviceSize)idx * VKP_NVDEC_SLOT_BYTES;
	regs[0].size = luma_lim;
	regs[1].srcOffset = lu;
	regs[1].dstOffset = (VkDeviceSize)idx * VKP_NVDEC_SLOT_BYTES + uv_rel;
	regs[1].size = chroma_lim;
	if (ky == ku) {
		vkr_cmd_copy_buffer(P.cb[P.slot], P.up_buf[ky], P.nvdec_buf, 2, regs);
	} else {
		vkr_cmd_copy_buffer(P.cb[P.slot], P.up_buf[ky], P.nvdec_buf, 1, &regs[0]);
		vkr_cmd_copy_buffer(P.cb[P.slot], P.up_buf[ku], P.nvdec_buf, 1, &regs[1]);
	}
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
		0, 1, &mb, 0, NULL, 0, NULL);
	P.nvdec_slots[idx].valid = 1u;
	P.nvdec_slots[idx].luma_ea = yva;
	P.nvdec_slots[idx].luma_lim = luma_lim;
	P.nvdec_slots[idx].chroma_ea = uva;
	P.nvdec_slots[idx].chroma_lim = chroma_lim;
	P.nvdec_slots[idx].y_bytes = luma_lim;
	P.nvdec_slots[idx].uv_bytes = chroma_lim;
	P.nvdec_slots[idx].y_pitch = y_pitch;
	P.nvdec_slots[idx].uv_pitch = uv_pitch;
	P.nvdec_slots[idx].bh = bh;
	P.nvdec_slots[idx].gen = gen;
	P.nvdec_slots[idx].ch = ch;
	P.nvdec_slots[idx].uv_off = uv_rel;
	pthread_mutex_unlock(&nvdec_lock);
	return idx + 1u;
}

uint32_t CTIL_N(host_vkp_nvdec_find)(uint64_t luma_ea, uint64_t chroma_ea)
{
	uint64_t yva = luma_ea & VKP_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & VKP_NVDEC_VA_MASK;
	uint32_t i, res = 0u;
	if (!P.open || !luma_ea || !chroma_ea)
		return 0u;
	pthread_mutex_lock(&nvdec_lock);
	if (P.nvdec_buf) {
		for (i = 0; i < VKP_NVDEC_SLOTS; i++) {
			if (P.nvdec_slots[i].valid && P.nvdec_slots[i].luma_ea == yva &&
			    P.nvdec_slots[i].chroma_ea == uva) {
				res = i + 1u;
				break;
			}
		}
	}
	pthread_mutex_unlock(&nvdec_lock);
	return res;
}

uint32_t CTIL_N(host_vkp_nvdec_info)(uint32_t slot1, uint32_t field)
{
	uint32_t idx, res = 0u;
	if (!slot1 || slot1 > VKP_NVDEC_SLOTS)
		return 0u;
	idx = slot1 - 1u;
	pthread_mutex_lock(&nvdec_lock);
	if (P.nvdec_slots[idx].valid) {
		switch (field) {
		case 0u: res = P.nvdec_slots[idx].y_bytes; break;
		case 1u: res = P.nvdec_slots[idx].uv_bytes; break;
		case 2u: res = P.nvdec_slots[idx].y_pitch; break;
		case 3u: res = P.nvdec_slots[idx].uv_pitch; break;
		case 4u: res = P.nvdec_slots[idx].bh; break;
		case 5u: res = P.nvdec_slots[idx].gen; break;
		default: res = 0u; break;
		}
	}
	pthread_mutex_unlock(&nvdec_lock);
	return res;
}

uint32_t CTIL_N(host_vkp_nvdec_copy_to_stage)(uint32_t slot1, uint64_t luma_ea, uint64_t chroma_ea, uint32_t gen,
	uint32_t dst_y_off, uint32_t dst_uv_off)
{
	uint64_t yva = luma_ea & VKP_NVDEC_VA_MASK;
	uint64_t uva = chroma_ea & VKP_NVDEC_VA_MASK;
	uint32_t idx, ky, ku, ly, lu;
	VkBufferCopy regs[2];
	VkMemoryBarrier mb;
	if (!P.open || !P.recording || !slot1 || slot1 > VKP_NVDEC_SLOTS || !gen ||
	    P.up_n == 0 || P.up_chunk == 0)
		return 0u;
	idx = slot1 - 1u;
	ky = dst_y_off / P.up_chunk;
	ly = dst_y_off % P.up_chunk;
	ku = dst_uv_off / P.up_chunk;
	lu = dst_uv_off % P.up_chunk;
	if (ky >= P.up_n || ku >= P.up_n || !P.up_buf[ky] || !P.up_buf[ku])
		return 0u;
	pthread_mutex_lock(&nvdec_lock);
	if (!P.nvdec_buf || !P.nvdec_slots[idx].valid ||
	    P.nvdec_slots[idx].luma_ea != yva || P.nvdec_slots[idx].chroma_ea != uva ||
	    P.nvdec_slots[idx].gen != gen ||
	    (uint64_t)ly + P.nvdec_slots[idx].y_bytes > P.up_chunk ||
	    (uint64_t)lu + P.nvdec_slots[idx].uv_bytes > P.up_chunk) {
		pthread_mutex_unlock(&nvdec_lock);
		return 0u;
	}
	regs[0].srcOffset = (VkDeviceSize)idx * VKP_NVDEC_SLOT_BYTES;
	regs[0].dstOffset = ly;
	regs[0].size = P.nvdec_slots[idx].y_bytes;
	regs[1].srcOffset = (VkDeviceSize)idx * VKP_NVDEC_SLOT_BYTES + P.nvdec_slots[idx].uv_off;
	regs[1].dstOffset = lu;
	regs[1].size = P.nvdec_slots[idx].uv_bytes;
	if (ky == ku) {
		vkr_cmd_copy_buffer(P.cb[P.slot], P.nvdec_buf, P.up_buf[ky], 2, regs);
	} else {
		vkr_cmd_copy_buffer(P.cb[P.slot], P.nvdec_buf, P.up_buf[ky], 1, &regs[0]);
		vkr_cmd_copy_buffer(P.cb[P.slot], P.nvdec_buf, P.up_buf[ku], 1, &regs[1]);
	}
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot], VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
		0, 1, &mb, 0, NULL, 0, NULL);
	pthread_mutex_unlock(&nvdec_lock);
	return 1u;
}

uint32_t CTIL_N(host_vkp_nvdec_invalidate_va)(uint64_t va, uint64_t bytes)
{
	uint64_t w0 = va & VKP_NVDEC_VA_MASK;
	uint64_t w1 = bytes > (0xFFFFFFFFFFFFFFFFULL - w0) ? 0xFFFFFFFFFFFFFFFFULL : (w0 + bytes);
	uint32_t i, n = 0u;
	if (!va || !bytes)
		return 0u;
	pthread_mutex_lock(&nvdec_lock);
	for (i = 0; i < VKP_NVDEC_SLOTS; i++) {
		if (!P.nvdec_slots[i].valid)
			continue;
		uint64_t y0 = P.nvdec_slots[i].luma_ea;
		uint64_t y1 = y0 + P.nvdec_slots[i].luma_lim;
		uint64_t u0 = P.nvdec_slots[i].chroma_ea;
		uint64_t u1 = u0 + P.nvdec_slots[i].chroma_lim;
		if ((w0 < y1 && y0 < w1) || (w0 < u1 && u0 < w1)) {
			P.nvdec_slots[i].valid = 0u;
			n++;
		}
	}
	pthread_mutex_unlock(&nvdec_lock);
	return n;
}

void CTIL_N(host_vkp_nvdec_invalidate_ch)(uint32_t ch)
{
	uint32_t i;
	pthread_mutex_lock(&nvdec_lock);
	for (i = 0; i < VKP_NVDEC_SLOTS; i++) {
		if (ch == 0xFFFFFFFFu || P.nvdec_slots[i].ch == ch)
			P.nvdec_slots[i].valid = 0u;
	}
	pthread_mutex_unlock(&nvdec_lock);
}

/* submit what the frame recorded without showing anything (host_vkp_wait waits for it);
 * when flip_up != 0, rotate the 2-slot upload half so the next frame_begin retires only
 * submissions tagged with the reused upload half instead of draining all in-flight slots. */
static void vkp_flush_impl(int flip_up)
{
	uint32_t s = P.slot;
	if (!P.open)
		return;
	if (P.recording) {
		if (P.cond_active)
			CTIL_N(host_vkp_cond_end)();
		if (P.q_active && P.qpool[s]) {
			vkr_cmd_query_op(P.cb[s], P.qpool[s], VKR_QUERY_END, P.q_used[s], 0, 0);
			P.q_used[s]++;
			P.q_active = 0;
		}
		flush_img_barriers(P.cb[s]);
		P.recording = 0;
		if (vkp_enqueue_slot(s, 0, 0) == 0) {
			P.submitted[s] = 1;
			gpu_slot_mark_submitted(&P.sr, s);
			P.last_submit_slot = s;
		} else {
			vkp_retire_failed_enqueue(s);
		}
		gpu_slot_advance(&P.sr, &P.slot, P.in_flight, flip_up);
	} else if (flip_up && P.in_flight > 1u) {
		P.sr.cur_up ^= 1u;
		P.sr.up_switched = 1;
	}
}

void CTIL_N(host_vkp_flush)(void)
{
	vkp_flush_impl(0);
}

void CTIL_N(host_vkp_flush_flip_upload)(void)
{
	vkp_flush_impl(1);
}

uint32_t CTIL_N(host_vkp_query_begin)(void)
{
	uint32_t s = P.slot;
	if (!P.open || !P.recording || !P.qpool[s] || P.q_active || P.q_used[s] >= QUERY_POOL_CAP)
		return 0;
	if (P.q_used[s] == 0 || P.q_slot_gen[s] != P.q_gen) {
		P.q_slot_gen[s] = P.q_gen;
		P.q_base[s] = P.q_used[s];
	}
	vkr_cmd_query_op(P.cb[s], P.qpool[s], VKR_QUERY_BEGIN, P.q_used[s], 0,
			P.occ_precise ? VK_QUERY_CONTROL_PRECISE_BIT : 0);
	P.q_active = 1;
	return 1;
}

void CTIL_N(host_vkp_query_end)(void)
{
	uint32_t s = P.slot;
	if (!P.q_active)
		return;
	vkr_cmd_query_op(P.cb[s], P.qpool[s], VKR_QUERY_END, P.q_used[s], 0, 0);
	P.q_used[s]++;
	P.q_active = 0;
}

uint32_t CTIL_N(host_vkp_query_room)(void)
{
	uint32_t s = P.slot;
	if (!P.open || !P.qpool[s] || P.q_used[s] >= QUERY_POOL_CAP)
		return 0;
	return QUERY_POOL_CAP - P.q_used[s];
}

void CTIL_N(host_vkp_query_clear)(void)
{
	P.q_accum = 0;
	VKP_STATE_SYNC();
	P.q_gen++;
	if (P.recording) {
		P.q_slot_gen[P.slot] = P.q_gen;
		P.q_base[P.slot] = P.q_used[P.slot];
	}
}

#ifndef CTIL_HOST_BODY_HOST_VKP_QUERY_READ
uint64_t CTIL_N(host_vkp_query_read)(void)
{
	return P.q_accum;
}
#endif

uint32_t CTIL_N(host_vkp_query_mark)(void)
{
	uint32_t id, k;
	if (!P.open || !P.qpool[P.slot] || P.q_mark_n >= QUERY_MARK_CAP)
		return 0;
	id = P.q_mark_n++;
	P.q_marks[id].accum = P.q_accum;
	for (k = 0; k < FRAMES_IN_FLIGHT; k++) {
		if (P.q_slot_gen[k] == P.q_gen && P.q_base[k] < P.q_used[k]) {
			P.q_marks[id].begin[k] = P.q_base[k];
			P.q_marks[id].end[k] = P.q_used[k];
		} else {
			P.q_marks[id].begin[k] = 0;
			P.q_marks[id].end[k] = 0;
		}
	}
	return id + 1u;
}

uint64_t CTIL_N(host_vkp_query_mark_read)(uint32_t id)
{
	if (id == 0)
		return P.q_accum;
	if (id > P.q_mark_n)
		return 0;
	return P.q_marks[id - 1u].accum;
}

void CTIL_N(host_vkp_query_marks_reset)(void)
{
	P.q_mark_n = 0;
}

/* Copy current-slot occlusion query segments of 1-based mark ID directly into P.up_buf at byte
   offset DST_OFF (8-byte aligned, up to MAX_SEGS 64-bit counts) without stalling the CPU.
   Must be called outside an active render pass (caller ends pass first).
   Emits TRANSFER_WRITE -> SHADER_READ barrier for the compute predicate shader that follows.
   Returns segment count (0..MAX_SEGS) on success, or 0xFFFFFFFFu when CPU fallback is needed. */
uint32_t CTIL_N(host_vkp_query_copy_mark)(uint32_t id, uint32_t dst_off, uint32_t max_segs)
{
	uint32_t s = P.slot, k, begin, end, count, dk, dloc;
	VkMemoryBarrier mb;
	if (!P.open || !P.recording || !P.qpool[s] || P.q_active || id == 0u || id > P.q_mark_n ||
	    (dst_off & 7u) != 0u || P.up_chunk == 0u)
		return 0xFFFFFFFFu;
	/* If another in-flight slot still holds uncollected segments for this mark, fall back. */
	for (k = 0; k < FRAMES_IN_FLIGHT; k++) {
		if (k != s && P.q_marks[id - 1u].begin[k] < P.q_marks[id - 1u].end[k])
			return 0xFFFFFFFFu;
	}
	begin = P.q_marks[id - 1u].begin[s];
	end = P.q_marks[id - 1u].end[s];
	if (begin >= end)
		return 0u;
	count = end - begin;
	if (count > max_segs)
		return 0xFFFFFFFFu;
	dk = up_index(dst_off);
	dloc = dst_off - dk * P.up_chunk;
	if (dk >= P.up_n || !P.up_buf[dk] || (uint64_t)dloc + (uint64_t)count * 8u > P.up_chunk)
		return 0xFFFFFFFFu;
	vkr_cmd_copy_query_pool_results(P.cb[s], P.qpool[s], begin, count,
				  P.up_buf[dk], (VkDeviceSize)dloc, 8u,
				  VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT);
	memset(&mb, 0, sizeof mb);
	mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
	vkr_cmd_pipeline_barrier(P.cb[s],
			     VK_PIPELINE_STAGE_TRANSFER_BIT,
			     VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
			     0, 1, &mb, 0, NULL, 0, NULL);
	return count;
}

uint64_t CTIL_N(host_vkp_so_buf_make)(uint64_t bytes)
{
	uint32_t i;
	VkDeviceSize sz = (bytes + 255u) & ~255ull;
	if (!P.open || !P.so_vertex_stores || sz == 0)
		return 0;
	for (i = 0; i < PRESENT_SO_BUFS; i++)
		if (!P.so_bufs[i].buf) {
			VkCommandBuffer zcb;
			if (make_buffer_in(sz,
					   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_VERTEX_BUFFER_BIT |
					   VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
					   VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
					   &P.so_bufs[i].buf, &P.so_bufs[i].mem, NULL, NULL))
				return 0;
			zcb = one_shot_begin();
			if (zcb) {
				VkBufferMemoryBarrier zbb;
				memset(&zbb, 0, sizeof zbb);
				vkr_cmd_fill_buffer(zcb, P.so_bufs[i].buf, 0, sz, 0);
				zbb.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
				zbb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
				zbb.dstAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT |
						    VK_ACCESS_TRANSFER_READ_BIT;
				zbb.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
				zbb.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
				zbb.buffer = P.so_bufs[i].buf;
				zbb.offset = 0;
				zbb.size = sz;
				vkr_cmd_pipeline_barrier(zcb, VK_PIPELINE_STAGE_TRANSFER_BIT,
						     VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT |
						     VK_PIPELINE_STAGE_TRANSFER_BIT,
						     0, 0, NULL, 1, &zbb, 0, NULL);
				one_shot_end(zcb);
			}
			P.so_bufs[i].sz = sz;
			return (uint64_t)(uintptr_t)P.so_bufs[i].buf;
		}
	return 0;
}

void CTIL_N(host_vkp_so_buf_free)(uint64_t buf_h)
{
	VkBuffer b = (VkBuffer)(uintptr_t)buf_h;
	uint32_t i;
	if (!b || !P.open)
		return;
	for (i = 0; i < PRESENT_SO_BUFS; i++)
		if (P.so_bufs[i].buf == b) {
			VkBuffer old_buf = P.so_bufs[i].buf;
			VkDeviceMemory old_mem = P.so_bufs[i].mem;
			P.so_bufs[i].buf = VK_NULL_HANDLE;
			P.so_bufs[i].mem = VK_NULL_HANDLE;
			P.so_bufs[i].sz = 0;
			P.so_last_valid = 0;
			if (P.recording || gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT)) {
				uint64_t ticket = gpu_timeline_defer_ticket(&P.tl, P.recording);
				if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_SO_BUF, 0u,
						   (uint64_t)(uintptr_t)old_buf,
						   (uint64_t)(uintptr_t)old_mem, NULL) != 0) {
					vkp_reclaim_deferred();
					if (gpu_defer_push(&P.defer_ring, ticket, VKP_DEFER_SO_BUF, 0u,
							   (uint64_t)(uintptr_t)old_buf,
							   (uint64_t)(uintptr_t)old_mem, NULL) != 0) {
						if (P.recording)
							CTIL_N(host_vkp_flush)();
						device_wait_idle();
						drain_all_retire();
						gpu_defer_drain_all(&P.defer_ring, vkp_defer_free_cb, NULL);
						vkDestroyBuffer(P.dev, old_buf, NULL);
						vkFreeMemory(P.dev, old_mem, NULL);
					}
				}
			} else {
				vkr_drain_before_destroy();
				vkDestroyBuffer(P.dev, old_buf, NULL);
				vkFreeMemory(P.dev, old_mem, NULL);
			}
			return;
		}
}

uint32_t CTIL_N(host_vkp_so_bind)(uint64_t cb_h, uint64_t b0, uint64_t b1, uint64_t b2, uint64_t b3, uint32_t param_off)
{
	VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)cb_h;
	VkBuffer bufs[4];
	uint32_t chunk, local, i;
	if (!P.open || !P.so_vertex_stores || !cb || !P.so_layout || !P.up_chunk) {
		return 0;
	}
	chunk = param_off / P.up_chunk;
	local = param_off % P.up_chunk;
	if (chunk >= P.up_n)
		return 0;
	bufs[0] = b0 ? (VkBuffer)(uintptr_t)b0 : P.so_dummy;
	bufs[1] = b1 ? (VkBuffer)(uintptr_t)b1 : P.so_dummy;
	bufs[2] = b2 ? (VkBuffer)(uintptr_t)b2 : P.so_dummy;
	bufs[3] = b3 ? (VkBuffer)(uintptr_t)b3 : P.so_dummy;
	if (!P.so_last_valid || P.so_last_slot != P.slot || P.so_last_chunk != chunk ||
	    memcmp(P.so_last_buf, bufs, sizeof bufs) != 0) {
		VkDescriptorSetAllocateInfo ai;
		VkDescriptorSet set = VK_NULL_HANDLE;
		VkDescriptorBufferInfo bi[5];
		VkWriteDescriptorSet w[2];
		memset(&ai, 0, sizeof ai);
		ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
		ai.descriptorPool = P.so_pool[P.slot];
		ai.descriptorSetCount = 1;
		ai.pSetLayouts = &P.so_layout;
		if (vkAllocateDescriptorSets(P.dev, &ai, &set) != VK_SUCCESS)
			return 0;
		for (i = 0; i < 4; i++) {
			bi[i].buffer = bufs[i];
			bi[i].offset = 0;
			bi[i].range = VK_WHOLE_SIZE;
		}
		bi[4].buffer = P.up_buf[chunk];
		bi[4].offset = 0;
		bi[4].range = 48;
		memset(w, 0, sizeof w);
		w[0].sType = w[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
		w[0].dstSet = w[1].dstSet = set;
		w[0].dstBinding = 8;
		w[0].descriptorCount = 4;
		w[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
		w[0].pBufferInfo = bi;
		w[1].dstBinding = 12;
		w[1].descriptorCount = 1;
		w[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER_DYNAMIC;
		w[1].pBufferInfo = &bi[4];
		vkUpdateDescriptorSets(P.dev, 2, w, 0, NULL);
		memcpy(P.so_last_buf, bufs, sizeof bufs);
		P.so_last_chunk = chunk;
		P.so_last_slot = P.slot;
		P.so_last_set = set;
		P.so_last_valid = 1;
	}
	vkr_cmd_bind_descriptor_sets(cb, VK_PIPELINE_BIND_POINT_GRAPHICS, P.layout, 2, 1, &P.so_last_set, 1, &local);
	return 1;
}

void CTIL_N(host_vkp_so_barrier)(uint64_t cb_h, uint64_t buf_h)
{
	VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)cb_h;
	VkBuffer b = (VkBuffer)(uintptr_t)buf_h;
	VkBufferMemoryBarrier bb;
	if (!P.open || !cb || !b)
		return;
	memset(&bb, 0, sizeof bb);
	bb.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
	bb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT |
			   VK_ACCESS_TRANSFER_READ_BIT;
	bb.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT |
			   VK_ACCESS_TRANSFER_READ_BIT;
	bb.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb.buffer = b;
	bb.offset = 0;
	bb.size = VK_WHOLE_SIZE;
	vkr_cmd_pipeline_barrier(cb,
			     VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_VERTEX_INPUT_BIT |
			     VK_PIPELINE_STAGE_TRANSFER_BIT,
			     VK_PIPELINE_STAGE_VERTEX_INPUT_BIT | VK_PIPELINE_STAGE_VERTEX_SHADER_BIT |
			     VK_PIPELINE_STAGE_TRANSFER_BIT,
			     0, 0, NULL, 1, &bb, 0, NULL);
}

uint32_t CTIL_N(host_vkp_so_copy_to_upload)(uint64_t cb_h, uint64_t buf_h, uint64_t src_off, uint32_t dst_off, uint32_t bytes)
{
	VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)cb_h;
	VkBuffer src = (VkBuffer)(uintptr_t)buf_h;
	VkBufferMemoryBarrier bb[2];
	VkBufferCopy reg;
	VkDeviceSize src_sz = 0;
	uint32_t i, chunk, local;
	if (!P.open || !cb || !src || bytes == 0 || !P.up_chunk)
		return 0;
	for (i = 0; i < PRESENT_SO_BUFS; i++)
		if (P.so_bufs[i].buf == src) {
			src_sz = P.so_bufs[i].sz;
			break;
		}
	if (src_sz == 0 || src_off > src_sz || bytes > src_sz - src_off)
		return 0;
	chunk = dst_off / P.up_chunk;
	local = dst_off % P.up_chunk;
	if (chunk >= P.up_n || (uint64_t)local + bytes > P.up_chunk)
		return 0;
	memset(bb, 0, sizeof bb);
	bb[0].sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
	bb[0].srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
	bb[0].dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	bb[0].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb[0].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb[0].buffer = src;
	bb[0].offset = src_off;
	bb[0].size = bytes;
	vkr_cmd_pipeline_barrier(cb, VK_PIPELINE_STAGE_VERTEX_SHADER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			     0, 0, NULL, 1, &bb[0], 0, NULL);
	reg.srcOffset = src_off;
	reg.dstOffset = local;
	reg.size = bytes;
	vkr_cmd_copy_buffer(cb, src, P.up_buf[chunk], 1, &reg);
	bb[1].sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
	bb[1].srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	bb[1].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
	bb[1].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb[1].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bb[1].buffer = P.up_buf[chunk];
	bb[1].offset = local;
	bb[1].size = bytes;
	vkr_cmd_pipeline_barrier(cb, VK_PIPELINE_STAGE_TRANSFER_BIT,
			     VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
			     0, 0, NULL, 1, &bb[1], 0, NULL);
	return 1;
}

uint32_t CTIL_N(host_vkp_has_cond_render)(void)
{
	return (P.open && P.cond_render) ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_has_sto_fmtless)(void)
{
	return (P.open && P.sto_write_no_fmt && P.sto_read_no_fmt) ? 1u : 0u;
}

uint32_t CTIL_N(host_vkp_cond_begin)(uint64_t buffer, uint64_t offset, uint32_t invert)
{
#if defined(VK_EXT_conditional_rendering)
	VkConditionalRenderingBeginInfoEXT bi;
	if (!P.open || !P.cond_render || !P.cmd_begin_cond || !P.recording || !buffer || (offset & 3u) != 0)
		return 0u;
	if (P.cond_active)
		CTIL_N(host_vkp_cond_end)();
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_CONDITIONAL_RENDERING_BEGIN_INFO_EXT;
	bi.buffer = (VkBuffer)(uintptr_t)buffer;
	bi.offset = (VkDeviceSize)offset;
	bi.flags = invert ? VK_CONDITIONAL_RENDERING_INVERTED_BIT_EXT : 0u;
	vkr_cmd_begin_cond_render(P.cb[P.slot], P.cmd_begin_cond, &bi);
	P.cond_active = 1u;
	return 1u;
#else
	(void)buffer; (void)offset; (void)invert;
	return 0u;
#endif
}

uint32_t CTIL_N(host_vkp_mesh_supported)(void)
{
#ifdef VK_EXT_mesh_shader
	return (P.open && P.mesh_shader && P.cmd_draw_mesh_tasks) ? 1u : 0u;
#else
	return 0u;
#endif
}

void CTIL_N(host_vkp_cond_end)(void)
{
#if defined(VK_EXT_conditional_rendering)
	if (P.open && P.cond_render && P.cmd_end_cond && P.recording && P.cond_active) {
		vkr_cmd_end_cond_render(P.cb[P.slot], P.cmd_end_cond);
		P.cond_active = 0u;
	}
#endif
}

uint64_t CTIL_N(host_vkp_mesh_pipeline)(uint64_t ts_mod, uint64_t ms_mod, uint64_t fs_mod,
	uint32_t color_fmt, uint32_t depth_fmt, uint32_t flags)
{
#ifdef VK_EXT_mesh_shader
	VkPipelineShaderStageCreateInfo stages[3];
	VkPipelineViewportStateCreateInfo vp;
	VkPipelineRasterizationStateCreateInfo rs;
	VkPipelineMultisampleStateCreateInfo ms;
	VkPipelineDepthStencilStateCreateInfo ds;
	VkPipelineColorBlendAttachmentState ba;
	VkPipelineColorBlendStateCreateInfo cb;
	VkDynamicState dyn_states[2];
	VkPipelineDynamicStateCreateInfo dyn;
	VkPipelineRenderingCreateInfo rend;
	VkGraphicsPipelineCreateInfo ci;
	VkFormat cfmt = (VkFormat)color_fmt;
	VkPipeline pipe = VK_NULL_HANDLE;
	uint32_t nstages = 0;
	VkResult r;
	if (!P.open || !P.mesh_shader || !ms_mod || !fs_mod)
		return 0;
	memset(stages, 0, sizeof stages);
	if (ts_mod) {
		stages[nstages].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
		stages[nstages].stage = VK_SHADER_STAGE_TASK_BIT_EXT;
		stages[nstages].module = (VkShaderModule)(uintptr_t)ts_mod;
		stages[nstages].pName = "main";
		nstages++;
	}
	stages[nstages].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	stages[nstages].stage = VK_SHADER_STAGE_MESH_BIT_EXT;
	stages[nstages].module = (VkShaderModule)(uintptr_t)ms_mod;
	stages[nstages].pName = "main";
	nstages++;
	stages[nstages].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	stages[nstages].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
	stages[nstages].module = (VkShaderModule)(uintptr_t)fs_mod;
	stages[nstages].pName = "main";
	nstages++;
	memset(&vp, 0, sizeof vp);
	vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
	vp.viewportCount = 1;
	vp.scissorCount = 1;
	memset(&rs, 0, sizeof rs);
	rs.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
	rs.polygonMode = VK_POLYGON_MODE_FILL;
	rs.cullMode = VK_CULL_MODE_NONE;
	rs.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;
	rs.lineWidth = 1.0f;
	memset(&ms, 0, sizeof ms);
	ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
	ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;
	memset(&ds, 0, sizeof ds);
	ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
	ds.depthTestEnable = (depth_fmt && (flags & 1u)) ? VK_TRUE : VK_FALSE;
	ds.depthWriteEnable = (depth_fmt && (flags & 2u)) ? VK_TRUE : VK_FALSE;
	ds.depthCompareOp = VK_COMPARE_OP_LESS_OR_EQUAL;
	memset(&ba, 0, sizeof ba);
	ba.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
			    VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
	memset(&cb, 0, sizeof cb);
	cb.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
	cb.attachmentCount = color_fmt ? 1u : 0u;
	cb.pAttachments = color_fmt ? &ba : NULL;
	dyn_states[0] = VK_DYNAMIC_STATE_VIEWPORT;
	dyn_states[1] = VK_DYNAMIC_STATE_SCISSOR;
	memset(&dyn, 0, sizeof dyn);
	dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
	dyn.dynamicStateCount = 2;
	dyn.pDynamicStates = dyn_states;
	memset(&rend, 0, sizeof rend);
	rend.sType = VK_STRUCTURE_TYPE_PIPELINE_RENDERING_CREATE_INFO;
	rend.colorAttachmentCount = color_fmt ? 1u : 0u;
	rend.pColorAttachmentFormats = color_fmt ? &cfmt : NULL;
	rend.depthAttachmentFormat = (VkFormat)depth_fmt;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
	ci.pNext = &rend;
	ci.stageCount = nstages;
	ci.pStages = stages;
	ci.pViewportState = &vp;
	ci.pRasterizationState = &rs;
	ci.pMultisampleState = &ms;
	ci.pDepthStencilState = &ds;
	ci.pColorBlendState = &cb;
	ci.pDynamicState = &dyn;
	ci.layout = P.layout;
	r = vkCreateGraphicsPipelines(P.dev, P.pipe_cache, 1, &ci, NULL, &pipe);
	if (r != VK_SUCCESS) {
		fail("vkCreateGraphicsPipelines(mesh)", r);
		return 0;
	}
	if (P.pipe_cache != VK_NULL_HANDLE)
		CTIL_N(vk_pipeline_cache_used) = 1u;
	return (uint64_t)(uintptr_t)pipe;
#else
	(void)ts_mod; (void)ms_mod; (void)fs_mod; (void)color_fmt; (void)depth_fmt; (void)flags;
	return 0;
#endif
}

void CTIL_N(host_vkp_mesh_pipeline_free)(uint64_t pipeline)
{
	if (!P.open || !pipeline)
		return;
	vkr_drain_before_destroy();
	vkDestroyPipeline(P.dev, (VkPipeline)(uintptr_t)pipeline, NULL);
}

void CTIL_N(host_vkp_cmd_draw_mesh_tasks)(uint64_t cb_h, uint32_t gx, uint32_t gy, uint32_t gz)
{
#ifdef VK_EXT_mesh_shader
	VkCommandBuffer cb = (VkCommandBuffer)(uintptr_t)cb_h;
	if (!P.open || !P.mesh_shader || !P.cmd_draw_mesh_tasks || !cb || !gx || !gy || !gz)
		return;
	vkr_cmd_draw_mesh_tasks(cb, P.cmd_draw_mesh_tasks, gx, gy, gz);
#else
	(void)cb_h; (void)gx; (void)gy; (void)gz;
#endif
}

static uint32_t vkp_pbuf_find_id(uint64_t handle)
{
	uint32_t i;
	if (!handle)
		return 0u;
	for (i = 0u; i < PBUF_POOL_MAX_ENTRIES; i++) {
		if (P.pbuf_pool.entries[i].active && P.pbuf_pool.entries[i].handle == handle)
			return i + 1u;
	}
	return 0u;
}

uint32_t CTIL_N(host_vkp_pbuf_supported_p)(void)
{
	return (P.open && P.dev != VK_NULL_HANDLE) ? 1u : 0u;
}

uint64_t CTIL_N(host_vkp_pbuf_alloc)(uint32_t bytes)
{
	VkBuffer buf = VK_NULL_HANDLE;
	VkDeviceMemory mem = VK_NULL_HANDLE;
	uint32_t id;
	if (!P.open || !P.dev || bytes == 0u || (uint64_t)bytes > P.pbuf_pool.budget_bytes)
		return 0u;
	vkp_reclaim_deferred();
	if (P.pbuf_pool.live_count >= PBUF_POOL_MAX_ENTRIES ||
	    (uint64_t)bytes > P.pbuf_pool.budget_bytes - P.pbuf_pool.live_bytes)
		return 0u;
	if (make_buffer_in((VkDeviceSize)bytes,
		    VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
		    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, &buf, &mem, NULL, NULL) != 0)
		return 0u;
	id = pbuf_pool_alloc(&P.pbuf_pool, (uint64_t)(uintptr_t)buf, (uint64_t)bytes,
		0u, (uint64_t)(uintptr_t)mem, 0u, NULL, NULL, 0u);
	if (id == 0u) {
		vkDestroyBuffer(P.dev, buf, NULL);
		vkFreeMemory(P.dev, mem, NULL);
		return 0u;
	}
	return (uint64_t)(uintptr_t)buf;
}

void CTIL_N(host_vkp_pbuf_free)(uint64_t handle)
{
	uint32_t id;
	uint64_t epoch;
	if (!P.open || !P.dev || !handle)
		return;
	id = vkp_pbuf_find_id(handle);
	if (id == 0u)
		return;
	epoch = (P.recording || gpu_slot_any(P.submitted, FRAMES_IN_FLIGHT))
		? gpu_timeline_defer_ticket(&P.tl, P.recording)
		: 0u;
	if (!pbuf_pool_free(&P.pbuf_pool, id, epoch)) {
		vkp_reclaim_deferred();
		if (!pbuf_pool_free(&P.pbuf_pool, id, epoch)) {
			struct pbuf_entry *e = &P.pbuf_pool.entries[id - 1u];
			uint64_t bh = e->handle, bm = e->slab_off, bsz = e->size;
			if (gpu_defer_push(&P.defer_ring, epoch, VKP_DEFER_PBUF, 0u, bh, bm, NULL) == 0) {
				pbuf_pool_lru_unlink(&P.pbuf_pool, id);
				if (P.pbuf_pool.live_bytes >= bsz)
					P.pbuf_pool.live_bytes -= bsz;
				else
					P.pbuf_pool.live_bytes = 0u;
				if (P.pbuf_pool.live_count > 0u)
					P.pbuf_pool.live_count--;
				memset(e, 0, sizeof *e);
			}
		}
	}
}

uint32_t CTIL_N(host_vkp_pbuf_patch)(uint64_t handle, uint32_t dst_off, uint32_t upload_off, uint32_t bytes)
{
	uint32_t id, sk, sloc;
	VkBufferCopy reg;
	VkMemoryBarrier pre, post;
	if (!P.open || !P.recording || !handle || bytes == 0u || P.up_n == 0u || P.up_chunk == 0u)
		return 0u;
	id = vkp_pbuf_find_id(handle);
	if (id == 0u || (uint64_t)dst_off + bytes > P.pbuf_pool.entries[id - 1u].size)
		return 0u;
	sk = upload_off / P.up_chunk;
	sloc = upload_off % P.up_chunk;
	if (sk >= P.up_n || !P.up_buf[sk] || (uint64_t)sloc + bytes > P.up_chunk)
		return 0u;
	memset(&pre, 0, sizeof pre);
	pre.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	pre.srcAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	pre.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_VERTEX_INPUT_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_TRANSFER_BIT,
		0, 1, &pre, 0, NULL, 0, NULL);
	reg.srcOffset = sloc;
	reg.dstOffset = dst_off;
	reg.size = bytes;
	vkr_cmd_copy_buffer(P.cb[P.slot], P.up_buf[sk], (VkBuffer)(uintptr_t)handle, 1, &reg);
	memset(&post, 0, sizeof post);
	post.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
	post.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
	post.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
	vkr_cmd_pipeline_barrier(P.cb[P.slot],
		VK_PIPELINE_STAGE_TRANSFER_BIT,
		VK_PIPELINE_STAGE_VERTEX_INPUT_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
		0, 1, &post, 0, NULL, 0, NULL);
	pbuf_pool_touch(&P.pbuf_pool, id);
	return 1u;
}

/* ---- secondary Vulkan compute offload slots (XSPE_GPU_MULTI=ON, docs/multigpu.md Step 2) ---- */

#ifdef XSPE_GPU_MULTI

#define VKP_SLOTS_MAX 8u
#define VKP_SLOT_PIPES 16u
#define VKP_SLOT_SPV_MAX 4096u
#define VKP_SLOT_PARAMS_MAX 64u
#define VKP_SLOT_DATA_MAX 65536u

struct vkp_slot_pipe {
	uint64_t hash;
	uint32_t words;
	VkPipeline pipe;
};

struct vkp_slot {
	int open;
	int in_flight;
	int uses_own_inst;
	VkPhysicalDevice pd;
	VkDevice dev;
	VkQueue queue;
	uint32_t family;
	VkCommandPool pool;
	VkCommandBuffer cb;
	VkFence fence;
	VkDescriptorSetLayout dsl;
	VkPipelineLayout pl;
	VkDescriptorPool dp;
	VkDescriptorSet ds;
	VkBuffer pbuf, dbuf;
	VkDeviceMemory pmem, dmem;
	void *pmap, *dmap;
	VkDeviceSize pcap, dcap;
	struct vkp_slot_pipe pipes[VKP_SLOT_PIPES];
	uint32_t pipe_next;
	uint32_t *pending_data;
	uint32_t pending_off;
	uint32_t pending_n;
	uint64_t submit_ns;
	uint64_t last_ns;
};

static struct vkp_slot vkp_slots[VKP_SLOTS_MAX];
static VkInstance vkp_slot_inst = VK_NULL_HANDLE;

static uint32_t vkp_slot_find_mem(VkPhysicalDevice pd, uint32_t bits, VkMemoryPropertyFlags want)
{
	VkPhysicalDeviceMemoryProperties mp;
	uint32_t i;
	vkGetPhysicalDeviceMemoryProperties(pd, &mp);
	for (i = 0; i < mp.memoryTypeCount; i++)
		if ((bits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want)
			return i;
	return UINT32_MAX;
}

static uint64_t vkp_slot_fnv1a(const uint32_t *w, uint32_t n)
{
	uint64_t h = 14695981039346656037ull;
	uint32_t i;
	for (i = 0; i < n; i++) {
		h ^= (uint64_t)w[i];
		h *= 1099511628211ull;
	}
	return h ? h : 1ull;
}

static int vkp_slot_ensure_buf(struct vkp_slot *s, VkBuffer *buf, VkDeviceMemory *mem, void **map,
	VkDeviceSize *cap, VkDeviceSize need)
{
	VkBufferCreateInfo bi;
	VkMemoryRequirements mr;
	VkMemoryAllocateInfo ai;
	VkBuffer nb = VK_NULL_HANDLE;
	VkDeviceMemory nm = VK_NULL_HANDLE;
	void *np = NULL;
	uint32_t mt;
	if (need < 16u)
		need = 16u;
	if (*buf != VK_NULL_HANDLE && *cap >= need)
		return 0;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bi.size = need;
	bi.usage = VK_BUFFER_USAGE_STORAGE_BUFFER_BIT;
	bi.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	if (vkCreateBuffer(s->dev, &bi, NULL, &nb) != VK_SUCCESS)
		return -1;
	vkGetBufferMemoryRequirements(s->dev, nb, &mr);
	mt = vkp_slot_find_mem(s->pd, mr.memoryTypeBits,
		VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
	if (mt == UINT32_MAX) {
		vkDestroyBuffer(s->dev, nb, NULL);
		return -1;
	}
	memset(&ai, 0, sizeof ai);
	ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	ai.allocationSize = mr.size;
	ai.memoryTypeIndex = mt;
	if (vkAllocateMemory(s->dev, &ai, NULL, &nm) != VK_SUCCESS ||
	    vkBindBufferMemory(s->dev, nb, nm, 0) != VK_SUCCESS ||
	    vkMapMemory(s->dev, nm, 0, need, 0, &np) != VK_SUCCESS) {
		if (nm != VK_NULL_HANDLE)
			vkFreeMemory(s->dev, nm, NULL);
		vkDestroyBuffer(s->dev, nb, NULL);
		return -1;
	}
	if (*buf != VK_NULL_HANDLE) {
		if (*map)
			vkUnmapMemory(s->dev, *mem);
		vkDestroyBuffer(s->dev, *buf, NULL);
		vkFreeMemory(s->dev, *mem, NULL);
	}
	*buf = nb;
	*mem = nm;
	*map = np;
	*cap = need;
	return 0;
}

static VkPipeline vkp_slot_get_pipe(struct vkp_slot *s, const uint32_t *spv, uint32_t spv_n)
{
	uint64_t h = vkp_slot_fnv1a(spv, spv_n);
	uint32_t i, idx;
	VkShaderModuleCreateInfo smi;
	VkShaderModule mod = VK_NULL_HANDLE;
	VkComputePipelineCreateInfo cpi;
	VkPipeline pipe = VK_NULL_HANDLE;
	for (i = 0; i < VKP_SLOT_PIPES; i++)
		if (s->pipes[i].pipe != VK_NULL_HANDLE && s->pipes[i].hash == h && s->pipes[i].words == spv_n)
			return s->pipes[i].pipe;
	memset(&smi, 0, sizeof smi);
	smi.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
	smi.codeSize = (size_t)spv_n * 4u;
	smi.pCode = spv;
	if (vkCreateShaderModule(s->dev, &smi, NULL, &mod) != VK_SUCCESS)
		return VK_NULL_HANDLE;
	memset(&cpi, 0, sizeof cpi);
	cpi.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
	cpi.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
	cpi.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
	cpi.stage.module = mod;
	cpi.stage.pName = "main";
	cpi.layout = s->pl;
	if (vkCreateComputePipelines(s->dev, VK_NULL_HANDLE, 1, &cpi, NULL, &pipe) != VK_SUCCESS)
		pipe = VK_NULL_HANDLE;
	vkDestroyShaderModule(s->dev, mod, NULL);
	if (pipe == VK_NULL_HANDLE)
		return VK_NULL_HANDLE;
	idx = s->pipe_next % VKP_SLOT_PIPES;
	s->pipe_next++;
	if (s->pipes[idx].pipe != VK_NULL_HANDLE)
		vkDestroyPipeline(s->dev, s->pipes[idx].pipe, NULL);
	s->pipes[idx].hash = h;
	s->pipes[idx].words = spv_n;
	s->pipes[idx].pipe = pipe;
	return pipe;
}

static void vkp_slot_maybe_drop_inst(void)
{
	uint32_t i;
	if (vkp_slot_inst == VK_NULL_HANDLE)
		return;
	for (i = 0; i < VKP_SLOTS_MAX; i++)
		if (vkp_slots[i].open && vkp_slots[i].uses_own_inst)
			return;
	vkDestroyInstance(vkp_slot_inst, NULL);
	vkp_slot_inst = VK_NULL_HANDLE;
}

void CTIL_N(host_vkp_slot_close)(uint32_t slot)
{
	struct vkp_slot *s;
	uint32_t i;
	if (slot >= VKP_SLOTS_MAX)
		return;
	s = &vkp_slots[slot];
	if (!s->open && s->dev == VK_NULL_HANDLE && !s->uses_own_inst && s->pd == VK_NULL_HANDLE)
		return;
	if (s->in_flight)
		(void)CTIL_N(host_vkp_slot_wait)(slot);
	if (s->dev != VK_NULL_HANDLE) {
		vkDeviceWaitIdle(s->dev);
		for (i = 0; i < VKP_SLOT_PIPES; i++)
			if (s->pipes[i].pipe != VK_NULL_HANDLE)
				vkDestroyPipeline(s->dev, s->pipes[i].pipe, NULL);
		if (s->pbuf != VK_NULL_HANDLE) {
			if (s->pmap)
				vkUnmapMemory(s->dev, s->pmem);
			vkDestroyBuffer(s->dev, s->pbuf, NULL);
			vkFreeMemory(s->dev, s->pmem, NULL);
		}
		if (s->dbuf != VK_NULL_HANDLE) {
			if (s->dmap)
				vkUnmapMemory(s->dev, s->dmem);
			vkDestroyBuffer(s->dev, s->dbuf, NULL);
			vkFreeMemory(s->dev, s->dmem, NULL);
		}
		if (s->dp != VK_NULL_HANDLE)
			vkDestroyDescriptorPool(s->dev, s->dp, NULL);
		if (s->pl != VK_NULL_HANDLE)
			vkDestroyPipelineLayout(s->dev, s->pl, NULL);
		if (s->dsl != VK_NULL_HANDLE)
			vkDestroyDescriptorSetLayout(s->dev, s->dsl, NULL);
		if (s->fence != VK_NULL_HANDLE)
			vkDestroyFence(s->dev, s->fence, NULL);
		if (s->pool != VK_NULL_HANDLE)
			vkDestroyCommandPool(s->dev, s->pool, NULL);
		vkDestroyDevice(s->dev, NULL);
	}
	memset(s, 0, sizeof *s);
	vkp_slot_maybe_drop_inst();
}

static void vkp_slots_close_all(void)
{
	uint32_t i;
	for (i = 0; i < VKP_SLOTS_MAX; i++)
		if (vkp_slots[i].open)
			CTIL_N(host_vkp_slot_close)(i);
}

int32_t CTIL_N(host_vkp_slot_open)(uint32_t slot, uint32_t has_bdf,
	uint32_t pci_domain, uint32_t pci_bus, uint32_t pci_dev, uint32_t pci_fn)
{
	struct vkp_slot *s;
	VkInstance inst;
	int own_inst = 0;
	uint32_t npd = 0, i, nqf = 0, fam = UINT32_MAX;
	VkPhysicalDevice *pds = NULL;
	VkGpuId *ids = NULL;
	VkQueueFamilyProperties *qfs = NULL;
	int pick;
	char bdf[16];
	float prio = 1.0f;
	VkDeviceQueueCreateInfo qci;
	VkDeviceCreateInfo dci;
	VkCommandPoolCreateInfo pci;
	VkCommandBufferAllocateInfo cbai;
	VkFenceCreateInfo fci;
	VkDescriptorSetLayoutBinding binds[2];
	VkDescriptorSetLayoutCreateInfo dslci;
	VkPipelineLayoutCreateInfo plci;
	VkDescriptorPoolSize dps;
	VkDescriptorPoolCreateInfo dpci;
	VkDescriptorSetAllocateInfo dsai;

	if (slot >= VKP_SLOTS_MAX)
		return -1;
	if (has_bdf) {
		if (pci_domain > 0xFFFFu || pci_bus > 0xFFu || pci_dev >= 32u || pci_fn >= 8u)
			return -1;
		snprintf(bdf, sizeof bdf, "%04x:%02x:%02x.%x",
			(unsigned)pci_domain, (unsigned)pci_bus, (unsigned)pci_dev, (unsigned)pci_fn);
	} else {
		bdf[0] = '\0';
	}
	s = &vkp_slots[slot];
	if (s->open)
		CTIL_N(host_vkp_slot_close)(slot);

	if (P.inst != VK_NULL_HANDLE) {
		inst = P.inst;
	} else {
		if (vkp_slot_inst == VK_NULL_HANDLE) {
			VkApplicationInfo app;
			VkInstanceCreateInfo ici;
			memset(&app, 0, sizeof app);
			app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
			app.pApplicationName = CTIL_NAME;
			app.apiVersion = VK_API_VERSION_1_2;
			memset(&ici, 0, sizeof ici);
			ici.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
			ici.pApplicationInfo = &app;
			if (vkCreateInstance(&ici, NULL, &vkp_slot_inst) != VK_SUCCESS)
				return -1;
		}
		inst = vkp_slot_inst;
		own_inst = 1;
	}

	if (vkEnumeratePhysicalDevices(inst, &npd, NULL) != VK_SUCCESS || npd == 0) {
		if (own_inst)
			vkp_slot_maybe_drop_inst();
		return -1;
	}
	pds = (VkPhysicalDevice *)malloc((size_t)npd * sizeof *pds);
	ids = (VkGpuId *)malloc((size_t)npd * sizeof *ids);
	if (!pds || !ids) {
		free(pds);
		free(ids);
		if (own_inst)
			vkp_slot_maybe_drop_inst();
		return -1;
	}
	if (vkEnumeratePhysicalDevices(inst, &npd, pds) != VK_SUCCESS || npd == 0) {
		free(pds);
		free(ids);
		if (own_inst)
			vkp_slot_maybe_drop_inst();
		return -1;
	}
	for (i = 0; i < npd; i++)
		vkgpu_id_of(pds[i], &ids[i]);
	if (has_bdf) {
		pick = vkgpu_choose_bdf(ids, npd, bdf);
	} else {
		int why = 0, bad = 0;
		pick = vkgpu_choose(ids, npd, NULL, NULL, &why, &bad);
	}
	if (pick < 0 || (uint32_t)pick >= npd) {
		free(pds);
		free(ids);
		if (own_inst)
			vkp_slot_maybe_drop_inst();
		return -1;
	}
	s->pd = pds[pick];
	s->uses_own_inst = own_inst;
	free(pds);
	free(ids);

	vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &nqf, NULL);
	if (nqf == 0)
		goto fail;
	qfs = (VkQueueFamilyProperties *)malloc((size_t)nqf * sizeof *qfs);
	if (!qfs)
		goto fail;
	vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &nqf, qfs);
	for (i = 0; i < nqf; i++) {
		if ((qfs[i].queueFlags & VK_QUEUE_COMPUTE_BIT) && !(qfs[i].queueFlags & VK_QUEUE_GRAPHICS_BIT)) {
			fam = i;
			break;
		}
	}
	if (fam == UINT32_MAX) {
		for (i = 0; i < nqf; i++) {
			if (qfs[i].queueFlags & VK_QUEUE_COMPUTE_BIT) {
				fam = i;
				break;
			}
		}
	}
	free(qfs);
	if (fam == UINT32_MAX)
		goto fail;
	s->family = fam;

	memset(&qci, 0, sizeof qci);
	qci.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
	qci.queueFamilyIndex = fam;
	qci.queueCount = 1;
	qci.pQueuePriorities = &prio;
	memset(&dci, 0, sizeof dci);
	dci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
	dci.queueCreateInfoCount = 1;
	dci.pQueueCreateInfos = &qci;
	if (vkCreateDevice(s->pd, &dci, NULL, &s->dev) != VK_SUCCESS)
		goto fail;
	vkGetDeviceQueue(s->dev, fam, 0, &s->queue);

	memset(&pci, 0, sizeof pci);
	pci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
	pci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
	pci.queueFamilyIndex = fam;
	if (vkCreateCommandPool(s->dev, &pci, NULL, &s->pool) != VK_SUCCESS)
		goto fail;
	memset(&cbai, 0, sizeof cbai);
	cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
	cbai.commandPool = s->pool;
	cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
	cbai.commandBufferCount = 1;
	if (vkAllocateCommandBuffers(s->dev, &cbai, &s->cb) != VK_SUCCESS)
		goto fail;
	memset(&fci, 0, sizeof fci);
	fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
	if (vkCreateFence(s->dev, &fci, NULL, &s->fence) != VK_SUCCESS)
		goto fail;

	memset(binds, 0, sizeof binds);
	binds[0].binding = 0;
	binds[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	binds[0].descriptorCount = 1;
	binds[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	binds[1].binding = 1;
	binds[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	binds[1].descriptorCount = 1;
	binds[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
	memset(&dslci, 0, sizeof dslci);
	dslci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
	dslci.bindingCount = 2;
	dslci.pBindings = binds;
	if (vkCreateDescriptorSetLayout(s->dev, &dslci, NULL, &s->dsl) != VK_SUCCESS)
		goto fail;
	memset(&plci, 0, sizeof plci);
	plci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
	plci.setLayoutCount = 1;
	plci.pSetLayouts = &s->dsl;
	if (vkCreatePipelineLayout(s->dev, &plci, NULL, &s->pl) != VK_SUCCESS)
		goto fail;
	memset(&dps, 0, sizeof dps);
	dps.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	dps.descriptorCount = 2;
	memset(&dpci, 0, sizeof dpci);
	dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
	dpci.maxSets = 1;
	dpci.poolSizeCount = 1;
	dpci.pPoolSizes = &dps;
	if (vkCreateDescriptorPool(s->dev, &dpci, NULL, &s->dp) != VK_SUCCESS)
		goto fail;
	memset(&dsai, 0, sizeof dsai);
	dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
	dsai.descriptorPool = s->dp;
	dsai.descriptorSetCount = 1;
	dsai.pSetLayouts = &s->dsl;
	if (vkAllocateDescriptorSets(s->dev, &dsai, &s->ds) != VK_SUCCESS)
		goto fail;

	s->open = 1;
	return 0;

fail:
	CTIL_N(host_vkp_slot_close)(slot);
	return -2;
}

uint64_t CTIL_N(host_vkp_slot_device)(uint32_t slot)
{
	if (slot >= VKP_SLOTS_MAX || !vkp_slots[slot].open)
		return 0u;
	return (uint64_t)(uintptr_t)vkp_slots[slot].dev;
}

int32_t CTIL_N(host_vkp_slot_dispatch)(uint32_t slot, const uint32_t *spv, uint32_t spv_n,
	const uint32_t *params, uint32_t params_n, uint32_t *data, uint32_t data_off, uint32_t data_n,
	uint32_t gx, uint32_t gy, uint32_t gz)
{
	struct vkp_slot *s;
	VkPipeline pipe;
	VkDeviceSize pbytes, dbytes;
	VkDescriptorBufferInfo dbis[2];
	VkWriteDescriptorSet writes[2];
	VkCommandBufferBeginInfo cbi;
	VkSubmitInfo si;

	if (slot >= VKP_SLOTS_MAX || !vkp_slots[slot].open || !spv || spv_n == 0u || spv_n > VKP_SLOT_SPV_MAX ||
	    params_n > VKP_SLOT_PARAMS_MAX || (params_n > 0u && !params) ||
	    (data_n > 0u && !data) || data_off > VKP_SLOT_DATA_MAX || data_n > VKP_SLOT_DATA_MAX - data_off ||
	    gx == 0u || gy == 0u || gz == 0u)
		return -1;
	s = &vkp_slots[slot];
	if (s->in_flight && CTIL_N(host_vkp_slot_wait)(slot) != 0)
		return -1;
	pipe = vkp_slot_get_pipe(s, spv, spv_n);
	if (pipe == VK_NULL_HANDLE)
		return -1;
	pbytes = (VkDeviceSize)params_n * 4u;
	dbytes = (VkDeviceSize)data_n * 4u;
	if (vkp_slot_ensure_buf(s, &s->pbuf, &s->pmem, &s->pmap, &s->pcap, pbytes) != 0 ||
	    vkp_slot_ensure_buf(s, &s->dbuf, &s->dmem, &s->dmap, &s->dcap, dbytes) != 0)
		return -1;
	if (params && params_n > 0u)
		memcpy(s->pmap, params, (size_t)pbytes);
	if (data && data_n > 0u)
		memcpy(s->dmap, data + data_off, (size_t)dbytes);

	memset(dbis, 0, sizeof dbis);
	dbis[0].buffer = s->pbuf;
	dbis[0].range = s->pcap;
	dbis[1].buffer = s->dbuf;
	dbis[1].range = s->dcap;
	memset(writes, 0, sizeof writes);
	writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	writes[0].dstSet = s->ds;
	writes[0].dstBinding = 0;
	writes[0].descriptorCount = 1;
	writes[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	writes[0].pBufferInfo = &dbis[0];
	writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
	writes[1].dstSet = s->ds;
	writes[1].dstBinding = 1;
	writes[1].descriptorCount = 1;
	writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
	writes[1].pBufferInfo = &dbis[1];
	vkUpdateDescriptorSets(s->dev, 2, writes, 0, NULL);

	if (vkResetFences(s->dev, 1, &s->fence) != VK_SUCCESS ||
	    vkResetCommandBuffer(s->cb, 0) != VK_SUCCESS)
		return -1;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (vkBeginCommandBuffer(s->cb, &cbi) != VK_SUCCESS)
		return -1;
	vkCmdBindPipeline(s->cb, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
	vkCmdBindDescriptorSets(s->cb, VK_PIPELINE_BIND_POINT_COMPUTE, s->pl, 0, 1, &s->ds, 0, NULL);
	vkCmdDispatch(s->cb, gx, gy, gz);
	if (vkEndCommandBuffer(s->cb) != VK_SUCCESS)
		return -1;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->cb;
	s->submit_ns = CTIL_N(host_vkp_now_ns)();
	if (vkQueueSubmit(s->queue, 1, &si, s->fence) != VK_SUCCESS)
		return -1;
	s->pending_data = data;
	s->pending_off = data_off;
	s->pending_n = data_n;
	s->in_flight = 1;
	return 0;
}

int32_t CTIL_N(host_vkp_slot_wait)(uint32_t slot)
{
	struct vkp_slot *s;
	uint64_t end_ns;
	if (slot >= VKP_SLOTS_MAX || !vkp_slots[slot].open)
		return -1;
	s = &vkp_slots[slot];
	if (!s->in_flight)
		return 0;
	if (vkWaitForFences(s->dev, 1, &s->fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS) {
		s->in_flight = 0;
		s->pending_data = NULL;
		s->pending_n = 0u;
		return -1;
	}
	end_ns = CTIL_N(host_vkp_now_ns)();
	s->last_ns = end_ns > s->submit_ns ? end_ns - s->submit_ns : 1ull;
	if (s->pending_data && s->pending_n > 0u && s->dmap)
		memcpy(s->pending_data + s->pending_off, s->dmap, (size_t)s->pending_n * 4u);
	s->in_flight = 0;
	s->pending_data = NULL;
	s->pending_n = 0u;
	return 0;
}

uint64_t CTIL_N(host_vkp_slot_probe_ns)(uint32_t slot)
{
	struct vkp_slot *s;
	VkCommandBufferBeginInfo cbi;
	VkSubmitInfo si;
	uint64_t t0, t1;
	if (slot >= VKP_SLOTS_MAX || !vkp_slots[slot].open)
		return 0u;
	s = &vkp_slots[slot];
	if (s->in_flight && CTIL_N(host_vkp_slot_wait)(slot) != 0)
		return 0u;
	if (vkResetFences(s->dev, 1, &s->fence) != VK_SUCCESS ||
	    vkResetCommandBuffer(s->cb, 0) != VK_SUCCESS)
		return 0u;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (vkBeginCommandBuffer(s->cb, &cbi) != VK_SUCCESS ||
	    vkEndCommandBuffer(s->cb) != VK_SUCCESS)
		return 0u;
	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->cb;
	t0 = CTIL_N(host_vkp_now_ns)();
	if (vkQueueSubmit(s->queue, 1, &si, s->fence) != VK_SUCCESS ||
	    vkWaitForFences(s->dev, 1, &s->fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS)
		return 0u;
	t1 = CTIL_N(host_vkp_now_ns)();
	return t1 > t0 ? t1 - t0 : 1ull;
}

uint64_t CTIL_N(host_vkp_slot_last_ns)(uint32_t slot)
{
	if (slot >= VKP_SLOTS_MAX || !vkp_slots[slot].open)
		return 0u;
	return vkp_slots[slot].last_ns;
}

#else

int32_t CTIL_N(host_vkp_slot_open)(uint32_t slot, uint32_t has_bdf,
	uint32_t pci_domain, uint32_t pci_bus, uint32_t pci_dev, uint32_t pci_fn)
{
	(void)slot; (void)has_bdf; (void)pci_domain; (void)pci_bus; (void)pci_dev; (void)pci_fn;
	return -1;
}
uint64_t CTIL_N(host_vkp_slot_device)(uint32_t slot) { (void)slot; return 0u; }
int32_t CTIL_N(host_vkp_slot_dispatch)(uint32_t slot, const uint32_t *spv, uint32_t spv_n,
	const uint32_t *params, uint32_t params_n, uint32_t *data, uint32_t data_off, uint32_t data_n,
	uint32_t gx, uint32_t gy, uint32_t gz)
{
	(void)slot; (void)spv; (void)spv_n; (void)params; (void)params_n;
	(void)data; (void)data_off; (void)data_n; (void)gx; (void)gy; (void)gz;
	return -1;
}
int32_t CTIL_N(host_vkp_slot_wait)(uint32_t slot) { (void)slot; return -1; }
uint64_t CTIL_N(host_vkp_slot_probe_ns)(uint32_t slot) { (void)slot; return 0u; }
uint64_t CTIL_N(host_vkp_slot_last_ns)(uint32_t slot) { (void)slot; return 0u; }
void CTIL_N(host_vkp_slot_close)(uint32_t slot) { (void)slot; }

#endif
