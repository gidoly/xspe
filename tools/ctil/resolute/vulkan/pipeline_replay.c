/* pipeline_replay.c - standalone replay of a recorded graphics pipeline ([SCARLETNX] src/nx/gpu/vk/pipeline_replay.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 */
#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif

#include "pipeline_record.h"
#include "pipeline_record_fs.h"

#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CTIL_VK_REPLAY
#include "pipeline_record_format.inc"

union rec_align {
	uint64_t u;
	double d;
	void *p;
	void (*fn)(void);
};

typedef struct RecChunk {
	struct RecChunk *next;
	size_t used, cap;
	union rec_align data[1];
} RecChunk;

enum { RO_MODULE, RO_SAMPLER, RO_SET_LAYOUT, RO_LAYOUT, RO_PIPELINE, RO_KINDS };

typedef struct {
	uint64_t *h;
	uint64_t *hash;
	size_t n, cap;
} RecObjects;

typedef struct {
	char *text;
	char *at;
	const char *file;
	int line;
	const char *dir;
	char *why;
	size_t why_n;
	int failed;
	RecChunk *arena;
	VkDevice dev;
	RecObjects made[RO_KINDS];
	PFN_vkCreateShaderModule create_module;
	PFN_vkDestroyShaderModule destroy_module;
	PFN_vkCreateSampler create_sampler;
	PFN_vkDestroySampler destroy_sampler;
	PFN_vkCreateDescriptorSetLayout create_set_layout;
	PFN_vkDestroyDescriptorSetLayout destroy_set_layout;
	PFN_vkCreatePipelineLayout create_layout;
	PFN_vkDestroyPipelineLayout destroy_layout;
	PFN_vkCreateGraphicsPipelines create_pipelines;
	PFN_vkDestroyPipeline destroy_pipeline;
} RecReader;

#if defined(__GNUC__) || defined(__clang__)
__attribute__((format(printf, 2, 3)))
#endif
static int fail(RecReader *r, const char *fmt, ...)
{
	int w;
	va_list a;
	if (r->failed)
		return -1;
	r->failed = 1;
	w = snprintf(r->why, r->why_n, "%s:%d: ", r->file, r->line);
	va_start(a, fmt);
	if (w >= 0 && (size_t)w < r->why_n)
		vsnprintf(r->why + w, r->why_n - (size_t)w, fmt, a);
	va_end(a);
	return -1;
}

static void *take(RecReader *r, size_t size)
{
	size_t align = sizeof(union rec_align);
	void *p;
	size = (size + align - 1) / align * align;
	if (!r->arena || r->arena->used + size > r->arena->cap) {
		size_t cap = size > 65536 ? size : 65536;
		RecChunk *c = (RecChunk *)malloc(sizeof *c + cap);
		if (!c) {
			fail(r, "no memory");
			return NULL;
		}
		c->next = r->arena;
		c->used = 0;
		c->cap = cap;
		r->arena = c;
	}
	p = (unsigned char *)r->arena->data + r->arena->used;
	r->arena->used += size;
	memset(p, 0, size);
	return p;
}

static int next_line(RecReader *r, char **name, char **rest)
{
	while (*r->at) {
		char *s = r->at;
		char *end = strchr(s, '\n');
		size_t len;
		char *space;
		if (end)
			*end = '\0';
		r->at = end ? end + 1 : s + strlen(s);
		r->line++;
		len = strlen(s);
		if (len && s[len - 1] == '\r')
			s[--len] = '\0';
		while (*s == ' ')
			s++;
		if (!*s)
			continue;
		space = strchr(s, ' ');
		if (space)
			*space = '\0';
		*name = s;
		*rest = space ? space + 1 : s + strlen(s);
		return 1;
	}
	return 0;
}

static int expect(RecReader *r, const char *want, char **rest)
{
	char *name;
	if (!next_line(r, &name, rest))
		return fail(r, "the record ends where %s was to be", want);
	if (strcmp(name, want))
		return fail(r, "%s was to be here, not \"%s\"", want, name);
	return 0;
}

static int closes(RecReader *r)
{
	char *name, *rest;
	if (!next_line(r, &name, &rest) || strcmp(name, "}"))
		return fail(r, "a \"}\" was to end the block here");
	return 0;
}

static int opens(RecReader *r, const char *rest)
{
	return strcmp(rest, "{") ? fail(r, "a block (\"{\") was to start here, not \"%s\"", rest) : 0;
}

static int keep(RecReader *r, int kind, uint64_t h, uint64_t hash)
{
	RecObjects *o = &r->made[kind];
	if (o->n == o->cap) {
		size_t cap = o->cap ? o->cap * 2 : 16;
		uint64_t *nh = (uint64_t *)realloc(o->h, cap * sizeof *nh);
		uint64_t *nhash;
		if (nh)
			o->h = nh;
		nhash = nh ? (uint64_t *)realloc(o->hash, cap * sizeof *nhash) : NULL;
		if (nhash)
			o->hash = nhash;
		if (!nh || !nhash)
			return fail(r, "no memory");
		o->cap = cap;
	}
	o->h[o->n] = h;
	o->hash[o->n] = hash;
	o->n++;
	return 0;
}

static unsigned char *spirv_of(RecReader *r, const char *hash, size_t *size)
{
	char name[64];
	char *path;
	unsigned char *data;
	snprintf(name, sizeof name, "%s.spv", hash);
	path = rec_path_join(r->dir, name);
	data = path ? rec_read_file(path, size) : NULL;
	if (!data) {
		char *up = rec_path_join(r->dir, "..");
		char *there;
		snprintf(name, sizeof name, "spirv/%s.spv", hash);
		there = up ? rec_path_join(up, name) : NULL;
		data = there ? rec_read_file(there, size) : NULL;
		free(up);
		free(there);
	}
	if (!data)
		fail(r, "the SPIR-V %s is neither in %s nor in its folder's spirv", hash, r->dir);
	free(path);
	return data;
}

static int get_struct(RecReader *r, const RecDesc *d, void *s);
static int get_object(RecReader *r, const RecDesc *d, int kind, const char *rest, uint64_t *out);

static int get_chain(RecReader *r, void *s)
{
	VkBaseOutStructure *last = (VkBaseOutStructure *)s;
	for (;;) {
		char *rest, *brace;
		const RecDesc *d;
		VkBaseOutStructure *node;
		if (expect(r, "next", &rest))
			return -1;
		if (!strcmp(rest, "-"))
			return 0;
		if (!strncmp(rest, "unrecorded", 10))
			return fail(r, "a structure the recorder does not know (sType %s): the record cannot make it again",
				rest + 10);
		brace = strrchr(rest, ' ');
		if (!brace || strcmp(brace, " {"))
			return fail(r, "\"next %s\" is not \"next Name {\"", rest);
		*brace = '\0';
		d = rec_next_named(rest);
		if (!d)
			return fail(r, "%s is no structure the replay knows", rest);
		node = (VkBaseOutStructure *)take(r, d->size);
		if (!node || get_struct(r, d, node) || closes(r))
			return -1;
		last->pNext = node;
		last = node;
	}
}

static int count_of(RecReader *r, const char *rest, uint32_t *n, int *none)
{
	char *end;
	unsigned long v = strtoul(rest, &end, 10);
	if (end == rest || v > 0xffffffffUL)
		return fail(r, "\"%s\" is not a count", rest);
	*n = (uint32_t)v;
	while (*end == ' ')
		end++;
	*none = !strncmp(end, "-", 1);
	return 0;
}

static int get_field(RecReader *r, const RecField *f, unsigned char *s, const RecDesc *in)
{
	void *at = s + f->off;
	char *rest;
	uint32_t n = 0;
	int none = 0;
	void *ptr = NULL;
	char *end;

	if (f->kind == RK_NEXT)
		return get_chain(r, s);
	if (expect(r, f->name, &rest))
		return -1;

	switch (f->kind) {
	case RK_U16: {
		uint16_t v = (uint16_t)strtoul(rest, &end, 10);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_U32: {
		uint32_t v = (uint32_t)strtoul(rest, &end, 10);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_I32: {
		int32_t v = (int32_t)strtol(rest, &end, 10);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_F32: {
		float v = strtof(rest, &end);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_U64: {
		uint64_t v = (uint64_t)strtoull(rest, &end, 10);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_SIZE: {
		size_t v = (size_t)strtoull(rest, &end, 10);
		if (end == rest)
			return fail(r, "%s: no number", f->name);
		memcpy(at, &v, sizeof v);
		return 0;
	}
	case RK_STR: {
		char *copy;
		if (!strcmp(rest, "-"))
			return 0;
		copy = (char *)take(r, strlen(rest) + 1);
		if (!copy)
			return -1;
		strcpy(copy, rest);
		memcpy(at, &copy, sizeof copy);
		return 0;
	}
	case RK_F32N:
	case RK_U32N: {
		int i;
		for (i = 0; i < (int)f->n; i++) {
			if (f->kind == RK_F32N) {
				float v = strtof(rest, &end);
				memcpy((unsigned char *)at + (size_t)i * sizeof v, &v, sizeof v);
			} else {
				uint32_t v = (uint32_t)strtoul(rest, &end, 10);
				memcpy((unsigned char *)at + (size_t)i * sizeof v, &v, sizeof v);
			}
			if (end == rest)
				return fail(r, "%s: %d numbers were to be here", f->name, (int)f->n);
			rest = end;
		}
		return 0;
	}
	case RK_SUB:
		return opens(r, rest) || get_struct(r, f->desc, at) || closes(r) ? -1 : 0;
	case RK_PTR:
		if (!strcmp(rest, "-"))
			return 0;
		if (opens(r, rest) || !(ptr = take(r, f->desc->size)) || get_struct(r, f->desc, ptr) || closes(r))
			return -1;
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	case RK_ARR: {
		uint32_t i;
		if (count_of(r, rest, &n, &none))
			return -1;
		memcpy(s + f->off2, &n, sizeof n);
		if (none || !n)
			return 0;
		if (!(ptr = take(r, (size_t)n * f->desc->size)))
			return -1;
		for (i = 0; i < n; i++) {
			char *name, *more;
			if (!next_line(r, &name, &more) || strcmp(name, "{"))
				return fail(r, "%s's element %u was to start here", f->name, (unsigned)i);
			if (get_struct(r, f->desc, (unsigned char *)ptr + (size_t)i * f->desc->size) || closes(r))
				return -1;
		}
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	}
	case RK_U32S:
	case RK_F32S:
	case RK_MASK: {
		uint32_t i;
		if (!strcmp(rest, "-"))
			return 0;
		if (count_of(r, rest, &n, &none))
			return -1;
		if (f->kind != RK_MASK)
			memcpy(s + f->off2, &n, sizeof n);
		if (none || !n)
			return 0;
		if (!(ptr = take(r, (size_t)n * 4)))
			return -1;
		strtoul(rest, &end, 10);
		rest = end;
		for (i = 0; i < n; i++) {
			if (f->kind == RK_F32S)
				((float *)ptr)[i] = strtof(rest, &end);
			else
				((uint32_t *)ptr)[i] = (uint32_t)strtoul(rest, &end, 10);
			if (end == rest)
				return fail(r, "%s: %u values were to be here", f->name, (unsigned)n);
			rest = end;
		}
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	}
	case RK_BYTES: {
		size_t size = (size_t)strtoull(rest, &end, 10), i;
		if (end == rest)
			return fail(r, "%s: no size", f->name);
		memcpy(s + f->off2, &size, sizeof size);
		while (*end == ' ')
			end++;
		if (*end == '-' || !size)
			return 0;
		if (strlen(end) != size * 2 || !(ptr = take(r, size)))
			return fail(r, "%s: %llu bytes were to be here", f->name, (unsigned long long)size);
		for (i = 0; i < size; i++) {
			unsigned v;
			if (sscanf(end + 2 * i, "%2x", &v) != 1)
				return fail(r, "%s: byte %llu is not hex", f->name, (unsigned long long)i);
			((unsigned char *)ptr)[i] = (unsigned char)v;
		}
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	}
	case RK_STRS: {
		char **list;
		uint32_t i;
		if (count_of(r, rest, &n, &none))
			return -1;
		memcpy(s + f->off2, &n, sizeof n);
		if (!n)
			return 0;
		list = (char **)take(r, (size_t)n * sizeof *list);
		if (!list)
			return -1;
		for (i = 0; i < n; i++) {
			char *name, *more;
			if (!next_line(r, &name, &more))
				return fail(r, "%s: %u names were to be here", f->name, (unsigned)n);
			if (*more)
				more[-1] = ' ';
			list[i] = (char *)take(r, strlen(name) + 1);
			if (!list[i])
				return -1;
			strcpy(list[i], name);
		}
		memcpy(at, &list, sizeof list);
		return 0;
	}
	case RK_MODULE: {
		uint64_t hash;
		RecObjects *o;
		size_t i, size = 0;
		unsigned char *code;
		VkShaderModuleCreateInfo mi;
		VkShaderModule m;
		VkResult v;
		if (!strcmp(rest, "-"))
			return 0;
		if (!strcmp(rest, "unrecorded"))
			return fail(r, "a stage's shader module was made before the recorder: its SPIR-V is not in the record");
		hash = (uint64_t)strtoull(rest, &end, 16);
		o = &r->made[RO_MODULE];
		for (i = 0; i < o->n; i++) {
			if (o->hash[i] == hash) {
				memcpy(at, &o->h[i], sizeof(uint64_t));
				return 0;
			}
		}
		code = spirv_of(r, rest, &size);
		if (!code)
			return -1;
		memset(&mi, 0, sizeof mi);
		mi.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
		mi.codeSize = size;
		mi.pCode = (const uint32_t *)code;
		v = r->create_module(r->dev, &mi, NULL, &m);
		free(code);
		if (v != VK_SUCCESS)
			return fail(r, "the driver made no shader module of %s: %s", rest, rec_vk_result_str(v));
		{
			uint64_t mh = (uint64_t)(uintptr_t)m;
			memcpy(at, &mh, sizeof mh);
			return keep(r, RO_MODULE, mh, hash);
		}
	}
	case RK_CODE: {
		size_t size = 0;
		unsigned char *code = spirv_of(r, rest, &size);
		void *copy;
		if (!code)
			return -1;
		copy = take(r, size);
		if (copy)
			memcpy(copy, code, size);
		free(code);
		if (!copy)
			return -1;
		memcpy(s + f->off2, &size, sizeof size);
		memcpy(at, &copy, sizeof copy);
		return 0;
	}
	case RK_LAYOUT: {
		uint64_t h = 0;
		if (!strcmp(rest, "-"))
			return 0;
		if (get_object(r, &d_layout, RO_LAYOUT, rest, &h))
			return -1;
		memcpy(at, &h, sizeof h);
		return 0;
	}
	case RK_SETLAYOUTS:
	case RK_SAMPLERS:
	case RK_LIBS: {
		uint64_t *list;
		const RecDesc *d;
		int kind;
		uint32_t i;
		if (f->kind == RK_SAMPLERS && !strcmp(rest, "-"))
			return 0;
		if (count_of(r, rest, &n, &none))
			return -1;
		if (f->kind != RK_SAMPLERS)
			memcpy(s + f->off2, &n, sizeof n);
		if (!n)
			return 0;
		list = (uint64_t *)take(r, (size_t)n * sizeof *list);
		if (!list)
			return -1;
		d = f->kind == RK_SETLAYOUTS ? &d_set_layout
		    : f->kind == RK_SAMPLERS ? &d_sampler
		                             : &d_graphics;
		kind = f->kind == RK_SETLAYOUTS ? RO_SET_LAYOUT
		       : f->kind == RK_SAMPLERS ? RO_SAMPLER
		                                : RO_PIPELINE;
		for (i = 0; i < n; i++) {
			char *name, *more;
			if (!next_line(r, &name, &more))
				return fail(r, "%s: %u blocks were to be here", f->name, (unsigned)n);
			if (*more)
				more[-1] = ' ';
			if (get_object(r, d, kind, name, &list[i]))
				return -1;
		}
		memcpy(at, &list, sizeof list);
		return 0;
	}
	case RK_NULLH:
		return strcmp(rest, "-") ? fail(r, "%s names an object the record does not hold", f->name) : 0;
	case RK_FEATS: {
		size_t o = f->off;
		const char *c;
		for (c = rest; *c == '0' || *c == '1'; c++, o += sizeof(VkBool32)) {
			VkBool32 v;
			if (o + sizeof(VkBool32) > in->size)
				return fail(r, "%s: more features than %s has", f->name, in->name);
			v = *c == '1' ? VK_TRUE : VK_FALSE;
			memcpy(s + o, &v, sizeof v);
		}
		return 0;
	}
	case RK_FEEDBACK1:
		if (!strcmp(rest, "-"))
			return 0;
		if (!(ptr = take(r, sizeof(VkPipelineCreationFeedback))))
			return -1;
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	case RK_FEEDBACKN:
		if (!strcmp(rest, "-"))
			return 0;
		memcpy(&n, s + f->off2, sizeof n);
		if (!(ptr = take(r, (size_t)(n ? n : 1) * sizeof(VkPipelineCreationFeedback))))
			return -1;
		memcpy(at, &ptr, sizeof ptr);
		return 0;
	default:
		return fail(r, "%s is a member the replay cannot read", f->name);
	}
}

static int get_struct(RecReader *r, const RecDesc *d, void *s)
{
	int i;
	if (d->stype)
		((VkBaseOutStructure *)s)->sType = d->stype;
	for (i = 0; i < d->count; i++)
		if (get_field(r, &d->fields[i], (unsigned char *)s, d))
			return -1;
	return 0;
}

static int get_object(RecReader *r, const RecDesc *d, int kind, const char *rest, uint64_t *out)
{
	void *info;
	VkResult v;
	if (!strcmp(rest, "unrecorded"))
		return fail(r, "an object made before the recorder, or one it does not know: the record does not hold it");
	if (opens(r, rest) || !(info = take(r, d->size)) || get_struct(r, d, info) || closes(r))
		return -1;
	switch (kind) {
	case RO_SAMPLER: {
		VkSampler h = VK_NULL_HANDLE;
		v = r->create_sampler(r->dev, (const VkSamplerCreateInfo *)info, NULL, &h);
		*out = (uint64_t)(uintptr_t)h;
		break;
	}
	case RO_SET_LAYOUT: {
		VkDescriptorSetLayout h = VK_NULL_HANDLE;
		v = r->create_set_layout(r->dev, (const VkDescriptorSetLayoutCreateInfo *)info, NULL, &h);
		*out = (uint64_t)(uintptr_t)h;
		break;
	}
	case RO_LAYOUT: {
		VkPipelineLayout h = VK_NULL_HANDLE;
		v = r->create_layout(r->dev, (const VkPipelineLayoutCreateInfo *)info, NULL, &h);
		*out = (uint64_t)(uintptr_t)h;
		break;
	}
	default: {
		VkPipeline h = VK_NULL_HANDLE;
		v = r->create_pipelines(r->dev, VK_NULL_HANDLE, 1, (const VkGraphicsPipelineCreateInfo *)info, NULL, &h);
		*out = (uint64_t)(uintptr_t)h;
		break;
	}
	}
	if (v != VK_SUCCESS)
		return fail(r, "the driver made no %s: %s (%d)", d->name, rec_vk_result_str(v), (int)v);
	return keep(r, kind, *out, 0);
}

static char *read_text(RecReader *r, const char *name)
{
	char *path = rec_path_join(r->dir, name);
	size_t size = 0;
	unsigned char *data = path ? rec_read_file(path, &size) : NULL;
	char *text;
	if (!data) {
		char *up = rec_path_join(r->dir, "..");
		char *there = up ? rec_path_join(up, name) : NULL;
		data = there ? rec_read_file(there, &size) : NULL;
		free(up);
		free(there);
	}
	free(path);
	text = data ? (char *)realloc(data, size + 1) : NULL;
	if (!text) {
		free(data);
		snprintf(r->why, r->why_n, "%s is neither in %s nor in the folder above it", name, r->dir);
		r->failed = 1;
		return NULL;
	}
	text[size] = '\0';
	return text;
}

static int window_extension(const char *name)
{
	static const char *const prefixes[] = {
		"VK_KHR_swapchain",
		"VK_EXT_swapchain",
		"VK_KHR_present",
		"VK_EXT_present",
		"VK_EXT_full_screen_exclusive",
		"VK_EXT_hdr_metadata",
		"VK_KHR_incremental_present",
		"VK_GOOGLE_display_timing",
		"VK_KHR_display_swapchain",
		"VK_EXT_display_control",
		"VK_KHR_shared_presentable_image",
		"VK_AMD_display_native_hdr"
	};
	size_t i;
	for (i = 0; i < sizeof prefixes / sizeof *prefixes; i++)
		if (!strncmp(name, prefixes[i], strlen(prefixes[i])))
			return 1;
	return 0;
}

static void destroy_all(RecReader *r)
{
	size_t i;
	int k;
	for (i = r->made[RO_PIPELINE].n; i-- > 0;)
		r->destroy_pipeline(r->dev, (VkPipeline)(uintptr_t)r->made[RO_PIPELINE].h[i], NULL);
	for (i = r->made[RO_LAYOUT].n; i-- > 0;)
		r->destroy_layout(r->dev, (VkPipelineLayout)(uintptr_t)r->made[RO_LAYOUT].h[i], NULL);
	for (i = r->made[RO_SET_LAYOUT].n; i-- > 0;)
		r->destroy_set_layout(r->dev, (VkDescriptorSetLayout)(uintptr_t)r->made[RO_SET_LAYOUT].h[i], NULL);
	for (i = r->made[RO_SAMPLER].n; i-- > 0;)
		r->destroy_sampler(r->dev, (VkSampler)(uintptr_t)r->made[RO_SAMPLER].h[i], NULL);
	for (i = r->made[RO_MODULE].n; i-- > 0;)
		r->destroy_module(r->dev, (VkShaderModule)(uintptr_t)r->made[RO_MODULE].h[i], NULL);
	for (k = 0; k < RO_KINDS; k++) {
		free(r->made[k].h);
		free(r->made[k].hash);
	}
}

#define DEVICE_FN(r, dev, name, field) (r)->field = (PFN_##name)vkGetDeviceProcAddr((dev), #name)

int vk_pipeline_replay(VkInstance instance, const char *dir, VkResult *made, char *why, size_t n)
{
	RecReader r;
	VkInstance own = VK_NULL_HANDLE;
	VkDevice dev = VK_NULL_HANDLE;
	char *device_text = NULL, *pipeline_text = NULL;
	int ok = -1;
	char *rest, *name;
	uint32_t vendor = 0, device = 0, kept = 0, i, count = 0, pipelines = 0;
	char recorded_name[VK_MAX_PHYSICAL_DEVICE_NAME_SIZE];
	VkDeviceCreateInfo *di;
	VkBaseOutStructure *p;
	VkPhysicalDevice *list, phys;
	VkPhysicalDeviceProperties props;
	int found = 0, none = 0;
	VkResult v;
	VkGraphicsPipelineCreateInfo *infos;
	VkPipeline *out;

	memset(&r, 0, sizeof r);
	r.dir = dir;
	r.why = why;
	r.why_n = n;
	r.file = "device.txt";
	if (n)
		why[0] = '\0';

	if (!(device_text = read_text(&r, "device.txt")) || !(pipeline_text = read_text(&r, "pipeline.txt")))
		goto done;

	if (!instance) {
		VkApplicationInfo app;
		VkInstanceCreateInfo ii;
		memset(&app, 0, sizeof app);
		app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
		app.pApplicationName = "xspe pipeline replay";
		app.apiVersion = VK_API_VERSION_1_3;
		memset(&ii, 0, sizeof ii);
		ii.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
		ii.pApplicationInfo = &app;
		v = vkCreateInstance(&ii, NULL, &own);
		if (v != VK_SUCCESS) {
			snprintf(why, n, "no Vulkan 1.3 instance: %s (%d)", rec_vk_result_str(v), (int)v);
			goto done;
		}
		instance = own;
	}

	r.text = r.at = device_text;
	if (expect(&r, "vendorID", &rest))
		goto done;
	vendor = (uint32_t)strtoul(rest, NULL, 10);
	if (expect(&r, "deviceID", &rest))
		goto done;
	device = (uint32_t)strtoul(rest, NULL, 10);
	if (expect(&r, "driverVersion", &rest) || expect(&r, "apiVersion", &rest) || expect(&r, "deviceName", &rest))
		goto done;
	snprintf(recorded_name, sizeof recorded_name, "%s", rest);
	if (expect(&r, "VkDeviceCreateInfo", &rest) || opens(&r, rest))
		goto done;
	di = (VkDeviceCreateInfo *)take(&r, sizeof *di);
	if (!di || get_struct(&r, &d_device, di) || closes(&r))
		goto done;

	for (i = 0; i < di->enabledExtensionCount; i++) {
		if (window_extension(di->ppEnabledExtensionNames[i]))
			printf("replay: %s left out of the device: a window's, and the replay makes none\n",
				di->ppEnabledExtensionNames[i]);
		else
			((const char **)di->ppEnabledExtensionNames)[kept++] = di->ppEnabledExtensionNames[i];
	}
	di->enabledExtensionCount = kept;
	for (p = (VkBaseOutStructure *)di; p && p->pNext;) {
		const RecDesc *d = rec_next_desc(p->pNext->sType);
		if (d && (strstr(d->name, "Present") || strstr(d->name, "Swapchain"))) {
			printf("replay: %s left out of the device's features: its extension is a window's\n", d->name);
			p->pNext = p->pNext->pNext;
		} else {
			p = p->pNext;
		}
	}

	vkEnumeratePhysicalDevices(instance, &count, NULL);
	list = count ? (VkPhysicalDevice *)take(&r, count * sizeof *list) : NULL;
	if (!list) {
		if (!r.failed)
			snprintf(why, n, "the instance has no physical device");
		goto done;
	}
	vkEnumeratePhysicalDevices(instance, &count, list);
	phys = list[0];
	for (i = 0; i < count && !found; i++) {
		vkGetPhysicalDeviceProperties(list[i], &props);
		if (props.vendorID == vendor && props.deviceID == device) {
			phys = list[i];
			found = 1;
		}
	}
	if (!found) {
		vkGetPhysicalDeviceProperties(phys, &props);
		printf("replay: the record's GPU, %s (vendor %#x, device %#x), is not here: on %s (vendor %#x, device %#x)\n",
			recorded_name, (unsigned)vendor, (unsigned)device,
			props.deviceName, (unsigned)props.vendorID, (unsigned)props.deviceID);
	}

	v = vkCreateDevice(phys, di, NULL, &dev);
	if (v != VK_SUCCESS) {
		snprintf(why, n, "the device of device.txt was not made: %s (%d)", rec_vk_result_str(v), (int)v);
		goto done;
	}
	r.dev = dev;
	DEVICE_FN(&r, dev, vkCreateShaderModule, create_module);
	DEVICE_FN(&r, dev, vkDestroyShaderModule, destroy_module);
	DEVICE_FN(&r, dev, vkCreateSampler, create_sampler);
	DEVICE_FN(&r, dev, vkDestroySampler, destroy_sampler);
	DEVICE_FN(&r, dev, vkCreateDescriptorSetLayout, create_set_layout);
	DEVICE_FN(&r, dev, vkDestroyDescriptorSetLayout, destroy_set_layout);
	DEVICE_FN(&r, dev, vkCreatePipelineLayout, create_layout);
	DEVICE_FN(&r, dev, vkDestroyPipelineLayout, destroy_layout);
	DEVICE_FN(&r, dev, vkCreateGraphicsPipelines, create_pipelines);
	DEVICE_FN(&r, dev, vkDestroyPipeline, destroy_pipeline);

	r.file = "pipeline.txt";
	r.line = 0;
	r.text = r.at = pipeline_text;
	if (expect(&r, "pipelines", &rest) || count_of(&r, rest, &pipelines, &none))
		goto done;
	if (!pipelines) {
		snprintf(why, n, "pipeline.txt holds no pipeline");
		goto done;
	}
	infos = (VkGraphicsPipelineCreateInfo *)take(&r, pipelines * sizeof *infos);
	out = (VkPipeline *)take(&r, pipelines * sizeof *out);
	if (!infos || !out)
		goto done;
	for (i = 0; i < pipelines; i++) {
		if (expect(&r, "VkGraphicsPipelineCreateInfo", &rest) || opens(&r, rest) ||
		    get_struct(&r, &d_graphics, &infos[i]) || closes(&r))
			goto done;
	}
	if (next_line(&r, &name, &rest)) {
		fail(&r, "\"%s\" after the last pipeline", name);
		goto done;
	}
	printf("replay: the driver makes the %u graphics pipeline%s of %s\n",
		(unsigned)pipelines, pipelines == 1 ? "" : "s", dir);
	fflush(stdout);
	*made = r.create_pipelines(dev, VK_NULL_HANDLE, pipelines, infos, NULL, out);
	for (i = 0; *made >= 0 && i < pipelines; i++)
		if (out[i])
			keep(&r, RO_PIPELINE, (uint64_t)(uintptr_t)out[i], 0);
	ok = 0;

done:
	if (dev) {
		destroy_all(&r);
		vkDestroyDevice(dev, NULL);
	}
	while (r.arena) {
		RecChunk *next = r.arena->next;
		free(r.arena);
		r.arena = next;
	}
	free(device_text);
	free(pipeline_text);
	if (own)
		vkDestroyInstance(own, NULL);
	if (ok && !why[0])
		snprintf(why, n, "the record could not be read");
	return ok;
}
