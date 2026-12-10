/* pipeline_record.inc - graphics pipeline recorder ([SCARLETNX] src/nx/gpu/vk/pipeline_record.c, included by vulkan.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 * Copyright 2026 the ScarletNX contributors
 */
#include <pthread.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "pipeline_record_fs.h"
#include "pipeline_record_format.inc"

typedef struct {
	uint64_t key;  /* handle; 0 for free slot */
	uint64_t hash; /* SPIR-V FNV-1a hash for shader modules */
	char *text;    /* serialized create info lines */
	int dead;      /* tombstone */
} RecEntry;

typedef struct {
	RecEntry *e;
	size_t cap, used;
} RecMap;

typedef struct {
	char *p;
	size_t n, cap;
	int bad;
} RecBuf;

static struct {
	pthread_mutex_t lock;
	int on;
	char dir[1024];
	char run[40];
	char last_folder[1200];
	unsigned seq;
	RecMap modules, samplers, set_layouts, layouts, libraries;
	PFN_vkCreateGraphicsPipelines inner;
} g_pipeline_record = {PTHREAD_MUTEX_INITIALIZER, 0, {0}, {0}, {0}, 0, {0}, {0}, {0}, {0}, {0}, NULL};

/* ---- failures to record: the first REC_WARN_MAX are said one by one, the rest counted and said at the stop ---- */
#define REC_WARN_MAX 16
static struct {
	pthread_mutex_t lock;     /* its own: a warning comes from under g_pipeline_record.lock too */
	unsigned said, past;
} g_rec_warn = {PTHREAD_MUTEX_INITIALIZER, 0, 0};

static void rec_warn(const char *fmt, ...)
{
	va_list ap;
	pthread_mutex_lock(&g_rec_warn.lock);
	if (g_rec_warn.said < REC_WARN_MAX) {
		g_rec_warn.said++;
		va_start(ap, fmt);
		vfprintf(stderr, fmt, ap);
		va_end(ap);
	} else {
		g_rec_warn.past++;
	}
	pthread_mutex_unlock(&g_rec_warn.lock);
}

static void rec_warn_end(void)
{
	pthread_mutex_lock(&g_rec_warn.lock);
	if (g_rec_warn.past)
		fprintf(stderr, "vulkan: pipeline_records: %u more failures to record after the first %d said above\n",
			g_rec_warn.past, REC_WARN_MAX);
	g_rec_warn.said = 0;
	g_rec_warn.past = 0;
	pthread_mutex_unlock(&g_rec_warn.lock);
}

/* ---- handle maps (caller holds g_pipeline_record.lock) ---- */
static RecEntry *rec_map_find(const RecMap *m, uint64_t key)
{
	size_t i;
	if (!m->cap || !key)
		return NULL;
	for (i = (size_t)(key * REC_FNV_PRIME) & (m->cap - 1);; i = (i + 1) & (m->cap - 1)) {
		if (!m->e[i].key)
			return NULL;
		if (m->e[i].key == key && !m->e[i].dead)
			return &m->e[i];
	}
}

static void rec_map_drop(RecMap *m, uint64_t key)
{
	RecEntry *e = rec_map_find(m, key);
	if (!e)
		return;
	free(e->text);
	e->text = NULL;
	e->dead = 1;
}

static RecEntry *rec_map_put(RecMap *m, uint64_t key)
{
	size_t i;
	rec_map_drop(m, key);
	if ((m->used + 1) * 2 > m->cap) {
		size_t cap = m->cap ? m->cap * 2 : 256;
		RecEntry *e = (RecEntry *)calloc(cap, sizeof *e);
		size_t used = 0;
		if (!e)
			return NULL;
		for (i = 0; i < m->cap; i++) {
			size_t j;
			if (!m->e[i].key || m->e[i].dead)
				continue;
			j = (size_t)(m->e[i].key * REC_FNV_PRIME) & (cap - 1);
			while (e[j].key)
				j = (j + 1) & (cap - 1);
			e[j] = m->e[i];
			used++;
		}
		free(m->e);
		m->e = e;
		m->cap = cap;
		m->used = used;
	}
	i = (size_t)(key * REC_FNV_PRIME) & (m->cap - 1);
	while (m->e[i].key)
		i = (i + 1) & (m->cap - 1);
	memset(&m->e[i], 0, sizeof m->e[i]);
	m->e[i].key = key;
	m->used++;
	return &m->e[i];
}

static void rec_map_free(RecMap *m)
{
	size_t i;
	for (i = 0; i < m->cap; i++)
		free(m->e[i].text);
	free(m->e);
	m->e = NULL;
	m->cap = 0;
	m->used = 0;
}

/* ---- text buffer ---- */
#if defined(__GNUC__) || defined(__clang__)
__attribute__((format(printf, 2, 3)))
#endif
static void rec_put(RecBuf *b, const char *fmt, ...)
{
	va_list a, c;
	int len;
	va_start(a, fmt);
	va_copy(c, a);
	len = vsnprintf(NULL, 0, fmt, a);
	va_end(a);
	if (len < 0 || b->bad) {
		b->bad = 1;
		va_end(c);
		return;
	}
	if (b->n + (size_t)len + 1 > b->cap) {
		size_t cap = b->cap ? b->cap : 4096;
		char *p;
		while (cap < b->n + (size_t)len + 1)
			cap *= 2;
		p = (char *)realloc(b->p, cap);
		if (!p) {
			b->bad = 1;
			va_end(c);
			return;
		}
		b->p = p;
		b->cap = cap;
	}
	vsnprintf(b->p + b->n, b->cap - b->n, fmt, c);
	va_end(c);
	b->n += (size_t)len;
}

static void rec_indent(RecBuf *b, int depth)
{
	rec_put(b, "%*s", depth, "");
}

static void rec_paste(RecBuf *b, const char *text, int depth)
{
	const char *s;
	rec_put(b, "{\n");
	for (s = text; *s;) {
		const char *end = strchr(s, '\n');
		size_t len = end ? (size_t)(end - s) : strlen(s);
		rec_indent(b, depth + 1);
		rec_put(b, "%.*s\n", (int)len, s);
		s += len + (end != NULL);
	}
	rec_indent(b, depth);
	rec_put(b, "}\n");
}

static void rec_write_why(const char *path, const void *data, size_t size, const char *what)
{
	char why[256];
	if (rec_write_replace(path, data, size, why, sizeof why))
		rec_warn("vulkan: pipeline_records: %s can't be written (%s): %s goes unrecorded\n", path, why, what);
}

static void rec_write_spirv_blob(uint64_t hash, const void *code, size_t size)
{
	char name[64];
	char *path;
	if (!code || !size)
		return;
	snprintf(name, sizeof name, "spirv/%016llx.spv", (unsigned long long)hash);
	path = rec_path_join(g_pipeline_record.dir, name);
	if (path && !rec_is_file(path))
		rec_write_why(path, code, size, "a shader module's SPIR-V");
	free(path);
}

static void rec_put_struct(RecBuf *b, const RecDesc *d, const void *s, int depth);

static void rec_put_handle(RecBuf *b, const RecMap *m, uint64_t h, int depth)
{
	const RecEntry *e = rec_map_find(m, h);
	if (e && e->text)
		rec_paste(b, e->text, depth);
	else
		rec_put(b, "unrecorded\n");
}

static void rec_put_chain(RecBuf *b, const void *next, int depth)
{
	const VkBaseInStructure *p;
	for (p = (const VkBaseInStructure *)next; p; p = p->pNext) {
		const RecDesc *d = rec_next_desc(p->sType);
		rec_indent(b, depth);
		if (!d) {
			rec_put(b, "next unrecorded %d\n", (int)p->sType);
			continue;
		}
		rec_put(b, "next %s {\n", d->name);
		rec_put_struct(b, d, p, depth + 1);
		rec_indent(b, depth);
		rec_put(b, "}\n");
	}
	rec_indent(b, depth);
	rec_put(b, "next -\n");
}

static void rec_put_field(RecBuf *b, const RecField *f, const unsigned char *s, int depth)
{
	const void *at = s + f->off;
	const void *ptr = NULL;
	uint32_t count = 0;
	uint32_t i;
	if (f->kind == RK_STR || (f->kind >= RK_PTR && f->kind != RK_FEATS && f->kind != RK_NULLH))
		memcpy(&ptr, at, sizeof ptr);
	if (f->kind == RK_ARR || f->kind == RK_U32S || f->kind == RK_F32S || f->kind == RK_STRS ||
	    f->kind == RK_SETLAYOUTS || f->kind == RK_SAMPLERS || f->kind == RK_LIBS || f->kind == RK_FEEDBACKN)
		memcpy(&count, s + f->off2, sizeof count);
	if (f->kind == RK_NEXT) {
		const void *nxt = NULL;
		memcpy(&nxt, at, sizeof nxt);
		rec_put_chain(b, nxt, depth);
		return;
	}
	rec_indent(b, depth);
	rec_put(b, "%s", f->name);
	switch (f->kind) {
	case RK_U16: {
		uint16_t v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %u\n", (unsigned)v);
		break;
	}
	case RK_U32: {
		uint32_t v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %u\n", (unsigned)v);
		break;
	}
	case RK_I32: {
		int32_t v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %d\n", (int)v);
		break;
	}
	case RK_F32: {
		float v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %.9g\n", (double)v);
		break;
	}
	case RK_U64: {
		uint64_t v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %llu\n", (unsigned long long)v);
		break;
	}
	case RK_SIZE: {
		size_t v;
		memcpy(&v, at, sizeof v);
		rec_put(b, " %llu\n", (unsigned long long)v);
		break;
	}
	case RK_STR:
		rec_put(b, " %s\n", ptr ? (const char *)ptr : "-");
		break;
	case RK_F32N:
		for (i = 0; i < (uint32_t)f->n; i++) {
			float v;
			memcpy(&v, (const unsigned char *)at + i * sizeof(float), sizeof v);
			rec_put(b, " %.9g", (double)v);
		}
		rec_put(b, "\n");
		break;
	case RK_U32N:
		for (i = 0; i < (uint32_t)f->n; i++) {
			uint32_t v;
			memcpy(&v, (const unsigned char *)at + i * sizeof(uint32_t), sizeof v);
			rec_put(b, " %u", (unsigned)v);
		}
		rec_put(b, "\n");
		break;
	case RK_SUB:
		rec_put(b, " {\n");
		rec_put_struct(b, f->desc, at, depth + 1);
		rec_indent(b, depth);
		rec_put(b, "}\n");
		break;
	case RK_PTR:
		if (!ptr) {
			rec_put(b, " -\n");
			break;
		}
		rec_put(b, " {\n");
		rec_put_struct(b, f->desc, ptr, depth + 1);
		rec_indent(b, depth);
		rec_put(b, "}\n");
		break;
	case RK_ARR:
		rec_put(b, " %u%s\n", (unsigned)count, ptr ? "" : " -");
		for (i = 0; ptr && i < count; i++) {
			rec_indent(b, depth + 1);
			rec_put(b, "{\n");
			rec_put_struct(b, f->desc, (const unsigned char *)ptr + (size_t)i * f->desc->size, depth + 2);
			rec_indent(b, depth + 1);
			rec_put(b, "}\n");
		}
		break;
	case RK_U32S:
		rec_put(b, " %u", (unsigned)count);
		if (!ptr)
			rec_put(b, " -");
		for (i = 0; ptr && i < count; i++)
			rec_put(b, " %u", (unsigned)((const uint32_t *)ptr)[i]);
		rec_put(b, "\n");
		break;
	case RK_F32S:
		rec_put(b, " %u", (unsigned)count);
		if (!ptr)
			rec_put(b, " -");
		for (i = 0; ptr && i < count; i++)
			rec_put(b, " %.9g", (double)((const float *)ptr)[i]);
		rec_put(b, "\n");
		break;
	case RK_BYTES: {
		size_t size, k;
		memcpy(&size, s + f->off2, sizeof size);
		rec_put(b, " %llu", (unsigned long long)size);
		if (!ptr)
			rec_put(b, " -");
		else if (size)
			rec_put(b, " ");
		for (k = 0; ptr && k < size; k++)
			rec_put(b, "%02x", ((const unsigned char *)ptr)[k]);
		rec_put(b, "\n");
		break;
	}
	case RK_STRS:
		rec_put(b, " %u\n", (unsigned)count);
		for (i = 0; ptr && i < count; i++) {
			rec_indent(b, depth + 1);
			rec_put(b, "%s\n", ((const char *const *)ptr)[i]);
		}
		break;
	case RK_MODULE: {
		uint64_t h = 0;
		const RecEntry *e;
		memcpy(&h, at, sizeof h);
		e = h ? rec_map_find(&g_pipeline_record.modules, h) : NULL;
		if (!h)
			rec_put(b, " -\n");
		else if (e)
			rec_put(b, " %016llx\n", (unsigned long long)e->hash);
		else
			rec_put(b, " unrecorded\n");
		break;
	}
	case RK_CODE: {
		size_t size;
		uint64_t hash;
		memcpy(&size, s + f->off2, sizeof size);
		hash = rec_fnv1a(REC_FNV_BASIS, ptr, ptr ? size : 0);
		if (ptr && size)
			rec_write_spirv_blob(hash, ptr, size);
		rec_put(b, " %016llx\n", (unsigned long long)hash);
		break;
	}
	case RK_LAYOUT: {
		uint64_t h = 0;
		memcpy(&h, at, sizeof h);
		if (!h) {
			rec_put(b, " -\n");
			break;
		}
		rec_put(b, " ");
		rec_put_handle(b, &g_pipeline_record.layouts, h, depth);
		break;
	}
	case RK_SETLAYOUTS:
		rec_put(b, " %u\n", (unsigned)count);
		for (i = 0; ptr && i < count; i++) {
			uint64_t h = 0;
			memcpy(&h, (const unsigned char *)ptr + (size_t)i * sizeof(uint64_t), sizeof h);
			rec_indent(b, depth + 1);
			rec_put_handle(b, &g_pipeline_record.set_layouts, h, depth + 1);
		}
		break;
	case RK_SAMPLERS:
		if (!ptr) {
			rec_put(b, " -\n");
			break;
		}
		rec_put(b, " %u\n", (unsigned)count);
		for (i = 0; i < count; i++) {
			uint64_t h = 0;
			memcpy(&h, (const unsigned char *)ptr + (size_t)i * sizeof(uint64_t), sizeof h);
			rec_indent(b, depth + 1);
			rec_put_handle(b, &g_pipeline_record.samplers, h, depth + 1);
		}
		break;
	case RK_LIBS:
		rec_put(b, " %u\n", (unsigned)count);
		for (i = 0; ptr && i < count; i++) {
			uint64_t h = 0;
			memcpy(&h, (const unsigned char *)ptr + (size_t)i * sizeof(uint64_t), sizeof h);
			rec_indent(b, depth + 1);
			rec_put_handle(b, &g_pipeline_record.libraries, h, depth + 1);
		}
		break;
	case RK_NULLH: {
		uint64_t h = 0;
		memcpy(&h, at, sizeof h);
		rec_put(b, h ? " unrecorded\n" : " -\n");
		break;
	}
	case RK_MASK: {
		uint32_t samples = 0, words;
		memcpy(&samples, s + f->off2, sizeof samples);
		words = (samples + 31u) / 32u;
		if (!ptr) {
			rec_put(b, " -\n");
			break;
		}
		rec_put(b, " %u", (unsigned)words);
		for (i = 0; i < words; i++)
			rec_put(b, " %u", (unsigned)((const uint32_t *)ptr)[i]);
		rec_put(b, "\n");
		break;
	}
	case RK_FEEDBACK1:
	case RK_FEEDBACKN:
		rec_put(b, " %s\n", ptr ? "out" : "-");
		break;
	default:
		rec_put(b, " unrecorded\n");
		break;
	}
}

static void rec_put_struct(RecBuf *b, const RecDesc *d, const void *s, int depth)
{
	int i;
	for (i = 0; i < d->count; i++) {
		const RecField *f = &d->fields[i];
		if (f->kind == RK_FEATS) {
			size_t o;
			rec_indent(b, depth);
			rec_put(b, "%s ", f->name);
			for (o = f->off; o + sizeof(VkBool32) <= d->size; o += sizeof(VkBool32)) {
				VkBool32 v;
				memcpy(&v, (const unsigned char *)s + o, sizeof v);
				rec_put(b, "%c", v ? '1' : '0');
			}
			rec_put(b, "\n");
			continue;
		}
		rec_put_field(b, f, (const unsigned char *)s, depth);
	}
}

static char *rec_struct_text(const RecDesc *d, const void *s)
{
	RecBuf b = {0};
	rec_put_struct(&b, d, s, 0);
	if (b.bad) {
		free(b.p);
		return NULL;
	}
	if (b.n && b.p[b.n - 1] == '\n')
		b.p[--b.n] = '\0';
	return b.p ? b.p : rec_strdup("");
}

static void rec_keep_text(RecMap *m, uint64_t handle, const RecDesc *d, const void *info)
{
	RecEntry *e;
	if (!g_pipeline_record.on || !handle)
		return;
	pthread_mutex_lock(&g_pipeline_record.lock);
	e = rec_map_put(m, handle);
	if (e)
		e->text = rec_struct_text(d, info);
	pthread_mutex_unlock(&g_pipeline_record.lock);
}

static void rec_drop_handle(RecMap *m, uint64_t handle)
{
	if (!g_pipeline_record.on || !handle)
		return;
	pthread_mutex_lock(&g_pipeline_record.lock);
	rec_map_drop(m, handle);
	pthread_mutex_unlock(&g_pipeline_record.lock);
}

static int rec_makes_library(const VkGraphicsPipelineCreateInfo *info)
{
#ifdef VK_KHR_maintenance5
	const VkBaseInStructure *p;
	for (p = (const VkBaseInStructure *)info->pNext; p; p = p->pNext)
		if (p->sType == VK_STRUCTURE_TYPE_PIPELINE_CREATE_FLAGS_2_CREATE_INFO_KHR)
			return (((const VkPipelineCreateFlags2CreateInfoKHR *)p)->flags &
				VK_PIPELINE_CREATE_2_LIBRARY_BIT_KHR) != 0;
#endif
#ifdef VK_EXT_graphics_pipeline_library
	return (info->flags & VK_PIPELINE_CREATE_LIBRARY_BIT_KHR) != 0;
#else
	(void)info;
	return 0;
#endif
}

static void rec_keep_whole(const char *folder, const char *text)
{
	char *from = rec_path_join(g_pipeline_record.dir, "device.txt");
	char *to = rec_path_join(folder, "device.txt");
	const char *s;
	if (from && to && rec_copy_file(from, to))
		fprintf(stderr, "vulkan: pipeline_records: %s can't be copied to %s\n", from, to);
	free(from);
	free(to);
	for (s = text; s && *s; s++) {
		size_t skip;
		char hash[17];
		char name[64];
		char *spv, *copy;
		if (s != text && s[-1] != '\n' && s[-1] != ' ')
			continue;
		skip = !strncmp(s, "module ", 7) ? 7 : !strncmp(s, "pCode ", 6) ? 6 : 0;
		if (!skip)
			continue;
		if (sscanf(s + skip, "%16[0-9a-f]", hash) != 1 || strlen(hash) != 16)
			continue;
		snprintf(name, sizeof name, "spirv/%s.spv", hash);
		spv = rec_path_join(g_pipeline_record.dir, name);
		copy = rec_path_join(folder, name + 6);
		if (spv && copy && !rec_is_file(copy) && rec_copy_file(spv, copy))
			fprintf(stderr, "vulkan: pipeline_records: %s can't be copied to %s\n", spv, copy);
		free(spv);
		free(copy);
	}
}

/* ---- hooks called by vulkan.c and present.c ---- */
static void vk_record_module_add(VkShaderModule m, const VkShaderModuleCreateInfo *info)
{
	uint64_t hash;
	RecEntry *e;
	if (!g_pipeline_record.on || !m || !info)
		return;
	hash = rec_fnv1a(REC_FNV_BASIS, info->pCode, info->codeSize);
	rec_write_spirv_blob(hash, info->pCode, info->codeSize);
	pthread_mutex_lock(&g_pipeline_record.lock);
	e = rec_map_put(&g_pipeline_record.modules, (uint64_t)(uintptr_t)m);
	if (e)
		e->hash = hash;
	pthread_mutex_unlock(&g_pipeline_record.lock);
}

static void vk_record_module_drop(VkShaderModule m)
{
	rec_drop_handle(&g_pipeline_record.modules, (uint64_t)(uintptr_t)m);
}

static void vk_record_sampler_add(VkSampler s, const VkSamplerCreateInfo *info)
{
	if (info)
		rec_keep_text(&g_pipeline_record.samplers, (uint64_t)(uintptr_t)s, &d_sampler, info);
}

static void vk_record_sampler_drop(VkSampler s)
{
	rec_drop_handle(&g_pipeline_record.samplers, (uint64_t)(uintptr_t)s);
}

static void vk_record_library_drop(VkPipeline p)
{
	rec_drop_handle(&g_pipeline_record.libraries, (uint64_t)(uintptr_t)p);
}

static VkResult vk_record_graphics_pipelines(VkDevice dev, VkPipelineCache cache, uint32_t count,
	const VkGraphicsPipelineCreateInfo *infos, const VkAllocationCallbacks *alloc, VkPipeline *out)
{
	PFN_vkCreateGraphicsPipelines make;
	char oe[160];
	RecBuf b = {0};
	char **texts;
	int whole;
	uint32_t i;
	unsigned seq;
	char name[80];
	char *folder, *text_path;
	int written = 0;
	VkResult r;
	const char *what;

	pthread_mutex_lock(&g_pipeline_record.lock);
	make = g_pipeline_record.inner ? g_pipeline_record.inner : vkCreateGraphicsPipelines;
	if (!g_pipeline_record.on) {
		pthread_mutex_unlock(&g_pipeline_record.lock);
		return make(dev, cache, count, infos, alloc, out);
	}
	texts = (char **)calloc(count ? count : 1, sizeof *texts);
	whole = texts != NULL;
	rec_put(&b, "pipelines %u\n", (unsigned)count);
	for (i = 0; whole && i < count; i++) {
		texts[i] = rec_struct_text(&d_graphics, &infos[i]);
		whole = texts[i] != NULL;
		if (!whole)
			break;
		rec_put(&b, "VkGraphicsPipelineCreateInfo ");
		rec_paste(&b, texts[i], 0);
	}
	seq = g_pipeline_record.seq++;
	snprintf(name, sizeof name, "%s-%u", g_pipeline_record.run, seq);
	folder = rec_path_join(g_pipeline_record.dir, name);
	if (folder)
		snprintf(g_pipeline_record.last_folder, sizeof g_pipeline_record.last_folder, "%s", folder);
	pthread_mutex_unlock(&g_pipeline_record.lock);

	text_path = folder ? rec_path_join(folder, "pipeline.txt") : NULL;
	if (b.bad || !whole || !text_path) {
		rec_warn("vulkan: pipeline_records: no memory for a pipeline's record: it goes unrecorded\n");
	} else if (rec_mkdirs(folder)) {
		rec_os_error(oe, sizeof oe);
		rec_warn("vulkan: pipeline_records: %s can't be made (%s): this pipeline goes unrecorded\n", folder, oe);
	} else {
		rec_write_why(text_path, b.p, b.n, "a pipeline's record");
		written = rec_is_file(text_path);
	}

	r = make(dev, cache, count, infos, alloc, out);
	what = count == 1 ? "a graphics pipeline" : "graphics pipelines";
	if (r < 0 && written) {
		rec_keep_whole(folder, b.p);
		fprintf(stderr, "vulkan: the driver failed %s with %s (%d): the record is in %s\n",
			what, rec_vk_result_str(r), (int)r, folder);
	} else if (r < 0) {
		fprintf(stderr, "vulkan: the driver failed %s with %s (%d), and its record could not be written\n",
			what, rec_vk_result_str(r), (int)r);
	} else {
		pthread_mutex_lock(&g_pipeline_record.lock);
		for (i = 0; whole && i < count; i++) {
			RecEntry *e;
			if (!rec_makes_library(&infos[i]) || !out[i])
				continue;
			e = rec_map_put(&g_pipeline_record.libraries, (uint64_t)(uintptr_t)out[i]);
			if (e) {
				e->text = texts[i];
				texts[i] = NULL;
			}
		}
		pthread_mutex_unlock(&g_pipeline_record.lock);
		if (written && rec_remove_tree(folder)) {
			rec_os_error(oe, sizeof oe);
			rec_warn("vulkan: pipeline_records: %s can't be removed (%s)\n", folder, oe);
		}
	}
	for (i = 0; texts && i < count; i++)
		free(texts[i]);
	free(texts);
	free(folder);
	free(text_path);
	free(b.p);
	return r;
}

int CTIL_N(vk_record_start)(const char *dir)
{
	char oe[160];
	char *spirv;
	if (!dir || !dir[0]) {
		pthread_mutex_lock(&g_pipeline_record.lock);
		g_pipeline_record.on = 0;
		pthread_mutex_unlock(&g_pipeline_record.lock);
		return 0;
	}
	if (strlen(dir) >= sizeof g_pipeline_record.dir) {
		fprintf(stderr, "vulkan: pipeline_records: %s is %lu bytes long, past the %lu this build keeps: "
			"no pipeline records\n", CTIL_ENV("VK_PIPELINE_RECORDS"), (unsigned long)strlen(dir),
			(unsigned long)(sizeof g_pipeline_record.dir - 1));
		return -1;
	}
	spirv = rec_path_join(dir, "spirv");
	if (!spirv || rec_mkdirs(spirv)) {
		rec_os_error(oe, sizeof oe);
		fprintf(stderr, "vulkan: pipeline_records: %s can't be made (%s): no pipeline records\n",
			spirv ? spirv : dir, oe);
		free(spirv);
		return -1;
	}
	free(spirv);
	pthread_mutex_lock(&g_pipeline_record.lock);
	snprintf(g_pipeline_record.dir, sizeof g_pipeline_record.dir, "%s", dir);
	snprintf(g_pipeline_record.run, sizeof g_pipeline_record.run, "%llx", (unsigned long long)rec_run_stamp());
	g_pipeline_record.last_folder[0] = '\0';
	g_pipeline_record.seq = 0;
	g_pipeline_record.on = 1;
	pthread_mutex_unlock(&g_pipeline_record.lock);
	fprintf(stderr, "vulkan: pipeline_records: each graphics pipeline is written to %s before the driver makes it, "
		"and kept there when the driver fails it or the run stops inside it\n",
		g_pipeline_record.dir);
	return 0;
}

void CTIL_N(vk_record_stop)(void)
{
	pthread_mutex_lock(&g_pipeline_record.lock);
	rec_map_free(&g_pipeline_record.modules);
	rec_map_free(&g_pipeline_record.samplers);
	rec_map_free(&g_pipeline_record.set_layouts);
	rec_map_free(&g_pipeline_record.layouts);
	rec_map_free(&g_pipeline_record.libraries);
	g_pipeline_record.on = 0;
	g_pipeline_record.inner = NULL;
	pthread_mutex_unlock(&g_pipeline_record.lock);
	rec_warn_end();
}

void CTIL_N(vk_record_device)(VkPhysicalDevice phys, const VkDeviceCreateInfo *info)
{
	VkPhysicalDeviceProperties p;
	RecBuf b = {0};
	char *path;
	if (!g_pipeline_record.on || !phys || !info)
		return;
	vkGetPhysicalDeviceProperties(phys, &p);
	rec_put(&b, "vendorID %u\ndeviceID %u\ndriverVersion %u\napiVersion %u\ndeviceName %s\nVkDeviceCreateInfo {\n",
		(unsigned)p.vendorID, (unsigned)p.deviceID, (unsigned)p.driverVersion,
		(unsigned)p.apiVersion, p.deviceName);
	rec_put_struct(&b, &d_device, info, 1);
	rec_put(&b, "}\n");
	path = rec_path_join(g_pipeline_record.dir, "device.txt");
	if (b.bad || !path)
		fprintf(stderr, "vulkan: pipeline_records: no memory for device.txt: the records cannot make their device again\n");
	else
		rec_write_why(path, b.p, b.n, "the device");
	free(path);
	free(b.p);
}

void CTIL_N(vk_record_set_layout)(VkDescriptorSetLayout layout, const VkDescriptorSetLayoutCreateInfo *info)
{
	if (info)
		rec_keep_text(&g_pipeline_record.set_layouts, (uint64_t)(uintptr_t)layout, &d_set_layout, info);
}

void CTIL_N(vk_record_drop_set_layout)(VkDescriptorSetLayout layout)
{
	rec_drop_handle(&g_pipeline_record.set_layouts, (uint64_t)(uintptr_t)layout);
}

void CTIL_N(vk_record_pipeline_layout)(VkPipelineLayout layout, const VkPipelineLayoutCreateInfo *info)
{
	if (info)
		rec_keep_text(&g_pipeline_record.layouts, (uint64_t)(uintptr_t)layout, &d_layout, info);
}

void CTIL_N(vk_record_drop_pipeline_layout)(VkPipelineLayout layout)
{
	rec_drop_handle(&g_pipeline_record.layouts, (uint64_t)(uintptr_t)layout);
}

PFN_vkCreateGraphicsPipelines CTIL_N(vk_record_inner)(PFN_vkCreateGraphicsPipelines make)
{
	PFN_vkCreateGraphicsPipelines was;
	pthread_mutex_lock(&g_pipeline_record.lock);
	was = g_pipeline_record.inner;
	g_pipeline_record.inner = make;
	pthread_mutex_unlock(&g_pipeline_record.lock);
	return was;
}

const char *CTIL_N(vk_record_last_folder)(void)
{
	return g_pipeline_record.last_folder;
}
