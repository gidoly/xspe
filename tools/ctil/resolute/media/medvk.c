/* medvk.c - the media state's Vulkan Video back end (XSPE_MEDIA_HOST=vkvideo, CTIL_MEDIA_VKVIDEO):
 * H.264 decoded on the host GPU's fixed-function video engine via VK_KHR_video_queue +
 * VK_KHR_video_decode_queue + VK_KHR_video_decode_h264, with zero FFmpeg dependency.
 * Structured for H.265, VP9, and AV1 (VK_KHR_video_decode_{h265,vp9,av1} capability probing).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Included by unix/media.c before media.c. Bitstream syntax (NAL units, SPS, PPS, slice headers)
 * is parsed by the derived parsers from src/lib/mediafmt/h264.lisp (mfmt.h).
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <dlfcn.h>
#endif

#define VK_NO_PROTOTYPES
#include <vulkan/vulkan.h>
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
#include <vk_video/vulkan_video_codec_h265std_decode.h>
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
#include <vk_video/vulkan_video_codec_av1std_decode.h>
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
#include <vk_video/vulkan_video_codec_vp9std_decode.h>
#endif

#include "media.h"
#include "mfmt.h"
#include "med_hevc.h"
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
#include "med_av1.h"
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
#include "med_vp9.h"
#endif

enum {
	MEDVK_MAX_DPB_SLOTS = 17,  /* H.264 max 16 active references + 1 current reconstructed picture */
	MEDVK_OUT_SLOTS = 24,      /* decoupled output reorder queue (independent of GPU maxDpbSlots) */
	MEDVK_MAX_SLICES = 256,    /* slices per picture */
	MEDVK_BITSTREAM_CAP = (4u << 20), /* 4 MiB default bitstream staging per stream */
	MEDVK_CAP_H264 = 1u << 0,
	MEDVK_CAP_H265 = 1u << 1,
	MEDVK_CAP_VP9  = 1u << 2,
	MEDVK_CAP_AV1  = 1u << 3
};

/* ---- Vulkan function pointers (loaded dynamically from vulkan-1.dll / libvulkan.so.1) ---- */

static struct {
	int tried;
	int ready;
	uint32_t caps;             /* MEDVK_CAP_* bitmask */
	uint32_t dec_qfam;
	uint32_t xfer_qfam;
	VkInstance inst;
	VkPhysicalDevice phys;
	VkDevice dev;
	VkQueue dec_q;
	VkQueue xfer_q;
	VkCommandPool dec_pool;
	VkCommandPool xfer_pool;
	VkPhysicalDeviceMemoryProperties mem_props;
	VkVideoCapabilitiesKHR h264_caps;
	VkVideoDecodeCapabilitiesKHR h264_dec_caps;
	VkVideoDecodeH264CapabilitiesKHR h264_codec_caps;
	VkVideoFormatPropertiesKHR dpb_fmt;
	VkVideoFormatPropertiesKHR dst_fmt;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	int h265_ready;
	VkVideoCapabilitiesKHR h265_caps;
	VkVideoDecodeCapabilitiesKHR h265_dec_caps;
	VkVideoDecodeH265CapabilitiesKHR h265_codec_caps;
	VkVideoFormatPropertiesKHR h265_dpb_fmt;
	VkVideoFormatPropertiesKHR h265_dst_fmt;
	int h265_coincide;
	int h265_separate_refs;
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	int av1_ready;
	int av1_coincide;
	int av1_separate_refs;
	VkVideoCapabilitiesKHR av1_caps;
	VkVideoDecodeCapabilitiesKHR av1_dec_caps;
	VkVideoDecodeAV1CapabilitiesKHR av1_codec_caps;
	VkVideoFormatPropertiesKHR av1_dpb_fmt;
	VkVideoFormatPropertiesKHR av1_dst_fmt;
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	int vp9_ok;
	VkVideoCapabilitiesKHR vp9_caps;
	VkVideoDecodeCapabilitiesKHR vp9_dec_caps;
	VkVideoDecodeVP9CapabilitiesKHR vp9_codec_caps;
	VkVideoFormatPropertiesKHR vp9_dpb_fmt;
	VkVideoFormatPropertiesKHR vp9_dst_fmt;
	int vp9_coincide;
	int vp9_separate_refs;
#endif
	int coincide;
	int separate_refs;
	int hw_coincide;
	int hw_distinct;
	int hw_separate_refs;
	/* core Vulkan entrypoints */
	PFN_vkGetInstanceProcAddr pfn_gipa;
	PFN_vkGetDeviceProcAddr pfn_gdpa;
	PFN_vkCreateInstance pfn_create_inst;
	PFN_vkDestroyInstance pfn_destroy_inst;
	PFN_vkEnumeratePhysicalDevices pfn_enum_phys;
	PFN_vkGetPhysicalDeviceQueueFamilyProperties2 pfn_qfam_props2;
	PFN_vkEnumerateDeviceExtensionProperties pfn_enum_ext;
	PFN_vkGetPhysicalDeviceMemoryProperties pfn_mem_props;
	PFN_vkCreateDevice pfn_create_dev;
	PFN_vkDestroyDevice pfn_destroy_dev;
	PFN_vkGetDeviceQueue pfn_get_q;
	PFN_vkCreateCommandPool pfn_create_cpool;
	PFN_vkDestroyCommandPool pfn_destroy_cpool;
	PFN_vkAllocateCommandBuffers pfn_alloc_cb;
	PFN_vkFreeCommandBuffers pfn_free_cb;
	PFN_vkResetCommandBuffer pfn_reset_cb;
	PFN_vkBeginCommandBuffer pfn_begin_cb;
	PFN_vkEndCommandBuffer pfn_end_cb;
	PFN_vkQueueSubmit pfn_q_submit;
	PFN_vkQueueWaitIdle pfn_q_wait;
	PFN_vkCreateFence pfn_create_fence;
	PFN_vkDestroyFence pfn_destroy_fence;
	PFN_vkWaitForFences pfn_wait_fences;
	PFN_vkResetFences pfn_reset_fences;
	PFN_vkCreateBuffer pfn_create_buf;
	PFN_vkDestroyBuffer pfn_destroy_buf;
	PFN_vkGetBufferMemoryRequirements pfn_buf_mem_req;
	PFN_vkCreateImage pfn_create_img;
	PFN_vkDestroyImage pfn_destroy_img;
	PFN_vkGetImageMemoryRequirements pfn_img_mem_req;
	PFN_vkCreateImageView pfn_create_view;
	PFN_vkDestroyImageView pfn_destroy_view;
	PFN_vkAllocateMemory pfn_alloc_mem;
	PFN_vkFreeMemory pfn_free_mem;
	PFN_vkBindBufferMemory pfn_bind_buf;
	PFN_vkBindImageMemory pfn_bind_img;
	PFN_vkMapMemory pfn_map_mem;
	PFN_vkUnmapMemory pfn_unmap_mem;
	PFN_vkInvalidateMappedMemoryRanges pfn_inval_mem;
	PFN_vkCmdPipelineBarrier pfn_barrier;
	PFN_vkCmdCopyImageToBuffer pfn_copy_img_to_buf;
	/* VK_KHR_video_queue + VK_KHR_video_decode_queue */
	PFN_vkGetPhysicalDeviceVideoCapabilitiesKHR pfn_vid_caps;
	PFN_vkGetPhysicalDeviceVideoFormatPropertiesKHR pfn_vid_fmts;
	PFN_vkCreateVideoSessionKHR pfn_create_vsess;
	PFN_vkDestroyVideoSessionKHR pfn_destroy_vsess;
	PFN_vkGetVideoSessionMemoryRequirementsKHR pfn_vsess_mem_req;
	PFN_vkBindVideoSessionMemoryKHR pfn_bind_vsess_mem;
	PFN_vkCreateVideoSessionParametersKHR pfn_create_vparams;
	PFN_vkUpdateVideoSessionParametersKHR pfn_update_vparams;
	PFN_vkDestroyVideoSessionParametersKHR pfn_destroy_vparams;
	PFN_vkCmdBeginVideoCodingKHR pfn_begin_vid;
	PFN_vkCmdControlVideoCodingKHR pfn_ctrl_vid;
	PFN_vkCmdDecodeVideoKHR pfn_decode_vid;
	PFN_vkCmdEndVideoCodingKHR pfn_end_vid;
} medvk_dev;

/* ---- Per-stream H.264 DPB & Vulkan Video state ---- */

struct medvk_slot {
	VkImage img;               /* separate DPB image when medvk_dev.separate_refs != 0 */
	VkDeviceMemory mem;
	VkImageView view;
	VkImageLayout layout;      /* per-slot (or per-array-layer) image layout */
	uint8_t used;              /* holds a decoded picture */
	uint8_t ref;               /* 0 non-ref, 1 short-term, 2 long-term */
	uint32_t frame_num;
	int32_t frame_num_wrap;
	uint32_t lt_idx;
	int32_t top, bottom, poc;
	int64_t pts;
};

struct medvk_out {
	uint8_t *data;
	uint32_t cap;
	uint32_t pitch;
	uint32_t disp_w, disp_h;
	uint32_t coded_h;
	uint32_t crop_x, crop_y;
	uint32_t epoch;
	int32_t poc;
	int64_t pts;
	uint8_t used;
	uint8_t range;
	uint8_t matrix;
};

struct medvk_stream {
	uint8_t active;
	uint8_t nvdec_order;       /* align == 1: emit each picture immediately in decode order */
	uint8_t session_reset;     /* 1 once VK_VIDEO_CODING_CONTROL_RESET_BIT_KHR has been issued */
	uint32_t codec;
	uint32_t dpb_slots;        /* active DPB slot count (<= h264_caps.maxDpbSlots, <= 17) */
	uint32_t max_active_refs;  /* <= h264_caps.maxActiveReferencePictures, <= 16 */
	/* H.264 parameter sets */
	struct mfmt_h264_sps sps[32];
	uint8_t sps_ok[32];
	struct mfmt_h264_pps pps[256];
	uint8_t pps_ok[256];
	const struct mfmt_h264_sps *as;
	const struct mfmt_h264_pps *ap;
	uint8_t params_dirty;
	/* dimensions */
	uint32_t coded_w, coded_h;
	uint32_t disp_w, disp_h;
	uint32_t crop_x, crop_y;
	/* POC & DPB tracking (H.264 8.2.1 & 8.2.5) */
	int32_t prev_msb, prev_lsb;
	int32_t fn_offset, prev_fn_offset;
	uint32_t prev_frame_num;
	int32_t max_lt;
	uint32_t epoch;            /* incremented on IDR / MMCO 5 so new epochs never overtake old */
	uint32_t cur_epoch;
	int cur;
	struct medvk_slot slot[MEDVK_MAX_DPB_SLOTS];
	/* Decoupled output reorder queue + last emitted picture (stays valid until next decode/flush/close) */
	struct medvk_out outq[MEDVK_OUT_SLOTS];
	struct medvk_out last_out;
	/* Vulkan Video objects */
	VkVideoSessionKHR vsess;
	VkDeviceMemory vsess_mem[8];
	uint32_t vsess_mem_n;
	VkVideoSessionParametersKHR vparams;
	VkCommandBuffer dec_cb;
	VkCommandBuffer xfer_cb;
	VkFence fence;
	/* Single layered DPB image (used when VK_VIDEO_CAPABILITY_SEPARATE_REFERENCE_IMAGES_BIT_KHR is absent) */
	VkImage dpb_img;
	VkDeviceMemory dpb_mem;
	VkImageView dpb_view;
	/* Host-visible bitstream buffer */
	VkBuffer bs_buf;
	VkDeviceMemory bs_mem;
	uint8_t *bs_map;
	uint32_t bs_cap;
	/* Distinct output image (when GPU does not support DPB+output coincide) */
	VkImage dst_img;
	VkDeviceMemory dst_mem;
	VkImageView dst_view;
	VkImageLayout dst_layout;
	/* Host-visible linear readback buffer (prefers HOST_CACHED) */
	VkBuffer rb_buf;
	VkDeviceMemory rb_mem;
	uint8_t *rb_map;
	uint32_t rb_cap;
	uint32_t rb_pitch;
	int rb_coherent;
	/* Unescape scratch & staged packet buffer */
	uint8_t *stage;
	uint32_t stage_cap;
	uint8_t rbsp[4096];
	/* Current picture slice tracking */
	uint32_t slice_offsets[MEDVK_MAX_SLICES];
	uint32_t slice_count;
	uint32_t bs_used;
	struct mfmt_h264_slice_header cur_sh;
	uint32_t cur_nal_ref_idc;
	uint8_t cur_is_intra;      /* 1 only if every slice in the picture is I/SI */
	int pic_open;
	/* Last packed picture info (inspected by headless media_vkvideo_cs test) */
	StdVideoH264SequenceParameterSet last_std_sps;
	StdVideoH264PictureParameterSet last_std_pps;
	StdVideoDecodeH264PictureInfo last_std_pic;
	uint32_t last_ref_count;
	uint32_t last_slice_count;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	/* H.265 parser & DPB state */
	struct med_hevc_ctx hevc;
	StdVideoDecodeH265PictureInfo last_std_h265_pic;
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	/* AV1 parser & 8-slot DPB state (shared med_av1.h) + per-slot DISTINCT readback cache */
	struct med_av1_ctx av1;
	struct medvk_out av1_cache[MED_AV1_MAX_SLOTS];
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	/* VP9 parser, 8-slot DPB & !coincide pixel cache */
	struct med_vp9_ctx vp9;
	struct medvk_out vp9_cache[9];
#endif
};

static struct medvk_stream medvk_st[CTIL_MEDIA_MAX];

/* ---- H.264 -> StdVideoH264* parameter packing (pure CPU, no GPU required) ---- */

static StdVideoH264LevelIdc medvk_level_idc(uint32_t lvl)
{
	switch (lvl) {
	case 10: return STD_VIDEO_H264_LEVEL_IDC_1_0;
	case 11: return STD_VIDEO_H264_LEVEL_IDC_1_1;
	case 12: return STD_VIDEO_H264_LEVEL_IDC_1_2;
	case 13: return STD_VIDEO_H264_LEVEL_IDC_1_3;
	case 20: return STD_VIDEO_H264_LEVEL_IDC_2_0;
	case 21: return STD_VIDEO_H264_LEVEL_IDC_2_1;
	case 22: return STD_VIDEO_H264_LEVEL_IDC_2_2;
	case 30: return STD_VIDEO_H264_LEVEL_IDC_3_0;
	case 31: return STD_VIDEO_H264_LEVEL_IDC_3_1;
	case 32: return STD_VIDEO_H264_LEVEL_IDC_3_2;
	case 40: return STD_VIDEO_H264_LEVEL_IDC_4_0;
	case 41: return STD_VIDEO_H264_LEVEL_IDC_4_1;
	case 42: return STD_VIDEO_H264_LEVEL_IDC_4_2;
	case 50: return STD_VIDEO_H264_LEVEL_IDC_5_0;
	case 51: return STD_VIDEO_H264_LEVEL_IDC_5_1;
	case 52: return STD_VIDEO_H264_LEVEL_IDC_5_2;
	case 60: return STD_VIDEO_H264_LEVEL_IDC_6_0;
	case 61: return STD_VIDEO_H264_LEVEL_IDC_6_1;
	case 62: return STD_VIDEO_H264_LEVEL_IDC_6_2;
	default: return STD_VIDEO_H264_LEVEL_IDC_4_1;
	}
}

static StdVideoH264ProfileIdc medvk_profile_idc(uint32_t p)
{
	switch (p) {
	case 66:  return STD_VIDEO_H264_PROFILE_IDC_BASELINE;
	case 77:  return STD_VIDEO_H264_PROFILE_IDC_MAIN;
	case 100: return STD_VIDEO_H264_PROFILE_IDC_HIGH;
	default:  return STD_VIDEO_H264_PROFILE_IDC_HIGH;
	}
}

static void medvk_fill_scaling(const uint32_t *present, const int64_t *use_default,
			       const int64_t (*lists)[64], StdVideoH264ScalingLists *out)
{
	int i, k;
	memset(out, 0, sizeof *out);
	for (i = 0; i < 6; i++) {
		if (present[i]) {
			out->scaling_list_present_mask |= (uint16_t)(1u << i);
			if (use_default[i]) {
				out->use_default_scaling_matrix_mask |= (uint16_t)(1u << i);
			} else {
				for (k = 0; k < 16; k++)
					out->ScalingList4x4[i][k] = (uint8_t)lists[i][k];
			}
		}
	}
	for (i = 0; i < 6; i++) {
		int si = 6 + i;
		if (present[si]) {
			out->scaling_list_present_mask |= (uint16_t)(1u << si);
			if (use_default[si]) {
				out->use_default_scaling_matrix_mask |= (uint16_t)(1u << si);
			} else {
				for (k = 0; k < 64; k++)
					out->ScalingList8x8[i][k] = (uint8_t)lists[si][k];
			}
		}
	}
}

static void medvk_fill_sps(const struct mfmt_h264_sps *in, StdVideoH264SequenceParameterSet *out,
			   StdVideoH264ScalingLists *sl, StdVideoH264SequenceParameterSetVui *vui)
{
	memset(out, 0, sizeof *out);
	out->flags.constraint_set0_flag = in->constraint_set0_flag ? 1u : 0u;
	out->flags.constraint_set1_flag = in->constraint_set1_flag ? 1u : 0u;
	out->flags.constraint_set2_flag = in->constraint_set2_flag ? 1u : 0u;
	out->flags.constraint_set3_flag = in->constraint_set3_flag ? 1u : 0u;
	out->flags.constraint_set4_flag = in->constraint_set4_flag ? 1u : 0u;
	out->flags.constraint_set5_flag = in->constraint_set5_flag ? 1u : 0u;
	out->flags.direct_8x8_inference_flag = in->direct_8x8_inference_flag ? 1u : 0u;
	out->flags.mb_adaptive_frame_field_flag = in->mb_adaptive_frame_field_flag ? 1u : 0u;
	out->flags.frame_mbs_only_flag = in->frame_mbs_only_flag ? 1u : 0u;
	out->flags.delta_pic_order_always_zero_flag = in->delta_pic_order_always_zero_flag ? 1u : 0u;
	out->flags.separate_colour_plane_flag = in->separate_colour_plane_flag ? 1u : 0u;
	out->flags.gaps_in_frame_num_value_allowed_flag = in->gaps_in_frame_num_value_allowed_flag ? 1u : 0u;
	out->flags.qpprime_y_zero_transform_bypass_flag = in->qpprime_y_zero_transform_bypass_flag ? 1u : 0u;
	out->flags.frame_cropping_flag = in->frame_cropping_flag ? 1u : 0u;
	out->flags.seq_scaling_matrix_present_flag = in->seq_scaling_matrix_present_flag ? 1u : 0u;
	out->flags.vui_parameters_present_flag = in->vui_parameters_present_flag ? 1u : 0u;
	out->profile_idc = medvk_profile_idc(in->profile_idc);
	out->level_idc = medvk_level_idc(in->level_idc);
	out->chroma_format_idc = (StdVideoH264ChromaFormatIdc)in->chroma_format_idc;
	out->seq_parameter_set_id = (uint8_t)in->seq_parameter_set_id;
	out->bit_depth_luma_minus8 = (uint8_t)in->bit_depth_luma_minus8;
	out->bit_depth_chroma_minus8 = (uint8_t)in->bit_depth_chroma_minus8;
	out->log2_max_frame_num_minus4 = (uint8_t)in->log2_max_frame_num_minus4;
	out->pic_order_cnt_type = (StdVideoH264PocType)in->pic_order_cnt_type;
	out->offset_for_non_ref_pic = in->offset_for_non_ref_pic;
	out->offset_for_top_to_bottom_field = in->offset_for_top_to_bottom_field;
	out->log2_max_pic_order_cnt_lsb_minus4 = (uint8_t)in->log2_max_pic_order_cnt_lsb_minus4;
	out->num_ref_frames_in_pic_order_cnt_cycle = (uint8_t)in->num_ref_frames_in_pic_order_cnt_cycle;
	out->max_num_ref_frames = (uint8_t)in->max_num_ref_frames;
	out->pic_width_in_mbs_minus1 = in->pic_width_in_mbs_minus1;
	out->pic_height_in_map_units_minus1 = in->pic_height_in_map_units_minus1;
	out->frame_crop_left_offset = in->frame_crop_left_offset;
	out->frame_crop_right_offset = in->frame_crop_right_offset;
	out->frame_crop_top_offset = in->frame_crop_top_offset;
	out->frame_crop_bottom_offset = in->frame_crop_bottom_offset;
	if (in->num_ref_frames_in_pic_order_cnt_cycle > 0)
		out->pOffsetForRefFrame = in->offset_for_ref_frame;
	if (in->seq_scaling_matrix_present_flag && sl) {
		medvk_fill_scaling(in->seq_scaling_list_present_flag, in->sl_use_default, in->sl_scaling_list, sl);
		out->pScalingLists = sl;
	}
	if (in->vui_parameters_present_flag && vui) {
		memset(vui, 0, sizeof *vui);
		vui->flags.aspect_ratio_info_present_flag = in->aspect_ratio_info_present_flag ? 1u : 0u;
		vui->flags.overscan_info_present_flag = in->overscan_info_present_flag ? 1u : 0u;
		vui->flags.overscan_appropriate_flag = in->overscan_appropriate_flag ? 1u : 0u;
		vui->flags.video_signal_type_present_flag = in->video_signal_type_present_flag ? 1u : 0u;
		vui->flags.video_full_range_flag = in->video_full_range_flag ? 1u : 0u;
		vui->flags.color_description_present_flag = in->colour_description_present_flag ? 1u : 0u;
		vui->flags.chroma_loc_info_present_flag = in->chroma_loc_info_present_flag ? 1u : 0u;
		vui->flags.timing_info_present_flag = in->timing_info_present_flag ? 1u : 0u;
		vui->flags.fixed_frame_rate_flag = in->fixed_frame_rate_flag ? 1u : 0u;
		vui->flags.bitstream_restriction_flag = in->bitstream_restriction_flag ? 1u : 0u;
		vui->aspect_ratio_idc = (StdVideoH264AspectRatioIdc)in->aspect_ratio_idc;
		vui->sar_width = (uint16_t)in->sar_width;
		vui->sar_height = (uint16_t)in->sar_height;
		vui->video_format = (uint8_t)in->video_format;
		vui->colour_primaries = (uint8_t)in->colour_primaries;
		vui->transfer_characteristics = (uint8_t)in->transfer_characteristics;
		vui->matrix_coefficients = (uint8_t)in->matrix_coefficients;
		vui->num_units_in_tick = in->num_units_in_tick;
		vui->time_scale = in->time_scale;
		vui->max_num_reorder_frames = (uint8_t)in->max_num_reorder_frames;
		vui->max_dec_frame_buffering = (uint8_t)in->max_dec_frame_buffering;
		vui->chroma_sample_loc_type_top_field = (uint8_t)in->chroma_sample_loc_type_top_field;
		vui->chroma_sample_loc_type_bottom_field = (uint8_t)in->chroma_sample_loc_type_bottom_field;
		out->pSequenceParameterSetVui = vui;
	}
}

static void medvk_fill_pps(const struct mfmt_h264_pps *in, StdVideoH264PictureParameterSet *out,
			   StdVideoH264ScalingLists *sl)
{
	memset(out, 0, sizeof *out);
	out->flags.transform_8x8_mode_flag = in->transform_8x8_mode_flag ? 1u : 0u;
	out->flags.redundant_pic_cnt_present_flag = in->redundant_pic_cnt_present_flag ? 1u : 0u;
	out->flags.constrained_intra_pred_flag = in->constrained_intra_pred_flag ? 1u : 0u;
	out->flags.deblocking_filter_control_present_flag = in->deblocking_filter_control_present_flag ? 1u : 0u;
	out->flags.weighted_pred_flag = in->weighted_pred_flag ? 1u : 0u;
	out->flags.bottom_field_pic_order_in_frame_present_flag =
		in->bottom_field_pic_order_in_frame_present_flag ? 1u : 0u;
	out->flags.entropy_coding_mode_flag = in->entropy_coding_mode_flag ? 1u : 0u;
	out->flags.pic_scaling_matrix_present_flag = in->pic_scaling_matrix_present_flag ? 1u : 0u;
	out->seq_parameter_set_id = (uint8_t)in->seq_parameter_set_id;
	out->pic_parameter_set_id = (uint8_t)in->pic_parameter_set_id;
	out->num_ref_idx_l0_default_active_minus1 = (uint8_t)in->num_ref_idx_l0_default_active_minus1;
	out->num_ref_idx_l1_default_active_minus1 = (uint8_t)in->num_ref_idx_l1_default_active_minus1;
	out->weighted_bipred_idc = (StdVideoH264WeightedBipredIdc)in->weighted_bipred_idc;
	out->pic_init_qp_minus26 = (int8_t)in->pic_init_qp_minus26;
	out->pic_init_qs_minus26 = (int8_t)in->pic_init_qs_minus26;
	out->chroma_qp_index_offset = (int8_t)in->chroma_qp_index_offset;
	out->second_chroma_qp_index_offset =
		(int8_t)(in->extension_present ? in->second_chroma_qp_index_offset : in->chroma_qp_index_offset);
	if (in->pic_scaling_matrix_present_flag && sl) {
		medvk_fill_scaling(in->pic_scaling_list_present_flag, in->sl_use_default, in->sl_scaling_list, sl);
		out->pScalingLists = sl;
	}
}

/* ---- H.264 POC (8.2.1) & DPB reference marking (8.2.5) ---- */

static int32_t medvk_max_frame_num(const struct medvk_stream *s)
{
	return 1 << (s->as->log2_max_frame_num_minus4 + 4);
}

static void medvk_poc(struct medvk_stream *s, const struct mfmt_h264_slice_header *sh,
		      uint32_t nal_ref_idc, struct medvk_slot *c)
{
	const struct mfmt_h264_sps *sps = s->as;
	int32_t top, bottom;
	if (sps->pic_order_cnt_type == 0) {
		int32_t max_lsb = 1 << (sps->log2_max_pic_order_cnt_lsb_minus4 + 4);
		int32_t lsb = (int32_t)sh->pic_order_cnt_lsb, msb;
		if (sh->idr)
			s->prev_msb = s->prev_lsb = 0;
		if (lsb < s->prev_lsb && s->prev_lsb - lsb >= max_lsb / 2)
			msb = s->prev_msb + max_lsb;
		else if (lsb > s->prev_lsb && lsb - s->prev_lsb > max_lsb / 2)
			msb = s->prev_msb - max_lsb;
		else
			msb = s->prev_msb;
		top = msb + lsb;
		bottom = top + sh->delta_pic_order_cnt_bottom;
		if (nal_ref_idc) {
			s->prev_msb = msb;
			s->prev_lsb = lsb;
		}
	} else {
		int32_t max_fn = medvk_max_frame_num(s);
		if (sh->idr)
			s->fn_offset = 0;
		else if (s->prev_frame_num > sh->frame_num)
			s->fn_offset = s->prev_fn_offset + max_fn;
		else
			s->fn_offset = s->prev_fn_offset;
		if (sps->pic_order_cnt_type == 1) {
			int32_t n = (int32_t)sps->num_ref_frames_in_pic_order_cnt_cycle;
			int32_t abs_fn = n ? s->fn_offset + (int32_t)sh->frame_num : 0;
			int32_t expected = 0, delta = 0, i;
			if (nal_ref_idc == 0 && abs_fn > 0)
				abs_fn--;
			for (i = 0; i < n; i++)
				delta += sps->offset_for_ref_frame[i];
			if (abs_fn > 0 && n > 0) {
				int32_t cycle = (abs_fn - 1) / n, in_c = (abs_fn - 1) % n;
				expected = cycle * delta;
				for (i = 0; i <= in_c; i++)
					expected += sps->offset_for_ref_frame[i];
			}
			if (nal_ref_idc == 0)
				expected += sps->offset_for_non_ref_pic;
			top = expected + sh->delta_pic_order_cnt_0;
			bottom = top + sps->offset_for_top_to_bottom_field + sh->delta_pic_order_cnt_1;
		} else {
			top = sh->idr ? 0 : nal_ref_idc ? 2 * (s->fn_offset + (int32_t)sh->frame_num)
				      : 2 * (s->fn_offset + (int32_t)sh->frame_num) - 1;
			bottom = top;
		}
		s->prev_fn_offset = s->fn_offset;
	}
	c->top = top;
	c->bottom = bottom;
	c->poc = top < bottom ? top : bottom;
}

static void medvk_picnums(struct medvk_stream *s, uint32_t frame_num)
{
	uint32_t i;
	for (i = 0; i < s->dpb_slots; i++)
		if (s->slot[i].ref == 1)
			s->slot[i].frame_num_wrap = s->slot[i].frame_num > frame_num
				? (int32_t)s->slot[i].frame_num - medvk_max_frame_num(s)
				: (int32_t)s->slot[i].frame_num;
}

static int medvk_find_short(struct medvk_stream *s, int32_t picnum)
{
	uint32_t i;
	for (i = 0; i < s->dpb_slots; i++)
		if (s->slot[i].ref == 1 && s->slot[i].frame_num_wrap == picnum)
			return (int)i;
	return -1;
}

static int medvk_find_long(struct medvk_stream *s, uint32_t ltnum)
{
	uint32_t i;
	for (i = 0; i < s->dpb_slots; i++)
		if (s->slot[i].ref == 2 && s->slot[i].lt_idx == ltnum)
			return (int)i;
	return -1;
}

static int medvk_mark(struct medvk_stream *s, const struct mfmt_h264_slice_header *sh)
{
	struct medvk_slot *c = &s->slot[s->cur];
	uint32_t i;
	int k, mmco5 = 0, long_cur = 0, refs = 0, shorts = 0;
	if (sh->idr) {
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].ref = 0;
		if (sh->drpm_long_term_reference_flag) {
			c->ref = 2;
			c->lt_idx = 0;
			s->max_lt = 0;
		} else {
			c->ref = 1;
			s->max_lt = -1;
		}
		return 0;
	}
	if (sh->drpm_adaptive_ref_pic_marking_mode_flag) {
		int32_t cur = (int32_t)sh->frame_num;
		medvk_picnums(s, sh->frame_num);
		for (k = 0; k < sh->drpm_count; k++) {
			uint32_t op = sh->drpm_memory_management_control_operation[k];
			int32_t x = cur - ((int32_t)sh->drpm_difference_of_pic_nums_minus1[k] + 1);
			int j;
			switch (op) {
			case 1:
				if ((j = medvk_find_short(s, x)) >= 0)
					s->slot[j].ref = 0;
				break;
			case 2:
				if ((j = medvk_find_long(s, sh->drpm_long_term_pic_num[k])) >= 0)
					s->slot[j].ref = 0;
				break;
			case 3:
				if ((j = medvk_find_short(s, x)) >= 0) {
					int o = medvk_find_long(s, sh->drpm_long_term_frame_idx[k]);
					if (o >= 0)
						s->slot[o].ref = 0;
					s->slot[j].ref = 2;
					s->slot[j].lt_idx = sh->drpm_long_term_frame_idx[k];
				}
				break;
			case 4:
				s->max_lt = (int32_t)sh->drpm_max_long_term_frame_idx_plus1[k] - 1;
				for (i = 0; i < s->dpb_slots; i++)
					if (s->slot[i].ref == 2 && (int32_t)s->slot[i].lt_idx > s->max_lt)
						s->slot[i].ref = 0;
				break;
			case 5:
				for (i = 0; i < s->dpb_slots; i++)
					if ((int)i != s->cur)
						s->slot[i].ref = 0;
				s->max_lt = -1;
				mmco5 = 1;
				break;
			case 6:
				if ((j = medvk_find_long(s, sh->drpm_long_term_frame_idx[k])) >= 0)
					s->slot[j].ref = 0;
				c->ref = 2;
				c->lt_idx = sh->drpm_long_term_frame_idx[k];
				long_cur = 1;
				break;
			default:
				break;
			}
		}
		if (!long_cur)
			c->ref = 1;
		return mmco5;
	}
	for (i = 0; i < s->dpb_slots; i++) {
		refs += s->slot[i].ref != 0;
		shorts += s->slot[i].ref == 1;
	}
	{
		uint32_t maxr = s->as->max_num_ref_frames ? s->as->max_num_ref_frames : 1;
		if ((uint32_t)refs >= maxr && shorts > 0) {
			int oldest = -1;
			medvk_picnums(s, sh->frame_num);
			for (i = 0; i < s->dpb_slots; i++)
				if (s->slot[i].ref == 1 &&
				    (oldest < 0 || s->slot[i].frame_num_wrap < s->slot[oldest].frame_num_wrap))
					oldest = (int)i;
			if (oldest >= 0)
				s->slot[oldest].ref = 0;
		}
	}
	c->ref = 1;
	return 0;
}

static uint32_t medvk_outq_count(const struct medvk_stream *s)
{
	uint32_t n = 0;
	int i;
	for (i = 0; i < MEDVK_OUT_SLOTS; i++)
		n += s->outq[i].used != 0;
	return n;
}

static int medvk_has_older_epoch(const struct medvk_stream *s)
{
	int i;
	for (i = 0; i < MEDVK_OUT_SLOTS; i++)
		if (s->outq[i].used && s->outq[i].epoch < s->epoch)
			return 1;
	return 0;
}

static int medvk_next_out(const struct medvk_stream *s)
{
	int best = -1, i;
	for (i = 0; i < MEDVK_OUT_SLOTS; i++) {
		if (!s->outq[i].used)
			continue;
		if (best < 0 || s->outq[i].epoch < s->outq[best].epoch ||
		    (s->outq[i].epoch == s->outq[best].epoch && s->outq[i].poc < s->outq[best].poc))
			best = i;
	}
	return best;
}

static uint32_t medvk_max_reorder(const struct medvk_stream *s)
{
	if (s->nvdec_order)
		return 0;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_H265) {
		if (s->hevc.active_sps >= 0 && s->hevc.sps_ok[s->hevc.active_sps]) {
			const struct mfmt_h265_sps *sps = &s->hevc.sps[s->hevc.active_sps];
			uint32_t tl = sps->sps_max_sub_layers_minus1 <= 6u ? sps->sps_max_sub_layers_minus1 : 6u;
			return sps->sps_max_num_reorder_pics[tl];
		}
		return 0;
	}
#endif
	if (s->as && s->as->vui_parameters_present_flag && s->as->bitstream_restriction_flag)
		return s->as->max_num_reorder_frames;
	return s->as ? s->as->max_num_ref_frames : 0;
}

/* ---- Vulkan device bootstrap & capability probing ---- */

static int medvk_find_mem_type(uint32_t bits, VkMemoryPropertyFlags want)
{
	uint32_t i;
	for (i = 0; i < medvk_dev.mem_props.memoryTypeCount; i++)
		if ((bits & (1u << i)) && (medvk_dev.mem_props.memoryTypes[i].propertyFlags & want) == want)
			return (int)i;
	return -1;
}

static int medvk_has_ext(const VkExtensionProperties *exts, uint32_t n, const char *name)
{
	uint32_t i;
	for (i = 0; i < n; i++)
		if (strcmp(exts[i].extensionName, name) == 0)
			return 1;
	return 0;
}

static int medvk_query_vid_fmt(VkPhysicalDevice phys, const VkVideoProfileListInfoKHR *plist,
			       VkImageUsageFlags usage, VkVideoFormatPropertiesKHR *out)
{
	VkPhysicalDeviceVideoFormatInfoKHR vfi;
	VkVideoFormatPropertiesKHR fmts[32];
	uint32_t n = 0, i;
	memset(&vfi, 0, sizeof vfi);
	vfi.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VIDEO_FORMAT_INFO_KHR;
	vfi.pNext = plist;
	vfi.imageUsage = usage;
	if (medvk_dev.pfn_vid_fmts(phys, &vfi, &n, NULL) != VK_SUCCESS || n == 0)
		return -1;
	if (n > 32)
		n = 32;
	memset(fmts, 0, sizeof fmts);
	for (i = 0; i < n; i++)
		fmts[i].sType = VK_STRUCTURE_TYPE_VIDEO_FORMAT_PROPERTIES_KHR;
	if (medvk_dev.pfn_vid_fmts(phys, &vfi, &n, fmts) != VK_SUCCESS)
		return -1;
	for (i = 0; i < n; i++) {
		if (fmts[i].format == VK_FORMAT_G8_B8R8_2PLANE_420_UNORM &&
		    fmts[i].imageType == VK_IMAGE_TYPE_2D &&
		    (fmts[i].imageUsageFlags & usage) == usage) {
			*out = fmts[i];
			return 0;
		}
	}
	return -1;
}

static void medvk_init_device(void)
{
	VkApplicationInfo app;
	VkInstanceCreateInfo ici;
	uint32_t np = 0, pi;
	VkPhysicalDevice phys[16];
#ifdef _WIN32
	HMODULE lib = NULL;
#else
	void *lib = NULL;
#endif
	if (medvk_dev.tried)
		return;
	medvk_dev.tried = 1;
#ifdef _WIN32
	lib = LoadLibraryA("vulkan-1.dll");
	if (!lib)
		return;
	medvk_dev.pfn_gipa = (PFN_vkGetInstanceProcAddr)GetProcAddress(lib, "vkGetInstanceProcAddr");
#else
	lib = dlopen("libvulkan.so.1", RTLD_LAZY);
	if (!lib)
		lib = dlopen("libvulkan.so", RTLD_LAZY);
	if (!lib)
		return;
	medvk_dev.pfn_gipa = (PFN_vkGetInstanceProcAddr)dlsym(lib, "vkGetInstanceProcAddr");
#endif
	if (!medvk_dev.pfn_gipa)
		goto fail;
	medvk_dev.pfn_create_inst = (PFN_vkCreateInstance)medvk_dev.pfn_gipa(VK_NULL_HANDLE, "vkCreateInstance");
	if (!medvk_dev.pfn_create_inst)
		goto fail;
	memset(&app, 0, sizeof app);
	app.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
	app.pApplicationName = "xspe-vkvideo";
	app.apiVersion = VK_API_VERSION_1_3;
	memset(&ici, 0, sizeof ici);
	ici.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
	ici.pApplicationInfo = &app;
	if (medvk_dev.pfn_create_inst(&ici, NULL, &medvk_dev.inst) != VK_SUCCESS)
		goto fail;
#define GIPA(f, n) medvk_dev.f = (PFN_##n)medvk_dev.pfn_gipa(medvk_dev.inst, #n)
	GIPA(pfn_destroy_inst, vkDestroyInstance);
	GIPA(pfn_enum_phys, vkEnumeratePhysicalDevices);
	GIPA(pfn_qfam_props2, vkGetPhysicalDeviceQueueFamilyProperties2);
	GIPA(pfn_enum_ext, vkEnumerateDeviceExtensionProperties);
	GIPA(pfn_mem_props, vkGetPhysicalDeviceMemoryProperties);
	GIPA(pfn_create_dev, vkCreateDevice);
	GIPA(pfn_gdpa, vkGetDeviceProcAddr);
	GIPA(pfn_vid_caps, vkGetPhysicalDeviceVideoCapabilitiesKHR);
	GIPA(pfn_vid_fmts, vkGetPhysicalDeviceVideoFormatPropertiesKHR);
#undef GIPA
	if (!medvk_dev.pfn_enum_phys || !medvk_dev.pfn_qfam_props2 || !medvk_dev.pfn_vid_caps || !medvk_dev.pfn_vid_fmts)
		goto fail;
	medvk_dev.pfn_enum_phys(medvk_dev.inst, &np, NULL);
	if (np == 0)
		goto fail;
	if (np > 16)
		np = 16;
	medvk_dev.pfn_enum_phys(medvk_dev.inst, &np, phys);
	for (pi = 0; pi < np; pi++) {
		uint32_t nq = 0, qi, ne = 0;
		VkQueueFamilyProperties2 qprops[32];
		VkQueueFamilyVideoPropertiesKHR qvprops[32];
		VkExtensionProperties *exts;
		int dec_q = -1, xfer_q = -1;
		medvk_dev.pfn_enum_ext(phys[pi], NULL, &ne, NULL);
		if (ne == 0)
			continue;
		exts = (VkExtensionProperties *)malloc(ne * sizeof *exts);
		if (!exts)
			continue;
		medvk_dev.pfn_enum_ext(phys[pi], NULL, &ne, exts);
		if (!medvk_has_ext(exts, ne, VK_KHR_VIDEO_QUEUE_EXTENSION_NAME) ||
		    !medvk_has_ext(exts, ne, VK_KHR_VIDEO_DECODE_QUEUE_EXTENSION_NAME) ||
		    !medvk_has_ext(exts, ne, VK_KHR_VIDEO_DECODE_H264_EXTENSION_NAME)) {
			free(exts);
			continue;
		}
		medvk_dev.caps = MEDVK_CAP_H264;
		if (medvk_has_ext(exts, ne, "VK_KHR_video_decode_h265"))
			medvk_dev.caps |= MEDVK_CAP_H265;
		if (medvk_has_ext(exts, ne, "VK_KHR_video_decode_vp9"))
			medvk_dev.caps |= MEDVK_CAP_VP9;
		if (medvk_has_ext(exts, ne, "VK_KHR_video_decode_av1"))
			medvk_dev.caps |= MEDVK_CAP_AV1;
		free(exts);
		medvk_dev.pfn_qfam_props2(phys[pi], &nq, NULL);
		if (nq > 32)
			nq = 32;
		memset(qprops, 0, sizeof qprops);
		memset(qvprops, 0, sizeof qvprops);
		for (qi = 0; qi < nq; qi++) {
			qprops[qi].sType = VK_STRUCTURE_TYPE_QUEUE_FAMILY_PROPERTIES_2;
			qprops[qi].pNext = &qvprops[qi];
			qvprops[qi].sType = VK_STRUCTURE_TYPE_QUEUE_FAMILY_VIDEO_PROPERTIES_KHR;
		}
		medvk_dev.pfn_qfam_props2(phys[pi], &nq, qprops);
		for (qi = 0; qi < nq; qi++) {
			VkQueueFlags f = qprops[qi].queueFamilyProperties.queueFlags;
			if (dec_q < 0 && (f & VK_QUEUE_VIDEO_DECODE_BIT_KHR) &&
			    (qvprops[qi].videoCodecOperations & VK_VIDEO_CODEC_OPERATION_DECODE_H264_BIT_KHR))
				dec_q = (int)qi;
			if (xfer_q < 0 && (f & (VK_QUEUE_TRANSFER_BIT | VK_QUEUE_GRAPHICS_BIT | VK_QUEUE_COMPUTE_BIT)))
				xfer_q = (int)qi;
		}
		if (dec_q < 0 || xfer_q < 0)
			continue;
		/* Query H.264 decode capabilities */
		{
			VkVideoDecodeH264ProfileInfoKHR h264_prof;
			VkVideoProfileInfoKHR prof;
			memset(&h264_prof, 0, sizeof h264_prof);
			h264_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_PROFILE_INFO_KHR;
			h264_prof.stdProfileIdc = STD_VIDEO_H264_PROFILE_IDC_HIGH;
			h264_prof.pictureLayout = VK_VIDEO_DECODE_H264_PICTURE_LAYOUT_PROGRESSIVE_KHR;
			memset(&prof, 0, sizeof prof);
			prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
			prof.pNext = &h264_prof;
			prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_H264_BIT_KHR;
			prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
			prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
			prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
			memset(&medvk_dev.h264_codec_caps, 0, sizeof medvk_dev.h264_codec_caps);
			medvk_dev.h264_codec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_CAPABILITIES_KHR;
			memset(&medvk_dev.h264_dec_caps, 0, sizeof medvk_dev.h264_dec_caps);
			medvk_dev.h264_dec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_CAPABILITIES_KHR;
			medvk_dev.h264_dec_caps.pNext = &medvk_dev.h264_codec_caps;
			memset(&medvk_dev.h264_caps, 0, sizeof medvk_dev.h264_caps);
			medvk_dev.h264_caps.sType = VK_STRUCTURE_TYPE_VIDEO_CAPABILITIES_KHR;
			medvk_dev.h264_caps.pNext = &medvk_dev.h264_dec_caps;
			if (medvk_dev.pfn_vid_caps(phys[pi], &prof, &medvk_dev.h264_caps) != VK_SUCCESS)
				continue;
			if (medvk_dev.h264_caps.maxDpbSlots < 2 || medvk_dev.h264_caps.maxActiveReferencePictures < 1)
				continue;
			medvk_dev.hw_separate_refs = (medvk_dev.h264_caps.flags &
						      VK_VIDEO_CAPABILITY_SEPARATE_REFERENCE_IMAGES_BIT_KHR) != 0;
			medvk_dev.hw_coincide = (medvk_dev.h264_dec_caps.flags &
						 VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_COINCIDE_BIT_KHR) != 0;
			medvk_dev.hw_distinct = (medvk_dev.h264_dec_caps.flags &
						 VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_DISTINCT_BIT_KHR) != 0;
			medvk_dev.separate_refs = medvk_dev.hw_separate_refs;
			{
				VkVideoProfileListInfoKHR plist;
				memset(&plist, 0, sizeof plist);
				plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
				plist.profileCount = 1;
				plist.pProfiles = &prof;
				medvk_dev.coincide = 0;
				if (medvk_dev.hw_coincide) {
					VkImageUsageFlags u = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR |
							      VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
							      VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
					if (medvk_query_vid_fmt(phys[pi], &plist, u, &medvk_dev.dpb_fmt) == 0) {
						medvk_dev.dst_fmt = medvk_dev.dpb_fmt;
						medvk_dev.coincide = 1;
					}
				}
				if (!medvk_dev.coincide) {
					if (!medvk_dev.hw_distinct)
						continue;
					if (medvk_query_vid_fmt(phys[pi], &plist,
								VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR,
								&medvk_dev.dpb_fmt) != 0)
						continue;
					if (medvk_query_vid_fmt(phys[pi], &plist,
								VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
								VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
								&medvk_dev.dst_fmt) != 0)
						continue;
				}
			}
		}
		{
			float prio = 1.0f;
			VkDeviceQueueCreateInfo qci[2];
			uint32_t qci_n = 0;
			const char *dexts[8];
			uint32_t dext_n = 0;
			VkDeviceCreateInfo dci;
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
			VkPhysicalDeviceVideoDecodeVP9FeaturesKHR vp9_feat;
#endif
			memset(qci, 0, sizeof qci);
			qci[qci_n].sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
			qci[qci_n].queueFamilyIndex = (uint32_t)dec_q;
			qci[qci_n].queueCount = 1;
			qci[qci_n].pQueuePriorities = &prio;
			qci_n++;
			if (xfer_q != dec_q) {
				qci[qci_n].sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
				qci[qci_n].queueFamilyIndex = (uint32_t)xfer_q;
				qci[qci_n].queueCount = 1;
				qci[qci_n].pQueuePriorities = &prio;
				qci_n++;
			}
			dexts[dext_n++] = VK_KHR_VIDEO_QUEUE_EXTENSION_NAME;
			dexts[dext_n++] = VK_KHR_VIDEO_DECODE_QUEUE_EXTENSION_NAME;
			dexts[dext_n++] = VK_KHR_VIDEO_DECODE_H264_EXTENSION_NAME;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
			medvk_dev.h265_ready = 0;
			if (medvk_dev.caps & MEDVK_CAP_H265) {
				VkVideoDecodeH265ProfileInfoKHR h265_prof;
				VkVideoProfileInfoKHR prof265;
				VkVideoProfileListInfoKHR plist265;
				memset(&h265_prof, 0, sizeof h265_prof);
				h265_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_PROFILE_INFO_KHR;
				h265_prof.stdProfileIdc = STD_VIDEO_H265_PROFILE_IDC_MAIN;
				memset(&prof265, 0, sizeof prof265);
				prof265.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
				prof265.pNext = &h265_prof;
				prof265.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_H265_BIT_KHR;
				prof265.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
				prof265.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				prof265.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				memset(&medvk_dev.h265_codec_caps, 0, sizeof medvk_dev.h265_codec_caps);
				medvk_dev.h265_codec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_CAPABILITIES_KHR;
				memset(&medvk_dev.h265_dec_caps, 0, sizeof medvk_dev.h265_dec_caps);
				medvk_dev.h265_dec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_CAPABILITIES_KHR;
				medvk_dev.h265_dec_caps.pNext = &medvk_dev.h265_codec_caps;
				memset(&medvk_dev.h265_caps, 0, sizeof medvk_dev.h265_caps);
				medvk_dev.h265_caps.sType = VK_STRUCTURE_TYPE_VIDEO_CAPABILITIES_KHR;
				medvk_dev.h265_caps.pNext = &medvk_dev.h265_dec_caps;
				if (medvk_dev.pfn_vid_caps(phys[pi], &prof265, &medvk_dev.h265_caps) == VK_SUCCESS &&
				    medvk_dev.h265_caps.maxDpbSlots >= 2 &&
				    medvk_dev.h265_caps.maxActiveReferencePictures >= 1) {
					int h265_ok = 0;
					medvk_dev.h265_separate_refs =
						(medvk_dev.h265_caps.flags &
						 VK_VIDEO_CAPABILITY_SEPARATE_REFERENCE_IMAGES_BIT_KHR) != 0;
					medvk_dev.h265_coincide = 0;
					memset(&plist265, 0, sizeof plist265);
					plist265.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
					plist265.profileCount = 1;
					plist265.pProfiles = &prof265;
					if (medvk_dev.h265_dec_caps.flags &
					    VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_COINCIDE_BIT_KHR) {
						VkImageUsageFlags u = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR |
								      VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
								      VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
						if (medvk_query_vid_fmt(phys[pi], &plist265, u,
									&medvk_dev.h265_dpb_fmt) == 0) {
							medvk_dev.h265_dst_fmt = medvk_dev.h265_dpb_fmt;
							medvk_dev.h265_coincide = 1;
							h265_ok = 1;
						}
					}
					if (!h265_ok &&
					    (medvk_dev.h265_dec_caps.flags &
					     VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_DISTINCT_BIT_KHR) &&
					    medvk_query_vid_fmt(phys[pi], &plist265,
								VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR,
								&medvk_dev.h265_dpb_fmt) == 0 &&
					    medvk_query_vid_fmt(phys[pi], &plist265,
								VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
									VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
								&medvk_dev.h265_dst_fmt) == 0) {
						h265_ok = 1;
					}
					if (h265_ok) {
						dexts[dext_n++] = VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME;
						medvk_dev.h265_ready = 1;
					}
				}
			}
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
			/* Probe optional VK_KHR_video_decode_av1 capabilities (Neon Guard #1). */
			medvk_dev.av1_ready = 0;
			if ((medvk_dev.caps & MEDVK_CAP_AV1) &&
			    (qvprops[dec_q].videoCodecOperations & VK_VIDEO_CODEC_OPERATION_DECODE_AV1_BIT_KHR)) {
				VkVideoDecodeAV1ProfileInfoKHR av1_prof;
				VkVideoProfileInfoKHR aprof;
				memset(&av1_prof, 0, sizeof av1_prof);
				av1_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_PROFILE_INFO_KHR;
				av1_prof.stdProfile = STD_VIDEO_AV1_PROFILE_MAIN;
				av1_prof.filmGrainSupport = VK_FALSE;
				memset(&aprof, 0, sizeof aprof);
				aprof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
				aprof.pNext = &av1_prof;
				aprof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_AV1_BIT_KHR;
				aprof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
				aprof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				aprof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				memset(&medvk_dev.av1_codec_caps, 0, sizeof medvk_dev.av1_codec_caps);
				medvk_dev.av1_codec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_CAPABILITIES_KHR;
				memset(&medvk_dev.av1_dec_caps, 0, sizeof medvk_dev.av1_dec_caps);
				medvk_dev.av1_dec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_CAPABILITIES_KHR;
				medvk_dev.av1_dec_caps.pNext = &medvk_dev.av1_codec_caps;
				memset(&medvk_dev.av1_caps, 0, sizeof medvk_dev.av1_caps);
				medvk_dev.av1_caps.sType = VK_STRUCTURE_TYPE_VIDEO_CAPABILITIES_KHR;
				medvk_dev.av1_caps.pNext = &medvk_dev.av1_dec_caps;
				if (medvk_dev.pfn_vid_caps(phys[pi], &aprof, &medvk_dev.av1_caps) == VK_SUCCESS &&
				    medvk_dev.av1_caps.maxDpbSlots >= 9 &&
				    medvk_dev.av1_caps.maxActiveReferencePictures >= 7) {
					VkVideoProfileListInfoKHR aplist;
					int acoincide = 0, afmt_ok = 0;
					memset(&aplist, 0, sizeof aplist);
					aplist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
					aplist.profileCount = 1;
					aplist.pProfiles = &aprof;
					medvk_dev.av1_separate_refs =
						(medvk_dev.av1_caps.flags &
						 VK_VIDEO_CAPABILITY_SEPARATE_REFERENCE_IMAGES_BIT_KHR) != 0;
					if (medvk_dev.av1_dec_caps.flags &
					    VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_COINCIDE_BIT_KHR) {
						VkImageUsageFlags u = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR |
								      VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
								      VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
						if (medvk_query_vid_fmt(phys[pi], &aplist, u,
									&medvk_dev.av1_dpb_fmt) == 0) {
							medvk_dev.av1_dst_fmt = medvk_dev.av1_dpb_fmt;
							acoincide = 1;
							afmt_ok = 1;
						}
					}
					if (!afmt_ok &&
					    (medvk_dev.av1_dec_caps.flags &
					     VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_DISTINCT_BIT_KHR)) {
						if (medvk_query_vid_fmt(phys[pi], &aplist,
									VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR,
									&medvk_dev.av1_dpb_fmt) == 0 &&
						    medvk_query_vid_fmt(phys[pi], &aplist,
									VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
									VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
									&medvk_dev.av1_dst_fmt) == 0)
							afmt_ok = 1;
					}
					if (afmt_ok) {
						medvk_dev.av1_coincide = acoincide;
						medvk_dev.av1_ready = 1;
						dexts[dext_n++] = VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME;
					}
				}
			}
			if (!medvk_dev.av1_ready)
				medvk_dev.caps &= ~MEDVK_CAP_AV1;
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
			medvk_dev.vp9_ok = 0;
			if ((medvk_dev.caps & MEDVK_CAP_VP9) &&
			    (qvprops[dec_q].videoCodecOperations & VK_VIDEO_CODEC_OPERATION_DECODE_VP9_BIT_KHR)) {
				VkVideoDecodeVP9ProfileInfoKHR vp9_prof;
				VkVideoProfileInfoKHR prof_vp9;
				VkVideoProfileListInfoKHR plist_vp9;
				int hw_coin, hw_dist;
				memset(&vp9_prof, 0, sizeof vp9_prof);
				vp9_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_VP9_PROFILE_INFO_KHR;
				vp9_prof.stdProfile = STD_VIDEO_VP9_PROFILE_0;
				memset(&prof_vp9, 0, sizeof prof_vp9);
				prof_vp9.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
				prof_vp9.pNext = &vp9_prof;
				prof_vp9.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_VP9_BIT_KHR;
				prof_vp9.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
				prof_vp9.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				prof_vp9.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
				memset(&medvk_dev.vp9_codec_caps, 0, sizeof medvk_dev.vp9_codec_caps);
				medvk_dev.vp9_codec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_VP9_CAPABILITIES_KHR;
				memset(&medvk_dev.vp9_dec_caps, 0, sizeof medvk_dev.vp9_dec_caps);
				medvk_dev.vp9_dec_caps.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_CAPABILITIES_KHR;
				medvk_dev.vp9_dec_caps.pNext = &medvk_dev.vp9_codec_caps;
				memset(&medvk_dev.vp9_caps, 0, sizeof medvk_dev.vp9_caps);
				medvk_dev.vp9_caps.sType = VK_STRUCTURE_TYPE_VIDEO_CAPABILITIES_KHR;
				medvk_dev.vp9_caps.pNext = &medvk_dev.vp9_dec_caps;
				if (medvk_dev.pfn_vid_caps(phys[pi], &prof_vp9, &medvk_dev.vp9_caps) == VK_SUCCESS &&
				    medvk_dev.vp9_caps.maxDpbSlots >= 9 &&
				    medvk_dev.vp9_caps.maxActiveReferencePictures >= 3) {
					medvk_dev.vp9_separate_refs =
						(medvk_dev.vp9_caps.flags &
						 VK_VIDEO_CAPABILITY_SEPARATE_REFERENCE_IMAGES_BIT_KHR) != 0;
					hw_coin = (medvk_dev.vp9_dec_caps.flags &
						   VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_COINCIDE_BIT_KHR) != 0;
					hw_dist = (medvk_dev.vp9_dec_caps.flags &
						   VK_VIDEO_DECODE_CAPABILITY_DPB_AND_OUTPUT_DISTINCT_BIT_KHR) != 0;
					memset(&plist_vp9, 0, sizeof plist_vp9);
					plist_vp9.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
					plist_vp9.profileCount = 1;
					plist_vp9.pProfiles = &prof_vp9;
					medvk_dev.vp9_coincide = 0;
					if (hw_coin) {
						VkImageUsageFlags u = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR |
								      VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
								      VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
						if (medvk_query_vid_fmt(phys[pi], &plist_vp9, u, &medvk_dev.vp9_dpb_fmt) == 0) {
							medvk_dev.vp9_dst_fmt = medvk_dev.vp9_dpb_fmt;
							medvk_dev.vp9_coincide = 1;
							medvk_dev.vp9_ok = 1;
						}
					}
					if (!medvk_dev.vp9_ok && hw_dist) {
						if (medvk_query_vid_fmt(phys[pi], &plist_vp9,
									VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR,
									&medvk_dev.vp9_dpb_fmt) == 0 &&
						    medvk_query_vid_fmt(phys[pi], &plist_vp9,
									VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
									VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
									&medvk_dev.vp9_dst_fmt) == 0)
							medvk_dev.vp9_ok = 1;
					}
				}
			}
			if (medvk_dev.vp9_ok)
				dexts[dext_n++] = VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME;
			else
				medvk_dev.caps &= ~MEDVK_CAP_VP9;
#else
			medvk_dev.caps &= ~MEDVK_CAP_VP9;
#endif
			memset(&dci, 0, sizeof dci);
			dci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
			if (medvk_dev.vp9_ok) {
				memset(&vp9_feat, 0, sizeof vp9_feat);
				vp9_feat.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VIDEO_DECODE_VP9_FEATURES_KHR;
				vp9_feat.videoDecodeVP9 = VK_TRUE;
				dci.pNext = &vp9_feat;
			}
#endif
			dci.queueCreateInfoCount = qci_n;
			dci.pQueueCreateInfos = qci;
			dci.enabledExtensionCount = dext_n;
			dci.ppEnabledExtensionNames = dexts;
			if (medvk_dev.pfn_create_dev(phys[pi], &dci, NULL, &medvk_dev.dev) != VK_SUCCESS)
				continue;
			medvk_dev.phys = phys[pi];
			medvk_dev.dec_qfam = (uint32_t)dec_q;
			medvk_dev.xfer_qfam = (uint32_t)xfer_q;
			medvk_dev.pfn_mem_props(phys[pi], &medvk_dev.mem_props);
			break;
		}
	}
	if (!medvk_dev.dev)
		goto fail;
#define GDPA(f, n) medvk_dev.f = (PFN_##n)medvk_dev.pfn_gdpa(medvk_dev.dev, #n)
	GDPA(pfn_destroy_dev, vkDestroyDevice);
	GDPA(pfn_get_q, vkGetDeviceQueue);
	GDPA(pfn_create_cpool, vkCreateCommandPool);
	GDPA(pfn_destroy_cpool, vkDestroyCommandPool);
	GDPA(pfn_alloc_cb, vkAllocateCommandBuffers);
	GDPA(pfn_free_cb, vkFreeCommandBuffers);
	GDPA(pfn_reset_cb, vkResetCommandBuffer);
	GDPA(pfn_begin_cb, vkBeginCommandBuffer);
	GDPA(pfn_end_cb, vkEndCommandBuffer);
	GDPA(pfn_q_submit, vkQueueSubmit);
	GDPA(pfn_q_wait, vkQueueWaitIdle);
	GDPA(pfn_create_fence, vkCreateFence);
	GDPA(pfn_destroy_fence, vkDestroyFence);
	GDPA(pfn_wait_fences, vkWaitForFences);
	GDPA(pfn_reset_fences, vkResetFences);
	GDPA(pfn_create_buf, vkCreateBuffer);
	GDPA(pfn_destroy_buf, vkDestroyBuffer);
	GDPA(pfn_buf_mem_req, vkGetBufferMemoryRequirements);
	GDPA(pfn_create_img, vkCreateImage);
	GDPA(pfn_destroy_img, vkDestroyImage);
	GDPA(pfn_img_mem_req, vkGetImageMemoryRequirements);
	GDPA(pfn_create_view, vkCreateImageView);
	GDPA(pfn_destroy_view, vkDestroyImageView);
	GDPA(pfn_alloc_mem, vkAllocateMemory);
	GDPA(pfn_free_mem, vkFreeMemory);
	GDPA(pfn_bind_buf, vkBindBufferMemory);
	GDPA(pfn_bind_img, vkBindImageMemory);
	GDPA(pfn_map_mem, vkMapMemory);
	GDPA(pfn_unmap_mem, vkUnmapMemory);
	GDPA(pfn_inval_mem, vkInvalidateMappedMemoryRanges);
	GDPA(pfn_barrier, vkCmdPipelineBarrier);
	GDPA(pfn_copy_img_to_buf, vkCmdCopyImageToBuffer);
	GDPA(pfn_create_vsess, vkCreateVideoSessionKHR);
	GDPA(pfn_destroy_vsess, vkDestroyVideoSessionKHR);
	GDPA(pfn_vsess_mem_req, vkGetVideoSessionMemoryRequirementsKHR);
	GDPA(pfn_bind_vsess_mem, vkBindVideoSessionMemoryKHR);
	GDPA(pfn_create_vparams, vkCreateVideoSessionParametersKHR);
	GDPA(pfn_update_vparams, vkUpdateVideoSessionParametersKHR);
	GDPA(pfn_destroy_vparams, vkDestroyVideoSessionParametersKHR);
	GDPA(pfn_begin_vid, vkCmdBeginVideoCodingKHR);
	GDPA(pfn_ctrl_vid, vkCmdControlVideoCodingKHR);
	GDPA(pfn_decode_vid, vkCmdDecodeVideoKHR);
	GDPA(pfn_end_vid, vkCmdEndVideoCodingKHR);
#undef GDPA
	medvk_dev.pfn_get_q(medvk_dev.dev, medvk_dev.dec_qfam, 0, &medvk_dev.dec_q);
	medvk_dev.pfn_get_q(medvk_dev.dev, medvk_dev.xfer_qfam, 0, &medvk_dev.xfer_q);
	{
		VkCommandPoolCreateInfo pci;
		memset(&pci, 0, sizeof pci);
		pci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
		pci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
		pci.queueFamilyIndex = medvk_dev.dec_qfam;
		if (medvk_dev.pfn_create_cpool(medvk_dev.dev, &pci, NULL, &medvk_dev.dec_pool) != VK_SUCCESS)
			goto fail;
		pci.queueFamilyIndex = medvk_dev.xfer_qfam;
		if (medvk_dev.pfn_create_cpool(medvk_dev.dev, &pci, NULL, &medvk_dev.xfer_pool) != VK_SUCCESS)
			goto fail;
	}
	medvk_dev.ready = 1;
	return;
fail:
	if (medvk_dev.xfer_pool && medvk_dev.pfn_destroy_cpool) {
		medvk_dev.pfn_destroy_cpool(medvk_dev.dev, medvk_dev.xfer_pool, NULL);
		medvk_dev.xfer_pool = VK_NULL_HANDLE;
	}
	if (medvk_dev.dec_pool && medvk_dev.pfn_destroy_cpool) {
		medvk_dev.pfn_destroy_cpool(medvk_dev.dev, medvk_dev.dec_pool, NULL);
		medvk_dev.dec_pool = VK_NULL_HANDLE;
	}
	if (medvk_dev.dev && medvk_dev.pfn_destroy_dev) {
		medvk_dev.pfn_destroy_dev(medvk_dev.dev, NULL);
		medvk_dev.dev = VK_NULL_HANDLE;
	}
	if (medvk_dev.inst && medvk_dev.pfn_destroy_inst) {
		medvk_dev.pfn_destroy_inst(medvk_dev.inst, NULL);
		medvk_dev.inst = VK_NULL_HANDLE;
	}
#ifdef _WIN32
	if (lib)
		FreeLibrary(lib);
#else
	if (lib)
		dlclose(lib);
#endif
}

/* ---- Vulkan resource creation helpers ---- */

static int medvk_make_nv12_img(uint32_t w, uint32_t h, uint32_t array_layers,
			       const VkVideoFormatPropertiesKHR *vfmt, VkImageUsageFlags usage,
			       const VkVideoProfileListInfoKHR *plist,
			       VkImage *out_img, VkDeviceMemory *out_mem, VkImageView *out_view)
{
	VkImageCreateInfo ici;
	VkMemoryRequirements mr;
	VkMemoryAllocateInfo mai;
	VkImageViewCreateInfo vci;
	uint32_t qfams[2];
	int mt;
	memset(&ici, 0, sizeof ici);
	ici.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
	ici.pNext = plist;
	ici.imageType = vfmt->imageType;
	ici.format = vfmt->format;
	ici.extent.width = w;
	ici.extent.height = h;
	ici.extent.depth = 1;
	ici.mipLevels = 1;
	ici.arrayLayers = array_layers;
	ici.samples = VK_SAMPLE_COUNT_1_BIT;
	ici.tiling = vfmt->imageTiling;
	ici.usage = usage;
	ici.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
	if (medvk_dev.dec_qfam != medvk_dev.xfer_qfam) {
		qfams[0] = medvk_dev.dec_qfam;
		qfams[1] = medvk_dev.xfer_qfam;
		ici.sharingMode = VK_SHARING_MODE_CONCURRENT;
		ici.queueFamilyIndexCount = 2;
		ici.pQueueFamilyIndices = qfams;
	} else {
		ici.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	}
	if (medvk_dev.pfn_create_img(medvk_dev.dev, &ici, NULL, out_img) != VK_SUCCESS)
		return -1;
	medvk_dev.pfn_img_mem_req(medvk_dev.dev, *out_img, &mr);
	mt = medvk_find_mem_type(mr.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
	if (mt < 0)
		mt = medvk_find_mem_type(mr.memoryTypeBits, 0);
	if (mt < 0)
		return -1;
	memset(&mai, 0, sizeof mai);
	mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	mai.allocationSize = mr.size;
	mai.memoryTypeIndex = (uint32_t)mt;
	if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, out_mem) != VK_SUCCESS)
		return -1;
	if (medvk_dev.pfn_bind_img(medvk_dev.dev, *out_img, *out_mem, 0) != VK_SUCCESS)
		return -1;
	memset(&vci, 0, sizeof vci);
	vci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
	vci.image = *out_img;
	vci.viewType = array_layers > 1 ? VK_IMAGE_VIEW_TYPE_2D_ARRAY : VK_IMAGE_VIEW_TYPE_2D;
	vci.format = vfmt->format;
	vci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	vci.subresourceRange.levelCount = 1;
	vci.subresourceRange.layerCount = array_layers;
	if (medvk_dev.pfn_create_view(medvk_dev.dev, &vci, NULL, out_view) != VK_SUCCESS)
		return -1;
	return 0;
}

static int medvk_make_buf(uint32_t size, VkBufferUsageFlags usage, const VkVideoProfileListInfoKHR *plist,
			  int prefer_cached, int *out_coherent,
			  VkBuffer *out_buf, VkDeviceMemory *out_mem, uint8_t **out_map)
{
	VkBufferCreateInfo bci;
	VkMemoryRequirements mr;
	VkMemoryAllocateInfo mai;
	int mt = -1, coh = 1;
	memset(&bci, 0, sizeof bci);
	bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
	bci.pNext = plist;
	bci.size = size;
	bci.usage = usage;
	bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
	if (medvk_dev.pfn_create_buf(medvk_dev.dev, &bci, NULL, out_buf) != VK_SUCCESS)
		return -1;
	medvk_dev.pfn_buf_mem_req(medvk_dev.dev, *out_buf, &mr);
	if (prefer_cached) {
		mt = medvk_find_mem_type(mr.memoryTypeBits,
					 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
					 VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
					 VK_MEMORY_PROPERTY_HOST_CACHED_BIT);
		if (mt < 0) {
			mt = medvk_find_mem_type(mr.memoryTypeBits,
						 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
						 VK_MEMORY_PROPERTY_HOST_CACHED_BIT);
			if (mt >= 0)
				coh = 0;
		}
	}
	if (mt < 0) {
		mt = medvk_find_mem_type(mr.memoryTypeBits,
					 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
		coh = 1;
	}
	if (mt < 0)
		return -1;
	if (out_coherent)
		*out_coherent = coh;
	memset(&mai, 0, sizeof mai);
	mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
	mai.allocationSize = mr.size;
	mai.memoryTypeIndex = (uint32_t)mt;
	if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, out_mem) != VK_SUCCESS)
		return -1;
	if (medvk_dev.pfn_bind_buf(medvk_dev.dev, *out_buf, *out_mem, 0) != VK_SUCCESS)
		return -1;
	if (medvk_dev.pfn_map_mem(medvk_dev.dev, *out_mem, 0, size, 0, (void **)out_map) != VK_SUCCESS)
		return -1;
	return 0;
}

static void medvk_free_session(struct medvk_stream *s)
{
	int i;
	uint32_t m;
	if (!medvk_dev.ready)
		return;
	medvk_dev.pfn_q_wait(medvk_dev.dec_q);
	medvk_dev.pfn_q_wait(medvk_dev.xfer_q);
	if (s->vparams) {
		medvk_dev.pfn_destroy_vparams(medvk_dev.dev, s->vparams, NULL);
		s->vparams = VK_NULL_HANDLE;
	}
	if (s->vsess) {
		medvk_dev.pfn_destroy_vsess(medvk_dev.dev, s->vsess, NULL);
		s->vsess = VK_NULL_HANDLE;
	}
	for (m = 0; m < s->vsess_mem_n; m++) {
		if (s->vsess_mem[m]) {
			medvk_dev.pfn_free_mem(medvk_dev.dev, s->vsess_mem[m], NULL);
			s->vsess_mem[m] = VK_NULL_HANDLE;
		}
	}
	s->vsess_mem_n = 0;
	if (s->dpb_view) {
		medvk_dev.pfn_destroy_view(medvk_dev.dev, s->dpb_view, NULL);
		s->dpb_view = VK_NULL_HANDLE;
	}
	if (s->dpb_img) {
		medvk_dev.pfn_destroy_img(medvk_dev.dev, s->dpb_img, NULL);
		s->dpb_img = VK_NULL_HANDLE;
	}
	if (s->dpb_mem) {
		medvk_dev.pfn_free_mem(medvk_dev.dev, s->dpb_mem, NULL);
		s->dpb_mem = VK_NULL_HANDLE;
	}
	for (i = 0; i < MEDVK_MAX_DPB_SLOTS; i++) {
		if (s->slot[i].view) {
			medvk_dev.pfn_destroy_view(medvk_dev.dev, s->slot[i].view, NULL);
			s->slot[i].view = VK_NULL_HANDLE;
		}
		if (s->slot[i].img) {
			medvk_dev.pfn_destroy_img(medvk_dev.dev, s->slot[i].img, NULL);
			s->slot[i].img = VK_NULL_HANDLE;
		}
		if (s->slot[i].mem) {
			medvk_dev.pfn_free_mem(medvk_dev.dev, s->slot[i].mem, NULL);
			s->slot[i].mem = VK_NULL_HANDLE;
		}
		s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
		s->slot[i].used = s->slot[i].ref = 0;
	}
	if (s->dst_view) {
		medvk_dev.pfn_destroy_view(medvk_dev.dev, s->dst_view, NULL);
		s->dst_view = VK_NULL_HANDLE;
	}
	if (s->dst_img) {
		medvk_dev.pfn_destroy_img(medvk_dev.dev, s->dst_img, NULL);
		s->dst_img = VK_NULL_HANDLE;
	}
	if (s->dst_mem) {
		medvk_dev.pfn_free_mem(medvk_dev.dev, s->dst_mem, NULL);
		s->dst_mem = VK_NULL_HANDLE;
	}
	if (s->bs_map) {
		medvk_dev.pfn_unmap_mem(medvk_dev.dev, s->bs_mem);
		s->bs_map = NULL;
	}
	if (s->bs_buf) {
		medvk_dev.pfn_destroy_buf(medvk_dev.dev, s->bs_buf, NULL);
		s->bs_buf = VK_NULL_HANDLE;
	}
	if (s->bs_mem) {
		medvk_dev.pfn_free_mem(medvk_dev.dev, s->bs_mem, NULL);
		s->bs_mem = VK_NULL_HANDLE;
	}
	if (s->rb_map) {
		medvk_dev.pfn_unmap_mem(medvk_dev.dev, s->rb_mem);
		s->rb_map = NULL;
	}
	if (s->rb_buf) {
		medvk_dev.pfn_destroy_buf(medvk_dev.dev, s->rb_buf, NULL);
		s->rb_buf = VK_NULL_HANDLE;
	}
	if (s->rb_mem) {
		medvk_dev.pfn_free_mem(medvk_dev.dev, s->rb_mem, NULL);
		s->rb_mem = VK_NULL_HANDLE;
	}
	s->coded_w = s->coded_h = 0;
	s->session_reset = 0;
}

static uint32_t medvk_align_up(uint32_t v, uint32_t a)
{
	return a > 1 ? ((v + a - 1u) / a) * a : v;
}

static int medvk_ensure_session(struct medvk_stream *s, uint32_t cw, uint32_t ch, uint32_t need_refs)
{
	VkVideoDecodeH264ProfileInfoKHR h264_prof;
	VkVideoProfileInfoKHR prof;
	VkVideoProfileListInfoKHR plist;
	VkVideoSessionCreateInfoKHR vsci;
	VkVideoSessionMemoryRequirementsKHR mreqs[8];
	VkBindVideoSessionMemoryInfoKHR binds[8];
	uint32_t nm = 8, m, gw, gh, aw, ah, i;
	VkImageUsageFlags dpb_usage;
	gw = medvk_dev.h264_caps.pictureAccessGranularity.width;
	gh = medvk_dev.h264_caps.pictureAccessGranularity.height;
	aw = medvk_align_up(cw, gw > 16 ? gw : 16);
	ah = medvk_align_up(ch, gh > 16 ? gh : 16);
	if (cw < medvk_dev.h264_caps.minCodedExtent.width ||
	    ch < medvk_dev.h264_caps.minCodedExtent.height ||
	    aw > medvk_dev.h264_caps.maxCodedExtent.width ||
	    ah > medvk_dev.h264_caps.maxCodedExtent.height ||
	    need_refs > s->max_active_refs ||
	    need_refs + 1u > s->dpb_slots)
		return CTIL_MEDIA_UNBUILT;
	if (s->vsess && s->coded_w == aw && s->coded_h == ah)
		return 0;
	medvk_free_session(s);
	memset(&h264_prof, 0, sizeof h264_prof);
	h264_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_PROFILE_INFO_KHR;
	h264_prof.stdProfileIdc = STD_VIDEO_H264_PROFILE_IDC_HIGH;
	h264_prof.pictureLayout = VK_VIDEO_DECODE_H264_PICTURE_LAYOUT_PROGRESSIVE_KHR;
	memset(&prof, 0, sizeof prof);
	prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
	prof.pNext = &h264_prof;
	prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_H264_BIT_KHR;
	prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
	prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	memset(&plist, 0, sizeof plist);
	plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
	plist.profileCount = 1;
	plist.pProfiles = &prof;

	memset(&vsci, 0, sizeof vsci);
	vsci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_CREATE_INFO_KHR;
	vsci.queueFamilyIndex = medvk_dev.dec_qfam;
	vsci.pVideoProfile = &prof;
	vsci.pictureFormat = medvk_dev.dst_fmt.format;
	vsci.maxCodedExtent.width = aw;
	vsci.maxCodedExtent.height = ah;
	vsci.referencePictureFormat = medvk_dev.dpb_fmt.format;
	vsci.maxDpbSlots = s->dpb_slots;
	vsci.maxActiveReferencePictures = s->max_active_refs;
	vsci.pStdHeaderVersion = &medvk_dev.h264_caps.stdHeaderVersion;
	if (medvk_dev.pfn_create_vsess(medvk_dev.dev, &vsci, NULL, &s->vsess) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(mreqs, 0, sizeof mreqs);
	for (m = 0; m < 8; m++)
		mreqs[m].sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_MEMORY_REQUIREMENTS_KHR;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, NULL);
	if (nm > 8)
		nm = 8;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, mreqs);
	for (m = 0; m < nm; m++) {
		VkMemoryAllocateInfo mai;
		int mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits,
					     VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		if (mt < 0)
			mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits, 0);
		if (mt < 0)
			return CTIL_MEDIA_INVALID;
		memset(&mai, 0, sizeof mai);
		mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
		mai.allocationSize = mreqs[m].memoryRequirements.size;
		mai.memoryTypeIndex = (uint32_t)mt;
		if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, &s->vsess_mem[m]) != VK_SUCCESS)
			return CTIL_MEDIA_INVALID;
		memset(&binds[m], 0, sizeof binds[m]);
		binds[m].sType = VK_STRUCTURE_TYPE_BIND_VIDEO_SESSION_MEMORY_INFO_KHR;
		binds[m].memoryBindIndex = mreqs[m].memoryBindIndex;
		binds[m].memory = s->vsess_mem[m];
		binds[m].memoryOffset = 0;
		binds[m].memorySize = mreqs[m].memoryRequirements.size;
	}
	s->vsess_mem_n = nm;
	if (nm > 0 && medvk_dev.pfn_bind_vsess_mem(medvk_dev.dev, s->vsess, nm, binds) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	dpb_usage = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR;
	if (medvk_dev.coincide)
		dpb_usage |= VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	if (medvk_dev.separate_refs) {
		for (i = 0; i < s->dpb_slots; i++) {
			if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.dpb_fmt, dpb_usage, &plist,
						&s->slot[i].img, &s->slot[i].mem, &s->slot[i].view) < 0)
				return CTIL_MEDIA_INVALID;
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
		}
	} else {
		if (medvk_make_nv12_img(aw, ah, s->dpb_slots, &medvk_dev.dpb_fmt, dpb_usage, &plist,
					&s->dpb_img, &s->dpb_mem, &s->dpb_view) < 0)
			return CTIL_MEDIA_INVALID;
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	if (!medvk_dev.coincide) {
		if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.dst_fmt,
					VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
					&plist, &s->dst_img, &s->dst_mem, &s->dst_view) < 0)
			return CTIL_MEDIA_INVALID;
		s->dst_layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	s->bs_cap = MEDVK_BITSTREAM_CAP;
	if (medvk_make_buf(s->bs_cap, VK_BUFFER_USAGE_VIDEO_DECODE_SRC_BIT_KHR, &plist, 0, NULL,
			   &s->bs_buf, &s->bs_mem, &s->bs_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->rb_pitch = medvk_align_up(aw, 64);
	s->rb_cap = s->rb_pitch * ah + s->rb_pitch * (ah / 2u);
	if (medvk_make_buf(s->rb_cap, VK_BUFFER_USAGE_TRANSFER_DST_BIT, NULL, 1, &s->rb_coherent,
			   &s->rb_buf, &s->rb_mem, &s->rb_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->coded_w = aw;
	s->coded_h = ah;
	s->params_dirty = 1;
	s->session_reset = 0;
	return 0;
}

static int medvk_rebuild_params(struct medvk_stream *s)
{
	StdVideoH264SequenceParameterSet std_sps[32];
	StdVideoH264ScalingLists sps_sl[32];
	StdVideoH264SequenceParameterSetVui sps_vui[32];
	StdVideoH264PictureParameterSet *std_pps;
	StdVideoH264ScalingLists *pps_sl;
	uint32_t ns = 0, np = 0, i;
	VkVideoDecodeH264SessionParametersAddInfoKHR add;
	VkVideoDecodeH264SessionParametersCreateInfoKHR h264_ci;
	VkVideoSessionParametersCreateInfoKHR ci;
	VkResult vr;
	std_pps = (StdVideoH264PictureParameterSet *)calloc(256, sizeof *std_pps);
	pps_sl = (StdVideoH264ScalingLists *)calloc(256, sizeof *pps_sl);
	if (!std_pps || !pps_sl) {
		free(std_pps);
		free(pps_sl);
		return -1;
	}
	for (i = 0; i < 32; i++) {
		if (s->sps_ok[i]) {
			medvk_fill_sps(&s->sps[i], &std_sps[ns], &sps_sl[ns], &sps_vui[ns]);
			ns++;
		}
	}
	for (i = 0; i < 256; i++) {
		if (s->pps_ok[i]) {
			medvk_fill_pps(&s->pps[i], &std_pps[np], &pps_sl[np]);
			np++;
		}
	}
	if (s->vparams) {
		medvk_dev.pfn_destroy_vparams(medvk_dev.dev, s->vparams, NULL);
		s->vparams = VK_NULL_HANDLE;
	}
	memset(&add, 0, sizeof add);
	add.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_SESSION_PARAMETERS_ADD_INFO_KHR;
	add.stdSPSCount = ns;
	add.pStdSPSs = ns ? std_sps : NULL;
	add.stdPPSCount = np;
	add.pStdPPSs = np ? std_pps : NULL;
	memset(&h264_ci, 0, sizeof h264_ci);
	h264_ci.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_SESSION_PARAMETERS_CREATE_INFO_KHR;
	h264_ci.maxStdSPSCount = ns > 0 ? ns : 1;
	h264_ci.maxStdPPSCount = np > 0 ? np : 1;
	h264_ci.pParametersAddInfo = &add;
	memset(&ci, 0, sizeof ci);
	ci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_PARAMETERS_CREATE_INFO_KHR;
	ci.pNext = &h264_ci;
	ci.videoSession = s->vsess;
	vr = medvk_dev.pfn_create_vparams(medvk_dev.dev, &ci, NULL, &s->vparams);
	free(std_pps);
	free(pps_sl);
	if (vr != VK_SUCCESS)
		return -1;
	s->params_dirty = 0;
	return 0;
}

/* ---- Readback a decoded NV12 picture into the decoupled output reorder queue ---- */

static int medvk_readback_to_slot(struct medvk_stream *s, struct medvk_out *o, int slot_idx,
				  int coincide, int sep_refs,
				  uint32_t epoch, int32_t poc, int64_t pts)
{
	struct medvk_slot *sl = &s->slot[slot_idx];
	VkImage src_img = coincide
		? (sep_refs ? sl->img : s->dpb_img)
		: s->dst_img;
	uint32_t src_layer = (coincide && !sep_refs) ? (uint32_t)slot_idx : 0u;
	VkImageLayout orig_layout = coincide ? sl->layout : s->dst_layout;
	VkCommandBufferBeginInfo bi;
	VkImageMemoryBarrier bar;
	VkBufferImageCopy regions[2];
	VkSubmitInfo si;
	uint32_t y_bytes = s->rb_pitch * s->coded_h;

	if (!o)
		return CTIL_MEDIA_INVALID;
	if (o->cap < s->rb_cap) {
		uint8_t *p = (uint8_t *)realloc(o->data, s->rb_cap);
		if (!p)
			return CTIL_MEDIA_INVALID;
		o->data = p;
		o->cap = s->rb_cap;
	}

	if (medvk_dev.pfn_reset_cb(s->xfer_cb, 0) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(&bi, 0, sizeof bi);
	bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (medvk_dev.pfn_begin_cb(s->xfer_cb, &bi) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&bar, 0, sizeof bar);
	bar.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
	bar.oldLayout = orig_layout;
	bar.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	bar.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bar.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
	bar.image = src_img;
	bar.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
	bar.subresourceRange.levelCount = 1;
	bar.subresourceRange.baseArrayLayer = src_layer;
	bar.subresourceRange.layerCount = 1;
	bar.srcAccessMask = 0;
	bar.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	medvk_dev.pfn_barrier(s->xfer_cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
			      0, 0, NULL, 0, NULL, 1, &bar);

	memset(regions, 0, sizeof regions);
	/* Plane 0: Y */
	regions[0].bufferOffset = 0;
	regions[0].bufferRowLength = s->rb_pitch;
	regions[0].bufferImageHeight = s->coded_h;
	regions[0].imageSubresource.aspectMask = VK_IMAGE_ASPECT_PLANE_0_BIT;
	regions[0].imageSubresource.baseArrayLayer = src_layer;
	regions[0].imageSubresource.layerCount = 1;
	regions[0].imageExtent.width = s->coded_w;
	regions[0].imageExtent.height = s->coded_h;
	regions[0].imageExtent.depth = 1;
	/* Plane 1: interleaved UV */
	regions[1].bufferOffset = y_bytes;
	regions[1].bufferRowLength = s->rb_pitch / 2u;
	regions[1].bufferImageHeight = s->coded_h / 2u;
	regions[1].imageSubresource.aspectMask = VK_IMAGE_ASPECT_PLANE_1_BIT;
	regions[1].imageSubresource.baseArrayLayer = src_layer;
	regions[1].imageSubresource.layerCount = 1;
	regions[1].imageExtent.width = s->coded_w / 2u;
	regions[1].imageExtent.height = s->coded_h / 2u;
	regions[1].imageExtent.depth = 1;
	medvk_dev.pfn_copy_img_to_buf(s->xfer_cb, src_img, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
				      s->rb_buf, 2, regions);

	bar.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
	bar.newLayout = orig_layout;
	bar.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
	bar.dstAccessMask = 0;
	medvk_dev.pfn_barrier(s->xfer_cb, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,
			      0, 0, NULL, 0, NULL, 1, &bar);
	if (medvk_dev.pfn_end_cb(s->xfer_cb) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->xfer_cb;
	if (medvk_dev.pfn_reset_fences(medvk_dev.dev, 1, &s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_q_submit(medvk_dev.xfer_q, 1, &si, s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_wait_fences(medvk_dev.dev, 1, &s->fence, VK_TRUE, 5000000000ULL) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (!s->rb_coherent && medvk_dev.pfn_inval_mem) {
		VkMappedMemoryRange mr;
		memset(&mr, 0, sizeof mr);
		mr.sType = VK_STRUCTURE_TYPE_MAPPED_MEMORY_RANGE;
		mr.memory = s->rb_mem;
		mr.offset = 0;
		mr.size = VK_WHOLE_SIZE;
		if (medvk_dev.pfn_inval_mem(medvk_dev.dev, 1, &mr) != VK_SUCCESS)
			return CTIL_MEDIA_INVALID;
	}

	memcpy(o->data, s->rb_map, s->rb_cap);
	o->pitch = s->rb_pitch;
	o->disp_w = s->disp_w;
	o->disp_h = s->disp_h;
	o->coded_h = s->coded_h;
	o->crop_x = s->crop_x;
	o->crop_y = s->crop_y;
	o->epoch = epoch;
	o->poc = poc;
	o->pts = pts;
	o->range = CTIL_MEDIA_RANGE_UNKNOWN;
	o->matrix = CTIL_MEDIA_MATRIX_UNKNOWN;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_H265) {
		const struct med_hevc_slot *hsl = &s->hevc.slots[slot_idx];
		o->range = hsl->range == 2 ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		o->matrix = hsl->matrix == 2 ? CTIL_MEDIA_MATRIX_BT709
			  : hsl->matrix == 1 ? CTIL_MEDIA_MATRIX_BT601
			  : hsl->matrix == 3 ? CTIL_MEDIA_MATRIX_BT2020 : CTIL_MEDIA_MATRIX_UNKNOWN;
	} else
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_AV1) {
		uint32_t mc = s->av1.sh.cc_matrix_coefficients;
		o->range = s->av1.sh.cc_color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		if (mc == 1u)
			o->matrix = CTIL_MEDIA_MATRIX_BT709;
		else if (mc == 5u || mc == 6u)
			o->matrix = CTIL_MEDIA_MATRIX_BT601;
		else if (mc == 9u || mc == 10u)
			o->matrix = CTIL_MEDIA_MATRIX_BT2020;
	} else
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_VP9) {
		const struct med_vp9_slot *vsl = &s->vp9.slot[slot_idx];
		o->range = vsl->color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		o->matrix = vsl->color_space == 2 ? CTIL_MEDIA_MATRIX_BT709
			  : vsl->color_space == 5 ? CTIL_MEDIA_MATRIX_BT2020
			  : vsl->color_space == 7 ? CTIL_MEDIA_MATRIX_RGB
			  : CTIL_MEDIA_MATRIX_BT601;
	} else
#endif
	if (s->as && s->as->vui_parameters_present_flag && s->as->video_signal_type_present_flag) {
		o->range = s->as->video_full_range_flag ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
		if (s->as->colour_description_present_flag)
			o->matrix = s->as->matrix_coefficients == 1 ? CTIL_MEDIA_MATRIX_BT709
				  : s->as->matrix_coefficients == 9 ? CTIL_MEDIA_MATRIX_BT2020
				  : CTIL_MEDIA_MATRIX_BT601;
	}
	o->used = 1;
	return 0;
}

static int medvk_readback_to_outq(struct medvk_stream *s, int slot_idx,
				  uint32_t epoch, int32_t poc, int64_t pts)
{
	int coincide = medvk_dev.coincide;
	int sep_refs = medvk_dev.separate_refs;
	int i;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_H265) {
		coincide = medvk_dev.h265_coincide;
		sep_refs = medvk_dev.h265_separate_refs;
	}
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_AV1) {
		coincide = medvk_dev.av1_coincide;
		sep_refs = medvk_dev.av1_separate_refs;
	}
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_VP9) {
		coincide = medvk_dev.vp9_coincide;
		sep_refs = medvk_dev.vp9_separate_refs;
	}
#endif
	for (i = 0; i < MEDVK_OUT_SLOTS; i++) {
		if (!s->outq[i].used)
			return medvk_readback_to_slot(s, &s->outq[i], slot_idx, coincide, sep_refs,
						      epoch, poc, pts);
	}
	return CTIL_MEDIA_INVALID;
}

static int medvk_emit_next_out(uint32_t h, struct medvk_stream *s)
{
	struct ctil_media_state *st = &CTIL_N(media);
	int oi = medvk_next_out(s);
	struct medvk_out tmp;
	uint32_t y_bytes;
	if (oi < 0)
		return 0;
	/* Swap chosen output slot into s->last_out so planes stay valid until next decode/flush/close */
	tmp = s->last_out;
	s->last_out = s->outq[oi];
	s->outq[oi] = tmp;
	s->outq[oi].used = 0;

	y_bytes = s->last_out.pitch * s->last_out.coded_h;
	st->layout[h] = CTIL_ML_NV12;
	st->color[h] = 2; /* MEDIA-COLOR-YCBCR */
	st->components[h] = 3;
	st->width[h] = s->last_out.disp_w;
	st->height[h] = s->last_out.disp_h;
	st->plane[0][h] = s->last_out.data + (size_t)s->last_out.crop_y * s->last_out.pitch + s->last_out.crop_x;
	st->pitch[0][h] = (int32_t)s->last_out.pitch;
	st->plane[1][h] = s->last_out.data + y_bytes +
			  (size_t)(s->last_out.crop_y / 2u) * s->last_out.pitch + (s->last_out.crop_x & ~1u);
	st->pitch[1][h] = (int32_t)s->last_out.pitch;
	st->pts[h] = s->last_out.pts;
	if (s->last_out.range != CTIL_MEDIA_RANGE_UNKNOWN)
		st->range[h] = s->last_out.range;
	if (s->last_out.matrix != CTIL_MEDIA_MATRIX_UNKNOWN)
		st->matrix[h] = s->last_out.matrix;
	ctil_media_count(h, CTIL_MEDIA_COPY_DETILE, (uint64_t)s->last_out.disp_w * s->last_out.disp_h * 3u / 2u);
	return 1;
}

/* ---- Submit current H.264 picture to VK_KHR_video_decode_h264 ---- */

static int medvk_submit_pic(struct medvk_stream *s)
{
	struct medvk_slot *cur = &s->slot[s->cur];
	const struct mfmt_h264_slice_header *sh = &s->cur_sh;
	StdVideoDecodeH264PictureInfo std_pic;
	StdVideoDecodeH264ReferenceInfo setup_ref;
	StdVideoDecodeH264ReferenceInfo ref_infos[16];
	VkVideoDecodeH264DpbSlotInfoKHR setup_dpb;
	VkVideoDecodeH264DpbSlotInfoKHR ref_dpbs[16];
	VkVideoPictureResourceInfoKHR setup_res;
	VkVideoPictureResourceInfoKHR ref_res[16];
	VkVideoReferenceSlotInfoKHR setup_slot;
	VkVideoReferenceSlotInfoKHR ref_slots[17];
	VkVideoDecodeH264PictureInfoKHR h264_pic;
	VkVideoBeginCodingInfoKHR begin_info;
	VkVideoDecodeInfoKHR dec_info;
	VkVideoEndCodingInfoKHR end_info;
	VkCommandBufferBeginInfo cbi;
	VkImageMemoryBarrier bars[MEDVK_MAX_DPB_SLOTS + 1];
	uint32_t nbar = 0, nref = 0, nslot_begin = 0, bs_range, i;
	int mmco5;
	VkSubmitInfo si;

	if (!s->pic_open || s->slice_count == 0)
		return 0;
	s->pic_open = 0;

	/* Fill StdVideoDecodeH264PictureInfo (always recorded for headless media_vkvideo_cs) */
	memset(&std_pic, 0, sizeof std_pic);
	std_pic.flags.is_intra = s->cur_is_intra ? 1u : 0u;
	std_pic.flags.IdrPicFlag = sh->idr ? 1u : 0u;
	std_pic.flags.is_reference = s->cur_nal_ref_idc ? 1u : 0u;
	std_pic.seq_parameter_set_id = (uint8_t)s->as->seq_parameter_set_id;
	std_pic.pic_parameter_set_id = (uint8_t)s->ap->pic_parameter_set_id;
	std_pic.frame_num = (uint16_t)sh->frame_num;
	std_pic.idr_pic_id = (uint16_t)sh->idr_pic_id;
	std_pic.PicOrderCnt[0] = cur->top;
	std_pic.PicOrderCnt[1] = cur->bottom;
	s->last_std_pic = std_pic;
	s->last_slice_count = s->slice_count;

	/* Collect active reference slots BEFORE marking current picture */
	memset(ref_infos, 0, sizeof ref_infos);
	memset(ref_dpbs, 0, sizeof ref_dpbs);
	memset(ref_res, 0, sizeof ref_res);
	memset(ref_slots, 0, sizeof ref_slots);
	for (i = 0; i < s->dpb_slots && nref < s->max_active_refs; i++) {
		if ((int)i == s->cur || !s->slot[i].ref)
			continue;
		ref_infos[nref].flags.top_field_flag = 0;
		ref_infos[nref].flags.bottom_field_flag = 0;
		ref_infos[nref].flags.used_for_long_term_reference = (s->slot[i].ref == 2) ? 1u : 0u;
		ref_infos[nref].FrameNum = (uint16_t)(s->slot[i].ref == 2 ? s->slot[i].lt_idx : s->slot[i].frame_num);
		ref_infos[nref].PicOrderCnt[0] = s->slot[i].top;
		ref_infos[nref].PicOrderCnt[1] = s->slot[i].bottom;

		ref_dpbs[nref].sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_DPB_SLOT_INFO_KHR;
		ref_dpbs[nref].pStdReferenceInfo = &ref_infos[nref];

		ref_res[nref].sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
		ref_res[nref].codedExtent.width = s->coded_w;
		ref_res[nref].codedExtent.height = s->coded_h;
		ref_res[nref].baseArrayLayer = medvk_dev.separate_refs ? 0u : i;
		ref_res[nref].imageViewBinding = medvk_dev.separate_refs ? s->slot[i].view : s->dpb_view;

		ref_slots[nref].sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
		ref_slots[nref].pNext = &ref_dpbs[nref];
		ref_slots[nref].slotIndex = (int32_t)i;
		ref_slots[nref].pPictureResource = &ref_res[nref];
		nref++;
	}
	s->last_ref_count = nref;

	if (!medvk_dev.ready)
		goto mark_dpb;

	if (s->params_dirty && medvk_rebuild_params(s) < 0)
		return CTIL_MEDIA_INVALID;

	/* Setup slot for current decoded picture */
	memset(&setup_ref, 0, sizeof setup_ref);
	setup_ref.flags.used_for_long_term_reference = (sh->idr && sh->drpm_long_term_reference_flag) ? 1u : 0u;
	setup_ref.FrameNum = (uint16_t)sh->frame_num;
	setup_ref.PicOrderCnt[0] = cur->top;
	setup_ref.PicOrderCnt[1] = cur->bottom;

	memset(&setup_dpb, 0, sizeof setup_dpb);
	setup_dpb.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_DPB_SLOT_INFO_KHR;
	setup_dpb.pStdReferenceInfo = &setup_ref;

	memset(&setup_res, 0, sizeof setup_res);
	setup_res.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	setup_res.codedExtent.width = s->coded_w;
	setup_res.codedExtent.height = s->coded_h;
	setup_res.baseArrayLayer = medvk_dev.separate_refs ? 0u : (uint32_t)s->cur;
	setup_res.imageViewBinding = medvk_dev.separate_refs ? cur->view : s->dpb_view;

	memset(&setup_slot, 0, sizeof setup_slot);
	setup_slot.sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
	setup_slot.pNext = &setup_dpb;
	setup_slot.slotIndex = s->cur;
	setup_slot.pPictureResource = &setup_res;

	/* Begin coding slot list: active refs + current setup slot with slotIndex = -1 on first use */
	nslot_begin = nref;
	ref_slots[nslot_begin] = setup_slot;
	ref_slots[nslot_begin].slotIndex = -1;
	nslot_begin++;

	bs_range = medvk_align_up(s->bs_used, (uint32_t)medvk_dev.h264_caps.minBitstreamBufferSizeAlignment);
	if (bs_range > s->bs_cap)
		return CTIL_MEDIA_INVALID;
	if (bs_range > s->bs_used)
		memset(s->bs_map + s->bs_used, 0, bs_range - s->bs_used);

	if (medvk_dev.pfn_reset_cb(s->dec_cb, 0) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (medvk_dev.pfn_begin_cb(s->dec_cb, &cbi) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	/* Transition any UNDEFINED slot/dst images to VIDEO_DECODE_DPB/DST */
	if (cur->layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = medvk_dev.separate_refs ? cur->img : s->dpb_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.baseArrayLayer = medvk_dev.separate_refs ? 0u : (uint32_t)s->cur;
		bars[nbar].subresourceRange.layerCount = 1;
		cur->layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		nbar++;
	}
	if (!medvk_dev.coincide && s->dst_layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = s->dst_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.layerCount = 1;
		s->dst_layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		nbar++;
	}
	if (nbar > 0) {
		medvk_dev.pfn_barrier(s->dec_cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
				      VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0, 0, NULL, 0, NULL, nbar, bars);
	}

	memset(&begin_info, 0, sizeof begin_info);
	begin_info.sType = VK_STRUCTURE_TYPE_VIDEO_BEGIN_CODING_INFO_KHR;
	begin_info.videoSession = s->vsess;
	begin_info.videoSessionParameters = s->vparams;
	begin_info.referenceSlotCount = nslot_begin;
	begin_info.pReferenceSlots = ref_slots;
	medvk_dev.pfn_begin_vid(s->dec_cb, &begin_info);

	if (!s->session_reset) {
		VkVideoCodingControlInfoKHR ctrl;
		memset(&ctrl, 0, sizeof ctrl);
		ctrl.sType = VK_STRUCTURE_TYPE_VIDEO_CODING_CONTROL_INFO_KHR;
		ctrl.flags = VK_VIDEO_CODING_CONTROL_RESET_BIT_KHR;
		medvk_dev.pfn_ctrl_vid(s->dec_cb, &ctrl);
		s->session_reset = 1;
	}

	memset(&h264_pic, 0, sizeof h264_pic);
	h264_pic.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_PICTURE_INFO_KHR;
	h264_pic.pStdPictureInfo = &std_pic;
	h264_pic.sliceCount = s->slice_count;
	h264_pic.pSliceOffsets = s->slice_offsets;

	memset(&dec_info, 0, sizeof dec_info);
	dec_info.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_INFO_KHR;
	dec_info.pNext = &h264_pic;
	dec_info.srcBuffer = s->bs_buf;
	dec_info.srcBufferOffset = 0;
	dec_info.srcBufferRange = bs_range;
	dec_info.dstPictureResource.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	dec_info.dstPictureResource.codedExtent.width = s->coded_w;
	dec_info.dstPictureResource.codedExtent.height = s->coded_h;
	dec_info.dstPictureResource.baseArrayLayer = medvk_dev.coincide ? setup_res.baseArrayLayer : 0u;
	dec_info.dstPictureResource.imageViewBinding = medvk_dev.coincide ? setup_res.imageViewBinding : s->dst_view;
	dec_info.pSetupReferenceSlot = &setup_slot;
	dec_info.referenceSlotCount = nref;
	dec_info.pReferenceSlots = nref ? ref_slots : NULL;
	medvk_dev.pfn_decode_vid(s->dec_cb, &dec_info);

	memset(&end_info, 0, sizeof end_info);
	end_info.sType = VK_STRUCTURE_TYPE_VIDEO_END_CODING_INFO_KHR;
	medvk_dev.pfn_end_vid(s->dec_cb, &end_info);
	if (medvk_dev.pfn_end_cb(s->dec_cb) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->dec_cb;
	if (medvk_dev.pfn_reset_fences(medvk_dev.dev, 1, &s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_q_submit(medvk_dev.dec_q, 1, &si, s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_wait_fences(medvk_dev.dev, 1, &s->fence, VK_TRUE, 5000000000ULL) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

mark_dpb:
	cur->used = 1;
	mmco5 = 0;
	if (s->cur_nal_ref_idc)
		mmco5 = medvk_mark(s, sh);
	s->prev_frame_num = mmco5 ? 0 : sh->frame_num;
	if (mmco5) {
		s->prev_msb = s->prev_lsb = 0;
		s->prev_fn_offset = 0;
		s->epoch++;
		cur->top -= cur->poc;
		cur->bottom -= cur->poc;
		cur->poc = 0;
		s->cur_epoch = s->epoch;
	}
	if (medvk_dev.ready) {
		int rb = medvk_readback_to_outq(s, s->cur, s->cur_epoch, cur->poc, cur->pts);
		if (rb < 0)
			return rb;
	}
	return 0;
}

/* ---- Parse Annex B access unit (NALs -> SPS/PPS/slices) ---- */

static void medvk_bits_init(struct mfmt_bits *b, const uint8_t *p, uint32_t bytes)
{
	memset(b, 0, sizeof *b);
	b->p = p;
	b->bits = bytes * 8u;
}

static int medvk_parse_slice(uint32_t h, struct medvk_stream *s, const uint8_t *nal, uint32_t len,
			     uint32_t type, uint32_t ref_idc)
{
	struct mfmt_bits b;
	struct mfmt_h264_slice_header sh;
	uint32_t rn, pps_id, cw, ch;
	const struct mfmt_h264_pps *pps;
	const struct mfmt_h264_sps *sps;
	int given = 0;
	uint32_t hdr_n = len > 1 ? (len - 1u > 512u ? 512u : len - 1u) : 0u;
	rn = mfmt_h264_nal_unit_unescape(nal + 1, hdr_n, s->rbsp);
	/* First peek pic_parameter_set_id (after first_mb_in_slice and slice_type) */
	medvk_bits_init(&b, s->rbsp, rn > sizeof s->rbsp ? (uint32_t)sizeof s->rbsp : rn);
	(void)mfmt_ue(&b);
	(void)mfmt_ue(&b);
	pps_id = mfmt_ue(&b);
	if (pps_id >= 256 || !s->pps_ok[pps_id])
		return CTIL_MEDIA_INVALID;
	pps = &s->pps[pps_id];
	if (pps->seq_parameter_set_id >= 32 || !s->sps_ok[pps->seq_parameter_set_id])
		return CTIL_MEDIA_INVALID;
	sps = &s->sps[pps->seq_parameter_set_id];
	if (!sps->frame_mbs_only_flag || sps->chroma_format_idc != 1 ||
	    sps->bit_depth_luma_minus8 || sps->bit_depth_chroma_minus8 ||
	    pps->num_slice_groups_minus1)
		return CTIL_MEDIA_INVALID;
	medvk_bits_init(&b, s->rbsp, rn > sizeof s->rbsp ? (uint32_t)sizeof s->rbsp : rn);
	memset(&sh, 0, sizeof sh);
	if (mfmt_h264_slice_header(&b, (int64_t)type, (int64_t)ref_idc, (int64_t)sps->chroma_format_idc,
				   (int64_t)sps->separate_colour_plane_flag, (int64_t)sps->log2_max_frame_num_minus4,
				   (int64_t)sps->frame_mbs_only_flag, (int64_t)sps->pic_order_cnt_type,
				   (int64_t)sps->log2_max_pic_order_cnt_lsb_minus4,
				   (int64_t)sps->delta_pic_order_always_zero_flag,
				   (int64_t)pps->bottom_field_pic_order_in_frame_present_flag,
				   (int64_t)pps->redundant_pic_cnt_present_flag, (int64_t)pps->weighted_pred_flag,
				   (int64_t)pps->weighted_bipred_idc, (int64_t)pps->entropy_coding_mode_flag,
				   (int64_t)pps->deblocking_filter_control_present_flag,
				   (int64_t)pps->num_ref_idx_l0_default_active_minus1,
				   (int64_t)pps->num_ref_idx_l1_default_active_minus1,
				   (int64_t)pps->num_slice_groups_minus1, (int64_t)pps->slice_group_map_type,
				   &sh) < 0)
		return CTIL_MEDIA_INVALID;
	if (sh.field_pic_flag || sh.kind >= 3)
		return CTIL_MEDIA_INVALID;

	/* New picture boundary? */
	if (s->pic_open &&
	    (sh.first_mb_in_slice == 0 || sh.frame_num != s->cur_sh.frame_num ||
	     sh.pic_parameter_set_id != s->cur_sh.pic_parameter_set_id ||
	     sh.idr != s->cur_sh.idr || (sh.idr && sh.idr_pic_id != s->cur_sh.idr_pic_id))) {
		int r = medvk_submit_pic(s);
		if (r < 0)
			return r;
	}

	if (!s->pic_open) {
		int slot = -1;
		uint32_t i;
		s->as = sps;
		s->ap = pps;
		medvk_fill_sps(sps, &s->last_std_sps, NULL, NULL);
		medvk_fill_pps(pps, &s->last_std_pps, NULL);
		cw = (sps->pic_width_in_mbs_minus1 + 1u) * 16u;
		ch = (sps->pic_height_in_map_units_minus1 + 1u) * 16u;
		s->disp_w = (uint32_t)sps->width;
		s->disp_h = (uint32_t)sps->height;
		s->crop_x = sps->frame_cropping_flag ? sps->frame_crop_left_offset * 2u : 0u;
		s->crop_y = sps->frame_cropping_flag ? sps->frame_crop_top_offset * 2u : 0u;
		if (medvk_dev.ready) {
			int er = medvk_ensure_session(s, cw, ch, sps->max_num_ref_frames);
			if (er < 0)
				return er;
		}
		if (sh.idr)
			s->epoch++;
		/* Find a free DPB slot (DPB slots only hold active references; output queue is decoupled) */
		for (i = 0; i < s->dpb_slots; i++) {
			if (!s->slot[i].ref) {
				slot = (int)i;
				break;
			}
		}
		if (slot < 0)
			return CTIL_MEDIA_INVALID;
		s->cur = slot;
		s->cur_epoch = s->epoch;
		s->slot[slot].frame_num = sh.frame_num;
		s->slot[slot].pts = (int64_t)CTIL_N(media).packets[h];
		medvk_poc(s, &sh, ref_idc, &s->slot[slot]);
		s->cur_sh = sh;
		s->cur_nal_ref_idc = ref_idc;
		s->cur_is_intra = 1;
		s->slice_count = 0;
		s->bs_used = 0;
		s->pic_open = 1;
	}
	if (sh.kind != 2)
		s->cur_is_intra = 0;

	/* Append slice NAL with 3-byte Annex B start code into bitstream buffer */
	if (s->slice_count >= MEDVK_MAX_SLICES)
		return CTIL_MEDIA_INVALID;
	s->slice_offsets[s->slice_count++] = s->bs_used;
	if (medvk_dev.ready) {
		if (s->bs_used + 3u + len > s->bs_cap)
			return CTIL_MEDIA_INVALID;
		s->bs_map[s->bs_used + 0] = 0x00;
		s->bs_map[s->bs_used + 1] = 0x00;
		s->bs_map[s->bs_used + 2] = 0x01;
		memcpy(s->bs_map + s->bs_used + 3u, nal, len);
	}
	s->bs_used += 3u + len;
	(void)given;
	return 0;
}

#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME

/* ---- H.265 (HEVC Main) Vulkan Video support (Slice 2) ---- */

static StdVideoH265LevelIdc medvk_hevc_level_idc(uint32_t lvl)
{
	switch (lvl) {
	case 30:  return STD_VIDEO_H265_LEVEL_IDC_1_0;
	case 60:  return STD_VIDEO_H265_LEVEL_IDC_2_0;
	case 63:  return STD_VIDEO_H265_LEVEL_IDC_2_1;
	case 90:  return STD_VIDEO_H265_LEVEL_IDC_3_0;
	case 93:  return STD_VIDEO_H265_LEVEL_IDC_3_1;
	case 120: return STD_VIDEO_H265_LEVEL_IDC_4_0;
	case 123: return STD_VIDEO_H265_LEVEL_IDC_4_1;
	case 150: return STD_VIDEO_H265_LEVEL_IDC_5_0;
	case 153: return STD_VIDEO_H265_LEVEL_IDC_5_1;
	case 156: return STD_VIDEO_H265_LEVEL_IDC_5_2;
	case 180: return STD_VIDEO_H265_LEVEL_IDC_6_0;
	case 183: return STD_VIDEO_H265_LEVEL_IDC_6_1;
	case 186: return STD_VIDEO_H265_LEVEL_IDC_6_2;
	default:  return STD_VIDEO_H265_LEVEL_IDC_4_1;
	}
}

static void medvk_hevc_fill_scaling(const struct med_hevc_dxva_qmatrix *qm, StdVideoH265ScalingLists *sl)
{
	memset(sl, 0, sizeof *sl);
	memcpy(sl->ScalingList4x4, qm->ucScalingLists0, sizeof sl->ScalingList4x4);
	memcpy(sl->ScalingList8x8, qm->ucScalingLists1, sizeof sl->ScalingList8x8);
	memcpy(sl->ScalingList16x16, qm->ucScalingLists2, sizeof sl->ScalingList16x16);
	memcpy(sl->ScalingList32x32, qm->ucScalingLists3, sizeof sl->ScalingList32x32);
	memcpy(sl->ScalingListDCCoef16x16, qm->ucScalingListDCCoefSizeID2, sizeof sl->ScalingListDCCoef16x16);
	memcpy(sl->ScalingListDCCoef32x32, qm->ucScalingListDCCoefSizeID3, sizeof sl->ScalingListDCCoef32x32);
}

static void medvk_hevc_fill_vps(const struct mfmt_h265_vps *in, StdVideoH265VideoParameterSet *out,
				StdVideoH265DecPicBufMgr *dpbm, StdVideoH265ProfileTierLevel *ptl)
{
	int i;
	memset(out, 0, sizeof *out);
	memset(dpbm, 0, sizeof *dpbm);
	memset(ptl, 0, sizeof *ptl);

	ptl->flags.general_tier_flag = in->ptl_general_tier_flag ? 1u : 0u;
	ptl->flags.general_progressive_source_flag = in->ptl_general_progressive_source_flag ? 1u : 0u;
	ptl->flags.general_interlaced_source_flag = in->ptl_general_interlaced_source_flag ? 1u : 0u;
	ptl->flags.general_non_packed_constraint_flag = in->ptl_general_non_packed_constraint_flag ? 1u : 0u;
	ptl->flags.general_frame_only_constraint_flag = in->ptl_general_frame_only_constraint_flag ? 1u : 0u;
	ptl->general_profile_idc = STD_VIDEO_H265_PROFILE_IDC_MAIN;
	ptl->general_level_idc = medvk_hevc_level_idc(in->ptl_general_level_idc);

	for (i = 0; i < 7; i++) {
		dpbm->max_dec_pic_buffering_minus1[i] = (uint8_t)in->vps_max_dec_pic_buffering_minus1[i];
		dpbm->max_num_reorder_pics[i] = (uint8_t)in->vps_max_num_reorder_pics[i];
		dpbm->max_latency_increase_plus1[i] = in->vps_max_latency_increase_plus1[i];
	}

	out->flags.vps_temporal_id_nesting_flag = in->vps_temporal_id_nesting_flag ? 1u : 0u;
	out->flags.vps_sub_layer_ordering_info_present_flag = in->vps_sub_layer_ordering_info_present_flag ? 1u : 0u;
	out->flags.vps_timing_info_present_flag = in->vps_timing_info_present_flag ? 1u : 0u;
	out->flags.vps_poc_proportional_to_timing_flag = in->vps_poc_proportional_to_timing_flag ? 1u : 0u;
	out->vps_video_parameter_set_id = (uint8_t)in->vps_video_parameter_set_id;
	out->vps_max_sub_layers_minus1 = (uint8_t)in->vps_max_sub_layers_minus1;
	out->vps_num_units_in_tick = in->vps_num_units_in_tick;
	out->vps_time_scale = in->vps_time_scale;
	out->vps_num_ticks_poc_diff_one_minus1 = in->vps_num_ticks_poc_diff_one_minus1;
	out->pDecPicBufMgr = dpbm;
	out->pProfileTierLevel = ptl;
}

static void medvk_hevc_fill_sps(const struct mfmt_h265_sps *in, StdVideoH265SequenceParameterSet *out,
				StdVideoH265DecPicBufMgr *dpbm, StdVideoH265ProfileTierLevel *ptl,
				StdVideoH265ScalingLists *sl, StdVideoH265ShortTermRefPicSet st_rps[64],
				StdVideoH265LongTermRefPicsSps *lt_sps)
{
	uint32_t i, j;
	memset(out, 0, sizeof *out);
	memset(dpbm, 0, sizeof *dpbm);
	memset(ptl, 0, sizeof *ptl);
	memset(st_rps, 0, 64 * sizeof st_rps[0]);
	memset(lt_sps, 0, sizeof *lt_sps);

	ptl->flags.general_tier_flag = in->ptl_general_tier_flag ? 1u : 0u;
	ptl->flags.general_progressive_source_flag = in->ptl_general_progressive_source_flag ? 1u : 0u;
	ptl->flags.general_interlaced_source_flag = in->ptl_general_interlaced_source_flag ? 1u : 0u;
	ptl->flags.general_non_packed_constraint_flag = in->ptl_general_non_packed_constraint_flag ? 1u : 0u;
	ptl->flags.general_frame_only_constraint_flag = in->ptl_general_frame_only_constraint_flag ? 1u : 0u;
	ptl->general_profile_idc = STD_VIDEO_H265_PROFILE_IDC_MAIN;
	ptl->general_level_idc = medvk_hevc_level_idc(in->ptl_general_level_idc);

	for (i = 0; i < 7u; i++) {
		dpbm->max_dec_pic_buffering_minus1[i] = (uint8_t)in->sps_max_dec_pic_buffering_minus1[i];
		dpbm->max_num_reorder_pics[i] = (uint8_t)in->sps_max_num_reorder_pics[i];
		dpbm->max_latency_increase_plus1[i] = in->sps_max_latency_increase_plus1[i];
	}

	for (i = 0; i < in->num_short_term_ref_pic_sets && i < 64u; i++) {
		st_rps[i].flags.inter_ref_pic_set_prediction_flag = in->st_rps_inter_pred[i] ? 1u : 0u;
		st_rps[i].flags.delta_rps_sign = in->st_rps_delta_rps_sign[i] ? 1u : 0u;
		st_rps[i].abs_delta_rps_minus1 = (uint16_t)in->st_rps_abs_delta_rps_minus1[i];
		if (in->st_rps_inter_pred[i]) {
			uint16_t ubc = 0, ud = 0;
			for (j = 0; j < 16u; j++) {
				if (in->st_rps_used_by_curr[i][j])
					ubc |= (uint16_t)(1u << j);
				if (in->st_rps_used_by_curr[i][j] || in->st_rps_use_delta[i][j])
					ud |= (uint16_t)(1u << j);
			}
			st_rps[i].used_by_curr_pic_flag = ubc;
			st_rps[i].use_delta_flag = ud;
		} else {
			uint16_t s0_u = 0, s1_u = 0;
			st_rps[i].num_negative_pics = (uint8_t)in->st_rps_num_neg[i];
			st_rps[i].num_positive_pics = (uint8_t)in->st_rps_num_pos[i];
			for (j = 0; j < in->st_rps_num_neg[i] && j < 16u; j++) {
				st_rps[i].delta_poc_s0_minus1[j] = (uint16_t)in->st_rps_delta_poc_s0_minus1[i][j];
				if (in->st_rps_used_s0[i][j])
					s0_u |= (uint16_t)(1u << j);
			}
			for (j = 0; j < in->st_rps_num_pos[i] && j < 16u; j++) {
				st_rps[i].delta_poc_s1_minus1[j] = (uint16_t)in->st_rps_delta_poc_s1_minus1[i][j];
				if (in->st_rps_used_s1[i][j])
					s1_u |= (uint16_t)(1u << j);
			}
			st_rps[i].used_by_curr_pic_s0_flag = s0_u;
			st_rps[i].used_by_curr_pic_s1_flag = s1_u;
		}
	}

	for (i = 0; i < in->num_long_term_ref_pics_sps && i < 32u; i++) {
		lt_sps->lt_ref_pic_poc_lsb_sps[i] = in->lt_ref_pic_poc_lsb_sps[i];
		if (in->used_by_curr_pic_lt_sps_flag[i])
			lt_sps->used_by_curr_pic_lt_sps_flag |= (1u << i);
	}

	out->flags.sps_temporal_id_nesting_flag = in->sps_temporal_id_nesting_flag ? 1u : 0u;
	out->flags.separate_colour_plane_flag = in->separate_colour_plane_flag ? 1u : 0u;
	out->flags.conformance_window_flag = in->conformance_window_flag ? 1u : 0u;
	out->flags.sps_sub_layer_ordering_info_present_flag = in->sps_sub_layer_ordering_info_present_flag ? 1u : 0u;
	out->flags.scaling_list_enabled_flag = in->scaling_list_enabled_flag ? 1u : 0u;
	out->flags.sps_scaling_list_data_present_flag = in->sps_scaling_list_data_present_flag ? 1u : 0u;
	out->flags.amp_enabled_flag = in->amp_enabled_flag ? 1u : 0u;
	out->flags.sample_adaptive_offset_enabled_flag = in->sample_adaptive_offset_enabled_flag ? 1u : 0u;
	out->flags.pcm_enabled_flag = in->pcm_enabled_flag ? 1u : 0u;
	out->flags.pcm_loop_filter_disabled_flag = in->pcm_loop_filter_disabled_flag ? 1u : 0u;
	out->flags.long_term_ref_pics_present_flag = in->long_term_ref_pics_present_flag ? 1u : 0u;
	out->flags.sps_temporal_mvp_enabled_flag = in->sps_temporal_mvp_enabled_flag ? 1u : 0u;
	out->flags.strong_intra_smoothing_enabled_flag = in->strong_intra_smoothing_enabled_flag ? 1u : 0u;

	out->chroma_format_idc = STD_VIDEO_H265_CHROMA_FORMAT_IDC_420;
	out->pic_width_in_luma_samples = in->pic_width_in_luma_samples;
	out->pic_height_in_luma_samples = in->pic_height_in_luma_samples;
	out->sps_video_parameter_set_id = (uint8_t)in->sps_video_parameter_set_id;
	out->sps_max_sub_layers_minus1 = (uint8_t)in->sps_max_sub_layers_minus1;
	out->sps_seq_parameter_set_id = (uint8_t)in->sps_seq_parameter_set_id;
	out->bit_depth_luma_minus8 = (uint8_t)in->bit_depth_luma_minus8;
	out->bit_depth_chroma_minus8 = (uint8_t)in->bit_depth_chroma_minus8;
	out->log2_max_pic_order_cnt_lsb_minus4 = (uint8_t)in->log2_max_pic_order_cnt_lsb_minus4;
	out->log2_min_luma_coding_block_size_minus3 = (uint8_t)in->log2_min_luma_coding_block_size_minus3;
	out->log2_diff_max_min_luma_coding_block_size = (uint8_t)in->log2_diff_max_min_luma_coding_block_size;
	out->log2_min_luma_transform_block_size_minus2 = (uint8_t)in->log2_min_luma_transform_block_size_minus2;
	out->log2_diff_max_min_luma_transform_block_size = (uint8_t)in->log2_diff_max_min_luma_transform_block_size;
	out->max_transform_hierarchy_depth_inter = (uint8_t)in->max_transform_hierarchy_depth_inter;
	out->max_transform_hierarchy_depth_intra = (uint8_t)in->max_transform_hierarchy_depth_intra;
	out->num_short_term_ref_pic_sets = (uint8_t)in->num_short_term_ref_pic_sets;
	out->num_long_term_ref_pics_sps = (uint8_t)in->num_long_term_ref_pics_sps;
	out->pcm_sample_bit_depth_luma_minus1 = (uint8_t)in->pcm_sample_bit_depth_luma_minus1;
	out->pcm_sample_bit_depth_chroma_minus1 = (uint8_t)in->pcm_sample_bit_depth_chroma_minus1;
	out->log2_min_pcm_luma_coding_block_size_minus3 = (uint8_t)in->log2_min_pcm_luma_coding_block_size_minus3;
	out->log2_diff_max_min_pcm_luma_coding_block_size = (uint8_t)in->log2_diff_max_min_pcm_luma_coding_block_size;
	out->conf_win_left_offset = in->conf_win_left_offset;
	out->conf_win_right_offset = in->conf_win_right_offset;
	out->conf_win_top_offset = in->conf_win_top_offset;
	out->conf_win_bottom_offset = in->conf_win_bottom_offset;
	out->pProfileTierLevel = ptl;
	out->pDecPicBufMgr = dpbm;
	if (in->scaling_list_enabled_flag && in->sps_scaling_list_data_present_flag) {
		struct med_hevc_dxva_qmatrix qm;
		med_hevc_apply_sl_data(in->sl_pred_mode_flag, in->sl_pred_matrix_id_delta,
				       in->sl_dc_coef_minus8, in->sl_scaling_list, &qm);
		medvk_hevc_fill_scaling(&qm, sl);
		out->pScalingLists = sl;
	}
	if (in->num_short_term_ref_pic_sets > 0u)
		out->pShortTermRefPicSet = st_rps;
	if (in->long_term_ref_pics_present_flag && in->num_long_term_ref_pics_sps > 0u)
		out->pLongTermRefPicsSps = lt_sps;
}

static void medvk_hevc_fill_pps(const struct mfmt_h265_pps *in, uint8_t vps_id,
				StdVideoH265PictureParameterSet *out, StdVideoH265ScalingLists *sl)
{
	int i;
	memset(out, 0, sizeof *out);
	out->flags.dependent_slice_segments_enabled_flag = in->dependent_slice_segments_enabled_flag ? 1u : 0u;
	out->flags.output_flag_present_flag = in->output_flag_present_flag ? 1u : 0u;
	out->flags.sign_data_hiding_enabled_flag = in->sign_data_hiding_enabled_flag ? 1u : 0u;
	out->flags.cabac_init_present_flag = in->cabac_init_present_flag ? 1u : 0u;
	out->flags.constrained_intra_pred_flag = in->constrained_intra_pred_flag ? 1u : 0u;
	out->flags.transform_skip_enabled_flag = in->transform_skip_enabled_flag ? 1u : 0u;
	out->flags.cu_qp_delta_enabled_flag = in->cu_qp_delta_enabled_flag ? 1u : 0u;
	out->flags.pps_slice_chroma_qp_offsets_present_flag = in->pps_slice_chroma_qp_offsets_present_flag ? 1u : 0u;
	out->flags.weighted_pred_flag = in->weighted_pred_flag ? 1u : 0u;
	out->flags.weighted_bipred_flag = in->weighted_bipred_flag ? 1u : 0u;
	out->flags.transquant_bypass_enabled_flag = in->transquant_bypass_enabled_flag ? 1u : 0u;
	out->flags.tiles_enabled_flag = in->tiles_enabled_flag ? 1u : 0u;
	out->flags.entropy_coding_sync_enabled_flag = in->entropy_coding_sync_enabled_flag ? 1u : 0u;
	out->flags.uniform_spacing_flag = in->uniform_spacing_flag ? 1u : 0u;
	out->flags.loop_filter_across_tiles_enabled_flag = in->loop_filter_across_tiles_enabled_flag ? 1u : 0u;
	out->flags.pps_loop_filter_across_slices_enabled_flag = in->pps_loop_filter_across_slices_enabled_flag ? 1u : 0u;
	out->flags.deblocking_filter_control_present_flag = in->deblocking_filter_control_present_flag ? 1u : 0u;
	out->flags.deblocking_filter_override_enabled_flag = in->deblocking_filter_override_enabled_flag ? 1u : 0u;
	out->flags.pps_deblocking_filter_disabled_flag = in->pps_deblocking_filter_disabled_flag ? 1u : 0u;
	out->flags.pps_scaling_list_data_present_flag = in->pps_scaling_list_data_present_flag ? 1u : 0u;
	out->flags.lists_modification_present_flag = in->lists_modification_present_flag ? 1u : 0u;
	out->flags.slice_segment_header_extension_present_flag = in->slice_segment_header_extension_present_flag ? 1u : 0u;

	out->pps_pic_parameter_set_id = (uint8_t)in->pps_pic_parameter_set_id;
	out->pps_seq_parameter_set_id = (uint8_t)in->pps_seq_parameter_set_id;
	out->sps_video_parameter_set_id = vps_id;
	out->num_extra_slice_header_bits = (uint8_t)in->num_extra_slice_header_bits;
	out->num_ref_idx_l0_default_active_minus1 = (uint8_t)in->num_ref_idx_l0_default_active_minus1;
	out->num_ref_idx_l1_default_active_minus1 = (uint8_t)in->num_ref_idx_l1_default_active_minus1;
	out->init_qp_minus26 = (int8_t)in->init_qp_minus26;
	out->diff_cu_qp_delta_depth = (uint8_t)in->diff_cu_qp_delta_depth;
	out->pps_cb_qp_offset = (int8_t)in->pps_cb_qp_offset;
	out->pps_cr_qp_offset = (int8_t)in->pps_cr_qp_offset;
	out->pps_beta_offset_div2 = (int8_t)in->pps_beta_offset_div2;
	out->pps_tc_offset_div2 = (int8_t)in->pps_tc_offset_div2;
	out->log2_parallel_merge_level_minus2 = (uint8_t)in->log2_parallel_merge_level_minus2;
	out->num_tile_columns_minus1 = (uint8_t)in->num_tile_columns_minus1;
	out->num_tile_rows_minus1 = (uint8_t)in->num_tile_rows_minus1;
	for (i = 0; i < 19; i++)
		out->column_width_minus1[i] = (uint16_t)in->column_width_minus1[i];
	for (i = 0; i < 21; i++)
		out->row_height_minus1[i] = (uint16_t)in->row_height_minus1[i];
	if (in->pps_scaling_list_data_present_flag) {
		struct med_hevc_dxva_qmatrix qm;
		med_hevc_apply_sl_data(in->sl_pred_mode_flag, in->sl_pred_matrix_id_delta,
				       in->sl_dc_coef_minus8, in->sl_scaling_list, &qm);
		medvk_hevc_fill_scaling(&qm, sl);
		out->pScalingLists = sl;
	}
}

static int medvk_hevc_ensure_session(struct medvk_stream *s, uint32_t cw, uint32_t ch)
{
	VkVideoDecodeH265ProfileInfoKHR h265_prof;
	VkVideoProfileInfoKHR prof;
	VkVideoProfileListInfoKHR plist;
	VkVideoSessionCreateInfoKHR vsci;
	VkVideoSessionMemoryRequirementsKHR mreqs[8];
	VkBindVideoSessionMemoryInfoKHR binds[8];
	uint32_t nm = 8, m, gw, gh, aw, ah, i;
	VkImageUsageFlags dpb_usage;

	gw = medvk_dev.h265_caps.pictureAccessGranularity.width;
	gh = medvk_dev.h265_caps.pictureAccessGranularity.height;
	aw = medvk_align_up(cw, gw > 16 ? gw : 16);
	ah = medvk_align_up(ch, gh > 16 ? gh : 16);
	if (cw < medvk_dev.h265_caps.minCodedExtent.width ||
	    ch < medvk_dev.h265_caps.minCodedExtent.height ||
	    aw > medvk_dev.h265_caps.maxCodedExtent.width ||
	    ah > medvk_dev.h265_caps.maxCodedExtent.height)
		return CTIL_MEDIA_UNBUILT;
	if (s->vsess && s->coded_w == aw && s->coded_h == ah)
		return 0;
	medvk_free_session(s);

	memset(&h265_prof, 0, sizeof h265_prof);
	h265_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_PROFILE_INFO_KHR;
	h265_prof.stdProfileIdc = STD_VIDEO_H265_PROFILE_IDC_MAIN;
	memset(&prof, 0, sizeof prof);
	prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
	prof.pNext = &h265_prof;
	prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_H265_BIT_KHR;
	prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
	prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	memset(&plist, 0, sizeof plist);
	plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
	plist.profileCount = 1;
	plist.pProfiles = &prof;

	memset(&vsci, 0, sizeof vsci);
	vsci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_CREATE_INFO_KHR;
	vsci.queueFamilyIndex = medvk_dev.dec_qfam;
	vsci.pVideoProfile = &prof;
	vsci.pictureFormat = medvk_dev.h265_dst_fmt.format;
	vsci.maxCodedExtent.width = aw;
	vsci.maxCodedExtent.height = ah;
	vsci.referencePictureFormat = medvk_dev.h265_dpb_fmt.format;
	vsci.maxDpbSlots = s->dpb_slots;
	vsci.maxActiveReferencePictures = s->max_active_refs;
	vsci.pStdHeaderVersion = &medvk_dev.h265_caps.stdHeaderVersion;
	if (medvk_dev.pfn_create_vsess(medvk_dev.dev, &vsci, NULL, &s->vsess) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(mreqs, 0, sizeof mreqs);
	for (m = 0; m < 8; m++)
		mreqs[m].sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_MEMORY_REQUIREMENTS_KHR;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, NULL);
	if (nm > 8)
		nm = 8;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, mreqs);
	for (m = 0; m < nm; m++) {
		VkMemoryAllocateInfo mai;
		int mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits,
					     VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		if (mt < 0)
			mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits, 0);
		if (mt < 0)
			return CTIL_MEDIA_INVALID;
		memset(&mai, 0, sizeof mai);
		mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
		mai.allocationSize = mreqs[m].memoryRequirements.size;
		mai.memoryTypeIndex = (uint32_t)mt;
		if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, &s->vsess_mem[m]) != VK_SUCCESS)
			return CTIL_MEDIA_INVALID;
		memset(&binds[m], 0, sizeof binds[m]);
		binds[m].sType = VK_STRUCTURE_TYPE_BIND_VIDEO_SESSION_MEMORY_INFO_KHR;
		binds[m].memoryBindIndex = mreqs[m].memoryBindIndex;
		binds[m].memory = s->vsess_mem[m];
		binds[m].memoryOffset = 0;
		binds[m].memorySize = mreqs[m].memoryRequirements.size;
	}
	s->vsess_mem_n = nm;
	if (nm > 0 && medvk_dev.pfn_bind_vsess_mem(medvk_dev.dev, s->vsess, nm, binds) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	dpb_usage = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR;
	if (medvk_dev.h265_coincide)
		dpb_usage |= VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	if (medvk_dev.h265_separate_refs) {
		for (i = 0; i < s->dpb_slots; i++) {
			if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.h265_dpb_fmt, dpb_usage, &plist,
						&s->slot[i].img, &s->slot[i].mem, &s->slot[i].view) < 0)
				return CTIL_MEDIA_INVALID;
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
		}
	} else {
		if (medvk_make_nv12_img(aw, ah, s->dpb_slots, &medvk_dev.h265_dpb_fmt, dpb_usage, &plist,
					&s->dpb_img, &s->dpb_mem, &s->dpb_view) < 0)
			return CTIL_MEDIA_INVALID;
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	if (!medvk_dev.h265_coincide) {
		if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.h265_dst_fmt,
					VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
					&plist, &s->dst_img, &s->dst_mem, &s->dst_view) < 0)
			return CTIL_MEDIA_INVALID;
		s->dst_layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	s->bs_cap = MEDVK_BITSTREAM_CAP;
	if (medvk_make_buf(s->bs_cap, VK_BUFFER_USAGE_VIDEO_DECODE_SRC_BIT_KHR, &plist, 0, NULL,
			   &s->bs_buf, &s->bs_mem, &s->bs_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->rb_pitch = medvk_align_up(aw, 64);
	s->rb_cap = s->rb_pitch * ah + s->rb_pitch * (ah / 2u);
	if (medvk_make_buf(s->rb_cap, VK_BUFFER_USAGE_TRANSFER_DST_BIT, NULL, 1, &s->rb_coherent,
			   &s->rb_buf, &s->rb_mem, &s->rb_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->coded_w = aw;
	s->coded_h = ah;
	s->hevc.ps_dirty = 1;
	s->session_reset = 0;
	return 0;
}

static int medvk_hevc_rebuild_params(struct medvk_stream *s)
{
	struct med_hevc_ctx *hc = &s->hevc;
	StdVideoH265VideoParameterSet *vpss;
	StdVideoH265DecPicBufMgr *vps_dpbms;
	StdVideoH265ProfileTierLevel *vps_ptls;
	StdVideoH265SequenceParameterSet *spss;
	StdVideoH265DecPicBufMgr *sps_dpbms;
	StdVideoH265ProfileTierLevel *sps_ptls;
	StdVideoH265ScalingLists *sps_sls;
	StdVideoH265ShortTermRefPicSet (*sps_rps)[64];
	StdVideoH265LongTermRefPicsSps *sps_lt;
	StdVideoH265PictureParameterSet *ppss;
	StdVideoH265ScalingLists *pps_sls;
	VkVideoDecodeH265SessionParametersAddInfoKHR add;
	VkVideoDecodeH265SessionParametersCreateInfoKHR hci;
	VkVideoSessionParametersCreateInfoKHR vpci;
	uint32_t nv = 0, ns = 0, np = 0, i;
	VkResult vr;

	if (s->vparams) {
		medvk_dev.pfn_destroy_vparams(medvk_dev.dev, s->vparams, NULL);
		s->vparams = VK_NULL_HANDLE;
	}
	vpss = (StdVideoH265VideoParameterSet *)calloc(MED_HEVC_MAX_VPS, sizeof *vpss);
	vps_dpbms = (StdVideoH265DecPicBufMgr *)calloc(MED_HEVC_MAX_VPS, sizeof *vps_dpbms);
	vps_ptls = (StdVideoH265ProfileTierLevel *)calloc(MED_HEVC_MAX_VPS, sizeof *vps_ptls);
	spss = (StdVideoH265SequenceParameterSet *)calloc(MED_HEVC_MAX_SPS, sizeof *spss);
	sps_dpbms = (StdVideoH265DecPicBufMgr *)calloc(MED_HEVC_MAX_SPS, sizeof *sps_dpbms);
	sps_ptls = (StdVideoH265ProfileTierLevel *)calloc(MED_HEVC_MAX_SPS, sizeof *sps_ptls);
	sps_sls = (StdVideoH265ScalingLists *)calloc(MED_HEVC_MAX_SPS, sizeof *sps_sls);
	sps_rps = (StdVideoH265ShortTermRefPicSet (*)[64])calloc(MED_HEVC_MAX_SPS, sizeof *sps_rps);
	sps_lt = (StdVideoH265LongTermRefPicsSps *)calloc(MED_HEVC_MAX_SPS, sizeof *sps_lt);
	ppss = (StdVideoH265PictureParameterSet *)calloc(MED_HEVC_MAX_PPS, sizeof *ppss);
	pps_sls = (StdVideoH265ScalingLists *)calloc(MED_HEVC_MAX_PPS, sizeof *pps_sls);
	if (!vpss || !vps_dpbms || !vps_ptls || !spss || !sps_dpbms || !sps_ptls ||
	    !sps_sls || !sps_rps || !sps_lt || !ppss || !pps_sls) {
		free(vpss); free(vps_dpbms); free(vps_ptls);
		free(spss); free(sps_dpbms); free(sps_ptls);
		free(sps_sls); free(sps_rps); free(sps_lt);
		free(ppss); free(pps_sls);
		return CTIL_MEDIA_INVALID;
	}

	for (i = 0; i < MED_HEVC_MAX_VPS; i++) {
		if (!hc->vps_ok[i])
			continue;
		medvk_hevc_fill_vps(&hc->vps[i], &vpss[nv], &vps_dpbms[nv], &vps_ptls[nv]);
		nv++;
	}
	for (i = 0; i < MED_HEVC_MAX_SPS; i++) {
		if (!hc->sps_ok[i])
			continue;
		medvk_hevc_fill_sps(&hc->sps[i], &spss[ns], &sps_dpbms[ns], &sps_ptls[ns],
				    &sps_sls[ns], sps_rps[ns], &sps_lt[ns]);
		ns++;
	}
	for (i = 0; i < MED_HEVC_MAX_PPS; i++) {
		uint8_t vid = 0;
		if (!hc->pps_ok[i])
			continue;
		if (hc->pps[i].pps_seq_parameter_set_id < MED_HEVC_MAX_SPS &&
		    hc->sps_ok[hc->pps[i].pps_seq_parameter_set_id])
			vid = (uint8_t)hc->sps[hc->pps[i].pps_seq_parameter_set_id].sps_video_parameter_set_id;
		medvk_hevc_fill_pps(&hc->pps[i], vid, &ppss[np], &pps_sls[np]);
		np++;
	}

	memset(&add, 0, sizeof add);
	add.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_SESSION_PARAMETERS_ADD_INFO_KHR;
	add.stdVPSCount = nv;
	add.pStdVPSs = nv ? vpss : NULL;
	add.stdSPSCount = ns;
	add.pStdSPSs = ns ? spss : NULL;
	add.stdPPSCount = np;
	add.pStdPPSs = np ? ppss : NULL;

	memset(&hci, 0, sizeof hci);
	hci.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_SESSION_PARAMETERS_CREATE_INFO_KHR;
	hci.maxStdVPSCount = MED_HEVC_MAX_VPS;
	hci.maxStdSPSCount = MED_HEVC_MAX_SPS;
	hci.maxStdPPSCount = MED_HEVC_MAX_PPS;
	hci.pParametersAddInfo = &add;

	memset(&vpci, 0, sizeof vpci);
	vpci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_PARAMETERS_CREATE_INFO_KHR;
	vpci.pNext = &hci;
	vpci.videoSession = s->vsess;

	vr = medvk_dev.pfn_create_vparams(medvk_dev.dev, &vpci, NULL, &s->vparams);
	free(vpss); free(vps_dpbms); free(vps_ptls);
	free(spss); free(sps_dpbms); free(sps_ptls);
	free(sps_sls); free(sps_rps); free(sps_lt);
	free(ppss); free(pps_sls);
	if (vr != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	hc->ps_dirty = 0;
	return 0;
}

static int medvk_hevc_submit(struct medvk_stream *s, const uint8_t *au_data)
{
	struct med_hevc_ctx *hc = &s->hevc;
	struct med_hevc_pic_work *w = &hc->work;
	struct medvk_slot *cur;
	StdVideoDecodeH265PictureInfo std_pic;
	StdVideoDecodeH265ReferenceInfo setup_ref;
	StdVideoDecodeH265ReferenceInfo ref_infos[16];
	VkVideoDecodeH265DpbSlotInfoKHR setup_dpb;
	VkVideoDecodeH265DpbSlotInfoKHR ref_dpbs[16];
	VkVideoPictureResourceInfoKHR setup_res;
	VkVideoPictureResourceInfoKHR ref_res[16];
	VkVideoReferenceSlotInfoKHR setup_slot;
	VkVideoReferenceSlotInfoKHR ref_slots[17];
	VkVideoDecodeH265PictureInfoKHR h265_pic;
	VkVideoBeginCodingInfoKHR begin_info;
	VkVideoDecodeInfoKHR dec_info;
	VkVideoEndCodingInfoKHR end_info;
	VkCommandBufferBeginInfo cbi;
	VkImageMemoryBarrier bars[MEDVK_MAX_DPB_SLOTS + 1];
	VkSubmitInfo si;
	uint32_t nbar = 0, nref = 0, nslot_begin = 0, bs_pos = 0, bs_range, i;
	int sep = medvk_dev.h265_separate_refs;
	int coin = medvk_dev.h265_coincide;

	if (w->cur_slot < 0 || (uint32_t)w->cur_slot >= s->dpb_slots)
		return CTIL_MEDIA_INVALID;
	{
		int sr = medvk_hevc_ensure_session(s, w->coded_w, w->coded_h);
		if (sr < 0)
			return sr;
	}
	if (hc->ps_dirty && medvk_hevc_rebuild_params(s) < 0)
		return CTIL_MEDIA_INVALID;

	s->disp_w = w->disp_w;
	s->disp_h = w->disp_h;
	s->crop_x = w->crop_x;
	s->crop_y = w->crop_y;
	s->epoch = hc->epoch;
	cur = &s->slot[w->cur_slot];

	/* Pack Annex-B slices (each with 3-byte 00 00 01 start code) into bitstream buffer */
	for (i = 0; i < w->nslices; i++) {
		uint32_t need = bs_pos + 3u + w->slice_src_len[i];
		if (need > s->bs_cap)
			return CTIL_MEDIA_INVALID;
		s->slice_offsets[i] = bs_pos;
		s->bs_map[bs_pos++] = 0x00;
		s->bs_map[bs_pos++] = 0x00;
		s->bs_map[bs_pos++] = 0x01;
		memcpy(s->bs_map + bs_pos, au_data + w->slice_src_off[i], w->slice_src_len[i]);
		bs_pos += w->slice_src_len[i];
	}
	bs_range = medvk_align_up(bs_pos, (uint32_t)medvk_dev.h265_caps.minBitstreamBufferSizeAlignment);
	if (bs_range > s->bs_cap)
		return CTIL_MEDIA_INVALID;
	if (bs_range > bs_pos)
		memset(s->bs_map + bs_pos, 0, bs_range - bs_pos);

	memset(&std_pic, 0, sizeof std_pic);
	std_pic.flags.IrapPicFlag = w->is_irap ? 1u : 0u;
	std_pic.flags.IdrPicFlag = w->is_idr ? 1u : 0u;
	std_pic.flags.IsReference = w->is_reference ? 1u : 0u;
	std_pic.flags.short_term_ref_pic_set_sps_flag = w->st_rps_sps_flag ? 1u : 0u;
	std_pic.sps_video_parameter_set_id = w->vps_id;
	std_pic.pps_seq_parameter_set_id = w->sps_id;
	std_pic.pps_pic_parameter_set_id = w->pps_id;
	std_pic.NumDeltaPocsOfRefRpsIdx = w->pp.ucNumDeltaPocsOfRefRpsIdx;
	std_pic.PicOrderCntVal = w->poc;
	std_pic.NumBitsForSTRefPicSetInSlice = w->pp.wNumBitsForShortTermRPSInSlice;
	memcpy(std_pic.RefPicSetStCurrBefore, w->vk_st_before, 8);
	memcpy(std_pic.RefPicSetStCurrAfter, w->vk_st_after, 8);
	memcpy(std_pic.RefPicSetLtCurr, w->vk_lt_curr, 8);
	s->last_std_h265_pic = std_pic;
	s->last_slice_count = w->nslices;

	memset(ref_infos, 0, sizeof ref_infos);
	memset(ref_dpbs, 0, sizeof ref_dpbs);
	memset(ref_res, 0, sizeof ref_res);
	memset(ref_slots, 0, sizeof ref_slots);
	for (i = 0; i < 15u && nref < s->max_active_refs; i++) {
		int rs = w->ref_slots[i];
		if (rs < 0 || (uint32_t)rs >= s->dpb_slots || rs == w->cur_slot)
			continue;
		ref_infos[nref].flags.used_for_long_term_reference = w->ref_is_lt[i] ? 1u : 0u;
		ref_infos[nref].flags.unused_for_reference = 0u;
		ref_infos[nref].PicOrderCntVal = hc->slots[rs].poc;

		ref_dpbs[nref].sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_DPB_SLOT_INFO_KHR;
		ref_dpbs[nref].pStdReferenceInfo = &ref_infos[nref];

		ref_res[nref].sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
		ref_res[nref].codedExtent.width = s->coded_w;
		ref_res[nref].codedExtent.height = s->coded_h;
		ref_res[nref].baseArrayLayer = sep ? 0u : (uint32_t)rs;
		ref_res[nref].imageViewBinding = sep ? s->slot[rs].view : s->dpb_view;

		ref_slots[nref].sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
		ref_slots[nref].pNext = &ref_dpbs[nref];
		ref_slots[nref].slotIndex = rs;
		ref_slots[nref].pPictureResource = &ref_res[nref];
		nref++;
	}
	s->last_ref_count = nref;

	memset(&setup_ref, 0, sizeof setup_ref);
	setup_ref.PicOrderCntVal = w->poc;
	memset(&setup_dpb, 0, sizeof setup_dpb);
	setup_dpb.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_DPB_SLOT_INFO_KHR;
	setup_dpb.pStdReferenceInfo = &setup_ref;
	memset(&setup_res, 0, sizeof setup_res);
	setup_res.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	setup_res.codedExtent.width = s->coded_w;
	setup_res.codedExtent.height = s->coded_h;
	setup_res.baseArrayLayer = sep ? 0u : (uint32_t)w->cur_slot;
	setup_res.imageViewBinding = sep ? cur->view : s->dpb_view;

	memset(&setup_slot, 0, sizeof setup_slot);
	setup_slot.sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
	setup_slot.pNext = &setup_dpb;
	setup_slot.slotIndex = w->cur_slot;
	setup_slot.pPictureResource = &setup_res;

	nslot_begin = nref;
	ref_slots[nslot_begin] = setup_slot;
	ref_slots[nslot_begin].slotIndex = -1;
	nslot_begin++;

	if (medvk_dev.pfn_reset_cb(s->dec_cb, 0) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (medvk_dev.pfn_begin_cb(s->dec_cb, &cbi) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	if (cur->layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = sep ? cur->img : s->dpb_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.baseArrayLayer = sep ? 0u : (uint32_t)w->cur_slot;
		bars[nbar].subresourceRange.layerCount = 1;
		cur->layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		nbar++;
	}
	if (!coin && s->dst_layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = s->dst_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.layerCount = 1;
		s->dst_layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		nbar++;
	}
	if (nbar > 0) {
		medvk_dev.pfn_barrier(s->dec_cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
				      VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0, 0, NULL, 0, NULL, nbar, bars);
	}

	memset(&begin_info, 0, sizeof begin_info);
	begin_info.sType = VK_STRUCTURE_TYPE_VIDEO_BEGIN_CODING_INFO_KHR;
	begin_info.videoSession = s->vsess;
	begin_info.videoSessionParameters = s->vparams;
	begin_info.referenceSlotCount = nslot_begin;
	begin_info.pReferenceSlots = ref_slots;
	medvk_dev.pfn_begin_vid(s->dec_cb, &begin_info);

	if (!s->session_reset) {
		VkVideoCodingControlInfoKHR ctrl;
		memset(&ctrl, 0, sizeof ctrl);
		ctrl.sType = VK_STRUCTURE_TYPE_VIDEO_CODING_CONTROL_INFO_KHR;
		ctrl.flags = VK_VIDEO_CODING_CONTROL_RESET_BIT_KHR;
		medvk_dev.pfn_ctrl_vid(s->dec_cb, &ctrl);
		s->session_reset = 1;
	}

	memset(&h265_pic, 0, sizeof h265_pic);
	h265_pic.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H265_PICTURE_INFO_KHR;
	h265_pic.pStdPictureInfo = &std_pic;
	h265_pic.sliceSegmentCount = w->nslices;
	h265_pic.pSliceSegmentOffsets = s->slice_offsets;

	memset(&dec_info, 0, sizeof dec_info);
	dec_info.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_INFO_KHR;
	dec_info.pNext = &h265_pic;
	dec_info.srcBuffer = s->bs_buf;
	dec_info.srcBufferOffset = 0;
	dec_info.srcBufferRange = bs_range;
	dec_info.dstPictureResource.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	dec_info.dstPictureResource.codedExtent.width = s->coded_w;
	dec_info.dstPictureResource.codedExtent.height = s->coded_h;
	dec_info.dstPictureResource.baseArrayLayer = coin ? setup_res.baseArrayLayer : 0u;
	dec_info.dstPictureResource.imageViewBinding = coin ? setup_res.imageViewBinding : s->dst_view;
	dec_info.pSetupReferenceSlot = &setup_slot;
	dec_info.referenceSlotCount = nref;
	dec_info.pReferenceSlots = nref ? ref_slots : NULL;
	medvk_dev.pfn_decode_vid(s->dec_cb, &dec_info);

	memset(&end_info, 0, sizeof end_info);
	end_info.sType = VK_STRUCTURE_TYPE_VIDEO_END_CODING_INFO_KHR;
	medvk_dev.pfn_end_vid(s->dec_cb, &end_info);
	if (medvk_dev.pfn_end_cb(s->dec_cb) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->dec_cb;
	if (medvk_dev.pfn_reset_fences(medvk_dev.dev, 1, &s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_q_submit(medvk_dev.dec_q, 1, &si, s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_wait_fences(medvk_dev.dev, 1, &s->fence, VK_TRUE, 5000000000ULL) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	if (hc->slots[w->cur_slot].output_needed) {
		int rb = medvk_readback_to_outq(s, w->cur_slot, hc->epoch, w->poc, hc->slots[w->cur_slot].pts);
		if (rb < 0)
			return rb;
		hc->slots[w->cur_slot].output_needed = 0;
	}
	return 0;
}

static int32_t medvk_hevc_decode(uint32_t h, struct medvk_stream *s, uint32_t n)
{
	int pr = med_hevc_parse_au(&s->hevc, s->stage, n);
	if (pr == MED_HEVC_ERR_UNSUPPORTED)
		return CTIL_MEDIA_UNBUILT;
	if (pr < 0)
		return CTIL_MEDIA_INVALID;
	if (pr > 0) {
		int r = medvk_hevc_submit(s, s->stage);
		if (r < 0)
			return r;
	}
	if (medvk_dev.ready &&
	    (s->nvdec_order || medvk_outq_count(s) > medvk_max_reorder(s) || medvk_has_older_epoch(s)))
		return medvk_emit_next_out(h, s);
	return 0;
}

static int32_t medvk_hevc_flush(uint32_t h, struct medvk_stream *s)
{
	if (medvk_next_out(s) >= 0)
		return medvk_emit_next_out(h, s);
	med_hevc_init(&s->hevc);
	s->hevc.max_slots = (int)s->dpb_slots;
	return 0;
}

#endif /* VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME */

/* ---- Vulkan Video AV1 decode (VK_KHR_video_decode_av1, guarded by Neon Guard #1) ---- */
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME

static int medvk_ensure_av1_session(struct medvk_stream *s, uint32_t cw, uint32_t ch)
{
	VkVideoDecodeAV1ProfileInfoKHR av1_prof;
	VkVideoProfileInfoKHR prof;
	VkVideoProfileListInfoKHR plist;
	VkVideoSessionCreateInfoKHR vsci;
	VkVideoSessionMemoryRequirementsKHR mreqs[8];
	VkBindVideoSessionMemoryInfoKHR binds[8];
	uint32_t nm = 8, m, gw, gh, aw, ah, i;
	VkImageUsageFlags dpb_usage;

	gw = medvk_dev.av1_caps.pictureAccessGranularity.width;
	gh = medvk_dev.av1_caps.pictureAccessGranularity.height;
	aw = medvk_align_up(cw, gw > 16 ? gw : 16);
	ah = medvk_align_up(ch, gh > 16 ? gh : 16);
	if (cw < medvk_dev.av1_caps.minCodedExtent.width ||
	    ch < medvk_dev.av1_caps.minCodedExtent.height ||
	    aw > medvk_dev.av1_caps.maxCodedExtent.width ||
	    ah > medvk_dev.av1_caps.maxCodedExtent.height)
		return CTIL_MEDIA_UNBUILT;
	if (s->vsess && s->coded_w == aw && s->coded_h == ah)
		return 0;

	medvk_free_session(s);
	med_av1_reset_dpb(&s->av1);
	for (i = 0; i < MED_AV1_MAX_SLOTS; i++)
		s->av1_cache[i].used = 0;
	memset(&av1_prof, 0, sizeof av1_prof);
	av1_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_PROFILE_INFO_KHR;
	av1_prof.stdProfile = STD_VIDEO_AV1_PROFILE_MAIN;
	av1_prof.filmGrainSupport = VK_FALSE;
	memset(&prof, 0, sizeof prof);
	prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
	prof.pNext = &av1_prof;
	prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_AV1_BIT_KHR;
	prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
	prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	memset(&plist, 0, sizeof plist);
	plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
	plist.profileCount = 1;
	plist.pProfiles = &prof;

	memset(&vsci, 0, sizeof vsci);
	vsci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_CREATE_INFO_KHR;
	vsci.queueFamilyIndex = medvk_dev.dec_qfam;
	vsci.pVideoProfile = &prof;
	vsci.pictureFormat = medvk_dev.av1_dst_fmt.format;
	vsci.maxCodedExtent.width = aw;
	vsci.maxCodedExtent.height = ah;
	vsci.referencePictureFormat = medvk_dev.av1_dpb_fmt.format;
	vsci.maxDpbSlots = s->dpb_slots;
	vsci.maxActiveReferencePictures = s->max_active_refs;
	vsci.pStdHeaderVersion = &medvk_dev.av1_caps.stdHeaderVersion;
	if (medvk_dev.pfn_create_vsess(medvk_dev.dev, &vsci, NULL, &s->vsess) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(mreqs, 0, sizeof mreqs);
	for (m = 0; m < 8; m++)
		mreqs[m].sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_MEMORY_REQUIREMENTS_KHR;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, NULL);
	if (nm > 8)
		nm = 8;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, mreqs);
	for (m = 0; m < nm; m++) {
		VkMemoryAllocateInfo mai;
		int mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits,
					     VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		if (mt < 0)
			mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits, 0);
		if (mt < 0)
			return CTIL_MEDIA_INVALID;
		memset(&mai, 0, sizeof mai);
		mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
		mai.allocationSize = mreqs[m].memoryRequirements.size;
		mai.memoryTypeIndex = (uint32_t)mt;
		if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, &s->vsess_mem[m]) != VK_SUCCESS)
			return CTIL_MEDIA_INVALID;
		memset(&binds[m], 0, sizeof binds[m]);
		binds[m].sType = VK_STRUCTURE_TYPE_BIND_VIDEO_SESSION_MEMORY_INFO_KHR;
		binds[m].memoryBindIndex = mreqs[m].memoryBindIndex;
		binds[m].memory = s->vsess_mem[m];
		binds[m].memoryOffset = 0;
		binds[m].memorySize = mreqs[m].memoryRequirements.size;
	}
	s->vsess_mem_n = nm;
	if (nm > 0 && medvk_dev.pfn_bind_vsess_mem(medvk_dev.dev, s->vsess, nm, binds) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	dpb_usage = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR;
	if (medvk_dev.av1_coincide)
		dpb_usage |= VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	if (medvk_dev.av1_separate_refs) {
		for (i = 0; i < s->dpb_slots; i++) {
			if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.av1_dpb_fmt, dpb_usage, &plist,
						&s->slot[i].img, &s->slot[i].mem, &s->slot[i].view) < 0)
				return CTIL_MEDIA_INVALID;
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
		}
	} else {
		if (medvk_make_nv12_img(aw, ah, s->dpb_slots, &medvk_dev.av1_dpb_fmt, dpb_usage, &plist,
					&s->dpb_img, &s->dpb_mem, &s->dpb_view) < 0)
			return CTIL_MEDIA_INVALID;
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	if (!medvk_dev.av1_coincide) {
		if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.av1_dst_fmt,
					VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
					&plist, &s->dst_img, &s->dst_mem, &s->dst_view) < 0)
			return CTIL_MEDIA_INVALID;
		s->dst_layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	s->bs_cap = MEDVK_BITSTREAM_CAP;
	if (medvk_make_buf(s->bs_cap, VK_BUFFER_USAGE_VIDEO_DECODE_SRC_BIT_KHR, &plist, 0, NULL,
			   &s->bs_buf, &s->bs_mem, &s->bs_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->rb_pitch = medvk_align_up(aw, 64);
	s->rb_cap = s->rb_pitch * ah + s->rb_pitch * (ah / 2u);
	if (medvk_make_buf(s->rb_cap, VK_BUFFER_USAGE_TRANSFER_DST_BIT, NULL, 1, &s->rb_coherent,
			   &s->rb_buf, &s->rb_mem, &s->rb_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->coded_w = aw;
	s->coded_h = ah;
	s->session_reset = 0;
	s->av1.seq_dirty = 1;
	return 0;
}

static int medvk_rebuild_av1_params(struct medvk_stream *s)
{
	const struct mfmt_av1_seq_header *sh = &s->av1.sh;
	StdVideoAV1ColorConfig cc;
	StdVideoAV1SequenceHeader std_sh;
	VkVideoDecodeAV1SessionParametersCreateInfoKHR av1_pci;
	VkVideoSessionParametersCreateInfoKHR pci;

	if (s->vparams) {
		medvk_dev.pfn_destroy_vparams(medvk_dev.dev, s->vparams, NULL);
		s->vparams = VK_NULL_HANDLE;
	}
	memset(&cc, 0, sizeof cc);
	cc.flags.mono_chrome = sh->cc_mono_chrome ? 1u : 0u;
	cc.flags.color_range = sh->cc_color_range ? 1u : 0u;
	cc.flags.separate_uv_delta_q = sh->cc_separate_uv_delta_q ? 1u : 0u;
	cc.flags.color_description_present_flag = sh->cc_color_description_present_flag ? 1u : 0u;
	cc.BitDepth = (uint8_t)sh->cc_bit_depth;
	cc.subsampling_x = (uint8_t)sh->cc_subsampling_x;
	cc.subsampling_y = (uint8_t)sh->cc_subsampling_y;
	cc.color_primaries = (StdVideoAV1ColorPrimaries)sh->cc_color_primaries;
	cc.transfer_characteristics = (StdVideoAV1TransferCharacteristics)sh->cc_transfer_characteristics;
	cc.matrix_coefficients = (StdVideoAV1MatrixCoefficients)sh->cc_matrix_coefficients;
	cc.chroma_sample_position = (StdVideoAV1ChromaSamplePosition)sh->cc_chroma_sample_position;

	memset(&std_sh, 0, sizeof std_sh);
	std_sh.flags.still_picture = sh->still_picture ? 1u : 0u;
	std_sh.flags.reduced_still_picture_header = sh->reduced_still_picture_header ? 1u : 0u;
	std_sh.flags.use_128x128_superblock = sh->use_128x128_superblock ? 1u : 0u;
	std_sh.flags.enable_filter_intra = sh->enable_filter_intra ? 1u : 0u;
	std_sh.flags.enable_intra_edge_filter = sh->enable_intra_edge_filter ? 1u : 0u;
	std_sh.flags.enable_interintra_compound = sh->enable_interintra_compound ? 1u : 0u;
	std_sh.flags.enable_masked_compound = sh->enable_masked_compound ? 1u : 0u;
	std_sh.flags.enable_warped_motion = sh->enable_warped_motion ? 1u : 0u;
	std_sh.flags.enable_dual_filter = sh->enable_dual_filter ? 1u : 0u;
	std_sh.flags.enable_order_hint = sh->enable_order_hint ? 1u : 0u;
	std_sh.flags.enable_jnt_comp = sh->enable_jnt_comp ? 1u : 0u;
	std_sh.flags.enable_ref_frame_mvs = sh->enable_ref_frame_mvs ? 1u : 0u;
	std_sh.flags.frame_id_numbers_present_flag = sh->frame_id_numbers_present_flag ? 1u : 0u;
	std_sh.flags.enable_superres = sh->enable_superres ? 1u : 0u;
	std_sh.flags.enable_cdef = sh->enable_cdef ? 1u : 0u;
	std_sh.flags.enable_restoration = sh->enable_restoration ? 1u : 0u;
	std_sh.flags.film_grain_params_present = sh->film_grain_params_present ? 1u : 0u;
	std_sh.seq_profile = (StdVideoAV1Profile)sh->seq_profile;
	std_sh.frame_width_bits_minus_1 = (uint8_t)sh->frame_width_bits_minus_1;
	std_sh.frame_height_bits_minus_1 = (uint8_t)sh->frame_height_bits_minus_1;
	std_sh.max_frame_width_minus_1 = (uint16_t)(sh->max_frame_width > 0 ? sh->max_frame_width - 1u : 0u);
	std_sh.max_frame_height_minus_1 = (uint16_t)(sh->max_frame_height > 0 ? sh->max_frame_height - 1u : 0u);
	std_sh.delta_frame_id_length_minus_2 = (uint8_t)sh->delta_frame_id_length_minus_2;
	std_sh.additional_frame_id_length_minus_1 = (uint8_t)sh->additional_frame_id_length_minus_1;
	std_sh.order_hint_bits_minus_1 = (uint8_t)(sh->order_hint_bits > 0 ? sh->order_hint_bits - 1u : 0u);
	std_sh.seq_force_integer_mv = (uint8_t)sh->seq_force_integer_mv;
	std_sh.seq_force_screen_content_tools = (uint8_t)sh->seq_force_screen_content_tools;
	std_sh.pColorConfig = &cc;

	memset(&av1_pci, 0, sizeof av1_pci);
	av1_pci.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_SESSION_PARAMETERS_CREATE_INFO_KHR;
	av1_pci.pStdSequenceHeader = &std_sh;
	memset(&pci, 0, sizeof pci);
	pci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_PARAMETERS_CREATE_INFO_KHR;
	pci.pNext = &av1_pci;
	pci.videoSession = s->vsess;
	if (medvk_dev.pfn_create_vparams(medvk_dev.dev, &pci, NULL, &s->vparams) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	s->av1.seq_dirty = 0;
	return 0;
}

static int medvk_submit_av1(struct medvk_stream *s, const uint8_t *tu_data)
{
	struct med_av1_work *w = &s->av1.work;
	const struct mfmt_av1_seq_header *sh = &s->av1.sh;
	const struct mfmt_av1_frame_header *fh = &w->fh;
	StdVideoAV1TileInfo ti;
	StdVideoAV1Quantization q;
	StdVideoAV1Segmentation seg;
	StdVideoAV1LoopFilter lf;
	StdVideoAV1CDEF cdef;
	StdVideoAV1LoopRestoration lr;
	StdVideoAV1GlobalMotion gm;
	StdVideoDecodeAV1PictureInfo std_pic;
	StdVideoDecodeAV1ReferenceInfo setup_ref_info;
	StdVideoDecodeAV1ReferenceInfo ref_infos[MED_AV1_REFS];
	VkVideoDecodeAV1DpbSlotInfoKHR setup_dpb_info;
	VkVideoDecodeAV1DpbSlotInfoKHR ref_dpb_infos[MED_AV1_REFS];
	VkVideoPictureResourceInfoKHR setup_res;
	VkVideoPictureResourceInfoKHR dst_res;
	VkVideoPictureResourceInfoKHR ref_res[MED_AV1_REFS];
	VkVideoReferenceSlotInfoKHR setup_slot;
	VkVideoReferenceSlotInfoKHR ref_slots[MED_AV1_REFS];
	VkVideoReferenceSlotInfoKHR begin_slots[MED_AV1_REFS + 1];
	uint16_t mi_col_starts[64], mi_row_starts[64], w_sbs_m1[64], h_sbs_m1[64];
	uint32_t tile_offs[MED_AV1_MAX_TILES], tile_sizes[MED_AV1_MAX_TILES];
	VkVideoDecodeAV1PictureInfoKHR av1_pic;
	VkVideoDecodeInfoKHR dec_info;
	VkVideoBeginCodingInfoKHR bci;
	VkVideoEndCodingInfoKHR eci;
	VkCommandBufferBeginInfo cbi;
	VkImageMemoryBarrier bars[MED_AV1_REFS + 2];
	uint32_t nbars = 0, nrefs = 0, i, j, pos = 0, bs_range;
	uint8_t seen_slot[MED_AV1_MAX_SLOTS];
	VkSubmitInfo si;
	int r;

	r = medvk_ensure_av1_session(s, w->coded_w, w->coded_h);
	if (r < 0)
		return r;
	if (s->av1.seq_dirty) {
		r = medvk_rebuild_av1_params(s);
		if (r < 0)
			return r;
	}
	if (w->bitstream_bytes == 0 || w->bitstream_bytes > s->bs_cap)
		return CTIL_MEDIA_INVALID;

	for (i = 0; i < w->ntiles; i++) {
		tile_offs[i] = pos;
		tile_sizes[i] = w->tile_src_len[i];
		memcpy(s->bs_map + pos, tu_data + w->tile_src_off[i], w->tile_src_len[i]);
		pos += w->tile_src_len[i];
	}
	{
		uint32_t align = (uint32_t)medvk_dev.av1_caps.minBitstreamBufferSizeAlignment;
		if (align < 1u)
			align = 1u;
		bs_range = medvk_align_up(pos, align);
		if (bs_range > s->bs_cap)
			return CTIL_MEDIA_INVALID;
		if (bs_range > pos)
			memset(s->bs_map + pos, 0, bs_range - pos);
	}

	/* Fill StdVideoAV1TileInfo */
	memset(&ti, 0, sizeof ti);
	memset(mi_col_starts, 0, sizeof mi_col_starts);
	memset(mi_row_starts, 0, sizeof mi_row_starts);
	memset(w_sbs_m1, 0, sizeof w_sbs_m1);
	memset(h_sbs_m1, 0, sizeof h_sbs_m1);
	ti.flags.uniform_tile_spacing_flag = fh->ti_uniform_tile_spacing_flag ? 1u : 0u;
	ti.TileCols = (uint8_t)(fh->ti_tile_cols ? fh->ti_tile_cols : 1u);
	ti.TileRows = (uint8_t)(fh->ti_tile_rows ? fh->ti_tile_rows : 1u);
	ti.context_update_tile_id = (uint16_t)fh->ti_context_update_tile_id;
	ti.tile_size_bytes_minus_1 = (uint8_t)(fh->ti_tile_size_bytes > 0 ? fh->ti_tile_size_bytes - 1u : 0u);
	{
		uint32_t sb_mi = sh->use_128x128_superblock ? 32u : 16u;
		uint32_t cur_mi = 0;
		for (i = 0; i < ti.TileCols && i < 64u; i++) {
			uint32_t wsb = fh->ti_uniform_tile_spacing_flag
				? fh->ti_col_width_sb[i] : (fh->ti_width_in_sbs_minus_1[i] + 1u);
			mi_col_starts[i] = (uint16_t)cur_mi;
			w_sbs_m1[i] = (uint16_t)(wsb > 0 ? wsb - 1u : 0u);
			cur_mi += wsb * sb_mi;
		}
		cur_mi = 0;
		for (i = 0; i < ti.TileRows && i < 64u; i++) {
			uint32_t hsb = fh->ti_uniform_tile_spacing_flag
				? fh->ti_row_height_sb[i] : (fh->ti_height_in_sbs_minus_1[i] + 1u);
			mi_row_starts[i] = (uint16_t)cur_mi;
			h_sbs_m1[i] = (uint16_t)(hsb > 0 ? hsb - 1u : 0u);
			cur_mi += hsb * sb_mi;
		}
	}
	ti.pMiColStarts = mi_col_starts;
	ti.pMiRowStarts = mi_row_starts;
	ti.pWidthInSbsMinus1 = w_sbs_m1;
	ti.pHeightInSbsMinus1 = h_sbs_m1;

	/* Quantization */
	memset(&q, 0, sizeof q);
	q.flags.using_qmatrix = fh->q_using_qmatrix ? 1u : 0u;
	q.flags.diff_uv_delta = (fh->q_delta_q_u_dc != fh->q_delta_q_v_dc ||
				 fh->q_delta_q_u_ac != fh->q_delta_q_v_ac) ? 1u : 0u;
	q.base_q_idx = (uint8_t)fh->q_base_q_idx;
	q.DeltaQYDc = (int8_t)fh->q_delta_q_y_dc;
	q.DeltaQUDc = (int8_t)fh->q_delta_q_u_dc;
	q.DeltaQUAc = (int8_t)fh->q_delta_q_u_ac;
	q.DeltaQVDc = (int8_t)fh->q_delta_q_v_dc;
	q.DeltaQVAc = (int8_t)fh->q_delta_q_v_ac;
	q.qm_y = (uint8_t)fh->q_qm_y;
	q.qm_u = (uint8_t)fh->q_qm_u;
	q.qm_v = (uint8_t)fh->q_qm_v;

	/* Segmentation */
	memset(&seg, 0, sizeof seg);
	for (i = 0; i < 8u; i++) {
		seg.FeatureEnabled[i] = w->seg_mask[i];
		for (j = 0; j < 8u; j++)
			seg.FeatureData[i][j] = w->seg_data[i][j];
	}

	/* Loop filter */
	memset(&lf, 0, sizeof lf);
	lf.flags.loop_filter_delta_enabled = fh->lf_delta_enabled ? 1u : 0u;
	lf.flags.loop_filter_delta_update = fh->lf_delta_update ? 1u : 0u;
	lf.loop_filter_level[0] = (uint8_t)fh->lf_level_0;
	lf.loop_filter_level[1] = (uint8_t)fh->lf_level_1;
	lf.loop_filter_level[2] = (uint8_t)fh->lf_level_2;
	lf.loop_filter_level[3] = (uint8_t)fh->lf_level_3;
	lf.loop_filter_sharpness = (uint8_t)fh->lf_sharpness;
	for (i = 0; i < 8u; i++) {
		if (fh->lf_update_ref_delta[i])
			lf.update_ref_delta |= (uint8_t)(1u << i);
		lf.loop_filter_ref_deltas[i] = w->lf_ref_deltas[i];
	}
	for (i = 0; i < 2u; i++) {
		if (fh->lf_update_mode_delta[i])
			lf.update_mode_delta |= (uint8_t)(1u << i);
		lf.loop_filter_mode_deltas[i] = w->lf_mode_deltas[i];
	}

	/* CDEF */
	memset(&cdef, 0, sizeof cdef);
	cdef.cdef_damping_minus_3 = (uint8_t)fh->cdef_damping_minus_3;
	cdef.cdef_bits = (uint8_t)fh->cdef_bits;
	for (i = 0; i < 8u; i++) {
		cdef.cdef_y_pri_strength[i] = (uint8_t)fh->cdef_y_pri_strength[i];
		cdef.cdef_y_sec_strength[i] = (uint8_t)fh->cdef_y_sec_strength[i];
		cdef.cdef_uv_pri_strength[i] = (uint8_t)fh->cdef_uv_pri_strength[i];
		cdef.cdef_uv_sec_strength[i] = (uint8_t)fh->cdef_uv_sec_strength[i];
	}

	/* Loop restoration */
	{
		static const StdVideoAV1FrameRestorationType vk_lr_map[4] = {
			STD_VIDEO_AV1_FRAME_RESTORATION_TYPE_NONE,
			STD_VIDEO_AV1_FRAME_RESTORATION_TYPE_SWITCHABLE,
			STD_VIDEO_AV1_FRAME_RESTORATION_TYPE_WIENER,
			STD_VIDEO_AV1_FRAME_RESTORATION_TYPE_SGRPROJ
		};
		memset(&lr, 0, sizeof lr);
		for (i = 0; i < 3u; i++) {
			uint32_t rt = fh->lr_uses_lr ? (fh->lr_lr_type[i] & 3u) : 0u;
			lr.FrameRestorationType[i] = vk_lr_map[rt];
			if (lr.FrameRestorationType[i] != STD_VIDEO_AV1_FRAME_RESTORATION_TYPE_NONE)
				lr.LoopRestorationSize[i] = (uint16_t)(1u + fh->lr_unit_shift - (i > 0u ? fh->lr_uv_shift : 0u));
		}
	}

	/* Global motion (identity = 0 per AV1 5.9.24) */
	memset(&gm, 0, sizeof gm);
	for (i = 0; i < STD_VIDEO_AV1_NUM_REF_FRAMES; i++) {
		gm.GmType[i] = 0;
		gm.gm_params[i][2] = 1 << 16;
		gm.gm_params[i][5] = 1 << 16;
	}

	memset(&std_pic, 0, sizeof std_pic);
	std_pic.flags.error_resilient_mode = fh->error_resilient_mode ? 1u : 0u;
	std_pic.flags.disable_cdf_update = fh->disable_cdf_update ? 1u : 0u;
	std_pic.flags.use_superres = fh->superres_denom > 8u ? 1u : 0u;
	std_pic.flags.render_and_frame_size_different =
		(fh->render_width != fh->upscaled_width || fh->render_height != fh->frame_height) ? 1u : 0u;
	std_pic.flags.allow_screen_content_tools = fh->allow_screen_content_tools ? 1u : 0u;
	std_pic.flags.is_filter_switchable = (fh->interpolation_filter == 4u) ? 1u : 0u;
	std_pic.flags.force_integer_mv = fh->force_integer_mv ? 1u : 0u;
	std_pic.flags.frame_size_override_flag = fh->frame_size_override_flag ? 1u : 0u;
	std_pic.flags.allow_intrabc = fh->allow_intrabc ? 1u : 0u;
	std_pic.flags.frame_refs_short_signaling = fh->frame_refs_short_signaling ? 1u : 0u;
	std_pic.flags.allow_high_precision_mv = fh->allow_high_precision_mv ? 1u : 0u;
	std_pic.flags.is_motion_mode_switchable = fh->is_motion_mode_switchable ? 1u : 0u;
	std_pic.flags.use_ref_frame_mvs = fh->use_ref_frame_mvs ? 1u : 0u;
	std_pic.flags.disable_frame_end_update_cdf = fh->disable_frame_end_update_cdf ? 1u : 0u;
	std_pic.flags.allow_warped_motion = fh->allow_warped_motion ? 1u : 0u;
	std_pic.flags.reduced_tx_set = fh->reduced_tx_set ? 1u : 0u;
	std_pic.flags.reference_select = fh->reference_select ? 1u : 0u;
	std_pic.flags.skip_mode_present = fh->skip_mode_present ? 1u : 0u;
	std_pic.flags.delta_q_present = fh->delta_q_present ? 1u : 0u;
	std_pic.flags.delta_lf_present = fh->delta_lf_present ? 1u : 0u;
	std_pic.flags.delta_lf_multi = fh->delta_lf_multi ? 1u : 0u;
	std_pic.flags.segmentation_enabled = fh->seg_enabled ? 1u : 0u;
	std_pic.flags.segmentation_update_map = fh->seg_update_map ? 1u : 0u;
	std_pic.flags.segmentation_temporal_update = fh->seg_temporal_update ? 1u : 0u;
	std_pic.flags.segmentation_update_data = fh->seg_update_data ? 1u : 0u;
	std_pic.flags.UsesLr = fh->lr_uses_lr ? 1u : 0u;
	std_pic.flags.usesChromaLr = fh->lr_uses_chroma_lr ? 1u : 0u;
	std_pic.flags.apply_grain = 0u;
	std_pic.frame_type = (StdVideoAV1FrameType)fh->frame_type;
	std_pic.current_frame_id = fh->current_frame_id;
	std_pic.OrderHint = (uint8_t)fh->order_hint;
	std_pic.primary_ref_frame = (uint8_t)fh->primary_ref_frame;
	std_pic.refresh_frame_flags = (uint8_t)fh->refresh_frame_flags;
	std_pic.interpolation_filter = (StdVideoAV1InterpolationFilter)fh->interpolation_filter;
	std_pic.TxMode = (StdVideoAV1TxMode)fh->tx_mode;
	std_pic.delta_q_res = (uint8_t)fh->delta_q_res;
	std_pic.delta_lf_res = (uint8_t)fh->delta_lf_res;
	std_pic.SkipModeFrame[0] = w->skip_mode_frame[0];
	std_pic.SkipModeFrame[1] = w->skip_mode_frame[1];
	std_pic.coded_denom = (uint8_t)(fh->superres_denom > 8u ? fh->superres_denom - 9u : 0u);
	std_pic.pTileInfo = &ti;
	std_pic.pQuantization = &q;
	std_pic.pSegmentation = fh->seg_enabled ? &seg : NULL;
	std_pic.pLoopFilter = &lf;
	std_pic.pCDEF = &cdef;
	std_pic.pLoopRestoration = &lr;
	std_pic.pGlobalMotion = &gm;
	std_pic.pFilmGrain = NULL;

	memset(&av1_pic, 0, sizeof av1_pic);
	av1_pic.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_PICTURE_INFO_KHR;
	av1_pic.pStdPictureInfo = &std_pic;
	av1_pic.frameHeaderOffset = 0;
	av1_pic.tileCount = w->ntiles;
	av1_pic.pTileOffsets = tile_offs;
	av1_pic.pTileSizes = tile_sizes;
	for (i = 0; i < VK_MAX_VIDEO_AV1_REFERENCES_PER_FRAME_KHR; i++)
		av1_pic.referenceNameSlotIndices[i] = -1;

	memset(seen_slot, 0, sizeof seen_slot);
	if (!fh->frame_is_intra) {
		for (i = 0; i < VK_MAX_VIDEO_AV1_REFERENCES_PER_FRAME_KHR; i++) {
			uint8_t ridx = (uint8_t)(fh->ref_frame_idx[i] & 7u);
			uint8_t tex = s->av1.ref_map[ridx];
			if (tex < s->dpb_slots && s->av1.slot[tex].valid) {
				av1_pic.referenceNameSlotIndices[i] = (int32_t)tex;
				std_pic.OrderHints[i + 1u] = s->av1.slot[tex].order_hint;
				if (!seen_slot[tex] && nrefs < MED_AV1_REFS) {
					seen_slot[tex] = 1;
					memset(&ref_infos[nrefs], 0, sizeof ref_infos[nrefs]);
					ref_infos[nrefs].flags.disable_frame_end_update_cdf =
						s->av1.slot[tex].disable_frame_end_update_cdf ? 1u : 0u;
					ref_infos[nrefs].flags.segmentation_enabled =
						s->av1.slot[tex].segmentation_enabled ? 1u : 0u;
					ref_infos[nrefs].frame_type = s->av1.slot[tex].frame_type;
					ref_infos[nrefs].RefFrameSignBias = s->av1.slot[tex].ref_frame_sign_bias;
					ref_infos[nrefs].OrderHint = s->av1.slot[tex].order_hint;
					memcpy(ref_infos[nrefs].SavedOrderHints, s->av1.slot[tex].saved_order_hints, 8);

					memset(&ref_dpb_infos[nrefs], 0, sizeof ref_dpb_infos[nrefs]);
					ref_dpb_infos[nrefs].sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_DPB_SLOT_INFO_KHR;
					ref_dpb_infos[nrefs].pStdReferenceInfo = &ref_infos[nrefs];

					memset(&ref_res[nrefs], 0, sizeof ref_res[nrefs]);
					ref_res[nrefs].sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
					ref_res[nrefs].codedExtent.width = s->av1.slot[tex].width;
					ref_res[nrefs].codedExtent.height = s->av1.slot[tex].height;
					ref_res[nrefs].baseArrayLayer = medvk_dev.av1_separate_refs ? 0u : (uint32_t)tex;
					ref_res[nrefs].imageViewBinding =
						medvk_dev.av1_separate_refs ? s->slot[tex].view : s->dpb_view;

					memset(&ref_slots[nrefs], 0, sizeof ref_slots[nrefs]);
					ref_slots[nrefs].sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
					ref_slots[nrefs].pNext = &ref_dpb_infos[nrefs];
					ref_slots[nrefs].slotIndex = (int32_t)tex;
					ref_slots[nrefs].pPictureResource = &ref_res[nrefs];
					nrefs++;
				}
			}
		}
	}

	/* Setup slot */
	memset(&setup_ref_info, 0, sizeof setup_ref_info);
	setup_ref_info.flags.disable_frame_end_update_cdf = fh->disable_frame_end_update_cdf ? 1u : 0u;
	setup_ref_info.flags.segmentation_enabled = fh->seg_enabled ? 1u : 0u;
	setup_ref_info.frame_type = (uint8_t)fh->frame_type;
	setup_ref_info.RefFrameSignBias = w->ref_frame_sign_bias;
	setup_ref_info.OrderHint = (uint8_t)fh->order_hint;
	memcpy(setup_ref_info.SavedOrderHints, std_pic.OrderHints, 8);

	memset(&setup_dpb_info, 0, sizeof setup_dpb_info);
	setup_dpb_info.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_AV1_DPB_SLOT_INFO_KHR;
	setup_dpb_info.pStdReferenceInfo = &setup_ref_info;

	memset(&setup_res, 0, sizeof setup_res);
	setup_res.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	setup_res.codedExtent.width = fh->frame_width;
	setup_res.codedExtent.height = fh->frame_height;
	setup_res.baseArrayLayer = medvk_dev.av1_separate_refs ? 0u : (uint32_t)w->cur_slot;
	setup_res.imageViewBinding = medvk_dev.av1_separate_refs ? s->slot[w->cur_slot].view : s->dpb_view;

	memset(&setup_slot, 0, sizeof setup_slot);
	setup_slot.sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
	setup_slot.pNext = &setup_dpb_info;
	setup_slot.slotIndex = w->cur_slot;
	setup_slot.pPictureResource = &setup_res;

	if (medvk_dev.av1_coincide) {
		dst_res = setup_res;
	} else {
		memset(&dst_res, 0, sizeof dst_res);
		dst_res.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
		dst_res.codedExtent.width = fh->frame_width;
		dst_res.codedExtent.height = fh->frame_height;
		dst_res.baseArrayLayer = 0;
		dst_res.imageViewBinding = s->dst_view;
	}

	/* Record video decode command buffer */
	if (medvk_dev.pfn_reset_cb(s->dec_cb, 0) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (medvk_dev.pfn_begin_cb(s->dec_cb, &cbi) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	if (s->slot[w->cur_slot].layout != VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbars].oldLayout = s->slot[w->cur_slot].layout;
		bars[nbars].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		bars[nbars].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbars].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbars].image = medvk_dev.av1_separate_refs ? s->slot[w->cur_slot].img : s->dpb_img;
		bars[nbars].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbars].subresourceRange.levelCount = 1;
		bars[nbars].subresourceRange.baseArrayLayer = medvk_dev.av1_separate_refs ? 0u : (uint32_t)w->cur_slot;
		bars[nbars].subresourceRange.layerCount = 1;
		bars[nbars].dstAccessMask = VK_ACCESS_MEMORY_WRITE_BIT | VK_ACCESS_MEMORY_READ_BIT;
		s->slot[w->cur_slot].layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		nbars++;
	}
	if (!medvk_dev.av1_coincide && s->dst_layout != VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR) {
		memset(&bars[nbars], 0, sizeof bars[nbars]);
		bars[nbars].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbars].oldLayout = s->dst_layout;
		bars[nbars].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		bars[nbars].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbars].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbars].image = s->dst_img;
		bars[nbars].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbars].subresourceRange.levelCount = 1;
		bars[nbars].subresourceRange.layerCount = 1;
		bars[nbars].dstAccessMask = VK_ACCESS_MEMORY_WRITE_BIT;
		s->dst_layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		nbars++;
	}
	if (nbars)
		medvk_dev.pfn_barrier(s->dec_cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
				      VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, NULL, 0, NULL, nbars, bars);

	for (i = 0; i < nrefs; i++)
		begin_slots[i] = ref_slots[i];
	begin_slots[nrefs] = setup_slot;
	begin_slots[nrefs].slotIndex = -1; /* setup slot bound inactive at BeginVideoCoding */

	memset(&bci, 0, sizeof bci);
	bci.sType = VK_STRUCTURE_TYPE_VIDEO_BEGIN_CODING_INFO_KHR;
	bci.videoSession = s->vsess;
	bci.videoSessionParameters = s->vparams;
	bci.referenceSlotCount = nrefs + 1u;
	bci.pReferenceSlots = begin_slots;
	medvk_dev.pfn_begin_vid(s->dec_cb, &bci);

	if (!s->session_reset) {
		VkVideoCodingControlInfoKHR ctrl;
		memset(&ctrl, 0, sizeof ctrl);
		ctrl.sType = VK_STRUCTURE_TYPE_VIDEO_CODING_CONTROL_INFO_KHR;
		ctrl.flags = VK_VIDEO_CODING_CONTROL_RESET_BIT_KHR;
		medvk_dev.pfn_ctrl_vid(s->dec_cb, &ctrl);
		s->session_reset = 1;
	}

	memset(&dec_info, 0, sizeof dec_info);
	dec_info.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_INFO_KHR;
	dec_info.pNext = &av1_pic;
	dec_info.srcBuffer = s->bs_buf;
	dec_info.srcBufferOffset = 0;
	dec_info.srcBufferRange = bs_range;
	dec_info.dstPictureResource = dst_res;
	dec_info.pSetupReferenceSlot = &setup_slot;
	dec_info.referenceSlotCount = nrefs;
	dec_info.pReferenceSlots = nrefs ? ref_slots : NULL;
	medvk_dev.pfn_decode_vid(s->dec_cb, &dec_info);

	memset(&eci, 0, sizeof eci);
	eci.sType = VK_STRUCTURE_TYPE_VIDEO_END_CODING_INFO_KHR;
	medvk_dev.pfn_end_vid(s->dec_cb, &eci);

	if (medvk_dev.pfn_end_cb(s->dec_cb) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->dec_cb;
	if (medvk_dev.pfn_reset_fences(medvk_dev.dev, 1, &s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_q_submit(medvk_dev.dec_q, 1, &si, s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_wait_fences(medvk_dev.dev, 1, &s->fence, VK_TRUE, 5000000000ULL) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	med_av1_commit_dpb(&s->av1);
	s->disp_w = fh->frame_width;
	s->disp_h = fh->frame_height;
	s->crop_x = 0;
	s->crop_y = 0;
	if (w->out_slot >= 0) {
		r = medvk_readback_to_outq(s, w->out_slot, 0, (int32_t)s->av1.next_pts, s->av1.slot[w->out_slot].pts);
		if (r < 0)
			return r;
		if (!medvk_dev.av1_coincide && fh->showable_frame) {
			struct medvk_out *cslot = &s->av1_cache[w->cur_slot];
			if (cslot->cap < s->rb_cap) {
				uint8_t *p = (uint8_t *)realloc(cslot->data, s->rb_cap);
				if (!p)
					return CTIL_MEDIA_INVALID;
				cslot->data = p;
				cslot->cap = s->rb_cap;
			}
			memcpy(cslot->data, s->rb_map, s->rb_cap);
			cslot->pitch = s->rb_pitch;
			cslot->disp_w = s->disp_w;
			cslot->disp_h = s->disp_h;
			cslot->coded_h = s->coded_h;
			cslot->crop_x = 0;
			cslot->crop_y = 0;
			cslot->pts = s->av1.slot[w->out_slot].pts;
			cslot->range = s->av1.sh.cc_color_range ? CTIL_MEDIA_RANGE_FULL : CTIL_MEDIA_RANGE_LIMITED;
			cslot->matrix = s->av1.sh.cc_matrix_coefficients == 1u ? CTIL_MEDIA_MATRIX_BT709
				      : (s->av1.sh.cc_matrix_coefficients == 5u || s->av1.sh.cc_matrix_coefficients == 6u)
					      ? CTIL_MEDIA_MATRIX_BT601
				      : (s->av1.sh.cc_matrix_coefficients == 9u || s->av1.sh.cc_matrix_coefficients == 10u)
					      ? CTIL_MEDIA_MATRIX_BT2020 : CTIL_MEDIA_MATRIX_UNKNOWN;
			cslot->used = 1;
		}
	} else if (!medvk_dev.av1_coincide && fh->showable_frame) {
		r = medvk_readback_to_slot(s, &s->av1_cache[w->cur_slot], w->cur_slot,
					   0, medvk_dev.av1_separate_refs,
					   0, (int32_t)s->av1.next_pts, s->av1.slot[w->cur_slot].pts);
		if (r < 0)
			return r;
	}
	return 0;
}

static int medvk_av1_enqueue_cached(struct medvk_stream *s, int slot_idx)
{
	const struct medvk_out *src = &s->av1_cache[slot_idx];
	struct medvk_out *dst = NULL;
	int i;
	if (!src->used || !src->data)
		return CTIL_MEDIA_INVALID;
	for (i = 0; i < MEDVK_OUT_SLOTS; i++) {
		if (!s->outq[i].used) {
			dst = &s->outq[i];
			break;
		}
	}
	if (!dst)
		return CTIL_MEDIA_INVALID;
	if (dst->cap < src->cap) {
		uint8_t *p = (uint8_t *)realloc(dst->data, src->cap);
		if (!p)
			return CTIL_MEDIA_INVALID;
		dst->data = p;
		dst->cap = src->cap;
	}
	memcpy(dst->data, src->data, src->cap);
	dst->pitch = src->pitch;
	dst->disp_w = src->disp_w;
	dst->disp_h = src->disp_h;
	dst->coded_h = src->coded_h;
	dst->crop_x = src->crop_x;
	dst->crop_y = src->crop_y;
	dst->epoch = 0;
	dst->poc = (int32_t)s->av1.next_pts++;
	dst->pts = src->pts;
	dst->range = src->range;
	dst->matrix = src->matrix;
	dst->used = 1;
	return 0;
}

static int32_t medvk_av1_decode(uint32_t h, struct medvk_stream *s, uint32_t n)
{
	uint32_t cursor = 0;
	while (cursor < n) {
		int pr = med_av1_parse_next_frame(&s->av1, s->stage, n, &cursor);
		if (pr == MED_AV1_ERR_UNSUPPORTED)
			return CTIL_MEDIA_UNBUILT;
		if (pr < 0)
			return CTIL_MEDIA_INVALID;
		if (pr == 0)
			break;
		if (s->av1.work.has_decode) {
			int r = medvk_submit_av1(s, s->stage);
			if (r < 0)
				return r;
		} else if (s->av1.work.show_existing && s->av1.work.out_slot >= 0) {
			int r;
			if (medvk_dev.av1_coincide) {
				const struct med_av1_slot *sl = &s->av1.slot[s->av1.work.out_slot];
				s->disp_w = sl->width;
				s->disp_h = sl->height;
				s->crop_x = 0;
				s->crop_y = 0;
				r = medvk_readback_to_outq(s, s->av1.work.out_slot,
							   0, (int32_t)s->av1.next_pts++, sl->pts);
			} else {
				r = medvk_av1_enqueue_cached(s, s->av1.work.out_slot);
			}
			if (r < 0)
				return r;
		}
	}
	if (medvk_outq_count(s) > 0)
		return medvk_emit_next_out(h, s);
	return 0;
}

#endif /* VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME */

/* ---- VP9 Vulkan Video decode (VK_KHR_video_decode_vp9) ---- */
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
static void medvk_vp9_clear_cache(struct medvk_stream *s)
{
	int i;
	for (i = 0; i < 9; i++)
		s->vp9_cache[i].used = 0;
}

static void medvk_vp9_free_cache(struct medvk_stream *s)
{
	int i;
	for (i = 0; i < 9; i++) {
		free(s->vp9_cache[i].data);
		memset(&s->vp9_cache[i], 0, sizeof s->vp9_cache[i]);
	}
}

static int medvk_vp9_emit_cached(struct medvk_stream *s, int slot_idx, int64_t pts)
{
	const struct medvk_out *src;
	struct medvk_out *o = NULL;
	uint32_t bytes;
	int i;
	if (slot_idx < 0 || slot_idx >= 9 || !s->vp9_cache[slot_idx].used)
		return CTIL_MEDIA_INVALID;
	src = &s->vp9_cache[slot_idx];
	for (i = 0; i < MEDVK_OUT_SLOTS; i++) {
		if (!s->outq[i].used) {
			o = &s->outq[i];
			break;
		}
	}
	if (!o)
		return CTIL_MEDIA_INVALID;
	bytes = src->pitch * src->coded_h + src->pitch * (src->coded_h / 2u);
	if (o->cap < bytes) {
		uint8_t *p = (uint8_t *)realloc(o->data, bytes);
		if (!p)
			return CTIL_MEDIA_INVALID;
		o->data = p;
		o->cap = bytes;
	}
	memcpy(o->data, src->data, bytes);
	o->pitch = src->pitch;
	o->disp_w = src->disp_w;
	o->disp_h = src->disp_h;
	o->coded_h = src->coded_h;
	o->crop_x = src->crop_x;
	o->crop_y = src->crop_y;
	o->epoch = 0;
	o->poc = (int32_t)pts;
	o->pts = pts;
	o->range = src->range;
	o->matrix = src->matrix;
	o->used = 1;
	return 0;
}

static int medvk_vp9_ensure_session(struct medvk_stream *s, uint32_t cw, uint32_t ch, int is_key)
{
	VkVideoDecodeVP9ProfileInfoKHR vp9_prof;
	VkVideoProfileInfoKHR prof;
	VkVideoProfileListInfoKHR plist;
	VkVideoSessionCreateInfoKHR vsci;
	VkVideoSessionMemoryRequirementsKHR mreqs[8];
	VkBindVideoSessionMemoryInfoKHR binds[8];
	uint32_t nm = 8, m, gw, gh, aw, ah, i;
	VkImageUsageFlags dpb_usage;
	gw = medvk_dev.vp9_caps.pictureAccessGranularity.width;
	gh = medvk_dev.vp9_caps.pictureAccessGranularity.height;
	aw = medvk_align_up(cw, gw > 16u ? gw : 16u);
	ah = medvk_align_up(ch, gh > 16u ? gh : 16u);
	if (cw < medvk_dev.vp9_caps.minCodedExtent.width ||
	    ch < medvk_dev.vp9_caps.minCodedExtent.height ||
	    aw > medvk_dev.vp9_caps.maxCodedExtent.width ||
	    ah > medvk_dev.vp9_caps.maxCodedExtent.height)
		return CTIL_MEDIA_UNBUILT;
	if (s->vsess) {
		if (s->coded_w >= aw && s->coded_h >= ah)
			return 0;
		if (!is_key)
			return CTIL_MEDIA_UNBUILT;
		medvk_free_session(s);
		medvk_vp9_clear_cache(s);
	}
	memset(&vp9_prof, 0, sizeof vp9_prof);
	vp9_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_VP9_PROFILE_INFO_KHR;
	vp9_prof.stdProfile = STD_VIDEO_VP9_PROFILE_0;
	memset(&prof, 0, sizeof prof);
	prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
	prof.pNext = &vp9_prof;
	prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_VP9_BIT_KHR;
	prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
	prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	memset(&plist, 0, sizeof plist);
	plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
	plist.profileCount = 1;
	plist.pProfiles = &prof;

	memset(&vsci, 0, sizeof vsci);
	vsci.sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_CREATE_INFO_KHR;
	vsci.queueFamilyIndex = medvk_dev.dec_qfam;
	vsci.pVideoProfile = &prof;
	vsci.pictureFormat = medvk_dev.vp9_dst_fmt.format;
	vsci.maxCodedExtent.width = aw;
	vsci.maxCodedExtent.height = ah;
	vsci.referencePictureFormat = medvk_dev.vp9_dpb_fmt.format;
	vsci.maxDpbSlots = s->dpb_slots;
	vsci.maxActiveReferencePictures = s->max_active_refs;
	vsci.pStdHeaderVersion = &medvk_dev.vp9_caps.stdHeaderVersion;
	if (medvk_dev.pfn_create_vsess(medvk_dev.dev, &vsci, NULL, &s->vsess) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(mreqs, 0, sizeof mreqs);
	for (m = 0; m < 8; m++)
		mreqs[m].sType = VK_STRUCTURE_TYPE_VIDEO_SESSION_MEMORY_REQUIREMENTS_KHR;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, NULL);
	if (nm > 8)
		nm = 8;
	medvk_dev.pfn_vsess_mem_req(medvk_dev.dev, s->vsess, &nm, mreqs);
	for (m = 0; m < nm; m++) {
		VkMemoryAllocateInfo mai;
		int mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits,
					     VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
		if (mt < 0)
			mt = medvk_find_mem_type(mreqs[m].memoryRequirements.memoryTypeBits, 0);
		if (mt < 0)
			return CTIL_MEDIA_INVALID;
		memset(&mai, 0, sizeof mai);
		mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
		mai.allocationSize = mreqs[m].memoryRequirements.size;
		mai.memoryTypeIndex = (uint32_t)mt;
		if (medvk_dev.pfn_alloc_mem(medvk_dev.dev, &mai, NULL, &s->vsess_mem[m]) != VK_SUCCESS)
			return CTIL_MEDIA_INVALID;
		memset(&binds[m], 0, sizeof binds[m]);
		binds[m].sType = VK_STRUCTURE_TYPE_BIND_VIDEO_SESSION_MEMORY_INFO_KHR;
		binds[m].memoryBindIndex = mreqs[m].memoryBindIndex;
		binds[m].memory = s->vsess_mem[m];
		binds[m].memoryOffset = 0;
		binds[m].memorySize = mreqs[m].memoryRequirements.size;
	}
	s->vsess_mem_n = nm;
	if (nm > 0 && medvk_dev.pfn_bind_vsess_mem(medvk_dev.dev, s->vsess, nm, binds) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	dpb_usage = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR;
	if (medvk_dev.vp9_coincide)
		dpb_usage |= VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
	if (medvk_dev.vp9_separate_refs) {
		for (i = 0; i < s->dpb_slots; i++) {
			if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.vp9_dpb_fmt, dpb_usage, &plist,
						&s->slot[i].img, &s->slot[i].mem, &s->slot[i].view) < 0)
				return CTIL_MEDIA_INVALID;
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
		}
	} else {
		if (medvk_make_nv12_img(aw, ah, s->dpb_slots, &medvk_dev.vp9_dpb_fmt, dpb_usage, &plist,
					&s->dpb_img, &s->dpb_mem, &s->dpb_view) < 0)
			return CTIL_MEDIA_INVALID;
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	if (!medvk_dev.vp9_coincide) {
		if (medvk_make_nv12_img(aw, ah, 1, &medvk_dev.vp9_dst_fmt,
					VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
					&plist, &s->dst_img, &s->dst_mem, &s->dst_view) < 0)
			return CTIL_MEDIA_INVALID;
		s->dst_layout = VK_IMAGE_LAYOUT_UNDEFINED;
	}
	s->bs_cap = MEDVK_BITSTREAM_CAP;
	if (medvk_make_buf(s->bs_cap, VK_BUFFER_USAGE_VIDEO_DECODE_SRC_BIT_KHR, &plist, 0, NULL,
			   &s->bs_buf, &s->bs_mem, &s->bs_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->rb_pitch = medvk_align_up(aw, 64);
	s->rb_cap = s->rb_pitch * ah + s->rb_pitch * (ah / 2u);
	if (medvk_make_buf(s->rb_cap, VK_BUFFER_USAGE_TRANSFER_DST_BIT, NULL, 1, &s->rb_coherent,
			   &s->rb_buf, &s->rb_mem, &s->rb_map) < 0)
		return CTIL_MEDIA_INVALID;
	s->coded_w = aw;
	s->coded_h = ah;
	s->session_reset = 0;
	return 0;
}

static int medvk_vp9_submit(struct medvk_stream *s, const struct med_vp9_work *w)
{
	const struct mfmt_vp9_frame_header *h = &w->hdr;
	StdVideoVP9ColorConfig cc;
	StdVideoVP9LoopFilter lf;
	StdVideoVP9Segmentation seg;
	StdVideoDecodeVP9PictureInfo std_pic;
	VkVideoDecodeVP9PictureInfoKHR vp9_pic;
	VkVideoPictureResourceInfoKHR ref_res[3];
	VkVideoReferenceSlotInfoKHR ref_slots[4];
	VkVideoPictureResourceInfoKHR setup_res;
	VkVideoReferenceSlotInfoKHR setup_slot;
	VkImageMemoryBarrier bars[2];
	VkCommandBufferBeginInfo cbi;
	VkVideoBeginCodingInfoKHR begin_info;
	VkVideoDecodeInfoKHR dec_info;
	VkVideoEndCodingInfoKHR end_info;
	VkSubmitInfo si;
	uint32_t nref = 0, nslot_begin = 0, nbar = 0, bs_range;
	int i, j;
	struct medvk_slot *cur = &s->slot[w->cur_slot];

	{
		int r = medvk_vp9_ensure_session(s, (uint32_t)h->frame_width, (uint32_t)h->frame_height,
						 h->frame_type == 0);
		if (r < 0)
			return r;
	}

	bs_range = medvk_align_up(w->bs_len, (uint32_t)medvk_dev.vp9_caps.minBitstreamBufferSizeAlignment);
	if (bs_range > s->bs_cap)
		return CTIL_MEDIA_INVALID;
	memcpy(s->bs_map, w->bs_data, w->bs_len);
	if (bs_range > w->bs_len)
		memset(s->bs_map + w->bs_len, 0, bs_range - w->bs_len);

	memset(&cc, 0, sizeof cc);
	cc.flags.color_range = (uint32_t)(h->color_range & 1);
	cc.BitDepth = (uint8_t)h->bit_depth;
	cc.subsampling_x = (uint8_t)h->subsampling_x;
	cc.subsampling_y = (uint8_t)h->subsampling_y;
	cc.color_space = (StdVideoVP9ColorSpace)h->color_space;

	memset(&lf, 0, sizeof lf);
	lf.flags.loop_filter_delta_enabled = (uint32_t)(h->loop_filter_delta_enabled & 1);
	lf.flags.loop_filter_delta_update = (uint32_t)(h->loop_filter_delta_update & 1);
	lf.loop_filter_level = (uint8_t)h->loop_filter_level;
	lf.loop_filter_sharpness = (uint8_t)h->loop_filter_sharpness;
	lf.update_ref_delta = (uint8_t)(h->update_ref_delta & 0xF);
	memcpy(lf.loop_filter_ref_deltas, w->lf_ref_deltas, 4);
	lf.update_mode_delta = (uint8_t)(h->update_mode_delta & 0x3);
	memcpy(lf.loop_filter_mode_deltas, w->lf_mode_deltas, 2);

	memset(&seg, 0, sizeof seg);
	seg.flags.segmentation_update_map = (uint32_t)(h->segmentation_update_map & 1);
	seg.flags.segmentation_temporal_update = (uint32_t)(h->segmentation_temporal_update & 1);
	seg.flags.segmentation_update_data = (uint32_t)(h->segmentation_update_data & 1);
	seg.flags.segmentation_abs_or_delta_update = (uint32_t)(w->seg_abs_delta & 1);
	memcpy(seg.segmentation_tree_probs, w->seg_tree_probs, 7);
	memcpy(seg.segmentation_pred_prob, w->seg_pred_probs, 3);
	memcpy(seg.FeatureEnabled, w->seg_feature_mask, 8);
	memcpy(seg.FeatureData, w->seg_feature_data, sizeof seg.FeatureData);

	memset(&std_pic, 0, sizeof std_pic);
	std_pic.flags.error_resilient_mode = (uint32_t)(h->error_resilient_mode & 1);
	std_pic.flags.intra_only = (uint32_t)(h->intra_only & 1);
	std_pic.flags.allow_high_precision_mv = (uint32_t)(h->allow_high_precision_mv & 1);
	std_pic.flags.refresh_frame_context = (uint32_t)(h->refresh_frame_context & 1);
	std_pic.flags.frame_parallel_decoding_mode = (uint32_t)(h->frame_parallel_decoding_mode & 1);
	std_pic.flags.segmentation_enabled = (uint32_t)(h->segmentation_enabled & 1);
	std_pic.flags.show_frame = (uint32_t)(h->show_frame & 1);
	std_pic.flags.UsePrevFrameMvs = (uint32_t)(w->use_prev_frame_mvs & 1);
	std_pic.profile = (StdVideoVP9Profile)h->profile;
	std_pic.frame_type = h->frame_type ? STD_VIDEO_VP9_FRAME_TYPE_NON_KEY : STD_VIDEO_VP9_FRAME_TYPE_KEY;
	std_pic.frame_context_idx = (uint8_t)(h->frame_context_idx & 3);
	std_pic.reset_frame_context = w->reset_frame_context;
	std_pic.refresh_frame_flags = (uint8_t)(h->refresh_frame_flags & 0xFF);
	std_pic.ref_frame_sign_bias_mask =
		(uint8_t)(((h->ref_frame_sign_bias[0] & 1) << 1) |
			  ((h->ref_frame_sign_bias[1] & 1) << 2) |
			  ((h->ref_frame_sign_bias[2] & 1) << 3));
	std_pic.interpolation_filter = (StdVideoVP9InterpolationFilter)h->interpolation_filter;
	std_pic.base_q_idx = (uint8_t)h->base_q_idx;
	std_pic.delta_q_y_dc = (int8_t)h->delta_q_y_dc;
	std_pic.delta_q_uv_dc = (int8_t)h->delta_q_uv_dc;
	std_pic.delta_q_uv_ac = (int8_t)h->delta_q_uv_ac;
	std_pic.tile_cols_log2 = (uint8_t)h->tile_cols_log2;
	std_pic.tile_rows_log2 = (uint8_t)h->tile_rows_log2;
	std_pic.pColorConfig = &cc;
	std_pic.pLoopFilter = &lf;
	std_pic.pSegmentation = h->segmentation_enabled ? &seg : NULL;

	memset(ref_res, 0, sizeof ref_res);
	memset(ref_slots, 0, sizeof ref_slots);
	for (i = 0; i < 3; i++) {
		int rs = w->active_ref_slots[i];
		int dup = 0;
		if (rs < 0 || rs >= (int)s->dpb_slots)
			continue;
		for (j = 0; j < (int)nref; j++)
			if (ref_slots[j].slotIndex == rs)
				dup = 1;
		if (dup)
			continue;
		ref_res[nref].sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
		ref_res[nref].codedExtent.width = s->vp9.slot[rs].width;
		ref_res[nref].codedExtent.height = s->vp9.slot[rs].height;
		ref_res[nref].baseArrayLayer = medvk_dev.vp9_separate_refs ? 0u : (uint32_t)rs;
		ref_res[nref].imageViewBinding = medvk_dev.vp9_separate_refs ? s->slot[rs].view : s->dpb_view;
		ref_slots[nref].sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
		ref_slots[nref].slotIndex = rs;
		ref_slots[nref].pPictureResource = &ref_res[nref];
		nref++;
	}

	memset(&setup_res, 0, sizeof setup_res);
	setup_res.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	setup_res.codedExtent.width = (uint32_t)h->frame_width;
	setup_res.codedExtent.height = (uint32_t)h->frame_height;
	setup_res.baseArrayLayer = medvk_dev.vp9_separate_refs ? 0u : (uint32_t)w->cur_slot;
	setup_res.imageViewBinding = medvk_dev.vp9_separate_refs ? cur->view : s->dpb_view;

	memset(&setup_slot, 0, sizeof setup_slot);
	setup_slot.sType = VK_STRUCTURE_TYPE_VIDEO_REFERENCE_SLOT_INFO_KHR;
	setup_slot.slotIndex = w->cur_slot;
	setup_slot.pPictureResource = &setup_res;

	nslot_begin = nref;
	ref_slots[nslot_begin] = setup_slot;
	ref_slots[nslot_begin].slotIndex = -1;
	nslot_begin++;

	if (medvk_dev.pfn_reset_cb(s->dec_cb, 0) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	memset(&cbi, 0, sizeof cbi);
	cbi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
	cbi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
	if (medvk_dev.pfn_begin_cb(s->dec_cb, &cbi) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	if (cur->layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = medvk_dev.vp9_separate_refs ? cur->img : s->dpb_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.baseArrayLayer = medvk_dev.vp9_separate_refs ? 0u : (uint32_t)w->cur_slot;
		bars[nbar].subresourceRange.layerCount = 1;
		cur->layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DPB_KHR;
		nbar++;
	}
	if (!medvk_dev.vp9_coincide && s->dst_layout == VK_IMAGE_LAYOUT_UNDEFINED) {
		memset(&bars[nbar], 0, sizeof bars[nbar]);
		bars[nbar].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
		bars[nbar].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
		bars[nbar].newLayout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		bars[nbar].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
		bars[nbar].image = s->dst_img;
		bars[nbar].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
		bars[nbar].subresourceRange.levelCount = 1;
		bars[nbar].subresourceRange.layerCount = 1;
		s->dst_layout = VK_IMAGE_LAYOUT_VIDEO_DECODE_DST_KHR;
		nbar++;
	}
	if (nbar > 0) {
		medvk_dev.pfn_barrier(s->dec_cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
				      VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0, 0, NULL, 0, NULL, nbar, bars);
	}

	memset(&begin_info, 0, sizeof begin_info);
	begin_info.sType = VK_STRUCTURE_TYPE_VIDEO_BEGIN_CODING_INFO_KHR;
	begin_info.videoSession = s->vsess;
	begin_info.videoSessionParameters = VK_NULL_HANDLE;
	begin_info.referenceSlotCount = nslot_begin;
	begin_info.pReferenceSlots = ref_slots;
	medvk_dev.pfn_begin_vid(s->dec_cb, &begin_info);

	if (!s->session_reset) {
		VkVideoCodingControlInfoKHR ctrl;
		memset(&ctrl, 0, sizeof ctrl);
		ctrl.sType = VK_STRUCTURE_TYPE_VIDEO_CODING_CONTROL_INFO_KHR;
		ctrl.flags = VK_VIDEO_CODING_CONTROL_RESET_BIT_KHR;
		medvk_dev.pfn_ctrl_vid(s->dec_cb, &ctrl);
		s->session_reset = 1;
	}

	memset(&vp9_pic, 0, sizeof vp9_pic);
	vp9_pic.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_VP9_PICTURE_INFO_KHR;
	vp9_pic.pStdPictureInfo = &std_pic;
	for (i = 0; i < 3; i++)
		vp9_pic.referenceNameSlotIndices[i] = w->active_ref_slots[i];
	vp9_pic.uncompressedHeaderOffset = 0;
	vp9_pic.compressedHeaderOffset = (uint32_t)h->uncompressed_header_size;
	vp9_pic.tilesOffset = (uint32_t)(h->uncompressed_header_size + h->header_size_in_bytes);

	memset(&dec_info, 0, sizeof dec_info);
	dec_info.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_INFO_KHR;
	dec_info.pNext = &vp9_pic;
	dec_info.srcBuffer = s->bs_buf;
	dec_info.srcBufferOffset = 0;
	dec_info.srcBufferRange = bs_range;
	dec_info.dstPictureResource.sType = VK_STRUCTURE_TYPE_VIDEO_PICTURE_RESOURCE_INFO_KHR;
	dec_info.dstPictureResource.codedExtent.width = (uint32_t)h->frame_width;
	dec_info.dstPictureResource.codedExtent.height = (uint32_t)h->frame_height;
	dec_info.dstPictureResource.baseArrayLayer = medvk_dev.vp9_coincide ? setup_res.baseArrayLayer : 0u;
	dec_info.dstPictureResource.imageViewBinding = medvk_dev.vp9_coincide ? setup_res.imageViewBinding : s->dst_view;
	dec_info.pSetupReferenceSlot = &setup_slot;
	dec_info.referenceSlotCount = nref;
	dec_info.pReferenceSlots = nref ? ref_slots : NULL;
	medvk_dev.pfn_decode_vid(s->dec_cb, &dec_info);

	memset(&end_info, 0, sizeof end_info);
	end_info.sType = VK_STRUCTURE_TYPE_VIDEO_END_CODING_INFO_KHR;
	medvk_dev.pfn_end_vid(s->dec_cb, &end_info);
	if (medvk_dev.pfn_end_cb(s->dec_cb) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;

	memset(&si, 0, sizeof si);
	si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
	si.commandBufferCount = 1;
	si.pCommandBuffers = &s->dec_cb;
	if (medvk_dev.pfn_reset_fences(medvk_dev.dev, 1, &s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_q_submit(medvk_dev.dec_q, 1, &si, s->fence) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	if (medvk_dev.pfn_wait_fences(medvk_dev.dev, 1, &s->fence, VK_TRUE, 5000000000ULL) != VK_SUCCESS)
		return CTIL_MEDIA_INVALID;
	return 0;
}

static int32_t medvk_vp9_decode(uint32_t h, struct medvk_stream *s, uint32_t n)
{
	const uint8_t *bs = NULL;
	uint32_t bs_len = 0, last_inv = 0;
	uint32_t sf_off[8], sf_len[8];
	int is_snxv = 0, nf, fi, last_out = -1;

	med_vp9_strip_snxv(s->stage, n, &bs, &bs_len, &is_snxv, &last_inv);
	nf = med_vp9_split_superframe(bs, bs_len, sf_off, sf_len);
	if (nf <= 0)
		return CTIL_MEDIA_INVALID;
	for (fi = 0; fi < nf; fi++) {
		struct med_vp9_work w;
		int r = med_vp9_parse_and_pack(&s->vp9, bs + sf_off[fi], sf_len[fi], is_snxv, last_inv,
					       (int)s->nvdec_order, &w);
		if (r == MED_VP9_UNSUPPORTED)
			return CTIL_MEDIA_UNBUILT;
		if (r < 0)
			return CTIL_MEDIA_INVALID;
		if (w.needs_submit) {
			r = medvk_vp9_submit(s, &w);
			if (r < 0)
				return r;
			med_vp9_commit(&s->vp9, &w);
			if (!medvk_dev.vp9_coincide) {
				s->disp_w = s->vp9.slot[w.cur_slot].width;
				s->disp_h = s->vp9.slot[w.cur_slot].height;
				s->crop_x = 0;
				s->crop_y = 0;
				if (medvk_readback_to_slot(s, &s->vp9_cache[w.cur_slot], w.cur_slot, 0,
							   medvk_dev.vp9_separate_refs, 0,
							   (int32_t)s->vp9.slot[w.cur_slot].pts,
							   s->vp9.slot[w.cur_slot].pts) < 0)
					return CTIL_MEDIA_INVALID;
			}
		} else {
			med_vp9_commit(&s->vp9, &w);
		}
		if (w.out_slot >= 0)
			last_out = w.out_slot;
	}
	if (last_out >= 0) {
		if (!medvk_dev.vp9_coincide) {
			if (medvk_vp9_emit_cached(s, last_out, s->vp9.slot[last_out].pts) < 0)
				return CTIL_MEDIA_INVALID;
			return medvk_emit_next_out(h, s);
		}
		s->disp_w = s->vp9.slot[last_out].width;
		s->disp_h = s->vp9.slot[last_out].height;
		s->crop_x = 0;
		s->crop_y = 0;
		if (medvk_readback_to_outq(s, last_out, 0, (int32_t)s->vp9.slot[last_out].pts,
					   s->vp9.slot[last_out].pts) < 0)
			return CTIL_MEDIA_INVALID;
		return medvk_emit_next_out(h, s);
	}
	return 0;
}
#endif /* VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME */

/* ---- mediab_* interface (called by tools/ctil/resolute/media/media.c) ---- */

int32_t CTIL_N(mediab_open)(uint32_t h, uint32_t codec, const uint8_t *extra, uint32_t n,
			    uint32_t align, uint32_t channels, uint32_t rate)
{
	struct medvk_stream *s = &medvk_st[h];
	(void)extra;
	(void)n;
	(void)channels;
	(void)rate;
	memset(s, 0, sizeof *s);
	/* align == 1 selects decode-order NVDEC VP9 streams ("SNXV") carrying an external
	 * 0xEA0-byte probability table unsupported by VK_KHR_video_decode_vp9; decline so
	 * :media-hw falls back to the software VP9 decoder. */
	if (codec == CTIL_MEDIA_VP9 && align == 1u)
		return CTIL_MEDIA_UNBUILT;
	medvk_init_device();

	if (!medvk_dev.ready)
		return CTIL_MEDIA_UNBUILT;
	{
		int ok = (codec == CTIL_MEDIA_H264);
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
		if (codec == CTIL_MEDIA_H265 && medvk_dev.h265_ready)
			ok = 1;
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
		if (codec == CTIL_MEDIA_AV1 && medvk_dev.av1_ready)
			ok = 1;
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
		if (codec == CTIL_MEDIA_VP9 && (medvk_dev.caps & MEDVK_CAP_VP9) && medvk_dev.vp9_ok)
			ok = 1;
#endif
		if (!ok)
			return CTIL_MEDIA_UNBUILT;
	}

	{
		VkCommandBufferAllocateInfo cbai;
		VkFenceCreateInfo fci;
		memset(&cbai, 0, sizeof cbai);
		cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
		cbai.commandPool = medvk_dev.dec_pool;
		cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
		cbai.commandBufferCount = 1;
		if (medvk_dev.pfn_alloc_cb(medvk_dev.dev, &cbai, &s->dec_cb) != VK_SUCCESS)
			return CTIL_MEDIA_UNBUILT;
		cbai.commandPool = medvk_dev.xfer_pool;
		if (medvk_dev.pfn_alloc_cb(medvk_dev.dev, &cbai, &s->xfer_cb) != VK_SUCCESS) {
			medvk_dev.pfn_free_cb(medvk_dev.dev, medvk_dev.dec_pool, 1, &s->dec_cb);
			s->dec_cb = VK_NULL_HANDLE;
			return CTIL_MEDIA_UNBUILT;
		}
		memset(&fci, 0, sizeof fci);
		fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
		if (medvk_dev.pfn_create_fence(medvk_dev.dev, &fci, NULL, &s->fence) != VK_SUCCESS) {
			medvk_dev.pfn_free_cb(medvk_dev.dev, medvk_dev.xfer_pool, 1, &s->xfer_cb);
			medvk_dev.pfn_free_cb(medvk_dev.dev, medvk_dev.dec_pool, 1, &s->dec_cb);
			s->xfer_cb = VK_NULL_HANDLE;
			s->dec_cb = VK_NULL_HANDLE;
			return CTIL_MEDIA_UNBUILT;
		}
	}
	s->active = 1;
	s->codec = codec;
	s->nvdec_order = (align == 1) ? 1u : 0u;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (codec == CTIL_MEDIA_H265) {
		med_hevc_init(&s->hevc);
		s->dpb_slots = medvk_dev.h265_caps.maxDpbSlots < MEDVK_MAX_DPB_SLOTS
			     ? medvk_dev.h265_caps.maxDpbSlots : MEDVK_MAX_DPB_SLOTS;
		s->hevc.max_slots = (int)s->dpb_slots;
		s->max_active_refs = medvk_dev.h265_caps.maxActiveReferencePictures < 16u
				   ? medvk_dev.h265_caps.maxActiveReferencePictures : 16u;
	} else
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	if (codec == CTIL_MEDIA_AV1) {
		s->dpb_slots = medvk_dev.av1_caps.maxDpbSlots < MED_AV1_MAX_SLOTS
			     ? medvk_dev.av1_caps.maxDpbSlots : MED_AV1_MAX_SLOTS;
		s->max_active_refs = medvk_dev.av1_caps.maxActiveReferencePictures < MED_AV1_REFS
				   ? medvk_dev.av1_caps.maxActiveReferencePictures : MED_AV1_REFS;
		med_av1_init(&s->av1, s->dpb_slots);
	} else
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	if (codec == CTIL_MEDIA_VP9) {
		s->dpb_slots = medvk_dev.vp9_caps.maxDpbSlots < 9u ? medvk_dev.vp9_caps.maxDpbSlots : 9u;
		s->max_active_refs = medvk_dev.vp9_caps.maxActiveReferencePictures < 3u
				   ? medvk_dev.vp9_caps.maxActiveReferencePictures : 3u;
		med_vp9_init(&s->vp9, (int)s->dpb_slots);
	} else
#endif
	{
		s->dpb_slots = medvk_dev.h264_caps.maxDpbSlots < MEDVK_MAX_DPB_SLOTS
			     ? medvk_dev.h264_caps.maxDpbSlots : MEDVK_MAX_DPB_SLOTS;
		s->max_active_refs = medvk_dev.h264_caps.maxActiveReferencePictures < 16u
				   ? medvk_dev.h264_caps.maxActiveReferencePictures : 16u;
	}
	CTIL_N(media).kind[h] = CTIL_MEDIA_KIND_PICTURE;
	CTIL_N(media).threads[h] = 1;
	return 0;
}

void CTIL_N(mediab_close)(uint32_t h)
{
	struct medvk_stream *s = &medvk_st[h];
	int i;
	if (!s->active)
		return;
	medvk_free_session(s);
	if (medvk_dev.ready) {
		if (s->fence)
			medvk_dev.pfn_destroy_fence(medvk_dev.dev, s->fence, NULL);
		if (s->dec_cb)
			medvk_dev.pfn_free_cb(medvk_dev.dev, medvk_dev.dec_pool, 1, &s->dec_cb);
		if (s->xfer_cb)
			medvk_dev.pfn_free_cb(medvk_dev.dev, medvk_dev.xfer_pool, 1, &s->xfer_cb);
	}
	for (i = 0; i < MEDVK_OUT_SLOTS; i++)
		free(s->outq[i].data);
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	medvk_vp9_free_cache(s);
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	for (i = 0; i < MED_AV1_MAX_SLOTS; i++)
		free(s->av1_cache[i].data);
#endif
	free(s->last_out.data);
	free(s->stage);
	memset(s, 0, sizeof *s);
}

uint8_t *CTIL_N(mediab_room)(uint32_t h, uint32_t n)
{
	struct medvk_stream *s = &medvk_st[h];
	if (n > CTIL_MEDIA_IN_MAX)
		return NULL;
	if (n > s->stage_cap) {
		uint8_t *p = (uint8_t *)realloc(s->stage, (size_t)n + CTIL_MEDIA_PAD);
		if (!p)
			return NULL;
		s->stage = p;
		s->stage_cap = n;
	}
	CTIL_N(media).in[h] = s->stage;
	CTIL_N(media).in_size[h] = s->stage_cap;
	return s->stage;
}

int32_t CTIL_N(mediab_decode)(uint32_t h, uint32_t n)
{
	struct medvk_stream *s = &medvk_st[h];
	const uint8_t *p = s->stage;
	uint32_t at = 0, unit = 0, ulen = 0;
	if (!s->active || !p || n == 0)
		return CTIL_MEDIA_INVALID;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_H265)
		return medvk_hevc_decode(h, s, n);
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_AV1)
		return medvk_av1_decode(h, s, n);
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_VP9)
		return medvk_vp9_decode(h, s, n);
#endif
	while (mfmt_h264_annexb_next(p, n, &at, &unit, &ulen)) {
		struct mfmt_bits b;
		struct mfmt_h264_nal_unit nu;
		if (ulen == 0)
			continue;
		medvk_bits_init(&b, p + unit, ulen);
		memset(&nu, 0, sizeof nu);
		if (mfmt_h264_nal_unit(&b, &nu) < 0 || nu.forbidden_zero_bit)
			return CTIL_MEDIA_INVALID;
		if (nu.nal_unit_type == 7) {
			struct mfmt_h264_sps tmp;
			uint32_t sn = ulen > 1 ? (ulen - 1u > 2048u ? 2048u : ulen - 1u) : 0u;
			uint32_t rn;
			if (s->pic_open) {
				int r = medvk_submit_pic(s);
				if (r < 0)
					return r;
			}
			rn = mfmt_h264_nal_unit_unescape(p + unit + 1, sn, s->rbsp);
			medvk_bits_init(&b, s->rbsp, rn);
			memset(&tmp, 0, sizeof tmp);
			if (mfmt_h264_sps(&b, &tmp) < 0 || tmp.seq_parameter_set_id >= 32)
				return CTIL_MEDIA_INVALID;
			s->sps[tmp.seq_parameter_set_id] = tmp;
			s->sps_ok[tmp.seq_parameter_set_id] = 1;
			s->params_dirty = 1;
		} else if (nu.nal_unit_type == 8) {
			struct mfmt_h264_pps tmp;
			uint32_t pn = ulen > 1 ? (ulen - 1u > 2048u ? 2048u : ulen - 1u) : 0u;
			uint32_t rn, sid;
			if (s->pic_open) {
				int r = medvk_submit_pic(s);
				if (r < 0)
					return r;
			}
			rn = mfmt_h264_nal_unit_unescape(p + unit + 1, pn, s->rbsp);
			medvk_bits_init(&b, s->rbsp, rn);
			(void)mfmt_ue(&b);
			sid = mfmt_ue(&b);
			if (sid >= 32 || !s->sps_ok[sid])
				return CTIL_MEDIA_INVALID;
			medvk_bits_init(&b, s->rbsp, rn);
			memset(&tmp, 0, sizeof tmp);
			if (mfmt_h264_pps(&b, (int64_t)s->sps[sid].chroma_format_idc, &tmp) < 0 ||
			    tmp.pic_parameter_set_id >= 256)
				return CTIL_MEDIA_INVALID;
			s->pps[tmp.pic_parameter_set_id] = tmp;
			s->pps_ok[tmp.pic_parameter_set_id] = 1;
			s->params_dirty = 1;
		} else if (nu.nal_unit_type == 1 || nu.nal_unit_type == 5) {
			int r = medvk_parse_slice(h, s, p + unit, ulen, nu.nal_unit_type, nu.nal_ref_idc);
			if (r < 0)
				return r;
		}
	}
	if (s->pic_open) {
		int r = medvk_submit_pic(s);
		if (r < 0)
			return r;
	}
	if (medvk_dev.ready &&
	    (s->nvdec_order || medvk_outq_count(s) > medvk_max_reorder(s) || medvk_has_older_epoch(s)))
		return medvk_emit_next_out(h, s);
	return 0;
}

int32_t CTIL_N(mediab_flush)(uint32_t h)
{
	struct medvk_stream *s = &medvk_st[h];
	if (!s->active)
		return CTIL_MEDIA_UNBUILT;
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_H265)
		return medvk_hevc_flush(h, s);
#endif
#ifdef VK_KHR_VIDEO_DECODE_AV1_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_AV1) {
		if (medvk_next_out(s) >= 0)
			return medvk_emit_next_out(h, s);
		med_av1_init(&s->av1, s->dpb_slots);
		return 0;
	}
#endif
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	if (s->codec == CTIL_MEDIA_VP9) {
		med_vp9_init(&s->vp9, (int)s->dpb_slots);
		medvk_vp9_clear_cache(s);
		return 0;
	}
#endif
	if (s->pic_open) {
		int r = medvk_submit_pic(s);
		if (r < 0)
			return r;
	}
	if (medvk_next_out(s) >= 0)
		return medvk_emit_next_out(h, s);
	/* Stream drained: clear DPB refs for next stream */
	{
		uint32_t i;
		for (i = 0; i < s->dpb_slots; i++)
			s->slot[i].ref = 0;
	}
	return 0;
}

int32_t CTIL_N(mediab_convert)(uint32_t h, uint8_t *dst, uint32_t pitch, uint32_t format)
{
	(void)h;
	(void)dst;
	(void)pitch;
	(void)format;
	return CTIL_MEDIA_INVALID;
}

/* ---- Diagnostics / headless CS-packing test hooks ---- */

uint32_t CTIL_N(medvk_caps)(void)
{
	medvk_init_device();
	return medvk_dev.caps;
}

int CTIL_N(medvk_probe_h264)(void)
{
	medvk_init_device();
	return medvk_dev.ready ? 1 : 0;
}

int CTIL_N(medvk_probe_h265)(void)
{
	medvk_init_device();
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	return (medvk_dev.ready && medvk_dev.h265_ready) ? 1 : 0;
#else
	return 0;
#endif
}

int CTIL_N(medvk_probe_vp9)(void)
{
	medvk_init_device();
#ifdef VK_KHR_VIDEO_DECODE_VP9_EXTENSION_NAME
	return (medvk_dev.ready && medvk_dev.vp9_ok) ? 1 : 0;
#else
	return 0;
#endif
}

/* Headless test helper: pack an mfmt_h265_sps into StdVideoH265ShortTermRefPicSet and return use_delta_flag[rps_idx]. */
uint32_t CTIL_N(medvk_test_hevc_st_rps_use_delta)(const struct mfmt_h265_sps *sps, uint32_t rps_idx)
{
#ifdef VK_KHR_VIDEO_DECODE_H265_EXTENSION_NAME
	StdVideoH265SequenceParameterSet out;
	StdVideoH265DecPicBufMgr dpbm;
	StdVideoH265ProfileTierLevel ptl;
	StdVideoH265ScalingLists sl;
	StdVideoH265ShortTermRefPicSet st_rps[64];
	StdVideoH265LongTermRefPicsSps lt_sps;
	if (!sps || rps_idx >= 64u)
		return 0u;
	medvk_hevc_fill_sps(sps, &out, &dpbm, &ptl, &sl, st_rps, &lt_sps);
	return (uint32_t)st_rps[rps_idx].use_delta_flag;
#else
	(void)sps;
	(void)rps_idx;
	return 0u;
#endif
}

/* Test-only mode switcher (called between closed streams by tests/media/vkvideo.c) so GPUs that
 * support separate reference images and coincide mode can also exercise the single-image layered
 * DPB + distinct output path required by GPUs such as RADV Vega 8. */
int CTIL_N(medvk_test_set_mode)(int force_layered_dpb, int force_distinct_out)
{
	VkVideoDecodeH264ProfileInfoKHR h264_prof;
	VkVideoProfileInfoKHR prof;
	VkVideoProfileListInfoKHR plist;
	VkVideoFormatPropertiesKHR df, of;
	int want_sep, want_coin;
	medvk_init_device();
	if (!medvk_dev.ready)
		return 0;
	want_sep = force_layered_dpb ? 0 : medvk_dev.hw_separate_refs;
	want_coin = force_distinct_out ? 0 : medvk_dev.hw_coincide;
	if (!want_coin && !medvk_dev.hw_distinct)
		return 0;
	memset(&h264_prof, 0, sizeof h264_prof);
	h264_prof.sType = VK_STRUCTURE_TYPE_VIDEO_DECODE_H264_PROFILE_INFO_KHR;
	h264_prof.stdProfileIdc = STD_VIDEO_H264_PROFILE_IDC_HIGH;
	h264_prof.pictureLayout = VK_VIDEO_DECODE_H264_PICTURE_LAYOUT_PROGRESSIVE_KHR;
	memset(&prof, 0, sizeof prof);
	prof.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_INFO_KHR;
	prof.pNext = &h264_prof;
	prof.videoCodecOperation = VK_VIDEO_CODEC_OPERATION_DECODE_H264_BIT_KHR;
	prof.chromaSubsampling = VK_VIDEO_CHROMA_SUBSAMPLING_420_BIT_KHR;
	prof.lumaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	prof.chromaBitDepth = VK_VIDEO_COMPONENT_BIT_DEPTH_8_BIT_KHR;
	memset(&plist, 0, sizeof plist);
	plist.sType = VK_STRUCTURE_TYPE_VIDEO_PROFILE_LIST_INFO_KHR;
	plist.profileCount = 1;
	plist.pProfiles = &prof;
	if (want_coin) {
		VkImageUsageFlags u = VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR |
				      VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
				      VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
		if (medvk_query_vid_fmt(medvk_dev.phys, &plist, u, &df) != 0)
			return 0;
		of = df;
	} else {
		if (medvk_query_vid_fmt(medvk_dev.phys, &plist,
					VK_IMAGE_USAGE_VIDEO_DECODE_DPB_BIT_KHR, &df) != 0)
			return 0;
		if (medvk_query_vid_fmt(medvk_dev.phys, &plist,
					VK_IMAGE_USAGE_VIDEO_DECODE_DST_BIT_KHR |
					VK_IMAGE_USAGE_TRANSFER_SRC_BIT, &of) != 0)
			return 0;
	}
	medvk_dev.separate_refs = want_sep;
	medvk_dev.coincide = want_coin;
	medvk_dev.dpb_fmt = df;
	medvk_dev.dst_fmt = of;
	return 1;
}

int CTIL_N(medvk_headless_parse)(const uint8_t *au, uint32_t n,
				 StdVideoH264SequenceParameterSet *out_sps,
				 StdVideoH264PictureParameterSet *out_pps,
				 StdVideoDecodeH264PictureInfo *out_pic,
				 uint32_t *out_refs, uint32_t *out_slices)
{
	static struct medvk_stream hs;
	static int inited;
	uint32_t at = 0, unit = 0, ulen = 0;
	int saved_ready = medvk_dev.ready;
	if (!inited) {
		memset(&hs, 0, sizeof hs);
		hs.active = 1;
		hs.dpb_slots = MEDVK_MAX_DPB_SLOTS;
		hs.max_active_refs = 16;
		inited = 1;
	}
	if (!au) {
		memset(&hs, 0, sizeof hs);
		hs.active = 1;
		hs.dpb_slots = MEDVK_MAX_DPB_SLOTS;
		hs.max_active_refs = 16;
		return 0;
	}
	medvk_dev.ready = 0;
	while (mfmt_h264_annexb_next(au, n, &at, &unit, &ulen)) {
		struct mfmt_bits b;
		struct mfmt_h264_nal_unit nu;
		if (ulen == 0)
			continue;
		medvk_bits_init(&b, au + unit, ulen);
		memset(&nu, 0, sizeof nu);
		if (mfmt_h264_nal_unit(&b, &nu) < 0 || nu.forbidden_zero_bit) {
			medvk_dev.ready = saved_ready;
			return -1;
		}
		if (nu.nal_unit_type == 7) {
			struct mfmt_h264_sps tmp;
			uint32_t sn = ulen > 1 ? (ulen - 1u > 2048u ? 2048u : ulen - 1u) : 0u;
			uint32_t rn;
			if (hs.pic_open && medvk_submit_pic(&hs) < 0) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
			rn = mfmt_h264_nal_unit_unescape(au + unit + 1, sn, hs.rbsp);
			medvk_bits_init(&b, hs.rbsp, rn);
			memset(&tmp, 0, sizeof tmp);
			if (mfmt_h264_sps(&b, &tmp) < 0 || tmp.seq_parameter_set_id >= 32) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
			hs.sps[tmp.seq_parameter_set_id] = tmp;
			hs.sps_ok[tmp.seq_parameter_set_id] = 1;
		} else if (nu.nal_unit_type == 8) {
			struct mfmt_h264_pps tmp;
			uint32_t pn = ulen > 1 ? (ulen - 1u > 2048u ? 2048u : ulen - 1u) : 0u;
			uint32_t rn, sid;
			if (hs.pic_open && medvk_submit_pic(&hs) < 0) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
			rn = mfmt_h264_nal_unit_unescape(au + unit + 1, pn, hs.rbsp);
			medvk_bits_init(&b, hs.rbsp, rn);
			(void)mfmt_ue(&b);
			sid = mfmt_ue(&b);
			if (sid >= 32 || !hs.sps_ok[sid]) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
			medvk_bits_init(&b, hs.rbsp, rn);
			memset(&tmp, 0, sizeof tmp);
			if (mfmt_h264_pps(&b, (int64_t)hs.sps[sid].chroma_format_idc, &tmp) < 0 ||
			    tmp.pic_parameter_set_id >= 256) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
			hs.pps[tmp.pic_parameter_set_id] = tmp;
			hs.pps_ok[tmp.pic_parameter_set_id] = 1;
		} else if (nu.nal_unit_type == 1 || nu.nal_unit_type == 5) {
			if (medvk_parse_slice(0, &hs, au + unit, ulen, nu.nal_unit_type, nu.nal_ref_idc) < 0) {
				medvk_dev.ready = saved_ready;
				return -1;
			}
		}
	}
	if (hs.pic_open) {
		if (medvk_submit_pic(&hs) < 0) {
			medvk_dev.ready = saved_ready;
			return -1;
		}
		if (out_sps) *out_sps = hs.last_std_sps;
		if (out_pps) *out_pps = hs.last_std_pps;
		if (out_pic) *out_pic = hs.last_std_pic;
		if (out_refs) *out_refs = hs.last_ref_count;
		if (out_slices) *out_slices = hs.last_slice_count;
		medvk_dev.ready = saved_ready;
		return 1;
	}
	medvk_dev.ready = saved_ready;
	return 0;
}
