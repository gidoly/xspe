# Media

The abstract media state (src/lib/media.lisp, tools/ctil/resolute/media) is what a run knows of the codecs the
machines' firmware carried: streams by handle, their staged input, the last decode's output described as data,
and the copies each path made. One back end decodes, chosen when the build is configured (`XSPE_MEDIA_HOST`):
FFmpeg, or the Intel GPU's video engine by command streams of our own (H.264, JPEG), the solver's own decoders later. The back end's calls are
priced as a command ISA (docs/hostisa.md), and each covered codec's bitstream is described as data
(src/lib/mediafmt), from which a build derives what it needs. FFmpeg's decoders are the benchmark the derived ones
are held to.

## Index

* [The state](#the-state)
* [Back ends](#back-ends)
* [Copies](#copies)
* [Decoding into guest memory](#decoding-into-guest-memory)
* [Presenting video](#presenting-video)
* [Which calls block](#which-calls-block)
* [Priced as a command ISA](#priced-as-a-command-isa)
* [Format descriptions](#format-descriptions)
* [Still pictures](#still-pictures)
* [The benchmark](#the-benchmark)
  * [The baseline](#the-baseline)
  * [Pure-Lisp H.264 decoder (`XSPE_MEDIA_HOST=lisp`)](#pure-lisp-h264-decoder-xspe_media_hostlisp)
* [The i915 MFX back end](#the-i915-mfx-back-end)
* [Raw video engines: the plan](#raw-video-engines-the-plan)
* [Deriving codecs](#deriving-codecs)
* [Users](#users)
* [Tests](#tests)
* [Decisions](#decisions)

## The state

`struct ctil_media_state` (media.h) is a structure of arrays by handle, `CTIL_MEDIA_MAX` (16) streams:

- **The stream**: its codec (media.lisp's `MEDIA-`, 0 for a free handle) and kind (audio, picture).
- **The output, as data**, written by the back end at each decode: the layout (`CTIL_ML_`: planar Y'CbCr 4:2:0,
  4:2:2, 4:4:4, 4:4:0, 4:1:1, grey, NV12, RGB, RGBA; s16, s32, float, interleaved or a plane a channel), whose
  planes and subsampling `ctil_media_layouts` says; plane pointers and pitches (`plane[p][h]`, `pitch[p][h]`, by
  plane then stream); the picture's size, colour components and model; its chroma siting ([H273]'s chroma sample
  location: left, centre, top-left), sample range (limited, full) and Y'CbCr matrix (BT.601, BT.709, BT.2020,
  RGB); an audio frame's samples a channel, channels and rate; its timestamp (`pts`: the packet number it came
  from: H.264's B-frames come out in another order than they go in); the packets and outputs counted.
- **The drain** (`draining[h]`): set by the stream's first `host-media-flush`, cleared when one answers 0.
- **The input**: the staging, the back end's memory (`in[h]`, `in_size[h]`), with `CTIL_MEDIA_PAD` (64) zero bytes
  after a packet for a bit reader's overread.
- **The copies**: `copies[path][h]` and `copied[path][h]` (bytes) by path ([Copies](#copies)).

media.c answers the host-media- interface from the state: `host-media-sample` reads a sample in place from the
layout (an s32 or float sample converted to 16 bits there), the size, components and colour model are loads. A
presenter may read the planes in place: they stay as they are until the stream's next decode or close.

The guest's HLE is unchanged: the interface (open, open-config, put, input, decode, channels, sample, width,
height, components, color, image) answers as before, and every test that covered it gives the same.

**The end of a stream** (`host-media-flush`): what the decoder still holds, H.264's pictures kept for output
order, is given one output a call, described (and put into the guest's target) as a decode's: 1 a picture or an
audio frame's samples a channel, 0 when nothing is left, or a HOST-MEDIA- answer. From the first call until one
answers 0 the stream drains and a decode is refused (HOST-MEDIA-INVALID): a packet's output would mix with the
held ones. After 0 the stream takes packets again, a new stream from its start (an IDR, a key frame). A back end
that cannot drain answers HOST-MEDIA-UNBUILT, never 0 (the none back end's `mediab_flush`, the dos resolute's
`host-media-flush`). The ffmpeg back end sends a packet of none (`avcodec_send_packet` with NULL) on the drain's
first call, hands one held frame over a call, and at `AVERROR_EOF` calls `avcodec_flush_buffers`; in decode
order (NVDEC's jobs, `host-media-open-config`'s align 1) every picture was given at its decode, so the drain lets
the held ones go and answers 0. The i915 back end submits a picture still open, then gives the held pictures in
output order (C.4.5.3 with every picture let go).

## Back ends

`XSPE_MEDIA_HOST` is an `xspe_host_option` (cmake/switch.cmake): one back end a build, never a run-time switch.
unix/media.c, the one file every platform build and test compiles, includes media/media.c and the back end's file
before it, so media.c calls `mediab_open`, `mediab_room`, `mediab_decode`, `mediab_flush`, `mediab_convert`,
`mediab_close` with no indirection.

| `XSPE_MEDIA_HOST` | is | file | builds on |
|---|---|---|---|
| `auto` | default: native GPU HW video decode (`i915` on Intel GPU, `d3d12video` on Windows DX12, `vkvideo` on Vulkan when `vk_video` headers are present) with transparent pure-Lisp fallback (`:media-hw`), else pure-Lisp `lisp` (`none` on MS-DOS); `ffmpeg` and `vt` are explicit opt-in | — | all |
| `lisp` | pure static Lisp decoders (H.264/AVC Baseline/Main/High 4:2:0 8-bit progressive, VP8, VP9 Profile 0, JPEG/MJPEG baseline/extended/progressive, MPEG-1/2/2.5 Layer III MP3, AAC-LC, ATRAC3, ATRAC3+, ATRAC9, YUV/NV12/Grey -> RGB/ARGB/RGBA/BGRA/RGB565/Grey), zero external libraries, compiles under Clang, GCC, and `xcc`; other codecs answer HOST-MEDIA-UNBUILT | src/lib/media/ | unix, dos, android, win32 |
| `ffmpeg` | explicit opt-in (`-DXSPE_MEDIA_HOST=ffmpeg`) for oracle/performance comparisons: FFmpeg 9.0.2's libavcodec decoders (mp3 fixed point, atrac3, atrac3p, atrac9, aac, mjpeg, h264, vp8, vp9 with `.patch/ffmpeg/0001-vp9-nvdec.patch`) and libswscale, built from cpmfile.json's release (cmake/ffmpeg.cmake) | media/medffm.c | unix, win32 (not a cross build, not an IA-32 host, not xcc) |
| `i915` | H.264 and JPEG on the Intel GPU's video engine (MFX, gen 9: the UHD 630, the HD 620), command streams of our own, no library; unsupported codecs fall back to pure-Lisp (`:media-hw`) ([The i915 MFX back end](#the-i915-mfx-back-end)) | media/medmfx.c | unix (FreeBSD, Linux: the i915 render node) |
| `d3d12video` | H.264 hardware decode on Direct3D 12 Video (`ID3D12VideoDevice` / `ID3D12VideoDecoder`) with GPU-resident NV12 output and zero FFmpeg; unsupported codecs or GPUs without HW decode fall back to pure-Lisp (`:media-hw`) | media/meddx12.c | unix:Windows (not xcc) |
| `vkvideo` | H.264 hardware decode on Vulkan Video (`VK_KHR_video_decode_h264`) with zero FFmpeg; unsupported codecs or GPUs without HW decode fall back to pure-Lisp (`:media-hw`) | media/medvk.c | unix (non-Apple, non-xcc, Vulkan + `vk_video` headers present) |
| `vt` | explicit opt-in (`-DXSPE_MEDIA_HOST=vt`) Apple VideoToolbox HW decode (H.264) -> Metal `CVMetalTextureCache` NV12, with pure-Lisp fallback (`:media-hw`) (UNVERIFIED on Apple Silicon HW) | media/medvt.m | unix:Apple (not xcc) |
| `none` | no decoder: every open answers HOST-MEDIA-UNBUILT, nothing of FFmpeg compiled or linked | media/media.c's own (the dos resolute has its own) | unix, dos |

The default is `auto` (GPU HW decode with `:media-hw` pure-Lisp fallback where available: `i915` on Intel GPU, `d3d12video` on Windows DX12, `vkvideo` on Vulkan with `vk_video` headers, else pure-Lisp `lisp`; `none` on MS-DOS; `ffmpeg` and `vt` are explicit opt-in). In `:media-hw` builds, hardware handles occupy `0..15` (`CTIL_MEDIA_MAX <= 16`) and pure-Lisp fallback handles occupy `16..31`, so a single build can run H.264 on GPU silicon while decoding VP8, VP9, JPEG, and audio in pure static Lisp (or falling back to pure-Lisp H.264 when a host GPU lacks hardware video decode at run time). `XSPE_WITH_FFMPEG`, the name before, is a deprecated alias for
this cycle: configure says so and sets `XSPE_MEDIA_HOST` from it.

Planned rows ([Raw video engines](#raw-video-engines-the-plan)): `nvdec` (a Tegra's or a discrete NVIDIA GPU's video engine), `vaapi` and `v4l2` (API back ends), and the
solver's derived decoders (`derived`). A row is one line in switch.cmake and one file.

## Copies

Each path, with what the ffmpeg back end does. The counts are the state's; tests/lib/media_ffmpeg.c checks them
for a JPEG.

| Path | Copies | Counted as |
|---|---|---|
| guest memory to the staging (`host-media-input`) | 1, memcpy (82 ns a thousand bytes) | `STAGE` |
| put's bytes (`host-media-put`, an SPU's local store) | 1, a byte a call | `STAGE` |
| staging to libavcodec | 0: the staging is an AVBuffer given by reference (`send_packet` copied a packet that had none, before) | — |
| a staging the decoder still holds (a packet it has not finished) | 1, into a new buffer | `GROW` |
| decoder to the picture's planes | 0: `get_buffer2` decodes into the stream's own slots (24, reused while big enough); the presenter reads them in place | — |
| no slot free | 0, but the picture is in libavcodec's buffers | `FOREIGN` |
| picture to guest memory (`host-media-image`), a span on the host | 1: libswscale writes the pixel format asked straight into guest memory (0.48 ns a pixel; for images the guest reads back, never for video: [Presenting video](#presenting-video)) | `CONVERT` |
| grey asked of a full-range Y'CbCr picture (a JPEG) | 1: the Y plane's rows copied, no conversion | `PLAIN` |
| guest memory not one span on the host | 2: converted into the bounce buffer (one, grown to the largest picture), then copied | `CONVERT` + `BOUNCE` |
| sample readback (`host-media-sample`) | 1: each audio sample or decoded picture byte/4-byte packed word (channels 0..2, 4..6, or 8 for NV12 chroma) read from the decoder's planes | `SAMPLE` |

| picture into the guest's target (`host_media_target`), decoded there | 0: the decoder writes into guest memory | `DIRECT` (0 bytes) |
| picture into the guest's target, the decoder not let to | 1: decoded into a slot, its planes copied as they are | `PLANES` |

## Decoding into guest memory

An HLE that wants planar Y'CbCr where the guest asked (a console's video decoder writes its pictures into the
game's buffers) gives the stream a target: `host_media_target(h, ea, bytes)`. Each picture then ends in it:
`host_media_plane(h, p)` is a plane's guest address and `host_media_pitch(h, p)` its rows' distance; the
planes follow each other from 64-byte boundaries. Where the build lets the codec, the decoder decodes straight
into the target (its `get_buffer2` gives guest memory: one span on the host, 64-byte aligned, big enough for the
aligned picture, no picture the decoder still holds in it): no copy at all. Else the picture is decoded into a
slot and its planes copied into the target (`PLANES`). These are C functions of the media state; the Lisp
`defhost`s come with the first HLE that asks (none does today: cellJpgDec asks RGB, sceAvcdec is a stub).

`XSPE_MEDIA_UNSAFE_DECODE` (cmake/switch.cmake; `CTIL_MEDIA_UNSAFE_DECODE` in the kit) decides which codecs:

| `XSPE_MEDIA_UNSAFE_DECODE` | default | decoded into the target |
|---|---|---|
| OFF | mle and lle builds | intra codecs only (JPEG): the decoder keeps no picture to predict from, so nothing the guest does to its buffer afterwards can reach a later picture |
| ON | hle builds | every codec, H.264's references included |

The default follows `XSPE_MODE` when the cache is made; `-DXSPE_MEDIA_UNSAFE_DECODE=ON|OFF` overrides it.

**The risk.** With ON, a picture H.264 decodes into the guest's target stays the decoder's reference for the
pictures after it (up to 16, and B-pictures come out later than they are decoded). The decoder reads it back
from guest memory, so anything that changes the target before the decoder lets the picture go changes every
picture predicted from it, until the next IDR:

- a guest that reuses one picture buffer, as it may with the console's own decoder (which keeps its references
  in memory of its own): the next picture lands where the decoder predicts from. A target still held is not
  decoded into again (a slot and a copy instead), but that copy itself writes over the reference;
- a guest that draws over, converts in place or frees its buffer while the stream goes on;
- the guest memory itself moving (a soft-aliased page remapped): the decoder keeps the host pointer.

The result is a wrong picture, not a crash (the target is checked to be guest memory of the size the decoder
needs), and it persists to the next IDR. tests/media/target.c shows it: in media_target_unsafe one target
reused gives 24 of 28 pictures unlike libavcodec's, and the IDR written over in guest memory gives 28 of 28; a
target a packet gives all 28 bit-exact with no copy (30 pictures decoded in place). media_target (OFF) gives
all 28 bit-exact in both cases, each picture copied once, and the same write changes nothing. Turn it off for
an hle game whose video shows smearing or blocks that heal at scene cuts.

## Presenting video

A video a guest shows is never converted on the CPU: the presenter samples the decoder's planes as they are,
through Vulkan's sampler Y'CbCr conversion (`VkSamplerYcbcrConversion`, core since Vulkan 1.1).
`ctil_media_vk_ycbcr` (media.h) gives the conversion from the state: the multi-planar format from the layout
(4:2:0 `G8_B8_R8_3PLANE_420_UNORM`, NV12 `G8_B8R8_2PLANE_420_UNORM`, 4:2:2, 4:4:4; grey `R8_UNORM`), the model
from the matrix (BT.601, BT.709, BT.2020; BT.601 when the stream says nothing), the range, and the chroma
location from the siting ([H273]: left is cosited across and midpoint down, centre midpoint both ways, top-left
cosited both ways). 4:4:0 and 4:1:1 have no Vulkan format: their planes would go through a shader of the
presenter's. media_ffmpeg checks the JPEG's (4:4:4, BT.601, full range, midpoints). The planes stay in the
stream's slot until its next decode, so the presenter uploads (or, with host-pointer import, maps) them with no
copy of the media state's; the presenter's side is built with the first HLE that shows video (the Vita's
sceAvcdec and SceAvPlayer are stubs today): none shows one yet.

libswscale stays for the images a guest reads back (cellJpgDec's RGB and grey), on its SIMD path:
`CTIL_MEDIA_SWS_FLAGS` = `SWS_BILINEAR | SWS_FULL_CHR_H_INT`, which repeats subsampled chroma where the accurate
path (`SWS_ACCURATE_RND`) interpolates it as libjpeg does. Measured on tests/media/data/test.jpg (320x240,
4:2:0) on fbsd-srv: 0.34 to 0.48 ns a pixel against 6.1 (13 to 18 times faster), up to 153 apart from the
accurate path at a sharp chroma edge, 2.5 on average a channel. Both tests' tolerances hold: media_ffmpeg's
(within 4 of the picture, tolerance 6) and lower_jpgdec's (Pillow's decode). A build that wants libjpeg's
upsampling defines `CTIL_MEDIA_SWS_FLAGS` with `SWS_ACCURATE_RND`. libavcodec's log is set to errors: the
fast path's note that it has no SIMD for a format (yuv420p to ARGB) is not the guest's business.

## Which calls block

The ffmpeg back end opens each decoder with one thread (said, not left to libavcodec's default): the decode runs
inside `avcodec_send_packet` on the calling thread (the HLE's), and `avcodec_receive_frame` only hands the frame
over. So `host-media-decode` is synchronous CPU work and never waits on another thread.

- **Frame threads: never** for a guest's decode. They would make `send_packet` an issue to a worker and
  `receive_frame` a wait on it (`ff_thread_receive_frame`'s condition variable), the frame coming THREADS - 1
  packets later: latency the guest sees. src/hostisa/media/ffmpeg.lisp declares the mode, unbuilt.
- **Slice threads for streams with several slices.** The first packet of an H.264 stream that holds a slice
  has its slices counted (start codes, NAL types 1 and 5); with more than one, the decoder (nothing decoded yet)
  is made again with `FF_THREAD_SLICE` and a thread a slice, up to `XSPE_MEDIA_SLICE_THREADS` (the build host's
  physical cores by default; 1 turns it off). libavcodec then decodes a picture's slices on its threads inside
  `send_packet`, still synchronous, and deblocks across slice edges after them (`postpone_filter`), so the
  pictures are bit-exact with one thread: media_target holds tests/media/data/slices.h264 (320x240, four slices
  a picture) to libavcodec's one-thread decode on 4 threads, and the one-slice stream stays on one thread. On
  fbsd-srv while it was shared (load 15 on 6 cores) the slice threads gained nothing (640x360, four slices: 516
  µs a picture on one thread, 525-530 on 2 to 6): they pay off only with idle cores. The other codecs (JPEG, the
  audio ones) have no slice threads in libavcodec, and `state.threads` says what a stream got.
- `host-media-flush` is synchronous and decodes nothing: the frames it gives were decoded by the packets before
  (`receive-frame`'s hand-over).
- libswscale's `sws_scale` is synchronous on the caller. `avcodec_open2` is synchronous and builds the codec's
  tables: AAC's costs 254 µs, so a stream is opened once.

## Priced as a command ISA

src/hostisa/media/ffmpeg.lisp declares the back end's calls (docs/hostisa.md): `open`, `stage` (by the byte),
`send-packet` (`:sync` with one thread, `:issue` with frame threads), `receive-frame` (`:sync`, or `:wait` on the
worker with frame threads), `decode` and `flush` with their splits, `sws-scale` (by the pixel) and `plane-copy`,
with the resources they hold (the staging until the decode, the picture slots) and their measured costs a codec
(`:cost-by-codec`, from tests/media/bench.c). The media state's calls are the HLE's, made when the guest makes
them; the table is what a solver prices when it schedules a decode against the frame (a decode off the guest's
thread, a conversion moved to the presenter). isel_hostisa_media prices each codec's decode from the splits:

| Codec | stage | send-packet | receive-frame | decode (p99) | convert |
|---|---|---|---|---|---|
| H.264 176x144 | 60 | 92472 | 428 | 92960 (282353) | 12165 |
| JPEG 320x240 | 776 | 166220 | 396 | 167392 (973851) | 36864 |
| MP3 frame | 31 | 28594 | 336 | 28961 (37564) | — |
| AAC frame | 21 | 7339 | 331 | 7691 (11446) | — |

(ns; fbsd-srv shared at load 21 on 6 cores: the p99s are the host's other work.) The conversion is libswscale's SIMD
path (`SWS_BILINEAR | SWS_FULL_CHR_H_INT`, `CTIL_MEDIA_SWS_FLAGS`); its accurate path (`SWS_ACCURATE_RND`)
cost 6.2 ns a pixel, more than H.264's decode at QCIF. Video is not converted at all: the presenter samples its
planes ([Presenting video](#presenting-video)). A raw engine's commands are declared the same way, with
the engine's completion as an event source ([Raw video engines](#raw-video-engines-the-plan)).

## Format descriptions

src/lib/mediafmt describes each covered codec's bitstream as data, as the specifications write their syntax
tables, at the level a derivation needs; no decoder is written by hand. The vocabulary (syntax.lisp):
`defmediasyntax` (elements with their codings: `u(n)`, `ul(n)` little-endian bytes, `ue(v)` and `se(v)`
Exp-Golomb [H264 9.1]; `:when`, `:repeat`, `:while`; values derived with `:let`; sub-syntaxes; checks; the values
a spec infers for an absent element, `:default`), `defmediatable` (a spec's tables) and `defmediaframing` (how a
stream is cut: start codes, sync words with the length their header gives, JPEG's markers and segments).

| File | Describes | From |
|---|---|---|
| h264.lisp | Annex B start codes; the NAL unit and its emulation prevention (00 00 03); the SPS with scaling lists, VUI and HRD; the PPS; the RBSP trailing bits; the cropped size derived; the slice header with its reference list modification, weight table and reference marking, to where the slice data starts | [H264] B.1.1, 7.3.1, 7.3.2.1.1, 7.3.2.1.1.1, 7.3.2.2, 7.3.2.11, 7.3.3, 7.3.3.1-7.3.3.3, E.1.1, E.1.2, 7.4.2.1.1, Table 6-1 |
| jpeg.lisp | the markers (which stand alone, which begin a segment, their names), where a scan's entropy-coded data ends (FF00h stuffing, RSTm inside it); SOFn, SOS, DQT and DHT with their tables kept (each table's destination, elements, code counts and values), DRI, JFIF's APP0; the zig-zag order | [T81] A.3.6, B.1.1.3-B.1.1.5, B.2.2-B.2.4, Table B.1; [JFIF] |
| mpa.lisp | MPEG audio's frame header, its bitrate and rate tables, the frame's length and samples, layer III's side information (MPEG-1, MPEG-2 LSF, MPEG 2.5) | [MPA1] 2.4.1.3, 2.4.1.7, 2.4.2.3, 2.4.3.1; [MPA2] |
| aac.lisp | the ADTS fixed and variable headers, the sampling frequency table, AudioSpecificConfig with GASpecificConfig | [AAC2] 6.2; [AAC4] 1.6.2.1, 1.6.3.4, 1.A.2.2, 4.4.1 |
| atrac.lisp | ATRAC9's configuration word and its tables; ATRAC3's WAVE extradata and sound unit start; ATRAC3plus's channel units; OpenMG's EA3 header (.oma, .aa3: codec, rate, channels, frame size) | [FFMPEG] (no public specification) |
| bmp.lisp | the bitmap file's header, the information headers of 40, 108 and 124 bytes, the colour masks; which depth goes with which compression, the masks of BI_RGB | [BMPFILE], [BMPINFO], [BMPV5], [MSWMF] 2.1.1.7 |
| pnm.lisp | the magic number of PBM, PGM and PPM, what each of the six says of the raster, the white space (the header's numbers are text) | [PBM], [PGM], [PPM] |
| xpm.lisp | XPM 3's colour keys, the space between words, the digits of a # colour (the file is C text) | [XPM] 2, [XPARSECOLOR] |

What is left for the derived decoders: H.264's macroblock layer (CAVLC, CABAC), JPEG's entropy
coded segments, MP3's main data, AAC's raw data block, ATRAC's spectral units.

**The proof of use.** tools/isagen/mfmt.lisp derives a C parser for each root syntax, a framing function for each
framing, and the NAL payload's unescaping, at build time (`media_mfmt`, the build's tests/media/gen/mfmt.h, never
committed). tests/media/fmt.c (`media_fmt`) reads tests/media/data's streams with them and holds every field
libavcodec reports to what the derived parser read: H.264's SPS (176x144 after cropping, profile 100, level 11,
4 references, 2 reordered, 4:2:0 8-bit, the range and siting, 30 fps from the timing info) and PPS (CABAC,
8x8 transforms), 30 access units cut by the derived Annex B framing; the JPEG frame header (size, components,
sampling as the pixel format FFmpeg chose); every MP3 and ADTS frame found back to back to the file's end, each
one's rate, channels, samples and bitrate as the decoder's; an AudioSpecificConfig derived from the ADTS fields,
whose decoder decodes the raw frames to the same samples as the ADTS ones; every slice header of qcif.h264 (one
slice a picture) and slices.h264 (four), read to its slice data with CABAC's alignment bits all ones, the slices
covering each picture from macroblock 0, each picture's slice type, IDR and POC order equal to libavcodec's
frames' type, key flag and output order (P slices there carry a weight table); 96 ATRAC9 configuration words (6 block
configurations by 16 rates) read as libavcodec reads them.

## Still pictures

`XSPE_MEDIA_IMG` (src/lib/media/files.cmake) is the set of the still picture decoders, loaded after `XSPE_LIB` by what
reads such files; no machine loads it yet. Each works as png.lisp does, from guest memory to guest memory:
`(bmp-parse src n)` checks the headers and sets `*bmp-width*` and `*bmp-height*`; `(bmp-decode src n dst size pitch)`
parses the file and writes 8-bit RGBA, the top row first, never outside the SIZE bytes at DST. Both give `fmt-ok`, or an
`FMT-E-` code after a line that names the reason. They keep no picture of their own, so a picture's size is bounded by
the caller's memory only. `define-img-reader` (imgrd.lisp) derives the BMP and Netpbm header readers from the
descriptions above.

| File | Reads | Refuses by name |
|---|---|---|
| bmp.lisp (`bmp-`) | 1, 4 and 8 bits with a colour table; 16, 24 and 32 bits; BI_BITFIELDS with 16 and 32 bits, alpha with a V4 or V5 header; BI_RLE8, BI_RLE4; bottom-up and top-down | BITMAPCOREHEADER and other header sizes, BI_JPEG, BI_PNG and other compressions; an index past the colour table, a run past its row |
| pnm.lisp (`pnm-`) | P1 to P6, a maxval to 65535; the first picture of a file | PAM (P7), PFM; a sample above the maxval |
| xpm.lisp (`xpm-`) | XPM 3 with 1 to 8 characters a pixel, to 8192 colours; the colour of the key c: `#` and `None` | XPM 2, a colour name but `None`, an HSV code, a colour with no key c, an escape in a string |

A component of N bits becomes the nearest 8-bit level. An XPM colour of 12 or 16 bits a component keeps its high 8
bits, as png.lisp does with 16-bit samples. A pixel that BMP's run-length data skips has no colour in the file: it is
0, 0, 0, 0. No transfer curve or colour profile is applied.

## The benchmark

tests/media/bench.c (`media_bench`, ctest label `bench`: `ctest -L bench -R media_bench`; or
`media_bench tests/media/data SECONDS`) times FFmpeg per codec and stage on the repository's streams. It is the
baseline the solver's decoders are compared with, on the same streams, for speed and output (bit-exact for the
decoders and the lossless parts, quality metrics for encoders).

- **Calls**: `send_packet` and `receive_frame`, call by call, the whole stream again and again: median and p99.
  Packets are given by reference (no copy in `send_packet`).
- **Stages by subtraction**, where libavcodec can skip one: parse (`skip_frame = AVDISCARD_ALL`: NAL units,
  parameter sets, slice headers, JPEG's markers and tables, no picture); H.264's loop filter
  (`skip_loop_filter = AVDISCARD_ALL`). Per packet, the fastest pass (the least disturbed by the host's work).
- **Stages by samples**: SIGPROF every 100 µs of CPU time (at most FreeBSD's profhz, 8128 Hz) attributed to libavcodec's functions by `nm`, each
  function classed by name: parse, entropy (CABAC, CAVLC, Huffman, spectral decoding), transform (IDCT, IMDCT,
  synthesis), prediction and MC, filter, other. A function the compiler inlined is counted as its caller's.
- **Conversion**: libswscale to RGBA as the media state asks.
- **Headers**: the derived parsers against FFmpeg's own on the same bytes.

### The baseline

FFmpeg 9.0.2 (libavcodec 63.1.102), as cmake/ffmpeg.cmake builds it: `--enable-static --disable-shared
--enable-pic --disable-autodetect --disable-everything --disable-programs --disable-doc --disable-network
--disable-avdevice --disable-avfilter --disable-avformat --disable-swresample --disable-iconv
--enable-decoder=mp3,atrac3,atrac3p,mjpeg,atrac9,aac,h264 --extra-cflags=-w`, NASM's x86-64 assembly, FreeBSD
15's clang. fbsd-srv (i5-9400, 6 cores), 2026-12-09, one thread a decoder, 3 s a measure; the host was shared
(load average 21 on 6 cores), so the medians are upper bounds, the p99s mostly the host's. [MEDIABENCH]

| Codec, stream | a packet (fastest pass) | send+receive median, p99 | parse | entropy | transform | pred+MC | filter | other | derived |
|---|---|---|---|---|---|---|---|---|---|
| H.264 High, 176x144, CABAC, 30 AUs | 103.6 µs | 93.0, 281.7 µs | 1.0 µs (skip) 0.4% | 54.3% | 2.9% | 10.2% | 17.6% (18.0 µs by skip) | 14.6% | - |
| JPEG baseline 4:2:0, 320x240 | 162.7 µs | 166.7, 974.6 µs | 1.0 µs (skip) 0.2% | 58.2% | 35.2% | — | — | 6.4% | - |
| MP3 layer III, 48 kHz stereo | 28.1 µs | 28.9, 37.2 µs | 0.5% | 22.0% | 74.5% (window 51%, IMDCT, DCT32) | — | — | 3.0% | - |
| AAC LC, 48 kHz stereo | 7.5 µs | 7.7, 11.4 µs | 0.7% | 42.8% | 25.1% | — | — | 31.5% | - |
| ATRAC3, ATRAC3plus | FATE's samples (`-DXSPE_MEDIA_SAMPLES=ON`, media_atrac); not benchmarked yet | | | | | | | | - |
| ATRAC9 | no stream: FATE has none either | | | | | | | | - |

H.264's top functions: `decode_cabac_residual_nondc_internal` 24%, `ff_h264_decode_mb_cabac` 12%; JPEG's:
`mjpeg_decode_scan` 62% (its Huffman decoding inlined), `ff_simple_idct8_put_avx` 30%; MP3's:
`ff_mpadsp_apply_window_fixed` 51%. Conversion to RGBA: 6.2 ns a pixel on the accurate path the baseline was measured with (176x144: 158 µs;
320x240: 468 µs); 0.48 on the SIMD path the media state now uses.
`avcodec_open2`: H.264 6.3 µs, JPEG 12.5 µs, MP3 2.0 µs, AAC 254 µs.

| Header | derived | FFmpeg's | FFmpeg's, measured as |
|---|---|---|---|
| H.264 SPS + PPS (unescaped, parsed) | 1.3 µs | 35.1 µs | a packet of the two through the decoder (its packet path counted) |
| JPEG, the markers to the scan | 2.3 µs | 3.4 µs | `skip_frame = AVDISCARD_ALL` (its Huffman tables built too) |
| MP3 frame header | 128 ns | 28 ns | `avpriv_mpegaudio_decode_header` |
| ADTS header | 115 ns | 72 ns | `ff_adts_header_parse_buf` |

The derived parsers are the descriptions read element by element, with every check, every derived value and the
structure cleared; FFmpeg's MP3 and ADTS parsers read one word and look up two tables. They are a proof that the
descriptions are complete, not yet a fast path: the solver's specialisation (the fields a build reads, the checks
its streams need, a word read once) is what the "derived" column will measure.

### Pure-Lisp H.264 decoder (`XSPE_MEDIA_HOST=lisp`)

`src/lib/media/mfmt.lisp` compiles `src/lib/mediafmt` descriptions directly to static Lisp at compile time
(`define-media-start-code-next`, `define-media-unescape`, `define-media-syntax-parser`, `define-media-table`).
The H.264 decoder (`src/lib/media/{h264tab,h264dsp,h264ent,h264}.lisp`) derives Annex B start-code scanning, NAL
emulation-prevention removal, SPS/VUI/HRD, PPS, slice headers (including reference list modification, explicit
prediction weights, and reference picture marking), default scaling lists, and zig-zag tables from
`src/lib/mediafmt/h264.lisp`.

Supported: 8-bit 4:2:0 progressive Baseline, Main, and High profiles (I, P, and B slices; CAVLC and CABAC; 4x4 and
8x8 transforms; intra 4x4/8x8/16x16/I_PCM and chroma 8x8; custom 4x4/8x8 scaling lists with rule A/B fall-back;
explicit and implicit weighted prediction; spatial and temporal direct; multi-slice pictures; adaptive deblocking;
POC types 0/1/2; sliding-window and MMCO marking; display-order DPB reordering with `host-media-flush`; NVDEC
decode-order mode when opened with `align=1`). Refused: interlaced/field pictures, 4:0:0/4:2:2/4:4:4, >8-bit
samples, slice groups, SP/SI slices, and non-zero `forbidden_zero_bit`.

Measured on `znver5` (Linux, GCC `-O3 -march=native -mtune=native`, default `CTIL_CHECK` enabled, single thread vs
single-threaded FFmpeg 9.0.2, median of 3 runs across all 14 streams in `tests/media/data/`, every picture 0-LSB
bit-exact):

| Stream | Size | Frames | Pure Lisp (µs/pic) | FFmpeg 9.0.2 (µs/pic) | Ratio |
|---|---|---|---|---|---|
| `mfx/i_cabac.h264` | 176x144 | 8 | 189.0 | 145.9 | 1.30x |
| `mfx/hd720.h264` | 1280x720 | 10 | 1657.1 (603 fps) | 1139.4 | 1.45x |
| `mfx/cqm_own.h264` | 176x144 | 12 | 96.7 | 64.1 | 1.51x |
| `mfx/odd_98.h264` | 98x70 | 12 | 39.9 | 26.2 | 1.52x |
| `mfx/b_cabac.h264` | 320x240 | 24 | 179.0 | 113.4 | 1.58x |
| `mfx/cqm.h264` | 176x144 | 12 | 93.0 | 58.8 | 1.58x |
| `qcif.h264` | 176x144 | 30 | 87.1 | 54.7 | 1.59x |
| `slices.h264` | 320x240 | 10 | 195.5 | 122.0 | 1.60x |
| `mfx/slices.h264` | 320x240 | 16 | 191.6 | 116.7 | 1.64x |
| `mfx/p_cavlc.h264` | 176x144 | 16 | 62.9 | 29.7 | 2.12x |
| `mfx/odd_250.h264` | 250x142 | 12 | 37.2 | 17.2 | 2.16x |
| `mfx/b_tempo.h264` | 176x144 | 16 | 71.9 | 32.7 | 2.20x |
| `mfx/i_cavlc.h264` | 176x144 | 8 | 125.1 | 56.0 | 2.23x |
| `mfx/p_cabac.h264` | 320x240 | 20 | 228.5 | 98.6 | 2.32x |

## The i915 MFX back end

`XSPE_MEDIA_HOST=i915` (tools/ctil/resolute/media/medmfx.c, `CTIL_MEDIA_I915`) decodes H.264 and JPEG on the
video engine of the build's i915 model (src/isa/i915, `XSPE_I915_MODEL`: cfl, the UHD 630, device 3E98; kbl, the
HD 620, device 5921) with command streams of its own: no VA-API, no codec library. Every other codec answers
HOST-MEDIA-UNBUILT: no other back end is linked beside it.

What is derived, and from what:

| part | from | made by |
|---|---|---|
| the NAL units, SPS, PPS and slice header | the H.264 description (src/lib/mediafmt/h264.lisp: the reference list modifications, prediction weights, marking operations and scaling lists kept as arrays) | tools/isagen/mfmt.lisp -> gen/mfmt.h |
| the commands, their fields and defaults, the batch check (each command allowed, its length, every address in a buffer of the stream: the buffers those addresses fall in are the submit's list), the kernel's structures and ioctls | the i915 description (genxml gen 9 in gen/cmds.lisp, kmd.lisp) | tools/isagen/mfx.lisp -> gen/mfxcmd.h |
| which H.264 field each command field takes (`MFX_PIPE_MODE_SELECT`, `MFX_SURFACE_STATE`, `MFX_AVC_IMG_STATE`, `MFX_AVC_SLICE_STATE`, `MFD_AVC_BSD_OBJECT`) | src/isa/i915/mfx.lisp: `defmfx-map`, data | tools/isagen/mfx.lisp -> `mfxm_*` in gen/mfxcmd.h |
| JPEG's markers, frame and scan headers, DQT, DHT, DRI, where a scan's data ends, the zig-zag order | the JPEG description (src/lib/mediafmt/jpeg.lisp) | tools/isagen/mfmt.lisp -> gen/mfmt.h |
| the two JPEG commands genxml has wrong on gen 9 (`MFX_JPEG_HUFF_TABLE_STATE` 831 dwords long, `MFX_JPEG_PIC_STATE`'s decoder fields under the encoder's), the engine's MCU structures, and which JPEG field each command field takes (`MFX_PIPE_MODE_SELECT`, `MFX_SURFACE_STATE`, `MFX_JPEG_PIC_STATE`, `MFX_QM_STATE` with its zig-zag to raster order, `MFX_JPEG_HUFF_TABLE_STATE`, `MFD_JPEG_BSD_OBJECT`) | src/isa/i915/mfx.lisp: `defmfx-cmd` (the PRM's forms, [KBLPRM2A]), `*mfx-jpeg-mcus*` ([KBLPRM8]), `defmfx-map` | tools/isagen/mfx.lisp -> gen/mfxcmd.h |

tools/isagen/mfxgen.cmake makes both headers at build time (never committed). Written in medmfx.c: H.264's
decoding process that is no syntax ([H264] 8.2.1 picture order counts, 8.2.4 reference lists, 8.2.5 marking,
C.4.5.3 output order, Table 7-2's scaling list fall-back), the buffers, and the commands whose fields are
buffers or the decoding process's state (`MFX_PIPE_BUF_ADDR_STATE`, `MFX_IND_OBJ_BASE_ADDR_STATE`,
`MFX_BSP_BUF_BASE_ADDR_STATE`, `MFX_QM_STATE`, `MFD_AVC_PICID_STATE`, `MFX_AVC_DIRECTMODE_STATE`,
`MFX_AVC_REF_IDX_STATE`, `MFX_AVC_WEIGHTOFFSET_STATE`), with the setters of mfxcmd.h.

A picture is one batch on the VCS ring (`I915_EXEC_BSD`): `MI_FLUSH_DW` (video pipeline cache invalidate),
`MFX_PIPE_MODE_SELECT` (AVC decode, VLD, the long format: the slice header's fields given, not parsed by the
engine), `MFX_SURFACE_STATE`, `MFX_PIPE_BUF_ADDR_STATE`, `MFX_IND_OBJ_BASE_ADDR_STATE`,
`MFX_BSP_BUF_BASE_ADDR_STATE`, `MFX_QM_STATE` (4x4 intra and inter; 8x8 with the 8x8 transform),
`MFD_AVC_PICID_STATE`, `MFX_AVC_IMG_STATE`, `MFX_AVC_DIRECTMODE_STATE`; then for each slice
`MFX_AVC_REF_IDX_STATE` (a list each), `MFX_AVC_WEIGHTOFFSET_STATE` (explicit weights), `MFX_AVC_SLICE_STATE`,
`MFD_AVC_BSD_OBJECT`; `MI_FLUSH_DW`, `MI_BATCH_BUFFER_END`. No register is written (no `MI_LOAD_REGISTER_IMM`:
the check refuses every command outside its table).

The facts the engine showed, each held by a test:

- The output after the loop filter always (`Post Deblocking Output Enable`, as Mesa's anv): right with every
  slice's `disable_deblocking_filter_idc`.
- `MFX_QM_STATE` takes each scaling list in raster order; the stream gives it in zig-zag order. The other order
  differs in every byte of cqm.h264 and cqm_own.h264.
- A PPS's list not present falls back to the defaults (rule A) after an SPS without lists, to the SPS's (rule B)
  after one with them (7.4.2.2): x264's JVT matrices are a PPS with the flag and no list.
- `MFD_AVC_BSD_OBJECT` starts at the slice's NAL header byte; its first macroblock bit counts the header byte,
  the header's bits ([H264] 7.3.3, `header_bits`), CABAC's alignment and the emulation prevention bytes among
  them ([IVAAPI] avc_get_first_mb_bit_offset_with_epb).
- A reference list entry is `long-term << 6 | 1 << 5 | frame store id << 1` ([IVAAPI]); the frame store ids are
  the back end's, the lowest free one a new reference.
- The direct-mode buffer of every picture is written (its own motion vectors), so a later B picture finds them;
  its POCs are the references' top and bottom at twice their frame store id, the current picture's at 32 and 33.

Buffers: each is a GEM buffer mapped write-back (the GPU writes through the LLC: coherent), softpinned at an
address of the back end's from 4 GiB up. An execbuffer lists the batch and the buffers its addresses fall in,
which the batch check finds as it reads them: the picture's own (its staging, the row stores, its surface and
direct-mode buffer, written) and its references' surfaces and direct-mode buffers (read). A picture that only
waits to be given, or a free slot, is in no list, so a later batch adds no fence to it and its wait before the
detile waits for the batches that wrote or read it alone (5 buffers and 2 a reference; 13 at most in
media_mfxcs's streams, which held up to 55). The surfaces are NV12, tiled Y-major (128 x 32 byte tiles), the
chroma from a multiple of 32 rows. The staging the guest's bytes go to is the GPU buffer itself: the one copy is
the stage. A picture given is detiled into linear NV12, a copy
counted as `CTIL_MEDIA_COPY_DETILE`, its crop applied by the plane addresses. `mediab_convert` converts nothing:
the planes are the presenter's to sample ([Presenting video](#presenting-video)); grey is media.c's own.

Blocking: the submit returns before the engine starts. The back end waits (GEM_WAIT, 2 s at most, then the
stream is given up) only on a picture it gives (before the detile) and on a staging buffer or batch before it
uses it again, three of each in turn. src/hostisa/media/i915.lisp prices the steps; the times, fbsd-srv, means,
but the submit's popola's (HD 620), the median of a submit whose buffers were all bound before (a buffer's first
submit binds it: a stream's first submit 0.3 ms at 320x240, 1.1 ms at 1280x720, not in the table):

| step | kind | 320x240 | 1280x720 |
|---|---|---|---|
| build (parse, batch, check) | CPU | 10 us | 19 us |
| submit (execbuffer2) | issue | 18 us | 36 us |
| engine (submit to the end of the batch, idle before) | GPU | 1.56 ms | 1.08 ms |
| detile | CPU | 17 us | 200 us |

With the engine kept fed a picture takes less than its idle start: media_mfx's whole decode a picture (staged,
built, submitted, waited, detiled; the stream opened and closed in it) against libavcodec on one thread:

| stream | size | MFX | libavcodec |
|---|---|---|---|
| hd720 | 1280x720, I/P/B, CABAC | 1.18 ms | 2.67 ms |
| b_cabac | 320x240, I/P/B pyramid, CABAC | 0.14 ms | 0.23 ms |
| p_cavlc | 176x144, I/P, CAVLC | 0.08 ms | 0.07 ms |

Refused: field pictures and MBAFF, 4:0:0, 4:2:2 and 4:4:4, more than 8 bits, slice groups, SP and SI slices,
redundant pictures (skipped: the primary is decoded), gaps in `frame_num`, a size change with pictures still to
give, avcC configuration (Annex B only). A stream ends with `host-media-flush` (`mediab_flush`), which gives the
pictures still held (no machine's HLE calls it yet).

**JPEG** ([T81] sequential DCT with Huffman coding, 8-bit samples: SOF0 and SOF1). A packet is one picture
(an interchange or abbreviated datastream: DQT, DHT and DRI segments hold from packet to packet, a new image's
SOI clears the restart interval), and its decode is synchronous: one batch, submitted, waited for (GEM_WAIT on the
surface) and detiled within the call, which gives the picture (1); `host-media-flush` has nothing to drain. The
batch: `MI_FLUSH_DW`, `MFX_PIPE_MODE_SELECT` (JPEG, VLD, the pre-deblocking output), `MFX_SURFACE_STATE` (IMC3:
Y, Cb and Cr planes of one pitch, each from a row a multiple of 32; Y8 for grey), `MFX_PIPE_BUF_ADDR_STATE` (the
surface only: JPEG needs no row store, [KBLPRM8] p. 123), `MFX_IND_OBJ_BASE_ADDR_STATE`, `MFX_JPEG_PIC_STATE`;
then for each scan an `MFX_QM_STATE` a component, an `MFX_JPEG_HUFF_TABLE_STATE` an engine table it uses, its
`MFD_JPEG_BSD_OBJECT`; `MI_FLUSH_DW`, `MI_BATCH_BUFFER_END`. The planes given are the JPEG's as coded (4:2:0,
4:2:2, 4:4:4, 4:1:1, 4:4:0 or grey: the state's planar layouts), full range, BT.601, centred chroma.

The facts held by media_mfx_jpeg on the HD 620:

- Every MCU structure of [KBLPRM8]'s table decodes (YUV420, YUV422H_2Y, YUV444, YUV411, YUV422V_2Y, YUV422H_4Y,
  YUV422V_4Y), grey, restart markers, Huffman tables of the picture's own, quality 100, partial MCUs right and
  down, and a frame of a scan a component (its size in blocks then Y's own, [KBLPRM2A] p. 819).
- `MFX_QM_STATE` takes a quantisation table in raster order; DQT gives it in zig-zag order. The other order
  differs by up to 225 in a sample.
- The engine's two Huffman tables are a component's (Y's; Cb's and Cr's), not a DHT destination's: a JPEG whose
  Y uses tables 1 and whose chroma uses 0 (swapped.jpg) decodes. Cb and Cr in one scan with different tables are
  refused.
- `MFX_JPEG_HUFF_TABLE_STATE` is 53 dwords, as the PRM's table lays it out; genxml's 831 copies the PRM's header,
  033Dh.
- The samples are not libavcodec's byte for byte: [T81] A.3.3 defines the IDCT as a formula, and the engine's
  rounding differs from each of libavcodec's IDCTs by 1 in a few samples, never more (its default, the simple
  IDCT: 0.2-0.6% of the samples; IJG's integer one: 0.2-0.9%; the float AAN one: 0.02-0.4%). The test holds
  every sample within 1 of the default's and at most 1 in 100 of them apart.

Refused by name (the reason, with the values given and what the engine takes, kept for `medmfx_why` and said on
stderr): every SOFn but SOF0 and SOF1 (progressive, lossless, hierarchical, arithmetic), samples of other than 8
bits, lines from a DNL segment, 2 or 4 components, sampling factors of no MCU structure of the engine's, scans
that mix interleaved and single components, a table a scan needs that no segment defined, a DC table with codes
longer than 12 bits or more than 12 values, a quantisation element over 255, a picture over 16384 samples
across or down (the surface state's).

The device: the first render node whose driver is i915 and whose `I915_PARAM_CHIPSET_ID` is the model's, with
`I915_PARAM_HAS_BSD`; a context of its own that is not recoverable (a hang bans it, nothing replays).

## Raw video engines: the plan

FFmpeg decodes on the CPU while the machines have video engines of their own, and so do the hosts. The plan is to
submit the host engine's command streams where that is plausible, as the GPU back ends do: a back end of this
state, priced as a command ISA, its commands described as data. i915 MFX's H.264 and JPEG are built ([The i915
MFX back end](#the-i915-mfx-back-end)); the rest of this section is the plan as it was written, the other engines
still to do.

**i915 MFX on the UHD 630 (gen 9), first.** The VDBOX's MFX pipeline decodes H.264 and JPEG (and MPEG-2, VC-1,
VP8); HCP does HEVC and VP9; VDENC encodes. Its commands are already in the tree as data: src/isa/i915/gen
(cmds.lisp from Mesa's genxml, [MESAINTEL]) has gen 9's `MFX_PIPE_MODE_SELECT`, `MFX_SURFACE_STATE`,
`MFX_PIPE_BUF_ADDR_STATE`, `MFX_IND_OBJ_BASE_ADDR_STATE`, `MFX_BSP_BUF_BASE_ADDR_STATE`, `MFX_QM_STATE`,
`MFX_FQM_STATE`, `MFX_AVC_IMG_STATE`, `MFX_AVC_DIRECTMODE_STATE`, `MFX_AVC_REF_IDX_STATE`,
`MFX_AVC_WEIGHTOFFSET_STATE`, `MFX_AVC_SLICE_STATE`, `MFD_AVC_PICID_STATE`, `MFD_AVC_DPB_STATE`,
`MFD_AVC_BSD_OBJECT`, `MFX_JPEG_PIC_STATE`, `MFX_JPEG_HUFF_TABLE_STATE`, `MFD_JPEG_BSD_OBJECT` and HCP's and
VDENC's. The PRM's media volumes ([INTELPRM], the Kaby Lake / Coffee Lake volumes "Command Reference" and "Media
VDBOX") give their semantics. An H.264 picture is, on the video ring (VCS, `I915_EXEC_BSD`):

1. `MFX_PIPE_MODE_SELECT` (decode, AVC, VLD in the long format: the driver gives the slice header's fields);
2. `MFX_SURFACE_STATE` (the NV12 output), `MFX_PIPE_BUF_ADDR_STATE` (the output before and after the loop filter,
   the references, the row stores), `MFX_IND_OBJ_BASE_ADDR_STATE` (the bitstream), `MFX_BSP_BUF_BASE_ADDR_STATE`;
3. `MFD_AVC_PICID_STATE`, `MFX_AVC_IMG_STATE` (from the SPS and PPS: the picture's size in macroblocks,
   chroma format, the entropy mode, the 8x8 transform, the QP offsets, weighted prediction), `MFX_QM_STATE` (the
   scaling lists), `MFD_AVC_DPB_STATE`, `MFX_AVC_DIRECTMODE_STATE` (the references' POCs);
4. for each slice: `MFX_AVC_REF_IDX_STATE`, `MFX_AVC_WEIGHTOFFSET_STATE`, `MFX_AVC_SLICE_STATE` (from the slice
   header), `MFD_AVC_BSD_OBJECT` (the slice's data and where its first macroblock's bits start);
5. `MI_FLUSH_DW` with a post-sync write: the completion, a fence the solver waits on (execbuffer2's sync file).

Every value in steps 3 and 4 is a field of the descriptions (the SPS, the PPS and the slice header, whose
`header-bits` is MFD_AVC_BSD_OBJECT's first macroblock bit), so the command stream is derived from them as the parsers are: the description says what the bits
mean, the engine's command tables what it wants, and the mapping between the two is the back end. JPEG is the
same with `MFX_JPEG_PIC_STATE`, a `MFX_QM_STATE` per table (DQT), `MFX_JPEG_HUFF_TABLE_STATE` (DHT's counts and
values: the description then keeps them) and a `MFD_JPEG_BSD_OBJECT` a scan. The output is an NV12 surface the
presenter samples (Vulkan's YCbCr conversion on the same GPU): zero copies from bitstream to the screen but the
staging. Commands priced: the submission an `:issue`, the fence a `:wait` (or the DRM fd in the frame's one
deadline wait), the engine's time a picture measured per codec and resolution. Facts from Intel's open drivers
(intel-vaapi-driver's gen9_mfd.c, media-driver; MIT) as references only.

**NVIDIA NVDEC.** On the Switch side the guest's own video goes to the T210's NVDEC through host1x
(nvhost-nvdec, not modelled yet: src/os/horizon/service/nvdrv.lisp) and VIC converts ([T210TRM]); an HLE of it
lands on this state. As a host back end, a Tegra's or a desktop GPU's NVDEC takes picture parameters close to
the SPS/PPS/slice fields (the class headers of NVIDIA's open-gpu-doc and open-gpu-kernel-modules, [NVOGD]);
through nvhost on Linux for Tegra, through the CUDA video API (cuvid) on desktop: an API back end, priced the same.

**Adreno / Venus, Mali video.** Qualcomm's video core (Venus, Iris) and Arm's Mali-V VPUs are driven by
firmware through message queues; Linux exposes them as V4L2 memory-to-memory devices (stateful: the firmware
parses; stateless: the driver gives the parsed parameters). A raw back end means their HFI messages ([VENUS]);
the plausible first step is the V4L2 back end below on those boards.

**VA-API and V4L2 as API back ends.** VA-API (libva: `vaCreateConfig`, `vaBeginPicture`, picture, slice and IQ
matrix buffers, `vaEndPicture`, `vaSyncSurface`) and V4L2's stateless decoder interface (the H.264 controls:
SPS, PPS, scaling matrix, decode parameters, slice parameters; [V4L2SL]) take the parsed fields the descriptions
give, so their parameter buffers are derived the same way. They are rows of `XSPE_MEDIA_HOST`, never a run-time
choice: `vaapi` on a desktop, `v4l2` on an ARM board.

## Deriving codecs

The solver derives what a build needs, only that ("if needed": a codec no machine of the build decodes is not
derived), from the descriptions and the build-time context: the codec's profile and levels the machine's
firmware used, the resolutions it shows (a console's video is a few fixed sizes), the host's CPU and GPU models
(docs/cost.md).

1. **Parsers** (done for the headers): each syntax becomes straight-line reads; what the build's streams never
   carry (H.264's interlaced fields, slice groups, 4:4:4) becomes a refusal instead of code, the checks the
   formats' semantics need stay.
2. **Entropy decoders**: CAVLC's and Huffman's code tables, CABAC's context models and state transitions, MP3's
   and AAC's Huffman codebooks are tables of the specifications, data in the descriptions; a decoder is a table
   walk the solver lays out (a table a code length, a two-level lookup, a state machine) by the cost model.
3. **Transforms and reconstruction**: the inverse transforms (H.264's integer 4x4 and 8x8, JPEG's IDCT, MDCT,
   the polyphase synthesis) are defined exactly by the specs (H.264's bit-exactly); the solver selects host
   instructions for them as isel does for guest code (src/isel), verified against the reference definition.
4. **Encoders** (for a machine that encodes: the 3DS's camera, a console's video capture) are the same tables
   inverted: the syntax written instead of read, the entropy coder from the same tables; their choices (mode
   decision, rate control) are a search the solver prices, held to a quality metric.
5. **Against FFmpeg**: each derived decoder runs on the benchmark's streams, its output equal to FFmpeg's
   (bit-exact where the spec is: H.264, the lossless parts, the integer paths) and its time in the "derived"
   column; a derived decoder replaces FFmpeg's in a build only where it is faster on that build's host.
6. **Raw engines**: the same descriptions, mapped onto an engine's command tables instead of the CPU's
   instructions ([Raw video engines](#raw-video-engines-the-plan)).

## Users

| Machine | HLE | Codecs | Through |
|---|---|---|---|
| PS3 | src/sys/ps3/lv2/codec.lisp | MP3 (the firmware's flashMP3.pic SPU codec, a frame a call) | open, put, decode, channels, sample |
| PS3 | src/sys/ps3/lv2/jpgdec.lisp | JPEG (cellJpgDec) | open, input, decode, width, height, components, color, image |
| PS Vita | src/sys/vita/hle/audiodec.lisp | MP3, AAC, ATRAC9 (sceAudiodec) | open, open-config, input, decode, channels, sample |
| PS Vita | src/sys/vita/hle/movie.lisp | H.264, AAC (sceAvcdec, SceAvPlayer): stubs today, no decode yet | — |
| Switch | src/os/horizon/service/nvdrv.lisp | H.264, VP8, VP9 (NVDEC host1x channel + VIC YUV/RGBA composition) | open-config, put, decode, width, height, sample, close |

Not users (their own decoders or not built): the PS2's IPU (src/sys/ps2/ipu.lisp: MPEG-1/2 macroblocks in Lisp,
the hardware modelled), the 3DS's Y2R (src/sys/ctr/y2r.lisp: a conversion engine, no codec), the PS3's PNG
(src/sys/ps3/lv2/pngdec.lisp over src/lib/inflate.lisp), the PSP's and the PS4's codec libraries (not HLE'd yet), the PS3's cellAdec / cellVdec / cellPamf
(not HLE'd yet). The ATRAC3 and ATRAC3plus decoders are in the FFmpeg build for the PS3's audio libraries, which
no HLE calls yet.

## Tests

- `media_ffmpeg`: MP3 frames as FFmpeg's own decoder gives them, the drain as its own, a frame after it; a JPEG in
  four pixel formats; the copies counted (staged once, decoded into the stream's slot, three conversions into guest
  memory, grey as the Y plane, nothing bounced or foreign).
- `media_nvdec_vp9`: verifies FFmpeg's VP9 `0x534e5856` (`"SNXV"`) NVDEC patch (`last_invisible`, probability table
  injection), plus NVDEC decode-order `host_media_open_config` / `host_media_sample` readback for VP9 (`"SNXV"`), VP8, and H.264
  (drained with nothing left, then decoded again).
- `media_target`, `media_target_unsafe`: pictures into the guest's target without and with
  `CTIL_MEDIA_UNSAFE_DECODE`, bit-exact against libavcodec, the copies counted, the risk shown
  ([Decoding into guest memory](#decoding-into-guest-memory)); each stream drained at its end, the held pictures
  into the target too; a packet while draining refused, and a drained stream given the stream again.
- `media_atrac` (with `-DXSPE_MEDIA_SAMPLES=ON`): FFmpeg's FATE samples, fetched at configure time into the
  package cache and never committed (cmake/mediasamples.cmake, pinned in cpmfile.json by SHA-512): ATRAC3 in a
  WAVE file (mc_sich_at3_132_small.wav: the derived WAVE extradata against the block align, 130 frames each
  starting with a sound unit) and ATRAC3plus in an OpenMG file (at3p_sample1.oma: the derived EA3 header, 451
  frames of 1488 bytes each starting with a channel unit), both decoded within 1 of FATE's PCM, FATE's own
  "oneoff" comparison (266240 and 1847296 samples). FATE has no ATRAC9 sample.
- `media_none`: every open unbuilt, a handle never made refused (its drain too), the back end's drain unbuilt;
  linked without FFmpeg.
- `media_fmt`: the derived parsers against libavcodec ([Format descriptions](#format-descriptions)).
- `lib_imgfile`, `lower_lib_imgfile`: the still pictures ([Still pictures](#still-pictures)), evaluated and lowered.
  tests/lib/imgref.py makes the files from known pixels (tests/lib/imgdata.lisp). Every pixel is held to its source; each
  length of a file below the one it needs is refused; each byte of a file changed, nothing is written outside the
  destination; each refusal says its reason.
- `isel_hostisa_media`: the command table priced, the drain's splits.
- `media_mfx` (the model's GPU; skipped without its render node): the i915 back end against libavcodec on
  tests/media/data/mfx, 0 differences in every picture of 12 streams: I-only CAVLC and CABAC, P (CAVLC,
  CABAC with explicit weights), B (CABAC pyramid with implicit weights and spatial direct; CAVLC with temporal
  direct), JVT and own scaling lists, 4 slices a picture, 98x70 and 250x142 (cropped), 1280x720.
- `media_mfxcs` (no GPU, no FFmpeg): the i915 back end's batches alone, buffers in host memory at a device's
  addresses, each picture's commands held to tests/media/data/mfx/cs.txt (a review's view of a change, no proof);
  each submit's list held to its batch: every address in a listed buffer, every listed buffer but the batch named
  by an address (a list of every buffer of the stream fails it). JPEG: every picture of tests/media/data/mfx/jpeg
  through the back end, the first five's batches held to jpeg/cs.txt, the four the engine cannot decode refused
  by name.
- `media_mfx_jpeg` (the model's GPU; skipped without its render node): the i915 back end's JPEG against libavcodec
  on tests/media/data/mfx/jpeg, 15 pictures each within 1 of libavcodec's in every sample, 4 refused by name
  ([The i915 MFX back end](#the-i915-mfx-back-end)).
- `isel_hostisa_mfx`: the i915 back end's command table priced, the drain's splits.
- `lib_media_h264`, `lower_lib_media_h264` (no FFmpeg): pure-Lisp H.264 decoder evaluated and lowered against
  FFmpeg 9.0.2 FNV-1a Y/U/V hashes on synthetic `odd_98` (98x70 cropped CABAC I/P/B display-order + flush + NVDEC
  `align=1`), `p_cavlc` (176x144 CAVLC I/P + RGBA + NV12 readback), and malformed-stream refusals.
- `media_h264_lisp` (when `FFmpeg::avcodec` is built): lowered pure-Lisp H.264 decoder verified 0-LSB bit-exact
  against FFmpeg 9.0.2 across all 14 streams in `tests/media/data/`.
- `media_bench` (label bench): [The benchmark](#the-benchmark).
- The users': `hle_codec`, `hle_jpgdec`, `lower_jpgdec`; the Vita's `vita_sys` (audiodec, in a vita build).

tests/media/data: synthetic streams made by tests/media/data/make.sh from FFmpeg's lavfi test sources (no game
content): H.264 High 176x144 (x264), AAC LC in ADTS, MP3 (LAME), a baseline JPEG. tests/media/data/mfx: the
H.264 streams of media_mfx, made by its make.sh (x264 through FFmpeg, lavfi's testsrc and testsrc2);
tests/media/data/mfx/jpeg: the JPEG pictures of media_mfx_jpeg, made by its make.sh (lavfi's patterns through
libjpeg-turbo's cjpeg).

## Decisions

The maintainer's answers (2026-12-09), and what was done:

1. **Video to the presenter, libswscale for read-back.** Done: `ctil_media_vk_ycbcr` gives the presenter's
   sampler Y'CbCr conversion ([Presenting video](#presenting-video)); the presenter's side comes with the first
   HLE that shows video. libswscale takes its SIMD path, measured against the tests' tolerances.
2. **Decoding into guest memory.** Done, with `XSPE_MEDIA_UNSAFE_DECODE` (ON for hle, OFF for mle and lle) for
   every codec; OFF keeps intra codecs ([Decoding into guest memory](#decoding-into-guest-memory), the risk).
3. **No frame threads; slice threads for multi-slice streams.** Done ([Which calls block](#which-calls-block)).
4. **ATRAC samples.** Done: FATE's ATRAC3 and ATRAC3plus samples at configure time (`-DXSPE_MEDIA_SAMPLES=ON`),
   media_atrac. FATE has no ATRAC9 sample.
5. **A Lisp switch for none.** Not added: the build model has no media-ffmpeg / media-none feature, so the Lisp
   cannot fold `host-media-open` to HOST-MEDIA-UNBUILT at transpile time, which costs one call when a decoder is
   created. The switches are added when a machine wants its codec HLE left out of a none build.
6. **The first raw engine.** i915 MFX on the UHD 630: H.264 done (`XSPE_MEDIA_HOST=i915`, [The i915 MFX back
   end](#the-i915-mfx-back-end)), bit-exact against libavcodec, run under the GPU rules (the render node only,
   never the XFCE session's display, a timeout on every device run, dmesg read after each: no hang or reset).
   JPEG done the same way on the HD 620 (`kbl`), each sample within 1 of libavcodec's (the IDCT's rounding).
7. **Benchmark re-run.** Skipped: FFmpeg is still the decoder, the baseline stays as measured.

ATRAC3 and ATRAC3plus open through `host-media-open-config` with their channel count, sample rate, block size and
optional extradata (`media_ffmpeg` exercises both). The PS3's `cellAdec` HLE is still to be added.
