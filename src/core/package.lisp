;;;; package.lisp - the CORE package: the shared vocabulary of every guest and host description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :core
  (:use :cl)
  (:export
    ;; the abstract audio state (audio.lisp), shared by the machines' sound and the audio hosts
    #:defaudenum #:aud-code #:*aud-enums* #:aud-enum-code #:aud-sat16 #:aud-q15 #:aud-f32-s16 #:aud-s16-s8 #:aud-s16-u8 #:aud-clock-sample
    #:aud-adpcm-pos #:aud-adpcm-neg #:aud-adpcm-predict #:*aud-gauss-spu* #:aud-gauss4 #:*aud-sinc* #:*aud-pan*
    #:aud-env-linear #:aud-env-exp #:aud-pan-gain #:aud-one-pole
    #:aud-biquad #:make-aud-biquad #:aud-biquad-step #:aud-bq-b0 #:aud-bq-b1 #:aud-bq-b2 #:aud-bq-a1 #:aud-bq-a2
    #:aud-delay #:make-aud-delay #:aud-dl-len #:aud-delay-step #:aud-echo-step
    #:aud-rv-refl #:aud-rv-apf-in #:aud-rv-apf-out #:aud-i3dl2 #:make-aud-i3dl2 #:aud-i3dl2-refused #:defaudbank
    #:aud-evq #:make-aud-evq #:aud-evq-n #:aud-evq-refused #:aud-ev-post #:aud-ev-due
    #:aud-rs #:make-aud-rs #:aud-rs-set #:aud-rs-in #:aud-rs-out #:aud-rs-interp #:aud-rs-hold-ticks #:aud-rs-feed
    #:aud-rs-tap
    ;; the FM voices (audfm.lisp) and the sources (audmix.lisp)
    #:aud-fm #:make-aud-fm #:aud-fm-reset #:aud-fm-write #:aud-fm-sample #:aud-fm-outs #:aud-fm-newm #:aud-fm-reg-slot
    #:aud-fm-key #:aud-fm-eg-rout #:aud-fm-chtype #:aud-fm-rhy #:aud-fm-wave #:aud-fm-exp #:*aud-fm-logsin* #:*aud-fm-exp*
    #:aud-src #:make-aud-src #:aud-src-set #:aud-src-rate #:aud-src-frame #:aud-src-push #:aud-src-take #:aud-src-n
    #:aud-src-made #:aud-src-under #:aud-src-over #:aud-src-rs
    ;; the wavetable voices (audwt.lisp)
    #:+wt-voices+ #:+wt-mem+ #:+wt-frac+ #:+wt-on+ #:+wt-16bit+ #:+wt-loop+ #:+wt-bidi+ #:+wt-back+ #:+wt-irq+ #:+wt-unsigned+ #:+wt-env-off+ #:+wt-env-attack+ #:+wt-env-decay+ #:+wt-env-sustain+ #:+wt-env-release+
    #:+wtr-on+ #:+wtr-loop+ #:+wtr-bidi+ #:+wtr-back+ #:+wtr-irq+ #:+wt-log12+ #:+wt-linear+
    #:aud-wt #:make-aud-wt #:aud-wt-mem #:aud-wt-mask #:aud-wt-gf1-16 #:aud-wt-interp #:aud-wt-scale #:aud-wt-rate
    #:aud-wt-voices #:aud-wt-mode #:aud-wt-pos #:aud-wt-step #:aud-wt-start #:aud-wt-end #:aud-wt-vmode #:aud-wt-vol
    #:aud-wt-vstart #:aud-wt-vend #:aud-wt-vinc #:aud-wt-vperiod #:aud-wt-vcount #:aud-wt-gl #:aud-wt-gr
    #:aud-wt-lphase #:aud-wt-lrate #:aud-wt-lpitch #:aud-wt-lvol #:aud-wt-irq-wave #:aud-wt-irq-vol #:aud-wt-last
    #:aud-wt-env #:aud-wt-inst #:aud-wt-log-gain #:aud-wt-gain #:aud-wt-frame #:aud-wt-bend #:aud-wt-note-step #:aud-wt-key-on
    #:aud-wt-key-off #:aud-wt-notes-frame #:*aud-wt-cents*
    #:aud-wti #:make-aud-wti #:aud-wti-start #:aud-wti-lstart #:aud-wti-lend #:aud-wti-mode #:aud-wti-root
    #:aud-wti-fine #:aud-wti-rate #:aud-wti-attack #:aud-wti-decay #:aud-wti-sustain #:aud-wti-release
    ;; the abstract graphics state (gfx.lisp), shared by the RSX and Vulkan
    #:defgfxenum #:defgfxstate #:gfx-declare-combines #:*gfx-combines* #:gfx-combine-channel-form #:gfx #:make-gfx #:copy-gfx #:gs #:gfx-ref #:gfx-code #:gfx-draw #:gfx-flip
    #:defgpu #:defgfxop #:defgfxread #:find-gpu #:gpu-name #:gpu-state #:gpu-doc #:*gpus* #:*gfx-ops* #:gfx-op #:gop-name #:gop-fn
    #:gop-params #:gop-body #:gop-writes #:gop-doc #:gfx-type-width #:defgfxrewrite #:*gfx-rewrites*
    #:gfx-rewrite-topology #:gfx-rewrite-indexed #:gfx-rewrite-count #:gfx-rewrite-source
    #:gfx-draw-indirect #:gfx-clear #:gfx-clear-masked #:gfx-descriptor #:gfx-dispatch #:gfx-dispatch-indirect #:gfx-collect-writes #:*gfx-fields* #:*gfx-enums* #:gfx-enum-names #:gfx-enum-code
    #:gfx-find-field
    ;; cost models (cost.lisp): one per host ISA, chosen at build time
    #:defcostmodel #:cost-entry #:make-cost-entry #:cost-entry-p #:cost-lat #:cost-rtp #:cost-uops
    #:cost-ports #:cost-src #:cost-model #:cost-model-p #:costm-name #:costm-isa #:costm-role #:costm-unit
    #:costm-doc #:costm-props #:*cost-models* #:*cost-cpu* #:*cost-gpu* #:*cost-gpu-device* #:find-cost-model
    #:cost-class-entry #:cost-model-classes #:cost-units
    #:defcostkinds #:*cost-kinds* #:cost-kind-units #:defvkcost #:defapicall #:*api-call-fields* #:*api-calls* #:register-api-call #:api-call-props #:costm-commands #:cost-command-groups #:cost-fit-price #:cost-command-price
    #:*driver-bans* #:driver-banned #:driver-ban
    #:*cost-sem-kinds* #:cost-sem-kinds #:cost-sem-entry #:generic-cpu #:generic-gpu
    #:copy-gfx-field #:gff-group #:gff-name #:gff-slot #:gff-type #:gff-index #:gff-count #:gff-binding #:gff-event #:gff-part #:gff-default #:gfx-field #:gfx-field-p #:gfx-lisp-type #:gfx-slot-spec #:gfx-sym #:make-gfx-field
    #:gfx-same #:gfx-place-get #:gfx-changes-at #:gfx-deps #:gfx-bit-fields #:gfx-solve-monotone #:gfx-solve-word
    #:u1 #:u2 #:u3 #:u4 #:u5 #:u6 #:u7 #:u8 #:u16 #:u24 #:u32 #:u64 #:u128 #:s8 #:s16 #:s32 #:s64 #:f32 #:f64 #:v128
    #:*ctil-entries* #:*ctil-engines* #:*ctil-hosts* #:*ctil-state* #:*ctil-state-except* #:*guest-memory* #:*isas* #:add-overflow #:b2i #:bit-at
    #:bit-field #:bits-f32 #:bits-f64 #:bswap #:carry-out #:clz #:copy-insn-info #:copy-isa-info
    #:cpu #:ctz #:decode-tree #:defhost #:define-decoder #:define-engine-entry #:defstore #:define-entry #:define-executor #:define-index-executor #:define-state #:define-state-mirror #:definsn
    #:defisa #:f32-bits #:f64-bits #:find-insn #:find-isa #:guest-page #:host-mem-read128
    #:host-mem-read16 #:host-mem-read32 #:host-mem-read64 #:host-mem-read8 #:host-mem-write128
    #:host-mem-hash #:host-mem-zero #:host-mem-write16 #:host-mem-write32 #:host-mem-write64 #:host-mem-write8 #:host-newline
    #:*guest-wide-memory* #:*wmem-layout* #:guest-wide-page #:wmem-read #:wmem-write #:smem-read #:smem-write #:host-wmem-reserve
    #:host-wmem-read8 #:host-wmem-read16 #:host-wmem-read32 #:host-wmem-read64 #:host-wmem-read128
    #:host-wmem-write8 #:host-wmem-write16 #:host-wmem-write32 #:host-wmem-write64 #:host-wmem-write128
    #:host-mem-cas32 #:host-mem-cas64 #:host-wmem-cas8 #:host-wmem-cas16 #:host-wmem-cas32 #:host-wmem-cas64
    #:host-wmem-cas128 #:mem-cas #:wmem-cas #:wmem-cas128 #:cas-mem #:cas-mem128
    #:host-wmem-rmw8 #:host-wmem-rmw16 #:host-wmem-rmw32 #:host-wmem-rmw64 #:host-wmem-cmpxchg128 #:rmw-mem #:rmw-op
    #:host-line-lock #:host-line-unlock #:line-locked #:line-stored
    ;; page tables (pt.lisp)
    #:defptentry #:defptfmt #:defpt #:pt-build-form #:pt-translate #:pt-read #:pt-write #:pt-span #:pt-entry
    #:pt-field #:pt-map #:pt-unmap #:pt-protect #:pt-reset #:pt-invalidate #:pt-layout #:pt-set-layout
    #:pt-full-count #:pt-form #:+pt-read+ #:+pt-write+ #:+pt-exec+ #:+pt-user+ #:+pt-not-present+ #:+pt-denied+
    #:+pt-reserved+ #:+pt-size+
    ;; worker processes for a long search at build time (worker.lisp)
    #:worker-map #:worker-count #:*workers* #:*worker-counts*
    ;; independent loops: lanes and workers at run time (par.lisp)
    #:independent #:par-worker #:+par-workers-max+
    #:host-write-dec #:host-write-hex #:host-write-string #:host-write-udec #:host-write-char #:host-write-buf #:host-fresh-line #:text-hosts #:text-put-int #:insn #:insn-asm #:insn-body
    #:insn-doc #:insn-encoding #:insn-fields #:insn-fn #:insn-fn-name #:insn-index #:insn-info
    #:insn-info-p #:insn-isa #:insn-mask #:insn-match #:insn-name #:isa-doc #:isa-encode
    #:isa-endian #:isa-fields-of #:isa-listing #:isa-info #:isa-info-p #:isa-insn-list #:isa-insns #:isa-name
    #:isa-state #:isa-width #:lane #:lowest-run #:make-insn-info #:make-isa-info #:mem-read
    #:mem-write #:define-code-watch #:*code-watches* #:ones #:parse-encoding #:popcnt #:register-insn #:rotl
    #:rotr #:saturate #:set-lane #:sext #:vlanes #:vmap #:vsplat #:wrap
    ;; texel formats, layouts and their derived matches (texfmt.lisp)
    #:deftexfmt #:texfmt-code #:texfmt #:texfmt-p #:make-texfmt #:tf-name #:tf-code #:tf-words #:tf-codec
    #:tf-block #:tf-channels #:tf-usage #:tf-host #:tf-props #:*texfmts* #:texfmt-register #:texfmt-find
    #:texfmt-fields #:texfmt-field #:texfmt-block-bytes #:texfmt-used-fields #:texfmt-plan #:texfmt-select
    #:texfmt-cost #:texfmt-swizzle #:texfmt-repack-form #:texfmt-widen #:texfmt-f16-f32-bits
    #:texfmt-f24-f32-bits #:texfmt-f32-unorm #:texfmt-uf-f32-bits #:texfmt-f32-uf #:texfmt-load-form #:texfmt-store-form #:texfmt-store-kind-form #:define-texfmt-texel
    #:defcodec-const #:defcodec-table #:defcodec-fn #:*codec-consts* #:*codec-tables* #:*codec-fns*
    #:bc1-texel #:bc2-texel #:bc2-texel-words #:bc3-texel #:bc3-texel-words #:bc4-unorm-texel #:bc4-snorm-texel #:bc5-unorm-texel #:bc5-snorm-texel #:bc6h-uf16-texel #:bc6h-sf16-texel #:bc6h-texel-words #:*bc6-px* #:bc7-texel #:e5b9g9r9-texel #:e5b9g9r9-texel-words #:astc-texel #:+astc-error-rgba+ #:etc2-rgb-texel #:etc2-rgb-a1-texel #:etc2-rgba-texel #:eac-r11-unorm-texel #:eac-r11-snorm-texel #:eac-rg11-unorm-texel #:eac-rg11-snorm-texel #:*texfmt-codec-decodes* #:texfmt-codec-decode #:texfmt-decode-texfmt #:texfmt-texel #:texfmt-texel-p #:texfmt-texel-bytes #:texfmt-morton-2d #:texfmt-morton-3d #:texfmt-gs-addr32 #:texfmt-gs-addr16 #:texfmt-gs-addr8 #:texfmt-gs-addr4 #:texfmt-field-bits #:texfmt-fits
    #:*texfmt-guest-code*
    ;; the programmable pipeline (shade.lisp): values, interfaces, the shading machine
    #:fmap #:deflane #:*shade-lanes* #:defvec #:*shade-vecs* #:vec4 #:vec4-bits #:vec4-splat #:vec4-ref #:vec4-float #:vec4-swizzle #:vec4-merge #:vec4-dot #:fsat
    #:fmax2 #:fmin2 #:fclamp #:fconst #:fexp2 #:fexp #:flog2 #:fsin #:fcos #:fpow #:fapprox
    #:f32-floor #:f32-fract #:f32-sign #:shade-cond-mask #:shade-cond-lane #:shade-write-merge #:f16-bits #:bits16-f32
    #:shade-iface #:make-shade-iface #:shade-iface-reset #:shade-iface-input #:shade-iface-output
    #:shade-slots #:shade-samplers #:+shade-sample-project+ #:+shade-sample-shadow+ #:+shade-sample-array+
    #:shade #:make-shade #:shade-reset #:shade-sample #:shade-tex-sample #:shade-tex-fetch #:shade-tex-gather
    #:shade-tex-query #:shade-derivative #:shade-temps #:shade-consts
    #:shade-stack #:shade-pack-unorm8 #:shade-pack-snorm8 #:shade-pack-unorm16 #:shade-pack-half
    #:shade-unpack-unorm8 #:shade-unpack-snorm8 #:shade-unpack-unorm16 #:shade-unpack-half
    #:shade-srgb-encode #:shade-srgb-decode
    #:shade-temp #:shade-set-temp #:shade-in #:shade-set-in #:shade-out #:shade-set-out
    #:shade-const #:shade-set-const #:shade-cc #:shade-set-cc #:shade-addr #:shade-set-addr
    ;; the ISA in scope (isa.lisp) and register files (regs.lisp): docs/norm.md, topic 1
    #:with-isa #:%isa #:*isa-context* #:isa-in-scope #:isa-key #:static-value
    #:defregs #:reg #:reg0 #:set-reg #:set-reg-ext #:find-regs #:regs-file #:regs-files
    #:regfile #:regfile-p #:rf-name #:rf-count #:rf-width #:rf-storage #:rf-zero #:rf-zero-reads
    #:rf-slot #:rf-role #:rf-scratch #:rf-fields #:rf-uniform #:rf-doc
    #:rf-alias #:rf-join #:rf-view-p #:regs-views #:rf-storage-bits
    ;; flags as registers (regs.lisp): docs/norm.md, topic 2
    #:reg-field #:set-reg-field #:set-reg-fields #:rf-field
    ;; exceptions and traps (exc.lisp): docs/norm.md, topic 3
    #:raise #:defexceptions #:find-exceptions #:exception-kinds #:exception-code #:*exception-kinds*
    ;; control flow and delay slots (flow.lisp): docs/norm.md, topic 4
    #:defstack #:find-stack #:push-token #:pop-token
    #:defcontrol #:find-control #:defspecifiers #:find-specifier #:find-mode-field #:insn-pc #:branch-to #:pc-rel #:link-address #:nullify #:branch-now
    #:set-reg-load #:end-block #:step-begin #:step-end
    ;; lanes (vec.lisp): docs/norm.md, topic 5; LSB-0 canonical, big-endian a view
    #:lane-le #:set-lane-le #:vlanes-le #:lane-be #:set-lane-be #:vlanes-be
    ;; the AES tables and transformations of [FIPS197] (aes.lisp)
    #:aes-gf-mul #:aes-sbox-entry #:aes-shift-index #:*aes-sbox* #:*aes-inv-sbox*
    #:*aes-mul2* #:*aes-mul3* #:*aes-mul9* #:*aes-mul11* #:*aes-mul13* #:*aes-mul14*
    #:aes-shift-byte #:aes-mix-byte #:aes-shift-rows #:aes-inv-shift-rows #:aes-sub-bytes #:aes-inv-sub-bytes
    #:aes-mix-columns #:aes-inv-mix-columns #:aes-sub-word #:aes-rot-word
    ;; undefined values and a model's choices (undef.lisp): docs/norm.md, topic 6
    #:undefined #:undefined-behavior #:model-choice #:*undefined*
    ;; arithmetic helpers moved from the ISAs (bits.lisp): docs/norm.md, topic 7
    #:borrow-out #:sub-overflow #:even-parity #:sats #:satu #:sats-p #:satu-p #:as-int
    #:avgr #:absdiff #:cls #:bitrev #:mulh #:lut3 #:lut3-bits #:lut3-expression
    ;; memory and byte order (mem.lisp): docs/norm.md, topic 8
    #:*mem-layout* #:defmem #:find-mem #:mem #:set-mem #:ea #:mem-order
    #:host-ea #:host-ea-r4o28 #:host-mem-alias #:host-map-kind #:defmem-host-map
    ;; a machine's memory map under an ISA's accesses (bus.lisp)
    #:defbus #:defbusmap #:defbus-fault-host #:bus-mmio-mechanism
    #:host-fmem-share #:host-fmem-display #:host-fmem-alias #:host-fmem-unalias #:host-wmem-alias #:host-wmem-unalias #:host-wmem-zero
    ;; CPU models (model.lisp): docs/norm.md, topic 9
    #:defmodel #:with-model #:model-case #:feature-case #:model-value #:model-has
    #:build-case #:build-has #:build-value
    ;; calling conventions as data (abi.lisp)
    #:defabi #:defabi-isa #:abi #:abi-object-model #:abi-om #:define-rtti #:rtti-name-hash #:abi-reg-number #:abi-reg-dwarf #:abi-args #:abi-results #:abi-reserved
    #:abi-fixed-regs #:abi-of-build #:abi-hosts #:abi-isa-names #:abi-of-host #:abi-number #:abi-dwarf
    #:host-model #:host-dynamic-p #:host-model-case #:host-model-of
    ;; the host locks and the sections that run without one (lock.lisp)
    #:deflock #:weak-section #:strongly #:weak-globals #:lock-free-hosts
    ;; calls once for each page (host.lisp, docs/ctil.md)
    #:define-paged #:storeless-hosts
    ;; the waits (wait.lisp)
    #:defwait #:wait-until #:wait-for #:wait-plan #:wait-price #:host-wait-late #:host-wait-run
    #:wait-way-sleep #:wait-way-spin-pause #:wait-way-spin-mwaitx #:wait-way-sleep-pause #:wait-way-sleep-mwaitx
    #:find-model #:isa-model #:model-prop #:model-features #:model-has-all #:family-models #:*models*
    #:define-model-family #:with-family-models #:model-isa-of
    ;; the IEEE 754 primitives on bit patterns (float.lisp, docs/float.md)
    #:fadd #:fsub #:fmul #:fdiv #:fsqrt #:ffma #:ffma-scale #:frem #:fround-int #:fmin #:fmax #:fminnum #:fmaxnum
    #:fcvt #:fcvt-to-int #:int-to-f #:feq #:flt #:fle #:funord #:fcmp-signals #:fneg #:fabs #:fcopysign
    #:fnan-p #:fsnan-p #:finf-p #:fzero-p #:fsubnormal-p #:fsign #:fquiet #:fdefault-nan #:fflags
    #:fdaz #:fftz #:+fflag-invalid+ #:+fflag-divzero+ #:+fflag-overflow+ #:+fflag-underflow+
    #:+fflag-inexact+ #:*float-formats* #:*rounding-modes* #:float-format
    #:float-sign-bit #:float-desc #:fround-parts #:fsig #:funit-exp #:fcanon #:finfinity
    ;; DEC's floating formats F, D, G, H (decflt.lisp, docs/float.md)
    #:*dec-float-formats* #:dec-canon #:dec-sign #:dec-exp #:dec-frac #:dec-zero-p #:dec-reserved-p
    #:dec-sig #:dec-uexp #:dec-pack #:dec-negate #:dec-mag #:dec-key #:dec-result #:with-dec-arith
    #:with-dec-convert #:dec-round-sig #:dec-round-shift #:dec-shr-sticky #:dec-mul-shr #:dec-mul-floor #:dec-div-shl
    #:dec-bits #:dec-we #:dec-wf #:dec-bias #:dec-precision #:dec-emax
    #:+dec-ok+ #:+dec-overflow+ #:+dec-underflow+
    ;; the elementary functions on :ext144 (fwide.lisp, docs/float.md)
    #:wide #:wadd #:wsub #:wmul #:wdiv #:wsqrt #:wide-odd #:wide-const #:wide-ratio #:+wide-pi+ #:+wide-ln2+
    #:+wide-one+ #:wide-tail #:wide-lead-exp #:wide-scale #:wide-sin #:wide-cos #:wide-tan #:wide-cot
    #:wide-atan2 #:wide-exp2m1 #:wide-log2 #:wide-log2p1
    ;; a kernel driver's ioctl argument structs and request numbers (kmd.lisp)
    #:defkmd-struct #:*kmd-structs* #:kmd-struct #:kmd-field #:kmd-layout #:kmd-type-size #:kmd-type-align #:kmd-ioc
    #:kmd-sizeof #:kmd-off
    ;; a device node's driver: the unix resolute's primitives, the reference kernel's block (kmd.lisp)
    #:host-dev-open #:host-dev-close #:host-dev-ioctl #:host-dev-arg-clear #:host-dev-arg-set32 #:host-dev-arg-set64
    #:host-dev-arg-get32 #:host-dev-arg-get64 #:host-dev-arg-addr #:host-dev-arg-is #:host-dev-map #:host-dev-unmap
    #:host-dev-map-write32 #:host-dev-map-read32 #:host-dev-map-addr #:host-dev-map-to-guest #:host-dev-now-ns #:host-dev-errno #:host-dev-say-errno
    #:*dev-arg* #:*dev-errno* #:*dev-maps* #:*dev-now-ns* #:+dev-arg-base+ #:dev-ref-get #:dev-ref-set #:dev-ref-map-bytes
    #:dev-ref-open #:dev-ref-ioctl #:dev-ref-map
    ;; host facts for code that writes machine code (native.lisp)
    #:slot-offset #:entry-address
    ;; hooking shared by the HLE platforms: prototypes, formal types, ABIs (hook.lisp)
    #:*hook-families* #:*hook-structs* #:*hook-decls* #:*hook-bodies* #:*hook-types* #:*hook-effects* #:*hook-vias* #:hook-check-via #:*hook-installs* #:hook-check-install #:hook-check-at #:hook-check-vtable #:hook-vtable-decls #:hook-check-outcomes #:hook-syscalls #:hook-syscall-bind #:hook-syscall-entries #:hook-abi-gprs
    #:hook-type-p #:hook-int-bits #:hook-signed-p #:hook-float-p #:hook-wide-p #:hook-lisp-type #:hook-narrow
    #:hook-split #:hook-check-proto #:hook-declare #:hook-decls-of #:hook-struct-fields #:hook-subst-fields
    #:hook-layout #:hook-ret-place #:hook-clobbers #:hook-abi-caller-saved #:hook-clobbers-given #:hook-u64-arg
    #:hook-declare-syscall #:hook-swi-arg-form #:define-swi-hook-macro #:define-swi-dispatch
    ;; signature matching: code patterns found by one built tree (sigmatch.lisp)
    #:sigmatch-hex #:sigmatch-tree #:sigmatch-forms #:defsigmatch
    ;; declared call effects and side-effect metadata (call.lisp)
    #:defcall #:*calls* #:find-call #:all-calls #:all-call-names #:call-info #:call-info-p
    #:call-name #:call-c-name #:call-state-var #:call-state-type #:call-params #:call-param-bits
    #:call-result #:call-result-bits #:call-memory #:call-channels #:call-blocking
    #:call-registers #:call-flags #:call-end-block-p #:call-doc
    #:call-reads-memory-p #:call-writes-memory-p #:call-space-hook-p
    #:call-stalls-p #:call-halts-p #:call-yields-p #:call-blocks-p #:call-blocking-slots
    #:call-exit-mask #:call-running-test #:call-reads-slots #:call-writes-slots
    #:call-reads-regs #:call-writes-regs #:call-reads-flags #:call-writes-flags
    #:call-side-effects-summary
    ;; zero copy as a solver strategy: a backend's buffer facts, the plan's branch, the run's class (bufplan.lisp)
    #:define-buffer-host #:define-buffer #:define-buffer-flow #:define-buffer-copy
    #:bufplan-case #:bufplan-copy-case #:bufplan-read-case #:bufplan-memory-case #:bufplan-set-class
    #:bufplan-count #:bufplan-sample #:bufplan-counter-report #:bufplan-counters-reset
    #:bufplan-unread-buffers #:bufplan-table #:bufplan-copy-table #:bufplan-reads-table))
