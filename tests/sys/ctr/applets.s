@ applets.s - ctr_applets's program: the software keyboard and the Mii selector through APT, from its IPC.
@ SPDX-License-Identifier: GPL-3.0-or-later
@
@ APT's Initialize and the startup's Wakeup; then the keyboard three times (no text of the game's: the user
@ name "xspe" with OK; the game's own "ab"; a rule the text breaks: Cancel), each answer received as the
@ applet's exit parameter; the Mii selector's; and an applet the kit does not play (src/sys/ctr/service/apt.lisp,
@ applets.lisp). REPORT says "applets: <what> R0 R1 R2".
        .syntax unified
        .arm
        .text
        .include "ctrtest.inc"
        ctr_3dsx_header

        .equ    CONFIG, 0x000           @ r9's: the keyboard's configuration (400h), then the received one
        .equ    GOT, 0x400
        .equ    BLOCK, 0x1000           @ the text block (1000h, page-aligned)
        .equ    TEXTBLOCK, 0x14         @ its handle, kept at r9 + 0x800 + this
        .equ    PARAM, 0x18             @ the parameter event's handle, there too

        .macro  word i, value
        ldr     r0, =\value
        str     r0, [r10, #(0x80+4*\i)]
        .endm
        .macro  wordr i, reg
        str     \reg, [r10, #(0x80+4*\i)]
        .endm
        .macro  request
        mov     r0, r11
        svc     0x32
        ldr     r1, [r10, #0x84]
        ldr     r2, [r10, #0x88]
        .endm

code:   sub     sp, sp, #0x3000
        add     r9, sp, #0xFF0          @ r9 page-aligned: the block is at r9 + 1000h
        bic     r9, r9, #0xFF0
        bic     r9, r9, #0xF
        mrc     p15, 0, r10, c13, c0, 3
        ldr     r1, aptname
        ldr     r2, aptname+4
        mov     r3, #5
        mov     lr, pc
        b       service
        mov     r11, r0
        word    0, 0x00020080           @ Initialize(300h, 0)
        word    1, 0x300
        word    2, 0
        request
        ldr     r0, [r10, #0x90]
        add     r3, r9, #0x800
        str     r0, [r3, #PARAM]
        report  "Initialize"
        mov     lr, pc
        b       receive
        report  "ReceiveParameter, the startup: sender, signal, size"

        add     r0, r9, #BLOCK          @ the text block: others rw
        mov     r1, r0
        mov     r0, #3
        mov     r2, #0x1000
        mov     r3, #3
        svc     0x1E
        add     r3, r9, #0x800
        str     r1, [r3, #TEXTBLOCK]

        mov     r7, #8                  @ max_digits, max_length: 8 characters
        mov     r4, #1                  @ the keyboard: Cancel and OK, any text, no text of the game's
        mov     r5, #0
        mvn     r6, #0
        mov     lr, pc
        b       keyboard
        report  "keyboard: StartLibraryApplet"
        mov     lr, pc
        b       receive
        report  "keyboard: the exit parameter: sender, signal, size"
        ldr     r0, [r9, #(GOT+0x138)]
        ldr     r1, [r9, #(GOT+0x148)]
        add     r2, r9, #BLOCK
        ldr     r2, [r2]
        report  "keyboard: the button, the length, the text's first word"

        mov     r0, #0x61               @ the game's own text "ab" at the block's 100h
        add     r1, r9, #BLOCK
        add     r1, r1, #0x100
        strh    r0, [r1]
        mov     r0, #0x62
        strh    r0, [r1, #2]
        mov     r0, #0
        strh    r0, [r1, #4]
        mov     r4, #1
        mov     r5, #0
        mov     r6, #0x100
        mov     lr, pc
        b       keyboard
        mov     lr, pc
        b       receive
        ldr     r0, [r9, #(GOT+0x138)]
        ldr     r1, [r9, #(GOT+0x148)]
        add     r2, r9, #BLOCK
        ldr     r2, [r2]
        report  "keyboard, the game's text: the button, the length, the text's first word"

        mov     r4, #1                  @ a fixed length the user name breaks (rule 4, 8 characters)
        mov     r5, #4
        mvn     r6, #0
        mov     lr, pc
        b       keyboard
        mov     lr, pc
        b       receive
        ldr     r0, [r9, #(GOT+0x138)]
        ldr     r1, [r9, #(GOT+0x148)]
        mov     r2, #0
        report  "keyboard, a rule broken: the button, the length"

        mov     r7, #2                  @ a length of 2, which the user name "xspe" is cut to
        mov     r4, #1
        mov     r5, #0
        mvn     r6, #0
        mov     lr, pc
        b       keyboard
        mov     lr, pc
        b       receive
        ldr     r0, [r9, #(GOT+0x138)]
        ldr     r1, [r9, #(GOT+0x148)]
        add     r2, r9, #BLOCK
        ldr     r2, [r2]
        report  "keyboard, a length of 2: the button, the length, the text's first word"

        word    0, 0x00180040           @ PrepareToStartLibraryApplet(402h): the Mii selector
        word    1, 0x402
        request
        report  "Mii selector: PrepareToStartLibraryApplet"
        mov     r0, #0                  @ its configuration: zeros, the magic at 100h
        mov     r1, #0
1:      str     r0, [r9, r1]
        add     r1, r1, #4
        cmp     r1, #0x104
        bne     1b
        ldr     r0, =0x13DE28CF
        str     r0, [r9, #0x100]
        word    0, 0x001E0084           @ StartLibraryApplet(402h, 104h; no handle; the configuration)
        word    1, 0x402
        word    2, 0x104
        word    3, 0
        word    4, 0
        word    5, (0x104<<14)|2
        wordr   6, r9
        request
        report  "Mii selector: StartLibraryApplet"
        mov     lr, pc
        b       receive
        report  "Mii selector: the exit parameter: sender, signal, size"
        ldr     r0, [r9, #(GOT+0x00)]
        ldr     r1, [r9, #(GOT+0x08)]
        ldr     r2, [r9, #(GOT+0x0C)]
        report  "Mii selector: cancelled, the Guest index, the Mii's first word"
        ldrb    r0, [r9, #(GOT+0x6A)]
        ldrb    r1, [r9, #(GOT+0x6B)]
        orr     r0, r1, r0, lsl #8
        ldr     r1, [r9, #(GOT+0x0C+0x1A)]
        ldr     r2, [r9, #(GOT+0x0C+0x48)]
        report  "Mii selector: the CRC, the nickname's and the author's first words"

        word    0, 0x00060040           @ GetAppletInfo(401h), closed
        word    1, 0x401
        request
        report  "GetAppletInfo of the closed keyboard"
        word    0, 0x00180040           @ PrepareToStartLibraryApplet(40Fh), which the kit does not play
        word    1, 0x40F
        request
        report  "PrepareToStartLibraryApplet 40F"
        word    0, 0x000D0080           @ ReceiveParameter with nothing waiting
        word    1, 0x300
        word    2, 0
        request
        report  "ReceiveParameter, nothing waiting"
        svc     0x03

@ the keyboard: r4 its buttons word, r5 its input rule, r6 the game's text's offset (-1 none), r7 its max_length
@ (and max_digits 0); a configuration of zeros but for those, the text block's handle copied -> StartLibraryApplet's
@ reply in r0 to r2
keyboard:
        push    {lr}
        mov     r0, #0
        mov     r1, #0
1:      str     r0, [r9, r1]
        add     r1, r1, #4
        cmp     r1, #0x400
        bne     1b
        str     r4, [r9, #4]
        str     r5, [r9, #8]
        str     r7, [r9, #0x20]
        str     r6, [r9, #0x120]
        word    0, 0x00180040           @ PrepareToStartLibraryApplet(401h)
        word    1, 0x401
        request
        word    0, 0x001E0084           @ StartLibraryApplet(401h, 400h; the text block; the configuration)
        word    1, 0x401
        word    2, 0x400
        word    3, 0
        add     r3, r9, #0x800
        ldr     r0, [r3, #TEXTBLOCK]
        wordr   4, r0
        word    5, (0x400<<14)|2
        wordr   6, r9
        request
        pop     {pc}

@ the parameter for the application, after its event: ReceiveParameter(300h, 400h) into r9 + GOT -> r0 sender,
@ r1 signal, r2 size
receive:
        push    {lr}
        add     r3, r9, #0x800
        ldr     r0, [r3, #PARAM]
        ldr     r2, =1000000000
        mov     r3, #0
        svc     0x24
        word    0, 0x000D0080
        word    1, 0x300
        word    2, 0x400
        ldr     r0, =(0x400<<14)|2
        str     r0, [r10, #0x180]
        add     r0, r9, #GOT
        str     r0, [r10, #0x184]
        mov     r0, r11
        svc     0x32
        ldr     r0, [r10, #0x88]
        ldr     r1, [r10, #0x8C]
        ldr     r2, [r10, #0x90]
        pop     {pc}

        .balign 4
aptname: .ascii "APT:U\0\0\0"
        ctr_service_routines
        ctr_report_routines applets
        .ltorg
code_end:
        .long   0                       @ the rodata: a word, so the segment has a page
ro_end:
