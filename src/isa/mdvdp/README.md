<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# mdvdp: the picture of the Mega Drive's VDP in mode 5

`mode5.lisp` is the picture as one `deflayers`: two planes of cells that scroll, a window over plane A, sprites
in a linked list with their limits per line, masking and collision, shadow and highlight. The machine's side is
`src/sys/md/render.lisp`; the ports, DMA and interrupts are `src/sys/md/vdp.lisp`.

Not described: mode 4, interlace mode 2, the VDP's cache of the sprite table's first words.
