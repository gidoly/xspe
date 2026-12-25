# SPDX-License-Identifier: GPL-3.0-or-later
# tools/gui: xspe's kit builder (README.md). POSIX make and the system's cc.
#   make            xmb, the GUI, which also has the tools of the command line (cli.c): --build, --options, ...
#   make xmbtools   xmb with no window (nofe.c): the tools of the command line, with the system's cc alone
#   make check      the tests through xmbtools (tests/: the regular expressions, file(RELATIVE_PATH), cmake_path,
#                   directory properties, digests, the find_ commands and the source checks against cmake's
#                   answers, a shared library, a machine's options read from its description, a C compiler
#                   that makes no program)
#   make fonts      font.h again from the misc-fixed 5x8 PCF file (fontgen.c)
#   make dos        xmb.exe, xmb on MS-DOS under a DPMI host (dosfe.c, the flat look), with DJGPP's cross compiler
#   make xmbflat    xmb on SDL 3 with the flat look of MS-DOS and its 8x8 letters, to see that look without DOS
#   make check-state  where the source clone and the builds go (tests/state.sh), a part of make check
#   make check-xmb  the cross-bar GUI's tests (tests/xmb.sh), with SDL's offscreen driver
#   make check-ui   xmb's Lisp logic (ui/*.lisp, lowered by ctil) against tests/ui.txt
#   make xmb        the cross-bar GUI, ./xmb: SDL 3 and FreeType through pkg-config, fontconfig when it is there
#   make win-xmb    w64/xmb.exe for Windows with MinGW-w64 (WINCC; WINPKG a pkg-config that finds SDL 3 and FreeType)
CC = cc
# the compiler of the programs that run during the build (ctil0): this machine's, also when CC is a cross compiler
HOSTCC = cc
GUI_VER_SH = git rev-list --count HEAD -- . >/dev/null 2>&1 && printf 'r%s-%s' "$$(git rev-list --count HEAD -- .)" "$$(git log -1 --format=%h -- .)" || echo unknown
# where the source clone, the builds, the config and the log go (../state; docs/design.md, "Where state goes"): 0,
# beside the program; 1, the platform's folders with no exception (macOS). make clean when it changes
FILE_SPEC_COMPLIANT = 0
CFLAGS = -std=c99 -O2 -g -Wall -Wextra -Wno-unused-parameter -DXSPE_FILE_SPEC_COMPLIANT=$(FILE_SPEC_COMPLIANT)
STATEH = ../state/state.h ../ctil/resolute/statedir.h
CORE = front.o build.o cmk.o mach.o rx.o sexp.o mopts.o proc.o sync.o state.o
# the tools of the command line (cli.c): xmb runs them before it opens its window
CLIOBJS = cli.o isa.o
# xmb on MS-DOS: the back end dosfe.c, the 8x8 letters of bfont.c, the flat look (XMB_FLAT); ui.c (ctil0 on this
# machine) is compiled on its own, as ui.o is
XMBDOSSRCS = xmb.c uihost.c xargs.c dosfe.c bfont.c ftlay.c draw.c metro.c icons.c wave.c front.c build.c cmk.c mach.c \
	rx.c sexp.c mopts.c proc.c sync.c cli.c isa.c spawn.c ../state/state.c
DJGPP = i586-pc-msdosdjgpp-gcc
FONTDIR = /usr/local/share/fonts/misc
PKG_CONFIG = pkg-config
USE_LIBGIT2 = auto
RSVG = rsvg-convert
# xmb's objects apart from its back end (xplat.h) and its letters (ftext.h)
XMBCORE = xmb.o ui.o uihost.o xargs.o $(CORE) $(CLIOBJS) draw.o metro.o ftlay.o icons.o wave.o
XMBOBJS = $(XMBCORE) sdlfe.o ftext.o
# the same xmb with no screen (nofe.c) and the 8x8 letters (bfont.c): only the tools, for make check
XMBTOBJS = $(XMBCORE) nofe.o bfont.o
# xmb on SDL 3 with the look of MS-DOS (XMB_FLAT, bfont.c), to see that look without DOS
XMBFOBJS = xmbflat.o ui.o uihost.o xargs.o $(CORE) $(CLIOBJS) draw.o metro.o ftlay.o icons.o wave.o sdlfe.o bfont.o
# xmb's logic in Lisp (ui/, the static subset, README.md "The Lisp UI"): ctil0, the C99 ctil of tools/btil built
# with this cc, lowers it to ui.c with the prefix gui; its host calls are in ui/xmbhost.h, its trap in uihost.c
BTIL = ../btil/src
BTILSRCS = $(BTIL)/main.c $(BTIL)/obj.c $(BTIL)/names.c $(BTIL)/ival.c $(BTIL)/reader.c $(BTIL)/print.c \
	$(BTIL)/eval.c $(BTIL)/builtin.c $(BTIL)/lower.c $(BTIL)/lower_cbc.c $(BTIL)/engine.c $(BTIL)/worker.c \
	$(BTIL)/pool.c $(BTIL)/gpudisp.c $(BTIL)/prof.c $(BTIL)/digest.c $(BTIL)/pack.c $(BTIL)/runcache.c $(BTIL)/engines0.c $(BTIL)/paths.c
CTILRT = ../ctil/resolute/common
UILISP = ../../src/core/package.lisp ../../src/core/types.lisp ../../src/core/bits.lisp ../../src/core/host.lisp \
	ui/package.lisp ui/edit.lisp

all: xmb

front.o: front.c port.h front.h sync.h build.h cmk.h mach.h spawn.h mopts.h proc.h $(STATEH)
	$(CC) $(CFLAGS) -DGUI_SRC=\"`cd ../.. && pwd`\" -c front.c
state.o: ../state/state.c $(STATEH)
	$(CC) $(CFLAGS) -c ../state/state.c
sync.o: sync.c port.h sync.h $(STATEH)
	$(CC) $(CFLAGS) `test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && echo -DXSPE_HAVE_LIBGIT2 && $(PKG_CONFIG) --cflags libgit2` -c sync.c
build.o: build.c port.h build.h cmk.h mach.h proc.h $(STATEH)
	$(CC) $(CFLAGS) -DGUI_SRC=\"`cd ../.. && pwd`\" -DGUI_VERSION=\"`$(GUI_VER_SH)`\" -c build.c
cmk.o: cmk.c port.h cmk.h rx.h proc.h
	$(CC) $(CFLAGS) -c cmk.c
draw.o: draw.c port.h draw.h font.h
	$(CC) $(CFLAGS) -c draw.c
rx.o: rx.c port.h rx.h
	$(CC) $(CFLAGS) -c rx.c
mach.o: mach.c port.h mach.h cmk.h $(STATEH)
	$(CC) $(CFLAGS) -c mach.c
sexp.o: sexp.c port.h sexp.h cmk.h
	$(CC) $(CFLAGS) -c sexp.c
mopts.o: mopts.c port.h mopts.h sexp.h cmk.h
	$(CC) $(CFLAGS) -c mopts.c
proc.o: proc.c port.h proc.h
	$(CC) $(CFLAGS) -c proc.c
isa.o: isa.c port.h isa.h sexp.h cmk.h
	$(CC) $(CFLAGS) -c isa.c

xmb: $(XMBOBJS)
	$(CC) $(CFLAGS) -o xmb $(XMBOBJS) `$(PKG_CONFIG) --libs sdl3 freetype2` \
		`$(PKG_CONFIG) --exists fontconfig && $(PKG_CONFIG) --libs fontconfig` \
		`test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && $(PKG_CONFIG) --libs libgit2` -lm

xmbtools: $(XMBTOBJS)
	$(CC) $(CFLAGS) -o xmbtools $(XMBTOBJS) \
		`test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && $(PKG_CONFIG) --libs libgit2` -lm

xmbflat: $(XMBFOBJS)
	$(CC) $(CFLAGS) -o xmbflat $(XMBFOBJS) `$(PKG_CONFIG) --libs sdl3` \
		`test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && $(PKG_CONFIG) --libs libgit2` -lm
xmbflat.o: xmb.c port.h front.h proc.h cmk.h mach.h draw.h metro.h ftext.h icons.h mopts.h xplat.h wave.h ui/xmbhost.h $(STATEH)
	$(CC) $(CFLAGS) -DXMB_FLAT=1 -o xmbflat.o -c xmb.c

xmb.o: xmb.c port.h front.h proc.h cmk.h mach.h draw.h metro.h ftext.h icons.h mopts.h xplat.h wave.h ui/xmbhost.h $(STATEH)
	$(CC) $(CFLAGS) -c xmb.c
xargs.o: xargs.c port.h xplat.h draw.h front.h cli.h cmk.h $(STATEH)
	$(CC) $(CFLAGS) -c xargs.c
nofe.o: nofe.c port.h xplat.h draw.h front.h
	$(CC) $(CFLAGS) -c nofe.c
ftlay.o: ftlay.c port.h ftext.h draw.h
	$(CC) $(CFLAGS) -c ftlay.c
bfont.o: bfont.c port.h ftext.h metro.h draw.h
	$(CC) $(CFLAGS) -c bfont.c
ctil0: $(BTILSRCS)
	$(HOSTCC) -std=c99 -O1 -w -DCTIL_NO_GPU -I$(CTILRT) -DCTIL_PRELUDE=\"$$PWD/../ctil/lisp/prelude.lisp\" \
		-DCTIL_CLSYMS=\"$$PWD/../ctil/lisp/clsyms.lisp\" -o ctil0 $(BTILSRCS) -lm -lpthread
ui.c: ctil0 $(UILISP) ui/xmbhost.h
	./ctil0 --emit ui.c --prefix gui -R ui/xmbhost $(UILISP)
ui.o: ui.c
	$(CC) -std=c99 -O2 -w -I$(CTILRT) -c ui.c
uihost.o: uihost.c ui/xmbhost.h
	$(CC) $(CFLAGS) -c uihost.c
wavetest: tests/wavetest.c wave.o wave.h
	$(CC) $(CFLAGS) -o wavetest tests/wavetest.c wave.o -lm

pathtest: tests/pathtest.c port.h prog.h
	$(CC) $(CFLAGS) -o pathtest tests/pathtest.c

proctest: tests/proctest.c proc.o proc.h
	$(CC) $(CFLAGS) -o proctest tests/proctest.c proc.o

uitest: tests/uitest.c ui.o uihost.o
	$(CC) $(CFLAGS) -I. -o uitest tests/uitest.c ui.o uihost.o -lm
cli.o: cli.c port.h cli.h cmk.h front.h isa.h mach.h $(STATEH)
	$(CC) $(CFLAGS) -c cli.c
metro.o: metro.c port.h metro.h draw.h
	$(CC) $(CFLAGS) -c metro.c
wave.o: wave.c wave.h
	$(CC) $(CFLAGS) -c wave.c
xspe_icon.h: ../../dist/mascot.svg
	@if command -v $(RSVG) >/dev/null 2>&1; then \
		$(RSVG) -w 256 -h 256 ../../dist/mascot.svg | \
		od -An -tx1 -v | \
		awk 'BEGIN { print "/* dist/mascot.svg drawn at 256x256 as PNG */"; print "static const unsigned char xspe_icon_png[] = {" } \
		     { for (i = 1; i <= NF; i++) printf "0x%s,", $$i; print "" } \
		     END { print "};" }' > xspe_icon.h.tmp && mv xspe_icon.h.tmp xspe_icon.h; \
	else \
		rm -f xspe_icon.h; \
	fi

sdlfe.o: sdlfe.c port.h xplat.h front.h draw.h ftext.h xspe_icon.h
	$(CC) $(CFLAGS) `$(PKG_CONFIG) --cflags sdl3` `test -f xspe_icon.h && echo -DGUI_HAVE_ICON` -c sdlfe.c
ftext.o: ftext.c port.h ftext.h metro.h draw.h
	$(CC) $(CFLAGS) `$(PKG_CONFIG) --cflags freetype2` \
		`$(PKG_CONFIG) --exists fontconfig && echo -DHAVE_FC && $(PKG_CONFIG) --cflags fontconfig` -c ftext.c
icons.o: icons.c port.h icons.h front.h ftext.h metro.h draw.h
	$(CC) $(CFLAGS) -c icons.c

dos: xmb.exe

xmb.exe: $(XMBDOSSRCS) ui.c *.h ui/xmbhost.h $(STATEH)
	$(DJGPP) -std=c99 -O2 -w -march=i486 -I$(CTILRT) -o uidos.o -c ui.c
	$(DJGPP) $(CFLAGS) -U__STRICT_ANSI__ -march=i486 -DXMB_FLAT=1 -DGUI_VERSION=\"`$(GUI_VER_SH)`\" -o xmb.exe $(XMBDOSSRCS) uidos.o -lm

# Windows: one code path for each system, chosen when it is compiled (proc.c, wwin.c, win/winport.c); win/ holds
# the POSIX headers that Windows' C library has not
WINCC = x86_64-w64-mingw32-gcc
WINRC = x86_64-w64-mingw32-windres
WINPKG = x86_64-w64-mingw32-pkg-config
WINCORE = front.c build.c cmk.c proc.c sync.c mach.c rx.c sexp.c mopts.c cli.c isa.c win/winport.c ../state/state.c
WINFLAGS = $(CFLAGS) -Iwin -DGUI_SRC=\"\" -DGUI_VERSION=\"`$(GUI_VER_SH)`\"

win-xmb: w64/xmb.exe

# xspe_icon.h: Wimsy for the window's icon and the boot (sdlfe.c's xp_mark), drawn on this machine as sdlfe.o's
w64/xmb.exe: xmb.c ui.c uihost.c xargs.c sdlfe.c draw.c metro.c ftext.c ftlay.c icons.c wave.c $(WINCORE) *.h win/*.h win/sys/*.h $(STATEH) \
		win/utf8.rc win/utf8.manifest xspe_icon.h
	mkdir -p w64
	$(WINRC) -I win -O coff -i win/utf8.rc -o w64/utf8-rc.obj
	$(WINCC) $(WINFLAGS) `$(WINPKG) --cflags sdl3 freetype2` `test -f xspe_icon.h && echo -DGUI_HAVE_ICON` \
		`test "$(USE_LIBGIT2)" != 0 && $(WINPKG) --exists libgit2 && echo -DXSPE_HAVE_LIBGIT2 && $(WINPKG) --cflags libgit2` \
		-I$(CTILRT) -o w64/xmb.exe xmb.c ui.c uihost.c xargs.c sdlfe.c draw.c metro.c ftext.c ftlay.c icons.c wave.c $(WINCORE) w64/utf8-rc.obj \
		`$(WINPKG) --libs sdl3 freetype2` \
		`test "$(USE_LIBGIT2)" != 0 && $(WINPKG) --exists libgit2 && $(WINPKG) --libs libgit2` -lm

fontgen: fontgen.c
	$(CC) $(CFLAGS) -o fontgen fontgen.c

fonts: fontgen
	gzip -dc $(FONTDIR)/5x8-ISO8859-1.pcf.gz > fontgen.s.pcf
	./fontgen small fontgen.s.pcf > font.h
	rm -f fontgen.s.pcf

# xmbtools with no source tree of its own, as a release's: tests/state.sh, each layout this system has
STATESRCS = front.c build.c cmk.c mach.c sync.c cli.c xargs.c xmb.c ../state/state.c
STATEOBJS = rx.o sexp.o mopts.o proc.o isa.o ui.o uihost.o draw.o metro.o ftlay.o icons.o wave.o nofe.o bfont.o
STATECC = $(CC) $(CFLAGS) -UXSPE_FILE_SPEC_COMPLIANT -DGUI_SRC=\"\" -DGUI_VERSION=\"state\" \
	`test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && echo -DXSPE_HAVE_LIBGIT2 && $(PKG_CONFIG) --cflags libgit2`
STATELIBS = `test "$(USE_LIBGIT2)" != 0 && $(PKG_CONFIG) --exists libgit2 && $(PKG_CONFIG) --libs libgit2` -lm

check-state: $(STATESRCS) $(STATEOBJS) $(STATEH)
	$(STATECC) -DXSPE_FILE_SPEC_COMPLIANT=0 -o xmbstate0 $(STATESRCS) $(STATEOBJS) $(STATELIBS)
	rm -f xmbstate1
	if test "`uname`" = Darwin; then \
		$(STATECC) -DXSPE_FILE_SPEC_COMPLIANT=1 -o xmbstate1 $(STATESRCS) $(STATEOBJS) $(STATELIBS); fi
	sh tests/state.sh ./xmbstate0 `test -f xmbstate1 && echo ./xmbstate1` && \
		echo 'state: the clone and the builds go where docs/design.md says'

check: xmbtools wavetest pathtest proctest check-state
	./wavetest
	./pathtest
	./proctest
	./xmbtools -P tests/regex.cmake 2>&1 | diff - tests/regex.txt && echo 'regex: the same as cmake'
	./xmbtools -P tests/relpath.cmake 2>&1 | diff - tests/relpath.txt && echo 'relpath: the same as cmake'
	./xmbtools -P tests/proc.cmake 2>&1 | grep -v '^\$$ ' | diff - tests/proc.txt && echo 'proc: execute_process the same as cmake'
	./xmbtools -P tests/cmakepath.cmake 2>&1 | diff - tests/cmakepath.txt && echo 'cmake_path: the same as cmake'
	./xmbtools -P tests/cmakeprop.cmake 2>&1 | diff - tests/cmakeprop.txt && echo 'get_cmake_property: the same as cmake'
	./xmbtools -P tests/truth.cmake 2>&1 | diff - tests/truth.txt && echo 'if(): true and false the same as cmake'
	cd tests/dirprop && ../../xmbtools -P CMakeLists.txt 2>&1 | diff - ../dirprop.txt && \
		echo 'get_directory_property, set_property(DIRECTORY): the same as cmake'
	./xmbtools -P tests/strhash.cmake 2>&1 | diff - tests/strhash.txt && echo 'string(SHA256), string(SHA512): the same as cmake'
	./xmbtools -DOUT=$${TMPDIR:-/tmp}/gui-check-find -P tests/find.cmake 2>&1 | grep -v '^\$$ ' | diff - tests/find.txt && \
		echo 'find_library, find_path, find_file, find_program: the same order as cmake'
	sh tests/shlib.sh ./xmbtools && echo 'platform: the variables of the system, and a shared library built and loaded'
	./xmbtools -P tests/srccheck.cmake 2>&1 | grep -v '^\$$ ' | diff - tests/srccheck.txt && \
		echo 'check_c_source_compiles, cmake_push_check_state: the same answers as cmake'
	sh tests/mopts.sh ./xmbtools 2>&1 | diff - tests/mopts.txt && echo 'machine options: read from the description as wanted'
	sh tests/accuracy.sh ./xmbtools 2>&1 | diff - tests/accuracy.txt && echo 'accuracy presets: mode and relaxation CMake options match'
	sh tests/sync.sh ./xmbtools && echo 'sync: libgit2 local bare repo clone/pull/dirty/offline tests passed'
	@out=$$(./xmbtools --build a2600 --configure-only -D CMAKE_C_COMPILER=false --out $${TMPDIR:-/tmp}/gui-check-cc 2>&1) && exit 1; \
		case $$out in *'cannot make a program of'*'CMakeFiles/cctest.c: exit status 1'*) ;; \
		*) printf '%s\n' "$$out"; exit 1 ;; esac; \
		echo 'cc: a compiler that makes no program stops the build before the CMake files'
	@for m in nx ps3 n64; do \
		./xmbtools --options $$m --out $${TMPDIR:-/tmp}/gui-check-$$m 2>/dev/null | sh tests/options/strip.sh | \
			diff tests/options/$$m.lh - || exit 1; \
	done; echo 'options: the same as cmake -LH for nx, ps3 and n64'

# the cross-bar GUI with SDL's offscreen driver on the tree of the tests (tests/xmb.sh): what each case shows
check-xmb: xmb
	sh tests/xmb.sh ./xmb 2>&1 | diff -u tests/xmb.txt - && echo 'xmb: each case shows what tests/xmb.txt says'

# xmb's Lisp logic, lowered: each entry over a table of cases (tests/uitest.c)
check-ui: uitest
	./uitest | diff -u tests/ui.txt - && echo 'ui: each entry gives what tests/ui.txt says'

clean:
	rm -f xmb.exe xmb xmbtools xmbstate0 xmbstate1 xmbflat fontgen xspe_icon.h *.o ui.c ctil0 uitest wavetest pathtest proctest
	rm -rf xmbstate0.dSYM xmbstate1.dSYM
	rm -rf w64
