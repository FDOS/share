# Makefile for FreeDOS SHARE (GNU make 3.71 or later)
#
# make COMPILER=<name> [DEBUG=1] [NOCATS=1] [UPXARGS="upx --8086 --best"]
#   gcc   gcc-ia16 (cross: ia16-elf-gcc, ia16-elf-ld; ld writes the MZ header)
#   tcc2  Turbo C 2.01
#   tcc3  Turbo C++ 1.0 - 3.0, Borland C++ 2.0 - 3.1 (tcc)
#   bcc   Borland C++ 3.1 - 5.02 (bcc, tlink)
#   ow    Open Watcom (wcc, wlink)
# build.sh (gcc, dosemu) and build.bat (DOS, Windows) set COMPILER, PATH and
# UPXARGS.  The tools can be overridden: make COMPILER=tcc3 CC=... LD=...
# DEBUG=1 adds debug information and share's development output (-DDEBUG).
# NOCATS=1 builds without NLS (no kitten: English messages only); make
# clean first when switching, as the objects don't depend on it.
#
# share.com is an EXE (renamed to .COM)
# it uses custom startup.asm and c runtime - see clib.c and dossup.asm

# link order: startup first, the resident part (up to _end_resident in
# dossup) before the transient part
ifeq "$(NOCATS)" "1"
KITTEN=
else
KITTEN=kitten
endif
MODULES=startup amisstub sharetsr dossup clib amishelp shareprg tnyprntf $(KITTEN) sharemsg

NASM=nasm
NASMINC=-I../lmacros/ -I./
CINC=-I../kitten -I../tnyprntf
# no runtime: tnyprntf prints through share's own writechar, and kitten
# reads its catalog with share's own open/read/close (dossup.asm, clib.c)
CDEFS=-DTNYPRNTF_EXTERNAL_WRITECHAR -DKITTEN_EXTERNAL_IO
NASMDEFS=
ifeq "$(DEBUG)" "1"
CDEFS+=-DDEBUG
endif
ifeq "$(NOCATS)" "1"
CDEFS+=-DNOCATS
NASMDEFS=-DNOCATS
endif

all: share.com

########################################################## gcc-ia16
ifeq "$(COMPILER)" "gcc"
O=o
CC=ia16-elf-gcc
LD=ia16-elf-ld
CFLAGS=-mcmodel=tiny -march=i8086 -Os -ffreestanding -fno-builtin -fleading-underscore -Wall -Wno-unused $(CDEFS) $(CINC)
ifeq "$(DEBUG)" "1"
CFLAGS+=-g
endif
NASMFLAGS=-f elf -Dgcc

COMPILE=$(CC) $(CFLAGS) -c -o $@

# share.ld lays out the image and writes the 32-byte MZ header itself
share.com: share.ld $(addsuffix .o,$(MODULES))
	$(LD) -T share.ld -Map=share.map -o $@ $(addsuffix .o,$(MODULES))
ifneq "$(UPXARGS)" ""
	$(UPXARGS) $@
endif
endif

########################################################## Borland: Turbo C, Turbo C++, Borland C++
# tcc2, tcc3: tcc (tiny model, size optimisations, no standard stack frame);
# bcc: bcc with BC's own 8086 / size / SS=DS / no stack check options
# Note: we alias __interrupt as it is not available in earlier versions
ifeq "$(COMPILER)" "tcc2"
BORLAND_CC=1
CC=tcc
CFGOPTS=-O -Z -k- -d -D__far=far -D__interrupt=interrupt
endif
ifeq "$(COMPILER)" "tcc3"
BORLAND_CC=1
CC=tcc
CFGOPTS=-O -Z -k- -d -D__far=far -D__interrupt=interrupt
endif
ifeq "$(COMPILER)" "bcc"
BORLAND_CC=1
CC=bcc
CFGOPTS=-1- -Os -Fs -N-
endif

ifeq "$(BORLAND_CC)" "1"
O=obj
LD=tlink
NASMFLAGS=-f obj -D__TURBOC__

# the compiler's headers (stdarg.h): TCINC, else BASEPATH\include
# (build.bat sets BASEPATH).  gmake may invoke sh instead of cmd
# which treats backslashes as escapes so use forward slashes
# for path separators to avoid the shell eating them
ifeq "$(TCINC)" ""
TCINC=$(subst \,/,$(BASEPATH))/include
endif

# Note that to avoid going over DOS command line limits, options are
# stored in generated TURBOC.CFG instead of passed on command line.
# Turbo C 2.01 does not support response files.
turboc.cfg: Makefile
	echo -mt -zPDGROUP $(CFGOPTS)> turboc.cfg
	echo $(CDEFS)>> turboc.cfg
	echo -I../kitten -I../tnyprntf -I$(TCINC)>> turboc.cfg
ifeq "$(DEBUG)" "1"
	echo -v>> turboc.cfg
endif

COMPILE=$(CC) -c -o$@
CDEPS=turboc.cfg

# TLINK (share.tlk lists the objects; sharenc.tlk, without kitten, for NOCATS)
ifeq "$(NOCATS)" "1"
TLK=sharenc.tlk
else
TLK=share.tlk
endif
share.com: $(TLK) $(addsuffix .obj,$(MODULES))
	$(LD) @$(TLK)
ifneq "$(UPXARGS)" ""
	$(UPXARGS) $@
endif
endif

########################################################## Open Watcom
ifeq "$(COMPILER)" "ow"
O=obj
CC=wcc
LD=wlink
NASMFLAGS=-f obj -D__WATCOM__
CFLAGS=-q -0 -ms -bt=dos -s -os -zl $(CDEFS) $(CINC)
LDDEBUG=
ifeq "$(DEBUG)" "1"
CFLAGS+=-d2
LDDEBUG=debug dwarf
endif
COMPILE=$(CC) $(CFLAGS) -fo=$@

# share.lnk holds the WLINK directives (sharenc.lnk, without kitten, for NOCATS)
ifeq "$(NOCATS)" "1"
LNK=sharenc.lnk
else
LNK=share.lnk
endif
share.com: $(LNK) $(addsuffix .obj,$(MODULES))
	$(LD) $(LDDEBUG) @$(LNK)
ifneq "$(UPXARGS)" ""
	$(UPXARGS) $@
endif
endif

########################################################## all compilers
ifeq "$(O)" ""
share.com:
	@echo Set COMPILER to one of: gcc tcc2 tcc3 bcc ow   (e.g. make COMPILER=ow)
	@echo or use build.sh (gcc, dosemu) or build.bat (DOS, Windows)
else
%.$(O): %.asm
	$(NASM) $(NASMFLAGS) $(NASMDEFS) $(NASMINC) -o $@ $<

%.$(O): %.c $(CDEPS)
	$(COMPILE) $<

# the submodules' sources: explicit rules, as the DOS ports of GNU make
# may not support VPATH
tnyprntf.$(O): ../tnyprntf/tnyprntf.c ../tnyprntf/tnyprntf.h $(CDEPS)
	$(COMPILE) ../tnyprntf/tnyprntf.c

kitten.$(O): ../kitten/kitten.c ../kitten/kitten.h $(CDEPS)
	$(COMPILE) ../kitten/kitten.c

$(addsuffix .$(O),startup amisstub dossup amishelp): segs.inc
startup.$(O) amisstub.$(O): version.inc
amisstub.$(O) amishelp.$(O): amis.mac
dossup.$(O): ldivmodu.inc lmul.inc
$(addsuffix .$(O),sharetsr clib shareprg sharemsg): share.h
endif

clean:
	-$(RM) *.obj
	-$(RM) *.o
	-$(RM) turboc.cfg

clobber: clean
	-$(RM) *.com
	-$(RM) *.exe
	-$(RM) *.map
