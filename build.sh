#!/bin/sh
# build FreeDOS SHARE: COMPILER=gcc ./build.sh   (see src/Makefile)
#   gcc       cross compile with gcc-ia16 (ia16-elf-gcc, ia16-elf-ld) and nasm
#   tcc2-emu  Turbo C 2.01 under dosemu (build.bat tcc2)
#   tcc3-emu  Turbo C++ 3.0 under dosemu (build.bat tcc3)
# DEBUG=1 adds debug information; NOCATS=1 builds without kitten (NLS,
# English messages only; build clean first).

export UPXARGS="${UPXARGS-upx --8086 --best}"
# if you don't want to use UPX set
#     UPXARGS=
# if you use UPX: then options are
#     --8086 for 8086 compatibility
#   or
#     --best for smallest

# the C sources (Turbo C 2.01 doesn't process files with Unix line endings)
CSRC="src/*.c src/*.h kitten/kitten.c kitten/kitten.h tnyprntf/tnyprntf.c tnyprntf/tnyprntf.h"

if [ x"${COMPILER}" = "xgcc" ] ; then
  make -C src COMPILER=gcc ${DEBUG:+DEBUG=$DEBUG}
  exit $?

elif [ x"${COMPILER}" = "xtcc2-emu" ] ; then
  if ! file src/sharetsr.c | grep -q CRLF ; then
    echo "Warning: Turbo C 2.01 doesn't process files with Unix line endings"
    echo "         Converting ..."
    unix2dos ${CSRC}
    UNDO=1
  fi
  dosemu -q -td -K . -E "build.bat tcc2"
  RET=$?
  [ "$UNDO" = "1" ] && dos2unix ${CSRC}
  exit $RET

elif [ x"${COMPILER}" = "xtcc3-emu" ] ; then
  dosemu -q -td -K . -E "build.bat tcc3"
  exit $?

else
  echo "Please set the COMPILER env var to one of"
  echo "Cross compile           : 'gcc'"
  echo "Native compile (Dosemu) : 'tcc2-emu' or 'tcc3-emu'"
  exit 1
fi
