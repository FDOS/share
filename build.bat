@ECHO OFF
rem Build FreeDOS SHARE with GNU make (src\Makefile)
rem   build compiler [compiler-path] [make]
rem compiler: tcc2 (Turbo C 2.01), tcc3 (Turbo C++ 1.0-3.0),
rem           bcc (Borland C++ 3.1-5.02), ow (Open Watcom), clean, clobber
rem Set DEBUG=1 for debug information.
SET OLD_PATH=%PATH%
IF NOT [%2]==[] SET BASEPATH=%2
IF [%2]==[] SET BASEPATH=
IF NOT [%3]==[] SET MAKE=%3
IF [%3]==[] SET MAKE=make
IF [%1]==[] goto help
goto %1

:help
ECHO build compiler [compiler-path] [make]
ECHO   compiler: tcc2, tcc3, bcc, ow, clean or clobber
ECHO e.g.
ECHO build tcc2 D:\DEVELOP\TURBOC\TC201 d:\djgpp\bin\make
ECHO or
ECHO build tcc3 D:\DEVELOP\TURBOC\TC30
ECHO or
ECHO build ow D:\DEVELOP\WATCOM\OW20 gmake
ECHO.
ECHO Note: ensure NASM and UPX are in your path, optionally make in C:\bin
goto end

:clean
:clobber
rem del is built into the shell: GNU make for Windows must run it with cmd
IF "%OS%"=="Windows_NT" %MAKE% -C src SHELL=cmd.exe RM=del %1
IF NOT "%OS%"=="Windows_NT" %MAKE% -C src RM=del %1
goto end

:tcc2
rem ############# Turbo C 2.01 ########################
IF [%BASEPATH%]==[] set BASEPATH=C:\tc201
set PATH=C:\bin;%BASEPATH%;%PATH%
goto doit

:tcc3
rem ############# Turbo C++ 3.0 ########################
IF [%BASEPATH%]==[] set BASEPATH=C:\tc
set PATH=C:\bin;%BASEPATH%\bin;%PATH%
goto doit

:bcc
rem ############# Borland C++ ########################
IF [%BASEPATH%]==[] set BASEPATH=C:\borlandc
set PATH=C:\bin;%BASEPATH%\bin;%PATH%
goto doit

:ow
rem ############# Open Watcom ########################
IF [%BASEPATH%]==[] set BASEPATH=C:\watcom
set WATCOM=%BASEPATH%
set INCLUDE=%BASEPATH%\h
IF "%OS%"=="Windows_NT" set PATH=C:\bin;%BASEPATH%\binnt64;%BASEPATH%\binnt;%PATH%
IF NOT "%OS%"=="Windows_NT" set PATH=C:\bin;%BASEPATH%\binw;%PATH%
goto doit


:doit
set COMPILER=%1
rem # to build without kitten (NLS, English messages only): set NOCATS=1
rem first (make picks it up from the environment; build clean first)

set UPXARGS=upx --8086 --best
rem if you don't want to use UPX set
rem     UPXARGS=
rem if you use UPX: then options are
rem     --8086 for 8086 compatibility
rem   or
rem     --best for smallest

rem We use GNU make for all targets
%MAKE% -C src

rem cleanup
:end
set PATH=%OLD_PATH%
set OLD_PATH=
set MAKE=
set BASEPATH=
set COMPILER=
set UPXARGS=
