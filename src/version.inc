; Part of FreeDOS SHARE - this file is released to the Public Domain (CC0)
; FreeDOS SHARE version: change it here only.
;  startup.asm stores it in the binary after "FD SHARE",^Z (marker "VER"),
;  amisstub.asm returns it from the AMIS installation check (CX), and the
;  C code prints it from startup.asm's copy (share_version).
;  help/share.* show the version on their first line: update them too.
%define SHARE_VER_MAJOR 1
%define SHARE_VER_MINOR 11              ; printed as 1.11
%define SHARE_VERSION   ((SHARE_VER_MAJOR << 8) | SHARE_VER_MINOR)
