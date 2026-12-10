; Part of FreeDOS SHARE - this file is released to the Public Domain (CC0)
; initializes C library and provides implementation of DOS API calls

%include "segs.inc"


s.text.resident

; not used by resident code, but should not be overwritten by resident data which overwrites .text segment
global _(keep)
_(keep):
;void keep(unsigned retcode, unsigned paras);
	; WATCALL on entry al=retcode, dx=paras
%ifdef STACKCALL
	push bp
	mov bp, sp
	mov ax, bp[4]
	mov dx, bp[6]
	pop bp
%endif
	mov ah, 0x31
	int 0x21
	; if returns then error
	retn
	


global _end_resident
align 16
_end_resident:	; resident stack starts here


extern _sbss
extern _sstack


s.bss

global __psp
__psp: resw 1

global __environ
__environ: resw 1  ; segment to envirnment block

HEAPSIZE equ 4096
global __heap	; reserved space for all dynamically allocated memory (ensures when loaded [high] enough memory or loading fails)
__heap: resw HEAPSIZE


s.text

extern _(_cstart)
extern amissig.prod

; offsets in PSP
MEMTOP  equ 0x02
ENVIRON equ 0x2C
CMDLEN  equ 0x80 ; 0x80 is length (byte count) of CMDLINE
CMDLINE equ 0x81 ; up to 126 characters, usually terminated with \r

global startup
startup:
	; setup stack
	; compiled in small/tiny model where we assume CS=DS=SS, so setup segment registers to match
	mov ax, cs
	mov ds, ax
	mov es, ax

	; for EXE stack segment is setup, but we want SS=DS
	; we can take difference between SS and DS, adjust SS to DS and increment SP by difference * 16
	; but as this calculation is the same as _sstack + TRANSIENT_STACK_SIZE, we just set SS:SP directly

	mov bx, OFFSET _sstack
	add bx, TRANSIENT_STACK_SIZE
	cli
	mov ss, ax
	mov sp, bx
	sti
	
	; TODO validate memory needed is below or equal to MEMTOP paras, ie. SP/16 <= PSP[MEMTOP]

	; we expect rep to increase DI/SI, so clear direction
	cld
	
	; ensure all variables on BSS (uninitialized variables) are 0'data
	; note: because _sstack and _sbss are extern, we can't just compute _sstack - sbss as assemble time constant
	mov di, OFFSET _sbss
	xor ax, ax
	mov cx, OFFSET _sstack
	sub cx, OFFSET _sbss
	shr cx, 1 ; convert from size of BSS in bytes to words
	rep stosw ; clear region
	
	; for development/debugging - clear stack so we can see high mark for stack and heap
	mov di, OFFSET _sstack
	mov ax, 0x90
	mov cx, TRANSIENT_STACK_SIZE/2
	rep stosw
	
	; save address to PSP for easy access to base segment
	mov ax, cs
	sub ax, 0x10	; com files _psp==cs, for EXE _psp is just prior to cs
	mov [__psp], ax
	mov ds, ax  ; cs=es=ss, ds=PSP=(cs-0x10)
	mov di, OFFSET _sstack  ; es:di points to bottom of stack, where we copy command line with program name to
	
	; copy program name from environment
	mov ax, [ENVIRON]
	mov [es:__environ], ax
	cmp ax, 0
	je .defname ; if no environment, use hard coded name

	; scan environment block for empty env var, word follows with count of strings followed by ASCIIZ program name & path
	mov ds, ax  ; ds points to segment of environment block
	mov si, 0
.findEnvEnd:
	lodsb
	cmp al, 0
	jnz .findEnvEnd
	; found end of environment variable, see if last one
	lodsb
	cmp al, 0
	jnz .findEnvEnd
	; validate at least 1 ASCIIZ string follows
	lodsw
	cmp ax, 0
	jz .defname
	; copy until terminating '\0' found
	xor cx, cx ; see if len(name) > 0
.copyname:
	inc cx
	lodsb
	stosb
	cmp al, 0
	jnz .copyname
	dec di ; back up and overwrite '\0' with space
	cmp cx, 1 ; see if 0 bytes copied, if so use default name
	je .defname
	jmp .copyargs
	
.defname:
	mov ax, cs ; restore DS
	mov ds, ax
	mov si, amissig.prod
	mov cx, 5 ; len("SHARE")
	rep movsb
	
.copyargs:
	; separate name from args with a space
	mov al, ' '
	stosb
	; copy command line to bottom of stack so reachable as near pointer
	mov ax, es:[__psp] ; get PSP segment
	mov ds, ax
	mov cx, [CMDLEN] ; max command line length
	cmp cx, 0
	jz .done
	mov si, CMDLINE  ; offset in PSP of start of command line options
.loop:
	lodsb
	stosb
	or al, al   ; is it '\0'
	jz .done
	cmp al, 0x0D ; is it '\r'
	je .done
	sub cx, 1
	jz .done
	jmp .loop
.done:
	mov al, 0 ; store '\0' terminator
	stosb
	mov ax, cs ; restore ds to same as cs,es, & ss
	mov ds, ax
	
	; setup argc and argv
	call _(_cstart)
	; exit normally (not resident), assume AL has return from _cstart_
	mov ah, 0x4C
	int 0x21

	
global _(writechar)
_(writechar):
;void writechar(char c);
	push dx
%ifdef STACKCALL
	push bp
	mov bp, sp
	mov dx, bp[6]
	pop bp
%else
	mov dl, al
%endif
	mov ah, 0x02  ; direct character output
	int 0x21
	pop dx
	retn

global _(getvect)
_(getvect):
;void far * getvect(unsigned char intno);
	push es
	push bx
%ifdef STACKCALL
	push bp
	mov bp, sp
	mov ax, bp[8]
	pop bp
%endif
	mov ah, 0x35 
	int 0x21
	mov ax, bx
	mov dx, es
	pop bx
	pop es
	retn

global _(setvect)
_(setvect):
;void setvect(unsigned char intno, void far * vector);
	; WATCOM on entry al=intno, mov cx:bx=vector to ds:dx
	; Borland/GCC use stack arguments
	push ds
	push dx
%ifdef WATCALL
	mov ds, cx
	mov dx, bx
%else ; STACKCALL
	push bp
	mov bp, sp
	mov dx, bp[12]
	mov ds, dx
	mov dx, bp[10]
	mov ax, bp[8]
	pop bp
%endif
	mov ah, 0x25
	int 0x21
	pop dx
	pop ds
	retn
	
global _(freemem)
_(freemem):
;unsigned freemem(unsigned seg);
	push es
%ifdef STACKCALL
	push bp
	mov bp, sp
	mov ax, bp[6]
	pop bp
%endif
	mov es, ax
	mov ah, 0x49
	stc
	int 0x21
	; ax = error code
	jc .error
	xor ax, ax
.error:	
	pop es
	retn

global _(close)
_(close):
;void close(unsigned fileno);
	push bx
%ifdef STACKCALL
	push bp
	mov bp, sp
	mov bx, bp[6]
	pop bp
%else ; WATCALL
	mov bx, ax
%endif
	mov ah, 0x3e
	stc
	int 0x21
	jc .error
	xor ax, ax
.error:
	pop bx
	retn
	
global _(open)
_(open):
;int open(const char *filename, int mode, ... );
	; only supports opening an existing file (not creating/truncating),
	; uses DOS int 21h function 3Dh, input DS:DX far pointer to filename,
	; AL = access mode (0 read, 1 write, and 2 read/write) OR'd with share
	; mode (bits 4-6) OR'd with no-inherit flag (bit 7) and returns the
	; For compatibility, we ignore all but low read/write portion of mode
	; DOS handle in AX
	; open is variadic, so its arguments are on the stack for every compiler
	push dx
	push bp
	mov bp, sp
	mov dx, bp[6]	; filename
	mov ax, bp[8]	; mode
	pop bp
	; mode holds the caller's <fcntl.h> O_* flags
%ifdef __TURBOC__	; Borland/Turbo C use bit flags
	shr al, 1		; O_RDONLY = 1 >> 0, O_WRONLY = 2 >> 1, O_RDWR = 4 >> 2
%endif	 ; all other compilers use same values as DOS for read/write mode
	and al, 0x03	; ignore other flags passed in
	mov ah, 0x3d
	int 0x21
	; ax = file handle if carry clear, else error code
	pop dx
	jc .error
	retn
.error:
	mov ax, -1
	retn

%ifndef NOCATS
; read/write for kitten (NLS message catalogs), not needed with NOCATS

global _(read)
_(read):
;int read(int fileno, void *buffer, unsigned count);
	; returns bytes read (0 at end of file) or -1
	push bx
	push cx
	push dx

%ifndef STACKCALL
	push ax
%endif
	mov ah, 0x3f	; DOS read: BX handle, CX count, DS:DX buffer
rdwrt_common:

%ifdef STACKCALL
	push bp
	mov bp, sp
	mov bx, bp[10]	; fileno
	mov dx, bp[12]	; buffer
	mov cx, bp[14]	; count
	pop bp
%else ; WATCALL: ax = fileno, dx = buffer, bx = count
	mov cx, bx
	pop bx		; mov bx, ax
%endif
	int 0x21
	jnc .done
	mov ax, -1
.done:
	pop dx
	pop cx
	pop bx
	retn

global _(write)
_(write):
;int write(int fileno, const void *buffer, unsigned count);
	; returns bytes written or -1
	push bx
	push cx
	push dx

%ifndef STACKCALL
	push ax
%endif
	mov ah, 0x40	; DOS write: BX handle, CX count, DS:DX buffer
	jmp rdwrt_common

%endif ; NOCATS


; implicit functions called by compiler to help with basic mathematical operations

%ifdef __WATCOM__
global _small_code_
_small_code_: ; only here to tell OW linker that yes we expect to be built in small memory model

global __I4M, __U4D ; 32 bit signed multiplication and unsigned division

%include "lmul.inc"
__I4M:
	; calculate sign bit and negate values if needed
	; TODO
__U4M: ; cx:bx * dx:ax, result in dx:ax with high 32bits truncated
	LMUL

%include "ldivmodu.inc"
__U4D:
	LDIVMODU
%endif


%ifdef __TURBOC__

%include "lmul.inc"

global N_LXMUL@
N_LXMUL@:
	LMUL

global LXMUL@ ; Turbo C 2.01: far helpers in every model
LXMUL@:
	call N_LXMUL@
	retf


%include "ldivmodu.inc"
	
global N_LUMOD@, N_LUDIV@
global LUDIV@, LUMOD@ ; Turbo C 2.01: far helpers in every model

; N_* are near version, we adjust stack so can far return cs:xx
; F_* are far version, leave asis
N_LDIV@:
	pop ax
	push cs
	push ax
LDIV@:
F_LDIV@:
	xor ax,ax			; 00b for signed division
	jmp short @common

N_LUDIV@:
	pop ax
	push cs
	push ax
LUDIV@:
F_LUDIV@:
	mov ax, 1			; 01b for unsigned division
	jmp short @common

N_LMOD@:
	pop ax
	push cs
	push ax
LMOD@:
F_LMOD@:
	mov ax, 2			; 10b for signed remainder
	jmp short @common

N_LUMOD@:
	pop ax
	push cs
	push ax
LUMOD@:
F_LUMOD@:
	mov ax, 3			; 11b for unsigned remainder
;	jmp short @common

; ax determines operation to perform, moved to di below
; bit 1 determines if signed or unsigned, 
; bit 2 if returns quotient (div) or remainder (mod)
@common:
	push si
	push di
	mov di, ax		; save action to perform
	
	%define STDCALL ; arguments are passed on stack
	%define SIGNEDDIV ; optionally do signed division if (di & 1)
	LDIVMODU		; division with quotient in dx:ax, remainder in cx:bx

	; return results in dx:ax
	test di, 2
	jz @done
	mov dx, cx
	mov ax, bx

@done:
	pop di
	pop si
	retf 8	; also pop our arguments off stack
%endif


%ifdef gcc
%define STDCALL                     ; LDIVMODU loads (a, b) from [bp+10..16] and has no ret
%include "ldivmodu.inc"
global ___udivsi3, ___umodsi3       ; gcc cdecl: (a, b) on the stack, caller pops
___umodsi3:     push bp             ; re-push arguments so match  expected stack offsets
                mov bp, sp
                push word [bp+10]   ; b hi
                push word [bp+8]    ; b lo
                push word [bp+6]    ; a hi
                push word [bp+4]    ; a lo
                call ___udivsi3
                add sp, 8
                mov ax, bx          ; remainder cx:bx -> dx:ax
                mov dx, cx
                pop bp
                ret
___udivsi3:     push di             ; 3 words + near return = the 8 bytes STDCALL expects
                push si             ; (Turbo C: far return + si + di)
                push bp
                LDIVMODU            ; inline: dx:ax quotient, cx:bx remainder
                pop bp
                pop si
                pop di
                ret
%endif
