/* SHARE ow layout for gcc-ia16: one segment from offset 0 (MZ, CS = PSP + 10h),
   resident part = everything before _end_resident (in dossup.o) */
OUTPUT_FORMAT(binary)
ENTRY(entry)
SECTIONS
{
  .image 0 : {
    startup.o(.text) amisstub.o(.text)
    sharetsr.o(.text .text.* .rodata .rodata.* .data .data.*)
    dossup.o(.text)
    *(.text .text.*)
    *(.rodata .rodata.*) *(.data .data.*)
    . = ALIGN(16);
    __image_end = .;
  }
  .bss (NOLOAD) : {
    startup.o(.bss) *(.bss .bss.*) *(COMMON)
    . = ALIGN(16);
    *(.stack)
    __mem_end = .;
  }
  /DISCARD/ : { *(.comment) *(.note*) *(.eh_frame) }
}
