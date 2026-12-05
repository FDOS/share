/* SHARE layout for gcc-ia16 (matches Watcom and Borland)
   Creates an MZ EXEcutable by outputing header by ld itself.
   The 32-byte header (no relocations) is followed by one segment from offset 0
   (CS = PSP + 10h); resident part = everything before _end_resident (dossup.o) */
OUTPUT_FORMAT(binary)
ENTRY(entry)
SECTIONS
{
  .mzhdr 0x20000 : AT(0) {
    SHORT(0x5A4D)                                   /* 'MZ' */
    SHORT((__image_end + 32) % 512)                 /* bytes in last page */
    SHORT((__image_end + 32 + 511) / 512)           /* pages in file */
    SHORT(0)                                        /* relocations */
    SHORT(2)                                        /* header paragraphs */
    SHORT((__mem_end - __image_end + 15) / 16)      /* min extra paragraphs */
    SHORT(0xFFFF)                                   /* max extra paragraphs */
    SHORT(0)                                        /* SS (startup sets its own) */
    SHORT(__mem_end)                                /* SP */
    SHORT(0)                                        /* checksum */
    SHORT(0)                                        /* IP: entry at 0 */
    SHORT(0)                                        /* CS */
    SHORT(0x1C)                                     /* relocation table */
    SHORT(0)                                        /* overlay */
    SHORT(0) SHORT(0)                               /* pad to 32 */
  }
  .image 0 : AT(32) {
    /* the resident part first; *name.o* matches name.o or name.obj in any
       directory (a bare name would be opened as an input file) */
    *startup.o*(.text) *amisstub.o*(.text)
    *sharetsr.o*(.text .text.* .rodata .rodata.* .data .data.*)
    *dossup.o*(.text)
    *(.text .text.*)
    *(.rodata .rodata.*) *(.data .data.*)
    . = ALIGN(16);
    __image_end = .;
  }
  .bss (NOLOAD) : {
    *startup.o*(.bss) *(.bss .bss.*) *(COMMON)
    . = ALIGN(16);
    *(.stack)
    __mem_end = .;
  }
  /DISCARD/ : { *(.comment) *(.note*) *(.eh_frame) }
}
