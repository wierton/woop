ENTRY(_start)
SECTIONS {
  . = 0x80000000;
  .text : { *(.text) }
  . = 0xbfc00000;
  .boot : { *(.boot) }
}
