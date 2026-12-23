.set noreorder
.section .boot,"ax"
.globl _start
_start:
    la    $t0, hot
    jr    $t0
    nop

.text
hot:
    lui   $s0, 0x8001
    ori   $s0, $s0, 0x800
    li    $t0, 0x12345678
    li    $t1, 0x76543210
    li    $s1, 4
    /* Warm the code and data, then stream requests without intervening ALU ops. */
1:
    .rept 4
    sw    $t0, 0($s0)
    sw    $t1, 4($s0)
    sw    $t0, 8($s0)
    sw    $t1, 12($s0)
    .endr
    .rept 4
    lw    $t2, 0($s0)
    lw    $t3, 4($s0)
    lw    $t4, 8($s0)
    lw    $t5, 12($s0)
    .endr
    bne   $t3, $t1, fail
    nop
    bne   $t4, $t0, fail
    nop
    sb    $zero, 1($s0)
    lw    $t6, 0($s0)
    li    $t7, 0x12340078
    bne   $t6, $t7, fail
    nop
    addiu $s1, $s1, -1
    bnez  $s1, 1b
    nop
    b     finish
    move  $v0, $zero
fail:
    li    $v0, 1
finish:
    lui   $t0, 0xb000
    sw    $v0, 0($t0)
2:  b     2b
    nop
