/* Four ways, 16-byte lines, 1024 L2 sets. The fifth line forces a spill. */
.set noreorder
.text
.globl _start
_start:
    lui   $s0, 0x8001
    lui   $s1, 0xa001
    move  $t0, $s0
    li    $t1, 5
1:
    sw    $t1, 0($t0)
    sw    $t0, 4($t0)
    sb    $t1, 9($t0)
    sh    $t1, 14($t0)
    addiu $t0, $t0, 0x4000
    addiu $t1, $t1, -1
    bnez  $t1, 1b
    nop

    /* Check all four beats, including byte and halfword lanes. */
    move  $t0, $s0
    li    $t1, 5
2:
    lw    $t2, 0($t0)
    bne   $t2, $t1, fail
    nop
    lw    $t2, 4($t0)
    bne   $t2, $t0, fail
    nop
    lbu   $t2, 9($t0)
    bne   $t2, $t1, fail
    nop
    lhu   $t2, 14($t0)
    bne   $t2, $t1, fail
    nop
    addiu $t0, $t0, 0x4000
    addiu $t1, $t1, -1
    bnez  $t1, 2b
    nop

    /* KSEG1 must observe dirty data and invalidate aliases on writes. */
    li    $t0, 0x12345678
    sw    $t0, 0($s0)
    lw    $t2, 0($s1)
    bne   $t2, $t0, fail
    nop
    sb    $zero, 2($s1)
    lw    $t2, 0($s0)
    li    $t0, 0x12005678
    bne   $t2, $t0, fail
    nop

    /* Hit writeback/invalidate must drain a dirty physical tag. */
    sw    $t0, 32($s0)
    cache 0x15, 32($s0)
    lw    $t2, 32($s1)
    bne   $t2, $t0, fail
    nop

    /* Fetch code written by the data port, then patch the hot line. */
    li    $t0, 0x2402002a       /* addiu v0, zero, 42 */
    sw    $t0, 0($s0)
    li    $t0, 0x03e00008       /* jr ra */
    sw    $t0, 4($s0)
    sw    $zero, 8($s0)
    jalr  $s0
    nop
    li    $t1, 42
    bne   $v0, $t1, fail
    nop
    li    $t1, 43
    sb    $t1, 0($s0)
    jalr  $s0
    nop
    bne   $v0, $t1, fail
    nop
    move  $v0, $zero
    b     finish
    nop
fail:
    li    $v0, 1
finish:
    lui   $t0, 0xb000
    sw    $v0, 0($t0)
3:  b     3b
    nop
