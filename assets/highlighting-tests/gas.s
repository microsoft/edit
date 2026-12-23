#define COUNT 42
.section .rodata
msg:    .asciz "Hello, world!\n"
        .byte 'A', 0x2A, 0b101010
        .byte 'A, 42, 'B, '\n, ';, '#
        .asciz "not; a #comment"
        .float 1.5, 2.5E-3

.text
.global main
.type main, @function
main:
        leaq msg(%rip), %rdi
        call puts@PLT
        movl $COUNT, %ecx
1:      dec %ecx
        jnz 1b
        /* multi-line
           comment */ 2: nop; nop
        /* result */ movl $1, %eax; incl %eax #note /*
        ret                     # Return to caller

.intel_syntax noprefix
        mov eax, dword ptr [rbp - 4]
        mov r8, 0FFh

/* ARM immediates use # */
        mov r0, #5
        add r0, r0, #-1         @ Decrement
