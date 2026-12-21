/* Linux x86-64 SysV, single-owner runtime.  The caller of fast_main is
 * compiled separately from the application.  Switch only that call, never
 * an arbitrary C export or a nested invocation.  Keep the caller's stack
 * address in the callee-saved frame pointer, above the application stack. */
    .bss
    .balign 64
.Lstack:
    .skip FAST_STACK_BYTES
.Ltop:
    .text
    .globl __wrap_fast_main
    .hidden __wrap_fast_main
    .type __wrap_fast_main, @function
__wrap_fast_main:
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    leaq .Ltop(%rip), %rsp
    call __real_fast_main
    movq %rbp, %rsp
    popq %rbp
    .cfi_def_cfa %rsp, 8
    .cfi_restore %rbp
    ret
    .cfi_endproc
    .size __wrap_fast_main, .-__wrap_fast_main
    .section .note.GNU-stack,"",@progbits
