.section .rodata
.global fasths_ptx
fasths_ptx:
.incbin "build/kuda/kernels.ptx"
.byte 0
.section .note.GNU-stack,"",@progbits
