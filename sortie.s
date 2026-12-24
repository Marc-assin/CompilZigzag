my_printf: pushq %rbp
    movq %rsp, %rbp
    andq $-16, %rsp
    call printf
    movq %rbp, %rsp
    popq %rbp
    ret
main :
	mov $str0, %rdi
	call my_printf
str0:	.string "\n"