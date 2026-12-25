.text
.globl main

my_printf: pushq %rbp
    movq %rsp, %rbp
    andq $-16, %rsp
    call printf
    movq %rbp, %rsp
    popq %rbp
    ret

main:
	mov $42, %rax
	pushq %rax
	movq 0(%rsp), %rsi
	mov $str0, %rdi
	call my_printf
	movq 0(%rsp), %rsi
	mov $str1, %rdi
	call my_printf
	popq %r11
	ret

.section .rodata
str1:	.string "%d\n"
str0:	.string "%d="
