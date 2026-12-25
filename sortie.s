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
	movabsq $0x7FFFFFFFFFFFFFFF, %rax
	pushq %rax
	movq 0(%rsp), %rsi
	mov $str0, %rdi
	call my_printf
	movq 0(%rsp), %rax
	pushq %rax
	movabsq $2, %rax
	popq %rcx
	imulq %rcx, %rax
	movq %rax, 0(%rsp)
	movq 0(%rsp), %rsi
	mov $str1, %rdi
	call my_printf
	movq 0(%rsp), %rax
	pushq %rax
	movabsq $1, %rax
	popq %rcx
	addq %rcx, %rax
	movq %rax, 0(%rsp)
	movq 0(%rsp), %rsi
	mov $str2, %rdi
	call my_printf
	popq %r11
	ret

.section .rodata
	str2:	.string "%d\n"
	str1:	.string "%d\n"
	str0:	.string "%d\n"
