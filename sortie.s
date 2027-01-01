.text
.globl main

my_printf: 
    pushq %rbp
    movq %rsp, %rbp
    andq $-16, %rsp
    call printf
    movq %rbp, %rsp
    popq %rbp
    ret

main:
	movabsq $1, %rax
	pushq %rax
	movabsq $2, %rax
	popq %rcx
	addq %rcx, %rax
	pushq %rax
	movabsq $3, %rax
	popq %rcx
	addq %rcx, %rax
	movq %rax, %rsi
	mov $str0, %rdi
	call my_printf
	movabsq $1, %rax
	pushq %rax
	movabsq $2, %rax
	popq %rcx
	subq %rcx, %rax
	pushq %rax
	movabsq $3, %rax
	popq %rcx
	subq %rcx, %rax
	movq %rax, %rsi
	mov $str1, %rdi
	call my_printf
	movabsq $1, %rax
	pushq %rax
	movabsq $2, %rax
	popq %rcx
	imulq %rcx, %rax
	pushq %rax
	movabsq $3, %rax
	popq %rcx
	imulq %rcx, %rax
	movq %rax, %rsi
	mov $str2, %rdi
	call my_printf
	movabsq $42, %rax
	subq $0, %rax
	movq %rax, %rsi
	mov $str3, %rdi
	call my_printf
	movabsq $1, %rax
	pushq %rax
	movabsq $42, %rax
	subq $0, %rax
	popq %rcx
	subq %rcx, %rax
	movq %rax, %rsi
	mov $str4, %rdi
	call my_printf
	movabsq $1, %rax
	pushq %rax
	movabsq $42, %rax
	subq $0, %rax
	popq %rcx
	subq %rcx, %rax
	movq %rax, %rsi
	mov $str5, %rdi
	call my_printf
	ret

.section .rodata
	true_str:	.string "true"
	false_str:	.string "false"
	str5:	.string "%d\n"
	str4:	.string "%d\n"
	str3:	.string "%d\n"
	str2:	.string "%d\n"
	str1:	.string "%d\n"
	str0:	.string "%d\n"
