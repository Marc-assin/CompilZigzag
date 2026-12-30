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
	movq $1, %rax
	pushq %rax
	movq 0(%rsp), %rsi
	addq $0, %rsi
	cmovz $false %rsi
	cmovnz $true %rsi
	mov $str0, %rdi
	call my_printf
	popq %r11
	ret

.section .rodata
	true:	.string "true"
	false:	.string "false"
	str0:	.string "%s\n"
