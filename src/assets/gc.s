	.file	"gc.c"
	.text
	.globl	gc
	.type	gc, @function
gc:
.LFB0:
	.cfi_startproc
	endbr64
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	subq	$16, %rsp
	movq	_tospace_base(%rip), %rax
	movq	%rax, -8(%rbp)
	movq	_tospace_base(%rip), %rax
	movq	%rax, -16(%rbp)
	leaq	-16(%rbp), %rax
	movq	%rax, %rdi
	call	copy_root
	jmp	.L2
.L4:
	movq	-8(%rbp), %rax
	movq	(%rax), %rax
	movq	%rax, %rdi
	call	is_ptr
	testl	%eax, %eax
	je	.L3
	leaq	-16(%rbp), %rdx
	movq	-8(%rbp), %rax
	movq	%rdx, %rsi
	movq	%rax, %rdi
	call	copy
.L3:
	addq	$8, -8(%rbp)
.L2:
	movq	-16(%rbp), %rax
	cmpq	%rax, -8(%rbp)
	jb	.L4
	call	reverse_spaces
	movq	-16(%rbp), %rax
	movq	%rax, _alloc_ptr(%rip)
	nop
	leave
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE0:
	.size	gc, .-gc
	.type	copy_root, @function
copy_root:
.LFB1:
	.cfi_startproc
	endbr64
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	subq	$16, %rsp
	movq	%rdi, -8(%rbp)
	movq	-8(%rbp), %rax
	movq	%rax, %rdi
	call	copy_stack
	movq	-8(%rbp), %rax
	movq	%rax, %rdi
	call	copy_globals
	nop
	leave
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE1:
	.size	copy_root, .-copy_root
	.type	copy_stack, @function
copy_stack:
.LFB2:
	.cfi_startproc
	endbr64
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	subq	$32, %rsp
	movq	%rdi, -24(%rbp)
	movq	_stack_base(%rip), %rax
	movq	%rax, -8(%rbp)
	jmp	.L7
.L9:
	movq	-8(%rbp), %rax
	movq	(%rax), %rax
	movq	%rax, %rdi
	call	is_ptr
	testl	%eax, %eax
	je	.L8
	movq	-24(%rbp), %rdx
	movq	-8(%rbp), %rax
	movq	%rdx, %rsi
	movq	%rax, %rdi
	call	copy
.L8:
	subq	$8, -8(%rbp)
.L7:
	movq	_stack_ptr(%rip), %rax
	cmpq	%rax, -8(%rbp)
	jnb	.L9
	nop
	nop
	leave
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE2:
	.size	copy_stack, .-copy_stack
	.type	copy_globals, @function
copy_globals:
.LFB3:
	.cfi_startproc
	endbr64
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	subq	$32, %rsp
	movq	%rdi, -24(%rbp)
	leaq	8+_globals_base(%rip), %rax
	movq	%rax, -8(%rbp)
	leaq	_globals_end(%rip), %rax
	movq	%rax, -16(%rbp)
	jmp	.L11
.L13:
	movq	-8(%rbp), %rax
	movq	(%rax), %rax
	movq	%rax, %rdi
	call	is_ptr
	testl	%eax, %eax
	je	.L12
	movq	-24(%rbp), %rdx
	movq	-8(%rbp), %rax
	movq	%rdx, %rsi
	movq	%rax, %rdi
	call	copy
.L12:
	addq	$8, -8(%rbp)
.L11:
	movq	-8(%rbp), %rax
	cmpq	-16(%rbp), %rax
	jb	.L13
	nop
	nop
	leave
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE3:
	.size	copy_globals, .-copy_globals
	.type	is_ptr, @function
is_ptr:
.LFB4:
	.cfi_startproc
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	movq	%rdi, -24(%rbp)
	movq	-24(%rbp), %rax
	andl	$7, %eax
	cmpq	$2, %rax
	jg	.L15
	movl	$0, %eax
	jmp	.L16
.L15:
	movq	-24(%rbp), %rax
	andq	$-8, %rax
	movq	%rax, -8(%rbp)
	movq	_fromspace_base(%rip), %rax
	cmpq	%rax, -8(%rbp)
	jb	.L17
	movq	_fromspace_end(%rip), %rax
	cmpq	%rax, -8(%rbp)
	jnb	.L17
	movl	$1, %eax
	jmp	.L16
.L17:
	movl	$0, %eax
.L16:
	popq	%rbp
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE4:
	.size	is_ptr, .-is_ptr
	.type	reverse_spaces, @function
reverse_spaces:
.LFB5:
	.cfi_startproc
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	movq	_fromspace_base(%rip), %rax
	movq	%rax, -8(%rbp)
	movq	_tospace_base(%rip), %rax
	movq	%rax, _fromspace_base(%rip)
	movq	-8(%rbp), %rax
	movq	%rax, _tospace_base(%rip)
	movq	_fromspace_end(%rip), %rax
	movq	%rax, -8(%rbp)
	movq	_tospace_end(%rip), %rax
	movq	%rax, _fromspace_end(%rip)
	movq	-8(%rbp), %rax
	movq	%rax, _tospace_end(%rip)
	nop
	popq	%rbp
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE5:
	.size	reverse_spaces, .-reverse_spaces
	.type	copy, @function
copy:
.LFB6:
	.cfi_startproc
	endbr64
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	subq	$64, %rsp
	movq	%rdi, -56(%rbp)
	movq	%rsi, -64(%rbp)
	movq	-56(%rbp), %rax
	movq	(%rax), %rax
	andl	$7, %eax
	movq	%rax, -16(%rbp)
	movq	-56(%rbp), %rax
	movq	(%rax), %rax
	andq	$-8, %rax
	movq	%rax, -24(%rbp)
	movq	-24(%rbp), %rax
	movq	(%rax), %rax
	cmpq	$-1, %rax
	jne	.L21
	movq	-24(%rbp), %rax
	addq	$8, %rax
	movq	(%rax), %rax
	orq	-16(%rbp), %rax
	movq	%rax, %rdx
	movq	-56(%rbp), %rax
	movq	%rdx, (%rax)
	jmp	.L20
.L21:
	movq	-16(%rbp), %rdx
	movq	-24(%rbp), %rax
	movq	%rdx, %rsi
	movq	%rax, %rdi
	call	obj_size
	movq	%rax, -32(%rbp)
	movq	-64(%rbp), %rax
	movq	(%rax), %rax
	movq	%rax, -40(%rbp)
	movq	$0, -8(%rbp)
	jmp	.L23
.L24:
	movq	-8(%rbp), %rax
	leaq	0(,%rax,8), %rdx
	movq	-24(%rbp), %rax
	addq	%rdx, %rax
	movq	-8(%rbp), %rdx
	leaq	0(,%rdx,8), %rcx
	movq	-40(%rbp), %rdx
	addq	%rcx, %rdx
	movq	(%rax), %rax
	movq	%rax, (%rdx)
	addq	$1, -8(%rbp)
.L23:
	movq	-8(%rbp), %rax
	cmpq	-32(%rbp), %rax
	jl	.L24
	movq	-64(%rbp), %rax
	movq	(%rax), %rax
	movq	-32(%rbp), %rdx
	salq	$3, %rdx
	addq	%rax, %rdx
	movq	-64(%rbp), %rax
	movq	%rdx, (%rax)
	movq	-24(%rbp), %rax
	movq	$-1, (%rax)
	movq	-24(%rbp), %rax
	leaq	8(%rax), %rdx
	movq	-40(%rbp), %rax
	movq	%rax, (%rdx)
	movq	-40(%rbp), %rax
	orq	-16(%rbp), %rax
	movq	%rax, %rdx
	movq	-56(%rbp), %rax
	movq	%rdx, (%rax)
.L20:
	leave
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE6:
	.size	copy, .-copy
	.type	obj_size, @function
obj_size:
.LFB7:
	.cfi_startproc
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset 6, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register 6
	movq	%rdi, -24(%rbp)
	movq	%rsi, -32(%rbp)
	cmpq	$3, -32(%rbp)
	jne	.L26
	movl	$2, %eax
	jmp	.L27
.L26:
	movq	-24(%rbp), %rax
	movq	(%rax), %rax
	sarq	$3, %rax
	addq	$1, %rax
	movq	%rax, -8(%rbp)
	movq	-8(%rbp), %rax
	movl	$2, %edx
	cmpq	%rdx, %rax
	cmovl	%rdx, %rax
.L27:
	popq	%rbp
	.cfi_def_cfa 7, 8
	ret
	.cfi_endproc
.LFE7:
	.size	obj_size, .-obj_size
	.ident	"GCC: (Ubuntu 15.2.0-4ubuntu4) 15.2.0"
	.section	.note.GNU-stack,"",@progbits
	.section	.note.gnu.property,"a"
	.align 8
	.long	1f - 0f
	.long	4f - 1f
	.long	5
0:
	.string	"GNU"
1:
	.align 8
	.long	0xc0000002
	.long	3f - 2f
2:
	.long	0x3
3:
	.align 8
4:
