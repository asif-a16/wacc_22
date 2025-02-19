.intel_syntax noprefix
.globl main
.section .rodata
  .int 12
.L0:
  .asciz "Hello World!"
.text
main:
  lea rdi, [rip + .L0]
  call _prints
  ret

.section .rodata
  .int 4
.L._prints_str0:
  .asciz "%.*s"
.text
_prints:
  push rbp
  mov rbp, rsp
  and rsp, -16
  mov rdx, rdi
  mov esi, dword ptr [rdi + -4]
  lea rdi, [rip + .L._prints_str0]
  mov al, 0
  call printf@plt
  mov rdi, 0
  call fflush@plt
  mov rsp, rbp
  pop rbp
  ret
