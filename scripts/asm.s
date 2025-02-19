.intel_syntax noprefix
.global main
.section .rodata
.text
main:
  mov rbx, -1
  mov rdi, rbx
  call _exit
  ret

_exit:
  push rbp
  mov rbp, rsp
  and rsp, -16
  call exit@plt
  mov rsp, rbp
  pop rbp
  ret
