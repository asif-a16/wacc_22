package wacc.decompiler.frontend

import parsley.{Parsley, Result, Failure}
import parsley.quick._
import parsley.errors.combinator._

import implicits.implicitSymbol

import wacc.error.WaccError
import wacc.error.WaccError.IOError

import java.io.File
import scala.util.Success

/** Deparses a given file into a list of decompiled instructions.
  *
  * @param file
  *   The file to be deparsed.
  * @return
  *   A Result containing either a list of WaccError or a list of DeInstr. If
  *   the file is successfully parsed, it returns a Success with the list of
  *   DeInstr. Otherwise, it returns a Failure with a list containing an
  *   IOError.
  */
def deparse(file: File): Result[List[WaccError], List[DeInstr]] =
  program.parseFile[List[WaccError]](file) match {
    case Success(y) => y
    case _          => Failure(List(IOError("Failed to parse file")))
  }

/** Deparses a given input string into a list of DeInstr (decompiled
  * instructions).
  *
  * @param input
  *   The input string to be deparsed.
  * @return
  *   A Result containing either a list of WaccError or a list of DeInstr.
  */
def deparseString(input: String): Result[List[WaccError], List[DeInstr]] =
  program.parse[List[WaccError]](input)

/** Parses a program consisting of a list of instructions.
  */
private lazy val program: Parsley[List[DeInstr]] =
  fully(many(instr) <~ eofP)

/** Parses a single instruction.
  */
private lazy val instr: Parsley[DeInstr] = directive |
  ("movzx" | "mov") ~> DeMov(dst <~ ",", operand) |
  "cmovne" ~> DeCMovNe(dst <~ ",", operand) |
  "cmovl" ~> DeCMovL(dst <~ ",", operand) |
  "cmovge" ~> DeCMovGe(dst <~ ",", operand) |
  "push" ~> DePush(operand) |
  "pop" ~> DePop(dst) |
  "lea" ~> DeLea(dst <~ ",", mem) |
  "add" ~> DeAdd(dst <~ ",", operand) |
  "sub" ~> DeSub(dst <~ ",", operand) |
  "imul" ~> DeIMul(dst <~ ",", operand) |
  "and" ~> DeAnd(dst <~ ",", operand) |
  "or" ~> DeOr(dst <~ ",", operand) |
  "xor" ~> DeXor(dst <~ ",", operand) |
  "inc" ~> DeInc(dst) |
  "dec" ~> DeDec(dst) |
  "shl" ~> DeShl(dst <~ ",", operand) |
  "shr" ~> DeShr(dst <~ ",", operand) |
  "idiv" ~> DeIDiv(operand) |
  "not" ~> DeNot(dst) |
  "neg" ~> DeNeg(dst) |
  "cmp" ~> DeCmp(operand <~ ",", operand) |
  "test" ~> DeTest(operand <~ ",", operand) |
  "jmp" ~> DeJmp(label) |
  "jz" ~> DeJz(label) |
  "jnz" ~> DeJnz(label) |
  "jge" ~> DeJge(label) |
  "jle" ~> DeJle(label) |
  "jo" ~> DeJo(label) |
  "jg" ~> DeJg(label) |
  "jl" ~> DeJl(label) |
  "ja" ~> DeJa(label) |
  "jb" ~> DeJb(label) |
  "je" ~> DeJe(label) |
  "jne" ~> DeJne(label) |
  "sete" ~> DeSete(dst) |
  "setne" ~> DeSetne(dst) |
  "setge" ~> DeSetge(dst) |
  "setle" ~> DeSetle(dst) |
  "setg" ~> DeSetg(dst) |
  "setl" ~> DeSetl(dst) |
  "setz" ~> DeSetz(dst) |
  DeConv <# ("cbw" | "cqw" | "cwd" | "cdq") |
  "call" ~> DeCall(label) |
  DeRet <# "ret" |
  DeLabel(label <~ ":")

/** Parses a directive.
  */
private lazy val directive: Parsley[DeInstr] =
  ".intel_syntax" ~> DeIntelSyntax(label) |
    ".section" ~> DeSection(label) |
    ".globl" ~> DeGlobl(label) |
    ".int" ~> DeIntDir(int) |
    ".asciz" ~> DeAsciz(asciz) |
    DeText <# ".text"

/** Parses a size disambiguation for a memory operand.
  */
private lazy val size: Parsley[Unit] =
  ("byte" | "word" | "dword" | "qword") <~ "ptr"

/** Parses an operand, which can be an immediate value or a destination.
  */
private lazy val operand: Parsley[DeOperand] = imm | dst

/** Parses a destination, which can be a register or memory.
  */
private lazy val dst: Parsley[DeDst] = reg | mem

/** Parses a memory operand.
  */
private lazy val mem: Parsley[DeMem] =
  optional(size) ~> beginMem ~> memInner <~ endMem

// TODO: Get rid of these silly atomics
/** Parses the inner part of a memory operand.
  */
private lazy val memInner: Parsley[DeMem] =
  atomic(DeMem2(reg <~ pm, reg <~ "*", imm <~ pm, imm)) |
    atomic(DeMem2(reg <~ pm, reg <~ "*", imm, pure[DeImm](DeImm(0)))) |
    atomic(
      DeMem2(reg <~ pm, reg, pure[DeImm](DeImm(1)), pure[DeImm](DeImm(0)))
    ) |
    atomic(DeMem1(reg <~ pm, imm)) |
    atomic(DeMemLabel(reg <~ pm, label)) |
    atomic(DeMem1(reg, pure[DeImm](DeImm(0))))

/** Parses a register operand.
  */
private lazy val reg: Parsley[DeReg] =
  regMaker("rbp", "ebp", "bp", "bpl") |
    regMaker("rsp", "esp", "sp", "spl") |
    regMaker("rsi", "esi", "si", "sil") |
    regMaker("rdi", "edi", "di", "dil") |
    regMaker("rip", "eip", "ip", "ipl") |
    regMaker("rax", "eax", "ax", "al") |
    regMaker("rbx", "ebx", "bx", "bl") |
    regMaker("rcx", "ecx", "cx", "cl") |
    regMaker("rdx", "edx", "dx", "dl") |
    regMaker("r8", "r8d", "r8w", "r8b") |
    regMaker("r9", "r9d", "r9w", "r9b") |
    regMaker("r10", "r10d", "r10w", "r10b") |
    regMaker("r11", "r11d", "r11w", "r11b") |
    regMaker("r12", "r12d", "r12w", "r12b") |
    regMaker("r13", "r13d", "r13w", "r13b") |
    regMaker("r14", "r14d", "r14w", "r14b") |
    regMaker("r15", "r15d", "r15w", "r15b")

/** Parses an immediate value operand.
  */
private lazy val imm: Parsley[DeImm] = DeImm(int)

/** Creates a register parser for the given register names.
  * @param name
  *   the register names
  */
private def regMaker(name: String*) =
  DeReg(pure(name.head) <~ name.reverse.map(implicitSymbol(_)).reduce(_ | _))

/** Parses a plus or minus sign.
  */
private lazy val pm: Parsley[Unit] = "+" | "-"

/** Parses the beginning of a memory access.
  */
private lazy val beginMem = "[".explain("memory access must start with '['")

/** Parses the end of a memory access.
  */
private lazy val endMem = "]".explain("memory access must end with ']'")

/** Parses the end of the file.
  */
private lazy val eofP =
  eof.explain("program incorrectly terminated")
