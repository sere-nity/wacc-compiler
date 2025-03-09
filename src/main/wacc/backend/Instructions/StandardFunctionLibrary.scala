package wacc    

// WHENEVER WE USE THIS BOILERPLATE CODE
// WE MUST CALL IT WITH THE FORMAT FUNCTION TO CONVERT TO STRING

val intPrint: List[Instruction] = List(
  Comment("length of .L._printi_str0"),
  WordValue(2),
  Label(".L._printi_str0"),
  AsciiValue("%d"),
  Align(4),
  Label("_printi"),
// probably don't need these comments since comments are already handled
//   Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, true, false),
  Move(DoubleSize, X1, RegisterOperand(X0)),
  SetAdr(X0, LabelOperand(".L._printi_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
//   Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, false, true),
  ReturnInstr()
)

val charPrint: List[Instruction] = List(
  Comment("length of .L._printc_str0"),
  WordValue(2),
  Label(".L._printc_str0"),
  AsciiValue("%c"),
  Align(4),
  Label("_printc"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),
  Move(DoubleSize, X1, RegisterOperand(X0)),
  SetAdr(X0, LabelOperand(".L._printc_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val boolPrint: List[Instruction] = List(
  // .L._printb_str0 => "false"
  Comment("length of .L._printb_str0"),
  WordValue(5),
  Label(".L._printb_str0"),
  AsciiValue("false"),

  // .L._printb_str1 => "true"
  Comment("length of .L._printb_str1"),
  WordValue(4),
  Label(".L._printb_str1"),
  AsciiValue("true"),

  // .L._printb_str2 => "%.*s"
  Comment("length of .L._printb_str2"),
  WordValue(4),
  Label(".L._printb_str2"),
  AsciiValue("%.*s"),

  Align(4),
  Label("_printb"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  // cmp w0, #0
  Compare(WordSize, W0, ImmediateValue(0)),
  // b.ne .L_printb0
  BranchConditional(Condition.ne, LabelOperand(".L_printb0")),

  // adr x2, .L._printb_str0
  SetAdr(X2, LabelOperand(".L._printb_str0")),
  // b .L_printb1
  Branch(LabelOperand(".L_printb1")),

  Label(".L_printb0"),
  // adr x2, .L._printb_str1
  SetAdr(X2, LabelOperand(".L._printb_str1")),

  Label(".L_printb1"),
  // ldur w1, [x2, #-4]
  LoadInstr(WordSize, W1, ImmOffset(X2, -4), true),
  // adr x0, .L._printb_str2
  SetAdr(X0, LabelOperand(".L._printb_str2")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val stringPrint: List[Instruction] = List(
  Comment("length of .L._prints_str0"),
  WordValue(4),
  Label(".L._prints_str0"),
  AsciiValue("%.*s"),
  Align(4),
  Label("_prints"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  // mov x2, x0
  Move(DoubleSize, X2, RegisterOperand(X0)),
  // ldur w1, [x0, #-4]
  LoadInstr(WordSize, W1, ImmOffset(X0, -4), true),

  // adr x0, .L._prints_str0
  SetAdr(X0, LabelOperand(".L._prints_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val pairPrint: List[Instruction] = List(
  Comment("length of .L._printp_str0"),
  WordValue(2),
  Label(".L._printp_str0"),
  AsciiValue("%p"),
  Align(4),
  Label("_printp"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Move(DoubleSize, X1, RegisterOperand(X0)),
  SetAdr(X0, LabelOperand(".L._printp_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)


val intRead: List[Instruction] = List(
  Comment("length of .L._readi_str0"),
  WordValue(2),
  Label(".L._readi_str0"),
  AsciiValue("%d"),
  Align(4),
  Label("_readi"),
  Comment("X0 contains the 'original' destination for the read"),
  Comment("push {x0, lr} in one go"),
  StorePair(X0, LR, SP, -16, writeBack = true, postIncrement = false),

  // mov x1, sp
  Move(DoubleSize, X1, RegisterOperand(SP)),

  // adr x0, .L._readi_str0
  SetAdr(X0, LabelOperand(".L._readi_str0")),
  BranchLink(LabelOperand("scanf")),
  Comment("pop {x0, lr}"),
  LoadPair(X0, LR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val charRead: List[Instruction] = List(
  Comment("length of .L._readc_str0"),
  WordValue(3),
  Label(".L._readc_str0"),
  AsciiValue(" %c"),
  Align(4),
  Label("_readc"),
  Comment("X0 contains the 'original' destination for the read"),
  Comment("push {x0, lr} in one go"),
  StorePair(X0, LR, SP, -16, writeBack = true, postIncrement = false),

  // mov x1, sp
  Move(DoubleSize, X1, RegisterOperand(SP)),

  // adr x0, .L._readc_str0
  SetAdr(X0, LabelOperand(".L._readc_str0")),
  BranchLink(LabelOperand("scanf")),
  Comment("pop {x0, lr}"),
  LoadPair(X0, LR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)
val printLnFunction: List[Instruction] = List(
  Comment("length of .L._println_str0"),
  WordValue(0),
  Label(".L._println_str0"),
  AsciiValue(""),
  Align(4),
  Label("_println"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  SetAdr(X0, LabelOperand(".L._println_str0")),
  BranchLink(LabelOperand("puts")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val overflowFunc: List[Instruction] = List(
  Comment("length of .L._errOverflow_str0"),
  WordValue(52),
  Label(".L._errOverflow_str0"),
  AsciiValue("fatal error: integer overflow or underflow occurred\\n"),
  Align(4),
  Label("_errOverflow"),

  // adr x0, .L._errOverflow_str0
  SetAdr(X0, LabelOperand(".L._errOverflow_str0")),
  BranchLink(LabelOperand("_prints")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val divZeroErrorFunc: List[Instruction] = List(
  Comment("length of .L._errDivZero_str0"),
  WordValue(40),
  Label(".L._errDivZero_str0"),
  AsciiValue("fatal error: division or modulo by zero\\n"),
  Align(4),
  Label("_errDivZero"),

  SetAdr(X0, LabelOperand(".L._errDivZero_str0")),
  BranchLink(LabelOperand("_prints")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val badCharFunc: List[Instruction] = List(
  Comment("length of .L._errBadChar_str0"),
  WordValue(50),
  Label(".L._errBadChar_str0"),
  AsciiValue("fatal error: int %d is not ascii character 0-127 \\n"),
  Align(4),
  Label("_errBadChar"),

  SetAdr(X0, LabelOperand(".L._errBadChar_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val outOfMemory: List[Instruction] = List(
  Comment("length of .L._errOutOfMemory_str0"),
  WordValue(27),
  Label(".L._errOutOfMemory_str0"),
  AsciiValue("fatal error: out of memory\\n"),
  Align(4),
  Label("_errOutOfMemory"),

  SetAdr(X0, LabelOperand(".L._errOutOfMemory_str0")),
  BranchLink(LabelOperand("_prints")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)


val mallocFunc: List[Instruction] = List(
  Label("_malloc"),
  Comment("push {lr}"),
  // stp lr, xzr, [sp, #-16]!
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  // bl malloc
  BranchLink(LabelOperand("malloc")),

  // cbz x0, _errOutOfMemory
  // We'll assume you have CompareAndBranchZero(X0, LabelOperand("_errOutOfMemory"))
  CompareAndBranchZero(X0, LabelOperand("_errOutOfMemory")),

  Comment("pop {lr}"),
  // ldp lr, xzr, [sp], #16
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr(),

  // .L._errOutOfMemory_str0 => "fatal error: out of memory\n"
  Comment("length of .L._errOutOfMemory_str0"),
  WordValue(27),
  Label(".L._errOutOfMemory_str0"),
  AsciiValue("fatal error: out of memory\\n"),
  Align(4),
  Label("_errOutOfMemory"),

  SetAdr(X0, LabelOperand(".L._errOutOfMemory_str0")),
  BranchLink(LabelOperand("_prints")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val arrayOutOfBoundsFunc: List[Instruction] = List(
  Comment("length of .L._errOutOfBounds_str0"),
  WordValue(42),
  Label(".L._errOutOfBounds_str0"),
  AsciiValue("fatal error: array index %d out of bounds\\n"),
  Align(4),
  Label("_errOutOfBounds"),

  SetAdr(X0, LabelOperand(".L._errOutOfBounds_str0")),
  BranchLink(LabelOperand("printf")),
  Move(DoubleSize, X0, ImmediateValue(0)),
  BranchLink(LabelOperand("fflush")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val intArrayStore: List[Instruction] = List(
  Label("_arrStore4"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  // cmp w17, #0
  Compare(WordSize, W17, ImmediateValue(0)),
  // csel x1, x17, x1, lt
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  // b.lt _errOutOfBounds
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  // ldur w30, [x7, #-4]
  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  // cmp w17, w30
  Compare(WordSize, W17, RegisterOperand(W30)),
  // csel x1, x17, x1, ge
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  // b.ge _errOutOfBounds
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),

  // str w8 [x7, x17, lsl #2]
  StoreInstr(WordSize, W8, RegOffset(X7, X17, 2)),
  // StoreScaled(W8, X7, X17, 2),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)


val strArrayStore: List[Instruction] = List(
  Label("_arrStore8"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Compare(WordSize, W17, ImmediateValue(0)),
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  Compare(WordSize, W17, RegisterOperand(W30)),
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),

  // str x8, [x7, x17, lsl #3] -- see note on scaled addressing
  StoreInstr(DoubleSize, X8, RegOffset(X7, X17, 3)),
  // StoreScaled(X8, X7, X17, 3),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val charBoolArrayStore: List[Instruction] = List(
  Label("_arrStore1"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Compare(WordSize, W17, ImmediateValue(0)),
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  Compare(WordSize, W17, RegisterOperand(W30)),
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),

  // strb w8, [x7, x17] -- see note on scaled addressing
  StoreInstr(ByteSize, W8, RegOffset(X7, X17, 0)),
  // StoreByteReg(W8, X7, X17),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val intArrayLoad: List[Instruction] = List(
  Label("_arrLoad4"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Compare(WordSize, W17, ImmediateValue(0)),
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  Compare(WordSize, W17, RegisterOperand(W30)),
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),

  // ldr w7, [x7, x17, lsl #2] 
  LoadInstr(WordSize, W7, RegOffset(X7, X17, 2)),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val charBoolArrayLoad: List[Instruction] = List(
  Label("_arrLoad1"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Compare(WordSize, W17, ImmediateValue(0)),
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  Compare(WordSize, W17, RegisterOperand(W30)),
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),
  // ldrb w7, [x7, x17]
  LoadInstr(ByteSize, W7, RegOffset(X7, X17, 0)),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)
val strArrayLoad: List[Instruction] = List(
  Label("_arrLoad8"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),

  Compare(WordSize, W17, ImmediateValue(0)),
  Csel(DoubleSize, X1, X17, X1, Condition.lt),
  BranchConditional(Condition.lt, LabelOperand("_errOutOfBounds")),

  LoadInstr(WordSize, W30, ImmOffset(X7, -4), true),
  Compare(WordSize, W17, RegisterOperand(W30)),
  Csel(DoubleSize, X1, X17, X1, Condition.ge),
  BranchConditional(Condition.ge, LabelOperand("_errOutOfBounds")),

  // ldr x7, [x7, x17, lsl #3] => see note on scaled addressing
  LoadInstr(DoubleSize, X7, RegOffset(X7, X17, 3)),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

val strErrorNull: List[Instruction] = List(
  Comment("length of .L._errNull_str0"),
  WordValue(45),
  Label(".L._errNull_str0"),
  AsciiValue("fatal error: null pointer dereferenced or freed\\n"),
  Align(4),
  Label("_errNull"),
  SetAdr(X0, LabelOperand(".L._errNull_str0")),
  BranchLink(LabelOperand("_prints")),
  Move(WordSize, W0, ImmediateValue(-1)),
  BranchLink(LabelOperand("exit"))
)

val freePair: List[Instruction] = List(
  Label("_freepair"),
  Comment("push {lr}"),
  StorePair(LR, XZR, SP, -16, writeBack = true, postIncrement = false),
  CompareAndBranchZero(X0, LabelOperand("_errNull")),
  BranchLink(LabelOperand("free")),
  Comment("pop {lr}"),
  LoadPair(LR, XZR, SP, 16, writeBack = false, postIncrement = true),
  ReturnInstr()
)

