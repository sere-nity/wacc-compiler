package wacc

import scala.collection.mutable

// Use semantic types for type checking
type KnownType = SemType

object KnownType {
    // Type constructors
    def Int: KnownType = IntType
    def Bool: KnownType = BoolType
    def Char: KnownType = CharType
    def String: KnownType = StringType
    def Array(elem: KnownType): KnownType = ArrayType(elem)
    def Pair(fst: KnownType, snd: KnownType): KnownType = PairType(fst, snd)
    def Unknown: KnownType = UnknownType
    
    // Check if type t1 is compatible with type t2 (can be assigned to t2)
    def isCompatible(t1: KnownType, t2: KnownType): Boolean = (t1, t2) match {
        case (ArrayType(CharType), StringType) => true // char[] can be weakened to string
        case (ArrayType(UnknownType), ArrayType(_)) => true // empty array is compatible with any array type
        case (PairType(fst1, snd1), PairType(fst2, snd2)) => // Pair erasure rules
            (fst1 == UnknownType || fst2 == UnknownType) ||
            (snd1 == UnknownType || snd2 == UnknownType) ||
            (isCompatible(fst1, fst2) && isCompatible(snd1, snd2))
        case (UnknownType, UnknownType) => false // Cannot assign between unknown types
        case (UnknownType, _) => true // Unknown type can be assigned to any type (for pair elements)
        case (_, UnknownType) => true // Any type can be assigned to unknown type (for pair elements)
        case (t1, t2) => t1 == t2 // All other types must match exactly
    }
}

final case class TypeInfo(
    currentScope: mutable.Map[String, KnownType] = mutable.Map.empty, // Mutable current scope
    parentScope: Map[String, KnownType] = Map.empty // Immutable flattened parent scope
) {
    def lookupVar(name: String): Option[KnownType] = {
        currentScope.get(name).orElse(parentScope.get(name))
    }

    def createChildScope(): TypeInfo = {
        // Create new scope with current becoming parent (flattened)
        TypeInfo(
            currentScope = mutable.Map.empty,
            parentScope = currentScope.toMap ++ parentScope
        )
    }

    def addVar(name: String, ty: KnownType): Unit = {
        currentScope += (name -> ty)
    }
}

final case class TypeCheckerCtx(
    typeInfo: TypeInfo,
    errs: mutable.ListBuffer[SemanticError],
    inFunction: Boolean = false, // Track whether we're in a function or main program
    functions: mutable.Map[String, (List[KnownType], KnownType)] = mutable.Map.empty // Map function names to (param types, return type)
) {
    def error(msg: String, pos: Position): Option[KnownType] = {
        errs += SemanticError(msg, pos)
        None
    }

    def typeOfVar(name: String): Option[KnownType] =
        typeInfo.lookupVar(name)

    def createChildScope(): TypeCheckerCtx = 
        copy(typeInfo = typeInfo.createChildScope())

    def addFunction(name: String, paramTypes: List[KnownType], returnType: KnownType): Unit = {
        functions += (name -> (paramTypes, returnType))
    }
}

def check(expr: Expr)(using ctx: TypeCheckerCtx): Option[KnownType] =
    expr match {
        case Ident(name) =>
            ctx.typeOfVar(name).orElse {
                ctx.error(s"Unknown variable $name", Position(0, 0)) // TODO: add position
            }

        case IntLiter(_) => Some(IntType)
        case BoolLiter(_) => Some(BoolType)
        case CharLiter(_) => Some(CharType)
        case StrLiter(_) => Some(StringType)
        case PairLiter(_) => Some(PairType(UnknownType, UnknownType))
        case ArrayElem(array, indices) => checkArrayAccess(array, indices)

        // Arithmetic operators
        case Add(l, r) => checkArithBinOp(l, r)
        case Sub(l, r) => checkArithBinOp(l, r)
        case Mul(l, r) => checkArithBinOp(l, r)
        case Div(l, r) => checkArithBinOp(l, r)
        case Mod(l, r) => checkArithBinOp(l, r)
            
        // Comparison operators
        case GT(l, r) => checkComparisonOp(l, r)
        case GTE(l, r) => checkComparisonOp(l, r)
        case LT(l, r) => checkComparisonOp(l, r)
        case LTE(l, r) => checkComparisonOp(l, r)
            
        // Equality operators
        case EQ(l, r) => checkEqualityOp(l, r)
        case NEQ(l, r) => checkEqualityOp(l, r)
            
        // Boolean operators
        case And(l, r) => checkBinOp(l, r, KnownType.Bool, KnownType.Bool)
        case Or(l, r) => checkBinOp(l, r, KnownType.Bool, KnownType.Bool)

        // Unary operators
        case Not(e) => checkUnOp(e, KnownType.Bool, KnownType.Bool)
        case Neg(e) => checkUnOp(e, KnownType.Int, KnownType.Int)
        case Len(e) => 
            check(e) match {
                case Some(ArrayType(_)) => Some(KnownType.Int)
                case _ => ctx.error("len requires array type", Position(0, 0))
            }
        case Ord(e) => checkUnOp(e, KnownType.Char, KnownType.Int)
        case Chr(e) => checkUnOp(e, KnownType.Int, KnownType.Char)
    }

private def checkArrayAccess(array: String, indices: List[Expr])(using ctx: TypeCheckerCtx): Option[KnownType] =
    ctx.typeOfVar(array).flatMap { ty =>
        indices.foldLeft[Option[KnownType]](Some(ty)) { (currentTy, idx) =>
            currentTy.flatMap {
                case ArrayType(elemTy) =>
                    check(idx) match {
                        case Some(IntType) => Some(elemTy)
                        case _ => ctx.error("Array indices must be integers", Position(0, 0))
                    }
                case other => 
                    ctx.error(s"Cannot index into non-array type $other", Position(0, 0))
            }
        }
    }

private def checkEqualityOp(l: Expr, r: Expr)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(lt), Some(rt)) if KnownType.isCompatible(lt, rt) || KnownType.isCompatible(rt, lt) => 
            Some(KnownType.Bool)
        case _ => 
            ctx.error("Cannot compare values of different types", Position(0, 0))
    }
}

private def checkArithBinOp(l: Expr, r: Expr)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(IntType), Some(IntType)) => Some(IntType)
        case _ => ctx.error("Arithmetic operators require integer operands", Position(0, 0))
    }
}

private def checkComparisonOp(l: Expr, r: Expr)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(lt), Some(rt)) if (lt == IntType && rt == IntType) || 
                                    (lt == CharType && rt == CharType) => 
            Some(BoolType)
        case _ => ctx.error("Comparison operators require matching int or char operands", Position(0, 0))
    }
}

private def checkBinOp(l: Expr, r: Expr, expectedTy: KnownType, resultTy: KnownType)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(`expectedTy`), Some(`expectedTy`)) => Some(resultTy)
        case _ => ctx.error(s"Binary operator requires $expectedTy operands", Position(0, 0))
    }
}

private def checkUnOp(e: Expr, expectedTy: KnownType, resultTy: KnownType)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    check(e) match {
        case Some(`expectedTy`) => Some(resultTy)
        case _ => ctx.error(s"Unary operator requires $expectedTy operand", Position(0, 0))
    }
}

def checkStmt(stmt: Stmt)(using ctx: TypeCheckerCtx): Unit =
    stmt match {
        case Skip() => ()

        // IO statements
        case Print(expr) => check(expr)
        case Println(expr) => check(expr)

        case Create(typ, name, rhs) =>
            convertToSem(typ) match {
                case Right(semTy) => 
                    // First check RHS before adding variable to scope
                    val rhsType = checkRValue(rhs)
                    rhsType.foreach { rt =>
                        if (!KnownType.isCompatible(rt, semTy)) {
                            ctx.error(s"Type mismatch in declaration: expected $semTy but got $rt", Position(0, 0))
                        }
                    }
                    ctx.typeInfo.addVar(name, semTy)
                case Left(err) => ctx.error(err.message, err.position)
            }

        case Assign(lhs, rhs) =>
            val lhsType = checkLValue(lhs)
            val rhsType = checkRValue(rhs)
            (lhsType, rhsType) match {
                case (Some(l), Some(r)) =>
                    // Allow assignment if either type is compatible with the other
                    if (!KnownType.isCompatible(r, l) && !KnownType.isCompatible(l, r)) {
                        ctx.error(s"Type mismatch in assignment: expected $l but got $r", Position(0, 0))
                    }
                case _ => ()
            }

        case Read(lhs) =>
            checkLValue(lhs).foreach {
                case IntType | CharType => ()
                case _ => ctx.error("Can only read int or char", Position(0, 0))
            }

        case Free(expr) =>
            check(expr) match {
                case Some(ArrayType(_) | PairType(_, _)) => ()
                case _ => ctx.error("Can only free arrays or pairs", Position(0, 0))
            }

        case Return(expr) =>
            if (!ctx.inFunction) {
                ctx.error("Cannot return from main program", Position(0, 0))
            } else {
                check(expr)
            }

        case Exit(expr) =>
            check(expr) match {
                case Some(IntType) => ()
                case _ => ctx.error("Exit code must be an integer", Position(0, 0))
            }

        case If(cond, thenStmt, elseStmt) =>
            check(cond) match {
                case Some(BoolType) =>
                    checkStmt(thenStmt)(using ctx.createChildScope())
                    checkStmt(elseStmt)(using ctx.createChildScope())
                case _ =>
                    ctx.error("If condition must be boolean", Position(0, 0))
            }

        case While(cond, body) =>
            check(cond) match {
                case Some(BoolType) =>
                    checkStmt(body)(using ctx.createChildScope())
                case _ =>
                    ctx.error("While condition must be boolean", Position(0, 0))
            }

        case Block(stmt) => 
            checkStmt(stmt)(using ctx.createChildScope())

        case Sequence(first, second) =>
            checkStmt(first)
            checkStmt(second)
        case _: Function => () // Function declarations are handled separately

    }

private def checkLValue(lvalue: LValue)(using ctx: TypeCheckerCtx): Option[KnownType] =
    lvalue match {
        case IdentL(name) => ctx.typeOfVar(name)
        case ArrayElemL(array, indices) => checkArrayAccess(array, indices)
        case PairElem(fst, snd) =>
            checkLValue(snd).flatMap { ty =>
                ty match {
                    case PairType(fstTy, sndTy) =>
                        if (fst == "fst") Some(fstTy) else Some(sndTy)
                    case _ if ty.isInstanceOf[PairType] =>
                        // For erased pair types, we don't know the type
                        Some(KnownType.Unknown)
                    case _ =>
                        ctx.error(s"Cannot extract pair element from non-pair type $ty", Position(0, 0))
                }
            }
    }

private def checkRValue(rvalue: RValue)(using ctx: TypeCheckerCtx): Option[KnownType] =
    rvalue match {
        case ExprR(expr) =>
            check(expr)
        case ArrayLiterR(elems) =>
            if (elems.isEmpty) Some(KnownType.Array(KnownType.Unknown))
            else {
                val elemTypes = elems.map(check).flatten
                if (elemTypes.length != elems.length) None
                else {
                    // Find lowest common ancestor type
                    val commonType = elemTypes.reduce { (t1, t2) =>
                        if (KnownType.isCompatible(t1, t2)) t2
                        else if (KnownType.isCompatible(t2, t1)) t1
                        else {
                            ctx.error("Array elements must have compatible types", Position(0, 0))
                            t1
                        }
                    }
                    Some(KnownType.Array(commonType))
                }
            }
        case NewPairR(fst, snd) =>
            for {
                fstTy <- check(fst)
                sndTy <- check(snd)
            } yield {
                // Apply pair erasure rules
                val fstErased = if (fstTy.isInstanceOf[PairType]) KnownType.Unknown else fstTy
                val sndErased = if (sndTy.isInstanceOf[PairType]) KnownType.Unknown else sndTy
                KnownType.Pair(fstErased, sndErased)
            }
        case CallR(func, args) =>
            // Check that function exists and argument types match
            ctx.functions.get(func) match {
                case Some((paramTypes, returnType)) =>
                    // Check number of arguments matches
                    if (args.length != paramTypes.length) {
                        ctx.error(s"Function $func expects ${paramTypes.length} arguments but got ${args.length}", Position(0, 0))
                    } else {
                        // Check argument types match parameter types
                        val argTypes = args.map(check).flatten
                        if (argTypes.length != args.length) None
                        else {
                            val typesMatch = (paramTypes zip argTypes).forall {
                                case (paramTy, argTy) => KnownType.isCompatible(argTy, paramTy)
                            }
                            if (!typesMatch) {
                                ctx.error(s"Argument types for function $func do not match parameter types", Position(0, 0))
                            } else {
                                Some(returnType)
                            }
                        }
                    }
                case None =>
                    ctx.error(s"Undefined function $func", Position(0, 0))
            }
        case elem: PairElem => checkLValue(elem)
    }