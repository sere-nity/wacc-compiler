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
    def isCompatible(t1: KnownType, t2: KnownType, covariant: Boolean = true): Boolean = (t1, t2) match {
        case (ArrayType(CharType), StringType) => covariant // char[] can be weakened to string
        case (ArrayType(UnknownType), ArrayType(_)) => covariant // empty array is compatible with any array type
        case (ArrayType(elem1), ArrayType(elem2)) => isCompatible(elem1, elem2, false)
        case (PairType(fst1, snd1), PairType(fst2, snd2)) => // Pair erasure rules
            fst1 == UnknownType || snd1 == UnknownType ||
            fst2 == UnknownType || snd2 == UnknownType ||
            // Regular pair compatibility check - must be compatible in both directions
            (isCompatible(fst1, fst2) && isCompatible(fst2, fst1) &&
             isCompatible(snd1, snd2) && isCompatible(snd2, snd1))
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
    errs: mutable.ListBuffer[DetailedSemanticError],
    var inFunction: Boolean = false, // Track whether we're in a function or main program
    functions: mutable.Map[String, (List[KnownType], KnownType)] = mutable.Map.empty // Map function names to (param types, return type)
) {
    def error(kind: SemanticErrorKind, pos: Position): Option[KnownType] = {
        errs += DetailedSemanticError(kind, pos)
        None
    }

    def typeOfVar(name: String): Option[KnownType] =
        typeInfo.lookupVar(name)

    def createChildScope(): TypeCheckerCtx = 
        copy(typeInfo = typeInfo.createChildScope())

    def addFunction(name: String, paramTypes: List[KnownType], returnType: KnownType): Boolean = {
        if (functions.contains(name)) {
            errs += DetailedSemanticError(SpecialMessage(s"Function $name is already defined"), Position(0, 0))
            false
        } else {
            functions += (name -> (paramTypes, returnType))
            true
        }
    }

    // WACC operates under the assumption that all function names are available anywhere in the code,
    // even if the function is reference before it has been declared. To deal with this, we first
    // optimistically register all the functions into the context and then hope everything
    // sorts itself after. So far, it seems to be doing that.
    def registerAllFunctions(stmt: Stmt): Unit = {
        stmt match {
            case Sequence(f, s) => f match {
                case Function(typex, name, params, _) => {
                    // Retrieve all param types
                    val semTypedParams = params.map(p => (convertToSem(p.typex), p.name))

                    // Register the function in the main context
                    addFunction(name, semTypedParams.map(_._1), convertToSem(typex))
                    registerAllFunctions(s)
                }
                case _ => ()
            }
            case _ => println("... this really shouldn't happen.")
        }
    }
}

def check(expr: Expr)(using ctx: TypeCheckerCtx): Option[KnownType] =
    expr match {
        case Ident(name, pos) =>
            ctx.typeOfVar(name).orElse {
                ctx.error(UndefinedVariable(name), pos) // TODO: add position
            }

        case IntLiter(_) => Some(IntType)
        case BoolLiter(_) => Some(BoolType)
        case CharLiter(_) => Some(CharType)
        case StrLiter(_) => Some(StringType)
        case PairLiter(_) => Some(PairType(UnknownType, UnknownType))
        case ArrayElem(array, indices, pos) => checkArrayAccess(array, indices, pos)

        // Arithmetic operators
        case Add(l, r, pos) => checkArithBinOp(l, r, pos)
        case Sub(l, r, pos) => checkArithBinOp(l, r, pos)
        case Mul(l, r, pos) => checkArithBinOp(l, r, pos)
        case Div(l, r, pos) => checkArithBinOp(l, r, pos)
        case Mod(l, r, pos) => checkArithBinOp(l, r, pos)
            
        // Comparison operators
        case GT(l, r, pos) => checkComparisonOp(l, r, pos)
        case GTE(l, r, pos) => checkComparisonOp(l, r, pos)
        case LT(l, r, pos) => checkComparisonOp(l, r, pos)
        case LTE(l, r, pos) => checkComparisonOp(l, r, pos)
            
        // Equality operators
        case EQ(l, r, pos) => checkEqualityOp(l, r, pos)
        case NEQ(l, r, pos) => checkEqualityOp(l, r, pos)
            
        // Boolean operators
        case And(l, r, pos) => checkBinOp(l, r, KnownType.Bool, KnownType.Bool, pos)
        case Or(l, r, pos) => checkBinOp(l, r, KnownType.Bool, KnownType.Bool, pos)

        // Unary operators
        case Not(e, pos) => checkUnOp(e, KnownType.Bool, KnownType.Bool, pos)
        case Neg(e, pos) => checkUnOp(e, KnownType.Int, KnownType.Int, pos)
        case Len(e, pos) => 
            check(e) match {
                case Some(ArrayType(_)) => Some(KnownType.Int)
                case _ => ctx.error(InvalidOperation(
                    "len",
                    List(UnknownType),
                    "len can only be used on arrays", None), pos)
            }
        case Ord(e, pos) => checkUnOp(e, KnownType.Char, KnownType.Int, pos)
        case Chr(e, pos) => checkUnOp(e, KnownType.Int, KnownType.Char, pos)
    }

private def checkArrayAccess(array: String, indices: List[Expr], pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] =
    ctx.typeOfVar(array).flatMap { ty =>
        indices.foldLeft[Option[KnownType]](Some(ty)) { (currentTy, idx) =>
            currentTy.flatMap {
                case ArrayType(elemTy) =>
                    check(idx) match {
                        case Some(IntType) => Some(elemTy)
                        case Some(actualType) => ctx.error(InvalidOperation(
                            "array index",
                            List(actualType),
                            s"Array indices for $array must be integers",
                            None
                        ), pos)
                        case _ => ctx.error(InvalidOperation(
                            "array index",
                            List(UnknownType),
                            s"Array indices for $array must be integers",
                            None
                        ), pos)
                    }
                case other => 
                    ctx.error(InvalidOperation(
                        "array access",
                        List(other),
                        s"Variable $array is not an array",
                        None
                    ), pos)
            }
        }
    }

private def checkEqualityOp(l: Expr, r: Expr, pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(lt), Some(rt)) if KnownType.isCompatible(lt, rt) || KnownType.isCompatible(rt, lt) => 
            Some(KnownType.Bool)
          case (Some(ty1), Some(ty2)) => 
            val reason = (ty1, ty2) match {
                case (ArrayType(CharType), t) if t != StringType => 
                    "char[] is only compatible with string type"
                case (ArrayType(_), ArrayType(_)) => 
                    "arrays must have compatible element types"
                case (PairType(_, _), PairType(_, _)) =>
                    "pairs must have compatible element types"
                case (UnknownType, UnknownType) =>
                    "cannot compare two unknown types"
                case _ =>
                    s"types must be exactly equal (got $ty1 and $ty2)"
            }
            
            val suggestion = (ty1, ty2) match {
                case (ArrayType(_), _) | (_, ArrayType(_)) =>
                    Some("ensure array types match or use char[] with string")
                case (PairType(_, _), _) | (_, PairType(_, _)) =>
                    Some("ensure pair elements have compatible types")
                case _ =>
                    Some(s"use values of the same type")
            }

            ctx.error(InvalidOperation(
                "equality comparison",
                List(ty1, ty2),
                reason,
                suggestion
            ), pos)
        case _ => ctx.error(InvalidOperation(
            "equality comparison",
            List(UnknownType),
            "types must be exactly equal",
            Some("use values of the same type")
        ), pos)
    }
}

private def checkArithBinOp(l: Expr, r: Expr, pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(IntType), Some(IntType)) => Some(IntType)
        case (Some(actualType1), Some(actualType2)) => ctx.error(InvalidOperation(
            "arithmetic operator", 
            List(actualType1, actualType2), 
            s"must be applied on ints", None), pos)
        case _ => ctx.error(InvalidOperation(
            "arithmetic operator", 
            List(UnknownType), 
            s"must be applied on ints", None), pos)
    }
}

private def checkComparisonOp(l: Expr, r: Expr, pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(lt), Some(rt)) if (lt == IntType && rt == IntType) || 
                                    (lt == CharType && rt == CharType) => 
            Some(BoolType)
        case (Some(ty1), Some(ty2)) => ctx.error(
            InvalidOperation(
                "comparison op",
                List(ty1, ty2),
                "types incompatible!",
                Some("comparison only works on ints and chars")), pos)
        case _ => ctx.error(InvalidOperation(
            "comparison op",
            List(UnknownType),
            "types incompatible!",
            Some("comparison only works on ints and chars")), pos)
    }
}

private def checkBinOp(l: Expr, r: Expr, expectedTy: KnownType, resultTy: KnownType, pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    val lType = check(l)
    val rType = check(r)
    (lType, rType) match {
        case (Some(`expectedTy`), Some(`expectedTy`)) => Some(resultTy)
        case (Some(ty1), Some(ty2))=> ctx.error(InvalidOperation(
            "boolean binary op", 
            List(ty1, ty2), 
            s"expected type $expectedTy", None), pos)
        case _ => ctx.error(InvalidOperation(
            "boolean binary op", 
            List(UnknownType), 
            s"expected type $expectedTy", None), pos)
    }
}

private def checkUnOp(e: Expr, expectedTy: KnownType, resultTy: KnownType, pos: Position)(using ctx: TypeCheckerCtx): Option[KnownType] = {
    check(e) match {
        case Some(`expectedTy`) => Some(resultTy)
        case Some(actualType) => ctx.error(InvalidOperation(
            "Invalid application of unary op",
            List(actualType),
            s"expected type $expectedTy",
            None), pos)
        case _ => ctx.error(InvalidOperation(
            "Invalid application of unary op",
            List(UnknownType),
            s"expected type $expectedTy",
            None), pos)
    }
}

private def checkStmt(stmt: Stmt)(using ctx: TypeCheckerCtx): Unit =
    stmt match {
        case Skip() => ()

        // IO statements
        case Print(expr) => check(expr)
        case Println(expr) => check(expr)

        case Create(typ, name, rhs, pos) =>
                val semTy = convertToSem(typ)
                // First check RHS before adding variable to scope
                val rhsType = checkRValue(rhs)
                rhsType.foreach { rt =>
                    if (!KnownType.isCompatible(rt, semTy)) {
                        ctx.error(TypeMismatch(semTy, rt), pos)
                    }
                }
                ctx.typeInfo.addVar(name, semTy)
        

        case Assign(lhs, rhs, pos) =>
            val lhsType = checkLValue(lhs)
            val rhsType = checkRValue(rhs)
            (lhsType, rhsType) match {
                case (Some(l), Some(r)) =>
                    // Allow assignment if either type is compatible with the other
                    if (!KnownType.isCompatible(r, l) && !KnownType.isCompatible(l, r)) {
                        ctx.error(TypeMismatch(l, r), pos)
                    }
                case _ => ()
            }

        case Read(lhs, pos) =>
            checkLValue(lhs).foreach {
                case IntType | CharType => ()
                case actualType => ctx.error(
                    InvalidOperation(
                        "read", 
                        List(actualType), 
                        "can only read int or char", 
                        None ), pos)
            }

        case Free(expr, pos) =>
            check(expr) match {
                case Some(ArrayType(_) | PairType(_, _)) => ()
                case Some(actualType) => ctx.error(
                    InvalidOperation(
                        "free", 
                        List(actualType), 
                        "can only free arrays and pairs", 
                        None ), pos)
                case _ => ctx.error(
                    InvalidOperation(
                        "free", 
                        List(UnknownType), 
                        "can only free arrays and pairs", 
                        None ), pos)
            }

        case Return(expr, pos) =>
            if (!ctx.inFunction) {
                ctx.error( InvalidOperation(
                        "return", 
                        List(), 
                        "Cannot return from main program", 
                         Some("Only use return statements inside functions")), pos)
            } else {
                check(expr)
            }

        case Exit(expr, pos) =>
            check(expr) match {
                case Some(IntType) => ()
                case Some(actualType) => ctx.error(InvalidOperation(
                    "exit", 
                    List(actualType), 
                    "can only exit with an int", 
                    None), pos)
                case _ => 
                    ctx.error(InvalidOperation(
                        "exit", 
                        List(UnknownType), 
                        "can only exit with an int", 
                        None), pos)
            }

        case If(cond, thenStmt, elseStmt, pos) =>
            check(cond) match {
                case Some(BoolType) =>
                    checkStmt(thenStmt)(using ctx.createChildScope())
                    checkStmt(elseStmt)(using ctx.createChildScope())
                case Some(actualType) =>
                    ctx.error(InvalidOperation(
                        "If Statement", 
                        List(actualType),
                        "if statement condition must be of type boolean", None), pos)
                case _ => 
                    ctx.error(InvalidOperation(
                        "If Statement", 
                        List(UnknownType),
                        "if statement condition must be of type boolean", None), pos)
            }

        case While(cond, body, pos) =>
            check(cond) match {
                case Some(BoolType) =>
                    checkStmt(body)(using ctx.createChildScope())
                case Some(actualType) =>
                    ctx.error(InvalidOperation(
                        "While Loop",
                        List(actualType),
                        "while loop condition must be of type boolean", None), pos)
                case _ => 
                    ctx.error(InvalidOperation(
                        "While Loop",
                        List(UnknownType),
                        "while loop condition must be of type boolean", None), pos)
            }

        case Block(stmt) => 
            checkStmt(stmt)(using ctx.createChildScope())

        case Sequence(first, second) =>
            checkStmt(first)
            checkStmt(second)
        case Function(typex, name, params, (oinit, last)) =>
            // Check for duplicate parameter names
            val paramNames = params.map(_.name)
            if (paramNames.distinct.length != paramNames.length) {
                ctx.error(SpecialMessage("Function parameters must have unique names"), Position(0, 0))
                return
            }

            // Create a new scope that ONLY contains function parameters
            val childCtx = TypeCheckerCtx(
                typeInfo = TypeInfo(), // Empty scope
                errs = ctx.errs,
                inFunction = true,
                functions = ctx.functions
            )
            
            // Add only the parameters to the new scope
            params.foreach { p =>
                childCtx.typeInfo.addVar(p.name, convertToSem(p.typex))
            }

            // Check the function body statement, reconstructing it depending on `oinit`
            oinit match {
                case None => checkStmt(last)(using childCtx)
                case Some(init) => checkStmt(Sequence(init, last))(using childCtx)
            }

            // Check return type matches declared function type
            last match {
                case Return(expr, pos) => check(expr)(using childCtx)
                case Exit(expr, pos) => check(expr)(using childCtx)
                case If(_, thenStmt, elseStmt, pos) => 
                    // Both branches must return and their types must be compatible
                    def getLastStmt(stmt: Stmt): Option[(Stmt, Position)] = stmt match {
                        case Sequence(_, last) => getLastStmt(last)
                        case Block(inner) => getLastStmt(inner)
                        case If(_, thenStmt, elseStmt, ifPos) =>
                            // For nested if, both branches must return
                            (getLastStmt(thenStmt), getLastStmt(elseStmt)) match {
                                case (Some(_), Some(_)) => Some((stmt, ifPos))
                                case _ => None
                            }
                        case Return(_, pos) => Some((stmt, pos))
                        case Exit(_, pos) => Some((stmt, pos))
                        case _ => None
                    }
                    
                    def checkIfBranch(stmt: Stmt): Option[KnownType] = getLastStmt(stmt).flatMap {
                        case (Return(expr, _), _) => check(expr)(using childCtx)
                        case (Exit(expr, _), _) => check(expr)(using childCtx)
                        case (If(_, thenS, elseS, _), p) => 
                            (checkIfBranch(thenS), checkIfBranch(elseS)) match {
                                case (Some(t1), Some(t2)) if KnownType.isCompatible(t1, t2) => Some(t1)
                                case (Some(t1), Some(t2)) if KnownType.isCompatible(t2, t1) => Some(t2)
                                case _ => ctx.error(SpecialMessage("Both branches of if statement must return compatible types"), p)
                            }
                        case _ => None
                    }

                    (checkIfBranch(thenStmt), checkIfBranch(elseStmt)) match {
                        case (Some(t1), Some(t2)) if KnownType.isCompatible(t1, t2) => Some(t1)
                        case (Some(t1), Some(t2)) if KnownType.isCompatible(t2, t1) => Some(t2)
                        case _ => ctx.error(SpecialMessage("Both branches of if statement must return or exit with compatible types"), pos)
                    }
                case _ => ctx.error(SpecialMessage("Function body must end with a return or exit statement"), Position(0, 0))
            } match {
                case None => () // should be an error message from the ctx already?
                case Some(t) =>
                    if (!KnownType.isCompatible(convertToSem(typex), t)) {
                        ctx.error(TypeMismatch(convertToSem(typex), t), Position(0, 0)) // TODO: fix the error message position
                    }
            }


    }

private def checkLValue(lvalue: LValue)(using ctx: TypeCheckerCtx): Option[KnownType] =
    lvalue match {
        case IdentL(name, pos) => ctx.typeOfVar(name)
        case ArrayElemL(array, indices, pos) => checkArrayAccess(array, indices, pos)
        case PairElem(fst, snd, pos) =>
            checkLValue(snd).flatMap { ty =>
                ty match {
                    case PairType(fstTy, sndTy) =>
                        if (fst == "fst") Some(fstTy) else Some(sndTy)
                    case _ if ty.isInstanceOf[PairType] =>
                        // For erased pair types, we don't know the type
                        Some(KnownType.Unknown)
                    case _ =>
                        ctx.error(InvalidOperation(
                            "pair element acess",
                            List(ty),
                            "cannot extract pair element from non-pair type", None)
                            , pos)
                }
            }
    }

private def checkRValue(rvalue: RValue)(using ctx: TypeCheckerCtx): Option[KnownType] =
    rvalue match {
        case ExprR(expr) =>
            check(expr)
        case ArrayLiterR(elems, pos) =>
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
                            ctx.error(InvalidOperation("array",
                            elemTypes,
                            "array elements must have compatible types", 
                            None), pos)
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
        case CallR(func, args, pos) =>
            // Check that function exists and argument types match
            ctx.functions.get(func) match {
                case Some((paramTypes, returnType)) =>
                    // Check number of arguments matches
                    if (args.length != paramTypes.length) {
                        ctx.error(SpecialMessage(s"Function $func expects ${paramTypes.length} arguments but got ${args.length}"), pos)
                    } else {
                        // Check argument types match parameter types
                        val argTypes = args.map(check).flatten
                        if (argTypes.length != args.length) None
                        else {
                            val typesMatch = (paramTypes zip argTypes).forall {
                                case (paramTy, argTy) => KnownType.isCompatible(argTy, paramTy)
                            }
                            if (!typesMatch) {
                                ctx.error(SpecialMessage(s"Argument types for function $func do not match parameter types"), pos)
                            } else {
                                Some(returnType)
                            }
                        }
                    }
                case None =>
                    ctx.error(SpecialMessage(s"Undefined function $func"), pos)
            }
        case elem: PairElem => checkLValue(elem)
    }