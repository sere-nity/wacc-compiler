package wacc

import scala.collection.mutable

object Renamer {
    case class RenameState(
        currentScope: mutable.Map[String, String] = mutable.Map.empty, // Mutable current scope
        parentScope: Map[String, String] = Map.empty // Immutable flattened parent scope
    ) {
        def lookupVar(name: String): Option[String] = {
            currentScope.get(name).orElse(parentScope.get(name))
        }

        def createChildScope(): RenameState = {
            // Create new scope with empty current scope and new parent scope
            RenameState(
                currentScope = mutable.Map.empty,
                parentScope = currentScope.toMap ++ parentScope
            )
        }

        def addVar(name: String): Either[WACCError, String] = {
            var counter = 0
            def freshName(name: String): String = {
                counter += 1
                s"${name}_${counter}"
            }

            // Check for double declaration in current scope
            if (currentScope.contains(name)) {
                Left(SemanticError(s"Variable $name already declared in this scope", Position(0, 0)))
            } else {
                // Only rename if the variable exists in parent scope (shadowing)
                val uniqueName = if (parentScope.contains(name)) {
                    val newName = freshName(name)
                    currentScope += (name -> newName)
                    newName
                } else {
                    currentScope += (name -> name)
                    name
                }
                Right(uniqueName)
            }
        }
    }
 
    def rename(prog: Program): Either[WACCError, Program] = {
        def renameExpr(expr: Expr, state: RenameState): Either[WACCError, Expr] = 
            expr match {
                case Ident(name) => 
                    state.lookupVar(name) match {
                        case Some(uniqueName) => Right(Ident(uniqueName))
                        case None => Left(SemanticError(
                            s"Variable $name not in scope",
                            Position(0, 0) // TODO: add position
                        ))
                    }
                case ArrayElem(array, indices) =>
                    val renamedArray = state.lookupVar(array) match {
                        case Some(uniqueName) => Right(uniqueName)
                        case None => Left(SemanticError(s"Array $array not in scope", Position(0, 0)))
                    }
                    val renamedIndices = indices.foldLeft[Either[WACCError, List[Expr]]](Right(Nil)) {
                        case (Right(acc), idx) => renameExpr(idx, state).map(_ :: acc)
                        case (Left(err), _) => Left(err)
                    }
                    for {
                        arr <- renamedArray
                        idxs <- renamedIndices
                    } yield ArrayElem(arr, idxs.reverse)
                case other => Right(other)
            }

        def renameLValue(lvalue: LValue, state: RenameState): Either[WACCError, LValue] =
            lvalue match {
                case IdentL(name) =>
                    state.lookupVar(name) match {
                        case Some(uniqueName) => Right(IdentL(uniqueName))
                        case None => Left(SemanticError(
                            s"Variable $name not in scope",
                            Position(0, 0)
                        ))
                    }
                case ArrayElemL(array, indices) =>
                    for {
                        newArray <- state.lookupVar(array) match {
                            case Some(uniqueName) => Right(uniqueName)
                            case None => Left(SemanticError(
                                s"Array $array not in scope",
                                Position(0, 0)
                            ))
                        }
                        newIndices <- indices.foldLeft[Either[WACCError, List[Expr]]](Right(Nil)) {
                            case (Right(acc), idx) => renameExpr(idx, state).map(_ :: acc)
                            case (Left(err), _) => Left(err)
                        }.map(_.reverse)
                    } yield ArrayElemL(newArray, newIndices)
                case PairElem(fst, snd) =>
                    renameLValue(snd, state).map(newSnd => PairElem(fst, newSnd))
            }
 
        def renameStmt(stmt: Stmt, state: RenameState): Either[WACCError, Stmt] = 
            stmt match {
                // Simple cases
                case Read(lhs) => renameLValue(lhs, state).map(Read(_))
                case Free(expr) => renameExpr(expr, state).map(Free(_))
                case Return(expr) => renameExpr(expr, state).map(Return(_))
                case Exit(expr) => renameExpr(expr, state).map(Exit(_))
                case Print(expr) => renameExpr(expr, state).map(Print(_))
                case Println(expr) => renameExpr(expr, state).map(Println(_))

                case Block(innerStmt) =>
                    renameStmt(innerStmt, state.createChildScope()).map(Block(_))
 
                case Create(typ, name, rhs) =>
                    for {
                        renamedRhs <- renameRValue(rhs, state)
                        uniqueName <- state.addVar(name)
                    } yield Create(typ, uniqueName, renamedRhs)

                case Assign(lhs, rhs) =>
                    for {
                        newLhs <- renameLValue(lhs, state)
                        newRhs <- renameRValue(rhs, state)
                    } yield Assign(newLhs, newRhs)

                case If(cond, thenStmt, elseStmt) =>
                    for {
                        newCond <- renameExpr(cond, state)
                        newThen <- renameStmt(thenStmt, state.createChildScope())
                        newElse <- renameStmt(elseStmt, state.createChildScope())
                    } yield If(newCond, newThen, newElse)

                case While(cond, body) =>
                    for {
                        newCond <- renameExpr(cond, state)
                        newBody <- renameStmt(body, state.createChildScope())
                    } yield While(newCond, newBody)

                case Sequence(first, second) =>
                    for {
                        newFirst <- renameStmt(first, state)
                        newSecond <- renameStmt(second, state)
                    } yield Sequence(newFirst, newSecond)

                case Skip() => Right(Skip())

                case func: Function => // Handled separately at the top level
                    Right(func)
            }

        def renameRValue(rvalue: RValue, state: RenameState): Either[WACCError, RValue] =
            rvalue match {
                case ExprR(expr) =>
                    renameExpr(expr, state).map(ExprR(_))
                case ArrayLiterR(elems) =>
                    elems.foldLeft[Either[WACCError, List[Expr]]](Right(Nil)) {
                        case (Right(acc), elem) => renameExpr(elem, state).map(_ :: acc)
                        case (Left(err), _) => Left(err)
                    }.map(renamedElems => ArrayLiterR(renamedElems.reverse))
                case NewPairR(fst, snd) =>
                    for {
                        newFst <- renameExpr(fst, state)
                        newSnd <- renameExpr(snd, state)
                    } yield NewPairR(newFst, newSnd)
                case CallR(func, args) =>
                    args.foldLeft[Either[WACCError, List[Expr]]](Right(Nil)) {
                        case (Right(acc), arg) => renameExpr(arg, state).map(_ :: acc)
                        case (Left(err), _) => Left(err)
                    }.map(renamedArgs => CallR(func, renamedArgs.reverse))
                case elem: PairElem =>
                    renameLValue(elem, state).map(_.asInstanceOf[PairElem])
            }

        renameStmt(prog.stmt, RenameState()).map(newStmt => prog.copy(stmt = newStmt))
    }
}