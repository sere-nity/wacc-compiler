package wacc
// ----- AST Definitions (case classes)

// PROGRAM STRUCTURE
// Program
// Function
// Param , param list??

// EXPRESSIONS
enum Expr { // can abstract the below to other enums
    // Unary Ops

    // Binary Ops

    // Comparison Ops

    // Boolean Ops

    // Array stuff

    // atoms (literals)
    case default 
}

// TYPES 
enum Type {
    case default 

}

enum BaseType {
    case default 
}

// STATEMENTS
enum Stmt {
    case default 
}

enum LValue {
    case default 
}

enum RValue {
    case default 
}

// other random stuff 

// --- Companion Objects for ASTs (extending Parser Bridge)

// self explanatory - mirror the same structure as above 