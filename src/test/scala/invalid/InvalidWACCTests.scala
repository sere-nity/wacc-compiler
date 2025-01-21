package wacc.invalid

import wacc.WACCTestHelper

class SemanticTests extends WACCTestHelper {
  processWACCFiles(
    "src/test/scala/invalid/semanticErr",
    "semanticErr/",
    "reject program with semantic error",
    200,
    "semantic"
  )
}

class SyntaxTests extends WACCTestHelper {
  processWACCFiles(
    "src/test/scala/invalid/syntaxErr",
    "syntaxErr/",
    "reject program with syntax error",
    100,
    "syntax"
  )
} 