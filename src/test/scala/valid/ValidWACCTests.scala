package wacc.valid

import wacc.WACCTestHelper

class ValidTests extends WACCTestHelper {
  processWACCFiles(
    "src/test/scala/valid",
    "valid/",
    "accept valid program",
    0,
    "valid"
  )
} 