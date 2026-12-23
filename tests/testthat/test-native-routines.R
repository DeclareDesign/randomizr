test_that("compiled routines are called as objects, not by name", {
  # CRAN asks for forceSymbols = TRUE
  expect_s3_class(randomizr_vsample, "NativeSymbolInfo")
  expect_error(.Call("randomizr_vsample", matrix(1), PACKAGE = "randomizr"), "not available for .Call()", fixed = TRUE)
})
