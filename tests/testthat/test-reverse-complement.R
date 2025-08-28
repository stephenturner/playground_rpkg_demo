test_that("reverse_complement basic cases", {
  expect_equal(reverse_complement("ACGT"), "ACGT")
  expect_equal(reverse_complement("AAAACCCGGT"), "ACCGGGTTTT")
})

test_that("reverse_complement handles case-insensitivity and vector input", {
  expect_equal(reverse_complement("atcg"), "CGAT")
  expect_equal(reverse_complement(c("AT", "cg")), c("AT", "CG"))
})

test_that("reverse_complement validates input and handles empties", {
  expect_error(reverse_complement("ABCD"), "Invalid DNA character")
  expect_equal(reverse_complement(""), "")
  expect_equal(reverse_complement(character(0)), character(0))
  expect_equal(reverse_complement(NA_character_), NA_character_)
})

