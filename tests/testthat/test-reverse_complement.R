test_that("reverse_complement works with basic sequences", {
  expect_equal(reverse_complement("A"), "T")
  expect_equal(reverse_complement("T"), "A")
  expect_equal(reverse_complement("G"), "C")
  expect_equal(reverse_complement("C"), "G")
  expect_equal(reverse_complement("ATCG"), "CGAT")
  expect_equal(reverse_complement("AAATTTGGGCCC"), "GGGCCCAAATTT")
})

test_that("reverse_complement handles case insensitivity", {
  expect_equal(reverse_complement("atcg"), "CGAT")
  expect_equal(reverse_complement("AtCg"), "CGAT")
  expect_equal(reverse_complement("ATCG"), "CGAT")
})

test_that("reverse_complement handles edge cases", {
  expect_equal(reverse_complement(""), "")
  expect_equal(reverse_complement("AAAA"), "TTTT")
  expect_equal(reverse_complement("TTTT"), "AAAA")
  expect_equal(reverse_complement("GGGG"), "CCCC")
  expect_equal(reverse_complement("CCCC"), "GGGG")
})

test_that("reverse_complement validates input", {
  expect_error(reverse_complement(123), "Input must be a single character string")
  expect_error(reverse_complement(c("A", "T")), "Input must be a single character string")
  expect_error(reverse_complement(NULL), "Input must be a single character string")
  expect_error(reverse_complement(NA), "Input must be a single character string")
})

test_that("reverse_complement rejects invalid DNA characters", {
  expect_error(reverse_complement("ATCGX"), "DNA sequence contains invalid characters")
  expect_error(reverse_complement("ATCG123"), "DNA sequence contains invalid characters")
  expect_error(reverse_complement("ATCG "), "DNA sequence contains invalid characters")
  expect_error(reverse_complement("ATCG-"), "DNA sequence contains invalid characters")
})

test_that("reverse_complement works with longer sequences", {
  # Test with a longer, more complex sequence
  seq1 <- "ATCGATCGATCGATCG"
  expected1 <- "CGATCGATCGATCGAT"
  expect_equal(reverse_complement(seq1), expected1)
  
  # Test palindromic sequence (should be its own reverse complement)
  palindrome <- "AATTCCGGAATT"
  expect_equal(reverse_complement(palindrome), "AATTCCGGAATT")
})

test_that("reverse_complement is its own inverse", {
  # Applying reverse complement twice should return original sequence
  original <- "ATCGATCGATCG"
  expect_equal(reverse_complement(reverse_complement(original)), original)
  
  # Test with various sequences
  sequences <- c("A", "AT", "ATCG", "AAATTTGGGCCC", "ATCGATCGATCGATCG")
  for (seq in sequences) {
    expect_equal(reverse_complement(reverse_complement(seq)), seq)
  }
})