test_that("compare_lcms_fold_change works correctly and handles errors", {
  g1 <- clean_lcms(c(1200, 1300, 1400))
  g2 <- clean_lcms(c(1000, 1100, 1200))
  result1 <- compare_lcms_fold_change(g1, g2)

  expect_equal(result1$mean1, mean(g1$data))
  expect_equal(result1$mean2, mean(g2$data))
  expect_equal(result1$fold_change, mean(g1$data) / mean(g2$data))
  expect_equal(result1$log2_fold_change, log2(result1$fold_change))

  g3 <- clean_lcms(c(1000, 1000))
  g4 <- clean_lcms(c(2000, 2000))
  result2 <- compare_lcms_fold_change(g3, g4, pseudocount = 100)

  expected_fc <- (1000 + 100) / (2000 + 100)
  expect_equal(result2$fold_change, expected_fc)
  expect_equal(result2$log2_fold_change, log2(expected_fc))

  expect_error(compare_lcms_fold_change(c(1, 2, 3), g2))
  expect_error(compare_lcms_fold_change(g1, c(1, 2, 3)))
  expect_error(compare_lcms_fold_change(g1, g2, pseudocount = -1))
})
