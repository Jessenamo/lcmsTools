test_that("clean_lcms works correctly and handles errors", {
  x1 <- c(NA, 0, 500, 1000, 1500, Inf)
  obj1 <- clean_lcms(x1)
  expect_s3_class(obj1, "LCMSData")
  expect_equal(attr(obj1, "min_intensity"), 1000)
  expect_equal(attr(obj1, "remove_nonpositive"), TRUE)

  x2 <- c(NA, -10, 0, 500, 1000, 2000, Inf)
  obj2 <- clean_lcms(x2)
  expect_equal(obj2$data, c(1000, 2000))
  expect_equal(obj2$n_kept, 2)
  expect_equal(obj2$mean, 1500)

  x3 <- c(-10, 0, 50, 100)
  obj3 <- clean_lcms(x3, min_intensity = 0, remove_nonpositive = FALSE)
  expect_equal(obj3$data, c(0, 50, 100))
  expect_equal(obj3$n_kept, 3)
  expect_equal(obj3$mean, mean(c(0, 50, 100)))

  expect_error(clean_lcms(c("a", "b", "c")))
  expect_error(clean_lcms(c(NA, Inf, -1, 0, 500), min_intensity = 1000))
})
