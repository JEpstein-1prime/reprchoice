test_that("multiplication works", {
  expect_equal(2 * 2, 4)
})

test_that("entropy_b works for uniform binary distribution", {
  expect_equal(entropy_b(c(0.5, 0.5), b = 2), 1)
})

test_that("neff works for uniform binary distribution", {
  expect_equal(neff(c(0.5, 0.5), b = 2), 2)
})

test_that("entropy_b ignores zero-probability entries", {
  expect_equal(entropy_b(c(1, 0, 0), b = 2), 0)
})
