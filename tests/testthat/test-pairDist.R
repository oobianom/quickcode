test_that("pairDist rejects roundit values below 0 or above 6", {
  data <- matrix(
    c(1, 5, NA, 4, 5, 6),
    ncol = 3,
    byrow = TRUE
  )

  expect_error(
    pairDist(data, roundit = -1),
    "The roundit argument cannot be a value larger than 6 or smaller than 0"
  )
  expect_error(
    pairDist(data, roundit = 7),
    "The roundit argument cannot be a value larger than 6 or smaller than 0"
  )
})

test_that("pairDist accepts boundary roundit values 0 and 6", {
  data <- matrix(
    c(1, 5, NA, 4, 5, 6),
    ncol = 3,
    byrow = TRUE
  )

  res0 <- pairDist(data, roundit = 0)
  expect_equal(res0, data.frame(pdist = c(2, 2), isNA = c(TRUE, FALSE)))

  res6 <- pairDist(data, roundit = 6)
  expect_equal(res6, data.frame(pdist = c(1.5, 1.5), isNA = c(TRUE, FALSE)))
})
