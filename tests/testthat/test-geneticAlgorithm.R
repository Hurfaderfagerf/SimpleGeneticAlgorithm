test_that("func1", {
  func1 <- function(theta1, theta2) { (theta1 - 1)^2 + (theta2 - 2)^2 }

  expect_equal(geneticAlgorithm(objective = func1,0,3,), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "uniform"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "guassian"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "adaptive"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)

  expect_error(geneticAlgorithm(func1,"a"))
  expect_error(geneticAlgorithm(func1,0,"a"))
  expect_error(geneticAlgorithm(func1,0,3,"a"))
  expect_error(geneticAlgorithm(func1,0,3,-1,-1))
})

test_that("bad func", {
  func2 <- function() {2}
  expect_error(geneticAlgorithm(func2))
  func3 <- "a"

  expect_error(geneticAlgorithm(func3))

})
