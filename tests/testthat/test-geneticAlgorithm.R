test_that("func1", {
  func1 <- function(theta1, theta2) { (theta1 - 1)^2 + (theta2 - 2)^2 }
  #see if function actually works
  expect_equal(geneticAlgorithm(objective = func1,0,3,), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "uniform"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "gaussian"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func1,0,3,mutation = "adaptive"), matrix(c(1,2,0),nrow = 1, ncol = 3), tolerance = 1e-1)

  #particular edge case with multiple parameters but only one matters
  func2 <- function(a,b,c,d,e) {a}

  expect_equal(geneticAlgorithm(objective = func2,0,3,)[,6], 0, tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func2,0,3,mutation = "uniform")[,6],0 , tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func2,0,3,mutation = "gaussian")[,6], 0, tolerance = 1e-1)
  expect_equal(geneticAlgorithm(objective = func2,0,3,mutation = "adaptive")[,6], 0, tolerance = 1e-1)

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
