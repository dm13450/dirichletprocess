context("Dirichlet Process Likelihood")

num_test_points = 10
data_test = rnorm(num_test_points)
priorParameters_test = matrix(c(1,1,1,1), ncol=4)

normal_object_test = MixingDistribution("normal", priorParameters_test, "conjugate")
dpobj = DirichletProcessCreate(data_test, normal_object_test)
dpobj = Initialise(dpobj)

test_that("Likelihood Function Test", {

  Likelihood_function_test = LikelihoodFunction(dpobj)

  expect_is(Likelihood_function_test, "function")

})

test_that("Likelihood Values Test", {
  set.seed(1406)
  n  <- 100
  y <- rt(n, 3) + 2

  g0Priors <- c(0, 1, 1, 1)
  alphaPriors <- c(2, 4)

  mdobj <- GaussianMixtureCreate(g0Priors)
  dpobj <- DirichletProcessCreate(y, mdobj, alphaPriors)
  dpobj <- Initialise(dpobj)
  dpobj <- Fit(dpobj, 1000)
  likelihoodVals <- LikelihoodDP(dpobj)

  expect_length(likelihoodVals, n)

})

test_that("Multivariate Likelihood Values Test", {
  test_data <- mvtnorm::rmvnorm(10, c(0,0), diag(2))
  priorParameters <- list(mu0=c(0,0), Lambda=diag(2), kappa0=1, nu=2)
  mdobj <- MvnormalCreate(priorParameters)

  dpobj <- DirichletProcessCreate(test_data, mdobj)
  dpobj <- Initialise(dpobj)
  dpobj <- Fit(dpobj, 10, FALSE, FALSE)
  likelihoodVals <- LikelihoodDP(dpobj)

  expect_length(likelihoodVals, 10)

})

test_that("LikelihoodDP matches weighted cluster likelihood across data points", {
  mdobj <- GaussianMixtureCreate(c(0, 1, 1, 1))
  y <- c(-5, -4.5, 0, 5, 5.5)
  dpobj <- DirichletProcessCreate(y, mdobj)
  dpobj$numberClusters <- 3
  dpobj$pointsPerCluster <- c(2, 1, 2)
  dpobj$clusterLabels <- c(1, 1, 2, 3, 3)
  dpobj$clusterParameters <- list(
    array(c(-5, 0, 5), dim = c(1, 1, 3)),
    array(c(0.5, 1.0, 2.0), dim = c(1, 1, 3))
  )

  weights <- dpobj$pointsPerCluster / dpobj$n
  expected <- vapply(
    seq_len(dpobj$n),
    function(i) {
      sum(weights * c(
        dnorm(y[i], -5, 0.5),
        dnorm(y[i], 0, 1.0),
        dnorm(y[i], 5, 2.0)
      ))
    },
    numeric(1)
  )

  likelihoodVals <- LikelihoodDP(dpobj)

  expect_equal(dim(likelihoodVals), c(dpobj$n, 1))
  expect_equal(as.numeric(likelihoodVals), expected)
  expect_equal(
    as.numeric(likelihoodVals),
    as.numeric(LikelihoodFunction(dpobj)(dpobj$data))
  )
})

test_that("LikelihoodDP handles multivariate multi-cluster objects accurately", {
  priorParameters <- list(mu0 = c(0, 0), Lambda = diag(2), kappa0 = 1, nu = 2)
  mdobj <- MvnormalCreate(priorParameters)
  test_data <- matrix(c(-3, -3, 3, 3, 0, 1), ncol = 2, byrow = TRUE)
  dpobj <- DirichletProcessCreate(test_data, mdobj)
  dpobj$numberClusters <- 2
  dpobj$pointsPerCluster <- c(2, 1)
  dpobj$clusterLabels <- c(1, 1, 2)

  mu <- array(c(-3, -3, 3, 3), dim = c(1, 2, 2))
  sig <- array(c(diag(2), 2 * diag(2)), dim = c(2, 2, 2))
  dpobj$clusterParameters <- list(mu, sig)

  weights <- dpobj$pointsPerCluster / dpobj$n
  expected <- vapply(
    seq_len(dpobj$n),
    function(i) {
      sum(weights * c(
        mvtnorm::dmvnorm(test_data[i, , drop = FALSE], mu[, , 1], sig[, , 1]),
        mvtnorm::dmvnorm(test_data[i, , drop = FALSE], mu[, , 2], sig[, , 2])
      ))
    },
    numeric(1)
  )

  likelihoodVals <- LikelihoodDP(dpobj)

  expect_equal(dim(likelihoodVals), c(dpobj$n, 1))
  expect_equal(as.numeric(likelihoodVals), expected)
  expect_equal(
    as.numeric(likelihoodVals),
    as.numeric(LikelihoodFunction(dpobj)(dpobj$data))
  )
})

test_that("LikelihoodDP handles single-cluster and single-point edge cases", {
  mdobj <- GaussianMixtureCreate(c(0, 1, 1, 1))

  dp_one_cluster <- DirichletProcessCreate(c(-1, 0, 2), mdobj)
  dp_one_cluster$numberClusters <- 1
  dp_one_cluster$pointsPerCluster <- 3
  dp_one_cluster$clusterLabels <- c(1, 1, 1)
  dp_one_cluster$clusterParameters <- list(
    array(0.5, dim = c(1, 1, 1)),
    array(1.5, dim = c(1, 1, 1))
  )

  lik_one_cluster <- LikelihoodDP(dp_one_cluster)
  expect_equal(dim(lik_one_cluster), c(3, 1))
  expect_equal(as.numeric(lik_one_cluster), dnorm(c(-1, 0, 2), 0.5, 1.5))

  dp_one_point <- DirichletProcessCreate(1.25, mdobj)
  dp_one_point$numberClusters <- 2
  dp_one_point$pointsPerCluster <- c(0.4, 0.6)
  dp_one_point$clusterLabels <- 1
  dp_one_point$clusterParameters <- list(
    array(c(0, 2), dim = c(1, 1, 2)),
    array(c(1, 0.5), dim = c(1, 1, 2))
  )

  lik_one_point <- LikelihoodDP(dp_one_point)
  expect_equal(dim(lik_one_point), c(1, 1))
  expect_equal(
    as.numeric(lik_one_point),
    0.4 * dnorm(1.25, 0, 1) + 0.6 * dnorm(1.25, 2, 0.5)
  )
})






