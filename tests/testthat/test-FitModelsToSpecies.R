test_that("GLM works", {
  FM <- FitModelsToSpecies(sp="can01", modelfn=FitGLM, classes="l", verbose=FALSE, sim=FALSE,
                           future.seed=TRUE, link="logit", onlySumm = FALSE)
  expect_equal(length(FM), 4)
  expect_equal(names(FM), c("model", "alpha", "coefficients", "confint"))
  expect_equal(FM$alpha, -1.16718536, ignore_attr=TRUE)
  expect_equal(FM$model, c("glm", "lm"), ignore_attr=TRUE)
  expect_equal(FM$coefficients, c(-4.755025781, 0.137740984), ignore_attr=TRUE)

})

test_that("MaxEnt works", {
  FMax <- FitModelsToSpecies(sp="can01", modelfn=FitMaxEnt, classes="l", verbose=FALSE, sim=FALSE,
                           future.seed=TRUE, link="logit", onlySumm = FALSE)
  expect_equal(length(FMax), 4)
  expect_equal(names(FMax), c("model", "alpha", "coefficients", "confint"))
  expect_equal(FMax$alpha, -8.64637853, ignore_attr=TRUE)
  expect_equal(FMax$model, c("maxnet", "lognet", "glmnet"), ignore_attr=TRUE)
  expect_equal(FMax$coefficients, c(-4.4907156, 0.3587205), ignore_attr=TRUE)
})

test_that("RF works", {
  withr::local_seed(42)
  FRF <- FitModelsToSpecies(sp="can01", modelfn=FitRF, classes="l", verbose=FALSE, sim=FALSE,
                             future.seed=TRUE, link="logit", onlySumm = FALSE)
  expect_equal(length(FRF), 4)
  expect_equal(names(FRF), c("model", "alpha", "coefficients", "confint"))
  expect_equal(FRF$alpha, 0.0, ignore_attr=TRUE)
  expect_equal(FRF$model, c("RFpred", "randomForest"), ignore_attr=TRUE)
  expect_equal(FRF$coefficients, c(-4.0935922, 0.0028301), ignore_attr=TRUE)
})

