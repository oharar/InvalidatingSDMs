Data <- GetData("can01")


test_that("GLM works", {
    FM <- FitAModel(Data, modelfn = FitGLM, classes="l", verbose=FALSE, link="logit",
                    valid=FALSE, pred=FALSE, prob = FALSE,
                    savemodels = FALSE)
    expect_equal(length(FM), 4)
    expect_equal(FM$coefficients, c(-4.755025781, 0.137740984), ignore_attr=TRUE)
})

test_that("RF works", {
  withr::local_seed(42)
  FM <- FitAModel(Data, modelfn = FitRF, classes="l", verbose=FALSE, link="logit",
                  valid=FALSE, pred=FALSE, prob = FALSE,
                  savemodels = FALSE)
  expect_equal(length(FM), 4)
  expect_equal(names(FM), c("model", "alpha", "coefficients", "confint"))
  expect_equal(FM$coefficients, c(-4.0935922, 0.0028301), ignore_attr=TRUE)
})
