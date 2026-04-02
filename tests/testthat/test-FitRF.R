dat15 <- GetData("can15")

withr::local_seed(42)
modPO <- FitRF(dat=dat15$PO, EnvNames=dat15$EnvNames, RespName = "occ", PA = FALSE)

test_that("modPO correct", {
  expect_equal(class(modPO), c("RFpred", "randomForest"))
  expect_equal(modPO$confusion, c(9840, 327, 160, 394, 0.01600000, 0.453536755), ignore_attr=TRUE)
})

test_that("predict.RFpred works", {
  withr::local_seed(43)
  predPO <- predict(modPO)
  expect_equal(length(predPO), 10721)
  expect_equal(sum(predPO), 738.181478, ignore_attr=TRUE)
})
