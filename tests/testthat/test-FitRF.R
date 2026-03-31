dat15 <- GetData("can15")

# dat15 <- GetData("sa12")

test_that("modPO correct", {
  withr::local_seed(42)
  modPO <- FitRF(dat=dat15$PO, EnvNames=dat15$EnvNames, RespName = "occ", PA = FALSE)
  expect_equal(class(modPO), c("RFpred", "randomForest"))
  expect_equal(modPO$confusion, c(9064, 1, 936, 0, 0.09360, 1), ignore_attr=TRUE)
})

