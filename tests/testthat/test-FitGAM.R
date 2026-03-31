N <- 500
dat15 <- GetData("can15")
PO <- dat15$PO[1:N,]
PO$occ <- rep(c(0,1), times=N/2)

test_that("modPO correct", {
  modPO <- FitGAM(dat=dat15$PO, EnvNames=dat15$EnvNames[1:2], RespName = "occ", PA = FALSE,
                  link = "logit")
  expect_equal(class(modPO), c("gam", "glm", "lm"))
  expect_equal(round(coef(modPO),6), c(`(Intercept)` = -3.073264, `s(alt).1` = 7.973852, `s(alt).2` = 11.760464,
                                       `s(alt).3` = 0.167366, `s(alt).4` = 8.053079, `s(alt).5` = -0.520587,
                                       `s(alt).6` = -6.167774, `s(alt).7` = 1.589793, `s(alt).8` = 22.227895,
                                       `s(alt).9` = 17.152817, `s(asp2).1` = -0.05188, `s(asp2).2` = -0.123316,
                                       `s(asp2).3` = -0.017903, `s(asp2).4` = 0.078962, `s(asp2).5` = -0.010019,
                                       `s(asp2).6` = 0.090092, `s(asp2).7` = 0.019597, `s(asp2).8` = -0.388215,
                                       `s(asp2).9` = -0.345896))
})

