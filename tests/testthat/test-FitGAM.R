N <- 500
dat15 <- GetData("can15")
PO <- dat15$PO[1:N,]
PO$occ <- rep(c(0,1), times=N/2)

test_that("modPO correct", {
  modPO <- FitGAM(dat=dat15$PO, EnvNames=dat15$EnvNames[1:2], RespName = "occ", PA = FALSE,
                  link = "logit")
  expect_equal(class(modPO), c("gam", "glm", "lm"))
  expect_equal(round(coef(modPO),6), c(`(Intercept)` = 1.504615, `s(alt).1` = 7.680878, `s(alt).2` = 14.781453,
                                       `s(alt).3` = -0.534383, `s(alt).4` = 10.181073, `s(alt).5` = -0.193921,
                                       `s(alt).6` = -7.949428, `s(alt).7` = 1.185817, `s(alt).8` = 28.375815,
                                       `s(alt).9` = 17.671772, `s(asp2).1` = 0.044352, `s(asp2).2` = -0.417545,
                                       `s(asp2).3` = -0.029973, `s(asp2).4` = -0.013018, `s(asp2).5` = 0.029413,
                                       `s(asp2).6` = 0.111001, `s(asp2).7` = 0.031211, `s(asp2).8` = -0.421719,
                                       `s(asp2).9` = -0.192567))
})

