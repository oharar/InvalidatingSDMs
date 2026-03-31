N <- 10
Testdat <- data.frame(occ = rep(c(0,1), times=N),
                      X = seq(1:N))

# dat15 <- GetData("sa12")

test_that("modPO correct", {
  modPO <- FitGLM(dat=Testdat, EnvNames="X", RespName = "occ", PA = TRUE, classes = "l",
                  link = "logit")
  expect_equal(class(modPO), c("glm", "lm"))
  expect_equal(round(coef(modPO),6), c(`(Intercept)` = -0.678977, X = 0.12345))
})

test_that("modPO quadratic correct", {
  modPOq <- FitGLM(dat=Testdat, EnvNames="X", RespName = "occ", PA = TRUE, classes = "lq",
                  link = "logit")
  expect_equal(class(modPOq), c("glm", "lm"))
  expect_equal(coef(modPOq), c(`(Intercept)` = -0.678977308728397, X = 0.123450419768799,
                                        `I(X^2)` = -6.99286718498651e-18))
})
