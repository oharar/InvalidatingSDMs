N <- 500
 dat15 <- GetData("can15")
 PO <- dat15$PO[1:N,]
 PO$occ <- rep(c(0,1), times=N/2)

 test_that("modPO correct", {
   modPO <- FitMaxEnt(dat=PO, EnvNames=dat15$EnvNames, RespName = "occ", PA = FALSE, classes = "l",
                      link = "logit")
   expect_equal(class(modPO), c("maxnet", "lognet", "glmnet"))
   expect_equal(round(modPO$betas,6), c(alt = -0.112444, asp2 = -0.008179,
                                        ontprec = 0.166801, ontprec4 = -0.142711,
                                        ontprecsd = 0.20458, ontslp = 0.022249,
                                        onttempsd = -0.108915,watdist = 0.050575,
                                        `categorical(ontveg):2` = -0.14298,
                                        `categorical(ontveg):3` = 0.033198,
                                        `categorical(ontveg):5` = -0.161212))
 })


 test_that("All classes correct", {
   modPO.a <- FitMaxEnt(dat=PO, EnvNames=dat15$EnvNames[1:2], RespName = "occ",
                        PA = FALSE, classes = "lqpth", link = "logit")
   expect_equal(class(modPO.a), c("maxnet", "lognet", "glmnet"))
   expect_equal(round(modPO.a$betas,6), c(alt = -0.064447, asp2 = -0.018931,
                                        `I(alt^2)` = 0.031778, `I(asp2^2)` = -0.117887,
                                        `hinge(alt):1.75872842789492:1.97834270750826` = -0.822532,
                                        `hinge(alt):-1.60869052617634:-1.24266672682077` = -0.044694,
                                        `hinge(asp2):-1.43417049738656:-1.32630418948` = -0.132299,
                                        `alt:asp2` = -0.001218))
 })



