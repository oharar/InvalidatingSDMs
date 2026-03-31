sim <- SimNewData(species=NULL, sigma=NULL, nsim=2, coefs=c(0,0,-0.1),
                       nData=c(Background = 10, PO = 15, PA = 20))


test_that("names correct", {
  expect_equal(names(sim), c("PO", "PA", "EnvNames", "species", "SimPO", "SimPA"))
})

test_that("PO dims correct", {
  expect_equal(dim(sim$PO), c(10,4))
})
test_that("PA dims correct", {
  expect_equal(dim(sim$PA), c(20,4))
})

test_that("SimPO dims correct", {
  expect_equal(dim(sim$SimPO), c(30,4))
  expect_equal(names(sim$SimPO), c("occ", "x", "y", "Dummy"))
})
test_that("SimPO$occ correct", {
  expect_equal(c(table(sim$SimPO$occ)), c('1'=15,'2'=15))
})

test_that("SimPA dims correct", {
  expect_equal(dim(sim$SimPA), c(20,2))
})
