mods <- FitModelsToRegion(region="SWI", remove=c("siteid", "spid", "x", "y", "occ", "group"),
                              modelfn=FitGLM, classes="l", verbose=FALSE, threshold = 3000,
                              link="logit")

test_that("output is right size", {
  expect_equal(length(mods), 3)
  expect_equal(names(mods), c("swi06", "swi13", "swi28"))
  expect_equal(length(mods[[1]]), 4)
  expect_equal(names(mods[[1]]), c("model", "alpha", "coefficients", "confint"))
  expect_equal(mods[[1]]$model, c("glm", "lm"))
})

test_that("output has correct values for swi06", {
  expect_equal(round(mods$swi06$alpha,6), 3.456742, ignore_attr=TRUE)
  expect_equal(round(mods$swi06$coefficients,6), c(0.886761, 0.500686), ignore_attr=TRUE)
  expect_equal(round(c(mods$swi06$confint),6), c(0.841682, 0.465977, 0.932167, 0.535684), ignore_attr=TRUE)
  })

# expect_snapshot(mods)


test_that("Works with random forest and saving files", {
  withr::local_tempdir(tmpdir="../data/tmp")
  mods <- FitModelsToRegion(region="SWI", remove=c("siteid", "spid", "x", "y", "occ", "group"),
                            modelfn=FitRF, classes="l", verbose=FALSE, threshold = 3000,
                            link="logit", save=TRUE, path="../")
  expect_equal(length(mods), 3)
  expect_equal(names(mods), c("swi06", "swi13", "swi28"))
  expect_equal(length(mods[[1]]), 4)
  expect_equal(names(mods[[1]]), c("model", "alpha", "coefficients", "confint"))
  expect_all_true(file.exists(paste0("../data/tmp/RFpredswi06.rda")))
})
