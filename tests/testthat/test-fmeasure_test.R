load(file = "testtrain.RData")

fm_test <- fmeasure_test_LiblineaR(
  model_accurate,
  model_accurate,
  test_set %>%
    dplyr::select(where(is.numeric)),
  titles = titles,
  labels = labels)


prob1 <- prob_LiblineaR(model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles, labels)
prob2 <- prob_LiblineaR(model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles, labels)

fm_test_prob <- fmeasure_test_prob(prob1, prob2)
# To test:
# all(map_lgl(fm_test, ~ is.double(.x)))
# length(c(fm_test$obj1_f, fm_test$obj2_f, fm_test$effect_size, fm_test$pvalue)) == 4
# length(fm_test$bootstrap > 1)

testthat::test_that("feature_test.LiblineaR returns a list of doubles", {
  testthat::expect_all_true(purrr::map_lgl(fm_test, ~ is.double(.x)))
  testthat::expect_all_true(purrr::map_lgl(fm_test_prob, ~ is.double(.x)))
})

testthat::test_that("feature_test.LiblineaR has one value for each of the first four objects in its return value",{
  expect_length(c(fm_test$obj1_f, fm_test$obj2_f, fm_test$effectsize, fm_test$pvalue), 4)
  expect_length(c(fm_test_prob$obj1_f, fm_test_prob$obj2_f, fm_test_prob$effectsize, fm_test_prob$pvalue), 4)
})

testthat::test_that("feature_test.LiblineaR successfully boostrapped multiple values", {
  testthat::expect_gt(length(fm_test$bootstrap), expected = 1)
  testthat::expect_gt(length(fm_test_prob$bootstrap), expected = 1)
})
