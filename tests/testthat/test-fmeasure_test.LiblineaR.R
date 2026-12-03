load(file = "testtrain.RData")

test_that("fmeasure_test.LiblineaR gets the same results whether the training data is passed to only one or both data variables", {
  testthat::expect_equal(fmeasure_test.LiblineaR(model_accurate, model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles = titles, labels = labels), fmeasure_test.LiblineaR(model_accurate, model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles = titles, labels = labels))
})

test_that("fmeasure_test.LiblineaR gets same results as fmeasure_test.prob", {
	prob1 <- prob(model, test_set %>% dplyr::select(where(is.numeric)), titles, labels)
	prob2 <- prob(model, test_set %>% dplyr::select(where(is.numeric)), titles, labels)
	testthat::expect_equal(fmeasure_test.LiblineaR(model_accurate, model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles = titles, labels = labels), fmeasure_test.prob(prob1, prob2))
})

# To test:
# all(map_lgl(fm_test, ~ is.double(.x)))
# length(c(fm_test$obj1_f, fm_test$obj2_f, fm_test$effect_size, fm_test$pvalue)) == 4
# length(fm_test$bootstrap > 1)
