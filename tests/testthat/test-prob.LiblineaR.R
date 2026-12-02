load("testtrain.RData")

test_that("prob.list and prob.LiblineaR get the same result", {
  pred <- predict(model_accurate, newx = test_set %>% dplyr::select(where(is.numeric)), proba = TRUE)
  prob <- prob.list(pred, titles, labels)
  expect_equal(prob, prob.LiblineaR(model_accurate, test_set %>% dplyr::select(where(is.numeric)), titles, labels))
})
