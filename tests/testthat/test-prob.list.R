# load test data
load("./tests/testthat/testtrain.RData")

test_that("prob.list returns a data frame with no incomplete cases", {
  pred <- predict(model_accurate, newx = test_set %>% dplyr::select(where(is.numeric)), proba = TRUE)
  prob <- prob.list(pred, titles, labels)

})
