# load test data
load("./tests/testthat/testtrain.RData")

test_that("prob.list returns a data frame with no incomplete cases", {
  pred <- predict(model_accurate, newx = test_set %>% dplyr::select(where(is.numeric)), proba = TRUE)
  prob <- prob.list(pred, titles, labels)
  testthat::expect_all_true(map_lgl(prob, ~ any(is.na(.x))))
})

# Other tests to add:
# nrow(prob) == nrow(test_set)
# Last four columns are: character, character, character, and logical, with logical being last
# prob$title == titles (the argument)
# prob$accurate is the same as prob$prediction == prob$true_label
