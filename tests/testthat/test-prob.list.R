# load test data
load("testtrain.RData")

pred <- predict(model_accurate, newx = test_set %>% dplyr::select(where(is.numeric)), proba = TRUE)
prob <- prob_list(pred, titles, labels)

testthat::test_that("prob.list returns a data frame with no incomplete cases", {
  testthat::expect_all_false(purrr::map_lgl(prob, ~ any(is.na(.x))))
})

# Other tests to add:
# nrow(prob) == nrow(test_set)
# Last four columns are: character, character, character, and logical, with logical being last
# prob$title == titles (the argument)
# prob$accurate is the same as prob$prediction == prob$true_label

testthat::test_that("prob.list creates a result with the same rows as the test set", {
  expect_identical(nrow(prob), nrow(test_set))
})

testthat::test_that("prob.list has the correct data types in the last four columns", {
  last_four <- (ncol(prob) - 3):ncol(prob)
  testthat::expect_all_true(c(apply(prob[(ncol(prob) - 3):(ncol(prob) - 1)], MARGIN = 2, FUN = is.character), is.logical(prob[[ncol(prob)]])))
})

testthat::test_that("prob.list uses the correct titles in the `title` column", {
  testthat::expect_identical(prob$title, titles)
})

testthat::test_that("prob.list generated accurate data in the accurate column", {
  testthat::expect_identical(prob$accurate, prob$prediction == prob$true_label)
})
