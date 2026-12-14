# Utility functions for R programming --------------------------

# add the C++ compiled functions NOTE, NOW HANDLED BY PACKAGE

## Debugging ------------------------------------

# Like setting `options(warn = 2)`, this turns warnings into errors, but only
# for the expression given. It also opens recover() on the call stack.
inspect <- function(expr, conditions = c("message", "warning", "error")) {
  rec <- function(cnd) {
    recover()
    stop(cnd$message)
  }

  withCallingHandlers(
    message = if ("message" %in% conditions) rec else function(cnd) message(cnd),
    warning = if ("warning" %in% conditions) rec else function(cnd) warning(cnd),
    error = if ("error" %in% conditions) rec else function(cnd) stop(cnd),
    expr
  )
}

## Matrices ---------------------------------------

# TODO NEEDS TEST, make sure results are all valid row numbers (seq_along(dim(matrix)[[1]]))
# Another test: make sure indexing the minimum (1) and maximum (nrow(matrix)) index works.


#' indices_to_row
#'
#' Get row number of a matrix from the index in the underlying vector.
#'
#' @param indices An integer vector with indices to a matrix
#' @param matrix The matrix the indices correspond to.
#'
#' @returns Numeric vector of row numbers.
#' @export
#'
#' @examples
indices_to_row <- function(indices, matrix) {
  stopifnot(is.numeric(indices) && is.matrix(matrix))
  stopifnot("One or more indices out of range"=all(indices <= length(matrix)))
  # getting the row number this way is slightly faster than nrow()
  row_nums <- indices %% dim(matrix)[[1]]
  # Not ready yet! 0 should be replaced with the highest row number
  row_nums[which(row_nums == 0)] <- dim(matrix)[[1]]
  row_nums
}


## Dissimilarity Matrices -------------------------------

# Functions for making fake dissimilarity matrices with certain specifications. The first step is various helper functions for creating matrices of the right type:

#' diag_dist
#'
#' Internal function. Used to generate a base dissimilarity matrix where all have the value of 1. Is content with the default `as.dist()` behavior, as the diagonals, upper section, etc. can be added later by modifying its attributes.
#'
#'
#' @param nrow Number of rows in the matrix.
#' @param names Names given to the rows and columns; is `letters[1:nrow]` by default
#' @param similarity If true, flips the matrix to a similarity instead of dissimilarity matrix
#'
#' @export
#' @return Object of class "dist"
diag_dist <- function(nrow, names = letters[1:nrow], similarity = FALSE) {
  try_fetch(
    error = function(cnd) abort("Nrow must be above 0", parent = cnd),
    expr = mat <- diag(1, nrow)
  )
  colnames(mat) <- names
  rownames(mat) <- names
  if (similarity) {
    return(as.dist(mat))
  }
  as.dist(abs(mat - 1))
}


#' lower_size
#'
#' Returns the number of dissimilarities in a dissimilarity matrix when given a matrix of dissimilarities. It calculates the number of cells excluding the upper part and the diagonal.
#'
#' @param m A numeric matrix
#'
#' @return An integer
#' @export
lower_size <- function(m) {
  stopifnot("Dissimilarity matrix must have same number of columns and rows" = nrow(m) == ncol(m))
  stopifnot("Matrix must have length > 0" = length(m) > 0)
  ((nrow(m)**2) - nrow(m)) / 2
}

# TODO: Test that it can work when passed a matrix and a dist object, that it will give the correct error when passed an invalid object, such as a regular numeric vector.
#' clear_upper_diag
#'
#' Fills the upper part of a distance matrix with zeroes (must be converted to matrix)
#'
#' @param m A numeric matrix, usually converted from distance matrix
#'
#' @return A numeric matrix
#' @export
clear_upper_diag <- function(m) {
  stopifnot("Matrix must be square"=nrow(m) == ncol(m))
  if ('dist' %in% class(m))
	  m <- as.matrix(m)
  else if ("matrix" %notin% class(m))
	  abort("Object is of class {class(m)}, must be of class 'matrix' or 'dist'")

  # go through each row
  for (row in seq(nrow(m))) {
	  for (column in seq(ncol(m))) {
		  if (column > row)
			  m[row,column] <- 0
	  }
  }
  m
}

vector_to_dist <- function(x, names = letters[1:num_rows_from_lower(x)]) {}


#' num_rows_from_lower
#'
#' @param x Deprecated in favor of a C++ implementation. Output of `lower_size()` function, or just the number of cells in a dist object.
#'
#' @return Number of original rows
#' @export
num_rows_from_lower_r <- function(x) {
  b <- 0
  i <- 1
  while (x != b) {
    b <- b + i
    i <- i + 1

    if (b > x) {
      stop("Could not converge on a value")
    }
  }
  i
}

# tests whether the dist is the same as the matrix it came from
test_dist_equality <- function(mat, dist) {}

# Regression

confusion_matrix <- function(x) {}

#' prob_LiblineaR
#'
#' Interface for passing LiblineaR predictions on to the 'prob' function to generate a report
#'
#' @param model A LiblineaR model
#' @param test_data The training data set
#' @param titles The titles (citation, used only for labeling). This is not the classification labels.
#' @param labels The correct classes for evaluating the model.
#'
#' @return Object of class 'prob'
#' @export
prob_LiblineaR <- function(model, test_data, titles, labels) {
  # may remove in the future:
  if (missing(labels)) {
    abort("New version requires both titles and labels; if this is the Corpus Caesarianum project, please pass `classifier_name_lookup[vectorized_title_segment(titles)]` to the 'labels' argument")
  }
  pred <- predict(model, test_data, proba = TRUE)

  prob_list(pred, titles, labels)
}

#' prob_list
#'
#' From the results of `LiblineaR::predict.LiblineaR()`, get a table summarizing the accuracy and the predicted labels alongside the true labels
#'
#' @param predictions Output of `LiblineaR::predict.LiblineaR()`
#' @param titles A character vector of titles, which should be equal in length to the predictions. NOTE: vectorized_title_segment() is no longer used in this function, and must be called on this argument before passing it here.
#' @param labels A character vector of true labels to test accuracy agains, which should be equal in length to the predictions.
#'
#' @return An object of class "prob"
#' @export
prob_list <- function(predictions, titles, labels) {
  stopifnot("`titles` is the wrong length; must match rows in predictions" = nrow(predictions) == length(titles))
  if (missing(labels)) {
    abort("New version requires both titles and labels; if this is the Corpus Caesarianum project, please pass `classifier_name_lookup[vectorized_title_segment(titles)]` to the 'labels' argument")
  }
  prob <- predictions$probabilities %>%
    tibble::as_tibble() %>%
    dplyr::mutate(title = titles)

  predicted_labels <- predictions$probabilities %>%
    tibble::as_tibble() %>%
    dplyr::select(dplyr::where(is.numeric)) %>%
    tidyr::pivot_longer(dplyr::everything(), names_to = "label") %>%
    dplyr::mutate(
      i = rep(
        1:(dplyr::n() / length(unique(label))),
        each = length(unique(label))
      )
    ) %>%
    dplyr::group_by(i) %>%
    dplyr::filter(value == max(value)) %>%
    dplyr::ungroup()

  prob$prediction <- predicted_labels$label
  prob$true_label <- labels
  prob <- dplyr::mutate(prob %>% dplyr::rowwise(), accurate = prediction == true_label) %>% dplyr::ungroup()
  # mutate(prediction = colnames(data)[prediction_i])

  structure(prob, class = c("prob", class(prob)))
}

#' report_prob
#'
#' Prints a report of the accuracy of a 'prob' object
#'
#' @param x An object of class 'prob'
#'
#' @return NULL
#' @export
report_prob <- function(x) {
  stopifnot("'x' must be a prob object from the `prob()` function" = "prob" %in% class(x))
  cat("Accuracy: ", sum(x$accurate) / nrow(x), "\n")
  for (name in unique(x$true_label)) {
    author <- name
    cat(glue::glue("Accuracy when true author is {author}: "), sum(x$accurate[x$true_label == author]) / nrow(x[x$true_label == author, ]), "\n")
  }
}


#' calculate_precision
#'
#' @param x Object of class "prob"
#' @param average_type Character, currently must be "macro". In the future, giving "micro" will allow computing micro-average instead of default macro-average.
#'
#' @returns A double giving the precision of the model described by 'x'
#' @export
#'
#' @examples
calculate_precision <- function(x, average_type = "macro") {
  stopifnot("Object must be class 'prob'" = "prob" %in% class(x))

  precision <- function(prob_obj) {
    true_positives <- nrow(prob_obj[prob_obj$accurate, ])
    true_pos_false_pos <- nrow(prob_obj)

    true_positives / true_pos_false_pos
  }
  if (average_type == "macro") {
    # Precision = true_positives / (true_positives + false_positives)
    true_labels <- unique(x$true_label)
    precisions <- vector("double", length(true_labels))
    for (i in seq_along(true_labels)) {
      precisions[i] <- precision(x %>% dplyr::filter(prediction == true_labels[i]))
    }
  } else {
    stop("Unsupported type given to 'average_type'")
  }
  logger::log_debug(glue::glue("Precision is {mean(precisions)}"))
  mean(precisions)
}

#' calculate_recall
#'
#' Given a 'prob' object, calculate the model's recall
#'
#' @param x Object of class 'prob'
#' @param average_type Character, currently must be "macro". In the future, giving "micro" will allow computing micro-average instead of default macro-average.
#'
#' @returns A double giving the recall of the model described by 'x'
#' @export
#'
#' @examples
calculate_recall <- function(x, average_type = "macro") {
  stopifnot("Object 'x' must be class 'prob'" = "prob" %in% class(x))

  recall <- function(prob_obj) {
    true_positives <- nrow(prob_obj[prob_obj$accurate, ])
    # since we only pass ones with the correct true label,
    #  we don't have to do any other filtering
    false_and_true_positives <- nrow(prob_obj)
    true_positives / false_and_true_positives
  }

  if (average_type == "macro") {
    true_labels <- unique(x$true_label)
    recalls <- vector("double", length(true_labels))
    for (i in seq_along(true_labels)) {
      recalls[i] <- recall(x %>% dplyr::filter(true_label == true_labels[i]))
    }
  } else {
    stop("Unsupported type given to 'average_type'")
  }
  logger::log_debug(glue::glue("Recall is {mean(recalls)}"))
  mean(recalls)
}

#' fmeasure_prob
#'
#' Generates F-measure score from 'prob' summary object
#'
#' @param x An object of class 'prob'
#' @param beta Constant used to tune preference for precision or recall
#'
#' @returns A double giving the F-measure for the object in 'x'
#' @export
#'
#' @examples
fmeasure_prob <- function(x, beta = 1) {
  pr <- calculate_precision(x)
  re <- calculate_recall(x)
  ((beta + 1) * pr * re) / ((beta**2) * pr + re)
}

#' fmeasure_LiblineaR
#'
#' Given a LiblineaR model, the test data set, and the titles (citation, not author labels), generate an F-measure.
#'
#'
#' @param x LiblineaR model
#' @param test_data Test data set
#' @param titles A vector of titles which should be equal to `nrow(test_data)`
#' @param labels A character vector of the correct classification for each observation.
#' @param beta Beta parameter for the F-measure, defaults to 0, which ways precision and recall equally
#'
#' @export
#'
#' @return A double giving the F-measure for the object in 'x'
fmeasure_LiblineaR <- function(x, test_data, titles, labels, beta = 1) {
  prob_x <- prob_LiblineaR(x, test_data, titles, labels)

  fmeasure_prob(prob_x)
}

#' fmeasure_test_LiblineaR
#'
#' @param model1 LiblineaR model whose accuracy needs evaluation.
#' @param model2 LiblineaR model to compare against.
#' @param test_data Test data for model1 to make a prediction on. If a second model isn't provided, this is used for both models.
#' @param test_data2 Test data for model2
#' @param titles Character vector giving the titles and citations of each work
#' @param labels Labels with the correct classifications to check against.
#'
#' @returns A list with names $obj1_f, $obj2_f (both of which are the F-measure for each model), $effectsize, $pvalue, and $bootstrap
#' @export
#'
#' @examples
fmeasure_test_LiblineaR <- function(model1, model2, test_data, test_data2, titles, labels) {
  if (missing(test_data2)) {
    test_data2 <- test_data
  }
  fmeasure_test_prob(prob_LiblineaR(model1, test_data, titles, labels), prob_LiblineaR(model2, test_data2, titles, labels))
}

#' fmeasure_test_prob
#'
#' Returns the effect size and significance of `fmeasure(prob_obj2)` - `fmeasure(prob_obj1)`. Based on the procedure in Ch. 4 of Jurafsky and Martin
#'
#' @param prob_obj1 Object of class 'prob'
#' @param prob_obj2 Object of class 'prob' generated from new model
#'
#' @return A list with names $obj1_f, $obj2_f (both of which are the F-measure for each model), $effectsize, $pvalue, and $bootstrap
#' @export
fmeasure_test_prob <- function(prob_obj1, prob_obj2) {
  stopifnot("Both arguments must be of class 'prob'" = "prob" %in% class(prob_obj1) && "prob" %in% class(prob_obj2))
  if (nrow(prob_obj1) != nrow(prob_obj2)) {
    warning("Objects have different length of observations; ignore this if intentionally giving two separate models on different data sets")
  }

  n_boot <- 1000
  delta <- fmeasure_prob(prob_obj2) - fmeasure_prob(prob_obj1)
  f_deltas <- vector("numeric", n_boot)
  rows_1 <- nrow(prob_obj1)
  rows_2 <- nrow(prob_obj2)
  # sample the rows with replacement

  pb <- progress::progress_bar$new(total = n_boot)
  for (i in 1:n_boot) {
    row_select1 <- sample(1:rows_1, rows_1, replace = TRUE)
    row_select2 <- sample(1:rows_2, rows_2, replace = TRUE)
    fx1 <- fmeasure_prob(prob_obj1[row_select1, ])
    fx2 <- fmeasure_prob(prob_obj2[row_select2, ])
    f_deltas[i] <- fx2 - fx1
    pb$tick()
  }

  list(
    obj1_f = fmeasure_prob(prob_obj1),
    obj2_f = fmeasure_prob(prob_obj2),
    effectsize = delta,
    pvalue = length(f_deltas[f_deltas >= (2 * delta)]) / length(f_deltas),
    bootstrap = f_deltas
  )
}

## Strings -------------------------

#' Wrapper applying paste after strwrap
#'
#' @param x A character vector of length one
#' @param width The number of characters per line
#' @param is_markdown Replaces newline character with `<br/>` if TRUE.
#'   Default is FALSE
#'
#' @returns A character vector of length one
#' @export
#'
#' @examples
wrap <- function(x, width = 0.9 * getOption("width"), is_markdown = FALSE) {
  stopifnot("'x' must be vector of length 1"=length(x) == 1)
  sep_char <- if (is_markdown) "<br/>" else "\n"
  paste(strwrap(x, width), collapse = sep_char)
}
