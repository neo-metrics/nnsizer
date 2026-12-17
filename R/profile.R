#' Describe a data set for neural network sizing
#'
#' Counts the inputs after the formula is expanded into a design matrix
#' (factors become dummy columns), works out the task type and the number of
#' output units that `nnet` would use, and, for classification, the smallest
#' class size and the events per variable.
#'
#' @param formula A model formula, e.g. `Species ~ .`.
#' @param data A data frame.
#' @return An object of class `nn_profile` (a list).
#' @examples
#' nn_profile(Species ~ ., iris)
#' @export
nn_profile <- function(formula, data) {
  if (!inherits(formula, "formula")) stop("`formula` must be a formula.")
  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  mf <- stats::model.frame(formula, data, na.action = stats::na.omit)
  y <- stats::model.response(mf)
  if (is.null(y)) stop("The formula needs a response on the left-hand side.")
  x <- .design_matrix(formula, mf)
  n_in <- ncol(x)
  if (n_in < 1) stop("The formula has no predictors.")

  if (is.factor(y) || is.character(y) || is.logical(y)) {
    y <- droplevels(as.factor(y))
    k <- nlevels(y)
    if (k < 2) stop("The response has fewer than two classes.")
    type <- if (k == 2) "binary" else "multiclass"
    n_out <- if (k == 2) 1L else k
    counts <- table(y)
    min_class <- as.integer(min(counts))
    epv <- min_class / n_in
    classes <- levels(y)
  } else if (is.numeric(y)) {
    if (NCOL(y) > 1) stop("Only one numeric response is supported in this version.")
    type <- "regression"
    n_out <- 1L
    min_class <- NA_integer_
    epv <- NA_real_
    classes <- NULL
  } else {
    stop("The response must be numeric or a factor.")
  }

  structure(list(
    formula = formula,
    response = all.vars(formula)[1],
    type = type,
    n = nrow(x),
    n_dropped = nrow(data) - nrow(x),
    n_in = n_in,
    n_out = as.integer(n_out),
    classes = classes,
    min_class = min_class,
    epv = epv,
    inputs = colnames(x),
    variables = all.vars(stats::delete.response(stats::terms(formula, data = data)))
  ), class = "nn_profile")
}

.design_matrix <- function(formula, mf) {
  # same encoding as nnet.formula(): treatment contrasts, intercept dropped
  tt <- stats::terms(formula, data = mf)
  x <- stats::model.matrix(stats::delete.response(tt), mf)
  x <- x[, colnames(x) != "(Intercept)", drop = FALSE]
  # constant columns carry no information
  keep <- apply(x, 2, function(v) length(unique(v)) > 1)
  x[, keep, drop = FALSE]
}

#' @export
print.nn_profile <- function(x, ...) {
  cat("Data profile\n")
  cat("  task:            ", x$type, "\n", sep = "")
  cat("  observations:    ", x$n,
      if (x$n_dropped > 0) paste0(" (", x$n_dropped, " rows with missing values dropped)") else "",
      "\n", sep = "")
  cat("  inputs (encoded):", x$n_in, "\n")
  cat("  output units:    ", x$n_out, "\n", sep = "")
  if (!is.na(x$min_class)) {
    cat("  smallest class:  ", x$min_class, " (events per input: ",
        format(round(x$epv, 1), nsmall = 1), ")\n", sep = "")
  }
  invisible(x)
}

#' Count the weights of a fully connected network
#'
#' Counts weights and biases of a multilayer perceptron with the given hidden
#' layer sizes: each layer contributes `(inputs + 1) * units`.
#'
#' @param n_in Number of inputs.
#' @param hidden Integer vector of hidden layer sizes, e.g. `5` or `c(8, 4)`.
#'   Use `0` or `integer(0)` for no hidden layer (inputs connected straight
#'   to the outputs, as in logistic or linear regression).
#' @param n_out Number of output units.
#' @return An integer.
#' @examples
#' count_weights(4, 5, 3)      # 43, as reported by nnet for iris with size = 5
#' count_weights(10, c(8, 4), 1)
#' count_weights(4, 0, 3)      # 15: multinomial logistic regression
#' @export
count_weights <- function(n_in, hidden, n_out) {
  if (length(hidden) == 1 && isTRUE(hidden == 0)) hidden <- integer(0)
  sizes <- c(n_in, hidden, n_out)
  if (any(sizes < 1) || any(sizes != round(sizes))) {
    stop("All layer sizes must be positive whole numbers.")
  }
  as.integer(sum((sizes[-length(sizes)] + 1) * sizes[-1]))
}

#' Check sample size against the number of weights
#'
#' Compares the number of observations with published ratios of observations
#' to weights: 10 (Alwosheel et al., 2018, p. 168, citing Baum and Haussler,
#' 1989) and 50 (Alwosheel et al., 2018, p. 175).
#'
#' @param n Number of observations (or training observations).
#' @param n_weights Number of weights, one or more values.
#' @param ratios Ratios to check. Defaults to `c(10, 50)`.
#' @return A data frame with one row per value of `n_weights`.
#' @examples
#' check_sample_size(150, c(19, 43, 83))
#' @export
check_sample_size <- function(n, n_weights, ratios = c(10, 50)) {
  out <- data.frame(n_weights = n_weights,
                    obs_per_weight = round(n / n_weights, 2))
  for (r in ratios) {
    out[[paste0("meets_", r, "x")]] <- n >= r * n_weights
  }
  out
}

# largest single-layer h whose weight count satisfies n >= ratio * W
.max_hidden_for_ratio <- function(n, n_in, n_out, ratio) {
  h <- floor((n / ratio - n_out) / (n_in + 1 + n_out))
  as.integer(max(h, 0))
}
