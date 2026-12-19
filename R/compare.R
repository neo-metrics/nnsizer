#' Compare candidate architectures by repeated k-fold cross-validation
#'
#' Trains each candidate marked for evaluation in an [suggest_architecture()]
#' result with `nnet::nnet()` (one hidden layer) and estimates its
#' out-of-fold performance. Inputs (and a numeric response) are standardised
#' inside each training fold. Folds are stratified by class for
#' classification.
#'
#' The final choice uses the one-standard-error rule by default: the network
#' with the fewest weights whose mean error is within one standard error of
#' the best mean error (Chen & Yang, 2021, p. 868). Chen and Yang also report
#' that the rule often predicts worse than plain cross-validation; use
#' `selection = "best"` for the lowest cross-validated error.
#'
#' Whatever the selection, the results mark the model with the lowest
#' cross-validated error (column `lowest_error`). When the one-standard-error
#' rule chooses a different model, `print()` and [nn_report()] name both and
#' give the difference, so the more accurate alternative stays visible.
#'
#' @param suggestion An `nn_suggestion` object.
#' @param k Number of folds. Default 5.
#' @param repeats Number of times the k-fold split is repeated. Default 3.
#' @param metric `"accuracy"` or `"logloss"` for classification, `"rmse"`
#'   for regression. Defaults to accuracy or RMSE.
#' @param selection `"one_se"` (default) or `"best"`.
#' @param decay Weight decay passed to `nnet()`. Default 0.001. A small
#'   decay keeps the weights finite when classes are (nearly) separable, so
#'   fits converge instead of stopping at `maxit`. Use 0 for the `nnet`
#'   default.
#' @param maxit Maximum iterations per `nnet()` call. Default 2000.
#' @param retries How many times a fit that stopped at `maxit` is continued
#'   from its current weights for another `maxit` iterations. Default 2.
#' @param min_converged Share of fits per candidate that must converge.
#'   Candidates below it are flagged in the output and the report.
#'   Default 0.9.
#' @param drop_unconverged If `TRUE`, candidates below `min_converged` are
#'   kept in the table but cannot be chosen. Default `FALSE`.
#' @param nstart Random starts per fit; the fit with the lowest training
#'   criterion is kept. Default 3.
#' @param prefer_baseline If the model without a hidden layer is within one
#'   standard error of the best, choose it even when a network has fewer
#'   weights? Default `TRUE`: a hidden layer is only worth reporting when it
#'   beats the simpler model. This is nnsizer's own convention, not part of
#'   the one-standard-error rule. Used only with `selection = "one_se"`.
#' @param seed Optional random seed for reproducible folds and starts.
#' @param verbose Print progress? Default `FALSE`.
#' @return An object of class `nn_comparison`.
#' @examples
#' s <- suggest_architecture(Species ~ ., iris)
#' cmp <- compare_architectures(s, k = 3, repeats = 1, seed = 1)
#' cmp
#' @export
compare_architectures <- function(suggestion, k = 5, repeats = 3,
                                  metric = NULL, selection = c("one_se", "best"),
                                  decay = 0.001, maxit = 2000, nstart = 3,
                                  retries = 2, min_converged = 0.9,
                                  drop_unconverged = FALSE,
                                  prefer_baseline = TRUE,
                                  seed = NULL, verbose = FALSE) {
  if (!inherits(suggestion, "nn_suggestion")) {
    stop("`suggestion` must come from suggest_architecture().")
  }
  selection <- match.arg(selection)
  prof <- suggestion$profile
  if (is.null(metric)) metric <- if (prof$type == "regression") "rmse" else "accuracy"
  valid <- if (prof$type == "regression") "rmse" else c("accuracy", "logloss")
  metric <- match.arg(metric, valid)
  if (!is.null(seed)) set.seed(seed)

  mf <- stats::model.frame(prof$formula, suggestion$data, na.action = stats::na.omit)
  x <- .design_matrix(prof$formula, mf)
  y <- stats::model.response(mf)
  if (prof$type != "regression") y <- droplevels(as.factor(y))
  n <- nrow(x)
  if (k < 2 || k > n) stop("`k` must be between 2 and the number of observations.")

  tab <- suggestion$candidates
  todo <- which(tab$evaluate)
  sizes <- vapply(suggestion$hidden[todo], function(h) h[1], 1L)

  runs <- list()
  for (r in seq_len(repeats)) {
    folds <- .make_folds(y, k, stratify = prof$type != "regression")
    for (f in seq_len(k)) {
      test <- folds == f
      for (j in seq_along(todo)) {
        if (verbose) message(sprintf("repeat %d, fold %d, hidden = %d", r, f, sizes[j]))
        m <- .fit_score(x[!test, , drop = FALSE], y[!test],
                        x[test, , drop = FALSE], y[test],
                        size = sizes[j], type = prof$type,
                        decay = decay, maxit = maxit, nstart = nstart,
                        retries = retries)
        runs[[length(runs) + 1]] <- data.frame(
          hidden = tab$hidden[todo[j]], repeat_id = r, fold = f,
          rmse = m["rmse"], accuracy = m["accuracy"], logloss = m["logloss"],
          converged = m["converged"] == 1, row.names = NULL)
      }
    }
  }
  runs <- do.call(rbind, runs)

  err <- switch(metric,
                rmse = runs$rmse,
                accuracy = 1 - runs$accuracy,
                logloss = runs$logloss)
  runs$error <- err
  res <- do.call(rbind, lapply(split(runs, factor(runs$hidden, levels = unique(runs$hidden))),
    function(d) {
      data.frame(hidden = d$hidden[1],
                 mean = mean(d[[metric]]), sd = stats::sd(d[[metric]]),
                 mean_error = mean(d$error),
                 se_error = stats::sd(d$error) / sqrt(nrow(d)),
                 converged = mean(d$converged),
                 runs = nrow(d))
    }))
  res <- merge(res, tab[, c("hidden", "n_weights", "obs_per_weight", "meets_10x",
                            "meets_50x", "rules", "status")],
               by = "hidden", sort = FALSE)
  res <- res[order(match(res$hidden, tab$hidden)), ]
  rownames(res) <- NULL

  res$low_convergence <- res$converged < min_converged
  pool <- seq_len(nrow(res))
  if (drop_unconverged && any(!res$low_convergence)) pool <- which(!res$low_convergence)
  best <- pool[which.min(res$mean_error[pool])]
  if (selection == "one_se") {
    limit <- res$mean_error[best] + res$se_error[best]
    eligible <- pool[res$mean_error[pool] <= limit]
    chosen <- eligible[which.min(res$n_weights[eligible])]
    if (prefer_baseline && any(res$hidden[eligible] == "0")) {
      chosen <- eligible[res$hidden[eligible] == "0"][1]
    }
  } else {
    limit <- NA_real_
    chosen <- best
  }
  res$chosen <- seq_len(nrow(res)) == chosen
  res$lowest_error <- seq_len(nrow(res)) == best

  structure(list(suggestion = suggestion, results = res, runs = runs,
                 chosen = res$hidden[chosen], best = res$hidden[best],
                 limit = limit, metric = metric, selection = selection,
                 settings = list(k = k, repeats = repeats, decay = decay,
                                 maxit = maxit, nstart = nstart, retries = retries,
                                 min_converged = min_converged,
                                 drop_unconverged = drop_unconverged,
                                 prefer_baseline = prefer_baseline, seed = seed)),
            class = "nn_comparison")
}

.make_folds <- function(y, k, stratify) {
  n <- length(y)
  if (!stratify) return(sample(rep_len(seq_len(k), n)))
  folds <- integer(n)
  for (lev in levels(y)) {
    idx <- which(y == lev)
    folds[idx] <- sample(rep_len(sample(seq_len(k)), length(idx)))
  }
  folds
}

.scale_fit <- function(x) {
  center <- colMeans(x)
  sc <- apply(x, 2, stats::sd)
  sc[!is.finite(sc) | sc == 0] <- 1
  list(center = center, scale = sc)
}

.apply_scale <- function(x, s) sweep(sweep(x, 2, s$center, "-"), 2, s$scale, "/")

.fit_nnet <- function(x, y, size, type, decay, maxit, nstart, retries = 0) {
  args <- list(x = x, size = size, decay = decay, maxit = maxit,
               trace = FALSE, MaxNWts = 1e6)
  # no hidden layer: inputs connect straight to the outputs
  if (size == 0) args$skip <- TRUE
  if (type == "regression") {
    args$y <- y
    args$linout <- TRUE
  } else if (type == "binary") {
    args$y <- as.numeric(y == levels(y)[2])
    args$entropy <- TRUE
  } else {
    args$y <- nnet::class.ind(y)
    args$softmax <- TRUE
  }
  best <- NULL
  for (s in seq_len(max(1, nstart))) {
    fit <- do.call(nnet::nnet, args)
    if (is.null(best) || fit$value < best$value) best <- fit
  }
  # continue a fit that stopped at maxit from its current weights
  tries <- 0
  while (best$convergence != 0 && tries < retries) {
    args$Wts <- best$wts
    best <- do.call(nnet::nnet, args)
    tries <- tries + 1
  }
  best
}

.fit_score <- function(xtr, ytr, xte, yte, size, type, decay, maxit, nstart,
                       retries = 0) {
  sx <- .scale_fit(xtr)
  xtr <- .apply_scale(xtr, sx)
  xte <- .apply_scale(xte, sx)
  out <- c(rmse = NA_real_, accuracy = NA_real_, logloss = NA_real_, converged = NA_real_)
  if (type == "regression") {
    my <- mean(ytr)
    sy <- stats::sd(ytr)
    if (!is.finite(sy) || sy == 0) sy <- 1
    fit <- .fit_nnet(xtr, (ytr - my) / sy, size, type, decay, maxit, nstart, retries)
    pred <- as.numeric(stats::predict(fit, xte)) * sy + my
    out["rmse"] <- sqrt(mean((yte - pred)^2))
  } else {
    fit <- .fit_nnet(xtr, ytr, size, type, decay, maxit, nstart, retries)
    p <- stats::predict(fit, xte, type = "raw")
    eps <- 1e-15
    if (type == "binary") {
      p1 <- pmin(pmax(as.numeric(p), eps), 1 - eps)
      pred <- ifelse(p1 >= 0.5, levels(ytr)[2], levels(ytr)[1])
      obs1 <- as.numeric(yte == levels(ytr)[2])
      out["logloss"] <- -mean(obs1 * log(p1) + (1 - obs1) * log(1 - p1))
    } else {
      p <- pmin(pmax(p, eps), 1)
      pred <- levels(ytr)[max.col(p, ties.method = "first")]
      idx <- cbind(seq_along(yte), match(as.character(yte), levels(ytr)))
      out["logloss"] <- -mean(log(p[idx]))
    }
    out["accuracy"] <- mean(pred == as.character(yte))
  }
  out["converged"] <- as.numeric(fit$convergence == 0)
  out
}

#' @export
print.nn_comparison <- function(x, ...) {
  prof <- x$suggestion$profile
  cat(sprintf("Cross-validation: %d-fold x %d repeats, metric = %s, %s task, n = %d\n\n",
              x$settings$k, x$settings$repeats, x$metric, prof$type, prof$n))
  r <- x$results
  show <- data.frame(hidden = r$hidden, weights = r$n_weights,
                     mean = round(r$mean, 4), sd = round(r$sd, 4),
                     se_error = round(r$se_error, 4),
                     converged = paste0(round(100 * r$converged), "%"),
                     chosen = ifelse(r$chosen, "<--", ""),
                     lowest = ifelse(r$lowest_error, "*", ""))
  print(show, row.names = FALSE)
  cat("  * lowest cross-validated error\n\n")
  cat(strwrap(.choice_sentence(x), width = 78), sep = "\n")
  bn <- .best_note(x)
  if (!is.null(bn)) {
    cat("\n")
    cat(strwrap(bn, width = 78), sep = "\n")
  }
  cw <- .convergence_warning(x)
  if (!is.null(cw)) cat("\nWarning:", strwrap(cw, width = 70, exdent = 2), sep = "\n")
  if (isTRUE(x$suggestion$circularity$flag)) {
    cat("\nCircularity: the categories were derived from the inputs, so this",
        "accuracy is agreement with the rule that made them, not evidence that",
        "the categories are valid. See summary() for details.", sep = "\n")
  }
  invisible(x)
}

.choice_sentence <- function(x) {
  r <- x$results
  ch <- r[r$chosen, ]
  b <- r[r$hidden == x$best, ]
  one_se <- x$selection == "one_se"
  # wts: hidden size with its number of weights
  wts <- function(h) sprintf("%s (%d weights)", .neurons(h), r$n_weights[match(h, r$hidden)])
  s <- if (ch$hidden == "0") {
    sprintf("Chosen: no hidden layer, i.e. %s (%d weights, %s observations per weight).",
            .baseline_name(x$suggestion$profile$type), ch$n_weights, format(ch$obs_per_weight))
  } else {
    sprintf("Chosen: one hidden layer with %s (%d weights, %s observations per weight).",
            .neurons(ch$hidden), ch$n_weights, format(ch$obs_per_weight))
  }

  if (!one_se) {
    s <- paste(s, "It had the lowest cross-validated error (selection = \"best\").")
  } else if (ch$hidden == "0") {
    if (x$chosen == x$best) {
      s <- paste(s, "It had the lowest cross-validated error.")
    } else {
      s <- paste(s, sprintf("The lowest error was with %s, but this model is within one standard error of it.",
                            wts(b$hidden)))
    }
    # networks with fewer weights than the baseline that were also within one SE
    smaller <- r$hidden[r$hidden != "0" & r$n_weights < ch$n_weights & r$mean_error <= x$limit]
    if (length(smaller)) {
      lead <- if (identical(smaller, x$best)) {
        sprintf("That network has fewer weights (%d against %d)", b$n_weights, ch$n_weights)
      } else {
        sprintf("The %s with %s %s fewer weights and %s within one standard error of %s",
                if (length(smaller) == 1) "network" else "networks",
                .and_list(wts(smaller)),
                if (length(smaller) == 1) "has" else "have",
                if (length(smaller) == 1) "is" else "are",
                if (x$best == "0") "it" else "the best")
      }
      s <- paste(s, paste0(lead, ", but nnsizer keeps the model without a hidden layer in this case (prefer_baseline = TRUE), because a hidden layer has not shown a gain."))
    }
  } else if (x$chosen != x$best) {
    s <- paste(s, sprintf("The lowest error was with %s, but the chosen model is within one standard error of it and uses fewer weights (one-standard-error rule).",
                          wts(b$hidden)))
  } else if (ch$n_weights == min(r$n_weights)) {
    s <- paste(s, "It had the lowest cross-validated error and is also the smallest candidate.")
  } else {
    s <- paste(s, "It had the lowest cross-validated error, and no smaller model was within one standard error of it.")
  }

  if (ch$hidden == "0") {
    s <- paste(s, "A hidden layer therefore adds nothing for these data, and the simpler model can be reported.")
  } else if ("0" %in% r$hidden) {
    b0 <- r[r$hidden == "0", ]
    s <- paste(s, sprintf("The model without a hidden layer (%s) had a mean %s of %s, against %s for the chosen network.",
                          .baseline_name(x$suggestion$profile$type), x$metric,
                          format(round(b0$mean, 3), nsmall = 3),
                          format(round(ch$mean, 3), nsmall = 3)))
  }
  s
}

#' Suggest, compare and choose an architecture in one call
#'
#' Runs [suggest_architecture()] and then [compare_architectures()].
#'
#' @inheritParams suggest_architecture
#' @param ... Passed to [compare_architectures()].
#' @return An `nn_comparison` object.
#' @examples
#' res <- recommend_nn(Species ~ ., iris, k = 3, repeats = 1, seed = 1)
#' res
#' @export
recommend_nn <- function(formula, data, extra = NULL, min_ratio = 10, baseline = TRUE,
                         labels_from = NULL, rules = nn_rules(), ...) {
  s <- suggest_architecture(formula, data, extra = extra, min_ratio = min_ratio, baseline = baseline,
                            labels_from = labels_from, rules = rules)
  compare_architectures(s, ...)
}

#' Fit the chosen architecture to all data
#'
#' Refits the chosen (or a given) single-layer network on the whole data
#' set with the same settings used in cross-validation.
#'
#' @param x An `nn_comparison` object.
#' @param hidden Hidden layer size; defaults to the chosen one. 0 fits the
#'   model without a hidden layer.
#' @param nstart Random starts; the fit with the lowest training criterion is
#'   kept. Default 10, more than in cross-validation, because a single final
#'   fit is more exposed to a poor local minimum.
#' @return An object of class `nn_fit` with a `predict()` method.
#' @examples
#' cmp <- recommend_nn(Species ~ ., iris, k = 3, repeats = 1, seed = 1)
#' fit <- fit_recommended(cmp)
#' table(predict(fit, iris), iris$Species)
#' @export
fit_recommended <- function(x, hidden = NULL, nstart = 10) {
  if (!inherits(x, "nn_comparison")) stop("`x` must come from compare_architectures().")
  prof <- x$suggestion$profile
  size <- if (is.null(hidden)) as.integer(x$chosen) else as.integer(hidden)
  mf <- stats::model.frame(prof$formula, x$suggestion$data, na.action = stats::na.omit)
  xm <- .design_matrix(prof$formula, mf)
  y <- stats::model.response(mf)
  if (prof$type != "regression") y <- droplevels(as.factor(y))
  sx <- .scale_fit(xm)
  xs <- .apply_scale(xm, sx)
  sy <- NULL
  if (prof$type == "regression") {
    sy <- c(mean = mean(y), sd = stats::sd(y))
    y <- (y - sy["mean"]) / sy["sd"]
  }
  st <- x$settings
  fit <- .fit_nnet(xs, y, size, prof$type, st$decay, st$maxit, nstart,
                   if (is.null(st$retries)) 0 else st$retries)
  structure(list(model = fit, size = size, profile = prof, x_scale = sx,
                 y_scale = sy, inputs = colnames(xm)), class = "nn_fit")
}

#' Predict from a fitted recommended network
#'
#' @param object An `nn_fit` object.
#' @param newdata A data frame with the same predictors.
#' @param type `"class"` (classification) or `"prob"`; ignored for regression.
#' @param ... Unused.
#' @return Predicted values, classes or a probability matrix.
#' @export
predict.nn_fit <- function(object, newdata, type = c("class", "prob"), ...) {
  type <- match.arg(type)
  prof <- object$profile
  tt <- stats::delete.response(stats::terms(prof$formula, data = newdata))
  mf <- stats::model.frame(tt, newdata, na.action = stats::na.pass)
  xm <- stats::model.matrix(tt, mf)
  miss <- setdiff(object$inputs, colnames(xm))
  if (length(miss)) stop("New data lack inputs: ", paste(miss, collapse = ", "))
  xm <- .apply_scale(xm[, object$inputs, drop = FALSE], object$x_scale)
  p <- stats::predict(object$model, xm, type = "raw")
  if (prof$type == "regression") {
    return(as.numeric(p) * object$y_scale["sd"] + object$y_scale["mean"])
  }
  if (prof$type == "binary") {
    p <- cbind(1 - as.numeric(p), as.numeric(p))
  }
  colnames(p) <- prof$classes
  if (type == "prob") return(p)
  factor(prof$classes[max.col(p, ties.method = "first")], levels = prof$classes)
}

#' @export
print.nn_fit <- function(x, ...) {
  cat(sprintf("nnet fit: %d-%d-%d (%s), %d weights\n", x$profile$n_in, x$size,
              x$profile$n_out, x$profile$type, length(x$model$wts)))
  invisible(x)
}

# Note naming both models when the one-SE rule and the lowest error differ.
.best_note <- function(x) {
  if (x$selection != "one_se" || x$chosen == x$best) return(NULL)
  r <- x$results
  ch <- r[r$chosen, ]
  b <- r[r$lowest_error, ]
  desc <- function(h) if (h == "0") {
    paste0("no hidden layer (", .baseline_name(x$suggestion$profile$type), ")")
  } else paste("one hidden layer with", .neurons(h))
  f <- function(v) format(round(v, 3), nsmall = 3)
  sprintf(paste(
    "Comparison: the one-standard-error rule chose %s, while the lowest",
    "cross-validated error (selection = \"best\") was with %s. Mean %s: %s",
    "against %s. The difference in error (%s) is within one standard error of",
    "the best model (%s), so the two are about equally accurate in these data.",
    "Chen & Yang (2021, p. 868) report that the one-standard-error rule often",
    "predicts worse than choosing the lowest cross-validated error; if",
    "prediction matters more than a small model, use the lowest-error model",
    "(fit_recommended(x, hidden = %s))."),
    desc(ch$hidden), desc(b$hidden), x$metric, f(ch$mean), f(b$mean),
    f(abs(ch$mean_error - b$mean_error)), f(b$se_error), b$hidden)
}

.neurons <- function(h) {
  h <- as.character(h)
  ifelse(h == "0", "no hidden layer",
         paste(h, ifelse(h == "1", "neuron", "neurons")))
}

.baseline_name <- function(type) {
  switch(type, multiclass = "multinomial logistic regression",
         binary = "logistic regression", regression = "linear regression")
}

.convergence_warning <- function(x) {
  r <- x$results
  low <- r[r$low_convergence, ]
  if (!nrow(low)) return(NULL)
  thr <- x$settings$min_converged
  msg <- sprintf(
    "%s converged in fewer than %d%% of fits (%s). Their errors may be overstated. Try a larger `maxit` or `decay`.",
    paste(.neurons(low$hidden), collapse = " and "), round(100 * thr),
    paste0(round(100 * low$converged), "%", collapse = ", "))
  if (isTRUE(x$settings$drop_unconverged)) {
    msg <- paste(msg, "They were not allowed to be chosen (drop_unconverged = TRUE).")
  }
  msg
}
