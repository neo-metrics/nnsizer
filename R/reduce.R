#' Reduce many items to fewer inputs
#'
#' A network with many inputs needs many weights, and the sample may not
#' support it (see [check_sample_size()]). This function reduces a set of
#' item scores to fewer inputs before an architecture is chosen. It does not
#' assume any particular test design.
#'
#' * `method = "pca"`: principal components of the item correlations. The
#'   number kept is chosen by Horn's (1965, p. 179) parallel analysis unless
#'   `n_components` is given: components are kept while their eigenvalue is
#'   larger than the mean eigenvalue of `nsim` random normal data sets of the
#'   same size.
#' * `method = "scales"`: the mean (or sum) of the items in each scale given
#'   in `scales`, for example one score per dimension of the test blueprint.
#'
#' Ability estimates from an item response theory model (for example
#' multidimensional theta estimates) are usually better inputs than either,
#' because they use the measurement model the test was built on. nnsizer does
#' not fit IRT models; estimate them with an IRT package and pass the
#' estimates as ordinary numeric columns.
#'
#' @param data A data frame.
#' @param vars Item columns to reduce. Defaults to all numeric columns, or
#'   to all items named in `scales`.
#' @param method `"pca"` (default) or `"scales"`.
#' @param scales For `method = "scales"`: a named list of character vectors,
#'   one per scale, e.g. `list(claim = c("cl1", "cl2"), evidence = ...)`.
#' @param fun `"mean"` (default) or `"sum"` for scale scores.
#' @param n_components For `method = "pca"`: number of components to keep.
#'   Default `NULL` uses parallel analysis.
#' @param nsim Random data sets for parallel analysis. Default 100.
#' @param prefix Prefix for component names. Default `"PC"`.
#' @param seed Optional random seed.
#' @return An object of class `nn_reduction`. Its element `data` holds the
#'   data with the items replaced by the new inputs.
#' @examples
#' items <- grep("^(cl|ev|re)[0-9]", names(sim_items), value = TRUE)
#' r <- reduce_inputs(sim_items, vars = items, nsim = 20, seed = 1)
#' r
#' head(r$data)
#' @export
reduce_inputs <- function(data, vars = NULL, method = c("pca", "scales"),
                          scales = NULL, fun = c("mean", "sum"),
                          n_components = NULL, nsim = 100, prefix = "PC",
                          seed = NULL) {
  method <- match.arg(method)
  fun <- match.arg(fun)
  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  if (!is.null(seed)) set.seed(seed)
  if (method == "scales") {
    if (is.null(scales) || !is.list(scales) || is.null(names(scales)) ||
        any(!nzchar(names(scales)))) {
      stop("`scales` must be a named list of item names.")
    }
    vars <- unique(unlist(scales))
  } else if (is.null(vars)) {
    vars <- names(data)[vapply(data, is.numeric, TRUE)]
  }
  miss <- setdiff(vars, names(data))
  if (length(miss)) stop("Not in `data`: ", paste(miss, collapse = ", "))
  if (!all(vapply(data[vars], is.numeric, TRUE))) stop("All items must be numeric.")
  rest <- data[setdiff(names(data), vars)]

  if (method == "scales") {
    f <- if (fun == "mean") rowMeans else rowSums
    sc <- as.data.frame(lapply(scales, function(v) f(as.matrix(data[v]))))
    names(sc) <- names(scales)
    alpha <- vapply(scales, .cronbach_alpha, 1, data = data)
    out <- structure(list(
      data = cbind(rest, sc), method = method, vars = vars, new = names(scales),
      scales = scales, fun = fun, alpha = alpha), class = "nn_reduction")
    return(out)
  }

  x <- as.matrix(data[vars])
  ok <- stats::complete.cases(x)
  n <- sum(ok)
  p <- ncol(x)
  if (p < 2) stop("PCA needs at least two items.")
  pc <- stats::prcomp(x[ok, , drop = FALSE], center = TRUE, scale. = TRUE)
  ev <- pc$sdev^2
  rand <- replicate(nsim, {
    z <- matrix(stats::rnorm(n * p), n, p)
    eigen(stats::cor(z), symmetric = TRUE, only.values = TRUE)$values
  })
  rand_mean <- rowMeans(matrix(rand, nrow = p))
  pa_k <- which(ev <= rand_mean)[1] - 1
  if (is.na(pa_k)) pa_k <- p
  pa_k <- max(pa_k, 1L)
  keep <- if (is.null(n_components)) pa_k else as.integer(n_components)
  if (keep < 1 || keep > p) stop("`n_components` must be between 1 and the number of items.")
  scores <- matrix(NA_real_, nrow(x), keep)
  scores[ok, ] <- pc$x[, seq_len(keep), drop = FALSE]
  colnames(scores) <- paste0(prefix, seq_len(keep))
  structure(list(
    data = cbind(rest, as.data.frame(scores)), method = method, vars = vars,
    new = colnames(scores), eigen = ev, random_mean = rand_mean,
    parallel_k = as.integer(pa_k), kept = keep,
    explained = cumsum(ev)[keep] / sum(ev),
    loadings = pc$rotation[, seq_len(keep), drop = FALSE] %*%
      diag(pc$sdev[seq_len(keep)], keep),
    n = n, nsim = nsim), class = "nn_reduction")
}

.cronbach_alpha <- function(items, data) {
  x <- as.matrix(data[items])
  x <- x[stats::complete.cases(x), , drop = FALSE]
  k <- ncol(x)
  if (k < 2) return(NA_real_)
  k / (k - 1) * (1 - sum(apply(x, 2, stats::var)) / stats::var(rowSums(x)))
}

#' @export
print.nn_reduction <- function(x, ...) {
  if (x$method == "scales") {
    cat(sprintf("Scale scores (%s of items): %d items -> %d inputs\n\n",
                x$fun, length(x$vars), length(x$new)))
    print(data.frame(scale = x$new,
                     items = vapply(x$scales, length, 1L),
                     alpha = round(x$alpha, 3)), row.names = FALSE)
  } else {
    cat(sprintf("Principal components: %d items -> %d inputs (%.0f%% of variance)\n",
                length(x$vars), x$kept, 100 * x$explained))
    cat(sprintf("Parallel analysis (Horn, 1965; %d random data sets) suggests %d component%s.\n\n",
                x$nsim, x$parallel_k, if (x$parallel_k == 1) "" else "s"))
    m <- min(length(x$eigen), max(x$kept + 2, 5))
    print(data.frame(component = seq_len(m), eigenvalue = round(x$eigen[seq_len(m)], 3),
                     random_mean = round(x$random_mean[seq_len(m)], 3),
                     kept = ifelse(seq_len(m) <= x$kept, "yes", "")), row.names = FALSE)
  }
  cat("\nNew inputs are in $data. IRT ability estimates, if you have them, are\n",
      "usually better inputs; pass them as ordinary numeric columns.\n", sep = "")
  invisible(x)
}
