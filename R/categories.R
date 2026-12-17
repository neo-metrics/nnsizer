#' Suggest the number of categories when there is no outcome
#'
#' When the data have no category (outcome) variable, this function asks how
#' many groups the inputs support, using several published criteria, and
#' reports how far the criteria agree. It is meant for a first look at item
#' scores, ability estimates (theta) or other numeric features before
#' categories are defined.
#'
#' The criteria are:
#' * `"bic"`: Gaussian mixture models (latent profile analysis) fitted with
#'   'mclust' for every k in `k_range` and every covariance model; the k and
#'   model with the highest BIC win (Fraley & Raftery, 1998, p. 578; Nylund
#'   et al., 2007, p. 535).
#' * `"blrt"`: the bootstrap likelihood ratio test of k against k + 1
#'   classes for the BIC-chosen covariance model (Nylund et al., 2007,
#'   p. 535). Off by default because it is slow.
#' * `"gap"`: the gap statistic with k-means (Tibshirani et al., 2001,
#'   p. 411).
#' * `"silhouette"`: the k-means solution with the largest average
#'   silhouette width (Rousseeuw, 1987, p. 53).
#' * `"ch"`: the k-means solution with the largest Calinski-Harabasz
#'   variance ratio (Calinski & Harabasz, 1974, p. 1).
#'
#' The consensus is the k chosen by most criteria. When criteria tie, the
#' tie is reported and the BIC choice is used if it is among the tied
#' values, otherwise the smaller k. The mixture model at the consensus k
#' then gives each case a category, and `stability` bootstrap refits measure
#' how reproducible that classification is (adjusted Rand index; Hubert &
#' Arabie, 1985, p. 193).
#'
#' These criteria find groups in the inputs. Categories found this way are
#' derived from the inputs, so a network later trained to predict them from
#' the same inputs only learns to reproduce the clustering rule. See
#' [add_levels()] and the circularity check in [suggest_architecture()].
#'
#' @param data A data frame.
#' @param vars Names of the numeric columns to use. Defaults to all numeric
#'   columns.
#' @param k_range Numbers of categories to consider. Default `1:6`. k = 1
#'   (no groups) is allowed for the criteria that can choose it (BIC, BLRT,
#'   gap).
#' @param criteria Any of `"bic"`, `"blrt"`, `"gap"`, `"silhouette"` and
#'   `"ch"`. Default all but `"blrt"`.
#' @param models 'mclust' covariance models to try, e.g. `c("EEI", "VVI")`
#'   for local independence within classes (the usual latent profile
#'   model). Default `NULL` tries all, except that with more than 10 inputs
#'   the models "EVE" and "VVE" are left out, because they take minutes to
#'   fit in many dimensions.
#' @param standardize Standardise the inputs first? Default `TRUE`.
#' @param nboot Bootstrap samples for the gap statistic and the BLRT.
#'   Default 50.
#' @param stability Bootstrap refits for the stability check. Default 20;
#'   0 skips it.
#' @param seed Optional random seed.
#' @return An object of class `nn_categories`.
#' @examples
#' cat3 <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
#'                            k_range = 1:5, nboot = 20, stability = 5, seed = 1)
#' cat3
#' @export
suggest_categories <- function(data, vars = NULL, k_range = 1:6,
                               criteria = c("bic", "gap", "silhouette", "ch"),
                               models = NULL, standardize = TRUE,
                               nboot = 50, stability = 20, seed = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.")
  criteria <- match.arg(criteria, c("bic", "blrt", "gap", "silhouette", "ch"),
                        several.ok = TRUE)
  if (is.null(vars)) vars <- names(data)[vapply(data, is.numeric, TRUE)]
  miss <- setdiff(vars, names(data))
  if (length(miss)) stop("Not in `data`: ", paste(miss, collapse = ", "))
  if (!all(vapply(data[vars], is.numeric, TRUE))) {
    stop("All `vars` must be numeric.")
  }
  if (length(vars) < 1) stop("No numeric columns to use.")
  k_range <- sort(unique(as.integer(k_range)))
  if (any(k_range < 1)) stop("`k_range` must contain positive whole numbers.")
  if (!is.null(seed)) set.seed(seed)

  complete <- stats::complete.cases(data[vars])
  x <- as.matrix(data[complete, vars, drop = FALSE])
  n <- nrow(x)
  if (n < 10) stop("Fewer than 10 complete cases.")
  sx <- if (standardize) .scale_fit(x) else list(center = rep(0, ncol(x)), scale = rep(1, ncol(x)))
  xs <- .apply_scale(x, sx)
  k_max <- max(k_range)
  if (k_max >= n) stop("`k_range` must stay below the number of cases.")
  k2 <- k_range[k_range >= 2]

  choice <- list()
  values <- list()

  # mixture models: always fitted, because they also classify the cases
  if (is.null(models) && ncol(xs) > 10) {
    models <- setdiff(mclust.options("emModelNames"), c("EVE", "VVE"))
  }
  mc <- tryCatch(Mclust(xs, G = k_range, modelNames = models, verbose = FALSE),
                 error = function(e) {
                   stop("mclust could not fit the mixture models (", conditionMessage(e),
                        "). Try fewer inputs (reduce_inputs()) or other `models`.", call. = FALSE)
                 })
  if (is.null(mc)) stop("mclust could not fit any model; try fewer inputs or other `models`.")
  bic <- mc$BIC
  best_by_k <- apply(bic, 1, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
  model_by_k <- apply(bic, 1, function(v) if (all(is.na(v))) NA_character_ else names(v)[which.max(v)])
  if ("bic" %in% criteria) {
    choice$bic <- mc$G
    values$bic <- best_by_k
  }

  if ("blrt" %in% criteria) {
    if (min(k_range) != 1) stop("The BLRT needs `k_range` to start at 1.")
    lrt <- mclustBootstrapLRT(xs, modelName = mc$modelName, nboot = nboot,
                              maxG = k_max - 1, verbose = FALSE)
    p <- lrt$p.value
    k_blrt <- which(p >= 0.05)[1]
    if (is.na(k_blrt)) k_blrt <- length(p) + 1
    choice$blrt <- as.integer(k_blrt)
    values$blrt <- stats::setNames(c(p, rep(NA, k_max - length(p))), seq_len(k_max))
  }

  km <- NULL
  if (any(c("silhouette", "ch") %in% criteria) && length(k2)) {
    km <- lapply(k2, function(k) stats::kmeans(xs, k, nstart = 25, iter.max = 100))
    names(km) <- k2
  }
  if ("silhouette" %in% criteria && length(k2)) {
    idx <- if (n > 3000) sample.int(n, 3000) else seq_len(n)
    d <- stats::dist(xs[idx, , drop = FALSE])
    sil <- vapply(km, function(z) {
      mean(cluster::silhouette(z$cluster[idx], d)[, "sil_width"])
    }, 1)
    choice$silhouette <- k2[which.max(sil)]
    values$silhouette <- sil
  }
  if ("ch" %in% criteria && length(k2)) {
    ch <- vapply(seq_along(k2), function(i) {
      z <- km[[i]]
      (z$betweenss / (k2[i] - 1)) / (z$tot.withinss / (n - k2[i]))
    }, 1)
    names(ch) <- k2
    choice$ch <- k2[which.max(ch)]
    values$ch <- ch
  }
  if ("gap" %in% criteria) {
    fun <- function(x, k) list(cluster = stats::kmeans(x, k, nstart = 25, iter.max = 100)$cluster)
    g <- cluster::clusGap(xs, FUNcluster = fun, K.max = max(k_max, 2), B = nboot,
                          d.power = 2, verbose = FALSE)
    tabg <- g$Tab[seq_len(max(k_max, 2)), , drop = FALSE]
    k_gap <- cluster::maxSE(tabg[, "gap"], tabg[, "SE.sim"], method = "Tibs2001SEmax")
    keep <- seq_len(nrow(tabg)) %in% k_range
    if (!keep[k_gap]) k_gap <- k_range[which.max(tabg[keep, "gap"])]
    choice$gap <- as.integer(k_gap)
    values$gap <- stats::setNames(tabg[, "gap"], seq_len(nrow(tabg)))
  }

  ks <- unlist(choice)
  votes <- table(ks)
  top <- as.integer(names(votes)[votes == max(votes)])
  tie <- length(top) > 1
  consensus <- if (!tie) top else if (!is.null(choice$bic) && choice$bic %in% top) choice$bic else min(top)
  agreement <- sum(ks == consensus) / length(ks)

  crit_tab <- data.frame(
    criterion = names(ks),
    chosen_k = as.integer(ks),
    label = vapply(names(ks), .criterion_label, ""),
    rule = paste0("cat_", names(ks)),
    stringsAsFactors = FALSE, row.names = NULL)

  # the mixture model at the consensus k classifies the cases
  cls <- .classify_mixture(xs, consensus, model_by_k, models)
  stab <- NULL
  if (stability > 0 && consensus > 1) {
    ari <- vapply(seq_len(stability), function(b) {
      i <- sample.int(n, n, replace = TRUE)
      fb <- tryCatch(Mclust(xs[i, , drop = FALSE], G = consensus,
                            modelNames = cls$model, verbose = FALSE),
                     error = function(e) NULL)
      if (is.null(fb)) return(NA_real_)
      pr <- stats::predict(fb, xs)$classification
      adjustedRandIndex(pr, cls$raw)
    }, 1)
    stab <- list(B = stability, ari = ari, mean = mean(ari, na.rm = TRUE),
                 min = suppressWarnings(min(ari, na.rm = TRUE)),
                 failed = sum(is.na(ari)))
  }

  structure(list(
    vars = vars, n = n, n_dropped = sum(!complete), k_range = k_range,
    criteria = crit_tab, values = values, consensus = as.integer(consensus),
    tie = tie, tied_values = top, agreement = agreement,
    bic_by_k = best_by_k, model_by_k = model_by_k,
    classes = cls, stability = stab, standardize = standardize,
    scale = sx, rows = which(complete), settings = list(nboot = nboot, models = models)),
    class = "nn_categories")
}

.criterion_label <- function(id) {
  switch(id,
         bic = "Mixture-model BIC (mclust)",
         blrt = "Bootstrap likelihood ratio test",
         gap = "Gap statistic (k-means)",
         silhouette = "Average silhouette width (k-means)",
         ch = "Calinski-Harabasz ratio (k-means)",
         id)
}

# Gaussian mixture classification with classes ordered from the lowest to
# the highest mean of the (standardised) inputs.
.classify_mixture <- function(xs, k, model_by_k, models) {
  if (k == 1) {
    return(list(k = 1L, model = NA_character_, raw = rep(1L, nrow(xs)),
                labels = factor(rep("C1", nrow(xs))), sizes = c(C1 = nrow(xs)),
                avg_posterior = c(C1 = 1), fit = NULL))
  }
  model <- model_by_k[as.character(k)]
  if (is.na(model)) model <- NULL
  fit <- Mclust(xs, G = k, modelNames = if (is.null(model)) models else model,
                verbose = FALSE)
  raw <- fit$classification
  ord <- order(tapply(rowMeans(xs), factor(raw, levels = seq_len(k)), mean))
  lab_raw <- integer(k)
  lab_raw[ord] <- seq_len(k)
  lab <- factor(paste0("C", lab_raw[raw]), levels = paste0("C", seq_len(k)))
  z <- fit$z[, ord, drop = FALSE]
  colnames(z) <- levels(lab)
  post <- vapply(levels(lab), function(l) mean(z[lab == l, l]), 1)
  list(k = as.integer(k), model = fit$modelName, raw = raw, labels = lab,
       sizes = table(lab), avg_posterior = post, z = z, order = ord, fit = fit)
}

#' @export
print.nn_categories <- function(x, ...) {
  cat(sprintf("Number of categories: %d inputs, n = %d%s\n\n", length(x$vars), x$n,
              if (x$n_dropped) paste0(" (", x$n_dropped, " incomplete rows dropped)") else ""))
  show <- data.frame(criterion = x$criteria$label, chosen_k = x$criteria$chosen_k)
  print(show, row.names = FALSE)
  cat("\n")
  cat(strwrap(.categories_sentence(x), width = 78), sep = "\n")
  cls <- x$classes
  if (cls$k > 1) {
    cat("\nMixture classification at k = ", cls$k, " (model ", cls$model, ")\n", sep = "")
    print(data.frame(category = names(cls$sizes), n = as.integer(cls$sizes),
                     percent = round(100 * as.numeric(cls$sizes) / x$n, 1),
                     avg_posterior = round(cls$avg_posterior, 3)), row.names = FALSE)
  }
  if (!is.null(x$stability)) {
    cat(sprintf("\nStability over %d bootstrap refits: mean adjusted Rand index %.2f (lowest %.2f).\n",
                x$stability$B, x$stability$mean, x$stability$min))
  }
  cat("\nCategories found this way are derived from these inputs. A network\n",
      "trained to predict them from the same inputs only reproduces the\n",
      "clustering rule; see ?add_levels.\n", sep = "")
  invisible(x)
}

.categories_sentence <- function(x) {
  n_crit <- nrow(x$criteria)
  s <- sprintf("%d of %d criteria chose k = %d (agreement %d%%).",
               sum(x$criteria$chosen_k == x$consensus), n_crit, x$consensus,
               round(100 * x$agreement))
  if (x$tie) {
    s <- paste(s, sprintf("The criteria are split between k = %s; %s",
                          paste(x$tied_values, collapse = " and "),
                          if (!is.null(x$values$bic) && x$consensus == x$criteria$chosen_k[x$criteria$criterion == "bic"])
                            "the BIC choice is used." else "the smaller k is used."))
  }
  if (x$agreement <= 0.5 || x$tie) {
    s <- paste(s, "The criteria do not agree, so the number of categories is not well supported by these inputs alone. This also happens when the inputs measure one continuous trait with no distinct groups; categories are then cut points, and a substantive or external definition (for example standard setting) is safer.")
  }
  if (!is.null(x$stability) && is.finite(x$stability$mean) && x$stability$mean < 0.8) {
    s <- paste(s, sprintf("The classification is unstable: across bootstrap refits the mean adjusted Rand index was %.2f, below the 0.80 that nnsizer uses as its own warning level.", x$stability$mean))
  }
  if (x$consensus == 1) {
    s <- paste(s, "k = 1 means the criteria found no distinct groups.")
  }
  if (x$classes$k > 1) {
    small <- min(as.numeric(x$classes$sizes)) / x$n
    if (small < 0.05) {
      s <- paste(s, sprintf("The smallest category holds %.1f%% of the cases.", 100 * small))
    }
  }
  s
}

#' Add derived categories to the data
#'
#' Adds the categories from [suggest_categories()] as a factor column
#' (`C1` has the lowest mean of the standardised inputs, `Ck` the highest)
#' and marks the data, so that [suggest_architecture()] knows the categories
#' were derived from the inputs and flags the circularity.
#'
#' @section Circularity:
#' A network trained to predict these categories from the same inputs (or
#' from other scores of the same items) learns to reproduce the clustering
#' rule. Its accuracy then measures agreement with that rule, not the
#' validity of the categories, and a high value is expected. What the
#' network can still add is a fixed scoring rule that gives category
#' probabilities for new respondents without refitting the mixture model.
#' Evidence for the categories themselves has to come from elsewhere: an
#' external criterion, standard-setting judgements, or classification
#' consistency in a new sample.
#'
#' @param data The data frame passed to [suggest_categories()].
#' @param categories An `nn_categories` object.
#' @param name Name of the new column. Default `"level"`.
#' @param k Optional number of categories other than the consensus; the
#'   mixture model is then refitted at this k.
#' @return `data` with the new column and an attribute `nnsizer_levels`.
#'   Incomplete rows get `NA`.
#' @examples
#' cat3 <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
#'                            k_range = 1:4, nboot = 10, stability = 0, seed = 1)
#' d <- add_levels(sim_items, cat3)
#' table(d$level)
#' @export
add_levels <- function(data, categories, name = "level", k = NULL) {
  if (!inherits(categories, "nn_categories")) {
    stop("`categories` must come from suggest_categories().")
  }
  if (!all(categories$vars %in% names(data))) {
    stop("`data` does not have the columns used by suggest_categories().")
  }
  cls <- categories$classes
  if (!is.null(k) && as.integer(k) != cls$k) {
    x <- as.matrix(data[categories$rows, categories$vars, drop = FALSE])
    xs <- .apply_scale(x, categories$scale)
    cls <- .classify_mixture(xs, as.integer(k), categories$model_by_k,
                             categories$settings$models)
  }
  if (nrow(data) < max(categories$rows)) stop("`data` has fewer rows than were used.")
  lev <- factor(rep(NA_character_, nrow(data)), levels = levels(cls$labels))
  lev[categories$rows] <- cls$labels
  data[[name]] <- lev
  attr(data, "nnsizer_levels") <- list(
    name = name, vars = categories$vars, k = cls$k, model = cls$model,
    method = "Gaussian mixture model (mclust)",
    criteria = categories$criteria, consensus = categories$consensus,
    agreement = categories$agreement, tie = categories$tie,
    sizes = cls$sizes, avg_posterior = cls$avg_posterior,
    stability = categories$stability)
  data
}
