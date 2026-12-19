#' Suggest candidate architectures from published rules
#'
#' Reads the data, computes candidate hidden-layer sizes from published
#' rules of thumb, counts the weights of each candidate and checks them
#' against published sample-size ratios. Each candidate keeps the rules
#' that produced it, so the source and page can be reported.
#'
#' The candidates come from the rules with role `"neurons"` in `rules`
#' (by default [nn_rules()], whose statements were all read in the sources
#' they are cited to). Because the rules are a table, a rule can be dropped
#' by filtering it out, and a rule from a newer study can be added with
#' [nn_rule()]; the report then cites it as added by the user. Whatever the
#' rules suggest, [compare_architectures()] decides among the candidates by
#' cross-validation, so the rules only set the starting points.
#'
#' @param formula A model formula, e.g. `Species ~ .`.
#' @param data A data frame.
#' @param extra Optional list of extra architectures to consider, e.g.
#'   `list(3, c(6, 3))`.
#' @param min_ratio Minimum observations per weight for a candidate to be
#'   kept for cross-validation. Default 10.
#' @param baseline Add a model with no hidden layer (logistic, multinomial
#'   logistic or linear regression, fitted by `nnet` with `skip = TRUE`)?
#'   Default `TRUE`. It shows whether a hidden layer adds anything.
#' @param labels_from Where the categories came from, for the circularity
#'   check. `NULL` (default) checks automatically: categories made by
#'   [add_levels()] are recognised, and so are categories that are cut
#'   points on the total (sum) of the numeric inputs. Give the names of the
#'   variables the categories were derived from to declare it yourself, or
#'   `FALSE` to state that the categories come from an independent source
#'   (for example standard setting or an external criterion).
#' @param rules A rule table. Default [nn_rules()]. The caps `heaton_cap`
#'   (fewer hidden neurons than twice the inputs) and `huang_cap` apply only
#'   when they are in the table.
#' @return An object of class `nn_suggestion`.
#' @examples
#' s <- suggest_architecture(Species ~ ., iris)
#' s
#' @export
suggest_architecture <- function(formula, data, extra = NULL, min_ratio = 10, baseline = TRUE,
                                 labels_from = NULL, rules = nn_rules()) {
  .validate_rules(rules)
  prof <- nn_profile(formula, data)
  circ <- .check_circularity(prof, data, labels_from)
  n_in <- prof$n_in
  n_out <- prof$n_out
  n <- prof$n

  cand <- list()
  add <- function(id, hidden) {
    hidden <- as.integer(hidden)
    if (length(hidden) == 0 || any(is.na(hidden)) || any(hidden < 1)) return(invisible())
    cand[[length(cand) + 1]] <<- list(id = id, hidden = hidden)
  }
  has <- function(id) id %in% rules$id

  gen <- which(rules$role == "neurons" & nzchar(rules$expr))
  for (i in gen) {
    h <- .eval_rule(rules$expr[i], n_in = n_in, n_out = n_out, n = n)
    if (is.finite(h)) add(rules$id[i], round(h))
  }
  if (!is.null(extra)) {
    if (!is.list(extra)) extra <- list(extra)
    for (e in extra) add("user", e)
  }
  # fallback: the smallest possible network, so there is always a baseline
  add("smallest", 1L)
  if (baseline) {
    cand[[length(cand) + 1]] <- list(id = "no_hidden", hidden = 0L)
  }

  key <- vapply(cand, function(z) paste(z$hidden, collapse = "-"), "")
  ids <- vapply(cand, `[[`, "", "id")
  ukey <- unique(key)
  tab <- data.frame(
    hidden = ukey,
    layers = vapply(ukey, function(k) if (k == "0") 0L else length(strsplit(k, "-")[[1]]), 1L),
    stringsAsFactors = FALSE, row.names = NULL
  )
  tab$rules <- vapply(ukey, function(k) paste(unique(ids[key == k]), collapse = ", "), "")
  hid_list <- lapply(ukey, function(k) as.integer(strsplit(k, "-")[[1]]))
  tab$total_hidden <- vapply(hid_list, sum, 1L)
  tab$n_weights <- vapply(hid_list, function(h) count_weights(n_in, h, n_out), 1L)
  ss <- check_sample_size(n, tab$n_weights, ratios = c(10, 50))
  tab$obs_per_weight <- ss$obs_per_weight
  tab$meets_10x <- ss$meets_10x
  tab$meets_50x <- ss$meets_50x
  tab$below_2x_inputs <- if (has("heaton_cap")) {
    vapply(hid_list, function(h) all(h < 2 * n_in), TRUE)
  } else rep(TRUE, length(hid_list))
  tab$below_huang_bound <- if (has("huang_cap")) {
    tab$total_hidden <= 2 * sqrt((n_out + 2) * n)
  } else rep(TRUE, length(hid_list))
  tab$status <- vapply(ukey, function(k) {
    st <- unique(c(rules$status[match(ids[key == k], rules$id)]))
    st[is.na(st)] <- "user/baseline"
    if ("verified" %in% st) "verified" else if ("user" %in% st) "user rule" else paste(st, collapse = ", ")
  }, "")
  tab$evaluate <- tab$layers == 1 & tab$obs_per_weight >= min_ratio &
    tab$below_2x_inputs
  tab$evaluate[tab$hidden %in% c("0", "1")] <- TRUE
  tab$cv_reason <- ifelse(tab$evaluate, "",
    ifelse(tab$layers > 1, "two hidden layers",
      ifelse(!tab$below_2x_inputs, "2 x inputs or more",
        paste0("fewer than ", min_ratio, " obs. per weight"))))
  tab <- tab[order(tab$layers, tab$total_hidden), ]
  rownames(tab) <- NULL

  notes <- .suggestion_notes(prof, tab, min_ratio)

  structure(list(profile = prof, candidates = tab, data = data, hidden = hid_list[match(tab$hidden, ukey)],
                 rules_used = rules, min_ratio = min_ratio,
                 notes = notes,
                 circularity = circ, levels_info = attr(data, "nnsizer_levels")),
            class = "nn_suggestion")
}

.suggestion_notes <- function(prof, tab, min_ratio) {
  notes <- character()
  notes <- c(notes, paste0(
    "Start with one hidden layer (Hornik et al., 1989, p. 359); more than two ",
    "hidden layers are rarely needed for tabular data (Heaton, 2017)."))
  rule_based <- tab[!tab$rules %in% c("smallest", "no_hidden") & tab$layers == 1, ]
  ok <- rule_based$obs_per_weight >= min_ratio
  if (!any(ok)) {
    notes <- c(notes, paste0(
      "No rule-based candidate has at least ", min_ratio,
      " observations per weight. With ", prof$n, " observations and ", prof$n_in,
      " inputs, a neural network is likely to overfit. Consider a simpler model ",
      "such as (multinomial) logistic or linear regression: neural networks may ",
      "need over 10 times as many events per variable as logistic regression ",
      "(van der Ploeg et al., 2014, p. 1)."))
  }
  w1 <- count_weights(prof$n_in, 1, prof$n_out)
  if (prof$n < 10 * w1) {
    max_in <- floor(prof$n / 10 - 1 - 2 * prof$n_out)
    notes <- c(notes, paste0(
      "Even a network with one hidden neuron (", w1, " weights) has fewer than 10 ",
      "observations per weight. With n = ", prof$n, " and ", prof$n_out,
      " output units, it would need ",
      if (max_in >= 1) paste0("at most ", max_in, " inputs") else "far more observations",
      " to reach 10. Reduce the inputs (reduce_inputs(), or IRT ability ",
      "estimates per dimension) or use the model without a hidden layer."))
  }
  capped <- tab$layers == 1 & !tab$below_2x_inputs & tab$obs_per_weight >= min_ratio
  if (any(capped)) {
    notes <- c(notes, paste0(
      "Candidates with ", 2 * prof$n_in, " or more hidden neurons (",
      .and_list(tab$hidden[capped]), ") are listed but not cross-validated, ",
      "even where the sample size allows them: Heaton (2017) advises fewer ",
      "hidden neurons than twice the number of inputs (", prof$n_in, " here)."))
  }
  if (any(tab$layers == 1 & tab$obs_per_weight < min_ratio & !tab$hidden %in% c("0", "1"))) {
    notes <- c(notes, paste0(
      "Candidates with fewer than ", min_ratio, " observations per weight are ",
      "listed but not cross-validated."))
  }
  if (any(tab$hidden == "0")) {
    w0 <- count_weights(prof$n_in, 0, prof$n_out)
    if (w1 <= w0) {
      notes <- c(notes, paste0(
        "One hidden neuron has ", if (w1 == w0) "as many weights as" else "fewer weights than",
        " the model without a hidden layer (", w1, " vs ", w0, "), because every ",
        "input passes through that single neuron. It is a different model, not a larger one."))
    }
  }
  if (any(!tab$below_huang_bound)) {
    notes <- c(notes, paste0(
      "Some candidates exceed the size at which a two-hidden-layer network can ",
      "memorise all ", prof$n, " training cases (Huang, 2003, p. 274); they are ",
      "not evaluated."))
  }
  if (!is.na(prof$epv) && prof$epv < 10) {
    notes <- c(notes, paste0(
      "The smallest class has only ", round(prof$epv, 1),
      " cases per input. Estimates of accuracy will be unstable."))
  }
  if (any(tab$layers > 1)) {
    notes <- c(notes, paste0(
      "Two-layer candidates are reported for their size only; this version ",
      "cross-validates single-layer networks (nnet)."))
  }
  notes <- c(notes, paste0(
    "Rules of thumb disagree and there is no exact solution (Stathakis, 2009), ",
    "so the candidates should be compared by cross-validation: ",
    "see compare_architectures()."))
  notes
}

#' @export
print.nn_suggestion <- function(x, ...) {
  print(x$profile)
  cat("\nCandidate architectures (hidden neurons per layer)\n")
  tab <- x$candidates
  show <- data.frame(
    hidden = tab$hidden, weights = tab$n_weights,
    obs_per_weight = tab$obs_per_weight,
    `10x` = ifelse(tab$meets_10x, "yes", "no"),
    `50x` = ifelse(tab$meets_50x, "yes", "no"),
    cv = ifelse(tab$evaluate, "yes", paste0("no ", .cv_code(tab$cv_reason))),
    status = tab$status, rules = tab$rules,
    check.names = FALSE)
  print(show, row.names = FALSE)
  why <- unique(tab$cv_reason[!tab$evaluate])
  if (length(why)) {
    cat("  Not cross-validated:", paste0(.cv_code(why), " ", why, collapse = "; "), "\n")
  }
  if (isTRUE(x$circularity$flag)) {
    cat("\nCircularity warning\n")
    cat(strwrap(.circularity_text(x$circularity, x$profile), indent = 2, exdent = 2, width = 78), sep = "\n")
  }
  cat("\nNotes\n")
  for (nt in x$notes) cat(strwrap(nt, indent = 2, exdent = 4, width = 78), sep = "\n")
  invisible(x)
}

# Short codes for the reasons a candidate is not cross-validated
.cv_code <- function(reason) {
  ifelse(grepl("^2 x", reason), "[a]",
    ifelse(grepl("^fewer", reason), "[b]",
      ifelse(grepl("layers", reason), "[c]", "")))
}

# Is the response derived from the inputs?
.check_circularity <- function(prof, data, labels_from) {
  none <- list(flag = FALSE, source = "none", from = character(), overlap = character(),
               detail = "")
  if (prof$type == "regression") return(none)
  if (isFALSE(labels_from)) {
    none$source <- "declared independent"
    return(none)
  }
  inputs <- prof$variables
  if (is.character(labels_from)) {
    ov <- intersect(labels_from, inputs)
    return(list(flag = TRUE, source = "declared", from = labels_from, overlap = ov,
                detail = "declared by the user"))
  }
  info <- attr(data, "nnsizer_levels")
  if (!is.null(info) && identical(info$name, prof$response)) {
    ov <- intersect(info$vars, inputs)
    return(list(flag = TRUE, source = "add_levels", from = info$vars, overlap = ov,
                detail = paste0("made by add_levels() from a ", info$method,
                                " with k = ", info$k)))
  }
  # cut points on the total score: class ranges of the summed inputs do not overlap
  num <- inputs[vapply(inputs, function(v) is.numeric(data[[v]]), TRUE)]
  if (length(num) >= 1) {
    d <- data[stats::complete.cases(data[c(prof$response, num)]), c(prof$response, num), drop = FALSE]
    y <- droplevels(as.factor(d[[1]]))
    tot <- rowSums(as.matrix(d[-1]))
    if (nlevels(y) >= 2 && length(unique(tot)) > nlevels(y)) {
      rng <- do.call(rbind, tapply(tot, y, range))
      rng <- rng[order(tapply(tot, y, mean)), , drop = FALSE]
      disjoint <- all(rng[-1, 1] >= rng[-nrow(rng), 2])
      if (disjoint) {
        return(list(flag = TRUE, source = "total-score check", from = num, overlap = num,
                    detail = "each category covers its own range of the total of the numeric inputs, so the categories look like cut points on the total score"))
      }
    }
  }
  none
}

.circularity_text <- function(circ, prof) {
  src <- switch(circ$source,
    add_levels = paste0("The categories in '", prof$response, "' were ", circ$detail, "."),
    declared = paste0("You declared that '", prof$response, "' was derived from ",
                      paste(circ$from, collapse = ", "), "."),
    `total-score check` = paste0("In these data ", circ$detail, "."),
    "")
  same <- if (length(circ$overlap)) {
    n_ov <- length(circ$overlap)
    n_all <- length(prof$variables)
    if (n_ov == n_all) {
      paste0(if (n_all == 1) " The network's only input was" else paste0(" All ", n_all, " of the network's inputs were"),
             " used to make them.")
    } else {
      paste0(" ", n_ov, " of the network's ", n_all, " inputs were used to make them.")
    }
  } else {
    " None of the network's inputs were used directly, but if the inputs score the same items or the same construct, the problem is the same."
  }
  paste0(src, same,
         " A network trained on such categories learns to reproduce the rule that made them,",
         " so its accuracy measures agreement with that rule (reproducibility), not the validity",
         " of the categories, and a high value is expected. What the network can add is a fixed",
         " scoring rule that gives category probabilities for new respondents without refitting",
         " the clustering. Evidence that the categories are meaningful has to come from elsewhere:",
         " an external criterion, standard-setting judgements, or classification consistency in a",
         " new sample. Use labels_from = FALSE only when the categories come from such an",
         " independent source.")
}
