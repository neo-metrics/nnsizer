test_that("suggest_categories recovers the simulated profiles", {
  cc <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
                           k_range = 1:5, nboot = 10, stability = 3, seed = 1)
  expect_s3_class(cc, "nn_categories")
  expect_equal(cc$consensus, 3L)
  expect_true(cc$agreement >= 0.75)
  expect_true(all(cc$criteria$rule %in% nn_rules()$id))
  expect_true(mclust::adjustedRandIndex(cc$classes$labels, sim_items$true_profile) > 0.6)
  expect_true(cc$stability$mean > 0.8)
  # C1 has the lowest mean input
  m <- tapply(sim_items$claim, cc$classes$labels, mean)
  expect_true(m["C1"] < m["C3"])
  expect_output(print(cc), "criteria chose k = 3")
  rep <- nn_report(cc)
  expect_true(any(grepl("Fraley & Raftery \\(1998\\), p. 578", rep)))
  expect_true(any(grepl("reproduce the clustering rule", rep)))
})

test_that("criteria can be chosen and the BLRT runs", {
  cc <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
                           k_range = 1:4, criteria = c("bic", "blrt"),
                           models = "EEE", nboot = 10, stability = 0, seed = 2)
  expect_setequal(cc$criteria$criterion, c("bic", "blrt"))
  expect_null(cc$stability)
  expect_true(cc$criteria$chosen_k[cc$criteria$criterion == "blrt"] >= 1)
})

test_that("add_levels marks the data and the circularity is flagged", {
  cc <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
                           k_range = 1:4, nboot = 10, stability = 0, seed = 1)
  d <- add_levels(sim_items, cc)
  expect_true(is.factor(d$level))
  expect_equal(nlevels(d$level), cc$consensus)
  s <- suggest_architecture(level ~ claim + evidence + reasoning, d)
  expect_true(s$circularity$flag)
  expect_equal(s$circularity$source, "add_levels")
  expect_output(print(s), "Circularity warning")
  s_off <- suggest_architecture(level ~ claim + evidence + reasoning, d, labels_from = FALSE)
  expect_false(s_off$circularity$flag)
  cmp <- compare_architectures(s, k = 3, repeats = 1, seed = 1)
  expect_output(print(cmp), "Circularity")
  rep <- nn_report(cmp)
  expect_true(any(grepl("How the categories were chosen", rep)))
  expect_true(any(grepl("not the validity", rep)))
  d4 <- add_levels(sim_items, cc, k = 2, name = "lev2")
  expect_equal(nlevels(d4$lev2), 2L)
})

test_that("cut points on the total score are detected", {
  items <- grep("^(cl|ev|re)[0-9]", names(sim_items), value = TRUE)
  d <- sim_items[items]
  tot <- rowSums(d)
  d$lvl <- cut(tot, stats::quantile(tot, c(0, 1 / 3, 2 / 3, 1)), include.lowest = TRUE,
               labels = c("L", "M", "H"))
  s <- suggest_architecture(lvl ~ ., d)
  expect_true(s$circularity$flag)
  expect_equal(s$circularity$source, "total-score check")
  expect_false(suggest_architecture(level ~ ., sim_assessment)$circularity$flag)
  expect_false(suggest_architecture(Species ~ ., iris)$circularity$flag)
  s2 <- suggest_architecture(Species ~ ., iris, labels_from = "Petal.Length")
  expect_true(s2$circularity$flag)
})

test_that("reduce_inputs: parallel analysis and scales", {
  items <- grep("^(cl|ev|re)[0-9]", names(sim_items), value = TRUE)
  r <- reduce_inputs(sim_items, vars = items, nsim = 20, seed = 1)
  expect_s3_class(r, "nn_reduction")
  expect_true(r$kept >= 1 && r$kept < length(items))
  expect_false(any(items %in% names(r$data)))
  expect_true(all(r$new %in% names(r$data)))
  r3 <- reduce_inputs(sim_items, vars = items, n_components = 3, nsim = 5)
  expect_equal(r3$kept, 3L)
  sc <- list(claim = items[1:6], evidence = items[7:12], reasoning = items[13:18])
  r2 <- reduce_inputs(sim_items[items], method = "scales", scales = sc)
  expect_equal(r2$data$claim, sim_items$claim)
  expect_true(all(r2$alpha > 0.8))
  expect_output(print(r2), "alpha")
})

test_that("small samples get the maximum-inputs note", {
  items <- grep("^(cl|ev|re)[0-9]", names(sim_items), value = TRUE)
  d <- sim_items[1:120, c(items, "true_profile")]
  s <- suggest_architecture(true_profile ~ ., d)
  expect_true(any(grepl("at most", s$notes)))
})
