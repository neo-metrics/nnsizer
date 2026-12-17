test_that("cross-validation runs for classification and picks a candidate", {
  s <- suggest_architecture(Species ~ ., iris)
  cmp <- compare_architectures(s, k = 3, repeats = 1, nstart = 1, seed = 1)
  expect_s3_class(cmp, "nn_comparison")
  expect_equal(sum(cmp$results$chosen), 1L)
  expect_true(all(cmp$results$mean > 0.5))
  expect_output(print(cmp), "Chosen")
  fit <- fit_recommended(cmp)
  pr <- predict(fit, iris)
  expect_true(mean(pr == iris$Species) > 0.8)
  expect_equal(dim(predict(fit, iris, type = "prob")), c(150L, 3L))
})

test_that("cross-validation works for regression and binary tasks", {
  cmp <- recommend_nn(mpg ~ wt + hp, mtcars, k = 3, repeats = 1, nstart = 1, seed = 2)
  expect_equal(cmp$metric, "rmse")
  expect_true(all(is.finite(cmp$results$mean)))
  pr <- predict(fit_recommended(cmp), mtcars)
  expect_length(pr, 32)
  bin <- transform(iris[51:150, ], Species = droplevels(Species))
  cmp2 <- recommend_nn(Species ~ ., bin, k = 3, repeats = 1, nstart = 1, seed = 3,
                       metric = "logloss")
  expect_equal(cmp2$metric, "logloss")
  expect_equal(levels(predict(fit_recommended(cmp2), bin)), levels(bin$Species))
})

test_that("report lists choice and references", {
  cmp <- recommend_nn(level ~ ., sim_assessment, k = 3, repeats = 1, nstart = 1, seed = 4)
  rep <- nn_report(cmp)
  expect_true(any(grepl("Recommendation", rep)))
  expect_true(any(grepl("Alwosheel", rep)))
  expect_true(any(grepl("p. 175", rep)))
  f <- tempfile(fileext = ".md")
  nn_report(cmp, file = f)
  expect_true(file.exists(f))
  txt <- nn_report(suggest_architecture(Species ~ ., iris), format = "text")
  expect_false(any(grepl("`", txt)))
})

test_that("default settings converge on sim_assessment and iris", {
  s <- suggest_architecture(level ~ ., sim_assessment)
  cmp <- compare_architectures(s, k = 5, repeats = 1, seed = 1)
  expect_true(all(cmp$results$converged >= 0.9))
  expect_false(any(cmp$results$low_convergence))
  cmp2 <- compare_architectures(suggest_architecture(Species ~ ., iris),
                                k = 5, repeats = 1, seed = 1)
  expect_true(all(cmp2$results$converged >= 0.9))
})

test_that("low convergence is flagged and can block the choice", {
  s <- suggest_architecture(level ~ ., sim_assessment)
  cmp <- compare_architectures(s, k = 3, repeats = 1, seed = 1, decay = 0,
                               maxit = 5, retries = 0, nstart = 1,
                               drop_unconverged = TRUE)
  expect_true(any(cmp$results$low_convergence))
  expect_output(print(cmp), "Warning")
  expect_true(any(grepl("Convergence warning", nn_report(cmp))))
})

test_that("choice sentence fits when the smallest candidate wins", {
  cmp <- recommend_nn(Species ~ ., iris, k = 3, repeats = 1, seed = 1)
  if (cmp$chosen == cmp$results$hidden[which.min(cmp$results$n_weights)]) {
    expect_false(grepl("no smaller model", nnsizer:::.choice_sentence(cmp)))
  } else {
    succeed()
  }
})

test_that("the model without a hidden layer is compared and can be fitted", {
  cmp <- recommend_nn(Species ~ ., iris, k = 3, repeats = 1, seed = 1)
  expect_true("0" %in% cmp$results$hidden)
  expect_match(nnsizer:::.choice_sentence(cmp), "without a hidden layer|no hidden layer")
  fit0 <- fit_recommended(cmp, hidden = 0)
  expect_equal(length(fit0$model$wts), count_weights(4, 0, 3))
  expect_true(mean(predict(fit0, iris) == iris$Species) > 0.9)
  expect_true(any(grepl("multinomial logistic regression", nn_report(cmp))))
})

test_that("prefer_baseline picks the model without a hidden layer when it is within one SE", {
  s <- suggest_architecture(level ~ ., sim_assessment)
  a <- compare_architectures(s, k = 5, repeats = 2, seed = 2026)
  b <- compare_architectures(s, k = 5, repeats = 2, seed = 2026, prefer_baseline = FALSE)
  r <- a$results
  within <- r$mean_error[r$hidden == "0"] <= a$limit
  if (within) {
    expect_equal(a$chosen, "0")
    expect_match(nnsizer:::.choice_sentence(a), "prefer")
  }
  expect_equal(b$chosen, b$results$hidden[b$results$mean_error <= b$limit][
    which.min(b$results$n_weights[b$results$mean_error <= b$limit])])
})

test_that("comparison rows are ordered by hidden size", {
  s <- suggest_architecture(level ~ ., data = sim_assessment, labels_from = FALSE)
  r <- compare_architectures(s, k = 3, repeats = 1, seed = 1)
  h <- as.integer(r$results$hidden)
  expect_identical(h, sort(h))
  expect_true(r$results$hidden[1] == "0")
})

test_that("the lowest-error model is marked and named when it differs", {
  s <- suggest_architecture(Species ~ ., iris)
  cmp <- compare_architectures(s, k = 3, repeats = 1, nstart = 1, seed = 1)
  expect_equal(sum(cmp$results$lowest_error), 1L)
  expect_equal(cmp$results$hidden[cmp$results$lowest_error], cmp$best)
  expect_output(print(cmp), "lowest cross-validated error")
  if (cmp$chosen == cmp$best) expect_null(nnsizer:::.best_note(cmp))
  # force a disagreement to check the note and the report
  alt <- setdiff(cmp$results$hidden, cmp$best)[1]
  cmp2 <- cmp
  cmp2$chosen <- alt
  cmp2$results$chosen <- cmp2$results$hidden == alt
  note <- nnsizer:::.best_note(cmp2)
  expect_match(note, "selection = \"best\"", fixed = TRUE)
  expect_match(note, "Chen & Yang (2021, p. 868)", fixed = TRUE)
  rep <- nn_report(cmp2)
  expect_true(any(grepl("Lowest error", rep)))
  expect_true(any(grepl("reported for comparison", rep)))
  cmp3 <- compare_architectures(s, k = 3, repeats = 1, nstart = 1, seed = 1,
                                selection = "best")
  expect_null(nnsizer:::.best_note(cmp3))
  expect_equal(cmp3$chosen, cmp3$best)
})

test_that("the choice sentence names each model once and does not repeat itself", {
  cmp <- recommend_nn(Species ~ ., iris, k = 3, repeats = 1, nstart = 1, seed = 1)
  r <- cmp$results
  # baseline chosen, a smaller network has the lowest error
  cmp$chosen <- "0"; cmp$best <- "1"
  cmp$results$chosen <- r$hidden == "0"
  cmp$results$lowest_error <- r$hidden == "1"
  cmp$limit <- max(r$mean_error) + 1
  txt <- nnsizer:::.choice_sentence(cmp)
  expect_match(txt, "The lowest error was with 1 neuron", fixed = TRUE)
  expect_match(txt, "That network has fewer weights", fixed = TRUE)
  expect_false(grepl("A smaller network", txt, fixed = TRUE))
  expect_equal(lengths(regmatches(txt, gregexpr("prefer_baseline", txt))), 1L)
  # baseline has the lowest error, a smaller network is within one SE
  cmp$best <- "0"; cmp$results$lowest_error <- r$hidden == "0"
  txt2 <- nnsizer:::.choice_sentence(cmp)
  expect_match(txt2, "It had the lowest cross-validated error.", fixed = TRUE)
  expect_match(txt2, "The network with 1 neuron (11 weights) has fewer weights", fixed = TRUE)
  # selection = "best"
  cmp$selection <- "best"
  expect_match(nnsizer:::.choice_sentence(cmp), "selection = \"best\"", fixed = TRUE)
})
