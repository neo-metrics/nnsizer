test_that("count_weights matches nnet", {
  expect_equal(count_weights(4, 5, 3), 43L)
  fit <- nnet::nnet(Species ~ ., iris, size = 5, trace = FALSE)
  expect_equal(count_weights(4, 5, 3), length(fit$wts))
  expect_equal(count_weights(10, c(8, 4), 1), (10 + 1) * 8 + (8 + 1) * 4 + (4 + 1) * 1)
  expect_equal(count_weights(3, 0, 1), 4L)
  expect_equal(count_weights(4, 0, 3), 15L)
  expect_error(count_weights(3, -1, 1))
})

test_that("profile encodes factors like nnet and detects task type", {
  p <- nn_profile(Species ~ ., iris)
  expect_equal(p$type, "multiclass")
  expect_equal(p$n_in, 4L)
  expect_equal(p$n_out, 3L)
  p2 <- nn_profile(level ~ ., sim_assessment)
  expect_equal(p2$n_in, 4L)  # three thetas + one gender dummy
  fit <- nnet::nnet(level ~ ., sim_assessment, size = 2, trace = FALSE)
  expect_equal(count_weights(p2$n_in, 2, p2$n_out), length(fit$wts))
  p3 <- nn_profile(mpg ~ ., mtcars)
  expect_equal(p3$type, "regression")
  expect_equal(p3$n_out, 1L)
  bin <- transform(iris[51:150, ], Species = droplevels(Species))
  expect_equal(nn_profile(Species ~ ., bin)$type, "binary")
})

test_that("sample-size check uses 10x and 50x", {
  s <- check_sample_size(150, c(10, 15, 43))
  expect_equal(s$meets_10x, c(TRUE, TRUE, FALSE))
  expect_equal(s$meets_50x, c(FALSE, FALSE, FALSE))
  h <- nnsizer:::.max_hidden_for_ratio(1000, 4, 3, 10)
  expect_true(count_weights(4, h, 3) * 10 <= 1000)
  expect_true(count_weights(4, h + 1, 3) * 10 > 1000)
})

test_that("suggestions carry verified sources only by default", {
  s <- suggest_architecture(Species ~ ., iris)
  expect_s3_class(s, "nn_suggestion")
  expect_true(all(s$candidates$status %in% c("verified", "user/baseline")))
  expect_true("0" %in% s$candidates$hidden)
  expect_false("0" %in% suggest_architecture(Species ~ ., iris, baseline = FALSE)$candidates$hidden)
  expect_true(any(s$candidates$evaluate))
  s2 <- suggest_architecture(Species ~ ., iris, extra = list(c(6, 3)))
  expect_true(any(s2$candidates$layers == 2))
  expect_false(any(s2$candidates$evaluate[s2$candidates$layers == 2]))
  expect_output(print(s), "Candidate architectures")
})

test_that("small samples trigger the data-hungry warning", {
  s <- suggest_architecture(mpg ~ ., mtcars)
  expect_true(any(grepl("van der Ploeg", s$notes)))
})

test_that("rules registry has page and quote for every rule", {
  r <- nn_rules()
  expect_true(all(nzchar(r$page)))
  expect_true(all(nzchar(r$quote)))
  expect_true(all(r$ref %in% nn_references()$key))
  expect_true(all(nn_rules("verified")$status == "verified"))
})

test_that("candidates not cross-validated carry a reason", {
  set.seed(3)
  d <- data.frame(x1 = rnorm(800), x2 = rnorm(800))
  d$y <- factor(cut(d$x1 + d$x2, 3, labels = c("a", "b", "c")))
  s <- suggest_architecture(y ~ ., data = d, labels_from = FALSE)
  tab <- s$candidates
  expect_true(all(tab$cv_reason[tab$evaluate] == ""))
  expect_true(all(nzchar(tab$cv_reason[!tab$evaluate])))
  capped <- tab$layers == 1 & as.integer(tab$hidden) >= 4
  expect_true(all(tab$cv_reason[capped] == "2 x inputs or more"))
  expect_true(any(grepl("twice the number of inputs", s$notes)))
  expect_true(any(grepl("as many weights as the model without a hidden layer", s$notes)))
  out <- capture.output(print(s))
  expect_true(any(grepl("Not cross-validated: \\[a\\]", out)))
})

test_that("every reference says where it was checked", {
  refs <- nn_references()
  expect_true("checked" %in% names(refs))
  expect_true(all(nzchar(refs$checked)))
  expect_true(all(nn_rules()$ref %in% refs$key))
})

test_that("only rules verified in their cited source are used", {
  rl <- nn_rules()
  expect_true(all(rl$status == "verified"))
  expect_false(any(c("sheela_deepa", "chow", "huang_split") %in% rl$id))
  refs <- nn_references()
  expect_false(any(c("hastie2009", "sheela2013", "chow_review2023") %in% refs$key))
  expect_true(all(rl$ref %in% refs$key))
  expect_equal(rl$ref[rl$id == "one_se"], "chen2021")
  expect_error(suggest_architecture(Species ~ ., iris, include_second_hand = TRUE))
})

test_that("the gap rule's documentation source is a listed reference", {
  expect_true("maechler2023" %in% nn_references()$key)
  expect_match(nn_rules()$note[nn_rules()$id == "cat_gap"], "Maechler et al., 2023")
})
