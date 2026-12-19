test_that("built-in neuron rules reproduce the former hard-coded candidates", {
  s <- suggest_architecture(Species ~ ., iris)
  # iris: n_in = 4, n_out = 3, n = 150
  expect_true("4" %in% s$candidates$hidden)   # round((3 + 4) / 2) = 4 (R rounds 3.5 to 4)
  expect_true("6" %in% s$candidates$hidden)   # ceiling(2/3 * 4) + 3 = 6
  h10 <- nnsizer:::.max_hidden_for_ratio(150, 4, 3, 10)
  expect_equal(h10, 1L)                       # 15 obs/150 allow only W <= 15, i.e. 1 neuron (11 weights)
  expect_equal(nnsizer:::.eval_rule("max_hidden(10)", 4, 3, 150), h10)
  expect_equal(nnsizer:::.eval_rule("ceiling(2 / 3 * n_in) + n_out", 9, 2, 500), 8)
})

test_that("nn_rule adds a candidate that is cited in the report", {
  geo <- nn_rule("geo_mean", "n_in + n_out + 1",
                 label = "Sum of layer sizes plus one", cite = "Example (2027)",
                 citation = "Example, A. (2027). A rule. Journal, 1, 1-2.",
                 page = "p. 1", quote = "Use the sum plus one.")
  expect_equal(nrow(geo), 1L)
  expect_equal(geo$source, "user")
  rules <- rbind(nn_rules(), geo)
  x <- data.frame(matrix(rnorm(300 * 9), 300, 9))
  x$y <- factor(sample(c("a", "b", "c", "d"), 300, TRUE))
  s <- suggest_architecture(y ~ ., x, rules = rules)
  # n_in = 9, n_out = 4: 9 + 4 + 1 = 14 (no built-in rule gives 14)
  expect_equal(s$candidates$rules[s$candidates$hidden == "14"], "geo_mean")
  expect_equal(s$candidates$status[s$candidates$hidden == "14"], "user rule")
  expect_equal(s$candidates$cv_reason[s$candidates$hidden == "14"], "fewer than 10 obs. per weight")
  rep <- nn_report(s)
  expect_true(any(grepl("Example, A. (2027)", rep, fixed = TRUE)))
  expect_true(any(grepl("rule added by the user", rep, fixed = TRUE)))
  expect_true(any(grepl("plus 1 rule added by the user (geo_mean)", rep, fixed = TRUE)))
})

test_that("dropping rules removes their candidates and caps", {
  rules <- nn_rules()
  only_heaton <- rules[!rules$id %in% c("sample_max_10x", "sample_max_50x", "heaton_two_thirds"), ]
  s <- suggest_architecture(Species ~ ., iris, rules = only_heaton)
  expect_setequal(s$candidates$hidden, c("0", "1", "4"))
  rep <- nn_report(s)
  expect_true(any(grepl("3 built-in rule(s) were left out", rep, fixed = TRUE)))
  # without heaton_cap, a candidate of 2 x inputs or more can be cross-validated
  big <- nn_rule("big", "2 * n_in", label = "Big", cite = "Test (2000)",
                 citation = "Test, T. (2000). Test.")
  with_cap <- suggest_architecture(Species ~ ., iris, rules = rbind(rules, big), min_ratio = 1)
  no_cap <- suggest_architecture(Species ~ ., iris, min_ratio = 1,
                                 rules = rbind(rules[rules$id != "heaton_cap", ], big))
  expect_false(with_cap$candidates$evaluate[with_cap$candidates$hidden == "8"])
  expect_true(no_cap$candidates$evaluate[no_cap$candidates$hidden == "8"])
})

test_that("rule tables round-trip through CSV and are validated", {
  f <- tempfile(fileext = ".csv")
  geo <- nn_rule("geo_mean", "round(sqrt(n_in * n_out))", label = "Geometric mean",
                 cite = "Example (2027)", citation = "Example, A. (2027). A rule.")
  r <- rbind(nn_rules(), geo)
  nn_rules_write(r, f)
  back <- nn_rules_read(f)
  expect_equal(back$id, r$id)
  expect_equal(back$expr, r$expr)
  expect_equal(back$quote, r$quote)
  expect_equal(suggest_architecture(Species ~ ., iris, rules = back)$candidates$hidden,
               suggest_architecture(Species ~ ., iris, rules = r)$candidates$hidden)
  expect_error(nn_rule("bad id", "1", "x", "x", "x"), "letters")
  expect_error(nn_rule("smallest", "1", "x", "x", "x"), "reserved")
  expect_error(nn_rule("broken", "n_in +", "x", "x", "x"), "does not give")
  expect_error(suggest_architecture(Species ~ ., iris, rules = rbind(nn_rules(), geo, geo)), "unique")
  expect_error(suggest_architecture(Species ~ ., iris, rules = nn_rules()[, -5]), "lacks column")
  expect_error(nn_rule("noenv", "system('echo hi')", "x", "x", "x"), "not allowed")
  expect_error(nn_rule("nodata", "nrow(data)", "x", "x", "x"), "not allowed")
  expect_equal(nnsizer:::.eval_rule("min(max_hidden(10), 2 * n_in)", 4, 3, 1000),
               min(nnsizer:::.max_hidden_for_ratio(1000, 4, 3, 10), 8))
})

test_that("nn_rules exposes the date and filters by status", {
  r <- nn_rules()
  expect_match(attr(r, "registry_checked"), "^\\d{4}-\\d{2}-\\d{2}$")
  expect_true(all(r$source == "built-in"))
  expect_equal(nrow(nn_rules("user")), 0L)
  expect_true(all(nzchar(nn_rules(role = "neurons")$expr)))
})
