# nnsizer 0.5.0

* The rules are now a table that drives the candidates: rules with role
  `"neurons"` carry an R expression (new column `expr`) that
  `suggest_architecture()` evaluates. New argument `rules` in
  `suggest_architecture()` takes a filtered or extended table.
* New `nn_rule()` defines a rule from a newer study or another field, with
  its citation, page and statement. Reports cite it and mark it as added by
  the user.
* New `nn_rules_write()` and `nn_rules_read()` save a rule table to CSV and
  read it back with checks, so a team can keep its own version of the rules.
* `nn_rules()` gains columns `source`, `checked_on`, `citation` and `cite`,
  and an attribute with the date the built-in rules were last checked. The
  report states which rule table it used.
* The caps `heaton_cap` and `huang_cap` apply only when they are in the
  rule table, so they can be switched off by filtering.
* `nn_rules(status = "second-hand")` is replaced by `status = "user"`.
* DESCRIPTION: general wording (any tabular classification or regression
  data), URL and BugReports fields.

# nnsizer 0.4.1

* Clearer "Chosen" text in `print()` and `nn_report()`. When the model
  without a hidden layer is kept although a network with fewer weights is
  within one standard error, that network is now named with its number of
  weights, and it is no longer described as a second, separate network when
  it is the lowest-error model itself. Each fact is stated once.

# nnsizer 0.4.0

* The one-standard-error rule stays the default choice, and the model with the
  lowest cross-validated error is now always shown next to it: a
  `lowest_error` column in the results, a `*` in `print()` and a "Lowest
  error" column in `nn_report()`.
* When the two differ, `print()` and the report name both models, give their
  mean metric and the difference against one standard error, and cite Chen &
  Yang (2021, p. 868) on the weaker predictions of the one-standard-error
  rule. The methods paragraph reports the lowest-error model for comparison.
  `selection = "best"` is still available.

# nnsizer 0.3.0

* Only sources that could be read and checked are used. Every rule in
  `nn_rules()` now has status "verified".
* The one-standard-error rule is now cited to Chen & Yang (2021, Stats, 4(4),
  868-892, p. 868), whose text could be read, in place of Hastie et al. (2009),
  which could not. The rule itself is unchanged. Its note adds that Chen and
  Yang found it often predicts worse than plain cross-validation.
* The gap-statistic decision rule is quoted from the `cluster` package
  documentation (Maechler et al., 2023), added to `nn_references()`.
* Removed the rules known only from secondary sources (Sheela & Deepa, 2013;
  Chow et al.; the Huang, 2003, two-layer split) and their references.
* Breaking change: the `include_second_hand` argument of
  `suggest_architecture()` and `recommend_nn()` is removed. Default
  candidates and choices are unchanged.
* Fraley & Raftery (1998, 2002) are cited without a DOI, since none could be
  confirmed. Hornik et al. (1989) and Rousseeuw (1987) details confirmed.

# nnsizer 0.2.2

* Every citation was checked against an outside record (publisher page, the
  author's PDF, RePEc, ERIC, PubMed Central or a journal bibliography).
  `nn_references()` gains a `checked` column that says where, and what is
  still unconfirmed.
* Stathakis (2009) now has its volume and pages (30(8), 2133-2147).
* The review cited for the Chow et al. formula is now named in full
  (Yotov et al., 2023, Mathematics, 11(1), 217).
* The one-standard-error rule is cited at p. 244 of Hastie et al. (2009). The
  page and wording match a published quotation, but the book itself could not
  be opened, so the rule stays marked as second-hand.
* The gap-statistic decision rule is now quoted in the rule's note.

# nnsizer 0.2.1

* `compare_architectures()` lists models by hidden size (0, 1, 2, ...) rather
  than by number of weights. The choice still uses the number of weights.
* The candidate table in `print()` and `nn_report()` says why a candidate is
  not cross-validated (2 x inputs or more, too few observations per weight, or
  two hidden layers), and a note explains the Heaton (2017) cap.
* A note explains when one hidden neuron has as many weights as, or fewer
  than, the model without a hidden layer.

# nnsizer 0.2.0

* General-purpose for measurement data: any numeric inputs (item scores,
  ability estimates, other features), with no assumption about the test
  design.
* New `suggest_categories()`: when no categories are given, suggests how
  many the inputs support from mixture-model BIC, the gap statistic, the
  average silhouette width, the Calinski-Harabasz ratio and (optionally) the
  bootstrap likelihood ratio test, reports how far they agree, classifies
  the cases with a Gaussian mixture model and checks the stability of that
  classification by bootstrap (adjusted Rand index). `nn_report()` writes a
  report for it.
* New `add_levels()`: adds the categories to the data and marks them as
  derived from the inputs.
* Circularity check: `suggest_architecture()` flags categories made by
  `add_levels()`, declared with `labels_from`, or that are cut points on the
  total of the numeric inputs. The printouts, the report and the draft
  methods text then describe accuracy as agreement with the classification
  rule, not as evidence of validity.
* New `reduce_inputs()`: scale scores (with Cronbach's alpha) or principal
  components with Horn's parallel analysis.
* A model without a hidden layer (logistic, multinomial logistic or linear
  regression) is now compared with the networks by default
  (`baseline = TRUE`), so the report shows whether a hidden layer adds
  anything. `count_weights()` accepts `hidden = 0`.
* A note says how many inputs the sample can support when even one hidden
  neuron is too many.
* New data set `sim_items`; the vignette is rewritten for a measurement
  audience and notes what Applied Psychological Measurement asks of
  software and simulation papers.
* `nn_rules()` gains a `role` filter.

# nnsizer 0.1.1

* Fits converge far more often: defaults are now `maxit = 2000` and
  `decay = 0.001`, and a fit that stops at `maxit` is continued from its
  weights up to `retries = 2` more times.
* `compare_architectures()` flags candidates that converge in fewer than
  `min_converged` (default 90%) of fits, in the printout and the report, and
  can stop them from being chosen with `drop_unconverged = TRUE`.
* Clearer wording when the smallest candidate is chosen.

# nnsizer 0.1.0

* First version.
