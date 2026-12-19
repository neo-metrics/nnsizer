#' nnsizer: reference-based architecture advice for neural networks
#'
#' Start with [suggest_architecture()] to get candidate architectures from
#' published rules and a sample-size check, compare them with
#' [compare_architectures()] (or do both with [recommend_nn()]), and write a
#' report with [nn_report()]. [nn_rules()] lists every rule with its source,
#' page and original statement. The rules are a table: add a rule from a
#' newer study with [nn_rule()], drop one by filtering, and keep your own
#' version with [nn_rules_write()] and [nn_rules_read()].
#'
#' When the data have no categories yet, [suggest_categories()] asks how many
#' groups the inputs support under several published criteria and
#' [add_levels()] adds them, marked as derived from the inputs so that the
#' later steps flag the circularity. [reduce_inputs()] turns many items into
#' fewer inputs when the sample cannot support one input per item.
#'
#' @keywords internal
#' @importFrom mclust Mclust mclustBIC mclustBootstrapLRT adjustedRandIndex mclust.options
"_PACKAGE"

#' Simulated assessment data
#'
#' Five hundred simulated students with three correlated latent ability
#' estimates (theta) and a three-level performance category, in the style of
#' classifying argumentation performance levels from multidimensional IRT
#' scores. The level depends on a weighted sum of the thetas plus an
#' interaction and noise. The script is in `data-raw/sim_assessment.R` of the
#' package source.
#'
#' @format A data frame with 500 rows and 5 columns:
#' \describe{
#'   \item{theta_claim, theta_evidence, theta_reasoning}{Simulated ability estimates.}
#'   \item{gender}{Factor, F or M (unrelated to the level).}
#'   \item{level}{Factor: Low, Medium, High.}
#' }
#' @examples
#' table(sim_assessment$level)
"sim_assessment"

#' Simulated item responses with latent profiles
#'
#' Eight hundred simulated respondents answering 18 five-point items, six
#' for each of three dimensions (`cl`, `ev`, `re`), with three latent
#' profiles: low on all dimensions, high on the first two but low on the
#' third, and high on all. The profiles differ in shape as well as level, so
#' they are not just cut points on the total score. The data also hold the
#' mean of each dimension's items and the true profile, which is given only
#' to check methods and would not be known in practice. The script is in
#' `data-raw/sim_items.R` of the package source.
#'
#' @format A data frame with 800 rows and 22 columns:
#' \describe{
#'   \item{cl1, cl2, cl3, cl4, cl5, cl6}{Items of the first dimension, scored 1 to 5.}
#'   \item{ev1, ev2, ev3, ev4, ev5, ev6}{Items of the second dimension.}
#'   \item{re1, re2, re3, re4, re5, re6}{Items of the third dimension.}
#'   \item{claim, evidence, reasoning}{Mean of each dimension's six items.}
#'   \item{true_profile}{Factor P1, P2, P3: the simulated profile.}
#' }
#' @examples
#' table(sim_items$true_profile)
"sim_items"
