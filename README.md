<p>
  <a href="https://github.com/neo-metrics">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="man/figures/neo-metrics-logo-dark.svg">
      <img src="man/figures/neo-metrics-logo.svg" alt="neo-metrics" height="36">
    </picture>
  </a>
</p>

# nnsizer

Reference-based advice for sizing feed-forward neural networks on tabular
data in R, for classification or regression: how large a network the
sample can carry, whether a hidden layer adds anything over a model without
one, and, when the categories are not given, how many the data support.
Every recommendation cites its source with the page and the original
statement. The rules are a table that you can filter, extend with rules
from newer studies (`nn_rule()`), save and reload (`nn_rules_write()`,
`nn_rules_read()`).

## Installation

```r
# install.packages("remotes")
remotes::install_github("neo-metrics/nnsizer", build_vignettes = TRUE)
```

## Example

```r
library(nnsizer)

# Any data frame: suggest, cross-validate and choose in one call
cmp <- recommend_nn(mag ~ ., data = quakes, k = 5, repeats = 2, seed = 1)
cmp

# Add a rule from a newer study and use it alongside the built-in ones
r <- nn_rule("my_rule", "round(sqrt(n_in * n_out)) + 1",
             label = "Geometric mean plus one", cite = "Author (2027)",
             citation = "Author, A. (2027). Title. Journal, 1, 1-10.",
             page = "p. 3", quote = "The statement in the source.")
s <- suggest_architecture(mag ~ ., data = quakes, rules = rbind(nn_rules(), r))
```

A fuller workflow, where the categories must be found first:

```r
data(sim_items)   # simulated item scores, no categories yet

# 1. How many categories do the inputs support?
cats <- suggest_categories(sim_items, vars = c("claim", "evidence", "reasoning"),
                           seed = 1)
cats

# 2. Add them to the data (marked as derived from the inputs)
d <- add_levels(sim_items, cats)

# 3. Candidate architectures, sized by published rules and the sample
s <- suggest_architecture(level ~ claim + evidence + reasoning, data = d)
s

# 4. Compare the candidates and a model without a hidden layer
cmp <- compare_architectures(s, k = 5, repeats = 3, seed = 1)
cmp

# 5. Report with the choice, the reasons and the references
nn_report(cmp, file = "nn-report.md")
fit <- fit_recommended(cmp)   # final model on all data
```

With your own data, replace `sim_items` and the variable names. If the
categories come from an independent source (for example, standard-setting
judgements), use them directly and set `labels_from = FALSE` in
`suggest_architecture()`. See `vignette("nnsizer")` for the full workflow.

With many items, `reduce_inputs()` gives scale scores or principal
components (parallel analysis). IRT ability estimates from another package
can be used directly as inputs.

## What it checks

| Question | Criteria | Sources |
|---|---|---|
| How many categories? | Mixture-model BIC, bootstrap LRT, gap statistic, silhouette width, Calinski-Harabasz ratio; agreement between them; bootstrap stability (adjusted Rand index) | Fraley & Raftery (1998); Nylund et al. (2007); Tibshirani et al. (2001); Rousseeuw (1987); Calinski & Harabasz (1974); Hubert & Arabie (1985) |
| Are the categories circular? | Categories from `add_levels()`, declared with `labels_from`, or cut points on the total score | nnsizer's own check |
| How many inputs? | Parallel analysis or scale scores | Horn (1965) |
| How many hidden neurons? | Rules of thumb, capped by sample size | Hornik et al. (1989); Heaton (2017); Huang (2003) |
| Is the sample large enough? | 10 and 50 observations per weight | Alwosheel et al. (2018), citing Baum & Haussler (1989) |
| Does a network add anything? | Model without a hidden layer as baseline | van der Ploeg et al. (2014) |
| Which candidate? | Repeated k-fold cross-validation; one-standard-error rule as the choice, with the lowest-error model shown beside it | Stathakis (2009); Chen & Yang (2021) |

`nn_rules()` lists every rule with the original statement and page. Every
statement was read in the source it is cited to; rules known only from
secondary sources were removed in version 0.3.0. `nn_references()$checked`
says where each citation was checked.

## Limits of version 0.4.1

- Cross-validation covers networks with at most one hidden layer (`nnet`).
  Two-layer candidates are sized and checked but not trained.
- The one-standard-error rule (the default `selection`) favours small
  networks. Chen & Yang (2021) report that it often predicts worse than plain
  cross-validation. nnsizer therefore always marks the lowest-error model and,
  when the two differ, names both with the size of the difference;
  `selection = "best"` makes the lowest-error model the choice.
- The gap-statistic decision rule is quoted from the `cluster` package
  documentation (Maechler et al., 2023), which implements Tibshirani et al.
  (2001). The page of the rule in the original paper was not checked.
- Fraley & Raftery (1998, 2002) are cited without a DOI, because no DOI
  could be confirmed for them.
- The circularity check cannot see how categories were made outside
  `nnsizer` unless they are cut points on the total of the inputs; declare
  it with `labels_from`.

## References

The full list, with where each citation was checked, is in
`nn_references()`. The statements and pages behind each rule are in
`nn_rules()`.

- Alwosheel, A., van Cranenburgh, S., & Chorus, C. G. (2018). Is your dataset big enough? Sample size requirements when using artificial neural networks for discrete choice analysis. Journal of Choice Modelling, 28, 167-182. doi:10.1016/j.jocm.2018.07.002
- Baum, E. B., & Haussler, D. (1989). What size net gives valid generalization? Neural Computation, 1(1), 151-160. doi:10.1162/neco.1989.1.1.151
- Calinski, T., & Harabasz, J. (1974). A dendrite method for cluster analysis. Communications in Statistics, 3(1), 1-27. doi:10.1080/03610927408827101
- Chen, Y., & Yang, Y. (2021). The one standard error rule for model selection: Does it work? Stats, 4(4), 868-892. doi:10.3390/stats4040051
- Fraley, C., & Raftery, A. E. (1998). How many clusters? Which clustering method? Answers via model-based cluster analysis. The Computer Journal, 41(8), 578-588.
- Fraley, C., & Raftery, A. E. (2002). Model-based clustering, discriminant analysis, and density estimation. Journal of the American Statistical Association, 97(458), 611-631.
- Heaton, J. (2017, June 1). The number of hidden layers. Heaton Research. https://www.heatonresearch.com/2017/06/01/hidden-layers.html
- Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. Psychometrika, 30(2), 179-185. doi:10.1007/BF02289447
- Hornik, K., Stinchcombe, M., & White, H. (1989). Multilayer feedforward networks are universal approximators. Neural Networks, 2(5), 359-366. doi:10.1016/0893-6080(89)90020-8
- Huang, G.-B. (2003). Learning capability and storage capacity of two-hidden-layer feedforward networks. IEEE Transactions on Neural Networks, 14(2), 274-281. doi:10.1109/TNN.2003.809401
- Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of Classification, 2(1), 193-218. doi:10.1007/BF01908075
- Maechler, M., Rousseeuw, P., Struyf, A., Hubert, M., & Hornik, K. (2023). cluster: Cluster analysis basics and extensions (R package version 2.1.6). https://CRAN.R-project.org/package=cluster
- Nylund, K. L., Asparouhov, T., & Muthen, B. O. (2007). Deciding on the number of classes in latent class analysis and growth mixture modeling: A Monte Carlo simulation study. Structural Equation Modeling, 14(4), 535-569. doi:10.1080/10705510701575396
- Rousseeuw, P. J. (1987). Silhouettes: A graphical aid to the interpretation and validation of cluster analysis. Journal of Computational and Applied Mathematics, 20, 53-65. doi:10.1016/0377-0427(87)90125-7
- Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016). mclust 5: Clustering, classification and density estimation using Gaussian finite mixture models. The R Journal, 8(1), 289-317. doi:10.32614/RJ-2016-021
- Stathakis, D. (2009). How many hidden layers and nodes? International Journal of Remote Sensing, 30(8), 2133-2147. doi:10.1080/01431160802549278
- Tibshirani, R., Walther, G., & Hastie, T. (2001). Estimating the number of clusters in a data set via the gap statistic. Journal of the Royal Statistical Society: Series B, 63(2), 411-423. doi:10.1111/1467-9868.00293
- van der Ploeg, T., Austin, P. C., & Steyerberg, E. W. (2014). Modern modelling techniques are data hungry: A simulation study for predicting dichotomous endpoints. BMC Medical Research Methodology, 14, 137. doi:10.1186/1471-2288-14-137

## License

GPL (>= 3)
