## Registry of references and rules used by nnsizer.
##
## Every rule carries the source, the page and the original statement, and a
## `status`. Since 0.3.0 every rule is "verified": its statement was read in
## the source it is cited to (full text, the published abstract or, for the
## gap rule, the documentation of the function that implements it). Rules
## known only from secondary sources were removed.

.nn_refs <- function() {
  ref <- function(key, citation, checked) {
    data.frame(key = key, citation = citation, checked = checked,
               stringsAsFactors = FALSE)
  }
  rbind(
    ref("hornik1989",
        "Hornik, K., Stinchcombe, M., & White, H. (1989). Multilayer feedforward networks are universal approximators. Neural Networks, 2(5), 359-366. doi:10.1016/0893-6080(89)90020-8",
        "Volume, issue, pages and DOI: Crossref record."),
    ref("heaton2017",
        "Heaton, J. (2017, June 1). The number of hidden layers. Heaton Research. https://www.heatonresearch.com/2017/06/01/hidden-layers.html",
        "Blog post; the quoted rules were read on the page itself."),
    ref("huang2003",
        "Huang, G.-B. (2003). Learning capability and storage capacity of two-hidden-layer feedforward networks. IEEE Transactions on Neural Networks, 14(2), 274-281. doi:10.1109/TNN.2003.809401",
        "Volume, issue, pages and DOI: Scilit record."),
    ref("baum1989",
        "Baum, E. B., & Haussler, D. (1989). What size net gives valid generalization? Neural Computation, 1(1), 151-160. doi:10.1162/neco.1989.1.1.151",
        "Volume, pages and DOI: ML Anthology record; issue 1 is part of the DOI."),
    ref("alwosheel2018",
        "Alwosheel, A., van Cranenburgh, S., & Chorus, C. G. (2018). Is your dataset big enough? Sample size requirements when using artificial neural networks for discrete choice analysis. Journal of Choice Modelling, 28, 167-182. doi:10.1016/j.jocm.2018.07.002",
        "Volume, pages and DOI: RePEc record."),
    ref("vanderploeg2014",
        "van der Ploeg, T., Austin, P. C., & Steyerberg, E. W. (2014). Modern modelling techniques are data hungry: A simulation study for predicting dichotomous endpoints. BMC Medical Research Methodology, 14, 137. doi:10.1186/1471-2288-14-137",
        "Volume, article number and DOI: PubMed Central record."),
    ref("stathakis2009",
        "Stathakis, D. (2009). How many hidden layers and nodes? International Journal of Remote Sensing, 30(8), 2133-2147. doi:10.1080/01431160802549278",
        "Volume, issue, pages and DOI: Scilit record; the quoted sentence on the JRC repository page."),
    ref("chen2021",
        "Chen, Y., & Yang, Y. (2021). The one standard error rule for model selection: Does it work? Stats, 4(4), 868-892. doi:10.3390/stats4040051",
        "Volume, issue, pages, DOI and abstract: the open-access article page (MDPI)."),
    ref("fraley1998",
        "Fraley, C., & Raftery, A. E. (1998). How many clusters? Which clustering method? Answers via model-based cluster analysis. The Computer Journal, 41(8), 578-588.",
        "Volume, issue and pages: the article PDF on the second author's site. DOI left out because it could not be confirmed."),
    ref("fraley2002",
        "Fraley, C., & Raftery, A. E. (2002). Model-based clustering, discriminant analysis, and density estimation. Journal of the American Statistical Association, 97(458), 611-631.",
        "Volume, issue and first page: the article PDF on the second author's site; pages 611-631: the reference lists of Scrucca et al. (2016) and of the mclust help pages. DOI left out because it could not be confirmed."),
    ref("scrucca2016",
        "Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016). mclust 5: Clustering, classification and density estimation using Gaussian finite mixture models. The R Journal, 8(1), 289-317. doi:10.32614/RJ-2016-021",
        "Volume, issue, pages and DOI: The R Journal article page."),
    ref("nylund2007",
        "Nylund, K. L., Asparouhov, T., & Muthen, B. O. (2007). Deciding on the number of classes in latent class analysis and growth mixture modeling: A Monte Carlo simulation study. Structural Equation Modeling, 14(4), 535-569. doi:10.1080/10705510701575396",
        "Volume, issue, pages, DOI and abstract: ERIC record EJ780617."),
    ref("tibshirani2001",
        "Tibshirani, R., Walther, G., & Hastie, T. (2001). Estimating the number of clusters in a data set via the gap statistic. Journal of the Royal Statistical Society: Series B, 63(2), 411-423. doi:10.1111/1467-9868.00293",
        "Volume, issue, pages, DOI and abstract: RePEc record."),
    ref("maechler2023",
        "Maechler, M., Rousseeuw, P., Struyf, A., Hubert, M., & Hornik, K. (2023). cluster: Cluster analysis basics and extensions (R package version 2.1.6). https://CRAN.R-project.org/package=cluster",
        "citation('cluster') and the clusGap help page in the installed package."),
    ref("rousseeuw1987",
        "Rousseeuw, P. J. (1987). Silhouettes: A graphical aid to the interpretation and validation of cluster analysis. Journal of Computational and Applied Mathematics, 20, 53-65. doi:10.1016/0377-0427(87)90125-7",
        "DOI: MaRDI portal; volume and pages: the silhouette help page of the cluster package, which the author co-maintains."),
    ref("calinski1974",
        "Calinski, T., & Harabasz, J. (1974). A dendrite method for cluster analysis. Communications in Statistics, 3(1), 1-27. doi:10.1080/03610927408827101",
        "Volume, issue, pages and DOI: Communications in Statistics bibliography (University of Utah)."),
    ref("horn1965",
        "Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. Psychometrika, 30(2), 179-185. doi:10.1007/BF02289447",
        "Volume, issue, pages and DOI: RePEc record."),
    ref("hubert1985",
        "Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of Classification, 2(1), 193-218. doi:10.1007/BF01908075",
        "Volume, issue, pages and DOI: RePEc record.")
  )
}

.nn_rules <- function() {
  r <- function(id, role, label, formula, ref, page, quote, status, note = "") {
    data.frame(id = id, role = role, label = label, formula = formula,
               ref = ref, page = page, quote = quote, status = status,
               note = note, stringsAsFactors = FALSE)
  }
  rbind(
    r("one_layer", "layers",
      "One hidden layer is enough in principle",
      "start with 1 hidden layer; add neurons before adding layers",
      "hornik1989", "p. 359",
      "standard multilayer feedforward networks with as few as one hidden layer ... are capable of approximating any Borel measurable function from one finite dimensional space to another",
      "verified",
      "p. 363 adds that failures 'must arise from inadequate learning, insufficient numbers of hidden units' or a lack of a deterministic relation."),
    r("two_layers_rare", "layers",
      "More than two hidden layers are rarely needed",
      "do not suggest more than 2 hidden layers for tabular data",
      "heaton2017", "blog post (no page)",
      "Problems that require more than two hidden layers were rare prior to deep learning.",
      "verified", "Blog post, not peer reviewed."),
    r("heaton_between", "neurons",
      "Between output and input size (Heaton)",
      "h = round((n_out + n_in) / 2), the midpoint of [n_out, n_in]",
      "heaton2017", "blog post (no page)",
      "The number of hidden neurons should be between the size of the input layer and the size of the output layer.",
      "verified",
      "The rule gives a range; nnsizer takes its midpoint as the candidate."),
    r("heaton_two_thirds", "neurons",
      "2/3 of inputs plus outputs (Heaton)",
      "h = ceiling(2/3 * n_in) + n_out",
      "heaton2017", "blog post (no page)",
      "The number of hidden neurons should be 2/3 the size of the input layer, plus the size of the output layer.",
      "verified"),
    r("heaton_cap", "cap",
      "Fewer than twice the inputs (Heaton)",
      "h < 2 * n_in",
      "heaton2017", "blog post (no page)",
      "The number of hidden neurons should be less than twice the size of the input layer.",
      "verified", "Used as an upper bound on every candidate."),
    r("huang_cap", "cap",
      "Memorisation bound for two hidden layers (Huang)",
      "total hidden neurons in a 2-layer net <= 2 * sqrt((m + 2) * N)",
      "huang2003", "p. 274 (abstract)",
      "two-hidden-layer feedforward networks (TLFNs) with 2*sqrt((m+2)N) (<<N) hidden neurons can learn any N distinct samples (x_i, t_i) with any arbitrarily small error, where m is the required number of output neurons.",
      "verified",
      "A network this large can memorise the training data, so it is an upper bound, not a suggestion."),
    r("sample_max_10x", "neurons",
      "Largest 1-layer net with n >= 10 x weights",
      "largest h with n >= 10 * W(h)",
      "baum1989", "p. 151 (abstract)",
      "if m >= O(W/e log N/e) random examples can be loaded on a feedforward network of linear threshold functions ... then one has confidence approaching certainty that the network will correctly classify a fraction 1 - e",
      "verified",
      "The factor 10 is the usual reading of W/e for e = 0.1; Baum and Haussler do not write the number 10. Alwosheel et al. (2018, p. 168) state the 10x rule and cite them."),
    r("sample_max_50x", "neurons",
      "Largest 1-layer net with n >= 50 x weights",
      "largest h with n >= 50 * W(h)",
      "alwosheel2018", "p. 167 (abstract); p. 175",
      "we advise to use a minimum sample size of fifty times the number of weights in the ANN",
      "verified",
      "Derived from discrete-choice data; treat it as a conservative bound."),
    r("ratio_10x", "sample_size",
      "At least 10 observations per weight",
      "n >= 10 * W",
      "alwosheel2018", "p. 168",
      "the sample size needs to be at least a factor 10 times the number of weights in the network",
      "verified",
      "Alwosheel et al. attribute this rule to Abu-Mostafa (1995), Baum and Haussler (1989) and Haykin (2009)."),
    r("ratio_50x", "sample_size",
      "At least 50 observations per weight",
      "n >= 50 * W",
      "alwosheel2018", "p. 175",
      "the number of observations in a training dataset needs to be at least 50 times larger than the number of weights in the network",
      "verified"),
    r("data_hungry", "sample_size",
      "Neural networks need far more data than logistic regression",
      "warn when no candidate meets the 10x ratio",
      "vanderploeg2014", "p. 1 (abstract)",
      "Modern modelling techniques such as SVM, NN and RF may need over 10 times as many events per variable to achieve a stable AUC and a small optimism than classical modelling techniques such as LR.",
      "verified"),
    r("search_needed", "search",
      "No exact solution, so candidates must be tested",
      "compare candidates by cross-validation",
      "stathakis2009", "abstract",
      "Until today there exists no exact solution.",
      "verified"),
    r("one_se", "selection",
      "One-standard-error rule",
      "choose the smallest network whose CV error is within one SE of the best",
      "chen2021", "p. 868 (abstract)",
      "The popular \"One Standard Error Rule\" (1se rule) used with cross validation (CV) is to select the most parsimonious model whose prediction error is not much worse than the minimum CV error.",
      "verified",
      "The same abstract reports that 'in regression estimation or prediction, the 1se rule often performs worse' than plain CV, while it helps sparse variable selection. Use selection = 'best' for the lowest CV error."),
    r("no_hidden", "baseline",
      "No hidden layer (logistic or linear regression)",
      "h = 0: inputs connect straight to the outputs (nnet with skip = TRUE)",
      "vanderploeg2014", "p. 1 (abstract)",
      "Modern modelling techniques such as SVM, NN and RF may need over 10 times as many events per variable to achieve a stable AUC and a small optimism than classical modelling techniques such as LR.",
      "verified",
      "Kept as a baseline so the report shows whether a hidden layer adds anything over (multinomial) logistic or linear regression."),
    r("cat_bic", "categories",
      "Number of categories by mixture-model BIC",
      "fit Gaussian mixtures with k = 1..K (mclust); choose the k and covariance model with the highest BIC",
      "fraley1998", "p. 578 (abstract)",
      "The problems of determining the number of clusters and the clustering method are solved simultaneously by choosing the best model.",
      "verified",
      "The abstract also says 'Models are compared using an approximation to the Bayes factor based on the Bayesian information criterion (BIC)'."),
    r("cat_bic_lpa", "categories",
      "BIC is the best information criterion for latent classes",
      "prefer BIC over other information criteria",
      "nylund2007", "p. 535 (abstract)",
      "Whereas the Bayesian Information Criterion performed the best of the ICs, the bootstrap likelihood ratio test proved to be a very consistent indicator of classes across all of the models considered.",
      "verified",
      "Simulation study of latent class, factor mixture and growth mixture models."),
    r("cat_blrt", "categories",
      "Bootstrap likelihood ratio test (BLRT)",
      "test k against k + 1 classes in turn; stop at the first k whose test is not significant (mclustBootstrapLRT)",
      "nylund2007", "p. 535 (abstract)",
      "the bootstrap likelihood ratio test proved to be a very consistent indicator of classes across all of the models considered.",
      "verified", "Slow: each step refits the mixture on bootstrap samples."),
    r("cat_gap", "categories",
      "Gap statistic",
      "smallest k with Gap(k) >= Gap(k+1) - SE(k+1) (cluster::clusGap, d.power = 2, method 'Tibs2001SEmax')",
      "tibshirani2001", "p. 411 (abstract)",
      "We propose a method (the 'gap statistic') for estimating the number of clusters (groups) in a set of data. The technique uses the output of any clustering algorithm (e.g. K-means or hierarchical), comparing the change in within-cluster dispersion with that expected under an appropriate reference null distribution.",
      "verified",
      "Decision rule as documented for cluster::maxSE(method = 'Tibs2001SEmax') (Maechler et al., 2023, help page clusGap): 'the smallest k such that f(k) >= f(k+1) - s_{k+1}'. The gap statistic can choose k = 1 (no groups)."),
    r("cat_silhouette", "categories",
      "Average silhouette width",
      "k-means for k = 2..K; choose the k with the largest average silhouette width",
      "rousseeuw1987", "p. 53 (abstract)",
      "The average silhouette width provides an evaluation of clustering validity, and might be used to select an 'appropriate' number of clusters.",
      "verified", "Cannot choose k = 1."),
    r("cat_ch", "categories",
      "Calinski-Harabasz variance ratio",
      "k-means for k = 2..K; choose the k with the largest (B / (k - 1)) / (W / (n - k))",
      "calinski1974", "p. 1 (abstract)",
      "An informal indicator of the 'best number' of clusters is suggested. It is a 'variance ratio criterion' giving some insight into the structure of the points.",
      "verified", "Cannot choose k = 1."),
    r("cat_stability", "categories",
      "Stability of the classification (adjusted Rand index)",
      "refit the mixture on bootstrap samples and compare the classifications with the adjusted Rand index (1 = identical, about 0 = chance)",
      "hubert1985", "p. 193 (abstract)",
      "We begin by reviewing a well-known measure of partition correspondence often attributed to Rand (1971), discuss the issue of correcting this index for chance",
      "verified",
      "The index is the one implemented in mclust::adjustedRandIndex()."),
    r("red_parallel", "reduction",
      "Parallel analysis for the number of components",
      "keep components whose eigenvalue exceeds the mean eigenvalue of random normal data of the same size",
      "horn1965", "p. 179 (abstract)",
      "the rank for a sample matrix should be estimated by subtracting out the component in the latent roots which can be attributed to sampling error ... A procedure based on the generation of random variables is given for estimating the component which needs to be subtracted.",
      "verified")
  )
}

#' Rules and references used by nnsizer
#'
#' `nn_rules()` lists every rule the package can apply, with its role, the
#' formula as implemented, the source, the page and the original statement.
#' `nn_references()` returns the full citations and, in `checked`, where each
#' citation's details were checked and what is still unconfirmed.
#'
#' @param status Optional filter. Since version 0.3.0 every rule is
#'   `"verified"`: its statement was read in the source it is cited to.
#' @param role Optional filter on the role, e.g. `"neurons"`, `"categories"`
#'   or `"reduction"`.
#' @return A data frame.
#' @examples
#' nn_rules("verified")[, c("id", "formula", "ref", "page")]
#' nn_rules(role = "categories")[, c("id", "ref", "page")]
#' nn_references()
#' @export
nn_rules <- function(status = NULL, role = NULL) {
  x <- .nn_rules()
  if (!is.null(role)) x <- x[x$role %in% role, , drop = FALSE]
  if (!is.null(status)) {
    status <- match.arg(status, c("verified", "second-hand"))
    x <- x[x$status == status, , drop = FALSE]
  }
  rownames(x) <- NULL
  x
}

#' @rdname nn_rules
#' @param keys Optional character vector of reference keys.
#' @export
nn_references <- function(keys = NULL) {
  x <- .nn_refs()
  if (!is.null(keys)) x <- x[x$key %in% keys, , drop = FALSE]
  rownames(x) <- NULL
  x
}
