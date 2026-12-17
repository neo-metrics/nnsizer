# Simulated assessment data: three latent ability estimates (theta) from a
# multidimensional IRT model and a three-level performance category.
set.seed(20261217)
n <- 500
R <- matrix(c(1, .6, .5, .6, 1, .55, .5, .55, 1), 3)
theta <- MASS::mvrnorm(n, rep(0, 3), R)
colnames(theta) <- c("theta_claim", "theta_evidence", "theta_reasoning")
composite <- 0.3 * theta[, 1] + 0.3 * theta[, 2] + 0.4 * theta[, 3] +
  0.25 * theta[, 2] * theta[, 3] + rnorm(n, 0, 0.35)
level <- cut(composite, quantile(composite, c(0, .3, .75, 1)),
             labels = c("Low", "Medium", "High"), include.lowest = TRUE)
sim_assessment <- data.frame(round(theta, 3),
                             gender = factor(sample(c("F", "M"), n, TRUE, c(.6, .4))),
                             level = level)
save(sim_assessment, file = "data/sim_assessment.rda", compress = "xz")
