## Simulated item responses with three latent profiles (sim_items).
set.seed(20261217)
n <- 800
profile <- sample(1:3, n, replace = TRUE, prob = c(0.35, 0.40, 0.25))
mu <- rbind(c(-1.1, -1.1, -1.1),   # P1: low on all dimensions
            c(0.5, 0.4, -0.9),     # P2: high claim and evidence, low reasoning
            c(1.1, 1.1, 1.1))      # P3: high on all
S <- matrix(0.3, 3, 3); diag(S) <- 1; S <- S * 0.25
theta <- mu[profile, ] + MASS::mvrnorm(n, rep(0, 3), S)
items <- NULL
for (d in 1:3) for (i in 1:6) {
  latent <- 0.8 * theta[, d] + stats::rnorm(n, 0, 0.6)
  items <- cbind(items, findInterval(latent, c(-1.2, -0.4, 0.4, 1.2)) + 1L)
}
colnames(items) <- c(paste0("cl", 1:6), paste0("ev", 1:6), paste0("re", 1:6))
sim_items <- data.frame(items)
sim_items$claim <- rowMeans(items[, 1:6])
sim_items$evidence <- rowMeans(items[, 7:12])
sim_items$reasoning <- rowMeans(items[, 13:18])
sim_items$true_profile <- factor(paste0("P", profile))
save(sim_items, file = "data/sim_items.rda", compress = "xz")
