# Conditional-logit inference stress test
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
set.seed(5302027)
a <- readRDS("output/analysis.rds")
d <- a$choices %>% filter(post == 1)
ff <- d %>%
  distinct(firm, id) %>%
  count(firm) %>%
  filter(n >= 2)
selected <- sample(ff$firm, min(60, nrow(ff)))
d <- d %>%
  filter(firm %in% selected) %>%
  arrange(id, iso)
ix <- match(d$id, unique(d$id))
n <- max(ix)
firm <- d$firm[!duplicated(ix)]
fi <- match(firm, unique(firm))
G <- max(fi)
x <- d$share
vv <- names(coef(a$main[[2]]))
offset <- as.vector(as.matrix(d[vv]) %*% coef(a$main[[2]])) - coef(a$main[[2]])["share"] * x
sumset <- function(z) as.vector(rowsum(z, ix, reorder = FALSE))
moments <- function(b) {
  z <- offset + b * x
  z <- z - rep(as.vector(tapply(z, ix, max)), tabulate(ix))
  e <- exp(z)
  p <- e / rep(sumset(e), tabulate(ix))
  mu <- sumset(p * x)
  list(p = p, mu = mu, info = sum(sumset(p * x * x) - mu^2))
}
m0 <- moments(0)
sets <- split(seq_along(x), ix)
cdf <- lapply(sets, function(j) cumsum(m0$p[j]))
M <- 500L
out <- list()
for (rho in c(0, .8)) {
  for (r in seq_len(M)) {
    u <- pnorm(sqrt(rho) * rnorm(G)[fi] + sqrt(1 - rho) * rnorm(n))
    chosen <- vapply(seq_len(n), function(j) sets[[j]][which(cdf[[j]] >= u[j])[1]], integer(1))
    obs <- x[chosen]
    score <- function(b) sum(obs - moments(b)$mu)
    fit <- try(uniroot(score, c(-100, 100), tol = 1e-7)$root, silent = TRUE)
    if (inherits(fit, "try-error")) {
      out[[length(out) + 1]] <- data.frame(rho, r, beta = NA, se_iid = NA, se_cluster = NA)
      next
    }
    mm <- moments(fit)
    sf <- as.vector(rowsum(obs - mm$mu, fi, reorder = FALSE))
    out[[length(out) + 1]] <- data.frame(rho, r, beta = fit, se_iid = 1 / sqrt(mm$info), se_cluster = sqrt(sum(sf^2)) / mm$info)
  }
}
draws <- bind_rows(out)
write_csv(draws, "output/simulation_draws.csv")
summ <- bind_rows(lapply(c(0, .8), function(rr) {
  bind_rows(lapply(c("iid", "cluster"), function(method) {
    z <- filter(draws, rho == rr)
    se <- z[[paste0("se_", method)]]
    ok <- is.finite(z$beta) & is.finite(se)
    cover <- abs(z$beta[ok]) <= 1.96 * se[ok]
    data.frame(rho = rr, method = method, attempts = M, success = sum(ok), bias = mean(z$beta[ok]), rmse = sqrt(mean(z$beta[ok]^2)), coverage = mean(cover), type1 = mean(!cover), mcse = sqrt(mean(cover) * (1 - mean(cover)) / sum(ok)), mean_width = mean(3.92 * se[ok]), firms = G, projects = n)
  }))
}))
write_csv(summ, "output/simulation_summary.csv")
