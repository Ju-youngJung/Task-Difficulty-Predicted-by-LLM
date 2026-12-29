# =============================================================================
# Latent measurement of LLM-predicted task difficulty: Monte Carlo simulation
#
# Measurement model
#   d_imr = gamma_m + lambda_m * theta_i + delta_im + eps_imr
#     i = task, m = indicator (LLM-based rating procedure), r = generation
#     theta_i  : latent difficulty of task i
#     gamma_m  : intercept of indicator m
#     lambda_m : loading of indicator m
#     delta_im : stable error of indicator m on task i (the same in every generation)
#     eps_imr  : error that changes across generations
#
# Studies
#   1. Comparison of five scoring methods
#   2. Number of generations
#   3. Analytic and bootstrap intervals
#   4. Source of the variance estimates and the lower bound on them
#   5. Stable error shared by indicators, and generations without a shared occasion
#   6. Conditions based on the empirical example (error sizes, loadings, and rounding
#      estimated from ratings by five LLMs)
#
# Methods
#   average      : average of standardized scores
#   fixed        : fixed-weight GLS, no stable error
#   fixed_stable : fixed-weight GLS with stable error
#   quadratic    : task-specific GLS with a quadratic variance function, no stable error
#   proposed     : task-specific GLS with a log-link variance function and stable error
#   Study 6 also uses quadratic_15 (repeats counted as separate generations) and
#   proposed_boot (bootstrap intervals).
#
# How to run
#   Source this file in R. All results are saved in OUT_DIR. Each finished condition
#   is saved separately, so an interrupted run continues where it stopped when the
#   file is sourced again.
#
# Packages
#   The simulation uses only packages included with R. openxlsx (Excel tables) and
#   ggplot2 (figures) are used when they are installed.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. Settings
# -----------------------------------------------------------------------------
BASE_DIR <- paste0("C:/Users/juyjung/OneDrive - University of Iowa/Research/",
                   "[2026-2] LLM-Predicted Difficulty/Analysis/V2")
OUT_DIR  <- file.path(BASE_DIR, "simulation_results")

STUDIES     <- 1:6                                      # studies to run
N_CORES     <- max(1L, parallel::detectCores() - 1L)    # all cores minus one
BASE_SEED   <- 20270116L

N_REPS      <- 500L       # replications per condition in Studies 1, 2, 4, 5, and 6
N_REPS_BOOT <- 200L       # replications per condition in Study 3
B_PROPOSED  <- 500L       # bootstrap samples, proposed method
B_QUADRATIC <- 100L       # bootstrap samples, quadratic method

# -----------------------------------------------------------------------------
# 1. Data generation
# -----------------------------------------------------------------------------
# pattern: how generation-level error SD depends on true difficulty
#   constant : the same for all tasks
#   ushaped  : larger at both extremes for every indicator
#   crossed  : odd indicators are noisier on hard tasks, even ones on easy tasks
error_sd <- function(theta, M, pattern) {
  N <- length(theta)
  switch(pattern,
         constant = matrix(1, N, M),
         ushaped  = sapply(seq_len(M), function(m) 1 + 0.8 * theta^2 / (1 + 0.1 * m)),
         crossed  = sapply(seq_len(M), function(m) exp(0.5 * theta * (if (m %% 2 == 1) 1 else -1))),
         stop("Unknown pattern: ", pattern))
}

compound <- function(M, rho) { R <- matrix(rho, M, M); diag(R) <- 1; R }

generate_data <- function(N, M, R, pattern, rho = 0, stable_sd = 0, stable_rho = 0,
                          shuffle = FALSE) {
  theta  <- rnorm(N)
  lambda <- seq(0.6, 1.2, length.out = M)
  gamma  <- seq(-0.3, 0.3, length.out = M)
  tau    <- error_sd(theta, M, pattern)
  
  delta <- matrix(0, N, M)
  if (stable_sd > 0)
    delta <- stable_sd * matrix(rnorm(N * M), N, M) %*% chol(compound(M, stable_rho))
  
  # errors: rows = task-by-generation, columns = indicators
  E <- matrix(rnorm(N * R * M), N * R, M) %*% chol(compound(M, rho))
  E <- aperm(array(E, c(N, R, M)), c(1, 3, 2))                       # N x M x R
  Y <- as.vector(outer(theta, lambda) + rep(gamma, each = N) + delta) + E * as.vector(tau)
  
  if (shuffle)                 # break the pairing of generations across indicators
    for (m in seq_len(M)) for (i in seq_len(N)) Y[i, m, ] <- Y[i, m, sample.int(R)]
  
  list(Y = Y, theta = theta, lambda = lambda, gamma = gamma)
}

# Study 6: values estimated in the empirical example (157 exam questions, five LLMs, five
# prompt wordings, three repeats per wording). SDs are in units of the SD of each model's
# question means, except rating_sd, which is in rating points (0 to 100). slope is the
# change in the log error variance for one SD of difficulty.
EMPIRICAL <- data.frame(
  model      = c("Llama 3.1 8B", "Mistral 7B", "Qwen2.5 7B", "Gemma 3 4B", "Phi-4-mini"),
  loading    = c(0.805, 0.862, 0.799, 0.791, 0.691),
  stable_sd  = c(0.495, 0.435, 0.548, 0.425, 0.444),
  wording_sd = c(0.405, 0.432, 0.410, 0.947, 0.356),
  repeat_sd  = c(1.056, 0.685, 0.648, 0.459, 2.120),
  slope      = c(0.102, -0.008, 0.249, -0.847, -0.433),
  rating_sd  = c(8.57, 10.52, 10.47, 8.15, 6.51),
  mean       = c(46.2, 50.3, 46.2, 62.6, 63.4))

# rounding  : ratings are recorded in multiples of this number
# stable_sd : 0 removes stable error; any other value uses the estimated SDs
generate_empirical <- function(N, R, rounding, stable_sd, repeats = 3) {
  E <- EMPIRICAL; M <- nrow(E); theta <- rnorm(N)
  A <- array(0, c(N, M, R, repeats))
  # rounding adds error to each rating, so this part is removed from the repeat error
  repeat_sd <- sqrt(pmax(E$repeat_sd^2 - rounding^2 / 12 / E$rating_sd^2, 0))
  for (m in seq_len(M)) {
    change <- exp((E$slope[m] * theta - E$slope[m]^2 / 2) / 2)     # average variance kept
    stable <- E$loading[m] * theta + (stable_sd > 0) * E$stable_sd[m] * rnorm(N)
    for (r in seq_len(R)) {
      wording <- stable + E$wording_sd[m] * change * rnorm(N)
      for (k in seq_len(repeats))
        A[, m, r, k] <- E$mean[m] + E$rating_sd[m] * (wording + repeat_sd[m] * change * rnorm(N))
    }
  }
  A <- pmin(pmax(round(A / rounding) * rounding, 0), 100)
  
  # the same preparation as in the empirical analysis
  cell   <- rowMeans(A, dims = 3)
  center <- apply(cell, c(2, 3), mean)
  unit   <- apply(rowMeans(cell, dims = 2), 2, sd)
  scaled <- function(x) array((x - rep(as.vector(center), each = N)) / rep(unit, each = N), dim(x))
  lambda <- E$loading * E$rating_sd / unit
  list(Y = scaled(cell), theta = theta, lambda = lambda, gamma = -lambda * mean(theta),
       all_ratings = array(aperm(scaled(A), c(1, 2, 4, 3)), c(N, M, R * repeats)),
       step = 1 / unit / sqrt(repeats))
}

# Statistics used by every estimator
summarize_ratings <- function(Y) {
  d <- dim(Y); N <- d[1]; M <- d[2]; R <- d[3]
  Dbar <- rowMeans(Y, dims = 2)
  C    <- Y - as.vector(Dbar)
  V    <- rowSums(C^2, dims = 2) / (R - 1) / R            # variance of each mean
  Cl   <- matrix(aperm(C, c(1, 3, 2)), N * R, M)          # centered, long format
  list(Y = Y, Dbar = Dbar, V = V, C_long = Cl,
       W = crossprod(Cl) / (N * (R - 1) * R),             # pooled covariance of means
       N = N, M = M, R = R)
}

# -----------------------------------------------------------------------------
# 2. Shared tools
# -----------------------------------------------------------------------------
zscore <- function(x) (x - mean(x)) / sd(x)

initial_theta <- function(Dbar) zscore(rowMeans(scale(Dbar)))

regularize_correlation <- function(R, kappa = 0.02, floor = 1e-5) {
  R <- (1 - kappa) * R + kappa * diag(nrow(R))
  e <- eigen((R + t(R)) / 2, symmetric = TRUE)
  R <- e$vectors %*% (pmax(e$values, floor) * t(e$vectors))
  s <- sqrt(diag(R)); R <- R / outer(s, s); diag(R) <- 1
  R
}

# Residual correlation from centered generations, standardized by fitted SDs
estimate_correlation <- function(dat, s2, kappa = 0.02) {
  Z <- dat$C_long / sqrt(s2)[rep(seq_len(dat$N), dat$R), , drop = FALSE]
  R <- crossprod(Z); s <- sqrt(pmax(diag(R), 1e-12))
  regularize_correlation(R / outer(s, s), kappa)
}

# Solve Sigma_i w_i = lambda for all tasks at once (vectorized Cholesky).
# Sigma_i = D_i R D_i + diag(psi)
gls_weights <- function(lambda, s2, R, psi) {
  N <- nrow(s2); M <- ncol(s2); S <- sqrt(s2)
  L <- vector("list", M * M); id <- function(i, j) (j - 1L) * M + i
  for (j in seq_len(M)) for (i in j:M) {
    a <- R[i, j] * S[, i] * S[, j]
    if (i == j) a <- a + psi[i]
    if (j > 1) for (k in seq_len(j - 1L)) a <- a - L[[id(i, k)]] * L[[id(j, k)]]
    L[[id(i, j)]] <- if (i == j) sqrt(pmax(a, 1e-12)) else a / L[[id(j, j)]]
  }
  u <- matrix(0, N, M)
  for (i in seq_len(M)) {
    a <- rep(lambda[i], N)
    if (i > 1) for (k in seq_len(i - 1L)) a <- a - L[[id(i, k)]] * u[, k]
    u[, i] <- a / L[[id(i, i)]]
  }
  w <- matrix(0, N, M)
  for (i in M:1) {
    a <- u[, i]
    if (i < M) for (k in (i + 1L):M) a <- a - L[[id(k, i)]] * w[, k]
    w[, i] <- a / L[[id(i, i)]]
  }
  info <- pmax(as.vector(w %*% lambda), 1e-10)
  list(w = w / info, se = 1 / sqrt(info))                 # w = scoring weights
}

# Put scores on the reporting scale (mean 0, SD 1) with matching standard errors
finish <- function(x, g, extra = list()) {
  k <- sd(x)
  c(list(theta = (x - mean(x)) / k, se = g$se / k, w = g$w / k), extra)
}

# -----------------------------------------------------------------------------
# 3. Comparison methods
# -----------------------------------------------------------------------------
# 3a. Average of standardized scores. The SE comes from the variation of the
#     composite across generations, with a t critical value.
fit_average <- function(dat) {
  s  <- apply(dat$Dbar, 2, sd); mu <- colMeans(dat$Dbar)
  x  <- rowMeans(sweep(sweep(dat$Dbar, 2, mu), 2, s, "/"))
  cl <- as.vector(dat$C_long %*% (1 / s)) / dat$M
  se <- sqrt(rowSums(matrix(cl^2, dat$N, dat$R)) / (dat$R - 1) / dat$R)
  k  <- sd(x)
  list(theta = (x - mean(x)) / k, se = se / k, crit = qt(.975, dat$R - 1),
       converged = TRUE, n_iter = 1)
}

# 3b. Fixed-weight GLS: one error covariance matrix for all tasks, no stable error
fit_fixed <- function(dat, max_iter = 25, tol = 1e-4) {
  th <- initial_theta(dat$Dbar); conv <- FALSE
  W  <- diag(sqrt(diag(dat$W))) %*% regularize_correlation(cov2cor(dat$W)) %*%
    diag(sqrt(diag(dat$W)))
  for (it in seq_len(max_iter)) {
    if (sum(cov(th, dat$Dbar)) < 0) th <- -th
    b    <- .lm.fit(cbind(1, th), dat$Dbar)$coefficients
    w    <- solve(W, b[2, ]); info <- sum(w * b[2, ])
    x    <- as.vector(sweep(dat$Dbar, 2, b[1, ]) %*% w) / info
    new  <- zscore(x); d <- mean(abs(new - th)); th <- new
    if (d < tol) { conv <- TRUE; break }
  }
  list(theta = th, se = rep(1 / sqrt(info) / sd(x), dat$N), crit = qnorm(.975),
       lambda = b[2, ], gamma = b[1, ], rho = mean(cov2cor(W)[upper.tri(W)]),
       converged = conv, n_iter = it)
}

# 3c. Task-specific GLS with a quadratic variance function and no stable error.
#     variance: "generation" or "residual"
#     floor   : "relative" (5% of the median) or a number (absolute floor)
fit_quadratic <- function(dat, variance = "generation", floor = "relative",
                          max_iter = 25, tol = 1e-4) {
  D <- dat$Dbar; N <- dat$N; M <- dat$M
  measure <- function(th) {
    if (sum(cov(th, D)) < 0) th <- -th
    f   <- .lm.fit(cbind(1, th), D); b <- f$coefficients
    v   <- if (variance == "generation") dat$V else f$residuals^2
    Q   <- cbind(1, th, th^2)
    fit <- Q %*% .lm.fit(Q, v)$coefficients
    fl  <- if (identical(floor, "relative")) pmax(0.05 * apply(v, 2, median), 1e-8)
    else rep(as.numeric(floor), M)
    flm <- matrix(fl, N, M, byrow = TRUE)
    low <- !is.finite(fit) | fit < flm; fit[low] <- flm[low]
    list(th = th, g = b[1, ], l = b[2, ], s2 = fit, floored = mean(low))
  }
  score <- function(p, R) {
    g <- gls_weights(p$l, p$s2, R, rep(0, M))
    list(x = rowSums(g$w * sweep(D, 2, p$g)), se = g$se)
  }
  orient <- function(x) { x <- zscore(x); if (cor(x, rowMeans(scale(D))) < 0) -x else x }
  
  th <- initial_theta(D); R <- diag(M); conv <- FALSE
  for (it in seq_len(max_iter)) {
    p <- measure(th); Rn <- estimate_correlation(dat, p$s2)
    new <- orient(score(p, Rn)$x)
    d <- mean(abs(new - p$th)); dr <- max(abs(Rn - R)); th <- new; R <- Rn
    if (d < tol && dr < tol) { conv <- TRUE; break }
  }
  p <- measure(th); R <- estimate_correlation(dat, p$s2); s <- score(p, R)
  list(theta = orient(s$x), se = s$se, crit = qnorm(.975), lambda = p$l, gamma = p$g,
       rho = mean(R[upper.tri(R)]), floored = p$floored, converged = conv, n_iter = it)
}

# -----------------------------------------------------------------------------
# 4. Proposed estimator
# -----------------------------------------------------------------------------
# One-factor model for the between-task covariance B = lambda lambda' + diag(psi),
# fitted by unweighted least squares. Needs at least three indicators.
fit_factor <- function(B, max_iter = 1000, tol = 1e-8) {
  M <- nrow(B); if (M < 3) stop("The stable error term needs at least three indicators.")
  off <- B; diag(off) <- 0
  l <- pmax(rowSums(off), 1e-6) / sqrt(max(sum(off), 1e-6))
  for (it in seq_len(max_iter)) {
    old <- l
    for (m in seq_len(M)) l[m] <- sum(off[m, ] * l) / max(sum(l[-m]^2), 1e-10)
    if (max(abs(l - old)) < tol) break
  }
  if (sum(l) < 0) l <- -l
  psi_raw <- diag(B) - l^2
  list(lambda = l, psi = pmax(psi_raw, 0), boundary = mean(psi_raw < 0))
}

# Log-link variance function: gamma quasi-likelihood on a natural cubic spline of
# difficulty. Fitted variances are always positive. Zero observed variances are allowed.
smooth_variance <- function(V, theta, df = 4, step = 0, R = 1, max_iter = 50) {
  N <- nrow(V); vbar <- colMeans(V)
  # minimum variance: 5% of the MEAN variance, or the rounding variance of a rating
  # scale recorded in units of `step` (step^2 / 12) divided by R, whichever is larger
  vmin <- pmax(0.05 * vbar, step^2 / 12 / R, 1e-10)
  Q <- qr.Q(qr(cbind(1, splines::ns(theta, df = df))))
  proj <- function(z) Q %*% crossprod(Q, z)
  Vb   <- matrix(pmax(vbar, vmin), N, ncol(V), byrow = TRUE)
  eta  <- proj(log(V + 0.05 * Vb))
  for (it in seq_len(max_iter)) {
    mu  <- exp(eta)
    new <- proj(eta + pmin((V - mu) / mu, 5))
    new <- pmin(pmax(new, log(Vb) - 8), log(Vb) + 8)
    d   <- max(abs(new - eta)); eta <- new
    if (d < 1e-6) break
  }
  s2 <- exp(eta); Vm <- matrix(vmin, N, ncol(V), byrow = TRUE)
  low <- s2 < Vm; s2[low] <- Vm[low]
  list(s2 = s2, floored = mean(low))
}

# linked        : TRUE only if generation r was a shared occasion for all indicators
#                 (for example, the same prompt wording). FALSE sets R = I.
# task_specific : FALSE gives fixed weights with the stable error term.
fit_proposed <- function(dat, linked = TRUE, task_specific = TRUE, step = 0,
                         max_iter = 50, tol = 1e-4) {
  N <- dat$N; M <- dat$M
  W   <- if (linked) dat$W else diag(diag(dat$W))
  fac <- fit_factor(cov(dat$Dbar) - W)
  X   <- sweep(dat$Dbar, 2, colMeans(dat$Dbar))
  R   <- if (linked) regularize_correlation(cov2cor(dat$W)) else diag(M)
  s2  <- matrix(pmax(diag(dat$W), step^2 / 12 / dat$R, 1e-10), N, M, byrow = TRUE)
  g   <- gls_weights(fac$lambda, s2, R, fac$psi); x <- rowSums(g$w * X)
  conv <- TRUE; it <- 1; floored <- 0
  if (task_specific) {
    conv <- FALSE
    for (it in seq_len(max_iter)) {
      sm <- smooth_variance(dat$V, zscore(x), step = step, R = dat$R)
      if (linked) R <- estimate_correlation(dat, sm$s2)
      g  <- gls_weights(fac$lambda, sm$s2, R, fac$psi); new <- rowSums(g$w * X)
      d  <- mean(abs(new - x)); x <- new; floored <- sm$floored
      if (d < tol) { conv <- TRUE; break }
    }
  }
  finish(x, g, list(crit = qnorm(.975), lambda = fac$lambda, gamma = colMeans(dat$Dbar),
                    psi = fac$psi, boundary = fac$boundary, rho = mean(R[upper.tri(R)]),
                    floored = floored, converged = conv, n_iter = it))
}

# -----------------------------------------------------------------------------
# 5. Bootstrap
# -----------------------------------------------------------------------------
# Resamples generations within tasks and refits the whole estimator.
#   linked = TRUE  : all indicators keep the same resampled generations
#   linked = FALSE : each indicator is resampled separately
bootstrap_sd <- function(dat, fitter, B, linked = TRUE) {
  N <- dat$N; M <- dat$M; R <- dat$R; ref <- fitter(dat)$theta
  s1 <- s2 <- numeric(N); ok <- 0
  base <- rep(seq_len(N * M), R)
  for (b in seq_len(B)) {
    idx <- if (linked) matrix(sample.int(R, N * R, TRUE), N, R)[rep(seq_len(N), M), ]
    else matrix(sample.int(R, N * M * R, TRUE), N * M, R)
    Yb  <- array(dat$Y[base + N * M * (as.vector(idx) - 1)], c(N, M, R))
    th  <- tryCatch(fitter(summarize_ratings(Yb))$theta, error = function(e) NULL)
    if (is.null(th) || anyNA(th)) next
    if (cor(th, ref) < 0) th <- -th
    s1 <- s1 + th; s2 <- s2 + th^2; ok <- ok + 1
  }
  if (ok < 2) stop("Too few successful bootstrap samples.")
  sqrt(pmax(s2 - s1^2 / ok, 0) / (ok - 1)) * sqrt(R / (R - 1))
}

# Proposed method: generation error from the bootstrap plus stable error from the
# model (resampling cannot show stable error), with Satterthwaite t critical values.
fit_proposed_boot <- function(dat, B, linked = TRUE, fit = fit_proposed(dat, linked = linked),
                              step = 0) {
  v_gen <- bootstrap_sd(dat, function(z) fit_proposed(z, linked = linked, step = step),
                        B, linked)^2
  v_stb <- as.vector(fit$w^2 %*% fit$psi)
  fit$se   <- sqrt(v_gen + v_stb)
  fit$crit <- qt(.975, (dat$R - 1) * (v_gen + v_stb)^2 / pmax(v_gen^2, 1e-20))
  fit
}

# Quadratic method: normal critical value, no stable error
fit_quadratic_boot <- function(dat, B, fit = fit_quadratic(dat)) {
  fit$se <- bootstrap_sd(dat, function(z) fit_quadratic(z, max_iter = 15), B)
  fit
}

# -----------------------------------------------------------------------------
# 6. Performance measures
# -----------------------------------------------------------------------------
evaluate <- function(fit, sim, anchor) {
  th <- sim$theta; est <- fit$theta; se <- fit$se
  crit <- rep_len(fit$crit, length(th))
  hw   <- crit * se
  thb  <- zscore(th)                                   # truth standardized in the bank
  
  # mean-sigma linking on anchor tasks, evaluated on the other tasks
  A  <- sd(th[anchor]) / sd(est[anchor]); B <- mean(th[anchor]) - A * mean(est[anchor])
  r  <- cor(est[anchor], th[anchor]); n <- length(anchor)
  z  <- (est - mean(est[anchor])) / sd(est[anchor])
  link_var <- var(th[anchor]) * (1 - r) / n * (2 + (1 + r) * z^2)
  non <- -anchor
  hit_link <- abs(A * est + B - th) <= crit * sqrt((A * se)^2 + link_var)
  
  hit <- abs(est - thb) <= hw
  q   <- ceiling(5 * rank(th, ties.method = "first") / length(th))
  covq <- tapply(hit, q, mean); biasq <- tapply(est - thb, q, mean)
  
  rmse <- sqrt(mean((est - th)^2)); rmse_b <- sqrt(mean((est - thb)^2))
  out <- c(r = cor(est, th), rmse = rmse, rmse_bank = rmse_b,
           cov_pop = mean(abs(est - th) <= hw),               # against the generated values
           cov_bank = mean(hit),                              # same scale within the bank
           cov_link = mean(hit_link[non]),                    # after linking, non-anchor tasks
           mean_se = mean(se), rms_se = sqrt(mean(se^2)),
           ratio_mean = mean(se) / rmse, ratio_rms = sqrt(mean(se^2)) / rmse,
           ratio_rms_bank = sqrt(mean(se^2)) / rmse_b,
           width = mean(2 * hw), link_A = A, link_B = B,
           setNames(covq, paste0("cov_q", 1:5)), setNames(biasq, paste0("bias_q", 1:5)))
  
  # parameter recovery (latent scale: mean 0, SD 1 in the sampled bank)
  get <- function(x, f) if (is.null(x)) NA_real_ else f(x)
  lam <- sim$lambda * sd(th); gam <- sim$gamma + sim$lambda * mean(th)
  c(out,
    lambda_relbias = get(fit$lambda, function(x) mean(x / lam - 1)),
    lambda_rmse    = get(fit$lambda, function(x) sqrt(mean((x - lam)^2))),
    gamma_rmse     = get(fit$gamma,  function(x) sqrt(mean((x - gam)^2))),
    stable_sd_hat  = get(fit$psi,    function(x) sqrt(mean(x))),
    boundary       = get(fit$boundary, identity),
    rho_hat        = get(fit$rho, identity),
    floored        = get(fit$floored, identity),
    converged      = as.numeric(fit$converged), n_iter = fit$n_iter)
}

# -----------------------------------------------------------------------------
# 7. Designs
# -----------------------------------------------------------------------------
PATTERNS <- c("constant", "ushaped", "crossed")
grid <- function(...) expand.grid(..., stringsAsFactors = FALSE)

DESIGN <- list(
  # Study 1. Main comparison
  s1 = grid(N = c(100, 500, 1000), M = c(3, 4, 6), R = 15, pattern = PATTERNS,
            rho = c(0, .5), stable_sd = c(0, .3), stable_rho = 0, shuffle = FALSE),
  # Study 2. Number of generations
  s2 = grid(N = 500, M = 4, R = c(5, 10, 15, 30, 100), pattern = PATTERNS,
            rho = .5, stable_sd = c(0, .3), stable_rho = 0, shuffle = FALSE),
  # Study 3. Analytic and bootstrap intervals
  s3 = grid(N = 500, M = c(3, 6), R = 15, pattern = PATTERNS,
            rho = .5, stable_sd = c(0, .3), stable_rho = 0, shuffle = FALSE),
  # Study 4. Variance source with the same lower bound
  s4 = grid(N = 500, M = c(3, 4, 6), R = 15, pattern = PATTERNS[1:2],
            rho = c(0, .5), stable_sd = 0, stable_rho = 0, shuffle = FALSE),
  # Study 5. Stable error shared by indicators, and generations without a shared occasion
  s5 = rbind(
    grid(N = 500, M = c(3, 6), R = 15, pattern = "constant", rho = 0,
         stable_sd = .3, stable_rho = c(0, .25, .5), shuffle = FALSE),
    grid(N = 500, M = c(3, 6), R = 15, pattern = "constant", rho = .5,
         stable_sd = 0, stable_rho = 0, shuffle = c(FALSE, TRUE))),
  # Study 6. Conditions based on the empirical example (stable_sd = average estimate)
  s6 = grid(N = c(157, 500), M = nrow(EMPIRICAL), R = 5, pattern = "empirical", rho = 0,
            stable_sd = c(0, round(sqrt(mean(EMPIRICAL$stable_sd^2)), 2)), stable_rho = 0,
            shuffle = FALSE, rounding = c(1, 5)))

METHODS <- list(
  s1 = function(d) list(average = fit_average(d), fixed = fit_fixed(d),
                        fixed_stable = fit_proposed(d, task_specific = FALSE),
                        quadratic = fit_quadratic(d), proposed = fit_proposed(d)),
  s3 = function(d) {
    q <- fit_quadratic(d); p <- fit_proposed(d)
    list(quadratic_gls = q, quadratic_boot = fit_quadratic_boot(d, B_QUADRATIC, q),
         proposed_gls = p, proposed_boot = fit_proposed_boot(d, B_PROPOSED, TRUE, p))
  },
  s4 = function(d) list(gen_relative = fit_quadratic(d, "generation", "relative"),
                        res_relative = fit_quadratic(d, "residual",   "relative"),
                        gen_absolute = fit_quadratic(d, "generation", 0.05),
                        res_absolute = fit_quadratic(d, "residual",   0.05)),
  s6 = function(d) {
    p <- fit_proposed(d, step = d$step)
    list(average = fit_average(d), fixed = fit_fixed(d),
         fixed_stable = fit_proposed(d, task_specific = FALSE, step = d$step),
         quadratic = fit_quadratic(d), quadratic_15 = fit_quadratic(d$all_ratings), proposed = p,
         proposed_boot = fit_proposed_boot(d, B_PROPOSED, TRUE, p, step = d$step))
  })
METHODS$s2 <- METHODS$s1
METHODS$s5 <- METHODS$s1

# One replication: every method is applied to the same simulated data
run_replication <- function(seed, cond, study) {
  tryCatch({
    RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(seed)
    sim    <- if (study == "s6") generate_empirical(cond$N, cond$R, cond$rounding, cond$stable_sd)
    else generate_data(cond$N, cond$M, cond$R, cond$pattern, cond$rho,
                       cond$stable_sd, cond$stable_rho, cond$shuffle)
    anchor <- sample.int(cond$N, max(10, round(0.2 * cond$N)))
    dat    <- summarize_ratings(sim$Y)
    if (study == "s6") {
      dat$step <- sim$step; dat$all_ratings <- summarize_ratings(sim$all_ratings)
    }
    fits   <- METHODS[[study]](dat)
    res    <- do.call(rbind, lapply(fits, evaluate, sim = sim, anchor = anchor))
    data.frame(seed = seed, method = names(fits), res, row.names = NULL)
  }, error = function(e) data.frame(seed = seed, method = "ERROR",
                                    message = conditionMessage(e)))
}

# -----------------------------------------------------------------------------
# 8. Parallel driver with saved progress
# -----------------------------------------------------------------------------
PROGRESS_DIR <- file.path(OUT_DIR, "progress")
cell_file <- function(k, j) file.path(PROGRESS_DIR, sprintf("study%d_condition%03d.rds", k, j))

# Synchronized folders can lock a file for a moment, so writing is tried several times
retry <- function(action, what, tries = 10, wait = 2) {
  for (a in seq_len(tries)) {
    e <- tryCatch({ action(); NULL }, error = function(e) e)
    if (is.null(e)) return(invisible(TRUE))
    Sys.sleep(wait)
  }
  stop("Could not write ", what, ". Close the file if it is open, then source this script ",
       "again. Finished conditions are kept. (", conditionMessage(e), ")", call. = FALSE)
}

# A saved condition, or NULL if it is missing or incomplete
read_cell <- function(file) {
  if (!file.exists(file)) return(NULL)
  x <- tryCatch(readRDS(file), error = function(e) NULL)
  if (is.list(x) && !is.null(x$seconds)) x else NULL
}

clock <- function(s) if (s < 90) sprintf("%.0f s", s) else if (s < 5400)
  sprintf("%.0f min", s / 60) else sprintf("%.1f h", s / 3600)

run_study <- function(k, cl) {
  study <- paste0("s", k); des <- DESIGN[[study]]
  reps  <- if (k == 3) N_REPS_BOOT else N_REPS
  for (j in seq_len(nrow(des))) {
    if (!is.null(read_cell(cell_file(k, j)))) next
    cond  <- as.list(des[j, ])
    seeds <- BASE_SEED + k * 10000000L + j * 10000L + seq_len(reps)
    t0    <- proc.time()[["elapsed"]]
    out   <- parallel::parLapplyLB(cl, seeds, run_replication, cond = cond, study = study)
    el    <- proc.time()[["elapsed"]] - t0
    bad   <- vapply(out, function(x) x$method[1] == "ERROR", logical(1))
    if (any(bad)) message("  ", sum(bad), " failed replication(s): ", out[[which(bad)[1]]]$message)
    good  <- if (all(bad)) NULL else cbind(study = k, cell = j, des[j, ],
                                           do.call(rbind, out[!bad]), row.names = NULL)
    retry(function() saveRDS(list(data = good, n_failed = sum(bad), seconds = el), cell_file(k, j)),
          "a progress file")
    message(sprintf("%s  Study %d, condition %d of %d (%s)", format(Sys.time(), "%H:%M"),
                    k, j, nrow(des), clock(el)))
  }
}

collect <- function(k) {
  x <- lapply(seq_len(nrow(DESIGN[[paste0("s", k)]])), function(j) read_cell(cell_file(k, j)))
  list(data = do.call(rbind, lapply(x, `[[`, "data")),
       n_failed = sum(vapply(x, function(z) z$n_failed, numeric(1))),
       seconds  = sum(vapply(x, function(z) z$seconds,  numeric(1))))
}

KEYS <- c("study", "cell", "N", "M", "R", "pattern", "rho", "stable_sd", "stable_rho",
          "shuffle", "rounding", "method")

# Means and Monte Carlo standard errors over replications
summarize_results <- function(d) {
  met <- setdiff(names(d), c(KEYS, "seed"))
  g   <- interaction(d$cell, d$method, drop = TRUE, lex.order = TRUE)
  out <- do.call(rbind, lapply(split(d, g), function(x) {
    m  <- vapply(x[met], function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE), 0)
    cv <- intersect(c("cov_pop", "cov_bank", "cov_link", "rmse", "rmse_bank", "r"), met)
    se <- vapply(x[cv], function(v) sd(v) / sqrt(length(v)), 0)
    data.frame(x[1, intersect(KEYS, names(x))], n_rep = nrow(x), t(m), t(setNames(se, paste0("mcse_", cv))),
               row.names = NULL)
  }))
  row.names(out) <- NULL
  out[order(out$cell), ]
}

# Main columns, rounded, for the article tables
article_table <- function(S) {
  keep <- c("N", "M", "R", "pattern", "rho", "stable_sd", "stable_rho", "shuffle", "rounding",
            "method",
            "n_rep", "r", "rmse_bank", "cov_bank", "cov_link", "ratio_rms_bank",
            paste0("cov_q", 1:5), "lambda_relbias", "stable_sd_hat", "rho_hat",
            "converged", "mcse_cov_bank")
  T <- S[intersect(keep, names(S))]
  num <- setdiff(names(T)[vapply(T, is.numeric, NA)], c("N", "M", "R", "n_rep"))
  T[num] <- lapply(T[num], round, 3)
  T
}

# -----------------------------------------------------------------------------
# 9. Figures (static, for the manuscript)
# -----------------------------------------------------------------------------
make_figures <- function(S) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    message("ggplot2 is not installed: figures skipped."); return(invisible(NULL))
  }
  suppressPackageStartupMessages(library(ggplot2))
  lev <- c("average", "fixed", "fixed_stable", "quadratic", "proposed")
  lab <- c("Average", "Fixed-weight GLS", "Fixed-weight GLS + stable error",
           "Quadratic GLS", "Proposed")
  col <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac"); shp <- c(16, 17, 15, 18, 8)
  factors <- function(d) {
    d$pattern <- factor(d$pattern, PATTERNS, c("Constant", "U-shaped", "Crossed"))
    d$stable  <- factor(d$stable_sd, c(0, .3), c("No stable error", "Stable error SD = 0.3"))
    d
  }
  look <- function(p, x, y, labels, k = seq_along(labels)) p +
    scale_colour_manual(values = setNames(col[k], labels), name = NULL) +
    scale_shape_manual(values = setNames(shp[k], labels), name = NULL) +
    labs(x = x, y = y) + theme_minimal(base_size = 11) +
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          panel.spacing = unit(12, "pt"),
          plot.background = element_rect(fill = "white", colour = NA))
  save <- function(p, name) for (ext in c("png", "pdf"))
    retry(function() suppressMessages(ggsave(file.path(OUT_DIR, paste0(name, ".", ext)), p,
                                             width = 8, height = 5.8, dpi = 300)), name)
  nominal <- geom_hline(yintercept = .95, linetype = 2, colour = "#666666")
  dodge   <- position_dodge(width = 0.55)
  
  if (!is.null(S$s1)) {
    d <- factors(S$s1[S$s1$N == 500 & S$s1$rho == .5, ])
    d$method <- factor(d$method, lev, lab); d$M <- factor(d$M)
    base <- ggplot(d, aes(M, colour = method, shape = method)) + facet_grid(stable ~ pattern)
    save(look(base + nominal + geom_point(aes(y = cov_bank), size = 2.6, position = dodge),
              "Number of indicators (M)", "Coverage of 95% intervals", lab), "Figure_1_coverage")
    save(look(base + geom_point(aes(y = rmse_bank), size = 2.6, position = dodge),
              "Number of indicators (M)", "RMSE", lab), "Figure_2_rmse")
  }
  if (!is.null(S$s2)) {
    d <- factors(S$s2); d$method <- factor(d$method, lev, lab)
    save(look(ggplot(d, aes(R, cov_bank, colour = method, shape = method)) + nominal +
                geom_line(linewidth = .7) + geom_point(size = 2.6) +
                scale_x_log10(breaks = c(5, 10, 15, 30, 100)) + facet_grid(stable ~ pattern),
              "Generations per task and indicator (log scale)", "Coverage of 95% intervals", lab),
         "Figure_3_generations")
  }
  if (!is.null(S$s3)) {
    m3 <- c("quadratic_gls", "quadratic_boot", "proposed_gls", "proposed_boot")
    l3 <- c("Quadratic GLS, analytic", "Quadratic GLS, bootstrap",
            "Proposed, analytic", "Proposed, bootstrap")
    x <- S$s3[S$s3$M == 6, ]
    d <- do.call(rbind, lapply(1:5, function(q)
      data.frame(x[c("pattern", "stable_sd", "method")], quintile = q, y = x[[paste0("cov_q", q)]])))
    d <- factors(d); d$method <- factor(d$method, m3, l3)
    save(look(ggplot(d, aes(quintile, y, colour = method, shape = method)) + nominal +
                geom_line(linewidth = .7) + geom_point(size = 2.6) + facet_grid(stable ~ pattern),
              "Quintile of true difficulty (1 = easiest, 5 = hardest)",
              "Coverage of 95% intervals", l3, c(4, 2, 5, 1)), "Figure_4_quintiles")
  }
  if (!is.null(S$s6)) {
    m6 <- c("average", "fixed", "fixed_stable", "quadratic", "quadratic_15", "proposed", "proposed_boot")
    l6 <- c(lab[1:4], "Quadratic GLS, 15 ratings", "Proposed", "Proposed, bootstrap")
    d  <- S$s6[S$s6$rounding == 5, ]; size <- paste(sort(unique(d$N)), "tasks")
    d$method <- factor(d$method, rev(m6), rev(l6)); d$tasks <- factor(paste(d$N, "tasks"), size)
    d$stable <- factor(d$stable_sd > 0, c(FALSE, TRUE),
                       c("No stable error", "Stable error as in the empirical example"))
    save(look(ggplot(d, aes(cov_bank, method, colour = tasks, shape = tasks)) +
                geom_vline(xintercept = .95, linetype = 2, colour = "#666666") +
                geom_point(size = 2.8, position = position_dodge(width = .5)) + facet_wrap(~ stable),
              "Coverage of 95% intervals", NULL, size), "Figure_5_empirical_conditions")
  }
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# 10. Run
# -----------------------------------------------------------------------------
main <- function() {
  if (!dir.exists(BASE_DIR)) stop("Folder not found: ", BASE_DIR, call. = FALSE)
  dir.create(PROGRESS_DIR, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(PROGRESS_DIR)) stop("Could not create: ", PROGRESS_DIR, call. = FALSE)
  
  # Saved progress is reused only when the settings are the same
  settings <- list(N_REPS = N_REPS, N_REPS_BOOT = N_REPS_BOOT, B_PROPOSED = B_PROPOSED,
                   B_QUADRATIC = B_QUADRATIC, BASE_SEED = BASE_SEED, DESIGN = DESIGN)
  sf <- file.path(PROGRESS_DIR, "settings.rds")
  if (file.exists(sf)) {
    # studies added later do not affect the saved conditions of the other studies
    old <- readRDS(sf); same <- setdiff(names(settings), "DESIGN")
    ok  <- identical(old[same], settings[same]) &&
      identical(old$DESIGN, settings$DESIGN[names(old$DESIGN)])
  } else ok <- TRUE
  if (!ok)
    stop("The settings differ from those of the saved progress. ",
         "Rename or delete the simulation_results folder, then run again.", call. = FALSE)
  retry(function() saveRDS(settings, sf), "the settings file")
  
  message(sprintf("Started %s with %d cores.", format(Sys.time(), "%Y-%m-%d %H:%M"), N_CORES))
  cl <- parallel::makeCluster(N_CORES); on.exit(parallel::stopCluster(cl))
  fn <- Filter(function(x) is.function(get(x, envir = globalenv())), ls(globalenv()))
  parallel::clusterExport(cl, c(fn, "METHODS", "PATTERNS", "EMPIRICAL", "B_PROPOSED", "B_QUADRATIC"),
                          envir = globalenv())
  
  S <- list(); info <- NULL
  for (k in STUDIES) {
    run_study(k, cl)
    x <- collect(k)
    info <- rbind(info, data.frame(study = k, conditions = nrow(DESIGN[[paste0("s", k)]]),
                                   replications = if (k == 3) N_REPS_BOOT else N_REPS,
                                   failed = x$n_failed, hours = round(x$seconds / 3600, 2)))
    if (is.null(x$data)) next
    s <- summarize_results(x$data); S[[paste0("s", k)]] <- s
    retry(function() write.csv(s, file.path(OUT_DIR, sprintf("study%d_summary.csv", k)),
                               row.names = FALSE), "a summary table")
    retry(function() saveRDS(x$data, file.path(OUT_DIR, sprintf("study%d_replications.rds", k))),
          "a replication file")
  }
  
  if (length(S) && requireNamespace("openxlsx", quietly = TRUE)) {
    num  <- sub("s", "", names(S))
    tabs <- c(setNames(lapply(S, article_table), paste0("Table_study", num)),
              setNames(S, paste0("Full_study", num)), list(Run_information = info))
    retry(function() openxlsx::write.xlsx(tabs, file.path(OUT_DIR, "simulation_tables.xlsx"),
                                          overwrite = TRUE), "simulation_tables.xlsx")
  } else message("openxlsx is not installed: the CSV files contain all tables.")
  
  tryCatch(make_figures(S), error = function(e) message("Figures failed: ", conditionMessage(e)))
  retry(function() writeLines(c(paste("Finished:", format(Sys.time())), "",
                                capture.output(print(info, row.names = FALSE)), "",
                                capture.output(sessionInfo())),
                              file.path(OUT_DIR, "run_information.txt")), "run_information.txt")
  message("Finished ", format(Sys.time(), "%Y-%m-%d %H:%M"), ". Failed replications: ",
          sum(info$failed), ". Results are in:\n", OUT_DIR)
  invisible(S)
}

results <- main()