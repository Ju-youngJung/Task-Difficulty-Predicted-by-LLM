# =============================================================================
# An Iterative Covariance-Aware Framework for Latent Measurement of 
# Task Difficulty Predicted by Large Language Models
# =============================================================================

# -----------------------------------------------------------------------
# 0. Reproducibility
# -----------------------------------------------------------------------
BASE_SEED <- 20260829L

# -----------------------------------------------------------------------
# 1. Data-generating functions
# -----------------------------------------------------------------------

generate_true_parameters <- function(N, M, heteroscedastic = c("constant", "ushaped"),
                                     sigma_base = 1, lambda = NULL, gamma = NULL) {
  heteroscedastic <- match.arg(heteroscedastic)
  theta <- rnorm(N, mean = 0, sd = 1)
  if (is.null(lambda)) lambda <- seq(0.6, 1.2, length.out = M)
  if (is.null(gamma))  gamma  <- seq(-0.3, 0.3, length.out = M)
  
  sd_mat <- matrix(sigma_base, nrow = N, ncol = M)
  if (heteroscedastic == "ushaped") {
    for (m in seq_len(M)) {
      sd_mat[, m] <- sigma_base * (1 + 0.8 * theta^2 / (1 + 0.1 * m))
    }
  }
  list(theta = theta, lambda = lambda, gamma = gamma, sd_mat = sd_mat,
       heteroscedastic = heteroscedastic)
}

make_true_correlation <- function(M, rho_shared = 0.5) {
  R <- matrix(rho_shared, nrow = M, ncol = M)
  diag(R) <- 1
  R
}

draw_replicate <- function(params, error_dependence = c("independent", "correlated"),
                           rho_shared = 0.5) {
  error_dependence <- match.arg(error_dependence)
  N <- length(params$theta); M <- length(params$lambda)
  if (error_dependence == "independent") {
    Z <- matrix(rnorm(N * M), nrow = N, ncol = M)
  } else {
    U  <- chol(make_true_correlation(M = M, rho_shared = rho_shared))
    Z  <- matrix(rnorm(N * M), nrow = N, ncol = M) %*% U
  }
  Eps <- Z * params$sd_mat
  D <- sweep(outer(params$theta, params$lambda), 2, params$gamma, "+") + Eps
  colnames(D) <- paste0("method", seq_len(M))
  D
}

# -----------------------------------------------------------------------
# 2. Positive-definite correlation utilities
# -----------------------------------------------------------------------

make_pd_correlation <- function(R, eigen_floor = 1e-5) {
  R <- as.matrix(R)
  R[!is.finite(R)] <- 0
  R <- (R + t(R)) / 2
  diag(R) <- 1
  eig    <- eigen(R, symmetric = TRUE)
  values <- pmax(eig$values, eigen_floor)
  R_pd   <- eig$vectors %*% diag(values, nrow = length(values)) %*% t(eig$vectors)
  s      <- sqrt(diag(R_pd))
  R_pd   <- R_pd / outer(s, s)
  diag(R_pd) <- 1
  R_pd
}

shrink_correlation <- function(R, shrinkage = 0.02) {
  M <- nrow(R)
  make_pd_correlation((1 - shrinkage) * R + shrinkage * diag(M))
}

# -----------------------------------------------------------------------
# 3. Initial latent-score estimator
# -----------------------------------------------------------------------

initialize_theta <- function(D) {
  as.numeric(scale(rowMeans(scale(D))))
}

# -----------------------------------------------------------------------
# 4. Measurement-model component
# -----------------------------------------------------------------------

fit_measurement_part <- function(D, theta_hat, V_gen = NULL, variance_floor_frac = 0.05) {
  N <- nrow(D); M <- ncol(D)
  
  lam0 <- as.numeric(crossprod(theta_hat, scale(D, scale = FALSE))) / (N - 1)
  if (sum(lam0) < 0) theta_hat <- -theta_hat
  
  X1 <- cbind(1, theta_hat)
  Xv <- cbind(1, theta_hat, theta_hat^2)
  
  lambda_hat <- gamma_hat <- numeric(M)
  residuals_hat <- sigma2_hat <- matrix(NA_real_, N, M)
  variance_coef <- matrix(NA_real_, M, 3)
  floor_used    <- numeric(M)
  
  for (m in seq_len(M)) {
    fm <- .lm.fit(X1, D[, m])
    gamma_hat[m]  <- fm$coefficients[1]
    lambda_hat[m] <- fm$coefficients[2]
    residuals_hat[, m] <- fm$residuals
    
    target <- if (is.null(V_gen)) residuals_hat[, m]^2 else V_gen[, m]
    
    vf <- .lm.fit(Xv, target)
    variance_coef[m, ] <- vf$coefficients
    predicted_var <- as.numeric(Xv %*% vf$coefficients)

    floor_used[m] <- max(variance_floor_frac * median(target), 1e-8)
    predicted_var[!is.finite(predicted_var) | predicted_var < floor_used[m]] <- floor_used[m]
    sigma2_hat[, m] <- predicted_var
  }
  
  list(theta_hat = theta_hat, lambda_hat = lambda_hat, gamma_hat = gamma_hat,
       resid = residuals_hat, sigma2_hat = sigma2_hat,
       variance_coef = variance_coef, floor_used = floor_used)
}

# -----------------------------------------------------------------------
# 5. Repeated-generation covariance estimator
# -----------------------------------------------------------------------

estimate_replicate_correlation <- function(D_array, sigma2_hat, shrinkage = 0.02) {
  N <- dim(D_array)[1]; M <- dim(D_array)[2]; R_gen <- dim(D_array)[3]
  if (R_gen < 3) stop("At least three repeated generations are required.")
  
  Dbar <- apply(D_array, c(1, 2), mean)
  D_centered <- D_array - array(Dbar, dim = dim(D_array))
  
  Z_array <- D_centered / array(sqrt(pmax(sigma2_hat, 1e-8)), dim = dim(D_array))
  
  R_raw <- matrix(0, M, M)
  for (i in seq_len(N)) {
    Zi <- matrix(Z_array[i, , ], nrow = M)      # M x R_gen
    R_raw <- R_raw + Zi %*% t(Zi)
  }
  R_raw <- R_raw / (N * R_gen)
  s <- sqrt(pmax(diag(R_raw), 1e-8))
  R_hat <- R_raw / outer(s, s)
  diag(R_hat) <- 1
  shrink_correlation(R_hat, shrinkage = shrinkage)
}

# -----------------------------------------------------------------------
# 6. Covariance-aware latent scoring
# -----------------------------------------------------------------------

score_theta_gls <- function(D, lambda, gamma, sigma2, R) {
  N <- nrow(D); M <- ncol(D)
  R_pd <- make_pd_correlation(R)
  Rinv <- tryCatch(solve(R_pd), error = function(e) diag(1 / pmax(diag(R_pd), 1e-5), M))
  S  <- sqrt(pmax(sigma2, 1e-8))
  U  <- matrix(lambda, N, M, byrow = TRUE) / S
  V  <- sweep(D, 2, gamma, "-") / S
  UR <- U %*% Rinv
  information <- pmax(rowSums(UR * U), 1e-8)
  list(theta = rowSums(UR * V) / information, information = information)
}

# -----------------------------------------------------------------------
# 7. Iterative joint measurement estimator
# -----------------------------------------------------------------------

fit_measurement_model <- function(D, D_array = NULL, max_iter = 25, tol = 1e-4,
                                  variance_floor_frac = 0.05, correlation_shrinkage = 0.02,
                                  variance_source = c("generation", "residual")) {
  variance_source <- match.arg(variance_source)
  N <- nrow(D); M <- ncol(D)
  
  V_gen <- NULL
  if (!is.null(D_array) && variance_source == "generation") {
    R_gen <- dim(D_array)[3]
    V_gen <- apply(D_array, c(1, 2), var) / R_gen
  }
  
  R_hat     <- diag(M)
  theta_hat <- initialize_theta(D)
  converged <- FALSE
  n_iter_used <- max_iter
  
  for (iter in seq_len(max_iter)) {
    mp <- fit_measurement_part(D, theta_hat, V_gen = V_gen, variance_floor_frac = variance_floor_frac)
    theta_hat <- mp$theta_hat
    
    R_new <- if (!is.null(D_array)) {
      estimate_replicate_correlation(D_array, mp$sigma2_hat, shrinkage = correlation_shrinkage)
    } else diag(M)
    
    scored    <- score_theta_gls(D, mp$lambda_hat, mp$gamma_hat, mp$sigma2_hat, R_new)
    theta_new <- as.numeric(scale(scored$theta))
    if (cor(theta_new, rowMeans(scale(D))) < 0) theta_new <- -theta_new
    
    delta    <- mean(abs(theta_new - theta_hat))
    R_change <- max(abs(R_new - R_hat))
    theta_hat <- theta_new
    R_hat     <- R_new
    
    if (delta < tol && R_change < tol) { converged <- TRUE; n_iter_used <- iter; break }
  }
  
  mp_final <- fit_measurement_part(D, theta_hat, V_gen = V_gen, variance_floor_frac = variance_floor_frac)
  R_final  <- if (!is.null(D_array)) {
    estimate_replicate_correlation(D_array, mp_final$sigma2_hat, shrinkage = correlation_shrinkage)
  } else diag(M)
  scored_final <- score_theta_gls(D, mp_final$lambda_hat, mp_final$gamma_hat, mp_final$sigma2_hat, R_final)
  theta_final  <- as.numeric(scale(scored_final$theta))
  if (cor(theta_final, rowMeans(scale(D))) < 0) theta_final <- -theta_final
  
  list(theta_hat = theta_final, lambda_hat = mp_final$lambda_hat, gamma_hat = mp_final$gamma_hat,
       sigma2_hat = mp_final$sigma2_hat, resid = mp_final$resid, R_hat = R_final,
       information = scored_final$information, n_iter = n_iter_used, converged = converged,
       floor_used = mp_final$floor_used, variance_source = variance_source)
}

# -----------------------------------------------------------------------
# 8. Standard-error estimators
# -----------------------------------------------------------------------

se_asymptotic_independent <- function(fit) {
  N <- length(fit$theta_hat); M <- length(fit$lambda_hat)
  Lambda_mat  <- matrix(fit$lambda_hat, N, M, byrow = TRUE)
  information <- rowSums(Lambda_mat^2 / fit$sigma2_hat)
  sqrt(1 / pmax(information, 1e-8))
}

se_gls <- function(fit) sqrt(1 / pmax(fit$information, 1e-8))

# -----------------------------------------------------------------------
# 9. Joint-generation bootstrap
# -----------------------------------------------------------------------

se_bootstrap <- function(D_array, fit, B = 100, refit = TRUE, variance_floor_frac = 0.05,
                         correlation_shrinkage = 0.02, variance_source = "generation") {
  N <- dim(D_array)[1]; M <- dim(D_array)[2]; R_gen <- dim(D_array)[3]
  theta_boot <- matrix(NA_real_, N, B)
  
  for (b in seq_len(B)) {
    D_b_array <- array(NA_real_, dim = dim(D_array))
    for (i in seq_len(N)) {
      idx_i <- sample.int(R_gen, size = R_gen, replace = TRUE)
      D_b_array[i, , ] <- D_array[i, , idx_i]
    }
    D_b <- apply(D_b_array, c(1, 2), mean)
    colnames(D_b) <- paste0("method", seq_len(M))
    
    theta_b <- if (refit) {
      fit_measurement_model(D_b, D_b_array, max_iter = 15, tol = 1e-4,
                            variance_floor_frac = variance_floor_frac,
                            correlation_shrinkage = correlation_shrinkage,
                            variance_source = variance_source)$theta_hat
    } else {
      as.numeric(scale(score_theta_gls(D_b, fit$lambda_hat, fit$gamma_hat, fit$sigma2_hat, fit$R_hat)$theta))
    }
    
    if (cor(theta_b, fit$theta_hat) < 0) theta_b <- -theta_b
    theta_boot[, b] <- theta_b
  }
  
  apply(theta_boot, 1, sd, na.rm = TRUE) * sqrt(R_gen / (R_gen - 1))
}

# -----------------------------------------------------------------------
# 10. Residual-correlation recovery diagnostics
# -----------------------------------------------------------------------

mean_offdiag <- function(R) { if (nrow(R) <= 1) return(NA_real_); mean(R[upper.tri(R)]) }

correlation_matrix_mae <- function(R_hat, R_true) {
  idx <- upper.tri(R_true); mean(abs(R_hat[idx] - R_true[idx]))
}

# -----------------------------------------------------------------------
# 11. Equating
# -----------------------------------------------------------------------

equate_linear <- function(theta_hat, theta_true, anchor_idx) {
  A <- sd(theta_true[anchor_idx]) / max(sd(theta_hat[anchor_idx]), 1e-8)
  intercept <- mean(theta_true[anchor_idx]) - A * mean(theta_hat[anchor_idx])
  list(A = A, intercept = intercept, theta_eq = A * theta_hat + intercept)
}

# -----------------------------------------------------------------------
# 12. One replication of one design cell
# -----------------------------------------------------------------------

run_one_condition <- function(N, M, error_dependence = c("independent", "correlated"),
                              heteroscedastic = c("constant", "ushaped"),
                              n_reps_gen = 15, B_boot = 100, bootstrap_refit = TRUE,
                              anchor_frac = 0.20, rho_shared = 0.50,
                              variance_source = "generation", variance_floor_frac = 0.05,
                              correlation_shrinkage = 0.02, seed = NULL) {
  error_dependence <- match.arg(error_dependence)
  heteroscedastic  <- match.arg(heteroscedastic)
  if (!is.null(seed)) set.seed(seed)
  
  params     <- generate_true_parameters(N, M, heteroscedastic = heteroscedastic)
  theta_true <- params$theta
  R_true <- if (error_dependence == "correlated") make_true_correlation(M, rho_shared) else diag(M)
  
  D_array <- array(NA_real_, dim = c(N, M, n_reps_gen))
  for (r in seq_len(n_reps_gen)) {
    D_array[, , r] <- draw_replicate(params, error_dependence, rho_shared)
  }
  D_point <- apply(D_array, c(1, 2), mean)
  colnames(D_point) <- paste0("method", seq_len(M))
  
  fit <- fit_measurement_model(D_point, D_array, max_iter = 25, tol = 1e-4,
                               variance_floor_frac = variance_floor_frac,
                               correlation_shrinkage = correlation_shrinkage,
                               variance_source = variance_source)
  
  se_ind  <- se_asymptotic_independent(fit)
  se_g    <- se_gls(fit)
  se_boot <- se_bootstrap(D_array, fit, B = B_boot, refit = bootstrap_refit,
                          variance_floor_frac = variance_floor_frac,
                          correlation_shrinkage = correlation_shrinkage,
                          variance_source = variance_source)
  
  anchor_idx <- sample(seq_len(N), size = max(10, round(anchor_frac * N)))
  eq <- equate_linear(fit$theta_hat, theta_true, anchor_idx)
  
  err   <- theta_true - fit$theta_hat
  z_crit <- qnorm(0.975)
  cov_ind  <- abs(err / se_ind)  <= z_crit
  cov_gls  <- abs(err / se_g)    <= z_crit
  cov_boot <- abs(err / se_boot) <= z_crit
  rmse     <- sqrt(mean(err^2))

  q <- cut(theta_true, breaks = quantile(theta_true, probs = seq(0, 1, 0.2)),
           include.lowest = TRUE, labels = FALSE)
  bias_q     <- tapply(-err,     q, mean) 
  cov_gls_q  <- tapply(cov_gls,  q, mean)
  cov_boot_q <- tapply(cov_boot, q, mean)
  
  out <- data.frame(
    N = N, M = M, error_dependence = error_dependence, heteroscedastic = heteroscedastic,
    variance_source = variance_source,
    bias_theta = mean(-err), rmse_theta = rmse, correlation_theta = cor(fit$theta_hat, theta_true),
    slope_theta = as.numeric(coef(lm(fit$theta_hat ~ theta_true))[2]),   # 1 = no shrinkage
    coverage_independent = mean(cov_ind), coverage_gls = mean(cov_gls), coverage_boot = mean(cov_boot),
    mean_se_independent = mean(se_ind), mean_se_gls = mean(se_g), mean_se_boot = mean(se_boot),
    se_ratio_independent = mean(se_ind) / rmse,
    se_ratio_gls = mean(se_g) / rmse,
    se_ratio_boot = mean(se_boot) / rmse,
    rho_true = mean_offdiag(R_true), rho_hat = mean_offdiag(fit$R_hat),
    rho_bias = mean_offdiag(fit$R_hat) - mean_offdiag(R_true),
    rho_mae  = correlation_matrix_mae(fit$R_hat, R_true),
    A_hat = eq$A, intercept_hat = eq$intercept, A_bias = eq$A - 1, intercept_bias = eq$intercept,
    n_iter = fit$n_iter, converged = fit$converged,
    prop_floored = mean(fit$sigma2_hat <= matrix(fit$floor_used, N, M, byrow = TRUE) + 1e-12)
  )
  for (k in 1:5) {
    out[[paste0("bias_q", k)]]     <- unname(bias_q[k])
    out[[paste0("cov_gls_q", k)]]  <- unname(cov_gls_q[k])
    out[[paste0("cov_boot_q", k)]] <- unname(cov_boot_q[k])
  }
  out
}

# -----------------------------------------------------------------------
# 13. Cross-platform parallel dispatch
# -----------------------------------------------------------------------

run_parallel <- function(X, FUN, n_cores) {
  if (.Platform$OS.type == "windows") {
    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    fun_names <- Filter(function(nm) is.function(get(nm, envir = .GlobalEnv)), ls(envir = .GlobalEnv))
    parallel::clusterExport(cl, varlist = c(fun_names, "BASE_SEED"), envir = .GlobalEnv)
    parallel::parLapply(cl, X, FUN)
  } else {
    parallel::mclapply(X, FUN, mc.cores = n_cores)
  }
}

# -----------------------------------------------------------------------
# 14. Full factorial simulation driver
# -----------------------------------------------------------------------

run_full_simulation <- function(N_vals = c(100, 500, 1000), M_vals = c(2, 4, 6),
                                error_dependence_vals = c("independent", "correlated"),
                                heteroscedastic_vals = c("constant", "ushaped"),
                                n_replications = 500, n_reps_gen = 15, B_boot = 100,
                                bootstrap_refit = TRUE, anchor_frac = 0.20, rho_shared = 0.50,
                                variance_source = "generation", variance_floor_frac = 0.05,
                                correlation_shrinkage = 0.02,
                                n_cores = max(1, parallel::detectCores() - 1), base_seed = BASE_SEED) {
  design <- expand.grid(N = N_vals, M = M_vals, error_dependence = error_dependence_vals,
                        heteroscedastic = heteroscedastic_vals, stringsAsFactors = FALSE)
  all_results <- vector("list", nrow(design))
  
  for (d in seq_len(nrow(design))) {
    cond <- design[d, ]
    message(sprintf("[%d/%d] N=%d, M=%d, dep=%s, var=%s", d, nrow(design),
                    cond$N, cond$M, cond$error_dependence, cond$heteroscedastic))
    rep_seeds <- base_seed + (d - 1) * n_replications + seq_len(n_replications)
    
    rep_results <- run_parallel(seq_len(n_replications), function(r) {
      tryCatch(
        run_one_condition(N = cond$N, M = cond$M, error_dependence = cond$error_dependence,
                          heteroscedastic = cond$heteroscedastic, n_reps_gen = n_reps_gen,
                          B_boot = B_boot, bootstrap_refit = bootstrap_refit,
                          anchor_frac = anchor_frac, rho_shared = rho_shared,
                          variance_source = variance_source, variance_floor_frac = variance_floor_frac,
                          correlation_shrinkage = correlation_shrinkage, seed = rep_seeds[r]),
        error = function(e) { warning(sprintf("Replication %d failed: %s", r, conditionMessage(e))); NULL })
    }, n_cores = n_cores)
    
    ok <- !vapply(rep_results, is.null, logical(1))
    if (any(!ok)) warning(sprintf("Cell %d: %d/%d replications failed.", d, sum(!ok), n_replications))
    if (any(ok)) all_results[[d]] <- do.call(rbind, rep_results[ok])
  }
  do.call(rbind, all_results[!vapply(all_results, is.null, logical(1))])
}

# -----------------------------------------------------------------------
# 15. Simulation summary
# -----------------------------------------------------------------------

summarize_simulation <- function(results) {
  keys <- c("N", "M", "error_dependence", "heteroscedastic")
  metrics <- c("bias_theta", "rmse_theta", "correlation_theta", "slope_theta",
               "coverage_independent", "coverage_gls", "coverage_boot",
               "mean_se_independent", "mean_se_gls", "mean_se_boot",
               "se_ratio_independent", "se_ratio_gls", "se_ratio_boot",
               "rho_true", "rho_hat", "rho_bias", "rho_mae", "A_bias", "intercept_bias",
               "n_iter", "converged", "prop_floored",
               paste0("bias_q", 1:5), paste0("cov_gls_q", 1:5), paste0("cov_boot_q", 1:5))
  agg <- aggregate(results[metrics], by = results[keys], FUN = mean, na.rm = TRUE)
  
  # Monte Carlo SE of each coverage proportion, treating each replication as one observation
  mcse <- aggregate(results[c("coverage_independent", "coverage_gls", "coverage_boot")],
                    by = results[keys], FUN = function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))))
  names(mcse)[-(1:4)] <- c("mcse_cov_independent", "mcse_cov_gls", "mcse_cov_boot")
  n_reps <- aggregate(results["rmse_theta"], by = results[keys], FUN = length)
  names(n_reps)[5] <- "n_replications"
  
  out <- merge(merge(agg, mcse, by = keys), n_reps, by = keys)
  out[order(out$N, out$M, out$error_dependence, out$heteroscedastic), ]
}

diagnose_correlation_recovery <- function(summary_results) {
  s <- summary_results[summary_results$error_dependence == "correlated",
                       c("N", "M", "heteroscedastic", "rho_true", "rho_hat", "rho_bias", "rho_mae")]
  s[order(s$N, s$M, s$heteroscedastic), ]
}

# -----------------------------------------------------------------------
# 16. Visualization and figure saving
# -----------------------------------------------------------------------

plot_and_save_diagnostics <- function(results, output_dir = ".") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    warning("ggplot2 is required for plotting."); return(invisible(NULL))
  }
  library(ggplot2)
  
  results$error_dependence <- factor(results$error_dependence, levels = c("independent", "correlated"),
                                     labels = c("Independent", "Correlated"))
  results$heteroscedastic  <- factor(results$heteroscedastic, levels = c("constant", "ushaped"),
                                     labels = c("Constant", "U-shaped"))
  N_lv <- sort(unique(results$N))
  results$N_label <- factor(results$N, levels = N_lv, labels = paste0("N = ", N_lv))
  est_levels <- c("Independence", "GLS", "Bootstrap")
  
  to_long <- function(df, cols, value_name) {
    do.call(rbind, lapply(seq_along(cols), function(k) {
      d <- df[c("N", "N_label", "M", "error_dependence", "heteroscedastic")]
      d$estimator <- est_levels[k]; d[[value_name]] <- df[[cols[k]]]; d
    }))
  }
  
  # Figure 1: coverage
  cov_long <- to_long(results, c("coverage_independent", "coverage_gls", "coverage_boot"), "coverage")
  cov_long$estimator <- factor(cov_long$estimator, levels = est_levels)
  p1 <- ggplot(cov_long, aes(x = factor(M), y = coverage, fill = estimator)) +
    geom_boxplot(position = position_dodge(width = 0.75), outlier.size = 0.4) +
    geom_hline(yintercept = 0.95, linetype = "dashed") +
    facet_grid(heteroscedastic ~ error_dependence) +
    labs(x = "Number of indicators (M)", y = "Empirical 95% CI coverage", fill = "Estimator") +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "Figure_1_Coverage.png"), p1, width = 10, height = 6, dpi = 300)
  
  # Figure 2: correlation recovery
  correlated <- results[results$error_dependence == "Correlated", ]
  p2 <- ggplot(correlated, aes(x = factor(M), y = rho_hat)) +
    geom_boxplot(outlier.size = 0.4) +
    geom_hline(yintercept = 0.50, linetype = "dashed") +
    facet_grid(heteroscedastic ~ N_label) +
    labs(x = "Number of indicators (M)", y = "Estimated mean residual correlation") +
    theme_minimal()
  ggsave(file.path(output_dir, "Figure_2_Correlation_Recovery.png"), p2, width = 10, height = 6, dpi = 300)
  
  # Figure 3: RMSE
  p3 <- ggplot(results, aes(x = factor(M), y = rmse_theta, fill = N_label)) +
    geom_boxplot(outlier.size = 0.4) +
    facet_grid(heteroscedastic ~ error_dependence) +
    labs(x = "Number of indicators (M)", y = "RMSE of latent difficulty", fill = "Tasks") +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "Figure_3_RMSE.png"), p3, width = 10, height = 6, dpi = 300)
  
  # Figure 4: SE calibration ratio = mean SE / RMSE (1 = perfectly calibrated)
  ratio_long <- to_long(results, c("se_ratio_independent", "se_ratio_gls", "se_ratio_boot"), "se_ratio")
  ratio_long$estimator <- factor(ratio_long$estimator, levels = est_levels)
  p4 <- ggplot(ratio_long, aes(x = factor(M), y = se_ratio, fill = estimator)) +
    geom_boxplot(position = position_dodge(width = 0.75), outlier.size = 0.4) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    facet_grid(heteroscedastic ~ error_dependence) +
    labs(x = "Number of indicators (M)", y = "Mean SE / RMSE", fill = "Estimator") +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "Figure_4_SE_Calibration_Ratio.png"), p4, width = 10, height = 6, dpi = 300)
  
  # Figure 5: conditional bias by quintile of true theta
  qb <- do.call(rbind, lapply(1:5, function(k) {
    d <- results[c("N_label", "M", "error_dependence", "heteroscedastic")]
    d$quintile <- k; d$bias <- results[[paste0("bias_q", k)]]; d
  }))
  qb_mean <- aggregate(bias ~ quintile + M + error_dependence + heteroscedastic, data = qb, FUN = mean)
  p5 <- ggplot(qb_mean, aes(x = quintile, y = bias, colour = factor(M), group = factor(M))) +
    geom_line() + geom_point() +
    geom_hline(yintercept = 0, linetype = "dashed") +
    facet_grid(heteroscedastic ~ error_dependence) +
    labs(x = expression(paste("Quintile of true ", theta)), y = expression(hat(theta) - theta),
         colour = "Indicators (M)") +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "Figure_5_Conditional_Bias.png"), p5, width = 10, height = 6, dpi = 300)
  
  # Figure 6: mean coverage vs N, by estimator and M
  cov_mean <- aggregate(coverage ~ N + M + estimator + error_dependence + heteroscedastic,
                        data = cov_long, FUN = mean)
  p6 <- ggplot(cov_mean, aes(x = N, y = coverage, colour = estimator, linetype = factor(M))) +
    geom_line() + geom_point() +
    geom_hline(yintercept = 0.95, linetype = "dotted") +
    scale_x_continuous(breaks = N_lv) +
    facet_grid(heteroscedastic ~ error_dependence) +
    labs(x = "Number of tasks (N)", y = "Mean empirical coverage", colour = "Estimator", linetype = "M") +
    theme_minimal() + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "Figure_6_Coverage_by_N.png"), p6, width = 10, height = 6, dpi = 300)
  
  message("Figures saved to: ", normalizePath(output_dir))
  invisible(list(p1, p2, p3, p4, p5, p6))
}

# -----------------------------------------------------------------------
# 17. Manuscript-scale simulation execution
# -----------------------------------------------------------------------

if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
library(openxlsx)

message("Starting full Monte Carlo simulation...")
full_results <- run_full_simulation(
  N_vals = c(100, 500, 1000), M_vals = c(2, 4, 6),
  error_dependence_vals = c("independent", "correlated"),
  heteroscedastic_vals  = c("constant", "ushaped"),
  n_replications = 500, n_reps_gen = 15, B_boot = 100, bootstrap_refit = TRUE,
  anchor_frac = 0.20, rho_shared = 0.50,
  variance_source = "generation",      # set "residual" to reproduce the original tables
  variance_floor_frac = 0.05, correlation_shrinkage = 0.02,
  n_cores = max(1, parallel::detectCores() - 1)
)

# -----------------------------------------------------------------------
# 18. Summaries, tables, output
# -----------------------------------------------------------------------

summary_results <- summarize_simulation(full_results)
correlation_diagnostics <- diagnose_correlation_recovery(summary_results)

keys <- c("N", "M", "error_dependence", "heteroscedastic")
tbl_latent_recovery <- summary_results[, c(keys, "bias_theta", "rmse_theta", "correlation_theta", "slope_theta")]
tbl_covariance_recovery <- correlation_diagnostics
tbl_uncertainty <- summary_results[, c(keys, "mean_se_independent", "mean_se_gls", "mean_se_boot",
                                       "coverage_independent", "coverage_gls", "coverage_boot",
                                       "mcse_cov_independent", "mcse_cov_gls", "mcse_cov_boot")]
tbl_equating <- summary_results[, c(keys, "A_bias", "intercept_bias")]

tbl_convergence <- summary_results[, c(keys, "n_replications", "converged", "n_iter", "prop_floored",
                                       "se_ratio_independent", "se_ratio_gls", "se_ratio_boot")]
tbl_conditional <- summary_results[, c(keys, paste0("bias_q", 1:5), paste0("cov_gls_q", 1:5),
                                       paste0("cov_boot_q", 1:5))]

write.xlsx(list(
  "1_Latent_Recovery"      = tbl_latent_recovery,
  "2_Covariance_Recovery"  = tbl_covariance_recovery,
  "3_Uncertainty_Coverage" = tbl_uncertainty,
  "4_Equating_Recovery"    = tbl_equating,
  "5_Convergence_Calibration" = tbl_convergence,
  "6_Conditional_Diagnostics" = tbl_conditional,
  "Full_Condition_Summary" = summary_results
), "Manuscript_Tables_By_Section.xlsx", overwrite = TRUE)
write.xlsx(full_results, "Raw_Simulation_Data_Full.xlsx", overwrite = TRUE)

plot_and_save_diagnostics(full_results)

# =============================================================================
# END OF SCRIPT
# =============================================================================