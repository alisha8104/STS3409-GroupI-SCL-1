library(shiny)
library(plotly)

# Load cleaned dataset from the data/ subfolder
load_climate_data <- function(path = "data/Singapore_Daily_Climate_Cleaned.csv")  {
  if (!file.exists(path)) {
    stop("Could not find 'data/Singapore_Daily_Climate_Cleaned.csv'. Check your working directory or path.")
  }
  df <- read.csv(path, stringsAsFactors = FALSE)
  df$time <- as.Date(df$time)
  df <- df[order(df$time), ]
  df$Year <- as.numeric(format(df$time, "%Y"))
  df$Month <- as.numeric(format(df$time, "%m"))
  df
}

# Match variable and distribution filtering rules from 02_statistical_calculations.R
get_target_series <- function(df, var_name, dist_name) {
  x <- df[[var_name]]
  x <- x[!is.na(x)]
  if (var_name == "Precipitation" && dist_name == "Gamma") {
    x <- x[x > 0]
  }
  if (dist_name %in% c("Gamma", "Weibull")) {
    x <- x[x > 0]
  }
  x
}

# ---- 1. NORMAL DISTRIBUTION (Temperature_K) ----
normal_nll <- function(par, x) {
  mu <- par[1]
  sigma <- exp(par[2])
  -sum(dnorm(x, mean = mu, sd = sigma, log = TRUE))
}

fit_normal_mle <- function(x) {
  init_par <- c(mean(x), log(max(sd(x), 1e-4)))
  opt <- optim(
    par = init_par,
    fn = normal_nll,
    x = x,
    method = "BFGS",
    hessian = TRUE,
    control = list(reltol = 1e-14, maxit = 10000)
  )
  mu_hat <- opt$par[1]
  sigma_hat <- exp(opt$par[2])
  loglik <- -opt$value
  n <- length(x)
  
  score_mu <- sum(x - mu_hat) / (sigma_hat^2)
  score_sigma <- -n / sigma_hat + sum((x - mu_hat)^2) / (sigma_hat^3)
  
  fisher_info <- matrix(
    c(n / (sigma_hat^2), 0,
      0, 2 * n / (sigma_hat^2)),
    nrow = 2, byrow = TRUE,
    dimnames = list(c("mu", "sigma"), c("mu", "sigma"))
  )
  cov_mat <- solve(fisher_info)
  se <- sqrt(diag(cov_mat))
  
  z_crit <- qnorm(0.975)
  wald_ci <- rbind(
    mu = c(mu_hat - z_crit * se["mu"], mu_hat + z_crit * se["mu"]),
    sigma = c(sigma_hat - z_crit * se["sigma"], sigma_hat + z_crit * se["sigma"])
  )
  
  lr_crit <- qchisq(0.95, df = 1)
  profile_mu_nll <- function(mu_val) {
    optimize(
      function(log_s) normal_nll(c(mu_val, log_s), x),
      interval = c(log(max(0.01, sigma_hat * 0.2)), log(max(5, sigma_hat * 3)))
    )$objective
  }
  profile_sigma_nll <- function(sig_val) {
    optimize(
      function(m_val) normal_nll(c(m_val, log(sig_val)), x),
      interval = c(min(x) - 1, max(x) + 1)
    )$objective
  }
  
  mu_prof_lo <- tryCatch(
    uniroot(function(m) 2 * (profile_mu_nll(m) - opt$value) - lr_crit,
            interval = c(mu_hat - max(0.2, 6 * se["mu"]), mu_hat))$root,
    error = function(e) NA_real_
  )
  mu_prof_hi <- tryCatch(
    uniroot(function(m) 2 * (profile_mu_nll(m) - opt$value) - lr_crit,
            interval = c(mu_hat, mu_hat + max(0.2, 6 * se["mu"])))$root,
    error = function(e) NA_real_
  )
  sig_prof_lo <- tryCatch(
    uniroot(function(s) 2 * (profile_sigma_nll(s) - opt$value) - lr_crit,
            interval = c(max(1e-4, sigma_hat - max(0.2, 6 * se["sigma"])), sigma_hat))$root,
    error = function(e) NA_real_
  )
  sig_prof_hi <- tryCatch(
    uniroot(function(s) 2 * (profile_sigma_nll(s) - opt$value) - lr_crit,
            interval = c(sigma_hat, sigma_hat + max(0.2, 6 * se["sigma"])))$root,
    error = function(e) NA_real_
  )
  
  list(
    dist = "Normal",
    params = c(mu = mu_hat, sigma = sigma_hat),
    param_labels = c("Mean (mu)", "Std. Dev. (sigma)"),
    loglik = loglik,
    scores = c(score_mu = score_mu, score_sigma = score_sigma),
    fisher = fisher_info,
    cov = cov_mat,
    se = se,
    wald_ci = wald_ci,
    profile_ci = rbind(
      mu = c(mu_prof_lo, mu_prof_hi),
      sigma = c(sig_prof_lo, sig_prof_hi)
    ),
    convergence = opt$convergence
  )
}

# ---- 2. GAMMA DISTRIBUTION (Positive Precipitation) ----

gamma_nll <- function(par, data) {
  shape <- exp(par[1])
  rate <- exp(par[2])
  
  if (!is.finite(shape) || !is.finite(rate) ||
      shape <= 0 || rate <= 0) {
    return(1e100)
  }
  
  log_density <- suppressWarnings(
    dgamma(data, shape = shape, rate = rate, log = TRUE)
  )
  
  if (any(!is.finite(log_density))) {
    return(1e100)
  }
  
  -sum(log_density)
}

fit_gamma_mle <- function(x) {
  init_par <- c(log(1), log(1 / mean(x)))
  opt <- optim(
    par = init_par,
    fn = gamma_nll,
    data = x,
    method = "BFGS",
    hessian = TRUE,
    control = list(reltol = 1e-12, maxit = 10000)
  )
  shape_hat <- exp(opt$par[1])
  rate_hat <- exp(opt$par[2])
  scale_hat <- 1 / rate_hat
  loglik <- -opt$value
  n <- length(x)
  
  score_shape <- n * (log(rate_hat) - digamma(shape_hat)) + sum(log(x))
  score_rate <- n * shape_hat / rate_hat - sum(x)
  
  fisher_info <- matrix(
    c(n * trigamma(shape_hat), -n / rate_hat,
      -n / rate_hat, n * shape_hat / (rate_hat^2)),
    nrow = 2, byrow = TRUE,
    dimnames = list(c("Shape", "Rate"), c("Shape", "Rate"))
  )
  cov_mat <- solve(fisher_info)
  se <- sqrt(diag(cov_mat))
  
  z_crit <- qnorm(0.975)
  wald_ci <- rbind(
    Shape = c(shape_hat - z_crit * se["Shape"], shape_hat + z_crit * se["Shape"]),
    Rate = c(rate_hat - z_crit * se["Rate"], rate_hat + z_crit * se["Rate"])
  )
  
  lr_crit <- qchisq(0.95, df = 1)
  profile_shape_ll <- function(k_val) {
    r_val <- k_val / mean(x)
    sum(dgamma(x, shape = k_val, rate = r_val, log = TRUE))
  }
  profile_rate_ll <- function(r_val) {
    opt_k <- optimize(
      function(log_k) -sum(dgamma(x, shape = exp(log_k), rate = r_val, log = TRUE)),
      interval = log(c(0.05, 50))
    )
    -opt_k$objective
  }
  
  k_lo <- tryCatch(
    uniroot(function(k) 2 * (loglik - profile_shape_ll(k)) - lr_crit,
            interval = c(max(0.05, shape_hat * 0.5), shape_hat))$root,
    error = function(e) NA_real_
  )
  k_hi <- tryCatch(
    uniroot(function(k) 2 * (loglik - profile_shape_ll(k)) - lr_crit,
            interval = c(shape_hat, shape_hat * 1.5))$root,
    error = function(e) NA_real_
  )
  r_lo <- tryCatch(
    uniroot(function(r) 2 * (loglik - profile_rate_ll(r)) - lr_crit,
            interval = c(max(1e-3, rate_hat * 0.5), rate_hat))$root,
    error = function(e) NA_real_
  )
  r_hi <- tryCatch(
    uniroot(function(r) 2 * (loglik - profile_rate_ll(r)) - lr_crit,
            interval = c(rate_hat, rate_hat * 1.5))$root,
    error = function(e) NA_real_
  )
  
  list(
    dist = "Gamma",
    params = c(Shape = shape_hat, Rate = rate_hat),
    extra = c(Scale = scale_hat),
    param_labels = c("Shape (alpha)", "Rate (beta)"),
    loglik = loglik,
    scores = c(Score_Shape = score_shape, Score_Rate = score_rate),
    fisher = fisher_info,
    cov = cov_mat,
    se = se,
    wald_ci = wald_ci,
    profile_ci = rbind(
      Shape = c(k_lo, k_hi),
      Rate = c(r_lo, r_hi)
    ),
    convergence = opt$convergence
  )
}

# ---- 3. WEIBULL DISTRIBUTION (WindSpeed) ----
weibull_nll <- function(par, data) {
  shape <- exp(par[1])
  scale <- exp(par[2])
  ld <- suppressWarnings(dweibull(data, shape = shape, scale = scale, log = TRUE))
  if (any(!is.finite(ld))) return(1e100)
  -sum(ld)
}

fit_weibull_mle <- function(x) {
  init_par <- c(log(2), log(max(mean(x), 1e-3)))
  opt <- optim(
    par = init_par,
    fn = weibull_nll,
    data = x,
    method = "L-BFGS-B",
    lower = log(c(0.1, 0.05)),
    upper = log(c(20, 20)),
    hessian = TRUE
  )
  k_hat <- exp(opt$par[1])
  lam_hat <- exp(opt$par[2])
  loglik <- -opt$value
  n <- length(x)
  euler_gamma <- 0.5772156649
  
  score_k <- n / k_hat + sum(log(x)) - n * log(lam_hat) - sum((x / lam_hat)^k_hat * log(x / lam_hat))
  score_lam <- -n * k_hat / lam_hat + (k_hat / lam_hat) * sum((x / lam_hat)^k_hat)
  
  fisher_info <- matrix(
    c(n * ((1 - euler_gamma)^2 + pi^2 / 6) / (k_hat^2),
      n * (euler_gamma - 1) / lam_hat,
      n * (euler_gamma - 1) / lam_hat,
      n * (k_hat^2) / (lam_hat^2)),
    nrow = 2, byrow = TRUE,
    dimnames = list(c("Shape", "Scale"), c("Shape", "Scale"))
  )
  cov_mat <- solve(fisher_info)
  se <- sqrt(diag(cov_mat))
  
  z_crit <- qnorm(0.975)
  wald_ci <- rbind(
    Shape = c(k_hat - z_crit * se["Shape"], k_hat + z_crit * se["Shape"]),
    Scale = c(lam_hat - z_crit * se["Scale"], lam_hat + z_crit * se["Scale"])
  )
  
  lr_crit <- qchisq(0.95, df = 1)
  profile_k_ll <- function(k_val) {
    lam_val <- (mean(x^k_val))^(1 / k_val)
    sum(dweibull(x, shape = k_val, scale = lam_val, log = TRUE))
  }
  profile_lam_ll <- function(lam_val) {
    opt_k <- optimize(
      function(log_k) -sum(dweibull(x, shape = exp(log_k), scale = lam_val, log = TRUE)),
      interval = log(c(0.2, 15))
    )
    -opt_k$objective
  }
  
  k_lo <- tryCatch(
    uniroot(function(k) 2 * (loglik - profile_k_ll(k)) - lr_crit,
            interval = c(max(0.15, k_hat * 0.6), k_hat))$root,
    error = function(e) NA_real_
  )
  k_hi <- tryCatch(
    uniroot(function(k) 2 * (loglik - profile_k_ll(k)) - lr_crit,
            interval = c(k_hat, k_hat * 1.4))$root,
    error = function(e) NA_real_
  )
  lam_lo <- tryCatch(
    uniroot(function(l) 2 * (loglik - profile_lam_ll(l)) - lr_crit,
            interval = c(max(0.05, lam_hat * 0.7), lam_hat))$root,
    error = function(e) NA_real_
  )
  lam_hi <- tryCatch(
    uniroot(function(l) 2 * (loglik - profile_lam_ll(l)) - lr_crit,
            interval = c(lam_hat, lam_hat * 1.3))$root,
    error = function(e) NA_real_
  )
  
  list(
    dist = "Weibull",
    params = c(Shape = k_hat, Scale = lam_hat),
    param_labels = c("Shape (k)", "Scale (lambda)"),
    loglik = loglik,
    scores = c(Score_Shape = score_k, Score_Scale = score_lam),
    fisher = fisher_info,
    cov = cov_mat,
    se = se,
    wald_ci = wald_ci,
    profile_ci = rbind(
      Shape = c(k_lo, k_hi),
      Scale = c(lam_lo, lam_hi)
    ),
    convergence = opt$convergence
  )
}

run_mle <- function(x, dist_name) {
  switch(
    dist_name,
    "Normal" = fit_normal_mle(x),
    "Gamma" = fit_gamma_mle(x),
    "Weibull" = fit_weibull_mle(x),
    stop("Unsupported distribution selected.")
  )
}
