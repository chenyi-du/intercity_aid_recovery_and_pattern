# PLR-DML

dml_xgb_params_1_2 <- function(seed = 888L) {
  list(
    booster = "gbtree", objective = "reg:squarederror",
    eta = 0.05, max_depth = 6L, min_child_weight = 10,
    subsample = 0.80, colsample_bytree = 0.80,
    lambda = 1, alpha = 0, tree_method = "hist",
    nthread = 1L, seed = as.integer(seed), seed_per_iteration = FALSE
  )
}

assign_cluster_folds_single_1_2 <- function(cluster, n_folds = 2L, seed = 888L) {
  set.seed(seed)
  z <- data.table::data.table(cluster = cluster)[, .N, by = cluster]
  data.table::setorder(z, cluster)
  z <- z[sample(.N)]
  data.table::setorder(z, -N)
  sizes <- numeric(n_folds)
  z[, fold := NA_integer_]
  for (i in seq_len(nrow(z))) {
    k <- which.min(sizes)
    z$fold[i] <- k
    sizes[k] <- sizes[k] + z$N[i]
  }
  lookup <- stats::setNames(z$fold, as.character(z$cluster))
  fold <- unname(lookup[as.character(cluster)])
  if (anyNA(fold)) stop("Fold assignment contains NA")
  fold
}

run_single_treatment_dml_1_2 <- function(
    Y,
    D,
    X,
    cluster,
    fold,
    treatment_name,
    xgb_params,
    n_folds = 2L,
    nrounds = 300L,
    seed = 888L,
    conf_level = 0.95,
    keep_predictions = TRUE,
    verbose = TRUE
) {
  if (!requireNamespace("data.table", quietly = TRUE)) stop("data.table is required")
  if (!requireNamespace("xgboost", quietly = TRUE)) stop("xgboost is required")
  if (length(Y) != length(D) || length(Y) != nrow(X)) {
    stop("Y, D, and X must have the same number of observations")
  }
  if (length(cluster) != length(Y) || length(fold) != length(Y)) {
    stop("cluster and fold must align with Y")
  }

  l_hat <- numeric(length(Y))
  m_hat <- numeric(length(D))
  params_y <- xgb_params
  params_d <- xgb_params
  params_y$seed <- as.integer(seed)
  params_d$seed <- as.integer(seed)
  params_y$nthread <- 1L
  params_d$nthread <- 1L
  params_y$seed_per_iteration <- FALSE
  params_d$seed_per_iteration <- FALSE

  for (k in seq_len(n_folds)) {
    idx_test <- which(fold == k)
    idx_train <- which(fold != k)
    if (verbose) {
      message(sprintf(
        "single reference fold %d/%d: train=%s, test=%s",
        k, n_folds,
        format(length(idx_train), big.mark = ","),
        format(length(idx_test), big.mark = ",")
      ))
    }

    set.seed(seed)
    dtrain_y <- xgboost::xgb.DMatrix(
      data = X[idx_train, , drop = FALSE],
      label = Y[idx_train]
    )
    fit_y <- xgboost::xgb.train(
      params = params_y,
      data = dtrain_y,
      nrounds = nrounds,
      verbose = 0
    )
    l_hat[idx_test] <- as.numeric(
      predict(fit_y, X[idx_test, , drop = FALSE])
    )

    set.seed(seed)
    dtrain_d <- xgboost::xgb.DMatrix(
      data = X[idx_train, , drop = FALSE],
      label = D[idx_train]
    )
    fit_d <- xgboost::xgb.train(
      params = params_d,
      data = dtrain_d,
      nrounds = nrounds,
      verbose = 0
    )
    m_hat[idx_test] <- as.numeric(
      predict(fit_d, X[idx_test, , drop = FALSE])
    )
    rm(dtrain_y, dtrain_d, fit_y, fit_d)
    gc()
  }

  if (any(!is.finite(l_hat)) || any(!is.finite(m_hat))) {
    stop("Single-treatment OOF predictions contain NA/Inf")
  }
  y_tilde <- Y - l_hat
  d_tilde <- D - m_hat
  denominator <- sum(d_tilde^2)
  if (!is.finite(denominator) || denominator <= 1e-15) {
    stop("Residualized treatment has insufficient variation")
  }

  coefficient <- sum(d_tilde * y_tilde) / denominator
  structural_residual <- y_tilde - coefficient * d_tilde
  psi <- d_tilde * structural_residual
  score_g <- data.table::data.table(cluster = cluster, psi = psi)[
    , .(psi_g = sum(psi)), by = cluster
  ]
  G <- nrow(score_g)
  if (G < 2L) stop("At least two clusters are required")
  variance <- (G / (G - 1)) * sum(score_g$psi_g^2) / denominator^2
  se <- sqrt(variance)
  df <- G - 1L
  t_stat <- coefficient / se
  p_value <- 2 * stats::pt(-abs(t_stat), df = df)
  critical <- stats::qt(1 - (1 - conf_level) / 2, df = df)

  out <- list(
    summary = data.table::data.table(
      treatment = treatment_name,
      estimate = coefficient,
      std_error = se,
      t_stat = t_stat,
      p_value = p_value,
      conf_low = coefficient - critical * se,
      conf_high = coefficient + critical * se,
      n_obs = length(Y),
      n_clusters = G,
      n_folds = n_folds
    ),
    coef = stats::setNames(coefficient, treatment_name),
    se = se,
    y_tilde = y_tilde,
    d_tilde = d_tilde
  )
  if (keep_predictions) {
    out$predictions <- cbind(outcome = l_hat, treatment = m_hat)
  }
  class(out) <- c("panel_dml_single_1_2", class(out))
  out
}

# Model specification
run_one_panel_dml_1_2 <- function(
    data, y, treatment, x, fe, cluster,
    panel_id = cluster, time_id = NULL,
    treatment_lag = 0L, x_lags = NULL, lag_step = 1L,
    n_folds = 2L, nrounds = 300L, seed = 888L,
    keep_predictions = FALSE, verbose = TRUE
) {
  if (!requireNamespace("data.table", quietly = TRUE)) stop("data.table is required")
  if (!requireNamespace("fixest", quietly = TRUE)) stop("fixest is required")
  lag_sources <- if (is.null(x_lags)) character() else names(x_lags)
  time_column <- time_id
  needed <- unique(c(y, treatment, x, fe, cluster, panel_id, time_id, lag_sources))
  needed <- needed[!is.na(needed) & nzchar(needed)]
  missing <- setdiff(needed, names(data))
  if (length(missing)) stop("Missing variables: ", paste(missing, collapse = ", "))

  DT <- data.table::copy(data.table::as.data.table(data)[, ..needed])
  if (treatment_lag > 0L || !is.null(x_lags)) {
    if (is.null(time_id)) stop("time_id is required when lags are used")
    data.table::setorderv(DT, c(panel_id, time_id))
  }
  DT[, .DML_D := get(treatment)]
  if (treatment_lag > 0L) {
    k <- as.integer(treatment_lag)
    DT[, `:=`(.DML_D = data.table::shift(get(treatment), k),
              .DML_D_TIME = data.table::shift(get(time_column), k)), by = panel_id]
    DT[is.na(.DML_D_TIME) | get(time_column) - .DML_D_TIME != k * lag_step,
       .DML_D := NA_real_]
    DT[, .DML_D_TIME := NULL]
  }
  DT[, .DML_Y := get(y)]
  x_internal <- character()
  for (j in seq_along(x)) {
    nm <- paste0(".DML_X_", j)
    DT[, (nm) := get(x[j])]
    x_internal <- c(x_internal, nm)
  }
  if (!is.null(x_lags)) {
    if (is.null(names(x_lags)) || any(!nzchar(names(x_lags)))) {
      stop("x_lags must be a named vector")
    }
    for (j in seq_along(x_lags)) {
      k <- as.integer(x_lags[j]); src <- names(x_lags)[j]
      nm <- paste0(".DML_XLAG_", j); tm <- paste0(".DML_TIME_", j)
      DT[, c(nm, tm) := list(data.table::shift(get(src), k),
                             data.table::shift(get(time_column), k)), by = panel_id]
      DT[is.na(get(tm)) | get(time_column) - get(tm) != k * lag_step,
         (nm) := NA_real_]
      DT[, (tm) := NULL]
      x_internal <- c(x_internal, nm)
    }
  }
  DT[, .DML_CLUSTER := get(cluster)]
  numeric_vars <- c(".DML_Y", ".DML_D", x_internal)
  for (v in numeric_vars) {
    bad <- !is.finite(DT[[v]])
    if (any(bad)) data.table::set(DT, which(bad), v, NA_real_)
  }
  model_vars <- c(numeric_vars, fe, ".DML_CLUSTER")
  DT <- DT[complete.cases(DT[, ..model_vars])]
  if (!nrow(DT)) stop("No complete observations")
  DM <- fixest::demean(
    X = DT[, ..numeric_vars], f = DT[, ..fe], na.rm = FALSE,
    as.matrix = TRUE, nthreads = 1L
  )
  folds <- assign_cluster_folds_single_1_2(DT$.DML_CLUSTER, n_folds, seed)
  label <- if (treatment_lag > 0L) {
    paste0("L", treatment_lag, "(", treatment, ")")
  } else treatment
  fit <- run_single_treatment_dml_1_2(
    Y = as.numeric(DM[, 1L]), D = as.numeric(DM[, 2L]),
    X = DM[, 3:ncol(DM), drop = FALSE], cluster = DT$.DML_CLUSTER,
    fold = folds, treatment_name = label,
    xgb_params = dml_xgb_params_1_2(seed), n_folds = n_folds,
    nrounds = nrounds, seed = seed, keep_predictions = keep_predictions,
    verbose = verbose
  )
  fit$summary[, outcome := y]
  fit$sample <- data.table::data.table(
    original_n = nrow(data), complete_n = nrow(DT),
    n_clusters = data.table::uniqueN(DT$.DML_CLUSTER)
  )
  fit$specification <- list(
    y = y, treatment = treatment, treatment_lag = treatment_lag,
    x = x, x_lags = x_lags, fe = fe, cluster = cluster,
    n_folds = n_folds, nrounds = nrounds, seed = seed
  )
  fit
}
