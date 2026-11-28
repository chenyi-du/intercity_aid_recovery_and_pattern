cross_fit_xgboost <- function(X, targets, fold, n_folds = 2L,
                              nrounds = 300L, seed = 888L,
                              label = "multi") {
  targets <- as.matrix(targets)
  if (is.null(colnames(targets))) {
    colnames(targets) <- paste0("target_", seq_len(ncol(targets)))
  }
  pred <- matrix(
    NA_real_, nrow = nrow(targets), ncol = ncol(targets),
    dimnames = list(NULL, colnames(targets))
  )
  params <- dml_xgb_params_1_2(seed)

  for (k in seq_len(n_folds)) {
    idx_test <- which(fold == k)
    idx_train <- which(fold != k)
    message(
      sprintf(
        "%s fold %d/%d: train=%s, test=%s",
        label, k, n_folds,
        format(length(idx_train), big.mark = ","),
        format(length(idx_test), big.mark = ",")
      )
    )
    dtrain <- xgb.DMatrix(X[idx_train, , drop = FALSE])
    dtest <- xgb.DMatrix(X[idx_test, , drop = FALSE])

    for (j in seq_len(ncol(targets))) {
      target_name <- colnames(targets)[j]
      message("  fitting ", target_name)
      set.seed(seed)
      setinfo(dtrain, "label", targets[idx_train, j])
      fit <- xgb.train(
        params = params,
        data = dtrain,
        nrounds = nrounds,
        verbose = 0
      )
      pred[idx_test, j] <- as.numeric(predict(fit, dtest))
      rm(fit)
      gc()
    }
    rm(dtrain, dtest)
    gc()
  }
  if (any(!is.finite(pred))) stop("Cross-fitted predictions contain NA/Inf")
  pred
}

estimate_multi_dml <- function(y_tilde, D_tilde, cluster, conf_level = 0.95) {
  D_tilde <- as.matrix(D_tilde)
  if (is.null(colnames(D_tilde))) {
    colnames(D_tilde) <- paste0("D", seq_len(ncol(D_tilde)))
  }
  bread <- crossprod(D_tilde)
  condition_number <- kappa(bread)
  if (!is.finite(condition_number)) {
    stop("Residualized treatment matrix is singular")
  }

  coefficient <- as.numeric(solve(bread, crossprod(D_tilde, y_tilde)))
  names(coefficient) <- colnames(D_tilde)
  structural_residual <- as.numeric(y_tilde - D_tilde %*% coefficient)

  score <- as.data.table(D_tilde * structural_residual)
  score[, cluster__ := cluster]
  score_cols <- setdiff(names(score), "cluster__")
  score_g <- score[, lapply(.SD, sum), by = cluster__, .SDcols = score_cols]
  G <- nrow(score_g)
  if (G < 2L) stop("At least two clusters are required")

  Sg <- as.matrix(score_g[, ..score_cols])
  bread_inv <- solve(bread)
  vcov <- (G / (G - 1)) * bread_inv %*% crossprod(Sg) %*% bread_inv
  rownames(vcov) <- colnames(vcov) <- names(coefficient)

  se <- sqrt(diag(vcov))
  t_stat <- coefficient / se
  df <- G - 1L
  p_value <- 2 * pt(-abs(t_stat), df = df)
  critical <- qt(1 - (1 - conf_level) / 2, df = df)

  summary <- data.table(
    treatment = names(coefficient),
    estimate = as.numeric(coefficient),
    std_error = as.numeric(se),
    t_stat = as.numeric(t_stat),
    p_value = as.numeric(p_value),
    conf_low = as.numeric(coefficient - critical * se),
    conf_high = as.numeric(coefficient + critical * se),
    n_obs = length(y_tilde),
    n_clusters = G,
    n_folds = 2L,
    condition_number = condition_number
  )

  list(
    summary = summary,
    coef = coefficient,
    vcov = vcov,
    influence = sqrt(G / (G - 1)) * Sg %*% bread_inv,
    residual = structural_residual,
    n_clusters = G,
    condition_number = condition_number
  )
}

