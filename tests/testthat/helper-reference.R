# Slow reference implementations in plain R, used to check the C++ core.

ref_lm_predict <- function(X, y, x0) {
  fit <- .lm.fit(X, y)
  cf <- numeric(ncol(X))
  r <- fit$rank
  cf[fit$pivot[seq_len(r)]] <- fit$coefficients[seq_len(r)]
  list(pred = sum(x0 * cf), rank = r, rss = sum(fit$residuals^2))
}

ref_daily_rv <- function(Y, X, pool, anchor, k, min_valid) {
  nd <- nrow(Y); ns <- ncol(Y); p <- ncol(X)
  pred <- unc <- matrix(NA_real_, nd, ns)
  for (i in seq_len(ns)) for (d in seq_len(nd)) {
    a <- anchor[d, i]
    if (is.na(a)) next
    cand <- pool[i, ]
    nb <- cand[!is.na(Y[d, cand])]
    if (length(nb) < min_valid) next
    nb <- nb[seq_len(min(k, length(nb)))]
    if (length(nb) + 1 <= p) next
    f <- ref_lm_predict(X[c(nb, i), , drop = FALSE], c(Y[d, nb], a), X[i, ])
    pred[d, i] <- f$pred
    rdf <- length(nb) + 1 - f$rank
    if (rdf > 0) unc[d, i] <- sqrt(f$rss / rdf)
  }
  list(pred = pred, unc = unc)
}

ref_fine <- function(obs_mean, obs_sd, rm_mean, rm_sd, X, pool, k, min_pts) {
  fm_mean <- rm_mean; fm_sd <- rm_sd
  for (i in seq_len(ncol(obs_mean))) for (m in seq_len(nrow(obs_mean))) {
    if (is.na(rm_mean[m, i])) next
    cand <- pool[i, ]
    nb <- cand[!is.na(obs_mean[m, cand])]
    if (!length(nb)) next
    nb <- nb[seq_len(min(k, length(nb)))]
    Xt <- X[c(nb, i), , drop = FALSE]
    y <- c(obs_mean[m, nb], rm_mean[m, i])
    if (length(y) >= min_pts) fm_mean[m, i] <- ref_lm_predict(Xt, y, X[i, ])$pred
    ys <- c(obs_sd[m, nb], rm_sd[m, i])
    ok <- !is.na(ys) & ys > 0.001
    if (sum(ok) >= min_pts) {
      g <- tryCatch(glm.fit(Xt[ok, , drop = FALSE], ys[ok], family = Gamma(link = "log")),
                    error = function(e) NULL)
      if (!is.null(g) && g$converged) {
        cf <- g$coefficients
        cf[is.na(cf)] <- 0
        fm_sd[m, i] <- exp(sum(X[i, ] * cf))
      }
    }
  }
  list(fm_mean = fm_mean, fm_sd = fm_sd)
}

ref_robust_z <- function(x, v) {
  med <- stats::median(v)
  iqr <- stats::IQR(v)
  if (is.na(iqr) || iqr < 0.1) iqr <- 0.1
  (x - med) / (iqr * 0.7413)
}

ref_anomaly_z <- function(obs, pred, mon, pool, k, min_valid) {
  D <- obs - pred
  nd <- nrow(D); ns <- ncol(D)
  Zt <- matrix(NA_real_, nd, ns)
  for (j in seq_len(ns)) for (g in unique(mon)) {
    rows <- which(mon == g)
    v <- D[rows, j]
    if (all(is.na(v))) next
    vv <- v[!is.na(v)]
    Zt[rows, j] <- vapply(v, function(x) if (is.na(x)) NA_real_ else ref_robust_z(x, vv), 0)
  }
  Z <- matrix(NA_real_, nd, ns)
  for (i in seq_len(ns)) for (d in seq_len(nd)) {
    if (is.na(D[d, i]) || is.na(Zt[d, i])) next
    cand <- pool[i, ]
    v <- D[d, cand]
    v <- v[!is.na(v)][seq_len(min(k, sum(!is.na(v))))]
    if (length(v) < min_valid) next
    Z[d, i] <- (ref_robust_z(D[d, i], v) + Zt[d, i]) / 2
  }
  Z
}

ref_local_ref <- function(y_pool, pool, x0, X1, k, min_neibs, min_pts) {
  pos <- which(!is.na(y_pool))
  if (length(pos) < min_neibs) return(NA_real_)
  pos <- pos[seq_len(min(length(pos), k))]
  y <- y_pool[pos]
  if (length(pos) < min_pts) return(mean(y))
  ref_lm_predict(X1[pool[pos], , drop = FALSE], y, x0)$pred
}

# Monthly local regression with the leverage guard: double k while h0 > max_lev
ref_local_guard <- function(y_pool, pool, x0, X1, k, min_neibs, min_pts, max_lev) {
  pos <- which(!is.na(y_pool))
  if (length(pos) < min_neibs) return(NA_real_)
  kk <- k
  repeat {
    p1 <- pos[seq_len(min(length(pos), kk))]
    y <- y_pool[p1]
    if (length(p1) < min_pts) return(mean(y))
    X <- X1[pool[p1], , drop = FALSE]
    fit <- .lm.fit(X, y)
    r <- seq_len(fit$rank)
    Xk <- X[, fit$pivot[r], drop = FALSE]
    h0 <- sum(backsolve(qr.R(qr(Xk)), x0[fit$pivot[r]], transpose = TRUE)^2)
    if (h0 <= max_lev || length(p1) == length(pos)) return(ref_lm_predict(X, y, x0)$pred)
    kk <- kk * 2
  }
}

# Inverse-distance weighted mean of anomalies and weighted RMS of leave-one-out errors
ref_idw <- function(a_pool, d_pool, k, min_neibs, power, d0 = 1) {
  pos <- which(!is.na(a_pool))
  if (length(pos) < min_neibs) return(c(NA_real_, NA_real_))
  pos <- pos[seq_len(min(length(pos), k))]
  a <- a_pool[pos]
  w <- if (power == 0) rep(1, length(pos)) else 1 / (d_pool[pos] + d0)^power
  m <- sum(w * a) / sum(w)
  loo <- (sum(w * a) - w * a) / (sum(w) - w)
  c(m, sqrt(sum(w * (a - loo)^2) / sum(w)))
}

small_data <- function(n = 20, days = 120, seed = 3) {
  simulate_climate_data(n_stations = n, start = "2001-01-01",
                        end = as.character(as.Date("2001-01-01") + days - 1), seed = seed)
}

jump_ratio <- function(mat, dates) {
  m <- rowMeans(mat, na.rm = TRUE)
  d <- abs(diff(m))
  first <- format(dates[-1], "%d") == "01"
  mean(d[first]) / mean(d[!first])
}
