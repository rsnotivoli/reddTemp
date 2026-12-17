// Computational core of reddTemp.
//
// All functions work on dense column-major matrices (days x stations or
// months x stations), take 1-based indices from R and never call the R API
// inside parallel regions (only raw pointers are used there).
//
// Least squares follows the aliasing rule of LINPACK dqrdc2 (used by lm(),
// .lm.fit() and glm.fit()): a column is aliased when, after projecting out the
// columns kept before it, its residual norm is below tol times its original
// norm. Aliased columns get a zero coefficient.

#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <cmath>
#include <cfloat>
#ifdef _OPENMP
#include <omp.h>
#endif

using namespace Rcpp;

namespace {

inline bool is_na(double x) { return std::isnan(x); }

inline int n_threads(int n) {
#ifdef _OPENMP
  return n > 0 ? n : 1;
#else
  (void) n;
  return 1;
#endif
}

// ---------------------------------------------------------------------------
// Least squares by classical Gram-Schmidt with re-orthogonalisation (CGS2)
// ---------------------------------------------------------------------------
struct LS {
  int n = 0, p = 0, rank = 0;
  std::vector<double> Q;    // n x rank (column-major, leading dim n)
  std::vector<double> R;    // p x p (column-major, leading dim p), upper triangular in kept indices
  std::vector<int> keep;    // kept column indices

  // X is n x p column-major
  void decompose(const double* X, int n_, int p_, double tol) {
    n = n_; p = p_; rank = 0;
    Q.assign((size_t) n * p, 0.0);
    R.assign((size_t) p * p, 0.0);
    keep.clear();
    std::vector<double> v(n), rcol(p);
    for (int j = 0; j < p; ++j) {
      const double* xj = X + (size_t) j * n;
      double norm0 = 0.0;
      for (int i = 0; i < n; ++i) norm0 += xj[i] * xj[i];
      norm0 = std::sqrt(norm0);
      std::copy(xj, xj + n, v.begin());
      std::fill(rcol.begin(), rcol.end(), 0.0);
      for (int pass = 0; pass < 2; ++pass) {
        for (int k = 0; k < rank; ++k) {
          const double* qk = &Q[(size_t) k * n];
          double r = 0.0;
          for (int i = 0; i < n; ++i) r += qk[i] * v[i];
          for (int i = 0; i < n; ++i) v[i] -= r * qk[i];
          rcol[k] += r;
        }
      }
      double nv = 0.0;
      for (int i = 0; i < n; ++i) nv += v[i] * v[i];
      nv = std::sqrt(nv);
      if (!(norm0 > 0.0) || !(nv > tol * norm0)) continue;   // aliased
      for (int i = 0; i < n; ++i) Q[(size_t) rank * n + i] = v[i] / nv;
      for (int k = 0; k < rank; ++k) R[k + (size_t) p * rank] = rcol[k];
      R[rank + (size_t) p * rank] = nv;
      keep.push_back(j);
      ++rank;
    }
  }

  // Coefficients (length p, zeros for aliased columns) for response y (length n)
  void coef(const double* y, double* b) const {
    std::fill(b, b + p, 0.0);
    std::vector<double> z(rank);
    for (int k = 0; k < rank; ++k) {
      const double* qk = &Q[(size_t) k * n];
      double s = 0.0;
      for (int i = 0; i < n; ++i) s += qk[i] * y[i];
      z[k] = s;
    }
    for (int k = rank - 1; k >= 0; --k) {
      double s = z[k];
      for (int m = k + 1; m < rank; ++m) s -= R[k + (size_t) p * m] * z[m];
      z[k] = s / R[k + (size_t) p * k];
    }
    for (int k = 0; k < rank; ++k) b[keep[k]] = z[k];
  }
};

// Projection for a fixed design: coefficient operator B (p x n), prediction
// weights w = x0' B (length n) and leverage h0 = x0' (X'X)^- x0.
struct Proj {
  LS ls;
  std::vector<double> X;   // design copy, n x p column-major
  std::vector<double> B;   // p x n column-major
  std::vector<double> w;   // n
  double h0 = NA_REAL;
  int n = 0, p = 0;

  void build(const std::vector<double>& Xd, int n_, int p_, const double* x0, double tol) {
    n = n_; p = p_; X = Xd;
    ls.decompose(X.data(), n, p, tol);
    B.assign((size_t) p * n, 0.0);
    w.assign(n, 0.0);
    const int r = ls.rank;
    if (r == 0) { h0 = NA_REAL; return; }
    std::vector<double> z(r);
    for (int i = 0; i < n; ++i) {
      for (int k = 0; k < r; ++k) z[k] = ls.Q[(size_t) k * n + i];
      for (int k = r - 1; k >= 0; --k) {
        double s = z[k];
        for (int m = k + 1; m < r; ++m) s -= ls.R[k + (size_t) p * m] * z[m];
        z[k] = s / ls.R[k + (size_t) p * k];
      }
      double wi = 0.0;
      for (int k = 0; k < r; ++k) {
        B[ls.keep[k] + (size_t) p * i] = z[k];
        wi += x0[ls.keep[k]] * z[k];
      }
      w[i] = wi;
    }
    std::vector<double> u(r);
    double h = 0.0;
    for (int k = 0; k < r; ++k) {
      double s = x0[ls.keep[k]];
      for (int m = 0; m < k; ++m) s -= ls.R[m + (size_t) p * k] * u[m];
      u[k] = s / ls.R[k + (size_t) p * k];
      h += u[k] * u[k];
    }
    h0 = h;
  }

  double predict(const double* y) const {
    double s = 0.0;
    for (int i = 0; i < n; ++i) s += w[i] * y[i];
    return s;
  }

  double rss(const double* y) const {
    std::vector<double> b(p, 0.0);
    for (int j = 0; j < p; ++j) {
      double s = 0.0;
      for (int i = 0; i < n; ++i) s += B[j + (size_t) p * i] * y[i];
      b[j] = s;
    }
    double out = 0.0;
    for (int i = 0; i < n; ++i) {
      double f = 0.0;
      for (int j = 0; j < p; ++j) f += X[i + (size_t) n * j] * b[j];
      double e = y[i] - f;
      out += e * e;
    }
    return out;
  }
};

// Gamma GLM with log link fitted as glm.fit() does (IRLS, epsilon 1e-8,
// maxit 25, QR tolerance 1e-11, step halving). Returns convergence flag.
bool gamma_log_glm(const std::vector<double>& X, const std::vector<double>& y,
                   int n, int p, std::vector<double>& beta) {
  const double eps = 1e-8, qr_tol = 1e-11, meps = DBL_EPSILON;
  const int maxit = 25;
  std::vector<double> eta(n), mu(n), z(n), start(p, 0.0), coefold;
  bool have_old = false;
  for (int i = 0; i < n; ++i) { mu[i] = y[i]; eta[i] = std::log(y[i]); }
  auto deviance = [&](const std::vector<double>& m) {
    double d = 0.0;
    for (int i = 0; i < n; ++i) d += -2.0 * (std::log(y[i] / m[i]) - (y[i] - m[i]) / m[i]);
    return d;
  };
  auto update_eta = [&](const std::vector<double>& b) {
    for (int i = 0; i < n; ++i) {
      double e = 0.0;
      for (int j = 0; j < p; ++j) e += X[i + (size_t) n * j] * b[j];
      eta[i] = e;
      mu[i] = std::max(std::exp(e), meps);
    }
  };
  auto valid_mu = [&]() {
    for (int i = 0; i < n; ++i) if (!std::isfinite(mu[i]) || !(mu[i] > 0)) return false;
    return true;
  };
  double devold = deviance(mu);
  LS ls;
  for (int iter = 0; iter < maxit; ++iter) {
    for (int i = 0; i < n; ++i) {
      double mueta = std::max(std::exp(eta[i]), meps);
      z[i] = eta[i] + (y[i] - mu[i]) / mueta;      // IRLS weights are 1 for Gamma/log
    }
    ls.decompose(X.data(), n, p, qr_tol);
    if (ls.rank == 0) return false;
    ls.coef(z.data(), start.data());
    update_eta(start);
    double dev = deviance(mu);
    if (!std::isfinite(dev) || !valid_mu()) {
      if (!have_old) return false;
      int ii = 1;
      while (!std::isfinite(dev) || !valid_mu()) {
        if (ii > maxit) return false;
        ++ii;
        for (int j = 0; j < p; ++j) start[j] = (start[j] + coefold[j]) / 2.0;
        update_eta(start);
        dev = deviance(mu);
      }
    }
    if (std::fabs(dev - devold) / (std::fabs(dev) + 0.1) < eps) {
      beta = start;
      return true;
    }
    devold = dev;
    coefold = start;
    have_old = true;
  }
  return false;
}

// R's quantile(type = 7) on a sorted vector, as in R >= 4.0
inline double q7(const std::vector<double>& s, double prob) {
  const int n = (int) s.size();
  double index = 1.0 + (n - 1) * prob;
  int lo = (int) std::floor(index), hi = (int) std::ceil(index);
  double qs = s[lo - 1];
  double h = index - lo;
  if (index > lo && s[hi - 1] != qs) qs = (1.0 - h) * qs + h * s[hi - 1];
  return qs;
}

inline double median_sorted(const std::vector<double>& s) {
  const int n = (int) s.size();
  const int half = (n + 1) / 2;
  if (n % 2 == 1) return s[half - 1];
  return (s[half - 1] + s[half]) / 2.0;
}

inline double mean_two_pass(const std::vector<double>& v) {
  long double s = 0.0L;
  for (double x : v) s += x;
  long double m = s / v.size();
  long double c = 0.0L;
  for (double x : v) c += (x - m);
  return (double) (m + c / v.size());
}

inline double sd_two_pass(const std::vector<double>& v, double m) {
  long double s = 0.0L;
  for (double x : v) s += (x - m) * (x - m);
  return std::sqrt((double) (s / (v.size() - 1)));
}

// Pool row (0-based station indices, excluding self and invalid entries)
// Leverage of a new point x0 for a decomposed design: h0 = x0' (X'X)^- x0
inline double leverage(const LS& ls, const double* x0) {
  const int r = ls.rank, p = ls.p;
  std::vector<double> u(r);
  double h = 0.0;
  for (int k = 0; k < r; ++k) {
    double s = x0[ls.keep[k]];
    for (int m = 0; m < k; ++m) s -= ls.R[m + (size_t) p * k] * u[m];
    u[k] = s / ls.R[k + (size_t) p * k];
    h += u[k] * u[k];
  }
  return h;
}

inline std::vector<int> pool_row(const int* pool, int n_rows, int K, int row, int self, int n_st) {
  std::vector<int> out;
  out.reserve(K);
  for (int r = 0; r < K; ++r) {
    int j = pool[row + (size_t) n_rows * r];
    if (j == NA_INTEGER) continue;
    j -= 1;
    if (j < 0 || j >= n_st || j == self) continue;
    out.push_back(j);
  }
  return out;
}

} // namespace

// ---------------------------------------------------------------------------
// Monthly statistics by contiguous row groups
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List month_stats_cpp(NumericMatrix x, IntegerVector starts, IntegerVector ends, int nthreads) {
  const int nr = x.nrow(), nc = x.ncol(), ng = starts.size();
  IntegerMatrix n_out(ng, nc);
  NumericMatrix mean_out(ng, nc), sd_out(ng, nc), min_out(ng, nc), max_out(ng, nc);
  const double* xp = REAL(x);
  int* np = INTEGER(n_out);
  double *mp = REAL(mean_out), *sp = REAL(sd_out), *lp = REAL(min_out), *hp = REAL(max_out);
  const int* st = INTEGER(starts);
  const int* en = INTEGER(ends);
  (void) nr;
#pragma omp parallel for schedule(static) num_threads(n_threads(nthreads))
  for (int j = 0; j < nc; ++j) {
    std::vector<double> v;
    for (int g = 0; g < ng; ++g) {
      v.clear();
      for (int d = st[g] - 1; d < en[g]; ++d) {
        double a = xp[d + (size_t) nr * j];
        if (!is_na(a)) v.push_back(a);
      }
      size_t o = g + (size_t) ng * j;
      np[o] = (int) v.size();
      if (v.empty()) { mp[o] = sp[o] = lp[o] = hp[o] = NA_REAL; continue; }
      double m = mean_two_pass(v);
      mp[o] = m;
      sp[o] = v.size() > 1 ? sd_two_pass(v, m) : NA_REAL;
      auto mm = std::minmax_element(v.begin(), v.end());
      lp[o] = *mm.first;
      hp[o] = *mm.second;
    }
  }
  return List::create(_["n"] = n_out, _["mean"] = mean_out, _["sd"] = sd_out,
                      _["min"] = min_out, _["max"] = max_out);
}

// ---------------------------------------------------------------------------
// Monthly Pearson correlation between two matrices (pairs with both values)
// ---------------------------------------------------------------------------
// Average ranks (ties get the mean rank), as rank(ties.method = "average")
inline void avg_rank(std::vector<double>& v) {
  const size_t n = v.size();
  std::vector<size_t> idx(n);
  for (size_t i = 0; i < n; ++i) idx[i] = i;
  std::sort(idx.begin(), idx.end(), [&](size_t a, size_t b) { return v[a] < v[b]; });
  std::vector<double> r(n);
  size_t i = 0;
  while (i < n) {
    size_t j = i;
    while (j + 1 < n && v[idx[j + 1]] == v[idx[i]]) ++j;
    double rk = (i + j) / 2.0 + 1.0;
    for (size_t t = i; t <= j; ++t) r[idx[t]] = rk;
    i = j + 1;
  }
  v = r;
}

// [[Rcpp::export]]
NumericMatrix month_cor_cpp(NumericMatrix O, NumericMatrix P, IntegerVector starts,
                            IntegerVector ends, int min_n, int nthreads, bool spearman = false) {
  const int nr = O.nrow(), nc = O.ncol(), ng = starts.size();
  NumericMatrix out(ng, nc);
  const double *op = REAL(O), *pp = REAL(P);
  double* rp = REAL(out);
  const int* st = INTEGER(starts);
  const int* en = INTEGER(ends);
#pragma omp parallel for schedule(static) num_threads(n_threads(nthreads))
  for (int j = 0; j < nc; ++j) {
    std::vector<double> a, b;
    for (int g = 0; g < ng; ++g) {
      a.clear(); b.clear();
      for (int d = st[g] - 1; d < en[g]; ++d) {
        double x = op[d + (size_t) nr * j], y = pp[d + (size_t) nr * j];
        if (!is_na(x) && !is_na(y)) { a.push_back(x); b.push_back(y); }
      }
      size_t o = g + (size_t) ng * j;
      if ((int) a.size() < min_n) { rp[o] = NA_REAL; continue; }
      if (spearman) { avg_rank(a); avg_rank(b); }
      double ma = mean_two_pass(a), mb = mean_two_pass(b);
      long double sxx = 0, syy = 0, sxy = 0;
      for (size_t i = 0; i < a.size(); ++i) {
        long double da = a[i] - ma, db = b[i] - mb;
        sxx += da * da; syy += db * db; sxy += da * db;
      }
      if (sxx <= 0 || syy <= 0) { rp[o] = NA_REAL; continue; }
      double r = (double) (sxy / std::sqrt(sxx * syy));
      rp[o] = std::max(-1.0, std::min(1.0, r));
    }
  }
  return out;
}

// ---------------------------------------------------------------------------
// Z-score of each value against its first k valid neighbours on the same row
// robust = TRUE: median / (IQR * 0.7413), IQR clamped at 0.1
// robust = FALSE: mean / sd
// ---------------------------------------------------------------------------
// Returns list(z, n): the z-score and the number of neighbours it used
// [[Rcpp::export]]
List neighbour_z_cpp(NumericMatrix V, IntegerMatrix pool, int k, int min_valid,
                     bool robust, int nthreads,
                     Nullable<NumericMatrix> sd_floor = R_NilValue) {
  NumericMatrix fl = sd_floor.isNotNull() ? NumericMatrix(sd_floor.get()) : NumericMatrix(0, 0);
  const bool use_floor = fl.nrow() > 0;
  const double* flp = use_floor ? REAL(fl) : nullptr;
  const int nr = V.nrow(), nc = V.ncol(), K = pool.ncol();
  NumericMatrix out(nr, nc);
  IntegerMatrix nused(nr, nc);
  std::fill(out.begin(), out.end(), NA_REAL);
  const double* vp = REAL(V);
  const int* pp = INTEGER(pool);
  double* op = REAL(out);
  int* np = INTEGER(nused);
#pragma omp parallel for schedule(dynamic, 8) num_threads(n_threads(nthreads))
  for (int i = 0; i < nc; ++i) {
    std::vector<int> cand = pool_row(pp, nc, K, i, i, nc);
    std::vector<double> nb;
    for (int r = 0; r < nr; ++r) {
      double x = vp[r + (size_t) nr * i];
      if (is_na(x)) continue;
      nb.clear();
      for (int j : cand) {
        double y = vp[r + (size_t) nr * j];
        if (!is_na(y)) { nb.push_back(y); if ((int) nb.size() == k) break; }
      }
      if ((int) nb.size() < min_valid) continue;
      double z;
      if (robust) {
        std::sort(nb.begin(), nb.end());
        double med = median_sorted(nb);
        double iqr = q7(nb, 0.75) - q7(nb, 0.25);
        if (!(iqr >= 0.1)) iqr = 0.1;
        z = (x - med) / (iqr * 0.7413);
      } else {
        double m = mean_two_pass(nb);
        double sdv = sd_two_pass(nb, m);
        if (use_floor) {
          double f = flp[r + (size_t) nr * i];
          if (!is_na(f) && !(sdv >= f)) sdv = f;
        }
        z = (x - m) / sdv;
      }
      op[r + (size_t) nr * i] = z;
      np[r + (size_t) nr * i] = (int) nb.size();
    }
  }
  return List::create(_["z"] = out, _["n"] = nused);
}

// ---------------------------------------------------------------------------
// Daily anomaly flags: Z = (Zs + Zt) / 2 on D = obs - pred
//   Zt: robust z within each station-month
//   Zs: robust z against the first k neighbours with a value that day
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List anomaly_flags_cpp(NumericMatrix obs, NumericMatrix pred, IntegerVector starts,
                       IntegerVector ends, IntegerMatrix pool, int k, int min_valid,
                       double threshold, bool return_z, int nthreads) {
  const int nr = obs.nrow(), nc = obs.ncol(), ng = starts.size(), K = pool.ncol();
  const double *op = REAL(obs), *pp = REAL(pred);
  const int* st = INTEGER(starts);
  const int* en = INTEGER(ends);
  const int* pl = INTEGER(pool);
  NumericMatrix zt(nr, nc);
  double* ztp = REAL(zt);
  LogicalMatrix flags(nr, nc);
  int* fp = LOGICAL(flags);
  NumericMatrix zout(return_z ? nr : 0, return_z ? nc : 0);
  double* zop = return_z ? REAL(zout) : nullptr;

  auto D = [&](int d, int j) { return op[d + (size_t) nr * j] - pp[d + (size_t) nr * j]; };

#pragma omp parallel num_threads(n_threads(nthreads))
  {
    std::vector<double> v;
#pragma omp for schedule(static)
    for (int j = 0; j < nc; ++j) {
      for (int g = 0; g < ng; ++g) {
        v.clear();
        for (int d = st[g] - 1; d < en[g]; ++d) { double x = D(d, j); if (!is_na(x)) v.push_back(x); }
        double med = NA_REAL, iqr = 0.1;
        if (!v.empty()) {
          std::sort(v.begin(), v.end());
          med = median_sorted(v);
          iqr = q7(v, 0.75) - q7(v, 0.25);
          if (!(iqr >= 0.1)) iqr = 0.1;
        }
        for (int d = st[g] - 1; d < en[g]; ++d) {
          double x = D(d, j);
          ztp[d + (size_t) nr * j] = (is_na(x) || v.empty()) ? NA_REAL : (x - med) / (iqr * 0.7413);
        }
      }
    }
  }

#pragma omp parallel for schedule(dynamic, 8) num_threads(n_threads(nthreads))
  for (int i = 0; i < nc; ++i) {
    std::vector<int> cand = pool_row(pl, nc, K, i, i, nc);
    std::vector<double> nb;
    for (int d = 0; d < nr; ++d) {
      size_t o = d + (size_t) nr * i;
      fp[o] = 0;
      if (return_z) zop[o] = NA_REAL;
      double x = D(d, i);
      if (is_na(x) || is_na(ztp[o])) continue;
      nb.clear();
      for (int j : cand) {
        double y = D(d, j);
        if (!is_na(y)) { nb.push_back(y); if ((int) nb.size() == k) break; }
      }
      if ((int) nb.size() < min_valid) continue;
      std::sort(nb.begin(), nb.end());
      double med = median_sorted(nb);
      double iqr = q7(nb, 0.75) - q7(nb, 0.25);
      if (!(iqr >= 0.1)) iqr = 0.1;
      double zs = (x - med) / (iqr * 0.7413);
      double z = (zs + ztp[o]) / 2.0;
      if (return_z) zop[o] = z;
      fp[o] = std::fabs(z) > threshold ? 1 : 0;
    }
  }
  return List::create(_["flags"] = flags, _["z"] = zout);
}

// ---------------------------------------------------------------------------
// Robust z-scores of the differences observation - reference (STEAD 2019):
//   temporal: against the other days of the same station-month (median and IQR,
//             the day itself excluded when exclude_day is true);
//   spatial:  against the first k neighbours with a difference that day.
// The spread is IQR * iqr_scale with IQR >= iqr_floor (STEAD 2019: scale 1, floor
// 0.5 C; scale 0.7413 gives z in SD units).
// ---------------------------------------------------------------------------
static inline double q7_skip(const std::vector<double>& s, int skip, double p) {
  // type-7 quantile of the sorted vector s without the element at index skip
  const int n = (int) s.size() - (skip >= 0 ? 1 : 0);
  if (n <= 0) return NA_REAL;
  auto at = [&](int k) { return s[(skip >= 0 && k >= skip) ? k + 1 : k]; };
  if (n == 1) return at(0);
  double h = (n - 1) * p;
  int lo = (int) std::floor(h);
  int hi = std::min(lo + 1, n - 1);
  return at(lo) + (h - lo) * (at(hi) - at(lo));
}

// [[Rcpp::export]]
List anomaly_z_cpp(NumericMatrix obs, NumericMatrix pred, IntegerVector starts,
                   IntegerVector ends, IntegerMatrix pool, int k, int min_valid,
                   double iqr_scale, double iqr_floor, bool exclude_day, int nthreads) {
  const int nr = obs.nrow(), nc = obs.ncol(), ng = starts.size(), K = pool.ncol();
  const double *op = REAL(obs), *pp = REAL(pred);
  const int *st = INTEGER(starts), *en = INTEGER(ends), *pl = INTEGER(pool);
  NumericMatrix zt(nr, nc), zs(nr, nc);
  std::fill(zt.begin(), zt.end(), NA_REAL);
  std::fill(zs.begin(), zs.end(), NA_REAL);
  double *ztp = REAL(zt), *zsp = REAL(zs);
  auto D = [&](int d, int j) { return op[d + (size_t) nr * j] - pp[d + (size_t) nr * j]; };

#pragma omp parallel num_threads(n_threads(nthreads))
  {
    std::vector<double> v;
#pragma omp for schedule(static)
    for (int j = 0; j < nc; ++j) {
      for (int g = 0; g < ng; ++g) {
        v.clear();
        for (int d = st[g] - 1; d < en[g]; ++d) { double x = D(d, j); if (!is_na(x)) v.push_back(x); }
        const int n = (int) v.size();
        if (n < (exclude_day ? 2 : 1)) continue;
        std::sort(v.begin(), v.end());
        double med_all = NA_REAL, sp_all = NA_REAL;
        if (!exclude_day) {
          med_all = q7_skip(v, -1, 0.5);
          sp_all = q7_skip(v, -1, 0.75) - q7_skip(v, -1, 0.25);
          if (!(sp_all >= iqr_floor)) sp_all = iqr_floor;
        }
        for (int d = st[g] - 1; d < en[g]; ++d) {
          double x = D(d, j);
          if (is_na(x)) continue;
          double med = med_all, sp = sp_all;
          if (exclude_day) {
            int idx = (int) (std::lower_bound(v.begin(), v.end(), x) - v.begin());
            med = q7_skip(v, idx, 0.5);
            sp = q7_skip(v, idx, 0.75) - q7_skip(v, idx, 0.25);
            if (!(sp >= iqr_floor)) sp = iqr_floor;
          }
          ztp[d + (size_t) nr * j] = (x - med) / (sp * iqr_scale);
        }
      }
    }
  }

#pragma omp parallel for schedule(dynamic, 8) num_threads(n_threads(nthreads))
  for (int i = 0; i < nc; ++i) {
    std::vector<int> cand = pool_row(pl, nc, K, i, i, nc);
    std::vector<double> nb;
    for (int d = 0; d < nr; ++d) {
      double x = D(d, i);
      if (is_na(x)) continue;
      nb.clear();
      for (int j : cand) {
        double y = D(d, j);
        if (!is_na(y)) { nb.push_back(y); if ((int) nb.size() == k) break; }
      }
      if ((int) nb.size() < min_valid) continue;
      std::sort(nb.begin(), nb.end());
      double med = q7_skip(nb, -1, 0.5);
      double sp = q7_skip(nb, -1, 0.75) - q7_skip(nb, -1, 0.25);
      if (!(sp >= iqr_floor)) sp = iqr_floor;
      zsp[d + (size_t) nr * i] = (x - med) / (sp * iqr_scale);
    }
  }
  return List::create(_["zt"] = zt, _["zs"] = zs);
}

// Robust z of a station-month statistic against its neighbours (STEAD 2019
// correlation check): (x - median) / (q90 - q10), spread floored at `floor`.
// [[Rcpp::export]]
NumericMatrix neighbour_zq_cpp(NumericMatrix V, IntegerMatrix pool, int k, int min_valid,
                               double floor, int nthreads) {
  const int nr = V.nrow(), nc = V.ncol(), K = pool.ncol();
  NumericMatrix out(nr, nc);
  std::fill(out.begin(), out.end(), NA_REAL);
  const double* vp = REAL(V);
  const int* pp = INTEGER(pool);
  double* op = REAL(out);
#pragma omp parallel for schedule(dynamic, 8) num_threads(n_threads(nthreads))
  for (int i = 0; i < nc; ++i) {
    std::vector<int> cand = pool_row(pp, nc, K, i, i, nc);
    std::vector<double> nb;
    for (int r = 0; r < nr; ++r) {
      double x = vp[r + (size_t) nr * i];
      if (is_na(x)) continue;
      nb.clear();
      for (int j : cand) {
        double y = vp[r + (size_t) nr * j];
        if (!is_na(y)) { nb.push_back(y); if ((int) nb.size() == k) break; }
      }
      if ((int) nb.size() < min_valid) continue;
      std::sort(nb.begin(), nb.end());
      double sp = q7_skip(nb, -1, 0.9) - q7_skip(nb, -1, 0.1);
      if (!(sp >= floor)) sp = floor;
      op[r + (size_t) nr * i] = (x - q7_skip(nb, -1, 0.5)) / sp;
    }
  }
  return out;
}

// ---------------------------------------------------------------------------
// Fine monthly references: local regression on neighbours + rough anchor
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List fine_refs_cpp(NumericMatrix obs_mean, NumericMatrix obs_sd, NumericMatrix rm_mean,
                   NumericMatrix rm_sd, NumericMatrix X, IntegerMatrix pool, int k,
                   int min_pts, int nthreads, bool use_self = false) {
  const int nm = obs_mean.nrow(), ns = obs_mean.ncol(), p = X.ncol(), K = pool.ncol();
  NumericMatrix fm_mean = clone(rm_mean), fm_sd = clone(rm_sd);
  const double *om = REAL(obs_mean), *os = REAL(obs_sd), *rmm = REAL(rm_mean),
               *rms = REAL(rm_sd), *xp = REAL(X);
  double *fmm = REAL(fm_mean), *fms = REAL(fm_sd);
  const int* pl = INTEGER(pool);

#pragma omp parallel for schedule(dynamic, 4) num_threads(n_threads(nthreads))
  for (int i = 0; i < ns; ++i) {
    std::vector<int> cand = pool_row(pl, ns, K, i, i, ns);
    std::vector<int> nb;
    std::vector<double> Xd, y, x0(p), b(p), Xs, ys, beta;
    for (int c = 0; c < p; ++c) x0[c] = xp[i + (size_t) ns * c];
    LS ls;
    for (int m = 0; m < nm; ++m) {
      size_t o = m + (size_t) nm * i;
      if (is_na(rmm[o])) continue;
      nb.clear();
      for (int j : cand) {
        if (!is_na(om[m + (size_t) nm * j])) { nb.push_back(j); if ((int) nb.size() == k) break; }
      }
      if (nb.empty()) continue;
      // Rows: neighbours, the rough reference (anchor) and, with use_self, the
      // station's own monthly statistics when its month is complete (STEAD 2019)
      const bool self_ok = use_self && !is_na(om[o]);
      const int nn = (int) nb.size();
      const int n = nn + 1 + (self_ok ? 1 : 0);
      auto row_of = [&](int r) { return r < nn ? nb[r] : i; };
      // Mean: Gaussian linear model
      if (n >= min_pts) {
        Xd.assign((size_t) n * p, 0.0);
        y.assign(n, 0.0);
        for (int r = 0; r < n; ++r) {
          int row = row_of(r);
          for (int c = 0; c < p; ++c) Xd[r + (size_t) n * c] = xp[row + (size_t) ns * c];
          y[r] = r < nn ? om[m + (size_t) nm * nb[r]] : (r == nn ? rmm[o] : om[o]);
        }
        ls.decompose(Xd.data(), n, p, 1e-7);
        if (ls.rank > 0) {
          ls.coef(y.data(), b.data());
          double s = 0.0;
          for (int c = 0; c < p; ++c) s += x0[c] * b[c];
          fmm[o] = s;
        }
      }
      // SD: Gamma GLM with log link on strictly positive values
      Xs.clear(); ys.clear();
      int ns_ok = 0;
      std::vector<int> rows;
      for (int r = 0; r < n; ++r) {
        double v = r < nn ? os[m + (size_t) nm * nb[r]] : (r == nn ? rms[o] : os[o]);
        if (!is_na(v) && v > 0.001) { rows.push_back(row_of(r)); ys.push_back(v); ++ns_ok; }
      }
      if (ns_ok >= min_pts) {
        Xs.assign((size_t) ns_ok * p, 0.0);
        for (int r = 0; r < ns_ok; ++r)
          for (int c = 0; c < p; ++c) Xs[r + (size_t) ns_ok * c] = xp[rows[r] + (size_t) ns * c];
        if (gamma_log_glm(Xs, ys, ns_ok, p, beta)) {
          double s = 0.0;
          for (int c = 0; c < p; ++c) s += x0[c] * beta[c];
          fms[o] = std::exp(s);
        }
      }
    }
  }
  return List::create(_["fm_mean"] = fm_mean, _["fm_sd"] = fm_sd);
}

// ---------------------------------------------------------------------------
// Daily reference values: regression on the first k neighbours with data that
// day plus the station's smooth daily anchor. The projection is cached while
// the neighbour set does not change.
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List daily_rv_cpp(NumericMatrix Y, NumericMatrix X, IntegerMatrix pool, NumericMatrix C,
                  LogicalMatrix ok, IntegerVector lo, IntegerVector hi, NumericVector w,
                  IntegerVector mon, IntegerVector days, int k, int min_valid,
                  bool want_unc, bool want_wa, int nthreads) {
  const int nr = Y.nrow(), ns = Y.ncol(), p = X.ncol(), K = pool.ncol(), nm = C.nrow();
  const int nd = days.size();
  NumericMatrix pred(nd, ns), unc(want_unc ? nd : 0, want_unc ? ns : 0),
                wa(want_wa ? nd : 0, want_wa ? ns : 0);
  std::fill(pred.begin(), pred.end(), NA_REAL);
  std::fill(unc.begin(), unc.end(), NA_REAL);
  std::fill(wa.begin(), wa.end(), NA_REAL);
  const double *yp = REAL(Y), *xp = REAL(X), *cp = REAL(C), *wp = REAL(w);
  const int *okp = LOGICAL(ok), *lop = INTEGER(lo), *hip = INTEGER(hi), *mop = INTEGER(mon),
            *dp = INTEGER(days), *pl = INTEGER(pool);
  double *pp = REAL(pred), *up = want_unc ? REAL(unc) : nullptr, *ap = want_wa ? REAL(wa) : nullptr;

#pragma omp parallel for schedule(dynamic, 2) num_threads(n_threads(nthreads))
  for (int i = 0; i < ns; ++i) {
    std::vector<int> cand = pool_row(pl, ns, K, i, i, ns);
    std::vector<int> nb, prev;
    std::vector<double> Xd, yv, x0(p);
    for (int c = 0; c < p; ++c) x0[c] = xp[i + (size_t) ns * c];
    Proj P;
    bool have = false;
    for (int t = 0; t < nd; ++t) {
      const int d = dp[t] - 1;
      const int m = mop[d] - 1;
      if (!okp[m + (size_t) nm * i]) continue;
      const double a = (1.0 - wp[d]) * cp[(lop[d] - 1) + (size_t) nm * i] +
                       wp[d] * cp[(hip[d] - 1) + (size_t) nm * i];
      if (is_na(a)) continue;
      nb.clear();
      for (int j : cand) {
        if (!is_na(yp[d + (size_t) nr * j])) { nb.push_back(j); if ((int) nb.size() == k) break; }
      }
      if ((int) nb.size() < min_valid) continue;
      const int n = (int) nb.size() + 1;
      if (n <= p) continue;
      if (!have || nb != prev) {
        Xd.assign((size_t) n * p, 0.0);
        for (int r = 0; r < n; ++r) {
          int row = r < n - 1 ? nb[r] : i;
          for (int c = 0; c < p; ++c) Xd[r + (size_t) n * c] = xp[row + (size_t) ns * c];
        }
        P.build(Xd, n, p, x0.data(), 1e-7);
        prev = nb;
        have = true;
      }
      if (P.ls.rank == 0) continue;
      yv.resize(n);
      for (int r = 0; r < n - 1; ++r) yv[r] = yp[d + (size_t) nr * nb[r]];
      yv[n - 1] = a;
      const size_t o = t + (size_t) nd * i;
      pp[o] = P.predict(yv.data());
      if (want_wa) ap[o] = P.w[n - 1];
      if (want_unc) {
        const int rdf = n - P.ls.rank;
        if (rdf > 0) up[o] = std::sqrt(P.rss(yv.data()) / rdf);
      }
    }
  }
  return List::create(_["pred"] = pred, _["unc"] = unc, _["wa"] = wa);
}

// ---------------------------------------------------------------------------
// Exact update of daily predictions when only the anchors changed:
// pred_new = pred_old + wa * (anchor_new - anchor_old). Days where the anchor
// availability changed are reported for a full recomputation.
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List anchor_delta_cpp(NumericMatrix pred, NumericMatrix wa, NumericMatrix C_old,
                      LogicalMatrix ok_old, NumericMatrix C_new, LogicalMatrix ok_new,
                      IntegerVector lo, IntegerVector hi, NumericVector w, IntegerVector mon,
                      int nthreads) {
  const int nr = pred.nrow(), ns = pred.ncol(), nm = C_old.nrow();
  NumericMatrix out = clone(pred);
  LogicalMatrix redo_cell(nr, ns);
  double* op = REAL(out);
  int* rp = LOGICAL(redo_cell);
  const double *wap = REAL(wa), *c0 = REAL(C_old), *c1 = REAL(C_new), *wp = REAL(w);
  const int *k0 = LOGICAL(ok_old), *k1 = LOGICAL(ok_new), *lop = INTEGER(lo), *hip = INTEGER(hi),
            *mop = INTEGER(mon);
#pragma omp parallel for schedule(static) num_threads(n_threads(nthreads))
  for (int i = 0; i < ns; ++i) {
    for (int d = 0; d < nr; ++d) {
      const int m = mop[d] - 1;
      const size_t l = (lop[d] - 1) + (size_t) nm * i, h = (hip[d] - 1) + (size_t) nm * i;
      double a0 = k0[m + (size_t) nm * i] ? (1.0 - wp[d]) * c0[l] + wp[d] * c0[h] : NA_REAL;
      double a1 = k1[m + (size_t) nm * i] ? (1.0 - wp[d]) * c1[l] + wp[d] * c1[h] : NA_REAL;
      const size_t o = d + (size_t) nr * i;
      rp[o] = 0;
      if (is_na(a0) != is_na(a1)) { rp[o] = 1; continue; }
      if (is_na(a0) || is_na(op[o])) continue;
      op[o] += wap[o] * (a1 - a0);
    }
  }
  LogicalVector redo(nr);
  for (int d = 0; d < nr; ++d) {
    int any = 0;
    for (int i = 0; i < ns && !any; ++i) any = rp[d + (size_t) nr * i];
    redo[d] = any;
  }
  return List::create(_["pred"] = out, _["redo"] = redo);
}

// ---------------------------------------------------------------------------
// Grid core for a chunk of pixels: monthly references and daily raw values
// ---------------------------------------------------------------------------
// [[Rcpp::export]]
List grid_local_cpp(NumericMatrix st_mean, NumericMatrix st_sd, NumericMatrix m_obs,
                    NumericMatrix stX, NumericMatrix gX, IntegerMatrix pool,
                    NumericMatrix st_xyz, NumericMatrix g_xyz, int k, int min_neibs,
                    int min_pts, double max_lev, int method, double power, double d0,
                    int nthreads, Nullable<NumericMatrix> anchor = R_NilValue) {
  // method 0: daily regression on the covariates (values of m_obs are temperatures)
  // method 1: inverse-distance weighted mean of station anomalies (m_obs holds anomalies)
  // method 2: as 0 with the pixel's daily reference (anchor, nday x npix) as an
  //           extra pseudo-observation at the pixel (STEAD 2019)
  // method 3: monthly references only
  NumericMatrix anc = anchor.isNotNull() ? NumericMatrix(anchor.get()) : NumericMatrix(0, 0);
  if (method == 2 && (anc.nrow() != m_obs.nrow() || anc.ncol() != gX.nrow()))
    Rcpp::stop("'anchor' must be a days x pixels matrix for method 2");
  const double* ancp = method == 2 ? REAL(anc) : nullptr;
  const int nmb = st_mean.nrow(), ns = st_mean.ncol(), nday = m_obs.nrow(),
            npix = gX.nrow(), p = gX.ncol(), K = pool.ncol(), nc = st_xyz.ncol();
  NumericMatrix ref_mean(nmb, npix), ref_sd(nmb, npix), ref_se(nmb, npix), raw(nday, npix),
                unc(nday, npix);
  std::fill(ref_mean.begin(), ref_mean.end(), NA_REAL);
  std::fill(ref_sd.begin(), ref_sd.end(), NA_REAL);
  std::fill(ref_se.begin(), ref_se.end(), NA_REAL);
  std::fill(raw.begin(), raw.end(), NA_REAL);
  std::fill(unc.begin(), unc.end(), NA_REAL);
  const double *smp = REAL(st_mean), *ssp = REAL(st_sd), *obp = REAL(m_obs), *sxp = REAL(stX),
               *gxp = REAL(gX), *sxyz = REAL(st_xyz), *gxyz = REAL(g_xyz);
  const int* pl = INTEGER(pool);
  double *rmp = REAL(ref_mean), *rsp = REAL(ref_sd), *rep = REAL(ref_se), *rwp = REAL(raw),
         *ucp = REAL(unc);

  auto sd_vec = [](const std::vector<double>& v) {
    if (v.size() < 2) return (double) NA_REAL;
    double m = mean_two_pass(v);
    return sd_two_pass(v, m);
  };

#pragma omp parallel for schedule(dynamic, 16) num_threads(n_threads(nthreads))
  for (int q = 0; q < npix; ++q) {
    std::vector<int> cand = pool_row(pl, npix, K, q, -1, ns);
    std::vector<double> x0(p), Xd, yv, b(p), wd(cand.size());
    for (int c = 0; c < p; ++c) x0[c] = gxp[q + (size_t) npix * c];
    for (size_t r = 0; r < cand.size(); ++r) {
      double s = 0.0;
      for (int c = 0; c < nc; ++c) {
        double dd = gxyz[q + (size_t) npix * c] - sxyz[cand[r] + (size_t) ns * c];
        s += dd * dd;
      }
      wd[r] = power == 0.0 ? 1.0 : 1.0 / std::pow(std::sqrt(s) + d0, power);
    }
    std::vector<int> nb, prev;
    std::vector<double> wv;
    LS ls;
    auto build_X = [&](const std::vector<int>& rows, int n) {
      Xd.assign((size_t) n * p, 0.0);
      for (int r = 0; r < n; ++r)
        for (int c = 0; c < p; ++c) Xd[r + (size_t) n * c] = sxp[rows[r] + (size_t) ns * c];
    };
    // Local regression of a monthly field; the neighbourhood is doubled while the
    // pixel lies outside the covariate range of its neighbours (leverage > max_lev)
    auto local_ref = [&](const double* src, int m, double* se) -> double {
      nb.clear(); yv.clear();
      for (int j : cand) {
        double v = src[m + (size_t) nmb * j];
        if (!is_na(v)) { nb.push_back(j); yv.push_back(v); }
      }
      const int navail = (int) nb.size();
      if (navail < min_neibs) return NA_REAL;
      int kk = k;
      while (true) {
        const int n = std::min(kk, navail);
        if (n < min_pts) {
          std::vector<double> y1(yv.begin(), yv.begin() + n);
          if (se) *se = sd_vec(y1);
          return mean_two_pass(y1);
        }
        build_X(nb, n);
        ls.decompose(Xd.data(), n, p, 1e-7);
        if (ls.rank == 0) return NA_REAL;
        const double h0 = leverage(ls, x0.data());
        if (h0 <= max_lev || n == navail) {
          ls.coef(yv.data(), b.data());
          double s = 0.0;
          for (int c = 0; c < p; ++c) s += x0[c] * b[c];
          if (se) {
            const int dof = n - ls.rank;
            if (dof > 0) {
              double rss = 0.0;
              for (int r = 0; r < n; ++r) {
                double f = 0.0;
                for (int c = 0; c < p; ++c) f += Xd[r + (size_t) n * c] * b[c];
                rss += (yv[r] - f) * (yv[r] - f);
              }
              *se = std::sqrt(rss / dof * (1.0 + h0));
            } else {
              *se = NA_REAL;
            }
          }
          return s;
        }
        kk *= 2;
      }
    };
    bool any_ref = false;
    for (int m = 0; m < nmb; ++m) {
      double se = NA_REAL;
      double a = local_ref(smp, m, &se);
      rmp[m + (size_t) nmb * q] = a;
      rep[m + (size_t) nmb * q] = se;
      rsp[m + (size_t) nmb * q] = local_ref(ssp, m, nullptr);
      if (!is_na(a)) any_ref = true;
    }
    if (!any_ref || method == 3) continue;

    if (method == 1) {
      for (int d = 0; d < nday; ++d) {
        yv.clear(); wv.clear();
        for (size_t r = 0; r < cand.size(); ++r) {
          double v = obp[d + (size_t) nday * cand[r]];
          if (!is_na(v)) { yv.push_back(v); wv.push_back(wd[r]); if ((int) yv.size() == k) break; }
        }
        const int n = (int) yv.size();
        if (n < min_neibs) continue;
        double sw = 0.0, s = 0.0;
        for (int i = 0; i < n; ++i) { sw += wv[i]; s += wv[i] * yv[i]; }
        const size_t o = d + (size_t) nday * q;
        rwp[o] = s / sw;
        // weighted RMS of the leave-one-out errors among the neighbours
        double e2 = 0.0;
        for (int i = 0; i < n; ++i) {
          double mi = (s - wv[i] * yv[i]) / (sw - wv[i]);
          e2 += wv[i] * (yv[i] - mi) * (yv[i] - mi);
        }
        ucp[o] = std::sqrt(e2 / sw);
      }
      continue;
    }

    Proj P;
    bool have = false;
    for (int d = 0; d < nday; ++d) {
      nb.clear(); yv.clear();
      for (int j : cand) {
        double v = obp[d + (size_t) nday * j];
        if (!is_na(v)) { nb.push_back(j); yv.push_back(v); if ((int) nb.size() == k) break; }
      }
      const int nobs = (int) nb.size();
      if (nobs < min_neibs) continue;
      const size_t o = d + (size_t) nday * q;
      double av = NA_REAL;
      if (method == 2) {
        av = ancp[o];
        if (is_na(av)) continue;
        yv.push_back(av);
      }
      const int n = (int) yv.size();
      if (n < min_pts) {
        rwp[o] = mean_two_pass(yv);
        ucp[o] = sd_vec(yv);
        continue;
      }
      if (!have || nb != prev) {
        build_X(nb, nobs);
        if (method == 2) {
          // append the pixel as the last row
          std::vector<double> X2((size_t) n * p);
          for (int c = 0; c < p; ++c) {
            for (int r = 0; r < nobs; ++r) X2[r + (size_t) n * c] = Xd[r + (size_t) nobs * c];
            X2[nobs + (size_t) n * c] = x0[c];
          }
          Xd.swap(X2);
        }
        P.build(Xd, n, p, x0.data(), 1e-7);
        prev = nb;
        have = true;
      }
      if (P.ls.rank == 0) continue;
      rwp[o] = P.predict(yv.data());
      const int dof = n - P.ls.rank;
      if (dof > 0) {
        double sigma = std::sqrt(P.rss(yv.data()) / dof);
        ucp[o] = std::isfinite(P.h0) ? sigma * std::sqrt(1.0 + P.h0) : sd_vec(yv);
      } else {
        ucp[o] = sd_vec(yv);
      }
    }
  }
  return List::create(_["ref_mean"] = ref_mean, _["ref_sd"] = ref_sd, _["ref_se"] = ref_se,
                      _["raw"] = raw, _["unc"] = unc);
}

// [[Rcpp::export]]
int openmp_threads_available() {
#ifdef _OPENMP
  return omp_get_num_procs();
#else
  return 1;
#endif
}
