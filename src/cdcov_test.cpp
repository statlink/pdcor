// Fast conditional distance covariance test of Wang et al. (2015, JASA).
//
// For a weight vector w = K[, i] with W = sum(w), the weighted double-centred
// inner product of Wang et al. satisfies
//
//   sum_{k,j} w_k w_j A_kj B_kj / W^2
//     = w'(Dx o Dy)w / W^2 - 2 sum_k w_k (Dx w)_k (Dy w)_k / W^3
//       + (w'Dx w)(w'Dy w) / W^4,
//
// because weighted double centring is an orthogonal projection under the
// weighted inner product. No n x n centred matrices are needed: for each i we
// only need Dx w and (Dx o Dy) w, computed in one fused pass. Dy w does not
// change across bootstrap replicates and is computed once. Bootstrap
// replicates run in parallel with OpenMP.

#include <Rcpp.h>
#include <vector>
#include <algorithm>
#include <cmath>
#ifdef _OPENMP
#include <omp.h>
#endif

namespace {

// Accumulate, for columns i in [i0, i1), the scalars
//   t1_i = w_i'(D o E) w_i,  s2_i = sum_k w_ik (D w_i)_k (E w_i)_k,  s3_i = w_i' D w_i
// D, E, K, EK are n x n column-major; D, E, K symmetric.
inline void fused_block(const double *D, const double *E, const double *K, const double *EK,
                        std::size_t n, std::size_t i0, std::size_t i1,
                        double *t1, double *s2, double *s3) {
  std::size_t i = i0;
  // blocks of 4 columns of K
  for (; i + 4 <= i1; i += 4) {
    const double *w0 = K + (i + 0) * n, *w1 = K + (i + 1) * n,
                 *w2 = K + (i + 2) * n, *w3 = K + (i + 3) * n;
    const double *g0 = EK + (i + 0) * n, *g1 = EK + (i + 1) * n,
                 *g2 = EK + (i + 2) * n, *g3 = EK + (i + 3) * n;
    double T0 = 0, T1 = 0, T2 = 0, T3 = 0;
    double S0 = 0, S1 = 0, S2 = 0, S3 = 0;
    double R0 = 0, R1 = 0, R2 = 0, R3 = 0;
    for (std::size_t k = 0; k < n; ++k) {
      const double *dk = D + k * n, *ek = E + k * n;
      double u0 = 0, u1 = 0, u2 = 0, u3 = 0, v0 = 0, v1 = 0, v2 = 0, v3 = 0;
#ifdef _OPENMP
#pragma omp simd reduction(+:u0,u1,u2,u3,v0,v1,v2,v3)
#endif
      for (std::size_t j = 0; j < n; ++j) {
        const double d = dk[j];
        const double de = d * ek[j];
        u0 += d * w0[j]; u1 += d * w1[j]; u2 += d * w2[j]; u3 += d * w3[j];
        v0 += de * w0[j]; v1 += de * w1[j]; v2 += de * w2[j]; v3 += de * w3[j];
      }
      const double a0 = w0[k], a1 = w1[k], a2 = w2[k], a3 = w3[k];
      T0 += a0 * v0; T1 += a1 * v1; T2 += a2 * v2; T3 += a3 * v3;
      R0 += a0 * u0; R1 += a1 * u1; R2 += a2 * u2; R3 += a3 * u3;
      S0 += a0 * u0 * g0[k]; S1 += a1 * u1 * g1[k];
      S2 += a2 * u2 * g2[k]; S3 += a3 * u3 * g3[k];
    }
    t1[i] = T0; t1[i + 1] = T1; t1[i + 2] = T2; t1[i + 3] = T3;
    s2[i] = S0; s2[i + 1] = S1; s2[i + 2] = S2; s2[i + 3] = S3;
    s3[i] = R0; s3[i + 1] = R1; s3[i + 2] = R2; s3[i + 3] = R3;
  }
  // remaining columns
  for (; i < i1; ++i) {
    const double *w = K + i * n, *g = EK + i * n;
    double T = 0, S = 0, R = 0;
    for (std::size_t k = 0; k < n; ++k) {
      const double *dk = D + k * n, *ek = E + k * n;
      double u = 0, v = 0;
#ifdef _OPENMP
#pragma omp simd reduction(+:u,v)
#endif
      for (std::size_t j = 0; j < n; ++j) {
        const double d = dk[j];
        u += d * w[j];
        v += d * ek[j] * w[j];
      }
      T += w[k] * v; R += w[k] * u; S += w[k] * u * g[k];
    }
    t1[i] = T; s2[i] = S; s3[i] = R;
  }
}

// Combine the per-i scalars into the overall statistic (and optionally cdc_i).
inline double combine(std::size_t n, const double *W, const double *s4,
                      const double *t1, const double *s2, const double *s3,
                      double *cdc_out) {
  double stat = 0.0;
  const double dn = (double) n;
  for (std::size_t i = 0; i < n; ++i) {
    const double Wi = W[i], W2 = Wi * Wi;
    const double cdc = t1[i] / W2 - 2.0 * s2[i] / (W2 * Wi) + s3[i] * s4[i] / (W2 * W2);
    if (cdc_out) cdc_out[i] = cdc;
    const double r = Wi / dn, r2 = r * r;
    stat += 12.0 * r2 * r2 * cdc;
  }
  return stat / dn;
}

} // namespace

namespace {

// full n x n column-major distance matrix. If is_dist, x already holds
// distances (lower triangle used, zero diagonal); otherwise Euclidean
// distances between the rows of x raised to the power index.
std::vector<double> distance_matrix(const Rcpp::NumericMatrix &x, bool is_dist, double index) {
  const std::size_t n = x.nrow(), p = x.ncol();
  std::vector<double> out(n * n, 0.0);
  if (is_dist) {
    for (std::size_t j = 0; j < n; ++j)
      for (std::size_t i = j + 1; i < n; ++i) {
        const double v = x(i, j);
        out[i + j * n] = v; out[j + i * n] = v;
      }
    return out;
  }
  for (std::size_t j = 0; j < n; ++j)
    for (std::size_t i = j + 1; i < n; ++i) {
      double s = 0.0;
      for (std::size_t c = 0; c < p; ++c) {
        const double d = x(i, c) - x(j, c);
        s += d * d;
      }
      double v = std::sqrt(s);
      if (index != 1.0) v = std::pow(v, index);
      out[i + j * n] = v; out[j + i * n] = v;
    }
  return out;
}

// Gaussian kernel weights K_ij = kconst * exp(-0.5 * ||zt_i - zt_j||^2), column-major
std::vector<double> gaussian_kernel(const Rcpp::NumericMatrix &zt, double kconst) {
  const std::size_t n = zt.nrow(), d = zt.ncol();
  std::vector<double> K(n * n);
  for (std::size_t j = 0; j < n; ++j) {
    K[j + j * n] = kconst;
    for (std::size_t i = j + 1; i < n; ++i) {
      double s = 0.0;
      for (std::size_t c = 0; c < d; ++c) {
        const double t = zt(i, c) - zt(j, c);
        s += t * t;
      }
      const double v = kconst * std::exp(-0.5 * s);
      K[i + j * n] = v; K[j + i * n] = v;
    }
  }
  return K;
}

// Local conditional distance correlation for column i of K (p = K[, i] / W):
//   pass 1: alpha = Dx p - (p'Dx p)/2, beta = Dy p - (p'Dy p)/2, so that the
//           weighted double-centred matrices are A_kj = Dx_kj - alpha_k - alpha_j
//           and B_kj = Dy_kj - beta_k - beta_j;
//   pass 2: Sxy = sum_kj p_k p_j A_kj B_kj (and Sxx, Syy) over the lower triangle.
// Accumulating the centred products directly (rather than expanding them) keeps
// full accuracy when the kernel weights are concentrated on a few observations.
inline double cdcor_one(const double *Dx, const double *Dy, const double *w, double W,
                        std::size_t n, double *p, double *al, double *be) {
  for (std::size_t j = 0; j < n; ++j) p[j] = w[j] / W;
  double mx = 0.0, my = 0.0;
  for (std::size_t k = 0; k < n; ++k) {
    const double *dx = Dx + k * n, *dy = Dy + k * n;
    double u = 0.0, v = 0.0;
#ifdef _OPENMP
#pragma omp simd reduction(+:u,v)
#endif
    for (std::size_t j = 0; j < n; ++j) { u += dx[j] * p[j]; v += dy[j] * p[j]; }
    al[k] = u; be[k] = v;
    mx += p[k] * u; my += p[k] * v;
  }
  for (std::size_t k = 0; k < n; ++k) { al[k] -= 0.5 * mx; be[k] -= 0.5 * my; }

  double sxy = 0.0, sxx = 0.0, syy = 0.0;
  for (std::size_t k = 0; k < n; ++k) {
    const double *dx = Dx + k * n, *dy = Dy + k * n;
    const double ak = al[k], bk = be[k];
    double rxy = 0.0, rxx = 0.0, ryy = 0.0;
#ifdef _OPENMP
#pragma omp simd reduction(+:rxy,rxx,ryy)
#endif
    for (std::size_t j = 0; j < k; ++j) {
      const double A = dx[j] - ak - al[j], B = dy[j] - bk - be[j], pA = p[j] * A;
      rxy += pA * B; rxx += pA * A; ryy += p[j] * B * B;
    }
    const double Ad = -2.0 * ak, Bd = -2.0 * bk, pk = p[k];
    sxy += pk * (2.0 * rxy + pk * Ad * Bd);
    sxx += pk * (2.0 * rxx + pk * Ad * Ad);
    syy += pk * (2.0 * ryy + pk * Bd * Bd);
  }
  const double den = sxx * syy;
  return den > 0.0 ? sxy / std::sqrt(den) : 0.0;
}

} // namespace

// Conditional distance correlation: returns the per-observation values and their mean.
// [[Rcpp::export(.cdcor_cpp)]]
Rcpp::List cdcor_cpp(Rcpp::NumericMatrix x, Rcpp::NumericMatrix y, Rcpp::NumericMatrix zt,
                     double kconst, int ncores, bool xdist, bool ydist, double index) {
  const std::size_t n = x.nrow();
  std::vector<double> Dx = distance_matrix(x, xdist, index);
  std::vector<double> Dy = distance_matrix(y, ydist, index);
  std::vector<double> K = gaussian_kernel(zt, kconst);
  std::vector<double> W(n, 0.0);
  for (std::size_t i = 0; i < n; ++i) {
    double s = 0.0;
    for (std::size_t j = 0; j < n; ++j) s += K[j + i * n];
    W[i] = s;
  }
  int nth = 1;
#ifdef _OPENMP
  nth = ncores < 1 ? 1 : ncores;
#endif
  Rcpp::NumericVector cdc(n);
  double *out = cdc.begin();
#ifdef _OPENMP
#pragma omp parallel num_threads(nth)
#endif
  {
    std::vector<double> p(n), al(n), be(n);
#ifdef _OPENMP
#pragma omp for schedule(dynamic, 4)
#endif
    for (long ii = 0; ii < (long) n; ++ii)
      out[ii] = cdcor_one(Dx.data(), Dy.data(), &K[(std::size_t) ii * n], W[ii], n,
                          p.data(), al.data(), be.data());
  }
  double stat = 0.0;
  for (std::size_t i = 0; i < n; ++i) stat += out[i];
  return Rcpp::List::create(Rcpp::Named("stat") = stat / (double) n, Rcpp::Named("cdc") = cdc);
}

// zt: conditioning variable already scaled by the bandwidth in R, so that
// K_ij = kconst * exp(-0.5 * ||zt_i - zt_j||^2).
// [[Rcpp::export(.cdcov_test_cpp)]]
Rcpp::List cdcov_test_cpp(Rcpp::NumericMatrix x, Rcpp::NumericMatrix y, Rcpp::NumericMatrix zt,
                          double kconst, int R, int ncores, bool xdist, bool ydist, double index) {
  const std::size_t n = x.nrow(), d = zt.ncol();

  std::vector<double> Dx = distance_matrix(x, xdist, index);
  std::vector<double> Dy = distance_matrix(y, ydist, index);

  std::vector<double> K = gaussian_kernel(zt, kconst);

  int nth = 1;
#ifdef _OPENMP
  nth = ncores < 1 ? 1 : ncores;
#endif

  // fixed quantities: W_i, EK = Dy K, s4_i = w_i' Dy w_i
  std::vector<double> W(n, 0.0), EK(n * n), s4(n, 0.0);
  for (std::size_t i = 0; i < n; ++i) {
    double s = 0.0;
    for (std::size_t j = 0; j < n; ++j) s += K[j + i * n];
    W[i] = s;
  }
#ifdef _OPENMP
#pragma omp parallel for num_threads(nth) schedule(static)
#endif
  for (long ii = 0; ii < (long) n; ++ii) {
    const std::size_t i = ii;
    const double *w = &K[i * n];
    double s = 0.0;
    for (std::size_t k = 0; k < n; ++k) {
      const double *ek = &Dy[k * n];
      double u = 0.0;
      for (std::size_t j = 0; j < n; ++j) u += ek[j] * w[j];
      EK[k + i * n] = u;
      s += w[k] * u;
    }
    s4[i] = s;
  }

  // observed statistic
  std::vector<double> t1(n), s2(n), s3(n), cdc(n);
  {
    const long nblk = (long) ((n + 3) / 4);
#ifdef _OPENMP
#pragma omp parallel for num_threads(nth) schedule(dynamic, 1)
#endif
    for (long b = 0; b < nblk; ++b) {
      const std::size_t i0 = 4 * b, i1 = std::min(n, i0 + 4);
      fused_block(Dx.data(), Dy.data(), K.data(), EK.data(), n, i0, i1,
                  t1.data(), s2.data(), s3.data());
    }
  }
  const double stat = combine(n, W.data(), s4.data(), t1.data(), s2.data(), s3.data(), cdc.data());

  Rcpp::List res;
  res["stat"] = stat;
  res["cdc"] = cdc;
  if (R <= 0) return res;

  // local bootstrap indices: X*_i drawn from X_1..X_n with probabilities
  // K[i, ] / W_i. Generated serially with R's RNG (respects set.seed()).
  const std::size_t B = R;
  std::vector<unsigned int> idx(B * n);
  {
    std::vector<double> cum(n);
    for (std::size_t i = 0; i < n; ++i) {
      double s = 0.0;
      for (std::size_t j = 0; j < n; ++j) { s += K[j + i * n]; cum[j] = s; }
      for (std::size_t b = 0; b < B; ++b) {
        const double u = unif_rand() * s;
        std::size_t pos = std::upper_bound(cum.begin(), cum.end(), u) - cum.begin();
        if (pos >= n) pos = n - 1;
        idx[b * n + i] = (unsigned int) pos;
      }
    }
  }

  // bootstrap statistics, in parallel over replicates
  std::vector<double> boot(B);
#ifdef _OPENMP
#pragma omp parallel num_threads(nth)
#endif
  {
    std::vector<double> Ds(n * n), bt1(n), bs2(n), bs3(n);
#ifdef _OPENMP
#pragma omp for schedule(dynamic, 1)
#endif
    for (long bb = 0; bb < (long) B; ++bb) {
      const unsigned int *p = &idx[bb * n];
      for (std::size_t k = 0; k < n; ++k) {
        const double *src = &Dx[(std::size_t) p[k] * n];
        double *dst = &Ds[k * n];
        for (std::size_t j = 0; j < n; ++j) dst[j] = src[p[j]];
      }
      fused_block(Ds.data(), Dy.data(), K.data(), EK.data(), n, 0, n,
                  bt1.data(), bs2.data(), bs3.data());
      boot[bb] = combine(n, W.data(), s4.data(), bt1.data(), bs2.data(), bs3.data(), nullptr);
    }
  }
  res["boot"] = boot;
  return res;
}
