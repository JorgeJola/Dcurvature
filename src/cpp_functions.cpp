#include <Rcpp.h>
#include <algorithm>
#include <cmath>


static bool circumcenter_kappa(const double a1, const double b1, const double a2, const double b2,
                               const double a3, const double b3, double* cx, double* cy,
                               double* r) {
  const double D = 2.0 * (a1 * (b2 - b3) + a2 * (b3 - b1) + a3 * (b1 - b2));
  if (std::abs(D) < 1e-12) {
    return false;
  }
  *cx = ((a1 * a1 + b1 * b1) * (b2 - b3) + (a2 * a2 + b2 * b2) * (b3 - b1) +
         (a3 * a3 + b3 * b3) * (b1 - b2)) /
        D;
  *cy = ((a1 * a1 + b1 * b1) * (a3 - a2) + (a2 * a2 + b2 * b2) * (a1 - a3) +
         (a3 * a3 + b3 * b3) * (a2 - a1)) /
        D;
  const double dx = *cx - a1;
  const double dy = *cy - b1;
  *r = std::sqrt(dx * dx + dy * dy);
  return true;
}

static double area_tri(const double x1, const double y1, const double x2, const double y2,
                       const double x3, const double y3) {
  return 0.5 * std::abs(x1 * (y2 - y3) + x2 * (y3 - y1) + x3 * (y1 - y2));
}

// [[Rcpp::export]]
Rcpp::NumericVector curvature(const Rcpp::NumericMatrix& data) {
  if (data.ncol() < 2) {
    Rcpp::stop("Input data must have at least two columns (x, y).");
  }
  const int m = data.nrow();
  Rcpp::NumericVector result(m);
  if (m < 3) {
    std::fill(result.begin(), result.end(), NA_REAL);
    return result;
  }

  result[0] = 0.0;
  result[m - 1] = 0.0;

  for (int i = 0; i <= m - 3; ++i) {
    const double a1 = data(i, 0), b1 = data(i, 1);
    const double a2 = data(i + 1, 0), b2 = data(i + 1, 1);
    const double a3 = data(i + 2, 0), b3 = data(i + 2, 1);

    double cx = 0.0, cy = 0.0, r = 0.0;
    if (!circumcenter_kappa(a1, b1, a2, b2, a3, b3, &cx, &cy, &r)) {
      result[i + 1] = 0.0;
      continue;
    }

    const double chord = (a3 - a1) * (a3 - a1) + (b3 - b1) * (b3 - b1);
    const double rr = r * r;
    double cos_tk = 1.0 - chord / (2.0 * rr);
    if (cos_tk > 1.0) {
      cos_tk = 1.0;
    }
    if (cos_tk < -1.0) {
      cos_tk = -1.0;
    }
    const double tk = std::acos(cos_tk);

    const double s1 = area_tri(cx, cy, a1, b1, a2, b2);
    const double s2 = area_tri(cx, cy, a2, b2, a3, b3);
    const double s_sum = s1 + s2;
    if (s_sum < 1e-12) {
      result[i + 1] = 0.0;
    } else {
      result[i + 1] = std::sqrt(tk / (2.0 * s_sum));
    }
  }

  return result;
}
