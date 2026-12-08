#include <Rcpp.h>
#include <R_ext/Applic.h>

#include <algorithm>
#include <cmath>
#include <vector>

// C++ version of .tukey_cost() and .fit_tukey() in R/detect_breaks.R, for a
// known scale `sigma`. Keep the two in step: the tests check that they agree.

namespace {

// Weighted least squares with the routine used by stats::.lm.fit(), so that
// rank-deficient segments are treated in the same way
class WeightedLeastSquares {
public:
  std::vector<double> residuals;
  int rank;

  // `data` is column-major, with the response in the first column
  WeightedLeastSquares(const double *data, int n, int p)
      : residuals(n), rank(0), y_(data), x_(data + n), n_(n), p_(p),
        qr_(static_cast<std::size_t>(n) * p), root_w_(n), wy_(n), rsd_(n),
        qty_(n), coef_(p), qraux_(p), work_(2 * static_cast<std::size_t>(p)),
        pivot_(p) {}

  void fit(const std::vector<double> &w) {
    for (int i = 0; i < n_; ++i) {
      root_w_[i] = std::sqrt(w[i]);
      wy_[i] = y_[i] * root_w_[i];
    }
    for (int j = 0; j < p_; ++j) {
      const std::size_t offset = static_cast<std::size_t>(j) * n_;
      for (int i = 0; i < n_; ++i) {
        qr_[offset + i] = x_[offset + i] * root_w_[i];
      }
    }
    rsd_ = wy_;
    qty_ = wy_;
    std::fill(coef_.begin(), coef_.end(), 0.0);
    for (int j = 0; j < p_; ++j) {
      pivot_[j] = j + 1;
    }

    int ny = 1;
    double tol = 1e-7; // the default of .lm.fit()
    F77_CALL(dqrls)(qr_.data(), &n_, &p_, wy_.data(), &ny, &tol, coef_.data(),
                    rsd_.data(), qty_.data(), &rank, pivot_.data(),
                    qraux_.data(), work_.data());

    // Unweighted residuals; coefficients beyond the rank are zero
    std::copy(y_, y_ + n_, residuals.begin());
    for (int k = 0; k < rank; ++k) {
      const double *column =
          x_ + static_cast<std::size_t>(pivot_[k] - 1) * n_;
      for (int i = 0; i < n_; ++i) {
        residuals[i] -= column[i] * coef_[k];
      }
    }
  }

private:
  const double *y_;
  const double *x_;
  int n_;
  int p_;
  std::vector<double> qr_, root_w_, wy_, rsd_, qty_, coef_, qraux_, work_;
  std::vector<int> pivot_;
};

double huber_weight(double u) { return 1.345 / std::max(u, 1.345); }

double tukey_weight(double u, double tuning) {
  const double v = u / tuning;
  const double b = std::max(1.0 - v * v, 0.0);
  return b * b;
}

} // namespace

// [[Rcpp::export(name = ".tukey_cost_cpp")]]
double tukey_cost_cpp(const Rcpp::NumericMatrix &data, double sigma,
                      double tuning = 4.685, int maxit = 30,
                      double tol = 1e-3) {
  const int n = data.nrow();
  const int p = data.ncol() - 1;
  if (n < 1 || p < 1) {
    Rcpp::stop("`data` must have a response and at least one regressor.");
  }
  if (!(sigma > 0)) {
    Rcpp::stop("`sigma` must be positive.");
  }

  WeightedLeastSquares wls(data.begin(), n, p);
  std::vector<double> w(n, 1.0);
  std::vector<double> previous(n);
  wls.fit(w);

  // Huber weights first, then the biweight
  bool determined = true;
  for (int stage = 0; stage < 2 && determined; ++stage) {
    for (int iter = 0; iter < maxit; ++iter) {
      int n_positive = 0;
      for (int i = 0; i < n; ++i) {
        const double u = std::fabs(wls.residuals[i]) / sigma;
        w[i] = stage == 0 ? huber_weight(u) : tukey_weight(u, tuning);
        n_positive += w[i] > 0;
      }

      // Too few observations left to determine the coefficients
      if (n_positive < wls.rank) {
        determined = false;
        break;
      }

      previous = wls.residuals;
      wls.fit(w);

      double change = 0.0;
      for (int i = 0; i < n; ++i) {
        change = std::max(change, std::fabs(wls.residuals[i] - previous[i]));
      }
      if (change < tol * sigma) {
        break;
      }
    }
  }

  double cost = 0.0;
  for (int i = 0; i < n; ++i) {
    const double u = wls.residuals[i] / (sigma * tuning);
    const double b = std::max(1.0 - u * u, 0.0);
    cost += 1.0 - b * b * b;
  }
  return tuning * tuning / 6.0 * cost;
}
