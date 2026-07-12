# Internal helpers shared with the Shiny app (single source of truth).

.norm_range <- function(x, upper) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep(0, length(x)))
  (x - rng[1]) / diff(rng) * upper
}

.mstar_fn <- function(kt) {
  # Paper-faithful selection rule (manuscript Section 4). Operates directly on
  # the boundary-extended curvature kt (kt[1] = kt[N] = 0), WITHOUT removing the
  # boundary zeros and WITHOUT the +1 / +2+1 index offsets. Keeping the zeros is
  # what lets the first-order operator fire at m = 1 for a dominant first
  # component; dropping the offsets stops the package returning one component too
  # many (see paper_raw/simulation diagnostic, 2026-07-06).
  N <- length(kt)
  if (N < 3L || all(!is.finite(kt))) return(list(mstar = 1L, order_used = 0L))

  # First-order operator (eq. 16): largest jump in curvature, on the full kt.
  # The boundary zero makes d1[1] = |kappa_1|, so a dominant first component
  # is detected at m = 1.
  d1 <- abs(diff(kt))                 # length N-1; d1[m] = |kappa_{m+1} - kappa_m|
  m1 <- which.max(d1)                 # m in 1..N-1
  if (m1 <= 2L || N < 5L) return(list(mstar = as.integer(m1), order_used = 1L))

  # Second-order operator (eq. 17): largest curvature acceleration, centres
  # restricted to m in {3, ..., N-2}. mstar is the full-kt component index.
  mm <- 3:(N - 2)
  d2 <- abs(kt[mm + 1] - 2 * kt[mm] + kt[mm - 1])
  list(mstar = as.integer(mm[which.max(d2)]), order_used = 2L)
}

#' Discrete-curvature selection of the number of components
#'
#' Applies the discrete-curvature elbow criterion to an explained-variance
#' sequence and returns the adaptive selection \eqn{m^*} (first/second-order
#' difference operators). When a minimum cumulative-variance threshold
#' \code{tau} is supplied, it also returns the extended selection
#' \eqn{m^{**} = \max(m^*, \min\{i : V_i \ge \tau\})}.
#'
#' This exposes, as a single reproducible call, the same logic used by the
#' interactive application \code{\link{run_curvature_app}}.
#'
#' @param variance Numeric vector of individual explained variance per
#'   component (percent or proportion), ordered from the first component.
#' @param type Curve the criterion is applied to: \code{"cumulative"} (default)
#'   or \code{"individual"}.
#' @param axis_range Axis normalization: \code{"0p"} (default, x in \[0, p\]) or
#'   \code{"01"} (both axes scaled to \[0, 1\]).
#' @param tau Optional minimum cumulative-variance threshold (same units as
#'   \code{variance}). If supplied, \code{mstar_ext} is computed.
#'
#' @return A list with \code{mstar}, \code{order_used} (1 or 2),
#'   \code{mstar_ext} (\code{NA} when \code{tau} is \code{NULL}), \code{type},
#'   \code{axis_range}, \code{tau}, and \code{table}: a data frame with
#'   per-component individual/cumulative variance, normalized curvature
#'   (\code{kappa_norm}) and normalized second differences (\code{d2_norm}).
#'
#' @examples
#' v <- c(35.2, 22.8, 15.1, 9.5, 6.2, 4.1, 2.8, 1.9, 1.3, 1.1)
#' select_components(v, type = "cumulative", tau = 90)
#'
#' @seealso \code{\link{curvature}}, \code{\link{run_curvature_app}}
#' @export
select_components <- function(variance,
                              type = c("cumulative", "individual"),
                              axis_range = c("0p", "01"),
                              tau = NULL) {
  type       <- match.arg(type)
  axis_range <- match.arg(axis_range)
  v <- as.numeric(variance)
  if (anyNA(v) || length(v) < 2L) {
    stop("`variance` must be a numeric vector of length >= 2 with no NA.",
         call. = FALSE)
  }

  p       <- length(v)
  comps   <- seq_len(p)
  var_cum <- cumsum(v)
  upper   <- if (axis_range == "01") 1 else p
  vy      <- if (type == "individual") v else var_cum

  x  <- comps / max(comps) * upper
  y  <- .norm_range(vy, upper)
  kt <- curvature(cbind(x, y))
  km <- max(kt, na.rm = TRUE)

  ki <- kt[-c(1L, length(kt))]
  N  <- length(ki)
  if (N >= 3L) {
    d2_raw  <- abs(ki[3:N] - 2 * ki[2:(N - 1)] + ki[1:(N - 2)])
    d2_full <- c(NA, NA, d2_raw, NA, NA)
  } else {
    d2_full <- rep(NA_real_, length(kt))
  }
  d2m     <- suppressWarnings(max(d2_full, na.rm = TRUE))
  d2_norm <- if (is.finite(d2m) && d2m > 0) d2_full / d2m else d2_full

  sel <- .mstar_fn(kt)

  mstar_ext <- NA_integer_
  if (!is.null(tau)) {
    tau_comp  <- which(var_cum >= tau)
    tau_min   <- if (length(tau_comp) > 0L) min(tau_comp) else p
    mstar_ext <- as.integer(max(sel$mstar, tau_min))
  }

  tbl <- data.frame(
    component      = comps,
    var_individual = v,
    var_cumulative = var_cum,
    kappa          = kt,
    kappa_norm     = if (km > 0) kt / km else kt,
    d2             = d2_full,
    d2_norm        = d2_norm
  )

  list(
    mstar      = sel$mstar,
    order_used = sel$order_used,
    mstar_ext  = mstar_ext,
    type       = type,
    axis_range = axis_range,
    tau        = if (is.null(tau)) NA_real_ else tau,
    table      = tbl
  )
}
