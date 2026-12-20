# 選好の写像(PREFMAP): Carroll (1972) の外部分析 -----------------------------------

#' External preference mapping (PREFMAP) and property fitting
#'
#' Fits the ratings of each person (or each attribute scale) to a given MDS
#' configuration by least squares, as in the external analysis of
#' preferences of Carroll (1972). The configuration is held fixed and one
#' regression is solved per person. With `x_j` the coordinates of object `j`
#' and `s_ij` the rating of person `i`, the four phases of PREFMAP are
#' \describe{
#'   \item{`"vector"` (phase IV)}{`s_ij = a_i + b_i'x_j`. The person is a
#'     direction in the space. The unit vector `b_i / |b_i|` gives the
#'     direction cosines (`cos theta`) with the dimensions. Fitting attribute
#'     ratings this way is property fitting (Chang & Carroll's PROFIT).}
#'   \item{`"circle"` (phase III, simple unfolding)}{adds `c_i |x_j|^2`: an
#'     ideal point with circular iso-preference contours.}
#'   \item{`"ellipse"` (phase II, weighted unfolding)}{adds `c_ik x_jk^2` for
#'     each dimension: an ideal point with its own weights of the
#'     dimensions (ellipses along the axes).}
#'   \item{`"general"` (phase I, general unfolding)}{adds the cross products
#'     `x_jk x_jl`: the ellipses may be rotated, so each person has an ideal
#'     point, a rotation and weights.}
#' }
#' Writing the quadratic part as `x'C_i x` with a symmetric matrix `C_i`,
#' the stationary point is `y_i = -C_i^{-1} b_i / 2`. The weights `w_i` are
#' the eigenvalues of `C_i` turned to the direction of distances (`C_i` for
#' `direction = "dissimilarity"`, `-C_i` for `"preference"`) and the rotation
#' holds the eigenvectors. When all weights are positive `y_i` is an ideal
#' point, when all are negative it is an anti-ideal point (the least
#' preferred point), and when the signs are mixed it is a saddle point. As
#' in the original, the signs of the weights are not constrained.
#'
#' The four models are nested, so `model = "all"` fits all of them and tests
#' each phase against the next simpler one with the F test of Carroll
#' (1972), for each person.
#'
#' The fit is metric (least squares on the ratings themselves). Ratings that
#' are `NA` are left out for that person. Each person needs more observed
#' ratings than the number of parameters of the model (for `"general"` in
#' two dimensions, at least 7 objects).
#'
#' @param conf A configuration (n x p matrix, p >= 2) or an `mdspace` object,
#'   whose `$conf` is used.
#' @param ratings A numeric vector of length n (one person) or a matrix with
#'   one row per person (or attribute) and one column per object. When both
#'   `ratings` and the configuration have object names, they are matched by
#'   name.
#' @param model `"vector"`, `"circle"`, `"ellipse"`, `"general"`, or `"all"`
#'   (fit all four and compare them).
#' @param direction `"preference"` when a larger rating means more preferred
#'   (or more of the attribute), `"dissimilarity"` when a larger rating
#'   means farther from the ideal.
#' @param normalize Logical; center the configuration and scale it so that
#'   the mean squared distance of the objects from their centroid is 1, as
#'   in [contour_mds()].
#' @return An object of class `c("mdspace_prefmap", "mdspace")` with
#'   \describe{
#'     \item{conf}{The configuration used (after `normalize`).}
#'     \item{ratings}{The ratings (persons x objects).}
#'     \item{fits}{A named list with one element per fitted model, each with
#'       `coef` (persons x parameters), `fitted` and `residuals` (persons x
#'       objects), `r2` and `multiple_r` (per person), `npar`, `nobs` (per
#'       person), and for `"vector"` the unit vectors `vector` (persons x p,
#'       the direction cosines), for the other models `ideal` (persons x p),
#'       `weights` (persons x p, or one column for `"circle"`), `type`
#'       (`"ideal"`, `"anti-ideal"`, `"saddle"` or `"degenerate"`) and, for
#'       `"general"`, `rotation` (a list of p x p matrices).}
#'     \item{coef, fitted, residuals, r2, multiple_r, vector, ideal, weights,
#'       type, rotation}{Copies from `fits` for `model` (for `"all"`, the
#'       general model).}
#'     \item{phase_test}{For `"all"`, a data frame of F tests per person.}
#'     \item{model, direction, normalize}{The arguments.}
#'   }
#'   `stress` and `niter` are `NA` because no configuration is estimated.
#' @references
#' Carroll, J. D. (1972). Individual differences and multidimensional
#' scaling. In R. N. Shepard, A. K. Romney, & S. B. Nerlove (Eds.),
#' *Multidimensional scaling: Theory and applications in the behavioral
#' sciences* (Vol. 1, pp. 105-155). Seminar Press.
#'
#' Meulman, J., Heiser, W. J., & Carroll, J. D. (1986). *PREFMAP-3 program
#' description*. Bell Laboratories.
#'
#' Borg, I., & Groenen, P. J. F. (2005). *Modern multidimensional scaling:
#' Theory and applications* (2nd ed.). Springer.
#' @seealso [predict.mdspace_prefmap()], [plot.mdspace_prefmap()],
#'   [contour_mds()] for the contour map model on the same configuration.
#' @examples
#' set.seed(1)
#' conf <- matrix(rnorm(20), 10, 2, dimnames = list(LETTERS[1:10], NULL))
#' # 理想点 (0.5, -0.5) を持つ人と，第1次元の向きの属性
#' pref <- 10 - rowSums(sweep(conf, 2, c(0.5, -0.5))^2) + rnorm(10, sd = 0.2)
#' attr <- 2 * conf[, 1] + rnorm(10, sd = 0.1)
#' fit <- prefmap_mds(conf, rbind(pref = pref, attr = attr), model = "all")
#' summary(fit)
#' plot(fit, model = "vector")
#' plot(fit, model = "circle", person = "pref")
#' @export
prefmap_mds <- function(conf, ratings,
                        model = c("vector", "circle", "ellipse", "general", "all"),
                        direction = c("preference", "dissimilarity"),
                        normalize = FALSE) {
  cl <- match.call()
  model <- match.arg(model)
  direction <- match.arg(direction)
  if (inherits(conf, "mdspace")) {
    conf <- conf$conf
  }
  conf <- as.matrix(conf)
  if (!is.numeric(conf) || anyNA(conf)) {
    stop("`conf` must be a numeric matrix without missing values.")
  }
  n <- nrow(conf)
  if (ncol(conf) < 2) {
    stop("`conf` must have at least 2 dimensions.")
  }
  if (is.null(rownames(conf))) {
    rownames(conf) <- as.character(seq_len(n))
  }
  if (normalize) {
    conf <- sweep(conf, 2, colMeans(conf))
    conf <- conf * sqrt(n / sum(conf^2))
  }
  R <- .contour_ratings(ratings, rownames(conf))
  models <- if (model == "all") .prefmap_models else model
  fits <- lapply(models, function(m) .prefmap_fit(conf, R, m, direction))
  names(fits) <- models
  main <- fits[[length(fits)]]
  out <- .new_mdspace(model = "prefmap", conf = conf, data = ratings, call = cl,
                      ratings = R, fits = fits, fit_model = model,
                      direction = direction, normalize = normalize)
  for (nm in c("coef", "fitted", "residuals", "r2", "multiple_r", "vector",
               "ideal", "weights", "type", "rotation")) {
    out[nm] <- list(main[[nm]])
  }
  out$phase_test <- if (model == "all") .prefmap_phase_test(fits) else NULL
  return(out)
}

# 段階の順(入れ子の順・内部) -----------------------------------------------------
.prefmap_models <- c("vector", "circle", "ellipse", "general")

# 計画行列(内部): 切片・一次・二次(・交差) -----------------------------------------
.prefmap_design <- function(X, model) {
  p <- ncol(X)
  colnames(X) <- paste0("b", seq_len(p))
  D <- cbind(a = 1, X)
  if (model == "circle") {
    D <- cbind(D, c = rowSums(X^2))
  } else if (model %in% c("ellipse", "general")) {
    Q <- X^2
    colnames(Q) <- paste0("c", seq_len(p))
    D <- cbind(D, Q)
    if (model == "general") {
      pr <- utils::combn(p, 2)
      Cx <- apply(pr, 2, function(kl) X[, kl[1]] * X[, kl[2]])
      Cx <- matrix(Cx, nrow = nrow(X))
      colnames(Cx) <- paste0("c", pr[1, ], pr[2, ])
      D <- cbind(D, Cx)
    }
  }
  return(D)
}

# 係数から二次の部分の対称行列 C を作る(内部) -----------------------------------------
.prefmap_cmat <- function(cf, p, model) {
  if (model == "circle") {
    return(diag(cf[["c"]], p))
  }
  C <- diag(cf[paste0("c", seq_len(p))], p)
  if (model == "general") {
    pr <- utils::combn(p, 2)
    for (h in seq_len(ncol(pr))) {
      k <- pr[1, h]
      l <- pr[2, h]
      C[k, l] <- C[l, k] <- cf[[paste0("c", k, l)]] / 2
    }
  }
  return(C)
}

# 一つのモデルを全員に当てる(内部) ---------------------------------------------------
.prefmap_fit <- function(conf, R, model, direction) {
  p <- ncol(conf)
  D <- .prefmap_design(conf, model)
  q <- ncol(D)
  if (qr(D)$rank < q) {
    stop(sprintf("The configuration cannot identify the %s model (its design matrix is rank deficient).",
                 model))
  }
  persons <- rownames(R)
  np <- nrow(R)
  sgn <- if (direction == "preference") 1 else -1
  coef <- matrix(NA_real_, np, q, dimnames = list(persons, colnames(D)))
  fitted <- matrix(NA_real_, np, ncol(R), dimnames = dimnames(R))
  nobs <- stats::setNames(integer(np), persons)
  r2 <- stats::setNames(rep(NA_real_, np), persons)
  rss <- r2
  for (i in seq_len(np)) {
    ok <- !is.na(R[i, ])
    nobs[i] <- sum(ok)
    if (nobs[i] < q + 1) {
      stop(sprintf("Person '%s' has %d observed ratings; the %s model needs at least %d.",
                   persons[i], nobs[i], model, q + 1))
    }
    Di <- D[ok, , drop = FALSE]
    if (qr(Di)$rank < q) {
      stop(sprintf("The observed objects of person '%s' cannot identify the %s model.",
                   persons[i], model))
    }
    cf <- qr.coef(qr(Di), R[i, ok])
    coef[i, ] <- cf
    fitted[i, ] <- D %*% cf
    e <- R[i, ok] - fitted[i, ok]
    rss[i] <- sum(e^2)
    tss <- sum((R[i, ok] - mean(R[i, ok]))^2)
    r2[i] <- if (tss > 0) 1 - rss[i] / tss else NA_real_
  }
  res <- list(model = model, coef = coef, fitted = fitted, residuals = R - fitted,
              r2 = r2, multiple_r = sqrt(pmax(r2, 0)), rss = rss, npar = q, nobs = nobs,
              vector = NULL, ideal = NULL, weights = NULL, type = NULL, rotation = NULL)
  dn <- list(persons, paste0("D", seq_len(p)))
  B <- coef[, paste0("b", seq_len(p)), drop = FALSE]
  if (model == "vector") {
    len <- sqrt(rowSums(B^2))
    V <- sgn * B / len
    dimnames(V) <- dn
    res$vector <- V
    return(res)
  }
  ideal <- matrix(NA_real_, np, p, dimnames = dn)
  nw <- if (model == "circle") 1 else p
  weights <- matrix(NA_real_, np, nw,
                    dimnames = list(persons, if (nw == 1) "w" else paste0("w", seq_len(p))))
  type <- stats::setNames(character(np), persons)
  rotation <- if (model == "general") stats::setNames(vector("list", np), persons) else NULL
  for (i in seq_len(np)) {
    C <- .prefmap_cmat(coef[i, ], p, model)
    W <- -sgn * C
    if (model == "general") {
      ev <- eigen(W, symmetric = TRUE)
      w <- ev$values
      Rot <- ev$vectors
      dimnames(Rot) <- list(paste0("D", seq_len(p)), paste0("axis", seq_len(p)))
      rotation[[i]] <- Rot
    } else {
      w <- diag(W)
    }
    weights[i, ] <- w[seq_len(nw)]
    tol <- sqrt(.Machine$double.eps) * max(1, abs(coef[i, ]))
    if (any(abs(w) <= tol)) {
      type[i] <- "degenerate"
      next
    }
    ideal[i, ] <- -solve(C, B[i, ]) / 2
    type[i] <- if (all(w > 0)) "ideal" else if (all(w < 0)) "anti-ideal" else "saddle"
  }
  res$ideal <- ideal
  res$weights <- weights
  res$type <- type
  res$rotation <- rotation
  return(res)
}

# 段階の F 検定(内部) ----------------------------------------------------------------
.prefmap_phase_test <- function(fits) {
  out <- NULL
  for (h in 2:length(fits)) {
    r <- fits[[h - 1]]
    f <- fits[[h]]
    df1 <- f$npar - r$npar
    df2 <- f$nobs - f$npar
    Fv <- ((r$rss - f$rss) / df1) / (f$rss / df2)
    out <- rbind(out, data.frame(
      person = names(f$rss), test = paste(names(fits)[h], "vs", names(fits)[h - 1]),
      r2_reduced = r$r2, r2_full = f$r2, df1 = df1, df2 = df2, F = Fv,
      p = stats::pf(Fv, df1, df2, lower.tail = FALSE),
      stringsAsFactors = FALSE))
  }
  rownames(out) <- NULL
  return(out)
}

# 当てはめを名前で選ぶ(内部) -----------------------------------------------------------
.prefmap_pick <- function(object, model) {
  if (is.null(model)) {
    return(object$fits[[length(object$fits)]])
  }
  model <- match.arg(model, .prefmap_models)
  if (is.null(object$fits[[model]])) {
    stop(sprintf("The %s model was not fitted (fitted: %s).", model,
                 paste(names(object$fits), collapse = ", ")))
  }
  return(object$fits[[model]])
}

#' Predicted ratings of a PREFMAP model at given points
#'
#' @param object An object of class `mdspace_prefmap`.
#' @param newdata A matrix of points with as many columns as the
#'   configuration. `NULL` returns the fitted values at the objects.
#' @param model Which fitted model to use. `NULL` uses the model of the fit
#'   (the general model for `model = "all"`).
#' @param ... Not used.
#' @return A matrix with one row per point and one column per person.
#' @export
predict.mdspace_prefmap <- function(object, newdata = NULL, model = NULL, ...) {
  f <- .prefmap_pick(object, model)
  if (is.null(newdata)) {
    return(t(f$fitted))
  }
  P <- if (is.null(dim(newdata))) matrix(newdata, nrow = 1) else as.matrix(newdata)
  if (ncol(P) != ncol(object$conf)) {
    stop(sprintf("`newdata` must have %d columns.", ncol(object$conf)))
  }
  out <- .prefmap_design(P, f$model) %*% t(f$coef)
  colnames(out) <- rownames(object$ratings)
  return(out)
}

#' @export
print.mdspace_prefmap <- function(x, digits = 4, ...) {
  NextMethod()
  cat("Model:", x$fit_model, " Direction:", x$direction, " Persons:", nrow(x$ratings), "\n")
  f <- x$fits[[length(x$fits)]]
  cat("R-squared (", f$model, "):\n", sep = "")
  print(round(f$r2, digits))
  return(invisible(x))
}

#' @export
summary.mdspace_prefmap <- function(object, ...) {
  out <- NextMethod()
  extra <- list()
  for (m in names(object$fits)) {
    f <- object$fits[[m]]
    tab <- data.frame(person = names(f$r2), nobs = f$nobs, r2 = f$r2, R = f$multiple_r,
                      stringsAsFactors = FALSE)
    if (m == "vector") {
      cosv <- f$vector
      colnames(cosv) <- paste0("cos_", colnames(cosv))
      tab <- cbind(tab, cosv)
    } else {
      idl <- f$ideal
      colnames(idl) <- paste0("ideal_", colnames(idl))
      tab <- cbind(tab, type = f$type, idl, f$weights)
    }
    rownames(tab) <- NULL
    extra[[paste0("Fit of the ", m, " model")]] <- tab
  }
  if (!is.null(object$phase_test)) {
    extra[["Phase tests (F)"]] <- object$phase_test
  }
  out$extra <- extra
  return(out)
}

#' Plot a PREFMAP model
#'
#' For the vector model, draws the configuration with one arrow per person
#' from the centroid in the direction of the unit vector, its length
#' proportional to the multiple correlation R (a biplot). For the ideal
#' point models, draws the ideal points (filled triangle), anti-ideal points
#' (open triangle) and saddle points (cross) on the configuration. With
#' `person`, the iso-preference contours of that person's fitted surface are
#' drawn as well. For three or more dimensions the plane passes through the
#' centroid of the configuration.
#'
#' @param x An object of class `mdspace_prefmap`.
#' @param model Which fitted model to draw. `NULL` uses the model of the fit
#'   (the general model for `model = "all"`).
#' @param person `NULL` (all persons) or row numbers or names of persons.
#'   When it is a single person, the contours of the fitted surface are
#'   drawn.
#' @param dims Two dimensions spanning the plane.
#' @param lim Range of both axes. `NULL` extends the range of the
#'   configuration (and of the ideal points drawn) by 30%.
#' @param grid Number of grid points on each axis for the contours.
#' @param nlevels Approximate number of contour levels.
#' @param labels Logical; draw object and person labels.
#' @param ... Passed to [graphics::plot()].
#' @return `x`, invisibly.
#' @export
plot.mdspace_prefmap <- function(x, model = NULL, person = NULL, dims = c(1, 2), lim = NULL,
                                 grid = 81, nlevels = 10, labels = TRUE, ...) {
  f <- .prefmap_pick(x, model)
  conf <- x$conf
  if (length(dims) != 2 || any(!dims %in% seq_len(ncol(conf)))) {
    stop("`dims` must be two dimensions of the configuration.")
  }
  ids <- rownames(x$ratings)
  ks <- if (is.null(person)) seq_along(ids) else
    vapply(person, function(pp) .contour_person(x, pp), numeric(1))
  xy <- conf[, dims, drop = FALSE]
  ctr <- colMeans(conf)
  pts <- xy
  if (f$model == "vector") {
    # 矢印の先(長さは重相関 R に比例・最も遠い対象までの距離を R = 1 とする)
    rad <- max(sqrt(rowSums(sweep(xy, 2, ctr[dims])^2)))
    ends <- sweep(rad * f$multiple_r[ks] * f$vector[ks, dims, drop = FALSE], 2, ctr[dims], "+")
    pts <- rbind(pts, ends)
  } else {
    ip <- f$ideal[ks, dims, drop = FALSE]
    pts <- rbind(pts, ip[stats::complete.cases(ip), , drop = FALSE])
  }
  if (is.null(lim)) {
    r <- range(pts)
    lim <- r + c(-1, 1) * 0.3 * diff(r)
  }
  main <- paste0("PREFMAP: ", f$model, " model",
                 if (length(ks) == 1 && length(ids) > 1) paste0(" (", ids[ks], ")") else "")
  graphics::plot(xy, xlim = lim, ylim = lim, asp = 1, pch = 16,
                 xlab = paste("Dimension", dims[1]), ylab = paste("Dimension", dims[2]),
                 main = main, ...)
  if (labels) {
    graphics::text(xy, labels = x$labels, pos = 3, cex = 0.8)
  }
  if (length(ks) == 1) {
    gx <- seq(lim[1], lim[2], length.out = grid)
    P <- matrix(ctr, nrow = grid * grid, ncol = ncol(conf), byrow = TRUE)
    P[, dims[1]] <- rep(gx, times = grid)
    P[, dims[2]] <- rep(gx, each = grid)
    z <- matrix(.prefmap_design(P, f$model) %*% f$coef[ks, ], grid, grid)
    graphics::contour(gx, gx, z, nlevels = nlevels, add = TRUE, col = "grey60")
  }
  if (f$model == "vector") {
    graphics::arrows(ctr[dims[1]], ctr[dims[2]], ends[, 1], ends[, 2], length = 0.08,
                     col = "firebrick")
    if (labels) {
      graphics::text(ends, labels = ids[ks], pos = 3, cex = 0.8, col = "firebrick")
    }
  } else {
    pch <- c(ideal = 17, "anti-ideal" = 2, saddle = 4, degenerate = NA)
    for (k in ks) {
      if (is.na(f$ideal[k, 1])) {
        next
      }
      graphics::points(f$ideal[k, dims[1]], f$ideal[k, dims[2]], pch = pch[[f$type[k]]],
                       col = "firebrick", cex = 1.3)
      if (labels) {
        graphics::text(f$ideal[k, dims[1]], f$ideal[k, dims[2]], labels = ids[k], pos = 1,
                       cex = 0.8, col = "firebrick")
      }
    }
  }
  return(invisible(x))
}
