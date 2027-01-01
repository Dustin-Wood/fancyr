#' How Well Could One Person's Ratings Predict a Single Outcome?
#'
#' @description
#' A supervisor rates each employee on 20 traits, and the ratings are combined
#' into an index to predict one outcome, such as sales, promotion, or turnover.
#' How well could \emph{one} supervisor's ratings predict it?
#' \code{predictionLimit} estimates the highest \eqn{R^2} that can be expected,
#' whatever the outcome, when one rater answers each of \eqn{K} items once. It
#' does the same for people who answer all the items on one occasion, when the
#' outcome lies some time ahead. No outcome has to be measured.
#'
#' Given the ratings themselves, the limit is cross-validated, and there can be
#' hundreds of items. Given only correlations, it is calculated from them
#' directly and tends to be too high with many items.
#'
#' @section Compared with nFK():
#' Both rest on the principle that reliability limits validity, but they answer
#' different questions.
#' \tabular{lll}{
#'   \tab \strong{\code{\link{nFK}}} \tab \strong{\code{predictionLimit}} \cr
#'   Question \tab How many distinct things do these items measure? \tab How well could they predict one outcome? \cr
#'   Limits \tab The \eqn{R^2} values of all uncorrelated outcomes, added up \tab The \eqn{R^2} of any one outcome \cr
#'   Who answers \tab Each item, a different rater or occasion \tab One person answers all items at once \cr
#'   Can exceed 1 \tab Yes, up to the number of items \tab No
#' }
#' \itemize{
#'   \item \emph{Use \code{nFK}} to design or compare sets of items: does an item
#'     add something new, how many scores are worth reporting, how much of what
#'     the items measure lasts a year?
#'   \item \emph{Use \code{predictionLimit}} when there is one outcome: would more
#'     questions or more raters help, is a study worth running, how close did a
#'     prediction come to what was possible?
#' }
#' They can favour different items. In \code{\link{powerTraits}}, six items about
#' extraversion have a lower \code{nFK} over a year than six varied ones (2.1
#' against 2.7), but a higher limit for one outcome (.82 against .72, from the
#' correlations). The varied set measures more things; the narrow set measures
#' one thing more reliably.
#'
#' @param x The ratings: a data frame in long format, one row per rating
#'   occasion, as for \code{\link{betweenR}}. Or, without cross-validation, a
#'   \code{\link{betweenR}} result, or a matrix of correlations across
#'   different raters or occasions with each item's agreement with itself on
#'   the diagonal (as from \code{\link{avgLagR}}).
#' @param items,between,across Only with ratings: the names of the rated
#'   variables, of the variable identifying what was rated (e.g.
#'   \code{"target"}), and of the one identifying the source of the ratings
#'   (e.g. \code{"rater"}), as in \code{\link{betweenR}}. Leave out
#'   \code{across} only if no source appears for more than one target.
#' @param total Only with a matrix: the ordinary correlation matrix of the
#'   items, from ratings made by the same rater or on the same occasion, with 1s
#'   on the diagonal. The 1s are the variances of the standardized answers; see
#'   Details.
#' @param n_raters Number of raters (or occasions) whose ratings are averaged
#'   before predicting, each having answered every item. Defaults to 1.
#' @param folds Number of groups the targets are divided into for
#'   cross-validation. Defaults to 5.
#' @param repeats Number of times the cross-validation is repeated with a new
#'   division, and the results averaged. Defaults to 5.
#' @param seed Random seed, so that the divisions can be reproduced. Your own
#'   random-number stream is restored afterwards. \code{NULL} leaves the seed
#'   alone.
#'
#' @details
#' \strong{One item.} If two raters' ratings of an item correlate .30, one
#' rater's rating can be expected to predict any outcome with at most
#' \eqn{R^2} = .30.
#'
#' \strong{Several items} are first combined into one score, and the limit is how
#' well two raters' scores agree. Take the sum of two items that correlate .70
#' within a rater and .29 across raters, with agreement of .30 each:
#' \itemize{
#'   \item \emph{What two raters share:} add up all correlations across raters,
#'     .30 + .30 + .29 + .29 = 1.18.
#'   \item \emph{All variation in one rater's score:} add up the variances of
#'     the two standardized answers and, twice, their covariance within a rater,
#'     1 + 1 + .70 + .70 = 3.40.
#'   \item \emph{Agreement:} 1.18 / 3.40 = .35.
#' }
#' The items can also be weighted. The limit is the agreement for the weights
#' that make it as high as possible. With \eqn{\mathbf{R}}{R} the correlations
#' across raters, \eqn{\mathbf{S}}{S} the variances and covariances of the
#' standardized answers one rater gives, and \eqn{w} the weights, it is
#' \deqn{\max_w \frac{w'\mathbf{R}w}{w'\mathbf{S}w}}{max over w of (w'Rw) / (w'Sw)}
#' the largest eigenvalue of \eqn{\mathbf{S}^{-1}\mathbf{R}}{S^-1 R}.
#' \code{nFK} uses the same ratio, with \eqn{\mathbf{R}}{R} in place of
#' \eqn{\mathbf{S}}{S} except for the 1s on its diagonal (as if every item had a
#' different rater), and adds up the values for \eqn{K} uncorrelated scores
#' instead of keeping the largest.
#'
#' \strong{Why S has 1s on its diagonal.} They are not a claim that a rater asked
#' again would give the same answer. An outcome is predicted from the answers
#' actually given, so everything that went into those answers counts as
#' variation in the score, including what was specific to that moment. The
#' diagonal of \eqn{\mathbf{R}}{R} is different: it compares two separate ratings,
#' so it has to be observed, across the same raters or interval as the
#' correlations beside it.
#'
#' \strong{An index you have already chosen.} The limit is for the best weights.
#' An index with other weights, such as a simple average, usually has a lower
#' limit: the agreement between two raters' index scores. To get it, calculate
#' the index and give it as the only item (see Examples). For a simple average of
#' the five kindness items in \code{\link{peerRatings}}, \code{R2} is .31 and
#' \code{r} is .56, so the index can be expected to correlate at most .56 with an
#' outcome that doesn't come from the same rater. This works for any weights that
#' were not chosen to make raters agree in the same ratings.
#'
#' \strong{Averages over raters.} The best weights are the same for any number of
#' raters, so \code{n_raters} only applies the Spearman-Brown formula to the
#' result.
#'
#' \strong{More questions or more raters?} A rater's general impression of a
#' target colours all of that rater's answers, so asking the same rater several
#' similar questions mostly repeats the impression. Averaging over raters
#' removes it. For five items about kindness in \code{\link{peerRatings}}, the
#' limit for one rater is little higher than for a single item, and three
#' raters raise it far more (see Examples). Over time the same person answers
#' on both occasions, and only what is specific to the occasion is lost, so the
#' difference is usually small.
#'
#' @section Cross-validation:
#' Weights chosen to fit a sample also fit its chance patterns, so agreement in
#' that sample (\code{R2_fitted}) is too high, more so with many items and few
#' targets. With ratings, \code{predictionLimit} therefore
#' \enumerate{
#'   \item sets aside one group of targets;
#'   \item finds the best weights from the remaining targets, with a ridge
#'     penalty that keeps weights from becoming extreme;
#'   \item scores the targets set aside with these weights, and estimates how well
#'     different raters agree on their scores;
#'   \item does this for each group in turn.
#' }
#' The size of the penalty is chosen by the same procedure within the remaining
#' targets, so the targets set aside play no part in it.
#'
#' \code{R2} says what can be reached with weights learned from about this many
#' targets. Weights from a limited sample are not perfect, so it tends to be
#' somewhat below the limit for the best weights possible, and \code{R2_fitted}
#' above it. The gap is small with many more targets than items. With few targets
#' per item it can be large, and \code{R2} can even fall below the limit for the
#' best single item, which the printout points out. More targets, or fewer
#' items, will then narrow it down.
#'
#' Missing answers are replaced by the item's mean among the targets used to
#' find the weights. With hundreds of items each repeat takes a good part of a
#' minute or more; \code{repeats = 1} is then a sensible start.
#'
#' @section Comparing a prediction with the limit:
#' A model's correlation with an actual outcome should not exceed \code{r} by much,
#' if it was fitted to about as many people. For \code{\link{lassoLoops}}, compare \code{r} with the
#' holdout validity (\code{$validity$r}), not with predictions for the people
#' the model was fitted to. A prediction clearly above the limit suggests that
#' the outcome came from the same person as the ratings, or that it was not
#' checked in new cases.
#'
#' \strong{It is a best case.} The limit is reached only by an outcome that
#' depends on nothing but the best-measured combination of the items. Other
#' outcomes have lower limits, so a prediction at half of \code{R2} has reached
#' \emph{at least} half of what was possible.
#'
#' \strong{Waves.} For ratings over time, use \code{between = "person", across =
#' "wave"}, with two waves as far apart as the prediction is to reach.
#' Standardize items within wave first if only relative standing matters.
#'
#' @return An object of class \code{predictionLimit}, a list with
#' \describe{
#'   \item{\code{R2}}{The highest \eqn{R^2} to expect for one outcome when each
#'     rater answers all items. Cross-validated if ratings were given.}
#'   \item{\code{r}}{Its square root, the highest multiple correlation.}
#'   \item{\code{R2_fitted}}{Only with ratings: the value without
#'     cross-validation. \code{NA} if there are too many items to calculate it.}
#'   \item{\code{R2_repeats}}{Only with ratings: \code{R2} in each repeat.}
#'   \item{\code{R2_separate}}{Only without ratings: the same limit if each item
#'     came from a different rater (or set of \code{n_raters} raters).}
#'   \item{\code{items}}{One row per item: \code{R2_alone}, the limit for that
#'     item by itself, and \code{weight}, its weight in the best combination (for
#'     standardized ratings, scaled so that the combination has an SD of 1).
#'     Weights of similar items can differ in sign and change from sample to
#'     sample, so don't read them as the importance of the items.}
#'   \item{\code{settings}}{Arguments used and counts.}
#' }
#' \code{print()} shows the limit and the \code{n} items with the largest
#' weights.
#' @seealso \code{\link{nFK}}, \code{\link{betweenR}}, \code{\link{lassoLoops}}.
#' @examples
#' # One rater answers five questions about kindness
#' kind <- c("kindheartedcaring", "courteouspolite", "supportiveencouraging",
#'           "thankfulgrateful", "truthfulhonest")
#' predictionLimit(peerRatings, kind, between = "target", across = "rater")
#'
#' # Averages over three raters
#' predictionLimit(peerRatings, kind, between = "target", across = "rater",
#'                 n_raters = 3)$R2
#'
#' # An index you have already chosen: the simple average of the five items
#' d <- peerRatings
#' d$index <- rowMeans(scale(d[kind]))
#' predictionLimit(d, "index", between = "target", across = "rater")
#'
#' \donttest{
#' # All 57 traits
#' predictionLimit(peerRatings, names(peerRatings)[-(1:2)], between = "target",
#'                 across = "rater")
#' }
#'
#' # From correlations only: what if five different raters answered one each?
#' fit <- betweenR(peerRatings, kind, between = "target", across = "rater")
#' predictionLimit(fit)$R2_separate
#' @export
predictionLimit <- function(x, items = NULL, between = NULL, across = NULL,
                            total = NULL, n_raters = 1, folds = 5, repeats = 5,
                            seed = 1) {
  num1 <- function(v, min) is.numeric(v) && length(v) == 1L && !is.na(v) && v >= min
  if (!num1(n_raters, 1)) stop("`n_raters` must be a single number, 1 or more.", call. = FALSE)
  avg <- function(r2) if (is.infinite(n_raters)) ifelse(r2 > 0, 1, NA) else
    n_raters * r2 / (1 + (n_raters - 1) * r2)

  if (is.data.frame(x)) {
    if (!is.null(total)) stop("`total` is only used with a matrix.", call. = FALSE)
    if (is.null(items) || is.null(between))
      stop("With ratings, `items` and `between` are needed too.", call. = FALSE)
    if (!num1(folds, 2) || !num1(repeats, 1))
      stop("`folds` must be 2 or more, and `repeats` 1 or more.", call. = FALSE)
    return(limitFromRatings(x, items, between, across, n_raters, avg,
                            as.integer(folds), as.integer(repeats), seed))
  }
  if (!is.null(items) || !is.null(between) || !is.null(across))
    stop("`items`, `between` and `across` are only used when `x` is a data frame ",
         "of ratings.", call. = FALSE)
  if (inherits(x, "fancyBetween")) {
    if (!is.null(total))
      stop("`total` is only for a matrix; betweenR() results already contain it.",
           call. = FALSE)
    R <- x$r; S <- x$r + x$within
  } else {
    if (is.null(total))
      stop("With a matrix, `total` is needed too: the correlations among items ",
           "answered by the same rater or on the same occasion.", call. = FALSE)
    R <- as.matrix(x); S <- as.matrix(total)
  }
  if (!is.numeric(R) || !is.numeric(S) || nrow(R) != ncol(R) || !identical(dim(R), dim(S)))
    stop("`x` and `total` must be square matrices of the same items.", call. = FALSE)
  if (!is.null(rownames(R)) && !is.null(rownames(S)) && !identical(rownames(R), rownames(S)))
    stop("`x` and `total` must have the same items in the same order.", call. = FALSE)
  if (anyNA(R) || anyNA(S)) stop("The matrices can't have missing values.", call. = FALSE)
  if (any(abs(diag(S) - 1) > 1e-6))
    stop("`total` must have 1s on its diagonal.", call. = FALSE)

  one <- bestComposite(R, S)
  O <- R; diag(O) <- 1
  separate <- bestComposite(R, O)
  if (is.null(one) || is.null(separate))
    stop("Can't calculate a limit for these ", nrow(S), " items. There may be too many ",
         "items for the number of people rated, much missing data, or items that are ",
         "exact combinations of others. Use the ratings themselves instead of ",
         "correlations, or fewer items.", call. = FALSE)
  item <- if (is.null(rownames(R))) paste0("item", seq_len(nrow(R))) else rownames(R)
  R2 <- avg(one$value)
  structure(list(R2 = R2, r = sqrt(max(R2, 0)), R2_separate = avg(separate$value),
                 items = data.frame(item = item, R2_alone = avg(unname(diag(R))),
                                    weight = unname(one$weights), stringsAsFactors = FALSE),
                 settings = list(cross_validated = FALSE, n_raters = n_raters)),
            class = "predictionLimit")
}

# Largest w'Rw / w'Sw, and the weights that reach it (scaled so w'Sw = 1, and so
# that the largest weight is positive). NULL if S is not positive definite.
bestComposite <- function(R, S) {
  e <- eigen((S + t(S)) / 2, symmetric = TRUE)
  if (min(e$values) < 1e-8 * max(e$values)) return(NULL)
  half <- e$vectors %*% (t(e$vectors) / sqrt(e$values))
  m <- half %*% R %*% half
  top <- eigen((m + t(m)) / 2, symmetric = TRUE)
  w <- drop(half %*% top$vectors[, 1])
  list(value = top$values[1], weights = w * sign(w[which.max(abs(w))]))
}

# ---- cross-validated limit, from ratings ----

limitFromRatings <- function(x, items, between, across, n_raters, avg, folds,
                             repeats, seed) {
  d <- prepareRatings(x, items, between, across, folds)
  X <- d$X; a <- d$a; b <- d$b; crossed <- d$crossed; G <- length(unique(b))

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
            else rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }
  penalties <- c(.01, .1, 1, 10, 100)
  # agreement among targets set aside, for each penalty: column 1 sums what
  # raters share, column 2 all variation, over the folds
  heldOut <- function(rows, k, pen) {
    u <- unique(b[rows])
    fold <- sample(rep_len(seq_len(k), length(u)))[match(b[rows], u)]
    out <- matrix(0, length(pen), 2)
    for (f in seq_len(k)) {
      tr <- learnWeights(X, b, a, rows[fold != f], crossed)
      out <- out + scoreAgreement(X, b, a, rows[fold == f], crossed, tr, pen)
    }
    out
  }
  pick <- function(h) { v <- h[, 1] / h[, 2]; penalties[if (all(is.na(v))) length(v) else which.max(v)] }

  all_rows <- seq_len(nrow(X))
  one_repeat <- function(i) {
    u <- unique(b); fold <- sample(rep_len(seq_len(folds), length(u)))[match(b, u)]
    h <- matrix(0, 1, 2)
    for (f in seq_len(folds)) {
      rows <- all_rows[fold != f]
      pen <- if (length(items) == 1L) penalties[1] else pick(heldOut(rows, 4L, penalties))
      h <- h + scoreAgreement(X, b, a, all_rows[fold == f], crossed,
                              learnWeights(X, b, a, rows, crossed), pen)
    }
    h[1] / h[2]
  }
  cv <- avg(vapply(seq_len(repeats), one_repeat, numeric(1)))

  full <- learnWeights(X, b, a, all_rows, crossed)
  pen <- if (length(items) == 1L) penalties[1] else pick(heldOut(all_rows, folds, penalties))
  w <- full$weigh(pen); w <- w * sign(w[which.max(abs(w))])
  s <- sqrt(diag(full$total)); R <- full$shared / outer(s, s); S <- full$total / outer(s, s)
  fitted <- bestComposite(R, S)
  R2 <- mean(cv)
  structure(list(R2 = R2, r = sqrt(max(R2, 0)),
                 R2_fitted = if (is.null(fitted)) NA_real_ else avg(fitted$value),
                 R2_repeats = cv,
                 items = data.frame(item = items, R2_alone = avg(unname(diag(R))),
                                    weight = unname(w), stringsAsFactors = FALSE),
                 settings = list(cross_validated = TRUE, between = between, across = across,
                                 n_raters = n_raters, folds = folds, repeats = repeats,
                                 seed = seed, penalty = pen, n_rows = nrow(X),
                                 n_between = G)),
            class = "predictionLimit")
}

# Ratings checked and reduced to targets with two or more sources: the items as a
# matrix (X), and whose rating of whom each row is (a, b). Also for nFKitems().
prepareRatings <- function(x, items, between, across, folds) {
  if (!is.character(items) || !length(items) || anyDuplicated(items))
    stop("`items` must be a character vector of different column names.", call. = FALSE)
  unknown <- setdiff(c(items, between, across), names(x))
  if (length(unknown)) stop("Not found in `x`: ", paste(unknown, collapse = ", "), call. = FALSE)
  if (any(c(between, across) %in% items) || identical(between, across))
    stop("`between`, `across` and `items` must be different columns.", call. = FALSE)
  id <- function(v) { v <- as.character(v); v[!is.na(v) & !nzchar(trimws(v))] <- NA; v }
  b <- id(x[[between]])
  a <- if (is.null(across)) paste0("row", seq_len(nrow(x))) else id(x[[across]])
  X <- matrix(vapply(x[items], zapNum, numeric(nrow(x))), ncol = length(items),
              dimnames = list(NULL, items))
  X[!is.finite(X)] <- NA

  # As in betweenR(): only targets rated by two or more different sources
  keep <- !is.na(a) & !is.na(b) & rowSums(!is.na(X)) > 0
  X <- X[keep, , drop = FALSE]; a <- a[keep]; b <- b[keep]
  first <- !duplicated(paste(match(b, unique(b)), match(a, unique(a))))
  rep2 <- b %in% b[first][duplicated(b[first])]
  X <- X[rep2, , drop = FALSE]
  a <- match(a[rep2], unique(a[rep2])); b <- match(b[rep2], unique(b[rep2]))
  G <- length(unique(b))
  if (G < 10 * folds)
    stop("Cross-validation with ", folds, " folds needs at least ", 10 * folds,
         " targets rated more than once; there are ", G, ".", call. = FALSE)
  flat <- apply(X, 2, function(v) !isTRUE(stats::sd(v, na.rm = TRUE) > 0))
  if (any(flat)) stop("No variance in: ", paste(items[flat], collapse = ", "), call. = FALSE)
  list(X = X, a = a, b = b, crossed = !is.null(across))
}

# Means and SDs of the training rows, covariances across and within raters, and a
# function giving the best weights (for standardized items) at a ridge penalty.
learnWeights <- function(X, b, a, rows, crossed) {
  x <- X[rows, , drop = FALSE]
  center <- colMeans(x, na.rm = TRUE); center[!is.finite(center)] <- 0
  scale <- apply(x, 2, stats::sd, na.rm = TRUE); scale[!is.finite(scale) | scale == 0] <- 1
  x <- standardizeFill(x, center, scale)
  pm <- pairCov(x, b[rows], a[rows], crossed)
  # the plain covariance matrix is never indefinite, unlike pm$total
  e <- eigen(stats::cov(x), symmetric = TRUE)
  shared <- crossprod(e$vectors, pm$shared %*% e$vectors)
  weigh <- function(penalty) {
    q <- 1 / sqrt(pmax(e$values, 0) + penalty)
    m <- shared * outer(q, q)
    w <- drop(e$vectors %*% (q * eigen((m + t(m)) / 2, symmetric = TRUE)$vectors[, 1]))
    w / sqrt(sum(pmax(e$values, 0) * crossprod(e$vectors, w)^2))
  }
  list(center = center, scale = scale, shared = pm$shared, total = pm$total, weigh = weigh)
}

standardizeFill <- function(x, center, scale) {
  x <- sweep(sweep(x, 2, center), 2, scale, "/")
  x[is.na(x)] <- 0
  x
}

# What raters share, and all variation, in the scores of the given rows, using
# weights learned elsewhere. One row per penalty.
scoreAgreement <- function(X, b, a, rows, crossed, learned, penalties) {
  x <- standardizeFill(X[rows, , drop = FALSE], learned$center, learned$scale)
  u <- x %*% vapply(penalties, learned$weigh, numeric(ncol(x)))
  pm <- pairCov(u, b[rows], a[rows], crossed)
  cbind(diag(pm$shared), diag(pm$total))
}

# The estimates of betweenR(), for complete data and without standard errors:
# `total` from pairs of rows sharing neither target nor rater, minus `within`,
# from pairs sharing only the target.
pairCov <- function(x, b, a, crossed) {
  x <- sweep(x, 2, colMeans(x))
  # sum over groups of n * SP - S S', each row weighted by w (constant in a group)
  D <- function(g, w = NULL) {
    g <- match(g, unique(g)); n <- tabulate(g); k <- n[g] * (if (is.null(w)) 1 else w)
    s <- rowsum(x * (if (is.null(w)) 1 else sqrt(w)), g, reorder = FALSE)
    list(sum = crossprod(x * sqrt(k)) - crossprod(s),
         pairs = sum((n[g] - 1) * (if (is.null(w)) 1 else w)))
  }
  inv_n <- 1 / tabulate(match(b, unique(b)))[match(b, unique(b))]
  all <- D(rep(1L, nrow(x))); db <- D(b); wb <- D(b, inv_n)
  tot <- all$sum - db$sum; tot_p <- all$pairs - db$pairs
  wth <- wb$sum; wth_p <- wb$pairs
  cell <- paste(b, a)
  if (anyDuplicated(cell)) {
    wc <- D(cell, inv_n); wth <- wth - wc$sum; wth_p <- wth_p - wc$pairs
    if (crossed) { dc <- D(cell); tot <- tot + dc$sum; tot_p <- tot_p + dc$pairs }
  }
  if (crossed) { da <- D(a); tot <- tot - da$sum; tot_p <- tot_p - da$pairs }
  total <- tot / tot_p
  list(shared = total - wth / wth_p, total = total)
}

#' @param digits Number of decimals to print.
#' @param n Number of items to list.
#' @param ... Unused.
#' @rdname predictionLimit
#' @export
print.predictionLimit <- function(x, digits = 2, n = 10, ...) {
  s <- x$settings; f <- function(v) fmtNum(v, digits)
  who <- if (s$n_raters == 1) "one rater or occasion" else
    paste("averages over", format(s$n_raters), "raters or occasions")
  cat(sprintf("Prediction limit for one outcome: %d item%s, %s\n\n", nrow(x$items),
              if (nrow(x$items) == 1) "" else "s", who))
  cat("  Highest R2 to expect: ", f(x$R2), " (r = ", f(x$r), ")",
      if (s$cross_validated) ", cross-validated" else ", from correlations", "\n", sep = "")
  if (s$cross_validated) {
    if (length(x$R2_repeats) > 1)
      cat("    ", length(x$R2_repeats), " repeats: ", f(min(x$R2_repeats)), " to ",
          f(max(x$R2_repeats)), "\n", sep = "")
    if (!is.na(x$R2_fitted)) cat("  Without cross-validation: ", f(x$R2_fitted), " (usually too high; the limit for perfect\n    weights tends to lie between the two)\n", sep = "")
  } else cat("  If every item came from a different rater or occasion: ", f(x$R2_separate), "\n", sep = "")
  cat("  Best single item: ", f(max(x$items$R2_alone)), " (", x$items$item[which.max(x$items$R2_alone)], ")\n", sep = "")
  if (s$cross_validated && x$R2 < max(x$items$R2_alone) - .02)
    cat("  Note: below the best single item, so ", s$n_between, " targets are too few to find good\n    weights for ", nrow(x$items), " items. The true limit is probably higher.\n", sep = "")
  it <- x$items[order(-abs(x$items$weight)), ]
  cat("\n", if (nrow(it) > n) paste0("Largest ", n, " weights") else "Weights", " (all in $items):\n", sep = "")
  it <- utils::head(it, n); it$R2_alone <- f(it$R2_alone); it$weight <- f(it$weight)
  print(it, row.names = FALSE)
  invisible(x)
}
