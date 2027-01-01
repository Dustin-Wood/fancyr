#' Between Matrix: Correlations Across Different Ratings of the Same Target
#'
#' @description
#' From a long file with one row per rating occasion (e.g. one rater's ratings
#' of one target), estimate how one rater's rating of a target on item
#' \code{x} correlates with a \emph{different} rater's rating of the same
#' target on item \code{y}. The diagonal is the intraclass correlation,
#' ICC(1): how well two raters agree about a target on the same item.
#'
#' The \code{between} variable is usually the target, but can be anything
#' measured more than once: \code{between = "rater", across = "target"} gives
#' the perceiver-effect matrix (how a person's rating of one target correlates
#' with their rating of a different target), and
#' \code{between = "person", across = "wave"} gives average retest
#' correlations, as in \code{\link{avgLagR}} but for any number of waves.
#'
#' @param data A data frame in long format, one row per rating occasion.
#' @param items Character vector naming the rated variables.
#' @param between Name of the variable identifying what was rated repeatedly
#'   (e.g. \code{"target"}).
#' @param across Name of the variable identifying the different sources of the
#'   ratings (e.g. \code{"rater"}). Supply it whenever the same source appears
#'   for more than one \code{between} unit, such as raters who rated several
#'   targets; see Details. With \code{NULL} (default) every row is treated as
#'   coming from a different source.
#' @param se_over What standard errors generalize over. \code{"both"} treats
#'   \code{between} and \code{across} units as samples from larger
#'   populations; \code{"between"} takes the \code{across} units as given.
#'   \code{"auto"} (default) uses \code{"both"} when \code{across} has at least
#'   10 different values, and \code{"between"} otherwise (e.g. two waves).
#' @param conf Confidence level for intervals. Defaults to .95.
#' @param p_adjust Method for adjusting p-values for the number of tests,
#'   passed to \code{\link[stats]{p.adjust}}. Defaults to \code{"BH"} (false
#'   discovery rate). ICCs and cross-item correlations are adjusted as two
#'   separate families.
#' @param drop_self If \code{TRUE}, drop rows where \code{between} and
#'   \code{across} hold the same ID (self-ratings). Defaults to \code{FALSE}.
#' @param posdef If \code{"Higham"}, smooth \code{$r} to the nearest positive
#'   semi-definite matrix (\code{\link[Matrix]{nearPD}}), keeping the ICCs on
#'   the diagonal when all are positive. Defaults to \code{FALSE}. Tests always
#'   refer to the unsmoothed estimates.
#' @param n_raters Optional number of raters (or occasions) to average over, 1
#'   or more. Adds \code{$r_avg}, the correlations expected between averages of
#'   that many ratings and new averages of as many ratings by different sources;
#'   see \emph{Averages over several raters}. \code{Inf} is allowed.
#'
#' @details
#' \strong{Estimation.} The matrix is what "double entry" aims at: pair every
#' rating of a target with every other rating of the same target, then
#' correlate. Listing the pairs is unnecessary, because sums over all pairs
#' follow from ordinary sums over the ratings; see \emph{Double entry without
#' the pairs} below. A hundred items take seconds, units may have any number of
#' ratings, and nothing is assumed about the distribution of ratings.
#'
#' Only units rated by at least two different sources are used. Others say
#' nothing about agreement. Letting them inform the total variance would make
#' low ICCs less precise, and would bias the results if they differ from the
#' rest (e.g. people who left a study after one wave).
#'
#' The same matrix can be estimated by two-level maximum likelihood
#' (\code{\link{nullModellavaan}}). With few items the two agree closely. With
#' many items relative to the number of units, maximum likelihood tends to
#' overestimate the ICCs, because it does not allow a between matrix with
#' negative eigenvalues; it is also slow and cannot account for raters who
#' rated several targets.
#'
#' The covariances are divided by the total standard deviations, so entries
#' are correlations between single ratings, and \code{r + within} equals the
#' total correlation matrix. A general tendency of a rater to rate high or low
#' counts as disagreement (absolute agreement).
#'
#' \strong{Raters who rate several targets.} Such ratings are not independent
#' of one another. Leaving out \code{across} then gives standard errors that
#' ignore this, and, when a small set of raters rates everyone, ICCs that are
#' too low.
#'
#' \strong{Significance tests.} Standard errors come from a delete-one
#' jackknife over \code{between} units and, under \code{se_over = "both"},
#' also over \code{across} units, combined as for two-way clustered standard
#' errors (Cameron, Gelbach, & Miller, 2011). Estimates are referred to a
#' \emph{t} distribution with degrees of freedom one less than the smaller
#' number of units (counting only \code{between} units rated more than once).
#' Under \code{se_over = "between"}, intervals describe agreement among those
#' particular sources and are too narrow for generalizing to others.
#' Tests of ICCs are one-sided (greater than zero); tests of cross-item
#' correlations are two-sided. Treat them as approximate below about 30 units.
#'
#' \strong{Missing data.} Each entry uses all rows where both items were
#' answered. The matrix is therefore not guaranteed to be positive
#' semi-definite, and ICCs near zero can come out slightly negative.
#'
#' \strong{Two waves: \code{betweenR()} or \code{\link{avgLagR}}?} For two
#' complete waves the covariances are identical, and the two differ only in
#' what they divide by. \code{avgLagR()} standardizes each wave separately, so
#' it ignores changes in an item's mean or spread. \code{betweenR()} uses one
#' mean and SD for all sources, so such changes count as disagreement. That
#' suits interchangeable sources such as raters. For waves, standardize items
#' within wave first if only people's relative standing matters; the results
#' then match \code{avgLagR()} almost exactly. With three or more waves,
#' \code{betweenR()} averages over all the lags between them, so run pairs of
#' waves separately when the lag matters.
#'
#' \strong{Factoring the matrix.} Leave the ICCs on the diagonal
#' (e.g. \code{psych::principal(fit$r, nfactors, covar = TRUE)}), so items that
#' raters don't agree on carry little weight. \code{cov2cor(fit$r)} would give
#' them the same weight as the rest.
#'
#' @section Averages over several raters:
#' The reliability of an average over three raters can be understood as its
#' expected correlation with a new average, from three other raters sampled the
#' same way. \code{$r_avg} extends this to every pair of items: average one panel
#' of \eqn{n} raters (\code{n_raters}) on \eqn{x} and a new panel of \eqn{n} on
#' \eqn{y}, and correlate the two averages across targets. The expected value is
#' \deqn{r_{xy(n)} = \frac{n\,r_{xy}}{\sqrt{[1 + (n - 1)\,r_{xx}]\,[1 + (n -
#' 1)\,r_{yy}]}}}{r_xy(n) = n r_xy / sqrt([1 + (n - 1) r_xx] [1 + (n - 1)
#' r_yy])}
#' On the diagonal, where \eqn{x = y}, this is the Spearman-Brown formula. With
#' ICCs of .30 and a correlation of .20, two panels of three should agree .56 on
#' the same item and correlate .38 across the two items. \code{n_raters = 1}
#' gives \code{$r}, and \code{n_raters = Inf} gives \code{r_adj}.
#'
#' \strong{Raters who rate every item.} The formula holds whether or not each
#' rater rates all items. A rater's general impression of a target ties
#' together that rater's own answers, but \eqn{x} and \eqn{y} here come from
#' different panels. For the same reason, \code{$r_avg} is \emph{not} what to
#' expect when correlating two columns of averages from one panel. Those
#' correlations include what is specific to its raters, which usually makes
#' them higher.
#'
#' \strong{When a new panel is not equivalent.} Differences in raters' leniency
#' count as disagreement, which suits targets that each have their own raters.
#' If one panel rates all targets, its leniency is the same for every target
#' and doesn't affect the correlations, which will then be higher than
#' \code{$r_avg}. For occasions, the new set has to be spaced like the first, and
#' as far from it as the occasions in the data are from each other.
#'
#' Items with ICCs at or below zero are \code{NA} in \code{$r_avg}. Items with
#' ICCs just above zero give unstable values when \code{n_raters} is large, which can
#' exceed 1. No standard errors are given for \code{$r_avg}.
#'
#' @section Double entry without the pairs:
#' \strong{The problem.} With \eqn{n} raters of a target, double entry creates
#' \eqn{n(n-1)} rows: 2 rows for 2 raters, but 870 for 30.
#'
#' \strong{The shortcut.} Multiplying the sum of \eqn{x} by the sum of \eqn{y}
#' already multiplies every rater's \eqn{x} by every rater's \eqn{y}. The only
#' unwanted products are those of raters with themselves, so subtract them:
#' \deqn{\sum_{r \ne r'} x_r y_{r'} = \sum_r x_r \sum_r y_r - \sum_r x_r y_r}
#' Suppose three raters give a target 4, 5, 3 on \eqn{x} and 2, 4, 3 on
#' \eqn{y}. The six products across different raters are
#' \eqn{4 \cdot 4 + 4 \cdot 3 + 5 \cdot 2 + 5 \cdot 3 + 3 \cdot 2 + 3 \cdot 4 =
#' 71}{4*4 + 4*3 + 5*2 + 5*3 + 3*2 + 3*4 = 71}. The shortcut gives
#' \eqn{12 \cdot 9 - (8 + 20 + 9) = 71}{12*9 - (8 + 20 + 9) = 71}. However many
#' raters there are, only three sums per target are needed.
#'
#' \strong{Differences instead of products.} The function uses the same
#' shortcut for differences between raters, so that no mean has to be
#' estimated first. For any set of \eqn{n} rows, half the sum over all ordered
#' pairs is
#' \deqn{D = \frac{1}{2} \sum_{r \ne r'} (x_r - x_{r'})(y_r - y_{r'}) =
#' n \sum_r x_r y_r - \sum_r x_r \sum_r y_r}{D = (1/2) sum (x_r - x_r')(y_r -
#' y_r') = n sum(x_r y_r) - sum(x_r) sum(y_r)}
#' which is \eqn{3 \cdot 37 - 12 \cdot 9 = 3}{3*37 - 12*9 = 3} in the example.
#' With \eqn{x = y}, \eqn{D / (n(n-1))} is the ordinary sample variance.
#'
#' \strong{From differences to the between matrix.} Two quantities are needed
#' for each pair of items:
#' \enumerate{
#'   \item \emph{Within}: how much ratings of the \emph{same} target by
#'     different raters differ. Each target's \eqn{D} is divided by its number
#'     of raters, and
#'     \deqn{W = \sum_t (D_t / n_t) / \sum_t (n_t - 1)}
#'     This is the within-group mean square (or mean cross-product) of analysis
#'     of variance. Without the division, a target with 10 raters would count
#'     45 times as much as one with 2 (90 pairs against 2); with it, 9 times
#'     as much.
#'   \item \emph{Total}: how much ratings sharing \emph{neither} target nor
#'     rater differ. Take all pairs in the file, remove those sharing a target
#'     and those sharing a rater, and add back those sharing both, which were
#'     removed twice:
#'     \deqn{T = \frac{D_{all} - \sum_t D_t - \sum_r D_r + \sum_{tr} D_{tr}}{
#'     P_{all} - \sum_t P_t - \sum_r P_r + \sum_{tr} P_{tr}}}{T = (D_all -
#'     sum_t D_t - sum_r D_r + sum_tr D_tr) / (P_all - sum_t P_t - sum_r P_r +
#'     sum_tr P_tr)}
#'     where \eqn{P = n(n-1)} counts the pairs in each set.
#' }
#' Ratings of different targets differ for every reason that ratings of the
#' same target do, and also because the targets differ. What is left after
#' subtraction is therefore due to targets, \eqn{B = T - W}, and the reported
#' value is \eqn{r_{xy} = B_{xy} / \sqrt{T_{xx} T_{yy}}}{r_xy = B_xy /
#' sqrt(T_xx T_yy)}. If ratings of the same target differ as much as ratings
#' of different targets, it is zero. (If a rater rated the same target more
#' than once, those pairs are also left out of \eqn{W}.)
#'
#' \strong{Relation to other estimates.} When every target has the same number
#' of raters and no rater rates two targets, the diagonal equals ICC(1) from a
#' one-way analysis of variance. Correlating a double-entered file gives nearly
#' the same values, but slightly lower ones, a bias Fisher (1925) pointed out;
#' it shrinks as targets are added. With unequal numbers of raters the two also
#' differ because a double-entered file weights targets by their number of
#' pairs.
#'
#' \strong{Standard errors} are quick for the same reason: leaving out a target
#' or rater only means subtracting its sums.
#'
#' \strong{History.} The shortcut is old. Harris (1913) introduced it for
#' intraclass and interclass correlations "when the number of possible
#' combinations is large", and Fisher (1925, Chapter VII) presented it as the
#' remedy for double-entered ("symmetrical") tables that "may contain an
#' enormous number of entries, and be very laborious to construct", on his way
#' to the analysis of variance. For double entry with two variables measured in
#' pairs of people, see Griffin and Gonzalez (1995).
#'
#' @return An object of class \code{fancyBetween}, a list with
#' \describe{
#'   \item{\code{r}}{The between matrix, ICCs on the diagonal.}
#'   \item{\code{r_avg}}{Only if \code{n_raters} is given: expected correlations
#'     between averages of that many ratings by different sources.}
#'   \item{\code{se}, \code{p}}{Matrices of standard errors and unadjusted
#'     p-values.}
#'   \item{\code{items}}{One row per item: \code{icc}, \code{se},
#'     \code{ci.lower}, \code{ci.upper}, \code{t}, \code{p}, \code{p_adj},
#'     \code{icc_avg} (expected reliability of a unit's average over
#'     \code{n_raters} ratings by different sources), \code{n_raters} (as given, otherwise the harmonic
#'     mean number of ratings per unit), \code{n_rows}, \code{n_units}, and
#'     \code{n_repeated} (units with two or more ratings).}
#'   \item{\code{pairs}}{One row per pair of different items: \code{r}, its
#'     inference columns as above, and \code{r_adj}, the correlation relative
#'     to the two ICCs, \code{r / sqrt(icc1 * icc2)} (\code{NA} if either is
#'     not positive; can exceed 1). With \code{n_raters}, also \code{r_avg}.}
#'   \item{\code{within}}{The within matrix, on the same scale as \code{r}.}
#'   \item{\code{cov}}{A list of the unstandardized \code{between},
#'     \code{within}, and \code{total} covariance matrices.}
#'   \item{\code{settings}}{Arguments used and counts of units.}
#' }
#'
#' @references
#' Cameron, A. C., Gelbach, J. B., & Miller, D. L. (2011). Robust inference
#' with multiway clustering. \emph{Journal of Business & Economic Statistics,
#' 29}(2), 238--249. \doi{10.1198/jbes.2010.07136}
#'
#' Fisher, R. A. (1925). \emph{Statistical methods for research workers}.
#' Oliver & Boyd.
#'
#' Griffin, D., & Gonzalez, R. (1995). The correlational analysis of dyad-level
#' data: Models for the exchangeable case. \emph{Psychological Bulletin,
#' 118}(3), 430--439. \doi{10.1037/0033-2909.118.3.430}
#'
#' Harris, J. A. (1913). On the calculation of intra-class and inter-class
#' coefficients of correlation from class moments when the number of possible
#' combinations is large. \emph{Biometrika, 9}(3/4), 446--472.
#'
#' Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in
#' assessing rater reliability. \emph{Psychological Bulletin, 86}(2),
#' 420--428. \doi{10.1037/0033-2909.86.2.420}
#'
#' Wood, D., Harms, P., & Vazire, S. (2010). Perceiver effects as projective
#' tests: What your perceptions of others say about you. \emph{Journal of
#' Personality and Social Psychology, 99}(1), 174--190.
#' \doi{10.1037/a0019390}
#'
#' @seealso \code{\link{allICCs}} for ICCs alone from \code{lme4};
#'   \code{\link{avgLagR}} for two waves in wide format; \code{\link{nFK}} for
#'   how well a set of items could predict outcomes from one rater's ratings
#'   (pass it \code{$r}, not \code{$cov}) or from averages over several
#'   raters (\code{$r_avg}).
#'
#' @examples
#' # People described themselves in two waves about a year apart, so "between"
#' # is the person and the diagonal is each item's retest correlation. For peer
#' # ratings: betweenR(ratings, items, between = "target", across = "rater")
#' items <- c("Talkative", "Shy", "Kind", "Warm", "Organized", "Careless")
#' ok <- with(powerTraits$people, id[!linkageIssue])
#' long <- rbind(
#'   data.frame(wave = 1, powerTraits$T1[c("id", items)]),
#'   data.frame(wave = 2, powerTraits$T2[c("id", items)]))
#' long <- long[long$id %in% ok, ]
#'
#' fit <- betweenR(long, items, between = "id", across = "wave")
#' fit
#' round(fit$r, 2)
#' head(fit$pairs)
#'
#' # Averages over two occasions, correlated with averages over two new ones
#' round(betweenR(long, items, between = "id", across = "wave", n_raters = 2)$r_avg, 2)
#'
#' @export
betweenR <- function(data, items, between, across = NULL,
                     se_over = c("auto", "both", "between"), conf = .95,
                     p_adjust = "BH", drop_self = FALSE, posdef = FALSE,
                     n_raters = NULL) {

  se_over <- match.arg(se_over)
  p_adjust <- match.arg(p_adjust, stats::p.adjust.methods)
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (!is.character(items) || !length(items) || anyDuplicated(items))
    stop("`items` must be a character vector of different column names.", call. = FALSE)
  if (!is.numeric(conf) || length(conf) != 1L || is.na(conf) || conf <= 0 || conf >= 1)
    stop("`conf` must be a number between 0 and 1.", call. = FALSE)
  if (!(isFALSE(posdef) || identical(posdef, "Higham")))
    stop("`posdef` must be FALSE or \"Higham\".", call. = FALSE)
  if (!is.null(n_raters) && (!is.numeric(n_raters) || length(n_raters) != 1L ||
                             is.na(n_raters) || n_raters < 1))
    stop("`n_raters` must be a single number, 1 or more.", call. = FALSE)
  for (a in c("between", if (!is.null(across)) "across")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1L)
      stop("`", a, "` must be the name of one column.", call. = FALSE)
  }
  unknown <- setdiff(c(items, between, across), names(data))
  if (length(unknown))
    stop("Not found in `data`: ", paste(unknown, collapse = ", "), call. = FALSE)
  if (any(c(between, across) %in% items) || identical(between, across))
    stop("`between`, `across` and `items` must be different columns.", call. = FALSE)
  if (is.null(across) && (drop_self || se_over == "both"))
    stop("`drop_self` and `se_over = \"both\"` need `across`.", call. = FALSE)

  # ---- rows to use ----
  id <- function(v) {
    v <- as.character(if (is.factor(v)) v else unclass(v))
    v[!is.na(v) & !nzchar(trimws(v))] <- NA
    v
  }
  b <- id(data[[between]])
  a <- if (is.null(across)) paste0("row", seq_len(nrow(data))) else id(data[[across]])
  X <- vapply(data[items], zapNum, numeric(nrow(data)))
  X <- matrix(X, ncol = length(items), dimnames = list(NULL, items))
  X[!is.finite(X)] <- NA

  no_id <- is.na(b) | is.na(a)
  if (any(no_id))
    message("Dropped ", sum(no_id), " row(s) with a missing `between` or `across` ID.")
  keep <- !no_id & rowSums(!is.na(X)) > 0
  if (drop_self) keep <- keep & b != a
  X <- X[keep, , drop = FALSE]; b <- b[keep]; a <- a[keep]
  # Only units rated by two or more different sources (see Details)
  first <- !duplicated(paste(match(b, unique(b)), match(a, unique(a))))
  repeated <- b %in% b[first][duplicated(b[first])]
  n_single <- length(unique(b[!repeated]))
  X <- X[repeated, , drop = FALSE]; b <- b[repeated]; a <- a[repeated]
  if (length(unique(b)) < 3)
    stop("Need at least 3 different values of \"", between,
         "\" rated more than once.", call. = FALSE)

  if (se_over == "auto")
    se_over <- if (!is.null(across) && length(unique(a)) >= 10) "both" else "between"

  # Center and scale only to keep the sums numerically stable; undone below.
  scl <- apply(X, 2, stats::sd, na.rm = TRUE)
  flat <- is.na(scl) | scl == 0
  if (any(flat))
    stop("No variance in: ", paste(items[flat], collapse = ", "), call. = FALSE)
  X <- scale(X, center = TRUE, scale = scl)

  est <- betweenEst(X, b, a, crossed = !is.null(across), se_over = se_over)

  # ---- inference ----
  r <- est$r; se <- est$se
  p <- length(items)
  M <- !is.na(X)
  mode(M) <- "numeric"
  counts <- rowsum(M, b)
  # rows repeated within a source don't make a unit "repeated"
  pairs_ba <- !duplicated(paste(match(b, unique(b)), match(a, unique(a))))
  n_repeated <- colSums(rowsum(M[pairs_ba, , drop = FALSE], b[pairs_ba]) >= 2)
  n_between <- colSums(counts > 0)
  df <- outer(n_repeated, n_repeated, pmin) - 1
  if (se_over == "both") df <- pmin(df, length(unique(a)) - 1)
  df[df < 1] <- NA
  tval <- r / se
  pval <- 2 * stats::pt(-abs(tval), df)
  diag(pval) <- stats::pt(diag(tval), diag(df), lower.tail = FALSE)
  half <- stats::qt(1 - (1 - conf) / 2, df) * se

  icc <- diag(r)
  n_avg <- if (is.null(n_raters))
    apply(counts, 2, function(n) { n <- n[n > 0]; length(n) / sum(1 / n) }) else n_raters
  item_tab <- data.frame(
    item = items, icc = icc, se = diag(se),
    ci.lower = icc - diag(half), ci.upper = icc + diag(half),
    t = diag(tval), p = diag(pval),
    p_adj = stats::p.adjust(diag(pval), p_adjust),
    icc_avg = ifelse(icc > 0, icc / (icc + (1 - icc) / n_avg), NA), n_raters = n_avg,
    n_rows = colSums(M), n_units = n_between, n_repeated = n_repeated,
    row.names = NULL, stringsAsFactors = FALSE)

  ij <- which(upper.tri(r), arr.ind = TRUE)
  ij <- ij[order(ij[, 1], ij[, 2]), , drop = FALSE]
  gm <- sqrt(ifelse(icc > 0, icc, NA))
  pair_tab <- data.frame(
    item1 = items[ij[, 1]], item2 = items[ij[, 2]], r = r[ij], se = se[ij],
    ci.lower = (r - half)[ij], ci.upper = (r + half)[ij],
    t = tval[ij], p = pval[ij], p_adj = stats::p.adjust(pval[ij], p_adjust),
    r_adj = r[ij] / (gm[ij[, 1]] * gm[ij[, 2]]),
    row.names = NULL, stringsAsFactors = FALSE)
  if (!is.null(n_raters)) pair_tab$r_avg <- newPanelR(r, n_raters)[ij]

  min_eigen <- min(eigen(r, symmetric = TRUE, only.values = TRUE)$values)
  if (identical(posdef, "Higham")) {
    if (any(icc <= 0))
      warning("Some ICCs are not positive, so smoothing changes the diagonal.",
              call. = FALSE)
    r <- as.matrix(Matrix::nearPD(r, corr = FALSE, keepDiag = all(icc > 0))$mat)
    dimnames(r) <- list(items, items)
  }

  unscale <- function(m) m * outer(scl, scl)
  out <- structure(list(
    r = r, se = se, p = pval, items = item_tab, pairs = pair_tab,
    within = est$within,
    cov = lapply(est$cov, unscale),
    settings = list(between = between, across = across, se_over = se_over,
                    conf = conf, p_adjust = p_adjust, posdef = posdef, n_raters = n_raters,
                    min_eigen = min_eigen, n_rows = nrow(X),
                    n_between = length(unique(b)),
                    n_single = n_single,
                    n_across = if (is.null(across)) NA_integer_ else length(unique(a)))),
    class = "fancyBetween")
  if (!is.null(n_raters)) out$r_avg <- newPanelR(r, n_raters)
  out
}

# Expected correlations between averages of n_raters ratings and averages of as
# many by other sources, from the between matrix of single ratings: Spearman-Brown,
# extended to pairs of items. Each item's average has variance
# icc + (1 - icc) / n_raters in units of a single rating's variance.
newPanelR <- function(r, n_raters) {
  icc <- diag(r)
  s <- sqrt(ifelse(icc > 0, icc + (1 - icc) / n_raters, NA))
  r / outer(s, s)
}

# Point estimates and jackknife standard errors for betweenR().
#
# For any set of rows G, the sum over ordered pairs of rows of the
# cross-products of differences, halved, is n * SP - S * t(S), where (entry
# i, j; rows with both items present) n counts rows, SP sums x_i * x_j, and
# S[i, j] sums x_i. That covers n(n - 1) ordered pairs. So all pair sums come
# from (n, S, SP) for each target, rater, and target-by-rater cell, and
# deleting a unit only means subtracting its rows from the sets it touches.
betweenEst <- function(X, b, a, crossed, se_over) {
  p <- ncol(X)
  M <- !is.na(X)
  mode(M) <- "numeric"
  X[is.na(X)] <- 0
  b <- match(b, unique(b)); a <- match(a, unique(a))
  cell <- match(paste(b, a), unique(paste(b, a)))
  cell_b <- b[!duplicated(cell)]; cell_a <- a[!duplicated(cell)]

  # (n, S, SP) side by side in one p x 3p matrix, so sets add and subtract
  stat <- function(rows) {
    x <- X[rows, , drop = FALSE]; m <- M[rows, , drop = FALSE]
    cbind(crossprod(m), crossprod(x, m), crossprod(x))
  }
  i1 <- seq_len(p); i2 <- i1 + p; i3 <- i2 + p
  # (pair sum, number of ordered pairs) side by side
  prs <- function(s) {
    n <- s[, i1, drop = FALSE]; S <- s[, i2, drop = FALSE]
    cbind(n * s[, i3, drop = FALSE] - S * t(S), n * (n - 1))
  }
  # a unit's pairs weighted by 1 / its number of rows: sums of squares and df
  wtd <- function(pr, s) {
    n <- s[, i1, drop = FALSE]
    w <- ifelse(n > 0, 1 / n, 0)
    pr * cbind(w, w)
  }
  zero <- matrix(0, p, 2 * p)

  cell_rows <- split(seq_along(cell), cell)
  dup <- lengths(cell_rows) > 1        # same rater rated same target again
  Pc <- vector("list", length(cell_rows))
  for (cc in which(dup)) Pc[[cc]] <- prs(stat(cell_rows[[cc]]))
  cellPrs <- function(cc) if (dup[cc]) Pc[[cc]] else 0

  cells_b <- split(seq_along(cell_b), cell_b)
  cells_a <- split(seq_along(cell_a), cell_a)
  Sb <- lapply(split(seq_along(b), b), stat)
  Pb <- lapply(Sb, prs)
  Cb <- lapply(cells_b, function(cs) {
    out <- 0
    for (cc in cs[dup[cs]]) out <- out + Pc[[cc]]
    out
  })
  Wb <- Map(function(pr, c0, s) wtd(pr - c0, s), Pb, Cb, Sb)
  if (crossed) {
    Sa <- lapply(split(seq_along(a), a), stat)
    Pa <- lapply(Sa, prs)
  }

  s_all <- Reduce(`+`, Sb)
  sum_b <- Reduce(`+`, Pb)
  sum_a <- if (crossed) Reduce(`+`, Pa) else 0
  sum_c <- Reduce(`+`, Cb)
  sum_w <- Reduce(`+`, Wb)

  j1 <- seq_len(p); j2 <- j1 + p
  finish <- function(s_all, sum_b, sum_a, sum_c, sum_w, full = FALSE) {
    neither <- prs(s_all) - sum_b - sum_a + sum_c
    total  <- neither[, j1, drop = FALSE] / neither[, j2, drop = FALSE]
    within <- sum_w[, j1, drop = FALSE] / sum_w[, j2, drop = FALSE]
    dt <- diag(total)
    d <- sqrt(ifelse(is.finite(dt) & dt > 0, dt, NA))
    r <- (total - within) / outer(d, d)
    if (!full) return(r)
    list(r = r, within = within / outer(d, d),
         cov = list(between = total - within, within = within, total = total))
  }
  out <- finish(s_all, sum_b, sum_a, sum_c, sum_w, full = TRUE)
  if (any(!is.finite(out$r)))
    stop("Some pairs of items have too few ratings of the same unit (or of ",
         "different units by different sources) to estimate.", call. = FALSE)

  # delete-one jackknife variance from a function giving replicate g
  jack <- function(G, rep_g) {
    m <- ss <- matrix(0, p, p)
    for (g in seq_len(G)) {
      d <- rep_g(g) - out$r
      m <- m + d; ss <- ss + d^2
    }
    (G - 1) / G * (ss - m^2 / G)
  }

  del_b <- function(g) {
    da <- 0
    if (crossed) for (cc in cells_b[[g]]) {
      r0 <- cell_a[cc]
      da <- da + Pa[[r0]] - prs(Sa[[r0]] - stat(cell_rows[[cc]]))
    }
    finish(s_all - Sb[[g]], sum_b - Pb[[g]], sum_a - da, sum_c - Cb[[g]],
           sum_w - Wb[[g]])
  }
  # remove the cells `cs` (all from different targets), i.e. one rater or cell
  del_cells <- function(cs, new_a) {
    ds <- db <- dc <- dw <- 0
    for (cc in cs) {
      t0 <- cell_b[cc]
      s <- stat(cell_rows[[cc]])
      s_new <- Sb[[t0]] - s
      p_new <- prs(s_new)
      ds <- ds + s
      db <- db + Pb[[t0]] - p_new
      dc <- dc + cellPrs(cc)
      dw <- dw + Wb[[t0]] - wtd(p_new - (Cb[[t0]] - cellPrs(cc)), s_new)
    }
    finish(s_all - ds, sum_b - db, new_a(ds), sum_c - dc, sum_w - dw)
  }

  V <- jack(length(Sb), del_b)
  if (se_over == "both") {
    Va <- jack(length(cells_a), function(g)
      del_cells(cells_a[[g]], function(ds) sum_a - Pa[[g]]))
    Vc <- jack(length(cell_rows), function(g) {
      r0 <- cell_a[g]
      del_cells(g, function(ds) sum_a - Pa[[r0]] + prs(Sa[[r0]] - ds))
    })
    # Generalizing over raters too can't make an estimate more certain, so V is
    # the floor. Va is not used as one: deleting raters counts each same-target
    # pair twice (once per rater), which only cancels against Vc.
    V <- pmax(V + Va - Vc, V)
  }
  se <- sqrt(V)
  se[!is.finite(se) | se == 0] <- NA
  dimnames(se) <- dimnames(out$r)
  c(out, list(se = se))
}

#' @param x A \code{fancyBetween} object.
#' @param digits Number of decimals to print.
#' @param n Number of items, and of cross-item correlations, to list.
#' @param ... Unused.
#' @rdname betweenR
#' @export
print.fancyBetween <- function(x, digits = 2, n = 10, ...) {
  s <- x$settings
  it <- x$items; pr <- x$pairs
  cat(sprintf("Between matrix: %d items, %d ratings of %d units (\"%s\")\n",
              nrow(it), s$n_rows, s$n_between, s$between))
  if (s$n_single > 0)
    cat(sprintf("  left out: %d units rated only once\n", s$n_single))
  if (is.null(s$across)) {
    cat("  every row treated as a different source (no `across`)\n")
  } else {
    cat(sprintf("  across %d values of \"%s\"; standard errors generalize over %s\n",
                s$n_across, s$across,
                if (s$se_over == "both") "both" else paste0("\"", s$between, "\" only")))
  }
  alpha <- 1 - s$conf
  spread <- function(v) sprintf("median %s, range %s to %s",
    fmtNum(stats::median(v), digits), fmtNum(min(v), digits), fmtNum(max(v), digits))
  sig <- function(d) sprintf("%d of %d with adjusted p < %s (%s)",
    sum(d$p_adj < alpha, na.rm = TRUE), nrow(d), format(round(alpha, 4)), s$p_adjust)
  cat("\nAgreement (ICCs, the diagonal): ", spread(it$icc), "\n  ", sig(it), "\n", sep = "")

  cols <- c("se", "ci.lower", "ci.upper", "p_adj")
  fmtP <- function(p) ifelse(p < .001, "<.001", fmtNum(p, 3))
  show <- function(d, lead) {
    d <- utils::head(d, n)
    out <- d[lead]
    for (v in setdiff(names(d), names(out))) if (v %in% c("icc", "r", "r_adj", "r_avg", "icc_avg", cols))
      out[[v]] <- ifelse(is.na(d[[v]]), "--",
                         if (v == "p_adj") fmtP(d[[v]]) else fmtNum(d[[v]], digits))
    print(out, row.names = FALSE, right = TRUE)
  }
  if (nrow(it) > n) cat("  highest ", n, ":\n", sep = "")
  show(it[order(-it$icc), ], "item")
  if (nrow(pr)) {
    cat("\nCross-item correlations: ", spread(pr$r), "\n  ", sig(pr), "\n", sep = "")
    if (nrow(pr) > n) cat("  strongest ", n, ":\n", sep = "")
    show(pr[order(-abs(pr$r)), ], c("item1", "item2"))
  }
  if (any(it$icc <= 0))
    cat("\n", sum(it$icc <= 0), " ICC(s) at or below zero: no sign of agreement.\n", sep = "")
  if (s$min_eigen < -1e-8 && isFALSE(s$posdef))
    cat("\nNot positive semi-definite (smallest eigenvalue ", fmtNum(s$min_eigen, 3),
        "); see `posdef`.\n", sep = "")
  cat("\nFull matrix in $r; all tests in $items and $pairs.\n")
  if (!is.null(s$n_raters))
    cat("Expected correlations between separate averages of ", format(s$n_raters),
        " ratings in $r_avg.\n", sep = "")
  invisible(x)
}
