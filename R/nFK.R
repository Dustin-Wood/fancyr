#' Number of Orthogonal Factors Measured by Set
#' @description
#' Estimate how much about people a set of items can convey through a single
#' rating of each item. Take any set of uncorrelated person-level variables,
#' such as outcomes the items might predict, and predict each of them from one
#' rating per item. However many there are, their \eqn{R^2} values can be
#' expected to add up to at most \code{nFK}:
#' \deqn{\sum_d R^2_d \le \mathrm{nFK} \le p}{sum_d R^2_d <= nFK <= p}
#' With \code{nFK} = 2.5, single ratings can do no better than predicting two
#' and a half uncorrelated outcomes perfectly. Averages over infinitely many
#' raters or occasions could predict up to \eqn{p}, the number of items.
#'
#' \code{nFK} is also the effective number of orthogonal factors measured by
#' the items, weighted by how reliably each factor is recovered:
#' \deqn{\mathrm{nFK} = \sum_k \omega_{\max,k},}
#' where \eqn{\omega_{\max,k}} (Bentler, 1968; Lord, 1958) is the reliability
#' of the \eqn{k}-th of \eqn{p} uncorrelated composites of the items, each as
#' reliable as possible given those before it. When items measuring a factor are
#' tau-equivalent (uniform loadings, uniform within-cluster correlation),
#' \eqn{\omega_{\max}} collapses to Cronbach's \eqn{\alpha}, and for symmetric
#' scales further to Spearman-Brown.
#'
#' Put differently, \code{nFK} compares the agreement observed for each item (the
#' diagonal of \code{rMat}: agreement with itself across occasions or raters)
#' with the most there could be, a correlation of 1. It is the number of
#' dimensions' worth of that ceiling the items reach. Procedures that work from
#' a correlation matrix with 1s on the diagonal (Kaiser rule, parallel
#' analysis) take every item to be at the ceiling already.
#' @param rMat Correlation matrix with each item's observed agreement with
#'   itself on the diagonal (range 0 to 1), and correlations between different
#'   items off it. Both should come from the same measurement interval (Wood,
#'   Lowman, Armstrong, & Harms, 2023): retest correlations with cross-lagged
#'   correlations, as from \code{\link{avgLagR}}, or ICCs with correlations
#'   across different raters, as in the \code{$r} matrix from
#'   \code{\link{betweenR}}. Do not use covariances: the ceiling is 1 only on
#'   the correlation scale. Setting the diagonal to 1 puts every item at its
#'   ceiling and returns \code{nFK = p} for any full-rank matrix, however
#'   strongly the items correlate; that is rarely the question being asked.
#'   Variable names must be unique and contain no spaces.
#' @param rotate Orthogonal rotation applied to the principal-component
#'   loadings before the joint matrix is built. One of \code{"none"} (default)
#'   or \code{"varimax"}. Total \code{nFK} is invariant under orthogonal
#'   rotation, but per-component reliabilities in \code{r2} redistribute and
#'   may be of independent interest. Use \code{rotate = "varimax"} when the
#'   goal is the reliability of each rotated factor (e.g., Big-Five solutions)
#'   rather than total dimensionality.
#' @details
#' \strong{Observed agreement and its ceiling.} The matrix is used twice: as
#' supplied (\eqn{\mathbf{R}}), and with 1s on the diagonal
#' (\eqn{\mathbf{O}}). The 1s are the upper limit of agreement; they are
#' specified rather than estimated, and do not replace the diagonal supplied.
#' When \eqn{\mathbf{R}} has no negative eigenvalues and \eqn{\mathbf{O}} is
#' invertible,
#' \deqn{\mathrm{nFK} = \mathrm{tr}(\mathbf{O}^{-1}\mathbf{R}) =
#' p - \sum_j (1 - r_{jj})\,\mathrm{VIF}_j}{nFK = tr(O^-1 R) = p - sum_j (1 -
#' r_jj) VIF_j}
#' that is, the ceiling for \eqn{p} items, minus each item's shortfall from it
#' (\eqn{1 - r_{jj}}{1 - r_jj}) times its variance inflation factor, which is 1
#' for an item unrelated to the others and larger the more redundant it is. For
#' two items with .30 on the diagonal that correlate .20, the sum of the items
#' reaches (.30 + .20)/(1 + .20) = .42 of its ceiling and their difference
#' (.30 - .20)/(1 - .20) = .125, so \code{nFK} = .54 of a possible 2.
#'
#' \strong{Response penetration.} A single rating of item \eqn{j} correlates
#' \eqn{\sqrt{r_{jj}}}{sqrt(r_jj)} with the average of infinitely many such
#' ratings. That is also the most it can be expected to correlate with any
#' person-level variable: .55 when \eqn{r_{jj}}{r_jj} = .30, reached if the
#' variable depends on nothing but that average. \code{nFK} extends this to a
#' set of items, in squared form:
#' \itemize{
#'   \item Each value in \code{r2} is the \eqn{R^2} for predicting one component
#'     of the infinite averages from a single rating of each item. In the
#'     example above, an outcome that depends only on the sum of the two
#'     averages is predicted with \eqn{R^2} = .42, and one that depends only on
#'     their difference with \eqn{R^2} = .125.
#'   \item The values add up to \code{nFK} for \emph{any} set of uncorrelated
#'     variables that the infinite averages predict perfectly and that covers
#'     all their dimensions. Variables that they predict less than perfectly,
#'     or that leave out some dimensions, add up to less.
#'   \item Correlations don't add up this way: the sum of \eqn{R} depends on
#'     which variables are chosen. For a summary on the correlation scale, use
#'     \eqn{\sqrt{\mathrm{nFK}/p}}{sqrt(nFK / p)}, the root mean square
#'     correlation across the \eqn{p} dimensions.
#'   \item Small contributions to \eqn{R^2} are not always small correlations.
#'     An item with \eqn{r_{jj}}{r_jj} = .02 can still correlate up to .14
#'     with an outcome.
#' }
#' The limit applies to variables that describe the person, not the rating
#' occasion. One reported by the same rater, or on the same day as a
#' self-rating, can be predicted better. It also concerns expected values: in
#' a small sample \eqn{R^2} runs higher by chance.
#'
#' \strong{Averages over infinitely many raters.} When items are rated by
#' interchangeable raters, \eqn{\mathbf{R}}{R} can also be read as a covariance
#' matrix: standardize the single ratings, average them over infinitely many
#' raters, and don't standardize again. What is specific to a rater averages
#' out, so the variance left in item \eqn{j} is \eqn{r_{jj}}{r_jj}. For each
#' dimension, \code{nFK} takes the share of the variance of single ratings that
#' would be left in such averages, and adds up the shares. It follows that
#' \itemize{
#'   \item an item with \eqn{r_{jj}}{r_jj} near zero adds almost nothing,
#'     although many such items can add up;
#'   \item the number of raters in a sample affects how precisely \code{nFK} is
#'     estimated, not what it estimates;
#'   \item \code{nFK} does not say how many dimensions the averages themselves
#'     have. Two items with .30 on the diagonal give \code{nFK} = .60 if they
#'     are unrelated and .47 if their averages correlate .99. Nor does
#'     \code{cov2cor(rMat)} answer that: it gives every item the same weight,
#'     however little raters agree on it, and returns \eqn{p}.
#' }
#' The same reading applies to occasions if they are interchangeable, that is,
#' if retest correlations don't depend on the time between occasions.
#'
#' \strong{Every item from a different rater.} The off-diagonal entries of both
#' matrices are correlations across raters (or occasions). \code{nFK} and
#' \code{r2} therefore describe predictions from items that each come from a
#' different rater. When one rater supplies all the items, results also depend
#' on what is specific to that rater across items, such as a general impression
#' of the target. This tends to make sums of items less dependable and
#' differences between them more so, and the total can differ from \code{nFK}.
#'
#' \strong{Special cases.}
#' \itemize{
#'   \item \emph{\eqn{p} orthogonal items, each at reliability \eqn{\rho}}:
#'     \eqn{\mathrm{nFK} = p \rho}.
#'   \item \emph{One factor measured by \eqn{k} tau-equivalent items at
#'     within-cluster correlation \eqn{r}, diagonal \eqn{= r}}:
#'     \eqn{\mathrm{nFK} = \mathrm{SB}(k, r) = k r / (1 + (k-1) r)}.
#'   \item \emph{Rank-deficient matrices}: components with zero loadings
#'     contribute zero, so the matrix rank is the upper bound on \code{nFK}.
#' }
#'
#' \strong{Method.} Eigendecompose \code{rMat} to get loadings \eqn{\mathbf{L}
#' = \mathbf{V} \mathbf{D}^{1/2}}; optionally rotate. Form the \eqn{2p \times
#' 2p} joint matrix
#' \deqn{\mathbf{B} = \begin{bmatrix} \mathbf{R} & \mathbf{L} \\
#' \mathbf{L}' & \mathbf{0} \end{bmatrix},}
#' fix \eqn{\mathrm{diag}(\mathbf{B}) = 1}, and smooth to the nearest
#' correlation matrix via \code{Matrix::nearPD()} (Higham, 2002). The joint
#' matrix is rank-deficient by construction (components are exact linear
#' combinations of items), and this smoothing is what drives \eqn{R^2_k} below
#' 1 in collinear cases. From the smoothed item block \eqn{\mathbf{R}_{xx}}
#' and item-component block \eqn{\mathbf{L}^*}, compute the OLS \eqn{R^2_k =
#' \mathbf{L}^{*\prime}_{\cdot k} \mathbf{R}_{xx}^{-1} \mathbf{L}^*_{\cdot k}};
#' \code{nFK} is their sum. Without rotation, each \eqn{R^2_k} equals
#' \eqn{\omega_{\max,k}} when all items have the same value on the diagonal.
#' Otherwise the two can differ for single components, but not in total.
#' @return A named list with:
#' \describe{
#'   \item{\code{PCAloadings}}{Unsmoothed PCA loadings (items x components),
#'     after rotation if requested.}
#'   \item{\code{r2}}{Named numeric vector: the \eqn{R^2} for predicting each
#'     component from a single rating of each item, that is, how reliably the
#'     component is recovered (see Details).}
#'   \item{\code{nFK}}{The sum of \code{r2}: the most that the \eqn{R^2} values
#'     of uncorrelated person-level variables can add up to, or the effective
#'     number of orthogonal factors.}
#' }
#' @references
#' Bentler, P. M. (1968). Alpha-maximized factor analysis (alphamax): Its
#' relation to alpha and canonical factor analysis. \emph{Psychometrika},
#' \emph{33}(3), 335-345.
#'
#' Higham, N. J. (2002). Computing the nearest correlation matrix - a problem
#' from finance. \emph{IMA Journal of Numerical Analysis}, \emph{22}(3),
#' 329-343.
#'
#' Lord, F. M. (1958). Some relations between Guttman's principal components
#' of scale analysis and other psychometric theory. \emph{Psychometrika},
#' \emph{23}(4), 291-296.
#'
#' Wood, D., Lowman, G. H., Armstrong, B. F., III, & Harms, P. D. (2023).
#' Using retest-adjusted correlations as indicators of the semantic similarity
#' of items. \emph{Journal of Personality and Social Psychology, 125}(2),
#' 437--454. \doi{10.1037/pspp0000441}
#' @importFrom Matrix nearPD
#' @export

nFK <- function(rMat, rotate = "none") {
  rotate <- match.arg(rotate, c("none", "varimax"))
  p <- ncol(rMat)

  eig <- eigen(rMat, symmetric = TRUE)
  L <- eig$vectors %*% diag(sqrt(pmax(eig$values, 0)), nrow = p)
  if (rotate == "varimax") {
    L <- unclass(stats::varimax(L, normalize = TRUE)$loadings)
  }
  rownames(L) <- rownames(rMat)
  colnames(L) <- paste0(if (rotate == "none") "PC" else "RC", seq_len(p))

  # Joint item+component system: top-left = rMat, top-right = L,
  # bottom-left = L', bottom-right = 0. Setting the full diagonal to 1
  # fixes both item and (standardized) component variances at 1.
  bigmat <- rbind(cbind(rMat, L),
                  cbind(t(L), matrix(0, p, p)))
  diag(bigmat) <- 1

  # Smooth to PSD. The joint matrix is rank-deficient by construction
  # (components are exact linear combinations of items), so this step
  # introduces the perturbation that drives R^2_k below 1 in collinear cases.
  bigmat <- as.matrix(Matrix::nearPD(bigmat, corr = TRUE, keepDiag = TRUE)$mat)

  R_xx        <- bigmat[1:p, 1:p, drop = FALSE]
  L_smoothed  <- bigmat[1:p, (p + 1):(2 * p), drop = FALSE]

  R2 <- colSums(L_smoothed * solve(R_xx, L_smoothed))
  names(R2) <- colnames(L)

  list(PCAloadings = L,
       r2          = R2,
       nFK         = sum(R2))
}
