#' Number of Orthogonal Factors Measured by a Set of Items
#' @description
#' \code{nFK} is the \strong{n}umber of orthogonal \strong{F}actors measured by a
#' set of \strong{K} items. It is an effective number: each factor counts in
#' proportion to how reliably the items measure it, so a factor measured
#' perfectly counts as 1 and one measured with a reliability of .60 counts as
#' .60.
#'
#' Reliability limits validity: a measure with a reliability of .60 can be
#' expected to reach at most \eqn{R^2} = .60 with any outcome. In the same way,
#' the number of distinct things a set of items measures reliably limits the
#' number of distinct things it can predict. \code{nFK} estimates that limit
#' from the ratings alone, before any outcome is measured, for two common
#' situations:
#' \itemize{
#'   \item \strong{Prediction from raters.} Employees are rated on 20 traits,
#'     and raters agree only partly. How many distinct things about an employee
#'     come through in \emph{a single rating} of each trait, and so how much
#'     could such ratings predict?
#'   \item \strong{Prediction over time.} Applicants complete an inventory
#'     today. How many distinct things do their answers still tell us about them
#'     \emph{a year from now}, and so how much could they predict?
#' }
#' In both, take any set of uncorrelated outcomes and predict each from the
#' items. If each item is answered by a different rater, or on a different
#' occasion, then however many outcomes there are, their \eqn{R^2} values can be
#' expected to add up to at most \code{nFK}:
#' \deqn{\sum_d R^2_d \le \mathrm{nFK} \le K}{sum_d R^2_d <= nFK <= K}
#' where \eqn{K} is the number of items. If 20 items have \code{nFK} = 2.5, they
#' can do no better than predicting two uncorrelated outcomes perfectly and a
#' third with \eqn{R^2} = .50, or five with \eqn{R^2} = .50 each.
#'
#' \strong{For an index made from one rater's answers, use
#' \code{\link{predictionLimit}}.} Usually one person answers all the items at
#' once, and the answers are combined into an index. How strongly can that index
#' correlate with an outcome? \code{nFK} doesn't answer this, because it leaves
#' out what the answers share only because the same person gave them, such as a
#' general impression. Nor is the largest value in \code{r2} the limit for such
#' an index. For five items about kindness in \code{\link{peerRatings}}, that
#' value is .61, but the best index from one rater can be expected to reach at
#' most \eqn{R^2} = .35.
#' @param rMat Correlation matrix with each item's observed agreement with
#'   itself on the diagonal (range 0 to 1), and correlations between different
#'   items off it. Both should come from the same measurement interval (Wood,
#'   Lowman, Armstrong, & Harms, 2023): retest correlations with cross-lagged
#'   correlations, as from \code{\link{avgLagR}}, or ICCs with correlations
#'   across different raters, as in the \code{$r} matrix from
#'   \code{\link{betweenR}} (\code{$r_avg} for averages over several raters). Do
#'   not use covariances: the ceiling is 1 only on the correlation scale. Setting the diagonal to 1 puts every item at its
#'   ceiling and returns \code{nFK = K} for any full-rank matrix, however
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
#' \strong{Prediction from raters.} Raters agree only partly, so one rater's
#' ratings reflect the target only partly. If two supervisors' ratings of how
#' dependable an employee is correlate .20, the rating by one of them can be
#' expected to correlate at most \eqn{\sqrt{.20}}{sqrt(.20)} = .45 with
#' anything about the employee, however important dependability is. \code{nFK}
#' extends this limit from one item to a set.
#' \itemize{
#'   \item \emph{Input:} \code{nFK(betweenR(...)$r)}, from targets rated by two
#'     or more raters each.
#'   \item \emph{Would averaging over more raters help?} \code{nFK(betweenR(..., n_raters = 3)$r_avg)}
#'     gives the limit for averages over three raters. The gain over one rater
#'     can be weighed against the cost of two more.
#'   \item \emph{Which outcomes?} Any that describe the target and don't come
#'     from the same rater. A supervisor's trait ratings can predict that
#'     supervisor's own performance ratings better than \code{nFK} allows,
#'     because both contain the same personal impression.
#' }
#'
#' \strong{Prediction over time.} People change, and answers also vary from one
#' occasion to the next. If answers to an item correlate .50 with answers to it
#' a year later, today's answer can be expected to correlate at most
#' \eqn{\sqrt{.50}}{sqrt(.50)} = .71 with an outcome a year from now. An
#' observed correlation of .30 is then 42\% of what was possible, not 30\%.
#' \itemize{
#'   \item \emph{Input:} \code{nFK(\link{avgLagR}(time1, time2))}, from people
#'     who answered the items twice. The interval between the two should match
#'     the interval you want to predict over.
#'   \item \emph{How far ahead can we predict?} Compare \code{nFK} from a short
#'     and a long interval. The drop shows how much predictive reach is lost
#'     with time, and so whether people should be reassessed before a decision
#'     is made.
#'   \item \emph{Which outcomes?} How close an item can come to its limit depends
#'     on the outcome. With a one-year retest correlation of .70, today's answer
#'     correlates .70 with an outcome identical to next year's answer. It
#'     correlates more with the person's actual standing next year (.76, if
#'     answers a few days apart correlate .85), because next year's answer also
#'     contains what is specific to that occasion. The limit is .84.
#'   \item \emph{Conditions:} The limit holds if (a) the outcome is related to
#'     the later answers at least as strongly as to the earlier ones, and (b)
#'     its correlations with the two, multiplied, don't exceed the retest
#'     correlation. For a set of items, both must hold for the items taken
#'     together. Condition (a) can fail if answering the items itself affects
#'     the outcome, or if the outcome is measured on the same day as the first
#'     answers.
#' }
#'
#' \strong{Using the result.}
#' \itemize{
#'   \item \emph{Choosing items.} Of two sets of the same length, the one with
#'     the higher \code{nFK} leaves more room for prediction. An item that
#'     hardly raises \code{nFK} is one that people don't agree on, or one that
#'     repeats what other items convey. \code{\link{nFKitems}} finds the best set
#'     of a given size.
#'   \item \emph{Deciding how many scores to report.} Twenty items with
#'     \code{nFK} = 3 don't support twenty separate conclusions about a person.
#'     With \code{rotate = "varimax"}, \code{r2} shows how dependable each
#'     rotated factor is.
#'   \item \emph{Interpreting weak prediction.} Say that one rater's ratings of
#'     an item correlate .10 with an outcome, and the limit is .45. Averages over
#'     very many raters should then correlate .10/.45 = .22 with it. If that is
#'     enough to be useful, average over more raters. If not, the item has little to do with
#'     the outcome, and other items are needed.
#' }
#'
#' \strong{What the limit does not say.}
#' \itemize{
#'   \item \emph{It is a limit, not a forecast.} It is reached only by outcomes
#'     that depend on nothing but what the items measure dependably.
#'   \item \emph{It applies to the total.} One outcome can't have an \eqn{R^2}
#'     above 1, so \code{nFK} = 3 says little about it. For one item, use
#'     \eqn{\sqrt{r_{kk}}}{sqrt(r_kk)}. For one outcome predicted from all items,
#'     use \code{\link{predictionLimit}}, which also allows for one person
#'     supplying all the answers. Its help page compares the two functions.
#'   \item \emph{Outcomes that correlate} share some of what is predicted. Count
#'     for each only the part not shared with those already counted.
#'   \item \emph{Each item is taken to come from a different rater or occasion.}
#'     When one person supplies all the answers at once, general impressions or
#'     moods tie them together. The total often stays close to \code{nFK}, but
#'     can be somewhat higher or lower, and the limit for a single outcome can
#'     be clearly lower.
#'   \item \emph{It is an estimate.} \code{nFK} tends to be too high when there
#'     are many items, few people, and little agreement. A warning sign is
#'     agreement (the diagonal) that is small compared with its standard error,
#'     which \code{\link{betweenR}} reports. Items that nobody agrees on still
#'     give an \code{nFK} above zero. \eqn{R^2} also runs high in small samples.
#' }
#'
#' @section What nFK adds up:
#' \strong{Agreement and its ceiling.} The matrix is used twice: as supplied
#' (\eqn{\mathbf{R}}{R}), and with 1s on the diagonal (\eqn{\mathbf{O}}{O}). The
#' 1s are the upper limit of agreement; they are specified rather than
#' estimated, and do not replace the diagonal supplied. Procedures that work
#' from a correlation matrix with 1s on the diagonal (Kaiser rule, parallel
#' analysis) take every item to be at the ceiling already. When
#' \eqn{\mathbf{R}}{R} has no negative eigenvalues and \eqn{\mathbf{O}}{O} is
#' invertible,
#' \deqn{\mathrm{nFK} = \mathrm{tr}(\mathbf{O}^{-1}\mathbf{R}) =
#' K - \sum_k (1 - r_{kk})\,\mathrm{VIF}_k}{nFK = tr(O^-1 R) = K - sum_k (1 -
#' r_kk) VIF_k}
#' where \eqn{k} is each item in turn: the ceiling for \eqn{K} items, minus each
#' item's shortfall from it (\eqn{1 - r_{kk}}{1 - r_kk}) times its variance inflation factor, which is 1
#' for an item unrelated to the others and larger the more redundant it is. For
#' two items with .30 on the diagonal that correlate .20, the sum of the items
#' reaches (.30 + .20)/(1 + .20) = .42 of its ceiling and their difference
#' (.30 - .20)/(1 - .20) = .125, so \code{nFK} = .54 of a possible 2.
#'
#' \strong{For raters: averages over infinitely many.} Standardize the single
#' ratings, average them over infinitely many interchangeable raters, and don't
#' standardize again. What is specific to a rater averages out, and the
#' covariances of these averages are \eqn{\mathbf{R}}{R}. A single rating of an
#' item correlates \eqn{\sqrt{r_{kk}}}{sqrt(r_kk)} with its average. Predict any
#' \eqn{K} uncorrelated variables that together carry all the information in the
#' averages, and the \eqn{R^2} values from single ratings add up to \code{nFK}.
#' (The sum of \eqn{R}, in contrast, depends on which variables are chosen.) In
#' the example above, an outcome that depends only on the sum of the two
#' averages is predicted with \eqn{R^2} = .42, and one that depends only on
#' their difference with \eqn{R^2} = .125. It follows that
#' \itemize{
#'   \item an item with \eqn{r_{kk}}{r_kk} near zero adds almost nothing, though
#'     many such items can add up, and \eqn{r_{kk}}{r_kk} = .02 still allows a
#'     correlation of .14 with an outcome;
#'   \item the number of raters in a sample affects how precisely \code{nFK} is
#'     estimated, not what it estimates;
#'   \item \code{nFK} does not say how many dimensions the averages themselves
#'     have. Two items with .30 on the diagonal give \code{nFK} = .60 if they
#'     are unrelated and .47 if their averages correlate .99. Nor does
#'     \code{cov2cor(rMat)} answer that: it gives every item the same weight,
#'     however little raters agree on it, and returns \eqn{K}.
#' }
#'
#' \strong{For occasions: retest correlations of composites.} No average over
#' infinitely many occasions is needed. Form any \eqn{K} composites of the items
#' that are uncorrelated under \eqn{\mathbf{O}}{O}, and correlate each with
#' itself at the later occasion. These correlations add up to \code{nFK}.
#'
#' \strong{As a number of factors.}
#' \deqn{\mathrm{nFK} = \sum_f \omega_{\max,f}}{nFK = sum_f omega_max,f}
#' where \eqn{\omega_{\max,f}}{omega_max,f} (Bentler, 1968; Lord, 1958) is the
#' reliability of the \eqn{f}-th of \eqn{K} uncorrelated composites of the
#' items, each as reliable as possible given those before it. When items
#' measuring a factor are tau-equivalent (uniform loadings, uniform
#' within-cluster correlation), \eqn{\omega_{\max}}{omega_max} collapses to
#' Cronbach's \eqn{\alpha}, and for symmetric scales further to Spearman-Brown.
#'
#' @section Special cases and method:
#' \itemize{
#'   \item \emph{\eqn{K} orthogonal items, each at reliability \eqn{\rho}}:
#'     \eqn{\mathrm{nFK} = K \rho}.
#'   \item \emph{One factor measured by \eqn{K} tau-equivalent items at
#'     within-cluster correlation \eqn{r}, diagonal \eqn{= r}}:
#'     \eqn{\mathrm{nFK} = \mathrm{SB}(K, r) = K r / (1 + (K-1) r)}.
#'   \item \emph{Rank-deficient matrices}: components with zero loadings
#'     contribute zero, so the matrix rank is the upper bound on \code{nFK}.
#' }
#'
#' \strong{Method.} Eigendecompose \code{rMat} to get loadings \eqn{\mathbf{L}
#' = \mathbf{V} \mathbf{D}^{1/2}}; optionally rotate. Form the \eqn{2K \times
#' 2K} joint matrix
#' \deqn{\mathbf{B} = \begin{bmatrix} \mathbf{R} & \mathbf{L} \\
#' \mathbf{L}' & \mathbf{0} \end{bmatrix},}
#' fix \eqn{\mathrm{diag}(\mathbf{B}) = 1}, and smooth to the nearest
#' correlation matrix via \code{Matrix::nearPD()} (Higham, 2002). The joint
#' matrix is rank-deficient by construction (components are exact linear
#' combinations of items), and this smoothing is what drives \eqn{R^2_f} below
#' 1 in collinear cases. From the smoothed item block \eqn{\mathbf{R}_{xx}}
#' and item-component block \eqn{\mathbf{L}^*}, compute the OLS \eqn{R^2_f =
#' \mathbf{L}^{*\prime}_{\cdot f} \mathbf{R}_{xx}^{-1} \mathbf{L}^*_{\cdot f}};
#' \code{nFK} is their sum. Without rotation, each \eqn{R^2_f} equals
#' \eqn{\omega_{\max,f}} when all items have the same value on the diagonal.
#' Otherwise the two can differ for single components, but not in total.
#' @return A named list with:
#' \describe{
#'   \item{\code{PCAloadings}}{Unsmoothed PCA loadings (items x components),
#'     after rotation if requested.}
#'   \item{\code{r2}}{Named numeric vector: the \eqn{R^2} for predicting each
#'     component from a single rating of each item, that is, how reliably the
#'     component is recovered (see Details). Each item is taken to come from a
#'     different rater or occasion, so these are not limits for an index made
#'     from one rater's answers; see \code{\link{predictionLimit}}.}
#'   \item{\code{nFK}}{The sum of \code{r2}: the most that the \eqn{R^2} values
#'     of uncorrelated outcomes can be expected to add up to, or the effective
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
#' @seealso \code{\link{nFKitems}} for choosing items;
#'   \code{\link{predictionLimit}} for how well the items could predict
#'   one outcome; \code{\link{avgLagR}} and \code{\link{betweenR}} for the input
#'   matrix.
#' @examples
#' # Prediction over time: people described themselves twice, about a year apart
#' ok <- with(powerTraits$people, id[!linkageIssue])
#' T1 <- powerTraits$T1[powerTraits$T1$id %in% ok, ]
#' T2 <- powerTraits$T2[match(T1$id, powerTraits$T2$id), ]
#'
#' # With room for six items, which set could predict more a year ahead?
#' narrow <- c("Talkative", "Shy", "Quiet", "Reserved", "Extraverted", "Introverted")
#' broad  <- c("Talkative", "Shy", "Kind", "Organized", "Creative", "Anxious")
#' nFK(avgLagR(T1[narrow], T2[narrow]))$nFK
#' nFK(avgLagR(T1[broad], T2[broad]))$nFK
#'
#' # One item: the highest correlation to expect with an outcome a year later,
#' # and the correlation observed with power as rated by others
#' traits <- c("Assertive", "Dominant", "Influential")
#' limit <- sqrt(diag(avgLagR(T1[traits], T2[traits])))
#' observed <- cor(T1[traits], T2$power, use = "pairwise")[, 1]
#' round(cbind(observed, limit), 2)
#'
#' # Prediction from raters, from a long file with one row per rating: a single
#' # rating of each trait, then averages over three raters. (For an index made
#' # from one rater's answers, see ?predictionLimit.)
#' items <- c("dependablereliable", "organizedefficient",
#'            "kindheartedcaring", "outgoingextraverted")
#' fit <- betweenR(peerRatings, items, between = "target", across = "rater",
#'                 n_raters = 3)
#' nFK(fit$r)$nFK
#' nFK(fit$r_avg)$nFK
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
  # introduces the perturbation that drives R^2_f below 1 in collinear cases.
  bigmat <- as.matrix(Matrix::nearPD(bigmat, corr = TRUE, keepDiag = TRUE)$mat)

  R_xx        <- bigmat[1:p, 1:p, drop = FALSE]
  L_smoothed  <- bigmat[1:p, (p + 1):(2 * p), drop = FALSE]

  R2 <- colSums(L_smoothed * solve(R_xx, L_smoothed))
  names(R2) <- colnames(L)

  list(PCAloadings = L,
       r2          = R2,
       nFK         = sum(R2))
}
