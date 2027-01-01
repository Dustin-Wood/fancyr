#' Which Items to Keep: Order Items by What They Add to nFK
#'
#' @description
#' A survey has room for 10 items, and there are 57 to choose from. Which 10
#' measure the most? \code{nFKitems} puts items in order by how much each adds
#' to \code{\link{nFK}}, the effective number of orthogonal factors measured by a
#' set of items, and finds the set of a given \code{size} with the highest
#' \code{nFK}.
#'
#' Given the ratings themselves, it also shows what the choice is worth in
#' targets that were not used to make it.
#'
#' @param x The ratings: a data frame in long format, one row per rating
#'   occasion, as for \code{\link{betweenR}}. Or, without held-out values, a
#'   \code{\link{betweenR}} result, or a matrix as for \code{\link{nFK}}, such as
#'   from \code{\link{avgLagR}}.
#' @param size Number of items there is room for. If \code{NULL} (default), the
#'   items are only put in order.
#' @param items,between,across Only with ratings: the names of the rated
#'   variables, of the variable identifying what was rated (e.g.
#'   \code{"target"}), and of the one identifying the source of the ratings
#'   (e.g. \code{"rater"}), as in \code{\link{betweenR}}. Leave out
#'   \code{across} only if no source appears for more than one target.
#' @param keep Names of items that must be included. They come first in the
#'   order and count towards \code{size}.
#' @param folds,repeats Only with ratings: number of groups the targets are
#'   divided into for the held-out values, and number of times this is repeated
#'   with a new division. Both default to 5.
#' @param seed Random seed, so that the divisions can be reproduced. Your own
#'   random-number stream is restored afterwards. \code{NULL} leaves the seed
#'   alone.
#'
#' @details
#' \strong{Why a size is needed.} Apart from sampling, adding an item never lowers
#' \code{nFK}, so the set with the highest \code{nFK} is always the full set. The
#' useful question is which items to choose when there isn't room for all.
#'
#' \strong{What an item adds.} Take out of an item everything that the items
#' already chosen predict. The agreement between raters (or occasions) on what
#' is left is exactly what the item adds to \code{nFK}. An item adds little if
#' raters don't agree on it, or if they do but the chosen items already cover it.
#' The order starts with the item with the highest agreement, and each step adds
#' the item that adds the most.
#'
#' \strong{What a set's nFK means.} It is the part of the full set's \code{nFK}
#' that the chosen items account for.
#'
#' \strong{Finding the set.} With \code{size}, the first \code{size} items in the
#' order are the starting point. Items are then exchanged, one for one, as long as
#' an exchange raises \code{nFK}. This doesn't try every possible set, so a
#' slightly better one can exist. The set comes first in the table,
#' and the other items follow in the order in which they would be added.
#'
#' @section Held-out values:
#' Items chosen because they did well in a sample did so partly by chance, so
#' \code{nFK} in that sample tends to be too high. With ratings, the targets are
#' divided into \code{folds} groups. For each group, the items are chosen and
#' weighted using the other targets only, and \code{nFK} is then estimated in the
#' group set aside. Row \eqn{k} of \code{held_out} therefore says what to expect
#' from choosing \eqn{k} items this way, not from these particular items, since
#' other targets can lead to other choices.
#'
#' Held-out values don't remove all of the upward tendency with many items and
#' few people. In simulations based on \code{\link{peerRatings}} they were close
#' up to about 30 items, and too high for all 57. Use the top of the table with
#' more confidence than the bottom.
#'
#' @section Using the result:
#' \itemize{
#'   \item \emph{Similar items can stand in for each other.} Which items are
#'     chosen can change a good deal from sample to sample while the set's
#'     \code{nFK} hardly does. \code{$substitutes} gives the best replacement for
#'     each chosen item and what it would cost. If the cost is small, choose on
#'     other grounds, such as wording.
#'   \item \emph{The aim is breadth.} The set leaves the most room for
#'     predicting many different things, added up. To predict one outcome, a
#'     narrower set can be better; see \code{\link{predictionLimit}}.
#'   \item \emph{The items come from separate raters or occasions}, as in
#'     \code{nFK}. What one person's answers share only because the same person
#'     gave them is not considered.
#'   \item \emph{Averages over raters.} If ratings will be averaged over, say,
#'     three raters, use \code{betweenR(..., n_raters = 3)$r_avg} as \code{x}.
#'     The best items can differ.
#' }
#'
#' @return An object of class \code{nFKitems}, a list with
#' \describe{
#'   \item{\code{table}}{One row per item, in order, rounded to 3 decimals:
#'     \code{agreement}, the item's agreement between raters or occasions;
#'     \code{gain}, what it adds to the items above it; \code{nFK}, the value for
#'     the items down to this row; and, with ratings, \code{held_out}.}
#'   \item{\code{set}}{Only with \code{size}: the names of the chosen items.}
#'   \item{\code{nFK}}{Only with \code{size}: \code{nFK} of the set in this
#'     sample.}
#'   \item{\code{substitutes}}{Only with \code{size}: for each chosen item not in
#'     \code{keep}, the best \code{substitute} outside the set, and the
#'     \code{loss} in \code{nFK} from using it.}
#'   \item{\code{settings}}{Arguments used and counts.}
#' }
#' Negative eigenvalues of the matrix are set to zero before items are chosen, so
#' \code{nFK} can differ slightly from \code{\link{nFK}()} for the same items.
#' @seealso \code{\link{nFK}}, \code{\link{betweenR}}, \code{\link{avgLagR}},
#'   \code{\link{predictionLimit}}.
#' @examples
#' # Room for 4 of 12 traits
#' traits <- c("loudnoisy", "outgoingextraverted", "bashfulshy",
#'             "organizedefficient", "messysloppy", "dependablereliable",
#'             "kindheartedcaring", "courteouspolite", "welllikedlikeable",
#'             "stylishfashionable", "creativeartistic", "intelligentsmart")
#' nFKitems(peerRatings, size = 4, items = traits, between = "target",
#'          across = "rater")
#'
#' # The same, if kind-hearted has to be one of them
#' nFKitems(peerRatings, size = 4, items = traits, between = "target",
#'          across = "rater", keep = "kindheartedcaring")$set
#'
#' # Over time: which 6 of 59 self-rated traits say most about people a year later?
#' ok <- with(powerTraits$people, id[!linkageIssue])
#' T1 <- powerTraits$T1[powerTraits$T1$id %in% ok, ]
#' T2 <- powerTraits$T2[match(T1$id, powerTraits$T2$id), ]
#' all59 <- powerTraits$items$item
#' nFKitems(avgLagR(T1[all59], T2[all59]), size = 6)
#' @export
nFKitems <- function(x, size = NULL, items = NULL, between = NULL, across = NULL,
                     keep = NULL, folds = 5, repeats = 5, seed = 1) {
  whole <- function(v, min) is.numeric(v) && length(v) == 1L && is.finite(v) && v >= min && v == round(v)
  ratings <- is.data.frame(x)
  if (ratings) {
    if (is.null(items) || is.null(between))
      stop("With ratings, `items` and `between` are needed too.", call. = FALSE)
    if (!whole(folds, 2) || !whole(repeats, 1))
      stop("`folds` must be a whole number, 2 or more, and `repeats` 1 or more.", call. = FALSE)
    d <- prepareRatings(x, items, between, across, folds)
    full <- learnWeights(d$X, d$b, d$a, seq_len(nrow(d$X)), d$crossed)
    R <- agreementMatrix(full)
  } else {
    if (!is.null(items) || !is.null(between) || !is.null(across))
      stop("`items`, `between` and `across` are only used when `x` is a data frame ",
           "of ratings.", call. = FALSE)
    R <- if (inherits(x, "fancyBetween")) x$r else as.matrix(x)
    if (!is.numeric(R) || nrow(R) != ncol(R))
      stop("`x` must be ratings, a betweenR() result, or a square matrix.", call. = FALSE)
    if (anyNA(R)) stop("The matrix can't have missing values.", call. = FALSE)
    if (any(abs(R) > 1 + 1e-6)) stop("`x` must be a matrix of correlations.", call. = FALSE)
    if (all(abs(diag(R) - 1) < 1e-6))
      stop("The diagonal of `x` is all 1s. It must hold each item's observed agreement ",
           "with itself, across raters or occasions; see ?nFK.", call. = FALSE)
    items <- if (is.null(rownames(R))) paste0("item", seq_len(nrow(R))) else rownames(R)
  }
  K <- length(items)
  if (!is.null(size) && (!whole(size, 1) || size > K))
    stop("`size` must be a whole number from 1 to the number of items (", K, ").", call. = FALSE)
  unknown <- setdiff(keep, items)
  if (length(unknown)) stop("In `keep` but not among the items: ", paste(unknown, collapse = ", "), call. = FALSE)
  kept <- match(unique(keep), items)
  if (!is.null(size) && length(kept) > size)
    stop("`keep` has more items than `size` allows.", call. = FALSE)

  agreement <- unname(diag(R))
  R <- smoothAgreement(R)
  out <- orderItems(R, size, kept)
  tab <- data.frame(item = items[out$order], agreement = agreement[out$order],
                    gain = out$gain, nFK = cumsum(out$gain), stringsAsFactors = FALSE)
  if (ratings) tab$held_out <- withSeed(seed, heldOutPath(d, size, kept, folds, repeats))
  tab[-1] <- lapply(tab[-1], round, 3)

  res <- list(table = tab)
  if (!is.null(size)) {
    set <- out$order[seq_len(size)]
    res$set <- items[set]
    res$nFK <- sum(out$gain[seq_len(size)])
    res$substitutes <- substitutesFor(R, set, kept, items)
  }
  res$settings <- list(size = size, keep = keep, n_items = K,
                       n_between = if (ratings) length(unique(d$b)),
                       folds = if (ratings) folds, repeats = if (ratings) repeats)
  structure(res, class = "nFKitems")
}

# Correlations across raters, from the covariances learnWeights() returns.
agreementMatrix <- function(learned) {
  s <- sqrt(diag(learned$total))
  learned$shared / outer(s, s)
}

# Negative eigenvalues set to zero, with the diagonal kept (at least 0), so that
# what an item adds always lies between 0 and 1.
smoothAgreement <- function(R) {
  e <- eigen((R + t(R)) / 2, symmetric = TRUE)
  v <- e$vectors %*% (pmax(e$values, 0) * t(e$vectors))
  s <- sqrt(pmin(pmax(diag(R), 0), 1) / pmax(diag(v), 1e-12))
  s[diag(v) < 1e-12] <- 0
  v * outer(s, s)
}

# Add items one at a time, always the one with the highest agreement on what is
# left of it. Each group of candidates is used up before the next. With
# `weights`, column k has the weights of the k-th residual: uncorrelated
# composites whose agreement adds up to nFK.
addItems <- function(R, groups, weights = FALSE) {
  K <- ncol(R); O <- R; diag(O) <- 1
  left <- seq_len(K); group <- rep(seq_along(groups), lengths(groups))[order(unlist(groups))]
  order <- integer(K); gain <- numeric(K)
  W <- if (weights) matrix(0, K, K); comp <- if (weights) diag(K)
  for (k in seq_len(K)) {
    o <- diag(O); r <- diag(R)
    v <- ifelse(o > 1e-8, r / o, 0)
    v[group[left] > min(group[left])] <- -Inf
    j <- which.max(v)
    order[k] <- left[j]; gain[k] <- max(v[j], 0)
    if (o[j] > 1e-8) {
      if (weights) W[, k] <- comp[, j] / sqrt(o[j])
      b <- O[j, -j] / o[j]; rj <- R[j, -j]
      R <- R[-j, -j, drop = FALSE] - outer(b, rj) - outer(rj, b) + r[j] * outer(b, b)
      O <- O[-j, -j, drop = FALSE] - o[j] * outer(b, b)
      if (weights) comp <- comp[, -j, drop = FALSE] - outer(comp[, j], b)
    } else {
      R <- R[-j, -j, drop = FALSE]; O <- O[-j, -j, drop = FALSE]
      if (weights) comp <- comp[, -j, drop = FALSE]
    }
    left <- left[-j]
  }
  list(order = order, gain = gain, W = W)
}

# What each item would add to `set` (-Inf for items already in it).
gainGiven <- function(R, set) {
  out <- diag(R)
  if (length(set)) {
    O <- R[set, set, drop = FALSE]; diag(O) <- 1
    Rs <- R[set, , drop = FALSE]; b <- pseudoSolve(O, Rs)
    left <- 1 - colSums(Rs * b)
    out <- ifelse(left > 1e-8, (diag(R) - 2 * colSums(Rs * b) +
                                  colSums(b * (R[set, set, drop = FALSE] %*% b))) / left, 0)
    out[set] <- -Inf
  }
  out
}

# solve(), also for exactly redundant items
pseudoSolve <- function(A, B) {
  e <- eigen(A, symmetric = TRUE); ok <- e$values > 1e-8 * max(e$values)
  v <- e$vectors[, ok, drop = FALSE]
  v %*% (crossprod(v, B) / e$values[ok])
}

setValue <- function(R, set) {
  O <- R[set, set, drop = FALSE]; diag(O) <- 1
  sum(diag(pseudoSolve(O, R[set, set, drop = FALSE])))
}

# The best replacement for each item of `set` not in `kept`.
bestSwaps <- function(R, set, kept) {
  free <- setdiff(set, kept)
  if (!length(free) || length(set) == ncol(R)) return(NULL)
  do.call(rbind, lapply(free, function(i) {
    rest <- setdiff(set, i); g <- gainGiven(R, rest); g[i] <- -Inf
    data.frame(out = i, into = which.max(g), nFK = setValue(R, rest) + max(g))
  }))
}

orderItems <- function(R, size, kept, weights = FALSE) {
  all <- seq_len(ncol(R))
  groups <- function(...) Filter(length, list(...))
  out <- addItems(R, groups(kept, setdiff(all, kept)), weights && is.null(size))
  if (is.null(size)) return(out)
  start <- set <- out$order[seq_len(size)]
  value <- setValue(R, set)
  repeat {
    s <- bestSwaps(R, set, kept)
    if (is.null(s) || max(s$nFK) < value + 1e-8) break
    best <- s[which.max(s$nFK), ]
    set[set == best$out] <- best$into; value <- best$nFK
  }
  if (!weights && setequal(set, start)) return(out)
  addItems(R, groups(kept, setdiff(set, kept), setdiff(all, union(set, kept))), weights)
}

substitutesFor <- function(R, set, kept, items) {
  s <- bestSwaps(R, set, kept)
  if (is.null(s)) return(NULL)
  data.frame(item = items[s$out], substitute = items[s$into],
             loss = round(setValue(R, set) - s$nFK, 3), stringsAsFactors = FALSE)
}

# nFK by number of items when items are chosen and weighted in some targets and
# agreement is estimated in the others; mean over repeats.
heldOutPath <- function(d, size, kept, folds, repeats) {
  u <- unique(d$b)
  once <- function(i) {
    fold <- sample(rep_len(seq_len(folds), length(u)))[match(d$b, u)]
    shared <- all <- 0
    for (f in seq_len(folds)) {
      tr <- learnWeights(d$X, d$b, d$a, which(fold != f), d$crossed)
      W <- orderItems(smoothAgreement(agreementMatrix(tr)), size, kept, weights = TRUE)$W /
        sqrt(diag(tr$total))
      te <- fold == f
      pm <- pairCov(standardizeFill(d$X[te, , drop = FALSE], tr$center, tr$scale),
                    d$b[te], d$a[te], d$crossed)
      s <- colSums(W * (pm$shared %*% W))
      shared <- shared + sum(te) * s
      # every item from a different rater: only the items' own variances differ
      all <- all + sum(te) * (s + colSums(W^2 * (diag(pm$total) - diag(pm$shared))))
    }
    cumsum(ifelse(all > 1e-8, shared / all, 0))
  }
  rowMeans(matrix(vapply(seq_len(repeats), once, numeric(ncol(d$X))), ncol = repeats))
}

#' @param digits Number of decimals to print.
#' @param n Number of rows to print. Defaults to \code{size} plus the next 5, or
#'   20 without \code{size}.
#' @param ... Unused.
#' @rdname nFKitems
#' @export
print.nFKitems <- function(x, digits = 2, n = NULL, ...) {
  s <- x$settings; K <- s$n_items; f <- function(v) fmtNum(v, digits)
  held <- !is.null(x$table$held_out)
  if (is.null(n)) n <- if (is.null(s$size)) 20 else s$size + 5
  n <- min(n, K)
  if (is.null(s$size)) cat("Items in order of what they add to nFK: ", K, " items\n\n", sep = "")
  else cat("Best ", s$size, " of ", K, " items: nFK = ", f(x$nFK),
           if (held) paste0(" in this sample, ", f(x$table$held_out[s$size]), " held out"),
           "\n\n", sep = "")
  tab <- utils::head(x$table, n)
  tab[-1] <- lapply(tab[-1], f)
  rows <- utils::capture.output(print(tab, right = TRUE))
  if (!is.null(s$size) && s$size < n)
    rows <- append(rows, "  -- next to be added --", after = s$size + 1)
  cat(rows, sep = "\n")
  if (n < K) cat("... and ", K - n, " more in $table\n", sep = "")
  if (!is.null(x$substitutes)) {
    b <- x$substitutes; b$loss <- f(b$loss)
    cat("\nBest substitute for each, and the nFK lost:\n")
    print(utils::head(b, n), row.names = FALSE)
  }
  invisible(x)
}
