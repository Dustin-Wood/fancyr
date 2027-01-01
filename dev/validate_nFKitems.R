# Validation checks for nFKitems(). Run from the package root:
#   Rscript dev/validate_nFKitems.R        (formulas, real data, input)
#   Rscript dev/validate_nFKitems.R sim    (against a known truth, ~1 min)
suppressMessages(devtools::load_all(quiet = TRUE)); set.seed(1); bad <- 0
mode <- c(commandArgs(TRUE), "main")[1]
check <- function(d, ok) { cat(if (isTRUE(ok)) "  PASS " else "  FAIL ", d, "\n"); if (!isTRUE(ok)) bad <<- bad + 1 }
errs <- function(...) inherits(try(..., silent = TRUE), "try-error")
v <- names(peerRatings)[-(1:2)]
trace <- function(R, s) { O <- R; diag(O) <- 1; sum(diag(solve(O[s, s, drop = FALSE], R[s, s, drop = FALSE]))) }
go <- function(..., x = peerRatings) nFKitems(x, ..., between = "target", across = "rater")
if (mode == "main") {
  R <- smoothAgreement(betweenR(peerRatings, v, "target", "rater", se_over = "between")$r); K <- ncol(R)
  cat("Order and gains\n"); o <- orderItems(R, NULL, integer())
  check("gains add up to tr(O^-1 R) for every number of items", max(abs(cumsum(o$gain) - sapply(1:K, function(k) trace(R, o$order[1:k])))) < 1e-8)
  check("gains lie between 0 and 1; every item appears once", all(o$gain >= 0 & o$gain <= 1) && setequal(o$order, 1:K))
  s <- o$order[1:6]; check("a gain is the agreement on the residual, from regression", { O <- R; diag(O) <- 1; j <- 50; b <- solve(O[s, s], O[s, j]); w <- numeric(K); w[j] <- 1; w[s] <- -b
    abs(drop(w %*% R %*% w) / drop(w %*% O %*% w) - gainGiven(R, s)[j]) < 1e-10 && abs(trace(R, c(s, j)) - trace(R, s) - gainGiven(R, s)[j]) < 1e-8 })
  check("a set's nFK is its part of the full set's", { O <- R; diag(O) <- 1; abs(trace(R, s) - sum(diag(solve(O[s, s], R[s, ] %*% MASS::ginv(R) %*% R[, s])))) < 1e-8 })
  check("adding an item never lowers nFK", all(replicate(200, { z <- sample(K, 9); trace(R, z) >= trace(R, z[-1]) - 1e-9 })))
  cat("Best set of a size, against every possible set\n")
  for (z in list(c(57, 2), c(57, 3), c(16, 5), c(16, 8), c(16, 12))) { r <- replicate(if (z[1] == 57) 1 else 12, { i <- sample(K, z[1]); m <- R[i, i]; f <- nFKitems(m, size = z[2]); c(f$nFK, max(combn(z[1], z[2], function(s) trace(m, s)))) })
    check(sprintf("%d of %d: mean %.3f, best possible %.3f, worst shortfall %.4f", z[2], z[1], mean(r[1, ]), mean(r[2, ]), max(r[2, ] - r[1, ])), max(r[2, ] - r[1, ]) < .02) }
  cat("Real data\n"); a <- go(10, v)
  check("table: set first, nFK is the running sum, 3 decimals", identical(a$table$item[1:10], a$set) && abs(a$table$nFK[10] - a$nFK) < .001 && nrow(a$table) == 57 && max(abs(cumsum(a$table$gain) - a$table$nFK)) < .03 && identical(a$table$gain, round(a$table$gain, 3)))
  n <- nFK(betweenR(peerRatings, a$set, "target", "rater", se_over = "between")$r)$nFK; check(sprintf("close to nFK() of the set (%.2f, %.2f)", a$nFK, n), abs(a$nFK - n) < .15)
  check("held out is below the sample value, above random items", a$table$held_out[10] < a$nFK && a$table$held_out[10] > mean(replicate(200, trace(R, sample(K, 10)))))
  sb <- a$substitutes[3, ]; check("a substitute costs what it says", { r <- R; dimnames(r) <- list(v, v); f <- nFKitems(r, size = 10); b <- f$substitutes[3, ]; abs(f$nFK - trace(r, c(setdiff(f$set, b$item), b$substitute)) - b$loss) < .001 && all(f$substitutes$loss >= 0) })
  k <- go(4, v[1:12], keep = c("bravefearless", "complexdeep")); check("keep: included, first, never substituted", setequal(k$set[1:2], c("bravefearless", "complexdeep")) && !any(k$substitutes$item %in% k$set[1:2]))
  check("keep without size; keep fills size; size = all", setequal(go(items = v[1:6], keep = v[3])$table$item, v[1:6]) && go(1, v[1:6], keep = v[3])$set == v[3] && is.null(go(6, v[1:6])$substitutes))
  check("one item", go(1, "loudnoisy")$set == "loudnoisy")
  set.seed(9); before <- .Random.seed; x1 <- go(4, v[1:8]); check("random stream left alone; same seed, same result", identical(before, .Random.seed) && identical(x1, go(4, v[1:8])))
  f <- betweenR(peerRatings, v[1:8], "target", "rater"); check("betweenR() result equals its matrix", identical(nFKitems(f, 3), nFKitems(f$r, 3)))
  check("duplicates of an item add nothing", { m <- R[c(1:5, 1), c(1:5, 1)]; m <- m / max(diag(m)); m2 <- matrix(1, 3, 3); m2[3, 1:2] <- m2[1:2, 3] <- .2; m2[3, 3] <- .5; abs(nFKitems(m2)$table$gain[3]) < 1e-6 })
  check("items nobody agrees on come last with 0", { m <- diag(c(.5, 0, .3)); g <- nFKitems(m)$table; identical(g$item, c("item1", "item3", "item2")) && g$gain[3] == 0 })
  check("prints", any(grepl("held out", capture.output(print(a)))) && any(grepl("next to be added", capture.output(print(a)))) && any(grepl("in order", capture.output(print(nFKitems(f))))))
  cat("Input handling\n")
  check("bad input stops", all(errs(nFKitems(peerRatings, 3)), errs(go(0, v)), errs(go(2.5, v)), errs(go(58, v)), errs(go(3, v, keep = "nope")), errs(go(1, v, keep = v[1:2])), errs(go(3, c(v, "nope"))), errs(go(3, v, folds = 1)),
    errs(nFKitems(f, 3, items = v)), errs(nFKitems(cor(T <- matrix(rnorm(50), 10)), 2)), errs(nFKitems(f$r[, 1:3], 2)), errs(nFKitems(4 * f$r, 2))))
}
if (mode == "sim") {
  # truth: the smoothed matrices of peerRatings, with its own number of raters per target
  d <- prepareRatings(peerRatings, v, "target", "rater", 5); l <- learnWeights(d$X, d$b, d$a, seq_along(d$b), TRUE)
  B <- smoothAgreement(agreementMatrix(l)); W <- l$total / sqrt(outer(diag(l$total), diag(l$total))) - B; e <- eigen(W); W <- e$vectors %*% (pmax(e$values, 0) * t(e$vectors)); s <- sqrt((1 - diag(B)) / diag(W)); W <- W * outer(s, s)
  rt <- function(M) { e <- eigen(M, symmetric = TRUE); e$vectors %*% (t(e$vectors) * sqrt(pmax(e$values, 0))) }; hb <- rt(B); hw <- rt(W); K <- ncol(B); g <- match(d$b, unique(d$b)); G <- max(g)
  for (k in c(5, 10, 20)) { x <- replicate(12, { y <- data.frame(t = g, (matrix(rnorm(G * K), G) %*% hb)[g, ] + matrix(rnorm(length(g) * K), length(g)) %*% hw); names(y)[-1] <- v
      f <- nFKitems(y, k, v, "t", repeats = 2, seed = NULL); c(f$nFK, trace(B, match(f$set, v)), f$table$held_out[k]) })
    m <- rowMeans(x); best <- sum(orderItems(B, k, integer())$gain[1:k])
    cat(sprintf("  %d items: best possible %.2f | chosen set really %.2f | in sample %.2f, held out %.2f (SD of difference %.2f)\n", k, best, m[2], m[1], m[3], sd(x[3, ] - x[2, ])))
    check("chosen set within 6% of the best possible; held out close to the truth", m[2] > .94 * best && abs(m[3] - m[2]) < .12) }
}
cat(if (bad) paste(bad, "FAILED\n") else "ALL PASS\n")
