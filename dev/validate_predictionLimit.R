# Validation checks for predictionLimit(). Run from the package root:
#   Rscript dev/validate_predictionLimit.R          (formulas, real data, input)
#   Rscript dev/validate_predictionLimit.R cv       (cross-validation against known limits, ~1 min)
#   Rscript dev/validate_predictionLimit.R large    (500 items, ~1 min)
suppressMessages(devtools::load_all(quiet = TRUE)); set.seed(1); bad <- 0
mode <- c(commandArgs(TRUE), "main")[1]
check <- function(d, ok) { cat(if (isTRUE(ok)) "  PASS " else "  FAIL ", d, "\n"); if (!isTRUE(ok)) bad <<- bad + 1 }
errs <- function(x) inherits(try(x, silent = TRUE), "try-error")
rt <- function(M) { e <- eigen(M, symmetric = TRUE); e$vectors %*% (t(e$vectors) * sqrt(pmax(e$values, 0))) }
# A population of K items, `nf` factors: shared across raters (B), specific to a
# rater (W, mostly a general impression). Total variance 1 per item.
population <- function(K, nf) {
  L <- matrix(rnorm(K * nf, 0, .07), K); L[cbind(1:K, rep_len(1:nf, K))] <- .45
  B <- tcrossprod(L) + diag(.03, K); g <- pmin(pmax(rnorm(K, .45, .08), 0), .65)
  W <- tcrossprod(g); W <- W + diag(pmax(1 - diag(B) - diag(W), .05)); s <- sqrt(diag(B + W))
  list(B = B / outer(s, s), W = W / outer(s, s))
}
ratings <- function(p, G, n = 3) { K <- nrow(p$B); id <- rep(1:G, each = n)
  d <- (matrix(rnorm(G * K), G) %*% rt(p$B))[id, , drop = FALSE] + matrix(rnorm(G * n * K), G * n) %*% rt(p$W)
  data.frame(t = id, d) }
if (mode == "main") {
  K <- 5; ld <- matrix(c(.6, .5, .4, .1, 0, 0, .1, .2, .5, .6), K); R <- tcrossprod(ld) + diag(.03, K)
  g <- c(.5, .5, .4, -.2, .3); W <- tcrossprod(g); W <- W + diag(1 - diag(R) - diag(W)); S <- R + W
  dimnames(R) <- dimnames(S) <- list(letters[1:K], letters[1:K]); L <- predictionLimit(R, total = S); w <- L$items$weight
  ratio <- function(w, n = 1) drop(t(w) %*% R %*% w) / drop(t(w) %*% (R + W / n) %*% w)
  cat("From correlations\n")
  check("weights reach the limit, SD 1", abs(ratio(w) - L$R2) < 1e-10 && abs(drop(t(w) %*% S %*% w) - 1) < 1e-10)
  check("no other weights do better", max(replicate(20000, ratio(rnorm(K)))) <= L$R2 + 1e-10 &&
    abs(max(replicate(10, -optim(rnorm(K), function(w) -ratio(w), method = "BFGS")$value)) - L$R2) < 1e-5)
  O <- R; diag(O) <- 1
  check("separate raters: largest eigenvalue of O^-1 R", abs(L$R2_separate - max(Re(eigen(solve(O, R))$values))) < 1e-10)
  L3 <- predictionLimit(R, total = S, n_raters = 3)
  check("3 raters: largest eigenvalue with W / 3 (same weights)", abs(L3$R2 - max(Re(eigen(solve(R + W / 3, R))$values))) < 1e-10 && abs(ratio(w, 3) - L3$R2) < 1e-10)
  check("one item: its agreement; 3 raters: Spearman-Brown", abs(predictionLimit(matrix(.3), total = matrix(1))$R2 - .3) < 1e-12 && abs(predictionLimit(matrix(.3), total = matrix(1), n_raters = 3)$R2 - .9 / 1.6) < 1e-12)
  check("infinitely many raters: 1", predictionLimit(R, total = S, n_raters = Inf)$R2 == 1)
  ex <- predictionLimit(matrix(c(.3, .29, .29, .3), 2), total = matrix(c(1, .7, .7, 1), 2))
  check("worked example in the help page (.35)", round(ex$R2, 2) == .35)
  cat("Outcomes predicted by regression, 200,000 targets\n")
  n <- 2e5; Bs <- matrix(rnorm(n * K), n) %*% rt(R); x <- Bs + matrix(rnorm(n * K), n) %*% rt(W); R2 <- function(y, x) summary(lm(y ~ x))$r.squared
  check("the best-suited outcome reaches it", abs(R2(drop(Bs %*% w), x) - L$R2) < .01)
  check("200 other outcomes stay below", max(replicate(200, { i <- 1:20000; R2((Bs %*% rnorm(K))[i], x[i, ]) })) < L$R2 + .015)
  cat("From ratings\n")
  v <- names(peerRatings)[-(1:2)]; d <- peerRatings[complete.cases(peerRatings), ]; d <- rbind(d, d[1:20, ]); d[nrow(d) - 0:19, v] <- d[sample(nrow(d), 20), v]
  n2 <- tapply(d$rater, d$target, function(r) length(unique(r))); d <- d[d$target %in% names(n2)[n2 > 1], ]
  for (ac in list("rater", NULL)) { f <- betweenR(d, v[1:8], "target", ac, se_over = "between"); p <- pairCov(as.matrix(d[v[1:8]]), d$target, if (is.null(ac)) seq_len(nrow(d)) else d$rater, !is.null(ac))
    check(paste("pairCov() equals betweenR(), across =", if (is.null(ac)) "NULL" else ac), max(abs(p$total - f$cov$total), abs(p$shared - f$cov$between)) < 1e-9) }
  set.seed(9); before <- .Random.seed; a <- predictionLimit(peerRatings, v[1:6], "target", "rater"); check("your random stream is left alone", identical(before, .Random.seed))
  check("same seed, same result; row order doesn't matter to R2_fitted", identical(a, predictionLimit(peerRatings, v[1:6], "target", "rater")) && abs(a$R2_fitted - predictionLimit(peerRatings[sample(952), ], v[1:6], "target", "rater")$R2_fitted) < 1e-9)
  check("n_raters is Spearman-Brown on each repeat", isTRUE(all.equal(predictionLimit(peerRatings, v[1:6], "target", "rater", n_raters = 3)$R2_repeats, 3 * a$R2_repeats / (1 + 2 * a$R2_repeats))))
  check("one item is close to its ICC", { o <- predictionLimit(peerRatings, "loudnoisy", "target", "rater"); abs(o$R2 - o$items$R2_alone) < .03 })
  check("prints", any(grepl("cross-validated", capture.output(print(a)))) && any(grepl("from correlations", capture.output(print(L)))))
  cat("Input handling\n"); pr <- function(...) errs(predictionLimit(peerRatings, ...))
  check("bad input stops", all(errs(predictionLimit(R)), errs(predictionLimit(R, total = R)), errs(predictionLimit(R, total = S[5:1, 5:1])), errs(predictionLimit(R, total = S, n_raters = 0)), errs(predictionLimit(R, "a", total = S)),
    pr(), pr(v), pr("nope", "target"), pr(v, "target", "target"), pr(v, "target", "rater", folds = 1), pr(v, "target", "rater", folds = 50), pr(v, "target", "rater", total = S)))
}
if (mode == "cv") {
  cat("Cross-validated limit against the true one (means over samples)\n")
  # dorm-like: 281 targets rated by 2 or 3
  for (z in list(c(6, 3, 30), c(20, 5, 15), c(57, 8, 8))) { K <- z[1]
    x <- replicate(z[3], { p <- population(K, z[2]); d <- ratings(p, 280); d <- d[-sample(which(!duplicated(d$t)), 140), ]
      l <- predictionLimit(d, names(d)[-1], "t", repeats = 2, seed = NULL); k <- l$items$weight; c(bestComposite(p$B, p$B + p$W)$value, l$R2_fitted, l$R2, drop(t(k) %*% p$B %*% k) / drop(t(k) %*% (p$B + p$W) %*% k)) })
    m <- rowMeans(x); cat(sprintf("  %d items: true %.3f | without CV %.3f | cross-validated %.3f (SD of difference %.3f) | weights' real agreement %.3f\n", K, m[1], m[2], m[3], sd(x[3, ] - x[1, ]), m[4]))
    check("cross-validated matches what the weights really reach", abs(m[3] - m[4]) < .03); check("true limit lies between the two", m[3] < m[1] + .01 && m[2] > m[1] - .01) }
}
if (mode == "large") {
  p <- population(500, 8); d <- ratings(p, 300); t <- system.time(l <- predictionLimit(d, names(d)[-1], "t", repeats = 1))[[3]]; true <- bestComposite(p$B, p$B + p$W)$value
  cat(sprintf("  500 items, 300 targets x 3, one repeat: %.0f s; true %.3f, cross-validated %.3f, without %s\n", t, true, l$R2, format(l$R2_fitted)))
  check("close to the true limit", abs(l$R2 - true) < .03)
}
cat(if (bad) paste(bad, "FAILED\n") else "ALL PASS\n")
