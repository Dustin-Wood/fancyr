# Validation checks for betweenR(). Run from the package root:
#   Rscript dev/validate_between.R         (formulas, comparisons, edge cases)
#   Rscript dev/validate_between.R sim     (coverage and error rates, ~1 min)
suppressMessages(devtools::load_all(quiet = TRUE))

pass <- 0; fail <- 0
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1; cat("  PASS ", desc, "\n") }
  else            { fail <<- fail + 1; cat("  FAIL ", desc, "\n") }
}
errs <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# Simulated ratings: x1, x2 share target variance (r = .2 across raters), x3
# has its own, x4 has none. Raters differ in leniency on every item.
ST <- diag(c(.4, .3, .3, 0)); ST[1, 2] <- ST[2, 1] <- .2
SR <- .1 * diag(4) + .1
SE <- diag(1 - diag(ST) - diag(SR)); SE[1, 2] <- SE[2, 1] <- .1
root <- function(S) { e <- eigen(S); e$vectors %*% diag(sqrt(pmax(e$values, 0))) %*% t(e$vectors) }
draw <- function(n, S) matrix(rnorm(4 * n), n) %*% root(S)
items <- paste0("x", 1:4)
simRatings <- function(d, miss = 0) {
  X <- draw(max(d$t), ST)[d$t, ] + draw(max(d$r), SR)[d$r, ] + draw(nrow(d), SE)
  X[runif(length(X)) < miss] <- NA
  colnames(X) <- items
  cbind(d, X)
}
sparse <- function(T, R, k) do.call(rbind, lapply(seq_len(R), function(r)
  data.frame(t = sample(T, k), r = r)))

if (!identical(commandArgs(TRUE), "sim")) {

cat("\n1. Closed form matches an explicit loop over pairs\n")
set.seed(1)
d <- sparse(12, 14, 3)
d <- simRatings(rbind(d, d[1:4, ]), miss = .1)   # some repeats, some missing
src <- tapply(d$r, d$t, function(r) length(unique(r)))
d_used <- d[d$t %in% names(src)[src > 1], ]       # rated by 2+ sources
brute <- function(d) {
  p <- length(items); out <- matrix(NA, p, p); X <- as.matrix(d[items])
  tot <- wit <- out
  for (i in 1:p) for (j in 1:p) {
    ok <- which(!is.na(X[, i]) & !is.na(X[, j]))
    nt <- table(d$t[ok]); a <- b <- c(0, 0)
    for (u in ok) for (v in ok) if (u != v && d$r[u] != d$r[v]) {
      cp <- (X[u, i] - X[v, i]) * (X[u, j] - X[v, j]) / 2
      if (d$t[u] != d$t[v]) a <- a + c(cp, 1)
      else { w <- 1 / nt[[as.character(d$t[u])]]; b <- b + w * c(cp, 1) }
    }
    tot[i, j] <- a[1] / a[2]; wit[i, j] <- b[1] / b[2]
  }
  (tot - wit) / sqrt(outer(diag(tot), diag(tot)))
}
f <- betweenR(d, items, "t", "r")
check("estimates", max(abs(f$r - brute(d_used))) < 1e-10)
# The units used stay fixed, even if a deletion leaves one with a single rating
jackV <- function(g) {
  reps <- sapply(unique(g), function(u) brute(d_used[g != u, ]) - f$r)
  G <- ncol(reps); matrix((G - 1) / G * (rowSums(reps^2) - rowSums(reps)^2 / G), 4)
}
Vt <- jackV(d_used$t); Vr <- jackV(d_used$r); Vc <- jackV(paste(d_used$t, d_used$r))
check("standard errors, over targets",
      max(abs(betweenR(d, items, "t", "r", se_over = "between")$se - sqrt(Vt))) < 1e-10)
check("standard errors, over both",
      max(abs(f$se - sqrt(pmax(Vt + Vr - Vc, Vt)))) < 1e-10)

x <- c(4, 5, 3); y <- c(2, 4, 3); off <- !diag(3)
check("worked example in ?betweenR",
      sum(outer(x, y)[off]) == 71 && sum(x) * sum(y) - sum(x * y) == 71 &&
        sum(outer(x, x, `-`) * outer(y, y, `-`)) / 2 == 3 &&
        3 * sum(x * y) - sum(x) * sum(y) == 3)
b4 <- simRatings(data.frame(t = rep(1:50, each = 4), r = 1:200))
fb <- betweenR(b4, items, "t", "r")
aov1 <- sapply(items, function(v) {
  ms <- anova(lm(b4[[v]] ~ factor(b4$t)))[["Mean Sq"]]
  (ms[1] - ms[2]) / (ms[1] + 3 * ms[2]) })
check("balanced, separate raters: equals ANOVA ICC(1)", max(abs(aov1 - fb$items$icc)) < 1e-10)
pr <- merge(b4, b4, by = "t"); pr <- pr[pr$r.x != pr$r.y, ]
de <- cor(pr[paste0(items, ".x")], pr[paste0(items, ".y")])
check("stacked double entry: close, with lower ICCs",
      max(abs(de - fb$r)) < .03 && all(diag(de) < fb$items$icc))

cat("\n2. Internal consistency\n")
total <- cov2cor(f$cov$total)
check("r + within = total correlations", max(abs(f$r + f$within - total)) < 1e-10)
check("symmetric", isSymmetric(f$r) && isSymmetric(f$se))
d2 <- d; d2$x1 <- 100 - 7 * d2$x1
g <- betweenR(d2, items, "t", "r"); s <- c(-1, 1, 1, 1)
check("rescaling and reversing an item only flips signs",
      max(abs(g$r - f$r * outer(s, s))) < 1e-10 && max(abs(g$se - f$se)) < 1e-10)
o <- sample(nrow(d))
check("row order doesn't matter", max(abs(betweenR(d[o, ], items, "t", "r")$r - f$r)) < 1e-10)
check("$pairs and $items match $r", all.equal(f$pairs$r[1], f$r[1, 2]) &&
        all.equal(f$items$icc, unname(diag(f$r))))
sm <- suppressWarnings(betweenR(d, items, "t", "r", posdef = "Higham"))
check("posdef = \"Higham\" gives no negative eigenvalues", min(eigen(sm$r)$values) > -1e-6)

cat("\n3. Agreement with lavaan, lme4 and avgLagR\n")
set.seed(2)
d <- simRatings(data.frame(t = rep(1:200, each = 4), r = 1:800))
f <- betweenR(d, items, "t")
h <- lavaan::lavInspect(suppressWarnings(lavaan::sem(nullModellavaan(d[items]), data = d,
       cluster = "t", fixed.x = FALSE)), "h1")
B <- unclass(h$t$cov); W <- unclass(h$within$cov); sdv <- sqrt(diag(B + W))
check("lavaan two-level ML (4 items, balanced)", max(abs(f$r - (B / outer(sdv, sdv)))) < .015)
d <- simRatings(expand.grid(t = 1:40, r = 1:20))
f <- betweenR(d, items, "t", "r")
icc <- sapply(items, function(v) {
  q <- as.data.frame(lme4::VarCorr(suppressMessages(lme4::lmer(d[[v]] ~ 1 + (1 | t) + (1 | r), d))))
  q$vcov[q$grp == "t"] / sum(q$vcov) })
check("lme4 with crossed targets and raters", max(abs(icc - f$items$icc)) < .01)
P <- powerTraits; it <- P$items$item[1:20]
both <- intersect(P$T1$id[complete.cases(P$T1[it])], P$T2$id[complete.cases(P$T2[it])])
x1 <- P$T1[match(both, P$T1$id), ]; x2 <- P$T2[match(both, P$T2$id), ]
f <- betweenR(rbind(cbind(wave = 1, x1[c("id", it)]), cbind(wave = 2, x2[c("id", it)])),
              it, "id", "wave")
g <- avgLagR(x1[it], x2[it]); cv <- cov(x1[it], x2[it])
check("two waves: close to avgLagR()", max(abs(f$r - g)) < .015)
check("two waves: covariances are identical", max(abs(f$cov$between - (cv + t(cv)) / 2)) < 1e-10)
z <- betweenR(rbind(data.frame(id = both, wave = 1, scale(x1[it]), check.names = FALSE),
                    data.frame(id = both, wave = 2, scale(x2[it]), check.names = FALSE)),
              it, "id", "wave")
check("standardized within wave: matches avgLagR()", max(abs(z$r - g)) < .003)
one <- data.frame(id = -(1:50), wave = 1, 3 * x1[1:50, it], check.names = FALSE)
f2 <- betweenR(rbind(cbind(wave = 1, x1[c("id", it)]), cbind(wave = 2, x2[c("id", it)]),
                     one[c("wave", "id", it)]), it, "id", "wave")
check("units rated once don't affect results", identical(f2$r, f$r) && f2$settings$n_single == 50)

cat("\n4. Averages over k ratings\n")
set.seed(4)
n <- 20000; kk <- 3
d <- simRatings(data.frame(t = rep(1:n, each = 2 * kk), r = seq_len(2 * kk * n)))
panel <- rep(rep(1:2, each = kk), n)          # every rater rates every item
m1 <- rowsum(d[panel == 1, items], d$t[panel == 1])
m2 <- rowsum(d[panel == 2, items], d$t[panel == 2])
fk <- betweenR(d[d$t <= 4000, ], items, "t", n_raters = kk)
expected <- kk * ST / sqrt(outer(1 + (kk - 1) * diag(ST), 1 + (kk - 1) * diag(ST)))
check("simulated new panels correlate as the formula says", max(abs(cor(m1, m2) - expected)) < .025)
check("within one panel, averages correlate more", cor(m1)[1, 2] > expected[1, 2] + .05)
ok <- fk$items$icc > 0
check("$r_avg recovers it from single ratings", max(abs(fk$r_avg - expected)[1:3, 1:3]) < .05)
check("$items and $pairs match $r_avg", all.equal(fk$items$icc_avg[ok], unname(diag(fk$r_avg))[ok]) &&
        all.equal(fk$pairs$r_avg[1], fk$r_avg[1, 2]) && all(fk$items$n_raters == kk))
s3 <- items[1:3]; d4 <- d[d$t <= 500, ]
f0 <- betweenR(d4, s3, "t")
check("n_raters = 1 gives $r", max(abs(betweenR(d4, s3, "t", n_raters = 1)$r_avg - f0$r)) < 1e-12)
fi <- betweenR(d4, s3, "t", n_raters = Inf)
check("n_raters = Inf gives r_adj", all.equal(fi$pairs$r_avg, fi$pairs$r_adj) && all.equal(fi$items$icc_avg, rep(1, 3)))
check("without n_raters: no $r_avg, number from the data", is.null(f0$r_avg) && is.null(f0$pairs$r_avg) &&
        all.equal(f0$items$n_raters, rep(6, 3)))
check("worked example in ?betweenR", all(round(
  newPanelR(matrix(c(.3, .2, .2, .3), 2), 3)[1, ], 2) == c(.56, .38)))
neg <- newPanelR(matrix(c(-.02, .01, .01, .3), 2), 5)
check("ICC below zero gives NA", identical(is.na(neg), matrix(c(TRUE, TRUE, TRUE, FALSE), 2)))
cr <- simRatings(expand.grid(t = 1:n, r = 1:(2 * kk)))   # one panel rates all targets
c1 <- rowsum(cr[cr$r <= kk, items], cr$t[cr$r <= kk]); c2 <- rowsum(cr[cr$r > kk, items], cr$t[cr$r > kk])
check("leniency drops out when a panel rates everyone", all(diag(cor(c1, c2))[1:3] > diag(expected)[1:3] + .01))
check("bad n_raters", all(sapply(list(0, NA, "a", 1:2), function(k) errs(betweenR(d4, s3, "t", n_raters = k)))))
check("prints with n_raters", any(grepl("r_avg", capture.output(print(betweenR(d4, s3, "t", n_raters = 3))))))

cat("\n5. Input handling\n")
d <- simRatings(expand.grid(t = 1:40, r = 1:20))
check("unknown item", errs(betweenR(d, "nope", "t")))
check("nothing rated twice", errs(betweenR(d[!duplicated(d$t), ], items, "t")))
check("constant item", errs(betweenR(transform(d, x1 = 1), items, "t")))
check("se_over = \"both\" without across", errs(betweenR(d, items, "t", se_over = "both")))
f1 <- betweenR(d, "x1", "t", "r")
check("one item", nrow(f1$pairs) == 0 && length(capture.output(print(f1))) > 3)
d3 <- d; d3$t[1:3] <- NA; d3$t <- factor(d3$t); d3$x1 <- factor(round(d3$x1))
check("factor IDs, factor items, missing IDs",
      suppressMessages(betweenR(d3, items, "t", "r"))$settings$n_rows == nrow(d) - 3)
check("drop_self", betweenR(d, items, "t", "r", drop_self = TRUE)$settings$n_rows == nrow(d) - 20)

} else {

cat("\n6. Coverage and error rates (nominal .95 and .05)\n")
run <- function(lab, design, R = 150) {
  truth <- c(diag(ST), ST[1, 2], 0, 0)
  m <- sapply(seq_len(R), function(i) {
    f <- betweenR(simRatings(design()), items, "t", "r"); q <- f$pairs[c(1, 2, 6), ]
    c(f$items$icc, q$r, f$items$se, q$se, f$items$ci.lower, q$ci.lower,
      f$items$ci.upper, q$ci.upper, f$items$p, q$p) })
  b <- function(k) m[7 * (k - 1) + 1:7, ]
  out <- rbind(true = truth, mean = rowMeans(b(1)), sd = apply(b(1), 1, sd),
               mean_se = rowMeans(b(2)), coverage = rowMeans(b(3) <= truth & truth <= b(4)),
               reject = rowMeans(b(5) < .05))
  colnames(out) <- c("icc1", "icc2", "icc3", "icc4", "r12", "r13", "r34")
  cat("\n", lab, "\n"); print(round(out, 3))
  check(paste(lab, "- unbiased"), all(abs(out["mean", ] - truth) < .02))
  check(paste(lab, "- coverage"), all(out["coverage", ] > .88))
  check(paste(lab, "- false positives"), all(out["reject", truth == 0] < .11))
}
set.seed(3)
run("each rater rates 3 of 150 targets", function() sparse(150, 120, 3))
run("15 raters rate all 40 targets", function() expand.grid(t = 1:40, r = 1:15))
}
cat("\n", pass, "passed,", fail, "failed\n")
if (fail) quit(status = 1)
