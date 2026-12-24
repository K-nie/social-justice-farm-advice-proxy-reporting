# Paths, packages and shared helpers for all scripts.
# Run every script from the paper2 folder, e.g. Rscript code/R/run_all.R

suppressPackageStartupMessages({
  library(haven); library(dplyr); library(tidyr); library(readr); library(ggplot2); library(patchwork)
})
options(dplyr.summarise.inform = FALSE, warn = 1)

root    <- normalizePath(file.path("..", "data", "raw"), mustWork = FALSE)   # survey data as released, one folder per country
proc    <- "data_processed"                                                  # intermediate files (not shared)
tab_dir <- "tables"
fig_dir <- "figures"
for (d in c(proc, tab_dir, fig_dir)) dir.create(d, showWarnings = FALSE)
M <- "\u2212"                                                               # minus sign used in printed tables

# ---- weighted summaries ------------------------------------------------------
wm <- function(x, w) { ok <- !is.na(x) & !is.na(w); sum(x[ok] * w[ok]) / sum(w[ok]) }
wq <- function(x, w, p) { o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) / sum(w) >= p)[1]] }
mean_ci <- function(y, w, cl) {                       # weighted mean with an EA-clustered standard error
  ok <- !is.na(y) & !is.na(w); y <- y[ok]; w <- w[ok]; cl <- cl[ok]
  mu <- sum(w * y) / sum(w); s <- tapply(w * (y - mu) / sum(w), cl, sum); G <- length(s)
  c(est = mu, se = sqrt(sum(s^2) * G / (G - 1)))
}
mode1 <- function(x) { x <- x[!is.na(x) & x > 0]; if (!length(x)) NA_real_ else as.numeric(names(sort(table(x), decreasing = TRUE))[1]) }

# ---- linear models with one set of fixed effects -----------------------------
# Weighted within transformation, survey weights, CR1 standard errors clustered by `cl`.
demean <- function(X, g, w) {
  for (j in seq_len(ncol(X))) { mu <- tapply(X[, j] * w, g, sum) / tapply(w, g, sum); X[, j] <- X[, j] - mu[as.character(g)] }
  X
}
fitv <- function(y, X, fe, w, cl) {
  keep <- complete.cases(y, X, fe, w, cl)
  y <- y[keep]; X <- as.matrix(X[keep, , drop = FALSE]); fe <- fe[keep]; w <- w[keep]; cl <- cl[keep]
  ok <- fe %in% names(which(table(fe) > 1))                   # singleton groups carry no information
  y <- y[ok]; X <- X[ok, , drop = FALSE]; fe <- fe[ok]; w <- w[ok]; cl <- cl[ok]
  Mx <- demean(cbind(y, X), fe, w); yt <- Mx[, 1]; Xt <- Mx[, -1, drop = FALSE]
  Xt <- Xt[, apply(Xt, 2, function(z) sd(z) > 1e-10), drop = FALSE]
  W <- w / mean(w); XtW <- t(Xt * W); A <- solve(XtW %*% Xt)
  b <- as.vector(A %*% XtW %*% yt); names(b) <- colnames(Xt)
  e <- yt - Xt %*% b; S <- rowsum(Xt * W * as.vector(e), cl)
  G <- nrow(S); n <- length(y); k <- ncol(Xt)
  V <- A %*% crossprod(S) %*% A * (G / (G - 1)) * ((n - 1) / (n - k)); dimnames(V) <- list(names(b), names(b))
  list(b = b, V = V, n = n, G = G, nfe = length(unique(fe)))
}
tidyv <- function(f) data.frame(term = names(f$b), est = f$b, se = sqrt(diag(f$V)), n = f$n, G = f$G, nfe = f$nfe)
est1 <- function(y, X, fe, w, cl, tag)
  tryCatch(mutate(tidyv(fitv(y, X, fe, w, cl)), spec = tag), error = function(e) { message(tag, ": ", conditionMessage(e)); NULL })

# ---- design pieces -----------------------------------------------------------
abx <- function(a) {                                   # age bands 15-24 (reference), 25-34, 35-49, 50-64, 65+
  b <- cut(a, c(15, 25, 35, 50, 65, 200), right = FALSE)
  mm <- model.matrix(~b)[, -1, drop = FALSE]; colnames(mm) <- paste0("age", seq_len(ncol(mm))); as.data.frame(mm)
}
roles <- function(d) data.frame(wife = as.numeric(d$female & d$rel == 2), other_female = as.numeric(d$female & d$rel != 2),
                                other_male = as.numeric(!d$female & d$rel != 1))
rd <- function(d) { W <- model.matrix(~factor(wave), d)[, -1, drop = FALSE]; colnames(W) <- paste0("r", seq_len(ncol(W))); as.data.frame(W) }

# Sharpened two-stage q-values (Benjamini, Krieger and Yekutieli 2006, as in Anderson 2008)
bky <- function(p) {
  m <- length(p); q <- rep(1, m); o <- order(p); ps <- p[o]
  for (qq in seq(1, 0.001, by = -0.001)) {
    q1 <- qq / (1 + qq); k <- max(c(0, which(ps <= (1:m) * q1 / m))); q2 <- q1 * m / max(m - k, 1)
    k2 <- max(c(0, which(ps <= (1:m) * q2 / m))); if (k2 > 0) q[o[1:k2]] <- pmin(q[o[1:k2]], qq)
  }
  q
}

# ---- advice channels ---------------------------------------------------------
CH <- c("Government agent", "Group extension events", "Lead farmer", "Peer farmer", "Private extension", "NGO",
        "Farmer association", "Electronic media", "Paper media")
chan_ng <- function(s) case_when(s == 1 ~ "Government agent", s %in% c(7, 8, 9) ~ "Group extension events", s == 2 ~ "Private extension",
  s == 4 ~ "NGO", s == 5 ~ "Farmer association", s == 10 ~ "Lead farmer", s == 11 ~ "Peer farmer", s == 12 ~ "Electronic media",
  s == 13 ~ "Paper media", s %in% c(3, 6) ~ "Fishery", TRUE ~ "Other")
chan_label <- function(lbl) {                          # source labels in Malawi, Uganda and Tanzania
  l <- tolower(lbl)
  case_when(grepl("fishery|fishing", l) ~ NA_character_, grepl("gov.*agric|naads|wealth creation|government", l) ~ "Government agent",
    grepl("private|input", l) ~ "Private extension", grepl("ngo", l) ~ "NGO", grepl("coop|farmers' assoc", l) ~ "Farmer association",
    grepl("field day|field school|village agric|extension course", l) ~ "Group extension events", grepl("lead farmer|large scale", l) ~ "Lead farmer",
    grepl("other farmer", l) ~ "Peer farmer", grepl("radio|electr|phone|sms|tv", l) ~ "Electronic media", grepl("paper", l) ~ "Paper media",
    TRUE ~ "Other")
}

# ---- printing ----------------------------------------------------------------
pp1 <- function(x) { v <- round(100 * x, 1); paste0(ifelse(v < 0, M, ""), formatC(abs(v), format = "f", digits = 1)) }
cis <- function(e, s) paste0(pp1(e), " (", pp1(e - 1.96 * s), " to ", pp1(e + 1.96 * s), ")")
n0 <- function(x) formatC(x, big.mark = ",", format = "d")
save_tab <- function(d, name) write_csv(d, file.path(tab_dir, paste0(name, ".csv")))

# ---- figures -----------------------------------------------------------------
mm2in <- 1 / 25.4
th <- theme_classic(base_size = 8) + theme(strip.background = element_blank(), legend.key.size = unit(3, "mm"),
  axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3), plot.tag = element_text(face = "bold", size = 10))
pal_sex <- c(Men = "#1f4e79", Women = "#c55a11")
