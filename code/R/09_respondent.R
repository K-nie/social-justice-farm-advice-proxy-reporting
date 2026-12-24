# Respondent effects: households with a male head and a wife, across households, within households and in consecutive-round pairs.
# Output: tables/respondent_switch.csv (Table 2 and S14), respondent_switch_event.csv (Fig. 4), respondent_switch_checks.csv

source("code/R/00_setup.R")

H <- readRDS(file.path(proc, "household_records.rds"))
P <- readRDS(file.path(proc, "household_pairs.rds"))
P2 <- readRDS(file.path(proc, "malawi_pairs_labour.rds"))
rf <- function(d) data.frame(resp_female = as.numeric(d$resp_female))
tag <- function(r, cty, outcome, design) if (is.null(r)) data.frame(term = character()) else mutate(r, country = cty, outcome = outcome, design = design)

# ---- across and within households (Table 2, upper rows) ----------------------
levels_models <- function(cty) {
  d <- H %>% filter(country == cty, !is.na(resp_female), !is.na(D), !is.na(w)) %>% mutate(ear = paste(ea, wave))
  dl <- d %>% filter(!is.na(lin)) %>% group_by(lin) %>% filter(n_distinct(wave) >= 2) %>% ungroup()
  nsw <- dl %>% group_by(lin) %>% summarise(s = n_distinct(resp_female)) %>% summarise(sum(s == 2)) %>% pull()
  out <- bind_rows(
    tag(est1(d$D, rf(d), d$ear, d$w, d$ea, "x"), cty, "wife minus husband", "across households"),
    tag(est1(d$anyhh, rf(d), d$ear, d$w, d$ea, "x"), cty, "anyone reported", "across households"),
    tag(est1(dl$D, cbind(rf(dl), rd(dl)), dl$lin, dl$w, dl$ea, "x"), cty, "wife minus husband", "within households"),
    tag(est1(dl$anyhh, cbind(rf(dl), rd(dl)), dl$lin, dl$w, dl$ea, "x"), cty, "anyone reported", "within households"),
    tag(est1(dl$yw, cbind(rf(dl), rd(dl)), dl$lin, dl$w, dl$ea, "x"), cty, "wife reported", "within households"),
    tag(est1(dl$yh, cbind(rf(dl), rd(dl)), dl$lin, dl$w, dl$ea, "x"), cty, "husband reported", "within households"))
  if (cty == "Malawi") { du <- filter(dl, unsplit)
    out <- bind_rows(out, tag(est1(du$D, cbind(rf(du), rd(du)), du$lin, du$w, du$ea, "x"), cty, "wife minus husband", "within households, never split")) }
  out %>% filter(term == "resp_female") %>% mutate(n_hh_rounds = nrow(d), n_households = n_distinct(dl$lin), n_switchers = nsw)
}

# ---- consecutive-round changes by direction of the switch (Table 2, lower rows; S14) ----
pair_models <- function(d, cty, design, extra = NULL, ref = c("all", "same_start")) {
  ref <- match.arg(ref)
  d <- d %>% mutate(rp = paste(t0, t))
  if (ref == "same_start") {   # each switch against households whose respondent had the same sex in the first round
    a <- filter(d, trans %in% c("man to woman", "man both")); b <- filter(d, trans %in% c("woman to man", "woman both"))
    return(bind_rows(
      tag(est1(a$dD, data.frame(m2w = a$m2w), a$rp, a$w, a$ea, "x"), cty, "change in wife minus husband", design),
      tag(est1(b$dD, data.frame(w2m = b$w2m), b$rp, b$w, b$ea, "x"), cty, "change in wife minus husband", design)) %>% filter(term %in% c("m2w", "w2m")))
  }
  X <- function(z) { x <- data.frame(m2w = z$m2w, w2m = z$w2m); if (!is.null(extra)) x <- cbind(x, z[, extra, drop = FALSE]); x }
  bind_rows(lapply(c(dD = "change in wife minus husband", dyw = "change in wife reported", dyh = "change in husband reported", dany = "change in anyone reported"),
    function(o) NULL), lapply(names(c(dD = 1, dyw = 1, dyh = 1, dany = 1)), function(v) {
      o <- c(dD = "change in wife minus husband", dyw = "change in wife reported", dyh = "change in husband reported", dany = "change in anyone reported")[[v]]
      if (!v %in% names(d)) return(NULL)
      tag(est1(d[[v]], X(d), d$rp, d$w, d$ea, "x"), cty, o, design) })) %>% filter(term %in% c("m2w", "w2m", extra))
}
ctrl <- function(cty) if (cty == "Malawi") c("d_wmgr", "d_hmgr", "d_nad", "d_away") else c("d_wmgr", "d_hmgr", "d_nad")

res <- list()
for (cty in c("Nigeria", "Malawi", "Uganda")) {
  pc <- P %>% filter(country == cty, !is.na(w))
  pcc <- pc %>% filter(if_all(all_of(ctrl(cty)), ~ !is.na(.x)))
  res[[length(res) + 1]] <- levels_models(cty)
  res[[length(res) + 1]] <- pair_models(pc, cty, "change, no controls")
  res[[length(res) + 1]] <- pair_models(pcc, cty, "change, household controls", ctrl(cty))
  res[[length(res) + 1]] <- pair_models(pc, cty, "change, same first-round respondent sex", ref = "same_start")
}
# Malawi: farm labour controls and the wife's share of couple labour as an outcome
p2 <- P2 %>% filter(!is.na(w)) %>% mutate(d_wd = wd - wd_0, d_hd = hd - hd_0, d_ws = ws - ws_0, rp = paste(t0, t))
p2c <- p2 %>% filter(if_all(c("d_wmgr", "d_hmgr", "d_nad", "d_away", "d_wd", "d_hd"), ~ !is.na(.x)))
res[[length(res) + 1]] <- pair_models(p2c, "Malawi", "change, household and labour controls", c("d_wmgr", "d_hmgr", "d_nad", "d_away", "d_wd", "d_hd"))
pw <- filter(p2, !is.na(d_ws))
res[[length(res) + 1]] <- tag(est1(pw$d_ws, data.frame(m2w = pw$m2w, w2m = pw$w2m), pw$rp, pw$w, pw$ea, "x"), "Malawi", "change in wife share of couple farm labour", "change, no controls") %>% filter(term %in% c("m2w", "w2m"))

# ---- pooled and symmetric estimates (precision checks) ------------------------
pool <- P %>% filter(country %in% c("Nigeria", "Uganda"), !is.na(w)) %>% mutate(rp = paste(country, t0, t), ea = paste(country, ea))
res[[length(res) + 1]] <- pair_models(mutate(pool, t0 = paste(country, t0)), "Nigeria and Uganda", "change, no controls, pooled")
sym <- function(d, cty) { d <- d %>% mutate(rp = paste(country, t0, t), s = m2w - w2m)    # one coefficient: +1 for a switch to a woman, -1 for a switch to a man
  tag(est1(d$dD, data.frame(switch_to_woman = d$s), d$rp, d$w, paste(d$country, d$ea), "x"), cty, "change in wife minus husband", "change, symmetric") %>% filter(term == "switch_to_woman") }
for (cty in c("Nigeria", "Malawi", "Uganda")) res[[length(res) + 1]] <- sym(filter(P, country == cty, !is.na(w)), cty)
res[[length(res) + 1]] <- sym(filter(P, country %in% c("Nigeria", "Uganda"), !is.na(w)), "Nigeria and Uganda")

# ---- placebo: a switch in the next round should not predict the gap now -------
lead <- P %>% filter(!is.na(w)) %>% select(country, lin, t0, m2w_next = m2w, w2m_next = w2m) %>%
  inner_join(P %>% filter(!is.na(w)) %>% select(country, lin, t, t0p = t0, dD, w, ea), by = c("country", "lin", "t0" = "t"), relationship = "many-to-many")
for (cty in c("Nigeria", "Malawi", "Uganda")) {
  d <- filter(lead, country == cty); if (nrow(d) < 100) next
  r <- est1(d$dD, data.frame(m2w_next = d$m2w_next, w2m_next = d$w2m_next), paste(d$t0p, d$t0), d$w, d$ea, "x")
  res[[length(res) + 1]] <- tag(r, cty, "change in wife minus husband before the switch", "placebo, next-round switch") %>% filter(term %in% c("m2w_next", "w2m_next"))
}

# ---- balance: do households about to switch differ beforehand? ----------------
for (cty in c("Nigeria", "Malawi", "Uganda")) {
  d <- P %>% filter(country == cty, !is.na(w)) %>% mutate(sw = as.numeric(trans %in% c("man to woman", "woman to man")), rp = paste(t0, t))
  for (v in intersect(c("wife_mgr_0", "head_mgr_0", "nadult_0", "head_away_0", "D_0"), names(d))) {
    dd <- filter(d, !is.na(.data[[v]]))
    r <- est1(dd[[v]], data.frame(switch = dd$sw, rf0 = as.numeric(dd$resp_female_0)), dd$rp, dd$w, dd$ea, "x")
    res[[length(res) + 1]] <- tag(r, cty, paste("before-switch", sub("_0$", "", v)), "balance, switching vs other households") %>% filter(term == "switch")
  }
}
R <- bind_rows(res) %>% select(-spec)
save_tab(R, "respondent_switch")

# ---- mean wife-minus-husband difference before and after, by transition (Fig. 4) ----
EV <- bind_rows(lapply(c("Nigeria", "Malawi", "Uganda"), function(cty) {
  d <- P %>% filter(country == cty, !is.na(w))
  bind_rows(lapply(unique(d$trans), function(tr) { x <- filter(d, trans == tr)
    bind_rows(tibble(country = cty, trans = tr, when = "before", mean = mean_ci(x$D_0, x$w, x$ea)[1], se = mean_ci(x$D_0, x$w, x$ea)[2], n = nrow(x)),
              tibble(country = cty, trans = tr, when = "after", mean = mean_ci(x$D, x$w, x$ea)[1], se = mean_ci(x$D, x$w, x$ea)[2], n = nrow(x))) }))
}))
save_tab(EV, "respondent_switch_event")

# ---- Malawi enumerator fixed effects ------------------------------------------
mw <- file.path(root, "malawi/ihps"); idk <- c(`10` = "HHID", `13` = "y2_hhid", `16` = "y3_hhid", `19` = "y4_hhid")
EN <- bind_rows(lapply(names(idk), function(k) {
  a <- read_dta(file.path(mw, paste0("hh_mod_a_filt_", k, ".dta")))
  v <- names(a)[vapply(a, function(x) grepl("enumerator", paste(attr(x, "label"), collapse = " "), ignore.case = TRUE), TRUE)][1]
  transmute(a, wave = k, hhid = as.character(.data[[idk[[k]]]]), enum = as.character(.data[[v]]))
}))
dm <- H %>% filter(country == "Malawi", !is.na(resp_female), !is.na(w)) %>% left_join(EN, by = c("wave", "hhid")) %>% filter(!is.na(enum), enum != "")
pm <- P %>% filter(country == "Malawi", !is.na(w)) %>% left_join(EN, by = c("wave", "hhid")) %>% filter(!is.na(enum), enum != "")
ENF <- bind_rows(
  tag(est1(dm$D, rf(dm), paste(dm$enum, dm$wave), dm$w, dm$ea, "x"), "Malawi", "wife minus husband", "enumerator FE"),
  tag(est1(dm$anyhh, rf(dm), paste(dm$enum, dm$wave), dm$w, dm$ea, "x"), "Malawi", "anyone reported", "enumerator FE"),
  tag(est1(pm$dD, data.frame(m2w = pm$m2w, w2m = pm$w2m), paste(pm$enum, pm$t0, pm$t), pm$w, pm$ea, "x"), "Malawi", "change in wife minus husband", "change, later-round enumerator FE")) %>%
  filter(term %in% c("resp_female", "m2w", "w2m")) %>% select(-spec)
save_tab(ENF, "enumerator_fe_malawi")
