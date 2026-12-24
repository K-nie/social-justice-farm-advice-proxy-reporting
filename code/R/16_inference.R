# Inference checks: sharpened q-values and minimum detectable effects by test family (S7),
# conditional logit with household strata (S16) and balanced panels (S17).
# Output: tables/test_families_qvalues.csv, clogit_wife_vs_head.csv, balanced_panels.csv

source("code/R/00_setup.R")
library(survival)

# ---- test families ------------------------------------------------------------
G <- read_csv(file.path(tab_dir, "gaps_within_household.csv"), show_col_types = FALSE, col_types = cols(wave = "c"))
RI <- read_csv(file.path(tab_dir, "rainfall_interactions.csv"), show_col_types = FALSE)
fam <- bind_rows(
  G %>% filter(spec == "roles, HH FE", term == "wife") %>% mutate(family = "wife gap"),
  G %>% filter(spec == "head and gender among non-heads, HH FE", term == "female_nonhead") %>% mutate(family = "gender gap among non-heads"),
  G %>% filter(spec == "plus respondent, HH FE", term == "respondent") %>% mutate(family = "respondent effect"),
  G %>% filter(grepl("^roles, HH FE, (man|woman) answered$", spec), term == "wife") %>% mutate(family = "wife gap by respondent"),
  G %>% filter(spec == "female x poor, HH FE", term == "fpoor") %>% mutate(family = "poor women"),
  G %>% filter(spec == "poor, EA FE", term == "poor", country != "Tanzania") %>% mutate(family = "poverty gap"),
  RI %>% filter(term %in% c("female_dry", "poor_dry")) %>% mutate(family = "rainfall", wave = "pooled")) %>%
  mutate(wave = as.character(wave), p = 2 * pnorm(-abs(est / se)), mde_pp = 100 * 2.8 * se) %>%
  group_by(family) %>% mutate(q = bky(p)) %>% ungroup() %>% select(family, country, wave, spec, term, est, se, p, q, mde_pp, n)
save_tab(fam, "test_families_qvalues")

# ---- conditional logit: wife against husband within households ---------------
L <- list(Nigeria = readRDS(file.path(proc, "members_nigeria.rds")), Malawi = readRDS(file.path(proc, "members_malawi.rds")),
          Uganda = readRDS(file.path(proc, "members_uganda.rds")), Tanzania = readRDS(file.path(proc, "members_tanzania.rds")))
CL <- bind_rows(lapply(names(L), function(cty) bind_rows(lapply(names(L[[cty]]), function(k) {
  m <- L[[cty]][[k]] %>% mutate(hhid = as.character(hhid), ea = as.character(ea)) %>% filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel)) %>% mutate(y = as.numeric(any))
  inf <- m %>% group_by(hhid) %>% summarise(i = any(y == 1) & any(y == 0), .groups = "drop")
  d <- filter(m, hhid %in% inf$hhid[inf$i])
  X <- as.matrix(cbind(roles(d), abx(d$age))); y <- d$y; hh <- d$hhid; ea <- d$ea
  f <- clogit(y ~ X + strata(hh), cluster = ea, method = "efron")
  b <- coef(f)[1]; s <- sqrt(vcov(f)[1, 1])
  tibble(country = cty, wave = k, or = exp(b), lo = exp(b - 1.96 * s), hi = exp(b + 1.96 * s), informative = sum(inf$i), share_informative = mean(inf$i))
}))))
save_tab(CL, "clogit_wife_vs_head")

# ---- balanced panels ------------------------------------------------------------
wife_gap <- function(m, wt, tag) est1(as.numeric(m$any), cbind(roles(m), abx(m$age)), m$hhid, wt, m$ea, tag) %>% filter(term == "wife")
adults <- function(m) m %>% mutate(hhid = as.character(hhid), ea = as.character(ea)) %>% filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel))
BP <- list()
for (pr in list(c("2012", "2015"), c("2018", "2023"))) {
  a <- adults(L$Nigeria[[pr[1]]]); b <- adults(L$Nigeria[[pr[2]]]); keep <- intersect(a$hhid, b$hhid)
  base <- a %>% group_by(hhid) %>% summarise(size = n(), fhead = any(rel == 1 & female), poor = first(poor), .groups = "drop") %>% mutate(stay = hhid %in% keep)
  g <- glm(stay ~ size + fhead + poor, family = binomial, data = base); base$ipw <- 1 / predict(g, newdata = base, type = "response")
  for (k in pr) { m <- filter(adults(L$Nigeria[[k]]), hhid %in% keep); ipw <- base$ipw[match(m$hhid, base$hhid)]
    BP[[length(BP) + 1]] <- bind_rows(wife_gap(m, m$w, "balanced panel"), wife_gap(m, m$w * coalesce(ipw, 1), "balanced panel, attrition weights")) %>%
      mutate(country = "Nigeria", wave = k, households = n_distinct(m$hhid)) }
}
lin <- readRDS(file.path(proc, "malawi_lineage.rds"))
all4 <- filter(lin, nwaves == 4, unsplit)
for (k in names(L$Malawi)) { m <- filter(adults(L$Malawi[[k]]), hhid %in% all4$hhid[all4$wave == k])
  BP[[length(BP) + 1]] <- wife_gap(m, m$w, "balanced panel, households in all rounds, never split") %>% mutate(country = "Malawi", wave = k, households = n_distinct(m$hhid)) }
save_tab(bind_rows(BP), "balanced_panels")
