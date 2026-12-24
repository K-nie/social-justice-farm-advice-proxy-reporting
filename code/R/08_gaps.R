# Gaps in being reported as an advice recipient: within households (household FE) and between households (EA FE).
# Output: tables/gaps_within_household.csv (all member-level models), gaps_household_level.csv, variance_split.csv

source("code/R/00_setup.R")

L <- list(Nigeria = readRDS(file.path(proc, "members_nigeria.rds")), Malawi = readRDS(file.path(proc, "members_malawi.rds")),
          Uganda = readRDS(file.path(proc, "members_uganda.rds")), Tanzania = readRDS(file.path(proc, "members_tanzania.rds")))

prep <- function(m) {
  m <- m %>% mutate(hhid = as.character(hhid), ea = as.character(ea)) %>%
    filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel)) %>% mutate(y = as.numeric(any))
  # wives in roster order: the first is the senior wife, later ones junior wives
  m %>% group_by(hhid) %>% mutate(head_male = any(rel == 1 & !female), wife = female & rel == 2,
    wife_rank = ifelse(wife, cumsum(wife), NA), nwives = sum(wife)) %>% ungroup()
}

fit_member <- function(m, cty, k) {
  A <- abx(m$age); out <- list()
  add <- function(r) out[[length(out) + 1]] <<- r
  hm <- filter(m, head_male); Ah <- abx(hm$age)
  # all women against all men in the household (conventional measure)
  add(est1(m$y, cbind(data.frame(female = as.numeric(m$female)), A), m$hhid, m$w, m$ea, "female, HH FE"))
  # roles against the head
  add(est1(m$y, cbind(roles(m), A), m$hhid, m$w, m$ea, "roles, HH FE"))
  # relationship to a male head
  X <- with(hm, data.frame(senior_wife = as.numeric(wife & wife_rank == 1), junior_wife = as.numeric(wife & wife_rank > 1),
    son_15_24 = as.numeric(!female & rel == 3 & age < 25), son_25p = as.numeric(!female & rel == 3 & age >= 25),
    daughter_15_24 = as.numeric(female & rel == 3 & age < 25), daughter_25p = as.numeric(female & rel == 3 & age >= 25),
    other_female = as.numeric(female & !wife & rel != 3), other_male = as.numeric(!female & rel != 1 & rel != 3)))
  add(est1(hm$y, cbind(X, Ah), hm$hhid, hm$w, hm$ea, "relationship to male head, HH FE"))
  # head premium and the gender gap among members other than the head (reference: men other than the head)
  Hx <- data.frame(head = as.numeric(hm$rel == 1), female_nonhead = as.numeric(hm$female & hm$rel != 1))
  add(est1(hm$y, cbind(Hx, Ah), hm$hhid, hm$w, hm$ea, "head and gender among non-heads, HH FE"))
  if (mean(!is.na(hm$resp)) > 0.5) {            # rounds where the respondent is recorded for most households
    hr <- filter(hm, !is.na(resp)); Ar <- abx(hr$age)
    add(est1(hr$y, cbind(data.frame(head = as.numeric(hr$rel == 1), female_nonhead = as.numeric(hr$female & hr$rel != 1), respondent = as.numeric(hr$is_resp)), Ar),
             hr$hhid, hr$w, hr$ea, "plus respondent, HH FE"))
  }
  # plot management
  if (any(hm$manager)) {
    add(est1(hm$y, cbind(roles(hm), data.frame(manager = as.numeric(hm$manager), wife_x_manager = as.numeric(hm$wife & hm$manager)), Ah), hm$hhid, hm$w, hm$ea, "wife x plot manager, HH FE"))
  }
  # by who answered
  if (any(!is.na(m$resp_female))) for (g in c(FALSE, TRUE)) {
    d <- filter(m, !is.na(resp_female), resp_female == g)
    if (nrow(d) > 200) add(est1(d$y, cbind(roles(d), abx(d$age)), d$hhid, d$w, d$ea, paste0("roles, HH FE, ", ifelse(g, "woman", "man"), " answered")))
  }
  if (cty == "Nigeria" && any(!is.na(m$resp))) {
    third <- m %>% group_by(hhid) %>% filter(!any(is_resp & (rel == 1 | wife))) %>% ungroup() %>% filter(!is.na(resp))
    if (nrow(third) > 200) add(est1(third$y, cbind(roles(third), abx(third$age)), third$hhid, third$w, third$ea, "roles, HH FE, third person answered"))
  }
  # female heads against male heads in other households, and poverty, between households in the same EA
  hd <- filter(m, rel == 1)
  add(est1(hd$y, cbind(data.frame(female_head = as.numeric(hd$female)), abx(hd$age)), hd$ea, hd$w, hd$ea, "female vs male heads, EA FE"))
  mp <- filter(m, !is.na(poor))
  add(est1(mp$y, cbind(data.frame(poor = as.numeric(mp$poor), female = as.numeric(mp$female)), abx(mp$age)), mp$ea, mp$w, mp$ea, "poor, EA FE"))
  add(est1(mp$y, cbind(data.frame(female = as.numeric(mp$female), fpoor = as.numeric(mp$female & mp$poor)), abx(mp$age)), mp$hhid, mp$w, mp$ea, "female x poor, HH FE"))
  bind_rows(out) %>% filter(!grepl("^age", term)) %>%
    mutate(country = cty, wave = k, reach_w = 100 * wm(m$y[m$female], m$w[m$female]), reach_m = 100 * wm(m$y[!m$female], m$w[!m$female]))
}

G <- bind_rows(lapply(names(L), function(cty) bind_rows(lapply(names(L[[cty]]), function(k) fit_member(prep(L[[cty]][[k]]), cty, k)))))
save_tab(G, "gaps_within_household")

# household level: female-headed households against male-headed households, anyone reported
FH <- bind_rows(lapply(names(L), function(cty) bind_rows(lapply(names(L[[cty]]), function(k) {
  h <- prep(L[[cty]][[k]]) %>% group_by(hhid) %>% summarise(any = max(y), fhh = as.numeric(any(rel == 1 & female)), w = first(w), ea = first(ea), .groups = "drop")
  est1(h$any, data.frame(fhh = h$fhh), h$ea, h$w, h$ea, "female-headed household, EA FE") %>% mutate(country = cty, wave = k)
}))))
save_tab(FH, "gaps_household_level")

# variance in being reported, split into between-EA, between-household-within-EA and within-household parts
wv <- function(x, w) sum(w * (x - sum(w * x) / sum(w))^2) / sum(w)
VS <- bind_rows(lapply(names(L), function(cty) bind_rows(lapply(names(L[[cty]]), function(k) {
  m <- prep(L[[cty]][[k]]); tot <- wv(m$y, m$w)
  ea_m <- ave(m$y * m$w, m$ea, FUN = sum) / ave(m$w, m$ea, FUN = sum); hh_m <- ave(m$y * m$w, m$hhid, FUN = sum) / ave(m$w, m$hhid, FUN = sum)
  tibble(country = cty, wave = k, total_var = tot, between_EA = wv(ea_m, m$w) / tot, between_HH_within_EA = wv(hh_m - ea_m, m$w) / tot, within_HH = wv(m$y - hh_m, m$w) / tot)
}))))
save_tab(VS, "variance_split")
