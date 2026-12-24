# Female gap by advice channel (S8, Fig. 6) and Nigeria's north-south and marriage-type contrasts (S13).
# Output: tables/channel_gaps.csv, nigeria_north_south.csv

source("code/R/00_setup.R")

L <- list(Nigeria = readRDS(file.path(proc, "members_nigeria.rds")), Malawi = readRDS(file.path(proc, "members_malawi.rds")),
          Uganda = readRDS(file.path(proc, "members_uganda.rds")), Tanzania = readRDS(file.path(proc, "members_tanzania.rds")))

# ---- adults stacked by channel, household-by-round-by-channel fixed effects ----
channel_gaps <- function(cty) {
  S <- bind_rows(lapply(names(L[[cty]]), function(k) {
    m <- filter(L[[cty]][[k]], !is.na(w), !is.na(age), age >= 15, !is.na(female))
    bind_rows(lapply(intersect(CH, names(m)), function(c) tibble(hhid = paste(k, m$hhid), ea = as.character(m$ea), w = m$w,
      female = as.numeric(m$female), ch = c, y = as.numeric(coalesce(as.logical(m[[c]]), FALSE)))))
  }))
  cs <- unique(S$ch)
  D <- as.data.frame(sapply(cs, function(c) as.numeric(S$ch == c)))[, -1, drop = FALSE]; colnames(D) <- paste0("d_", seq_len(ncol(D)))
  Fx <- as.data.frame(sapply(cs, function(c) S$female * (S$ch == c))); colnames(Fx) <- paste0("fem_", cs)
  est1(S$y, cbind(Fx, D), paste(S$hhid, S$ch), S$w, S$ea, "channel") %>% filter(grepl("^fem_", term)) %>%
    mutate(country = cty, channel = sub("^fem_", "", term), entries = sapply(channel, function(c) sum(S$y[S$ch == c])))
}
CG <- bind_rows(lapply(names(L), channel_gaps)) %>% filter(entries > 0) %>% select(-spec)
save_tab(CG, "channel_gaps")

# ---- Nigeria: north against south, pooled rounds ----------------------------
ng <- bind_rows(lapply(names(L$Nigeria), function(k) mutate(L$Nigeria[[k]], hhid = as.character(hhid), ea = as.character(ea)))) %>%
  filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel)) %>%
  mutate(y = as.numeric(any), north = as.numeric(zone %in% 1:3), hr = paste(wave, hhid), sr = paste(wave, state))   # zones 1-3: North Central, North East, North West
A <- abx(ng$age)
NS <- bind_rows(
  est1(ng$y, cbind(data.frame(fem = as.numeric(ng$female), fem_north = ng$female * ng$north), A), ng$hr, ng$w, ng$ea, "female gap, north interaction, household-by-round FE"),
  { p <- filter(ng, !is.na(poor)); est1(p$y, cbind(data.frame(poor = as.numeric(p$poor), poor_north = p$poor * p$north, female = as.numeric(p$female)), abx(p$age)),
      p$sr, p$w, p$ea, "poverty gap, north interaction, state-by-round FE") }) %>% filter(term %in% c("fem", "fem_north", "poor", "poor_north"))

# ---- Nigeria 2012/13: monogamous, senior and junior wives against the husband, by region ----
m12 <- filter(ng, wave == "2012") %>% group_by(hhid) %>%
  mutate(head_male = any(rel == 1 & !female), wife = female & rel == 2, rank = ifelse(wife, cumsum(wife), NA), nw = sum(wife)) %>% ungroup() %>% filter(head_male)
MT <- bind_rows(lapply(c(North = 1, South = 0), function(r) { d <- filter(m12, north == r)
  X <- with(d, data.frame(monogamous_wife = as.numeric(wife & nw == 1), senior_wife = as.numeric(wife & nw > 1 & rank == 1),
    junior_wife = as.numeric(wife & nw > 1 & rank > 1), other_female = as.numeric(female & !wife), other_male = as.numeric(!female & rel != 1)))
  est1(d$y, cbind(X, abx(d$age)), d$hhid, d$w, d$ea, ifelse(r == 1, "North, 2012/13", "South, 2012/13")) %>% filter(grepl("wife", term)) }))
save_tab(bind_rows(NS, MT), "nigeria_north_south")

# ---- Nigeria: female gap within households by geopolitical zone and round (Fig. 5a) ----
zones <- c(`1` = "North Central", `2` = "North East", `3` = "North West", `4` = "South East", `5` = "South South", `6` = "South West")
ZG <- bind_rows(lapply(split(ng, list(ng$wave, ng$zone), drop = TRUE), function(d)
  est1(d$y, cbind(data.frame(female = as.numeric(d$female)), abx(d$age)), d$hhid, d$w, d$ea, "female, HH FE") %>% filter(term == "female") %>%
    mutate(wave = d$wave[1], zone = zones[as.character(d$zone[1])])))
save_tab(ZG, "nigeria_zone_gaps")
