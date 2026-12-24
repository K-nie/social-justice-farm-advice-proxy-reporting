# Household-round records for households with a male head and a wife, panel links and consecutive-round pairs.
# D = wife minus husband in being reported (wives averaged where there are several); anyhh = anyone in the household reported.
# Output: data_processed/household_records.rds, household_pairs.rds, malawi_pairs_labour.rds

source("code/R/00_setup.R")

NG <- readRDS(file.path(proc, "members_nigeria.rds")); MW <- readRDS(file.path(proc, "members_malawi.rds"))
UG <- readRDS(file.path(proc, "members_uganda.rds"))
LABm <- readRDS(file.path(proc, "labour_malawi.rds"))
mw <- file.path(root, "malawi/ihps"); idk <- c(`10` = "HHID", `13` = "y2_hhid", `16` = "y3_hhid", `19` = "y4_hhid")

hh_record <- function(m, cty, k) {
  m %>% filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel)) %>%
    mutate(y = as.numeric(any), mg = coalesce(as.logical(manager), FALSE)) %>%
    group_by(hhid) %>%
    summarise(head_m = any(rel == 1 & !female), yh = mean(y[rel == 1]), yw = mean(y[rel == 2 & female]), nw = sum(rel == 2 & female),
              resp_female = first(resp_female), w = first(w), ea = first(ea), anyhh = max(y), nadult = n(),
              wife_mgr = as.numeric(any(mg[rel == 2 & female])), head_mgr = as.numeric(any(mg[rel == 1])), .groups = "drop") %>%
    filter(head_m, nw >= 1) %>% mutate(D = yw - yh, country = cty, wave = k, ea = as.character(ea))
}

# Malawi: households descend from a 2010 baseline household (case_id); a lineage is "unsplit" if it is one household in every round
mwlin <- bind_rows(lapply(names(idk), function(k) read_dta(file.path(mw, paste0("hh_mod_a_filt_", k, ".dta"))) %>%
  transmute(wave = k, hhid = as.character(.data[[idk[[k]]]]), lin = as.character(case_id)))) %>%
  group_by(wave, lin) %>% mutate(nsplit = n()) %>% ungroup() %>%
  group_by(lin) %>% mutate(unsplit = all(nsplit == 1), nwaves = n_distinct(wave)) %>% ungroup()
saveRDS(mwlin, file.path(proc, "malawi_lineage.rds"))
# Uganda: 2010/11 and 2011/12 share household IDs; 2013/14 links through HHID_old; 2018/19 has no usable link
ug_g1 <- function(k) read_dta(list.files(file.path(root, paste0("uganda/unps_", k)), "^GSEC1\\.dta$", recursive = TRUE, full.names = TRUE)[1])
uglin <- bind_rows(
  transmute(ug_g1("2010"), wave = "2010", hhid = as.character(HHID), lin = as.character(HHID)),
  transmute(ug_g1("2011"), wave = "2011", hhid = as.character(HHID), lin = as.character(HHID)),
  transmute(ug_g1("2013"), wave = "2013", hhid = as.character(suppressWarnings(as.numeric(gsub("[^0-9]", "", hhid)))),
            lin = ifelse(is.na(HHID_old) | as.character(HHID_old) == "", NA, as.character(HHID_old))))

link <- function(h, cty, k) {
  if (cty == "Malawi") left_join(h, filter(mwlin, wave == k) %>% select(hhid, lin, unsplit), by = "hhid")
  else if (cty == "Uganda") left_join(h, filter(uglin, wave == k) %>% select(hhid, lin), by = "hhid") %>% mutate(unsplit = TRUE)
  else mutate(h, lin = as.character(hhid), unsplit = TRUE)
}

# head away from the household for six months or more in the past year (Malawi only)
head_away <- function(k) {
  b <- read_dta(file.path(mw, paste0("hh_mod_b_", k, ".dta"))); idv <- intersect(c("id_code", "hh_b01"), names(b))[1]
  b %>% filter(as.numeric(hh_b04) == 1) %>% transmute(hhid = as.character(.data[[idk[[k]]]]), head_away = as.numeric(as.numeric(hh_b07) >= 6)) %>%
    distinct(hhid, .keep_all = TRUE)
}

order_of <- list(Nigeria = c("2012", "2015", "2018", "2023"), Malawi = c("10", "13", "16", "19"), Uganda = c("2010", "2011", "2013", "2018"))
H <- bind_rows(
  bind_rows(lapply(names(NG), function(k) link(hh_record(mutate(NG[[k]], hhid = as.character(hhid)), "Nigeria", k), "Nigeria", k))),
  bind_rows(lapply(names(MW), function(k) link(hh_record(MW[[k]], "Malawi", k), "Malawi", k) %>% left_join(head_away(k), by = "hhid"))),
  bind_rows(lapply(names(UG), function(k) link(hh_record(UG[[k]], "Uganda", k), "Uganda", k)))) %>%
  mutate(t = mapply(function(c, k) match(k, order_of[[c]]), country, wave))
saveRDS(H, file.path(proc, "household_records.rds"))

# Malawi: each later-round household names its parent household in the previous round
mw_parent <- bind_rows(lapply(c("13", "16", "19"), function(k) {
  pv <- c(`13` = "HHID", `16` = "y2_hhid", `19` = "y3_hhid")[[k]]
  read_dta(file.path(mw, paste0("hh_mod_a_filt_", k, ".dta"))) %>% transmute(wave = k, hhid = as.character(.data[[idk[[k]]]]), parent = as.character(.data[[pv]]))
}))

# consecutive-round pairs within a lineage (Malawi: household and its parent), by respondent transition
cols <- c("D", "yw", "yh", "anyhh", "resp_female", "wife_mgr", "head_mgr", "nadult", "head_away", "t")
prev <- H %>% filter(!is.na(lin)) %>% select(country, lin, all_of(cols)) %>% rename_with(~ paste0(.x, "_0"), all_of(cols)) %>% rename(t0 = t_0)
prev_mw <- H %>% filter(country == "Malawi") %>% select(hhid, wave, all_of(cols)) %>% rename_with(~ paste0(.x, "_0"), all_of(cols)) %>% rename(t0 = t_0, phh = hhid, pwave = wave)
P_mw <- H %>% filter(country == "Malawi", !is.na(resp_female), !is.na(w)) %>% inner_join(mw_parent, by = c("wave", "hhid")) %>%
  mutate(pwave = c(`13` = "10", `16` = "13", `19` = "16")[wave]) %>% inner_join(prev_mw, by = c("parent" = "phh", "pwave"))
P <- H %>% filter(country != "Malawi", !is.na(lin), !is.na(resp_female), !is.na(w)) %>% mutate(tprev = t - 1) %>%
  inner_join(prev, by = c("country", "lin", "tprev" = "t0"), relationship = "many-to-many") %>% rename(t0 = tprev) %>% bind_rows(P_mw) %>%
  filter(!is.na(resp_female_0)) %>%
  mutate(trans = case_when(!resp_female_0 & !resp_female ~ "man both", resp_female_0 & resp_female ~ "woman both",
                           !resp_female_0 & resp_female ~ "man to woman", TRUE ~ "woman to man"),
         dD = D - D_0, dyw = yw - yw_0, dyh = yh - yh_0, dany = anyhh - anyhh_0,
         d_wmgr = wife_mgr - wife_mgr_0, d_hmgr = head_mgr - head_mgr_0, d_nad = nadult - nadult_0, d_away = head_away - head_away_0,
         m2w = as.numeric(trans == "man to woman"), w2m = as.numeric(trans == "woman to man"))
saveRDS(P, file.path(proc, "household_pairs.rds"))

# Malawi: wife and head farm labour days and the wife's share of the couple's labour
lab_hh <- bind_rows(lapply(names(MW), function(k) {
  m <- MW[[k]]; L <- filter(LABm, wave == k)
  wd <- m %>% filter(rel == 2, female) %>% distinct(hhid, indiv) %>% left_join(L, by = c("hhid", "indiv")) %>% group_by(hhid) %>% summarise(wd = sum(coalesce(days, 0)))
  hd <- m %>% filter(rel == 1) %>% distinct(hhid, indiv) %>% left_join(L, by = c("hhid", "indiv")) %>% group_by(hhid) %>% summarise(hd = sum(coalesce(days, 0)))
  full_join(wd, hd, by = "hhid") %>% mutate(wave = k, ws = ifelse(coalesce(wd, 0) + coalesce(hd, 0) > 0, coalesce(wd, 0) / (coalesce(wd, 0) + coalesce(hd, 0)), NA))
}))
P2 <- P %>% filter(country == "Malawi") %>% left_join(lab_hh, by = c("hhid", "wave")) %>%
  left_join(rename(lab_hh, wd_0 = wd, ws_0 = ws, hd_0 = hd), by = c("parent" = "hhid", "pwave" = "wave"))
saveRDS(P2, file.path(proc, "malawi_pairs_labour.rds"))
