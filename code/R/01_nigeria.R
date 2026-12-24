# Nigeria General Household Survey-Panel, 2012/13, 2015/16, 2018/19 and 2023/24.
# Builds one record per adult member of a farm household with the advice sources they were listed for.
# Output: data_processed/members_nigeria.rds (list by round) and source entries for the list checks.

source("code/R/00_setup.R")

ng_dir <- c(`2012` = "nigeria/ghsp_w2", `2015` = "nigeria/ghsp_w3", `2018` = "nigeria/ghsp_w4", `2023` = "nigeria/ghsp_w5")
ng_file <- function(k, stem) {
  f <- list.files(file.path(root, ng_dir[[k]]), paste0("^", stem), recursive = TRUE, full.names = TRUE)
  if (!length(f)) stop("missing ", stem, " in ", k); f[1]
}
num <- function(x) as.numeric(x)
id_cols <- function(d, pat) names(d)[grepl(pat, names(d))]

# Long list of (household, member, source) from a recipient module; `keep` drops sources not used.
recipients <- function(d, cols, keep) {
  d %>% filter(keep) %>% transmute(hhid = num(hhid), src = num(source_cd), across(all_of(cols), num)) %>%
    pivot_longer(all_of(cols), names_to = "slot", values_to = "indiv") %>%
    mutate(slot = match(slot, cols)) %>% filter(!is.na(indiv), indiv > 0)
}

build_ng <- function(k) {
  pp <- read_dta(ng_file(k, "sect11l2_planting"))
  ph <- read_dta(ng_file(k, "secta5b_harvest"))
  pcols <- id_cols(pp, "^s11l2q2")
  hcols <- id_cols(ph, "^sa5b2?q2")
  hkeep <- if ("sa5bq1a" %in% names(ph)) num(ph$sa5bq1a) %in% 1 else if (k == "2023") num(ph$sa5bq1) %in% 1 else rep(TRUE, nrow(ph))
  rec <- bind_rows(mutate(recipients(pp, pcols, rep(TRUE, nrow(pp))), visit = "planting"),
                   mutate(recipients(ph, hcols, hkeep), visit = "harvest"))

  ros <- read_dta(ng_file(k, "sect1_planting")) %>% filter(!(num(s1q4) %in% 2)) %>%
    transmute(hhid = num(hhid), indiv = num(indiv), female = num(s1q2) == 2, rel = num(s1q3), age = num(s1q6))

  pl <- read_dta(ng_file(k, "sect11a1_planting"))
  mcols <- if (k == "2023") paste0("s11aq5", letters[1:4]) else id_cols(pl, "^s11aq6[a-d]$")
  mg <- pl %>% transmute(hhid = num(hhid), plotid = num(plotid), across(all_of(mcols), num)) %>%
    pivot_longer(all_of(mcols), values_to = "indiv") %>% filter(!is.na(indiv), indiv > 0) %>% distinct(hhid, plotid, indiv) %>%
    group_by(hhid, plotid) %>% mutate(nman = n()) %>% ungroup() %>%
    group_by(hhid, indiv) %>% summarise(nplots = n(), sole = any(nman == 1), .groups = "drop")
  farm <- unique(num(pl$hhid))

  hh <- read_dta(ng_file(k, "secta_planting")) %>% transmute(hhid = num(hhid), ea = num(ea), state = num(state), zone = num(zone), sector = num(sector),
    w = switch(k, `2018` = num(wt_wave4), `2023` = num(wt_wave5), NA_real_))
  if (k == "2012") {
    c1 <- read_dta(file.path(root, ng_dir[[k]], "cons_agg_wave2_visit1.dta")); c2 <- read_dta(file.path(root, ng_dir[[k]], "cons_agg_wave2_visit2.dta"))
    cons <- full_join(transmute(c1, hhid = num(hhid), t1 = num(totcons), wc = num(hhweight)), transmute(c2, hhid = num(hhid), t2 = num(totcons)), by = "hhid") %>%
      transmute(hhid, pc = rowMeans(cbind(t1, t2), na.rm = TRUE), wc)
  } else if (k == "2015") {
    c1 <- read_dta(ng_file(k, "cons_agg_wave3_visit1")); c2 <- read_dta(ng_file(k, "cons_agg_wave3_visit2"))
    cons <- full_join(transmute(c1, hhid = num(hhid), t1 = num(totcons), wc = num(hhweight)), transmute(c2, hhid = num(hhid), t2 = num(totcons)), by = "hhid") %>%
      transmute(hhid, pc = rowMeans(cbind(t1, t2), na.rm = TRUE), wc)
  } else {
    cons <- read_dta(file.path(root, ng_dir[[k]], "totcons_final.dta")) %>% transmute(hhid = num(hhid), pc = num(totcons_adj), wc = NA_real_)   # already per adult equivalent
  }
  hh <- left_join(hh, cons, by = "hhid") %>% mutate(w = coalesce(w, wc)) %>% select(-wc)

  # respondent: the member who answered most of the plot questions
  resp <- read_dta(ng_file(k, "sect11b1_planting")) %>% group_by(hhid = num(hhid)) %>% summarise(resp = mode1(num(s11b1q2)), .groups = "drop")

  rec <- mutate(rec, ch = chan_ng(src))
  wide <- rec %>% filter(ch %in% CH) %>% distinct(hhid, indiv, ch) %>% mutate(v = TRUE) %>%
    pivot_wider(names_from = ch, values_from = v, values_fill = FALSE)
  plant <- rec %>% filter(ch != "Fishery", visit == "planting") %>% distinct(hhid, indiv) %>% mutate(any_plant = TRUE)

  m <- ros %>% filter(hhid %in% farm, !is.na(age), age >= 15) %>%
    left_join(mg, by = c("hhid", "indiv")) %>% left_join(wide, by = c("hhid", "indiv")) %>% left_join(plant, by = c("hhid", "indiv")) %>%
    left_join(hh, by = "hhid") %>% left_join(resp, by = "hhid") %>%
    mutate(across(any_of(CH), ~ .x %in% TRUE), manager = !is.na(nplots), nplots = coalesce(nplots, 0L), sole = sole %in% TRUE,
           joint = manager & !sole, any_plant = any_plant %in% TRUE, wave = k)
  for (c in setdiff(CH, names(m))) m[[c]] <- FALSE
  oth <- rec %>% filter(ch == "Other") %>% distinct(hhid, indiv) %>% mutate(oth = TRUE)
  m <- left_join(m, oth, by = c("hhid", "indiv")) %>% mutate(oth = oth %in% TRUE)
  m$any <- rowSums(m[CH]) > 0 | m$oth   # any source except fishery
  hw <- distinct(m, hhid, pc, w) %>% filter(!is.na(pc), !is.na(w))
  m$poor <- m$pc <= wq(hw$pc, hw$w, 0.4)
  zs <- hw %>% left_join(distinct(m, hhid, zone, sector), by = "hhid") %>% group_by(zone, sector) %>% mutate(poor_zs = pc <= wq(pc, w, 0.4)) %>% ungroup()
  m <- left_join(m, select(zs, hhid, poor_zs), by = "hhid")
  heads <- m %>% filter(rel == 1) %>% distinct(hhid, fhead = female)
  m <- left_join(m, heads, by = "hhid") %>%
    mutate(resp_female = female[match(paste(hhid, resp), paste(hhid, indiv))], resp_head = resp == hhid_head(hhid, m),
           is_resp = !is.na(resp) & indiv == resp)
  list(m = m, rec = mutate(rec, wave = k), cols = list(planting = pcols, harvest = hcols))
}
hhid_head <- function(h, m) { hd <- m %>% filter(rel == 1) %>% distinct(hhid, indiv); hd$indiv[match(h, hd$hhid)] }

NGb <- lapply(names(ng_dir), build_ng); names(NGb) <- names(ng_dir)
saveRDS(lapply(NGb, `[[`, "m"), file.path(proc, "members_nigeria.rds"))
saveRDS(lapply(NGb, `[[`, "rec"), file.path(proc, "entries_nigeria.rds"))
