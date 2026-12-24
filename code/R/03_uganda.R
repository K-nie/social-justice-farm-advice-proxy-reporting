# Uganda National Panel Survey, 2010/11, 2011/12, 2013/14 and 2018/19.
# One record per adult member of a farm household, with the extension sources (AGSEC9) they were listed for.
# Output: data_processed/members_uganda.rds and entries_uganda.rds

source("code/R/00_setup.R")

ug_file <- function(k, stem) {
  f <- list.files(file.path(root, paste0("uganda/unps_", k)), paste0("^", stem, "\\.dta$"), recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (!length(f)) stop("missing ", stem, " in ", k); f[1]
}
num <- function(x) as.numeric(x)
digits <- function(x) as.character(suppressWarnings(as.numeric(gsub("[^0-9]", "", as.character(x)))))   # 2013/14 IDs carry letters and dashes
ug_id <- function(k, x) if (k == "2013") digits(x) else as.character(x)
src_label <- function(v) { l <- attr(v, "labels"); if (is.null(l)) as.character(v) else names(l)[match(num(v), l)] }

# farm households: those holding at least one parcel (AGSEC2A or AGSEC2B)
parcel_hh <- function(k, hv) unique(unlist(lapply(c("AGSEC2A", "AGSEC2B"), function(s) ug_id(k, read_dta(ug_file(k, s))[[hv]]))))

build_ug <- function(k) {
  g1 <- read_dta(ug_file(k, "GSEC1"))
  hv <- if (k == "2010" || k == "2011") "HHID" else "hhid"
  hh <- g1 %>% transmute(hhid = ug_id(k, .data[[hv]]), region = as.character(num(region)), urban = num(urban),
    w = num(switch(k, `2010` = wgt10, `2011` = mult, `2013` = wgt_X, `2018` = wgt)),
    ea = switch(k, `2010` = as.character(comm), `2011` = as.character(comm), `2013` = as.character(num(ea)),
                `2018` = paste(num(district_code), num(subcounty_code), num(parish_code), sep = "_")))

  pv <- if (k == "2011") read_dta(ug_file(k, "UNPS 2011-12 Consumption Aggregate")) else read_dta(ug_file(k, paste0("pov", k, "_", substr(as.numeric(k) + 1, 3, 4))))
  pid <- intersect(c("hh", "HHID", "hhid"), names(pv))[1]
  pv <- pv %>% transmute(hhid = ug_id(k, .data[[pid]]), welfare = num(welfare))

  g2 <- read_dta(ug_file(k, "GSEC2"))
  # member IDs as used in the recipient lists: line number (2010/11), person ID (2011/12, 2013/14, 2018/19)
  indiv <- switch(k, `2010` = num(g2$h2q1), `2011` = num(g2$PID), `2013` = num(digits(g2$pid)), `2018` = num(g2$pid))
  female <- if (k == "2010") num(g2$h2q3) == 0 else num(g2$h2q3) == 2          # 2010/11 codes sex as 1 male, 0 female
  ros <- tibble(hhid = ug_id(k, g2[[hv]]), indiv = indiv, female = female, rel = num(g2$h2q4), age = num(g2$h2q8)) %>% distinct(hhid, indiv, .keep_all = TRUE)

  # extension sources and the members listed for each
  if (k == "2018") {
    a9 <- read_dta(ug_file(k, "AGSEC9A"))
    ent <- a9 %>% transmute(hhid = as.character(hhid), src = src_label(source_ID), across(c(h9q04a, h9q04b, h9q04c), num))
    idc <- c("h9q04a", "h9q04b", "h9q04c")
  } else {
    a9 <- read_dta(ug_file(k, "AGSEC9"))
    ent <- a9 %>% filter(num(a9q3) %in% 1) %>% transmute(hhid = ug_id(k, .data[[hv]]), src = src_label(a9q2), across(c(a9q4a, a9q4b, a9q4c, a9q4d), num))
    idc <- c("a9q4a", "a9q4b", "a9q4c", "a9q4d")
  }
  ent <- ent %>% mutate(entry = row_number(), ch = chan_label(src)) %>% pivot_longer(all_of(idc), names_to = "slot", values_to = "indiv") %>%
    mutate(slot = match(slot, idc)) %>% filter(!is.na(indiv), indiv > 0, !is.na(ch))

  # plot managers and the plot respondent
  if (k == "2010") {
    pa <- read_dta(ug_file(k, "AGSEC2A")); pb <- read_dta(ug_file(k, "AGSEC2B"))
    mgl <- bind_rows(transmute(pa, hhid = as.character(HHID), plot = paste("A", prcid), a = num(a2aq28a), b = num(a2aq28b)),
                     transmute(pb, hhid = as.character(HHID), plot = paste("B", prcid), a = num(a2bq26a), b = num(a2bq26b)))
    farm <- parcel_hh(k, hv)
    mgl <- mgl[0, ]                                                         # 2010/11 records who controls output, not plot managers
    resp <- tibble(hhid = character(), resp = numeric())
  } else if (k == "2018") {
    pa <- read_dta(ug_file(k, "AGSEC3A")); pb <- read_dta(ug_file(k, "AGSEC3B"))
    col <- function(d, v) if (v %in% names(d)) num(d[[v]]) else NA_real_
    mgl <- transmute(pa, hhid = as.character(hhid), plot = paste(parcelID, pltid), a = col(pa, "s3aq03_3"))   # first season, primary decision-maker
    farm <- parcel_hh(k, hv)
    resp <- tibble(hhid = character(), resp = numeric())                 # the 2018/19 release does not identify the plot respondent consistently
  } else {
    pa <- read_dta(ug_file(k, "AGSEC3A")); pb <- read_dta(ug_file(k, "AGSEC3B"))
    pl <- function(d, s) transmute(d, hhid = ug_id(k, .data[[hv]]), plot = paste(s, parcelID, plotID),
      r = num(.data[[paste0("a3", tolower(s), "q3_1")]]), a = num(.data[[paste0("a3", tolower(s), "q3_3")]]),
      b = num(.data[[paste0("a3", tolower(s), "q3_4a")]]), c = num(.data[[paste0("a3", tolower(s), "q3_4b")]]))
    pp <- pl(pa, "A")                                                         # first season plots
    mgl <- select(pp, -r); farm <- parcel_hh(k, hv)
    resp <- pp %>% group_by(hhid) %>% summarise(resp = mode1(r), .groups = "drop")
  }
  mg <- mgl %>% pivot_longer(-c(hhid, plot), values_to = "indiv") %>% filter(!is.na(indiv), indiv > 0) %>% distinct(hhid, plot, indiv) %>%
    group_by(hhid, plot) %>% mutate(nman = n()) %>% ungroup() %>% group_by(hhid, indiv) %>% summarise(nplots = n(), sole = any(nman == 1), .groups = "drop")

  wide <- ent %>% distinct(hhid, indiv, ch) %>% mutate(v = TRUE) %>% pivot_wider(names_from = ch, values_from = v, values_fill = FALSE)
  m <- ros %>% filter(hhid %in% farm, !is.na(age), age >= 15) %>% left_join(hh, by = "hhid") %>% left_join(pv, by = "hhid") %>%
    left_join(mg, by = c("hhid", "indiv")) %>% left_join(wide, by = c("hhid", "indiv")) %>% left_join(resp, by = "hhid")
  chs <- setdiff(intersect(names(wide), c(CH, "Other")), c("hhid", "indiv"))
  m <- m %>% mutate(across(all_of(chs), ~ .x %in% TRUE), manager = !is.na(nplots), nplots = coalesce(nplots, 0L), sole = sole %in% TRUE,
                    joint = manager & !sole, wave = k, is_resp = !is.na(resp) & indiv == resp)
  m$any <- rowSums(m[chs]) > 0
  hw <- inner_join(pv, select(hh, hhid, w), by = "hhid") %>% filter(!is.na(welfare), !is.na(w))   # poorest 40% of all households
  m$poor <- ifelse(is.na(m$welfare), NA, m$welfare <= wq(hw$welfare, hw$w, 0.4))
  head_id <- m %>% filter(rel == 1) %>% distinct(hhid, hid = indiv)
  m <- m %>% left_join(head_id, by = "hhid") %>% mutate(resp_female = female[match(paste(hhid, resp), paste(hhid, indiv))], resp_head = resp == hid) %>% select(-hid)
  list(m = m, entries = mutate(ent, wave = k))
}

UGb <- lapply(c("2010", "2011", "2013", "2018"), build_ug); names(UGb) <- c("2010", "2011", "2013", "2018")
saveRDS(lapply(UGb, `[[`, "m"), file.path(proc, "members_uganda.rds"))
saveRDS(lapply(UGb, `[[`, "entries"), file.path(proc, "entries_uganda.rds"))
