# Tanzania National Panel Survey, sex-disaggregated extended panel, 2019/20.
# One record per adult member of a farm household, with the advice sources (AG_SEC_12A) they were listed for.
# EAs use the full current location code (region, district, ward, EA).
# Output: data_processed/members_tanzania.rds

source("code/R/00_setup.R")

tzd <- file.path(root, "tanzania/nps_sdd_2019/TZA_2019_NPD-SDD_v06_M_STATA12")
tz_read <- function(f) read_dta(file.path(tzd, f))
num <- function(x) as.numeric(x)
src_label <- function(v) { l <- attr(v, "labels"); names(l)[match(num(v), l)] }

a <- tz_read("HH_SEC_A.dta")
hh <- a %>% transmute(hhid = sdd_hhid, w = num(sdd_weights), region = as.character(num(hh_a01_1)), urban = num(sdd_rural),
  ea = sprintf("%02d-%d-%03d-%03d", num(hh_a01_1), num(hh_a02_1), num(hh_a03_1), num(hh_a04_1)))
cons <- tz_read("consumptionsdd.dta") %>% transmute(hhid = sdd_hhid, welfare = num(expmR) / num(adulteq))
ros <- tz_read("HH_SEC_B.dta") %>% transmute(hhid = sdd_hhid, indiv = num(sdd_indid), female = num(hh_b02) == 2, rel = num(hh_b05), age = num(hh_b04))

# advice sources and the members listed for each
ent <- tz_read("AG_SEC_12A.dta") %>% filter(num(ag12a_02) %in% 1) %>%
  transmute(hhid = sdd_hhid, src = src_label(sourceid), across(c(ag12a_03_1, ag12a_03_2, ag12a_03_3, ag12a_03_4), num)) %>%
  mutate(entry = row_number(), ch = case_when(grepl("GOVERNMENT", src) ~ "Government agent", grepl("NGO", src) ~ "NGO",
    grepl("COOPERATIVE", src) ~ "Farmer association", grepl("LARGE SCALE", src) ~ "Lead farmer", TRUE ~ "Other")) %>%
  pivot_longer(starts_with("ag12a_03"), names_to = "slot", values_to = "indiv") %>% mutate(slot = as.numeric(sub(".*_", "", slot))) %>%
  filter(!is.na(indiv), indiv > 0)

# plot managers: members who made the input decisions on a long-rainy-season plot
p3 <- tz_read("AG_SEC_3A.dta")
mg <- p3 %>% transmute(hhid = sdd_hhid, plot = plotnum, a = num(ag3a_09b_1), b = num(ag3a_09b_2), c = num(ag3a_09b_3)) %>%
  pivot_longer(c(a, b, c), values_to = "indiv") %>% filter(!is.na(indiv), indiv > 0) %>% distinct(hhid, plot, indiv) %>%
  group_by(hhid, plot) %>% mutate(nman = n()) %>% ungroup() %>% group_by(hhid, indiv) %>% summarise(nplots = n(), sole = any(nman == 1), .groups = "drop")
farm <- unique(p3$sdd_hhid)

wide <- ent %>% distinct(hhid, indiv, ch) %>% mutate(v = TRUE) %>% pivot_wider(names_from = ch, values_from = v, values_fill = FALSE)
chs <- setdiff(names(wide), c("hhid", "indiv"))
m <- ros %>% filter(hhid %in% farm, !is.na(age), age >= 15) %>% left_join(hh, by = "hhid") %>% left_join(cons, by = "hhid") %>%
  left_join(mg, by = c("hhid", "indiv")) %>% left_join(wide, by = c("hhid", "indiv")) %>%
  mutate(across(all_of(chs), ~ .x %in% TRUE), manager = !is.na(nplots), nplots = coalesce(nplots, 0L), sole = sole %in% TRUE,
         joint = manager & !sole, wave = "2019", resp = NA_real_, resp_female = NA, resp_head = NA, is_resp = FALSE)
m$any <- rowSums(m[chs]) > 0
hw <- inner_join(cons, select(hh, hhid, w), by = "hhid") %>% filter(!is.na(welfare), !is.na(w))
m$poor <- m$welfare <= wq(hw$welfare, hw$w, 0.4)

saveRDS(list(`2019` = m), file.path(proc, "members_tanzania.rds"))
saveRDS(list(`2019` = mutate(ent, wave = "2019")), file.path(proc, "entries_tanzania.rds"))
