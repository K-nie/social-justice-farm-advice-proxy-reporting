# Ghana Socioeconomic Panel Survey, wave 3 (2017/18): household contact with extension organisations by the sex of
# the member who answered section 10D. Output: tables/ghana_respondent_household_contact.csv (Table S20)

source("code/R/00_setup.R")

gh <- file.path(root, "ghana/gsps/Data")
num <- function(x) as.numeric(x)

# section 10D: one row per household and organisation, answered by one member (interviewedid)
di3 <- read_dta(file.path(gh, "Wave 3/10di_binteractionsquestions.dta"))
contact <- di3 %>% mutate(org = as.character(as_factor(organization)), yes = num(contactlastyear) == 1) %>%
  group_by(FPrimary) %>%
  summarise(resp = first(na.omit(interviewedid)), any = as.numeric(any(yes, na.rm = TRUE)),
            gov = as.numeric(any(yes & grepl("Government", org), na.rm = TRUE)), .groups = "drop")

ro3 <- read_dta(file.path(gh, "Wave 3/01b2_roster.dta"))
fcode <- attr(ro3$gender, "labels")[grepl("Female", names(attr(ro3$gender, "labels")))]
ros <- ro3 %>% transmute(FPrimary, index, fem = zap_labels(gender) == fcode, rel = as.character(as_factor(relationship)), age = num(ageyears))
# head's age and schooling, and farm size in acres (plots measured in acres; others flagged)
ed <- read_dta(file.path(gh, "Wave 3/01gi_generaleducation.dta")) %>%
  transmute(FPrimary, index, school = num(attended) == 1, grade = as.character(as_factor(highestgrade)))
jss <- c("JSS3", "M4", paste0("SSS", 1:4), paste0("S", 1:5), "L6", "U6")
upper <- c(jss, levels(as_factor(read_dta(file.path(gh, "Wave 3/01gi_generaleducation.dta"))$highestgrade))[-(1:which(levels(as_factor(read_dta(file.path(gh, "Wave 3/01gi_generaleducation.dta"))$highestgrade)) == "U6"))])
head_x <- ro3 %>% transmute(FPrimary, index, rel = as.character(as_factor(relationship)), age = num(ageyears)) %>% filter(rel == "Head") %>%
  left_join(ed, by = c("FPrimary", "index")) %>% distinct(FPrimary, .keep_all = TRUE) %>%
  transmute(FPrimary, head_age = age, head_school = as.numeric(school %in% TRUE), head_jss = as.numeric(grade %in% upper))
acres <- read_dta(file.path(gh, "Wave 3/04h_agsection.dta")) %>% group_by(FPrimary) %>%
  summarise(acres = sum(num(totalsize)[num(plotsizeacres) == 1], na.rm = TRUE), other_units = as.numeric(any(num(plotsizeacres) != 1, na.rm = TRUE)), .groups = "drop") %>%
  mutate(log_acres = log1p(pmin(acres, quantile(acres, 0.99))))
hhc <- ros %>% group_by(FPrimary) %>% summarise(head_fem = as.numeric(any(rel == "Head" & fem)), hhsize = n(),
                                                nad = sum(age >= 15, na.rm = TRUE), has_sp = as.numeric(any(rel == "Spouse")), .groups = "drop")

# enumeration areas come from wave 1, linked by household ID (split-off households through their original ID)
ea1 <- read_dta(file.path(gh, "Wave 1/s10dii.dta")) %>% distinct(FPrimary, regioncode, districtcode, eacode) %>%
  transmute(FPrimary, ea = paste(regioncode, districtcode, eacode))
hi3 <- read_dta(file.path(gh, "Wave 3/00_hh_info.dta")) %>%
  transmute(FPrimary, FP0 = ifelse(is.na(FPrimary_original) | FPrimary_original == "", FPrimary, FPrimary_original))
farm <- unique(read_dta(file.path(gh, "Wave 3/04h_agsection.dta"))$FPrimary)

G3 <- contact %>% left_join(rename(ros, resp = index, resp_fem = fem, resp_rel = rel) %>% select(FPrimary, resp, resp_fem, resp_rel), by = c("FPrimary", "resp")) %>%
  left_join(hhc, by = "FPrimary") %>% left_join(hi3, by = "FPrimary") %>% left_join(head_x, by = "FPrimary") %>% left_join(acres, by = "FPrimary") %>%
  mutate(farm = FPrimary %in% farm, log_acres = coalesce(log_acres, 0), other_units = coalesce(other_units, 0))
G3$ea <- ea1$ea[match(G3$FPrimary, ea1$FPrimary)]
G3$ea[is.na(G3$ea)] <- ea1$ea[match(G3$FP0[is.na(G3$ea)], ea1$FPrimary)]

S <- G3 %>% filter(farm, !is.na(ea), !is.na(resp_fem)) %>% mutate(rf = as.numeric(resp_fem))
Mh <- filter(S, head_fem == 0, has_sp == 1)
Hw <- filter(Mh, resp_rel %in% c("Head", "Spouse"))
one <- rep(1, 1)
fit <- function(d, y, X, tag) est1(d[[y]] * 100, X, d$ea, rep(1, nrow(d)), d$ea, tag)
hx <- function(d) data.frame(head_age = d$head_age, head_school = d$head_school, head_jss = d$head_jss, log_acres = d$log_acres, other_units = d$other_units)
Mc <- filter(Mh, !is.na(head_age))
res <- bind_rows(
  fit(Mh, "any", data.frame(rf = Mh$rf, hhsize = Mh$hhsize, nad = Mh$nad), "any|Male-headed households with a wife"),
  fit(S,  "any", data.frame(rf = S$rf, head_fem = S$head_fem, hhsize = S$hhsize, nad = S$nad), "any|All farm households"),
  fit(Mh, "gov", data.frame(rf = Mh$rf, hhsize = Mh$hhsize, nad = Mh$nad), "gov|Male-headed households with a wife"),
  fit(S,  "gov", data.frame(rf = S$rf, head_fem = S$head_fem, hhsize = S$hhsize, nad = S$nad), "gov|All farm households"),
  fit(Hw, "any", data.frame(rf = Hw$rf, hhsize = Hw$hhsize, nad = Hw$nad), "any|Head or wife answered"),
  fit(Hw, "gov", data.frame(rf = Hw$rf, hhsize = Hw$hhsize, nad = Hw$nad), "gov|Head or wife answered"),
  fit(Mc, "any", cbind(data.frame(rf = Mc$rf, hhsize = Mc$hhsize, nad = Mc$nad), hx(Mc)), "any|Male-headed households with a wife, head and farm controls"),
  fit(Mc, "gov", cbind(data.frame(rf = Mc$rf, hhsize = Mc$hhsize, nad = Mc$nad), hx(Mc)), "gov|Male-headed households with a wife, head and farm controls")) %>%
  filter(term == "rf") %>%
  transmute(outcome = ifelse(grepl("^gov", spec), "Government extension office", "Any organisation"), sample = sub("^[a-z]+\\|", "", spec),
            est = round(est, 1), se = round(se, 1), lo = round(est - 1.96 * se, 1), hi = round(est + 1.96 * se, 1), n_households = n, n_EA = G)

# Sensitivity to unobserved selection (Oster 2019): how strong selection on unobservables, relative to the observed
# controls, would have to be to bring the estimate to zero, with R-max = 1.3 times the controlled R-squared (EA-demeaned).
oster <- function(d, y) {
  w <- rep(1, nrow(d)); yy <- demean(cbind(d[[y]]), d$ea, w)[, 1]
  Xs <- demean(as.matrix(data.frame(rf = d$rf)), d$ea, w); Xl <- demean(as.matrix(cbind(data.frame(rf = d$rf, hhsize = d$hhsize, nad = d$nad), hx(d))), d$ea, w)
  fs <- lm.fit(Xs, yy); fl <- lm.fit(Xl, yy); r2 <- function(f) 1 - sum(f$residuals^2) / sum(yy^2)
  b0 <- fs$coefficients[1]; b1 <- fl$coefficients[1]; R0 <- r2(fs); R1 <- r2(fl); Rm <- min(1, 1.3 * R1)
  tibble(outcome = ifelse(y == "gov", "Government extension office", "Any organisation"), beta_short = 100 * b0, beta_long = 100 * b1, r2_short = R0, r2_long = R1, r2_max = Rm,
         delta_for_zero = (b1 * (R1 - R0)) / ((b0 - b1) * (Rm - R1)), beta_at_delta1 = 100 * (b1 - (b0 - b1) * (Rm - R1) / (R1 - R0)))
}
OS <- bind_rows(oster(Mc, "any"), oster(Mc, "gov"))
save_tab(OS, "ghana_sensitivity")
save_tab(res, "ghana_respondent_household_contact")

ghana_counts <- tibble(households = nrow(S), adults = sum(S$nad), woman_answered = round(100 * mean(S$rf), 1),
  base_any_man = round(100 * mean(Mh$any[Mh$rf == 0]), 1), base_gov_man = round(100 * mean(Mh$gov[Mh$rf == 0]), 1))
saveRDS(ghana_counts, file.path(proc, "ghana_counts.rds"))
print(res); print(OS); print(ghana_counts)
