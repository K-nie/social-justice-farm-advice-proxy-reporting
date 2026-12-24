# Tables 1 and 2 and the Supplementary Information tables, written as JSON for the document builders.
# Output: tables/main_tables.json, tables/supp_tables.json

source("code/R/00_setup.R")
rt <- function(f) read_csv(file.path(tab_dir, paste0(f, ".csv")), show_col_types = FALSE, col_types = cols(wave = "c", .default = col_guess()))
lab <- c(Nigeria_2012 = "Nigeria 2012/13", Nigeria_2015 = "Nigeria 2015/16", Nigeria_2018 = "Nigeria 2018/19", Nigeria_2023 = "Nigeria 2023/24",
         Malawi_10 = "Malawi 2010", Malawi_13 = "Malawi 2013", Malawi_16 = "Malawi 2016", Malawi_19 = "Malawi 2019",
         Uganda_2010 = "Uganda 2010/11", Uganda_2011 = "Uganda 2011/12", Uganda_2013 = "Uganda 2013/14", Uganda_2018 = "Uganda 2018/19",
         Tanzania_2019 = "Tanzania 2019/20")
cw <- function(c, w) unname(lab[paste(c, w, sep = "_")])
ord <- function(d) d[order(match(paste(d$country, d$wave, sep = "_"), names(lab))), ]
f1 <- function(x, d = 1) { v <- formatC(x, format = "f", digits = d); ifelse(x < 0, paste0(M, sub("^-", "", v)), v) }
pc <- function(x) f1(100 * x)
ci <- function(d) cis(d$est, d$se)
tab <- function(id, title, head, rows, note) list(id = id, title = title, head = head, rows = lapply(seq_len(nrow(rows)), function(i) unname(as.character(unlist(rows[i, ])))), note = note)
note_std <- "95% intervals clustered by enumeration area."

L <- list(Nigeria = readRDS(file.path(proc, "members_nigeria.rds")), Malawi = readRDS(file.path(proc, "members_malawi.rds")),
          Uganda = readRDS(file.path(proc, "members_uganda.rds")), Tanzania = readRDS(file.path(proc, "members_tanzania.rds")))
G <- rt("gaps_within_household"); S1 <- rt("recipient_cap_audit"); R <- rt("respondent_switch"); gh <- readRDS(file.path(proc, "ghana_counts.rds"))

# ---- Table 1 ---------------------------------------------------------------------
T1 <- bind_rows(lapply(names(L), function(c) bind_rows(lapply(names(L[[c]]), function(k) {
  m <- filter(L[[c]][[k]], !is.na(w), !is.na(age), age >= 15)
  hh <- m %>% group_by(hhid) %>% summarise(rf = first(resp_female), w = first(w), .groups = "drop")
  s <- filter(S1, country == c, wave == k); known <- mean(!is.na(m$resp))
  tibble(country = c, wave = k, adults = nrow(m), households = nrow(hh), known = known,
         woman = if (known > 0) wm(as.numeric(hh$rf[!is.na(hh$rf)]), hh$w[!is.na(hh$rf)]) else NA, cap = s$cap, entries = s$entries,
         ids = if (c == "Malawi" && k == "19") NA else s$mean_ids)
}))))
mw19 <- L$Malawi[["19"]]   # IDs per entry after filler codes were set to empty
e19 <- readRDS(file.path(proc, "entries_malawi.rds"))[["19"]] %>% filter(list == "clean", !is.na(indiv), indiv > 0) %>% count(hhid, entry)
T1$ids[T1$country == "Malawi" & T1$wave == "19"] <- mean(e19$n)
rows1 <- T1 %>% transmute(a = cw(country, wave), b = n0(adults), c = n0(households), d = ifelse(known > 0, pc(known), "–"),
  e = ifelse(is.na(woman), "–", pc(woman)), f = as.character(cap), g = n0(entries), h = formatC(ids, format = "f", digits = 2))
rows1 <- bind_rows(rows1, tibble(a = "Ghana 2017/18", b = n0(gh$adults), c = n0(gh$households), d = "100.0", e = f1(gh$woman_answered), f = "–", g = "–", h = "–"))
table0 <- tab("1", "Table 1. Surveys, samples and recipient lists.", c("Country, round", "Adults", "Households", "Respondent known (% of adults)",
  "Woman answered (% of households)", "ID slots per source", "Source entries", "IDs per entry"), rows1,
  paste0("Adults aged 15 and over in farm households. Woman answered is survey-weighted among households with a recorded respondent. Source entries are sources with at least one member listed. ",
  "IDs per entry for Malawi 2019 are 4.00 with the coding in the released data and ", formatC(mean(e19$n), format = "f", digits = 2), " after filler codes were set to empty. ",
  "Dashes mark rounds without a recorded respondent and, for the Ghana survey, which records household contact only, the recipient-list columns."))

# ---- Table 2 ---------------------------------------------------------------------
g2 <- function(cty, design, outcome, term = "resp_female") { d <- filter(R, country == cty, design == !!design, outcome == !!outcome, term == !!term); if (nrow(d)) ci(d) else "" }
C3 <- c("Nigeria", "Malawi", "Uganda")
row2 <- function(name, design, outcome, term = "resp_female", only = C3) c(name, sapply(C3, function(c) if (c %in% only) g2(c, design, outcome, term) else ""))
lev <- R %>% filter(design == "within households", outcome == "wife minus husband", term == "resp_female")
acr <- R %>% filter(design == "across households", outcome == "wife minus husband", term == "resp_female")
rows2 <- rbind(c("Wife minus husband reported", "", "", ""),
  row2("   Across households", "across households", "wife minus husband"),
  row2("   Within households", "within households", "wife minus husband"),
  row2("   Within households, never split", "within households, never split", "wife minus husband", only = "Malawi"),
  row2("   Change, man to woman", "change, household controls", "change in wife minus husband", "m2w"),
  row2("   Change, woman to man", "change, household controls", "change in wife minus husband", "w2m"),
  row2("   Symmetric change toward a woman", "change, symmetric", "change in wife minus husband", "switch_to_woman"),
  row2("Wife reported, within households", "within households", "wife reported"),
  row2("Husband reported, within households", "within households", "husband reported"),
  c("Anyone in household reported", "", "", ""),
  row2("   Across households", "across households", "anyone reported"),
  row2("   Within households", "within households", "anyone reported"),
  c("Household-rounds", sapply(C3, function(c) n0(acr$n[acr$country == c]))),
  c("Households in two or more rounds", sapply(C3, function(c) n0(lev$n_households[lev$country == c]))),
  c("Households whose respondent switched", sapply(C3, function(c) n0(lev$n_switchers[lev$country == c]))))
table1 <- tab("2", "Table 2. Change in household outcomes when a woman answered the plot questions (percentage points, 95% CI).",
  c("Outcome and design", "Nigeria", "Malawi", "Uganda"), as.data.frame(rows2),
  paste("Households with a male head and a wife. Wife minus husband is the difference in being reported as an advice recipient. Across households uses EA-by-round fixed effects.",
  "Within households uses household and round fixed effects and is identified from households whose respondent switched between a man and a woman across rounds.",
  "Change rows compare consecutive rounds with households whose respondent kept the same sex, with round-pair fixed effects and controls for changes in plot management, number of adults and, in Malawi, head absence.",
  "The symmetric row codes a switch to a woman as +1 and a switch to a man as −1. Survey weights.", note_std))
jsonlite::write_json(list(table0 = table0, table1 = table1), file.path(tab_dir, "main_tables.json"), auto_unbox = TRUE, pretty = TRUE)

# ---- Supplementary tables ----------------------------------------------------------
S <- list()
S[[1]] <- tab("S1", "Recipient lists by country and round", c("Country, round", "ID slots per source", "Source entries", "Entries at the cap (%)", "Entries with a repeated ID (%)", "IDs per entry"),
  S1 %>% transmute(cw(country, wave), cap, n0(entries), pc(share_at_cap), pc(share_dup_ids), formatC(mean_ids, format = "f", digits = 2)),
  paste0("Coding in the released data. Source entries are sources with at least one member reported. In Malawi 2019, ", pc(S1$share_filler[S1$country == "Malawi" & S1$wave == "19"]),
  "% of entries carried the same ID in slots two to four. In Nigeria, the share of entries naming two or more members was ", paste(pc(S1$share_two_plus[S1$country == "Nigeria"]), collapse = "%, "),
  "% across the four rounds (post-planting visit)."))

codings <- function(d, rounds) {
  key <- c("female vs male" = "Female vs male", "wife vs husband" = "Wife vs husband", "wife vs husband, man answered" = "Wife vs husband, man answered", "wife vs husband, woman answered" = "Wife vs husband, woman answered")
  d %>% mutate(lbl = paste0(key[spec], ", ", coding), v = ci(.)) %>% select(lbl, wave, v) %>% pivot_wider(names_from = wave, values_from = v, values_fill = "") %>%
    mutate(o = match(sub(",.*", "", lbl), sub(",.*", "", key))) %>% arrange(match(sub(", (coding|filler|first).*", "", lbl), key)) %>% select(lbl, all_of(rounds))
}
S[[2]] <- tab("S2", "Malawi gaps under three codings of the recipient lists", c("Estimate", "2010", "2013", "2016", "2019"), codings(rt("malawi_codings"), c("10", "13", "16", "19")),
  paste("Household fixed effects with role cells or a female indicator, age bands and survey weights. Filler values are IDs repeated in slots two to four of an entry. First-listed only counts the member in the first slot.", note_std))
S[[3]] <- tab("S3", "Nigeria gaps with the coding in the released data and with the first-listed member only", c("Estimate", "2012/13", "2015/16", "2018/19", "2023/24"),
  codings(rt("nigeria_first_listed"), c("2012", "2015", "2018", "2023")),
  paste("Household fixed effects with role cells or a female indicator, age bands and survey weights. First-listed members are from the post-planting visit. Blank cells have too few households with a recorded respondent.", note_std))

rel_lab <- c(senior_wife = "Senior wife vs male head", junior_wife = "Junior wife vs male head", daughter_15_24 = "Daughter 15–24", daughter_25p = "Daughter 25+",
  son_15_24 = "Son 15–24", son_25p = "Son 25+", other_female = "Other woman", other_male = "Other man")
s4 <- bind_rows(G %>% filter(spec == "relationship to male head, HH FE", term %in% names(rel_lab)) %>% mutate(lbl = rel_lab[term], o = match(term, names(rel_lab))),
  G %>% filter(spec == "wife x plot manager, HH FE", term %in% c("wife", "manager", "wife_x_manager")) %>%
    mutate(lbl = c(wife = "Wife (manager model)", manager = "Plot manager", wife_x_manager = "Wife x plot manager")[term], o = 8 + match(term, c("wife", "manager", "wife_x_manager"))),
  G %>% filter(spec == "female vs male heads, EA FE", term == "female_head") %>% mutate(lbl = "Female vs male head, EA FE", o = 12)) %>%
  mutate(k = match(paste(country, wave, sep = "_"), names(lab))) %>% arrange(k, o)
S[[4]] <- tab("S4", "Gaps by relationship to the head, wife rank and plot management", c("Country, round", "Contrast", "Estimate (pp, 95% CI)"),
  s4 %>% transmute(cw(country, wave), lbl, ci(s4)),
  paste("Households with a male head. Relationship models compare each group with the male head. The manager model compares wives, other women and other men with the head, with a plot-manager indicator and its interaction with being a wife, in households with a male head.",
  "Female vs male head uses heads only, with EA fixed effects. Household fixed effects otherwise. Age bands and survey weights.", note_std))

s5 <- bind_rows(G %>% filter(spec == "head and gender among non-heads, HH FE", term %in% c("head", "female_nonhead")) %>% mutate(lbl = c(head = "Male head vs male non-head", female_nonhead = "Woman vs man, non-heads")[term], o = match(term, c("head", "female_nonhead"))),
  G %>% filter(spec == "plus respondent, HH FE", term %in% c("head", "female_nonhead", "respondent")) %>%
    mutate(lbl = paste(c(head = "Male head vs male non-head", female_nonhead = "Woman vs man, non-heads", respondent = "Respondent vs other members")[term], "(with respondent term)"), o = 2 + match(term, c("head", "female_nonhead", "respondent"))),
  G %>% filter(spec == "roles, HH FE, third person answered", term == "wife", nfe >= 60) %>% mutate(lbl = paste0("Wife vs husband, neither answered (", n0(nfe), " households)"), o = 6)) %>%
  mutate(k = match(paste(country, wave, sep = "_"), names(lab))) %>% arrange(k, o)
S[[5]] <- tab("S5", "Head premium, gender gap among non-heads and respondent premium", c("Country, round", "Contrast", "Estimate (pp, 95% CI)"), s5 %>% transmute(cw(country, wave), lbl, ci(s5)),
  paste("Households with a male head; reference is men other than the head. Household fixed effects, age bands and survey weights. The respondent term is added in rounds where the respondent is recorded for most households.", note_std))

FQ <- rt("test_families_qvalues")
s6 <- FQ %>% filter(family %in% c("poor women", "poverty gap")) %>% mutate(lbl = ifelse(family == "poor women", "Female x poor, household FE", "Poor vs other, EA FE"), k = match(paste(country, wave, sep = "_"), names(lab))) %>% arrange(lbl, k)
S[[6]] <- tab("S6", "Poverty gaps and the extra gap for poor women", c("Estimate", "Country, round", "pp (95% CI)", "q-value", "MDE (pp)"),
  s6 %>% transmute(lbl, cw(country, wave), ci(s6), formatC(q, format = "f", digits = 3), f1(mde_pp)),
  "Poor is the poorest 40% within each country and round (Malawi asset index; consumption elsewhere). Sharpened q-values within each family. MDE, minimum detectable effect at 2.8 standard errors.")
S[[7]] <- tab("S7", "Test families, sharpened q-values and minimum detectable effects", c("Family", "Estimates", "p < 0.05", "q < 0.05", "MDE range (pp)"),
  FQ %>% group_by(family) %>% summarise(n = n(), a = sum(p < 0.05), b = sum(q < 0.05), r = paste0(f1(min(mde_pp)), "–", f1(max(mde_pp))), .groups = "drop") %>% mutate(n = as.character(n), a = as.character(a), b = as.character(b)),
  "Sharpened q-values (Anderson, 2008) within each family. MDE, minimum detectable effect at 2.8 standard errors. Estimate-level values are in Supplementary Data 1.")

CGx <- rt("channel_gaps") %>% mutate(o = match(channel, CH), k = match(country, names(L))) %>% arrange(k, o)
S[[8]] <- tab("S8", "Female gap by channel, rounds pooled", c("Country", "Channel", "pp (95% CI)", "Entries"), CGx %>% transmute(country, channel, ci(CGx), n0(entries)),
  paste("Adults stacked by channel. Household-by-round-by-channel fixed effects, survey weights.", note_std))

ET <- rt("ethiopia_holders")
S[[9]] <- tab("S9", "Ethiopia holders: extension programme and advisory services", c("Round", "Outcome", "Contrast", "pp (95% CI)", "Holders"),
  ET %>% transmute(round, outcome, ifelse(term == "female", "Female vs male holder", "Poor vs other holder"), ci(ET), n0(holders)),
  paste("EA fixed effects, age bands and survey weights. Holders aged 15 and over.", note_std))

VS <- ord(rt("variance_split"))
S[[10]] <- tab("S10", "Variance in being reported, by level", c("Country, round", "Between EAs (%)", "Between households within EAs (%)", "Within households (%)"),
  VS %>% transmute(cw(country, wave), pc(between_EA), pc(between_HH_within_EA), pc(within_HH)), "Survey-weighted variance split of the linear outcome. Malawi 2019 uses the cleaned recipient lists.")

RI <- rt("rainfall_interactions")
S[[11]] <- tab("S11", "Rainfall interactions with the female and poverty gaps", c("Country", "Term", "pp (95% CI)"),
  RI %>% transmute(country, c(female_z = "Female x rainfall z", female_dry = "Female x dry season", poor_z = "Poor x rainfall z", poor_dry = "Poor x dry season")[term], ci(RI)),
  paste("Female terms from household-by-round fixed-effects models (Ethiopia, EA-by-round) and poverty terms from EA-by-round models, each with gender-by-round or poverty-by-round terms.",
  "CHIRPS v2.0 growing-season totals standardised against 2009–2024; dry season more than one standard deviation below the mean.", note_std))

AP <- rt("advice_practice")
ap_lab <- function(s) case_when(s == "same round, fertiliser and pest control" ~ "Same round, within household across topics", s == "no lag control" ~ "Panel, later advice, no lag control",
  s == "with earlier practice" ~ "Panel, later advice, with earlier practice", s == "difference" ~ "Panel, difference", TRUE ~ paste0("Robustness, ", s))
rlab <- c(`2012` = "2012/13", `2015` = "2015/16", `2018` = "2018/19", `2023` = "2023/24", `2012 to 2015` = "2012/13 to 2015/16", `2018 to 2023` = "2018/19 to 2023/24")
AP <- AP %>% mutate(o = case_when(grepl("^same", spec) ~ 1, grepl("to", wave) ~ 2, TRUE ~ 3)) %>% arrange(o)
S[[12]] <- tab("S12", "Nigeria: advice and practice use for fertiliser and pest control", c("Estimate", "Round", "pp (95% CI)"),
  AP %>% transmute(ap_lab(spec), rlab[wave], ifelse(is.na(se), paste0(pc(est), " (", pc(lo), " to ", pc(hi), ")"), cis(est, se))),
  paste("Household-by-topic files for fertiliser and pest control. Same-round estimates use household fixed effects across topics. Panel estimates use EA and topic fixed effects, with and without earlier practice;",
  "intervals from 300 bootstrap draws over enumeration areas. Other intervals are clustered by enumeration area."))

NS <- rt("nigeria_north_south")
ns_lab <- c(fem = "Female vs male, south (household-by-round FE)", fem_north = "Female vs male, extra gap in the north", poor = "Poor vs other, south (state-by-round FE)", poor_north = "Poor vs other, extra gap in the north",
  monogamous_wife = "monogamous wife vs husband, 2012/13", senior_wife = "senior wife vs husband, 2012/13", junior_wife = "junior wife vs husband, 2012/13")
S[[13]] <- tab("S13", "Nigeria: gaps by region and marriage type", c("Estimate", "pp (95% CI)"),
  NS %>% transmute(ifelse(grepl("wife", term), paste0(sub(",.*", "", spec), ", ", ns_lab[term]), ns_lab[term]), ci(NS)),
  paste("North is the North Central, North East and North West zones. Interaction models pool rounds with household-by-round or state-by-round fixed effects. Marriage-type gaps use household fixed effects in 2012/13.", note_std))

# S14: direction, wife and husband naming, enumerator FE, labour and same-start comparisons
dir_lab <- c(m2w = "man to woman", w2m = "woman to man")
out_lab <- c(`change in wife minus husband` = "Wife minus husband", `change in anyone reported` = "Anyone reported", `change in husband reported` = "Husband reported", `change in wife reported` = "Wife reported")
s14 <- bind_rows(
  R %>% filter(design %in% c("change, no controls", "change, household controls"), term %in% c("m2w", "w2m"), outcome %in% names(out_lab)) %>%
    mutate(lbl = paste0(out_lab[outcome], ", ", dir_lab[term], ifelse(design == "change, household controls", " (with household change controls)", ""))),
  R %>% filter(design == "change, household and labour controls", term %in% c("m2w", "w2m"), outcome == "change in wife minus husband") %>% mutate(lbl = paste0("Wife minus husband, ", dir_lab[term], " (plus change in wife and head farm labour)")),
  R %>% filter(outcome == "change in wife share of couple farm labour", term %in% c("m2w", "w2m")) %>% mutate(lbl = paste0("Change in wife share of couple farm labour, ", dir_lab[term])),
  R %>% filter(design == "change, same first-round respondent sex") %>% mutate(lbl = ifelse(term == "m2w", "Wife minus husband, man to woman vs man in both rounds", "Wife minus husband, woman to man vs woman in both rounds")),
  rt("enumerator_fe_malawi") %>% mutate(lbl = case_when(term == "resp_female" & outcome == "wife minus husband" ~ "Wife minus husband, enumerator FE, woman answered",
    term == "resp_female" ~ "Anyone reported, enumerator FE, woman answered", TRUE ~ paste0("Wife minus husband, change within household, later-round enumerator FE, ", dir_lab[term])))) %>%
  mutate(k = match(country, C3)) %>% arrange(k)
S[[14]] <- tab("S14", "Respondent switches by direction, wife and husband naming, labour controls and enumerator fixed effects", c("Country", "Estimate", "pp (95% CI)"),
  s14 %>% transmute(country, lbl, ci(s14)),
  paste("Direction rows are changes between consecutive rounds for households with a male head and a wife, relative to households whose respondent kept the same sex, with round-pair fixed effects.",
  "Household change controls are changes in wife and head plot management, number of adults and, in Malawi, head absence for six months or more. Labour rows add changes in wife and head farm labour days from the Malawi plot labour module.",
  "Same-start rows compare each switch with households whose respondent had the same sex in the earlier round. Enumerator rows use Malawi enumerator codes. Survey weights;", note_std))

FL <- rt("first_listed_by_respondent") %>% filter(!(country == "Nigeria" & wave %in% c("2012", "2015"))) %>% mutate(k = match(paste(country, wave, sep = "_"), names(lab))) %>% arrange(k, resp_female)
S[[15]] <- tab("S15", "Member listed first in each recipient entry, by who answered", c("Country, round", "Who answered", "Entries", "Respondent first (%)", "Head first (%)", "Wife first (%)"),
  FL %>% transmute(cw(country, wave), ifelse(resp_female, "Woman answered", "Man answered"), n0(entries), pc(first_is_respondent), pc(first_is_head), pc(first_is_wife)),
  "Source entries with at least one member reported, in rounds with a recorded respondent (Nigeria, post-planting visit). Survey-weighted. Uganda lists could not be matched to the respondent's ID in every round and are not shown.")

CL <- ord(rt("clogit_wife_vs_head"))
S[[16]] <- tab("S16", "Wife vs husband in conditional logit models with household strata", c("Country, round", "Odds ratio (95% CI)", "Informative households", "Share of households informative (%)"),
  CL %>% transmute(cw(country, wave), paste0(formatC(or, format = "f", digits = 2), " (", formatC(lo, format = "f", digits = 2), " to ", formatC(hi, format = "f", digits = 2), ")"), n0(informative), pc(share_informative)),
  "Conditional logit with household strata, role indicators and age bands, unweighted, with standard errors clustered by enumeration area. Informative households have at least one member reported and one not reported.")

BP <- rt("balanced_panels")
S[[17]] <- tab("S17", "Wife gap on balanced panels", c("Country, round", "Sample", "pp (95% CI)", "Households"), BP %>% transmute(cw(country, wave), spec, ci(BP), n0(households)),
  paste("Nigeria panels are households present in both 2012/13 and 2015/16, and in both 2018/19 and 2023/24. Attrition weights are inverse predicted probabilities of staying, from a logit on household size, female headship and poverty in the first round of each panel.",
  "Malawi keeps households in all four rounds that never split. Household fixed effects, role cells, age bands and survey weights."))

AV <- rt("asset_vs_consumption"); svl <- c(Nigeria_2018 = "Nigeria 2018/19", Uganda_2011 = "Uganda 2011/12", Uganda_2013 = "Uganda 2013/14")
S[[18]] <- tab("S18", "Asset index compared with consumption poverty in Nigeria and Uganda", c("Country, round", "Estimate", "Value"),
  bind_rows(AV %>% distinct(survey, .keep_all = TRUE) %>% transmute(a = svl[survey], b = "Agreement of asset and consumption poorest 40% (%), kappa", c = paste0(pc(agreement), ", ", formatC(kappa, format = "f", digits = 2))),
            AV %>% transmute(a = svl[survey], b = paste0("Poverty gap, ", spec), c = cis(est, se))),
  paste("The asset index is the first principal component of durable-goods ownership, as in Malawi but without dwelling items. Poverty gaps use EA fixed effects, a female indicator, age bands and survey weights.", note_std))

HL <- rt("gaps_household_level")
s19 <- bind_rows(G %>% filter(spec == "female, HH FE", term == "female") %>% mutate(lbl = "Women vs men, all adults (household FE)", o = 1),
  HL %>% mutate(lbl = "Female- vs male-headed households, anyone reported (EA FE)", o = 2),
  G %>% filter(spec == "head and gender among non-heads, HH FE", term == "female_nonhead") %>% mutate(lbl = "Women vs men, adults other than the head (household FE)", o = 3)) %>%
  mutate(k = match(paste(country, wave, sep = "_"), names(lab))) %>% arrange(k, o)
S[[19]] <- tab("S19", "Conventional gender gaps compared", c("Country, round", "Measure", "pp (95% CI)"), s19 %>% transmute(cw(country, wave), lbl, ci(s19)),
  "Household-level comparisons use whether any member was reported. Survey weights; 95% intervals clustered by enumeration area.")

GH <- rt("ghana_respondent_household_contact"); OS <- rt("ghana_sensitivity")
S[[20]] <- tab("S20", "Ghana, wave 3 (2017/18): household extension contact when a woman answered", c("Outcome", "Sample", "pp (95% CI)", "Households", "EAs"),
  GH %>% transmute(outcome, sample, paste0(f1(est), " (", f1(lo), " to ", f1(hi), ")"), as.character(n_households), as.character(n_EA)),
  paste0("Linear probability models of household contact in the past year on a female-respondent indicator, with EA fixed effects and the household controls named in each sample. Standard errors clustered by EA. ",
  "Where a man answered, ", f1(gh$base_any_man), "% of male-headed households with a wife reported contact with any organisation and ", f1(gh$base_gov_man), "% with the government extension office. Head and farm controls are the head's age, schooling (any, and junior secondary or more), log acres cultivated and a flag for plots measured in other units. ",
  "Bringing the estimate to zero would need selection on unobserved traits ", f1(OS$delta_for_zero[1], 0), " (any organisation) and ", f1(OS$delta_for_zero[2], 0),
  " (government office) times as strong as selection on these controls (Oster, 2019, with R-max 1.3 times the controlled R-squared)."))

# S21: checks on the respondent switches
s21 <- bind_rows(
  R %>% filter(design == "placebo, next-round switch") %>% mutate(lbl = paste0("Placebo: switch in the next round, ", dir_lab[sub("_next", "", term)])),
  R %>% filter(design == "change, no controls, pooled", outcome == "change in wife minus husband") %>% mutate(lbl = paste0("Pooled Nigeria and Uganda, ", dir_lab[term])),
  R %>% filter(design == "change, symmetric") %>% mutate(lbl = "Symmetric change toward a woman (+1 man to woman, −1 woman to man)"),
  R %>% filter(grepl("^balance", design)) %>% mutate(lbl = paste0("Balance: households about to switch, earlier ", c(wife_mgr = "wife manages a plot", head_mgr = "head manages a plot", nadult = "number of adults", head_away = "head absent", D = "wife minus husband")[sub("before-switch ", "", outcome)])))
S[[21]] <- tab("S21", "Checks on the respondent switches: placebo, pooled, symmetric and balance estimates", c("Country", "Estimate", "pp (95% CI)", "Households"),
  s21 %>% transmute(country, lbl, ifelse(grepl("number of adults", lbl), paste0(f1(est, 2), " (", f1(est - 1.96 * se, 2), " to ", f1(est + 1.96 * se, 2), ")"), ci(s21)), n0(n)),
  paste("Placebo rows regress the change between two rounds on a respondent switch in the following round. Balance rows compare households whose respondent switched sex in the next round with other households, in the earlier round, with round-pair fixed effects.",
  "Number of adults is in persons. Survey weights;", note_std))
jsonlite::write_json(S, file.path(tab_dir, "supp_tables.json"), auto_unbox = TRUE, pretty = TRUE)
