# Nigeria: does a household that reports advice on a topic also use the matching practice? (S12, Fig. S3)
# Household-by-topic files built from the advice-topic module (sect11l1) and the plot, crop-sale and livestock modules.
# Output: data_processed/ng_household_topic.rds, tables/advice_practice.csv

source("code/R/00_setup.R")
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
ngf <- function(w, stem) list.files(file.path(root, "nigeria", w), paste0("^", stem, "\\.dta$"), recursive = TRUE, full.names = TRUE)[1]
hh_any <- function(w, stem, f) read_dta(ngf(w, stem)) %>% mutate(v = f(.)) %>% group_by(hhid = num(hhid)) %>% summarise(v = any(v %in% TRUE), .groups = "drop")

W <- c(`2012` = "ghsp_w2", `2015` = "ghsp_w3", `2018` = "ghsp_w4", `2023` = "ghsp_w5")
topic_code <- c(Fertiliser = 3, `Pest control` = 2, `Crop sales` = 6, `Manure or compost` = 5, `Animal disease` = 11, Irrigation = 4)

# practice used by the household in the same season; fertiliser in the harmonised file counts organic or inorganic
practice <- list(
  `2012` = list(Fertiliser = hh_any("ghsp_w2", "sect11d_plantingw2", function(d) num(d$s11dq1) == 1),
                `Pest control` = hh_any("ghsp_w2", "sect11c2_plantingw2", function(d) num(d$s11c2q1) == 1 | num(d$s11c2q10) == 1),
                `Crop sales` = hh_any("ghsp_w2", "secta3_harvestw2", function(d) num(d$sa3q9) == 1)),
  `2015` = list(Fertiliser = hh_any("ghsp_w3", "secta11d_harvestw3", function(d) num(d$s11dq1) == 1),
                `Pest control` = hh_any("ghsp_w3", "secta11c2_harvestw3", function(d) num(d$s11c2q1) == 1 | num(d$s11c2q10) == 1)),
  `2018` = list(Fertiliser = hh_any("ghsp_w4", "secta11c2_harvestw4", function(d) num(d$s11dq1a) == 1),
                Fertiliser_any = hh_any("ghsp_w4", "secta11c2_harvestw4", function(d) num(d$s11dq1a) == 1 | num(d$s11dq36) == 1),
                `Pest control` = hh_any("ghsp_w4", "secta11c2_harvestw4", function(d) num(d$s11c2q1) == 1 | num(d$s11c2q10) == 1),
                `Manure or compost` = hh_any("ghsp_w4", "secta11c2_harvestw4", function(d) num(d$s11dq36) == 1)),
  `2023` = list(Fertiliser = hh_any("ghsp_w5", "secta11c2_harvestw5", function(d) num(d$s11c2q5) == 1),
                Fertiliser_any = hh_any("ghsp_w5", "secta11c2_harvestw5", function(d) num(d$s11c2q5) == 1 | num(d$s11c2q11) == 1),
                `Pest control` = hh_any("ghsp_w5", "secta11c2_harvestw5", function(d) num(d$s11c2q3) == 1 | num(d$s11c2q1) == 1),
                `Crop sales` = hh_any("ghsp_w5", "secta3ii_harvestw5", function(d) num(d$sa3iiq4) == 1),
                `Manure or compost` = hh_any("ghsp_w5", "secta11c2_harvestw5", function(d) num(d$s11c2q11) == 1),
                `Animal disease` = hh_any("ghsp_w5", "sect11j_plantingw5", function(d) num(d$s11jq7) == 1),
                Irrigation = hh_any("ghsp_w5", "sect11b1_plantingw5", function(d) num(d$s11b1q56) == 1)))
plot_households <- list(`2018` = unique(num(read_dta(ngf("ghsp_w4", "secta11c2_harvestw4"))$hhid)),
                        `2023` = unique(num(read_dta(ngf("ghsp_w5", "secta11c2_harvestw5"))$hhid)))

M <- readRDS(file.path(proc, "members_nigeria.rds"))
HT <- bind_rows(lapply(names(W), function(k) {
  info <- M[[k]] %>% group_by(hhid = num(hhid)) %>% summarise(w = first(w), ea = first(as.character(ea)), state = first(state), poor = first(poor), .groups = "drop") %>% filter(!is.na(w))
  top <- read_dta(ngf(W[[k]], paste0("sect11l1_plantingw", sub("ghsp_w", "", W[[k]])))) %>%
    transmute(hhid = num(hhid), code = num(topic_cd), adv = as.numeric(num(s11l1q1) == 1), src = num(s11l1q2)) %>% distinct(hhid, code, .keep_all = TRUE)
  bind_rows(lapply(names(practice[[k]]), function(p) {
    tp <- sub("_any$", "", p)
    top %>% filter(code == topic_code[[tp]]) %>% inner_join(info, by = "hhid") %>% left_join(practice[[k]][[p]], by = "hhid") %>%
      mutate(y = as.numeric(coalesce(v, FALSE)), topic = tp, file = ifelse(grepl("_any$", p) | (tp == "Fertiliser" & k %in% c("2012", "2015")) | tp == "Pest control", "harmonised", "all topics")) %>% select(-v)
  })) %>% mutate(wave = k)
}))
# the 2012/13 and 2015/16 fertiliser and every pest-control row serve both files
HT <- bind_rows(HT, HT %>% filter(file == "harmonised", !(topic == "Fertiliser" & wave %in% c("2018", "2023"))) %>% mutate(file = "all topics")) %>%
  # input use comes from the post-harvest plot module in 2018/19 and 2023/24: keep households with plot input records
  # (2023/24 all-topics file keeps every household, since crop sales and livestock come from other modules)
  filter(!(wave == "2018" & !hhid %in% plot_households[["2018"]]), !(file == "harmonised" & wave == "2023" & !hhid %in% plot_households[["2023"]]))
saveRDS(HT, file.path(proc, "ng_household_topic.rds"))

# ---- same round: household fixed effects across topics ------------------------
same_round <- function(d, tag, weighted = TRUE) {
  X <- cbind(data.frame(adv = d$adv), as.data.frame(model.matrix(~factor(topic), d))[, -1, drop = FALSE])
  est1(d$y, X, d$hhid, if (weighted) d$w else rep(1, nrow(d)), d$ea, tag) %>% filter(term == "adv")
}
H2 <- filter(HT, file == "harmonised", topic %in% c("Fertiliser", "Pest control"))
R <- bind_rows(lapply(unique(H2$wave), function(k) same_round(filter(H2, wave == k), "same round, fertiliser and pest control") %>% mutate(wave = k)))

# robustness on the file with every topic asked in that round
AT <- filter(HT, file == "all topics")
for (k in unique(AT$wave)) { d <- filter(AT, wave == k)
  R <- bind_rows(R, same_round(d, "weighted, all topics") %>% mutate(wave = k), same_round(d, "unweighted, all topics", FALSE) %>% mutate(wave = k))
  if (n_distinct(d$topic) > 2) for (tp in unique(d$topic)) R <- bind_rows(R, same_round(filter(d, topic != tp), paste("drop", tp)) %>% mutate(wave = k))
}

# ---- panels: later practice on later advice, with and without earlier practice; EA and topic FE ----
set.seed(20261223)
panel <- function(a, b) {
  P <- inner_join(filter(H2, wave == a) %>% select(hhid, topic, ya = y, aa = adv, w, ea), filter(H2, wave == b) %>% select(hhid, topic, yb = y, ab = adv), by = c("hhid", "topic")) %>%
    mutate(tp = as.numeric(topic == "Pest control"))
  f <- function(d) { b1 <- fitv(d$yb, data.frame(ab = d$ab, tp = d$tp), d$ea, d$w, d$ea)$b[["ab"]]; b2 <- fitv(d$yb, data.frame(ab = d$ab, ya = d$ya, tp = d$tp), d$ea, d$w, d$ea)$b[["ab"]]; c(b1, b2, b1 - b2) }
  est <- f(P); eas <- unique(P$ea)
  B <- t(replicate(300, { s <- sample(eas, replace = TRUE); d <- bind_rows(lapply(seq_along(s), function(i) mutate(filter(P, ea == s[i]), ea = paste(s[i], i)))); tryCatch(f(d), error = function(e) rep(NA, 3)) }))
  tibble(term = "later advice", spec = c("no lag control", "with earlier practice", "difference"), est = est,
         lo = apply(B, 2, quantile, 0.025, na.rm = TRUE), hi = apply(B, 2, quantile, 0.975, na.rm = TRUE), n = nrow(P), wave = paste(a, b, sep = " to "))
}
R <- bind_rows(R, panel("2012", "2015"), panel("2018", "2023"))
save_tab(R, "advice_practice")
