# Figures 1-7 and S1-S3 from the result tables. Output: figures/*.png (183 mm wide, 400 dpi)

source("code/R/00_setup.R")
suppressPackageStartupMessages(library(sf))
rt <- function(f) read_csv(file.path(tab_dir, paste0(f, ".csv")), show_col_types = FALSE, col_types = cols(wave = "c", .default = col_guess()))
W <- 183 * mm2in
save_fig <- function(p, name, h) ggsave(file.path(fig_dir, name), p, width = W, height = h, dpi = 400, bg = "white")
tagged <- function(p) p + plot_annotation(tag_levels = "a") & theme(plot.tag = element_text(face = "bold", size = 10))
yr <- c(`2012` = 2012, `2015` = 2015, `2018` = 2018, `2023` = 2023, `10` = 2010, `13` = 2013, `16` = 2016, `19` = 2019, `2010` = 2010, `2011` = 2011, `2013` = 2013, `2019` = 2019)
rl <- c(`2012` = "2012/13", `2015` = "2015/16", `2018` = "2018/19", `2023` = "2023/24", `10` = "2010", `13` = "2013", `16` = "2016", `19` = "2019",
        `2010` = "2010/11", `2011` = "2011/12", `2013` = "2013/14", `2019` = "2019/20")
rl_c <- function(c, w) ifelse(c == "Uganda" & w == "2018", "2018/19", rl[w])
CT <- c("Nigeria", "Malawi", "Uganda", "Tanzania")
G <- rt("gaps_within_household")
pal_resp <- c(`Man answered` = "#1f4e79", `Woman answered` = "#c55a11")

# ---- Fig. 1: study area and women among reported recipients ----------------------------
rne <- rnaturalearth::ne_countries(scale = 50, continent = "Africa", returnclass = "sf")
role <- c(NGA = "Reported recipients", MWI = "Reported recipients", UGA = "Reported recipients", TZA = "Reported recipients,\nno coordinates", ETH = "Self-report comparison")
rne$role <- role[rne$adm0_a3]
pa <- ggplot() + geom_sf(data = rne, fill = "grey88", colour = "white", linewidth = 0.1) + geom_sf(data = filter(rne, !is.na(role)), aes(fill = role), colour = "white", linewidth = 0.1) +
  scale_fill_manual(values = c(`Reported recipients` = "#1f4e79", `Reported recipients,\nno coordinates` = "#8fb3d9", `Self-report comparison` = "#c55a11"), name = NULL) +
  theme_void(base_size = 8) + theme(legend.position = "bottom", legend.direction = "vertical")
RF <- readRDS(file.path(proc, "household_coords.rds")) %>% mutate(hhid = as.character(hhid))
pts <- bind_rows(
  bind_rows(lapply(c(Nigeria = "nigeria", Malawi = "malawi", Uganda = "uganda"), function(f) { L <- readRDS(file.path(proc, paste0("members_", f, ".rds")))
    bind_rows(lapply(names(L), function(k) filter(L[[k]], any %in% TRUE, !is.na(female)) %>% transmute(hhid = as.character(hhid), female, wave = k))) }), .id = "country"),
  bind_rows(readRDS(file.path(proc, "holders_ethiopia.rds")), .id = "wave") %>% filter(ext %in% TRUE) %>% transmute(country = "Ethiopia", hhid, female, wave)) %>%
  mutate(hhid = ifelse(country == "Uganda" & wave == "2013", as.character(as.numeric(hhid)), hhid)) %>%
  inner_join(RF, by = c("country", "wave", "hhid"))
gb <- filter(rne, adm0_a3 %in% c("NGA", "MWI", "UGA", "TZA", "ETH"))
pb <- ggplot() + geom_sf(data = rne, fill = "grey95", colour = "grey75", linewidth = 0.15) + geom_sf(data = gb, fill = "grey88", colour = "grey30", linewidth = 0.3) +
  stat_summary_hex(data = pts, aes(lon, lat, z = 100 * as.numeric(female)), fun = mean, binwidth = 0.9) +
  scale_fill_viridis_c(option = "magma", direction = -1, limits = c(0, 100), name = "Women among\nreported recipients (%)") +
  coord_sf(xlim = c(2, 48), ylim = c(-17.5, 15), expand = FALSE) + labs(x = NULL, y = NULL) + theme_minimal(base_size = 8) + theme(panel.grid = element_line(colour = "grey92"))
save_fig(tagged(pa + pb + plot_layout(widths = c(1, 2.2))), "figMap_study_area.png", 3.6)

# ---- Fig. 2: reach by sex and the head premium ----------------------------------------
reach <- G %>% filter(spec == "female, HH FE") %>% distinct(country, wave, reach_w, reach_m) %>%
  pivot_longer(c(reach_w, reach_m), names_to = "sex", values_to = "reach") %>% mutate(sex = ifelse(sex == "reach_w", "Women", "Men"), year = yr[wave], country = factor(country, CT))
p2a <- ggplot(reach, aes(year, reach, colour = sex, shape = sex)) + geom_line(linewidth = 0.5) + geom_point(size = 1.6) + facet_wrap(~country, nrow = 1) +
  scale_colour_manual(values = pal_sex, name = NULL) + scale_shape_manual(values = c(Men = 17, Women = 16), name = NULL) + scale_x_continuous(breaks = c(2010, 2015, 2020), limits = c(2009, 2024)) +
  labs(x = NULL, y = "Adults reported as receiving advice (%)") + th + theme(legend.position = "top", strip.text = element_text(hjust = 0, size = 8))
hd <- G %>% filter(spec == "head and gender among non-heads, HH FE", term %in% c("head", "female_nonhead")) %>%
  mutate(lbl = ifelse(term == "head", "Male head vs male non-head", "Woman vs man, non-heads"), round = rl_c(country, wave), country = factor(country, CT),
         round = factor(round, unique(rl_c(country, wave)[order(yr[wave])])))
p2b <- ggplot(hd, aes(100 * est, round, colour = lbl, shape = lbl)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_pointrange(aes(xmin = 100 * (est - 1.96 * se), xmax = 100 * (est + 1.96 * se)), position = position_dodge(width = 0.5), size = 0.25, linewidth = 0.35) +
  facet_grid(country ~ ., scales = "free_y", space = "free_y", switch = "y") + scale_colour_manual(values = c("#1f4e79", "#c55a11"), name = NULL) + scale_shape_manual(values = c(17, 16), name = NULL) +
  labs(x = "Difference within household (percentage points)", y = NULL) + th + theme(legend.position = "top", strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 0))
save_fig(tagged(p2a / p2b + plot_layout(heights = c(1, 1.6))), "figN1_reach.png", 6.9)

# ---- Fig. 3: wife-husband gap by who answered, and Table 2 contrasts ------------------
wr <- G %>% filter(grepl("^roles, HH FE, (man|woman) answered$", spec), term == "wife", country %in% CT[1:3]) %>%
  mutate(who = ifelse(grepl("woman", spec), "Woman answered", "Man answered"), round = rl_c(country, wave), country = factor(country, CT[1:3]))
wr <- wr %>% filter(round %in% (wr %>% count(country, round) %>% filter(n == 2 | country == "Nigeria") %>% pull(round)))
seg <- wr %>% select(country, round, who, est) %>% pivot_wider(names_from = who, values_from = est) %>% filter(!is.na(`Man answered`), !is.na(`Woman answered`))
p3a <- ggplot(wr, aes(100 * est, round)) + geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_segment(data = seg, aes(x = 100 * `Man answered`, xend = 100 * `Woman answered`, y = round, yend = round), colour = "grey70", linewidth = 1.4, inherit.aes = FALSE) +
  geom_errorbarh(aes(xmin = 100 * (est - 1.96 * se), xmax = 100 * (est + 1.96 * se), colour = who), height = 0.2, linewidth = 0.3, alpha = 0.8) +
  geom_point(aes(colour = who, shape = who), size = 2) + facet_grid(country ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = pal_resp, name = NULL) + scale_shape_manual(values = c(17, 16), name = NULL) +
  labs(x = "Wife minus husband reported (percentage points)", y = NULL) + th + theme(legend.position = "top", strip.text.y = element_text(angle = 0, hjust = 0))
R <- rt("respondent_switch")
t2 <- R %>% filter(term == "resp_female", design %in% c("across households", "within households"), outcome %in% c("wife minus husband", "anyone reported")) %>%
  mutate(design = ifelse(design == "across households", "Different households", "Same household, respondent switched"), country = factor(country, CT[1:3]),
         outcome = factor(ifelse(outcome == "wife minus husband", "Wife minus husband", "Anyone in household reported"), c("Wife minus husband", "Anyone in household reported")))
p3b <- ggplot(t2, aes(country, 100 * est, fill = design)) + geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) + geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_errorbar(aes(ymin = 100 * (est - 1.96 * se), ymax = 100 * (est + 1.96 * se)), position = position_dodge(0.8), width = 0.2, linewidth = 0.35) + facet_wrap(~outcome) +
  scale_fill_manual(values = c("grey75", "#c55a11"), name = NULL) + labs(x = NULL, y = "Change when a woman answered (pp)") + th + theme(legend.position = "top", strip.text = element_text(hjust = 0, size = 8))
save_fig(tagged(p3a / p3b + plot_layout(heights = c(1.4, 1))), "figN2_respondent.png", 7.0)

# ---- Fig. 4: before and after a respondent switch -----------------------------------------
EV <- rt("respondent_switch_event") %>% mutate(trans = recode(trans, `man both` = "Man answered in both rounds", `woman both` = "Woman answered in both rounds",
  `man to woman` = "Man, then woman", `woman to man` = "Woman, then man"), when = factor(when, c("before", "after"), c("Before", "After")), country = factor(country, CT[1:3]),
  switched = grepl("then", trans))
p4 <- ggplot(EV, aes(when, 100 * mean, colour = trans, group = trans)) + geom_hline(yintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_line(aes(linetype = switched), linewidth = 0.6, position = position_dodge(0.12)) + geom_point(size = 1.8, position = position_dodge(0.12)) +
  geom_linerange(aes(ymin = 100 * (mean - 1.96 * se), ymax = 100 * (mean + 1.96 * se)), linewidth = 0.4, position = position_dodge(0.12)) + facet_wrap(~country) +
  scale_colour_manual(values = c(`Man answered in both rounds` = "grey60", `Woman answered in both rounds` = "#e0a582", `Man, then woman` = "#c55a11", `Woman, then man` = "#1f4e79"), name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "dashed", `TRUE` = "solid"), guide = "none") + guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Round, relative to the respondent switch", y = "Wife minus husband reported (percentage points)") + th + theme(legend.position = "top", strip.text = element_text(hjust = 0, size = 8))
save_fig(p4, "figN3_switch_event.png", 3.8)

# ---- Fig. 5: Nigeria by zone and marriage type -------------------------------------------------
ZG <- rt("nigeria_zone_gaps") %>% mutate(zone = factor(zone, rev(c("South East", "South South", "South West", "North Central", "North East", "North West"))), round = rl[wave])
p5a <- ggplot(ZG, aes(round, zone, fill = 100 * est)) + geom_tile(colour = "white", linewidth = 0.6) + geom_text(aes(label = formatC(100 * est, format = "f", digits = 1), colour = 100 * est < -9), size = 2.6) +
  scale_fill_gradient(low = "#7f2704", high = "#fff5eb", name = "Women minus men,\nsame household (pp)") + scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
  labs(x = NULL, y = NULL) + theme_minimal(base_size = 8) + theme(panel.grid = element_blank())
MT <- rt("nigeria_north_south") %>% filter(grepl("wife", term)) %>% mutate(region = sub(",.*", "", spec), term = factor(term, c("monogamous_wife", "senior_wife", "junior_wife"), c("Monogamous\nwife", "Senior\nwife", "Junior\nwife")))
p5b <- ggplot(MT, aes(term, 100 * est, fill = region)) + geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) + geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(aes(ymin = 100 * (est - 1.96 * se), ymax = 100 * (est + 1.96 * se)), position = position_dodge(0.8), width = 0.2, linewidth = 0.35) +
  scale_fill_manual(values = c(North = "#7f2704", South = "#f4a460"), name = NULL) + labs(x = NULL, y = "Wife minus husband, 2012/13 (pp)") + th + theme(legend.position = "top")
save_fig(tagged(p5a + p5b + plot_layout(widths = c(1.5, 1))), "fig7_region_marriage.png", 3.0)

# ---- Fig. 6: channels ------------------------------------------------------------------
CG <- rt("channel_gaps") %>% mutate(channel = factor(channel, rev(CH)), country = factor(country, CT), sig = abs(est) > 1.96 * se & entries >= 10,
  lbl = paste0(formatC(100 * est, format = "f", digits = 1), ifelse(sig, "*", "")))
lim <- max(abs(100 * CG$est))
p6 <- ggplot(CG, aes(country, channel, fill = 100 * est)) + geom_tile(colour = "white", linewidth = 0.8) + geom_text(aes(label = lbl), size = 2.7) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0, limits = c(-lim, lim), name = "Women minus men,\nsame household (pp)") +
  labs(x = NULL, y = NULL) + theme_minimal(base_size = 8) + theme(panel.grid = element_blank())
save_fig(p6, "figM4_channels.png", 3.4)

# ---- Fig. 7: Ethiopia holders ----------------------------------------------------------------
ET <- rt("ethiopia_holders") %>% mutate(year = c(`2011/12` = 2011, `2013/14` = 2013, `2015/16` = 2015, `2018/19` = 2018)[round],
  contrast = ifelse(term == "female", "Female vs male holder", "Poor vs other holder"), outcome = factor(outcome, c("Extension programme", "Advisory services")))
p7 <- ggplot(ET, aes(year, 100 * est, colour = contrast, fill = contrast)) + geom_hline(yintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_ribbon(aes(ymin = 100 * (est - 1.96 * se), ymax = 100 * (est + 1.96 * se)), alpha = 0.2, colour = NA) + geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  facet_wrap(~outcome) + scale_colour_manual(values = c("#c55a11", "grey35"), name = NULL) + scale_fill_manual(values = c("#c55a11", "grey35"), name = NULL) +
  scale_x_continuous(breaks = c(2011, 2013, 2015, 2018), labels = c("2011/12", "2013/14", "2015/16", "2018/19")) +
  labs(x = NULL, y = "Difference within EA (percentage points)") + th + theme(legend.position = "top", strip.text = element_text(hjust = 0, size = 8), panel.spacing.x = unit(6, "mm"))
save_fig(p7, "figM3_ethiopia_holders.png", 3.0)

# ---- Fig. S1: variance split --------------------------------------------------------------
VS <- rt("variance_split") %>% mutate(round = paste(country, rl_c(country, wave))) %>% pivot_longer(c(between_EA, between_HH_within_EA, within_HH), names_to = "level", values_to = "share") %>%
  mutate(level = factor(level, c("between_EA", "between_HH_within_EA", "within_HH"), c("Between EAs", "Between households within EAs", "Within households")),
         round = factor(round, rev(unique(round))))
pS1 <- ggplot(VS, aes(100 * share, round, fill = level)) + geom_col(width = 0.75) + scale_fill_manual(values = c("grey70", "#8fb3d9", "#1f4e79"), name = NULL) +
  labs(x = "Share of variance (%)", y = NULL) + th + theme(legend.position = "top")
save_fig(pS1, "figS5_variance_split.png", 3.6)

# ---- Fig. S2: rainfall --------------------------------------------------------------------
CP <- readRDS(file.path(proc, "chirps_points.rds")); months <- colnames(CP$rain)
season <- list(Nigeria = c(4, 10, 0), Uganda = c(3, 11, 0), Ethiopia = c(6, 9, 0), Malawi = c(11, 4, 1))
HC <- readRDS(file.path(proc, "household_coords.rds")) %>% left_join(CP$pts, by = c("lon", "lat"))
yearly <- bind_rows(lapply(names(season), function(c) { s <- season[[c]]; yrs <- (2009 + s[3]):2024
  S <- sapply(yrs, function(y) rowSums(CP$rain[, months >= sprintf("%04d-%02d", y - s[3], s[1]) & months <= sprintf("%04d-%02d", y, s[2]), drop = FALSE]))
  Z <- (S - rowMeans(S)) / apply(S, 1, sd); p <- unique(HC$pid[HC$country == c])
  tibble(country = c, year = yrs, z = colMeans(Z[p, , drop = FALSE], na.rm = TRUE)) }))
RS <- rt("rainfall_series") %>% mutate(year = c(yr, w1 = 2011, w2 = 2013, w3 = 2015, w4 = 2018)[wave])
pSa <- ggplot(yearly, aes(year, z)) + geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) + geom_line(linewidth = 0.4, colour = "grey40") +
  geom_point(data = RS, aes(year, mean_z), colour = "#c55a11", size = 1.6) + facet_wrap(~country, nrow = 1) + labs(x = NULL, y = "Rainfall anomaly (SD)") + th + theme(strip.text = element_text(hjust = 0, size = 8))
pSb <- ggplot(RS, aes(factor(year), 100 * share_dry)) + geom_col(fill = "#8fb3d9", width = 0.7) + facet_wrap(~country, nrow = 1, scales = "free_x") + labs(x = NULL, y = "Locations in a dry season (%)") +
  th + theme(strip.text = element_text(hjust = 0, size = 8))
RI <- rt("rainfall_interactions") %>% filter(term %in% c("female_dry", "poor_dry")) %>% mutate(term = ifelse(term == "female_dry", "Female x dry season", "Poor x dry season"),
  country = sub(", ", "\n", country))
pSc <- ggplot(RI, aes(100 * est, country, colour = term, shape = term)) + geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_pointrange(aes(xmin = 100 * (est - 1.96 * se), xmax = 100 * (est + 1.96 * se)), position = position_dodge(0.5), size = 0.25, linewidth = 0.35) +
  scale_colour_manual(values = c("#c55a11", "grey35"), name = NULL) + scale_shape_manual(values = c(16, 15), name = NULL) + labs(x = "Change in the gap in dry seasons (pp)", y = NULL) + th + theme(legend.position = "top")
save_fig(tagged(pSa / pSb / pSc + plot_layout(heights = c(1, 0.9, 1.2))), "figM6_rainfall.png", 7.0)

# ---- Fig. S3: advice and practice in Nigeria ----------------------------------------------------
AP <- rt("advice_practice") %>% mutate(lo = ifelse(is.na(se), lo, est - 1.96 * se), hi = ifelse(is.na(se), hi, est + 1.96 * se),
  group = case_when(grepl("^same", spec) ~ "Same round, across topics", grepl("to", wave) ~ "Panel, same household", TRUE ~ "Robustness, same round"),
  lbl = paste0(c(`2012` = "2012/13", `2015` = "2015/16", `2018` = "2018/19", `2023` = "2023/24", `2012 to 2015` = "2012/13 to 2015/16", `2018 to 2023` = "2018/19 to 2023/24")[wave], ", ",
               sub("^same round, fertiliser and pest control$", "fertiliser and pest control", spec)),
  group = factor(group, c("Same round, across topics", "Panel, same household", "Robustness, same round")))
AP$lbl <- factor(AP$lbl, rev(unique(AP$lbl[order(AP$group)])))
pS3 <- ggplot(AP, aes(100 * est, lbl)) + geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_pointrange(aes(xmin = 100 * lo, xmax = 100 * hi), size = 0.2, linewidth = 0.35, colour = "#1f4e79") +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") + labs(x = "Difference in practice use with advice on the topic (percentage points)", y = NULL) + th + theme(strip.text.y = element_text(angle = 0, hjust = 0))
save_fig(pS3, "fig4_advice_practice.png", 6.0)
