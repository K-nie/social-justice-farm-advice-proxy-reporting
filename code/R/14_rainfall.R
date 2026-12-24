# Do the female and poverty gaps widen in dry seasons? (S11, Fig. S2)
# Output: tables/rainfall_interactions.csv, rainfall_series.csv

source("code/R/00_setup.R")

RF <- readRDS(file.path(proc, "household_rainfall.rds"))
norm <- function(x) { x <- as.character(x); ifelse(grepl("^[0-9]+$", x), sub("^0+", "", x), x) }
RF <- RF %>% mutate(hhid = norm(hhid)) %>% distinct(country, wave, hhid, .keep_all = TRUE)
add_rain <- function(L, cty) setNames(lapply(names(L), function(k) L[[k]] %>% mutate(hhid = norm(hhid), ea = as.character(ea)) %>%
  left_join(filter(RF, country == cty, wave == k) %>% select(hhid, rain_z, dry), by = "hhid")), names(L))

L <- list(Nigeria = add_rain(readRDS(file.path(proc, "members_nigeria.rds")), "Nigeria"),
          Uganda = add_rain(readRDS(file.path(proc, "members_uganda.rds")), "Uganda"),
          Malawi = add_rain(readRDS(file.path(proc, "members_malawi.rds")), "Malawi"))
EH <- readRDS(file.path(proc, "holders_ethiopia.rds"))
# Ethiopia 2015/16: holders carry household_id, the geovariables household_id2
id3 <- read_dta(file.path(root, "ethiopia/ess3_2015/Household/sect_cover_hh_w3.dta")) %>%
  transmute(hhid = as.character(household_id), hhid2 = as.character(household_id2)) %>% filter(hhid != "") %>% distinct(hhid, .keep_all = TRUE)
EH$w3 <- EH$w3 %>% left_join(id3, by = "hhid") %>% mutate(hhid = coalesce(hhid2, hhid)) %>% select(-hhid2)
EH <- add_rain(EH, "Ethiopia")
L[["Ethiopia, extension programme"]] <- lapply(EH, function(d) mutate(d, any = ext))
L[["Ethiopia, advisory services"]] <- lapply(EH, function(d) mutate(d, any = adv))

# Female terms: household-by-round FE with female-by-round terms (Ethiopia, with one holder in most households: EA-by-round FE).
# Poverty terms: EA-by-round FE with poor-by-round terms.
# Rainfall z is capped at +/-3; a dry season is more than one standard deviation below the location's 2009-2024 mean.
rain_models <- function(cty) {
  m <- bind_rows(lapply(names(L[[cty]]), function(k) mutate(L[[cty]][[k]], wv = k))) %>%
    filter(!is.na(rain_z), !is.na(w), !is.na(age), age >= 15, !is.na(female)) %>% mutate(y = as.numeric(any), hr = paste(wv, hhid), er = paste(wv, ea))
  zc <- pmax(pmin(m$rain_z, 3), -3); W <- model.matrix(~factor(m$wv))[, -1, drop = FALSE]
  FW <- as.data.frame(W * as.numeric(m$female)); names(FW) <- paste0("female_round", seq_len(ncol(FW)))
  r1 <- est1(m$y, cbind(data.frame(female = as.numeric(m$female), female_z = m$female * zc, female_dry = as.numeric(m$female & m$dry)), FW, abx(m$age)),
             if (grepl("^Ethiopia", cty)) m$er else m$hr, m$w, m$ea, "female x rainfall")
  p <- filter(m, !is.na(poor)); zp <- pmax(pmin(p$rain_z, 3), -3); Wp <- model.matrix(~factor(p$wv))[, -1, drop = FALSE]
  PW <- as.data.frame(Wp * as.numeric(p$poor)); names(PW) <- paste0("poor_round", seq_len(ncol(PW)))
  r2 <- est1(p$y, cbind(data.frame(poor = as.numeric(p$poor), poor_z = p$poor * zp, poor_dry = as.numeric(p$poor & p$dry), female = as.numeric(p$female)), PW, abx(p$age)),
             p$er, p$w, p$ea, "poor x rainfall")
  bind_rows(r1, r2) %>% filter(term %in% c("female_z", "female_dry", "poor_z", "poor_dry")) %>% mutate(country = cty, n = nrow(m), n_dry = sum(m$dry))
}
RI <- bind_rows(lapply(names(L), rain_models))
save_tab(RI, "rainfall_interactions")

# season totals by round for Fig. S2: mean z and share of households in a dry season
RS <- RF %>% filter(!is.na(rain_z)) %>% group_by(country, wave) %>% summarise(mean_z = mean(rain_z), share_dry = mean(dry), households = n(), .groups = "drop")
save_tab(RS, "rainfall_series")
