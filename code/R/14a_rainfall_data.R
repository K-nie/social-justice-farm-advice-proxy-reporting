# Growing-season rainfall at each household's (offset) location from CHIRPS v2.0 monthly totals.
# Needs data/raw/spatial/chirps/chirps-v2.0.YYYY.MM.tif.gz for 2009-2024 and each survey's household geovariables file.
# Output: data_processed/household_coords.rds, chirps_points.rds, household_rainfall.rds

source("code/R/00_setup.R")
num <- function(x) suppressWarnings(as.numeric(as.character(x)))

geo <- list(
  Nigeria = list(`2012` = c("nigeria/ghsp_w2/Geodata Wave 2/NGA_HouseholdGeovars_Y2.dta", "hhid", "LAT_DD_MOD", "LON_DD_MOD"),
                 `2015` = c("nigeria/ghsp_w3/NGA_HouseholdGeovars_Y3.dta", "hhid", "LAT_DD_MOD", "LON_DD_MOD"),
                 `2018` = c("nigeria/ghsp_w4/nga_householdgeovars_y4.dta", "hhid", "lat_dd_mod", "lon_dd_mod"),
                 `2023` = c("nigeria/ghsp_w5/nga_householdgeovariables_y5.dta", "hhid", "lat_mod", "lon_mod")),
  Malawi  = list(`10` = c("malawi/ihps/HouseholdGeovariables_IHS3_Rerelease_10.dta", "HHID", "lat_modified", "lon_modified"),
                 `13` = c("malawi/ihps/HouseholdGeovariables_IHPS_13.dta", "y2_hhid", "LAT_DD_MOD", "LON_DD_MOD"),
                 `16` = c("malawi/ihps/HouseholdGeovariablesIHPSY3.dta", "y3_hhid", "lat_modified", "lon_modified"),
                 `19` = c("malawi/ihps/householdgeovariables_y4.dta", "y4_hhid", "lat_mod", "lon_mod")),
  Uganda  = list(`2010` = c("uganda/unps_2010/UNPS_Geovars_1011.dta", "HHID", "lat_mod", "lon_mod"),
                 `2011` = c("uganda/unps_2011/UNPS_Geovars_1112.dta", "HHID", "lat_mod", "lon_mod"),
                 `2013` = c("uganda/unps_2013/unps_geovars_2013_14.dta", "hhid", "pub_lat_mod", "pub_lon_mod"),
                 `2018` = c("uganda/unps_2018/unps_geovars_2018_19.dta", "hhid", "pub_lat_mod", "pub_lon_mod")),
  Ethiopia = list(w1 = c("ethiopia/ess1_2011/Pub_ETH_HouseholdGeovariables_Y1.dta", "household_id", "LAT_DD_MOD", "LON_DD_MOD"),
                  w2 = c("ethiopia/ess2_2013/Pub_ETH_HouseholdGeovars_Y2.dta", "household_id2", "lat_dd_mod", "lon_dd_mod"),
                  w3 = c("ethiopia/ess3_2015/Geovariables/ETH_HouseholdGeovars_y3.dta", "household_id2", "lat_dd_mod", "lon_dd_mod"),
                  w4 = c("ethiopia/ess4_2018/ETH_HouseholdGeovariables_Y4.dta", "household_id", "lat_mod", "lon_mod")))

# growing season of each survey's farm round (first and last month, inclusive)
season <- list(Nigeria = c(4, 10, 0), Uganda = c(3, 11, 0), Ethiopia = c(6, 9, 0), Malawi = c(11, 4, 1))   # Malawi runs November to April
round_year <- c(`2012` = 2012, `2015` = 2015, `2018` = 2018, `2023` = 2023, `10` = 2010, `13` = 2013, `16` = 2016, `19` = 2019,
                `2010` = 2010, `2011` = 2011, `2013` = 2013, w1 = 2011, w2 = 2013, w3 = 2015, w4 = 2018)

clean_id <- function(x, c, k) { x <- as.character(x); if (c == "Uganda" && k == "2013") as.character(num(gsub("\\D", "", x))) else if (c %in% c("Nigeria", "Malawi") && k %in% c("2012", "2015", "2018", "2023", "10")) as.character(num(x)) else x }
coords <- bind_rows(lapply(names(geo), function(c) bind_rows(lapply(names(geo[[c]]), function(k) { g <- geo[[c]][[k]]
  read_dta(file.path(root, g[1])) %>% transmute(country = c, wave = k, hhid = clean_id(.data[[g[2]]], c, k), lat = num(.data[[g[3]]]), lon = num(.data[[g[4]]])) %>%
    filter(!is.na(hhid), hhid != "NA", !is.na(lat), !is.na(lon)) %>% distinct(hhid, .keep_all = TRUE) }))))
saveRDS(coords, file.path(proc, "household_coords.rds"))

# ---- monthly CHIRPS totals at each distinct location --------------------------
pts <- coords %>% distinct(lon, lat) %>% mutate(pid = row_number())
months <- format(seq(as.Date("2009-01-01"), as.Date("2024-12-01"), by = "month"), "%Y-%m")
tmp <- tempfile(); dir.create(tmp)
RAIN <- sapply(months, function(m) {
  gz <- file.path(root, "spatial/chirps", paste0("chirps-v2.0.", sub("-", ".", m), ".tif.gz")); tif <- file.path(tmp, "m.tif")
  con <- gzfile(gz, "rb"); writeBin(readBin(con, "raw", 1e9), tif); close(con)
  v <- terra::extract(terra::rast(tif), as.matrix(pts[, c("lon", "lat")]))[, 1]; ifelse(v < 0, NA, v)
})
saveRDS(list(pts = pts, rain = RAIN), file.path(proc, "chirps_points.rds"))

# ---- season totals, standardised against 2009-2024 at each location ----------
season_total <- function(y, s) { a <- sprintf("%04d-%02d", y - s[3], s[1]); b <- sprintf("%04d-%02d", y, s[2]); i <- which(months >= a & months <= b)
  if (a < min(months) || b > max(months)) return(rep(NA_real_, nrow(RAIN))); rowSums(RAIN[, i, drop = FALSE]) }
RF <- bind_rows(lapply(names(season), function(c) {
  s <- season[[c]]; yrs <- (2009 + s[3]):2024; S <- sapply(yrs, season_total, s = s)
  z <- (S - rowMeans(S, na.rm = TRUE)) / apply(S, 1, sd, na.rm = TRUE)
  coords %>% filter(country == c) %>% left_join(pts, by = c("lon", "lat")) %>%
    mutate(rain = S[cbind(pid, match(round_year[wave], yrs))], rain_z = z[cbind(pid, match(round_year[wave], yrs))], dry = rain_z < -1)
}))
saveRDS(RF, file.path(proc, "household_rainfall.rds"))
