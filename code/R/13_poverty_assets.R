# Asset index against consumption poverty in Nigeria 2018/19 and Uganda 2011/12 and 2013/14 (S18).
# The index is the first principal component of durable-goods ownership, as in Malawi but without dwelling items.
# Output: tables/asset_vs_consumption.csv

source("code/R/00_setup.R")
num <- function(x) suppressWarnings(as.numeric(as.character(x)))

own <- list(
  Nigeria_2018 = read_dta(file.path(root, "nigeria/ghsp_w4/sect5_plantingw4.dta")) %>% transmute(hhid = as.character(num(hhid)), item = num(item_cd), own = num(s5q1a) == 1),
  Uganda_2011  = read_dta(file.path(root, "uganda/unps_2011/GSEC14.dta")) %>% transmute(hhid = as.character(HHID), item = num(h14q2), own = num(h14q3) == 1),
  Uganda_2013  = read_dta(file.path(root, "uganda/unps_2013/Stata/GSEC14A.dta")) %>% transmute(hhid = gsub("\\D", "", as.character(hhid)), item = num(h14q2), own = num(h14q3) == 1))

asset_index <- function(o) {
  W <- o %>% filter(!is.na(item)) %>% group_by(hhid, item) %>% summarise(own = as.numeric(any(own %in% TRUE)), .groups = "drop") %>%
    pivot_wider(names_from = item, values_from = own, values_fill = 0)
  X <- as.matrix(W[, -1]); X <- X[, apply(X, 2, sd) > 0, drop = FALSE]
  pc <- prcomp(X, scale. = TRUE)$x[, 1]
  if (cor(pc, rowSums(X)) < 0) pc <- -pc
  tibble(hhid = W$hhid, asset = pc)
}

MB <- list(Nigeria_2018 = readRDS(file.path(proc, "members_nigeria.rds"))[["2018"]],
          Uganda_2011 = readRDS(file.path(proc, "members_uganda.rds"))[["2011"]], Uganda_2013 = readRDS(file.path(proc, "members_uganda.rds"))[["2013"]])

AV <- bind_rows(lapply(names(MB), function(s) {
  m <- MB[[s]] %>% mutate(hhid = gsub("\\D", "", as.character(hhid)), ea = as.character(ea)) %>% left_join(asset_index(own[[s]]), by = "hhid")
  hh <- m %>% group_by(hhid) %>% summarise(w = first(w), asset = first(asset), poor = first(poor), .groups = "drop") %>% filter(!is.na(w), !is.na(asset), !is.na(poor))
  cut <- wq(hh$asset, hh$w, 0.4); hh$poor_asset <- hh$asset <= cut
  po <- wm(hh$poor == hh$poor_asset, hh$w); pa <- wm(hh$poor, hh$w); pb <- wm(hh$poor_asset, hh$w); pe <- pa * pb + (1 - pa) * (1 - pb)
  m <- m %>% left_join(select(hh, hhid, poor_asset), by = "hhid") %>% filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(poor), !is.na(poor_asset))
  fit <- function(p, tag) est1(as.numeric(m$any), cbind(data.frame(poor = as.numeric(p), female = as.numeric(m$female)), abx(m$age)), m$ea, m$w, m$ea, tag) %>% filter(term == "poor")
  bind_rows(fit(m$poor, "consumption"), fit(m$poor_asset, "asset index")) %>%
    mutate(survey = s, agreement = po, kappa = (po - pe) / (1 - pe), households = nrow(hh))
})) %>% select(-term)
save_tab(AV, "asset_vs_consumption")
