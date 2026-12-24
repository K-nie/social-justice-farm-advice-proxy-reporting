# Malawi Integrated Household Panel Survey, 2010, 2013, 2016 and 2019.
# One record per adult member of a farm household. Recipient lists come from agriculture module T2.
# In 2019 most entries repeat one roster ID in slots two to four; those repeats are filler codes and are set to empty.
# Output: data_processed/members_malawi.rds, entries_malawi.rds, labour_malawi.rds

source("code/R/00_setup.R")

mw <- file.path(root, "malawi/ihps")
mw_read <- function(f) read_dta(file.path(mw, f))
idk <- c(`10` = "HHID", `13` = "y2_hhid", `16` = "y3_hhid", `19` = "y4_hhid")
wvar <- c(`10` = "hh_wgt", `13` = "panelweight", `16` = "panelweight_2016", `19` = "panelweight_2019")
num <- function(x) as.numeric(x)

hh_size <- function(k, a) {
  if ("hhsize" %in% names(a)) return(transmute(a, hhid = as.character(.data[[idk[[k]]]]), hs = num(hhsize)))
  mw_read(paste0("hh_mod_b_", k, ".dta")) %>% count(hhid = as.character(.data[[idk[[k]]]]), name = "hs")
}

# Asset index: first principal component of durable goods owned, an iron, tile or concrete roof,
# a cement, wood or tile floor, electricity and rooms per person.
asset_index <- function(k) {
  l <- mw_read(paste0("hh_mod_l_", k, ".dta")); f <- mw_read(paste0("hh_mod_f_", k, ".dta")); a <- mw_read(paste0("hh_mod_a_filt_", k, ".dta"))
  dur <- l %>% transmute(hhid = as.character(.data[[idk[[k]]]]), item = num(hh_l02), own = num(num(hh_l01) == 1)) %>% filter(!is.na(item)) %>%
    group_by(hhid, item) %>% summarise(own = max(own), .groups = "drop") %>% pivot_wider(names_from = item, values_from = own, values_fill = 0)
  hs <- f %>% transmute(hhid = as.character(.data[[idk[[k]]]]), roof = num(num(hh_f08) %in% 2:4), floor = num(num(hh_f09) %in% 3:5),
                        elec = num(num(hh_f19) == 1), rooms = num(hh_f10)) %>%
    left_join(hh_size(k, a), by = "hhid") %>% transmute(hhid, roof, floor, elec, rpp = rooms / hs)
  D <- inner_join(dur, hs, by = "hhid"); X <- as.matrix(D[, -1]); X[is.na(X)] <- 0; X <- X[, apply(X, 2, var) > 0, drop = FALSE]
  s <- prcomp(X, scale. = TRUE)$x[, 1]; if (cor(s, rowSums(X)) < 0) s <- -s
  tibble(hhid = D$hhid, asset = s)
}

# Recipient lists from module T2: all IDs as released, with filler repeats removed, and the first-listed ID only.
t2_lists <- function(k) {
  t <- mw_read(paste0("ag_mod_t2_", k, ".dta"))
  cv <- if (k == "19") "ag_t0b" else "ag_t0c"
  labs <- attr(t[[cv]], "labels")
  ch <- chan_label(ifelse(is.na(num(t[[cv]])), "", names(labs)[match(num(t[[cv]]), labs)]))
  s <- as.data.frame(lapply(t[, paste0("ag_t05", letters[1:4])], num)); s[s <= 0] <- NA
  filler <- !is.na(s$ag_t05b) & !is.na(s$ag_t05c) & !is.na(s$ag_t05d) & s$ag_t05b == s$ag_t05c & s$ag_t05c == s$ag_t05d
  clean <- s; clean[filler, c("ag_t05b", "ag_t05c", "ag_t05d")] <- NA
  hh <- as.character(t[[idk[[k]]]])
  long <- function(S, tag) bind_rows(lapply(seq_along(S), function(i) tibble(hhid = hh, entry = seq_along(hh), slot = i, indiv = S[[i]], ch = ch))) %>%
    filter(!is.na(indiv), !is.na(ch)) %>% mutate(list = tag)
  bind_rows(long(s, "released"), long(clean, "clean"), long(s["ag_t05a"], "first")) %>% mutate(wave = k, filler = filler[entry])
}

build_mw <- function(k) {
  a <- mw_read(paste0("hh_mod_a_filt_", k, ".dta"))
  hh <- a %>% transmute(hhid = as.character(.data[[idk[[k]]]]), w = num(.data[[wvar[[k]]]]), ea = as.character(ea_id),
                        region = if (k == "10") as.character(num(stratum)) else as.character(num(region)),
                        district = if (k == "10") substr(as.character(ea_id), 1, 3) else as.character(num(district)), rural = num(reside))
  b <- mw_read(paste0("hh_mod_b_", k, ".dta"))
  idv <- intersect(c("id_code", "hh_b01"), names(b))[1]
  # drop members recorded as having left permanently or died since the last round (hh_b06_2 = 3 or 4)
  if ("hh_b06_2" %in% names(b)) b <- filter(b, !(num(hh_b06_2) %in% c(3, 4)))
  ros <- b %>% transmute(hhid = as.character(.data[[idk[[k]]]]), indiv = num(.data[[idv]]), female = num(hh_b03) == 2, rel = num(hh_b04),
                         age = num(hh_b05a), away = num(hh_b07))
  d <- mw_read(paste0("ag_mod_d_", k, ".dta"))
  mcols <- intersect(c("ag_d01", "ag_d01_2a", "ag_d01_2b"), names(d))
  if (k != "10" && "ag_d01_1" %in% names(d) && !all(is.na(num(d$ag_d01_1))) && max(num(d$ag_d01_1), na.rm = TRUE) > 2) mcols <- c(mcols, "ag_d01_1")
  plot_id <- intersect(c("plotid", "ag_d00"), names(d))[1]
  mg <- d %>% transmute(hhid = as.character(.data[[idk[[k]]]]), plot = paste(if ("gardenid" %in% names(d)) gardenid else "", .data[[plot_id]]),
                        across(all_of(mcols), num)) %>%
    pivot_longer(all_of(mcols), values_to = "indiv") %>% filter(!is.na(indiv), indiv > 0) %>% distinct(hhid, plot, indiv) %>%
    group_by(hhid, plot) %>% mutate(nman = n()) %>% ungroup() %>%
    group_by(hhid, indiv) %>% summarise(nplots = n(), sole = any(nman == 1), .groups = "drop")
  resp <- d %>% group_by(hhid = as.character(.data[[idk[[k]]]])) %>% summarise(resp = mode1(num(ag_d02)), .groups = "drop")
  farm <- unique(as.character(d[[idk[[k]]]]))

  L <- t2_lists(k)
  flag <- function(tag) L %>% filter(list == tag) %>% distinct(hhid, indiv) %>% mutate(v = TRUE)
  wide <- L %>% filter(list == "clean", ch %in% CH) %>% distinct(hhid, indiv, ch) %>% mutate(v = TRUE) %>%
    pivot_wider(names_from = ch, values_from = v, values_fill = FALSE)

  m <- ros %>% filter(hhid %in% farm, !is.na(age), age >= 15) %>%
    left_join(hh, by = "hhid") %>% left_join(mg, by = c("hhid", "indiv")) %>% left_join(resp, by = "hhid") %>%
    left_join(rename(flag("clean"), any = v), by = c("hhid", "indiv")) %>%
    left_join(rename(flag("released"), any_orig = v), by = c("hhid", "indiv")) %>%
    left_join(rename(flag("first"), any_first = v), by = c("hhid", "indiv")) %>%
    left_join(wide, by = c("hhid", "indiv")) %>% left_join(asset_index(k), by = "hhid") %>%
    mutate(across(c(any, any_orig, any_first, any_of(CH)), ~ .x %in% TRUE), manager = !is.na(nplots), nplots = coalesce(nplots, 0L),
           sole = sole %in% TRUE, joint = manager & !sole, wave = k, is_resp = !is.na(resp) & indiv == resp)
  for (c in setdiff(CH, names(m))) m[[c]] <- FALSE
  hw <- inner_join(asset_index(k), select(hh, hhid, w), by = "hhid") %>% filter(!is.na(w))   # poorest 40% of all panel households
  m$poor <- m$asset <= wq(hw$asset, hw$w, 0.4)
  head_id <- m %>% filter(rel == 1) %>% distinct(hhid, hid = indiv)
  m <- m %>% left_join(head_id, by = "hhid") %>%
    mutate(resp_female = female[match(paste(hhid, resp), paste(hhid, indiv))], resp_head = resp == hid) %>% select(-hid)

  # Plot labour (days) by each member in the rainy season, for the labour controls.
  # Each block of the labour roster holds a member ID, weeks worked and days per week.
  blocks <- list()
  for (g in c("42", "43", "44")) {
    if (any(grepl(paste0("^ag_d", g, "a[0-9]+$"), names(d)))) {               # 2016 and 2019: ag_d42a1, ag_d42b1, ag_d42c1, ...
      for (i in sub(paste0("^ag_d", g, "a"), "", grep(paste0("^ag_d", g, "a[0-9]+$"), names(d), value = TRUE)))
        blocks[[length(blocks) + 1]] <- paste0("ag_d", g, c("a", "b", "c"), i)
    } else {                                                                   # 2010 and 2013: ag_d42a-d, ag_d42e-h, ...
      lt <- sub(paste0("^ag_d", g), "", grep(paste0("^ag_d", g, "[a-z]$"), names(d), value = TRUE))
      for (st in seq(1, length(lt) - 2, by = 4)) blocks[[length(blocks) + 1]] <- paste0("ag_d", g, lt[st:(st + 2)])
    }
  }
  lab <- bind_rows(lapply(blocks, function(v) tibble(hhid = as.character(d[[idk[[k]]]]), indiv = num(d[[v[1]]]), weeks = num(d[[v[2]]]), dpw = num(d[[v[3]]])))) %>%
    filter(!is.na(indiv), indiv > 0) %>% mutate(days = coalesce(weeks, 0) * coalesce(dpw, 0)) %>%
    group_by(hhid, indiv) %>% summarise(days = sum(days), .groups = "drop") %>% mutate(wave = k)
  list(m = m, entries = L, labour = lab)
}

MWb <- lapply(names(idk), build_mw); names(MWb) <- names(idk)
saveRDS(lapply(MWb, `[[`, "m"), file.path(proc, "members_malawi.rds"))
saveRDS(lapply(MWb, `[[`, "entries"), file.path(proc, "entries_malawi.rds"))
saveRDS(bind_rows(lapply(MWb, `[[`, "labour")), file.path(proc, "labour_malawi.rds"))
