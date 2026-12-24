# Checks on the recipient lists: slot caps and repeated IDs (S1), Malawi codings (S2),
# Nigeria first-listed member (S3) and who is listed first by who answered (S15).
# Output: tables/recipient_cap_audit.csv, malawi_codings.csv, nigeria_first_listed.csv, first_listed_by_respondent.csv

source("code/R/00_setup.R")

cty <- c(Nigeria = "nigeria", Malawi = "malawi", Uganda = "uganda", Tanzania = "tanzania")
E <- lapply(cty, function(f) readRDS(file.path(proc, paste0("entries_", f, ".rds"))))
L <- lapply(cty, function(f) readRDS(file.path(proc, paste0("members_", f, ".rds"))))
key <- function(e) setdiff(names(e), c("slot", "indiv", "ch", "filler", "list", "wave", "visit"))
# Nigeria asks about advice at both visits; the list checks use the post-planting visit, which carries the full source list
E$Nigeria <- lapply(E$Nigeria, function(e) filter(e, visit == "planting"))

# ---- S1: slots per source, entries at the cap, repeated IDs ------------------
cap_slots <- list(Nigeria = c(`2012` = 4, `2015` = 4, `2018` = 6, `2023` = 3), Malawi = c(`10` = 4, `13` = 4, `16` = 4, `19` = 4),
                  Uganda = c(`2010` = 4, `2011` = 4, `2013` = 4, `2018` = 3), Tanzania = c(`2019` = 4))   # from the questionnaires
S1 <- bind_rows(lapply(names(E), function(c) bind_rows(lapply(names(E[[c]]), function(k) {
  e <- E[[c]][[k]]; if ("list" %in% names(e)) e <- filter(e, list == "released")
  e <- filter(e, !is.na(indiv), indiv > 0)
  g <- e %>% group_by(across(all_of(key(e)))) %>% summarise(nid = n(), dup = any(duplicated(indiv)),
    filler = n() == 4 && n_distinct(indiv[slot > 1]) == 1, .groups = "drop")
  cap <- cap_slots[[c]][[k]]
  tibble(country = c, wave = k, cap = cap, entries = nrow(g), share_at_cap = mean(g$nid >= cap), share_dup_ids = mean(g$dup),
         share_two_plus = mean(g$nid >= 2), share_filler = mean(g$filler), mean_ids = mean(g$nid))
}))))
save_tab(S1, "recipient_cap_audit")

# ---- member-level gap models under a given outcome ---------------------------
gap_models <- function(m, y, coding, cty, k) {
  m <- m %>% mutate(hhid = as.character(hhid), ea = as.character(ea)) %>% filter(!is.na(w), !is.na(age), age >= 15, !is.na(female), !is.na(rel))
  m$y <- as.numeric(m[[y]]); out <- list()
  out[[1]] <- est1(m$y, cbind(data.frame(female = as.numeric(m$female)), abx(m$age)), m$hhid, m$w, m$ea, "female vs male")
  out[[2]] <- est1(m$y, cbind(roles(m), abx(m$age)), m$hhid, m$w, m$ea, "wife vs husband")
  if (any(!is.na(m$resp_female))) for (g in c(FALSE, TRUE)) {
    d <- filter(m, !is.na(resp_female), resp_female == g)
    if (n_distinct(d$hhid) >= 60) out[[length(out) + 1]] <- est1(d$y, cbind(roles(d), abx(d$age)), d$hhid, d$w, d$ea,
                                                                   paste0("wife vs husband, ", ifelse(g, "woman", "man"), " answered"))
  }
  bind_rows(out) %>% filter(term %in% c("female", "wife")) %>% mutate(country = cty, wave = k, coding = coding)
}

# ---- S2: Malawi under the released, cleaned and first-listed codings ---------
S2 <- bind_rows(lapply(names(L$Malawi), function(k) { m <- L$Malawi[[k]]
  bind_rows(gap_models(m, "any_orig", "coding in the released data", "Malawi", k), gap_models(m, "any", "filler values removed", "Malawi", k),
            gap_models(m, "any_first", "first-listed only", "Malawi", k)) }))
save_tab(S2, "malawi_codings")

# ---- S3: Nigeria with the first-listed member only ---------------------------
S3 <- bind_rows(lapply(names(L$Nigeria), function(k) {
  e <- filter(E$Nigeria[[k]], !is.na(indiv), indiv > 0, ch != "Fishery")
  first <- e %>% group_by(across(all_of(key(e)))) %>% slice_min(slot, n = 1, with_ties = FALSE) %>% ungroup() %>% distinct(hhid, indiv) %>% mutate(any_first = 1)
  m <- L$Nigeria[[k]] %>% left_join(first, by = c("hhid", "indiv")) %>% mutate(any_first = coalesce(any_first, 0))
  bind_rows(gap_models(m, "any", "coding in the released data", "Nigeria", k), gap_models(m, "any_first", "first-listed only", "Nigeria", k))
}))
save_tab(S3, "nigeria_first_listed")

# ---- S15: who is listed first, by who answered -------------------------------
S15 <- bind_rows(lapply(c("Malawi", "Nigeria"), function(c) bind_rows(lapply(names(E[[c]]), function(k) {
  m <- L[[c]][[k]]; if (all(is.na(m$resp))) return(NULL)
  e <- E[[c]][[k]]; if ("list" %in% names(e)) e <- filter(e, list == "released")
  hh <- m %>% group_by(hhid) %>% summarise(resp = first(resp), resp_female = first(resp_female), w = first(w), ea = first(ea),
    head = first(indiv[rel == 1]), .groups = "drop") %>% filter(!is.na(resp), !is.na(resp_female))
  wives <- m %>% filter(rel == 2, female) %>% distinct(hhid, indiv) %>% mutate(is_wife = TRUE)
  f <- e %>% filter(!is.na(indiv), indiv > 0) %>% group_by(across(all_of(key(e)))) %>% slice_min(slot, n = 1, with_ties = FALSE) %>% ungroup() %>%
    inner_join(hh, by = "hhid") %>% left_join(wives, by = c("hhid", "indiv")) %>%
    mutate(first_resp = indiv == resp, first_head = !is.na(head) & indiv == head, first_wife = coalesce(is_wife, FALSE))
  f %>% group_by(resp_female) %>% summarise(entries = n(), first_is_respondent = wm(first_resp, w), first_is_head = wm(first_head, w),
    first_is_wife = wm(first_wife, w), .groups = "drop") %>% mutate(country = c, wave = k)
}))))
save_tab(S15, "first_listed_by_respondent")
