# Ethiopia Socioeconomic Survey, 2011/12, 2013/14, 2015/16 and 2018/19.
# One record per land holder. Each holder reports their own extension contact (post-planting section 7).
# Output: data_processed/holders_ethiopia.rds

source("code/R/00_setup.R")

ed <- c(w1 = "ethiopia/ess1_2011", w2 = "ethiopia/ess2_2013", w3 = "ethiopia/ess3_2015", w4 = "ethiopia/ess4_2018")
et_read <- function(k, stem) read_dta(list.files(file.path(root, ed[[k]]), paste0("^", stem, "_", k, "\\.dta$"), recursive = TRUE, full.names = TRUE)[1])
num <- function(x) as.numeric(x)

build_et <- function(k) {
  hid <- if (k == "w2") "household_id2" else "household_id"; eid <- if (k == "w2") "ea_id2" else "ea_id"
  wv <- c(w1 = "pw", w2 = "pw2", w3 = "pw_w3", w4 = "pw_w4")[[k]]
  s7 <- et_read(k, "sect7_pp")
  q_ext <- if (k == "w4") "s7q04" else "pp_s7q04"
  q_adv <- if (k == "w4") "s7q09" else "pp_s7q08"
  h <- s7 %>% transmute(holder_id = as.character(holder_id), hhid = as.character(.data[[hid]]), ea = as.character(.data[[eid]]),
    region = as.character(num(saq01)), w = num(.data[[wv]]), ext = num(.data[[q_ext]]) == 1,
    adv = num(.data[[q_adv]]) == 1)   # in 2018/19 the label reads "Do you not get advisory services?", but the reasons question follows a 2, so 1 means yes
  h <- h %>% mutate(ok = !is.na(ext) & !is.na(adv)) %>% filter(ok)

  # the holder is the roster member whose individual ID equals the holder number
  s1 <- et_read(k, "sect1_pp")
  iv <- if (k == "w4") "s1q00" else "pp_s1q00"; nv <- if (k == "w4") "saq09" else "pp_saq07"
  sv <- if (k == "w4") "s1q03" else "pp_s1q03"; av <- if (k == "w4") "s1q02" else "pp_s1q02"
  hold <- s1 %>% filter(num(.data[[iv]]) == num(.data[[nv]])) %>%
    transmute(holder_id = as.character(holder_id), female = num(.data[[sv]]) == 2, age = num(.data[[av]])) %>% distinct(holder_id, .keep_all = TRUE)

  cons <- et_read(k, "cons_agg") %>% distinct(.data[[hid]], .keep_all = TRUE) %>% transmute(hhid = as.character(.data[[hid]]), welfare = num(nom_totcons_aeq), wc = num(.data[[wv]]))
  cut <- with(filter(cons, !is.na(welfare), !is.na(wc)), wq(welfare, wc, 0.4))
  h %>% left_join(hold, by = "holder_id") %>% left_join(select(cons, hhid, welfare), by = "hhid") %>%
    mutate(poor = welfare <= cut, wave = k) %>% filter(!is.na(female), !is.na(age))
}

EH <- lapply(names(ed), build_et); names(EH) <- names(ed)
saveRDS(EH, file.path(proc, "holders_ethiopia.rds"))
