# Ethiopia: holders reached by the extension programme and by advisory services (S9, Fig. 7).
# Output: tables/ethiopia_holders.csv

source("code/R/00_setup.R")

EH <- readRDS(file.path(proc, "holders_ethiopia.rds"))
lab <- c(w1 = "2011/12", w2 = "2013/14", w3 = "2015/16", w4 = "2018/19")

ET <- bind_rows(lapply(names(EH), function(k) {
  d <- filter(EH[[k]], !is.na(w), !is.na(poor), age >= 15)
  bind_rows(lapply(c("ext", "adv"), function(o) {
    dd <- filter(d, !is.na(.data[[o]]))
    est1(as.numeric(dd[[o]]), cbind(data.frame(female = as.numeric(dd$female), poor = as.numeric(dd$poor)), abx(dd$age)), dd$ea, dd$w, dd$ea, o) %>%
      filter(term %in% c("female", "poor")) %>%
      mutate(outcome = c(ext = "Extension programme", adv = "Advisory services")[[o]], round = lab[[k]], holders = nrow(dd),
             reach_female = wm(as.numeric(dd[[o]][dd$female]), dd$w[dd$female]), reach_male = wm(as.numeric(dd[[o]][!dd$female]), dd$w[!dd$female]))
  }))
})) %>% select(-spec)
save_tab(ET, "ethiopia_holders")
