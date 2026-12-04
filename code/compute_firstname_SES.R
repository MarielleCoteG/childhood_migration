# Côté-Gendreau 2026
# This file computes the first-name-based SES index

# Packages we need
list_packages <- c("dplyr","stringr","readr","haven","readxl","lubridate","tidytable")

# Unload all packages to make sure functions work as expected
if (length(sessionInfo()$otherPkgs) != 0) {
  suppressWarnings(lapply(paste('package:',names(sessionInfo()$otherPkgs),sep=""),detach,character.only=TRUE,unload=TRUE))
}

installed <- list_packages %in% rownames(installed.packages())

if (any(!installed)) {
  install.packages(list_packages[!installed])
}

lapply(list_packages[!(list_packages %in% names(sessionInfo()$otherPkgs))], library, character.only = TRUE)

# Load data
mentions <- read_csv("data_modif/mentions_mod.csv", show_col_types = FALSE)
inds <- read_csv("data_modif/inds_DOB_est.csv", guess_max = 5000, show_col_types = FALSE)

unions <- read_csv("data_modif/unions_bounds_mod.csv", show_col_types = FALSE) %>% 
  select(idHusband,idWife,DateU)

# SES of unions by the number of first names they give their children

b_acts <- mentions %>% 
  filter(Type == "b", Role_revised %in% c(1,3,4), Sex %in% c("m","f"), !str_detect(fname_std,"anonyme"), !is.na(fname_std), fname_std != "") %>% 
  select(idAct, Role_revised, idInd, fname, fname_std, Sex) %>% 
  group_by(idAct, Role_revised) %>% 
  filter(dplyr::n() < 2) %>% 
  ungroup() %>% 
  mutate(fname_std = str_replace_all(fname_std,"jean baptiste","jeanbaptiste"))
  
filial_links <- b_acts %>% 
  pivot_wider(id_cols = idAct, names_from = Role_revised, values_from = idInd, names_prefix = "Role_revised") 

b_acts <- b_acts %>%
  filter(Role_revised == 1) %>% 
  left_join(rename(filial_links, idInd = Role_revised1)) %>% 
  left_join(select(inds,idInd,idFather,idMother)) %>% 
  mutate(idFather = if_else(is.na(Role_revised3) | Role_revised3 == -1, idFather, Role_revised3),
         idMother = if_else(is.na(Role_revised4) | Role_revised4 == -1, idMother,Role_revised4)) %>% 
  filter(!is.na(idFather) & idFather != -1 & !is.na(idMother) | idMother != -1) %>%
  mutate(number_fnames = as.double(str_count(fname_std, "\\w+"))) %>% 
  group_by(idFather,idMother,Sex) %>% 
  summarize(number_fnames = mean(number_fnames), n_children = dplyr::n()) %>% 
  group_by(idFather,idMother) %>% 
  summarize(index_fnames = mean(number_fnames), n_children = sum(n_children)) %>% 
  inner_join(select(unions, idFather = idHusband, idMother = idWife, DateU)) %>% 
  mutate(decade_mar = floor(year(DateU)/10)*10)

decadal_values <- b_acts %>% 
  group_by(decade_mar) %>% 
  summarize(mean = mean(index_fnames), sd = sd(index_fnames))

b_acts <- b_acts %>% 
  left_join(decadal_values) %>% 
  mutate(index_fnames_norm = (index_fnames - mean)/sd) %>% 
  filter(is.finite(index_fnames_norm)) %>% 
  write_csv("data_modif/fnames_index.csv")

rm(list = ls())
