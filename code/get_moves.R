# Côté-Gendreau 2026
# This file makes lists of individual and family moves
## with variables that indicate whether it is a new location or not in the family history

# Packages we need
list_packages <- c("dplyr","readr","tidytable","lubridate")

# Unload all packages to make sure functions work as expected
if (length(sessionInfo()$otherPkgs) != 0) {
  suppressWarnings(lapply(paste('package:',names(sessionInfo()$otherPkgs),sep=""),detach,character.only=TRUE,unload=TRUE))
}

installed <- list_packages %in% rownames(installed.packages())

if (any(!installed)) {
  install.packages(list_packages[!installed])
}

lapply(list_packages[!(list_packages %in% names(sessionInfo()$otherPkgs))], library, character.only = TRUE)

# Download necessary data

unions_bounds <- read_csv("data_modif/unions_bounds_mod.csv", show_col_types = FALSE)

inds <- read_csv("data_modif/inds_DOB_est.csv", guess_max = 5000, show_col_types = FALSE) %>% 
  filter(idInd %in% unions_bounds$idHusband | idInd %in% unions_bounds$idWife) %>% 
  select(idInd,idFather,idMother,DOB,DOB_mean,DateU_first,DOD,Sex)

intervals_i <- read_csv("register/intervals_i_clean.csv", show_col_types = FALSE)

dist_matrix <- read_csv("data_modif/dist_matrix.csv", show_col_types = FALSE) %>% 
  pivot_longer(cols = -Par_A, names_to = "Par_B", values_to = "distance") %>% 
  mutate_all(~as.numeric(.x))

# INDIVIDUAL MOVES

intervals_i <- intervals_i %>% 
  group_by(idI) %>% 
  mutate(CodeLocation_before = lag(CodeLocation),
         CodeLocation_after = lead(CodeLocation),
         Date_last_before = lag(Date_last)) %>% 
  ungroup()

# Get whether new location in own life, parent life, grandparent life

intervals_i <- intervals_i %>% 
  dplyr::left_join(inds %>% select(-Sex), join_by(idI == idInd)) %>% 
  dplyr::left_join(inds %>% filter(Sex == "m") %>% 
                     select(idInd, idPGF = idFather, idPGM = idMother),
                   join_by(idFather == idInd)) %>% 
  dplyr::left_join(inds %>% filter(Sex == "f") %>% 
                     select(idInd, idMGF = idFather, idMGM = idMother),
                   join_by(idMother == idInd)) %>% 
  group_by(idI,CodeLocation) %>% 
  mutate(new_loc_own = if_else(row_number() >= 2, 0, 1)) %>% 
  ungroup()

intervals_i <- intervals_i %>% 
  mutate(idInt = row_number())

intervals_i_long <- intervals_i %>%
  pivot_longer(cols = c(idFather, idMother, idPGF, idPGM, idMGF, idMGM),
               names_to = "relation", values_to = "idAsc",
               names_prefix = "id") %>% 
  select(idInt, idI, CodeLocation, Date_last_before, relation, idAsc)

intervals_i_anc <- intervals_i_long %>%
  dplyr::left_join(intervals_i %>% select(idI, CodeLocation, Date_first_asc = Date_first),
                   join_by(idAsc == idI, CodeLocation, Date_last_before > Date_first_asc),
                   multiple = "first") %>% 
  mutate(new_loc_asc = if_else(is.na(Date_first_asc), 1, 0)) %>% 
  select(idInt, relation, new_loc_asc) %>% 
  pivot_wider(names_from = relation, values_from = new_loc_asc, values_fill = 1, 
              names_glue = "new_loc_{relation}") %>% 
  mutate(new_loc_p = pmin(new_loc_Father,new_loc_Mother),
         new_loc_gp = pmin(new_loc_PGF,new_loc_PGM,new_loc_MGF,new_loc_MGM),
         new_loc_asc = pmin(new_loc_p,new_loc_gp))

intervals_i <- intervals_i %>% 
  left_join(intervals_i_anc)

# Get moves

moves_i <- intervals_i %>% 
  mutate(childhood_lead = lead(childhood),
         adulthood_lead = lead(adulthood),
         childhood_move = if_else(childhood == 1 & childhood_lead == 1,1,0),
         premarital_move = if_else(childhood == 1 & adulthood_lead == 1, 1, 0),
         adulthood_move = if_else(adulthood == 1 & adulthood_lead == 1,1,0),
         new_loc_own = lead(new_loc_own),
         new_loc_p = lead(new_loc_p),
         new_loc_gp = lead(new_loc_gp),
         new_loc_asc = lead(new_loc_asc)) %>% 
  filter(!is.na(CodeLocation_after)) %>% 
  mutate(Date_move = Date_to) %>% 
  select(idI, Par_A = CodeLocation, Par_B = CodeLocation_after, Date_move, childhood_move, adulthood_move, premarital_move,
         new_loc_own, new_loc_p, new_loc_gp, new_loc_asc) %>%
  left_join(select(dist_matrix,distance,Par_A,Par_B)) %>% 
  write_csv("register/moves_i.csv")

rm(list = ls())
