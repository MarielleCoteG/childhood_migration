# Côté-Gendreau 2026
# This file applies sample restrictions and builds the data

# Packages we need
list_packages <- c("dplyr","tidyr","extrafont", "ggplot2", "readr", "readxl", "tidytable","lubridate","geosphere","Matrix","lme4", "performance", "splines")

# Unload all packages to make sure functions work as expected
if (length(sessionInfo()$otherPkgs) != 0) {
  suppressWarnings(lapply(paste('package:',names(sessionInfo()$otherPkgs),sep=""),detach,character.only=TRUE,unload=TRUE))
}

installed <- list_packages %in% rownames(installed.packages())

if (any(!installed)) {
  install.packages(list_packages[!installed])
}

lapply(list_packages[!(list_packages %in% names(sessionInfo()$otherPkgs))], library, character.only = TRUE)

theme_set(theme_linedraw(base_family = 'Arial', base_size = 14) + 
            theme(text = element_text(color = "black"),
                  axis.text.x = element_text(size = 10),
                  axis.title = element_text(size = 14),
                  plot.margin = unit(c(0,0,0,0), "lines"),
                  panel.grid = element_blank(),
                  plot.title = element_text(hjust = 0.5, size = 14)))

# Load data

inds <- read_csv("data_modif/inds_DOB_est.csv", guess_max = 5000,
                 show_col_types = FALSE) 
unions <- read_csv("data_modif/unions_bounds_mod.csv",
                   show_col_types = FALSE) %>% 
  select(idHusband,idWife,DateU)
inds <- inds %>% 
  filter(idInd %in% unions$idHusband | idInd %in% unions$idWife) %>% 
  select(idInd,idFather,idMother,DOB,DOB_mean,flag_DOB_est,
         DOB_min,DOB_max,DateU_first,DateM1,DateMP,QualityDateMP,
         flag_DOD_est,DOD,Sex,Ill_imp,
         Immigrant,OutOfPop,Emigrant,nsibs_em,nsibs_em_sex,brank_em,brank_em_sex)
intervals_i <- read_csv("register/intervals_i_clean.csv",
                        show_col_types = FALSE)
moves_i <- read_csv("register/moves_i.csv",
                    show_col_types = FALSE) 
dist_matrix <- read_csv("data_modif/dist_matrix.csv",
                        show_col_types = FALSE) %>% 
  gather("Par_B", "distance", -Par_A) %>% 
  mutate_all(~as.numeric(.x))
unions_long <- unions %>% 
  rename(idI = idHusband, idSpouse = idWife) %>% 
  rbind(unions %>% rename(idI = idWife, idSpouse = idHusband))

SES_index <- read_csv("data_modif/fnames_index.csv",
                      show_col_types = FALSE)

parishes <- read_csv("data_modif/parishes.csv",
                     show_col_types = FALSE)

# All individuals who show up outside of Quebec
inds_not_in_qc <- intervals_i %>% 
  left_join(select(parishes,CodeLocation,province_state), by = "CodeLocation") %>% 
  filter(province_state != "Québec") %>%
  distinct(idI)

# Get last parishes of premarital residence
par_premar <- intervals_i %>%
  left_join(select(inds,idI = idInd, DateM1), by = "idI") %>% 
  filter(Date_from < DateM1 - ddays(1)) %>% 
  arrange(desc(Date_from)) %>% 
  distinct(idI, .keep_all = T)

moves_i <- moves_i %>% 
  inner_join(select(parishes %>% filter(province_state == "Québec"),Par_A=CodeLocation), by = "Par_A") %>% 
  inner_join(select(parishes %>% filter(province_state == "Québec"),Par_B=CodeLocation), by = "Par_B")

inds <- inds %>% 
  left_join(select(par_premar,idInd=idI,Par_premarital=CodeLocation), by = "idInd") %>% 
  left_join(slice_head(intervals_i, n = 1, .by = idI) |> select(idI, left), by = c("idInd" = "idI")) |>
  left_join(slice_tail(intervals_i, n = 1, .by = idI) |> select(idI, end_obs = Date_to), by = c("idInd" = "idI")) |>
  mutate(age_last_obs = time_length(end_obs - DOB, "years"),
         flag_50 = if_else(age_last_obs >= time_length(dyears(50) - ddays(1), "years"),1,0),
         flag_40 = if_else(age_last_obs >= time_length(dyears(40) - ddays(1), "years"),1,0)) %>% 
  left_join(select(unions,DateU_parents = DateU, idFather = idHusband, idMother = idWife), by = c("idFather","idMother")) %>% 
  left_join(select(SES_index, index_fnames_norm, idFather, idMother), by = c("idFather","idMother")) %>% 
  mutate(year_DOB = year(DOB),
         year_DOB2 = year_DOB**2, 
         age_at_M1 = DateM1 - DOB)

n_children_f <- inds %>% 
  mutate(idParent = idFather) %>% 
  group_by(idParent) %>% 
  summarize(n = n())

n_children_m <- inds %>% 
  mutate(idParent = idMother) %>% 
  group_by(idParent) %>% 
  summarize(n = n())

n_children <- bind_rows(n_children_f,n_children_m)

inds <- inds %>% 
  filter(idInd %in% unions$idHusband | idInd %in% unions$idWife) %>% 
  filter(Ill_imp != 1) %>% 
  filter(idFather != -1 & idMother != -1) %>% 
  filter(year(DateM1) <= 1861) %>% 
  filter(Immigrant != 1, OutOfPop != 1)

# Check who is found outside of Quebec
ontario <- intervals_i %>% 
  left_join(select(parishes,CodeLocation,province_state),by = "CodeLocation") %>% 
  filter(province_state == "Ontario") %>%
  distinct(idI) %>% 
  pull(idI)

nb <- intervals_i %>% 
  left_join(select(parishes,CodeLocation,province_state),by = "CodeLocation") %>% 
  filter(province_state == "Nouveau-Brunswick") %>%
  distinct(idI) %>% 
  pull(idI)

us <- intervals_i %>% 
  left_join(select(parishes,CodeLocation,province_state),by = "CodeLocation") %>% 
  filter(province_state %in% c("Alabama","Illinois","Indiana","Michigan",
                               "Mississippi","Missouri","New York",
                               "Pennsylvanie","Vermont")) %>%
  distinct(idI) %>% 
  pull(idI)

# How many people are excluded because they emigrate?
print("Proportions of nonimmigrant, ever-married people excluded because they were observed outside of Quebec or are known to have emigrated:")
print(inds %>% 
  mutate(ontario = idInd %in% ontario,
         nb = idInd %in% nb,
         us = idInd %in% us,
         emig = Emigrant & if_all(c(ontario,nb,us), ~.x == 0)) %>% 
  filter(DOB < ymd(18120101)) %>% 
  summarize(Ontario = mean(ontario), New_Brunswick = mean(nb), US = mean(us), Other_Known_Emigrants = mean(emig)))

# Restrict to nonemigrants never observed outside of Quebec
inds <- inds %>% 
  filter(!(idInd %in% inds_not_in_qc$idI)) %>% 
  filter(Emigrant != 1)

# check how many inds have a DOB
test_inds <- inds %>% 
  filter(idFather != -1 & idMother != -1) %>% 
  mutate(no_DOB = is.na(DOB),
         family_id = paste0(idFather,"_",idMother)) %>% 
  left_join(select(n_children, idInd = idParent, n_children = n), by = "idInd") %>% 
  mutate(n_children = if_else(is.na(n_children), 0, n_children)) %>% 
  mutate(length_obs_postm = time_length(end_obs - DateM1, "years")) %>% 
  mutate(year_mar = year(DateM1),
         year_MP = year(DateMP)) %>% 
  filter(idFather %in% intervals_i$idI & idMother %in% intervals_i$idI) %>% 
  filter(year_mar <= 1861)

print("Proportion of ever-married, native-born, nonemigrant individuals with known parents who lack a date of birth:")
print(test_inds %>% summarize(no_DOB = mean(no_DOB)))

print("This proportion is even smaller when excluding people who we know were born after 1812, precluding observation over 50 years:")
print(test_inds %>% filter(DOB_min <= ymd(18120101)) %>% summarize(no_DOB = mean(no_DOB)))

print("Proportion of ever-married, native-born, nonemigrant individuals with known parents whose date of birth was estimated:")
print(test_inds %>% summarize(DOB_est = mean(flag_DOB_est)))

# Test in A1: check intra-family correlation in DOB missingness
mod_spline <- lmer(no_DOB ~ ns(year_MP, df = 3) + (1 | family_id), data = test_inds)
icc(mod_spline)

# Figure A1
plot_missingness_DOB <- test_inds %>%
  group_by(year_mar) %>%
  summarise(prop_missing = mean(no_DOB), n = n()) %>%
  ggplot(aes(x = year_mar, y = prop_missing)) +
  geom_point(aes(size = n), alpha = 0.6) +
  scale_size_continuous(breaks = c(10,100,1000,10000)) +
  labs(x = "Marriage year", y = "Proportion with missing date of birth",
       size = "Number") +
  theme(legend.position = "inside",
        legend.position.inside = c(0.01,0.985),
        legend.background = element_blank(),
        legend.box.background = element_rect(colour = "black"),
        legend.justification = c("left", "top"))

ggsave("figures/missingness_DOB.pdf",plot_missingness_DOB,width=10,height=6,device=cairo_pdf)

# Define urban parishes
# Montreal, Quebec City, Trois-Rivières and Sherbrooke (and protestant, hospitals, ethnic churches)
mtl <- c(3901,3906,3902,31877,31859,3915)
qc <- c(4501,4504,31543,4505,4503,4502,4507,4506)
tr <- c(6001,6002)
sherbrooke <- c(5501)

urban_parishes <- c(mtl,qc,tr,sherbrooke)

# Function to build the sample
# threshold: distance threshold in km
# return: 1 to restrict to return moves, considering one's own past residences
# return_plus: 1 to restrict to moves, considering one's parents' past residences
# onward: 1 to restrict to onward moves, relative to one's own past residences
# onward_plus: 1 to restrict to onward moves, relative to one's parents' past residences
build <- function(threshold = 10, return = 0, onward = 0, return_plus = 0, onward_plus = 0) {
  
  moves <- moves_i %>% 
    filter(distance >= threshold)
  
  childhood_moves <- moves %>% 
    filter(childhood_move == 1) %>% 
    left_join(select(inds, idI = idInd, DOB), by = "idI") %>% 
    mutate(age_at_move = Date_move - DOB) %>% 
    arrange(Date_move) %>% 
    dplyr::group_by(idI) %>% 
    dplyr::summarize(n = dplyr::n(), age_at_move = last(age_at_move), Date_move = last(Date_move), Par_A = last(Par_A), max_dist = max(distance), Date_move_first = first(Date_move))
  
  if (return == 1) {
    moves <- moves %>% 
      filter(new_loc_own == 0)
  } else if (onward == 1) {
    moves <- moves %>% 
      filter(new_loc_own == 1)
  } else if (return_plus == 1) {
    moves <- moves %>% 
      filter(new_loc_p == 0)
  } else if (onward_plus == 1) {
    moves <- moves %>% 
      filter(new_loc_p == 1)
  }
  
  adult_moves <- moves %>% 
    inner_join(select(inds,DateM1,DOB,idI=idInd))
  
  perimarital_moves <- adult_moves %>% 
    mutate(perimarital = between(DateM1 - Date_move, -ddays(1), ddays(1))) %>% 
    mutate(age_at_move = Date_move - DOB) %>% 
    filter(perimarital == T) %>% 
    select(idI,perimarital,Date_move,age_at_move,Par_A) %>% 
    distinct(idI,.keep_all=T)
  
  postmarital_moves <- adult_moves %>% 
    filter(Date_move > DateM1 + ddays(1)) %>% 
    mutate(age_at_move = Date_move - DOB) %>% 
    filter(age_at_move < dyears(50)) %>% 
    mutate(time_since_m1 = Date_move - DateM1) %>% 
    arrange(Date_move) %>% 
    dplyr::group_by(idI) %>% 
    dplyr::summarize(n = dplyr::n(), age_at_move = first(age_at_move), Date_move = first(Date_move), Par_A = first(Par_A), max_dist = max(distance), time_since_m1 = first(time_since_m1))
  
  inds_mig_status <- inds %>% 
    dplyr::inner_join(select(parishes,CodeLocation,year_parish,lat,lng), by = c("Par_premarital" = "CodeLocation")) %>%
    left_join(select(perimarital_moves,idInd=idI,perimarital,Date_move_p = Date_move, age_at_move_p = age_at_move, Par_A_p = Par_A), by = "idInd") %>% 
    mutate(perimarital = if_else(!is.na(perimarital) & perimarital == T, 1, 0, missing = 0),
           year_parish2 = year_parish**2) %>% 
    left_join(select(childhood_moves,idInd=idI,n_c = n, Date_move_c = Date_move, age_at_move_c = age_at_move, Par_A_c = Par_A, max_dist_c = max_dist), by = "idInd") %>% 
    mutate(childhood = if_else(!is.na(Date_move_c), 1, 0)) %>% 
    left_join(select(postmarital_moves,idInd=idI,n_a = n, Date_move_a = Date_move, age_at_move_a = age_at_move, time_since_m1, Par_A_a = Par_A, max_dist_a = max_dist), by = "idInd") %>% 
    mutate(adulthood = if_else(!is.na(Date_move_a), 1, 0)) %>% 
    filter(left == "DOB") %>% 
    mutate(across(starts_with("age_at"), ~time_length(.x,"years"))) %>% 
    mutate(urban = if_else(Par_premarital %in% urban_parishes,1,0)) 
  
  if (return == 1) {
    write_csv(inds_mig_status,paste0("data_modif/inds_mig_status_return","_",threshold,".csv"))
  } else if (onward == 1) {
    write_csv(inds_mig_status,paste0("data_modif/inds_mig_status_onward","_",threshold,".csv"))
  } else if (return_plus == 1) {
    write_csv(inds_mig_status,paste0("data_modif/inds_mig_status_return_plus","_",threshold,".csv"))
  } else if (onward_plus == 1) {
    write_csv(inds_mig_status,paste0("data_modif/inds_mig_status_onward_plus","_",threshold,".csv"))
  } else {
    write_csv(inds_mig_status,paste0("data_modif/inds_mig_status_lifecourse","_",threshold,".csv"))
  } 
}

# Datasets for the main paper
build(threshold = 10, onward_plus = 1)
build(threshold = 10, return_plus = 1)
build(threshold = 10)

# For Online Appendix A6
build(threshold = 5, onward_plus = 1)
build(threshold = 5, return_plus = 1)
build(threshold = 5)
build(threshold = 25, onward_plus = 1)
build(threshold = 25, return_plus = 1)
build(threshold = 25)

rm(list = ls())