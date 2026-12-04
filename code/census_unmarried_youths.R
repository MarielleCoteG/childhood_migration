# Côté-Gendreau 2026
# This file produces Figure A2

# Packages we need
list_packages <- c("haven","readr","ggplot2","lubridate","stringr","purrr","dplyr","tidytable")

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
                  plot.margin = unit(c(0.5,0.5,0,0), "lines"),
                  plot.title = element_text(hjust = 0.5, size = 14),
                  legend.position = "inside",
                  panel.grid = element_line(linewidth = 0.2, color = "gray"),
                  legend.position.inside = c(0.03,0.03),
                  legend.background = element_blank(),
                  legend.title = element_text(size = 12),
                  legend.box.background = element_rect(colour = "black"),
                  legend.justification = c("left", "bottom")))

# Get origins and occupations, which were not in the cleaned mentions file
mentions_orig <- read_sav("data_raw/data_MENTION.2025-07.sav") %>% 
  select(idMention,occ=Profession,origin=Origine)

# Get mentions, individuals and unions
mentions <- read_csv("data_modif/mentions_mod.csv",show_col_types = FALSE) %>% 
  left_join(mentions_orig, by = "idMention")
inds <- read_csv("data_modif/inds_DOB_est.csv",show_col_types = FALSE)
unions <- read_csv("data_modif/unions_bounds_mod.csv",show_col_types = FALSE)

# Get women along with their husbands' last names
women <- inds %>% 
  filter(Sex == "f") %>% 
  inner_join(unions %>% select(idInd = idWife, idHusband), by = "idInd") %>% 
  left_join(inds %>% select(idHusband = idInd,lname_std_husband = lname_std)) %>% 
  group_by(idInd) %>% 
  summarize(lname_std_husband = paste(lname_std_husband, collapse = " "))

# Censuses conducted under the French regime, except for the 1741 census of Montreal which mostly did not list children
census_french <- mentions %>% 
  filter(Type == "r", Date_mod_precise != 17410719) %>% 
  arrange(idAct,Rank) %>% 
  mutate(lname_std = word(lname_std)) %>% 
  left_join(inds %>% select(idInd,idFather,idMother,DOB,DateM1,Immigrant), by = "idInd") %>% 
  left_join(women, by = "idInd") %>% 
  mutate(lname_std_husband = str_split(lname_std_husband, "[[:space:]]+"),
         lname_std_husband = map(lname_std_husband, unlist),
         Age_true = time_length(ymd(Date_mod_precise) - DOB,"days"),
         Age_unif = if_else(is.na(Age_true),Age_tf,Age_true),
         Age_unif = if_else(Age_unif < 365, Age_tf, if_else(Age_unif < 0, 0, Age_unif))) %>%
  group_by(idAct) %>% 
  mutate(has_father = if_else(idFather != -1 & idFather %in% idInd,1,0,missing=0),
         has_mother = if_else(idMother != -1 & idMother %in% idInd,1,0,missing=0),
         same_last = case_when(first(Sex) == "m" & lname_std == first(lname_std) & (is.na(first(Age_tf)) | first(Age_tf)-Age_tf >= 16) ~ 1,
                               first(Sex) == "f" & nth(Sex,2) == "m" & nth(Presence,2) == "d" & lname_std == nth(lname_std,2) & (is.na(first(Age_tf)) | first(Age_tf)-Age_tf >= 14) ~ 1,
                               first(Sex) == "f" & lname_std %in% first(lname_std_husband) & (is.na(first(Age_tf)) | first(Age_tf)-Age_tf >= 14) ~ 1,
                               first(Sex) == "m" & nth(Sex,2) == "f" & lname_std %in% nth(lname_std_husband,2) & (is.na(nth(Age_tf,2)) | nth(Age_tf,2)-Age_tf >= 14) ~ 1,
                               T ~ 0),
         is_head = if_else(Rank == 1, 1, 0)) |>
  ungroup() 

# Include those with single or unknown (ommitted) marital status who are under 30
unmarried_french <- census_french %>% 
  filter(MaritalStatus %in% c("c","x") & (is.na(DateM1) | ymd(Date_mod_precise) < DateM1)) %>% 
  filter(MaritalStatus != "m", Date_mod_precise < 17450000, origin == "", !is.na(lname_std)) %>% 
  filter((is.na(Immigrant) | Immigrant != 1) & !grepl("engage|engagé",occ,ignore.case=T)) %>% 
  filter(!(idInd == -1 & Date_mod_precise < 17010000)) %>% 
  mutate(Age_full = floor(Age_unif/365.24),
         one_parent = pmax(has_father,has_mother),
         with_family = case_when(one_parent == 1 ~ 1,
                                 idInd == -1 & is_head == 0 & same_last == 1 ~ 1,
                                 T ~ 0),
         diff = Age_tf - Age_true) %>% 
  filter(Age_full <= 30)

# Get proportions by sex and age
unmarried_french_summ <- unmarried_french %>% 
  group_by(Sex,Age_full) %>% 
  summarize(with_family = mean(with_family),
            n = n(), .groups = "drop") %>% 
  filter(Sex != "x") %>% 
  mutate(census_1852 = 0)

# Do it again with 1852 census
# The 1852 microdata should be requested from PRDH
# Get it in touch if you want the cleaning steps (which should not be very impactful here)
if (file.exists("data_raw/can1852_BasCanada_cleaned.csv")) {
  
  rec1852_clean <- read_csv("data_raw/can1852_BasCanada_cleaned.csv",show_col_types = FALSE)
  
  rec1852 <- rec1852_clean %>% 
    mutate(MaritalStatus = tolower(etatMatrimonial),
           age = if_else(age == 0, age, age-1)) %>% 
    add_count(idFamille,lname_first, name = "n_lname") %>% 
    group_by(idFamille) %>% 
    filter(all(!is.na(MaritalStatus)) & all(!is.na(sex))) %>% 
    arrange(relation,rang_menage) %>% 
    mutate(same_last = case_when(first(sex) == 1 & first(MaritalStatus) %in% c("m","w") & lname_first == first(lname_first) & (is.na(first(age)) | first(age)-age >= 16) ~ 1,
                                 first(sex) == 2 & first(MaritalStatus) %in% c("m","w") & lname_first == first(lname_first) & (is.na(first(age)) | first(age)-age >= 14) ~ 1,
                                 T ~ 0),
           same_last_all = if_else(lname_first == first(lname_first) & rang_menage != 1, 1, 0),
           wife_present = if_else(any(relation == 2),1,0,missing=0),
           widow_hh = case_when(first(sex) == 2 & first(MaritalStatus) == "w" & n_lname > 1 & (is.na(first(age)) | first(age)-age >= 14)  ~ 1,
                                same_last == 0 & wife_present == 1 & n_lname > 1 & (is.na(nth(age,2)) | nth(age,2)-age >= 14) ~ 1,
                                T ~ 0),
           is_head = if_else(rang_menage == 1, 1, 0)) %>% 
    ungroup() %>% 
    mutate(lieuNaissance = tolower(lieuNaissance),
           foreign = case_when(lieuNaissance %in% c("scosse","erasse","ecoss","eresse","ecosse ecossais","ecosseir","ecosse irl","ecosse ecopais") |
                                 grepl("scotl", lieuNaissance) | grepl("cosse", lieuNaissance) ~ 1,
                               lieuNaissance %in% c("ireland","irland","irlande","irld","irlend","irlland","irlnd","irlanedo","irlend","irlande ?") |
                                 grepl("ireland", lieuNaissance) | grepl("irlande?( |,|$)", lieuNaissance) ~ 1,
                               grepl("anglet",lieuNaissance) | grepl("engl", lieuNaissance) ~ 1,
                               grepl("wales",lieuNaissance) | grepl("welshman",lieuNaissance) ~ 1,
                               grepl("states",lieuNaissance) | grepl("\\busa\\b",lieuNaissance) | grepl("u states",lieuNaissance) | grepl("new york|newyork",lieuNaissance) |
                                 grepl("vermont|maine|massachusetts|hampshire|\\bnh\\b|\\bny\\b|connecticut|\\bvt\\b|virginie|virginia",lieuNaissance) | grepl("etats unis",lieuNaissance) | 
                                 grepl("u.s.",lieuNaissance) | grepl("etats-unis",lieuNaissance) |
                                 lieuNaissance %in% c("us","france","irish","english","irealnd","scoland","america","angland","glasgow","belfast","guernsey","liverpool","london",
                                                      "londonderry") ~ 1,
                               T ~ 0))
  
  unmarried_1852 <- rec1852 %>% 
    filter(MaritalStatus == "c",foreign == 0) %>% 
    mutate(with_family = if_else(same_last == 1 | widow_hh == 1, 1, 0),
           Age_full = age) %>% 
    filter(Age_full <= 30)
  
  unmarried_1852_summ <- unmarried_1852 %>%
    group_by(sex,Age_full) %>% 
    summarize(with_family = mean(with_family),
              n = n(), .groups = "drop") %>% 
    filter(sex != "x") %>% 
    mutate(census_1852 = 1,
           Sex = if_else(sex == 1, "m", "f"))
  
  print("Distribution of non-coresiding, non-head youths by whether they share a last name with the head in 1852:")
  print(prop.table(table(unmarried_1852 |> filter(with_family == 0) %>% pull(same_last_all))))
  
  unmarried_combined <- unmarried_french_summ %>% 
    bind_rows(unmarried_1852_summ)
} else {
  print("Warning: 1852 census data is absent. Figure will be made without the 1852 census.")
  unmarried_combined <- unmarried_french_summ |> 
    mutate(census_1852 = 0)
}

plot_unmarried_combined <- ggplot(unmarried_combined,aes(x=Age_full,y=with_family)) +
  geom_line(aes(color = Sex,linetype = paste(census_1852))) + 
  scale_x_continuous(limits = c(0,30), breaks = seq(0,30,by=5), minor_breaks = NULL, expand = c(0,0)) +
  scale_y_continuous(limits = c(0,1.005), breaks = seq(0,1,by=0.1), expand = c(0,0)) +
  labs(x="Age",y="Proportion residing with a parent",
       color="Gender", linetype = "Census years") +
  scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
  scale_linetype_manual(values = c(2,1),breaks = c(0,1),labels = c("1666-1744","1852"))


ggsave("figures/plot_unmarried.pdf",plot_unmarried_combined,width=10,height=6,device=cairo_pdf)

rm(list = ls())
