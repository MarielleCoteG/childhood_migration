# Côté-Gendreau 2026
# This file produces Table 1, Figure 8 and descriptive statistics quoted in the paper

# Packages we need
list_packages <- c("readr","dplyr","tidyr","forcats","ggplot2","lubridate","kableExtra","fastDummies","scales")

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
                  plot.margin = unit(c(0,0,0,0), "lines"),
                  panel.grid = element_blank()))

moves_i <- read_csv("register/moves_i.csv", show_col_types = FALSE) 
intervals_u <- read_csv("register/intervals_u_clean.csv", show_col_types = FALSE)
intervals_u_raw <- read_csv("register/intervals_u.csv", show_col_types = FALSE)
intervals_i <- read_csv("register/intervals_i_clean.csv", show_col_types = FALSE)
inds <- read_csv("data_modif/inds_DOB_est.csv", show_col_types = FALSE)

# Find out how many records I am dropping in the cleaning

print("Proportion of all records (excluding noncorroborated adult records) discarded:")
print(1-sum(intervals_u$n_acts)/sum(intervals_u_raw$n_acts))


name_file <- "data_modif/inds_mig_status_lifecourse_10.csv"

inds_all <- read_csv(name_file, show_col_types = FALSE) %>% 
  mutate(across(c(childhood,Sex), ~as.factor(.x))) %>% 
  mutate(childhood_cats = case_when(childhood == 0 ~ "none",
                                    age_at_move_c < 4 ~ "infancy",
                                    age_at_move_c < 8 ~ "child",
                                    age_at_move_c < 12 ~ "preteen",
                                    age_at_move_c < 16 ~ "yteen",
                                    T ~ "oteen")) %>%
  mutate(childhood_cats = factor(childhood_cats, levels = c("none","infancy","child","preteen","yteen","oteen"))) %>% 
  mutate(n_c = case_when(is.na(n_c) ~ "0",
                         n_c == 1 ~ "1",
                         n_c == 2 ~ "2",
                         n_c == 3 ~ "3",
                         T ~ "4+")) %>%
  mutate(n_c = factor(n_c, levels = c("0","1","2","3","4+"))) %>% 
  mutate(max_dist_cat = case_when(is.na(max_dist_c) ~ "None",
                                  max_dist_c < 15 ~ "<15",
                                  max_dist_c < 25 ~ "<25",
                                  max_dist_c < 50 ~ "<50",
                                  max_dist_c < 100 ~ "<100",
                                  T ~ "100+")) %>% 
  mutate(max_dist_cat = factor(max_dist_cat, levels = c("None","<15","<25","<50","<100","100+"))) %>% 
  mutate(brank_cat = case_when(brank_em_sex == 1 ~ "1",
                               brank_em_sex == 2 ~ "2",
                               brank_em_sex == 3 ~ "3",
                               T ~ "4+")) %>% 
  mutate(tot_adult = pmax(perimarital,adulthood)) %>% 
  mutate(family_id = paste(idFather,idMother,sep="_"),
         id = paste(family_id,idInd,sep="_"))

# Restrictions applied to the main sample
inds_mig_status <- inds_all %>% 
  filter(flag_50 == 1) %>% 
  filter(DateM1-DOB < dyears(50))

# Proportion with estimated DOB
print("Proportion of sample members whose date of birth was estimated:")
print(inds_mig_status %>% summarize(DOB_est = mean(flag_DOB_est)))

# All individuals tracked with the residential timelines
intervals_gp <- intervals_i %>% 
  distinct(idI) %>% 
  mutate(presence = 1)

# All individuals observed before 1760
intervals_pre_1760 <- intervals_i %>% 
  mutate(year_from = year(Date_from)) %>% 
  filter(year_from < 1760)

# Compute, for sample members, whether their parents and grandparents are observed
inds_mig_status <- inds_mig_status %>% 
  left_join(inds %>% select(idFather=idInd,idPGF=idFather,idPGM=idMother), join_by(idFather)) %>% 
  left_join(inds %>% select(idMother=idInd,idMGF=idFather,idMGM=idMother), join_by(idMother)) %>% 
  left_join(intervals_gp %>% select(idPGF = idI, presence_PGF = presence), join_by(idPGF)) %>% 
  left_join(intervals_gp %>% select(idPGM = idI, presence_PGM = presence), join_by(idPGM)) %>% 
  left_join(intervals_gp %>% select(idMGF = idI, presence_MGF = presence), join_by(idMGF)) %>% 
  left_join(intervals_gp %>% select(idMGM = idI, presence_MGM = presence), join_by(idMGM)) %>% 
  mutate(four_gp_present = if_all(c(presence_PGF,presence_PGM,presence_MGF,presence_MGM), ~!is.na(.x)),
         one_gp = if_any(idPGF:idMGM, ~.x != -1 & !is.na(.x)),
         one_gp_present = if_any(presence_PGF:presence_MGM, ~!is.na(.x))) %>% 
  mutate(pre_1760 = if_any(c(idInd,idFather,idMother,idPGF,idPGM,idMGF,idMGM), ~.x %in% intervals_pre_1760$idI))

print("Distribution of sample members by whether all four grandparents where tracked:")
print(prop.table(table(inds_mig_status$four_gp_present)))

print("Distribution of sample members by whether at least one grandparent was tracked:")
print(prop.table(table(inds_mig_status$one_gp_present)))

# Subset to individuals born after the British conquest
inds_post_1760 <- inds_mig_status %>% 
  filter(year_DOB >= 1760)

print("Distribution of sample members born in 1760+ by whether all four grandparents where tracked:")
print(prop.table(table(inds_post_1760$four_gp_present)))

print("Distribution of sample members born in 1760+ by whether at least one grandparent was tracked:")
print(prop.table(table(inds_post_1760$one_gp_present)))

# Get time elapsed between subsequent records in different locations (reflecting uncertainty in inferring the timing of moves)
intervals <- moves_i %>% 
  filter(distance >= 10) %>% 
  inner_join(select(inds_mig_status,DateM1,DOB,idI=idInd), join_by(idI)) %>% 
  filter(time_length(Date_move - DOB, "years") < 50)  %>% 
  mutate(postmarital = if_else(Date_move > DateM1 + ddays(1),1,0)) %>% 
  dplyr::left_join(select(intervals_i, Date_first, idI), join_by(Date_move <= Date_first, idI == idI), multiple = "first") %>% 
  mutate(interval = time_length(Date_first - Date_move, "years")*2)

print("Median and average gaps between subsequent records in different locations:")
print(intervals %>% mutate(category = case_when(childhood_move == 1 ~ "childhood",
                                                postmarital == 1 ~ "postmarital")) %>% 
        filter(!is.na(category)) |> 
        group_by(category) %>% 
        summarize(med_interval = median(interval), av_interval = mean(interval),n = dplyr::n(), .groups = "drop"))
print("Note: Gaps for perimarital migrations are larger but would have required a more complex calculation.")

# Make Table 1
f <- function(x) {
  formatted <- gsub("\\.0*$", "", x)  # Replace leading zeros with a dot
  gsub("^-*0\\.", "\\.", formatted)  # Replace leading zeros with a dot
}

# Sibling sample
siblings <- inds_mig_status %>% 
  filter(is.finite(index_fnames_norm),
         is.finite(nsibs_em)) %>% 
  group_by(family_id) %>% 
  filter(dplyr::n() > 1)

sample_summ <- rbind(inds_mig_status %>% mutate(sample = "Total"), siblings %>% mutate(sample = "Siblings")) %>%
  select(sample,Sex,childhood,childhood_cats,n_c,max_dist_cat,perimarital,adulthood,tot_adult,brank_cat,year_DOB,
         nsibs_em,index_fnames_norm,
         year_parish,urban,lat,lng) %>% 
  mutate(Sex = paste0(Sex)) %>% 
  drop_na()
  
  
N <- sample_summ %>% 
  group_by(sample,Sex) %>% 
  summarize(n = dplyr::n(), .groups = "drop") %>% 
  arrange(desc(sample), desc(Sex)) %>% 
  mutate(N = formatC(as.integer(n), format = "f", big.mark = ",", digits = 0))

sample_summ <- sample_summ %>% 
  dummy_cols(select_columns = c("childhood_cats","n_c","max_dist_cat"), remove_first_dummy = T, remove_selected_columns = T) %>% 
  dummy_cols(select_columns = c("brank_cat"), remove_first_dummy = F, remove_selected_columns = T) %>% 
  select(sample,Sex,childhood,perimarital,adulthood,tot_adult,
         starts_with("childhood_cats"),starts_with("n_c"),starts_with("max_dist_cat"),starts_with("brank_cat"),
         year_DOB,nsibs_em,index_fnames_norm,year_parish,urban,lat,lng) %>% 
  mutate(across( .cols = where(~all(!any(is.na(suppressWarnings(as.numeric(na.omit(.x))))))), .fns = ~as.double(paste(.x)))) %>%
  group_by(sample,Sex) %>% 
  summarize(across(everything(), list(
    mean = ~mean(.),
    sd = ~sd(.)), .names = "{.col}__{.fn}"), .groups = "drop") %>%
  pivot_longer(cols = !c("sample","Sex"), 
               names_to = c("variable", "statistic"), 
               names_pattern = "(.*)__(.*)", 
               values_to = "value") %>%
  mutate(rank = as.integer(fct_inorder(variable))) %>% 
  arrange(desc(sample), desc(Sex)) %>% 
  mutate(title = paste(sample,Sex,statistic,sep = "_")) %>% 
  select(-c("sample","Sex","statistic")) %>% 
  pivot_wider(names_from = "title", values_from = "value") %>% 
  arrange(rank) %>% 
  select(-c(rank,variable)) %>% 
  mutate_if(is.numeric,~case_when(abs(.x) < 1 ~ formatC(.x, format = "f", digits = 2),
                                  abs(.x) < 10 ~ formatC(.x, format = "f", digits = 1),
                                  abs(.x) < 100 ~ formatC(.x, format = "f", digits = 2),
                                  TRUE ~ formatC(.x, format = "f", digits = 0))) %>% 
  mutate(across(everything(), f))


col_labels <- c("Variable",rep(c("Mean","S.d."),4))

Variable <- c("Childhood migration","Perimarital migration","Postmarital migration","All adult migration",
              "Moved at 0-3 years old", "Moved at 4-7 years old", "Moved at 8-11 years old", "Moved at 12-15 years old", "Moved at 16+ years old",
              "1 childhood move", "2 childhood moves", "3 childhood moves", "4+ childhood moves",
              "Moved 10-14 km in childhood", "Moved 15-24 km in childhood", "Moved 25-49 km in childhood", "Moved 50-99 km in childhood", "Moved 100+ km in childhood",
              "Firstborn within own gender","Secondborn within own gender", "Thirdborn within own gender","Fourthborn+ within own gender",
              "Year of birth",
              "Number of ever-married children in origin family","Socioeconomic index",
              "Year of foundation of last childhood parish", 
              "Last childhood parish is urban",
              "Latitude of last childhood parish","Longitude of last childhood parish",
              "Number of observations")

sample_summ <- rbind.data.frame(sample_summ, c(N$N[1],"",N$N[2],"",N$N[3],"",N$N[4],""))

summ <- bind_cols(Variable,sample_summ,.name_repair = "unique_quiet")

summ <- setNames(summ, col_labels)

n_total <- format(sum(N$n[N$sample == "Total"]), big.mark = ",")
n_sib   <- format(sum(N$n[N$sample == "Siblings"]), big.mark = ",")

linesep<-function(x,y=character()){
  if(!length(x))
    return(y)
  linesep(x[-length(x)], c(rep('',x[length(x)]-1),'\\addlinespace',y))  
}


sink(file = "tables/summ.tex")
kbl(summ, align=c('l', rep('c', 8)), caption = "Descriptive statistics",
    label = "summ",
    format = "latex",booktabs=T,
    linesep = linesep(c(4,5,4,5,4,3,5)),
    escape = FALSE) %>% 
  add_header_above(c(" ", "Male" = 2, "Female" = 2, "Male" = 2, "Female" = 2)) %>% 
  add_header_above(setNames(c(1, 4, 4), c(" ", paste0("Total sample (N = ", n_total, ")"), paste0("Sibling sample (N = ", n_sib, ")")))) %>%  kable_styling(font_size = 5) %>% 
  row_spec(29, hline_after = TRUE, extra_latex_after = "%")
sink(file = NULL)

# Make Figure 8

# Typical ages at marriage
central_ages <- inds_mig_status %>% 
  group_by(Sex) %>% 
  summarize(mean = mean(age_at_M1), median = median(age_at_M1))

print("Average and median ages at first marriage, by sex:")
print(central_ages)

# Figure 8
ages_at_marriage <- ggplot(inds_mig_status,aes(x=age_at_M1,group=interaction(Sex,childhood))) +
  geom_density(aes(col = Sex,linetype=childhood)) +
  scale_x_continuous(breaks = c(seq(10,50,by=10),round(central_ages$mean,1)), labels = label_number(drop0trailing = TRUE),
                     minor_breaks = seq(10,50,by=5)) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.11)) +
  scale_color_manual(values = c("#377EB8FF","darkred"), breaks = c("m","f"), labels = c("Male","Female")) +
  scale_linetype_manual(values = c(1,2), breaks = c(0,1), labels = c("Nonmigrant child","Migrant child")) +
  labs(x = "Age at first marriage", y = "Density", color = NULL, linetype = NULL) +
  theme(legend.position = "inside",
        legend.position.inside = c(0.98,0.98),
        legend.background = element_blank(),
        legend.box.background = NULL,
        legend.justification = c("right", "top"),
        axis.text.x = element_text(color = c("black","black","black","black","black","darkred","#377EB8FF")),
        axis.ticks.x = element_line(color = c("black","black","black","black","black","darkred","#377EB8FF"))) +
  geom_vline(xintercept = central_ages$mean, linetype = c("dotted","dotted"), col = c("darkred","#377EB8FF"), linewidth = 0.75) +
  guides(x = guide_axis(minor.ticks = TRUE),
         y = guide_axis(minor.ticks = TRUE))
    
ggsave("figures/ages_at_marriage.pdf",ages_at_marriage,width=9,height=4,device=cairo_pdf)

rm(list = ls())
