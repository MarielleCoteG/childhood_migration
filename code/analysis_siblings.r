# Côté-Gendreau 2026
# This file produces the figures and tables made from fixed effects models

# Packages we need
list_packages <- c("dplyr","tibble","lubridate","ggplot2","readr","tidytable","patchwork","fixest","tinytable","modelsummary")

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
                  axis.ticks.x=element_blank(),
                  plot.margin = unit(c(0,0,0,0), "lines"),
                  panel.grid = element_blank(),
                  plot.title = element_text(hjust = 0.5, size = 14)))


make_figures <- function(return = 0, onward = 0, onward_plus = 0, return_plus = 0, distance = 10, survival = 50) {
  
  if (return == 1) {
    name_file <- paste0("data_modif/inds_mig_status_return_",distance,".csv")
    yaxis_title <- "Difference in return migration probability\nrelative to no child migration (percentage points)"
  } else if (onward == 1) {
    name_file <- paste0("data_modif/inds_mig_status_onward_",distance,".csv")
    yaxis_title <- "Difference in onward migration probability\nrelative to no child migration (percentage points)"
  } else if (return_plus == 1) {
    name_file <- paste0("data_modif/inds_mig_status_return_plus_",distance,".csv")
    yaxis_title <- "Difference in return migration probability\nrelative to no child migration (percentage points)"
  } else if (onward_plus == 1) {
    name_file <- paste0("data_modif/inds_mig_status_onward_plus_",distance,".csv")
    yaxis_title <- "Difference in onward migration probability\nrelative to no child migration (percentage points)"
  } else {
    name_file <- paste0("data_modif/inds_mig_status_lifecourse_",distance,".csv")
    yaxis_title <- "Difference in migration probability\nrelative to no child migration (percentage points)"
  }
  
  inds_mig_status <- read_csv(name_file,show_col_types = FALSE) %>% 
    mutate(across(c(perimarital,childhood,Sex,adulthood), ~as.factor(.x))) %>% 
    mutate(childhood_cats = case_when(childhood == 0 ~ "none",
                                      age_at_move_c < 4 ~ "infancy",
                                      age_at_move_c < 8 ~ "child",
                                      age_at_move_c < 12 ~ "preteen",
                                      age_at_move_c < 16 ~ "yteen",
                                      T ~ "oteen")) %>%
    mutate(childhood_cats = factor(childhood_cats, levels = c("none","infancy","child","preteen","yteen","oteen"))) %>% 
    mutate(perimarital = as.numeric(paste(perimarital)),
           adulthood = as.numeric(paste(adulthood)),
           female = if_else(Sex == "m",0,1),
           male = if_else(Sex == "m",1,0)) %>% 
    mutate(brank_cat = case_when(brank_em_sex == 1 ~ "1",
                                 brank_em_sex == 2 ~ "2",
                                 brank_em_sex == 3 ~ "3",
                                 T ~ "4+")) %>% 
    mutate(tot_adult = pmax(perimarital,adulthood)) %>% 
    mutate(family_id = paste(idFather,idMother,sep="_"),
           id = paste(family_id,idInd,sep="_"),
           index_fnames_norm2 = index_fnames_norm**2) %>%
    mutate(year_DOB2 = year_DOB2/1000,
           year_parish2 = year_parish2/1000,
           urban = as.factor(urban))
  
  if (survival == 40) {
    inds_mig_status <- inds_mig_status %>% 
      filter(flag_40 == 1) %>% 
      filter(DateM1-DOB < dyears(40))
  } else if (survival == 50)  {
    inds_mig_status <- inds_mig_status %>% 
      filter(flag_50 == 1) %>% 
      filter(DateM1-DOB < dyears(50))
  } else {
    print("NO SURVIVAL RESTRICTION DONE")
  }

  siblings <- inds_mig_status %>% 
    filter(is.finite(index_fnames_norm),
           is.finite(nsibs_em)) %>% 
    group_by(family_id) %>% 
    filter(dplyr::n() > 1)
  
  # Perimarital
  
  # FE, men
  prob_peri_FE <- feols(perimarital ~ childhood_cats * female + brank_cat +
                          year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                          lat * lng | family_id,
                        data = siblings)
  
  # FE, women (same model but gender variable is reversed for simplicity)
  prob_peri_FE_f <- feols(perimarital ~ childhood_cats * male + brank_cat +
                            year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                            lat * lng | family_id,
                          data = siblings)
  
  # OLS, men
  prob_peri_OLS <- lm(perimarital ~ childhood_cats * female + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                        lat * lng,
                      data = siblings)
  
  # OLS, women (same model but gender variable is reversed for simplicity)
  prob_peri_OLS_f <- lm(perimarital ~ childhood_cats * male + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                          year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                          lat * lng,
                        data = siblings)
  
  # OLS on the full sample (for the table)
  prob_peri_OLS_all <- lm(perimarital ~ childhood_cats * female + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                        lat * lng,
                      data = inds_mig_status)
  
  
  estimates_men <- summary(prob_peri_FE,vcov="cluster")$coeftable[1:5,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men) <- c("childhood_cats","estimates","se")
  estimates_men <- estimates_men %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  
  estimates_women <- summary(prob_peri_FE_f,vcov="cluster")$coeftable[1:5,1:2] %>% 
    as.data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women) <- c("childhood_cats","estimates","se")
  estimates_women <- estimates_women %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_siblings <- rbind(estimates_men,estimates_women) %>% 
    mutate(method = "FE")
  
  estimates_men_OLS <- coeftable(prob_peri_OLS)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men_OLS) <- c("childhood_cats","estimates","se")
  estimates_men_OLS <- estimates_men_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  estimates_women_OLS <- coeftable(prob_peri_OLS_f)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women_OLS) <- c("childhood_cats","estimates","se")
  estimates_women_OLS <- estimates_women_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_OLS <- rbind(estimates_men_OLS,estimates_women_OLS) %>% 
    mutate(method = "OLS") 
  
  estimates <- rbind(estimates_OLS,estimates_siblings) %>% 
    mutate(age = case_when(childhood_cats == "childhood_catsinfancy" ~ 2,
                           childhood_cats == "childhood_catschild" ~ 6,
                           childhood_cats == "childhood_catspreteen" ~ 10,
                           childhood_cats == "childhood_catsyteen" ~ 14,
                           childhood_cats == "childhood_catsoteen" ~ 18)) %>% 
    mutate(sex = factor(sex, levels = c("m","f")))
  
  peri_diff <- ggplot(estimates, aes(x = age, y = estimates, group = sex)) +
    geom_line(aes(group = interaction(method,sex), linetype = method, col = sex)) +
    geom_pointrange(aes(ymin = lo, ymax = hi, shape = sex, col = sex), size = 0.5, position = position_dodge(width=1)) +
    geom_hline(yintercept = 0, linetype = "longdash") +
    scale_x_continuous(breaks = seq(2,19,by=4)) +
    scale_linetype_manual(values = c("dashed","solid"), labels = c("OLS","FE"), breaks = c("OLS","FE")) +
    scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
    scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
    labs(shape = NULL, color = NULL, linetype = NULL, y = yaxis_title,
         x = "Age at last childhood migration") +
    guides(linetype = guide_legend(order = 1),
           color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
           shape = "none")
      
  # Postmarital
  
  # FE, men
  prob_post_FE <- feols(adulthood ~ childhood_cats * female + brank_cat +
                          year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                          lat * lng | family_id,
                        data = siblings)
  
  # FE, women
  prob_post_FE_f <- feols(adulthood ~ childhood_cats * male + brank_cat +
                            year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                            lat * lng | family_id,
                          data = siblings)
  
  # OLS, men
  prob_post_OLS <- lm(adulthood ~ childhood_cats * female + brank_cat + 
                        nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                        lat * lng,
                      data = siblings)
  
  # OLS, women
  prob_post_OLS_f <- lm(adulthood ~ childhood_cats * male + brank_cat + 
                          nsibs_em + index_fnames_norm + index_fnames_norm2 +
                          year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                          lat * lng,
                        data = siblings)
  
  # OLS on the full sample
  prob_post_OLS_all <- lm(adulthood ~ childhood_cats * female + brank_cat + 
                        nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                        lat * lng,
                      data = inds_mig_status)
  
  estimates_men <- summary(prob_post_FE,vcov="cluster")$coeftable[1:5,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men) <- c("childhood_cats","estimates","se")
  estimates_men <- estimates_men %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  estimates_women <- summary(prob_post_FE_f,vcov="cluster")$coeftable[1:5,1:2] %>% 
    as.data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women) <- c("childhood_cats","estimates","se")
  estimates_women <- estimates_women %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_siblings <- rbind(estimates_men,estimates_women) %>% 
    mutate(method = "FE")
  
  estimates_men_OLS <- coeftable(prob_post_OLS)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men_OLS) <- c("childhood_cats","estimates","se")
  estimates_men_OLS <- estimates_men_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  estimates_women_OLS <- coeftable(prob_post_OLS_f)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women_OLS) <- c("childhood_cats","estimates","se")
  estimates_women_OLS <- estimates_women_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_OLS <- rbind(estimates_men_OLS,estimates_women_OLS) %>% 
    mutate(method = "OLS")
  
  estimates <- rbind(estimates_OLS,estimates_siblings) %>% 
    mutate(age = case_when(childhood_cats == "childhood_catsinfancy" ~ 2,
                           childhood_cats == "childhood_catschild" ~ 6,
                           childhood_cats == "childhood_catspreteen" ~ 10,
                           childhood_cats == "childhood_catsyteen" ~ 14,
                           childhood_cats == "childhood_catsoteen" ~ 18)) %>% 
    mutate(sex = factor(sex, levels = c("m","f")))
  
  post_diff <- ggplot(estimates, aes(x = age, y = estimates, group = sex)) +
    geom_line(aes(group = interaction(method,sex), linetype = method, col = sex)) +
    geom_pointrange(aes(ymin = lo, ymax = hi, shape = sex, col = sex), size = 0.5, position = position_dodge(width=1)) +
    geom_hline(yintercept = 0, linetype = "longdash") +
    scale_x_continuous(breaks = seq(2,19,by=4)) +
    scale_linetype_manual(values = c("dashed","solid"), labels = c("OLS","FE"), breaks = c("OLS","FE")) +
    scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
    scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
    labs(shape = NULL, color = NULL, linetype = NULL, y = yaxis_title,
         x = "Age at last childhood migration") +
    guides(linetype = guide_legend(order = 1),
           color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
           shape = "none")
  
  # Total adult migration
  
  # FE, men
  prob_adult_FE <- feols(tot_adult ~ childhood_cats * female + brank_cat +
                           year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                           lat * lng | family_id,
                         data = siblings)
  
  # FE, women
  prob_adult_FE_f <- feols(tot_adult ~ childhood_cats * male + brank_cat +
                             year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                             lat * lng | family_id,
                           data = siblings)
  
  # OLS, men
  prob_adult_OLS <- lm(tot_adult ~ childhood_cats * female + brank_cat + 
                         nsibs_em + index_fnames_norm + index_fnames_norm2 +
                         year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                         lat * lng,
                       data = siblings)
  
  # OLS, women
  prob_adult_OLS_f <- lm(tot_adult ~ childhood_cats * male + brank_cat + 
                           nsibs_em + index_fnames_norm + index_fnames_norm2 +
                           year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                           lat * lng,
                         data = siblings)
  
  # OLS on the full sample
  prob_adult_OLS_all <- lm(tot_adult ~ childhood_cats * female + brank_cat + 
                         nsibs_em + index_fnames_norm + index_fnames_norm2 +
                         year_parish + year_parish2 + urban + year_DOB + year_DOB2 + 
                         lat * lng,
                       data = inds_mig_status)
  
  
  estimates_men <- summary(prob_adult_FE,vcov="cluster")$coeftable[1:5,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men) <- c("childhood_cats","estimates","se")
  estimates_men <- estimates_men %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  estimates_women <- summary(prob_adult_FE_f,vcov="cluster")$coeftable[1:5,1:2] %>% 
    as.data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women) <- c("childhood_cats","estimates","se")
  estimates_women <- estimates_women %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_siblings <- rbind(estimates_men,estimates_women) %>% 
    mutate(method = "FE")
  
  estimates_men_OLS <- coeftable(prob_adult_OLS)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_men_OLS) <- c("childhood_cats","estimates","se")
  estimates_men_OLS <- estimates_men_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "m")
  
  estimates_women_OLS <- coeftable(prob_adult_OLS_f)[2:6,1:2] %>% 
    data.frame() %>% 
    rownames_to_column()
  
  colnames(estimates_women_OLS) <- c("childhood_cats","estimates","se")
  estimates_women_OLS <- estimates_women_OLS %>% 
    mutate(lo = estimates - 1.96*se, hi = estimates + 1.96*se,
           sex = "f")
  
  estimates_OLS <- rbind(estimates_men_OLS,estimates_women_OLS) %>% 
    mutate(method = "OLS")
  
  estimates <- rbind(estimates_OLS,estimates_siblings) %>% 
    mutate(age = case_when(childhood_cats == "childhood_catsinfancy" ~ 2,
                           childhood_cats == "childhood_catschild" ~ 6,
                           childhood_cats == "childhood_catspreteen" ~ 10,
                           childhood_cats == "childhood_catsyteen" ~ 14,
                           childhood_cats == "childhood_catsoteen" ~ 18)) %>% 
    mutate(sex = factor(sex, levels = c("m","f")))
  
  adult_diff <- ggplot(estimates, aes(x = age, y = estimates, group = sex)) +
    geom_line(aes(group = interaction(method,sex), linetype = method, col = sex)) +
    geom_pointrange(aes(ymin = lo, ymax = hi, shape = sex, col = sex), size = 0.5, position = position_dodge(width=1)) +
    geom_hline(yintercept = 0, linetype = "longdash") +
    scale_x_continuous(breaks = seq(2,19,by=4)) +
    scale_linetype_manual(values = c("dashed","solid"), labels = c("OLS","FE"), breaks = c("OLS","FE")) +
    scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
    scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
    labs(shape = NULL, color = NULL, linetype = NULL, y = yaxis_title,
         x = "Age at last childhood migration") +
    guides(linetype = guide_legend(order = 1),
           color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
           shape = "none")
  
  min_y <- min(ggplot_build(peri_diff)$layout$panel_scales_y[[1]]$range$range[1],
               ggplot_build(post_diff)$layout$panel_scales_y[[1]]$range$range[1],
               ggplot_build(adult_diff)$layout$panel_scales_y[[1]]$range$range[1])
  
  max_y <- max(ggplot_build(peri_diff)$layout$panel_scales_y[[1]]$range$range[2],
               ggplot_build(post_diff)$layout$panel_scales_y[[1]]$range$range[2],
               ggplot_build(adult_diff)$layout$panel_scales_y[[1]]$range$range[2])
  
  combine_diff <- peri_diff + scale_y_continuous(limits = c(min_y,max_y), labels = function(x) x * 100) + ggtitle("Perimarital migration") + 
    post_diff + scale_y_continuous(limits = c(min_y,max_y), labels = function(x) x * 100) + ggtitle("Postmarital migration") + 
    adult_diff + scale_y_continuous(limits = c(min_y,max_y), labels = function(x) x * 100) + ggtitle("All adult migration") +
    plot_layout(axis_titles = "collect", guides = "collect")
  
  if (return == 1) {
    ggsave(paste0("figures/age_diff_return_",distance,"km_",survival,"y.pdf"),combine_diff,width=10,height=6,device=cairo_pdf)
  } else if (onward == 1) {
    ggsave(paste0("figures/age_diff_onward_",distance,"km_",survival,"y.pdf"),combine_diff,width=10,height=6,device=cairo_pdf)
  } else if (onward_plus == 1) {
    ggsave(paste0("figures/age_diff_onward_plus_",distance,"km_",survival,"y.pdf"),combine_diff,width=10,height=6,device=cairo_pdf)
  } else if (return_plus == 1) {
    ggsave(paste0("figures/age_diff_return_plus_",distance,"km_",survival,"y.pdf"),combine_diff,width=10,height=6,device=cairo_pdf)
  } else {
    ggsave(paste0("figures/age_diff_",distance,"km_",survival,"y.pdf"),combine_diff,width=10,height=6,device=cairo_pdf)
  }
  
  peri_models <- list("OLS (all)" = prob_peri_OLS_all, "OLS (sib)" = prob_peri_OLS, "FE" = prob_peri_FE)
  post_models <- list("OLS (all)" = prob_post_OLS_all, "OLS (sib)" = prob_post_OLS, "FE" = prob_post_FE)
  adult_models <- list("OLS (all)" = prob_adult_OLS_all, "OLS (sib)" = prob_adult_OLS, "FE" = prob_adult_FE)
  
  return(list("Perimarital" = peri_models, "Postmarital" = post_models, "All adult" = adult_models))
  
}

# Figure A6
make_figures(distance = 5)
make_figures(return_plus = 1, distance = 5)
make_figures(onward_plus = 1, distance = 5)

# Figure A7
make_figures(distance = 25)
make_figures(return_plus = 1, distance = 25)
make_figures(onward_plus = 1, distance = 25)

# Figure A8
make_figures(survival = 40)
make_figures(return_plus = 1, survival = 40)
make_figures(onward_plus = 1, survival = 40)

# Figure 12, 13, 14 (and saving the output to make tables)
models_total <- make_figures()
models_return_plus <- make_figures(return_plus = 1)
models_onward_plus <- make_figures(onward_plus = 1)


# Make tables A5, A6, A7

gm <- tibble::tribble(
  ~raw,        ~clean,          ~fmt,
  "nobs",      "N",             0,
  "r.squared", "$R^2$", 2,
  "logLik",      "Log-likelihood",             0,
  "rmse", "RMSE", 2,
  )

f <- function(x) {
  y <- round(x * 100, 1) + 0
  sub("^(-?)0\\.", "\\1.", formatC(y, digits = 1, format = "f"))
}


glance_custom.fixest <- function(x, ...) {
  data.frame(logLik = as.numeric(logLik(x)))
}

# Table A5
modelsummary(models_total, shape = "cbind", estimate = "{estimate} ({std.error})", statistic = NULL, vcov=~family_id, rename_coef = T,
             coef_map = c(childhood_catsinfancy = "0-3 y/o [ref: no mig]", childhood_catschild = "4-7 y/o", childhood_catspreteen = "8-11 y/o", 
                          childhood_catsyteen = "12-15 y/o", childhood_catsoteen = "16+ y/o",
                          female = "Gender (female = 1)", brank_cat2 = "Secondborn [ref: firstborn]",brank_cat3="Thirdborn", `brank_cat4+` = "Fourthborn +", 
                          year_DOB = "Year of birth", year_DOB2 = "Year of birth${}^2/1000$",
                          year_parish = "Year of parish foundation", year_parish2 = "Year of foundation${}^2/1000$", 
                          urban1 = "Urban parish",
                          lat = "Latitude", lng = "Longitude", 
                          `childhood_catsinfancy:female` = "Gender $\\times$ 0-3 y/o", `childhood_catschild:female` = "Gender $\\times$ 4-7 y/o",
                          `childhood_catspreteen:female` = "Gender $\\times$ 8-11 y/o", `childhood_catsyteen:female` = "Gender $\\times$ 12-15 y/o", `childhood_catsoteen:female` = "Gender $\\times$ 16+ y/o",
                          `lat:lng` = "Latitude $\\times$ Longitude", 
                          nsibs_em="Family size", 
                          index_fnames_norm = "SES index",index_fnames_norm2 = "SES index${}^2$"),
             fmt = f,
             gof_map = gm,
             output = "tinytable",
             title = "Full regression results for models predicting the effect of age at childhood migration on migration in adulthood (return and onward combined)\\label{tab:total}",
             notes = "Note: Standard errors for FE models are clustered at the family level. The models titled ``OLS (all)'' are run on the full sample, while the models titled ``OLS (sib)'' are run on the siblings sample. For ease of interpretation, coefficients are multipled by 100, indicating change in percentage points.") |> 
  style_tt(fontsize = 0.2) |>
  theme_latex(inner="colsep=3.5pt") |>
  style_tt("groupj", italic = TRUE, fontsize = 0.8) |>
  style_tt("notes", italic = TRUE, fontsize = 0.6) |>
  save_tt(output = "tables/models_total.tex", overwrite = T)

  # Table A6
  modelsummary(models_onward_plus, shape = "cbind", estimate = "{estimate} ({std.error})", statistic = NULL, vcov=~family_id, rename_coef = T,
               coef_map = c(childhood_catsinfancy = "0-3 y/o [ref: no mig]", childhood_catschild = "4-7 y/o", childhood_catspreteen = "8-11 y/o", 
                            childhood_catsyteen = "12-15 y/o", childhood_catsoteen = "16+ y/o",
                            female = "Gender (female = 1)", brank_cat2 = "Secondborn [ref: firstborn]",brank_cat3="Thirdborn", `brank_cat4+` = "Fourthborn +", 
                            year_DOB = "Year of birth", year_DOB2 = "Year of birth${}^2/1000$",
                            year_parish = "Year of parish foundation", year_parish2 = "Year of foundation${}^2/1000$", 
                            urban1 = "Urban parish",
                            lat = "Latitude", lng = "Longitude", 
                            `childhood_catsinfancy:female` = "Gender $\\times$ 0-3 y/o", `childhood_catschild:female` = "Gender $\\times$ 4-7 y/o",
                            `childhood_catspreteen:female` = "Gender $\\times$ 8-11 y/o", `childhood_catsyteen:female` = "Gender $\\times$ 12-15 y/o", `childhood_catsoteen:female` = "Gender $\\times$ 16+ y/o",
                            `lat:lng` = "Latitude $\\times$ Longitude", 
                            nsibs_em="Family size", 
                            index_fnames_norm = "SES index",index_fnames_norm2 = "SES index${}^2$"),
               fmt = f,
               gof_map = gm,
               output = "tinytable",
               title = "Full regression results for models predicting the effect of age at childhood migration on onward migration in adulthood\\label{tab:onward}",
               notes = "Note: Standard errors for FE models are clustered at the family level. The models titled ``OLS (all)'' are run on the full sample, while the models titled ``OLS (sib)'' are run on the siblings sample. For ease of interpretation, coefficients are multipled by 100, indicating change in percentage points.") |>
    style_tt(fontsize = 0.2) |>
    theme_latex(inner="colsep=3.5pt") |>
    style_tt("groupj", italic = TRUE, fontsize = 0.8) |>
    style_tt("notes", italic = TRUE, fontsize = 0.6) |>
    save_tt(output = "tables/models_onward_plus.tex", overwrite = T)
  
  # Table A7
  modelsummary(models_return_plus, shape = "cbind", estimate = "{estimate} ({std.error})", statistic = NULL, vcov=~family_id, rename_coef = T,
               coef_map = c(childhood_catsinfancy = "0-3 y/o [ref: no mig]", childhood_catschild = "4-7 y/o", childhood_catspreteen = "8-11 y/o", 
                            childhood_catsyteen = "12-15 y/o", childhood_catsoteen = "16+ y/o",
                            female = "Gender (female = 1)", brank_cat2 = "Secondborn [ref: firstborn]",brank_cat3="Thirdborn", `brank_cat4+` = "Fourthborn +", 
                            year_DOB = "Year of birth", year_DOB2 = "Year of birth${}^2/1000$",
                            year_parish = "Year of parish foundation", year_parish2 = "Year of foundation${}^2/1000$", 
                            urban1 = "Urban parish",
                            lat = "Latitude", lng = "Longitude", 
                            `childhood_catsinfancy:female` = "Gender $\\times$ 0-3 y/o", `childhood_catschild:female` = "Gender $\\times$ 4-7 y/o",
                            `childhood_catspreteen:female` = "Gender $\\times$ 8-11 y/o", `childhood_catsyteen:female` = "Gender $\\times$ 12-15 y/o", `childhood_catsoteen:female` = "Gender $\\times$ 16+ y/o",
                            `lat:lng` = "Latitude $\\times$ Longitude", 
                            nsibs_em="Family size", 
                            index_fnames_norm = "SES index",index_fnames_norm2 = "SES index${}^2$"),
               fmt = f,
               gof_map = gm,
               output = "tinytable",
               title = "Full regression results for models predicting the effect of age at childhood migration on return migration in adulthood\\label{tab:return}",
               notes = "Note: Standard errors for FE models are clustered at the family level. The models titled ``OLS (all)'' are run on the full sample, while the models titled ``OLS (sib)'' are run on the siblings sample. For ease of interpretation, coefficients are multipled by 100, indicating change in percentage points.") |>
    style_tt(fontsize = 0.2) |>
    theme_latex(inner="colsep=3.5pt") |>
    style_tt("groupj", italic = TRUE, fontsize = 0.8) |>
    style_tt("notes", italic = TRUE, fontsize = 0.6) |>
    save_tt(output = "tables/models_return_plus.tex", overwrite = T)

  rm(list = ls())