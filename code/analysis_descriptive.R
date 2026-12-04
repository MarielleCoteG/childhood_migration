# Côté-Gendreau 2026
# This file produces the figures and tables made from linear probability models

# Packages we need
list_packages <- c("lubridate","ggplot2","readr","emmeans","tidytable","patchwork","performance","tinytable","modelsummary","grid")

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
                  axis.ticks.x=element_blank(),
                  plot.margin = unit(c(0,0,0,0), "lines"),
                  panel.grid = element_blank(),
                  plot.title = element_text(hjust = 0.5, size = 14)))

make_figures <- function(var = "age", distance = 10, return = 0, onward = 0, return_plus = 0, onward_plus = 0, survival = 50, out = "fig", save = F) {
  
  if (return == 1) {
    name_file <- paste0("data_modif/inds_mig_status_return_", distance, ".csv")
    title <- "Return migration"
  } else if (onward == 1) {
    name_file <- paste0("data_modif/inds_mig_status_onward_", distance, ".csv")
    title <- "Onward migration"
  } else if (return_plus == 1) {
    name_file <- paste0("data_modif/inds_mig_status_return_plus_",distance,".csv")
    title <- "Return migration"
  } else if (onward_plus == 1) {
    name_file <- paste0("data_modif/inds_mig_status_onward_plus_",distance,".csv")
    title <- "Onward migration"
  } else {
    name_file <- paste0("data_modif/inds_mig_status_lifecourse_", distance, ".csv")
    title <- "Total migration"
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
    mutate(n_c = case_when(is.na(n_c) ~ "0",
                           n_c == 1 ~ "1",
                           n_c == 2 ~ "2",
                           n_c == 3 ~ "3",
                           T ~ "4+")) %>%
    mutate(n_c = factor(n_c, levels = c("0","1","2","3","4+"))) %>% 
    mutate(brank_cat = case_when(brank_em_sex == 1 ~ "1",
                                 brank_em_sex == 2 ~ "2",
                                 brank_em_sex == 3 ~ "3",
                                 T ~ "4+")) %>% 
    mutate(max_dist_cat = case_when(is.na(max_dist_c) ~ "None",
                                    max_dist_c < 10 ~ "<10",
                                    max_dist_c < 15 ~ "10-14",
                                    max_dist_c < 25 ~ "15-24",
                                    max_dist_c < 50 ~ "25-49",
                                    max_dist_c < 100 ~ "50-99",
                                    T ~ "100+")) %>% 
    mutate(max_dist_cat = factor(max_dist_cat, levels = c("None","<10","10-14","15-24","25-49","50-99","100+"))) %>% 
    mutate(perimarital = as.numeric(paste(perimarital)),
           adulthood = as.numeric(paste(adulthood)),
           tot_adult = pmax(perimarital,adulthood),
           index_fnames_norm2 = index_fnames_norm**2,
           Sex = factor(Sex, levels = c("m","f"))) %>% 
    mutate(year_DOB2 = year_DOB2/1000,
           year_parish2 = year_parish2/1000,
           urban = factor(urban))
  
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
  
  combined <- NULL
  
  # Age at childhood migration
  if (var == "age") {
  
    prob_peri <- lm(perimarital ~ childhood_cats*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                      year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                      lat * lng,
                    inds_mig_status)
    
    estimates_prop_peri <- emmip(prob_peri, childhood_cats ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    peri_age <- ggplot(estimates_prop_peri,aes(x = childhood_cats, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +
      labs(y = title, x = "Age at last childhood migration",
           shape = NULL, color = NULL) +
      scale_x_discrete(labels=c("None","0-3","4-7","8-11","12-15","16+")) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
          guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
                 shape = "none")
    
    prob_post <- lm(adulthood ~ childhood_cats*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                      year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                      lat * lng,
                    inds_mig_status)
    
    estimates_prop_post <- emmip(prob_post, childhood_cats ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    post_age <- ggplot(estimates_prop_post,aes(x = childhood_cats, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Age at last childhood migration",
           shape = NULL, color = NULL) +
      scale_x_discrete(labels=c("None","0-3","4-7","8-11","12-15","16+")) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    prob_adult <- lm(tot_adult ~ childhood_cats*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                       year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                       lat * lng,
                     inds_mig_status)
    
    estimates_prop_adult <- emmip(prob_adult, childhood_cats ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    adult_age <- ggplot(estimates_prop_adult,aes(x = childhood_cats, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Age at last childhood migration",
           shape = NULL, color = NULL) +
      scale_x_discrete(labels=c("None","0-3","4-7","8-11","12-15","16+")) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    min_y <- min(ggplot_build(peri_age)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(post_age)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(adult_age)$layout$panel_scales_y[[1]]$range$range[1])
    
    max_y <- max(ggplot_build(peri_age)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(post_age)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(adult_age)$layout$panel_scales_y[[1]]$range$range[2])
    
    combined <- peri_age + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Perimarital migration") + 
      post_age + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Postmarital migration") + 
      adult_age + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("All adult migration") +
      plot_layout(axis_titles = "collect")
    
    if (save == T) {
      ggsave(paste0("figures/age_pred","_",distance,"km_",survival,"y.pdf"),combined,width=10,height=6,device=cairo_pdf)
    }
    
    if (out == "table") {
      
      model_list <- list("Perimarital" = prob_peri, "Postmarital" = prob_post, "All adult" = prob_adult)
      
      return(model_list)
    }
  }
  
  # Number of moves
  else if (var == "n") {
    
    prob_peri_n <- lm(perimarital ~ n_c*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                        lat * lng,
                      inds_mig_status)
    
    estimates_prop_peri_n <- emmip(prob_peri_n, n_c ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    peri_n <- ggplot(estimates_prop_peri_n,aes(x = n_c, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Number of childhood moves",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    prob_post_n <- lm(adulthood ~ n_c*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                        year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                        lat * lng,
                      inds_mig_status)
    
    estimates_prop_post_n <- emmip(prob_post_n, n_c ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    post_n <- ggplot(estimates_prop_post_n,aes(x = n_c, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Number of childhood moves",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    prob_adult_n <- lm(tot_adult ~ n_c*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                         year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                         lat * lng,
                       inds_mig_status)
    
    estimates_prop_adult_n <- emmip(prob_adult_n, n_c ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    adult_n <- ggplot(estimates_prop_adult_n,aes(x = n_c, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Number of childhood moves",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    min_y <- min(ggplot_build(peri_n)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(post_n)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(adult_n)$layout$panel_scales_y[[1]]$range$range[1])
    
    max_y <- max(ggplot_build(peri_n)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(post_n)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(adult_n)$layout$panel_scales_y[[1]]$range$range[2])
    
    combined <- peri_n + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Perimarital migration") + 
      post_n + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Postmarital migration") + 
      adult_n + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("All adult migration") +
      plot_layout(axis_titles = "collect")
    
    if (out == "table") {
      
      model_list <- list("Perimarital" = prob_peri_n, "Postmarital" = prob_post_n, "All adult" = prob_adult_n)
      
      return(model_list)
    }
    
    if (save == T) {
      ggsave(paste0("figures/number_moves_pred","_",distance,"km_",survival,"y.pdf"),combined,width=10,height=6,device=cairo_pdf)
    }
  }
  
  # Distance
  if (var == "dist") {
    
    prob_peri_dist <- lm(perimarital ~ max_dist_cat*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                           year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                           lat * lng,
                         inds_mig_status)
    
    estimates_prop_peri_dist <- emmip(prob_peri_dist, max_dist_cat ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    peri_dist <- ggplot(estimates_prop_peri_dist,aes(x = max_dist_cat, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Maximum distance moved in childhood",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    prob_post_dist <- lm(adulthood ~ max_dist_cat*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                           year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                           lat * lng,
                         inds_mig_status)
    
    estimates_prop_post_dist <- emmip(prob_post_dist, max_dist_cat ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    post_dist <- ggplot(estimates_prop_post_dist,aes(x = max_dist_cat, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Maximum distance moved in childhood",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    prob_adult_dist <- lm(tot_adult ~ max_dist_cat*Sex + brank_cat + nsibs_em + index_fnames_norm + index_fnames_norm2 +
                            year_parish + year_parish2 + urban + year_DOB + year_DOB2 +
                            lat * lng,
                          inds_mig_status)
    
    estimates_prop_adult_dist <- emmip(prob_adult_dist, max_dist_cat ~ Sex, type = "response", cov.reduce = median, weights = "proportional", plotit = F, CIs = T)
    
    adult_dist <- ggplot(estimates_prop_adult_dist,aes(x = max_dist_cat, y = yvar, group = Sex)) +
      geom_pointrange(aes(ymin = LCL, ymax = UCL, shape = Sex, color = Sex), 
                      position = position_dodge(width = 0.4),
                      size = 0.45) +      
      labs(y = title, x = "Maximum distance moved in childhood",
           shape = NULL, color = NULL) +
      scale_shape_manual(values = c(16,17), breaks = c("f","m"), labels = c("Female","Male")) +
      scale_color_manual(values = c("darkred","#377EB8FF"), breaks = c("f","m"), labels = c("Female","Male")) +
      geom_vline(xintercept = c(1.5), linetype = "dotted") +
      theme(legend.position = "inside",
            legend.position.inside = c(0.98,0.03),
            legend.background = element_blank(),
            legend.box.background = element_rect(colour = "black"),
            legend.justification = c("right", "bottom")) +
      guides(color = guide_legend(order = 2, reverse = T, override.aes = list(shape = c(17, 16))), 
             shape = "none")
    
    min_y <- min(ggplot_build(peri_dist)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(post_dist)$layout$panel_scales_y[[1]]$range$range[1],
                 ggplot_build(adult_dist)$layout$panel_scales_y[[1]]$range$range[1])
    
    max_y <- max(ggplot_build(peri_dist)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(post_dist)$layout$panel_scales_y[[1]]$range$range[2],
                 ggplot_build(adult_dist)$layout$panel_scales_y[[1]]$range$range[2])
    
    combined <- peri_dist + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Perimarital migration") + 
      post_dist + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("Postmarital migration") + 
      adult_dist + scale_y_continuous(limits = c(min_y,max_y)) + ggtitle("All adult migration") +
      plot_layout(axis_titles = "collect")
    
    if (save == T) {
      ggsave(paste0("figures/dist_pred","_",distance,"km_",survival,"y.pdf"),combined,width=10,height=6,device=cairo_pdf)
    }
    
    if (out == "table") {
      
      model_list <- list("Perimarital" = prob_peri_dist, "Postmarital" = prob_post_dist, "All adult" = prob_adult_dist)
      
      return(model_list)
    }
  }
  
  return(combined)
} 

combine_figures <- function(distance = 10, survival = 50) {
  
  figs_age_total <- make_figures(var = "age", distance = distance, survival = survival)
  figs_age_return_plus <- make_figures(var = "age", distance = distance, return_plus = 1, survival = survival)
  figs_age_onward_plus <- make_figures(var = "age", distance = distance, onward_plus = 1, survival = survival)
  
  figs_n_total <- make_figures(var = "n", distance = distance, survival = survival)
  figs_n_return_plus <- make_figures(var = "n", distance = distance, return_plus = 1, survival = survival)
  figs_n_onward_plus <- make_figures(var = "n", distance = distance, onward_plus = 1, survival = survival)
  
  figs_dist_total <- make_figures(var = "dist", distance = distance, survival = survival)
  figs_dist_return_plus <- make_figures(var = "dist", distance = distance, return_plus = 1, survival = survival)
  figs_dist_onward_plus <- make_figures(var = "dist", distance = distance, onward_plus = 1, survival = survival)
  
  title1 <- wrap_elements(panel = textGrob("Perimarital migration", 
                                           gp = gpar(fontsize = 14,
                                                     fontfamily = "Arial")))
  title2 <- wrap_elements(panel = textGrob("Postmarital migration", 
                                           gp = gpar(fontsize = 14,
                                                     fontfamily = "Arial")))
  title3 <- wrap_elements(panel = textGrob("All adult migration", 
                                           gp = gpar(fontsize = 14,
                                                     fontfamily = "Arial")))
  
  combined_dist <- title1 + title2 + title3 +
    figs_dist_total[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_total[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_total[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") + 
    figs_dist_onward_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_onward_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_onward_plus[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") +
    figs_dist_return_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_return_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_dist_return_plus[[3]] + ggtitle(NULL) + 
    plot_layout(ncol = 3, axis_titles = "collect", axes = "collect",
                heights = c(0.1,1,1,1))
  
  ggsave(paste0("figures/dist_pred_combined_plus","_",distance,"km_",survival,"y.pdf"),combined_dist,width=10,height=10,device=cairo_pdf)
  
  combined_n <- title1 + title2 + title3 +
    figs_n_total[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_total[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_total[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") + 
    figs_n_onward_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_onward_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_onward_plus[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") +
    figs_n_return_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_return_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_n_return_plus[[3]] + ggtitle(NULL) + 
    plot_layout(ncol = 3, axis_titles = "collect", axes = "collect",
                heights = c(0.1,1,1,1))
  
  ggsave(paste0("figures/n_pred_combined_plus","_",distance,"km_",survival,"y.pdf"),combined_n,width=10,height=10,device=cairo_pdf)
  
  combined_age <- title1 + title2 + title3 +
    figs_age_total[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_total[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_total[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") + 
    figs_age_onward_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_onward_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_onward_plus[[3]] + ggtitle(NULL) + guides(shape = "none", color = "none") +
    figs_age_return_plus[[1]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_return_plus[[2]] + ggtitle(NULL) + guides(shape = "none", color = "none") + figs_age_return_plus[[3]] + ggtitle(NULL) + 
    plot_layout(ncol = 3, axis_titles = "collect", axes = "collect",
                heights = c(0.1,1,1,1))
  
  ggsave(paste0("figures/age_pred_combined_plus","_",distance,"km_",survival,"y.pdf"),combined_age,width=10,height=10,device=cairo_pdf)
}

combine_figures()
combine_figures(distance = 5)
combine_figures(distance = 25)
combine_figures(survival = 40)

make_tables <- function(distance = 10, survival = 50) {
  
  reg_n_total <- make_figures(var = "n", distance = distance, survival = survival, out = "table")
  reg_n_return_plus <- make_figures(var = "n", distance = distance, survival = survival, return_plus = 1, out = "table")
  reg_n_onward_plus <- make_figures(var = "n", distance = distance, survival = survival, onward_plus = 1, out = "table")
  
  reg_dist_total <- make_figures(var = "dist", distance = distance, survival = survival, out = "table")
  reg_dist_return_plus <- make_figures(var = "dist", distance = distance, survival = survival, return_plus = 1, out = "table")
  reg_dist_onward_plus <- make_figures(var = "dist", distance = distance, survival = survival, onward_plus = 1, out = "table")
  
  models_dist_plus <- list("Total" = reg_dist_total, "Onward" = reg_dist_onward_plus, "Return" = reg_dist_return_plus)
  models_n_plus <- list("Total" = reg_n_total, "Onward" = reg_n_onward_plus, "Return" = reg_n_return_plus)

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
  
  modelsummary(models_dist_plus, shape = "cbind", estimate = "{estimate} ({std.error})", statistic = NULL, rename_coef = T,
               coef_map = c(`max_dist_cat10-14` = "10-14 km [ref: <10]", `max_dist_cat15-24` = "15-24 km", `max_dist_cat25-49` = "25-49 km", 
                            `max_dist_cat50-99` = "50-99 km", `max_dist_cat100+` = "100+ km",
                            Sexf = "Gender (female = 1)", brank_cat2 = "Secondborn [ref: firstborn]",brank_cat3="Thirdborn", `brank_cat4+` = "Fourthborn +", 
                            year_DOB = "Year of birth", year_DOB2 = "Year of birth${}^2/1000$",
                            year_parish = "Year of parish foundation", year_parish2 = "Year of foundation${}^2/1000$", 
                            urban1 = "Urban parish",
                            lat = "Latitude", lng = "Longitude", 
                            `max_dist_cat10-14:Sexf` = "Gender $\\times$ 10-14 km", `max_dist_cat15-24:Sexf` = "Gender $\\times$ 15-24 km",
                            `max_dist_cat25-49:Sexf` = "Gender $\\times$ 25-49 km", `max_dist_cat50-99:Sexf` = "Gender $\\times$ 50-99 km", `max_dist_cat100+:Sexf` = "Gender $\\times$ 100+ km",
                            `lat:lng` = "Latitude $\\times$ Longitude", 
                            nsibs_em="Family size", 
                            index_fnames_norm = "SES index",index_fnames_norm2 = "SES index${}^2$"),
               fmt = f,
               gof_map = gm,
               output = "tinytable",
               title = "Full regression results for models predicting the effect of distance moved in childhood on migration in adulthood\\label{tab:dist}",
               notes = "Note: For ease of interpretation, coefficients are multipled by 100, indicating change in percentage points.") |>
    style_tt(fontsize = 0.2) |>
    theme_latex(inner="colsep=3.5pt") |>
    style_tt("groupj", italic = TRUE, fontsize = 0.8) |>
    style_tt("notes", italic = TRUE, fontsize = 0.6) |>
    save_tt(output = paste0("tables/models_dist_plus","_",distance,".tex"), overwrite = T)
  
  modelsummary(models_n_plus, shape = "cbind", estimate = "{estimate} ({std.error})", statistic = NULL, rename_coef = T,
               coef_map = c(n_c1 = "1 move [ref: no mig]", n_c2 = "2 moves", n_c3 = "3 moves", 
                            `n_c4+` = "4+ moves", Sexf = "Gender (female = 1)", 
                            brank_cat2 = "Secondborn [ref: firstborn]",brank_cat3="Thirdborn", `brank_cat4+` = "Fourthborn +", 
                            year_DOB = "Year of birth", year_DOB2 = "Year of birth${}^2/1000$",
                            year_parish = "Year of parish foundation", year_parish2 = "Year of foundation${}^2/1000$", 
                            urban1 = "Urban parish",
                            lat = "Latitude", lng = "Longitude", 
                            `n_c1:Sexf` = "Gender $\\times$ 1 move", `n_c2:Sexf` = "Gender $\\times$ 2 moves",
                            `n_c3:Sexf` = "Gender $\\times$ 3 moves", `n_c4+:Sexf` = "Gender $\\times$ 4+ moves",
                            `lat:lng` = "Latitude $\\times$ Longitude", 
                            nsibs_em="Family size", 
                            index_fnames_norm = "SES index",index_fnames_norm2 = "SES index${}^2$"),
               fmt = f,
               gof_map = gm,
               output = "tinytable",
               title = "Full regression results for models predicting the effect of the number of childhood moves on migration in adulthood\\label{tab:n}",
               notes = "Note: For ease of interpretation, coefficients are multipled by 100, indicating change in percentage points.") |>
    style_tt(fontsize = 0.2) |>
    theme_latex(inner="colsep=3.5pt") |>
    style_tt("groupj", italic = TRUE, fontsize = 0.8) |>
    style_tt("notes", italic = TRUE, fontsize = 0.6) |>
    save_tt(output = paste0("tables/models_n_plus","_",distance,".tex"), overwrite = T)
}

make_tables()

rm(list = ls())
