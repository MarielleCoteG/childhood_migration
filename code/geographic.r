# Côté-Gendreau 2026
# This file produces Figures 1 and 7

# Packages we need
list_packages <- c("readr","ggplot2","lubridate","dplyr","tidytable","fastDummies","sf","ggrepel","ggspatial","RColorBrewer")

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
                  panel.grid = element_blank()))

moves_i <- read_csv("register/moves_i.csv",show_col_types = FALSE) %>% 
  mutate(sample = 'all')

inds_mig_status <- read_csv("data_modif/inds_mig_status_lifecourse_10.csv",show_col_types = FALSE) %>% 
  filter(flag_50 == 1) %>% 
  filter(DateM1-DOB < dyears(50))

moves_sample <- moves_i %>% 
  inner_join(select(inds_mig_status, idI = idInd, DOB), by = "idI") %>% 
  filter(Date_move < DOB + dyears(50)) %>% 
  mutate(sample = "sample")

# Urban
mtl <- c(3901,3906,3902,31877,31859,3915)
qc <- c(4501,4504,31543,4505,4503,4502,4507,4506)
tr <- c(6001,6002)
sherbrooke <- c(5501)

urban_parishes <- c(mtl,qc,tr,sherbrooke)

all_moves <- bind_rows(moves_i,moves_sample) %>% 
  select(distance,sample,Par_A,Par_B,new_loc_own,new_loc_p) %>% 
  mutate(between_10_100 = if_else(dplyr::between(distance,10,100),1,0)) %>% 
  filter(!is.na(distance) & distance != 0) %>% 
  mutate(origin = if_else(Par_A %in% urban_parishes, "urban", "rural"),
         destination = if_else(Par_B %in% urban_parishes, "urban", "rural"),
         od = case_when(origin == "urban" & destination == "urban" ~ "uu",
                        origin == "rural" & destination == "urban" ~ "ru",
                        origin == "rural" & destination == "rural" ~ "rr",
                        origin == "urban" & destination == "rural" ~ "ur")) %>% 
  dummy_cols(select_columns = "od")

moves_sample_table <- all_moves %>% 
  group_by(sample) %>% 
  summarize(across(c(between_10_100,new_loc_own,new_loc_p,od_rr,od_uu,od_ur,od_ru), ~mean(.x)))

print("Statistics on the proportion of moves between 10 and 100 km, the proportion of onward moves, and the urban-rural origin-destination distribution:")
print(moves_sample_table)
            
# Make Figure 7
distr_distance_plot <- ggplot(data=all_moves,aes(x=distance)) +
  labs(x="Distance (log scale)", y="Density", col = NULL) +
  geom_density(aes(col = sample), na.rm = TRUE) +
  scale_x_log10(limits = c(0.0999,1500),breaks = c(0.1, 1, 10, 100, 1000), expand = c(0,0)) +
  scale_y_continuous(limits = c(0,1.59), expand = c(0,0), breaks = seq(0,1.5,by=0.5)) +
  geom_vline(xintercept = c(10,233,1.31), linetype = c("longdash","dotted","dotted")) +
  annotate(
    "text",
    x = 600, y = 0.5, hjust=0.5, label = "Montreal -\nQuebec City",
    family = "Arial") +
  annotate("curve", 
           x = 600, y = 0.4, xend = 250, yend = 0.25, 
           arrow = arrow(length = unit(0.3, "cm")), 
           curvature = -0.1, 
           color = "black") +
  annotate(
    "text",
    x = 0.55, y = 0.5, hjust=0.5, label = "Quebec City -\nSaint-Roch",
    family = "Arial") +
  annotate("curve", 
           x = 0.55, y = 0.4, xend = 1.2, yend = 0.2, 
           arrow = arrow(length = unit(0.3, "cm")), 
           curvature = 0.1, 
           color = "black") +
  theme_linedraw(base_family = 'Arial', base_size = 14) + 
  theme(text = element_text(color = "black"),
        axis.text.x = element_text(size = 10),
        plot.margin = unit(c(1,1,1,1), "lines"),
        panel.grid = element_blank(),
        legend.position = "inside",
        legend.position.inside = c(0.98,0.8),
        legend.background = element_blank(),
        legend.text = element_text(size = 14),
        legend.justification = c("right", "bottom")) +
  scale_color_manual(values = c("black","red"),
  labels = c("All","Sample")) 

ggsave("figures/distance.pdf",distr_distance_plot,width=9,height=6,device=cairo_pdf)


# Make Figure 1
parishes <- read_csv("data_modif/parishes.csv",show_col_types = FALSE)

QC <- read_sf(dsn = "data_aux/shapefiles/lpr_000b21a_e", layer ="lpr_000b21a_e") %>% 
  dplyr::filter(PRENAME == "Quebec") %>% 
  st_simplify(., preserveTopology = FALSE, dTolerance = 1000) %>% 
  st_transform(., "+proj=longlat +datum=NAD83")

water <- read_sf(dsn = "data_aux/shapefiles/lhy_000c16a_e", layer ="lhy_000c16a_e") %>% 
  dplyr::filter(HYDROUID == 8105863 | NAME == "Rivière Saguenay / Saguenay River") %>% 
  st_transform(., "+proj=longlat +datum=NAD83")

parishes_indata <- data.frame(CodeLocation = c(moves_sample$Par_A,moves_sample$Par_B)) %>% 
  group_by(CodeLocation) %>% 
  mutate(n = dplyr::n()) %>% 
  ungroup() %>% 
  distinct() %>% 
  arrange(n) %>% 
  left_join(select(parishes,year_parish,CodeLocation = CodeLocation,lng,lat,province_state), by = "CodeLocation") %>% 
  filter(year_parish <= 1861, province_state == "Québec")

coordinate_cities <- data.frame(
  city = c("Montreal","Quebec City"),
  lat = c(45.50466, 46.81363),
  long = c(-73.55681, -71.2057))

spectral_colors <- brewer.pal(11, "Spectral")
spectral_colors[6] <- "#FFFD7F" 

map_parishes <- ggplot() + 
  geom_sf(data=QC, fill = "#f8f8f8") +
  geom_sf(data=water, fill = "white") +
  coord_sf(xlim = c(-77, -61.5), ylim = c(44.95, 50.7)) +
  scale_y_continuous(expand=c(0,0)) +
  geom_point(data = parishes_indata, aes(x = lng, y = lat, fill = year_parish),
             col = "black", stroke = 0.05,
             shape = 21, alpha = 0.9, size = 1.2) +
  scale_fill_gradientn(colors = spectral_colors) +
  geom_text_repel(data = coordinate_cities, aes(x = long, y = lat,label = city), size = 4, vjust = -1, 
                  family = "Arial", fontface="bold", nudge_x = c(-0.8), nudge_y = c(0.8), segment.size = 0.3) +
  labs(fill = "Parish registers started") +
  theme_void(base_family = "Arial", base_size = 12) +
  theme(legend.box="horizontal",
        legend.direction="horizontal",
        legend.position=c(0.75,0.25), 
        legend.text = element_text(size = 12,
                                   margin = margin(t = 3, r = 0, b = 0, l = 0, unit = "pt")),
        legend.title = element_text(size = 12,
                                    margin = margin(t = 0, r = 0, b = 3, l = 0, unit = "pt")),
        plot.margin = unit(c(0,0,0,0),units="mm"),
        legend.key.width  = unit(2.5, "lines"),
        legend.key.height = unit(0.6, "lines")) +
  guides(fill = guide_colorbar(title.position = "top",order=0)) +
  annotation_scale(location = "br",
                   pad_x = unit(0.6, "cm"),
                   text_family = "Arial",
                   text_cex = 0.9)

suppressMessages(ggsave("figures/map_parishes.pdf", device = cairo_pdf, plot=map_parishes, width = 6,height = 3))

rm(list = ls())
