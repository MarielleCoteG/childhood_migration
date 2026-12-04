# Côté-Gendreau 2026
# This file produces Figure A3

# Packages we need
list_packages <- c("data.table","lubridate","geosphere","readr","readxl","ggplot2","tidytable")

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
                  panel.grid = element_line(linewidth = 0.2, color = "gray"),
                  plot.margin = unit(c(0.5,0,0,0), "lines"),
                  plot.title = element_text(hjust = 0.5, size = 14)))

intervals_i <- read_csv("register/intervals_i_clean.csv",show_col_types = FALSE)

sample <- read_csv("data_modif/inds_mig_status_lifecourse_10.csv",show_col_types = FALSE)

# Get person-years

# Get the full range of years in the data
all_years <- seq(1620,1861)

dt <- as.data.table(intervals_i)
dt[, Date_from := as.Date(Date_from)]
dt[, Date_to   := as.Date(Date_to)]
dt[, row_id    := .I]
dt[, yr_from   := year(Date_from)]
dt[, yr_to     := year(Date_to)]

# Expand each interval into one row per year it spans
expanded <- dt[, .(year = yr_from:yr_to), by = row_id]

# Join back interval info
expanded <- dt[expanded, on = "row_id"]

# Vectorised exposure calculation
expanded[, yr_start      := as.Date(paste0(year, "-01-01"))]
expanded[, yr_end        := as.Date(paste0(year, "-12-31"))]
expanded[, overlap_start := pmax(Date_from, yr_start)]
expanded[, overlap_end   := pmin(Date_to,   yr_end)]
expanded[, exposure      := as.numeric(overlap_end - overlap_start + 1) /
           as.numeric(yr_end - yr_start + 1)]

# Aggregate
result <- expanded[, .(total_exposure = sum(exposure)), by = .(CodeLocation, year)]
setorder(result, CodeLocation, year)

# Urban parishes: only Montreal, Quebec City, Trois-Rivières and Sherbrooke (and protestant, hospitals, ethnic churches)
mtl <- c(3901,3906,3902,31877,31859,3915)
qc <- c(4501,4504,31543,4505,4503,4502,4507,4506)
tr <- c(6001,6002)
sherbrooke <- c(5501)

urban_parishes <- c(mtl,qc,tr,sherbrooke)

prop_urban <- result %>% 
  mutate(urban = if_else(CodeLocation %in% urban_parishes,1,0)) %>% 
  group_by(urban,year) %>% 
  summarize(total_exposure = sum(total_exposure)) %>% 
  group_by(year) %>% 
  add_tally(total_exposure) %>% 
  filter(urban == 1) %>% 
  mutate(prop_urban = total_exposure/n) %>% 
  ungroup()

growth_rates <- prop_urban %>% 
  select(n,year) %>% 
  arrange(year) %>% 
  mutate(n_lagged = lag(n),
         growth_rate = n/n_lagged-1)

# Get average growth rate of the population (used to get doubling time cited in the paper)
# Growth rates start falling around 1825 because the exposure gradually underestimates the population (due to right censoring in 1861)
print("Average growth rate between 1700 and 1825:")
print(mean(growth_rates %>% filter(between(year,1700,1825)) %>% pull(growth_rate)))

DOBs <- sample %>% 
  filter(flag_50 == 1) %>% 
  group_by(year_DOB) %>% 
  summarize(n = n()) %>% 
  mutate(prop_DOB = n/sum(.$n))

scale_factor <- max(prop_urban$prop_urban) / (max(DOBs$n) + 50)

# Figure A3
plot_prop_urban <- ggplot(prop_urban, aes(x = year, y = prop_urban)) +
  geom_line() +
  geom_line(data = DOBs, aes(x = year_DOB, y = n * scale_factor),
            color = "grey60", linewidth = 0.4) +
  scale_x_continuous(limits = c(1640,1861), expand = c(0,0)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0), breaks = seq(0, 1, by = 0.2),
                     sec.axis = sec_axis(~ . / scale_factor,
                                         name = "Distribution of sample members by year of birth",
                        breaks = scales::pretty_breaks(n = 4))) +
  labs(x = "Year", y = "Proportion registered in urban parishes")

suppressWarnings(ggsave(paste0("figures/plot_prop_urban.pdf"),plot_prop_urban,width=10,height=6,device=cairo_pdf))

rm(list = ls())