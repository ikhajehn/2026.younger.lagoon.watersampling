# ==== Importing Data ==== #

data1 = read.csv("OCEA151_3.csv", header = TRUE)

# ==== Check Data ==== #
head(data1)
tail(data1)

# ==== Library Packages ==== #

# install.packages("dplyr")
# install.packages("ggplot2") 
library(dplyr)
library(ggplot2)

# ==== Data Wrangling with Dplyr ==== #

str(data1)  # check structure of the data 

unique(data1$site)  # make sure there are only two sites: "Beach" and "East Fork"
unique(data1$date)  # make sure there are 8 dates for the 8 sampling dates

data1$phyto_cell_count <- as.numeric(data1$phyto_cell_count)
data1$site <- as.factor(data1$site)
data1$date <- as.Date(data1$date)

str(data1)  # final check

# ==== Check Normality and Variance ==== #

data1 %>%
  filter(site %in% c("Beach","East Fork")) %>%
  group_by(site) %>% 
  summarise(p_val = shapiro.test(GPP_mgC_L_hr)$p.value) # Beach 0.334 EastFork 0.321

data1 %>%
  filter(site %in% c("Beach","East Fork")) %>%
  group_by(site) %>% 
  summarise(p_val = shapiro.test(R_mgC_L_hr)$p.value) # Beach 0.823 EF 0.651

data1 %>%
  filter(site %in% c("Beach","East Fork")) %>%
  group_by(site) %>% 
  summarise(p_val = shapiro.test(NPP_mgC_L_hr)$p.value) # Beach 0.260 EF 0.520

# Productivity is normal for each location

var.test(GPP_mgC_L_hr ~ site, data = data1)  # F = 1.9361 p = 0.3883
var.test(R_mgC_L_hr ~ site, data = data1)    # F = 1.2068 p = 0.8339
var.test(NPP_mgC_L_hr ~ site, data = data1)  # F = 0.80071 p = 0.7008

# Variance is not significantly different -> Conclusion: Use two-sided t-test

t.test(GPP_mgC_L_hr ~  site, data = data1, var.equal=TRUE)  # t = 0.90816 p = 0.3752
t.test(R_mgC_L_hr ~  site, data=data1, var.equal=TRUE)      # t = -1.2051 p = 0.243
t.test(NPP_mgC_L_hr ~  site, data=data1, var.equal=TRUE)    # t = 1.2634 p = 0.2217

# ==== Generating Scatter Plots for GPP, NPP, and R ==== #

## GPP = Gross Primary Productivity
## NPP = Net Primary Productivity 
## R = Respiration

# GPP
ggplot(data1, aes(x = date, y = GPP_mgC_L_hr, color = site)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_x_date(breaks = unique(data1$date), date_labels = "%b %d") +
  labs(x = "Date", y= "GPP (mgC/L·hr)") +
  theme_minimal() +
  theme(
    legend.position = "inside",
    legend.box.background = element_rect(color = "black",linewidth=0.8,fill="white"),
    legend.position.inside = c(0.85, 0.15),
    axis.text.x = element_text(angle = 45,vjust = 1, hjust=1))

# NPP
ggplot(data1, aes(x = date,y = NPP_mgC_L_hr, color = site)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_x_date(breaks = unique(data1$date), date_labels = "%b %d") +
  labs(x = "Date", y = "NPP (mgC/L·hr)") +
  theme_minimal() +
  theme(
    legend.position = "inside",
    legend.box.background = element_rect(color = "black",linewidth=0.8,fill="white"),
    legend.position.inside = c(0.85, 0.15),
    axis.text.x = element_text(angle = 45,vjust = 1, hjust=1))

# R
ggplot(data1 , aes(x = date,y = R_mgC_L_hr, color = site)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_x_date(breaks = unique(data1$date), date_labels = "%b %d")+
  labs(x = "Date", y = "R (mgC/L·hr)") +
  theme_minimal() +
  theme(
    legend.position = "inside",
    legend.box.background = element_rect(color = "black",linewidth=0.8,fill="white"),
    legend.position.inside = c(0.85, 0.15),
    axis.text.x = element_text(angle = 45,vjust = 1, hjust=1))

