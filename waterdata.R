
install.packages(ggplot2)
library(ggplot2)

ggplot(data1, aes(x = date, y = GPP_, color = site)) +
  geom_point(size = 3, alpha = 0.8) +
  scale_x_date(breaks = unique(df$date), date_labels = "%b %d") + 
  geom_smooth(method = "lm") + 
  labs(x = "Date", y = "mgC/L·hr +
  theme_minimal() + 
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.85, 0.15),
    legend.box.background = element_rect(color = "black", linewidth = 0.8, fill = "white"), 
    
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))
