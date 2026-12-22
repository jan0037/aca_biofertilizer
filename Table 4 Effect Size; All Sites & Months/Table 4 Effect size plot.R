library(ggplot2)
library(dplyr)

############################
## LOAD DATA
############################
# height first
height <- read.csv(file.choose(), fileEncoding = "UTF-8-BOM")
# dry mass second
drymass <- read.csv(file.choose(), fileEncoding = "UTF-8-BOM")

months <- c("Jul","Aug","Sep","Oct")
height$Harvest_Month  <- factor(height$Harvest_Month, levels = months)
drymass$Harvest_Month <- factor(drymass$Harvest_Month, levels = months)

############################
## MEAN AND SE
############################
height_sum <- height %>%
  group_by(Treatment, Harvest_Month) %>%
  summarise(mean = mean(Height_EffectSize),
            se = sd(Height_EffectSize) / sqrt(n()), .groups = "drop")

drymass_sum <- drymass %>%
  group_by(Treatment, Harvest_Month) %>%
  summarise(mean = mean(DM_EffectSize),
            se = sd(DM_EffectSize) / sqrt(n()), .groups = "drop")

############################
## PLOTS
############################
p1 <- ggplot(height_sum, aes(Harvest_Month, mean, color = Treatment, group = Treatment)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Height Effect Size Over Time by Treatment", x = NULL, y = "Height (cm)") +
  theme_minimal() +
  theme(legend.position = "none", plot.margin = margin(5, 40, 5, 5))

p2 <- ggplot(drymass_sum, aes(Harvest_Month, mean, color = Treatment, group = Treatment)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Dry Weight Effect Size Over Time by Treatment", x = NULL, y = "Weight (g)") +
  theme_minimal()

############################
## COMBINE AND SAVE
############################
fig <- cbind(ggplotGrob(p1), ggplotGrob(p2))
grid::grid.newpage()
grid::grid.draw(fig)

ggsave("Effect_Size_Figure.png", fig, width = 12, height = 4, dpi = 300, bg = "white")