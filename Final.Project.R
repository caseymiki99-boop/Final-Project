library(ggplot2)
library(lme4)
library(lmerTest)
library(performance)
library(tidyverse)
library(dplyr)
library(ggiraph)
library(emmeans)
library(htmlwidgets)

setwd("/Users/mikiazuma/desktop/STAT745/Final.Project")

FR1_data <- read.csv(file="FR1_etoh copy.csv", header=T, stringsAsFactors = T)
FR5_data <- read.csv(file="FR5_etoh copy.csv", header=T, stringsAsFactors = T)
BEC_data <- read.csv(file="COBRE.BEC.Data copy.csv", header=T, stringsAsFactors = T)
summary(FR1_data)
summary(FR5_data)
View(BEC_data)

FR1_data_average <- FR1_data %>%
  group_by(Schedule.Day, Group, Sex, Condition) %>%
  summarize(meanResponses = mean(Responses, na.rm = TRUE),
            SE = sd(Responses, na.rm = TRUE) / sqrt(sum(!is.na(Responses))),
            .groups = "drop")
View(FR1_data_average)

dodge <- position_dodge(width = 0.4)

#Interactive line graph 
plot_data <- FR1_data_average %>%
  mutate(
    series_id = interaction(Group, Sex),   # no Condition -> links the facets
    tip = paste0(
      "Condition: ", Condition,
      "\nGroup: ", recode(Group, EC = "Enriched", IC = "Isolated", SC = "Standard"),
      "\nSex: ", recode(Sex, F = "Female", M = "Male"),
      "\nDay: ", Schedule.Day,
      "\nMean: ", round(meanResponses, 1),
      "\nSEM: ", round(SE, 1)
    )
  )

p <- ggplot(plot_data,
            aes(x = Schedule.Day, y = meanResponses,
                color = Group, linetype = Sex, shape = Sex,
                group = interaction(Group, Sex),
                tooltip = tip, data_id = series_id)) +
  facet_grid(~ Condition) +
  geom_line_interactive(linewidth = 0.8, position = dodge) +
  geom_errorbar_interactive(aes(ymin = meanResponses - SE,
                                ymax = meanResponses + SE),
                            width = 0.5, position = dodge) +
  geom_point_interactive(size = 2.5, position = dodge) +
  scale_shape_manual(values = c(F = 17, M = 8),
                     labels = c(F = "Female", M = "Male")) +
  scale_linetype_manual(values = c(F = "solid", M = "dashed"),
                        labels = c(F = "Female", M = "Male")) +
  scale_color_manual(values = c(EC = "orange", IC = "#555555", SC = "#4DAF4A"),
                     labels = c(EC = "Enriched", IC = "Isolated", SC = "Standard")) +
  scale_x_continuous(breaks = seq(0, 12, by = 1)) +
  coord_cartesian(ylim = c(0, 120)) +
  labs(x = "Day", y = "Active Lever responses (+/- SEM)",
       color = "Rearing Condition", linetype = "Sex", shape = "Sex") +
  theme(
    axis.title   = element_text(size = 14, face = "bold"),
    axis.text    = element_text(size = 12),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 14, face = "bold")
  )

g <- girafe(
  ggobj = p,
  width_svg = 11, height_svg = 5,
  options = list(
    opts_hover(css = "stroke-width:3px;"),
    opts_hover_inv(css = "opacity:0.15;"),   # fade everything not hovered
    opts_tooltip(css = "background:white;color:black;padding:6px;
                        border:1px solid #888;border-radius:4px;font-size:12px;"),
    opts_toolbar(saveaspng = TRUE)
  )
)
saveWidget(g, "FR1_interactive.html", selfcontained = TRUE)

#Non-interactive
ggplot(FR1_data_average,
       aes(x = Schedule.Day, y = meanResponses,
           color = Group, linetype = Sex, shape = Sex,
           group = interaction(Group, Sex))) +
  facet_grid(~ Condition) +
  geom_line(linewidth = 0.8, position = dodge) +
  geom_point(size = 2.5, position = dodge) +
  geom_errorbar(aes(ymin = meanResponses - SE, ymax = meanResponses + SE),
                width = 0.5, position = dodge) +
  scale_shape_manual(values = c(F = 17, M = 8),
                     labels = c(F = "Female", M = "Male")) +
  scale_linetype_manual(values = c(F = "solid", M = "dashed"),
                        labels = c(F = "Female", M = "Male")) +
  scale_color_manual(values = c(EC = "orange", IC = "#555555", SC = "#4DAF4A"),
                     labels = c(EC = "Enriched", IC = "Isolated", SC = "Standard")) +
  scale_x_continuous(breaks = seq(0, 12, by = 1)) +
  coord_cartesian(ylim = c(0, 120)) +
  labs(x = "Day", y = "Active Lever responses (+/- SEM)") +
  theme(
    axis.title   = element_text(size = 14, face = "bold"),
    axis.text    = element_text(size = 12),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 14, face = "bold"))

#FR5 Interactive Plot
FR5_data_average <- FR5_data %>%
  group_by(Schedule.Day, Group, Sex, Condition) %>%
  summarize(meanResponses = mean(Responses, na.rm = TRUE),
            SE = sd(Responses, na.rm = TRUE) / sqrt(sum(!is.na(Responses))),
            .groups = "drop")
View(FR5_data_average)

plot_data2 <- FR5_data_average %>%
  mutate(
    series_id = interaction(Group, Sex),   # no Condition -> links the facets
    tip = paste0(
      "Condition: ", Condition,
      "\nGroup: ", recode(Group, EC = "Enriched", IC = "Isolated", SC = "Standard"),
      "\nSex: ", recode(Sex, F = "Female", M = "Male"),
      "\nDay: ", Schedule.Day,
      "\nMean: ", round(meanResponses, 1),
      "\nSEM: ", round(SE, 1)
    )
  )

p2 <- ggplot(plot_data2,
            aes(x = Schedule.Day, y = meanResponses,
                color = Group, linetype = Sex, shape = Sex,
                group = interaction(Group, Sex),
                tooltip = tip, data_id = series_id)) +
  facet_grid(~ Condition) +
  geom_line_interactive(linewidth = 0.8, position = dodge) +
  geom_errorbar_interactive(aes(ymin = meanResponses - SE,
                                ymax = meanResponses + SE),
                            width = 0.5, position = dodge) +
  geom_point_interactive(size = 2.5, position = dodge) +
  scale_shape_manual(values = c(F = 17, M = 8),
                     labels = c(F = "Female", M = "Male")) +
  scale_linetype_manual(values = c(F = "solid", M = "dashed"),
                        labels = c(F = "Female", M = "Male")) +
  scale_color_manual(values = c(EC = "orange", IC = "#555555", SC = "#4DAF4A"),
                     labels = c(EC = "Enriched", IC = "Isolated", SC = "Standard")) +
  scale_x_continuous(breaks = seq(0, 12, by = 1)) +
  coord_cartesian(ylim = c(0, 250)) +
  labs(x = "Day", y = "Active Lever responses (+/- SEM)",
       color = "Rearing Condition", linetype = "Sex", shape = "Sex") +
  theme(
    axis.title   = element_text(size = 14, face = "bold"),
    axis.text    = element_text(size = 12),
    legend.text  = element_text(size = 12),
    legend.title = element_text(size = 14, face = "bold")
  )

g2 <- girafe(
  ggobj = p2,
  width_svg = 11, height_svg = 5,
  options = list(
    opts_hover(css = "stroke-width:3px;"),
    opts_hover_inv(css = "opacity:0.15;"),   # fade everything not hovered
    opts_tooltip(css = "background:white;color:black;padding:6px;
                        border:1px solid #888;border-radius:4px;font-size:12px;"),
    opts_toolbar(saveaspng = TRUE)
  )
)
saveWidget(g2, "FR5_interactive.html", selfcontained = TRUE)



#Scatterplot of FR1 and FR5 responses
FR_data <- bind_rows(FR1_data, FR5_data)
View(FR_data)

FR_wide <- FR_data %>%
  group_by(Rat_ID, Sex, Group, Condition, Schedule.of.Reinforcement) %>%
  summarise(mean_resp = mean(Responses, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Schedule.of.Reinforcement,
              values_from = mean_resp,
              names_prefix = "resp_")
View(FR_wide)

ggplot(FR_wide, aes(x = resp_FR1, y = resp_FR5, color = Group, shape = Sex)) +
  geom_point(size = 2.5, alpha = 0.7) +
  scale_shape_manual(values = c("F" = 17, "M" = 8),
                     labels = c("F" = "Female", "M" = "Male")) +
  labs(x = "Mean FR1 active lever presses",
       y = "Mean FR5 active lever presses") 


group_colors <- c(EC = "orange", IC = "#555555", SC = "#4DAF4A")
scale_color_manual(values = group_colors)

ggplot(FR_wide, aes(x = resp_FR1, y = Group, fill = Group)) +
  ggridges::geom_density_ridges(
    alpha = .6,
    stat = "binline",
    bins = 20,
    draw_baseline = FALSE) +
  scale_fill_manual(values = group_colors) +
  labs(x = "Depth", y = "Diamond color") +
  ggridges::theme_ridges(font_size = 11)

ggplot(FR_wide, aes(x = resp_FR5, y = Group, fill = Group)) +
  ggridges::geom_density_ridges(
    alpha = .6,
    stat = "binline",
    bins = 20,
    draw_baseline = FALSE) +
  scale_fill_manual(values = group_colors) +
  labs(x = "Depth", y = "Diamond color") +
  ggridges::theme_ridges(font_size = 11)

library(patchwork)
group_colors <- c(EC = "orange", IC = "#555555", SC = "#4DAF4A")

xr <- range(FR_wide$resp_FR1, na.rm = TRUE)
yr <- range(FR_wide$resp_FR5, na.rm = TRUE)

# center scatter
p_main <- ggplot(FR_wide, aes(x = resp_FR1, y = resp_FR5, color = Group, shape = Sex)) +
  geom_point(size = 2.5, alpha = 0.7) +
  scale_color_manual(values = group_colors) +
  scale_shape_manual(values = c("F" = 17, "M" = 8),
                     labels = c("F" = "Female", "M" = "Male")) +
  coord_cartesian(xlim = xr, ylim = yr) +
  labs(x = "Mean FR1 active lever presses",
       y = "Mean FR5 active lever presses") 
# top density (FR1), legends hidden
p_top <- ggplot(FR_wide, aes(x = resp_FR1, fill = Group)) +
  geom_density(alpha = 0.6, color = NA) +
  scale_fill_manual(values = group_colors) +
  coord_cartesian(xlim = xr) +
  guides(fill = "none") +
  theme_void()

# right density (FR5), legends hidden
p_right <- ggplot(FR_wide, aes(x = resp_FR5, fill = Group)) +
  geom_density(alpha = 0.6, color = NA) +
  scale_fill_manual(values = group_colors) +
  coord_flip(xlim = yr) +
  guides(fill = "none") +
  theme_void()

final_plot <- (p_top + plot_spacer() + p_main + p_right) +
  plot_layout(ncol = 2, nrow = 2,
              widths = c(4, 1), heights = c(1, 4),
              guides = "collect")

final_plot
