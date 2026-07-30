#code to make enzyme figures
library(ggplot2)
library(ggpattern)
library(tidyverse)

#changeintofactor
Prairiestrip_Rready <- Prairiestrip_Rready %>%
  mutate(Treatments = factor(Treatments, 
                             levels = c("Control", "Annual", "Perennial-1", "Perennial-2")))
#nagtreatments
# Summarize data
nag_sum <- Prairiestrip_Rready %>%
  group_by(Treatments) %>%
  summarise(
    n    = n(),
    mean = mean(NAG, na.rm = TRUE),
    sd   = sd(NAG, na.rm = TRUE),
    se   = sd / sqrt(n)
  )
nag <- ggplot(nag_sum, 
              aes(x = Treatments, y = mean, 
                  fill = Treatments, pattern = Treatments)) +
  geom_col_pattern(
    width = 0.6,
    color = "black",                 # bar border
    fill = "thistle",                # background fill color
    pattern = "circle",          # crosshatch pattern
    pattern_fill = "black",          # color of hatch lines
    pattern_density = 0.05,          # controls how many lines
    pattern_spacing = 0.09,          # space between lines
    pattern_size = 0.05              # thickness of lines
  ) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_y_continuous(limits = c(0, 90), breaks = seq(0, 90, by = 15)) +
  labs(
    x = NULL,
    y = expression(atop(NAG, paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))
  ) + 
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    axis.ticks.x = element_blank(),
    legend.position = "none"
  )

nag

#bgtreatments 
# Summarize data: mean and SE for BG
bg_sum <- Prairiestrip_Rready %>%
  group_by(Treatments) %>%
  summarise(
    n    = n(),
    mean = mean(BG, na.rm = TRUE),
    sd   = sd(BG, na.rm = TRUE),
    se   = sd / sqrt(n)
  )

# Bar chart with thin, slanted stripes
bg <- ggplot(bg_sum, 
             aes(x = Treatments, y = mean, 
                 fill = Treatments, pattern = Treatments)) +
  geom_col_pattern(
    width = 0.6,
    color = "black",                # bar border
    fill = "powderblue",            # bar fill color
    pattern = "stripe",             # diagonal stripes
    pattern_fill = "powderblue",        # stripe color
    pattern_angle = 45,             # 45-degree slant
    pattern_size = 0.15,            # thin stripes
    pattern_spacing = 0.08,         # spacing between stripes
    pattern_density = 0.1           # stripe coverage
  ) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_y_continuous(limits = c(0, 250), breaks = seq(0, 250, by = 50)) +
  labs(
    x = NULL, 
    y = expression(atop(BG, 
                        paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))
  ) + 
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(size = 14), 
    axis.text.y = element_text(size = 14),
    axis.ticks.x = element_blank(),
    legend.position = "none"
  )

bg

#BGmaineffectofdistance

# Summarize BG by Distance
BG_sum <- Prairiestrip_Rready %>%
  mutate(
    Distance_num = as.numeric(Distance),
    Distance     = factor(Distance_num, levels = sort(unique(Distance_num)))
  ) %>%
  group_by(Distance) %>%
  summarise(
    n    = n(),
    mean = mean(BG, na.rm = TRUE),
    sd   = sd(BG, na.rm = TRUE),
    se   = sd / sqrt(n),
    .groups = "drop"
  )

# Plot with stripes
BG_distance <- ggplot(BG_sum, aes(x = Distance, y = mean, pattern = Distance)) +
  geom_col_pattern(
    width = 0.6,
    color = "black",                # bar border
    fill = "powderblue",            # bar fill color
    pattern = "stripe",             # diagonal stripes
    pattern_fill = "powderblue",        # stripe color
    pattern_angle = 45,             # 45-degree slant
    pattern_size = 0.15,            # thin stripes
    pattern_spacing = 0.08,
    pattern_density = 0.1 # more space between stripes
  ) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_y_continuous(limits = c(0, 250), breaks = seq(0, 250, by = 50)) +
  labs(
    x = NULL,
    y = expression(atop(BG,
                        paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x  = element_text(size = 12),
    axis.text.y  = element_text(size = 12),
    axis.ticks.x = element_blank(),
    legend.position = "none"
  )

BG_distance

#nagmaineffectofdistance

# Summarize NAG by Distance
nag_sum <- Prairiestrip_Rready %>%
  mutate(
    Distance_num = as.numeric(Distance),
    Distance     = factor(Distance_num, levels = sort(unique(Distance_num)))
  ) %>%
  group_by(Distance) %>%
  summarise(
    n    = n(),
    mean = mean(NAG, na.rm = TRUE),
    sd   = sd(NAG, na.rm = TRUE),
    se   = sd / sqrt(n),
    .groups = "drop"
  )

# Plot with dotted pattern
nag_distance <- ggplot(nag_sum, 
                       aes(x = Distance, y = mean, pattern = Distance)) +
  geom_col_pattern(
    width = 0.6,
    color = "black",                # border
    fill = "thistle",               # background fill color
    pattern = "circle",             # dotted pattern
    pattern_fill = "black",         # dot color
    pattern_density = 0.05,         # density of dots
    pattern_spacing = 0.09,         # distance between dots
    pattern_size = 0.05             # size of each dot
  ) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_y_continuous(limits = c(0, 90), breaks = seq(0, 90, by = 15)) +
  labs(
    x = NULL,
    y = expression(atop(NAG,
                        paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x  = element_text(size = 12),
    axis.text.y  = element_text(size = 12),
    axis.ticks.x = element_blank(),
    legend.position = "none"
  )

nag_distance

# First layout: BG
BG_plot <- bg | BG_distance

# Add annotation
final_plot <- BG_plot + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12)
    ))

# Second layout: CC treatments side by side (bg | nag)
nag_plot <- nag | nag_distance

# Add annotation
final_plot1 <- nag_plot + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12)
    ),
    caption = "CC Treatments"
  )

# Combine both rows (first row: distance, second row: treatments)
final_combined <- (BG_plot) / (nag_plot)

print(final_combined)

