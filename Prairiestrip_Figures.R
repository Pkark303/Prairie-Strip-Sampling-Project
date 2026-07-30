# Load necessary libraries
library(ggplot2)
library(dplyr)


Prairiestrip_Rready <- Prairiestrip_Rready %>%
  mutate(Treatments = factor(Treatments, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")))

str(Prairiestrip_Rready)
#poxc


poxc = ggplot(Prairiestrip_Rready, aes(x = Distance, y = POXC, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  facet_wrap(~Depth) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(POXC, "(mg kg"^-1~"soil)"))) +  # Correct line break and formatting
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )  # Increase left margin
poxc

#tc

tc = ggplot(Prairiestrip_Rready, aes(x = Distance, y = TC, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  facet_wrap(~Depth) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(SOC, "(g kg"^-1~"soil)"))) + 
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )

tc


#cmin-24
cmin24 = ggplot(Prairiestrip_Rready, aes(x = Distance, y = Cmin24, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  facet_wrap(~Depth) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop("Mineralizable C", "(mg kg"^-1~"soil)")))  +
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )

cmin24


library(patchwork)

theme(strip.text = element_blank())
tc <- tc + theme(strip.text = element_blank())
poxc <- poxc + theme(strip.text = element_blank())
cmin24 <- cmin24 + theme(strip.text = element_blank())

combined <- (tc/poxc/ cmin24) +
  plot_layout(guides = "collect") &  # collect the legends
  theme(
    axis.title.x = element_blank(),
    legend.position = "top",
    legend.key.size = unit(1.5, "cm"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

combined

final_plot <- combined + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12 )
    ),
    caption = "Distance from CC traffic pathway (ft)"
  )

print(final_plot)

poxc <- poxc + guides(color = guide_legend(title = NULL))
tc <- tc + guides(color = guide_legend(title = NULL))
cmin24 <- cmin24 + guides(color = guide_legend(title = NULL))


#nitrogen indicators
#pmn
pmn = ggplot(Prairiestrip_Rready, aes(x = Distance, y = PMN, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  facet_wrap(~Depth) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(PMN, 
                           paste("(", mu*g~N~g^-1~"soil week"^-1, ")")))) +   # Correct line break and formatting
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )  # Increase left margin

pmn

#tn
tn = ggplot(Prairiestrip_Rready, aes(x = Distance, y = TN, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  facet_wrap(~Depth) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(TN, "(g kg"^-1~"soil)"))) + 
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )

tn

library(patchwork)

theme(strip.text = element_blank())
tn <- tn + theme(strip.text = element_blank())
pmn <- pmn + theme(strip.text = element_blank())


combined <- (tn/pmn) +
  plot_layout(guides = "collect") &  # collect the legends
  theme(
    axis.title.x = element_blank(),
    legend.position = "top",
    legend.key.size = unit(1.5, "cm"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

combined

final_plot <- combined + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12 )
    ),
    caption = "Distance from CC traffic pathway (ft)"
  )

print(final_plot)

pmn <- pmn + guides(color = guide_legend(title = NULL))
tn <- tn + guides(color = guide_legend(title = NULL))

#enzyme
bg = ggplot(Prairiestrip_Rready, aes(x = Distance, y = BG, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(BG, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) +  # Correct line break and formatting
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )  # Increase left margin

bg

nag = ggplot(Prairiestrip_Rready, aes(x = Distance, y = NAG, color = Treatments)) +
  geom_point(alpha = 0.6) +
  geom_line(stat = "summary", fun = mean, aes(group = Treatments), size = 1.2) +
  geom_vline(xintercept = 0, color = "red", linetype = "solid", size = 0.7) + 
  scale_x_continuous(breaks = seq(-2, 2, by = 0.5)) + 
  labs(y = expression(atop(Delta~NAG, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) + 
  theme_bw() +
  theme(
    legend.position = "top",
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )
nag

library(patchwork)

theme(strip.text = element_blank())
nag <- nag + theme(strip.text = element_blank())
bg <- bg + theme(strip.text = element_blank())

nag <- nag + guides(color = guide_legend(title = NULL))
bg <- bg + guides(color = guide_legend(title = NULL))


combined <- (bg+nag) +
  plot_layout(guides = "collect") &  # collect the legends
  theme(
    axis.title.x = element_blank(),
    legend.position = "top",
    legend.key.size = unit(1.5, "cm"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

combined

final_plot <- combined + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12 )
    ),
    caption = "Distance from CC traffic pathway (ft)"
  )

print(final_plot)


combined <- (tc/poxc/cmin24/tn/pmn) +
  plot_layout(guides = "collect") &  # collect the legends
  theme(
    axis.title.x = element_blank(),
    legend.position = "top",
    legend.key.size = unit(1.5, "cm"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

combined

final_plot <- combined + 
  plot_annotation(
    theme = theme(
      plot.margin = margin(t = 10),
      plot.caption = element_text(hjust = 0.5, size = 12 )
    )
  )

print(final_plot)
