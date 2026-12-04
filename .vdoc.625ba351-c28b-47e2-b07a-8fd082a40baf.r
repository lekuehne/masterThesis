#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| output: false
# Load required libraries
library(tidyverse)
library(plotly)
library(patchwork)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| warning: false
#| label: fig-OD-fluo-lm-single-dilution
#| fig-cap: Linear correlation of OD$_{600}$ over fluorescence intensity (GFP, RFP) during $log$-phase growth in a monoculture batch experiment for **(A)** *B. subtilis* and **(C)** *P. putida* under well-mixed conditions. Time series growth data for the respective datapoints is shown in panels **(C)** and **(D)**. Inoculation frequencies were OD$_{600}$ = $10^{-3}$ for *B. subtilis* and $10^{-6}$ for *P. putida*, respectively.
#| # Dataset from exp 002 Pp monoculture (time in [h]).
exp002 <- read.csv ("plateReader/002-PP-BS-dil_series/summary_df.csv")

Pp002 <- exp002 %>%
  filter(species == "Pp", dilution == "10^-6", between(time, 17.5, 22.5))

PpOD002 <- ggplot(Pp002, aes(x = time, y = mean_OD)) +
  geom_point() +
  geom_line() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  labs(x = "Time [h]", y = NULL) +
  theme_classic()

# Dataset from exp 004 Bs monoculture (time in [h]).
exp004 <- read.csv ("plateReader/004-BS_BSPP_dil-series/exp004_summary_df.csv")

Bs004 <- exp004 %>%
  filter(species == "B.subtilis", dilution == "10^-3", between(time, 15.5, 22.5))

BsOD004 <- ggplot(Bs004, aes(x = time, y = mean_OD)) +
  geom_point() +
  geom_line() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  labs(x = "Time [h]", y = NULL) +
  theme_classic()

# Linear regression Bs OD over RFP
fit_Bs_single_dil <- lm(mean_OD ~ mean_R, data = Bs004)

Bs_lm_sigle_dil <- ggplot(Bs004, aes(x = mean_R, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbarh(aes(xmin = mean_R - sd_R, xmax = mean_R + sd_R), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5, label = sprintf("R² = %.3f", summary(fit_Bs_single_dil)$r.squared)) +
  labs(x = "RFP fluorescence", y = expression(OD[600])) +
  theme_classic()

# Linear regression Pp OD over GFP
fit_Pp_single_dil <- lm(mean_OD ~ mean_G, data = Pp002)

Pp_lm_sigle_dil <- ggplot(Pp002, aes(x = mean_G, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbar(aes(xmin = mean_G - sd_G, xmax = mean_G + sd_G), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", 
           x = -Inf, y = Inf, 
           hjust = -0.1, vjust = 1.5, 
           label = sprintf("R² = %.3f", summary(fit_Pp_single_dil)$r.squared)) +
  labs(x = "GFP fluorescence", y = expression(OD[600])) +
  theme_classic()

RFP_scale_factor <- 0.00003

BsOD004_all <- exp004 %>%
  filter(species == "B.subtilis", dilution == "10^-3") %>%
    ggplot(aes(x = time, y = mean_OD)) +
    geom_line(colour = "#b1b1b1") +
    geom_line(data = Bs004 %>%
      filter(between(time, 15.5, 22.5)),
      colour = "black", linewidth = 1.1) +

    # RFP 
    geom_line(aes(y = mean_R* RFP_scale_factor), colour = "#ff7e7e") +
    geom_line(data = exp004 %>%
      filter(species == "B.subtilis", dilution == "10^-3", between(time, 15.5, 22.5)),
      aes(y = mean_R* RFP_scale_factor), colour = "#ef3f3f", linewidth = 1.2) +
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / RFP_scale_factor, 
      name = "RFP")) +

    labs(x = "Time [h]", y = NULL) +
    theme_classic()

GFP_scale_factor <- 0.00003

PpOD002_all <- exp002 %>%
  filter(species == "Pp", dilution == "10^-3") %>%
    ggplot(aes(x = time, y = mean_OD)) +
    geom_line(colour = "#b1b1b1") +
    geom_line(data = exp002 %>%
      filter(between(time, 17.5, 22.5)),
      colour = "black", linewidth = 1.1) +

    # GFP 
    geom_line(aes(y = mean_G* GFP_scale_factor), colour = "#8fff7e") +
    geom_line(data = exp002 %>%
      filter(species == "Pp", dilution == "10^-6", between(time, 17.5, 22.5)),
      aes(y = mean_G* GFP_scale_factor), colour = "#3fef3f", linewidth = 1.2) +
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / GFP_scale_factor, 
      name = "GFP")) +

    labs(x = "Time [h]", y = NULL) +
    theme_classic()

wrap_plots(
  Bs_lm_sigle_dil,
  BsOD004_all,
  Pp_lm_sigle_dil,
  PpOD002_all,
  design = "
  AB
  CD
  ",
  widths = c(7, 3)
  ) +
  plot_annotation(tag_levels = "A")
#
#
#
BsOD004_all <- exp004 %>%
  filter(species == "B.subtilis", dilution == "10^-3") %>%
    ggplot(aes(x = time, y = mean_OD)) +
    geom_line(colour = "#b1b1b1") +
    geom_line(data = Bs004 %>%
      filter(between(time, 15.5, 22.5)),
      colour = "black", linewidth = 1.1) +

    # RFP 
    geom_line(aes(y = mean_R* RFP_scale_factor), colour = "#ff7e7e") +
    geom_line(data = exp004 %>%
      filter(species == "B.subtilis", dilution == "10^-3", between(time, 15.5, 22.5)),
      aes(y = mean_R* RFP_scale_factor), colour = "#ef3f3f", linewidth = 1.2) +
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / RFP_scale_factor, 
      name = "RFP fluorescence")) +

    labs(x = "Time [h]", y = NULL) +
    theme_classic()

BsOD004_all

#
#
#
#
#
#
#
BsLOG004_batch <- exp004 %>%
  filter(
    species == "B.subtilis",
    (dilution == "10^-3" & between(time, 15.5, 22.5)) |
    (dilution == "10^-2" & between(time, 7, 15))
  )

#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
