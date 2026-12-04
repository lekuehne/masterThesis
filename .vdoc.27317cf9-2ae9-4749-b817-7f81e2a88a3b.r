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
#
#| label: fig-OD_fluo-all-dilutions
#| fig-cap: OD and GFP/RFP for different inoculation frequencies 


# Bs OD all inoculation frequencies
Bs_OD_all_fq <- exp004 %>%
  filter(species == "B.subtilis") %>%
  ggplot(
    aes(
      x = time, 
      y = mean_OD, 
      colour = dilution
    )
  ) +
  geom_ribbon(
    aes(
      ymin = mean_OD - se_OD,
      ymax = mean_OD + se_OD,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_fill_brewer(palette = "Blues", direction = -1,) +
  scale_colour_brewer(palette = "Blues", direction = -1,) +
  guides(fill = "none") +

  labs(y = expression("OD"[600]), x = "Time [h]") +
  theme_classic()


# Bs RFP all inoculation frequencies
Bs_RFP_all_fq <- exp004 %>%
  filter(species == "B.subtilis") %>%
  ggplot(
    aes(
      x = time, 
      y = mean_R, 
      colour = dilution
    )
  ) +
  geom_ribbon(
    aes(
      ymin = mean_OD - se_R,
      ymax = mean_OD + se_R,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_fill_brewer(palette = "Reds", direction = -1,) +
  scale_colour_brewer(palette = "Reds", direction = -1,) +
  guides(fill = "none") +

  labs(y = "RFP", x = "Time [h]") +
  theme_classic()

# Pp OD all inoculation frequencies
Pp_OD_all_fq <- exp002 %>%
  filter(species == "Pp") %>%
  ggplot(
    aes(
      x = time, 
      y = mean_OD, 
      colour = dilution
    )
  ) +
  geom_ribbon(
    aes(
      ymin = mean_OD - se_OD,
      ymax = mean_OD + se_OD,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_fill_brewer(palette = "Blues", direction = -1,) +
  scale_colour_brewer(palette = "Blues", direction = -1,) +
  guides(fill = "none") +

  labs(y = expression("OD"[600]), x = "Time [h]") +
  theme_classic()


# Pp GFP all inoculation frequencies
Pp_GFP_all_fq <- exp004 %>%
  filter(species == "Pp") %>%
  ggplot(
    aes(
      x = time, 
      y = mean_G, 
      colour = dilution
    )
  ) +
  geom_ribbon(
    aes(
      ymin = mean_OD - se_G,
      ymax = mean_OD + se_G,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_fill_brewer(palette = "Greens", direction = -1,) +
  scale_colour_brewer(palette = "Greens", direction = -1,) +
  guides(fill = "none") +

  labs(y = "GFP", x = "Time [h]") +
  theme_classic()

# Row Headings for wrap_plots
row_Bs <- wrap_elements(
  textGrob("B. subtilis",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)
row_Pp <- wrap_elements(
  textGrob("P. putida",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)

# Plot assembly
wrap_plots(
  row_Bs,
  ,
  Bs004_OD_RFP,
  row_Pp,
  Pp_lm_sigle_dil,
  Pp002_OD_GFP,
  design = "
  ABC
  DEF
  ",
  widths = c(0.5, 5, 5)
) +
  plot_annotation(tag_levels = "A")

#
#
#
#
#
#| warning: false
#| label: fig-OD-fluo-lm-single-dilution
#| fig-cap: Linear correlation of OD$_{600}$ over fluorescence intensity (GFP, RFP) during $log$-phase growth in a monoculture batch experiment for **(A)** *B. subtilis* and **(C)** *P. putida* under well-mixed conditions. Time series growth data for the respective datapoints is shown in panels **(C)** and **(D)**. Inoculation frequencies were OD$_{600}$ = $10^{-3}$ for *B. subtilis* and $10^{-6}$ for *P. putida*, respectively.
#| lightbox:
#|  group: Bs_logtime


RFP_scale_factor <- 0.00005

Bs004_OD_RFP <- Bs004 %>%
    ggplot(aes(x = time, y = mean_OD)) +
    # OD
    geom_line(colour = "#b1b1b1") +
    geom_ribbon(
    aes(
      ymin = mean_OD - se_OD,
      ymax = mean_OD + se_OD
    ),
    fill = "#b1b1b1",
    alpha = 0.2
    ) +
    geom_line(data = Bs004 %>%
      filter(between(time, 15.5, 22.5)),
      colour = "black", linewidth = 1.1) +

    # RFP 
    geom_line(aes(y = mean_R* RFP_scale_factor), colour = "#ff7e7e") +
    geom_ribbon(
      aes(
        ymin = (mean_R - se_R)* RFP_scale_factor,
        ymax = (mean_R + se_R)* RFP_scale_factor
      ),
      fill = "#ff7e7e",
      alpha = 0.4
    ) +
    geom_line(data = Bs004 %>% filter(between(time, 15.5, 22.5)),
      aes(y = mean_R* RFP_scale_factor), colour = "#ff1111", linewidth = 1.2) +

    # RFP second y-axis 
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / RFP_scale_factor, 
      name = "RFP",
      labels = label_number(scale = 1/1000, suffix = "k")
      )
    ) +
    labs(x = "Time [h]", y = NULL) +
    theme_classic() + 
    theme(
      axis.line.y.right = element_line(colour = "#ff7e7e"),
      axis.ticks.y.right = element_line(colour = "#ff7e7e"),
      axis.text.y.right = element_text(colour = "#ff7e7e"),
      axis.title.y.right = element_text(colour = "#ff7e7e"),
    )

# Linear regression Bs OD over RFP
fit_Bs_single_dil <- lm(mean_OD ~ mean_R, data = Bs004 %>% filter(between(time, 15.5, 22.5)))

Bs_lm_sigle_dil <- ggplot(Bs004 %>% filter(between(time, 15.5, 22.5)), aes(x = mean_R, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbarh(aes(xmin = mean_R - sd_R, xmax = mean_R + sd_R), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5, label = sprintf("R² = %.3f", summary(fit_Bs_single_dil)$r.squared)) +
  labs(x = "RFP fluorescence", y = expression(OD[600])) +
  theme_classic()


GFP_scale_factor <- 0.00005

Pp002_OD_GFP <- Pp002 %>%
    ggplot(aes(x = time, y = mean_OD)) +
    # OD
    geom_line(colour = "#b1b1b1") +
    geom_ribbon(
      aes(
        ymin = mean_OD - se_OD,
        ymax = mean_OD + se_OD
      ),
      fill = "#b1b1b1",
      alpha = 0.2
    ) +
    geom_line(data = Pp002 %>%
      filter(between(time, 17.5, 22.5)),
      colour = "black", linewidth = 1.1) +
   
    # GFP 
    geom_line(aes(y = mean_G* GFP_scale_factor), colour = "#00ff00") +
    geom_ribbon(
      aes(
        ymin = (mean_G - se_G)* GFP_scale_factor,
        ymax = (mean_G + se_G)* GFP_scale_factor
      ),
      fill = "#00ff00",
      alpha = 0.2
    ) +
    geom_line(data = Pp002 %>% filter(between(time, 17.5, 22.5)),
      aes(y = mean_G* GFP_scale_factor), colour = "#00bc00", linewidth = 1.2) +

    # Second y-axis for GFP fluorescence
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / GFP_scale_factor, 
        name = "GFP", 
        labels = label_number(scale = 1/1000, suffix = "k"), 
        )
      ) +
    labs(x = "Time [h]", y = NULL) +
    theme_classic() +
    theme(
      axis.line.y.right = element_line(colour = "#00ff00"),
      axis.ticks.y.right = element_line(colour = "#00ff00"),
      axis.text.y.right = element_text(colour = "#00ff00"),
      axis.title.y.right = element_text(colour = "#00ff00"),
    )


# Linear regression Pp OD over GFP
fit_Pp_single_dil <- lm(mean_OD ~ mean_G, data = Pp002 %>% filter(between(time, 17.5, 22.5)))

Pp_lm_sigle_dil <- ggplot(Pp002 %>% filter(between(time, 17.5, 22.5)), aes(x = mean_G, y = mean_OD)) +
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


# Row Headings for wrap_plots
row_A <- wrap_elements(
  textGrob("B. subtilis",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)
row_B <- wrap_elements(
  textGrob("P. putida",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)

# Plot assembly
wrap_plots(
  row_A,
  Bs_lm_sigle_dil,
  Bs004_OD_RFP,
  row_B,
  Pp_lm_sigle_dil,
  Pp002_OD_GFP,
  design = "
  ABC
  DEF
  ",
  widths = c(0.5, 5, 5)
) +
  plot_annotation(tag_levels = "A")
#
#
#
#
#| warning: false
#| label: fig-OD-fluo-lm-single-dilution
#| fig-cap: Linear correlation of OD$_{600}$ over fluorescence intensity (GFP, RFP) during $log$-phase growth in a monoculture batch experiment for **(A)** *B. subtilis* and **(C)** *P. putida* under well-mixed conditions. Time series growth data for the respective datapoints is shown in panels **(C)** and **(D)**. Inoculation frequencies were OD$_{600}$ = $10^{-3}$ for *B. subtilis* and $10^{-6}$ for *P. putida*, respectively.
#| lightbox:
#|  group: Bs_logtime

Bs004_OD_RFP <- Bs004 %>%
    ggplot(aes(x = time, y = mean_OD)) +
    # OD
    geom_line(colour = "#b1b1b1") +
    geom_ribbon(
    aes(
      ymin = mean_OD - se_OD,
      ymax = mean_OD + se_OD
    ),
    fill = "#b1b1b1",
    alpha = 0.2
    ) +
    geom_line(data = Bs004 %>%
      filter(between(time, 15.5, 35)),
      colour = "black", linewidth = 1.1) +

    # RFP 
    geom_line(aes(y = mean_R* RFP_scale_factor), colour = "#ff7e7e") +
    geom_ribbon(
      aes(
        ymin = (mean_R - se_R)* RFP_scale_factor,
        ymax = (mean_R + se_R)* RFP_scale_factor
      ),
      fill = "#ff7e7e",
      alpha = 0.4
    ) +
    geom_line(data = Bs004 %>% filter(between(time, 15.5, 35)),
      aes(y = mean_R* RFP_scale_factor), colour = "#ff1111", linewidth = 1.2) +

    # RFP second y-axis 
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / RFP_scale_factor, 
      name = "RFP",
      labels = label_number(scale = 1/1000, suffix = "k")
      )
    ) +
    labs(x = "Time [h]", y = NULL) +
    theme_classic() + 
    theme(
      axis.line.y.right = element_line(colour = "#ff7e7e"),
      axis.ticks.y.right = element_line(colour = "#ff7e7e"),
      axis.text.y.right = element_text(colour = "#ff7e7e"),
      axis.title.y.right = element_text(colour = "#ff7e7e"),
    )

# Linear regression Bs OD over RFP
fit_Bs_single_dil <- lm(mean_OD ~ mean_R, data = Bs004 %>% filter(between(time, 15.5, 35)))

Bs_lm_sigle_dil <- ggplot(Bs004 %>% filter(between(time, 15.5, 35)), aes(x = mean_R, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbarh(aes(xmin = mean_R - sd_R, xmax = mean_R + sd_R), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5, label = sprintf("R² = %.3f", summary(fit_Bs_single_dil)$r.squared)) +
  labs(x = "RFP fluorescence", y = expression(OD[600])) +
  theme_classic()


GFP_scale_factor <- 0.00005

Pp002_OD_GFP <- Pp002 %>%
    ggplot(aes(x = time, y = mean_OD)) +
    # OD
    geom_line(colour = "#b1b1b1") +
    geom_ribbon(
      aes(
        ymin = mean_OD - se_OD,
        ymax = mean_OD + se_OD
      ),
      fill = "#b1b1b1",
      alpha = 0.2
    ) +
    geom_line(data = Pp002 %>%
      filter(between(time, 17.5, 35)),
      colour = "black", linewidth = 1.1) +
   
    # GFP 
    geom_line(aes(y = mean_G* GFP_scale_factor), colour = "#00ff00") +
    geom_ribbon(
      aes(
        ymin = (mean_G - se_G)* GFP_scale_factor,
        ymax = (mean_G + se_G)* GFP_scale_factor
      ),
      fill = "#00ff00",
      alpha = 0.2
    ) +
    geom_line(data = Pp002 %>% filter(between(time, 17.5, 35)),
      aes(y = mean_G* GFP_scale_factor), colour = "#00bc00", linewidth = 1.2) +

    # Second y-axis for GFP fluorescence
    scale_y_continuous(
      sec.axis = sec_axis( ~ . / GFP_scale_factor, 
        name = "GFP", 
        labels = label_number(scale = 1/1000, suffix = "k"), 
        )
      ) +
    labs(x = "Time [h]", y = NULL) +
    theme_classic() +
    theme(
      axis.line.y.right = element_line(colour = "#00ff00"),
      axis.ticks.y.right = element_line(colour = "#00ff00"),
      axis.text.y.right = element_text(colour = "#00ff00"),
      axis.title.y.right = element_text(colour = "#00ff00"),
    )


# Linear regression Pp OD over GFP
fit_Pp_single_dil <- lm(mean_OD ~ mean_G, data = Pp002 %>% filter(between(time, 17.5, 35)))

Pp_lm_sigle_dil <- ggplot(Pp002 %>% filter(between(time, 17.5, 35)), aes(x = mean_G, y = mean_OD)) +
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


# Row Headings for wrap_plots
row_A <- wrap_elements(
  textGrob("B. subtilis",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)
row_B <- wrap_elements(
  textGrob("P. putida",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)

# Plot assembly
wrap_plots(
  row_A,
  Bs_lm_sigle_dil,
  Bs004_OD_RFP,
  row_B,
  Pp_lm_sigle_dil,
  Pp002_OD_GFP,
  design = "
  ABC
  DEF
  ",
  widths = c(0.5, 5, 5)
) +
  plot_annotation(tag_levels = "A")
#
#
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
#
#
#
#
