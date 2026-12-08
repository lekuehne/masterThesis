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
library(grid)
library(scales)
library(broom)
library(purrr)
library(knitr)
library(crosstalk)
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
# Load datasets from different experiments 

exp002 <- read.csv("plateReader/002-PP-BS-dil_series/summary_df.csv")
Pp002 <- exp002 %>% filter(species == "Pp", dilution == "10^-6")

exp004 <- read.csv("plateReader/004-BS_BSPP_dil-series/exp004_summary_df.csv")
Bs004 <- exp004 %>% filter(species == "B.subtilis", dilution == "10^-3")


#
#
#
#
# Defining color palette for dilutions
conds <- c("10^-1", "10^-2", "10^-3", "10^-4", "10^-5", "10^-6", "10^-7")
cols  <- setNames(rev(RColorBrewer::brewer.pal(7, "Dark2")), conds)

# Reusable scales (ggplot scales are objects, so you can add them to every plot)
scale_col_dil <- scale_colour_manual(
  name   = "Dilution",                          # legend header
  values = cols,
  limits = conds,
  breaks = conds,                               # fixes legend order
  labels = function(x) parse(text = x)          # "10^-1" -> 10⁻¹
)

scale_fill_dil <- scale_fill_manual(
  values = cols,
  guide  = "none"                               # fill never gets a legend
)

# Dummy data layer for proper legend handling
dummy_leg <- data.frame(
  dilution = conds,
  time     = NA_real_,
  y        = NA_real_
)

leg_layer <- geom_line(
  data        = dummy_leg,
  aes(x = time, y = y, colour = dilution),
  inherit.aes = FALSE,
  na.rm       = TRUE
) # Reusable layer (draws nothing, only populates the legend keys)

# Row Headings for wrap_plots
row_Bs <- wrap_elements(
  grid::textGrob("B. subtilis",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)
row_Pp <- wrap_elements(
  grid::textGrob("P. putida",
           rot = 90,
           gp = gpar(fontsize = 18, fontface = "italic")),
  ignore_tag = TRUE
)
#
#
#
#
#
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
  
  leg_layer +
  scale_col_dil +
  scale_fill_dil +
  labs(y = expression("OD"[600]), x = "Time [h]") +
  theme_classic() +
  theme(legend.direction = "horizontal")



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
      ymin = mean_R - se_R,
      ymax = mean_R + se_R,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_col_dil +
  scale_fill_dil +
  scale_y_continuous(labels = scales::label_number(scale = 1/1000, suffix = "k")) +
  labs(y = "RFP", x = "Time [h]") +
  theme_classic() +
  theme(legend.position = "none")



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
  
  scale_col_dil +
  scale_fill_dil +
  labs(y = expression("OD"[600]), x = "Time [h]") +
  theme_classic() +
  theme(legend.position = "none")



# Pp GFP all inoculation frequencies
Pp_GFP_all_fq <- exp002 %>%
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
      ymin = mean_G - se_G,
      ymax = mean_G + se_G,
      fill = dilution
    ),
    alpha = 0.2, colour = NA
  ) +
  geom_line() + 
  
  scale_col_dil +
  scale_fill_dil +
  scale_y_continuous(labels = scales::label_number(scale = 1/1000, suffix = "k")) +
  labs(y = "GFP", x = "Time [h]") +
  theme_classic() +
  theme(legend.position = "none")




# Plot assembly
wrap_plots(
  row_Bs, Bs_OD_all_fq, Bs_RFP_all_fq,
  row_Pp, Pp_OD_all_fq, Pp_GFP_all_fq,
  guide_area(),
  design = "
  ABC
  DEF
  GGG
  ",
  widths  = c(0.5, 5, 5),
  heights = c(10, 10, 1)
) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  guides(
    colour = guide_legend(
      nrow = 1,
      override.aes = list(linewidth = 3.5)
    )
  )

#
#
#
#| echo: true

# Linear regression Bs OD over RFP
fit_Bs_single_dil <- lm(mean_OD ~ mean_R, data = Bs004 %>% filter(between(time, 15.5, 22.5)))

# Linear regression Pp OD over GFP
fit_Pp_single_dil <- lm(mean_OD ~ mean_G, data = Pp002 %>% filter(between(time, 17.5, 22.5)))

#
#
#
#
#
#| warning: false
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


# Plot assembly
wrap_plots(
  row_Bs,
  Bs_lm_sigle_dil,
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
#| warning: false
#| fig-cap: Linear correlation of OD$_{600}$ over fluorescence intensity (GFP, RFP) during $log$-phase growth in a monoculture batch experiment for **(A)** *B. subtilis* and **(C)** *P. putida* under well-mixed conditions. Time series growth data for the respective datapoints is shown in panels **(C)** and **(D)**. Inoculation frequencies were OD$_{600}$ = $10^{-3}$ for *B. subtilis* and $10^{-6}$ for *P. putida*, respectively. For linear regression coefficients see @tbl-lm_values. 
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



# Plot assembly
wrap_plots(
  row_Bs,
  Bs_lm_sigle_dil,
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
#| tbl-cap: Linear regression results for OD$_{600}$ per fluorescence of *B. subtilis* (RFP) and *P. putdia* (GFP) from experiment depicted in @fig-OD-fluo-lm-single-dilution_2 (*B. subtilis* t< 35)

reg_table <- list(B.subtilis = fit_Bs_single_dil, P.putida = fit_Pp_single_dil) %>%
  imap_dfr(function(fit, name) {
    co <- tidy(fit)
    gl <- glance(fit)
    tibble(
      Model         = name,
      Intercept     = co$estimate[1],
      Intercept_SE  = co$std.error[1],
      Slope         = co$estimate[2],
      Slope_SE      = co$std.error[2],
      Slope_p_value = co$p.value[2],
      R2            = gl$r.squared,
      Residual_SE_in_OD   = gl$sigma,
      n             = gl$nobs
    )
  })

# Slope_SE is the standard error of the slope coefficient alone, one number for the whole model. 

kable(reg_table, digits = 6)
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
#| fig-cap: 48 replenishment all conditions.

source("colour_scales.R")

exp013 <- read.csv("plateReader/013_BPN_48h-replenish/exp013_summary_before_dil.csv") %>% mutate(condition = str_remove_all(condition, "\\+"))


exp013 %>% filter(wavelength == "OD600") %>%
ggplot(aes(x = time, y = mean_value, colour = condition)) +
    geom_ribbon(
      aes(
        ymin = (mean_value - se),
        ymax = (mean_value + se),
        fill = condition
      ),
      alpha = 0.1,
      colour = NA
    ) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = expression("OD"[600])) +
    theme_classic()
#
#
#
#
#| fig-cap: 48 replenishment all conditions.

exp013_pre_trunc <- exp013 %>% filter(wavelength == "OD600", between(time, 0, 200)) %>%
ggplot(aes(x = time, y = mean_value, colour = condition)) +
    geom_ribbon(
      aes(
        ymin = (mean_value - se),
        ymax = (mean_value + se),
        fill = condition
      ),
      alpha = 0.1,
      colour = NA
    ) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = expression("OD"[600])) +
    theme_classic()

exp013_pre_trunc
#
#
#
#
#| fig-cap: Semi-continuous mono- and co-culture experiment with media replenishment and culture dilution every 48h. **(A)** OD$_{600}$ and fluorescence measurement

exp013_pre <- exp013
exp013_post <- read.csv("plateReader/013_BPN_48h-replenish/exp013_summary_after_dil.csv") %>% mutate(condition = str_remove_all(condition, "\\+"))

exp013_post_trunc <- exp013_post %>%
  filter(wavelength == "OD600", between(time, 0, 200)) %>%
  ggplot(aes(x = time, y = mean_value, colour = condition)) +
    geom_ribbon(
      aes(
        ymin = (mean_value - se),
        ymax = (mean_value + se),
        fill = condition
      ),
      alpha = 0.1,
      colour = NA
    ) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = expression("OD"[600])) +
    theme_classic()

exp013_pre_trunc + exp013_post_trunc +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  guides(colour = guide_legend(override.aes = list(linewidth = 3.5)))
```
#
#
#
#
#
#| echo: true

# M9 control per wavelength and time point
m9 <- exp013 %>%
  filter(condition == "M9") %>%
  select(wavelength, time, bg_mean = mean_value, bg_sd = sd, bg_se = se)

# Substracting the M9 values (negative/empty control) from all test conditions. 
noise_rem_exp013 <- exp013 %>%
  filter(condition != "M9") %>%
  left_join(m9, by = c("wavelength", "time")) %>%
  mutate(
    mean_value = mean_value - bg_mean,
    sd = sqrt(sd^2 + bg_sd^2),   # error propagation for a difference
    se = sqrt(se^2 + bg_se^2)
  ) %>%
  select(-bg_mean, -bg_sd, -bg_se)

# Pivot wider to give each wavelength one colum for easier plotting
# Remove timepoints after 200h to account for contamination occurence
noise_rem_exp013_pre <- noise_rem_exp013 %>%
  select(condition, time, wavelength, mean_value, sd, se) %>%
  pivot_wider(
    names_from  = wavelength,
    values_from = c(mean_value, sd, se),
    names_glue  = "{wavelength}_{.value}"
  ) %>%
  filter(between(time, 0, 200)) %>%
  select(
    mean_OD = OD600_mean_value,
    mean_R = RFP90_mean_value,
    mean_G = GFP70_mean_value,
    se_OD = OD600_se,
    se_R = RFP90_se,
    se_G = GFP70_se,
    sd_OD = OD600_sd,
    sd_R = RFP90_sd,
    sd_G = GFP70_sd,
    condition,
    time,
  )
#
#
#
#| echo: true

# M9 control per wavelength and time point
m9_post <- exp013_post %>%
  filter(condition == "M9") %>%
  select(wavelength, time, bg_mean = mean_value, bg_sd = sd, bg_se = se)

# Substracting the M9 values (negative/empty control) from all test conditions. 
noise_rem_exp013_post <- exp013_post %>%
  filter(condition != "M9") %>%
  left_join(m9_post, by = c("wavelength", "time")) %>%
  mutate(
    mean_value = mean_value - bg_mean,
    sd = sqrt(sd^2 + bg_sd^2),   # error propagation for a difference
    se = sqrt(se^2 + bg_se^2)
  ) %>%
  select(-bg_mean, -bg_sd, -bg_se)

# Pivot wider to give each wavelength one colum for easier plotting
# Remove timepoints after 200h to account for contamination occurence
noise_rem_exp013_post <- noise_rem_exp013_post %>%
  select(condition, time, wavelength, mean_value, sd, se) %>%
  pivot_wider(
    names_from  = wavelength,
    values_from = c(mean_value, sd, se),
    names_glue  = "{wavelength}_{.value}"
  )  %>%
  filter(between(time, 0, 200)) %>% 
  select(
    mean_OD = OD600_mean_value,
    mean_R = RFP90_mean_value,
    mean_G = GFP70_mean_value,
    se_OD = OD600_se,
    se_R = RFP90_se,
    se_G = GFP70_se,
    sd_OD = OD600_sd,
    sd_R = RFP90_sd,
    sd_G = GFP70_sd,
    condition,
    time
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
#| warning: false

ggplot(noise_rem_exp013_pre, aes(x = time, y = mean_OD, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_OD - se_OD),
        ymax = (mean_OD + se_OD),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = expression("OD"[600])) +
    theme_classic()
#
#
#
#
#| warning: false

ggplot(noise_rem_exp013_pre, aes(x = time, y = mean_R, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_R - se_R),
        ymax = (mean_R + se_R),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = "RFP") +
    theme_classic()
#
#
#
#
#| warning: false

ggplot(noise_rem_exp013_pre, aes(x = time, y = mean_G, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_G - se_G),
        ymax = (mean_G + se_G),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = "GFP") +
    theme_classic()
```
#
#
#
#
#
#
#
#
#| warning: false

ggplot(noise_rem_exp013_post, aes(x = time, y = mean_OD, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_OD - se_OD),
        ymax = (mean_OD + se_OD),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = expression("OD"[600])) +
    theme_classic()
#
#
#
#
#| warning: false

ggplot(noise_rem_exp013_post, aes(x = time, y = mean_R, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_R - se_R),
        ymax = (mean_R + se_R),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = "RFP") +
    theme_classic()
#
#
#
#
#| warning: false

ggplot(noise_rem_exp013_post, aes(x = time, y = mean_G, colour = condition)) +
    geom_errorbar(
      aes(
        ymin = (mean_G - se_G),
        ymax = (mean_G + se_G),
        fill = condition
      ), width = 0) +
    geom_line(linewidth = 1.05) +
    geom_point() +

    scale_col_cond +
    labs(x = "Time [h]", y = "GFP") +
    theme_classic()
```
#
#
#
#
#
#
#| echo: true

# Combine pre and post dilution datasets
combined <- bind_rows(
  pre  = noise_rem_exp013_pre,
  post = noise_rem_exp013_post,
  .id  = "measurement"
)

# Select stationary phase time points
Bs_lm_df <- combined %>% filter(condition == "B", between(time, 50, 200))
Pp_lm_df <- combined %>% filter(condition == "P", between(time, 10, 200))

# Linear regressions: OD over fluorescence
fit_Bs <- lm(mean_OD ~ mean_R, data = Bs_lm_df)
fit_Pp <- lm(mean_OD ~ mean_G, data = Pp_lm_df)
#
#
#
#
#
#| warning: false
#| fig-cap: Linear correlation of OD$_{600}$ over fluorescence intensity (GFP, RFP) during $log$-phase growth in a monoculture batch experiment for **(A)** *B. subtilis* and **(C)** *P. putida* under well-mixed conditions. Time series growth data for the respective datapoints is shown in panels **(C)** and **(D)**. Inoculation frequencies were OD$_{600}$ = $10^{-3}$ for *B. subtilis* and $10^{-6}$ for *P. putida*, respectively.

Bs_lm <- ggplot(Bs_lm_df, aes(x = mean_R, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbarh(aes(xmin = mean_R - sd_R, xmax = mean_R + sd_R), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", 
            x = -Inf, y = Inf, 
            hjust = -0.1, vjust = 1.5, 
            label = sprintf("y = %.3g + %.3g x\nR² = %.3f", 
              unname(coef(fit_Bs)[1]), coef(fit_Bs)[2], summary(fit_Bs)$r.squared)) +
  labs(x = "RFP fluorescence", y = expression(OD[600]), title = expression(italic("B. subtilis"))) +
  theme_classic()


Pp_lm <- ggplot(Pp_lm_df, aes(x = mean_G, y = mean_OD)) +
  geom_point() +
  geom_errorbar(aes(ymin = mean_OD - sd_OD, ymax = mean_OD + sd_OD), width = 0) +
  geom_errorbar(aes(xmin = mean_G - sd_G, xmax = mean_G + sd_G), height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", 
            x = -Inf, y = Inf, 
            hjust = -0.1, vjust = 1.5, 
            label = sprintf("y = %.3g + %.3g x\nR² = %.3f", 
              unname(coef(fit_Pp)[1]), coef(fit_Pp)[2], summary(fit_Pp)$r.squared)) +
  labs(x = "GFP fluorescence", y = NULL, title = expression(italic("P. putida"))) +
  theme_classic()

Bs_lm + Pp_lm +
  plot_annotation(tag_levels = "A")

#
#
#
#| output: false
#| fig-cap: try to plot used OD and fluorescence together as done before

RFP_scale_factor <- 0.0001

Bs_OD_RFP <- ggplot() +
  #OD
  geom_ribbon(
    data = Bs_lm_df %>% filter(condition == "B"),
    aes(
      x = time,
      ymin = mean_OD - se_OD,
      ymax = mean_OD + se_OD,
      fill = measurement
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = Bs_lm_df %>% filter(condition == "B"),
    aes(
      x = time,
      y = mean_OD,
      colour = measurement
    ),
  ) +

  #RFP
  geom_ribbon(
    data = Bs_lm_df %>% filter(condition == "B"),
    aes(
      x = time,
      ymin = (mean_R - se_R) * RFP_scale_factor,
      ymax = (mean_R + se_R) * RFP_scale_factor,
      fill = measurement
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = Bs_lm_df %>% filter(condition == "B"),
    aes(
      x = time,
      y = mean_R * RFP_scale_factor,
      colour = measurement
    ),
  ) +

  #RFP second y-axis 
  scale_y_continuous(
    sec.axis = sec_axis( ~ . / RFP_scale_factor, 
    name = "RFP",
    labels = label_number(scale = 1/1000, suffix = "k")
    )
  ) +
  labs(x = "Time [h]", y = expression(OD[600])) +

  theme_classic() + 
  theme(
    axis.line.y.right = element_line(colour = "#ff7e7e"),
    axis.ticks.y.right = element_line(colour = "#ff7e7e"),
    axis.text.y.right = element_text(colour = "#ff7e7e"),
    axis.title.y.right = element_text(colour = "#ff7e7e"),
  )

Bs_OD_RFP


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
#
#
#
#| tbl-cap: Linear regression results for OD$_{600}$ per fluorescence of *B. subtilis* (RFP) and *P. putdia* (GFP) from experiment depicted in @OD-vs-fluo-lm-free-y

reg_table <- list(B.subtilis = fit_Bs, P.putida = fit_Pp) %>%
  imap_dfr(function(fit, name) {
    co <- tidy(fit)
    gl <- glance(fit)
    tibble(
      Model         = name,
      Intercept     = co$estimate[1],
      Intercept_SE  = co$std.error[1],
      Slope         = co$estimate[2],
      Slope_SE      = co$std.error[2],
      Slope_p_value = co$p.value[2],
      R2            = gl$r.squared,
      Residual_SE_in_OD   = gl$sigma,
      n             = gl$nobs
    )
  })

# Slope_SE is the standard error of the slope coefficient alone, one number for the whole model. 

kable(reg_table, digits = 6)
#
#
#
#
#
#| echo: true

slope_R <- coef(fit_Bs_single_dil)[["mean_R"]]
slope_G <- coef(fit_Pp_single_dil)[["mean_G"]]

co_cul_exp013 <- noise_rem_exp013 %>% 
  filter(condition %in% c("BN", "BPN", "BP", "PN", "B", "P")) %>%
  mutate(
    OD_RFP_derived = predict(fit_Bs_single_dil, newdata = data.frame(mean_R = RFP90_mean_value)),
    OD_GFP_derived = predict(fit_Pp_single_dil, newdata = data.frame(mean_G = GFP70_mean_value)),
    OD_total       = OD600_mean_value,

    # calibration uncertainty (from the regression)
    OD_RFP_cal_se = predict(fit_Bs_single_dil, newdata = data.frame(mean_R = RFP90_mean_value), se.fit = TRUE)$se.fit, # [^1]
    OD_GFP_cal_se = predict(fit_Pp_single_dil, newdata = data.frame(mean_G = GFP70_mean_value), se.fit = TRUE)$se.fit, #*

    # measurement uncertainty, propagated through the slope
    OD_RFP_meas_se = abs(slope_R) * RFP90_se,
    OD_GFP_meas_se = abs(slope_G) * GFP70_se, 
    # The derived OD is a linear function of fluorescence: OD = intercept + slope * RFP. 
    # For a linear function, an error in the input is multiplied by the slope: SE(OD) = |slope| * SE(RFP)

    # combined
    OD_RFP_se = sqrt(OD_RFP_meas_se^2 + OD_RFP_cal_se^2),
    OD_GFP_se = sqrt(OD_GFP_meas_se^2 + OD_GFP_cal_se^2)
  )

# [^1]:
# $se.fit is the standard error of the predicted mean OD at each fluorescence value. It combines the uncertainty of both the intercept and the slope (including their correlation), so it gives one value per row, and it changes with the input. 
# Formula for a simple regression:
# se.fit(x) = sigma * sqrt(1/n + (x - mean(x_cal))^2 / Sxx)
# where sigma is the residual SE, n the number of calibration points, and Sxx the sum of squared deviations of the calibration x values.
# Consequences: 
# se.fit is smallest at the mean of the calibration fluorescence and grows as you move away from it, so it is large for extrapolated values.At x = mean(x_cal), se.fit equals sigma / sqrt(n), which is not the slope SE. Slope SE (sigma / sqrt(Sxx)) only describes the slope, so it can't replace se.fit for predictions.


#
#
#
#
#
#
#| label: fig-plot_co_OD_1
#| fig-cap: Co-culture in well-mixed conditions with media replenishment/culture dilution every 48 h. **Solid lines** = total OD$_{600}$, **dashed** = OD contribution from *B. subtilis* as inferred from RFP fluorescence intensity, **dotted** = OD Contribution from *P. putida* as inferred from GFP fluorescence intensity. Errorbars for inferred OD values are combined independent standard errors from the fluorescence measurement and linear regression.
#| warning: false

plot_co_OD <- ggplot() +
# Total OD
  geom_errorbar(
    data = noise_rem_exp013,
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD600_mean_value - OD600_se),
      ymax = (OD600_mean_value + OD600_se)
    ), width = 0
  ) +
  geom_line(
    data = noise_rem_exp013,
    mapping = aes(x = time, y = OD600_mean_value,
    colour = condition
   )
  ) +

# OD contribution RFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_RFP_derived - OD_RFP_se),
      ymax = (OD_RFP_derived + OD_RFP_se)
    ), 
    linetype = "dashed",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(x = time, y = OD_RFP_derived,
    colour = condition
    ),
    linetype = "dashed"
  ) +

#library(ggpattern)
#geom_ribbon_pattern(
#  data = co_cul_exp013,
#    mapping = aes(
#      x = time,
#      colour = condition,
#      ymin = (OD_RFP_derived - OD_RFP_se),
#      ymax = (OD_RFP_derived + OD_RFP_se)
#    ), 
#    pattern = "stripe",
#    fill = "white",
#    colour = "black",
#    pattern_colour = "black",
#    pattern_density = 0.3,
#    pattern_spacing = 0.03
#  ) +


# OD contribution GFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_GFP_derived - OD_GFP_se),
      ymax = (OD_GFP_derived + OD_GFP_se)
    ), 
    linetype = "dotted",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time, 
      y = OD_GFP_derived,
      colour = condition
    ),
    linetype = "dotted"
  ) +

  scale_col_cond +
  labs(x = "Time [h]", y = expression("OD"[600])) +
  theme_classic()

ggplotly(plot_co_OD)

#
#
#
#
#| label: fig-plot_co_OD_2
#| fig-cap: Co-culture in well-mixed conditions with media replenishment/culture dilution every 48 h. **Solid lines** = total OD$_{600}$, **dashed** = OD contribution from *B. subtilis* as inferred from RFP fluorescence intensity, **dotted** = OD Contribution from *P. putida* as inferred from GFP fluorescence intensity. Errorbars for standard errors from the ODOD$_{600}$ measurement (for total OD) or from the fluorescence measurement the OD$_{600}$ was derive drom (dotted and dashed lines).
#| warning: false

plot_co_OD <- ggplot() +
# Total OD
  geom_errorbar(
    data = noise_rem_exp013,
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD600_mean_value - OD600_se),
      ymax = (OD600_mean_value + OD600_se)
    ), width = 0
  ) +
  geom_line(
    data = noise_rem_exp013,
    mapping = aes(x = time, y = OD600_mean_value,
    colour = condition
   )
  ) +

# OD contribution RFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_RFP_derived - OD_RFP_meas_se),
      ymax = (OD_RFP_derived + OD_RFP_meas_se)
    ), 
    linetype = "dashed",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(x = time, y = OD_RFP_derived,
    colour = condition
    ),
    linetype = "dashed"
  ) +

# OD contribution GFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_GFP_derived - OD_GFP_meas_se),
      ymax = (OD_GFP_derived + OD_GFP_meas_se)
    ), 
    linetype = "dotted",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time, 
      y = OD_GFP_derived,
      colour = condition
    ),
    linetype = "dotted"
  ) +

  scale_col_cond +
  labs(x = "Time [h]", y = expression("OD"[600])) +
  theme_classic()

ggplotly(plot_co_OD)

```
#
#
#
#
#
#| label: interact-od
#| fig-cap: Total OD600 and derived RFP/GFP contributions per condition.
#| warning: false

# 1. Bring all three curves into one long table
pick <- function(df, type, y, err) {
  df %>%
    ungroup() %>%
    transmute(time, condition = as.character(condition),
              type = type, value = {{ y }}, se = {{ err }})
}

od <- bind_rows(
  pick(noise_rem_exp013, "Total", OD600_mean_value, OD600_se),
  pick(filter(co_cul_exp013, condition %in% c("BN", "BP", "BPN", "B")),
       "RFP", OD_RFP_derived, OD_RFP_meas_se),
  pick(filter(co_cul_exp013, condition %in% c("BPN", "BP", "PN", "P")),
       "GFP", OD_GFP_derived, OD_GFP_meas_se)
) %>%
  mutate(type = factor(type, levels = c("Total", "RFP", "GFP"))) %>%
  arrange(condition, type, time)

# 2. Reuse the colours from your scale_col_cond
built <- ggplot_build(
  ggplot(od, aes(time, value, colour = condition)) + geom_point() + scale_col_cond
)
pal <- setNames(built$data[[1]]$colour, od$condition)
pal <- pal[!duplicated(names(pal))]

# 3. Shared data, plot and checkboxes
sd <- SharedData$new(od)

p <- plot_ly(
  sd,
  x = ~time, y = ~value,
  color = ~condition, colors = pal,
  linetype = ~type, linetypes = c(Total = "solid", RFP = "dash", GFP = "dot"),
  type = "scatter", mode = "lines",
  error_y = ~list(array = se, thickness = 1, width = 0)
) %>%
  layout(
    xaxis = list(title = "Time [h]"),
    yaxis = list(title = "OD<sub>600</sub>")
  )

bscols(
  widths = c(2, 10),
  list(
    filter_checkbox("od_cond", "Condition", sd, ~condition),
    filter_checkbox("od_type", "OD type", sd, ~type)
  ),
  p
)
#
#
#
#
#
#| label: fig-plot_co_OD_2
#| fig-cap: Co-culture in well-mixed conditions with media replenishment/culture dilution every 48 h. **Solid lines** = total OD$_{600}$, **dashed** = OD contribution from *B. subtilis* as inferred from RFP fluorescence intensity, **dotted** = OD Contribution from *P. putida* as inferred from GFP fluorescence intensity. Errorbars for standard errors from the ODOD$_{600}$ measurement (for total OD) or from the fluorescence measurement the OD$_{600}$ was derive drom (dotted and dashed lines).
#| warning: false

plot_co_OD_2 <- ggplot() +
# Total OD
  geom_errorbar(
    data = noise_rem_exp013,
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD600_mean_value - OD600_se),
      ymax = (OD600_mean_value + OD600_se)
    ), width = 0
  ) +
  geom_line(
    data = noise_rem_exp013,
    mapping = aes(x = time, y = OD600_mean_value,
    colour = condition
   )
  ) +

# OD contribution RFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_RFP_derived - OD_RFP_meas_se),
      ymax = (OD_RFP_derived + OD_RFP_meas_se)
    ), 
    linetype = "dashed",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BN", "BP", "BPN")),
    mapping = aes(x = time, y = OD_RFP_derived,
    colour = condition
    ),
    linetype = "dashed"
  ) +

# OD contribution GFP
  geom_errorbar(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time,
      colour = condition,
      ymin = (OD_GFP_derived - OD_GFP_meas_se),
      ymax = (OD_GFP_derived + OD_GFP_meas_se)
    ), 
    linetype = "dotted",
    width = 0
  ) +
  geom_line(
    data = co_cul_exp013 %>% filter(condition %in% c("BPN", "BP", "PN")),
    mapping = aes(
      x = time, 
      y = OD_GFP_derived,
      colour = condition
    ),
    linetype = "dotted"
  ) +

  scale_col_cond +
  labs(x = "Time [h]", y = expression("OD"[600])) +
  theme_classic()

ggplotly(plot_co_OD)

#
#
#
#| label: interact-od_2
#| fig-cap: Total OD600 and RFP/GFP derived OD$_{600}$ contributions per condition. No noise substraction from M9 negative control experiment was applied. 
#| warning: false
#| output: false

# 1. Bring all three curves into one long table
pick <- function(df, type, y, err) {
  df %>%
    ungroup() %>%
    transmute(time, condition = as.character(condition),
              type = type, value = {{ y }}, se = {{ err }})
}

od <- bind_rows(
  pick(noise_rem_exp013, "Total", OD600_mean_value, OD600_se),
  pick(filter(co_cul_exp013, condition %in% c("BN", "BP", "BPN", "B")),
       "RFP", OD_RFP_derived, OD_RFP_meas_se),
  pick(filter(co_cul_exp013, condition %in% c("BPN", "BP", "PN", "P")),
       "GFP", OD_GFP_derived, OD_GFP_meas_se)
) %>%
  mutate(type = factor(type, levels = c("Total", "RFP", "GFP"))) %>%
  arrange(condition, type, time)

# 2. Reuse the colours from your scale_col_cond
built <- ggplot_build(
  ggplot(od, aes(time, value, colour = condition)) + geom_point() + scale_col_cond
)
pal <- setNames(built$data[[1]]$colour, od$condition)
pal <- pal[!duplicated(names(pal))]

# 3. Shared data, plot and checkboxes
sd <- SharedData$new(od)

p <- plot_ly(
  sd,
  x = ~time, y = ~value,
  color = ~condition, colors = pal,
  linetype = ~type, linetypes = c(Total = "solid", RFP = "dash", GFP = "dot"),
  type = "scatter", mode = "lines",
  error_y = ~list(array = se, thickness = 1, width = 0)
) %>%
  layout(
    xaxis = list(title = "Time [h]"),
    yaxis = list(title = "OD<sub>600</sub>")
  )

bscols(
  widths = c(2, 10),
  list(
    filter_checkbox("od_cond", "Condition", sd, ~condition),
    filter_checkbox("od_type", "OD type", sd, ~type)
  ),
  p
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
