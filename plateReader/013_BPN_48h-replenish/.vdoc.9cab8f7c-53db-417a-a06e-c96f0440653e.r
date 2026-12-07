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
library(tidyverse)
library(readxl)
library(plotly)
library(ggnested)
library(ggtext)
#library(stringr)
#library(patchwork)
#library(RColorBrewer)
#library(growthcurver)
#library(data.table)
library(broom)
library(knitr)
library(dplyr)
#
#
#
#
#
#| echo: true
#| code-fold: false

process_plate <- function(file_path) {
  raw <- read_excel(file_path, col_names = FALSE)

  # Extract plate sections
  OD600  <- raw[37:44, 2:13]
  GFP70 <- raw[70:77, 2:13]
  RFP85 <- raw[103:110, 2:13]
  RFP90  <- raw[136:143, 2:13]
  
  # Convert to long format
  to_long <- function(df, name) {
    out <- as.data.frame(as.table(as.matrix(df)))
    out$wavelength <- name
    return(out)
  }

  OD600  <- to_long(OD600,  "OD600")
  GFP70 <- to_long(GFP70, "GFP70")
  RFP85 <- to_long(RFP85, "RFP85")
  RFP90  <- to_long(RFP90,  "RFP90")

  # Combine
  plate_concat <- rbind(OD600, GFP70, RFP85, RFP90)
  plate_concat <- setNames(
    plate_concat,
    c("row", "col", "value", "wavelength")
    )
  
  plate_concat$value <- as.numeric(as.character(plate_concat$value))
  plate_concat$well <- paste0(plate_concat$row, plate_concat$col)
  
  # Date + time from same file
  date <- read_excel(file_path, range = "E6", col_names = FALSE)[[1]]
  time <- read_excel(file_path, range = "E7", col_names = FALSE)[[1]]
  
  plate_concat$datetime <- as.POSIXct(paste(date, time))
  
  # Conditions
  plate_concat$condition <- dplyr::recode(
    plate_concat$row,
    "A" = "B",
    "B" = "B+N",
    "C" = "N",
    "D" = "B+P+N",
    "E" = "B+P",
    "F" = "P+N",
    "G" = "P",
    "H" = "M9"
  )
  
  # Final tidy
  plate_concat <- plate_concat[, c("well", "datetime", "condition", "wavelength", "value")]
  
  return(plate_concat)
}
#
#
#
#
#
#| output: false
#| code-fold: false

files <- list.files(pattern = "^013-.*\\.xlsx$", recursive = TRUE)

all_data <- dplyr::bind_rows(lapply(files, process_plate))


# all_data <- docall(rbind(lapply(files, process_plate)))

# elapsed time in hours (first value = 0)
all_data$time <- as.numeric(
  difftime(all_data$datetime, all_data$datetime[1], units = "hours") )
#
#
#
#
#

A_files <- list.files(pattern = "^013-.*\\.A.*\\.xlsx$", recursive = TRUE)
df_A <- dplyr::bind_rows(lapply(A_files, process_plate))

# elapsed time in hours (first value = 0)
df_A$time <- as.numeric(
  difftime(df_A$datetime, df_A$datetime[1], units = "hours") )


B_files <- list.files(pattern = "^013-.*\\.B.*\\.xlsx$", recursive = TRUE)
df_B <- dplyr::bind_rows(lapply(B_files, process_plate))

# elapsed time in hours (first value = 0)
df_B$time <- as.numeric(
  difftime(df_B$datetime, df_B$datetime[1], units = "hours") )
#
#
#
#
#
write.csv(df_A, "df_before-dilution.csv", row.names = FALSE)
#all_data <- read.csv ("all_data.csv") # Import CSV
#
#
#
#
#
#| output: true
summary_df <- all_data %>% group_by(condition, wavelength, time) %>% summarise( mean_value = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE), n = n(), se = sd / sqrt(n), .groups = "drop" )

summary_B_df <- df_B %>%
  group_by(condition, wavelength, time) %>%
  summarise( mean_value = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE), n = n(), se = sd / sqrt(n), .groups = "drop" )

summary_A_df <- df_A %>% 
  group_by(condition, wavelength, time) %>% 
  summarise(
    mean_value = mean(value, na.rm = TRUE), 
    sd = sd(value, na.rm = TRUE), 
    n = n(), 
    se = sd / sqrt(n), 
    .groups = "drop"
    )

write.csv(summary_A_df, "exp013_summary_before_dil.csv", row.names = FALSE)
write.csv(summary_B_df, "exp013_summary_after_dil.csv", row.names = FALSE)

#
#
#
# Make df form single replicate where of B. subtilis monoculture that did not get contaminated (Well A9 on 96-well-plate)
BS_clean <- read.csv("df_before-dilution.csv") %>% filter(well == "A...9")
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
#| output: true
#| label: fig-OD_before_dil
#| fig-cap: OD$_{600}$ of all conditions before dilution/media replenishment.
#| lightbox:
#|   group: tab

OD_b <- summary_A_df %>% 
  filter(wavelength %in% c("OD600")) %>% 
  ggplot() +
  geom_line(aes(x = time, y = mean_value, color = condition)) + 
  geom_point(aes(x = time, y = mean_value, color = condition)) + 
  geom_errorbar(aes(x = time, y = mean_value, color = condition,
                    ymin = mean_value - se, ymax = mean_value + se),
                width = 0.5) + 
  geom_line(data = BS_clean %>% filter(wavelength == "OD600"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y = "RFP", x = "time [h]")

OD_b
#
#
#
# Without uncontaminated single replicate of B.s.:
OD <- summary_A_df %>% 
  filter(wavelength %in% c("OD600")) %>% 
  ggplot(aes(x = time, y = mean_value, color = condition)) +
  geom_line() + 
  geom_point() + 
  geom_errorbar( aes(ymin = mean_value - se, ymax = mean_value + se), width = 0.5 ) + 
  theme_minimal() +
  labs(y=expression("OD"[600]), x="time [h]")

OD
#
#
#
#
#
#| output: true
#| label: fig-GFP_before_dil
#| fig-cap: GFP of all conditions before media replenishment
#| lightbox:
#|   group: tab

GFP <- summary_A_df %>% 
  filter(wavelength %in% c("GFP70")) %>% 
  ggplot(aes(x = time, y = mean_value, color = condition)) +
  geom_line() + 
  geom_point() + 
  geom_errorbar( aes(ymin = mean_value - se, ymax = mean_value + se), width = 0.5 ) + 
  geom_line(data = BS_clean %>% filter(wavelength == "GFP70"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y="GFP", x="time [h]")

GFP
#
#
#
#
#
#| output: true
#| label: fig-RFP_before_dil
#| fig-cap: RFP of all conditions before media replenishment with single 
#| lightbox:
#|   group: tab

RFP_b <- summary_A_df %>% 
  filter(wavelength %in% c("RFP90")) %>% 
  ggplot() +
  geom_line(aes(x = time, y = mean_value, color = condition)) + 
  geom_point(aes(x = time, y = mean_value, color = condition)) + 
  geom_errorbar(aes(x = time, y = mean_value, color = condition,
                    ymin = mean_value - se, ymax = mean_value + se),
                width = 0.5) + 
  geom_line(data = BS_clean %>% filter(wavelength == "RFP90"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y = "RFP", x = "time [h]")

RFP_b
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
#| output: true
#| label: fig-OD_after_dil
#| fig-cap: OD$_{600}$ of all conditions AFTER dilution/media replenishment.
#| lightbox:
#|   group: post_dil

OD_b <- summary_B_df %>% 
  filter(wavelength %in% c("OD600")) %>% 
  ggplot() +
  geom_line(aes(x = time, y = mean_value, color = condition)) + 
  geom_point(aes(x = time, y = mean_value, color = condition)) + 
  geom_errorbar(aes(x = time, y = mean_value, color = condition,
                    ymin = mean_value - se, ymax = mean_value + se),
                width = 0.5) + 
  geom_line(data = BS_clean %>% filter(wavelength == "OD600"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y = "RFP", x = "time [h]")

OD_b
#
#
#
#
#
#| output: true
#| label: fig-GFP_after_dil
#| fig-cap: GFP of all conditions AFTER media replenishment
#| lightbox:
#|   group: post_dil

GFP <- summary_B_df %>% 
  filter(wavelength %in% c("GFP70")) %>% 
  ggplot(aes(x = time, y = mean_value, color = condition)) +
  geom_line() + 
  geom_point() + 
  geom_errorbar( aes(ymin = mean_value - se, ymax = mean_value + se), width = 0.5 ) + 
  geom_line(data = BS_clean %>% filter(wavelength == "GFP70"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y="GFP", x="time [h]")

GFP
#
#
#
#
#
#| output: true
#| label: fig-RFP_after_dil
#| fig-cap: RFP of all conditions before media replenishment with single 
#| lightbox:
#|   group: post_dil

RFP_b <- summary_B_df %>% 
  filter(wavelength %in% c("RFP90")) %>% 
  ggplot() +
  geom_line(aes(x = time, y = mean_value, color = condition)) + 
  geom_point(aes(x = time, y = mean_value, color = condition)) + 
  geom_errorbar(aes(x = time, y = mean_value, color = condition,
                    ymin = mean_value - se, ymax = mean_value + se),
                width = 0.5) + 
  geom_line(data = BS_clean %>% filter(wavelength == "RFP90"),
            aes(x = time, y = value, color = condition), linetype = "dashed") +
  theme_classic() +
  labs(y = "RFP", x = "time [h]")

RFP_b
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
#| output: true
#| label: fig-OD_vs_RFP
#| fig-cap: "**OD$_{600}$ over RFP fluorescence for *B. subtilis* monoculture** in a semi-continuous culture experiment under well-mixed conditions. Only values from stationary growth phase were used to fit the linear regression (day 4-8)." 

# Pivot wider to make OD and fluorescence measurements separate columns
od_per_fluo <- summary_A_df %>%
  pivot_wider(
    id_cols     = c(condition, time),
    names_from  = wavelength,
    values_from = c(mean_value, se)
  )

# Calculated regression fit values 
df_B <- od_per_fluo %>% filter(condition == "B") # Clean dataset with only stationary phase values
fit_B <- lm(mean_value_OD600 ~ mean_value_RFP90, data = df_B) # Linear regression fit
r2_B  <- summary(fit_B)$r.squared # R² value
b0_B  <- unname(coef(fit_B)[1]) # 

# Plotting OD over fluorescence with linear regression fit
od_per_fluo %>%
  filter(condition == "B", between(time, 60, 200)) %>%
  ggplot(aes(x = mean_value_RFP90, y = mean_value_OD600)) +
  geom_errorbar(aes(ymin = mean_value_OD600 - se_OD600,
                    ymax = mean_value_OD600 + se_OD600), width = 0) +
  geom_errorbarh(aes(xmin = mean_value_RFP90 - se_RFP90,
                     xmax = mean_value_RFP90 + se_RFP90), height = 0) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  #expand_limits(x = 0, y = min(0, b0)) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5, label = sprintf("y = %.3g + %.3g x\nR² = %.3f", b0_B, coef(fit_B)[2], r2_B)) +
  labs(x = "RFP (mean)", y = "OD600 (mean)") +
  theme_classic()
#
#
#
#| output: true
#| label: tbl-lm_RFP
#| tbl-cap: Linear regression results for OD$_{600}$ per RFP fluorescence of *B. subtilis* 48h media replenishment fitted form @fig-OD_vs_RFP

broom::tidy(fit_B) |> knitr::kable() # Regression output formatted as table
#
#
#
#
#
#| output: true
#| label: fig-od_vs_GFP
#| fig-cap: GFP fluorescence per OD$_{600}$ for *P. putida* monoculture calculated from stationary phase data (day 2-12) 

# Calculated regression fit values 
df_P <- od_per_fluo %>% filter(condition == "P")
fit_P <- lm(mean_value_OD600 ~ mean_value_GFP70, data = df_P)
r2_P  <- summary(fit_P)$r.squared
b0_P  <- unname(coef(fit_P)[1])

# Plotting OD over fluorescence with linear regression fit
od_per_fluo %>%
  filter(condition == "P", between(time, 10, 300)) %>%
  ggplot(aes(x = mean_value_GFP70, y = mean_value_OD600)) +
  geom_errorbar(aes(ymin = mean_value_OD600 - se_OD600,
                    ymax = mean_value_OD600 + se_OD600), width = 0) +
  geom_errorbarh(aes(xmin = mean_value_GFP70 - se_GFP70,
                     xmax = mean_value_GFP70 + se_GFP70), height = 0) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, fullrange = TRUE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5, label = sprintf("y = %.3g + %.3g x\nR² = %.3f", b0_P, coef(fit_P)[2], r2_P)) +
  labs(x = "GFP (mean)", y = "OD600 (mean)") +
  theme_classic()
#
#
#
#| output: true
#| label: tbl-lm_GFP
#| tbl-cap: Linear regression results for OD$_{600}$ per GFP fluorescence of *P. putdia* 48h media replenishment fitted form @fig-od_vs_GFP

broom::tidy(fit_P) |> knitr::kable() # Regression output formatted as table
#
#
#
#| output: false
#| label: RFP
#| fig-cap: RFP of all conditions before media replenishment
#| lightbox:
#|   group: tab

RFP <- summary_A_df %>% 
  filter(wavelength %in% c("RFP90")) %>% 
  ggplot(aes(x = time, y = mean_value, color = condition)) +
  geom_line() + 
  geom_point() + 
  geom_errorbar( aes(ymin = mean_value - se, ymax = mean_value + se), width = 0.5 ) + 
  theme_classic() +
  labs(y="RFP", x="time [h]")

RFP
#
#
#
RFP_b <- summary_A_df %>% 
  filter(wavelength == "RFP90") %>% 
  ggplot() +
  geom_line(aes(x = time, y = mean_value, color = condition,
                linetype = "Dataset A")) +
  geom_point(aes(x = time, y = mean_value, color = condition)) + 
  geom_errorbar(aes(x = time, y = mean_value, color = condition,
                    ymin = mean_value - se, ymax = mean_value + se),
                width = 0.5) + 
  geom_line(data = BS_clean %>% filter(wavelength == "RFP90"),
            aes(x = time, y = value, color = condition,
                linetype = "My custom label")) +
  scale_linetype_manual(
    name   = NULL,   # or e.g. "Dataset"
    values = c("Dataset A" = "solid",
               "My custom label" = "dashed")
  ) +
  theme_classic() +
  labs(y = "RFP", x = "time [h]")
#
#
#
#| output: true
#| lightbox:
#|   group: all
OD
GFP
RFP
RFP_b
#
#
#
#
