library(ggplot2)

scales_condition  <- c("B", "BN", "N", "BPN", "BP", "PN", "P", "M9")
scales_cond_names <- c("B. subtilis", "B.s.+ NI", "natural inoculum (NI)",
                       "B.s.+ P.p.+ NI", "B.s.+ P.p.", "P.p.+ NI", "P. putida", "M9")
scales_colours <- c("#b62323", "#b41fb4", "#1b1baa", "#000000",
                    "#e1d33a", "#1eb3b3", "#24cb24", "#C8C8C8")

scale_col_cond <- list(
  scale_colour_manual(
    name   = "Condition",
    values = setNames(scales_colours, scales_condition),
    breaks = scales_condition,
    labels = setNames(scales_cond_names, scales_condition)
  ),
  scale_fill_manual(
    name   = "Condition",
    values = setNames(scales_colours, scales_condition),
    breaks = scales_condition,
    labels = setNames(scales_cond_names, scales_condition)
  )
)
