# Step 7. House look of the exhibits: a chart has no title, subtitle or source line of its own (the caption in the text carries all three), and the
# labels that the paper adds for display. Reads R/04_prepare.R (palette, helpers, A) through the setup chunk; writes nothing by itself.

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
# (the panel titles of two-panel figures are set with ggplot2::labs(), which keeps them)
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# ---- the one-line labels of the tables of the paper ---------------------------------------------------------------------------------
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
