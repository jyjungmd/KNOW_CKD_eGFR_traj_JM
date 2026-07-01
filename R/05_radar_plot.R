target_params <- c("WHR", "hsCRP", "eGFR", "eGFR_CYS", "Alb", "UPCR")
existing_params <- intersect(target_params, colnames(mydata_long_jm))

if (length(existing_params) < length(target_params)) {
  missing_params <- setdiff(target_params, colnames(mydata_long_jm))
  message("Missing radar variables excluded: ", paste(missing_params, collapse = ", "))
}

radar_data <- mydata_long_jm %>%
  group_by(Class) %>%
  summarise(across(all_of(existing_params), \(x) mean(x, na.rm = TRUE)), .groups = "drop") %>%
  filter(Class %in% c(2, 3)) %>%
  as.data.frame()

standardize <- function(x, orig) {
  (x - mean(orig, na.rm = TRUE)) / sd(orig, na.rm = TRUE)
}

radar_z <- radar_data
for (p in existing_params) {
  radar_z[[p]] <- standardize(radar_data[[p]], mydata_long_jm[[p]])
}

max_val <- 1.5
min_val <- -1.5

radar_final <- as.data.frame(radar_z[, existing_params])
colnames(radar_final)[colnames(radar_final) == "eGFR"] <- "eGFR_CR"

radar_final <- rbind(
  rep(max_val, ncol(radar_final)),
  rep(min_val, ncol(radar_final)),
  radar_final
)
rownames(radar_final) <- c("Max", "Min", "Group 2", "Group 3")

colors_border <- c(rgb(0.9, 0.7, 0, 0.9), rgb(0.8, 0.1, 0.1, 0.9))
colors_in <- c(rgb(0.9, 0.7, 0, 0.2), rgb(0.8, 0.1, 0.1, 0.2))

draw_radar_plot <- function() {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)

  par(mfrow = c(1, 2), mar = c(3, 3, 5, 3))

  radarchart(
    radar_final[c(1, 2, 3), ],
    axistype = 1,
    pcol = colors_border[1],
    pfcol = colors_in[1],
    plwd = 3,
    cglcol = "grey80",
    cglty = 1,
    axislabcol = "grey50",
    caxislabels = seq(-1.5, 1.5, 0.75),
    title = "\nGroup 2: Typical CKD\n(Low eGFR_CR/eGFR_CYS, Low Hb)"
  )

  radarchart(
    radar_final[c(1, 2, 4), ],
    axistype = 1,
    pcol = colors_border[2],
    pfcol = colors_in[2],
    plwd = 3,
    cglcol = "grey80",
    cglty = 1,
    axislabcol = "grey50",
    caxislabels = seq(-1.5, 1.5, 0.75),
    title = "\nGroup 3: Meta-Inflammatory\n(High eGFR_Cr/WHR/hsCRP, Low eGFR_CYS/Alb)"
  )
}

save_radar_plot <- function(filename = figure_files$radar) {
  png(filename, width = 3000, height = 1500, res = 300)
  on.exit(dev.off(), add = TRUE)

  draw_radar_plot()
}

display_radar_plot <- function(filename = figure_files$radar) {
  if (requireNamespace("IRdisplay", quietly = TRUE)) {
    IRdisplay::display_png(file = filename)
  } else if (requireNamespace("png", quietly = TRUE) && requireNamespace("grid", quietly = TRUE)) {
    img <- png::readPNG(filename)
    grid::grid.newpage()
    grid::grid.raster(img)
  } else {
    draw_radar_plot()
  }
}

save_radar_plot(figure_files$radar)
display_radar_plot(figure_files$radar)

cat("Radar plot saved to:", figure_files$radar, "\n")
