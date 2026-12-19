suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })

args <- commandArgs(trailingOnly = TRUE)
outdir <- args[1]

analytes <- c("Folate", "fT4", "PTH", "TSH", "B12", "CA-125", "CEA")  # clockwise from top (as in original figure)

sig <- data.frame(
  analyte = rep(analytes, 3),
  source  = rep(c("CLIA 2024", "EFLM (desirable BV)", "Laboratory-adopted APS"), each = 7),
  L1 = c(2.16, 4.48, 4.14, 6.42, 3.66, 9.49, 3.87,   # CLIA
         0.99, 1.50, 2.41, 8.17, 2.13, 5.85, 5.77,   # EFLM desirable
         2.16, 4.48, 4.20, 8.17, 3.66, 5.85, 5.77),  # adopted (CLIA, CLIA, EFLM-min, EFLM-des, CLIA, EFLM-des, EFLM-des)
  L2 = c(5.15, 5.45, 6.96, 6.45, 3.07, 6.29, 4.14,
         2.36, 1.82, 4.06, 8.20, 1.78, 3.87, 6.18,
         5.15, 5.45, 7.07, 8.20, 3.07, 3.87, 6.18)
)

n <- length(analytes)
ang <- pi / 2 - 2 * pi * (0:(n - 1)) / n
names(ang) <- analytes
rmax <- 10

ring <- function(r) data.frame(x = r * cos(c(ang, ang[1])), y = r * sin(c(ang, ang[1])), r = r)
grid_df  <- do.call(rbind, lapply(c(2, 4, 6, 8, 10), ring))
spokes   <- data.frame(x = 0, y = 0, xend = rmax * cos(ang), yend = rmax * sin(ang))
labs_df  <- data.frame(analyte = analytes, x = 11.6 * cos(ang), y = 11.6 * sin(ang))
tick_ang <- pi / 2 - pi / n
tick_df  <- data.frame(r = c(2, 4, 6, 8, 10), x = c(2, 4, 6, 8, 10) * cos(pi / n) * cos(tick_ang), y = c(2, 4, 6, 8, 10) * cos(pi / n) * sin(tick_ang))
s3       <- ring(3)

cols   <- c("CLIA 2024" = "#1565C0", "EFLM (desirable BV)" = "#C62828", "Laboratory-adopted APS" = "#1B1B1B")
fills  <- c("CLIA 2024" = "#1565C0", "EFLM (desirable BV)" = "#C62828", "Laboratory-adopted APS" = NA)
ltys   <- c("CLIA 2024" = "solid", "EFLM (desirable BV)" = "dashed", "Laboratory-adopted APS" = "dotdash")
shapes <- c("CLIA 2024" = 16, "EFLM (desirable BV)" = 17, "Laboratory-adopted APS" = 0)
sizes  <- c("CLIA 2024" = 3.2, "EFLM (desirable BV)" = 3.4, "Laboratory-adopted APS" = 5.2)

panel <- function(level, title) {
  d <- sig
  d$r <- pmin(d[[level]], rmax)
  d$x <- d$r * cos(ang[d$analyte]); d$y <- d$r * sin(ang[d$analyte])
  d$source <- factor(d$source, levels = names(cols))
  d <- d[order(d$source, match(d$analyte, analytes)), ]
  poly <- do.call(rbind, lapply(split(d, d$source), function(z) rbind(z, z[1, ])))
  ggplot() +
    geom_path(data = grid_df, aes(x, y, group = r), colour = "grey80", linewidth = 0.4) +
    geom_segment(data = spokes, aes(x = x, y = y, xend = xend, yend = yend), colour = "grey85", linewidth = 0.3) +
    geom_path(data = s3, aes(x, y), colour = "#E67E22", linewidth = 0.9, linetype = "longdash") +
    annotate("label", x = 3 * cos(ang[["CEA"]] + 0.22), y = 3 * sin(ang[["CEA"]] + 0.22), label = "sigma == 3",
             parse = TRUE, size = 3.4, colour = "#E67E22", fill = "white", label.padding = unit(0.08, "lines"), border.colour = NA) +
    geom_polygon(data = subset(poly, source != "Laboratory-adopted APS"),
                 aes(x, y, group = source, fill = source), alpha = 0.18, colour = NA) +
    geom_path(data = poly, aes(x, y, group = source, colour = source, linetype = source), linewidth = 1.0) +
    geom_point(data = d, aes(x, y, colour = source, shape = source, size = source), stroke = 1.3) +
    geom_label(data = tick_df, aes(x, y, label = r), size = 3, colour = "grey35", border.colour = NA,
               fill = "white", label.padding = unit(0.05, "lines")) +
    geom_text(data = labs_df, aes(x, y, label = analyte), fontface = "bold", size = 4.6) +
    scale_colour_manual(values = cols, name = NULL) +
    scale_fill_manual(values = fills, name = NULL, guide = "none") +
    scale_linetype_manual(values = ltys, name = NULL) +
    scale_shape_manual(values = shapes, name = NULL) +
    scale_size_manual(values = sizes, name = NULL) +
    coord_equal(xlim = c(-13, 13), ylim = c(-12.5, 12.5), clip = "off") +
    labs(title = title) +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 15, margin = margin(b = 4)),
          legend.position = "bottom", legend.text = element_text(size = 12),
          legend.key.width = unit(1.6, "cm"))
}

p <- (panel("L1", "Level 1") | panel("L2", "Level 2")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave(file.path(outdir, "Figure1_radar_sigma_L1_L2.png"), p, width = 12.5, height = 6.6, dpi = 300, bg = "white")
ggsave(file.path(outdir, "Figure1_radar_sigma_L1_L2.tiff"), p, width = 12.5, height = 6.6, dpi = 300, bg = "white",
       compression = "lzw")
cat("done\n")

