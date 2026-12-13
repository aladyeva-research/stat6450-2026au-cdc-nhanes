# Describe all participants in the cleaned complete-case sample.
# Usage: Rscript NHANES_Demographic_Pies.R <results_directory> <output_directory>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
input_dir <- args[1]
output_dir <- args[2]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
library(grid)
d <- read.csv(file.path(input_dir, "cleaned_diabetes_complete_cases.csv"),
              na.strings = c("", "NA"), check.names = FALSE)
reference <- read.csv(file.path(input_dir, "category_counts.csv"))
stopifnot(nrow(d) == 8038L,
          !anyNA(d[c("female", "race", "education")]))

definitions <- list(
  list(variable = "female", title = "a  Sex", codes = c(0, 1),
       labels = c("Male", "Female")),
  list(variable = "race", title = "b  Race/ethnicity", codes = c(1, 2, 3, 4, 6, 7),
       labels = c("Mexican American", "Other Hispanic", "Non-Hispanic White",
                  "Non-Hispanic Black", "Non-Hispanic Asian", "Other / multiracial")),
  list(variable = "education", title = "c  Education", codes = 1:5,
       labels = c("Less than 9th grade", "9-11th grade", "High school / GED",
                  "Some college /\nassociate degree", "College graduate\nor above")))
source_data <- do.call(rbind, lapply(definitions, function(def) {
  n <- as.numeric(table(factor(d[[def$variable]], levels = def$codes)))
  ref <- reference[reference$variable == def$variable, ]
  stopifnot(sum(n) == nrow(d),
            identical(n, as.numeric(ref$complete_case_n[match(def$codes, ref$code)])))
  data.frame(variable = def$variable, code = def$codes,
             category = gsub("\n", " ", def$labels, fixed = TRUE),
             n = n, denominator = nrow(d), percent = 100 * n / nrow(d))
}))
write.csv(source_data, file.path(output_dir, "demographic_pies_source.csv"), row.names = FALSE)

width_mm <- 183
height_mm <- 104
width_in <- width_mm / 25.4
height_in <- height_mm / 25.4
svg_w <- width_in * 72
svg_h <- height_in * 72
svg_parts <- character()
palette <- c("#4C78A8", "#F2A65A", "#8FA8B8", "#72AFA3", "#A38BB5", "#C7BDA8")
ink <- "#203746"
family <- "Arial"

xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
add_svg <- function(s) svg_parts <<- c(svg_parts, s)
fig_text <- function(label, x, y, size = 9, color = ink, bold = FALSE, just = "centre") {
  grid.text(label, x, y, just = just,
            gp = gpar(fontfamily = family, fontsize = size, col = color,
                      fontface = if (bold) "bold" else "plain", lineheight = 1.05))
  lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  anchor <- switch(just, left = "start", right = "end", "middle")
  for (i in seq_along(lines)) {
    yy <- (1 - y) * svg_h + (i - (length(lines) + 1) / 2) * size * 1.05
    add_svg(sprintf('<text x="%.3f" y="%.3f" text-anchor="%s" dominant-baseline="central" font-family="Arial" font-size="%.2f" font-weight="%s" fill="%s">%s</text>',
                    x * svg_w, yy, anchor, size, if (bold) "bold" else "normal",
                    color, xml_escape(lines[i])))
  }
}
fig_polygon <- function(x, y, fill) {
  grid.polygon(x, y, gp = gpar(fill = fill, col = "white", lwd = 1))
  add_svg(sprintf('<polygon points="%s" fill="%s" stroke="white" stroke-width="0.75"/>',
                  paste(sprintf("%.3f,%.3f", x * svg_w, (1 - y) * svg_h), collapse = " "), fill))
}
fig_dot <- function(x, y, color) {
  grid.circle(x, y, r = unit(0.040, "inches"), gp = gpar(fill = color, col = NA))
  add_svg(sprintf('<circle cx="%.3f" cy="%.3f" r="2.88" fill="%s"/>', x * svg_w, (1 - y) * svg_h, color))
}
fig_line <- function(x, y) {
  grid.lines(x, y, gp = gpar(col = "#6F777D", lwd = 0.7))
  add_svg(sprintf('<polyline points="%s" fill="none" stroke="#6F777D" stroke-width="0.525"/>',
                  paste(sprintf("%.3f,%.3f", x * svg_w, (1 - y) * svg_h), collapse = " ")))
}

draw_figure <- function() {
  grid.newpage()
  svg_parts <<- character()
  for (j in seq_along(definitions)) {
    def <- definitions[[j]]
    ds <- source_data[source_data$variable == def$variable, ]
    cx <- (j - 0.5) / 3
    cy <- 0.70
    radius_in <- 0.72
    rx <- radius_in / width_in
    ry <- radius_in / height_in
    fig_text(def$title, cx, 0.960, size = 11.2, bold = TRUE)
    proportions <- ds$n / sum(ds$n)
    boundaries <- pi / 2 - c(0, cumsum(proportions)) * 2 * pi
    for (k in seq_along(proportions)) {
      theta <- seq(boundaries[k], boundaries[k + 1], length.out = 120)
      fig_polygon(c(cx, cx + rx * cos(theta)), c(cy, cy + ry * sin(theta)), palette[k])
      mid <- (boundaries[k] + boundaries[k + 1]) / 2
      small <- ds$percent[k] < 9
      scale <- if (small) 1.12 else 0.65
      if (small) fig_line(cx + rx * cos(mid) * c(0.93, 1.05),
                         cy + ry * sin(mid) * c(0.93, 1.05))
      color <- if (small) ink else if (k == 1) "white" else ink
      fig_text(sprintf("%.1f%%", ds$percent[k]), cx + scale * rx * cos(mid),
                cy + scale * ry * sin(mid), size = 9.4, color = color, bold = TRUE)
    }
    legend_y <- if (j == 1) c(0.43, 0.35) else if (j == 2) seq(0.43, 0.13, length.out = 6) else seq(0.43, 0.118, length.out = 5)
    for (k in seq_along(def$codes)) {
      fig_dot(cx - 0.142, legend_y[k], palette[k])
      fig_text(def$labels[k], cx - 0.126, legend_y[k], size = 8.8, just = "left")
      fig_text(format(ds$n[k], big.mark = ",", trim = TRUE), cx + 0.145,
                legend_y[k], size = 8.8, just = "right")
    }
  }
  fig_text("All panels: n = 8,038 complete cases; unweighted sample percentages.", 0.5, 0.063, size = 8.6)
  fig_text("GED = General Educational Development. Percentages may not total 100% because of rounding.",
            0.5, 0.026, size = 8.3)
  writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="183mm" height="104mm" viewBox="0 0 %.3f %.3f">', svg_w, svg_h),
               '<rect width="100%" height="100%" fill="white"/>', svg_parts, '</svg>'),
             file.path(output_dir, "demographic_pies.svg"), useBytes = TRUE)
}

# Native R devices preserve the selected R-only figure workflow. Editable SVG
# text is serialized above rather than relying on the blocked svglite font DLL.
grDevices::cairo_pdf(file.path(output_dir, "demographic_pies.pdf"), width = width_in,
                     height = height_in, family = family)
draw_figure()
dev.off()
grDevices::png(file.path(output_dir, "demographic_pies.png"), width = width_in,
               height = height_in, units = "in", res = 600, type = "cairo", bg = "white")
draw_figure()
dev.off()
grDevices::png(file.path(output_dir, "demographic_pies_preview.png"), width = width_in,
               height = height_in, units = "in", res = 300, type = "cairo", bg = "white")
draw_figure()
dev.off()
grDevices::tiff(file.path(output_dir, "demographic_pies.tiff"), width = width_in,
                height = height_in, units = "in", res = 600, type = "cairo", compression = "lzw")
draw_figure()
dev.off()
print(source_data)
cat("Verified all category totals against saved cleaning results.\n")
