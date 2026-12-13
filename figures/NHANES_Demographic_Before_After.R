# Compare existing candidate and complete-case cohorts without changing them.
# Usage: Rscript NHANES_Demographic_Before_After.R <results_directory> <output_directory>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
input_dir <- args[1]
output_dir <- args[2]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
library(grid)

before <- read.csv(file.path(input_dir, "cleaned_diabetes_candidates.csv"),
                   na.strings = c("", "NA"), check.names = FALSE)
after <- read.csv(file.path(input_dir, "cleaned_diabetes_complete_cases.csv"),
                  na.strings = c("", "NA"), check.names = FALSE)
reference <- read.csv(file.path(input_dir, "category_counts.csv"))
fields <- c("BMI_5", "age_10", "female", "race", "education")
expected <- before[complete.cases(before[fields]), , drop = FALSE]
stopifnot(nrow(before) == 8206L, nrow(after) == 8038L,
          !anyDuplicated(before$SEQN), !anyDuplicated(after$SEQN),
          setequal(expected$SEQN, after$SEQN),
          !anyNA(before[c("female", "race")]), !anyNA(after[fields]))

definitions <- list(
  list(variable = "female", title = "a  Sex", codes = c("0", "1"),
       labels = c("Male", "Female"), legend_labels = c("Male", "Female")),
  list(variable = "race", title = "b  Race/ethnicity", codes = c("1", "2", "3", "4", "6", "7"),
       labels = c("Mexican American", "Other Hispanic", "Non-Hispanic White",
                  "Non-Hispanic Black", "Non-Hispanic Asian", "Other / multiracial"),
       legend_labels = c("Mexican American", "Other Hispanic", "Non-Hispanic\nWhite",
                         "Non-Hispanic\nBlack", "Non-Hispanic\nAsian", "Other / multiracial")),
  list(variable = "education", title = "c  Education", codes = c(as.character(1:5), "missing"),
       labels = c("Less than 9th grade", "9-11th grade", "High school / GED",
                  "Some college / associate degree", "College graduate or above", "Missing"),
       legend_labels = c("Less than\n9th grade", "9-11th grade", "High school / GED",
                         "Some college /\nassociate degree", "College graduate\nor above", "Missing")))

get_counts <- function(d, def) {
  value <- as.character(d[[def$variable]])
  value[is.na(value)] <- "missing"
  stopifnot(all(value %in% def$codes))
  n <- as.numeric(table(factor(value, levels = def$codes)))
  stopifnot(sum(n) == nrow(d))
  n
}
source_data <- do.call(rbind, lapply(definitions, function(def) {
  bn <- get_counts(before, def)
  an <- get_counts(after, def)
  ref <- reference[reference$variable == def$variable, ]
  known <- def$codes != "missing"
  match_ref <- match(as.numeric(def$codes[known]), ref$code)
  stopifnot(identical(bn[known], as.numeric(ref$candidate_n[match_ref])),
            identical(an[known], as.numeric(ref$complete_case_n[match_ref])))
  data.frame(variable = def$variable, code = def$codes, category = def$labels,
             before_n = bn, after_n = an,
             before_denominator = nrow(before), after_denominator = nrow(after),
             before_percent = 100 * bn / nrow(before),
             after_percent = 100 * an / nrow(after))
}))
source_data$change_percentage_points <- source_data$after_percent - source_data$before_percent
stopifnot(source_data$before_n[source_data$code == "missing"] == 12,
          source_data$after_n[source_data$code == "missing"] == 0)
write.csv(source_data, file.path(output_dir, "NHANES_Demographic_Before_After_Source.csv"), row.names = FALSE)

width_mm <- 183
height_mm <- 175
width_in <- width_mm / 25.4
height_in <- height_mm / 25.4
svg_w <- width_in * 72
svg_h <- height_in * 72
svg_parts <- character()
palette <- c("#4C78A8", "#F2A65A", "#8FA8B8", "#72AFA3", "#A38BB5", "#C7BDA8")
ink <- "#203746"
family <- "Arial"
fmt <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
add_svg <- function(x) svg_parts <<- c(svg_parts, x)
fig_text <- function(label, x, y, size = 8.2, color = ink, bold = FALSE, just = "centre") {
  grid.text(label, x, y, just = just,
            gp = gpar(fontfamily = family, fontsize = size, col = color,
                      fontface = if (bold) "bold" else "plain", lineheight = 1.05))
  lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  anchor <- switch(just, left = "start", right = "end", "middle")
  for (i in seq_along(lines)) {
    yy <- (1 - y) * svg_h + (i - (length(lines) + 1) / 2) * size * 1.05
    add_svg(sprintf('<text x="%.3f" y="%.3f" text-anchor="%s" dominant-baseline="central" font-family="Arial" font-size="%.2f" font-weight="%s" fill="%s">%s</text>',
                    x * svg_w, yy, anchor, size, if (bold) "bold" else "normal", color, xml_escape(lines[i])))
  }
}
fig_polygon <- function(x, y, fill, stroke = "white", line_width = 1) {
  grid.polygon(x, y, gp = gpar(fill = fill, col = stroke, lwd = line_width))
  add_svg(sprintf('<polygon points="%s" fill="%s" stroke="%s" stroke-width="%.3f"/>',
                  paste(sprintf("%.3f,%.3f", x * svg_w, (1 - y) * svg_h), collapse = " "),
                  fill, stroke, line_width * 0.75))
}
fig_dot <- function(x, y, color) {
  grid.circle(x, y, r = unit(0.035, "inches"), gp = gpar(fill = color, col = NA))
  add_svg(sprintf('<circle cx="%.3f" cy="%.3f" r="2.52" fill="%s"/>', x * svg_w, (1 - y) * svg_h, color))
}
fig_line <- function(x, y, color = "#6F777D", width = 0.7) {
  grid.lines(x, y, gp = gpar(col = color, lwd = width))
  add_svg(sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="%.3f"/>',
                  paste(sprintf("%.3f,%.3f", x * svg_w, (1 - y) * svg_h), collapse = " "), color, width * 0.75))
}

draw_pie <- function(ds, def, stage, cx, cy) {
  n <- ds[[paste0(stage, "_n")]]
  percent <- ds[[paste0(stage, "_percent")]]
  proportion <- n / sum(n)
  bounds <- pi / 2 - c(0, cumsum(proportion)) * 2 * pi
  rx <- 0.63 / width_in
  ry <- 0.63 / height_in
  colors <- palette
  if (def$variable == "education") colors[6] <- "#D9DDE0"
  for (k in seq_along(n)) {
    if (n[k] == 0) next
    theta <- seq(bounds[k], bounds[k + 1], length.out = 120)
    missing_slice <- def$codes[k] == "missing"
    fig_polygon(c(cx, cx + rx * cos(theta)), c(cy, cy + ry * sin(theta)), colors[k],
                 stroke = if (missing_slice) colors[k] else "white",
                 line_width = if (missing_slice) 0.1 else 1)
    mid <- (bounds[k] + bounds[k + 1]) / 2
    small <- percent[k] < 9
    if (def$codes[k] == "missing") {
      tx <- cx - 0.045
      ty <- cy + ry * 1.10
      fig_line(c(cx + rx * 0.97 * cos(mid), cx - 0.020, tx + 0.016),
               c(cy + ry * 0.97 * sin(mid), ty, ty))
    } else {
      scale <- if (small) 1.12 else 0.64
      tx <- cx + scale * rx * cos(mid)
      ty <- cy + scale * ry * sin(mid)
      if (small) fig_line(cx + rx * cos(mid) * c(0.94, 1.05),
                         cy + ry * sin(mid) * c(0.94, 1.05))
    }
    label_color <- if (!small && k == 1) "white" else ink
    fig_text(sprintf("%.1f%%", percent[k]), tx, ty, size = 9.1, color = label_color, bold = TRUE)
  }
}

draw_figure <- function() {
  grid.newpage()
  svg_parts <<- character()
  fig_text("Demographics before and after complete-case filtering", 0.5, 0.978, size = 11.3, bold = TRUE)
  fig_text(paste0("Before filtering (n = ", fmt(nrow(before)), ")"), 0.5, 0.865, size = 10.1, bold = TRUE)
  fig_text(paste0("After filtering (n = ", fmt(nrow(after)), ")"), 0.5, 0.575, size = 10.1, bold = TRUE)
  for (j in seq_along(definitions)) {
    def <- definitions[[j]]
    ds <- source_data[source_data$variable == def$variable, ]
    cx <- (j - 0.5) / 3
    fig_text(def$title, cx, 0.923, size = 11.2, bold = TRUE)
    draw_pie(ds, def, "before", cx, 0.735)
    draw_pie(ds, def, "after", cx, 0.445)
    fig_text("Before", cx + 0.062, 0.327, size = 8.2, bold = TRUE, just = "right")
    fig_text("After", cx + 0.149, 0.327, size = 8.2, bold = TRUE, just = "right")
    ys <- seq(0.285, by = -0.037, length.out = nrow(ds))
    for (k in seq_len(nrow(ds))) {
      color <- if (def$variable == "education" && def$codes[k] == "missing") "#D9DDE0" else palette[k]
      fig_dot(cx - 0.150, ys[k], color)
      fig_text(def$legend_labels[k], cx - 0.135, ys[k], size = 8.1, just = "left")
      fig_text(fmt(ds$before_n[k]), cx + 0.062, ys[k], size = 8.1, just = "right")
      fig_text(fmt(ds$after_n[k]), cx + 0.149, ys[k], size = 8.1, just = "right")
    }
  }
  fig_text("Before: eligible adults with definite diabetes responses. After: complete predictor records.",
            0.5, 0.061, size = 7.8)
  fig_text("Removed 168 participants (2.0%) with missing body mass index (BMI) and/or education.",
            0.5, 0.036, size = 7.8)
  fig_text("Unweighted percentages; GED = General Educational Development. Rounding may prevent totals of 100%.",
            0.5, 0.011, size = 7.8)
  writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="183mm" height="175mm" viewBox="0 0 %.3f %.3f">', svg_w, svg_h),
               '<rect width="100%" height="100%" fill="white"/>', svg_parts, '</svg>'),
             file.path(output_dir, "NHANES_Demographic_Before_After.svg"), useBytes = TRUE)
}

# Native R devices render all figure outputs. Editable SVG text is serialized
# from the same primitives, without requiring the unavailable svglite font DLL.
prefix <- file.path(output_dir, "NHANES_Demographic_Before_After")
grDevices::cairo_pdf(paste0(prefix, ".pdf"), width = width_in, height = height_in, family = family)
draw_figure()
dev.off()
grDevices::png(paste0(prefix, ".png"), width = width_in, height = height_in,
               units = "in", res = 600, type = "cairo", bg = "white")
draw_figure()
dev.off()
grDevices::png(paste0(prefix, "_Preview.png"), width = width_in, height = height_in,
               units = "in", res = 300, type = "cairo", bg = "white")
draw_figure()
dev.off()
grDevices::tiff(paste0(prefix, ".tiff"), width = width_in, height = height_in,
                units = "in", res = 600, type = "cairo", compression = "lzw")
draw_figure()
dev.off()
print(source_data)
cat("Largest absolute percentage-point change:", max(abs(source_data$change_percentage_points)), "\n")
cat("All cohort sizes, subset membership, category totals and reference counts verified.\n")
