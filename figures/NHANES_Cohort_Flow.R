# Reproduce the cohort flow diagram from the existing analysis outputs.
# Usage: Rscript NHANES_Cohort_Flow.R <results_directory> <output_directory>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
input_dir <- args[1]
output_dir <- args[2]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
library(grid)

flow <- read.csv(file.path(input_dir, "cohort_flow.csv"))
master <- read.csv(file.path(input_dir, "cleaned_master_with_flags.csv"),
                   na.strings = c("", "NA"), check.names = FALSE)
n_eligible <- flow$n[flow$step == "Adults 20+, not known pregnant"]
n_outcome <- flow$n[flow$step == "Definite yes/no outcome"]
n_complete <- flow$n[flow$step == "Complete five predictors"]
n_cases <- flow$n[flow$step == "Diabetes cases in complete cases"]
adults <- master[master$eligible_adult_domain, , drop = FALSE]
known <- master[master$eligible_known_outcome, , drop = FALSE]
n_borderline <- sum(adults$DIQ010 == 3, na.rm = TRUE)
n_unknown <- sum(adults$DIQ010 == 9, na.rm = TRUE)
n_bmi <- sum(is.na(known$BMI_5))
n_education <- sum(is.na(known$education))
n_both <- sum(is.na(known$BMI_5) & is.na(known$education))
n_outcome_excluded <- n_eligible - n_outcome
n_predictor_excluded <- n_outcome - n_complete
stopifnot(nrow(adults) == n_eligible, nrow(known) == n_outcome,
          n_borderline + n_unknown == n_outcome_excluded,
          n_bmi + n_education - n_both == n_predictor_excluded,
          identical(as.numeric(c(n_eligible, n_outcome, n_complete)), c(8457, 8206, 8038)))

pct <- function(n, d) sprintf("%.1f%%", 100 * n / d)
fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
source_data <- data.frame(
  item = c("Eligible adults", "Definite yes/no outcome", "Complete predictors",
           "Outcome exclusions", "Borderline diabetes", "Do not know",
           "Predictor exclusions", "BMI missing only", "Education missing only", "Both missing"),
  n = c(n_eligible, n_outcome, n_complete, n_outcome_excluded, n_borderline,
        n_unknown, n_predictor_excluded, n_bmi - n_both, n_education - n_both, n_both),
  denominator = c(n_eligible, n_eligible, n_eligible, n_eligible, n_eligible,
                  n_eligible, n_outcome, n_outcome, n_outcome, n_outcome))
source_data$percent <- 100 * source_data$n / source_data$denominator
write.csv(source_data, file.path(output_dir, "cohort_flow_source.csv"), row.names = FALSE)

family <- "Arial"
ink <- "#203746"
blue <- "#365F7F"
blue_fill <- "#EFF4F8"
orange <- "#95623D"
orange_fill <- "#FAF4EF"
line_color <- "#73808A"

# Export the same grid primitives as editable SVG text. This base-R path avoids
# the unavailable svglite font dependency; PDF and PNG use R's native devices.
svg_parts <- character()
svg_w <- 183 / 25.4 * 72
svg_h <- 88.9 / 25.4 * 72
xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
add_svg <- function(x) svg_parts <<- c(svg_parts, x)
fig_text <- function(label, x, y, gp) {
  grid.text(label, x, y, gp = gp)
  lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  size <- if (is.null(gp$fontsize)) 10 else gp$fontsize
  color <- if (is.null(gp$col)) ink else gp$col
  weight <- if (!is.null(gp$font) && gp$font == 2L) "bold" else "normal"
  gap <- size * if (is.null(gp$lineheight)) 1.2 else gp$lineheight
  for (i in seq_along(lines)) {
    yy <- (1 - y) * svg_h + (i - (length(lines) + 1) / 2) * gap
    add_svg(sprintf('<text x="%.3f" y="%.3f" text-anchor="middle" dominant-baseline="central" font-family="Arial" font-size="%.2f" font-weight="%s" fill="%s">%s</text>',
                    x * svg_w, yy, size, weight, color, xml_escape(lines[i])))
  }
}
fig_rect <- function(x, y, width, height, r, gp) {
  grid.roundrect(x, y, width = width, height = height, r = r, gp = gp)
  add_svg(sprintf('<rect x="%.3f" y="%.3f" width="%.3f" height="%.3f" rx="3.24" fill="%s" stroke="%s" stroke-width="%.2f"/>',
                  (x - width / 2) * svg_w, (1 - y - height / 2) * svg_h,
                  width * svg_w, height * svg_h, gp$fill, gp$col, gp$lwd * 0.75))
}
fig_line <- function(x, y, arrow, gp) {
  grid.lines(x, y, arrow = arrow, gp = gp)
  points <- paste(sprintf("%.3f,%.3f", x * svg_w, (1 - y) * svg_h), collapse = " ")
  add_svg(sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="0.75" marker-end="url(#arrow)"/>', points, gp$col))
}

draw_figure <- function() {
  svg_parts <<- character()
  grid.newpage()
  gp_text <- gpar(fontfamily = family, col = ink)
  pushViewport(viewport(gp = gp_text))
  # Process arrows and exclusion branches are drawn before the boxes.
  for (x in c(0.335, 0.665)) {
    fig_line(x = c(x - 0.025, x + 0.025), y = c(0.75, 0.75),
               arrow = arrow(length = unit(0.055, "inches"), type = "closed"),
               gp = gpar(col = line_color, fill = line_color, lwd = 1))
    fig_line(x = c(x, x), y = c(0.75, 0.445),
               arrow = arrow(length = unit(0.055, "inches"), type = "closed"),
               gp = gpar(col = line_color, fill = line_color, lwd = 1))
  }
  main_box <- function(x, heading, n, fraction, extra = NULL) {
    fig_rect(x, 0.75, width = 0.28, height = 0.28,
                   r = unit(0.045, "inches"),
                   gp = gpar(fill = blue_fill, col = blue, lwd = 1))
    fig_text(heading, x, 0.835, gp = gpar(fontsize = 10, fontface = "bold", col = ink))
    fig_text(paste0("n = ", fmt(n)), x, 0.757,
              gp = gpar(fontsize = 16, fontface = "bold", col = blue))
    fig_text(fraction, x, 0.693, gp = gpar(fontsize = 9.5, col = ink))
    if (!is.null(extra)) fig_text(extra, x, 0.642, gp = gpar(fontsize = 8.5, col = ink))
  }
  main_box(0.17, "Eligible adults (age 20+)", n_eligible, "Starting sample")
  main_box(0.50, "Definite yes/no outcome", n_outcome,
           paste0(pct(n_outcome, n_eligible), " of ", fmt(n_eligible)))
  main_box(0.83, "Complete predictors", n_complete,
           paste0(pct(n_complete, n_eligible), " of ", fmt(n_eligible)),
           paste0(fmt(n_cases), " diabetes cases"))

  exclusion_box <- function(x, title, percentage, detail) {
    fig_rect(x, 0.30, width = 0.31, height = 0.29,
                   r = unit(0.045, "inches"),
                   gp = gpar(fill = orange_fill, col = orange, lwd = 0.9))
    fig_text(title, x, 0.398, gp = gpar(fontsize = 10.2, fontface = "bold", col = orange))
    fig_text(percentage, x, 0.341, gp = gpar(fontsize = 9.5, col = ink))
    fig_text(detail, x, 0.240,
              gp = gpar(fontsize = 9.3, lineheight = 1.15, col = ink))
  }
  exclusion_box(0.335, paste0("Excluded: ", fmt(n_outcome_excluded)),
                paste0(pct(n_outcome_excluded, n_eligible), " of ", fmt(n_eligible)),
                paste0(n_borderline, " borderline responses\n", n_unknown, " do-not-know responses"))
  exclusion_box(0.665, paste0("Excluded: ", fmt(n_predictor_excluded)),
                paste0(pct(n_predictor_excluded, n_outcome), " of ", fmt(n_outcome)),
                paste0("BMI only: ", n_bmi - n_both, "\nEducation only: ", n_education - n_both,
                       "\nBoth missing: ", n_both))
  fig_text("All counts and percentages are unweighted. BMI = body mass index.",
            0.5, 0.067, gp = gpar(fontsize = 8.5, col = "#4F5961"))
  fig_text("Each exclusion percentage uses the preceding cohort as its denominator.",
            0.5, 0.021, gp = gpar(fontsize = 8.5, col = "#4F5961"))
  popViewport()
  writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="183mm" height="88.9mm" viewBox="0 0 %.3f %.3f">', svg_w, svg_h),
               '<defs><marker id="arrow" markerWidth="6" markerHeight="6" refX="5" refY="3" orient="auto"><path d="M0,0 L6,3 L0,6 Z" fill="#73808A"/></marker></defs>',
               '<rect width="100%" height="100%" fill="white"/>', svg_parts, '</svg>'),
             file.path(output_dir, "cohort_flow.svg"), useBytes = TRUE)
}

width_in <- 183 / 25.4
height_in <- 88.9 / 25.4
grDevices::cairo_pdf(file.path(output_dir, "cohort_flow.pdf"), width = width_in,
                     height = height_in, family = family)
draw_figure()
dev.off()
grDevices::png(file.path(output_dir, "cohort_flow.png"), width = width_in,
               height = height_in, units = "in", res = 600, type = "cairo", bg = "white")
draw_figure()
dev.off()
grDevices::tiff(file.path(output_dir, "cohort_flow.tiff"), width = width_in,
                height = height_in, units = "in", res = 600, compression = "lzw", type = "cairo")
draw_figure()
dev.off()
cat("Verified cohort counts and exported figure.\n")
