# Descriptive distributions of the five preselected predictors; no model fitting.
# Usage: Rscript NHANES_Preselected_Predictor_Distributions.R <complete_case_csv> <output_directory>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
library(grid)
d <- read.csv(args[1], na.strings = c("", "NA"), check.names = FALSE)
out <- args[2]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
fields <- c("RIDAGEYR", "BMXBMI", "female", "race", "education")
stopifnot(nrow(d) == 8038L, !anyDuplicated(d$SEQN), !anyNA(d[fields]),
          all(is.finite(d$BMXBMI)), all(d$BMXBMI > 0),
          all(d$RIDAGEYR >= 20 & d$RIDAGEYR <= 80),
          all(d$RIDAGEYR == floor(d$RIDAGEYR)))
n <- nrow(d)
fmt <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
defs <- list(
  list(field = "female", title = "c  Sex", codes = 0:1,
       labels = c("Male", "Female")),
  list(field = "race", title = "d  Race/ethnicity", codes = c(1, 2, 3, 4, 6, 7),
       labels = c("Mexican American", "Other Hispanic", "Non-Hispanic White",
                  "Non-Hispanic Black", "Non-Hispanic Asian", "Other / multiracial")),
  list(field = "education", title = "e  Education", codes = 1:5,
       labels = c("Less than 9th grade", "9-11th grade", "High school / GED",
                  "Some college / associate degree", "College graduate or above")))
categories <- do.call(rbind, lapply(defs, function(def) {
  stopifnot(all(d[[def$field]] %in% def$codes))
  ct <- as.numeric(table(factor(d[[def$field]], levels = def$codes)))
  stopifnot(sum(ct) == n)
  data.frame(variable = def$field, code = def$codes, category = def$labels,
             count = ct, denominator = n, percent = 100 * ct / n)
}))
stopifnot(identical(categories$count,
  as.numeric(c(3912, 4126, 929, 822, 2802, 2136, 963, 386, 619, 880, 1954, 2624, 1961))))
age_hist <- hist(d$RIDAGEYR, breaks = seq(19.5, 80.5, by = 1), plot = FALSE)
bmi_hist <- hist(d$BMXBMI, breaks = seq(14, 94, by = 2), plot = FALSE)
stopifnot(sum(age_hist$counts) == n, sum(bmi_hist$counts) == n)
write.csv(d[fields], file.path(out, "Predictor_Source_Data.csv"), row.names = FALSE)
write.csv(categories, file.path(out, "Categorical_Distributions.csv"), row.names = FALSE)
continuous <- do.call(rbind, lapply(c("RIDAGEYR", "BMXBMI"), function(v) {
  q <- quantile(d[[v]], c(0, .25, .5, .75, 1))
  data.frame(variable = v, n = n, minimum = q[1], first_quartile = q[2],
             median = q[3], third_quartile = q[4], maximum_recorded = q[5])
}))
write.csv(continuous, file.path(out, "Continuous_Summaries.csv"), row.names = FALSE)
for (v in c("age", "bmi")) {
  h <- if (v == "age") age_hist else bmi_hist
  write.csv(data.frame(left_boundary = head(h$breaks, -1),
    right_boundary = tail(h$breaks, -1), count = h$counts),
    file.path(out, paste0(v, "_Histogram_Counts.csv")), row.names = FALSE)
}

width_mm <- 183
height_mm <- 160
width_in <- width_mm / 25.4
height_in <- height_mm / 25.4
svg_w <- width_in * 72
svg_h <- height_in * 72
family <- "Arial"
ink <- "#203746"
blue <- "#4C78A8"
orange <- "#F2A65A"
palette <- c(blue, orange, "#8FA8B8", "#72AFA3", "#A38BB5", "#C7BDA8")
svg_parts <- character()
xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
add_svg <- function(x) svg_parts <<- c(svg_parts, x)
txt <- function(label, x, y, size = 8, bold = FALSE, color = ink,
                just = "centre", rotation = 0) {
  grid.text(label, x, y, just = just, rot = rotation,
    gp = gpar(fontfamily = family, fontsize = size, col = color,
              fontface = if (bold) "bold" else "plain"))
  anchor <- switch(just, left = "start", right = "end", "middle")
  xx <- x * svg_w
  yy <- (1 - y) * svg_h
  add_svg(sprintf(paste0('<text x="%.3f" y="%.3f" text-anchor="%s" ',
    'dominant-baseline="central" font-family="Arial" font-size="%.2f" ',
    'font-weight="%s" fill="%s" transform="rotate(%.1f %.3f %.3f)">%s</text>'),
    xx, yy, anchor, size, if (bold) "bold" else "normal", color,
    -rotation, xx, yy, xml_escape(label)))
}
line <- function(x, y, color = "#677681", width = .6) {
  grid.lines(x, y, gp = gpar(col = color, lwd = width))
  add_svg(sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="%.3f"/>',
    paste(sprintf("%.3f,%.3f", x * svg_w, (1-y) * svg_h), collapse = " "), color, width * .75))
}
poly <- function(x, y, fill, border = "white", width = .6) {
  grid.polygon(x, y, gp = gpar(fill = fill, col = border, lwd = width))
  add_svg(sprintf('<polygon points="%s" fill="%s" stroke="%s" stroke-width="%.3f"/>',
    paste(sprintf("%.3f,%.3f", x * svg_w, (1-y) * svg_h), collapse = " "),
    fill, border, width * .75))
}
dots <- function(x, y, color = blue, radius_pt = .43, opacity = .35) {
  color <- rep(color, length.out = length(x))
  grid.circle(x, y, r = unit(radius_pt, "pt"),
    gp = gpar(fill = adjustcolor(color, alpha.f = opacity), col = NA))
  add_svg(sprintf('<circle cx="%.3f" cy="%.3f" r="%.3f" fill="%s" fill-opacity="%.3f"/>',
    x * svg_w, (1-y) * svg_h, radius_pt, color, opacity))
}
# Random vertical positions separate overlapping observations only.
# No observation is removed and horizontal values are unchanged.
set.seed(20261208)
display_y_age <- runif(n, .659, .683)
display_y_bmi <- runif(n, .659, .683)

draw_continuous <- function(h, values, x0, x1, xlim, ticks, tick_labels,
                            title, subtitle, xlabel, jitter_y, is_age = FALSE) {
  fx <- function(x) x0 + (x - xlim[1]) / diff(xlim) * (x1 - x0)
  top <- .852
  bottom <- .714
  ymax <- max(pretty(c(0, max(h$counts))))
  fy <- function(y) bottom + y / ymax * (top - bottom)
  txt(title, x0, .903, size = 10.2, bold = TRUE, just = "left")
  txt(subtitle, x0, .878, size = 7.8, just = "left")
  yt <- pretty(c(0, ymax), n = 3)
  yt <- yt[yt >= 0 & yt <= ymax]
  for (v in yt) {
    line(c(x0, x1), rep(fy(v), 2), color = "#E6EBEF", width = .4)
    txt(fmt(v), x0 - .012, fy(v), size = 7.1, just = "right")
  }
  for (k in seq_along(h$counts)) {
    if (h$counts[k] == 0) next
    fill <- if (is_age && h$mids[k] == 80) orange else blue
    xl <- fx(h$breaks[k])
    xr <- fx(h$breaks[k + 1])
    poly(c(xl, xr, xr, xl), c(bottom, bottom, fy(h$counts[k]), fy(h$counts[k])),
         fill, border = "white", width = .3)
  }
  line(c(x0, x0), c(bottom, top))
  line(c(x0, x1), rep(bottom, 2))
  txt("Participants", x0 - .065, mean(c(bottom, top)), size = 7.8, rotation = 90)
  dot_colors <- if (is_age) ifelse(values == 80, orange, blue) else blue
  dots(fx(values), jitter_y, color = dot_colors)
  line(c(x0, x1), c(.649, .649))
  for (k in seq_along(ticks)) {
    line(rep(fx(ticks[k]), 2), c(.649, .644))
    txt(tick_labels[k], fx(ticks[k]), .630, size = 7.4)
  }
  txt(xlabel, mean(c(x0, x1)), .601, size = 8.2)
}

draw_category <- function(def, cx, left, right) {
  ds <- categories[categories$variable == def$field, ]
  bounds <- pi/2 - c(0, cumsum(ds$count / n)) * 2*pi
  cy <- .391
  rx <- .57 / width_in
  ry <- .57 / height_in
  txt(def$title, left, .516, size = 9.7, bold = TRUE, just = "left")
  for (k in seq_len(nrow(ds))) {
    th <- seq(bounds[k], bounds[k + 1], length.out = 100)
    poly(c(cx, cx + rx*cos(th)), c(cy, cy + ry*sin(th)), palette[k])
    mid <- mean(bounds[c(k, k + 1)])
    small <- ds$percent[k] < 9
    scale <- if (small) 1.15 else .65
    tx <- cx + scale * rx * cos(mid)
    ty <- cy + scale * ry * sin(mid)
    if (small) line(cx + rx*cos(mid)*c(.96, 1.07), cy + ry*sin(mid)*c(.96, 1.07))
    txt(sprintf("%.1f%%", ds$percent[k]), tx, ty, size = 8.2, bold = TRUE,
        color = if (k == 1 && !small) "white" else ink)
    yy <- .266 - (k - 1) * .029
    dots(left + .006, yy, palette[k], radius_pt = 2.3, opacity = 1)
    txt(ds$category[k], left + .022, yy, size = 7.0, just = "left")
    txt(fmt(ds$count[k]), right, yy, size = 7.0, just = "right")
  }
}

draw_figure <- function() {
  grid.newpage()
  svg_parts <<- character()
  txt("Distribution of the five preselected predictors", .5, .975,
      size = 12, bold = TRUE)
  txt("Final filtered sample: 8,038 complete cases | Unweighted distributions", .5, .944,
      size = 8.4)
  draw_continuous(age_hist, d$RIDAGEYR, .089, .469, c(19.5, 80.5),
    seq(20, 80, 10), c("20", "30", "40", "50", "60", "70", "80+"),
    "a  Age", "Median: 52 years; recorded range: 20-80+",
    "Age (years; 80 = 80 or older)", display_y_age, is_age = TRUE)
  draw_continuous(bmi_hist, d$BMXBMI, .589, .968, c(12, 96),
    seq(15, 95, 10), as.character(seq(15, 95, 10)),
    "b  Body mass index (BMI)", "Median: 28.7 kg/m\u00b2; range: 14.2-92.3 kg/m\u00b2",
    "Body mass index (kg/m\u00b2)", display_y_bmi)
  txt("Dot strips: one dot per participant; vertical jitter separates overlapping dots.",
      .5, .558, size = 7.6)
  draw_category(defs[[1]], .175, .034, .307)
  draw_category(defs[[2]], .506, .357, .639)
  draw_category(defs[[3]], .835, .689, .973)
  txt("Age bars use 1-year bins; BMI bars use 2 kg/m\u00b2 bins. Orange age marks denote age 80+ (n = 507).",
      .5, .064, size = 7.1)
  txt("Counts and percentages describe the analyzed sample; they are not weighted population estimates.",
      .5, .042, size = 7.1)
  txt("GED = General Educational Development. Percentages may not sum to 100% because of rounding.",
      .5, .020, size = 7.1)
}

prefix <- file.path(out, "NHANES_Preselected_Predictor_Distributions")
png(paste0(prefix, "_Preview.png"), width = width_in, height = height_in,
    units = "in", res = 300, type = "cairo", bg = "white")
draw_figure()
dev.off()
# The SVG uses the same R-calculated geometry and editable text as the grid output.
writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%smm" height="%smm" viewBox="0 0 %.3f %.3f">',
    width_mm, height_mm, svg_w, svg_h),
    '<rect width="100%" height="100%" fill="white"/>', svg_parts, '</svg>'),
    paste0(prefix, ".svg"), useBytes = TRUE)
cairo_pdf(paste0(prefix, ".pdf"), width = width_in, height = height_in, family = family)
draw_figure()
dev.off()
png(paste0(prefix, ".png"), width = width_in, height = height_in,
    units = "in", res = 600, type = "cairo", bg = "white")
draw_figure()
dev.off()
tiff(paste0(prefix, ".tiff"), width = width_in, height = height_in,
     units = "in", res = 600, type = "cairo", compression = "lzw", bg = "white")
draw_figure()
dev.off()
writeLines(c("All 8,038 complete-case participants included; no new filtering or model fitting.",
  "Age and BMI were plotted in original units. Age 80 is the released 80-or-older category.",
  "Every participant appears in both dot strips; seeded vertical jitter is display-only.",
  "Percentages and histogram counts are unweighted sample descriptions.",
  "R grid/Cairo generated the outputs; the matching R SVG serializer preserves editable text.",
  "No confidence intervals or hypothesis tests were calculated for this descriptive figure."),
  file.path(out, "QA_notes.txt"))
print(continuous, row.names = FALSE)
cat("All category and histogram denominators verified: ", n, "\n", sep = "")
