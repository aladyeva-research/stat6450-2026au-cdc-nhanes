# Compare original measurements with the existing centered-and-rescaled coding.
# Usage: Rscript NHANES_Before_After_Centering.R <complete_case_csv> <output_directory>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
library(grid)
d <- read.csv(args[1], na.strings = c("", "NA"), check.names = FALSE)
out <- args[2]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
stopifnot(nrow(d) == 8038L, !anyDuplicated(d$SEQN),
          !anyNA(d[c("RIDAGEYR", "BMXBMI", "age_10", "BMI_5")]),
          all(is.finite(d$RIDAGEYR)), all(is.finite(d$BMXBMI)))
n <- nrow(d)
dat <- data.frame(age_years = d$RIDAGEYR,
  age_centered = d$RIDAGEYR - 50, age_coded = (d$RIDAGEYR - 50)/10,
  BMI = d$BMXBMI, BMI_centered = d$BMXBMI - 25,
  BMI_coded = (d$BMXBMI - 25)/5)
stopifnot(max(abs(dat$age_coded - d$age_10)) < 1e-10,
          max(abs(dat$BMI_coded - d$BMI_5)) < 1e-10)
write.csv(dat, file.path(out, "Before_After_Coding_Source.csv"), row.names = FALSE)
summaries <- do.call(rbind, lapply(names(dat), function(v) {
  x <- dat[[v]]
  data.frame(variable = v, n = length(x), minimum = min(x), mean = mean(x),
             median = median(x), standard_deviation = sd(x), maximum_recorded = max(x))
}))
write.csv(summaries, file.path(out, "Before_After_Coding_Summaries.csv"), row.names = FALSE)
age_raw_breaks <- seq(19.5, 80.5, 1)
bmi_raw_breaks <- seq(14, 94, 2)
age_before <- hist(dat$age_years, breaks = age_raw_breaks, plot = FALSE)
age_after <- hist(dat$age_coded, breaks = (age_raw_breaks - 50)/10, plot = FALSE)
bmi_before <- hist(dat$BMI, breaks = bmi_raw_breaks, plot = FALSE)
bmi_after <- hist(dat$BMI_coded, breaks = (bmi_raw_breaks - 25)/5, plot = FALSE)
stopifnot(identical(age_before$counts, age_after$counts),
          identical(bmi_before$counts, bmi_after$counts),
          sum(age_before$counts) == n, sum(bmi_before$counts) == n)
for (v in c("age", "bmi")) {
  h1 <- if (v == "age") age_before else bmi_before
  h2 <- if (v == "age") age_after else bmi_after
  write.csv(data.frame(original_left = head(h1$breaks, -1),
    original_right = tail(h1$breaks, -1), coded_left = head(h2$breaks, -1),
    coded_right = tail(h2$breaks, -1), before_count = h1$counts,
    after_count = h2$counts), file.path(out, paste0(v, "_Matched_Bins.csv")), row.names = FALSE)
}

width_mm <- 183
height_mm <- 140
width_in <- width_mm / 25.4
height_in <- height_mm / 25.4
svg_w <- width_in * 72
svg_h <- height_in * 72
family <- "Arial"
ink <- "#203746"
blue <- "#4C78A8"
orange <- "#F2A65A"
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
  yy <- (1-y) * svg_h
  add_svg(sprintf(paste0('<text x="%.3f" y="%.3f" text-anchor="%s" ',
    'dominant-baseline="central" font-family="Arial" font-size="%.2f" ',
    'font-weight="%s" fill="%s" transform="rotate(%.1f %.3f %.3f)">%s</text>'),
    xx, yy, anchor, size, if (bold) "bold" else "normal", color,
    -rotation, xx, yy, xml_escape(label)))
}
line <- function(x, y, color = "#677681", width = .6, dashed = FALSE) {
  grid.lines(x, y, gp = gpar(col = color, lwd = width, lty = if (dashed) 2 else 1))
  add_svg(sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="%.3f"%s/>',
    paste(sprintf("%.3f,%.3f", x * svg_w, (1-y) * svg_h), collapse = " "),
    color, width * .75, if (dashed) ' stroke-dasharray="3,2"' else ""))
}
poly <- function(x, y, fill) {
  grid.polygon(x, y, gp = gpar(fill = fill, col = "white", lwd = .3))
  add_svg(sprintf('<polygon points="%s" fill="%s" stroke="white" stroke-width=".225"/>',
    paste(sprintf("%.3f,%.3f", x * svg_w, (1-y) * svg_h), collapse = " "), fill))
}
dots <- function(x, y, color) {
  color <- rep(color, length.out = length(x))
  grid.circle(x, y, r = unit(.43, "pt"),
              gp = gpar(fill = adjustcolor(color, alpha.f = .35), col = NA))
  add_svg(sprintf('<circle cx="%.3f" cy="%.3f" r=".43" fill="%s" fill-opacity=".35"/>',
    x * svg_w, (1-y) * svg_h, color))
}
# Vertical jitter is for display only; each pair uses identical vertical positions.
# All measured horizontal values are retained.
set.seed(20261208)
age_display_fraction <- runif(n)
bmi_display_fraction <- runif(n)

draw_panel <- function(h, values, x0, x1, xlim, ticks, tick_labels,
                       title, subtitle, xlabel, center, reference_label,
                       display_fraction, offset = 0, is_age = FALSE) {
  fx <- function(x) x0 + (x-xlim[1])/diff(xlim)*(x1-x0)
  top <- .810 - offset
  bottom <- .660 - offset
  axis_y <- .595 - offset
  ymax <- max(pretty(c(0, max(h$counts))))
  fy <- function(y) bottom + y/ymax*(top-bottom)
  txt(title, x0, .872-offset, size = 10, bold = TRUE, just = "left")
  txt(subtitle, x0, .845-offset, size = 7.7, just = "left")
  yt <- pretty(c(0, ymax), n = 3)
  yt <- yt[yt >= 0 & yt <= ymax]
  for (v in yt) {
    line(c(x0, x1), rep(fy(v), 2), color = "#E6EBEF", width = .4)
    txt(format(v, big.mark = ",", trim = TRUE), x0-.012, fy(v), size = 7.2, just = "right")
  }
  for (k in seq_along(h$counts)) {
    if (h$counts[k] == 0) next
    fill <- if (is_age && k == length(h$counts)) orange else blue
    poly(fx(c(h$breaks[k], h$breaks[k+1], h$breaks[k+1], h$breaks[k])),
         c(bottom, bottom, fy(h$counts[k]), fy(h$counts[k])), fill)
  }
  line(c(x0, x0), c(bottom, top))
  line(c(x0, x1), rep(bottom, 2))
  txt("Participants", x0-.064, mean(c(bottom, top)), size = 7.8, rotation = 90)
  yy <- .604 - offset + display_fraction*.024
  cols <- if (is_age) ifelse(dat$age_years == 80, orange, blue) else blue
  dots(fx(values), yy, cols)
  line(rep(fx(center), 2), c(axis_y+.004, top), color = ink, width = 1, dashed = TRUE)
  txt(reference_label, fx(center)+.007, top+.011, size = 7.1, bold = TRUE, just = "left")
  line(c(x0, x1), rep(axis_y, 2))
  for (k in seq_along(ticks)) {
    line(rep(fx(ticks[k]), 2), c(axis_y, axis_y-.006))
    txt(tick_labels[k], fx(ticks[k]), axis_y-.023, size = 7.7)
  }
  txt(xlabel, mean(c(x0, x1)), axis_y-.055, size = 8.4)
}

draw_figure <- function() {
  grid.newpage()
  svg_parts <<- character()
  txt("Age and BMI before and after model coding", .5, .976, size = 12, bold = TRUE)
  txt("The same 8,038 complete cases in every panel | Unweighted counts", .5, .945, size = 8.4)
  txt("Before: original values", .279, .911, size = 9.5, bold = TRUE)
  txt("After: centered and rescaled", .779, .911, size = 9.5, bold = TRUE)
  draw_panel(age_before, dat$age_years, .089, .469, c(19.5, 80.5),
    seq(20, 80, 10), c("20", "30", "40", "50", "60", "70", "80+"),
    "a  Age", sprintf("Mean: %.2f years; median: 52 years", mean(dat$age_years)),
    "Age (years)", 50, "Reference = 50", age_display_fraction, is_age = TRUE)
  draw_panel(age_after, dat$age_coded, .589, .969, (c(19.5, 80.5)-50)/10,
    seq(-3, 3), as.character(seq(-3, 3)),
    "b  Coded age", sprintf("Mean: %.3f; median: 0.20", mean(dat$age_coded)),
    "Coded age = (Age - 50) / 10", 0, "Reference = 0", age_display_fraction, is_age = TRUE)
  draw_panel(bmi_before, dat$BMI, .089, .469, c(12, 96), seq(15, 95, 10),
    as.character(seq(15, 95, 10)), "c  Body mass index (BMI)",
    sprintf("Mean: %.2f kg/m\u00b2; median: 28.7 kg/m\u00b2", mean(dat$BMI)),
    "Body mass index (kg/m\u00b2)", 25, "Reference = 25", bmi_display_fraction, offset = .405)
  draw_panel(bmi_after, dat$BMI_coded, .589, .969, (c(12, 96)-25)/5,
    seq(-2, 14, 2), as.character(seq(-2, 14, 2)), "d  Coded BMI",
    sprintf("Mean: %.3f; median: 0.74", mean(dat$BMI_coded)),
    "Coded BMI = (BMI - 25) / 5", 0, "Reference = 0", bmi_display_fraction, offset = .405)
  txt("Each dot represents one participant. Identical vertical jitter is used within each before/after pair.",
      .5, .086, size = 7.3)
  txt("Matched bins contain exactly the same participants before and after coding; the distribution shapes are unchanged.",
      .5, .062, size = 7.0)
  txt("Age 80 (coded 3, orange) means 80 years or older. Fixed reference values do not force sample means to zero.",
      .5, .038, size = 7.0)
  txt("Subtracting 50 or 25 centers the values; dividing by 10 or 5 then changes their units.",
      .5, .014, size = 7.3)
}

prefix <- file.path(out, "NHANES_Before_After_Centering")
png(paste0(prefix, "_Preview.png"), width = width_in, height = height_in,
    units = "in", res = 300, type = "cairo", bg = "white")
draw_figure()
dev.off()
# Matching R geometry is serialized with native editable text elements.
writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%smm" height="%smm" viewBox="0 0 %.3f %.3f">',
    width_mm, height_mm, svg_w, svg_h), '<rect width="100%" height="100%" fill="white"/>',
    svg_parts, '</svg>'), paste0(prefix, ".svg"), useBytes = TRUE)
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
writeLines(c("All 8,038 existing complete cases retained; no model fitting or new filtering.",
  "Both transformations reproduce the existing age_10 and BMI_5 columns to numerical precision.",
  "Matched-bin counts before and after are exactly equal within both variable pairs.",
  "Each participant appears in all four panels; dot jitter is display-only and identical within pairs.",
  "Raw age bins are 1 year wide, coded age bins 0.1; raw BMI bins 2 kg/m2, coded BMI bins 0.4.",
  "The resulting coded means are not zero because the references are fixed values, not sample means.",
  "Descriptive unweighted counts; no confidence intervals or tests.",
  "R grid/Cairo and matching editable-text SVG serializer used; no cross-backend rendering."),
  file.path(out, "QA_notes.txt"))
print(summaries, row.names = FALSE)
cat("Verified: identical matched-bin counts and 8,038 observations in every panel.\n")
