# CDC P_DBQ DBD895 codebook:
# https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_DBQ.htm#DBD895
# 0:21 are exact counts; 5555 means >21 meals/week, not an exact count.
# Only refusal (7777), do not know (9999), and actual missingness become NA.
clean_meals_away <- function(x) {
  allowed <- c(0:21, 5555, 7777, 9999)
  unexpected <- unique(x[!is.na(x) & !x %in% allowed])
  if (length(unexpected)) stop("Unexpected DBD895 code(s): ", paste(unexpected,collapse=", "))
  x[x %in% c(7777,9999)] <- NA_real_
  x
}

assert_exact_meal_counts <- function(x) {
  if (any(x == 5555, na.rm=TRUE)) stop(
    "A valid >21 meals/week response remains in the final cohort. ",
    "Use an explicitly categorical or censored specification; 5555 is not an exact meal count.")
  stopifnot(all(is.na(x) | x %in% 0:21))
  invisible(TRUE)
}
