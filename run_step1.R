# Run from the repository root: Rscript run_step1.R
# Rscript run_step1.R --smoke runs two repeats for a quick execution check.
args <- commandArgs(trailingOnly = TRUE)
if (any(!args %in% c("--smoke", "--help"))) stop("Use --smoke or --help only.")
if ("--help" %in% args) {
  cat("Rscript run_step1.R          # full 20-repeat analysis and all Step1 figures\n",
      "Rscript run_step1.R --smoke  # two repeats; not the reported stability experiment\n", sep = "")
  quit(status = 0)
}
step1_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
step1_repo <- if (length(step1_arg)) dirname(normalizePath(sub("^--file=", "", step1_arg[1]),
  winslash = "/", mustWork = TRUE)) else normalizePath(getwd(), winslash = "/")
setwd(step1_repo)
if (!capabilities("cairo")) stop("The figure exports require an R build with Cairo graphics support.")
options(nhanes.project_dir = step1_repo)
source(file.path(step1_repo, "setup_nhanes_R.R"), encoding = "UTF-8")
step1_smoke <- "--smoke" %in% args
nhanes_params <- list(repeated_cv_repeats = if (step1_smoke) 2L else 20L,
  output_dir = if (step1_smoke) "results/smoke_cleaning_lasso_R" else "results/cleaning_lasso_R")
step1_results <- file.path(step1_repo, nhanes_params$output_dir)
source(file.path(step1_repo, "Step1_Initial_Cleaning_and_LASSO.R"), encoding = "UTF-8")
stopifnot(verification$status == "passed")
step1_rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
step1_status <- system2(step1_rscript,
  c(shQuote(file.path(step1_repo, "render_step1_figures.R")), shQuote(step1_results)))
if (step1_status != 0L) stop("Analysis completed, but a figure script failed. See its error above.")
cat("\nStep1 completed. Results and figures: ", step1_results, "\n", sep = "")
if (step1_smoke) cat("Smoke run only: use the full run to reproduce the 20-repeat stability table.\n")
