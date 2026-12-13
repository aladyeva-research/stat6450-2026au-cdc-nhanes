# Regenerate the five descriptive report figures from Step1 CSV outputs.
# Usage: Rscript render_step1_figures.R [results_directory]
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Supply at most one results directory.")
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
figure_repo <- if (length(script_arg)) dirname(normalizePath(sub("^--file=", "", script_arg[1]),
  winslash = "/", mustWork = TRUE)) else normalizePath(getwd(), winslash = "/")
figure_input <- if (length(args)) normalizePath(args[1], winslash = "/", mustWork = TRUE) else
  file.path(figure_repo, "results", "cleaning_lasso_R")
required_inputs <- c("cleaned_diabetes_complete_cases.csv", "cleaned_diabetes_candidates.csv",
  "cleaned_master_with_flags.csv", "category_counts.csv", "cohort_flow.csv")
if (!all(file.exists(file.path(figure_input, required_inputs))))
  stop("Run Step1 first; the figure scripts need its cleaned CSV files and count tables.")
if (!capabilities("cairo")) stop("The figure exports require R with Cairo graphics support.")
figure_tasks <- list(
  cohort_flow = list(script = "NHANES_Cohort_Flow.R", input = figure_input),
  demographic_pies = list(script = "NHANES_Demographic_Pies.R", input = figure_input),
  demographic_before_after = list(script = "NHANES_Demographic_Before_After.R", input = figure_input),
  predictor_distributions = list(script = "NHANES_Preselected_Predictor_Distributions.R",
    input = file.path(figure_input, "cleaned_diabetes_complete_cases.csv")),
  before_after_centering = list(script = "NHANES_Before_After_Centering.R",
    input = file.path(figure_input, "cleaned_diabetes_complete_cases.csv")))
figure_rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
for (figure_name in names(figure_tasks)) {
  task <- figure_tasks[[figure_name]]
  figure_dest <- file.path(figure_input, "report_figures", figure_name)
  dir.create(figure_dest, recursive = TRUE, showWarnings = FALSE)
  cat("Rendering ", figure_name, "\n", sep = "")
  status <- system2(figure_rscript, shQuote(c(file.path(figure_repo, "figures", task$script),
    task$input, figure_dest)))
  if (status != 0L) stop("Figure failed: ", task$script)
}
cat("All five figure scripts completed: ", file.path(figure_input, "report_figures"), "\n", sep = "")
