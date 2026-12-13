# Knit the canonical Step1 notebook; run from a terminal or source in RStudio.
# Rscript run_step1.R --smoke checks execution with two repeats in a separate folder.
step1_args <- if(interactive()) character() else commandArgs(trailingOnly=TRUE)
if(any(!step1_args %in% c("--smoke","--help"))) stop("Use --smoke or --help only.")
if("--help" %in% step1_args) {
  cat("Rscript run_step1.R          # full 20-repeat Step1 Rmd and HTML\n",
      "Rscript run_step1.R --smoke  # two repeats; not the reported stability experiment\n",sep="")
} else {
  step1_file <- grep("^--file=",commandArgs(FALSE),value=TRUE)
  step1_root <- if(length(step1_file)) dirname(normalizePath(sub("^--file=","",step1_file[1]),winslash="/",mustWork=TRUE)) else normalizePath(getwd(),winslash="/",mustWork=TRUE)
  setwd(step1_root)
  options(nhanes.project_dir=step1_root)
  source("setup_nhanes_R.R",encoding="UTF-8")
  if(!capabilities("cairo")) stop("The figure exports require R with Cairo graphics support.")
  step1_smoke <- "--smoke" %in% step1_args
  step1_render_params <- if(step1_smoke) list(repeated_cv_repeats=2L,
    output_dir="results/smoke_cleaning_lasso_R") else NULL
  step1_html <- if(step1_smoke) "Step1_Initial_Cleaning_and_LASSO_smoke.html" else "Step1_Initial_Cleaning_and_LASSO.html"
  step1_html_dir <- if(step1_smoke) file.path(step1_root,"results/smoke_cleaning_lasso_R") else step1_root
  dir.create(step1_html_dir,recursive=TRUE,showWarnings=FALSE)
  cat("Knitting Step1 with",if(step1_smoke)2 else 20,"nested-CV repeats. This may take several minutes.\n")
  rmarkdown::render("Step1_Initial_Cleaning_and_LASSO.Rmd",
    output_file=step1_html,output_dir=step1_html_dir,params=step1_render_params,
    envir=new.env(parent=globalenv()),quiet=TRUE)
  cat("Saved",file.path(step1_html_dir,step1_html),"\n")
  if(step1_smoke)cat("Smoke check only; use the default run for the reported selection-stability results.\n")
}
