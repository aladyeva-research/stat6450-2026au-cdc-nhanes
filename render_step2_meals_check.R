# Rscript render_step2_meals_check.R
script_arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
meal_root <- if(length(script_arg))dirname(normalizePath(sub("^--file=","",script_arg[1]),winslash="/")) else normalizePath(getwd(),winslash="/")
setwd(meal_root)
meal_library <- file.path(meal_root,".r-library")
dir.create(meal_library,showWarnings=FALSE)
.libPaths(c(meal_library,.libPaths()))
required <- c("foreign","survey","jsonlite","knitr","rmarkdown")
missing_packages <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing_packages))install.packages(missing_packages,lib=meal_library,repos="https://cloud.r-project.org")
stopifnot(all(vapply(required,requireNamespace,logical(1),quietly=TRUE)))
if(!rmarkdown::pandoc_available()) {
  rstudio_tools <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
  if(dir.exists(rstudio_tools))Sys.setenv(RSTUDIO_PANDOC=rstudio_tools)
}
stopifnot(rmarkdown::pandoc_available())
options(nhanes.project_dir=meal_root)
rmarkdown::render("Step2_Meals_Coding_Check.Rmd",quiet=TRUE,envir=new.env(parent=globalenv()))
cat("Saved Step2_Meals_Coding_Check.html and results/step2_meals_fix/.\n")
