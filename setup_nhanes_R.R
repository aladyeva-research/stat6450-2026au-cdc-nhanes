# Run from the extracted folder containing the Rmd, data/, and inputs/.
task_root <- normalizePath(getwd(),winslash="/",mustWork=TRUE)
if(!file.exists(file.path(task_root,"Step1_Initial_Cleaning_and_LASSO.Rmd"))) stop("Set the working directory to the extracted repository folder first.")
task_lib <- file.path(task_root,".r-library")
dir.create(task_lib,recursive=TRUE,showWarnings=FALSE)
.libPaths(c(task_lib,.libPaths()))
task_pkgs <- c("foreign","glmnet","jsonlite","knitr","rmarkdown")
task_missing <- task_pkgs[!vapply(task_pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(task_missing)) install.packages(task_missing,lib=task_lib,repos="https://cloud.r-project.org",type=if(.Platform$OS.type=="windows")"binary" else "source")
stopifnot(all(vapply(task_pkgs,requireNamespace,logical(1),quietly=TRUE)))
if(!rmarkdown::pandoc_available() && .Platform$OS.type=="windows") {
  task_pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
  if(file.exists(file.path(task_pandoc,"pandoc.exe"))) Sys.setenv(RSTUDIO_PANDOC=task_pandoc)
}
if(!rmarkdown::pandoc_available()) stop("Install RStudio/Pandoc to knit HTML. RStudio includes Pandoc.")
cat("Setup complete. Open Step1_Initial_Cleaning_and_LASSO.Rmd and click Knit.\n")
