# Reproduce the synthesis manuscript figures and tables.
# Run with: Rscript run_all.R

project_root <- getwd()
ofile <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (!is.null(ofile) && nzchar(ofile)) {
  project_root <- dirname(normalizePath(ofile, winslash = "/", mustWork = TRUE))
} else {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- args[grepl("^--file=", args)]
  if (length(file_arg) == 1) {
    script_path <- sub("^--file=", "", file_arg)
    if (file.exists(script_path)) {
      project_root <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
    }
  }
  if (!file.exists(file.path(project_root, "s0_load_data.R")) &&
      interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
    active_file <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(active_file) && file.exists(active_file)) {
      project_root <- dirname(normalizePath(active_file, winslash = "/", mustWork = TRUE))
    }
  }
}
setwd(project_root)

source_file <- function(file_name) {
  script_file <- normalizePath(file.path(project_root, file_name), winslash = "/", mustWork = TRUE)
  cat("Sourcing", basename(script_file), "\n")
  sys.source(script_file, envir = globalenv())
}

# 1. Shared data objects
source_file("s0_load_data.R")

# 2. Figure 1
source_file("s1_plot_struct_syn.R")

# 3. Occupancy: local and regional
source_file("s2_occupancy_analysis.R")

# 4. Time to extinction
source_file("s3_tim2ext.analysis.R")

# 5. Extinction and colonization
source_file("s4_ext_col_analysis.R")

# 6. Predicted occupancy; uses occupancy objects from s2
source_file("s5_predicted_occupancy.R")

# 7. Trophic analysis; uses loc.all from s3
source_file("s6_trophic_anaysis.R")

cat("MANUSCRIPT_PIPELINE_COMPLETE\n")
