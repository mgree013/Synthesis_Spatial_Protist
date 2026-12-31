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

figures_dir <- file.path(project_root, "..", "Figs")
tables_dir <- file.path(project_root, "..", "Tables")
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
figures_dir <- normalizePath(figures_dir, winslash = "/", mustWork = TRUE)
tables_dir <- normalizePath(tables_dir, winslash = "/", mustWork = TRUE)

save_figure <- function(name, plot, width = 8.5, height = 11) {
  pdf_path <- file.path(figures_dir, paste0(name, ".pdf"))
  png_path <- file.path(figures_dir, paste0(name, ".png"))
  ggplot2::ggsave(pdf_path, plot, width = width, height = height, units = "in")
  ggplot2::ggsave(png_path, plot, width = width, height = height, units = "in", dpi = 300)
  cat("Saved figure:", pdf_path, "and", png_path, "\n")
}

save_base_figure <- function(name, draw, width = 8.5, height = 11) {
  pdf_path <- file.path(figures_dir, paste0(name, ".pdf"))
  png_path <- file.path(figures_dir, paste0(name, ".png"))
  grDevices::pdf(pdf_path, width = width, height = height)
  tryCatch(draw(), finally = grDevices::dev.off())
  grDevices::png(png_path, width = width, height = height, units = "in", res = 300)
  tryCatch(draw(), finally = grDevices::dev.off())
  cat("Saved figure:", pdf_path, "and", png_path, "\n")
}

save_table <- function(name, table) {
  table <- as.data.frame(table, check.names = FALSE)
  model_names <- rownames(table)
  if (nrow(table) > 0 && !is.null(model_names) &&
      !identical(model_names, as.character(seq_len(nrow(table))))) {
    table <- data.frame(model = model_names, table, check.names = FALSE)
  }
  table_path <- file.path(tables_dir, paste0(name, ".csv"))
  utils::write.csv(table, table_path, row.names = FALSE)
  cat("Saved table:", table_path, "\n")
}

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

if (exists("table2_manuscript", inherits = TRUE)) {
  save_table("Table2", table2_manuscript)
}

cat("MANUSCRIPT_PIPELINE_COMPLETE\n")
