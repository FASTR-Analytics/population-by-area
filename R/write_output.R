# Output writer for the pipeline

write_population_csv <- function(df, iso3, output_dir = "output") {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  out_path <- file.path(output_dir, sprintf("total_population_%s.csv", toupper(iso3)))
  write.csv(df, out_path, row.names = FALSE, na = "")
  out_path
}
