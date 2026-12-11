# Post-render hook for the TaDa-seq Reagent Toolbox Quarto website:
# 1. Create docs/.nojekyll so GitHub Pages serves static files without Jekyll.
# 2. Build docs/supplementary-data/sequence_maps.zip directly from sequence_maps/.

if (!dir.exists("docs")) {
  stop("Expected rendered output directory 'docs/' does not exist.")
}

file.create(file.path("docs", ".nojekyll"))

seq_files <- list.files(
  "sequence_maps",
  pattern = "\\.(dna|gb|xdna)$",
  full.names = TRUE
)
seq_files <- seq_files[order(tolower(basename(seq_files)))]
if (!length(seq_files)) {
  stop("No sequence files found in 'sequence_maps/' to archive.")
}

out_dir <- file.path("docs", "supplementary-data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
zip_path <- file.path(out_dir, "sequence_maps.zip")
if (file.exists(zip_path)) {
  unlink(zip_path)
}

status <- utils::zip(zipfile = zip_path, files = seq_files, flags = "-qX")
if (!identical(status, 0L) || !file.exists(zip_path)) {
  stop("Failed to build sequence archive at ", zip_path)
}
cat(sprintf("Created %s (%d sequence files)\n", zip_path, length(seq_files)))
