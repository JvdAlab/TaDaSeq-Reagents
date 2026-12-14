# Post-render hook run from site/:
# 1. Create _site/.nojekyll so GitHub Pages serves static files without Jekyll.
# 2. Copy root supplementary-data/*.xlsx and sequence_maps/* into _site/
#    for the GitHub Pages artifact without duplicating them in Git.

out_dir <- "_site"
if (!dir.exists(out_dir)) {
  stop("Expected rendered output directory '_site/' does not exist.")
}

file.create(file.path(out_dir, ".nojekyll"))

copy_group <- function(src_dir, dst_subdir, pattern) {
  files <- list.files(src_dir, pattern = pattern, full.names = TRUE)
  if (!length(files)) {
    stop("No files matching ", pattern, " found in ", src_dir)
  }
  dst_dir <- file.path(out_dir, dst_subdir)
  if (dir.exists(dst_dir)) {
    unlink(dst_dir, recursive = TRUE)
  }
  dir.create(dst_dir, recursive = TRUE, showWarnings = FALSE)
  ok <- file.copy(files, dst_dir, overwrite = TRUE)
  if (!all(ok)) {
    stop("Failed to copy files from ", src_dir, " to ", dst_dir)
  }
  invisible(length(files))
}

n_xlsx <- copy_group("../supplementary-data", "supplementary-data", "\\.xlsx$")
n_seq  <- copy_group("../sequence_maps", "sequence_maps", "\\.(dna|gb|xdna)$")
cat(sprintf("Copied %d spreadsheets and %d sequence maps into %s/\n", n_xlsx, n_seq, out_dir))
