# Shared helpers for the TaDa-seq Reagent Toolbox Quarto website.
# Source spreadsheets in supplementary-data/ are read without modification.

required_packages <- c("readxl", "reactable", "htmltools")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Install the missing R packages before rendering: ",
    paste(missing_packages, collapse = ", ")
  )
}

# Source spreadsheets on disk (at repository root) and download URLs in _site/.
repo_root <- ".."
data_dir <- file.path(repo_root, "supplementary-data")
sequence_dir <- file.path(repo_root, "sequence_maps")
plasmid_file <- file.path(data_dir, "plasmids.xlsx")
transgenic_file <- file.path(data_dir, "transgenics.xlsx")
plasmid_href <- "supplementary-data/plasmids.xlsx"
transgenic_href <- "supplementary-data/transgenics.xlsx"

read_catalogue <- function(path) {
  data <- as.data.frame(
    readxl::read_excel(
      path,
      col_types = "text",
      trim_ws = FALSE,
      .name_repair = "minimal"
    ),
    stringsAsFactors = FALSE
  )
  names(data) <- trimws(names(data))
  source_rows <- seq_len(nrow(data)) + 1L
  keep <- rowSums(!is.na(data)) > 0
  data <- data[keep, , drop = FALSE]
  for (col in names(data)) {
    vals <- trimws(data[[col]])
    vals[!nzchar(vals)] <- NA_character_
    data[[col]] <- vals
  }
  attr(data, "source_rows") <- source_rows[keep]
  data
}

# Display normalisers for consistent filtering across both tables.
normalise_species <- function(x) {
  map <- c(
    "M. musculus (mouse)" = "Mus musculus (mouse)",
    "Mus musculus" = "Mus musculus (mouse)",
    "D. melanogaster (fly)" = "Drosophila melanogaster (fly)",
    "Drosophila melanogaster" = "Drosophila melanogaster (fly)",
    "C. elegans (nematode)" = "Caenorhabditis elegans (nematode)",
    "C. elegans" = "Caenorhabditis elegans (nematode)"
  )
  ifelse(!is.na(x) & x %in% names(map), unname(map[x]), x)
}

normalise_expression_control <- function(x) {
  out <- x
  out <- gsub("\\bConstitutitve\\b", "Constitutive", out)
  out <- gsub("GAL4-UAS", "GAL4\u2013UAS", out, fixed = TRUE)
  out <- gsub("LexA-LexAop", "LexA\u2013LexAop", out, fixed = TRUE)
  out <- gsub("QF2-QUAS", "QF2\u2013QUAS", out, fixed = TRUE)
  out <- gsub("Cre-Lox", "Cre\u2013Lox", out, fixed = TRUE)
  out
}

normalise_delivery_method <- function(x) {
  map <- c(
    "C.elegans single copy insertion" = "C. elegans single-copy insertion",
    "Lentivirus" = "Lentiviral transduction",
    "AAV" = "AAV transduction"
  )
  ifelse(!is.na(x) & x %in% names(map), unname(map[x]), x)
}

normalise_insertion_site <- function(x) {
  map <- c(
    "AttP2 (III)" = "attP2 (III)",
    "Single copy insertion" = "Single-copy insertion",
    "Targeting in the Rosa26 locus" = "Rosa26 locus targeting"
  )
  ifelse(!is.na(x) & x %in% names(map), unname(map[x]), x)
}

bi_icon <- function(name, class = NULL) {
  htmltools::tags$i(
    class = trimws(paste("bi", paste0("bi-", name), class)),
    `aria-hidden` = "true"
  )
}

url_path <- function(path) {
  paste(
    vapply(
      strsplit(path, "/", fixed = TRUE)[[1]],
      utils::URLencode,
      character(1),
      reserved = TRUE
    ),
    collapse = "/"
  )
}

download_link <- function(path, ..., class = NULL, title = NULL, aria_label = NULL) {
  htmltools::tags$a(
    href = url_path(path),
    download = "",
    class = class,
    title = title,
    `aria-label` = aria_label,
    ...
  )
}

row_anchor <- function(name) {
  paste0("plasmid-", gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(trimws(name)))))
}

display_value <- function(value) {
  if (is.na(value) || !nzchar(value)) "\u2014" else value
}

load_sequence_files <- function(dir = sequence_dir) {
  paths <- list.files(dir, pattern = "\\.(dna|gb|xdna)$", full.names = TRUE)
  paths <- paths[order(tolower(basename(paths)))]
  df <- data.frame(
    filename = basename(paths),
    path = file.path("sequence_maps", basename(paths)),
    stringsAsFactors = FALSE
  )
  df$stem <- tools::file_path_sans_ext(df$filename)
  if (anyDuplicated(df$stem)) {
    stop("More than one file has the same sequence stem; review the file mapping.")
  }
  df
}

sequence_files <- load_sequence_files()

match_sequences <- function(names, scope = NULL) {
  results <- lapply(names, function(name) {
    name <- if (is.na(name)) "" else trimws(name)
    result <- list(has_map = FALSE, file = "", path = "")
    if (!nzchar(name)) return(result)

    exact <- match(name, sequence_files$stem)
    if (!is.na(exact)) {
      result$has_map <- TRUE
      result$file <- sequence_files$filename[exact]
      result$path <- sequence_files$path[exact]
    }
    result
  })
  do.call(rbind, lapply(results, as.data.frame, stringsAsFactors = FALSE))
}

resolve_plasmid_target <- function(insert_name, plasmid_names) {
  if (is.na(insert_name) || !nzchar(insert_name)) return(NA_character_)
  clean <- trimws(insert_name)
  if (clean %in% plasmid_names) clean else NA_character_
}

plasmid_name_cell <- function(value, match) {
  content <- if (isTRUE(match$has_map) && nzchar(match$path)) {
    tip <- paste("Download sequence map:", match$file)
    download_link(
      match$path,
      htmltools::tags$span(value),
      bi_icon("download", class = "inline-dl-glyph"),
      class = "plasmid-download-link",
      title = tip,
      aria_label = tip
    )
  } else {
    htmltools::tags$span(class = "plasmid-primary-name", value)
  }
  htmltools::tags$span(
    id = row_anchor(value),
    tabindex = -1,
    content
  )
}

insert_name_cell <- function(value, match, plasmid_names) {
  if (is.na(value) || !nzchar(value)) return("\u2014")
  target <- resolve_plasmid_target(value, plasmid_names)
  name_el <- if (!is.na(target)) {
    tip <- if (target != value) paste("View plasmid entry:", target) else "View in Plasmids (Table S1)"
    htmltools::tags$a(
      href = paste0("plasmids.html#", row_anchor(target)),
      class = "insert-primary-link",
      title = tip,
      value
    )
  } else {
    htmltools::tags$span(class = "insert-primary-name", value)
  }
  dl_el <- if (isTRUE(match$has_map) && nzchar(match$path)) {
    tip <- paste("Download donor sequence map:", match$file)
    download_link(
      match$path,
      bi_icon("download"),
      class = "inline-dl-icon",
      title = tip,
      aria_label = tip
    )
  } else {
    NULL
  }
  htmltools::tags$span(
    class = "name-with-download",
    name_el,
    dl_el
  )
}

reference_cell <- function(value) {
  if (is.na(value) || !nzchar(value)) return("\u2014")
  value <- gsub("\\bbiorXiv\\b", "bioRxiv", value)
  pattern <- paste0(
    "https?://[^[:space:]<>)]+",
    "|\\bPMID[[:space:]]*:?[[:space:]]*[0-9]+",
    "|\\bbioRxiv[[:space:]]*:?[[:space:]]*[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}\\.[0-9]+"
  )
  starts <- gregexpr(pattern, value, perl = TRUE, ignore.case = TRUE)[[1]]
  if (starts[1] < 0) return(value)
  sizes <- attr(starts, "match.length")
  parts <- list()
  pos <- 1L
  for (i in seq_along(starts)) {
    if (starts[i] > pos) {
      parts <- append(parts, list(substr(value, pos, starts[i] - 1L)))
    }
    label <- substr(value, starts[i], starts[i] + sizes[i] - 1L)
    if (grepl("^http", label, ignore.case = TRUE)) {
      target <- label
    } else if (grepl("^PMID", label, ignore.case = TRUE)) {
      target <- paste0("https://pubmed.ncbi.nlm.nih.gov/", gsub("[^0-9]", "", label), "/")
    } else {
      biorxiv_id <- sub("^bioRxiv[[:space:]]*:?[[:space:]]*", "", label, ignore.case = TRUE)
      target <- paste0("https://doi.org/10.1101/", biorxiv_id)
    }
    parts <- append(
      parts,
      list(htmltools::tags$a(
        href = target,
        target = "_blank",
        rel = "noopener noreferrer",
        label
      ))
    )
    pos <- starts[i] + sizes[i]
  }
  if (pos <= nchar(value)) {
    parts <- append(parts, list(substr(value, pos, nchar(value))))
  }
  do.call(htmltools::tagList, parts)
}

availability_cell <- function(value) {
  if (is.na(value) || !nzchar(value)) return("\u2014")
  pattern <- paste0(
    "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}",
    "|\\bAddgene[[:space:]]*#?:?[[:space:]]*[0-9]+",
    "|\\bVDRC[[:space:]]*#?:?[[:space:]]*[0-9]+"
  )
  starts <- gregexpr(pattern, value, perl = TRUE, ignore.case = TRUE)[[1]]
  if (starts[1] < 0) return(value)
  sizes <- attr(starts, "match.length")
  parts <- list()
  pos <- 1L
  for (i in seq_along(starts)) {
    if (starts[i] > pos) {
      parts <- append(parts, list(substr(value, pos, starts[i] - 1L)))
    }
    label <- substr(value, starts[i], starts[i] + sizes[i] - 1L)
    if (grepl("@", label, fixed = TRUE)) {
      parts <- append(parts, list(htmltools::tags$a(href = paste0("mailto:", label), label)))
    } else if (grepl("^Addgene", label, ignore.case = TRUE)) {
      addgene_id <- gsub("[^0-9]", "", label)
      parts <- append(
        parts,
        list(htmltools::tags$a(
          href = paste0("https://www.addgene.org/", addgene_id, "/"),
          target = "_blank",
          rel = "noopener noreferrer",
          label
        ))
      )
    } else {
      vdrc_id <- gsub("[^0-9]", "", label)
      parts <- append(
        parts,
        list(htmltools::tags$a(
          href = paste0("https://shop.vbc.ac.at/vdrc_store/catalogsearch/result/?q=", vdrc_id),
          target = "_blank",
          rel = "noopener noreferrer",
          label
        ))
      )
    }
    pos <- starts[i] + sizes[i]
  }
  if (pos <= nchar(value)) {
    parts <- append(parts, list(substr(value, pos, nchar(value))))
  }
  do.call(htmltools::tagList, parts)
}

select_filter_input <- function(table_id) {
  function(values, name) {
    opts <- sort(unique(values[!is.na(values) & nzchar(values)]))
    htmltools::tags$select(
      class = "catalogue-select-filter",
      `aria-label` = paste("Filter", name),
      onchange = sprintf(
        "Reactable.setFilter('%s', '%s', event.target.value || undefined)",
        table_id, name
      ),
      htmltools::tags$option(value = "", "All"),
      lapply(opts, function(opt) htmltools::tags$option(value = opt, opt))
    )
  }
}

exact_filter_method <- reactable::JS(
  "function(rows, columnId, filterValue) {
    if (!filterValue) return rows;
    return rows.filter(function(row) {
      return row.values[columnId] === filterValue;
    });
  }"
)

catalogue_theme <- reactable::reactableTheme(
  color = "var(--catalogue-ink)",
  backgroundColor = "var(--catalogue-surface)",
  borderColor = "var(--catalogue-line)",
  stripedColor = "var(--catalogue-alternate)",
  highlightColor = "var(--catalogue-target-bg)",
  headerStyle = list(
    background = "var(--catalogue-heading-bg)",
    color = "var(--catalogue-ink)"
  ),
  inputStyle = list(
    background = "var(--catalogue-surface)",
    color = "var(--catalogue-ink)",
    borderColor = "var(--catalogue-field-border)"
  ),
  style = list(fontFamily = "inherit", fontSize = "0.85rem")
)
