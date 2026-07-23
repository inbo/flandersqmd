#' Generate child QMD files from a template
#'
#' This function generates one or more Quarto (`.qmd`) files from a
#' template, filling in variables supplied via `...`. Each output file is
#' written to a specified directory and given either a random unique name or,
#' if `freeze` is specified, a name derived from the provided variable.
#'
#' @param ... Named vectors or list of variables of equal length, passed to
#'   `knitr::knit_expand`. Each position across vectors represents
#'   one document to generate.
#' @param template Path to a Quarto template (`.qmd`) file to expand.
#' @param child_dir Directory where the generated files should be written.
#'   The directory is created if it does not exist.
#' @param freeze Optional string giving the name of a variable in `...`
#'   whose values will be used for deterministic file names.
#'   If provided, filenames will be of the form `"<value>.qmd"`,
#'   and files will only be regenerated if the template is newer.
#' @param template_deps Optional character vector of file paths that are
#'   explicit dependencies of the template (e.g. R scripts, data files).
#' @param delim Character vector of length 2 giving the opening and closing
#'   delimiters used for template variables. Passed to `knitr::knit_expand`.
#'   Defaults to `c("{{", "}}")`, which is convenient for Quarto templates and
#'   avoids conflicts with LaTeX or Pandoc syntax.
#' @param quiet Logical; if `TRUE`, suppresses messages.
#'
#' @details
#' - Random names (default) are generated using 8-digit hexadecimal strings.
#' - When `freeze` is used, existing files are not regenerated unless the
#'  `template` or `template_deps` have been modified since their last creation.
#'  This enables incremental regeneration for long or expensive builds.
#'  The dependency timestamp is checked against each corresponding file; if the
#'  file exists and is newer, it will be skipped.
#'
#' @return Invisibly returns a character vector with the paths of the generated
#'   QMD files. Files are written to disk (unless all were skipped).
#'
#' @seealso [autoqmd_prepare()], [knitr::knit_expand()]
#'
#' @export
#'
#' @importFrom knitr knit_expand
#' @importFrom assertthat is.string is.flag
#' @importFrom yaml as.yaml verbatim_logical
#'
#' @examples
#' \dontrun{
#' my_species <- paste("Iris", levels(iris$Species))
#'
#' # Create child document for each species
#' autoqmd_generate_children(
#'   species = my_species,
#'   label = gsub("\\s", ".", tolower(my_species)),
#'   template = "_species_template.qmd",
#'   child_dir = "child_qmd"
#' )
#'
#' # Use freeze to keep child files with label names
#' autoqmd_generate_children(
#'   species = my_species,
#'   label = gsub("\\s", ".", tolower(my_species)),
#'   template = "_species_template.qmd",
#'   child_dir = "child_qmd",
#'   template_deps = c("R/load_species_data.R", "data/species_lookup.csv"),
#'   freeze = "label"
#' )
#' }
autoqmd_generate_children <- function(
  ...,
  template,
  child_dir,
  freeze = NULL,
  template_deps = NULL,
  delim = c("{{", "}}"),
  quiet = FALSE
) {
  # Capture input arguments
  dots <- list(...)

  # Validation
  stopifnot("You must provide at least one named argument via ..." =
              length(dots) != 0)
  lens <- vapply(dots, length, integer(1))
  stopifnot("You must provide at least one named argument via ..." =
              length(dots) != 0)
  stopifnot("All arguments in ... must have the same length." =
              length(unique(lens)) == 1)
  n <- lens[1]

  stopifnot("`template` must be a path to a Quarto template." =
              assertthat::is.string(template))
  stopifnot("`template` must be a path to a Quarto template." =
              file.exists(template))
  stopifnot("`template_deps` must be a path to dependency files." =
              is.null(template_deps) |
              all(sapply(template_deps, assertthat::is.string)))
  stopifnot("`template_deps` must be a path to dependency files." =
              is.null(template_deps) |
              all(sapply(template_deps, file.exists)))
  stopifnot("`delim` must be a character vector of length 2." =
              is.character(delim) && length(delim) == 2)
  stopifnot("`quiet` must be a scalar logical vector." =
              assertthat::is.flag(quiet))

  # Create directory if needed
  dir.create(child_dir, recursive = TRUE, showWarnings = FALSE)

  # Determine filenames
  if (!is.null(freeze)) {
    stopifnot("`freeze` must be a scalar character vector." =
                assertthat::is.string(freeze))
    stopifnot("`freeze` must match one of the named arguments in ..." =
                freeze %in% names(dots))

    # Sanitize freeze names (replace spaces etc.)
    base_names <- gsub("[^a-zA-Z0-9_.-]", "_", as.character(dots[[freeze]]))
    random_names <- paste0(tolower(base_names), ".qmd")
  } else {
    random_names <- paste0(
      "_qmd_", sprintf("%08x", sample.int(16^7, n, replace = TRUE)), ".qmd"
    )
  }

  out_files <- file.path(child_dir, random_names)
  template_mtime <- format(file.info(template)$mtime, "%Y-%m-%d %H:%M:%S")

  # Create child file metadata
  # Normalize paths
  deps <- normalizePath(
    c(template, template_deps),
    winslash = "/",
    mustWork = TRUE
  )

  # Remove duplicates (template may also appear in template_deps)
  deps <- unique(deps)

  # Metadata object
  dep_info <- lapply(deps, function(x) {
    list(
      path = x,
      mtime = format(file.info(x)$mtime, "%Y-%m-%d %H:%M:%S")
    )
  })

  metadata <- list(
    template = dep_info[[1]],
    dependencies = dep_info[-1],
    freeze = !is.null(freeze)
  )

  # Convert to YAML
  yaml_text <- yaml::as.yaml(
    metadata, handlers = list(logical = yaml::verbatim_logical)
  )

  # HTML comment block
  metadata_header <- c(
    "<!-- autoqmd:",
    trimws(strsplit(yaml_text, "\n", fixed = TRUE)[[1]], which = "right"),
    "-->",
    ""
  )

  readonly_header <- c(
    "<!-- ============================================================= -->",
    "<!-- THIS FILE WAS AUTO-GENERATED BY autoqmd_generate_children().  -->",
    "<!-- DO NOT EDIT THIS FILE. EDIT THE TEMPLATE INSTEAD.             -->",
    "<!-- ============================================================= -->",
    "",
    metadata_header
  )

  # Generate files
  generated <- 0
  skipped <- 0

  for (i in seq_len(n)) {
    args <- lapply(dots, function(x) x[i])
    out_file <- out_files[i]

    # Skip regeneration if freeze is active and file is up to date
    if (!is.null(freeze) && file.exists(out_file)) {
      metadata <- autoqmd_read_metadata(out_file)
      stored_times <- vapply(
        c(list(metadata$template), metadata$dependencies),
        `[[`,
        character(1),
        "mtime"
      )
      stored_paths <- vapply(
        c(list(metadata$template), metadata$dependencies),
        `[[`,
        character(1),
        "path"
      )
      current_times <- format(file.info(stored_paths)$mtime,
                              "%Y-%m-%d %H:%M:%S")
      up_to_date <- identical(stored_times, current_times)

      if (up_to_date) {
        skipped <- skipped + 1
        next
      }
    }

    # Expand template and write to file
    content <- do.call(
      knitr::knit_expand,
      c(list(template, delim = delim), args)
    )
    writeLines(c(readonly_header, content), out_file)
    generated <- generated + 1
  }

  # Message summary
  if (!quiet) {
    msg <- sprintf(
      "Processed %d QMD files (%d generated, %d skipped) in '%s'.",
      n, generated, skipped, child_dir
    )
    message(msg)
  }

  invisible(out_files)
}
