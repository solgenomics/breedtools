#' Read a Field Book export for upload to Breedbase
#'
#' Reads the data exported by the Field Book Android app (a `.csv` file, the
#' exported `.zip`, or a folder) and returns its observations, one row per
#' value, ready for [save_breedbase_phenotypes()], with the photos linked to
#' their plots and traits, ready for [save_breedbase_images()]:
#'
#' ```
#' fb <- read_fieldbook("AYT_2026_Ibadan_export.zip")
#' save_breedbase_phenotypes(fb, con, dry_run = TRUE)
#' save_breedbase_images(fb, con, trials = "AYT_2026_Ibadan", dry_run = TRUE)
#' ```
#'
#' @section Export formats:
#' Field Book exports in two formats; both are read.
#' \describe{
#'   \item{Database (recommended)}{One row per observation with its
#'     `trait`, `value`, `timestamp`, `person` and repeat `number`. Repeated
#'     measurements are kept, told apart by their timestamps.}
#'   \item{Table}{One row per plot and one column per trait. Holds one value
#'     per plot and trait, so repeated measurements are lost; it has no
#'     timestamps.}
#' }
#' When a zip or folder holds both, the database file is read. Choose "all
#' imported columns" or the unique identifier when exporting; the plot
#' column is `plot_name` (as made by [phenotype_template()]) or, when the
#' export has only one identifier column, that column.
#'
#' In a table export the trait columns are every column except the plot and
#' the design columns of [phenotype_template()] (`trial_name`, `accession`,
#' `plot_number`, `block`, `rep`, `row`, `col`, `is_check`). If the field
#' file had other columns, give the traits with `traits`. Table columns
#' carry Field Book's trait alias; keep it equal to the Breedbase name.
#'
#' @section Values:
#' Empty cells and Field Book's `NA` (not available) are left out, so
#' nothing is sent for them. Timestamps such as `2026-08-05
#' 11:52:45.379-05:00` are given as `2026-08-05 11:52:45`, the local time
#' of the measurement. Categorical traits are exported with their label by
#' default; [save_breedbase_phenotypes()] sends the value Breedbase expects
#' (e.g. `"1"` for the category `1=low`).
#'
#' @section Photos:
#' Values of photo traits are file names. They are taken out of the
#' observations and linked to the plot and trait of their row, as are photos
#' attached to other observations (database export, `attached_photo`). The
#' files are found by name in the zip or folder read (export with "bundle
#' media data") or in `photo_dir`, e.g. the `plot_data` folder copied from
#' the device. Because the export names the plot and trait of each photo,
#' nothing has to be read from the file names. Audio and video values are
#' left out.
#'
#' @param file A Field Book export: `.csv` file(s), a `.zip` file or a
#'   folder holding them.
#' @param plot Name of the plot column. By default `plot_name` or, when
#'   there is only one identifier column, that column.
#' @param traits Optional trait names to keep (all by default). For a table
#'   export, these are the trait columns.
#' @param photo_dir Optional folder(s) where the photo files are, searched
#'   with their subfolders, in addition to the zip or folder of `file`.
#'
#' @return A tibble of class `fieldbook_data` with one row per value:
#'   `plot_name`, `trait`, `value`, `timestamp`, `person` and `number`
#'   (`NA` when the export does not have them). `attr(x, "photos")` is a
#'   tibble of the photos found (`file`, `plot_name`, `trait`,
#'   `timestamp`), `attr(x, "missing_photos")` the photo names of the
#'   export whose files were not found, and `attr(x, "format")` the export
#'   format (`"database"` or `"table"`).
#' @seealso [save_breedbase_phenotypes()], [save_breedbase_images()],
#'   [phenotype_template()] and [breedbase_trait_template()] for the files
#'   imported into Field Book.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c(
#'   "plot_name,trait,value,timestamp,person,location,number,attached_photo",
#'   "AYT_1,fresh root yield,25.4,2026-08-05 11:52:45.379-05:00,jdoe,,1,",
#'   "AYT_1,fresh root yield,26.1,2026-08-06 09:10:00.000-05:00,jdoe,,2,",
#'   "AYT_2,fresh root yield,NA,2026-08-05 11:53:00.000-05:00,jdoe,,1,"
#' ), f)
#' fb <- read_fieldbook(f)
#' fb
#' save_breedbase_phenotypes(fb, dry_run = TRUE)
#' @export
read_fieldbook <- function(file, plot = NULL, traits = NULL, photo_dir = NULL) {
  if (!is.character(file) || !length(file) || anyNA(file)) stop("Give the Field Book export in `file`.", call. = FALSE)
  absent <- file[!file.exists(file)]
  if (length(absent)) stop("Not found: ", paste(absent, collapse = ", "), call. = FALSE)
  if (!is.null(photo_dir) && !all(dir.exists(photo_dir))) {
    stop("`photo_dir` must be existing folder(s).", call. = FALSE)
  }
  # Every file of the export: zips are unpacked (kept for the session, so
  # the photos can be uploaded afterwards), folders listed.
  files <- unlist(lapply(file, function(p) {
    if (dir.exists(p)) return(list.files(p, recursive = TRUE, full.names = TRUE))
    if (grepl("\\.zip$", p, ignore.case = TRUE)) {
      dest <- tempfile("breedtools_fieldbook_")
      utils::unzip(p, exdir = dest)
      return(list.files(dest, recursive = TRUE, full.names = TRUE))
    }
    p
  }))
  files <- files[!startsWith(basename(files), ".") & !grepl("(^|/)__MACOSX/", files)]
  csv <- files[grepl("\\.csv$", files, ignore.case = TRUE)]
  if (!length(csv)) stop("No .csv file in the Field Book export.", call. = FALSE)
  tables <- lapply(csv, function(f) {
    utils::read.csv(f, check.names = FALSE, colClasses = "character", na.strings = c("", "NA"),
                    fileEncoding = "UTF-8", strip.white = TRUE)
  })
  is_db <- vapply(tables, function(t) all(c("trait", "value") %in% names(t)), logical(1))
  # Both formats of the same data: read the database files only.
  if (any(is_db)) {
    tables <- tables[is_db]
    csv <- csv[is_db]
  }
  format <- if (any(is_db)) "database" else "table"
  parts <- lapply(tables, bb_fieldbook_long, format = format, plot = plot)
  long <- dplyr::bind_rows(lapply(parts, `[[`, "values"))
  attached <- dplyr::bind_rows(lapply(parts, `[[`, "attached"))
  # Photo and other media values become photos; they are not phenotypes.
  photo_rx <- "\\.(jpe?g|png|gif)$"
  media_rx <- "\\.(mp4|3gp|webm|mkv|mov|m4a|aac|amr|wav|mp3|ogg|opus)$"
  is_photo <- grepl(photo_rx, long$value, ignore.case = TRUE)
  is_media <- grepl(media_rx, long$value, ignore.case = TRUE)
  photo_rows <- rbind(long[is_photo, c("plot_name", "trait", "value", "timestamp"), drop = FALSE],
                      attached[grepl(photo_rx, attached$value, ignore.case = TRUE), , drop = FALSE])
  if (any(is_media)) {
    bt_say("  [NOTE] ", sum(is_media), " audio or video values are left out (",
           paste0("'", unique(long$trait[is_media]), "'", collapse = ", "), ")\n", sep = "")
  }
  long <- long[!is_photo & !is_media, , drop = FALSE]
  # `traits` chooses the phenotypes; photos are kept.
  if (!is.null(traits)) {
    unknown <- setdiff(traits, c(long$trait, photo_rows$trait))
    if (length(unknown)) bt_say("  [NOTE] no values in the export for: ", paste0("'", unknown, "'", collapse = ", "), "\n", sep = "")
    long <- long[long$trait %in% traits, , drop = FALSE]
  }

  # Find the photo files by name in the export and in photo_dir.
  search <- c(files, unlist(lapply(photo_dir, list.files, recursive = TRUE, full.names = TRUE)))
  search <- search[grepl(photo_rx, search, ignore.case = TRUE)]
  where <- search[match(basename(photo_rows$value), basename(search))]
  if (anyNA(where)) {
    # Some versions give the name without its extension.
    stems <- sub("\\.[^.]*$", "", basename(search))
    where[is.na(where)] <- search[match(sub("\\.[^.]*$", "", basename(photo_rows$value[is.na(where)])), stems)]
  }
  photos <- tibble::tibble(file = where, plot_name = photo_rows$plot_name, trait = photo_rows$trait,
                           timestamp = photo_rows$timestamp)
  missing <- unique(photo_rows$value[is.na(where)])
  photos <- photos[!is.na(photos$file), , drop = FALSE]
  photos <- photos[!duplicated(paste(photos$file, photos$plot_name, sep = "\r")), , drop = FALSE]

  rownames(long) <- NULL
  out <- tibble::as_tibble(long)
  attr(out, "photos") <- photos
  attr(out, "missing_photos") <- missing
  attr(out, "format") <- format
  class(out) <- c("fieldbook_data", class(out))
  bt_say("Field Book ", format, " export: ", nrow(out), " values of ", length(unique(out$trait)), " trait",
         if (length(unique(out$trait)) != 1) "s", " on ", length(unique(out$plot_name)), " plots",
         if (nrow(photos)) paste0("; ", nrow(photos), " photos"), "\n", sep = "")
  if (length(missing)) {
    bt_say("  [NOTE] ", length(missing), " photo file", if (length(missing) > 1) "s were" else " was",
           " not found (export with \"bundle media data\" or give `photo_dir`), e.g. ", missing[1], "\n", sep = "")
  }
  out
}

# One export file as long values (plot_name, trait, value, timestamp,
# person, number) and, for database exports, the photos attached to
# observations (plot_name, trait, value = file name, timestamp).
bb_fieldbook_long <- function(tab, format, plot) {
  ids <- if (format == "database") names(tab)[seq_len(match("trait", names(tab)) - 1L)] else names(tab)
  if (is.null(plot)) {
    plot <- if ("plot_name" %in% ids) "plot_name" else if (format == "database" && length(ids) == 1L) ids else NULL
    if (is.null(plot)) {
      stop("Which column has the plot names? Give it with `plot = \"...\"`. Columns are: ",
           paste(names(tab), collapse = ", "), ".", call. = FALSE)
    }
  } else if (!plot %in% names(tab)) {
    stop("Column '", plot, "' not found in the Field Book export. Columns are: ",
         paste(names(tab), collapse = ", "), ".", call. = FALSE)
  }
  col <- function(name) if (name %in% names(tab)) as.character(tab[[name]]) else rep(NA_character_, nrow(tab))
  none <- data.frame(plot_name = character(), trait = character(), value = character(), timestamp = character(),
                     stringsAsFactors = FALSE)
  if (format == "database") {
    ts <- bb_fieldbook_time(col("timestamp"))
    values <- data.frame(plot_name = col(plot), trait = col("trait"), value = col("value"), timestamp = ts,
                         person = col("person"), number = col("number"), stringsAsFactors = FALSE)
    attached <- data.frame(plot_name = col(plot), trait = col("trait"), value = col("attached_photo"),
                           timestamp = ts, stringsAsFactors = FALSE)
    attached <- attached[!is.na(attached$value), , drop = FALSE]
  } else {
    design_cols <- c("trial_name", "accession", "plot_number", "block", "rep", "row", "col", "is_check")
    trait_cols <- setdiff(names(tab), c(plot, design_cols))
    if (!length(trait_cols)) stop("No trait columns in the Field Book table export.", call. = FALSE)
    values <- dplyr::bind_rows(lapply(trait_cols, function(t) {
      data.frame(plot_name = col(plot), trait = t, value = col(t), timestamp = NA_character_,
                 person = NA_character_, number = NA_character_, stringsAsFactors = FALSE)
    }))
    attached <- none
  }
  values$plot_name <- trimws(values$plot_name)
  values$trait <- trimws(values$trait)
  values <- values[!is.na(values$plot_name) & nzchar(values$plot_name) &
                     !is.na(values$value) & nzchar(trimws(values$value)) & trimws(values$value) != "NA", , drop = FALSE]
  list(values = values, attached = attached)
}

# Field Book timestamps ("2026-08-05 11:52:45.379-05:00") as Breedbase
# takes them ("2026-08-05 11:52:45"); other text is kept.
bb_fieldbook_time <- function(x) {
  x <- trimws(as.character(x))
  norm <- sub("(\\.[0-9]+)?\\s*(Z|[+-][0-9]{2}:?[0-9]{2})?$", "", sub("T", " ", x, fixed = TRUE))
  ok <- !is.na(norm) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$", norm)
  x[ok] <- norm[ok]
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

#' @export
print.fieldbook_data <- function(x, ...) {
  photos <- attr(x, "photos")
  cat("Field Book ", attr(x, "format") %||% "", " export: ", nrow(x), " values of ",
      length(unique(x$trait)), if (length(unique(x$trait)) == 1) " trait" else " traits", " on ",
      length(unique(x$plot_name)), " plots; ",
      NROW(photos), " photos", if (length(attr(x, "missing_photos"))) paste0(" (", length(attr(x, "missing_photos")),
                                                                            " not found)"), "\n", sep = "")
  y <- x
  class(y) <- setdiff(class(y), "fieldbook_data")
  print(y, ...)
  invisible(x)
}
