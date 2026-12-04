#' Create a Field Book trait file
#'
#' Makes trait definitions for offline import into the Field Book Android
#' app. Use [phenotype_template()] with no trait columns for the companion
#' field CSV. No connection to Breedbase is needed to create either file.
#'
#' @param traits Character vector of unique trait names. Use names that
#'   Breedbase can resolve when uploading observations later.
#' @param format Field Book format: `"numeric"`, `"categorical"`, `"percent"`,
#'   `"date"`, `"boolean"`, `"text"`, `"photo"`, `"counter"`, `"location"`, or
#'   `"angle"`. A single value is repeated for all traits.
#' @param default_value,minimum,maximum,details Optional defaults, numeric
#'   bounds and descriptions, respectively. Each must have length one or
#'   the number of traits. `NA` becomes an empty cell. Units can be included
#'   in `details`.
#' @param categories For categorical traits, a character vector of
#'   slash-separated choices, or a list of character vectors, one per trait
#'   (e.g. `list(character(), c("low", "medium", "high"))`). A single
#'   value or list element is repeated. Other formats must leave this empty.
#' @param is_visible Logical; show the trait in Field Book's Collect screen.
#'   Length one or the number of traits.
#' @param output_file Optional path to a `.trt` file. Written as UTF-8 CSV
#'   with empty missing cells and no row names.
#'
#' @details
#' The columns follow Field Book's bundled
#' \href{https://github.com/PhenoApps/Field-Book/blob/main/app/src/main/assets/trait/trait_sample.trt}{sample trait file}.
#' Import the resulting `.trt` through Traits > Import/Export in the app.
#' See the \href{https://field-book.readthedocs.io/en/latest/traits.html}{Field Book trait documentation}.
#' These local definitions do not create ontology traits in Breedbase;
#' those must already exist before observations can be saved there.
#'
#' @return A tibble with `trait`, `format`, `defaultValue`, `minimum`,
#'   `maximum`, `details`, `categories`, `isVisible`, and `realPosition`.
#'   The table is also returned when `output_file` is supplied.
#' @seealso [phenotype_template()], [save_breedbase_phenotypes()]
#' @examples
#' traits <- trait_template(
#'   c("fresh root yield", "notes"), format = c("numeric", "text"),
#'   minimum = c(0, NA), details = c("Yield in t/ha", "Field observations")
#' )
#' trait_template("severity", format = "categorical",
#'                categories = list(c("low", "medium", "high")))
#' path <- tempfile(fileext = ".trt")
#' trait_template("fresh root yield", minimum = 0, output_file = path)
#' @export
trait_template <- function(traits, format = "numeric", default_value = "",
                           minimum = NA_real_, maximum = NA_real_, details = "",
                           categories = "", is_visible = TRUE, output_file = NULL) {
  if (!is.character(traits) || !length(traits) || anyNA(traits) ||
      any(!nzchar(trimws(traits))) || anyDuplicated(traits)) {
    stop("`traits` must contain unique, non-empty names without missing values.", call. = FALSE)
  }
  n <- length(traits)
  expand <- function(x, name) {
    if (!length(x) || !length(x) %in% c(1L, n)) {
      stop("`", name, "` must have length one or length(traits).", call. = FALSE)
    }
    rep(x, length.out = n)
  }
  chars <- function(x, name) {
    x <- as.character(expand(x, name))
    x[is.na(x)] <- ""
    x
  }
  format <- chars(format, "format")
  supported <- c("numeric", "categorical", "percent", "date", "boolean",
                 "text", "photo", "counter", "location", "angle")
  if (any(!format %in% supported)) {
    stop("Unsupported Field Book `format`. Choose: ", paste(supported, collapse = ", "), ".", call. = FALSE)
  }
  if (is.list(categories)) {
    categories <- vapply(categories, function(x) {
      if (!is.character(x) || anyNA(x) || any(!nzchar(trimws(x))) ||
          any(grepl("/", x, fixed = TRUE)) || anyDuplicated(x)) {
        stop("Category lists must contain unique, non-empty strings without '/' or missing values.", call. = FALSE)
      }
      paste(x, collapse = "/")
    }, character(1))
  }
  categories <- chars(categories, "categories")
  categorical <- format == "categorical"
  choices <- strsplit(categories, "/", fixed = TRUE)
  bad_choices <- vapply(choices, function(x) {
    !length(x) || any(!nzchar(trimws(x))) || anyDuplicated(x) > 0L
  }, logical(1)) | grepl("/$", categories)
  if (any(categorical & bad_choices) || any(!categorical & nzchar(categories))) {
    stop("Give slash-separated `categories` only for categorical traits, with unique, non-empty choices.", call. = FALSE)
  }
  minimum <- chars(minimum, "minimum")
  maximum <- chars(maximum, "maximum")
  lo <- suppressWarnings(as.numeric(minimum))
  hi <- suppressWarnings(as.numeric(maximum))
  if (any(nzchar(minimum) & !is.finite(lo)) || any(nzchar(maximum) & !is.finite(hi)) ||
      any(lo > hi, na.rm = TRUE)) {
    stop("`minimum` and `maximum` must be finite numbers with minimum <= maximum, or empty.", call. = FALSE)
  }
  is_visible <- expand(is_visible, "is_visible")
  if (!is.logical(is_visible) || anyNA(is_visible)) {
    stop("`is_visible` must be logical without missing values.", call. = FALSE)
  }
  out <- tibble::tibble(
    trait = traits, format = format,
    defaultValue = chars(default_value, "default_value"),
    minimum = minimum, maximum = maximum, details = chars(details, "details"),
    categories = categories, isVisible = ifelse(is_visible, "true", "false"),
    realPosition = seq_len(n)
  )
  if (!is.null(output_file)) {
    bb_check_output_file(output_file)
    bb_write_csv(out, output_file)
  }
  out
}

#' Create a Field Book trait file from Breedbase traits
#'
#' Reads the definitions of existing Breedbase traits (format, allowed
#' range, categories, description) through BrAPI and writes them as a Field
#' Book `.trt` file with [trait_template()]. Because the traits are looked up
#' first, a misspelled or unknown name is reported before any data are
#' collected, and the names in the file are the ones
#' [save_breedbase_phenotypes()] will find when the observations are
#' uploaded.
#'
#' @section Post-composed traits:
#' Breedbase post-composed traits (a trait combined with, e.g., a time point
#' or a tissue) are named by their components joined with `|`, e.g.
#' `"dry matter content percentage|month 6"` or, with the ontology id,
#' `"dry matter content percentage|month 6|COMP:0000045"`. Give them like any
#' other trait. A composed trait usually has no format or range of its own;
#' it then takes those of its first component (the measured trait).
#'
#' @section Formats:
#' Breedbase scale types map to Field Book formats as follows: numerical
#' and duration to `"numeric"`; ordinal, nominal and code scales with
#' categories to `"categorical"` (without categories, `"text"`); date to
#' `"date"`; text to `"text"`; boolean to `"boolean"`. A trait without a
#' scale type is `"numeric"`. Use `format` to choose another, e.g.
#' `"counter"` or `"percent"`. For categories stored as `value=label` (e.g.
#' `"1=low"`), Field Book records the value Breedbase validates (`"1"`) and
#' the labels are added to `details`.
#'
#' @param con A connection from [breedbase_login()].
#' @param traits Trait names as in Breedbase, with or without the ontology
#'   id (e.g. `"fresh root yield"` or `"fresh root yield|CO_334:0000013"`).
#'   The names are written to the file as given.
#' @param format Optional Field Book formats replacing those read from
#'   Breedbase: one value, one per trait, or a vector named by trait.
#' @param is_visible,output_file As in [trait_template()].
#'
#' @return The tibble of [trait_template()], with the Breedbase names
#'   (`"name|ONTOLOGY:id"`) in `attr(result, "breedbase_names")`.
#' @seealso [trait_template()] to write traits without a connection,
#'   [phenotype_template()] for the companion field file.
#' @examples
#' \dontrun{
#' con <- breedbase_login("https://cassavabase.org", "jdoe")
#' breedbase_trait_template(con,
#'   c("fresh root yield", "dry matter content percentage|month 6"),
#'   output_file = "AYT_traits.trt")
#' }
#' @export
breedbase_trait_template <- function(con, traits, format = NULL, is_visible = TRUE, output_file = NULL) {
  if (!inherits(con, "breedbase_connection")) stop("`con` must come from breedbase_login().", call. = FALSE)
  if (!is.character(traits) || !length(traits) || anyNA(traits) || any(!nzchar(trimws(traits)))) {
    stop("`traits` must contain non-empty trait names.", call. = FALSE)
  }
  traits <- unique(trimws(traits))
  bb_check_output_file(output_file)
  recs <- bb_variable_records(con, traits)
  missing <- traits[vapply(recs, is.null, logical(1))]
  if (length(missing)) {
    stop("Trait(s) not found in Breedbase: ", paste0("'", missing, "'", collapse = ", "),
         ". Use the trait name as shown in Breedbase; give the ontology id ",
         "(\"name|ONTOLOGY:id\") when a name is in several ontologies.", call. = FALSE)
  }
  defs <- lapply(recs, bb_fieldbook_definition)
  # A composed trait without its own scale takes that of its first component.
  inherit <- which(vapply(defs, function(d) is.na(d$format), logical(1)) &
                     grepl("|", bb_trait_base(traits), fixed = TRUE))
  if (length(inherit)) {
    first <- sub("\\|.*$", "", bb_trait_base(traits[inherit]))
    parents <- bb_variable_records(con, first)
    for (k in seq_along(inherit)) {
      if (is.null(parents[[k]])) next
      parent <- bb_fieldbook_definition(parents[[k]])
      own <- defs[[inherit[k]]]
      parent$details <- if (nzchar(own$details)) own$details else parent$details
      parent$default_value <- if (nzchar(own$default_value)) own$default_value else parent$default_value
      defs[[inherit[k]]] <- parent
    }
  }
  get <- function(field) vapply(defs, function(d) as.character(d[[field]]), character(1))
  fmt <- get("format")
  fmt[is.na(fmt)] <- "numeric"
  if (!is.null(format)) {
    if (!is.null(names(format))) {
      absent <- setdiff(names(format), traits)
      if (length(absent)) stop("`format` names not in `traits`: ", paste(absent, collapse = ", "), ".", call. = FALSE)
      fmt[match(names(format), traits)] <- format
    } else if (length(format) %in% c(1L, length(traits))) {
      fmt <- rep(as.character(format), length.out = length(traits))
    } else {
      stop("`format` must have length one or length(traits), or be named by trait.", call. = FALSE)
    }
  }
  categorical <- fmt == "categorical"
  cats <- get("categories")
  if (any(categorical & !nzchar(cats))) {
    stop("Breedbase has no categories for: ", paste(traits[categorical & !nzchar(cats)], collapse = ", "),
         ". Choose another `format` for them.", call. = FALSE)
  }
  bounded <- fmt %in% c("numeric", "percent", "counter")
  out <- trait_template(traits, format = fmt, default_value = get("default_value"),
                        minimum = ifelse(bounded, get("minimum"), NA), maximum = ifelse(bounded, get("maximum"), NA),
                        details = get("details"), categories = ifelse(categorical, cats, ""),
                        is_visible = is_visible, output_file = output_file)
  attr(out, "breedbase_names") <- stats::setNames(
    vapply(recs, function(r) as.character(r$observationVariableName %||% NA_character_), character(1)), traits)
  out
}

# Field Book settings of one BrAPI observation variable: format (NA when
# Breedbase gives no scale type), bounds, categories and description.
bb_fieldbook_definition <- function(rec) {
  text <- function(x) {
    x <- if (is.null(x) || !length(x)) "" else as.character(x[[1]])
    if (is.na(x)) "" else trimws(x)
  }
  number <- function(x) {
    v <- suppressWarnings(as.numeric(text(x)))
    if (length(v) && is.finite(v)) format(v, scientific = FALSE, trim = TRUE) else NA_character_
  }
  scale <- rec$scale %||% list()
  valid <- scale$validValues %||% list()
  categories <- valid$categories %||% list()
  values <- vapply(categories, function(c) {
    if (is.list(c)) text(c$value %||% c$label) else text(c)
  }, character(1))
  labels <- vapply(categories, function(c) if (is.list(c)) text(c$label) else "", character(1))
  keep <- nzchar(values) & !grepl("/", values, fixed = TRUE) & !duplicated(values)
  values <- values[keep]
  labels <- labels[keep]
  type <- tolower(text(scale$dataType))
  format <- if (!nzchar(type)) NA_character_ else switch(type,
    numerical = , numeric = , duration = "numeric",
    ordinal = , nominal = , code = , categorical = , qualitative = if (length(values)) "categorical" else "text",
    date = "date", text = "text", boolean = "boolean", percent = "percent", counter = "counter",
    "text")
  details <- text(rec$trait$traitDescription %||% rec$trait$description %||% rec$description)
  named <- nzchar(labels) & labels != values
  if (any(named)) {
    legend <- paste0("Categories: ", paste(values[named], labels[named], sep = " = ", collapse = ", "))
    details <- if (nzchar(details)) paste0(details, ". ", legend) else legend
  }
  list(format = format,
       minimum = number(valid$min %||% valid$minimumValue),
       maximum = number(valid$max %||% valid$maximumValue),
       categories = paste(values, collapse = "/"),
       details = details,
       default_value = text(rec$defaultValue))
}
