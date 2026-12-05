#' Save photos to Breedbase
#'
#' Uploads photos (for example those taken with Field Book) to the plots or
#' plants of Breedbase trials. Give a folder, a zip file (such as a Field
#' Book export) or the photo files; each photo is linked to its plot by its
#' file name and, when the name includes it, to its trait.
#'
#' Field Book names photos `<plot>_<trait>_<n>_<time>.jpg` (older versions
#' `<plot>_<time>.jpg`). With `trials`, the plot and plant names of those
#' trials are read once and each file is matched to the longest name its
#' file name starts with, so plot names with `_` (as made by
#' [save_breedbase()]) are matched correctly. Without `trials`, the names
#' are looked up in Breedbase. A data frame with columns `file` and
#' `plot_name` (and optionally `trait`) gives the links directly.
#'
#' A photo list gives the links too, like Breedbase's `load_images.pl`: give
#' the zip file (or folder) of photos in `images` and an Excel or CSV file
#' in `map` with columns `stock_name` and `file_name` (and optionally
#' `trait`). Each photo is saved on the stock of its row: a plot, plant or
#' accession that must already be in Breedbase. A file listed twice with two
#' stocks is saved on both.
#'
#' Photo file names may not have spaces, quotes (single, double or
#' backtick), round, square or curly brackets, a backslash, or any of
#' `, ; ! < > | & $ * ? # % / : ^ + =`. Breedbase passes the name to its
#' image tools, database and image links, where these break the upload.
#' Letters of any alphabet (accented, Cyrillic, Chinese, Japanese...),
#' numbers, `_`, `-` and `.` are fine. Photos with other
#' names are not sent; each is listed with a suggested new name.
#'
#' Photos already in Breedbase for the same plot and file name are not sent
#' again, so an upload that was cut off can be run again and continues
#' where it stopped. A photo whose record exists but whose file did not
#' arrive is sent again.
#'
#' @section How the upload works:
#' The records of the photos are created in groups of 50
#' (`options(breedtools.image_batch = ...)`), then the files are sent 4 at a
#' time (`options(breedtools.max_connections = ...)`), while Breedbase makes
#' the image sizes of the earlier ones. A file the server was too slow for is
#' sent again at the end. Finally the photos of the plots are read back to
#' check that every file arrived.
#'
#' @param images A folder (searched with its subfolders), zip file(s), photo
#'   files, a data frame with columns `file` and `plot_name` (and
#'   optionally `trait`), or data from [read_fieldbook()], whose photos are
#'   linked to the plot and trait of the export (no names are read from the
#'   files). JPEG, PNG and GIF files are uploaded.
#' @param con A connection from [breedbase_login()]. Without it (and
#'   `dry_run = TRUE`), the photos found and the plot and trait read from
#'   each file name are returned, without contacting a server.
#' @param trials Optional Breedbase trial names the photos belong to
#'   (recommended: matching is exact and needs one request per trial).
#' @param traits Logical. Link each photo to the trait in its file name when
#'   that trait exists in Breedbase (photo traits that do not exist are
#'   reported and the photo is saved on the plot alone).
#' @param tag Optional tag added to every photo (e.g. the trial or the
#'   season), to find the photos later on Breedbase's image search.
#' @param dry_run Logical. Match the photos and check what is already stored,
#'   but upload nothing.
#' @param confirm Logical. Ask before uploading (default in interactive
#'   sessions).
#' @param map Optional photo list: an Excel (`.xlsx`, `.xls`) or CSV file,
#'   or a data frame, with one row per photo and these columns (names in
#'   the first row; for Excel, the first sheet is read):
#'   * `stock_name` (required): the plot, plant or accession, exactly as
#'     named in Breedbase. Looked up among plots and plants, then
#'     accessions. Also accepted as `plot_name`, `stock` or
#'     `accession_name`.
#'   * `file_name` (required): the photo's file name in `images`, with or
#'     without its extension; case is ignored, and a folder path before the
#'     name is ignored. Also accepted as `file`, `filename`, `image` or
#'     `photo`.
#'   * `trait` (optional): a Breedbase trait to link the photo to; leave it
#'     out or empty to save the photo on the stock only.
#'
#' @return Invisibly, a tibble with one row per photo: `file`, `plot_name`
#'   (the plot or stock), `trait`, `status` (`"saved"`, `"already saved"`,
#'   `"no plot"` (no plot or stock of that name), `"not a photo"`,
#'   `"repeated"`, `"bad name"` (spaces or signs that are not allowed in
#'   the file name), `"not in list"` (a file of `images` that `map` does not
#'   name), `"no file"` (a `map` row whose file is not in `images`),
#'   `"failed"`, or in a dry run `"to save"`) and `image_db_id`.
#'
#' @examples
#' # Read plots and traits from Field Book photo names (no server needed):
#' dir <- file.path(tempdir(), "photos")
#' dir.create(dir, showWarnings = FALSE)
#' invisible(file.create(file.path(dir, c("AYT_2026_Ibadan_G1_1_1_RootPhoto_1_2026-05-13-04-50-36.jpg",
#'                              "AYT_2026_Ibadan_G2_1_1_2026-05-13-04-52-10.jpg"))))
#' save_breedbase_images(dir, dry_run = TRUE)
#'
#' \dontrun{
#' con <- breedbase_login("https://cassava-test.sgn.cornell.edu", "jdoe")
#' save_breedbase_images("FieldBook_export.zip", con, trials = "AYT_2026_Ibadan",
#'                       tag = "AYT_2026", dry_run = TRUE)
#' save_breedbase_images("FieldBook_export.zip", con, trials = "AYT_2026_Ibadan",
#'                       tag = "AYT_2026")
#'
#' # A photo list (columns stock_name, file_name) and a zip of the photos:
#' save_breedbase_images("photos.zip", con, map = "photo_list.xlsx", dry_run = TRUE)
#' save_breedbase_images("photos.zip", con, map = "photo_list.xlsx")
#' }
#'
#' @export
save_breedbase_images <- function(images, con = NULL, trials = NULL, traits = TRUE, tag = NULL,
                                  dry_run = FALSE, confirm = interactive(), map = NULL) {
  photos <- bb_image_files(images)
  if (!nrow(photos)) stop("No files found in `images`.", call. = FALSE)
  photos$status <- NA_character_
  if (!is.null(map)) photos <- bb_image_apply_map(photos, map)
  ok_type <- !is.na(bb_image_mime(photos$file))
  given <- !is.na(photos$plot_name)
  listed <- is.na(photos$status)

  if (is.null(con)) {
    if (!isTRUE(dry_run)) stop("`con` is needed to save; use breedbase_login() first, or `dry_run = TRUE`.", call. = FALSE)
    message("Dry run without a connection: plots and traits read from the file names.")
    parse <- !given & listed
    parsed <- bb_image_parse_names(photos$stem[parse])
    photos$plot_name[parse] <- parsed$plot_name
    photos$trait[parse & is.na(photos$trait)] <- parsed$trait[is.na(photos$trait[parse])]
    photos$status[listed] <- ifelse(ok_type[listed], "to save", "not a photo")
    bad_name <- photos$status %in% "to save" & !bb_image_name_ok(photos$file)
    photos$status[bad_name] <- "bad name"
    bb_image_report_bad_names(photos$file[bad_name])
    return(invisible(tibble::as_tibble(photos[, c("file", "plot_name", "trait", "status")])))
  }
  if (!inherits(con, "breedbase_connection")) stop("`con` must come from breedbase_login().", call. = FALSE)

  bt_say("Checking ", nrow(photos), " files before saving photos to ", con$url, "\n", sep = "")
  bad_type <- listed & !ok_type
  photos$status[bad_type] <- "not a photo"
  if (any(bad_type)) {
    bt_say("  [NOTE] ", sum(bad_type), " files are not JPEG, PNG or GIF photos and are skipped, e.g. ",
           basename(photos$file[bad_type][1]), "\n", sep = "")
  }
  # Names Breedbase cannot store safely (spaces, quotes, accents...).
  bad_name <- is.na(photos$status) & !bb_image_name_ok(photos$file)
  photos$status[bad_name] <- "bad name"
  bb_image_report_bad_names(photos$file[bad_name])

  # Plots: the names of the trials, or a search of the possible names.
  units <- bb_image_units(con, trials, photos$stem[!given & is.na(photos$status)],
                          photos$plot_name[given & is.na(photos$status)])
  todo <- is.na(photos$status) & !given
  if (any(todo)) {
    m <- bb_image_match(photos$stem[todo], names(units))
    photos$plot_name[todo] <- m$plot_name
    photos$trait[todo] <- ifelse(is.na(photos$trait[todo]), m$trait, photos$trait[todo])
  }
  photos$unit_id <- unname(units[photos$plot_name])
  no_plot <- is.na(photos$status) & is.na(photos$unit_id)
  photos$status[no_plot] <- "no plot"
  if (any(no_plot)) {
    # Every photo without a plot, with the name read from the file and,
    # when the trials are given, the closest plot names.
    guess <- ifelse(is.na(photos$plot_name), bb_image_parse_names(photos$stem)$plot_name, photos$plot_name)
    bt_say("  [FIX]  ", sum(no_plot), " photo", if (sum(no_plot) > 1) "s match" else " matches",
           if (all(given[no_plot])) " no stock" else " no plot",
           if (!is.null(trials)) " of these trials", ":\n", sep = "")
    shown <- utils::head(which(no_plot), 15)
    for (i in shown) {
      hint <- if (length(units)) bb_suggest(guess[i], names(units), otherwise = "") else ""
      bt_say("           ", basename(photos$file[i]), "  (", if (given[i]) "stock" else "plot", " '", guess[i],
             "' not found",
             if (nzchar(hint)) paste0("; ", hint), ")\n", sep = "")
    }
    if (sum(no_plot) > length(shown)) bt_say("           ... and ", sum(no_plot) - length(shown), " more\n", sep = "")
  }
  # The same file name twice on one plot (e.g. copies in two folders).
  rep_name <- is.na(photos$status) & duplicated(paste(photos$unit_id, photos$stem))
  photos$status[rep_name] <- "repeated"
  if (any(rep_name)) {
    bt_say("  [NOTE] ", sum(rep_name), " files repeat the name of another photo of the same plot and are skipped\n",
           sep = "")
  }
  send <- is.na(photos$status)
  n_plots <- length(unique(photos$unit_id[send]))
  if (sum(send)) bt_say("  [OK]   ", sum(send), " photos of ", n_plots, " plots\n", sep = "")

  # Traits named in the files, linked when Breedbase has them.
  photos$trait_id <- NA_character_
  if (isTRUE(traits) && any(send & !is.na(photos$trait))) {
    tr <- unique(photos$trait[send & !is.na(photos$trait)])
    ids <- bb_find_variables(con, tr)
    found <- tr[!is.na(ids)]
    photos$trait_id[send] <- unname(ids[photos$trait[send]])
    if (length(found)) bt_say("  [OK]   trait", if (length(found) > 1) "s", " ", paste0("'", found, "'", collapse = ", "),
                              ": photos are linked to ", if (length(found) > 1) "them" else "it", "\n", sep = "")
    if (length(found) < length(tr)) {
      bt_say("  [NOTE] not traits in Breedbase (photos saved on the plot only): ",
             paste0("'", setdiff(tr, found), "'", collapse = ", "), "\n", sep = "")
    }
  }

  # Photos already stored for these plots (by file name without extension).
  stored <- bb_stored_images(con, unique(photos$unit_id[send]))
  key <- paste(photos$unit_id, photos$stem, sep = "\r")
  hit <- match(key, paste(stored$unit_id, stored$stem, sep = "\r"))
  photos$image_db_id <- stored$image_db_id[hit]
  photos$has_file <- stored$has_file[hit]
  done <- send & !is.na(hit) & photos$has_file %in% TRUE
  photos$status[done] <- "already saved"
  resend <- send & !is.na(hit) & !photos$has_file %in% TRUE
  new <- send & is.na(hit)
  if (any(done)) bt_say("  [OK]   ", sum(done), " photos are already in Breedbase (not sent again)\n", sep = "")
  if (any(resend)) bt_say("  [OK]   ", sum(resend), " photos have a record without its file: the file is sent again\n", sep = "")

  n_send <- sum(new) + sum(resend)
  mb <- sum(file.size(photos$file[new | resend])) / 1024^2
  plan <- sprintf("%d photos (%.0f MB) on %d plots at %s", n_send, mb,
                  length(unique(photos$unit_id[new | resend])), con$url)
  finish <- function(p) {
    out <- tibble::as_tibble(p[, c("file", "plot_name", "trait", "status", "image_db_id")])
    invisible(out)
  }
  # What is to fix before every photo can be saved (all marked [FIX] above).
  n_of <- function(k, one, many) paste(k, if (k > 1) many else one)
  to_fix <- c(
    if (any(bad_name)) paste0(n_of(sum(bad_name), "photo name has", "photo names have"),
                              " spaces or characters that are not allowed: rename the files",
                              if (!is.null(map)) " (in `images` and in the photo list)"),
    if (any(no_plot)) paste0(n_of(sum(no_plot), "photo has", "photos have"), " no ",
                             if (any(given)) "stock: check the stock names (they must be in Breedbase)" else
                               "plot: rename the files, give `trials`, or give a table of file and plot_name"),
    if (any(photos$status %in% "no file")) paste0(n_of(sum(photos$status %in% "no file"), "file", "files"),
                                                  " of the photo list not in `images`")
  )
  if (!n_send) {
    bt_say("Nothing to send: Breedbase already has ", if (length(to_fix)) "the other" else "these", " photos",
           if (length(to_fix)) paste0(". Still to fix: ", paste(to_fix, collapse = "; "), " (marked [FIX] above)"),
           ".\n", sep = "")
    return(finish(photos))
  }
  if (isTRUE(dry_run)) {
    photos$status[new | resend] <- "to save"
    if (length(to_fix)) {
      bt_say("NOT READY: ", paste(to_fix, collapse = "; "), " (marked [FIX] above). The other ", plan,
             " can be saved. Nothing was sent.\n", sep = "")
    } else {
      bt_say("READY: every photo has its plot. Dry run: ready to save ", plan, ". Nothing was sent.\n", sep = "")
    }
    return(finish(photos))
  }
  if (isTRUE(confirm)) {
    answer <- readline(sprintf("Save %s? Type 'yes' to continue: ", plan))
    if (!identical(tolower(trimws(answer)), "yes")) {
      message("Nothing was saved.")
      return(invisible(NULL))
    }
  }

  # 1. Records of the new photos, in groups.
  if (any(new)) {
    idx <- which(new)
    photos$image_db_id[idx] <- bb_create_image_records(con, photos[idx, , drop = FALSE], tag)
  }
  # 2. The files, a few at a time.
  up <- which((new | resend) & !is.na(photos$image_db_id))
  sent <- bb_send_image_files(con, photos[up, , drop = FALSE])
  # 3. Read back: every file there?
  check <- bb_stored_images(con, unique(photos$unit_id[up]))
  there <- paste(photos$unit_id[up], photos$stem[up], sep = "\r") %in%
    paste(check$unit_id, check$stem, sep = "\r")[check$has_file %in% TRUE]
  photos$status[up] <- ifelse(there, "saved", "failed")
  photos$status[(new | resend) & is.na(photos$image_db_id)] <- "failed"
  n_ok <- sum(photos$status == "saved", na.rm = TRUE)
  n_fail <- sum(photos$status == "failed", na.rm = TRUE)
  bt_say(sprintf("  %s %d of %d photos saved%s\n", if (n_fail) "[FAIL]" else "[OK]  ", n_ok, n_send,
                 if (n_fail) "; run the same call again to send the missing ones" else ""))
  finish(photos)
}

# Photo files from a folder, zip files, file paths or a data frame
# (file, plot_name, trait). One row per file: file, stem (name without
# extension), plot_name and trait (NA when not given).
bb_image_files <- function(images) {
  if (inherits(images, "fieldbook_data")) {
    images <- attr(images, "photos")
    if (is.null(images) || !nrow(images)) {
      stop("No photo files in this Field Book data. Export with \"bundle media data\", or give the photos ",
           "folder to read_fieldbook(photo_dir = ...).", call. = FALSE)
    }
  }
  if (is.data.frame(images)) {
    if (!all(c("file", "plot_name") %in% names(images))) {
      stop("A data frame of photos needs columns `file` and `plot_name` (and optionally `trait`).", call. = FALSE)
    }
    files <- as.character(images$file)
    plot <- trimws(as.character(images$plot_name))
    trait <- if ("trait" %in% names(images)) trimws(as.character(images$trait)) else rep(NA_character_, length(files))
  } else {
    images <- as.character(images)
    if (!length(images)) stop("Give a folder, zip file(s) or photo files in `images`.", call. = FALSE)
    missing <- images[!file.exists(images)]
    if (length(missing)) stop("Not found: ", paste(utils::head(missing, 5), collapse = ", "), call. = FALSE)
    files <- unlist(lapply(images, function(p) {
      if (dir.exists(p)) return(list.files(p, recursive = TRUE, full.names = TRUE))
      if (grepl("\\.zip$", p, ignore.case = TRUE)) {
        dest <- tempfile("breedtools_photos_")
        utils::unzip(p, exdir = dest)
        return(list.files(dest, recursive = TRUE, full.names = TRUE))
      }
      p
    }))
    # Hidden files and the "__MACOSX" folder of zips made on a Mac.
    files <- files[!startsWith(basename(files), ".") & !grepl("(^|/)__MACOSX/", files)]
    plot <- rep(NA_character_, length(files))
    trait <- rep(NA_character_, length(files))
  }
  if (length(files) && !all(file.exists(files))) {
    stop("Photo file(s) not found: ", paste(utils::head(files[!file.exists(files)], 5), collapse = ", "), call. = FALSE)
  }
  plot[!is.na(plot) & !nzchar(plot)] <- NA_character_
  trait[!is.na(trait) & !nzchar(trait)] <- NA_character_
  data.frame(file = files, stem = sub("\\.[^.]*$", "", basename(files)), plot_name = plot, trait = trait,
             stringsAsFactors = FALSE)
}

# Links from a photo list (Excel, CSV or data frame with stock_name and
# file_name, optionally trait), as in Breedbase's load_images.pl. Files of
# `photos` matched by name (then without case, then without extension); a
# file named in several rows gives one row per stock. Files not in the list
# get status "not in list"; rows whose file is missing get "no file".
bb_image_apply_map <- function(photos, map) {
  tab <- bb_image_read_map(map)
  pick <- function(choices, what, required = TRUE) {
    k <- match(choices, tolower(gsub("[ .]", "_", trimws(names(tab)))))
    k <- k[!is.na(k)]
    if (length(k)) return(trimws(as.character(tab[[k[1]]])))
    if (required) {
      stop("The photo list needs a column ", what, " (it has: ", paste(names(tab), collapse = ", "), ").",
           call. = FALSE)
    }
    rep(NA_character_, nrow(tab))
  }
  stock <- pick(c("stock_name", "stock", "plot_name", "observationunitname", "accession_name", "name"),
                "`stock_name`")
  fname <- basename(gsub("\\\\", "/", pick(c("file_name", "filename", "file", "image", "photo"), "`file_name`")))
  trait <- pick(c("trait", "trait_name"), "", required = FALSE)
  keep <- !is.na(stock) & nzchar(stock) & !is.na(fname) & nzchar(fname)
  if (any(!keep)) bt_say("  [NOTE] ", sum(!keep), " rows of the photo list have no stock or file name and are skipped\n",
                         sep = "")
  stock <- stock[keep]
  fname <- fname[keep]
  trait <- trait[keep]
  if (!length(stock)) stop("The photo list has no rows with a stock and a file name.", call. = FALSE)

  base <- basename(photos$file)
  hit <- match(fname, base)
  try2 <- is.na(hit)
  hit[try2] <- match(tolower(fname[try2]), tolower(base))
  try3 <- is.na(hit)
  hit[try3] <- match(tolower(fname[try3]), tolower(photos$stem))
  try4 <- is.na(hit)
  hit[try4] <- match(tolower(sub("\\.[^.]*$", "", fname[try4])), tolower(photos$stem))

  found <- !is.na(hit)
  out <- photos[hit[found], , drop = FALSE]
  out$plot_name <- stock[found]
  out$trait <- ifelse(is.na(trait[found]) | !nzchar(trait[found]), out$trait, trait[found])
  if (any(!found)) {
    bt_say("  [FIX]  ", sum(!found), " file", if (sum(!found) > 1) "s" else "", " of the photo list ",
           if (sum(!found) > 1) "are" else "is", " not in `images`: ",
           paste0("'", utils::head(fname[!found], 5), "'", collapse = ", "),
           if (sum(!found) > 5) paste0(" and ", sum(!found) - 5, " more"), "\n", sep = "")
    out <- rbind(out, data.frame(file = fname[!found], stem = sub("\\.[^.]*$", "", fname[!found]),
                                 plot_name = stock[!found], trait = trait[!found], status = "no file",
                                 stringsAsFactors = FALSE))
  }
  unlisted <- setdiff(seq_len(nrow(photos)), hit)
  if (length(unlisted)) {
    bt_say("  [NOTE] ", length(unlisted), " file", if (length(unlisted) > 1) "s" else "",
           " in `images` ", if (length(unlisted) > 1) "are" else "is", " not in the photo list and ",
           if (length(unlisted) > 1) "are" else "is", " skipped, e.g. ", basename(photos$file[unlisted[1]]), "\n",
           sep = "")
    extra <- photos[unlisted, , drop = FALSE]
    extra$status <- "not in list"
    out <- rbind(out, extra)
  }
  rownames(out) <- NULL
  out
}

bb_image_read_map <- function(map) {
  if (is.data.frame(map)) return(as.data.frame(map, stringsAsFactors = FALSE))
  if (!is.character(map) || length(map) != 1) {
    stop("`map` must be an Excel or CSV file, or a data frame.", call. = FALSE)
  }
  if (!file.exists(map)) stop("Photo list not found: ", map, call. = FALSE)
  ext <- tolower(tools::file_ext(map))
  if (ext %in% c("xlsx", "xls")) return(as.data.frame(readxl::read_excel(map, col_types = "text")))
  if (ext %in% c("csv", "txt", "tsv")) {
    return(utils::read.table(map, header = TRUE, sep = if (ext == "csv") "," else "\t", quote = "\"",
                             colClasses = "character", check.names = FALSE, comment.char = "",
                             strip.white = TRUE, na.strings = c("", "NA")))
  }
  stop("The photo list must be an .xlsx, .xls or .csv file.", call. = FALSE)
}

# Photo names Breedbase can store: Breedbase passes the file name to shell
# commands (identify, mogrify), to SQL and to image URLs, so spaces and
# these signs can break the upload:  " ' ` , ; ! ( ) [ ] { } < > | & $ * ? # % \ / : ^ + =
# Letters of any alphabet (accents, Cyrillic, Chinese, Japanese...), digits,
# "_", "-" and "." are fine.
bb_image_bad_pattern <- "[\\s\\p{Z}\\p{Cc}\"'`,;!()\\[\\]{}<>|&$*?#%\\\\/:^+=]"
bb_image_bad_signs <- "\" ' ` , ; ! ( ) [ ] { } < > | & $ * ? # % \\ / : ^ + ="

bb_image_name_ok <- function(file) {
  b <- enc2utf8(basename(file))
  ok <- validUTF8(b)
  ok[ok] <- nzchar(b[ok]) & !grepl(bb_image_bad_pattern, b[ok], perl = TRUE)
  ok
}

# A safe name: each run of spaces and signs made "_" (letters kept).
bb_image_safe_name <- function(file) {
  b <- enc2utf8(basename(file))
  b[!validUTF8(b)] <- iconv(b[!validUTF8(b)], "UTF-8", "UTF-8", sub = "_")
  ext <- ifelse(grepl("\\.[^.]+$", b), sub("^.*(\\.[^.]+)$", "\\1", b), "")
  stem <- substr(b, 1, nchar(b) - nchar(ext))
  stem <- gsub(paste0(bb_image_bad_pattern, "+"), "_", stem, perl = TRUE)
  stem <- gsub("^_+|_+$", "", stem)
  stem[!nzchar(stem)] <- "photo"
  paste0(stem, gsub(bb_image_bad_pattern, "", ext, perl = TRUE))
}

# What is wrong in a name, for the message: "space", "'(' ')'"...
bb_image_bad_chars <- function(file) {
  vapply(enc2utf8(basename(file)), function(b) {
    if (!validUTF8(b)) return("unreadable characters: zip saved without UTF-8 names; rename, or zip again with 7-Zip")
    ch <- unique(regmatches(b, gregexpr(bb_image_bad_pattern, b, perl = TRUE))[[1]])
    if (!length(ch)) return("")
    lab <- ifelse(ch == " ", "space", ifelse(grepl("^[\\s\\p{Z}]$", ch, perl = TRUE), "other space",
                  ifelse(grepl("^\\p{Cc}$", ch, perl = TRUE), "control character", paste0("'", ch, "'"))))
    paste(unique(lab), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

bb_image_report_bad_names <- function(files) {
  if (!length(files)) return(invisible())
  n <- length(files)
  bt_say("  [FIX]  ", n, " photo name", if (n > 1) "s have" else " has",
         " spaces or signs that are not allowed (", bb_image_bad_signs, "). ",
         "Rename ", if (n > 1) "these files" else "this file", ", for example:\n", sep = "")
  shown <- utils::head(seq_len(n), 15)
  old <- basename(files[shown])
  w <- max(nchar(old, type = "width")) + 2
  for (i in shown) {
    bt_say("           ", formatC(paste0("'", old[i], "'"), width = -w), " -> ", bb_image_safe_name(files[i]),
           "   (", bb_image_bad_chars(files[i]), ")\n", sep = "")
  }
  if (n > length(shown)) bt_say("           ... and ", n - length(shown), " more\n", sep = "")
  invisible()
}

bb_image_mime <- function(file) {
  ext <- tolower(sub("^.*\\.", "", basename(file)))
  types <- c(jpg = "image/jpeg", jpeg = "image/jpeg", png = "image/png", gif = "image/gif")
  out <- unname(types[ext])
  out[!grepl(".", basename(file), fixed = TRUE)] <- NA_character_
  out
}

# Field Book photo times: 2026-05-13-04-50-36 (and similar).
bb_is_photo_time <- function(x) grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[-_T ]?[0-9]{2}[-:.]?[0-9]{2}[-:.]?[0-9]{2}", x)

# Possible plot names of a photo name: every prefix that ends before a "_".
bb_image_prefixes <- function(stem) {
  parts <- strsplit(stem, "_", fixed = TRUE)[[1]]
  vapply(seq_along(parts), function(k) paste(parts[seq_len(k)], collapse = "_"), character(1))
}

# Plot and trait of each photo name, given the unit names that exist: the
# longest unit name the photo name starts with; the trait is what follows,
# without the photo number and time Field Book adds.
bb_image_match <- function(stems, unit_names) {
  plot <- rep(NA_character_, length(stems))
  trait <- rep(NA_character_, length(stems))
  for (i in seq_along(stems)) {
    pre <- bb_image_prefixes(stems[i])
    hit <- which(pre %in% unit_names)
    if (!length(hit)) next
    k <- max(hit)
    plot[i] <- pre[k]
    rest <- strsplit(stems[i], "_", fixed = TRUE)[[1]][-seq_len(k)]
    trait[i] <- bb_image_trait(rest)
  }
  data.frame(plot_name = plot, trait = trait, stringsAsFactors = FALSE)
}

# Trait from the parts after the plot name: "<trait>_<n>_<time>" or "<time>".
bb_image_trait <- function(rest) {
  if (length(rest) && bb_is_photo_time(rest[length(rest)])) rest <- rest[-length(rest)]
  if (length(rest) && grepl("^[0-9]+$", rest[length(rest)])) rest <- rest[-length(rest)]
  if (!length(rest)) NA_character_ else paste(rest, collapse = "_")
}

# Without a server: Field Book's rule (drop "<n>_<time>", the rest is
# "<plot>_<trait>"; with only a time, the rest is the plot).
bb_image_parse_names <- function(stems) {
  out <- lapply(stems, function(s) {
    parts <- strsplit(s, "_", fixed = TRUE)[[1]]
    n <- length(parts)
    if (n >= 4 && bb_is_photo_time(parts[n]) && grepl("^[0-9]+$", parts[n - 1]) && !grepl("^[0-9]+$", parts[n - 2])) {
      return(c(paste(parts[seq_len(n - 3)], collapse = "_"), parts[n - 2]))
    }
    if (n >= 2 && bb_is_photo_time(parts[n])) return(c(paste(parts[-n], collapse = "_"), NA_character_))
    c(s, NA_character_)
  })
  data.frame(plot_name = vapply(out, `[`, "", 1), trait = vapply(out, `[`, "", 2), stringsAsFactors = FALSE)
}

# Unit ids (observationUnitDbId) named by unit name: all the plots and
# plants of `trials`, or the possible names of the photos searched in
# Breedbase, plus the plot names given.
bb_image_units <- function(con, trials, stems, given) {
  units <- stats::setNames(character(0), character(0))
  if (length(trials)) {
    info <- bb_find_studies_info(con, unique(as.character(trials)))
    miss <- trials[vapply(info, function(x) is.na(x$id), logical(1))]
    if (length(miss)) stop("Trial(s) not found in Breedbase: ", paste0("'", miss, "'", collapse = ", "), ".", call. = FALSE)
    ids <- vapply(info, `[[`, "", "id")
    pages <- bb_get_all_many(con, "observationunits", lapply(ids, function(id) list(studyDbId = id)))
    all <- unlist(pages, recursive = FALSE)
    units <- stats::setNames(vapply(all, function(u) as.character(u$observationUnitDbId %||% NA), ""),
                             vapply(all, function(u) as.character(u$observationUnitName %||% NA), ""))
    bt_say("  [OK]   ", length(units), " plots and plants in ", length(ids), " trial", if (length(ids) > 1) "s", "\n", sep = "")
  } else if (length(stems)) {
    cand <- unique(unlist(lapply(stems, bb_image_prefixes)))
    units <- bb_search_names(con, "observationunits", "observationUnitNames", "observationUnitName", cand,
                             batch = getOption("breedtools.plot_batch", 200), label = "possible plot names",
                             id_field = "observationUnitDbId")
  }
  extra <- setdiff(unique(stats::na.omit(given)), names(units))
  if (length(extra)) {
    units <- c(units, bb_search_names(con, "observationunits", "observationUnitNames", "observationUnitName", extra,
                                      batch = getOption("breedtools.plot_batch", 200), label = "plot names",
                                      id_field = "observationUnitDbId"))
    # Names that are not plots or plants: accessions (germplasmDbId is the
    # stock id, which Breedbase links photos to like a plot).
    rest <- setdiff(extra, names(units))
    if (length(rest)) {
      acc <- stats::setNames(bb_germplasm_ids(con, rest), rest)
      acc <- acc[!is.na(acc) & nzchar(acc)]
      if (length(acc)) {
        bt_say("  [OK]   ", length(acc), " stock name", if (length(acc) > 1) "s are accessions" else " is an accession",
               "\n", sep = "")
        units <- c(units, acc)
      }
    }
  }
  units
}

# Photos stored on these units: unit_id, stem (file name without
# extension), image_db_id and has_file (FALSE when the record has no file).
bb_stored_images <- function(con, unit_ids) {
  empty <- data.frame(unit_id = character(0), stem = character(0), image_db_id = character(0),
                      has_file = logical(0), stringsAsFactors = FALSE)
  unit_ids <- unique(stats::na.omit(unit_ids))
  if (!length(unit_ids)) return(empty)
  chunks <- split(unit_ids, ceiling(seq_along(unit_ids) / 100))
  data <- do.call(c, c(list(list()), unname(bb_search_many(con, "images", lapply(chunks, function(ch) {
    list(observationUnitDbIds = as.list(ch), pageSize = 1000)
  })))))
  if (!length(data)) return(empty)
  f <- function(x, k) as.character(x[[k]] %||% NA_character_)
  data.frame(
    unit_id = vapply(data, f, "", "observationUnitDbId"),
    stem = sub("\\.(jpe?g|png|gif)$", "", vapply(data, f, "", "imageFileName"), ignore.case = TRUE),
    image_db_id = vapply(data, f, "", "imageDbId"),
    has_file = vapply(data, function(x) !is.null(x$imageFileSize) && !is.na(x$imageFileSize), logical(1)),
    stringsAsFactors = FALSE
  )
}

# Create the image records (POST /images) in groups; returns the ids in the
# order of `p`. Breedbase answers in its own order, so records are matched
# by unit and file name.
bb_create_image_records <- function(con, p, tag) {
  batch <- max(1L, as.integer(getOption("breedtools.image_batch", 50)))
  ids <- rep(NA_character_, nrow(p))
  groups <- split(seq_len(nrow(p)), ceiling(seq_len(nrow(p)) / batch))
  bar <- bb_percent_progress(nrow(p), "creating photo records")
  for (g in seq_along(groups)) {
    idx <- groups[[g]]
    records <- lapply(idx, function(i) {
      r <- list(imageName = p$stem[i], imageFileName = basename(p$file[i]),
                imageFileSize = as.integer(file.size(p$file[i])), mimeType = bb_image_mime(p$file[i]),
                imageTimeStamp = format(file.mtime(p$file[i]), "%Y-%m-%dT%H:%M:%S"),
                observationUnitDbId = p$unit_id[i])
      if (!is.na(p$trait_id[i])) r$descriptiveOntologyTerms <- list(p$trait_id[i])
      if (!is.null(tag)) r$additionalInfo <- list(tags = as.list(as.character(tag)))
      r
    })
    res <- tryCatch(bb_post(con, "images", records, what = "create the photo records"),
                    breedbase_error = function(e) e)
    data <- if (inherits(res, "breedbase_error")) {
      if (!isTRUE(res$busy)) stop(res)
      # The server may have made them: read what is there.
      Sys.sleep(getOption("breedtools.retry_pause", 1))
      st <- bb_stored_images(con, unique(p$unit_id[idx]))
      lapply(seq_len(nrow(st)), function(k) list(observationUnitDbId = st$unit_id[k], imageFileName = st$stem[k],
                                                 imageDbId = st$image_db_id[k]))
    } else {
      res$result$data %||% list()
    }
    got <- stats::setNames(
      vapply(data, function(x) as.character(x$imageDbId %||% NA), ""),
      paste(vapply(data, function(x) as.character(x$observationUnitDbId %||% NA), ""),
            sub("\\.(jpe?g|png|gif)$", "", vapply(data, function(x) as.character(x$imageFileName %||% NA), ""),
                ignore.case = TRUE), sep = "\r"))
    ids[idx] <- unname(got[paste(p$unit_id[idx], p$stem[idx], sep = "\r")])
    bar(max(idx))
  }
  ids
}

# Send the files (PUT /images/{id}/imagecontent), a few at a time; files
# the server was too slow for are sent once more at the end, one by one.
bb_send_image_files <- function(con, p) {
  if (!nrow(p)) return(logical(0))
  req_of <- function(i) {
    httr2::req_method(httr2::req_body_file(bb_request(con, paste0("images/", p$image_db_id[i], "/imagecontent")),
                                           p$file[i], type = bb_image_mime(p$file[i])), "PUT")
  }
  ok <- rep(FALSE, nrow(p))
  size <- file.size(p$file)
  # A few files at a time (`breedtools.max_connections`), so the progress
  # moves at least every 1%.
  wave <- max(1L, bb_max_active())
  groups <- split(seq_len(nrow(p)), ceiling(seq_len(nrow(p)) / wave))
  bar <- bb_percent_progress(nrow(p), "uploading photos")
  for (idx in groups) {
    res <- bb_perform_many(lapply(idx, req_of), paste0("send photo '", basename(p$file[idx]), "'"), errors = "return")
    bad <- vapply(res, inherits, logical(1), "breedbase_error")
    for (k in which(bad)) if (!isTRUE(res[[k]]$busy)) stop(res[[k]])
    ok[idx[!bad]] <- TRUE
    bar(max(idx), sum(size[seq_len(max(idx))]))
  }
  retry <- which(!ok)
  if (length(retry)) bt_say("  ...    sending again the ", length(retry), " photos the server was too slow for\n", sep = "")
  for (i in retry) {
    Sys.sleep(getOption("breedtools.retry_pause", 1))
    ok[i] <- !inherits(tryCatch(bb_perform(req_of(i), paste0("send photo '", basename(p$file[i]), "'")),
                                breedbase_error = function(e) e), "breedbase_error")
  }
  ok
}

# Progress in percent: a line each time the percentage goes up, with the
# MB sent, the time taken and an estimate of the time left:
#   ...    uploading photos:  37% (370/1000, 412 MB)  3:05, about 5:15 left
bb_percent_progress <- function(total, label) {
  start <- Sys.time()
  last <- -1L
  clock <- function(secs) {
    secs <- as.integer(round(secs))
    if (secs >= 3600) sprintf("%d:%02d:%02d", secs %/% 3600, (secs %% 3600) %/% 60, secs %% 60)
    else sprintf("%d:%02d", secs %/% 60, secs %% 60)
  }
  function(done, bytes = NA) {
    pct <- floor(100 * done / total)
    if (pct <= last) return(invisible())
    last <<- pct
    secs <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    left <- if (done < total && done > 0) paste0(", about ", clock(secs * (total - done) / done), " left") else ""
    mb <- if (is.na(bytes)) "" else sprintf(", %.0f MB", bytes / 1024^2)
    bt_say(sprintf("  ...    %s: %3d%% (%d/%d%s)  %s%s\n", label, pct, done, total, mb, clock(secs), left))
    utils::flush.console()
  }
}
