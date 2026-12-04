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
#'
#' @return Invisibly, a tibble with one row per photo: `file`, `plot_name`,
#'   `trait`, `status` (`"saved"`, `"already saved"`, `"no plot"`,
#'   `"not a photo"`, `"repeated"`, `"failed"`, or in a dry run
#'   `"to save"`) and `image_db_id`.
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
#' }
#'
#' @export
save_breedbase_images <- function(images, con = NULL, trials = NULL, traits = TRUE, tag = NULL,
                                  dry_run = FALSE, confirm = interactive()) {
  photos <- bb_image_files(images)
  if (!nrow(photos)) stop("No files found in `images`.", call. = FALSE)
  ok_type <- !is.na(bb_image_mime(photos$file))
  given <- !is.na(photos$plot_name)

  if (is.null(con)) {
    if (!isTRUE(dry_run)) stop("`con` is needed to save; use breedbase_login() first, or `dry_run = TRUE`.", call. = FALSE)
    message("Dry run without a connection: plots and traits read from the file names.")
    parsed <- bb_image_parse_names(photos$stem[!given])
    photos$plot_name[!given] <- parsed$plot_name
    photos$trait[!given & is.na(photos$trait)] <- parsed$trait[is.na(photos$trait[!given])]
    photos$status <- ifelse(ok_type, "to save", "not a photo")
    return(invisible(tibble::as_tibble(photos[, c("file", "plot_name", "trait", "status")])))
  }
  if (!inherits(con, "breedbase_connection")) stop("`con` must come from breedbase_login().", call. = FALSE)

  bt_say("Checking ", nrow(photos), " files before saving photos to ", con$url, "\n", sep = "")
  photos$status <- ifelse(ok_type, NA_character_, "not a photo")
  if (any(!ok_type)) {
    bt_say("  [NOTE] ", sum(!ok_type), " files are not JPEG, PNG or GIF photos and are skipped, e.g. ",
           basename(photos$file[!ok_type][1]), "\n", sep = "")
  }

  # Plots: the names of the trials, or a search of the possible names.
  units <- bb_image_units(con, trials, photos$stem[!given & ok_type], photos$plot_name[given])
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
    bt_say("  [FIX]  ", sum(no_plot), " photo", if (sum(no_plot) > 1) "s match" else " matches", " no plot",
           if (!is.null(trials)) " of these trials", ":\n", sep = "")
    shown <- utils::head(which(no_plot), 15)
    for (i in shown) {
      hint <- if (length(units)) bb_suggest(guess[i], names(units), otherwise = "") else ""
      bt_say("           ", basename(photos$file[i]), "  (plot '", guess[i], "' not found",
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
  if (!n_send) {
    bt_say("Nothing to send: Breedbase already has these photos.\n")
    return(finish(photos))
  }
  if (isTRUE(dry_run)) {
    photos$status[new | resend] <- "to save"
    if (any(no_plot)) {
      bt_say("NOT READY: ", sum(no_plot), " photo", if (sum(no_plot) > 1) "s have" else " has",
             " no plot (marked [FIX] above): rename the files, give `trials`, or give a table of file and ",
             "plot_name. The other ", plan, " can be saved. Nothing was sent.\n", sep = "")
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
