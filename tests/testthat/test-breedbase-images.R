fake_image_server <- function(slow_put = character(0)) {
  state <- new.env()
  state$images <- list()
  state$next_id <- 500L
  state$slow <- slow_put
  state$requests <- list()
  units <- list(list(observationUnitDbId = "11", observationUnitName = "T1_G1_1_1"),
                list(observationUnitDbId = "12", observationUnitName = "T1_G1_1_12"),
                list(observationUnitDbId = "13", observationUnitName = "T1_G2_1_1"))
  ok <- function(data) {
    httr2::response_json(200, body = list(metadata = list(pagination = list(totalPages = 1), status = list()),
                                          result = list(data = data)))
  }
  mock <- function(req) {
    url <- httr2::url_parse(req$url)
    path <- sub("^/brapi/v2/", "", url$path)
    method <- req$method %||% if (!is.null(req$body)) "POST" else "GET"
    body <- req$body$data
    state$requests[[length(state$requests) + 1]] <- list(method = method, path = path)
    if (path == "search/studies") {
      return(ok(if ("T1" %in% unlist(body$studyNames)) list(list(studyDbId = "1", studyName = "T1")) else list()))
    }
    if (path == "observationunits") return(ok(units))
    if (path == "search/observationunits") {
      return(ok(Filter(function(u) u$observationUnitName %in% unlist(body$observationUnitNames), units)))
    }
    if (path == "search/germplasm") {
      acc <- list(list(germplasmDbId = "900", germplasmName = "TMEB419"))
      return(ok(Filter(function(g) g$germplasmName %in% unlist(body$germplasmNames), acc)))
    }
    if (path == "search/variables") {
      hits <- if ("RootPhoto" %in% unlist(body$observationVariableNames)) {
        list(list(observationVariableDbId = "77", observationVariableName = "RootPhoto|CO_334:0000777"))
      } else list()
      return(ok(hits))
    }
    if (path == "search/images") {
      hits <- Filter(function(im) im$observationUnitDbId %in% unlist(body$observationUnitDbIds), state$images)
      return(ok(unname(hits)))
    }
    if (path == "images" && method == "POST") {
      made <- lapply(body, function(r) {
        id <- as.character(state$next_id <- state$next_id + 1L)
        im <- list(imageDbId = id, observationUnitDbId = r$observationUnitDbId, imageFileName = r$imageFileName,
                   imageFileSize = NULL, descriptiveOntologyTerms = r$descriptiveOntologyTerms,
                   tags = r$additionalInfo$tags)
        state$images[[id]] <- im
        im
      })
      return(ok(rev(made)))                                 # Breedbase answers in its own order
    }
    if (grepl("^images/[0-9]+/imagecontent$", path) && method == "PUT") {
      id <- sub("^images/([0-9]+)/.*$", "\\1", path)
      if (id %in% state$slow) {
        state$slow <- setdiff(state$slow, id)
        return(httr2::response(504))
      }
      im <- state$images[[id]]
      # Like Breedbase after processing: the name is kept without extension.
      im$imageFileSize <- 1234L
      im$imageFileName <- sub("\\.[^.]*$", "", im$imageFileName)
      state$images[[id]] <- im
      return(ok(list()))
    }
    httr2::response_json(404, body = list(metadata = list(status = list(list(message = paste("unknown", path))))))
  }
  list(mock = mock, state = state)
}

test_that("photos: Field Book names matched to plots, saved once, missing files sent again", {
  skip_if_not_installed("httr2")
  old <- options(breedtools.retry_pause = 0)
  on.exit(options(old), add = TRUE)
  dir <- file.path(tempfile("photos_"), "field_1", "photos")
  dir.create(dir, recursive = TRUE)
  names <- c("T1_G1_1_1_RootPhoto_1_2026-05-13-04-50-36.jpg",   # plot T1_G1_1_1, trait RootPhoto
             "T1_G1_1_12_2026-05-13-04-51-00.jpg",              # older name: plot T1_G1_1_12, no trait
             "T1_G2_1_1_LeafPhoto_2_2026-05-13-04-52-10.png",   # trait not in Breedbase
             "T9_G7_1_1_RootPhoto_1_2026-05-13-04-53-00.jpg",   # no such plot
             ".hidden.jpg", "notes.txt")
  for (n in names) writeBin(as.raw(1:50), file.path(dir, n))
  zip_file <- tempfile(fileext = ".zip")
  withr::with_dir(dirname(dirname(dir)), utils::zip(zip_file, "field_1", flags = "-rq"))
  fake <- fake_image_server(slow_put = "502")
  con <- structure(list(url = "https://bb.example.org", token = "TOKEN123"), class = "breedbase_connection")
  httr2::with_mocked_responses(fake$mock, {
    out <- capture_msgs(dry <- save_breedbase_images(zip_file, con, trials = "T1", dry_run = TRUE))
    expect_equal(dry$status[match(basename(names[1:4]), basename(dry$file))],
                 c("to save", "to save", "to save", "no plot"))
    expect_equal(dry$plot_name[match(names[1:3], basename(dry$file))], c("T1_G1_1_1", "T1_G1_1_12", "T1_G2_1_1"))
    expect_false(any(basename(dry$file) == ".hidden.jpg"))
    expect_true(any(grepl("not traits in Breedbase .*'LeafPhoto'", out)))
    expect_true(any(grepl("T9_G7_1_1_RootPhoto.*plot 'T9_G7_1_1' not found", out)))
    expect_true(any(grepl("^NOT READY: 1 photo has no plot", out)))
    expect_length(fake$state$images, 0)

    out <- capture_msgs(res <- save_breedbase_images(zip_file, con, trials = "T1", tag = "AYT_2026", confirm = FALSE))
    expect_equal(sum(res$status == "saved"), 3)
    expect_length(fake$state$images, 3)
    expect_true(all(vapply(fake$state$images, function(im) !is.null(im$imageFileSize), logical(1))))
    root <- Filter(function(im) im$observationUnitDbId == "11", fake$state$images)[[1]]
    expect_equal(unlist(root$descriptiveOntologyTerms), "77")
    expect_equal(unlist(root$tags), "AYT_2026")
    # The ids from the shuffled answer are matched by plot and file name.
    expect_equal(res$image_db_id[res$plot_name %in% "T1_G1_1_1"],
                 Filter(function(im) im$observationUnitDbId == "11", fake$state$images)[[1]]$imageDbId)
    expect_true(any(grepl("3 of 3 photos saved", out)))

    # Run again: nothing is sent.
    n_req <- length(fake$state$requests)
    out <- capture_msgs(again <- save_breedbase_images(zip_file, con, trials = "T1", confirm = FALSE))
    expect_equal(sum(again$status == "already saved"), 3)
    expect_true(any(grepl("Nothing to send", out)))
    expect_false(any(vapply(fake$state$requests[-seq_len(n_req)], function(r) r$method == "PUT", logical(1))))

    # A record whose file did not arrive: only the file is sent again.
    fake$state$images[["501"]]$imageFileSize <- NULL
    out <- capture_msgs(fix <- save_breedbase_images(zip_file, con, trials = "T1", confirm = FALSE))
    expect_true(any(grepl("1 photos have a record without its file", out)))
    expect_length(fake$state$images, 3)
    expect_equal(sum(fix$status == "saved"), 1)

    # Without trials, the plot names are looked up in Breedbase.
    capture_msgs(look <- save_breedbase_images(zip_file, con, dry_run = TRUE))
    expect_equal(look$plot_name[match(names[1:3], basename(look$file))], c("T1_G1_1_1", "T1_G1_1_12", "T1_G2_1_1"))

    # A table of files and plots.
    tab <- data.frame(file = file.path(dir, names[4]), plot_name = "T1_G2_1_1", trait = "RootPhoto")
    capture_msgs(given <- save_breedbase_images(tab, con, confirm = FALSE))
    expect_equal(given$status, "saved")
  })
})

test_that("photo names without a server", {
  m <- bb_image_match(c("A_1_1_Root_Photo_1_2026-05-13-04-50-36", "A_1_12_2026-05-13-04-50-36", "B_2"),
                      c("A_1_1", "A_1_12", "A_1"))
  expect_equal(m$plot_name, c("A_1_1", "A_1_12", NA))
  expect_equal(m$trait, c("Root_Photo", NA, NA))
  p <- bb_image_parse_names(c("P_7_RootPhoto_1_2026-05-13-04-50-36", "P_7_1_1_2026-05-13-04-50-36", "P_7"))
  expect_equal(p$plot_name, c("P_7", "P_7_1_1", "P_7"))
  expect_equal(p$trait, c("RootPhoto", NA, NA))
  expect_error(save_breedbase_images(tempfile()), "Not found")
})

test_that("photos of a Field Book export are saved on the plot and trait the export names", {
  skip_if_not_installed("httr2")
  dir <- tempfile("fb_")
  dir.create(file.path(dir, "media"), recursive = TRUE)
  # File names that do not follow Field Book's pattern: only the export links them.
  writeBin(as.raw(1:50), file.path(dir, "media", "IMG_0001.jpg"))
  writeBin(as.raw(1:50), file.path(dir, "media", "IMG_0002.jpg"))
  writeLines(c("plot_name,trait,value,timestamp,person,location,number,attached_photo",
               "T1_G1_1_1,RootPhoto,IMG_0001.jpg,2026-05-13 04:50:36.000-05:00,jdoe,,1,",
               "T1_G2_1_1,RootPhoto,IMG_0002.jpg,2026-05-13 04:52:10.000-05:00,jdoe,,1,"),
             file.path(dir, "AYT_database.csv"))
  capture_msgs(fb <- read_fieldbook(dir))
  fake <- fake_image_server()
  con <- structure(list(url = "https://bb.example.org", token = "TOKEN123"), class = "breedbase_connection")
  httr2::with_mocked_responses(fake$mock, {
    capture_msgs(res <- save_breedbase_images(fb, con, trials = "T1", confirm = FALSE))
    expect_equal(res$status, c("saved", "saved"))
    units <- vapply(fake$state$images, `[[`, "", "observationUnitDbId")
    expect_setequal(units, c("11", "13"))
    expect_true(all(vapply(fake$state$images, function(im) identical(unlist(im$descriptiveOntologyTerms), "77"),
                           logical(1))))
  })
})

test_that("photos: a photo list (stock_name, file_name) links the files of a zip to plots and accessions", {
  skip_if_not_installed("httr2")
  old <- options(breedtools.retry_pause = 0)
  on.exit(options(old), add = TRUE)
  dir <- file.path(tempfile("list_"), "pics")
  dir.create(dir, recursive = TRUE)
  for (n in c("IMG_0001.jpg", "IMG_0002.JPG", "IMG_0003.jpg", "IMG_0004.jpg")) writeBin(as.raw(1:50), file.path(dir, n))
  zip_file <- tempfile(fileext = ".zip")
  withr::with_dir(dirname(dir), utils::zip(zip_file, "pics", flags = "-rq"))
  xlsx <- test_path("fixtures", "photo_list.xlsx")   # stock_name, file_name; no trait column
  fake <- fake_image_server()
  con <- structure(list(url = "https://bb.example.org", token = "TOKEN123"), class = "breedbase_connection")
  httr2::with_mocked_responses(fake$mock, {
    out <- paste(capture_msgs(dry <- save_breedbase_images(zip_file, con, map = xlsx, dry_run = TRUE)), collapse = "\n")
    expect_match(out, "1 stock name is an accession", fixed = TRUE)
    expect_match(out, "IMG_9999.jpg", fixed = TRUE)
    expect_match(out, "stock 'NOPE' not found", fixed = TRUE)
    expect_match(out, "IMG_0004.jpg", fixed = TRUE)
    st <- stats::setNames(dry$status, paste(basename(dry$file), dry$plot_name))
    expect_equal(unname(st[c("IMG_0001.jpg T1_G1_1_1", "IMG_0002.JPG TMEB419", "IMG_0001.jpg TMEB419",
                             "IMG_0003.jpg NOPE", "IMG_9999.jpg T1_G2_1_1")]),
                 c("to save", "to save", "to save", "no plot", "no file"))
    expect_equal(dry$status[basename(dry$file) == "IMG_0004.jpg"], "not in list")
    expect_length(fake$state$images, 0)

    capture_msgs(res <- save_breedbase_images(zip_file, con, map = xlsx, confirm = FALSE))
    expect_equal(sum(res$status == "saved"), 3)
    units <- vapply(fake$state$images, `[[`, "", "observationUnitDbId")
    expect_equal(sort(unname(units)), c("11", "900", "900"))
  })
  # Without a connection, the list alone is read.
  capture_msgs(off <- save_breedbase_images(zip_file, map = xlsx, dry_run = TRUE))
  expect_equal(off$plot_name[basename(off$file) == "IMG_0002.JPG"], "TMEB419")
})

test_that("photos: names with spaces or other signs are not sent, with a new name to use", {
  skip_if_not_installed("httr2")
  # Letters of any alphabet are fine; spaces and signs are not.
  ok <- c("IMG_0001.jpg", "a-b.c.png", "ra\u00edz.jpg", "\u0424\u043e\u0442\u043e_1.jpg", "\u6839_\u5199\u771f.jpg")
  bad <- c("IMG 0002.jpg", "x(1).jpg", "o'k.jpg", "a,b;c!.jpg", "p[1]{2}.jpg", "q\"r.jpg", "a\u00a0b.jpg", "p#1%.jpg")
  expect_true(all(bb_image_name_ok(ok)))
  expect_false(any(bb_image_name_ok(bad)))
  expect_false(bb_image_name_ok("\xd4\xee\xf2\xee.jpg"))               # not UTF-8 (old Windows zip)
  expect_equal(bb_image_safe_name(c("IMG 0001.jpg", "x (1).jpg", "o'k.JPG", "\u0424\u043e\u0442\u043e (2).jpg")),
               c("IMG_0001.jpg", "x_1.jpg", "o_k.JPG", "\u0424\u043e\u0442\u043e_2.jpg"))
  expect_equal(bb_image_bad_chars("IMG (1).jpg"), "space '(' ')'")
  expect_equal(bb_image_bad_chars("a,b;c!.jpg"), "',' ';' '!'")

  old <- options(breedtools.retry_pause = 0)
  on.exit(options(old), add = TRUE)
  dir <- tempfile("bad_")
  dir.create(dir)
  for (n in c("IMG_0001.jpg", "IMG 0002.jpg", "IMG (3).jpg")) writeBin(as.raw(1:50), file.path(dir, n))
  map <- data.frame(stock_name = c("T1_G1_1_1", "T1_G1_1_12", "T1_G2_1_1"),
                    file_name = c("IMG_0001.jpg", "IMG 0002.jpg", "IMG (3).jpg"))
  fake <- fake_image_server()
  con <- structure(list(url = "https://bb.example.org", token = "TOKEN123"), class = "breedbase_connection")
  httr2::with_mocked_responses(fake$mock, {
    out <- paste(capture_msgs(dry <- save_breedbase_images(dir, con, map = map, dry_run = TRUE)), collapse = "\n")
    expect_match(out, "2 photo names have spaces or characters that are not allowed", fixed = TRUE)
    expect_match(out, "'IMG 0002.jpg' -> IMG_0002.jpg   (space)", fixed = TRUE)
    expect_match(out, "-> IMG_3.jpg   (space '(' ')')", fixed = TRUE)
    expect_match(out, "NOT READY: 2 photo names have", fixed = TRUE)
    expect_equal(dry$status[match(c("IMG_0001.jpg", "IMG 0002.jpg", "IMG (3).jpg"), basename(dry$file))],
                 c("to save", "bad name", "bad name"))
    capture_msgs(res <- save_breedbase_images(dir, con, map = map, confirm = FALSE))
    expect_equal(sum(res$status == "saved"), 1)
    expect_length(fake$state$images, 1)
  })
  capture_msgs(off <- save_breedbase_images(dir, map = map, dry_run = TRUE))
  expect_equal(sum(off$status == "bad name"), 2)
})
