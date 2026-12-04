# Field Book exports as written by the app (CSVWriter / ExportUtil): the
# database format has the identifier column(s), then trait, value,
# timestamp, person, location, number, attached_* and device_name.
fb_export <- function(dir = tempfile("fb_")) {
  dir.create(file.path(dir, "AYT_2026", "root photo"), recursive = TRUE)
  db <- c(
    "plot_name,trait,value,timestamp,person,location,number,attached_photo,attached_video,attached_audio,device_name",
    "AYT_1,fresh root yield,25.4,2026-08-05 11:52:45.379-05:00,jdoe,,1,,,,Pixel",
    "AYT_1,fresh root yield,26.1,2026-08-06 09:10:00.000-05:00,jdoe,,2,,,,Pixel",
    "AYT_2,fresh root yield,NA,2026-08-05 11:53:00.000-05:00,jdoe,,1,,,,Pixel",
    "AYT_2,dry matter content percentage|month 6,31.5,2026-08-05 11:53:30.000-05:00,jdoe,,1,AYT_2_note_1.jpg,,,Pixel",
    "AYT_1,root photo,AYT_1_root photo_1_2026-08-05-11-54-00.jpg,2026-08-05 11:54:00.000-05:00,jdoe,,1,,,,Pixel",
    "AYT_2,root photo,AYT_2_root photo_1_2026-08-05-11-55-00.jpg,2026-08-05 11:55:00.000-05:00,jdoe,,1,,,,Pixel",
    "AYT_2,voice note,AYT_2_note.m4a,2026-08-05 11:56:00.000-05:00,jdoe,,1,,,,Pixel"
  )
  writeLines(db, file.path(dir, "2026-08-07-10-00-00_AYT_2026_database.csv"))
  writeLines(c("plot_name,trial_name,accession,row,col,fresh root yield,root photo",
               "AYT_1,AYT_2026,G1,1,1,26.1,AYT_1_root photo_1_2026-08-05-11-54-00.jpg",
               "AYT_2,AYT_2026,G2,1,2,,AYT_2_root photo_1_2026-08-05-11-55-00.jpg"),
             file.path(dir, "2026-08-07-10-00-00_AYT_2026_table.csv"))
  for (n in c("AYT_1_root photo_1_2026-08-05-11-54-00.jpg", "AYT_2_root photo_1_2026-08-05-11-55-00.jpg")) {
    writeBin(as.raw(1:50), file.path(dir, "AYT_2026", "root photo", n))
  }
  dir
}

test_that("database exports: repeats kept, NA and media left out, photos linked by the export", {
  dir <- fb_export()
  zip_file <- tempfile(fileext = ".zip")
  withr::with_dir(dir, utils::zip(zip_file, list.files(".", recursive = TRUE), flags = "-q"))
  capture_msgs(fb <- read_fieldbook(zip_file))
  expect_s3_class(fb, "fieldbook_data")
  expect_identical(attr(fb, "format"), "database")
  expect_identical(fb$trait, c("fresh root yield", "fresh root yield", "dry matter content percentage|month 6"))
  expect_identical(fb$timestamp, c("2026-08-05 11:52:45", "2026-08-06 09:10:00", "2026-08-05 11:53:30"))
  expect_identical(fb$number, c("1", "2", "1"))
  photos <- attr(fb, "photos")
  expect_equal(nrow(photos), 2)
  expect_true(all(file.exists(photos$file)))
  expect_identical(photos$plot_name, c("AYT_1", "AYT_2"))
  expect_identical(photos$trait, c("root photo", "root photo"))
  # The attached photo is named in the export but its file is not there.
  expect_identical(attr(fb, "missing_photos"), "AYT_2_note_1.jpg")
  expect_output(print(fb), "3 values of 2 traits on 2 plots; 2 photos \\(1 not found\\)")

  obs <- suppressMessages(save_breedbase_phenotypes(fb, dry_run = TRUE))
  expect_equal(nrow(obs), 3)
  expect_identical(obs$timestamp, fb$timestamp)
  one <- suppressMessages(save_breedbase_phenotypes(fb, traits = "fresh root yield", dry_run = TRUE))
  expect_equal(nrow(one), 2)
  expect_error(save_breedbase_phenotypes(fb, traits = "yield", dry_run = TRUE), "not in the Field Book data")

  # Photos: plots and traits from the export, not from the file names.
  dry <- suppressMessages(save_breedbase_images(fb, dry_run = TRUE))
  expect_identical(dry$plot_name, c("AYT_1", "AYT_2"))
  expect_identical(dry$trait, c("root photo", "root photo"))

  # The attached photo is found in photo_dir.
  extra <- tempfile("device_")
  dir.create(extra)
  writeBin(as.raw(1:10), file.path(extra, "AYT_2_note_1.jpg"))
  capture_msgs(fb2 <- read_fieldbook(zip_file, photo_dir = extra))
  expect_length(attr(fb2, "missing_photos"), 0)
  expect_equal(attr(fb2, "photos")$trait[3], "dry matter content percentage|month 6")
})

test_that("table exports and plot columns", {
  dir <- fb_export()
  table <- list.files(dir, "_table.csv$", full.names = TRUE)
  capture_msgs(fb <- read_fieldbook(table))
  expect_identical(attr(fb, "format"), "table")
  expect_identical(fb$trait, "fresh root yield")      # design columns are not traits; photos moved out
  expect_true(all(is.na(fb$timestamp)))
  expect_equal(nrow(attr(fb, "photos")), 0)            # files are not next to a lone csv
  expect_length(attr(fb, "missing_photos"), 2)
  capture_msgs(fb <- read_fieldbook(table, photo_dir = dir))
  expect_equal(nrow(attr(fb, "photos")), 2)
  obs <- suppressMessages(save_breedbase_phenotypes(fb, dry_run = TRUE))
  expect_true(all(is.na(obs$timestamp)))
  expect_error(suppressMessages(save_breedbase_images(read_fieldbook(table))), "No photo files")

  # A folder with both formats: the database file is read.
  capture_msgs(both <- read_fieldbook(dir))
  expect_identical(attr(both, "format"), "database")

  # Unique-identifier export with another name; unknown plot columns.
  f <- tempfile(fileext = ".csv")
  writeLines(c("plot_id,trait,value,timestamp", "P1,yield,3,2026-08-05 11:52:45.379-05:00"), f)
  capture_msgs(fb <- read_fieldbook(f))
  expect_identical(fb$plot_name, "P1")
  writeLines(c("plot_id,row,yield", "P1,1,3"), f)
  expect_error(read_fieldbook(f), "plot = ")
  capture_msgs(fb <- read_fieldbook(f, plot = "plot_id"))
  expect_identical(fb$trait, "yield")                 # row is a design column
  expect_error(read_fieldbook(tempfile()), "Not found")
})

test_that("Field Book timestamps become Breedbase timestamps", {
  expect_identical(breedtools:::bb_fieldbook_time(c("2026-08-05 11:52:45.379-05:00", "2026-08-05T11:52:45Z",
                                                    "2026-08-05 11:52:45-0500", "", NA, "05/08/2026")),
                   c("2026-08-05 11:52:45", "2026-08-05 11:52:45", "2026-08-05 11:52:45", NA, NA, "05/08/2026"))
})
