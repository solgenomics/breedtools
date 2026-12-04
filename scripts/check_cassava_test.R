# =============================================================================
# breedtools: live check of the Field Book workflow on cassava-test
#
# Runs the offline Field Book round trip against a real Breedbase test
# server, so the parts built from Breedbase's source code are confirmed on
# the server itself:
#
#   1. log in and check program, location and accessions
#   2. save a small test trial (8 plots, named BT_TEST_<date_time>)
#   3. make the Field Book field and trait files
#   4. simulate a Field Book export (Database format, a Table format file,
#      photos in a zip), as the app writes it
#   5. read it with read_fieldbook()
#   6. save values through the upload page (via = "web"), read them back
#   7. save again: nothing must be written (timestamps match what is stored)
#   8. values without timestamps (Table export)
#   9. a repeated measurement (second timestamp)
#  10. optional: replace a value (overwrite = TRUE; needs a curator account)
#  11. optional: a post-composed trait
#  12. photos linked to their plots and traits
#  13. summary: [OK] / [FAIL] for every check
#
# Every step prints [OK] or [FAIL]; a failing step does not stop the later
# ones (except the login and the trial). Send the summary at the end, and
# the [FAIL] lines with their messages, when something fails.
#
# The test trial stays in cassava-test (delete it from its trial page when
# done). Run with:
#   Rscript scripts/check_cassava_test.R      (asks for the password)
# or section by section in RStudio.
# =============================================================================


# ---- 0. Settings: edit these ------------------------------------------------

devtools::load_all("~/Documents/codeR/breedtools")   # or library(breedtools)

url           <- "https://cassava-test.sgn.cornell.edu"
username      <- "your_username"
site_username <- NULL          # the web password user, if the site asks for one
program       <- "IITA"        # a breeding program you can write to
location      <- "Ibadan"
# Four accessions that exist on cassava-test; the first is the check.
accessions    <- c("TMEB419", "IITA-TMS-IBA30572", "IITA-TMS-IBA961632", "IITA-TMS-IBA980581")
# Numeric traits that exist on cassava-test.
trait_a       <- "fresh root yield"
trait_b       <- "dry matter content percentage"
# Optional: a categorical trait (value=label categories) and a photo trait
# that exist on cassava-test, or NULL to skip.
trait_cat     <- NULL
trait_photo   <- NULL
# Optional: an existing post-composed trait, e.g.
# "dry matter content percentage|month 6", or NULL to skip.
trait_comp    <- NULL
# TRUE if your account is a curator: also checks replacing a stored value.
curator       <- FALSE

out_dir <- file.path(tempdir(), "breedtools_cassava_test")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


# ---- Helpers ----------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

results <- data.frame(step = character(), check = character(), ok = logical(), note = character())
check <- function(step, what, ok, note = "") {
  ok <- isTRUE(ok)
  cat(if (ok) "[OK]   " else "[FAIL] ", step, ": ", what, if (!ok && nzchar(note)) paste0("\n         ", note), "\n", sep = "")
  results[nrow(results) + 1, ] <<- list(step, what, ok, note)
  invisible(ok)
}
# Runs a step; an error is recorded as a failed check and the script goes on.
step <- function(name, expr) {
  cat("\n==== ", name, " ====\n", sep = "")
  tryCatch(force(expr), error = function(e) check(name, "ran without error", FALSE, conditionMessage(e)))
  invisible(NULL)
}
# The messages of an expression, as text (breedtools reports through message()).
messages_of <- function(expr) {
  msgs <- character()
  value <- withCallingHandlers(expr, message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  cat(paste(msgs, collapse = ""))
  list(value = value, text = paste(msgs, collapse = ""))
}
fb_time <- function(t) paste0(format(t, "%Y-%m-%d %H:%M:%OS3"), "-05:00")   # as Field Book writes it


# ---- 1. Login and names ---------------------------------------------------

cat("==== 1. Login ====\n")
con <- breedbase_login(url, username, site_username = site_username)
print(con)
chk <- breedbase_check(con, accessions = accessions, location = location, program = program)
check("1. login", "program, location and accessions exist", attr(chk, "ok"))
check("1. login", "website reachable (needed by the upload page)",
      !identical(breedtools:::bb_web_access(con), "password"),
      "set site_username if this fails")


# ---- 2. A small test trial --------------------------------------------------

cat("\n==== 2. Test trial ====\n")
trial_name <- paste0("BT_TEST_", format(Sys.time(), "%Y%m%d_%H%M%S"))
book <- data.frame(plots = c(101:104, 201:204), block = rep(1:2, each = 4),
                   genotype = c(accessions, rev(accessions)))
design <- as_breedbase_design(book, design_type = "RCBD", checks = accessions[1])
saved <- save_breedbase(design, con, program = program, trial_name = trial_name, year = 2026,
                        location = location, description = "breedtools live check (safe to delete)",
                        confirm = FALSE)
check("2. trial", paste0("trial '", trial_name, "' saved with 8 plots"), identical(as.integer(saved$plots_found), 8L))


# ---- 3. Field Book files ----------------------------------------------------

field_file <- file.path(out_dir, paste0(trial_name, ".csv"))
traits_all <- c(trait_a, trait_b, trait_cat, trait_photo)
step("3. Field Book files", {
  field <- phenotype_template(design, trial_name, location = location, output_file = field_file)
  check("3. files", "field CSV written with the 8 plot names", file.exists(field_file) && nrow(field) == 8)
  fmt <- if (!is.null(trait_photo)) stats::setNames("photo", trait_photo) else NULL
  trt <- breedbase_trait_template(con, traits_all, format = fmt,
                                  output_file = file.path(out_dir, "traits.trt"))
  print(trt)
  check("3. files", "trait file made from Breedbase definitions", nrow(trt) == length(traits_all))
  check("3. files", paste0("'", trait_a, "' is numeric"), trt$format[1] == "numeric")
  if (!is.null(trait_cat)) check("3. files", paste0("'", trait_cat, "' is categorical"),
                                 trt$format[trt$trait == trait_cat] == "categorical")
})
field <- read.csv(field_file, check.names = FALSE, colClasses = "character")
plots <- field$plot_name


# ---- 4. A simulated Field Book export ---------------------------------------

# Database format: trait_a with timestamps (plot 1 NA), photo values for two
# plots; a separate Table format file for trait_b (no timestamps).
set.seed(1)
t0 <- as.POSIXct("2026-08-05 10:00:00", tz = "UTC")
yield <- round(runif(8, 15, 35), 1)
db <- data.frame(plot_name = plots, trait = trait_a, value = as.character(yield),
                 timestamp = fb_time(t0 + 60 * seq_along(plots)), person = username, location = "",
                 number = "1", attached_photo = "", attached_video = "", attached_audio = "",
                 device_name = "breedtools-test", check.names = FALSE)
db$value[1] <- "NA"                                  # Field Book's "not available"
photo_dir <- file.path(out_dir, "export", trial_name, "photos")
dir.create(photo_dir, recursive = TRUE, showWarnings = FALSE)
photo_trait <- trait_photo %||% "photo"
photo_names <- paste0(plots[2:3], "_", photo_trait, "_1_", format(t0, "%Y-%m-%d-%H-%M-%S"), ".jpg")
for (k in seq_along(photo_names)) {
  ok <- tryCatch({
    grDevices::jpeg(file.path(photo_dir, photo_names[k]), width = 200, height = 150,
                    type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))
    graphics::plot.new(); graphics::text(0.5, 0.5, plots[k + 1]); grDevices::dev.off(); TRUE
  }, error = function(e) FALSE)
  if (!ok) stop("Could not write a JPEG test photo on this computer.")
}
db <- rbind(db, data.frame(plot_name = plots[2:3], trait = photo_trait, value = photo_names,
                           timestamp = fb_time(t0 + 3600), person = username, location = "", number = "1",
                           attached_photo = "", attached_video = "", attached_audio = "",
                           device_name = "breedtools-test", check.names = FALSE))
if (!is.null(trait_cat)) {
  # Category labels, as Field Book exports them by default.
  rec <- attr(breedtools:::bb_find_variables(con, trait_cat), "records")[[1]]
  labels <- vapply(rec$scale$validValues$categories, function(c) as.character(c$label %||% c$value), "")
  db <- rbind(db, data.frame(plot_name = plots, trait = trait_cat, value = rep(labels, length.out = 8),
                             timestamp = fb_time(t0 + 7200 + seq_along(plots)), person = username,
                             location = "", number = "1", attached_photo = "", attached_video = "",
                             attached_audio = "", device_name = "breedtools-test", check.names = FALSE))
}
write.csv(db, file.path(out_dir, "export", paste0("2026-08-07-10-00-00_", trial_name, "_database.csv")),
          row.names = FALSE, na = "")
zip_file <- file.path(out_dir, paste0(trial_name, "_export.zip"))
unlink(zip_file)
withr::with_dir(file.path(out_dir, "export"), utils::zip(zip_file, list.files(".", recursive = TRUE), flags = "-q"))

dm <- round(runif(8, 25, 40), 1)
table_file <- file.path(out_dir, paste0(trial_name, "_table.csv"))
tab <- field
tab[[trait_b]] <- as.character(dm)
write.csv(tab, table_file, row.names = FALSE, na = "")


# ---- 5. Read the export -----------------------------------------------------

step("5. read_fieldbook", {
  fb <- read_fieldbook(zip_file)
  print(fb)
  check("5. read", "database format read from the zip", identical(attr(fb, "format"), "database"))
  check("5. read", "7 values of the numeric trait (NA left out)", sum(fb$trait == trait_a) == 7)
  check("5. read", "timestamps given as YYYY-MM-DD HH:MM:SS",
        all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$", fb$timestamp)))
  check("5. read", "2 photos found and linked to their plots",
        nrow(attr(fb, "photos")) == 2 && setequal(attr(fb, "photos")$plot_name, plots[2:3]))
})


# ---- 6. Save through the upload page and read back --------------------------

step("6. save (web)", {
  traits_saved <- c(trait_a, trait_cat)
  dry <- messages_of(save_breedbase_phenotypes(fb, con, traits = traits_saved, dry_run = TRUE))
  check("6. save", "dry run passes the checks", grepl("Dry run: everything is ready", dry$text))
  res <- messages_of(save_breedbase_phenotypes(fb, con, traits = traits_saved, confirm = FALSE))$value
  print(res)
  check("6. save", "upload page accepted the Field Book file (verify + store)", !is.null(res))
  check("6. save", "every value read back after saving", all(res$values_found >= res$values_sent))
  back <- breedbase_phenotypes(con, trial_name, trait_a)
  got <- back[[trait_a]][match(plots, back$plot_name)]
  check("6. save", "values read back equal the values sent",
        isTRUE(all.equal(got[-1], yield[-1])) && is.na(got[1]))
  if (!is.null(trait_cat)) {
    check("6. save", "category labels stored as category values", res$values_found[res$trait == trait_cat] == 8)
  }
})


# ---- 7. Save again: nothing is written --------------------------------------

step("7. save again", {
  again <- messages_of(save_breedbase_phenotypes(fb, con, traits = trait_a, confirm = FALSE))
  check("7. again", "nothing written (stored timestamps match the ones sent)",
        grepl("Nothing to write", again$text),
        "if this fails, Breedbase changed the timestamps: send the messages above")
})


# ---- 8. Values without timestamps (Table export) ----------------------------

step("8. table export", {
  fb_tab <- read_fieldbook(table_file)
  check("8. table", "table format read, no timestamps", identical(attr(fb_tab, "format"), "table") &&
          all(is.na(fb_tab$timestamp)))
  res <- messages_of(save_breedbase_phenotypes(fb_tab, con, traits = trait_b, confirm = FALSE))$value
  check("8. table", "values without timestamps stored", all(res$values_found >= res$values_sent))
  back <- breedbase_phenotypes(con, trial_name, trait_b)
  check("8. table", "values read back equal the values sent",
        isTRUE(all.equal(back[[trait_b]][match(plots, back$plot_name)], dm)))
})


# ---- 9. A repeated measurement ----------------------------------------------

step("9. repeated measurement", {
  rep2 <- data.frame(plot_name = plots[2], trait = trait_a, value = as.character(yield[2] + 2),
                     timestamp = format(t0 + 86400, "%Y-%m-%d %H:%M:%S"))
  out <- messages_of(save_breedbase_phenotypes(rep2, con, trait = "trait", value = "value",
                                               timestamp = "timestamp", confirm = FALSE))
  check("9. repeat", "second measurement (new timestamp) stored", grepl("1 new values", out$text))
  back <- breedbase_phenotypes(con, trial_name, trait_a)
  got <- back[[trait_a]][back$plot_name == plots[2]]
  check("9. repeat", "both measurements kept (the mean is read back)",
        isTRUE(all.equal(got, yield[2] + 1)),
        paste("read", got, "expected", yield[2] + 1,
              "- if it equals the second value, Breedbase replaced the first (trait is 'single')"))
})


# ---- 10. Replace a value (curators) -----------------------------------------

if (curator) step("10. overwrite", {
  sheet <- data.frame(plot_name = plots[3], v = "99", check.names = FALSE)
  names(sheet)[2] <- trait_b
  res <- messages_of(save_breedbase_phenotypes(sheet, con, overwrite = TRUE, confirm = FALSE))$value
  check("10. overwrite", "stored value replaced", res$replaced == 1 && res$values_found == 1)
  back <- breedbase_phenotypes(con, trial_name, trait_b)
  check("10. overwrite", "new value read back", isTRUE(back[[trait_b]][back$plot_name == plots[3]] == 99))
})


# ---- 11. A post-composed trait ----------------------------------------------

if (!is.null(trait_comp)) step("11. composed trait", {
  sheet <- data.frame(plot_name = plots, v = as.character(dm + 1), check.names = FALSE)
  names(sheet)[2] <- trait_comp
  res <- messages_of(save_breedbase_phenotypes(sheet, con, confirm = FALSE))$value
  check("11. composed", "values of the post-composed trait stored", all(res$values_found == 8))
  back <- breedbase_phenotypes(con, trial_name, trait_comp)
  check("11. composed", "read back by its name",
        isTRUE(all.equal(back[[trait_comp]][match(plots, back$plot_name)], dm + 1)))
})


# ---- 12. Photos ---------------------------------------------------------------

step("12. photos", {
  dry <- messages_of(save_breedbase_images(fb, con, trials = trial_name, dry_run = TRUE))$value
  check("12. photos", "dry run: both photos have a plot", all(dry$status == "to save"))
  res <- messages_of(save_breedbase_images(fb, con, trials = trial_name, tag = "breedtools_test", confirm = FALSE))$value
  print(res)
  check("12. photos", "both photos saved and read back", sum(res$status == "saved") == 2)
  again <- messages_of(save_breedbase_images(fb, con, trials = trial_name, confirm = FALSE))$value
  check("12. photos", "saving again sends nothing", all(again$status == "already saved"))
})


# ---- 13. Summary --------------------------------------------------------------

cat("\n==== Summary ====\n")
cat(sum(results$ok), "of", nrow(results), "checks passed on", url, "\n")
if (any(!results$ok)) {
  cat("\nFailed:\n")
  failed <- results[!results$ok, ]
  for (i in seq_len(nrow(failed))) cat("  [FAIL] ", failed$step[i], ": ", failed$check[i],
                                       if (nzchar(failed$note[i])) paste0("\n         ", failed$note[i]), "\n", sep = "")
}
cat("\nTest trial: ", trial_name, " (delete it from its trial page on ", url, ")\n", sep = "")
cat("Files written to: ", out_dir, "\n", sep = "")
