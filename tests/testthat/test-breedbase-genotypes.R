write_test_vcf <- function(samples = c("ACC1", "ACC2", "ACC3"), markers = 3, path = tempfile(fileext = ".vcf")) {
  body <- vapply(seq_len(markers), function(i) {
    paste(c("1", 1000 * i, paste0("S1_", 1000 * i), "A", "G", ".", "PASS", ".", "GT",
            rep(c("0/0", "0/1", "1/1"), length.out = length(samples))), collapse = "\t")
  }, "")
  writeLines(c("##fileformat=VCFv4.2",
               paste(c("#CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT", samples), collapse = "\t"),
               body), path)
  path
}

test_that("VCF files are read in chunks and checked; samples can be renamed", {
  vcf <- write_test_vcf(markers = 5)
  g <- bb_read_genotypes(vcf)
  expect_equal(g$format, "vcf")
  expect_equal(g$samples, c("ACC1", "ACC2", "ACC3"))
  expect_equal(g$markers, 5)
  expect_length(g$problems, 0)
  expect_identical(g$path, vcf)                       # sent as it is

  r <- bb_read_genotypes(vcf, rename = c(ACC2 = "TMEB419"))
  expect_equal(r$samples, c("ACC1", "TMEB419", "ACC3"))
  expect_true(any(grepl("TMEB419", readLines(r$path, n = 2))))

  gz <- tempfile(fileext = ".vcf.gz")
  con <- gzfile(gz, "w"); writeLines(readLines(vcf), con); close(con)
  z <- bb_read_genotypes(gz)
  expect_equal(z$markers, 5)
  expect_false(grepl("\\.gz$", z$path))

  bad <- tempfile(fileext = ".vcf")
  lines <- readLines(vcf)
  writeLines(c(lines, lines[3], sub("GT", "DS", lines[4])), bad)
  b <- bb_read_genotypes(bad)
  expect_true(any(grepl("marker names are repeated", b$problems)))
  dup <- write_test_vcf(samples = c("A", "A", "B"))
  expect_true(any(grepl("repeated sample names: A", bb_read_genotypes(dup)$problems)))
  expect_error(bb_read_genotypes(tempfile()), "File not found")

  out <- capture_msgs(chk <- save_breedbase_genotypes(vcf, project = "GBS 2026", protocol = "GBS_2026", dry_run = TRUE))
  expect_equal(chk$project, "GBS_2026")
  expect_equal(chk$markers, 5)
  expect_true(chk$ready)
  expect_error(save_breedbase_genotypes(vcf, project = "P", protocol = "Q"), "`con` is needed")
})

test_that("DArTseq 1-row and 2-row reports become VCF", {
  one <- tempfile(fileext = ".csv")
  writeLines(c(
    "*,*,*,*,*,*,*,PLATE1,PLATE1,PLATE1",
    "*,*,*,*,*,*,*,A01,B01,C01",
    "AlleleID,CloneID,AlleleSequence,SNP,SnpPosition,Chrom_Cassava_v61,ChromPosSnp_Cassava_v61,TMEB419,IBA30572,TMS_X|||ACC9",
    "100001|F|0-20:A>G-20:A>G,100001,ACGT,20:A>G,20,Chromosome01,123456,0,1,2",
    "100002|F|0-5:C>T-5:C>T,100002,ACGT,5:C>T,5,,,-,0,1"
  ), one)
  g <- bb_read_genotypes(one)
  expect_equal(g$format, "dart")
  expect_equal(g$dart_rows, 1L)
  expect_equal(g$samples, c("TMEB419", "IBA30572", "TMS_X|||ACC9"))
  v <- readLines(g$path)
  rec <- strsplit(v[!startsWith(v, "#")], "\t")
  expect_equal(rec[[1]][1:5], c("Chromosome01", "123456", "100001_20", "A", "G"))
  expect_equal(rec[[1]][10:12], c("0/0", "1/1", "0/1"))
  expect_equal(rec[[2]][1:3], c("UN", "0", "100002_5"))
  expect_equal(rec[[2]][10:12], c("./.", "0/0", "1/1"))
  # The converted VCF is read back like any VCF.
  expect_equal(bb_read_genotypes(g$path, format = "vcf")$markers, 2)

  two <- tempfile(fileext = ".csv")
  writeLines(c(
    "AlleleID,CloneID,AlleleSequence,SNP,SnpPosition,CallRate,S1,S2,S3,S4",
    "100001|F|0,100001,ACGT,,20,1,1,0,1,-",
    "100001|F|0-20:A>G-20:A>G,100001,ACGT,20:A>G,20,1,0,1,1,-"
  ), two)
  keep <- tempfile(fileext = ".vcf")
  h <- bb_read_genotypes(two, vcf_out = keep)
  expect_equal(h$dart_rows, 2L)
  expect_identical(h$path, keep)
  rec <- strsplit(readLines(keep)[5], "\t")[[1]]
  expect_equal(rec[10:13], c("0/0", "1/1", "0/1", "./."))
  expect_error(bb_read_genotypes(write_test_vcf(), format = "dart"), "DArTseq SNP report")
})

fake_genotype_server <- function() {
  state <- new.env()
  state$accessions <- c("ACC1", "ACC2", "ACC3", "TMEB419")
  state$trials <- c("AYT_2026")
  state$species <- "Manihot esculenta"
  state$projects <- list(list(id = "70", name = "GBS_2025"))
  state$protocols <- list(list(id = "8", name = "GBS_2025_ApeKI"))
  state$uploads <- list()
  state$answer <- "success"
  ok <- function(data) httr2::response_json(200, body = list(metadata = list(pagination = list(totalPages = 1), status = list()),
                                                               result = list(data = data)))
  mock <- function(req) {
    url <- httr2::url_parse(req$url)
    path <- sub("^/", "", url$path)
    if (path == "brapi/v2/programs") return(ok(list(list(programName = "IITA", programDbId = "134"))))
    if (path == "brapi/v2/locations") return(ok(list(list(locationName = "Ibadan", locationDbId = "5", countryName = "Nigeria"))))
    if (path == "ajax/breeder/check_status") return(httr2::response_json(200, body = list(ok = 1)))
    if (path == "list/validate/temp") {
      form <- lapply(req$body$data, function(x) utils::URLdecode(as.character(x)))
      items <- jsonlite::fromJSON(form$items)
      known <- switch(form$type, accessions = state$accessions, trials = c(state$trials, vapply(state$projects, `[[`, "", "name")),
                      species = state$species, character(0))
      return(httr2::response_json(200, body = list(missing = as.list(setdiff(items, known)),
                                                   existing = as.list(intersect(items, known)))))
    }
    if (path == "ajax/genotyping_data_project/search") {
      return(httr2::response_json(200, body = list(data = lapply(state$projects, function(p) {
        list(sprintf("<a href=\"/breeders_toolbox/trial/%s\">%s</a>", p$id, p$name), "SNP", "desc")
      }))))
    }
    if (path == "ajax/genotyping_data/protocols") {
      return(httr2::response_json(200, body = list(data = lapply(state$protocols, function(p) {
        list(sprintf("<a href=\"/breeders_toolbox/protocol/%s\">%s</a>", p$id, p$name), "", 100)
      }))))
    }
    if (path == "organism/verify_name") {
      sp <- url$query$species_name
      return(httr2::response_json(200, body = if (sp %in% state$species) list(success = "1") else
        list(error = paste("Species name", sp, "not found."))))
    }
    if (path == "ajax/genotyping_protocol/num_markers") return(httr2::response_json(200, body = list(data = 5)))
    if (path == "ajax/genotype/upload") {
      fields <- lapply(req$body$data, function(x) if (inherits(x, "form_file")) x else as.character(x))
      fields$vcf_head <- readLines(fields$upload_genotype_vcf_file_input$path, n = 2)
      state$uploads[[length(state$uploads) + 1]] <- fields
      if (state$answer == "warning" && is.null(fields$upload_genotype_accept_warnings)) {
        return(httr2::response_json(200, body = list(warning = "x", warning_groups = list(list(
          title = "Accessions with genotypes already stored for this protocol", count = 2, messages = list())))))
      }
      if (state$answer == "error") {
        return(httr2::response_json(200, body = list(error_string = "missing <b>stocks</b>", missing_stocks = list("ZZZ"))))
      }
      state$projects[[length(state$projects) + 1]] <- list(id = "71", name = fields$upload_genotype_vcf_project_name %||% "?")
      return(httr2::response_json(200, body = list(success = 1, project_id = 71, nd_protocol_id = 9)))
    }
    httr2::response_json(404, body = list(error = paste("unknown", path)))
  }
  list(mock = mock, state = state)
}

test_that("genotypes: dry run checks every name; the save creates project and protocol in one call", {
  skip_if_not_installed("httr2")
  vcf <- write_test_vcf(samples = c("ACC1", "ACC2", "ACC3", "DART_77", "XX9"), markers = 5)
  fake <- fake_genotype_server()
  con <- structure(list(url = "https://bb.example.org", token = "TOKEN123"), class = "breedbase_connection")
  args <- list(vcf, con, project = "GBS_2026", protocol = "GBS_2026_ApeKI", program = "IITA", year = 2026,
               description = "GBS of the 2026 crossing block", species = "Manihot esculenta",
               reference_genome = "Manihot esculenta v8", location = "Ibadan", facility = "Cornell IGD")
  httr2::with_mocked_responses(fake$mock, {
    out <- capture_msgs(chk <- do.call(save_breedbase_genotypes, c(args, dry_run = TRUE)))
    expect_false(chk$ready)
    expect_true(any(grepl("2 samples are not accessions in Breedbase: DART_77, XX9", out)))
    expect_true(any(grepl("^NOT READY", out)))
    expect_length(fake$state$uploads, 0)
    # Not ready: a save stops before writing.
    expect_error(capture_msgs(do.call(save_breedbase_genotypes, c(args, confirm = FALSE))), "fix the problems")
    expect_length(fake$state$uploads, 0)

    # Renamed samples, names already used, a missing program, species and location.
    ren <- c(DART_77 = "TMEB419", XX9 = "ACC3")
    out <- capture_msgs(chk <- do.call(save_breedbase_genotypes, modifyList(args, list(
      project = "GBS_2025", protocol = "GBS_2025_ApeKI", program = "IIAT", species = "Manihot esculentum",
      location = "Ibadam", rename = ren, dry_run = TRUE))))
    expect_true(any(grepl("repeated sample names: ACC3", out)))
    expect_true(any(grepl("project 'GBS_2025': exists", out)))
    expect_true(any(grepl("protocol 'GBS_2025_ApeKI': exists", out)))
    expect_true(any(grepl("location 'Ibadam'", out)))
    # New names: the program and species are needed, and checked.
    out <- capture_msgs(do.call(save_breedbase_genotypes, modifyList(args, list(
      program = "IIAT", species = "Manihot esculentum", rename = ren, dry_run = TRUE))))
    expect_true(any(grepl("program 'IIAT': not a breeding program; programs: IITA", out)))
    expect_true(any(grepl("species 'Manihot esculentum': not a species", out)))
    chk2 <- suppressMessages(capture_msgs(save_breedbase_genotypes(vcf, con, project = "AYT_2026", protocol = "P1",
                                                                   rename = ren, dry_run = TRUE)))
    expect_true(any(grepl("a trial already uses this name", chk2)))
    expect_true(any(grepl("give the breeding `program`", chk2)))
    expect_true(any(grepl("give the `location` of the new project", chk2)))

    # Ready: dry run, then the save.
    ren <- c(DART_77 = "TMEB419", XX9 = "ACC3")
    vcf2 <- write_test_vcf(samples = c("ACC1", "ACC2", "DART_77"), markers = 5)
    args$rename <- ren
    args[[1]] <- vcf2
    out <- capture_msgs(chk <- do.call(save_breedbase_genotypes, c(args, dry_run = TRUE)))
    expect_true(chk$ready)
    expect_true(any(grepl("^READY", out)))
    expect_true(any(grepl("Dry run: ready to save 5 markers of 3 samples in new project 'GBS_2026'", out)))
    out <- capture_msgs(res <- do.call(save_breedbase_genotypes, c(args, confirm = FALSE)))
    expect_equal(res$project_db_id, "71")
    expect_equal(res$protocol_db_id, "9")
    up <- fake$state$uploads[[1]]
    expect_equal(up$upload_genotype_vcf_project_name, "GBS_2026")
    expect_equal(up$upload_genotype_vcf_protocol_name, "GBS_2026_ApeKI")
    expect_equal(up$upload_genotype_breeding_program_select, "134")
    expect_equal(up$upload_genotype_location_select, "5")
    expect_equal(up$upload_genotype_vcf_observation_type, "accession")
    expect_equal(up$upload_genotypes_species_name_input, "Manihot esculenta")
    expect_equal(up$sgn_session_id, "TOKEN123")
    expect_null(up$upload_genotype_project_id)
    expect_null(up$upload_genotype_add_new_accessions)
    expect_true(any(grepl("TMEB419", up$vcf_head)))
    expect_true(any(grepl("genotypes saved.*5 markers", out)))

    # Existing project and protocol, with Breedbase's warnings.
    fake$state$answer <- "warning"
    ex <- modifyList(args, list(project = "GBS_2025", protocol = "GBS_2025_ApeKI", existing = TRUE, confirm = FALSE))
    expect_error(capture_msgs(do.call(save_breedbase_genotypes, ex)),
                 "warns and stored nothing: Accessions with genotypes already stored for this protocol \\(2\\)")
    up <- fake$state$uploads[[length(fake$state$uploads)]]
    expect_equal(up$upload_genotype_project_id, "70")
    expect_equal(up$upload_genotype_protocol_id, "8")
    expect_null(up$upload_genotype_vcf_protocol_name)
    capture_msgs(do.call(save_breedbase_genotypes, c(ex, accept_warnings = TRUE)))
    expect_equal(fake$state$uploads[[length(fake$state$uploads)]]$upload_genotype_accept_warnings, "1")

    fake$state$answer <- "error"
    expect_error(capture_msgs(do.call(save_breedbase_genotypes, c(modifyList(args, list(project = "GBS_2027")),
                                                                  confirm = FALSE))),
                 "did not save the genotypes: missing stocks Missing samples: ZZZ")
  })
})
