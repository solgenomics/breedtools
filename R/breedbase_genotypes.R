#' Save genotyping data (VCF or DArTseq) to Breedbase
#'
#' Creates the genotyping project and the genotyping protocol and loads the
#' genotypes of a VCF file or a DArTseq SNP report, in one call. Run it
#' first with `dry_run = TRUE`: the file is read and every name is checked
#' (samples, project, protocol, program, location and species), all
#' problems are listed together, and nothing is written.
#'
#' A DArTseq SNP report (1-row or 2-row format, as sent by DArT) is turned
#' into a VCF file: the marker is `<CloneID>_<SNP position>`, REF and ALT
#' come from the `SNP` column (e.g. `20:A>G`), and the chromosome and
#' position from the `Chrom_*` and `ChromPosSnp_*` columns when the report
#' has them. Genotype codes of the 1-row format are 0 (reference
#' homozygote), 1 (SNP homozygote), 2 (heterozygote) and `-` (missing); in
#' the 2-row format, the presence of the reference and SNP alleles.
#' `vcf_out` keeps the converted file.
#'
#' @section Sample names:
#' Each sample (VCF column, or DArT sample column) must be an accession,
#' tissue sample or stock already in Breedbase (`sample_type`). Names
#' written `<tissue sample>|||<accession>`, as in plates made in Breedbase,
#' are checked by the part before `|||`, as Breedbase does. Rename samples
#' whose names differ from Breedbase with `rename = c("<name in file>" =
#' "<Breedbase name>")`.
#'
#' @section Large files:
#' Breedbase stores the whole file in one request, so the answer can take a
#' long time: `options(breedtools.genotype_timeout = 7200)` waits longer (in
#' seconds; default 3600). If the connection is cut, the server may still
#' finish: the project is looked for before reporting a failure.
#'
#' @param file A VCF file (`.vcf` or `.vcf.gz`) or a DArTseq SNP report
#'   (`.csv`).
#' @param con A connection from [breedbase_login()]. Without it (and
#'   `dry_run = TRUE`), only the file is read and checked.
#' @param project,protocol Names of the new genotyping project and protocol.
#'   Spaces and special characters are replaced with `"_"`.
#' @param program Breeding program of the project.
#' @param year Year of the project.
#' @param description Description of the project (e.g. the material and the
#'   purpose).
#' @param species Species, exactly as in Breedbase (e.g.
#'   `"Manihot esculenta"`).
#' @param reference_genome Reference genome of the marker positions (e.g.
#'   `"Manihot esculenta v8"`).
#' @param location Breedbase location of the project (needed for a new
#'   project).
#' @param protocol_description Description of the protocol (default: the
#'   project description).
#' @param facility Genotyping facility, as listed by the site (e.g.
#'   `"DArT"`, `"Intertek"`, `"Cornell IGD"`, `"None"`).
#' @param sample_type What the samples are in Breedbase: `"accession"`,
#'   `"tissue_sample"` or `"stocks"`.
#' @param format `"auto"` (from the file), `"vcf"` or `"dart"`.
#' @param rename Optional named vector to rename samples: names are the
#'   sample names in the file, values the Breedbase names.
#' @param igd_numbers Logical. Sample names carry a lab number after `:`
#'   (e.g. `"TMEB419:250060174"`, as in Cornell IGD files); the part before
#'   `:` is the Breedbase name. By default `TRUE` when every sample is
#'   written that way.
#' @param existing Logical. Use the project and protocol when they already
#'   exist (to add samples genotyped with the same markers). By default
#'   names already used stop the save.
#' @param accept_warnings Logical. Store even when Breedbase warns (e.g.
#'   samples that already have genotypes in this protocol).
#' @param vcf_out Optional path to keep the VCF made from a DArTseq report.
#' @param dry_run Logical. Read the file and check every name, but write
#'   nothing.
#' @param confirm Logical. Ask before saving (default in interactive
#'   sessions).
#'
#' @return Invisibly, a list with `project`, `project_db_id`, `protocol`,
#'   `protocol_db_id`, `samples`, `markers`, `checks` (a tibble of the
#'   checks: `what`, `name`, `status`, `note`) and `ready` (`TRUE` when
#'   everything can be saved).
#'
#' @examples
#' vcf <- tempfile(fileext = ".vcf")
#' writeLines(c("##fileformat=VCFv4.2",
#'              paste("#CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT",
#'                    "TMEB419", "IITA-TMS-IBA30572", sep = "\t"),
#'              paste("1", "1000", "S1_1000", "A", "G", ".", "PASS", ".", "GT",
#'                    "0/0", "0/1", sep = "\t")),
#'            vcf)
#' # Read and check the file (no server needed):
#' chk <- save_breedbase_genotypes(vcf, project = "GBS_2026", protocol = "GBS_2026_ApeKI",
#'                                 dry_run = TRUE)
#' chk$samples
#'
#' \dontrun{
#' con <- breedbase_login("https://cassava-test.sgn.cornell.edu", "jdoe")
#' save_breedbase_genotypes("DArTseq_report.csv", con, project = "DArT_2026_IITA",
#'                          protocol = "DArTseq_2026", program = "IITA", year = 2026,
#'                          description = "DArTseq of the 2026 crossing block",
#'                          species = "Manihot esculenta", reference_genome = "Manihot esculenta v8",
#'                          location = "Ibadan", facility = "DArT", sample_type = "accession",
#'                          dry_run = TRUE)
#' }
#'
#' @export
save_breedbase_genotypes <- function(file, con = NULL, project, protocol, program = NULL, year = NULL,
                                     description = NULL, species = NULL, reference_genome = NULL,
                                     location = NULL, protocol_description = description, facility = "None",
                                     sample_type = c("accession", "tissue_sample", "stocks"),
                                     format = c("auto", "vcf", "dart"), rename = NULL, igd_numbers = NULL, existing = FALSE,
                                     accept_warnings = FALSE, vcf_out = NULL, dry_run = FALSE,
                                     confirm = interactive()) {
  sample_type <- match.arg(sample_type)
  format <- match.arg(format)
  if (missing(project) || !is.character(project) || length(project) != 1 || !nzchar(trimws(project))) {
    stop("Give the name of the genotyping `project`.", call. = FALSE)
  }
  if (missing(protocol) || !is.character(protocol) || length(protocol) != 1 || !nzchar(trimws(protocol))) {
    stop("Give the name of the genotyping `protocol`.", call. = FALSE)
  }
  if (!is.null(con) && !inherits(con, "breedbase_connection")) stop("`con` must come from breedbase_login().", call. = FALSE)
  project <- bb_clean_name(trimws(project), "project name")
  protocol <- bb_clean_name(trimws(protocol), "protocol name")

  checks <- list()
  add <- function(what, name, status, note = "") {
    checks[[length(checks) + 1]] <<- tibble::tibble(what = what, name = as.character(name), status = status, note = note)
  }
  bt_say("Reading ", basename(file), "\n", sep = "")
  geno <- bb_read_genotypes(file, format, rename, vcf_out)
  on.exit(if (!identical(geno$path, file) && !identical(geno$path, vcf_out)) unlink(geno$path), add = TRUE)
  bt_say("  [OK]   ", if (geno$format == "dart") paste0("DArTseq ", geno$dart_rows, "-row report") else "VCF",
         ": ", geno$markers, " markers, ", length(geno$samples), " samples\n", sep = "")
  for (p in geno$problems) add("file", basename(file), "FIX", p)
  # As Breedbase: the lab number after ":" (IGD numbers) is dropped, then
  # the accession after "|||".
  if (is.null(igd_numbers)) igd_numbers <- length(geno$samples) > 0 && all(grepl("^[^:]+:[0-9]+$", geno$samples))
  stock_names <- if (isTRUE(igd_numbers)) sub(":.*$", "", geno$samples) else geno$samples
  stock_names <- sub("\\|\\|\\|.*$", "", stock_names)
  if (isTRUE(igd_numbers)) bt_say("  [OK]   sample names carry lab numbers after ':' (igd_numbers = TRUE), e.g. '",
                                  geno$samples[1], "' is '", stock_names[1], "'\n", sep = "")

  if (is.null(con)) {
    if (!isTRUE(dry_run)) stop("`con` is needed to save; use breedbase_login() first, or `dry_run = TRUE`.", call. = FALSE)
    message("Dry run without a connection: only the file was checked.")
    out <- bb_genotype_result(project, NA, protocol, NA, geno, checks)
    bb_print_genotype_checks(out$checks, offline = TRUE)
    return(invisible(out))
  }

  bt_say("Checking names in ", con$url, "\n", sep = "")
  if (identical(bb_web_access(con), "password")) {
    stop("Genotypes are saved through Breedbase's web pages, which this site closes with a web password; ",
         "log in with site_username = \"...\" (see ?breedbase_login).", call. = FALSE)
  }
  # Samples: the same check Breedbase makes when uploading.
  vtype <- c(accession = "accessions", tissue_sample = "tissue_samples", stocks = "stocks")[[sample_type]]
  missing_samples <- bb_list_missing(con, vtype, unique(stock_names))
  if (length(missing_samples)) {
    what_is <- c(accession = "accessions", tissue_sample = "tissue samples", stocks = "stocks")[[sample_type]]
    for (s in missing_samples) add("sample", s, "MISSING", paste0("not ", what_is, " in Breedbase"))
  } else {
    n_s <- length(geno$samples)
    n_u <- length(unique(stock_names))
    add("samples", "", "OK", paste0("all ", n_s, " are ", sub("_", " ", vtype), " in Breedbase",
                                    if (n_u < n_s) paste0(" (", n_u, " different)")))
  }
  # Project and protocol names.
  projects <- bb_genotyping_projects(con)
  project_id <- projects$id[match(project, projects$name)]
  if (is.na(project_id) && !length(bb_list_missing(con, "trials", project))) {
    add("project", project, "TAKEN", "a trial already uses this name: choose another `project`")
  } else if (!is.na(project_id)) {
    if (isTRUE(existing)) add("project", project, "OK", "exists: the genotypes are added to it")
    else add("project", project, "TAKEN", "exists: choose another name, or existing = TRUE to add to it")
  } else {
    add("project", project, "NEW", "will be created")
  }
  protocols <- bb_genotyping_protocols(con)
  protocol_id <- if (is.null(protocols)) NA_character_ else protocols$id[match(protocol, protocols$name)]
  if (is.null(protocols)) {
    add("protocol", protocol, "NOTE", "could not list the protocols of this site to check the name")
  } else if (!is.na(protocol_id)) {
    if (isTRUE(existing)) add("protocol", protocol, "OK", "exists: its markers are used (new markers are refused)")
    else add("protocol", protocol, "TAKEN", "exists: choose another name, or existing = TRUE to add to it")
  } else {
    add("protocol", protocol, "NEW", "will be created")
  }
  new_project <- is.na(project_id)
  new_protocol <- is.na(protocol_id)
  # Details of what is created.
  prog <- NULL
  if (new_project) {
    if (is.null(program)) {
      add("program", "", "FIX", "give the breeding `program` of the new project")
    } else {
      progs <- breedbase_programs(con)
      if (program %in% progs$program) {
        prog <- progs[progs$program == program, , drop = FALSE]
        add("program", program, "OK")
      } else {
        add("program", program, "MISSING", bb_suggest(program, progs$program, otherwise = paste0(
          "not a breeding program; programs: ", paste(utils::head(progs$program, 10), collapse = ", "))))
      }
    }
    if (is.null(year) || is.na(suppressWarnings(as.integer(year)))) add("year", year %||% "", "FIX", "give the `year` of the project")
    if (is.null(description) || !nzchar(trimws(description))) add("description", "", "FIX", "give a `description` of the project")
  }
  loc_id <- NULL
  if (is.null(location) && new_project) {
    # Breedbase cannot create a genotyping project without a location.
    add("location", "", "FIX", "give the `location` of the new project")
  } else if (!is.null(location)) {
    lc <- bb_check_locations(con, location)
    if (lc$status[1] == "OK") {
      loc_id <- lc$location_db_id[1]
      add("location", location, "OK")
    } else {
      add("location", location, "MISSING", if (is.na(lc$suggestion[1])) "not a location" else lc$suggestion[1])
    }
  }
  if (new_protocol) {
    if (is.null(species)) {
      add("species", "", "FIX", "give the `species` of the new protocol, as in Breedbase")
    } else if (!bb_species_exists(con, species)) {
      add("species", species, "MISSING", "not a species in Breedbase (write it exactly as on the site)")
    } else {
      add("species", species, "OK")
    }
    if (is.null(reference_genome) || !nzchar(trimws(reference_genome))) {
      add("reference genome", "", "FIX", "give the `reference_genome` of the marker positions")
    }
  }
  out <- bb_genotype_result(project, project_id, protocol, protocol_id, geno, checks)
  bb_print_genotype_checks(out$checks)
  plan <- sprintf("%d markers of %d samples in %s project '%s' and %s protocol '%s' at %s", geno$markers,
                  length(geno$samples), if (new_project) "new" else "existing", project,
                  if (new_protocol) "new" else "existing", protocol, con$url)
  if (!out$ready) {
    if (isTRUE(dry_run)) return(invisible(out))
    stop("Not saved: fix the problems marked above (run with dry_run = TRUE to check again).", call. = FALSE)
  }
  if (isTRUE(dry_run)) {
    bt_say("Dry run: ready to save ", plan, ". Nothing was written.\n", sep = "")
    return(invisible(out))
  }
  if (isTRUE(confirm)) {
    answer <- readline(sprintf("Save %s? Type 'yes' to continue: ", plan))
    if (!identical(tolower(trimws(answer)), "yes")) {
      message("Nothing was saved.")
      return(invisible(NULL))
    }
  }

  fields <- list(upload_genotype_vcf_observation_type = sample_type,
                 upload_genotype_vcf_include_igd_numbers = if (isTRUE(igd_numbers)) "1" else NULL,
                 upload_genotype_accept_warnings = if (isTRUE(accept_warnings)) "1" else NULL)
  if (new_project) {
    fields <- c(fields, list(upload_genotype_vcf_project_name = project,
                             upload_genotype_vcf_project_description = description,
                             upload_genotype_year_select = as.character(as.integer(year)),
                             upload_genotype_breeding_program_select = prog$program_db_id,
                             upload_genotype_vcf_facility_select = facility,
                             upload_genotype_location_select = loc_id))
  } else {
    fields$upload_genotype_project_id <- project_id
  }
  if (new_protocol) {
    fields <- c(fields, list(upload_genotype_vcf_protocol_name = protocol,
                             upload_genotypes_protocol_description_input = protocol_description %||% description,
                             upload_genotype_vcf_reference_genome_name = reference_genome,
                             upload_genotypes_species_name_input = species,
                             assay_type_select = "GBS"))
  } else {
    fields$upload_genotype_protocol_id <- protocol_id
  }
  fields <- Filter(function(v) !is.null(v) && length(v) == 1 && !is.na(v) && nzchar(as.character(v)), fields)
  mb <- file.size(geno$path) / 1024^2
  bt_say(sprintf("  ...    sending %.1f MB; Breedbase stores the genotypes in this request (it can take a while)\n", mb))
  res <- bb_upload_genotypes(con, fields, geno$path, project)
  out$project_db_id <- res$project_db_id %||% out$project_db_id
  out$protocol_db_id <- res$protocol_db_id %||% out$protocol_db_id
  stored <- bb_protocol_marker_count(con, out$protocol_db_id)
  bt_say("  [OK]   genotypes saved: project '", project, "' (", con$url, "/breeders/trial/", out$project_db_id,
         "), protocol '", protocol, "' (", con$url, "/breeders_toolbox/protocol/", out$protocol_db_id, ")",
         if (!is.na(stored)) paste0(", ", stored, " markers"), "\n", sep = "")
  invisible(out)
}

bb_genotype_result <- function(project, project_id, protocol, protocol_id, geno, checks) {
  checks <- if (length(checks)) dplyr::bind_rows(checks) else
    tibble::tibble(what = character(), name = character(), status = character(), note = character())
  list(project = project, project_db_id = as.character(project_id), protocol = protocol,
       protocol_db_id = as.character(protocol_id), samples = geno$samples, markers = geno$markers,
       checks = checks, ready = !any(checks$status %in% c("FIX", "MISSING", "TAKEN")))
}

bb_print_genotype_checks <- function(checks, offline = FALSE) {
  tag <- c(OK = "[OK]  ", NEW = "[NEW] ", NOTE = "[NOTE]", FIX = "[FIX] ", MISSING = "[FIX] ", TAKEN = "[FIX] ")
  miss <- checks[checks$what == "sample" & checks$status == "MISSING", , drop = FALSE]
  rest <- checks[!(checks$what == "sample" & checks$status == "MISSING"), , drop = FALSE]
  for (i in seq_len(nrow(rest))) {
    bt_say("  ", tag[[rest$status[i]]], " ", rest$what[i], if (nzchar(rest$name[i])) paste0(" '", rest$name[i], "'"),
           if (nzchar(rest$note[i])) paste0(": ", rest$note[i]), "\n", sep = "")
  }
  if (nrow(miss)) {
    kind <- sub("^not (.*) in Breedbase$", "\\1", miss$note[1])
    if (nrow(miss) == 1) kind <- c(accessions = "an accession", `tissue samples` = "a tissue sample", stocks = "a stock")[[kind]]
    bt_say("  [FIX]  ", nrow(miss), " sample", if (nrow(miss) > 1) "s are" else " is", " not ", kind, " in Breedbase: ", paste(utils::head(miss$name, 15), collapse = ", "), if (nrow(miss) > 15) ", ...",
           "\n         Add them, or rename them with rename = c(\"<name in file>\" = \"<Breedbase name>\").\n", sep = "")
  }
  # Missing samples count as one problem.
  bad <- sum(rest$status %in% c("FIX", "MISSING", "TAKEN")) + (nrow(miss) > 0)
  if (bad) {
    bt_say("NOT READY: fix the ", bad, " problem", if (bad > 1) "s", " marked [FIX] above.\n", sep = "")
  } else if (!offline) {
    bt_say("READY: every name was checked and the genotypes can be saved.\n")
  } else {
    bt_say("The file is ready; connect (con = breedbase_login(...)) to check the names in Breedbase.\n")
  }
}

# ---- Reading the file ------------------------------------------------------

# Read a VCF or a DArTseq report. Returns the path of the VCF to send,
# the sample names (renamed), the number of markers, the format and the
# problems found.
bb_read_genotypes <- function(file, format = "auto", rename = NULL, vcf_out = NULL) {
  if (!file.exists(file)) stop("File not found: ", file, call. = FALSE)
  if (format == "auto") {
    format <- if (grepl("\\.vcf(\\.gz)?$", file, ignore.case = TRUE)) "vcf" else if (grepl("\\.csv$", file, ignore.case = TRUE)) "dart" else {
      first <- readLines(file, n = 1, warn = FALSE)
      if (length(first) && startsWith(first, "##fileformat=VCF")) "vcf" else "dart"
    }
  }
  if (!is.null(rename) && (is.null(names(rename)) || any(!nzchar(names(rename))))) {
    stop("`rename` must be a named vector: c(\"<name in file>\" = \"<Breedbase name>\").", call. = FALSE)
  }
  if (format == "vcf") bb_read_vcf(file, rename, vcf_out) else bb_dart_to_vcf(file, rename, vcf_out)
}

bb_rename <- function(x, rename) {
  if (is.null(rename)) return(x)
  hit <- x %in% names(rename)
  x[hit] <- unname(rename[x[hit]])
  x
}

# Check a VCF by reading it in chunks (large files are not loaded whole).
# A gzipped file, or one whose samples are renamed, is written out again.
bb_read_vcf <- function(file, rename = NULL, vcf_out = NULL) {
  problems <- character(0)
  rewrite <- grepl("\\.gz$", file, ignore.case = TRUE) || !is.null(rename)
  path <- if (rewrite) vcf_out %||% tempfile("breedtools_genotypes_", fileext = ".vcf") else file
  con_in <- if (grepl("\\.gz$", file, ignore.case = TRUE)) gzfile(file, "r") else file(file, "r")
  on.exit(close(con_in), add = TRUE)
  con_out <- NULL
  if (rewrite) {
    con_out <- file(path, "w")
    on.exit(close(con_out), add = TRUE)
  }
  samples <- NULL
  n_cols <- NA_integer_
  markers <- 0L
  ids <- character(0)
  bad_cols <- 0L
  checked_gt <- FALSE
  repeat {
    lines <- readLines(con_in, n = 20000, warn = FALSE)
    if (!length(lines)) break
    if (is.null(samples)) {
      h <- which(startsWith(lines, "#CHROM"))
      if (!length(h) && !all(startsWith(lines, "##"))) stop("This is not a VCF file: no '#CHROM' header line.", call. = FALSE)
      if (length(h)) {
        head_cols <- strsplit(lines[h[1]], "\t", fixed = TRUE)[[1]]
        if (length(head_cols) < 10 || !identical(head_cols[9], "FORMAT")) {
          stop("The '#CHROM' line must be tab-separated, with FORMAT as the 9th column and then the samples.", call. = FALSE)
        }
        samples <- bb_rename(head_cols[-(1:9)], rename)
        head_cols[-(1:9)] <- samples
        lines[h[1]] <- paste(head_cols, collapse = "\t")
        n_cols <- length(head_cols)
        body <- lines[-seq_len(h[1])]
      } else {
        body <- character(0)
      }
    } else {
      body <- lines
    }
    if (length(body)) {
      body <- body[nzchar(body)]
      if (!checked_gt && length(body)) {
        fmt <- strsplit(body[1], "\t", fixed = TRUE)[[1]][9]
        if (is.na(fmt) || !"GT" %in% strsplit(fmt, ":", fixed = TRUE)[[1]]) {
          problems <- c(problems, "the FORMAT column has no GT field (genotype calls are needed)")
        }
        checked_gt <- TRUE
      }
      # Columns are counted on a sample of each chunk (lines can be long).
      probe <- body[unique(round(seq(1, length(body), length.out = min(length(body), 200))))]
      nf <- lengths(regmatches(probe, gregexpr("\t", probe, fixed = TRUE))) + 1L
      bad_cols <- bad_cols + sum(nf != n_cols)
      f <- regmatches(body, regexec("^([^\t]*)\t([^\t]*)\t([^\t]*)\t", body))
      id <- vapply(f, function(m) if (length(m) < 4) NA_character_ else if (m[4] == ".") paste0(m[2], "_", m[3]) else m[4], "")
      ids <- c(ids, id)
      markers <- markers + length(body)
    }
    if (rewrite) writeLines(lines, con_out)
  }
  if (is.null(samples)) stop("This is not a VCF file: no '#CHROM' header line.", call. = FALSE)
  if (!validUTF8(paste(samples, collapse = ""))) problems <- c(problems, "sample names are not valid UTF-8 text")
  if (!markers) problems <- c(problems, "the file has no markers")
  if (bad_cols) problems <- c(problems, "some marker lines do not have one column per sample")
  dup_m <- unique(ids[duplicated(ids)])
  if (length(dup_m)) problems <- c(problems, paste0(length(dup_m), " marker names are repeated, e.g. ", dup_m[1]))
  dup_s <- unique(samples[duplicated(samples)])
  if (length(dup_s)) problems <- c(problems, paste0("repeated sample names: ", paste(utils::head(dup_s, 5), collapse = ", ")))
  list(path = path, samples = samples, markers = markers, format = "vcf", problems = problems)
}

# DArTseq SNP report (1-row or 2-row) to VCF.
bb_dart_to_vcf <- function(file, rename = NULL, vcf_out = NULL) {
  raw <- utils::read.csv(file, header = FALSE, colClasses = "character", check.names = FALSE,
                         na.strings = character(0), strip.white = TRUE)
  star <- 0L
  while (star < nrow(raw) && identical(raw[star + 1L, 1], "*")) star <- star + 1L
  header <- as.character(raw[star + 1L, ])
  data <- raw[-seq_len(star + 1L), , drop = FALSE]
  names(data) <- header
  need <- c("CloneID", "SNP")
  if (!all(need %in% header)) {
    stop("This does not look like a DArTseq SNP report: columns ", paste(setdiff(need, header), collapse = " and "),
         " are missing.", call. = FALSE)
  }
  # Sample columns: those with plate information in the rows marked "*"
  # (the marker columns hold "*" there); without those rows, the columns
  # after the last marker column.
  if (star > 0) {
    is_sample <- as.character(raw[1, ]) != "*" & nzchar(header)
  } else {
    meta <- grepl(paste0("^(AlleleID|CloneID|AlleleSequence|TrimmedSequence|SNP|SnpPosition|CallRate|OneRatio|",
                         "PIC|AvgPIC|AvgCount|FreqHom|FreqHets|RepAvg|Chrom|AlnCnt|AlnEvalue|Strand|SeqDiff|",
                         "ClusterTempIndex|AlleleCount|ClusterConsensus|Allele|Trimmed)"), header)
    last <- max(which(meta))
    is_sample <- seq_along(header) > last & nzchar(header)
  }
  samples <- bb_rename(header[is_sample], rename)
  g <- as.matrix(data[, is_sample, drop = FALSE])
  snp <- data$SNP
  two_row <- any(!nzchar(snp)) && sum(!nzchar(snp)) == sum(nzchar(snp))
  problems <- character(0)
  if (two_row) {
    ref_row <- which(!nzchar(snp))
    alt_row <- ref_row + 1L
    if (any(alt_row > nrow(data)) || any(data$CloneID[ref_row] != data$CloneID[alt_row])) {
      stop("2-row DArTseq report: each reference row must be followed by its SNP row (same CloneID).", call. = FALSE)
    }
    r <- g[ref_row, , drop = FALSE]
    a <- g[alt_row, , drop = FALSE]
    gt <- matrix("./.", nrow(r), ncol(r))
    gt[r == "1" & a == "0"] <- "0/0"
    gt[r == "0" & a == "1"] <- "1/1"
    gt[r == "1" & a == "1"] <- "0/1"
    keep <- alt_row
  } else {
    gt <- matrix("./.", nrow(g), ncol(g))
    gt[g == "0"] <- "0/0"
    gt[g == "1"] <- "1/1"
    gt[g == "2"] <- "0/1"
    keep <- seq_len(nrow(data))
  }
  d <- data[keep, , drop = FALSE]
  m <- regmatches(d$SNP, regexec("^([0-9]+):([ACGTN])>([ACGTN])$", d$SNP))
  ok <- lengths(m) == 4
  if (any(!ok)) problems <- c(problems, paste0(sum(!ok), " rows have a SNP not written like '20:A>G' and are left out"))
  snp_pos <- vapply(m, function(x) if (length(x) == 4) x[2] else NA_character_, "")
  ref <- vapply(m, function(x) if (length(x) == 4) x[3] else NA_character_, "")
  alt <- vapply(m, function(x) if (length(x) == 4) x[4] else NA_character_, "")
  chrom_col <- grep("^Chrom_", header, value = TRUE)[1]
  pos_col <- grep("^ChromPos(Snp)?_", header, value = TRUE)[1]
  chrom <- if (!is.na(chrom_col)) d[[chrom_col]] else rep("", nrow(d))
  pos <- if (!is.na(pos_col)) d[[pos_col]] else rep("", nrow(d))
  chrom[!nzchar(chrom) | is.na(chrom)] <- "UN"
  pos[!grepl("^[0-9]+$", pos)] <- "0"
  id <- paste0(d$CloneID, "_", snp_pos)
  vcf_body <- paste(chrom, pos, id, ref, alt, ".", "PASS", ".", "GT",
                    apply(gt, 1, paste, collapse = "\t"), sep = "\t")[ok]
  path <- vcf_out %||% tempfile("breedtools_dart_", fileext = ".vcf")
  writeLines(c("##fileformat=VCFv4.2",
               paste0("##source=breedtools DArTseq ", if (two_row) "2" else "1", "-row report ", basename(file)),
               "##FORMAT=<ID=GT,Number=1,Type=String,Description=\"Genotype\">",
               paste(c("#CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT", samples), collapse = "\t"),
               vcf_body), path)
  if (!length(samples)) problems <- c(problems, "no sample columns were found")
  dup_m <- unique(id[ok][duplicated(id[ok])])
  if (length(dup_m)) problems <- c(problems, paste0(length(dup_m), " marker names are repeated, e.g. ", dup_m[1]))
  dup_s <- unique(samples[duplicated(samples)])
  if (length(dup_s)) problems <- c(problems, paste0("repeated sample names: ", paste(utils::head(dup_s, 5), collapse = ", ")))
  list(path = path, samples = samples, markers = sum(ok), format = "dart", dart_rows = if (two_row) 2L else 1L,
       problems = problems)
}

# ---- Breedbase calls -------------------------------------------------------

# Names Breedbase does not know as `type` (its list validation: accessions,
# tissue_samples, stocks, trials, species, ...), checked a few thousand at
# a time.
bb_list_missing <- function(con, type, names) {
  names <- unique(as.character(names))
  if (!length(names)) return(character(0))
  out <- character(0)
  for (chunk in split(names, ceiling(seq_along(names) / 2000))) {
    body <- bb_ajax_post(con, "list/validate/temp", list(type = type, items = chunk),
                         what = paste("check the", type), json = "items")
    out <- c(out, as.character(unlist(body$missing)))
  }
  intersect(names, out)
}

# The species is in Breedbase (exact name, as the upload needs it).
bb_species_exists <- function(con, species) {
  body <- bb_ajax_get(con, "organism/verify_name", query = list(species_name = species),
                      what = "check the species", allow_error = TRUE)
  identical(as.character(body$success %||% ""), "1")
}

# Name and id of the links "<a href=\"/.../<id>\">name</a>" in the first
# column of a DataTables answer.
bb_links <- function(rows, kind) {
  cells <- vapply(rows, function(r) as.character(unlist(r)[1] %||% ""), "")
  pat <- paste0("/", kind, "/([0-9]+)[^>]*>([^<]*)<")
  m <- regmatches(cells, regexec(pat, cells))
  ok <- lengths(m) == 3
  data.frame(id = vapply(m[ok], `[`, "", 2), name = trimws(vapply(m[ok], `[`, "", 3)), stringsAsFactors = FALSE)
}

bb_genotyping_projects <- function(con) {
  body <- bb_ajax_get(con, "ajax/genotyping_data_project/search", what = "list the genotyping projects")
  bb_links(body$data %||% list(), "trial")
}

# NULL when the site does not answer the listing.
bb_genotyping_protocols <- function(con) {
  body <- tryCatch(bb_ajax_get(con, "ajax/genotyping_data/protocols", what = "list the genotyping protocols"),
                   breedbase_error = function(e) NULL)
  if (is.null(body)) return(NULL)
  bb_links(body$data %||% list(), "protocol")
}

bb_protocol_marker_count <- function(con, protocol_id) {
  if (is.null(protocol_id) || is.na(protocol_id)) return(NA_integer_)
  body <- tryCatch(bb_ajax_get(con, "ajax/genotyping_protocol/num_markers", query = list(protocol_ids = protocol_id),
                               what = "count the markers of the protocol"),
                   breedbase_error = function(e) NULL)
  n <- suppressWarnings(as.integer(unlist(body$data)[1]))
  if (length(n)) n else NA_integer_
}

# Upload the VCF with the project and protocol fields. Breedbase checks the
# file first and answers {error/error_string, missing_stocks}, {warning,
# warning_groups} (nothing stored) or {success, project_id, nd_protocol_id}.
bb_upload_genotypes <- function(con, fields, path, project) {
  if (!requireNamespace("curl", quietly = TRUE)) stop("Uploading needs the 'curl' package.", call. = FALSE)
  old <- options(breedtools.breedbase_timeout = max(getOption("breedtools.breedbase_timeout", 300),
                                                    getOption("breedtools.genotype_timeout", 3600)))
  on.exit(options(old), add = TRUE)
  parts <- c(lapply(fields, as.character), list(sgn_session_id = con$token,
                                                upload_genotype_vcf_file_input = curl::form_file(path, type = "text/plain")))
  req <- do.call(httr2::req_body_multipart, c(list(bb_ajax_request(con, "ajax/genotype/upload")), parts))
  body <- tryCatch(bb_perform(req, what = "save the genotypes"), breedbase_error = function(e) e)
  if (inherits(body, "breedbase_error")) {
    if (!isTRUE(body$busy)) stop(body)
    # Cut off: the server may still be storing. Look for the project.
    wait <- getOption("breedtools.write_wait", 20)
    checks <- getOption("breedtools.genotype_checks", 30)
    bt_say("  ...    no answer in time; checking whether Breedbase stored the genotypes\n")
    for (k in seq_len(checks)) {
      Sys.sleep(wait)
      p <- tryCatch(bb_genotyping_projects(con), breedbase_error = function(e) NULL)
      id <- if (is.null(p)) NA else p$id[match(project, p$name)]
      if (!is.na(id)) {
        bt_say("  ...    confirmed: project '", project, "' is there\n", sep = "")
        prot <- tryCatch(bb_ajax_get(con, "ajax/genotyping_project/protocols", query = list(genotyping_project_id = id),
                                     what = "read the protocol of the project"), breedbase_error = function(e) NULL)
        return(list(project_db_id = id,
                    protocol_db_id = as.character(unlist(lapply(prot$data, `[[`, "protocol_id"))[1] %||% NA)))
      }
      bt_say(sprintf("  ...    not there yet (check %d of %d)\n", k, checks))
    }
    stop("Could not confirm that the genotypes were saved: the server did not answer in time. Look for project '",
         project, "' on the site before trying again.", call. = FALSE)
  }
  err <- c(unlist(body[["error"]]), unlist(body[["error_string"]]))
  if (length(err)) {
    miss <- unlist(body$missing_stocks)
    stop("Breedbase did not save the genotypes: ", gsub("<br\\s*/?>", " ", gsub("<(?!br)[^>]+>", "", paste(err, collapse = "; "), perl = TRUE)),
         if (length(miss)) paste0(" Missing samples: ", paste(utils::head(miss, 15), collapse = ", "),
                                  if (length(miss) > 15) ", ..."), call. = FALSE)
  }
  if (!is.null(body[["warning"]])) {
    groups <- body$warning_groups
    what <- if (length(groups)) paste(vapply(groups, function(g) paste0(g$title, " (", g$count, ")"), ""), collapse = "; ")
            else gsub("<[^>]+>", " ", paste(unlist(body$warning), collapse = "; "))
    stop("Breedbase warns and stored nothing: ", what, ". Check, then use accept_warnings = TRUE to store anyway.",
         call. = FALSE)
  }
  list(project_db_id = as.character(body$project_id %||% NA), protocol_db_id = as.character(body$nd_protocol_id %||% NA))
}
