# Save genotyping data (VCF or DArTseq) to Breedbase

Creates the genotyping project and the genotyping protocol and loads the
genotypes of a VCF file or a DArTseq SNP report, in one call. Run it
first with `dry_run = TRUE`: the file is read and every name is checked
(samples, project, protocol, program, location and species), all
problems are listed together, and nothing is written.

## Usage

``` r
save_breedbase_genotypes(
  file,
  con = NULL,
  project,
  protocol,
  program = NULL,
  year = NULL,
  description = NULL,
  species = NULL,
  reference_genome = NULL,
  location = NULL,
  protocol_description = description,
  facility = "None",
  sample_type = c("accession", "tissue_sample", "stocks"),
  format = c("auto", "vcf", "dart"),
  rename = NULL,
  igd_numbers = NULL,
  existing = FALSE,
  accept_warnings = FALSE,
  vcf_out = NULL,
  dry_run = FALSE,
  confirm = interactive()
)
```

## Arguments

- file:

  A VCF file (`.vcf` or `.vcf.gz`) or a DArTseq SNP report (`.csv`).

- con:

  A connection from
  [`breedbase_login()`](https://solgenomics.github.io/breedtools/reference/breedbase_login.md).
  Without it (and `dry_run = TRUE`), only the file is read and checked.

- project, protocol:

  Names of the new genotyping project and protocol. Spaces and special
  characters are replaced with `"_"`.

- program:

  Breeding program of the project.

- year:

  Year of the project.

- description:

  Description of the project (e.g. the material and the purpose).

- species:

  Species, exactly as in Breedbase (e.g. `"Manihot esculenta"`).

- reference_genome:

  Reference genome of the marker positions (e.g.
  `"Manihot esculenta v8"`).

- location:

  Breedbase location of the project (needed for a new project).

- protocol_description:

  Description of the protocol (default: the project description).

- facility:

  Genotyping facility, as listed by the site (e.g. `"DArT"`,
  `"Intertek"`, `"Cornell IGD"`, `"None"`).

- sample_type:

  What the samples are in Breedbase: `"accession"`, `"tissue_sample"` or
  `"stocks"`.

- format:

  `"auto"` (from the file), `"vcf"` or `"dart"`.

- rename:

  Optional named vector to rename samples: names are the sample names in
  the file, values the Breedbase names.

- igd_numbers:

  Logical. Sample names carry a lab number after `:` (e.g.
  `"TMEB419:250060174"`, as in Cornell IGD files); the part before `:`
  is the Breedbase name. By default `TRUE` when every sample is written
  that way.

- existing:

  Logical. Use the project and protocol when they already exist (to add
  samples genotyped with the same markers). By default names already
  used stop the save.

- accept_warnings:

  Logical. Store even when Breedbase warns (e.g. samples that already
  have genotypes in this protocol).

- vcf_out:

  Optional path to keep the VCF made from a DArTseq report.

- dry_run:

  Logical. Read the file and check every name, but write nothing.

- confirm:

  Logical. Ask before saving (default in interactive sessions).

## Value

Invisibly, a list with `project`, `project_db_id`, `protocol`,
`protocol_db_id`, `samples`, `markers`, `checks` (a tibble of the
checks: `what`, `name`, `status`, `note`) and `ready` (`TRUE` when
everything can be saved).

## Details

A DArTseq SNP report (1-row or 2-row format, as sent by DArT) is turned
into a VCF file: the marker is `<CloneID>_<SNP position>`, REF and ALT
come from the `SNP` column (e.g. `20:A>G`), and the chromosome and
position from the `Chrom_*` and `ChromPosSnp_*` columns when the report
has them. Genotype codes of the 1-row format are 0 (reference
homozygote), 1 (SNP homozygote), 2 (heterozygote) and `-` (missing); in
the 2-row format, the presence of the reference and SNP alleles.
`vcf_out` keeps the converted file.

## Sample names

Each sample (VCF column, or DArT sample column) must be an accession,
tissue sample or stock already in Breedbase (`sample_type`). Names
written `<tissue sample>|||<accession>`, as in plates made in Breedbase,
are checked by the part before `|||`, as Breedbase does. Rename samples
whose names differ from Breedbase with
`rename = c("<name in file>" = "<Breedbase name>")`.

## Large files

Breedbase stores the whole file in one request, so the answer can take a
long time: `options(breedtools.genotype_timeout = 7200)` waits longer
(in seconds; default 3600). If the connection is cut, the server may
still finish: the project is looked for before reporting a failure.

## Examples

``` r
vcf <- tempfile(fileext = ".vcf")
writeLines(c("##fileformat=VCFv4.2",
             paste("#CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT",
                   "TMEB419", "IITA-TMS-IBA30572", sep = "\t"),
             paste("1", "1000", "S1_1000", "A", "G", ".", "PASS", ".", "GT",
                   "0/0", "0/1", sep = "\t")),
           vcf)
# Read and check the file (no server needed):
chk <- save_breedbase_genotypes(vcf, project = "GBS_2026", protocol = "GBS_2026_ApeKI",
                                dry_run = TRUE)
#> Reading file201a2d2b3ae8.vcf
#>   [OK]   VCF: 1 markers, 2 samples
#> Dry run without a connection: only the file was checked.
#> The file is ready; connect (con = breedbase_login(...)) to check the names in Breedbase.
chk$samples
#> [1] "TMEB419"           "IITA-TMS-IBA30572"

if (FALSE) { # \dontrun{
con <- breedbase_login("https://cassava-test.sgn.cornell.edu", "jdoe")
save_breedbase_genotypes("DArTseq_report.csv", con, project = "DArT_2026_IITA",
                         protocol = "DArTseq_2026", program = "IITA", year = 2026,
                         description = "DArTseq of the 2026 crossing block",
                         species = "Manihot esculenta", reference_genome = "Manihot esculenta v8",
                         location = "Ibadan", facility = "DArT", sample_type = "accession",
                         dry_run = TRUE)
} # }
```
