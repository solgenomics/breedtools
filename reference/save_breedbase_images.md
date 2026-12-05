# Save photos to Breedbase

Uploads photos (for example those taken with Field Book) to the plots or
plants of Breedbase trials. Give a folder, a zip file (such as a Field
Book export) or the photo files; each photo is linked to its plot by its
file name and, when the name includes it, to its trait.

## Usage

``` r
save_breedbase_images(
  images,
  con = NULL,
  trials = NULL,
  traits = TRUE,
  tag = NULL,
  dry_run = FALSE,
  confirm = interactive(),
  map = NULL
)
```

## Arguments

- images:

  A folder (searched with its subfolders), zip file(s), photo files, a
  data frame with columns `file` and `plot_name` (and optionally
  `trait`), or data from
  [`read_fieldbook()`](https://solgenomics.github.io/breedtools/reference/read_fieldbook.md),
  whose photos are linked to the plot and trait of the export (no names
  are read from the files). JPEG, PNG and GIF files are uploaded.

- con:

  A connection from
  [`breedbase_login()`](https://solgenomics.github.io/breedtools/reference/breedbase_login.md).
  Without it (and `dry_run = TRUE`), the photos found and the plot and
  trait read from each file name are returned, without contacting a
  server.

- trials:

  Optional Breedbase trial names the photos belong to (recommended:
  matching is exact and needs one request per trial).

- traits:

  Logical. Link each photo to the trait in its file name when that trait
  exists in Breedbase (photo traits that do not exist are reported and
  the photo is saved on the plot alone).

- tag:

  Optional tag added to every photo (e.g. the trial or the season), to
  find the photos later on Breedbase's image search.

- dry_run:

  Logical. Match the photos and check what is already stored, but upload
  nothing.

- confirm:

  Logical. Ask before uploading (default in interactive sessions).

- map:

  Optional photo list: an Excel (`.xlsx`, `.xls`) or CSV file, or a data
  frame, with one row per photo and these columns (names in the first
  row; for Excel, the first sheet is read):

  - `stock_name` (required): the plot, plant or accession, exactly as
    named in Breedbase. Looked up among plots and plants, then
    accessions. Also accepted as `plot_name`, `stock` or
    `accession_name`.

  - `file_name` (required): the photo's file name in `images`, with or
    without its extension; case is ignored, and a folder path before the
    name is ignored. Also accepted as `file`, `filename`, `image` or
    `photo`.

  - `trait` (optional): a Breedbase trait to link the photo to; leave it
    out or empty to save the photo on the stock only.

## Value

Invisibly, a tibble with one row per photo: `file`, `plot_name` (the
plot or stock), `trait`, `status` (`"saved"`, `"already saved"`,
`"no plot"` (no plot or stock of that name), `"not a photo"`,
`"repeated"`, `"bad name"` (spaces or signs that are not allowed in the
file name), `"not in list"` (a file of `images` that `map` does not
name), `"no file"` (a `map` row whose file is not in `images`),
`"failed"`, or in a dry run `"to save"`) and `image_db_id`.

## Details

Field Book names photos `<plot>_<trait>_<n>_<time>.jpg` (older versions
`<plot>_<time>.jpg`). With `trials`, the plot and plant names of those
trials are read once and each file is matched to the longest name its
file name starts with, so plot names with `_` (as made by
[`save_breedbase()`](https://solgenomics.github.io/breedtools/reference/save_breedbase.md))
are matched correctly. Without `trials`, the names are looked up in
Breedbase. A data frame with columns `file` and `plot_name` (and
optionally `trait`) gives the links directly.

A photo list gives the links too, like Breedbase's `load_images.pl`:
give the zip file (or folder) of photos in `images` and an Excel or CSV
file in `map` with columns `stock_name` and `file_name` (and optionally
`trait`). Each photo is saved on the stock of its row: a plot, plant or
accession that must already be in Breedbase. A file listed twice with
two stocks is saved on both.

Photo file names may not have spaces, quotes (single, double or
backtick), round, square or curly brackets, a backslash, or any of
`, ; ! < > | & $ * ? # % / : ^ + =`. Breedbase passes the name to its
image tools, database and image links, where these break the upload.
Letters of any alphabet (accented, Cyrillic, Chinese, Japanese...),
numbers, `_`, `-` and `.` are fine. Photos with other names are not
sent; each is listed with a suggested new name.

Photos already in Breedbase for the same plot and file name are not sent
again, so an upload that was cut off can be run again and continues
where it stopped. A photo whose record exists but whose file did not
arrive is sent again.

## How the upload works

The records of the photos are created in groups of 50
(`options(breedtools.image_batch = ...)`), then the files are sent 4 at
a time (`options(breedtools.max_connections = ...)`), while Breedbase
makes the image sizes of the earlier ones. A file the server was too
slow for is sent again at the end. Finally the photos of the plots are
read back to check that every file arrived.

## Examples

``` r
# Read plots and traits from Field Book photo names (no server needed):
dir <- file.path(tempdir(), "photos")
dir.create(dir, showWarnings = FALSE)
invisible(file.create(file.path(dir, c("AYT_2026_Ibadan_G1_1_1_RootPhoto_1_2026-05-13-04-50-36.jpg",
                             "AYT_2026_Ibadan_G2_1_1_2026-05-13-04-52-10.jpg"))))
save_breedbase_images(dir, dry_run = TRUE)
#> Dry run without a connection: plots and traits read from the file names.

if (FALSE) { # \dontrun{
con <- breedbase_login("https://cassava-test.sgn.cornell.edu", "jdoe")
save_breedbase_images("FieldBook_export.zip", con, trials = "AYT_2026_Ibadan",
                      tag = "AYT_2026", dry_run = TRUE)
save_breedbase_images("FieldBook_export.zip", con, trials = "AYT_2026_Ibadan",
                      tag = "AYT_2026")

# A photo list (columns stock_name, file_name) and a zip of the photos:
save_breedbase_images("photos.zip", con, map = "photo_list.xlsx", dry_run = TRUE)
save_breedbase_images("photos.zip", con, map = "photo_list.xlsx")
} # }
```
