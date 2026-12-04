# Read a Field Book export for upload to Breedbase

Reads the data exported by the Field Book Android app (a `.csv` file,
the exported `.zip`, or a folder) and returns its observations, one row
per value, ready for
[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md),
with the photos linked to their plots and traits, ready for
[`save_breedbase_images()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_images.md):

## Usage

``` r
read_fieldbook(file, plot = NULL, traits = NULL, photo_dir = NULL)
```

## Arguments

- file:

  A Field Book export: `.csv` file(s), a `.zip` file or a folder holding
  them.

- plot:

  Name of the plot column. By default `plot_name` or, when there is only
  one identifier column, that column.

- traits:

  Optional trait names to keep (all by default). For a table export,
  these are the trait columns.

- photo_dir:

  Optional folder(s) where the photo files are, searched with their
  subfolders, in addition to the zip or folder of `file`.

## Value

A tibble of class `fieldbook_data` with one row per value: `plot_name`,
`trait`, `value`, `timestamp`, `person` and `number` (`NA` when the
export does not have them). `attr(x, "photos")` is a tibble of the
photos found (`file`, `plot_name`, `trait`, `timestamp`),
`attr(x, "missing_photos")` the photo names of the export whose files
were not found, and `attr(x, "format")` the export format (`"database"`
or `"table"`).

## Details

    fb <- read_fieldbook("AYT_2026_Ibadan_export.zip")
    save_breedbase_phenotypes(fb, con, dry_run = TRUE)
    save_breedbase_images(fb, con, trials = "AYT_2026_Ibadan", dry_run = TRUE)

## Export formats

Field Book exports in two formats; both are read.

- Database (recommended):

  One row per observation with its `trait`, `value`, `timestamp`,
  `person` and repeat `number`. Repeated measurements are kept, told
  apart by their timestamps.

- Table:

  One row per plot and one column per trait. Holds one value per plot
  and trait, so repeated measurements are lost; it has no timestamps.

When a zip or folder holds both, the database file is read. Choose "all
imported columns" or the unique identifier when exporting; the plot
column is `plot_name` (as made by
[`phenotype_template()`](https://solgenomics.github.io/breedtools/reference/phenotype_template.md))
or, when the export has only one identifier column, that column.

In a table export the trait columns are every column except the plot and
the design columns of
[`phenotype_template()`](https://solgenomics.github.io/breedtools/reference/phenotype_template.md)
(`trial_name`, `accession`, `plot_number`, `block`, `rep`, `row`, `col`,
`is_check`). If the field file had other columns, give the traits with
`traits`. Table columns carry Field Book's trait alias; keep it equal to
the Breedbase name.

## Values

Empty cells and Field Book's `NA` (not available) are left out, so
nothing is sent for them. Timestamps such as
`2026-08-05 11:52:45.379-05:00` are given as `2026-08-05 11:52:45`, the
local time of the measurement. Categorical traits are exported with
their label by default;
[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md)
sends the value Breedbase expects (e.g. `"1"` for the category `1=low`).

## Photos

Values of photo traits are file names. They are taken out of the
observations and linked to the plot and trait of their row, as are
photos attached to other observations (database export,
`attached_photo`). The files are found by name in the zip or folder read
(export with "bundle media data") or in `photo_dir`, e.g. the
`plot_data` folder copied from the device. Because the export names the
plot and trait of each photo, nothing has to be read from the file
names. Audio and video values are left out.

## See also

[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md),
[`save_breedbase_images()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_images.md),
[`phenotype_template()`](https://solgenomics.github.io/breedtools/reference/phenotype_template.md)
and
[`breedbase_trait_template()`](https://solgenomics.github.io/breedtools/reference/breedbase_trait_template.md)
for the files imported into Field Book.

## Examples

``` r
f <- tempfile(fileext = ".csv")
writeLines(c(
  "plot_name,trait,value,timestamp,person,location,number,attached_photo",
  "AYT_1,fresh root yield,25.4,2026-08-05 11:52:45.379-05:00,jdoe,,1,",
  "AYT_1,fresh root yield,26.1,2026-08-06 09:10:00.000-05:00,jdoe,,2,",
  "AYT_2,fresh root yield,NA,2026-08-05 11:53:00.000-05:00,jdoe,,1,"
), f)
fb <- read_fieldbook(f)
#> Field Book database export: 2 values of 1 trait on 1 plots
fb
#> Field Book database export: 2 values of 1 trait on 1 plots; 0 photos
#> # A tibble: 2 × 6
#>   plot_name trait            value timestamp           person number
#>   <chr>     <chr>            <chr> <chr>               <chr>  <chr> 
#> 1 AYT_1     fresh root yield 25.4  2026-08-05 11:52:45 jdoe   1     
#> 2 AYT_1     fresh root yield 26.1  2026-08-06 09:10:00 jdoe   2     
save_breedbase_phenotypes(fb, dry_run = TRUE)
#> Dry run without a connection: returning the observations that would be sent.
#> # A tibble: 2 × 4
#>   plot_name trait            value timestamp          
#>   <chr>     <chr>            <chr> <chr>              
#> 1 AYT_1     fresh root yield 25.4  2026-08-05 11:52:45
#> 2 AYT_1     fresh root yield 26.1  2026-08-06 09:10:00
```
