# Phenotyping template with the Breedbase plot names of a design

Makes a table with one row per plot, the plot names that
[`save_breedbase()`](https://solgenomics.github.io/breedtools/reference/save_breedbase.md)
gives (or gave) to the plots, the design columns (accession, block, rep,
row, column) and one empty column per trait. Fill it in (in R or in a
spreadsheet) and upload it with
[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md).

## Usage

``` r
phenotype_template(
  design,
  trial_name,
  traits = character(0),
  plot_name_pattern = NULL,
  plot_names = NULL,
  location = NULL,
  output_file = NULL
)
```

## Arguments

- design:

  A design from
  [`augmented_row_column_design()`](https://solgenomics.github.io/breedtools/reference/augmented_row_column_design.md),
  [`augmented_prep_design()`](https://solgenomics.github.io/breedtools/reference/augmented_prep_design.md),
  [`resolvable_row_column_design()`](https://solgenomics.github.io/breedtools/reference/resolvable_row_column_design.md),
  [`as_breedbase_design()`](https://solgenomics.github.io/breedtools/reference/as_breedbase_design.md)
  or
  [`prepare_breedbase_trial()`](https://solgenomics.github.io/breedtools/reference/prepare_breedbase_trial.md).

- trial_name:

  The trial name used when saving the design. For p-rep designs saved as
  one trial per location, the location is added as in
  [`save_breedbase()`](https://solgenomics.github.io/breedtools/reference/save_breedbase.md).
  Can be omitted for a prepared Breedbase trial or a design with plot
  names (see
  [`add_plot_names()`](https://solgenomics.github.io/breedtools/reference/add_plot_names.md)).

- traits:

  Trait names as in Breedbase, e.g. `"fresh root yield"` or
  `"fresh root yield|CO_334:0000013"`. Can be empty (no trait columns).

- plot_name_pattern, plot_names:

  The same plot naming used in
  [`save_breedbase()`](https://solgenomics.github.io/breedtools/reference/save_breedbase.md).
  By default the plot names stored in the design are used, when it has
  them.

- location:

  The Breedbase location of the trial, needed when the plot names are
  made here with the `{location}` field (the default pattern) and the
  design has no stored plot names.

- output_file:

  Optional path to a `.csv` file. The table is written as UTF-8 CSV with
  empty missing cells and no row names, ready to import in Field Book or
  to fill in a spreadsheet.

## Value

A tibble: `plot_name`, `trial_name`, `accession`, `plot_number`,
`block`, `rep`, `row`, `col`, `is_check` and one column per trait. The
table is also returned (invisibly) when `output_file` is supplied.

## Offline collection with Field Book

Export a field file with
`phenotype_template(design, trial_name, location = location, output_file = "field.csv")`.
Leave `traits` empty: the field file describes plots; use
[`breedbase_trait_template()`](https://solgenomics.github.io/breedtools/reference/breedbase_trait_template.md)
(trait definitions read from Breedbase) or
[`trait_template()`](https://solgenomics.github.io/breedtools/reference/trait_template.md)
to make a separate `.trt` file defining measurements. In Field Book,
import the field CSV with `plot_name` as the unique identifier and
`row`/`col` as the primary/secondary identifiers (or
`plot_number`/`accession` for a design without coordinates). Import the
`.trt` in Traits, then collect offline. Export in the Database format
(which keeps repeated measurements), and read the export with
[`read_fieldbook()`](https://solgenomics.github.io/breedtools/reference/read_fieldbook.md);
its result goes to
[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md)
and its photos to
[`save_breedbase_images()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_images.md).
Use trait names recognized by Breedbase; keep `plot_name` unchanged.

## Examples

``` r
rc <- augmented_row_column_design(paste0("G", 1:108), paste0("C", 1:4),
                                  12, 12, 4, 4, n_candidates = 5, seed = 1)
sheet <- phenotype_template(rc, "AYT_2026", location = "Ibadan",
                            traits = c("fresh root yield", "dry matter content percentage"))
head(sheet)
#> # A tibble: 6 × 11
#>   plot_name    trial_name accession plot_number block   rep   row   col is_check
#>   <chr>        <chr>      <chr>           <int> <int> <int> <int> <int> <lgl>   
#> 1 AYT_2026_Ib… AYT_2026   G51                 1     1     1     1     1 FALSE   
#> 2 AYT_2026_Ib… AYT_2026   G64                 2     1     1     1     2 FALSE   
#> 3 AYT_2026_Ib… AYT_2026   G97                 3     1     1     1     3 FALSE   
#> 4 AYT_2026_Ib… AYT_2026   C3                  4     1     1     1     4 TRUE    
#> 5 AYT_2026_Ib… AYT_2026   G8                  5     2     1     1     5 FALSE   
#> 6 AYT_2026_Ib… AYT_2026   C2                  6     2     2     1     6 TRUE    
#> # ℹ 2 more variables: `fresh root yield` <dbl>,
#> #   `dry matter content percentage` <dbl>

# A Field Book field file (plots only; traits go in a .trt file)
path <- tempfile(fileext = ".csv")
phenotype_template(rc, "AYT_2026", location = "Ibadan", output_file = path)
```
