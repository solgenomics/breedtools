# Create a Field Book trait file from Breedbase traits

Reads the definitions of existing Breedbase traits (format, allowed
range, categories, description) through BrAPI and writes them as a Field
Book `.trt` file with
[`trait_template()`](https://solgenomics.github.io/breedtools/reference/trait_template.md).
Because the traits are looked up first, a misspelled or unknown name is
reported before any data are collected, and the names in the file are
the ones
[`save_breedbase_phenotypes()`](https://solgenomics.github.io/breedtools/reference/save_breedbase_phenotypes.md)
will find when the observations are uploaded.

## Usage

``` r
breedbase_trait_template(
  con,
  traits,
  format = NULL,
  is_visible = TRUE,
  output_file = NULL
)
```

## Arguments

- con:

  A connection from
  [`breedbase_login()`](https://solgenomics.github.io/breedtools/reference/breedbase_login.md).

- traits:

  Trait names as in Breedbase, with or without the ontology id (e.g.
  `"fresh root yield"` or `"fresh root yield|CO_334:0000013"`). The
  names are written to the file as given.

- format:

  Optional Field Book formats replacing those read from Breedbase: one
  value, one per trait, or a vector named by trait.

- is_visible, output_file:

  As in
  [`trait_template()`](https://solgenomics.github.io/breedtools/reference/trait_template.md).

## Value

The tibble of
[`trait_template()`](https://solgenomics.github.io/breedtools/reference/trait_template.md),
with the Breedbase names (`"name|ONTOLOGY:id"`) in
`attr(result, "breedbase_names")`.

## Post-composed traits

Breedbase post-composed traits (a trait combined with, e.g., a time
point or a tissue) are named by their components joined with `|`, e.g.
`"dry matter content percentage|month 6"` or, with the ontology id,
`"dry matter content percentage|month 6|COMP:0000045"`. Give them like
any other trait. A composed trait usually has no format or range of its
own; it then takes those of its first component (the measured trait).

## Formats

Breedbase scale types map to Field Book formats as follows: numerical
and duration to `"numeric"`; ordinal, nominal and code scales with
categories to `"categorical"` (without categories, `"text"`); date to
`"date"`; text to `"text"`; boolean to `"boolean"`. A trait without a
scale type is `"numeric"`. Use `format` to choose another, e.g.
`"counter"` or `"percent"`. For categories stored as `value=label` (e.g.
`"1=low"`), Field Book records the value Breedbase validates (`"1"`) and
the labels are added to `details`.

## See also

[`trait_template()`](https://solgenomics.github.io/breedtools/reference/trait_template.md)
to write traits without a connection,
[`phenotype_template()`](https://solgenomics.github.io/breedtools/reference/phenotype_template.md)
for the companion field file.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- breedbase_login("https://cassavabase.org", "jdoe")
breedbase_trait_template(con,
  c("fresh root yield", "dry matter content percentage|month 6"),
  output_file = "AYT_traits.trt")
} # }
```
