# Make a dataframe with taxonomic names

Make a dataframe with taxonomic names

## Usage

``` r
ts_make_name_df(taxa)
```

## Arguments

- taxa:

  Character vector; taxon names to be parsed by
  [`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
  (via the internal pure-R parsing engine, `.ts_parse_name_strings()`).
  Missing values not allowed. Must all be unique.

## Value

Dataframe with two columns: `id` and `name`

## Examples

``` r
taxastand:::ts_make_name_df(
  "Foogenus x barspecies var. foosubsp (L.) F. Bar"
)
#>   id                                            name
#> 1  1 Foogenus x barspecies var. foosubsp (L.) F. Bar
```
