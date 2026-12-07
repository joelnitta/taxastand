# Ranks above species

The ranks that are dropped by default (the `drop_ranks` argument of
[`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md)
and
[`ts_load_ref()`](https://joelnitta.github.io/taxastand/reference/ts_load_ref.md)):
kingdom to genus, and the ranks between them such as subfamily, tribe,
section and series.

## Usage

``` r
ts_ranks_above_species()
```

## Value

Character vector of rank names, in lower case.

## Examples

``` r
ts_ranks_above_species()
#>  [1] "domain"           "superkingdom"     "kingdom"          "subkingdom"      
#>  [5] "infrakingdom"     "superphylum"      "phylum"           "division"        
#>  [9] "subphylum"        "subdivision"      "infraphylum"      "superclass"      
#> [13] "class"            "subclass"         "infraclass"       "subterclass"     
#> [17] "parvclass"        "superorder"       "order"            "suborder"        
#> [21] "infraorder"       "parvorder"        "superfamily"      "epifamily"       
#> [25] "family"           "subfamily"        "infrafamily"      "supertribe"      
#> [29] "tribe"            "subtribe"         "infratribe"       "genus"           
#> [33] "subgenus"         "infragenus"       "section"          "subsection"      
#> [37] "series"           "subseries"        "superspecies"     "species group"   
#> [41] "species subgroup"

# Also drop another rank, e.g., a rank that a database uses above species
c(ts_ranks_above_species(), "cultivar group")
#>  [1] "domain"           "superkingdom"     "kingdom"          "subkingdom"      
#>  [5] "infrakingdom"     "superphylum"      "phylum"           "division"        
#>  [9] "subphylum"        "subdivision"      "infraphylum"      "superclass"      
#> [13] "class"            "subclass"         "infraclass"       "subterclass"     
#> [17] "parvclass"        "superorder"       "order"            "suborder"        
#> [21] "infraorder"       "parvorder"        "superfamily"      "epifamily"       
#> [25] "family"           "subfamily"        "infrafamily"      "supertribe"      
#> [29] "tribe"            "subtribe"         "infratribe"       "genus"           
#> [33] "subgenus"         "infragenus"       "section"          "subsection"      
#> [37] "series"           "subseries"        "superspecies"     "species group"   
#> [41] "species subgroup" "cultivar group"  
```
