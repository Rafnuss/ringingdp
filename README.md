# ringingdp

<!-- badges: start -->
[![R-CMD-check](https://github.com/Rafnuss/ringingdp/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Rafnuss/ringingdp/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

ringingdp is an R package to create, read, write and validate bird-ringing data in the [Ringing Data Package (Ringing DP)](https://raphaelnussbaumer.com/Ringing-DP/) standard. It also translates the codes of ringing schemes, such as EURING, AFRING and the US Bird Banding Laboratory, into the values of the standard and back.

It is built on [frictionless](https://docs.ropensci.org/frictionless/), and follows the conventions of [camtrapdp](https://inbo.github.io/camtrapdp/).

## Installation

```r
# install.packages("pak")
pak::pak("Rafnuss/ringingdp")
```

## Usage

Read a package, get its tables and check it:

```r
library(ringingdp)

x <- read_ringingdp("path/to/datapackage.json") # or example_dataset()
captures(x)
problems <- validate_ringingdp(x)
```

Create a package from your own data and write it:

```r
x <- create_ringingdp(title = "Ringing at my station")
sites(x) <- my_sites
sessions(x) <- my_sessions
captures(x) <- my_captures
write_ringingdp(x, "my_package")
```

Translate the codes of a scheme. The same code can mean different things in different schemes, so always name the scheme:

```r
translate_code("3", "age", from = "euring_2020") # first calendar year
translate_code("3", "age", from = "afring") # immature
```

Read a file of the EURING Exchange Code (2000+ or 2020), and check it before and after:

```r
validate_euring("records.psv")
x <- read_euring("records.psv", tz = "Europe/Zurich", title = "Our ringing records")
validate_ringingdp(x)
```

`read_euring()` makes captures of the birds handled by ringers and reports of all other encounters. The original fields stay in the package, as the resource `euring`. If the file has places without a location, such as records known only by their place code, it stops and lists them: complete the table of `euring_places()` and give it as `places`.

Read banding data of the US and Canada, from the public data release or the Bander Portal of the Bird Banding Laboratory (BBL):

```r
files <- c("bandings.csv", "recaptures.csv")
validate_bbl(files, locations = "locations.csv")
y <- read_bbl(files, locations = "locations.csv", tz = "America/New_York", title = "Our banding records")
validate_ringingdp(y)
```

It works in the same way, with `bbl_places()` for the places that the BBL only knows by their county, state or country.

## Versions of the standard

The package holds a copy of the standard, so it works without a connection. New packages follow the latest release, `v0.2.0-beta`. Use `create_ringingdp("main")` for changes that are not released yet, if there are any. `read_euring()` and `read_bbl()` follow `main` by default, as most European ringing schemes and the BBL species codes are not in a release yet. `validate_ringingdp()` applies the rules of the version that a package declares.

Some rules need the JSON extension of DuckDB, downloaded once, the first time you validate. Without a connection, these rules are listed as not checked.
