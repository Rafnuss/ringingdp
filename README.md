# ringingdp

<!-- badges: start -->
[![R-CMD-check](https://github.com/Rafnuss/ringingdp/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Rafnuss/ringingdp/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

ringingdp is an R package to create, read, write and validate bird-ringing data in the [Ringing Data Package (Ringing DP)](https://raphaelnussbaumer.com/Ringing-DP/) standard. It also translates the codes of ringing schemes, such as EURING and AFRING, into the values of the standard and back.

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

## Versions of the standard

The package holds a copy of the standard, so it works without a connection. New packages follow the latest release, `v0.1.0-beta`. Use `create_ringingdp("main")` for the unreleased changes, such as the `measurements` table. `validate_ringingdp()` applies the rules of the version that a package declares.

Some rules need the JSON extension of DuckDB, downloaded once, the first time you validate. Without a connection, these rules are listed as not checked.
