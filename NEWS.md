# ringingdp (development version)

* First version: create, read, write and validate Ringing Data Packages, get and set their tables, and translate EURING and AFRING codes.
* Supports `v0.1.0-beta` and `v0.2.0-beta` of the standard, and its `main` branch. New packages follow `v0.2.0-beta`.
* `read_euring()` converts the records of the EURING Exchange Code 2000+ and 2020 into a package, and `validate_euring()` checks them. `euring_places()` lists the places whose location you need to give. *Third Primary* goes to `p8`, the same feather numbered from the inside.
* `read_bbl()` converts files of the North American Bird Banding Laboratory (public data release and Bander Portal) into a package, and `validate_bbl()` checks them. `bbl_places()` lists the places whose size you need to give. A ring of another country gets the ringing scheme `other`.
* `validate_ringingdp()` accepts captures of `unringed` birds, and requires the ring of all other captures, for packages that follow `main`.
* `translate_code()` has a `version` argument, to use the unreleased translation tables of `main`.
* `validate_ringingdp()` prints one line per check with examples, and returns the identifier and the values of each problem (`id`, `fields`, `values`).
* `read_bbl()` gives the scale of the body moult, and `read_euring()` keeps the *Moult* letter as the measurement `moult`.
