# version 1.2.0

Released 2026-12-14

## Enhancements

* removeDups() now includes options for flagging duplicate records without attempting to resolve them.
* New function getTaxonBackbone() provides a simple workflow for downloading taxonomy data from the new Backbone taxonomy (DP1.10300.001) data product.
* New functions getSampleProducts() and getSampleTreeProducts() allow users to find the full set of data products a given sample appears in, or the full set of data products all samples in a given sample tree appear in, respectively.



# version 1.1.0

Released 2024-06-14

## Enhancements

* removeDups() now includes a parallel processing option. Use input ncores= to set the maximum number of cores to use. Note that parallelizing only improves performance when there are a large number of duplicates; the function only enables parallelization when the number of duplicates is greater than 100.
* Improved messaging and exception handling around edge cases and exceptions in removeDups().
* joinTableNEON() now includes the option of forcing either a full or left join. Join defaults to full unless otherwise specified in the Quick Start Guide; input left.join= allows the user to override the default or QSG. Use with caution.


-----------------------
