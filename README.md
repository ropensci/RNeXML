
<!-- README.md is generated from README.Rmd. Please edit that file -->

# RNeXML <img src="man/figures/logo.svg" align="right" alt="" width="120" />

[![DOI](https://zenodo.org/badge/11856817.svg)](https://doi.org/10.5281/zenodo.597675)
[![R-CMD-check](https://github.com/ropensci/RNeXML/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ropensci/RNeXML/actions/workflows/R-CMD-check.yaml)
[![CRAN
status](https://www.r-pkg.org/badges/version/RNeXML)](https://cran.r-project.org/package=RNeXML)
[![codecov.io](https://codecov.io/github/ropensci/RNeXML/coverage.svg?branch=master)](https://app.codecov.io/github/ropensci/RNeXML?branch=master)
![downloads](http://cranlogs.r-pkg.org/badges/grand-total/RNeXML)

- Maintainer: Carl Boettiger
- Authors: Carl Boettiger, Scott Chamberlain, Hilmar Lapp, Kseniia
  Shumelchyk, Rutger Vos
- License: BSD-3
- [Issues](https://github.com/ropensci/RNeXML/issues): Bug reports,
  feature requests, and development discussion.

An extensive and rapidly growing collection of richly annotated
phylogenetics data is now available in the NeXML format. NeXML relies on
state-of-the-art data exchange technology to provide a format that can
be both validated and extended, providing a data quality assurance and
adaptability to the future that is lacking in other formats. See [Vos et
al
2012](https://doi.org/10.1093/sysbio/sys025 "NeXML: Rich, Extensible, and Verifiable Representation of Comparative Data and Metadata.")
for further details on the NeXML format.

## How to cite

RNeXML has been published in the following article:

> Boettiger C, Chamberlain S, Vos R and Lapp H (2016). “RNeXML: A
> Package for Reading and Writing Richly Annotated Phylogenetic,
> Character, and Trait Data in R.” *Methods in Ecology and Evolution*,
> **7**, pp. 352-357. <https://doi.org/10.1111/2041-210X.12469>

Although the published version of the article is pay-walled, the source
of the manuscript, and a much better rendered PDF, are included in this
package (in the `manuscripts` folder). You can also find it [freely
available on arXiv](https://arxiv.org/abs/1506.02722).

## Installation

The latest stable release of RNeXML is on CRAN, and can be installed
with the usual `install.packages("RNeXML")` command. Some of the more
specialized functionality described in the Vignettes (such as RDF
manipulation) requires additional packages which can be installed using:

``` r
install.packages("RNeXML", dependencies = TRUE)
```

The development version can be installed using:

``` r
remotes::install_github("ropensci/RNeXML")
```

## Getting Started

Read a NeXML file, here one of the examples included in the package, and
extract its trees and character data:

``` r
library(RNeXML)

f <- system.file("examples", "comp_analysis.xml", package = "RNeXML")
nex <- nexml_read(f)

get_trees(nex)
#> 
#> Phylogenetic tree with 10 tips and 9 internal nodes.
#> 
#> Tip labels:
#>   taxon_8, taxon_9, taxon_10, taxon_1, taxon_2, taxon_3, ...
#> 
#> Rooted; includes branch length(s).
head(get_characters(nex))
#>          log snout-vent length reef-dwelling
#> taxon_1               4.753282             1
#> taxon_10              3.137397             0
#> taxon_2              -2.762415             0
#> taxon_3               2.104941             0
#> taxon_4              -4.950477             0
#> taxon_5               1.271472             1
```

Write a tree and character data from R to a NeXML file, with a title:

``` r
nexml_write(trees = get_trees(nex), 
            characters = get_characters(nex),
            title = "My phylogeny",
            file = "example.xml")
#> [1] "example.xml"
```

See the vignettes below for both a general quick start and an overview
of more specialized features.

- [A Brief Introduction to
  RNeXML](https://docs.ropensci.org/RNeXML/articles/intro)
- [RNeXML: A Package for Reading and Writing Richly Annotated
  Phylogenetic, Character, and Trait Data in
  R](https://github.com/ropensci/RNeXML/tree/master/manuscripts)
  (published in MEE).
- [Handling Metadata in
  RNeXML](https://docs.ropensci.org/RNeXML/articles/metadata)
- [The `nexml` S4 Object](https://docs.ropensci.org/RNeXML/articles/S4)
- [Semantic data & SPARQL with
  RNeXML](https://docs.ropensci.org/RNeXML/articles/sparql)
- [Extending NeXML: an example based on
  simmap](https://docs.ropensci.org/RNeXML/articles/simmap)

------------------------------------------------------------------------

[![ropensci
footer](https://ropensci.org//public_images/github_footer.png)](https://ropensci.org/)
