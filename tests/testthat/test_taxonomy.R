context("taxonomy")


data(bird.orders)
birdorders_small <- drop.tip(bird.orders, tip = 1:10)
birds <- add_trees(birdorders_small)

data(chiroptera)
chiroptera_small <- drop.tip(chiroptera, tip = 1:906)
chir <- add_trees(chiroptera_small)
chiroptera_super_small <- drop.tip(chiroptera, tip = 1:911)
chir_super_small <- add_trees(chiroptera_super_small)





## taxadb reads the data over the internet
skip_if_no_taxonomy <- function() {
  testthat::skip_if_not_installed("taxadb", "0.3.0")
  id <- tryCatch(taxadb::get_ids("Homo sapiens", "ncbi"),
                 error = function(e) NA)
  if (is.na(id)) testthat::skip("taxonomic data not available")
}

test_that("taxize_nexml correctly collects ncbi identifiers", {
  
  ## tests are too slow for CRAN
  skip_on_cran()
  
  skip_if_no_taxonomy()
  suppressWarnings({
    birds <- taxize_nexml(birds, "NCBI")
    chir <- taxize_nexml(chir, "NCBI")
    chir_super_small <- taxize_nexml(chir_super_small, "NCBI")
  })
  
  expect_is(birds@otus, "ListOfotus")
  
  expect_is(birds@otus@.Data[[1]]@otu, "ListOfotu")
  expect_is(birds@otus@.Data[[1]]@otu[[1]], "otu")
  expect_is(birds@otus@.Data[[1]]@otu[[1]]@meta, "ListOfmeta")

#  expect_is(birds@otus@.Data[[1]]@otu[[1]]@meta[[1]], "meta")
#  expect_equal(slot(birds@otus@.Data[[1]]@otu[[1]]@meta[[1]], "href"), 
#               "http://ncbi.nlm.nih.gov/taxonomy/56308")
#  expect_equal(slot(birds@otus@.Data[[1]]@otu[[1]]@meta[[1]], "rel"), 
#               "tc:toTaxon")
  
  expect_is(chir@otus, "ListOfotus")
  expect_is(chir@otus@.Data[[1]]@otu, "ListOfotu")
  expect_is(chir@otus@.Data[[1]]@otu[[1]], "otu")
})

test_that("we can extract taxonomy data from the object", {
  
  ## tests are too slow for CRAN
  skip_on_cran()
  
  expect_is(get_metadata(birds, "otus/otu"), "data.frame")
  expect_is(get_metadata(chir_super_small, 'otus/otu'), "data.frame")
})

### TODO: how to deal with missing meta slot elements???


test_that("taxize_nexml returns a nexml object", {
  
  testthat::skip_on_cran()
  skip_if_no_taxonomy()
  
  
  chiroptera_super_small <- drop.tip(chiroptera, tip = 1:912)
  chir_super_small <- add_trees(chiroptera_super_small)
  expect_is(taxize_nexml(chir_super_small, "NCBI"), "nexml")
  # note from Scott: above test used to test that a warning 
  # was not thrown, but not() is no longer exported from testthat
  # so instead testing that the object returned is of 
  # class nexml
})

test_that("taxize_nexml adds the identifiers of matched names only", {
  skip_on_cran()
  skip_if_no_taxonomy()

  tree <- ape::read.tree(text = "((Homo_sapiens,Gallus_gallus),Not_a_name);")
  nex <- add_trees(tree)
  expect_warning(taxize_nexml(nex, "NCBI"), "Not_a_name")
  expect_silent(nex <- suppressMessages(taxize_nexml(nex, "NCBI", warnings = FALSE)))
  m <- get_metadata(nex, "otus/otu")
  expect_setequal(m$href, c("NCBI:9606", "NCBI:9031"))
})
