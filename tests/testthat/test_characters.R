context("character matrices")


## All tests will use this data file
f <- system.file("examples", "comp_analysis.xml", package="RNeXML")

test_that("we can parse XML to S4 and serialize S4 to XML for the basic character classes", {

  doc <- xmlParse(f)
  root <- xmlRoot(doc)

  char <- as(root[["characters"]][["format"]][["char"]], "char")
  out <- as(char, "XMLInternalElementNode")
  expect_is(char, "char") # not as dumb as it looks, at least we're checking our own method here 
  expect_is(out, "XMLInternalElementNode") # dumb check, but provides a dot to show the code above executed successfully 

  format <- as(root[["characters"]][["format"]], "format")
  out <- as(format, "XMLInternalElementNode")
  expect_is(format, "format") 
  expect_is(out, "XMLInternalElementNode") 

  matrix <- as(root[["characters"]][["matrix"]], "obsmatrix")
  out <- as(matrix, "XMLInternalElementNode")
  expect_is(matrix, "obsmatrix") 
  expect_is(out, "XMLInternalElementNode") 

  characters <- as(root[["characters"]], "characters")
  out <- as(characters, "XMLInternalElementNode")
  expect_is(characters, "characters") 
  expect_is(out, "XMLInternalElementNode") 

})

test_that("we can actually parse NeXML files containing character data", {
  nex <- read.nexml(f)
  expect_is(nex, "nexml")
})

## Now that we tested this, store the result so we can use it in later tests
nex <- read.nexml(f)

### BEGIN *DO NOT MODIFY nex OBJECT* ###
###                                  ###

test_that("we can extract character matrix with get_characters", {
  x <- get_characters(nex)
  expect_is(x, "data.frame")
## FIXME add additional and more precise expect_ checks 
})

test_that("we can extract a list of character matrices with get_characters_list", {
  x <- get_characters_list(nex)
  expect_is(x, "list")
  expect_is(x[[1]], "data.frame")
## FIXME add additional and more precise expect_ checks 

})

## FIXME add_characters needs a method to add character names of states
## and then we need a test for that method

test_that("we can add characters to a nexml file using a data.frame", {
  x <- get_characters(nex)
  nexml <- add_characters(x)

  ##  Can we write it out and read it back? 
  nexml_write(nexml, file = "chartest.xml")
  tmp <- nexml_read("chartest.xml")
  tmp_x <- get_characters(tmp)

  expect_is(tmp_x, "data.frame")
  expect_is(tmp, "nexml")
  unlink("chartest.xml")
})

## based on bug on 2014-03-12 65ae459523c529452adb699c3d5d118c0a207402 
test_that("we can add multiple character matrices to a nexml file", {
          skip_if_not_installed("geiger")
          require(geiger)
          data(geospiza)
          data(primates)
          nexml <- add_characters(geospiza$dat)
          nexml <- add_characters(primates$dat, nexml)
          expect_is(nexml, "nexml")
})

###                                  ###
### END *DO NOT MODIFY nex OBJECT*   ###
###                                  ###
### Re-read nex object before using  ###
###                                  ###

test_that("add_otu can append only unmatched taxa to an existing otus block", {
  nex <- read.nexml(f)
  orig <- get_taxa(nex)
  x <- get_characters_list(nex)
  nex@otus[[1]]@otu <- new("ListOfotu", nex@otus[[1]]@otu[1:5]) # chop off some of the otu values

  new_taxa <- rownames(x[[1]])
  nex2 <- RNeXML:::add_otu(nex, new_taxa, append=TRUE) # add them back
  ## should have same contents as orig...
  get_taxa(nex2)
  expect_identical(sort(orig$label), sort(get_taxa(nex2)$label))

  ## Note that otu ids are not unique when we chop them off ...
})


test_that("we can serialize polymorphic states", {
  
  f <- system.file("examples", "ontotrace-result.xml", package="RNeXML")
  nex <- read.nexml(f)
  states <- nex@characters[[1]]@format@states[[1]]
  out <- as(states, "XMLInternalNode")
  testthat::expect_true("polymorphic_state_set" %in% names(out))
  
})



test_that("discrete character values survive a round trip", {
  taxa <- c("t1", "t2", "t3")
  roundtrip <- function(x) {
    tmp <- tempfile(fileext = ".xml")
    on.exit(unlink(tmp))
    nexml_write(characters = x, file = tmp)
    expect_true_or_null(nexml_validate(tmp))
    nexml_read(tmp)
  }

  # non-integer values are numbered, and labeled with the original value
  x <- data.frame(a = factor(c("y", "x", "y"), levels = c("y", "x")),
                  b = c("p", NA, "q"), row.names = taxa)
  nex <- roundtrip(x)
  y <- get_characters(nex)
  expect_equal(y[taxa, "a"], c(1, 2, 1))
  expect_equal(y[taxa, "b"], c(1, NA, 2))
  states <- get_level(nex, "characters/format/states/state")
  expect_setequal(states$label, c("y", "x", "p", "q"))

  # integer values are kept, also if they do not start at 1
  x <- data.frame(a = factor(c("0", "3", "0")), b = c("2", "2", "5"),
                  row.names = taxa)
  y <- get_characters(roundtrip(x))
  expect_equal(y[taxa, "a"], c(0, 3, 0))
  expect_equal(y[taxa, "b"], c(2, 2, 5))
})

test_that("character matrix with polymorphic states can be added (#239)", {
  f <- system.file("examples", "ontotrace-result.xml", package = "RNeXML")
  x <- get_characters(nexml_read(f))
  y <- get_characters(add_characters(x))
  expect_equal(is.na(y[rownames(x), colnames(x)]), is.na(x))
  poly <- "anterior distal serration of pectoral fin spine"
  expect_equal(match(x[[poly]], unique(x[[poly]])),
               match(y[rownames(x), poly], unique(y[rownames(x), poly])))
})

test_that("data frame with only continuous characters can be added", {
  x <- data.frame(a = c(1.5, 2), b = c(3, 4.5), row.names = c("t1", "t2"))
  expect_equal(get_characters(add_characters(x)), x)
})

test_that("state sets are written with each member once and in schema order", {
  f <- system.file("examples", "characters.xml", package = "RNeXML")
  nex <- read.nexml(f)
  out <- tempfile(fileext = ".xml")
  on.exit(unlink(out))
  nexml_write(nex, file = out)
  nex2 <- read.nexml(out)
  for (set in c("polymorphic_state_set", "uncertain_state_set")) {
    level <- paste0("characters/format/states/", set, "/member")
    before <- get_level(nex, level)
    after <- get_level(nex2, level)
    expect_gt(nrow(before), 0)
    expect_equal(after$state, before$state)
    expect_equal(after[[set]], before[[set]])
  }
  # polymorphic state sets precede uncertain state sets
  states <- nex@characters[[2]]@format@states[[1]]
  kids <- names(XML::xmlChildren(as(states, "XMLInternalNode")))
  expect_equal(unique(kids),
               c("state", "polymorphic_state_set", "uncertain_state_set"))
})

test_that("symbols of molecular states are retained (#270)", {
  f <- system.file("examples", "characters.xml", package = "RNeXML")
  nex <- read.nexml(f)
  level <- "characters/format/states/state"
  states <- get_level(nex, level)
  expect_equal(states$symbol[match(paste0("Nuc", c("A", "C", "G", "T")),
                                   states$state)],
               c("A", "C", "G", "T"))
  expect_false(anyNA(states$symbol))

  out <- tempfile(fileext = ".xml")
  on.exit(unlink(out))
  nexml_write(nex, file = out)
  expect_equal(get_level(read.nexml(out), level)$symbol, states$symbol)
  expect_true(nexml_validate(out, schema = system.file("xsd/nexml.xsd", package = "RNeXML")))
})

test_that("state symbols can be given as integers", {
  expect_identical(nexml.state(symbol = 1L)@symbol, "1")
  expect_identical(nexml.state(symbol = "A")@symbol, "A")
  expect_length(nexml.state()@symbol, 0)
})

test_that("get_characters returns letters for DNA given as cells", {
  txt <- '<nex:nexml version="0.9" xmlns:nex="http://www.nexml.org/2009"
    xmlns="http://www.nexml.org/2009"
    xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
  <otus id="os"><otu id="o1" label="t1"/><otu id="o2" label="t2"/></otus>
  <characters id="c" otus="os" xsi:type="nex:DnaCells">
   <format><states id="ss"><state id="sA" symbol="A"/><state id="sG" symbol="G"/>
    </states><char id="ch" label="site" states="ss"/></format>
   <matrix><row id="r1" otu="o1"><cell char="ch" state="sG"/></row>
    <row id="r2" otu="o2"><cell char="ch" state="sA"/></row></matrix>
  </characters></nex:nexml>'
  nex <- read.nexml(XML::xmlParse(txt, asText = TRUE))
  chars <- get_characters(nex)
  expect_identical(chars$site, c("G", "A"))
  expect_equal(rownames(chars), c("t1", "t2"))
})

test_that("continuous values are not rounded if there are polymorphic states", {
  f <- system.file("examples", "characters.xml", package = "RNeXML")
  chars <- get_characters(read.nexml(f))
  expect_identical(chars["Gorilla gorilla", "ContinuousCharacter1"],
                   2.7436692306788086)
})
