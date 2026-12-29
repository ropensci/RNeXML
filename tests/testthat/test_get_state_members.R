context("get_state_members")

cols <- c("characters", "states", "state", "symbol", "label", "state.type",
          "member", "member_symbol", "member_label", "member_type")

test_that("members of polymorphic states are returned (#187)", {
  nex <- read.nexml(system.file("examples", "ontotrace-result.xml",
                                package = "RNeXML"))
  res <- get_state_members(nex)
  expect_named(res, cols)
  expect_equal(nrow(res), 4)
  expect_true(all(res$symbol == "1 and 0"))
  expect_true(all(res$state.type == "polymorphic"))
  expect_equal(res$member_symbol, c("1", "0", "1", "0"))
  expect_equal(res$member_label, c("present", "absent", "present", "absent"))
  expect_true(all(res$member_type == "standard"))
})

test_that("polymorphic and uncertain states are distinguished", {
  nex <- read.nexml(system.file("examples", "characters.xml",
                                package = "RNeXML"))
  res <- get_state_members(nex)
  poly <- res[res$state == "StandardCategoricalState4", ]
  expect_equal(poly$state.type, rep("polymorphic", 2))
  expect_equal(poly$member, paste0("StandardCategoricalState", 2:3))
  unc <- res[res$state == "StandardCategoricalState5", ]
  expect_equal(unc$state.type, rep("uncertain", 2))
  expect_equal(unc$member, paste0("StandardCategoricalState", 1:2))
  # DNA ambiguity code
  dna <- res[res$state == "SymK", ]
  expect_equal(dna$symbol, rep("K", 2))
  expect_equal(dna$member, c("NucG", "NucT"))
  expect_equal(dna$member_symbol, c("G", "T"))
})

test_that("nested and repeated members are handled", {
  nex <- read.nexml(system.file("examples", "characters.xml",
                                package = "RNeXML"))
  set <- nex@characters[[2]]@format@states[[1]]@polymorphic_state_set[[1]]
  first <- set@member[[1]]
  nested <- first
  nested@state <- "StandardCategoricalState5"
  set@member <- new("ListOfmember", list(first, first, nested))
  nex@characters[[2]]@format@states[[1]]@polymorphic_state_set[[1]] <- set

  res <- get_state_members(nex)
  res <- res[res$state == "StandardCategoricalState4", ]
  expect_equal(res$member, paste0("StandardCategoricalState", c(2, 5)))
  expect_equal(res$member_type, c("standard", "uncertain"))
})

test_that("result is empty if there are no state sets", {
  for (f in c("comp_analysis.xml", "trees.xml")) {
    nex <- read.nexml(system.file("examples", f, package = "RNeXML"))
    res <- get_state_members(nex)
    expect_named(res, cols)
    expect_equal(nrow(res), 0)
  }
})
