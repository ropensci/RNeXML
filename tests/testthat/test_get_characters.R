context("get_characters")

test_that("Getting characters", {

  f <- system.file("examples", "comp_analysis.xml", package="RNeXML")
  nex <- read.nexml(f)
  out <- get_characters(nex)
  expect_is(out, "data.frame")
  
})

test_that("get_characters can deal with polymorphic character states", {
  f <- system.file("examples", "ontotrace-result.xml", package="RNeXML")
  nex <- read.nexml(f)
  m <- get_characters(nex,
                      rownames_as_col = TRUE,
                      otu_id = TRUE,
                      otus_id = TRUE)
  expect_is(m, "data.frame")
  expect_gt(ncol(m), 3)
  expect_true(any(is.na(m[, 4])))
  expect_false(all(is.na(m[, 4])))
  expect_is(m[, 4], "integer")
  expect_is(m[, ncol(m)], "character")
  expect_false(any(is.na(m[, ncol(m)])))
  expect_gt(max(nchar(m[, ncol(m)])), 1)
})

test_that("get_characters can return state type matrix", {
  f <- system.file("examples", "ontotrace-result.xml", package="RNeXML")
  nex <- read.nexml(f)
  ret <- get_characters(nex, include_state_types = TRUE)
  expect_is(ret, "list")
  expect_is(ret$characters, "data.frame")
  expect_is(ret$state_types, "data.frame")
  expect_equal(dim(ret$characters), dim(ret$state_types))
  expect_true(all(sapply(ret$state_types, is.factor)))
  expect_gt(sum(ret$state_types == "polymorphic", na.rm = TRUE), 1)
  expect_true(all(is.na(ret$characters) == is.na(ret$state_types)))
})

test_that("get_characters can preserve character column ordering", {
  f <- system.file("examples", "ontotrace-result.xml", package="RNeXML")
  nex <- read.nexml(f)
  char_labels <- unname(sapply(nex@characters[[1]]@format@char, slot, "label"))

  # Default sorts columns alphabetically
  m_default <- get_characters(nex)
  expect_false(identical(colnames(m_default), char_labels))
  expect_setequal(colnames(m_default), char_labels)

  # preserveOrder = TRUE preserves char list ordering
  m_ordered <- get_characters(nex, preserveOrder = TRUE)
  expect_identical(colnames(m_ordered), char_labels)
  expect_equal(m_ordered[, colnames(m_default)], m_default)

  # Works with include_state_types and metadata columns
  res <- get_characters(nex,
                        rownames_as_col = TRUE,
                        otu_id = TRUE,
                        otus_id = TRUE,
                        include_state_types = TRUE,
                        preserveOrder = TRUE)
  expect_identical(colnames(res$characters), c("taxa", "otu", "otus", char_labels))
  expect_identical(colnames(res$state_types), c("taxa", "otu", "otus", char_labels))

  # Falls back to char IDs while preserving order when labels are non-unique
  nex_dup <- nex
  nex_dup@characters[[1]]@format@char[[2]]@label <- char_labels[1]
  char_ids <- unname(sapply(nex_dup@characters[[1]]@format@char, slot, "id"))
  m_dup <- get_characters(nex_dup, preserveOrder = TRUE)
  expect_identical(colnames(m_dup), char_ids)
  expect_false(identical(colnames(get_characters(nex_dup)), char_ids))
})

test_that("get_characters preserveOrder works across multiple characters blocks", {
  f <- system.file("examples", "characters.xml", package="RNeXML")
  nex <- read.nexml(f)
  m_default <- get_characters(nex)
  m_ordered <- get_characters(nex, preserveOrder = TRUE)
  expected <- c(
    paste0("StandardCharacter", 1:2),
    paste0("ContinuousCharacter", 1:5)
  )
  expect_identical(colnames(m_ordered), expected)
  expect_equal(m_ordered[, colnames(m_default)], m_default)
})
