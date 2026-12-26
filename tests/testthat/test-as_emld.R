library(magrittr)
library(xml2)
library(jsonlite)
library(testthat)
testthat::context("as_* methods")

hf205 <- system.file("extdata/hf205.xml", package="emld")
ex <- system.file("extdata/example.xml", package="emld")


test_that("we can convert example.xml into complete JSON-LD", {
  X <- as_emld(ex)
  expect_true("dataset" %in% names(X))
  expect_length(unlist(X), 19)
  expect_equal(X$dataset$contact$id, "clarence.lehman")
  expect_null(X$dataset$contact$references)
})

test_that("we can round-trip and validate a simple example", {
  emld <- as_emld(ex)

  tmp <- tempfile("test", fileext=".xml")
  as_xml(emld, tmp)
  expect_true(eml_validate(tmp))


  elements_at_end <- sort(names(unlist(as_emld(tmp), recursive = TRUE)))
  elements_at_start <- sort(names(unlist(emld, recursive = TRUE)))
  testthat::expect_equal(elements_at_start, elements_at_end)

})



test_that("explict 'from' types", {
  f <- system.file("extdata/example.xml", package="emld")
  tmp <- tempfile("ex", fileext=".json")

  x <- as_emld(f, from="xml")
  as_json(x, tmp)
  json <- jsonlite::read_json(tmp)
  my_eml <- as_emld(json, "guess")
  my_eml2 <- as_emld(json, "json")
  my_eml3 <- as_emld(my_eml2, "list")
  expect_true(file.exists(tmp))

  class(x) <- "list"
  json2 <- as_json(x)


  f2 <- xml2::read_xml(f)
  my_eml4 <- as_emld(f, from="xml")
  expect_identical(my_eml, my_eml2)

  })

test_that("we can convert SON-LD into xml", {
  f <- system.file("extdata/hf205.xml", package="emld")
  tmp <- tempfile("ex", fileext=".json")

  as_json(as_emld(f), tmp)
  expect_true(file.exists(tmp))
  unlink("ex.json")
})


test_that(
  "We can parse an EML <url> element with an attribute into JSON",
  {
    xml <- xml2::read_xml(
'<url name="Ecophysiology">http://harvardforest.fas.harvard.edu:8080/exist/xquery/data.xq?id=hf168</url>')
    emld <- as_emld(xml)
    expect_is(emld, "emld")
    json <- as_json(emld)
    expect_is(json, "json")
  })


test_that("we can parse repeated name elements", {
  xml <-
    xml2::read_xml(
  '<additionalLinks>
    <url name="Ecophysiology">http://harvardforest.fas.harvard.edu:8080/exist/xquery/data.xq?id=hf168</url>
    <url name="Effects of Prey">http://harvardforest.fas.harvard.edu:8080/exist/xquery/data.xq?id=hf109</url>
  </additionalLinks>')

  emld <- as_emld(xml)
  expect_is(emld, "emld")
  json <- as_json(emld)
  expect_is(json, "json")
  })


test_that("raw files can be parsed", {
  emld <- as_emld(ex)

  ex_char <- paste(readLines(ex), collapse = "\n")
  # potentially test for char formats here. currently doesn't work (converts to list of 1 instead of 6)
  # emld_char <- as_emld(ex_char)
  # expect_equal(emld, emld_char)

  ex_raw <- charToRaw(ex_char)
  emld_raw <- as_emld(ex_raw, "xml")
  expect_equal(emld, emld_raw)
  expect_warning(emld_raw <- as_emld(ex_raw), "assuming raw vector is xml")
})

test_that("a schemaLocation can be guessed", {
  emld <- as_emld(ex)
  emld$schemaLocation <- NULL
  doc <- as_xml(emld)
  expect_true("xsi:schemaLocation" %in% names(xml_attrs(xml_root(doc))))
})

test_that("schemaLocation=FALSE produces a message when already set on the document", {
  emld <- as_emld(ex)
  emld$schemaLocation <- "FOO BAR"

  expect_true("schemaLocation" %in% names(emld))
  expect_message(doc <- as_xml(emld, schemaLocation = FALSE))
})

test_that("schemaLocation=FALSE doesn't nuke the already set value on the document", {
  emld <- as_emld(ex)
  emld$schemaLocation <- "FOO BAR"

  doc <- suppressMessages({as_xml(emld, schemaLocation = FALSE)})
  doc_attrs <- xml_attrs(xml_root(doc))
  expect_equal(doc_attrs["xsi:schemaLocation"][[1]], "FOO BAR")
})

test_that("a custom schemaLocation can be given at serialization-time", {
  emld <- as_emld(ex)
  emld$schemaLocation <- NULL
  doc <- as_xml(emld, schemaLocation = "FOO BAR")
  doc_attrs <- xml_attrs(xml_root(doc))

  expect_true("xsi:schemaLocation" %in% names(doc_attrs))
  expect_equal(doc_attrs["xsi:schemaLocation"][[1]], "FOO BAR")
})

test_that("<references> converts to id and roundtrips back to <references>", {
  emld <- as_emld(ex)
  expect_equal(emld$dataset$contact, list(id = "clarence.lehman"))

  tmp <- tempfile("refs", fileext = ".xml")
  as_xml(emld, tmp)
  doc <- xml2::read_xml(tmp)
  refs <- xml2::xml_find_all(doc, "//contact/references")
  expect_length(refs, 1)
  expect_equal(xml2::xml_text(refs), "clarence.lehman")
  expect_true(eml_validate(tmp))

  ## id-only element with no other definition in document serializes as <references>
  id_only <- list(
    dataset = list(
      title = "Test",
      creator = list(individualName = list(surName = "Doe")),
      contact = list(id = "external.id")
    )
  )
  tmp2 <- tempfile("refs_ext", fileext = ".xml")
  as_xml(id_only, tmp2)
  doc2 <- xml2::read_xml(tmp2)
  refs2 <- xml2::xml_find_all(doc2, "//contact/references")
  expect_length(refs2, 1)
  expect_equal(xml2::xml_text(refs2), "external.id")
  expect_length(xml2::xml_find_all(doc2, "//contact[@id]"), 0)

  ## <references> with attributes preserves attributes and maps value to id
  xml_sys <- xml2::read_xml(paste0(
    '<eml:eml packageId="eml.1.1" system="knb" ',
    'xmlns:eml="https://eml.ecoinformatics.org/eml-2.2.0">',
    '<dataset><title>T</title>',
    '<creator id="c1"><individualName><surName>A</surName></individualName></creator>',
    '<contact><references system="knb">c1</references></contact>',
    '</dataset></eml:eml>'
  ))
  e_sys <- as_emld(xml_sys)
  expect_equal(e_sys$dataset$contact$id, "c1")
  expect_equal(e_sys$dataset$contact$system, "knb")
})

test_that("<annotation references=...> attribute is preserved", {
  f <- system.file("tests", "eml-2.2.0", "eml-sample.xml", package = "emld")
  emld <- as_emld(f)
  expect_equal(emld$annotations$annotation[[4]]$references, "adam.shepherd")
  expect_null(emld$annotations$annotation[[4]]$id)
})
