testthat::context("test rdf roundtrips")

library(rdflib)
library(jsonlite)
library(jsonld)
library(magrittr)
library(testthat)

f <- system.file(file.path("tests",
                           eml_version(),
                           "eml.xml"), package="emld")

test_that("We can roundtrip into rdf and validate", {

  eml.json <- tempfile("eml", fileext = ".json")
  eml.xml <- tempfile("eml", fileext = ".xml")

  f %>%
  as_emld() %>%
  as_json() %>%
  rdf_parse("jsonld") %>%
  rdf_serialize(eml.json, "jsonld")

## frame & compact explicitly, even though as_emld should now do this on json input
frame <- system.file(paste0("frame/",
                            eml_version(),
                            "/eml-frame.json"), package = "emld")
context <- system.file(paste0("context/",
                       eml_version(),
                       "/eml-context.json"), package = "emld")
jsonld_frame(eml.json, frame) %>%
  jsonld_compact(context) %>%
  as_emld() %>%
  as_xml(eml.xml)
  expect_true(eml_validate(eml.xml))
})

test_that("We can roundtrip out to rdf-xml", {
  eml.rdf <- tempfile("eml", fileext = ".rdf")
  eml.json <- tempfile("eml", fileext = ".json")
  eml.xml <- tempfile("eml", fileext = ".xml")

## Into RDF-XML
f %>%
  as_emld() %>%
  as_json() %>%
  rdf_parse("jsonld") %>%
  rdf_serialize(eml.rdf, "rdfxml")

## Back into jsonld (via rdflib)
rdf_parse(eml.rdf, "rdfxml") %>%
  rdf_serialize(eml.json, "jsonld")


## Prove that as_emld frames and compacts automatically:
as_emld(eml.json) %>%
  as_xml(eml.xml)
expect_true(eml_validate(eml.xml))

})

test_that("<references> and <describes> link to @id in RDF and roundtrip cleanly", {
  f_sample <- system.file(
    file.path("tests", "eml-2.2.0", "eml-sample.xml"),
    package = "emld"
  )
  emld_orig <- as_emld(f_sample)
  rdf <- emld_orig %>% as_json() %>% rdf_parse("jsonld")

  ## <describes> links to the target IRI rather than a plain string literal
  res <- rdf_query(
    rdf,
    "SELECT ?surname WHERE {
      [] <https://eml.ecoinformatics.org/eml-2.2.0/describes> ?person .
      ?person <https://eml.ecoinformatics.org/eml-2.2.0/individualName> ?in .
      ?in <https://eml.ecoinformatics.org/eml-2.2.0/surName> ?surname .
    }"
  )
  expect_equal(res$surname, "Shepherd")

  ## Roundtrip back from RDF keeps describes collapsed (not embedded) and valid XML
  eml.json <- tempfile("sample", fileext = ".json")
  eml.xml <- tempfile("sample", fileext = ".xml")
  rdf_serialize(rdf, eml.json, "jsonld")
  emld_rt <- as_emld(eml.json)
  expect_equal(emld_rt$additionalMetadata[[1]]$describes, "adam.shepherd")
  expect_length(emld_rt$additionalMetadata, 2)
  as_xml(emld_rt, eml.xml)
  expect_true(eml_validate(eml.xml))

  ## <references> in example.xml links contact to creator in RDF
  ex <- system.file("extdata/example.xml", package = "emld")
  rdf_ex <- ex %>% as_emld() %>% as_json() %>% rdf_parse("jsonld")
  res_ex <- rdf_query(
    rdf_ex,
    "SELECT ?surname WHERE {
      [] <https://eml.ecoinformatics.org/eml-2.2.0/contact> ?c .
      ?c <https://eml.ecoinformatics.org/eml-2.2.0/individualName> ?in .
      ?in <https://eml.ecoinformatics.org/eml-2.2.0/surName> ?surname .
    }"
  )
  expect_equal(res_ex$surname, "Lehman")
})


