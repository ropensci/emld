test_that("foreign keys and joins follow the schema order", {
  old <- options("emld_db")
  on.exit(options(old))
  for (version in c("2.1.1", "2.2.0")) {
    eml_version(version)
    key <- list(attributeReference = list("plot", "year"))
    fields <- list(constraintName = "survey", entityReference = "plots",
                   key = key, constraintDescription = "Plot and survey year")
    join <- c(fields, list(referencedKey = key))
    xml <- as_eml_document(list(foreignKey = fields, joinCondition = join))

    expected <- c("constraintName", "constraintDescription", "key", "entityReference")
    fk <- xml2::xml_find_first(xml2::xml_root(xml), "//foreignKey")
    expect_equal(xml2::xml_name(xml2::xml_children(fk)), expected)
    expect_equal(xml2::xml_text(xml2::xml_find_all(fk, "key/attributeReference")),
                 c("plot", "year"))
    jc <- xml2::xml_find_first(xml2::xml_root(xml), "//joinCondition")
    expect_equal(xml2::xml_name(xml2::xml_children(jc)), c(expected, "referencedKey"))
  }
})

test_that("a data table with a foreign key still validates after a round trip", {
  old <- options("emld_db")
  on.exit(options(old))
  eml_version("2.2.0")
  f <- system.file("tests", "eml-2.2.0", "eml-2.2.0-milligramPerLiter.xml",
                   package = "emld")
  doc <- xml2::read_xml(f)
  table <- xml2::xml_find_first(doc, "//dataTable")
  xml2::xml_add_child(table, xml2::read_xml(
    "<constraint><foreignKey>
       <constraintName>parent</constraintName>
       <key><attributeReference>att.1</attributeReference></key>
       <entityReference>xyz</entityReference>
     </foreignKey></constraint>"
  ))
  expect_true(eml_validate(doc))
  expect_true(eml_validate(as_emld(doc)))
})
