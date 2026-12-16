testthat::test_that("compound template and demo have the 24-column schema", {
  expected_fields <- c(
    "name", "metabolite_type", "molecular_formula", "exact_mass", "reference_rt_min",
    "supplier", "cas_id", "pubchem_cid", "inchikey", "smiles", "hmdb_id", "kegg_id",
    "chebi_id", "lipidmaps_id", "purity_value", "purity_unit", "standard_storage_condition",
    "solution_name", "concentration_value", "concentration_unit", "solvent",
    "preparation_date", "solution_storage_condition", "notes"
  )
  template <- utils::read.csv(
    file.path(project_test_root, "inst", "templates", "standards_upload_template.csv"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  demo <- utils::read.csv(
    file.path(project_test_root, "demo", "mix_c_10", "mix_c_10_compounds.csv"),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = ""
  )
  testthat::expect_identical(names(template), expected_fields)
  testthat::expect_identical(names(demo), expected_fields)
  testthat::expect_identical(nrow(template), 0L)
  testthat::expect_gt(nrow(demo), 0L)
  testthat::expect_true(all(!is.na(demo$name) & nzchar(demo$name)))
  testthat::expect_false(anyDuplicated(trimws(demo$name)) > 0L)
  testthat::expect_false("existing_compound_id" %in% names(demo))
})

testthat::test_that("Mix C 10-compound demo pack is Mix C only with five RT anchors", {
  demo_dir <- file.path(project_test_root, "demo", "mix_c_10")
  compounds <- utils::read.csv(
    file.path(demo_dir, "mix_c_10_compounds.csv"),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = ""
  )
  mapping <- utils::read.csv(
    file.path(demo_dir, "mix_c_10_raw_mapping.csv"),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = ""
  )
  anchors <- utils::read.csv(
    file.path(demo_dir, "mix_c_10_rt_anchors.csv"),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = ""
  )
  index <- utils::read.csv(
    file.path(demo_dir, "mix_c_10_compound_index.csv"),
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = ""
  )
  expected_names <- c(
    "Inosine",
    "Gabapentin",
    "Iberin (3-Methylsulfinylpropyl isothiocyanate)",
    "Hexanoylglycine",
    "Indole-2-carboxylic acid",
    "Indole-3-propionic acid",
    "Hydroxy Tolbutamide",
    "Glycitein (7,4'-Dihydroxy-6-methoxyisoflavone)",
    "Flavone",
    "Eicosapentanoic acid"
  )
  expected_anchors <- c(
    "Gabapentin",
    "Iberin (3-Methylsulfinylpropyl isothiocyanate)",
    "Indole-2-carboxylic acid",
    "Glycitein (7,4'-Dihydroxy-6-methoxyisoflavone)",
    "Eicosapentanoic acid"
  )
  testthat::expect_equal(nrow(compounds), 10L)
  testthat::expect_identical(compounds$name, expected_names)
  testthat::expect_false(anyDuplicated(compounds$name) > 0L)
  testthat::expect_true(all(compounds$metabolite_type == "standards"))
  testthat::expect_true(all(is.na(compounds$reference_rt_min) | !nzchar(compounds$reference_rt_min)))
  testthat::expect_equal(nrow(anchors), 5L)
  testthat::expect_identical(anchors$upload_name, expected_anchors)
  testthat::expect_true(all(anchors$mix == "Mix_C"))
  testthat::expect_equal(nrow(index), 10L)
  testthat::expect_true(all(index$mix == "Mix_C"))
  testthat::expect_equal(sum(index$is_anchor %in% c(TRUE, "True", "TRUE")), 5L)
  testthat::expect_true(all(grepl("^Mix_C_", mapping$raw_file_name)))
  testthat::expect_identical(sort(unique(mapping$compound_name)), sort(expected_names))
  testthat::expect_equal(nrow(mapping), 40L)
})
