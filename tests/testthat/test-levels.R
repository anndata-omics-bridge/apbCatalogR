levels_of <- function() {
    result <- synthetic_result("diann_v2-peptidoform_ion")
    list(
        result = result$levels$peptidoform_ion,
        level = DataCatalog$new(
            result,
            "abundance_alpha",
            "confidence_alpha",
            "apb_alpha"
        )$levels$peptidoform_ion
    )
}

test_that("a level answers a key with the matrix the AnnData holds", {
    found <- levels_of()
    expect_identical(
        found$level$layers[["q_value"]],
        found$result$layers[["Q_Value"]]
    )
    expect_identical(
        found$level$layers[["intensity_ms1_norm_settings"]],
        found$level$X
    )
    expect_identical(found$level$X, found$result$X)
})

test_that("a name that is no key reads the level's own field, else an error", {
    found <- levels_of()
    expect_identical(
        found$level$layers[["Q_Value"]],
        found$result$layers[["Q_Value"]]
    )
    expect_identical(
        found$level$var[["peptidoform_ion"]],
        found$result$var[["ProForma_ion"]]
    )
    expect_error(found$level$layers[["nonsense"]], "no key or field 'nonsense'")
})

test_that("keys lists the catalog's keys only", {
    found <- levels_of()
    keys <- found$level$layers$keys()
    expect_true(all(
        c("intensity", "intensity_norm_settings", "q_value") %in% keys
    ))
    expect_false("Q_Value" %in% keys)
    expect_true("peptidoform_ion" %in% found$level$var$keys())
})

test_that("several names read every column a key names, as a data frame", {
    result <- synthetic_result("diann_v2-peptidoform_ion")
    level <- result$levels$peptidoform_ion
    obs <- level$obs
    obs$group_x <- rep_len(c("A", "B"), nrow(obs))
    obs$bait <- rep_len(c("b1", "b2"), nrow(obs))
    obs$subject <- rep_len(c("s1", "s2"), nrow(obs))
    level$obs <- obs
    result$metadata$prolfquapp <- list(schema_version = "4")
    ion <- DataCatalog$new(
        result,
        "obs_annotation_alpha"
    )$levels$peptidoform_ion
    expect_error(ion$obs[["group"]], "ambiguous")
    design <- ion$obs[c("group", "subject", "Run")]
    expect_identical(colnames(design), c("group_x", "bait", "subject", "Run"))
    expect_identical(design$Run, obs$Run)
    expect_error(ion$obs[c("group", "nonsense")], "no key or field 'nonsense'")
})

test_that("a Catalog's levels hold names", {
    ion <- Catalog$new(
        "DIA-NN",
        "2.2.0",
        "abundance_alpha"
    )$levels$peptidoform_ion
    expect_identical(ion$layers[["intensity"]], "Precursor_Quantity")
    expect_true("intensity_norm_settings" %in% ion$layers$keys())
    expect_error(
        ion$layers[["Precursor_Quantity"]],
        "no key or field 'Precursor_Quantity'"
    )
    expect_identical(ion$layers$get("intensity"), "Precursor_Quantity")
    expect_identical(ion$layers$name("intensity"), "Precursor_Quantity")
    expect_null(ion$layers$get("Precursor_Quantity"))
    apb <- Catalog$new("DIA-NN", "2.2.0", "apb_alpha")$levels$peptidoform_ion
    expect_identical(
        apb$var[c("peptidoform_ion", "protein_assignment")],
        c("ProForma_ion", "Protein_Group")
    )
})

test_that("only the named sets answer, and the names are the AnnData's", {
    found <- levels_of()
    expect_identical(found$level$obs_names, found$result$obs_names)
    expect_identical(found$level$var_names, found$result$var_names)
    result <- synthetic_result("diann_v2-peptidoform_ion")
    confidence <- DataCatalog$new(result, "confidence_alpha")
    expect_null(confidence$levels$peptidoform_ion$var$get("peptidoform_ion"))
    none <- DataCatalog$new(result)
    expect_identical(none$levels$peptidoform_ion$layers$keys(), character(0))
    expect_identical(
        none$levels$peptidoform_ion$layers[["Q_Value"]],
        found$result$layers[["Q_Value"]]
    )
    expect_error(none$description, "no set named")
})

test_that("get returns NULL where [[ signals an error, and name says which field a key reads", {
    layers <- levels_of()$level$layers
    expect_null(layers$get("library_q_value"))
    expect_null(layers$get("nonsense"))
    expect_error(
        layers[["library_q_value"]],
        "no key or field 'library_q_value'"
    )
    expect_error(
        layers$name("library_q_value"),
        "no key or field 'library_q_value'"
    )
    expect_identical(layers$get("q_value"), layers[["q_value"]])
    expect_identical(layers$name("q_value"), "Q_Value")
    expect_identical(layers$name("Q_Value"), "Q_Value")
})

test_that("get and name read a key by its name alone", {
    layers <- DataCatalog$new(
        synthetic_result("diann_v2-peptidoform_ion"),
        "chromatography_alpha"
    )$levels$peptidoform_ion$layers
    expect_identical(layers$name("retention_time"), "RT")
    expect_identical(
        dim(layers$get("retention_time")),
        dim(layers[["retention_time"]])
    )
    expect_error(layers$get("retention_time", unit = "minute"), "unused")
    names <- Catalog$new(
        "DIA-NN",
        "2.2.0",
        "chromatography_alpha"
    )$levels$peptidoform_ion$layers
    expect_identical(names$get("retention_time"), "RT")
})

test_that("a var field apb2 left out for holding one value gives that value per feature", {
    result <- synthetic_result("edge-single-valued")
    features <- nrow(result$levels$peptidoform_ion$var)
    catalog <- DataCatalog$new(result, "identity_alpha")
    var <- catalog$levels$peptidoform_ion$var
    expect_false("Precursor_Charge" %in% colnames(result$levels[[1L]]$var))
    expect_identical(var$name("charge"), "Precursor_Charge")
    expect_identical(var$get("charge"), rep(2L, features))
    expect_identical(var$get("Precursor_Charge"), rep(2L, features))
    expect_identical(var[c("charge")]$Precursor_Charge, rep(2L, features))
    fields <- catalog$fields()
    charge <- fields[fields$name == "Precursor_Charge", ]
    expect_identical(charge$present, TRUE)
    expect_identical(charge$constant, "2")
    layers <- DataCatalog$new(
        result,
        "confidence_alpha"
    )$levels$peptidoform_ion$layers
    expect_null(layers$get("pep"))
})

test_that("an app's set opens once it has run; varm fields are table/column", {
    result <- read_parsed_levels(result_path("diann_v2-peptidoform_ion"))
    level <- result$levels$peptidoform_ion
    level$varm <- list(
        fasta_validation = data.frame(
            fasta_matches_contaminant = rep_len(c(TRUE, FALSE), nrow(level$var))
        )
    )
    expect_error(
        DataCatalog$new(result, "fasta_peptides_alpha"),
        "^fasta_peptides_alpha: apb-fasta has not run.*verify-peptides"
    )
    result$metadata$fasta <- list(
        provenance = list(peptide_verification = list())
    )
    var <- DataCatalog$new(
        result,
        "fasta_peptides_alpha"
    )$levels$peptidoform_ion$var
    expect_identical(
        var$name("fasta_matches_contaminant"),
        "fasta_validation/fasta_matches_contaminant"
    )
    expect_identical(
        var$get("fasta_matches_contaminant"),
        level$varm$fasta_validation$fasta_matches_contaminant
    )
})

test_that("answering_sets lists the sets a result opens, signalling nothing", {
    result <- read_parsed_levels(result_path("diann_v2-peptidoform_ion"))
    listed <- DataCatalog$answering_sets(result)
    expect_true("abundance_alpha" %in% listed)
    expect_false(any(
        c(
            "fasta_peptides_alpha",
            "fasta_proteins_alpha",
            "obs_annotation_alpha"
        ) %in%
            listed
    ))
    result$metadata$fasta <- list(
        provenance = list(peptide_verification = list())
    )
    listed <- DataCatalog$answering_sets(result)
    expect_true("fasta_peptides_alpha" %in% listed)
    expect_false("fasta_proteins_alpha" %in% listed)
    annotated <- read_parsed_levels(result_path("edge-fasta-proteins"))
    expect_true(
        "fasta_proteins_alpha" %in% DataCatalog$answering_sets(annotated)
    )
    var <- DataCatalog$new(
        annotated,
        "fasta_proteins_alpha"
    )$levels$protein$var
    expect_identical(var$name("fasta_gene_names"), "fasta/fasta_gene_names")
})

test_that("a prefix tells a key from the vendor column of its name", {
    result <- synthetic_result("sage-peptidoform_ion")
    var <- DataCatalog$new(
        result,
        "confidence_alpha"
    )$levels$peptidoform_ion$var
    expect_identical(var$name("q_value"), "q_value")
    expect_identical(var$name("v:q_value"), "q_value")
    expect_identical(var$name("c:quantification_q_value"), "q_value")
    expect_null(var$get("c:q_value"))
    expect_error(var[["c:q_value"]], "no key or field 'c:q_value'")
    expect_error(var[c("c:q_value")], "no key or field 'c:q_value'")
    expect_identical(names(var[c("v:q_value")]), "q_value")
})

test_that("a prefix of no composed set fails", {
    result <- synthetic_result("sage-peptidoform_ion")
    var <- DataCatalog$new(
        result,
        "confidence_alpha"
    )$levels$peptidoform_ion$var
    expect_error(var$get("a:intensity"), "unknown prefix 'a'.*prefixes: c, v")
    expect_error(var$get("c:intensity"), "unknown key 'intensity'")
})

test_that("a catalog answers its own prefix and no vendor name", {
    ion <- Catalog$new(
        "DIA-NN",
        "2.6.0",
        "abundance_alpha"
    )$levels$peptidoform_ion
    expect_identical(ion$layers[["a:intensity"]], "Precursor_Quantity")
    expect_null(ion$layers$get("v:Precursor_Quantity"))
    expect_error(ion$layers$get("c:pep"), "unknown prefix 'c'.*a, v")
})

test_that("a key is one character string", {
    layers <- levels_of()$level$layers
    expect_error(layers$get(42), "key is one character string")
    expect_error(layers$get(c("pep", "q_value")), "key is one character string")
    expect_error(layers[[NA_character_]], "key is one character string")
})

test_that("a Catalog names one software, version and set", {
    expect_error(
        Catalog$new(NULL, "2.2.0", "abundance_alpha"),
        "software is one character string"
    )
    expect_error(
        Catalog$new(c("DIA-NN", "MaxQuant"), "2.2.0", "abundance_alpha"),
        "software is one character string"
    )
    expect_error(
        Catalog$new("DIA-NN", 2.2, "abundance_alpha"),
        "software_version is one character string"
    )
    expect_error(
        rule_coverage(c("abundance_alpha", "confidence_alpha")),
        "set_name is one character string"
    )
})
