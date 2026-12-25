local_result <- function() {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    source <- result_path("edge-prolfquapp")
    file.copy(source, dir, recursive = TRUE)
    file.path(dir, basename(source))
}

test_that("extra measurements and statistics leave the input intact", {
    path <- local_result()
    before <- read_parsed_levels(path)
    ion <- before$levels$peptidoform_ion
    values <- ion$X + 1
    values[1, 2] <- NA_real_
    stats <- data.frame(
        row.names = rownames(ion$var),
        effect = c(0.5, NA, 2),
        detected = c(TRUE, FALSE, TRUE),
        n = c(2L, 0L, 1L),
        label = c("A", NA, "B")
    )
    files <- list.files(path, recursive = TRUE, full.names = TRUE)
    hashes <- tools::md5sum(files[basename(files) != "manifest.json"])
    append_parquet(path, "peptidoform_ion", list(fit = values), list(a = stats))
    after <- read_parsed_levels(path)
    extended <- after$levels$peptidoform_ion
    expect_identical(tools::md5sum(names(hashes)), hashes)
    expect_identical(extended$X, ion$X)
    expect_identical(extended$layers$fit, values)
    expect_identical(extended$varm$a, stats)
    expect_identical(extended$uns$apb$parse, ion$uns$apb$parse)
    catalog <- DataCatalog$new(after, "abundance_alpha")
    expect_equal(
        catalog$levels$peptidoform_ion$layers[["intensity"]],
        ion$layers$Precursor_Quantity
    )
})

test_that("a new level shares observations and takes further tables", {
    path <- local_result()
    ion <- read_parsed_levels(path)$levels[[1]]
    var <- data.frame(protein_assignment = c("P1", "P2"))
    x <- ion$X[, 1:2]
    colnames(x) <- var$protein_assignment
    append_parquet(path, "protein", list(aggregated = x), var = var)
    scores <- data.frame(p = c(0.01, NA), row.names = colnames(x))
    append_parquet(path, "protein", list(second = x + 1), list(fit = scores))
    protein <- read_parsed_levels(path)$levels$protein
    expect_identical(protein$obs, ion$obs)
    expect_identical(protein$var$protein_assignment, var$protein_assignment)
    expect_identical(protein$X, x)
    expect_identical(protein$layers$second, x + 1)
    expect_identical(protein$varm$fit, scores)
})

test_that("invalid additions never replace or partially add tables", {
    path <- local_result()
    level <- "peptidoform_ion"
    ion <- read_parsed_levels(path)$levels[[level]]
    x <- ion$X
    snapshot <- function() {
        tools::md5sum(list.files(path, recursive = TRUE, full.names = TRUE))
    }
    before <- snapshot()
    expect_error(append_parquet(path, level, list(fit = x[2:1, ])), "axes")
    expect_error(append_parquet(path, level, list(fit = x[, 3:1])), "axes")
    expect_error(append_parquet(path, level, list(x)), "names")
    expect_error(append_parquet(path, level, list("../x" = x)), "names")
    expect_error(append_parquet(path, level, list(PEP = x)), "exists")
    expect_error(append_parquet(path, "protein", list(fit = x)), "var")
    bad <- data.frame(p = 1:3, row.names = rev(colnames(x)))
    expect_error(
        append_parquet(path, level, list(fit = x), list(a = bad)),
        "varm"
    )
    expect_identical(snapshot(), before)
})
