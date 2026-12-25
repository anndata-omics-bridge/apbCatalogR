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
    add <- list(layers = list(fit = values), varm = list(a = stats))
    append_parquet(path, list(peptidoform_ion = add))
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
    add <- list(layers = list(aggregated = x), var = var)
    append_parquet(path, list(protein = add))
    scores <- data.frame(p = c(0.01, NA), row.names = colnames(x))
    more <- list(layers = list(second = x + 1), varm = list(fit = scores))
    append_parquet(path, list(protein = more))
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
    add <- function(layers, varm = list()) {
        change <- list(layers = layers, varm = varm)
        append_parquet(path, list(peptidoform_ion = change))
    }
    expect_error(add(list(fit = x[2:1, ])), "axes")
    expect_error(add(list(fit = x[, 3:1])), "axes")
    expect_error(add(list(x)), "names")
    expect_error(add(list("../x" = x)), "names")
    expect_error(add(list(PEP = x)), "exists")
    new <- list(protein = list(layers = list(fit = x)))
    expect_error(append_parquet(path, new), "var")
    bad <- data.frame(p = 1:3, row.names = rev(colnames(x)))
    expect_error(
        add(list(fit = x), list(a = bad)),
        "varm"
    )
    expect_identical(snapshot(), before)
})

test_that("failure on the second level leaves neither addition", {
    path <- local_result()
    x <- read_parsed_levels(path)$levels[[1]]$X
    manifest <- file.path(path, "manifest.json")
    before <- tools::md5sum(manifest)
    first <- list(layers = list(normalized = x))
    second <- list(layers = list(agg = x), var = data.frame(id = "P"))
    expect_error(
        append_parquet(path, list(peptidoform_ion = first, protein = second)),
        "axes"
    )
    expect_identical(tools::md5sum(manifest), before)
    expect_false(any(grepl(
        "normalized.parquet",
        list.files(path, recursive = TRUE)
    )))
})

test_that("dropping one analysis retains shared axes and other results", {
    path <- local_result()
    ion <- read_parsed_levels(path)$levels[[1]]
    x <- ion$X[, 1:2]
    colnames(x) <- c("A", "B")
    stats <- data.frame(p = c(0.1, 0.2), row.names = colnames(x))
    add <- list(
        var = data.frame(protein_assignment = colnames(x)),
        layers = list(first = x, second = x + 1),
        varm = list(hits = stats)
    )
    append_parquet(
        path,
        list(
            protein = add,
            peptidoform_ion = list(layers = list(norm = ion$X))
        )
    )
    first <- list(
        protein = list(layers = "first", varm = "hits"),
        peptidoform_ion = list(layers = "norm")
    )
    remove_parquet_tables(path, first)
    levels <- read_parsed_levels(path)$levels
    expect_identical(levels$protein$X, x + 1)
    expect_length(levels$protein$varm, 0L)
    expect_identical(levels$peptidoform_ion$X, ion$X)
    expect_null(levels$peptidoform_ion$layers$norm)
    expect_error(remove_parquet_tables(path, first), "Unknown")
    remove_parquet_tables(path, list(protein = list(layers = "second")))
    expect_null(read_parsed_levels(path)$levels$protein)
    append_parquet(path, list(protein = add))
    expect_identical(read_parsed_levels(path)$levels$protein$X, x)
})

test_that("unlisted files prevent deleting an entire derived level", {
    path <- local_result()
    x <- read_parsed_levels(path)$levels[[1]]$X
    var <- data.frame(protein_assignment = colnames(x))
    add <- list(layers = list(fit = x), var = var)
    append_parquet(path, list(protein = add))
    note <- file.path(path, "levels", "protein", "other.txt")
    writeLines("keep", note)
    drop <- list(protein = list(layers = "fit"))
    expect_error(remove_parquet_tables(path, drop), "other files")
    expect_identical(readLines(note), "keep")
    expect_identical(read_parsed_levels(path)$levels$protein$X, x)
})

test_that("a derived identity extends the hierarchy without replacing vendor data", {
    path <- local_result()
    ion <- read_parsed_levels(path)$levels[[1L]]
    x <- ion$X[, 1:2]
    var <- data.frame(inferred_protein_assignment = c("P1", "P2"))
    colnames(x) <- var[[1L]]
    add <- list(layers = list(fit = x), var = var, identity = names(var))
    hierarchy <- list(name = "lfq", identities = list(list("protein", "id")))
    manifest <- parquet_manifest(path)
    manifest$apb$hierarchy <- hierarchy
    staged <- withr::local_tempdir()
    updated <- stage_level(path, staged, manifest, "prozor_protein", add)
    identities <- updated$apb$hierarchy$identities
    expect_identical(identities[[1L]], hierarchy$identities[[1L]])
    expect_identical(identities[[2L]], list("prozor_protein", names(var)))
    add$identity <- "wrong"
    expect_error(
        stage_level(path, staged, manifest, "prozor_protein", add),
        "first column"
    )
})
