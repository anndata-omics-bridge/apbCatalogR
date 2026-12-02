# Paths the packaged sets do not reach: no packaged producer waits for a run.

producer <- list(
    type = "producer",
    label = "producer:apb-fasta",
    producer = "apb-fasta",
    requires = c("fasta", "provenance"),
    instruction = "run apb-fasta verify",
    entries = list()
)

test_that("a producer has run when the metadata records its path", {
    expect_true(apbCatalogR:::producer_ran(
        producer,
        list(fasta = list(provenance = list()))
    ))
    expect_false(apbCatalogR:::producer_ran(producer, list(fasta = list())))
    expect_false(apbCatalogR:::producer_ran(producer, list(fasta = "ran")))
    expect_false(apbCatalogR:::producer_ran(producer, list()))
})

test_that("a request a pending producer would answer is unknown, with what to run", {
    entry <- list(
        entry_id = "fasta-contaminant",
        software_version_pattern = character(0),
        reference = list(
            level = "protein",
            location = "varm",
            name = "is_contaminant",
            table = "fasta",
            prefix = NA_character_
        ),
        key = "contaminant",
        kind = "contaminant",
        qualifiers = stats::setNames(character(0), character(0))
    )
    pending <- list(list(
        entry = entry,
        reason = apbCatalogR:::pending_reason(producer)
    ))
    request <- apbCatalogR:::field_request(
        "protein",
        "var",
        "contaminant",
        list(),
        kind = "contaminant"
    )
    resolution <- apbCatalogR:::resolve_entries(
        list(),
        pending,
        request,
        "missing"
    )
    expect_identical(resolution$status, "unknown")
    expect_identical(
        resolution$reasons,
        "apb-fasta has not run on this result; run apb-fasta verify"
    )
    expect_error(resolution$found(), class = "UnresolvedField")
})

test_that("get's request reads a pending producer's field as absent", {
    entry <- list(
        entry_id = "fasta-contaminant",
        software_version_pattern = character(0),
        reference = list(
            level = "protein",
            location = "varm",
            name = "is_contaminant",
            table = "fasta",
            prefix = NA_character_
        ),
        key = "contaminant",
        kind = "contaminant",
        qualifiers = stats::setNames(character(0), character(0))
    )
    pending <- list(list(
        entry = entry,
        reason = apbCatalogR:::pending_reason(producer)
    ))
    request <- apbCatalogR:::field_request(
        "protein",
        "var",
        "contaminant",
        list(),
        kind = "contaminant"
    )
    level <- apbCatalogR:::ProducedLevel$new(
        "protein",
        "DIA-NN",
        "2.*",
        list(),
        pending
    )
    expect_identical(level$resolve(request)$status, "unknown")
    absent <- level$resolve(request, absent_pending = TRUE)
    expect_identical(absent$status, "missing")
    expect_null(absent$found())
})
