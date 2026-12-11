# Every answer apb-catalog gives in Python on the bundle, R gives too.

test_that("Catalog answers every bundle case as apb-catalog does", {
    for (case in read_cases("catalog.json")) {
        label <- paste(case$set, case$software, case$software_version)
        if (!is.null(case$error)) {
            expect_error(
                Catalog$new(case$software, case$software_version, case$set),
                label = label
            )
            next
        }
        catalog <- Catalog$new(case$software, case$software_version, case$set)
        for (request in case$requests) {
            slot <- slot_of(catalog, request)
            outcome <- outcome_of(function() name_of(slot, request))
            if (is.null(outcome$error)) {
                outcome <- list(name = outcome$value)
            }
            expect_json_equal(
                outcome,
                request$outcome,
                paste(label, request$level, request$key)
            )
        }
        for (keys in case$keys) {
            expect_json_equal(
                keys_outcome(catalog, keys),
                keys$outcome,
                paste(label, "keys", keys$level, keys$location)
            )
        }
        expect_json_equal(
            frame_records(catalog$fields()),
            case$fields,
            paste(label, "fields")
        )
    }
})

# The data a field's name names on a result, as a level hands it back; `table/column` is a varm column.
named_data <- function(result, request, name) {
    if (is.null(name)) {
        return(NULL)
    }
    level <- result$levels[[request$level]]
    if (request$location == "layers") {
        return(apbCatalogR:::level_layer(level, name))
    }
    if (request$location == "obs") {
        return(column_data(level, level$obs, "obs", name))
    }
    parts <- strsplit(name, "/", fixed = TRUE)[[1L]]
    if (length(parts) == 2L) {
        level$varm[[parts[[1L]]]][[parts[[2L]]]]
    } else {
        column_data(level, level$var, "var", name)
    }
}

# A var or obs column; one apb2 left out for holding one value, as its result record gives it, is that value on every row.
column_data <- function(level, frame, location, name) {
    if (name %in% colnames(frame)) {
        return(frame[[name]])
    }
    single <- level$uns$apb$parse$result$uninformative_fields$single_valued
    rep(single[[location]][[name]]$value, nrow(frame))
}

test_that("DataCatalog answers every bundle case as apb-catalog does", {
    for (case in read_cases("data_catalog.json")) {
        label <- paste(case$result, case$set, case$enforce %||% "")
        result <- synthetic_result(case$result)
        found <- opened_of(function() {
            DataCatalog$new(result, case$set, enforce = case$enforce)
        })
        expect_json_equal(
            found$opened,
            recorded_opening(case),
            paste(label, "opening")
        )
        catalog <- found$catalog
        if (is.null(catalog)) {
            next
        }
        # apb-catalog records what `name` gives; `get` reads the data it names,
        # and reads a field whose app has not run as absent.
        for (request in case$requests) {
            slot <- slot_of(catalog, request)
            request_label <- paste(label, request$level, request$key)
            expected <- request$outcome
            if (!is.null(expected$error)) {
                expect_json_equal(
                    outcome_of(function() name_of(slot, request)),
                    expected,
                    request_label
                )
                next
            }
            expect_identical(
                slot$get(request$key),
                named_data(result, request, expected$name),
                label = request_label
            )
            if (!is.null(expected$name)) {
                expect_identical(
                    slot$name(request$key),
                    expected$name,
                    label = request_label
                )
            }
        }
        for (keys in case$keys) {
            expect_json_equal(
                keys_outcome(catalog, keys),
                keys$outcome,
                paste(label, "keys", keys$level, keys$location)
            )
        }
        if (!is.null(case$fields)) {
            expect_json_equal(
                frame_records(catalog$fields()),
                case$fields,
                paste(label, "fields")
            )
        }
    }
})

test_that("the catalog tables match apb-catalog's", {
    tables <- read_cases("tables.json")
    expect_json_equal(frame_records(sets()), tables$sets, "sets")
    for (name in names(tables$rule_coverage)) {
        expect_json_equal(
            frame_records(rule_coverage(name)),
            tables$rule_coverage[[name]],
            paste("rule_coverage", name)
        )
    }
    expect_json_equal(
        frame_records(catalog_table()),
        tables$catalog_table$all,
        "catalog_table"
    )
    for (name in setdiff(names(tables$catalog_table), "all")) {
        expect_json_equal(
            frame_records(catalog_table(name)),
            tables$catalog_table[[name]],
            paste("catalog_table", name)
        )
    }
})
