#' Add measurements or feature tables to an APB Parquet result
#'
#' Adds tables in place. Existing tables keep their names and values. The
#' caller must serialize writes to a result. Requires the arrow package.
#'
#' @param path An APB Parquet directory, as for [read_parsed_levels()].
#' @param additions A list named by level. Each entry supplies one or more
#'   of the following components. All levels are published together.
#'   * `layers` is a named list of numeric matrices with observation and
#'     feature names in the order of the level. The first is primary for
#'     a new level.
#'   * `varm` is a named list of data frames with feature names as row
#'     names in order. Columns can hold numbers, text or logicals.
#'   * `var` is required only for a new level. Supply a data frame with
#'     its unique feature key in the first column. Observations are copied
#'     from the first level.
#'   * `identity` optionally declares a new derived level in an existing
#'     hierarchy. Supply the name of the first column of `var`. Existing
#'     identities are preserved.
#' @return The result path, invisibly.
#' @export
#' @examples
#' results <- tempfile()
#' archive <- system.file(
#'     "extdata", "test-bundle", "results.tar.gz",
#'     package = "apbCatalogR"
#' )
#' utils::untar(archive, exdir = results)
#' path <- file.path(results, "edge-two-levels.parquet")
#' x <- read_parsed_levels(path)$levels$protein$X
#' addition <- list(layers = list(logged = log1p(x)))
#' append_parquet(path, list(protein = addition))
#' read_parsed_levels(path)$levels$protein$layers$logged
append_parquet <- function(path, additions) {
    check_path(path)
    manifest <- parquet_manifest(path)
    if (!length(additions)) {
        stop("Supply a named list of additions")
    }
    check_table_names(additions, list())
    staged <- tempfile(tmpdir = path)
    dir.create(staged)
    on.exit(unlink(staged, recursive = TRUE))
    for (level in names(additions)) {
        manifest <- stage_level(
            path,
            staged,
            manifest,
            level,
            additions[[level]]
        )
    }
    publish_tables(path, file.path(path, "levels"), staged, manifest)
    invisible(path)
}

stage_level <- function(path, root, manifest, level, addition) {
    layers <- addition[["layers"]] %||% list()
    varm <- addition[["varm"]] %||% list()
    var <- addition[["var"]]
    entry <- manifest$levels[[level]]
    if (length(layers) + length(varm) == 0L) {
        stop("Supply layers or varm tables")
    }
    if (is.null(entry)) {
        if (!length(layers)) {
            stop("A new level needs a primary layer")
        }
        key <- addition[["identity"]]
        ids <- manifest$apb$hierarchy$identities
        if (!is.null(key) && length(ids)) {
            if (!identical(key, names(var)[1L])) {
                stop("Identity must name the first column of var")
            }
            if (!level %in% vapply(ids, `[[`, "", 1L)) {
                manifest$apb$hierarchy$identities <- c(
                    ids,
                    list(list(level, key))
                )
            }
        }
        entry <- new_level(manifest, level, var, layers)
        manifest$level_order <- c(manifest$level_order, list(level))
    } else if (!is.null(var)) {
        stop("Level already exists: ", level)
    }
    check_table_names(layers, entry$layers)
    check_table_names(varm, entry$varm)
    directory <- level_directory(path, entry)
    staged <- file.path(root, entry$directory)
    dir.create(staged)
    if (is.null(var)) {
        obs <- read_table(directory, entry$obs)
        var <- read_table(directory, entry$var)
    } else {
        first <- manifest$levels[[1L]]
        source <- file.path(level_directory(path, first), first$obs$file)
        if (dir.exists(directory) || !file.copy(source, staged)) {
            stop("Cannot create level ", level)
        }
        obs <- read_table(staged, entry$obs)
        entry$var <- parquet_table(staged, "var", var)
        entry$var$key_columns <- list(names(var)[1L])
    }
    runs <- axis_names(obs, unlist(entry$obs$key_columns))
    features <- axis_names(var, unlist(entry$var$key_columns))
    entry <- stage_tables(staged, entry, layers, varm, runs, features)
    manifest$levels[[level]] <- entry
    manifest
}

level_directory <- function(path, entry) {
    name <- entry$directory
    if (!identical(basename(name), name) || name %in% c("", ".", "..")) {
        stop("Invalid level directory")
    }
    file.path(path, "levels", name)
}

stage_tables <- function(staged, entry, layers, varm, runs, features) {
    measurements <- Map(
        function(x, name) {
            if (
                !is.matrix(x) ||
                    !is.numeric(x) ||
                    !identical(unname(dimnames(x)), list(runs, features))
            ) {
                stop("Numeric layer must match both axes: ", name)
            }
            wide <- as.data.frame(t(x), optional = TRUE)
            names(wide) <- paste0("obs_", seq_along(runs) - 1L)
            table <- parquet_table(file.path(staged, "layers"), name, wide)
            table$role <- "measurement"
            table$semantics <- list(
                kind = "quantitative",
                logical_type = "number"
            )
            table
        },
        layers,
        names(layers)
    )
    tables <- Map(
        function(x, name) {
            if (!is.data.frame(x) || !identical(rownames(x), features)) {
                stop("Rows of varm must match the feature axis: ", name)
            }
            parquet_table(file.path(staged, "varm"), name, x)
        },
        varm,
        names(varm)
    )
    if (length(layers)) {
        entry$layers[names(layers)] <- measurements
        entry$layer_order <- c(entry$layer_order, as.list(names(layers)))
    }
    if (length(varm)) {
        entry$varm[names(varm)] <- tables
        entry$varm_order <- c(entry$varm_order, as.list(names(varm)))
    }
    entry
}

new_level <- function(manifest, level, var, layers) {
    check_table_names(setNames(list(NULL), level), manifest$annotation_tables)
    check_hierarchy(manifest$apb$hierarchy, level)
    if (
        !is.data.frame(var) ||
            !ncol(var) ||
            anyNA(var[[1L]]) ||
            anyDuplicated(var[[1L]])
    ) {
        stop("A new level needs layers and var with a unique first column")
    }
    empty <- setNames(list(), character())
    list(
        directory = level,
        primary_layer = names(layers)[1L],
        obs = manifest$levels[[1L]]$obs,
        layer_order = list(),
        layers = empty,
        obsm_order = list(),
        obsm = empty,
        varm_order = list(),
        varm = empty,
        obsp_order = list(),
        obsp = empty,
        varp_order = list(),
        varp = empty,
        apb = list(parse = empty),
        export_uns = empty
    )
}

check_hierarchy <- function(hierarchy, level) {
    identities <- hierarchy$identities
    if (length(identities) && !level %in% vapply(identities, `[[`, "", 1L)) {
        stop("Level absent from the APB hierarchy: ", level)
    }
}

check_table_names <- function(tables, existing) {
    keys <- names(tables)
    if (
        length(keys) != length(tables) ||
            anyNA(keys) ||
            any(!grepl("^[A-Za-z0-9_][A-Za-z0-9_.-]*$", keys)) ||
            anyDuplicated(keys)
    ) {
        stop("Supply unique table names using letters, digits, _, . or -")
    }
    clash <- intersect(keys, names(existing))
    if (length(clash)) {
        stop("Table already exists: ", clash[1L])
    }
}

parquet_table <- function(directory, name, frame) {
    if (!dir.exists(directory)) {
        dir.create(directory)
    }
    file <- paste0(name, ".parquet")
    schema <- lapply(unname(frame), function(x) {
        if (is.object(x) || !is.null(dim(x))) {
            stop("Expected a plain column in ", name)
        }
        list(
            name = switch(
                typeof(x),
                double = "Float64",
                integer = "Int32",
                logical = "Boolean",
                character = "String",
                stop("Unsupported column type in ", name)
            )
        )
    })
    arrow::write_parquet(frame, file.path(directory, file))
    list(file = file, columns = as.list(names(frame)), schema = schema)
}

# Publish the manifest last, removing only our additions on failure.
publish_tables <- function(path, directory, staged, manifest) {
    files <- list.files(staged, recursive = TRUE)
    targets <- file.path(directory, files)
    if (any(file.exists(targets))) {
        stop("A Parquet file already exists")
    }
    pending <- file.path(staged, "manifest.json")
    writeLines(json_text(manifest), pending, useBytes = TRUE)
    for (dir in unique(dirname(targets))) {
        if (!dir.exists(dir)) {
            dir.create(dir, recursive = TRUE)
        }
    }
    moved <- file.rename(file.path(staged, files), targets)
    if (
        !all(moved) || !file.rename(pending, file.path(path, "manifest.json"))
    ) {
        unlink(targets[moved])
        stop("Cannot publish the new Parquet tables")
    }
}
