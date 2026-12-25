# An APB result as anndataR objects, read from apb2's Parquet result directory.

PARQUET_FORMAT <- "apb2-parsed-levels-parquet"
PARQUET_FORMAT_VERSION <- "9"

#' One APB result: its levels on one observation axis
#'
#' The R counterpart of apb2's `ParsedLevels`, as [read_parsed_levels()] returns
#' it.
#'
#' Each level is an anndataR `AnnData` laid out as apb2's `.h5ad` writer lays it
#' out: the primary layer in `X`, the other layers in `layers`, obs and var
#' frames named by their key columns, and the level's APB part in `uns$apb`:
#' `parse` (with `provenance$rule_json`), `roles`, `storage` and post-parse
#' records.
#'
#' @field levels A named list of anndataR `AnnData`, one per level.
#' @field uns The root parse record.
#' @field metadata The root post-parse records, such as `sdrf` or `fasta`.
#' @field hierarchy How the levels nest, or `NULL`.
#' @field annotation_tables A named list of data frames; each carries its
#'   metadata as the attribute `apb`.
#' @field feature_relations A named list of data frames of `source`, `row`,
#'   `target`, `column` and `value`; each carries its metadata as the attribute
#'   `apb`.
#' @return The class generator; `ParsedLevels$new()` returns a `ParsedLevels`
#'   object.
#' @export
#' @examples
#' results <- tempfile()
#' archive <- system.file(
#'     "extdata", "test-bundle", "results.tar.gz",
#'     package = "apbCatalogR"
#' )
#' utils::untar(archive, exdir = results)
#' result <- read_parsed_levels(file.path(results, "edge-two-levels.parquet"))
#' names(result$levels)
#' result$levels$protein
ParsedLevels <- R6Class(
    "ParsedLevels",
    public = list(
        levels = NULL,
        uns = NULL,
        metadata = NULL,
        hierarchy = NULL,
        annotation_tables = NULL,
        feature_relations = NULL,

        #' @description Collect the levels and records of one result.
        #' @param levels A named list of anndataR `AnnData`.
        #' @param uns The root parse record.
        #' @param metadata The root post-parse records.
        #' @param hierarchy How the levels nest, or `NULL`.
        #' @param annotation_tables A named list of data frames.
        #' @param feature_relations A named list of data frames.
        initialize = function(
            levels,
            uns = list(),
            metadata = list(),
            hierarchy = NULL,
            annotation_tables = list(),
            feature_relations = list()
        ) {
            self$levels <- levels
            self$uns <- uns
            self$metadata <- metadata
            self$hierarchy <- hierarchy
            self$annotation_tables <- annotation_tables
            self$feature_relations <- feature_relations
        },

        #' @description Print the levels and their shapes.
        #' @param ... Ignored.
        print = function(...) {
            shapes <- vapply(
                names(self$levels),
                function(name) {
                    level <- self$levels[[name]]
                    sprintf(
                        "  %s: %d x %d, layers: %s",
                        name,
                        level$n_obs(),
                        level$n_vars(),
                        paste(level_layer_names(level), collapse = ", ")
                    )
                },
                character(1)
            )
            writeLines(c("<ParsedLevels>", shapes))
            invisible(self)
        }
    )
)

#' Read an APB result
#'
#' Reads a result apb2 wrote into a [ParsedLevels] object, one anndataR
#' `AnnData` per level, the same for every format: a `.h5ad` file, a `.duckdb`
#' file, or the directory apb2 writes for a `.parquet` result. Reading Parquet
#' needs the `arrow` package, DuckDB the `duckdb` and `DBI` packages, `.h5ad`
#' the `rhdf5` package, with which anndataR reads it.
#'
#' @section Input layout:
#' apb2's `convert` command writes the result; each format records its format
#' name and version, and a result of another format or version is refused:
#'
#' * **Parquet**: a directory ending in `.parquet` whose `manifest.json`
#'   (format `apb2-parsed-levels-parquet`, version 9) names every level and
#'   table. Each level is a folder under `levels/` with `obs.parquet`,
#'   `var.parquet`, one file per layer in `layers/` (features by observations)
#'   and the tables of `obsm/`, `varm/`, `obsp/` and `varp/`. The result's own
#'   tables are in `annotation_tables/` and `feature_relations/`.
#' * **DuckDB**: one `.duckdb` file (format `apb2-parsed-levels-duckdb`,
#'   version 8) holding the same manifest in the table `apb2_result_metadata`;
#'   each table the manifest names is a database table.
#' * **h5ad**: one `.h5ad` file of a one-level result in anndata's layout
#'   (format `apb2-parsed-levels`, version 8), with apb2's storage descriptor in
#'   `uns$apb`. An `.h5ad` file other software wrote has none and is refused.
#'
#' @param path The result, such as `converted.h5ad`, `converted.duckdb` or the
#'   directory `converted.parquet`.
#' @return A [ParsedLevels] object.
#' @export
#' @examples
#' results <- tempfile()
#' archive <- system.file(
#'     "extdata", "test-bundle", "results.tar.gz",
#'     package = "apbCatalogR"
#' )
#' utils::untar(archive, exdir = results)
#' read_parsed_levels(file.path(results, "edge-two-levels.parquet"))
read_parsed_levels <- function(path) {
    check_path(path)
    if (grepl("\\.h5ad$", path)) {
        return(read_h5ad_levels(path))
    }
    if (grepl("\\.duckdb$", path)) {
        return(read_duckdb_levels(path))
    }
    manifest_levels(parquet_manifest(path), path, read_table)
}

parquet_manifest <- function(path) {
    manifest_path <- file.path(path, "manifest.json")
    if (!file.exists(manifest_path)) {
        stop(
            sprintf("%s is not an APB Parquet result directory", path),
            call. = FALSE
        )
    }
    manifest <- read_json_file(manifest_path)
    if (
        !identical(manifest$format, PARQUET_FORMAT) ||
            !identical(manifest$format_version, PARQUET_FORMAT_VERSION)
    ) {
        stop(
            sprintf(
                "%s is %s version %s; apbCatalogR reads %s version %s",
                path,
                manifest$format,
                manifest$format_version,
                PARQUET_FORMAT,
                PARQUET_FORMAT_VERSION
            ),
            call. = FALSE
        )
    }
    manifest
}

# The result a Parquet or DuckDB manifest describes; read(directory, entry)
# returns the table an entry names.
manifest_levels <- function(manifest, path, read) {
    order <- as.character(unlist(manifest$level_order))
    levels <- setNames(
        lapply(order, function(name) {
            read_level(path, manifest$levels[[name]], name, read)
        }),
        order
    )
    apb <- manifest$apb %||% list()
    ParsedLevels$new(
        levels = levels,
        uns = apb$parse %||% list(),
        metadata = apb[setdiff(names(apb), c("parse", "hierarchy"))],
        hierarchy = apb$hierarchy,
        annotation_tables = with_metadata(
            read_named_tables(
                file.path(path, "annotation_tables"),
                manifest$annotation_table_order,
                manifest$annotation_tables,
                read
            ),
            manifest$annotation_tables
        ),
        feature_relations = with_metadata(
            read_named_tables(
                file.path(path, "feature_relations"),
                manifest$feature_relation_order,
                manifest$feature_relations,
                read
            ),
            manifest$feature_relations
        )
    )
}

read_table <- function(directory, entry) {
    if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("reading a Parquet result needs the arrow package", call. = FALSE)
    }
    as.data.frame(arrow::read_parquet(file.path(directory, entry$file)))
}

# A table with the text, category and integer columns its schema declares, for a
# store that keeps them otherwise: anndata stores repeated strings as
# categories, DuckDB stores categories as text, and DBI reads DuckDB's BIGINT
# as double. Categories are ordered, as Parquet stores them; an Int64 column is
# integer when every value fits, as arrow reads it from Parquet.
declared_types <- function(frame, table) {
    columns <- as.character(unlist(table$columns))
    frame[columns] <- Map(
        declared_column,
        frame[columns],
        table$schema[seq_along(columns)]
    )
    frame[columns]
}

# One column as its schema type declares it.
declared_column <- function(values, dtype) {
    if (!is.null(dtype$enum_categories)) {
        return(factor(
            as.character(values),
            levels = as.character(unlist(dtype$enum_categories)),
            ordered = TRUE
        ))
    }
    if (
        dtype$name %in%
            INTEGER_DTYPES &&
            is.double(values) &&
            fits_integer(values)
    ) {
        return(as.integer(values))
    }
    if (identical(dtype$name, "String") && is.factor(values)) {
        as.character(values)
    } else {
        values
    }
}

# The schema's integer types that arrow reads from Parquet as R integers.
INTEGER_DTYPES <- c("Int8", "Int16", "Int32", "Int64", "UInt8", "UInt16")

# Whether every value is a whole number R's integer type holds.
fits_integer <- function(values) {
    known <- values[!is.na(values)]
    all(abs(known) <= .Machine$integer.max & known == trunc(known))
}

read_named_tables <- function(directory, order, entries, read) {
    names <- as.character(unlist(order))
    setNames(
        lapply(names, function(name) read(directory, entries[[name]])),
        names
    )
}

# Annotation tables and feature relations with their metadata, all of the
# manifest entry but where and how the table is stored, as the attribute `apb`.
with_metadata <- function(tables, entries) {
    setNames(
        lapply(names(tables), function(name) {
            entry <- entries[[name]]
            table <- tables[[name]]
            attr(table, "apb") <- entry[setdiff(
                names(entry),
                c("file", "columns", "schema")
            )]
            table
        }),
        names(tables)
    )
}

# Row names from the key columns: the key itself, or the keys joined by "|".
axis_names <- function(frame, keys) {
    if (length(keys) == 1L) {
        return(as.character(frame[[keys]]))
    }
    do.call(
        paste,
        c(lapply(keys, function(key) as.character(frame[[key]])), sep = "|")
    )
}

# A level's obs and var with row names from their key columns.
keyed_axes <- function(obs, var, obs_keys, var_keys) {
    obs_names <- axis_names(obs, obs_keys)
    var_names <- axis_names(var, var_keys)
    rownames(obs) <- obs_names
    rownames(var) <- var_names
    list(
        obs = obs,
        var = var,
        obs_keys = obs_keys,
        var_keys = var_keys,
        obs_names = obs_names,
        var_names = var_names
    )
}

# One level as AnnData: the primary layer is X, the others stay layers, and
# uns$apb records how the level is stored. `aligned` holds obsm, varm, obsp and
# varp; both readers end here.
level_anndata <- function(
    name,
    axes,
    layers,
    layer_order,
    primary,
    apb,
    aligned,
    uns
) {
    apb$storage <- list(
        level = name,
        primary_layer = primary,
        layer_order = layer_order,
        obs_key_columns = axes$obs_keys,
        var_key_columns = axes$var_keys
    )
    AnnData(
        X = layers[[primary]],
        obs = axes$obs,
        var = axes$var,
        layers = layers[setdiff(layer_order, primary)],
        obsm = aligned$obsm,
        varm = aligned$varm,
        obsp = aligned$obsp,
        varp = aligned$varp,
        uns = c(list(apb = apb), uns)
    )
}

read_level <- function(path, entry, name, read) {
    directory <- file.path(path, "levels", entry$directory %||% name)
    axes <- keyed_axes(
        read(directory, entry$obs),
        read(directory, entry$var),
        as.character(unlist(entry$obs$key_columns)),
        as.character(unlist(entry$var$key_columns))
    )
    obs_names <- axes$obs_names
    var_names <- axes$var_names
    layer_order <- as.character(unlist(entry$layer_order))
    layers <- setNames(
        lapply(layer_order, function(layer) {
            values <- as.matrix(read(
                file.path(directory, "layers"),
                entry$layers[[layer]]
            ))
            matrix <- t(values)
            dimnames(matrix) <- list(obs_names, var_names)
            matrix
        }),
        layer_order
    )
    level_anndata(
        name,
        axes,
        layers,
        layer_order,
        entry$primary_layer,
        entry$apb %||% list(),
        list(
            obsm = read_aligned(directory, entry, "obsm", obs_names, read),
            varm = read_aligned(directory, entry, "varm", var_names, read),
            obsp = read_pairwise(directory, entry, "obsp", obs_names, read),
            varp = read_pairwise(directory, entry, "varp", var_names, read)
        ),
        entry$export_uns %||% list()
    )
}

# The obsm or varm tables of one level, named like the axis they align with.
read_aligned <- function(directory, entry, slot, names, read) {
    tables <- read_named_tables(
        file.path(directory, slot),
        entry[[paste0(slot, "_order")]],
        entry[[slot]],
        read
    )
    lapply(tables, function(table) {
        rownames(table) <- names
        table
    })
}

# The obsp or varp tables of one level: row, column and value of each stored
# cell, as sparse matrices.
read_pairwise <- function(directory, entry, slot, names, read) {
    tables <- read_named_tables(
        file.path(directory, slot),
        entry[[paste0(slot, "_order")]],
        entry[[slot]],
        read
    )
    lapply(tables, function(table) {
        sparseMatrix(
            i = table$row + 1L,
            j = table$column + 1L,
            x = as.numeric(table$value),
            dims = c(length(names), length(names)),
            dimnames = list(names, names)
        )
    })
}

# The level's APB part, its layers and its stored rule.

level_apb <- function(level) {
    level$uns$apb
}

level_layer_names <- function(level) {
    level_apb(level)$storage$layer_order
}

level_layer <- function(level, name) {
    if (identical(name, level_apb(level)$storage$primary_layer)) {
        level$X
    } else {
        level$layers[[name]]
    }
}

level_stored_rule <- function(level) {
    text <- level_apb(level)$parse$provenance$rule_json
    if (is.character(text)) {
        fromJSON(text, simplifyVector = FALSE)
    } else {
        NULL
    }
}

# The software name, version pattern and level a level's stored rule declares,
# or NULLs.
level_rule_version <- function(level) {
    rule <- level_stored_rule(level)
    found <- list(
        software = rule$software_name,
        pattern = rule$software_version_pattern,
        level = rule$quantification_level
    )
    if (all(vapply(found, is.character, logical(1)))) {
        found
    } else {
        list(software = NULL, pattern = NULL, level = NULL)
    }
}

# The address keys of the fields a level holds; a var or obs field apb2 left
# out for holding one value is held, since lookups answer that value.
level_retained <- function(level) {
    single <- level_single_valued(level)
    c(
        address_key("layers", NA, level_layer_names(level)),
        address_key("var", NA, c(colnames(level$var), names(single$var))),
        address_key("obs", NA, c(colnames(level$obs), names(single$obs))),
        unlist(lapply(names(level$varm), function(table) {
            address_key("varm", table, colnames(level$varm[[table]]))
        }))
    )
}

# The one value of each var and obs field apb2 left out of the level because
# every row held it, by location and name. A left-out layer is not listed: a
# constant matrix would fill its missing cells.
level_single_valued <- function(level) {
    single <- level_apb(level)$parse$result$uninformative_fields$single_valued
    locations <- c("var", "obs")
    setNames(
        lapply(locations, function(location) {
            fields <- Filter(is.list, single[[location]])
            lapply(fields, function(field) field$value)
        }),
        locations
    )
}

# The single value of each field apb2 left out of the level, by address key.
level_left_out <- function(level) {
    single <- level_apb(level)$parse$result$uninformative_fields$single_valued
    concat(lapply(names(single), function(location) {
        fields <- single[[location]]
        setNames(
            lapply(fields, function(field) json_text(field$value)),
            address_key(location, NA, names(fields))
        )
    }))
}
