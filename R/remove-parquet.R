#' Remove previously appended APB Parquet tables
#'
#' Removes the specified tables in place. Only supply the names of tables
#' you added with [append_parquet()]. Serialize writes to the same result.
#' When a new level loses its primary measurement the next remaining
#' measurement becomes primary. An empty added level is removed.
#'
#' @param path APB Parquet result directory.
#' @param tables A named list by level. Each element holds character vectors
#'   of table names in `layers` and/or `varm`.
#' @return The result path, invisibly.
#' @export
remove_parquet_tables <- function(path, tables) {
    check_path(path)
    manifest <- parquet_manifest(path)
    check_table_names(tables, list())
    files <- character()
    for (level in names(tables)) {
        entry <- manifest$levels[[level]]
        if (is.null(entry)) {
            stop("Unknown level: ", level)
        }
        change <- remove_from_level(path, entry, tables[[level]])
        manifest$levels[[level]] <- change$entry
        if (is.null(change$entry)) {
            order <- manifest$level_order
            manifest$level_order <- order[order != level]
        }
        files <- c(files, change$files)
    }
    if (!length(files) || !all(file.exists(files))) {
        stop("Expected existing tables")
    }
    pending <- tempfile(tmpdir = path)
    on.exit(unlink(pending))
    writeLines(json_text(manifest), pending, useBytes = TRUE)
    if (!file.rename(pending, file.path(path, "manifest.json"))) {
        stop("Cannot publish the updated manifest")
    }
    unlink(files, recursive = TRUE, expand = FALSE)
    invisible(path)
}

remove_from_level <- function(path, entry, remove) {
    directory <- level_directory(path, entry)
    files <- character()
    for (slot in names(remove)) {
        keys <- remove[[slot]]
        if (
            !slot %in% c("layers", "varm") ||
                !is.character(keys) ||
                !all(keys %in% names(entry[[slot]]))
        ) {
            stop("Unknown table in ", slot)
        }
        check_table_names(setNames(as.list(keys), keys), list())
        filenames <- paste0(keys, ".parquet")
        present <- entry[[slot]][keys]
        if (!all(vapply(present, `[[`, "", "file") == filenames)) {
            stop("Unexpected file names")
        }
        files <- c(files, file.path(directory, slot, filenames))
        order <- if (slot == "layers") "layer_order" else "varm_order"
        entry[[slot]][keys] <- NULL
        entry[[order]] <- entry[[order]][!entry[[order]] %in% keys]
    }
    if (!entry$primary_layer %in% entry$layer_order) {
        if (length(entry$apb$parse)) {
            stop("Cannot remove a source level's primary layer")
        }
        if (!length(entry$layer_order)) {
            return(empty_added_level(directory, entry, files))
        }
        entry$primary_layer <- entry$layer_order[[1L]]
    }
    list(entry = entry, files = files)
}

empty_added_level <- function(directory, entry, files) {
    if (length(entry$varm)) {
        stop("Cannot leave feature tables without a measurement")
    }
    axes <- file.path(directory, c(entry$obs$file, entry$var$file))
    existing <- list.files(
        directory,
        recursive = TRUE,
        full.names = TRUE,
        all.files = TRUE
    )
    if (!setequal(existing, c(axes, files))) {
        stop("The level contains other files")
    }
    list(entry = NULL, files = directory)
}
