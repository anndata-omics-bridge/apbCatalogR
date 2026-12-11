# Reviewed meanings of retained APB fields, per vendor and software version;
# apb_catalog.source and .vocabulary.

# The locations a request reads: var and varm both hold one value per feature.
READS <- list(
    obs = "obs",
    layers = "layers",
    var = c("var", "varm"),
    varm = "varm"
)

new_reference <- function(found) {
    list(
        level = found$level,
        location = found$location,
        name = found$name %||% NA_character_,
        table = found$table %||% NA_character_,
        prefix = found$prefix %||% NA_character_
    )
}

# The location, varm table and name a level's retained fields are indexed by, as
# one string.
address_key <- function(location, table, name) {
    if (length(name) == 0L) {
        return(character(0))
    }
    paste(location, ifelse(is.na(table), "", table), name, sep = "\x1f")
}

reference_key <- function(reference) {
    if (is.na(reference$name)) {
        stop("the reference is not bound to a column", call. = FALSE)
    }
    address_key(reference$location, reference$table, reference$name)
}

# A ";"-separated list of one CSV cell; none when the cell is empty.
cell_list <- function(text, separator = ";") {
    if (identical(text, "")) {
        character(0)
    } else {
        strsplit(text, separator, fixed = TRUE)[[1L]]
    }
}

# A fields.csv row's entry id: its source, location and name joined by `/`.
row_entry_ids <- function(rows) {
    paste(rows$source, rows$location, rows$name, sep = "/")
}

# A set's keys from its keys.csv rows: each the name callers ask by, what it
# means and its controlled-vocabulary accessions.
set_keys <- function(rows) {
    keys <- lapply(seq_len(nrow(rows)), function(index) {
        list(
            key = rows$key[[index]],
            definition = rows$definition[[index]],
            cv_accession = cell_list(rows$cv_accession[[index]])
        )
    })
    setNames(keys, rows$key)
}

# The requirement rows of a set's key_locations.csv: one per key location that
# states one.
key_requirements <- function(rows) {
    stated <- rows[rows$requirement != "", , drop = FALSE]
    lapply(seq_len(nrow(stated)), function(index) {
        parts <- strsplit(stated$location[[index]], "/", fixed = TRUE)[[1L]]
        list(
            level = parts[[1L]],
            location = parts[[2L]],
            key = stated$key[[index]],
            requirement = stated$requirement[[index]]
        )
    })
}

# One entry from its fields.csv row: its id is the row's source, location and
# name joined by `/`.
field_entry <- function(row) {
    entry_id <- row_entry_ids(row)
    named <- entry_id_fields(entry_id)
    reference <- list(
        level = named$level,
        location = named$attribute,
        table = named$table
    )
    if (endsWith(named$name, "*")) {
        reference$prefix <- sub("\\*$", "", named$name)
    } else {
        reference$name <- named$name
    }
    list(
        entry_id = entry_id,
        software_version_pattern = version_patterns(
            named$source,
            named$version
        ),
        reference = new_reference(reference),
        key = row$key
    )
}

# Who an entry comes from: the software, an app, or annotation:<convention>, the
# first field of its id.
entry_source <- function(entry) {
    sub("/.*$", "", entry$entry_id)
}

# The entry bound to one level's column: its reference and the column of its id.
bound_entry <- function(entry, name) {
    reference <- entry$reference
    entry$entry_id <- paste0(sub("/[^/]*$", "", entry$entry_id), "/", name)
    entry$reference <- list(
        level = reference$level,
        location = reference$location,
        name = name,
        table = reference$table,
        prefix = NA_character_
    )
    entry
}

# One vendor's entries per software of versions.csv, each reviewing every level
# the bundle's entries name for its versions, when the set has vendor entries;
# none otherwise.
vendor_entries <- function(entries) {
    if (length(entries) == 0L) {
        return(list())
    }
    levels <- rule_levels()
    software <- unique(vapply(
        levels,
        function(found) found$software_name,
        character(1)
    ))
    lapply(software, function(vendor) {
        variants <- Filter(
            function(found) found$software_name == vendor,
            levels
        )
        list(
            type = "vendor",
            label = vendor,
            software_name = vendor,
            variants = lapply(variants, function(found) {
                list(
                    level = found$level,
                    software_version_pattern = found$software_version_pattern
                )
            }),
            entries = entries[[vendor]] %||% list()
        )
    })
}

# An app's entries, such as apb-fasta's; the set's sets.csv row names the run it
# waits for and what to run.
producer_entries <- function(producer, entries, head) {
    list(
        type = "producer",
        label = producer,
        producer = producer,
        requires = cell_list(head$requires, "."),
        instruction = if (identical(head$instruction, "")) {
            NA_character_
        } else {
            head$instruction
        },
        entries = entries
    )
}

# One annotation convention's entries, found by column-name prefix.
annotation_entries <- function(convention, entries) {
    list(
        type = "annotation",
        label = paste0("annotation:", convention),
        convention = convention,
        entries = entries
    )
}

# A set's vocabulary from its sets.csv row: what its fields are, and the prefix
# that asks it alone.
set_vocabulary <- function(head) {
    list(prefix = head$prefix, definition = head$definition)
}

# The entries reviewed for one of a vendor's rule variants.
variant_entries <- function(vendor, variant) {
    Filter(
        function(entry) {
            variant$software_version_pattern %in%
                entry$software_version_pattern &&
                entry$reference$level == variant$level
        },
        vendor$entries
    )
}

# The entries an app or an annotation convention supplies on one level, those
# of every level included.
entries_on <- function(source, level) {
    Filter(Negate(is.null), lapply(source$entries, entry_on, level = level))
}

# The entry on one level: itself, an entry of every level (`*`) taking that
# level in its reference and id, or NULL on another level.
entry_on <- function(entry, level) {
    if (entry$reference$level == level) {
        return(entry)
    }
    if (entry$reference$level != ANY_VERSION) {
        return(NULL)
    }
    fields <- strsplit(entry$entry_id, "/", fixed = TRUE)[[1L]]
    fields[[3L]] <- level
    entry$entry_id <- paste(fields, collapse = "/")
    entry$reference$level <- level
    entry
}

# Whether a result's metadata records a producer's run.
producer_ran <- function(producer, metadata) {
    has_path(metadata, as.character(unlist(producer$requires)))
}

# Whether nested named lists hold the path of keys, each key but the last naming
# a named list.
has_path <- function(section, keys) {
    if (length(keys) == 0L) {
        return(TRUE)
    }
    if (!(keys[[1L]] %in% names(section))) {
        return(FALSE)
    }
    if (length(keys) == 1L) {
        return(TRUE)
    }
    inner <- section[[keys[[1L]]]]
    if (!is.list(inner) || is.null(names(inner))) {
        return(FALSE)
    }
    has_path(inner, keys[-1L])
}

pending_reason <- function(producer) {
    sprintf(
        "%s has not run on this result; %s",
        producer$producer,
        producer$instruction
    )
}

annotation_applies <- function(annotation, metadata) {
    annotation$convention %in% names(metadata)
}

# Whether an entry on a requirement row's level answers the row.
row_describes <- function(row, entry) {
    entry$reference$level %in%
        c(row$level, ANY_VERSION) &&
        entry$reference$location %in% READS[[row$location]] &&
        identical(entry$key, row$key)
}

# One packaged set: its vocabulary, keys, vendor, producer and annotation
# entries and requirements, indexed by software and version. Producers hold the
# fields apps write after conversion and annotations the sample-annotation
# fields; both apply to every software version. A set made only of them has no
# vendor entries and needs no review.
LoadedSet <- R6Class(
    "LoadedSet",
    public = list(
        name = NULL,
        vocabulary = NULL,
        keys = NULL,
        description = NULL,
        vendors = NULL,
        producers = NULL,
        annotations = NULL,
        requirements = NULL,

        initialize = function(bundle, name) {
            rows <- function(table) {
                found <- table_rows(bundle, table)
                found[found$set == name, , drop = FALSE]
            }
            head <- set_head(rows("sets"), name)
            by_source <- source_entries(rows("fields"))
            sources <- names(by_source)
            annotation <- startsWith(sources, "annotation:")
            app <- !annotation & sources == head$producer
            self$name <- name
            self$vocabulary <- set_vocabulary(head)
            self$keys <- set_keys(rows("keys"))
            self$description <- list(
                purpose = head$purpose,
                used_by = cell_list(head$used_by)
            )
            self$vendors <- vendor_entries(by_source[!annotation & !app])
            self$producers <- lapply(which(app), function(index) {
                producer_entries(sources[[index]], by_source[[index]], head)
            })
            self$annotations <- lapply(which(annotation), function(index) {
                annotation_entries(
                    sub("^annotation:", "", sources[[index]]),
                    by_source[[index]]
                )
            })
            self$requirements <- key_requirements(rows("key_locations"))
            private$by_version <- reviewed_versions(self$vendors)
        },

        # Every source of the set: vendors, producers and annotations.
        sources = function() {
            c(self$vendors, self$producers, self$annotations)
        },

        # The rule reviewed for one software version's level, or NULL.
        reviewed = function(software, pattern, level) {
            private$by_version[[paste(software, pattern, level, sep = "\x1f")]]
        },

        # One of the set's keys; an unknown name signals an error naming the
        # set's keys.
        key = function(name) {
            found <- self$keys[[name]]
            if (is.null(found)) {
                known <- paste(sort_c(names(self$keys)), collapse = ", ")
                stop(
                    sprintf("unknown key '%s'; keys: %s", name, known),
                    call. = FALSE
                )
            }
            found
        }
    ),
    active = list(
        # Whether a level answers only once the set's vendor entries reviewed
        # its rule.
        needs_review = function() length(self$vendors) > 0L
    ),
    private = list(by_version = list())
)

# The sets.csv row describing the set; an unknown set signals an error naming
# the packaged ones.
set_head <- function(head, name) {
    if (nrow(head) != 1L) {
        stop(
            sprintf(
                "unknown set '%s'; packaged: %s",
                name,
                paste(set_names(), collapse = ", ")
            ),
            call. = FALSE
        )
    }
    head
}

# A set's entries from its fields.csv rows, one entry per row, grouped by the
# source their ids name, in the order the sources first appear.
source_entries <- function(rows) {
    entries <- lapply(seq_len(nrow(rows)), function(index) {
        field_entry(rows[index, , drop = FALSE])
    })
    named_sources <- vapply(entries, entry_source, character(1))
    split(entries, factor(named_sources, levels = unique(named_sources)))
}

# Each vendor's reviewed rule levels, by software, version pattern and level.
reviewed_versions <- function(vendors) {
    found <- concat(lapply(vendors, function(vendor) {
        lapply(vendor$variants, function(variant) {
            list(vendor = vendor, variant = variant)
        })
    }))
    keys <- vapply(
        found,
        function(one) {
            paste(
                one$vendor$software_name,
                one$variant$software_version_pattern,
                one$variant$level,
                sep = "\x1f"
            )
        },
        character(1)
    )
    named_last(found, keys)
}

load_set <- function(name) {
    bundle <- current_bundle()
    bundle$memo(paste0("set:", name), function() LoadedSet$new(bundle, name))
}

set_names <- function() {
    table_rows(current_bundle(), "sets")$set
}

# One catalog table of the bundle, as a data frame of strings with empty cells
# as "", read once.
table_rows <- function(bundle, table) {
    bundle$memo(paste0("table:", table), function() {
        read.csv(
            file.path(bundle$dir, "data", paste0(table, ".csv")),
            colClasses = "character",
            na.strings = character(0),
            check.names = FALSE,
            encoding = "UTF-8"
        )
    })
}
