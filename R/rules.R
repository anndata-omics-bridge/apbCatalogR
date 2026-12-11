# The software versions apb2 converts, as apb-catalog's build wrote them to
# versions.csv, and the levels the bundle's entries name for each;
# apb_catalog.rules.

# Every software version apb2 has a rule for, in apb2's order: its label, which
# entries name, and the rule's version pattern, which a converted result stores.
software_versions <- function() {
    bundle <- current_bundle()
    bundle$memo("versions", function() {
        rows <- table_rows(bundle, "versions")
        lapply(seq_len(nrow(rows)), function(index) {
            list(
                software_name = rows$software[[index]],
                version = rows$version[[index]],
                software_version_pattern = rows$software_version_pattern[[
                    index
                ]]
            )
        })
    })
}

# An entry id's version for every version of its source, later ones included,
# and its level for every level, which only an app's or an annotation
# convention's entries name.
ANY_VERSION <- "*"
ID_FIELDS <- c("source", "version", "level", "attribute", "key", "column")

# An entry id's fields, built as CPE names are:
# <source>/<version>/<level>/<attribute>/<key>/<column>, six fields of one value
# each. A layer's name is its key and a varm column's table is its key; obs and
# var have none. `name` is the layer or column; a trailing `*` matches obs
# columns by prefix.
entry_id_fields <- function(text) {
    fields <- setNames(strsplit(text, "/", fixed = TRUE)[[1L]], ID_FIELDS)
    attribute <- fields[["attribute"]]
    list(
        source = fields[["source"]],
        version = fields[["version"]],
        level = fields[["level"]],
        attribute = attribute,
        table = if (attribute == "varm") fields[["key"]] else NA_character_,
        name = if (attribute == "layers") {
            fields[["key"]]
        } else {
            fields[["column"]]
        }
    )
}

# Every level an entry names for a software version: versions in versions.csv's
# order, each version's levels in the order the entries first name them; `*`
# names every version of its source.
rule_levels <- function() {
    bundle <- current_bundle()
    bundle$memo("rule_levels", function() {
        rows <- table_rows(bundle, "fields")
        entry_ids <- unique(paste(
            rows$source,
            rows$location,
            rows$name,
            sep = "/"
        ))
        ids <- Filter(
            function(found) found$level != ANY_VERSION,
            lapply(entry_ids, entry_id_fields)
        )
        sources <- vapply(ids, function(found) found$source, character(1))
        labels <- vapply(ids, function(found) found$version, character(1))
        levels <- vapply(ids, function(found) found$level, character(1))
        concat(lapply(software_versions(), function(version) {
            named <- sources == version$software_name &
                labels %in% c(ANY_VERSION, version$version)
            lapply(unique(levels[named]), function(level) {
                list(
                    software_name = version$software_name,
                    software_version_pattern = version$software_version_pattern,
                    version = version$version,
                    level = level
                )
            })
        }))
    })
}

# The rule levels of one software whose version pattern admits a version.
rules_matching <- function(software, version) {
    Filter(
        function(found) {
            tolower(found$software_name) == tolower(software) &&
                grepl(found$software_version_pattern, version, perl = TRUE)
        },
        rule_levels()
    )
}

# The rule version patterns an entry id's version names: one for a label, and
# for `*` every pattern of the software, none for an app or an annotation
# convention.
version_patterns <- function(software, version) {
    found <- Filter(
        function(found) {
            identical(found$software_name, software) &&
                (version == ANY_VERSION || identical(found$version, version))
        },
        software_versions()
    )
    vapply(found, function(found) found$software_version_pattern, character(1))
}

# The concise reading of one rule's software version pattern.
version_label <- function(pattern) {
    found <- Find(
        function(found) identical(found$software_version_pattern, pattern),
        software_versions()
    )
    if (!is.null(found)) {
        return(found$version)
    }
    stop(
        sprintf("no packaged rule declares the version pattern '%s'", pattern),
        call. = FALSE
    )
}
