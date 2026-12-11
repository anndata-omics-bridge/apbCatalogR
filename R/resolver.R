# Answer a request for a meaning from reviewed entries, without choosing
# silently; apb_catalog.resolver.

# A consumer's question: one level and location, and the key asked, NULL to ask
# for every key. A request for a key answers with that key's entries.
field_request <- function(level, location, key) {
    list(level = level, location = location, key = key)
}

# Whether an entry answers the request: an entry of the key asked for at its
# location.
request_admits <- function(request, entry) {
    selects <- is.na(request$location) ||
        entry$reference$location %in% READS[[request$location]]
    selects && (is.null(request$key) || identical(entry$key, request$key))
}

new_candidate <- function(entry) {
    list(
        entry_id = entry$entry_id,
        reference = entry$reference,
        key = entry$key
    )
}

# The answer to one request; only a resolved one carries a reference.
# `requirement` records the requirement a missing field had when the catalog
# enforced it at init.
Resolution <- R6Class(
    "Resolution",
    public = list(
        request = NULL,
        status = NULL,
        reference = NULL,
        candidates = NULL,
        reasons = NULL,
        requirement = NA_character_,

        initialize = function(
            request,
            status,
            reference = NULL,
            candidates = list(),
            reasons = character(0)
        ) {
            self$request <- request
            self$status <- status
            self$reference <- reference
            self$candidates <- candidates
            self$reasons <- reasons
        },

        # The distinct keys the candidates have; an unreviewed level signals
        # UnresolvedField.
        offered = function() {
            if (self$status == "unknown" && length(self$candidates) == 0L) {
                stop(unresolved_field(self))
            }
            sort_c(unique(vapply(
                self$candidates,
                function(candidate) candidate$key,
                character(1)
            )))
        },

        # The reference, NULL when the field is missing; ambiguous and unknown
        # answers signal UnresolvedField.
        found = function() {
            if (self$status %in% c("ambiguous", "unknown")) {
                stop(unresolved_field(self))
            }
            self$reference
        }
    )
)

# Resolve only when exactly one entry matches and none is pending.
resolve_entries <- function(entries, pending, request, missing) {
    matches <- lapply(
        Filter(function(entry) request_admits(request, entry), entries),
        new_candidate
    )
    waiting <- Filter(
        function(found) request_admits(request, found$entry),
        pending
    )
    candidates <- c(
        matches,
        lapply(waiting, function(found) new_candidate(found$entry))
    )
    unresolved <- function(status, reasons) {
        Resolution$new(
            request,
            status,
            candidates = candidates,
            reasons = reasons
        )
    }
    if (length(matches) > 1L) {
        return(unresolved("ambiguous", ambiguous_reason(matches)))
    }
    if (length(waiting) > 0L) {
        return(unresolved("unknown", pending_reasons(waiting)))
    }
    if (length(matches) == 1L) {
        return(Resolution$new(
            request,
            "resolved",
            reference = matches[[1L]]$reference,
            candidates = candidates
        ))
    }
    Resolution$new(request, "missing", reasons = missing)
}

# Why several entries match: their names.
ambiguous_reason <- function(matches) {
    names <- vapply(
        matches,
        function(candidate) candidate$reference$name,
        character(1)
    )
    sprintf(
        "%d entries match: %s",
        length(matches),
        paste(names, collapse = ", ")
    )
}

# Why pending entries leave a request unknown, each reason once.
pending_reasons <- function(waiting) {
    unique(vapply(waiting, function(found) found$reason, character(1)))
}

# How a level is bound to its set. Each view answers resolve(request) and
# carries its level, entries and software version pattern.

# A level with a reviewed rule; `entries` are those whose fields the level
# holds. `pending` entries belong to producers that have not run; a request they
# would answer is unknown until the producer runs, or, with `absent_pending`, as
# `get` asks, missing.
ReviewedLevel <- R6Class(
    "ReviewedLevel",
    public = list(
        level = NULL,
        rule = NULL,
        entries = NULL,
        pending = NULL,

        initialize = function(level, rule, entries, pending = list()) {
            self$level <- level
            self$rule <- rule
            self$entries <- entries
            self$pending <- pending
        },

        resolve = function(request, absent_pending = FALSE) {
            variant <- self$rule$variant
            missing <- sprintf(
                "no reviewed %s %s entry on %s matches",
                self$rule$vendor$software_name,
                variant$software_version_pattern,
                self$level
            )
            pending <- if (absent_pending) list() else self$pending
            resolve_entries(self$entries, pending, request, missing)
        }
    ),
    active = list(
        software_version_pattern = function() {
            self$rule$variant$software_version_pattern
        }
    )
)

# A level of a set without vendor entries, answered by APB's own fields
# alone.
ProducedLevel <- R6Class(
    "ProducedLevel",
    public = list(
        level = NULL,
        software_name = NULL,
        software_version_pattern = NULL,
        entries = NULL,
        pending = NULL,

        initialize = function(
            level,
            software,
            pattern,
            entries,
            pending = list()
        ) {
            self$level <- level
            self$software_name <- software
            self$software_version_pattern <- pattern
            self$entries <- entries
            self$pending <- pending
        },

        resolve = function(request, absent_pending = FALSE) {
            resolve_entries(
                self$entries,
                if (absent_pending) list() else self$pending,
                request,
                sprintf("no entry on %s matches", self$level)
            )
        }
    )
)

# A level whose meanings cannot be established, so every answer is unknown.
UnreviewedLevel <- R6Class(
    "UnreviewedLevel",
    public = list(
        level = NULL,
        software_name = NULL,
        software_version_pattern = NULL,
        reason = NULL,
        entries = list(),

        initialize = function(level, software, pattern, reason) {
            self$level <- level
            self$software_name <- software
            self$software_version_pattern <- pattern
            self$reason <- reason
        },

        resolve = function(request, absent_pending = FALSE) {
            Resolution$new(request, "unknown", reasons = self$reason)
        }
    )
)

# A requested level the result does not contain.
AbsentLevel <- R6Class(
    "AbsentLevel",
    public = list(
        level = NULL,

        initialize = function(level) {
            self$level <- level
        },

        resolve = function(request, absent_pending = FALSE) {
            Resolution$new(
                request,
                "missing",
                reasons = sprintf("the result has no %s level", self$level)
            )
        }
    )
)
