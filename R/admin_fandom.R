# Admin: suggest elimination updates from the Survivor Fandom wiki ----
#
# The season page's "Castaways" wikitable lists castaways in elimination order,
# with a Finish cell ending in "Day N" (e.g. "5th Voted Out<br />Day 12").
# Finalists have no day; the season length comes from the infobox `days`.
# Suggestions are only a pre-fill: the admin reviews them before anything is
# written.

.fandom_api <- "https://survivor.fandom.com/api.php"
.fandom_timeout_seconds <- 15


#' Fetch Season Results From Fandom
#'
#' @param szn Season number
#'
#' @return List with `castaways` (tibble: `order`, `fandom_name`, `day`,
#'   `sole_survivor`) and `final_day`, or `NULL` if the page couldn't be read
#'
#' @export
fandom_season_results <- function(szn) {
    page <- sub(".*/wiki/", "", make_season_fandom_link(szn))
    wikitext <- .fandom_season_wikitext(page)
    if (is.null(wikitext)) return(NULL)
    list(
        castaways = .fandom_parse_castaways(wikitext),
        final_day = .fandom_season_days(wikitext)
    )
}


.fandom_season_wikitext <- function(page) {
    url <- paste0(
        .fandom_api, "?action=parse&prop=wikitext&format=json&formatversion=2&page=",
        utils::URLencode(page, reserved = TRUE)
    )
    # Shiny is single-process: don't let a hung request stall every session
    old <- options(timeout = .fandom_timeout_seconds)
    on.exit(options(old), add = TRUE)
    res <- tryCatch(
        jsonlite::fromJSON(url, simplifyVector = FALSE),
        error = function(e) {
            cli::cli_alert_warning("Failed to fetch Fandom page {page}: {e$message}")
            NULL
        }
    )
    if (is.null(res) || !is.null(res$error)) {
        if (!is.null(res$error)) cli::cli_alert_warning("Fandom API error for {page}: {res$error$info}")
        return(NULL)
    }
    res$parse$wikitext
}


.fandom_parse_castaways <- function(wikitext) {
    empty <- dplyr::tibble(order = integer(), fandom_name = character(), day = numeric(), sole_survivor = logical())
    start <- regexpr("==\\s*Castaways\\s*==", wikitext)
    if (start < 0) return(empty)
    section <- substring(wikitext, start)
    table_end <- regexpr("\n\\|\\}", section)
    if (table_end > 0) section <- substring(section, 1, table_end)

    blocks <- strsplit(section, "\n\\|-")[[1]][-1]
    names <- vapply(blocks, .fandom_block_name, character(1), USE.NAMES = FALSE)
    keep <- !is.na(names)
    if (!any(keep)) return(empty)

    dplyr::tibble(
        order = seq_len(sum(keep)),
        fandom_name = names[keep],
        day = vapply(blocks[keep], .fandom_block_day, numeric(1), USE.NAMES = FALSE),
        sole_survivor = grepl("Sole Survivor", blocks[keep], fixed = TRUE)
    )
}


.fandom_block_name <- function(block) {
    m <- regmatches(block, regexec("'''\\[\\[([^]|]+)", block))[[1]]
    if (length(m) < 2) NA_character_ else trimws(m[2])
}


.fandom_block_day <- function(block) {
    # last "Day N" in the row; earlier ones can appear in footnotes
    days <- regmatches(block, gregexpr("Day (\\d+)", block))[[1]]
    if (!length(days)) return(NA_real_)
    as.numeric(sub("Day ", "", days[length(days)]))
}


.fandom_season_days <- function(wikitext) {
    m <- regmatches(wikitext, regexec("\\|\\s*days\\s*=\\s*(\\d+)", wikitext))[[1]]
    if (length(m) < 2) NA_real_ else as.numeric(m[2])
}


.fandom_normalize_name <- function(x) {
    x <- gsub("\u00a0", " ", x)
    x <- tolower(x)
    x <- gsub("[^a-z0-9 ]", "", x)
    trimws(gsub("\\s+", " ", x))
}


#' Suggest Elimination Changes From Fandom Results
#'
#' Matches Fandom castaways to the season's castaways tab rows by name and
#' proposes `new_day` / `new_tb` wherever they differ from the sheet. Same-day
#' groups get tie-breakers from table order (listed later = lasted longer = 1).
#' Finalists get the final day, with 1 for the Sole Survivor.
#'
#' @param castaways The full castaways tab
#' @param szn Season number
#' @param fandom_castaways `castaways` element of [fandom_season_results()]
#' @param final_day `final_day` element of [fandom_season_results()]
#' @param include_recorded Logical; also suggest changes to castaways who
#'   already have a day in the sheet. Otherwise those disagreements are only
#'   reported in `warnings`.
#'
#' @return List with `changes` (tibble: `castaway_id`, `new_day`, `new_tb`) and `warnings`
#'
#' @export
admin_suggest_from_fandom <- function(castaways, szn, fandom_castaways, final_day, include_recorded = FALSE) {
    season_cast <- castaways[which(castaways$season == szn), ]
    exact_ids <- as.character(season_cast$castaway_id)[match(
        .fandom_normalize_name(fandom_castaways$fandom_name), .fandom_normalize_name(season_cast$castaway_name)
    )]
    matched <- dplyr::mutate(
        fandom_castaways,
        castaway_id = .fandom_match_ids(fandom_name, season_cast$castaway_name, as.character(season_cast$castaway_id))
    )
    partial <- matched[!is.na(matched$castaway_id) & is.na(exact_ids), ]
    partial_desc <- paste0(
        partial$fandom_name, " -> ",
        season_cast$castaway_name[match(partial$castaway_id, season_cast$castaway_id)]
    )

    unmatched <- matched$fandom_name[is.na(matched$castaway_id)]
    finale <- .fandom_finale_days(matched, final_day)
    # tie-breakers are ranked over everyone who left that day, matched or not
    suggested <- finale$castaways |>
        dplyr::filter(!is.na(day)) |>
        .fandom_assign_tie_breakers() |>
        dplyr::filter(!is.na(castaway_id))

    current <- dplyr::transmute(
        season_cast,
        castaway_id = as.character(castaway_id),
        castaway_day = as.numeric(castaway_day),
        castaway_tie_breaker = as.numeric(castaway_tie_breaker)
    )
    differs <- suggested |>
        dplyr::inner_join(current, by = "castaway_id") |>
        dplyr::filter(!(.admin_same(castaway_day, day) & .admin_same(castaway_tie_breaker, tb)))
    fills_tb <- .admin_same(differs$castaway_day, differs$day) & is.na(differs$castaway_tie_breaker)
    recorded <- differs[!is.na(differs$castaway_day) & !fills_tb, ]
    if (!include_recorded) differs <- differs[is.na(differs$castaway_day) | fills_tb, ]

    list(
        changes = dplyr::transmute(differs, castaway_id, new_day = day, new_tb = tb),
        warnings = c(
            if (length(unmatched)) glue::glue("No sheet castaway matches these Fandom names: {toString(unmatched)}"),
            if (nrow(partial)) glue::glue("Matched by first or last name only, check these: {toString(partial_desc)}"),
            if (nrow(recorded) && !include_recorded) glue::glue(
                "Fandom disagrees with what's already recorded for: {toString(.fandom_describe_diff(recorded))}. ",
                "Turn on corrections and suggest again to include them."
            ),
            finale$warnings
        )
    )
}


# Match Fandom names to sheet castaway ids: exact normalized name, then a
# last name or first name that is unique on both sides among the unmatched
.fandom_match_ids <- function(fandom_names, sheet_names, sheet_ids) {
    f_key <- .fandom_normalize_name(fandom_names)
    s_key <- .fandom_normalize_name(sheet_names)
    ids <- sheet_ids[match(f_key, s_key)]

    token <- function(key, which) vapply(strsplit(key, " "), function(w) {
        if (!length(w)) return(NA_character_)
        if (which == "last") w[length(w)] else w[1]
    }, character(1))

    for (which in c("last", "first")) {
        open_f <- which(is.na(ids))
        open_s <- which(!sheet_ids %in% ids)
        if (!length(open_f) || !length(open_s)) break
        f_tok <- token(f_key[open_f], which)
        s_tok <- token(s_key[open_s], which)
        unique_f <- !f_tok %in% f_tok[duplicated(f_tok)]
        unique_s <- s_tok[!s_tok %in% s_tok[duplicated(s_tok)]]
        hit <- unique_f & f_tok %in% unique_s
        ids[open_f[hit]] <- sheet_ids[open_s][match(f_tok[hit], s_tok)]
    }
    ids
}


.fandom_describe_diff <- function(rows) {
    fmt <- function(day, tb) ifelse(is.na(tb), paste("day", day), paste0("day ", day, " tb ", tb))
    paste0(rows$castaway_id, " (sheet ", fmt(rows$castaway_day, rows$castaway_tie_breaker),
           ", Fandom ", fmt(rows$day, rows$tb), ")")
}


.fandom_finale_days <- function(matched, final_day) {
    if (!any(matched$sole_survivor)) return(list(castaways = matched, warnings = character(0)))

    warnings <- character(0)
    if (is.na(final_day)) {
        final_day <- max(matched$day, na.rm = TRUE) + 1
        warnings <- glue::glue("Fandom didn't list the season length; assumed final day {final_day}.")
    }
    finalists <- is.na(matched$day)
    if (sum(finalists) > 2) {
        warnings <- c(warnings, paste(
            "Check the runner-up order (tie-breakers 2, 3) against the jury vote before applying.",
            "If runners-up got the same number of votes, it's a true tie: give them the same tie-breaker."
        ))
    }
    list(
        castaways = dplyr::mutate(matched, day = dplyr::if_else(finalists, final_day, day)),
        warnings = warnings
    )
}


.fandom_assign_tie_breakers <- function(suggested) {
    suggested |>
        dplyr::group_by(day) |>
        dplyr::mutate(
            # winner first, then later-listed (lasted longer) before earlier-listed
            tb = if (dplyr::n() > 1) {
                as.numeric(rank(-(order + sole_survivor * 1e6), ties.method = "first"))
            } else {
                NA_real_
            }
        ) |>
        dplyr::ungroup() |>
        dplyr::select(castaway_id, day, tb)
}
