# Admin: plan and apply elimination updates to the castaways tab ----
#
# Planning is pure (data in, plan out) so it can be tested and shared by the
# Admin page and the `record-eliminations` skill script. Applying is the only
# code in the package that writes to the Google Sheet.

.admin_max_day <- 50
.admin_write_scopes <- "https://www.googleapis.com/auth/spreadsheets"


#' Plan Elimination Updates
#'
#' Validates proposed `castaway_day` / `castaway_tie_breaker` values for one
#' season against the current castaways tab and returns the cell changes to
#' make. Nothing is written. No-op rows (values already in the sheet) are
#' dropped.
#'
#' @param castaways The full castaways tab, as read from the sheet
#' @param szn Season number to update
#' @param changes Data frame with `castaway_id`, `new_day` and `new_tb`
#'   (`NA` for no tie-breaker)
#' @param allow_corrections Logical; allow changing castaways who already have
#'   a day, and days earlier than the latest recorded day
#'
#' @return List with `plan` (rows to write, including `sheet_row`), `after`
#'   (the season as it would look), `errors`, `warnings` and `ok`
#'
#' @export
admin_plan_eliminations <- function(castaways, szn, changes, allow_corrections = FALSE) {
    rows <- which(castaways$season == szn)
    if (!length(rows)) {
        return(.admin_plan_result(errors = glue::glue("Season {szn} isn't in the castaways tab.")))
    }

    current <- castaways[rows, ] |>
        dplyr::transmute(
            castaway_id = as.character(castaway_id),
            castaway_name = as.character(castaway_name),
            castaway_day = as.numeric(castaway_day),
            castaway_tie_breaker = as.numeric(castaway_tie_breaker),
            sheet_row = rows + 1L
        )
    changes <- .admin_normalize_changes(changes)

    input_errors <- .admin_input_errors(current, changes)
    if (length(input_errors)) return(.admin_plan_result(errors = input_errors))

    plan <- .admin_build_plan(current, changes)
    after <- .admin_simulate(current, plan)
    state <- .admin_season_state(after)

    ties <- .admin_tie_check(after)
    errors <- c(
        .admin_correction_errors(current, plan, allow_corrections),
        ties$errors,
        state$errors
    )
    .admin_plan_result(plan = plan, after = after, errors = errors, warnings = c(ties$warnings, state$warnings))
}


.admin_plan_result <- function(plan = NULL, after = NULL, errors = character(0), warnings = character(0)) {
    plan <- plan %||% dplyr::tibble(
        castaway_id = character(), castaway_name = character(), sheet_row = integer(),
        castaway_day = numeric(), castaway_tie_breaker = numeric(),
        new_day = numeric(), new_tb = numeric()
    )
    errors <- as.character(errors)
    list(
        plan = plan,
        after = after,
        errors = errors,
        warnings = as.character(warnings),
        ok = length(errors) == 0 && nrow(plan) > 0
    )
}


.admin_normalize_changes <- function(changes) {
    dplyr::tibble(
        castaway_id = as.character(changes$castaway_id),
        new_day = suppressWarnings(as.numeric(changes$new_day)),
        new_tb = suppressWarnings(as.numeric(changes$new_tb))
    )
}


.admin_is_whole <- function(x, min, max = Inf) {
    !is.na(x) & x == round(x) & x >= min & x <= max
}


.admin_input_errors <- function(current, changes) {
    unknown <- setdiff(changes$castaway_id, current$castaway_id)
    dupes <- unique(changes$castaway_id[duplicated(changes$castaway_id)])
    bad_day <- changes$castaway_id[!is.na(changes$new_day) & !.admin_is_whole(changes$new_day, 1, .admin_max_day)]
    bad_tb <- changes$castaway_id[!is.na(changes$new_tb) & !.admin_is_whole(changes$new_tb, 1)]
    tb_no_day <- changes$castaway_id[is.na(changes$new_day) & !is.na(changes$new_tb)]

    c(
        if (length(unknown)) glue::glue("Unknown castaway for this season: {toString(unknown)}"),
        if (length(dupes)) glue::glue("Castaway listed more than once: {toString(dupes)}"),
        if (length(bad_day)) glue::glue("Day must be a whole number from 1 to {.admin_max_day}: {toString(bad_day)}"),
        if (length(bad_tb)) glue::glue("Tie-breaker must be a whole number of 1 or more: {toString(bad_tb)}"),
        if (length(tb_no_day)) glue::glue("Tie-breaker given without a day: {toString(tb_no_day)}")
    )
}


.admin_same <- function(a, b) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
}


.admin_build_plan <- function(current, changes) {
    current |>
        dplyr::inner_join(changes, by = "castaway_id") |>
        dplyr::filter(!(.admin_same(castaway_day, new_day) & .admin_same(castaway_tie_breaker, new_tb))) |>
        dplyr::select(castaway_id, castaway_name, sheet_row, castaway_day, castaway_tie_breaker, new_day, new_tb)
}


.admin_simulate <- function(current, plan) {
    current |>
        dplyr::left_join(dplyr::select(plan, castaway_id, new_day, new_tb), by = "castaway_id") |>
        dplyr::mutate(
            changed = castaway_id %in% plan$castaway_id,
            castaway_day = dplyr::if_else(changed, new_day, castaway_day),
            castaway_tie_breaker = dplyr::if_else(changed, new_tb, castaway_tie_breaker)
        ) |>
        dplyr::select(-new_day, -new_tb, -changed)
}


.admin_correction_errors <- function(current, plan, allow_corrections) {
    if (allow_corrections || !nrow(plan)) return(character(0))

    # filling in a missing tie-breaker on an unchanged day is normal (a new tie formed)
    fills_tb <- .admin_same(plan$castaway_day, plan$new_day) & is.na(plan$castaway_tie_breaker)
    recorded <- plan$castaway_id[!is.na(plan$castaway_day) & !fills_tb]
    untouched <- current[!current$castaway_id %in% plan$castaway_id, ]
    latest <- max(c(0, untouched$castaway_day), na.rm = TRUE)
    too_early <- plan$castaway_id[is.na(plan$castaway_day) & !is.na(plan$new_day) & plan$new_day < latest]

    c(
        if (length(recorded)) glue::glue(
            "Already recorded: {toString(recorded)}. Turn on corrections to change them."
        ),
        if (length(too_early)) glue::glue(
            "Day earlier than the latest recorded day ({latest}): {toString(too_early)}. Turn on corrections if this fixes history."
        )
    )
}


# Same-day castaways each need a tie-breaker (1 = lasted longest). Equal
# tie-breakers on the same day record a true tie (e.g. runners-up with the
# same number of jury votes): allowed, but called out in the preview.
.admin_tie_check <- function(after) {
    out <- after[!is.na(after$castaway_day), ]
    tied_days <- sort(unique(out$castaway_day[duplicated(out$castaway_day)]))
    groups <- lapply(tied_days, function(day) out[out$castaway_day == day, ])

    missing <- Filter(function(grp) anyNA(grp$castaway_tie_breaker), groups)
    true_ties <- Filter(function(grp) !anyNA(grp$castaway_tie_breaker) && anyDuplicated(grp$castaway_tie_breaker), groups)

    list(
        errors = vapply(missing, function(grp) as.character(glue::glue(
            "Day {grp$castaway_day[1]}: {toString(grp$castaway_id)} each need a tie-breaker (1 = lasted longest; use the same number for a true tie)"
        )), character(1)),
        warnings = unlist(lapply(true_ties, function(grp) {
            tb <- grp$castaway_tie_breaker
            tied <- tb[duplicated(tb)]
            vapply(unique(tied), function(t) as.character(glue::glue(
                "Day {grp$castaway_day[1]}: {toString(grp$castaway_id[tb == t])} share tie-breaker {t}, a true tie. Tied pool winners split the pot."
            )), character(1))
        }))
    )
}


.admin_season_state <- function(after) {
    remaining <- sum(is.na(after$castaway_day))
    if (remaining == 1) {
        return(list(errors = character(0), warnings = paste(
            "1 castaway is left without a day. At the finale, give every finalist the final day",
            "with tie-breakers 1 (Sole Survivor), 2, 3."
        )))
    }
    if (remaining > 0) return(list(errors = character(0), warnings = character(0)))

    final <- after[after$castaway_day == max(after$castaway_day), ]
    winner <- final$castaway_name[!is.na(final$castaway_tie_breaker) & final$castaway_tie_breaker == 1]
    if (length(winner) != 1) {
        return(list(errors = "Season would be complete but has no single winner (tie-breaker 1 on the final day).",
                    warnings = character(0)))
    }
    list(errors = character(0), warnings = glue::glue("Season complete. Sole Survivor: {winner}"))
}


#' Apply an Elimination Plan to the Google Sheet
#'
#' Writes each planned row's `castaway_day` and `castaway_tie_breaker` cells.
#' Before each write, the row's `castaway_id` is read back from the live sheet
#' and the write is aborted if it doesn't match, in case the sheet was sorted
#' or edited after planning. Authenticates with write scope only for the
#' duration of the call, then restores read-only auth.
#'
#' @param plan `plan` element from [admin_plan_eliminations()]
#' @param sheet_id Spreadsheet id
#'
#' @return The plan, invisibly. Errors (via `cli::cli_abort`) on auth or guard failure.
#'
#' @export
admin_apply_eliminations <- function(plan, sheet_id = survivor_sheet_id()) {
    if (!nrow(plan)) return(invisible(plan))

    on.exit(.admin_restore_read_auth(), add = TRUE) # registered first so a failed write auth is restored too
    gs_auth_write()

    header <- names(googlesheets4::read_sheet(sheet_id, sheet = "castaways", n_max = 0))
    cols <- .admin_col_letters(header, c("castaway_id", "castaway_day", "castaway_tie_breaker"))

    purrr::walk(seq_len(nrow(plan)), function(i) {
        .admin_apply_row(plan[i, ], cols, sheet_id)
    })
    invisible(plan)
}


.admin_restore_read_auth <- function() {
    tryCatch(
        gs_auth(),
        error = function(e) cli::cli_alert_danger("[admin] couldn't restore read-only Sheets auth: {conditionMessage(e)}")
    )
}


.admin_col_letters <- function(header, columns) {
    idx <- match(columns, header)
    if (anyNA(idx)) {
        cli::cli_abort("Castaways tab is missing column(s): {columns[is.na(idx)]}")
    }
    stats::setNames(LETTERS[idx], columns)
}


.admin_apply_row <- function(row, cols, sheet_id) {
    live <- googlesheets4::range_read(
        sheet_id, sheet = "castaways",
        range = paste0(cols[["castaway_id"]], row$sheet_row),
        col_names = FALSE
    )
    live_id <- if (ncol(live) && nrow(live)) as.character(live[[1]][1]) else NA_character_
    if (!identical(live_id, row$castaway_id)) {
        cli::cli_abort(c(
            "Sheet changed since the preview: row {row$sheet_row} holds {.val {live_id}}, expected {.val {row$castaway_id}}.",
            i = "Nothing more was written. Reload and preview again."
        ))
    }

    .admin_write_cell(sheet_id, paste0(cols[["castaway_day"]], row$sheet_row), row$new_day)
    .admin_write_cell(sheet_id, paste0(cols[["castaway_tie_breaker"]], row$sheet_row), row$new_tb)
    cli::cli_alert_success("[admin] season row {row$sheet_row}: {row$castaway_id} -> day {row$new_day}, tie-breaker {row$new_tb}")
}


.admin_write_cell <- function(sheet_id, range, value) {
    googlesheets4::range_write(
        sheet_id,
        data = data.frame(x = value),
        sheet = "castaways",
        range = range,
        col_names = FALSE,
        reformat = FALSE
    )
}


#' Authenticate With Google Sheets for Writing
#'
#' Service-account-only auth with the read/write spreadsheets scope. Used only
#' by [admin_apply_eliminations()]; the app's normal reads use the read-only
#' [gs_auth()].
#'
#' @param svc_acct_json_path Path to the service account json
#' @param gargle_creds_env_name Env var with the base64 encoded service account json
gs_auth_write <- function(
    svc_acct_json_path = ".secrets/gcp-service-account.json",
    gargle_creds_env_name = "GCP_SERVICE_ACCOUNT_KEY_BASE64"
) {
    if (file.exists(svc_acct_json_path)) {
        googlesheets4::gs4_auth(path = svc_acct_json_path, scopes = .admin_write_scopes)
        return(invisible(TRUE))
    }
    json_key_b64 <- Sys.getenv(gargle_creds_env_name)
    if (nzchar(json_key_b64)) {
        json_key <- rawToChar(base64enc::base64decode(json_key_b64))
        googlesheets4::gs4_auth(path = json_key, scopes = .admin_write_scopes)
        return(invisible(TRUE))
    }
    cli::cli_abort("No service account credentials for writing to Google Sheets.")
}
