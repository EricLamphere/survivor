# Admin page ----
#
# Password-gated (ADMIN_PASSWORD env var / Connect Cloud secret). Every
# server-side action re-checks the session's unlocked state; hiding the UI is
# not the protection.

.admin_password_env <- "ADMIN_PASSWORD"
.admin_max_attempts <- 5          # per session
.admin_global_max_failures <- 10  # across all sessions in this R process...
.admin_lockout_seconds <- 15 * 60 # ...locks every unlock for this long

# Process-level failure tracking, so opening new sessions doesn't reset the limit
.admin_lockout <- new.env(parent = emptyenv())


.admin_lockout_reset <- function() {
    assign("failures", 0, envir = .admin_lockout)
    assign("locked_until", as.POSIXct(NA), envir = .admin_lockout)
}
.admin_lockout_reset()


.admin_record_failure <- function(now = Sys.time()) {
    failures <- get("failures", envir = .admin_lockout) + 1
    if (failures >= .admin_global_max_failures) {
        assign("locked_until", now + .admin_lockout_seconds, envir = .admin_lockout)
        failures <- 0
        minutes <- .admin_lockout_seconds / 60
        cli::cli_alert_danger("[admin] too many failed unlocks; locking admin for {minutes} minutes")
    }
    assign("failures", failures, envir = .admin_lockout)
}


.admin_globally_locked <- function(now = Sys.time()) {
    until <- get("locked_until", envir = .admin_lockout)
    !is.na(until) && now < until
}


#' Is an Admin Password Configured?
#'
#' @export
admin_password_configured <- function() {
    nzchar(Sys.getenv(.admin_password_env))
}


#' Check an Admin Password Attempt
#'
#' @param attempt The password entered
#'
#' @return `TRUE` only if a password is configured and `attempt` matches it exactly
#'
#' @export
admin_check_password <- function(attempt) {
    expected <- Sys.getenv(.admin_password_env)
    if (!nzchar(expected)) return(FALSE)
    if (!is.character(attempt) || length(attempt) != 1 || is.na(attempt)) return(FALSE)
    identical(attempt, expected)
}


#' Admin Page UI
#'
#' @param id Module id
#'
#' @export
admin_ui <- function(id) {
    ns <- shiny::NS(id)
    shiny::tagList(
        shiny::h2(glue::glue("Admin {emoji::emoji('wrench')}")),
        shiny::uiOutput(ns("body"))
    )
}


.admin_login_ui <- function(ns, locked) {
    if (!admin_password_configured()) {
        return(shiny::p("Admin is turned off: no ADMIN_PASSWORD is configured on this server."))
    }
    if (locked) {
        return(shiny::p("Too many wrong passwords. Reload the page to try again."))
    }
    shiny::wellPanel(
        style = "max-width: 360px;",
        shiny::passwordInput(ns("password"), "Admin password"),
        shiny::actionButton(ns("unlock"), "Unlock", icon = shiny::icon("lock-open"))
    )
}


.admin_panel_ui <- function(ns) {
    shiny::tagList(
        shiny::h3("Record eliminations"),
        shiny::uiOutput(ns("season_status")),
        shiny::p(
            "Enter the day each castaway left (and a tie-breaker when several left the same day: 1 = lasted longest).",
            "Or pull suggestions from the Fandom wiki, then review them. Double-click a Day or Tie-breaker cell to edit."
        ),
        shiny::div(
            style = "display: flex; gap: 8px; flex-wrap: wrap; margin-bottom: 8px;",
            shiny::actionButton(ns("suggest"), "Suggest from Fandom", icon = shiny::icon("wand-magic-sparkles")),
            shiny::actionButton(ns("reload"), "Reset to sheet", icon = shiny::icon("rotate-left"))
        ),
        shiny::uiOutput(ns("suggest_notes")),
        DT::dataTableOutput(ns("draft_table")),
        shiny::checkboxInput(ns("allow_corrections"), "Allow corrections to castaways already recorded", value = FALSE),
        shiny::actionButton(ns("preview"), "Preview changes", icon = shiny::icon("eye"), class = "btn-primary"),
        shiny::uiOutput(ns("preview_out"))
    )
}


#' Admin Page Server
#'
#' @param id Module id
#' @param refresh_data The app's `refresh_data` reactive, so status reflects reloads
#' @param on_sheet_updated Function called after a successful write, to reload app data
#'
#' @export
admin_server <- function(id, refresh_data, on_sheet_updated) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        unlocked <- shiny::reactiveVal(FALSE)
        attempts <- shiny::reactiveVal(0)
        sheet <- shiny::reactiveVal(NULL)   # live castaways tab
        draft <- shiny::reactiveVal(NULL)   # editable copy for the current season
        plan <- shiny::reactiveVal(NULL)
        notes <- shiny::reactiveVal(character(0))

        output$body <- shiny::renderUI({
            if (unlocked()) .admin_panel_ui(ns) else .admin_login_ui(ns, attempts() >= .admin_max_attempts)
        })

        shiny::observeEvent(input$unlock, {
            if (attempts() >= .admin_max_attempts) return()
            if (.admin_globally_locked()) {
                shiny::showNotification("Admin is temporarily locked after too many wrong passwords. Try again later.", type = "error")
                return()
            }
            if (admin_check_password(input$password)) {
                unlocked(TRUE)
                .admin_load_sheet(sheet, draft, plan)
            } else {
                attempts(attempts() + 1)
                .admin_record_failure()
                cli::cli_alert_warning("[admin] failed unlock attempt {attempts()} in this session")
                shiny::showNotification("Wrong password.", type = "error")
            }
        })

        .admin_register_editing(input, output, unlocked, sheet, draft, plan, notes, refresh_data)
        .admin_register_apply(input, output, ns, unlocked, sheet, draft, plan, notes, refresh_data, on_sheet_updated)
    })
}


.admin_current_season <- function(castaways) {
    max(castaways$season, na.rm = TRUE)
}


.admin_load_sheet <- function(sheet, draft, plan) {
    castaways <- tryCatch(
        gs_get_srvivor_data("castaways"),
        error = function(e) {
            cli::cli_alert_danger("[admin] failed to read castaways tab: {e$message}")
            shiny::showNotification("Couldn't read the Google Sheet. Try again in a moment.", type = "error")
            NULL
        }
    )
    if (is.null(castaways)) return(invisible(FALSE))
    sheet(castaways)
    draft(.admin_draft_from_sheet(castaways))
    plan(NULL)
    invisible(TRUE)
}


.admin_draft_from_sheet <- function(castaways) {
    szn <- .admin_current_season(castaways)
    castaways[which(castaways$season == szn), ] |>
        dplyr::transmute(
            castaway_id = as.character(castaway_id),
            Castaway = as.character(castaway_name),
            Day = as.numeric(castaway_day),
            `Tie-breaker` = as.numeric(castaway_tie_breaker)
        ) |>
        dplyr::arrange(!is.na(Day), dplyr::desc(Day), `Tie-breaker`)
}


.admin_draft_changes <- function(draft) {
    dplyr::transmute(draft, castaway_id, new_day = Day, new_tb = `Tie-breaker`)
}


.admin_register_editing <- function(input, output, unlocked, sheet, draft, plan, notes, refresh_data) {
    output$season_status <- shiny::renderUI({
        shiny::req(unlocked(), sheet())
        refresh_data()
        szn <- .admin_current_season(sheet())
        shiny::p(shiny::tags$b(get_season_label(szn)), glue::glue(
            " · App shows: last voted out {last_voted_out(szn)}, {get_castaways_remaining(szn)} remaining"
        ))
    })

    output$draft_table <- DT::renderDataTable({
        shiny::req(unlocked(), draft())
        DT::datatable(
            draft(),
            rownames = FALSE,
            selection = "none",
            editable = list(target = "cell", disable = list(columns = c(0, 1))),
            options = list(paging = FALSE, searching = FALSE, info = FALSE, scrollX = TRUE, order = list(),
                           columnDefs = list(list(visible = FALSE, targets = 0)))
        )
    })

    shiny::observeEvent(input$draft_table_cell_edit, {
        shiny::req(unlocked(), draft())
        edit <- input$draft_table_cell_edit
        draft(.admin_apply_cell_edit(draft(), edit$row, edit$col + 1, edit$value))
        plan(NULL)
    })

    shiny::observeEvent(input$reload, {
        shiny::req(unlocked())
        .admin_load_sheet(sheet, draft, plan)
        notes(character(0))
    })

    shiny::observeEvent(input$suggest, {
        shiny::req(unlocked(), sheet())
        res <- .admin_suggestions(sheet(), include_recorded = isTRUE(input$allow_corrections))
        if (is.null(res)) return()
        draft(.admin_merge_suggestions(draft(), res$changes))
        notes(c(glue::glue("Fandom suggested {nrow(res$changes)} change(s). Review them, then Preview."), res$warnings))
        plan(NULL)
    })

    output$suggest_notes <- shiny::renderUI({
        if (!length(notes())) return(NULL)
        shiny::tags$ul(lapply(notes(), shiny::tags$li))
    })
}


.admin_apply_cell_edit <- function(draft, row, col, value) {
    value <- trimws(as.character(value))
    parsed <- if (!nzchar(value)) NA_real_ else suppressWarnings(as.numeric(value))
    if (nzchar(value) && is.na(parsed)) {
        shiny::showNotification(shiny::tags$span(glue::glue("'{value}' isn't a number.")), type = "warning")
        return(draft)
    }
    updated <- draft
    updated[[col]][row] <- parsed
    updated
}


.admin_suggestions <- function(castaways, include_recorded) {
    szn <- .admin_current_season(castaways)
    results <- fandom_season_results(szn)
    if (is.null(results) || !nrow(results$castaways)) {
        shiny::showNotification("Couldn't read the season's castaway table from Fandom.", type = "error")
        return(NULL)
    }
    admin_suggest_from_fandom(castaways, szn, results$castaways, results$final_day, include_recorded)
}


.admin_merge_suggestions <- function(draft, changes) {
    draft |>
        dplyr::left_join(changes, by = "castaway_id") |>
        dplyr::mutate(
            suggested = castaway_id %in% changes$castaway_id,
            Day = dplyr::if_else(suggested, new_day, Day),
            `Tie-breaker` = dplyr::if_else(suggested, new_tb, `Tie-breaker`)
        ) |>
        dplyr::select(castaway_id, Castaway, Day, `Tie-breaker`)
}


.admin_register_apply <- function(input, output, ns, unlocked, sheet, draft, plan, notes, refresh_data, on_sheet_updated) {
    shiny::observeEvent(input$preview, {
        shiny::req(unlocked(), sheet(), draft())
        plan(admin_plan_eliminations(
            sheet(), .admin_current_season(sheet()),
            .admin_draft_changes(draft()), isTRUE(input$allow_corrections)
        ))
    })

    output$preview_out <- shiny::renderUI({
        shiny::req(unlocked(), plan())
        .admin_preview_ui(ns, plan())
    })

    shiny::observeEvent(input$apply, {
        shiny::req(unlocked(), draft())
        # re-plan against a fresh read so the write reflects the live sheet
        if (!.admin_load_sheet_keep_draft(sheet)) return()
        fresh <- admin_plan_eliminations(
            sheet(), .admin_current_season(sheet()),
            .admin_draft_changes(draft()), isTRUE(input$allow_corrections)
        )
        plan(fresh)
        if (!fresh$ok) {
            shiny::showNotification("The sheet changed since the preview. Review the new preview.", type = "warning")
            return()
        }
        .admin_write_and_refresh(fresh$plan, sheet, draft, plan, notes, on_sheet_updated)
    })
}


.admin_load_sheet_keep_draft <- function(sheet) {
    castaways <- tryCatch(gs_get_srvivor_data("castaways"), error = function(e) NULL)
    if (is.null(castaways)) {
        shiny::showNotification("Couldn't read the Google Sheet. Nothing was written.", type = "error")
        return(FALSE)
    }
    sheet(castaways)
    TRUE
}


.admin_write_and_refresh <- function(to_write, sheet, draft, plan, notes, on_sheet_updated) {
    written <- tryCatch(
        {
            admin_apply_eliminations(to_write)
            TRUE
        },
        error = function(e) {
            cli::cli_alert_danger("[admin] write failed: {conditionMessage(e)}")
            shiny::showNotification(shiny::tags$span(paste("Write failed:", conditionMessage(e))), type = "error", duration = NULL)
            FALSE
        }
    )
    if (!written) return()

    cli::cli_alert_success("[admin] wrote {nrow(to_write)} row(s); refreshing app data")
    shiny::showNotification(glue::glue("Updated {nrow(to_write)} castaway(s). Refreshing the app..."), type = "message")
    .admin_load_sheet(sheet, draft, plan)
    notes(character(0))
    on_sheet_updated()
}


.admin_preview_ui <- function(ns, res) {
    shiny::tagList(
        shiny::br(),
        if (length(res$errors)) shiny::div(
            class = "alert alert-danger",
            shiny::tags$b("Fix these first:"), shiny::tags$ul(lapply(res$errors, shiny::tags$li))
        ),
        if (length(res$warnings)) shiny::div(
            class = "alert alert-warning", shiny::tags$ul(lapply(res$warnings, shiny::tags$li))
        ),
        if (!nrow(res$plan) && !length(res$errors)) shiny::p("No changes: the sheet already matches."),
        if (nrow(res$plan)) .admin_plan_table(.admin_plan_display(res$plan)),
        if (res$ok) shiny::actionButton(
            ns("apply"), "Apply to Google Sheet & refresh app",
            icon = shiny::icon("cloud-arrow-up"), class = "btn-success"
        )
    )
}


# Plain escaped HTML table (cell text comes from the sheet)
.admin_plan_table <- function(df) {
    shiny::tags$table(
        class = "table table-condensed",
        shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) {
            shiny::tags$tr(lapply(df[i, ], function(x) shiny::tags$td(as.character(x))))
        }))
    )
}


.admin_plan_display <- function(plan) {
    show <- function(x) dplyr::if_else(is.na(x), "-", as.character(as.integer(x)))
    dplyr::transmute(
        plan,
        Castaway = castaway_name,
        `Sheet row` = show(sheet_row),
        `Day (now)` = show(castaway_day),
        `Day (new)` = show(new_day),
        `Tie-breaker (now)` = show(castaway_tie_breaker),
        `Tie-breaker (new)` = show(new_tb)
    )
}
