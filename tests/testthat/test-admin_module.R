admin_test_server <- function(expr_env, writes, updates) {
    local_mocked_bindings(
        gs_get_srvivor_data = function(tab_name) fixture_castaways(),
        admin_apply_eliminations = function(plan, ...) {
            writes$plans <- c(writes$plans, list(plan))
            invisible(plan)
        },
        .env = expr_env
    )
}

new_recorder <- function() {
    rec <- new.env()
    rec$plans <- list()
    rec$count <- 0
    rec
}

run_admin <- function(code) {
    writes <- new_recorder()
    updates <- new_recorder()
    admin_test_server(parent.frame(), writes, updates)
    .admin_lockout_reset()
    withr::defer(.admin_lockout_reset(), envir = parent.frame())
    shiny::testServer(
        admin_server,
        args = list(
            refresh_data = shiny::reactive(NULL),
            on_sheet_updated = function() updates$count <- updates$count + 1
        ),
        {
            # module locals are visible here; hand the ones the tests inspect to `code`
            env <- list(unlocked = unlocked, attempts = attempts, draft = draft, plan = plan)
            code(session, input, output, writes, updates, env)
        }
    )
}


test_that("wrong passwords are rejected and lock the session after 5 tries", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        for (i in 1:5) session$setInputs(password = "nope", unlock = i)
        expect_false(env$unlocked())
        expect_equal(env$attempts(), 5)
        # the right password no longer works in this session
        session$setInputs(password = "jeff", unlock = 6)
        expect_false(env$unlocked())
    })
})

test_that("actions before unlocking do nothing, even if inputs are forged", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        session$setInputs(preview = 1)
        session$setInputs(apply = 1)
        expect_null(env$plan())
        expect_length(writes$plans, 0)
        expect_equal(updates$count, 0)
    })
})

test_that("unlock, edit, preview and apply writes the plan and refreshes the app", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        session$setInputs(password = "jeff", unlock = 1)
        expect_true(env$unlocked())
        expect_equal(nrow(env$draft()), 7) # season 99 only

        row <- which(env$draft()$castaway_id == "di")
        session$setInputs(draft_table_cell_edit = list(row = row, col = 2, value = "9"))
        expect_equal(env$draft()$Day[row], 9)

        session$setInputs(allow_corrections = FALSE, preview = 1)
        expect_true(env$plan()$ok)
        expect_equal(env$plan()$plan$castaway_id, "di")

        session$setInputs(apply = 1)
        expect_length(writes$plans, 1)
        expect_equal(writes$plans[[1]]$castaway_id, "di")
        expect_equal(updates$count, 1)
    })
})

test_that("an invalid preview cannot be applied", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        session$setInputs(password = "jeff", unlock = 1)
        row <- which(env$draft()$castaway_id == "cy")
        session$setInputs(draft_table_cell_edit = list(row = row, col = 2, value = "6")) # ties Bo, no tie-breakers
        session$setInputs(allow_corrections = FALSE, preview = 1)
        expect_false(env$plan()$ok)

        session$setInputs(apply = 1)
        expect_length(writes$plans, 0)
        expect_equal(updates$count, 0)
    })
})

test_that("non-numeric cell edits are ignored", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        session$setInputs(password = "jeff", unlock = 1)
        before <- env$draft()
        session$setInputs(draft_table_cell_edit = list(row = 1, col = 2, value = "abc"))
        expect_identical(env$draft(), before)
    })
})

test_that("a global lockout blocks even the right password in a fresh session", {
    withr::local_envvar(ADMIN_PASSWORD = "jeff")
    run_admin(function(session, input, output, writes, updates, env) {
        for (i in seq_len(.admin_global_max_failures)) .admin_record_failure()
        session$setInputs(password = "jeff", unlock = 1)
        expect_false(env$unlocked())
    })
})
