test_that("admin is disabled when no password is configured", {
    withr::local_envvar(ADMIN_PASSWORD = "")
    expect_false(admin_password_configured())
    expect_false(admin_check_password(""))
    expect_false(admin_check_password("anything"))
})

test_that("only the exact configured password is accepted", {
    withr::local_envvar(ADMIN_PASSWORD = "tribal-council")
    expect_true(admin_password_configured())
    expect_true(admin_check_password("tribal-council"))
    expect_false(admin_check_password("tribal-council "))
    expect_false(admin_check_password("TRIBAL-COUNCIL"))
    expect_false(admin_check_password(NULL))
    expect_false(admin_check_password(NA))
    expect_false(admin_check_password(c("tribal-council", "x")))
})

test_that("failures across sessions trigger a process-wide lockout", {
    withr::local_envvar(ADMIN_PASSWORD = "tribal-council")
    .admin_lockout_reset()
    withr::defer(.admin_lockout_reset())
    now <- as.POSIXct("2026-12-19 12:00:00", tz = "UTC")

    for (i in seq_len(.admin_global_max_failures - 1)) .admin_record_failure(now)
    expect_false(.admin_globally_locked(now))
    .admin_record_failure(now)
    expect_true(.admin_globally_locked(now))
    # still locked just before the window ends, open after it
    expect_true(.admin_globally_locked(now + .admin_lockout_seconds - 1))
    expect_false(.admin_globally_locked(now + .admin_lockout_seconds + 1))
})
