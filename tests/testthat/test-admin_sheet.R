test_that("a simple elimination produces a one-row plan with the right sheet row", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 9)))
    expect_true(res$ok)
    expect_equal(res$errors, character(0))
    expect_equal(nrow(res$plan), 1)
    expect_equal(res$plan$castaway_id, "di")
    expect_equal(res$plan$sheet_row, 7) # header + 2 old rows + amy, bo, cy, di
    expect_equal(res$plan$new_day, 9)
})

test_that("planning never modifies the input data", {
    cast <- fixture_castaways()
    before <- cast
    admin_plan_eliminations(cast, 99, changes(list("di", 9)))
    expect_identical(cast, before)
})

test_that("no-op changes are dropped and the plan is not ok", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("amy", 3)))
    expect_equal(nrow(res$plan), 0)
    expect_false(res$ok)
})

test_that("unknown castaways and duplicates are errors", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("zed", 9)))
    expect_match(res$errors, "Unknown castaway", all = FALSE)
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 9), list("di", 10)))
    expect_match(res$errors, "more than once", all = FALSE)
    expect_false(res$ok)
})

test_that("castaways from another season are unknown", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("old1", 9)))
    expect_match(res$errors, "Unknown castaway", all = FALSE)
})

test_that("missing season is an error", {
    res <- admin_plan_eliminations(fixture_castaways(), 100, changes(list("di", 9)))
    expect_match(res$errors, "Season 100", all = FALSE)
})

test_that("invalid days and tie-breakers are errors", {
    expect_match(admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 0)))$errors, "Day", all = FALSE)
    expect_match(admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 9.5)))$errors, "Day", all = FALSE)
    expect_match(admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 9, 0)))$errors, "Tie-breaker", all = FALSE)
    expect_match(admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", NA, 1)))$errors, "Tie-breaker", all = FALSE)
})

test_that("changing an already-recorded castaway needs allow_corrections", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("amy", 4)))
    expect_match(res$errors, "already recorded", all = FALSE, ignore.case = TRUE)
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("amy", 4)), allow_corrections = TRUE)
    expect_true(res$ok)
})

test_that("a day earlier than the latest recorded day needs allow_corrections", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 5)))
    expect_match(res$errors, "earlier than", all = FALSE)
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("di", 5)), allow_corrections = TRUE)
    expect_true(res$ok)
})

test_that("same-day eliminations need tie-breakers, including existing records", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("cy", 6)))
    expect_match(res$errors, "Day 6.*bo.*cy|Day 6.*cy.*bo", all = FALSE)

    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("cy", 6, 1), list("bo", 6, 1)), allow_corrections = TRUE)
    expect_true(res$ok) # equal tie-breakers = a true tie
    expect_match(res$warnings, "true tie", all = FALSE)

    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("cy", 6, 1), list("bo", 6, 2)), allow_corrections = TRUE)
    expect_true(res$ok)
    expect_setequal(res$plan$castaway_id, c("cy", "bo"))
})

test_that("one castaway left without a day is a warning", {
    res <- admin_plan_eliminations(
        fixture_castaways(), 99,
        changes(list("cy", 7), list("di", 9), list("ed", 12), list("fay", 13))
    )
    expect_true(res$ok)
    expect_match(res$warnings, "1 castaway", all = FALSE)
})

test_that("a completed season needs exactly one winner on the final day", {
    finale_ok <- changes(list("cy", 7), list("di", 9), list("ed", 12, 2), list("fay", 12, 3), list("gus", 12, 1))
    res <- admin_plan_eliminations(fixture_castaways(), 99, finale_ok)
    expect_true(res$ok)
    expect_match(res$warnings, "Gus Green", all = FALSE)

    # final day ties on day 12 with tie-breakers 2,3,4 -> distinct but no winner
    no_winner <- changes(list("cy", 7), list("di", 9), list("ed", 12, 2), list("fay", 12, 3), list("gus", 12, 4))
    res <- admin_plan_eliminations(fixture_castaways(), 99, no_winner)
    expect_match(res$errors, "winner", all = FALSE)
})

test_that("filling in a missing tie-breaker on a recorded castaway is not a correction", {
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("cy", 6, 1), list("bo", 6, 2)))
    expect_true(res$ok)

    # changing an existing tie-breaker still is
    cast <- fixture_castaways()
    cast$castaway_tie_breaker[cast$castaway_id == "bo"] <- 1
    res <- admin_plan_eliminations(cast, 99, changes(list("cy", 6, 1), list("bo", 6, 2)))
    expect_match(res$errors, "already recorded", all = FALSE, ignore.case = TRUE)
})

test_that("equal tie-breakers on the same day record a true tie, with a warning", {
    tie_finale <- changes(list("cy", 7), list("di", 9), list("ed", 12, 2), list("fay", 12, 2), list("gus", 12, 1))
    res <- admin_plan_eliminations(fixture_castaways(), 99, tie_finale)
    expect_true(res$ok)
    expect_match(res$warnings, "ed, fay.*true tie", all = FALSE)

    # a missing tie-breaker is still an error
    res <- admin_plan_eliminations(fixture_castaways(), 99, changes(list("cy", 6)))
    expect_false(res$ok)
})
