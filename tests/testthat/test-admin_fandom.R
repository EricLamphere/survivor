test_that("castaway table rows are parsed in elimination order with the last Day in the finish cell", {
    tbl <- .fandom_parse_castaways(read_fixture("fandom_season_complete.wikitext"))
    expect_equal(tbl$fandom_name, c("Amy Adams", "Bo Brown", "Cy Chen", "Di Diaz", "Ed Evans", "Fay Fox", "Gus Green"))
    expect_equal(tbl$day, c(3, 6, 6, 9, NA, NA, NA))
    expect_equal(tbl$sole_survivor, c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
})

test_that("season length is read from the infobox", {
    expect_equal(.fandom_season_days(read_fixture("fandom_season_complete.wikitext")), 26)
    expect_true(is.na(.fandom_season_days("no infobox here")))
})

test_that("missing castaway table gives an empty result", {
    tbl <- .fandom_parse_castaways("nothing to see")
    expect_equal(nrow(tbl), 0)
})

test_that("suggestions only include changes, with tie-breakers for same-day groups", {
    wt <- read_fixture("fandom_season_complete.wikitext")
    res <- admin_suggest_from_fandom(fixture_castaways(), 99, .fandom_parse_castaways(wt), .fandom_season_days(wt))
    sug <- res$changes

    expect_false("amy" %in% sug$castaway_id) # already correct in the sheet
    # Bo and Cy both left on day 6; Cy is listed later so lasted longer -> 1
    expect_equal(sug$new_tb[sug$castaway_id == "cy"], 1)
    expect_equal(sug$new_tb[sug$castaway_id == "bo"], 2)
    expect_equal(sug$new_day[sug$castaway_id == "di"], 9)
    expect_true(is.na(sug$new_tb[sug$castaway_id == "di"]))
})

test_that("finalists get the final day, the winner tie-breaker 1, and a runner-up warning", {
    wt <- read_fixture("fandom_season_complete.wikitext")
    res <- admin_suggest_from_fandom(fixture_castaways(), 99, .fandom_parse_castaways(wt), .fandom_season_days(wt))
    sug <- res$changes
    fin <- sug[sug$castaway_id %in% c("ed", "fay", "gus"), ]
    expect_true(all(fin$new_day == 26))
    expect_equal(fin$new_tb[fin$castaway_id == "gus"], 1)
    expect_setequal(fin$new_tb[fin$castaway_id != "gus"], c(2, 3))
    expect_match(res$warnings, "runner-up", all = FALSE, ignore.case = TRUE)
})

test_that("names are matched ignoring case, punctuation and no-break spaces", {
    cast <- fixture_castaways()
    cast$castaway_name[cast$castaway_id == "di"] <- "di\u00a0DIAZ"
    fandom <- dplyr::tibble(order = 1, fandom_name = "Di Diaz", day = 9, sole_survivor = FALSE)
    res <- admin_suggest_from_fandom(cast, 99, fandom, NA)
    expect_equal(res$changes$castaway_id, "di")
})

test_that("unmatched Fandom names are reported, not guessed", {
    fandom <- dplyr::tibble(order = 1, fandom_name = "Nobody Known", day = 9, sole_survivor = FALSE)
    res <- admin_suggest_from_fandom(fixture_castaways(), 99, fandom, NA)
    expect_equal(nrow(res$changes), 0)
    expect_match(res$warnings, "Nobody Known", all = FALSE)
})

test_that("show names fall back to a unique last name, then a unique first name", {
    cast <- dplyr::tibble(
        season = 99, castaway_id = c("q", "coach", "tiff", "kim_j", "kim_p"),
        castaway_name = c('Quintavius "Q" Burdette', "Benjamin Wade", "Tiffany Ervin", "Kim Johnson", "Kim Powers"),
        castaway_day = NA_real_, castaway_tie_breaker = NA_real_
    )
    fandom <- dplyr::tibble(
        order = 1:4, fandom_name = c("Q Burdette", "Coach Wade", "Tiffany Nicole Ervin", "Kim"),
        day = c(3, 5, 7, 9), sole_survivor = FALSE
    )
    res <- admin_suggest_from_fandom(cast, 99, fandom, NA)
    expect_equal(res$changes$castaway_id, c("q", "coach", "tiff"))
    expect_match(res$warnings, "Kim", all = FALSE) # ambiguous first name: not guessed
})

test_that("tie-breakers count unmatched castaways who left the same day", {
    cast <- dplyr::tibble(
        season = 99, castaway_id = "ced", castaway_name = "Cedrek McFadden",
        castaway_day = NA_real_, castaway_tie_breaker = NA_real_
    )
    fandom <- dplyr::tibble(
        order = 1:2, fandom_name = c("Unknown Person", "Cedrek McFadden"),
        day = c(14, 14), sole_survivor = FALSE
    )
    res <- admin_suggest_from_fandom(cast, 99, fandom, NA)
    expect_equal(res$changes$new_tb, 1)
})

test_that("recorded castaways that Fandom disagrees with are reported, and only changed when asked", {
    cast <- fixture_castaways()
    cast$castaway_day[cast$castaway_id == "amy"] <- 4 # sheet says 4, Fandom says 3
    fandom <- .fandom_parse_castaways(read_fixture("fandom_season_complete.wikitext"))

    res <- admin_suggest_from_fandom(cast, 99, fandom, 26)
    expect_false("amy" %in% res$changes$castaway_id)
    expect_match(res$warnings, "amy", all = FALSE)

    res <- admin_suggest_from_fandom(cast, 99, fandom, 26, include_recorded = TRUE)
    expect_equal(res$changes$new_day[res$changes$castaway_id == "amy"], 3)
})

test_that("partial-name matches are flagged for review", {
    cast <- dplyr::tibble(
        season = 99, castaway_id = "coach", castaway_name = "Benjamin Wade",
        castaway_day = NA_real_, castaway_tie_breaker = NA_real_
    )
    fandom <- dplyr::tibble(order = 1, fandom_name = "Coach Wade", day = 3, sole_survivor = FALSE)
    res <- admin_suggest_from_fandom(cast, 99, fandom, NA)
    expect_match(res$warnings, "Coach Wade.*Benjamin Wade", all = FALSE)
})
