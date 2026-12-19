# Castaways tab as googlesheets4 returns it (numeric columns are doubles)
fixture_castaways <- function() {
    dplyr::tibble(
        season = c(rep(98, 2), rep(99, 7)),
        castaway_id = c("old1", "old2", "amy", "bo", "cy", "di", "ed", "fay", "gus"),
        castaway_name = c("Old One", "Old Two", "Amy Adams", "Bo Brown", "Cy Chen",
                          "Di Diaz", "Ed Evans", "Fay Fox", "Gus Green"),
        castaway_day = c(26, 26, 3, 6, NA, NA, NA, NA, NA),
        castaway_tie_breaker = c(1, 2, NA, NA, NA, NA, NA, NA, NA)
    )
}

changes <- function(...) {
    rows <- list(...)
    dplyr::tibble(
        castaway_id = vapply(rows, `[[`, character(1), 1),
        new_day = vapply(rows, function(r) as.numeric(r[[2]]), numeric(1)),
        new_tb = vapply(rows, function(r) if (length(r) > 2) as.numeric(r[[3]]) else NA_real_, numeric(1))
    )
}

read_fixture <- function(name) {
    paste(readLines(test_path("fixtures", name), warn = FALSE), collapse = "\n")
}

# A processed season (shape of `process_seasons()` output) for scoring tests.
# days/tbs are per castaway; picked_by maps castaway -> participant (NA = unpicked)
fixture_season_tbl <- function(days, tbs, picked_by, season = 99, cost = 1, bonus = 5) {
    n <- length(days)
    ids <- paste0("c", seq_len(n))
    dplyr::tibble(
        season = season,
        season_name = NA_character_,
        season_cost_per_day = cost,
        season_sole_survivor_bonus = bonus,
        participant_id = picked_by,
        participant_first = ifelse(is.na(picked_by), NA, toupper(picked_by)),
        participant_last = ifelse(is.na(picked_by), NA, "Last"),
        castaway_id = ids,
        castaway_name = paste("Castaway", ids),
        castaway_day = days,
        castaway_tie_breaker = tbs
    )
}

# Finished season: c1 sole survivor (unpicked), c2/c3 true tie for runner-up
# (picked by a and b), c4 out day 20 (picked by c), c5 out day 10 (picked by d)
fixture_tied_finale <- function() {
    fixture_season_tbl(
        days = c(26, 26, 26, 20, 10),
        tbs = c(1, 2, 2, NA, NA),
        picked_by = c(NA, "a", "b", "c", "d")
    )
}

score <- function(tbl) {
    tbl |> calculate_castaway_fields() |> calculate_participant_fields()
}
