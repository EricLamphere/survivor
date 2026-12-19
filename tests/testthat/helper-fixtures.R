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
