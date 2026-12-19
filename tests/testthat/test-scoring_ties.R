test_that("castaway ranks are unchanged without ties", {
    tbl <- fixture_season_tbl(days = c(26, 26, 20, 10), tbs = c(1, 2, NA, NA), picked_by = NA_character_)
    ranked <- calculate_castaway_fields(tbl)
    expect_equal(ranked$castaway_rank, c(1, 2, 3, 4))
})

test_that("eliminated castaways rank from the bottom while others are still in", {
    tbl <- fixture_season_tbl(days = c(NA, NA, 9, 3), tbs = NA_real_, picked_by = NA_character_)
    ranked <- calculate_castaway_fields(tbl)
    expect_equal(ranked$castaway_rank, c(NA, NA, 3, 4))
})

test_that("a true tie (same day and tie-breaker) shares the better rank", {
    ranked <- calculate_castaway_fields(fixture_tied_finale())
    expect_equal(ranked$castaway_rank, c(1, 2, 2, 4, 5))
    expect_equal(ranked$sole_survivor, c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("tied pool winners both rank first", {
    scored <- score(fixture_tied_finale())
    ranks <- setNames(scored$participant_rank, scored$participant_id)
    expect_equal(unname(ranks[c("a", "b", "c", "d")]), c(1, 1, 3, 4))
})

test_that("tied winners pay nothing and split the winnings evenly", {
    scored <- score(fixture_tied_finale())
    pay <- setNames(scored$participant_payment, scored$participant_id)
    # c pays 26-20 = 6, d pays 26-10 = 16; no bonus (sole survivor unpicked)
    expect_equal(unname(pay["c"]), 6)
    expect_equal(unname(pay["d"]), 16)
    expect_equal(unname(pay["a"]), 11)
    expect_equal(unname(pay["b"]), 11)
    won <- setNames(scored$participant_winner, scored$participant_id)
    expect_equal(unname(won[c("a", "b", "c", "d")]), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("a single winner still collects everything, including the sole survivor bonus", {
    tbl <- fixture_season_tbl(days = c(26, 26, 20), tbs = c(1, 2, NA), picked_by = c("a", "b", "c"))
    pay <- setNames(score(tbl)$participant_payment, score(tbl)$participant_id)
    # b: 0 days + 5 bonus, c: 6 days + 5 bonus
    expect_equal(unname(pay[c("a", "b", "c")]), c(16, 5, 11))
})

test_that("payments stay NA while the season is in progress", {
    tbl <- fixture_season_tbl(days = c(NA, 20, 10), tbs = NA_real_, picked_by = c("a", "b", "c"))
    expect_true(all(is.na(score(tbl)$participant_payment)))
})

test_that("tied pool winners: whoever picked first this season picks second next season", {
    season_picks_tbl <- score(fixture_tied_finale())
    participants <- dplyr::bind_rows(
        dplyr::tibble(season = 99, participant_id = c("a", "b", "c", "d"), picking_order = c(4, 2, 1, 3)),
        dplyr::tibble(season = 100, participant_id = c("a", "b", "c", "d"), picking_order = NA_real_)
    ) |>
        dplyr::mutate(participant_full_name = toupper(participant_id))

    order <- set_participant_picking_order(participants, season_picks_tbl)
    next_szn <- dplyr::filter(order, season == 100) |> dplyr::arrange(picking_order)
    # worst first: d (4th), c (3rd), then the tied winners; b picked 2nd in 99 vs a 4th,
    # so b picks last
    expect_equal(next_szn$participant_id, c("d", "c", "a", "b"))
    expect_equal(next_szn$picking_order, c(1, 2, 3, 4))
})

test_that("pool winner tile text handles one winner, a sole survivor pick, and a tie", {
    one <- .pool_winner_text(c("Mary M" = "Devin Way"), sole_survivor = "Sharonda Cox")
    expect_match(one$winners, "Mary M")
    expect_equal(one$picks, "Devin Way")

    ss <- .pool_winner_text(c("Mary M" = "Sharonda Cox"), sole_survivor = "Sharonda Cox")
    expect_match(ss$picks, "Sole survivor bonus")

    tie <- .pool_winner_text(c("Mary M" = "Devin Way", "Tom M" = "Eric Macksoud"), sole_survivor = "Sharonda Cox")
    expect_match(tie$winners, "Mary M & Tom M")
    expect_match(tie$picks, "Devin Way & Eric Macksoud")
    expect_match(tie$picks, "tie", ignore.case = TRUE)
    expect_length(tie$winners, 1)
    expect_equal(tie$title_suffix, "pool winners")
})

test_that("season pots show one bar per season, naming every tied winner", {
    winners <- dplyr::tibble(
        season = c(51, 51, 50),
        participant_full_name = c("Mary M", "Tom M", "Kelly L"),
        participant_payment = c(11, 11, 30)
    )
    pots <- .season_pot__summarise(winners)
    expect_equal(nrow(pots), 2)
    expect_equal(pots$participant_payment[pots$season == 51], 22)
    expect_match(as.character(pots$grp[pots$season == 51]), "Winners: Mary M & Tom M")
    expect_match(as.character(pots$grp[pots$season == 50]), "Winner: Kelly L")
})

test_that("season pot labels show each winner's share when there's a tie", {
    winners <- dplyr::tibble(
        season = c(51, 51, 50, 49, 49),
        participant_full_name = c("Mary M", "Tom M", "Kelly L", "A", "B"),
        participant_payment = c(47, 47, 30, 12.5, 12.5)
    )
    pots <- .season_pot__summarise(winners)
    expect_equal(pots$pot_label[pots$season == 51], "$94 ($47 each)")
    expect_equal(pots$pot_label[pots$season == 50], "$30")
    expect_equal(pots$pot_label[pots$season == 49], "$25 ($12.50 each)")
})
