


#' Get Season Pool Winner
#' 
#' @param szn Season number. If all seasons specified, returns default season
#' 
#' @return Named vector where name is the participant and value is their pick
get_pool_winner <- function(szn = default_season()) {
    szn <- force_season_number(szn)
    season_picks <- get_season_picks(szn)
    
    if (!any(season_picks$participant_rank == 1, na.rm = TRUE)) {
        return(NULL)
    }
    
    season_picks |> 
        dplyr::filter(participant_rank == 1) |> 
        dplyr::pull(castaway_name, participant_full_name)
}



#' Pool Winner Tile Text
#'
#' Builds the Standings "pool winner" tile text. Handles a single winner, a
#' winner whose pick was the Sole Survivor, and a tie for first (several
#' winners who split the pot).
#'
#' @param pool_winner_pick Named vector from [get_pool_winner()]: names are
#'   participants, values their picks
#' @param sole_survivor Castaway name from [get_sole_survivor()], or `NULL`
#'
#' @return List with `title_suffix`, `winners` and `picks` (single strings)
#' @keywords internal
.pool_winner_text <- function(pool_winner_pick, sole_survivor) {
    star <- emoji::emoji("star")
    tada <- emoji::emoji("tada")
    winners <- paste(names(pool_winner_pick), collapse = " & ")
    picks <- paste(unname(pool_winner_pick), collapse = " & ")
    is_tie <- length(pool_winner_pick) > 1

    if (is_tie) {
        picks <- paste0(picks, " -- tied for first, pot split evenly")
    } else if (!is.null(sole_survivor) && identical(unname(pool_winner_pick), sole_survivor)) {
        picks <- paste0(tada, " ", picks, " ", tada, " -- Sole survivor bonus!!")
    }

    list(
        title_suffix = if (is_tie) "pool winners" else "pool winner",
        winners = paste0(star, " ", winners, " ", star),
        picks = picks
    )
}


#' Get Season Sole Survivor
#' 
#' @param szn Season number. If all seasons specified, returns default season
get_sole_survivor <- function(szn = default_season()) {
    szn <- force_season_number(szn)
    season_picks <- get_season_picks(szn)
    
    if (!any(season_picks$sole_survivor, na.rm = TRUE)) {
        return(NULL)
    }
    
    season_picks |> 
        dplyr::filter(sole_survivor) |> 
        dplyr::pull(castaway_name)
}

#' Pool Winners Table
#' 
#' Filter all seasons of the season_picks table to just the pool winners
get_pool_winners_table <- function() {
    get_season_picks(all_seasons_label()) |> 
        dplyr::filter(participant_rank == 1)
}


#' Sole Survivors Table
#' 
#' Filter all seasons of the season_picks table to just the sole survivors
get_sole_survivors_table <- function() {
    get_season_picks(all_seasons_label()) |> 
        dplyr::filter(castaway_rank == 1)
}




