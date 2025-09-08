#' @title
#'   Create a new Monty Hall Problem game.
#'
#' @description
#'   `create_game()` generates a new game that consists of two doors
#'   with goats behind them, and one with a car.
#'
#' @details
#'   The game setup replicates the game on the TV show "Let's
#'   Make a Deal" where there are three doors for a contestant
#'   to choose from, one of which has a car behind it and two
#'   have goats. The contestant selects a door, then the host
#'   opens a door to reveal a goat, and then the contestant is
#'   given an opportunity to stay with their original selection
#'   or switch to the other unopened door. There was a famous
#'   debate about whether it was optimal to stay or switch when
#'   given the option to switch, so this simulation was created
#'   to test both strategies.
#'
#' @param ... no arguments are used by the function.
#'
#' @return The function returns a length 3 character vector
#'   indicating the positions of goats and the car.
#'
#' @examples
#'   create_game()
#'
#' @export
create_game <- function()
{
    a.game <- sample( x=c("goat","goat","car"), size=3, replace=F )
    return( a.game )
}



#' @title Randomly select a door
#' @description Simulates the contestant's first pick (1, 2, or 3).
#' @return Integer 1, 2, or 3.
#' @examples
#' select_door()
#' @export
select_door <- function( ) {
  doors <- c(1,2,3)
  a.pick <- sample(doors, size = 1)
  return(a.pick)  # number between 1 and 3
}


#' @title Open a goat door
#' @description Given the game and the player's first pick, open a door that shows a goat.
#' @param game Character vector of length 3 with two "goat" and one "car".
#' @param a.pick Integer door index initially selected (1–3).
#' @return Integer door index (1–3) of the opened goat door.
#' @examples
#' g <- create_game(); p <- select_door(); open_goat_door(g, p)
#' @export
open_goat_door <- function(game, a.pick) {
  doors <- c(1,2,3)
  if (game[a.pick] == "car") {
    goat.doors <- doors[game != "car"]
    opened.door <- sample(goat.doors, size = 1)
  }
  if (game[a.pick] == "goat") {
    opened.door <- doors[game != "car" & doors != a.pick]
  }
  return(opened.door) # number between 1 and 3
}



#' @title Stay or switch
#' @description Returns the final door after staying or switching.
#' @param stay Logical; TRUE = keep original pick, FALSE = switch.
#' @param opened.door Integer door index that was opened (1–3).
#' @param a.pick Integer original pick (1–3).
#' @return Integer door index (1–3) of the final pick.
#' @examples
#' change_door(TRUE, opened.door = 2, a.pick = 1)
#' @export
change_door <- function(stay = T, opened.door, a.pick) {
  doors <- c(1,2,3)
  if (stay) {
    final.pick <- a.pick
  }
  if (!stay) {
    final.pick <- doors[doors != opened.door & doors != a.pick]
  }
  return(final.pick)  # number between 1 and 3
}




#' @title Determine win/lose
#' @description Checks if the final pick has the car.
#' @param final.pick Integer door index chosen at the end (1–3).
#' @param game Character vector of length 3 with two "goat" and one "car".
#' @return "WIN" or "LOSE".
#' @examples
#' determine_winner(1, c("car","goat","goat"))
#' @export
determine_winner <- function(final.pick, game) {
  if (game[final.pick] == "car") {
    return("WIN")
  }
  if (game[final.pick] == "goat") {
    return("LOSE")
  }
}



#' @title Play one full game
#' @description Plays both stay and switch strategies and returns outcomes.
#' @return Data frame with two rows (strategy, outcome).
#' @examples
#' play_game()
#' @export
play_game <- function( ) {
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door(new.game, first.pick)

  final.pick.stay   <- change_door(stay = T, opened.door, first.pick)
  final.pick.switch <- change_door(stay = F, opened.door, first.pick)

  outcome.stay   <- determine_winner(final.pick.stay, new.game)
  outcome.switch <- determine_winner(final.pick.switch, new.game)

  strategy <- c("stay","switch")
  outcome  <- c(outcome.stay, outcome.switch)
  game.results <- data.frame(strategy, outcome, stringsAsFactors = F)
  return(game.results)
}





#' @title Play many games
#' @description Repeats the game \code{n} times and prints win proportions by strategy.
#' @param n Number of games to simulate. Default is 100.
#' @return Data frame of all game outcomes (2*n rows).
#' @examples
#' play_n_games(20)
#' @export
play_n_games <- function(n = 100) {
  results.list <- vector("list", n)
  for (i in seq_len(n)) {
    results.list[[i]] <- play_game()
  }
  results.df <- dplyr::bind_rows(results.list)

  # show row-wise win proportions (no pipes, no library() calls)
  tbl  <- table(results.df)
  prop <- prop.table(tbl, margin = 1)
  print(round(prop, 2))

  return(results.df)
}





