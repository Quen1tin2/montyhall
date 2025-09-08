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



#' @title Select a door.
#' @description This function simulates the player's initial selection of a door from the three available doors.
#' @details The selection is made randomly from the numbers 1, 2, and 3.
#' @param ... no arguments are used by the function.
#' @return An integer representing the number of the selected door (1, 2, or 3).
#' @examples
#' select_door()
#' # [1] 2
select_door <- function( )
{
  doors <- c(1,2,3) 
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}



#' @title Open a goat door.
#' @description This function simulates the game show host opening a door to reveal a goat.
#' @details The host will always open a door that was not initially selected by the player and does not have the car behind it.
#' @param game A character vector of length 3 representing the contents behind each door (e.g., c("car", "goat", "goat")).
#' @param a.pick An integer indicating the door number the player initially selected.
#' @return An integer representing the number of the door that the host opens to reveal a goat.
#' @examples
#' my_game <- c("car", "goat", "goat")
#' my_pick <- 1
#' open_goat_door(my_game, my_pick)
#' # [1] 2
open_goat_door <- function( game, a.pick )
{
   doors <- c(1,2,3)
   # if contestant selected car,
   # randomly select one of two goats 
   if( game[ a.pick ] == "car" )
   { 
     goat.doors <- doors[ game != "car" ] 
     opened.door <- sample( goat.doors, size=1 )
   }
   if( game[ a.pick ] == "goat" )
   { 
     opened.door <- doors[ game != "car" & doors != a.pick ] 
   }
   return( opened.door ) # number between 1 and 3
}



#' @title Change door selection.
#' @description This function simulates the player changing their door selection after the host has opened a door.
#' @details The player can choose to 'stay' with their original door or 'switch' to the other unopened door.
#' @param stay A logical value indicating whether the player chooses to "stay" with their original door (TRUE) or "switch" (FALSE).
#' @param opened.door An integer representing the door number that the host opened.
#' @param a.pick An integer representing the door number the player initially selected.
#' @return An integer representing the final door selection after the player's decision to stay or switch.
#' @examples
#' change_door(stay = FALSE, opened.door = 3, a.pick = 1)
#' # [1] 2
change_door <- function( stay=T, opened.door, a.pick )
{
   doors <- c(1,2,3) 
   
   if( stay )
   {
     final.pick <- a.pick
   }
   if( ! stay )
   {
     final.pick <- doors[ doors != opened.door & doors != a.pick ] 
   }
  
   return( final.pick )  # number between 1 and 3
}


#' @title Determine the winner.
#' @description This function determines if the final door selected by the player contains the car or a goat.
#' @details The function compares the final door number with the contents of the game vector to declare a "WIN" or "LOSE".
#' @param final.pick An integer representing the player's final door selection.
#' @param game A character vector of length 3 showing the contents of the doors.
#' @return A character string: "WIN" if the final door has a car, or "LOSE" if it has a goat.
#' @examples
#' my_game <- c("goat", "car", "goat")
#' final.pick <- 2
#' determine_winner(final.pick, my_game)
#' # [1] "WIN"
determine_winner <- function( final.pick, game )
{
   if( game[ final.pick ] == "car" )
   {
      return( "WIN" )
   }
   if( game[ final.pick ] == "goat" )
   {
      return( "LOSE" )
   }
}





#' @title Play a full game.
#' @description This function runs a single, complete simulation of the Monty Hall problem.
#' @details The function combines the steps of creating the game, selecting a door, opening a goat door, changing strategies, and determining the winner for both the "stay" and "switch" strategies.
#' @param ... no arguments are used by the function.
#' @return A data frame containing the results for both the "stay" and "switch" strategies.
#' @examples
#' play_game()
#' #   strategy outcome
#' # 1     stay    LOSE
#' # 2   switch     WIN
play_game <- function( )
{
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door( new.game, first.pick )

  final.pick.stay <- change_door( stay=T, opened.door, first.pick )
  final.pick.switch <- change_door( stay=F, opened.door, first.pick )

  outcome.stay <- determine_winner( final.pick.stay, new.game  )
  outcome.switch <- determine_winner( final.pick.switch, new.game )
  
  strategy <- c("stay","switch")
  outcome <- c(outcome.stay,outcome.switch)
  game.results <- data.frame( strategy, outcome,
                              stringsAsFactors=F )
  return( game.results )
}






#' @title Play a series of games.
#' @description This function runs a Monte Carlo simulation of the Monty Hall problem, playing a large number of games to estimate the win probabilities for both strategies.
#' @details The function iterates through `n` games, collects the results, and returns a data frame with the full simulation data.
#' @param n An integer specifying the number of games to simulate. The default is 100.
#' @return A data frame with all the simulation results, containing columns for 'strategy' and 'outcome'.
#' @examples
#' play_n_games(n = 1000)
play_n_games <- function( n=100 )
{
  
  library( dplyr )
  results.list <- list()   # collector
  loop.count <- 1

  for( i in 1:n )  # iterator
  {
    game.outcome <- play_game()
    results.list[[ loop.count ]] <- game.outcome 
    loop.count <- loop.count + 1
  }
  
  results.df <- dplyr::bind_rows( results.list )

  table( results.df ) %>% 
  prop.table( margin=1 ) %>%  # row proportions
  round( 2 ) %>% 
  print()
  
  return( results.df )

}
