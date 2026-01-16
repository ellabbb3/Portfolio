create_board <- function() {
 # TODO, create a 3 by 3 matrix full of "*"
  a <- matrix("*", nrow = 3, ncol = 3)
  return(a)
}

get_elem <- function(board, i, j) {
  # TODO return element i, j of the board

  return (board[i,j])
    
  
}

set_elem <- function(board, i, j, value) {
  # TODO set element i, j of the board to "value" (either "0" of "X")
  board[i,j]<- value
  return(board)
  
}

print_board <- function(board) {
  # TODO print the board in a tidy format
  for (i in 1:nrow(board)){
    cat(board[i,])
    cat(paste("\n"))
  }
}


is_playable <- function(board, i, j) {
  # TODO check if element i,j of the board is empty
  if (get_elem(board,i,j) == "*"){
    return (TRUE)
  }
  else{
    return(FALSE)
  }
  
}

pieces_at_row <- function(board, i, player) {
  # TODO: Count player's pieces at i-th row
  a <- sum(board[i,] == player )
  return(a)
    
  
}

pieces_at_col <- function(board, j, player) {
  # TODO: Count player's pieces at j-th column
  a <- sum(board[,j] == player )
  return(a)
}

pieces_at_diag <- function(board, player) {
  # TODO: Count player's pieces at diagonal line
  a <- sum(diag(board) == player )
  return(a)
}

pieces_at_anti_diag <- function(board, player) {
  # TODO: Count player's pieces at anti-diagonal line
  a <- sum(diag(board[,ncol(board):1]) == player )
  return(a)
}

play_move <- function(board, i, j, player) {
  if (is_playable(board, i, j)) {
    board <- set_elem(board, i, j, player)
  }
  return(board)
}

evaluate_move <- function(board, i, j, player) {
  opponent <- if (player == "X") "O" else "X"
  f_ij <- 0L
  f_ij <- f_ij + pieces_at_row(board, i, player)
  f_ij <- f_ij - pieces_at_row(board, i, opponent)
  f_ij <- f_ij + pieces_at_col(board, j, player)
  f_ij <- f_ij - pieces_at_col(board, j, opponent)
  if (i == j) {
    f_ij <- f_ij + pieces_at_diag(board, player)
    f_ij <- f_ij - pieces_at_diag(board, opponent)
  }
  if (i + j == 4) { # since i,j now run from 1–3
    f_ij <- f_ij + pieces_at_anti_diag(board, player)
    f_ij <- f_ij - pieces_at_anti_diag(board, opponent)
  }
  return( f_ij )
}

ai_play <- function(board, player) {
  # TODO: It play the next move for the "player",
  max <- -Inf
  for (i in 1:nrow(board)){
    for( j in 1:ncol(board)){
      if (is_playable(board,i,j)){
        if (evaluate_move(board, i,j, player)>max){
          max <- evaluate_move(board, i,j, player)
          maxi <- i
          maxj <- j
      
      }
      }

    }
  }

          
  board <-  play_move(board, maxi,maxj, player)
  for (i in 1:nrow(board)){
    for( j in 1:ncol(board)){
      if (pieces_at_row(board, i, player)==3){
        cat(player," wins !")
        cat("\n")
        break
      }
      
      else if(pieces_at_col(board, j, player)==3){
        cat(player," wins !")
        cat("\n")
        break
      }
      else if(pieces_at_diag(board, player)==3){
        cat(player," wins !")
        cat("\n")
        break
      }
      else if(pieces_at_anti_diag(board, player)==3){
        cat(player," wins !")
        cat("\n")
        break
      }
    }
  }
        
  
  return(board)
  # play the move (i,j) is the maximizer of f(i,j)
}

##### Testing the code

  # game <- create_board()
  # game<-play_move(game, 1,1,"X")
  # game <-play_move(game, 1,2,"O")
  # game <- ai_play(game, 'X')
  # print_board(game)
  # game <- ai_play(game, 'O')
  # print_board(game)
game <- create_board()
game <- play_move(game, 1, 1, "X")
game <- play_move(game, 2, 1, "O")
game <- play_move(game, 1, 3, "X")
game <- play_move(game, 2, 3, "O")
print_board(game)
game <- ai_play(game, "X")
print_board(game)


# TODO initialise the board to 
# X O * 
# * * * 
# * * *
# and then call ai_play(board, 'X') and ai_play(board, 'O') until someone wins!

