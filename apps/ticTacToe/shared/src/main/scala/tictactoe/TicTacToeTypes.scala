
package tictactoe

import cs214.webapp.UserId

import scala.util.{Failure, Success, Try}

/** Stores all information about the current game. */

enum TicTacToeStateEnum :
  case PlayingState(board :Board,playerX: UserId, playerY: UserId,xTurn: Boolean)

type TicTacToeState = TicTacToeStateEnum 

// Change this type to hold actual information (use an enum, class, …)

/** There is only one event in tic-tac-toe: clicking a cell. */
enum TicTacToeEvent:
  /** User clicked cell (x, y) */
  case Move(x: Int, y: Int)

/** Client views reflect the state of the game: playing or finished. */
enum TicTacToeView:
  /** Game in progress. */
  case Playing(board: Board, yourTurn: Boolean)

  /** Game over. [[winner]] is [[None]] if the game ended in a tie. */
  case Finished(winner: Option[UserId])

// Change this class definition to store board states.
case class Board(matrix: Vector[Vector[Option[UserId]]]):

      
  /** Get the value in the cell at (r, c). */
  def this() = {
    this((0 to 2).map(_ =>(0 to 2).map(_=>None).toVector).toVector);
  }

  def apply(r: Int, c: Int): Option[UserId] =
    require(r>=0 && r<3 &&c>=0 &&c<3) // Add an appropriate precondition
    matrix(r)(c)
  def update(r: Int, c: Int, u: UserId) : Board =
    require(r>=0 && r<3 &&c>=0 &&c<3)
    val b2 = matrix.updated(r,matrix(r).updated(c,Some(u)))
    Board(b2)

  
    
    


    

