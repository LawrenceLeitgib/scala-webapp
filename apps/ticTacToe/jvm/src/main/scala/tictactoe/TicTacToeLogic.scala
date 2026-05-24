package tictactoe

import scala.collection.immutable.Queue
import scala.util.{Failure, Success, Try}

import cs214.webapp.*
import cs214.webapp.exceptions.*
import cs214.webapp.server.WebServer
import cs214.webapp.messages.Action
import TicTacToeStateEnum.*
import Action.*
import TicTacToeView.*

object TicTacToeStateMachine extends cs214.webapp.StateMachine[TicTacToeEvent, TicTacToeState, TicTacToeView]:

  val name: String = "tictactoe"
  val wire = TicTacToeWire

  override def init(clients: Seq[UserId]): TicTacToeState =
    PlayingState(new Board(),clients(0),clients(1),true)

  // Failures in the Try must hold instances of AppException
  // (from Exceptions.scala under lib/shared/)
  override def transition(state: TicTacToeState)(uid: UserId, event: TicTacToeEvent): Try[Seq[Action[TicTacToeState]]] =
    Try{
      val newState =state match
        case PlayingState(board,playerX,playerY,xTurn)=>
            val (x,y) = event match
            case TicTacToeEvent.Move(x, y) => (x,y)
            if(isOver(board)) then throw new IllegalMoveException("the game isOver")
            else if(x<0 || x>=3 || y<0 || y>=3) then throw new IllegalMoveException("Out Of Bound")
            else if((playerX==uid && !xTurn)||(playerY==uid && xTurn)) then throw new NotYourTurnException
            else if(board.apply(x,y)!=None) then throw new IllegalMoveException("already occupied")
            else if(xTurn) then PlayingState(board.update(x,y,uid),playerX,playerY,false)
            else  PlayingState(board.update(x,y,uid),playerX,playerY,true)
        Seq(Render(newState))
    
    }
    

  override def project(state: TicTacToeState)(uid: UserId): TicTacToeView =
    val (board, turn) =  state match
      case PlayingState(board,playerX,playerY,xTurn) => (board,xTurn&&uid==playerX|| (!xTurn)&&uid==playerY)
    val winner = findWinner(state)
    if(winner!=None) then Finished(winner)
    else if isOver(board) then Finished(None)
    else Playing(board,turn)
    
  def isOver(board: Board): Boolean= board.matrix.forall(_.forall(_!=None))

  def findWinner(state: TicTacToeState):Option[UserId]=
    state match
      case PlayingState(board, playerX, playerY, xTurn) => 
        val rowX=board.matrix.exists(_.forall(_==Some(playerX)))
        val rowY=board.matrix.exists(_.forall(_==Some(playerY)))
        val colX=(0 until 3).exists( i=> board.matrix.forall(r=> r(i)==Some(playerX)))
        val colY=(0 until 3).exists( i=> board.matrix.forall(r=> r(i)==Some(playerY)))
        val diagX =(0 until 3).forall(i=>board.matrix(i)(i)==Some(playerX)) ||(0 until 3).forall(i=>board.matrix(2-i)(i)==Some(playerX))
        val diagY =(0 until 3).forall(i=>board.matrix(i)(i)==Some(playerY)) ||(0 until 3).forall(i=>board.matrix(2-i)(i)==Some(playerY))
        if(rowX||colX||diagX) then Some(playerX)
        else if(rowY || colY || diagY) then Some(playerY)
        else None


// Server registration magic
class register:
  WebServer.register(TicTacToeStateMachine)
